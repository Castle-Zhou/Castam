#define _POSIX_C_SOURCE 200809L

#include "castam_rt.h"

#include <pthread.h>
#include <stdlib.h>
#include <string.h>

/* Static immortal singletons for zero-slot actor/channel result constructors. */

static struct {
  ctm_obj_t hdr;
  int64_t int_tag;
  const char* str_tag;
  const char* name;
  const char* unique_id;
} ctm_singleton_closed = {
  .hdr = { .rc_flags = CTM_FLAG_IMMORTAL | 1ULL, .kind = CTM_OBJ_CTOR, .subkind = CTM_TAG_KIND_INT, .arity = 0, .size = 0 },
  .int_tag = 0,
  .str_tag = NULL,
  .name = "Closed",
  .unique_id = NULL
};

static struct {
  ctm_obj_t hdr;
  int64_t int_tag;
  const char* str_tag;
  const char* name;
  const char* unique_id;
} ctm_singleton_sent = {
  .hdr = { .rc_flags = CTM_FLAG_IMMORTAL | 1ULL, .kind = CTM_OBJ_CTOR, .subkind = CTM_TAG_KIND_INT, .arity = 0, .size = 0 },
  .int_tag = 1,
  .str_tag = NULL,
  .name = "Sent",
  .unique_id = NULL
};

static void ctm_conc_require_io(ctm_val_t v, const char* op) {
  if (v != CTM_IO) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected IO token in %s", op);
    ctm_trap(msg);
  }
}

void ctm_conc_shutdown(void) {
  /* Idempotent concurrency runtime shutdown hook. */
}

/* Multithreaded Actor runtime (dedicated pthread per actor, Join owns pthread_join) */

typedef struct {
  pthread_mutex_t mu;
  pthread_cond_t not_empty;
  pthread_cond_t not_full;
  pthread_cond_t finished;
  pthread_t thread;
  _Atomic int core_rc;
  ctm_val_t state;
  ctm_val_t handler;
  ctm_val_t* mailbox;
  size_t cap;
  size_t head;
  size_t tail;
  size_t count;
  bool stopping;
  bool stopped;
  bool joined;
} ctm_actor_core_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_actor_core_t* core;
} ctm_actor_handle_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_actor_core_t* core;
  uint8_t consumed;
} ctm_join_handle_t;

static size_t ctm_actor_mailbox_cap(void) {
  const char* env = getenv("CTM_MAILBOX_CAP");
  if (env != NULL && env[0] != '\0') {
    char* end = NULL;
    unsigned long long val = strtoull(env, &end, 10);
    if (end != env && *end == '\0' && val >= 1ULL && val <= 1048576ULL) {
      return (size_t)val;
    }
  }
  return 16U;
}

static void ctm_actor_core_release(ctm_actor_core_t* core) {
  if (atomic_fetch_sub_explicit(&core->core_rc, 1, memory_order_acq_rel) == 1) {
    (void)pthread_cond_destroy(&core->finished);
    (void)pthread_cond_destroy(&core->not_full);
    (void)pthread_cond_destroy(&core->not_empty);
    (void)pthread_mutex_destroy(&core->mu);
    free(core->mailbox);
    free(core);
  }
}

static ctm_actor_handle_t* ctm_require_actor(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v) || ctm_as_ptr(v)->kind != CTM_OBJ_ACTOR) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Actor handle in %s", op);
    ctm_trap(msg);
  }
  return (ctm_actor_handle_t*)ctm_as_ptr(v);
}

static ctm_join_handle_t* ctm_require_join(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v) || ctm_as_ptr(v)->kind != CTM_OBJ_JOIN) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Join handle in %s", op);
    ctm_trap(msg);
  }
  return (ctm_join_handle_t*)ctm_as_ptr(v);
}

static void* ctm_actor_thread_main(void* arg) {
  ctm_actor_core_t* core = (ctm_actor_core_t*)arg;
  for (;;) {
    if (pthread_mutex_lock(&core->mu) != 0) {
      ctm_trap("pthread_mutex_lock failed in actor loop");
    }
    while (core->count == 0U && !core->stopping) {
      (void)pthread_cond_wait(&core->not_empty, &core->mu);
    }
    if (core->count > 0U) {
      ctm_val_t msg = core->mailbox[core->head];
      core->mailbox[core->head] = CTM_NULL_SLOT;
      core->head = (core->head + 1U) % core->cap;
      core->count--;
      (void)pthread_cond_signal(&core->not_full);
      (void)pthread_mutex_unlock(&core->mu);

      ctm_val_t cur_state = core->state;
      core->state = CTM_UNIT;
      ctm_val_t cb_args[3] = { cur_state, msg, CTM_IO };
      ctm_val_t cb_rec = ctm_call_indirect(core->handler, 3, cb_args);
      ctm_val_t new_state = ctm_proj(cb_rec, 0);
      ctm_inc(new_state, 1);
      ctm_dec(cb_rec);
      core->state = new_state;
      continue;
    }

    core->stopped = true;
    (void)pthread_cond_broadcast(&core->not_full);
    (void)pthread_cond_broadcast(&core->finished);
    ctm_val_t handler = core->handler;
    core->handler = CTM_NULL_SLOT;
    (void)pthread_mutex_unlock(&core->mu);

    /* Decrement handler outside core->mu to prevent self-deadlock if handler captured Actor. */
    ctm_dec(handler);
    return NULL;
  }
}

void ctm_actor_handle_free(ctm_obj_t* obj) {
  ctm_actor_handle_t* h = (ctm_actor_handle_t*)obj;
  ctm_actor_core_t* core = h->core;
  if (core != NULL) {
    h->core = NULL;
    ctm_actor_core_release(core);
  }
}

void ctm_join_handle_free(ctm_obj_t* obj) {
  ctm_join_handle_t* j = (ctm_join_handle_t*)obj;
  ctm_actor_core_t* core = j->core;
  if (core != NULL) {
    if (!j->consumed) {
      if (pthread_mutex_lock(&core->mu) != 0) {
        ctm_trap("pthread_mutex_lock failed in join free");
      }
      core->stopping = true;
      (void)pthread_cond_broadcast(&core->not_empty);
      (void)pthread_cond_broadcast(&core->not_full);
      (void)pthread_mutex_unlock(&core->mu);

      (void)pthread_join(core->thread, NULL);
      ctm_val_t final_state = core->state;
      core->state = CTM_UNIT;
      core->joined = true;
      j->consumed = 1;
      ctm_dec(final_state);
    }
    j->core = NULL;
    ctm_actor_core_release(core);
  }
}

ctm_val_t ctm_op_spawn(ctm_val_t init_state, ctm_val_t handler, ctm_val_t io) {
  ctm_conc_require_io(io, "std:spawn");
  ctm_mark_shared(init_state);
  ctm_mark_shared(handler);

  size_t cap = ctm_actor_mailbox_cap();
  ctm_actor_core_t* core = (ctm_actor_core_t*)calloc(1, sizeof(ctm_actor_core_t));
  if (core == NULL) {
    ctm_dec(init_state);
    ctm_dec(handler);
    ctm_trap("out of memory in std:spawn");
  }
  core->mailbox = (ctm_val_t*)calloc(cap, sizeof(ctm_val_t));
  if (core->mailbox == NULL) {
    free(core);
    ctm_dec(init_state);
    ctm_dec(handler);
    ctm_trap("out of memory allocating actor mailbox");
  }
  if (pthread_mutex_init(&core->mu, NULL) != 0 ||
      pthread_cond_init(&core->not_empty, NULL) != 0 ||
      pthread_cond_init(&core->not_full, NULL) != 0 ||
      pthread_cond_init(&core->finished, NULL) != 0) {
    free(core->mailbox);
    free(core);
    ctm_dec(init_state);
    ctm_dec(handler);
    ctm_trap("failed to initialize actor synchronization primitives");
  }
  atomic_init(&core->core_rc, 2);
  core->state = init_state;
  core->handler = handler;
  core->cap = cap;

  if (pthread_create(&core->thread, NULL, ctm_actor_thread_main, core) != 0) {
    (void)pthread_cond_destroy(&core->finished);
    (void)pthread_cond_destroy(&core->not_full);
    (void)pthread_cond_destroy(&core->not_empty);
    (void)pthread_mutex_destroy(&core->mu);
    free(core->mailbox);
    free(core);
    ctm_dec(init_state);
    ctm_dec(handler);
    ctm_trap("pthread_create failed in std:spawn");
  }

  ctm_actor_handle_t* actor = (ctm_actor_handle_t*)ctm_alloc_obj(
      sizeof(ctm_actor_handle_t), CTM_OBJ_ACTOR, 0, 0, 0);
  actor->core = core;

  ctm_join_handle_t* join = (ctm_join_handle_t*)ctm_alloc_obj(
      sizeof(ctm_join_handle_t), CTM_OBJ_JOIN, 0, 0, 0);
  join->core = core;
  join->consumed = 0;

  ctm_val_t slots[3] = { CTM_IO, ctm_from_ptr(actor), ctm_from_ptr(join) };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_actorSend(ctm_val_t actor_val, ctm_val_t msg, ctm_val_t io) {
  ctm_actor_handle_t* actor = ctm_require_actor(actor_val, "std:actorSend");
  ctm_conc_require_io(io, "std:actorSend");
  ctm_mark_shared(msg);

  ctm_actor_core_t* core = actor->core;
  if (pthread_mutex_lock(&core->mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in std:actorSend");
  }
  while (!core->stopping && !core->stopped && core->count == core->cap) {
    (void)pthread_cond_wait(&core->not_full, &core->mu);
  }
  if (core->stopping || core->stopped) {
    (void)pthread_mutex_unlock(&core->mu);
    ctm_val_t closed = ctm_alloc_ctor(
        CTM_TAG_KIND_INT, 0, NULL, "Closed", NULL, 1, &msg);
    ctm_val_t slots[2] = { closed, CTM_IO };
    return ctm_alloc_record(2, slots);
  }
  core->mailbox[core->tail] = msg;
  core->tail = (core->tail + 1U) % core->cap;
  core->count++;
  (void)pthread_cond_signal(&core->not_empty);
  (void)pthread_mutex_unlock(&core->mu);

  ctm_val_t slots[2] = { ctm_from_ptr(&ctm_singleton_sent), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_actorStop(ctm_val_t actor_val, ctm_val_t io) {
  ctm_actor_handle_t* actor = ctm_require_actor(actor_val, "std:actorStop");
  ctm_conc_require_io(io, "std:actorStop");

  ctm_actor_core_t* core = actor->core;
  if (pthread_mutex_lock(&core->mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in std:actorStop");
  }
  core->stopping = true;
  (void)pthread_cond_broadcast(&core->not_empty);
  (void)pthread_cond_broadcast(&core->not_full);
  (void)pthread_mutex_unlock(&core->mu);
  return CTM_IO;
}

ctm_val_t ctm_op_actorJoin(ctm_val_t join_val, ctm_val_t io) {
  ctm_join_handle_t* join = ctm_require_join(join_val, "std:actorJoin");
  ctm_conc_require_io(io, "std:actorJoin");
  if (join->consumed) {
    ctm_trap("Join handle has already been consumed");
  }

  ctm_actor_core_t* core = join->core;
  if (pthread_mutex_lock(&core->mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in std:actorJoin");
  }
  core->stopping = true;
  (void)pthread_cond_broadcast(&core->not_empty);
  (void)pthread_cond_broadcast(&core->not_full);
  (void)pthread_mutex_unlock(&core->mu);

  if (pthread_join(core->thread, NULL) != 0) {
    ctm_trap("pthread_join failed in std:actorJoin");
  }

  ctm_val_t final_state = core->state;
  core->state = CTM_UNIT;
  core->joined = true;
  join->consumed = 1;
  ctm_dec(join_val);

  ctm_val_t slots[2] = { final_state, CTM_IO };
  return ctm_alloc_record(2, slots);
}

/* Bounded (cap > 0) and rendezvous (cap == 0) Channel runtime */

typedef struct ctm_chan_waiter {
  pthread_cond_t cv;
  ctm_val_t msg;
  bool done;
  bool closed;
  struct ctm_chan_waiter* next;
} ctm_chan_waiter_t;

typedef struct {
  pthread_mutex_t mu;
  pthread_cond_t not_empty;
  pthread_cond_t not_full;
  _Atomic int core_rc;
  size_t cap;
  ctm_val_t* buf;
  size_t head;
  size_t tail;
  size_t count;
  ctm_chan_waiter_t* send_head;
  ctm_chan_waiter_t* send_tail;
  ctm_chan_waiter_t* recv_head;
  ctm_chan_waiter_t* recv_tail;
  bool tx_closed;
  bool rx_closed;
} ctm_channel_core_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_channel_core_t* core;
} ctm_sender_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_channel_core_t* core;
} ctm_receiver_t;

static void ctm_waiter_push(ctm_chan_waiter_t** head, ctm_chan_waiter_t** tail,
                            ctm_chan_waiter_t* w) {
  w->next = NULL;
  if (*tail == NULL) {
    *head = w;
    *tail = w;
  } else {
    (*tail)->next = w;
    *tail = w;
  }
}

static ctm_chan_waiter_t* ctm_waiter_pop(ctm_chan_waiter_t** head,
                                         ctm_chan_waiter_t** tail) {
  ctm_chan_waiter_t* w = *head;
  if (w == NULL) {
    return NULL;
  }
  *head = w->next;
  if (*head == NULL) {
    *tail = NULL;
  }
  w->next = NULL;
  return w;
}

static void ctm_channel_core_release(ctm_channel_core_t* core) {
  if (atomic_fetch_sub_explicit(&core->core_rc, 1, memory_order_acq_rel) == 1) {
    ctm_val_t* buf = core->buf;
    size_t cap = core->cap;
    size_t head = core->head;
    size_t count = core->count;
    (void)pthread_cond_destroy(&core->not_full);
    (void)pthread_cond_destroy(&core->not_empty);
    (void)pthread_mutex_destroy(&core->mu);
    free(core);
    if (buf != NULL) {
      for (size_t i = 0; i < count; i++) {
        ctm_dec(buf[(head + i) % cap]);
      }
      free(buf);
    }
  }
}

static ctm_sender_t* ctm_require_sender(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v) || ctm_as_ptr(v)->kind != CTM_OBJ_SENDER) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Sender handle in %s", op);
    ctm_trap(msg);
  }
  return (ctm_sender_t*)ctm_as_ptr(v);
}

static ctm_receiver_t* ctm_require_receiver(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v) || ctm_as_ptr(v)->kind != CTM_OBJ_RECEIVER) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Receiver handle in %s", op);
    ctm_trap(msg);
  }
  return (ctm_receiver_t*)ctm_as_ptr(v);
}

static void ctm_channel_wake_all_waiters_closed(ctm_channel_core_t* core) {
  ctm_chan_waiter_t* w;
  while ((w = ctm_waiter_pop(&core->recv_head, &core->recv_tail)) != NULL) {
    w->closed = true;
    w->done = true;
    (void)pthread_cond_signal(&w->cv);
  }
  while ((w = ctm_waiter_pop(&core->send_head, &core->send_tail)) != NULL) {
    w->closed = true;
    w->done = true;
    (void)pthread_cond_signal(&w->cv);
  }
  (void)pthread_cond_broadcast(&core->not_empty);
  (void)pthread_cond_broadcast(&core->not_full);
}

void ctm_channel_close_sender(ctm_obj_t* obj) {
  if (obj->kind != CTM_OBJ_SENDER) {
    return;
  }
  ctm_sender_t* s = (ctm_sender_t*)obj;
  ctm_channel_core_t* core = s->core;
  if (core == NULL) {
    return;
  }
  if (pthread_mutex_lock(&core->mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in ctm_channel_close_sender");
  }
  core->tx_closed = true;
  /* Preserve buffered messages in core->buf so receiver can drain before Closed. */
  ctm_channel_wake_all_waiters_closed(core);
  (void)pthread_mutex_unlock(&core->mu);
}

void ctm_channel_close_receiver(ctm_obj_t* obj) {
  if (obj->kind != CTM_OBJ_RECEIVER) {
    return;
  }
  ctm_receiver_t* r = (ctm_receiver_t*)obj;
  ctm_channel_core_t* core = r->core;
  if (core == NULL) {
    return;
  }
  if (pthread_mutex_lock(&core->mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in ctm_channel_close_receiver");
  }
  core->rx_closed = true;
  ctm_channel_wake_all_waiters_closed(core);
  (void)pthread_mutex_unlock(&core->mu);
}

void ctm_sender_free(ctm_obj_t* obj) {
  ctm_sender_t* s = (ctm_sender_t*)obj;
  ctm_channel_core_t* core = s->core;
  if (core != NULL) {
    ctm_channel_close_sender(obj);
    s->core = NULL;
    ctm_channel_core_release(core);
  }
}

void ctm_receiver_free(ctm_obj_t* obj) {
  ctm_receiver_t* r = (ctm_receiver_t*)obj;
  ctm_channel_core_t* core = r->core;
  if (core != NULL) {
    ctm_channel_close_receiver(obj);
    r->core = NULL;
    ctm_channel_core_release(core);
  }
}

ctm_val_t ctm_op_channel(ctm_val_t cap_val, ctm_val_t io) {
  ctm_conc_require_io(io, "std:channel");
  uint64_t cap64 = 0ULL;
  if (!ctm_nat_to_u64_checked(cap_val, &cap64) ||
      cap64 > (uint64_t)(SIZE_MAX / sizeof(ctm_val_t))) {
    ctm_trap("channel capacity out of range");
  }
  size_t cap = (size_t)cap64;

  ctm_channel_core_t* core = (ctm_channel_core_t*)calloc(1, sizeof(ctm_channel_core_t));
  if (core == NULL) {
    ctm_trap("out of memory in std:channel");
  }
  if (cap > 0U) {
    core->buf = (ctm_val_t*)calloc(cap, sizeof(ctm_val_t));
    if (core->buf == NULL) {
      free(core);
      ctm_trap("out of memory allocating channel buffer");
    }
  }
  if (pthread_mutex_init(&core->mu, NULL) != 0 ||
      pthread_cond_init(&core->not_empty, NULL) != 0 ||
      pthread_cond_init(&core->not_full, NULL) != 0) {
    free(core->buf);
    free(core);
    ctm_trap("failed to initialize channel synchronization primitives");
  }
  atomic_init(&core->core_rc, 2);
  core->cap = cap;

  ctm_sender_t* tx = (ctm_sender_t*)ctm_alloc_obj(
      sizeof(ctm_sender_t), CTM_OBJ_SENDER, 0, 0, 0);
  tx->core = core;

  ctm_receiver_t* rx = (ctm_receiver_t*)ctm_alloc_obj(
      sizeof(ctm_receiver_t), CTM_OBJ_RECEIVER, 0, 0, 0);
  rx->core = core;

  ctm_val_t slots[3] = { ctm_from_ptr(tx), ctm_from_ptr(rx), CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_channelSend(ctm_val_t sender_val, ctm_val_t msg, ctm_val_t io) {
  ctm_sender_t* s = ctm_require_sender(sender_val, "std:channelSend");
  ctm_conc_require_io(io, "std:channelSend");
  ctm_mark_shared(msg);

  ctm_channel_core_t* core = s->core;
  if (pthread_mutex_lock(&core->mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in std:channelSend");
  }

  if (core->cap == 0U) {
    if (core->tx_closed || core->rx_closed) {
      (void)pthread_mutex_unlock(&core->mu);
      ctm_dec(msg);
      ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), sender_val, CTM_IO };
      return ctm_alloc_record(3, slots);
    }
    if (core->recv_head != NULL) {
      ctm_chan_waiter_t* rw = ctm_waiter_pop(&core->recv_head, &core->recv_tail);
      rw->msg = msg;
      rw->closed = false;
      rw->done = true;
      (void)pthread_cond_signal(&rw->cv);
      (void)pthread_mutex_unlock(&core->mu);
      ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_sent), sender_val, CTM_IO };
      return ctm_alloc_record(3, slots);
    }

    ctm_chan_waiter_t w;
    if (pthread_cond_init(&w.cv, NULL) != 0) {
      (void)pthread_mutex_unlock(&core->mu);
      ctm_dec(msg);
      ctm_trap("pthread_cond_init failed in std:channelSend");
    }
    w.msg = msg;
    w.done = false;
    w.closed = false;
    w.next = NULL;
    ctm_waiter_push(&core->send_head, &core->send_tail, &w);
    while (!w.done) {
      (void)pthread_cond_wait(&w.cv, &core->mu);
    }
    bool was_closed = w.closed;
    (void)pthread_mutex_unlock(&core->mu);
    (void)pthread_cond_destroy(&w.cv);

    if (was_closed) {
      ctm_dec(msg);
      ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), sender_val, CTM_IO };
      return ctm_alloc_record(3, slots);
    }
    ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_sent), sender_val, CTM_IO };
    return ctm_alloc_record(3, slots);
  }

  while (!core->tx_closed && !core->rx_closed && core->count == core->cap) {
    (void)pthread_cond_wait(&core->not_full, &core->mu);
  }
  if (core->tx_closed || core->rx_closed) {
    (void)pthread_mutex_unlock(&core->mu);
    ctm_dec(msg);
    ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), sender_val, CTM_IO };
    return ctm_alloc_record(3, slots);
  }

  core->buf[core->tail] = msg;
  core->tail = (core->tail + 1U) % core->cap;
  core->count++;
  (void)pthread_cond_signal(&core->not_empty);
  (void)pthread_mutex_unlock(&core->mu);

  ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_sent), sender_val, CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_channelRecv(ctm_val_t receiver_val, ctm_val_t io) {
  ctm_receiver_t* r = ctm_require_receiver(receiver_val, "std:channelRecv");
  ctm_conc_require_io(io, "std:channelRecv");

  ctm_channel_core_t* core = r->core;
  if (pthread_mutex_lock(&core->mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in std:channelRecv");
  }

  if (core->cap == 0U) {
    if (core->rx_closed) {
      (void)pthread_mutex_unlock(&core->mu);
      ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), receiver_val, CTM_IO };
      return ctm_alloc_record(3, slots);
    }
    if (core->send_head != NULL) {
      ctm_chan_waiter_t* sw = ctm_waiter_pop(&core->send_head, &core->send_tail);
      ctm_val_t msg = sw->msg;
      sw->msg = CTM_NULL_SLOT;
      sw->closed = false;
      sw->done = true;
      (void)pthread_cond_signal(&sw->cv);
      (void)pthread_mutex_unlock(&core->mu);

      ctm_val_t wrapped = ctm_alloc_ctor(
          CTM_TAG_KIND_INT, 1, NULL, "Msg", NULL, 1, &msg);
      ctm_val_t slots[3] = { wrapped, receiver_val, CTM_IO };
      return ctm_alloc_record(3, slots);
    }
    if (core->tx_closed) {
      (void)pthread_mutex_unlock(&core->mu);
      ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), receiver_val, CTM_IO };
      return ctm_alloc_record(3, slots);
    }

    ctm_chan_waiter_t w;
    if (pthread_cond_init(&w.cv, NULL) != 0) {
      (void)pthread_mutex_unlock(&core->mu);
      ctm_trap("pthread_cond_init failed in std:channelRecv");
    }
    w.msg = CTM_NULL_SLOT;
    w.done = false;
    w.closed = false;
    w.next = NULL;
    ctm_waiter_push(&core->recv_head, &core->recv_tail, &w);
    while (!w.done) {
      (void)pthread_cond_wait(&w.cv, &core->mu);
    }
    bool was_closed = w.closed;
    ctm_val_t msg = w.msg;
    (void)pthread_mutex_unlock(&core->mu);
    (void)pthread_cond_destroy(&w.cv);

    if (was_closed) {
      ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), receiver_val, CTM_IO };
      return ctm_alloc_record(3, slots);
    }
    ctm_val_t wrapped = ctm_alloc_ctor(
        CTM_TAG_KIND_INT, 1, NULL, "Msg", NULL, 1, &msg);
    ctm_val_t slots[3] = { wrapped, receiver_val, CTM_IO };
    return ctm_alloc_record(3, slots);
  }

  if (core->rx_closed) {
    (void)pthread_mutex_unlock(&core->mu);
    ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), receiver_val, CTM_IO };
    return ctm_alloc_record(3, slots);
  }
  while (core->count == 0U && !core->tx_closed && !core->rx_closed) {
    (void)pthread_cond_wait(&core->not_empty, &core->mu);
  }
  if (!core->rx_closed && core->count > 0U) {
    ctm_val_t msg = core->buf[core->head];
    core->buf[core->head] = CTM_NULL_SLOT;
    core->head = (core->head + 1U) % core->cap;
    core->count--;
    (void)pthread_cond_signal(&core->not_full);
    (void)pthread_mutex_unlock(&core->mu);

    ctm_val_t wrapped = ctm_alloc_ctor(
        CTM_TAG_KIND_INT, 1, NULL, "Msg", NULL, 1, &msg);
    ctm_val_t slots[3] = { wrapped, receiver_val, CTM_IO };
    return ctm_alloc_record(3, slots);
  }

  (void)pthread_mutex_unlock(&core->mu);
  ctm_val_t slots[3] = { ctm_from_ptr(&ctm_singleton_closed), receiver_val, CTM_IO };
  return ctm_alloc_record(3, slots);
}

/* Cache-line aligned atomic primitives (std:atomic) */

static bool ctm_require_bool_arg(ctm_val_t v, const char* op) {
  if (!ctm_is_bool(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Bool in %s", op);
    ctm_trap(msg);
  }
  return ctm_bool_val(v);
}

static ctm_atomic_bool_t* ctm_require_atomic_bool(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v) || ctm_as_ptr(v)->kind != CTM_OBJ_ATOMIC_BOOL) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected AtomicBool handle in %s", op);
    ctm_trap(msg);
  }
  return (ctm_atomic_bool_t*)ctm_as_ptr(v);
}

static ctm_atomic_u64_t* ctm_require_atomic_u64(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v) || ctm_as_ptr(v)->kind != CTM_OBJ_ATOMIC_U64) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected AtomicU64 handle in %s", op);
    ctm_trap(msg);
  }
  return (ctm_atomic_u64_t*)ctm_as_ptr(v);
}

/* MemoryOrder tags (alphabetical): AcqRel = 0, Relaxed = 1, SeqCst = 2. */
static int64_t ctm_require_memory_order_tag(ctm_val_t v, const char* op) {
  if (ctm_is_ptr(v)) {
    const ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_CTOR && obj->subkind == CTM_TAG_KIND_INT && obj->size == 0U) {
      const ctm_ctor_t* c = (const ctm_ctor_t*)obj;
      if (c->int_tag == 0 && (c->name == NULL || strcmp(c->name, "AcqRel") == 0)) {
        return 0;
      }
      if (c->int_tag == 1 && (c->name == NULL || strcmp(c->name, "Relaxed") == 0)) {
        return 1;
      }
      if (c->int_tag == 2 && (c->name == NULL || strcmp(c->name, "SeqCst") == 0)) {
        return 2;
      }
    }
  }
  char msg[128];
  (void)snprintf(msg, sizeof(msg), "expected MemoryOrder in %s", op);
  ctm_trap(msg);
}

static memory_order ctm_mo_load(int64_t tag) {
  switch (tag) {
    case 0: return memory_order_acquire;
    case 1: return memory_order_relaxed;
    default: return memory_order_seq_cst;
  }
}

static memory_order ctm_mo_store(int64_t tag) {
  switch (tag) {
    case 0: return memory_order_release;
    case 1: return memory_order_relaxed;
    default: return memory_order_seq_cst;
  }
}

static memory_order ctm_mo_rmw(int64_t tag) {
  switch (tag) {
    case 0: return memory_order_acq_rel;
    case 1: return memory_order_relaxed;
    default: return memory_order_seq_cst;
  }
}

static memory_order ctm_mo_cas_fail(int64_t tag) {
  switch (tag) {
    case 0: return memory_order_acquire;
    case 1: return memory_order_relaxed;
    default: return memory_order_seq_cst;
  }
}

ctm_val_t ctm_op_atomicBoolNew(ctm_val_t init, ctm_val_t io) {
  bool b = ctm_require_bool_arg(init, "std:atomicBoolNew");
  ctm_conc_require_io(io, "std:atomicBoolNew");
  ctm_atomic_bool_t* cell = (ctm_atomic_bool_t*)ctm_alloc_obj_aligned(
      64U, sizeof(ctm_atomic_bool_t), CTM_OBJ_ATOMIC_BOOL, 0, 0, 0);
  atomic_init(&cell->val, b);
  ctm_val_t slots[2] = { ctm_from_ptr(cell), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_atomicBoolLoad(ctm_val_t atomic, ctm_val_t order, ctm_val_t io) {
  ctm_atomic_bool_t* cell = ctm_require_atomic_bool(atomic, "std:atomicBoolLoad");
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicBoolLoad");
  ctm_conc_require_io(io, "std:atomicBoolLoad");
  bool val = atomic_load_explicit(&cell->val, ctm_mo_load(mo_tag));
  ctm_val_t slots[2] = { ctm_make_bool(val), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_atomicBoolStore(ctm_val_t atomic, ctm_val_t value, ctm_val_t order, ctm_val_t io) {
  ctm_atomic_bool_t* cell = ctm_require_atomic_bool(atomic, "std:atomicBoolStore");
  bool b = ctm_require_bool_arg(value, "std:atomicBoolStore");
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicBoolStore");
  ctm_conc_require_io(io, "std:atomicBoolStore");
  atomic_store_explicit(&cell->val, b, ctm_mo_store(mo_tag));
  return CTM_IO;
}

ctm_val_t ctm_op_atomicBoolCompareExchange(ctm_val_t atomic, ctm_val_t expected, ctm_val_t desired,
                                           ctm_val_t order, ctm_val_t io) {
  ctm_atomic_bool_t* cell = ctm_require_atomic_bool(atomic, "std:atomicBoolCompareExchange");
  bool exp = ctm_require_bool_arg(expected, "std:atomicBoolCompareExchange");
  bool des = ctm_require_bool_arg(desired, "std:atomicBoolCompareExchange");
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicBoolCompareExchange");
  ctm_conc_require_io(io, "std:atomicBoolCompareExchange");
  bool ok = atomic_compare_exchange_strong_explicit(
      &cell->val, &exp, des, ctm_mo_rmw(mo_tag), ctm_mo_cas_fail(mo_tag));
  ctm_val_t slots[3] = { ctm_make_bool(ok), ctm_make_bool(exp), CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_atomicU64New(ctm_val_t init, ctm_val_t io) {
  uint64_t v = ctm_int_to_u64_mod(init);
  ctm_conc_require_io(io, "std:atomicU64New");
  ctm_atomic_u64_t* cell = (ctm_atomic_u64_t*)ctm_alloc_obj_aligned(
      64U, sizeof(ctm_atomic_u64_t), CTM_OBJ_ATOMIC_U64, 0, 0, 0);
  atomic_init(&cell->val, v);
  ctm_val_t slots[2] = { ctm_from_ptr(cell), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_atomicU64Load(ctm_val_t atomic, ctm_val_t order, ctm_val_t io) {
  ctm_atomic_u64_t* cell = ctm_require_atomic_u64(atomic, "std:atomicU64Load");
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicU64Load");
  ctm_conc_require_io(io, "std:atomicU64Load");
  uint64_t val = atomic_load_explicit(&cell->val, ctm_mo_load(mo_tag));
  ctm_val_t slots[2] = { ctm_int_from_u64(val), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_atomicU64Store(ctm_val_t atomic, ctm_val_t value, ctm_val_t order, ctm_val_t io) {
  ctm_atomic_u64_t* cell = ctm_require_atomic_u64(atomic, "std:atomicU64Store");
  uint64_t v = ctm_int_to_u64_mod(value);
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicU64Store");
  ctm_conc_require_io(io, "std:atomicU64Store");
  atomic_store_explicit(&cell->val, v, ctm_mo_store(mo_tag));
  return CTM_IO;
}

ctm_val_t ctm_op_atomicU64FetchAdd(ctm_val_t atomic, ctm_val_t delta, ctm_val_t order, ctm_val_t io) {
  ctm_atomic_u64_t* cell = ctm_require_atomic_u64(atomic, "std:atomicU64FetchAdd");
  uint64_t d = ctm_int_to_u64_mod(delta);
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicU64FetchAdd");
  ctm_conc_require_io(io, "std:atomicU64FetchAdd");
  uint64_t prev = atomic_fetch_add_explicit(&cell->val, d, ctm_mo_rmw(mo_tag));
  ctm_val_t slots[2] = { ctm_int_from_u64(prev), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_atomicU64FetchSub(ctm_val_t atomic, ctm_val_t delta, ctm_val_t order, ctm_val_t io) {
  ctm_atomic_u64_t* cell = ctm_require_atomic_u64(atomic, "std:atomicU64FetchSub");
  uint64_t d = ctm_int_to_u64_mod(delta);
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicU64FetchSub");
  ctm_conc_require_io(io, "std:atomicU64FetchSub");
  uint64_t prev = atomic_fetch_sub_explicit(&cell->val, d, ctm_mo_rmw(mo_tag));
  ctm_val_t slots[2] = { ctm_int_from_u64(prev), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_atomicU64CompareExchange(ctm_val_t atomic, ctm_val_t expected, ctm_val_t desired,
                                          ctm_val_t order, ctm_val_t io) {
  ctm_atomic_u64_t* cell = ctm_require_atomic_u64(atomic, "std:atomicU64CompareExchange");
  uint64_t exp = ctm_int_to_u64_mod(expected);
  uint64_t des = ctm_int_to_u64_mod(desired);
  int64_t mo_tag = ctm_require_memory_order_tag(order, "std:atomicU64CompareExchange");
  ctm_conc_require_io(io, "std:atomicU64CompareExchange");
  bool ok = atomic_compare_exchange_strong_explicit(
      &cell->val, &exp, des, ctm_mo_rmw(mo_tag), ctm_mo_cas_fail(mo_tag));
  ctm_val_t slots[3] = { ctm_make_bool(ok), ctm_int_from_u64(exp), CTM_IO };
  return ctm_alloc_record(3, slots);
}
