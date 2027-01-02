#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE
#endif
#define _POSIX_C_SOURCE 200809L

#include "castam_rt.h"

#include <pthread.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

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

static void ctm_par_pool_shutdown(void);

void ctm_conc_shutdown(void) {
  ctm_par_pool_shutdown();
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

/* Persistent cooperative worker threadpool and std:par primitives */

typedef enum {
  CTM_PAR_QUEUED = 0,
  CTM_PAR_RUNNING = 1,
  CTM_PAR_DONE = 2
} ctm_par_task_state_t;

typedef struct ctm_par_task {
  void (*run)(struct ctm_par_task* task);
  ctm_par_task_state_t state;
  struct ctm_par_task* prev;
  struct ctm_par_task* next;
} ctm_par_task_t;

typedef struct {
  pthread_mutex_t mu;
  pthread_cond_t work_cv;
  pthread_cond_t done_cv;
  pthread_t* threads;
  uint32_t total_threads;
  uint32_t num_bg;
  uint32_t await_waiters;
  bool initialized;
  bool shutdown;
  ctm_par_task_t* head;
  ctm_par_task_t* tail;
} ctm_par_pool_t;

static ctm_par_pool_t ctm_par_pool = {
  .mu = PTHREAD_MUTEX_INITIALIZER,
  .work_cv = PTHREAD_COND_INITIALIZER,
  .done_cv = PTHREAD_COND_INITIALIZER,
  .threads = NULL,
  .total_threads = 0,
  .num_bg = 0,
  .await_waiters = 0,
  .initialized = false,
  .shutdown = false,
  .head = NULL,
  .tail = NULL
};

static uint32_t ctm_par_desired_threads(void) {
  const char* env = getenv("CTM_NUM_THREADS");
  if (env != NULL && env[0] != '\0') {
    char* end = NULL;
    unsigned long long val = strtoull(env, &end, 10);
    if (end != env && *end == '\0' && val >= 1ULL) {
      if (val > 64ULL) {
        return 64U;
      }
      return (uint32_t)val;
    }
  }
#ifdef _SC_NPROCESSORS_ONLN
  long ncpu = sysconf(_SC_NPROCESSORS_ONLN);
#else
  long ncpu = 4L;
#endif
  if (ncpu <= 0L) {
    return 4U;
  }
  if (ncpu > 16L) {
    return 16U;
  }
  return (uint32_t)ncpu;
}

static void ctm_par_queue_push_back(ctm_par_task_t* task) {
  task->prev = ctm_par_pool.tail;
  task->next = NULL;
  if (ctm_par_pool.tail != NULL) {
    ctm_par_pool.tail->next = task;
  } else {
    ctm_par_pool.head = task;
  }
  ctm_par_pool.tail = task;
}

static ctm_par_task_t* ctm_par_queue_pop_front(void) {
  ctm_par_task_t* task = ctm_par_pool.head;
  if (task == NULL) {
    return NULL;
  }
  ctm_par_pool.head = task->next;
  if (ctm_par_pool.head != NULL) {
    ctm_par_pool.head->prev = NULL;
  } else {
    ctm_par_pool.tail = NULL;
  }
  task->prev = NULL;
  task->next = NULL;
  return task;
}

static ctm_par_task_t* ctm_par_queue_pop_back(void) {
  ctm_par_task_t* task = ctm_par_pool.tail;
  if (task == NULL) {
    return NULL;
  }
  ctm_par_pool.tail = task->prev;
  if (ctm_par_pool.tail != NULL) {
    ctm_par_pool.tail->next = NULL;
  } else {
    ctm_par_pool.head = NULL;
  }
  task->prev = NULL;
  task->next = NULL;
  return task;
}

static void ctm_par_queue_remove(ctm_par_task_t* task) {
  if (task->prev != NULL) {
    task->prev->next = task->next;
  } else {
    ctm_par_pool.head = task->next;
  }
  if (task->next != NULL) {
    task->next->prev = task->prev;
  } else {
    ctm_par_pool.tail = task->prev;
  }
  task->prev = NULL;
  task->next = NULL;
}

static void* ctm_par_worker_main(void* arg) {
  (void)arg;
  if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in par worker");
  }
  for (;;) {
    while (ctm_par_pool.head == NULL && !ctm_par_pool.shutdown) {
      (void)pthread_cond_wait(&ctm_par_pool.work_cv, &ctm_par_pool.mu);
    }
    if (ctm_par_pool.head == NULL && ctm_par_pool.shutdown) {
      break;
    }
    ctm_par_task_t* task = ctm_par_queue_pop_front();
    task->state = CTM_PAR_RUNNING;
    (void)pthread_mutex_unlock(&ctm_par_pool.mu);

    task->run(task);

    if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
      ctm_trap("pthread_mutex_lock failed in par worker");
    }
    task->state = CTM_PAR_DONE;
    (void)pthread_cond_broadcast(&ctm_par_pool.done_cv);
  }
  (void)pthread_mutex_unlock(&ctm_par_pool.mu);
  return NULL;
}

static uint32_t ctm_par_pool_ensure_started(void) {
  if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
    ctm_trap("pthread_mutex_lock failed starting par pool");
  }
  if (!ctm_par_pool.initialized) {
    uint32_t total = ctm_par_desired_threads();
    uint32_t bg = (total > 1U) ? (total - 1U) : 0U;
    ctm_par_pool.shutdown = false;
    ctm_par_pool.total_threads = total;
    ctm_par_pool.num_bg = bg;
    ctm_par_pool.await_waiters = 0;
    ctm_par_pool.head = NULL;
    ctm_par_pool.tail = NULL;
    if (bg > 0U) {
      ctm_par_pool.threads = (pthread_t*)calloc(bg, sizeof(pthread_t));
      if (ctm_par_pool.threads == NULL) {
        (void)pthread_mutex_unlock(&ctm_par_pool.mu);
        ctm_trap("out of memory starting par worker pool");
      }
      for (uint32_t i = 0; i < bg; i++) {
        if (pthread_create(&ctm_par_pool.threads[i], NULL, ctm_par_worker_main, NULL) != 0) {
          ctm_par_pool.shutdown = true;
          (void)pthread_cond_broadcast(&ctm_par_pool.work_cv);
          pthread_t* started = ctm_par_pool.threads;
          ctm_par_pool.threads = NULL;
          ctm_par_pool.num_bg = 0;
          ctm_par_pool.total_threads = 0;
          (void)pthread_mutex_unlock(&ctm_par_pool.mu);
          for (uint32_t j = 0; j < i; j++) {
            (void)pthread_join(started[j], NULL);
          }
          free(started);
          ctm_trap("pthread_create failed starting par worker pool");
        }
      }
    }
    ctm_par_pool.initialized = true;
  }
  uint32_t total_out = ctm_par_pool.total_threads;
  (void)pthread_mutex_unlock(&ctm_par_pool.mu);
  return total_out;
}

static void ctm_par_pool_shutdown(void) {
  if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
    ctm_trap("pthread_mutex_lock failed in par pool shutdown");
  }
  if (!ctm_par_pool.initialized) {
    (void)pthread_mutex_unlock(&ctm_par_pool.mu);
    return;
  }
  ctm_par_pool.shutdown = true;
  (void)pthread_cond_broadcast(&ctm_par_pool.work_cv);
  pthread_t* threads = ctm_par_pool.threads;
  uint32_t bg = ctm_par_pool.num_bg;
  ctm_par_pool.threads = NULL;
  ctm_par_pool.num_bg = 0;
  ctm_par_pool.total_threads = 0;
  ctm_par_pool.initialized = false;
  (void)pthread_mutex_unlock(&ctm_par_pool.mu);

  for (uint32_t i = 0; i < bg; i++) {
    (void)pthread_join(threads[i], NULL);
  }
  free(threads);
}

static void ctm_par_submit(ctm_par_task_t* task) {
  if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
    ctm_trap("pthread_mutex_lock failed submitting par task");
  }
  task->state = CTM_PAR_QUEUED;
  ctm_par_queue_push_back(task);
  (void)pthread_cond_signal(&ctm_par_pool.work_cv);
  if (ctm_par_pool.await_waiters > 0U) {
    (void)pthread_cond_signal(&ctm_par_pool.done_cv);
  }
  (void)pthread_mutex_unlock(&ctm_par_pool.mu);
}

static void ctm_par_await(ctm_par_task_t* task) {
  if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
    ctm_trap("pthread_mutex_lock failed awaiting par task");
  }
  while (task->state != CTM_PAR_DONE) {
    if (task->state == CTM_PAR_QUEUED) {
      ctm_par_queue_remove(task);
      task->state = CTM_PAR_RUNNING;
      (void)pthread_mutex_unlock(&ctm_par_pool.mu);

      task->run(task);

      if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
        ctm_trap("pthread_mutex_lock failed after inline par task");
      }
      task->state = CTM_PAR_DONE;
      break;
    }
    if (ctm_par_pool.tail != NULL) {
      ctm_par_task_t* other = ctm_par_queue_pop_back();
      other->state = CTM_PAR_RUNNING;
      (void)pthread_mutex_unlock(&ctm_par_pool.mu);

      other->run(other);

      if (pthread_mutex_lock(&ctm_par_pool.mu) != 0) {
        ctm_trap("pthread_mutex_lock failed after cooperative par task");
      }
      other->state = CTM_PAR_DONE;
      (void)pthread_cond_broadcast(&ctm_par_pool.done_cv);
    } else {
      ctm_par_pool.await_waiters++;
      (void)pthread_cond_wait(&ctm_par_pool.done_cv, &ctm_par_pool.mu);
      ctm_par_pool.await_waiters--;
    }
  }
  (void)pthread_mutex_unlock(&ctm_par_pool.mu);
}

static ctm_mut_slice_t* ctm_require_mut_slice(ctm_val_t v, const char* op,
                                              ctm_array_t** out_backing) {
  if (!ctm_is_ptr(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected MutSlice in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("mut-slice op on reset slot token");
  }
  if (obj->kind != CTM_OBJ_MUT_SLICE) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected MutSlice in %s", op);
    ctm_trap(msg);
  }
  ctm_mut_slice_t* ms = (ctm_mut_slice_t*)obj;
  if (!ctm_is_ptr(ms->backing) || ctm_as_ptr(ms->backing)->kind != CTM_OBJ_MUT_ARRAY) {
    ctm_trap("corrupt MutSlice backing");
  }
  ctm_array_t* backing = (ctm_array_t*)ctm_as_ptr(ms->backing);
  if (ms->offset > backing->hdr.size || ms->len > backing->hdr.size - ms->offset) {
    ctm_trap("corrupt MutSlice bounds");
  }
  *out_backing = backing;
  return ms;
}

static ctm_val_t ctm_alloc_mut_slice(ctm_val_t backing, uint32_t offset, uint32_t len) {
  ctm_mut_slice_t* ms = (ctm_mut_slice_t*)ctm_alloc_obj(
      sizeof(ctm_mut_slice_t), CTM_OBJ_MUT_SLICE, 0, 0, 0);
  ms->backing = backing;
  ms->offset = offset;
  ms->len = len;
  return ctm_from_ptr(ms);
}

ctm_val_t ctm_op_mutSliceGet(ctm_val_t slice_val, ctm_val_t idx_val) {
  ctm_array_t* backing = NULL;
  ctm_mut_slice_t* ms = ctm_require_mut_slice(slice_val, "std:mutSliceGet", &backing);
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)ms->len) {
    ctm_trap("slice index is out of bounds");
  }
  uint32_t pos = ms->offset + (uint32_t)idx;
  ctm_val_t elem = ctm_arr_load_boxed(backing, pos);
  ctm_val_t slots[2] = { elem, slice_val };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_mutSliceSet(ctm_val_t slice_val, ctm_val_t idx_val, ctm_val_t new_val) {
  ctm_array_t* backing = NULL;
  ctm_mut_slice_t* ms = ctm_require_mut_slice(slice_val, "std:mutSliceSet", &backing);
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)ms->len) {
    ctm_trap("slice index is out of bounds");
  }
  uint32_t pos = ms->offset + (uint32_t)idx;
  if (backing->hdr.subkind == CTM_ARR_BOXED) {
    ctm_val_t old = backing->elems[pos];
    backing->elems[pos] = new_val;
    ctm_dec(old);
  } else {
    ctm_arr_store_packed_val(backing, pos, new_val);
    ctm_dec(new_val);
  }
  return slice_val;
}

ctm_val_t ctm_op_mutSliceSwap(ctm_val_t slice_val, ctm_val_t idx_val, ctm_val_t new_val) {
  ctm_array_t* backing = NULL;
  ctm_mut_slice_t* ms = ctm_require_mut_slice(slice_val, "std:mutSliceSwap", &backing);
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)ms->len) {
    ctm_trap("slice index is out of bounds");
  }
  uint32_t pos = ms->offset + (uint32_t)idx;
  ctm_val_t old;
  if (backing->hdr.subkind == CTM_ARR_BOXED) {
    old = backing->elems[pos];
    backing->elems[pos] = new_val;
  } else {
    old = ctm_arr_load_boxed(backing, pos);
    ctm_arr_store_packed_val(backing, pos, new_val);
    ctm_dec(new_val);
  }
  ctm_val_t slots[2] = { old, slice_val };
  return ctm_alloc_record(2, slots);
}

typedef struct {
  ctm_par_task_t base;
  ctm_val_t fn;
  ctm_val_t result;
} ctm_par_thunk_task_t;

static void ctm_par_thunk_run(ctm_par_task_t* base) {
  ctm_par_thunk_task_t* t = (ctm_par_thunk_task_t*)base;
  t->result = ctm_call_indirect(t->fn, 0, NULL);
}

ctm_val_t ctm_op_parJoin(ctm_val_t left_fn, ctm_val_t right_fn, ctm_val_t io) {
  ctm_conc_require_io(io, "std:parJoin");
  ctm_mark_shared(left_fn);
  ctm_mark_shared(right_fn);
  (void)ctm_par_pool_ensure_started();

  ctm_par_thunk_task_t right_task;
  right_task.base.run = ctm_par_thunk_run;
  right_task.fn = right_fn;
  right_task.result = CTM_NULL_SLOT;
  ctm_par_submit(&right_task.base);

  ctm_val_t left_val = ctm_call_indirect(left_fn, 0, NULL);
  ctm_dec(left_fn);

  ctm_par_await(&right_task.base);
  ctm_dec(right_fn);

  ctm_val_t slots[3] = { left_val, right_task.result, CTM_IO };
  return ctm_alloc_record(3, slots);
}

typedef struct {
  ctm_par_task_t base;
  ctm_val_t fn;
  ctm_val_t slice;
  ctm_val_t result;
} ctm_par_split_task_t;

static void ctm_par_split_run(ctm_par_task_t* base) {
  ctm_par_split_task_t* t = (ctm_par_split_task_t*)base;
  t->result = ctm_call_indirect(t->fn, 1, &t->slice);
}

ctm_val_t ctm_op_parSplit(ctm_val_t n_val, ctm_val_t m_val, ctm_val_t arr_val,
                          ctm_val_t left_fn, ctm_val_t right_fn, ctm_val_t io) {
  ctm_conc_require_io(io, "std:parSplit");
  if (!ctm_is_ptr(arr_val) || ctm_as_ptr(arr_val)->kind != CTM_OBJ_MUT_ARRAY) {
    ctm_trap("expected MutArray in std:parSplit");
  }
  ctm_array_t* arr = (ctm_array_t*)ctm_as_ptr(arr_val);
  uint64_t n = 0ULL;
  uint64_t m = 0ULL;
  if (!ctm_nat_to_u64_checked(n_val, &n) || !ctm_nat_to_u64_checked(m_val, &m) ||
      n > (uint64_t)arr->hdr.size || m > (uint64_t)arr->hdr.size - n ||
      n + m != (uint64_t)arr->hdr.size) {
    ctm_trap("parSplit lengths do not match MutArray length");
  }

  ctm_mark_shared(arr_val);
  ctm_mark_shared(left_fn);
  ctm_mark_shared(right_fn);
  (void)ctm_par_pool_ensure_started();

  ctm_inc(arr_val, 2);
  ctm_val_t slice1 = ctm_alloc_mut_slice(arr_val, 0U, (uint32_t)n);
  ctm_val_t slice2 = ctm_alloc_mut_slice(arr_val, (uint32_t)n, (uint32_t)m);

  ctm_par_split_task_t right_task;
  right_task.base.run = ctm_par_split_run;
  right_task.fn = right_fn;
  right_task.slice = slice2;
  right_task.result = CTM_NULL_SLOT;
  ctm_par_submit(&right_task.base);

  ctm_val_t rec1 = ctm_call_indirect(left_fn, 1, &slice1);
  ctm_dec(left_fn);

  ctm_par_await(&right_task.base);
  ctm_dec(right_fn);
  ctm_val_t rec2 = right_task.result;

  ctm_val_t r1 = ctm_proj(rec1, 0);
  ctm_inc(r1, 1);
  ctm_dec(rec1);

  ctm_val_t r2 = ctm_proj(rec2, 0);
  ctm_inc(r2, 1);
  ctm_dec(rec2);

  (void)ctm_mut_array_is_unique(arr);

  ctm_val_t slots[4] = { arr_val, r1, r2, CTM_IO };
  return ctm_alloc_record(4, slots);
}

typedef struct {
  _Atomic uint64_t next_block;
  uint64_t num_blocks;
  ctm_val_t init_fn;
  ctm_val_t step_fn;
} ctm_par_for_shared_t;

typedef struct {
  ctm_par_task_t base;
  ctm_par_for_shared_t* shared;
  bool has_state;
  ctm_val_t result;
} ctm_par_for_task_t;

static void ctm_par_for_run(ctm_par_task_t* base) {
  ctm_par_for_task_t* t = (ctm_par_for_task_t*)base;
  ctm_par_for_shared_t* sh = t->shared;
  bool has_state = false;
  ctm_val_t state = CTM_NULL_SLOT;
  for (;;) {
    uint64_t blk = atomic_fetch_add_explicit(&sh->next_block, 1ULL, memory_order_relaxed);
    if (blk >= sh->num_blocks) {
      break;
    }
    if (!has_state) {
      state = ctm_call_indirect(sh->init_fn, 0, NULL);
      has_state = true;
    }
    ctm_val_t args[2] = { state, ctm_make_fin(blk) };
    state = ctm_call_indirect(sh->step_fn, 2, args);
  }
  t->has_state = has_state;
  t->result = state;
}

ctm_val_t ctm_op_parForBlocks(ctm_val_t num_blocks_val, ctm_val_t init_fn,
                              ctm_val_t step_fn, ctm_val_t io) {
  ctm_conc_require_io(io, "std:parForBlocks");
  uint64_t num_blocks = 0ULL;
  if (!ctm_nat_to_u64_checked(num_blocks_val, &num_blocks)) {
    ctm_trap("parForBlocks numBlocks out of range");
  }
  if (num_blocks == 0ULL) {
    ctm_val_t slots[2] = { ctm_make_nil(), CTM_IO };
    return ctm_alloc_record(2, slots);
  }

  ctm_mark_shared(init_fn);
  ctm_mark_shared(step_fn);
  uint32_t total = ctm_par_pool_ensure_started();
  uint32_t k = (num_blocks < (uint64_t)total) ? (uint32_t)num_blocks : total;
  if (k == 0U) {
    k = 1U;
  }
  if (k > 64U) {
    k = 64U;
  }

  ctm_par_for_shared_t shared;
  atomic_init(&shared.next_block, 0ULL);
  shared.num_blocks = num_blocks;
  shared.init_fn = init_fn;
  shared.step_fn = step_fn;

  ctm_par_for_task_t tasks[64];
  for (uint32_t i = 0; i < k; i++) {
    tasks[i].base.run = ctm_par_for_run;
    tasks[i].shared = &shared;
    tasks[i].has_state = false;
    tasks[i].result = CTM_NULL_SLOT;
  }

  for (uint32_t i = 1; i < k; i++) {
    ctm_par_submit(&tasks[i].base);
  }
  ctm_par_for_run(&tasks[0].base);
  for (uint32_t i = 1; i < k; i++) {
    ctm_par_await(&tasks[i].base);
  }

  ctm_val_t list = ctm_make_nil();
  for (uint32_t i = k; i > 0U; i--) {
    if (tasks[i - 1U].has_state) {
      list = ctm_make_cons(tasks[i - 1U].result, list);
    }
  }
  ctm_val_t slots[2] = { list, CTM_IO };
  return ctm_alloc_record(2, slots);
}
