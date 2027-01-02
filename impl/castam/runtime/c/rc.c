#define _POSIX_C_SOURCE 200809L

#include "castam_rt.h"

#include <pthread.h>
#include <stdlib.h>
#include <string.h>

_Atomic int64_t ctm_live_objects = 0;
_Thread_local int ctm_tail_budget = 64;
_Thread_local ctm_tail_t ctm_tls_tail = { NULL, 0, { 0 }, NULL };
int ctm_exit_code = 0;

/* Static immortal singletons for common 0-slot constructors. */
static struct {
  ctm_obj_t hdr;
  int64_t int_tag;
  const char* str_tag;
  const char* name;
  const char* unique_id;
} ctm_singleton_none = {
  .hdr = { .rc_flags = CTM_FLAG_IMMORTAL | 1ULL, .kind = CTM_OBJ_CTOR, .subkind = CTM_TAG_KIND_INT, .arity = 0, .size = 0 },
  .int_tag = 0,
  .str_tag = NULL,
  .name = "None",
  .unique_id = NULL
};

static struct {
  ctm_obj_t hdr;
  int64_t int_tag;
  const char* str_tag;
  const char* name;
  const char* unique_id;
} ctm_singleton_nil = {
  .hdr = { .rc_flags = CTM_FLAG_IMMORTAL | 1ULL, .kind = CTM_OBJ_CTOR, .subkind = CTM_TAG_KIND_INT, .arity = 0, .size = 0 },
  .int_tag = 1,
  .str_tag = NULL,
  .name = "Nil",
  .unique_id = NULL
};

noreturn void ctm_trap(const char* msg) {
  if (msg != NULL) {
    (void)fwrite(msg, 1, strlen(msg), stderr);
    (void)fputc('\n', stderr);
  } else {
    (void)fputs("runtime trap\n", stderr);
  }
  (void)fflush(stderr);
  exit(1);
}

void ctm_check_leaks_on_exit(void) {
  const char* check = getenv("CTM_CHECK_LEAKS");
  if (check != NULL && strcmp(check, "1") == 0) {
    int64_t live = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
    if (live != 0) {
      (void)fprintf(stderr, "memory leak: %lld live object(s)\n", (long long)live);
      (void)fflush(stderr);
      exit(99);
    }
  }
}

void* ctm_alloc_obj(size_t bytes, uint8_t kind, uint8_t subkind, uint16_t arity, uint32_t size) {
  void* mem = malloc(bytes);
  if (mem == NULL) {
    ctm_trap("out of memory");
  }
  if (((uintptr_t)mem & 7U) != 0U) {
    free(mem);
    ctm_trap("unaligned heap allocation");
  }
  ctm_obj_t* obj = (ctm_obj_t*)mem;
  atomic_init(&obj->rc_flags, 1ULL);
  obj->kind = kind;
  obj->subkind = subkind;
  obj->arity = arity;
  obj->size = size;
  atomic_fetch_add_explicit(&ctm_live_objects, 1, memory_order_relaxed);
  return mem;
}

void* ctm_alloc_obj_aligned(size_t alignment, size_t bytes, uint8_t kind,
                            uint8_t subkind, uint16_t arity, uint32_t size) {
  void* mem = NULL;
  if (posix_memalign(&mem, alignment, bytes) != 0 || mem == NULL) {
    ctm_trap("out of memory");
  }
  if (((uintptr_t)mem & 7U) != 0U) {
    free(mem);
    ctm_trap("unaligned heap allocation");
  }
  ctm_obj_t* obj = (ctm_obj_t*)mem;
  atomic_init(&obj->rc_flags, 1ULL);
  obj->kind = kind;
  obj->subkind = subkind;
  obj->arity = arity;
  obj->size = size;
  atomic_fetch_add_explicit(&ctm_live_objects, 1, memory_order_relaxed);
  return mem;
}

void ctm_inc_slow(ctm_obj_t* obj, uint64_t count) {
  uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
  if (rf & CTM_FLAG_IMMORTAL) {
    return;
  }
  atomic_fetch_add_explicit(&obj->rc_flags, count, memory_order_relaxed);
}

void ctm_dec_slow(ctm_obj_t* obj) {
  uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
  if (rf & CTM_FLAG_IMMORTAL) {
    return;
  }
  uint64_t prev = atomic_fetch_sub_explicit(&obj->rc_flags, 1ULL, memory_order_acq_rel);
  uint64_t rc = prev & CTM_RC_MASK;
  if (rc == 0) {
    ctm_trap("double free");
  }
  if (rc == 1) {
    ctm_free_obj(obj);
  }
}

void ctm_free_obj(ctm_obj_t* obj) {
  while (obj != NULL) {
    ctm_val_t tail = CTM_NULL_SLOT;
    uint32_t i;
    switch (obj->kind) {
      case CTM_OBJ_CTOR: {
        ctm_ctor_t* c = (ctm_ctor_t*)obj;
        uint32_t n = obj->size;
        if (n > 0) {
          for (i = 0; i + 1 < n; i++) {
            ctm_dec(c->slots[i]);
          }
          tail = c->slots[n - 1];
        }
        break;
      }
      case CTM_OBJ_RECORD: {
        ctm_record_t* r = (ctm_record_t*)obj;
        uint32_t n = obj->size;
        if (n > 0) {
          for (i = 0; i + 1 < n; i++) {
            ctm_dec(r->slots[i]);
          }
          tail = r->slots[n - 1];
        }
        break;
      }
      case CTM_OBJ_CLOSURE: {
        ctm_closure_t* cl = (ctm_closure_t*)obj;
        uint32_t n = obj->size;
        if (n > 0) {
          for (i = 0; i + 1 < n; i++) {
            ctm_dec(cl->env[i]);
          }
          tail = cl->env[n - 1];
        }
        break;
      }
      case CTM_OBJ_ARRAY:
      case CTM_OBJ_MUT_ARRAY: {
        if (obj->subkind == CTM_ARR_BOXED) {
          ctm_array_t* a = (ctm_array_t*)obj;
          uint32_t n = obj->size;
          if (n > 0) {
            for (i = 0; i + 1 < n; i++) {
              ctm_dec(a->elems[i]);
            }
            tail = a->elems[n - 1];
          }
        }
        break;
      }
      case CTM_OBJ_READ_SLICE: {
        ctm_read_slice_t* rs = (ctm_read_slice_t*)obj;
        tail = rs->backing;
        break;
      }
      case CTM_OBJ_MUT_SLICE: {
        ctm_mut_slice_t* ms = (ctm_mut_slice_t*)obj;
        tail = ms->backing;
        break;
      }
      case CTM_OBJ_HANDLE: {
        ctm_handle_t* h = (ctm_handle_t*)obj;
        if (!h->is_standard && !h->closed && h->fp != NULL) {
          if (h->hdr.subkind == CTM_HANDLE_WRITER) {
            (void)fflush(h->fp);
          }
          (void)fclose(h->fp);
          h->closed = 1;
          h->fp = NULL;
        }
        break;
      }
      case CTM_OBJ_ACTOR:
        ctm_actor_handle_free(obj);
        break;
      case CTM_OBJ_JOIN:
        ctm_join_handle_free(obj);
        break;
      case CTM_OBJ_SENDER:
        ctm_sender_free(obj);
        break;
      case CTM_OBJ_RECEIVER:
        ctm_receiver_free(obj);
        break;
      case CTM_OBJ_STRING:
      case CTM_OBJ_BIGINT:
      case CTM_OBJ_BIGNAT:
      case CTM_OBJ_FLOAT:
      case CTM_OBJ_SEED:
      case CTM_OBJ_SIMD:
      case CTM_OBJ_ATOMIC_BOOL:
      case CTM_OBJ_ATOMIC_U64:
      case CTM_OBJ_SLOT_TOKEN:
        break;
      default:
        ctm_trap("corrupt heap object kind in ctm_free_obj");
    }

    atomic_fetch_sub_explicit(&ctm_live_objects, 1, memory_order_relaxed);
    free(obj);
    obj = NULL;

    if (ctm_is_ptr(tail)) {
      ctm_obj_t* next = ctm_as_ptr(tail);
      uint64_t rf = atomic_load_explicit(&next->rc_flags, memory_order_relaxed);
      if (!(rf & CTM_FLAG_IMMORTAL)) {
        if (!(rf & CTM_FLAG_SHARED)) {
          if (rf > 1) {
            atomic_store_explicit(&next->rc_flags, rf - 1, memory_order_relaxed);
          } else if (rf == 0) {
            ctm_trap("double free");
          } else {
            obj = next;
          }
        } else {
          uint64_t prev = atomic_fetch_sub_explicit(&next->rc_flags, 1ULL, memory_order_acq_rel);
          uint64_t rc = prev & CTM_RC_MASK;
          if (rc == 0) {
            ctm_trap("double free");
          }
          if (rc == 1) {
            obj = next;
          }
        }
      }
    }
  }
}

void ctm_mark_shared(ctm_val_t v) {
  while (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
      ctm_trap("mark-shared on reset slot token");
    }
    uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
    if (rf & (CTM_FLAG_IMMORTAL | CTM_FLAG_SHARED)) {
      return;
    }
    uint64_t prev = atomic_fetch_or_explicit(&obj->rc_flags, CTM_FLAG_SHARED, memory_order_relaxed);
    if (prev & (CTM_FLAG_IMMORTAL | CTM_FLAG_SHARED)) {
      return;
    }

    ctm_val_t tail = CTM_NULL_SLOT;
    uint32_t i;
    switch (obj->kind) {
      case CTM_OBJ_CTOR: {
        ctm_ctor_t* c = (ctm_ctor_t*)obj;
        if (obj->size > 0) {
          for (i = 0; i + 1 < obj->size; i++) {
            ctm_mark_shared(c->slots[i]);
          }
          tail = c->slots[obj->size - 1];
        }
        break;
      }
      case CTM_OBJ_RECORD: {
        ctm_record_t* r = (ctm_record_t*)obj;
        if (obj->size > 0) {
          for (i = 0; i + 1 < obj->size; i++) {
            ctm_mark_shared(r->slots[i]);
          }
          tail = r->slots[obj->size - 1];
        }
        break;
      }
      case CTM_OBJ_CLOSURE: {
        ctm_closure_t* cl = (ctm_closure_t*)obj;
        if (obj->size > 0) {
          for (i = 0; i + 1 < obj->size; i++) {
            ctm_mark_shared(cl->env[i]);
          }
          tail = cl->env[obj->size - 1];
        }
        break;
      }
      case CTM_OBJ_ARRAY:
      case CTM_OBJ_MUT_ARRAY: {
        if (obj->subkind == CTM_ARR_BOXED) {
          ctm_array_t* a = (ctm_array_t*)obj;
          if (obj->size > 0) {
            for (i = 0; i + 1 < obj->size; i++) {
              ctm_mark_shared(a->elems[i]);
            }
            tail = a->elems[obj->size - 1];
          }
        }
        break;
      }
      case CTM_OBJ_READ_SLICE: {
        ctm_read_slice_t* rs = (ctm_read_slice_t*)obj;
        tail = rs->backing;
        break;
      }
      case CTM_OBJ_MUT_SLICE: {
        ctm_mut_slice_t* ms = (ctm_mut_slice_t*)obj;
        tail = ms->backing;
        break;
      }
      case CTM_OBJ_ACTOR:
      case CTM_OBJ_JOIN:
      case CTM_OBJ_SENDER:
      case CTM_OBJ_RECEIVER:
      case CTM_OBJ_ATOMIC_BOOL:
      case CTM_OBJ_ATOMIC_U64:
      default:
        break;
    }
    v = tail;
  }
}

void ctm_mark_immortal(ctm_val_t v) {
  while (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
      ctm_trap("mark-immortal on reset slot token");
    }
    uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
    if (rf & CTM_FLAG_IMMORTAL) {
      return;
    }
    uint64_t prev = atomic_fetch_or_explicit(&obj->rc_flags, CTM_FLAG_IMMORTAL, memory_order_relaxed);
    if (prev & CTM_FLAG_IMMORTAL) {
      return;
    }
    atomic_fetch_sub_explicit(&ctm_live_objects, 1, memory_order_relaxed);

    ctm_val_t tail = CTM_NULL_SLOT;
    uint32_t i;
    switch (obj->kind) {
      case CTM_OBJ_CTOR: {
        ctm_ctor_t* c = (ctm_ctor_t*)obj;
        if (obj->size > 0) {
          for (i = 0; i + 1 < obj->size; i++) {
            ctm_mark_immortal(c->slots[i]);
          }
          tail = c->slots[obj->size - 1];
        }
        break;
      }
      case CTM_OBJ_RECORD: {
        ctm_record_t* r = (ctm_record_t*)obj;
        if (obj->size > 0) {
          for (i = 0; i + 1 < obj->size; i++) {
            ctm_mark_immortal(r->slots[i]);
          }
          tail = r->slots[obj->size - 1];
        }
        break;
      }
      case CTM_OBJ_CLOSURE: {
        ctm_closure_t* cl = (ctm_closure_t*)obj;
        if (obj->size > 0) {
          for (i = 0; i + 1 < obj->size; i++) {
            ctm_mark_immortal(cl->env[i]);
          }
          tail = cl->env[obj->size - 1];
        }
        break;
      }
      case CTM_OBJ_ARRAY:
      case CTM_OBJ_MUT_ARRAY: {
        if (obj->subkind == CTM_ARR_BOXED) {
          ctm_array_t* a = (ctm_array_t*)obj;
          if (obj->size > 0) {
            for (i = 0; i + 1 < obj->size; i++) {
              ctm_mark_immortal(a->elems[i]);
            }
            tail = a->elems[obj->size - 1];
          }
        }
        break;
      }
      case CTM_OBJ_READ_SLICE: {
        ctm_read_slice_t* rs = (ctm_read_slice_t*)obj;
        tail = rs->backing;
        break;
      }
      case CTM_OBJ_MUT_SLICE: {
        ctm_mut_slice_t* ms = (ctm_mut_slice_t*)obj;
        tail = ms->backing;
        break;
      }
      case CTM_OBJ_ACTOR:
      case CTM_OBJ_JOIN:
      case CTM_OBJ_SENDER:
      case CTM_OBJ_RECEIVER:
      case CTM_OBJ_ATOMIC_BOOL:
      case CTM_OBJ_ATOMIC_U64:
      default:
        break;
    }
    v = tail;
  }
}

ctm_val_t ctm_alloc_ctor(uint8_t tag_kind, int64_t int_tag, const char* str_tag,
                         const char* name, const char* unique_id,
                         uint32_t nslots, const ctm_val_t* slots) {
  size_t bytes = sizeof(ctm_ctor_t) + (size_t)nslots * sizeof(ctm_val_t);
  ctm_ctor_t* c = (ctm_ctor_t*)ctm_alloc_obj(bytes, CTM_OBJ_CTOR, tag_kind, 0, nslots);
  c->int_tag = int_tag;
  c->str_tag = str_tag;
  c->name = name;
  c->unique_id = unique_id;
  if (nslots > 0 && slots != NULL) {
    memcpy(c->slots, slots, (size_t)nslots * sizeof(ctm_val_t));
  }
  return ctm_from_ptr(c);
}

ctm_val_t ctm_alloc_record(uint32_t nslots, const ctm_val_t* slots) {
  size_t bytes = sizeof(ctm_record_t) + (size_t)nslots * sizeof(ctm_val_t);
  ctm_record_t* r = (ctm_record_t*)ctm_alloc_obj(bytes, CTM_OBJ_RECORD, 0, 0, nslots);
  if (nslots > 0 && slots != NULL) {
    memcpy(r->slots, slots, (size_t)nslots * sizeof(ctm_val_t));
  }
  return ctm_from_ptr(r);
}

ctm_val_t ctm_reset_ctor(ctm_val_t v, uint32_t expected_slots) {
  if (expected_slots == 0) {
    ctm_trap("reset expected_slots must be >= 1");
  }
  if (!ctm_is_ptr(v)) {
    return CTM_NULL_SLOT;
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("reset on reset slot token");
  }
  uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
  if (!(rf & CTM_FLAG_IMMORTAL) && (rf & CTM_RC_MASK) == 1ULL &&
      obj->kind == CTM_OBJ_CTOR && obj->size == expected_slots) {
    if (rf & CTM_FLAG_SHARED) {
      atomic_thread_fence(memory_order_acquire);
      atomic_store_explicit(&obj->rc_flags, 1ULL, memory_order_relaxed);
    }
    /* Transition header before decrementing child slots. */
    obj->kind = CTM_OBJ_SLOT_TOKEN;
    obj->subkind = 0;
    ctm_ctor_t* c = (ctm_ctor_t*)obj;
    for (uint32_t i = 0; i < expected_slots; i++) {
      ctm_dec(c->slots[i]);
    }
    return v;
  }
  ctm_dec(v);
  return CTM_NULL_SLOT;
}

ctm_val_t ctm_reset_record(ctm_val_t v, uint32_t expected_slots) {
  if (expected_slots == 0) {
    ctm_trap("reset-record expected_slots must be >= 1");
  }
  if (!ctm_is_ptr(v)) {
    return CTM_NULL_SLOT;
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("reset-record on reset slot token");
  }
  uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
  if (!(rf & CTM_FLAG_IMMORTAL) && (rf & CTM_RC_MASK) == 1ULL &&
      obj->kind == CTM_OBJ_RECORD && obj->size == expected_slots) {
    if (rf & CTM_FLAG_SHARED) {
      atomic_thread_fence(memory_order_acquire);
      atomic_store_explicit(&obj->rc_flags, 1ULL, memory_order_relaxed);
    }
    /* Transition header before decrementing child slots. */
    obj->kind = CTM_OBJ_SLOT_TOKEN;
    obj->subkind = 1;
    ctm_record_t* r = (ctm_record_t*)obj;
    for (uint32_t i = 0; i < expected_slots; i++) {
      ctm_dec(r->slots[i]);
    }
    return v;
  }
  ctm_dec(v);
  return CTM_NULL_SLOT;
}

ctm_val_t ctm_reuse_ctor(ctm_val_t slot, uint8_t tag_kind, int64_t int_tag,
                         const char* str_tag, const char* name,
                         const char* unique_id, uint32_t nslots,
                         const ctm_val_t* slots) {
  if (slot == CTM_NULL_SLOT) {
    return ctm_alloc_ctor(tag_kind, int_tag, str_tag, name, unique_id, nslots, slots);
  }
  if (!ctm_is_ptr(slot)) {
    ctm_trap("reuse on non-slot value");
  }
  ctm_obj_t* obj = ctm_as_ptr(slot);
  if (obj->kind != CTM_OBJ_SLOT_TOKEN || obj->subkind != 0 || obj->size != nslots) {
    ctm_trap("reuse ctor slot kind or arity mismatch");
  }
  atomic_store_explicit(&obj->rc_flags, 1ULL, memory_order_relaxed);
  obj->kind = CTM_OBJ_CTOR;
  obj->subkind = tag_kind;
  ctm_ctor_t* c = (ctm_ctor_t*)obj;
  c->int_tag = int_tag;
  c->str_tag = str_tag;
  c->name = name;
  c->unique_id = unique_id;
  if (nslots > 0 && slots != NULL) {
    memcpy(c->slots, slots, (size_t)nslots * sizeof(ctm_val_t));
  }
  return slot;
}

ctm_val_t ctm_reuse_record(ctm_val_t slot, uint32_t nslots, const ctm_val_t* slots) {
  if (slot == CTM_NULL_SLOT) {
    return ctm_alloc_record(nslots, slots);
  }
  if (!ctm_is_ptr(slot)) {
    ctm_trap("reuse-record on non-slot value");
  }
  ctm_obj_t* obj = ctm_as_ptr(slot);
  if (obj->kind != CTM_OBJ_SLOT_TOKEN || obj->subkind != 1 || obj->size != nslots) {
    ctm_trap("reuse record slot kind or arity mismatch");
  }
  atomic_store_explicit(&obj->rc_flags, 1ULL, memory_order_relaxed);
  obj->kind = CTM_OBJ_RECORD;
  obj->subkind = 0;
  ctm_record_t* r = (ctm_record_t*)obj;
  if (nslots > 0 && slots != NULL) {
    memcpy(r->slots, slots, (size_t)nslots * sizeof(ctm_val_t));
  }
  return slot;
}

ctm_val_t ctm_proj(ctm_val_t rec, uint32_t slot) {
  if (!ctm_is_ptr(rec)) {
    ctm_trap("projection on non-record value");
  }
  ctm_obj_t* obj = ctm_as_ptr(rec);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("projection on reset slot token");
  }
  if (obj->kind != CTM_OBJ_RECORD) {
    ctm_trap("projection on non-record value");
  }
  if (slot >= obj->size) {
    ctm_trap("record projection out of bounds");
  }
  return ((ctm_record_t*)obj)->slots[slot];
}

ctm_val_t ctm_ctor_slot(ctm_val_t ctor, uint32_t slot) {
  if (!ctm_is_ptr(ctor)) {
    ctm_trap("ctor slot access on non-ctor value");
  }
  ctm_obj_t* obj = ctm_as_ptr(ctor);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("ctor slot access on reset slot token");
  }
  if (obj->kind != CTM_OBJ_CTOR) {
    ctm_trap("ctor slot access on non-ctor value");
  }
  if (slot >= obj->size) {
    ctm_trap("ctor slot out of bounds");
  }
  return ((ctm_ctor_t*)obj)->slots[slot];
}

bool ctm_ctor_matches(ctm_val_t scrut, uint8_t tag_kind, int64_t int_tag,
                      const char* str_tag, const char* name,
                      const char* unique_id) {
  if (!ctm_is_ptr(scrut)) {
    return false;
  }
  ctm_obj_t* obj = ctm_as_ptr(scrut);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("case scrutinee cannot be reset slot token");
  }
  if (obj->kind != CTM_OBJ_CTOR) {
    return false;
  }
  ctm_ctor_t* c = (ctm_ctor_t*)obj;
  if (unique_id != NULL && c->unique_id != NULL && strcmp(unique_id, c->unique_id) == 0) {
    return true;
  }
  if (c->hdr.subkind != tag_kind) {
    return false;
  }
  if (tag_kind == CTM_TAG_KIND_INT) {
    if (c->int_tag != int_tag) {
      return false;
    }
  } else if (tag_kind == CTM_TAG_KIND_STR) {
    if (str_tag == NULL || c->str_tag == NULL || strcmp(str_tag, c->str_tag) != 0) {
      return false;
    }
  } else if (tag_kind != CTM_TAG_KIND_UNIT) {
    return false;
  }
  if (name == NULL || c->name == NULL) {
    return true;
  }
  return strcmp(name, c->name) == 0;
}

ctm_val_t ctm_alloc_closure(ctm_apply_fn_t apply_fn, uint32_t fn_arity,
                            uint32_t env_len, const ctm_val_t* env) {
  if (fn_arity > UINT16_MAX) {
    ctm_trap("closure arity exceeds UINT16_MAX");
  }
  size_t bytes = sizeof(ctm_closure_t) + (size_t)env_len * sizeof(ctm_val_t);
  ctm_closure_t* cl = (ctm_closure_t*)ctm_alloc_obj(
      bytes, CTM_OBJ_CLOSURE, 0, (uint16_t)fn_arity, env_len);
  cl->apply_fn = apply_fn;
  if (env_len > 0 && env != NULL) {
    memcpy(cl->env, env, (size_t)env_len * sizeof(ctm_val_t));
  }
  return ctm_from_ptr(cl);
}

static ctm_closure_t* ctm_expect_closure(ctm_val_t callee) {
  if (!ctm_is_ptr(callee)) {
    ctm_trap("indirect call on non-closure value");
  }
  ctm_obj_t* obj = ctm_as_ptr(callee);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("indirect call on reset slot token");
  }
  if (obj->kind != CTM_OBJ_CLOSURE) {
    ctm_trap("indirect call on non-closure value");
  }
  return (ctm_closure_t*)obj;
}

#if defined(__GNUC__) || defined(__clang__)
#define CTM_NOINLINE __attribute__((noinline))
#else
#define CTM_NOINLINE
#endif

static ctm_val_t ctm_call_indirect_impl(ctm_val_t callee, uint32_t argc,
                                        const ctm_val_t* args, bool is_tail);

static CTM_NOINLINE ctm_val_t ctm_call_indirect_exact_heap(
    ctm_val_t callee, ctm_closure_t* cl, uint32_t env_len, uint32_t argc,
    const ctm_val_t* args, uint32_t actual, bool is_tail) {
  ctm_val_t* buf = (ctm_val_t*)malloc((size_t)actual * sizeof(ctm_val_t));
  if (buf == NULL) {
    ctm_trap("out of memory in indirect call");
  }
  if (env_len > 0) {
    memcpy(buf, cl->env, (size_t)env_len * sizeof(ctm_val_t));
  }
  if (argc > 0) {
    memcpy(buf + env_len, args, (size_t)argc * sizeof(ctm_val_t));
  }
  ctm_apply_fn_t fn = cl->apply_fn;
  if (is_tail) {
    ctm_dec(callee);
  }
  ctm_val_t res;
  if (is_tail) {
    if (ctm_tail_budget > 0) {
      ctm_tail_budget--;
      res = fn(buf);
    } else {
      res = ctm_bounce_v(fn, actual, buf);
    }
  } else {
    res = fn(buf);
  }
  free(buf);
  return is_tail ? res : ctm_resolve(res);
}

static CTM_NOINLINE ctm_val_t ctm_call_indirect_oversat(
    ctm_val_t callee, ctm_closure_t* cl, uint32_t expected, uint32_t env_len,
    uint32_t argc, const ctm_val_t* args, bool is_tail) {
  /* Over-saturated call: copy remaining args locally before evaluating first step. */
  uint32_t need = expected - env_len;
  uint32_t rem_argc = argc - need;
  ctm_val_t rem_inline[8];
  ctm_val_t* rem_buf = rem_inline;
  if (rem_argc > 8) {
    rem_buf = (ctm_val_t*)malloc((size_t)rem_argc * sizeof(ctm_val_t));
    if (rem_buf == NULL) {
      ctm_trap("out of memory in over-saturated indirect call");
    }
  }
  memcpy(rem_buf, args + need, (size_t)rem_argc * sizeof(ctm_val_t));

  for (uint32_t i = 0; i < env_len; i++) {
    ctm_inc(cl->env[i], 1);
  }
  ctm_val_t step_inline[8];
  ctm_val_t* step_buf = step_inline;
  if (expected > 8) {
    step_buf = (ctm_val_t*)malloc((size_t)expected * sizeof(ctm_val_t));
    if (step_buf == NULL) {
      if (rem_buf != rem_inline) {
        free(rem_buf);
      }
      ctm_trap("out of memory in over-saturated indirect call");
    }
  }
  if (env_len > 0) {
    memcpy(step_buf, cl->env, (size_t)env_len * sizeof(ctm_val_t));
  }
  if (need > 0) {
    memcpy(step_buf + env_len, args, (size_t)need * sizeof(ctm_val_t));
  }

  ctm_apply_fn_t fn = cl->apply_fn;
  if (is_tail) {
    ctm_dec(callee);
  }
  ctm_val_t mid = fn(step_buf);
  if (step_buf != step_inline) {
    free(step_buf);
  }
  mid = ctm_resolve(mid);

  ctm_val_t res = ctm_call_indirect_impl(mid, rem_argc, rem_buf, is_tail);
  if (rem_buf != rem_inline) {
    free(rem_buf);
  }
  if (!is_tail) {
    ctm_dec(mid);
  }
  return res;
}

static ctm_val_t ctm_call_indirect_impl(ctm_val_t callee, uint32_t argc,
                                        const ctm_val_t* args, bool is_tail) {
  ctm_closure_t* cl = ctm_expect_closure(callee);
  uint32_t expected = (uint32_t)cl->hdr.arity;
  uint32_t env_len = cl->hdr.size;
  if (env_len > expected) {
    ctm_trap("corrupt closure: env_len exceeds arity");
  }
  uint64_t actual64 = (uint64_t)env_len + (uint64_t)argc;
  if (actual64 > UINT32_MAX) {
    ctm_trap("indirect call argument count overflow");
  }
  uint32_t actual = (uint32_t)actual64;

  if (actual < expected) {
    if (argc == 0) {
      if (!is_tail) {
        ctm_inc(callee, 1);
      }
      return callee;
    }
    for (uint32_t i = 0; i < env_len; i++) {
      ctm_inc(cl->env[i], 1);
    }
    size_t bytes = sizeof(ctm_closure_t) + (size_t)actual * sizeof(ctm_val_t);
    ctm_closure_t* next_cl = (ctm_closure_t*)ctm_alloc_obj(
        bytes, CTM_OBJ_CLOSURE, 0, cl->hdr.arity, actual);
    next_cl->apply_fn = cl->apply_fn;
    if (env_len > 0) {
      memcpy(next_cl->env, cl->env, (size_t)env_len * sizeof(ctm_val_t));
    }
    memcpy(next_cl->env + env_len, args, (size_t)argc * sizeof(ctm_val_t));
    if (is_tail) {
      ctm_dec(callee);
    }
    return ctm_from_ptr(next_cl);
  }

  if (actual == expected) {
    if (env_len == 0) {
      ctm_apply_fn_t fn = cl->apply_fn;
      if (is_tail) {
        ctm_dec(callee);
        if (ctm_tail_budget > 0) {
          ctm_tail_budget--;
          return fn(args);
        }
        return ctm_bounce_v(fn, argc, args);
      }
      return ctm_resolve(fn(args));
    }
    for (uint32_t i = 0; i < env_len; i++) {
      ctm_inc(cl->env[i], 1);
    }
    if (actual > 8) {
      return ctm_call_indirect_exact_heap(callee, cl, env_len, argc, args, actual, is_tail);
    }
    ctm_val_t small_buf[8];
    memcpy(small_buf, cl->env, (size_t)env_len * sizeof(ctm_val_t));
    if (argc > 0) {
      memcpy(small_buf + env_len, args, (size_t)argc * sizeof(ctm_val_t));
    }
    ctm_apply_fn_t fn = cl->apply_fn;
    if (is_tail) {
      ctm_dec(callee);
      if (ctm_tail_budget > 0) {
        ctm_tail_budget--;
        return fn(small_buf);
      }
      return ctm_bounce_v(fn, actual, small_buf);
    }
    return ctm_resolve(fn(small_buf));
  }

  return ctm_call_indirect_oversat(callee, cl, expected, env_len, argc, args, is_tail);
}

ctm_val_t ctm_call_indirect(ctm_val_t callee, uint32_t argc, const ctm_val_t* args) {
  return ctm_call_indirect_impl(callee, argc, args, false);
}

ctm_val_t ctm_tail_call_indirect(ctm_val_t callee, uint32_t argc, const ctm_val_t* args) {
  return ctm_call_indirect_impl(callee, argc, args, true);
}

ctm_val_t ctm_bounce_v(ctm_apply_fn_t fn, uint32_t argc, const ctm_val_t* argv) {
  ctm_tls_tail.fn = fn;
  ctm_tls_tail.argc = argc;
  if (argc <= 64) {
    if (argc > 0) {
      memcpy(ctm_tls_tail.inline_args, argv, (size_t)argc * sizeof(ctm_val_t));
    }
    ctm_tls_tail.heap_args = NULL;
  } else {
    ctm_val_t* buf = (ctm_val_t*)malloc((size_t)argc * sizeof(ctm_val_t));
    if (buf == NULL) {
      ctm_trap("out of memory in ctm_bounce_v");
    }
    memcpy(buf, argv, (size_t)argc * sizeof(ctm_val_t));
    ctm_tls_tail.heap_args = buf;
  }
  return CTM_BOUNCE;
}

ctm_val_t ctm_resolve_slow(ctm_val_t v) {
  int saved_budget = ctm_tail_budget;
  while (v == CTM_BOUNCE) {
    ctm_apply_fn_t fn = ctm_tls_tail.fn;
    uint32_t argc = ctm_tls_tail.argc;
    ctm_val_t* heap_buf = ctm_tls_tail.heap_args;
    ctm_val_t local_buf[64];
    const ctm_val_t* call_args;

    ctm_tls_tail.fn = NULL;
    ctm_tls_tail.argc = 0;
    ctm_tls_tail.heap_args = NULL;

    if (heap_buf != NULL) {
      call_args = heap_buf;
    } else {
      if (argc > 0) {
        memcpy(local_buf, ctm_tls_tail.inline_args, (size_t)argc * sizeof(ctm_val_t));
      }
      call_args = local_buf;
    }

    ctm_tail_budget = 64;
    v = fn(call_args);
    if (heap_buf != NULL) {
      free(heap_buf);
    }
  }
  ctm_tail_budget = saved_budget;
  return v;
}

static pthread_once_t ctm_global_mutex_once = PTHREAD_ONCE_INIT;
static pthread_mutex_t ctm_global_mutex;

static void ctm_init_global_mutex(void) {
  pthread_mutexattr_t attr;
  if (pthread_mutexattr_init(&attr) != 0) {
    ctm_trap("pthread_mutexattr_init failed");
  }
  if (pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE) != 0) {
    (void)pthread_mutexattr_destroy(&attr);
    ctm_trap("pthread_mutexattr_settype failed");
  }
  if (pthread_mutex_init(&ctm_global_mutex, &attr) != 0) {
    (void)pthread_mutexattr_destroy(&attr);
    ctm_trap("pthread_mutex_init failed");
  }
  (void)pthread_mutexattr_destroy(&attr);
}

ctm_val_t ctm_force_global(ctm_global_cell_t* cell) {
  if (atomic_load_explicit(&cell->state, memory_order_acquire) == 2) {
    return cell->value;
  }
  if (pthread_once(&ctm_global_mutex_once, ctm_init_global_mutex) != 0) {
    ctm_trap("pthread_once failed");
  }
  if (pthread_mutex_lock(&ctm_global_mutex) != 0) {
    ctm_trap("pthread_mutex_lock failed");
  }
  int st = atomic_load_explicit(&cell->state, memory_order_acquire);
  if (st == 2) {
    ctm_val_t val = cell->value;
    (void)pthread_mutex_unlock(&ctm_global_mutex);
    return val;
  }
  if (st == 1) {
    (void)pthread_mutex_unlock(&ctm_global_mutex);
    char msg[256];
    (void)snprintf(msg, sizeof(msg), "cyclic global initialization: %s",
                   cell->name != NULL ? cell->name : "<unnamed>");
    ctm_trap(msg);
  }
  atomic_store_explicit(&cell->state, 1, memory_order_relaxed);
  ctm_val_t val = ctm_resolve(cell->init_fn());
  ctm_mark_immortal(val);
  cell->value = val;
  atomic_store_explicit(&cell->state, 2, memory_order_release);
  (void)pthread_mutex_unlock(&ctm_global_mutex);
  return val;
}

ctm_val_t ctm_make_none(void) {
  return ctm_from_ptr(&ctm_singleton_none);
}

ctm_val_t ctm_make_some(ctm_val_t val) {
  return ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Some", NULL, 1, &val);
}

ctm_val_t ctm_make_ok(ctm_val_t val) {
  return ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Ok", NULL, 1, &val);
}

ctm_val_t ctm_make_err(ctm_val_t err) {
  return ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "Err", NULL, 1, &err);
}

ctm_val_t ctm_make_nil(void) {
  return ctm_from_ptr(&ctm_singleton_nil);
}

ctm_val_t ctm_make_cons(ctm_val_t head, ctm_val_t tail) {
  ctm_val_t slots[2] = { head, tail };
  return ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "Cons", NULL, 2, slots);
}
