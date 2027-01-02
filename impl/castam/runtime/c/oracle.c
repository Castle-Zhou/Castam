#include "castam_rt.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

/* Float and Float32 helpers and oracles */

ctm_val_t ctm_make_float(double x) {
  ctm_float_t* f = (ctm_float_t*)ctm_alloc_obj(
      sizeof(ctm_float_t), CTM_OBJ_FLOAT, CTM_FLOAT_64, 0, 0);
  f->value = x;
  return ctm_from_ptr(f);
}

ctm_val_t ctm_make_float32(float x) {
  ctm_float_t* f = (ctm_float_t*)ctm_alloc_obj(
      sizeof(ctm_float_t), CTM_OBJ_FLOAT, CTM_FLOAT_32, 0, 0);
  f->value = (double)x;
  return ctm_from_ptr(f);
}

static const ctm_float_t* ctm_as_float_obj(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Float in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("float op on reset slot token");
  }
  if (obj->kind != CTM_OBJ_FLOAT) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Float in %s", op);
    ctm_trap(msg);
  }
  return (const ctm_float_t*)obj;
}

double ctm_float_val(ctm_val_t v) {
  return ctm_as_float_obj(v, "float")->value;
}

float ctm_float32_val(ctm_val_t v) {
  return (float)ctm_as_float_obj(v, "float32")->value;
}

ctm_val_t ctm_op_eqFloat(ctm_val_t a, ctm_val_t b) {
  double fa = ctm_as_float_obj(a, "std:eqFloat")->value;
  double fb = ctm_as_float_obj(b, "std:eqFloat")->value;
  return ctm_make_bool(fa == fb);
}

ctm_val_t ctm_op_ltFloat(ctm_val_t a, ctm_val_t b) {
  double fa = ctm_as_float_obj(a, "std:ltFloat")->value;
  double fb = ctm_as_float_obj(b, "std:ltFloat")->value;
  return ctm_make_bool(fa < fb);
}

ctm_val_t ctm_op_addFloat(ctm_val_t a, ctm_val_t b) {
  double fa = ctm_as_float_obj(a, "std:addFloat")->value;
  double fb = ctm_as_float_obj(b, "std:addFloat")->value;
  return ctm_make_float(fa + fb);
}

ctm_val_t ctm_op_mulFloat(ctm_val_t a, ctm_val_t b) {
  double fa = ctm_as_float_obj(a, "std:mulFloat")->value;
  double fb = ctm_as_float_obj(b, "std:mulFloat")->value;
  return ctm_make_float(fa * fb);
}

ctm_val_t ctm_op_negFloat(ctm_val_t a) {
  double fa = ctm_as_float_obj(a, "std:negFloat")->value;
  return ctm_make_float(-fa);
}

ctm_val_t ctm_op_divFloat(ctm_val_t a, ctm_val_t b) {
  double fa = ctm_as_float_obj(a, "std:divFloat")->value;
  double fb = ctm_as_float_obj(b, "std:divFloat")->value;
  return ctm_make_float(fa / fb);
}

ctm_val_t ctm_op_showFloat(ctm_val_t a) {
  double fa = ctm_as_float_obj(a, "std:showFloat")->value;
  return ctm_bigint_format_float(fa, false);
}

ctm_val_t ctm_op_eqFloat32(ctm_val_t a, ctm_val_t b) {
  float fa = (float)ctm_as_float_obj(a, "std:eqFloat32")->value;
  float fb = (float)ctm_as_float_obj(b, "std:eqFloat32")->value;
  return ctm_make_bool(fa == fb);
}

ctm_val_t ctm_op_ltFloat32(ctm_val_t a, ctm_val_t b) {
  float fa = (float)ctm_as_float_obj(a, "std:ltFloat32")->value;
  float fb = (float)ctm_as_float_obj(b, "std:ltFloat32")->value;
  return ctm_make_bool(fa < fb);
}

ctm_val_t ctm_op_addFloat32(ctm_val_t a, ctm_val_t b) {
  float fa = (float)ctm_as_float_obj(a, "std:addFloat32")->value;
  float fb = (float)ctm_as_float_obj(b, "std:addFloat32")->value;
  return ctm_make_float32(fa + fb);
}

ctm_val_t ctm_op_mulFloat32(ctm_val_t a, ctm_val_t b) {
  float fa = (float)ctm_as_float_obj(a, "std:mulFloat32")->value;
  float fb = (float)ctm_as_float_obj(b, "std:mulFloat32")->value;
  return ctm_make_float32(fa * fb);
}

ctm_val_t ctm_op_negFloat32(ctm_val_t a) {
  float fa = (float)ctm_as_float_obj(a, "std:negFloat32")->value;
  return ctm_make_float32(-fa);
}

ctm_val_t ctm_op_divFloat32(ctm_val_t a, ctm_val_t b) {
  float fa = (float)ctm_as_float_obj(a, "std:divFloat32")->value;
  float fb = (float)ctm_as_float_obj(b, "std:divFloat32")->value;
  return ctm_make_float32(fa / fb);
}

ctm_val_t ctm_op_showFloat32(ctm_val_t a) {
  float fa = (float)ctm_as_float_obj(a, "std:showFloat32")->value;
  return ctm_bigint_format_float((double)fa, true);
}

ctm_val_t ctm_op_floatFromInt(ctm_val_t a) {
  return ctm_make_float(ctm_bigint_to_double(a));
}

ctm_val_t ctm_op_float32FromInt(ctm_val_t a) {
  return ctm_make_float32(ctm_bigint_to_float32(a));
}

ctm_val_t ctm_op_float32ToFloat(ctm_val_t a) {
  float fa = (float)ctm_as_float_obj(a, "std:float32ToFloat")->value;
  return ctm_make_float((double)fa);
}

ctm_val_t ctm_op_floatToFloat32(ctm_val_t a) {
  double fa = ctm_as_float_obj(a, "std:floatToFloat32")->value;
  return ctm_make_float32((float)fa);
}

ctm_val_t ctm_op_formatFloatFixed(ctm_val_t f, ctm_val_t digits) {
  double fa = ctm_as_float_obj(f, "std:formatFloatFixed")->value;
  uint64_t d = 0ULL;
  if (!ctm_nat_to_u64_checked(digits, &d) || d > 1000000ULL) {
    ctm_trap("formatFloatFixed digits out of range");
  }
  return ctm_bigint_format_float_fixed(fa, (uint32_t)d);
}

ctm_val_t ctm_op_floatParse(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:floatParse");
  double val = 0.0;
  if (!ctm_bigint_parse_float(str->bytes, str->byte_len, &val)) {
    return ctm_make_none();
  }
  return ctm_make_some(ctm_make_float(val));
}

ctm_val_t ctm_op_floatFloor(ctm_val_t f) {
  double fa = ctm_as_float_obj(f, "std:floatFloor")->value;
  return ctm_bigint_from_double_exact(fa, -1);
}

ctm_val_t ctm_op_floatCeil(ctm_val_t f) {
  double fa = ctm_as_float_obj(f, "std:floatCeil")->value;
  return ctm_bigint_from_double_exact(fa, 1);
}

ctm_val_t ctm_op_floatRound(ctm_val_t f) {
  double fa = ctm_as_float_obj(f, "std:floatRound")->value;
  return ctm_bigint_from_double_exact(fa, 0);
}

ctm_val_t ctm_op_floatToBits(ctm_val_t f) {
  double fa = ctm_as_float_obj(f, "std:floatToBits")->value;
  uint64_t bits = 0ULL;
  memcpy(&bits, &fa, sizeof(double));
  return ctm_int_from_u64(bits);
}

ctm_val_t ctm_op_bitsToFloat(ctm_val_t bits_val) {
  uint64_t bits = 0ULL;
  if (!ctm_int_to_u64_checked(bits_val, &bits)) {
    ctm_trap("bitsToFloat requires an integer in [0, 2^64 - 1]");
  }
  double out = 0.0;
  memcpy(&out, &bits, sizeof(double));
  return ctm_make_float(out);
}

/* SplitMix64 Seed oracles */

static ctm_val_t ctm_alloc_seed(uint64_t state) {
  ctm_seed_t* s = (ctm_seed_t*)ctm_alloc_obj(sizeof(ctm_seed_t), CTM_OBJ_SEED, 0, 0, 0);
  s->state = state;
  return ctm_from_ptr(s);
}

ctm_val_t ctm_op_seedFromInt(ctm_val_t n) {
  return ctm_alloc_seed(ctm_int_to_u64_mod(n));
}

ctm_val_t ctm_op_seedNext(ctm_val_t seed_val) {
  if (!ctm_is_ptr(seed_val)) {
    ctm_trap("expected Seed in std:seedNext");
  }
  ctm_obj_t* obj = ctm_as_ptr(seed_val);
  if (obj->kind != CTM_OBJ_SEED) {
    ctm_trap("expected Seed in std:seedNext");
  }
  ctm_seed_t* seed = (ctm_seed_t*)obj;
  uint64_t next_state = seed->state + UINT64_C(0x9E3779B97F4A7C15);
  uint64_t z = (next_state ^ (next_state >> 30)) * UINT64_C(0xBF58476D1CE4E5B9);
  z = (z ^ (z >> 27)) * UINT64_C(0x94D049BB133111EB);
  uint64_t result = z ^ (z >> 31);
  ctm_val_t slots[2] = { ctm_int_from_u64(result), ctm_alloc_seed(next_state) };
  return ctm_alloc_record(2, slots);
}

/* Polymorphic Array / Vect oracles with exact Perceus RC ownership */

static const ctm_array_t* ctm_as_array(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Array in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("array op on reset slot token");
  }
  if (obj->kind != CTM_OBJ_ARRAY) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Array in %s", op);
    ctm_trap(msg);
  }
  return (const ctm_array_t*)obj;
}

static struct {
  ctm_obj_t hdr;
  int64_t int_tag;
  const char* str_tag;
  const char* name;
  const char* unique_id;
} ctm_singleton_vect_nil = {
  .hdr = { .rc_flags = CTM_FLAG_IMMORTAL | 1ULL, .kind = CTM_OBJ_CTOR, .subkind = CTM_TAG_KIND_UNIT, .arity = 0, .size = 0 },
  .int_tag = 0,
  .str_tag = NULL,
  .name = "Nil",
  .unique_id = NULL
};

ctm_val_t ctm_op_arrayFromVect(ctm_val_t vect) {
  /* First pass: validate spine and count elements. */
  uint32_t count = 0;
  ctm_val_t cur = vect;
  for (;;) {
    if (!ctm_is_ptr(cur)) {
      ctm_trap("expected Vect value in std:arrayFromVect");
    }
    ctm_obj_t* obj = ctm_as_ptr(cur);
    if (obj->kind != CTM_OBJ_CTOR) {
      ctm_trap("expected Vect value in std:arrayFromVect");
    }
    ctm_ctor_t* c = (ctm_ctor_t*)obj;
    if (c->name != NULL && strcmp(c->name, "Nil") == 0) {
      if (c->hdr.size != 0) {
        ctm_trap("malformed Vect Nil");
      }
      break;
    }
    if (c->name != NULL && strcmp(c->name, "Cons") == 0) {
      if (c->hdr.size != 2) {
        ctm_trap("malformed Vect Cons");
      }
      count++;
      cur = c->slots[1];
      continue;
    }
    ctm_trap("expected Vect value in std:arrayFromVect");
  }

  size_t bytes = sizeof(ctm_array_t) + (size_t)count * sizeof(ctm_val_t);
  ctm_array_t* arr = (ctm_array_t*)ctm_alloc_obj(bytes, CTM_OBJ_ARRAY, 0, 0, count);
  cur = vect;
  for (uint32_t i = 0; i < count; i++) {
    ctm_ctor_t* c = (ctm_ctor_t*)ctm_as_ptr(cur);
    ctm_val_t elem = c->slots[0];
    ctm_inc(elem, 1);
    arr->elems[i] = elem;
    cur = c->slots[1];
  }
  return ctm_from_ptr(arr);
}

static ctm_array_t* ctm_alloc_array_like(uint32_t n, uint8_t kind, uint8_t subkind) {
  size_t elem_sz = ctm_arr_elem_size(subkind);
  if ((size_t)n > (SIZE_MAX - sizeof(ctm_array_t)) / elem_sz) {
    ctm_trap("array size out of range");
  }
  size_t bytes = sizeof(ctm_array_t) + (size_t)n * elem_sz;
  return (ctm_array_t*)ctm_alloc_obj(bytes, kind, subkind, 0, n);
}

ctm_val_t ctm_op_arrayToVect(ctm_val_t arr_val) {
  const ctm_array_t* arr = ctm_as_array(arr_val, "std:arrayToVect");
  ctm_val_t acc = ctm_from_ptr(&ctm_singleton_vect_nil);
  for (uint32_t i = arr->hdr.size; i > 0; i--) {
    ctm_val_t elem = ctm_arr_load_boxed(arr, i - 1U);
    ctm_val_t slots[2] = { elem, acc };
    acc = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Cons", NULL, 2, slots);
  }
  return acc;
}

ctm_val_t ctm_op_arrayAt(ctm_val_t arr_val, ctm_val_t idx_val) {
  const ctm_array_t* arr = ctm_as_array(arr_val, "std:arrayAt");
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)arr->hdr.size) {
    ctm_trap("array index is out of bounds");
  }
  return ctm_arr_load_boxed(arr, (uint32_t)idx);
}

ctm_val_t ctm_op_arrayModify(ctm_val_t arr_val, ctm_val_t idx_val, ctm_val_t new_val) {
  const ctm_array_t* arr = ctm_as_array(arr_val, "std:arrayModify");
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)arr->hdr.size) {
    ctm_trap("array index is out of bounds");
  }
  uint32_t len = arr->hdr.size;
  uint8_t sk = arr->hdr.subkind;
  ctm_array_t* out = ctm_alloc_array_like(len, CTM_OBJ_ARRAY, sk);
  if (sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < len; i++) {
      if (i == (uint32_t)idx) {
        /* Move Owned new_val directly without inc; arr is borrowed so overwritten slot is not dec'd. */
        out->elems[i] = new_val;
      } else {
        ctm_val_t elem = arr->elems[i];
        ctm_inc(elem, 1);
        out->elems[i] = elem;
      }
    }
  } else {
    size_t elem_sz = ctm_arr_elem_size(sk);
    if (len > 0U) {
      memcpy(ctm_arr_raw_data(out), ctm_arr_raw_cdata(arr), (size_t)len * elem_sz);
    }
    ctm_arr_store_packed_val(out, (uint32_t)idx, new_val);
    ctm_dec(new_val);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_arraySlice(ctm_val_t bound_val, ctm_val_t arr_val,
                            ctm_val_t start_val, ctm_val_t count_val) {
  const ctm_array_t* arr = ctm_as_array(arr_val, "std:arraySlice");
  uint64_t bound = 0ULL;
  uint64_t start = 0ULL;
  uint64_t count = 0ULL;
  bool bound_u64 = ctm_nat_to_u64_checked(bound_val, &bound);
  if (!ctm_fin_to_u64_checked(start_val, &start) ||
      !ctm_nat_to_u64_checked(count_val, &count)) {
    return ctm_make_none();
  }
  uint64_t arr_len = (uint64_t)arr->hdr.size;
  if (start > arr_len || count > arr_len - start) {
    return ctm_make_none();
  }
  if (bound_u64 && (start > bound || count > bound - start)) {
    return ctm_make_none();
  }
  uint32_t n = (uint32_t)count;
  uint8_t sk = arr->hdr.subkind;
  ctm_array_t* out = ctm_alloc_array_like(n, CTM_OBJ_ARRAY, sk);
  if (sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < n; i++) {
      ctm_val_t elem = arr->elems[(uint32_t)start + i];
      ctm_inc(elem, 1);
      out->elems[i] = elem;
    }
  } else if (n > 0U) {
    size_t elem_sz = ctm_arr_elem_size(sk);
    memcpy(ctm_arr_raw_data(out),
           ctm_arr_raw_cdata(arr) + (size_t)start * elem_sz,
           (size_t)n * elem_sz);
  }
  return ctm_make_some(ctm_from_ptr(out));
}

ctm_val_t ctm_op_prefetchArray(ctm_val_t arr_val, ctm_val_t idx_val) {
  const ctm_array_t* arr = ctm_as_array(arr_val, "std:prefetchArray");
  uint64_t idx = 0ULL;
  if (ctm_fin_to_u64_checked(idx_val, &idx) && idx < (uint64_t)arr->hdr.size) {
#if defined(__GNUC__) || defined(__clang__)
    size_t elem_sz = ctm_arr_elem_size(arr->hdr.subkind);
    __builtin_prefetch(ctm_arr_raw_cdata(arr) + (size_t)idx * elem_sz, 0, 3);
#endif
  }
  return CTM_UNIT;
}

/* Affine MutArray and scoped ReadSlice oracles */

static ctm_array_t* ctm_as_mut_array(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected MutArray in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("mut-array op on reset slot token");
  }
  if (obj->kind != CTM_OBJ_MUT_ARRAY) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected MutArray in %s", op);
    ctm_trap(msg);
  }
  return (ctm_array_t*)obj;
}

static const ctm_array_t* ctm_as_read_slice_backing(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected ReadSlice in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("read-slice op on reset slot token");
  }
  if (obj->kind != CTM_OBJ_READ_SLICE) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected ReadSlice in %s", op);
    ctm_trap(msg);
  }
  const ctm_read_slice_t* rs = (const ctm_read_slice_t*)obj;
  if (!ctm_is_ptr(rs->backing) || ctm_as_ptr(rs->backing)->kind != CTM_OBJ_MUT_ARRAY) {
    ctm_trap("corrupt ReadSlice backing");
  }
  return (const ctm_array_t*)ctm_as_ptr(rs->backing);
}

static ctm_val_t ctm_alloc_read_slice(ctm_val_t backing) {
  ctm_read_slice_t* rs = (ctm_read_slice_t*)ctm_alloc_obj(
      sizeof(ctm_read_slice_t), CTM_OBJ_READ_SLICE, 0, 0, 0);
  rs->backing = backing;
  return ctm_from_ptr(rs);
}

bool ctm_mut_array_is_unique(ctm_array_t* arr) {
  uint64_t rf = atomic_load_explicit(&arr->hdr.rc_flags, memory_order_relaxed);
  if (!(rf & CTM_FLAG_IMMORTAL) && (rf & CTM_RC_MASK) == 1ULL) {
    if (rf & CTM_FLAG_SHARED) {
      atomic_thread_fence(memory_order_acquire);
      atomic_store_explicit(&arr->hdr.rc_flags, 1ULL, memory_order_relaxed);
    }
    return true;
  }
  return false;
}

static void ctm_copy_elems_restrict(ctm_val_t* restrict dst,
                                    const ctm_val_t* restrict src,
                                    uint32_t len) {
  for (uint32_t i = 0; i < len; i++) {
    ctm_val_t sv = src[i];
    ctm_inc(sv, 1);
    ctm_val_t old = dst[i];
    dst[i] = sv;
    ctm_dec(old);
  }
}

static void ctm_copy_range_into_array(ctm_array_t* dst, uint32_t dst_off,
                                      const ctm_array_t* src, uint32_t src_off,
                                      uint32_t len) {
  if (len == 0U) {
    return;
  }
  uint8_t dst_sk = dst->hdr.subkind;
  uint8_t src_sk = src->hdr.subkind;
  if (dst_sk == CTM_ARR_BOXED && src_sk == CTM_ARR_BOXED) {
    ctm_copy_elems_restrict(dst->elems + dst_off, src->elems + src_off, len);
  } else if (dst_sk == src_sk) {
    size_t elem_sz = ctm_arr_elem_size(dst_sk);
    memcpy(ctm_arr_raw_data(dst) + (size_t)dst_off * elem_sz,
           ctm_arr_raw_cdata(src) + (size_t)src_off * elem_sz,
           (size_t)len * elem_sz);
  } else if (dst_sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < len; i++) {
      ctm_val_t sv = ctm_arr_load_boxed(src, src_off + i);
      ctm_val_t old = dst->elems[dst_off + i];
      dst->elems[dst_off + i] = sv;
      ctm_dec(old);
    }
  } else if (src_sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < len; i++) {
      ctm_arr_store_packed_val(dst, dst_off + i, src->elems[src_off + i]);
    }
  } else {
    for (uint32_t i = 0; i < len; i++) {
      ctm_val_t tmp = ctm_arr_load_boxed(src, src_off + i);
      ctm_arr_store_packed_val(dst, dst_off + i, tmp);
      ctm_dec(tmp);
    }
  }
}

static ctm_val_t ctm_mut_array_copy_range(ctm_val_t dst_val, ctm_val_t dst_off_val,
                                          const ctm_array_t* src, ctm_val_t src_off_val,
                                          ctm_val_t len_val, const char* op) {
  ctm_array_t* dst = ctm_as_mut_array(dst_val, op);
  bool unique = ctm_mut_array_is_unique(dst);
  uint64_t dst_off = 0ULL;
  uint64_t src_off = 0ULL;
  uint64_t len = 0ULL;
  uint64_t dst_len = (uint64_t)dst->hdr.size;
  uint64_t src_len = (uint64_t)src->hdr.size;
  if (!ctm_nat_to_u64_checked(dst_off_val, &dst_off) ||
      !ctm_nat_to_u64_checked(src_off_val, &src_off) ||
      !ctm_nat_to_u64_checked(len_val, &len) ||
      len > dst_len || dst_off > dst_len - len ||
      len > src_len || src_off > src_len - len) {
    ctm_val_t slots[2] = { CTM_FALSE, dst_val };
    return ctm_alloc_record(2, slots);
  }
  if ((const void*)dst == (const void*)src) {
    ctm_trap("aliased MutArray copy");
  }
  if (unique) {
    ctm_copy_range_into_array(
        dst, (uint32_t)dst_off, src, (uint32_t)src_off, (uint32_t)len);
    ctm_val_t slots[2] = { CTM_TRUE, dst_val };
    return ctm_alloc_record(2, slots);
  }
  uint32_t n = dst->hdr.size;
  uint8_t dst_sk = dst->hdr.subkind;
  ctm_array_t* out = ctm_alloc_array_like(n, CTM_OBJ_MUT_ARRAY, dst_sk);
  if (dst_sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < (uint32_t)dst_off; i++) {
      ctm_val_t elem = dst->elems[i];
      ctm_inc(elem, 1);
      out->elems[i] = elem;
    }
    for (uint32_t i = 0; i < (uint32_t)len; i++) {
      out->elems[(uint32_t)dst_off + i] = ctm_arr_load_boxed(src, (uint32_t)src_off + i);
    }
    for (uint32_t i = (uint32_t)(dst_off + len); i < n; i++) {
      ctm_val_t elem = dst->elems[i];
      ctm_inc(elem, 1);
      out->elems[i] = elem;
    }
  } else {
    size_t elem_sz = ctm_arr_elem_size(dst_sk);
    if (n > 0U) {
      memcpy(ctm_arr_raw_data(out), ctm_arr_raw_cdata(dst), (size_t)n * elem_sz);
    }
    ctm_copy_range_into_array(
        out, (uint32_t)dst_off, src, (uint32_t)src_off, (uint32_t)len);
  }
  ctm_dec(dst_val);
  ctm_val_t slots[2] = { CTM_TRUE, ctm_from_ptr(out) };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_mutArrayNew(ctm_val_t n_val, ctm_val_t init) {
  uint64_t n64 = 0ULL;
  if (!ctm_nat_to_u64_checked(n_val, &n64) || n64 > UINT32_MAX ||
      n64 > (SIZE_MAX - sizeof(ctm_array_t)) / sizeof(ctm_val_t)) {
    ctm_trap("mutArrayNew size out of range");
  }
  uint32_t n = (uint32_t)n64;
  size_t bytes = sizeof(ctm_array_t) + (size_t)n * sizeof(ctm_val_t);
  ctm_array_t* arr = (ctm_array_t*)ctm_alloc_obj(bytes, CTM_OBJ_MUT_ARRAY, CTM_ARR_BOXED, 0, n);
  if (n > 0) {
    ctm_inc(init, (uint64_t)n);
    for (uint32_t i = 0; i < n; i++) {
      arr->elems[i] = init;
    }
  }
  return ctm_from_ptr(arr);
}

ctm_val_t ctm_op_mutArrayNew_packed(ctm_val_t n_val, ctm_val_t init, uint8_t subkind) {
  if (subkind == CTM_ARR_BOXED) {
    return ctm_op_mutArrayNew(n_val, init);
  }
  size_t elem_sz = ctm_arr_elem_size(subkind);
  uint64_t n64 = 0ULL;
  if (!ctm_nat_to_u64_checked(n_val, &n64) || n64 > UINT32_MAX ||
      n64 > (SIZE_MAX - sizeof(ctm_array_t)) / elem_sz) {
    ctm_trap("mutArrayNew_packed size out of range");
  }
  uint32_t n = (uint32_t)n64;
  ctm_array_t* arr = ctm_alloc_array_like(n, CTM_OBJ_MUT_ARRAY, subkind);
  if (n > 0U) {
    uint8_t* data = ctm_arr_raw_data(arr);
    uint8_t raw[8];
    memset(raw, 0, sizeof(raw));
    switch (subkind) {
      case CTM_ARR_U8: {
        uint8_t v = ctm_unbox_u8(init);
        memset(data, v, (size_t)n);
        return ctm_from_ptr(arr);
      }
      case CTM_ARR_I8: {
        int8_t v = ctm_unbox_i8(init);
        unsigned char b = 0U;
        memcpy(&b, &v, 1U);
        memset(data, b, (size_t)n);
        return ctm_from_ptr(arr);
      }
      case CTM_ARR_U16: { uint16_t v = ctm_unbox_u16(init); memcpy(raw, &v, 2U); break; }
      case CTM_ARR_I16: { int16_t v = ctm_unbox_i16(init); memcpy(raw, &v, 2U); break; }
      case CTM_ARR_U32: { uint32_t v = ctm_unbox_u32(init); memcpy(raw, &v, 4U); break; }
      case CTM_ARR_I32: { int32_t v = ctm_unbox_i32(init); memcpy(raw, &v, 4U); break; }
      case CTM_ARR_U64: { uint64_t v = ctm_unbox_u64(init); memcpy(raw, &v, 8U); break; }
      case CTM_ARR_I64: { int64_t v = ctm_unbox_i64(init); memcpy(raw, &v, 8U); break; }
      case CTM_ARR_F32: { float v = ctm_unbox_f32(init); memcpy(raw, &v, 4U); break; }
      case CTM_ARR_F64: { double v = ctm_unbox_f64(init); memcpy(raw, &v, 8U); break; }
      default: ctm_trap("corrupt array subkind");
    }
    bool all_zero = true;
    for (size_t k = 0; k < elem_sz; k++) {
      if (raw[k] != 0U) {
        all_zero = false;
        break;
      }
    }
    if (all_zero) {
      memset(data, 0, (size_t)n * elem_sz);
    } else {
      for (uint32_t i = 0; i < n; i++) {
        memcpy(data + (size_t)i * elem_sz, raw, elem_sz);
      }
    }
  }
  return ctm_from_ptr(arr);
}

ctm_val_t ctm_op_mutArrayThaw(ctm_val_t arr_val) {
  const ctm_array_t* src = ctm_as_array(arr_val, "std:mutArrayThaw");
  uint32_t n = src->hdr.size;
  uint8_t sk = src->hdr.subkind;
  ctm_array_t* out = ctm_alloc_array_like(n, CTM_OBJ_MUT_ARRAY, sk);
  if (sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < n; i++) {
      ctm_val_t elem = src->elems[i];
      ctm_inc(elem, 1);
      out->elems[i] = elem;
    }
  } else if (n > 0U) {
    size_t elem_sz = ctm_arr_elem_size(sk);
    memcpy(ctm_arr_raw_data(out), ctm_arr_raw_cdata(src), (size_t)n * elem_sz);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_mutArrayFreeze(ctm_val_t arr_val) {
  ctm_array_t* arr = ctm_as_mut_array(arr_val, "std:mutArrayFreeze");
  if (ctm_mut_array_is_unique(arr)) {
    arr->hdr.kind = CTM_OBJ_ARRAY;
    return arr_val;
  }
  uint32_t n = arr->hdr.size;
  uint8_t sk = arr->hdr.subkind;
  ctm_array_t* out = ctm_alloc_array_like(n, CTM_OBJ_ARRAY, sk);
  if (sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < n; i++) {
      ctm_val_t elem = arr->elems[i];
      ctm_inc(elem, 1);
      out->elems[i] = elem;
    }
  } else if (n > 0U) {
    size_t elem_sz = ctm_arr_elem_size(sk);
    memcpy(ctm_arr_raw_data(out), ctm_arr_raw_cdata(arr), (size_t)n * elem_sz);
  }
  ctm_dec(arr_val);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_mutArrayDispose(ctm_val_t arr_val) {
  (void)ctm_as_mut_array(arr_val, "std:mutArrayDispose");
  ctm_dec(arr_val);
  return CTM_UNIT;
}

ctm_arr_pair_val_t ctm_mutArrayGet_pair_slow(ctm_val_t arr_val, ctm_val_t idx_val) {
  ctm_array_t* arr = ctm_as_mut_array(arr_val, "std:mutArrayGet");
  (void)ctm_mut_array_is_unique(arr);
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)arr->hdr.size) {
    ctm_trap("array index is out of bounds");
  }
  ctm_val_t elem = ctm_arr_load_boxed(arr, (uint32_t)idx);
  ctm_arr_pair_val_t pair = { elem, arr_val };
  return pair;
}

ctm_val_t ctm_op_mutArrayGet_slow(ctm_val_t arr_val, ctm_val_t idx_val) {
  ctm_arr_pair_val_t pair = ctm_mutArrayGet_pair_slow(arr_val, idx_val);
  ctm_val_t slots[2] = { pair.elem, pair.arr };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_mutArraySet_slow(ctm_val_t arr_val, ctm_val_t idx_val, ctm_val_t new_val) {
  ctm_array_t* arr = ctm_as_mut_array(arr_val, "std:mutArraySet");
  bool unique = ctm_mut_array_is_unique(arr);
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)arr->hdr.size) {
    ctm_trap("array index is out of bounds");
  }
  uint8_t sk = arr->hdr.subkind;
  if (unique) {
    if (sk == CTM_ARR_BOXED) {
      ctm_val_t old = arr->elems[idx];
      arr->elems[idx] = new_val;
      ctm_dec(old);
    } else {
      ctm_arr_store_packed_val(arr, (uint32_t)idx, new_val);
      ctm_dec(new_val);
    }
    return arr_val;
  }
  uint32_t len = arr->hdr.size;
  ctm_array_t* out = ctm_alloc_array_like(len, CTM_OBJ_MUT_ARRAY, sk);
  if (sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < len; i++) {
      if (i == (uint32_t)idx) {
        out->elems[i] = new_val;
      } else {
        ctm_val_t elem = arr->elems[i];
        ctm_inc(elem, 1);
        out->elems[i] = elem;
      }
    }
  } else {
    size_t elem_sz = ctm_arr_elem_size(sk);
    if (len > 0U) {
      memcpy(ctm_arr_raw_data(out), ctm_arr_raw_cdata(arr), (size_t)len * elem_sz);
    }
    ctm_arr_store_packed_val(out, (uint32_t)idx, new_val);
    ctm_dec(new_val);
  }
  ctm_dec(arr_val);
  return ctm_from_ptr(out);
}

ctm_arr_pair_val_t ctm_mutArraySwap_pair_slow(ctm_val_t arr_val, ctm_val_t idx_val,
                                              ctm_val_t new_val) {
  ctm_array_t* arr = ctm_as_mut_array(arr_val, "std:mutArraySwap");
  bool unique = ctm_mut_array_is_unique(arr);
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)arr->hdr.size) {
    ctm_trap("array index is out of bounds");
  }
  uint8_t sk = arr->hdr.subkind;
  if (unique) {
    ctm_val_t old;
    if (sk == CTM_ARR_BOXED) {
      old = arr->elems[idx];
      arr->elems[idx] = new_val;
    } else {
      old = ctm_arr_load_boxed(arr, (uint32_t)idx);
      ctm_arr_store_packed_val(arr, (uint32_t)idx, new_val);
      ctm_dec(new_val);
    }
    ctm_arr_pair_val_t pair = { old, arr_val };
    return pair;
  }
  ctm_val_t old = ctm_arr_load_boxed(arr, (uint32_t)idx);
  uint32_t len = arr->hdr.size;
  ctm_array_t* out = ctm_alloc_array_like(len, CTM_OBJ_MUT_ARRAY, sk);
  if (sk == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < len; i++) {
      if (i == (uint32_t)idx) {
        out->elems[i] = new_val;
      } else {
        ctm_val_t elem = arr->elems[i];
        ctm_inc(elem, 1);
        out->elems[i] = elem;
      }
    }
  } else {
    size_t elem_sz = ctm_arr_elem_size(sk);
    if (len > 0U) {
      memcpy(ctm_arr_raw_data(out), ctm_arr_raw_cdata(arr), (size_t)len * elem_sz);
    }
    ctm_arr_store_packed_val(out, (uint32_t)idx, new_val);
    ctm_dec(new_val);
  }
  ctm_dec(arr_val);
  ctm_arr_pair_val_t pair = { old, ctm_from_ptr(out) };
  return pair;
}

ctm_val_t ctm_op_mutArraySwap_slow(ctm_val_t arr_val, ctm_val_t idx_val, ctm_val_t new_val) {
  ctm_arr_pair_val_t pair = ctm_mutArraySwap_pair_slow(arr_val, idx_val, new_val);
  ctm_val_t slots[2] = { pair.elem, pair.arr };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_mutArrayCopyFromArray(ctm_val_t dst, ctm_val_t dst_off,
                                       ctm_val_t src_val, ctm_val_t src_off,
                                       ctm_val_t len) {
  const ctm_array_t* src = ctm_as_array(src_val, "std:mutArrayCopyFromArray");
  return ctm_mut_array_copy_range(
      dst, dst_off, src, src_off, len, "std:mutArrayCopyFromArray");
}

ctm_val_t ctm_op_mutArrayCopyFromSlice(ctm_val_t dst, ctm_val_t dst_off,
                                       ctm_val_t slice_val, ctm_val_t src_off,
                                       ctm_val_t len) {
  const ctm_array_t* src = ctm_as_read_slice_backing(slice_val, "std:mutArrayCopyFromSlice");
  return ctm_mut_array_copy_range(
      dst, dst_off, src, src_off, len, "std:mutArrayCopyFromSlice");
}

ctm_val_t ctm_op_readSliceAt_slow(ctm_val_t slice_val, ctm_val_t idx_val) {
  const ctm_array_t* backing = ctm_as_read_slice_backing(slice_val, "std:readSliceAt");
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)backing->hdr.size) {
    ctm_trap("array index is out of bounds");
  }
  return ctm_arr_load_boxed(backing, (uint32_t)idx);
}

ctm_val_t ctm_op_prefetchRead(ctm_val_t slice_val, ctm_val_t idx_val) {
  const ctm_array_t* backing = ctm_as_read_slice_backing(slice_val, "std:prefetchRead");
  uint64_t idx = 0ULL;
  if (ctm_fin_to_u64_checked(idx_val, &idx) && idx < (uint64_t)backing->hdr.size) {
#if defined(__GNUC__) || defined(__clang__)
    size_t elem_sz = ctm_arr_elem_size(backing->hdr.subkind);
    __builtin_prefetch(ctm_arr_raw_cdata(backing) + (size_t)idx * elem_sz, 0, 3);
#endif
  }
  return CTM_UNIT;
}

ctm_val_t ctm_op_mutArrayWithReadView(ctm_val_t arr_val, ctm_val_t fn) {
  ctm_array_t* arr = ctm_as_mut_array(arr_val, "std:mutArrayWithReadView");
  ctm_inc(arr_val, 1);
  ctm_val_t view = ctm_alloc_read_slice(arr_val);
  ctm_val_t res = ctm_call_indirect(fn, 1, &view);
  ctm_dec(fn);
  (void)ctm_mut_array_is_unique(arr);
  ctm_val_t slots[2] = { res, arr_val };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_mutArrayWithReadViewIO(ctm_val_t arr_val, ctm_val_t fn, ctm_val_t io) {
  ctm_array_t* arr = ctm_as_mut_array(arr_val, "std:mutArrayWithReadViewIO");
  if (io != CTM_IO) {
    ctm_trap("expected IO token in std:mutArrayWithReadViewIO");
  }
  ctm_inc(arr_val, 1);
  ctm_val_t view = ctm_alloc_read_slice(arr_val);
  ctm_val_t cb_args[2] = { view, io };
  ctm_val_t cb_rec = ctm_call_indirect(fn, 2, cb_args);
  ctm_dec(fn);
  ctm_val_t r = ctm_proj(cb_rec, 0);
  ctm_val_t out_io = ctm_proj(cb_rec, 1);
  ctm_inc(r, 1);
  ctm_inc(out_io, 1);
  ctm_dec(cb_rec);
  (void)ctm_mut_array_is_unique(arr);
  ctm_val_t slots[3] = { r, arr_val, out_io };
  return ctm_alloc_record(3, slots);
}

/* Value formatting matching impl/castam/runtime/cl/runtime.lisp format-value */

typedef struct {
  char* data;
  size_t len;
  size_t cap;
} ctm_buf_t;

static void ctm_buf_reserve(ctm_buf_t* b, size_t add) {
  if (b->len + add <= b->cap) {
    return;
  }
  size_t next = (b->cap == 0) ? 64U : b->cap;
  while (next < b->len + add) {
    next *= 2U;
  }
  char* mem = (char*)realloc(b->data, next);
  if (mem == NULL) {
    free(b->data);
    ctm_trap("out of memory in ctm_format_value");
  }
  b->data = mem;
  b->cap = next;
}

static void ctm_buf_append(ctm_buf_t* b, const char* s, size_t n) {
  if (n == 0) {
    return;
  }
  ctm_buf_reserve(b, n);
  memcpy(b->data + b->len, s, n);
  b->len += n;
}

static void ctm_buf_append_cstr(ctm_buf_t* b, const char* s) {
  ctm_buf_append(b, s, strlen(s));
}

static void ctm_buf_append_char(ctm_buf_t* b, char c) {
  ctm_buf_reserve(b, 1);
  b->data[b->len++] = c;
}

static void ctm_buf_append_utf8_cp(ctm_buf_t* b, uint32_t cp) {
  char tmp[4];
  size_t n = 0;
  if (cp <= 0x7FU) {
    tmp[0] = (char)cp;
    n = 1;
  } else if (cp <= 0x7FFU) {
    tmp[0] = (char)(0xC0U | (cp >> 6));
    tmp[1] = (char)(0x80U | (cp & 0x3FU));
    n = 2;
  } else if (cp <= 0xFFFFU) {
    tmp[0] = (char)(0xE0U | (cp >> 12));
    tmp[1] = (char)(0x80U | ((cp >> 6) & 0x3FU));
    tmp[2] = (char)(0x80U | (cp & 0x3FU));
    n = 3;
  } else {
    tmp[0] = (char)(0xF0U | (cp >> 18));
    tmp[1] = (char)(0x80U | ((cp >> 12) & 0x3FU));
    tmp[2] = (char)(0x80U | ((cp >> 6) & 0x3FU));
    tmp[3] = (char)(0x80U | (cp & 0x3FU));
    n = 4;
  }
  ctm_buf_append(b, tmp, n);
}

static bool ctm_extract_list_elems(ctm_val_t v, ctm_val_t** out_items, size_t* out_len) {
  size_t cap = 0;
  size_t len = 0;
  ctm_val_t* items = NULL;
  ctm_val_t cur = v;
  for (;;) {
    if (!ctm_is_ptr(cur)) {
      free(items);
      return false;
    }
    ctm_obj_t* obj = ctm_as_ptr(cur);
    if (obj->kind != CTM_OBJ_CTOR) {
      free(items);
      return false;
    }
    ctm_ctor_t* c = (ctm_ctor_t*)obj;
    if (c->name != NULL && strcmp(c->name, "Nil") == 0 && c->hdr.size == 0) {
      *out_items = items;
      *out_len = len;
      return true;
    }
    if (c->name != NULL && strcmp(c->name, "Cons") == 0 && c->hdr.size == 2) {
      if (len >= 100000U) {
        free(items);
        return false;
      }
      if (len == cap) {
        size_t next = (cap == 0) ? 16U : cap * 2U;
        ctm_val_t* mem = (ctm_val_t*)realloc(items, next * sizeof(ctm_val_t));
        if (mem == NULL) {
          free(items);
          ctm_trap("out of memory");
        }
        items = mem;
        cap = next;
      }
      items[len++] = c->slots[0];
      cur = c->slots[1];
      continue;
    }
    free(items);
    return false;
  }
}

static void ctm_format_into(ctm_buf_t* b, ctm_val_t v) {
  if (ctm_is_small_int(v)) {
    char tmp[32];
    int n = snprintf(tmp, sizeof(tmp), "%lld", (long long)ctm_small_int_val(v));
    ctm_buf_append(b, tmp, (size_t)n);
    return;
  }
  if (ctm_is_small_nat(v)) {
    char tmp[32];
    int n = snprintf(tmp, sizeof(tmp), "%llu", (unsigned long long)ctm_small_nat_val(v));
    ctm_buf_append(b, tmp, (size_t)n);
    return;
  }
  if (ctm_is_imm(v)) {
    uint64_t sub = ctm_imm_subtag(v);
    if (sub == CTM_IMM_SUBTAG_UNIT) {
      ctm_buf_append(b, "{}", 2);
      return;
    }
    if (sub == CTM_IMM_SUBTAG_BOOL) {
      if (v == CTM_TRUE) {
        ctm_buf_append(b, "True", 4);
      } else {
        ctm_buf_append(b, "False", 5);
      }
      return;
    }
    if (sub == CTM_IMM_SUBTAG_CHAR) {
      uint32_t cp = ctm_char_val(v);
      ctm_buf_append_char(b, '\'');
      switch (cp) {
        case '\'': ctm_buf_append(b, "\\'", 2); break;
        case '\\': ctm_buf_append(b, "\\\\", 2); break;
        case '\n': ctm_buf_append(b, "\\n", 2); break;
        case '\r': ctm_buf_append(b, "\\r", 2); break;
        case '\t': ctm_buf_append(b, "\\t", 2); break;
        case '\0': ctm_buf_append(b, "\\0", 2); break;
        default: ctm_buf_append_utf8_cp(b, cp); break;
      }
      ctm_buf_append_char(b, '\'');
      return;
    }
    if (sub == CTM_IMM_SUBTAG_FIN) {
      char tmp[32];
      int n = snprintf(tmp, sizeof(tmp), "%llu", (unsigned long long)ctm_small_fin_val(v));
      ctm_buf_append(b, tmp, (size_t)n);
      return;
    }
    if (sub == CTM_IMM_SUBTAG_HANDLE) {
      if (v == CTM_IO) {
        ctm_buf_append(b, "#<io>", 5);
      } else {
        ctm_buf_append(b, "#<handle>", 9);
      }
      return;
    }
    if (sub == CTM_IMM_SUBTAG_MASK) {
      char tmp[32];
      int n = snprintf(tmp, sizeof(tmp), "#<mask%u>", (unsigned)ctm_mask_width(v));
      ctm_buf_append(b, tmp, (size_t)n);
      return;
    }
    ctm_trap("cannot format unknown immediate runtime value");
  }
  if (!ctm_is_ptr(v)) {
    ctm_trap("cannot format null slot runtime value");
  }

  ctm_obj_t* obj = ctm_as_ptr(v);
  switch (obj->kind) {
    case CTM_OBJ_BIGINT: {
      ctm_val_t s = ctm_op_showInt(v);
      const ctm_string_t* str = (const ctm_string_t*)ctm_as_ptr(s);
      ctm_buf_append(b, str->bytes, str->byte_len);
      ctm_dec(s);
      return;
    }
    case CTM_OBJ_BIGNAT: {
      ctm_val_t as_int = (obj->subkind == CTM_BIGNAT_FIN)
                             ? ctm_op_finToInt(ctm_make_small_nat(1), v)
                             : ctm_op_natToInt(v);
      ctm_val_t s = ctm_op_showInt(as_int);
      const ctm_string_t* str = (const ctm_string_t*)ctm_as_ptr(s);
      ctm_buf_append(b, str->bytes, str->byte_len);
      ctm_dec(s);
      ctm_dec(as_int);
      return;
    }
    case CTM_OBJ_FLOAT: {
      const ctm_float_t* f = (const ctm_float_t*)obj;
      ctm_val_t s = ctm_bigint_format_float(f->value, obj->subkind == CTM_FLOAT_32);
      const ctm_string_t* str = (const ctm_string_t*)ctm_as_ptr(s);
      ctm_buf_append(b, str->bytes, str->byte_len);
      ctm_dec(s);
      return;
    }
    case CTM_OBJ_STRING: {
      const ctm_string_t* str = (const ctm_string_t*)obj;
      ctm_buf_append_char(b, '"');
      for (uint32_t i = 0; i < str->byte_len; i++) {
        char ch = str->bytes[i];
        switch (ch) {
          case '"':  ctm_buf_append(b, "\\\"", 2); break;
          case '\\': ctm_buf_append(b, "\\\\", 2); break;
          case '\n': ctm_buf_append(b, "\\n", 2); break;
          case '\r': ctm_buf_append(b, "\\r", 2); break;
          case '\t': ctm_buf_append(b, "\\t", 2); break;
          case '\0': ctm_buf_append(b, "\\0", 2); break;
          default:   ctm_buf_append_char(b, ch); break;
        }
      }
      ctm_buf_append_char(b, '"');
      return;
    }
    case CTM_OBJ_RECORD: {
      const ctm_record_t* r = (const ctm_record_t*)obj;
      ctm_buf_append_char(b, '{');
      for (uint32_t i = 0; i < obj->size; i++) {
        if (i > 0) {
          ctm_buf_append(b, ", ", 2);
        }
        ctm_format_into(b, r->slots[i]);
      }
      ctm_buf_append_char(b, '}');
      return;
    }
    case CTM_OBJ_ARRAY: {
      const ctm_array_t* a = (const ctm_array_t*)obj;
      ctm_buf_append_char(b, '[');
      for (uint32_t i = 0; i < obj->size; i++) {
        if (i > 0) {
          ctm_buf_append(b, ", ", 2);
        }
        if (obj->subkind == CTM_ARR_BOXED) {
          ctm_format_into(b, a->elems[i]);
        } else {
          ctm_val_t elem = ctm_arr_load_boxed(a, i);
          ctm_format_into(b, elem);
          ctm_dec(elem);
        }
      }
      ctm_buf_append_char(b, ']');
      return;
    }
    case CTM_OBJ_MUT_ARRAY:
      ctm_buf_append(b, "#<mut-array>", 12);
      return;
    case CTM_OBJ_READ_SLICE:
      ctm_buf_append(b, "#<read-slice>", 13);
      return;
    case CTM_OBJ_MUT_SLICE:
      ctm_buf_append(b, "#<mut-slice>", 12);
      return;
    case CTM_OBJ_SIMD: {
      switch (obj->subkind) {
        case CTM_SIMD_16U8: ctm_buf_append(b, "#<vec16u8>", 10); return;
        case CTM_SIMD_4F32: ctm_buf_append(b, "#<vec4f32>", 10); return;
        case CTM_SIMD_2F64: ctm_buf_append(b, "#<vec2f64>", 10); return;
        case CTM_SIMD_4I32: ctm_buf_append(b, "#<vec4i32>", 10); return;
        case CTM_SIMD_4U32: ctm_buf_append(b, "#<vec4u32>", 10); return;
        default: ctm_trap("cannot format unknown SIMD runtime value");
      }
    }
    case CTM_OBJ_CTOR: {
      const ctm_ctor_t* c = (const ctm_ctor_t*)obj;
      if (c->unique_id != NULL) {
        if (strcmp(c->unique_id, "std:True") == 0) {
          ctm_buf_append(b, "True", 4);
          return;
        }
        if (strcmp(c->unique_id, "std:False") == 0) {
          ctm_buf_append(b, "False", 5);
          return;
        }
      }
      ctm_val_t* list_items = NULL;
      size_t list_len = 0;
      if (ctm_extract_list_elems(v, &list_items, &list_len)) {
        ctm_buf_append_char(b, '[');
        for (size_t i = 0; i < list_len; i++) {
          if (i > 0) {
            ctm_buf_append(b, ", ", 2);
          }
          ctm_format_into(b, list_items[i]);
        }
        ctm_buf_append_char(b, ']');
        free(list_items);
        return;
      }
      if (c->name != NULL) {
        ctm_buf_append_cstr(b, c->name);
      } else if (c->hdr.subkind == CTM_TAG_KIND_INT) {
        char tmp[32];
        int n = snprintf(tmp, sizeof(tmp), "%lld", (long long)c->int_tag);
        ctm_buf_append(b, tmp, (size_t)n);
      } else if (c->hdr.subkind == CTM_TAG_KIND_STR && c->str_tag != NULL) {
        ctm_buf_append_cstr(b, c->str_tag);
      } else {
        ctm_buf_append(b, "unit", 4);
      }
      if (obj->size > 0) {
        ctm_buf_append_char(b, '(');
        for (uint32_t i = 0; i < obj->size; i++) {
          if (i > 0) {
            ctm_buf_append(b, ", ", 2);
          }
          ctm_format_into(b, c->slots[i]);
        }
        ctm_buf_append_char(b, ')');
      }
      return;
    }
    case CTM_OBJ_SEED: {
      const ctm_seed_t* s = (const ctm_seed_t*)obj;
      char tmp[48];
      int n = snprintf(tmp, sizeof(tmp), "#<seed %llu>", (unsigned long long)s->state);
      ctm_buf_append(b, tmp, (size_t)n);
      return;
    }
    case CTM_OBJ_HANDLE: {
      if (obj->subkind == CTM_HANDLE_READER) {
        ctm_buf_append(b, "#<reader>", 9);
      } else {
        ctm_buf_append(b, "#<writer>", 9);
      }
      return;
    }
    case CTM_OBJ_ACTOR:
      ctm_buf_append(b, "#<actor>", 8);
      return;
    case CTM_OBJ_JOIN:
      ctm_buf_append(b, "#<join>", 7);
      return;
    case CTM_OBJ_SENDER:
      ctm_buf_append(b, "#<sender>", 9);
      return;
    case CTM_OBJ_RECEIVER:
      ctm_buf_append(b, "#<receiver>", 11);
      return;
    case CTM_OBJ_ATOMIC_BOOL:
      ctm_buf_append(b, "#<atomic-bool>", 14);
      return;
    case CTM_OBJ_ATOMIC_U64:
      ctm_buf_append(b, "#<atomic-u64>", 13);
      return;
    case CTM_OBJ_CLOSURE:
      ctm_buf_append(b, "#<function>", 11);
      return;
    default:
      ctm_trap("cannot format unknown runtime value");
  }
}

ctm_val_t ctm_format_value(ctm_val_t v) {
  ctm_buf_t b = { NULL, 0, 0 };
  ctm_format_into(&b, v);
  if (b.len > UINT32_MAX - sizeof(ctm_string_t) - 1U) {
    free(b.data);
    ctm_trap("formatted value too large");
  }
  ctm_val_t out = ctm_string_from_bytes(b.data != NULL ? b.data : "", (uint32_t)b.len);
  free(b.data);
  return out;
}

void ctm_print_value(ctm_val_t v) {
  ctm_val_t formatted = ctm_format_value(v);
  const ctm_string_t* str = (const ctm_string_t*)ctm_as_ptr(formatted);
  if (str->byte_len > 0) {
    (void)fwrite(str->bytes, 1, str->byte_len, stdout);
  }
  (void)fputc('\n', stdout);
  (void)fflush(stdout);
  (void)fflush(stderr);
  ctm_dec(formatted);
}
