#include "castam_rt.h"

#include <math.h>
#include <string.h>

static ctm_simd_t* ctm_alloc_simd(uint8_t subkind) {
  ctm_simd_t* v = (ctm_simd_t*)ctm_alloc_obj(
      sizeof(ctm_simd_t), CTM_OBJ_SIMD, subkind, 0, 0);
  memset(&v->u, 0, sizeof(v->u));
  return v;
}

static const ctm_simd_t* ctm_as_simd(ctm_val_t v, uint8_t expected_kind, const char* op) {
  if (!ctm_is_ptr(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected SIMD vector in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("SIMD op on reset slot token");
  }
  if (obj->kind != CTM_OBJ_SIMD || obj->subkind != expected_kind) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "SIMD vector kind mismatch in %s", op);
    ctm_trap(msg);
  }
  return (const ctm_simd_t*)obj;
}

static uint16_t ctm_as_mask_bits(ctm_val_t v, uint16_t expected_width, const char* op) {
  if (!ctm_is_mask(v) || ctm_mask_width(v) != expected_width) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Mask%u in %s", (unsigned)expected_width, op);
    ctm_trap(msg);
  }
  return ctm_mask_bits(v);
}

static uint32_t ctm_lane_index(ctm_val_t idx_val, uint32_t width, const char* op) {
  uint64_t idx = 0ULL;
  if (!ctm_fin_to_u64_checked(idx_val, &idx) || idx >= (uint64_t)width) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "SIMD lane index out of bounds in %s", op);
    ctm_trap(msg);
  }
  return (uint32_t)idx;
}

static inline int32_t ctm_u32_to_i32(uint32_t u) {
  int32_t out = 0;
  memcpy(&out, &u, sizeof(out));
  return out;
}

static inline uint32_t ctm_i32_to_u32(int32_t i) {
  uint32_t out = 0U;
  memcpy(&out, &i, sizeof(out));
  return out;
}

static inline float ctm_f32_min(float a, float b) {
  if (isnan(a)) {
    return b;
  }
  if (isnan(b)) {
    return a;
  }
  if (a == 0.0f && b == 0.0f) {
    return (signbit(a) || signbit(b)) ? -0.0f : 0.0f;
  }
  return (a < b) ? a : b;
}

static inline float ctm_f32_max(float a, float b) {
  if (isnan(a)) {
    return b;
  }
  if (isnan(b)) {
    return a;
  }
  if (a == 0.0f && b == 0.0f) {
    return (signbit(a) && signbit(b)) ? -0.0f : 0.0f;
  }
  return (a > b) ? a : b;
}

static inline double ctm_f64_min(double a, double b) {
  if (isnan(a)) {
    return b;
  }
  if (isnan(b)) {
    return a;
  }
  if (a == 0.0 && b == 0.0) {
    return (signbit(a) || signbit(b)) ? -0.0 : 0.0;
  }
  return (a < b) ? a : b;
}

static inline double ctm_f64_max(double a, double b) {
  if (isnan(a)) {
    return b;
  }
  if (isnan(b)) {
    return a;
  }
  if (a == 0.0 && b == 0.0) {
    return (signbit(a) && signbit(b)) ? -0.0 : 0.0;
  }
  return (a > b) ? a : b;
}

/* Vec16u8 + Mask16 */

ctm_val_t ctm_op_vec16u8Splat(ctm_val_t x) {
  uint8_t byte = (uint8_t)(ctm_int_to_u64_mod(x) & 0xFFU);
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  memset(out->u.u8, byte, 16);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec16u8FromArray(ctm_val_t arr_val) {
  if (!ctm_is_ptr(arr_val)) {
    ctm_trap("expected Array in std:vec16u8FromArray");
  }
  ctm_obj_t* obj = ctm_as_ptr(arr_val);
  if (obj->kind != CTM_OBJ_ARRAY) {
    ctm_trap("expected Array in std:vec16u8FromArray");
  }
  if (obj->size != 16U) {
    ctm_trap("vec16u8FromArray requires Array of length 16");
  }
  const ctm_array_t* arr = (const ctm_array_t*)obj;
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  if (obj->subkind == CTM_ARR_U8) {
    memcpy(out->u.u8, ctm_arr_raw_cdata(arr), 16U);
  } else if (obj->subkind == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < 16U; i++) {
      out->u.u8[i] = (uint8_t)(ctm_int_to_u64_mod(arr->elems[i]) & 0xFFU);
    }
  } else {
    for (uint32_t i = 0; i < 16U; i++) {
      ctm_val_t e = ctm_arr_load_boxed(arr, i);
      out->u.u8[i] = ctm_unbox_u8(e);
      ctm_dec(e);
    }
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec16u8LoadRead(ctm_val_t slice_val, ctm_val_t offset_val) {
  if (!ctm_is_ptr(slice_val)) {
    ctm_trap("expected ReadSlice in std:vec16u8LoadRead");
  }
  ctm_obj_t* sobj = ctm_as_ptr(slice_val);
  if (sobj->kind != CTM_OBJ_READ_SLICE) {
    ctm_trap("expected ReadSlice in std:vec16u8LoadRead");
  }
  const ctm_read_slice_t* rs = (const ctm_read_slice_t*)sobj;
  if (!ctm_is_ptr(rs->backing)) {
    ctm_trap("corrupt ReadSlice backing in std:vec16u8LoadRead");
  }
  ctm_obj_t* bobj = ctm_as_ptr(rs->backing);
  if (bobj->kind != CTM_OBJ_MUT_ARRAY) {
    ctm_trap("corrupt ReadSlice backing in std:vec16u8LoadRead");
  }
  const ctm_array_t* backing = (const ctm_array_t*)bobj;
  uint64_t off = 0ULL;
  if (!ctm_nat_to_u64_checked(offset_val, &off)) {
    return ctm_make_none();
  }
  uint64_t len = (uint64_t)backing->hdr.size;
  if (off > len || len - off < 16ULL) {
    return ctm_make_none();
  }
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  if (bobj->subkind == CTM_ARR_U8) {
    memcpy(out->u.u8, ctm_arr_raw_cdata(backing) + (size_t)off, 16U);
  } else if (bobj->subkind == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < 16U; i++) {
      out->u.u8[i] = (uint8_t)(ctm_int_to_u64_mod(backing->elems[off + i]) & 0xFFU);
    }
  } else {
    for (uint32_t i = 0; i < 16U; i++) {
      ctm_val_t e = ctm_arr_load_boxed(backing, (uint32_t)off + i);
      out->u.u8[i] = ctm_unbox_u8(e);
      ctm_dec(e);
    }
  }
  return ctm_make_some(ctm_from_ptr(out));
}

ctm_val_t ctm_op_vec16u8LaneAt(ctm_val_t v, ctm_val_t idx) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_16U8, "std:vec16u8LaneAt");
  uint32_t lane = ctm_lane_index(idx, 16U, "std:vec16u8LaneAt");
  return ctm_make_small_int((int64_t)sv->u.u8[lane]);
}

ctm_val_t ctm_op_vec16u8WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_16U8, "std:vec16u8WithLane");
  uint32_t lane = ctm_lane_index(idx, 16U, "std:vec16u8WithLane");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  memcpy(out->u.u8, sv->u.u8, 16);
  out->u.u8[lane] = (uint8_t)(ctm_int_to_u64_mod(val) & 0xFFU);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec16u8CmpEq(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_16U8, "std:vec16u8CmpEq");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_16U8, "std:vec16u8CmpEq");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 16U; i++) {
    if (va->u.u8[i] == vb->u.u8[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(16U, bits);
}

ctm_val_t ctm_op_vec16u8CmpLt(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_16U8, "std:vec16u8CmpLt");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_16U8, "std:vec16u8CmpLt");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 16U; i++) {
    if (va->u.u8[i] < vb->u.u8[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(16U, bits);
}

ctm_val_t ctm_op_vec16u8BitAnd(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_16U8, "std:vec16u8BitAnd");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_16U8, "std:vec16u8BitAnd");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  for (uint32_t i = 0; i < 16U; i++) {
    out->u.u8[i] = (uint8_t)(va->u.u8[i] & vb->u.u8[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec16u8BitOr(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_16U8, "std:vec16u8BitOr");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_16U8, "std:vec16u8BitOr");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  for (uint32_t i = 0; i < 16U; i++) {
    out->u.u8[i] = (uint8_t)(va->u.u8[i] | vb->u.u8[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec16u8BitXor(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_16U8, "std:vec16u8BitXor");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_16U8, "std:vec16u8BitXor");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  for (uint32_t i = 0; i < 16U; i++) {
    out->u.u8[i] = (uint8_t)(va->u.u8[i] ^ vb->u.u8[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec16u8Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b) {
  uint16_t bits = ctm_as_mask_bits(mask, 16U, "std:vec16u8Select");
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_16U8, "std:vec16u8Select");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_16U8, "std:vec16u8Select");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  for (uint32_t i = 0; i < 16U; i++) {
    out->u.u8[i] = ((bits >> i) & 1U) ? va->u.u8[i] : vb->u.u8[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_mask16ToBitmask(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 16U, "std:mask16ToBitmask");
  return ctm_make_small_int((int64_t)(uint32_t)bits);
}

ctm_val_t ctm_op_mask16Any(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 16U, "std:mask16Any");
  return ctm_make_bool(bits != 0U);
}

ctm_val_t ctm_op_mask16All(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 16U, "std:mask16All");
  return ctm_make_bool(bits == 0xFFFFU);
}

/* Vec4f32 + Mask4 */

ctm_val_t ctm_op_vec4f32Splat(ctm_val_t x) {
  float f = ctm_float32_val(x);
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = f;
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32From4(ctm_val_t a, ctm_val_t b, ctm_val_t c, ctm_val_t d) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  out->u.f32[0] = ctm_float32_val(a);
  out->u.f32[1] = ctm_float32_val(b);
  out->u.f32[2] = ctm_float32_val(c);
  out->u.f32[3] = ctm_float32_val(d);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32LaneAt(ctm_val_t v, ctm_val_t idx) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4F32, "std:vec4f32LaneAt");
  uint32_t lane = ctm_lane_index(idx, 4U, "std:vec4f32LaneAt");
  return ctm_make_float32(sv->u.f32[lane]);
}

ctm_val_t ctm_op_vec4f32WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4F32, "std:vec4f32WithLane");
  uint32_t lane = ctm_lane_index(idx, 4U, "std:vec4f32WithLane");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  memcpy(out->u.f32, sv->u.f32, sizeof(out->u.f32));
  out->u.f32[lane] = ctm_float32_val(val);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Add(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Add");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Add");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = va->u.f32[i] + vb->u.f32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Sub(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Sub");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Sub");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = va->u.f32[i] - vb->u.f32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Mul(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Mul");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Mul");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = va->u.f32[i] * vb->u.f32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Div(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Div");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Div");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = va->u.f32[i] / vb->u.f32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Sqrt(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4F32, "std:vec4f32Sqrt");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = sqrtf(sv->u.f32[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Abs(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4F32, "std:vec4f32Abs");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = fabsf(sv->u.f32[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Neg(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4F32, "std:vec4f32Neg");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = -sv->u.f32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Min(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Min");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Min");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = ctm_f32_min(va->u.f32[i], vb->u.f32[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Max(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Max");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Max");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = ctm_f32_max(va->u.f32[i], vb->u.f32[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32Fma(ctm_val_t a, ctm_val_t b, ctm_val_t c) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Fma");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Fma");
  const ctm_simd_t* vc = ctm_as_simd(c, CTM_SIMD_4F32, "std:vec4f32Fma");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = fmaf(va->u.f32[i], vb->u.f32[i], vc->u.f32[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4f32ReduceAdd(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4F32, "std:vec4f32ReduceAdd");
  float sum01 = sv->u.f32[0] + sv->u.f32[1];
  float sum23 = sv->u.f32[2] + sv->u.f32[3];
  return ctm_make_float32(sum01 + sum23);
}

ctm_val_t ctm_op_vec4f32CmpEq(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32CmpEq");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32CmpEq");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (va->u.f32[i] == vb->u.f32[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(4U, bits);
}

ctm_val_t ctm_op_vec4f32CmpLt(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32CmpLt");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32CmpLt");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (va->u.f32[i] < vb->u.f32[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(4U, bits);
}

ctm_val_t ctm_op_vec4f32CmpLe(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32CmpLe");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32CmpLe");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (va->u.f32[i] <= vb->u.f32[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(4U, bits);
}

ctm_val_t ctm_op_vec4f32Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b) {
  uint16_t bits = ctm_as_mask_bits(mask, 4U, "std:vec4f32Select");
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4F32, "std:vec4f32Select");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4F32, "std:vec4f32Select");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.f32[i] = ((bits >> i) & 1U) ? va->u.f32[i] : vb->u.f32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_mask4ToBitmask(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 4U, "std:mask4ToBitmask");
  return ctm_make_small_int((int64_t)(uint32_t)(bits & 0xFU));
}

ctm_val_t ctm_op_mask4Any(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 4U, "std:mask4Any");
  return ctm_make_bool((bits & 0xFU) != 0U);
}

ctm_val_t ctm_op_mask4All(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 4U, "std:mask4All");
  return ctm_make_bool((bits & 0xFU) == 0xFU);
}

/* Vec2f64 + Mask2 */

ctm_val_t ctm_op_vec2f64Splat(ctm_val_t x) {
  double f = ctm_float_val(x);
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  out->u.f64[0] = f;
  out->u.f64[1] = f;
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64From2(ctm_val_t a, ctm_val_t b) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  out->u.f64[0] = ctm_float_val(a);
  out->u.f64[1] = ctm_float_val(b);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64LaneAt(ctm_val_t v, ctm_val_t idx) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_2F64, "std:vec2f64LaneAt");
  uint32_t lane = ctm_lane_index(idx, 2U, "std:vec2f64LaneAt");
  return ctm_make_float(sv->u.f64[lane]);
}

ctm_val_t ctm_op_vec2f64WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_2F64, "std:vec2f64WithLane");
  uint32_t lane = ctm_lane_index(idx, 2U, "std:vec2f64WithLane");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  out->u.f64[0] = sv->u.f64[0];
  out->u.f64[1] = sv->u.f64[1];
  out->u.f64[lane] = ctm_float_val(val);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Add(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Add");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Add");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = va->u.f64[i] + vb->u.f64[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Sub(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Sub");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Sub");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = va->u.f64[i] - vb->u.f64[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Mul(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Mul");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Mul");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = va->u.f64[i] * vb->u.f64[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Div(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Div");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Div");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = va->u.f64[i] / vb->u.f64[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Sqrt(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_2F64, "std:vec2f64Sqrt");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = sqrt(sv->u.f64[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Abs(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_2F64, "std:vec2f64Abs");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = fabs(sv->u.f64[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Neg(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_2F64, "std:vec2f64Neg");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = -sv->u.f64[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Min(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Min");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Min");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = ctm_f64_min(va->u.f64[i], vb->u.f64[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Max(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Max");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Max");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = ctm_f64_max(va->u.f64[i], vb->u.f64[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64Fma(ctm_val_t a, ctm_val_t b, ctm_val_t c) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Fma");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Fma");
  const ctm_simd_t* vc = ctm_as_simd(c, CTM_SIMD_2F64, "std:vec2f64Fma");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = fma(va->u.f64[i], vb->u.f64[i], vc->u.f64[i]);
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec2f64ReduceAdd(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_2F64, "std:vec2f64ReduceAdd");
  return ctm_make_float(sv->u.f64[0] + sv->u.f64[1]);
}

ctm_val_t ctm_op_vec2f64CmpEq(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64CmpEq");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64CmpEq");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 2U; i++) {
    if (va->u.f64[i] == vb->u.f64[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(2U, bits);
}

ctm_val_t ctm_op_vec2f64CmpLt(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64CmpLt");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64CmpLt");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 2U; i++) {
    if (va->u.f64[i] < vb->u.f64[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(2U, bits);
}

ctm_val_t ctm_op_vec2f64CmpLe(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64CmpLe");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64CmpLe");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 2U; i++) {
    if (va->u.f64[i] <= vb->u.f64[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(2U, bits);
}

ctm_val_t ctm_op_vec2f64Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b) {
  uint16_t bits = ctm_as_mask_bits(mask, 2U, "std:vec2f64Select");
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_2F64, "std:vec2f64Select");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_2F64, "std:vec2f64Select");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  for (uint32_t i = 0; i < 2U; i++) {
    out->u.f64[i] = ((bits >> i) & 1U) ? va->u.f64[i] : vb->u.f64[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_mask2ToBitmask(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 2U, "std:mask2ToBitmask");
  return ctm_make_small_int((int64_t)(uint32_t)(bits & 0x3U));
}

ctm_val_t ctm_op_mask2Any(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 2U, "std:mask2Any");
  return ctm_make_bool((bits & 0x3U) != 0U);
}

ctm_val_t ctm_op_mask2All(ctm_val_t mask) {
  uint16_t bits = ctm_as_mask_bits(mask, 2U, "std:mask2All");
  return ctm_make_bool((bits & 0x3U) == 0x3U);
}

/* Vec4i32 */

ctm_val_t ctm_op_vec4i32Splat(ctm_val_t x) {
  int32_t val = ctm_u32_to_i32((uint32_t)ctm_int_to_u64_mod(x));
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = val;
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32From4(ctm_val_t a, ctm_val_t b, ctm_val_t c, ctm_val_t d) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  out->u.i32[0] = ctm_u32_to_i32((uint32_t)ctm_int_to_u64_mod(a));
  out->u.i32[1] = ctm_u32_to_i32((uint32_t)ctm_int_to_u64_mod(b));
  out->u.i32[2] = ctm_u32_to_i32((uint32_t)ctm_int_to_u64_mod(c));
  out->u.i32[3] = ctm_u32_to_i32((uint32_t)ctm_int_to_u64_mod(d));
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32LaneAt(ctm_val_t v, ctm_val_t idx) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4I32, "std:vec4i32LaneAt");
  uint32_t lane = ctm_lane_index(idx, 4U, "std:vec4i32LaneAt");
  return ctm_make_small_int((int64_t)sv->u.i32[lane]);
}

ctm_val_t ctm_op_vec4i32WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4I32, "std:vec4i32WithLane");
  uint32_t lane = ctm_lane_index(idx, 4U, "std:vec4i32WithLane");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  memcpy(out->u.i32, sv->u.i32, sizeof(out->u.i32));
  out->u.i32[lane] = ctm_u32_to_i32((uint32_t)ctm_int_to_u64_mod(val));
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32Add(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32Add");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32Add");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = ctm_u32_to_i32(ctm_i32_to_u32(va->u.i32[i]) + ctm_i32_to_u32(vb->u.i32[i]));
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32Sub(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32Sub");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32Sub");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = ctm_u32_to_i32(ctm_i32_to_u32(va->u.i32[i]) - ctm_i32_to_u32(vb->u.i32[i]));
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32Mul(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32Mul");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32Mul");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = ctm_u32_to_i32(ctm_i32_to_u32(va->u.i32[i]) * ctm_i32_to_u32(vb->u.i32[i]));
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32BitAnd(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32BitAnd");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32BitAnd");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = ctm_u32_to_i32(ctm_i32_to_u32(va->u.i32[i]) & ctm_i32_to_u32(vb->u.i32[i]));
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32BitOr(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32BitOr");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32BitOr");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = ctm_u32_to_i32(ctm_i32_to_u32(va->u.i32[i]) | ctm_i32_to_u32(vb->u.i32[i]));
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32BitXor(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32BitXor");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32BitXor");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = ctm_u32_to_i32(ctm_i32_to_u32(va->u.i32[i]) ^ ctm_i32_to_u32(vb->u.i32[i]));
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32CmpEq(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32CmpEq");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32CmpEq");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (va->u.i32[i] == vb->u.i32[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(4U, bits);
}

ctm_val_t ctm_op_vec4i32CmpLt(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32CmpLt");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32CmpLt");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (va->u.i32[i] < vb->u.i32[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(4U, bits);
}

ctm_val_t ctm_op_vec4i32Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b) {
  uint16_t bits = ctm_as_mask_bits(mask, 4U, "std:vec4i32Select");
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4I32, "std:vec4i32Select");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4I32, "std:vec4i32Select");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.i32[i] = ((bits >> i) & 1U) ? va->u.i32[i] : vb->u.i32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4i32ReduceAdd(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4I32, "std:vec4i32ReduceAdd");
  uint32_t s01 = ctm_i32_to_u32(sv->u.i32[0]) + ctm_i32_to_u32(sv->u.i32[1]);
  uint32_t s23 = ctm_i32_to_u32(sv->u.i32[2]) + ctm_i32_to_u32(sv->u.i32[3]);
  return ctm_make_small_int((int64_t)ctm_u32_to_i32(s01 + s23));
}

/* Vec4u32 */

ctm_val_t ctm_op_vec4u32Splat(ctm_val_t x) {
  uint32_t val = (uint32_t)ctm_int_to_u64_mod(x);
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = val;
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32From4(ctm_val_t a, ctm_val_t b, ctm_val_t c, ctm_val_t d) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  out->u.u32[0] = (uint32_t)ctm_int_to_u64_mod(a);
  out->u.u32[1] = (uint32_t)ctm_int_to_u64_mod(b);
  out->u.u32[2] = (uint32_t)ctm_int_to_u64_mod(c);
  out->u.u32[3] = (uint32_t)ctm_int_to_u64_mod(d);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32LaneAt(ctm_val_t v, ctm_val_t idx) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4U32, "std:vec4u32LaneAt");
  uint32_t lane = ctm_lane_index(idx, 4U, "std:vec4u32LaneAt");
  return ctm_make_small_int((int64_t)(uint64_t)sv->u.u32[lane]);
}

ctm_val_t ctm_op_vec4u32WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4U32, "std:vec4u32WithLane");
  uint32_t lane = ctm_lane_index(idx, 4U, "std:vec4u32WithLane");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  memcpy(out->u.u32, sv->u.u32, sizeof(out->u.u32));
  out->u.u32[lane] = (uint32_t)ctm_int_to_u64_mod(val);
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32Add(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32Add");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32Add");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = va->u.u32[i] + vb->u.u32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32Sub(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32Sub");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32Sub");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = va->u.u32[i] - vb->u.u32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32Mul(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32Mul");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32Mul");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = va->u.u32[i] * vb->u.u32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32BitAnd(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32BitAnd");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32BitAnd");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = va->u.u32[i] & vb->u.u32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32BitOr(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32BitOr");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32BitOr");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = va->u.u32[i] | vb->u.u32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32BitXor(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32BitXor");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32BitXor");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = va->u.u32[i] ^ vb->u.u32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32CmpEq(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32CmpEq");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32CmpEq");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (va->u.u32[i] == vb->u.u32[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(4U, bits);
}

ctm_val_t ctm_op_vec4u32CmpLt(ctm_val_t a, ctm_val_t b) {
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32CmpLt");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32CmpLt");
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (va->u.u32[i] < vb->u.u32[i]) {
      bits |= (uint16_t)(1U << i);
    }
  }
  return ctm_make_mask(4U, bits);
}

ctm_val_t ctm_op_vec4u32Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b) {
  uint16_t bits = ctm_as_mask_bits(mask, 4U, "std:vec4u32Select");
  const ctm_simd_t* va = ctm_as_simd(a, CTM_SIMD_4U32, "std:vec4u32Select");
  const ctm_simd_t* vb = ctm_as_simd(b, CTM_SIMD_4U32, "std:vec4u32Select");
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  for (uint32_t i = 0; i < 4U; i++) {
    out->u.u32[i] = ((bits >> i) & 1U) ? va->u.u32[i] : vb->u.u32[i];
  }
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_vec4u32ReduceAdd(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4U32, "std:vec4u32ReduceAdd");
  uint32_t s01 = sv->u.u32[0] + sv->u.u32[1];
  uint32_t s23 = sv->u.u32[2] + sv->u.u32[3];
  return ctm_make_small_int((int64_t)(uint64_t)(s01 + s23));
}

/* Unboxed SIMD box/unbox and array load helpers */

uint32_t ctm_simd_lane_index_slow(ctm_val_t idx_val, uint32_t width, const char* op) {
  return ctm_lane_index(idx_val, width, op);
}

ctm_val_t ctm_box_v16u8(ctm_v16u8_t v) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_16U8);
  memcpy(out->u.u8, &v, 16);
  return ctm_from_ptr(out);
}

ctm_v16u8_t ctm_unbox_v16u8(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_16U8, "unbox-vec16u8");
  ctm_v16u8_t out;
  memcpy(&out, sv->u.u8, 16);
  return out;
}

ctm_val_t ctm_box_v4f32(ctm_v4f32_t v) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4F32);
  memcpy(out->u.f32, &v, 16);
  return ctm_from_ptr(out);
}

ctm_v4f32_t ctm_unbox_v4f32(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4F32, "unbox-vec4f32");
  ctm_v4f32_t out;
  memcpy(&out, sv->u.f32, 16);
  return out;
}

ctm_val_t ctm_box_v2f64(ctm_v2f64_t v) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_2F64);
  memcpy(out->u.f64, &v, 16);
  return ctm_from_ptr(out);
}

ctm_v2f64_t ctm_unbox_v2f64(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_2F64, "unbox-vec2f64");
  ctm_v2f64_t out;
  memcpy(&out, sv->u.f64, 16);
  return out;
}

ctm_val_t ctm_box_v4i32(ctm_v4i32_t v) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4I32);
  memcpy(out->u.i32, &v, 16);
  return ctm_from_ptr(out);
}

ctm_v4i32_t ctm_unbox_v4i32(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4I32, "unbox-vec4i32");
  ctm_v4i32_t out;
  memcpy(&out, sv->u.i32, 16);
  return out;
}

ctm_val_t ctm_box_v4u32(ctm_v4u32_t v) {
  ctm_simd_t* out = ctm_alloc_simd(CTM_SIMD_4U32);
  memcpy(out->u.u32, &v, 16);
  return ctm_from_ptr(out);
}

ctm_v4u32_t ctm_unbox_v4u32(ctm_val_t v) {
  const ctm_simd_t* sv = ctm_as_simd(v, CTM_SIMD_4U32, "unbox-vec4u32");
  ctm_v4u32_t out;
  memcpy(&out, sv->u.u32, 16);
  return out;
}

ctm_v16u8_t ctm_u_vec16u8FromArray(ctm_val_t arr_val) {
  if (!ctm_is_ptr(arr_val)) {
    ctm_trap("expected Array in std:vec16u8FromArray");
  }
  ctm_obj_t* obj = ctm_as_ptr(arr_val);
  if (obj->kind != CTM_OBJ_ARRAY) {
    ctm_trap("expected Array in std:vec16u8FromArray");
  }
  if (obj->size != 16U) {
    ctm_trap("vec16u8FromArray requires Array of length 16");
  }
  const ctm_array_t* arr = (const ctm_array_t*)obj;
  uint8_t buf[16];
  if (obj->subkind == CTM_ARR_U8) {
    memcpy(buf, ctm_arr_raw_cdata(arr), 16U);
  } else if (obj->subkind == CTM_ARR_BOXED) {
    for (uint32_t i = 0; i < 16U; i++) {
      buf[i] = ctm_unbox_u8(arr->elems[i]);
    }
  } else {
    for (uint32_t i = 0; i < 16U; i++) {
      ctm_val_t e = ctm_arr_load_boxed(arr, i);
      buf[i] = ctm_unbox_u8(e);
      ctm_dec(e);
    }
  }
  ctm_v16u8_t out;
  memcpy(&out, buf, 16);
  return out;
}
