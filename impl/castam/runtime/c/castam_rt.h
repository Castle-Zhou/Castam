#ifndef CASTAM_RT_H
#define CASTAM_RT_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdnoreturn.h>

#ifdef __cplusplus
extern "C" {
#endif

/**
 * 64-bit tagged runtime value.
 *
 * Primary 2-bit tag (bits[1:0]):
 * - 00: 0 is CTM_NULL_SLOT; non-zero is an 8-byte aligned ctm_obj_t*.
 * - 01: 62-bit signed SmallInt in [-2^61, 2^61 - 1].
 * - 10: 62-bit unsigned SmallNat in [0, 2^62 - 1].
 * - 11: immediate value with 4-bit subtag in bits[5:2] and 58-bit payload in bits[63:6].
 */
typedef uint64_t ctm_val_t;

typedef ctm_val_t (*ctm_apply_fn_t)(const ctm_val_t* argv);

#define CTM_TAG_MASK       3ULL
#define CTM_TAG_PTR        0ULL
#define CTM_TAG_SMALLINT   1ULL
#define CTM_TAG_SMALLNAT   2ULL
#define CTM_TAG_IMM        3ULL

#define CTM_IMM_SUBTAG_UNIT   0ULL
#define CTM_IMM_SUBTAG_BOOL   1ULL
#define CTM_IMM_SUBTAG_CHAR   2ULL
#define CTM_IMM_SUBTAG_FIN    3ULL
#define CTM_IMM_SUBTAG_HANDLE 4ULL
#define CTM_IMM_SUBTAG_MASK   5ULL
#define CTM_IMM_SUBTAG_BOUNCE 15ULL

#define CTM_MAKE_IMM(subtag, payload) \
  ((((uint64_t)(payload)) << 6) | (((uint64_t)(subtag)) << 2) | CTM_TAG_IMM)

#define CTM_NULL_SLOT       ((ctm_val_t)0ULL)
#define CTM_UNIT            ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_UNIT, 0ULL))
#define CTM_FALSE           ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_BOOL, 0ULL))
#define CTM_TRUE            ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_BOOL, 1ULL))
#define CTM_OSWORLD_READY   ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_HANDLE, 0ULL))
#define CTM_OSWORLD_RUNNING ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_HANDLE, 1ULL))
#define CTM_OSWORLD_DONE    ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_HANDLE, 2ULL))
#define CTM_IO              ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_HANDLE, 3ULL))
#define CTM_BOUNCE          ((ctm_val_t)CTM_MAKE_IMM(CTM_IMM_SUBTAG_BOUNCE, 0ULL))

#define CTM_SMALL_INT_MIN   (-(INT64_C(1) << 61))
#define CTM_SMALL_INT_MAX   ((INT64_C(1) << 61) - 1)
#define CTM_SMALL_NAT_MAX   ((UINT64_C(1) << 62) - 1ULL)
#define CTM_SMALL_FIN_MAX   ((UINT64_C(1) << 58) - 1ULL)

#define CTM_FLAG_IMMORTAL   (UINT64_C(1) << 63)
#define CTM_FLAG_SHARED     (UINT64_C(1) << 62)
#define CTM_RC_MASK         ((UINT64_C(1) << 62) - 1ULL)

enum ctm_obj_kind {
  CTM_OBJ_CTOR       = 1,
  CTM_OBJ_RECORD     = 2,
  CTM_OBJ_CLOSURE    = 3,
  CTM_OBJ_STRING     = 4,
  CTM_OBJ_ARRAY      = 5,
  CTM_OBJ_BIGINT     = 6,
  CTM_OBJ_BIGNAT     = 7,
  CTM_OBJ_FLOAT      = 8,
  CTM_OBJ_SEED       = 9,
  CTM_OBJ_HANDLE     = 10,
  CTM_OBJ_SLOT_TOKEN = 11,
  CTM_OBJ_MUT_ARRAY  = 12,
  CTM_OBJ_READ_SLICE = 13,
  CTM_OBJ_SIMD       = 14
};

enum ctm_simd_kind {
  CTM_SIMD_16U8 = 0,
  CTM_SIMD_4F32 = 1,
  CTM_SIMD_2F64 = 2,
  CTM_SIMD_4I32 = 3,
  CTM_SIMD_4U32 = 4
};

enum ctm_ctor_tag_kind {
  CTM_TAG_KIND_INT  = 0,
  CTM_TAG_KIND_STR  = 1,
  CTM_TAG_KIND_UNIT = 2
};

enum ctm_bignat_subkind {
  CTM_BIGNAT_NAT = 0,
  CTM_BIGNAT_FIN = 1
};

enum ctm_float_subkind {
  CTM_FLOAT_64 = 0,
  CTM_FLOAT_32 = 1
};

enum ctm_handle_subkind {
  CTM_HANDLE_READER = 0,
  CTM_HANDLE_WRITER = 1
};

typedef struct {
  _Atomic uint64_t rc_flags;
  uint8_t kind;
  uint8_t subkind;
  uint16_t arity;
  uint32_t size;
} ctm_obj_t;

_Static_assert(sizeof(ctm_obj_t) == 16, "ctm_obj_t must be 16 bytes");
_Static_assert(_Alignof(ctm_obj_t) >= 8, "ctm_obj_t must be at least 8-byte aligned");

typedef struct {
  ctm_obj_t hdr;
  int64_t int_tag;
  const char* str_tag;
  const char* name;
  const char* unique_id;
  ctm_val_t slots[];
} ctm_ctor_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_val_t slots[];
} ctm_record_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_apply_fn_t apply_fn;
  ctm_val_t env[];
} ctm_closure_t;

typedef struct {
  ctm_obj_t hdr;
  uint32_t byte_len;
  uint32_t char_len;
  char bytes[];
} ctm_string_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_val_t elems[];
} ctm_array_t;

typedef struct {
  ctm_obj_t hdr;
  ctm_val_t backing;
} ctm_read_slice_t;

typedef struct {
  ctm_obj_t hdr;
  union {
    uint8_t u8[16];
    float f32[4];
    double f64[2];
    int32_t i32[4];
    uint32_t u32[4];
  } u;
} ctm_simd_t;

typedef struct {
  ctm_obj_t hdr;
  uint32_t limbs[];
} ctm_bigint_t;

typedef struct {
  ctm_obj_t hdr;
  double value;
} ctm_float_t;

typedef struct {
  ctm_obj_t hdr;
  uint64_t state;
} ctm_seed_t;

typedef struct {
  ctm_obj_t hdr;
  FILE* fp;
  uint8_t is_standard;
  uint8_t closed;
} ctm_handle_t;

/* Verify flexible array offsets match fixed-array static literal layouts. */
typedef struct { ctm_obj_t hdr; int64_t int_tag; const char* str_tag; const char* name; const char* unique_id; ctm_val_t slots[1]; } ctm_ctor_lit1_t;
typedef struct { ctm_obj_t hdr; ctm_val_t slots[1]; } ctm_record_lit1_t;
typedef struct { ctm_obj_t hdr; ctm_apply_fn_t apply_fn; ctm_val_t env[1]; } ctm_closure_lit1_t;
typedef struct { ctm_obj_t hdr; uint32_t byte_len; uint32_t char_len; char bytes[1]; } ctm_string_lit1_t;
typedef struct { ctm_obj_t hdr; ctm_val_t elems[1]; } ctm_array_lit1_t;
typedef struct { ctm_obj_t hdr; uint32_t limbs[1]; } ctm_bigint_lit1_t;

_Static_assert(offsetof(ctm_ctor_t, slots) == offsetof(ctm_ctor_lit1_t, slots), "ctor slots offset mismatch");
_Static_assert(offsetof(ctm_record_t, slots) == offsetof(ctm_record_lit1_t, slots), "record slots offset mismatch");
_Static_assert(offsetof(ctm_closure_t, env) == offsetof(ctm_closure_lit1_t, env), "closure env offset mismatch");
_Static_assert(offsetof(ctm_string_t, bytes) == offsetof(ctm_string_lit1_t, bytes), "string bytes offset mismatch");
_Static_assert(offsetof(ctm_array_t, elems) == offsetof(ctm_array_lit1_t, elems), "array elems offset mismatch");
_Static_assert(offsetof(ctm_bigint_t, limbs) == offsetof(ctm_bigint_lit1_t, limbs), "bigint limbs offset mismatch");
_Static_assert(sizeof(ctm_float_t) == 24, "ctm_float_t must be 24 bytes");
_Static_assert(offsetof(ctm_simd_t, u) == 16, "ctm_simd_t payload must start at offset 16");
_Static_assert(sizeof(ctm_simd_t) == 32, "ctm_simd_t must be 32 bytes");

typedef struct {
  ctm_apply_fn_t fn;
  uint32_t argc;
  ctm_val_t inline_args[64];
  ctm_val_t* heap_args;
} ctm_tail_t;

typedef struct {
  const char* name;
  ctm_val_t (*init_fn)(void);
  uint8_t state;
  ctm_val_t value;
} ctm_global_cell_t;

extern _Atomic int64_t ctm_live_objects;
extern _Thread_local int ctm_tail_budget;
extern _Thread_local ctm_tail_t ctm_tls_tail;
extern int ctm_exit_code;

noreturn void ctm_trap(const char* msg);
void ctm_runtime_init(int argc, char** argv);
void ctm_check_leaks_on_exit(void);

/* Tagging and immediate helpers */

static inline bool ctm_is_ptr(ctm_val_t v) {
  return (v & CTM_TAG_MASK) == CTM_TAG_PTR && v != CTM_NULL_SLOT;
}

static inline ctm_obj_t* ctm_as_ptr(ctm_val_t v) {
  return (ctm_obj_t*)(uintptr_t)v;
}

static inline ctm_val_t ctm_from_ptr(void* p) {
  return (ctm_val_t)(uintptr_t)p;
}

static inline bool ctm_is_small_int(ctm_val_t v) {
  return (v & CTM_TAG_MASK) == CTM_TAG_SMALLINT;
}

static inline bool ctm_is_small_nat(ctm_val_t v) {
  return (v & CTM_TAG_MASK) == CTM_TAG_SMALLNAT;
}

static inline bool ctm_is_imm(ctm_val_t v) {
  return (v & CTM_TAG_MASK) == CTM_TAG_IMM;
}

static inline uint64_t ctm_imm_subtag(ctm_val_t v) {
  return (v >> 2) & 0xFULL;
}

static inline uint64_t ctm_imm_payload(ctm_val_t v) {
  return v >> 6;
}

static inline ctm_val_t ctm_make_small_int(int64_t n) {
  return (((uint64_t)n) << 2) | CTM_TAG_SMALLINT;
}

static inline int64_t ctm_small_int_val(ctm_val_t v) {
  uint64_t u = v >> 2;
  return (int64_t)(u ^ (UINT64_C(1) << 61)) - (INT64_C(1) << 61);
}

static inline ctm_val_t ctm_make_small_nat(uint64_t n) {
  return (n << 2) | CTM_TAG_SMALLNAT;
}

static inline uint64_t ctm_small_nat_val(ctm_val_t v) {
  return v >> 2;
}

static inline ctm_val_t ctm_make_bool(bool b) {
  return b ? CTM_TRUE : CTM_FALSE;
}

static inline bool ctm_is_bool(ctm_val_t v) {
  return v == CTM_TRUE || v == CTM_FALSE;
}

static inline bool ctm_bool_val(ctm_val_t v) {
  return v == CTM_TRUE;
}

static inline ctm_val_t ctm_make_char(uint32_t cp) {
  return CTM_MAKE_IMM(CTM_IMM_SUBTAG_CHAR, (uint64_t)cp);
}

static inline bool ctm_is_char(ctm_val_t v) {
  return ctm_is_imm(v) && ctm_imm_subtag(v) == CTM_IMM_SUBTAG_CHAR;
}

static inline uint32_t ctm_char_val(ctm_val_t v) {
  return (uint32_t)ctm_imm_payload(v);
}

static inline ctm_val_t ctm_make_small_fin(uint64_t n) {
  return CTM_MAKE_IMM(CTM_IMM_SUBTAG_FIN, n);
}

static inline bool ctm_is_small_fin(ctm_val_t v) {
  return ctm_is_imm(v) && ctm_imm_subtag(v) == CTM_IMM_SUBTAG_FIN;
}

static inline uint64_t ctm_small_fin_val(ctm_val_t v) {
  return ctm_imm_payload(v);
}

static inline ctm_val_t ctm_make_mask(uint16_t width, uint16_t bits) {
  return CTM_MAKE_IMM(CTM_IMM_SUBTAG_MASK,
                      (((uint64_t)width) << 16) | ((uint64_t)bits & 0xFFFFULL));
}

static inline bool ctm_is_mask(ctm_val_t v) {
  return ctm_is_imm(v) && ctm_imm_subtag(v) == CTM_IMM_SUBTAG_MASK;
}

static inline uint16_t ctm_mask_width(ctm_val_t v) {
  return (uint16_t)(ctm_imm_payload(v) >> 16);
}

static inline uint16_t ctm_mask_bits(ctm_val_t v) {
  return (uint16_t)(ctm_imm_payload(v) & 0xFFFFULL);
}

static inline bool ctm_nat_is_zero(ctm_val_t v) {
  return v == ctm_make_small_nat(0);
}

static inline bool ctm_fin_is_zero(ctm_val_t v) {
  return v == ctm_make_small_fin(0);
}

/* Perceus RC primitives */

void ctm_inc_slow(ctm_obj_t* obj, uint64_t count);
void ctm_dec_slow(ctm_obj_t* obj);
void ctm_free_obj(ctm_obj_t* obj);
void ctm_mark_shared(ctm_val_t v);
void ctm_mark_immortal(ctm_val_t v);
void ctm_release(ctm_val_t v);

static inline void ctm_inc(ctm_val_t v, uint64_t count) {
  if (count == 0) {
    ctm_trap("inc count must be >= 1");
  }
  if (!ctm_is_ptr(v)) {
    return;
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("inc on reset slot token");
  }
  uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
  if (rf & CTM_FLAG_IMMORTAL) {
    return;
  }
  if (!(rf & CTM_FLAG_SHARED)) {
    atomic_store_explicit(&obj->rc_flags, rf + count, memory_order_relaxed);
    return;
  }
  ctm_inc_slow(obj, count);
}

static inline void ctm_dec(ctm_val_t v) {
  if (!ctm_is_ptr(v)) {
    return;
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
  if (rf & CTM_FLAG_IMMORTAL) {
    return;
  }
  if (!(rf & CTM_FLAG_SHARED)) {
    if (rf > 1) {
      atomic_store_explicit(&obj->rc_flags, rf - 1, memory_order_relaxed);
      return;
    }
    if (rf == 0) {
      ctm_trap("double free");
    }
    ctm_free_obj(obj);
    return;
  }
  ctm_dec_slow(obj);
}

/* Heap allocation, reuse, projection, closures, trampoline, globals */

void* ctm_alloc_obj(size_t bytes, uint8_t kind, uint8_t subkind, uint16_t arity, uint32_t size);

ctm_val_t ctm_alloc_ctor(uint8_t tag_kind, int64_t int_tag, const char* str_tag,
                         const char* name, const char* unique_id,
                         uint32_t nslots, const ctm_val_t* slots);
ctm_val_t ctm_alloc_record(uint32_t nslots, const ctm_val_t* slots);
ctm_val_t ctm_reset_ctor(ctm_val_t v, uint32_t expected_slots);
ctm_val_t ctm_reset_record(ctm_val_t v, uint32_t expected_slots);
ctm_val_t ctm_reuse_ctor(ctm_val_t slot, uint8_t tag_kind, int64_t int_tag,
                         const char* str_tag, const char* name,
                         const char* unique_id, uint32_t nslots,
                         const ctm_val_t* slots);
ctm_val_t ctm_reuse_record(ctm_val_t slot, uint32_t nslots, const ctm_val_t* slots);

ctm_val_t ctm_proj(ctm_val_t rec, uint32_t slot);
ctm_val_t ctm_ctor_slot(ctm_val_t ctor, uint32_t slot);
bool ctm_ctor_matches(ctm_val_t scrut, uint8_t tag_kind, int64_t int_tag,
                      const char* str_tag, const char* name,
                      const char* unique_id);

ctm_val_t ctm_alloc_closure(ctm_apply_fn_t apply_fn, uint32_t fn_arity,
                            uint32_t env_len, const ctm_val_t* env);
ctm_val_t ctm_call_indirect(ctm_val_t callee, uint32_t argc, const ctm_val_t* args);
ctm_val_t ctm_tail_call_indirect(ctm_val_t callee, uint32_t argc, const ctm_val_t* args);

ctm_val_t ctm_bounce_v(ctm_apply_fn_t fn, uint32_t argc, const ctm_val_t* argv);
ctm_val_t ctm_resolve_slow(ctm_val_t v);

static inline ctm_val_t ctm_resolve(ctm_val_t v) {
  if (v == CTM_BOUNCE) {
    return ctm_resolve_slow(v);
  }
  return v;
}

ctm_val_t ctm_force_global(ctm_global_cell_t* cell);

static inline ctm_val_t ctm_global_get(ctm_global_cell_t* cell) {
  if (cell->state == 2) {
    return cell->value;
  }
  return ctm_force_global(cell);
}

/* Numeric, string, float, and ADT construction helpers */

ctm_val_t ctm_make_float(double x);
ctm_val_t ctm_make_float32(float x);
double ctm_float_val(ctm_val_t v);
float ctm_float32_val(ctm_val_t v);

ctm_val_t ctm_int_from_i64(int64_t n);
ctm_val_t ctm_int_from_u64(uint64_t n);
ctm_val_t ctm_nat_from_u64(uint64_t n);
ctm_val_t ctm_make_fin(uint64_t n);
uint64_t ctm_int_to_u64_mod(ctm_val_t v);
bool ctm_int_to_u64_checked(ctm_val_t v, uint64_t* out);
bool ctm_int_to_i64_checked(ctm_val_t v, int64_t* out);
bool ctm_nat_to_u64_checked(ctm_val_t v, uint64_t* out);
bool ctm_fin_to_u64_checked(ctm_val_t v, uint64_t* out);

ctm_val_t ctm_nat_succ_consume(ctm_val_t x);
ctm_val_t ctm_nat_pred_owned(ctm_val_t scrut);
ctm_val_t ctm_fin_succ_consume(ctm_val_t x);
ctm_val_t ctm_fin_pred_owned(ctm_val_t scrut);

ctm_val_t ctm_string_from_bytes(const char* bytes, uint32_t byte_len);
ctm_val_t ctm_string_from_cstr(const char* s);
const ctm_string_t* ctm_as_string(ctm_val_t v, const char* op);

ctm_val_t ctm_make_none(void);
ctm_val_t ctm_make_some(ctm_val_t val);
ctm_val_t ctm_make_ok(ctm_val_t val);
ctm_val_t ctm_make_err(ctm_val_t err);
ctm_val_t ctm_make_nil(void);
ctm_val_t ctm_make_cons(ctm_val_t head, ctm_val_t tail);

/* Exact-rational float helpers shared between bigint.c and oracle.c */
ctm_val_t ctm_bigint_format_float(double value, bool is_f32);
ctm_val_t ctm_bigint_format_float_fixed(double value, uint32_t digits);
bool ctm_bigint_parse_float(const char* bytes, uint32_t byte_len, double* out);
ctm_val_t ctm_bigint_from_double_exact(double value, int round_mode);
double ctm_bigint_to_double(ctm_val_t v);
float ctm_bigint_to_float32(ctm_val_t v);

/* Value formatting and printing */
ctm_val_t ctm_format_value(ctm_val_t v);
void ctm_print_value(ctm_val_t v);

/* Pure oracles (356) */

ctm_val_t ctm_op_eqInt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltInt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addInt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulInt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negInt(ctm_val_t a);
ctm_val_t ctm_op_divInt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modInt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showInt(ctm_val_t a);

ctm_val_t ctm_op_eqFloat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltFloat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addFloat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulFloat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negFloat(ctm_val_t a);
ctm_val_t ctm_op_divFloat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showFloat(ctm_val_t a);

ctm_val_t ctm_op_eqFloat32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltFloat32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addFloat32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulFloat32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negFloat32(ctm_val_t a);
ctm_val_t ctm_op_divFloat32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showFloat32(ctm_val_t a);

ctm_val_t ctm_op_eqInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negInt8(ctm_val_t a);
ctm_val_t ctm_op_divInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showInt8(ctm_val_t a);

ctm_val_t ctm_op_eqInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negInt16(ctm_val_t a);
ctm_val_t ctm_op_divInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showInt16(ctm_val_t a);

ctm_val_t ctm_op_eqInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negInt32(ctm_val_t a);
ctm_val_t ctm_op_divInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showInt32(ctm_val_t a);

ctm_val_t ctm_op_eqInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negInt64(ctm_val_t a);
ctm_val_t ctm_op_divInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showInt64(ctm_val_t a);

ctm_val_t ctm_op_eqUInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltUInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addUInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulUInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negUInt8(ctm_val_t a);
ctm_val_t ctm_op_divUInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modUInt8(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showUInt8(ctm_val_t a);

ctm_val_t ctm_op_eqUInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltUInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addUInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulUInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negUInt16(ctm_val_t a);
ctm_val_t ctm_op_divUInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modUInt16(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showUInt16(ctm_val_t a);

ctm_val_t ctm_op_eqUInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltUInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addUInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulUInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negUInt32(ctm_val_t a);
ctm_val_t ctm_op_divUInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modUInt32(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showUInt32(ctm_val_t a);

ctm_val_t ctm_op_eqUInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltUInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addUInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulUInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negUInt64(ctm_val_t a);
ctm_val_t ctm_op_divUInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_modUInt64(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showUInt64(ctm_val_t a);

ctm_val_t ctm_op_floatFromInt(ctm_val_t a);
ctm_val_t ctm_op_float32FromInt(ctm_val_t a);
ctm_val_t ctm_op_float32ToFloat(ctm_val_t a);
ctm_val_t ctm_op_floatToFloat32(ctm_val_t a);
ctm_val_t ctm_op_int8ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToInt8(ctm_val_t a);
ctm_val_t ctm_op_int16ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToInt16(ctm_val_t a);
ctm_val_t ctm_op_int32ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToInt32(ctm_val_t a);
ctm_val_t ctm_op_int64ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToInt64(ctm_val_t a);
ctm_val_t ctm_op_uint8ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToUInt8(ctm_val_t a);
ctm_val_t ctm_op_uint16ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToUInt16(ctm_val_t a);
ctm_val_t ctm_op_uint32ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToUInt32(ctm_val_t a);
ctm_val_t ctm_op_uint64ToInt(ctm_val_t a);
ctm_val_t ctm_op_intToUInt64(ctm_val_t a);

ctm_val_t ctm_op_eqString(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltString(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_concatString(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_formatFloatFixed(ctm_val_t f, ctm_val_t digits);
ctm_val_t ctm_op_eqChar(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltChar(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_showChar(ctm_val_t c);
ctm_val_t ctm_op_intParse(ctm_val_t s);
ctm_val_t ctm_op_floatParse(ctm_val_t s);
ctm_val_t ctm_op_floatFloor(ctm_val_t f);
ctm_val_t ctm_op_floatCeil(ctm_val_t f);
ctm_val_t ctm_op_floatRound(ctm_val_t f);
ctm_val_t ctm_op_floatToBits(ctm_val_t f);
ctm_val_t ctm_op_bitsToFloat(ctm_val_t bits);
ctm_val_t ctm_op_seedFromInt(ctm_val_t n);
ctm_val_t ctm_op_seedNext(ctm_val_t seed);

ctm_val_t ctm_op_arrayFromVect(ctm_val_t vect);
ctm_val_t ctm_op_arrayToVect(ctm_val_t arr);
ctm_val_t ctm_op_arrayAt(ctm_val_t arr, ctm_val_t idx);
ctm_val_t ctm_op_arrayModify(ctm_val_t arr, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_arraySlice(ctm_val_t bound, ctm_val_t arr, ctm_val_t start, ctm_val_t count);
ctm_val_t ctm_op_prefetchArray(ctm_val_t arr, ctm_val_t idx);
ctm_val_t ctm_op_mutArrayNew(ctm_val_t n, ctm_val_t init);
ctm_val_t ctm_op_mutArrayThaw(ctm_val_t arr);
ctm_val_t ctm_op_mutArrayFreeze(ctm_val_t arr);
ctm_val_t ctm_op_mutArrayDispose(ctm_val_t arr);
ctm_val_t ctm_op_mutArrayGet(ctm_val_t arr, ctm_val_t idx);
ctm_val_t ctm_op_mutArraySet(ctm_val_t arr, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_mutArraySwap(ctm_val_t arr, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_mutArrayCopyFromArray(ctm_val_t dst, ctm_val_t dst_off,
                                       ctm_val_t src, ctm_val_t src_off,
                                       ctm_val_t len);
ctm_val_t ctm_op_mutArrayCopyFromSlice(ctm_val_t dst, ctm_val_t dst_off,
                                       ctm_val_t src, ctm_val_t src_off,
                                       ctm_val_t len);
ctm_val_t ctm_op_readSliceAt(ctm_val_t slice, ctm_val_t idx);
ctm_val_t ctm_op_mutArrayWithReadView(ctm_val_t arr, ctm_val_t fn);
ctm_val_t ctm_op_prefetchRead(ctm_val_t slice, ctm_val_t idx);

ctm_val_t ctm_op_stringLength(ctm_val_t s);
ctm_val_t ctm_op_stringCharAt(ctm_val_t s, ctm_val_t idx);
ctm_val_t ctm_op_stringToChars(ctm_val_t s);
ctm_val_t ctm_op_stringFromChars(ctm_val_t chars);
ctm_val_t ctm_op_stringSubstring(ctm_val_t s, ctm_val_t start, ctm_val_t count);
ctm_val_t ctm_op_stringLines(ctm_val_t s);
ctm_val_t ctm_op_stringWords(ctm_val_t s);
ctm_val_t ctm_op_stringSplit(ctm_val_t s, ctm_val_t sep);
ctm_val_t ctm_op_stringJoin(ctm_val_t parts, ctm_val_t sep);
ctm_val_t ctm_op_stringTrim(ctm_val_t s);
ctm_val_t ctm_op_stringStartsWith(ctm_val_t s, ctm_val_t prefix);
ctm_val_t ctm_op_stringEndsWith(ctm_val_t s, ctm_val_t suffix);
ctm_val_t ctm_op_stringToUpper(ctm_val_t s);
ctm_val_t ctm_op_stringToLower(ctm_val_t s);
ctm_val_t ctm_op_stringContains(ctm_val_t s, ctm_val_t needle);

ctm_val_t ctm_op_charIsDigit(ctm_val_t c);
ctm_val_t ctm_op_charIsAlpha(ctm_val_t c);
ctm_val_t ctm_op_charIsSpace(ctm_val_t c);
ctm_val_t ctm_op_charToUpper(ctm_val_t c);
ctm_val_t ctm_op_charToLower(ctm_val_t c);
ctm_val_t ctm_op_charToInt(ctm_val_t c);
ctm_val_t ctm_op_charFromInt(ctm_val_t code);

ctm_val_t ctm_op_decPositive(ctm_val_t n);
ctm_val_t ctm_op_intMeasure(ctm_val_t n);
ctm_val_t ctm_op_intMeasureStep(ctm_val_t n);
ctm_val_t ctm_op_plus(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulNat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_eqNat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_lessNat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_natSub(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_natToInt(ctm_val_t n);
ctm_val_t ctm_op_finToInt(ctm_val_t bound, ctm_val_t fi);
ctm_val_t ctm_op_integerToFin(ctm_val_t idx, ctm_val_t bound);
ctm_val_t ctm_op_uint64ToFin(ctm_val_t idx, ctm_val_t bound);
ctm_val_t ctm_op_natToFin(ctm_val_t idx, ctm_val_t bound);
ctm_val_t ctm_op_half(ctm_val_t n);
ctm_val_t ctm_op_isOdd(ctm_val_t n);
ctm_val_t ctm_op_pred(ctm_val_t n);

#define CTM_DECL_BITS_FAMILY(NAME) \
  ctm_val_t ctm_op_bitAnd##NAME(ctm_val_t a, ctm_val_t b); \
  ctm_val_t ctm_op_bitOr##NAME(ctm_val_t a, ctm_val_t b); \
  ctm_val_t ctm_op_bitXor##NAME(ctm_val_t a, ctm_val_t b); \
  ctm_val_t ctm_op_bitNot##NAME(ctm_val_t a); \
  ctm_val_t ctm_op_shl##NAME(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_shr##NAME(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_rotl##NAME(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_rotr##NAME(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_popcount##NAME(ctm_val_t a); \
  ctm_val_t ctm_op_clz##NAME(ctm_val_t a); \
  ctm_val_t ctm_op_ctz##NAME(ctm_val_t a)

CTM_DECL_BITS_FAMILY(Int8);
ctm_val_t ctm_op_sarInt8(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(Int16);
ctm_val_t ctm_op_sarInt16(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(Int32);
ctm_val_t ctm_op_sarInt32(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(Int64);
ctm_val_t ctm_op_sarInt64(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(UInt8);
CTM_DECL_BITS_FAMILY(UInt16);
CTM_DECL_BITS_FAMILY(UInt32);
CTM_DECL_BITS_FAMILY(UInt64);
#undef CTM_DECL_BITS_FAMILY

/* 128-bit portable SIMD oracles (:simd-v1, 86) */

ctm_val_t ctm_op_vec16u8Splat(ctm_val_t x);
ctm_val_t ctm_op_vec16u8FromArray(ctm_val_t arr);
ctm_val_t ctm_op_vec16u8LoadRead(ctm_val_t slice, ctm_val_t offset);
ctm_val_t ctm_op_vec16u8LaneAt(ctm_val_t v, ctm_val_t idx);
ctm_val_t ctm_op_vec16u8WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_vec16u8CmpEq(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec16u8CmpLt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec16u8BitAnd(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec16u8BitOr(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec16u8BitXor(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec16u8Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mask16ToBitmask(ctm_val_t mask);
ctm_val_t ctm_op_mask16Any(ctm_val_t mask);
ctm_val_t ctm_op_mask16All(ctm_val_t mask);

ctm_val_t ctm_op_vec4f32Splat(ctm_val_t x);
ctm_val_t ctm_op_vec4f32From4(ctm_val_t a, ctm_val_t b, ctm_val_t c, ctm_val_t d);
ctm_val_t ctm_op_vec4f32LaneAt(ctm_val_t v, ctm_val_t idx);
ctm_val_t ctm_op_vec4f32WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_vec4f32Add(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32Sub(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32Mul(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32Div(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32Sqrt(ctm_val_t v);
ctm_val_t ctm_op_vec4f32Abs(ctm_val_t v);
ctm_val_t ctm_op_vec4f32Neg(ctm_val_t v);
ctm_val_t ctm_op_vec4f32Min(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32Max(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32Fma(ctm_val_t a, ctm_val_t b, ctm_val_t c);
ctm_val_t ctm_op_vec4f32ReduceAdd(ctm_val_t v);
ctm_val_t ctm_op_vec4f32CmpEq(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32CmpLt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32CmpLe(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4f32Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mask4ToBitmask(ctm_val_t mask);
ctm_val_t ctm_op_mask4Any(ctm_val_t mask);
ctm_val_t ctm_op_mask4All(ctm_val_t mask);

ctm_val_t ctm_op_vec2f64Splat(ctm_val_t x);
ctm_val_t ctm_op_vec2f64From2(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64LaneAt(ctm_val_t v, ctm_val_t idx);
ctm_val_t ctm_op_vec2f64WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_vec2f64Add(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64Sub(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64Mul(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64Div(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64Sqrt(ctm_val_t v);
ctm_val_t ctm_op_vec2f64Abs(ctm_val_t v);
ctm_val_t ctm_op_vec2f64Neg(ctm_val_t v);
ctm_val_t ctm_op_vec2f64Min(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64Max(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64Fma(ctm_val_t a, ctm_val_t b, ctm_val_t c);
ctm_val_t ctm_op_vec2f64ReduceAdd(ctm_val_t v);
ctm_val_t ctm_op_vec2f64CmpEq(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64CmpLt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64CmpLe(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec2f64Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mask2ToBitmask(ctm_val_t mask);
ctm_val_t ctm_op_mask2Any(ctm_val_t mask);
ctm_val_t ctm_op_mask2All(ctm_val_t mask);

ctm_val_t ctm_op_vec4i32Splat(ctm_val_t x);
ctm_val_t ctm_op_vec4i32From4(ctm_val_t a, ctm_val_t b, ctm_val_t c, ctm_val_t d);
ctm_val_t ctm_op_vec4i32LaneAt(ctm_val_t v, ctm_val_t idx);
ctm_val_t ctm_op_vec4i32WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_vec4i32Add(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32Sub(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32Mul(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32BitAnd(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32BitOr(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32BitXor(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32CmpEq(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32CmpLt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4i32ReduceAdd(ctm_val_t v);

ctm_val_t ctm_op_vec4u32Splat(ctm_val_t x);
ctm_val_t ctm_op_vec4u32From4(ctm_val_t a, ctm_val_t b, ctm_val_t c, ctm_val_t d);
ctm_val_t ctm_op_vec4u32LaneAt(ctm_val_t v, ctm_val_t idx);
ctm_val_t ctm_op_vec4u32WithLane(ctm_val_t v, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_vec4u32Add(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32Sub(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32Mul(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32BitAnd(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32BitOr(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32BitXor(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32CmpEq(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32CmpLt(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32Select(ctm_val_t mask, ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_vec4u32ReduceAdd(ctm_val_t v);

/* Sequential effect oracles (32) */

ctm_val_t ctm_op_mutArrayWithReadViewIO(ctm_val_t arr, ctm_val_t fn, ctm_val_t io);

ctm_val_t ctm_op_osStart(ctm_val_t world);
ctm_val_t ctm_op_osPrint(ctm_val_t text, ctm_val_t io);
ctm_val_t ctm_op_osPrintLine(ctm_val_t text, ctm_val_t io);
ctm_val_t ctm_op_osPrintErr(ctm_val_t text, ctm_val_t io);
ctm_val_t ctm_op_osPrintLineErr(ctm_val_t text, ctm_val_t io);
ctm_val_t ctm_op_osReadLine(ctm_val_t io);
ctm_val_t ctm_op_osRandomInt(ctm_val_t lo, ctm_val_t hi, ctm_val_t io);
ctm_val_t ctm_op_osExit(ctm_val_t world, ctm_val_t io);
ctm_val_t ctm_op_osExitWithCode(ctm_val_t world, ctm_val_t code, ctm_val_t io);
ctm_val_t ctm_op_osExitFailure(ctm_val_t world, ctm_val_t code, ctm_val_t io);
ctm_val_t ctm_op_osStdin(ctm_val_t io);
ctm_val_t ctm_op_osStdout(ctm_val_t io);
ctm_val_t ctm_op_osStderr(ctm_val_t io);
ctm_val_t ctm_op_osOpenRead(ctm_val_t path, ctm_val_t io);
ctm_val_t ctm_op_osOpenWrite(ctm_val_t path, ctm_val_t io);
ctm_val_t ctm_op_osOpenAppend(ctm_val_t path, ctm_val_t io);
ctm_val_t ctm_op_osReadFile(ctm_val_t path, ctm_val_t io);
ctm_val_t ctm_op_osWriteFile(ctm_val_t path, ctm_val_t content, ctm_val_t io);
ctm_val_t ctm_op_osAppendFile(ctm_val_t path, ctm_val_t content, ctm_val_t io);
ctm_val_t ctm_op_osExists(ctm_val_t path, ctm_val_t io);
ctm_val_t ctm_op_osListDir(ctm_val_t path, ctm_val_t io);
ctm_val_t ctm_op_osGetEnv(ctm_val_t name, ctm_val_t io);
ctm_val_t ctm_op_osCurrentTimeMillis(ctm_val_t io);
ctm_val_t ctm_op_readerReadLine(ctm_val_t reader, ctm_val_t io);
ctm_val_t ctm_op_readerReadAll(ctm_val_t reader, ctm_val_t io);
ctm_val_t ctm_op_readerReadAllLines(ctm_val_t reader, ctm_val_t io);
ctm_val_t ctm_op_readerClose(ctm_val_t reader, ctm_val_t io);
ctm_val_t ctm_op_writerWriteString(ctm_val_t writer, ctm_val_t text, ctm_val_t io);
ctm_val_t ctm_op_writerWriteLine(ctm_val_t writer, ctm_val_t text, ctm_val_t io);
ctm_val_t ctm_op_writerFlush(ctm_val_t writer, ctm_val_t io);
ctm_val_t ctm_op_writerClose(ctm_val_t writer, ctm_val_t io);

/* Concurrency oracles (7, sequential runtime traps) */

ctm_val_t ctm_op_spawn(ctm_val_t init_state, ctm_val_t handler, ctm_val_t io);
ctm_val_t ctm_op_actorSend(ctm_val_t actor, ctm_val_t msg, ctm_val_t io);
ctm_val_t ctm_op_actorStop(ctm_val_t actor, ctm_val_t io);
ctm_val_t ctm_op_actorJoin(ctm_val_t join_handle, ctm_val_t io);
ctm_val_t ctm_op_channel(ctm_val_t capacity, ctm_val_t io);
ctm_val_t ctm_op_channelSend(ctm_val_t sender, ctm_val_t msg, ctm_val_t io);
ctm_val_t ctm_op_channelRecv(ctm_val_t receiver, ctm_val_t io);

#ifdef __cplusplus
}
#endif

#endif /* CASTAM_RT_H */
