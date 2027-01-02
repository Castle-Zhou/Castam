#ifndef CASTAM_RT_H
#define CASTAM_RT_H

#include <math.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdnoreturn.h>
#include <string.h>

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

/* Portable 128-bit SIMD value types (GCC/Clang vector_size with C11 struct fallback) */

#ifndef CTM_SIMD_VECTOR_EXT
#  if defined(__clang__) || defined(__GNUC__)
#    define CTM_SIMD_VECTOR_EXT 1
#  else
#    define CTM_SIMD_VECTOR_EXT 0
#  endif
#endif

#if CTM_SIMD_VECTOR_EXT
typedef uint8_t  ctm_v16u8_t __attribute__((vector_size(16)));
typedef float    ctm_v4f32_t __attribute__((vector_size(16)));
typedef double   ctm_v2f64_t __attribute__((vector_size(16)));
typedef int32_t  ctm_v4i32_t __attribute__((vector_size(16)));
typedef uint32_t ctm_v4u32_t __attribute__((vector_size(16)));
#else
typedef struct { _Alignas(16) uint8_t  lanes[16]; } ctm_v16u8_t;
typedef struct { _Alignas(16) float    lanes[4];  } ctm_v4f32_t;
typedef struct { _Alignas(16) double   lanes[2];  } ctm_v2f64_t;
typedef struct { _Alignas(16) int32_t  lanes[4];  } ctm_v4i32_t;
typedef struct { _Alignas(16) uint32_t lanes[4];  } ctm_v4u32_t;
#endif

_Static_assert(sizeof(ctm_v16u8_t) == 16, "ctm_v16u8_t must be 16 bytes");
_Static_assert(sizeof(ctm_v4f32_t) == 16, "ctm_v4f32_t must be 16 bytes");
_Static_assert(sizeof(ctm_v2f64_t) == 16, "ctm_v2f64_t must be 16 bytes");
_Static_assert(sizeof(ctm_v4i32_t) == 16, "ctm_v4i32_t must be 16 bytes");
_Static_assert(sizeof(ctm_v4u32_t) == 16, "ctm_v4u32_t must be 16 bytes");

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
  CTM_OBJ_SIMD       = 14,
  CTM_OBJ_ACTOR      = 15,
  CTM_OBJ_JOIN       = 16,
  CTM_OBJ_SENDER      = 17,
  CTM_OBJ_RECEIVER    = 18,
  CTM_OBJ_MUT_SLICE   = 19,
  CTM_OBJ_ATOMIC_BOOL = 20,
  CTM_OBJ_ATOMIC_U64  = 21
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

enum ctm_array_subkind {
  CTM_ARR_BOXED = 0,
  CTM_ARR_U8    = 1,
  CTM_ARR_U32   = 2,
  CTM_ARR_U64   = 3,
  CTM_ARR_I64   = 4,
  CTM_ARR_F32   = 5,
  CTM_ARR_F64   = 6,
  CTM_ARR_I8    = 7,
  CTM_ARR_I16   = 8,
  CTM_ARR_I32   = 9,
  CTM_ARR_U16   = 10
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
  ctm_val_t backing;
  uint32_t offset;
  uint32_t len;
} ctm_mut_slice_t;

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

typedef struct {
  ctm_obj_t hdr;
  _Alignas(64) _Atomic bool val;
} ctm_atomic_bool_t;

typedef struct {
  ctm_obj_t hdr;
  _Alignas(64) _Atomic uint64_t val;
} ctm_atomic_u64_t;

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
_Static_assert(offsetof(ctm_atomic_bool_t, val) == 64, "ctm_atomic_bool_t val must be 64-byte aligned");
_Static_assert(sizeof(ctm_atomic_bool_t) == 128, "ctm_atomic_bool_t must be 128 bytes");
_Static_assert(offsetof(ctm_atomic_u64_t, val) == 64, "ctm_atomic_u64_t val must be 64-byte aligned");
_Static_assert(sizeof(ctm_atomic_u64_t) == 128, "ctm_atomic_u64_t must be 128 bytes");

typedef struct {
  ctm_apply_fn_t fn;
  uint32_t argc;
  ctm_val_t inline_args[64];
  ctm_val_t* heap_args;
} ctm_tail_t;

typedef struct {
  const char* name;
  ctm_val_t (*init_fn)(void);
  _Atomic int state;
  ctm_val_t value;
} ctm_global_cell_t;

extern _Atomic int64_t ctm_live_objects;
extern _Thread_local int ctm_tail_budget;
extern _Thread_local ctm_tail_t ctm_tls_tail;
extern int ctm_exit_code;

noreturn void ctm_trap(const char* msg);
void ctm_runtime_init(int argc, char** argv);
void ctm_conc_shutdown(void);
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
void ctm_actor_handle_free(ctm_obj_t* obj);
void ctm_join_handle_free(ctm_obj_t* obj);
void ctm_sender_free(ctm_obj_t* obj);
void ctm_receiver_free(ctm_obj_t* obj);
void ctm_channel_close_sender(ctm_obj_t* obj);
void ctm_channel_close_receiver(ctm_obj_t* obj);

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
void* ctm_alloc_obj_aligned(size_t alignment, size_t bytes, uint8_t kind,
                            uint8_t subkind, uint16_t arity, uint32_t size);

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
  if (atomic_load_explicit(&cell->state, memory_order_acquire) == 2) {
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

ctm_val_t ctm_op_eqInt_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_ltInt_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_addInt_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulInt_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_negInt_slow(ctm_val_t a);

static inline ctm_val_t ctm_op_eqInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    return ctm_make_bool(a == b);
  }
  return ctm_op_eqInt_slow(a, b);
}

static inline ctm_val_t ctm_op_ltInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    return ctm_make_bool(ctm_small_int_val(a) < ctm_small_int_val(b));
  }
  return ctm_op_ltInt_slow(a, b);
}

static inline ctm_val_t ctm_op_addInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    int64_t sum = ctm_small_int_val(a) + ctm_small_int_val(b);
    if (sum >= CTM_SMALL_INT_MIN && sum <= CTM_SMALL_INT_MAX) {
      return ctm_make_small_int(sum);
    }
  }
  return ctm_op_addInt_slow(a, b);
}

static inline ctm_val_t ctm_op_mulInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    int64_t ia = ctm_small_int_val(a);
    int64_t ib = ctm_small_int_val(b);
#if defined(__GNUC__) || defined(__clang__)
    int64_t prod = 0;
    if (!__builtin_mul_overflow(ia, ib, &prod) &&
        prod >= CTM_SMALL_INT_MIN && prod <= CTM_SMALL_INT_MAX) {
      return ctm_make_small_int(prod);
    }
#else
    if (ia >= -0x3FFFFFFFLL && ia <= 0x3FFFFFFFLL &&
        ib >= -0x3FFFFFFFLL && ib <= 0x3FFFFFFFLL) {
      int64_t prod = ia * ib;
      if (prod >= CTM_SMALL_INT_MIN && prod <= CTM_SMALL_INT_MAX) {
        return ctm_make_small_int(prod);
      }
    }
#endif
  }
  return ctm_op_mulInt_slow(a, b);
}

static inline ctm_val_t ctm_op_negInt(ctm_val_t a) {
  if (ctm_is_small_int(a)) {
    int64_t ia = ctm_small_int_val(a);
    if (ia != CTM_SMALL_INT_MIN) {
      return ctm_make_small_int(-ia);
    }
  }
  return ctm_op_negInt_slow(a);
}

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
ctm_val_t ctm_op_mutArrayNew_packed(ctm_val_t n, ctm_val_t init, uint8_t subkind);
ctm_val_t ctm_op_mutArrayThaw(ctm_val_t arr);
ctm_val_t ctm_op_mutArrayFreeze(ctm_val_t arr);
ctm_val_t ctm_op_mutArrayDispose(ctm_val_t arr);
ctm_val_t ctm_op_mutArrayGet_slow(ctm_val_t arr, ctm_val_t idx);
ctm_val_t ctm_op_mutArraySet_slow(ctm_val_t arr, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_mutArraySwap_slow(ctm_val_t arr, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_mutArrayCopyFromArray(ctm_val_t dst, ctm_val_t dst_off,
                                       ctm_val_t src, ctm_val_t src_off,
                                       ctm_val_t len);
ctm_val_t ctm_op_mutArrayCopyFromSlice(ctm_val_t dst, ctm_val_t dst_off,
                                       ctm_val_t src, ctm_val_t src_off,
                                       ctm_val_t len);
ctm_val_t ctm_op_readSliceAt_slow(ctm_val_t slice, ctm_val_t idx);
ctm_val_t ctm_op_mutArrayWithReadView(ctm_val_t arr, ctm_val_t fn);
ctm_val_t ctm_op_prefetchRead(ctm_val_t slice, ctm_val_t idx);
ctm_val_t ctm_op_mutSliceGet(ctm_val_t slice, ctm_val_t idx);
ctm_val_t ctm_op_mutSliceSet(ctm_val_t slice, ctm_val_t idx, ctm_val_t val);
ctm_val_t ctm_op_mutSliceSwap(ctm_val_t slice, ctm_val_t idx, ctm_val_t val);
bool ctm_mut_array_is_unique(ctm_array_t* arr);

static inline ctm_val_t ctm_op_mutArrayGet(ctm_val_t arr_val, ctm_val_t idx_val) {
  if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) {
    ctm_obj_t* obj = ctm_as_ptr(arr_val);
    uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
    if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == CTM_ARR_BOXED && rf == 1ULL) {
      uint64_t idx = ctm_small_fin_val(idx_val);
      if (idx < (uint64_t)obj->size) {
        ctm_array_t* arr = (ctm_array_t*)obj;
        const ctm_val_t* restrict elems = arr->elems;
        ctm_val_t elem = elems[idx];
        ctm_inc(elem, 1);
        ctm_val_t slots[2] = { elem, arr_val };
        return ctm_alloc_record(2, slots);
      }
    }
  }
  return ctm_op_mutArrayGet_slow(arr_val, idx_val);
}

static inline ctm_val_t ctm_op_mutArraySet(ctm_val_t arr_val, ctm_val_t idx_val,
                                           ctm_val_t new_val) {
  if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) {
    ctm_obj_t* obj = ctm_as_ptr(arr_val);
    uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
    if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == CTM_ARR_BOXED && rf == 1ULL) {
      uint64_t idx = ctm_small_fin_val(idx_val);
      if (idx < (uint64_t)obj->size) {
        ctm_array_t* arr = (ctm_array_t*)obj;
        ctm_val_t* restrict elems = arr->elems;
        ctm_val_t old = elems[idx];
        elems[idx] = new_val;
        ctm_dec(old);
        return arr_val;
      }
    }
  }
  return ctm_op_mutArraySet_slow(arr_val, idx_val, new_val);
}

static inline ctm_val_t ctm_op_mutArraySwap(ctm_val_t arr_val, ctm_val_t idx_val,
                                            ctm_val_t new_val) {
  if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) {
    ctm_obj_t* obj = ctm_as_ptr(arr_val);
    uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
    if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == CTM_ARR_BOXED && rf == 1ULL) {
      uint64_t idx = ctm_small_fin_val(idx_val);
      if (idx < (uint64_t)obj->size) {
        ctm_array_t* arr = (ctm_array_t*)obj;
        ctm_val_t* restrict elems = arr->elems;
        ctm_val_t old = elems[idx];
        elems[idx] = new_val;
        ctm_val_t slots[2] = { old, arr_val };
        return ctm_alloc_record(2, slots);
      }
    }
  }
  return ctm_op_mutArraySwap_slow(arr_val, idx_val, new_val);
}

static inline ctm_val_t ctm_op_readSliceAt(ctm_val_t slice_val, ctm_val_t idx_val) {
  if (ctm_is_ptr(slice_val) && ctm_is_small_fin(idx_val)) {
    const ctm_obj_t* sobj = ctm_as_ptr(slice_val);
    if (sobj->kind == CTM_OBJ_READ_SLICE) {
      const ctm_read_slice_t* rs = (const ctm_read_slice_t*)sobj;
      if (ctm_is_ptr(rs->backing)) {
        const ctm_obj_t* bobj = ctm_as_ptr(rs->backing);
        if (bobj->kind == CTM_OBJ_MUT_ARRAY && bobj->subkind == CTM_ARR_BOXED) {
          uint64_t idx = ctm_small_fin_val(idx_val);
          if (idx < (uint64_t)bobj->size) {
            const ctm_array_t* backing = (const ctm_array_t*)bobj;
            const ctm_val_t* restrict elems = backing->elems;
            ctm_val_t elem = elems[idx];
            ctm_inc(elem, 1);
            return elem;
          }
        }
      }
    }
  }
  return ctm_op_readSliceAt_slow(slice_val, idx_val);
}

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
ctm_val_t ctm_op_plus_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_mulNat(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_eqNat_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_lessNat_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_natSub_slow(ctm_val_t a, ctm_val_t b);
ctm_val_t ctm_op_natToInt(ctm_val_t n);
ctm_val_t ctm_op_finToInt(ctm_val_t bound, ctm_val_t fi);
ctm_val_t ctm_op_integerToFin(ctm_val_t idx, ctm_val_t bound);
ctm_val_t ctm_op_uint64ToFin_slow(ctm_val_t idx, ctm_val_t bound);
ctm_val_t ctm_op_natToFin_slow(ctm_val_t idx, ctm_val_t bound);
ctm_val_t ctm_op_half(ctm_val_t n);
ctm_val_t ctm_op_isOdd(ctm_val_t n);
ctm_val_t ctm_op_pred(ctm_val_t n);

static inline ctm_val_t ctm_op_plus(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    uint64_t sum = ctm_small_nat_val(a) + ctm_small_nat_val(b);
    if (sum <= CTM_SMALL_NAT_MAX) {
      return ctm_make_small_nat(sum);
    }
  }
  return ctm_op_plus_slow(a, b);
}

static inline ctm_val_t ctm_op_eqNat(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    return ctm_make_bool(a == b);
  }
  return ctm_op_eqNat_slow(a, b);
}

static inline ctm_val_t ctm_op_lessNat(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    return ctm_make_bool(ctm_small_nat_val(a) < ctm_small_nat_val(b));
  }
  return ctm_op_lessNat_slow(a, b);
}

static inline ctm_val_t ctm_op_natSub(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    uint64_t ua = ctm_small_nat_val(a);
    uint64_t ub = ctm_small_nat_val(b);
    return ctm_make_small_nat((ua > ub) ? (ua - ub) : 0ULL);
  }
  return ctm_op_natSub_slow(a, b);
}

static inline ctm_val_t ctm_op_uint64ToFin(ctm_val_t idx, ctm_val_t bound) {
  if (ctm_is_small_int(idx) && ctm_is_small_nat(bound)) {
    uint64_t u = (uint64_t)ctm_small_int_val(idx);
    uint64_t nb = ctm_small_nat_val(bound);
    if (u >= nb) {
      return ctm_make_none();
    }
    if (u <= CTM_SMALL_FIN_MAX) {
      return ctm_make_some(ctm_make_small_fin(u));
    }
  }
  return ctm_op_uint64ToFin_slow(idx, bound);
}

static inline ctm_val_t ctm_op_natToFin(ctm_val_t idx, ctm_val_t bound) {
  if (ctm_is_small_nat(idx) && ctm_is_small_nat(bound)) {
    uint64_t ni = ctm_small_nat_val(idx);
    uint64_t nb = ctm_small_nat_val(bound);
    if (ni >= nb) {
      return ctm_make_none();
    }
    if (ni <= CTM_SMALL_FIN_MAX) {
      return ctm_make_some(ctm_make_small_fin(ni));
    }
  }
  return ctm_op_natToFin_slow(idx, bound);
}

/* Shared inline bitwise helpers */

static inline uint32_t ctm_popcount_u64(uint64_t x) {
#if defined(__GNUC__) || defined(__clang__)
  return (uint32_t)__builtin_popcountll(x);
#else
  uint32_t c = 0;
  while (x != 0ULL) {
    x &= (x - 1ULL);
    c++;
  }
  return c;
#endif
}

static inline uint32_t ctm_clz_u64(uint64_t x, uint32_t width) {
  if (x == 0ULL) {
    return width;
  }
#if defined(__GNUC__) || defined(__clang__)
  return (uint32_t)__builtin_clzll(x) - (64U - width);
#else
  uint32_t n = 0;
  uint64_t bit = UINT64_C(1) << (width - 1U);
  while ((x & bit) == 0ULL) {
    bit >>= 1;
    n++;
  }
  return n;
#endif
}

static inline uint32_t ctm_ctz_u64(uint64_t x, uint32_t width) {
  if (x == 0ULL) {
    return width;
  }
#if defined(__GNUC__) || defined(__clang__)
  return (uint32_t)__builtin_ctzll(x);
#else
  uint32_t n = 0;
  while ((x & 1ULL) == 0ULL) {
    x >>= 1;
    n++;
  }
  return n;
#endif
}

static inline bool ctm_try_u64_inline(ctm_val_t v, uint64_t* out) {
  if (ctm_is_small_int(v)) {
    *out = (uint64_t)ctm_small_int_val(v);
    return true;
  }
  if (ctm_is_ptr(v)) {
    const ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGINT) {
      const ctm_bigint_t* b = (const ctm_bigint_t*)obj;
      uint64_t lo = (obj->size >= 1U) ? (uint64_t)b->limbs[0] : 0ULL;
      if (obj->size >= 2U) {
        lo |= ((uint64_t)b->limbs[1] << 32);
      }
      *out = (obj->subkind != 0U) ? (0ULL - lo) : lo;
      return true;
    }
  }
  return false;
}

static inline ctm_val_t ctm_u64_result_inline(uint64_t r) {
  if (r <= (uint64_t)CTM_SMALL_INT_MAX) {
    return ctm_make_small_int((int64_t)r);
  }
  return ctm_int_from_u64(r);
}

#define CTM_DECL_BITS_FAMILY(NAME, SUFFIX) \
  ctm_val_t ctm_op_bitAnd##NAME##SUFFIX(ctm_val_t a, ctm_val_t b); \
  ctm_val_t ctm_op_bitOr##NAME##SUFFIX(ctm_val_t a, ctm_val_t b); \
  ctm_val_t ctm_op_bitXor##NAME##SUFFIX(ctm_val_t a, ctm_val_t b); \
  ctm_val_t ctm_op_bitNot##NAME##SUFFIX(ctm_val_t a); \
  ctm_val_t ctm_op_shl##NAME##SUFFIX(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_shr##NAME##SUFFIX(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_rotl##NAME##SUFFIX(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_rotr##NAME##SUFFIX(ctm_val_t a, ctm_val_t k); \
  ctm_val_t ctm_op_popcount##NAME##SUFFIX(ctm_val_t a); \
  ctm_val_t ctm_op_clz##NAME##SUFFIX(ctm_val_t a); \
  ctm_val_t ctm_op_ctz##NAME##SUFFIX(ctm_val_t a)

CTM_DECL_BITS_FAMILY(Int8, );
ctm_val_t ctm_op_sarInt8(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(Int16, );
ctm_val_t ctm_op_sarInt16(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(Int32, );
ctm_val_t ctm_op_sarInt32(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(Int64, );
ctm_val_t ctm_op_sarInt64(ctm_val_t a, ctm_val_t k);
CTM_DECL_BITS_FAMILY(UInt8, );
CTM_DECL_BITS_FAMILY(UInt16, );
CTM_DECL_BITS_FAMILY(UInt32, _slow);
CTM_DECL_BITS_FAMILY(UInt64, _slow);
#undef CTM_DECL_BITS_FAMILY

static inline ctm_val_t ctm_op_bitAndUInt32(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    uint32_t ub = (uint32_t)(uint64_t)ctm_small_int_val(b);
    return ctm_make_small_int((int64_t)(uint64_t)(ua & ub));
  }
  return ctm_op_bitAndUInt32_slow(a, b);
}

static inline ctm_val_t ctm_op_bitOrUInt32(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    uint32_t ub = (uint32_t)(uint64_t)ctm_small_int_val(b);
    return ctm_make_small_int((int64_t)(uint64_t)(ua | ub));
  }
  return ctm_op_bitOrUInt32_slow(a, b);
}

static inline ctm_val_t ctm_op_bitXorUInt32(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    uint32_t ub = (uint32_t)(uint64_t)ctm_small_int_val(b);
    return ctm_make_small_int((int64_t)(uint64_t)(ua ^ ub));
  }
  return ctm_op_bitXorUInt32_slow(a, b);
}

static inline ctm_val_t ctm_op_bitNotUInt32(ctm_val_t a) {
  if (ctm_is_small_int(a)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    return ctm_make_small_int((int64_t)(uint64_t)(uint32_t)(~ua));
  }
  return ctm_op_bitNotUInt32_slow(a);
}

static inline ctm_val_t ctm_op_shlUInt32(ctm_val_t a, ctm_val_t shift) {
  if (ctm_is_small_int(a) && ctm_is_small_int(shift)) {
    uint32_t k = (uint32_t)(uint64_t)ctm_small_int_val(shift);
    if (k >= 32U) {
      return ctm_make_small_int(0);
    }
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    return ctm_make_small_int((int64_t)(uint64_t)(uint32_t)(ua << k));
  }
  return ctm_op_shlUInt32_slow(a, shift);
}

static inline ctm_val_t ctm_op_shrUInt32(ctm_val_t a, ctm_val_t shift) {
  if (ctm_is_small_int(a) && ctm_is_small_int(shift)) {
    uint32_t k = (uint32_t)(uint64_t)ctm_small_int_val(shift);
    if (k >= 32U) {
      return ctm_make_small_int(0);
    }
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    return ctm_make_small_int((int64_t)(uint64_t)(ua >> k));
  }
  return ctm_op_shrUInt32_slow(a, shift);
}

static inline ctm_val_t ctm_op_rotlUInt32(ctm_val_t a, ctm_val_t shift) {
  if (ctm_is_small_int(a) && ctm_is_small_int(shift)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    uint32_t rot = (uint32_t)(uint64_t)ctm_small_int_val(shift) & 31U;
    uint32_t r = (rot == 0U) ? ua : ((ua << rot) | (ua >> (32U - rot)));
    return ctm_make_small_int((int64_t)(uint64_t)r);
  }
  return ctm_op_rotlUInt32_slow(a, shift);
}

static inline ctm_val_t ctm_op_rotrUInt32(ctm_val_t a, ctm_val_t shift) {
  if (ctm_is_small_int(a) && ctm_is_small_int(shift)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    uint32_t rot = (uint32_t)(uint64_t)ctm_small_int_val(shift) & 31U;
    uint32_t r = (rot == 0U) ? ua : ((ua >> rot) | (ua << (32U - rot)));
    return ctm_make_small_int((int64_t)(uint64_t)r);
  }
  return ctm_op_rotrUInt32_slow(a, shift);
}

static inline ctm_val_t ctm_op_popcountUInt32(ctm_val_t a) {
  if (ctm_is_small_int(a)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    return ctm_make_small_int((int64_t)ctm_popcount_u64((uint64_t)ua));
  }
  return ctm_op_popcountUInt32_slow(a);
}

static inline ctm_val_t ctm_op_clzUInt32(ctm_val_t a) {
  if (ctm_is_small_int(a)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    return ctm_make_small_int((int64_t)ctm_clz_u64((uint64_t)ua, 32U));
  }
  return ctm_op_clzUInt32_slow(a);
}

static inline ctm_val_t ctm_op_ctzUInt32(ctm_val_t a) {
  if (ctm_is_small_int(a)) {
    uint32_t ua = (uint32_t)(uint64_t)ctm_small_int_val(a);
    return ctm_make_small_int((int64_t)ctm_ctz_u64((uint64_t)ua, 32U));
  }
  return ctm_op_ctzUInt32_slow(a);
}

static inline ctm_val_t ctm_op_bitAndUInt64(ctm_val_t a, ctm_val_t b) {
  uint64_t ua = 0ULL, ub = 0ULL;
  if (ctm_try_u64_inline(a, &ua) && ctm_try_u64_inline(b, &ub)) {
    return ctm_u64_result_inline(ua & ub);
  }
  return ctm_op_bitAndUInt64_slow(a, b);
}

static inline ctm_val_t ctm_op_bitOrUInt64(ctm_val_t a, ctm_val_t b) {
  uint64_t ua = 0ULL, ub = 0ULL;
  if (ctm_try_u64_inline(a, &ua) && ctm_try_u64_inline(b, &ub)) {
    return ctm_u64_result_inline(ua | ub);
  }
  return ctm_op_bitOrUInt64_slow(a, b);
}

static inline ctm_val_t ctm_op_bitXorUInt64(ctm_val_t a, ctm_val_t b) {
  uint64_t ua = 0ULL, ub = 0ULL;
  if (ctm_try_u64_inline(a, &ua) && ctm_try_u64_inline(b, &ub)) {
    return ctm_u64_result_inline(ua ^ ub);
  }
  return ctm_op_bitXorUInt64_slow(a, b);
}

static inline ctm_val_t ctm_op_bitNotUInt64(ctm_val_t a) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua)) {
    return ctm_u64_result_inline(~ua);
  }
  return ctm_op_bitNotUInt64_slow(a);
}

static inline ctm_val_t ctm_op_shlUInt64(ctm_val_t a, ctm_val_t shift) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua) && ctm_is_small_int(shift)) {
    uint32_t k = (uint32_t)(uint64_t)ctm_small_int_val(shift);
    if (k >= 64U) {
      return ctm_make_small_int(0);
    }
    return ctm_u64_result_inline(ua << k);
  }
  return ctm_op_shlUInt64_slow(a, shift);
}

static inline ctm_val_t ctm_op_shrUInt64(ctm_val_t a, ctm_val_t shift) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua) && ctm_is_small_int(shift)) {
    uint32_t k = (uint32_t)(uint64_t)ctm_small_int_val(shift);
    if (k >= 64U) {
      return ctm_make_small_int(0);
    }
    return ctm_u64_result_inline(ua >> k);
  }
  return ctm_op_shrUInt64_slow(a, shift);
}

static inline ctm_val_t ctm_op_rotlUInt64(ctm_val_t a, ctm_val_t shift) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua) && ctm_is_small_int(shift)) {
    uint32_t rot = (uint32_t)(uint64_t)ctm_small_int_val(shift) & 63U;
    uint64_t r = (rot == 0U) ? ua : ((ua << rot) | (ua >> (64U - rot)));
    return ctm_u64_result_inline(r);
  }
  return ctm_op_rotlUInt64_slow(a, shift);
}

static inline ctm_val_t ctm_op_rotrUInt64(ctm_val_t a, ctm_val_t shift) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua) && ctm_is_small_int(shift)) {
    uint32_t rot = (uint32_t)(uint64_t)ctm_small_int_val(shift) & 63U;
    uint64_t r = (rot == 0U) ? ua : ((ua >> rot) | (ua << (64U - rot)));
    return ctm_u64_result_inline(r);
  }
  return ctm_op_rotrUInt64_slow(a, shift);
}

static inline ctm_val_t ctm_op_popcountUInt64(ctm_val_t a) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua)) {
    return ctm_make_small_int((int64_t)ctm_popcount_u64(ua));
  }
  return ctm_op_popcountUInt64_slow(a);
}

static inline ctm_val_t ctm_op_clzUInt64(ctm_val_t a) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua)) {
    return ctm_make_small_int((int64_t)ctm_clz_u64(ua, 64U));
  }
  return ctm_op_clzUInt64_slow(a);
}

static inline ctm_val_t ctm_op_ctzUInt64(ctm_val_t a) {
  uint64_t ua = 0ULL;
  if (ctm_try_u64_inline(a, &ua)) {
    return ctm_make_small_int((int64_t)ctm_ctz_u64(ua, 64U));
  }
  return ctm_op_ctzUInt64_slow(a);
}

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

/* Concurrency oracles (7) */

ctm_val_t ctm_op_spawn(ctm_val_t init_state, ctm_val_t handler, ctm_val_t io);
ctm_val_t ctm_op_actorSend(ctm_val_t actor, ctm_val_t msg, ctm_val_t io);
ctm_val_t ctm_op_actorStop(ctm_val_t actor, ctm_val_t io);
ctm_val_t ctm_op_actorJoin(ctm_val_t join_handle, ctm_val_t io);
ctm_val_t ctm_op_channel(ctm_val_t capacity, ctm_val_t io);
ctm_val_t ctm_op_channelSend(ctm_val_t sender, ctm_val_t msg, ctm_val_t io);
ctm_val_t ctm_op_channelRecv(ctm_val_t receiver, ctm_val_t io);

/* Data-parallel oracles (3) */

ctm_val_t ctm_op_parJoin(ctm_val_t left_fn, ctm_val_t right_fn, ctm_val_t io);
ctm_val_t ctm_op_parSplit(ctm_val_t n, ctm_val_t m, ctm_val_t arr,
                          ctm_val_t left_fn, ctm_val_t right_fn, ctm_val_t io);
ctm_val_t ctm_op_parForBlocks(ctm_val_t num_blocks, ctm_val_t init_fn,
                              ctm_val_t step_fn, ctm_val_t io);

/* Atomic oracles (10) */

ctm_val_t ctm_op_atomicBoolNew(ctm_val_t init, ctm_val_t io);
ctm_val_t ctm_op_atomicBoolLoad(ctm_val_t atomic, ctm_val_t order, ctm_val_t io);
ctm_val_t ctm_op_atomicBoolStore(ctm_val_t atomic, ctm_val_t value, ctm_val_t order, ctm_val_t io);
ctm_val_t ctm_op_atomicBoolCompareExchange(ctm_val_t atomic, ctm_val_t expected, ctm_val_t desired,
                                           ctm_val_t order, ctm_val_t io);
ctm_val_t ctm_op_atomicU64New(ctm_val_t init, ctm_val_t io);
ctm_val_t ctm_op_atomicU64Load(ctm_val_t atomic, ctm_val_t order, ctm_val_t io);
ctm_val_t ctm_op_atomicU64Store(ctm_val_t atomic, ctm_val_t value, ctm_val_t order, ctm_val_t io);
ctm_val_t ctm_op_atomicU64FetchAdd(ctm_val_t atomic, ctm_val_t delta, ctm_val_t order, ctm_val_t io);
ctm_val_t ctm_op_atomicU64FetchSub(ctm_val_t atomic, ctm_val_t delta, ctm_val_t order, ctm_val_t io);
ctm_val_t ctm_op_atomicU64CompareExchange(ctm_val_t atomic, ctm_val_t expected, ctm_val_t desired,
                                          ctm_val_t order, ctm_val_t io);

/* Unboxed C11 ABI helpers: bit-exact float literals, box/unbox, inline scalar & SIMD ops */

static inline double ctm_f64_from_bits(uint64_t bits) {
  double x = 0.0;
  memcpy(&x, &bits, sizeof(x));
  return x;
}

static inline float ctm_f32_from_bits(uint32_t bits) {
  float x = 0.0f;
  memcpy(&x, &bits, sizeof(x));
  return x;
}

static inline const ctm_record_t* ctm_as_record_checked(ctm_val_t v, uint32_t expected_slots) {
  if (!ctm_is_ptr(v)) {
    ctm_trap("unbox record on non-record value");
  }
  const ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("unbox record on reset slot token");
  }
  if (obj->kind != CTM_OBJ_RECORD || obj->size != expected_slots) {
    ctm_trap("unbox record kind or arity mismatch");
  }
  return (const ctm_record_t*)obj;
}

/* Box/unbox helpers (unbox borrows its argument; box returns an owned ctm_val_t) */

static inline ctm_val_t ctm_box_bool(bool b) { return ctm_make_bool(b); }
static inline bool ctm_unbox_bool(ctm_val_t v) { return ctm_bool_val(v); }

static inline ctm_val_t ctm_box_char(uint32_t cp) { return ctm_make_char(cp); }
static inline uint32_t ctm_unbox_char(ctm_val_t v) {
  if (!ctm_is_char(v)) {
    ctm_trap("expected Char in unbox");
  }
  return ctm_char_val(v);
}

static inline ctm_val_t ctm_box_i8(int8_t x) { return ctm_make_small_int((int64_t)x); }
static inline int8_t ctm_unbox_i8(ctm_val_t v) {
  uint8_t u = ctm_is_small_int(v)
                  ? (uint8_t)(uint64_t)ctm_small_int_val(v)
                  : (uint8_t)ctm_int_to_u64_mod(v);
  int8_t out = 0;
  memcpy(&out, &u, sizeof(out));
  return out;
}

static inline ctm_val_t ctm_box_i16(int16_t x) { return ctm_make_small_int((int64_t)x); }
static inline int16_t ctm_unbox_i16(ctm_val_t v) {
  uint16_t u = ctm_is_small_int(v)
                   ? (uint16_t)(uint64_t)ctm_small_int_val(v)
                   : (uint16_t)ctm_int_to_u64_mod(v);
  int16_t out = 0;
  memcpy(&out, &u, sizeof(out));
  return out;
}

static inline ctm_val_t ctm_box_i32(int32_t x) { return ctm_make_small_int((int64_t)x); }
static inline int32_t ctm_unbox_i32(ctm_val_t v) {
  uint32_t u = ctm_is_small_int(v)
                   ? (uint32_t)(uint64_t)ctm_small_int_val(v)
                   : (uint32_t)ctm_int_to_u64_mod(v);
  int32_t out = 0;
  memcpy(&out, &u, sizeof(out));
  return out;
}

static inline ctm_val_t ctm_box_i64(int64_t x) {
  if (x >= CTM_SMALL_INT_MIN && x <= CTM_SMALL_INT_MAX) {
    return ctm_make_small_int(x);
  }
  return ctm_int_from_i64(x);
}
static inline int64_t ctm_unbox_i64(ctm_val_t v) {
  if (ctm_is_small_int(v)) {
    return ctm_small_int_val(v);
  }
  uint64_t u = ctm_int_to_u64_mod(v);
  int64_t out = 0;
  memcpy(&out, &u, sizeof(out));
  return out;
}

static inline ctm_val_t ctm_box_u8(uint8_t x) { return ctm_make_small_int((int64_t)(uint64_t)x); }
static inline uint8_t ctm_unbox_u8(ctm_val_t v) {
  return ctm_is_small_int(v)
             ? (uint8_t)(uint64_t)ctm_small_int_val(v)
             : (uint8_t)ctm_int_to_u64_mod(v);
}

static inline ctm_val_t ctm_box_u16(uint16_t x) { return ctm_make_small_int((int64_t)(uint64_t)x); }
static inline uint16_t ctm_unbox_u16(ctm_val_t v) {
  return ctm_is_small_int(v)
             ? (uint16_t)(uint64_t)ctm_small_int_val(v)
             : (uint16_t)ctm_int_to_u64_mod(v);
}

static inline ctm_val_t ctm_box_u32(uint32_t x) { return ctm_make_small_int((int64_t)(uint64_t)x); }
static inline uint32_t ctm_unbox_u32(ctm_val_t v) {
  return ctm_is_small_int(v)
             ? (uint32_t)(uint64_t)ctm_small_int_val(v)
             : (uint32_t)ctm_int_to_u64_mod(v);
}

static inline ctm_val_t ctm_box_u64(uint64_t x) { return ctm_u64_result_inline(x); }
static inline uint64_t ctm_unbox_u64(ctm_val_t v) {
  uint64_t u = 0ULL;
  if (ctm_try_u64_inline(v, &u)) {
    return u;
  }
  return ctm_int_to_u64_mod(v);
}

static inline ctm_val_t ctm_box_f32(float x) { return ctm_make_float32(x); }
static inline float ctm_unbox_f32(ctm_val_t v) { return ctm_float32_val(v); }

static inline ctm_val_t ctm_box_f64(double x) { return ctm_make_float(x); }
static inline double ctm_unbox_f64(ctm_val_t v) { return ctm_float_val(v); }

ctm_val_t ctm_box_v16u8(ctm_v16u8_t v);
ctm_v16u8_t ctm_unbox_v16u8(ctm_val_t v);
ctm_val_t ctm_box_v4f32(ctm_v4f32_t v);
ctm_v4f32_t ctm_unbox_v4f32(ctm_val_t v);
ctm_val_t ctm_box_v2f64(ctm_v2f64_t v);
ctm_v2f64_t ctm_unbox_v2f64(ctm_val_t v);
ctm_val_t ctm_box_v4i32(ctm_v4i32_t v);
ctm_v4i32_t ctm_unbox_v4i32(ctm_val_t v);
ctm_val_t ctm_box_v4u32(ctm_v4u32_t v);
ctm_v4u32_t ctm_unbox_v4u32(ctm_val_t v);

static inline ctm_val_t ctm_box_mask16(uint16_t m) { return ctm_make_mask(16U, m); }
static inline uint16_t ctm_unbox_mask16(ctm_val_t v) {
  if (!ctm_is_mask(v) || ctm_mask_width(v) != 16U) {
    ctm_trap("expected Mask16 in unbox");
  }
  return ctm_mask_bits(v);
}

static inline ctm_val_t ctm_box_mask4(uint8_t m) {
  return ctm_make_mask(4U, (uint16_t)(m & 0xFU));
}
static inline uint8_t ctm_unbox_mask4(ctm_val_t v) {
  if (!ctm_is_mask(v) || ctm_mask_width(v) != 4U) {
    ctm_trap("expected Mask4 in unbox");
  }
  return (uint8_t)(ctm_mask_bits(v) & 0xFU);
}

static inline ctm_val_t ctm_box_mask2(uint8_t m) {
  return ctm_make_mask(2U, (uint16_t)(m & 0x3U));
}
static inline uint8_t ctm_unbox_mask2(ctm_val_t v) {
  if (!ctm_is_mask(v) || ctm_mask_width(v) != 2U) {
    ctm_trap("expected Mask2 in unbox");
  }
  return (uint8_t)(ctm_mask_bits(v) & 0x3U);
}

/* Unboxed Int / Nat / String / Char predicates and transforms */

static inline bool ctm_u_eqInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    return a == b;
  }
  return ctm_bool_val(ctm_op_eqInt_slow(a, b));
}

static inline bool ctm_u_ltInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    return ctm_small_int_val(a) < ctm_small_int_val(b);
  }
  return ctm_bool_val(ctm_op_ltInt_slow(a, b));
}

static inline bool ctm_u_eqNat(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    return a == b;
  }
  return ctm_bool_val(ctm_op_eqNat_slow(a, b));
}

static inline bool ctm_u_lessNat(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    return ctm_small_nat_val(a) < ctm_small_nat_val(b);
  }
  return ctm_bool_val(ctm_op_lessNat_slow(a, b));
}

static inline bool ctm_u_isOdd(ctm_val_t n) {
  if (ctm_is_small_nat(n)) {
    return (ctm_small_nat_val(n) & 1ULL) != 0ULL;
  }
  return ctm_bool_val(ctm_op_isOdd(n));
}

static inline bool ctm_u_eqString(ctm_val_t a, ctm_val_t b) {
  return ctm_bool_val(ctm_op_eqString(a, b));
}

static inline bool ctm_u_ltString(ctm_val_t a, ctm_val_t b) {
  return ctm_bool_val(ctm_op_ltString(a, b));
}

static inline bool ctm_u_stringStartsWith(ctm_val_t a, ctm_val_t b) {
  return ctm_bool_val(ctm_op_stringStartsWith(a, b));
}

static inline bool ctm_u_stringEndsWith(ctm_val_t a, ctm_val_t b) {
  return ctm_bool_val(ctm_op_stringEndsWith(a, b));
}

static inline bool ctm_u_stringContains(ctm_val_t a, ctm_val_t b) {
  return ctm_bool_val(ctm_op_stringContains(a, b));
}

static inline bool ctm_u_eqChar(uint32_t a, uint32_t b) { return a == b; }
static inline bool ctm_u_ltChar(uint32_t a, uint32_t b) { return a < b; }
static inline bool ctm_u_charIsDigit(uint32_t cp) { return cp >= '0' && cp <= '9'; }
static inline bool ctm_u_charIsAlpha(uint32_t cp) {
  return (cp >= 'A' && cp <= 'Z') || (cp >= 'a' && cp <= 'z');
}
static inline bool ctm_u_charIsSpace(uint32_t cp) {
  return cp == 32U || cp == 9U || cp == 10U || cp == 13U;
}
static inline uint32_t ctm_u_charToUpper(uint32_t cp) {
  return (cp >= 'a' && cp <= 'z') ? (cp - 32U) : cp;
}
static inline uint32_t ctm_u_charToLower(uint32_t cp) {
  return (cp >= 'A' && cp <= 'Z') ? (cp + 32U) : cp;
}
static inline ctm_val_t ctm_u_charToInt(uint32_t cp) {
  return ctm_make_small_int((int64_t)cp);
}

/* Unboxed Float64 and Float32 operations */

static inline bool ctm_u_eqFloat(double a, double b) { return a == b; }
static inline bool ctm_u_ltFloat(double a, double b) { return a < b; }
static inline double ctm_u_addFloat(double a, double b) { return a + b; }
static inline double ctm_u_mulFloat(double a, double b) { return a * b; }
static inline double ctm_u_divFloat(double a, double b) { return a / b; }
static inline double ctm_u_negFloat(double a) { return -a; }

static inline bool ctm_u_eqFloat32(float a, float b) { return a == b; }
static inline bool ctm_u_ltFloat32(float a, float b) { return a < b; }
static inline float ctm_u_addFloat32(float a, float b) { return a + b; }
static inline float ctm_u_mulFloat32(float a, float b) { return a * b; }
static inline float ctm_u_divFloat32(float a, float b) { return a / b; }
static inline float ctm_u_negFloat32(float a) { return -a; }

static inline double ctm_u_floatFromInt(ctm_val_t a) { return ctm_bigint_to_double(a); }
static inline float ctm_u_float32FromInt(ctm_val_t a) { return ctm_bigint_to_float32(a); }
static inline double ctm_u_float32ToFloat(float a) { return (double)a; }
static inline float ctm_u_floatToFloat32(double a) { return (float)a; }
static inline ctm_val_t ctm_u_floatFloor(double a) { return ctm_bigint_from_double_exact(a, -1); }
static inline ctm_val_t ctm_u_floatCeil(double a) { return ctm_bigint_from_double_exact(a, 1); }
static inline ctm_val_t ctm_u_floatRound(double a) { return ctm_bigint_from_double_exact(a, 0); }
static inline ctm_val_t ctm_u_floatToBits(double a) {
  uint64_t bits = 0ULL;
  memcpy(&bits, &a, sizeof(bits));
  return ctm_u64_result_inline(bits);
}
static inline double ctm_u_bitsToFloat(ctm_val_t bits_val) {
  uint64_t bits = 0ULL;
  if (!ctm_int_to_u64_checked(bits_val, &bits)) {
    ctm_trap("bitsToFloat requires an integer in [0, 2^64 - 1]");
  }
  return ctm_f64_from_bits(bits);
}

/* UB-free inline unboxed signed and unsigned fixed-width integer operations */

#define CTM_DEF_UNBOXED_SIGNED(NAME, LOWER, SHORT, STYPE, UTYPE, MINVAL, WIDTH) \
  static inline STYPE ctm_bits_to_##SHORT(UTYPE u) { \
    STYPE out = 0; \
    memcpy(&out, &u, sizeof(out)); \
    return out; \
  } \
  static inline bool ctm_u_eq##NAME(STYPE a, STYPE b) { return a == b; } \
  static inline bool ctm_u_lt##NAME(STYPE a, STYPE b) { return a < b; } \
  static inline STYPE ctm_u_add##NAME(STYPE a, STYPE b) { \
    return ctm_bits_to_##SHORT((UTYPE)((uint64_t)(UTYPE)a + (uint64_t)(UTYPE)b)); \
  } \
  static inline STYPE ctm_u_mul##NAME(STYPE a, STYPE b) { \
    return ctm_bits_to_##SHORT((UTYPE)((uint64_t)(UTYPE)a * (uint64_t)(UTYPE)b)); \
  } \
  static inline STYPE ctm_u_neg##NAME(STYPE a) { \
    return ctm_bits_to_##SHORT((UTYPE)(0ULL - (uint64_t)(UTYPE)a)); \
  } \
  static inline STYPE ctm_u_div##NAME(STYPE a, STYPE b) { \
    if (b == 0) { ctm_trap("integer division by zero"); } \
    if (a == (MINVAL) && b == -1) { return (MINVAL); } \
    return (STYPE)(a / b); \
  } \
  static inline STYPE ctm_u_mod##NAME(STYPE a, STYPE b) { \
    if (b == 0) { ctm_trap("integer modulo by zero"); } \
    if (a == (MINVAL) && b == -1) { return (STYPE)0; } \
    return (STYPE)(a % b); \
  } \
  static inline STYPE ctm_u_bitAnd##NAME(STYPE a, STYPE b) { \
    return ctm_bits_to_##SHORT((UTYPE)((uint64_t)(UTYPE)a & (uint64_t)(UTYPE)b)); \
  } \
  static inline STYPE ctm_u_bitOr##NAME(STYPE a, STYPE b) { \
    return ctm_bits_to_##SHORT((UTYPE)((uint64_t)(UTYPE)a | (uint64_t)(UTYPE)b)); \
  } \
  static inline STYPE ctm_u_bitXor##NAME(STYPE a, STYPE b) { \
    return ctm_bits_to_##SHORT((UTYPE)((uint64_t)(UTYPE)a ^ (uint64_t)(UTYPE)b)); \
  } \
  static inline STYPE ctm_u_bitNot##NAME(STYPE a) { \
    return ctm_bits_to_##SHORT((UTYPE)(~(uint64_t)(UTYPE)a)); \
  } \
  static inline STYPE ctm_u_shl##NAME(STYPE a, uint32_t k) { \
    if (k >= (WIDTH)) { return (STYPE)0; } \
    return ctm_bits_to_##SHORT((UTYPE)((uint64_t)(UTYPE)a << k)); \
  } \
  static inline STYPE ctm_u_shr##NAME(STYPE a, uint32_t k) { \
    if (k >= (WIDTH)) { return (STYPE)0; } \
    return ctm_bits_to_##SHORT((UTYPE)((uint64_t)(UTYPE)a >> k)); \
  } \
  static inline STYPE ctm_u_sar##NAME(STYPE a, uint32_t k) { \
    if (k >= (WIDTH)) { return (STYPE)(a < 0 ? -1 : 0); } \
    uint64_t ua = (uint64_t)(UTYPE)a; \
    if (a >= 0) { \
      return ctm_bits_to_##SHORT((UTYPE)(ua >> k)); \
    } \
    uint64_t inv = (uint64_t)(UTYPE)(~ua); \
    return ctm_bits_to_##SHORT((UTYPE)(~(inv >> k))); \
  } \
  static inline STYPE ctm_u_rotl##NAME(STYPE a, uint32_t k) { \
    uint32_t rot = k & ((WIDTH) - 1U); \
    uint64_t ua = (uint64_t)(UTYPE)a; \
    UTYPE r = (rot == 0U) ? (UTYPE)ua : (UTYPE)((ua << rot) | (ua >> ((WIDTH) - rot))); \
    return ctm_bits_to_##SHORT(r); \
  } \
  static inline STYPE ctm_u_rotr##NAME(STYPE a, uint32_t k) { \
    uint32_t rot = k & ((WIDTH) - 1U); \
    uint64_t ua = (uint64_t)(UTYPE)a; \
    UTYPE r = (rot == 0U) ? (UTYPE)ua : (UTYPE)((ua >> rot) | (ua << ((WIDTH) - rot))); \
    return ctm_bits_to_##SHORT(r); \
  } \
  static inline uint32_t ctm_u_popcount##NAME(STYPE a) { \
    return ctm_popcount_u64((uint64_t)(UTYPE)a); \
  } \
  static inline uint32_t ctm_u_clz##NAME(STYPE a) { \
    return ctm_clz_u64((uint64_t)(UTYPE)a, (WIDTH)); \
  } \
  static inline uint32_t ctm_u_ctz##NAME(STYPE a) { \
    return ctm_ctz_u64((uint64_t)(UTYPE)a, (WIDTH)); \
  } \
  static inline STYPE ctm_u_intTo##NAME(ctm_val_t v) { return ctm_unbox_##SHORT(v); } \
  static inline ctm_val_t ctm_u_##LOWER##ToInt(STYPE a) { return ctm_box_##SHORT(a); }

#define CTM_DEF_UNBOXED_UNSIGNED(NAME, LOWER, SHORT, UTYPE, WIDTH) \
  static inline bool ctm_u_eq##NAME(UTYPE a, UTYPE b) { return a == b; } \
  static inline bool ctm_u_lt##NAME(UTYPE a, UTYPE b) { return a < b; } \
  static inline UTYPE ctm_u_add##NAME(UTYPE a, UTYPE b) { \
    return (UTYPE)((uint64_t)a + (uint64_t)b); \
  } \
  static inline UTYPE ctm_u_mul##NAME(UTYPE a, UTYPE b) { \
    return (UTYPE)((uint64_t)a * (uint64_t)b); \
  } \
  static inline UTYPE ctm_u_neg##NAME(UTYPE a) { \
    return (UTYPE)(0ULL - (uint64_t)a); \
  } \
  static inline UTYPE ctm_u_div##NAME(UTYPE a, UTYPE b) { \
    if (b == 0) { ctm_trap("integer division by zero"); } \
    return (UTYPE)(a / b); \
  } \
  static inline UTYPE ctm_u_mod##NAME(UTYPE a, UTYPE b) { \
    if (b == 0) { ctm_trap("integer modulo by zero"); } \
    return (UTYPE)(a % b); \
  } \
  static inline UTYPE ctm_u_bitAnd##NAME(UTYPE a, UTYPE b) { \
    return (UTYPE)((uint64_t)a & (uint64_t)b); \
  } \
  static inline UTYPE ctm_u_bitOr##NAME(UTYPE a, UTYPE b) { \
    return (UTYPE)((uint64_t)a | (uint64_t)b); \
  } \
  static inline UTYPE ctm_u_bitXor##NAME(UTYPE a, UTYPE b) { \
    return (UTYPE)((uint64_t)a ^ (uint64_t)b); \
  } \
  static inline UTYPE ctm_u_bitNot##NAME(UTYPE a) { \
    return (UTYPE)(~(uint64_t)a); \
  } \
  static inline UTYPE ctm_u_shl##NAME(UTYPE a, uint32_t k) { \
    if (k >= (WIDTH)) { return (UTYPE)0; } \
    return (UTYPE)((uint64_t)a << k); \
  } \
  static inline UTYPE ctm_u_shr##NAME(UTYPE a, uint32_t k) { \
    if (k >= (WIDTH)) { return (UTYPE)0; } \
    return (UTYPE)((uint64_t)a >> k); \
  } \
  static inline UTYPE ctm_u_rotl##NAME(UTYPE a, uint32_t k) { \
    uint32_t rot = k & ((WIDTH) - 1U); \
    uint64_t ua = (uint64_t)a; \
    return (rot == 0U) ? a : (UTYPE)((ua << rot) | (ua >> ((WIDTH) - rot))); \
  } \
  static inline UTYPE ctm_u_rotr##NAME(UTYPE a, uint32_t k) { \
    uint32_t rot = k & ((WIDTH) - 1U); \
    uint64_t ua = (uint64_t)a; \
    return (rot == 0U) ? a : (UTYPE)((ua >> rot) | (ua << ((WIDTH) - rot))); \
  } \
  static inline uint32_t ctm_u_popcount##NAME(UTYPE a) { \
    return ctm_popcount_u64((uint64_t)a); \
  } \
  static inline uint32_t ctm_u_clz##NAME(UTYPE a) { \
    return ctm_clz_u64((uint64_t)a, (WIDTH)); \
  } \
  static inline uint32_t ctm_u_ctz##NAME(UTYPE a) { \
    return ctm_ctz_u64((uint64_t)a, (WIDTH)); \
  } \
  static inline UTYPE ctm_u_intTo##NAME(ctm_val_t v) { return ctm_unbox_##SHORT(v); } \
  static inline ctm_val_t ctm_u_##LOWER##ToInt(UTYPE a) { return ctm_box_##SHORT(a); }

CTM_DEF_UNBOXED_SIGNED(Int8, int8, i8, int8_t, uint8_t, INT8_MIN, 8U)
CTM_DEF_UNBOXED_SIGNED(Int16, int16, i16, int16_t, uint16_t, INT16_MIN, 16U)
CTM_DEF_UNBOXED_SIGNED(Int32, int32, i32, int32_t, uint32_t, INT32_MIN, 32U)
CTM_DEF_UNBOXED_SIGNED(Int64, int64, i64, int64_t, uint64_t, INT64_MIN, 64U)

CTM_DEF_UNBOXED_UNSIGNED(UInt8, uint8, u8, uint8_t, 8U)
CTM_DEF_UNBOXED_UNSIGNED(UInt16, uint16, u16, uint16_t, 16U)
CTM_DEF_UNBOXED_UNSIGNED(UInt32, uint32, u32, uint32_t, 32U)
CTM_DEF_UNBOXED_UNSIGNED(UInt64, uint64, u64, uint64_t, 64U)

#undef CTM_DEF_UNBOXED_SIGNED
#undef CTM_DEF_UNBOXED_UNSIGNED

/* Portable UB-free inline unboxed 128-bit SIMD and mask operations */

uint32_t ctm_simd_lane_index_slow(ctm_val_t idx_val, uint32_t width, const char* op);
ctm_v16u8_t ctm_u_vec16u8FromArray(ctm_val_t arr_val);

static inline uint32_t ctm_simd_lane_index(ctm_val_t idx_val, uint32_t width, const char* op) {
  if (ctm_is_small_fin(idx_val)) {
    uint64_t idx = ctm_small_fin_val(idx_val);
    if (idx < (uint64_t)width) {
      return (uint32_t)idx;
    }
  }
  return ctm_simd_lane_index_slow(idx_val, width, op);
}

static inline float ctm_u_f32_min(float a, float b) {
  if (isnan(a)) { return b; }
  if (isnan(b)) { return a; }
  if (a == 0.0f && b == 0.0f) { return (signbit(a) || signbit(b)) ? -0.0f : 0.0f; }
  return (a < b) ? a : b;
}

static inline float ctm_u_f32_max(float a, float b) {
  if (isnan(a)) { return b; }
  if (isnan(b)) { return a; }
  if (a == 0.0f && b == 0.0f) { return (signbit(a) && signbit(b)) ? -0.0f : 0.0f; }
  return (a > b) ? a : b;
}

static inline double ctm_u_f64_min(double a, double b) {
  if (isnan(a)) { return b; }
  if (isnan(b)) { return a; }
  if (a == 0.0 && b == 0.0) { return (signbit(a) || signbit(b)) ? -0.0 : 0.0; }
  return (a < b) ? a : b;
}

static inline double ctm_u_f64_max(double a, double b) {
  if (isnan(a)) { return b; }
  if (isnan(b)) { return a; }
  if (a == 0.0 && b == 0.0) { return (signbit(a) && signbit(b)) ? -0.0 : 0.0; }
  return (a > b) ? a : b;
}

#if CTM_SIMD_VECTOR_EXT && defined(__clang__)
#  if defined(__has_builtin)
#    if __has_builtin(__builtin_elementwise_fma)
#      define CTM_HAS_ELEMENTWISE_FMA 1
#    endif
#  endif
#endif

/* Vec16u8 + Mask16 */

static inline ctm_v16u8_t ctm_u_vec16u8Splat(uint8_t x) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v16u8_t){ x, x, x, x, x, x, x, x, x, x, x, x, x, x, x, x };
#else
  ctm_v16u8_t out;
  memset(out.lanes, x, 16);
  return out;
#endif
}

static inline uint8_t ctm_u_vec16u8LaneAt(ctm_v16u8_t v, ctm_val_t idx) {
  uint32_t lane = ctm_simd_lane_index(idx, 16U, "std:vec16u8LaneAt");
  uint8_t buf[16];
  memcpy(buf, &v, 16);
  return buf[lane];
}

static inline ctm_v16u8_t ctm_u_vec16u8WithLane(ctm_v16u8_t v, ctm_val_t idx, uint8_t val) {
  uint32_t lane = ctm_simd_lane_index(idx, 16U, "std:vec16u8WithLane");
  uint8_t buf[16];
  memcpy(buf, &v, 16);
  buf[lane] = val;
  ctm_v16u8_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline uint16_t ctm_u_vec16u8CmpEq(ctm_v16u8_t a, ctm_v16u8_t b) {
  uint8_t la[16], lb[16];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 16U; i++) {
    if (la[i] == lb[i]) { bits |= (uint16_t)(1U << i); }
  }
  return bits;
}

static inline uint16_t ctm_u_vec16u8CmpLt(ctm_v16u8_t a, ctm_v16u8_t b) {
  uint8_t la[16], lb[16];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint16_t bits = 0U;
  for (uint32_t i = 0; i < 16U; i++) {
    if (la[i] < lb[i]) { bits |= (uint16_t)(1U << i); }
  }
  return bits;
}

static inline ctm_v16u8_t ctm_u_vec16u8BitAnd(ctm_v16u8_t a, ctm_v16u8_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a & b;
#else
  ctm_v16u8_t out;
  for (uint32_t i = 0; i < 16U; i++) { out.lanes[i] = (uint8_t)(a.lanes[i] & b.lanes[i]); }
  return out;
#endif
}

static inline ctm_v16u8_t ctm_u_vec16u8BitOr(ctm_v16u8_t a, ctm_v16u8_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a | b;
#else
  ctm_v16u8_t out;
  for (uint32_t i = 0; i < 16U; i++) { out.lanes[i] = (uint8_t)(a.lanes[i] | b.lanes[i]); }
  return out;
#endif
}

static inline ctm_v16u8_t ctm_u_vec16u8BitXor(ctm_v16u8_t a, ctm_v16u8_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a ^ b;
#else
  ctm_v16u8_t out;
  for (uint32_t i = 0; i < 16U; i++) { out.lanes[i] = (uint8_t)(a.lanes[i] ^ b.lanes[i]); }
  return out;
#endif
}

static inline ctm_v16u8_t ctm_u_vec16u8Select(uint16_t mask, ctm_v16u8_t a, ctm_v16u8_t b) {
  uint8_t la[16], lb[16], lo[16];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  for (uint32_t i = 0; i < 16U; i++) {
    lo[i] = ((mask >> i) & 1U) ? la[i] : lb[i];
  }
  ctm_v16u8_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline uint32_t ctm_u_mask16ToBitmask(uint16_t m) { return (uint32_t)m; }
static inline bool ctm_u_mask16Any(uint16_t m) { return m != 0U; }
static inline bool ctm_u_mask16All(uint16_t m) { return m == 0xFFFFU; }

/* Vec4f32 + Mask4 */

static inline ctm_v4f32_t ctm_u_vec4f32Splat(float x) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v4f32_t){ x, x, x, x };
#else
  ctm_v4f32_t out = { .lanes = { x, x, x, x } };
  return out;
#endif
}

static inline ctm_v4f32_t ctm_u_vec4f32From4(float a, float b, float c, float d) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v4f32_t){ a, b, c, d };
#else
  ctm_v4f32_t out = { .lanes = { a, b, c, d } };
  return out;
#endif
}

static inline float ctm_u_vec4f32LaneAt(ctm_v4f32_t v, ctm_val_t idx) {
  uint32_t lane = ctm_simd_lane_index(idx, 4U, "std:vec4f32LaneAt");
  float buf[4];
  memcpy(buf, &v, 16);
  return buf[lane];
}

static inline ctm_v4f32_t ctm_u_vec4f32WithLane(ctm_v4f32_t v, ctm_val_t idx, float val) {
  uint32_t lane = ctm_simd_lane_index(idx, 4U, "std:vec4f32WithLane");
  float buf[4];
  memcpy(buf, &v, 16);
  buf[lane] = val;
  ctm_v4f32_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v4f32_t ctm_u_vec4f32Add(ctm_v4f32_t a, ctm_v4f32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a + b;
#else
  ctm_v4f32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] + b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4f32_t ctm_u_vec4f32Sub(ctm_v4f32_t a, ctm_v4f32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a - b;
#else
  ctm_v4f32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] - b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4f32_t ctm_u_vec4f32Mul(ctm_v4f32_t a, ctm_v4f32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a * b;
#else
  ctm_v4f32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] * b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4f32_t ctm_u_vec4f32Div(ctm_v4f32_t a, ctm_v4f32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a / b;
#else
  ctm_v4f32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] / b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4f32_t ctm_u_vec4f32Sqrt(ctm_v4f32_t v) {
  float buf[4];
  memcpy(buf, &v, 16);
  for (uint32_t i = 0; i < 4U; i++) { buf[i] = sqrtf(buf[i]); }
  ctm_v4f32_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v4f32_t ctm_u_vec4f32Abs(ctm_v4f32_t v) {
  float buf[4];
  memcpy(buf, &v, 16);
  for (uint32_t i = 0; i < 4U; i++) { buf[i] = fabsf(buf[i]); }
  ctm_v4f32_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v4f32_t ctm_u_vec4f32Neg(ctm_v4f32_t v) {
#if CTM_SIMD_VECTOR_EXT
  return -v;
#else
  ctm_v4f32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = -v.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4f32_t ctm_u_vec4f32Min(ctm_v4f32_t a, ctm_v4f32_t b) {
  float la[4], lb[4], lo[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  for (uint32_t i = 0; i < 4U; i++) { lo[i] = ctm_u_f32_min(la[i], lb[i]); }
  ctm_v4f32_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline ctm_v4f32_t ctm_u_vec4f32Max(ctm_v4f32_t a, ctm_v4f32_t b) {
  float la[4], lb[4], lo[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  for (uint32_t i = 0; i < 4U; i++) { lo[i] = ctm_u_f32_max(la[i], lb[i]); }
  ctm_v4f32_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline ctm_v4f32_t ctm_u_vec4f32Fma(ctm_v4f32_t a, ctm_v4f32_t b, ctm_v4f32_t c) {
#if defined(CTM_HAS_ELEMENTWISE_FMA)
  return __builtin_elementwise_fma(a, b, c);
#else
  float la[4], lb[4], lc[4], lo[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  memcpy(lc, &c, 16);
  for (uint32_t i = 0; i < 4U; i++) { lo[i] = fmaf(la[i], lb[i], lc[i]); }
  ctm_v4f32_t out;
  memcpy(&out, lo, 16);
  return out;
#endif
}

static inline float ctm_u_vec4f32ReduceAdd(ctm_v4f32_t v) {
  float buf[4];
  memcpy(buf, &v, 16);
  return (buf[0] + buf[1]) + (buf[2] + buf[3]);
}

static inline uint8_t ctm_u_vec4f32CmpEq(ctm_v4f32_t a, ctm_v4f32_t b) {
  float la[4], lb[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (la[i] == lb[i]) { bits |= (uint8_t)(1U << i); }
  }
  return bits;
}

static inline uint8_t ctm_u_vec4f32CmpLt(ctm_v4f32_t a, ctm_v4f32_t b) {
  float la[4], lb[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (la[i] < lb[i]) { bits |= (uint8_t)(1U << i); }
  }
  return bits;
}

static inline uint8_t ctm_u_vec4f32CmpLe(ctm_v4f32_t a, ctm_v4f32_t b) {
  float la[4], lb[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (la[i] <= lb[i]) { bits |= (uint8_t)(1U << i); }
  }
  return bits;
}

static inline ctm_v4f32_t ctm_u_vec4f32Select(uint8_t mask, ctm_v4f32_t a, ctm_v4f32_t b) {
  float la[4], lb[4], lo[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  for (uint32_t i = 0; i < 4U; i++) {
    lo[i] = ((mask >> i) & 1U) ? la[i] : lb[i];
  }
  ctm_v4f32_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline uint32_t ctm_u_mask4ToBitmask(uint8_t m) { return (uint32_t)(m & 0xFU); }
static inline bool ctm_u_mask4Any(uint8_t m) { return (m & 0xFU) != 0U; }
static inline bool ctm_u_mask4All(uint8_t m) { return (m & 0xFU) == 0xFU; }

/* Vec2f64 + Mask2 */

static inline ctm_v2f64_t ctm_u_vec2f64Splat(double x) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v2f64_t){ x, x };
#else
  ctm_v2f64_t out = { .lanes = { x, x } };
  return out;
#endif
}

static inline ctm_v2f64_t ctm_u_vec2f64From2(double a, double b) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v2f64_t){ a, b };
#else
  ctm_v2f64_t out = { .lanes = { a, b } };
  return out;
#endif
}

static inline double ctm_u_vec2f64LaneAt(ctm_v2f64_t v, ctm_val_t idx) {
  uint32_t lane = ctm_simd_lane_index(idx, 2U, "std:vec2f64LaneAt");
  double buf[2];
  memcpy(buf, &v, 16);
  return buf[lane];
}

static inline ctm_v2f64_t ctm_u_vec2f64WithLane(ctm_v2f64_t v, ctm_val_t idx, double val) {
  uint32_t lane = ctm_simd_lane_index(idx, 2U, "std:vec2f64WithLane");
  double buf[2];
  memcpy(buf, &v, 16);
  buf[lane] = val;
  ctm_v2f64_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v2f64_t ctm_u_vec2f64Add(ctm_v2f64_t a, ctm_v2f64_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a + b;
#else
  ctm_v2f64_t out;
  for (uint32_t i = 0; i < 2U; i++) { out.lanes[i] = a.lanes[i] + b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v2f64_t ctm_u_vec2f64Sub(ctm_v2f64_t a, ctm_v2f64_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a - b;
#else
  ctm_v2f64_t out;
  for (uint32_t i = 0; i < 2U; i++) { out.lanes[i] = a.lanes[i] - b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v2f64_t ctm_u_vec2f64Mul(ctm_v2f64_t a, ctm_v2f64_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a * b;
#else
  ctm_v2f64_t out;
  for (uint32_t i = 0; i < 2U; i++) { out.lanes[i] = a.lanes[i] * b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v2f64_t ctm_u_vec2f64Div(ctm_v2f64_t a, ctm_v2f64_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a / b;
#else
  ctm_v2f64_t out;
  for (uint32_t i = 0; i < 2U; i++) { out.lanes[i] = a.lanes[i] / b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v2f64_t ctm_u_vec2f64Sqrt(ctm_v2f64_t v) {
  double buf[2];
  memcpy(buf, &v, 16);
  buf[0] = sqrt(buf[0]);
  buf[1] = sqrt(buf[1]);
  ctm_v2f64_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v2f64_t ctm_u_vec2f64Abs(ctm_v2f64_t v) {
  double buf[2];
  memcpy(buf, &v, 16);
  buf[0] = fabs(buf[0]);
  buf[1] = fabs(buf[1]);
  ctm_v2f64_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v2f64_t ctm_u_vec2f64Neg(ctm_v2f64_t v) {
#if CTM_SIMD_VECTOR_EXT
  return -v;
#else
  ctm_v2f64_t out;
  out.lanes[0] = -v.lanes[0];
  out.lanes[1] = -v.lanes[1];
  return out;
#endif
}

static inline ctm_v2f64_t ctm_u_vec2f64Min(ctm_v2f64_t a, ctm_v2f64_t b) {
  double la[2], lb[2], lo[2];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  lo[0] = ctm_u_f64_min(la[0], lb[0]);
  lo[1] = ctm_u_f64_min(la[1], lb[1]);
  ctm_v2f64_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline ctm_v2f64_t ctm_u_vec2f64Max(ctm_v2f64_t a, ctm_v2f64_t b) {
  double la[2], lb[2], lo[2];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  lo[0] = ctm_u_f64_max(la[0], lb[0]);
  lo[1] = ctm_u_f64_max(la[1], lb[1]);
  ctm_v2f64_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline ctm_v2f64_t ctm_u_vec2f64Fma(ctm_v2f64_t a, ctm_v2f64_t b, ctm_v2f64_t c) {
#if defined(CTM_HAS_ELEMENTWISE_FMA)
  return __builtin_elementwise_fma(a, b, c);
#else
  double la[2], lb[2], lc[2], lo[2];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  memcpy(lc, &c, 16);
  lo[0] = fma(la[0], lb[0], lc[0]);
  lo[1] = fma(la[1], lb[1], lc[1]);
  ctm_v2f64_t out;
  memcpy(&out, lo, 16);
  return out;
#endif
}

static inline double ctm_u_vec2f64ReduceAdd(ctm_v2f64_t v) {
  double buf[2];
  memcpy(buf, &v, 16);
  return buf[0] + buf[1];
}

static inline uint8_t ctm_u_vec2f64CmpEq(ctm_v2f64_t a, ctm_v2f64_t b) {
  double la[2], lb[2];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  if (la[0] == lb[0]) { bits |= 1U; }
  if (la[1] == lb[1]) { bits |= 2U; }
  return bits;
}

static inline uint8_t ctm_u_vec2f64CmpLt(ctm_v2f64_t a, ctm_v2f64_t b) {
  double la[2], lb[2];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  if (la[0] < lb[0]) { bits |= 1U; }
  if (la[1] < lb[1]) { bits |= 2U; }
  return bits;
}

static inline uint8_t ctm_u_vec2f64CmpLe(ctm_v2f64_t a, ctm_v2f64_t b) {
  double la[2], lb[2];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  if (la[0] <= lb[0]) { bits |= 1U; }
  if (la[1] <= lb[1]) { bits |= 2U; }
  return bits;
}

static inline ctm_v2f64_t ctm_u_vec2f64Select(uint8_t mask, ctm_v2f64_t a, ctm_v2f64_t b) {
  double la[2], lb[2], lo[2];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  lo[0] = (mask & 1U) ? la[0] : lb[0];
  lo[1] = (mask & 2U) ? la[1] : lb[1];
  ctm_v2f64_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline uint32_t ctm_u_mask2ToBitmask(uint8_t m) { return (uint32_t)(m & 0x3U); }
static inline bool ctm_u_mask2Any(uint8_t m) { return (m & 0x3U) != 0U; }
static inline bool ctm_u_mask2All(uint8_t m) { return (m & 0x3U) == 0x3U; }

/* Vec4u32 */

static inline ctm_v4u32_t ctm_u_vec4u32Splat(uint32_t x) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v4u32_t){ x, x, x, x };
#else
  ctm_v4u32_t out = { .lanes = { x, x, x, x } };
  return out;
#endif
}

static inline ctm_v4u32_t ctm_u_vec4u32From4(uint32_t a, uint32_t b, uint32_t c, uint32_t d) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v4u32_t){ a, b, c, d };
#else
  ctm_v4u32_t out = { .lanes = { a, b, c, d } };
  return out;
#endif
}

static inline uint32_t ctm_u_vec4u32LaneAt(ctm_v4u32_t v, ctm_val_t idx) {
  uint32_t lane = ctm_simd_lane_index(idx, 4U, "std:vec4u32LaneAt");
  uint32_t buf[4];
  memcpy(buf, &v, 16);
  return buf[lane];
}

static inline ctm_v4u32_t ctm_u_vec4u32WithLane(ctm_v4u32_t v, ctm_val_t idx, uint32_t val) {
  uint32_t lane = ctm_simd_lane_index(idx, 4U, "std:vec4u32WithLane");
  uint32_t buf[4];
  memcpy(buf, &v, 16);
  buf[lane] = val;
  ctm_v4u32_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v4u32_t ctm_u_vec4u32Add(ctm_v4u32_t a, ctm_v4u32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a + b;
#else
  ctm_v4u32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] + b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4u32_t ctm_u_vec4u32Sub(ctm_v4u32_t a, ctm_v4u32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a - b;
#else
  ctm_v4u32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] - b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4u32_t ctm_u_vec4u32Mul(ctm_v4u32_t a, ctm_v4u32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a * b;
#else
  ctm_v4u32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] * b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4u32_t ctm_u_vec4u32BitAnd(ctm_v4u32_t a, ctm_v4u32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a & b;
#else
  ctm_v4u32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] & b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4u32_t ctm_u_vec4u32BitOr(ctm_v4u32_t a, ctm_v4u32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a | b;
#else
  ctm_v4u32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] | b.lanes[i]; }
  return out;
#endif
}

static inline ctm_v4u32_t ctm_u_vec4u32BitXor(ctm_v4u32_t a, ctm_v4u32_t b) {
#if CTM_SIMD_VECTOR_EXT
  return a ^ b;
#else
  ctm_v4u32_t out;
  for (uint32_t i = 0; i < 4U; i++) { out.lanes[i] = a.lanes[i] ^ b.lanes[i]; }
  return out;
#endif
}

static inline uint8_t ctm_u_vec4u32CmpEq(ctm_v4u32_t a, ctm_v4u32_t b) {
  uint32_t la[4], lb[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (la[i] == lb[i]) { bits |= (uint8_t)(1U << i); }
  }
  return bits;
}

static inline uint8_t ctm_u_vec4u32CmpLt(ctm_v4u32_t a, ctm_v4u32_t b) {
  uint32_t la[4], lb[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (la[i] < lb[i]) { bits |= (uint8_t)(1U << i); }
  }
  return bits;
}

static inline ctm_v4u32_t ctm_u_vec4u32Select(uint8_t mask, ctm_v4u32_t a, ctm_v4u32_t b) {
  uint32_t la[4], lb[4], lo[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  for (uint32_t i = 0; i < 4U; i++) {
    lo[i] = ((mask >> i) & 1U) ? la[i] : lb[i];
  }
  ctm_v4u32_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline uint32_t ctm_u_vec4u32ReduceAdd(ctm_v4u32_t v) {
  uint32_t buf[4];
  memcpy(buf, &v, 16);
  return (buf[0] + buf[1]) + (buf[2] + buf[3]);
}

/* Vec4i32 (wrapping 32-bit arithmetic via unsigned bitcast for zero UB) */

static inline ctm_v4u32_t ctm_v4i32_to_u32(ctm_v4i32_t v) {
  ctm_v4u32_t out;
  memcpy(&out, &v, 16);
  return out;
}

static inline ctm_v4i32_t ctm_v4u32_to_i32(ctm_v4u32_t v) {
  ctm_v4i32_t out;
  memcpy(&out, &v, 16);
  return out;
}

static inline ctm_v4i32_t ctm_u_vec4i32Splat(int32_t x) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v4i32_t){ x, x, x, x };
#else
  ctm_v4i32_t out = { .lanes = { x, x, x, x } };
  return out;
#endif
}

static inline ctm_v4i32_t ctm_u_vec4i32From4(int32_t a, int32_t b, int32_t c, int32_t d) {
#if CTM_SIMD_VECTOR_EXT
  return (ctm_v4i32_t){ a, b, c, d };
#else
  ctm_v4i32_t out = { .lanes = { a, b, c, d } };
  return out;
#endif
}

static inline int32_t ctm_u_vec4i32LaneAt(ctm_v4i32_t v, ctm_val_t idx) {
  uint32_t lane = ctm_simd_lane_index(idx, 4U, "std:vec4i32LaneAt");
  int32_t buf[4];
  memcpy(buf, &v, 16);
  return buf[lane];
}

static inline ctm_v4i32_t ctm_u_vec4i32WithLane(ctm_v4i32_t v, ctm_val_t idx, int32_t val) {
  uint32_t lane = ctm_simd_lane_index(idx, 4U, "std:vec4i32WithLane");
  int32_t buf[4];
  memcpy(buf, &v, 16);
  buf[lane] = val;
  ctm_v4i32_t out;
  memcpy(&out, buf, 16);
  return out;
}

static inline ctm_v4i32_t ctm_u_vec4i32Add(ctm_v4i32_t a, ctm_v4i32_t b) {
  return ctm_v4u32_to_i32(ctm_u_vec4u32Add(ctm_v4i32_to_u32(a), ctm_v4i32_to_u32(b)));
}

static inline ctm_v4i32_t ctm_u_vec4i32Sub(ctm_v4i32_t a, ctm_v4i32_t b) {
  return ctm_v4u32_to_i32(ctm_u_vec4u32Sub(ctm_v4i32_to_u32(a), ctm_v4i32_to_u32(b)));
}

static inline ctm_v4i32_t ctm_u_vec4i32Mul(ctm_v4i32_t a, ctm_v4i32_t b) {
  return ctm_v4u32_to_i32(ctm_u_vec4u32Mul(ctm_v4i32_to_u32(a), ctm_v4i32_to_u32(b)));
}

static inline ctm_v4i32_t ctm_u_vec4i32BitAnd(ctm_v4i32_t a, ctm_v4i32_t b) {
  return ctm_v4u32_to_i32(ctm_u_vec4u32BitAnd(ctm_v4i32_to_u32(a), ctm_v4i32_to_u32(b)));
}

static inline ctm_v4i32_t ctm_u_vec4i32BitOr(ctm_v4i32_t a, ctm_v4i32_t b) {
  return ctm_v4u32_to_i32(ctm_u_vec4u32BitOr(ctm_v4i32_to_u32(a), ctm_v4i32_to_u32(b)));
}

static inline ctm_v4i32_t ctm_u_vec4i32BitXor(ctm_v4i32_t a, ctm_v4i32_t b) {
  return ctm_v4u32_to_i32(ctm_u_vec4u32BitXor(ctm_v4i32_to_u32(a), ctm_v4i32_to_u32(b)));
}

static inline uint8_t ctm_u_vec4i32CmpEq(ctm_v4i32_t a, ctm_v4i32_t b) {
  int32_t la[4], lb[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (la[i] == lb[i]) { bits |= (uint8_t)(1U << i); }
  }
  return bits;
}

static inline uint8_t ctm_u_vec4i32CmpLt(ctm_v4i32_t a, ctm_v4i32_t b) {
  int32_t la[4], lb[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  uint8_t bits = 0U;
  for (uint32_t i = 0; i < 4U; i++) {
    if (la[i] < lb[i]) { bits |= (uint8_t)(1U << i); }
  }
  return bits;
}

static inline ctm_v4i32_t ctm_u_vec4i32Select(uint8_t mask, ctm_v4i32_t a, ctm_v4i32_t b) {
  int32_t la[4], lb[4], lo[4];
  memcpy(la, &a, 16);
  memcpy(lb, &b, 16);
  for (uint32_t i = 0; i < 4U; i++) {
    lo[i] = ((mask >> i) & 1U) ? la[i] : lb[i];
  }
  ctm_v4i32_t out;
  memcpy(&out, lo, 16);
  return out;
}

static inline int32_t ctm_u_vec4i32ReduceAdd(ctm_v4i32_t v) {
  uint32_t s = ctm_u_vec4u32ReduceAdd(ctm_v4i32_to_u32(v));
  int32_t out = 0;
  memcpy(&out, &s, sizeof(out));
  return out;
}

/* Packed array layout helpers and zero-record-alloc fused MutArray operations */

static inline size_t ctm_arr_elem_size(uint8_t subkind) {
  switch (subkind) {
    case CTM_ARR_BOXED: return sizeof(ctm_val_t);
    case CTM_ARR_U8:
    case CTM_ARR_I8:    return 1U;
    case CTM_ARR_U16:
    case CTM_ARR_I16:   return 2U;
    case CTM_ARR_U32:
    case CTM_ARR_I32:
    case CTM_ARR_F32:   return 4U;
    case CTM_ARR_U64:
    case CTM_ARR_I64:
    case CTM_ARR_F64:   return 8U;
    default: ctm_trap("corrupt array subkind");
  }
}

static inline uint8_t* ctm_arr_raw_data(ctm_array_t* arr) {
  return (uint8_t*)(void*)arr->elems;
}

static inline const uint8_t* ctm_arr_raw_cdata(const ctm_array_t* arr) {
  return (const uint8_t*)(const void*)arr->elems;
}

static inline ctm_val_t ctm_arr_load_boxed(const ctm_array_t* arr, uint32_t idx) {
  uint8_t sk = arr->hdr.subkind;
  if (sk == CTM_ARR_BOXED) {
    ctm_val_t elem = arr->elems[idx];
    ctm_inc(elem, 1);
    return elem;
  }
  const uint8_t* data = ctm_arr_raw_cdata(arr);
  switch (sk) {
    case CTM_ARR_U8:  return ctm_box_u8(data[idx]);
    case CTM_ARR_I8:  { int8_t x = 0; memcpy(&x, data + (size_t)idx, 1U); return ctm_box_i8(x); }
    case CTM_ARR_U16: { uint16_t x = 0; memcpy(&x, data + (size_t)idx * 2U, 2U); return ctm_box_u16(x); }
    case CTM_ARR_I16: { int16_t x = 0; memcpy(&x, data + (size_t)idx * 2U, 2U); return ctm_box_i16(x); }
    case CTM_ARR_U32: { uint32_t x = 0; memcpy(&x, data + (size_t)idx * 4U, 4U); return ctm_box_u32(x); }
    case CTM_ARR_I32: { int32_t x = 0; memcpy(&x, data + (size_t)idx * 4U, 4U); return ctm_box_i32(x); }
    case CTM_ARR_U64: { uint64_t x = 0; memcpy(&x, data + (size_t)idx * 8U, 8U); return ctm_box_u64(x); }
    case CTM_ARR_I64: { int64_t x = 0; memcpy(&x, data + (size_t)idx * 8U, 8U); return ctm_box_i64(x); }
    case CTM_ARR_F32: { float x = 0.0f; memcpy(&x, data + (size_t)idx * 4U, 4U); return ctm_box_f32(x); }
    case CTM_ARR_F64: { double x = 0.0; memcpy(&x, data + (size_t)idx * 8U, 8U); return ctm_box_f64(x); }
    default: ctm_trap("corrupt array subkind");
  }
}

static inline void ctm_arr_store_packed_val(ctm_array_t* arr, uint32_t idx, ctm_val_t val) {
  uint8_t* data = ctm_arr_raw_data(arr);
  switch (arr->hdr.subkind) {
    case CTM_ARR_U8:  { uint8_t x = ctm_unbox_u8(val); data[idx] = x; return; }
    case CTM_ARR_I8:  { int8_t x = ctm_unbox_i8(val); memcpy(data + (size_t)idx, &x, 1U); return; }
    case CTM_ARR_U16: { uint16_t x = ctm_unbox_u16(val); memcpy(data + (size_t)idx * 2U, &x, 2U); return; }
    case CTM_ARR_I16: { int16_t x = ctm_unbox_i16(val); memcpy(data + (size_t)idx * 2U, &x, 2U); return; }
    case CTM_ARR_U32: { uint32_t x = ctm_unbox_u32(val); memcpy(data + (size_t)idx * 4U, &x, 4U); return; }
    case CTM_ARR_I32: { int32_t x = ctm_unbox_i32(val); memcpy(data + (size_t)idx * 4U, &x, 4U); return; }
    case CTM_ARR_U64: { uint64_t x = ctm_unbox_u64(val); memcpy(data + (size_t)idx * 8U, &x, 8U); return; }
    case CTM_ARR_I64: { int64_t x = ctm_unbox_i64(val); memcpy(data + (size_t)idx * 8U, &x, 8U); return; }
    case CTM_ARR_F32: { float x = ctm_unbox_f32(val); memcpy(data + (size_t)idx * 4U, &x, 4U); return; }
    case CTM_ARR_F64: { double x = ctm_unbox_f64(val); memcpy(data + (size_t)idx * 8U, &x, 8U); return; }
    default: ctm_trap("corrupt array subkind");
  }
}

typedef struct {
  ctm_val_t elem;
  ctm_val_t arr;
} ctm_arr_pair_val_t;

ctm_arr_pair_val_t ctm_mutArrayGet_pair_slow(ctm_val_t arr_val, ctm_val_t idx_val);
ctm_arr_pair_val_t ctm_mutArraySwap_pair_slow(ctm_val_t arr_val, ctm_val_t idx_val, ctm_val_t new_val);

static inline ctm_arr_pair_val_t ctm_mutArrayGet_pair(ctm_val_t arr_val, ctm_val_t idx_val) {
  if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) {
    ctm_obj_t* obj = ctm_as_ptr(arr_val);
    uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
    if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == CTM_ARR_BOXED && rf == 1ULL) {
      uint64_t idx = ctm_small_fin_val(idx_val);
      if (idx < (uint64_t)obj->size) {
        ctm_array_t* arr = (ctm_array_t*)obj;
        const ctm_val_t* restrict elems = arr->elems;
        ctm_val_t elem = elems[idx];
        ctm_inc(elem, 1);
        ctm_arr_pair_val_t pair = { elem, arr_val };
        return pair;
      }
    }
  }
  return ctm_mutArrayGet_pair_slow(arr_val, idx_val);
}

static inline ctm_arr_pair_val_t ctm_mutArraySwap_pair(ctm_val_t arr_val, ctm_val_t idx_val,
                                                       ctm_val_t new_val) {
  if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) {
    ctm_obj_t* obj = ctm_as_ptr(arr_val);
    uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed);
    if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == CTM_ARR_BOXED && rf == 1ULL) {
      uint64_t idx = ctm_small_fin_val(idx_val);
      if (idx < (uint64_t)obj->size) {
        ctm_array_t* arr = (ctm_array_t*)obj;
        ctm_val_t* restrict elems = arr->elems;
        ctm_val_t old = elems[idx];
        elems[idx] = new_val;
        ctm_arr_pair_val_t pair = { old, arr_val };
        return pair;
      }
    }
  }
  return ctm_mutArraySwap_pair_slow(arr_val, idx_val, new_val);
}

#define CTM_DEFINE_PACKED_ARRAY_OPS(TAG, CTYPE, SUBKIND, BOX_FN, UNBOX_FN) \
  typedef struct { \
    CTYPE elem; \
    ctm_val_t arr; \
  } ctm_arr_pair_##TAG##_t; \
  static inline ctm_arr_pair_##TAG##_t ctm_mutArrayGet_pair_##TAG( \
      ctm_val_t arr_val, ctm_val_t idx_val) { \
    if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) { \
      ctm_obj_t* obj = ctm_as_ptr(arr_val); \
      uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed); \
      if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == (SUBKIND) && rf == 1ULL) { \
        uint64_t idx = ctm_small_fin_val(idx_val); \
        if (idx < (uint64_t)obj->size) { \
          CTYPE elem; \
          memcpy(&elem, ctm_arr_raw_cdata((const ctm_array_t*)obj) + (size_t)idx * sizeof(CTYPE), sizeof(CTYPE)); \
          ctm_arr_pair_##TAG##_t pair = { elem, arr_val }; \
          return pair; \
        } \
      } \
    } \
    ctm_arr_pair_val_t bp = ctm_mutArrayGet_pair_slow(arr_val, idx_val); \
    CTYPE elem = UNBOX_FN(bp.elem); \
    ctm_dec(bp.elem); \
    ctm_arr_pair_##TAG##_t pair = { elem, bp.arr }; \
    return pair; \
  } \
  static inline ctm_val_t ctm_mutArraySet_u_##TAG( \
      ctm_val_t arr_val, ctm_val_t idx_val, CTYPE new_val) { \
    if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) { \
      ctm_obj_t* obj = ctm_as_ptr(arr_val); \
      uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed); \
      if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == (SUBKIND) && rf == 1ULL) { \
        uint64_t idx = ctm_small_fin_val(idx_val); \
        if (idx < (uint64_t)obj->size) { \
          memcpy(ctm_arr_raw_data((ctm_array_t*)obj) + (size_t)idx * sizeof(CTYPE), &new_val, sizeof(CTYPE)); \
          return arr_val; \
        } \
      } \
    } \
    return ctm_op_mutArraySet_slow(arr_val, idx_val, BOX_FN(new_val)); \
  } \
  static inline ctm_val_t ctm_mutArraySet_b_##TAG( \
      ctm_val_t arr_val, ctm_val_t idx_val, ctm_val_t new_val) { \
    if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) { \
      ctm_obj_t* obj = ctm_as_ptr(arr_val); \
      uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed); \
      if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == (SUBKIND) && rf == 1ULL) { \
        uint64_t idx = ctm_small_fin_val(idx_val); \
        if (idx < (uint64_t)obj->size) { \
          CTYPE nv = UNBOX_FN(new_val); \
          ctm_dec(new_val); \
          memcpy(ctm_arr_raw_data((ctm_array_t*)obj) + (size_t)idx * sizeof(CTYPE), &nv, sizeof(CTYPE)); \
          return arr_val; \
        } \
      } \
    } \
    return ctm_op_mutArraySet_slow(arr_val, idx_val, new_val); \
  } \
  static inline ctm_arr_pair_##TAG##_t ctm_mutArraySwap_pair_u_##TAG( \
      ctm_val_t arr_val, ctm_val_t idx_val, CTYPE new_val) { \
    if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) { \
      ctm_obj_t* obj = ctm_as_ptr(arr_val); \
      uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed); \
      if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == (SUBKIND) && rf == 1ULL) { \
        uint64_t idx = ctm_small_fin_val(idx_val); \
        if (idx < (uint64_t)obj->size) { \
          uint8_t* ptr = ctm_arr_raw_data((ctm_array_t*)obj) + (size_t)idx * sizeof(CTYPE); \
          CTYPE old; \
          memcpy(&old, ptr, sizeof(CTYPE)); \
          memcpy(ptr, &new_val, sizeof(CTYPE)); \
          ctm_arr_pair_##TAG##_t pair = { old, arr_val }; \
          return pair; \
        } \
      } \
    } \
    ctm_arr_pair_val_t bp = ctm_mutArraySwap_pair_slow(arr_val, idx_val, BOX_FN(new_val)); \
    CTYPE old = UNBOX_FN(bp.elem); \
    ctm_dec(bp.elem); \
    ctm_arr_pair_##TAG##_t pair = { old, bp.arr }; \
    return pair; \
  } \
  static inline ctm_arr_pair_##TAG##_t ctm_mutArraySwap_pair_b_##TAG( \
      ctm_val_t arr_val, ctm_val_t idx_val, ctm_val_t new_val) { \
    if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) { \
      ctm_obj_t* obj = ctm_as_ptr(arr_val); \
      uint64_t rf = atomic_load_explicit(&obj->rc_flags, memory_order_relaxed); \
      if (obj->kind == CTM_OBJ_MUT_ARRAY && obj->subkind == (SUBKIND) && rf == 1ULL) { \
        uint64_t idx = ctm_small_fin_val(idx_val); \
        if (idx < (uint64_t)obj->size) { \
          uint8_t* ptr = ctm_arr_raw_data((ctm_array_t*)obj) + (size_t)idx * sizeof(CTYPE); \
          CTYPE old; \
          memcpy(&old, ptr, sizeof(CTYPE)); \
          CTYPE nv = UNBOX_FN(new_val); \
          ctm_dec(new_val); \
          memcpy(ptr, &nv, sizeof(CTYPE)); \
          ctm_arr_pair_##TAG##_t pair = { old, arr_val }; \
          return pair; \
        } \
      } \
    } \
    ctm_arr_pair_val_t bp = ctm_mutArraySwap_pair_slow(arr_val, idx_val, new_val); \
    CTYPE old = UNBOX_FN(bp.elem); \
    ctm_dec(bp.elem); \
    ctm_arr_pair_##TAG##_t pair = { old, bp.arr }; \
    return pair; \
  } \
  static inline CTYPE ctm_readSliceAt_u_##TAG(ctm_val_t slice_val, ctm_val_t idx_val) { \
    if (ctm_is_ptr(slice_val) && ctm_is_small_fin(idx_val)) { \
      const ctm_obj_t* sobj = ctm_as_ptr(slice_val); \
      if (sobj->kind == CTM_OBJ_READ_SLICE) { \
        const ctm_read_slice_t* rs = (const ctm_read_slice_t*)sobj; \
        if (ctm_is_ptr(rs->backing)) { \
          const ctm_obj_t* bobj = ctm_as_ptr(rs->backing); \
          if (bobj->kind == CTM_OBJ_MUT_ARRAY && bobj->subkind == (SUBKIND)) { \
            uint64_t idx = ctm_small_fin_val(idx_val); \
            if (idx < (uint64_t)bobj->size) { \
              CTYPE elem; \
              memcpy(&elem, ctm_arr_raw_cdata((const ctm_array_t*)bobj) + (size_t)idx * sizeof(CTYPE), sizeof(CTYPE)); \
              return elem; \
            } \
          } \
        } \
      } \
    } \
    ctm_val_t bv = ctm_op_readSliceAt_slow(slice_val, idx_val); \
    CTYPE elem = UNBOX_FN(bv); \
    ctm_dec(bv); \
    return elem; \
  } \
  static inline CTYPE ctm_arrayAt_u_##TAG(ctm_val_t arr_val, ctm_val_t idx_val) { \
    if (ctm_is_ptr(arr_val) && ctm_is_small_fin(idx_val)) { \
      const ctm_obj_t* obj = ctm_as_ptr(arr_val); \
      if (obj->kind == CTM_OBJ_ARRAY && obj->subkind == (SUBKIND)) { \
        uint64_t idx = ctm_small_fin_val(idx_val); \
        if (idx < (uint64_t)obj->size) { \
          CTYPE elem; \
          memcpy(&elem, ctm_arr_raw_cdata((const ctm_array_t*)obj) + (size_t)idx * sizeof(CTYPE), sizeof(CTYPE)); \
          return elem; \
        } \
      } \
    } \
    ctm_val_t bv = ctm_op_arrayAt(arr_val, idx_val); \
    CTYPE elem = UNBOX_FN(bv); \
    ctm_dec(bv); \
    return elem; \
  }

CTM_DEFINE_PACKED_ARRAY_OPS(u8,  uint8_t,  CTM_ARR_U8,  ctm_box_u8,  ctm_unbox_u8)
CTM_DEFINE_PACKED_ARRAY_OPS(i8,  int8_t,   CTM_ARR_I8,  ctm_box_i8,  ctm_unbox_i8)
CTM_DEFINE_PACKED_ARRAY_OPS(u16, uint16_t, CTM_ARR_U16, ctm_box_u16, ctm_unbox_u16)
CTM_DEFINE_PACKED_ARRAY_OPS(i16, int16_t,  CTM_ARR_I16, ctm_box_i16, ctm_unbox_i16)
CTM_DEFINE_PACKED_ARRAY_OPS(u32, uint32_t, CTM_ARR_U32, ctm_box_u32, ctm_unbox_u32)
CTM_DEFINE_PACKED_ARRAY_OPS(i32, int32_t,  CTM_ARR_I32, ctm_box_i32, ctm_unbox_i32)
CTM_DEFINE_PACKED_ARRAY_OPS(u64, uint64_t, CTM_ARR_U64, ctm_box_u64, ctm_unbox_u64)
CTM_DEFINE_PACKED_ARRAY_OPS(i64, int64_t,  CTM_ARR_I64, ctm_box_i64, ctm_unbox_i64)
CTM_DEFINE_PACKED_ARRAY_OPS(f32, float,    CTM_ARR_F32, ctm_box_f32, ctm_unbox_f32)
CTM_DEFINE_PACKED_ARRAY_OPS(f64, double,   CTM_ARR_F64, ctm_box_f64, ctm_unbox_f64)
#undef CTM_DEFINE_PACKED_ARRAY_OPS

#ifdef __cplusplus
}
#endif

#endif /* CASTAM_RT_H */
