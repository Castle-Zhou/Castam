#define _POSIX_C_SOURCE 200809L

#include "castam_rt.h"

#include <assert.h>
#include <math.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

static void assert_str_eq(ctm_val_t str_val, const char* expected) {
  const ctm_string_t* s = ctm_as_string(str_val, "assert_str_eq");
  size_t elen = strlen(expected);
  if (s->byte_len != elen || (elen > 0 && memcmp(s->bytes, expected, elen) != 0)) {
    fprintf(stderr, "FAIL: expected \"%s\" (len %zu), got \"%.*s\" (len %u)\n",
            expected, elen, (int)s->byte_len, s->bytes, s->byte_len);
    exit(2);
  }
}

static void assert_str_bytes(ctm_val_t str_val, const char* expected, uint32_t elen) {
  const ctm_string_t* s = ctm_as_string(str_val, "assert_str_bytes");
  if (s->byte_len != elen || (elen > 0 && memcmp(s->bytes, expected, elen) != 0)) {
    fprintf(stderr, "FAIL: byte string mismatch (expected len %u, got len %u)\n",
            elen, s->byte_len);
    exit(2);
  }
}

static void test_tagging(void) {
  int64_t samples[] = {
    0, 1, -1, 42, -42, 1000000000LL, -1000000000LL,
    CTM_SMALL_INT_MIN, CTM_SMALL_INT_MAX,
    CTM_SMALL_INT_MIN + 1, CTM_SMALL_INT_MAX - 1
  };
  for (size_t i = 0; i < sizeof(samples) / sizeof(samples[0]); i++) {
    ctm_val_t v = ctm_make_small_int(samples[i]);
    assert(ctm_is_small_int(v));
    assert(!ctm_is_ptr(v));
    assert(ctm_small_int_val(v) == samples[i]);
  }

  uint64_t nat_samples[] = { 0, 1, 42, CTM_SMALL_NAT_MAX, CTM_SMALL_NAT_MAX - 1 };
  for (size_t i = 0; i < sizeof(nat_samples) / sizeof(nat_samples[0]); i++) {
    ctm_val_t v = ctm_make_small_nat(nat_samples[i]);
    assert(ctm_is_small_nat(v));
    assert(!ctm_is_ptr(v));
    assert(ctm_small_nat_val(v) == nat_samples[i]);
  }

  assert(!ctm_is_ptr(CTM_NULL_SLOT));
  assert(!ctm_is_ptr(CTM_UNIT));
  assert(ctm_is_bool(CTM_TRUE) && ctm_bool_val(CTM_TRUE));
  assert(ctm_is_bool(CTM_FALSE) && !ctm_bool_val(CTM_FALSE));
  assert(ctm_char_val(ctm_make_char(0x1F600U)) == 0x1F600U);
  assert(ctm_small_fin_val(ctm_make_small_fin(CTM_SMALL_FIN_MAX)) == CTM_SMALL_FIN_MAX);

  /* Fin >= 2^58 boxes in CTM_OBJ_BIGNAT with subkind = CTM_BIGNAT_FIN. */
  ctm_val_t big_fin = ctm_make_fin(CTM_SMALL_FIN_MAX + 1ULL);
  assert(ctm_is_ptr(big_fin));
  assert(ctm_as_ptr(big_fin)->kind == CTM_OBJ_BIGNAT);
  assert(ctm_as_ptr(big_fin)->subkind == CTM_BIGNAT_FIN);

  ctm_val_t fin_pred = ctm_fin_pred_owned(big_fin);
  assert(ctm_is_small_fin(fin_pred));
  assert(ctm_small_fin_val(fin_pred) == CTM_SMALL_FIN_MAX);

  ctm_val_t fin_succ = ctm_fin_succ_consume(fin_pred);
  assert(ctm_is_ptr(fin_succ));
  ctm_val_t as_int = ctm_op_finToInt(ctm_make_small_nat(1), fin_succ);
  assert(ctm_small_int_val(as_int) == (int64_t)(CTM_SMALL_FIN_MAX + 1ULL));
  ctm_dec(as_int);
  ctm_dec(fin_succ);
  ctm_dec(big_fin);
}

static void test_bigint_and_nat(void) {
  /* Boundary promotion and normalization around +/- 2^61. */
  ctm_val_t max_si = ctm_make_small_int(CTM_SMALL_INT_MAX);
  ctm_val_t min_si = ctm_make_small_int(CTM_SMALL_INT_MIN);
  ctm_val_t one = ctm_make_small_int(1);
  ctm_val_t neg_one = ctm_make_small_int(-1);

  ctm_val_t over = ctm_op_addInt(max_si, one);
  assert(ctm_is_ptr(over) && ctm_as_ptr(over)->kind == CTM_OBJ_BIGINT);
  ctm_val_t back_max = ctm_op_addInt(over, neg_one);
  assert(ctm_is_small_int(back_max) && ctm_small_int_val(back_max) == CTM_SMALL_INT_MAX);

  ctm_val_t under = ctm_op_addInt(min_si, neg_one);
  assert(ctm_is_ptr(under) && ctm_as_ptr(under)->kind == CTM_OBJ_BIGINT);
  ctm_val_t back_min = ctm_op_addInt(under, one);
  assert(ctm_is_small_int(back_min) && ctm_small_int_val(back_min) == CTM_SMALL_INT_MIN);

  ctm_val_t neg_min = ctm_op_negInt(min_si);
  assert(ctm_is_ptr(neg_min) && ctm_bool_val(ctm_op_eqInt(neg_min, over)));
  ctm_dec(over);
  ctm_dec(under);
  ctm_dec(neg_min);

  /* Multi-limb arithmetic and Knuth D division/modulo with sign rules. */
  ctm_val_t sa_s = ctm_string_from_cstr("-1234567890123456789012345678901234567890");
  ctm_val_t sb_s = ctm_string_from_cstr("98765432109876543210987654321");
  ctm_val_t pa = ctm_op_intParse(sa_s);
  ctm_val_t pb = ctm_op_intParse(sb_s);
  assert(ctm_ctor_matches(pa, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  assert(ctm_ctor_matches(pb, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_val_t a = ctm_ctor_slot(pa, 0);
  ctm_val_t b = ctm_ctor_slot(pb, 0);

  ctm_val_t q = ctm_op_divInt(a, b);
  ctm_val_t r = ctm_op_modInt(a, b);
  ctm_val_t qb = ctm_op_mulInt(q, b);
  ctm_val_t recon = ctm_op_addInt(qb, r);
  assert(ctm_bool_val(ctm_op_eqInt(recon, a)));
  /* Truncation toward 0: q < 0 and r <= 0 for a < 0, b > 0. */
  assert(ctm_bool_val(ctm_op_ltInt(q, ctm_make_small_int(0))));
  assert(ctm_bool_val(ctm_op_ltInt(r, ctm_make_small_int(0))));
  ctm_val_t q_str = ctm_op_showInt(q);
  assert_str_eq(q_str, "-12499999886");
  ctm_dec(q_str);
  ctm_dec(recon);
  ctm_dec(qb);
  ctm_dec(r);
  ctm_dec(q);
  ctm_dec(pa);
  ctm_dec(pb);
  ctm_dec(sa_s);
  ctm_dec(sb_s);

  /* Small div/mod truncation semantics. */
  assert(ctm_small_int_val(ctm_op_divInt(ctm_make_small_int(-7), ctm_make_small_int(2))) == -3);
  assert(ctm_small_int_val(ctm_op_modInt(ctm_make_small_int(-7), ctm_make_small_int(2))) == -1);
  assert(ctm_small_int_val(ctm_op_divInt(ctm_make_small_int(7), ctm_make_small_int(-2))) == -3);
  assert(ctm_small_int_val(ctm_op_modInt(ctm_make_small_int(7), ctm_make_small_int(-2))) == 1);

  /* Invalid intParse cases. */
  const char* bad_ints[] = { "", "+", "-", " 1", "1 ", "12a", "1.0" };
  for (size_t i = 0; i < sizeof(bad_ints) / sizeof(bad_ints[0]); i++) {
    ctm_val_t bs = ctm_string_from_cstr(bad_ints[i]);
    ctm_val_t res = ctm_op_intParse(bs);
    assert(ctm_ctor_matches(res, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
    ctm_dec(res);
    ctm_dec(bs);
  }

  /* Nat overflow across 2^62 boundary and succ_consume / pred_owned. */
  ctm_val_t max_nat = ctm_make_small_nat(CTM_SMALL_NAT_MAX);
  ctm_val_t big_nat = ctm_nat_succ_consume(max_nat);
  assert(ctm_is_ptr(big_nat) && ctm_as_ptr(big_nat)->kind == CTM_OBJ_BIGNAT);
  assert(ctm_as_ptr(big_nat)->subkind == CTM_BIGNAT_NAT);
  ctm_val_t pred_nat = ctm_nat_pred_owned(big_nat);
  assert(ctm_is_small_nat(pred_nat) && ctm_small_nat_val(pred_nat) == CTM_SMALL_NAT_MAX);
  ctm_val_t big_nat2 = ctm_nat_succ_consume(big_nat); /* consumes big_nat! */
  ctm_val_t diff = ctm_op_natSub(big_nat2, pred_nat);
  assert(ctm_small_nat_val(diff) == 2ULL);
  assert(ctm_bool_val(ctm_op_isOdd(big_nat2)));
  ctm_val_t half_val = ctm_op_half(big_nat2);
  assert(ctm_small_nat_val(half_val) == (UINT64_C(1) << 61));
  ctm_dec(big_nat2);

  /* decPositive, intMeasure, integerToFin, pred. */
  ctm_val_t yes = ctm_op_decPositive(ctm_make_small_int(5));
  ctm_val_t no = ctm_op_decPositive(ctm_make_small_int(0));
  assert(ctm_ctor_matches(yes, CTM_TAG_KIND_INT, 1, NULL, "Yes", NULL));
  assert(ctm_ctor_matches(no, CTM_TAG_KIND_INT, 0, NULL, "No", NULL));
  ctm_dec(yes);
  ctm_dec(no);
  assert(ctm_small_nat_val(ctm_op_intMeasure(ctm_make_small_int(-5))) == 0ULL);
  assert(ctm_small_nat_val(ctm_op_intMeasure(ctm_make_small_int(9))) == 9ULL);
  assert(ctm_op_intMeasureStep(ctm_make_small_int(9)) == CTM_UNIT);
  ctm_val_t p0 = ctm_op_pred(ctm_make_small_nat(0));
  assert(ctm_ctor_matches(p0, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_dec(p0);
  ctm_val_t p1 = ctm_op_pred(ctm_make_small_nat(5));
  assert(ctm_ctor_matches(p1, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  assert(ctm_small_nat_val(ctm_ctor_slot(p1, 0)) == 4ULL);
  ctm_dec(p1);
  ctm_val_t itf = ctm_op_integerToFin(ctm_make_small_int(3), ctm_make_small_nat(5));
  assert(ctm_ctor_matches(itf, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  assert(ctm_small_fin_val(ctm_ctor_slot(itf, 0)) == 3ULL);
  ctm_dec(itf);
}

static void test_fixed_width(void) {
  assert(ctm_small_int_val(ctm_op_addInt8(ctm_make_small_int(127), ctm_make_small_int(1))) == -128);
  assert(ctm_small_int_val(ctm_op_divInt8(ctm_make_small_int(-128), ctm_make_small_int(-1))) == -128);
  assert(ctm_small_int_val(ctm_op_modInt8(ctm_make_small_int(-128), ctm_make_small_int(-1))) == 0);
  assert(ctm_small_int_val(ctm_op_negInt8(ctm_make_small_int(-128))) == -128);
  assert(ctm_small_int_val(ctm_op_intToInt8(ctm_make_small_int(255))) == -1);
  assert(ctm_small_int_val(ctm_op_intToUInt8(ctm_make_small_int(-1))) == 255);

  ctm_val_t i64_min = ctm_int_from_i64(INT64_MIN);
  ctm_val_t i64_div = ctm_op_divInt64(i64_min, ctm_make_small_int(-1));
  ctm_val_t i64_mod = ctm_op_modInt64(i64_min, ctm_make_small_int(-1));
  assert(ctm_bool_val(ctm_op_eqInt(i64_div, i64_min)));
  assert(ctm_small_int_val(i64_mod) == 0);
  ctm_dec(i64_div);
  ctm_dec(i64_mod);
  ctm_dec(i64_min);

  ctm_val_t u64_max = ctm_op_negUInt64(ctm_make_small_int(1));
  assert(ctm_is_ptr(u64_max));
  ctm_val_t u64_str = ctm_op_showUInt64(u64_max);
  assert_str_eq(u64_str, "18446744073709551615");
  ctm_val_t u64_wrap = ctm_op_addUInt64(u64_max, ctm_make_small_int(1));
  assert(ctm_small_int_val(u64_wrap) == 0);
  ctm_dec(u64_str);
  ctm_dec(u64_max);
}

static void test_bits_and_fin(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* Narrow UInt8 / Int8 bit edges */
  assert(ctm_small_int_val(ctm_op_bitAndUInt8(ctm_make_small_int(0xF0), ctm_make_small_int(0xAA))) == 0xA0);
  assert(ctm_small_int_val(ctm_op_bitOrUInt8(ctm_make_small_int(0xF0), ctm_make_small_int(0x0F))) == 0xFF);
  assert(ctm_small_int_val(ctm_op_bitXorUInt8(ctm_make_small_int(0xF0), ctm_make_small_int(0xAA))) == 0x5A);
  assert(ctm_small_int_val(ctm_op_bitNotUInt8(ctm_make_small_int(0))) == 0xFF);
  assert(ctm_small_int_val(ctm_op_shlUInt8(ctm_make_small_int(1), ctm_make_small_int(7))) == 128);
  assert(ctm_small_int_val(ctm_op_shlUInt8(ctm_make_small_int(1), ctm_make_small_int(8))) == 0);
  assert(ctm_small_int_val(ctm_op_shlUInt8(ctm_make_small_int(255), ctm_make_small_int(100))) == 0);
  assert(ctm_small_int_val(ctm_op_shrUInt8(ctm_make_small_int(128), ctm_make_small_int(7))) == 1);
  assert(ctm_small_int_val(ctm_op_shrUInt8(ctm_make_small_int(255), ctm_make_small_int(8))) == 0);
  assert(ctm_small_int_val(ctm_op_rotlUInt8(ctm_make_small_int(0x81), ctm_make_small_int(1))) == 3);
  assert(ctm_small_int_val(ctm_op_rotlUInt8(ctm_make_small_int(0x81), ctm_make_small_int(8))) == 0x81);
  assert(ctm_small_int_val(ctm_op_rotrUInt8(ctm_make_small_int(0x81), ctm_make_small_int(1))) == 0xC0);
  assert(ctm_small_int_val(ctm_op_popcountUInt8(ctm_make_small_int(0xFF))) == 8);
  assert(ctm_small_int_val(ctm_op_clzUInt8(ctm_make_small_int(0))) == 8);
  assert(ctm_small_int_val(ctm_op_clzUInt8(ctm_make_small_int(1))) == 7);
  assert(ctm_small_int_val(ctm_op_ctzUInt8(ctm_make_small_int(0))) == 8);
  assert(ctm_small_int_val(ctm_op_ctzUInt8(ctm_make_small_int(0x80))) == 7);

  /* Signed Int8 logical shr vs arithmetic sar */
  assert(ctm_small_int_val(ctm_op_bitNotInt8(ctm_make_small_int(0))) == -1);
  assert(ctm_small_int_val(ctm_op_shrInt8(ctm_make_small_int(-1), ctm_make_small_int(1))) == 127);
  assert(ctm_small_int_val(ctm_op_shrInt8(ctm_make_small_int(-1), ctm_make_small_int(8))) == 0);
  assert(ctm_small_int_val(ctm_op_sarInt8(ctm_make_small_int(-128), ctm_make_small_int(0))) == -128);
  assert(ctm_small_int_val(ctm_op_sarInt8(ctm_make_small_int(-128), ctm_make_small_int(1))) == -64);
  assert(ctm_small_int_val(ctm_op_sarInt8(ctm_make_small_int(-128), ctm_make_small_int(7))) == -1);
  assert(ctm_small_int_val(ctm_op_sarInt8(ctm_make_small_int(-128), ctm_make_small_int(8))) == -1);
  assert(ctm_small_int_val(ctm_op_sarInt8(ctm_make_small_int(-128), ctm_make_small_int(100))) == -1);
  assert(ctm_small_int_val(ctm_op_sarInt8(ctm_make_small_int(-3), ctm_make_small_int(1))) == -2);
  assert(ctm_small_int_val(ctm_op_sarInt8(ctm_make_small_int(127), ctm_make_small_int(8))) == 0);
  assert(ctm_small_int_val(ctm_op_popcountInt8(ctm_make_small_int(-1))) == 8);
  assert(ctm_small_int_val(ctm_op_clzInt8(ctm_make_small_int(0))) == 8);
  assert(ctm_small_int_val(ctm_op_clzInt8(ctm_make_small_int(-1))) == 0);
  assert(ctm_small_int_val(ctm_op_ctzInt8(ctm_make_small_int(0))) == 8);
  assert(ctm_small_int_val(ctm_op_ctzInt8(ctm_make_small_int(-128))) == 7);

  /* 16 / 32 / 64 bit edges including boxed BigInt values */
  assert(ctm_small_int_val(ctm_op_clzInt16(ctm_make_small_int(0))) == 16);
  assert(ctm_small_int_val(ctm_op_ctzUInt16(ctm_make_small_int(0))) == 16);
  assert(ctm_small_int_val(ctm_op_sarInt16(ctm_make_small_int(-32768), ctm_make_small_int(16))) == -1);
  assert(ctm_small_int_val(ctm_op_clzInt32(ctm_make_small_int(0))) == 32);
  assert(ctm_small_int_val(ctm_op_ctzUInt32(ctm_make_small_int(0))) == 32);
  assert(ctm_small_int_val(ctm_op_sarInt32(ctm_int_from_i64(INT32_MIN), ctm_make_small_int(32))) == -1);

  ctm_val_t u64_max = ctm_op_bitNotUInt64(ctm_make_small_int(0));
  ctm_val_t u64_msb = ctm_op_shlUInt64(ctm_make_small_int(1), ctm_make_small_int(63));
  assert(ctm_small_int_val(ctm_op_popcountUInt64(u64_max)) == 64);
  assert(ctm_small_int_val(ctm_op_clzUInt64(ctm_make_small_int(0))) == 64);
  assert(ctm_small_int_val(ctm_op_ctzUInt64(ctm_make_small_int(0))) == 64);
  assert(ctm_small_int_val(ctm_op_clzUInt64(u64_msb)) == 0);
  assert(ctm_small_int_val(ctm_op_ctzUInt64(u64_msb)) == 63);
  assert(ctm_small_int_val(ctm_op_shlUInt64(u64_max, ctm_make_small_int(64))) == 0);
  assert(ctm_small_int_val(ctm_op_shrUInt64(u64_max, ctm_make_small_int(64))) == 0);
  ctm_val_t u64_rot1 = ctm_op_rotlUInt64(u64_msb, ctm_make_small_int(1));
  assert(ctm_small_int_val(u64_rot1) == 1);
  ctm_val_t u64_rotr1 = ctm_op_rotrUInt64(ctm_make_small_int(1), ctm_make_small_int(1));
  assert(ctm_bool_val(ctm_op_eqUInt64(u64_rotr1, u64_msb)));

  ctm_val_t i64_min = ctm_int_from_i64(INT64_MIN);
  ctm_val_t i64_sar1 = ctm_op_sarInt64(i64_min, ctm_make_small_int(1));
  assert(ctm_small_int_val(ctm_op_sarInt64(i64_min, ctm_make_small_int(63))) == -1);
  assert(ctm_small_int_val(ctm_op_sarInt64(i64_min, ctm_make_small_int(64))) == -1);
  assert(ctm_small_int_val(ctm_op_sarInt64(ctm_make_small_int(42), ctm_make_small_int(64))) == 0);
  ctm_val_t i64_shr1 = ctm_op_shrInt64(ctm_make_small_int(-1), ctm_make_small_int(1));
  ctm_val_t i64_max = ctm_int_from_i64(INT64_MAX);
  assert(ctm_bool_val(ctm_op_eqInt64(i64_shr1, i64_max)));
  assert(ctm_small_int_val(ctm_op_popcountInt64(ctm_make_small_int(-1))) == 64);

  /* uint64ToFin & natToFin (in-bounds, out-of-bounds, BigFin >= 2^58, BigNat >= 2^64) */
  ctm_val_t u2f_ok = ctm_op_uint64ToFin(ctm_make_small_int(3), ctm_make_small_nat(5));
  assert(ctm_ctor_matches(u2f_ok, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  assert(ctm_small_fin_val(ctm_ctor_slot(u2f_ok, 0)) == 3ULL);
  ctm_val_t u2f_oob = ctm_op_uint64ToFin(ctm_make_small_int(5), ctm_make_small_nat(5));
  assert(ctm_ctor_matches(u2f_oob, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_val_t u2f_max_small = ctm_op_uint64ToFin(u64_max, ctm_make_small_nat(5));
  assert(ctm_ctor_matches(u2f_max_small, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));

  ctm_val_t nat_2_62 = ctm_nat_succ_consume(ctm_make_small_nat(CTM_SMALL_NAT_MAX));
  ctm_val_t nat_2_63 = ctm_op_plus(nat_2_62, nat_2_62);
  ctm_val_t nat_2_64 = ctm_op_plus(nat_2_63, nat_2_63);
  ctm_val_t nat_2_65 = ctm_op_plus(nat_2_64, nat_2_64);
  ctm_val_t u2f_big = ctm_op_uint64ToFin(u64_max, nat_2_65);
  assert(ctm_ctor_matches(u2f_big, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_val_t big_fin_int = ctm_op_finToInt(nat_2_65, ctm_ctor_slot(u2f_big, 0));
  assert(ctm_bool_val(ctm_op_eqInt(big_fin_int, u64_max)));

  ctm_val_t n2f_ok = ctm_op_natToFin(ctm_make_small_nat(4), ctm_make_small_nat(5));
  assert(ctm_ctor_matches(n2f_ok, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  assert(ctm_small_fin_val(ctm_ctor_slot(n2f_ok, 0)) == 4ULL);
  ctm_val_t n2f_oob = ctm_op_natToFin(ctm_make_small_nat(5), ctm_make_small_nat(5));
  assert(ctm_ctor_matches(n2f_oob, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_val_t n2f_big = ctm_op_natToFin(nat_2_64, nat_2_65);
  assert(ctm_ctor_matches(n2f_big, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_val_t n2f_big_oob = ctm_op_natToFin(nat_2_65, nat_2_64);
  assert(ctm_ctor_matches(n2f_big_oob, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));

  /* prefetchArray on a 2-element Array */
  ctm_val_t vnil = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Nil", NULL, 0, NULL);
  ctm_val_t p1[2] = { ctm_make_small_int(20), vnil };
  ctm_val_t v1 = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Cons", NULL, 2, p1);
  ctm_val_t p0[2] = { ctm_make_small_int(10), v1 };
  ctm_val_t vect = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Cons", NULL, 2, p0);
  ctm_val_t arr = ctm_op_arrayFromVect(vect);
  assert(ctm_op_prefetchArray(arr, ctm_make_small_fin(1)) == CTM_UNIT);
  assert(ctm_op_prefetchArray(arr, ctm_make_small_fin(99)) == CTM_UNIT);

  ctm_dec(arr);
  ctm_dec(vect);
  ctm_dec(n2f_big_oob);
  ctm_dec(n2f_big);
  ctm_dec(n2f_oob);
  ctm_dec(n2f_ok);
  ctm_dec(big_fin_int);
  ctm_dec(u2f_big);
  ctm_dec(nat_2_65);
  ctm_dec(nat_2_64);
  ctm_dec(nat_2_63);
  ctm_dec(nat_2_62);
  ctm_dec(u2f_max_small);
  ctm_dec(u2f_oob);
  ctm_dec(u2f_ok);
  ctm_dec(i64_max);
  ctm_dec(i64_shr1);
  ctm_dec(i64_sar1);
  ctm_dec(i64_min);
  ctm_dec(u64_rotr1);
  ctm_dec(u64_rot1);
  ctm_dec(u64_msb);
  ctm_dec(u64_max);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

static void test_float_and_exact_rational(void) {
  struct { double x; const char* expected; } f64_cases[] = {
    { 0.0, "0.0" },
    { -0.0, "-0.0" },
    { 1.0, "1.0" },
    { 4.0, "4.0" },
    { -4.0, "-4.0" },
    { 0.1, "0.1" },
    { 0.5, "0.5" },
    { 1e-10, "0.0000000001" },
    { 1e20, "100000000000000000000.0" },
    { 3.141592653589793, "3.141592653589793" },
    { 1.0 / 0.0, "Infinity" },
    { -1.0 / 0.0, "-Infinity" },
    { 0.0 / 0.0, "NaN" }
  };
  for (size_t i = 0; i < sizeof(f64_cases) / sizeof(f64_cases[0]); i++) {
    ctm_val_t fv = ctm_make_float(f64_cases[i].x);
    ctm_val_t sv = ctm_op_showFloat(fv);
    assert_str_eq(sv, f64_cases[i].expected);
    ctm_dec(sv);
    ctm_dec(fv);
  }

  /* Float32 shortest round-trip including extreme subnormal and max. */
  struct { float x; const char* expected; } f32_cases[] = {
    { 3.1415927f, "3.1415927" },
    { 1.0f / 3.0f, "0.33333334" },
    { 1.4012985e-45f, "0.000000000000000000000000000000000000000000001" },
    { 3.4028235e38f, "340282350000000000000000000000000000000.0" }
  };
  for (size_t i = 0; i < sizeof(f32_cases) / sizeof(f32_cases[0]); i++) {
    ctm_val_t f32 = ctm_make_float32(f32_cases[i].x);
    ctm_val_t f32s = ctm_op_showFloat32(f32);
    assert_str_eq(f32s, f32_cases[i].expected);
    ctm_dec(f32s);
    ctm_dec(f32);
  }

  /* Extreme binary64 values: min subnormal, max subnormal, min normal, max finite. */
  ctm_val_t d_min_sub = ctm_make_float(5.0e-324);
  ctm_val_t s_min_sub = ctm_op_showFloat(d_min_sub);
  assert(ctm_as_string(s_min_sub, "test")->byte_len == 326U);
  assert(ctm_as_string(s_min_sub, "test")->bytes[325] == '5');
  ctm_dec(s_min_sub);
  ctm_dec(d_min_sub);

  ctm_val_t d_min_norm = ctm_make_float(2.2250738585072014e-308);
  ctm_val_t s_min_norm = ctm_op_showFloat(d_min_norm);
  assert(ctm_as_string(s_min_norm, "test")->byte_len == 326U);
  assert(memcmp(ctm_as_string(s_min_norm, "test")->bytes + 309, "22250738585072014", 17) == 0);
  ctm_dec(s_min_norm);
  ctm_dec(d_min_norm);

  ctm_val_t d_max_sub = ctm_make_float(2.225073858507201e-308);
  ctm_val_t s_max_sub = ctm_op_showFloat(d_max_sub);
  assert(ctm_as_string(s_max_sub, "test")->byte_len == 325U);
  assert(memcmp(ctm_as_string(s_max_sub, "test")->bytes + 309, "2225073858507201", 16) == 0);
  ctm_dec(s_max_sub);
  ctm_dec(d_max_sub);

  ctm_val_t d_max = ctm_make_float(1.7976931348623157e308);
  ctm_val_t s_max = ctm_op_showFloat(d_max);
  assert(ctm_as_string(s_max, "test")->byte_len == 311U);
  assert(memcmp(ctm_as_string(s_max, "test")->bytes, "17976931348623157", 17) == 0);
  assert(memcmp(ctm_as_string(s_max, "test")->bytes + 309, ".0", 2) == 0);
  ctm_dec(s_max);
  ctm_dec(d_max);

  /* formatFloatFixed banker's rounding and negative zero. */
  ctm_val_t fx1 = ctm_make_float(2.5);
  ctm_val_t fx2 = ctm_make_float(3.5);
  ctm_val_t fx3 = ctm_make_float(-0.0);
  ctm_val_t fx4 = ctm_make_float(0.125);
  ctm_val_t fx5 = ctm_make_float(0.375);
  ctm_val_t s1 = ctm_op_formatFloatFixed(fx1, ctm_make_small_nat(0));
  ctm_val_t s2 = ctm_op_formatFloatFixed(fx2, ctm_make_small_nat(0));
  ctm_val_t s3 = ctm_op_formatFloatFixed(fx3, ctm_make_small_nat(2));
  ctm_val_t s4 = ctm_op_formatFloatFixed(fx4, ctm_make_small_nat(2));
  ctm_val_t s5 = ctm_op_formatFloatFixed(fx5, ctm_make_small_nat(2));
  assert_str_eq(s1, "2");
  assert_str_eq(s2, "4");
  assert_str_eq(s3, "-0.00");
  assert_str_eq(s4, "0.12");
  assert_str_eq(s5, "0.38");
  ctm_dec(s1); ctm_dec(s2); ctm_dec(s3); ctm_dec(s4); ctm_dec(s5);
  ctm_dec(fx1); ctm_dec(fx2); ctm_dec(fx3); ctm_dec(fx4); ctm_dec(fx5);

  /* parseFloat valid & edge cases. */
  ctm_val_t ps1 = ctm_string_from_cstr("-0.0");
  ctm_val_t pr1 = ctm_op_floatParse(ps1);
  assert(ctm_ctor_matches(pr1, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  double v1 = ctm_float_val(ctm_ctor_slot(pr1, 0));
  assert(v1 == 0.0 && signbit(v1) != 0);
  ctm_dec(pr1);
  ctm_dec(ps1);

  ctm_val_t ps2 = ctm_string_from_cstr("5e-324");
  ctm_val_t pr2 = ctm_op_floatParse(ps2);
  assert(ctm_ctor_matches(pr2, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_val_t b2 = ctm_op_floatToBits(ctm_ctor_slot(pr2, 0));
  assert(ctm_small_int_val(b2) == 1);
  ctm_dec(b2);
  ctm_dec(pr2);
  ctm_dec(ps2);

  const char* bad_floats[] = { "", ".", "+", "-", "NaN", "Infinity", "-Infinity", "0x1p0", " 1.0", "1.0 ", "1e", "1e309" };
  for (size_t i = 0; i < sizeof(bad_floats) / sizeof(bad_floats[0]); i++) {
    ctm_val_t bs = ctm_string_from_cstr(bad_floats[i]);
    ctm_val_t br = ctm_op_floatParse(bs);
    assert(ctm_ctor_matches(br, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
    ctm_dec(br);
    ctm_dec(bs);
  }

  /* floatFloor / floatCeil / floatRound including huge float -> BigInt. */
  ctm_val_t f_neg = ctm_make_float(-2.5);
  ctm_val_t f_neg3 = ctm_make_float(-3.5);
  ctm_val_t r_fl = ctm_op_floatFloor(f_neg);
  ctm_val_t r_ce = ctm_op_floatCeil(f_neg);
  ctm_val_t r_rn = ctm_op_floatRound(f_neg);
  ctm_val_t r_rn3 = ctm_op_floatRound(f_neg3);
  assert(ctm_small_int_val(r_fl) == -3);
  assert(ctm_small_int_val(r_ce) == -2);
  assert(ctm_small_int_val(r_rn) == -2);
  assert(ctm_small_int_val(r_rn3) == -4);
  ctm_dec(f_neg);
  ctm_dec(f_neg3);

  ctm_val_t f_huge = ctm_make_float(1e30);
  ctm_val_t big_from_f = ctm_op_floatRound(f_huge);
  assert(ctm_is_ptr(big_from_f));
  ctm_val_t back_f = ctm_op_floatFromInt(big_from_f);
  assert(ctm_float_val(back_f) == 1e30);
  ctm_dec(back_f);
  ctm_dec(big_from_f);
  ctm_dec(f_huge);

  /* floatToBits / bitsToFloat round-trip on -0.0. */
  ctm_val_t nz = ctm_make_float(-0.0);
  ctm_val_t nz_bits = ctm_op_floatToBits(nz);
  assert(ctm_is_ptr(nz_bits)); /* 2^63 > SmallIntMax */
  ctm_val_t nz_back = ctm_op_bitsToFloat(nz_bits);
  assert(ctm_float_val(nz_back) == 0.0 && signbit(ctm_float_val(nz_back)) != 0);
  ctm_dec(nz_back);
  ctm_dec(nz_bits);
  ctm_dec(nz);
}

static void test_strings_and_chars(void) {
  /* Embedded NUL bytes and explicit byte_len. */
  const char nul_bytes[5] = { 'a', '\0', 'b', '\0', 'c' };
  ctm_val_t ns = ctm_string_from_bytes(nul_bytes, 5);
  assert(ctm_small_nat_val(ctm_op_stringLength(ns)) == 5ULL);
  ctm_val_t fmt_ns = ctm_format_value(ns);
  assert_str_eq(fmt_ns, "\"a\\0b\\0c\"");
  ctm_dec(fmt_ns);

  const char nul_sep_b[1] = { '\0' };
  ctm_val_t nul_sep = ctm_string_from_bytes(nul_sep_b, 1);
  assert(ctm_bool_val(ctm_op_stringContains(ns, nul_sep)));
  ctm_val_t parts = ctm_op_stringSplit(ns, nul_sep);
  ctm_val_t joined = ctm_op_stringJoin(parts, nul_sep);
  assert(ctm_bool_val(ctm_op_eqString(ns, joined)));
  ctm_dec(joined);
  ctm_dec(parts);
  ctm_dec(nul_sep);
  ctm_dec(ns);

  /* Long UTF-8 string (> 4095 bytes). */
  size_t reps = 1500; /* 1500 * 4 = 6000 bytes, 1500 code points */
  char* big_utf8 = (char*)malloc(reps * 4U);
  assert(big_utf8 != NULL);
  for (size_t i = 0; i < reps; i++) {
    big_utf8[i * 4U + 0] = (char)0xF0;
    big_utf8[i * 4U + 1] = (char)0x9F;
    big_utf8[i * 4U + 2] = (char)0x9A;
    big_utf8[i * 4U + 3] = (char)0x80;
  }
  ctm_val_t lu = ctm_string_from_bytes(big_utf8, (uint32_t)(reps * 4U));
  free(big_utf8);
  assert(ctm_small_nat_val(ctm_op_stringLength(lu)) == reps);
  ctm_val_t ch = ctm_op_stringCharAt(lu, ctm_make_small_nat(1499));
  assert(ctm_ctor_matches(ch, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  assert(ctm_char_val(ctm_ctor_slot(ch, 0)) == 0x1F680U);
  ctm_dec(ch);
  ctm_val_t sub = ctm_op_stringSubstring(lu, ctm_make_small_nat(10), ctm_make_small_nat(2));
  assert(ctm_small_nat_val(ctm_op_stringLength(sub)) == 2ULL);
  ctm_val_t chars = ctm_op_stringToChars(sub);
  ctm_val_t round = ctm_op_stringFromChars(chars);
  assert(ctm_bool_val(ctm_op_eqString(sub, round)));
  ctm_dec(round);
  ctm_dec(chars);
  ctm_dec(sub);
  ctm_dec(lu);

  /* lines (no CR strip), words, split with empty sep, trim, upper/lower. */
  ctm_val_t lsrc = ctm_string_from_cstr("a\r\nb\n");
  ctm_val_t lines = ctm_op_stringLines(lsrc);
  ctm_val_t lfmt = ctm_format_value(lines);
  assert_str_eq(lfmt, "[\"a\\r\", \"b\", \"\"]");
  ctm_dec(lfmt);
  ctm_dec(lines);
  ctm_dec(lsrc);

  ctm_val_t wsrc = ctm_string_from_cstr(" \t foo \r\n bar \n ");
  ctm_val_t words = ctm_op_stringWords(wsrc);
  ctm_val_t wfmt = ctm_format_value(words);
  assert_str_eq(wfmt, "[\"foo\", \"bar\"]");
  ctm_dec(wfmt);
  ctm_dec(words);
  ctm_val_t trimmed = ctm_op_stringTrim(wsrc);
  assert_str_eq(trimmed, "foo \r\n bar");
  ctm_dec(trimmed);
  ctm_dec(wsrc);

  ctm_val_t esrc = ctm_string_from_cstr("a\xE4\xB8\xAD");
  ctm_val_t empty = ctm_string_from_cstr("");
  ctm_val_t esplit = ctm_op_stringSplit(esrc, empty);
  ctm_val_t efmt = ctm_format_value(esplit);
  assert_str_eq(efmt, "[\"a\", \"\xE4\xB8\xAD\"]");
  ctm_dec(efmt);
  ctm_dec(esplit);
  ctm_dec(empty);
  ctm_dec(esrc);

  /* Chars */
  assert(ctm_bool_val(ctm_op_charIsSpace(ctm_make_char('\t'))));
  assert(!ctm_bool_val(ctm_op_charIsSpace(ctm_make_char('\v'))));
  ctm_val_t cf_bad = ctm_op_charFromInt(ctm_make_small_int(0xD800));
  assert(ctm_ctor_matches(cf_bad, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_dec(cf_bad);
}

static void test_seed(void) {
  /* Negative seedFromInt (-1 == 0xFFFFFFFFFFFFFFFF mod 2^64). */
  ctm_val_t s1 = ctm_op_seedFromInt(ctm_make_small_int(-1));
  ctm_val_t r1 = ctm_op_seedNext(s1);
  ctm_val_t val1 = ctm_proj(r1, 0);
  /* Compute expected SplitMix64(-1):
     state = 0xFFFFFFFFFFFFFFFF + 0x9E3779B97F4A7C15 = 0x9E3779B97F4A7C14 */
  uint64_t st = UINT64_C(0xFFFFFFFFFFFFFFFF) + UINT64_C(0x9E3779B97F4A7C15);
  uint64_t z = (st ^ (st >> 30)) * UINT64_C(0xBF58476D1CE4E5B9);
  z = (z ^ (z >> 27)) * UINT64_C(0x94D049BB133111EB);
  uint64_t expected = z ^ (z >> 31);
  /* Verify high-bit SplitMix64 output boxes into CTM_OBJ_BIGINT when > SmallIntMax. */
  assert(expected > (uint64_t)CTM_SMALL_INT_MAX);
  assert(ctm_is_ptr(val1) && ctm_as_ptr(val1)->kind == CTM_OBJ_BIGINT);
  ctm_val_t exp_v = ctm_int_from_u64(expected);
  assert(ctm_bool_val(ctm_op_eqInt(val1, exp_v)));

  /* Negative BigInt -(2^64 + 1) must yield identical mod 2^64 seed state as -1. */
  ctm_val_t neg_big_s = ctm_string_from_cstr("-18446744073709551617");
  ctm_val_t neg_big_p = ctm_op_intParse(neg_big_s);
  ctm_val_t s2 = ctm_op_seedFromInt(ctm_ctor_slot(neg_big_p, 0));
  ctm_val_t r2 = ctm_op_seedNext(s2);
  assert(ctm_bool_val(ctm_op_eqInt(ctm_proj(r2, 0), exp_v)));
  ctm_dec(r2);
  ctm_dec(s2);
  ctm_dec(neg_big_p);
  ctm_dec(neg_big_s);
  ctm_dec(exp_v);
  ctm_dec(r1);
  ctm_dec(s1);
}

static void test_rc_and_reuse(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* Ctor reset/reuse hit (same pointer). */
  ctm_val_t child = ctm_string_from_cstr("hello");
  ctm_val_t c1 = ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Box", NULL, 1, &child);
  ctm_val_t slot = ctm_reset_ctor(c1, 1);
  assert(slot == c1);
  ctm_val_t child2 = ctm_string_from_cstr("world");
  ctm_val_t c2 = ctm_reuse_ctor(slot, CTM_TAG_KIND_INT, 1, NULL, "Box", NULL, 1, &child2);
  assert(c2 == c1);
  assert_str_eq(ctm_ctor_slot(c2, 0), "world");

  /* Reset miss when rc == 2. */
  ctm_inc(c2, 1);
  ctm_val_t miss_slot = ctm_reset_ctor(c2, 1);
  assert(miss_slot == CTM_NULL_SLOT);
  ctm_val_t child3 = ctm_string_from_cstr("fresh");
  ctm_val_t c3 = ctm_reuse_ctor(miss_slot, CTM_TAG_KIND_INT, 1, NULL, "Box", NULL, 1, &child3);
  assert(c3 != c2);
  ctm_dec(c2);
  ctm_dec(c3);

  /* Unconsumed reset slot token freed cleanly via ctm_dec. */
  ctm_val_t r_ch = ctm_string_from_cstr("rec");
  ctm_val_t rec = ctm_alloc_record(1, &r_ch);
  ctm_val_t rslot = ctm_reset_record(rec, 1);
  assert(rslot == rec);
  ctm_dec(rslot);

  /* Shared atomic RC path. */
  ctm_val_t sh_s = ctm_string_from_cstr("shared");
  ctm_val_t sh_r = ctm_alloc_record(1, &sh_s);
  ctm_mark_shared(sh_r);
  ctm_inc(sh_r, 3);
  ctm_dec(sh_r);
  ctm_dec(sh_r);
  ctm_dec(sh_r);
  ctm_dec(sh_r);

  /* Deep list (100,000 nodes) iterative free without stack overflow. */
  ctm_val_t list = ctm_make_nil();
  for (int i = 0; i < 100000; i++) {
    list = ctm_make_cons(ctm_make_small_int(i), list);
  }
  ctm_dec(list);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

/* Closure and trampoline test targets */

static ctm_val_t add3_apply(const ctm_val_t* argv) {
  int64_t a = ctm_small_int_val(argv[0]);
  int64_t b = ctm_small_int_val(argv[1]);
  int64_t c = ctm_small_int_val(argv[2]);
  return ctm_make_small_int(a + b + c);
}

static ctm_val_t make_adder_apply(const ctm_val_t* argv) {
  ctm_val_t x = argv[0];
  /* Capture x (Owned) into returned 2-arity closure (takes 1 more arg). */
  return ctm_alloc_closure(add3_apply, 3, 1, &x);
}

static ctm_val_t mutual_odd_apply(const ctm_val_t* argv);

static ctm_val_t mutual_even_apply(const ctm_val_t* argv) {
  int64_t n = ctm_small_int_val(argv[0]);
  if (n == 0) {
    return CTM_TRUE;
  }
  ctm_val_t next = ctm_make_small_int(n - 1);
  if (ctm_tail_budget > 0) {
    ctm_tail_budget--;
    return mutual_odd_apply(&next);
  }
  return ctm_bounce_v(mutual_odd_apply, 1, &next);
}

static ctm_val_t mutual_odd_apply(const ctm_val_t* argv) {
  int64_t n = ctm_small_int_val(argv[0]);
  if (n == 0) {
    return CTM_FALSE;
  }
  ctm_val_t next = ctm_make_small_int(n - 1);
  if (ctm_tail_budget > 0) {
    ctm_tail_budget--;
    return mutual_even_apply(&next);
  }
  return ctm_bounce_v(mutual_even_apply, 1, &next);
}

static ctm_val_t sum70_apply(const ctm_val_t* argv) {
  int64_t acc = 0;
  for (int i = 0; i < 70; i++) {
    acc += ctm_small_int_val(argv[i]);
  }
  return ctm_make_small_int(acc);
}

static ctm_val_t indirect_countdown_apply(const ctm_val_t* argv) {
  int64_t n = ctm_small_int_val(argv[0]);
  int64_t acc = ctm_small_int_val(argv[1]);
  if (n <= 0) {
    return ctm_make_small_int(acc);
  }
  ctm_val_t next_cl = ctm_alloc_closure(indirect_countdown_apply, 2, 0, NULL);
  ctm_val_t args[2] = { ctm_make_small_int(n - 1), ctm_make_small_int(acc + n) };
  return ctm_tail_call_indirect(next_cl, 2, args);
}

static ctm_val_t nested_resolve_apply(const ctm_val_t* argv) {
  int64_t n = ctm_small_int_val(argv[0]);
  ctm_val_t inner_arg = ctm_make_small_int(200);
  ctm_val_t inner = ctm_resolve(ctm_bounce_v(mutual_even_apply, 1, &inner_arg));
  assert(inner == CTM_TRUE);
  return ctm_make_small_int(n + 1);
}

static int global_init_calls = 0;
static ctm_val_t test_global_init(void) {
  global_init_calls++;
  ctm_val_t s = ctm_string_from_cstr("immortal-global");
  return ctm_alloc_record(1, &s);
}

static ctm_global_cell_t test_global_cell = {
  .name = "test:global",
  .init_fn = test_global_init,
  .state = 0,
  .value = CTM_NULL_SLOT
};

static void test_closures_trampoline_globals(void) {
  /* Partial, 0-arg under-saturated, and saturated calls. */
  ctm_val_t f = ctm_alloc_closure(add3_apply, 3, 0, NULL);
  ctm_val_t f_same = ctm_call_indirect(f, 0, NULL);
  assert(f_same == f);
  ctm_dec(f_same);

  ctm_val_t a1 = ctm_make_small_int(10);
  ctm_val_t f1 = ctm_call_indirect(f, 1, &a1);
  ctm_val_t rest[2] = { ctm_make_small_int(20), ctm_make_small_int(12) };
  ctm_val_t res = ctm_call_indirect(f1, 2, rest);
  assert(ctm_small_int_val(res) == 42);
  ctm_dec(f1);
  ctm_dec(f);

  /* Over-saturated call: make_adder(1) returns closure expecting 2 more args. */
  ctm_val_t maker = ctm_alloc_closure(make_adder_apply, 1, 0, NULL);
  ctm_val_t over_args[3] = { ctm_make_small_int(100), ctm_make_small_int(20), ctm_make_small_int(3) };
  ctm_val_t over_res = ctm_call_indirect(maker, 3, over_args);
  assert(ctm_small_int_val(over_res) == 123);
  ctm_dec(maker);

  /* Tail indirect calls consume callee (0-arg under-sat, partial, over-sat, and 200k loop). */
  int64_t live_before_tail_ind = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  ctm_val_t tf0 = ctm_alloc_closure(add3_apply, 3, 0, NULL);
  ctm_val_t tf0_same = ctm_resolve(ctm_tail_call_indirect(tf0, 0, NULL));
  assert(tf0_same == tf0);
  ctm_val_t tf1 = ctm_resolve(ctm_tail_call_indirect(tf0_same, 1, &a1));
  ctm_val_t tf_res = ctm_resolve(ctm_tail_call_indirect(tf1, 2, rest));
  assert(ctm_small_int_val(tf_res) == 42);
  ctm_val_t tmaker = ctm_alloc_closure(make_adder_apply, 1, 0, NULL);
  ctm_val_t tover_res = ctm_resolve(ctm_tail_call_indirect(tmaker, 3, over_args));
  assert(ctm_small_int_val(tover_res) == 123);
  ctm_val_t ind_loop_cl = ctm_alloc_closure(indirect_countdown_apply, 2, 0, NULL);
  ctm_val_t ind_loop_args[2] = { ctm_make_small_int(200000), ctm_make_small_int(0) };
  ctm_val_t ind_loop_res = ctm_resolve(ctm_tail_call_indirect(ind_loop_cl, 2, ind_loop_args));
  assert(ctm_small_int_val(ind_loop_res) == (int64_t)200000 * 200001 / 2);
  assert(atomic_load_explicit(&ctm_live_objects, memory_order_relaxed) == live_before_tail_ind);

  /* 1,000,000 mutual tail-call bounces. */
  ctm_val_t million = ctm_make_small_int(1000000);
  ctm_val_t even_res = ctm_resolve(mutual_even_apply(&million));
  assert(even_res == CTM_TRUE);

  /* > 64-argument bounce using heap_args overflow path. */
  ctm_val_t args70[70];
  for (int i = 0; i < 70; i++) {
    args70[i] = ctm_make_small_int(i + 1);
  }
  ctm_val_t sum70 = ctm_resolve(ctm_bounce_v(sum70_apply, 70, args70));
  assert(ctm_small_int_val(sum70) == 70 * 71 / 2);

  /* Nested ctm_resolve inside bounced call. */
  ctm_val_t narg = ctm_make_small_int(41);
  ctm_val_t nres = ctm_resolve(ctm_bounce_v(nested_resolve_apply, 1, &narg));
  assert(ctm_small_int_val(nres) == 42);

  /* Lazy global initialization + immortalization (does not count as a leak). */
  ctm_val_t g1 = ctm_global_get(&test_global_cell);
  ctm_val_t g2 = ctm_global_get(&test_global_cell);
  assert(g1 == g2 && global_init_calls == 1);
  assert_str_eq(ctm_proj(g1, 0), "immortal-global");
  /* Inc/dec on immortal object must be safe no-ops. */
  ctm_inc(g1, 2);
  ctm_dec(g1);
  ctm_dec(g1);

  /* Immortalizing a DAG referencing an already-immortal node must not double-decrement live count. */
  int64_t live_before_dag = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  ctm_val_t dag_slots[2] = { g1, g1 };
  ctm_val_t dag = ctm_alloc_record(2, dag_slots);
  ctm_mark_immortal(dag);
  assert(atomic_load_explicit(&ctm_live_objects, memory_order_relaxed) == live_before_dag);
  /* Keep immortal test DAG reachable via a static root for LeakSanitizer. */
  static ctm_val_t anchored_dag = CTM_NULL_SLOT;
  anchored_dag = dag;
  (void)anchored_dag;
}

static void test_arrays(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* Build Vect [ "a", "b", "c" ]. */
  ctm_val_t vnil = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Nil", NULL, 0, NULL);
  ctm_val_t s_c = ctm_string_from_cstr("c");
  ctm_val_t s_b = ctm_string_from_cstr("b");
  ctm_val_t s_a = ctm_string_from_cstr("a");
  ctm_val_t p2[2] = { s_c, vnil };
  ctm_val_t v2 = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Cons", NULL, 2, p2);
  ctm_val_t p1[2] = { s_b, v2 };
  ctm_val_t v1 = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Cons", NULL, 2, p1);
  ctm_val_t p0[2] = { s_a, v1 };
  ctm_val_t vect = ctm_alloc_ctor(CTM_TAG_KIND_UNIT, 0, NULL, "Cons", NULL, 2, p0);

  ctm_val_t arr = ctm_op_arrayFromVect(vect);
  ctm_dec(vect);

  ctm_val_t elem1 = ctm_op_arrayAt(arr, ctm_make_small_fin(1));
  assert_str_eq(elem1, "b");
  ctm_dec(elem1);

  /* arrayModify moves Owned new_val and leaves borrowed arr intact. */
  ctm_val_t new_b = ctm_string_from_cstr("B");
  ctm_val_t arr2 = ctm_op_arrayModify(arr, ctm_make_small_fin(1), new_b);
  ctm_val_t fmt1 = ctm_format_value(arr);
  ctm_val_t fmt2 = ctm_format_value(arr2);
  assert_str_eq(fmt1, "[\"a\", \"b\", \"c\"]");
  assert_str_eq(fmt2, "[\"a\", \"B\", \"c\"]");
  ctm_dec(fmt1);
  ctm_dec(fmt2);

  /* arraySlice in-bounds and out-of-bounds. */
  ctm_val_t sl = ctm_op_arraySlice(
      ctm_make_small_nat(3), arr2, ctm_make_small_fin(1), ctm_make_small_nat(2));
  assert(ctm_ctor_matches(sl, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_val_t sl_fmt = ctm_format_value(ctm_ctor_slot(sl, 0));
  assert_str_eq(sl_fmt, "[\"B\", \"c\"]");
  ctm_dec(sl_fmt);

  ctm_val_t sl_oob = ctm_op_arraySlice(
      ctm_make_small_nat(3), arr2, ctm_make_small_fin(2), ctm_make_small_nat(2));
  assert(ctm_ctor_matches(sl_oob, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_dec(sl_oob);

  ctm_val_t back_vect = ctm_op_arrayToVect(ctm_ctor_slot(sl, 0));
  ctm_val_t bv_fmt = ctm_format_value(back_vect);
  assert_str_eq(bv_fmt, "[\"B\", \"c\"]");
  ctm_dec(bv_fmt);
  ctm_dec(back_vect);
  ctm_dec(sl);
  ctm_dec(arr2);
  ctm_dec(arr);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

static ctm_val_t mut_view_cb_apply(const ctm_val_t* argv) {
  ctm_val_t view = argv[0];
  /* Exercise prefetchRead, readSliceAt, copyFromSlice (in-bounds & OOB), and SHARED marking. */
  assert(ctm_op_prefetchRead(view, ctm_make_small_fin(0)) == CTM_UNIT);
  assert(ctm_op_prefetchRead(view, ctm_make_small_fin(99)) == CTM_UNIT);
  ctm_mark_shared(view);
  ctm_val_t s0 = ctm_op_readSliceAt(view, ctm_make_small_fin(0));
  ctm_val_t s2 = ctm_op_readSliceAt(view, ctm_make_small_fin(2));
  ctm_val_t joined = ctm_op_concatString(s0, s2);
  ctm_dec(s0);
  ctm_dec(s2);

  ctm_val_t fill = ctm_string_from_cstr("_");
  ctm_val_t dst = ctm_op_mutArrayNew(ctm_make_small_nat(3), fill);
  ctm_dec(fill);
  ctm_val_t c_ok = ctm_op_mutArrayCopyFromSlice(
      dst, ctm_make_small_nat(1), view, ctm_make_small_nat(0), ctm_make_small_nat(2));
  assert(ctm_proj(c_ok, 0) == CTM_TRUE);
  ctm_val_t dst1 = ctm_proj(c_ok, 1);
  ctm_inc(dst1, 1);
  ctm_dec(c_ok);
  ctm_val_t c_oob = ctm_op_mutArrayCopyFromSlice(
      dst1, ctm_make_small_nat(2), view, ctm_make_small_nat(0), ctm_make_small_nat(2));
  assert(ctm_proj(c_oob, 0) == CTM_FALSE);
  ctm_val_t dst2 = ctm_proj(c_oob, 1);
  ctm_inc(dst2, 1);
  ctm_dec(c_oob);
  ctm_val_t dst_arr = ctm_op_mutArrayFreeze(dst2);
  ctm_val_t fmt = ctm_format_value(dst_arr);
  assert_str_eq(fmt, "[\"_\", \"ALPHA\", \"b\"]");
  ctm_dec(fmt);
  ctm_dec(dst_arr);

  ctm_dec(view);
  return joined;
}

static ctm_val_t mut_view_io_cb_apply(const ctm_val_t* argv) {
  ctm_val_t view = argv[0];
  ctm_val_t io = argv[1];
  ctm_val_t s1 = ctm_op_readSliceAt(view, ctm_make_small_fin(1));
  ctm_dec(view);
  ctm_val_t slots[2] = { s1, io };
  return ctm_alloc_record(2, slots);
}

static void test_mut_arrays(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* new (including length 0), set, get, swap with heap Strings. */
  ctm_val_t init0 = ctm_string_from_cstr("init");
  ctm_val_t empty_m = ctm_op_mutArrayNew(ctm_make_small_nat(0), init0);
  assert(ctm_op_mutArrayDispose(empty_m) == CTM_UNIT);

  ctm_val_t m0 = ctm_op_mutArrayNew(ctm_make_small_nat(3), init0);
  ctm_dec(init0);
  ctm_val_t fm = ctm_format_value(m0);
  assert_str_eq(fm, "#<mut-array>");
  ctm_dec(fm);

  ctm_val_t sa = ctm_string_from_cstr("a");
  ctm_val_t sb = ctm_string_from_cstr("b");
  ctm_val_t sc = ctm_string_from_cstr("c");
  ctm_val_t m1 = ctm_op_mutArraySet(m0, ctm_make_small_fin(0), sa);
  assert(m1 == m0);
  ctm_val_t m2 = ctm_op_mutArraySet(m1, ctm_make_small_fin(1), sb);
  ctm_val_t m3 = ctm_op_mutArraySet(m2, ctm_make_small_fin(2), sc);

  ctm_val_t gr = ctm_op_mutArrayGet(m3, ctm_make_small_fin(1));
  assert_str_eq(ctm_proj(gr, 0), "b");
  ctm_val_t m4 = ctm_proj(gr, 1);
  ctm_inc(m4, 1);
  ctm_dec(gr);

  ctm_val_t s_alpha = ctm_string_from_cstr("ALPHA");
  ctm_val_t sw = ctm_op_mutArraySwap(m4, ctm_make_small_fin(0), s_alpha);
  assert_str_eq(ctm_proj(sw, 0), "a");
  ctm_val_t m5 = ctm_proj(sw, 1);
  ctm_inc(m5, 1);
  ctm_dec(sw);

  /* withReadView (also marks backing SHARED inside cb and verifies uniqueness recovery). */
  ctm_val_t cb = ctm_alloc_closure(mut_view_cb_apply, 1, 0, NULL);
  ctm_val_t vr = ctm_op_mutArrayWithReadView(m5, cb);
  assert_str_eq(ctm_proj(vr, 0), "ALPHAc");
  ctm_val_t m6 = ctm_proj(vr, 1);
  ctm_inc(m6, 1);
  ctm_dec(vr);
  uint64_t rf_after_view = atomic_load_explicit(&ctm_as_ptr(m6)->rc_flags, memory_order_relaxed);
  assert((rf_after_view & CTM_FLAG_SHARED) == 0ULL);

  /* withReadViewIO. */
  ctm_val_t io_cb = ctm_alloc_closure(mut_view_io_cb_apply, 2, 0, NULL);
  ctm_val_t vio = ctm_op_mutArrayWithReadViewIO(m6, io_cb, CTM_IO);
  assert_str_eq(ctm_proj(vio, 0), "b");
  assert(ctm_proj(vio, 2) == CTM_IO);
  ctm_val_t m7 = ctm_proj(vio, 1);
  ctm_inc(m7, 1);
  ctm_dec(vio);

  /* In-place freeze (O(1), same pointer!). */
  ctm_val_t frozen_inplace = ctm_op_mutArrayFreeze(m7);
  assert(frozen_inplace == m7);
  assert(ctm_as_ptr(frozen_inplace)->kind == CTM_OBJ_ARRAY);
  ctm_val_t ffmt = ctm_format_value(frozen_inplace);
  assert_str_eq(ffmt, "[\"ALPHA\", \"b\", \"c\"]");
  ctm_dec(ffmt);

  /* thaw, copyFromArray (in-bounds & OOB), and shared freeze (rc == 2 copies). */
  ctm_val_t thawed = ctm_op_mutArrayThaw(frozen_inplace);
  ctm_val_t fill2 = ctm_string_from_cstr("x");
  ctm_val_t d0 = ctm_op_mutArrayNew(ctm_make_small_nat(3), fill2);
  ctm_dec(fill2);
  ctm_val_t cfa_ok = ctm_op_mutArrayCopyFromArray(
      d0, ctm_make_small_nat(0), frozen_inplace, ctm_make_small_nat(1), ctm_make_small_nat(2));
  assert(ctm_proj(cfa_ok, 0) == CTM_TRUE);
  ctm_val_t d1 = ctm_proj(cfa_ok, 1);
  ctm_inc(d1, 1);
  ctm_dec(cfa_ok);
  ctm_val_t cfa_oob = ctm_op_mutArrayCopyFromArray(
      d1, ctm_make_small_nat(2), frozen_inplace, ctm_make_small_nat(0), ctm_make_small_nat(2));
  assert(ctm_proj(cfa_oob, 0) == CTM_FALSE);
  ctm_val_t d2 = ctm_proj(cfa_oob, 1);
  ctm_inc(d2, 1);
  ctm_dec(cfa_oob);
  ctm_val_t d2_frozen = ctm_op_mutArrayFreeze(d2);
  ctm_val_t d2_fmt = ctm_format_value(d2_frozen);
  assert_str_eq(d2_fmt, "[\"b\", \"c\", \"x\"]");
  ctm_dec(d2_fmt);
  ctm_dec(d2_frozen);

  /* Shared freeze (rc == 2) allocates a fresh CTM_OBJ_ARRAY without mutating thawed. */
  ctm_inc(thawed, 1);
  ctm_val_t shared_frozen = ctm_op_mutArrayFreeze(thawed);
  assert(shared_frozen != thawed);
  assert(ctm_as_ptr(thawed)->kind == CTM_OBJ_MUT_ARRAY);
  assert(ctm_as_ptr(shared_frozen)->kind == CTM_OBJ_ARRAY);
  ctm_dec(shared_frozen);
  ctm_dec(thawed);
  ctm_dec(frozen_inplace);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

static ctm_val_t simd_view_cb_apply(const ctm_val_t* argv) {
  ctm_val_t view = argv[0];
  ctm_val_t loaded = ctm_op_vec16u8LoadRead(view, ctm_make_small_nat(2));
  assert(ctm_ctor_matches(loaded, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_val_t v = ctm_ctor_slot(loaded, 0);
  ctm_val_t pat = ctm_op_vec16u8Splat(ctm_make_small_int(171));
  ctm_val_t m = ctm_op_vec16u8CmpEq(v, pat);
  assert(ctm_is_mask(m));
  assert(ctm_mask_width(m) == 16U);
  ctm_val_t bm = ctm_op_mask16ToBitmask(m);
  ctm_val_t oob = ctm_op_vec16u8LoadRead(view, ctm_make_small_nat(5));
  assert(ctm_ctor_matches(oob, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_val_t huge_off = ctm_op_mulNat(ctm_make_small_nat(UINT64_C(1) << 40),
                                     ctm_make_small_nat(UINT64_C(1) << 40));
  ctm_val_t huge_oob = ctm_op_vec16u8LoadRead(view, huge_off);
  assert(ctm_ctor_matches(huge_oob, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_dec(huge_oob);
  ctm_dec(huge_off);
  ctm_dec(oob);
  ctm_dec(pat);
  ctm_dec(loaded);
  ctm_dec(view);
  return bm;
}

static void test_simd(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* Vec16u8 + Mask16 + vec16u8LoadRead via withReadView */
  ctm_val_t m0 = ctm_op_mutArrayNew(ctm_make_small_nat(20), ctm_make_small_int(0));
  for (uint32_t i = 0; i < 20U; i++) {
    int64_t b = (i == 4U || i == 11U || i == 17U) ? 171 : (int64_t)i;
    m0 = ctm_op_mutArraySet(m0, ctm_make_small_fin(i), ctm_make_small_int(b));
  }
  ctm_val_t cb = ctm_alloc_closure(simd_view_cb_apply, 1, 0, NULL);
  ctm_val_t vr = ctm_op_mutArrayWithReadView(m0, cb);
  /* Indices 4, 11, 17 relative to offset 2 -> lanes 2, 9, 15 -> bits (1<<2)|(1<<9)|(1<<15) = 33284 */
  assert(ctm_small_int_val(ctm_proj(vr, 0)) == ((1 << 2) | (1 << 9) | (1 << 15)));
  ctm_val_t m1 = ctm_proj(vr, 1);
  ctm_inc(m1, 1);
  ctm_dec(vr);
  assert(ctm_op_mutArrayDispose(m1) == CTM_UNIT);

  ctm_val_t v16 = ctm_op_vec16u8Splat(ctm_make_small_int(7));
  ctm_val_t v16m = ctm_op_vec16u8WithLane(v16, ctm_make_small_fin(3), ctm_make_small_int(255));
  ctm_val_t m16 = ctm_op_vec16u8CmpLt(v16, v16m);
  assert(ctm_small_int_val(ctm_op_mask16ToBitmask(m16)) == 8);
  assert(ctm_op_mask16Any(m16) == CTM_TRUE);
  assert(ctm_op_mask16All(m16) == CTM_FALSE);
  ctm_val_t fmt_v16 = ctm_format_value(v16);
  assert_str_eq(fmt_v16, "#<vec16u8>");
  ctm_val_t fmt_m16 = ctm_format_value(m16);
  assert_str_eq(fmt_m16, "#<mask16>");
  ctm_dec(fmt_m16);
  ctm_dec(fmt_v16);
  ctm_dec(v16m);
  ctm_dec(v16);

  /* Vec4f32: FMA cancellation, NaN/-0.0 min/max, balanced reduceAdd */
  float eps32 = 1.0f / 8388608.0f;
  ctm_val_t fa_s = ctm_make_float32(1.0f + eps32);
  ctm_val_t fb_s = ctm_make_float32(1.0f - eps32);
  ctm_val_t fc_s = ctm_make_float32(-1.0f);
  ctm_val_t fa = ctm_op_vec4f32Splat(fa_s);
  ctm_val_t fb = ctm_op_vec4f32Splat(fb_s);
  ctm_val_t fc = ctm_op_vec4f32Splat(fc_s);
  ctm_val_t ffma = ctm_op_vec4f32Fma(fa, fb, fc);
  ctm_val_t lane0 = ctm_op_vec4f32LaneAt(ffma, ctm_make_small_fin(0));
  assert(ctm_float32_val(lane0) == -(eps32 * eps32));
  ctm_dec(lane0);
  ctm_dec(ffma);
  ctm_dec(fc);
  ctm_dec(fb);
  ctm_dec(fa);
  ctm_dec(fc_s);
  ctm_dec(fb_s);
  ctm_dec(fa_s);

  ctm_val_t f_nan = ctm_make_float32(0.0f / 0.0f);
  ctm_val_t f_n0 = ctm_make_float32(-0.0f);
  ctm_val_t f_p0 = ctm_make_float32(0.0f);
  ctm_val_t f_3 = ctm_make_float32(3.0f);
  ctm_val_t f_big = ctm_make_float32(16777216.0f);
  ctm_val_t f_1 = ctm_make_float32(1.0f);
  ctm_val_t va4 = ctm_op_vec4f32From4(f_nan, f_n0, f_big, f_1);
  ctm_val_t vb4 = ctm_op_vec4f32From4(f_3, f_p0, f_1, f_1);
  ctm_val_t vmin = ctm_op_vec4f32Min(va4, vb4);
  ctm_val_t vmax = ctm_op_vec4f32Max(va4, vb4);
  ctm_val_t min0 = ctm_op_vec4f32LaneAt(vmin, ctm_make_small_fin(0));
  ctm_val_t min1 = ctm_op_vec4f32LaneAt(vmin, ctm_make_small_fin(1));
  ctm_val_t max1 = ctm_op_vec4f32LaneAt(vmax, ctm_make_small_fin(1));
  assert(ctm_float32_val(min0) == 3.0f);
  assert(ctm_float32_val(min1) == 0.0f && signbit(ctm_float32_val(min1)));
  assert(ctm_float32_val(max1) == 0.0f && !signbit(ctm_float32_val(max1)));
  ctm_val_t red_v = ctm_op_vec4f32From4(f_big, f_1, f_1, f_1);
  ctm_val_t red_sum = ctm_op_vec4f32ReduceAdd(red_v);
  assert(ctm_float32_val(red_sum) == 16777218.0f);
  ctm_dec(red_sum);
  ctm_dec(red_v);
  ctm_dec(max1);
  ctm_dec(min1);
  ctm_dec(min0);
  ctm_dec(vmax);
  ctm_dec(vmin);
  ctm_dec(vb4);
  ctm_dec(va4);
  ctm_dec(f_1);
  ctm_dec(f_big);
  ctm_dec(f_3);
  ctm_dec(f_p0);
  ctm_dec(f_n0);
  ctm_dec(f_nan);

  /* Vec2f64: FMA cancellation + Mask2 */
  double eps64 = 1.0 / 4503599627370496.0;
  ctm_val_t da = ctm_make_float(1.0 + eps64);
  ctm_val_t db = ctm_make_float(1.0 - eps64);
  ctm_val_t dc = ctm_make_float(-1.0);
  ctm_val_t d2a = ctm_op_vec2f64From2(da, dc);
  ctm_val_t d2b = ctm_op_vec2f64From2(db, dc);
  ctm_val_t d2c = ctm_op_vec2f64From2(dc, dc);
  ctm_val_t d2fma = ctm_op_vec2f64Fma(d2a, d2b, d2c);
  ctm_val_t d2l0 = ctm_op_vec2f64LaneAt(d2fma, ctm_make_small_fin(0));
  ctm_val_t d2l1 = ctm_op_vec2f64LaneAt(d2fma, ctm_make_small_fin(1));
  assert(ctm_float_val(d2l0) == -(eps64 * eps64));
  assert(ctm_float_val(d2l1) == 0.0);
  ctm_dec(d2l1);
  ctm_dec(d2l0);
  ctm_dec(d2fma);
  ctm_dec(d2c);
  ctm_dec(d2b);
  ctm_dec(d2a);
  ctm_dec(dc);
  ctm_dec(db);
  ctm_dec(da);

  /* Vec4i32 & Vec4u32 wrapping arithmetic */
  ctm_val_t ivA = ctm_op_vec4i32From4(
      ctm_make_small_int(2147483647), ctm_make_small_int(-2147483648),
      ctm_make_small_int(-1), ctm_make_small_int(100000));
  ctm_val_t ivB = ctm_op_vec4i32From4(
      ctm_make_small_int(1), ctm_make_small_int(1),
      ctm_make_small_int(0), ctm_make_small_int(100000));
  ctm_val_t ivAdd = ctm_op_vec4i32Add(ivA, ivB);
  ctm_val_t ivSub = ctm_op_vec4i32Sub(ivA, ivB);
  ctm_val_t ivMul = ctm_op_vec4i32Mul(ivA, ivB);
  ctm_val_t ivLt = ctm_op_vec4i32CmpLt(ivA, ivB);
  assert(ctm_small_int_val(ctm_op_vec4i32LaneAt(ivAdd, ctm_make_small_fin(0))) == -2147483648LL);
  assert(ctm_small_int_val(ctm_op_vec4i32LaneAt(ivSub, ctm_make_small_fin(1))) == 2147483647LL);
  assert(ctm_small_int_val(ctm_op_vec4i32LaneAt(ivMul, ctm_make_small_fin(3))) == 1410065408LL);
  assert(ctm_small_int_val(ctm_op_mask4ToBitmask(ivLt)) == 6LL);
  ctm_dec(ivMul);
  ctm_dec(ivSub);
  ctm_dec(ivAdd);
  ctm_dec(ivB);
  ctm_dec(ivA);

  ctm_val_t uvA = ctm_op_vec4u32From4(
      ctm_make_small_int(4294967295LL), ctm_make_small_int(0),
      ctm_make_small_int(4294967295LL), ctm_make_small_int(100000));
  ctm_val_t uvB = ctm_op_vec4u32From4(
      ctm_make_small_int(1), ctm_make_small_int(1),
      ctm_make_small_int(0), ctm_make_small_int(100000));
  ctm_val_t uvAdd = ctm_op_vec4u32Add(uvA, uvB);
  ctm_val_t uvSub = ctm_op_vec4u32Sub(uvA, uvB);
  ctm_val_t uvLt = ctm_op_vec4u32CmpLt(uvA, uvB);
  assert(ctm_small_int_val(ctm_op_vec4u32LaneAt(uvAdd, ctm_make_small_fin(0))) == 0LL);
  assert(ctm_small_int_val(ctm_op_vec4u32LaneAt(uvSub, ctm_make_small_fin(1))) == 4294967295LL);
  assert(ctm_small_int_val(ctm_op_mask4ToBitmask(uvLt)) == 2LL);
  ctm_dec(uvSub);
  ctm_dec(uvAdd);
  ctm_dec(uvB);
  ctm_dec(uvA);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

static void test_io_and_release(void) {
  char* fake_argv[] = { "test_rt", "arg1", "arg2" };
  ctm_runtime_init(3, fake_argv);

  ctm_val_t start_rec = ctm_op_osStart(CTM_OSWORLD_READY);
  assert(ctm_proj(start_rec, 0) == CTM_OSWORLD_RUNNING);
  assert(ctm_proj(start_rec, 1) == CTM_IO);
  ctm_val_t args_fmt = ctm_format_value(ctm_proj(start_rec, 2));
  assert_str_eq(args_fmt, "[\"arg1\", \"arg2\"]");
  ctm_dec(args_fmt);
  ctm_dec(start_rec);

  char dir[128];
  (void)snprintf(dir, sizeof(dir), "/tmp/castam_rt_test_%ld", (long)getpid());
  (void)rmdir(dir);
  assert(mkdir(dir, 0700) == 0);

  char fpath_buf[256];
  (void)snprintf(fpath_buf, sizeof(fpath_buf), "%s/sample.txt", dir);
  ctm_val_t fpath = ctm_string_from_cstr(fpath_buf);
  ctm_val_t dpath = ctm_string_from_cstr(dir);

  /* Write, append, exists, readFile with embedded NUL + UTF-8. */
  const char payload1[6] = { 'h', 'i', '\0', '!', '\r', '\n' };
  ctm_val_t c1 = ctm_string_from_bytes(payload1, 6);
  ctm_val_t wr = ctm_op_osWriteFile(fpath, c1, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(wr, 0), CTM_TAG_KIND_INT, 1, NULL, "Ok", NULL));
  ctm_dec(wr);
  ctm_dec(c1);

  ctm_val_t c2 = ctm_string_from_cstr("line2\n");
  ctm_val_t ap = ctm_op_osAppendFile(fpath, c2, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(ap, 0), CTM_TAG_KIND_INT, 1, NULL, "Ok", NULL));
  ctm_dec(ap);
  ctm_dec(c2);

  ctm_val_t ex = ctm_op_osExists(fpath, CTM_IO);
  assert(ctm_ctor_slot(ctm_proj(ex, 0), 0) == CTM_TRUE);
  ctm_dec(ex);

  ctm_val_t rd = ctm_op_osReadFile(fpath, CTM_IO);
  const char full_expected[12] = { 'h', 'i', '\0', '!', '\r', '\n', 'l', 'i', 'n', 'e', '2', '\n' };
  assert_str_bytes(ctm_ctor_slot(ctm_proj(rd, 0), 0), full_expected, 12);
  ctm_dec(rd);

  /* Stream reader: readLine (strips CR) + readAllLines + close. */
  ctm_val_t or_rec = ctm_op_osOpenRead(fpath, CTM_IO);
  ctm_val_t or_ctor = ctm_proj(or_rec, 0);
  assert(ctm_ctor_matches(or_ctor, CTM_TAG_KIND_INT, 1, NULL, "OpenedReader", NULL));
  ctm_val_t reader = ctm_ctor_slot(or_ctor, 0);
  ctm_inc(reader, 1);
  ctm_dec(or_rec);

  ctm_val_t rl1 = ctm_op_readerReadLine(reader, CTM_IO);
  ctm_val_t line1 = ctm_proj(rl1, 0);
  assert(ctm_ctor_matches(line1, CTM_TAG_KIND_INT, 2, NULL, "Line", NULL));
  const char line1_exp[4] = { 'h', 'i', '\0', '!' };
  assert_str_bytes(ctm_ctor_slot(line1, 0), line1_exp, 4);
  ctm_dec(rl1);

  ctm_val_t rlines = ctm_op_readerReadAllLines(reader, CTM_IO);
  ctm_val_t rl_fmt = ctm_format_value(ctm_ctor_slot(ctm_proj(rlines, 0), 0));
  assert_str_eq(rl_fmt, "[\"line2\"]");
  ctm_dec(rl_fmt);
  ctm_dec(rlines);

  ctm_val_t rc = ctm_op_readerClose(reader, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(rc, 0), CTM_TAG_KIND_INT, 1, NULL, "Ok", NULL));
  ctm_dec(rc);
  ctm_dec(reader);

  /* Stream writer + ctm_release closing handle without dec. */
  char fpath2_buf[256];
  (void)snprintf(fpath2_buf, sizeof(fpath2_buf), "%s/b_out.txt", dir);
  ctm_val_t fpath2 = ctm_string_from_cstr(fpath2_buf);
  ctm_val_t ow_rec = ctm_op_osOpenWrite(fpath2, CTM_IO);
  ctm_val_t writer = ctm_ctor_slot(ctm_proj(ow_rec, 0), 0);
  ctm_inc(writer, 1);
  ctm_dec(ow_rec);

  ctm_val_t wt = ctm_string_from_cstr("alpha");
  ctm_val_t w1 = ctm_op_writerWriteLine(writer, wt, CTM_IO);
  ctm_val_t wf = ctm_op_writerFlush(writer, CTM_IO);
  ctm_dec(w1);
  ctm_dec(wf);
  ctm_dec(wt);
  ctm_release(writer);
  assert(((ctm_handle_t*)ctm_as_ptr(writer))->closed == 1);
  ctm_dec(writer);

  /* osListDir sorted without '.' or '..'. */
  ctm_val_t ld = ctm_op_osListDir(dpath, CTM_IO);
  ctm_val_t ld_fmt = ctm_format_value(ctm_ctor_slot(ctm_proj(ld, 0), 0));
  assert_str_eq(ld_fmt, "[\"b_out.txt\", \"sample.txt\"]");
  ctm_dec(ld_fmt);
  ctm_dec(ld);

  /* osRandomInt, osCurrentTimeMillis, osGetEnv, osExitWithCode. */
  ctm_val_t rnd = ctm_op_osRandomInt(ctm_make_small_int(10), ctm_make_small_int(12), CTM_IO);
  int64_t rv = ctm_small_int_val(ctm_proj(rnd, 0));
  assert(rv >= 10 && rv <= 12);
  ctm_dec(rnd);

  ctm_val_t tm = ctm_op_osCurrentTimeMillis(CTM_IO);
  assert(ctm_small_int_val(ctm_proj(tm, 0)) > 0);
  ctm_dec(tm);

  ctm_val_t env_k = ctm_string_from_cstr("PATH");
  ctm_val_t env_r = ctm_op_osGetEnv(env_k, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(env_r, 0), CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_dec(env_r);
  ctm_dec(env_k);

  ctm_val_t done = ctm_op_osExitWithCode(CTM_OSWORLD_RUNNING, ctm_make_small_int(7), CTM_IO);
  assert(done == CTM_OSWORLD_DONE);
  assert(ctm_exit_code == 7);
  ctm_exit_code = 0;

  /* Standard stream close marks handle closed without closing process stdout. */
  ctm_val_t so_rec = ctm_op_osStdout(CTM_IO);
  ctm_val_t so_h = ctm_proj(so_rec, 0);
  ctm_val_t so_fmt = ctm_format_value(so_h);
  assert_str_eq(so_fmt, "#<writer>");
  ctm_dec(so_fmt);
  ctm_val_t so_cl = ctm_op_writerClose(so_h, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(so_cl, 0), CTM_TAG_KIND_INT, 1, NULL, "Ok", NULL));
  ctm_dec(so_cl);
  ctm_dec(so_rec);

  /* Format value parity checks across unit, char escapes, handles, records, ctors, closures. */
  ctm_val_t fu = ctm_format_value(CTM_UNIT);
  assert_str_eq(fu, "{}");
  ctm_dec(fu);
  ctm_val_t fc = ctm_format_value(ctm_make_char('\n'));
  assert_str_eq(fc, "'\\n'");
  ctm_dec(fc);
  ctm_val_t fio = ctm_format_value(CTM_IO);
  assert_str_eq(fio, "#<io>");
  ctm_dec(fio);
  ctm_val_t fw = ctm_format_value(CTM_OSWORLD_READY);
  assert_str_eq(fw, "#<handle>");
  ctm_dec(fw);
  ctm_val_t fcl_v = ctm_alloc_closure(add3_apply, 3, 0, NULL);
  ctm_val_t fcl = ctm_format_value(fcl_v);
  assert_str_eq(fcl, "#<function>");
  ctm_dec(fcl);
  ctm_dec(fcl_v);

  ctm_dec(fpath);
  ctm_dec(fpath2);
  ctm_dec(dpath);
  (void)unlink(fpath_buf);
  (void)unlink(fpath2_buf);
  (void)rmdir(dir);
}

static void test_inline_hot_path_parity(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* SmallInt fast-path vs slow-path parity including overflow boundaries. */
  ctm_val_t max_si = ctm_make_small_int(CTM_SMALL_INT_MAX);
  ctm_val_t min_si = ctm_make_small_int(CTM_SMALL_INT_MIN);
  ctm_val_t two = ctm_make_small_int(2);
  ctm_val_t neg_one = ctm_make_small_int(-1);

  ctm_val_t add_fast = ctm_op_addInt(ctm_make_small_int(100), ctm_make_small_int(-58));
  ctm_val_t add_fast_slow = ctm_op_addInt_slow(ctm_make_small_int(100), ctm_make_small_int(-58));
  assert(add_fast == add_fast_slow && ctm_small_int_val(add_fast) == 42);

  ctm_val_t add_hi = ctm_op_addInt(max_si, max_si);
  ctm_val_t add_hi_slow = ctm_op_addInt_slow(max_si, max_si);
  assert(ctm_is_ptr(add_hi) && ctm_bool_val(ctm_op_eqInt(add_hi, add_hi_slow)));
  assert(ctm_bool_val(ctm_op_eqInt_slow(add_hi, add_hi_slow)));
  assert(ctm_bool_val(ctm_op_ltInt(max_si, add_hi)));
  assert(ctm_bool_val(ctm_op_ltInt_slow(max_si, add_hi)));
  ctm_dec(add_hi);
  ctm_dec(add_hi_slow);

  ctm_val_t add_lo = ctm_op_addInt(min_si, min_si);
  ctm_val_t add_lo_slow = ctm_op_addInt_slow(min_si, min_si);
  assert(ctm_is_ptr(add_lo) && ctm_bool_val(ctm_op_eqInt(add_lo, add_lo_slow)));
  ctm_dec(add_lo);
  ctm_dec(add_lo_slow);

  ctm_val_t mul_small = ctm_op_mulInt(ctm_make_small_int(1LL << 30), ctm_make_small_int(1LL << 30));
  assert(ctm_is_small_int(mul_small) && ctm_small_int_val(mul_small) == (INT64_C(1) << 60));

  ctm_val_t mul_over1 = ctm_op_mulInt(max_si, two);
  ctm_val_t mul_over1_slow = ctm_op_mulInt_slow(max_si, two);
  assert(ctm_is_ptr(mul_over1) && ctm_bool_val(ctm_op_eqInt(mul_over1, mul_over1_slow)));
  ctm_dec(mul_over1);
  ctm_dec(mul_over1_slow);

  ctm_val_t mul_over2 = ctm_op_mulInt(min_si, neg_one);
  ctm_val_t mul_over2_slow = ctm_op_mulInt_slow(min_si, neg_one);
  assert(ctm_is_ptr(mul_over2) && ctm_bool_val(ctm_op_eqInt(mul_over2, mul_over2_slow)));
  ctm_dec(mul_over2);
  ctm_dec(mul_over2_slow);

  ctm_val_t mul_sq = ctm_op_mulInt(min_si, min_si);
  ctm_val_t mul_sq_slow = ctm_op_mulInt_slow(min_si, min_si);
  assert(ctm_is_ptr(mul_sq) && ctm_bool_val(ctm_op_eqInt(mul_sq, mul_sq_slow)));
  ctm_dec(mul_sq);
  ctm_dec(mul_sq_slow);

  assert(ctm_small_int_val(ctm_op_negInt(max_si)) == -CTM_SMALL_INT_MAX);
  ctm_val_t neg_min = ctm_op_negInt(min_si);
  ctm_val_t neg_min_slow = ctm_op_negInt_slow(min_si);
  assert(ctm_is_ptr(neg_min) && ctm_bool_val(ctm_op_eqInt(neg_min, neg_min_slow)));
  ctm_dec(neg_min);
  ctm_dec(neg_min_slow);

  /* SmallNat fast-path vs slow-path parity including 2^62 overflow. */
  ctm_val_t max_nat = ctm_make_small_nat(CTM_SMALL_NAT_MAX);
  assert(ctm_op_plus(max_nat, ctm_make_small_nat(0)) == max_nat);
  ctm_val_t nat_over = ctm_op_plus(max_nat, ctm_make_small_nat(1));
  ctm_val_t nat_over_slow = ctm_op_plus_slow(max_nat, ctm_make_small_nat(1));
  assert(ctm_is_ptr(nat_over) && ctm_bool_val(ctm_op_eqNat(nat_over, nat_over_slow)));
  assert(ctm_bool_val(ctm_op_eqNat_slow(nat_over, nat_over_slow)));
  assert(ctm_bool_val(ctm_op_lessNat(max_nat, nat_over)));
  assert(ctm_bool_val(ctm_op_lessNat_slow(max_nat, nat_over)));
  assert(ctm_small_nat_val(ctm_op_natSub(ctm_make_small_nat(5), ctm_make_small_nat(9))) == 0ULL);
  assert(ctm_small_nat_val(ctm_op_natSub(nat_over, max_nat)) == 1ULL);
  assert(ctm_small_nat_val(ctm_op_natSub_slow(nat_over, max_nat)) == 1ULL);
  ctm_dec(nat_over);
  ctm_dec(nat_over_slow);

  /* UInt32 & UInt64 inline bitops parity with _slow (including boxed UInt64). */
  ctm_val_t u32_a = ctm_make_small_int(0xF0F01234LL);
  ctm_val_t u32_b = ctm_make_small_int(0x0FF0ABCDLL);
  assert(ctm_op_bitAndUInt32(u32_a, u32_b) == ctm_op_bitAndUInt32_slow(u32_a, u32_b));
  assert(ctm_op_bitOrUInt32(u32_a, u32_b) == ctm_op_bitOrUInt32_slow(u32_a, u32_b));
  assert(ctm_op_bitXorUInt32(u32_a, u32_b) == ctm_op_bitXorUInt32_slow(u32_a, u32_b));
  assert(ctm_op_bitNotUInt32(u32_a) == ctm_op_bitNotUInt32_slow(u32_a));
  assert(ctm_op_shlUInt32(u32_a, ctm_make_small_int(5)) == ctm_op_shlUInt32_slow(u32_a, ctm_make_small_int(5)));
  assert(ctm_op_shlUInt32(u32_a, ctm_make_small_int(32)) == ctm_op_shlUInt32_slow(u32_a, ctm_make_small_int(32)));
  assert(ctm_op_shrUInt32(u32_a, ctm_make_small_int(5)) == ctm_op_shrUInt32_slow(u32_a, ctm_make_small_int(5)));
  assert(ctm_op_shrUInt32(u32_a, ctm_make_small_int(32)) == ctm_op_shrUInt32_slow(u32_a, ctm_make_small_int(32)));
  assert(ctm_op_rotlUInt32(u32_a, ctm_make_small_int(7)) == ctm_op_rotlUInt32_slow(u32_a, ctm_make_small_int(7)));
  assert(ctm_op_rotrUInt32(u32_a, ctm_make_small_int(7)) == ctm_op_rotrUInt32_slow(u32_a, ctm_make_small_int(7)));
  assert(ctm_op_popcountUInt32(u32_a) == ctm_op_popcountUInt32_slow(u32_a));
  assert(ctm_op_clzUInt32(u32_a) == ctm_op_clzUInt32_slow(u32_a));
  assert(ctm_op_ctzUInt32(u32_a) == ctm_op_ctzUInt32_slow(u32_a));
  assert(ctm_op_clzUInt32(ctm_make_small_int(0)) == ctm_make_small_int(32));
  assert(ctm_op_ctzUInt32(ctm_make_small_int(0)) == ctm_make_small_int(32));

  ctm_val_t u64_hi = ctm_int_from_u64(UINT64_C(0xF000000012345678));
  ctm_val_t u64_lo = ctm_make_small_int(0x00FF00FF11223344LL);
  ctm_val_t u64_and = ctm_op_bitAndUInt64(u64_hi, u64_lo);
  ctm_val_t u64_and_s = ctm_op_bitAndUInt64_slow(u64_hi, u64_lo);
  assert(ctm_bool_val(ctm_op_eqInt(u64_and, u64_and_s)));
  ctm_val_t u64_or = ctm_op_bitOrUInt64(u64_hi, u64_lo);
  ctm_val_t u64_or_s = ctm_op_bitOrUInt64_slow(u64_hi, u64_lo);
  assert(ctm_bool_val(ctm_op_eqInt(u64_or, u64_or_s)));
  ctm_val_t u64_xor = ctm_op_bitXorUInt64(u64_hi, u64_lo);
  ctm_val_t u64_xor_s = ctm_op_bitXorUInt64_slow(u64_hi, u64_lo);
  assert(ctm_bool_val(ctm_op_eqInt(u64_xor, u64_xor_s)));
  ctm_val_t u64_shl = ctm_op_shlUInt64(u64_lo, ctm_make_small_int(16));
  ctm_val_t u64_shl_s = ctm_op_shlUInt64_slow(u64_lo, ctm_make_small_int(16));
  assert(ctm_bool_val(ctm_op_eqInt(u64_shl, u64_shl_s)));
  ctm_val_t u64_shr = ctm_op_shrUInt64(u64_hi, ctm_make_small_int(12));
  ctm_val_t u64_shr_s = ctm_op_shrUInt64_slow(u64_hi, ctm_make_small_int(12));
  assert(ctm_bool_val(ctm_op_eqInt(u64_shr, u64_shr_s)));
  assert(ctm_op_popcountUInt64(u64_hi) == ctm_op_popcountUInt64_slow(u64_hi));
  assert(ctm_op_clzUInt64(u64_hi) == ctm_op_clzUInt64_slow(u64_hi));
  assert(ctm_op_ctzUInt64(u64_hi) == ctm_op_ctzUInt64_slow(u64_hi));
  ctm_dec(u64_shr_s);
  ctm_dec(u64_shr);
  ctm_dec(u64_shl_s);
  ctm_dec(u64_shl);
  ctm_dec(u64_xor_s);
  ctm_dec(u64_xor);
  ctm_dec(u64_or_s);
  ctm_dec(u64_or);
  ctm_dec(u64_and_s);
  ctm_dec(u64_and);
  ctm_dec(u64_hi);

  /* uint64ToFin / natToFin: immediate < 2^58 vs boxed >= 2^58 vs OOB. */
  ctm_val_t big_bound = ctm_make_small_nat(CTM_SMALL_FIN_MAX + 10ULL);
  ctm_val_t u2f_imm = ctm_op_uint64ToFin(ctm_make_small_int((int64_t)CTM_SMALL_FIN_MAX), big_bound);
  assert(ctm_is_small_fin(ctm_ctor_slot(u2f_imm, 0)));
  assert(ctm_small_fin_val(ctm_ctor_slot(u2f_imm, 0)) == CTM_SMALL_FIN_MAX);
  ctm_val_t u2f_box = ctm_op_uint64ToFin(ctm_make_small_int((int64_t)(CTM_SMALL_FIN_MAX + 1ULL)), big_bound);
  assert(ctm_is_ptr(ctm_ctor_slot(u2f_box, 0)));
  assert(ctm_as_ptr(ctm_ctor_slot(u2f_box, 0))->subkind == CTM_BIGNAT_FIN);
  ctm_val_t u2f_neg = ctm_op_uint64ToFin(ctm_make_small_int(-1), big_bound);
  assert(ctm_ctor_matches(u2f_neg, CTM_TAG_KIND_INT, 0, NULL, "None", NULL));
  ctm_val_t n2f_imm = ctm_op_natToFin(ctm_make_small_nat(CTM_SMALL_FIN_MAX), big_bound);
  assert(ctm_is_small_fin(ctm_ctor_slot(n2f_imm, 0)));
  ctm_val_t n2f_box = ctm_op_natToFin(ctm_make_small_nat(CTM_SMALL_FIN_MAX + 1ULL), big_bound);
  assert(ctm_is_ptr(ctm_ctor_slot(n2f_box, 0)));
  ctm_dec(n2f_box);
  ctm_dec(n2f_imm);
  ctm_dec(u2f_neg);
  ctm_dec(u2f_box);
  ctm_dec(u2f_imm);

  /* MutArray unique fast path vs shared COW slow path vs SHARED-flag recovery. */
  ctm_val_t base = ctm_string_from_cstr("zero");
  ctm_val_t ma = ctm_op_mutArrayNew(ctm_make_small_nat(2), base);
  ctm_dec(base);

  /* Shared COW set (rc == 2 -> slow path allocates copy, leaves original intact). */
  ctm_inc(ma, 1);
  ctm_val_t s_one = ctm_string_from_cstr("one");
  ctm_val_t ma_copy = ctm_op_mutArraySet(ma, ctm_make_small_fin(0), s_one);
  assert(ma_copy != ma);
  ctm_val_t g_orig = ctm_op_mutArrayGet(ma, ctm_make_small_fin(0));
  assert_str_eq(ctm_proj(g_orig, 0), "zero");
  ctm_val_t ma_orig_back = ctm_proj(g_orig, 1);
  ctm_inc(ma_orig_back, 1);
  ctm_dec(g_orig);

  /* Shared COW swap (rc == 2 -> slow path allocates copy). */
  ctm_inc(ma_copy, 1);
  ctm_val_t s_two = ctm_string_from_cstr("two");
  ctm_val_t sw_cow = ctm_op_mutArraySwap(ma_copy, ctm_make_small_fin(0), s_two);
  assert_str_eq(ctm_proj(sw_cow, 0), "one");
  ctm_val_t ma_swapped = ctm_proj(sw_cow, 1);
  assert(ma_swapped != ma_copy);
  ctm_inc(ma_swapped, 1);
  ctm_dec(sw_cow);

  /* rc == 1 with CTM_FLAG_SHARED set -> slow path recovers uniqueness and mutates in place. */
  ctm_mark_shared(ma_swapped);
  ctm_val_t s_three = ctm_string_from_cstr("three");
  ctm_val_t ma_rec = ctm_op_mutArraySet(ma_swapped, ctm_make_small_fin(1), s_three);
  assert(ma_rec == ma_swapped);
  uint64_t rf_rec = atomic_load_explicit(&ctm_as_ptr(ma_rec)->rc_flags, memory_order_relaxed);
  assert(rf_rec == 1ULL);

  assert(ctm_op_mutArrayDispose(ma_rec) == CTM_UNIT);
  assert(ctm_op_mutArrayDispose(ma_copy) == CTM_UNIT);
  assert(ctm_op_mutArrayDispose(ma_orig_back) == CTM_UNIT);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

/* Multithreaded Actor, Channel, Global, and PRNG tests */

static ctm_val_t actor_sum_handler_apply(const ctm_val_t* argv) {
  ctm_val_t st = argv[0];
  ctm_val_t msg = argv[1];
  ctm_val_t io = argv[2];
  int64_t total = ctm_small_int_val(ctm_ctor_slot(st, 0));
  int64_t delta = ctm_small_int_val(ctm_ctor_slot(msg, 0));
  ctm_dec(st);
  ctm_dec(msg);
  ctm_val_t sum_v = ctm_make_small_int(total + delta);
  ctm_val_t next_st = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "Count", NULL, 1, &sum_v);
  ctm_val_t slots[2] = { next_st, io };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t actor_gated_handler_apply(const ctm_val_t* argv) {
  /* env[0] = gate_rx (shared? no, owned inside state), state = { count, gate_rx_or_unit } */
  ctm_val_t st = argv[0];
  ctm_val_t msg = argv[1];
  ctm_val_t io = argv[2];
  int64_t count = ctm_small_int_val(ctm_proj(st, 0));
  ctm_val_t gate = ctm_proj(st, 1);
  ctm_inc(gate, 1);
  ctm_dec(st);
  ctm_dec(msg);

  ctm_val_t next_gate = gate;
  if (count == 0 && ctm_is_ptr(gate) && ctm_as_ptr(gate)->kind == CTM_OBJ_RECEIVER) {
    /* Block on gate rendezvous channel on the first message so main can fill mailbox. */
    ctm_val_t rr = ctm_op_channelRecv(gate, io);
    next_gate = ctm_proj(rr, 1);
    ctm_inc(next_gate, 1);
    ctm_dec(rr);
  }
  ctm_val_t st_slots[2] = { ctm_make_small_int(count + 1), next_gate };
  ctm_val_t next_st = ctm_alloc_record(2, st_slots);
  ctm_val_t out_slots[2] = { next_st, io };
  return ctm_alloc_record(2, out_slots);
}

typedef struct {
  ctm_val_t actor;
  bool got_closed;
} blocked_actor_send_arg_t;

static void* blocked_actor_send_thread(void* p) {
  blocked_actor_send_arg_t* arg = (blocked_actor_send_arg_t*)p;
  ctm_val_t m = ctm_string_from_cstr("blocked-msg");
  ctm_val_t res = ctm_op_actorSend(arg->actor, m, CTM_IO);
  ctm_val_t ctor = ctm_proj(res, 0);
  if (ctm_ctor_matches(ctor, CTM_TAG_KIND_INT, 0, NULL, "Closed", NULL)) {
    assert_str_eq(ctm_ctor_slot(ctor, 0), "blocked-msg");
    arg->got_closed = true;
  }
  ctm_dec(res);
  ctm_dec(arg->actor);
  return NULL;
}

typedef struct {
  ctm_val_t tx;
  int count;
} rdv_sender_arg_t;

static void* rdv_sender_thread(void* p) {
  rdv_sender_arg_t* arg = (rdv_sender_arg_t*)p;
  ctm_val_t tx = arg->tx;
  for (int i = 0; i < arg->count; i++) {
    char buf[32];
    (void)snprintf(buf, sizeof(buf), "rdv-%d", i);
    ctm_val_t s = ctm_string_from_cstr(buf);
    ctm_val_t sr = ctm_op_channelSend(tx, s, CTM_IO);
    assert(ctm_ctor_matches(ctm_proj(sr, 0), CTM_TAG_KIND_INT, 1, NULL, "Sent", NULL));
    tx = ctm_proj(sr, 1);
    ctm_inc(tx, 1);
    ctm_dec(sr);
  }
  ctm_release(tx);
  ctm_dec(tx);
  return NULL;
}

typedef struct {
  ctm_val_t tx;
  bool got_closed;
} closed_sender_arg_t;

static void* closed_sender_thread(void* p) {
  closed_sender_arg_t* arg = (closed_sender_arg_t*)p;
  ctm_val_t s = ctm_string_from_cstr("will-be-dropped-on-close");
  ctm_val_t sr = ctm_op_channelSend(arg->tx, s, CTM_IO);
  arg->got_closed = ctm_ctor_matches(ctm_proj(sr, 0), CTM_TAG_KIND_INT, 0, NULL, "Closed", NULL);
  ctm_dec(sr);
  return NULL;
}

typedef struct {
  ctm_val_t rx;
  bool got_closed;
} closed_receiver_arg_t;

static void* closed_receiver_thread(void* p) {
  closed_receiver_arg_t* arg = (closed_receiver_arg_t*)p;
  ctm_val_t rr = ctm_op_channelRecv(arg->rx, CTM_IO);
  arg->got_closed = ctm_ctor_matches(ctm_proj(rr, 0), CTM_TAG_KIND_INT, 0, NULL, "Closed", NULL);
  ctm_dec(rr);
  return NULL;
}

static _Atomic int mt_inner_global_calls = 0;
static _Atomic int mt_outer_global_calls = 0;

static ctm_val_t mt_inner_global_init(void) {
  atomic_fetch_add_explicit(&mt_inner_global_calls, 1, memory_order_relaxed);
  return ctm_string_from_cstr("inner-mt-global");
}

static ctm_global_cell_t mt_inner_global_cell = {
  .name = "test:mt_inner",
  .init_fn = mt_inner_global_init,
  .state = 0,
  .value = CTM_NULL_SLOT
};

static ctm_val_t mt_outer_global_init(void) {
  atomic_fetch_add_explicit(&mt_outer_global_calls, 1, memory_order_relaxed);
  ctm_val_t inner = ctm_global_get(&mt_inner_global_cell);
  return ctm_alloc_record(1, &inner);
}

static ctm_global_cell_t mt_outer_global_cell = {
  .name = "test:mt_outer",
  .init_fn = mt_outer_global_init,
  .state = 0,
  .value = CTM_NULL_SLOT
};

static void* mt_global_and_rng_worker(void* p) {
  ctm_val_t* out = (ctm_val_t*)p;
  ctm_val_t g = ctm_global_get(&mt_outer_global_cell);
  assert_str_eq(ctm_proj(g, 0), "inner-mt-global");
  for (int i = 0; i < 20; i++) {
    ctm_val_t r = ctm_op_osRandomInt(ctm_make_small_int(1), ctm_make_small_int(100), CTM_IO);
    int64_t rv = ctm_small_int_val(ctm_proj(r, 0));
    assert(rv >= 1 && rv <= 100);
    ctm_dec(r);
  }
  *out = g;
  return NULL;
}

static void test_concurrency_and_mt_core(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* 1. Actor sum with 50 messages (> default mailbox capacity 16 -> exercises backpressure). */
  ctm_val_t zero = ctm_make_small_int(0);
  ctm_val_t init_st = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "Count", NULL, 1, &zero);
  ctm_val_t handler = ctm_alloc_closure(actor_sum_handler_apply, 3, 0, NULL);
  ctm_val_t sp = ctm_op_spawn(init_st, handler, CTM_IO);
  assert(ctm_proj(sp, 0) == CTM_IO);
  ctm_val_t actor = ctm_proj(sp, 1);
  ctm_val_t join = ctm_proj(sp, 2);
  ctm_inc(actor, 1);
  ctm_inc(join, 1);
  ctm_dec(sp);

  ctm_val_t fa = ctm_format_value(actor);
  ctm_val_t fj = ctm_format_value(join);
  assert_str_eq(fa, "#<actor>");
  assert_str_eq(fj, "#<join>");
  ctm_dec(fa);
  ctm_dec(fj);

  for (int i = 1; i <= 50; i++) {
    ctm_val_t iv = ctm_make_small_int(i);
    ctm_val_t msg = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "Count", NULL, 1, &iv);
    ctm_val_t sr = ctm_op_actorSend(actor, msg, CTM_IO);
    assert(ctm_ctor_matches(ctm_proj(sr, 0), CTM_TAG_KIND_INT, 1, NULL, "Sent", NULL));
    ctm_dec(sr);
  }
  ctm_val_t jr = ctm_op_actorJoin(join, CTM_IO);
  assert(ctm_small_int_val(ctm_ctor_slot(ctm_proj(jr, 0), 0)) == 50 * 51 / 2);
  ctm_dec(jr);

  /* Sending after actor stopped returns Closed(msg) without leaking msg. */
  ctm_val_t late_s = ctm_string_from_cstr("late-msg");
  ctm_val_t late_r = ctm_op_actorSend(actor, late_s, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(late_r, 0), CTM_TAG_KIND_INT, 0, NULL, "Closed", NULL));
  assert_str_eq(ctm_ctor_slot(ctm_proj(late_r, 0), 0), "late-msg");
  ctm_dec(late_r);
  ctm_dec(actor);

  /* 2. actorStop wakes a sender blocked on a full mailbox with Closed(msg). */
  ctm_val_t gate_ch = ctm_op_channel(ctm_make_small_nat(0), CTM_IO);
  ctm_val_t gate_tx = ctm_proj(gate_ch, 0);
  ctm_val_t gate_rx = ctm_proj(gate_ch, 1);
  ctm_inc(gate_tx, 1);
  ctm_inc(gate_rx, 1);
  ctm_dec(gate_ch);

  ctm_val_t gst_slots[2] = { ctm_make_small_int(0), gate_rx };
  ctm_val_t gst = ctm_alloc_record(2, gst_slots);
  ctm_val_t ghandler = ctm_alloc_closure(actor_gated_handler_apply, 3, 0, NULL);
  ctm_val_t gsp = ctm_op_spawn(gst, ghandler, CTM_IO);
  ctm_val_t gactor = ctm_proj(gsp, 1);
  ctm_val_t gjoin = ctm_proj(gsp, 2);
  ctm_inc(gactor, 1);
  ctm_inc(gjoin, 1);
  ctm_dec(gsp);

  /* First message enters handler and blocks on gate_rx; next 16 fill mailbox. */
  for (int i = 0; i < 17; i++) {
    ctm_val_t m = ctm_string_from_cstr("fill");
    ctm_val_t sr = ctm_op_actorSend(gactor, m, CTM_IO);
    assert(ctm_ctor_matches(ctm_proj(sr, 0), CTM_TAG_KIND_INT, 1, NULL, "Sent", NULL));
    ctm_dec(sr);
  }
  ctm_mark_shared(gactor);
  ctm_inc(gactor, 1);
  blocked_actor_send_arg_t bsa = { .actor = gactor, .got_closed = false };
  pthread_t bsa_tid;
  assert(pthread_create(&bsa_tid, NULL, blocked_actor_send_thread, &bsa) == 0);
  /* Stop actor while mailbox is full so blocked sender wakes with Closed(msg). */
  struct timespec pause_ts = { .tv_sec = 0, .tv_nsec = 20000000L };
  (void)nanosleep(&pause_ts, NULL);
  assert(ctm_op_actorStop(gactor, CTM_IO) == CTM_IO);
  assert(pthread_join(bsa_tid, NULL) == 0);
  assert(bsa.got_closed);

  /* Unblock gate so actor finishes draining the 16 queued messages. */
  ctm_val_t gsend = ctm_op_channelSend(gate_tx, ctm_make_small_int(1), CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(gsend, 0), CTM_TAG_KIND_INT, 1, NULL, "Sent", NULL));
  ctm_dec(gsend);

  ctm_val_t gjr = ctm_op_actorJoin(gjoin, CTM_IO);
  assert(ctm_small_int_val(ctm_proj(ctm_proj(gjr, 0), 0)) == 17);
  ctm_dec(gjr);
  ctm_dec(gactor);

  /* 3. Unconsumed Join handle freed via ctm_dec joins actor and frees state cleanly. */
  ctm_val_t drop_st = ctm_string_from_cstr("unconsumed-join-state");
  ctm_val_t drop_h = ctm_alloc_closure(actor_sum_handler_apply, 3, 0, NULL);
  ctm_val_t drop_sp = ctm_op_spawn(drop_st, drop_h, CTM_IO);
  ctm_dec(drop_sp);

  /* 4. Bounded channel: dropped tx preserves buffered messages for rx drain before Closed. */
  ctm_val_t ch = ctm_op_channel(ctm_make_small_nat(4), CTM_IO);
  ctm_val_t tx = ctm_proj(ch, 0);
  ctm_val_t rx = ctm_proj(ch, 1);
  ctm_inc(tx, 1);
  ctm_inc(rx, 1);
  ctm_dec(ch);

  ctm_val_t ftx = ctm_format_value(tx);
  ctm_val_t frx = ctm_format_value(rx);
  assert_str_eq(ftx, "#<sender>");
  assert_str_eq(frx, "#<receiver>");
  ctm_dec(ftx);
  ctm_dec(frx);

  const char* msgs[3] = { "m1", "m2", "m3" };
  for (int i = 0; i < 3; i++) {
    ctm_val_t s = ctm_string_from_cstr(msgs[i]);
    ctm_val_t sr = ctm_op_channelSend(tx, s, CTM_IO);
    assert(ctm_ctor_matches(ctm_proj(sr, 0), CTM_TAG_KIND_INT, 1, NULL, "Sent", NULL));
    tx = ctm_proj(sr, 1);
    ctm_inc(tx, 1);
    ctm_dec(sr);
  }
  /* Close and drop tx BEFORE receiving any message! */
  ctm_release(tx);
  ctm_dec(tx);

  for (int i = 0; i < 3; i++) {
    ctm_val_t rr = ctm_op_channelRecv(rx, CTM_IO);
    assert(ctm_ctor_matches(ctm_proj(rr, 0), CTM_TAG_KIND_INT, 1, NULL, "Msg", NULL));
    assert_str_eq(ctm_ctor_slot(ctm_proj(rr, 0), 0), msgs[i]);
    rx = ctm_proj(rr, 1);
    ctm_inc(rx, 1);
    ctm_dec(rr);
  }
  ctm_val_t rr_eof = ctm_op_channelRecv(rx, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(rr_eof, 0), CTM_TAG_KIND_INT, 0, NULL, "Closed", NULL));
  ctm_dec(rr_eof);

  /* 5. Bounded channel: dropped rx wakes blocked sender and frees buffered messages on core release. */
  ctm_val_t ch_drop = ctm_op_channel(ctm_make_small_nat(1), CTM_IO);
  ctm_val_t dtx = ctm_proj(ch_drop, 0);
  ctm_val_t drx = ctm_proj(ch_drop, 1);
  ctm_inc(dtx, 1);
  ctm_inc(drx, 1);
  ctm_dec(ch_drop);

  ctm_val_t sr_fill = ctm_op_channelSend(dtx, ctm_string_from_cstr("buffered-unconsumed"), CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(sr_fill, 0), CTM_TAG_KIND_INT, 1, NULL, "Sent", NULL));
  dtx = ctm_proj(sr_fill, 1);
  ctm_inc(dtx, 1);
  ctm_dec(sr_fill);

  closed_sender_arg_t csa = { .tx = dtx, .got_closed = false };
  pthread_t csa_tid;
  assert(pthread_create(&csa_tid, NULL, closed_sender_thread, &csa) == 0);
  (void)nanosleep(&pause_ts, NULL);
  ctm_release(drx);
  ctm_dec(drx);
  assert(pthread_join(csa_tid, NULL) == 0);
  assert(csa.got_closed);

  /* 6. Rendezvous channel (cap == 0): 20 heap messages across threads + EOF Closed. */
  ctm_val_t rdv = ctm_op_channel(ctm_make_small_nat(0), CTM_IO);
  ctm_val_t rtx = ctm_proj(rdv, 0);
  ctm_val_t rrx = ctm_proj(rdv, 1);
  ctm_inc(rtx, 1);
  ctm_inc(rrx, 1);
  ctm_dec(rdv);

  rdv_sender_arg_t rsa = { .tx = rtx, .count = 20 };
  pthread_t rsa_tid;
  assert(pthread_create(&rsa_tid, NULL, rdv_sender_thread, &rsa) == 0);
  for (int i = 0; i < 20; i++) {
    char expected[32];
    (void)snprintf(expected, sizeof(expected), "rdv-%d", i);
    ctm_val_t rr = ctm_op_channelRecv(rrx, CTM_IO);
    assert(ctm_ctor_matches(ctm_proj(rr, 0), CTM_TAG_KIND_INT, 1, NULL, "Msg", NULL));
    assert_str_eq(ctm_ctor_slot(ctm_proj(rr, 0), 0), expected);
    rrx = ctm_proj(rr, 1);
    ctm_inc(rrx, 1);
    ctm_dec(rr);
  }
  ctm_val_t rdv_eof = ctm_op_channelRecv(rrx, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(rdv_eof, 0), CTM_TAG_KIND_INT, 0, NULL, "Closed", NULL));
  ctm_dec(rdv_eof);
  assert(pthread_join(rsa_tid, NULL) == 0);

  /* 7. Rendezvous channel close wakes blocked receiver and blocked sender cleanly. */
  ctm_val_t rdv2 = ctm_op_channel(ctm_make_small_nat(0), CTM_IO);
  ctm_val_t r2tx = ctm_proj(rdv2, 0);
  ctm_val_t r2rx = ctm_proj(rdv2, 1);
  ctm_inc(r2tx, 1);
  ctm_inc(r2rx, 1);
  ctm_dec(rdv2);
  closed_receiver_arg_t cra = { .rx = r2rx, .got_closed = false };
  pthread_t cra_tid;
  assert(pthread_create(&cra_tid, NULL, closed_receiver_thread, &cra) == 0);
  (void)nanosleep(&pause_ts, NULL);
  ctm_release(r2tx);
  ctm_dec(r2tx);
  assert(pthread_join(cra_tid, NULL) == 0);
  assert(cra.got_closed);

  ctm_val_t rdv3 = ctm_op_channel(ctm_make_small_nat(0), CTM_IO);
  ctm_val_t r3tx = ctm_proj(rdv3, 0);
  ctm_val_t r3rx = ctm_proj(rdv3, 1);
  ctm_inc(r3tx, 1);
  ctm_inc(r3rx, 1);
  ctm_dec(rdv3);
  closed_sender_arg_t csa3 = { .tx = r3tx, .got_closed = false };
  pthread_t csa3_tid;
  assert(pthread_create(&csa3_tid, NULL, closed_sender_thread, &csa3) == 0);
  (void)nanosleep(&pause_ts, NULL);
  ctm_release(r3rx);
  ctm_dec(r3rx);
  assert(pthread_join(csa3_tid, NULL) == 0);
  assert(csa3.got_closed);

  /* 8. Concurrent recursive lazy global init + thread-local PRNG under TSan. */
  pthread_t mt_tids[4];
  ctm_val_t mt_outs[4] = { 0, 0, 0, 0 };
  for (int i = 0; i < 4; i++) {
    assert(pthread_create(&mt_tids[i], NULL, mt_global_and_rng_worker, &mt_outs[i]) == 0);
  }
  for (int i = 0; i < 4; i++) {
    assert(pthread_join(mt_tids[i], NULL) == 0);
    assert(mt_outs[i] == mt_outs[0]);
  }
  assert(atomic_load_explicit(&mt_inner_global_calls, memory_order_relaxed) == 1);
  assert(atomic_load_explicit(&mt_outer_global_calls, memory_order_relaxed) == 1);

  ctm_conc_shutdown();
  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

typedef struct {
  ctm_val_t counter;
  ctm_val_t cas_counter;
  int iters;
} mt_atomic_worker_arg_t;

static void* mt_atomic_u64_worker(void* arg) {
  mt_atomic_worker_arg_t* a = (mt_atomic_worker_arg_t*)arg;
  ctm_val_t mo_relaxed = ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Relaxed", NULL, 0, NULL);
  ctm_val_t mo_acqrel = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "AcqRel", NULL, 0, NULL);
  for (int i = 0; i < a->iters; i++) {
    ctm_val_t fa = ctm_op_atomicU64FetchAdd(a->counter, ctm_make_small_int(1), mo_relaxed, CTM_IO);
    ctm_dec(fa);

    for (;;) {
      ctm_val_t ld = ctm_op_atomicU64Load(a->cas_counter, mo_relaxed, CTM_IO);
      ctm_val_t cur = ctm_proj(ld, 0);
      ctm_inc(cur, 1);
      ctm_dec(ld);
      uint64_t cur_u = ctm_int_to_u64_mod(cur);
      ctm_val_t next = ctm_int_from_u64(cur_u + 1ULL);
      ctm_val_t cas = ctm_op_atomicU64CompareExchange(
          a->cas_counter, cur, next, mo_acqrel, CTM_IO);
      bool ok = ctm_bool_val(ctm_proj(cas, 0));
      ctm_dec(cas);
      ctm_dec(cur);
      ctm_dec(next);
      if (ok) {
        break;
      }
    }
  }
  ctm_dec(mo_relaxed);
  ctm_dec(mo_acqrel);
  ctm_dec(a->counter);
  ctm_dec(a->cas_counter);
  return NULL;
}

typedef struct {
  ctm_val_t ready;
  uint64_t* payload;
} mt_atomic_pub_arg_t;

static void* mt_atomic_pub_producer(void* arg) {
  mt_atomic_pub_arg_t* a = (mt_atomic_pub_arg_t*)arg;
  ctm_val_t mo_acqrel = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "AcqRel", NULL, 0, NULL);
  *a->payload = UINT64_C(0xDEADBEEFCAFEBABE);
  ctm_val_t io = ctm_op_atomicBoolStore(a->ready, CTM_TRUE, mo_acqrel, CTM_IO);
  assert(io == CTM_IO);
  ctm_dec(mo_acqrel);
  ctm_dec(a->ready);
  return NULL;
}

static void test_atomics_and_mt_sync(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  ctm_val_t mo_acqrel = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "AcqRel", NULL, 0, NULL);
  ctm_val_t mo_relaxed = ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Relaxed", NULL, 0, NULL);
  ctm_val_t mo_seqcst = ctm_alloc_ctor(CTM_TAG_KIND_INT, 2, NULL, "SeqCst", NULL, 0, NULL);

  /* 1. Alignment, formatting, and single-threaded AtomicBool ops across all orders. */
  ctm_val_t br0 = ctm_op_atomicBoolNew(CTM_FALSE, CTM_IO);
  ctm_val_t ab = ctm_proj(br0, 0);
  ctm_inc(ab, 1);
  ctm_dec(br0);
  assert((((uintptr_t)ctm_as_ptr(ab)) & 63U) == 0U);
  ctm_val_t fab = ctm_format_value(ab);
  assert_str_eq(fab, "#<atomic-bool>");
  ctm_dec(fab);

  ctm_val_t bl0 = ctm_op_atomicBoolLoad(ab, mo_relaxed, CTM_IO);
  assert(ctm_proj(bl0, 0) == CTM_FALSE);
  ctm_dec(bl0);
  assert(ctm_op_atomicBoolStore(ab, CTM_TRUE, mo_acqrel, CTM_IO) == CTM_IO);
  ctm_val_t bl1 = ctm_op_atomicBoolLoad(ab, mo_seqcst, CTM_IO);
  assert(ctm_proj(bl1, 0) == CTM_TRUE);
  ctm_dec(bl1);

  ctm_val_t bcm = ctm_op_atomicBoolCompareExchange(ab, CTM_FALSE, CTM_FALSE, mo_acqrel, CTM_IO);
  assert(ctm_proj(bcm, 0) == CTM_FALSE && ctm_proj(bcm, 1) == CTM_TRUE);
  ctm_dec(bcm);
  ctm_val_t bch = ctm_op_atomicBoolCompareExchange(ab, CTM_TRUE, CTM_FALSE, mo_seqcst, CTM_IO);
  assert(ctm_proj(bch, 0) == CTM_TRUE && ctm_proj(bch, 1) == CTM_TRUE);
  ctm_dec(bch);
  ctm_val_t bl2 = ctm_op_atomicBoolLoad(ab, mo_acqrel, CTM_IO);
  assert(ctm_proj(bl2, 0) == CTM_FALSE);
  ctm_dec(bl2);

  /* 2. Alignment, formatting, wrapping UInt64 arithmetic, and CAS. */
  ctm_val_t max_u64 = ctm_int_from_u64(UINT64_MAX);
  ctm_val_t ur0 = ctm_op_atomicU64New(max_u64, CTM_IO);
  ctm_val_t au = ctm_proj(ur0, 0);
  ctm_inc(au, 1);
  ctm_dec(ur0);
  ctm_dec(max_u64);
  assert((((uintptr_t)ctm_as_ptr(au)) & 63U) == 0U);
  ctm_val_t fau = ctm_format_value(au);
  assert_str_eq(fau, "#<atomic-u64>");
  ctm_dec(fau);

  ctm_val_t ufa = ctm_op_atomicU64FetchAdd(au, ctm_make_small_int(3), mo_relaxed, CTM_IO);
  assert(ctm_int_to_u64_mod(ctm_proj(ufa, 0)) == UINT64_MAX);
  ctm_dec(ufa);
  ctm_val_t ufs = ctm_op_atomicU64FetchSub(au, ctm_make_small_int(5), mo_acqrel, CTM_IO);
  assert(ctm_int_to_u64_mod(ctm_proj(ufs, 0)) == 2ULL);
  ctm_dec(ufs);
  ctm_val_t ul1 = ctm_op_atomicU64Load(au, mo_seqcst, CTM_IO);
  assert(ctm_int_to_u64_mod(ctm_proj(ul1, 0)) == UINT64_MAX - 2ULL);
  ctm_dec(ul1);

  ctm_val_t exp_hit = ctm_int_from_u64(UINT64_MAX - 2ULL);
  ctm_val_t ucm = ctm_op_atomicU64CompareExchange(
      au, ctm_make_small_int(0), ctm_make_small_int(7), mo_acqrel, CTM_IO);
  assert(ctm_proj(ucm, 0) == CTM_FALSE);
  assert(ctm_int_to_u64_mod(ctm_proj(ucm, 1)) == UINT64_MAX - 2ULL);
  ctm_dec(ucm);
  ctm_val_t uch = ctm_op_atomicU64CompareExchange(
      au, exp_hit, ctm_make_small_int(99), mo_seqcst, CTM_IO);
  assert(ctm_proj(uch, 0) == CTM_TRUE);
  assert(ctm_int_to_u64_mod(ctm_proj(uch, 1)) == UINT64_MAX - 2ULL);
  ctm_dec(uch);
  ctm_dec(exp_hit);

  assert(ctm_op_atomicU64Store(au, ctm_make_small_int(0), mo_seqcst, CTM_IO) == CTM_IO);

  /* 3. Multithreaded AtomicU64 fetchAdd + CAS contention across 4 threads (TSan-verified). */
  ctm_val_t cas_r = ctm_op_atomicU64New(ctm_make_small_int(0), CTM_IO);
  ctm_val_t cas_u = ctm_proj(cas_r, 0);
  ctm_inc(cas_u, 1);
  ctm_dec(cas_r);

  ctm_mark_shared(au);
  ctm_mark_shared(cas_u);

  pthread_t tids[4];
  mt_atomic_worker_arg_t wargs[4];
  const int iters = 2000;
  for (int i = 0; i < 4; i++) {
    ctm_inc(au, 1);
    ctm_inc(cas_u, 1);
    wargs[i].counter = au;
    wargs[i].cas_counter = cas_u;
    wargs[i].iters = iters;
    assert(pthread_create(&tids[i], NULL, mt_atomic_u64_worker, &wargs[i]) == 0);
  }
  for (int i = 0; i < 4; i++) {
    assert(pthread_join(tids[i], NULL) == 0);
  }
  ctm_val_t final_fa = ctm_op_atomicU64Load(au, mo_seqcst, CTM_IO);
  ctm_val_t final_cas = ctm_op_atomicU64Load(cas_u, mo_seqcst, CTM_IO);
  assert(ctm_int_to_u64_mod(ctm_proj(final_fa, 0)) == (uint64_t)(4 * iters));
  assert(ctm_int_to_u64_mod(ctm_proj(final_cas, 0)) == (uint64_t)(4 * iters));
  ctm_dec(final_fa);
  ctm_dec(final_cas);
  ctm_dec(cas_u);
  ctm_dec(au);

  /* 4. Multithreaded AtomicBool release/acquire publication (non-atomic payload under TSan). */
  ctm_mark_shared(ab);
  ctm_inc(ab, 1);
  uint64_t shared_payload = 0ULL;
  mt_atomic_pub_arg_t parg = { .ready = ab, .payload = &shared_payload };
  pthread_t pub_tid;
  assert(pthread_create(&pub_tid, NULL, mt_atomic_pub_producer, &parg) == 0);
  for (;;) {
    ctm_val_t ld = ctm_op_atomicBoolLoad(ab, mo_acqrel, CTM_IO);
    bool is_ready = ctm_bool_val(ctm_proj(ld, 0));
    ctm_dec(ld);
    if (is_ready) {
      break;
    }
  }
  assert(shared_payload == UINT64_C(0xDEADBEEFCAFEBABE));
  assert(pthread_join(pub_tid, NULL) == 0);
  ctm_dec(ab);

  ctm_dec(mo_acqrel);
  ctm_dec(mo_relaxed);
  ctm_dec(mo_seqcst);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

/* Deeply nested recursive parJoin closure: env = [lo, hi] (SmallInt), returns sum_{i=lo..hi} i. */
static ctm_val_t par_range_sum_apply(const ctm_val_t* argv) {
  int64_t lo = ctm_small_int_val(argv[0]);
  int64_t hi = ctm_small_int_val(argv[1]);
  if (lo == hi) {
    return ctm_make_small_int(lo);
  }
  int64_t mid = lo + (hi - lo) / 2;
  ctm_val_t lenv[2] = { ctm_make_small_int(lo), ctm_make_small_int(mid) };
  ctm_val_t renv[2] = { ctm_make_small_int(mid + 1), ctm_make_small_int(hi) };
  ctm_val_t lfn = ctm_alloc_closure(par_range_sum_apply, 2, 2, lenv);
  ctm_val_t rfn = ctm_alloc_closure(par_range_sum_apply, 2, 2, renv);
  ctm_val_t jr = ctm_op_parJoin(lfn, rfn, CTM_IO);
  int64_t sum = ctm_small_int_val(ctm_proj(jr, 0)) + ctm_small_int_val(ctm_proj(jr, 1));
  ctm_dec(jr);
  return ctm_make_small_int(sum);
}

static ctm_val_t par_split1_left_apply(const ctm_val_t* argv) {
  ctm_val_t s = argv[0];
  ctm_val_t fmt = ctm_format_value(s);
  assert_str_eq(fmt, "#<mut-slice>");
  ctm_dec(fmt);
  ctm_val_t s1 = ctm_op_mutSliceSet(s, ctm_make_small_fin(0), ctm_string_from_cstr("a"));
  ctm_val_t s2 = ctm_op_mutSliceSet(s1, ctm_make_small_fin(1), ctm_string_from_cstr("b"));
  ctm_val_t g = ctm_op_mutSliceGet(s2, ctm_make_small_fin(1));
  return g;
}

static ctm_val_t par_split1_right_apply(const ctm_val_t* argv) {
  ctm_val_t s = argv[0];
  ctm_val_t s1 = ctm_op_mutSliceSet(s, ctm_make_small_fin(0), ctm_string_from_cstr("c"));
  ctm_val_t sw = ctm_op_mutSliceSwap(s1, ctm_make_small_fin(1), ctm_string_from_cstr("d"));
  return sw;
}

static ctm_val_t par_split2_left_apply(const ctm_val_t* argv) {
  ctm_val_t s = argv[0];
  ctm_val_t g0 = ctm_op_mutSliceGet(s, ctm_make_small_fin(0));
  ctm_val_t v0 = ctm_proj(g0, 0);
  ctm_val_t s1 = ctm_proj(g0, 1);
  ctm_inc(v0, 1);
  ctm_inc(s1, 1);
  ctm_dec(g0);
  ctm_val_t suf = ctm_string_from_cstr("1");
  ctm_val_t next0 = ctm_op_concatString(v0, suf);
  ctm_dec(v0);
  ctm_dec(suf);
  ctm_val_t s2 = ctm_op_mutSliceSet(s1, ctm_make_small_fin(0), next0);
  ctm_val_t sw = ctm_op_mutSliceSwap(s2, ctm_make_small_fin(1), ctm_string_from_cstr("B"));
  return sw;
}

static ctm_val_t par_split2_right_apply(const ctm_val_t* argv) {
  ctm_val_t s = argv[0];
  ctm_val_t g0 = ctm_op_mutSliceGet(s, ctm_make_small_fin(0));
  ctm_val_t v0 = ctm_proj(g0, 0);
  ctm_val_t s1 = ctm_proj(g0, 1);
  ctm_inc(v0, 1);
  ctm_inc(s1, 1);
  ctm_dec(g0);
  ctm_val_t g1 = ctm_op_mutSliceGet(s1, ctm_make_small_fin(1));
  ctm_val_t v1 = ctm_proj(g1, 0);
  ctm_val_t s2 = ctm_proj(g1, 1);
  ctm_inc(v1, 1);
  ctm_inc(s2, 1);
  ctm_dec(g1);
  ctm_val_t joined = ctm_op_concatString(v0, v1);
  ctm_dec(v0);
  ctm_dec(v1);
  ctm_val_t s3 = ctm_op_mutSliceSet(s2, ctm_make_small_fin(0), ctm_string_from_cstr("C2"));
  ctm_val_t s4 = ctm_op_mutSliceSet(s3, ctm_make_small_fin(1), ctm_string_from_cstr("D3"));
  ctm_val_t slots[2] = { joined, s4 };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t par_for_init_apply(const ctm_val_t* argv) {
  ctm_val_t init_counter = argv[0];
  ctm_val_t mo = ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Relaxed", NULL, 0, NULL);
  ctm_val_t fa = ctm_op_atomicU64FetchAdd(init_counter, ctm_make_small_int(1), mo, CTM_IO);
  ctm_dec(fa);
  ctm_dec(mo);
  ctm_dec(init_counter);
  return ctm_make_small_int(0);
}

static ctm_val_t par_for_step_apply(const ctm_val_t* argv) {
  ctm_val_t step_counter = argv[0];
  ctm_val_t acc = argv[1];
  ctm_val_t blk = argv[2];
  ctm_val_t mo = ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Relaxed", NULL, 0, NULL);
  ctm_val_t fa = ctm_op_atomicU64FetchAdd(step_counter, ctm_make_small_int(1), mo, CTM_IO);
  ctm_dec(fa);
  ctm_dec(mo);
  ctm_dec(step_counter);
  int64_t next = ctm_small_int_val(acc) + (int64_t)ctm_small_fin_val(blk) + 1;
  return ctm_make_small_int(next);
}

static void test_par_threadpool(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* 1. Deeply nested recursive parJoin (depth 5 = 32 leaves, sum 1..32 = 528). */
  ctm_val_t top_env[2] = { ctm_make_small_int(1), ctm_make_small_int(32) };
  ctm_val_t top_fn = ctm_alloc_closure(par_range_sum_apply, 2, 2, top_env);
  ctm_val_t top_res = ctm_call_indirect(top_fn, 0, NULL);
  ctm_dec(top_fn);
  assert(ctm_small_int_val(top_res) == 528);

  /* 2. Two consecutive parSplit calls with heap Strings and uniqueness restoration. */
  ctm_val_t init_s = ctm_string_from_cstr("init");
  ctm_val_t arr0 = ctm_op_mutArrayNew(ctm_make_small_nat(4), init_s);
  ctm_dec(init_s);

  ctm_val_t s1_l = ctm_alloc_closure(par_split1_left_apply, 1, 0, NULL);
  ctm_val_t s1_r = ctm_alloc_closure(par_split1_right_apply, 1, 0, NULL);
  ctm_val_t sp1 = ctm_op_parSplit(
      ctm_make_small_nat(2), ctm_make_small_nat(2), arr0, s1_l, s1_r, CTM_IO);
  assert_str_eq(ctm_proj(sp1, 1), "b");
  assert_str_eq(ctm_proj(sp1, 2), "init");
  assert(ctm_proj(sp1, 3) == CTM_IO);
  ctm_val_t arr1 = ctm_proj(sp1, 0);
  ctm_inc(arr1, 1);
  ctm_dec(sp1);

  /* Verify uniqueness and CTM_FLAG_SHARED clearance after parSplit! */
  uint64_t rf_after_sp1 = atomic_load_explicit(&ctm_as_ptr(arr1)->rc_flags, memory_order_relaxed);
  assert((rf_after_sp1 & CTM_FLAG_SHARED) == 0ULL);
  assert((rf_after_sp1 & CTM_RC_MASK) == 1ULL);

  ctm_val_t s2_l = ctm_alloc_closure(par_split2_left_apply, 1, 0, NULL);
  ctm_val_t s2_r = ctm_alloc_closure(par_split2_right_apply, 1, 0, NULL);
  ctm_val_t sp2 = ctm_op_parSplit(
      ctm_make_small_nat(2), ctm_make_small_nat(2), arr1, s2_l, s2_r, CTM_IO);
  assert_str_eq(ctm_proj(sp2, 1), "b");
  assert_str_eq(ctm_proj(sp2, 2), "cd");
  ctm_val_t arr2 = ctm_proj(sp2, 0);
  ctm_inc(arr2, 1);
  ctm_dec(sp2);

  uint64_t rf_after_sp2 = atomic_load_explicit(&ctm_as_ptr(arr2)->rc_flags, memory_order_relaxed);
  assert((rf_after_sp2 & CTM_FLAG_SHARED) == 0ULL);

  ctm_val_t frozen = ctm_op_mutArrayFreeze(arr2);
  ctm_val_t ffmt = ctm_format_value(frozen);
  assert_str_eq(ffmt, "[\"a1\", \"B\", \"C2\", \"D3\"]");
  ctm_dec(ffmt);
  ctm_dec(frozen);

  /* 3. parForBlocks: numBlocks == 0 (never calls initWorker) & numBlocks == 64. */
  ctm_val_t mo_seq = ctm_alloc_ctor(CTM_TAG_KIND_INT, 2, NULL, "SeqCst", NULL, 0, NULL);
  ctm_val_t ic_rec = ctm_op_atomicU64New(ctm_make_small_int(0), CTM_IO);
  ctm_val_t init_cnt = ctm_proj(ic_rec, 0);
  ctm_inc(init_cnt, 1);
  ctm_dec(ic_rec);

  ctm_val_t sc_rec = ctm_op_atomicU64New(ctm_make_small_int(0), CTM_IO);
  ctm_val_t step_cnt = ctm_proj(sc_rec, 0);
  ctm_inc(step_cnt, 1);
  ctm_dec(sc_rec);

  ctm_inc(init_cnt, 1);
  ctm_val_t init_fn = ctm_alloc_closure(par_for_init_apply, 1, 1, &init_cnt);
  ctm_inc(step_cnt, 1);
  ctm_val_t step_fn = ctm_alloc_closure(par_for_step_apply, 3, 1, &step_cnt);

  ctm_val_t zres = ctm_op_parForBlocks(ctm_make_small_nat(0), init_fn, step_fn, CTM_IO);
  assert(ctm_ctor_matches(ctm_proj(zres, 0), CTM_TAG_KIND_INT, 1, NULL, "Nil", NULL));
  ctm_dec(zres);
  ctm_val_t ic0 = ctm_op_atomicU64Load(init_cnt, mo_seq, CTM_IO);
  assert(ctm_int_to_u64_mod(ctm_proj(ic0, 0)) == 0ULL);
  ctm_dec(ic0);

  ctm_val_t fres = ctm_op_parForBlocks(ctm_make_small_nat(64), init_fn, step_fn, CTM_IO);
  ctm_val_t cur = ctm_proj(fres, 0);
  int64_t worker_sum = 0;
  int worker_count = 0;
  while (ctm_ctor_matches(cur, CTM_TAG_KIND_INT, 0, NULL, "Cons", NULL)) {
    worker_sum += ctm_small_int_val(ctm_ctor_slot(cur, 0));
    worker_count++;
    cur = ctm_ctor_slot(cur, 1);
  }
  assert(ctm_ctor_matches(cur, CTM_TAG_KIND_INT, 1, NULL, "Nil", NULL));
  assert(worker_count >= 1);
  assert(worker_sum == (64 * 65) / 2);
  ctm_dec(fres);

  ctm_val_t ic1 = ctm_op_atomicU64Load(init_cnt, mo_seq, CTM_IO);
  ctm_val_t sc1 = ctm_op_atomicU64Load(step_cnt, mo_seq, CTM_IO);
  assert(ctm_int_to_u64_mod(ctm_proj(ic1, 0)) == (uint64_t)worker_count);
  assert(ctm_int_to_u64_mod(ctm_proj(sc1, 0)) == 64ULL);
  ctm_dec(ic1);
  ctm_dec(sc1);

  ctm_dec(init_fn);
  ctm_dec(step_fn);
  ctm_dec(init_cnt);
  ctm_dec(step_cnt);
  ctm_dec(mo_seq);

  /* 4. Shutdown + lazy restart idempotence check. */
  ctm_conc_shutdown();
  ctm_conc_shutdown();
  ctm_val_t re_env[2] = { ctm_make_small_int(1), ctm_make_small_int(8) };
  ctm_val_t re_fn = ctm_alloc_closure(par_range_sum_apply, 2, 2, re_env);
  ctm_val_t re_res = ctm_call_indirect(re_fn, 0, NULL);
  ctm_dec(re_fn);
  assert(ctm_small_int_val(re_res) == 36);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

static ctm_val_t par_wait_bool_and_set_apply(const ctm_val_t* argv) {
  /* env: [wait_flag, set_flag] */
  ctm_val_t wait_flag = argv[0];
  ctm_val_t set_flag = argv[1];
  ctm_val_t mo = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "AcqRel", NULL, 0, NULL);
  for (;;) {
    ctm_val_t ld = ctm_op_atomicBoolLoad(wait_flag, mo, CTM_IO);
    bool ready = ctm_bool_val(ctm_proj(ld, 0));
    ctm_dec(ld);
    if (ready) {
      break;
    }
  }
  assert(ctm_op_atomicBoolStore(set_flag, CTM_TRUE, mo, CTM_IO) == CTM_IO);
  ctm_dec(mo);
  ctm_dec(wait_flag);
  ctm_dec(set_flag);
  return ctm_make_small_int(10);
}

static ctm_val_t par_inner_left_wait_apply(const ctm_val_t* argv) {
  /* env: [inner_right_done] */
  ctm_val_t flag = argv[0];
  ctm_val_t mo = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "AcqRel", NULL, 0, NULL);
  for (;;) {
    ctm_val_t ld = ctm_op_atomicBoolLoad(flag, mo, CTM_IO);
    bool ready = ctm_bool_val(ctm_proj(ld, 0));
    ctm_dec(ld);
    if (ready) {
      break;
    }
  }
  ctm_dec(mo);
  ctm_dec(flag);
  return ctm_make_small_int(30);
}

static ctm_val_t par_inner_right_signal_apply(const ctm_val_t* argv) {
  /* env: [inner_right_done] */
  ctm_val_t flag = argv[0];
  ctm_val_t mo = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "AcqRel", NULL, 0, NULL);
  assert(ctm_op_atomicBoolStore(flag, CTM_TRUE, mo, CTM_IO) == CTM_IO);
  ctm_dec(mo);
  ctm_dec(flag);
  return ctm_make_small_int(2);
}

static ctm_val_t par_outer_right_nested_apply(const ctm_val_t* argv) {
  /* env: [outer_right_started, outer_left_done] */
  ctm_val_t started = argv[0];
  ctm_val_t left_done = argv[1];
  ctm_val_t mo = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "AcqRel", NULL, 0, NULL);
  assert(ctm_op_atomicBoolStore(started, CTM_TRUE, mo, CTM_IO) == CTM_IO);
  for (;;) {
    ctm_val_t ld = ctm_op_atomicBoolLoad(left_done, mo, CTM_IO);
    bool ready = ctm_bool_val(ctm_proj(ld, 0));
    ctm_dec(ld);
    if (ready) {
      break;
    }
  }
  /* Let the main thread park on done_cv before submitting the nested task. */
  struct timespec ts = { .tv_sec = 0, .tv_nsec = 2000000L };
  (void)nanosleep(&ts, NULL);

  ctm_val_t ir_rec = ctm_op_atomicBoolNew(CTM_FALSE, CTM_IO);
  ctm_val_t inner_done = ctm_proj(ir_rec, 0);
  ctm_inc(inner_done, 1);
  ctm_dec(ir_rec);

  ctm_inc(inner_done, 1);
  ctm_val_t il_fn = ctm_alloc_closure(par_inner_left_wait_apply, 1, 1, &inner_done);
  ctm_val_t ir_fn = ctm_alloc_closure(par_inner_right_signal_apply, 1, 1, &inner_done);
  ctm_val_t inner = ctm_op_parJoin(il_fn, ir_fn, CTM_IO);
  int64_t sum = ctm_small_int_val(ctm_proj(inner, 0)) + ctm_small_int_val(ctm_proj(inner, 1));
  ctm_dec(inner);
  ctm_dec(mo);
  ctm_dec(started);
  ctm_dec(left_done);
  return ctm_make_small_int(sum);
}

static void test_par_await_wakeup_under_busy_workers(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  ctm_conc_shutdown();

  const char* prev_env = getenv("CTM_NUM_THREADS");
  char saved_env[64];
  bool had_env = false;
  if (prev_env != NULL) {
    (void)snprintf(saved_env, sizeof(saved_env), "%s", prev_env);
    had_env = true;
  }
  assert(setenv("CTM_NUM_THREADS", "2", 1) == 0);

  ctm_val_t st_rec = ctm_op_atomicBoolNew(CTM_FALSE, CTM_IO);
  ctm_val_t started = ctm_proj(st_rec, 0);
  ctm_inc(started, 1);
  ctm_dec(st_rec);

  ctm_val_t ld_rec = ctm_op_atomicBoolNew(CTM_FALSE, CTM_IO);
  ctm_val_t left_done = ctm_proj(ld_rec, 0);
  ctm_inc(left_done, 1);
  ctm_dec(ld_rec);

  ctm_inc(started, 1);
  ctm_inc(left_done, 1);
  ctm_val_t lenv[2] = { started, left_done };
  ctm_val_t renv[2] = { started, left_done };
  ctm_val_t lfn = ctm_alloc_closure(par_wait_bool_and_set_apply, 2, 2, lenv);
  ctm_val_t rfn = ctm_alloc_closure(par_outer_right_nested_apply, 2, 2, renv);

  /* With 2 threads total, outer_left exits first and main parks on done_cv;
     outer_right (on the only worker) submits an inner parJoin whose left spins
     on inner_right. ctm_par_submit must wake main on done_cv to steal inner_right. */
  ctm_val_t outer = ctm_op_parJoin(lfn, rfn, CTM_IO);
  assert(ctm_small_int_val(ctm_proj(outer, 0)) == 10);
  assert(ctm_small_int_val(ctm_proj(outer, 1)) == 32);
  ctm_dec(outer);

  ctm_conc_shutdown();
  if (had_env) {
    assert(setenv("CTM_NUM_THREADS", saved_env, 1) == 0);
  } else {
    assert(unsetenv("CTM_NUM_THREADS") == 0);
  }

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

static void test_unboxed_scalar_and_simd(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* Bit-exact float literal helpers preserve -0.0, Inf, and NaN payloads */
  uint64_t neg0_f64_bits = UINT64_C(0x8000000000000000);
  double neg0_f64 = ctm_f64_from_bits(neg0_f64_bits);
  assert(neg0_f64 == 0.0 && signbit(neg0_f64));
  uint64_t nan_f64_bits = UINT64_C(0x7ff8000000001234);
  double nan_f64 = ctm_f64_from_bits(nan_f64_bits);
  assert(isnan(nan_f64));
  uint64_t rt_f64_bits = 0ULL;
  memcpy(&rt_f64_bits, &nan_f64, sizeof(rt_f64_bits));
  assert(rt_f64_bits == nan_f64_bits);

  uint32_t neg0_f32_bits = 0x80000000U;
  float neg0_f32 = ctm_f32_from_bits(neg0_f32_bits);
  assert(neg0_f32 == 0.0f && signbit(neg0_f32));
  uint32_t nan_f32_bits = 0x7fc00123U;
  float nan_f32 = ctm_f32_from_bits(nan_f32_bits);
  assert(isnan(nan_f32));
  uint32_t rt_f32_bits = 0U;
  memcpy(&rt_f32_bits, &nan_f32, sizeof(rt_f32_bits));
  assert(rt_f32_bits == nan_f32_bits);

  /* Box/unbox round-trips for scalars, bool, char, masks */
  assert(ctm_unbox_bool(ctm_box_bool(true)) == true);
  assert(ctm_unbox_bool(ctm_box_bool(false)) == false);
  assert(ctm_unbox_char(ctm_box_char(0x1F600U)) == 0x1F600U);
  assert(ctm_unbox_i8(ctm_box_i8(INT8_MIN)) == INT8_MIN);
  assert(ctm_unbox_i16(ctm_box_i16(INT16_MIN)) == INT16_MIN);
  assert(ctm_unbox_i32(ctm_box_i32(INT32_MIN)) == INT32_MIN);
  assert(ctm_unbox_u8(ctm_box_u8(UINT8_MAX)) == UINT8_MAX);
  assert(ctm_unbox_u16(ctm_box_u16(UINT16_MAX)) == UINT16_MAX);
  assert(ctm_unbox_u32(ctm_box_u32(UINT32_MAX)) == UINT32_MAX);

  ctm_val_t bi64 = ctm_box_i64(INT64_MIN);
  assert(ctm_unbox_i64(bi64) == INT64_MIN);
  ctm_dec(bi64);
  ctm_val_t bu64 = ctm_box_u64(UINT64_MAX);
  assert(ctm_unbox_u64(bu64) == UINT64_MAX);
  ctm_dec(bu64);
  ctm_val_t bf32 = ctm_box_f32(-3.25f);
  assert(ctm_unbox_f32(bf32) == -3.25f);
  ctm_dec(bf32);
  ctm_val_t bf64 = ctm_box_f64(neg0_f64);
  double ubf64 = ctm_unbox_f64(bf64);
  assert(ubf64 == 0.0 && signbit(ubf64));
  ctm_dec(bf64);

  assert(ctm_unbox_mask16(ctm_box_mask16(0xA55AU)) == 0xA55AU);
  assert(ctm_unbox_mask4(ctm_box_mask4(0xDU)) == 0xDU);
  assert(ctm_unbox_mask2(ctm_box_mask2(0x2U)) == 0x2U);

  /* UB-free unboxed fixed-width scalar arithmetic and bit edges */
  assert(ctm_u_addInt8(127, 1) == -128);
  assert(ctm_u_negInt8(-128) == -128);
  assert(ctm_u_divInt8(-128, -1) == -128);
  assert(ctm_u_modInt8(-128, -1) == 0);
  assert(ctm_u_mulUInt16(UINT16_MAX, UINT16_MAX) == 1U);
  assert(ctm_u_mulInt16(INT16_MIN, -1) == INT16_MIN);
  assert(ctm_u_addInt64(INT64_MAX, 1) == INT64_MIN);
  assert(ctm_u_negInt64(INT64_MIN) == INT64_MIN);
  assert(ctm_u_divInt64(INT64_MIN, -1) == INT64_MIN);
  assert(ctm_u_modInt64(INT64_MIN, -1) == 0);
  assert(ctm_u_shlInt64(1, 64U) == 0);
  assert(ctm_u_shrInt64(-1, 64U) == 0);
  assert(ctm_u_sarInt64(-1, 64U) == -1);
  assert(ctm_u_sarInt64(123, 64U) == 0);
  assert(ctm_u_rotlUInt64(UINT64_C(0x8000000000000001), 1U) == UINT64_C(3));
  assert(ctm_u_rotrUInt64(UINT64_C(0x8000000000000001), 1U) == UINT64_C(0xC000000000000000));
  assert(ctm_u_popcountUInt64(UINT64_MAX) == 64U);
  assert(ctm_u_clzUInt64(0ULL) == 64U);
  assert(ctm_u_ctzUInt64(0ULL) == 64U);
  assert(ctm_u_charIsDigit('7') && !ctm_u_charIsDigit('a'));
  assert(ctm_u_charIsAlpha('Z') && ctm_u_charIsSpace('\n'));
  assert(ctm_u_charToUpper('g') == 'G' && ctm_u_charToLower('G') == 'g');

  /* Float bit round-trip & rounding */
  ctm_val_t fbits = ctm_u_floatToBits(neg0_f64);
  double fback = ctm_u_bitsToFloat(fbits);
  assert(fback == 0.0 && signbit(fback));
  ctm_dec(fbits);
  ctm_val_t flr = ctm_u_floatFloor(-1.5);
  assert(ctm_small_int_val(flr) == -2);
  ctm_dec(flr);

  /* Unboxed Vec16u8 + Mask16 */
  ctm_v16u8_t u8a = ctm_u_vec16u8Splat(0x0FU);
  ctm_v16u8_t u8b = ctm_u_vec16u8WithLane(u8a, ctm_make_small_fin(5), 0xF0U);
  assert(ctm_u_vec16u8LaneAt(u8b, ctm_make_small_fin(5)) == 0xF0U);
  assert(ctm_u_vec16u8LaneAt(ctm_u_vec16u8BitXor(u8a, u8b), ctm_make_small_fin(5)) == 0xFFU);
  uint16_t m16 = ctm_u_vec16u8CmpLt(u8a, u8b);
  assert(m16 == (uint16_t)(1U << 5));
  assert(ctm_u_mask16Any(m16) && !ctm_u_mask16All(m16));
  assert(ctm_u_mask16ToBitmask(m16) == (1U << 5));
  ctm_v16u8_t u8sel = ctm_u_vec16u8Select(m16, u8b, u8a);
  assert(ctm_u_vec16u8LaneAt(u8sel, ctm_make_small_fin(5)) == 0xF0U);
  ctm_val_t bv16 = ctm_box_v16u8(u8sel);
  ctm_v16u8_t u8rt = ctm_unbox_v16u8(bv16);
  assert(ctm_u_mask16All(ctm_u_vec16u8CmpEq(u8sel, u8rt)));
  ctm_dec(bv16);

  /* Unboxed Vec4f32 + Mask4 (including NaN / -0.0 min/max and FMA) */
  ctm_v4f32_t f32a = ctm_u_vec4f32From4(1.0f, -0.0f, nan_f32, 4.0f);
  ctm_v4f32_t f32b = ctm_u_vec4f32From4(2.0f, +0.0f, 3.0f, nan_f32);
  ctm_v4f32_t f32min = ctm_u_vec4f32Min(f32a, f32b);
  ctm_v4f32_t f32max = ctm_u_vec4f32Max(f32a, f32b);
  assert(ctm_u_vec4f32LaneAt(f32min, ctm_make_small_fin(0)) == 1.0f);
  assert(signbit(ctm_u_vec4f32LaneAt(f32min, ctm_make_small_fin(1))));
  assert(ctm_u_vec4f32LaneAt(f32min, ctm_make_small_fin(2)) == 3.0f);
  assert(ctm_u_vec4f32LaneAt(f32min, ctm_make_small_fin(3)) == 4.0f);
  assert(!signbit(ctm_u_vec4f32LaneAt(f32max, ctm_make_small_fin(1))));
  assert(ctm_u_vec4f32LaneAt(f32max, ctm_make_small_fin(2)) == 3.0f);
  ctm_v4f32_t f32fma = ctm_u_vec4f32Fma(
      ctm_u_vec4f32From4(1.0f, 2.0f, 3.0f, 4.0f),
      ctm_u_vec4f32From4(5.0f, 6.0f, 7.0f, 8.0f),
      ctm_u_vec4f32Splat(1.0f));
  assert(ctm_u_vec4f32ReduceAdd(f32fma) == 74.0f);
  uint8_t m4 = ctm_u_vec4f32CmpLt(ctm_u_vec4f32From4(1.0f, 5.0f, 3.0f, 9.0f),
                                  ctm_u_vec4f32From4(2.0f, 4.0f, 3.0f, 10.0f));
  assert(m4 == 0x9U && ctm_u_mask4ToBitmask(m4) == 9U);
  ctm_val_t bv4f = ctm_box_v4f32(f32fma);
  assert(ctm_u_vec4f32ReduceAdd(ctm_unbox_v4f32(bv4f)) == 74.0f);
  ctm_dec(bv4f);

  /* Unboxed Vec2f64 + Mask2 */
  ctm_v2f64_t f64a = ctm_u_vec2f64From2(-0.0, nan_f64);
  ctm_v2f64_t f64b = ctm_u_vec2f64From2(+0.0, 9.0);
  ctm_v2f64_t f64min = ctm_u_vec2f64Min(f64a, f64b);
  assert(signbit(ctm_u_vec2f64LaneAt(f64min, ctm_make_small_fin(0))));
  assert(ctm_u_vec2f64LaneAt(f64min, ctm_make_small_fin(1)) == 9.0);
  ctm_v2f64_t f64fma = ctm_u_vec2f64Fma(
      ctm_u_vec2f64From2(2.0, 3.0),
      ctm_u_vec2f64From2(4.0, 5.0),
      ctm_u_vec2f64From2(1.0, 2.0));
  assert(ctm_u_vec2f64ReduceAdd(f64fma) == 26.0);
  ctm_val_t bv2d = ctm_box_v2f64(f64fma);
  assert(ctm_u_vec2f64ReduceAdd(ctm_unbox_v2f64(bv2d)) == 26.0);
  ctm_dec(bv2d);

  /* Unboxed Vec4i32 (wrapping UB-free) & Vec4u32 */
  ctm_v4i32_t i32a = ctm_u_vec4i32From4(INT32_MAX, INT32_MIN, -1, 10);
  ctm_v4i32_t i32b = ctm_u_vec4i32From4(1, -1, INT32_MIN, 20);
  ctm_v4i32_t i32sum = ctm_u_vec4i32Add(i32a, i32b);
  assert(ctm_u_vec4i32LaneAt(i32sum, ctm_make_small_fin(0)) == INT32_MIN);
  assert(ctm_u_vec4i32LaneAt(i32sum, ctm_make_small_fin(3)) == 30);
  ctm_v4i32_t i32prod = ctm_u_vec4i32Mul(i32a, i32b);
  assert(ctm_u_vec4i32LaneAt(i32prod, ctm_make_small_fin(1)) == INT32_MIN);
  assert(ctm_u_vec4i32ReduceAdd(ctm_u_vec4i32From4(INT32_MAX, 1, 0, 0)) == INT32_MIN);
  ctm_val_t bv4i = ctm_box_v4i32(i32sum);
  assert(ctm_u_mask4All(ctm_u_vec4i32CmpEq(i32sum, ctm_unbox_v4i32(bv4i))));
  ctm_dec(bv4i);

  ctm_v4u32_t u32a = ctm_u_vec4u32From4(UINT32_MAX, 10U, 20U, 30U);
  ctm_v4u32_t u32b = ctm_u_vec4u32From4(2U, 5U, 10U, 15U);
  ctm_v4u32_t u32sum = ctm_u_vec4u32Add(u32a, u32b);
  assert(ctm_u_vec4u32LaneAt(u32sum, ctm_make_small_fin(0)) == 1U);
  assert(ctm_u_vec4u32ReduceAdd(u32sum) == 91U);
  ctm_val_t bv4u = ctm_box_v4u32(u32sum);
  assert(ctm_u_mask4All(ctm_u_vec4u32CmpEq(u32sum, ctm_unbox_v4u32(bv4u))));
  ctm_dec(bv4u);

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

static ctm_val_t par_split_packed_u8_left(const ctm_val_t* argv) {
  ctm_val_t sl = argv[0];
  uint64_t sum = 0ULL;
  for (uint32_t i = 0; i < 17U; i++) {
    ctm_val_t g = ctm_op_mutSliceGet(sl, ctm_make_small_fin(i));
    uint8_t cur = ctm_unbox_u8(ctm_proj(g, 0));
    sl = ctm_proj(g, 1);
    ctm_inc(sl, 1);
    ctm_dec(g);
    uint8_t nv = (uint8_t)(cur + (uint8_t)i);
    sl = ctm_op_mutSliceSet(sl, ctm_make_small_fin(i), ctm_box_u8(nv));
    sum += (uint64_t)nv;
  }
  ctm_val_t slots[2] = { ctm_make_small_int((int64_t)sum), sl };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t par_split_packed_u8_right(const ctm_val_t* argv) {
  ctm_val_t sl = argv[0];
  uint64_t sum = 0ULL;
  for (uint32_t i = 0; i < 15U; i++) {
    ctm_val_t sw = ctm_op_mutSliceSwap(
        sl, ctm_make_small_fin(i), ctm_box_u8((uint8_t)(200U + i)));
    uint8_t old = ctm_unbox_u8(ctm_proj(sw, 0));
    sl = ctm_proj(sw, 1);
    ctm_inc(sl, 1);
    ctm_dec(sw);
    sum += (uint64_t)old;
  }
  ctm_val_t slots[2] = { ctm_make_small_int((int64_t)sum), sl };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t par_split_packed_u64_left(const ctm_val_t* argv) {
  ctm_val_t sl = argv[0];
  for (uint32_t i = 0; i < 8U; i++) {
    uint64_t v = UINT64_C(0xF000000000000000) + (uint64_t)i;
    sl = ctm_op_mutSliceSet(sl, ctm_make_small_fin(i), ctm_box_u64(v));
  }
  ctm_val_t slots[2] = { ctm_make_small_int(8), sl };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t par_split_packed_u64_right(const ctm_val_t* argv) {
  ctm_val_t sl = argv[0];
  uint64_t xor_old = 0ULL;
  for (uint32_t i = 0; i < 8U; i++) {
    uint64_t v = UINT64_C(0xE000000000000000) + (uint64_t)i;
    ctm_val_t sw = ctm_op_mutSliceSwap(sl, ctm_make_small_fin(i), ctm_box_u64(v));
    xor_old ^= ctm_unbox_u64(ctm_proj(sw, 0));
    sl = ctm_proj(sw, 1);
    ctm_inc(sl, 1);
    ctm_dec(sw);
  }
  ctm_val_t slots[2] = { ctm_box_u64(xor_old), sl };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t packed_read_view_cb(const ctm_val_t* argv) {
  ctm_val_t view = argv[0];
  /* Exercise prefetchRead, typed readSliceAt, boxed readSliceAt, and vec16u8LoadRead. */
  assert(ctm_op_prefetchRead(view, ctm_make_small_fin(0)) == CTM_UNIT);
  assert(ctm_op_prefetchRead(view, ctm_make_small_fin(31)) == CTM_UNIT);
  assert(ctm_readSliceAt_u_u8(view, ctm_make_small_fin(0)) == 10U);
  assert(ctm_readSliceAt_u_u8(view, ctm_make_small_fin(17)) == 200U);
  ctm_val_t bv = ctm_op_readSliceAt(view, ctm_make_small_fin(31));
  assert(ctm_unbox_u8(bv) == 214U);
  ctm_dec(bv);

  /* Unaligned offset 3 load of 16 bytes via CTM_ARR_U8 memcpy fast path. */
  ctm_val_t loaded = ctm_op_vec16u8LoadRead(view, ctm_make_small_nat(3));
  assert(ctm_ctor_matches(loaded, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
  ctm_val_t vec = ctm_ctor_slot(loaded, 0);
  ctm_v16u8_t uv = ctm_unbox_v16u8(vec);
  /* Indices 3..16 hold 10 + i; index 17 holds 200; index 18 holds 201. */
  assert(ctm_u_vec16u8LaneAt(uv, ctm_make_small_fin(0)) == 13U);
  assert(ctm_u_vec16u8LaneAt(uv, ctm_make_small_fin(13)) == 26U);
  assert(ctm_u_vec16u8LaneAt(uv, ctm_make_small_fin(14)) == 200U);
  assert(ctm_u_vec16u8LaneAt(uv, ctm_make_small_fin(15)) == 201U);
  ctm_dec(loaded);
  ctm_dec(view);
  return ctm_make_small_int(42);
}

static void test_packed_arrays_and_fusion(void) {
  int64_t live_before = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);

  /* 1. Exercise all 10 packed subkinds + zero-length packed array. */
  ctm_val_t init_f64 = ctm_box_f64(-2.5);
  ctm_val_t empty_f64 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(0), init_f64, CTM_ARR_F64);
  assert(ctm_as_ptr(empty_f64)->subkind == CTM_ARR_F64);
  assert(ctm_as_ptr(empty_f64)->size == 0U);
  assert(ctm_op_mutArrayDispose(empty_f64) == CTM_UNIT);
  ctm_dec(init_f64);

  /* I8, I16, I32, I64, U16, U32, F32, F64 round-trips & COW & format. */
  {
    ctm_val_t a_i8 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(3), ctm_box_i8(-128), CTM_ARR_I8);
    assert(ctm_as_ptr(a_i8)->subkind == CTM_ARR_I8);
    a_i8 = ctm_mutArraySet_u_i8(a_i8, ctm_make_small_fin(1), 127);
    ctm_arr_pair_i8_t p8 = ctm_mutArraySwap_pair_u_i8(a_i8, ctm_make_small_fin(2), -1);
    assert(p8.elem == -128);
    ctm_val_t f_i8 = ctm_op_mutArrayFreeze(p8.arr);
    assert(ctm_as_ptr(f_i8)->subkind == CTM_ARR_I8);
    assert(ctm_arrayAt_u_i8(f_i8, ctm_make_small_fin(0)) == -128);
    assert(ctm_arrayAt_u_i8(f_i8, ctm_make_small_fin(1)) == 127);
    assert(ctm_arrayAt_u_i8(f_i8, ctm_make_small_fin(2)) == -1);
    ctm_val_t fmt = ctm_format_value(f_i8);
    assert_str_eq(fmt, "[-128, 127, -1]");
    ctm_dec(fmt);
    ctm_dec(f_i8);
  }
  {
    ctm_val_t a_i16 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(2), ctm_box_i16(INT16_MIN), CTM_ARR_I16);
    a_i16 = ctm_mutArraySet_u_i16(a_i16, ctm_make_small_fin(1), INT16_MAX);
    ctm_arr_pair_i16_t p16 = ctm_mutArrayGet_pair_i16(a_i16, ctm_make_small_fin(0));
    assert(p16.elem == INT16_MIN);
    ctm_val_t f_i16 = ctm_op_mutArrayFreeze(p16.arr);
    assert(ctm_arrayAt_u_i16(f_i16, ctm_make_small_fin(1)) == INT16_MAX);
    ctm_dec(f_i16);

    ctm_val_t a_u16 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(2), ctm_box_u16(0U), CTM_ARR_U16);
    a_u16 = ctm_mutArraySet_u_u16(a_u16, ctm_make_small_fin(1), UINT16_MAX);
    ctm_arr_pair_u16_t pu16 = ctm_mutArrayGet_pair_u16(a_u16, ctm_make_small_fin(1));
    assert(pu16.elem == UINT16_MAX);
    assert(ctm_op_mutArrayDispose(pu16.arr) == CTM_UNIT);
  }
  {
    ctm_val_t a_i32 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(2), ctm_box_i32(INT32_MIN), CTM_ARR_I32);
    a_i32 = ctm_mutArraySet_b_i32(a_i32, ctm_make_small_fin(1), ctm_box_i32(INT32_MAX));
    ctm_arr_pair_i32_t pi32 = ctm_mutArrayGet_pair_i32(a_i32, ctm_make_small_fin(1));
    assert(pi32.elem == INT32_MAX);
    assert(ctm_op_mutArrayDispose(pi32.arr) == CTM_UNIT);

    ctm_val_t a_u32 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(2), ctm_box_u32(UINT32_MAX), CTM_ARR_U32);
    ctm_arr_pair_u32_t pu32 = ctm_mutArraySwap_pair_b_u32(a_u32, ctm_make_small_fin(0), ctm_box_u32(77U));
    assert(pu32.elem == UINT32_MAX);
    ctm_arr_pair_u32_t pu32_2 = ctm_mutArrayGet_pair_u32(pu32.arr, ctm_make_small_fin(0));
    assert(pu32_2.elem == 77U);
    assert(ctm_op_mutArrayDispose(pu32_2.arr) == CTM_UNIT);
  }
  {
    ctm_val_t init_i64 = ctm_box_i64(INT64_MIN);
    ctm_val_t a_i64 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(3), init_i64, CTM_ARR_I64);
    ctm_dec(init_i64);
    a_i64 = ctm_mutArraySet_u_i64(a_i64, ctm_make_small_fin(1), INT64_MAX);
    a_i64 = ctm_op_mutArraySet(a_i64, ctm_make_small_fin(2), ctm_box_i64(-999));
    /* Test COW on shared packed array (mutArraySet + mutArraySwap + mutArrayFreeze). */
    ctm_inc(a_i64, 1);
    ctm_val_t a_i64_cow = ctm_op_mutArraySet(a_i64, ctm_make_small_fin(0), ctm_box_i64(12345));
    assert(ctm_as_ptr(a_i64_cow)->subkind == CTM_ARR_I64);
    assert(a_i64_cow != a_i64);
    ctm_arr_pair_i64_t p_orig = ctm_mutArrayGet_pair_i64(a_i64, ctm_make_small_fin(0));
    assert(p_orig.elem == INT64_MIN);
    ctm_arr_pair_i64_t p_cow = ctm_mutArrayGet_pair_i64(a_i64_cow, ctm_make_small_fin(0));
    assert(p_cow.elem == 12345);

    /* Shared freeze allocates packed copy; unique freeze converts in place. */
    ctm_inc(p_orig.arr, 1);
    ctm_val_t frozen_shared = ctm_op_mutArrayFreeze(p_orig.arr);
    assert(ctm_as_ptr(frozen_shared)->kind == CTM_OBJ_ARRAY);
    assert(ctm_as_ptr(frozen_shared)->subkind == CTM_ARR_I64);
    assert(ctm_arrayAt_u_i64(frozen_shared, ctm_make_small_fin(1)) == INT64_MAX);

    /* arrayModify, arraySlice, arrayToVect, mutArrayThaw, prefetchArray, ctm_release. */
    ctm_val_t modified = ctm_op_arrayModify(frozen_shared, ctm_make_small_fin(2), ctm_box_i64(555));
    assert(ctm_as_ptr(modified)->subkind == CTM_ARR_I64);
    assert(ctm_arrayAt_u_i64(modified, ctm_make_small_fin(2)) == 555);
    assert(ctm_arrayAt_u_i64(frozen_shared, ctm_make_small_fin(2)) == -999);
    assert(ctm_op_prefetchArray(modified, ctm_make_small_fin(2)) == CTM_UNIT);
    ctm_release(modified);

    ctm_val_t sliced_opt = ctm_op_arraySlice(
        ctm_make_small_nat(3), modified, ctm_make_small_fin(1), ctm_make_small_nat(2));
    assert(ctm_ctor_matches(sliced_opt, CTM_TAG_KIND_INT, 1, NULL, "Some", NULL));
    ctm_val_t sliced = ctm_ctor_slot(sliced_opt, 0);
    assert(ctm_as_ptr(sliced)->subkind == CTM_ARR_I64);
    assert(ctm_as_ptr(sliced)->size == 2U);
    assert(ctm_arrayAt_u_i64(sliced, ctm_make_small_fin(0)) == INT64_MAX);
    assert(ctm_arrayAt_u_i64(sliced, ctm_make_small_fin(1)) == 555);

    ctm_val_t vect = ctm_op_arrayToVect(sliced);
    assert(ctm_unbox_i64(ctm_ctor_slot(vect, 0)) == INT64_MAX);
    ctm_dec(vect);

    ctm_val_t thawed = ctm_op_mutArrayThaw(sliced);
    assert(ctm_as_ptr(thawed)->kind == CTM_OBJ_MUT_ARRAY);
    assert(ctm_as_ptr(thawed)->subkind == CTM_ARR_I64);
    ctm_arr_pair_val_t vp = ctm_mutArrayGet_pair(thawed, ctm_make_small_fin(1));
    assert(ctm_unbox_i64(vp.elem) == 555);
    ctm_dec(vp.elem);
    assert(ctm_op_mutArrayDispose(vp.arr) == CTM_UNIT);

    ctm_dec(sliced_opt);
    ctm_dec(modified);
    ctm_dec(frozen_shared);
    assert(ctm_op_mutArrayDispose(p_orig.arr) == CTM_UNIT);
    assert(ctm_op_mutArrayDispose(p_cow.arr) == CTM_UNIT);
  }
  {
    /* Float32 & Float64 packed arrays + polymorphic boxed fallback on typed helpers. */
    ctm_val_t init_f32 = ctm_box_f32(-0.0f);
    ctm_val_t a_f32 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(2), init_f32, CTM_ARR_F32);
    ctm_dec(init_f32);
    a_f32 = ctm_mutArraySet_u_f32(a_f32, ctm_make_small_fin(1), 3.5f);
    ctm_arr_pair_f32_t pf32 = ctm_mutArrayGet_pair_f32(a_f32, ctm_make_small_fin(0));
    assert(pf32.elem == 0.0f && signbit(pf32.elem));
    ctm_val_t f_f32 = ctm_op_mutArrayFreeze(pf32.arr);
    assert(ctm_arrayAt_u_f32(f_f32, ctm_make_small_fin(1)) == 3.5f);
    ctm_dec(f_f32);

    /* Boxed array passed into typed packed helper (polymorphic fallback soundness + 0 leaks). */
    ctm_val_t init_d = ctm_box_f64(1.25);
    ctm_val_t boxed_f64 = ctm_op_mutArrayNew(ctm_make_small_nat(2), init_d);
    ctm_dec(init_d);
    assert(ctm_as_ptr(boxed_f64)->subkind == CTM_ARR_BOXED);
    boxed_f64 = ctm_mutArraySet_u_f64(boxed_f64, ctm_make_small_fin(1), 9.75);
    ctm_arr_pair_f64_t pd = ctm_mutArrayGet_pair_f64(boxed_f64, ctm_make_small_fin(1));
    assert(pd.elem == 9.75);
    ctm_arr_pair_f64_t pd2 = ctm_mutArraySwap_pair_u_f64(pd.arr, ctm_make_small_fin(0), -4.5);
    assert(pd2.elem == 1.25);
    ctm_val_t frozen_boxed = ctm_op_mutArrayFreeze(pd2.arr);
    assert(ctm_arrayAt_u_f64(frozen_boxed, ctm_make_small_fin(0)) == -4.5);
    ctm_dec(frozen_boxed);
  }

  /* 2. Cross-subkind copy_range (packed<->packed, boxed->packed, packed->boxed, COW). */
  {
    ctm_val_t p_u8 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(4), ctm_box_u8(1U), CTM_ARR_U8);
    for (uint32_t i = 0; i < 4U; i++) {
      p_u8 = ctm_mutArraySet_u_u8(p_u8, ctm_make_small_fin(i), (uint8_t)(10U + i));
    }
    ctm_val_t f_u8 = ctm_op_mutArrayFreeze(p_u8);

    /* packed -> boxed (unique) */
    ctm_val_t b_dst = ctm_op_mutArrayNew(ctm_make_small_nat(4), ctm_make_small_int(0));
    ctm_val_t cp1 = ctm_op_mutArrayCopyFromArray(
        b_dst, ctm_make_small_nat(1), f_u8, ctm_make_small_nat(1), ctm_make_small_nat(2));
    assert(ctm_proj(cp1, 0) == CTM_TRUE);
    b_dst = ctm_proj(cp1, 1);
    ctm_inc(b_dst, 1);
    ctm_dec(cp1);
    ctm_val_t f_boxed = ctm_op_mutArrayFreeze(b_dst);
    assert(ctm_small_int_val(ctm_op_arrayAt(f_boxed, ctm_make_small_fin(0))) == 0);
    assert(ctm_small_int_val(ctm_op_arrayAt(f_boxed, ctm_make_small_fin(1))) == 11);
    assert(ctm_small_int_val(ctm_op_arrayAt(f_boxed, ctm_make_small_fin(2))) == 12);
    assert(ctm_small_int_val(ctm_op_arrayAt(f_boxed, ctm_make_small_fin(3))) == 0);

    /* boxed -> packed (both unique and shared COW) */
    ctm_val_t p_dst = ctm_op_mutArrayNew_packed(ctm_make_small_nat(4), ctm_box_u8(99U), CTM_ARR_U8);
    ctm_inc(p_dst, 1);
    ctm_val_t cp2 = ctm_op_mutArrayCopyFromArray(
        p_dst, ctm_make_small_nat(0), f_boxed, ctm_make_small_nat(1), ctm_make_small_nat(2));
    assert(ctm_proj(cp2, 0) == CTM_TRUE);
    ctm_val_t p_cow = ctm_proj(cp2, 1);
    ctm_inc(p_cow, 1);
    ctm_dec(cp2);
    assert(ctm_as_ptr(p_cow)->subkind == CTM_ARR_U8);
    ctm_arr_pair_u8_t g0 = ctm_mutArrayGet_pair_u8(p_cow, ctm_make_small_fin(0));
    ctm_arr_pair_u8_t g1 = ctm_mutArrayGet_pair_u8(g0.arr, ctm_make_small_fin(1));
    ctm_arr_pair_u8_t g2 = ctm_mutArrayGet_pair_u8(g1.arr, ctm_make_small_fin(2));
    assert(g0.elem == 11U && g1.elem == 12U && g2.elem == 99U);

    /* packed -> same packed (unique) */
    ctm_val_t cp3 = ctm_op_mutArrayCopyFromArray(
        g2.arr, ctm_make_small_nat(2), f_u8, ctm_make_small_nat(2), ctm_make_small_nat(2));
    assert(ctm_proj(cp3, 0) == CTM_TRUE);
    ctm_val_t p_done = ctm_proj(cp3, 1);
    ctm_inc(p_done, 1);
    ctm_dec(cp3);
    ctm_arr_pair_u8_t g3 = ctm_mutArrayGet_pair_u8(p_done, ctm_make_small_fin(3));
    assert(g3.elem == 13U);

    assert(ctm_op_mutArrayDispose(g3.arr) == CTM_UNIT);
    assert(ctm_op_mutArrayDispose(p_dst) == CTM_UNIT);
    ctm_dec(f_boxed);
    ctm_dec(f_u8);
  }

  /* 3. Packed U8 vec16u8FromArray + parSplit (odd byte boundary 17/15) + ReadView + vec16u8LoadRead. */
  {
    ctm_val_t arr16 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(16), ctm_box_u8(0U), CTM_ARR_U8);
    for (uint32_t i = 0; i < 16U; i++) {
      arr16 = ctm_mutArraySet_u_u8(arr16, ctm_make_small_fin(i), (uint8_t)(i * 3U + 1U));
    }
    ctm_val_t f16 = ctm_op_mutArrayFreeze(arr16);
    ctm_v16u8_t uv = ctm_u_vec16u8FromArray(f16);
    assert(ctm_u_vec16u8LaneAt(uv, ctm_make_small_fin(0)) == 1U);
    assert(ctm_u_vec16u8LaneAt(uv, ctm_make_small_fin(15)) == 46U);
    ctm_val_t bv = ctm_op_vec16u8FromArray(f16);
    assert(ctm_u_mask16All(ctm_u_vec16u8CmpEq(uv, ctm_unbox_v16u8(bv))));
    ctm_dec(bv);
    ctm_dec(f16);

    /* parSplit on packed U8 array split at odd offset 17 (tests TSan byte-disjoint writes!). */
    ctm_val_t arr32 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(32), ctm_box_u8(10U), CTM_ARR_U8);
    ctm_val_t lfn = ctm_alloc_closure(par_split_packed_u8_left, 1, 0, NULL);
    ctm_val_t rfn = ctm_alloc_closure(par_split_packed_u8_right, 1, 0, NULL);
    ctm_val_t sp = ctm_op_parSplit(
        ctm_make_small_nat(17), ctm_make_small_nat(15), arr32, lfn, rfn, CTM_IO);
    assert(ctm_small_int_val(ctm_proj(sp, 1)) == 17 * 10 + (16 * 17) / 2);
    assert(ctm_small_int_val(ctm_proj(sp, 2)) == 15 * 10);
    ctm_val_t arr32_back = ctm_proj(sp, 0);
    ctm_inc(arr32_back, 1);
    ctm_dec(sp);
    assert((atomic_load_explicit(&ctm_as_ptr(arr32_back)->rc_flags, memory_order_relaxed) & CTM_FLAG_SHARED) == 0ULL);

    ctm_val_t rv_fn = ctm_alloc_closure(packed_read_view_cb, 1, 0, NULL);
    ctm_val_t rv_rec = ctm_op_mutArrayWithReadView(arr32_back, rv_fn);
    assert(ctm_small_int_val(ctm_proj(rv_rec, 0)) == 42);
    ctm_val_t arr32_final = ctm_proj(rv_rec, 1);
    ctm_inc(arr32_final, 1);
    ctm_dec(rv_rec);
    assert(ctm_op_mutArrayDispose(arr32_final) == CTM_UNIT);
  }

  /* 4. parSplit on packed U64 array (values >= 2^62 exercising bigint box/unbox under TSan). */
  {
    ctm_val_t init_u64 = ctm_box_u64(UINT64_C(0xA5A5A5A5A5A5A5A5));
    ctm_val_t arr16 = ctm_op_mutArrayNew_packed(ctm_make_small_nat(16), init_u64, CTM_ARR_U64);
    ctm_dec(init_u64);
    ctm_val_t lfn = ctm_alloc_closure(par_split_packed_u64_left, 1, 0, NULL);
    ctm_val_t rfn = ctm_alloc_closure(par_split_packed_u64_right, 1, 0, NULL);
    ctm_val_t sp = ctm_op_parSplit(
        ctm_make_small_nat(8), ctm_make_small_nat(8), arr16, lfn, rfn, CTM_IO);
    assert(ctm_small_int_val(ctm_proj(sp, 1)) == 8);
    assert(ctm_unbox_u64(ctm_proj(sp, 2)) == 0ULL);
    ctm_val_t arr16_back = ctm_proj(sp, 0);
    ctm_inc(arr16_back, 1);
    ctm_dec(sp);
    ctm_val_t f16 = ctm_op_mutArrayFreeze(arr16_back);
    assert(ctm_arrayAt_u_u64(f16, ctm_make_small_fin(0)) == UINT64_C(0xF000000000000000));
    assert(ctm_arrayAt_u_u64(f16, ctm_make_small_fin(7)) == UINT64_C(0xF000000000000007));
    assert(ctm_arrayAt_u_u64(f16, ctm_make_small_fin(8)) == UINT64_C(0xE000000000000000));
    assert(ctm_arrayAt_u_u64(f16, ctm_make_small_fin(15)) == UINT64_C(0xE000000000000007));
    ctm_dec(f16);
  }

  /* 5. COW mutArraySwap on shared packed array + ctm_mark_immortal on packed array. */
  {
    ctm_val_t init_swap = ctm_box_i64(100);
    ctm_val_t shared_arr = ctm_op_mutArrayNew_packed(ctm_make_small_nat(3), init_swap, CTM_ARR_I64);
    ctm_dec(init_swap);
    shared_arr = ctm_mutArraySet_u_i64(shared_arr, ctm_make_small_fin(1), 200);
    shared_arr = ctm_mutArraySet_u_i64(shared_arr, ctm_make_small_fin(2), 300);

    ctm_inc(shared_arr, 1);
    ctm_arr_pair_i64_t sw1 = ctm_mutArraySwap_pair_u_i64(shared_arr, ctm_make_small_fin(1), 999);
    assert(sw1.elem == 200);
    assert(sw1.arr != shared_arr);
    assert(ctm_as_ptr(sw1.arr)->subkind == CTM_ARR_I64);
    ctm_arr_pair_i64_t chk_orig = ctm_mutArrayGet_pair_i64(shared_arr, ctm_make_small_fin(1));
    assert(chk_orig.elem == 200);
    ctm_arr_pair_i64_t chk_new = ctm_mutArrayGet_pair_i64(sw1.arr, ctm_make_small_fin(1));
    assert(chk_new.elem == 999);

    ctm_inc(chk_orig.arr, 1);
    ctm_val_t sw2_rec = ctm_op_mutArraySwap(chk_orig.arr, ctm_make_small_fin(2), ctm_box_i64(-777));
    assert(ctm_unbox_i64(ctm_proj(sw2_rec, 0)) == 300);
    ctm_val_t sw2_arr = ctm_proj(sw2_rec, 1);
    ctm_inc(sw2_arr, 1);
    ctm_dec(sw2_rec);
    assert(sw2_arr != chk_orig.arr);
    assert(ctm_as_ptr(sw2_arr)->subkind == CTM_ARR_I64);
    ctm_arr_pair_i64_t chk_orig2 = ctm_mutArrayGet_pair_i64(chk_orig.arr, ctm_make_small_fin(2));
    assert(chk_orig2.elem == 300);
    ctm_arr_pair_i64_t chk_sw2 = ctm_mutArrayGet_pair_i64(sw2_arr, ctm_make_small_fin(2));
    assert(chk_sw2.elem == -777);

    assert(ctm_op_mutArrayDispose(chk_new.arr) == CTM_UNIT);
    assert(ctm_op_mutArrayDispose(chk_sw2.arr) == CTM_UNIT);

    ctm_val_t frozen_imm = ctm_op_mutArrayFreeze(chk_orig2.arr);
    assert(ctm_as_ptr(frozen_imm)->subkind == CTM_ARR_I64);
    ctm_mark_immortal(frozen_imm);
    assert((atomic_load_explicit(&ctm_as_ptr(frozen_imm)->rc_flags, memory_order_relaxed) & CTM_FLAG_IMMORTAL) != 0ULL);
    ctm_dec(frozen_imm);
    ctm_dec(frozen_imm);
    assert(ctm_arrayAt_u_i64(frozen_imm, ctm_make_small_fin(0)) == 100);
    assert(ctm_arrayAt_u_i64(frozen_imm, ctm_make_small_fin(1)) == 200);
    assert(ctm_arrayAt_u_i64(frozen_imm, ctm_make_small_fin(2)) == 300);
    /* Keep immortal packed array reachable via a static root for LeakSanitizer. */
    static ctm_val_t anchored_imm_packed = CTM_NULL_SLOT;
    anchored_imm_packed = frozen_imm;
    (void)anchored_imm_packed;
  }

  int64_t live_after = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live_after == live_before);
}

int main(void) {
  test_tagging();
  test_bigint_and_nat();
  test_fixed_width();
  test_bits_and_fin();
  test_float_and_exact_rational();
  test_strings_and_chars();
  test_seed();
  test_rc_and_reuse();
  test_closures_trampoline_globals();
  test_arrays();
  test_mut_arrays();
  test_simd();
  test_unboxed_scalar_and_simd();
  test_packed_arrays_and_fusion();
  test_io_and_release();
  test_inline_hot_path_parity();
  test_concurrency_and_mt_core();
  test_atomics_and_mt_sync();
  test_par_threadpool();
  test_par_await_wakeup_under_busy_workers();

  int64_t live = atomic_load_explicit(&ctm_live_objects, memory_order_relaxed);
  assert(live == 0);
  ctm_conc_shutdown();
  ctm_check_leaks_on_exit();
  printf("ALL C11 RUNTIME TESTS PASSED (live_objects=%lld)\n", (long long)live);
  return 0;
}
