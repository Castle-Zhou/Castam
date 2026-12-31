#include "castam_rt.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  uint32_t* limbs;
  uint32_t len;
  uint32_t cap;
} ubig_t;

typedef struct {
  bool neg;
  ubig_t mag;
} sbig_t;

static void ubig_init(ubig_t* u) {
  u->limbs = NULL;
  u->len = 0;
  u->cap = 0;
}

static void ubig_free(ubig_t* u) {
  free(u->limbs);
  u->limbs = NULL;
  u->len = 0;
  u->cap = 0;
}

static void ubig_reserve(ubig_t* u, uint32_t need) {
  if (need <= u->cap) {
    return;
  }
  uint32_t next_cap = (u->cap == 0) ? 8U : u->cap;
  while (next_cap < need) {
    if (next_cap > (UINT32_MAX / 2U)) {
      ctm_trap("bigint allocation overflow");
    }
    next_cap *= 2U;
  }
  uint32_t* mem = (uint32_t*)realloc(u->limbs, (size_t)next_cap * sizeof(uint32_t));
  if (mem == NULL) {
    free(u->limbs);
    ctm_trap("out of memory in bigint");
  }
  u->limbs = mem;
  u->cap = next_cap;
}

static void ubig_trim(ubig_t* u) {
  while (u->len > 0 && u->limbs[u->len - 1] == 0U) {
    u->len--;
  }
}

static void ubig_set_u64(ubig_t* u, uint64_t v) {
  if (v == 0ULL) {
    u->len = 0;
    return;
  }
  uint32_t lo = (uint32_t)(v & 0xFFFFFFFFULL);
  uint32_t hi = (uint32_t)(v >> 32);
  if (hi == 0U) {
    ubig_reserve(u, 1U);
    u->limbs[0] = lo;
    u->len = 1U;
  } else {
    ubig_reserve(u, 2U);
    u->limbs[0] = lo;
    u->limbs[1] = hi;
    u->len = 2U;
  }
}

static void ubig_set_limbs(ubig_t* u, const uint32_t* limbs, uint32_t len) {
  if (len == 0) {
    u->len = 0;
    return;
  }
  ubig_reserve(u, len);
  memcpy(u->limbs, limbs, (size_t)len * sizeof(uint32_t));
  u->len = len;
  ubig_trim(u);
}

static void ubig_copy(ubig_t* dst, const ubig_t* src) {
  if (dst == src) {
    return;
  }
  ubig_set_limbs(dst, src->limbs, src->len);
}

static uint32_t u32_bitlen(uint32_t x) {
  uint32_t bits = 0;
  while (x != 0U) {
    x >>= 1;
    bits++;
  }
  return bits;
}

static uint64_t ubig_bitlen(const ubig_t* u) {
  if (u->len == 0) {
    return 0ULL;
  }
  return (uint64_t)(u->len - 1U) * 32ULL + (uint64_t)u32_bitlen(u->limbs[u->len - 1U]);
}

static bool ubig_get_bit(const ubig_t* u, uint64_t bit) {
  uint64_t limb = bit >> 5;
  if (limb >= u->len) {
    return false;
  }
  return ((u->limbs[limb] >> (bit & 31U)) & 1U) != 0U;
}

static bool ubig_has_low_bits_set(const ubig_t* u, uint64_t nbits) {
  if (nbits == 0 || u->len == 0) {
    return false;
  }
  uint64_t full_limbs = nbits >> 5;
  uint32_t rem_bits = (uint32_t)(nbits & 31U);
  uint64_t check_limbs = (full_limbs < u->len) ? full_limbs : (uint64_t)u->len;
  for (uint64_t i = 0; i < check_limbs; i++) {
    if (u->limbs[i] != 0U) {
      return true;
    }
  }
  if (rem_bits > 0 && full_limbs < u->len) {
    uint32_t mask = (1U << rem_bits) - 1U;
    if ((u->limbs[full_limbs] & mask) != 0U) {
      return true;
    }
  }
  return false;
}

static int ubig_cmp(const ubig_t* a, const ubig_t* b) {
  if (a->len != b->len) {
    return (a->len < b->len) ? -1 : 1;
  }
  for (uint32_t i = a->len; i > 0; i--) {
    uint32_t la = a->limbs[i - 1];
    uint32_t lb = b->limbs[i - 1];
    if (la != lb) {
      return (la < lb) ? -1 : 1;
    }
  }
  return 0;
}

static void ubig_add(ubig_t* dst, const ubig_t* a, const ubig_t* b) {
  uint32_t max_len = (a->len > b->len) ? a->len : b->len;
  ubig_reserve(dst, max_len + 1U);
  uint64_t carry = 0ULL;
  for (uint32_t i = 0; i < max_len; i++) {
    uint64_t av = (i < a->len) ? a->limbs[i] : 0ULL;
    uint64_t bv = (i < b->len) ? b->limbs[i] : 0ULL;
    uint64_t sum = av + bv + carry;
    dst->limbs[i] = (uint32_t)(sum & 0xFFFFFFFFULL);
    carry = sum >> 32;
  }
  if (carry != 0ULL) {
    dst->limbs[max_len] = (uint32_t)carry;
    dst->len = max_len + 1U;
  } else {
    dst->len = max_len;
  }
  ubig_trim(dst);
}

static void ubig_sub(ubig_t* dst, const ubig_t* a, const ubig_t* b) {
  /* Precondition: a >= b. */
  ubig_reserve(dst, a->len);
  uint64_t borrow = 0ULL;
  for (uint32_t i = 0; i < a->len; i++) {
    uint64_t av = a->limbs[i];
    uint64_t bv = (i < b->len) ? b->limbs[i] : 0ULL;
    uint64_t sub = bv + borrow;
    if (av >= sub) {
      dst->limbs[i] = (uint32_t)(av - sub);
      borrow = 0ULL;
    } else {
      dst->limbs[i] = (uint32_t)((UINT64_C(1) << 32) + av - sub);
      borrow = 1ULL;
    }
  }
  dst->len = a->len;
  ubig_trim(dst);
}

static void ubig_add_u32(ubig_t* dst, uint32_t x) {
  if (x == 0U) {
    return;
  }
  ubig_reserve(dst, dst->len + 1U);
  uint64_t carry = x;
  for (uint32_t i = 0; i < dst->len && carry != 0ULL; i++) {
    uint64_t sum = (uint64_t)dst->limbs[i] + carry;
    dst->limbs[i] = (uint32_t)(sum & 0xFFFFFFFFULL);
    carry = sum >> 32;
  }
  if (carry != 0ULL) {
    dst->limbs[dst->len++] = (uint32_t)carry;
  }
}

static void ubig_sub_u32(ubig_t* dst, uint32_t x) {
  if (x == 0U) {
    return;
  }
  uint64_t borrow = x;
  for (uint32_t i = 0; i < dst->len && borrow != 0ULL; i++) {
    uint64_t av = dst->limbs[i];
    if (av >= borrow) {
      dst->limbs[i] = (uint32_t)(av - borrow);
      borrow = 0ULL;
    } else {
      dst->limbs[i] = (uint32_t)((UINT64_C(1) << 32) + av - borrow);
      borrow = 1ULL;
    }
  }
  ubig_trim(dst);
}

static void ubig_mul_u32(ubig_t* dst, uint32_t m) {
  if (dst->len == 0 || m == 0U) {
    dst->len = 0;
    return;
  }
  if (m == 1U) {
    return;
  }
  ubig_reserve(dst, dst->len + 1U);
  uint64_t carry = 0ULL;
  for (uint32_t i = 0; i < dst->len; i++) {
    uint64_t prod = (uint64_t)dst->limbs[i] * (uint64_t)m + carry;
    dst->limbs[i] = (uint32_t)(prod & 0xFFFFFFFFULL);
    carry = prod >> 32;
  }
  if (carry != 0ULL) {
    dst->limbs[dst->len++] = (uint32_t)carry;
  }
}

static uint32_t ubig_divmod_u32(ubig_t* q, const ubig_t* a, uint32_t d) {
  if (d == 0U) {
    ctm_trap("integer division by zero");
  }
  if (a->len == 0) {
    if (q != NULL) {
      q->len = 0;
    }
    return 0U;
  }
  if (q != NULL) {
    ubig_reserve(q, a->len);
    q->len = a->len;
  }
  uint64_t rem = 0ULL;
  for (uint32_t i = a->len; i > 0; i--) {
    uint64_t cur = (rem << 32) | (uint64_t)a->limbs[i - 1];
    uint64_t qd = cur / (uint64_t)d;
    rem = cur % (uint64_t)d;
    if (q != NULL) {
      q->limbs[i - 1] = (uint32_t)qd;
    }
  }
  if (q != NULL) {
    ubig_trim(q);
  }
  return (uint32_t)rem;
}

static void ubig_mul(ubig_t* dst, const ubig_t* a, const ubig_t* b) {
  if (a->len == 0 || b->len == 0) {
    dst->len = 0;
    return;
  }
  uint32_t out_len = a->len + b->len;
  ubig_t tmp;
  ubig_init(&tmp);
  ubig_reserve(&tmp, out_len);
  memset(tmp.limbs, 0, (size_t)out_len * sizeof(uint32_t));
  for (uint32_t i = 0; i < a->len; i++) {
    uint64_t carry = 0ULL;
    uint64_t av = a->limbs[i];
    for (uint32_t j = 0; j < b->len; j++) {
      uint64_t cur = (uint64_t)tmp.limbs[i + j] + av * (uint64_t)b->limbs[j] + carry;
      tmp.limbs[i + j] = (uint32_t)(cur & 0xFFFFFFFFULL);
      carry = cur >> 32;
    }
    tmp.limbs[i + b->len] = (uint32_t)carry;
  }
  tmp.len = out_len;
  ubig_trim(&tmp);
  ubig_copy(dst, &tmp);
  ubig_free(&tmp);
}

static void ubig_shl(ubig_t* dst, const ubig_t* a, uint32_t bits) {
  if (a->len == 0) {
    dst->len = 0;
    return;
  }
  if (bits == 0) {
    ubig_copy(dst, a);
    return;
  }
  uint32_t word_shift = bits >> 5;
  uint32_t bit_shift = bits & 31U;
  uint32_t new_len = a->len + word_shift + (bit_shift > 0 ? 1U : 0U);
  ubig_t tmp;
  ubig_init(&tmp);
  ubig_reserve(&tmp, new_len);
  for (uint32_t i = 0; i < word_shift; i++) {
    tmp.limbs[i] = 0U;
  }
  if (bit_shift == 0) {
    memcpy(tmp.limbs + word_shift, a->limbs, (size_t)a->len * sizeof(uint32_t));
    tmp.len = a->len + word_shift;
  } else {
    uint32_t carry = 0U;
    for (uint32_t i = 0; i < a->len; i++) {
      uint32_t cur = a->limbs[i];
      tmp.limbs[i + word_shift] = (cur << bit_shift) | carry;
      carry = cur >> (32U - bit_shift);
    }
    tmp.limbs[a->len + word_shift] = carry;
    tmp.len = new_len;
  }
  ubig_trim(&tmp);
  ubig_copy(dst, &tmp);
  ubig_free(&tmp);
}

static void ubig_shr(ubig_t* dst, const ubig_t* a, uint32_t bits) {
  uint32_t word_shift = bits >> 5;
  uint32_t bit_shift = bits & 31U;
  if (word_shift >= a->len) {
    dst->len = 0;
    return;
  }
  uint32_t new_len = a->len - word_shift;
  ubig_t tmp;
  ubig_init(&tmp);
  ubig_reserve(&tmp, new_len);
  if (bit_shift == 0) {
    memcpy(tmp.limbs, a->limbs + word_shift, (size_t)new_len * sizeof(uint32_t));
  } else {
    for (uint32_t i = 0; i < new_len; i++) {
      uint32_t lo = a->limbs[i + word_shift] >> bit_shift;
      uint32_t hi = (i + word_shift + 1U < a->len)
                        ? (a->limbs[i + word_shift + 1U] << (32U - bit_shift))
                        : 0U;
      tmp.limbs[i] = lo | hi;
    }
  }
  tmp.len = new_len;
  ubig_trim(&tmp);
  ubig_copy(dst, &tmp);
  ubig_free(&tmp);
}

/* Knuth Algorithm D unsigned multi-limb division in base 2^32. */
static void ubig_divmod(ubig_t* q_out, ubig_t* r_out, const ubig_t* a, const ubig_t* b) {
  if (b->len == 0) {
    ctm_trap("integer division by zero");
  }
  int cmp = ubig_cmp(a, b);
  if (cmp < 0) {
    if (r_out != NULL) {
      ubig_copy(r_out, a);
    }
    if (q_out != NULL) {
      q_out->len = 0;
    }
    return;
  }
  if (cmp == 0) {
    if (q_out != NULL) {
      ubig_set_u64(q_out, 1ULL);
    }
    if (r_out != NULL) {
      r_out->len = 0;
    }
    return;
  }
  if (b->len == 1U) {
    uint32_t rem = ubig_divmod_u32(q_out, a, b->limbs[0]);
    if (r_out != NULL) {
      ubig_set_u64(r_out, rem);
    }
    return;
  }

  uint32_t n = b->len;
  uint32_t m = a->len - n;
  uint32_t shift = 32U - u32_bitlen(b->limbs[n - 1U]);

  ubig_t un, vn, q;
  ubig_init(&un);
  ubig_init(&vn);
  ubig_init(&q);

  ubig_shl(&vn, b, shift);
  ubig_shl(&un, a, shift);
  ubig_reserve(&un, a->len + 1U);
  while (un.len <= m + n) {
    un.limbs[un.len++] = 0U;
  }

  ubig_reserve(&q, m + 1U);
  memset(q.limbs, 0, (size_t)(m + 1U) * sizeof(uint32_t));
  q.len = m + 1U;

  uint64_t vn1 = vn.limbs[n - 1U];
  uint64_t vn2 = vn.limbs[n - 2U];

  for (uint32_t jj = m + 1U; jj > 0; jj--) {
    uint32_t j = jj - 1U;
    uint64_t num = ((uint64_t)un.limbs[j + n] << 32) | (uint64_t)un.limbs[j + n - 1U];
    uint64_t qhat = num / vn1;
    uint64_t rhat = num % vn1;
    while (qhat >= (UINT64_C(1) << 32) ||
           qhat * vn2 > ((rhat << 32) | (uint64_t)un.limbs[j + n - 2U])) {
      qhat--;
      rhat += vn1;
      if (rhat >= (UINT64_C(1) << 32)) {
        break;
      }
    }

    uint64_t borrow = 0ULL;
    for (uint32_t i = 0; i < n; i++) {
      uint64_t p = qhat * (uint64_t)vn.limbs[i];
      uint64_t p_lo = p & 0xFFFFFFFFULL;
      uint64_t p_hi = p >> 32;
      uint64_t sub = p_lo + borrow;
      uint64_t cur = (uint64_t)un.limbs[j + i];
      if (cur >= sub) {
        un.limbs[j + i] = (uint32_t)(cur - sub);
        borrow = p_hi;
      } else {
        uint64_t diff = sub - cur;
        uint64_t extra = (diff + 0xFFFFFFFFULL) >> 32;
        un.limbs[j + i] = (uint32_t)((extra << 32) - diff);
        borrow = p_hi + extra;
      }
    }
    bool underflow = ((uint64_t)un.limbs[j + n] < borrow);
    un.limbs[j + n] = (uint32_t)((uint64_t)un.limbs[j + n] - borrow);

    q.limbs[j] = (uint32_t)qhat;
    if (underflow) {
      q.limbs[j]--;
      uint64_t carry = 0ULL;
      for (uint32_t i = 0; i < n; i++) {
        uint64_t sum = (uint64_t)un.limbs[j + i] + (uint64_t)vn.limbs[i] + carry;
        un.limbs[j + i] = (uint32_t)(sum & 0xFFFFFFFFULL);
        carry = sum >> 32;
      }
      un.limbs[j + n] = (uint32_t)((uint64_t)un.limbs[j + n] + carry);
    }
  }

  ubig_trim(&q);
  if (q_out != NULL) {
    ubig_copy(q_out, &q);
  }
  if (r_out != NULL) {
    un.len = n;
    ubig_trim(&un);
    ubig_shr(r_out, &un, shift);
  }

  ubig_free(&un);
  ubig_free(&vn);
  ubig_free(&q);
}

static void ubig_mul_pow10(ubig_t* u, uint32_t exp10) {
  static const uint32_t pow10_table[10] = {
    1U, 10U, 100U, 1000U, 10000U, 100000U, 1000000U, 10000000U, 100000000U, 1000000000U
  };
  while (exp10 >= 9U) {
    ubig_mul_u32(u, 1000000000U);
    exp10 -= 9U;
  }
  if (exp10 > 0U) {
    ubig_mul_u32(u, pow10_table[exp10]);
  }
}

static char* ubig_to_cstr(const ubig_t* u, bool negative, uint32_t* out_len) {
  if (u->len == 0) {
    char* s = (char*)malloc(2);
    if (s == NULL) {
      ctm_trap("out of memory");
    }
    s[0] = '0';
    s[1] = '\0';
    *out_len = 1;
    return s;
  }
  uint32_t max_chunks = (uint32_t)((ubig_bitlen(u) / 29ULL) + 3ULL);
  uint32_t* chunks = (uint32_t*)malloc((size_t)max_chunks * sizeof(uint32_t));
  if (chunks == NULL) {
    ctm_trap("out of memory");
  }
  ubig_t cur;
  ubig_init(&cur);
  ubig_copy(&cur, u);
  uint32_t nchunks = 0;
  while (cur.len > 0) {
    chunks[nchunks++] = ubig_divmod_u32(&cur, &cur, 1000000000U);
  }
  ubig_free(&cur);

  size_t cap = (size_t)nchunks * 9U + 3U;
  char* buf = (char*)malloc(cap);
  if (buf == NULL) {
    free(chunks);
    ctm_trap("out of memory");
  }
  size_t pos = 0;
  if (negative) {
    buf[pos++] = '-';
  }
  pos += (size_t)snprintf(buf + pos, cap - pos, "%u", chunks[nchunks - 1U]);
  for (uint32_t i = nchunks - 1U; i > 0; i--) {
    pos += (size_t)snprintf(buf + pos, cap - pos, "%09u", chunks[i - 1U]);
  }
  buf[pos] = '\0';
  free(chunks);
  *out_len = (uint32_t)pos;
  return buf;
}

static bool ubig_to_u64(const ubig_t* u, uint64_t* out) {
  if (u->len == 0) {
    *out = 0ULL;
    return true;
  }
  if (u->len == 1U) {
    *out = (uint64_t)u->limbs[0];
    return true;
  }
  if (u->len == 2U) {
    *out = ((uint64_t)u->limbs[1] << 32) | (uint64_t)u->limbs[0];
    return true;
  }
  return false;
}

/* Tagged value <-> bigint conversions */

static ctm_val_t ctm_alloc_bigint_limbs(bool neg, const uint32_t* limbs, uint32_t nlimbs) {
  size_t bytes = sizeof(ctm_bigint_t) + (size_t)nlimbs * sizeof(uint32_t);
  ctm_bigint_t* b = (ctm_bigint_t*)ctm_alloc_obj(
      bytes, CTM_OBJ_BIGINT, neg ? 1U : 0U, 0, nlimbs);
  memcpy(b->limbs, limbs, (size_t)nlimbs * sizeof(uint32_t));
  return ctm_from_ptr(b);
}

static ctm_val_t ctm_alloc_bignat_limbs(uint8_t subkind, const uint32_t* limbs, uint32_t nlimbs) {
  size_t bytes = sizeof(ctm_bigint_t) + (size_t)nlimbs * sizeof(uint32_t);
  ctm_bigint_t* b = (ctm_bigint_t*)ctm_alloc_obj(
      bytes, CTM_OBJ_BIGNAT, subkind, 0, nlimbs);
  memcpy(b->limbs, limbs, (size_t)nlimbs * sizeof(uint32_t));
  return ctm_from_ptr(b);
}

static ctm_val_t ubig_to_int_val(const ubig_t* mag, bool neg) {
  if (mag->len == 0) {
    return ctm_make_small_int(0);
  }
  uint64_t v = 0ULL;
  if (ubig_to_u64(mag, &v)) {
    if (!neg && v <= (uint64_t)CTM_SMALL_INT_MAX) {
      return ctm_make_small_int((int64_t)v);
    }
    if (neg && v <= (UINT64_C(1) << 61)) {
      if (v == (UINT64_C(1) << 61)) {
        return ctm_make_small_int(CTM_SMALL_INT_MIN);
      }
      return ctm_make_small_int(-(int64_t)v);
    }
  }
  return ctm_alloc_bigint_limbs(neg, mag->limbs, mag->len);
}

static ctm_val_t ubig_to_nat_val(const ubig_t* mag) {
  uint64_t v = 0ULL;
  if (ubig_to_u64(mag, &v) && v <= CTM_SMALL_NAT_MAX) {
    return ctm_make_small_nat(v);
  }
  return ctm_alloc_bignat_limbs(CTM_BIGNAT_NAT, mag->limbs, mag->len);
}

static ctm_val_t ubig_to_fin_val(const ubig_t* mag) {
  uint64_t v = 0ULL;
  if (ubig_to_u64(mag, &v) && v <= CTM_SMALL_FIN_MAX) {
    return ctm_make_small_fin(v);
  }
  return ctm_alloc_bignat_limbs(CTM_BIGNAT_FIN, mag->limbs, mag->len);
}

ctm_val_t ctm_int_from_i64(int64_t n) {
  if (n >= CTM_SMALL_INT_MIN && n <= CTM_SMALL_INT_MAX) {
    return ctm_make_small_int(n);
  }
  bool neg = (n < 0);
  uint64_t mag = neg ? (0ULL - (uint64_t)n) : (uint64_t)n;
  uint32_t limbs[2] = { (uint32_t)(mag & 0xFFFFFFFFULL), (uint32_t)(mag >> 32) };
  uint32_t nlimbs = (limbs[1] != 0U) ? 2U : 1U;
  return ctm_alloc_bigint_limbs(neg, limbs, nlimbs);
}

ctm_val_t ctm_int_from_u64(uint64_t n) {
  if (n <= (uint64_t)CTM_SMALL_INT_MAX) {
    return ctm_make_small_int((int64_t)n);
  }
  uint32_t limbs[2] = { (uint32_t)(n & 0xFFFFFFFFULL), (uint32_t)(n >> 32) };
  uint32_t nlimbs = (limbs[1] != 0U) ? 2U : 1U;
  return ctm_alloc_bigint_limbs(false, limbs, nlimbs);
}

ctm_val_t ctm_nat_from_u64(uint64_t n) {
  if (n <= CTM_SMALL_NAT_MAX) {
    return ctm_make_small_nat(n);
  }
  uint32_t limbs[2] = { (uint32_t)(n & 0xFFFFFFFFULL), (uint32_t)(n >> 32) };
  uint32_t nlimbs = (limbs[1] != 0U) ? 2U : 1U;
  return ctm_alloc_bignat_limbs(CTM_BIGNAT_NAT, limbs, nlimbs);
}

ctm_val_t ctm_make_fin(uint64_t n) {
  if (n <= CTM_SMALL_FIN_MAX) {
    return ctm_make_small_fin(n);
  }
  uint32_t limbs[2] = { (uint32_t)(n & 0xFFFFFFFFULL), (uint32_t)(n >> 32) };
  uint32_t nlimbs = (limbs[1] != 0U) ? 2U : 1U;
  return ctm_alloc_bignat_limbs(CTM_BIGNAT_FIN, limbs, nlimbs);
}

static void sbig_from_int_val(sbig_t* out, ctm_val_t v, const char* op) {
  ubig_init(&out->mag);
  if (ctm_is_small_int(v)) {
    int64_t n = ctm_small_int_val(v);
    if (n < 0) {
      out->neg = true;
      ubig_set_u64(&out->mag, 0ULL - (uint64_t)n);
    } else {
      out->neg = false;
      ubig_set_u64(&out->mag, (uint64_t)n);
    }
    return;
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGINT) {
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      out->neg = (obj->subkind != 0U);
      ubig_set_limbs(&out->mag, b->limbs, obj->size);
      if (out->mag.len == 0) {
        out->neg = false;
      }
      return;
    }
  }
  char msg[128];
  (void)snprintf(msg, sizeof(msg), "expected Int in %s", op);
  ctm_trap(msg);
}

static void ubig_from_nat_val(ubig_t* out, ctm_val_t v, const char* op) {
  ubig_init(out);
  if (ctm_is_small_nat(v)) {
    ubig_set_u64(out, ctm_small_nat_val(v));
    return;
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGNAT && obj->subkind == CTM_BIGNAT_NAT) {
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      ubig_set_limbs(out, b->limbs, obj->size);
      return;
    }
  }
  char msg[128];
  (void)snprintf(msg, sizeof(msg), "expected Nat in %s", op);
  ctm_trap(msg);
}

static void ubig_from_fin_val(ubig_t* out, ctm_val_t v, const char* op) {
  ubig_init(out);
  if (ctm_is_small_fin(v)) {
    ubig_set_u64(out, ctm_small_fin_val(v));
    return;
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGNAT && obj->subkind == CTM_BIGNAT_FIN) {
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      ubig_set_limbs(out, b->limbs, obj->size);
      return;
    }
  }
  char msg[128];
  (void)snprintf(msg, sizeof(msg), "expected Fin in %s", op);
  ctm_trap(msg);
}

uint64_t ctm_int_to_u64_mod(ctm_val_t v) {
  if (ctm_is_small_int(v)) {
    return (uint64_t)ctm_small_int_val(v);
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGINT) {
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      uint64_t lo = (obj->size >= 1U) ? (uint64_t)b->limbs[0] : 0ULL;
      if (obj->size >= 2U) {
        lo |= ((uint64_t)b->limbs[1] << 32);
      }
      return (obj->subkind != 0U) ? (0ULL - lo) : lo;
    }
  }
  ctm_trap("expected Int");
}

bool ctm_int_to_u64_checked(ctm_val_t v, uint64_t* out) {
  if (ctm_is_small_int(v)) {
    int64_t n = ctm_small_int_val(v);
    if (n < 0) {
      return false;
    }
    *out = (uint64_t)n;
    return true;
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGINT) {
      if (obj->subkind != 0U || obj->size > 2U) {
        return false;
      }
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      uint64_t val = (obj->size >= 1U) ? (uint64_t)b->limbs[0] : 0ULL;
      if (obj->size == 2U) {
        val |= ((uint64_t)b->limbs[1] << 32);
      }
      *out = val;
      return true;
    }
  }
  ctm_trap("expected Int");
}

bool ctm_int_to_i64_checked(ctm_val_t v, int64_t* out) {
  if (ctm_is_small_int(v)) {
    *out = ctm_small_int_val(v);
    return true;
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGINT) {
      if (obj->size > 2U) {
        return false;
      }
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      uint64_t mag = (obj->size >= 1U) ? (uint64_t)b->limbs[0] : 0ULL;
      if (obj->size == 2U) {
        mag |= ((uint64_t)b->limbs[1] << 32);
      }
      if (obj->subkind == 0U) {
        if (mag > (uint64_t)INT64_MAX) {
          return false;
        }
        *out = (int64_t)mag;
        return true;
      }
      if (mag > (UINT64_C(1) << 63)) {
        return false;
      }
      if (mag == (UINT64_C(1) << 63)) {
        *out = INT64_MIN;
        return true;
      }
      *out = -(int64_t)mag;
      return true;
    }
  }
  ctm_trap("expected Int");
}

bool ctm_nat_to_u64_checked(ctm_val_t v, uint64_t* out) {
  if (ctm_is_small_nat(v)) {
    *out = ctm_small_nat_val(v);
    return true;
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGNAT && obj->subkind == CTM_BIGNAT_NAT) {
      if (obj->size > 2U) {
        return false;
      }
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      uint64_t val = (obj->size >= 1U) ? (uint64_t)b->limbs[0] : 0ULL;
      if (obj->size == 2U) {
        val |= ((uint64_t)b->limbs[1] << 32);
      }
      *out = val;
      return true;
    }
  }
  ctm_trap("expected Nat");
}

bool ctm_fin_to_u64_checked(ctm_val_t v, uint64_t* out) {
  if (ctm_is_small_fin(v)) {
    *out = ctm_small_fin_val(v);
    return true;
  }
  if (ctm_is_ptr(v)) {
    ctm_obj_t* obj = ctm_as_ptr(v);
    if (obj->kind == CTM_OBJ_BIGNAT && obj->subkind == CTM_BIGNAT_FIN) {
      if (obj->size > 2U) {
        return false;
      }
      ctm_bigint_t* b = (ctm_bigint_t*)obj;
      uint64_t val = (obj->size >= 1U) ? (uint64_t)b->limbs[0] : 0ULL;
      if (obj->size == 2U) {
        val |= ((uint64_t)b->limbs[1] << 32);
      }
      *out = val;
      return true;
    }
  }
  ctm_trap("expected Fin");
}

/* Arbitrary-precision Int oracles */

static int sbig_cmp(const sbig_t* a, const sbig_t* b) {
  if (a->neg != b->neg) {
    return a->neg ? -1 : 1;
  }
  int c = ubig_cmp(&a->mag, &b->mag);
  return a->neg ? -c : c;
}

ctm_val_t ctm_op_eqInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    return ctm_make_bool(a == b);
  }
  sbig_t sa, sb;
  sbig_from_int_val(&sa, a, "std:eqInt");
  sbig_from_int_val(&sb, b, "std:eqInt");
  bool eq = (sbig_cmp(&sa, &sb) == 0);
  ubig_free(&sa.mag);
  ubig_free(&sb.mag);
  return ctm_make_bool(eq);
}

ctm_val_t ctm_op_ltInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    return ctm_make_bool(ctm_small_int_val(a) < ctm_small_int_val(b));
  }
  sbig_t sa, sb;
  sbig_from_int_val(&sa, a, "std:ltInt");
  sbig_from_int_val(&sb, b, "std:ltInt");
  bool lt = (sbig_cmp(&sa, &sb) < 0);
  ubig_free(&sa.mag);
  ubig_free(&sb.mag);
  return ctm_make_bool(lt);
}

ctm_val_t ctm_op_addInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    int64_t sum = ctm_small_int_val(a) + ctm_small_int_val(b);
    return ctm_int_from_i64(sum);
  }
  sbig_t sa, sb;
  sbig_from_int_val(&sa, a, "std:addInt");
  sbig_from_int_val(&sb, b, "std:addInt");
  ubig_t res;
  ubig_init(&res);
  bool neg;
  if (sa.neg == sb.neg) {
    ubig_add(&res, &sa.mag, &sb.mag);
    neg = sa.neg;
  } else {
    int cmp = ubig_cmp(&sa.mag, &sb.mag);
    if (cmp >= 0) {
      ubig_sub(&res, &sa.mag, &sb.mag);
      neg = sa.neg;
    } else {
      ubig_sub(&res, &sb.mag, &sa.mag);
      neg = sb.neg;
    }
  }
  ctm_val_t out = ubig_to_int_val(&res, neg);
  ubig_free(&res);
  ubig_free(&sa.mag);
  ubig_free(&sb.mag);
  return out;
}

ctm_val_t ctm_op_mulInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    int64_t ia = ctm_small_int_val(a);
    int64_t ib = ctm_small_int_val(b);
    if (ia >= -0x7FFFFFFFLL && ia <= 0x7FFFFFFFLL &&
        ib >= -0x7FFFFFFFLL && ib <= 0x7FFFFFFFLL) {
      return ctm_int_from_i64(ia * ib);
    }
  }
  sbig_t sa, sb;
  sbig_from_int_val(&sa, a, "std:mulInt");
  sbig_from_int_val(&sb, b, "std:mulInt");
  ubig_t res;
  ubig_init(&res);
  ubig_mul(&res, &sa.mag, &sb.mag);
  ctm_val_t out = ubig_to_int_val(&res, sa.neg != sb.neg);
  ubig_free(&res);
  ubig_free(&sa.mag);
  ubig_free(&sb.mag);
  return out;
}

ctm_val_t ctm_op_negInt(ctm_val_t a) {
  if (ctm_is_small_int(a)) {
    int64_t ia = ctm_small_int_val(a);
    return ctm_int_from_i64(-ia);
  }
  sbig_t sa;
  sbig_from_int_val(&sa, a, "std:negInt");
  ctm_val_t out = ubig_to_int_val(&sa.mag, !sa.neg);
  ubig_free(&sa.mag);
  return out;
}

ctm_val_t ctm_op_divInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    int64_t ib = ctm_small_int_val(b);
    if (ib == 0) {
      ctm_trap("integer division by zero");
    }
    int64_t ia = ctm_small_int_val(a);
    return ctm_int_from_i64(ia / ib);
  }
  sbig_t sa, sb;
  sbig_from_int_val(&sa, a, "std:divInt");
  sbig_from_int_val(&sb, b, "std:divInt");
  if (sb.mag.len == 0) {
    ubig_free(&sa.mag);
    ubig_free(&sb.mag);
    ctm_trap("integer division by zero");
  }
  ubig_t q;
  ubig_init(&q);
  ubig_divmod(&q, NULL, &sa.mag, &sb.mag);
  ctm_val_t out = ubig_to_int_val(&q, sa.neg != sb.neg);
  ubig_free(&q);
  ubig_free(&sa.mag);
  ubig_free(&sb.mag);
  return out;
}

ctm_val_t ctm_op_modInt(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_int(a) && ctm_is_small_int(b)) {
    int64_t ib = ctm_small_int_val(b);
    if (ib == 0) {
      ctm_trap("integer modulo by zero");
    }
    int64_t ia = ctm_small_int_val(a);
    return ctm_int_from_i64(ia % ib);
  }
  sbig_t sa, sb;
  sbig_from_int_val(&sa, a, "std:modInt");
  sbig_from_int_val(&sb, b, "std:modInt");
  if (sb.mag.len == 0) {
    ubig_free(&sa.mag);
    ubig_free(&sb.mag);
    ctm_trap("integer modulo by zero");
  }
  ubig_t r;
  ubig_init(&r);
  ubig_divmod(NULL, &r, &sa.mag, &sb.mag);
  ctm_val_t out = ubig_to_int_val(&r, sa.neg);
  ubig_free(&r);
  ubig_free(&sa.mag);
  ubig_free(&sb.mag);
  return out;
}

ctm_val_t ctm_op_showInt(ctm_val_t a) {
  if (ctm_is_small_int(a)) {
    char buf[32];
    int len = snprintf(buf, sizeof(buf), "%lld", (long long)ctm_small_int_val(a));
    return ctm_string_from_bytes(buf, (uint32_t)len);
  }
  sbig_t sa;
  sbig_from_int_val(&sa, a, "std:showInt");
  uint32_t slen = 0;
  char* str = ubig_to_cstr(&sa.mag, sa.neg, &slen);
  ctm_val_t out = ctm_string_from_bytes(str, slen);
  free(str);
  ubig_free(&sa.mag);
  return out;
}

ctm_val_t ctm_op_intParse(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:intParse");
  if (str->byte_len == 0) {
    return ctm_make_none();
  }
  uint32_t pos = 0;
  bool neg = false;
  if (str->bytes[0] == '-') {
    neg = true;
    pos = 1;
  } else if (str->bytes[0] == '+') {
    pos = 1;
  }
  if (pos >= str->byte_len) {
    return ctm_make_none();
  }
  ubig_t mag;
  ubig_init(&mag);
  while (pos < str->byte_len) {
    uint8_t ch = (uint8_t)str->bytes[pos];
    if (ch < '0' || ch > '9') {
      ubig_free(&mag);
      return ctm_make_none();
    }
    uint32_t chunk = 0;
    uint32_t mult = 1;
    for (uint32_t k = 0; k < 9U && pos < str->byte_len; k++) {
      uint8_t c = (uint8_t)str->bytes[pos];
      if (c < '0' || c > '9') {
        ubig_free(&mag);
        return ctm_make_none();
      }
      chunk = chunk * 10U + (uint32_t)(c - '0');
      mult *= 10U;
      pos++;
    }
    ubig_mul_u32(&mag, mult);
    ubig_add_u32(&mag, chunk);
  }
  ctm_val_t val = ubig_to_int_val(&mag, neg);
  ubig_free(&mag);
  return ctm_make_some(val);
}

/* Fixed-width signed and unsigned integer oracles */

#define CTM_DEF_SIGNED_FIXED(NAME, LOWER, STYPE, UTYPE, MINVAL, FMT) \
  static inline STYPE ctm_wrap_##LOWER(ctm_val_t v) { \
    return (STYPE)(UTYPE)ctm_int_to_u64_mod(v); \
  } \
  ctm_val_t ctm_op_eq##NAME(ctm_val_t a, ctm_val_t b) { \
    return ctm_make_bool(ctm_wrap_##LOWER(a) == ctm_wrap_##LOWER(b)); \
  } \
  ctm_val_t ctm_op_lt##NAME(ctm_val_t a, ctm_val_t b) { \
    return ctm_make_bool(ctm_wrap_##LOWER(a) < ctm_wrap_##LOWER(b)); \
  } \
  ctm_val_t ctm_op_add##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)((UTYPE)ctm_wrap_##LOWER(a) + (UTYPE)ctm_wrap_##LOWER(b)); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_mul##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)((UTYPE)ctm_wrap_##LOWER(a) * (UTYPE)ctm_wrap_##LOWER(b)); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_neg##NAME(ctm_val_t a) { \
    UTYPE r = (UTYPE)((UTYPE)0 - (UTYPE)ctm_wrap_##LOWER(a)); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_div##NAME(ctm_val_t a, ctm_val_t b) { \
    STYPE sa = ctm_wrap_##LOWER(a); \
    STYPE sb = ctm_wrap_##LOWER(b); \
    if (sb == 0) { ctm_trap("integer division by zero"); } \
    if (sa == (MINVAL) && sb == -1) { return ctm_int_from_i64((int64_t)(MINVAL)); } \
    return ctm_int_from_i64((int64_t)(STYPE)(sa / sb)); \
  } \
  ctm_val_t ctm_op_mod##NAME(ctm_val_t a, ctm_val_t b) { \
    STYPE sa = ctm_wrap_##LOWER(a); \
    STYPE sb = ctm_wrap_##LOWER(b); \
    if (sb == 0) { ctm_trap("integer modulo by zero"); } \
    if (sa == (MINVAL) && sb == -1) { return ctm_make_small_int(0); } \
    return ctm_int_from_i64((int64_t)(STYPE)(sa % sb)); \
  } \
  ctm_val_t ctm_op_show##NAME(ctm_val_t a) { \
    char buf[32]; \
    int len = snprintf(buf, sizeof(buf), FMT, (long long)ctm_wrap_##LOWER(a)); \
    return ctm_string_from_bytes(buf, (uint32_t)len); \
  } \
  ctm_val_t ctm_op_##LOWER##ToInt(ctm_val_t a) { \
    return ctm_int_from_i64((int64_t)ctm_wrap_##LOWER(a)); \
  } \
  ctm_val_t ctm_op_intTo##NAME(ctm_val_t a) { \
    return ctm_int_from_i64((int64_t)ctm_wrap_##LOWER(a)); \
  }

#define CTM_DEF_UNSIGNED_FIXED(NAME, LOWER, UTYPE, FMT) \
  static inline UTYPE ctm_wrap_##LOWER(ctm_val_t v) { \
    return (UTYPE)ctm_int_to_u64_mod(v); \
  } \
  ctm_val_t ctm_op_eq##NAME(ctm_val_t a, ctm_val_t b) { \
    return ctm_make_bool(ctm_wrap_##LOWER(a) == ctm_wrap_##LOWER(b)); \
  } \
  ctm_val_t ctm_op_lt##NAME(ctm_val_t a, ctm_val_t b) { \
    return ctm_make_bool(ctm_wrap_##LOWER(a) < ctm_wrap_##LOWER(b)); \
  } \
  ctm_val_t ctm_op_add##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)(ctm_wrap_##LOWER(a) + ctm_wrap_##LOWER(b)); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_mul##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)(ctm_wrap_##LOWER(a) * ctm_wrap_##LOWER(b)); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_neg##NAME(ctm_val_t a) { \
    UTYPE r = (UTYPE)((UTYPE)0 - ctm_wrap_##LOWER(a)); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_div##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE ua = ctm_wrap_##LOWER(a); \
    UTYPE ub = ctm_wrap_##LOWER(b); \
    if (ub == 0) { ctm_trap("integer division by zero"); } \
    return ctm_int_from_u64((uint64_t)(UTYPE)(ua / ub)); \
  } \
  ctm_val_t ctm_op_mod##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE ua = ctm_wrap_##LOWER(a); \
    UTYPE ub = ctm_wrap_##LOWER(b); \
    if (ub == 0) { ctm_trap("integer modulo by zero"); } \
    return ctm_int_from_u64((uint64_t)(UTYPE)(ua % ub)); \
  } \
  ctm_val_t ctm_op_show##NAME(ctm_val_t a) { \
    char buf[32]; \
    int len = snprintf(buf, sizeof(buf), FMT, (unsigned long long)ctm_wrap_##LOWER(a)); \
    return ctm_string_from_bytes(buf, (uint32_t)len); \
  } \
  ctm_val_t ctm_op_##LOWER##ToInt(ctm_val_t a) { \
    return ctm_int_from_u64((uint64_t)ctm_wrap_##LOWER(a)); \
  } \
  ctm_val_t ctm_op_intTo##NAME(ctm_val_t a) { \
    return ctm_int_from_u64((uint64_t)ctm_wrap_##LOWER(a)); \
  }

CTM_DEF_SIGNED_FIXED(Int8, int8, int8_t, uint8_t, INT8_MIN, "%lld")
CTM_DEF_SIGNED_FIXED(Int16, int16, int16_t, uint16_t, INT16_MIN, "%lld")
CTM_DEF_SIGNED_FIXED(Int32, int32, int32_t, uint32_t, INT32_MIN, "%lld")
CTM_DEF_SIGNED_FIXED(Int64, int64, int64_t, uint64_t, INT64_MIN, "%lld")

CTM_DEF_UNSIGNED_FIXED(UInt8, uint8, uint8_t, "%llu")
CTM_DEF_UNSIGNED_FIXED(UInt16, uint16, uint16_t, "%llu")
CTM_DEF_UNSIGNED_FIXED(UInt32, uint32, uint32_t, "%llu")
CTM_DEF_UNSIGNED_FIXED(UInt64, uint64, uint64_t, "%llu")

/* Fixed-width bitwise oracles (:bits-v1, zero UB across all widths) */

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

#define CTM_DEF_BITS_SIGNED(NAME, LOWER, STYPE, UTYPE, WIDTH) \
  ctm_val_t ctm_op_bitAnd##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)((UTYPE)ctm_wrap_##LOWER(a) & (UTYPE)ctm_wrap_##LOWER(b)); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_bitOr##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)((UTYPE)ctm_wrap_##LOWER(a) | (UTYPE)ctm_wrap_##LOWER(b)); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_bitXor##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)((UTYPE)ctm_wrap_##LOWER(a) ^ (UTYPE)ctm_wrap_##LOWER(b)); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_bitNot##NAME(ctm_val_t a) { \
    UTYPE r = (UTYPE)(~(uint64_t)(UTYPE)ctm_wrap_##LOWER(a)); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_shl##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint32_t k = (uint32_t)ctm_int_to_u64_mod(shift); \
    if (k >= (WIDTH)) { return ctm_make_small_int(0); } \
    uint64_t ua = (uint64_t)(UTYPE)ctm_wrap_##LOWER(a); \
    UTYPE r = (UTYPE)(ua << k); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_shr##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint32_t k = (uint32_t)ctm_int_to_u64_mod(shift); \
    if (k >= (WIDTH)) { return ctm_make_small_int(0); } \
    uint64_t ua = (uint64_t)(UTYPE)ctm_wrap_##LOWER(a); \
    UTYPE r = (UTYPE)(ua >> k); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_sar##NAME(ctm_val_t a, ctm_val_t shift) { \
    STYPE sa = ctm_wrap_##LOWER(a); \
    uint32_t k = (uint32_t)ctm_int_to_u64_mod(shift); \
    if (k >= (WIDTH)) { return ctm_make_small_int(sa < 0 ? -1 : 0); } \
    uint64_t ua = (uint64_t)(UTYPE)sa; \
    UTYPE r; \
    if (sa >= 0) { \
      r = (UTYPE)(ua >> k); \
    } else { \
      uint64_t inv = (uint64_t)(UTYPE)(~ua); \
      r = (UTYPE)(~(inv >> k)); \
    } \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_rotl##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint64_t ua = (uint64_t)(UTYPE)ctm_wrap_##LOWER(a); \
    uint32_t rot = (uint32_t)ctm_int_to_u64_mod(shift) % (WIDTH); \
    UTYPE r = (rot == 0U) ? (UTYPE)ua : (UTYPE)((ua << rot) | (ua >> ((WIDTH) - rot))); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_rotr##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint64_t ua = (uint64_t)(UTYPE)ctm_wrap_##LOWER(a); \
    uint32_t rot = (uint32_t)ctm_int_to_u64_mod(shift) % (WIDTH); \
    UTYPE r = (rot == 0U) ? (UTYPE)ua : (UTYPE)((ua >> rot) | (ua << ((WIDTH) - rot))); \
    return ctm_int_from_i64((int64_t)(STYPE)r); \
  } \
  ctm_val_t ctm_op_popcount##NAME(ctm_val_t a) { \
    uint64_t ua = (uint64_t)(UTYPE)ctm_wrap_##LOWER(a); \
    return ctm_make_small_int((int64_t)ctm_popcount_u64(ua)); \
  } \
  ctm_val_t ctm_op_clz##NAME(ctm_val_t a) { \
    uint64_t ua = (uint64_t)(UTYPE)ctm_wrap_##LOWER(a); \
    return ctm_make_small_int((int64_t)ctm_clz_u64(ua, (WIDTH))); \
  } \
  ctm_val_t ctm_op_ctz##NAME(ctm_val_t a) { \
    uint64_t ua = (uint64_t)(UTYPE)ctm_wrap_##LOWER(a); \
    return ctm_make_small_int((int64_t)ctm_ctz_u64(ua, (WIDTH))); \
  }

#define CTM_DEF_BITS_UNSIGNED(NAME, LOWER, UTYPE, WIDTH) \
  ctm_val_t ctm_op_bitAnd##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)(ctm_wrap_##LOWER(a) & ctm_wrap_##LOWER(b)); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_bitOr##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)(ctm_wrap_##LOWER(a) | ctm_wrap_##LOWER(b)); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_bitXor##NAME(ctm_val_t a, ctm_val_t b) { \
    UTYPE r = (UTYPE)(ctm_wrap_##LOWER(a) ^ ctm_wrap_##LOWER(b)); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_bitNot##NAME(ctm_val_t a) { \
    UTYPE r = (UTYPE)(~(uint64_t)ctm_wrap_##LOWER(a)); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_shl##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint32_t k = (uint32_t)ctm_int_to_u64_mod(shift); \
    if (k >= (WIDTH)) { return ctm_make_small_int(0); } \
    uint64_t ua = (uint64_t)ctm_wrap_##LOWER(a); \
    UTYPE r = (UTYPE)(ua << k); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_shr##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint32_t k = (uint32_t)ctm_int_to_u64_mod(shift); \
    if (k >= (WIDTH)) { return ctm_make_small_int(0); } \
    uint64_t ua = (uint64_t)ctm_wrap_##LOWER(a); \
    UTYPE r = (UTYPE)(ua >> k); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_rotl##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint64_t ua = (uint64_t)ctm_wrap_##LOWER(a); \
    uint32_t rot = (uint32_t)ctm_int_to_u64_mod(shift) % (WIDTH); \
    UTYPE r = (rot == 0U) ? (UTYPE)ua : (UTYPE)((ua << rot) | (ua >> ((WIDTH) - rot))); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_rotr##NAME(ctm_val_t a, ctm_val_t shift) { \
    uint64_t ua = (uint64_t)ctm_wrap_##LOWER(a); \
    uint32_t rot = (uint32_t)ctm_int_to_u64_mod(shift) % (WIDTH); \
    UTYPE r = (rot == 0U) ? (UTYPE)ua : (UTYPE)((ua >> rot) | (ua << ((WIDTH) - rot))); \
    return ctm_int_from_u64((uint64_t)r); \
  } \
  ctm_val_t ctm_op_popcount##NAME(ctm_val_t a) { \
    uint64_t ua = (uint64_t)ctm_wrap_##LOWER(a); \
    return ctm_make_small_int((int64_t)ctm_popcount_u64(ua)); \
  } \
  ctm_val_t ctm_op_clz##NAME(ctm_val_t a) { \
    uint64_t ua = (uint64_t)ctm_wrap_##LOWER(a); \
    return ctm_make_small_int((int64_t)ctm_clz_u64(ua, (WIDTH))); \
  } \
  ctm_val_t ctm_op_ctz##NAME(ctm_val_t a) { \
    uint64_t ua = (uint64_t)ctm_wrap_##LOWER(a); \
    return ctm_make_small_int((int64_t)ctm_ctz_u64(ua, (WIDTH))); \
  }

CTM_DEF_BITS_SIGNED(Int8, int8, int8_t, uint8_t, 8U)
CTM_DEF_BITS_SIGNED(Int16, int16, int16_t, uint16_t, 16U)
CTM_DEF_BITS_SIGNED(Int32, int32, int32_t, uint32_t, 32U)
CTM_DEF_BITS_SIGNED(Int64, int64, int64_t, uint64_t, 64U)

CTM_DEF_BITS_UNSIGNED(UInt8, uint8, uint8_t, 8U)
CTM_DEF_BITS_UNSIGNED(UInt16, uint16, uint16_t, 16U)
CTM_DEF_BITS_UNSIGNED(UInt32, uint32, uint32_t, 32U)
CTM_DEF_BITS_UNSIGNED(UInt64, uint64, uint64_t, 64U)

/* Nat, Fin, and termination measure oracles */

ctm_val_t ctm_op_decPositive(ctm_val_t n) {
  bool pos = false;
  if (ctm_is_small_int(n)) {
    pos = (ctm_small_int_val(n) > 0);
  } else {
    sbig_t s;
    sbig_from_int_val(&s, n, "std:decPositive");
    pos = (!s.neg && s.mag.len > 0);
    ubig_free(&s.mag);
  }
  ctm_val_t slot = CTM_UNIT;
  if (pos) {
    return ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Yes", NULL, 1, &slot);
  }
  return ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "No", NULL, 1, &slot);
}

ctm_val_t ctm_op_intMeasure(ctm_val_t n) {
  if (ctm_is_small_int(n)) {
    int64_t ia = ctm_small_int_val(n);
    return ctm_make_small_nat(ia > 0 ? (uint64_t)ia : 0ULL);
  }
  sbig_t s;
  sbig_from_int_val(&s, n, "std:intMeasure");
  ctm_val_t out = (s.neg || s.mag.len == 0) ? ctm_make_small_nat(0) : ubig_to_nat_val(&s.mag);
  ubig_free(&s.mag);
  return out;
}

ctm_val_t ctm_op_intMeasureStep(ctm_val_t n) {
  (void)n;
  return CTM_UNIT;
}

ctm_val_t ctm_op_plus(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    uint64_t ua = ctm_small_nat_val(a);
    uint64_t ub = ctm_small_nat_val(b);
    return ctm_nat_from_u64(ua + ub);
  }
  ubig_t ua, ub, res;
  ubig_from_nat_val(&ua, a, "std:plus");
  ubig_from_nat_val(&ub, b, "std:plus");
  ubig_init(&res);
  ubig_add(&res, &ua, &ub);
  ctm_val_t out = ubig_to_nat_val(&res);
  ubig_free(&res);
  ubig_free(&ua);
  ubig_free(&ub);
  return out;
}

ctm_val_t ctm_op_mulNat(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    uint64_t ua = ctm_small_nat_val(a);
    uint64_t ub = ctm_small_nat_val(b);
    if (ua <= 0xFFFFFFFFULL && ub <= 0xFFFFFFFFULL) {
      return ctm_nat_from_u64(ua * ub);
    }
  }
  ubig_t ua, ub, res;
  ubig_from_nat_val(&ua, a, "std:mulNat");
  ubig_from_nat_val(&ub, b, "std:mulNat");
  ubig_init(&res);
  ubig_mul(&res, &ua, &ub);
  ctm_val_t out = ubig_to_nat_val(&res);
  ubig_free(&res);
  ubig_free(&ua);
  ubig_free(&ub);
  return out;
}

ctm_val_t ctm_op_eqNat(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    return ctm_make_bool(a == b);
  }
  ubig_t ua, ub;
  ubig_from_nat_val(&ua, a, "std:eqNat");
  ubig_from_nat_val(&ub, b, "std:eqNat");
  bool eq = (ubig_cmp(&ua, &ub) == 0);
  ubig_free(&ua);
  ubig_free(&ub);
  return ctm_make_bool(eq);
}

ctm_val_t ctm_op_lessNat(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    return ctm_make_bool(ctm_small_nat_val(a) < ctm_small_nat_val(b));
  }
  ubig_t ua, ub;
  ubig_from_nat_val(&ua, a, "std:lessNat");
  ubig_from_nat_val(&ub, b, "std:lessNat");
  bool lt = (ubig_cmp(&ua, &ub) < 0);
  ubig_free(&ua);
  ubig_free(&ub);
  return ctm_make_bool(lt);
}

ctm_val_t ctm_op_natSub(ctm_val_t a, ctm_val_t b) {
  if (ctm_is_small_nat(a) && ctm_is_small_nat(b)) {
    uint64_t ua = ctm_small_nat_val(a);
    uint64_t ub = ctm_small_nat_val(b);
    return ctm_make_small_nat((ua > ub) ? (ua - ub) : 0ULL);
  }
  ubig_t ua, ub, res;
  ubig_from_nat_val(&ua, a, "std:natSub");
  ubig_from_nat_val(&ub, b, "std:natSub");
  ubig_init(&res);
  ctm_val_t out;
  if (ubig_cmp(&ua, &ub) <= 0) {
    out = ctm_make_small_nat(0);
  } else {
    ubig_sub(&res, &ua, &ub);
    out = ubig_to_nat_val(&res);
  }
  ubig_free(&res);
  ubig_free(&ua);
  ubig_free(&ub);
  return out;
}

ctm_val_t ctm_op_natToInt(ctm_val_t n) {
  if (ctm_is_small_nat(n)) {
    return ctm_int_from_u64(ctm_small_nat_val(n));
  }
  ubig_t u;
  ubig_from_nat_val(&u, n, "std:natToInt");
  ctm_val_t out = ubig_to_int_val(&u, false);
  ubig_free(&u);
  return out;
}

ctm_val_t ctm_op_finToInt(ctm_val_t bound, ctm_val_t fi) {
  if (ctm_nat_is_zero(bound)) {
    return ctm_make_small_int(0);
  }
  if (ctm_is_small_fin(fi)) {
    return ctm_int_from_u64(ctm_small_fin_val(fi));
  }
  ubig_t u;
  ubig_from_fin_val(&u, fi, "std:finToInt");
  ctm_val_t out = ubig_to_int_val(&u, false);
  ubig_free(&u);
  return out;
}

ctm_val_t ctm_op_integerToFin(ctm_val_t idx, ctm_val_t bound) {
  if (ctm_is_small_int(idx) && ctm_is_small_nat(bound)) {
    int64_t ii = ctm_small_int_val(idx);
    uint64_t nb = ctm_small_nat_val(bound);
    if (ii >= 0 && (uint64_t)ii < nb) {
      return ctm_make_some(ctm_make_fin((uint64_t)ii));
    }
    return ctm_make_none();
  }
  sbig_t si;
  ubig_t ub;
  sbig_from_int_val(&si, idx, "std:integerToFin");
  ubig_from_nat_val(&ub, bound, "std:integerToFin");
  ctm_val_t out;
  if (!si.neg && ubig_cmp(&si.mag, &ub) < 0) {
    out = ctm_make_some(ubig_to_fin_val(&si.mag));
  } else {
    out = ctm_make_none();
  }
  ubig_free(&si.mag);
  ubig_free(&ub);
  return out;
}

ctm_val_t ctm_op_uint64ToFin(ctm_val_t idx, ctm_val_t bound) {
  uint64_t u = ctm_int_to_u64_mod(idx);
  uint64_t nb = 0ULL;
  if (!ctm_nat_to_u64_checked(bound, &nb)) {
    return ctm_make_some(ctm_make_fin(u));
  }
  if (u < nb) {
    return ctm_make_some(ctm_make_fin(u));
  }
  return ctm_make_none();
}

ctm_val_t ctm_op_natToFin(ctm_val_t idx, ctm_val_t bound) {
  if (ctm_is_small_nat(idx) && ctm_is_small_nat(bound)) {
    uint64_t ni = ctm_small_nat_val(idx);
    uint64_t nb = ctm_small_nat_val(bound);
    if (ni < nb) {
      return ctm_make_some(ctm_make_fin(ni));
    }
    return ctm_make_none();
  }
  ubig_t ui, ub;
  ubig_from_nat_val(&ui, idx, "std:natToFin");
  ubig_from_nat_val(&ub, bound, "std:natToFin");
  ctm_val_t out;
  if (ubig_cmp(&ui, &ub) < 0) {
    out = ctm_make_some(ubig_to_fin_val(&ui));
  } else {
    out = ctm_make_none();
  }
  ubig_free(&ui);
  ubig_free(&ub);
  return out;
}

ctm_val_t ctm_op_half(ctm_val_t n) {
  if (ctm_is_small_nat(n)) {
    return ctm_make_small_nat(ctm_small_nat_val(n) >> 1);
  }
  ubig_t u, res;
  ubig_from_nat_val(&u, n, "std:half");
  ubig_init(&res);
  ubig_shr(&res, &u, 1U);
  ctm_val_t out = ubig_to_nat_val(&res);
  ubig_free(&res);
  ubig_free(&u);
  return out;
}

ctm_val_t ctm_op_isOdd(ctm_val_t n) {
  if (ctm_is_small_nat(n)) {
    return ctm_make_bool((ctm_small_nat_val(n) & 1ULL) != 0ULL);
  }
  ubig_t u;
  ubig_from_nat_val(&u, n, "std:isOdd");
  bool odd = (u.len > 0 && (u.limbs[0] & 1U) != 0U);
  ubig_free(&u);
  return ctm_make_bool(odd);
}

ctm_val_t ctm_op_pred(ctm_val_t n) {
  if (ctm_nat_is_zero(n)) {
    return ctm_make_none();
  }
  return ctm_make_some(ctm_nat_pred_owned(n));
}

ctm_val_t ctm_nat_succ_consume(ctm_val_t x) {
  if (ctm_is_small_nat(x)) {
    uint64_t n = ctm_small_nat_val(x);
    return ctm_nat_from_u64(n + 1ULL);
  }
  ubig_t u;
  ubig_from_nat_val(&u, x, "std:Nat:ctor:S");
  ubig_add_u32(&u, 1U);
  ctm_val_t out = ubig_to_nat_val(&u);
  ubig_free(&u);
  ctm_dec(x);
  return out;
}

ctm_val_t ctm_nat_pred_owned(ctm_val_t scrut) {
  if (ctm_is_small_nat(scrut)) {
    uint64_t n = ctm_small_nat_val(scrut);
    if (n == 0) {
      ctm_trap("nat pred on zero");
    }
    return ctm_make_small_nat(n - 1ULL);
  }
  ubig_t u;
  ubig_from_nat_val(&u, scrut, "nat-pred");
  if (u.len == 0) {
    ubig_free(&u);
    ctm_trap("nat pred on zero");
  }
  ubig_sub_u32(&u, 1U);
  ctm_val_t out = ubig_to_nat_val(&u);
  ubig_free(&u);
  return out;
}

ctm_val_t ctm_fin_succ_consume(ctm_val_t x) {
  if (ctm_is_small_fin(x)) {
    uint64_t n = ctm_small_fin_val(x);
    return ctm_make_fin(n + 1ULL);
  }
  ubig_t u;
  ubig_from_fin_val(&u, x, "std:Fin:ctor:FS");
  ubig_add_u32(&u, 1U);
  ctm_val_t out = ubig_to_fin_val(&u);
  ubig_free(&u);
  ctm_dec(x);
  return out;
}

ctm_val_t ctm_fin_pred_owned(ctm_val_t scrut) {
  if (ctm_is_small_fin(scrut)) {
    uint64_t n = ctm_small_fin_val(scrut);
    if (n == 0) {
      ctm_trap("fin pred on zero");
    }
    return ctm_make_small_fin(n - 1ULL);
  }
  ubig_t u;
  ubig_from_fin_val(&u, scrut, "fin-pred");
  if (u.len == 0) {
    ubig_free(&u);
    ctm_trap("fin pred on zero");
  }
  ubig_sub_u32(&u, 1U);
  ctm_val_t out = ubig_to_fin_val(&u);
  ubig_free(&u);
  return out;
}

/* Exact-rational IEEE-754 helpers */

static uint64_t ubig_to_ieee_bits(const ubig_t* mag, bool neg,
                                  uint32_t sig_bits, int exp_bias, int max_exp) {
  if (mag->len == 0) {
    return neg ? (UINT64_C(1) << (sig_bits == 53U ? 63U : 31U)) : 0ULL;
  }
  uint64_t blen = ubig_bitlen(mag);
  int64_t exp = (int64_t)blen - 1;
  uint64_t sig = 0ULL;

  if (blen <= sig_bits) {
    uint64_t val = 0ULL;
    (void)ubig_to_u64(mag, &val);
    sig = val << (sig_bits - (uint32_t)blen);
  } else {
    uint64_t drop = blen - sig_bits;
    ubig_t top;
    ubig_init(&top);
    ubig_shr(&top, mag, (uint32_t)drop);
    (void)ubig_to_u64(&top, &sig);
    ubig_free(&top);

    bool half = ubig_get_bit(mag, drop - 1ULL);
    bool sticky = ubig_has_low_bits_set(mag, drop - 1ULL);
    if (half && (sticky || (sig & 1ULL) != 0ULL)) {
      sig++;
      if (sig == (UINT64_C(1) << sig_bits)) {
        sig >>= 1;
        exp++;
      }
    }
  }

  uint32_t exp_shift = sig_bits - 1U;
  uint64_t sign_bit = neg ? (UINT64_C(1) << (sig_bits == 53U ? 63U : 31U)) : 0ULL;
  if (exp > max_exp) {
    uint64_t inf_exp = (uint64_t)(max_exp + exp_bias + 1);
    return sign_bit | (inf_exp << exp_shift);
  }
  uint64_t biased = (uint64_t)(exp + exp_bias);
  uint64_t frac_mask = (UINT64_C(1) << exp_shift) - 1ULL;
  return sign_bit | (biased << exp_shift) | (sig & frac_mask);
}

double ctm_bigint_to_double(ctm_val_t v) {
  if (ctm_is_small_int(v)) {
    return (double)ctm_small_int_val(v);
  }
  sbig_t s;
  sbig_from_int_val(&s, v, "std:floatFromInt");
  uint64_t bits = ubig_to_ieee_bits(&s.mag, s.neg, 53U, 1023, 1023);
  ubig_free(&s.mag);
  double out = 0.0;
  memcpy(&out, &bits, sizeof(double));
  return out;
}

float ctm_bigint_to_float32(ctm_val_t v) {
  if (ctm_is_small_int(v)) {
    int64_t n = ctm_small_int_val(v);
    sbig_t s;
    ubig_init(&s.mag);
    s.neg = (n < 0);
    ubig_set_u64(&s.mag, s.neg ? (0ULL - (uint64_t)n) : (uint64_t)n);
    uint32_t bits = (uint32_t)ubig_to_ieee_bits(&s.mag, s.neg, 24U, 127, 127);
    ubig_free(&s.mag);
    float out = 0.0f;
    memcpy(&out, &bits, sizeof(float));
    return out;
  }
  sbig_t s;
  sbig_from_int_val(&s, v, "std:float32FromInt");
  uint32_t bits = (uint32_t)ubig_to_ieee_bits(&s.mag, s.neg, 24U, 127, 127);
  ubig_free(&s.mag);
  float out = 0.0f;
  memcpy(&out, &bits, sizeof(float));
  return out;
}

ctm_val_t ctm_bigint_from_double_exact(double value, int round_mode) {
  if (isnan(value) || isinf(value)) {
    ctm_trap("floatFloor, floatCeil, and floatRound require a finite Float");
  }
  double rounded;
  if (round_mode < 0) {
    rounded = floor(value);
  } else if (round_mode > 0) {
    rounded = ceil(value);
  } else {
    /* Banker's rounding (round half to even). */
    double f = floor(value);
    double diff = value - f;
    if (diff < 0.5) {
      rounded = f;
    } else if (diff > 0.5) {
      rounded = f + 1.0;
    } else {
      double half = f * 0.5;
      rounded = (half == floor(half)) ? f : (f + 1.0);
    }
  }
  if (rounded == 0.0) {
    return ctm_make_small_int(0);
  }
  uint64_t bits = 0ULL;
  memcpy(&bits, &rounded, sizeof(double));
  bool neg = (bits >> 63) != 0ULL;
  uint32_t exp_bits = (uint32_t)((bits >> 52) & 0x7FFULL);
  uint64_t frac = bits & ((UINT64_C(1) << 52) - 1ULL);
  uint64_t sig = (UINT64_C(1) << 52) | frac;
  int exp2 = (int)exp_bits - 1075;

  ubig_t mag;
  ubig_init(&mag);
  ubig_set_u64(&mag, sig);
  if (exp2 > 0) {
    ubig_shl(&mag, &mag, (uint32_t)exp2);
  } else if (exp2 < 0) {
    ubig_shr(&mag, &mag, (uint32_t)(-exp2));
  }
  ctm_val_t out = ubig_to_int_val(&mag, neg);
  ubig_free(&mag);
  return out;
}

static uint32_t ubig_div_digit(ubig_t* r, const ubig_t* s) {
  ubig_t q, rem;
  ubig_init(&q);
  ubig_init(&rem);
  ubig_divmod(&q, &rem, r, s);
  uint32_t d = (q.len > 0) ? q.limbs[0] : 0U;
  ubig_copy(r, &rem);
  ubig_free(&q);
  ubig_free(&rem);
  return d;
}

/* Burger-Dybvig Dragon4 shortest round-trip fixed decimal formatting matching SBCL ~F. */
ctm_val_t ctm_bigint_format_float(double value, bool is_f32) {
  if (isnan(value)) {
    return ctm_string_from_bytes("NaN", 3);
  }
  if (isinf(value)) {
    if (signbit(value)) {
      return ctm_string_from_bytes("-Infinity", 9);
    }
    return ctm_string_from_bytes("Infinity", 8);
  }

  bool neg = false;
  uint64_t sig = 0ULL;
  int exp2 = 0;
  bool low_closer = false;

  if (is_f32) {
    float f32 = (float)value;
    uint32_t bits = 0U;
    memcpy(&bits, &f32, sizeof(float));
    neg = (bits >> 31) != 0U;
    uint32_t exp_bits = (bits >> 23) & 0xFFU;
    uint32_t frac = bits & ((1U << 23) - 1U);
    if (exp_bits == 0U && frac == 0U) {
      return neg ? ctm_string_from_bytes("-0.0", 4) : ctm_string_from_bytes("0.0", 3);
    }
    if (exp_bits == 0U) {
      sig = (uint64_t)frac;
      exp2 = -149;
    } else {
      sig = (UINT64_C(1) << 23) | (uint64_t)frac;
      exp2 = (int)exp_bits - 150;
      low_closer = (frac == 0U && exp_bits > 1U);
    }
  } else {
    uint64_t bits = 0ULL;
    memcpy(&bits, &value, sizeof(double));
    neg = (bits >> 63) != 0ULL;
    uint32_t exp_bits = (uint32_t)((bits >> 52) & 0x7FFULL);
    uint64_t frac = bits & ((UINT64_C(1) << 52) - 1ULL);
    if (exp_bits == 0U && frac == 0ULL) {
      return neg ? ctm_string_from_bytes("-0.0", 4) : ctm_string_from_bytes("0.0", 3);
    }
    if (exp_bits == 0U) {
      sig = frac;
      exp2 = -1074;
    } else {
      sig = (UINT64_C(1) << 52) | frac;
      exp2 = (int)exp_bits - 1075;
      low_closer = (frac == 0ULL && exp_bits > 1U);
    }
  }

  bool is_even = ((sig & 1ULL) == 0ULL);
  ubig_t r, s, mp, mm, tmp, tmp2;
  ubig_init(&r);
  ubig_init(&s);
  ubig_init(&mp);
  ubig_init(&mm);
  ubig_init(&tmp);
  ubig_init(&tmp2);

  ubig_set_u64(&r, sig);
  ubig_set_u64(&s, 1ULL);
  ubig_set_u64(&mp, 1ULL);
  ubig_set_u64(&mm, 1ULL);

  if (exp2 >= 0) {
    if (!low_closer) {
      ubig_shl(&r, &r, (uint32_t)(exp2 + 1));
      ubig_set_u64(&s, 2ULL);
      ubig_shl(&mp, &mp, (uint32_t)exp2);
      ubig_shl(&mm, &mm, (uint32_t)exp2);
    } else {
      ubig_shl(&r, &r, (uint32_t)(exp2 + 2));
      ubig_set_u64(&s, 4ULL);
      ubig_shl(&mp, &mp, (uint32_t)(exp2 + 1));
      ubig_shl(&mm, &mm, (uint32_t)exp2);
    }
  } else {
    uint32_t neg_e = (uint32_t)(-exp2);
    if (!low_closer) {
      ubig_shl(&r, &r, 1U);
      ubig_shl(&s, &s, neg_e + 1U);
    } else {
      ubig_shl(&r, &r, 2U);
      ubig_shl(&s, &s, neg_e + 2U);
      ubig_set_u64(&mp, 2ULL);
    }
  }

  /* Estimate decimal exponent k and refine exactly with bigint comparisons. */
  uint64_t sig_blen = ubig_bitlen(&r);
  int approx_log2 = (int)sig_blen - (int)ubig_bitlen(&s);
  int k = (int)ceil((double)approx_log2 * 0.3010299956639812);
  if (k > 0) {
    ubig_mul_pow10(&s, (uint32_t)k);
  } else if (k < 0) {
    uint32_t pk = (uint32_t)(-k);
    ubig_mul_pow10(&r, pk);
    ubig_mul_pow10(&mp, pk);
    ubig_mul_pow10(&mm, pk);
  }

  for (;;) {
    ubig_add(&tmp, &r, &mp);
    int c = ubig_cmp(&tmp, &s);
    if (is_even ? (c >= 0) : (c > 0)) {
      ubig_mul_u32(&s, 10U);
      k++;
    } else {
      break;
    }
  }
  for (;;) {
    ubig_add(&tmp, &r, &mp);
    ubig_mul_u32(&tmp, 10U);
    int c = ubig_cmp(&tmp, &s);
    if (is_even ? (c < 0) : (c <= 0)) {
      ubig_mul_u32(&r, 10U);
      ubig_mul_u32(&mp, 10U);
      ubig_mul_u32(&mm, 10U);
      k--;
    } else {
      break;
    }
  }

  char digits[32];
  uint32_t ndigits = 0;
  for (;;) {
    ubig_mul_u32(&r, 10U);
    uint32_t d = ubig_div_digit(&r, &s);
    ubig_mul_u32(&mp, 10U);
    ubig_mul_u32(&mm, 10U);

    int lc = ubig_cmp(&r, &mm);
    bool low = is_even ? (lc <= 0) : (lc < 0);
    ubig_add(&tmp, &r, &mp);
    int hc = ubig_cmp(&tmp, &s);
    bool high = is_even ? (hc >= 0) : (hc > 0);

    if (!low && !high) {
      digits[ndigits++] = (char)('0' + d);
    } else if (low && !high) {
      digits[ndigits++] = (char)('0' + d);
      break;
    } else if (!low && high) {
      digits[ndigits++] = (char)('0' + d + 1U);
      break;
    } else {
      ubig_add(&tmp2, &r, &r);
      int tc = ubig_cmp(&tmp2, &s);
      if (tc < 0 || (tc == 0 && (d & 1U) == 0U)) {
        digits[ndigits++] = (char)('0' + d);
      } else {
        digits[ndigits++] = (char)('0' + d + 1U);
      }
      break;
    }
  }

  ubig_free(&r);
  ubig_free(&s);
  ubig_free(&mp);
  ubig_free(&mm);
  ubig_free(&tmp);
  ubig_free(&tmp2);

  /* Render fixed-point string with at least one digit on each side of '.'. */
  size_t out_len;
  if (k <= 0) {
    out_len = (neg ? 1U : 0U) + 2U + (size_t)(-k) + ndigits;
  } else if ((uint32_t)k < ndigits) {
    out_len = (neg ? 1U : 0U) + ndigits + 1U;
  } else {
    out_len = (neg ? 1U : 0U) + (size_t)k + 2U;
  }

  char* buf = (char*)malloc(out_len + 1U);
  if (buf == NULL) {
    ctm_trap("out of memory in showFloat");
  }
  size_t pos = 0;
  if (neg) {
    buf[pos++] = '-';
  }
  if (k <= 0) {
    buf[pos++] = '0';
    buf[pos++] = '.';
    for (int z = 0; z < -k; z++) {
      buf[pos++] = '0';
    }
    memcpy(buf + pos, digits, ndigits);
    pos += ndigits;
  } else if ((uint32_t)k < ndigits) {
    memcpy(buf + pos, digits, (size_t)k);
    pos += (size_t)k;
    buf[pos++] = '.';
    memcpy(buf + pos, digits + k, ndigits - (uint32_t)k);
    pos += (size_t)(ndigits - (uint32_t)k);
  } else {
    memcpy(buf + pos, digits, ndigits);
    pos += ndigits;
    for (uint32_t z = ndigits; z < (uint32_t)k; z++) {
      buf[pos++] = '0';
    }
    buf[pos++] = '.';
    buf[pos++] = '0';
  }
  buf[pos] = '\0';

  ctm_val_t out = ctm_string_from_bytes(buf, (uint32_t)pos);
  free(buf);
  return out;
}

/* Exact rational round-half-to-even fixed decimal formatting. */
ctm_val_t ctm_bigint_format_float_fixed(double value, uint32_t digits) {
  if (isnan(value)) {
    return ctm_string_from_bytes("NaN", 3);
  }
  if (isinf(value)) {
    if (signbit(value)) {
      return ctm_string_from_bytes("-Infinity", 9);
    }
    return ctm_string_from_bytes("Infinity", 8);
  }

  uint64_t bits = 0ULL;
  memcpy(&bits, &value, sizeof(double));
  bool neg = (bits >> 63) != 0ULL;
  uint32_t exp_bits = (uint32_t)((bits >> 52) & 0x7FFULL);
  uint64_t frac = bits & ((UINT64_C(1) << 52) - 1ULL);

  ubig_t scaled;
  ubig_init(&scaled);

  if (exp_bits != 0U || frac != 0ULL) {
    uint64_t sig;
    int exp2;
    if (exp_bits == 0U) {
      sig = frac;
      exp2 = -1074;
    } else {
      sig = (UINT64_C(1) << 52) | frac;
      exp2 = (int)exp_bits - 1075;
    }

    ubig_t num, den, rem, two_rem;
    ubig_init(&num);
    ubig_init(&den);
    ubig_init(&rem);
    ubig_init(&two_rem);

    ubig_set_u64(&num, sig);
    ubig_mul_pow10(&num, digits);
    ubig_set_u64(&den, 1ULL);

    if (exp2 >= 0) {
      ubig_shl(&num, &num, (uint32_t)exp2);
      ubig_copy(&scaled, &num);
    } else {
      ubig_shl(&den, &den, (uint32_t)(-exp2));
      ubig_divmod(&scaled, &rem, &num, &den);
      ubig_add(&two_rem, &rem, &rem);
      int cmp = ubig_cmp(&two_rem, &den);
      bool is_odd = (scaled.len > 0 && (scaled.limbs[0] & 1U) != 0U);
      if (cmp > 0 || (cmp == 0 && is_odd)) {
        ubig_add_u32(&scaled, 1U);
      }
    }

    ubig_free(&num);
    ubig_free(&den);
    ubig_free(&rem);
    ubig_free(&two_rem);
  }

  uint32_t slen = 0;
  char* raw = ubig_to_cstr(&scaled, false, &slen);
  ubig_free(&scaled);

  if (digits == 0) {
    if (!neg) {
      ctm_val_t out = ctm_string_from_bytes(raw, slen);
      free(raw);
      return out;
    }
    char* buf = (char*)malloc((size_t)slen + 2U);
    if (buf == NULL) {
      free(raw);
      ctm_trap("out of memory");
    }
    buf[0] = '-';
    memcpy(buf + 1, raw, slen + 1U);
    ctm_val_t out = ctm_string_from_bytes(buf, slen + 1U);
    free(buf);
    free(raw);
    return out;
  }

  size_t total;
  if (slen <= digits) {
    total = (neg ? 1U : 0U) + 2U + digits;
  } else {
    total = (neg ? 1U : 0U) + slen + 1U;
  }
  char* buf = (char*)malloc(total + 1U);
  if (buf == NULL) {
    free(raw);
    ctm_trap("out of memory");
  }
  size_t pos = 0;
  if (neg) {
    buf[pos++] = '-';
  }
  if (slen <= digits) {
    buf[pos++] = '0';
    buf[pos++] = '.';
    for (uint32_t z = 0; z < digits - slen; z++) {
      buf[pos++] = '0';
    }
    memcpy(buf + pos, raw, slen);
    pos += slen;
  } else {
    uint32_t int_digits = slen - digits;
    memcpy(buf + pos, raw, int_digits);
    pos += int_digits;
    buf[pos++] = '.';
    memcpy(buf + pos, raw + int_digits, digits);
    pos += digits;
  }
  buf[pos] = '\0';
  ctm_val_t out = ctm_string_from_bytes(buf, (uint32_t)pos);
  free(buf);
  free(raw);
  return out;
}

/* Exact rational round-nearest-even float parser matching primitive-runtime.lisp. */
bool ctm_bigint_parse_float(const char* bytes, uint32_t byte_len, double* out) {
  if (byte_len == 0) {
    return false;
  }
  uint32_t index = 0;
  bool negative = false;
  if (bytes[0] == '-') {
    negative = true;
    index = 1;
  } else if (bytes[0] == '+') {
    index = 1;
  }

  uint32_t digit_count = 0;
  uint32_t fraction_digits = 0;
  uint32_t sig_start_seen = 0;
  uint32_t sig_digits = 0;
  ubig_t mantissa;
  ubig_init(&mantissa);

  while (index < byte_len && bytes[index] >= '0' && bytes[index] <= '9') {
    uint32_t d = (uint32_t)(bytes[index] - '0');
    if (sig_start_seen || d != 0U) {
      sig_start_seen = 1;
      sig_digits++;
      ubig_mul_u32(&mantissa, 10U);
      ubig_add_u32(&mantissa, d);
    }
    digit_count++;
    index++;
  }
  if (index < byte_len && bytes[index] == '.') {
    index++;
    while (index < byte_len && bytes[index] >= '0' && bytes[index] <= '9') {
      uint32_t d = (uint32_t)(bytes[index] - '0');
      if (sig_start_seen || d != 0U) {
        sig_start_seen = 1;
        sig_digits++;
        ubig_mul_u32(&mantissa, 10U);
        ubig_add_u32(&mantissa, d);
      }
      digit_count++;
      fraction_digits++;
      index++;
    }
  }
  if (digit_count == 0) {
    ubig_free(&mantissa);
    return false;
  }

  int64_t exponent = 0;
  int64_t exponent_sign = 1;
  if (index < byte_len && (bytes[index] == 'e' || bytes[index] == 'E')) {
    index++;
    if (index < byte_len && (bytes[index] == '-' || bytes[index] == '+')) {
      if (bytes[index] == '-') {
        exponent_sign = -1;
      }
      index++;
    }
    uint32_t exp_digits = 0;
    while (index < byte_len && bytes[index] >= '0' && bytes[index] <= '9') {
      if (exponent < 100000) {
        exponent = exponent * 10 + (int64_t)(bytes[index] - '0');
      }
      exp_digits++;
      index++;
    }
    if (exp_digits == 0) {
      ubig_free(&mantissa);
      return false;
    }
  }
  if (index != byte_len) {
    ubig_free(&mantissa);
    return false;
  }

  double signed_zero = negative ? -0.0 : 0.0;
  if (mantissa.len == 0) {
    ubig_free(&mantissa);
    *out = signed_zero;
    return true;
  }

  int64_t signed_exp = exponent_sign * exponent;
  int64_t scale = signed_exp - (int64_t)fraction_digits;
  int64_t magnitude_order = scale + (int64_t)sig_digits;
  if (magnitude_order > 310) {
    ubig_free(&mantissa);
    return false;
  }
  if (magnitude_order < -340) {
    ubig_free(&mantissa);
    *out = signed_zero;
    return true;
  }

  ubig_t num, den;
  ubig_init(&num);
  ubig_init(&den);
  ubig_copy(&num, &mantissa);
  ubig_free(&mantissa);
  ubig_set_u64(&den, 1ULL);

  if (scale >= 0) {
    ubig_mul_pow10(&num, (uint32_t)scale);
  } else {
    ubig_mul_pow10(&den, (uint32_t)(-scale));
  }

  /* Compute exact floor(log2(num / den)). */
  int64_t e = (int64_t)ubig_bitlen(&num) - (int64_t)ubig_bitlen(&den);
  ubig_t cmp_l, cmp_r;
  ubig_init(&cmp_l);
  ubig_init(&cmp_r);
  if (e >= 0) {
    ubig_copy(&cmp_l, &num);
    ubig_shl(&cmp_r, &den, (uint32_t)e);
  } else {
    ubig_shl(&cmp_l, &num, (uint32_t)(-e));
    ubig_copy(&cmp_r, &den);
  }
  if (ubig_cmp(&cmp_l, &cmp_r) < 0) {
    e--;
  }
  ubig_free(&cmp_l);
  ubig_free(&cmp_r);

  if (e >= 1024) {
    ubig_free(&num);
    ubig_free(&den);
    return false;
  }
  if (e < -1075) {
    ubig_free(&num);
    ubig_free(&den);
    *out = signed_zero;
    return true;
  }

  int64_t shift;
  int64_t biased_exp;
  if (e >= -1022) {
    shift = 52 - e;
    biased_exp = e + 1023;
  } else {
    shift = 1074;
    biased_exp = 0;
  }

  if (shift > 0) {
    ubig_shl(&num, &num, (uint32_t)shift);
  } else if (shift < 0) {
    ubig_shl(&den, &den, (uint32_t)(-shift));
  }

  ubig_t q_big, rem, two_rem;
  ubig_init(&q_big);
  ubig_init(&rem);
  ubig_init(&two_rem);
  ubig_divmod(&q_big, &rem, &num, &den);

  uint64_t q = 0ULL;
  (void)ubig_to_u64(&q_big, &q);
  ubig_add(&two_rem, &rem, &rem);
  int rc = ubig_cmp(&two_rem, &den);
  if (rc > 0 || (rc == 0 && (q & 1ULL) != 0ULL)) {
    q++;
  }

  ubig_free(&q_big);
  ubig_free(&rem);
  ubig_free(&two_rem);
  ubig_free(&num);
  ubig_free(&den);

  if (biased_exp == 0) {
    if (q == (UINT64_C(1) << 52)) {
      biased_exp = 1;
      q = 0ULL;
    }
  } else if (q == (UINT64_C(1) << 53)) {
    q >>= 1;
    biased_exp++;
    if (biased_exp >= 2047) {
      return false;
    }
  }

  uint64_t bits = (negative ? (UINT64_C(1) << 63) : 0ULL) |
                  ((uint64_t)biased_exp << 52) |
                  (q & ((UINT64_C(1) << 52) - 1ULL));
  double res = 0.0;
  memcpy(&res, &bits, sizeof(double));
  *out = res;
  return true;
}
