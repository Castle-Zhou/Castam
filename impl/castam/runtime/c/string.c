#include "castam_rt.h"

#include <stdlib.h>
#include <string.h>

static uint32_t ctm_utf8_decode(const char* bytes, uint32_t byte_len, uint32_t* pos) {
  uint32_t i = *pos;
  uint8_t b0 = (uint8_t)bytes[i];
  if (b0 < 0x80U) {
    *pos = i + 1;
    return (uint32_t)b0;
  }
  if ((b0 & 0xE0U) == 0xC0U && i + 1 < byte_len) {
    uint8_t b1 = (uint8_t)bytes[i + 1];
    *pos = i + 2;
    return (((uint32_t)(b0 & 0x1FU)) << 6) | (uint32_t)(b1 & 0x3FU);
  }
  if ((b0 & 0xF0U) == 0xE0U && i + 2 < byte_len) {
    uint8_t b1 = (uint8_t)bytes[i + 1];
    uint8_t b2 = (uint8_t)bytes[i + 2];
    *pos = i + 3;
    return (((uint32_t)(b0 & 0x0FU)) << 12) |
           (((uint32_t)(b1 & 0x3FU)) << 6) |
           (uint32_t)(b2 & 0x3FU);
  }
  if ((b0 & 0xF8U) == 0xF0U && i + 3 < byte_len) {
    uint8_t b1 = (uint8_t)bytes[i + 1];
    uint8_t b2 = (uint8_t)bytes[i + 2];
    uint8_t b3 = (uint8_t)bytes[i + 3];
    *pos = i + 4;
    return (((uint32_t)(b0 & 0x07U)) << 18) |
           (((uint32_t)(b1 & 0x3FU)) << 12) |
           (((uint32_t)(b2 & 0x3FU)) << 6) |
           (uint32_t)(b3 & 0x3FU);
  }
  *pos = i + 1;
  return (uint32_t)b0;
}

static uint32_t ctm_utf8_encode(uint32_t cp, char out[4]) {
  if (cp <= 0x7FU) {
    out[0] = (char)cp;
    return 1;
  }
  if (cp <= 0x7FFU) {
    out[0] = (char)(0xC0U | (cp >> 6));
    out[1] = (char)(0x80U | (cp & 0x3FU));
    return 2;
  }
  if (cp <= 0xFFFFU) {
    out[0] = (char)(0xE0U | (cp >> 12));
    out[1] = (char)(0x80U | ((cp >> 6) & 0x3FU));
    out[2] = (char)(0x80U | (cp & 0x3FU));
    return 3;
  }
  out[0] = (char)(0xF0U | (cp >> 18));
  out[1] = (char)(0x80U | ((cp >> 12) & 0x3FU));
  out[2] = (char)(0x80U | ((cp >> 6) & 0x3FU));
  out[3] = (char)(0x80U | (cp & 0x3FU));
  return 4;
}

static uint32_t ctm_utf8_count_chars(const char* bytes, uint32_t byte_len) {
  uint32_t pos = 0;
  uint32_t count = 0;
  while (pos < byte_len) {
    (void)ctm_utf8_decode(bytes, byte_len, &pos);
    count++;
  }
  return count;
}

static bool ctm_is_whitespace_cp(uint32_t cp) {
  return cp == 32U || cp == 9U || cp == 10U || cp == 13U;
}

static uint32_t ctm_expect_char(ctm_val_t v, const char* op) {
  if (!ctm_is_char(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected Char in %s", op);
    ctm_trap(msg);
  }
  return ctm_char_val(v);
}

const ctm_string_t* ctm_as_string(ctm_val_t v, const char* op) {
  if (!ctm_is_ptr(v)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected String in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind == CTM_OBJ_SLOT_TOKEN) {
    ctm_trap("string op on reset slot token");
  }
  if (obj->kind != CTM_OBJ_STRING) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected String in %s", op);
    ctm_trap(msg);
  }
  return (const ctm_string_t*)obj;
}

static ctm_val_t ctm_string_alloc_known(const char* bytes, uint32_t byte_len, uint32_t char_len) {
  size_t total = sizeof(ctm_string_t) + (size_t)byte_len + 1U;
  ctm_string_t* s = (ctm_string_t*)ctm_alloc_obj(total, CTM_OBJ_STRING, 0, 0, byte_len);
  s->byte_len = byte_len;
  s->char_len = char_len;
  if (byte_len > 0 && bytes != NULL) {
    memcpy(s->bytes, bytes, byte_len);
  }
  s->bytes[byte_len] = '\0';
  return ctm_from_ptr(s);
}

ctm_val_t ctm_string_from_bytes(const char* bytes, uint32_t byte_len) {
  uint32_t char_len = (byte_len == 0) ? 0U : ctm_utf8_count_chars(bytes, byte_len);
  return ctm_string_alloc_known(bytes, byte_len, char_len);
}

ctm_val_t ctm_string_from_cstr(const char* s) {
  if (s == NULL) {
    return ctm_string_alloc_known("", 0, 0);
  }
  size_t len = strlen(s);
  if (len > UINT32_MAX - sizeof(ctm_string_t) - 1U) {
    ctm_trap("string length overflow");
  }
  return ctm_string_from_bytes(s, (uint32_t)len);
}

static uint32_t ctm_utf8_byte_offset(const ctm_string_t* s, uint32_t char_idx) {
  if (s->char_len == s->byte_len) {
    return char_idx;
  }
  uint32_t pos = 0;
  uint32_t cur = 0;
  while (cur < char_idx && pos < s->byte_len) {
    (void)ctm_utf8_decode(s->bytes, s->byte_len, &pos);
    cur++;
  }
  return pos;
}

static int64_t ctm_memfind(const char* hay, uint32_t hay_len, uint32_t start,
                           const char* needle, uint32_t needle_len) {
  if (needle_len == 0) {
    return (start <= hay_len) ? (int64_t)start : -1;
  }
  if (needle_len > hay_len || start > hay_len - needle_len) {
    return -1;
  }
  uint32_t limit = hay_len - needle_len;
  uint8_t first = (uint8_t)needle[0];
  for (uint32_t i = start; i <= limit; i++) {
    if ((uint8_t)hay[i] == first &&
        (needle_len == 1 || memcmp(hay + i, needle, needle_len) == 0)) {
      return (int64_t)i;
    }
  }
  return -1;
}

/* Character oracles */

ctm_val_t ctm_op_eqChar(ctm_val_t a, ctm_val_t b) {
  uint32_t ca = ctm_expect_char(a, "std:eqChar");
  uint32_t cb = ctm_expect_char(b, "std:eqChar");
  return ctm_make_bool(ca == cb);
}

ctm_val_t ctm_op_ltChar(ctm_val_t a, ctm_val_t b) {
  uint32_t ca = ctm_expect_char(a, "std:ltChar");
  uint32_t cb = ctm_expect_char(b, "std:ltChar");
  return ctm_make_bool(ca < cb);
}

ctm_val_t ctm_op_showChar(ctm_val_t c) {
  uint32_t cp = ctm_expect_char(c, "std:showChar");
  char buf[4];
  uint32_t n = ctm_utf8_encode(cp, buf);
  return ctm_string_alloc_known(buf, n, 1);
}

ctm_val_t ctm_op_charIsDigit(ctm_val_t c) {
  uint32_t cp = ctm_expect_char(c, "std:charIsDigit");
  return ctm_make_bool(cp >= '0' && cp <= '9');
}

ctm_val_t ctm_op_charIsAlpha(ctm_val_t c) {
  uint32_t cp = ctm_expect_char(c, "std:charIsAlpha");
  return ctm_make_bool((cp >= 'A' && cp <= 'Z') || (cp >= 'a' && cp <= 'z'));
}

ctm_val_t ctm_op_charIsSpace(ctm_val_t c) {
  uint32_t cp = ctm_expect_char(c, "std:charIsSpace");
  return ctm_make_bool(ctm_is_whitespace_cp(cp));
}

ctm_val_t ctm_op_charToUpper(ctm_val_t c) {
  uint32_t cp = ctm_expect_char(c, "std:charToUpper");
  if (cp >= 'a' && cp <= 'z') {
    cp -= 32U;
  }
  return ctm_make_char(cp);
}

ctm_val_t ctm_op_charToLower(ctm_val_t c) {
  uint32_t cp = ctm_expect_char(c, "std:charToLower");
  if (cp >= 'A' && cp <= 'Z') {
    cp += 32U;
  }
  return ctm_make_char(cp);
}

ctm_val_t ctm_op_charToInt(ctm_val_t c) {
  uint32_t cp = ctm_expect_char(c, "std:charToInt");
  return ctm_make_small_int((int64_t)cp);
}

ctm_val_t ctm_op_charFromInt(ctm_val_t code) {
  int64_t n = 0;
  if (!ctm_int_to_i64_checked(code, &n)) {
    return ctm_make_none();
  }
  if (n >= 0 && n <= 0x10FFFF && !(n >= 0xD800 && n <= 0xDFFF)) {
    return ctm_make_some(ctm_make_char((uint32_t)n));
  }
  return ctm_make_none();
}

/* String oracles */

ctm_val_t ctm_op_eqString(ctm_val_t a, ctm_val_t b) {
  const ctm_string_t* sa = ctm_as_string(a, "std:eqString");
  const ctm_string_t* sb = ctm_as_string(b, "std:eqString");
  if (sa->byte_len != sb->byte_len) {
    return CTM_FALSE;
  }
  if (sa->byte_len == 0) {
    return CTM_TRUE;
  }
  return ctm_make_bool(memcmp(sa->bytes, sb->bytes, sa->byte_len) == 0);
}

ctm_val_t ctm_op_ltString(ctm_val_t a, ctm_val_t b) {
  const ctm_string_t* sa = ctm_as_string(a, "std:ltString");
  const ctm_string_t* sb = ctm_as_string(b, "std:ltString");
  uint32_t min_len = (sa->byte_len < sb->byte_len) ? sa->byte_len : sb->byte_len;
  int cmp = (min_len > 0) ? memcmp(sa->bytes, sb->bytes, min_len) : 0;
  if (cmp != 0) {
    return ctm_make_bool(cmp < 0);
  }
  return ctm_make_bool(sa->byte_len < sb->byte_len);
}

ctm_val_t ctm_op_concatString(ctm_val_t a, ctm_val_t b) {
  const ctm_string_t* sa = ctm_as_string(a, "std:concatString");
  const ctm_string_t* sb = ctm_as_string(b, "std:concatString");
  uint64_t new_blen = (uint64_t)sa->byte_len + (uint64_t)sb->byte_len;
  uint64_t new_clen = (uint64_t)sa->char_len + (uint64_t)sb->char_len;
  if (new_blen > UINT32_MAX - sizeof(ctm_string_t) - 1U || new_clen > UINT32_MAX) {
    ctm_trap("concatString length overflow");
  }
  size_t total = sizeof(ctm_string_t) + (size_t)new_blen + 1U;
  ctm_string_t* out = (ctm_string_t*)ctm_alloc_obj(total, CTM_OBJ_STRING, 0, 0, (uint32_t)new_blen);
  out->byte_len = (uint32_t)new_blen;
  out->char_len = (uint32_t)new_clen;
  if (sa->byte_len > 0) {
    memcpy(out->bytes, sa->bytes, sa->byte_len);
  }
  if (sb->byte_len > 0) {
    memcpy(out->bytes + sa->byte_len, sb->bytes, sb->byte_len);
  }
  out->bytes[new_blen] = '\0';
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_stringLength(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringLength");
  return ctm_make_small_nat((uint64_t)str->char_len);
}

ctm_val_t ctm_op_stringCharAt(ctm_val_t s, ctm_val_t idx) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringCharAt");
  uint64_t n = 0;
  if (!ctm_nat_to_u64_checked(idx, &n) || n >= (uint64_t)str->char_len) {
    return ctm_make_none();
  }
  if (str->char_len == str->byte_len) {
    return ctm_make_some(ctm_make_char((uint8_t)str->bytes[n]));
  }
  uint32_t pos = ctm_utf8_byte_offset(str, (uint32_t)n);
  uint32_t cp = ctm_utf8_decode(str->bytes, str->byte_len, &pos);
  return ctm_make_some(ctm_make_char(cp));
}

ctm_val_t ctm_op_stringToChars(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringToChars");
  if (str->char_len == 0) {
    return ctm_make_nil();
  }
  uint32_t* cps = (uint32_t*)malloc((size_t)str->char_len * sizeof(uint32_t));
  if (cps == NULL) {
    ctm_trap("out of memory in std:stringToChars");
  }
  uint32_t pos = 0;
  uint32_t idx = 0;
  while (pos < str->byte_len && idx < str->char_len) {
    cps[idx++] = ctm_utf8_decode(str->bytes, str->byte_len, &pos);
  }
  ctm_val_t acc = ctm_make_nil();
  for (uint32_t i = idx; i > 0; i--) {
    acc = ctm_make_cons(ctm_make_char(cps[i - 1]), acc);
  }
  free(cps);
  return acc;
}

static bool ctm_list_step(ctm_val_t cur, const char* op, ctm_val_t* head, ctm_val_t* tail) {
  if (!ctm_is_ptr(cur)) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected List argument in %s", op);
    ctm_trap(msg);
  }
  ctm_obj_t* obj = ctm_as_ptr(cur);
  if (obj->kind != CTM_OBJ_CTOR) {
    char msg[128];
    (void)snprintf(msg, sizeof(msg), "expected List argument in %s", op);
    ctm_trap(msg);
  }
  ctm_ctor_t* c = (ctm_ctor_t*)obj;
  bool is_nil = (c->name != NULL && strcmp(c->name, "Nil") == 0) ||
                (c->hdr.subkind == CTM_TAG_KIND_INT && c->int_tag == 1);
  if (is_nil) {
    if (c->hdr.size != 0) {
      ctm_trap("malformed List Nil");
    }
    return false;
  }
  bool is_cons = (c->name != NULL && strcmp(c->name, "Cons") == 0) ||
                 (c->hdr.subkind == CTM_TAG_KIND_INT && c->int_tag == 0);
  if (is_cons) {
    if (c->hdr.size != 2) {
      ctm_trap("malformed List Cons");
    }
    *head = c->slots[0];
    *tail = c->slots[1];
    return true;
  }
  ctm_trap("expected List argument");
}

ctm_val_t ctm_op_stringFromChars(ctm_val_t chars) {
  uint64_t total_bytes = 0;
  uint64_t total_chars = 0;
  ctm_val_t cur = chars;
  ctm_val_t hd, tl;
  while (ctm_list_step(cur, "std:stringFromChars", &hd, &tl)) {
    uint32_t cp = ctm_expect_char(hd, "std:stringFromChars");
    char tmp[4];
    total_bytes += ctm_utf8_encode(cp, tmp);
    total_chars++;
    cur = tl;
  }
  if (total_bytes > UINT32_MAX - sizeof(ctm_string_t) - 1U || total_chars > UINT32_MAX) {
    ctm_trap("stringFromChars length overflow");
  }
  size_t alloc_size = sizeof(ctm_string_t) + (size_t)total_bytes + 1U;
  ctm_string_t* out = (ctm_string_t*)ctm_alloc_obj(
      alloc_size, CTM_OBJ_STRING, 0, 0, (uint32_t)total_bytes);
  out->byte_len = (uint32_t)total_bytes;
  out->char_len = (uint32_t)total_chars;
  uint32_t offset = 0;
  cur = chars;
  while (ctm_list_step(cur, "std:stringFromChars", &hd, &tl)) {
    uint32_t cp = ctm_char_val(hd);
    offset += ctm_utf8_encode(cp, out->bytes + offset);
    cur = tl;
  }
  out->bytes[total_bytes] = '\0';
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_stringSubstring(ctm_val_t s, ctm_val_t start, ctm_val_t count) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringSubstring");
  uint64_t start_u = 0;
  if (!ctm_nat_to_u64_checked(start, &start_u) || start_u >= (uint64_t)str->char_len) {
    return ctm_string_alloc_known("", 0, 0);
  }
  uint64_t count_u = 0;
  uint64_t avail = (uint64_t)str->char_len - start_u;
  if (!ctm_nat_to_u64_checked(count, &count_u) || count_u > avail) {
    count_u = avail;
  }
  if (count_u == 0) {
    return ctm_string_alloc_known("", 0, 0);
  }
  uint32_t bstart = ctm_utf8_byte_offset(str, (uint32_t)start_u);
  uint32_t bend;
  if (str->char_len == str->byte_len) {
    bend = (uint32_t)(start_u + count_u);
  } else {
    bend = bstart;
    for (uint64_t i = 0; i < count_u && bend < str->byte_len; i++) {
      (void)ctm_utf8_decode(str->bytes, str->byte_len, &bend);
    }
  }
  return ctm_string_alloc_known(str->bytes + bstart, bend - bstart, (uint32_t)count_u);
}

typedef struct {
  ctm_val_t* items;
  size_t len;
  size_t cap;
} ctm_val_vec_t;

static void ctm_val_vec_push(ctm_val_vec_t* vec, ctm_val_t v) {
  if (vec->len == vec->cap) {
    size_t next_cap = (vec->cap == 0) ? 16 : vec->cap * 2;
    ctm_val_t* next = (ctm_val_t*)realloc(vec->items, next_cap * sizeof(ctm_val_t));
    if (next == NULL) {
      free(vec->items);
      ctm_trap("out of memory");
    }
    vec->items = next;
    vec->cap = next_cap;
  }
  vec->items[vec->len++] = v;
}

static ctm_val_t ctm_val_vec_to_list(ctm_val_vec_t* vec) {
  ctm_val_t acc = ctm_make_nil();
  for (size_t i = vec->len; i > 0; i--) {
    acc = ctm_make_cons(vec->items[i - 1], acc);
  }
  free(vec->items);
  vec->items = NULL;
  vec->len = 0;
  vec->cap = 0;
  return acc;
}

ctm_val_t ctm_op_stringLines(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringLines");
  ctm_val_vec_t vec = { NULL, 0, 0 };
  uint32_t start = 0;
  for (uint32_t i = 0; i < str->byte_len; i++) {
    if (str->bytes[i] == '\n') {
      ctm_val_vec_push(&vec, ctm_string_from_bytes(str->bytes + start, i - start));
      start = i + 1;
    }
  }
  ctm_val_vec_push(&vec, ctm_string_from_bytes(str->bytes + start, str->byte_len - start));
  return ctm_val_vec_to_list(&vec);
}

ctm_val_t ctm_op_stringWords(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringWords");
  ctm_val_vec_t vec = { NULL, 0, 0 };
  uint32_t i = 0;
  while (i < str->byte_len) {
    while (i < str->byte_len && ctm_is_whitespace_cp((uint8_t)str->bytes[i])) {
      i++;
    }
    if (i >= str->byte_len) {
      break;
    }
    uint32_t start = i;
    while (i < str->byte_len && !ctm_is_whitespace_cp((uint8_t)str->bytes[i])) {
      i++;
    }
    ctm_val_vec_push(&vec, ctm_string_from_bytes(str->bytes + start, i - start));
  }
  return ctm_val_vec_to_list(&vec);
}

ctm_val_t ctm_op_stringSplit(ctm_val_t s, ctm_val_t sep) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringSplit");
  const ctm_string_t* del = ctm_as_string(sep, "std:stringSplit");
  ctm_val_vec_t vec = { NULL, 0, 0 };
  if (del->byte_len == 0) {
    uint32_t pos = 0;
    while (pos < str->byte_len) {
      uint32_t start = pos;
      (void)ctm_utf8_decode(str->bytes, str->byte_len, &pos);
      ctm_val_vec_push(&vec, ctm_string_alloc_known(str->bytes + start, pos - start, 1));
    }
    return ctm_val_vec_to_list(&vec);
  }
  uint32_t start = 0;
  for (;;) {
    int64_t pos = ctm_memfind(str->bytes, str->byte_len, start, del->bytes, del->byte_len);
    if (pos < 0) {
      ctm_val_vec_push(&vec, ctm_string_from_bytes(str->bytes + start, str->byte_len - start));
      break;
    }
    ctm_val_vec_push(&vec, ctm_string_from_bytes(str->bytes + start, (uint32_t)pos - start));
    start = (uint32_t)pos + del->byte_len;
  }
  return ctm_val_vec_to_list(&vec);
}

ctm_val_t ctm_op_stringJoin(ctm_val_t parts, ctm_val_t sep) {
  const ctm_string_t* del = ctm_as_string(sep, "std:stringJoin");
  uint64_t total_bytes = 0;
  uint64_t total_chars = 0;
  uint64_t count = 0;
  ctm_val_t cur = parts;
  ctm_val_t hd, tl;
  while (ctm_list_step(cur, "std:stringJoin", &hd, &tl)) {
    const ctm_string_t* p = ctm_as_string(hd, "std:stringJoin");
    if (count > 0) {
      total_bytes += del->byte_len;
      total_chars += del->char_len;
    }
    total_bytes += p->byte_len;
    total_chars += p->char_len;
    count++;
    cur = tl;
  }
  if (total_bytes > UINT32_MAX - sizeof(ctm_string_t) - 1U || total_chars > UINT32_MAX) {
    ctm_trap("stringJoin length overflow");
  }
  size_t alloc_size = sizeof(ctm_string_t) + (size_t)total_bytes + 1U;
  ctm_string_t* out = (ctm_string_t*)ctm_alloc_obj(
      alloc_size, CTM_OBJ_STRING, 0, 0, (uint32_t)total_bytes);
  out->byte_len = (uint32_t)total_bytes;
  out->char_len = (uint32_t)total_chars;
  uint32_t offset = 0;
  bool first = true;
  cur = parts;
  while (ctm_list_step(cur, "std:stringJoin", &hd, &tl)) {
    const ctm_string_t* p = ctm_as_string(hd, "std:stringJoin");
    if (!first && del->byte_len > 0) {
      memcpy(out->bytes + offset, del->bytes, del->byte_len);
      offset += del->byte_len;
    }
    if (p->byte_len > 0) {
      memcpy(out->bytes + offset, p->bytes, p->byte_len);
      offset += p->byte_len;
    }
    first = false;
    cur = tl;
  }
  out->bytes[total_bytes] = '\0';
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_stringTrim(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringTrim");
  uint32_t start = 0;
  uint32_t end = str->byte_len;
  while (start < end && ctm_is_whitespace_cp((uint8_t)str->bytes[start])) {
    start++;
  }
  while (end > start && ctm_is_whitespace_cp((uint8_t)str->bytes[end - 1])) {
    end--;
  }
  uint32_t stripped = start + (str->byte_len - end);
  return ctm_string_alloc_known(str->bytes + start, end - start, str->char_len - stripped);
}

ctm_val_t ctm_op_stringStartsWith(ctm_val_t s, ctm_val_t prefix) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringStartsWith");
  const ctm_string_t* pref = ctm_as_string(prefix, "std:stringStartsWith");
  if (pref->byte_len > str->byte_len) {
    return CTM_FALSE;
  }
  if (pref->byte_len == 0) {
    return CTM_TRUE;
  }
  return ctm_make_bool(memcmp(str->bytes, pref->bytes, pref->byte_len) == 0);
}

ctm_val_t ctm_op_stringEndsWith(ctm_val_t s, ctm_val_t suffix) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringEndsWith");
  const ctm_string_t* suf = ctm_as_string(suffix, "std:stringEndsWith");
  if (suf->byte_len > str->byte_len) {
    return CTM_FALSE;
  }
  if (suf->byte_len == 0) {
    return CTM_TRUE;
  }
  return ctm_make_bool(
      memcmp(str->bytes + (str->byte_len - suf->byte_len), suf->bytes, suf->byte_len) == 0);
}

ctm_val_t ctm_op_stringToUpper(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringToUpper");
  size_t total = sizeof(ctm_string_t) + (size_t)str->byte_len + 1U;
  ctm_string_t* out = (ctm_string_t*)ctm_alloc_obj(total, CTM_OBJ_STRING, 0, 0, str->byte_len);
  out->byte_len = str->byte_len;
  out->char_len = str->char_len;
  for (uint32_t i = 0; i < str->byte_len; i++) {
    uint8_t ch = (uint8_t)str->bytes[i];
    if (ch >= 'a' && ch <= 'z') {
      ch = (uint8_t)(ch - 32U);
    }
    out->bytes[i] = (char)ch;
  }
  out->bytes[str->byte_len] = '\0';
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_stringToLower(ctm_val_t s) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringToLower");
  size_t total = sizeof(ctm_string_t) + (size_t)str->byte_len + 1U;
  ctm_string_t* out = (ctm_string_t*)ctm_alloc_obj(total, CTM_OBJ_STRING, 0, 0, str->byte_len);
  out->byte_len = str->byte_len;
  out->char_len = str->char_len;
  for (uint32_t i = 0; i < str->byte_len; i++) {
    uint8_t ch = (uint8_t)str->bytes[i];
    if (ch >= 'A' && ch <= 'Z') {
      ch = (uint8_t)(ch + 32U);
    }
    out->bytes[i] = (char)ch;
  }
  out->bytes[str->byte_len] = '\0';
  return ctm_from_ptr(out);
}

ctm_val_t ctm_op_stringContains(ctm_val_t s, ctm_val_t needle) {
  const ctm_string_t* str = ctm_as_string(s, "std:stringContains");
  const ctm_string_t* ndl = ctm_as_string(needle, "std:stringContains");
  if (ndl->byte_len == 0) {
    return CTM_TRUE;
  }
  return ctm_make_bool(
      ctm_memfind(str->bytes, str->byte_len, 0, ndl->bytes, ndl->byte_len) >= 0);
}
