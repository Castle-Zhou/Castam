#define _POSIX_C_SOURCE 200809L

#include "castam_rt.h"

#include <dirent.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

static int ctm_cli_argc = 0;
static char** ctm_cli_argv = NULL;
static uint64_t ctm_rand_state = UINT64_C(0x243F6A8885A308D3);
static bool ctm_rand_seeded = false;

static struct {
  ctm_obj_t hdr;
  int64_t int_tag;
  const char* str_tag;
  const char* name;
  const char* unique_id;
} ctm_singleton_eof = {
  .hdr = { .rc_flags = CTM_FLAG_IMMORTAL | 1ULL, .kind = CTM_OBJ_CTOR, .subkind = CTM_TAG_KIND_INT, .arity = 0, .size = 0 },
  .int_tag = 0,
  .str_tag = NULL,
  .name = "Eof",
  .unique_id = NULL
};

static void ctm_seed_io_random(void) {
  if (ctm_rand_seeded) {
    return;
  }
  struct timespec ts;
  uint64_t mix = (uint64_t)(uintptr_t)&ctm_rand_state ^ ((uint64_t)getpid() << 32);
  if (clock_gettime(CLOCK_REALTIME, &ts) == 0) {
    mix ^= ((uint64_t)ts.tv_sec * UINT64_C(1000000000)) ^ (uint64_t)ts.tv_nsec;
  }
  ctm_rand_state = mix;
  ctm_rand_seeded = true;
}

static uint64_t ctm_io_rand_u64(void) {
  ctm_seed_io_random();
  ctm_rand_state += UINT64_C(0x9E3779B97F4A7C15);
  uint64_t z = (ctm_rand_state ^ (ctm_rand_state >> 30)) * UINT64_C(0xBF58476D1CE4E5B9);
  z = (z ^ (z >> 27)) * UINT64_C(0x94D049BB133111EB);
  return z ^ (z >> 31);
}

void ctm_runtime_init(int argc, char** argv) {
  if (argc > 1 && argv != NULL) {
    ctm_cli_argc = argc - 1;
    ctm_cli_argv = argv + 1;
  } else {
    ctm_cli_argc = 0;
    ctm_cli_argv = NULL;
  }
  ctm_exit_code = 0;
  ctm_seed_io_random();
}

static void ctm_require_io(ctm_val_t v) {
  if (v != CTM_IO) {
    ctm_trap("expected IO token");
  }
}

static void ctm_require_world(ctm_val_t v, ctm_val_t expected) {
  if (v != expected) {
    ctm_trap("expected OSWorld in required state");
  }
}

static ctm_handle_t* ctm_require_open_handle(ctm_val_t v, uint8_t subkind) {
  if (!ctm_is_ptr(v)) {
    ctm_trap(subkind == CTM_HANDLE_READER ? "expected Reader handle" : "expected Writer handle");
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  if (obj->kind != CTM_OBJ_HANDLE || obj->subkind != subkind) {
    ctm_trap(subkind == CTM_HANDLE_READER ? "expected Reader handle" : "expected Writer handle");
  }
  ctm_handle_t* h = (ctm_handle_t*)obj;
  if (h->closed) {
    ctm_trap("use after release");
  }
  return h;
}

static ctm_val_t ctm_alloc_handle(uint8_t subkind, FILE* fp, uint8_t is_standard) {
  ctm_handle_t* h = (ctm_handle_t*)ctm_alloc_obj(
      sizeof(ctm_handle_t), CTM_OBJ_HANDLE, subkind, 0, 0);
  h->fp = fp;
  h->is_standard = is_standard;
  h->closed = 0;
  return ctm_from_ptr(h);
}

static ctm_val_t ctm_make_io_error(int64_t tag, const char* name, const char* message) {
  ctm_val_t msg = ctm_string_from_cstr(message != NULL ? message : "");
  return ctm_alloc_ctor(CTM_TAG_KIND_INT, tag, NULL, name, NULL, 1, &msg);
}

static ctm_val_t ctm_io_error_from_errno(int err) {
  const char* msg = strerror(err);
  if (err == ENOENT) {
    return ctm_make_io_error(2, "NotFound", msg);
  }
  if (err == EACCES || err == EPERM) {
    return ctm_make_io_error(3, "PermissionDenied", msg);
  }
  return ctm_make_io_error(1, "IoFailure", msg);
}

static bool ctm_validate_path(const ctm_string_t* path, ctm_val_t* err_out) {
  if (path->byte_len == 0) {
    *err_out = ctm_make_io_error(0, "InvalidPath", "empty path");
    return false;
  }
  if (memchr(path->bytes, '\0', path->byte_len) != NULL) {
    *err_out = ctm_make_io_error(0, "InvalidPath", "path contains NUL");
    return false;
  }
  return true;
}

static ctm_val_t ctm_read_line_from_fp(FILE* fp) {
  size_t cap = 128;
  size_t len = 0;
  char* buf = (char*)malloc(cap);
  if (buf == NULL) {
    ctm_trap("out of memory reading line");
  }
  for (;;) {
    int ch = fgetc(fp);
    if (ch == EOF) {
      if (ferror(fp)) {
        int err = errno;
        clearerr(fp);
        free(buf);
        ctm_val_t io_err = ctm_io_error_from_errno(err != 0 ? err : EIO);
        return ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "Failed", NULL, 1, &io_err);
      }
      if (len == 0) {
        free(buf);
        return ctm_from_ptr(&ctm_singleton_eof);
      }
      break;
    }
    if (ch == '\n') {
      break;
    }
    if (len == cap) {
      cap *= 2U;
      char* next = (char*)realloc(buf, cap);
      if (next == NULL) {
        free(buf);
        ctm_trap("out of memory reading line");
      }
      buf = next;
    }
    buf[len++] = (char)ch;
  }
  if (len > 0 && buf[len - 1] == '\r') {
    len--;
  }
  if (len > UINT32_MAX - sizeof(ctm_string_t) - 1U) {
    free(buf);
    ctm_trap("line too long");
  }
  ctm_val_t line = ctm_string_from_bytes(buf, (uint32_t)len);
  free(buf);
  return ctm_alloc_ctor(CTM_TAG_KIND_INT, 2, NULL, "Line", NULL, 1, &line);
}

static ctm_val_t ctm_read_all_from_fp(FILE* fp) {
  size_t cap = 1024;
  size_t len = 0;
  char* buf = (char*)malloc(cap);
  if (buf == NULL) {
    ctm_trap("out of memory reading stream");
  }
  for (;;) {
    if (cap - len < 1024) {
      cap *= 2U;
      char* next = (char*)realloc(buf, cap);
      if (next == NULL) {
        free(buf);
        ctm_trap("out of memory reading stream");
      }
      buf = next;
    }
    size_t n = fread(buf + len, 1, cap - len, fp);
    len += n;
    if (n == 0) {
      if (ferror(fp)) {
        int err = errno;
        clearerr(fp);
        free(buf);
        return ctm_make_err(ctm_io_error_from_errno(err != 0 ? err : EIO));
      }
      break;
    }
  }
  if (len > UINT32_MAX - sizeof(ctm_string_t) - 1U) {
    free(buf);
    ctm_trap("file too large");
  }
  ctm_val_t content = ctm_string_from_bytes(buf, (uint32_t)len);
  free(buf);
  return ctm_make_ok(content);
}

/* Resource release (closes open non-standard handles without decrementing RC) */

void ctm_release(ctm_val_t v) {
  if (!ctm_is_ptr(v)) {
    return;
  }
  ctm_obj_t* obj = ctm_as_ptr(v);
  switch (obj->kind) {
    case CTM_OBJ_SLOT_TOKEN:
      ctm_trap("release on reset slot token");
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
      return;
    }
    case CTM_OBJ_CTOR: {
      ctm_ctor_t* c = (ctm_ctor_t*)obj;
      for (uint32_t i = 0; i < obj->size; i++) {
        ctm_release(c->slots[i]);
      }
      return;
    }
    case CTM_OBJ_RECORD: {
      ctm_record_t* r = (ctm_record_t*)obj;
      for (uint32_t i = 0; i < obj->size; i++) {
        ctm_release(r->slots[i]);
      }
      return;
    }
    case CTM_OBJ_ARRAY:
    case CTM_OBJ_MUT_ARRAY: {
      ctm_array_t* a = (ctm_array_t*)obj;
      for (uint32_t i = 0; i < obj->size; i++) {
        ctm_release(a->elems[i]);
      }
      return;
    }
    case CTM_OBJ_READ_SLICE:
      return;
    default:
      return;
  }
}

/* Sequential effect oracles (31) */

ctm_val_t ctm_op_osStart(ctm_val_t world) {
  ctm_require_world(world, CTM_OSWORLD_READY);
  ctm_val_t args_list = ctm_make_nil();
  for (int i = ctm_cli_argc; i > 0; i--) {
    ctm_val_t arg = ctm_string_from_cstr(ctm_cli_argv[i - 1]);
    args_list = ctm_make_cons(arg, args_list);
  }
  ctm_val_t slots[3] = { CTM_OSWORLD_RUNNING, CTM_IO, args_list };
  return ctm_alloc_record(3, slots);
}

static ctm_val_t ctm_write_console(ctm_val_t text, ctm_val_t io, FILE* fp, bool newline) {
  const ctm_string_t* str = ctm_as_string(text, "osPrint");
  ctm_require_io(io);
  if (str->byte_len > 0) {
    (void)fwrite(str->bytes, 1, str->byte_len, fp);
  }
  if (newline) {
    (void)fputc('\n', fp);
  }
  (void)fflush(fp);
  ctm_val_t slots[2] = { CTM_UNIT, CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osPrint(ctm_val_t text, ctm_val_t io) {
  return ctm_write_console(text, io, stdout, false);
}

ctm_val_t ctm_op_osPrintLine(ctm_val_t text, ctm_val_t io) {
  return ctm_write_console(text, io, stdout, true);
}

ctm_val_t ctm_op_osPrintErr(ctm_val_t text, ctm_val_t io) {
  return ctm_write_console(text, io, stderr, false);
}

ctm_val_t ctm_op_osPrintLineErr(ctm_val_t text, ctm_val_t io) {
  return ctm_write_console(text, io, stderr, true);
}

ctm_val_t ctm_op_osReadLine(ctm_val_t io) {
  ctm_require_io(io);
  ctm_val_t res = ctm_read_line_from_fp(stdin);
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osRandomInt(ctm_val_t lo, ctm_val_t hi, ctm_val_t io) {
  ctm_require_io(io);
  if (ctm_bool_val(ctm_op_ltInt(hi, lo))) {
    ctm_trap("randomInt lower bound exceeds upper bound");
  }
  ctm_val_t neg_lo = ctm_op_negInt(lo);
  ctm_val_t diff = ctm_op_addInt(hi, neg_lo);
  ctm_val_t span = ctm_op_addInt(diff, ctm_make_small_int(1));
  ctm_dec(neg_lo);
  ctm_dec(diff);

  ctm_val_t offset;
  uint64_t span_u64 = 0ULL;
  if (ctm_int_to_u64_checked(span, &span_u64) && span_u64 > 0ULL) {
    /* Rejection sampling avoids modulo bias across the closed interval. */
    uint64_t r;
    if (span_u64 == 1ULL) {
      r = 0ULL;
    } else {
      uint64_t limit = UINT64_MAX - (UINT64_MAX % span_u64);
      do {
        r = ctm_io_rand_u64();
      } while (r >= limit);
      r %= span_u64;
    }
    offset = ctm_int_from_u64(r);
  } else {
    ctm_val_t rnd = ctm_int_from_u64(ctm_io_rand_u64());
    offset = ctm_op_modInt(rnd, span);
    ctm_dec(rnd);
  }
  ctm_dec(span);

  ctm_val_t value = ctm_op_addInt(lo, offset);
  ctm_dec(offset);
  ctm_val_t slots[2] = { value, CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osExit(ctm_val_t world, ctm_val_t io) {
  ctm_require_world(world, CTM_OSWORLD_RUNNING);
  ctm_require_io(io);
  ctm_exit_code = 0;
  return CTM_OSWORLD_DONE;
}

ctm_val_t ctm_op_osExitWithCode(ctm_val_t world, ctm_val_t code, ctm_val_t io) {
  ctm_require_world(world, CTM_OSWORLD_RUNNING);
  ctm_require_io(io);
  int64_t c = 0;
  if (!ctm_int_to_i64_checked(code, &c) || c < 0 || c > 255) {
    ctm_trap("exitWithCode requires an exit code between 0 and 255");
  }
  ctm_exit_code = (int)c;
  return CTM_OSWORLD_DONE;
}

ctm_val_t ctm_op_osExitFailure(ctm_val_t world, ctm_val_t code, ctm_val_t io) {
  ctm_require_world(world, CTM_OSWORLD_RUNNING);
  ctm_require_io(io);
  int64_t c = 0;
  if (!ctm_int_to_i64_checked(code, &c) || c < 1 || c > 255) {
    ctm_trap("exitFailure requires an exit code between 1 and 255");
  }
  ctm_exit_code = (int)c;
  return CTM_OSWORLD_DONE;
}

ctm_val_t ctm_op_osStdin(ctm_val_t io) {
  ctm_require_io(io);
  ctm_val_t slots[2] = { ctm_alloc_handle(CTM_HANDLE_READER, stdin, 1), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osStdout(ctm_val_t io) {
  ctm_require_io(io);
  ctm_val_t slots[2] = { ctm_alloc_handle(CTM_HANDLE_WRITER, stdout, 1), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osStderr(ctm_val_t io) {
  ctm_require_io(io);
  ctm_val_t slots[2] = { ctm_alloc_handle(CTM_HANDLE_WRITER, stderr, 1), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osOpenRead(ctm_val_t path, ctm_val_t io) {
  const ctm_string_t* p = ctm_as_string(path, "std:osOpenRead");
  ctm_require_io(io);
  ctm_val_t err = CTM_NULL_SLOT;
  ctm_val_t res;
  if (!ctm_validate_path(p, &err)) {
    res = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "OpenReaderFailed", NULL, 1, &err);
  } else {
    FILE* fp = fopen(p->bytes, "rb");
    if (fp == NULL) {
      ctm_val_t io_err = ctm_io_error_from_errno(errno);
      res = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "OpenReaderFailed", NULL, 1, &io_err);
    } else {
      ctm_val_t reader = ctm_alloc_handle(CTM_HANDLE_READER, fp, 0);
      res = ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "OpenedReader", NULL, 1, &reader);
    }
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t ctm_open_writer_common(ctm_val_t path, ctm_val_t io, const char* mode,
                                        const char* op) {
  const ctm_string_t* p = ctm_as_string(path, op);
  ctm_require_io(io);
  ctm_val_t err = CTM_NULL_SLOT;
  ctm_val_t res;
  if (!ctm_validate_path(p, &err)) {
    res = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "OpenWriterFailed", NULL, 1, &err);
  } else {
    FILE* fp = fopen(p->bytes, mode);
    if (fp == NULL) {
      ctm_val_t io_err = ctm_io_error_from_errno(errno);
      res = ctm_alloc_ctor(CTM_TAG_KIND_INT, 0, NULL, "OpenWriterFailed", NULL, 1, &io_err);
    } else {
      ctm_val_t writer = ctm_alloc_handle(CTM_HANDLE_WRITER, fp, 0);
      res = ctm_alloc_ctor(CTM_TAG_KIND_INT, 1, NULL, "OpenedWriter", NULL, 1, &writer);
    }
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osOpenWrite(ctm_val_t path, ctm_val_t io) {
  return ctm_open_writer_common(path, io, "wb", "std:osOpenWrite");
}

ctm_val_t ctm_op_osOpenAppend(ctm_val_t path, ctm_val_t io) {
  return ctm_open_writer_common(path, io, "ab", "std:osOpenAppend");
}

ctm_val_t ctm_op_osReadFile(ctm_val_t path, ctm_val_t io) {
  const ctm_string_t* p = ctm_as_string(path, "std:osReadFile");
  ctm_require_io(io);
  ctm_val_t err = CTM_NULL_SLOT;
  ctm_val_t res;
  if (!ctm_validate_path(p, &err)) {
    res = ctm_make_err(err);
  } else {
    FILE* fp = fopen(p->bytes, "rb");
    if (fp == NULL) {
      res = ctm_make_err(ctm_io_error_from_errno(errno));
    } else {
      res = ctm_read_all_from_fp(fp);
      (void)fclose(fp);
    }
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t ctm_write_file_common(ctm_val_t path, ctm_val_t content, ctm_val_t io,
                                       const char* mode, const char* op) {
  const ctm_string_t* p = ctm_as_string(path, op);
  const ctm_string_t* c = ctm_as_string(content, op);
  ctm_require_io(io);
  ctm_val_t err = CTM_NULL_SLOT;
  ctm_val_t res;
  if (!ctm_validate_path(p, &err)) {
    res = ctm_make_err(err);
  } else {
    FILE* fp = fopen(p->bytes, mode);
    if (fp == NULL) {
      res = ctm_make_err(ctm_io_error_from_errno(errno));
    } else {
      bool ok = true;
      int saved_err = 0;
      if (c->byte_len > 0 && fwrite(c->bytes, 1, c->byte_len, fp) != c->byte_len) {
        ok = false;
        saved_err = errno != 0 ? errno : EIO;
      }
      if (ok && fflush(fp) != 0) {
        ok = false;
        saved_err = errno != 0 ? errno : EIO;
      }
      if (fclose(fp) != 0 && ok) {
        ok = false;
        saved_err = errno != 0 ? errno : EIO;
      }
      res = ok ? ctm_make_ok(CTM_UNIT) : ctm_make_err(ctm_io_error_from_errno(saved_err));
    }
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osWriteFile(ctm_val_t path, ctm_val_t content, ctm_val_t io) {
  return ctm_write_file_common(path, content, io, "wb", "std:osWriteFile");
}

ctm_val_t ctm_op_osAppendFile(ctm_val_t path, ctm_val_t content, ctm_val_t io) {
  return ctm_write_file_common(path, content, io, "ab", "std:osAppendFile");
}

ctm_val_t ctm_op_osExists(ctm_val_t path, ctm_val_t io) {
  const ctm_string_t* p = ctm_as_string(path, "std:osExists");
  ctm_require_io(io);
  ctm_val_t err = CTM_NULL_SLOT;
  ctm_val_t res;
  if (!ctm_validate_path(p, &err)) {
    res = ctm_make_err(err);
  } else {
    struct stat st;
    if (stat(p->bytes, &st) == 0) {
      res = ctm_make_ok(CTM_TRUE);
    } else if (errno == ENOENT || errno == ENOTDIR) {
      res = ctm_make_ok(CTM_FALSE);
    } else {
      res = ctm_make_err(ctm_io_error_from_errno(errno));
    }
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

static int ctm_cmp_cstr_ptr(const void* a, const void* b) {
  const char* sa = *(const char* const*)a;
  const char* sb = *(const char* const*)b;
  return strcmp(sa, sb);
}

ctm_val_t ctm_op_osListDir(ctm_val_t path, ctm_val_t io) {
  const ctm_string_t* p = ctm_as_string(path, "std:osListDir");
  ctm_require_io(io);
  ctm_val_t err = CTM_NULL_SLOT;
  ctm_val_t res;
  if (!ctm_validate_path(p, &err)) {
    res = ctm_make_err(err);
  } else {
    struct stat st;
    if (stat(p->bytes, &st) != 0) {
      if (errno == ENOENT) {
        res = ctm_make_err(ctm_make_io_error(2, "NotFound", p->bytes));
      } else {
        res = ctm_make_err(ctm_io_error_from_errno(errno));
      }
    } else if (!S_ISDIR(st.st_mode)) {
      res = ctm_make_err(ctm_make_io_error(0, "InvalidPath", p->bytes));
    } else {
      DIR* dir = opendir(p->bytes);
      if (dir == NULL) {
        res = ctm_make_err(ctm_io_error_from_errno(errno));
      } else {
        char** names = NULL;
        size_t len = 0;
        size_t cap = 0;
        struct dirent* ent;
        while ((ent = readdir(dir)) != NULL) {
          if (strcmp(ent->d_name, ".") == 0 || strcmp(ent->d_name, "..") == 0) {
            continue;
          }
          if (len == cap) {
            size_t next = (cap == 0) ? 16U : cap * 2U;
            char** mem = (char**)realloc(names, next * sizeof(char*));
            if (mem == NULL) {
              for (size_t i = 0; i < len; i++) {
                free(names[i]);
              }
              free(names);
              (void)closedir(dir);
              ctm_trap("out of memory in std:osListDir");
            }
            names = mem;
            cap = next;
          }
          size_t nlen = strlen(ent->d_name);
          char* copy = (char*)malloc(nlen + 1U);
          if (copy == NULL) {
            for (size_t i = 0; i < len; i++) {
              free(names[i]);
            }
            free(names);
            (void)closedir(dir);
            ctm_trap("out of memory in std:osListDir");
          }
          memcpy(copy, ent->d_name, nlen + 1U);
          names[len++] = copy;
        }
        (void)closedir(dir);

        if (len > 1) {
          qsort(names, len, sizeof(char*), ctm_cmp_cstr_ptr);
        }
        ctm_val_t list = ctm_make_nil();
        for (size_t i = len; i > 0; i--) {
          ctm_val_t item = ctm_string_from_cstr(names[i - 1U]);
          list = ctm_make_cons(item, list);
          free(names[i - 1U]);
        }
        free(names);
        res = ctm_make_ok(list);
      }
    }
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osGetEnv(ctm_val_t name, ctm_val_t io) {
  const ctm_string_t* n = ctm_as_string(name, "std:osGetEnv");
  ctm_require_io(io);
  ctm_val_t res;
  if (memchr(n->bytes, '\0', n->byte_len) != NULL) {
    res = ctm_make_none();
  } else {
    const char* val = getenv(n->bytes);
    if (val != NULL) {
      res = ctm_make_some(ctm_string_from_cstr(val));
    } else {
      res = ctm_make_none();
    }
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_osCurrentTimeMillis(ctm_val_t io) {
  ctm_require_io(io);
  struct timespec ts;
  if (clock_gettime(CLOCK_REALTIME, &ts) != 0) {
    ctm_trap("clock_gettime failed");
  }
  int64_t ms = (int64_t)ts.tv_sec * 1000LL + (int64_t)(ts.tv_nsec / 1000000L);
  ctm_val_t slots[2] = { ctm_int_from_i64(ms), CTM_IO };
  return ctm_alloc_record(2, slots);
}

ctm_val_t ctm_op_readerReadLine(ctm_val_t reader, ctm_val_t io) {
  ctm_handle_t* h = ctm_require_open_handle(reader, CTM_HANDLE_READER);
  ctm_require_io(io);
  ctm_val_t res = ctm_read_line_from_fp(h->fp);
  ctm_inc(reader, 1);
  ctm_val_t slots[3] = { res, reader, CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_readerReadAll(ctm_val_t reader, ctm_val_t io) {
  ctm_handle_t* h = ctm_require_open_handle(reader, CTM_HANDLE_READER);
  ctm_require_io(io);
  ctm_val_t res = ctm_read_all_from_fp(h->fp);
  ctm_inc(reader, 1);
  ctm_val_t slots[3] = { res, reader, CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_readerReadAllLines(ctm_val_t reader, ctm_val_t io) {
  ctm_handle_t* h = ctm_require_open_handle(reader, CTM_HANDLE_READER);
  ctm_require_io(io);

  ctm_val_t* lines = NULL;
  size_t len = 0;
  size_t cap = 0;
  ctm_val_t err_ctor = CTM_NULL_SLOT;

  for (;;) {
    ctm_val_t rl = ctm_read_line_from_fp(h->fp);
    ctm_ctor_t* c = (ctm_ctor_t*)ctm_as_ptr(rl);
    if (c->int_tag == 0) {
      /* Eof */
      ctm_dec(rl);
      break;
    }
    if (c->int_tag == 1) {
      /* Failed(io_err) */
      err_ctor = c->slots[0];
      ctm_inc(err_ctor, 1);
      ctm_dec(rl);
      break;
    }
    /* Line(str) */
    ctm_val_t line_str = c->slots[0];
    ctm_inc(line_str, 1);
    ctm_dec(rl);
    if (len == cap) {
      size_t next = (cap == 0) ? 16U : cap * 2U;
      ctm_val_t* mem = (ctm_val_t*)realloc(lines, next * sizeof(ctm_val_t));
      if (mem == NULL) {
        for (size_t i = 0; i < len; i++) {
          ctm_dec(lines[i]);
        }
        free(lines);
        ctm_dec(line_str);
        ctm_trap("out of memory in std:readerReadAllLines");
      }
      lines = mem;
      cap = next;
    }
    lines[len++] = line_str;
  }

  ctm_val_t res;
  if (err_ctor != CTM_NULL_SLOT) {
    for (size_t i = 0; i < len; i++) {
      ctm_dec(lines[i]);
    }
    free(lines);
    res = ctm_make_err(err_ctor);
  } else {
    ctm_val_t list = ctm_make_nil();
    for (size_t i = len; i > 0; i--) {
      list = ctm_make_cons(lines[i - 1U], list);
    }
    free(lines);
    res = ctm_make_ok(list);
  }

  ctm_inc(reader, 1);
  ctm_val_t slots[3] = { res, reader, CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_readerClose(ctm_val_t reader, ctm_val_t io) {
  ctm_handle_t* h = ctm_require_open_handle(reader, CTM_HANDLE_READER);
  ctm_require_io(io);
  ctm_val_t res;
  if (h->is_standard) {
    h->closed = 1;
    res = ctm_make_ok(CTM_UNIT);
  } else {
    int rc = (h->fp != NULL) ? fclose(h->fp) : 0;
    int saved_err = errno;
    h->fp = NULL;
    h->closed = 1;
    res = (rc == 0) ? ctm_make_ok(CTM_UNIT)
                    : ctm_make_err(ctm_io_error_from_errno(saved_err != 0 ? saved_err : EIO));
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

static ctm_val_t ctm_writer_write_common(ctm_val_t writer, ctm_val_t text, ctm_val_t io,
                                         bool newline, const char* op) {
  ctm_handle_t* h = ctm_require_open_handle(writer, CTM_HANDLE_WRITER);
  const ctm_string_t* s = ctm_as_string(text, op);
  ctm_require_io(io);
  bool ok = true;
  int saved_err = 0;
  if (s->byte_len > 0 && fwrite(s->bytes, 1, s->byte_len, h->fp) != s->byte_len) {
    ok = false;
    saved_err = errno != 0 ? errno : EIO;
  }
  if (ok && newline && fputc('\n', h->fp) == EOF) {
    ok = false;
    saved_err = errno != 0 ? errno : EIO;
  }
  ctm_val_t res = ok ? ctm_make_ok(CTM_UNIT) : ctm_make_err(ctm_io_error_from_errno(saved_err));
  ctm_inc(writer, 1);
  ctm_val_t slots[3] = { res, writer, CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_writerWriteString(ctm_val_t writer, ctm_val_t text, ctm_val_t io) {
  return ctm_writer_write_common(writer, text, io, false, "std:writerWriteString");
}

ctm_val_t ctm_op_writerWriteLine(ctm_val_t writer, ctm_val_t text, ctm_val_t io) {
  return ctm_writer_write_common(writer, text, io, true, "std:writerWriteLine");
}

ctm_val_t ctm_op_writerFlush(ctm_val_t writer, ctm_val_t io) {
  ctm_handle_t* h = ctm_require_open_handle(writer, CTM_HANDLE_WRITER);
  ctm_require_io(io);
  ctm_val_t res;
  if (fflush(h->fp) == 0) {
    res = ctm_make_ok(CTM_UNIT);
  } else {
    int err = errno != 0 ? errno : EIO;
    res = ctm_make_err(ctm_io_error_from_errno(err));
  }
  ctm_inc(writer, 1);
  ctm_val_t slots[3] = { res, writer, CTM_IO };
  return ctm_alloc_record(3, slots);
}

ctm_val_t ctm_op_writerClose(ctm_val_t writer, ctm_val_t io) {
  ctm_handle_t* h = ctm_require_open_handle(writer, CTM_HANDLE_WRITER);
  ctm_require_io(io);
  ctm_val_t res;
  if (h->is_standard) {
    h->closed = 1;
    res = ctm_make_ok(CTM_UNIT);
  } else {
    bool ok = true;
    int saved_err = 0;
    if (h->fp != NULL) {
      if (fflush(h->fp) != 0) {
        ok = false;
        saved_err = errno != 0 ? errno : EIO;
      }
      if (fclose(h->fp) != 0 && ok) {
        ok = false;
        saved_err = errno != 0 ? errno : EIO;
      }
    }
    h->fp = NULL;
    h->closed = 1;
    res = ok ? ctm_make_ok(CTM_UNIT) : ctm_make_err(ctm_io_error_from_errno(saved_err));
  }
  ctm_val_t slots[2] = { res, CTM_IO };
  return ctm_alloc_record(2, slots);
}

/* Concurrency oracles (intentionally unsupported in the sequential runtime) */

ctm_val_t ctm_op_spawn(ctm_val_t init_state, ctm_val_t handler, ctm_val_t io) {
  (void)init_state;
  (void)handler;
  (void)io;
  ctm_trap("unsupported concurrency oracle: std:spawn");
}

ctm_val_t ctm_op_actorSend(ctm_val_t actor, ctm_val_t msg, ctm_val_t io) {
  (void)actor;
  (void)msg;
  (void)io;
  ctm_trap("unsupported concurrency oracle: std:actorSend");
}

ctm_val_t ctm_op_actorStop(ctm_val_t actor, ctm_val_t io) {
  (void)actor;
  (void)io;
  ctm_trap("unsupported concurrency oracle: std:actorStop");
}

ctm_val_t ctm_op_actorJoin(ctm_val_t join_handle, ctm_val_t io) {
  (void)join_handle;
  (void)io;
  ctm_trap("unsupported concurrency oracle: std:actorJoin");
}

ctm_val_t ctm_op_channel(ctm_val_t capacity, ctm_val_t io) {
  (void)capacity;
  (void)io;
  ctm_trap("unsupported concurrency oracle: std:channel");
}

ctm_val_t ctm_op_channelSend(ctm_val_t sender, ctm_val_t msg, ctm_val_t io) {
  (void)sender;
  (void)msg;
  (void)io;
  ctm_trap("unsupported concurrency oracle: std:channelSend");
}

ctm_val_t ctm_op_channelRecv(ctm_val_t receiver, ctm_val_t io) {
  (void)receiver;
  (void)io;
  ctm_trap("unsupported concurrency oracle: std:channelRecv");
}
