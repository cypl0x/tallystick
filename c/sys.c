/* What the collectors need from the system and Lean's own library does not offer: reading a
   file from an offset, the identity of a file, and searching bytes at the speed of libc. */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <lean/lean.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static lean_obj_res io_errno(const char *what, const char *path) {
  char buf[512];
  snprintf(buf, sizeof buf, "%s %s: %s", what, path, strerror(errno));
  return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string(buf)));
}

/* readRange (path : @& String) (offset max : UInt64) : IO ByteArray
   At most `max` bytes from `offset`; fewer when the file ends earlier. */
LEAN_EXPORT lean_obj_res tallystick_read_range(b_lean_obj_arg path, uint64_t offset, uint64_t max) {
  const char *p = lean_string_cstr(path);
  int fd = open(p, O_RDONLY | O_CLOEXEC);
  if (fd < 0) return io_errno("open", p);
  struct stat st;
  if (fstat(fd, &st) != 0) {
    close(fd);
    return io_errno("stat", p);
  }
  uint64_t size = (uint64_t)st.st_size;
  uint64_t want = offset >= size ? 0 : size - offset;
  if (want > max) want = max;
  lean_obj_res arr = lean_alloc_sarray(1, 0, want);
  uint8_t *dst = lean_sarray_cptr(arr);
  uint64_t got = 0;
  while (got < want) {
    ssize_t n = pread(fd, dst + got, want - got, (off_t)(offset + got));
    if (n < 0) {
      if (errno == EINTR) continue;
      close(fd);
      lean_dec_ref(arr);
      return io_errno("read", p);
    }
    if (n == 0) break;
    got += (uint64_t)n;
  }
  close(fd);
  lean_to_sarray(arr)->m_size = got;
  return lean_io_result_mk_ok(arr);
}

/* fileId (path : @& String) : IO FileId, a structure of four UInt64: size, mtimeNs, dev, ino. */
LEAN_EXPORT lean_obj_res tallystick_file_id(b_lean_obj_arg path) {
  const char *p = lean_string_cstr(path);
  struct stat st;
  if (stat(p, &st) != 0) return io_errno("stat", p);
  lean_obj_res o = lean_alloc_ctor(0, 0, 4 * sizeof(uint64_t));
  lean_ctor_set_uint64(o, 0, (uint64_t)st.st_size);
  lean_ctor_set_uint64(o, 8, (uint64_t)st.st_mtim.tv_sec * 1000000000ull + (uint64_t)st.st_mtim.tv_nsec);
  lean_ctor_set_uint64(o, 16, (uint64_t)st.st_dev);
  lean_ctor_set_uint64(o, 24, (uint64_t)st.st_ino);
  return lean_io_result_mk_ok(o);
}

/* findByte (hay : @& ByteArray) (c : UInt8) (start : USize) : USize
   The first index at or after `start` holding `c`, or the size of `hay`. */
LEAN_EXPORT size_t tallystick_find_byte(b_lean_obj_arg hay, uint8_t c, size_t start) {
  size_t n = lean_sarray_size(hay);
  if (start >= n) return n;
  const uint8_t *base = lean_sarray_cptr(hay);
  const uint8_t *hit = memchr(base + start, c, n - start);
  return hit ? (size_t)(hit - base) : n;
}

/* findBytes (hay needle : @& ByteArray) (start stop : USize) : USize
   The first index in [start, stop) where `needle` begins and ends before `stop`, or `stop`. */
LEAN_EXPORT size_t tallystick_find_bytes(b_lean_obj_arg hay, b_lean_obj_arg needle, size_t start, size_t stop) {
  size_t n = lean_sarray_size(hay);
  if (stop > n) stop = n;
  if (start >= stop) return stop;
  const uint8_t *base = lean_sarray_cptr(hay);
  const uint8_t *hit = memmem(base + start, stop - start, lean_sarray_cptr(needle), lean_sarray_size(needle));
  return hit ? (size_t)(hit - base) : stop;
}
