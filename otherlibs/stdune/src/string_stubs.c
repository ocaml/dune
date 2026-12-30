#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <stddef.h>
#include <stdint.h>
#include <string.h>

static inline uint64_t dune_has_zero_byte(uint64_t x)
{
  return (x - 0x0101010101010101ULL) & ~x & 0x8080808080808080ULL;
}

/* Like [dune_has_zero_byte], but without borrows between bytes, so the flag
   of every byte is exact and the flags can be counted. */
static inline uint64_t dune_zero_bytes(uint64_t x)
{
  uint64_t low7 = 0x7F7F7F7F7F7F7F7FULL;
  return ~(((x & low7) + low7) | x) & 0x8080808080808080ULL;
}

CAMLprim value dune_string_index_from(value v_string, value v_position, value v_char)
{
  const unsigned char *string = (const unsigned char *)String_val(v_string);
  size_t length = caml_string_length(v_string);
  size_t position = Long_val(v_position);
  const unsigned char *result =
    (const unsigned char *)memchr(string + position, Int_val(v_char), length - position);
  return Val_long(result == NULL ? -1 : result - string);
}

CAMLprim value dune_string_rindex_from(value v_string, value v_position, value v_char)
{
  const unsigned char *string = (const unsigned char *)String_val(v_string);
  intnat position = Long_val(v_position);
  unsigned char chr = Int_val(v_char);
  while (position >= 0) {
    if (string[position] == chr) return Val_long(position);
    --position;
  }
  return Val_long(-1);
}

CAMLprim value dune_bytes_index_in_range(
  value v_bytes, value v_position, value v_length, value v_char)
{
  const unsigned char *bytes = (const unsigned char *)String_val(v_bytes);
  size_t position = Long_val(v_position);
  size_t length = Long_val(v_length);
  const unsigned char *result =
    (const unsigned char *)memchr(bytes + position, Int_val(v_char), length);
  return Val_long(result == NULL ? -1 : result - bytes);
}

CAMLprim value dune_bytes_rindex_in_range(
  value v_bytes, value v_position, value v_length, value v_char)
{
  const unsigned char *bytes = (const unsigned char *)String_val(v_bytes);
  intnat start = Long_val(v_position);
  intnat pos = start + Long_val(v_length) - 1;
  unsigned char chr = Int_val(v_char);
  while (pos >= start) {
    if (bytes[pos] == chr) return Val_long(pos);
    --pos;
  }
  return Val_long(-1);
}

CAMLprim value dune_bytes_count_in_range(
  value v_bytes, value v_position, value v_length, value v_char)
{
  const unsigned char *p =
    (const unsigned char *)String_val(v_bytes) + Long_val(v_position);
  size_t length = Long_val(v_length);
  unsigned char chr = Int_val(v_char);
  size_t count = 0;
  size_t i = 0;
  uint64_t m = 0x0101010101010101ULL * chr;
  while (i + 8 <= length) {
    uint64_t w;
    memcpy(&w, p + i, 8);
    uint64_t eq = dune_zero_bytes(w ^ m) >> 7;
    count += (size_t)((eq * 0x0101010101010101ULL) >> 56);
    i += 8;
  }
  while (i < length) {
    count += (p[i] == chr);
    ++i;
  }
  return Val_long(count);
}

CAMLprim value dune_bytes_index_any3(
  value v_bytes, value v_position, value v_length,
  value v_c0, value v_c1, value v_c2)
{
  const unsigned char *bytes = (const unsigned char *)String_val(v_bytes);
  unsigned char c0 = Int_val(v_c0);
  unsigned char c1 = Int_val(v_c1);
  unsigned char c2 = Int_val(v_c2);
  size_t pos = Long_val(v_position);
  size_t stop = pos + Long_val(v_length);
  if (pos + 8 <= stop) {
    uint64_t m0 = 0x0101010101010101ULL * c0;
    uint64_t m1 = 0x0101010101010101ULL * c1;
    uint64_t m2 = 0x0101010101010101ULL * c2;
    do {
      uint64_t w;
      memcpy(&w, bytes + pos, 8);
      uint64_t hit =
        dune_has_zero_byte(w ^ m0) | dune_has_zero_byte(w ^ m1) |
        dune_has_zero_byte(w ^ m2);
      if (hit != 0) {
#if defined(__GNUC__) && defined(__BYTE_ORDER__) && \
    __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
        return Val_long(pos + ((size_t)__builtin_ctzll(hit) >> 3));
#else
        break;
#endif
      }
      pos += 8;
    } while (pos + 8 <= stop);
  }
  while (pos < stop) {
    unsigned char c = bytes[pos];
    if (c == c0 || c == c1 || c == c2) return Val_long(pos);
    ++pos;
  }
  return Val_long(-1);
}

CAMLprim value dune_bytes_index_any3_bytecode(value *argv, int argn)
{
  (void)argn;
  return dune_bytes_index_any3(
    argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

static inline int dune_is_ascii_space(unsigned char c)
{
  return c == ' ' || c == '\t' || c == '\r' || c == '\n';
}

CAMLprim value dune_bytes_skip_while_ascii_set(
  value v_bytes, value v_position, value v_length, value v_table)
{
  const unsigned char *bytes = (const unsigned char *)String_val(v_bytes);
  const unsigned char *table = (const unsigned char *)String_val(v_table);
  size_t pos = Long_val(v_position);
  size_t stop = pos + Long_val(v_length);
  while (pos + 4 <= stop &&
         (table[bytes[pos]] & table[bytes[pos + 1]] &
          table[bytes[pos + 2]] & table[bytes[pos + 3]])) {
    pos += 4;
  }
  while (pos < stop && table[bytes[pos]]) {
    ++pos;
  }
  return Val_long(pos);
}

CAMLprim value dune_bytes_equal_string(
  value v_bytes, value v_position, value v_length, value v_string)
{
  size_t length = Long_val(v_length);
  size_t str_len = caml_string_length(v_string);
  if (length != str_len) return Val_false;
  const unsigned char *a =
    (const unsigned char *)String_val(v_bytes) + Long_val(v_position);
  const unsigned char *b = (const unsigned char *)String_val(v_string);
  if (length <= 16) {
    if (length >= 8) {
      uint64_t a0, b0, a1, b1;
      memcpy(&a0, a, 8);
      memcpy(&b0, b, 8);
      memcpy(&a1, a + length - 8, 8);
      memcpy(&b1, b + length - 8, 8);
      return Val_bool(((a0 ^ b0) | (a1 ^ b1)) == 0);
    }
    if (length >= 4) {
      uint32_t a0, b0, a1, b1;
      memcpy(&a0, a, 4);
      memcpy(&b0, b, 4);
      memcpy(&a1, a + length - 4, 4);
      memcpy(&b1, b + length - 4, 4);
      return Val_bool(((a0 ^ b0) | (a1 ^ b1)) == 0);
    }
    if (length >= 2) {
      uint16_t a0, b0;
      memcpy(&a0, a, 2);
      memcpy(&b0, b, 2);
      return Val_bool(a0 == b0 && a[length - 1] == b[length - 1]);
    }
    return Val_bool(length == 0 || a[0] == b[0]);
  }
  return Val_bool(memcmp(a, b, length) == 0);
}

static inline void dune_copy_bytes(
  unsigned char *dst, const unsigned char *src, size_t len)
{
  if (len <= 16) {
    if (len >= 8) {
      uint64_t a, b;
      memcpy(&a, src, 8);
      memcpy(&b, src + len - 8, 8);
      memcpy(dst, &a, 8);
      memcpy(dst + len - 8, &b, 8);
    } else if (len >= 4) {
      uint32_t a, b;
      memcpy(&a, src, 4);
      memcpy(&b, src + len - 4, 4);
      memcpy(dst, &a, 4);
      memcpy(dst + len - 4, &b, 4);
    } else if (len >= 2) {
      uint16_t a;
      memcpy(&a, src, 2);
      memcpy(dst, &a, 2);
      dst[len - 1] = src[len - 1];
    } else if (len == 1) {
      dst[0] = src[0];
    }
  } else {
    memcpy(dst, src, len);
  }
}

CAMLprim value dune_bytes_sub_string(value v_bytes, value v_pos, value v_len)
{
  CAMLparam1(v_bytes);
  size_t len = Long_val(v_len);
  value res = caml_alloc_string(len);
  const unsigned char *src =
    (const unsigned char *)String_val(v_bytes) + Long_val(v_pos);
  dune_copy_bytes((unsigned char *)Bytes_val(res), src, len);
  CAMLreturn(res);
}

CAMLprim value dune_bytes_trim_sub_string(
  value v_bytes, value v_pos, value v_len)
{
  CAMLparam1(v_bytes);
  const unsigned char *bytes = (const unsigned char *)String_val(v_bytes);
  size_t start = Long_val(v_pos);
  size_t stop = start + Long_val(v_len);
  while (start < stop && dune_is_ascii_space(bytes[start])) ++start;
  while (stop > start && dune_is_ascii_space(bytes[stop - 1])) --stop;
  size_t len = stop - start;
  value res = caml_alloc_string(len);
  if (len > 0) {
    const unsigned char *src =
      (const unsigned char *)String_val(v_bytes) + start;
    dune_copy_bytes((unsigned char *)Bytes_val(res), src, len);
  }
  CAMLreturn(res);
}

static int dune_all_in_ascii_set(
  const unsigned char *p, size_t len, const unsigned char *table)
{
  size_t i = 0;
  unsigned char acc = 1;
  while (i + 4 <= len) {
    acc &= table[p[i]] & table[p[i + 1]] & table[p[i + 2]] & table[p[i + 3]];
    if (!acc) return 0;
    i += 4;
  }
  while (i < len) {
    acc &= table[p[i]];
    ++i;
  }
  return acc;
}

CAMLprim value dune_bytes_sub_string_if_ascii_set(
  value v_bytes, value v_pos, value v_len, value v_table)
{
  CAMLparam1(v_bytes);
  size_t pos = Long_val(v_pos);
  size_t len = Long_val(v_len);
  const unsigned char *src =
    (const unsigned char *)String_val(v_bytes) + pos;
  const unsigned char *table = (const unsigned char *)String_val(v_table);
  if (len == 0 || !dune_all_in_ascii_set(src, len, table)) {
    CAMLreturn(caml_alloc_string(0));
  }
  value res = caml_alloc_string(len);
  src = (const unsigned char *)String_val(v_bytes) + pos;
  dune_copy_bytes((unsigned char *)Bytes_val(res), src, len);
  CAMLreturn(res);
}
