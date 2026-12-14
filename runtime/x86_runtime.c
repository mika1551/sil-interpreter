#include <stddef.h>
#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "x86_runtime.h"

static unsigned char *scopes;
static size_t scope_count, scope_capacity;

static _Noreturn void fail(const char *message) {
  fprintf(stderr, "machine error: %s\n", message);
  exit(1);
}

static void *allocate(size_t count, size_t width) {
  void *memory = calloc(count ? count : 1, width);
  if (!memory) fail("out of memory");
  return memory;
}

static void *grow(void *old, size_t *capacity, size_t width) {
  size_t next = *capacity ? *capacity * 2 : 16;
  if (next < *capacity || next > SIZE_MAX / width) fail("out of memory");
  void *memory = realloc(old, next * width);
  if (!memory) fail("out of memory");
  *capacity = next;
  return memory;
}

static Object *object(Value v) { return (Object *)v; }
static int kind_of(Value v) { return (v & 1) ? 0 : (int)object(v)->kind; }

static Value new_items(int kind, const char *tag, size_t count) {
  if (count > (SIZE_MAX - sizeof(Object)) / sizeof(Value)) fail("object too large");
  Object *o = allocate(1, sizeof(Object) + count * sizeof(Value));
  o->kind = kind;
  o->length = count;
  o->tag = tag; 
  return (Value)o;
}

Value sil_wide(int64_t n) {
  Value result = new_items(0, NULL, 0);
  object(result)->number = n;
  return result;
}

static Value number(int64_t n) {
  if (n < INT64_MIN / 2 || n > INT64_MAX / 2) return sil_wide(n);
  return ((uint64_t)n << 1) | 1;
}

static int64_t as_number(Value v) {
  if (v & 1) return (int64_t)v >> 1;
  if (!v || kind_of(v)) fail("integer expected");
  return object(v)->number;
}

static Value new_string_bytes(const char *text, size_t bytes) {
  Value result = new_items(1, NULL, bytes);
  Value *codes = object(result)->items;
  const unsigned char *source = (const unsigned char *)text;
  size_t count = 0;

  for (size_t i = 0; i < bytes;) {
    unsigned char first = source[i++];
    uint32_t code = 0;
    int extra = 0;
    if (first < 0x80) { code = first; extra = 0; }
    else if (first >= 0xc2 && first <= 0xdf) { code = first & 0x1f; extra = 1; }
    else if (first >= 0xe0 && first <= 0xef) { code = first & 0x0f; extra = 2; }
    else if (first >= 0xf0 && first <= 0xf4) { code = first & 0x07; extra = 3; }
    else fail("invalid UTF-8 string");
    for (int j = 0; j < extra; ++j) {
      if (i >= bytes || (source[i] & 0xc0) != 0x80) fail("invalid UTF-8 string");
      code = (code << 6) | (source[i++] & 0x3f);
    }
    if (code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff) ||
        (extra == 1 && code < 0x80) || (extra == 2 && code < 0x800) ||
        (extra == 3 && code < 0x10000)) fail("invalid UTF-8 string");
    codes[count++] = code;
  }
  object(result)->length = count;
  return result;
}

static void put_code(uint32_t code) {
  if (code < 0x80) putchar((int)code);
  else if (code < 0x800) {
    putchar((int)(0xc0 | (code >> 6)));
    putchar((int)(0x80 | (code & 0x3f)));
  } else if (code < 0x10000) {
    putchar((int)(0xe0 | (code >> 12)));
    putchar((int)(0x80 | ((code >> 6) & 0x3f)));
    putchar((int)(0x80 | (code & 0x3f)));
  } else {
    putchar((int)(0xf0 | (code >> 18)));
    putchar((int)(0x80 | ((code >> 12) & 0x3f)));
    putchar((int)(0x80 | ((code >> 6) & 0x3f)));
    putchar((int)(0x80 | (code & 0x3f)));
  }
}

static Value new_string(const char *text) {
  return new_string_bytes(text, strlen(text));
}

_Noreturn void sil_undefined(void) { fail("undefined variable"); }
void sil_check_scope(void) {
  if (scope_count) fail("unclosed scope");
}

Value sil_string(const char *text, int bytes) {
  if (bytes < 0) fail("negative string length");
  return new_string_bytes(text, (size_t)bytes);
}

Value sil_items(const char *tag, int count, const Value *items) {
  if (count < 0) fail("negative object size");
  Value value = new_items(tag ? 3 : 2, tag, (size_t)count);
  if (count) memcpy(object(value)->items, items, (size_t)count * sizeof(*items));
  return value;
}

Value sil_length(Value value) {
  if (kind_of(value) == 0) fail("array, string, or S-expression expected");
  return number((int64_t)object(value)->length);
}

static size_t index_of(Value obj, Value position) {
  if (kind_of(obj) == 0) fail("array, string, or S-expression expected");
  int64_t index = as_number(position);
  if (index < 0 || (uint64_t)index >= object(obj)->length) fail("index out of bounds");
  return (size_t)index;
}

Value sil_elem(Value obj, Value position) {
  size_t index = index_of(obj, position);
  return kind_of(obj) == 1
    ? number(object(obj)->items[index])
    : object(obj)->items[index];
}

void sil_set(Value obj, Value position, Value value) {
  size_t index = index_of(obj, position);
  if (kind_of(obj) == 1) {
    int64_t code = as_number(value);
    if (code < 0 || code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff))
      fail("invalid character code");
    object(obj)->items[index] = (uint32_t)code;
  } else object(obj)->items[index] = value;
}

_Noreturn void sil_match_fail(void) { fail("no matching switch case"); }

Value sil_match_type(int kind, Value value) {
  return number(kind_of(value) == kind);
}

Value sil_match_tag(const char *tag, int count, Value value) {
  return number(kind_of(value) == 3 && object(value)->length == (size_t)count &&
    strcmp(object(value)->tag, tag) == 0);
}

int sil_true(Value value) { return as_number(value) != 0; }

void sil_scope(void) {
  if (scope_count && scopes[scope_count - 1] == 0) fail("scope not entered");
  if (scope_count == scope_capacity)
    scopes = grow(scopes, &scope_capacity, sizeof(*scopes));
  scopes[scope_count++] = 0;
}

void sil_enter(void) {
  if (!scope_count || scopes[scope_count - 1]) fail("ENTER without SCOPE");
  scopes[scope_count - 1] = 1;
}

void sil_leave_scope(void) {
  if (!scope_count || !scopes[scope_count - 1]) fail("LEAVE without ENTER");
  --scope_count;
}

typedef struct Pair Pair;
struct Pair { Value left, right; const Pair *next; };

static int equal(Value left, Value right, const Pair *seen) {
  if (kind_of(left) != kind_of(right)) return 0;
  if (kind_of(left) == 0) return as_number(left) == as_number(right);
  for (const Pair *entry = seen; entry; entry = entry->next)
    if (entry->left == left && entry->right == right) return 1;
  if (object(left)->length != object(right)->length) return 0;
  if (kind_of(left) == 1)
    return memcmp(object(left)->items, object(right)->items, object(left)->length * sizeof(Value)) == 0;
  if (kind_of(left) == 3 && strcmp(object(left)->tag, object(right)->tag)) return 0;
  Pair next = {left, right, seen};
  Value *a = object(left)->items;
  Value *b = object(right)->items;
  for (size_t i = 0; i < object(left)->length; ++i)
    if (!equal(a[i], b[i], &next)) return 0;
  return 1;
}

static Value concat(Value left, Value right) {
  if (kind_of(left) == 2 && kind_of(right) == 2) {
    Value result = new_items(2, NULL, object(left)->length + object(right)->length);
    Value *items = object(result)->items;
    memcpy(items, object(left)->items, object(left)->length * sizeof(Value));
    memcpy(items + object(left)->length, object(right)->items, object(right)->length * sizeof(Value));
    return result;
  }
  if ((kind_of(left) == 1 || kind_of(left) == 0) &&
      (kind_of(right) == 1 || kind_of(right) == 0) &&
      (kind_of(left) == 1 || kind_of(right) == 1)) {
    char first[32], second[32];
    if (kind_of(left) == 0) {
      snprintf(first, sizeof(first), "%" PRId64, as_number(left));
      left = new_string(first);
    }
    if (kind_of(right) == 0) {
      snprintf(second, sizeof(second), "%" PRId64, as_number(right));
      right = new_string(second);
    }
    Value result = new_items(1, NULL, object(left)->length + object(right)->length);
    Value *items = object(result)->items;
    memcpy(items, object(left)->items, object(left)->length * sizeof(Value));
    memcpy(items + object(left)->length, object(right)->items, object(right)->length * sizeof(Value));
    return result;
  }
  fail("incompatible operands for +");
  return 0;
}

Value sil_binop(int operation, Value left, Value right) {
  if (operation == 5 || operation == 6)
    return number(equal(left, right, NULL) == (operation == 5));
  if (operation == 0 && (kind_of(left) || kind_of(right))) return concat(left, right);
  int64_t a = as_number(left), b = as_number(right);
  switch (operation) {
    case 0: return number((int64_t)((uint64_t)a + (uint64_t)b));
    case 1: return number((int64_t)((uint64_t)a - (uint64_t)b));
    case 2: return number((int64_t)((uint64_t)a * (uint64_t)b));
    case 3: case 4: {
      if (!b) fail("division by zero");
      if (a == INT64_MIN && b == -1) {
        if (operation == 4) return number(0);
        fail("division overflow");
      }
      int64_t q = a / b, r = a % b;
      if (r && ((r < 0) != (b < 0))) { --q; r += b; }
      return number(operation == 3 ? q : r);
    }
    case 7: return number(a < b);
    case 8: return number(a <= b);
    case 9: return number(a > b);
    case 10: return number(a >= b);
    case 11: return number(a && b);
    case 12: return number(a || b);
    default: fail("unknown operation");
  }
}

typedef struct Seen Seen;
struct Seen { Value value; const Seen *next; };

static void print_value(Value value, const Seen *seen);

static void check_acyclic(Value value, const Seen *seen) {
  if (kind_of(value) == 0 || kind_of(value) == 1) return;
  for (const Seen *entry = seen; entry; entry = entry->next)
    if (entry->value == value) fail("cannot print a cyclic object");
  Seen next = {value, seen};
  Value *items = object(value)->items;
  for (size_t i = 0; i < object(value)->length; ++i)
    check_acyclic(items[i], &next);
}

static int is_list(Value value) {
  if (kind_of(value) != 3) return 0;
  if (strcmp(object(value)->tag, "nil") == 0 && object(value)->length == 0) return 1;
  Value current = value;
  size_t steps = 0;
  while (kind_of(current) == 3 && strcmp(object(current)->tag, "cons") == 0 && object(current)->length == 2) {
    if (++steps > 100000) return 0;
    current = object(current)->items[1];
  }
  return kind_of(current) == 3 && strcmp(object(current)->tag, "nil") == 0 && object(current)->length == 0;
}

static void print_value(Value value, const Seen *seen) {
  if (kind_of(value) == 0) { printf("%" PRId64, as_number(value)); return; }
  for (const Seen *entry = seen; entry; entry = entry->next)
    if (entry->value == value) fail("cannot print a cyclic object");
  Seen next = {value, seen};
  if (kind_of(value) == 1) {
    Value *codes = object(value)->items;
    for (size_t i = 0; i < object(value)->length; ++i) put_code(codes[i]);
  } else if (kind_of(value) == 2) {
    putchar('[');
    Value *items = object(value)->items;
    for (size_t i = 0; i < object(value)->length; ++i) {
      if (i) fputs("; ", stdout);
      print_value(items[i], &next);
    }
    putchar(']');
  } else if (is_list(value)) {
    putchar('{');
    Value current = value;
    size_t i = 0;
    while (object(current)->length == 2) {
      Value *items = object(current)->items;
      if (i++) fputs(", ", stdout);
      print_value(items[0], &next);
      current = items[1];
    }
    putchar('}');
  } else {
    fputs(object(value)->tag, stdout);
    if (object(value)->length) {
      putchar('(');
      Value *items = object(value)->items;
      for (size_t i = 0; i < object(value)->length; ++i) {
        if (i) fputs(", ", stdout);
        print_value(items[i], &next);
      }
      putchar(')');
    }
  }
}

void sil_write(Value value) {
  check_acyclic(value, NULL);
  print_value(value, NULL);
  putchar('\n');
}

static int next_input(void) {
  int ch;
  do { ch = getchar(); } while (ch == ' ' || ch == '\n' || ch == '\t' || ch == '\r' || ch == ',');
  return ch;
}

static Value parse_input(int first);

static void append_byte(char **bytes, size_t *length, size_t *capacity, int ch) {
  if (*length + 1 >= *capacity) *bytes = grow(*bytes, capacity, 1);
  (*bytes)[(*length)++] = (char)ch;
}

static int hex_digit(int ch) {
  if (ch >= '0' && ch <= '9') return ch - '0';
  if (ch >= 'a' && ch <= 'f') return ch - 'a' + 10;
  if (ch >= 'A' && ch <= 'F') return ch - 'A' + 10;
  fail("invalid Unicode escape");
  return 0;
}

static uint32_t read_hex4(void) {
  uint32_t code = 0;
  for (int i = 0; i < 4; ++i) code = (code << 4) | (uint32_t)hex_digit(getchar());
  return code;
}

static void append_code(char **bytes, size_t *length, size_t *capacity, uint32_t code) {
  if (code < 0x80) append_byte(bytes, length, capacity, (int)code);
  else if (code < 0x800) {
    append_byte(bytes, length, capacity, 0xc0 | (int)(code >> 6));
    append_byte(bytes, length, capacity, 0x80 | (int)(code & 0x3f));
  } else if (code < 0x10000) {
    append_byte(bytes, length, capacity, 0xe0 | (int)(code >> 12));
    append_byte(bytes, length, capacity, 0x80 | (int)((code >> 6) & 0x3f));
    append_byte(bytes, length, capacity, 0x80 | (int)(code & 0x3f));
  } else {
    append_byte(bytes, length, capacity, 0xf0 | (int)(code >> 18));
    append_byte(bytes, length, capacity, 0x80 | (int)((code >> 12) & 0x3f));
    append_byte(bytes, length, capacity, 0x80 | (int)((code >> 6) & 0x3f));
    append_byte(bytes, length, capacity, 0x80 | (int)(code & 0x3f));
  }
}

static Value parse_string(void) {
  size_t capacity = 32, length = 0;
  char *bytes = allocate(capacity, 1);
  for (;;) {
    int ch = getchar();
    if (ch == EOF || ch == '\n') fail("unterminated input string");
    if (ch == '"') break;
    if (ch == '\\') {
      ch = getchar();
      if (ch == 'n') ch = '\n';
      else if (ch == 't') ch = '\t';
      else if (ch == 'r') ch = '\r';
      else if (ch == 'b') ch = '\b';
      else if (ch == 'f') ch = '\f';
      else if (ch == 'u') {
        uint32_t code = read_hex4();
        if (code >= 0xd800 && code <= 0xdbff) {
          if (getchar() != '\\' || getchar() != 'u') fail("invalid surrogate pair");
          uint32_t low = read_hex4();
          if (low < 0xdc00 || low > 0xdfff) fail("invalid surrogate pair");
          code = 0x10000 + ((code - 0xd800) << 10) + (low - 0xdc00);
        } else if (code >= 0xdc00 && code <= 0xdfff) fail("invalid surrogate pair");
        append_code(&bytes, &length, &capacity, code);
        continue;
      } else if (ch != '"' && ch != '\\' && ch != '/') fail("invalid input escape");
    }
    append_byte(&bytes, &length, &capacity, ch);
  }
  bytes[length] = 0;
  Value value = new_string_bytes(bytes, length);
  free(bytes);
  return value;
}

static Value parse_input(int first) {
  if (first == '"') return parse_string();
  if (first == '[') {
    Value *items = NULL;
    size_t count = 0, capacity = 0;
    for (;;) {
      int ch = next_input();
      if (ch == ']') break;
      if (ch == EOF) fail("unterminated input array");
      if (count == capacity) items = grow(items, &capacity, sizeof(*items));
      items[count++] = parse_input(ch);
    }
    Value array = new_items(2, NULL, count);
    if (count) memcpy(object(array)->items, items, count * sizeof(*items));
    free(items);
    return array;
  }
  if (first == '-' || (first >= '0' && first <= '9')) {
    char text[64];
    size_t length = 0;
    text[length++] = (char)first;
    int ch;
    while ((ch = getchar()) >= '0' && ch <= '9') {
      if (length + 1 >= sizeof(text)) fail("input integer too large");
      text[length++] = (char)ch;
    }
    if (ch != EOF) ungetc(ch, stdin);
    text[length] = 0;
    char *end;
    errno = 0;
    int64_t value = strtoll(text, &end, 10);
    if (*end || errno == ERANGE) fail("invalid input integer");
    return number(value);
  }
  fail("integer, string, or array input expected");
  return 0;
}

Value sil_read(void) {
  int first = next_input();
  if (first == EOF) fail("input exhausted");
  return parse_input(first);
}
