#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct Value Value;
struct Value {
  int kind; /* 0: number, 1: string, 2: array, 3: S-expression */
  int64_t number;
  size_t length;
  void *items;
  char *tag;
};

typedef struct {
  Value **args;
  size_t arg_count;
  Value **locals;
  size_t local_count;
  size_t base;
} Frame;

static Value **stack;
static size_t stack_size, stack_capacity;
static Value **globals;
static size_t global_count;
static Frame *frames;
static size_t frame_count, frame_capacity;
static unsigned char *scopes;
static size_t scope_count, scope_capacity;

static void fail(const char *message) {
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

static Value *new_value(int kind) {
  Value *value = allocate(1, sizeof(*value));
  value->kind = kind;
  return value;
}

static Value *number(int64_t n) {
  Value *value = new_value(0);
  value->number = n;
  return value;
}

static int64_t as_number(Value *value) {
  if (!value || value->kind != 0) fail("integer expected");
  return value->number;
}

static void push(Value *value) {
  if (stack_size == stack_capacity)
    stack = grow(stack, &stack_capacity, sizeof(*stack));
  stack[stack_size++] = value;
}

static Value *pop(void) {
  if (!stack_size || (frame_count && stack_size <= frames[frame_count - 1].base))
    fail("stack underflow");
  return stack[--stack_size];
}

static uint32_t *decode_utf8(const char *text, size_t bytes, size_t *length) {
  const unsigned char *source = (const unsigned char *)text;
  size_t count = 0;
  uint32_t *codes = allocate(bytes + 1, sizeof(*codes));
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
  *length = count;
  return codes;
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

static Value *new_string_bytes(const char *text, size_t bytes) {
  Value *value = new_value(1);
  value->items = decode_utf8(text, bytes, &value->length);
  return value;
}

static Value *new_string(const char *text) {
  return new_string_bytes(text, strlen(text));
}

static Value *new_items(int kind, const char *tag, size_t count) {
  Value *value = new_value(kind);
  value->length = count;
  value->items = allocate(count, sizeof(Value *));
  if (tag) {
    value->tag = allocate(strlen(tag) + 1, 1);
    strcpy(value->tag, tag);
  }
  return value;
}

void sil_init(int count) {
  if (count < 0) fail("negative global count");
  global_count = (size_t)count;
  globals = allocate(global_count, sizeof(*globals));
  frame_capacity = 1;
  frames = allocate(1, sizeof(*frames));
  frame_count = 1;
}

void sil_begin(int arguments, int locals, int main_entry) {
  if (arguments < 0 || locals < 0) fail("negative frame size");
  if (main_entry) {
    if (frame_count != 1 || arguments) fail("invalid main frame");
    free(frames[0].locals);
    frames[0].locals = allocate((size_t)locals, sizeof(Value *));
    frames[0].local_count = (size_t)locals;
    return;
  }
  if (scope_count) fail("CALL inside a binding scope");
  if (stack_size < (size_t)arguments) fail("stack underflow");
  Frame frame = {0};
  frame.arg_count = (size_t)arguments;
  frame.args = allocate(frame.arg_count, sizeof(Value *));
  for (int i = 0; i < arguments; ++i) frame.args[i] = pop();
  frame.local_count = (size_t)locals;
  frame.locals = allocate(frame.local_count, sizeof(Value *));
  frame.base = stack_size;
  if (frame_count == frame_capacity)
    frames = grow(frames, &frame_capacity, sizeof(*frames));
  frames[frame_count++] = frame;
}

void sil_end(void) {
  if (scope_count) fail("unclosed scope");
  if (frame_count <= 1) return;
  Frame *frame = &frames[frame_count - 1];
  if (stack_size != frame->base + 1) fail("function must return one value");
  Value *result = pop();
  free(frame->args);
  free(frame->locals);
  --frame_count;
  push(result);
}

static Value **slot(int kind, int id) {
  if (id < 0) fail("negative variable slot");
  Frame *frame = &frames[frame_count - 1];
  if (kind == 0 && (size_t)id < global_count) return &globals[id];
  if (kind == 1 && (size_t)id < frame->local_count) return &frame->locals[id];
  if (kind == 2 && (size_t)id < frame->arg_count) return &frame->args[id];
  fail("variable slot outside frame");
  return NULL;
}

void sil_load(int kind, int id) {
  Value *value = *slot(kind, id);
  if (!value) fail("undefined variable");
  push(value);
}

void sil_store(int kind, int id) { *slot(kind, id) = pop(); }
void sil_const(int64_t value) { push(number(value)); }
void sil_string(const char *text, int bytes) {
  if (bytes < 0) fail("negative string length");
  push(new_string_bytes(text, (size_t)bytes));
}

void sil_array(int count) {
  if (count < 0 || stack_size < (size_t)count) fail("invalid array size");
  Value *value = new_items(2, NULL, (size_t)count);
  Value **items = value->items;
  for (int i = count - 1; i >= 0; --i) items[i] = pop();
  push(value);
}

void sil_sexp(const char *tag, int count) {
  if (count < 0 || stack_size < (size_t)count) fail("invalid S-expression size");
  Value *value = new_items(3, tag, (size_t)count);
  Value **items = value->items;
  for (int i = count - 1; i >= 0; --i) items[i] = pop();
  push(value);
}

void sil_length(void) {
  Value *value = pop();
  if (value->kind == 0) fail("array, string, or S-expression expected");
  push(number((int64_t)value->length));
}

static size_t index_of(Value *object, Value *position) {
  if (object->kind == 0) fail("array, string, or S-expression expected");
  int64_t index = as_number(position);
  if (index < 0 || (uint64_t)index >= object->length) fail("index out of bounds");
  return (size_t)index;
}

void sil_elem(void) {
  Value *position = pop(), *object = pop();
  size_t index = index_of(object, position);
  push(object->kind == 1
    ? number(((uint32_t *)object->items)[index])
    : ((Value **)object->items)[index]);
}

void sil_set(void) {
  Value *value = pop(), *position = pop(), *object = pop();
  size_t index = index_of(object, position);
  if (object->kind == 1) {
    int64_t code = as_number(value);
    if (code < 0 || code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff))
      fail("invalid character code");
    ((uint32_t *)object->items)[index] = (uint32_t)code;
  } else ((Value **)object->items)[index] = value;
}

void sil_dup(void) { Value *value = pop(); push(value); push(value); }
void sil_drop(void) { (void)pop(); }
void sil_match_fail(void) { fail("no matching switch case"); }

void sil_match_type(int kind) {
  Value *value = pop();
  push(number(value->kind == kind));
}

void sil_match_tag(const char *tag, int count) {
  Value *value = pop();
  push(number(value->kind == 3 && value->length == (size_t)count &&
    strcmp(value->tag, tag) == 0));
}

int sil_pop_true(void) { return as_number(pop()) != 0; }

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
struct Pair { Value *left, *right; const Pair *next; };

static int equal(Value *left, Value *right, const Pair *seen) {
  if (left->kind != right->kind) return 0;
  if (left->kind == 0) return left->number == right->number;
  for (const Pair *entry = seen; entry; entry = entry->next)
    if (entry->left == left && entry->right == right) return 1;
  if (left->length != right->length) return 0;
  if (left->kind == 1)
    return memcmp(left->items, right->items, left->length * sizeof(uint32_t)) == 0;
  if (left->kind == 3 && strcmp(left->tag, right->tag)) return 0;
  Pair next = {left, right, seen};
  Value **a = left->items, **b = right->items;
  for (size_t i = 0; i < left->length; ++i)
    if (!equal(a[i], b[i], &next)) return 0;
  return 1;
}

static Value *concat(Value *left, Value *right) {
  if (left->kind == 2 && right->kind == 2) {
    Value *result = new_items(2, NULL, left->length + right->length);
    Value **items = result->items;
    memcpy(items, left->items, left->length * sizeof(Value *));
    memcpy(items + left->length, right->items, right->length * sizeof(Value *));
    return result;
  }
  if ((left->kind == 1 || left->kind == 0) &&
      (right->kind == 1 || right->kind == 0) &&
      (left->kind == 1 || right->kind == 1)) {
    char first[32], second[32];
    if (left->kind == 0) {
      snprintf(first, sizeof(first), "%" PRId64, left->number);
      left = new_string(first);
    }
    if (right->kind == 0) {
      snprintf(second, sizeof(second), "%" PRId64, right->number);
      right = new_string(second);
    }
    Value *result = new_value(1);
    result->length = left->length + right->length;
    result->items = allocate(result->length, sizeof(uint32_t));
    uint32_t *items = result->items;
    memcpy(items, left->items, left->length * sizeof(uint32_t));
    memcpy(items + left->length, right->items, right->length * sizeof(uint32_t));
    return result;
  }
  fail("incompatible operands for +");
  return NULL;
}

void sil_binop(int operation) {
  Value *right = pop(), *left = pop();
  if (operation == 5 || operation == 6) {
    int same = equal(left, right, NULL);
    push(number(operation == 5 ? same : !same));
    return;
  }
  if (operation == 0 && (left->kind || right->kind)) {
    push(concat(left, right));
    return;
  }
  int64_t a = as_number(left), b = as_number(right), result;
  switch (operation) {
    case 0: result = (int64_t)((uint64_t)a + (uint64_t)b); break;
    case 1: result = (int64_t)((uint64_t)a - (uint64_t)b); break;
    case 2: result = (int64_t)((uint64_t)a * (uint64_t)b); break;
    case 3: case 4: {
      if (!b) fail("division by zero");
      if (a == INT64_MIN && b == -1) fail("division overflow");
      int64_t quotient = a / b, remainder = a % b;
      if (remainder && ((a < 0) != (b < 0))) --quotient;
      result = operation == 3 ? quotient
        : (remainder && ((a < 0) != (b < 0)) ? remainder + b : remainder);
      break;
    }
    case 7: result = a < b; break;
    case 8: result = a <= b; break;
    case 9: result = a > b; break;
    case 10: result = a >= b; break;
    case 11: result = (a != 0) && (b != 0); break;
    case 12: result = (a != 0) || (b != 0); break;
    default: fail("unknown binary operator"); return;
  }
  push(number(result));
}

typedef struct Seen Seen;
struct Seen { Value *value; const Seen *next; };

static void print_value(Value *value, const Seen *seen);

static void check_acyclic(Value *value, const Seen *seen) {
  if (value->kind == 0 || value->kind == 1) return;
  for (const Seen *entry = seen; entry; entry = entry->next)
    if (entry->value == value) fail("cannot print a cyclic object");
  Seen next = {value, seen};
  Value **items = value->items;
  for (size_t i = 0; i < value->length; ++i)
    check_acyclic(items[i], &next);
}

static int is_list(Value *value) {
  if (value->kind != 3) return 0;
  if (strcmp(value->tag, "nil") == 0 && value->length == 0) return 1;
  Value *current = value;
  size_t steps = 0;
  while (current->kind == 3 && strcmp(current->tag, "cons") == 0 && current->length == 2) {
    if (++steps > 100000) return 0;
    current = ((Value **)current->items)[1];
  }
  return current->kind == 3 && strcmp(current->tag, "nil") == 0 && current->length == 0;
}

static void print_value(Value *value, const Seen *seen) {
  if (value->kind == 0) { printf("%" PRId64, value->number); return; }
  for (const Seen *entry = seen; entry; entry = entry->next)
    if (entry->value == value) fail("cannot print a cyclic object");
  Seen next = {value, seen};
  if (value->kind == 1) {
    uint32_t *codes = value->items;
    for (size_t i = 0; i < value->length; ++i) put_code(codes[i]);
  } else if (value->kind == 2) {
    putchar('[');
    Value **items = value->items;
    for (size_t i = 0; i < value->length; ++i) {
      if (i) fputs("; ", stdout);
      print_value(items[i], &next);
    }
    putchar(']');
  } else if (is_list(value)) {
    putchar('{');
    Value *current = value;
    size_t i = 0;
    while (current->length == 2) {
      Value **items = current->items;
      if (i++) fputs(", ", stdout);
      print_value(items[0], &next);
      current = items[1];
    }
    putchar('}');
  } else {
    fputs(value->tag, stdout);
    if (value->length) {
      putchar('(');
      Value **items = value->items;
      for (size_t i = 0; i < value->length; ++i) {
        if (i) fputs(", ", stdout);
        print_value(items[i], &next);
      }
      putchar(')');
    }
  }
}

void sil_write(void) {
  Value *value = pop();
  check_acyclic(value, NULL);
  print_value(value, NULL);
  putchar('\n');
}

static int next_input(void) {
  int ch;
  do { ch = getchar(); } while (ch == ' ' || ch == '\n' || ch == '\t' || ch == '\r' || ch == ',');
  return ch;
}

static Value *parse_input(int first);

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

static Value *parse_string(void) {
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
  Value *value = new_string_bytes(bytes, length);
  free(bytes);
  return value;
}

static Value *parse_input(int first) {
  if (first == '"') return parse_string();
  if (first == '[') {
    Value **items = NULL;
    size_t count = 0, capacity = 0;
    for (;;) {
      int ch = next_input();
      if (ch == ']') break;
      if (ch == EOF) fail("unterminated input array");
      if (count == capacity) items = grow(items, &capacity, sizeof(*items));
      items[count++] = parse_input(ch);
    }
    Value *array = new_items(2, NULL, count);
    memcpy(array->items, items, count * sizeof(*items));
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
  return NULL;
}

void sil_read(void) {
  int first = next_input();
  if (first == EOF) fail("input exhausted");
  push(parse_input(first));
}
