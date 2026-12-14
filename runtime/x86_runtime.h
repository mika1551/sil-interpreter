#ifndef SIL_X86_RUNTIME_H
#define SIL_X86_RUNTIME_H
#include <stdint.h>
#include <stddef.h>

typedef uintptr_t Value;
typedef struct {
  uint64_t kind; /* 0 wide integer, 1 string, 2 array, 3 S-expression */
  size_t length;
  union { const char *tag; int64_t number; };
  Value items[];
} Object;
_Static_assert(sizeof(Value) == 8 && offsetof(Object, items) == 24, "SIL object ABI");

Value sil_wide(int64_t);
Value sil_binop(int, Value, Value);
Value sil_read(void);
void sil_write(Value);
Value sil_string(const char *, int);
Value sil_items(const char *, int, const Value *);
Value sil_length(Value);
Value sil_elem(Value, Value);
void sil_set(Value, Value, Value);
Value sil_match_type(int, Value);
Value sil_match_tag(const char *, int, Value);
int sil_true(Value);
void sil_scope(void);
void sil_enter(void);
void sil_leave_scope(void);
void sil_check_scope(void);
_Noreturn void sil_match_fail(void);
_Noreturn void sil_undefined(void);
#endif
