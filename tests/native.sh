#!/bin/sh
# Run from the repository root on Linux x86-64.
set -eu
cabal build exe:sil-interpreter
sil=$(cabal list-bin exe:sil-interpreter)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cc -std=c11 -Wall -Wextra -Werror -c runtime/x86_runtime.c -o "$tmp/runtime.o"

compare_native() {
  echo "Testing $1"
  "$sil" compile-asm "$1" -o "$tmp/program.s"
  # Trap on a misaligned System V call site, including calls inside recursion.
  awk '/^[[:space:]]*call / {
    print "    testq $15, %rsp"
    print "    je 99f"
    print "    ud2"
    print "99:"
  } { print }' "$tmp/program.s" > "$tmp/checked.s"
  cc "$tmp/checked.s" "$tmp/runtime.o" -o "$tmp/program"
  "$sil" run "$1" --machine --input "$2" > "$tmp/expected"
  printf '%s\n' "$2" | "$tmp/program" > "$tmp/actual"
  diff -u "$tmp/expected" "$tmp/actual"
}

cat > "$tmp/ops.sil" <<'SIL'
{
  var x;
  fun fact(n) { if (n == 0) return 1; return n * fact(n - 1); };
  fun sub(a,b) { return a - b; };
  fun zero() { return 7; };
  read(x);
  write(fact(x)); write(sub(x, zero()));
  write(10 - (2 * 3)); write((0-7) / 3); write((0-7) % 3);
  write(7 / (0-3)); write(7 % (0-3)); write(6 / 3); write(6 % 3);
  write(x == 6); write(x != 6); write(x < 7); write(x <= 6);
  write(x > 5); write(x >= 6); write(x && 2); write(0 !! x);
  write("é" + x); write([1,2] + [3]); write("a😀"[1]);
  write("é" == "é"); write("a" != "b"); write([1,2] == [1,2]);
  switch (Node(Leaf(42), Nil)) { case Node(Leaf(item), Nil) -> write(item); }
}
SIL
compare_native "$tmp/ops.sil" 6
compare_native simple_x86.sil 0
compare_native strings_arrays.sil 0
compare_native sexpressions.sil 0
compare_native program.sam '[1, [2, 3], "abc"]'

cat > "$tmp/calls.sil" <<'SIL'
{
  fun even(n) { if (n == 0) return 1; return odd(n - 1); };
  fun odd(n) { if (n == 0) return 0; return even(n - 1); };
  fun seven(a,b,c,d,e,f,g) { g += a; return [g,f,e,d,c,b,a]; };
  fun many(a,b,c,d,e,f,g,h,i) {
    var saved = g + h;
    a += 10;
    i += even(h);
    return [saved, seven(a,b,c,d,e,f,g), i, h];
  };
  write(odd(15));
  write(many(1,2,3,4,5,6,7,8,9));
}
SIL
compare_native "$tmp/calls.sil" 0
"$sil" compile-asm "$tmp/calls.sil" --allocation -o "$tmp/homes"
grep -Fq 'spill[3]' "$tmp/homes"

# Keep all five colors and multiple spills live across a recursive call.
cat > "$tmp/pressure.sil" <<'SIL'
{
  fun nest(n) {
    if (n == 0) return 0;
    return [n, n+1, n+2, n+3, n+4, n+5, n+6, nest(n-1)];
  };
  write(nest(4));
}
SIL
compare_native "$tmp/pressure.sil" 0

cat > "$tmp/limits.sil" <<'SIL'
{
  var x, high = 4611686018427387903, low = 0 - high - 1;
  read(x);
  write(high); write(low); write(high + 1); write(low - 1);
  write(low / (0 - 1)); write(high * 2); write(high * high);
  write(4611686018427387904 - 1); write(9223372036854775807 + 1);
  write(x); write(x + 1); write(x - 1); write(x * 3);
  write(x / 7); write(x % 7); write(x < high); write(x == low);
  write(x && 1); write(0 !! x);
  if (x) write("wide " + x); else write("zero");
  switch (x) { case #int -> write([x] == [x]); }
}
SIL
compare_native "$tmp/limits.sil" 9223372036854775807
compare_native "$tmp/limits.sil" -9223372036854775808
compare_native "$tmp/limits.sil" 0

check_error() {
  printf '%s\n' "$1" > "$tmp/error.sil"
  "$sil" compile-asm "$tmp/error.sil" -o "$tmp/error.s"
  cc "$tmp/error.s" "$tmp/runtime.o" -o "$tmp/error"
  if "$tmp/error" 2> "$tmp/stderr"; then
    echo "Expected failure for $1" >&2
    exit 1
  fi
  grep -Fx "machine error: $2" "$tmp/stderr"
}
check_error '{ write(1 / 0); }' 'division by zero'
check_error '{ write("x" * 2); }' 'integer expected'
check_error '{ write([1][3]); }' 'index out of bounds'
