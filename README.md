# Simple Imperative Language interpreter

Starter project for a coursework interpreter implemented through an AST.

## Supported language features

The interpreter supports a compact imperative language with integer arithmetic and control flow:

- strings, nested array literals, indexing, indexed assignment, and `.length`
- variable assignment and reassignment
- arithmetic operators: `+`, `-`, `*`, `/`, `%`
- comparison operators: `==`, `!=`, `<`, `<=`, `>`, `>=`
- boolean operators: `&&`, `!!`
- input/output statements: `read`, `write`
- flow control: `if ... else`, `while`, `do ... while`, `for`
- blocks: `{ ... }`
- comments: `-- ...` and `(* ... *)`
- empty statement: `skip`
- runtime checks for undefined variables, exhausted input, and division by zero
- JSON parsing and rendering of the AST

A SIL program is a block with one or more statements. Declare variables with
`var` at the start of their scope, before statements. Use `fun` to declare a
function and `return` to return a value. Pattern variables are declared by
their case patterns.

```sil
{
    var n;
    read(n);
    if (n > 0) {
        write(n);
    } else {
        write(0);
    }
}
```

## Example program

The current `program.sil` reads one value and builds a string describing its
contents using an explicit traversal stack and type patterns:

```sh
cabal run sil-interpreter -- run program.sil --input '[1, "hello", [2, 3]]'
cabal run sil-interpreter -- run program.sil --machine --input '[1, "hello", [2, 3]]'
```

Both commands print `[array [1, hello, array [2, 3]]]`.

Another example computes factorials:

```sil
{
    var rep, n, f;
    read(rep);

    while (rep > 0) {
        rep -= 1;
        read(n);

        f = 1;

        while (n > 0) {
            f *= n;
            n -= 1;
        }

        write(f);
    }
}
```

This example reads numbers, computes factorials, and prints each result as a separate line.

## Command-line interface

Install GHC and Cabal, then run. Cabal will fetch the Megaparsec parser dependency:

```sh
cd sil-interpreter
cabal run sil-interpreter -- --help
```

Execute a program. Values passed to `write` are printed one per line:

```console
$ cabal run sil-interpreter -- run sexpressions.sil
Node(1, Nil)
{0, 1, 2, 3}
{1, 2, 3, 4}
```

To execute the same source through the abstract machine, add `--machine`.
The program is compiled in memory and passed directly to the machine
interpreter; no `.sam` file is needed:

```sh
cabal run sil-interpreter -- run sexpressions.sil --machine
```

This also works for `.json` AST input. `.sam` files run on the machine automatically.

The `run`, `check`, and `ast` commands also accept `.json` files containing
the JSON AST. The file extension selects the parser:

```sh
cabal run sil-interpreter -- run list_example.json --input '[1, 2, 3]' '[10, 20]'
cabal run sil-interpreter -- check list_example.json
cabal run sil-interpreter -- ast list_example.json --pretty
```

Machine programs use `.sam` files containing JSON instruction arrays. Run or
check one with the same commands and input option:

```sh
cabal run sil-interpreter -- run program.sam --input '[1, "hello", [2, 3]]'
cabal run sil-interpreter -- check program.sam
```

Compile SIL source or its JSON AST to a SAM program. Without `-o`, the
instruction array is printed to standard output:

```sh
cabal run sil-interpreter -- compile program.sil -o /tmp/program.sam
cabal run sil-interpreter -- run /tmp/program.sam --input '[1, "hello", [2, 3]]'
cabal run sil-interpreter -- compile list_example.json
```

The compiler is also available as `compileProgram :: Program -> MachineProgram`.
SIL source and JSON AST input share a code generator. The compiler resolves
declared variables to global, local, or argument locations. It uses local slots
for compiler temporaries and emits `CALL`, `BEGIN`, and `END` for functions.
Expressions evaluate their operands from left to right. Conditional branches use
jumps with unique labels, and `for` lowers to initialization followed by a loop
whose body ends with the step.

Generate Linux x86-64 assembly from a SIL program or from its `.sam` machine
instructions:

```sh
cabal run sil-interpreter -- compile-asm simple_x86.sil -o simple_x86.s
cc simple_x86.s runtime/x86_runtime.c -o simple_x86
cabal run sil-interpreter -- compile simple_x86.sil -o simple_x86.sam
cabal run sil-interpreter -- compile-asm simple_x86.sam -o simple_x86.s
```

Inspect virtual register IR for SIL, JSON AST, or SAM input with `--ir`.
Omit `-o` to print the listing to standard output.

```sh
cabal run sil-interpreter -- compile-asm simple_x86.sil --ir
cabal run sil-interpreter -- compile-asm simple_x86.sam --ir -o simple_x86.ir
```

`RegisterIR.machineToIR` uses a symbolic stack and Ershov numbers to schedule
binary expression trees. Equal register requirements increase the required
count by one. The larger subtree runs first when safe, preserving operand
positions and the order of potential failures. Effects and control flow
materialize pending values in frame-local registers `v0`, `v1`, … from the
bottom of the stack up. Instructions read all sources before overwriting
their destination. Call operands appear in argument order. The listing
omits unreachable code. The assembly backend runs Chaitin graph coloring separately
for each function. Inspect the same assignments used for code generation
with the following command.

```sh
cabal run sil-interpreter -- compile-asm simple_x86.sil --allocation
```

The allocator uses the five callee-saved registers `%rbx` and `%r12` through
`%r15`. It removes vertices with fewer than five remaining neighbors and
assigns colors in reverse removal order. If no such vertex remains, it
spills the vertex with the lowest ratio of static references to remaining
neighbors. This heuristic may spill even when another coloring would fit.

Each `spill[i]` denotes a distinct eight-byte slot in the current frame.
The emitter uses reserved scratch registers to handle spilled operands.
Each function saves and restores only the callee-saved registers it uses.
Add `-o homes.txt` to write the allocation report to a file.

Inspect virtual register interference per function with either command.

```sh
cabal run sil-interpreter -- compile-asm simple_x86.sil --interference
cabal run sil-interpreter -- compile-asm program.sam --live-ranges -o ranges.txt
```

Each graph row lists registers that must have different locations from the
register on the left. Each register name has one vertex per function, even
when reused. `--live-ranges` adds numbered IR and the registers live before
and after each instruction. For example, `12.out-13.in` means a value is
live from just after instruction 12 through entry to instruction 13.
Ranges follow listing order and split at redefinitions. The analysis follows
branches and loops to a fixed point. Calls use their arguments and define
their result. Physical calling convention constraints are outside this pass.

The Linux x86-64 backend emits GNU AT&T assembly. Globals live in `.bss`.
Functions use the System V AMD64 calling convention. The first six arguments
arrive in `%rdi`, `%rsi`, `%rdx`, `%rcx`, `%r8`, and `%r9`. Additional arguments
arrive on the stack. Each function copies arguments into mutable frame slots,
keeps the stack 16-byte aligned at calls, and returns a value in `%rax`.

A SIL value occupies one 64-bit word. Signed integers from -2^62 through
2^62 - 1 use the encoding `2*n + 1`. Integer arithmetic, comparisons, and
branches have native fast paths. Larger signed 64-bit integers use a heap
object. The runtime also handles overflow from the immediate range, object
operations, checked indexing, and I/O. Zero denotes an uninitialized slot.
Even nonzero words point to objects with a 24-byte header and an inline
payload. The runtime does not collect unreachable heap objects.

Regenerate assembly when switching to this runtime because the value ABI
changed. Link generated assembly with `runtime/x86_runtime.c` as shown above.
`READ` accepts numbers, JSON strings, or nested arrays from standard input.
The example initializes `x = 3`, `y = 4`, then stores `42` in `z`. It has no
`write`, so the executable produces no output.

Run `sh tests/native.sh` on Linux x86-64 to check call alignment and compare
compiled output with the stack interpreter.

The source parser requires a semicolon after `var x, y, z`.

The JSON AST represents declaration-free programs with implicit globals. The
`ast` command accepts JSON AST input and SIL source expressible in that format.
Programs using declarations, function calls, or returns require SIL source.

To see stack depths in the style of the target pattern probes, compile with
`--stack-depth`:

```sh
cabal run sil-interpreter -- compile program.sil --stack-depth
cabal run sil-interpreter -- compile list_example.json --stack-depth -o /tmp/program-stack.txt
```

This produces an aligned text listing with labels and a `--   n` comment showing
the value stack depth **after** each instruction. For example, `write(1 + 2)`
produces depths `1`, `2`, `1`, `0` for `CONST 1`, `CONST 2`, `BINOP "+"`, `WRITE`.
The text listing is for inspection; executable `.sam` files still use the default
JSON output.

Depths follow both conditional edges and loop back edges. Stack underflow and
conflicting depths at a control-flow join are reported as errors.
`SCOPE`, `ENTER`, and `LEAVE` preserve the value stack. `MF` terminates its path
without consuming a value; unreachable instructions show `-- unreachable`
instead of a negative depth. This analysis checks stack structure independently
of runtime values and does not predict which condition or pattern will match.

The library exposes `StackDepth.analyzeStackDepth`, returning per-instruction
depths (`Nothing` for unreachable code), the maximum depth, and the normal exit
depth (`Nothing` if no path reaches it). `StackDepth.machineToStackListing`
renders the annotated listing. `compileProgramChecked` also runs this analysis
to validate generated code.

The JSON format has a statement at its root. Statements include `"skip"`,
`{"read":"name"}`, `{"write":expression}`,
`{"assn":{"dst":"name","src":expression}}`, and
`{"seq":{"left":statement,"right":statement}}`. Control flow uses `while`
with `cond` and `body`, `do` with `body` and `cond`, or `if` with `cond`,
`then`, and `else`. Expressions are `{"var":"name"}`, `{"const":integer}`,
or an object with `binop`, `left`, and `right`. The `ast` command prints this
format for supported programs.

Strings and arrays work in SIL, the JSON AST, and compiled SAM programs:

```sil
{
    var text, values;
    text = "hello";
    text[0] = 72;
    values = [text, [1, 2], []];
    values[1][0] += 9;
    write(text);              -- Hello
    write(values[1]);         -- [10; 2]
    write(values.length);     -- 3
}
```

Indexing starts at zero. String elements are Unicode character codes; assigning
an element requires a valid Unicode scalar value. `.length` counts array elements
or Unicode characters. Strings use JSON
escapes, including `\n`, `\"`, `\\`, and `\u0041`. Arrays can contain any supported
value. Assignment copies a reference, so mutations are visible through aliases.
Each literal evaluation allocates a new object. `+` concatenates arrays into a
new array, preserving references to nested objects. `write` resolves references
at program completion, matching the direct interpreter; cyclic arrays produce
an error.

`+` also concatenates strings, allocating a new string. If one operand is a
string and the other is an integer, the integer is converted to decimal text:
`"n=" + 42` produces `"n=42"`, and `42 + "!"` produces `"42!"`.
These rules also apply to `+=`, including indexed compound assignments.

`==` and `!=` compare values by content. Arrays compare their elements;
S-expressions compare their constructor names, arities, and fields recursively.
Different value types compare unequal. In particular, `stack != {}` tests
whether a list is nonempty. Cyclic objects compare without infinite recursion:
revisiting the same pair of objects counts as equal along that path, while all
other fields must still match. Printing cyclic objects remains an error.

The JSON expression forms are `{"string":"hello"}`,
`{"array":[expression, ...]}`, `{"elem":expression,"index":expression}`, and
`{"length":expression}`. Indexed writes use
`{"setindex":{"target":expression,"index":expression,"value":expression}}`;
compound writes use `setindexop` with the same fields plus `"op":"+"` (or
another supported assignment operator). Both compact and pretty AST output
support these forms.

The compiler follows the instruction names in `examples/abstract_machine.txt`:
`STRING text` allocates a string; `ARRAY n` pops the last `n` values into an
array in evaluation order; `LENGTH` replaces an object with its length;
`ELEM` pops an index and object and pushes the element; `SET` pops a value,
index, and object and updates that element without pushing a result. In SAM
JSON these are `{"STRING":"text"}`, `{"ARRAY":2}`, `"LENGTH"`, `"ELEM"`, and
`"SET"`. Indexed compound assignments use generated temporary variables whose
names cannot collide with program variables. Bounds, types, and character codes
are checked at runtime.

Inspect the parsed AST as compact or formatted JSON:

```sh
cabal run sil-interpreter -- ast list_example.json
cabal run sil-interpreter -- ast list_example.json --pretty
```

Check syntax without executing the program:

```sh
cabal run sil-interpreter -- check program.sil
```

The `--input` option (also spelled `-i`) accepts space-separated or
comma-separated integers. Each `read` consumes the next input value.

Input values can also be JSON strings or JSON-style arrays containing integers,
strings, and other arrays, including empty arrays. Quote each array to protect
brackets and spaces from the shell.
Each top-level value is consumed by one `read`; an array is a single value:

```sh
cabal run sil-interpreter -- run list_example.json --input '[1, 2, 3]' '[10, 20]'
```

This example pairs elements up to the shorter array's length and prints the
linked list `[[1; 10]; [[2; 20]; 0]]`. Scalars and arrays can be mixed,
for example `--input 3 '[4, 5]' '[]'`. Strings and arrays are also accepted by `.sam` files and `--machine`.

For string input, keep the JSON double quotes inside shell single quotes.
For example, save `{ var text; read(text); write(text); }` as `echo.sil`, then run:

```sh
cabal run sil-interpreter -- run echo.sil --input '"hello world"'
```

This prints `hello world`. Empty strings (`'""'`), Unicode text, and JSON
escapes such as `\n`, `\"`, `\\`, and `\u0041` are supported. Strings can
also appear in arrays, for example `--input '["hello", ["world", 42]]'`.
Each top-level string is consumed by one `read`, just like an array or integer.

The library provides `Input.parseInputValues` and
`runProgramInput :: [InputValue] -> Program -> Either StateError [OutputValue]`.
The machine provides `runMachineInput` with the same input and output types,
and `runMachineValues` for integer inputs with general output. `runMachine`
retains its integer-only input/output API.

## Tagged expressions

`TaggedExpr.runTagged` accepts a JSON expression with tags `0` (constant),
`1` (variable), or `2` (binary operation), plus an associative list of
integer variables. The list uses `[1, [name, value], rest]` for a binding and
`[0]` for its end. It evaluates the expression directly and through the
existing compiler and stack machine, returning both results and the expression
instructions.

```sh
cabal repl lib:sil-interpreter
```

```haskell
import TaggedExpr
runTagged "[2,\"+\",[2,\"*\",[1,\"a\"],[0,5]],[2,\"-\",[0,0],[0,1]]]" "[1,[\"a\",4],[0]]"
```

Both results are `19`. The direct evaluator and machine runner reuse the
project's existing numeric semantics, including undefined-variable and
division-by-zero errors.

Running the executable without arguments displays the help text.

The parsers are also available as `parseProgram :: String -> Either ParseError Program`,
`parseJsonProgram :: String -> Either String Program`, and
`parseMachine :: String -> Either String MachineProgram`.

## S-expressions and lists

Constructors begin with an uppercase letter and accept zero or more arguments:
`Nil`, `Node()`, `Node(1, Leaf(2))`. Constructor names are case sensitive.
Character literals such as `'A'` evaluate to their integer character codes.

Brace lists lower to lowercase `cons`/`nil` S-expressions. The right-associative
`:` operator prepends a value; it binds below arithmetic and above comparisons.

```sil
{
  var x, xs;
  x = Node(1, Nil);
  xs = {1, 2, 3};
  write(x);
  write(0 : xs);
  write({1, 2, 3, 4});
}
```

Output, with either the direct interpreter or `--machine`:

```text
Node(1, Nil)
{0, 1, 2, 3}
{1, 2, 3, 4}
```

Run the included example using `cabal run sil-interpreter -- run sexpressions.sil`.
Proper `cons(head, tail)` chains ending in `nil` print with braces, including
the empty list `{}`. Other constructors and improper lists print by name,
for example `cons(1, 2)`. `Nil` remains distinct from the list terminator `nil`.

S-expression fields support zero-based indexing and indexed assignments, with
the same reference and bounds-checking behavior as arrays. `.length` returns
the constructor's arity, so a `cons` cell has length two. Cyclic objects cannot
be printed.

AST JSON uses `{"sexp":"Node","args":[{"const":1},{"sexp":"Nil","args":[]}]}`.
Lists and `:` use the same representation with names `cons` and `nil`.
The compiled instruction `{"SEXP":["Node",2]}` consumes two stack values in
source argument order and pushes the new object. Both JSON parsers validate
the new forms, and both serializers emit them.

## Pattern matching

Pattern matching is available in the direct interpreter and the abstract machine
for both SIL source and JSON programs:

```sil
{
  var value = Pair(11, 22);
  switch (value) {
    case whole @ Pair(first, second) -> write(first); write(second);
    | case _ -> skip;
  }
}
```

The switch expression is evaluated once. Cases are tried in order, and only the
first matching branch executes. If none matches, execution reports a runtime
error. Each switch needs at least one case and each case needs a statement.

Patterns support `_`, variable bindings, aliases (`name @ pattern`), strings,
characters, arrays, constructors, lists (`{head, next}` or `head : tail`),
parentheses, and the type patterns `#int`, `#array`, `#string`, and `#sexp`.
Array patterns require an exact length; constructor patterns require an exact
name and arity. Strings match by content, and characters match integer character
codes. Integer literal patterns are accepted in JSON; the SIL pattern grammar
uses character literals instead.

Bindings shadow outer variables only for the selected branch. Assignments to
other variables and mutations of shared objects persist. Repeated names are
allowed: siblings bind from left to right, so the later binding wins. An alias
binds before its inner pattern, so `x @ Leaf(x)` binds `x` to the element,
matching the target compiler's binding order.
Failed cases leave no bindings behind.

JSON uses `{"switch":{"scrutinee":expression,"branches":[...]}}`, with each
branch containing `pattern` and `branch`. Patterns use `{"wildcard":[]}`,
`{"bind":{"pattern":pattern,"name":"x"}}`, `{"array":[patterns]}`, or
`{"sexp":"Name","args":[patterns]}`. Literals are bare strings or integers;
type patterns are the strings `"#int"`, `"#array"`, `"#string"`, and `"#sexp"`.
These four strings are reserved as type patterns when decoding JSON, as in the
target format; that format cannot distinguish them from literal string patterns.

`compile` and `run --machine` support switches, including nested switches and
switches inside loops. `compileProgramChecked` retains its existing `Either`
API and accepts all AST statement forms.

The compiler uses an ordered pattern matrix. Rows identify source branches;
columns identify paths into the scrutinee. It tests the leftmost constrained
column of the first row and recursively builds a specialized matrix for a
successful test and a default matrix for a failed test. Array and constructor
specialization expands their children into columns. Wildcards and compatible
type patterns participate in each applicable specialization, preserving branch
priority. Common constructor tests are shared; each branch body is emitted once.
Only successful matches store pattern bindings, in the same order as the direct
interpreter. The compiler assigns local slots to each scrutinee and branch
binding. It resolves uses within the branch to those slots, so nested switches
can shadow an outer binding and the enclosing code keeps its own locations.

SAM uses the primitive instructions from `examples/abstract_machine.txt`.
The `.sam` file format remains a JSON instruction array:

| JSON instruction | Stack effect and behavior |
| --- | --- |
| `{"LD":["Glob","x"]}` | Push the value at the location. |
| `{"ST":["Loc",0]}` | Pop a value and store it at the location. |
| `{"PATT":"#int"}` | Consume one value; push integer `1` if its type matches, otherwise `0`. Types are `#int`, `#array`, `#string`, and `#sexp`. |
| `{"PATT":["Tag","Pair",2]}` | Consume one value; push `1` for an S-expression with this exact name and arity, otherwise `0`. Arity must be nonnegative. |
| `"DUP"` | Duplicate the top value. Objects retain their reference identity. |
| `"DROP"` | Discard the top value. |
| `"SCOPE"` | Open a scope marker. |
| `"ENTER"` | Mark the current scope as entered. |
| `"LEAVE"` | Close the entered scope marker. |
| `"MF"` | Stop with `NoMatchingPattern` (`no matching switch case` in the CLI). This instruction occurs in the target compiler's output although it is omitted from the description. |

Locations are `["Glob",name]`, `["Loc",index]`, and `["Arg",index]`. Local and
argument indices are zero-based. Scope markers preserve the operand stack and
the values stored at explicit locations.

For example, this SAM program outputs `2` and then `10`:

```json
[
  {"BEGIN":[0,1]},
  {"CONST":10}, {"ST":["Glob","x"]},
  {"CONST":2}, {"ST":["Loc",0]}, {"LD":["Loc",0]}, "WRITE",
  {"LD":["Glob","x"]}, "WRITE", "END"
]
```

Scope construction must finish before another scope is opened. `ENTER` without
a scope under construction, `LEAVE` without an entered scope, and reaching the
end of a program with an unclosed scope report type errors.

`PATT` returns `0` for incompatible types. String literal patterns use a string
type check followed by `STRING` and `BINOP ==`; string `==` and `!=` compare
content in both interpreters. Integer comparisons, `LENGTH`, `ELEM`, and jumps
perform the remaining tests and field access. Shape checks precede field access,
so incompatible patterns fail without raising type or bounds errors. Operand
instructions report stack underflow when their required values are unavailable.

The former `ISTYPE`, `ISTAG`, `STREQ`, `BIND`, `ENDSCOPE`, and `MATCHFAIL` forms
have been replaced. Regenerate older compiled switch programs using `compile`.

## Test suite

The project includes an HUnit-based test suite in [tests/Tests.hs](tests/Tests.hs). It is wired into the Cabal project and can be executed with:

```sh
cabal test sil-interpreter-tests --test-show-details=direct
```

The test suite covers the full implemented functionality of the interpreter:

- parsing of all statement kinds: `read`, `write`, assignments, `if`, `while`, `do while`, `for`, blocks, `skip`
- AST construction and operator precedence rules
- all arithmetic, comparison, and boolean operators
- runtime evaluation of expressions and variable lookups
- assignment operators: `+=`, `-=`, `*=`, `/=`, `%=`
- `if` with and without an `else` branch
- `for`, `while`, and `do while` loop semantics
- runtime error handling for undefined variables, exhausted input, and division by zero
- CLI argument parsing for `run`, `ast`, `check`, and help output
- JSON generation for compact and pretty output
- JSON parsing, execution, and validation

This ensures the interpreter behavior stays aligned with the actual AST, parser, evaluator, and command-line interface.
