# Booleans

In Tcl, canonical boolean results are represented by the integers `1` (true) and `0` (false).
At the same time, Tcl commands and expressions accept a rich set of case-insensitive boolean strings.
Tcl caches a native boolean internal representation after the first check so repeated evaluations stay fast.

## Boolean Vocabulary and Truthiness

Tcl recognizes two overlapping categories of values in boolean contexts depending on the command used:

| Category | True Values | False Values | Accepted By |
| --- | --- | --- | --- |
| Boolean literals | `1`, `true`, `yes`, `on` | `0`, `false`, `no`, `off` | `expr`, `if`, `while`, `string is boolean` |
| Arbitrary numbers | Any non-zero int or float (`42`, `-1`, `3.14`, `Inf`) | `0`, `0.0`, `-0.0` | `expr`, `if`, `while` (not `string is boolean`) |

Boolean words are **case-insensitive** (`True`, `YES`, `oFf`), and Tcl also accepts any **unambiguous prefix** of a boolean word (`t`, `tr`, `y`, `f`, `n`, `of`):

```tcl
puts [expr {bool("YES")}]   ;# => 1
puts [expr {bool("tr")}]    ;# => 1
puts [expr {bool("of")}]    ;# => 0
```

The single letter `"o"` is rejected (`expected boolean value but got "o"`) because it is ambiguous between `on` and `off`.
In code you write, prefer canonical `1`/`0` or full words `true`/`false` for clarity; prefix matching mainly exists to handle interactive or configuration inputs.

~~~~exercism/note
Why does Tcl accept `yes`/`no`, `on`/`off`, and abbreviated prefixes as booleans?
Tcl began in 1988 as an interactive command language embedded in workstation tools, so `yes`/`no` and prefix shortcuts (`y`, `n`, `t`, `f`) were built in to save typing at a command prompt.
`on` and `off` were added in 1992 during early Tk development to match X11 resource files (`.Xdefaults`) and switch-style widget and channel options.
~~~~

### Barewords in `expr`

Inside `expr {...}`, unquoted words are normally rejected as syntax errors (`invalid bareword`), with two exceptions: recognized boolean words (including their unambiguous prefixes) and floating-point `Inf`/`NaN`.
That allows `true`, `false`, `yes`, `no`, `on`, and `off` to appear directly as literals in braced expressions:

```tcl
puts [expr {true && !off}]
# => 1
```

## Logical Operators and Precedence in `expr`

`expr` provides three logical operators, listed from highest to lowest precedence:

| Operator | Arity | Precedence | Description |
| --- | --- | --- | --- |
| `!` | Unary prefix | Highest | Logical NOT (`1` if operand is false, `0` if true) |
| `&&` | Binary infix | Middle | Short-circuit logical AND |
| `\|\|` | Binary infix | Lowest | Short-circuit logical OR |

All three operators always return `1` or `0`:

```tcl
set connected yes
set authenticated false
set local_override on

puts [expr {$connected && ($authenticated || $local_override)}]
# => 1
```

### Short-Circuit Evaluation

`&&` and `||` evaluate their left operand first and only evaluate the right operand if needed:

- In `a && b`, if `a` is false, `expr` immediately returns `0` without evaluating `b`.
- In `a || b`, if `a` is true, `expr` immediately returns `1` without evaluating `b`.

Short-circuiting lets you guard an expression that would otherwise fail on invalid input:

```tcl
set raw "invalid"

puts [expr {[string is boolean -strict $raw] && $raw}]
# => 0
```

Because `[string is boolean -strict $raw]` returns `0`, `expr` never attempts to parse `$raw` as a boolean.

### Normalizing Values with `bool()`

A single-operand `expr` returns its operand without converting it (`expr {"true"}` evaluates to `"true"`, and `expr {42}` evaluates to `42`).
When a procedure needs to return a canonical `1` or `0` from a variable that might hold `"yes"`, `"false"`, or a non-boolean number, wrap it in `bool()` or double-negate with `!!`:

```tcl
set setting "on"

puts [expr {$setting}]
# => on

puts [expr {bool($setting)}]
# => 1

puts [expr {!!$setting}]
# => 1
```

### Logical vs. Bitwise Operators

Do not confuse logical `&&` and `||` with single-character bitwise `&` and `|`:

## Inspecting Boolean Strings with `string is`

To validate untrusted text without triggering an exception, use the `string is` family of commands:

- `string is boolean ?-strict? string`: Returns `1` if `string` is a valid boolean literal, and `0` otherwise.
- `string is true ?-strict? string`: Returns `1` if `string` is a valid true literal (`1`, `true`, `yes`, `on`, or an unambiguous prefix).
- `string is false ?-strict? string`: Returns `1` if `string` is a valid false literal (`0`, `false`, `no`, `off`, or an unambiguous prefix).

```tcl
puts [string is boolean -strict "yes"]     ;# => 1
puts [string is boolean -strict "0"]       ;# => 1
puts [string is boolean -strict "1.0"]     ;# => 0
puts [string is true -strict "False"]      ;# => 0
puts [string is false -strict "False"]     ;# => 1
```

Key behaviors to remember:

- **Always pass `-strict` for validation**: Historically, `string is <class> ""` returns `1` on an empty string so interactive form fields can remain blank while being typed.
  Passing `-strict` makes empty strings return `0`.
  - The exception is validating widgets in a Tk GUI, where an empty value should not be a failure.
- **Boolean vocabulary only**: Unlike `expr` and `bool()`, `string is boolean` rejects general integers and floats such as `2`, `-1`, `0x1`, or `0.0`.

## Common Pitfalls

- **Comparing booleans with `==`**: Never write `expr {$flag == true}` or `expr {$flag == 1}`.
  In Tcl, `==` performs numeric comparison only when both operands are numbers; otherwise it compares strings, so `expr {"true" == 1}` and `expr {"yes" == "true"}` both evaluate to `0`!
  Write `expr {bool($flag)}` (or `expr {!$flag}` for negation), and compare two booleans for logical equivalence with `expr {bool($a) == bool($b)}`.
- **Expecting single-argument `expr {$flag}` to return `1` or `0`**: `expr {$flag}` returns `"true"` if `$flag` is `"true"`.
  Use `expr {bool($flag)}` when a `1` or `0` return value is required.
- **Forgetting `-strict` on `string is boolean`**: `[string is boolean ""]` evaluates to `1`, whereas `expr {bool("")}` raises an error.
  Always write `string is boolean -strict $val`.
- **Using `&` or `|` instead of `&&` or `||`**: Single `&` and `|` are integer bitwise operators that neither short-circuit nor accept words like `"true"`.
