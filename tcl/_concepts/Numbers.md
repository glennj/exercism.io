# Numbers

Even though every Tcl value can be viewed as a string, Tcl maintains typed internal representations for numbers so arithmetic runs at native machine speed without reparsing text on every operation.
Tcl provides **arbitrary-precision integers** and **IEEE 754 double-precision floating-point numbers**, evaluated primarily through `expr`, `incr`, and `tcl::mathfunc`.

## Integers and Numeric Literals

Tcl integers automatically promote from machine words to arbitrary-precision ("bignum") integers whenever needed, so large calculations never wrap around or silently overflow:

```tcl
puts [expr {2 ** 100}]
# => 1267650600228229401496703205376
```

Tcl 9 supports explicit base prefixes and underscore (`_`) digit separators inside numeric literals:

- **Decimal**: `42`, `0d42`, `1_000_000`, `08` (leading zeros are decimal in Tcl 9)
- **Hexadecimal**: `0x2A`, `0xff_00`
- **Octal**: `0o77` (Tcl 9 removed legacy C-style `077` octal, preventing errors on zero-padded strings like `"08"` and `"09"`)
- **Binary**: `0b1010_1010`

Underscores may appear only between digits (not at the start or end of a number, and not immediately after a base prefix).

## Floating-Point Numbers

Floating-point numbers use standard IEEE 754 double-precision representation (`3.14`, `.5`, `2.`, `6.022e23`, `1_000.25`).
Case-insensitive `Inf`, `-Inf`, and `NaN` are also recognized inside expressions:

```tcl
puts [expr {1.0 / Inf}]
# => 0.0
```

As in any IEEE 754 language, binary floating-point values approximate decimal fractions (`expr {0.1 + 0.2}` yields `0.30000000000000004`).
(You can read more about floating-point numbers at [0.30000000000000004.com][float-guide].)
When exact decimal quantities such as currency cents are required, scale to integer units or round explicitly when formatting output.

## Evaluating Expressions with `expr`

Tcl commands do not evaluate infix math on their own -- `set x 2 + 2` fails because `set` sees three arguments after `x`.
Instead, `expr` evaluates mathematical and logical expressions:

| Operator | Meaning | Example |
| --- | --- | --- |
| `+`, `-`, `*` | Addition, subtraction, multiplication | `expr {3 * (4 + 2)}` -> `18` |
| `/` | Division (integer if both operands are ints, float otherwise) | `expr {7 / 2}` -> `3` |
| `%` | Integer remainder (sign matches divisor) | `expr {17 % 5}` -> `2` |
| `**` | Exponentiation (right-associative: `2 ** 3 ** 2` is `2 ** 9`) | `expr {2 ** 10}` -> `1024` |
| `<<`, `>>`, `&`, `\|`, `^`, `~` | Bitwise shifts, AND, OR, XOR, NOT (integers only) | `expr {1 << 8}` -> `256` |

### Integer Division and Negative Remainders

When both operands of `/` are integers, Tcl performs **floor division** (rounding toward negative infinity, not truncating toward zero like C):

```tcl
puts [expr {7 / 2}]    ;# => 3
puts [expr {-7 / 2}]   ;# => -4
puts [expr {-7 % 2}]   ;# => 1
```

To force floating-point division when operands may be integers, convert at least one operand with `double()` (or multiply by `1.0`):

```tcl
set completed 3
set total 4
puts [expr {double($completed) / $total}]
# => 0.75
```

### Why You Should Always Brace `expr`

Always write `expr { ... }` rather than `expr ...`:

```tcl
# Good: braced expression
set total [expr {$price * $qty}]

# Dangerous and slow: unbraced expression
set total [expr $price * $qty]
```

Bracing `expr` matters for two critical reasons:

1. **Safety against double substitution**: With braces, `expr` performs variable and command substitution itself, treating each `$var` strictly as a single operand value.
   Without braces, the Tcl parser substitutes `$price` and `$qty` first, and then `expr` parses and substitutes the resulting string (a second round of parsing).
   If a variable holds user input such as a command like `[exit]` or unexpected words, an unbraced `expr` will execute embedded commands or fail with a syntax error, whereas `expr {$input + 1}` treats `$input` strictly as a single operand value.
2. **Bytecode compilation and avoiding repeated conversions ("shimmering")**: When `expr` receives a braced literal, Tcl compiles the expression into bytecode once and operates directly on native numeric representations.
   An unbraced `expr` forces Tcl to concatenate strings, reparse the expression on every call, and convert numbers to strings and back.

## Incrementing In Place with `incr`

`incr varName ?increment?` adds an integer increment (default `1`) directly to the variable named `varName` and returns the updated value:

```tcl
set attempts 0
incr attempts        ;# => 1
incr attempts 3      ;# => 4
incr attempts -1     ;# => 3
```

Key behaviors of `incr`:

- **Pass the variable name, not `$var`**: Just like `set` and `append`, `incr` mutates a variable by name (`incr count`, not `incr $count`).
- **Initializes unset variables**: If `varName` does not exist yet, `incr` treats it as starting at `0` and sets it to `increment` (or `1` if omitted).
- **Integers only**: Both the variable's current value and `increment` must be valid integers (including arbitrary-precision integers); passing a floating-point value like `1.5` raises an error.
  To update a floating-point variable, reassign with `set x [expr {$x + 1.5}]`.
- **Respects `const`**: Calling `incr` on a Tcl 9 `const` variable raises an error.

## Mathematical Functions (`tcl::mathfunc`)

Function calls inside `expr` -- such as `sqrt($x)` or `min($a, $b)` -- are translated by Tcl into command calls in the `::tcl::mathfunc` namespace (namespaces group related commands using `::` separators, covered in a later concept -- for example, `[::tcl::mathfunc::min $a $b]`).

Common built-in functions include:

- **Rounding and conversion**:
  - `floor(x)` / `ceil(x)` / `trunc(x)`: Return a **floating-point** value (`floor(2.9)` -> `2.0`, `ceil(2.1)` -> `3.0`, `trunc(-2.9)` -> `-2.0`).
  - `int(x)` / `entier(x)`: Truncate toward zero and return an **arbitrary-precision integer** in Tcl 9 (`int(2.9)` -> `2`, `int(-2.9)` -> `-2`).
  - `round(x)`: Round to the nearest integer, with ties rounded away from zero (`round(2.5)` -> `3`, `round(-2.5)` -> `-3`).
  - `double(x)`: Convert any numeric value to a floating-point number (`double(5)` -> `5.0`).
- **Magnitude, roots, and extrema**:
  - `abs(x)`: Absolute value, preserving integer or float representation.
  - `sqrt(x)`, `cbrt(x)`, `hypot(y, x)`: Floating-point square root, cube root, and Euclidean distance.
  - `isqrt(n)`: Exact integer square root (greatest integer less than or equal to the square root of `n`) for arbitrary-precision non-negative integers.
  - `min(x, ...)` / `max(x, ...)`: Minimum or maximum across one or more numeric arguments.
- **Floating-point classification**:
  - `isnan(x)`, `isinf(x)`, `isfinite(x)`: Return `1` or `0` to inspect special IEEE 754 values.

Because math functions are ordinary Tcl commands under `::tcl::mathfunc`, you can invoke them directly without `expr` or define custom functions that immediately work inside `expr`:

```tcl
puts [tcl::mathfunc::max 14 42 7]
# => 42

proc ::tcl::mathfunc::clamp {val lo hi} {
    expr {min(max($val, $lo), $hi)}
}

puts [expr {clamp(120, 0, 100)}]
# => 100
```

## Common Pitfalls

- **Leaving `expr` unbraced**: Always write `expr {$a + $b}`, never `expr $a + $b`.
- **Accidental integer division**: `expr {1 / 2}` is `0`; write `expr {1.0 / 2}` or `expr {double($a) / $b}` when you want a fractional result.
- **Expecting `floor()` or `ceil()` to return an integer**: Both return floats (`4.0`); wrap with `int()` (`expr {int(ceil($x))}`) when an integer string is expected.
- **Passing `$count` to `incr`**: `incr $count` tries to increment a variable named after `$count`'s value rather than `count` itself.

[float-guide]: https://0.30000000000000004.com
