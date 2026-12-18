# About

MoonScript inherits its numeric model directly from [Lua 5.5][lua-manual].
There is only one `number` data type at the language level, backed by two internal subtypes: 64-bit signed **integers** and IEEE 754 double-precision **floating-point** numbers (`float`).
In most expressions, Lua converts between integers and floats automatically so you do not have to manage numeric casts manually.

## Integer and float literals

Numeric literals without a decimal point or exponent are stored as integers, while literals with `.` or scientific notation (`e` / `E`) are stored as floats.
You can also write integer literals in hexadecimal using the `0x` or `0X` prefix, and inspect any number's subtype with `math.type`.

```moonscript
count = 10            -- "integer"
ratio = 10.0          -- "float"
large = 2.5e4         -- 25000.0 ("float")
mask = 0xff           -- 255 ("integer")

kind_a = math.type count -- "integer"
kind_b = math.type ratio -- "float"
```

Unlike some languages, Lua and MoonScript do not support underscore digit separators (such as `1_000_000`) in numeric literals, and MoonScript 0.8.0 does not parse hexadecimal floating-point literals (such as `0x1p4`).

### Integer range and wraparound

64-bit integers range from `math.mininteger` (`-9223372036854775808`) to `math.maxinteger` (`9223372036854775807`).
Integer arithmetic (`+`, `-`, `*`, `//`, `%`) wraps around silently on overflow using two's complement arithmetic rather than promoting to a float or raising an error.
When exact precision beyond 64 bits is not needed, converting an operand to a float (for example by multiplying by `1.0` or using `/`) avoids integer wraparound.
Keep in mind that floats only represent integers exactly up to `2^53`.

## Arithmetic operators

MoonScript supports the standard Lua arithmetic operators:

| Operator | Operation | Result subtype |
| --- | --- | --- |
| `+`, `-`, `*` | Addition, subtraction, multiplication | Integer if both are integers, else float |
| `/` | Float division | Always float |
| `//` | Floor division | Integer if both are integers, else float |
| `%` | Modulo | Integer if both are integers, else float |
| `^` | Exponentiation | Always float |
| `-x` | Unary negation | Same as operand |

### Float division vs. floor division

Regular division (`/`) always produces a float, even when the operands divide evenly.
Floor division (`//`) divides and rounds toward negative infinity (`math.floor(a / b)`), preserving the integer subtype when both operands are integers.

```moonscript
half = 8 / 2        -- 4.0 (float)
int_half = 8 // 2   -- 4 (integer)
neg_div = -7 // 2   -- -4 (rounds toward -infinity, not 0)
float_div = 7.0 // 2 -- 3.0 (float because 7.0 is a float)
```

Dividing integers by zero with `//` or `%` raises an error, whereas float division by zero produces `inf` (`math.huge`), `-inf` (`-math.huge`), or `nan` (such as `0 / 0`).

### Modulo and exponentiation

Modulo (`%`) follows floor division (`a % b` equals `a - (a // b) * b`), so the result always has the same sign as the divisor `b` (or is `0`).
This differs from C-style remainder operators where `-7 % 3` is `-1`; in MoonScript and Lua, `-7 % 3` is `2`.

Exponentiation (`^`) is right-associative and has higher precedence than unary negation (`-2 ^ 2` evaluates to `-4.0`, not `4.0`).

```moonscript
clock_wrap = -1 % 12    -- 11
neg_power = -2 ^ 2      -- -4.0 (unary minus applies after ^)
pos_power = (-2) ^ 2    -- 4.0
```

## Compound update assignments

MoonScript provides shorthand update operators that reassign an existing variable: `+=`, `-=`, `*=`, `/=`, `%=`, `&=`, `|=`, `<<=`, and `>>=`.

```moonscript
balance = 100
balance += 50   -- 150
balance -= 20   -- 130
balance *= 1.1  -- 143.0
balance /= 2    -- 71.5
```

These operators compile to standard Lua reassignments (for example, `balance += 50` compiles to `balance = balance + 50`).
Note that MoonScript 0.8.0 does not support `//=` or `^=`; write `value = value // step` or `value = value ^ exp` instead.

## Strings in arithmetic

Lua converts a string that looks like a number when you use it with an arithmetic operator.
An integer string becomes an integer, and a string such as `"3.0"` becomes a float.
The reverse happens with `..`, which turns numbers into strings.

```moonscript
sum = "10" + 1        -- 11
half_float = "3.0" + 1 -- 4.0
product = "10" * "2"  -- 20
joined = 10 .. 20     -- "1020"
same = "10" == 10     -- false, comparisons do not convert
```

A string that is not a number, such as `"ten" + 1`, raises an error.
Relying on this conversion hides mistakes, so prefer to convert explicitly with `tonumber`.

## Bitwise operators

Lua 5.5 operates on 64-bit integers for bitwise operations:

- `&` -- bitwise AND
- `|` -- bitwise OR
- `<<` -- logical left shift (fills vacated bits with zeros)
- `>>` -- logical right shift (fills vacated bits with zeros; negative shifts shift in the opposite direction)
- `~x` -- unary bitwise NOT (inverts all 64 bits)

```moonscript
permissions = 0x01 | 0x04 -- 5 (binary 0101)
can_read = permissions & 0x01 -- 1
doubled = 3 << 2          -- 12
halved = 12 >> 2          -- 3
inverted = ~0             -- -1 (all 64 bits set)
```

Any float operand passed to a bitwise operator must have an exact integer representation (such as `4.0`); otherwise Lua raises a `"number has no integer representation"` error.

### Pitfall: binary XOR (`~`) in MoonScript

In raw Lua 5.3+, `a ~ b` is binary bitwise XOR, and `~=` is the not-equal operator.
In MoonScript 0.8.0, unary `~x` is supported, but binary `a ~ b` is not -- the parser treats `a ~ b` as calling `a` with `~b` (`a(~b)`), which fails at runtime on numbers.
If you need bitwise XOR in MoonScript, you can express it using `&`, `|`, and unary `~` as `(a | b) & ~(a & b)`.

## Operator precedence

From highest to lowest, numeric operators evaluate in this order:

1. Exponentiation (`^`) -- right-associative
2. Unary operators (`-`, `~`)
3. Multiplication and division (`*`, `/`, `//`, `%`)
4. Addition and subtraction (`+`, `-`)
5. Bit shifts (`<<`, `>>`)
6. Bitwise AND (`&`)
7. Bitwise OR (`|`)

## Core `math` functions and constants

Lua's standard `math` library is globally available without `require`:

- `math.abs(x)` -- absolute value of `x`.
- `math.floor(x)` and `math.ceil(x)` -- round down or up to the nearest integer (returning an integer when the result fits in 64 bits).
- `math.min(x, ...)` and `math.max(x, ...)` -- smallest or largest value among one or more arguments.
- `math.sqrt(x)` -- square root of `x` (always returns a float).
- `math.huge` -- positive float infinity (`inf`).
- `math.maxinteger` and `math.mininteger` -- maximum and minimum 64-bit integer values.
- `math.type(x)` -- returns `"integer"`, `"float"`, or `nil` if `x` is not a number.

```moonscript
value = 120
clamped = math.min(math.max(value, 0), 100)
root = math.sqrt 81            -- 9.0
bounded = math.floor 19.95     -- 19 (integer)
ceiling = math.ceil 19.05      -- 20 (integer)
```

Remember from `basics` that parenthesis-free calls swallow trailing arguments, so use parentheses when nesting `math` calls inside larger expressions (for example, `math.floor(x) + 1`).

## Random numbers

`math.random` returns a pseudo-random number, and its arguments choose the range.

- `math.random!` -- a float from `0` up to, but not including, `1`.
- `math.random(n)` -- an integer from `1` to `n`, inclusive.
- `math.random(m, n)` -- an integer from `m` to `n`, inclusive.

```moonscript
chance = math.random!          -- such as 0.4217
die = math.random 6            -- 1 to 6
offset = math.random -5, 5     -- -5 to 5
letters = {"a", "b", "c"}
pick = letters[math.random #letters]
```

Lua seeds the generator differently each time a program starts.
Call `math.randomseed(n)` to make the same sequence of numbers repeat, which helps when debugging.

```moonscript
math.randomseed 42
first = math.random!
math.randomseed 42
first == math.random!  -- true
```

The generator is not suitable for passwords or other secrets.

[lua-manual]: https://www.lua.org/manual/5.5/manual.html#3.4.1
