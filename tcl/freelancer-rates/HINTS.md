# Hints

## General

- Always wrap `expr` arguments in braces (`expr {...}`) to prevent double substitution and allow bytecode compilation.
- See the [Numbers concept][numbers-concept] and the official Tcl 9.0 manual pages for [`expr`][expr-man], [`incr`][incr-man], and [`mathfunc`][mathfunc-man].

## 1. Calculate the daily rate

- Multiply `$hourlyRate` by `8.0` (rather than `8`) inside `expr {...}` so the result is always a floating-point number.

## 2. Calculate a discounted price

- Subtract `$discount` from `100.0` (or divide `$discount` by `100.0`) so Tcl uses floating-point division instead of integer division.

## 3. Calculate the monthly rate

- You can call `[dayRate $hourlyRate]` and `[applyDiscount ...]` inside `expr {...}` using command substitution.
- `ceil(...)` rounds up to a floating-point value (such as `9086.0`); wrap it in `int(...)` to return an integer (`9086`).

## 4. Calculate the number of workdays in a budget

- Start by finding the daily rate with `dayRate`.
- Then apply the discount to that daily rate with `applyDiscount`.
- Divide `$budget` by that discounted daily rate, then use `floor(...)` and `int(...)` to round down to a whole integer.

## 5. Adjust billable days

- Pass the variable name (`days`, without `$`) as the first argument to `incr`, and `$delta` as the second argument.
- `incr` returns the updated integer directly, so you can use it as the final command of the procedure.

[numbers-concept]: https://exercism.org/tracks/tcl/concepts/numbers
[expr-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/expr.html
[incr-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/incr.html
[mathfunc-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/mathfunc.html