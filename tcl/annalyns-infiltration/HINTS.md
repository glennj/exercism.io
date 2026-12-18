# Hints

## General

- Wrap every expression in braces (`expr {...}`) to avoid double substitution and allow bytecode compilation.
- Avoid comparing boolean variables with `==` (such as `$knightIsAwake == false` or `$knightIsAwake == 0`), which fails when inputs use different boolean words like `yes` or `true`; apply `!`, `&&`, and `||` directly.
- See the [Booleans concept][booleans-concept] and the official Tcl 9.0 manual pages for [`expr`][tcl-expr], [`string`][tcl-string], and [`mathfunc`][tcl-mathfunc].

## 1. Check if a fast attack can be made

- Use the logical NOT operator (`!`) inside `expr {...}` to invert `$knightIsAwake`.
- `!` automatically normalizes any valid Tcl boolean literal to `1` or `0`.

## 2. Check if the group can be spied upon

- Combine `$knightIsAwake`, `$archerIsAwake`, and `$prisonerIsAwake` inside `expr {...}` using the logical OR operator (`||`).

## 3. Check if the prisoner can be signaled

- Combine logical NOT (`!`) on `$archerIsAwake` with logical AND (`&&`) on `$prisonerIsAwake` inside `expr {...}`.

## 4. Check if the prisoner can be freed

- Express each rescue scenario (with the dog vs. without the dog) using `&&` and `!`, then join the two scenarios with `||`.
- Use parentheses `(...)` inside `expr {...}` if you want to make the grouping of each scenario explicit.

## 5. Validate a scout report

- Check each argument using `[string is boolean -strict ...]` so empty strings (`""`), invalid words, and general integers like `42` return `0`.
- Combine the four command substitutions inside `expr {...}` with `&&`.

[booleans-concept]: https://exercism.org/tracks/tcl/concepts/booleans
[tcl-expr]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/expr.html
[tcl-string]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/string.html
[tcl-mathfunc]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/mathfunc.html