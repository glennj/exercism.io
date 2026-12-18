# Hints

## General

- Review the [try manual page][try] and [throw manual page][throw] for full syntax details.
- Every `trap` and `on` clause in `try` requires a variable list (use `{}` when you do not need the message variable).

## 1. Perform basic calculations and raise structured errors

- Use `switch -- $operation` to dispatch between `"+"`, `"*"`, `"/"`, `""`, and a `default` branch.
- Use `throw {CALCULATOR EMPTY_OPERATION} "..."` or `return -code error -errorcode ...` to signal structured errors.
- Integer division in `expr {$operand1 / $operand2}` automatically raises `{ARITH DIVZERO}` when `$operand2` is `0`.

## 2. Format and handle calculation errors

- Wrap the call to `simpleOperation` in `try { ... }`.
- Chain `trap` clauses for each specific `-errorcode`, followed by an `on error` fallback clause to catch any other error.
- Format the success string after the `try` block (or inside an `on ok {result}` clause).

## 3. Run a calculation with guaranteed audit logging

- Call `simpleOperation` inside `try` and invoke `$auditProc` in a `finally` block so it always runs.
- Do not add `trap` or `on error` clauses here so that errors still propagate after `finally` runs.

[try]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/try.html
[throw]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/throw.html