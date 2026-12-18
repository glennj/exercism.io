# Calculator Conundrum

Welcome to Calculator Conundrum on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Error Handling

MoonScript and Lua do not use `try`/`catch` exception blocks.
Instead, errors are raised with `error` or `assert`, caught in protected mode with `pcall`, or returned as `nil, err` multiple-return pairs.

### Raising errors with `error` and `assert`

- `error(message [, level])` halts normal execution and raises `message` as an error.
  When `message` is a string, Lua prepends a `filename:line: ` prefix.
  The optional `level` controls which call site is blamed: `1` (default) for the current function, `2` for its caller, or `0` to omit the prefix.
- `assert(value [, message])` raises an error if `value` is falsy (`false` or `nil`), and otherwise returns all of its arguments unchanged.

```moonscript
divide = (a, b) ->
  assert b != 0, "division by zero"
  a / b

-- On success, assert returns its arguments, so single assignment keeps the first value:
port = 8080
valid_port = assert port, "missing port"  -- 8080

safe_positive = (n) ->
  error "number must be positive" if n <= 0
  n
```

### Catching errors with `pcall`

`pcall(fn, ...)` ("protected call") calls `fn` with any extra arguments and catches any raised error instead of crashing.
It returns multiple values:

- On success: `true`, followed by all return values of `fn`.
- On failure: `false`, followed by the error value.

```moonscript
divide = (a, b) ->
  assert b != 0, "division by zero"
  a / b

ok, result_or_err = pcall divide, 10, 2  -- true, 5.0
ok2, err = pcall divide, 10, 0           -- false, "...: division by zero" (with filename:line: prefix)
```

### Returning `nil, err`

For expected, recoverable failures (such as invalid user input), a common Lua and MoonScript idiom is to return `nil, "reason"` instead of raising an error:

```moonscript
parse_positive = (n) ->
  return nil, "must be positive" if n <= 0
  n

val, err = parse_positive -3  -- nil, "must be positive"
```

## Instructions

In this exercise, you are building error-safe arithmetic helpers for a simple calculator.
Your calculator must validate inputs, raise exact error messages for invalid operations, and support recovering from failures with `pcall`.

## 1. Calculate with validation

Define `calculate(operand1, operand2, operation)` that supports `"+"`, `"-"`, `"*"`, and `"/"` and raises the following exact error messages in order (using `error(msg, 0)` so no `filename:line: ` prefix is added) when validation fails:

- `"operands must be numbers"` if either `operand1` or `operand2` is not a number (Lua's `type(val)` returns the type name as a string, so check `type(val) != "number"`),
- `"operation cannot be nil"` if `operation` is `nil`,
- `"division by zero"` if `operation` is `"/"` and `operand2` is `0`,
- `"unsupported operation"` for any other value of `operation`.

```moonscript
calculator_conundrum.calculate 16, 3, "+"
-- => 19

calculator_conundrum.calculate 16, 0, "/"
-- raises "division by zero"
```

## 2. Recover from failures with `pcall`

Define `safe_calculate(operand1, operand2, operation)` that calls `calculate` in protected mode using `pcall`.
On success, return the numeric result; on failure, return `nil, err` where `err` is the error message caught by `pcall`.

```moonscript
calculator_conundrum.safe_calculate 10, 2, "/"
-- => 5.0

calculator_conundrum.safe_calculate 10, 0, "/"
-- => nil, "division by zero"
```

## 3. Unwrap safe results with `assert`

Define `require_valid_result(operand1, operand2, operation)` that calls `safe_calculate` and uses `assert` to return the numeric result on success or raise the error message on failure.

```moonscript
calculator_conundrum.require_valid_result 6, 7, "*"
-- => 42

calculator_conundrum.require_valid_result 10, 0, "/"
-- raises "division by zero"
```

## Source

### Created by

- @glennj