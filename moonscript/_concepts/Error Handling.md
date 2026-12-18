# About

Lua and MoonScript handle errors through two complementary mechanisms: raising and catching runtime errors (`error`, `assert`, `pcall`, `xpcall`), and returning `nil, err` pairs for expected failures.

## `error(message [, level])`

`error` terminates the current execution path and unwinds the call stack until it reaches a protected call (`pcall` or `xpcall`) or exits the program.
When `message` is a string, Lua prepends the source location (`filename:line: `) according to `level`:

- `level = 1` (default): blames the function that called `error`.
- `level = 2`: blames the caller of the function that called `error` -- useful in helper functions that validate arguments passed by a caller.
- `level = 0`: omits the source location prefix entirely.

```moonscript
require_positive = (n) ->
  error "expected a positive number", 2 if n <= 0
  n
```

Note that `message` does not have to be a string; Lua allows any value (such as a table or number) to be passed to `error` and caught by `pcall`.

## `assert(value [, message])`

`assert` checks whether `value` is truthy (anything other than `false` or `nil`).
If `value` is falsy, `assert` raises `message` (defaulting to `"assertion failed!"`).
If `value` is truthy, `assert` returns all of its arguments unchanged:

```moonscript
check_nonzero = (n) ->
  assert n != 0, "divisor cannot be zero"
  n

-- assert also pairs cleanly with functions that return (value, err):
lookup = (flag) ->
  return nil, "not found" if not flag
  "ok"

value = assert lookup(true)   -- "ok"
-- lookup(false) returns nil, "not found", which assert receives as (value, message):
-- assert lookup(false)       -- raises "...: not found"
```

Be careful when using `assert` on a boolean value where `false` is a valid result rather than an error, because `assert(false, "msg")` will raise an error.

## Protected calls: `pcall` and `xpcall`

`pcall(fn, ...)` invokes `fn(...)` in protected mode and catches any raised error (whether from `error`, `assert`, or a Lua runtime error) instead of propagating it outward.
It returns a boolean status followed by either `fn`'s return values or the error object:

```moonscript
risky = (x) ->
  error "invalid input" if x < 0
  x * 2

ok, value_or_err = pcall risky, 5    -- true, 10
ok2, err = pcall risky, -1           -- false, "...: invalid input"
```

### `xpcall` and `debug.traceback`

When `pcall` catches an error, the call stack has already unwound, so the stack trace of where the error originated is lost.
`xpcall(fn, msgh, ...)` works like `pcall`, returning `true` followed by `fn`'s return values on success.
On failure, it calls the message handler `msgh` with the error value *before* the stack unwinds, then returns `false` followed by whatever `msgh` returns.
Passing Lua's built-in `debug.traceback` as `msgh` captures the error message together with a full stack traceback:

```moonscript
fail = -> error "something broke"

ok, trace = xpcall fail, debug.traceback
-- ok is false; trace includes the error message and stack traceback
```

## Raising errors vs. returning `nil, err`

- **Use `nil, err`** for expected, recoverable conditions (missing entries, invalid input, failed I/O) so callers can inspect `val, err = op!` with `if` without needing `pcall`.
- **Use `error` or `assert`** for broken invariants, unsupported operations, or contract violations where continuing execution would be invalid.

```moonscript
safe_divide = (a, b) ->
  return nil, "cannot divide by zero" if b == 0
  a / b

quotient, err = safe_divide 10, 0  -- nil, "cannot divide by zero"
```

As shown with `lookup` under `assert` above, a caller that wants to treat a `nil, err` failure as fatal can wrap the call in `assert`.
