# Hints

## General

- Use `error(msg, 0)` when you want to raise an exact error message without a `filename:line: ` prefix, and `assert` when unwrapping `nil, err` pairs.

## 1. Calculate with validation

- Check `type(operand1) != "number"` or `type(operand2) != "number"` and `operation == nil` with `error(..., 0)` before `switch operation`.
- In the `"/"` branch, guard against `operand2 == 0` with `error(..., 0)`, and use `else` in `switch` to raise `"unsupported operation"` with level `0`.
- See the [Lua `error` documentation][lua-error] for details.

## 2. Recover from failures with `pcall`

- `pcall` returns `ok, result_or_err` as multiple values; return `result_or_err` when `ok` is `true`, and `nil, result_or_err` otherwise.
- See the [Lua `pcall` documentation][lua-pcall] for details.

## 3. Unwrap safe results with `assert`

- Because `safe_calculate` returns either a number or `nil, err`, passing its call directly to `assert` returns the number on success and raises `err` on failure.
- See the [Lua `assert` documentation][lua-assert] for details.

[lua-assert]: https://www.lua.org/manual/5.5/manual.html#pdf-assert
[lua-error]: https://www.lua.org/manual/5.5/manual.html#pdf-error
[lua-pcall]: https://www.lua.org/manual/5.5/manual.html#pdf-pcall