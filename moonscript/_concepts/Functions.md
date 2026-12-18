# About

MoonScript functions compile directly to Lua functions.
They inherit Lua's multiple return values and variadic `...` mechanism, while adding default parameter syntax and implicit returns.

## Defining and calling functions

As a reminder, a function literal is written with `->` and bound to a variable with `=`.
Parameters go in parentheses before `->`, while zero-argument functions omit the empty parentheses (`-> expr`).
The final expression in a function body is returned implicitly.
Call a function with arguments as `fn a, b` or `fn(a, b)`, and call a zero-argument function with `!` (`fn!`) or empty parentheses (`fn()`):

```moonscript
default_port = -> 8080
multiply = (a, b) -> a * b

port = default_port!  -- 8080 (writing `default_port` alone references the function)
area = multiply 6, 7  -- 42
```

## Default parameter values

MoonScript checks each parameter with `if param == nil then param = default_expr end` at the start of the compiled Lua function body.
Because the check tests strictly for `nil`:

- Passing `false`, `0`, or `""` does **not** trigger the default.
- Defaults are evaluated left-to-right on every call, so a default expression can reference earlier parameters or call helper functions.

```moonscript
scaled_box = (width, height = width, scale = 1) ->
  width * height * scale

area = scaled_box 5        -- 25
volume = scaled_box 5, 2, 3 -- 30

preserve_false = (enabled = true) -> enabled
kept = preserve_false false -- false (default not applied)
```

## Multiple return values

Lua functions can return zero, one, or many values at once.
In MoonScript, comma-separated expressions on the final line of a function (or after `return`) are returned as multiple values:

```moonscript
min_max = (a, b) ->
  if a <= b
    a, b
  else
    b, a

low, high = min_max 9, 4  -- 4, 9
```

Lua adjusts multiple return values depending on context:

- **Last expression in a list** (such as `x, y = min_max 9, 4`, `{min_max 9, 4}`, or `fn(min_max 9, 4)`): all returned values are kept.
- **Not the last expression** (such as `x, y, z = min_max(9, 4), 100` or `(min_max 9, 4)` wrapped in parentheses): only the first return value is kept, and the rest are discarded.
- **Too few values**: any extra target variables receive `nil`.

```moonscript
min_max = (a, b) -> if a <= b then a, b else b, a

-- Parentheses force adjustment to a single value:
first_only = (min_max 9, 4)  -- 4

-- Not the last expression in a table literal or assignment:
pair_and_tag = {min_max(9, 4), "done"}  -- {4, "done"}
x, y, z = min_max(9, 4), 100            -- 4, 100, nil

-- Too few returned values:
a, b, c = min_max 9, 4                  -- 4, 9, nil
```

## Variadic functions (`...`)

A parameter list ending in `...` makes a function variadic.
Fixed parameters may precede `...` (for example, `(prefix, ...)`), and `...` receives all remaining arguments.

### `select`, `{...}`, `table.pack`, and `table.unpack`

- `select("#", ...)` returns the exact count of variadic arguments, including trailing or embedded `nil`s.
- `select(n, ...)` returns all arguments from position `n` onward (`n` is 1-based).
- `{...}` builds a sequence table from the arguments, which works cleanly when there are no `nil` holes.
- `table.pack(...)` builds a table containing all arguments at 1-based indices plus a `.n` field equal to `select("#", ...)`, preserving `nil` holes safely.
- `table.unpack(list [, i [, j]])` converts a sequence back into multiple return values from index `i` (default `1`) to `j` (default `#list`).

```moonscript
describe_args = (...) ->
  total = select "#", ...
  second_onward = {select 2, ...}
  total, second_onward

count, rest = describe_args "a", "b", "c"  -- 3, {"b", "c"}

packed = table.pack "x", nil, "z"
packed_len = packed.n                      -- 3
a, b, c = table.unpack packed, 1, packed.n -- "x", nil, "z"
```

## Splitting arguments over several lines

A long argument list can continue on the next line.
End the line with a comma, and indent the following lines further than the line that starts the call.
All the continuation lines must have the same indentation.

```moonscript
total = (a, b, c, d) -> a + b + c + d

sum = total 1, 2,
  3, 4            -- 10
```

## Explicit `return` and bare `return`

MoonScript implicitly returns the last expression in a function, but explicit `return` is supported for early exits:

```moonscript
classify = (n) ->
  return "negative" if n < 0
  return "zero" if n == 0
  "positive"
```

A bare `return` with no values exits the function immediately and returns nothing (zero values), suppressing any implicit return of earlier expressions.
Note that `return` must appear at the end of a block; placing statements after an unconditional `return` in the same block is a Lua syntax error.
