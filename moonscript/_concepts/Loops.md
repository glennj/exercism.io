# About

MoonScript supports Lua's `while` and numeric `for` loops.
It also adds the `*` operator for sequence iteration, `continue` for skipping iterations, and expression-position loop accumulation.

## Numeric `for` loops

The numeric `for` loop has the form `for var = start, stop [, step]`.
All three expressions (`start`, `stop`, and `step`) are evaluated once before the loop begins, and `stop` is inclusive.
If `step` is omitted, it defaults to `1`.
Use a negative `step` to count downward.

```moonscript
evens = {}
for i = 2, 8, 2
  table.insert evens, i  -- {2, 4, 6, 8}

reverse = {}
for i = 3, 1, -1
  table.insert reverse, i  -- {3, 2, 1}
```

### Read-only loop control variables (Lua 5.5)

In Lua 5.5, the control variable of a numeric `for` loop is a read-only (`const`) local variable scoped to the loop body.
Attempting to assign to it inside the loop raises an error (`attempt to assign to const variable`).
If you need a mutable value based on the index, copy it into a separate local variable inside the loop.

## Sequence iteration with `*`

To iterate over the elements of a 1-based sequence, prefix the table expression with `*`:

```moonscript
items = {"alpha", "beta", "gamma", "delta"}

all_items = {}
for item in *items
  table.insert all_items, item    -- {"alpha", "beta", "gamma", "delta"}

middle = {}
for item in *items[2, 3]
  table.insert middle, item       -- {"beta", "gamma"}
```

MoonScript compiles `for item in *items` into an indexed numeric loop from `1` to `#items` (or `start` to `stop` when sliced).
By track convention, use `*` instead of Lua's `ipairs` iterator function for sequence iteration.
Because `#items` is used as the upper bound, `*` assumes `items` is a contiguous sequence with no `nil` holes.

## One-line loops

A `for` loop can follow a single statement on the same line, in the same way as a postfix `if`.

```moonscript
items = {"alpha", "beta"}

print item for item in *items
print i for i = 1, 3
```

## `while` loops

A `while` loop evaluates its condition before each iteration and runs its body while the condition is truthy (anything other than `false` or `nil`):

```moonscript
power = 1
while power < 100
  power *= 2  -- 128 after loop finishes
```

## `break` and `continue`

- `break` exits the innermost enclosing `for` or `while` loop immediately.
- `continue` skips the remainder of the current iteration and jumps to the next iteration of the innermost enclosing loop.

```moonscript
scores = {10, -5, 20, 999, 30}
valid_sum = 0

for score in *scores
  continue if score < 0
  break if score == 999
  valid_sum += score  -- 30
```

## Loops as statements vs. expressions

Unlike `if` and `switch`, a `for` or `while` loop on the last line of a function is treated as a standalone statement rather than an implicit return, so the function returns `nil`.
If you forget to put the accumulator variable on the final line after the loop, the function will return `nil` instead of the accumulated result:

```moonscript
-- Returns nil because the loop is the final statement:
broken_sum = (nums) ->
  total = 0
  for n in *nums
    total += n

-- Returns total:
working_sum = (nums) ->
  total = 0
  for n in *nums
    total += n
  total
```

However, when a `for` or `while` loop is placed in an **expression position** -- such as the right-hand side of `=` -- MoonScript compiles it to accumulate each iteration's final expression into a new sequence table:

```moonscript
doubled = for n in *{1, 2, 3}
  n * 2  -- {2, 4, 6}
```

In compiled Lua, that expression-form loop wraps a `do ... end` block that builds an internal `_accum_0` table and assigns it to `doubled`:

```lua
local doubled
do
  local _accum_0 = { }
  local _len_0 = 1
  local _list_0 = { 1, 2, 3 }
  for _index_0 = 1, #_list_0 do
    local n = _list_0[_index_0]
    _accum_0[_len_0] = n * 2
    _len_0 = _len_0 + 1
  end
  doubled = _accum_0
end
```

By track convention, prefer a list comprehension (`[n * 2 for n in *{1, 2, 3}]`, covered in a later concept) when building a new sequence from an existing one.
