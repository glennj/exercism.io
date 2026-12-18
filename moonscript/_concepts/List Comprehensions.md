# About

MoonScript **list comprehensions** (`[...]`) provide a declarative syntax for building 1-based sequence tables from loops and filters.

## Syntax and forms

Every list comprehension evaluates an output expression for each iteration of one or more `for` clauses and collects the results into a fresh sequence:

- **Sequence iteration**: `[expr for item in *seq]` (including sliced ranges such as `*seq[2, 4]`).
- **Numeric range**: `[expr for i = start, stop]` or `[expr for i = start, stop, step]` (inclusive of `stop`, defaulting `step` to `1`).
- **Filtering**: `[expr for item in *seq when condition]` skips iterations where `condition` is `false` or `nil`.

```moonscript
scores = {12, 5, 18, 9, 25}

boosted = [s + 10 for s in *scores]                  -- {22, 15, 28, 19, 35}
high = [s for s in *scores when s >= 10]             -- {12, 18, 25}
countdown = [i for i = 5, 1, -1]                     -- {5, 4, 3, 2, 1}
```

The square brackets are what make it a comprehension.
Without them, a `for` clause after a statement is a one-line loop, which does not build a table.

```moonscript
print s for s in *scores             -- a loop: prints each score
doubled = [s * 2 for s in *scores]   -- a comprehension: builds a table
```

## Multi-`for` comprehensions and `when` placement

You can chain any number of `for` clauses inside a single `[...]`.
Clauses execute left-to-right from outermost loop to innermost loop, and any `for` clause can carry its own `when` guard:

```moonscript
grid = [{r, c} for r = 1, 3 when r != 2 for c = 1, 2]
-- {{1, 1}, {1, 2}, {3, 1}, {3, 2}}
```

Multi-`for` comprehensions are especially handy for flattening a sequence of sequences (`[item for inner in *outer for item in *inner]`) or building all combinations from multiple sequences.

## How comprehensions compile to Lua

MoonScript compiles a list comprehension into a local `_accum_0` table and a `_len_0` counter inside a Lua `do ... end` scope block, avoiding `table.insert` overhead on every iteration:

```lua
-- doubled = [n * 2 for n in *nums]
local doubled
do
  local _accum_0 = { }
  local _len_0 = 1
  for _index_0 = 1, #nums do
    local n = nums[_index_0]
    _accum_0[_len_0] = n * 2
    _len_0 = _len_0 + 1
  end
  doubled = _accum_0
end
```

If the output expression evaluates to `nil` for an iteration without a `when` guard skipping it, `_len_0` still increments and creates a `nil` hole in the sequence.
Always use `when` to filter out unwanted items rather than returning `nil`.

## Track style convention

By track convention, prefer list comprehensions over imperative `for` loops that call `table.insert` on an empty `{}` whenever the transformation or filter fits cleanly in a comprehension.
Reserve multi-line `for` loops for complex stateful logic where a comprehension would be harder to read.

```moonscript
-- Avoid an imperative accumulation loop when a comprehension fits:
evens = {}
for n in *{1, 2, 3, 4}
  if n % 2 == 0
    table.insert evens, n * 2

-- Preferred:
evens = [n * 2 for n in *{1, 2, 3, 4} when n % 2 == 0]
```
