# About

Every generic `for ... in` loop in MoonScript runs on Lua's three-value iterator protocol.
Understanding how the loop drives `(iter, state, control)` lets you use `next`, `pairs`, stateless iterators, and stateful generator functions effectively.

## How generic `for ... in` works

A generic `for` loop expects an expression list that evaluates to three values:

```moonscript
for var_1, var_2 in iter_fn, invariant_state, initial_control
  ...
```

At loop start, Lua evaluates the expression list once and stores `iter_fn`, `invariant_state`, and `control = initial_control`.
On each step:

1. Lua calls `var_1, var_2, ... = iter_fn(invariant_state, control)`.
2. If `var_1 == nil`, the loop terminates immediately.
3. Otherwise, `control` is updated to `var_1` and the loop body runs with `var_1, var_2, ...` bound as read-only loop variables (enforced in Lua 5.5).

Lua pads or truncates the expression list to three values.
A factory function can return all three values (`iter_fn, state, init`) or just a single function (`next_fn`), in which case `invariant_state` and `initial_control` default to `nil`.

## Built-in iterators: `next`, `pairs`, and `ipairs`

- `next(tbl [, key])`: Returns the next key and value after `key` in `tbl`.
  Calling `next(tbl, nil)` (or `next(tbl)`) returns the first key-value pair, or `nil` if the table is empty.
  Note that inserting new keys into `tbl` while iterating with `next` or `pairs` produces undefined behavior, and keys may be skipped or visited more than once.
  Updating existing keys or deleting the current key during iteration is safe.
- `pairs(tbl)`: Returns `next, tbl, nil`, visiting every key-value pair in `tbl`.
  If `tbl` has a `__pairs` metamethod (covered later in metatables), `pairs` delegates to it.
- `ipairs(tbl)`: Returns an iterator over `1, 2, ...` stopping at the first `nil` value.

By track convention, `*seq` (`for item in *seq`) is preferred over `ipairs(seq)` for sequences because `*seq` compiles to a direct numeric `for` loop (`for _index_0 = 1, #seq`) with no per-step function call.

## Stateless iterators

A **stateless iterator** keeps no mutable state inside a per-loop function.
Instead, the iterator function derives the next step solely from `(invariant_state, control)`:

```moonscript
step_iter = (config, current) ->
  next_val = if current == nil then config.start else current + config.step
  return nil if next_val > config.stop
  next_val

step_range = (start, stop, step = 1) ->
  step_iter, { :start, :stop, :step }, nil

nums = {}
for n in step_range 2, 10, 3
  table.insert nums, n
-- {2, 5, 8}
```

Stateless iterators reuse the single `step_iter` function across all loops rather than allocating a new function on every call.
Keep in mind that `control` is always the **first** return value of `iter_fn`: if you want the loop variables to be `index, value`, `iter_fn` must return `index, value` so `index` becomes the next `control` value.

## Stateful generator functions

A **stateful iterator** (generator) is a newly created inner function returned by a factory that references and updates local variables from the enclosing factory call:

```moonscript
filtered_values = (seq, min_val) ->
  index = 0
  ->
    while index < #seq
      index += 1
      val = seq[index]
      return val if val >= min_val
    nil

kept = {}
for v in filtered_values {3, 12, 7, 15}, 10
  table.insert kept, v
-- {12, 15}
```

Stateful generators are ideal when traversal requires tracking internal state that does not fit cleanly into a single control variable (such as skipping filtered elements, buffering, or multi-cursor traversal).
Because the generator ignores `(invariant_state, control)` and manages `index` itself, it does not need to return an index as its first value.

Note that a stateful generator cannot be restarted once exhausted; call the factory again to obtain a fresh iterator.
