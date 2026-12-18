# About

MoonScript inherits its boolean and truthiness semantics directly from [Lua 5.5][lua-manual].
The `boolean` type has two values: `true` and `false`.
Alongside booleans, Lua uses `nil` (of type `nil`) to represent the absence of a useful value, such as an uninitialized table field or an omitted function argument.

## Truthiness and falsiness

In MoonScript and Lua, **only `false` and `nil` are falsy**.
Every other value -- including `0`, `-0.0`, empty strings `""`, and empty tables `{}` -- is **truthy**.

If you come from Python, JavaScript, or C, this is an important difference: numeric `0` and empty string `""` do not behave as `false`.

```moonscript
-- All of these evaluate to true
not not 0      -- true
not not ""     -- true
not not {}     -- true

-- Only false and nil are falsy
not not false  -- false
not not nil    -- false
```

Applying `not` twice (`not not value`) is a common Lua and MoonScript idiom for converting any truthy or falsy value into a strict `boolean` (`true` or `false`).

## Logical operators

MoonScript provides three logical operators: `not`, `and`, and `or`.
Unlike C-style languages, `&&`, `||`, and unary `!` are not logical operators -- in MoonScript, a trailing `!` calls a zero-argument function.

### Short-circuiting and operand return values

Both `and` and `or` use short-circuit evaluation and return the deciding operand rather than coercing it to a `boolean`:

- `a and b` returns `a` if `a` is falsy (`false` or `nil`); otherwise it evaluates and returns `b`.
- `a or b` returns `a` if `a` is truthy; otherwise it evaluates and returns `b`.
- `not a` always returns a `boolean`: `true` when `a` is falsy, and `false` when `a` is truthy.

```moonscript
first = false and "skipped"   -- false
second = true and "chosen"    -- "chosen"
third = nil or "fallback"     -- "fallback"
fourth = 0 or 99              -- 0 (0 is truthy, so 99 is not evaluated)
```

Because `and` and `or` short-circuit, the right-hand expression is not evaluated when the left-hand side already determines the result.

### Precedence of logical operators

From highest to lowest, logical operators bind in this order:

1. `not` (unary)
2. `and`
3. `or`

`and` and `or` have lower precedence than comparison operators (`==`, `!=`, `~=`), so expressions like `a == 1 and b == 2` work without extra parentheses.
However, `not` has **higher** precedence than comparison operators, so `not a == 1` parses as `(not a) == 1` -- write `not (a == 1)` or `a != 1` instead.

```moonscript
a = false
b = true
c = true

-- Equivalent to: (not a) or (b and c)
result = not a or b and c     -- true
grouped = not (a or b) and c  -- false
```

## Equality and inequality

MoonScript supports `==` for equality and both `!=` and Lua's `~=` for inequality (`!=` compiles directly to `~=` in the generated Lua).
By convention, this track prefers `!=`, though both are valid MoonScript syntax.

Equality never performs implicit type conversion:

- Values of different types are never equal (`0 == false` is `false`, `nil == false` is `false`, `1 == "1"` is `false`).
- Numbers, booleans, strings, and `nil` are compared by value (`1 == 1.0` is `true` because both have type `number` and equal numeric value).
- Tables and functions are compared by reference: two distinct `{}` table literals are not `==` even if they contain identical entries.

```moonscript
1 == 1.0          -- true
1 != "1"          -- true
{} == {}          -- false (two distinct table instances)
```

## Default assignment with `or=`

MoonScript's `or=` operator updates a variable in place when its current value is falsy:

```moonscript
apply_default = (limit) ->
  limit or= 10
  limit

apply_default nil    -- 10
apply_default 25     -- 25
```

This compiles directly to a standard Lua `or` assignment:

```lua
local apply_default = function(limit)
  limit = limit or 10
  return limit
end
```

### Pitfall: `or=` overwrites `false`

Because `limit or= 10` evaluates `limit or 10`, it treats `false` the same as `nil` and overwrites `false` with `10`.
This works well for numeric, string, or table defaults, where `false` is not a valid input.
However, when a boolean parameter can legitimately be `false` (for example, an optional `enabled` flag that defaults to `true`), `enabled or= true` would make it impossible for a caller to pass `false`:

```moonscript
-- Bug: passing false is overwritten with true!
bad_default = (enabled) ->
  enabled or= true
  enabled

bad_default false   -- returns true instead of false!
```

When `false` must be preserved, test `enabled == nil` explicitly rather than using `or=`.

## Updating with `and=`

The `and=` operator is the counterpart of `or=`.
It replaces a variable's value only when the current value is truthy, so `false` and `nil` stay as they are.

```moonscript
ready = true
ready and= false   -- false

name = nil
name and= "Sam"    -- still nil
```

`ready and= check!` compiles to `ready = ready and check!`, so `check!` is not called when `ready` is already falsy.

[lua-manual]: https://www.lua.org/manual/5.5/manual.html#3.4.5
