# About

Conditionals in MoonScript compile to Lua `if` / `elseif` / `else` statements (see the [Lua 5.5 control structures reference][lua-control]).
Unlike Lua statements, MoonScript treats conditionals as **value-producing expressions** in assignments and function return positions.

## Relational operators

MoonScript supports `<`, `<=`, `>`, and `>=` alongside `==`, `!=`, and `~=` (covered in `booleans`):

- **Numbers** are compared by mathematical value regardless of integer or float representation (`2 == 2.0` and `2 < 2.5` are both `true`).
- **Strings** are compared lexicographically by byte order (`"apple" < "banana"` is `true`).
- Comparing incompatible types (such as a number and a string with `<`) raises a runtime error.

Unlike some languages, Lua and MoonScript do not support chained comparisons such as `1 <= x <= 4` (which would evaluate `(1 <= x) <= 4` and fail comparing a boolean to a number).
Write `1 <= x and x <= 4` instead.

## `if`, `elseif`, `else`, and `unless`

Every `if` / `elseif` / `else` block uses significant whitespace, and `unless` negates its condition (`unless cond` compiles to `if not (cond)`).
When a conditional appears as the last expression in a function or is assigned to a variable, MoonScript automatically propagates the result of each branch:

```moonscript
classify_temp = (celsius) ->
  if celsius <= 0
    "freezing"
  elseif celsius < 25
    "mild"
  else
    "warm"
```

If no branch matches and there is no `else` clause, a conditional expression evaluates to `nil`.

### Inline `then` and postfix modifiers

Use `then` for compact single-line conditionals, and postfix `if` or `unless` for single-statement guards:

```moonscript
parity = if 7 % 2 == 0 then "even" else "odd"

status = "ok"
has_error = true
status = "failed" if has_error
```

Postfix modifiers only apply to the single statement on that line and cannot have an `else` clause.

## Assignment inside conditions

MoonScript lets you assign a variable directly inside an `if` or `elseif` condition (`if val = expr`).
The expression is evaluated and assigned to `val`, and the branch runs if `val` is truthy (not `false` or `nil`):

```moonscript
lookup_bonus = (qualified) ->
  if qualified then 25 else nil

total = if bonus = lookup_bonus true
  100 + bonus
else
  100
```

In the generated Lua, `bonus` is wrapped in a `do ... end` block (Lua's explicit scope block, using `local` to declare block-scoped variables) so it is scoped strictly to that `if` / `else` expression and does not leak into the surrounding scope.
Even if a variable with the same name already exists in the surrounding scope, `if val = expr` creates a fresh local variable scoped only to that conditional:

```lua
local total
do
  local bonus = lookup_bonus(true)
  if bonus then
    total = 100 + bonus
  else
    total = 100
  end
end
```

## `switch` / `when` / `else`

`switch` evaluates a target expression once and tests it against each `when` clause in order using `==`:

```moonscript
tier_label = (tier) ->
  switch tier
    when 1 then "standard"
    when 2, 3
      "priority"
    else
      "custom"
```

Keep these rules in mind when using `switch`:

- **No fallthrough**: only the first matching `when` (or `else`) executes.
- **Exact `==` equality**: `when` clauses match discrete values, not inequalities or ranges.
- **Expression value**: like `if`, a `switch` evaluates to the chosen branch's value, or `nil` if nothing matches and `else` is omitted.

[lua-control]: https://www.lua.org/manual/5.5/manual.html#3.3.4
