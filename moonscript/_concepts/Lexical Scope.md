# About

Lua variables are global unless declared `local`, whereas MoonScript reverses this rule: every assignment is **local by default**.
Understanding how MoonScript resolves local bindings, upvalues, `local`, `using`, `do`, and `export` helps you avoid accidental state mutation and keep module internals clean.

## Local-by-default and the reassignment rule

When MoonScript compiles an assignment `x = expr`, it checks whether `x` is already in scope in the current block or any enclosing block:

- If `x` is **not** in scope, MoonScript emits `local x = expr`.
- If `x` **is** in scope (in the current block or an outer function/block), MoonScript emits a plain reassignment `x = expr`, updating the existing variable.

```moonscript
mode = "safe"

switch_mode = ->
  mode = "fast"  -- mutates outer `mode`

switch_mode!
-- `mode` is now "fast"
```

Because inner functions can read and write local variables from enclosing functions (called **upvalues** in Lua), an unintended name collision in a nested function silently mutates outer state.

## Explicit `local` declarations

MoonScript provides explicit `local` forms for cases where local-by-default is not enough.

### `local name` for shadowing and forward declaration

Use `local name` (or `local a, b`) to force a brand-new local variable in the current block, shadowing any outer variable of the same name.
Unlike Lua, MoonScript does not allow `local name = value` on one line; always declare first and assign separately.

```moonscript
label = "outer"

with_shadow = ->
  local label
  label = "inner"
  label

inner_val = with_shadow!  -- "inner"
-- `label` is still "outer"
```

Forward declaration is also useful when a variable is assigned inside a multi-statement `if`/`else` branch (where using `if`/`else` as a single expression is less convenient) and needed afterward:

```moonscript
local status
if true
  status = "ok"
else
  status = "error"
```

### `local *` and `local ^` for mutual recursion

When two functions call each other, the first function references the second before the second is assigned.
Without forward declaration, MoonScript would treat the second name inside the first function as a global lookup.
Placing `local *` at the top of the block forward-declares every name assigned in that block:

```moonscript
local *

ping = (n) ->
  return "done" if n <= 0
  pong n - 1

pong = (n) ->
  return "done" if n <= 0
  ping n - 1
```

In the compiled Lua, MoonScript emits `local ping, pong` before either function body, so both functions capture the local bindings.
Similarly, `local ^` forward-declares only names that begin with an uppercase letter (`PascalCase` or `SCREAMING_SNAKE_CASE`, such as mutually referencing classes), leaving lowercase assignments unaffected so you do not accidentally forward-declare local helper variables.

## Protecting outer variables with `using`

A `using` clause inside a function's parameter list restricts which outer variables the function is allowed to reassign:

- `(args using nil) ->` prevents the function from reassigning **any** outer variable.
- `(args using a, b) ->` allows reassigning only `a` and `b`; assigning any other outer name creates a fresh local inside the function.
- `using` still allows **reading** outer variables; it only controls whether `=` mutates the outer binding or creates a new local.

```moonscript
threshold = 50
calls = 0

check_value = (v using calls) ->
  calls += 1
  threshold = 100  -- creates a local `threshold`; outer `threshold` remains 50
  v >= threshold

above = check_value 75
-- `above` is false, `calls` is 1, `threshold` is still 50
```

You can write `(using nil) ->` for a zero-argument function that guards all outer bindings.

## Standalone `do` block expressions

A `do` block introduces a new lexical scope without a loop or conditional.
Variables created inside `do` stay local to that block, and the block evaluates to its final expression:

```moonscript
next_id = do
  counter = 0
  ->
    counter += 1
    counter

first = next_id!   -- 1
second = next_id!  -- 2
-- `counter` is out of scope here
```

Using `do` as an expression is a clean way to compute an intermediate value or encapsulate private state for a returned function without leaking helper bindings into the surrounding file.

## `export`, Lua 5.5 `global`, and module tables

MoonScript never creates a global variable from a plain `x = 1` assignment.
To bind a global variable deliberately, use `export`:

```moonscript
export APP_NAME = "ScopeGuard"
```

MoonScript also supports `export *` (export all names assigned in the current scope) and `export ^` (export all names starting with an uppercase letter).

In Lua 5.5, Lua itself introduced the `global` keyword for explicit global declarations.
In MoonScript, `export` remains the syntax for writing globals, while returning a module table (`{ :fn }`) is strongly preferred over globals so modules remain self-contained and predictable.
