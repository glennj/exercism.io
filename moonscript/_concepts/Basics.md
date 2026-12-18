# About

[MoonScript][moonscript-ref] is a dynamic, whitespace-sensitive language that compiles directly into standard [Lua][lua-manual].
This track uses MoonScript 0.8.0 targeting Lua 5.5.
You write concise, expression-oriented MoonScript, and the compiler translates it into clean Lua source code that runs on the Lua virtual machine.

## Significant whitespace and comments

MoonScript uses **significant whitespace**: instead of delimiting code blocks with `{` and `}` braces or `do` and `end` keywords, it uses line breaks and consistent indentation.
The compiler accepts spaces or tabs of any width as long as indentation stays consistent; by convention, this track uses 2 spaces per indentation level and avoids tabs.

Comments begin with `--` and run until the end of the line:

```moonscript
-- Full-line comment
unit_price = 25 -- Trailing comment
```

Unlike raw Lua, MoonScript only supports `--` single-line comments.
Lua's multi-line `--[[ ... ]]` block comment syntax is not valid in MoonScript; place `--` at the start of each line for multi-line explanations.

## Variables and local-by-default assignment

Variables are dynamically typed and created on first assignment with `=`.
In MoonScript, newly assigned variables are **local by default** to the file or indented block where they first appear.
Assigning to a name that already exists in the current scope updates that variable rather than declaring a new one.

You can also assign multiple variables simultaneously by separating names and values with commas.
All expressions on the right-hand side are evaluated before their values are assigned to the names on the left:

```moonscript
width, height = 640, 480
width, height = height, width -- swaps width and height
```

On this track, bindings follow two naming conventions:

- `snake_case` for variables and functions (`grid_width`, `total_cost`).
- `SCREAMING_SNAKE_CASE` for module-level constants (`MAX_RETRIES`, `BASE_FEE`).

Neither MoonScript nor Lua makes `SCREAMING_SNAKE_CASE` variables immutable by default; the uppercase name communicates to readers that the binding should not be reassigned.

Seeing the compiled Lua clarifies how local-by-default scoping works under the hood.
This MoonScript snippet:

```moonscript
TAX_FEE = 5
subtotal = 40
subtotal = subtotal + TAX_FEE
```

compiles to the following Lua:

```lua
local TAX_FEE = 5
local subtotal = 40
subtotal = subtotal + TAX_FEE
```

In raw Lua, omitting the `local` keyword on a first assignment silently creates a global variable, whereas MoonScript emits `local` automatically.

## Basic arithmetic

MoonScript provides the familiar arithmetic operators for addition (`+`), subtraction (`-`), unary negation (`-x`), and multiplication (`*`):

```moonscript
offset = -10
area = 12 * 8          -- 96
net = area + offset    -- 86
delta = 100 - 3 * 15   -- 55
grouped = (100 - 3) * 15 -- 1455
```

Operator precedence follows standard algebraic rules:

1. Unary negation (`-x`) binds tightest.
2. Multiplication (`*`) is evaluated before addition and subtraction.
3. Addition (`+`) and subtraction (`-`) have equal precedence and evaluate left to right.
4. Parentheses `(...)` override default precedence.

Division (`/` and `//`), modulo (`%`), exponentiation (`^`), Lua 5.5 integers versus floats, and compound update operators (`+=`, `-=`, `*=`) are covered in the `numbers` concept.

## Function literals and implicit returns

Functions in MoonScript are first-class values, meaning they can be stored in variables and tables just like numbers.
You write a function literal with the thin arrow `->`.
Parameters are enclosed in parentheses before `->`.
When a function takes no arguments, the empty `()` parameter list is optional (both `() -> 100` and `-> 100` are valid MoonScript) and omitted by convention on this track:

```moonscript
-- Idiomatic zero-argument function
default_zoom = -> 100

-- Single-line function with parameters
perimeter = (width, height) -> 2 * (width + height)

-- Multi-line function with an indented body
padded_area = (width, height, padding) ->
  outer_width = width + padding * 2
  outer_height = height + padding * 2
  outer_width * outer_height
```

A MoonScript function **implicitly returns** the result of the last expression evaluated in its body without requiring an explicit `return` keyword.

### Pitfall: ending a function with an assignment

Variable assignment (`=`) in MoonScript is a statement, not a returned expression.
If the final line of a function is an assignment, the function returns nothing.
If a caller uses the result, it receives `nil`, which represents the absence of a value in MoonScript and Lua:

```moonscript
-- Bug: assignment on the last line does not return a value
broken_double = (n) ->
  doubled = n * 2

-- Fix: make the final line an expression
working_double = (n) ->
  doubled = n * 2
  doubled
```

In compiled Lua, `broken_double` has no `return` statement at all, whereas `working_double` ends with `return doubled`:

```lua
local broken_double
broken_double = function(n)
  local doubled = n * 2
end
local working_double
working_double = function(n)
  local doubled = n * 2
  return doubled
end
```

When an intermediate variable is unnecessary, returning the expression directly (`(n) -> n * 2`) is even simpler.

## Calling functions

MoonScript gives you concise ways to invoke functions depending on how many arguments they take:

- **Zero arguments**: Append `!` directly to the function name (`default_zoom!`) or use empty parentheses (`default_zoom()`).
  Both forms compile to the same Lua call, and this track prefers `!` by convention.
  Writing `default_zoom` by itself without `!` or `()` refers to the function value rather than calling it.
- **One or more arguments**: Either attach parentheses directly to the function name (`perimeter(10, 5)`) or omit the parentheses and separate the function name from its comma-separated arguments with a space (`perimeter 10, 5`).

```moonscript
zoom = default_zoom!        -- 100
p1 = perimeter 10, 5        -- 30
p2 = perimeter(10, 5)       -- 30
total = padded_area 10, 5, 2 -- 126
```

### Pitfalls with parenthesis-free calls

Some whitespace and precedence rules are worth keeping in mind when omitting call parentheses:

1. **Parenthesis-free calls swallow trailing arithmetic**: In `double 3 + 4`, everything after the space is parsed as the argument list, compiling to `double(3 + 4)` rather than `double(3) + 4`.
   When using a function call inside an arithmetic expression, either write `double(3)` with argument parentheses or group the call as `(double 3)`:

   ```moonscript
   double = (n) -> n * 2

   inside_arg = double 3 + 4     -- 14, parsed as double(3 + 4)
   with_parens = double(3) + 4   -- 10, parsed as (double(3)) + 4
   grouped_call = (double 3) + 4 -- 10, parsed as (double 3) + 4
   ```

   By contrast, `!` binds tightly to the function name, so `default_zoom! + 25` calls `default_zoom()` first and evaluates to `125`.

2. **No space before call parentheses**: Attach `(` directly to the function name (`perimeter(10, 5)` or `default_zoom()`).
   Putting a space before `(` starts a parenthesis-free call whose argument is a parenthesized expression, so `perimeter (10, 5)` and `default_zoom ()` both fail to compile.

3. **A minus sign touching only the next word is negation**: `x - y` and `x-y` subtract, but `x -y` calls `x` with the argument `-y`.

4. **A string without a space is the whole argument**: `shout"a" .. "b"` calls `shout("a")` and then appends `"b"`, while `shout "a" .. "b"` passes `"ab"` to `shout`.
   The form without a space comes from Lua, where a call with a single string literal can omit the parentheses: `func"arg"` is the same as `func("arg")`.

   ```moonscript
   shout = (s) -> s\upper!

   first_only = shout"a" .. "b"   -- "Ab"
   whole = shout "a" .. "b"       -- "AB"
   ```

## Returning a module table

Every `.moon` file compiles into a Lua module whose final expression becomes the module's return value when another file loads it.
A module can return any expression (such as a table, a class, or a single function); on this track, modules that expose multiple functions or constants return a **table** literal (`{ ... }`), which stores named entries as `name: value` pairs.

There are two idiomatic module layout styles in MoonScript.

### Style 1: local bindings with `:name` shorthand

Define constants and functions as local variables first, then return a table listing each exported binding prefixed with `:`:

```moonscript
UNIT_SIZE = 16

snap_size = -> UNIT_SIZE

span_pixels = (units) -> units * snap_size!

offset_pixels = (units, margin) ->
  span_pixels(units) + margin

{ :UNIT_SIZE, :snap_size, :span_pixels, :offset_pixels }
```

Inside a table literal, `:snap_size` is shorthand (often called variable punning) for `snap_size: snap_size`, and `:UNIT_SIZE` expands to `UNIT_SIZE: UNIT_SIZE`.
The leading `:` is required -- unlike JavaScript's `{ snap_size }` object shorthand, writing `{ snap_size }` without `:` stores the value by numeric position rather than under the field name `snap_size`.
Because each binding is a local variable in the file, sibling functions can reference constants and call one another directly by name (such as `span_pixels` calling `snap_size!`).

### Style 2: inline `name: value` table literal

When exported entries are independent of one another, you can define them directly inside the returned table literal using `name: value` pairs.
Commas are optional when table entries are placed on separate lines:

```moonscript
{
  UNIT_SIZE: 16
  snap_size: -> 16
  double_units: (units) -> units * 2
  padded_span: (span, margin) ->
    total_margin = margin * 2
    span + total_margin
}
```

Note that entries defined inline inside `{ ... }` are table fields rather than local variables, so they cannot refer to sibling entries by bare name.
Also remember that assignment does not return a value.
If you assign your module table to a variable (`layout = { ... }`), place `layout` on its own final line so the file returns the table.

### Loading a module

Another file (such as a test suite) loads a `.moon` module with Lua's built-in `require` function, passing the filename (without `.moon`) as a quoted string.
It can then access exported entries on the returned table using dot notation:

```moonscript
-- Assuming layout.moon exports UNIT_SIZE, snap_size, and span_pixels
layout = require 'layout'

base = layout.UNIT_SIZE
unit = layout.snap_size!
width = layout.span_pixels 5
```

[moonscript-ref]: https://moonscript.org/reference/
[lua-manual]: https://www.lua.org/manual/5.5/manual.html
