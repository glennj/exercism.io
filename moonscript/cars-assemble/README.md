# Cars, Assemble!

Welcome to Cars, Assemble! on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Conditionals

MoonScript conditionals are **expressions**, meaning they evaluate to a value rather than only controlling execution flow.
You can assign the result of a conditional to a variable or let it serve as a function's implicit return value.

### Relational operators

In addition to `==` and `!=` from `booleans`, MoonScript provides four relational operators for ordering numbers and comparing strings by byte order:

- `<` (less than) and `<=` (less than or equal)
- `>` (greater than) and `>=` (greater than or equal)

```moonscript
5 > 3         -- true
4 <= 4        -- true
10 < 2        -- false
```

### `if`, `elseif`, `else`, and `unless`

Use `if`, `elseif`, and `else` with indented bodies to branch on conditions (which follow MoonScript's truthiness rules: only `false` and `nil` are falsy).
Because `if` is an expression, the last expression evaluated in the chosen branch becomes the overall value:

```moonscript
success_rate = (speed) ->
  if speed == 0
    0.0
  elseif speed <= 4
    1.0
  elseif speed <= 8
    0.9
  else
    0.77
```

If no branch matches and there is no `else` clause, an `if` or `unless` expression evaluates to `nil`.

Use `unless` as a readable shorthand for `if not (...)`:

```moonscript
gate_status = (is_locked) ->
  unless is_locked
    "open"
  else
    "closed"
```

#### Inline `then` and postfix modifiers

For short single-line conditionals, place `then` after the condition:

```moonscript
label = if 10 > 5 then "high" else "low"
```

You can also attach `if` or `unless` at the end of a single expression or assignment as a **postfix modifier**:

```moonscript
alert = "none"
is_ready = false
alert = "check engine" unless is_ready
```

#### Assignment inside conditions

You can assign a variable directly inside an `if` or `elseif` condition (`if val = expr`) to bind a value and test its truthiness at once:

```moonscript
get_bonus = -> 15

bonus = if points = get_bonus!
  points * 2
else
  0
```

The assigned variable is scoped strictly to that conditional block.

### `switch` / `when` / `else`

When comparing a single expression against several discrete values, `switch` with `when` clauses is cleaner than chaining `elseif`.
Each `when` clause can list one or more comma-separated values, using either inline `then` or an indented body.
An optional `else` clause handles any remaining values:

```moonscript
speed_band = (speed) ->
  switch speed
    when 0 then "idle"
    when 1, 2, 3, 4
      "low"
    when 5, 6, 7, 8
      "medium"
    else
      "high"
```

Like `if`, `switch` is an expression and evaluates to the value of the matching branch (or `nil` if no `when` matches and no `else` is provided).

## Instructions

In this exercise you'll be writing code to analyze the production in a car factory.

## 1. Calculate the production rate per hour

The assembly line's speed can range from `0` (off) to `10` (maximum).

At its lowest speed (`1`), `221` cars are produced each hour.
The production increases linearly with the speed.
So with the speed set to `4`, it should produce `4 * 221 = 884` cars per hour.
However, higher speeds increase the likelihood that faulty cars are produced, which then have to be discarded.
The following table shows how speed influences the success rate:

- `0`: 0% success rate.
- `1` to `4`: 100% success rate.
- `5` to `8`: 90% success rate.
- `9` to `10`: 77% success rate.

Implement the `production_rate_per_hour` function that takes the assembly line's `speed` and returns the number of working cars produced per hour as a floating-point number:

```moonscript
production_rate_per_hour 6
-- => 1193.4
```

## 2. Calculate the number of working items produced per minute

Implement the `working_items_per_minute` function that takes the assembly line's `speed` and returns how many working cars are produced per minute as a whole number (rounded down):

```moonscript
working_items_per_minute 6
-- => 19
```

## 3. Classify the assembly line speed band

Implement the `speed_band` function that takes the assembly line's `speed` and returns its band name as a string:

- `0`: `"idle"`
- `1` to `4`: `"low"`
- `5` to `8`: `"medium"`
- `9` to `10`: `"high"`
- Any other speed: `"unknown"`

```moonscript
speed_band 0   -- => "idle"
speed_band 6   -- => "medium"
speed_band 12  -- => "unknown"
```

## Source

### Created by

- @glennj