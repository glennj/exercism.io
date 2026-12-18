# Hints

## General

- Review the `conditionals` concept introduction for `if` / `elseif` / `else`, relational operators (`<=`, `>=`), and `switch` / `when` / `else`.
- Export all three functions in the module table returned at the bottom of `cars_assemble.moon`.
- See the [MoonScript Language Reference][moonscript-ref] and the [Lua 5.5 control structures reference][lua-control] for details on conditionals.

## 1. Calculate the production rate per hour

- Use an `if` / `elseif` / `else` expression to determine the success rate (`0.0`, `1.0`, `0.9`, or `0.77`) for the given speed.
- Multiply the speed, `221` cars per hour, and the success rate.

## 2. Calculate the number of working items produced per minute

- Reuse `production_rate_per_hour` and divide by `60` minutes per hour using float division (`/`).
- Use `math.floor` (from `numbers`) to round the result down to a whole number.

## 3. Classify the assembly line speed band

- Use `switch` with multi-value `when` clauses (for example, `when 1, 2, 3, 4`) and an `else` clause for any other speed.

[moonscript-ref]: https://moonscript.org/reference/
[lua-control]: https://www.lua.org/manual/5.5/manual.html#3.3.4