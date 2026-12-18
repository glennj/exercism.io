# Hints

## General

- Review the `numbers` concept introduction for arithmetic operators, float division (`/`), compound updates (`-=`), and `math` functions.
- Export all four functions in the module table returned at the bottom of `freelancer_rates.moon`.
- See the [MoonScript Language Reference][moonscript-ref] and the [Lua 5.5 math library reference][lua-math] for details on numeric operations and rounding.

## 1. Calculate the daily rate given an hourly rate

- Multiply the `hourly_rate` parameter by `8` (you can store `8` in a module constant such as `HOURS_PER_DAY`).

## 2. Calculate a discounted price

- Convert the percentage discount to a fraction using float division (`/`) by `100`.
- You can subtract the discount amount from the original price using `-=` or multiply by `(1 - discount / 100)`.

## 3. Calculate the monthly rate, given an hourly rate and a discount

- Multiply the daily rate by `22` (the number of billable days in a month), then apply the discount using `apply_discount`.
- Use `math.ceil` to round the result up to the nearest whole number.

## 4. Calculate the number of workdays given a budget, hourly rate, and discount

- Compute the discounted daily rate first using `daily_rate` and `apply_discount`.
- Divide `budget` by the discounted daily rate using float division (`/`), then use `math.floor` to round down to the nearest whole number.

[moonscript-ref]: https://moonscript.org/reference/
[lua-math]: https://www.lua.org/manual/5.5/manual.html#6.7