# Hints

## General

- Remember that a `for` or `while` loop at the end of a function returns `nil`, so place the result variable on the final line after the loop.

## 1. Calculate the total number of visiting birds

- Use `for count in *items` to iterate over every element of a sequence and add each count to an accumulator.

## 2. Calculate the number of visiting birds in a specific week

- For a 1-based `week`, the first day index is `(week - 1) * 7 + 1` and the last day index is `week * 7`.
- You can iterate directly over that subrange with `*items[start_day, stop_day]`, using `math.min` if the final week can be shorter than 7 days.

## 3. Fix a counting mistake

- Use a numeric `for` loop with a step of `2` (`for i = 1, #items, 2`) to visit only the odd-indexed slots `1, 3, 5, ...` and update `items[i] += 1`.
- Remember to place `items` on the final line to return the updated sequence.

## 4. Check if there was a day with no visiting birds

- Track a `found = false` variable, set it to `true` when a `0` is seen, and exit the loop immediately with `break`.

## 5. Count the number of busy days

- Iterate over the sequence and use `continue` with a postfix `if` to skip days with fewer than `5` birds before incrementing your counter.

## 6. Count days needed to reach a target

- Use a `while` loop that keeps advancing a day index as long as there are days left in `items` and the cumulative total is still below `target`.
- See the [MoonScript loops reference][moonscript-loops] and the [Lua 5.5 control structures manual][lua-while] for details.

[moonscript-loops]: https://moonscript.org/reference/#the-language/for-loop
[lua-while]: https://www.lua.org/manual/5.5/manual.html#3.3.4