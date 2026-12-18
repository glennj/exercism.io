# Hints

## General

- Keep `elseif` and `else` on the same line as the previous closing brace so Tcl does not end the `if` command early.
- Always brace `if` and `elseif` conditions (`if {$speed == 0}`), and never wrap subexpressions in `[expr {...}]` inside a condition.
- See the [Conditionals concept][conditionals] and the official Tcl 9.0 manual pages for [`if`][tcl-if], [`switch`][tcl-switch], and [`expr`][tcl-expr].

## 1. Calculate the production rate per hour

- Use `if` / `elseif` / `else` to select the success rate (`1.0`, `0.9`, `0.8`, or `0.77`) based on `$speed`, handling `0` as `0.0`.
- Combine the speed, the number of cars produced at speed `1`, and the success rate inside a braced `expr {...}`.

## 2. Calculate the number of working items produced per minute

- Reuse `productionRatePerHour`, then convert the hourly rate to a per-minute rate.
- See the [Numbers concept][numbers] for how to convert a number to an integer.

## 3. Classify the speed band

- Use `switch -- $speed { ... }` so negative values like `-1` are not parsed as `switch` options.
- Use `-` as the body for adjacent cases that share the same band (`1 -`, `2 -`, `3 -`, `4 { ... }`), and end with a `default` branch for `"invalid"`.

## 4. Check the shift quota status

- Use the `?:` ternary operator inside braced `expr {...}` to choose between `"quota met"` and `"below quota"`.
- Remember that string literals inside `expr` must be quoted.

## 5. Classify a diagnostic alert code

- Pass `-glob` and `--` to `switch` (`switch -glob -- $code { ... }`).
- Match prefixes with `*` (such as `OK_*`) and include a final `default` branch for `"unknown"`.

[conditionals]: https://exercism.org/tracks/tcl/concepts/conditionals
[numbers]: https://exercism.org/tracks/tcl/concepts/numbers
[tcl-if]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/if.html
[tcl-switch]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/switch.html
[tcl-expr]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/expr.html