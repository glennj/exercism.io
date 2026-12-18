# Hints

## General

- Always brace `for` and `while` condition expressions (`for {set i 0} {$i < $len} {incr i}` and `while {$days < $len}`), and do not wrap subexpressions inside conditions in `[expr {...}]`.
- Prefer `foreach` when visiting every element of a list in order, and `for` when working with specific index bounds or custom step sizes.
- Tcl loop commands return `""`, so initialize an accumulator variable before the loop and return it afterward.
- See the [Loops concept][loops], the [Lists concept][lists], and the official Tcl 9.0 manual pages for [`foreach`][tcl-foreach], [`for`][tcl-for], [`while`][tcl-while], [`break`][tcl-break], and [`continue`][tcl-continue].

## 1. Calculate the total number of visiting birds

- Use `foreach` to iterate over each daily count in `$birdsPerDay` (passing a variable name without `$` as the first argument).
- Add each day's count to a running total with `incr`.

## 2. Calculate the number of visiting birds in a specific week

- Compute the starting index for `$week` using `expr {($week - 1) * 7}` and the exclusive ending index as `7` days later.
- Use a `for` loop from the starting index to the ending index, indexing each element with `lindex`.

## 3. Fix a counting mistake

- Remember that `incr` accepts a step argument (`incr i 2`), which you can place directly in the `next` script of a `for` loop.
- Read the current element with `lindex`, add `1`, and update the local `birdsPerDay` variable at index `$i` with `lset`.

## 4. Find how many days it took to reach a target bird count

- Handle `$target <= 0` up front by returning `0`.
- Use a `while` loop that continues while there are still days left in `$birdsPerDay` and your cumulative total is still below `$target` (or exit early with `break` once `$total >= $target`).
- After the loop finishes, check whether `$total` reached `$target` to decide between returning the day count or `-1`.

## 5. Sum bird counts on busy days before a camera outage

- Iterate over `$birdsPerDay` with `foreach` to inspect each day's count.
- If the count is `-1`, exit the loop immediately with `break`.
- If the count is less than `5`, skip the rest of the iteration with `continue` before adding to your busy-day total.

[loops]: https://exercism.org/tracks/tcl/concepts/loops
[lists]: https://exercism.org/tracks/tcl/concepts/lists
[tcl-foreach]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/foreach.html
[tcl-for]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/for.html
[tcl-while]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/while.html
[tcl-break]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/break.html
[tcl-continue]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/continue.html