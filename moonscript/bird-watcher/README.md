# Bird Watcher

Welcome to Bird Watcher on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Loops

MoonScript provides `for` and `while` loops for repeating work over numeric ranges, sequences, or dynamic conditions.

### Numeric `for` loops

A numeric `for` loop counts from `start` through `stop` (inclusive) with an optional `step` (defaulting to `1`):

```moonscript
sum = 0
for i = 1, 5
  sum += i
-- sum is 15

countdown = {}
for i = 6, 2, -2
  table.insert countdown, i
-- countdown is {6, 4, 2}
```

In Lua 5.5, the loop variable (`i`) is read-only inside the loop body -- do not reassign it.

### Iterating sequences with `*`

To iterate over every element of a sequence in order without managing an index, use `for item in *items`.
You can also combine `*` with MoonScript's inclusive slice bounds (`*items[start, stop]`, `*items[, stop]`, or `*items[start, ]`) to loop over a subrange:

```moonscript
languages = {"Lua", "Gleam", "Elixir", "MoonScript"}

copy = {}
for lang in *languages
  table.insert copy, lang
-- copy is {"Lua", "Gleam", "Elixir", "MoonScript"}

middle = {}
for lang in *languages[2, 3]
  table.insert middle, lang
-- middle is {"Gleam", "Elixir"}
```

By track convention, use `*` instead of Lua's `ipairs` iterator function (covered in a later concept) when iterating sequences.

### `while` loops

A `while` loop repeats its body as long as its condition is truthy:

```moonscript
remaining = 3
steps = 0
while remaining > 0
  remaining -= 1
  steps += 1
```

### `break` and `continue`

Use `break` to exit the innermost loop immediately, and `continue` to skip the rest of the current iteration and move to the next one:

```moonscript
values = {3, -1, 4, 0, 5}
positive_sum = 0

for v in *values
  continue if v < 0
  break if v == 0
  positive_sum += v
-- positive_sum is 7 (3 + 4)
```

### Returning a value after a loop

Unlike `if` and `switch`, a `for` or `while` loop at the end of a function does not implicitly return a value -- the function returns `nil` instead.
When accumulating a result inside a loop, place the result expression on the line after the loop:

```moonscript
total = (counts) ->
  sum = 0
  for count in *counts
    sum += count
  sum
```

## Instructions

You are an avid bird watcher who keeps track of how many birds visit your garden each day.
You have a 1-based sequence of daily bird counts and want to write helpers to analyze and fix your log.

## 1. Calculate the total number of visiting birds

Define `total_birds(birds_per_day)` that returns the total number of birds recorded in `birds_per_day`.

```moonscript
bird_watcher.total_birds {2, 5, 0, 7, 4, 1}
-- => 19
```

## 2. Calculate the number of visiting birds in a specific week

Each week is a contiguous block of 7 days, starting with week `1` (days `1` through `7`), week `2` (days `8` through `14`), and so on.
Define `birds_in_week(birds_per_day, week)` that returns the total number of birds counted in the given 1-based `week`.
If the requested week is at the end of the log and has fewer than 7 days, sum only the available days (or return `0` if the week is past the end of the log).

```moonscript
bird_watcher.birds_in_week {2, 5, 0, 7, 4, 1, 3, 0, 2, 5, 0, 1, 3, 2}, 2
-- => 13
```

## 3. Fix a counting mistake

You realized that a bird was hiding in your garden on the first day and every second day after that (1-based indices `1, 3, 5, ...`).
Define `fix_bird_count_log(birds_per_day)` that increments those odd-indexed entries by `1` in place and returns `birds_per_day`.

```moonscript
bird_watcher.fix_bird_count_log {2, 5, 0, 7, 4, 1}
-- => {3, 5, 1, 7, 5, 1}
```

## 4. Check if there was a day with no visiting birds

Define `has_day_without_birds(birds_per_day)` that returns `true` if there was at least one day with `0` birds, and `false` otherwise.

```moonscript
bird_watcher.has_day_without_birds {2, 5, 0, 7, 4, 1}
-- => true
```

## 5. Count the number of busy days

A busy day is one where `5` or more birds visited your garden.
Define `busy_days(birds_per_day)` that returns the number of busy days in `birds_per_day`.

```moonscript
bird_watcher.busy_days {2, 5, 0, 7, 4, 1, 8}
-- => 3
```

## 6. Count days needed to reach a target

Define `days_to_target(birds_per_day, target)` that returns how many days from the start of `birds_per_day` it takes for the cumulative bird count to reach at least `target`.
If `target` is `0` or less, return `0`; if the entire log does not reach `target`, return `#birds_per_day`.

```moonscript
bird_watcher.days_to_target {2, 5, 4, 7, 1}, 10
-- => 3
```

## Source

### Created by

- @glennj