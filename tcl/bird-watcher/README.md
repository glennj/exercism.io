# Bird Watcher

Welcome to Bird Watcher on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Loops

Tcl provides `while` for condition-driven loops, `for` for counter-driven loops, and `foreach` for iterating over list elements, along with `break` and `continue` to control iteration flow.
Like `if`, loops in Tcl are ordinary commands whose condition expressions and script bodies are passed as braced arguments.

### `while`

The `while` command repeatedly evaluates a script body as long as its boolean condition evaluates to true:

```tcl
set n 1
set power 0

while {$n < 100} {
    set n [expr {$n * 2}]
    incr power
}

puts "$n (2^$power)"
# => 128 (2^7)
```

Key rules for `while`:

- **Always brace the condition**: Write `while {$n < 100}`, never `while $n < 100` or `while "$n < 100"`.
  If the condition is not braced, Tcl substitutes `$n` once before `while` runs, turning the condition into a constant expression and creating an infinite loop.
- **No `[expr {...}]` wrapper needed**: `while` already evaluates its condition using `expr` rules, just like `if`.

### `for`

The `for` command implements a C-style loop using four braced arguments -- `for start test next body`:

```tcl
set sum 0

for {set i 1} {$i <= 5} {incr i} {
    incr sum $i
}

puts $sum
# => 15
```

Pay attention to how each argument is evaluated:

- `start` (`{set i 1}`) is a **Tcl script** executed once before the loop begins.
- `test` (`{$i <= 5}`) is an **`expr` boolean expression** checked before each iteration.
- `next` (`{incr i}`) is a **Tcl script** executed after each iteration.
- `body` is a **Tcl script** executed whenever `test` is true.

### `foreach`

To iterate directly over the elements of a list in order, use `foreach varName list body`:

```tcl
set scores {10 20 15}
set total 0

foreach score $scores {
    incr total $score
}

puts $total
# => 45
```

Key rules for `foreach`:

- The first argument (`score`) is a **variable name** (no `$`), while the second argument (`$scores`) is the **list value**.
- Prefer `foreach` over an index-based `for` loop whenever you simply want to visit every element of a list.
  (`foreach` also supports multi-variable and multi-list iteration, which will be covered in a later concept.)

### `break` and `continue`

Inside any loop body, `continue` skips the rest of the current iteration, and `break` exits the innermost loop immediately:

```tcl
set total 0

foreach n {3 4 6 5 8 2} {
    if {$n % 2 == 0} {
        continue
    }
    if {$total + $n > 10} {
        break
    }
    incr total $n
}

puts $total
# => 8
```

In a `for` loop, `continue` still executes the `next` script before re-evaluating `test`; in `foreach`, it advances directly to the next element.
`while`, `for`, and `foreach` always return the empty string `""`.

## Instructions

You are an avid bird watcher who keeps track of how many birds have visited your garden each day.
Usually you tally visits in a notebook, and at the end of each period you transcribe those daily counts into a Tcl list of integers.

You have five tasks to help analyze and maintain your bird count logs.

## 1. Calculate the total number of visiting birds

Define the `totalBirdCount` procedure that takes a list of daily bird counts (`birdsPerDay`) and returns the total number of birds counted so far.

```tcl
totalBirdCount {2 5 0 7 4 1 3 0 2 5 0 1 3 1}
# => 34
```

## 2. Calculate the number of visiting birds in a specific week

Define the `birdsInWeek` procedure that takes `birdsPerDay` and a 1-based `week` number (`1` is the first seven days, `2` is the second seven days, and so on).
Return the total number of birds counted during that seven-day week.
You may assume the log always contains enough days to cover the requested week.

```tcl
birdsInWeek {2 5 0 7 4 1 3 0 2 5 0 1 3 1} 2
# => 12
```

## 3. Fix a counting mistake

You realized that one shy bird was hiding in a corner of the garden and was missed by your tally.
It visited **every second day**, starting on the very first day (indices `0`, `2`, `4`, and so on).

Define the `fixBirdCountLog` procedure that takes `birdsPerDay`, increments the count on every second day by `1`, and returns the updated list.

```tcl
fixBirdCountLog {2 5 0 7 4 1}
# => 3 5 1 7 5 1
```

## 4. Find how many days it took to reach a target bird count

Define the `daysToTarget` procedure that takes `birdsPerDay` and an integer `target`, and returns how many days from the start of the log it took for the cumulative bird count to reach at least `target`.

- If `target` is `0` or negative, return `0`.
- If the cumulative count never reaches `target` by the end of the log, return `-1`.

```tcl
daysToTarget {2 5 0 7 4 1} 10
# => 4

daysToTarget {2 5 0 7 4 1} 30
# => -1
```

## 5. Sum bird counts on busy days before a camera outage

To automate your counts, you set up a motion-activated garden camera.
In its daily log:

- A **busy day** is a day with `5` or more birds.
- Quiet days (`0` to `4` birds) should be ignored.
- A value of `-1` means the camera battery died, ending valid data for the rest of the log.

Define the `busyDayTotal` procedure that takes `birdsPerDay` and returns the sum of bird counts on busy days prior to any `-1` outage.

```tcl
busyDayTotal {6 2 5 4 -1 8 9}
# => 11
```

## Source

### Created by

- @glennj