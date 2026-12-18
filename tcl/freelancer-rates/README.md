# Freelancer Rates

Welcome to Freelancer Rates on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Numbers

In Tcl, numbers work like any other value and print as strings, while Tcl stores an internal numeric representation for fast arithmetic.
Tcl supports two primary numeric types: **arbitrary-precision integers** and **double-precision floating-point numbers**.

### Integers and Floating-Point Literals

Integers grow automatically to arbitrary precision, so integer arithmetic never silently overflows.
Floating-point numbers follow IEEE 754 double precision (`3.14`, `1.5e-3`).
In Tcl 9, you can use underscores (`_`) between digits for readability, and integer prefixes for binary (`0b`), octal (`0o`), decimal (`0d`), and hexadecimal (`0x`):

```tcl
set million 1_000_000
set mask 0b1111_0000
set rate 89.5
```

### Evaluating Arithmetic with `expr`

Tcl commands treat bare words like `2 + 3` as plain strings unless evaluated by an expression command.
Use `expr` with a **braced** expression (`expr {...}`) to perform arithmetic:

```tcl
set width 12
set height 5
set area [expr {$width * $height}]
puts $area
# => 60
```

Common arithmetic operators include `+`, `-`, `*`, `/` (division), `%` (modulo), and `**` (exponentiation).

Always wrap the expression in braces (`{...}`).
Braces stop the outer Tcl parser from substituting `$` and `[...]` before `expr` runs, and `expr` then performs those substitutions safely itself -- avoiding subtle bugs and letting `expr` run faster.

#### Integer vs. Floating-Point Division

If both operands to `/` are integers, Tcl performs integer division (rounding down toward negative infinity).
If either operand is a floating-point number (or converted with `double()`), Tcl performs floating-point division:

```tcl
puts [expr {7 / 2}]
# => 3

puts [expr {7.0 / 2}]
# => 3.5

puts [expr {double($width) / $height}]
# => 2.4
```

### Math Functions

Inside `expr`, Tcl provides built-in math functions such as `abs()`, `floor()`, `ceil()`, `round()`, `int()`, `double()`, `sqrt()`, `min()`, and `max()`:

```tcl
puts [expr {ceil(4.2)}]
# => 5.0

puts [expr {int(floor(4.9))}]
# => 4

puts [expr {round(4.5)}]
# => 5

puts [expr {max(10, 25, 18)}]
# => 25
```

Note that `floor()` and `ceil()` return floating-point values (such as `5.0`), whereas `int()` and `round()` return integers.

### Incrementing Variables In Place (`incr`)

To add an integer to a variable in place, use `incr` with the variable's **name** (not `$var`):

```tcl
set days 0
incr days
# => returns 1

incr days 5
# => returns 6

incr days -2
# => returns 4
```

`incr` defaults to adding `1`, updates the variable (initializing it from `0` if it does not yet exist), and returns the new integer value.

## Instructions

In this exercise, you are writing helper procedures to help a freelancer calculate their daily rates, apply client discounts, estimate monthly billing, plan project budgets, and adjust billable day counts.

You have five tasks to implement.

## 1. Calculate the daily rate

Define the `dayRate` procedure that takes an `hourlyRate` and returns the daily rate for `8` billable hours as a floating-point number.

```tcl
dayRate 89
# => 712.0
```

## 2. Calculate a discounted price

Define the `applyDiscount` procedure that takes `beforeDiscount` and `discount` (a percentage such as `10` or `10.5`) and returns the discounted price as a floating-point number without rounding.

```tcl
applyDiscount 150 10
# => 135.0
```

## 3. Calculate the monthly rate

Define the `monthlyRate` procedure that takes an `hourlyRate` and a `discount`.
A billable month has `22` working days.
Return the discounted monthly rate rounded **up** to the nearest whole integer.

```tcl
monthlyRate 89 42
# => 9086
```

## 4. Calculate the number of workdays in a budget

Define the `daysInBudget` procedure that takes a `budget`, an `hourlyRate`, and a `discount`.
Calculate how many complete discounted workdays fit within the budget, rounded **down** to the nearest whole integer.

```tcl
daysInBudget 20000 89 20
# => 35
```

## 5. Adjust billable days

Define the `adjustBillableDays` procedure that takes an integer `days` count and an integer `delta` (which may be positive or negative), updates `days` in place using `incr`, and returns the updated count.

```tcl
adjustBillableDays 10 5
# => 15

adjustBillableDays 10 -3
# => 7
```

## Source

### Created by

- @glennj