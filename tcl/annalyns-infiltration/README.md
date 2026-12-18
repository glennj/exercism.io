# Annalyn's Infiltration

Welcome to Annalyn's Infiltration on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Booleans

Tcl does not have a separate boolean type.
Instead, boolean operations and checks always return the integer `1` for true and `0` for false, while accepting several human-readable boolean words as input.

### Boolean Literals

In boolean contexts, Tcl recognizes these case-insensitive literals:

- **True**: `1`, `true`, `yes`, `on`
- **False**: `0`, `false`, `no`, `off`

Inside a braced `expr {...}`, you can write boolean words directly without quotes, or pass them in variables:

```tcl
set active yes
set maintenance off

puts [expr {$active && !$maintenance}]
# => 1

puts [expr {true && false}]
# => 0
```

`expr` also treats `0` and `0.0` as false and any non-zero number (such as `42` or `-1.5`) as true.

### Logical Operators in `expr`

Use `expr {...}` to combine boolean values with `!` (NOT), `&&` (AND), and `||` (OR):

- `!x` returns `1` if `x` is false, and `0` if `x` is true.
- `x && y` returns `1` if both `x` and `y` are true, and `0` otherwise.
- `x || y` returns `1` if at least one of `x` or `y` is true, and `0` otherwise.

`!` has the highest precedence, followed by `&&`, then `||`.
Use parentheses `(...)` whenever you want to group conditions explicitly:

```tcl
set has_key false
set is_admin true
set locked false

puts [expr {($has_key || $is_admin) && !$locked}]
# => 1
```

Both `&&` and `||` **short-circuit** from left to right: `&&` skips its right operand as soon as the left operand is false, and `||` skips its right operand as soon as the left operand is true.

#### Returning Canonical `1` or `0`

When `expr` receives a single value with no operators, it returns that value unchanged (`expr {yes}` returns `"yes"`).
To normalize any valid boolean or numeric value to `1` or `0`, call the built-in `bool()` math function:

```tcl
set flag "yes"

puts [expr {$flag}]
# => yes

puts [expr {bool($flag)}]
# => 1
```

Avoid comparing boolean values with the `==` equality operator (such as `expr {$flag == true}` or `expr {$flag == 1}`).
In Tcl, `==` falls back to string comparison when either side is non-numeric, so `expr {"true" == 1}` and `expr {"yes" == "true"}` both evaluate to `0` (false)!
Instead, use the boolean values directly (as shown in the example above).

### Validating Booleans with `string is boolean`

Passing an invalid string like `"maybe"` to a logical operator or `bool()` raises an error.
To check safely whether a value is a valid boolean literal, use `string is boolean -strict`:

```tcl
puts [string is boolean -strict "true"]
# => 1

puts [string is boolean -strict "OFF"]
# => 1

puts [string is boolean -strict "maybe"]
# => 0

puts [string is boolean -strict 42]
# => 0
```

Always include `-strict`: without it, `string is boolean ""` returns `1` for an empty string.
Notice also that `string is boolean` checks strictly for boolean literals (`1`, `0`, `true`, `false`, `yes`, `no`, `on`, `off`, and unambiguous prefixes like `"t"` for `true`), so arbitrary numbers like `42` return `0`.

Tcl also provides `string is true -strict` and `string is false -strict` when you want to test for a specific boolean state without raising an error:

```tcl
puts [string is true -strict "on"]
# => 1

puts [string is false -strict "no"]
# => 1
```

## Instructions

In this exercise, you will implement the quest logic for a new RPG game that a friend is developing.
The game's main character is Annalyn, a brave girl with a fierce and loyal pet dog.
Unfortunately, disaster strikes: her best friend was kidnapped while searching for berries in the forest.
Annalyn tracks the kidnappers -- a mighty knight and a cunning archer -- to a small camp.

Having found the kidnappers, Annalyn considers which of the following actions she can take, and she also double-checks raw field notes sent back by her scouts.

In Tasks 1 through 4, each boolean argument may be passed as any valid Tcl boolean literal (such as `true`, `false`, `1`, `0`, `yes`, `no`, `on`, or `off`).
Every procedure must return canonical `1` for true or `0` for false.

You have five tasks to implement.

## 1. Check if a fast attack can be made

Define the `canFastAttack` procedure that takes a boolean value `knightIsAwake` indicating whether the knight is awake.
A fast attack can be made if the knight is sleeping, as it takes time for him to get his armor on, leaving him vulnerable.
Return `1` if a fast attack can be made, or `0` otherwise.

```tcl
canFastAttack true
# => 0
```

## 2. Check if the group can be spied upon

Define the `canSpy` procedure that takes three boolean values indicating whether the knight, archer, and prisoner, respectively, are awake (`knightIsAwake`, `archerIsAwake`, and `prisonerIsAwake`).
The camp can be spied upon if at least one of them is awake -- otherwise, spying is a waste of time.
Return `1` if the group can be spied upon, or `0` otherwise.

```tcl
canSpy false true false
# => 1
```

## 3. Check if the prisoner can be signaled

Define the `canSignalPrisoner` procedure that takes two boolean values indicating whether the archer and the prisoner, respectively, are awake (`archerIsAwake` and `prisonerIsAwake`).
The prisoner can be signaled using bird sounds if the prisoner is awake and the archer is sleeping, because archers are trained in bird signaling and could intercept the message.
Return `1` if the prisoner can be signaled, or `0` otherwise.

```tcl
canSignalPrisoner false true
# => 1
```

## 4. Check if the prisoner can be freed

Define the `canFreePrisoner` procedure that takes four boolean values: `knightIsAwake`, `archerIsAwake`, `prisonerIsAwake`, and `petDogIsPresent` (whether Annalyn's pet dog is with her).
Annalyn can try sneaking into the camp to free the prisoner, which succeeds in one of two ways:

- If Annalyn has her pet dog with her, she can rescue the prisoner as long as the archer is sleeping.
  The knight is scared of the dog, and the archer will not have time to get ready before Annalyn and the prisoner escape.
- If Annalyn does not have her dog, she and the prisoner must be very sneaky!
  Annalyn can free the prisoner if the prisoner is awake and both the knight and archer are sleeping -- if the prisoner is sleeping, they will be startled by Annalyn's sudden appearance and wake up the knight and archer.

Return `1` if the prisoner can be freed, or `0` otherwise.

```tcl
canFreePrisoner false true false false
# => 0
```

## 5. Validate a scout report

Before acting on a written scout report, Annalyn checks that none of its four status entries are blank, smudged, or arbitrary numbers.
Define the `isValidReport` procedure that takes four raw string values (`knightIsAwake`, `archerIsAwake`, `prisonerIsAwake`, and `petDogIsPresent`) and returns `1` if **all four** values are non-empty Tcl boolean literals, or `0` otherwise.

```tcl
isValidReport true no 1 OFF
# => 1

isValidReport true maybe 1 off
# => 0

isValidReport true "" 1 off
# => 0
```

## Source

### Created by

- @glennj