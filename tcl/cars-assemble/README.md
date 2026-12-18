# Cars, Assemble!

Welcome to Cars, Assemble! on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Conditionals

Tcl provides `if` for general boolean branching, `switch` for matching a value against multiple patterns, and the `?:` ternary operator inside `expr` for inline conditional values.

### `if`, `elseif`, and `else`

In Tcl, `if` is a command, not special syntax.
Its condition argument is evaluated using `expr` rules, and its body arguments are scripts wrapped in braces `{...}`:

```tcl
set speed 6

if {$speed == 0} {
    set status "stopped"
} elseif {$speed <= 4} {
    set status "slow"
} else {
    set status "fast"
}

puts $status
# => fast
```

Because `if` is a single command, and a newline outside of braces ends a command, `elseif` and `else` must be on the same line as the closing brace of the preceding body:

```tcl
# Correct: each newline is inside braces, so the command continues
if {$speed == 0} {
    set status "stopped"
} else {
    set status "moving"
}

# Wrong: the newline after the first `}` ends the `if` command,
# so Tcl then tries to run a command named `else`
if {$speed == 0} {
    set status "stopped"
}
else {
    set status "moving"
}
# => invalid command name "else"
```

When writing conditions:

- Always brace the condition (`if {$x > 0}` rather than `if $x > 0`) to prevent double substitution.
- Do not wrap subexpressions in `[expr {...}]` inside an `if` or `elseif` condition (`if {3 + 4 == 7}`, not `if {[expr {3 + 4}] == 7}`), because the condition is already evaluated just like `expr`.

`if` returns the value of whichever branch executes, or an empty string `""` if no branch runs.

### `switch`

Use `switch` when comparing a single value against multiple candidate patterns.
By default, `switch` performs exact string matching (`-exact`):

```tcl
set level 2

switch -- $level {
    1 {
        set label "low"
    }
    2 -
    3 {
        set label "medium"
    }
    default {
        set label "high"
    }
}

puts $label
# => medium
```

Key `switch` rules:

- **Use `--` before the value**: `--` marks the end of options so a value starting with `-` (such as `-1`) is not misinterpreted as a flag.
- **Fall-through with `-`**: A body of `-` shares the body of the next pattern (in the first example, `2` and `3` run the same body).
- **`default` must be last**: A final `default` pattern matches anything not matched earlier.

Pass `-glob` for wildcard matching (`*`, `?`, `[abc]`) or `-regexp` for regular expressions.
Later concepts in the learning path cover glob matching and regular expressions in more detail.

For example, with `-glob`:

```tcl
set filename "notes.md"

switch -glob -- $filename {
    *.tcl   { set kind "script" }
    *.md    { set kind "document" }
    *.png   { set kind "image" }
    default { set kind "other" }
}

puts $kind
# => document
```

Like `if`, `switch` returns the result of the executed body (or `""` if nothing matches and there is no `default`).

### Ternary Operator `?:` in `expr`

For short inline choices, `expr` supports the ternary operator `condition ? when_true : when_false`:

```tcl
set count 1
set suffix [expr {$count == 1 ? "" : "s"}]

puts "$count item$suffix"
# => 1 item
```

Only the selected branch is evaluated, and string literals inside `expr` must be quoted (`""`, `"s"`).

## Instructions

In this exercise, you will write code to analyze the production of an assembly line in a car factory.
The assembly line's speed can range from `0` (off) to `10` (maximum).

At its lowest speed (`1`), `221` cars are produced each hour.
The production increases linearly with the speed, so at speed `4` it produces `4 * 221 = 884` cars per hour.
However, higher speeds increase the likelihood that faulty cars are produced, which then have to be discarded.

You have five tasks to implement.

## 1. Calculate the production rate per hour

Define the `productionRatePerHour` procedure that takes an integer `speed` (from `0` to `10`) and calculates the assembly line's production rate per hour, taking into account its success rate:

- `0`: `0.0` cars produced per hour.
- `1` to `4`: `100%` success rate (`1.0`).
- `5` to `8`: `90%` success rate (`0.9`).
- `9`: `80%` success rate (`0.8`).
- `10`: `77%` success rate (`0.77`).

Note that the value returned is a floating-point number.

```tcl
productionRatePerHour 6
# => 1193.4
```

## 2. Calculate the number of working items produced per minute

Define the `workingItemsPerMinute` procedure that takes an integer `speed` and calculates how many working cars are produced per minute.
Note that the value returned is an integer (truncated toward zero).

```tcl
workingItemsPerMinute 6
# => 19
```

## 3. Classify the speed band

Define the `speedBand` procedure that takes an integer `speed` and returns its speed band name:

- `0`: `"idle"`
- `1` to `4`: `"low"`
- `5` to `8`: `"medium"`
- `9` or `10`: `"high"`
- Any other value (including negative numbers): `"invalid"`

```tcl
speedBand 7
# => medium

speedBand -1
# => invalid
```

## 4. Check the shift quota status

Define the `statusLabel` procedure that takes the integer `workingItems` (cars produced per minute) and returns `"quota met"` if `workingItems` is at least `15`, or `"below quota"` otherwise.

```tcl
statusLabel 19
# => quota met

statusLabel 10
# => below quota
```

## 5. Classify a diagnostic alert code

Define the `classifyAlert` procedure that takes a diagnostic `code` string and maps it to a severity label based on its prefix:

- Starts with `OK_`: `"normal"`
- Starts with `WARN_`: `"warning"`
- Starts with `ERR_`: `"critical"`
- Anything else: `"unknown"`

```tcl
classifyAlert "WARN_TEMP_HIGH"
# => warning
```

## Source

### Created by

- @glennj