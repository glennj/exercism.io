# List Iteration

Tcl treats iteration over lists as a general, composable pattern shared across `foreach`, `lmap`, and `lfilter`.
Together with `lseq` for generating numeric ranges, these commands let you build, transform, filter, and traverse lists without manual index counters or mutable accumulator variables.

## Multi-Variable `foreach`

In its general form, `foreach` accepts one or more pairs of variable lists and value lists before the loop body:

```tcl
foreach varlist1 list1 ?varlist2 list2 ...? body
```

When a list stores grouped records sequentially (such as key-value pairs, coordinates, or flat tables), pass a braced list of variable names as `varlist1`:

```tcl
set scores {Alice 95 Bob 82 Carol 91}

foreach {name score} $scores {
    puts "$name scored $score"
}
# => Alice scored 95
# => Bob scored 82
# => Carol scored 91
```

If the list length is not an exact multiple of the variable count, any leftover variables on the final iteration are set to `""`:

```tcl
foreach {a b c} {1 2 3 4} {
    puts [list $a $b $c]
}
# => 1 2 3
# => 4 {} {}
```

## Multi-List `foreach`

To walk two or more lists in lockstep, alternate variable-list and value-list arguments before the body:

```tcl
set names {Alice Bob Carol}
set roles {maintainer contributor}

foreach name $names role $roles {
    puts "$name -> $role"
}
# => Alice -> maintainer
# => Bob -> contributor
# => Carol -> 
```

The loop runs for as many iterations as the longest list requires.
Shorter lists yield `""` once their elements are exhausted.
You can also combine multi-variable unpacking and multi-list iteration in a single `foreach` call:

```tcl
foreach {x y} {0 0 1 2} label {origin point} {
    puts "$label: ($x, $y)"
}
# => origin: (0, 0)
# => point: (1, 2)
```

## Transforming Lists with `lmap`

`lmap` uses the same synopsis as `foreach`, but returns a new list containing the result of each iteration's body:

```tcl
lmap varname list body
lmap varlist1 list1 ?varlist2 list2 ...? body
```

```tcl
set words {tcl list map}
set upper [lmap w $words {string toupper $w}]
puts $upper
# => TCL LIST MAP
```

Using `continue` inside `lmap` skips appending an element for that iteration, and `break` exits the loop early while returning the elements collected so far:

```tcl
set nums {1 2 3 4 5 6}

set doubled_odds [lmap n $nums {
    if {$n % 2 == 0} {
        continue
    }
    if {$n > 5} {
        break
    }
    expr {$n * 2}
}]
puts $doubled_odds
# => 2 6 10
```

Prefer `lmap` over initializing an empty list and calling `lappend` inside `foreach`.
Note that `lmap` is value-based and does not mutate the input list.

## Filtering Lists with `lfilter` (Tcl 9.1)

`lfilter` (introduced in Tcl 9.1) shares the same loop synopsis:

```tcl
lfilter varname list body
lfilter varlist1 list1 ?varlist2 list2 ...? body
```

It evaluates `body` for each iteration and keeps elements where the script returns a boolean true value:

```tcl
set mixed {10 "hello" 25 "" 3}
set ints [lfilter item $mixed {string is integer -strict $item}]
puts $ints
# => 10 25 3
```

### Key nuances of `lfilter`

- **The body is a Tcl script, not an `expr` expression**: Write `{expr {$n > 3}}`, not `{$n > 3}`.
  A bare expression like `{$n > 3}` tries to invoke the substituted number as a command name and fails.
- **Multi-variable and multi-list collection**: When `lfilter` uses multiple variables or multiple lists, only the value of the **first variable in the first variable list** is collected into the result:

```tcl
set pairs {a 1 b 2 c 3}
puts [lfilter {key val} $pairs {expr {$val >= 2}}]
# => b c

set items {apple banana cherry}
set keep  {1 0 1}
puts [lfilter item $items flag $keep {set flag}]
# => apple cherry
```

- **`continue` and `break`**: Just like in `lmap`, `continue` skips the current element (without keeping it), and `break` stops iteration early and returns the elements collected so far.

## Generating Sequences with `lseq` (Tcl 9.0)

`lseq` (introduced in Tcl 9.0) generates a list of numbers (integers or floating-point values) without needing a `for` loop:

```tcl
lseq start ?(..|to)? end ??by? step?
lseq start count count ??by? step?
lseq count ?by step?
```

```tcl
# Count from 0 to n-1
puts [lseq 4]
# => 0 1 2 3

# Inclusive range with "to" or ".."
puts [lseq 1 to 5]
# => 1 2 3 4 5

puts [lseq 5 .. 1]
# => 5 4 3 2 1
```

You can also specify a step with `by` or a fixed element count with `count`:

```tcl
puts [lseq 0 to 10 by 2]
# => 0 2 4 6 8 10

puts [lseq 10 .. 1 by -3]
# => 10 7 4 1

puts [lseq 10 count 4 by 5]
# => 10 15 20 25

puts [lseq 0 to 0.5 by 0.1]
# => 0.0 0.1 0.2 0.3 0.4 0.5
```

### Common pitfalls with `lseq`

- **Direction and step sign**: `lseq 5 to 1` automatically steps by `-1`, but if you supply an explicit `by` step whose sign moves away from the end value (such as `lseq 1 to 5 by -1`), `lseq` returns an empty list `{}`.
- **No `from` keyword**: `lseq` takes `start` directly as the first argument (`lseq 1 to 5`, not `lseq from 1 to 5`).
- **Floating-point rounding**: As with all IEEE 754 floating-point arithmetic, fractional steps can accumulate tiny rounding differences; prefer integer `lseq` scaled inside `lmap` when exact decimal values are required.
