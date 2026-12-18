# Loops

Looping constructs in Tcl are ordinary built-in commands rather than special syntax keywords.
`while`, `for`, and `foreach` evaluate braced script bodies repeatedly in the current scope and return the empty string `""` when the loop finishes.

## `while`

`while` takes two arguments:

```tcl
while test body
```

Before each iteration, `while` evaluates `test` as an `expr` boolean expression.
If `test` is true, `while` executes `body` and repeats; as soon as `test` evaluates to false, `while` stops and returns `""`.

```tcl
proc count_digits {n} {
    set n [expr {abs($n)}]
    if {$n == 0} {
        return 1
    }

    set digits 0
    while {$n > 0} {
        set n [expr {$n / 10}]
        incr digits
    }
    return $digits
}

puts [count_digits 4096]
# => 4
```

### Why Bracing `test` Is Mandatory

In `if`, forgetting braces around the condition causes double substitution and prevents bytecode compilation.
In `while`, forgetting braces is an immediate bug: Tcl substitutes arguments **before** calling `while`, so an unbraced or double-quoted condition freezes the initial variable value forever:

```tcl
set i 0

# BUG: Tcl substitutes "$i < 3" to "0 < 3" once before `while` starts.
# `while` checks "0 < 3" on every iteration and never terminates!
# while "$i < 3" {
#     incr i
# }

# Correct: `while` receives the literal string {$i < 3}
# and evaluates `$i` fresh on every iteration.
while {$i < 3} {
    incr i
}
```

### Unconditional Loops and `do ... while`

Tcl does not have a built-in `do ... while` or `until` command.
Write an unconditional loop with `while true { ... }` and exit with `break` when your termination condition is met:

```tcl
set guess 1

while true {
    set square [expr {$guess * $guess}]
    if {$square >= 50} {
        break
    }
    incr guess
}

puts $guess
# => 8
```

## `for`

`for` takes four arguments:

```tcl
for start test next body
```

Unlike C-family languages where all three header clauses are expressions, Tcl distinguishes between scripts and expressions:

| Argument | Evaluated as | When it runs |
| --- | --- | --- |
| `start` | Tcl script | Once, before the first `test` |
| `test` | `expr` boolean expression | Before each iteration |
| `next` | Tcl script | After each iteration body (including after `continue`) |
| `body` | Tcl script | Each time `test` evaluates to true |

Because `start` and `next` are full Tcl scripts, they can run multiple commands separated by semicolons or newlines, or be left empty `{}`:

```tcl
set pairs {}

for {set lo 1; set hi 6} {$lo < $hi} {incr lo; incr hi -1} {
    lappend pairs "($lo,$hi)"
}

puts $pairs
# => (1,6) (2,5) (3,4)
```

### Empty `test` Pitfall

In C or Go, `for (;;)` has an implicit `true` condition.
In Tcl, `for {} {} {} { ... }` fails with an `empty expression` error because `test` is evaluated by `expr`.
Always write `true` (or `1`) explicitly, or prefer `while true { ... }`:

```tcl
for {set attempt 1} {true} {incr attempt} {
    if {$attempt == 3} {
        break
    }
}
```

### Newlines and Braces

Because `for`, `while`, and `foreach` follow standard Tcl command parsing, the opening brace of `body` must appear on the same line as the preceding argument (unless escaped with a trailing `\`):

```tcl
# Valid: all four arguments are on one logical command line
for {set i 10} {$i >= 0} {incr i -2} {
    puts $i
}

# Syntax error: newline after `{incr i -2}` ends the `for` command early
# for {set i 10} {$i >= 0} {incr i -2}
# {
#     puts $i
# }
```

## `foreach`

In its single-list form, `foreach` takes a variable name, a list value, and a body script:

```tcl
foreach varName list body
```

For each element of `list` from first to last, `foreach` assigns that element to `varName` and evaluates `body`:

```tcl
set values {2 5 8}
set doubled {}

foreach n $values {
    lappend doubled [expr {$n * 2}]
}

puts $doubled
# => 4 10 16
```

### Snapshot Semantics and Empty Lists

Because Tcl lists are immutable values, `$values` is substituted **once** when `foreach` is invoked.
Reassigning or appending to `values` inside `body` iterates over the original snapshot without affecting the active loop.
If `list` is empty (`{}`), `body` never runs and `varName` is not created (or keeps its prior value if it already existed).

### Choosing Between `foreach` and `for`

- Use `foreach` when visiting every element of a list in order -- it is cleaner, faster, and avoids off-by-one index bugs.
- Use `for` when you need numeric indices: iterating over a subrange of indices, stepping by more than `1` (`incr i 2`), or updating elements at specific indices with `lset`.
- (`foreach` also supports destructuring multiple variables per step and iterating over multiple lists in parallel, which you will encounter in a later concept alongside `lmap`, `lfilter`, and `lseq`.)

## `break`, `continue`, and `return`

- `break` aborts the innermost active loop immediately, returning `""` from the loop command.
- `continue` skips the remaining commands in the current iteration of the innermost active loop.
- `return` exits all enclosing loops inside a procedure immediately and returns a value to the procedure's caller.

### `continue` Across Loop Types

In `foreach`, `continue` advances directly to the next list element; in `for`, `continue` executes the `next` script before re-evaluating `test`.
In `while`, however, `continue` jumps straight back to `test` -- if your counter update sits at the bottom of `body`, `continue` will skip it and cause an infinite loop:

```tcl
set i 0
set odd_sum 0

while {$i < 6} {
    incr i
    if {$i % 2 == 0} {
        # Safe because `incr i` already ran above
        continue
    }
    incr odd_sum $i
}

puts $odd_sum
# => 9
```

### Nested Loops and Early `return`

`break` and `continue` affect only the **innermost** enclosing loop.
When searching inside a procedure, `return` exits any number of nested loops at once and returns the value directly to the caller:

```tcl
proc find_factor_pair {target limit} {
    for {set a 2} {$a <= $limit} {incr a} {
        for {set b $a} {$b <= $limit} {incr b} {
            if {$a * $b == $target} {
                return "$a*$b"
            }
        }
    }
    return "none"
}

puts [find_factor_pair 21 10]
# => 3*7
```

At the interpreter level, `break` and `continue` work like `return` by signaling special completion codes that the enclosing loop command catches.
Invoking `break` or `continue` outside of any loop raises an `invoked "break" outside of a loop` (or `"continue"`) runtime error.

## Return Value and Scope

`while`, `for`, and `foreach` always evaluate to `""`, even when exited early with `break`.
To produce a result from a loop, update an accumulator variable initialized before the loop (or `return` directly from an enclosing `proc`).

Loop variables are **not** block-scoped in Tcl.
Any variable created in `for`'s `start` script, bound by `foreach`, or set inside `body` belongs to the surrounding scope (the current procedure or top-level script) and retains its final value after the loop ends:

```tcl
foreach color {red green blue} {
    # body
}

puts $color
# => blue
```
