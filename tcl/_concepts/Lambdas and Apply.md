# Lambdas and `apply`

`apply` executes an anonymous procedure (a lambda expression) without defining a named command.
Because a Tcl lambda is a plain list, it can be passed as an argument, stored in data structures, and compiled to bytecode just like a `proc`.

## Anatomy of a Lambda

A lambda expression is a 2-element or 3-element list:

```text
{argList body ?namespace?}
```

- `argList` -- parameter specification, identical to `proc` (supporting required parameters, `{name default}` pairs, and `args`).
- `body` -- Tcl script evaluated in a fresh local stack frame; the last command's result (or `return`) becomes the return value.
- `namespace` -- optional namespace in which `body` executes (defaults to the global namespace `::`).

```tcl
set greet {{name {greeting "Hello"}} {
    return "$greeting, $name!"
}}

puts [apply $greet "Tcl"]
# => Hello, Tcl!
```

Unlike closures in lexical-scoping languages, a Tcl lambda does **not** automatically capture variables from the surrounding procedure frame.
If a lambda needs extra configuration values, either pass them as parameters or build the lambda with `list` (for example, `list {x} [list expr [list \$x > $threshold]]`).

## Command Prefixes and `lsort -command`

Many Tcl commands accept a **command prefix** (such as `lsort -command`, `chan event`, or `after`) to which they append extra arguments before invoking it.
Because `apply` takes the lambda as its first argument, `[list apply $lambda]` forms a valid command prefix:

```tcl
set byLengthDesc {{a b} {
    expr {[llength $b] - [llength $a]}
}}

puts [lsort -command [list apply $byLengthDesc] {{1} {1 2 3} {1 2}}]
# => {1 2 3} {1 2} 1
```

## Functional Pipelines with `lmap` and `lfilter`

Combining `apply` with `lmap` and Tcl 9.1's `lfilter` lets you pass transformations and predicates as first-class values to generic pipeline helpers:

```tcl
proc applyAll {items pred transform} {
    set kept [lfilter x $items {apply $pred $x}]
    return [lmap x $kept {apply $transform $x}]
}

puts [applyAll {1 -2 3 -4 5} {{n} {expr {$n > 0}}} {{n} {expr {$n * 10}}}]
# => 10 30 50
```

## Lambdas (`apply`) vs. Named `proc`

A `proc` registers a persistent named command in the interpreter's command table, while a lambda is an ordinary list value that leaves no command behind when it goes out of scope.
Both compile to bytecode and run in a fresh local stack frame, so choosing between them is mainly about naming, lifetime, and whether the behavior is passed as data.

Consider a filter-map-sort pipeline written with named procedures:

```tcl
proc isPositive {n} {expr {$n > 0}}
proc timesTen {n} {expr {$n * 10}}
proc cmpDesc {a b} {expr {$b - $a}}

proc pipeline {items predProc transformProc cmpProc} {
    set kept [lfilter n $items {$predProc $n}]
    set mapped [lmap n $kept {$transformProc $n}]
    return [lsort -command $cmpProc $mapped]
}

puts [pipeline {-2 1 3 -4 2 5} isPositive timesTen cmpDesc]
# => 50 30 20 10
```

This works, but `isPositive`, `timesTen`, and `cmpDesc` remain defined as commands even if you only needed them for this one pipeline.
Passing lambdas to a generic `pipeline` helper keeps those one-off stages local and treats them as data:

```tcl
proc pipeline {items pred transform cmp} {
    set kept [lfilter n $items {apply $pred $n}]
    set mapped [lmap n $kept {apply $transform $n}]
    return [lsort -command [list apply $cmp] $mapped]
}

puts [pipeline {-2 1 3 -4 2 5} \
    {{n} {expr {$n > 0}}} \
    {{n} {expr {$n * 10}}} \
    {{a b} {expr {$b - $a}}}]
# => 50 30 20 10
```

- Use `proc` when a command has a meaningful name, is reused in several places, or forms part of a module's public API.
- Use a lambda with `apply` for short, single-use callbacks, `lsort -command` comparators, and behavior passed as arguments or stored in variables.
