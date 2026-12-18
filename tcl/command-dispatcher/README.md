# Command Dispatcher

Welcome to Command Dispatcher on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Argument Expansion

In Tcl, every word in a command is passed as a single argument, even if that word holds a list.
When you have a list of values that you want to pass as **separate** arguments to a command, prefix the word with `{*}`.

### Expanding a List with `{*}`

The `{*}` syntax (Rule 5 of the Dodekalogue) tells Tcl to split the word into its list elements and pass each element as its own argument:

```tcl
set items {b c d}
puts [list a $items e]
# => a {b c d} e
puts [list a {*}$items e]
# => a b c d e
```

Without `{*}`, `$items` is a single argument `{b c d}`.
With `{*}`, Tcl expands `$items` into three separate arguments `b`, `c`, and `d`.

### Common Uses of `{*}`

#### Appending or Inserting Multiple Elements

Commands like `lappend` and `linsert` accept multiple element arguments at the end:

```tcl
set colors {red green}
set more {blue "sky blue"}
lappend colors {*}$more
puts $colors
# => red green blue {sky blue}
```

Notice that `"sky blue"` stays a single element because `{*}` expands by list structure, not by splitting on spaces.

#### Passing Optional Flags Dynamically

When a list is empty (`{}`), `{*}` expands to **zero** arguments:

```tcl
set nums {3 1 4 2}
set flags {}
puts [lsort {*}$flags $nums]
# => 1 2 3 4

set flags {-decreasing}
puts [lsort {*}$flags $nums]
# => 4 3 2 1
```

If you wrote `lsort $flags $nums` without `{*}` when `flags` is empty, `lsort` would receive an empty string `""` as an invalid option and raise an error.

#### Dispatching Commands

You can also use `{*}` on the command word itself when the command and its arguments are stored in a list:

```tcl
set cmd {lrange {10 20 30 40} 1 2}
puts [{*}$cmd]
# => 20 30
```

### Avoiding `eval`

Before `{*}` was added to Tcl, programmers often used `eval` to flatten lists into arguments (`eval lappend colors $more`).
That pattern breaks whenever an element contains spaces, `$`, or `[...]` because `eval` re-parses strings as Tcl scripts, creating subtle bugs and injection risks.
Always prefer `{*}` over `eval` for passing list elements as arguments.

## Instructions

You are building a small command dispatcher that assembles argument lists dynamically and forwards them to Tcl commands safely.
Your goal is to use Tcl's `{*}` expansion operator rather than `eval` so that elements with spaces, `$`, or `[...]` are never re-parsed.

## 1. Merge two lists

Implement `mergeLists first second` to return a single list containing all elements of `first` followed by all elements of `second`:

```tcl
mergeLists {a b} {c d}
# => a b c d
```

## 2. Append multiple items

Implement `appendItems baseList items` to append each element of `items` individually to `baseList` and return the updated list:

```tcl
appendItems {red green} {blue yellow}
# => red green blue yellow
```

## 3. Sort with optional flags

Implement `sortWithOptions options items` to sort `items` using `lsort`, passing every flag in `options` before `items`.
`options` may be empty (`{}`), contain a single flag (`{-decreasing}`), or contain multiple flags (`{-integer -decreasing}`):

```tcl
sortWithOptions {} {cherry apple banana}
# => apple banana cherry
sortWithOptions {-integer -decreasing} {10 2 30 4}
# => 30 10 4 2
```

## 4. Dispatch a command with an argument list

Implement `dispatch cmd argList` to invoke `cmd` with each element of `argList` as an individual argument and return the result:

```tcl
dispatch lrange {{10 20 30 40} 1 2}
# => 20 30
```

Arguments containing `$`, `[...]`, or spaces must be passed literally without re-evaluation.

## 5. Run a pre-built command-and-args list

Implement `runCommandList cmdSpec` to execute a non-empty list whose first element is the command name and whose remaining elements are its arguments:

```tcl
runCommandList {lindex {a b c d} 2}
# => c
```

## Source

### Created by

- @glennj