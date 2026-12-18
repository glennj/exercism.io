# Arrays

Tcl arrays map string keys to variables.
Each element `arr(key)` behaves like an individual variable: you can `set`, `append`, `lappend`, `incr`, and `unset` it directly.

## Array Syntax and Key Substitution

Inside `$arr(key)` or `set arr(key) value`, Tcl performs variable and command substitution on `key`, but not word splitting:

```tcl
set fruit "red apple"
set qty($fruit) 4
puts $qty($fruit)
# => 4
```

Avoid quoting keys inside parentheses (`$qty("red apple")` looks up a key whose name literally includes the double-quote characters!).

## Core `array` Subcommands

- `array set arrName list` -- populates `arrName` from an even-length key-value list.
  Calling `array set arrName {}` creates an empty array if `arrName` does not exist yet.
- `array get arrName ?pattern?` -- exports matching entries as a flat key-value list (order is unspecified).
- `array names arrName ?mode? ?pattern?` -- returns matching keys (`-exact`, `-glob`, or `-regexp`; default `-glob`).
- `array size arrName` -- returns the number of elements (`0` if `arrName` does not exist).
- `array exists arrName` -- returns `1` if `arrName` is an array, `0` if it is a scalar or does not exist.
- `array unset arrName ?pattern?` -- deletes matching elements, or deletes the entire array variable when `pattern` is omitted.
- `array default set arrName value` (Tcl 9 / 8.7) -- sets a default value returned when reading a missing key via `$arrName(missing)`.

## Debugging with `parray` and the Global `env` Array

`parray arrName ?pattern?` prints each matching element of `arrName` sorted by key to standard output -- handy during interactive debugging in `tclsh`.

Tcl exposes process environment variables through the built-in global array `env`:

```tcl
if {[info exists env(HOME)]} {
    puts $env(HOME)
}
```

Modifying `env(VAR)` updates the environment inherited by child processes launched from Tcl.

## Why Does Tcl Have Both Arrays and Dictionaries?

Arrays and dictionaries both map string keys to values.
The difference is that an array is a collection of variables, while a dictionary is a single value.
Arrays came first, and dictionaries were added in Tcl 8.5 to provide a key-value structure that behaves like any other value.
Arrays remain because much code relies on them and they are still useful.

A dictionary can be copied, passed to a procedure, returned from it, and nested inside lists or other dictionaries.
Changing a copy leaves the original alone:

```tcl
set prices [dict create apple 120 banana 80]
set copy $prices
dict set copy apple 999
puts [dict get $prices apple]
# => 120
```

An array can't be copied, passed or nested like this.
To use an array's contents in another procedure, you either:

1. Convert between array and list/dict with `array get` and `array set`, or
2. Pass the array's **name** and link it in the callee with `upvar` (covered in the Variable Scope concept):

```tcl
proc restock {arrName item} {
    upvar 1 $arrName arr
    incr arr($item)
}

array set stock {apple 10 banana 25}
restock stock apple
puts $stock(apple)
# => 11
```

Because array elements are variables, you can link to a single one with `upvar`, which you cannot do with a single dictionary entry.

In modern Tcl (8.5+ and 9.x), prefer `dict` for structured data that flows through procedures by value or needs nesting, and use `array` for local mutable tables and `env`.
