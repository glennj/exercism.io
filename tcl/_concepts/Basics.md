# Basics

Tcl is built around a single core idea: everything is a command.
Whether you are assigning a variable, printing output, or defining a function, you are invoking a command with arguments.

## Command Syntax

A Tcl script consists of one or more commands separated by newlines or semicolons (`;`).
Each command is a sequence of words separated by whitespace:

```tcl
command arg1 arg2 arg3
```

The first word is the command name, and the remaining words are passed to it as arguments.
Commands are evaluated left to right, and every command returns a result (an empty string if it has nothing meaningful to return).

To use the result of one command as an argument to another, wrap it in square brackets `[...]`:

```tcl
set sum [expr {1 + 2 + 3}]
```

## Variables with `set`

The `set` command creates or updates a variable and returns the new value:

```tcl
set count 10
```

Calling `set` with a single argument reads and returns the variable's current value without modifying it:

```tcl
set count
# => 10
```

In everyday code, the `$` prefix is shorthand for reading a variable:

```tcl
set greeting "Welcome"
puts $greeting
```

Tcl is dynamically typed, and variables do not need to be declared before they are assigned.

## Printing with `puts`

The `puts` command writes a string to standard output (or to a specified I/O channel) followed by a newline:

```tcl
puts "Ready."
```

Pass the `-nonewline` flag to omit the trailing newline:

```tcl
puts -nonewline "Loading..."
```

Note that `puts` takes a single string argument (plus optional channel and `-nonewline` flag).
Passing multiple unquoted words like `puts hello world` will fail because Tcl treats `hello` as the channel name and `world` as the string.
You will learn more about I/O channels in a later concept.

## Procedures with `proc` and `return`

Tcl uses the term "procedure" where other languages use a term like function or subroutine.
Define a procedure using the `proc` command:

```tcl
proc add {a b} {
    return [expr {$a + $b}]
}
```

A `proc` call takes three arguments:

1. The procedure name (`add`).
2. The parameter list (`{a b}`).
3. The procedure body (`{ ... }`).

Parameter names are separated by spaces, not commas.
A procedure with no parameters still needs an empty parameter list, written as `{}`:

```tcl
proc version {} {
    return "1.0"
}

proc full_name {first last} {
    return "$first $last"
}
```

Variables created inside a procedure are local to that procedure by default.

### Implicit vs. Explicit `return`

A procedure returns the value of the last command it executes.
These two definitions behave identically:

```tcl
proc double_explicit {n} {
    return [expr {$n * 2}]
}

proc double_implicit {n} {
    expr {$n * 2}
}
```

Use `return` when exiting a procedure early or when you want to make the returned value clear to readers.
Calling `return` with no arguments returns an empty string.

## Arithmetic with `expr`

Tcl does not evaluate mathematical expressions directly: as with everything else in Tcl, arithmetic is done by a command.
That command is `expr`.
Wrap the expression in braces (`{...}`) so Tcl evaluates it cleanly:

```tcl
set sum [expr {1 + 2 + 3}]
```

## Interactive Shell Versus Scripts

When run interactively, `tclsh` prints the result of every command you type.
A script run from a file does not: the result of a command is discarded unless the script prints it with `puts`.
Code that "works in the shell" but shows no output as a script usually needs `puts [command]`.

## Comments

In Tcl, `#` is not a special syntax token everywhere -- it is a comment only when it appears where Tcl expects a command name.

```tcl
# Full-line comment.
set x 1 ;# Inline comment (valid because ";" is the command separator).
```

A common pitfall is placing `#` directly after an argument without a semicolon:

```tcl
set x 1 # Error: "#" and every word after it become arguments to "set".
```
