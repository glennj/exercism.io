# Hints

## General

- Always pass an explicit level (`upvar 1 $varName local`) so Tcl does not confuse a variable name with a stack level.
- See the [Tcl `upvar` manual][upvar-man], [Tcl `global` manual][global-man], and [Tcl `info` manual][info-man] for full details.

## 1. Increment a caller's variable in place

- Link the caller's variable name to a local alias with `upvar` so you can modify it in place.
- Remember that `incr` updates a variable and returns its new value.

## 2. Swap two caller variables

- Remember that `upvar` can link multiple caller variables in a single call by passing multiple `otherVar myVar` pairs.
- Use a temporary local variable -- or `lassign` -- to swap the two values.

## 3. Ensure a default value for a caller variable

- Link the caller's variable to a local alias with `upvar`, then use `info exists` to check whether it already has a value before setting the default.

## 4. Update a global counter

- Use `global` to bring `callCounter` into the procedure's scope.
- Check with `info exists` to initialize it to `0` on first use before incrementing it with `incr`.

## 5. Check whether a command exists

- `info commands $cmdName` returns a non-empty value if the command exists, or `""` if it does not.
- Compare the result against `""` with `expr {... ne ""}`.

## 6. Inspect the current call stack depth

- Call `info level` with no arguments.

[upvar-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/upvar.html
[global-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/global.html
[info-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/info.html