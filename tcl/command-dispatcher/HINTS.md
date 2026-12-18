# Hints

## General

- Prefix a variable or command substitution with `{*}` (with no space between `{*}` and the word) to expand its list elements into separate arguments.
- Avoid `eval`, which re-parses strings and can execute unintended substitutions.
- See the [Tcl Dodekalogue manual][tcl-man] (Rule 5) for full details on `{*}`.

## 1. Merge two lists

- Pass `{*}$first` and `{*}$second` to `list`.

## 2. Append multiple items

- `lappend` accepts multiple element arguments at the end, so `lappend baseList {*}$items` appends every element of `items` in one call.

## 3. Sort with optional flags

- Pass `{*}$options` before `$items` to `lsort`; when `options` is `{}` (empty), `{*}$options` expands to zero arguments.

## 4. Dispatch a command with an argument list

- Invoke `$cmd` directly in the command position and expand `$argList` after it with `{*}`.

## 5. Run a pre-built command-and-args list

- `{*}` also works on the command word itself: `[{*}$cmdSpec]` treats the first element as the command and the rest as its arguments.

[tcl-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/Tcl.html