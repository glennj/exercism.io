# Hints

## General

- `dict for` and `dict map` take a list of two variable names in braces (such as `{player score}`), a dictionary **value** (`$board`), and a body script in braces.
- The `script` form of `dict filter` takes the same three arguments.
- See the [Dictionary Iteration concept][concept-dict-iteration] and the [Tcl 9.0 `dict` manual][tcl-dict] for details.

## 1. Format the score board

- `dict for` visits the pairs in insertion order, so building your list as you iterate keeps that order.
- `lappend` takes the name of a list variable (without `$`).

## 2. Apply a Monday bonus

- `dict map` builds the new dictionary for you: the value of the body's last command becomes the new value for each key.
- Use `expr` inside the body to do the arithmetic.

## 3. List active players

- Inside a `dict for` body, `continue` skips the rest of the current iteration.

## 4. Find the first player below a minimum

- Inside a `dict for` body, `break` stops the loop.
- Remember to set a result variable before the loop, so you return an empty string when nothing matches.

## 5. Keep the top players

- `dict filter` has a `script` form that keeps the pairs for which the body is true.
- The body must end with a true or false value, such as the result of `expr`.
- The body can read the variables of your procedure, such as `minimum`.

[concept-dict-iteration]: https://exercism.org/tracks/tcl/concepts/dictionary-iteration
[tcl-dict]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/dict.html