# Variables

Tcl separates **variables** (named storage locations) from **values** (the data they hold).
Unlike statically typed languages, Tcl variables have no type declarations.
Any variable can hold a number, a word, a multi-line template, or a structured list, because every Tcl value has a string representation.

## Passing a Value (`$var`) vs. Passing a Name (`var`)

Tcl has no special "reference" syntax or assignment operator.
Instead, every command takes plain words:

- Write `$var` when the command needs the **value** stored in `var`.
- Write `var` (without `$`) when the command needs the **name** of the variable to read, mutate, or delete it.

```tcl
set status "ok"
append status "!"
puts $status
# => ok!
```

A common pitfall for newcomers is passing `$status` to a mutating command such as `append` or `unset`:

```tcl
set status "ok"
# Wrong: this tries to append "!" to a variable named "ok", not "status"
append $status "!"
```

Because `$status` expands to `"ok"` before `append` runs, `append` creates or modifies a separate variable named `ok` rather than `status`.

## `set`: Write, Read, and Indirect Lookup

`set` has two forms:

- `set varName value` creates `varName` (if needed), stores `value`, and returns `value`.
- `set varName` reads and returns the current value of `varName` (raising an error if `varName` does not exist).

The 1-argument form is especially useful when the variable name is computed dynamically.
Tcl's single-pass parser does not re-evaluate `$` inside `$`, so `$$key` produces a literal `$` followed by the value of `key` rather than a double dereference:

```tcl
set env_prod "https://api.example.com"
set env_dev "http://localhost:8080"

set target "env_dev"
puts [set $target]
# => http://localhost:8080
```

You can also inspect or mutate variables whose names contain spaces or punctuation by quoting the name with braces or `${...}`:

```tcl
set {user name} "Grace"
puts ${user name}
# => Grace
```

## `append`: In-Place String Concatenation

`append varName ?value ...?` concatenates zero or more values directly onto the end of `varName`, updates `varName`, and returns the resulting string:

~~~~exercism/note
In Tcl documentation and man pages, optional arguments are surrounded by question marks (`?...?`) rather than brackets -- you will see this convention throughout Tcl's manual pages (such as `?-nocomplain?` in `unset` below).
~~~~

```tcl
set buffer "Header:"
append buffer " A" ", B"
puts $buffer
# => Header: A, B
```

Key behaviors of `append`:

- **Creates missing variables**: If `varName` does not exist yet, `append` initializes it to the concatenation of the given values.
- **No automatic separator**: Values are joined directly with no spaces inserted between them.
- **Performance**: `append var $chunk` updates the variable in place without copying the entire string on every step, making repeated concatenation much faster than `set var "$var$chunk"` on large strings.

## `unset`: Deleting Variables

`unset ?-nocomplain? ?--? ?name ...?` deletes one or more variables from the current scope and returns an empty string (`""`).

```tcl
set a 1
set b 2
unset a b
```

By default, `unset` raises an error if any named variable does not exist, and stops before deleting any remaining names listed after the missing one.
Use `-nocomplain` to ignore missing variables safely:

```tcl
unset -nocomplain maybe_exists also_optional
```

If you ever need to delete a variable whose literal name begins with `-` (such as `-nocomplain`), place `--` before the variable name to mark the end of options:

```tcl
set -nocomplain "odd name"
unset -- -nocomplain
```

## `const`: Read-Only Bindings in Tcl 9

Tcl 9 introduces the `const` command to bind a variable name to a value that cannot be changed or removed:

```tcl
proc circle_area {radius} {
    const PI 3.141592653589793
    return [expr {$PI * $radius * $radius}]
}
```

Key rules for `const`:

- **Immutable binding**: Mutating or deleting commands (`set` with 2 arguments, `append`, `unset`, and other mutating commands introduced later) fail with an error if targeted at a constant.
- **Scope and lifetime**: `const` defines a variable in the current local scope (such as a procedure) and is automatically cleaned up when that scope exits.
- **Simple variable names only**: `const` only accepts plain local variable names (it rejects qualified or structured names introduced in later concepts).
- **Existing variables**: Calling `const` on an existing non-constant variable raises an error.
- **Idempotency**: Calling `const` again on an existing constant succeeds as a no-op and keeps the original value.
- **Return value**: `const` returns an empty string (`""`).
