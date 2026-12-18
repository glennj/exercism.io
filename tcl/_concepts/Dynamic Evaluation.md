# Dynamic Evaluation

Tcl's homoiconic design -- where scripts and data share the same string/list representation -- makes metaprogramming straightforward, provided you control **when** substitution happens.

## `subst` Flags and Semantics

`subst` accepts three flags that disable specific phases of Tcl substitution:

- `-nocommands` -- disables `[...]` command substitution.
- `-novariables` -- disables `$var` variable substitution.
- `-nobackslashes` -- disables `\n`, `\t`, `\$`, `\[`, and other backslash escapes.

```tcl
set x 42
puts [subst -nocommands -nobackslashes {val=$x, literal=\n [ok]}]
# => val=42, literal=\n [ok]
```

Notice two subtle behaviors of `subst`:

1. Unlike `eval`, `subst` evaluates in the current scope and returns a single substituted string; it does not split the result into words or invoke it as a command.
2. If a command inside `[...]` executes `return -code break` or `return -code continue`, `subst` stops substituting and returns either the partial result (for `break`) or skips the current substitution (for `continue`).

## `eval` vs. `{*}`

`eval arg ?arg ...?` joins all arguments with a single space and passes the result to the Tcl parser.
When you already have a command and its arguments in a list `cmdList`, `{*}$cmdList` is both faster and cleaner than `eval $cmdList`:

- `eval $cmdList` converts `cmdList` to a string and re-parses it as a script; if `cmdList` was built with string concatenation instead of `list`, any metacharacters (`$`, `[...]`, `;`, `\n`) inside user data become executable code.
- `{*}$cmdList` expands the list elements directly at the command-word level without stringification or re-parsing.

When you genuinely need to build a script that will be passed to `eval`, `uplevel`, `after`, or `interp eval`, **always** construct each command with `list`:

```tcl
proc makeSetter {varName value} {
    return [list set $varName $value]
}

set script [makeSetter msg "hello; \[error oops\]"]
eval $script
puts $msg
# => hello; [error oops]
```

## Preventing Double Substitution

Double substitution happens whenever a value is substituted once when constructing a command string and a second time when `eval`, `uplevel`, `expr`, or `after` parses that string:

```tcl
# Vulnerable pattern:
# uplevel 1 "set $varName $userInput"

# Safe pattern:
# uplevel 1 [list set $varName $userInput]
```

Rule of thumb:

- Use `list` to assemble dynamic commands.
- Use `subst -nocommands` (and `-nobackslashes` when appropriate) for text templates.
- Brace `{...}` around `expr`, `if`, and `while` expressions.
- Use `{*}` instead of `eval` to unpack argument lists.
