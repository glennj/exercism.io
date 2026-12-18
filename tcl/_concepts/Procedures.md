# Procedures

Procedures in Tcl are first-class commands created by calling `proc`:

```tcl
proc name {argList} {
    body
}
```

Because `proc` is an ordinary command rather than a compile-time declaration, defining a procedure executes at runtime and returns the empty string `""`.
If a command with the same `name` already exists, `proc` silently replaces it.

Each call to a procedure creates a fresh local variable scope for its parameters and any variables assigned inside its body.
(Detailed scoping rules and accessing outer variables are covered in [Variable Scope][variable-scope].)

## Parameter Lists

A procedure's `argList` is a Tcl list of parameter specifications, matched positionally from left to right.

### Required Parameters

A bare name in `argList` defines a required positional parameter.
Calling the procedure with fewer or more arguments than expected raises a `wrong # args` error:

```tcl
proc add {a b} {
    return [expr {$a + $b}]
}

puts [add 2 3]
# => 5
```

### Default Parameter Values

Wrapping a parameter specification in braces as a two-element list `{name default}` makes that parameter optional:

```tcl
proc pad_left {text width {fill " "}} {
    # Repeat while `$text` is shorter than `$width` (covered in loops)
    while {[string length $text] < $width} {
        set text "$fill$text"
    }
    return $text
}

puts [pad_left "42" 5]
# =>    42

puts [pad_left "42" 5 "0"]
# => 00042
```

Key rules and pitfalls for default values:

- **Static defaults**: The default value is evaluated as a literal string when `proc` runs, not as a Tcl expression on each call.
  Write `{items {}}` for an empty list default, or `{flag false}` for a boolean default.
- **Parameter ordering**: Tcl does not reject a required parameter after a defaulted one at definition time, but positional matching makes the earlier default unreachable:

```tcl
# Pitfall: `a` has a default, but `b` is required.
proc awkward {{a 1} b} {
    return "$a $b"
}

# Calling `awkward 10` fails with: wrong # args: should be "awkward ?a? b"
```

Always place optional parameters after all required parameters.

## Variadic Procedures (`args`)

If the **final** parameter in `argList` is named `args`, the procedure becomes variadic.
Any arguments remaining after earlier parameters are matched are collected into a single Tcl list bound to `args`:

```tcl
proc log {level args} {
    # `join` combines list elements into a string with a separator
    puts "\[$level\] [join $args { }]"
}

log INFO "Server" "started" "on" 8080
# => [INFO] Server started on 8080

log WARN
# => [WARN]
```

Important details about `args`:

- **Zero or more arguments**: When no extra arguments are supplied, `args` is bound to the empty list `{}`.
- **Position matters**: `args` is only special when it is the **last** item in `argList`.
  If you write `{a args b}`, `args` is treated as an ordinary required parameter.
- **No default value for `args`**: Giving `args` a default like `{args {1 2}}` is ignored -- `args` still behaves as a variadic collector and starts as `{}` when no arguments are passed.
- **Combining with defaults**: You can mix required parameters, defaulted parameters, and `args` in order:

```tcl
proc build_url {host {port 80} args} {
    set path [join $args "/"]
    return "http://$host:$port/$path"
}

puts [build_url "example.com"]
# => http://example.com:80/

puts [build_url "example.com" 8080 api v1 users]
# => http://example.com:8080/api/v1/users
```

## Returning Values

### Implicit vs. Explicit `return`

A procedure returns the result of the last command executed in its body.
An empty body `{}` returns `""`.

```tcl
proc square {n} {
    expr {$n * $n}
}

puts [square 6]
# => 36
```

Explicit `return` is preferred when exiting early or when the final command is a control-flow construct like `if` or `foreach` whose return value might otherwise be unclear.
Calling `return` with no arguments returns `""`.

### Early `return`

`return` immediately terminates the current procedure and passes its result back to the caller.
This works from inside nested conditionals and loops -- unlike `break`, which only exits the innermost loop, `return` exits the entire procedure:

```tcl
proc find_first_negative {values} {
    # `foreach` iterates over each element of `$values`
    foreach v $values {
        if {$v < 0} {
            return $v
        }
    }
    return 0
}

puts [find_first_negative {4 12 -3 7}]
# => -3
```

Note that `return` also accepts options such as `-code` and `-errorcode` for structured error signaling, which are covered in [Error Handling][error-handling].

## Runtime Inspection with `info`

Because procedures are runtime objects, Tcl's `info` command can inspect any procedure's signature and body.

You will rarely need this in everyday code.
It matters when you write code that works on other procedures without knowing their signatures in advance, for example:

- Generating a usage message straight from a procedure's definition, so it never goes stale.
- Wrapping a procedure with logging or timing while keeping its parameters and defaults.
- Rejecting a callback procedure with the wrong parameters when it is registered, rather than when it is later called.
- Checking in an interactive `tclsh` what is actually defined, after code has created or redefined procedures at runtime.

### `info args`

`info args procName` returns a list of the formal parameter names of `procName` in declaration order (including `args` if the procedure is variadic):

```tcl
proc configure {name {retries 3} args} {}

puts [info args configure]
# => name retries args
```

### `info default`

`info default procName argName varName` checks whether `argName` has a default value in `procName`:

- If `argName` has a default value, `info default` stores that value in `varName` and returns `1`.
- If `argName` does not have a default value, `info default` stores `""` in `varName` and returns `0`.

```tcl
# `foreach` iterates over each parameter name in the returned list
foreach param [info args configure] {
    if {[info default configure $param val]} {
        puts "$param has default: $val"
    } else {
        puts "$param is required (or variadic)"
    }
}
# => name is required (or variadic)
# => retries has default: 3
# => args is required (or variadic)
```

### `info body` and `info procs`

Two companion `info` subcommands are useful for debugging and metaprogramming:

- `info body procName` returns the literal body script of `procName`.
- `info procs ?pattern?` returns a list of defined procedure names in the current namespace, optionally filtered by a glob `pattern`.

[variable-scope]: https://exercism.org/tracks/tcl/concepts/variable-scope
[error-handling]: https://exercism.org/tracks/tcl/concepts/error-handling
