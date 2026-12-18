# Conditionals

Control flow in Tcl is built out of ordinary commands rather than reserved keywords.
`if` and `switch` take scripts in braced arguments and evaluate only the chosen branch, while `expr` provides the `?:` ternary operator for value-level branching.

## `if` / `elseif` / `else`

The full form of `if` is:

```tcl
if expr1 ?then? body1 ?elseif expr2 ?then? body2 ...? ?else bodyN?
```

`then` and `else` are optional noise words; idiomatic Tcl omits `then` and includes `else`:

```tcl
proc classify_temp {celsius} {
    if {$celsius <= 0} {
        return "freezing"
    } elseif {$celsius < 20} {
        return "cool"
    } elseif {$celsius < 30} {
        return "warm"
    } else {
        return "hot"
    }
}
```

### Command-Syntax Pitfalls

Because `if` is parsed under Tcl's standard command rules, newlines terminate the command unless suppressed by braces or a trailing backslash:

```tcl
# Valid: braces keep the command on one logical line
if {$ok} {
    puts "yes"
} else {
    puts "no"
}

# Syntax error: newline after '}' ends the `if` command,
# leaving `else` as an unknown command on the next line
if {$ok} {
    puts "yes"
}
else {
    puts "no"
}
```

Always brace the condition expression (`if {$x > 0}`), just as you brace `expr {...}`.
Unbraced conditions undergo an extra round of substitution before `expr` parses them, which causes bugs with strings containing spaces or `$`.

Because `if` and `elseif` already evaluate their condition argument with `expr`, you never need `[expr {...}]` inside a condition:

```tcl
# Redundant: `if` already evaluates the condition as an expression
if {[expr {3 + 4}] == 7} {
    puts "seven"
}

# Idiomatic: write the expression directly in the condition
if {3 + 4 == 7} {
    puts "seven"
}
```

### Return Value of `if`

`if` is an expression-like command that returns the result of the executed body script.
If no condition is true and there is no `else` branch, `if` returns the empty string `""`:

```tcl
set msg [if {$flag} { expr {"enabled"} } else { expr {"disabled"} }]
```

The one-line form above only demonstrates the return value.
Writing an `if` command on one line is not good style: spread it over multiple lines, or use the `?:` operator to choose between two values.

## `switch`

`switch` compares a target string against a sequence of patterns and evaluates the body of the first match:

```tcl
switch ?options? string pattern body ?pattern body ...?
switch ?options? string {pattern body ?pattern body ...?}
```

### Matching Modes and `--`

| Option | Behavior |
| --- | --- |
| `-exact` | Exact string equality (default) |
| `-glob` | Glob pattern matching (`*`, `?`, `[chars]`, `\`) |
| `-regexp` | Regular expression matching |
| `-nocase` | Case-insensitive comparison (combines with `-exact`, `-glob`, or `-regexp`) |
| `--` | Marks the end of options |

Always include `--` before the target value whenever the value is a variable or could start with `-`:

```tcl
set delta -1

# Without `--`, `-1` is rejected as an unknown option!
switch -- $delta {
    -1      { puts "decrease" }
    0       { puts "unchanged" }
    1       { puts "increase" }
    default { puts "other" }
}
# => decrease
```

### Braced Block vs. Separate Arguments

In the single braced-block form, Tcl's parser sees one list argument, so `$var` and `[cmd]` are **not** substituted inside the patterns:

```tcl
set target "admin"
set role "admin"

# Braced block: `$target` is compared literally as the 7-character string "$target"
switch -- $role {
    $target { puts "matched literal" }
    default { puts "no match" }
}
# => no match

# Separate arguments: `$target` is substituted before `switch` runs
switch -- $role \
    $target { puts "matched variable" } \
    default { puts "no match" }
# => matched variable
```

Use the braced-block form when patterns are static literals (it is cleaner), and separate arguments when patterns come from variables or commands.

### Fall-Through (`-`) and `default`

A body consisting of a single hyphen `-` tells `switch` to fall through and execute the body of the next pattern:

```tcl
switch -- $day {
    Sat -
    Sun { puts "weekend" }
    default { puts "weekday" }
}
```

`default` is only a catch-all when it appears as the **last** pattern.
If `default` appears earlier in the list, it matches only the literal string `"default"`.

### Comments Inside `switch` Blocks

A `#` at the start of a pattern position inside a braced `switch` block is **not** a comment -- `switch` treats the block as a flat list of `pattern body` pairs, so `#` is parsed as a pattern!

```tcl
set mode slow

# Bad: `#` and `handle` are read as a pattern and its body,
# as are `the` and `fast`, and so on
switch -- $mode {
    # handle the fast case
    fast { puts 1 }
    slow { puts 0 }
}
# => error: extra switch pattern with no body
```

Put comments either before `switch` or inside a body script:

```tcl
switch -- $mode {
    fast {
        # Comments inside a body are fine
        return 1
    }
    slow {
        return 0
    }
}
```

### Capturing Regex Matches in `switch`

When using `-regexp`, `-matchvar varName` stores the full match and any capture groups in `varName`, and `-indexvar varName` stores their `{start end}` index pairs:

```tcl
switch -regexp -matchvar m -- "v9.1" {
    {^v(\d+)\.(\d+)$} {
        # Unpack the matched list into variables (covered in the lists concept)
        lassign $m full major minor
        puts "major=$major minor=$minor"
    }
}
# => major=9 minor=1
```

## Ternary Operator `?:` in `expr`

Inside `expr {...}`, `condition ? expr1 : expr2` evaluates `condition`, then evaluates and returns **only** `expr1` if true or `expr2` if false:

```tcl
set count 0
set label [expr {$count == 0 ? "none" : $count}]
# => none
```

### Short-Circuiting and Precedence

`?:` short-circuits, so the untaken branch is never evaluated (safe for guarding division by zero or invalid indices):

```tcl
set denom 0
set ratio [expr {$denom != 0 ? 100.0 / $denom : 0.0}]
# => 0.0
```

`?:` has the lowest precedence of all `expr` operators.
A `?:` in the false branch needs no parentheses, so you can chain conditions like `if` / `elseif` / `else`:

```tcl
set grade [expr {
    $score >= 90 ? "A" :
    $score >= 80 ? "B" :
    $score >= 70 ? "C" : "F"
}]
```

Remember that `expr` requires quotes around string literals (`"A"`, `"none"`), whereas `if` and `switch` bodies are ordinary Tcl scripts.
