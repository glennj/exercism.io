# About Uplevel and Control Structures

Tcl has no special syntax for control-flow statements: `if`, `while`, `for`, `foreach`, and `try` are all commands that receive script blocks as string arguments and evaluate them.
With `uplevel`, `return -options`, and `tailcall`, user-defined procedures have the same power as built-in control structures.

## How `uplevel` Works

```text
uplevel ?level? arg ?arg ...?
```

`uplevel` evaluates a script in the variable and stack context of an enclosing frame:

- **Relative levels**: `1` (the default) is the immediate caller, `2` is the caller's caller, and `0` is the current frame.
- **Absolute levels**: `#0` is the global top-level frame, `#1` is the first procedure frame below top level, and so on.

Always pass the level explicitly (`uplevel 1 $body`) rather than relying on the default.
If you omit `level` and `$body` happens to start with an integer or `#`, `uplevel` will parse that first token as the level instead of part of the script.

### Multiple Arguments vs. Single Script

When `uplevel` receives a single script argument (`uplevel 1 $body`), it evaluates `$body` directly.
When it receives multiple arguments (`uplevel 1 cmd $arg1 $arg2`), it joins them together with spaces and evaluates the resulting string.
Because string concatenation can re-parse special characters inside `$arg1`, pass a single braced script or build a command list with `list`:

```tcl
proc invoke_in_caller {cmd arg} {
    uplevel 1 [list $cmd $arg]
}
```

## Return Codes and `return -options`

Every Tcl script evaluation produces a status code:

| Code | Name | Meaning |
| :--- | :--- | :--- |
| `0` | `ok` | Normal completion |
| `1` | `error` | Error raised (`error`, `throw`, or `return -code error`) |
| `2` | `return` | Caller executed `return` inside the block |
| `3` | `break` | Caller executed `break` inside the block |
| `4` | `continue` | Caller executed `continue` inside the block |
| Other integer | (custom) | Custom signal from `return -code <n>`; propagate intact to the caller |

When `uplevel` evaluates a caller's script that executes `return`, `catch` captures code `2` with `-code 0 -level 1` in the options dictionary.
Because `-level 1` means "apply `-code 0` when returning from the current procedure", calling `return -options $opts $result` without adjusting `-level` would only return from the wrapper `proc` itself, not from the caller.
Similarly, `break` (`3`) and `continue` (`4`) are captured with `-level 0`, which would trigger an `"invoked outside of a loop"` error at the wrapper's boundary unless `-level` is incremented.

To make a wrapper `proc` transparent to `return`, `break`, `continue`, and `error`, increment `-level` whenever `$code != 0`:

```tcl
proc run_block {body} {
    set code [catch {uplevel 1 $body} result opts]
    if {$code != 0} {
        dict incr opts -level
    }
    return -options $opts $result
}

proc caller_demo {x} {
    run_block {
        if {$x < 0} {
            return "negative"
        }
    }
    return "non-negative"
}

puts [caller_demo -3]
# => negative
```

Incrementing `-level` by `1` shifts the target frame outward by one call level, so `return -options $opts $result` delivers `return`, `break`, `continue`, or `error` to `run_block`'s caller with all metadata (`-errorcode`, `-errorinfo`) preserved.

### Custom Loops and `break` / `continue`

When writing a custom loop command, you want `break` and `continue` in the loop body to control **your** loop, while `return` and `error` propagate out to the caller:

```tcl
proc do_until {body condition} {
    while {1} {
        set code [catch {uplevel 1 $body} result opts]
        if {$code == 3} {
            # break: exit do_until
            break
        } elseif {$code != 0 && $code != 4} {
            # error (1), return (2), or custom code: propagate
            dict incr opts -level
            return -options $opts $result
        }
        if {[uplevel 1 [list expr $condition]]} {
            break
        }
    }
}
```

Notice that `code == 4` (`continue`) falls through to check the loop condition and continue to the next iteration, while `code == 3` (`break`) exits `do_until` without letting `break` escape into any outer loop.

### Resource Wrappers with `try ... finally`

For non-looping wrappers that only need guaranteed cleanup, `try ... finally` is cleaner than `catch`:

```tcl
proc with_section {label body} {
    puts "start $label"
    try {
        uplevel 1 $body
    } finally {
        puts "end $label"
    }
}
```

`try ... finally` guarantees that cleanup runs on normal completion and on errors, while if you also need `return`, `break`, or `continue` inside `body` to propagate across the wrapper `proc`, use `catch` with `dict incr opts -level` and `return -options $opts $result`.

## Tail-Call Optimization with `tailcall`

```text
tailcall command ?arg ...?
```

`tailcall` tears down the current procedure's stack frame and immediately invokes `command` in its place, returning `command`'s result directly to the caller.

This gives two major benefits:

1. **Constant stack space**: Tail-recursive procedures can run for millions of iterations without hitting Tcl's recursion limit (`interp recursionlimit`).
2. **Frame transparency**: A wrapper procedure that ends with `tailcall` disappears from the call stack before `command` runs, so `upvar 1` and `uplevel 1` inside `command` see the original caller's frame instead of the wrapper's frame.

```tcl
proc dispatch {op a b} {
    switch -- $op {
        add { tailcall ::tcl::mathop::+ $a $b }
        mul { tailcall ::tcl::mathop::* $a $b }
        default { error "unknown op: $op" }
    }
}
```

### `tailcall` Caveats

- `tailcall` only works inside a `proc`, lambda (`apply`), or TclOO method; calling it at top level raises an error.
- `tailcall` returns immediately from the enclosing procedure, so any code after `tailcall` in the same block is never executed.
- Do not rely on `tailcall` inside a `try ... finally` block if the tail-called command depends on resources managed by `finally`, because `finally` runs before the tail-called command executes.
