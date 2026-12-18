# Custom Control Flow

Welcome to Custom Control Flow on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Uplevel and Control Structures

In Tcl, control structures like `if`, `while`, and `foreach` are ordinary commands that take script blocks as arguments.
Using `uplevel`, you can write your own control-flow commands -- such as resource wrappers, retry helpers, and custom loops -- that evaluate caller-supplied scripts directly in the caller's stack frame.

### Evaluating Scripts in an Enclosing Frame (`uplevel`)

`uplevel ?level? arg ?arg ...?` evaluates a script in an enclosing call frame rather than the current procedure's local frame.
Any variables read or written by the script belong to that target frame:

```tcl
proc run_twice {body} {
    uplevel 1 $body
    uplevel 1 $body
}

set count 0
run_twice {
    incr count
}
puts $count
# => 2
```

Because `run_twice` passes `1`, `$body` runs in the caller's frame where `count` lives.
Always specify an explicit level (usually `1` for the immediate caller, or `#0` for the global frame) so a script starting with a number is not misinterpreted as a level.

### Building Resource Wrappers

Combining `uplevel` with `try ... finally` lets you build `with`-style resource wrappers that guarantee cleanup even when the body raises an error or returns early:

```tcl
proc with_env {varName tempValue body} {
    upvar 1 $varName target
    set hadOld [info exists target]
    if {$hadOld} {
        set oldValue $target
    }
    set target $tempValue
    try {
        uplevel 1 $body
    } finally {
        if {$hadOld} {
            set target $oldValue
        } else {
            unset target
        }
    }
}

set mode "production"
with_env mode "test" {
    puts "inside: $mode"
}
puts "outside: $mode"
# => inside: test
# => outside: production
```

### Handling `break`, `continue`, and `return`

Every Tcl script exits with a numeric return code: `0` (`ok`), `1` (`error`), `2` (`return`), `3` (`break`), or `4` (`continue`).
When a caller puts `return`, `break`, or `continue` inside a script passed to `uplevel`, your custom command may need to decide whether to handle that code locally or propagate it outward.

Use `catch {uplevel 1 $body} result opts` to capture both the result and the return options dictionary (`-code`, `-level`, `-errorinfo`, and so on):

```tcl
proc repeat {n body} {
    for {set i 0} {$i < $n} {incr i} {
        set code [catch {uplevel 1 $body} result opts]
        switch -- $code {
            0 - 4 {
                # 0 = ok, 4 = continue: proceed to next iteration
            }
            3 {
                # 3 = break: exit this custom loop cleanly
                break
            }
            default {
                # 1 = error, 2 = return, or other codes: propagate to caller
                dict incr opts -level
                return -options $opts $result
            }
        }
    }
}
```

Because `opts` is a key-value dictionary (covered in detail in the dictionaries concept), `dict incr opts -level` adds `1` to its `-level` entry.
You need to increment `-level` whenever `$code` is non-zero (`1`, `2`, `3`, `4`, or a custom code) and you want that signal to take effect in the caller's frame rather than inside your wrapper procedure:

- For `return` (`2`), `catch` captures `-code 0 -level 1`; without incrementing `-level`, `return -options $opts $result` would only return from `repeat`, not from `repeat`'s caller.
- For `break` (`3`), `continue` (`4`), and `error` (`1`), `catch` captures `-level 0`; incrementing `-level` to `1` tells `return -options $opts $result` to exit the wrapper cleanly and trigger the `break`, `continue`, or `error` in the caller's scope.
- For `0` (`ok`), do **not** increment `-level`, so the wrapper returns `$result` normally.

### Tail-Call Optimization (`tailcall`)

`tailcall command ?arg ...?` replaces the current procedure's stack frame with a call to `command` and returns immediately from the enclosing procedure.
Because it reuses the current stack frame instead of pushing a new one, `tailcall` prevents stack overflow in tail-recursive procedures and keeps wrapper commands transparent to `upvar 1` and `uplevel 1`:

```tcl
proc countdown {n {acc {}}} {
    if {$n <= 0} {
        return $acc
    }
    lappend acc $n
    tailcall countdown [expr {$n - 1}] $acc
}

puts [countdown 5]
# => 5 4 3 2 1
```

## Instructions

You are building a small toolkit of custom control-flow commands in Tcl.
Each procedure evaluates caller-supplied scripts in the caller's stack frame, handles return codes cleanly, or eliminates stack growth with `tailcall`.

## 1. Run a block with temporary state

Implement `with_temp_state {varName tempValue body}` to temporarily set `varName` in the caller's frame to `tempValue`, evaluate `body` in the caller's frame, and restore `varName` afterward:

- If `varName` existed before the call, restore its original value when `body` finishes.
- If `varName` did not exist before the call, unset it when `body` finishes.
- Always restore or unset `varName`, even if `body` raises an error or executes `return`, `break`, or `continue`.
- Return `body`'s result on normal completion, and propagate errors, `return`, `break`, and `continue` to the caller.

```tcl
set mode "prod"
with_temp_state mode "debug" {
    # $mode is "debug" here
}
# $mode is "prod" again
```

## 2. Retry a failing block

Implement `retry {maxAttempts body}` to evaluate `body` in the caller's frame up to `maxAttempts` times:

- If `maxAttempts` is less than `1`, raise an error with the message `"maxAttempts must be at least 1"`.
- If `body` completes normally, return its result immediately without further attempts.
- If `body` raises an error (`error`, `throw`, or `return -code error`), retry until an attempt succeeds or `maxAttempts` attempts have failed, then re-throw the last error (preserving its options such as `-errorcode`).
- If `body` executes `return`, `break`, or `continue`, propagate it immediately without retrying.

```tcl
set attempts 0
retry 3 {
    incr attempts
    if {$attempts < 2} {
        error "not ready"
    }
    set out "ready"
}
# => "ready" (after 2 attempts)
```

## 3. Implement a post-test `repeat_until` loop

Implement `repeat_until {body condition}` to evaluate `body` in the caller's frame at least once, repeating until `condition` (an expression) evaluates to true in the caller's frame:

- Evaluate `body` first, then check `condition` in the caller's frame.
- If `body` executes `break`, exit `repeat_until` cleanly without running further iterations.
- If `body` executes `continue`, skip the remainder of `body` for that iteration and proceed to check `condition`.
- If `body` raises an error or executes `return`, propagate it immediately to the caller.

```tcl
set count 0
repeat_until {
    incr count
} {$count >= 3}
# $count is now 3
```

## 4. Compute a tail-recursive sum with `tailcall`

Implement `sum_tail {n {acc 0}}` to compute `acc + 1 + 2 + ... + n` using `tailcall` so large values of `n` run in constant stack space:

- When `n <= 0`, return `acc`.
- Otherwise, tail-call `sum_tail` with `n - 1` and `acc + n`.

```tcl
sum_tail 10
# => 55
sum_tail 5000
# => 12502500
```

## Source

### Created by

- @glennj