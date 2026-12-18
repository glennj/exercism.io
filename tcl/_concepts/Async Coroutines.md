# Async Coroutines

Callback-driven code with `after` and `chan event` can quickly turn into deeply nested chains or state machines spread across multiple procedures.
Because a Tcl coroutine preserves its entire call stack across `yield`, it can act as a lightweight asynchronous task that suspends on event-loop callbacks and resumes seamlessly.

## Why Combine Coroutines and the Event Loop?

With plain callbacks, each step in an asynchronous workflow must schedule the next procedure and pass any state through arguments or global variables.
With an async coroutine, local variables and loops stay naturally in place across asynchronous waits:

```tcl
proc asyncSleep {ms} {
    after $ms [list [info coroutine]]
    yield
}

proc poll {label count intervalMs} {
    for {set i 1} {$i <= $count} {incr i} {
        lappend ::log "$label:$i"
        if {$i < $count} {
            asyncSleep $intervalMs
        }
    }
    incr ::remaining -1
}

set ::log {}
set ::remaining 2
coroutine p1 poll A 3 20
coroutine p2 poll B 2 30
while {$::remaining > 0} {
    vwait ::remaining
}
puts $::log
```

Both coroutines share the single-threaded event loop and interleave their steps without blocking one another.

## Resuming with `yieldto`

Instead of calling `after` and then `yield` separately, you can use `yieldto` to schedule the callback at the exact moment the coroutine suspends:

```tcl
proc asyncSleep {ms} {
    yieldto after $ms [list [info coroutine]]
}
```

`yieldto` suspends the coroutine first and then runs `after $ms [list [info coroutine]]` in the caller's context.
This guarantees the timer cannot fire before the coroutine is ready to be resumed, and it works cleanly even when `ms` is `0` or `idle`.

## Awaiting Channel Events Safely

When reading from a non-blocking channel inside a coroutine, register `[info coroutine]` as the `chan event` handler only when `gets` or `read` blocks, and clear it immediately after resuming:

```tcl
proc asyncReadLine {ch} {
    while {1} {
        set len [gets $ch line]
        if {$len >= 0} {
            return [list ok $line]
        }
        if {[eof $ch]} {
            return [list eof ""]
        }
        chan event $ch readable [list [info coroutine]]
        yield
        chan event $ch readable {}
    }
}
```

Clearing the `readable` handler after `yield` prevents the event loop from calling the coroutine again when it is suspended on some other event (such as an `after` timer).
If the coroutine is canceled early (for example, via `rename $coro ""`), clean up any pending `after` timer or `chan event` handler using `try ... finally`:

```tcl
proc safeSleep {ms} {
    set id [after $ms [list [info coroutine]]]
    try {
        yield
    } finally {
        after cancel $id
    }
}
```

Because deleting a coroutine unwinds its stack, the `finally` block runs and cancels the timer so it never fires for a deleted coroutine command.

## Common Pitfalls

- **Calling an async helper outside a coroutine**: `[info coroutine]` returns `""` when not inside a coroutine, so `after $ms [list [info coroutine]]` schedules an empty command and `yield` raises an error.
- **Using single-argument `after $ms`**: `after 100` sleeps synchronously and freezes the entire event loop; always pass a callback script (such as `[list [info coroutine]]`) and `yield`.
- **Forgetting to clear `chan event` handlers**: Leaving a `readable` or `writable` handler pointing at `[info coroutine]` causes unexpected resumes whenever the channel is ready while the coroutine is waiting on something else.
- **Forgetting `vwait`**: Scheduling a coroutine's first `after` callback without entering `vwait` causes a script to exit before the coroutine ever resumes.
