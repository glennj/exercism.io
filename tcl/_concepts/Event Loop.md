# Event Loop

Tcl's event loop provides cooperative, single-threaded concurrency for timers, non-blocking channels, and network I/O.
Because only one callback runs at a time and runs to completion before the next event is dispatched, shared state never faces race conditions or requires locks.

## Timers with `after`

### Asynchronous vs. Blocking `after`

`after` has two very different behaviors depending on how many arguments you pass:

- `after ms script ?script ...?` schedules a callback to run after `ms` milliseconds and returns an `after#N` timer ID immediately.
- `after ms` (with no script) pauses the entire interpreter for `ms` milliseconds **without** servicing the event loop.

Always use the callback form in event-driven programs so other timers and channel events keep running.

### `after idle`, `after cancel`, and `after info`

- `after idle script` schedules `script` as an idle callback, which runs when the event queue is empty.
- `after cancel id` cancels a scheduled timer or idle callback; canceling an ID that has already run is harmless.
- `after info ?id?` returns a list of all pending timer IDs (or the `{script type}` details for a specific `id`).

If you pass multiple arguments to `after ms arg1 arg2 ...`, Tcl concatenates them with spaces (like `concat`) before evaluating at global scope.
Use `list` (for example, `after 50 [list myHandler $arg]`) or `apply` to avoid double-substitution bugs when passing dynamic values.

## Entering the Event Loop with `vwait`

`vwait varName` processes timer and channel events until the global variable `varName` is written to (even if written with the same value):

```tcl
set ::status "waiting"
after 10 {set ::status "ready"}
vwait ::status
```

Keep two rules in mind when using `vwait`:

- `varName` must be a global or namespace-qualified variable; a procedure-local variable cannot be watched by `vwait`.
- Avoid nesting `vwait` calls inside callbacks whenever possible, because an inner `vwait` cannot return until its own variable changes, which can delay outer `vwait` loops unexpectedly.

## Non-Blocking Channels and `chan event`

### Configuring Non-Blocking Mode

By default, channels are blocking: `read` or `gets` waits until data arrives or EOF is reached.
Calling `chan configure $ch -blocking 0` switches the channel to non-blocking mode so read and write calls return immediately with whatever data is currently available.

When `gets $ch line` returns `-1` on a non-blocking channel, two cases are possible:

- `[eof $ch]` is `1`: the channel reached end-of-file.
- `[chan blocked $ch]` is `1`: data is not yet available (or only a partial line arrived); the event loop will fire `readable` again when more bytes arrive.

### Registering and Clearing `chan event`

`chan event channel readable ?script?` and `chan event channel writable ?script?` register callbacks that run at global scope whenever `channel` is ready:

```tcl
proc readLine {ch} {
    if {[gets $ch line] >= 0} {
        lappend ::lines $line
    } elseif {[eof $ch]} {
        chan event $ch readable {}
        close $ch
        set ::done 1
    }
}
```

Always clear the handler (`chan event $ch readable {}`) or `close $ch` when `[eof $ch]` becomes `1`.
Because EOF is always "readable", leaving a `readable` handler attached after EOF causes the event loop to invoke the callback repeatedly in a tight CPU spin.

Similarly, only attach a `writable` handler while you actually have buffered data to write, and clear it once the output queue is empty.
