# Coroutines

Tcl's coroutines give you lightweight, single-threaded cooperative multitasking with full local state preservation across suspensions.

## Lifecycle of a Coroutine

`coroutine name command ?arg ...?` creates a new command `name` (in the current namespace unless qualified) and invokes `command ?arg ...?` inside a fresh coroutine execution context.

Execution runs until one of three things happens:

1. The coroutine calls `yield` or `yieldto`: the coroutine suspends, and `coroutine` returns whatever value was passed to that initial suspension (defaulting to `""` for a bare `yield`).
   A common idiom for stateful coroutines is to start with `yield [info coroutine]` so that `coroutine` returns the new coroutine's fully-qualified command name to its caller.
2. The coroutine body returns normally: `name` is deleted automatically, and the return value is returned to the caller that resumed it.
3. The coroutine raises an uncaught error: `name` is deleted automatically, and the error propagates to the caller.

Once a coroutine has finished, calling `name` again raises an `invalid command name` error.
To terminate a long-lived coroutine early, delete its command with `rename $name ""`.

## `yield` vs. `yieldto`

### `yield ?value?`

`yield ?value?` returns `value` (defaulting to `""`) to the caller that resumed the coroutine, and waits for the next invocation of `name ?arg?`:

- Resuming with `name` (0 arguments) makes `yield` evaluate to `""`.
- Resuming with `name $x` (1 argument) makes `yield` evaluate to `$x`.
- Passing more than 1 argument to a coroutine suspended at `yield` raises an error.

### `yieldto command ?arg ...?`

`yieldto command ?arg ...?` suspends the coroutine and immediately invokes `command ?arg ...?` in the caller's stack frame, returning that command's result to the caller:

```tcl
proc multiArgBody {} {
    set args [yieldto return -level 0 "ready"]
    while {1} {
        set args [yieldto return -level 0 [llength $args]]
    }
}

coroutine multi multiArgBody
puts [multi a b c]
# => 3
```

Unlike `yield`, `yieldto` accepts any number of arguments when the coroutine is resumed and returns them as a list (or `{}` when resumed with 0 arguments).
Tail-calling `return -level 0 ?value?` is the standard idiom when you want `yieldto` to return a value just like `yield ?value?` without causing the caller's enclosing procedure to return (which plain `return` with its default `-level 1` would do).

## Inspecting with `info coroutine`

`info coroutine` returns the fully-qualified command name of the currently executing coroutine, or `""` when called outside any coroutine:

```tcl
proc whoAmI {} {
    yield
    return [info coroutine]
}

puts [info coroutine]
# => ""
coroutine ::demo whoAmI
puts [::demo]
# => ::demo
```

Because a coroutine's command name is a valid Tcl command, `info coroutine` is useful when a coroutine needs to pass its own handle to another command (such as an `after` timer or callback).
