# About

A **coroutine** is a function whose execution can be suspended and resumed.
While it is paused, a coroutine remembers its local variables and its place in any function calls.

Coroutines let several tasks take turns, which is called **cooperative** multitasking.
Only one coroutine runs at a time, until it yields or finishes.
Nothing interrupts it, and nothing runs in parallel.

## The life of a coroutine

`coroutine.create` takes a function and returns a new coroutine in the `"suspended"` state.
The built-in `type` function, which names a value's type, calls it a `"thread"`, although coroutines do not run in parallel.

```moonscript
co = coroutine.create ->
  coroutine.yield 1
  2

type co                -- "thread"
coroutine.status co    -- "suspended"
coroutine.resume co    -- true, 1
coroutine.resume co    -- true, 2
coroutine.status co    -- "dead"
coroutine.resume co    -- false, "cannot resume dead coroutine"
```

`coroutine.status` returns one of these:

| Status | Meaning |
| --- | --- |
| `"suspended"` | not started yet, or paused at a `yield` |
| `"running"` | currently running |
| `"normal"` | waiting for another coroutine that it resumed |
| `"dead"` | finished, closed, or stopped by an error |

## Passing values both ways

`resume` and `yield` can each carry any number of values.

- Arguments to the first `resume` become the function's parameters.
- Arguments to `yield` become extra return values of `resume`.
- Arguments to a later `resume` become the return values of the paused `yield`.
- The function's own return values come out of the final `resume`.

```moonscript
co = coroutine.create (a, b) ->
  c = coroutine.yield a + b       -- sends out 3; c is set by the next resume
  d, e = coroutine.yield c * 2    -- sends out 20; d and e are set by the next resume
  "got #{d} and #{e}"

coroutine.resume co, 1, 2       -- true, 3
coroutine.resume co, 10         -- true, 20
coroutine.resume co, "x", "y"   -- true, "got x and y"
```

## Errors

The built-in `error` function stops the running code with a failure message.
An error inside a coroutine does not crash the code that resumed it.
`resume` returns `false` and the error message, and the coroutine is dead:

```moonscript
co = coroutine.create ->
  error "out of paper"

ok, message = coroutine.resume co
-- ok is false, message ends with "out of paper"
```

Always check the first value returned by `resume` if the coroutine might fail.

## Yielding from deeper calls

`yield` does not have to appear directly in the coroutine's function.
Any function called from inside the coroutine can yield, which pauses the whole chain of calls:

```moonscript
report = (name) ->
  coroutine.yield "start #{name}"
  coroutine.yield "end #{name}"

co = coroutine.wrap ->
  report "a"
  report "b"

co!  -- "start a"
co!  -- "end a"
co!  -- "start b"
```

## `coroutine.wrap`

`coroutine.wrap` returns a function that resumes the coroutine each time it is called.
It returns the yielded values without a leading `true`.
An error inside the coroutine stops the caller too.
Calling the function after the coroutine is dead is also an error.

## Generators and `for` loops

A wrapped coroutine is an iterator, so `for ... in` can consume it.
With a closure-based iterator, you must store your progress in variables.
A coroutine remembers which line it paused on, which is much simpler for nested data such as trees.

Below, each node of a tree is a table with a `value` and optional `left` and `right` child nodes.
`visit` calls itself to yield everything on the left, then this node, then everything on the right.
The last line also shows that a comprehension can use an iterator after `in`:

```moonscript
walk = (tree) ->
  visit = (node) ->
    return unless node
    visit node.left
    coroutine.yield node.value
    visit node.right

  coroutine.wrap ->
    visit tree
    nil

tree =
  value: 2
  left: {value: 1}
  right: {value: 3}

values = [v for v in walk tree]  -- {1, 2, 3}
```

The final `nil` is a safeguard.
If the coroutine's function returns something other than `nil`, the `for` loop receives it as one more item, then calls the dead coroutine again and fails with an error.
Ending with `nil` means you don't have to check what `visit` returns.

## Taking turns

A loop can run several coroutines side by side by resuming each in turn until all are dead.
After a worker's last `yield`, one more `resume` is needed to finish it, and that one returns no value.
`busy` stays `true` as long as at least one task produced a value in the current round:

```moonscript
worker = (name, steps) ->
  coroutine.create ->
    for i = 1, steps
      coroutine.yield "#{name}#{i}"

tasks = {worker("a", 2), worker("b", 3)}
log = {}
busy = true
while busy
  busy = false
  for task in *tasks
    if coroutine.status(task) != "dead"
      _, step = coroutine.resume task
      if step  -- nil on the resume that finishes a task
        table.insert log, step
        busy = true
-- log is {"a1", "b1", "a2", "b2", "b3"}
```

## Closing a coroutine

`coroutine.close` ends a suspended coroutine so that it can never be resumed.
It normally returns `true`.
If the coroutine had already failed with an error, it returns `false` and the error message.

```moonscript
co = coroutine.create ->
  while true
    coroutine.yield "tick"

coroutine.resume co
coroutine.close co   -- true
coroutine.status co  -- "dead"
```

## `isyieldable`

Calling `yield` outside a coroutine stops the program with "attempt to yield from outside a coroutine".
`coroutine.isyieldable!` lets a function check first, so that it can work both inside and outside one:

```moonscript
pause = ->
  coroutine.yield! if coroutine.isyieldable!

pause!  -- does nothing out here
```
