# Error Handling

In Tcl, error handling is built on **return codes** and **return options** rather than separate exception class hierarchies.
Every command evaluation produces a result string and an integer return code (`0` for `ok`, `1` for `error`, `2` for `return`, `3` for `break`, and `4` for `continue`).
Tcl also tracks a dictionary of metadata options, such as `-errorcode` and `-errorinfo` (dictionaries are discussed in a later concept).

When a command succeeds, it produces a return code of `0` (`ok`).
Tcl handles `0` silently and passes only the command's result value back to the caller or surrounding expression, which is why normal command evaluation only surfaces the return value.

## Raising Errors

### `error`

The classic `error` command raises an error with a message, and optionally customizes the stack trace and error code:

```tcl
error message ?info? ?code?
```

```tcl
proc require_non_empty {text} {
    if {$text eq ""} {
        error "input cannot be empty"
    }
    return $text
}
```

In this example, `eq` compares strings, which is covered in the [String Comparison][string-comparison] concept.

When `code` is omitted, Tcl sets `-errorcode` to `NONE`.

### `throw`

`throw` (introduced in Tcl 8.6) is the idiomatic way to raise structured errors:

```tcl
throw type message
```

`type` is a non-empty list of words representing the error category from most general to most specific, and `message` is the human-readable description:

```tcl
proc withdraw {balance amount} {
    if {$amount <= 0} {
        throw {BANK INVALID_AMOUNT} "amount must be positive"
    }
    if {$amount > $balance} {
        throw {BANK INSUFFICIENT_FUNDS} "cannot withdraw $amount from $balance"
    }
    return [expr {$balance - $amount}]
}
```

Notice the argument order difference: `error` takes `message` first (with `code` third), whereas `throw` takes `type` first and `message` second.

### `return -code error`

Inside a procedure, `return -code error` behaves like `error`/`throw` while letting you pass return options directly:

```tcl
proc divide {a b} {
    if {$b == 0} {
        return -code error -errorcode {ARITH DIVZERO {Divide by zero}} "divide by zero"
    }
    return [expr {double($a) / $b}]
}
```

## Handling Errors with `try`

`try` is Tcl's structured exception-handling command:

```tcl
try body ?handler ...? ?finally script?
```

Handlers are evaluated in order, and **at most one** handler runs.

### `trap` (Matching `-errorcode` Prefixes)

`trap pattern variableList body` matches when the command raises an error (`code == 1`) and its `-errorcode` list begins with `pattern` as a list prefix:

```tcl
try {
    withdraw 50 100
} trap {BANK INSUFFICIENT_FUNDS} {msg opts} {
    puts "Declined: $msg"
} trap {BANK} {msg opts} {
    puts "Other bank error: $msg"
} trap {} {msg opts} {
    puts "Any error: $msg"
}
# => Declined: cannot withdraw 100 from 50
```

Because `trap` matches by **list prefix**:

- `trap {BANK INSUFFICIENT_FUNDS}` matches only `{BANK INSUFFICIENT_FUNDS ...}`.
- `trap {BANK}` matches any error whose `-errorcode` starts with `BANK`.
- `trap {}` matches **any** error (because `{}` is a prefix of every list).

Always order more specific `trap` patterns before broader ones.

### Common Built-in `errorCode` Prefixes

Tcl's own commands set structured `-errorcode` lists that you can match with `trap`:

- `{ARITH DIVZERO ...}` -- division by zero in `expr`.
- `{POSIX ENOENT ...}` -- file or directory does not exist (from `open`, `file`, etc.).
- `{TCL LOOKUP COMMAND ...}` -- unknown command or procedure name.
- `{TCL VALUE NUMBER ...}` -- invalid numeric value.
- `NONE` -- default code when `error` is called without a `code` argument.

```tcl
try {
    expr {1 / 0}
} trap {ARITH DIVZERO} {msg} {
    puts "Caught math error: $msg"
}
# => Caught math error: divide by zero
```

### `on` (Matching Return Codes)

`on code variableList body` matches any completion with the given return code (`ok`, `error`, `return`, `break`, `continue`, or an integer):

```tcl
try {
    divide 10 0
} on ok {result} {
    puts "Result: $result"
} on error {msg opts} {
    puts "Failed ([dict get $opts -errorcode]): $msg"
}
# => Failed (ARITH DIVZERO {Divide by zero}): divide by zero
```

In this example, `dict get` looks up a key in a dictionary, which is covered in the [Dictionaries][dictionaries] concept.

You can share a handler body across multiple clauses using `-` (with `\` continuing the `try` command onto the next line):

```tcl
try {
    # ...
} trap {ARITH DIVZERO} - \
  trap {BANK INVALID_AMOUNT} {msg} {
    puts "Invalid calculation: $msg"
}
```

### `finally` (Guaranteed Cleanup)

The `finally` clause runs after the `try` body and any matching handler, regardless of whether the block succeeded, raised an error, or executed `return`, `break`, or `continue`:

```tcl
proc read_first_line {path} {
    set ch [open $path r]
    try {
        return [gets $ch]
    } finally {
        close $ch
    }
}
```

In this example, `open`, `gets`, and `close` are file I/O commands covered in the [File I/O][file-io] concept.

Even when the `try` body executes `return`, `finally` runs before the procedure returns to its caller.
If the `finally` body itself raises an error, that new error replaces the original result or error from `try`.

## Handling Errors with `catch`

`catch` is Tcl's lower-level error-trapping primitive:

```tcl
catch script ?resultVar? ?optionsVar?
```

It evaluates `script` and returns the integer return code (`0` when `script` succeeds, `1` on error).
If `resultVar` and `optionsVar` are given, `catch` stores the result (or error message) and return options dictionary in those variables:

```tcl
set code [catch {expr {1 / 0}} result opts]
if {$code != 0} {
    puts "Code: $code, ErrorCode: [dict get $opts -errorcode], Message: $result"
}
# => Code: 1, ErrorCode: ARITH DIVZERO {Divide by zero}, Message: divide by zero
```

Use `catch` for short inline checks where you only care whether a command succeeded.
Prefer `try` when you need to match specific `-errorcode` values, separate `ok` from `error`, or guarantee cleanup with `finally`.

## Re-throwing and Propagating Errors

When you inspect an error in a `trap`, `on error`, or `catch` block and decide you cannot handle it, re-throw it using `return -options` so that the original `-errorcode` and `-errorinfo` stack trace are preserved:

```tcl
try {
    withdraw 50 0
} trap {BANK} {msg opts} {
    # Log, then re-throw preserving original metadata
    return -options $opts $msg
}
```

Simply calling `error $msg` inside a handler replaces the original `-errorcode` with `NONE` and starts a new stack trace.

## `errorCode` and `errorInfo` Globals

Whenever an error occurs, Tcl also updates two global variables:

- `::errorCode` -- the `-errorcode` list from the most recent error.
- `::errorInfo` -- the accumulated stack trace string from the most recent error.

Inside a procedure, `errorCode` and `errorInfo` are not automatically in scope unless you declare `global errorCode errorInfo` or use `$::errorCode` / `$::errorInfo` (variable scope and `::` namespaces are discussed in later concepts).
Because global variables are overwritten by any subsequent error, reading `-errorcode` and `-errorinfo` from the `opts` dictionary bound by `try` or `catch` is safer and cleaner.

[file-io]: https://exercism.org/tracks/tcl/concepts/file-io
[string-comparison]: https://exercism.org/tracks/tcl/concepts/string-comparison
[dictionaries]: https://exercism.org/tracks/tcl/concepts/dictionaries
