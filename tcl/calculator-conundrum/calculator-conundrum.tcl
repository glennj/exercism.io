# Define each `proc` for Calculator Conundrum yourself below, keeping the exact
# procedure and parameter names shown.
#
# Use `throw` (or `return -code error -errorcode ...`) to raise structured
# errors, and `try` with `trap`, `on error`, and `finally` to handle them.

# 1. simpleOperation operand1 operand2 operation
#    Performs integer addition ("+"), multiplication ("*"), or division ("/")
#    on operand1 and operand2.
#    - Raises `{CALCULATOR EMPTY_OPERATION}` when operation is "".
#    - Raises `{CALCULATOR UNSUPPORTED_OPERATION}` for any other operation.
#    - Division by zero naturally raises `{ARITH DIVZERO}` via `expr`.
proc simpleOperation {operand1 operand2 operation} {
    switch -exact -- $operation {
        + { expr {$operand1 + $operand2} }
        * { expr {$operand1 * $operand2} }
        / { expr {$operand1 / $operand2} }
        "" { throw {CALCULATOR EMPTY_OPERATION} "empty operation" }
        default { throw {CALCULATOR UNSUPPORTED_OPERATION} "unknown operation $operation" }
    }
}

# 2. calculate operand1 operand2 operation
#    Calls `simpleOperation` inside a `try` block:
#    - On success, returns "$operand1 $operation $operand2 = $result".
#    - Traps `{ARITH DIVZERO}` -> "Division by zero is not allowed."
#    - Traps `{CALCULATOR EMPTY_OPERATION}` -> "Operation cannot be empty."
#    - Traps `{CALCULATOR UNSUPPORTED_OPERATION}` -> "Unsupported operation: $operation."
#    - On any other error, returns "Calculation failed: $msg".
proc calculate {operand1 operand2 operation} {
    try {
        simpleOperation $operand1 $operand2 $operation
    } on ok {result} {
        return "$operand1 $operation $operand2 = $result"
    } trap {ARITH DIVZERO} {} {
        return "Division by zero is not allowed."
    } trap {CALCULATOR EMPTY_OPERATION} {} {
        return "Operation cannot be empty."
    } trap {CALCULATOR UNSUPPORTED_OPERATION} {} {
        return "Unsupported operation: $operation."
    } on error {msg} {
         return "Calculation failed: $msg"
    }
}

# 3. calculateWithAudit operand1 operand2 operation auditProc
#    Calls `simpleOperation $operand1 $operand2 $operation` inside `try` and
#    returns its result, while always calling `$auditProc` in a `finally` block
#    (whether `simpleOperation` succeeds or raises an error).
proc calculateWithAudit {operand1 operand2 operation auditProc} {
    try {
        simpleOperation $operand1 $operand2 $operation
    } finally {
        $auditProc
    }
}
