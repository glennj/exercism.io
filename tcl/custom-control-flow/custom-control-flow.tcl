# Temporarily set varName in the caller's frame to tempValue, evaluate body
# in the caller's frame, and restore varName afterward (or unset it if it
# did not exist beforehand), even on errors or non-local returns.
proc with_temp_state {varName tempValue body} {
    # Use upvar 1 to link varName, save its prior state if it exists,
    # run uplevel 1 $body inside catch, restore state, and propagate
    # non-zero return codes with dict incr opts -level and return -options.
    upvar 1 $varName var
    if {[set exists [info exists var]]} {
        set varValue $var
    }
    set var $tempValue

    set code [catch {uplevel 1 $body} result opts]
    
    if {$exists} {
        set var $varValue
    } else {
        unset var
    }

    if {$code != 0} {
        dict incr opts -level
    }
    return -options $opts $result
}

# Evaluate body in the caller's frame up to maxAttempts times.
# Retry only on error (code 1); return immediately on success (code 0),
# and propagate return/break/continue immediately without retrying.
proc retry {maxAttempts body} {
    if {$maxAttempts < 1} {
        error "maxAttempts must be at least 1"
    }

    while {$maxAttempts > 0} {
        switch -exact -- [catch {uplevel 1 $body} result opts] {
            0 { return $result }
            2 - 3 - 4 {
                # return, break and continue
                dict incr opts -level
                return -options $opts $result
            }
            default {
                incr maxAttempts -1
            }
        }
    }

    # only get here if we've errors maxAttempts times
    return -options $opts $result
}

# Execute body in the caller's frame at least once, repeating until condition
# evaluates to true in the caller's frame. Handle break (exit loop) and
# continue (proceed to condition check), and propagate error/return.
proc repeat_until {body condition} {
    # Loop with while {1}, catch uplevel 1 $body, handle codes 0/3/4 vs 1/2,
    # and check uplevel 1 [list expr $condition].
    while true {
        switch -exact -- [catch {uplevel 1 $body} result opts] {
            0 - 4 {
                # ok or continue
                if {[uplevel 1 [list expr $condition]]} then break
            }
            3 { break }
            default {
                # error or return
                dict incr opts -level
                return -options $opts $result
            }
        }
    }
}

# Compute acc + 1 + 2 + ... + n using tailcall so large n does not overflow
# the call stack. Return acc when n <= 0.
proc sum_tail {n {acc 0}} {
    if {$n <= 0} {
        return $acc
    }
    set procName [lindex [info level 0] 0]
    tailcall $procName [expr {$n - 1}] [expr {$acc + $n}]
}
