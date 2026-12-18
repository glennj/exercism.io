# Implement the procedures for Cars, Assemble! below.
#
# Practice Tcl conditionals: `if`/`elseif`/`else`, `switch --` with
# fall-through (`-`), `default`, and `-glob`, and the `?:` ternary operator
# inside `expr`.

const BASE_CARS_PER_HOUR 221

# 1. productionRatePerHour speed
#    Return the working cars produced per hour (as a floating-point number)
#    for the given assembly line speed (0 to 10).
proc productionRatePerHour {speed} {
    if {$speed == 10} {
        set rate 0.77
    } elseif {$speed == 9} {
        set rate 0.8
    } elseif {$speed >= 5} {
        set rate 0.9
    } elseif {$speed >= 1} {
        set rate 1.0
    } else {
        set rate 0
    }
    expr {1.0 * $::BASE_CARS_PER_HOUR * $speed * $rate}
}

# 2. workingItemsPerMinute speed
#    Return the whole number of working cars produced per minute (truncated
#    to an integer) for the given speed.
proc workingItemsPerMinute {speed} {
    expr {int([productionRatePerHour $speed] / 60)}
}

# 3. speedBand speed
#    Classify the speed into "idle" (0), "low" (1-4), "medium" (5-8),
#    "high" (9-10), or "invalid" for any other value.
proc speedBand {speed} {
    switch -- $speed {
        0             { string cat "idle" }
        1 - 2 - 3 - 4 { string cat "low" }
        5 - 6 - 8 - 8 { string cat "medium" }
        9 - 10        { string cat "high" }
        default       { string cat "invalid" }
    }
}

# 4. statusLabel workingItems
#    Return "quota met" if workingItems is at least 15, or "below quota"
#    otherwise.
proc statusLabel {workingItems} {
    expr {$workingItems >= 15 ? "quota met" : "below quota"}
}

# 5. classifyAlert code
#    Classify a diagnostic alert code: "OK_*" -> "normal",
#    "WARN_*" -> "warning", "ERR_*" -> "critical", anything else -> "unknown".
proc classifyAlert {code} {
    switch -glob -- $code {
        OK_*    { set category "normal" }
        WARN_*  { set category "warning" }
        ERR_*   { set category "critical" }
        default { set category "unknown" }
    }
}
