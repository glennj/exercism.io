# Implement the procedures for Bird Watcher below.
#
# Practice Tcl loops: `foreach` for iterating over list elements, `for` for
# index ranges and custom steps, `while` with braced conditions, and loop
# control with `break` and `continue`.

# 1. totalBirdCount birdsPerDay
#    Return the total number of birds counted across all days in birdsPerDay.
proc totalBirdCount {birdsPerDay} {
    set total 0
    foreach count $birdsPerDay {
        incr total $count
    }
    return $total
}

# 2. birdsInWeek birdsPerDay week
#    Return the total number of birds counted during the given 1-based week
#    (7 days per week).
proc birdsInWeek {birdsPerDay week} {
    set weekTotal 0
    set idx [expr {7 * ($week - 1)}]
    for {set n 0} {$n < 7} {incr n; incr idx} {
        incr weekTotal [lindex $birdsPerDay $idx]
    }
    return $weekTotal
}

# 3. fixBirdCountLog birdsPerDay
#    Increment the bird count on every second day (starting at index 0) by 1
#    and return the updated list.
proc fixBirdCountLog {birdsPerDay} {
    set len [llength $birdsPerDay]
    for {set i 0} {$i < $len} {incr i 2} {
        lset birdsPerDay $i [expr {1 + [lindex $birdsPerDay $i]}]
    }
    return $birdsPerDay
}

# 4. daysToTarget birdsPerDay target
#    Return how many days from the start of the log it takes to reach at least
#    target total birds (0 if target <= 0, or -1 if never reached).
proc daysToTarget {birdsPerDay target} {
    if {$target <= 0} {
        return 0
    }
    set count 0
    set days 0
    # hints suggest a while loop
    foreach n $birdsPerDay {
        incr days
        incr count $n
        if {$count >= $target} {
            return $days
        }
    }
    return -1
}

# 5. busyDayTotal birdsPerDay
#    Return the total birds counted on busy days (5 or more birds) before any
#    camera outage (-1), skipping quiet days (0 to 4 birds).
proc busyDayTotal {birdsPerDay} {
    set total 0
    foreach n $birdsPerDay {
        if {$n == -1} then break
        if {$n < 5} then continue
        incr total $n
    }
    return $total
}
