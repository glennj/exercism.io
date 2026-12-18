# Implement the procedures for Freelancer Rates below.
#
# Practice working with Tcl numbers: braced `expr {...}` for integer and
# floating-point arithmetic, math functions (`ceil`, `floor`, `int`), and
# `incr` for updating integer counts in place.

# this looks ahead to the variable-scope concept
const hoursPerDay 8
const daysPerMonth 22

# 1. dayRate hourlyRate
#    Return the daily rate for 8 billable hours as a floating-point number.
proc dayRate {hourlyRate} {
    expr {1.0 * $hourlyRate * $::hoursPerDay}
}

# 2. applyDiscount beforeDiscount discount
#    Apply a percentage discount (e.g., 10 or 10.5) to `beforeDiscount` and
#    return the discounted floating-point price.
proc applyDiscount {beforeDiscount discount} {
    set discountAmount [expr {$beforeDiscount * $discount / 100.0}]
    expr {$beforeDiscount - $discountAmount}
}

# 3. monthlyRate hourlyRate discount
#    Calculate the discounted rate for a 22-day month, rounded up to the
#    nearest whole integer.
proc monthlyRate {hourlyRate discount} {
    set monthlyAmount [expr {$::daysPerMonth * [dayRate $hourlyRate]}]
    set discounted [applyDiscount $monthlyAmount $discount]
    expr {int(ceil($discounted))}
}

# 4. daysInBudget budget hourlyRate discount
#    Calculate how many complete workdays fit within `budget` at the
#    discounted daily rate, rounded down to the nearest whole integer.
proc daysInBudget {budget hourlyRate discount} {
    set discountedDailyRate [applyDiscount [dayRate $hourlyRate] $discount]
    expr {int(floor($budget / $discountedDailyRate))}
}

# 5. adjustBillableDays days delta
#    Adjust an integer `days` count by `delta` (positive or negative) using
#    `incr` and return the updated integer count.
proc adjustBillableDays {days delta} {
    incr days $delta
}
