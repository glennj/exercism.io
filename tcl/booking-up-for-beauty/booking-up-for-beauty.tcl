# Implement the procedures for Booking Up for Beauty below.
#
# Practice parsing and formatting timestamps with `clock scan` and
# `clock format`, performing calendar arithmetic with `clock add`, handling
# timezones, and reading system time with `clock seconds`.

# 1. scheduleAppointment dateString
#    Parse "YYYY-MM-DD HH:MM:SS" in UTC using clock scan and return the
#    integer Unix epoch timestamp.
proc scheduleAppointment {dateString} {
    clock scan $dateString -format {%Y-%m-%d %T} -timezone :UTC
}

# 2. formatConfirmation epoch
#    Format a UTC epoch timestamp as:
#    "You have an appointment on <Weekday>, <Month> <DD>, <YYYY>, at <HH>:<MM> <AM/PM>."
proc formatConfirmation {epoch} {
    set fmt {You have an appointment on %A, %B %d, %Y, at %I:%M %p.} 
    clock format $epoch -format $fmt -timezone :UTC
}

# 3. rescheduleAppointment epoch days hours
#    Add days and hours (positive or negative) to epoch in UTC using clock add
#    and return the updated epoch timestamp.
proc rescheduleAppointment {epoch days hours} {
    clock add $epoch $days days $hours hours -timezone :UTC
}

# 4. convertToLocalZone epoch zone
#    Format epoch in the given IANA timezone (e.g. "America/New_York") as
#    "YYYY-MM-DD HH:MM ZZZ".
proc convertToLocalZone {epoch zone} {
    clock format $epoch -format {%Y-%m-%d %H:%M %Z} -timezone :$zone
}

# 5. elapsedSince startEpoch
#    Return the number of whole seconds elapsed from startEpoch to the
#    current time (clock seconds).
proc elapsedSince {startEpoch} {
    expr {[clock seconds] - $startEpoch}
}
