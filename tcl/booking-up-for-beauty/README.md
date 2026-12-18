# Booking Up for Beauty

Welcome to Booking Up for Beauty on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Time and Dates

Tcl handles timestamps, date parsing, formatting, and calendar arithmetic through the `clock` command.
Timestamps in Tcl are represented as integer offsets from the Unix epoch (`1970-01-01 00:00:00 UTC`).

### Current Time (`clock seconds`, `clock milliseconds`)

Use `clock seconds` to get the current Unix timestamp in whole seconds, or `clock milliseconds` for millisecond precision:

```tcl
set now [clock seconds]
set ms [clock milliseconds]

puts $now
# => 1796468483
puts $ms
# => 1796468483926
```

Because epoch timestamps are plain integers, you can compare two timestamps directly or subtract them to measure elapsed seconds.

### Formatting Timestamps (`clock format`)

`clock format clockVal ?-format string? ?-timezone zoneName?` converts an integer epoch timestamp into a human-readable string:

```tcl
set t 1776263400
puts [clock format $t -format "%Y-%m-%dT%H:%M:%SZ" -timezone :UTC]
# => 2026-04-15T14:30:00Z

puts [clock format $t -format "%A, %B %e, %Y at %I:%M %p" -timezone :UTC]
# => Wednesday, April 15, 2026 at 02:30 PM
```

Common format specifiers include:

- `%Y` -- 4-digit year (`2026`)
- `%m` -- 2-digit month (`01`--`12`)
- `%d` / `%e` -- day of month (`01`--`31` zero-padded / space-padded)
- `%H` / `%I` -- hour in 24-hour (`00`--`23`) or 12-hour (`01`--`12`) clock
- `%M` -- minute (`00`--`59`)
- `%S` -- second (`00`--`59`)
- `%p` -- `AM` or `PM`
- `%A` / `%B` -- full weekday name / full month name

### Parsing Timestamps (`clock scan`)

`clock scan inputString ?-format string? ?-timezone zoneName?` parses a date/time string into an integer epoch timestamp.
Always pass `-format` when parsing structured timestamps so the format is unambiguous:

```tcl
set t [clock scan "2026-04-15 14:30:00" -format "%Y-%m-%d %H:%M:%S" -timezone :UTC]
puts $t
# => 1776263400
```

### Date Arithmetic (`clock add`)

`clock add clockVal count unit ?count unit ...? ?-timezone zoneName?` adds (or subtracts, with negative counts) calendar units to an epoch timestamp:

```tcl
set t [clock scan "2026-04-15 14:30:00" -format "%Y-%m-%d %H:%M:%S" -timezone :UTC]
set later [clock add $t 2 days 3 hours -timezone :UTC]
puts [clock format $later -format "%Y-%m-%d %H:%M:%S" -timezone :UTC]
# => 2026-04-17 17:30:00
```

Supported units include `seconds`, `minutes`, `hours`, `days`, `weeks`, `months`, and `years` (singular or plural).
`clock add` respects calendar rules: adding `1 month` to `2026-01-31` clamps to `2026-02-28`, and timezone-aware arithmetic handles daylight saving transitions.

### Timezones

By default, `clock format`, `clock scan`, and `clock add` use the system's local timezone.
For deterministic behavior across machines, pass `-timezone :UTC` (or an IANA zone such as `-timezone :America/New_York`):

```tcl
set t [clock scan "2026-07-04 12:00:00" -format "%Y-%m-%d %H:%M:%S" -timezone :UTC]
puts [clock format $t -format "%Y-%m-%d %H:%M %Z (%z)" -timezone :America/New_York]
# => 2026-07-04 08:00 EDT (-0400)
```

## Instructions

You are building the scheduling backend for a beauty salon's appointment system.
All appointments are stored internally as UTC Unix epoch timestamps, and customers receive formatted confirmations in either UTC or their local timezone.

## 1. Parse an appointment timestamp

Implement `scheduleAppointment {dateString}` to parse a UTC timestamp string in `"YYYY-MM-DD HH:MM:SS"` format and return its integer Unix epoch value:

```tcl
scheduleAppointment "2026-07-25 13:45:00"
# => 1784987100
```

## 2. Format a confirmation message

Implement `formatConfirmation {epoch}` to format a UTC epoch timestamp into a confirmation sentence:

```tcl
formatConfirmation 1784987100
# => You have an appointment on Saturday, July 25, 2026, at 01:45 PM.
```

Use 2-digit zero-padded days (`%d`), 12-hour zero-padded hours (`%I`), and `AM`/`PM` (`%p`).

## 3. Reschedule an appointment

Implement `rescheduleAppointment {epoch days hours}` to shift a UTC epoch timestamp by `days` days and `hours` hours (either of which may be negative) and return the new epoch timestamp:

```tcl
rescheduleAppointment 1784987100 3 -2
# => 1785239100
```

## 4. Convert to a local timezone

Implement `convertToLocalZone {epoch zone}` to format a UTC epoch timestamp in the given IANA timezone `zone` (passed without a leading colon, such as `"America/New_York"`) as `"YYYY-MM-DD HH:MM ZZZ"`:

```tcl
convertToLocalZone 1784987100 "America/New_York"
# => 2026-07-25 09:45 EDT
```

## 5. Measure elapsed seconds since a timestamp

Implement `elapsedSince {startEpoch}` to return the number of whole seconds elapsed between `startEpoch` and the current system time (`clock seconds`).

## Source

### Created by

- @glennj