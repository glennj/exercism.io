# About Time and Dates

Tcl's `clock` ensemble provides high-resolution clocks, formatting, parsing, calendar arithmetic, and timezone conversion.
All `clock` timestamps are integer counts of seconds (or milliseconds/microseconds) since the Unix epoch (`1970-01-01 00:00:00 UTC`).

## Reading the System Clock

- `clock seconds` returns the current Unix epoch time in whole seconds.
- `clock milliseconds` returns the current Unix epoch time in milliseconds.
- `clock microseconds` returns the current Unix epoch time in microseconds.

Use `clock milliseconds` or `clock microseconds` when measuring short durations, and `clock seconds` when working with calendar dates and `clock format` / `clock add`.

## Formatting with `clock format`

```text
clock format clockVal ?-format string? ?-timezone zoneName? ?-locale localeName? ?-gmt boolean?
```

If `-format` is omitted, `clock format` uses a default locale-dependent representation.
For machine-readable or deterministic output, always specify `-format` and `-timezone`.

### Common Format Specifiers

| Specifier | Meaning | Example |
| :--- | :--- | :--- |
| `%Y`, `%y` | 4-digit year / 2-digit year | `2026`, `26` |
| `%m`, `%b`, `%B` | Month (`01`--`12`), short name, full name | `04`, `Apr`, `April` |
| `%d`, `%e` | Day of month (`01`--`31` zero-padded / space-padded) | `05`, ` 5` |
| `%H`, `%I` | Hour 24h (`00`--`23`) / 12h (`01`--`12`) | `14`, `02` |
| `%M`, `%S` | Minute (`00`--`59`) / second (`00`--`59`) | `30`, `00` |
| `%p` | Meridian indicator (`AM` / `PM`) | `PM` |
| `%a`, `%A` | Short weekday / full weekday | `Wed`, `Wednesday` |
| `%u`, `%w` | Weekday number (`1`--`7` Mon=1 / `0`--`6` Sun=0) | `3` |
| `%j` | Day of year (`001`--`366`) | `105` |
| `%Z`, `%z` | Timezone abbreviation / numeric UTC offset | `EDT`, `-0400` |
| `%s` | Seconds since Unix epoch | `1776263400` |
| `%%` | Literal `%` | `%` |

## Parsing with `clock scan`

```text
clock scan inputString ?-base time? ?-format string? ?-timezone zoneName? ?-locale localeName? ?-gmt boolean?
```

- Always prefer `-format` in production code; free-form `clock scan` (without `-format`) uses heuristic rules that can misinterpret ambiguous dates such as `"04/05/2026"`.
- Use `-base clockVal` when parsing partial strings (such as a time without a date) to supply the reference timestamp.
- `clock scan` raises an error if `inputString` does not match `-format` or represents an invalid date (such as `2026-02-30`).

## Calendar Arithmetic with `clock add`

```text
clock add clockVal ?count unit ...? ?-timezone zoneName? ?-locale localeName? ?-gmt boolean?
```

- `count` can be positive or negative (`-7 days`).
- Multiple `count unit` pairs are applied sequentially from left to right.
- Calendar units (`months`, `years`) clamp to the last valid day of the target month when needed (`2026-01-31` + `1 month` -> `2026-02-28`).
- Days (`days`, `weeks`) advance by calendar days in the specified `-timezone`, preserving the wall-clock time across daylight saving transitions; `hours`, `minutes`, and `seconds` advance by exact elapsed time.

```tcl
set jan31 [clock scan "2026-01-31 10:00:00" -format "%Y-%m-%d %H:%M:%S" -timezone :UTC]
set feb [clock add $jan31 1 month -timezone :UTC]
puts [clock format $feb -format "%Y-%m-%d" -timezone :UTC]
# => 2026-02-28
```

## Timezone Handling

- Prefix IANA timezone names with a colon (`-timezone :UTC`, `-timezone :America/New_York`, `-timezone :Europe/Berlin`).
- `-gmt 1` is an older shorthand equivalent to `-timezone :UTC`.
- Omitting `-timezone` falls back to the process's local timezone (from `TZ` or the OS), which can vary across environments.
- Because `clock seconds` and `clock scan` return plain integers, comparing two timestamps is a numeric comparison (`expr {$t1 < $t2}`), and elapsed seconds is `expr {$t2 - $t1}`.
