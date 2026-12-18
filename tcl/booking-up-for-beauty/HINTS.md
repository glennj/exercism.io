# Hints

## General

- Always pass `-timezone :UTC` when parsing or formatting UTC timestamps so results do not depend on your machine's local timezone.
- See the [Tcl `clock` manual][clock-man] for all format specifiers and options.

## 1. Parse an appointment timestamp

- Use the `clock` subcommand that parses a string, telling it the format `"%Y-%m-%d %H:%M:%S"` and the timezone `:UTC`.

## 2. Format a confirmation message

- Use `clock format` with `-timezone :UTC`.
- `%A` formats the full weekday name, `%B` the full month name, `%d` the 2-digit day, `%Y` the 4-digit year, `%I` the 12-hour clock hour, `%M` the minute, and `%p` the `AM`/`PM` indicator.

## 3. Reschedule an appointment

- Use `clock add` with multiple `count unit` pairs and `-timezone :UTC`.

## 4. Convert to a local timezone

- Tcl expects a leading colon on IANA timezone names passed to `-timezone`, such as `":$zone"`.
- `%Z` formats the timezone abbreviation (for example `EDT` or `CEST`).

## 5. Measure elapsed seconds since a timestamp

- Call `[clock seconds]` and subtract `$startEpoch` using `expr`.

[clock-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/clock.html