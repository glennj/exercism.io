# About

Lua's `os` library works with dates in the computer's own time zone, and the `tz` library works with any time zone.
The `tz` library is installed with the track's test setup, and loaded with `require "tz"`.
If you are running tests locally, install the `lua-tz` rock from LuaRocks with `luarocks install --local lua-tz`.
It reads the IANA time zone database, which must be installed on the computer, and Exercism's test runner has it.

## Timestamps

A timestamp is an integer count of seconds since 1970-01-01 00:00:00 UTC.
Leap seconds are not counted.
`os.time!` returns the current one.
Because it is a plain number, you can compare timestamps with `<`, and subtract them to get a number of seconds.

`os.difftime(later, earlier)` returns the same difference as a float.
It exists for systems whose timestamps are not seconds, so it gives the same number as subtraction, as a float.

```moonscript
start = 1564062300
finish = start + 90

finish - start                  -- 90
os.difftime finish, start       -- 90.0
```

## `os.date`

`os.date(format, timestamp)` formats a timestamp, and the timestamp defaults to now.

A format that starts with `!` is shown in UTC; otherwise it is shown in the computer's time zone.

More specifiers:

| Specifier | Meaning | Example |
| --- | --- | --- |
| `%y` | two-digit year | `19` |
| `%b`, `%a` | short month, short weekday | `Jul`, `Thu` |
| `%I`, `%p` | hour `01` to `12`, and `AM` or `PM` | `01`, `PM` |
| `%j` | day of the year | `206` |
| `%w` | weekday number, Sunday is `0` | `4` |
| `%%` | a percent sign | `%` |

```moonscript
timestamp = 1564062300
os.date "!%I:%M %p", timestamp   -- "01:45 PM"
os.date "!%a %b %d", timestamp   -- "Thu Jul 25"
os.date "!%j", timestamp         -- "206"
```

Weekday and month names are in English unless the program changes its locale, which is its language and region settings.
Numbers such as `%d` and `%I` are padded to two digits with a zero, and there is no specifier that leaves out the padding.

Using a specifier Lua does not know, such as `%Q`, raises an error.

## The `*t` table

`os.date("*t", timestamp)` and `os.date("!*t", timestamp)` return a table with these fields:

| Field | Meaning |
| --- | --- |
| `year`, `month`, `day` | the date |
| `hour`, `min`, `sec` | the time, `hour` from `0` to `23` |
| `wday` | weekday, from `1` for Sunday to `7` for Saturday |
| `yday` | day of the year, from `1` |
| `isdst` | `true` if daylight saving time is in effect |

All of them are numbers, except `isdst`.
For the UTC form, `isdst` is always `false`.

## `os.time` with a table

`os.time(fields)` reads the fields as local time.
`year`, `month`, and `day` are required, and `hour` defaults to `12`.
`min` and `sec` default to `0`.
If a required field is missing, it raises an error.

Out-of-range fields are **normalized**: `os.time` works out the real date.
It returns the timestamp, and it also rewrites the table you gave it, so the table holds the corrected date afterwards:

```moonscript
fields = {year: 2019, month: 1, day: 35}
os.time fields
fields.month  -- 2, because the table was rewritten
fields.day    -- 4
fields.wday   -- 2, a Monday
```

Unlike `os.date`, `os.time` has no `!` option to treat the fields as UTC: it always reads them in the computer's local time zone.
Since the result depends on the time zone of the machine, code that must give the same answer everywhere should use `tz.time` with a named zone instead.
On one computer, `os.time(fields)` and `os.date("*t", ...)` agree with each other, but their results should not be compared with fixed numbers.

## `tz`

| Function | What it does |
| --- | --- |
| `tz.date(format, timestamp, zone)` | like `os.date`, in the named zone |
| `tz.time(fields, zone)` | like `os.time`, reading the fields in the named zone |
| `tz.info(timestamp, zone)` | offset in seconds, daylight saving flag, and abbreviated name |

`tz.date "*t", timestamp, zone` returns the same fields as `os.date`, plus `off` (the offset in seconds) and `zone` (the abbreviated name, such as `"EDT"`).
A format that starts with `!` is shown in UTC, whatever the zone.
In particular, `tz.date(format, timestamp, "UTC")` is equivalent to `os.date("!" .. format, timestamp)`.

An unknown zone name raises an error.

`tz.time` also normalizes out-of-range fields, but unlike `os.time` it does not change the table.
`year`, `month`, and `day` are required.
The other fields default as in `os.time`, so a missing `hour` is `12`.

The format `%Z`, which means the zone name, is not reliable on every platform, so take the name from `tz.info` or the `zone` field instead:

```moonscript
tz = require "tz"

timestamp = 1564062300
fields = tz.date "*t", timestamp, "Europe/Zurich"
fields.hour  -- 15
fields.zone  -- "CEST"
fields.off   -- 7200
```

## Daylight saving time

In a zone that changes its clocks, a local day can have 23 or 25 hours.
Date arithmetic on the fields keeps the clock time the same, and the timestamp difference changes:

```moonscript
tz = require "tz"

zone = "America/New_York"
start = tz.time {year: 2024, month: 3, day: 9, hour: 10, min: 0, sec: 0}, zone

fields = tz.date "*t", start, zone
fields.day += 2
by_calendar = tz.time fields, zone
by_seconds = start + 2 * 86400

tz.date("%d %H:%M", by_calendar, zone)  -- "11 10:00"
tz.date("%d %H:%M", by_seconds, zone)   -- "11 11:00"
```

Some local times do not exist, or happen twice.
At 2:00 on 10 March 2024 the New York clocks jumped to 3:00, so `tz.time` for 2:30 that day gives the timestamp of 3:30.
At 2:00 on 3 November 2024 they went back to 1:00, so 1:30 happens twice, because the clock shows 1:30 once before and once after it is turned back.
`tz.time` picks the later one.

## Tips

- Store and compare timestamps, and only convert to calendar dates to display them or to do calendar arithmetic.
- Decide on the time zone of every conversion, and don't rely on the computer's.
- To add a number of days, months, or years, change the matching field, and let `tz.time` normalize it.
- To add a fixed duration, such as 90 minutes, add seconds to the timestamp.
