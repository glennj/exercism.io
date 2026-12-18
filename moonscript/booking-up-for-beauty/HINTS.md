# Hints

## General

- The `os` library is always available, and the `tz` library is loaded with `require "tz"`.
- Review the [os library in the Lua reference manual][os-library], and the [Lua TZ documentation][lua-tz].

## 1. Parse the appointment date

- Slice each part of the text with `sub`, and convert it to a number with `tonumber`.
- Make a table with the fields `year`, `month`, `day`, `hour`, `min`, and `sec`.
- A table of fields is turned into a timestamp by `tz.time`, which takes the time zone as its second argument.
- `os.time` always reads fields in the computer's local time zone and has no UTC option, so use `tz.time` with `"UTC"` instead.

## 2. Check if an appointment has passed

- A timestamp is a number, so timestamps can be compared directly.
- There is also a function in `os` that finds the difference between two timestamps.

## 3. Check if an appointment is in the afternoon

- `os.date` can return a table of fields instead of a string.
- Start the format with `!` to use UTC.

## 4. Describe the time and date of the appointment

- Use `os.date` with a format that starts with `!`.
- Text that is not part of a `%` specifier is copied into the result.
- Look in the concept introduction for the specifiers for the weekday name and the month name.

## 5. Return the anniversary date

- Make a table of fields, and use `tz.time` with the zone `"UTC"`.
- A missing `hour` is not `0`.

## 6. Confirm in the client's time zone

- `tz.date` formats a timestamp in a time zone.
- `tz.info` returns the offset, the daylight saving flag, and the short name of the zone.
- The short name is one of the values that `tz.info` returns.

## 7. Reschedule by days

- Do not add seconds to the timestamp.
- Get the fields of the timestamp in the zone, and change one of them.
- `tz.time` turns the fields back into a timestamp, and carries over fields that are out of range.

[os-library]: https://www.lua.org/manual/5.5/manual.html#6.9
[lua-tz]: https://github.com/anaef/lua-tz/blob/master/doc/README.md