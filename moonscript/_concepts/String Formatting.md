# About

While `#{expr}` interpolation and `..` concatenation cover simple string building, Lua's `string.format`, `tostring`, and `tonumber` give you exact control over alignment, numeric bases, floating-point precision, and parsing.

## Format specifiers in `string.format`

`string.format` accepts a format string followed by one argument per placeholder:

```moonscript
int_text = string.format "%d / %i", 42, -7        -- "42 / -7"
hex_text = string.format "%x / %04X", 255, 255    -- "ff / 00FF"
oct_text = string.format "%o", 64                 -- "100"
flt_text = string.format "%.2f / %e", 3.14159, 1200 -- "3.14 / 1.200000e+03"
```

Because strings in Lua inherit the `string` library as methods, you can also call `\format` directly on a parenthesized format string:

```moonscript
tag = ("ID-%04d")\format 19                       -- "ID-0019"
```

## Width, zero-padding, and alignment

Place flags and a minimum field width between `%` and the conversion letter:

- **Right-aligned space padding**: `%8s` or `%5d` pads on the left with spaces to reach the minimum width.
- **Left-aligned space padding**: `%-8s` or `%-5d` pads on the right with spaces.
- **Zero-padding**: `%04d` or `%02X` pads numeric output on the left with zeros.
- **Precision**: `%.2f` sets the number of digits after the decimal point for floats, and `%.3s` truncates a string to at most 3 bytes.

```moonscript
row = string.format "%-8s | %5d | %02X", "warn", 12, 10
-- "warn     |    12 | 0A"
```

Note that `%` itself is escaped as `%%` inside a format string (`string.format "%d%%", 75` produces `"75%"`).

## Escaping strings with `%q`

`%q` formats a string in a form that can be safely read back as a Lua literal, quoting and escaping special characters.
It also accepts numbers, booleans, and `nil` (Lua's value for no value):

```moonscript
quoted = string.format "%q", 'say "hi"'
-- [["say \"hi\""]] (using [[...]] raw string brackets)
```

Newlines inside the string are escaped as `\` followed by a literal newline (which Lua reads back as a multi-line string).

## Converting to strings with `tostring`

`tostring(value)` converts numbers, booleans, `nil`, functions, and tables into strings.
In Lua 5.5, `string.format`'s `%s` specifier also accepts any value and calls `tostring` automatically:

```moonscript
a = tostring 123                  -- "123"
b = string.format "val=%s", 123   -- "val=123"
```

## Parsing numbers with `tonumber`

`tonumber(str)` parses decimal integers, floats, scientific notation, and `0x...` hexadecimal strings:

```moonscript
n1 = tonumber "  -42.5  "         -- -42.5
n2 = tonumber "1.5e3"             -- 1500.0
n3 = tonumber "0x1a"              -- 26
```

Passing a second argument `tonumber(str, base)` parses an integer in any base from `2` through `36` (using digits `0` to `9` and case-insensitive letters `A` to `Z`):

```moonscript
b2 = tonumber "110101", 2         -- 53
b8 = tonumber "755", 8            -- 493
b16 = tonumber "deadbeef", 16     -- 3735928559
b36 = tonumber "z9", 36           -- 1269
```

Two important rules for `tonumber`:

- **Base-specific syntax**: when `base` is given, `str` must be an integer without a `0x` prefix or decimal point (though leading/trailing whitespace and an optional `+` or `-` sign are allowed).
- **Invalid input returns `nil`**: `tonumber` does not raise an error on unparseable text; it returns `nil` (Lua's value representing no value).
