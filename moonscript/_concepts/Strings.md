# About

Strings in MoonScript are immutable byte sequences backed by [Lua 5.5][lua-strings].
Any operation that transforms, slices, or concatenates strings creates and returns a new string without modifying the original.

## String literals and interpolation

MoonScript supports four ways to write string literals:

1. **Single-quoted strings (`'...'`)**: support standard escape sequences (`\n`, `\t`, `\\`, `\'`, `\"`), and treat `#{...}` as plain literal text.
2. **Double-quoted strings (`"..."`)**: support the same escape sequences plus `#{expr}` string interpolation.
3. **Multi-line quoted strings**: newlines inside `'...'` or `"..."` are preserved literally, including any leading indentation spaces on continuation lines.
4. **Raw long brackets (`[[...]]` and `[=[...]=]`)**: span multiple lines without processing escape sequences or `#{}` interpolation.

```moonscript
item = 'tea'
interpolated = "Hot #{item}"         -- "Hot tea"
plain = 'Hot #{item}'                -- "Hot #{item}"

-- Leading spaces on continuation lines are kept literally in the string
poem = "Line 1
  Line 2" -- "Line 1\n  Line 2"
```

MoonScript compiles `#{expr}` interpolation using Lua's built-in `tostring` function (which converts any value to a string) and the `..` concatenation operator:

```lua
local item = "tea"
local interpolated = "Hot " .. tostring(item)
```

Because `#{expr}` wraps the expression in `tostring(...)`, you can interpolate numbers, booleans, and other values directly.
If you need a literal `#{...}` without interpolation, use single quotes or `[[...]]` rather than escaping `#`.

### Long bracket strings

Long brackets (`[[...]]`) treat backslashes and `#{...}` as literal characters and strip an immediate newline right after the opening `[[`.
When the text itself contains `[[` or `]]`, add one or more `=` signs between the brackets (such as `[=[...]=]`) so the outer delimiter does not close early:

```moonscript
raw_path = [[C:\new\tab\file.txt]]
nested = [=[Contains [[inner]] brackets]=]
multi = [[
First line (opening newline is stripped)
Second line]]
```

## Concatenation and byte length

The `..` operator concatenates strings and automatically converts numbers to strings.
The `..=` operator appends to an existing string variable, so `s ..= "!"` compiles to `s = s .. "!"`.
The unary `#` operator returns the length of a string in **bytes**.

```moonscript
label = 'Stage ' .. 1     -- "Stage 1"
label ..= ' complete'     -- "Stage 1 complete"
bytes = #label            -- 17
```

Remember that `#str` counts raw bytes, not Unicode code points or grapheme clusters.
UTF-8 character handling is covered in the `utf8-strings` concept.

## Method-call syntax (`\`) and the `string` library

Lua's built-in `string` table provides functions such as `string.sub`, `string.upper`, `string.lower`, `string.rep`, `string.reverse`, `string.byte`, and `string.char`.
Lua automatically exposes the functions in `string` as methods on every string value.
In MoonScript, you call them on a string variable or parenthesized expression using the backslash `\` operator, which passes the string as the first argument.
For example, `word\upper!` is equivalent to calling `string.upper(word)`:

```moonscript
word = 'MoonScript'
upper_word = word\upper!          -- "MOONSCRIPT"
lower_word = word\lower!          -- "moonscript"
repeated = ('ha')\rep 3           -- "hahaha"
```

When calling a method directly on a string literal (rather than a variable), wrap the literal in parentheses such as `('ha')\rep 3`, because MoonScript's parser does not attach `\` directly to a bare string literal.

### Slicing with `string.sub`

`str\sub i, j` extracts the substring from byte index `i` through `j`, **inclusive**, using 1-based indexing:

- Positive indices count from the start (`1` is the first byte).
- Negative indices count from the end (`-1` is the last byte, `-2` is the second-to-last).
- Omitting `j` slices to the end of the string (`-1`).
- If `i > j` (after resolving negative indices), `sub` returns `""`.

```moonscript
text = 'abcdef'
first_three = text\sub 1, 3       -- "abc"
last_two = text\sub -2            -- "ef"
middle = text\sub 2, -2           -- "bcde"
empty = text\sub 4, 2             -- ""
```

### Other core `string` functions

- `str\reverse!` returns a new string with bytes in reverse order (`('abc')\reverse!` is `"cba"`).
- `str\rep n` (with an optional second separator argument, e.g. `('ha')\rep 3, '-'`) repeats `str` `n` times.
- `str\byte i, j` returns the numeric byte codes for positions `i` through `j` (`i` defaults to `1`, and `j` defaults to `i`, so `('A')\byte!` is `65`).
  When `i` and `j` span multiple bytes, it returns multiple values that can be assigned together (`a, b = ('AB')\byte 1, 2` sets `a` to `65` and `b` to `66`).
- `string.char b1, b2, ...` converts numeric byte codes into a string (`string.char 65, 66` is `"AB"`).

```moonscript
reversed = ('Moon')\reverse!      -- "nooM"
joined = ('ha')\rep 3, '-'        -- "ha-ha-ha"
code = ('A')\byte!                -- 65
chars = string.char 65, 66, 67    -- "ABC"
```

[lua-strings]: https://www.lua.org/manual/5.5/manual.html#6.4
