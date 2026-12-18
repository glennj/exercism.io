# About

Lua strings are sequences of bytes with no built-in notion of text encoding.
Most text today is encoded as **UTF-8**, where each Unicode **codepoint** occupies one to four bytes.
The `utf8` library lets you work with codepoints instead of bytes.

## What works on bytes

The `#` operator and the `string` library count and cut bytes:

```moonscript
text = "naïve"

#text          -- 6
utf8.len text  -- 5
text\byte 3    -- 195, the first of the two bytes of ï
```

So `sub` can cut a character in half, and `reverse` puts the bytes of each multi-byte character in the wrong order.
`upper` and `lower` normally change only the unaccented English letters:

```moonscript
("élan")\upper!  -- "éLAN"
```

Some byte operations are still safe.
Concatenation never breaks a character.
The string method `find`, which searches for one string inside another, also locates UTF-8 text correctly.
The positions it reports are byte positions.

## Writing codepoints in literals

Inside a string literal, `\u{...}` inserts the codepoint with that hexadecimal number.
For example, `é` is codepoint 233, which is `e9` in hexadecimal:

```moonscript
"\u{e9}"      -- "é"
"\u{4E16}"    -- "世"
"\u{1F319}"   -- "🌙"
```

## `utf8.len`

`utf8.len s` returns the number of codepoints.
Pass two byte positions to count only the characters that start between them:

```moonscript
utf8.len "café", 1, 3  -- 3
```

If it meets bytes that are not valid UTF-8, it returns `nil` and the position of the first bad byte:

```moonscript
-- \xff inserts a single byte that is never valid in UTF-8
count, bad_position = utf8.len "ab\xffcd"
-- count is nil, bad_position is 3
```

## `utf8.char` and `utf8.codepoint`

`utf8.char` builds a string from any number of codepoints:

```moonscript
utf8.char 77, 111, 111, 110  -- "Moon"
```

`utf8.codepoint s, i, j` returns the codepoints of all characters that start between byte positions `i` and `j`.
`i` defaults to `1`, and `j` defaults to `i`, so with neither you get just the first character:

```moonscript
utf8.codepoint "né"        -- 110
utf8.codepoint "né", 1, -1  -- 110, 233
```

## `utf8.codes`

`utf8.codes` iterates over a string, giving each character's starting byte position and codepoint:

```moonscript
shifted = {}
for _, code in utf8.codes "HAL"
  table.insert shifted, utf8.char(code + 1)
table.concat shifted  -- "IBM"
```

It stops the program with an error if it meets invalid UTF-8.
If a string comes from outside your program, check it with `utf8.len` first.

## `utf8.charpattern`

`utf8.charpattern` is a Lua pattern (a short description of text to search for) that matches one UTF-8 character.
The string method `gmatch` loops over every match, so together they give you each character as a string:

```moonscript
letters = {}
for letter in ("né!")\gmatch utf8.charpattern
  table.insert letters, letter
-- letters is {"n", "é", "!"}
```

On a string that is not valid UTF-8 it can give wrong results, so check with `utf8.len` first.

## `utf8.offset`

`utf8.offset s, n` converts a character number into byte positions.
Since Lua 5.5 it returns two values: where the `n`th character starts and where it ends.

```moonscript
s = "a世b"

utf8.offset s, 2   -- 2, 4
utf8.offset s, 3   -- 5, 5
utf8.offset s, -1  -- 5, 5
utf8.offset s, 9   -- nil
```

`s` has three characters, but you can still ask for a fourth: `utf8.offset s, 4` gives `6, 6`, one past the last byte.
This helps when slicing "everything before character `n`", because you can always take the bytes before its start.

To find which character a byte belongs to, pass `0` as `n` and the byte position as the third argument:

```moonscript
-- byte 3 is inside 世, which occupies bytes 2 to 4
utf8.offset "a世b", 0, 3  -- 2, 4
```

## Characters are not always codepoints

What a reader sees as one character can be several codepoints.
An accented letter may be stored as a plain letter followed by a combining accent, and many emoji are made of several codepoints in a row:

```moonscript
composed = "\u{e9}"     -- é as one codepoint
combined = "e\u{301}"   -- é as e plus an accent

utf8.len composed     -- 1
utf8.len combined     -- 2
composed == combined  -- false
```

The `utf8` library works with codepoints only.
It does not group them into visible characters, or change the case of non-English letters.
It also does not convert between the one-codepoint and two-codepoint spellings of `é`.
