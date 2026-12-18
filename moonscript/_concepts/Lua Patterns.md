# About

Lua's string library includes a compact pattern matcher.
**Patterns** resemble regular expressions but are much simpler, and they use `%` rather than a backslash as the escape character.

## The four pattern functions

| Function | Returns |
| --- | --- |
| `s\find pattern` | start and end positions of the first match, then any captures |
| `s\match pattern` | the captures of the first match, or the whole match if there are none |
| `s\gmatch pattern` | an iterator (a function that supplies one match each time a `for` loop asks) |
| `s\gsub pattern, repl` | a new string with matches replaced, and the number of matches |

`find` and `match` return `nil` when nothing matches.
Some of these functions return more than one value, which you can receive with several variables, as in `first, last = s\find pattern`.
`find` and `match` also accept a third argument, the position to start searching from:

```moonscript
text = "a1 b2 c3"

text\match "%d"     -- "1"
text\match "%d", 3  -- "2"
```

`find` can also search for plain text, ignoring special characters, if you pass `true` as the fourth argument:

```moonscript
first, last = ("cost: $4.50")\find "$4.", 1, true
-- first is 7, last is 9
```

## Character classes and sets

| Class | Matches | Opposite |
| --- | --- | --- |
| `.` | any character | |
| `%a` | letters | `%A` |
| `%d` | digits | `%D` |
| `%w` | letters and digits | `%W` |
| `%s` | whitespace | `%S` |
| `%p` | punctuation | `%P` |
| `%u` | uppercase letters | `%U` |
| `%l` | lowercase letters | `%L` |
| `%x` | hexadecimal digits | `%X` |
| `%c` | control characters | `%C` |

A set in square brackets matches any one of its members.
It can mix single characters, ranges, and classes, and a leading `^` negates it:

```moonscript
("id: user_42!")\match "[%w_]+$"  -- nil, because of the "!"
("id: user_42")\match "[%w_]+$"   -- "user_42"
("a,b;c")\match "[^,;]+"          -- "a"
```

These classes work on single bytes, so they do not recognise accented or other non-ASCII letters in UTF-8 text.

## Quantifiers

- `+` repeats one or more times, taking as many characters as it can.
- `*` repeats zero or more times, taking as many as it can.
- `-` repeats zero or more times, taking as few as it can.
- `?` makes the item optional.

A quantifier applies only to the single character, class, or set before it.

```moonscript
quoted = [[say "yes" or "no"]]

quoted\match '".*"'  -- '"yes" or "no"'
quoted\match '".-"'  -- '"yes"'
```

An alternative to the lazy `-` is a negated set, such as `'"[^"]*"'`, which cannot run past the closing quote.

## Anchors

`^` at the start of a pattern ties it to the beginning of the string, and `$` at the end ties it to the end.
Use both to check that the whole string has a given shape:

```moonscript
is_number = (s) -> s\match("^%-?%d+$") != nil

is_number "-42"   -- true
is_number "42px"  -- false
```

## Escaping special characters

These characters are special: `^ $ ( ) % . [ ] * + - ?`.
Prefix any of them with `%` to match it literally.
The hyphen is an easy one to forget:

```moonscript
("well-known")\match "well-known"   -- nil
("well-known")\match "well%-known"  -- "well-known"
```

To use arbitrary text inside a pattern, escape every punctuation character first.
In the replacement below, `%%` produces a `%` and `%0` is the matched character, so each punctuation character gets a `%` in front:

```moonscript
escape = (s) -> (s\gsub "%p", "%%%0")

("price (USD)")\match escape("(USD)")  -- "(USD)"
```

## Captures

Parentheses capture parts of a match.
Captures are returned in the order of their opening parentheses:

```moonscript
year, month, day = ("due 2026-03-14")\match "(%d+)%-(%d+)%-(%d+)"
-- year is "2026", month is "03", day is "14"
```

Inside a pattern, `%1` matches the same text as the first capture again.
Below, `([\"'])` captures whichever quote opens the string, `(.-)` captures the text, and `%1` requires the same quote to close it.
The `[[...]]` brackets make a string that may contain both kinds of quote:

```moonscript
quote, body = ([[x = 'it "works"']])\match "([\"'])(.-)%1"
-- quote is "'", body is 'it "works"'
```

### Position captures

An empty pair of parentheses captures the current position as a number:

```moonscript
start, stop = ("hello world")\match "()wor()"
-- start is 7, stop is 10
```

## `gmatch`

`gmatch` returns an iterator, so it goes straight into a `for` loop:

```moonscript
words = {}
for word in ("to be or not")\gmatch "%a+"
  table.insert words, word
-- words is {"to", "be", "or", "not"}
```

## `gsub`

The replacement argument can take three forms.

A **string**, in which `%0` is the whole match, `%1` to `%9` are captures, and `%%` is a literal percent sign:

```moonscript
("2026-03-14")\gsub "(%d+)%-(%d+)%-(%d+)", "%3/%2/%1"  -- "14/03/2026", 1
```

A **table**, indexed with the first capture (or the whole match):

```moonscript
units = {km: "kilometres", h: "hour"}
("90 km per h")\gsub "%a+", units  -- "90 kilometres per hour", 3
```

A **function**, called with all the captures (or the whole match):

```moonscript
("a=1 b=2")\gsub "(%a)=(%d)", (key, value) -> "#{key\upper!}:#{tonumber(value) * 10}"
-- "A:10 B:20", 2
```

If the table or function produces `nil` or `false`, the original text is kept.
Note that the count includes those matches too.

An optional fourth argument limits the number of replacements:

```moonscript
("a a a")\gsub "a", "b", 2  -- "b b a", 2
```

Because `gsub` returns two values, wrap it in parentheses when you only want the string:

```moonscript
squeeze = (s) -> (s\gsub "%s+", " ")
squeeze "too    many   spaces"  -- "too many spaces"
```

## Balanced matches: `%b`

`%b` takes two characters, an opener and a closer.
`%b[]` matches from a `[` to the `]` that closes it, including any pairs nested inside:

```moonscript
("list[a[1]] = 2")\match "%b[]"  -- "[a[1]]"
```

## Frontier pattern: `%f`

`%f[set]` matches a position rather than any characters.
The character after that position must be in the set, and the character before it must not be.
The start and end of the string count as the character `\0`, so `%f[%a]` can match at the very start of a string, and `%f[%A]` at the very end.

```moonscript
count = 0
for _ in ("the other theme, the end")\gmatch "%f[%a]the%f[%A]"
  count += 1
-- count is 2
```

## How patterns differ from regular expressions

If you know regular expressions from another language, watch for these differences:

- The escape character is `%`, not `\`: digits are `%d`.
- There is no "either/or" operator: you cannot write `cat|dog`.
  Match something more general and check the result, or try several patterns.
- Quantifiers cannot apply to a group: in `(ab)+`, the `+` is just a literal plus sign.
- There are no counted repetitions such as `{3}`.
  Write the class several times, as in `%d%d%d`.
- The non-greedy quantifier is `-`, not `*?`.
- There is no `\b` word boundary; use `%f`.
- There are no lookaheads, named groups, or options such as case-insensitive matching.

For more complex parsing, such as nested expressions, MoonScript programs often use the LPeg library.
