# About

The `re` module matches **Parsing Expression Grammars** (PEGs) written as text.
It is built on the LPeg library, and is loaded with `require 're'`.
PEGs can do things that Lua patterns cannot: choose between alternatives, repeat groups, look ahead, and match nested structures.

## Functions

| Function | Result |
| --- | --- |
| `re.match subject, pattern, init` | for a match starting at `init` (default 1): the captures, or, without captures, the position after the match |
| `re.find subject, pattern, init` | the start and end positions of the first match anywhere from `init`; captures are not returned |
| `re.gsub subject, pattern, repl` | the subject with every match replaced |
| `re.compile pattern, defs` | a reusable pattern object |

`match` and `find` return `nil` on failure.
`match` is **anchored**: it only tries at the starting position.
The pattern does not have to consume the whole subject, so end it with `!.` when it should.

```moonscript
re = require 're'

re.match "abc123", "%a+"       -- 4
re.match "abc123", "%a+ !."    -- nil
re.match "abc123", "%d+", 4    -- 7
re.find "abc123", "%d+"        -- 4, 6
```

The `repl` argument of `re.gsub` can be a string, a table, or a function.
In a string, `%1` stands for the first capture and `%0` for the whole match; use `%0` when the pattern has no captures.
A table is looked up with the first capture, or the whole match, and a `nil` result leaves the match unchanged.
Unlike with `string.gsub`, a function must not return `nil` or `false`, and a table must not hold `false`, or `re.gsub` raises an error.
Return the match itself to leave it unchanged.

```moonscript
re.gsub "a1 b2", "{%a} {%d}", "%2%1"                    -- "1a 2b"
re.gsub "hi bob", "%a+", {bob: "Bob"}                   -- "hi Bob"
re.gsub "3 cats", "%d+", (n) -> tonumber(n) + 1         -- "4 cats"
```

## Syntax

Whitespace between the parts of a pattern is ignored, and `--` starts a comment.

| Pattern | Matches |
| --- | --- |
| `'text'`, `"text"` | literal text; there are no escape sequences inside the quotes |
| `[abc]`, `[a-z]`, `[^a-z]` | a character in, or not in, a set |
| `.` | any character |
| `%a`, `%d`, `%w`, `%s`, `%l`, `%u`, `%p`, `%x`, `%c` | letter, digit, letter or digit, whitespace, lowercase, uppercase, punctuation, hexadecimal digit, control character; a capital letter negates |
| `%nl` | a newline |
| `p q` | sequence |
| `p / q` | ordered choice |
| `p?`, `p*`, `p+` | optional, zero or more, one or more |
| `p^n`, `p^+n`, `p^-n` | exactly, at least, at most `n` |
| `&p`, `!p` | and-predicate, not-predicate |
| `(p)` | grouping |
| `name`, `<name>` | a rule in the grammar; the two forms mean the same |

To match a quote character, wrap it in the other kind of quote.

Several habits from Lua patterns do not carry over:

- Parentheses only group; use `{ }` to capture.
- `%` cannot escape a punctuation character, even inside a set.
- There is no `$` or `-` repetition; use `!.` for the end of the subject.
- `^` is used for counts, and inside a set to negate it.

In a set, a class followed by a letter, digit, or `_` is read as a longer name, so `[%d_]` is an error.
Put those characters before the class: `[_%d]`.

## PEG semantics

A Lua pattern can give back characters and try again when the rest of the pattern fails.
A PEG cannot go back into a choice or repetition that has already succeeded.

In `p / q`, once `p` succeeds, `q` is never tried, even if something later fails:

```moonscript
re.match "ab", "('a' / 'ab') !."  -- nil
re.match "ab", "('ab' / 'a') !."  -- 3
```

Repetition is also **possessive**: it takes everything it can and gives nothing back.

```moonscript
re.match "aaa", "'a'* 'a'"       -- nil
re.match '"hi"', "'\"' .* '\"'"  -- nil: .* consumed the closing quote
re.match '"hi"', "'\"' [^\"]* '\"'"  -- 5
```

Use predicates to say where a repetition should stop, such as `(!'end' .)*`.

A predicate looks ahead without consuming anything: `&p` succeeds only if `p` matches here, and `!p` succeeds only if `p` does not.

```moonscript
-- "cat" as a whole word
re.match "cat!", "'cat' !%a"  -- 4
re.match "cats", "'cat' !%a"  -- nil
```

There is no option to ignore case.
Spell out both cases, such as `[Oo][Kk]`, or lowercase the subject first.

## Grammars

A grammar is a list of rules `name <- pattern`.
Matching starts with the first rule.
Rules may be recursive, so nested structures are easy to describe:

```moonscript
braces = [[
  text  <- (block / [^{}])* !.
  block <- '{' (block / [^{}])* '}'
]]

re.match "f{a, g{b}}", braces  -- 11
re.match "f{a, g{b}", braces   -- nil
```

A rule must consume something before it calls itself.
A rule such as `sum <- sum '+' %d+` is **left-recursive**, and `re` rejects it.
Write it with repetition instead: `sum <- %d+ ('+' %d+)*`.

A `[[...]]` string ends at the first `]]`, so use `[=[...]=]` for a pattern that contains `]]`.

## Captures

| Pattern | Produces |
| --- | --- |
| `{p}` | the text matched by `p`, followed by any captures inside it |
| `{}` | the current position |
| `{\| p \|}` | a table of the captures in `p` |
| `{:name: p :}` | the capture of `p` (or the matched text if it has none), stored under `name` in the enclosing table |
| `{~ p ~}` | the text matched by `p`, with each capture inside replaced by its value |
| `=name` | matches the same text that the group `name` captured |
| `p -> 'text'` | the string, with `%1`, `%2`, ... replaced by captures |
| `p -> number` | only the capture with that number |
| `p -> {}` | a table of the captures, like `{\| p \|}` |
| `p -> name` | the result of the function `name`, or a lookup if `name` is a table |

### Named captures

Named groups build tables with keys:

```moonscript
entry = re.match "size=10", "{| {:key: %a+ :} '=' {:value: %d+ :} |}"
-- {key: "size", value: "10"}
```

### Substitution

`{~ ~}` copies the matched text, replacing the captured parts:

```moonscript
re.match "a, b, c", "{~ (', ' -> ' and ' / .)* ~}"  -- "a and b and c"
```

### Back-references

`=name` requires the same text again.
Below, `! =quote .` means "any character that is not the opening quote":

```moonscript
quoted = "{:quote: ['\"] :} {(! =quote .)*} =quote"

re.match "'it \"works\"'", quoted  -- 'it "works"'
```

## Definitions

The second argument of `re.compile` is a table of values the grammar may name.
`re.match` does not take one, so compile first.

```moonscript
UNITS = {k: 1000, m: 1000000}
amount = (digits, unit) -> tonumber(digits) * UNITS[unit]

AMOUNT = re.compile "({%d+} {[km]}) -> amount", {:amount}
AMOUNT\match "5k"  -- 5000
```

A name after `%` also comes from this table, so you can reuse a compiled pattern:

```moonscript
num = re.compile "%d+ ('.' %d+)?"
PERCENT = re.compile "{%num} '%'", {:num}

PERCENT\match "12.5%"  -- "12.5"
```

### Match-time captures

`p => name` calls the function **while matching**, as `name(subject, position, ...)`.
`position` is just past the text matched by `p`, and `...` are its captures, or the whole match if it has none.
Returning `true` accepts the match, and `false` or `nil` rejects it.
The captures of `p` are not returned by `match`:

```moonscript
is_even = (subject, position, digits) -> tonumber(digits) % 2 == 0
EVEN = re.compile "{%d+} => is_even", {:is_even}

EVEN\match "42"  -- 3
EVEN\match "7"   -- nil
```

### Accumulating

`p >> name` combines captures from left to right.
It follows an earlier capture, which is the starting value.
The function is called with the value so far and the captures of `p`, and its result becomes the new value:

```moonscript
add = (total, digits) -> total + tonumber(digits)
SUM = re.compile "%d+ -> tonumber ('+' %d+ >> add)*", {:add, :tonumber}

SUM\match "1+2+39"  -- 42
```

## When to use what

Lua patterns are enough to find or replace simple shapes, and need no library.
Reach for `re` when you need alternatives, repeated groups, lookahead, or nesting.
To build patterns out of MoonScript values instead of text, use the underlying LPeg library.
