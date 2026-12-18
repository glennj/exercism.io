# Strings

Every Tcl value has a string representation, and Tcl strings are **immutable**.
Subcommands of `string` never mutate a variable in place -- they compute and return a new string value, so you assign the result with `set` when you want to update a variable:

```tcl
set handle "  Ada  "
set handle [string trim $handle]
puts $handle
# => Ada
```

## Unicode Codepoints in Tcl 9

Tcl 9 represents strings natively across the full Unicode range (`U+0000` through `U+10FFFF`).
Every codepoint -- whether ASCII, accented Latin, CJK, or an emoji outside the Basic Multilingual Plane (BMP) -- has length `1` and occupies a single index position:

```tcl
set msg "Hi 🚀"
puts [string length $msg]
# => 4

puts [string index $msg 3]
# => 🚀
```

~~~~exercism/note
In Tcl 8.6, internal string indexing used 16-bit UTF-16 units, so characters above `U+FFFF` (such as `"🚀"` or `"🎵"`) had `string length` `2` and could be split in half by `string index`.
Tcl 9 removes that limitation so all `string` subcommands operate on full 21-bit Unicode codepoints.
~~~~

### Unicode Backslash Escapes

Outside braces `{...}`, Tcl supports two hexadecimal Unicode escapes:

- `\uXXXX`: 1 to 4 hex digits for BMP codepoints (`"\u00e9"` -> `"é"`).
- `\UXXXXXXXX`: 1 to 8 hex digits for any valid Unicode codepoint up to `0x10FFFF` (`"\U0001f3b5"` -> `"🎵"`).

Because `\u` and `\U` read hex digits greedily (up to 4 or 8 digits as long as the value stays at or below `0x10FFFF`), pad the escape to its full 4 or 8 digits whenever the next literal character is a hex digit (`0`-`9`, `a`-`f`, `A`-`F`):

```tcl
puts "\U0001f3b5a"
# => 🎵a
```

### Codepoints vs. Grapheme Clusters

`string length`, `string index`, and `string range` count **Unicode codepoints**, not extended grapheme clusters.
A character composed of a base letter followed by a combining mark (`"e\u0301"`) consists of two codepoints, whereas the precomposed character (`"\u00e9"`) is one:

```tcl
puts [string length "\u00e9"]
# => 1

puts [string length "e\u0301"]
# => 2
```

## Length, Indexing, and Slicing

- `string length string` returns the number of Unicode codepoints in `string`.
- `string index string charIndex` returns the codepoint at `charIndex`, or `""` if `charIndex` lies before `0` or past `end`.
- `string range string first last` returns the contiguous slice from `first` through `last`, **inclusive** on both ends.

### Index Expressions

Commands that accept string indices (`string index`, `string range`, `string toupper`, `string tolower`, `string totitle`) understand several index forms:

| Index Form | Meaning |
| --- | --- |
| `0`, `1`, `2`, ... | Zero-based codepoint offset from the start |
| `end` | Index of the last codepoint (`[string length $s] - 1`) |
| `end-N` | `N` codepoints before the last codepoint |
| `M+N` / `M-N` | Integer offset added to or subtracted from integer `M` |

Whitespace is **not** permitted around `+` or `-` in an index expression:

```tcl
set word "scripting"

puts [string index $word end-2]
# => i

# Dynamic offsets work when substituted without spaces:
set offset 3
puts [string range $word 0+$offset end-$offset]
# => ipt
```

Writing `"end - 2"` with spaces raises an error (`bad index "end - 2": must be integer?[+-]integer? or end?[+-]integer?`).

### Out-of-Bounds Behavior

Neither `string index` nor `string range` raises an error when a valid index expression falls outside the string's bounds:

- `string index` returns an empty string (`""`) for negative indices or indices past `end`.
- `string range` clamps `first` below `0` to `0`, clamps `last` past `end` to `end`, and returns `""` whenever `first` is greater than `last` (including on an empty string).

```tcl
puts [string index "abc" -1]       ;# => ""
puts [string index "abc" 50]       ;# => ""
puts [string range "abcdef" 3 99]  ;# => def
puts [string range "abcdef" 4 2]   ;# => ""
```

## Trimming Characters (`trim`, `trimleft`, `trimright`)

- `string trim string ?chars?` removes leading and trailing characters.
- `string trimleft string ?chars?` removes leading characters only.
- `string trimright string ?chars?` removes trailing characters only.

When `chars` is omitted, Tcl strips ASCII whitespace (space, `\t`, `\n`, `\r`, `\v`, `\f`) as well as Unicode whitespace characters (such as non-breaking space `\u00a0`):

```tcl
puts [string trim "\u00a0  padded text \t\n"]
# => padded text
```

When `chars` is provided, it specifies a **set of characters** to strip repeatedly from the ends -- **not** a literal prefix or suffix substring:

```tcl
puts [string trim "[[heading]]" "[]"]
# => heading

# Pitfall: ".html" means the set {., h, t, m, l}, NOT the suffix ".html"!
puts [string trimright "month.html" ".html"]
# => mon
```

In `"month.html"`, `string trimright` removes `.html` and then keeps stripping `'t'` and `'h'` from `"month"` because both letters belong to the set `".html"`.

## Case Conversion (`toupper`, `tolower`, `totitle`)

All three case-conversion subcommands perform Unicode-aware single-codepoint case mapping and accept optional `first` and `last` index bounds:

- `string toupper string ?first? ?last?`
- `string tolower string ?first? ?last?`
- `string totitle string ?first? ?last?`

When `first` is given without `last`, `last` defaults to `first` (affecting a single character).
When both `first` and `last` are given, only the inclusive slice `first..last` changes case while surrounding characters remain untouched:

```tcl
# Uppercase just index 0, leaving the rest of the string as-is:
puts [string toupper "camelCase" 0]
# => CamelCase

# Lowercase a slice in the middle:
puts [string tolower "HTTP_Server" 0 3]
# => http_Server
```

`string totitle` converts the single character at `first` (default `0`) to Unicode titlecase (or uppercase) and converts every character from `first+1` through `last` (default `end`) to lowercase:

```tcl
puts [string totitle "mIDNIGHT EXPRESS"]
# => Midnight express
```

Note the difference between `[string toupper $s 0]` and `[string totitle $s]`: `toupper $s 0` uppercases index `0` without altering indices `1..end`, whereas `totitle $s` also lowercases indices `1..end`.

## Choosing How to Concatenate Strings

Tcl offers three common ways to combine strings, each suited to a slightly different job:

| Approach | Mutates Variable? | Best When |
| --- | --- | --- |
| `"$a-$b"` | No | Interpolating variables into a short template with literal text |
| `[string cat $a "-" $b]` | No | Joining arbitrary values cleanly without double-quote escaping rules |
| `append buf $chunk` | Yes (in place) | Accumulating pieces into an existing variable across multiple steps or loops |

`string cat ?string1? ?string2 ...?` is especially handy when building a return value from command substitutions or strings that contain quotes, brackets, or backslashes, and `[string cat]` with zero arguments returns `""`:

```tcl
proc wrap_braces {text} {
    return [string cat "{" $text "}"]
}

puts [wrap_braces "unquoted"]
# => {unquoted}
```

## Common Pitfalls

- **Discarding the return value**: `string trim $s` and `string toupper $s` do not modify `s`.
  Rebind the variable with `set s [string trim $s]` if you want to keep the result.
- **Half-open vs. inclusive ranges**: Unlike `s[0:3]` in Python or Go, `[string range $s 0 3]` returns **4** characters (indices `0`, `1`, `2`, and `3`).
- **Spaces in index arithmetic**: Write `end-1` or `$i+1`, never `"end - 1"`.
- **Treating `trim` `chars` as a substring**: `string trimleft` and `string trimright` strip any character from a character set, not an exact prefix or suffix word.
- **Expecting `string totitle` to capitalize every word**: `string totitle "two words"` produces `"Two words"`, not `"Two Words"`.
