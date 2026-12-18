# Substrings

Tcl's `string` command includes subcommands for locating exact substrings (`string first`, `string last`), replacing or deleting character ranges (`string replace`), and inserting text at an index (`string insert`).
All of these commands operate on zero-based Unicode codepoint indices and return a new string rather than mutating a variable in place.

## Searching for Substrings (`string first`, `string last`)

Both search commands take a `needle` to look for, a `haystack` to search, and an optional bounding index:

- `string first needle haystack ?startIndex?` searches forward starting at `startIndex` (default `0`) and returns the index of the first character of the earliest match.
- `string last needle haystack ?lastIndex?` searches backward and returns the index of the first character of the latest match whose characters all fall at or before `lastIndex` (default `end`).

When `needle` does not appear within the search bounds, both commands return `-1`.

```tcl
set record "usr:alice:admin:active"

puts [string first ":" $record]
# => 3

puts [string first ":" $record 4]
# => 9

puts [string last ":" $record]
# => 15

puts [string last ":" $record 14]
# => 9
```

### Testing Whether a Substring Exists

When `needle` matches at the very start of `haystack`, `string first` returns `0`; when it is absent, `string first` returns `-1`.
Never treat that return value directly as a boolean, because Tcl treats `0` as false and `-1` as true.
Instead, compare the result explicitly against `0` or `-1` (in `expr`, `>=` returns `1` for true and `0` for false):

```tcl
set line "ERROR: disk full"

puts [expr {[string first "ERROR" $line] >= 0}]
# => 1
```

### Search Edge Cases

- **Empty `needle`**: Searching for `""` always returns `-1`, even when `haystack` is also `""`.
- **`lastIndex` covers the whole match**: In `string last`, the entire `needle` must fit at or before `lastIndex`, not just its starting character.
  For example, `[string last "ab" "xxabxx" 2]` returns `-1` because the `'b'` is at index `3`, whereas `[string last "ab" "xxabxx" 3]` returns `2`.
- **Out-of-bounds indices**: A `startIndex` before `0` is clamped to `0`, and a `startIndex` past `end` returns `-1`.
  Similarly, a `lastIndex` past `end` is clamped to `end`, and a `lastIndex` before `0` returns `-1`.

## Replacing and Deleting Ranges (`string replace`)

`string replace string first last ?newstring?` returns a copy of `string` with all characters from `first` through `last` (**inclusive**) replaced by `newstring`.
If `newstring` is omitted (or `""`), the specified range is removed:

```tcl
set tag "build-2026-01-alpha"

puts [string replace $tag 6 9 "2027"]
# => build-2027-01-alpha

puts [string replace $tag 13 end]
# => build-2026-01
```

Because strings are immutable, `string replace` does not change `$tag`; assign the return value back with `set` if you want to update the variable.

### Replacement Edge Cases

- **Index clamping**: If `first` is less than `0`, it is clamped to `0`.
  If `last` is greater than `end`, it is clamped to `end`.
- **No-op ranges**: If `last < first`, `first > end`, or `last < 0`, `string replace` returns `string` unchanged.

```tcl
puts [string replace "abcdef" -3 1 "X"]
# => Xcdef

puts [string replace "abcdef" 4 2 "X"]
# => abcdef

puts [string replace "abcdef" 10 12 "X"]
# => abcdef
```

## Inserting Text (`string insert`)

Introduced in Tcl 9.0, `string insert string index insertString` returns a copy of `string` with `insertString` placed immediately **before** the character at `index`:

```tcl
set item "report.txt"

puts [string insert $item 0 "2026-"]
# => 2026-report.txt

puts [string insert $item 6 "-final"]
# => report-final.txt
```

### How `end` Differs in `string insert`

In `string index`, `string range`, and `string replace`, `end` refers to the last character (`length - 1`).
In `string insert`, `end` refers to the position **after** the last character (`length`), making it natural to append text:

```tcl
set word "abcd"

puts [string insert $word 3 "X"]
# => abcXd

puts [string insert $word end-1 "X"]
# => abcXd

puts [string insert $word end "X"]
# => abcdX
```

### Insertion Edge Cases

- **Out-of-bounds clamping**: An `index` less than `0` clamps to `0` and prepends `insertString`.
  An `index` greater than or equal to the string length clamps to `end` and appends `insertString`.
- **Empty strings**: Inserting into `""` at `0` or `end` returns `insertString`, and inserting `""` returns `string` unchanged.

## Combining Lookup and Splicing

`string first` and `string last` pair naturally with `string range`, `string replace`, and `string insert` for structured text edits (using `if`, covered in [Conditionals][conditionals], to branch on `-1`):

```tcl
proc swap_extension {filename new_ext} {
    set dot [string last "." $filename]
    if {$dot == -1} {
        return [string insert $filename end ".$new_ext"]
    }
    return [string replace $filename $dot end ".$new_ext"]
}

puts [swap_extension "archive.tar.gz" "zip"]
# => archive.tar.zip

puts [swap_extension "Makefile" "bak"]
# => Makefile.bak
```

[conditionals]: https://exercism.org/tracks/tcl/concepts/conditionals
