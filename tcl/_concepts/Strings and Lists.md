# Strings and Lists

Tcl treats strings and lists as distinct abstractions with explicit conversion commands (`split` and `join`), alongside `string map` for single-pass key-value text substitution.

## Splitting Strings (`split`)

`split string ?splitChars?` returns a list whose elements are the segments of `string` separated by any character in `splitChars`:

```tcl
set line "2026-04-15|WARN|disk almost full"
set parts [split $line "|"]
puts [lindex $parts 1]
# => WARN
```

### Character-Set Behavior and Empty Elements

`splitChars` is a **set of single characters**, not a literal multi-character separator.
If you pass `", "` as `splitChars`, Tcl splits on every comma **and** every space, producing an empty element `{}` between them:

```tcl
puts [split "one, two, three" ", "]
# => one {} two {} three
```

When two separator characters appear next to each other, or at the very start or end of `string`, `split` preserves the empty segment between them:

```tcl
puts [split ":a::b:" ":"]
# => {} a {} b {}
```

An empty input string `""` always produces an empty list `{}` regardless of `splitChars`:

```tcl
puts [llength [split "" ":"]]
# => 0
```

### Default Whitespace vs. Splitting into Characters

When `splitChars` is omitted, `split` splits on any standard ASCII whitespace character (space, tab, newline, carriage return, vertical tab, or form feed).
Because it still splits on each individual whitespace character, consecutive spaces yield empty elements:

```tcl
puts [split "  a  b  "]
# => {} {} a {} b {} {}
```

Passing an empty string `""` as `splitChars` splits `string` into a list of individual Unicode codepoints:

```tcl
puts [split "hello 🎵" ""]
# => h e l l o { } 🎵
```

## Joining Lists (`join`)

`join list ?joinString?` concatenates all elements of `list` into a single string, inserting `joinString` between adjacent elements.
If `joinString` is omitted, it defaults to a single space `" "`.
Unlike `split`, `joinString` is inserted verbatim and may be empty or multiple characters long:

```tcl
set tags [list "tcl" "strings" "lists"]

puts [join $tags ", "]
# => tcl, strings, lists

puts [join $tags ""]
# => tclstringslists

puts [join {} ", "]
# => ""

puts [string length [join {} ", "]]
# => 0
```

A list with zero elements returns `""`, and a list with one element returns that element without adding `joinString`.

### Round-Tripping with `split` and `join`

Because `split` preserves empty elements and `join` inserts `joinString` between every pair of elements, `join [split $s $ch] $ch` reproduces `$s` exactly for any single character `$ch`:

```tcl
set original ":a::b:"
set roundtrip [join [split $original ":"] ":"]
puts $roundtrip
# => :a::b:
```

## Multi-Pattern Replacement (`string map`)

`string map ?-nocase? mapping string` replaces occurrences of keys in `string` with their corresponding values from `mapping`.
The `mapping` argument is a flat Tcl list containing an even number of elements (`{key1 val1 key2 val2 ...}`):

```tcl
set template "Hello, {name}! Welcome to {track}."
puts [string map [list "{name}" "Ada" "{track}" "Tcl"] $template]
# => Hello, Ada! Welcome to Tcl.
```

Use `list` to build `mapping` whenever any key or replacement value comes from a variable.

### Single-Pass Semantics

`string map` scans `string` from left to right in a **single pass**.
Once a key matches and its replacement is written to the output, scanning resumes immediately after the matched key in the original string.
Replacement text is never re-matched by later or earlier entries in `mapping`:

```tcl
# Swapping "a" and "b" works directly without a temporary placeholder
puts [string map {"a" "b" "b" "a"} "abracadabra"]
# => barbcbdbarb
```

### Key Order Precedence

At each character position in `string`, `string map` checks keys in the order they appear in `mapping` and applies the **first** key that matches.
Place longer or more specific keys before shorter prefixes when keys overlap:

```tcl
puts [string map {"a" "Y" "ab" "X"} "aba"]
# => YbY

puts [string map {"ab" "X" "a" "Y"} "aba"]
# => XY
```

An empty key `""` in `mapping` is ignored and never matches.

### Case-Insensitive Matching (`-nocase`)

Pass `-nocase` before `mapping` to match keys without regard to letter case.
The replacement values themselves are still inserted with their exact casing:

```tcl
set msg "Error: disk full; error code 28"
puts [string map -nocase {"error" "WARN"} $msg]
# => WARN: disk full; WARN code 28
```
