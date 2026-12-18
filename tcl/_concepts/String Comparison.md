# String Comparison

Because every Tcl value can be viewed as a string, distinguishing **textual** comparison from **numeric** comparison is essential for writing bug-free Tcl code.
Tcl provides explicit string operators inside `expr` along with `string` subcommands for case-insensitive comparison, prefix matching, and character-class inspection.

## String Comparison Operators in `expr`

Inside `expr` (and the condition blocks of `if` and `while`), Tcl provides six string comparison operators:

| Operator | Meaning | Example |
| --- | --- | --- |
| `eq` | String equal | `expr {"08" eq "8"}` -> `0` |
| `ne` | String not equal | `expr {$tag ne ""}` -> `1` |
| `lt` | Lexicographically less than | `expr {"ant" lt "bee"}` -> `1` |
| `gt` | Lexicographically greater than | `expr {"zoo" gt "ant"}` -> `1` |
| `le` | Lexicographically less than or equal | `expr {"a" le "a"}` -> `1` |
| `ge` | Lexicographically greater than or equal | `expr {"b" ge "a"}` -> `1` |

### Why Not Use `==`, `!=`, `<`, and `>` for Strings?

Relational operators like `==`, `!=`, `<`, `>`, `<=`, and `>=` attempt **numeric** comparison first whenever both operands look like numbers (including hex literals, scientific notation, `Inf`, and `NaN`), falling back to string comparison only when at least one operand is non-numeric:

```tcl
puts [expr {"08" == "8"}]      ;# => 1 (both parsed as integer 8)
puts [expr {"08" eq "8"}]      ;# => 0 (different strings)

puts [expr {"0x10" == "16"}]   ;# => 1 (0x10 is numeric 16)
puts [expr {"0x10" eq "16"}]   ;# => 0

puts [expr {"NaN" == "NaN"}]   ;# => 0 (IEEE 754 NaN is unequal to itself!)
puts [expr {"NaN" eq "NaN"}]   ;# => 1 (identical 3-character strings)
```

Using `eq`, `ne`, `lt`, `gt`, `le`, and `ge` guarantees pure character-by-character comparison regardless of input content, avoids unnecessary numeric parsing, and communicates your intent clearly.

### Codepoint Ordering

`lt`, `gt`, `le`, and `ge` (as well as `string compare` without `-nocase`) compare strings codepoint by codepoint in Unicode scalar order:

- Uppercase ASCII letters (`'A'`..`'Z'`, `U+0041`..`U+005A`) sort **before** lowercase ASCII letters (`'a'`..`'z'`, `U+0061`..`U+007A`), with underscore (`'_'`, `U+005F`) between them: `expr {"Z" lt "a"}` is true.
- Digits compare as text rather than magnitude: `expr {"10" lt "2"}` is `1` because `'1'` precedes `'2'`.

## `string equal` and `string compare`

When you need options that `expr` operators do not offer -- namely case-insensitive matching (`-nocase`) or bounded prefix comparison (`-length`) -- reach for `string equal` and `string compare`:

- `string equal ?-nocase? ?-length length? string1 string2` returns `1` or `0`.
- `string compare ?-nocase? ?-length length? string1 string2` returns `-1`, `0`, or `1` depending on whether `string1` is lexicographically less than, equal to, or greater than `string2`.

```tcl
# Case-insensitive equality without allocating lowercased copies:
puts [string equal -nocase "Content-Type" "content-type"]
# => 1

# Check whether $id starts with "tmp_" (4 characters):
set id "tmp_session_9"
puts [string equal -length 4 $id "tmp_"]
# => 1

# Combine both options for case-insensitive prefix matching:
puts [string equal -nocase -length 5 "HTTPS://example.com" "https"]
# => 1

# Codepoint order ('B' < 'a') vs. case-insensitive order:
puts [string compare "Beta" "alpha"]          ;# => -1
puts [string compare -nocase "Beta" "alpha"]  ;# => 1
```

Nuances of `-length` and `-nocase`:

- **Prefix checks without slicing**: `[string equal -length $n $str $prefix]` checks the first `$n` codepoints directly without allocating a temporary slice via `string range`.
- **Edge values of `-length`**: `-length 0` always considers the two strings equal (`string equal` returns `1`, `string compare` returns `0`).
  A negative `-length` is ignored, so Tcl compares the full strings.
  If `length` exceeds the length of one string, the shorter string is not padded -- `[string equal -length 10 "abc" "abcd"]` returns `0`.
- **Unicode case folding**: `-nocase` performs Unicode-aware single-codepoint case-insensitive comparison (`[string equal -nocase "CAFÉ" "café"]` returns `1`).

## Validating Character Classes (`string is`)

`string is` tests whether a string conforms to a character class or Tcl value format without throwing an error:

```tcl
string is class ?-strict? ?-failindex varname? string
```

### Character Classes

| Class | Matches |
| --- | --- |
| `alpha` | Any Unicode alphabetic letter (`"abc"`, `"café"`, `"λ"`) |
| `digit` | Any Unicode decimal digit (`"0"`-`"9"`, plus non-ASCII decimal digits such as `"١"`) |
| `alnum` | Any Unicode alphabetic or decimal-digit character |
| `wordchar` | Any Unicode `alnum` character or connector punctuation (such as `'_'`) |
| `lower` / `upper` | Any Unicode lowercase or uppercase letter |
| `space` | Any Unicode whitespace character (ASCII space, `\t`, `\n`, `\r`, `\v`, `\f`, `\u00a0`, etc.) |
| `ascii` | Any 7-bit ASCII codepoint (`U+0000` through `U+007F`) |
| `xdigit` | Hexadecimal digits (`0`-`9`, `a`-`f`, `A`-`F`) |
| `punct`, `graph`, `print`, `control` | Unicode punctuation, visible non-space, printable, or control characters |

~~~~exercism/note
In addition to character classes, `string is` also validates structured Tcl values covered in other concepts -- including `boolean`, `true`, `false`, `integer`, `entier`, `double`, `list`, and `dict`.
~~~~

### Unicode Classes vs. `ascii`

Classes such as `alpha`, `digit`, `alnum`, `wordchar`, `lower`, `upper`, and `space` follow **Unicode** character properties rather than ASCII-only tables:

```tcl
puts [string is alpha -strict "naïve"]     ;# => 1
puts [string is digit -strict "\u0661"]    ;# => 1 (Arabic-Indic digit 1)
puts [string is ascii -strict "naïve"]     ;# => 0 ('ï' is U+00EF)
```

When a protocol or identifier syntax requires **ASCII-only** letters, digits, or word characters, combine `string is ascii` with the desired class:

```tcl
proc valid_ascii_ident {s} {
    expr {
        [string is ascii -strict $s]
        && [string is alpha -strict [string index $s 0]]
        && [string is wordchar -strict $s]
    }
}

puts [valid_ascii_ident "user_1"]   ;# => 1
puts [valid_ascii_ident "1_user"]   ;# => 0
puts [valid_ascii_ident "café_1"]   ;# => 0
```

### `-strict` and `-failindex`

- **Always include `-strict` when empty strings are invalid**: Without `-strict`, `string is <class> ""` returns `1` for every class.
  With `-strict`, `""` returns `0`.
  - Omitting `-strict` is useful when validating Tk widgets, where an empty value (such as a field the user has not filled in yet) should not be treated as a failure.
- **Pinpointing invalid input with `-failindex varname`**: Pass a **variable name** (without `$`).
  When `string is` returns `0`, Tcl sets `varname` to the zero-based codepoint index of the first character that failed validation (`0` when `""` fails under `-strict`).
  When `string is` returns `1`, Tcl **does not modify** `varname` -- if `varname` was unset, it stays unset, and if it held a previous value, it keeps that value.

```tcl
set token "user-name_1"
if {![string is wordchar -strict -failindex pos $token]} {
    puts "Rejected '[string index $token $pos]' at index $pos"
}
# => Rejected '-' at index 4
```

## Common Pitfalls

- **Using `==` or `!=` to compare strings**: `expr {$a == $b}` treats `"08"` and `"8"` (or `"1.0"` and `"1"`) as equal and `"NaN"` as unequal to `"NaN"`.
  Use `eq` and `ne` for string equality.
- **Omitting `-strict` on `string is`**: `[string is alpha ""]` returns `1`.
  Write `[string is alpha -strict $s]` when non-empty text is required.
- **Assuming `string is digit` or `string is alpha` means ASCII only**: Both accept non-ASCII Unicode digits and letters.
  Add `[string is ascii -strict $s]` when restricting to ASCII.
- **Reading `-failindex` when `string is` returned `1`**: `varname` is only written on failure (`0`), so only read `$pos` inside the failure branch.
