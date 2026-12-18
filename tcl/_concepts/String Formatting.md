# About String Formatting

Tcl provides two pairs of formatting and parsing commands: `format` and `scan` for human-readable text, and `binary format` and `binary scan` for raw byte sequences.
Together, they cover everything from aligned reports and log parsing to compact binary protocols.

## Formatting Text with `format`

The `format` command follows C `sprintf` conventions:

```text
format formatString ?arg arg ...?
```

Each `%` specifier in `formatString` takes the form:

```text
%[position$][flags][width][.precision]type
```

Brace `formatString` whenever it uses positional `$` specifiers so Tcl does not attempt variable substitution before `format` runs.

### Conversion Specifiers

| Specifier | Output | Example |
| :--- | :--- | :--- |
| `%s` | String | `format "%s" "hello"` -> `hello` |
| `%c` | Unicode character from integer codepoint | `format "%c" 65` -> `A` |
| `%d`, `%i` | Signed decimal integer | `format "%d" -42` -> `-42` |
| `%u` | Unsigned decimal integer | `format "%u" 42` -> `42` |
| `%o` | Unsigned octal integer | `format "%o" 64` -> `100` |
| `%x`, `%X` | Unsigned hexadecimal (lower / upper) | `format "%X" 255` -> `FF` |
| `%b` | Unsigned binary integer | `format "%b" 10` -> `1010` |
| `%f` | Fixed-point decimal | `format "%.2f" 3.14159` -> `3.14` |
| `%e`, `%E` | Scientific notation | `format "%.2e" 1234.5` -> `1.23e+03` |
| `%g`, `%G` | Compact `%f` or `%e` | `format "%g" 0.0001` -> `0.0001` |
| `%%` | Literal `%` character | `format "%d%%" 95` -> `95%` |

### Flags, Width, Precision, and Positional Arguments

- `-` left-aligns the value within its field width (`%-10s`).
- `+` always prints a sign (`+` or `-`) for signed numbers (`%+d`).
- A space `' '` prepends a space before positive signed numbers (`% d`).
- `0` pads numeric values on the left with zeros (`%05d`).
- `#` selects alternate form (for example `0x` for `%#x`, `0o` for `%#o`, or forcing a decimal point in `%#f`).
- `*` reads width or precision dynamically from the next argument (`format "%*d" 5 42`).
- `n$` selects the `n`-th argument (1-based) and allows reusing arguments across multiple specifiers:

```tcl
puts [format {%2$s: %1$d (0x%1$02X)} 255 "Byte"]
# => Byte: 255 (0xFF)
```

Do not mix positional and non-positional specifiers in one format string.
If any specifier uses `n$`, they all must, otherwise `format` raises an error.

## Parsing Text with `scan`

The `scan` command parses `string` using C `sscanf`-style specifiers:

```text
scan string formatString ?varName varName ...?
```

When variable names are provided, `scan` assigns each matched value to its corresponding variable and returns the count of successful conversions.
If the end of `string` is reached before any conversion occurs, `scan` returns `-1`.

```tcl
set res [scan "temp=23.5C" "temp=%f%s" value unit]
puts "res=$res value=$value unit=$unit"
# => res=2 value=23.5 unit=C
```

### Specifier Behavior and Pitfalls

- Whitespace in `formatString` matches zero or more whitespace characters in `string`.
- `%s` skips leading whitespace and reads up to the next whitespace character.
- `%c` reads a single character (or `width` characters if a width is given, such as `%4c`) without skipping leading whitespace.
- `%[chars]` and `%[^chars]` read characters matching (or not matching) the set without skipping leading whitespace.
- To include `]` in a scanset, place it immediately after `[` or `[^` (for example `%[^]]` matches everything up to `]`).
- `%*` suppresses assignment so the matched field is skipped without needing a variable.
- `%n` stores the number of characters consumed so far (does not increment the conversion count).
- Adding a maximum width (for example `%8s` or `%4d`) caps how many characters a specifier consumes.

Always brace `formatString` when using `%[...]` so Tcl does not treat `[...]` as command substitution:

```tcl
set line {[ERROR] code=503 msg="Service Unavailable"}
set n [scan $line {[%[^]]] code=%d msg="%[^"]"} level code msg]
puts "n=$n level=$level code=$code msg=$msg"
# => n=3 level=ERROR code=503 msg=Service Unavailable
```

## Packing and Unpacking Bytes with `binary format` and `binary scan`

In Tcl 9, text strings hold Unicode codepoints, while `binary format` produces a raw byte array (each element in `\u0000` through `\u00FF`).

```text
binary format formatString ?arg arg ...?
binary scan string formatString ?varName varName ...?
```

### Common Specifiers

| Specifier | Meaning | Endianness / Notes |
| :--- | :--- | :--- |
| `c` | 8-bit integer | Add `u` on `binary scan` (`cu`) for unsigned |
| `s`, `S` | 16-bit integer | `s` little-endian, `S` big-endian (`su`/`Su` unsigned) |
| `i`, `I` | 32-bit integer | `i` little-endian, `I` big-endian (`iu`/`Iu` unsigned) |
| `w`, `W` | 64-bit integer | `w` little-endian, `W` big-endian (`wu`/`Wu` unsigned) |
| `f`, `r`, `R` | 32-bit IEEE float | `f` native, `r` little-endian, `R` big-endian |
| `d`, `q`, `Q` | 64-bit IEEE double | `d` native, `q` little-endian, `Q` big-endian |
| `a`, `A` | Byte string | `a` NUL-pads / keeps all bytes; `A` space-pads / strips trailing spaces and NULs |
| `h`, `H` | Hexadecimal digits | `h` low-nibble first, `H` high-nibble first |
| `b`, `B` | Binary bits | `b` low-bit first, `B` high-bit first |
| `x` | Skip / NUL-fill | Writes NUL bytes in `format`, skips bytes in `scan` |
| `X` | Back up | Moves cursor backward |
| `@` | Absolute offset | Moves cursor to byte index |

### Choosing Byte Order

Endianness is the order in which the bytes of a multi-byte number are stored.
A big-endian specifier (`S`, `I`, `W`) stores the most significant byte first, so `258` (`0x0102`) is stored as `01 02`.
A little-endian specifier (`s`, `i`, `w`) stores the least significant byte first, so `258` is stored as `02 01`.

The format or protocol you are working with decides the byte order, not personal preference:

- Use big-endian for network protocols, which use "network byte order", and for any format whose specification says big-endian.
- Use little-endian when the specification says so, as many file formats and the native layout of x86 and ARM processors do.
- If you design the format yourself, pick one byte order, use it consistently, and document it.
  Big-endian is the usual convention, and it is easier to read in a hex dump.

### Scanning with the Same Specifiers

Always scan data with the same byte order that was used to format it.
The bytes are not labelled, so a mismatch does not raise an error, it silently produces a different number:

```tcl
set data [binary format S 258]

binary scan $data S correct
puts $correct
# => 258

binary scan $data s wrong
puts $wrong
# => 513
```

The same holds for every other specifier: the width (`c`, `s`, `i`, `w`), the signedness (use `u` on `binary scan` for unsigned values), and the string type (`a` or `A`) should mirror what `binary format` used.

The one exception is `*` on an integer specifier.
In `binary format`, `cu*` packs exactly the list you give it.
In `binary scan`, `cu*` reads every remaining byte, so it also swallows any fields that follow it, and no error is raised:

```tcl
set data [binary format "cu* S a4" {10 20 30} 512 LOG]

set n [binary scan $data "cu* S A4" values port tag]
puts "n=$n values=$values"
# => n=1 values=10 20 30 2 0 76 79 71 0
```

Here `port` and `tag` are never assigned.
To unpack a list in the middle of a record, use a fixed count (`cu3`), or store the number of elements in front of the list, scan that count first, and build the format string from it:

```tcl
set data [binary format "cu cu* S" 3 {10 20 30} 512]

binary scan $data cu count
binary scan $data "x cu$count Su" values port
puts "count=$count values=$values port=$port"
# => count=3 values=10 20 30 port=512
```

A `*` list is safe as the last field of the format string.

### Counts and Partial Reads

A specifier can be followed by an integer count (`a8`, `cu3`) or `*` to process all remaining items or bytes.
Spaces in `formatString` are ignored and can be used freely for readability:

```tcl
set header [binary format "a4 cu Su I" "TCL9" 2 1024 1700000000]
set fields [binary scan $header "A4 cu Su Iu" magic ver port ts]
puts "fields=$fields magic=$magic ver=$ver port=$port ts=$ts"
# => fields=4 magic=TCL9 ver=2 port=1024 ts=1700000000
```

`binary scan` returns the number of variables assigned.
If the input runs out of bytes before a field can be read, `binary scan` stops and leaves that variable (and any subsequent ones) untouched.
