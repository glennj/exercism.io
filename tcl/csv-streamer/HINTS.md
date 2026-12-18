# Hints

## General

- Refer to the [Tcl `open` manual page][open-man] and the [Tcl `chan` manual page][chan-man] for channel modes and configuration options.
- Always wrap channel usage in `try { ... } finally { close $fh }` so channels are closed even when an error occurs.

## 1. Read a file with explicit encoding

- Open the file in `"r"` mode, configure `-encoding` and `-profile strict` with `chan configure`, and read the contents with `read`.

## 2. Write CSV lines with line-ending translation

- Open the file in `"w"` mode and configure `-encoding utf-8`, `-profile strict`, and `-translation` with `chan configure`.
- You can iterate through `lines` with a `while` loop and `lindex`, writing each line with `puts` and calling `flush` before returning.

## 3. Count non-empty data lines

- Stream lines with `gets` inside a `while` loop until it returns `-1`.
- Trim whitespace with `string trim` and skip empty lines.

## 4. Filter and stream CSV rows

- Read the header line with `gets` before looping over the remaining data rows.
- Check for a literal prefix match using `string equal -length` and `string length` (so glob characters in `prefix` are not treated as wildcards).

## 5. Copy a binary stream

- Open both files in binary mode (`"rb"` and `"wb"`), pass the two channels to `chan copy` inside `try ... finally` blocks, and return the count that `chan copy` returns.

[open-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/open.html
[chan-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/chan.html