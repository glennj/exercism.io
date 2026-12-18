# CSV Streamer

Welcome to CSV Streamer on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## File I/O

In Tcl, files, standard streams, and other I/O endpoints are represented as **channels**.
The three standard channels -- `stdin`, `stdout`, and `stderr` -- are always open, and `open` creates a new channel for a file on disk.

### Opening and Closing Files

Use `open path ?access?` to open a file and `close channel` when you are finished:

- `"r"` opens an existing file for reading (the default).
- `"w"` opens a file for writing, creating it or truncating it if it already exists.
- `"a"` opens a file for appending at the end.

Always pair `open` with `try ... finally` so the channel is closed even if an error occurs while reading or writing:

```tcl
set fh [open "notes.txt" "r"]
try {
    set content [read $fh]
} finally {
    close $fh
}
```

### Reading and Writing Text

`read $fh` reads the remaining contents of a channel as a single string, while `gets $fh varName` reads one line (stripping the trailing newline) and stores it in `varName`.
`gets $fh line` returns the number of characters read, or `-1` at end-of-file.

Use `while` (which repeats its body as long as the braced condition is true) with `gets` to process a file line by line:

```tcl
set fh [open "data.csv" "r"]
try {
    while {[gets $fh line] >= 0} {
        puts "Read: $line"
    }
} finally {
    close $fh
}
```

Use `puts $fh $text` to write a line with a trailing newline, or `puts -nonewline $fh $text` to write without adding a newline.
Call `flush $fh` when you need buffered output written to disk immediately before closing.

### Channel Configuration and Encoding

In Tcl 9, file channels default to UTF-8 encoding and `-profile strict`, which raises an error on invalid byte sequences instead of silently corrupting data.
Use `chan configure` (or `fconfigure`) to set encoding, line-ending translation, or error-handling profiles explicitly:

```tcl
set fh [open "report.csv" "w"]
try {
    chan configure $fh -encoding utf-8 -translation lf -profile strict
    puts $fh "name,score"
    puts $fh "Ada,100"
} finally {
    close $fh
}
```

Common `-translation` values are `auto` (the default on input), `lf` (Unix `\n`), `crlf` (Windows `\r\n`), and `binary` (no newline or encoding translation).

### Copying Between Channels

Use `chan copy inChan outChan` to stream data directly from one channel to another without loading the entire file into a string, returning the number of bytes or characters copied.
For binary files, open the channels with `"rb"` and `"wb"` so no encoding or newline translation occurs:

```tcl
set in [open "source.bin" "rb"]
try {
    set out [open "dest.bin" "wb"]
    try {
        set bytes [chan copy $in $out]
    } finally {
        close $out
    }
} finally {
    close $in
}
```

## Instructions

You are building a streaming CSV utility for a data-processing pipeline.
Your utility must open files with explicit encodings and line-ending settings, stream rows without loading huge files needlessly, and always close channels with `try ... finally`.

## 1. Read a file with explicit encoding

Implement `readFileText` taking `path` and an optional `encoding` (defaulting to `"utf-8"`).
Open `path` for reading, configure `-encoding` and `-profile strict`, read the entire file with `read`, and return its text.
Close the channel in a `try ... finally` block.

```tcl
readFileText "sample.csv"
# => "name,city\nAda,London\n"
```

## 2. Write CSV lines with line-ending translation

Implement `writeCsvLines` taking `path`, a list `lines`, and an optional `translation` (defaulting to `"lf"`).
Open `path` for writing, configure `-encoding utf-8`, `-profile strict`, and `-translation $translation`, write each line with `puts`, flush the channel, and close it in `try ... finally`.

```tcl
writeCsvLines "out.csv" [list "id,name" "1,Ada"] "lf"
```

## 3. Count non-empty data lines

Implement `countDataLines` taking `path`.
Stream `path` line by line using `gets` inside `try ... finally`, and return the number of lines that remain non-empty after `string trim`.

```tcl
countDataLines "data.csv"
# => 3
```

## 4. Filter and stream CSV rows

Implement `filterCsvRows` taking `inPath`, `outPath`, and `prefix`.
Stream `inPath` line by line with `gets`, writing the header (the first line, if the file is non-empty) and every subsequent line that starts with `prefix` to `outPath` (using UTF-8, `-profile strict`, and `-translation lf`).
Return the total number of rows written (including the header), and ensure both channels are closed via `try ... finally`.

```tcl
filterCsvRows "in.csv" "out.csv" "eng,"
# => 3
```

## 5. Copy a binary stream

Implement `copyStream` taking `inPath` and `outPath`.
Open `inPath` in binary read mode (`"rb"`) and `outPath` in binary write mode (`"wb"`), copy all bytes with `chan copy`, and return the number of bytes copied while closing both channels in `try ... finally`.

## Source

### Created by

- @glennj