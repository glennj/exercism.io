# Implement the procedures for CSV Streamer below.
#
# Practice opening, configuring, reading, writing, copying, and safely closing
# file channels with `open`, `close`, `gets`, `read`, `puts`, `flush`, and `chan`.

# 1. readFileText path ?encoding?
#    Open path for reading, configure the channel with -encoding $encoding
#    (defaulting to "utf-8") and -profile strict, read the full contents with
#    `read`, and return the text. Always close the channel in a `try ... finally` block.
proc readFileText {path {encoding "utf-8"}} {
    set contents ""
    set fh [open $path r]
    try {
        chan configure $fh -encoding $encoding -profile strict
        set contents [read $fh]
    } finally {
        close $fh
    }
    return $contents
}

# 2. writeCsvLines path lines ?translation?
#    Open path for writing, configure -encoding utf-8, -profile strict, and
#    -translation $translation (defaulting to "lf"), write each element of lines
#    using `puts`, call `flush`, and close the channel in `try ... finally`.
proc writeCsvLines {path lines {translation "lf"}} {
    # open path for writing, configure channel, write lines, flush, and close in finally
    set fh [open $path w]
    try {
        chan configure $fh -encoding utf-8 -profile strict -translation $translation
        chan configure $fh -buffering line
        # don't use `puts $fh [join $lines \n]` -- that writes one newline to the file
        foreach line $lines {
            puts $fh $line
        }
    } finally {
        # automatically flushes upon close
        close $fh
    }
}

# 3. countDataLines path
#    Stream path line by line with `gets` (closing the channel in `try ... finally`)
#    and return the count of non-empty lines (ignoring lines that are empty after
#    `string trim`).
proc countDataLines {path} {
    # open path, loop with gets, count non-blank trimmed lines, and close in finally
    set count 0
    set fh [open $path r]
    try {
        #chan configure $fh -encoding $encoding -profile strict
        while {[gets $fh line] != -1} {
            if {[string trim $line] eq ""} then continue
            incr count
        }
    } finally {
        close $fh
    }
    return $count
}

# 4. filterCsvRows inPath outPath prefix
#    Stream inPath line by line and write the header (first line, if present)
#    plus any subsequent line starting with prefix to outPath using UTF-8,
#    -profile strict, and -translation lf. Return the number of rows written
#    (including the header). Close both channels safely with `try ... finally`.
proc filterCsvRows {inPath outPath prefix} {
    set len [string length $prefix]
    set count 0
    
    set in [open $inPath r]
    try {
        chan configure $in -encoding utf-8 -profile strict
        set out [open $outPath w]
        try {
            chan configure $out -encoding utf-8 -profile strict -translation lf -buffering line
            if {[gets $in header] != -1} {
                puts $out $header
                incr count
                while {[gets $in line] != -1} {
                    if {[string equal -length $len $line $prefix]} {
                        puts $out $line
                        incr count
                    }
                }
            }
        } finally {
            close $out
        }
    } finally {
        close $in
    }
    return $count
}

# 5. copyStream inPath outPath
#    Open inPath in binary read mode ("rb") and outPath in binary write mode
#    ("wb"), copy the data with `chan copy`, and return the number of bytes copied.
#    Close both channels safely with `try ... finally`.
proc copyStream {inPath outPath} {
    set in [open $inPath rb]
    try {
        set out [open $outPath wb]
        try {
            # returns number of bytes copied
            chan copy $in $out
        } finally {
            close $out
        }
    } finally {
        close $in
    }
}
