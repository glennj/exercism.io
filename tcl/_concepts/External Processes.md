# External Processes

Tcl integrates external OS processes cleanly into both its string-returning `exec` command and its channel-based `open` abstraction.

## `exec` Redirections and Switches

`exec` executes one or more commands (chained with `|` inside the `exec` arguments) without invoking a system shell, avoiding shell-injection hazards.

~~~~exercism/note
Although John Ousterhout created Tcl in 1988 as an embeddable C library rather than a standalone Unix shell, `exec` was part of the core language from the start (featured in his 1990 USENIX paper).
By parsing pipelines and redirections directly in C, returning `stdout` as a string, and turning non-zero exits or `stderr` output into structured errors, `exec` made external OS tools feel like native Tcl commands -- a design that also enabled early process-automation tools like Don Libes's Expect (1990).
~~~~

Because there is no shell, `exec` does not expand wildcards or `~` either: `exec ls *.c` asks `ls` for a file literally named `*.c`.
Expand the pattern in Tcl with `glob` and splice the resulting list into separate arguments with `{*}`:

```tcl
exec ls {*}[glob -nocomplain *.c]
```

For the same reason, a command and its arguments held in a single string are treated as the program name, so `set cmd "ls -l /tmp"; exec $cmd` fails.
Keep them in a list and expand it: `set cmd {ls -l /tmp}; exec {*}$cmd`.

~~~~exercism/caution
`exec` can still use a shell if you spawn one explicitly, which lets the shell do the wildcard expansion:

```tcl
exec sh -c {ls -l *.c}
```

The downside is that the command now passes through two layers of quoting, Tcl's and the shell's, so any value you interpolate (a filename with spaces, a quote character, a `$`) can become quite tricky to get right.
It also reintroduces the shell-injection risk that `exec` normally avoids.
Prefer `glob` with `{*}` unless you need shell features.
~~~~

Common `exec` switches:

- `-keepnewline`: preserves the single trailing newline on `stdout` that `exec` normally strips.
- `-ignorestderr`: stops `exec` from raising an error just because the child wrote to `stderr`.
- `--`: ends switch parsing so subsequent arguments starting with `-` are passed to the child.

Common redirections in `exec` arguments:

- `<< $str`: feeds `$str` as standard input.
- `< $file`: redirects standard input from `$file`.
- `> $file` / `>> $file`: redirects/appends standard output to `$file`.
- `2> $file`: redirects standard error to `$file` without triggering an error on non-empty `stderr`.
- `2>@1`: merges standard error into standard output.
- `&`: runs the command in the background and returns its PID (or list of PIDs for a pipeline).

## Exit Status and `errorCode`

If a child process fails, `exec` (or `close` on a pipeline channel) raises an error and populates `$::errorCode` with one of three POSIX codes:

- `{CHILDSTATUS pid code}`: the child exited with non-zero status `code`.
- `{CHILDKILLED pid sigName msg}`: the child was terminated by signal `sigName`.
- `{CHILDSUSP pid sigName msg}`: the child was suspended by signal `sigName`.

Because `exec` also raises an error when `stderr` is non-empty (and no `2>` redirection or `-ignorestderr` was given), `$::errorCode` is `{NONE}` in that case while the `stderr` text is in the error message.

## Command Pipelines with `open |...`

Opening a pipeline with `open [list | $cmd $arg1 ...] "r"` (or `"r+"` for bidirectional pipelines) lets you stream large outputs with `gets`, `read`, or `chan event` instead of buffering everything in memory:

```tcl
set pipe [open [list | [info nameofexecutable] << {puts "alpha"; puts "beta"}] "r"]
try {
    while {[gets $pipe line] >= 0} {
        puts "Got: $line"
    }
} finally {
    close $pipe
}
```

Remember that `close $pipe` waits for the child to exit (unless the channel is non-blocking) and raises `CHILDSTATUS` if the child exited with a non-zero status.
Because `finally` runs after `trap` on the same `try` block, wrap `try ... finally` inside `try ... trap {CHILDSTATUS}` to both guarantee `close $pipe` runs and catch the exit status:

```tcl
set pipe [open [list | [info nameofexecutable] << {puts "some output"; exit 3}] "r"]
try {
    try {
        set output [read -nonewline $pipe]
    } finally {
        close $pipe
    }
} trap {CHILDSTATUS} {} {
    set code [lindex $::errorCode 2]
    puts "Output: $output"
    puts "Exited with status $code"
}
# => Output: some output
# => Exited with status 3
```

## Script Arguments (`argc`, `argv`, `argv0`)

When `tclsh script.tcl foo bar` runs:

- `$::argv0` is `"script.tcl"`.
- `$::argc` is `2`.
- `$::argv` is `{foo bar}`.

Because `argc`, `argv`, and `argv0` are global variables, access them inside procedures via `::argc`, `::argv`, and `::argv0` (or `global`).

## Tcl 9 `tcl::process`

Tcl 9 introduces the `tcl::process` command to track and reap child processes started with `exec ... &`:

- `tcl::process list`: returns the list of tracked child PIDs.
- `tcl::process status ?-wait? ?pid ...?`: returns a mapping of PIDs to status entries (`0` on normal exit, or `{1 {child process exited abnormally} {CHILDSTATUS pid code}}` on non-zero exit; with `-wait`, blocks until those PIDs finish).
- `tcl::process purge ?pid ...?`: removes terminated processes from the tracked list.
- `tcl::process autopurge ?flag?`: enables or queries automatic cleanup of finished processes (enabled by default, so disable it with `tcl::process autopurge 0` or pass all PIDs in a single `tcl::process status -wait {*}$pids` call when inspecting multiple processes).
