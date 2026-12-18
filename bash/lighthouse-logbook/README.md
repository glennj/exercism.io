# Lighthouse Logbook

Welcome to Lighthouse Logbook on Exercism's Bash Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Redirection

In the world of the command-line interface, programs often interact with three standard data streams:

1. **Standard Input** (`stdin`): Where a program receives its input (typically from the keyboard).
1. **Standard Output** (`stdout`): Where a program sends its normal output (typically to the terminal screen).
1. **Standard Error** (`stderr`): Where a program sends error messages (typically to the terminal screen).

Recall that we introduced these in the [Pipelines and Command Lists][pipelines] chapter.

~~~~exercism/note
Pipelines can be considered a form of redirection: the standard output from one program is sent directly to the standard input of another.
We've already covered pipelines.
This concept will cover redirecting to and from files.
~~~~

Shell redirection is a powerful mechanism that allows you to change the destination of these streams.
Instead of a program reading from the keyboard or writing to the screen, you can redirect input from a file or send output to a file.
This provides considerable flexibility and control over how programs interact with data.

### Key Redirection Operators

Here are the most common redirection operators and what they do:

#### `>` (Output Redirection)

* Purpose: Redirect the standard output (`stdout`) of a command to a file.
* Behavior:
  * If the file doesn't exist, it is created.
  * If the file exists, its contents are overwritten.
* Example:

  ```bash
  # Sends the output of 'ls -l' to 'file_listing.txt'
  ls -l > file_listing.txt
  ```

~~~~exercism/caution
Redirection is performed **before** the command is executed.
This means you cannot redirect to the same file you need to read from.

```bash
date > date.txt         # populate the file with the current date
cat date.txt > date.txt # 'date.txt' is now empty!
```

In the second command of the above example,

1. Bash first truncates the file named in the redirection.
   This destroys the previous contents, leaving an empty file.
2. Then bash reads the newly empty file.
3. Then bash writes the contents (i.e., nothing) back to the file.
~~~~

#### `>>` (Append Output Redirection)

* Purpose: Append the standard output (`stdout`) of a command to a file.
* Behavior:
  * If the file doesn't exist, it is created.
  * If the file exists, the output is added to the end of the file.
* Example:

  ```bash
  # Adds "Another line" to the end of the file
  echo "Another line" >> file_listing.txt
  ```

#### `<` (Input Redirection)

* Purpose: Redirect the standard input (`stdin`) of a command from a file.
* Behavior: The command reads its input from the specified file instead of the keyboard.
* Example:

  ```bash
  # 'tr' reads from 'lowercase.txt' and
  # output is redirected to 'uppercase.txt'
  tr 'a-z' 'A-Z' < lowercase.txt > uppercase.txt
  ```

#### `2>` (Error Redirection):

* Purpose: Redirect the standard error (`stderr`) of a command to a file.
* Behavior: Error messages are sent to the specified file instead of the terminal.
* Example:
  ```bash
  # Error message from 'rm' is sent to 'error_log.txt'
  rm non_existent_file 2> error_log.txt
  ```

You can _append_ standard error to a file with `2>>`.

#### Additional Redirections

There are also redirections that can merge both `stdout` and `stderr`.
See the [manual][manual] for details.

### `/dev/null`

`/dev/null` is a special file that

* is an empty file when you read from it, and
* discards all data written to it.

It is sometimes referred to as "the bitbucket".
It is useful for suppressing output or errors.

```bash
some_command > /dev/null  # Discards stdout
some_command 2> /dev/null # Discards stderr

# Using /dev/null as input will prevent the command
# from reading data from the keyboard
some_command < /dev/null
```

### Combining redirections

Multiple redirections can be given at once.

```bash
some_command < input.txt > output.txt 2> error.txt
```

A redirection can be copied.

```bash
# send stderr to the same destination as stdout
some_command > output.txt 2>&1
```

When you see `2>&1`, read that like "redirect stderr to _whatever stdout is **currently** pointing to_".
Bash processes redirection instructions strictly from left to right, which means you can do:

```bash
# redirect stdout to 'output1.txt'
# redirect stderr to the same place
# then change stdout to 'output2.txt'
some_command > output1.txt 2>&1 > output2.txt
```

### Writing to standard error

Error messages and other diagnostics belong on standard error, so that they are kept apart from the normal output of a program.

```bash
echo "Something went wrong" >&2
```

`>&2` is short for `1>&2`: redirect stdout to _whatever stderr is currently pointing to_.

~~~~exercism/advanced
## File Descriptors

In the context of shell programming and operating systems like Linux/Unix, a file descriptor (FD) is a non-negative integer that serves as an identifier or handle for an open file or I/O (Input/Output) resource.
Think of it like a label or a reference number that the operating system uses to keep track of open files and data streams.

The numbers you see on the left-hand side of redirections are file descriptors.

The standard I/O streams are given the first 3 file descriptors:

* standard input is FD 0
* standard output is FD 1
* standard error is FD 2

New file descriptors can be set or created with the `exec` command and redirection operators.

```bash
# create FD 3 as a copy of stdout
exec 3>&1
# send stdout to a log file
exec > log.txt

# then redirect both stdout and file descriptor 3
echo "some debug message" >&3  # displayed in the terminal
some_command  2>&1 # stdout and stderr send to 'log.txt'
```

This technique looks quite convoluted, but it can be very useful in situations where your script is being run by some other software package, and standard output is automatically captured by the software.
The `bats` command that is used to run unit tests for this track works like this: `bats` captures a test's stdout and stderr, but debug messages sent to FD 3 will be displayed on the terminal.
~~~~

### In Summary

Why is redirection useful?

* Saving Output: Store the results of a command for later review or processing.
* Logging: Capture error messages for debugging.
* Automation: Chain commands together, using the output of one as the input of another.
* Filtering: Discard unwanted output.
* Batch Processing: Process data from files instead of typing it manually.
* Scripting: Redirections are essential for writing robust shell scripts.

Shell redirections give you fine-grained control over how programs interact with data, enabling you to build complex workflows and manage information effectively.


[manual]: https://www.gnu.org/software/bash/manual/bash.html#Redirections

[pipelines]: https://exercism.org/tracks/bash/concepts/pipelines

## Instructions

You are the keeper of a lighthouse, and you want a script to help you with the paperwork.

You have seven tasks, and they all belong to the same script.
The first argument names the task to perform.
The script you are given already runs specific blocks of code for each task; your job is to fill in those blocks.
File names may contain spaces, so remember to quote them.

Do not print anything unless a task asks for it.

## 1. Start a new day

The arguments are the logbook file and a date.
Write the line `Log for <date>` to the logbook.
If the logbook already exists, its old contents must be replaced.

```text
$ bash lighthouse_logbook.sh new-day logbook.txt '12 March'
$ cat logbook.txt
Log for 12 March
```

## 2. Record an entry

The arguments are the logbook file and the text of an entry.
Add the entry as a new line at the end of the logbook, keeping the earlier lines.

```text
$ bash lighthouse_logbook.sh record logbook.txt 'ship sighted'
$ cat logbook.txt
Log for 12 March
ship sighted
```

## 3. Prepare the radio broadcast

The radio operator wants the text of the logbook in uppercase.
The arguments are the name of the logbook file and the name of the broadcast file.
Take the text inside the logbook file, change its letters to uppercase, and write the result to the broadcast file, replacing anything already there.
Do not change the logbook file.

The `tr` command can change the letters, but it does not accept file names: it reads from standard input.

```text
$ bash lighthouse_logbook.sh broadcast logbook.txt radio.txt
$ cat radio.txt
LOG FOR 12 MARCH
SHIP SIGHTED
```

## 4. Collect the station reports

Other stations along the coast leave their reports in files, but sometimes a file is missing.
The arguments are a report file, a faults file, and then any number of station files.

Write the contents of the station files to the report file, replacing its old contents.
Add any error messages to the end of the faults file, keeping what is already there.

The `cat` command prints the content of files, and writes an error message if it cannot read a file.
The exit status of this task is not checked.

```text
$ bash lighthouse_logbook.sh collect report.txt faults.txt north.txt west.txt
$ cat report.txt
north: all clear
$ cat faults.txt
cat: west.txt: No such file or directory
```

## 5. Keep a transcript of an inspection

The arguments are a transcript file, and then a command with its arguments.
The script can run that command with `"$@"`.

Run the command, and write both its standard output and its standard error to the transcript file, replacing its old contents.

```text
$ bash lighthouse_logbook.sh inspect transcript.txt ls north.txt west.txt
$ cat transcript.txt
ls: west.txt: No such file or directory
north.txt
```

## 6. Silence the noisy equipment

The arguments are a command with its arguments.
Run the command, and discard its error messages.
Its standard output must still be printed.

```text
$ bash lighthouse_logbook.sh quiet ls north.txt west.txt
north.txt
```

## 7. Sound the alarm

An alarm must not get mixed up with the ordinary paperwork.
The argument is a message.
Print `ALARM: <message>` to standard error, and print nothing to standard output.

```text
$ bash lighthouse_logbook.sh alarm 'lamp has failed'
ALARM: lamp has failed
$ bash lighthouse_logbook.sh alarm 'lamp has failed' 2> /dev/null
```

## Source

### Created by

- @glennj