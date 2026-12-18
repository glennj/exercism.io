# Shopping

Welcome to Shopping on Exercism's Bash Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Commands and Arguments

This track is not about how to use bash as an interactive shell.
It is about learning to write programs using bash, the programming language.

A bash program, or _script_, is a sequence of commands stored in a file.
bash (the executable) reads the file and executes the commands in order.

### The shebang

The first line of a script is usually an _interpreter directive_, also known as a _hashbang_ or _shebang_:

```bash
#!/usr/bin/env bash
```

When the operating system executes a non-binary file, it reads the first line.
If the line begins with `#!`, the kernel uses it to determine which interpreter should execute the file.
The `#!` must be at the very start of the file, with no spaces or blank lines before it.

Here, `env` searches `PATH` for the `bash` executable.
You may also see the simpler `#!/bin/bash`, which hard-codes the interpreter's location; the `env` form is more portable.

~~~~exercism/note
Do not be fooled by scripts or examples on the Internet that use `/bin/sh` as the interpreter.
**`sh` is not `bash`!**
Bash is "sh-compatible" and can run most `sh` scripts, but some bash features will break or behave unexpectedly in `sh`.
~~~~

### Comments

`#` starts a _comment_: bash ignores everything from the `#` to the end of the line.
A comment can be on its own line, or it can follow a command on the same line.
The exception is a `#` _inside_ a word, which does not start a comment: `echo a#b` prints `a#b`.

### Words and arguments

Bash reads commands from its input (which is usually either a terminal or a file).
Each line of input that it reads is treated as a _command_ — an instruction to be carried out.
(There are a few advanced cases, such as commands that span multiple lines, that will be discussed later.)

Bash divides each command into **words** that are demarcated by whitespace characters (spaces and tabs).
The first word is the name of the _command_ to be executed.
All the remaining words become _arguments_ to that command (options, filenames, etc.).

A command can be a bash _builtin_, such as `echo`, or an _executable_ program, such as `head`, `awk`, or `sed`.

### The `echo` command

`echo` prints its arguments, separated by a single space, and finishes with a newline:

```bash
echo flour sugar eggs
```

outputs:

```text
flour sugar eggs
```

The amount of whitespace between arguments does not matter:

```bash
echo flour       sugar        eggs
```

```text
flour sugar eggs
```

Calling `echo` without any arguments prints a blank line.

### Options are just arguments

Many commands accept _options_ that change how they behave.
To bash, an option is nothing special: it is a word like any other, separated from its neighbors by whitespace.
The command itself decides how to interpret its arguments.
By convention, options begin with a `-`.

The `head` command prints the first lines of a file.
Given a file `list.txt`:

```bash
head -n 2 list.txt
```

Bash splits this line into four words:

| Word       | Role                                        |
| ---------- | ------------------------------------------- |
| `head`     | the command to execute                      |
| `-n`       | an option, telling `head` to count _lines_  |
| `2`        | the value for the `-n` option               |
| `list.txt` | the file to read                            |

Bash passes the last three words to `head` unchanged.
It is `head` that understands that `-n` is followed by a number, and that the remaining word is a file.

Because the whitespace is what separates the words, it matters where you put it.
`head -n 2` gives `head` two arguments (`-n` and `2`) while `head -n2` gives it one (`-n2`).
Many commands accept both forms, but that is up to the command.
Bash does not care; it only splits the line into words.

### Quoting arguments

[Quotes][Quotes] group words into a _single argument_.
Whitespace inside the quotes is preserved, and the quote characters themselves are not part of the argument:

```bash
echo "flour       sugar        eggs"
```

```text
flour       sugar        eggs
```

If an argument such as a filename contains whitespace, quote it:

```bash
head -n 1 my shopping list.txt     # three files: "my", "shopping", "list.txt"
head -n 1 "my shopping list.txt"   # one file
```

### Running a script

To run a script, pass it as an argument to the `bash` command:

```bash
bash myscript
```

Used this way, the `#!` line is just a comment.
You are telling the operating system how to run the file.

Alternatively, mark the script file as executable and run it like any other program:

```bash
chmod +x myscript
./myscript
```

Now the operating system uses the `#!` line to determine which interpreter to use.

### Credit

The content of this lesson is taken from [Commands and Arguments] on the [Bash Guide].

[Bash Guide]: https://mywiki.wooledge.org/BashGuide
[Commands and Arguments]: https://mywiki.wooledge.org/BashGuide/CommandsAndArguments
[Quotes]: https://mywiki.wooledge.org/Quotes

## Instructions

You have a sudden craving for pancakes.
As a modern technically inclined person, you decide to write a bash script that prints your shopping list.

The complete shopping list is stored in a file.
Pass the filename to the script as its first command-line argument.
The starter code stores this argument in the `shopping_list_file` variable for you; variables will be covered later.
Each task adds to the same script, so preserve the output from the previous tasks.
Do not print anything other than the requested output.

Run the script with:

```bash
bash shopping.sh shopping-list.txt
```

## 1. Print the shopping list name

Use `head`, `awk`, or `sed` (or any other tool you are familiar with) to print only the first line of `"$shopping_list_file"`.
Read the name from the file instead of printing a hard-coded name with `echo`.
You do not need to learn these tools in depth for this exercise; the hints provide suitable commands.

With the supplied file, the output should be:

```text
Ingredients for pancakes
```

## 2. Count the ingredients

Before you leave, you are curious just how many items are on this shopping list.
You do not need an exact ingredient count — the total number of lines in the file is a good enough approximation.

Use `wc` to count the lines in `"$shopping_list_file"`.
Print a blank line after the shopping list name and before this count.

With the supplied file, this task adds the following output after that blank line:

```text
21 shopping-list.txt
```

## 3. Print the buttermilk substitution

You arrive at the store and discover that it is out of buttermilk.
Fortunately, the substitutions section says that you can use regular milk.

After the line count, print a blank line.
Then use `echo` to print the following sentence:

```text
The substitution for buttermilk is    regular milk
```

The four spaces between `is` and `regular milk` are intentional.
Your output must match it exactly.

## Source

### Created by

- @glennj