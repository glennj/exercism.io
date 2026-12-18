# Messy Downloads

Welcome to Messy Downloads on Exercism's Bash Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## The Importance of Quoting

One piece of advice new bash programmers will hear over and over:

> Quote your variables!

Why is that?

When you expand a variable (like `$name`) you almost always want to use the _value_ of the variable as a single string (or number).
You don't want the value to be unexpectedly handled as two or more separate strings.

### Quoting

Quoting is the primary mechanism to ensure that a piece of text is treated as a single word.
There are two main types of quotes.

#### Double Quotes

Double quotes allow parameter expansion, arithmetic expansion and command substitution within them.

```bash
echo "This is bash version $BASH_VERSION"
```

You can include a literal double quote inside a double-quoted string by preceding it with a backslash.

```bash
echo "She said \"Let me teach you about bash.\""
```

#### Single quotes

Single quotes _do not allow_ any expansions inside them.

```bash
echo 'This is bash version $BASH_VERSION'
# ...^..................................^
# prints exactly: This is bash version $BASH_VERSION
```

It is _not possible_ to embed a single quote inside a single-quoted string.

### Importance of quoting

What's wrong with `echo $name`, exactly?

When the shell parses a line of code, it performs [several kinds of expansions][expansions], in order.
Two of the last expansions are _Word Splitting_ and _Filename Expansion_.

#### Word Splitting

Any results of parameter expansion, command substitution or arithmetic expansion _that did not occur within double quotes_ are eligible for "word splitting".
The shell splits the expanded result into separate words on spaces, tabs and newlines.

The `printf '%s\n'` command prints each of its arguments on a line of its own, so it shows how many words a command receives:

```bash
sentence="The quick brown fox jumps."
printf '%s\n' "$sentence"
```
outputs
```none
The quick brown fox jumps.
```

But unquoted:

```bash
printf '%s\n' $sentence
```
outputs
```none
The
quick
brown
fox
jumps.
```

##### Preserving Whitespace

Recall from the introduction to Commands and Arguments that quotes preserve repeated whitespace.
This also applies to variables.
Unquoted, the value is split into words, and `echo` joins those words with single spaces.

```bash
message="two   spaces"
echo $message      # prints: two spaces
echo "$message"    # prints: two   spaces
```

#### Filename Expansion

"Glob" patterns are used to express a concise pattern to match a set of files.
For example, you might match all the Markdown files in a directory with `*.md`.
[Glob patterns][glob] have existed since the invention of Unix.

The glob wildcard characters are:

* `*` matches zero or more of any character,
* `?` matches exactly one of any character,
* `[...]` matches exactly one character from the set of characters listed inside the brackets.

Glob patterns **are not** regular expressions.
For example, a glob must match the _entire_ filename, but a regular expression can match only part of a string.

##### Filename Expansion Is Done by the Shell

You have probably used globs with `ls`:

```bash
ls *.md
```

Filename expansion is a feature of the _shell_, not of the `ls` program.
Before it runs `ls`, bash replaces the pattern with the names of the matching files.
If the directory contains `a.md` and `b.md`, then `ls` is run as `ls a.md b.md`: `ls` never sees the `*`.
Every command gets the same treatment, which is why `echo *.md` prints the file names too.

##### Quoting Part of a Pattern

Quotes can cover just part of a word.
This lets you write a pattern in your script while keeping a variable's value literal:

```bash
extension='md'
echo "*.$extension"    # prints *.md
echo *."$extension"    # prints a list of Markdown files
```

In the last line, the unquoted `*` is expanded by the shell.
The characters in `$extension` are quoted, so they are never split into words or treated as wildcards, whatever the value contains.

##### Iterating Over a List of Files

You can iterate over a list of files with a `for` loop

```bash
for file in *.csv; do
    do_something_with "$file"
done
```

Note that the variable `"$file"` is quoted.
The glob pattern can return files that contain spaces in the name.
We need to quote the variable so that the `do_something_with` command receives exactly one argument, the file name.

##### Quoting and Filename Expansion

There are times when you want to suppress filename expansion.
Handling user input is one such time.
This script is meant to repeat the user's answer back to them:

```bash
read -p "What is your favourite punctuation mark? " mark
echo You chose: $mark
```

If the user enters an asterisk (`*`), the script should print `You chose: *`.
Instead, because `$mark` is not quoted, the shell replaces the asterisk with the names of the files in the current directory.
If that directory contains `a.md` and `b.md`, the output is

```none
You chose: a.md b.md
```

Quote the string to print exactly what the user entered:

```bash
echo "You chose: $mark"
```

outputs

```none
You chose: *
```

Another example is when a program takes literal patterns as arguments.
The `tr` program is often used for text manipulation.
To lowercase a variable value, you can do this:

```bash
var="My Puppet"
echo "$var" | tr '[:upper:]' '[:lower:]'
```
outputs
```none
my puppet
```

A common mistake is to forget to quote `tr`'s arguments: `tr [:upper:] [:lower:]`

~~~~exercism/caution
Why is that a problem?
To the shell, an unquoted `[:upper:]` is a glob pattern that matches a file whose name is one of the characters `:`, `u`, `p`, `e` or `r`.
Likewise, `[:lower:]` matches a file named `:`, `l`, `o`, `w`, `e` or `r`.

If no files match, bash leaves the patterns unchanged by default, and the command works.
But suppose the person using your script has files named `p`, `u` and `w` in the current directory:

```bash
touch p u w
var="My Puppet"
echo "$var" | tr [:upper:] [:lower:]
```

Bash replaces the first pattern with `p u` and the second with `w`, so it runs this instead:

```bash
echo "$var" | tr p u w
```

`tr` fails with an error because it received three arguments instead of two.
~~~~

[expansions]: https://www.gnu.org/software/bash/manual/bash.html#Shell-Expansions 
[glob]: https://en.wikipedia.org/wiki/Glob_(programming)

## Instructions

Your downloads folder is a mess.
Some of the files have spaces in their names, some have square brackets, and you are nervous about running commands that might expand something you did not intend.

You are going to write a script that inspects one file safely.
Each task adds to the same script, so preserve the output from the previous tasks.
Do not print anything other than the requested output.

The script accepts three command-line arguments:

1. the name of a file in the current directory.
   The name may contain spaces or other unusual characters.
2. a file extension without the dot, such as `txt`.
3. a short note, which may contain repeated spaces.

You learned about positional parameters (`$1`, `$2`, and so on) in the [Variables][variables] concept.
They hold these three arguments.

Run the script with:

```bash
bash messy_downloads.sh 'my report.txt' 'txt' 'keep   these   spaces'
```

The examples below assume the current directory contains these files:

- `a.txt`
- `b.txt`
- `my report.txt`, which contains `hello downloads`
- `notes [v2].txt`

## 1. Print the name of the file you are looking at

Print `Looking at` followed by the name of the file, surrounded by double quotes:

```text
Looking at "my report.txt"
```

## 2. Print the contents of the file

Use `cat` to print the contents of the file given as the first argument.

```text
hello downloads
```

## 3. Print a reminder

Print the following reminder exactly as shown.
The `*` and the `$HOME` must appear literally: nothing in the line should be expanded.

```text
Careful: rm * deletes everything and $HOME is your home directory
```

## 4. Print the pattern and the files it matches

The second argument is a file extension.
Print the pattern for files with that extension, after the word `Pattern:`.
The pattern is `*.` followed by the extension, and it must be printed literally, not replaced by the names of the files that match it.

Then print the files that the pattern matches, one per line.
This time you _want_ the shell to expand the `*`.
The extension must still be taken literally, even if it contains spaces or wildcard characters.

```text
Pattern: *.txt
a.txt
b.txt
my report.txt
notes [v2].txt
```

## 5. Print the note

Print the note from the third argument, after the word `Note:`.
Repeated spaces in the note must be preserved.

```text
Note: keep   these   spaces
```

[variables]: https://exercism.org/tracks/bash/concepts/variables

## Source

### Created by

- @glennj