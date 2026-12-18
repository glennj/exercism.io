# Quoting and Substitution

Tcl's entire syntax is governed by a small set of 12 rules known as the [**Dodekalogue**][dodekalogue].
Most languages use separate syntax rules for keywords, operators, and string literals.
Tcl instead parses every script into commands made of words, applies quoting and substitution on those words in a single left-to-right pass, and passes the resulting words to each command.

## Words and Quoting Boundaries

By default, whitespace (spaces and tabs) separates words, and newlines or semicolons (`;`) separate commands.
To include spaces, newlines, or semicolons inside a single word, you must quote it with braces `{}` or double quotes `""`.

A crucial Tcl rule is that quotes and braces only take effect when they appear as the **first character** of a word.
If `"` or `{` appears in the middle of a word, Tcl treats it as an ordinary literal character:

```tcl
set a foo"bar"
puts $a
# => foo"bar"

set b foo{bar}
puts $b
# => foo{bar}
```

## Braces (`{}`): Deferred and Literal Grouping

Braces group everything up to the matching closing brace into a single word without performing variable, command, or backslash substitution:

```tcl
set user "Grace"
set raw {User: $user, length: [string length $user], path: C:\temp}
puts $raw
# => User: $user, length: [string length $user], path: C:\temp
```

Nested braces inside `{...}` are tracked and preserved as part of the value, which is why procedure bodies, `if` blocks, and `expr` expressions are wrapped in braces.
Because Tcl counts brace nesting even inside `{...}`, any unbalanced literal brace inside a braced word must be escaped with a backslash (`\{` or `\}`).

The one exception to "no substitution inside braces" is **backslash-newline** (`\` at the very end of a line): Tcl replaces the backslash, the newline, and any leading spaces or tabs on the next line with a single space, even inside braces.

```tcl
set text {line one \
    line two}
puts $text
# => line one line two
```

## Double Quotes (`""`): Grouping with Substitution

Double quotes group everything up to the matching closing quote into a single word, including spaces, newlines, and semicolons.
Unlike braces, double quotes allow variable substitution (`$`), command substitution (`[...]`), and backslash substitution (`\`) inside the word:

```tcl
set lang "Tcl"
set msg "Welcome to $lang!\nVersion: [info patchlevel]"
puts $msg
# => Welcome to Tcl!
# => Version: 9.0.1
```

Your exact version number may differ depending on the Tcl installation.

## Variable Substitution (`$`)

When Tcl encounters `$`, it reads the variable name and substitutes its value.
There are two forms:

- `$name`: Reads a variable made of ASCII letters, digits, and underscores.
- `${name}`: Reads a variable whose name contains characters outside `[A-Za-z0-9_]`, or separates the name from adjacent characters.

```tcl
set prefix "log"
puts "${prefix}_2026.txt"
# => log_2026.txt

set {weird name} "valid"
puts ${weird name}
# => valid
```

## Command Substitution (`[...]`)

Square brackets `[...]` invoke a nested Tcl script and substitute the return value of its last command in place of the bracketed expression:

```tcl
set items {apple banana cherry}
puts "Count: [llength $items]"
# => Count: 3
```

Command substitutions can be nested inside each other, and they do not create new word boundaries:

```tcl
puts "prefix-[string toupper [string range "abcdef" 0 2]]-suffix"
# => prefix-ABC-suffix
```

A command substitution used as a whole word is always exactly one argument, even when its result contains spaces:

```tcl
proc count_args {args} { return [llength $args] }
proc greeting {} { return "hello world" }

puts [count_args hello world]
# => 2
puts [count_args [greeting]]
# => 1
```

## Backslash Substitution (`\`)

A backslash `\` disables the special meaning of the next character or produces a control/Unicode character.
Common escapes include:

- `\$`, `\[`, `\]`, `\"`, `\\`, `\{`, `\}`: Literal special characters.
- `\n`, `\t`, `\r`, `\a`, `\b`, `\f`, `\v`: Standard control characters.
- `\xHH`: 2-digit hexadecimal character.
- `\uHHHH` and `\UHHHHHHHH`: 4-digit and 8-digit Unicode code points (Tcl 9 supports full Unicode escapes cleanly).
- `\` followed by a newline: Line continuation -- collapses the backslash, newline, and leading indentation on the following line into a single space.

```tcl
puts "A\tB\nSmile: \u263A"
```

## Single-Pass Evaluation (No Re-Scanning)

Tcl performs substitutions in a **single pass** from left to right.
The result of a variable or command substitution is never re-scanned for further `$`, `[...]`, or word-splitting characters:

```tcl
set payload {[puts "boom"] $other}
puts "Payload is: $payload"
# => Payload is: [puts "boom"] $other
```

Because Tcl does not re-split substituted values on spaces, a variable containing spaces remains a single argument when passed to a command:

```tcl
set filename "my report.txt"
puts $filename
# Passes one argument: "my report.txt"
```

## Common Pitfalls

- **Putting quotes or braces in the middle of a word**: `set x hello"world"` keeps the quotes as literal characters; put quotes around the entire word (`"helloworld"`).
- **Forgetting `\` before literal `$` or `[` in double quotes**: Use braces `{...}` when no substitution is needed, or escape with `\$` and `\[` inside `"..."`.
- **Unbalanced braces in comments inside `proc` bodies**: Because a `proc` body is a braced word, an unmatched `{` or `}` even inside a `#` comment breaks parsing unless escaped.

  ~~~~exercism/caution
  This is a frequently made mistake.
  
  Unlike most languages, Tcl does not recognize comments while it is finding the end of a braced word.
  It only counts braces, so the text of a comment is treated like any other text.
  Comments are only recognized later, when the body is evaluated as a script.
  Balanced braces in a comment are harmless, but an unmatched one throws the count off:

  ```tcl
  proc demo {} {
      # An unmatched { in a comment
      puts "hi"
  }
  # => missing close-brace: possible unbalanced brace in comment
  ```

  An unmatched `}` ends the body early, so the rest of the intended body is run as top-level commands instead.
  Avoid the problem by balancing the braces or by escaping them (`\{`, `\}`) in the comment.
  ~~~~

[dodekalogue]: https://www.tcl-lang.org/man/tcl9.1/TclCmd/Tcl.html
