# Argument Expansion

The `{*}` prefix operator -- defined in Rule 5 of Tcl's Dodekalogue -- expands a word as a list into individual arguments at command-parse time, without re-parsing the text as Tcl syntax.

## How `{*}` Works

When a word begins with `{*}` immediately followed by non-whitespace characters (such as `{*}$var`, `{*}[cmd]`, or `{*}{a b c}`), Tcl:

1. Evaluates the remainder of the word using the normal substitution rules (`$`, `[...]`, `\`).
2. Interprets the resulting value as a Tcl list.
3. Replaces that single word with the elements of the list as separate argument words (or zero words if the list is empty).

If `{*}` is followed by whitespace (for example, `{*} $var`), it is **not** treated as argument expansion -- it is simply the literal three-character string `{*}`.

```tcl
set prefix {puts}
set args {"hello world"}
{*}$prefix {*}$args
# => hello world
```

If the value being expanded is not a valid Tcl list (for example, an unclosed brace `"{abc"`), Tcl raises a list-format error immediately rather than silently splitting on whitespace.

## Multiple Expansions and Nested Lists

A single command can contain any number of `{*}` expansions, mixed freely with regular arguments:

```tcl
set a {1 2}
set b {3 4}
puts [list 0 {*}$a {*}$b 5]
# => 0 1 2 3 4 5
```

Expansion is shallow (one level only).
If a list contains nested sublists, `{*}` unpacks only the outer list, preserving each inner sublist as a single argument.

## Why `{*}` Replaces `eval`

Historically, Tcl code used `eval` to splice a list into a command:

```tcl
# Unsafe and fragile:
# eval [list $cmd] $args
```

Using `eval` in that way has two major drawbacks:

- **Injection and double substitution**: `eval` concatenates its arguments with spaces and parses the resulting string as a Tcl script. If an argument contains `[...]`, `$var`, or `;`, `eval` may execute unintended code or fail on unbalanced quotes.
- **[Shimmering][shimmering]**: Converting a list into a string and re-parsing it discards the list's internal representation, hurting performance.

`{*}` operates directly on the list value without stringification or script re-parsing, making it both safe against injection and fast.

Note that `{*}` is a syntactic construct recognized by the Tcl parser, not a command -- it cannot be stored in a variable or constructed dynamically.

[shimmering]: https://exercism.org/docs/tracks/tcl/history#h-internal-representations-and-shimmering
