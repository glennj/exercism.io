# Glob Matching

Glob patterns provide lightweight wildcard matching across several core Tcl commands.
They are simpler and faster than regular expressions when you only need wildcards, single-character placeholders, or character classes.

## Glob Pattern Rules

Tcl's glob matcher supports four special constructs, and all other characters match themselves literally:

- `*` matches any sequence of zero or more characters.
- `?` matches any single character.
- `[chars]` matches any single character from the set `chars`.
  A range `a-z` matches any character whose Unicode codepoint lies between `a` and `z` inclusive.
  To include a literal `]`, place it first after `[` (as in `[]a]`); to include a literal `-`, place it first or last (as in `[-a]` or `[a-]`).
- `\x` matches the literal character `x`.
  Use this to match literal `*`, `?`, `[`, `]`, or `\` characters.

```tcl
puts [string match {img-[0-9][0-9].png} "img-04.png"]
# => 1

puts [string match {file\?.txt} "file?.txt"]
# => 1

puts [string match {file\?.txt} "file1.txt"]
# => 0
```

### Whole-String Anchoring

Every glob pattern must match the entire target string from start to end.
If you want to match a prefix, suffix, or substring, include `*` where extra characters are allowed:

```tcl
puts [string match {*.tcl} "helper.tcl"]
# => 1

puts [string match {err} "error"]
# => 0

puts [string match {*err*} "error"]
# => 1
```

### Quoting Patterns Safely

In Tcl, square brackets `[...]` trigger command substitution and `\` triggers backslash substitution inside double quotes `"..."`.
Bracing the pattern with `{...}` passes the pattern characters untouched to the matching command:

```tcl
# Safe: braces prevent command substitution of [abc]
puts [string match {item-[abc]} "item-b"]
# => 1
```

If you need to build a pattern dynamically from a variable, double quotes or `string cat` can combine the parts, or you can escape literal `\` as `\\`.

### No Character-Class Negation

Unlike shell globs or regular expressions, Tcl glob patterns do not support `[^...]` or `[!...]` negation.
In `[!a]`, `!` is treated as a literal character in the set:

```tcl
puts [string match {a[!b]c} "a!c"]
# => 1

puts [string match {a[!b]c} "axc"]
# => 0
```

When you need negated character classes or alternation, use `regexp` or combine positive `string match` checks with `!` in `expr`.

## `string match`

`string match ?-nocase? pattern string` tests whether `string` matches `pattern` and returns `1` or `0`.
Adding `-nocase` folds uppercase and lowercase letters during comparison:

```tcl
puts [string match -nocase {get /users/*} "GET /users/42"]
# => 1
```

## Glob Matching Elsewhere in Tcl

The same glob syntax is used by several other standard Tcl commands.

### `switch -glob`

`switch` dispatches on a value by comparing it against a list of patterns.
With `-glob`, each branch pattern uses glob rules instead of exact string equality (always include `--` before the value when it could start with `-`):

```tcl
set path "/api/v2/items"

switch -glob -- $path {
    {/health}    { puts "health check" }
    {/api/v1/*}  { puts "legacy api" }
    {/api/v2/*}  { puts "current api" }
    default      { puts "unknown route" }
}
# => current api
```

### `lsearch -glob`

`lsearch` searches a list and defaults to `-glob` matching.
Passing `-glob` explicitly documents your intent, and combining it with `-all` and `-inline` returns every matching element:

```tcl
set routes [list "/users/1" "/posts/2" "/users/3"]

puts [lsearch -glob -all -inline $routes {/users/*}]
# => /users/1 /users/3
```

You can also add `-not` to keep non-matching elements or `-nocase` for case-insensitive matching.

### `glob` for Filesystem Paths

The `glob` command matches file and directory names on disk using glob patterns (plus `{a,b}` alternation, which is specific to `glob` and not part of `string match`).
By default, `glob` raises an error if no files match; pass `-nocomplain` to get an empty list instead:

```tcl
set scripts [glob -nocomplain -directory src *.tcl]
```

Note that `glob`'s `*` does not match filenames beginning with `.` unless the pattern explicitly starts with a dot (such as `.*`).

## Choosing Glob vs. Regex

Prefer `string match`, `switch -glob`, or `lsearch -glob` when you only need wildcards (`*`, `?`) and simple character sets (`[a-z]`).
Reach for `regexp` when you need repetition counts (`{2,4}`), alternation (`foo|bar`), negated classes (`[^/]`), or capture groups.
