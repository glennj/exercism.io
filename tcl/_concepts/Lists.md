# Lists

A Tcl list is an ordered sequence of zero or more elements.
Under Tcl's value model, list values are **immutable** -- commands such as `linsert`, `lreplace`, `lsort`, and `lreverse` return a new list without altering any variable.
Two commands, `lappend` and `lset`, are **in-place** variable mutators: they take a variable name (without `$`) and update that variable directly.

## Creating Lists (`list` vs. Braces)

Use `list` whenever any element comes from a variable, a command substitution, or arbitrary user data:

```tcl
set lang "Tcl 9"
set items [list "first" $lang [expr {1 + 2}]]
puts $items
# => first {Tcl 9} 3
```

Notice that `list` automatically quotes elements containing whitespace (such as `{Tcl 9}`) so they remain single elements.
For purely static literals where no substitution is needed, braces `{...}` also form a valid list:

```tcl
set empty {}
set colors {red green blue}
```

~~~~exercism/advanced
Tcl values cache an internal representation alongside their string, and switching between interpretations of the same value is called **shimmering** (see [Internal Representations and Shimmering][shimmering]).
A braced literal such as `{red green blue}` is created with a plain "string" representation.
Tcl only builds the "list" representation the first time the value is used as a list, for example by `llength`.
A value created with the `list` command has the "list" representation from the start.
If you know a value will always be handled as a list, creating it with `list` is a tiny optimization.
~~~~

Never build lists by string interpolation such as `"$a $b"`, because whitespace inside `$a` or `$b` will split one logical element into multiple elements.

### Nested Lists

Lists can contain other lists as elements:

```tcl
set matrix [list [list 1 2 3] [list 4 5 6]]
puts [llength $matrix]
# => 2
```

## Length, Indexing, and Slicing (`llength`, `lindex`, `lrange`)

- `llength list` returns the number of elements in `list`.
- `lindex list ?index ...?` returns the element at `index`, or `""` if `index` is out of bounds.
- `lrange list first last` returns a sublist from `first` through `last`, **inclusive** on both ends, clamping out-of-bounds indices.

List commands accept zero-based index expressions (`0`, `end`, `end-N`, `M+N`, `M-N`, with no whitespace):

```tcl
set langs {Python Tcl Elixir Rust}

puts [llength $langs]
# => 4

puts [lindex $langs 0]
# => Python

puts [lindex $langs end-1]
# => Elixir

puts [lindex $langs 99]
# => ""

puts [lrange $langs 1 end]
# => Tcl Elixir Rust
```

### Nested Indexing with `lindex`

Passing multiple indices to `lindex` (or a list of indices as a single argument) traverses nested lists:

```tcl
set matrix {{1 2 3} {4 5 6}}

puts [lindex $matrix 1 2]
# => 6

puts [lindex $matrix {0 1}]
# => 2
```

## Modifying Variables in Place (`lappend`, `lset`)

`lappend` appends zero or more values to the list stored in `varName`, creating the variable if it does not yet exist, and returns the updated list:

```tcl
lappend queue "task-1" "task-2"
puts $queue
# => task-1 task-2
```

Calling `lappend varName` with no extra values ensures `varName` exists as a valid list (initializing it to `{}` if unset).

`lset` replaces an element at one or more indices in an existing list variable and returns the updated list:

```tcl
set row {a b c}
lset row 1 "B"
puts $row
# => a B c

set grid {{1 2} {3 4}}
lset grid 1 0 99
puts $grid
# => {1 2} {99 4}
```

Unlike `lindex`, `lset` raises an error if the target variable does not exist or if an index is out of bounds.
In Tcl 9, `lset` with an index of `end+1` (or an index equal to the list length) appends to the list, whereas earlier versions only allowed existing indices.

## Returning Modified Lists (`linsert`, `lreplace`)

`linsert list index ?element ...?` returns a new list with the given elements inserted **before** `index`:

```tcl
set nums {10 30 40}
puts [linsert $nums 1 20]
# => 10 20 30 40

puts [linsert $nums end+1 50]
# => 10 30 40 50
```

`lreplace list first last ?element ...?` returns a new list with elements `first` through `last` replaced by zero or more new elements:

```tcl
set nums {10 20 30 40}

# Replace a range with a single element
puts [lreplace $nums 1 2 25]
# => 10 25 40

# Delete a range by providing no replacement elements
puts [lreplace $nums 1 2]
# => 10 40

# Insert before an index when last < first
puts [lreplace $nums 1 0 15]
# => 10 15 20 30 40
```

## Searching (`lsearch`)

`lsearch ?options? list pattern` searches `list` for elements matching `pattern`.

~~~~exercism/note
By default, `lsearch` uses `-glob` matching, **not** `-exact`.
If `pattern` might contain glob metacharacters (`*`, `?`, `[`, `\`), pass `-exact` to match literally.
Later in the learning path we will learn about glob patterns and regular expressions (`regexp`).
~~~~

Common `lsearch` options:

| Option | Effect |
| --- | --- |
| `-exact` | Match the exact string rather than a glob pattern |
| `-glob` | Match using glob rules (the default) |
| `-regexp` | Match using Tcl regular expressions |
| `-nocase` | Ignore ASCII/Unicode case when comparing |
| `-all` | Return a list of all matching indices (or values with `-inline`) |
| `-inline` | Return matching element values instead of their indices |
| `-not` | Negate the match condition (keep non-matching elements) |
| `-start index` | Begin searching at `index` |
| `-index idx` | Match against a nested sub-element at `idx` |
| `-stride n` | Group flat list elements into tuples of length `n` |

```tcl
set files {main.tcl README.md test.tcl notes.txt}

puts [lsearch -glob $files "*.tcl"]
# => 0

puts [lsearch -all -inline -glob $files "*.tcl"]
# => main.tcl test.tcl

puts [lsearch -all -inline -not -glob $files "*.tcl"]
# => README.md notes.txt

puts [lsearch -exact $files "missing.tcl"]
# => -1
```

Without `-all` or `-inline`, `lsearch` returns `-1` when no element matches.
With `-all` or `-inline`, it returns `{}` when nothing matches.

## Sorting and Reversing (`lsort`, `lreverse`)

`lsort ?options? list` returns a new sorted list without mutating the original.

| Option | Behavior |
| --- | --- |
| `-ascii` | Lexicographical comparison by Unicode codepoint (default) |
| `-dictionary` | Case-insensitive, with embedded numbers sorted numerically (`file2` before `file10`) |
| `-integer` | Compare elements as integers |
| `-real` | Compare elements as floating-point numbers |
| `-increasing` | Sort smallest to largest (default) |
| `-decreasing` | Sort largest to smallest |
| `-nocase` | Ignore case during `-ascii` sorting |
| `-unique` | Remove duplicate elements (retaining the last duplicate in sort order) |
| `-index idx` | Sort a list of sublists by the element at `idx` |
| `-stride n` | Sort grouped tuples of length `n` by their first element (or `-index`) |

```tcl
puts [lsort -integer {10 2 30 4}]
# => 2 4 10 30

puts [lsort -dictionary {item10 item2 item1}]
# => item1 item2 item10

puts [lsort -unique {b a c a b}]
# => a b c
```

`lreverse list` returns a new list with all top-level elements in reverse order:

```tcl
puts [lreverse {1 2 3 {4 5}}]
# => {4 5} 3 2 1
```

## Destructuring (`lassign`)

`lassign list ?varName ...?` assigns successive elements of `list` to each named variable, sets any leftover variables to `""`, and returns a list of any remaining unassigned elements:

```tcl
set record {Ada Lovelace 1815 mathematician}
set extra [lassign $record first last birth]

puts "$first $last ($birth)"
# => Ada Lovelace (1815)

puts $extra
# => mathematician
```

Because `lassign` returns the tail of the list, it is handy for consuming a command's head arguments or popping items from a queue in a single expression:

```tcl
set queue [lassign $queue next]
```

## Common Pitfalls

- **Passing `$var` to `lappend` or `lset`**: Both commands expect a variable **name** (`lappend items x`), not its value (`lappend $items x`).
- **Forgetting that `linsert`, `lreplace`, `lsort`, and `lreverse` return a new list instead of changing the variable**: Calling `[lsort $items]` without `set items [lsort $items]` discards the sorted result.
- **Unintended globbing in `lsearch`**: Without `-exact`, `[lsearch $items "a*"]` treats `*` as a wildcard.
- **Using `lsort` without `-integer` on numbers**: Default `-ascii` sorting puts `"10"` before `"2"`.

[shimmering]: https://exercism.org/docs/tracks/tcl/history#h-internal-representations-and-shimmering
