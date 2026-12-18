# About

MoonScript builds on Lua's single compound data structure: the **table**.
When a table stores values at consecutive integer keys `1, 2, ..., n` with no `nil` (missing value) gaps, it is called a **sequence**.

## Sequence literals

Create sequences using curly braces (`{ ... }`).
Within a table literal, commas are optional when elements are placed on separate lines, and trailing commas are allowed.
An empty sequence is `{}`.
(Unlike languages such as Python or JavaScript, `[]` is not an empty table literal in MoonScript -- square brackets are reserved for indexing and list comprehensions.)

```moonscript
empty = {}
inline = {10, 20, 30}

multiline = {
  "Lua"
  "MoonScript"
  "Elixir"
}
```

## 1-based indexing and `nil`

Like Lua, MoonScript uses **1-based indexing** for sequences.
The first element is at index `1`, and the last element of a non-empty sequence `items` is at index `#items`.
Reading an index before `1` or past `#items` does not raise an error -- it evaluates to `nil` (the absence of a value).

```moonscript
items = {"alpha", "beta", "gamma"}

first = items[1]       -- "alpha"
last = items[#items]   -- "gamma"
before = items[0]      -- nil
after = items[4]       -- nil
```

Assigning to an existing index updates that slot in place, and assigning to `#items + 1` appends a new element.

```moonscript
items = {"alpha", "beta", "gamma"}
items[2] = "BETA"      -- {"alpha", "BETA", "gamma"}
items[#items + 1] = "delta"
```

## The `#` length operator and contiguous sequences

The `#` operator returns the length of a sequence.
However, Lua defines a sequence strictly as a table whose positive integer keys form a contiguous range `1..n` with no `nil` values ("holes").

If you create a hole by assigning `nil` to an interior index (such as `items[2] = nil`), `#items` is no longer guaranteed to return the highest index.
Instead, Lua may return any index `i` where `items[i]` is non-`nil` and `items[i + 1]` is `nil`, or `0` if `items[1]` is `nil`.
For example, `{"a", nil, "c"}` could report a length of `1` or `3`.
Assigning past `#items + 1` (such as `items[5] = "e"` on a 3-element sequence) also creates a hole at the skipped indices.
To delete an element from a sequence without leaving a hole, always use `table.remove` rather than assigning `nil`.

```moonscript
-- Avoid: items[2] = nil leaves a hole and makes #items unreliable.
-- Prefer table.remove, which shifts subsequent elements down:
items = {"a", "b", "c"}
table.remove items, 2   -- {"a", "c"}, #items is 2
```

## MoonScript inclusive slicing

MoonScript provides slice syntax (`items[start, stop]`, or `items[start, stop, step]` with an optional step) for iterating a subrange of a sequence with the `*` operator.
Slices are most commonly used inside a list comprehension (`[x for x in *...]`), which collects each iterated item into a new sequence and is covered in detail in later concepts:

```moonscript
letters = {"a", "b", "c", "d", "e"}

mid = [x for x in *letters[2, 4]]         -- {"b", "c", "d"}
head = [x for x in *letters[, 3]]         -- {"a", "b", "c"}
tail = [x for x in *letters[3, ]]         -- {"c", "d", "e"}
stepped = [x for x in *letters[1, 5, 2]]  -- {"a", "c", "e"}
```

Keep three details in mind when slicing in MoonScript:

- **Inclusive bounds**: Both `start` and `stop` are 1-based and included in the result (`letters[2, 4]` yields indices `2`, `3`, and `4`).
- **Iteration context only**: Slice notation `items[start, stop]` is only valid as the target of `*` in a `for` loop or list comprehension; writing `items[2, 4]` as a standalone expression fails to compile.
  To copy a slice without a comprehension, use `table.move(items, start, stop, 1, {})`.
- **No negative indices**: Unlike Python, negative bounds such as `letters[-3, -1]` do not count from the end of the sequence; MoonScript compiles the bounds directly into a numeric loop from `start` to `stop`.

## The `table` library

Lua's standard `table` library provides the core operations for sequences:

### `table.insert` and `table.remove`

`table.insert(list, value)` appends `value` at `#list + 1`.
`table.insert(list, pos, value)` inserts `value` at `pos` (between `1` and `#list + 1`), shifting elements at `pos..#list` up by one.

`table.remove(list)` removes and returns `list[#list]` (or `nil` if empty).
`table.remove(list, pos)` removes and returns `list[pos]`, shifting elements at `pos + 1..#list` down by one.

```moonscript
queue = {"first", "third"}
table.insert queue, 2, "second"  -- {"first", "second", "third"}
table.insert queue, "fourth"     -- {"first", "second", "third", "fourth"}

head = table.remove queue, 1     -- "first"; queue is {"second", "third", "fourth"}
tail = table.remove queue        -- "fourth"; queue is {"second", "third"}
```

### `table.concat`

`table.concat(list [, sep [, i [, j]]])` joins strings and numbers from `list[i]` through `list[j]` into a single string, inserting `sep` (default `""`) between adjacent elements.
If `i > j`, it returns `""`.

```moonscript
parts = {"2026", "12", "10"}
iso_date = table.concat parts, "-"        -- "2026-12-10"
year_month = table.concat parts, "-", 1, 2 -- "2026-12"
```

### `table.sort`

`table.sort(list [, comp])` sorts `list` in place and returns nothing.
Without a comparator, elements are compared with `<`.
Because functions are values, you can pass an inline comparator function directly as the second argument.
A comparator function such as `(a, b) -> a > b` must return `true` when `a` should appear before `b` and `false` otherwise.
The comparison must define a consistent order -- for example, `a` and `b` cannot both sort before each other.

```moonscript
scores = {40, 10, 30, 20}
table.sort scores                          -- {10, 20, 30, 40}
table.sort scores, (a, b) -> a > b         -- {40, 30, 20, 10}
```

### `table.move`

`table.move(src, first, last, dest_pos [, dest])` copies elements `src[first]` through `src[last]` into `dest` starting at index `dest_pos` (defaulting `dest` to `src`) and returns `dest`.
It handles overlapping ranges within the same table safely, and passing `{}` as `dest` is an idiomatic way to copy a sequence or slice.

```moonscript
source = {"a", "b", "c", "d"}
slice = table.move source, 2, 3, 1, {}  -- {"b", "c"}

-- Shift elements 1..2 right by one position within the same table
table.move source, 1, 2, 2              -- {"a", "a", "b", "d"}
```

### `table.create` (Lua 5.5)

Lua 5.5 adds `table.create(nseq [, nrec])`, which allocates a new empty table pre-sized to hold `nseq` sequence elements (and optionally `nrec` non-sequence keys).
Pre-allocating avoids repeated internal table resizing when building large sequences of known size.
Note that `table.create` only reserves capacity -- the table starts empty (`#t` is `0`), and elements must still be assigned before `#` reflects them.

```moonscript
buffer = table.create 100   -- capacity for 100 sequence items, #buffer is 0
buffer[1] = "first"         -- #buffer is 1
```
