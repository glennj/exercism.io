# About

Every structured data value in MoonScript and Lua -- whether a list, dictionary, record, or module -- is built on Lua's single **table** data structure.
A table can hold integer sequence keys (`1, 2, ...`), string or arbitrary keys (`"host"`, `true`), or both in the same table.

## Key-value table literals

MoonScript uses `key: value` syntax (with a colon, not `=`) for unquoted string-keyed entries in table literals.
When entries are placed on separate lines, commas are optional.
When a key-value table is the value of an assignment, an implicit return, or a function argument, you can also omit the outer `{ ... }` braces by indenting the `key: value` lines:

```moonscript
inline = {host: "localhost", port: 8080}

indented =
  host: "localhost"
  port: 8080
```

Keeping `{ ... }` braces is clearer when passing multiple tables to a function call.

### Variable punning (`:var`)

Prefixing an identifier with `:` inside a table literal expands `:var` to `var: var`:

```moonscript
name = "Grace"
level = 12
record = {:name, :level}  -- {name: "Grace", level: 12}
```

### Computed keys (`[expr]: value`)

Unquoted `key: value` always creates a string key (`"key"`).
When the key comes from a variable, contains spaces or hyphens, or is a non-string value (such as a number or boolean), wrap the key expression in square brackets:

```moonscript
field = "team"
lookup = {
  [field]: "red"
  ["first-place"]: true
  [10]: "ten"
}
```

## Accessing keys: `.key` vs. `[key]`

- `tbl.key` is syntactic sugar for `tbl["key"]` and works for any valid identifier key.
- `tbl[expr]` evaluates `expr` and looks up that key, which is required when the key is in a variable or is not an identifier.

```moonscript
user = {name: "Lin", ["full name"]: "Lin Yao"}
key = "name"

a = user.name           -- "Lin"
b = user[key]           -- "Lin"
c = user["full name"]   -- "Lin Yao"
```

Reading a key that is not present in the table evaluates to `nil`.

## Deleting keys and why `nil` cannot be stored

In Lua tables, a key exists if and only if its associated value is not `nil`.
Setting `tbl[key] = nil` (or `tbl.key = nil`) removes `key` from `tbl` completely, and storing `nil` as a value is impossible.
(Keys themselves also cannot be `nil` or `NaN` -- "Not a Number", such as `0 / 0`.)

```moonscript
scores = {Alice: 100, Bob: 200}
scores.Bob = nil  -- Bob is removed; scores is {Alice: 100}
```

## Checking emptiness with `next`

For a key-value table, `#tbl` only inspects consecutive integer keys starting at `1` -- it ignores string keys completely and returns `0` for `{Alice: 100}`.
To check whether *any* table (sequence, key-value map, or mixed) is empty, use Lua's built-in `next(tbl)` function, which returns `nil` when `tbl` has no keys at all and returns some key otherwise:

```moonscript
is_empty = (tbl) -> next(tbl) == nil

a = is_empty {}             -- true
b = is_empty {Alice: 100}   -- false
c = is_empty {10, 20}       -- false
```

(Note that `next` does not guarantee any particular key order for non-sequence keys.)

## Nested tables

Because tables are values, a table can store other tables as values, and lookups can be chained with `.` or `[...]`:

```moonscript
board =
  game: "MoonQuest"
  players: {
    Alice: {score: 120, active: true}
    Bob: {score: 95, active: false}
  }

alice_score = board.players.Alice.score  -- 120
```

## Unified sequence-and-map model

In Lua, a single table has both an array part (for contiguous `1..n` integer keys) and a hash part (for all other keys).
For example, a single table can hold both sequence elements and named keys at the same time:

```moonscript
mixed = {"first", "second", label: "pair"}
first = mixed[1]     -- "first"
label = mixed.label  -- "pair"
count = #mixed       -- 2 (counts only the 1..2 sequence part)
```

Keep in mind that `#tbl` only counts the contiguous `1..n` sequence part and ignores named keys.
