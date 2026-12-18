# About

MoonScript **table comprehensions** construct a new Lua table of key-value pairs in one expression using curly braces (`{...}`).
Unlike [list comprehensions][list-comprehensions] (`[...]`, a sibling concept that appends values sequentially at integer indices `1, 2, ...`), table comprehensions assign `result[key_expr] = val_expr` on each iteration.

## Syntax and `pairs` iteration

A table comprehension has the form `{key_expr, val_expr for ...}`:

```moonscript
inventory = {apples: 4, oranges: 7, pears: 2}
restocked = {fruit, count + 10 for fruit, count in pairs inventory}
-- {apples: 14, oranges: 17, pears: 12}
```

Lua's `pairs(tbl)` iterates over every key and value in `tbl`, regardless of whether the keys are strings, numbers, booleans, or mixed types.
Unlike `*seq` (which iterates integer indices `1` through `#seq` in order), `pairs` visits entries in an unspecified hash order.
Do not rely on `pairs` iteration order when building results that depend on sequence ordering.

You can also inspect the compiled Lua to see what MoonScript generates:

```lua
local restocked
do
  local _tbl_0 = { }
  for fruit, count in pairs(inventory) do
    _tbl_0[fruit] = count + 10
  end
  restocked = _tbl_0
end
```

## Filtering with `when`

Place a `when condition` guard after the `for` clause to keep only entries that satisfy `condition`:

```moonscript
rates = {alice: 80, bob: 45, carol: 95}
senior = {name, rate for name, rate in pairs rates when rate >= 80}
-- {alice: 80, carol: 95}
```

As with `if` conditions in MoonScript, only `false` and `nil` are falsy; `0` and `""` are truthy.

## Key-value inversion and duplicate keys

Inverting a table swaps `key_expr` and `val_expr`:

```moonscript
port_to_service = {[80]: "http", [443]: "https", [22]: "ssh"}
service_to_port = {service, port for port, service in pairs port_to_service}
-- {http: 80, https: 443, ssh: 22}
```

Two Lua table rules matter when inverting or transforming keys:

- **Duplicate keys overwrite**: if multiple entries produce the same `key_expr`, later iterations overwrite earlier ones.
  Because `pairs` order is unspecified, which original key survives on a collision is also unspecified.
- **`nil` keys fail, `nil` values omit**: if `key_expr` evaluates to `nil`, Lua raises a `table index is nil` error at runtime; if `val_expr` evaluates to `nil`, that key is omitted from the result table.

## Indexing sequences into lookup maps

Table comprehensions are not limited to `pairs`.
You can iterate a 1-based sequence with `*seq` or a numeric range `i = start, stop` to build a key-value map or lookup set:

```moonscript
roles = {"viewer", "editor", "admin"}
has_role = {role, true for role in *roles}
-- {viewer: true, editor: true, admin: true}

squares_by_n = {n, n * n for n = 1, 4}
-- {[1]: 1, [2]: 4, [3]: 9, [4]: 16}
```

Checking `has_role[candidate]` is a constant-time (`O(1)` average) lookup, which is cleaner and faster than scanning `roles` repeatedly.

## Nested `for` clauses

Table comprehensions also support multiple `for` clauses, with the leftmost `for` as the outer loop:

```moonscript
groups = {
  a: {"x", "y"}
  b: {"z"}
}
owner_of = {item, group for group, items in pairs groups for item in *items}
-- {x: "a", y: "a", z: "b"}
```

## Preferring comprehensions over manual loops

By track convention, when transforming, filtering, or indexing a table into a new key-value table, prefer a table comprehension over initializing an empty `{}` table and populating it in a `for` loop.
Comprehensions keep the transformation declarative and work directly as implicit return values.

[list-comprehensions]: https://exercism.org/tracks/moonscript/concepts/list-comprehensions
