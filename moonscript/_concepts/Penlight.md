# About

Penlight is a library of Lua helpers, and its modules are named `pl.*`.
It is installed with `busted`, so a test run on Exercism, or on your own computer, always has it.
Penlight is written in Lua, and it works with MoonScript like any other Lua module.
This concept uses three of its modules: `pl.List`, `pl.Set`, and `pl.tablex`.

## `pl.List`

`List` is a class.
`List {1, 2, 3}` and `List.new {1, 2, 3}` both make a list, and `List!` makes an empty one.
A list is an ordinary table that Penlight has marked as a list, so it works with `#`, with indexes, and with `for item in *list`.
A list prints as `{1,2,3}`.

| Method | What it does |
| --- | --- |
| `slice(first, last)` | a new list with the items from `first` to `last` |
| `map(fn, ...)` | a new list with `fn(item, ...)` for each item |
| `filter(fn, arg)` | a new list with the items for which `fn(item, arg)` is true |
| `reduce(fn)` | combines the items from left to right, without a starting value |
| `join(delimiter)` | the items as one string, and each item is turned into text first |
| `contains(value)` | `true` if the value is in the list |
| `index(value)` | the position of the value, or `nil` |
| `count(value)` | how many times the value is in the list |
| `sorted(fn)` | a sorted copy |
| `clone!` | a copy |

`List.range(first, last, step)` makes a list of numbers, and `List.split(text, delimiter)` makes a list of strings.

### Slices

`slice` uses positions from 1, and it includes both ends.
A negative position counts from the end, so `-1` is the last item.
Positions that are out of range are cut to the list, and a slice that has nothing in it is an empty list:

```moonscript
List = require "pl.List"

numbers = List {10, 20, 30, 40, 50}

numbers\slice(2, 4)   -- {20, 30, 40}
numbers\slice(2)      -- {20, 30, 40, 50}
numbers\slice(-2)     -- {40, 50}
numbers\slice(1, -2)  -- {10, 20, 30, 40}
numbers\slice(2, 99)  -- {20, 30, 40, 50}
numbers\slice(4, 2)   -- {}
```

### Methods that change the list

The methods `map`, `filter`, `slice`, and `sorted` return a new list.
Some other methods change the list itself and return the list, so that you can chain them.
These include `append`, `extend`, `insert`, `remove`, `sort`, and `reverse`.
`pop` changes the list too, but it returns the item:

```moonscript
List = require "pl.List"

list = List {3, 1, 2}
list\append(9)\sort!   -- {1, 2, 3, 9}
list\pop!              -- 9
list                   -- {1, 2, 3}
```

### Extra arguments

`map` and `filter` pass their extra arguments to the function, after the item.
Be careful with the comma, because a comma after a function body is part of the function body.
Put the function in parentheses:

```moonscript
List = require "pl.List"

numbers = List {10, 20, 30, 40, 50}

numbers\map(((n, by) -> n + by), 1)        -- {11, 21, 31, 41, 51}
numbers\filter(((n, limit) -> n > limit), 35)  -- {40, 50}
```

### Making a list

`List` does not copy a plain table that has items at 1, 2, 3, and so on.
It marks the table that you give it as a list, and it returns that same table:

```moonscript
List = require "pl.List"

plain = {1, 2, 3}
list = List plain

list == plain         -- true, it is the same table
plain\append 4        -- and plain has the methods now
```

A table with only named keys, an empty table, and an instance of a class are not reused: you get a new list.
A `List` is copied when you pass it to `List`.
`List(plain)\clone!` gives a separate list, but `plain` still becomes a list.
To leave `plain` as it is, use a comprehension: `List [n for n in *plain]`.
A comprehension makes a new table first, so the original does not change.

### Comparing lists

`==` on two lists is `true` when they have the same items in the same order.
`..` joins two lists into a new one.
In a busted test, `assert.are.same` compares only the items, so a `List` is the same as a plain table with the same items.

## `pl.Set`

A set is a table where the values are the keys, and each key has the value `true`.
`Set {"a", "b"}` takes a list, and `Set!` is an empty set.
`Set(list)` works for a `pl.List` too.

The reference below uses `a` and `b` for two sets.

| Expression | What it is |
| --- | --- |
| `a.x` | `true` if `x` is in the set, and `nil` if it is not |
| `#a` | the number of values |
| `a + b`, `a * b`, `a - b`, `a ^ b` | union, intersection, difference, and symmetric difference |
| `a < b` | `true` if `a` is a subset of `b` |
| `a == b` | `true` if the sets have the same values |
| `Set.values(a)` | a `List` of the values, in no fixed order |
| `Set.isempty(a)` | `true` if there is nothing in `a` |
| `Set.isdisjoint(a, b)` | `true` if they have no values in common |
| `Set.map(a, fn)` | a new set of `fn(value)` |

The operators make new sets.
You can set a value by assigning to it, `a.x = true`, and remove it with `a.x = nil`.

### Subsets

`a < b` is true when every value of `a` is in `b`, and that includes the case when the two sets are equal.
It is not a "proper subset" test:

```moonscript
Set = require "pl.Set"

a = Set {"x", "y"}

(a < a)                    -- true
(a < Set {"x", "y", "z"})  -- true
(a < Set {"x"})            -- false
```

Penlight has no `<=` for sets, and `a <= b` raises an error in Lua 5.5.
Use `a < b`, or `a == b or a < b` when you need to be explicit.
`a > b` is `b < a`.

### No methods

A `Set` has no methods, so a member such as `"values"` cannot be mistaken for one.
Call the functions through the module, as in `Set.values(a)`.

Use `true` to add a value and `nil` to remove it.
Values are compared by `==`, so the number `1` and the string `"1"` are different values.

### Printing and order

A set has no order, and it prints in a different order from the one you used to make it.
Do not depend on the order of `Set.values(a)`.
Sort it first, with `\sort!`, or compare sets with `==`:

```moonscript
Set = require "pl.Set"

Set.values(Set {"b", "a", "c"})\sort!  -- {"a", "b", "c"}
```

## `pl.tablex`

`pl.tablex` has functions for tables, and it does not need a class.
Most of them take the table as the first argument.

| Function | What it does |
| --- | --- |
| `tablex.keys(t)`, `tablex.values(t)` | a `List` of the keys, or of the values, in no fixed order |
| `tablex.size(t)` | the number of keys, including keys that are not in the list part |
| `tablex.copy(t)` | a copy of the top level only, where the tables inside are shared |
| `tablex.deepcopy(t)` | a copy that also copies the tables inside |
| `tablex.deepcompare(a, b)` | `true` if the content is the same |
| `tablex.merge(a, b, all)` | a new table that combines `a` and `b` |
| `tablex.index_map(list)` | a table from each value to its position |

### Sizes

`#` counts only the list part of a table.
`tablex.size` counts every key:

```moonscript
tablex = require "pl.tablex"

record = {name: "Ada", role: "dev"}

#record                -- 0
tablex.size record    -- 2
```

### Deep copy and deep compare

`tablex.deepcopy` copies a table, the tables inside it, and so on.
A copy of an instance of a class is still an instance of the class:

```moonscript
tablex = require "pl.tablex"

class Point
  new: (@x, @y) =>

  sum: => @x + @y

original = Point 1, 2
copy = tablex.deepcopy original

copy\sum!        -- 3
copy == original -- false, because it is another table
```

`tablex.deepcompare(a, b)` compares the keys and the values, and it goes into the tables inside.
The order of the keys does not matter, and it compares the fields of instances too.
A number and a string are different values, and the number `1.0` is the same as `1`:

```moonscript
tablex = require "pl.tablex"

tablex.deepcompare {x: 1, y: {2}}, {y: {2}, x: 1}         -- true
tablex.deepcompare {a: "1"}, {a: 1}                       -- false
tablex.deepcompare {a: 1.0}, {a: 1}                       -- true
```

### Merging

`tablex.merge(a, b, all)` always returns a new table, and it does not change `a` or `b`.
If `all` is `false` or missing, you get the keys that are in both tables, with the values of `a`.
This is an intersection, and it is not what a merge is in other languages.
Pass `true` to get a union:

```moonscript
tablex = require "pl.tablex"

a = {x: 1, y: 2}
b = {y: 20, z: 30}

tablex.merge(a, b, true)   -- {x: 1, y: 20, z: 30}
tablex.merge(a, b)         -- {y: 2}
```

`tablex.update(a, b)` is different, because it copies the keys of `b` into `a` and returns `a`.

### Index maps

If a value is in the list more than once, `tablex.index_map` stores a list of all its positions:

```moonscript
tablex = require "pl.tablex"

positions = tablex.index_map {"a", "b", "a"}
positions.b  -- 2
positions.a  -- {1, 3}
```

## Tips

- Use `List` for a sequence of items, `Set` for membership questions, and `tablex` for whole tables.
- Remember that `List(plain)` changes `plain`.
- Do not print a `Set` or `tablex.keys` and expect an order.
- Penlight has many more modules, such as `pl.stringx` and `pl.pretty`.
