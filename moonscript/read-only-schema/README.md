# Read-Only Schema

Welcome to Read-Only Schema on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Metatables

Every Lua table can have a **metatable**, which is another table.
The metatable tells Lua what to do when the table cannot handle an operation itself, such as reading a key that is not there.
Metamethods such as `__tostring` in a `class` work because MoonScript stores them in a metatable.
Here, you will use metatables directly on plain tables.

### Setting and reading a metatable

`setmetatable(table, metatable)` attaches the metatable and returns the same table.
`getmetatable(table)` returns the metatable, or `nil` if there is none:

```moonscript
meta = {}
scores = setmetatable {}, meta
getmetatable(scores) == meta  -- true
getmetatable {}               -- nil
```

A metatable is a normal table, and the special keys in it start with two underscores, like the metamethods in a class.

### Fallbacks with `__index`

When you read a key that a table does not have, Lua looks at the `__index` entry of its metatable.
If `__index` is a table, Lua looks for the key in that table instead:

```moonscript
defaults = {color: "red", size: 10}
settings = setmetatable {size: 5}, {__index: defaults}

settings.size   -- 5, the table has its own value
settings.color  -- "red", found in defaults
settings.other  -- nil, found nowhere
```

The fallback table is not copied, so later changes to `defaults` are seen through `settings`.
Assigning to `settings.color` stores the value in `settings` and leaves `defaults` alone.
`__index` is only consulted for a key that the table does not have.

### Skipping the metatable with `rawget`

`rawget(table, key)` reads a key from the table itself, ignoring the metatable.
It tells you whether the table really holds a value:

```moonscript
defaults = {color: "red"}
settings = setmetatable {}, {__index: defaults}

settings.color                -- "red"
rawget settings, "color"      -- nil
```

### Computing values with an `__index` function

`__index` can also be a function.
It receives the table and the missing key, and the result is the value that is read:

```moonscript
shout = setmetatable {}, {
  __index: (tbl, key) -> key\upper! .. "!"
}

shout.hello  -- "HELLO!"
```

### Intercepting writes with `__newindex`

When you assign to a key that the table does not have, Lua looks at `__newindex`.
If it is a function, Lua calls it with the table, the key, and the value, instead of storing anything.
Assigning to a key that already exists does not call it.
`__newindex` can also be a table, but you will not need that here.

To store a value from inside `__newindex`, use `rawset(table, key, value)`, which writes to the table and ignores the metatable.
A plain `tbl[key] = value` would call `__newindex` again, forever:

```moonscript
log = {}
tracked = setmetatable {}, {
  __newindex: (tbl, key, value) ->
    table.insert log, key
    rawset tbl, key, value
}

tracked.a = 1
tracked.b = 2
tracked.a = 3
tracked.a  -- 3
log        -- {"a", "b"}, the second assignment to `a` did not call __newindex
```

### Read-only tables

Since `__newindex` is not called for keys that exist, a table cannot stop writes to keys it already holds.
The usual solution is a **proxy**: an empty table that forwards reads to the real data, and refuses writes.
`error "message"` stops the program with that message:

```moonscript
read_only = (data) ->
  setmetatable {}, {
    __index: data
    __newindex: (tbl, key, value) ->
      error "table is read-only"
  }

config = read_only {port: 8080}
config.port  -- 8080

-- config.port = 9090 would raise the error "table is read-only"
```

Because the proxy is always empty, every write finds an absent key, so `__newindex` always runs.

### Classes are built from metatables

A MoonScript `class` uses exactly these tools.
The methods of a class are kept in a table, `Class.__base`, which is also the metatable of every instance, and its `__index` points to itself:

```moonscript
class Animal
  new: (@name) =>

  speak: =>
    "#{@name} makes a sound"

pet = Animal "Tom"
getmetatable(pet) == Animal.__base  -- true
rawget pet, "name"                  -- "Tom", stored in the instance
rawget pet, "speak"                 -- nil, found through the metatable
pet\speak!                          -- "Tom makes a sound"
```

For a subclass, the base table has its own metatable, and that metatable's `__index` is the parent's base table.
A method lookup follows these links one after another until it finds the key.

## Instructions

A small application keeps its settings in tables.
You are building the tools that make those tables safer to use: tables with default values, values that are worked out when first needed, records that check what is written into them, and tables that cannot be changed at all.

Your module returns a table with the functions `with_defaults`, `defaults_of`, `is_default`, `lazy`, `record`, and `read_only`.

## 1. Fall back to defaults

Implement `with_defaults(defaults, values)`.
It returns the table `values`, set up so that reading a key it does not have gives the value from the table `defaults`.
If `values` is not given, use a new empty table.

The defaults are not copied: later changes to `defaults` show up in the result.
Assigning a key stores it in the result, and does not change `defaults`.

```moonscript
defaults = {color: "red", size: 10}
settings = ReadOnlySchema.with_defaults defaults, {size: 5}

settings.size   -- 5
settings.color  -- "red"
settings.other  -- nil
```

## 2. Find the defaults

Implement `defaults_of(tbl)`.
For a table made by `with_defaults`, it returns the `defaults` table.
For a table with no metatable, it returns `nil`.

```moonscript
ReadOnlySchema.defaults_of settings  -- the table {color: "red", size: 10}
ReadOnlySchema.defaults_of {}        -- nil
```

## 3. Tell defaults apart

Implement `is_default(tbl, key)`.
It returns `true` if `tbl[key]` has a value, but the table does not hold the key itself, so the value comes from its defaults.
It returns `false` if the table holds the key, or if the key is found nowhere.

```moonscript
ReadOnlySchema.is_default settings, "color"  -- true
ReadOnlySchema.is_default settings, "size"   -- false
ReadOnlySchema.is_default settings, "other"  -- false
```

## 4. Compute values when needed

Implement `lazy(compute)`.
It returns an empty table.
The first time you read a key, the table calls `compute(key)`, stores the result under that key, and gives it to you.
Reading the same key again gives the stored value without calling `compute` again.

```moonscript
squares = ReadOnlySchema.lazy (n) -> n * n

squares[12]  -- 144, computed
squares[12]  -- 144, stored, so not computed again
```

## 5. Check what is written

Implement `record(validators)`.
The table `validators` maps each allowed field name to a function that is given a value, and returns `true` if the value is acceptable.

The table that `record` returns:

- starts empty, and reading a field that was never set gives `nil`.
- accepts a write if the field has a validator that returns `true`, and stores the value, so that reading it gives the value back.
- raises an error with the message `unknown field <name>` if the field has no validator.
- raises an error with the message `invalid value for <name>` if the validator returns `false`.

This applies to every write, including a change to a field that already has a value.
A write that raises an error leaves the table as it was.

```moonscript
person = ReadOnlySchema.record {
  name: (value) -> type(value) == "string"
  age: (value) -> type(value) == "number" and value >= 0
}

person.name = "Ada"
person.name   -- "Ada"
person.age = -1     -- raises the error "invalid value for age"
person.email = "x"  -- raises the error "unknown field email"
```

## 6. Make a table read-only

Implement `read_only(tbl)`.
It returns a table that shows the contents of `tbl`, but cannot be changed.

Reading a key gives the value in `tbl`, including a later change to `tbl`.
Assigning any key, new or existing, raises an error with the message `table is read-only`.

```moonscript
config = ReadOnlySchema.read_only {port: 8080}

config.port         -- 8080
config.port = 9090  -- raises the error "table is read-only"
config.host = "x"   -- raises the error "table is read-only"
```

## Source

### Created by

- @glennj