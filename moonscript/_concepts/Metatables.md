# About

A metatable is a table attached to another table with `setmetatable`.
When Lua cannot handle an operation on the table by itself, it looks in the metatable for a matching key, such as `__index` or `__newindex`.
The operators in the `class-metamethods` concept (`__add`, `__tostring`, and so on) are found the same way.

## `setmetatable` and `getmetatable`

| Call | Result |
| --- | --- |
| `setmetatable(t, mt)` | sets `mt` as the metatable of `t`, and returns `t` |
| `setmetatable(t, nil)` | removes the metatable |
| `getmetatable(t)` | returns the metatable, or `nil` |

A table has one metatable at a time, and several tables can share one.
Only tables can get a metatable from `setmetatable`: `setmetatable(1, {})` is an error.

Strings are different: they all share one metatable, whose `__index` is the `string` library, and this is why `("abc")\upper!` works:

```moonscript
getmetatable("abc").__index == string  -- true
("abc")\upper!                          -- "ABC"
```

## `__index`

`__index` is used when a key is **absent** from a table.
A key that exists, even with the value `false`, never goes to the metatable.

| `__index` is | Lua does |
| --- | --- |
| a table | reads the key from that table, which can have its own metatable |
| a function | calls `function(table, key)` and uses its result |

The first form can be repeated, and this is how inheritance works: a lookup follows the chain of `__index` tables until it finds the key or runs out of tables.

```moonscript
base = {x: 1}
middle = setmetatable {y: 2}, {__index: base}
top = setmetatable {z: 3}, {__index: middle}

top.x  -- 1
top.y  -- 2
top.w  -- nil
```

An `__index` function is called every time the key is missing.
To compute a value once, store it with `rawset` before returning it:

```moonscript
calls = 0

squares = setmetatable {}, {
  __index: (tbl, n) ->
    calls += 1
    value = n * n
    rawset tbl, n, value
    value
}

squares[12]  -- 144, and calls is 1
squares[12]  -- 144, found in the table, and calls is still 1
```

## `__newindex`

`__newindex` is used when a key is **absent**, and you assign to it.

| `__newindex` is | Lua does |
| --- | --- |
| a function | calls `function(table, key, value)`, and stores nothing |
| a table | assigns to the key in that table, which is a regular assignment, so that table's own metatable applies, and the original stays empty |

```moonscript
store = {}
redirected = setmetatable {}, {__newindex: store}

redirected.a = 1
rawget redirected, "a"  -- nil
store.a                 -- 1
```

Inside a `__newindex` function, `tbl[key] = value` would run `__newindex` again and never stop.
Use `rawset(tbl, key, value)` to store the value.

An existing key can be assigned to freely, which makes `__newindex` a poor guard on its own.
For a table that checks every write, keep the data in a hidden table, and make the visible one an empty proxy:

```moonscript
checked = (rules) ->
  data = {}
  setmetatable {}, {
    __index: data
    __newindex: (tbl, key, value) ->
      valid = rules[key] value
      error "bad value for #{key}" unless valid
      data[key] = value
  }

person = checked {age: (v) -> type(v) == "number"}
person.age = 30
person.age  -- 30
```

## The raw functions

The `raw` functions skip metamethods completely.

| Function | Same as | Ignores |
| --- | --- | --- |
| `rawget(t, k)` | `t[k]` | `__index` |
| `rawset(t, k, v)` | `t[k] = v` | `__newindex` |
| `rawequal(a, b)` | `a == b` | `__eq` |
| `rawlen(t)` | `#t` | `__len` |

```moonscript
a = setmetatable {}, {__eq: -> true}
b = setmetatable {}, {__eq: -> true}

a == b            -- true, __eq says so
rawequal a, b     -- false, they are different tables
```

## Proxies and length

A proxy is empty, so `#proxy` is `0`, even when the data behind it has items.
A `__len` metamethod fixes that:

```moonscript
view = (data) ->
  setmetatable {}, {
    __index: data
    __len: => #data
  }

list = view {10, 20, 30}
#list    -- 3
list[2]  -- 20
```

`rawlen(list)` ignores `__len`, so it is still `0`.

## Protecting a metatable

If the metatable has a `__metatable` key, then `getmetatable` returns that value instead of the metatable, and `setmetatable` refuses to replace it:

```moonscript
locked = setmetatable {}, {__metatable: "locked"}
getmetatable locked  -- "locked"

-- setmetatable locked, {} would raise the error "cannot change a protected metatable"
```

## How MoonScript uses metatables

`class` is an application of what you have just seen:

- The methods are stored in `Class.__base`, which is the metatable of each instance, and has `__index` set to itself.
- The constructor makes an instance with an empty table that has this metatable, then runs `new`.
- A subclass's `__base` has a metatable whose `__index` is the parent's `__base`, so a failed method lookup goes on to the parent.
- The class table itself has a metatable too, with a `__call` that builds instances, and an `__index` so that lookups on the class also search the base and the parent.

```moonscript
class Animal
  speak: => "..."

class Dog extends Animal
  bark: => "woof"

pet = Dog!
getmetatable(pet) == Dog.__base                    -- true
getmetatable(Dog.__base).__index == Animal.__base  -- true
rawget Dog.__base, "speak"                         -- nil
pet\speak!                                         -- "..."
```

This is also why a class body should not define `__index` itself: MoonScript sets it, and the inheritance chain depends on it.

## Tips

- Use `rawget` to find out whether a table really holds a key, and `rawset` inside `__newindex` and `__index` functions.
- Remember that `__index` and `__newindex` run only for absent keys.
- Use a proxy when every read or write must be intercepted.
- Prefer `__index` tables to functions when you only need a fallback, because they are simpler.
