# About

The `moon` module is part of MoonScript's own library.
It is loaded with `require "moon"`.
It is written in MoonScript, and every function also works on plain Lua values.
`require "moon.all"` instead puts all the functions into the global scope, so you can write `p` and `fold` without `moon.`.
Be careful, because this replaces the global `type` and `debug` with the `moon` versions, and `type` then gives classes for instances.
This page uses the `moon.` form, because it shows where each function comes from.

## Reference

| Function | What it does |
| --- | --- |
| `moon.type(v)` | the class of an instance, `"class"` for a class, and Lua's `type` for the rest |
| `moon.is_class(v)` | `true` if `v` is a class |
| `moon.is_instance(v)` | `true` if `v` is an instance of a class |
| `moon.is_object(v)` | a true value (the class) for instances and for classes, and a false value for everything else |
| `moon.is_instance_of(v, cls)` | `true` if `v` is an instance of `cls` or of a subclass |
| `moon.is_subclass_of(cls, parent)` | `true` if `cls` is below `parent` in the hierarchy |
| `moon.p(...)` | prints each argument, with the tables written out |
| `moon.dump(v)` | returns the text that `p` prints |
| `moon.fold(list, fn)` | combines the list items from left to right |
| `moon.copy(t)` | a shallow copy |
| `moon.defaultbl(t, fn)` | a table that makes missing values with `fn(t, key)` |
| `moon.extend(a, b, ...)` | makes `a` fall back to `b`, and `b` to the next |
| `moon.mixin(self, cls, ...)` | copies methods of a class, and runs its constructor |
| `moon.mixin_object(self, obj, names)` | forwards the named methods to `obj` |
| `moon.mixin_table(self, t, keys)` | copies the listed keys, or all of them |
| `moon.bind_methods(obj)` | a proxy of `obj` whose functions are already bound |

## Types and instances

`moon.type(instance)` returns the class table, so compare it with `==`.
Use `.__name` to get the name of the class as a string.

```moonscript
moon = require "moon"

class Animal
class Dog extends Animal

moon.type(Dog!) == Dog       -- true, and `moon.type(Dog!) == Animal` is false
moon.type(Dog!).__name       -- "Dog"
moon.type(moon.type(Dog!))   -- "class"
```

`moon.type` looks only at the exact class, but `moon.is_instance_of` follows the parents:

```moonscript
moon = require "moon"

class Animal
class Dog extends Animal

pet = Dog!
moon.is_instance_of pet, Animal  -- true
moon.type(pet) == Animal         -- false
```

`moon.is_instance_of(value, cls)` raises an error unless `value` is an instance, and `moon.is_subclass_of(cls, parent)` raises an error unless `cls` is a class.
Check first with `moon.is_instance` or `moon.is_class`, when the value could be anything.
`moon.is_subclass_of(Dog, Dog)` is `false`, because a class is not below itself.

Be careful with `moon.is_object`, because it also gives a true value for a class.
Use `moon.is_instance` to test for an instance.

## `moon.p`

`moon.p` prints each argument on its own, followed by a blank line.
Tables are written out, nested tables are indented, and an instance has the name of its class in angle brackets:

```moonscript
moon = require "moon"

class Point
  new: (@x) =>

moon.p Point 3
-- <Point>{
--     [x] = 3
-- }
```

The order of keys that are not list items can change from one run to the next.

## `fold`

`fold` takes no starting value.
The first call gets the first two items, and a list of one item gives that item without calling the function.
An empty list gives `nil`.
The combining function can be a built-in such as `math.max`:

```moonscript
moon = require "moon"

moon.fold {5, 3, 9}, math.max  -- 9
moon.fold {1, 2, 3}, (a, b) -> a - b  -- -4, which is (1 - 2) - 3
```

## `copy`

The copy has the same keys and values, and no metatable.
A copy of an instance has its fields but not its methods:

```moonscript
moon = require "moon"

class Dog
  new: (@name) =>
  speak: => "#{@name} barks"

pet = Dog "Rex"
duplicate = moon.copy pet

duplicate.name   -- "Rex"
duplicate.speak  -- nil
```

## `defaultbl`

The value that `fn` returns is stored under the key, so it is created once.
Reading a missing key creates it, so even a look-up that finds nothing changes the table:

```moonscript
moon = require "moon"

counts = moon.defaultbl (tbl, key) -> 0

counts.apples += 1
counts.apples += 1

counts.apples  -- 2
counts.pears   -- 0, and now `pears` is a key of the table
```

If you pass an existing table first, its values are kept.
`defaultbl` sets the metatable on that very table and returns it, replacing any metatable the table had:

```moonscript
moon = require "moon"

counts = moon.defaultbl {apples: 5}, (tbl, key) -> 0
counts.apples  -- 5
counts.pears   -- 0
```

## `extend`

`moon.extend(a, b, c)` makes `a` fall back to `b`, and `b` fall back to `c`, using `__index` metatables.
It returns `a`.
Any metatable that those tables already had is replaced.
A key that is missing from `a` is looked up in `b`, then in `c`:

```moonscript
moon = require "moon"

base = {a: 1}
middle = {b: 2}
top = {c: 3}

moon.extend top, middle, base
top.a  -- 1, found in base
top.c  -- 3
```

It does nothing if you give it fewer than two tables.

## Mixing in

`moon.mixin(self, cls, ...)` copies the methods of `cls` into `self`, as normal fields, and runs the constructor of `cls` on `self`.
It skips methods whose names start with two underscores, so the metamethods of the class are not copied.
It copies only the methods written in `cls` itself, so methods that `cls` inherits from a parent class are not copied.
`self` can be an instance or a plain table.

`moon.mixin_object(self, object, names)` is different, because the methods keep working on `object`.
Calling `car\start!` runs `engine.start(engine)`, and `@` inside `start` is the engine, not the car.

`moon.mixin_table` just copies values.
If a listed key is missing from the source, the target's key becomes `nil`:

```moonscript
moon = require "moon"

target = {color: "blue"}
moon.mixin_table target, {size: 3}, {"color", "size"}

target.color  -- nil
target.size   -- 3
```

## `bind_methods`

The proxy gives other fields, such as numbers and strings, as they are.
Only functions are bound.
A bound function is made the first time you read it, and the same one is returned every time.

```moonscript
moon = require "moon"

class Counter
  new: =>
    @count = 0

  increment: =>
    @count += 1

counter = Counter!
bound = moon.bind_methods counter

increment = bound.increment
increment!
increment!
counter.count  -- 2
```

This is useful for callbacks, which are called as plain functions.

## Other functions

`moon.run_with_scope` and `moon.debug.upvalue` change how functions find their variables.
They are meant for tools and special cases, and most programs never need them.

## Tips

- Use `moon.is_instance_of` with a guard, because it raises an error for plain values.
- Use `moon.defaultbl` for grouping and counting.
- Prefer `class ... extends` for a real "is a" relationship, and use `mixin` for a few shared methods.
