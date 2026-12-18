# Trait Composer

Welcome to Trait Composer on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Moon Utilities

MoonScript comes with a small library of helpers, the `moon` module, that is not part of Lua.
It helps you look inside classes, build tables with default values, and share methods between classes and objects.
Load it with `require`:

```moonscript
moon = require "moon"
```

You can also import single functions, as in `import p, fold from require "moon"`.
The examples below use the `moon.` form, to show where each function comes from.

### What kind of value is this?

Lua's `type` says `"table"` for every class and every instance.
`moon.type(value)` is more precise:

| `moon.type(value)` for | gives |
| --- | --- |
| a class | the string `"class"` |
| an instance of a class | the class itself, not a string |
| anything else | the same as Lua's `type` |

```moonscript
moon = require "moon"

class Animal
  new: (@name) =>

class Dog extends Animal

pet = Dog "Rex"

moon.type(pet) == Dog   -- true
moon.type(pet).__name   -- "Dog"
moon.type(Dog)          -- "class"
moon.type(42)           -- "number"
moon.type {}            -- "table"
```

`moon.is_instance_of(value, class)` asks whether `value` was made by `class`, or by a subclass of it:

```moonscript
moon = require "moon"

class Animal
  new: (@name) =>

class Dog extends Animal

pet = Dog "Rex"

moon.is_instance_of pet, Dog     -- true
moon.is_instance_of pet, Animal  -- true
moon.is_instance_of Animal("Tom"), Dog  -- false
```

It stops the program with an error if the first argument is not an instance, for example a number or a plain table.
`moon.is_instance(value)` tells you whether it is, so you can check before you ask:

```moonscript
moon = require "moon"

class Animal

moon.is_instance Animal!  -- true
moon.is_instance 42       -- false
moon.is_instance Animal   -- false, a class is not an instance
```

### Looking at a table

`moon.p(value)` prints a table, including the tables inside it, which `print` cannot do.
Instances show the name of their class:

```moonscript
moon = require "moon"

moon.p {10, 20, nested: {1}}
-- {
--     [1] = 10
--     [2] = 20
--     [nested] = {
--         [1] = 1
--     }
-- }
```

### Combining a list: `fold`

`moon.fold(list, fn)` combines the items of a list into one value.
It calls `fn` with the first two items, then with that result and the third item, and so on:

```moonscript
moon = require "moon"

moon.fold {1, 2, 3, 4}, (total, n) -> total + n  -- 10
moon.fold {"a", "b", "c"}, (text, s) -> text .. s  -- "abc"
moon.fold {7}, (a, b) -> a + b                  -- 7, because there is nothing to combine
moon.fold {}, (a, b) -> a + b                   -- nil
```

### Copying a table

`moon.copy(table)` makes a new table with the same keys and values.
It is shallow: tables inside are shared, not copied.

```moonscript
moon = require "moon"

original = {1, 2, inner: {x: 1}}
duplicate = moon.copy original

duplicate[1] = 99
original[1]  -- 1
duplicate.inner == original.inner  -- true
```

### Tables with default values: `defaultbl`

`moon.defaultbl(fn)` makes a table where reading a missing key calls `fn(table, key)`, and stores the result.
It is ideal for collecting items in groups, because every group starts out empty:

```moonscript
moon = require "moon"

groups = moon.defaultbl (tbl, key) -> {}

table.insert groups.fruit, "apple"
table.insert groups.fruit, "pear"
table.insert groups.nut, "walnut"

#groups.fruit  -- 2
#groups.nut    -- 1
```

You can also give it an existing table first: `moon.defaultbl(tbl, fn)`.
Behind the scenes, `defaultbl` uses Lua's `__index` metamethod: a function that Lua calls when a key is missing.

### Sharing methods

A class normally gets methods from one parent.
These helpers add methods to an object from somewhere else.

`moon.mixin(self, class, ...)` copies the methods of `class` to `self`, and then runs the constructor of `class` on `self`, passing it the extra arguments.
It is used inside a constructor, where `@` is the new object:

```moonscript
moon = require "moon"

class Walker
  new: (@speed = 1) =>

  walk: =>
    "#{@name} walks at #{@speed}"

class Robot
  new: (@name) =>
    moon.mixin @, Walker, 7

Robot("R2")\walk!  -- "R2 walks at 7"
```

The copied `walk` method runs on the robot, so `@name` is the robot's name.

`moon.mixin_object(self, object, names)` gives `self` the methods listed in `names`, and each one calls the method of `object`.
The `=>` and `\` forms work on any table, not only on instances of classes:

```moonscript
moon = require "moon"

engine = {
  power: 100
  start: => "engine with power #{@power} started"
}

car = {}
moon.mixin_object car, engine, {"start"}

car\start!  -- "engine with power 100 started"
```

Inside `start`, `@` is `engine`, not `car`.

`moon.mixin_table(self, source, names)` copies the listed keys of `source` into `self`.
Leave out `names` to copy all the keys.

```moonscript
moon = require "moon"

settings = {}
moon.mixin_table settings, {color: "red", size: 3, shape: "round"}, {"color", "size"}

settings.color  -- "red"
settings.shape  -- nil
```

### Methods without `\`: `bind_methods`

`moon.bind_methods(object)` returns a table whose functions already know their object, so you can call them with a dot, and pass them around.
It is like `object\method`, but for every method of the object at once:

```moonscript
moon = require "moon"

class Greeter
  new: (@greeting) =>

  greet: (name) =>
    "#{@greeting}, #{name}"

bound = moon.bind_methods Greeter "Hello"
bound.greet "Ann"  -- "Hello, Ann"
```

## Instructions

You are working on the creature system of a small game.
Creatures are made from classes, and they get extra abilities from small classes called **traits**.
You use the `moon` module to look at them, to group them, and to share abilities.

Your module returns a table with the functions `kind_of`, `is_kind_of`, `new_groups`, `add_to_group`, `merge_settings`, `attach_log`, and `callbacks_of`.
It also has the classes `Swimmer`, `Flyer`, and `Duck`.
The examples below call the functions as `Traits.kind_of` and so on.
The traits `Swimmer` and `Flyer` are already written for you in the stub.

## 1. Name the kind

Implement `kind_of(value)`, which says what kind of value it is:

- for an instance of a class, the name of its class, as a string.
- for a class, the string `"class"`.
- for anything else, the name that Lua's `type` gives, such as `"number"`, `"string"`, or `"table"`.

```moonscript
class Cat
class Kitten extends Cat

Traits.kind_of Kitten!  -- "Kitten"
Traits.kind_of Cat      -- "class"
Traits.kind_of 42       -- "number"
Traits.kind_of {}       -- "table"
```

## 2. Check the kind

Implement `is_kind_of(value, cls)`, which is `true` when `value` is an instance of `cls` or of a subclass of `cls`, and a false value (`false` or `nil`) in every other case.
A value that is not an instance of any class, such as a number, a plain table, or a class, gives a false value.

```moonscript
Traits.is_kind_of Kitten!, Cat  -- true
Traits.is_kind_of Cat!, Kitten  -- false
Traits.is_kind_of 42, Cat       -- false value
Traits.is_kind_of Cat, Cat      -- false value
```

## 3. Group the creatures

Implement `new_groups`, which returns a new table of groups.
Each group is a list, and a group that does not exist yet starts as an empty list.

Implement `add_to_group(groups, item)`, which adds `item` to the end of the group named by `kind_of item`, and returns `groups`.

```moonscript
class Cat

groups = Traits.new_groups!
Traits.add_to_group groups, Cat!
Traits.add_to_group groups, Cat!
Traits.add_to_group groups, 7

#groups.Cat    -- 2
#groups.number -- 1
#groups.Dog    -- 0
```

## 4. Merge the settings

The game reads its settings from several layers, such as the defaults, the player's file, and the command line.
Each layer is a table.

Implement `merge_settings(layers)`, which takes a list of layers and returns one new table with all of their keys.
When a key is in more than one layer, the value from the later layer wins.
None of the layers may change, and the result is always a new table, also when there is only one layer.
An empty list gives an empty table.

```moonscript
Traits.merge_settings {{volume: 5, theme: "light"}, {theme: "dark"}}
-- {volume: 5, theme: "dark"}
```

## 5. Compose a duck

A duck can both swim and fly, but a class can only extend one parent.
Instead, the `Duck` class takes the abilities from the traits `Swimmer` and `Flyer`.

Complete the constructor of `Duck`, which takes a `name` and an optional `depth`.
A duck can `swim`, with the given depth, and `fly`, with the default altitude of the trait.
A duck is not a `Swimmer` and not a `Flyer`.

```moonscript
duck = Traits.Duck "Donald", 3
duck\swim!  -- "Donald swims at depth 3"
duck\fly!   -- "Donald flies at altitude 10"
```

## 6. Share a logger

Several objects need to write to the same logger.
A logger is any table with a `log` method, and it keeps its own list of messages.

Implement `attach_log(target, logger)`, which gives `target` a `log` method that calls the `log` method of `logger`, and returns `target`.
The messages go to the logger, so many targets can share one logger.
The target does not get anything else from the logger.

```moonscript
logger = {
  entries: {}
  log: (message) =>
    @entries[#@entries + 1] = message
}

player = Traits.attach_log {}, logger
player\log "joined"
logger.entries  -- {"joined"}
```

## 7. Hand out callbacks

A button in the user interface calls a plain function when it is clicked, and it has no object to call it on.

Implement `callbacks_of(object)`, which returns a table with the methods of `object`, and each one can be called with a dot instead of a backslash.

```moonscript
class Counter
  new: =>
    @count = 0

  increment: =>
    @count += 1

counter = Counter!
click = Traits.callbacks_of(counter).increment
click!
click!
counter.count  -- 2
```

## Source

### Created by

- @glennj