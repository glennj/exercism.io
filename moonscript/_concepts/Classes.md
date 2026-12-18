# About

Lua has no built-in classes, only tables and functions.
MoonScript adds a `class` syntax on top of them.
A class bundles a constructor and methods, and each **instance** created from it has its own fields.

## Declaring and instantiating

```moonscript
class Account
  new: (@owner, @balance = 0) =>

  deposit: (amount) =>
    @balance += amount

  describe: =>
    "#{@owner}: #{@balance}"

account = Account "Ada", 50
account\deposit 25
account\describe!  -- "Ada: 75"
```

Calling the class creates an instance, so you don't write `new` to do it.
`Account "Ada"` and `Account("Ada")` are the same, and `Account!` calls it with no arguments.

An instance is a table, so its fields can be read and written from anywhere with a dot.

## `=>`, `self`, and `@`

`->` defines a plain function.
`=>` defines a function with an extra first parameter named `self`.

| You write | It means |
| --- | --- |
| `@balance` | `self.balance` |
| `@\describe!` | `self\describe!` |
| `@` | `self` |

The call `account\deposit 25` passes `account` as `self`.
It is the same as `account.deposit account, 25`.

If you use a dot by mistake (`account.deposit 25`), then `self` is `25`, and reading `self.balance` fails with `attempt to index a number value`.

## Constructors

The method named `new` runs when an instance is created.
Its return value is ignored.

A parameter written `@name` is assigned to that field before the body runs, and it can have a default.
When that is all the constructor needs to do, the body can be empty:

```moonscript
class Point
  new: (@x = 0, @y = 0) =>

origin = Point!
origin.x  -- 0
```

Parameter destructuring can assign fields too:

```moonscript
class Point
  new: ({x: @x, y: @y}) =>

point = Point {x: 3, y: 4}
point.y  -- 4
```

## Fields shared through the class

You can also put plain values in the class body, written `name: value`.
There is only one copy, shared by all instances, and each instance can read it just as it can find methods:

```moonscript
class Bicycle
  wheels: 2

Bicycle!.wheels  -- 2
```

Assigning `@wheels` in a method gives that one instance its own field and leaves the others alone:

```moonscript
class Bicycle
  wheels: 2

  add_stabiliser: =>
    @wheels = 3

a = Bicycle!
b = Bicycle!
a\add_stabiliser!
a.wheels  -- 3
b.wheels  -- 2
```

Be careful with tables.
Changing the _contents_ of a shared table changes it for everyone:

```moonscript
class Basket
  items: {}  -- one table for all baskets

  add: (item) =>
    table.insert @items, item

a = Basket!
b = Basket!
a\add "apple"
#b.items  -- 1
```

Create per-instance tables in the constructor instead:

```moonscript
class Basket
  new: =>
    @items = {}

  add: (item) =>
    table.insert @items, item

a = Basket!
b = Basket!
a\add "apple"
#b.items  -- 0
```

## Class properties and `@@`

A key written `@name:` is stored on the class itself, and instances don't see it.
Read it from outside as `ClassName.name`.
Inside a method, `@@` means "this instance's class", so `@@name` reaches the same property.
(`@@` is short for `self.__class`, a field MoonScript adds so an instance can find its class.)

```moonscript
class Robot
  @built: 0

  new: =>
    @@built += 1
    @serial = @@built

  fleet_size: =>
    @@built

first = Robot!
Robot!
first.serial       -- 1
first\fleet_size!  -- 2
Robot.built        -- 2
```

Instances do not see class properties directly: `first.built` is `nil`.

## Private, class-scoped state

A plain assignment in the class body creates a local variable that only code inside the class can see.
As with any assignment, if a variable with that name already exists above the class, this changes that variable instead, so pick a new name.

```moonscript
class Token
  issued = 0

  next_code = ->
    issued += 1
    "T#{issued}"

  new: =>
    @code = next_code!

Token!.code      -- "T1"
Token!.code      -- "T2"
Token.issued     -- nil
Token.next_code  -- nil
```

Such locals are shared by all instances.
To keep private data for each instance, use a table with the instance as the key.
Any value except `nil` can be a table key, including another table:

```moonscript
class Safe
  secrets = {}

  store: (secret) =>
    secrets[@] = secret

  matches: (guess) =>
    secrets[@] == guess

safe = Safe!
safe\store "1234"
safe\matches "1234"  -- true
safe.secrets         -- nil
```

By convention, define these locals at the top of the class body, where readers will see them first.

## Bound methods

`instance\method`, with no arguments and no `!`, creates a function that calls the method on that instance.
This is useful when you pass a method to another function that will call it later:

```moonscript
class Light
  new: =>
    @lit = false

  toggle: =>
    @lit = not @lit

press = (button) -> button!

light = Light!
press light\toggle
light.lit  -- true
```

Passing `light.toggle` instead would hand over the function without the instance, so `self` would be `nil` when it runs, and you would get an `attempt to index a nil value` error.

Inside a method, `@\toggle` gives a bound method for the current instance.

## Classes as module values

A file often defines one class and returns it:

```moonscript
class Greeter
  greet: (name) => "Hello, #{name}!"
```

A class declaration at the end of a file is the file's return value.
So another file that loads it with `require "greeter"` (Lua's function for loading a module) receives the class.
