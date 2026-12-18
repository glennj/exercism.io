# Handler Hierarchy

Welcome to Handler Hierarchy on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Inheritance

**Inheritance** lets one class start with everything another class has, and then add to it or change it.

### Extending a class

Write `extends` after the new class name:

```moonscript
class Animal
  new: (@name) =>

  speak: =>
    "#{@name} makes a sound"

  introduce: =>
    "I am #{@name}"

class Dog extends Animal
  speak: =>
    "#{@name} barks"

dog = Dog "Rex"
dog\speak!      -- "Rex barks"
dog\introduce!  -- "I am Rex"
```

`Animal` is the **parent** class, and `Dog` is its **child**, or **subclass**.
`Dog` inherits the constructor and the `introduce` method.
It defines its own `speak`, which **overrides** the parent's version.

You can extend a subclass too.
The new class inherits from its parent, its parent's parent, and so on.
A class that adds nothing is written with no body: `class Puppy extends Dog`.

### Calling the parent with `super`

Often a subclass wants to add to what the parent does, not replace it.
Inside a method, `super` refers to the parent's version of that same method:

```moonscript
class Animal
  speak: (word) =>
    "I say #{word}"

class Parrot extends Animal
  speak: (word) =>
    first = super word
    second = super word
    "#{first}. #{second}!"

Parrot!\speak "hello"  -- "I say hello. I say hello!"
```

Pass `super` the arguments you want the parent to receive.
To call it with no arguments, write `super!`.
A bare `super`, with no arguments and no `!`, does not call anything.
Arguments are not passed along automatically.

### `super` in a constructor

If a subclass has its own `new`, the parent's constructor does not run unless you call it:

```moonscript
class Animal
  new: (@name) =>

class Dog extends Animal
  new: (name, @trick) =>
    super name

dog = Dog "Rex", "sit"
dog.name   -- "Rex"
dog.trick  -- "sit"
```

### Calling a different parent method

`super\method_name` calls any method of the parent, even one the subclass has overridden:

```moonscript
class Greeter
  greet: =>
    "Hello"

class Shouter extends Greeter
  greet: =>
    "HELLO!"

  politely: =>
    super\greet!

shouter = Shouter!
shouter\greet!     -- "HELLO!"
shouter\politely!  -- "Hello"
```

### Shared values and instance fields

A `key: value` line in a class body creates a value shared by all instances.
A subclass inherits it, and can replace it with its own.
Assigning to `@key` in a method creates a field on just that instance, which hides the shared value:

```moonscript
class Vehicle
  wheels: 4

  add_wheel: =>
    @wheels += 1

class Bike extends Vehicle
  wheels: 2

Vehicle!.wheels  -- 4
Bike!.wheels     -- 2

trike = Bike!
trike\add_wheel!
trike.wheels     -- 3
Bike!.wheels     -- 2
```

`@wheels += 1` reads the shared `2`, adds one, and stores `3` on `trike` only.

### The `__inherited` hook

A class can run a function each time another class extends it.
Such a function is called a **hook**.

A key starting with `@` can hold a function, which makes it a **class method**.
Inside a class method, `self` is the class, so `@kinds` means the class's `kinds` property.

The hook is a class method named `__inherited`.
It receives the new subclass as an argument.
Every class stores its own name as a string in `__name`, so below, `child.__name` is `"Circle"` for the first subclass:

```moonscript
class Shape
  @kinds: {}

  @__inherited: (child) =>
    table.insert @kinds, child.__name

class Circle extends Shape
class Square extends Shape

Shape.kinds  -- {"Circle", "Square"}
```

The hook is inherited as well, so `class Oval extends Circle` also runs it, and adds `"Oval"` to `Shape.kinds`.
Because `Circle` has not defined its own `@kinds` table, `@kinds` still resolves to `Shape.kinds`.

## Instructions

You are writing the part of a server that deals with incoming requests.
Each request is a string, and different kinds of **handler** deal with different requests.
All handlers have a lot in common, so you will build a hierarchy of classes that share one base.

Your module returns a table holding four classes: `Handler`, `EchoHandler`, `PrefixHandler`, and `LoudHandler`.

## 1. Build the base handler

Define the class `Handler`.
Its constructor takes a name and stores it in the `name` field.
It has three methods:

- `can_handle(request)` returns `false`, because the base handler cannot handle anything.
- `handle(request)` returns `<name> ignored <request>`.
- `describe()` returns `Handler <name>`.

```moonscript
base = Handler "base"
base\can_handle "ping"  -- false
base\handle "ping"      -- "base ignored ping"
base\describe!          -- "Handler base"
```

## 2. Echo everything

Define `EchoHandler` as a subclass of `Handler`.

- `can_handle(request)` returns `true`.
- `handle(request)` returns `<name> echoes <request>`.

Everything else is inherited.

```moonscript
echo = EchoHandler "echo"
echo\handle "ping"  -- "echo echoes ping"
echo\describe!      -- "Handler echo"
```

## 3. Handle a prefix

Define `PrefixHandler` as a subclass of `Handler`.
Its constructor takes a name and a prefix, and stores the prefix in the `prefix` field.
Let the parent's constructor take care of the name.

- `can_handle(request)` returns `true` if the request starts with the prefix, and `false` otherwise.
- `handle(request)` returns `<name> accepts <request>` if it can handle the request.
  Otherwise, it does whatever the base handler does.

```moonscript
users = PrefixHandler "users", "/user"
users\handle "/user/42"  -- "users accepts /user/42"
users\handle "/home"     -- "users ignored /home"
```

## 4. Describe the prefix

Give `PrefixHandler` its own `describe` method, which adds ` (prefix: <prefix>)` to the end of the parent's description.

```moonscript
users = PrefixHandler "users", "/user"
users\describe!  -- "Handler users (prefix: /user)"
```

## 5. Echo loudly

Define `LoudHandler` as a subclass of `EchoHandler`.

- `handle(request)` does what `EchoHandler` does, but with the request in upper case.
- `quietly(request)` returns what `EchoHandler`'s `handle` would return, with the request unchanged.

```moonscript
loud = LoudHandler "loud"
loud\handle "ping"   -- "loud echoes PING"
loud\quietly "ping"  -- "loud echoes ping"
```

## 6. Set priorities

Each class has a `priority` value shared by its instances:

| Class | Priority |
| --- | --- |
| `Handler` | `1` |
| `EchoHandler` | `0` |
| `PrefixHandler` | `5` |
| `LoudHandler` | the same as `EchoHandler`, by inheriting it |

Add a `boost()` method that raises the priority of one handler by `10`, without affecting any other handler.
All four classes must have this method.

```moonscript
first = EchoHandler "first"
second = EchoHandler "second"

first\boost!
first.priority   -- 10
second.priority  -- 0
```

## 7. Keep a register

`Handler` keeps a list of the names of all its subclasses, in a class property called `registry`.

Whenever a class extends `Handler`, directly or through another subclass, its name is added to the list.

```moonscript
class HealthHandler extends LoudHandler

-- Handler.registry now includes "EchoHandler", "PrefixHandler",
-- "LoudHandler", and "HealthHandler"
```

## Source

### Created by

- @glennj