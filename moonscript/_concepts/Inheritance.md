# About

A class declared with `extends` is a **subclass** of another class, its **parent**.
It inherits the parent's constructor, methods, and class properties, and may override any of them.

## Method lookup

When you call a method, MoonScript first looks for it in the instance's class.
If it isn't there, it looks in the parent, then the parent's parent, and so on:

```moonscript
class A
  label: => "A"
  hello: => "hello from #{@label!}"

class B extends A
  label: => "B"

class C extends B

A!\hello!  -- "hello from A"
C!\hello!  -- "hello from B"
```

Notice that `hello` is defined in `A`, but `@label!` finds the version belonging to the actual instance.
This lets a parent describe the overall steps while subclasses fill in the details.

Every class created with `extends` records its parent as `__parent`, so `B.__parent == A`.

## Forms of `super`

| You write | It does |
| --- | --- |
| `super x, y` or `super(x, y)` | calls the parent's version of the current method with `x` and `y` |
| `super!` | calls it with no arguments |
| `super ...` | in a method with a `...` parameter, passes those arguments on to the parent |
| `super\other x` | calls the parent's `other` method on this instance |
| `super.prop` | reads `prop` from the parent |

`super!` does **not** forward the current method's arguments.
A bare `super`, with no arguments and no `!`, does not call anything.

This example uses `super ...` to forward every argument, and `super.prefix` to read the parent's value:

```moonscript
class Logger
  prefix: "log"

  format: (...) =>
    table.concat {...}, " "

class TimedLogger extends Logger
  prefix: "timed"

  format: (...) =>
    "[#{super.prefix}/#{@prefix}] " .. super ...

TimedLogger!\format "disk", "full"  -- "[log/timed] disk full"
```

## Constructors

A subclass without a `new` method uses its parent's constructor.
A subclass with its own `new` replaces the parent's constructor, so call `super` to run the parent's setup:

```moonscript
class Account
  new: (@owner) =>
    @balance = 0

class Savings extends Account
  new: (owner, @rate = 2) =>
    super owner

savings = Savings "Ada"
savings.balance  -- 0
savings.rate     -- 2
```

If you forget `super`, the fields set by the parent's constructor are simply missing.

## Shared fields and class properties

A subclass inherits both kinds of class data:

```moonscript
class Base
  colour: "grey"       -- shared by instances
  @created: 0          -- belongs to the class

class Child extends Base

Child!.colour  -- "grey"
Child.created  -- 0
```

A subclass sees the parent's value of a class property.
Once you assign to that property on the subclass, it has its own value.
A table is not copied, so adding to it through a subclass changes the parent's table too.

## `__inherited`

A class method is a function stored on the class with an `@` key, and inside it, `self` is the class.
If a class has a class method named `__inherited`, MoonScript calls it each time the class is extended, passing the new subclass.
It runs after the subclass body has been set up, so the subclass's properties are available.
Every class also stores its name as a string in `__name`.

The example below files each subclass under its `word`:

```moonscript
class Command
  @all: {}

  @__inherited: (child) =>
    @all[child.word] = child

class Start extends Command
  @word: "start"
  run: => "starting"

class Stop extends Command
  @word: "stop"
  run: => "stopping"

command_class = Command.all["stop"]
command = command_class!
command\run!  -- "stopping"
```

This is a common way to build a registry, where defining a new subclass is enough to make it available.

The hook is inherited, so extending `Start` calls it too.
A subclass of `Start` without its own `@word` inherits `"start"`, and so replaces `Start` in the registry.

## Anonymous classes

`class` is an expression, and the name is optional.
Without a name, the class takes the name of the variable it is assigned to:

```moonscript
class Animal
  speak: => "..."

Cat = class extends Animal
  speak: => "meow"

Cat!\speak!  -- "meow"
Cat.__name   -- "Cat"
```

Anonymous classes need MoonScript 0.8.0, which is the version that this track and Exercism's test runner use.

## When not to inherit

Inheritance fits when the subclass really is a more specific kind of the parent.
If you only want to reuse some behaviour, it is usually simpler to store another object in a field and call its methods.
