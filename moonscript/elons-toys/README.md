# Elon's Toys

Welcome to Elon's Toys on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Classes

A **class** is a blueprint for making objects that share the same behaviour but each have their own data.
Each object made from a class is called an **instance**.

### Defining a class

Write `class`, a name, and an indented body:

```moonscript
class Lamp
  new: (colour) =>
    @colour = colour
    @lit = false

  toggle: =>
    @lit = not @lit

  describe: =>
    state = if @lit then "on" else "off"
    "#{@colour} lamp is #{state}"
```

Here `new` sets up each new lamp, `=>` marks a method, and `@colour` means "this lamp's colour".
Each is explained below.

Class names are written in `PascalCase` by convention.

### Creating instances

Call the class as if it were a function.
You don't write `new` when creating an instance:

```moonscript
class Lamp
  new: (colour) =>
    @colour = colour

desk = Lamp "green"
hall = Lamp("white")

desk.colour  -- "green"
hall.colour  -- "white"
```

If a constructor takes no arguments, create an instance with `!` (or `()`), as in `Counter!`.

### The constructor and `@`

The method named `new` is the **constructor**.
It runs each time an instance is created.

Write methods with a fat arrow, `=>`, so they can reach the instance.
It gives the function a hidden first parameter called `self`.
`self` is the instance the method was called on.
`@name` is short for `self.name`, so use it to read and write the instance's own fields.

Assigning constructor arguments to fields is so common that there is a shortcut.
Put `@` in front of a parameter name, and the argument is stored in that field automatically:

```moonscript
class Lamp
  new: (@colour, @watts = 40) =>
    @lit = false

lamp = Lamp "red"
lamp.colour  -- "red"
lamp.watts   -- 40
lamp.lit     -- false
```

### Methods

A function that belongs to a class is a **method**.
Call it on an instance with a backslash, `\`, which passes the instance in as `self`:

```moonscript
class Counter
  new: =>
    @count = 0

  add: (amount = 1) =>
    @count += amount

  report: =>
    "count: #{@count}"

  add_and_report: =>
    @\add!
    @\report!

counter = Counter!
counter\add!
counter\add 5
counter\report!          -- "count: 6"
counter\add_and_report!  -- "count: 7"
```

Fields are read with a dot (`counter.count`), and methods are called with a backslash (`counter\report!`).
Inside a method, call another method on the same instance with `@\`, as `add_and_report` does.

If you write `counter.add 5` by mistake, `5` is passed as `self` and you get an `attempt to index a number value` error.

### Destructuring in the constructor

A constructor can take a table of options and destructure it straight into fields.
In the pattern, `width: @width` means "take the `width` key from the table and store it in this instance's `width` field":

```moonscript
class Window
  new: (@title, {width: @width, height: @height} = {}) =>
    @width or= 80
    @height or= 24

window = Window "log", {width: 120}
window.width   -- 120
window.height  -- 24
```

The `= {}` default lets the caller leave the options out entirely.
For example, `Window "log"` creates a window with both default sizes.

### Class properties and `@@`

Some data belongs to the class as a whole, not to any one instance.
Inside the class body, `@name: value` creates a **class property**.
Inside a method, `@@` refers to the class:

```moonscript
class Ticket
  @issued: 0

  new: =>
    @@issued += 1
    @number = @@issued

first = Ticket!
second = Ticket!

first.number   -- 1
second.number  -- 2
Ticket.issued  -- 2
```

Read it as `Ticket.issued` outside the class and `@@issued` inside a method.
Plain `@issued` would look on the instance, not the class.

### Private state

A variable assigned with `=` in the class body is local to the class.
The methods can use it, but code outside the class cannot.
As with any assignment, if a variable with that name already exists above the class, this changes that variable instead, so pick a new name.

```moonscript
class Diary
  entries = {}  -- private

  write: (text) =>
    entries[@] = text

  read: =>
    entries[@]

diary = Diary!
diary\write "Dear diary"
diary\read!    -- "Dear diary"
diary.entries  -- nil
```

There is only one `entries` table, shared by all instances.
Any value except `nil` can be a table key, including another table.
So using the instance itself (`@`) as the key gives each instance its own entry.

The three kinds of line in a class body look similar:

| You write | Belongs to | Visible outside the class |
| --- | --- | --- |
| `name: value` | shared by all instances | yes, as `instance.name` |
| `@name: value` | the class | yes, as `ClassName.name` |
| `name = value` | private to the class body | no |

### Bound methods

Writing `instance\method` without arguments or `!` does not call the method.
It produces a **bound method**: an ordinary function that remembers the instance, which you can store or pass around:

```moonscript
class Counter
  new: =>
    @count = 0

  add: =>
    @count += 1

counter = Counter!
click = counter\add

click!
click!
counter.count  -- 2
```

## Instructions

Elon has a collection of remote-controlled cars, and you are going to model them in code.
Every car starts with a full battery, drives a fixed distance each time you press the button, and drains a little power as it goes.

Your module returns one class, `RemoteControlCar`.

## 1. Build a car

Define the class `RemoteControlCar`.
Its constructor takes the car's name.
A new car has:

- `name`: the name given to the constructor.
- `battery`: `100`, the percentage of power left.
- `distance`: `0`, the number of metres driven.

```moonscript
car = RemoteControlCar "Zippy"
car.name      -- "Zippy"
car.battery   -- 100
car.distance  -- 0
```

## 2. Drive the car

Add a `drive` method.
Each call moves the car `20` metres and uses `1` percent of the battery.

If the battery has less power left than one drive uses, the car does not move and the battery does not change.

```moonscript
car = RemoteControlCar "Zippy"
car\drive!
car\drive!
car.distance  -- 40
car.battery   -- 98
```

## 3. Read the displays

Add a `display_distance` method that returns `Driven <distance> metres`.

Add a `display_battery` method that returns `Battery at <battery>%`, or `Battery empty` when the battery is at `0`.

```moonscript
car = RemoteControlCar "Zippy"
car\drive!
car\display_distance!  -- "Driven 20 metres"
car\display_battery!   -- "Battery at 99%"
```

## 4. Customize a car

Let the constructor take an optional second argument: a table with the keys `speed` and `drain`.

- `speed` is the number of metres the car moves each time it drives.
  Store it in the `speed` field.
  The default is `20`.
- `drain` is the percentage of battery each drive uses.
  Store it in the `drain` field.
  The default is `1`.

Either key, or the whole table, may be left out.
Update `drive` to use these fields.

```moonscript
racer = RemoteControlCar "Bolt", {speed: 50, drain: 4}
racer\drive!
racer.distance  -- 50
racer.battery   -- 96

RemoteControlCar("Plain").speed  -- 20
```

## 5. Count the cars

Keep track of how many cars have been built, in a class property called `cars_built` that starts at `0`.

Give each car a `serial` field: the first car built has serial `1`, the second has serial `2`, and so on.

Add an `is_newest` method that returns `true` if no car has been built after this one, and `false` otherwise.

```moonscript
-- assuming no cars have been built yet
first = RemoteControlCar "First"
second = RemoteControlCar "Second"

RemoteControlCar.cars_built  -- 2
first.serial                 -- 1
first\is_newest!             -- false
second\is_newest!            -- true
```

## 6. Protect the car with a PIN

Add a `set_pin` method that stores a PIN for the car, and an `unlock` method that takes a guess and returns `true` if it matches the car's PIN.
`unlock` returns `false` if the guess is wrong, or if no PIN has been set.

The PIN must be private: it must not be stored in any field of the car or of the class.

```moonscript
car = RemoteControlCar "Zippy"
car\unlock "1234"   -- false
car\set_pin "1234"
car\unlock "0000"   -- false
car\unlock "1234"   -- true
```

## 7. Hand out a remote button

Add a `button` method that returns a function.
Calling that function, with no arguments, drives the car the method was called on.

```moonscript
car = RemoteControlCar "Zippy"
press = car\button!

press!
press!
car.distance  -- 40
```

## Source

### Created by

- @glennj