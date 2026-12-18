# About

Lua looks for a table's **metamethods** when the table is used with an operator, `tostring`, or a call.
In a MoonScript `class`, define a method with a metamethod's name, such as `__add`, and it works for every instance.

## Common metamethods

| Name | Used for |
| --- | --- |
| `__tostring` | `tostring x`, `print x`, `"#{x}"` |
| `__add`, `__sub`, `__mul`, `__div` | `+`, `-`, `*`, `/` |
| `__mod`, `__pow`, `__idiv` | `%`, `^`, `//` |
| `__unm` | unary `-x` |
| `__eq` | `==` and `~=` |
| `__lt`, `__le` | `<`, `<=`, and the flipped `>`, `>=` |
| `__call` | `x(...)` |
| `__len` | `#x` |
| `__concat` | `x .. y` |

There are more, such as `__index` and `__newindex`, which are covered later, in the `metatables` concept.
`__index` is also used by MoonScript to implement classes, so don't define it in a class body.

## Which operand is `self`?

For binary operators, Lua uses the metamethod of the left operand if it has one, and otherwise the metamethod of the right operand.
With `=>`, the first argument is `self`.
It is the left operand in the expression, which is not necessarily one of your objects.
`type(a)` returns the kind of a value as a string, such as `"number"`:

```moonscript
class Money
  new: (@amount) =>

  __mul: (a, b) ->
    if type(a) == "number"
      Money a * b.amount
    else
      Money a.amount * b

five = Money 5
(five * 3).amount  -- 15
(3 * five).amount  -- 15
```

For `3 * five`, the first argument is `3`, so a method written with `=>` would try to read `3.amount`, and fail with `attempt to index a number value`.
A function written with `->` has no `self`.
It takes the two operands as `a` and `b`, and doesn't assume which is which.

## Equality and ordering

`__eq` is only called when both operands are tables and are not the same table.
Two instances of a class with no `__eq` are never equal, even with identical fields.

Using an object as a table key does not call `__eq`.
Keys are matched by identity, so the lookup below finds nothing, even when `point_a == point_b`:

```moonscript
class Point
  new: (@x, @y) =>
  __eq: (other) => @x == other.x and @y == other.y

point_a = Point 1, 1
point_b = Point 1, 1
point_a == point_b  -- true

lookup = {[point_a]: true}
lookup[point_b]  -- nil
```

`a > b` is evaluated as `b < a`, and `a >= b` as `b <= a`.
You never write `__gt` or `__ge`.
Lua does not work out `<=` from `__lt`, so `a <= b` raises an error unless you define `__le`.

Once `__lt` is defined, `table.sort` can order a list of the objects without a comparison function.

## Errors in metamethods

A metamethod is an ordinary method, so it can stop with an error.
`error message` stops the program with a message, and `pcall` runs a function and returns `false` plus the message if it fails (see the `error-handling` concept).
Raising an error is a good way to reject operations that make no sense, such as adding two amounts in different currencies:

```moonscript
class Money
  new: (@amount, @currency) =>

  __add: (other) =>
    if @currency != other.currency
      error "cannot add #{@currency} to #{other.currency}"
    Money @amount + other.amount, @currency

total = Money(5, "USD") + Money(2, "USD")
total.amount  -- 7

ok, message = pcall -> Money(5, "USD") + Money(2, "EUR")
ok  -- false
```

## Subclasses do not inherit metamethods

This section assumes you have read the `inheritance` concept.

MoonScript's `extends` passes methods on to the subclass, but not metamethods.
Lua looks for a metamethod directly in an object's own class, not in its parents.
So a subclass starts with none of them:

```moonscript
class Animal
  new: (@name) =>
  __tostring: => "animal #{@name}"

class Dog extends Animal

tostring Animal "Tom"  -- "animal Tom"
tostring Dog "Rex"     -- "table: 0x..."
```

Define the metamethod again in the subclass.
`super` works inside metamethods, so the subclass can reuse the parent's version:

```moonscript
class Animal
  new: (@name) =>
  __tostring: => "animal #{@name}"

class Dog extends Animal
  __tostring: => "dog and " .. super!

tostring Dog "Rex"  -- "dog and animal Rex"
```

## Callable objects

A callable object is useful when you need a function that remembers some data between calls, and you also want to inspect and change that data:

```moonscript
class Counter
  new: =>
    @count = 0

  __call: =>
    @count += 1
    @count

next_number = Counter!
next_number!  -- 1
next_number!  -- 2
next_number.count  -- 2
```

Note that `next_number.count` reads the field and `next_number!` calls the object.
