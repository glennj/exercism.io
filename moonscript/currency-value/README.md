# Currency Value

Welcome to Currency Value on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Class Metamethods

A **metamethod** is a method with a special name that starts with two underscores.
Lua calls it for you when an object is used with an operator or a built-in function.
You define metamethods in a `class` body just like ordinary methods.
They let your own objects work with `print`, `==`, `+`, `<`, and even `()`.

### Converting to a string with `__tostring`

`tostring` converts any value to a string.
`tostring`, `print`, and string interpolation all call `__tostring`:

```moonscript
class Point
  new: (@x, @y) =>

  __tostring: =>
    "(#{@x}, #{@y})"

point = Point 3, 4
tostring point  -- "(3, 4)"
print point     -- prints (3, 4)
"at #{point}"   -- "at (3, 4)"
```

Without it, an object prints as something like `table: 0x5581a3c0`, which is Lua's default text for a table.

### Arithmetic

Each arithmetic operator has a metamethod:

| Operator | Metamethod |
| --- | --- |
| `a + b` | `__add` |
| `a - b` | `__sub` |
| `a * b` | `__mul` |
| `a / b` | `__div` |
| `-a` | `__unm` |

With `=>`, `self` is the left operand, and the parameter is the right operand.
This assumes the left operand is one of your objects.
Return a **new** object rather than changing `self`, so `a + b` leaves both `a` and `b` unchanged:

```moonscript
class Point
  new: (@x, @y) =>

  __add: (other) =>
    Point @x + other.x, @y + other.y

  __unm: =>
    Point -@x, -@y

a = Point 1, 2
b = Point 10, 20
sum = a + b
sum.x  -- 11
a.x    -- 1
(-a).y -- -2
```

The parentheses make `.y` apply to the negated point.

### Comparison

Three metamethods control comparison:

| Operator | Metamethod |
| --- | --- |
| `a == b` and `a ~= b` | `__eq` |
| `a < b` and `a > b` | `__lt` |
| `a <= b` and `a >= b` | `__le` |

You never write `__gt` or `__ge`.
Lua turns `a > b` into `b < a`, and `a >= b` into `b <= a`.
You do still write `__lt` and `__le` yourself.
`__le` is not worked out from `__lt`, so a class that supports `<=` needs both.

```moonscript
class Version
  new: (@major, @minor) =>

  __eq: (other) =>
    @major == other.major and @minor == other.minor

  __lt: (other) =>
    @major < other.major or (@major == other.major and @minor < other.minor)

  __le: (other) =>
    @ == other or @ < other

Version(1, 2) == Version(1, 2)  -- true
Version(1, 2) < Version(1, 10)  -- true
Version(2, 0) >= Version(1, 9)  -- true
```

Inside `__le`, `@` is `self`, so `@ == other` calls `__eq` and `@ < other` calls `__lt`.

Without `__eq`, two different objects are never equal, even if all their fields match.
`__eq` is only used when both sides are tables, so `Version(1, 2) == 5` is just `false`.

### Calling an object with `__call`

If a class has a `__call` method, you can call its instances like functions.
The arguments you pass arrive after `self`:

```moonscript
class Multiplier
  new: (@factor) =>

  __call: (value) =>
    value * @factor

triple = Multiplier 3
triple 14  -- 42
```

`triple 14` calls the object itself, so there is no `\` and no method name.

## Instructions

A small shop sells goods in several countries, and needs a way to work with prices in different currencies.
You will write a `Money` class for amounts of money.
A `Money` value is **immutable**: no operation changes an existing value, each one gives a new `Money` back.

Amounts are whole numbers of the currency's unit, so `Money(5, "USD")` is five US dollars.

Your module returns the `Money` class.

## 1. Create and show amounts

The constructor takes an amount and a currency code, and stores them in the fields `amount` and `currency`.

Make `tostring` work for `Money` values.
It gives the amount, a space, and the currency code.

```moonscript
price = Money 15, "USD"
price.amount    -- 15
price.currency  -- "USD"
tostring price  -- "15 USD"
"Total: #{price}"  -- "Total: 15 USD"
```

## 2. Compare amounts for equality

Two `Money` values are equal when they have the same amount and the same currency.

```moonscript
Money(5, "USD") == Money(5, "USD")  -- true
Money(5, "USD") == Money(5, "EUR")  -- false
Money(5, "USD") ~= Money(7, "USD")  -- true
```

## 3. Add, subtract, and negate

Implement `+`, `-`, and unary `-`.
The result is a new `Money`, in the same currency.

If the two operands have different currencies, raise an error with the message `currency mismatch`, like this: `error "currency mismatch"`.

```moonscript
Money(5, "USD") + Money(3, "USD")  -- 8 USD
Money(5, "USD") - Money(8, "USD")  -- -3 USD
-Money(5, "USD")                   -- -5 USD
Money(5, "USD") + Money(3, "EUR")  -- raises the error "currency mismatch"
```

## 4. Scale an amount

Implement `*`, so that a `Money` value on the left can be multiplied by a whole number on the right.
The result is a new `Money` in the same currency.

```moonscript
Money(5, "USD") * 3  -- 15 USD
```

## 5. Order amounts

Implement `<` and `<=`, which also make `>` and `>=` work.
Comparing amounts in different currencies raises the same `currency mismatch` error.

A list of `Money` values in one currency should also be sortable with `table.sort`.

```moonscript
Money(5, "USD") < Money(8, "USD")   -- true
Money(8, "USD") >= Money(8, "USD")  -- true
Money(5, "USD") < Money(8, "EUR")   -- raises the error "currency mismatch"
```

## 6. Convert to another currency

Make a `Money` value callable.
Called with an exchange rate and a currency code, it returns a new `Money` in that currency, with the amount multiplied by the rate.
The result is rounded to the nearest whole unit, and halves round up.

```moonscript
dollars = Money 10, "USD"
euros = dollars 0.9, "EUR"
tostring euros  -- "9 EUR"

tostring dollars 0.25, "GBP"  -- "3 GBP"
```

## Source

### Created by

- @glennj