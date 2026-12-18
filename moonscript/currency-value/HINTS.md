# Hints

## General

- A metamethod is defined in the class body like any other method, using `=>`.
- A metamethod returns its result, and should not change `self`.
- Review the [Lua manual section on metamethods][metamethods].

## 1. Create and show amounts

- Parameters of a constructor can be written with an `@` in front, to store them in fields.
- The metamethod that converts an object to a string is named `__tostring`.

## 2. Compare amounts for equality

- The metamethod for `==` is `__eq`.
- It receives the other value as its parameter.
- There is no separate metamethod for `~=`.

## 3. Add, subtract, and negate

- The names are `__add`, `__sub`, and `__unm`.
- Each one returns a new `Money`, created from the `Money` class.
- `error "some message"` stops with an error.
- The same currency check is needed in several places, so consider a local function defined in the class body.
- Unary minus is called with only `self`.

## 4. Scale an amount

- The name is `__mul`.
- The parameter is the number on the right.

## 5. Order amounts

- The names are `__lt` and `__le`.
- You do not need to write anything for `>` or `>=`.
- Remember the currency check.
- `table.sort` uses `<` to order the list.

## 6. Convert to another currency

- The metamethod that lets you call an object is `__call`.
- The arguments of the call follow `self`.
- Adding `0.5` and rounding down gives the nearest whole number, with halves rounding up.
- The function `math.floor` rounds down.

[metamethods]: https://www.lua.org/manual/5.5/manual.html#2.4