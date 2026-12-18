# Hints

## General

- Methods are defined with `=>`, and `@field` reads or writes a field of the current car.
- Call a method with a backslash, as in `car\drive!`.
- Review the [MoonScript classes reference][classes-ref].

## 1. Build a car

- The constructor is the method named `new`.
- A parameter written with `@` in front is stored in a field automatically.
- Set the other fields in the constructor body.

## 2. Drive the car

- Check the battery before changing anything.
- The `+=` and `-=` operators update a field in place.

## 3. Read the displays

- Double-quoted strings can include a field with `#{}`.
- The empty battery needs its own message, so use a condition.

## 4. Customize a car

- The constructor can destructure its second parameter straight into fields.
- Give the whole pattern an empty table as its default, then fill in any missing field in the body.

## 5. Count the cars

- A class property is declared in the class body with `@` in front of its name.
- Inside a method, `@@` refers to the class.
- A car's serial is the value of the count just after that car has been added to it.

## 6. Protect the car with a PIN

- A variable assigned with `=` in the class body is private to the class.
- Make it a table, and use the car itself as the key so that each car has its own PIN.
- A car with no PIN has `nil` in that table, so make sure an unset PIN never matches.

## 7. Hand out a remote button

- A method name after a backslash, without arguments or `!`, gives a function that remembers its instance.
- Inside a method, `@` stands for the current car.

[classes-ref]: https://moonscript.org/reference/#the-language/object-oriented-programming