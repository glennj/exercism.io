# Hints

## General

- A subclass is declared with `extends`.
- Inside a method, `super` calls the parent's version of that method.
- Review the [MoonScript inheritance reference][inheritance-ref].

## 1. Build the base handler

- A constructor parameter written with `@` in front is stored in a field automatically.
- Methods are written with `=>`.

## 2. Echo everything

- You only need to write the methods that behave differently from the parent's.

## 3. Handle a prefix

- A subclass with its own constructor has to call the parent's constructor, passing what it expects.
- Compare the start of the request with the prefix.
- The prefix's length tells you how much of the request to take.
- When the request does not match, [`super`][super-ref] can produce the "ignored" message for you.

## 4. Describe the prefix

- Calling the parent's method with no arguments needs `!`.
- Join its result to the extra text.

## 5. Echo loudly

- Use a string method to change the case of the request.
- `handle` can pass a changed argument to the parent's version.
- In `quietly`, you want a parent method with a different name from the current one, so name it after `super`.

## 6. Set priorities

- A `name: value` line in a class body creates a value that all instances share.
- Define `boost` once, in the class that all the others inherit from.
- Adding to `@priority` inside a method changes only that instance.

## 7. Keep a register

- A class method named `__inherited` runs each time the class is extended.
- It receives the new subclass, which knows its own name.
- Define the list and the hook inside `Handler`, so that they are ready before any subclass is declared.

[inheritance-ref]: https://moonscript.org/reference/#the-language/object-oriented-programming/inheritance
[super-ref]: https://moonscript.org/reference/#the-language/object-oriented-programming/super