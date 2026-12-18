# Hints

## General

- Load the helpers with `moon = require 'moon'`, or import the ones you need.
- Review the [MoonScript reference on the standard library][moon-ref].

## 1. Name the kind

- `moon.is_instance` tells whether a value is an instance of a class.
- `moon.type` gives the class of an instance, and the string `"class"` for a class.
- The name of a class is in its `__name` field.
- For all other values, `moon.type` gives the same result as Lua's `type`.

## 2. Check the kind

- `moon.is_instance_of` raises an error when the first argument is not an instance, so check it first.
- `moon.is_instance` is the check that you need, and `and` stops when the first part is false.
- `moon.is_instance` can give `nil` instead of `false`, which is fine.

## 3. Group the creatures

- `moon.defaultbl` takes a function, which is called with the table and the missing key.
- The function must return the value for the missing key, which here is an empty list.
- Reuse `kind_of` from task 1 to find the name of the group, and `table.insert` to add the item.
- The function needs to return `groups` itself, because `table.insert` returns nothing.

## 4. Merge the settings

- `moon.fold` combines the first two layers, then the result with the third layer, and so on.
- Combining two layers into a new table needs a copy of the first one, plus the keys of the second one.
- Check what `moon.fold` gives for an empty list and for a list of one layer.

## 5. Compose a duck

- `moon.mixin` is called in the constructor, with `@` as the first argument.
- The arguments after the trait are passed to the constructor of the trait.
- Call `moon.mixin` once for each trait.
- When a trait has a default for a value, leave the argument out to use it.

## 6. Share a logger

- `moon.mixin_object` takes the target, the object to use, and a list of method names.
- Inside the new `log` method, `@` is the logger, so the messages go to the logger.
- `moon.mixin_object` returns nothing, so the function needs to return the target.

## 7. Hand out callbacks

- `moon.bind_methods` makes the table that you need from an object.

[moon-ref]: https://moonscript.org/reference/standard_lib.html