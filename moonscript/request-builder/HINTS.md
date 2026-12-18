# Hints

## General

- Inside a `with` block, `.name` means a field of the object after `with`, and `\method` calls a method on it.
- A `with` block can be used as a value, and its value is the object after `with`.
- Review the [MoonScript reference on the with statement][with-ref].

## 1. Start a request

- `with {}` can build a new table.
- A field assigned inside the block is stored in the new table.

## 2. Prepare a JSON request

- Call `new_request` for the start, and give the request a name in the `with` line.
- A `with` block can be inside another `with` block, and the dot means the inner object there.
- The `headers` table is a field of the request, so you can use it after `with`.
- A header name with a hyphen needs square brackets and quotes.

## 3. Add paging

- The target of a `with` block can be a field of another table.
- The value of the block is the target, which is not the request, so the function needs to return the request itself.

## 4. Search

- Call the methods of the builder with a backslash.
- Name the builder, and call its `build` method after the block.
- Remember that the methods `header` and `param` do not return the builder.

## 5. Log in

- A `with` block as the last expression of a function returns the object after `with`.
- The function must return the builder, so do not call `build`.

[with-ref]: https://moonscript.org/reference/#the-language/with-statement