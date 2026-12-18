# Hints

## General

- Destructuring copies values out of a table by describing the table's shape on the left of `=`.
- Use `{:key}` for named fields and `{first, second}` for list positions.
- Double-quoted strings can include values with `#{}`.
- Review the [MoonScript destructuring assignment reference][destructuring-ref].

## 1. Build a server URL

- Take all three fields out of the table in one statement.
- A missing field is `nil`, so you can fill in a fallback on a following line.
- Be careful with `secure`: the `or=` operator would replace a `false` value too.

## 2. Plan the failover route

- This list is destructured by position, so no colons are needed.
- A position that does not exist gives `nil`.

## 3. Summarize the database settings

- One nested pattern can reach all four values.
- A key followed by another pattern, such as `outer: {:inner}`, means "look inside `outer`".
- The replicas are a list, so use a sequence pattern for them.
- You can store a field under a clearer variable name with `key: new_name`, such as calling the top-level `name` something more specific.

## 4. Report a health check

- The function returns two values, so put two things on the left of `=`.
- The second of those can be a pattern instead of a plain name.
- The pattern may list fields that are only present some of the time; the missing ones are `nil`.

## 5. Describe a connection

- A pattern can be written where a parameter name would normally go; see [argument destructuring][argument-ref].
- Give the pattern an empty table as its default, so the function still works without any options.
- Fill in `host` and `port` separately inside the function body.
- `retries` is an ordinary parameter with a default value.

[destructuring-ref]: https://moonscript.org/reference/#the-language/destructuring-assignment
[argument-ref]: https://moonscript.org/reference/#the-language/function-literals/argument-destructuring