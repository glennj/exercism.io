# Hints

## General

- A metatable is attached with `setmetatable`, which returns the table it was given.
- `error "message"` stops with a message.
- Review the [metatables section of the Lua reference manual][metatables].

## 1. Fall back to defaults

- The metatable key that controls reading a missing key is `__index`.
- It can be a table.
- A parameter can have a default value, written with `=`.

## 2. Find the defaults

- `getmetatable` returns the metatable, or `nil` if there is none.
- The defaults are stored in the metatable.

## 3. Tell defaults apart

- `rawget` reads the table itself, and ignores the metatable.
- Compare the raw value with the value that a normal read gives.
- A key with the value `false` is still a key that the table holds.

## 4. Compute values when needed

- `__index` can be a function.
- It receives the table and the missing key.
- Store the value in the table with `rawset`, so that the metatable is not used again for that key.

## 5. Check what is written

- `__newindex` runs only for a key that the table does not have.
- If values are stored in the table itself, a write to an existing key skips `__newindex`.
- Keep the values in a different table, and leave the one you return empty.
- The empty table needs `__index` too, so that reads find the values.

## 6. Make a table read-only

- Use the same idea as in the previous task: an empty table that forwards reads to another table.
- `__newindex` runs for every write, because the empty table never has a key.

[metatables]: https://www.lua.org/manual/5.5/manual.html#2.4