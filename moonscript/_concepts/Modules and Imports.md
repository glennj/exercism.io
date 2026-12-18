# About

A **module** is a file whose code can be loaded by other files with `require`.
Modules let you split a program into parts, each of which shares only what it chooses to.

## Module return patterns

A file is run like a function body, so its last expression is its return value.
By far the most common choice is a table of functions and constants:

```moonscript
-- temperature.moon
FREEZING_F = 32

to_fahrenheit = (c) -> c * 9 / 5 + FREEZING_F
to_celsius = (f) -> (f - FREEZING_F) * 5 / 9

{ :to_fahrenheit, :to_celsius }
```

`FREEZING_F` is not in the table, so it is private to the file.

You can also define the functions directly inside the table.
Here the constant `32` is written out, since it no longer needs a name:

```moonscript
{
  to_fahrenheit: (c) -> c * 9 / 5 + 32
  to_celsius: (f) -> (f - 32) * 5 / 9
}
```

A module does not have to return a table.
It can return a single value, such as one function:

```moonscript
-- shout.moon
(text) -> text\upper! .. "!"
```

The caller then uses the result directly:

```moonscript
shout = require "shout"
shout "hi"  -- "HI!"
```

Using `export` to create global variables also makes names visible to other files, but it is best avoided.
Any file can overwrite a global, and a reader cannot tell where it came from.

## How `require` finds and runs files

The argument to `require` is a module name, not a path.
Dots stand for directory separators, so `require "geometry.shapes"` looks for `geometry/shapes.moon` (or a Lua file of the same name).
Lua searches the file patterns listed in the string `package.path`.
MoonScript searches the patterns in `package.moonpath` for `.moon` files.

If no file is found, `require` raises a "module not found" error.
The error lists the Lua file locations it tried, but not the `.moon` ones.

## Caching with `package.loaded`

`require` keeps a table named `package.loaded`.

1. `require name` first looks for `package.loaded[name]`.
2. If there is a value, it is returned immediately.
3. Otherwise, Lua runs the file, stores its return value under `name`, and returns that value.

So a module's top-level code runs once, however many files require it.
That also means a module's state is shared:

```moonscript
first = require "temperature"
first.freezing = (c) -> c <= 0

second = require "temperature"
second.freezing -5  -- true
```

A module that returns nothing is recorded as `true`, so that it is still not run twice.

Removing an entry forces the next `require` to run the file again:

```moonscript
package.loaded["temperature"] = nil
fresh = require "temperature"
```

Code that already holds the old table keeps using it; only new calls to `require` see the new one.

## `import`

`import ... from` creates local variables from the fields of a table:

```moonscript
import insert, concat from table

words = {}
insert words, "to"
insert words, "do"
concat words, " "  -- "to do"
```

It is shorthand for this:

```moonscript
insert = table.insert
concat = table.concat
```

The expression after `from` is often a `require` call:

```moonscript
import to_fahrenheit, to_celsius from require "temperature"
```

### Multi-line import lists

The list can span several lines.
Inside the list, a line break can replace a comma, and `from` can go on its own line:

```moonscript
import
  insert
  remove, concat
  from table
```

### Things to watch for

- A misspelled name is not an error at the `import` line; the variable is simply `nil`, and the failure appears when you try to use it.
- `import` cannot rename.
  To use a different name, assign it yourself, as in `join = table.concat`.
- An imported variable holds whatever the field held at the time of the import.
  If the table's field is later replaced, the variable still holds the old value.
- Like any assignment, `import` overwrites a variable of the same name that already exists in an enclosing scope.

## Bound method imports

A method is a function that expects its table as the first argument.
`=>` adds that first argument for you and names it `self`.
Inside the method, `@balance` is short for `self.balance`.
Calling with `\` passes the table in as `self`:

```moonscript
account = {
  balance: 100
  withdraw: (amount) =>
    @balance -= amount
    @balance
}

account\withdraw 30  -- 70
```

Importing the name alone loses the connection to the table.
A leading `\` keeps it:

```moonscript
account = {
  balance: 100
  withdraw: (amount) =>
    @balance -= amount
    @balance
}

import \withdraw, balance from account

withdraw 30      -- 70
account.balance  -- 70
balance          -- 100, a plain copy made at import time
```

The bound `withdraw` is a new function that works roughly like this:

```moonscript
account = {
  balance: 100
  withdraw: (amount) =>
    @balance -= amount
    @balance
}

withdraw = (...) -> account\withdraw ...
withdraw 30  -- 70
```

The difference is that a bound import remembers the table and the function as they were at the time of the import.

This is handy when a method has to be passed to something that expects an ordinary function:

```moonscript
account = {
  balance: 100
  withdraw: (amount) =>
    @balance -= amount
    @balance
}

apply = (fn, value) -> fn value

import \withdraw from account
apply withdraw, 10  -- 90
```
