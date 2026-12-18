# About

**Destructuring** is MoonScript syntax for copying values out of a table and into variables.
The left side of the assignment mirrors the shape of the table on the right.
It is only a shorthand for reading fields one at a time.
The source table is not changed.

## Key-value destructuring

`{:key}` creates a variable named after the key.
`{key: name}` reads `key` and stores it in `name`.
Both forms can appear in one pattern:

```moonscript
record = {name: "Ada", role: "admin", active: true}

{:name, role: job} = record
-- name is "Ada", job is "admin"
```

The compiled Lua shows that this is only indexing:

```lua
local name, job
name, job = record.name, record.role
```

For a key that is not a valid name, write it as a string (`"content-type": name`) or in brackets (`[key_variable]: name`):

```moonscript
headers = {"content-type": "text/plain", accept: "text/html"}

{"content-type": content_type} = headers
-- content_type is "text/plain"

field = "accept"
{[field]: value} = headers
-- value is "text/html"
```

Destructuring also works on built-in libraries:

```moonscript
{:insert, :concat} = table
```

A later concept introduces `import`, which does the same job.

## Sequence destructuring

A pattern of plain names reads positions 1, 2, 3, and so on:

```moonscript
rgb = {255, 128, 0, 99}

{red, green, blue} = rgb
-- red is 255, green is 128, blue is 0; the 99 is ignored
```

Extra elements are ignored, and variables without a matching element become `nil`.
No pattern collects the remaining elements.
To get them, copy a slice that starts after the last position you used, here `[v for v in *rgb[4, ]]`, using the slicing syntax from the Sequences concept.

## Nested destructuring

Patterns nest to any depth, and key and sequence patterns can be mixed:

```moonscript
response = {
  status: 200
  body: {
    user: {name: "Ada"}
    scores: {90, 85}
  }
}

{:status, body: {user: {:name}, scores: {first_score}}} = response
-- status is 200, name is "Ada", first_score is 90
```

If the final value is missing, you get `nil`.
If a table along the way is missing, you get an error, because Lua cannot read a field from `nil`:

```moonscript
response = {status: 404}

{:headers} = response
-- headers is nil

-- This line would fail with "attempt to index a nil value":
-- {body: {:user}} = response
```

When part of the structure is optional, destructure one level at a time and fall back to an empty table:

```moonscript
response = {status: 404}

{:body} = response
{:user} = body or {}
-- user is nil
```

## Defaults

MoonScript patterns cannot declare a default for an individual field: `{:port = 80} = config` is a syntax error.
Apply fallbacks after destructuring:

```moonscript
config = {host: "localhost", verbose: false}

{:host, :port, :verbose} = config
port or= 80
verbose = true if verbose == nil
-- port is 80, verbose is false
```

Use `or=` when `false` is not a meaningful value.
Otherwise, compare with `nil` explicitly, because `or=` replaces `false` too.

## Destructuring can overwrite outer variables

The variables in a pattern behave like those in any other assignment with `=`.
If a variable with that name already exists outside the function, destructuring changes that variable instead of creating a new one:

```moonscript
name = "outer"

load_user = ->
  {:name} = {name: "Ada"}
  name

load_user!
-- name is now "Ada"
```

To avoid this, rename the field (`{name: user_name}`).
You can also write `local name` on its own line before destructuring.
The `local` keyword forces MoonScript to create a new variable inside the function.

## Multiple assignment

When you assign several variables at once (`a, b = ...`), any of them can be a pattern.
This is useful for functions that return a status followed by a table:

```moonscript
call = -> true, {payload: "done", elapsed: 12}

ok, {:payload, :elapsed} = call!
-- ok is true, payload is "done", elapsed is 12
```

Be careful when a function does not always return a table.
For example, it might return `false, nil` when it fails.
Destructuring `nil` raises an error, so check the status first:

```moonscript
find_user = (id) ->
  return false, nil if id != 1
  true, {name: "Ada"}

found, user = find_user 2
if found
  {:name} = user
  print name
```

## Parameter destructuring

A function parameter can be a pattern:

```moonscript
configure = (name, {:host, :port}, retries = 3) ->
  "#{name} #{host}:#{port} x#{retries}"

configure "api", {host: "localhost", port: 80}  -- "api localhost:80 x3"
```

This lets callers label each argument by name.
The order of the fields does not matter, and extra fields are ignored.
Sequence and nested patterns work too:

```moonscript
length_squared = ({x, y}) -> x * x + y * y
host_of = ({server: {:host}}) -> host

length_squared {3, 4}                    -- 25
host_of {server: {host: "example.com"}}  -- "example.com"
```

Unlike destructuring assignment, a parameter pattern never overwrites an outer variable: its names are always new locals.

### Defaults for destructured parameters

If a function with a pattern parameter is called without a table, it raises an "attempt to index a nil value" error.
A pattern can have a default value, used when the argument is `nil`:

```moonscript
connect = ({:host, :port} = {host: "localhost", port: 80}) ->
  "#{host}:#{port}"

connect!              -- "localhost:80"
connect {port: 8080}  -- "nil:8080"
```

The default replaces the _whole_ table; it is not merged with a partial one.
To get per-field defaults, default the pattern to an empty table and fill each field in the body:

```moonscript
connect = ({:host, :port} = {}) ->
  host or= "localhost"
  port or= 80
  "#{host}:#{port}"

connect {port: 8080}  -- "localhost:8080"
```

## Destructuring in loops

If you have learned about `for` loops, you can use a pattern as the loop variable.
Here `*users` visits each element in turn, and each one is destructured:

```moonscript
users = {
  {name: "Ada", role: "admin"}
  {name: "Lin", role: "guest"}
}

for {:name, :role} in *users
  print "#{name} (#{role})"
```
