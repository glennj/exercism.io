# Config Unpacker

Welcome to Config Unpacker on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Destructuring

**Destructuring** copies values out of a table and into variables in a single step.
Write the shape of the table on the left side of `=`, with variable names where you want the values to go.

### Destructuring by key

Use `{:key}` to create a variable with the same name as a table key:

```moonscript
server = {host: "localhost", port: 8080, secure: false}

{:host, :port} = server
-- host is "localhost", port is 8080
```

`{:host, :port} = server` is shorthand for these two lines:

```moonscript
host = server.host
port = server.port
```

You only list the keys you need.

To store a value under a different variable name, write `key: name`.
This reads the field `key` into a new variable called `name`:

```moonscript
server = {host: "localhost", port: 8080}

{host: address} = server
-- address is "localhost"
```

A key that is not in the table produces `nil`.
To supply a fallback value, use `or=` on the line after the destructuring.
Because `or=` also replaces `false`, don't use it for a field where `false` is a valid value:

```moonscript
server = {host: "localhost"}

{:host, :port} = server
port or= 80
-- port is 80
```

For a field where `false` is valid, check for `nil` instead, as in `secure = true if secure == nil`.

### Destructuring by position

For a sequence, put plain variable names (no colons) inside `{ }`.
They receive the elements at index 1, 2, and so on.
Extra elements, such as `12` here, are ignored:

```moonscript
point = {3, 7, 12}

{x, y} = point
-- x is 3, y is 7
```

### Nested destructuring

Patterns can be nested to reach into tables inside tables:

```moonscript
service = {
  name: "api"
  server: {host: "example.com", ports: {80, 443}}
}

{:name, server: {:host, ports: {http, https}}} = service
-- name is "api", host is "example.com", http is 80, https is 443
```

Here `server:` and `ports:` only show the path to follow; they do not create variables named `server` or `ports`.

Every table along the path must exist.
If one is missing, your program stops with the error `attempt to index a nil value`.
This happens because you cannot read a field from `nil`.
If a nested table is optional, destructure it in a second step with a fallback:

```moonscript
service = {name: "worker"}

{:server} = service
{:host} = server or {}
-- host is nil
```

### Destructuring multiple return values

When a function returns several values, you can destructure any of them.
Just write a pattern in place of that value's variable name.

```moonscript
fetch = -> true, {user: "ada", id: 7}

ok, {:user, :id} = fetch!
-- ok is true, user is "ada", id is 7
```

The value you destructure must be a table.
If a function can return `nil` in that position (for example `false, nil` on failure), capture it in a plain variable, check the status, and then destructure it.

### Destructuring function parameters

A parameter can be a pattern too.
The caller passes one table, and the function body receives its fields as variables:

```moonscript
address = ({:host, :port}) -> "#{host}:#{port}"

address {host: "localhost", port: 8080}  -- "localhost:8080"
```

Destructured parameters can be mixed with ordinary parameters, including ones with default values:

```moonscript
describe_service = (name, {:host, :port}, retries = 3) ->
  "#{name} at #{host}:#{port}, #{retries} retries"

describe_service "api", {host: "localhost", port: 80}
-- "api at localhost:80, 3 retries"
```

To let the caller leave out the whole table, give the pattern a default, such as `= {}`.
This default is used only when the argument is missing or `nil`.
Fields missing from the table are still `nil`, so fill them in with `or=`:

```moonscript
address = ({:host, :port} = {}) ->
  host or= "localhost"
  port or= 80
  "#{host}:#{port}"

address!               -- "localhost:80"
address {port: 8080}   -- "localhost:8080"
```

## Instructions

You look after the deployment tools for a team that runs many small services.
Each service is described by a configuration table, and the tools keep digging the same values out of those tables.
You will write a **Config Unpacker** that pulls out the settings and turns them into readable summaries.

The examples below call your functions through the table your module returns, written as `ConfigUnpacker.server_url` and so on.

## 1. Build a server URL

Implement `server_url(server)`, where `server` is a table with a `host` field and, optionally, `port` and `secure` fields.
It returns a URL in the form `<scheme>://<host>:<port>`.

- If `port` is missing, use `80`.
- The scheme is `https` if `secure` is `true` and `http` if `secure` is `false`.
- If `secure` is missing, treat it as `true`.

```moonscript
ConfigUnpacker.server_url {host: "example.com", port: 8080, secure: false}
-- "http://example.com:8080"

ConfigUnpacker.server_url {host: "example.com"}
-- "https://example.com:80"
```

## 2. Plan the failover route

Implement `failover_route(hosts)`, where `hosts` is a list of one or more host names in order of preference.
If the first (primary) host fails, the tools switch to the second (backup) host.
It returns the first two names in the form `<primary> -> <backup>`.
If there is no second host, use `none` as the backup.
Any further hosts are ignored.

```moonscript
ConfigUnpacker.failover_route {"alpha", "beta", "gamma"}  -- "alpha -> beta"
ConfigUnpacker.failover_route {"alpha"}                   -- "alpha -> none"
```

## 3. Summarize the database settings

Implement `database_summary(config)`, where `config` has this shape:

```moonscript
config = {
  name: "billing"
  database: {
    host: "db.internal"
    credentials: {user: "admin", password: "secret"}
    replicas: {"db-2", "db-3"}
  }
}
```

A replica is a copy of the database on another server.
The function returns a summary in the form `<name>: <user>@<host> (first replica: <replica>)`.
You can assume that every field shown above is present, and that there is at least one replica.
Try storing the top-level `name` in a variable with a more descriptive name as you destructure it.

```moonscript
ConfigUnpacker.database_summary config
-- "billing: admin@db.internal (first replica: db-2)"
```

## 4. Report a health check

Implement `health_report(check)`, where `check` is a function that takes no arguments and returns two values: a boolean and a table.
Your function calls `check` once and returns a message describing the result.

- When the check passes, `check` returns `true` and a table with `service` and `latency` fields.
  The message is `<service> is up (<latency> ms)`.
- When the check fails, `check` returns `false` and a table with `service` and `reason` fields.
  The message is `<service> is down: <reason>`.

```moonscript
passing = -> true, {service: "api", latency: 12}
failing = -> false, {service: "db", reason: "timeout"}

ConfigUnpacker.health_report passing  -- "api is up (12 ms)"
ConfigUnpacker.health_report failing  -- "db is down: timeout"
```

## 5. Describe a connection

Implement `describe_connection(name, options, retries)`.
`options` is a table with optional `host` and `port` fields, and the whole table may be left out.
It returns a description in the form `<name> -> <host>:<port> (retries: <retries>)`.

Use these defaults for anything that is missing:

- `host` is `localhost`.
- `port` is `5432`.
- `retries` is `3`.

Destructure the options table directly in the parameter list.

```moonscript
ConfigUnpacker.describe_connection "orders", {host: "db.internal", port: 6000}, 5
-- "orders -> db.internal:6000 (retries: 5)"

ConfigUnpacker.describe_connection "orders", {port: 6000}
-- "orders -> localhost:6000 (retries: 3)"

ConfigUnpacker.describe_connection "orders"
-- "orders -> localhost:5432 (retries: 3)"
```

## Source

### Created by

- @glennj