# Request Builder

Welcome to Request Builder on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## With Statement

When you create an object and then set up several things on it, you end up repeating its name on every line.
A `with` block removes the repetition.
Inside the block, a leading `.` or `\` refers to the object you gave to `with`.

### Setting up an object

`with expression` runs the expression once, and keeps the result as the **target** of the block.
Inside the block:

| You write | It means |
| --- | --- |
| `.name` | `target.name` |
| `.name = value` | `target.name = value` |
| `\method arg` | `target\method arg` |
| `[key] = value` | `target[key] = value` |

```moonscript
class Counter
  new: =>
    @count = 0

  add: (amount) =>
    @count += amount

counter = Counter!

with counter
  \add 5
  \add 2
  .label = "visits"
  print .count, .label  -- prints 7 and visits
```

Without `with`, the same block would be `counter\add 5`, `counter\add 2`, `counter.label = "visits"`, and so on.

A dot call such as `.method!` calls the function without passing the object, like `target.method!`.
Use the backslash for methods that use `@`.

### Getting the object back

A `with` block can be used as a value, and its value is always the target.
Even if the last line is a method call that returns something else, the value of the block is the target.
This is a neat way to create and configure an object in one step:

```moonscript
class Counter
  new: =>
    @count = 0

  add: (amount) =>
    @count += amount

counter = with Counter!
  \add 10

counter.count  -- 10
```

As the last expression of a function, it is the function's result:

```moonscript
class Counter
  new: =>
    @count = 0

  add: (amount) =>
    @count += amount

make_counter = (start) ->
  with Counter!
    \add start

make_counter(3).count  -- 3
```

It works for plain tables too, and the `{}` is the target:

```moonscript
options = with {}
  .color = "red"
  .size = 3

options.color  -- "red"
```

So a method that only changes the object does not need to return `@` for the caller to use the object afterwards.

### Naming the target

`with name = expression` also stores the target in the variable `name`.
The variable exists only inside the block:

```moonscript
settings = with config = {mode: "fast"}
  .retries = 3
  .description = "mode #{config.mode}"

settings.description  -- "mode fast"
```

This is useful when you need the whole object, for example to pass it to a function or to reach it from a nested block.

### Nested blocks

Inside a `with` block, you can start another `with`, for example to set up a table that is a field of the target.
In the inner block, `.` and `\` mean the inner object:

```moonscript
request = {headers: {}}

with request
  .method = "GET"
  with .headers
    .accept = "text/html"
    ["x-id"] = "42"

request.headers.accept  -- "text/html"
```

The square brackets set a key that is not a valid name, such as `"x-id"`, which has a hyphen.
They also set a key that is stored in a variable, as in `[name] = value`.

## Instructions

You are writing the part of a web client that prepares requests.
A **request** is a table with these fields:

- `method`: the HTTP method, such as `"GET"`.
- `url`: the address, such as `"/search"`.
- `headers`: a table of header names and their values.
- `query`: a table of query parameter names and their values.

Your module returns a table with the functions `new_request`, `json_request`, `paginate`, `search_request`, and `login_builder`.
The examples below call them as `Requests.new_request` and so on.
It also uses the class `RequestBuilder`, which is already written for you in `builder.moon`.

Use `with` blocks for the tasks.

## 1. Start a request

Implement `new_request(method, url)`, which returns a new request with the given method and URL, and with empty `headers` and `query` tables.

```moonscript
request = Requests.new_request "GET", "/home"
-- {method: "GET", url: "/home", headers: {}, query: {}}
```

## 2. Prepare a JSON request

Implement `json_request(url, payload)`, which returns a request for the method `"POST"`.
The request has the field `body`, which holds `payload`.
It has two headers: `content-type` and `accept`, which are both `application/json`.

```moonscript
request = Requests.json_request "/items", '{"name": "pen"}'
request.body                     -- '{"name": "pen"}'
request.headers["content-type"]  -- "application/json"
request.headers.accept           -- "application/json"
```

## 3. Add paging

Implement `paginate(request, page, per_page)`, which sets the query parameters `page` and `per_page` of an existing request.
It changes the request that was given, and returns it.

```moonscript
request = Requests.new_request "GET", "/items"
Requests.paginate request, 2, 50

request.query.page      -- 2
request.query.per_page  -- 50
```

## 4. Search

Implement `search_request(term, page)`, which uses the `RequestBuilder` class to make a `"GET"` request for the URL `/search`.
It has the query parameters `q`, which is `term`, and `page`, and the header `accept` with the value `text/html`.
It returns the finished request, which is the result of the `build` method.

The methods `header` and `param` of `RequestBuilder` do not return the builder, so they cannot be chained.

```moonscript
request = Requests.search_request "moon", 3
request.url            -- "/search"
request.query.q        -- "moon"
request.query.page     -- 3
request.headers.accept -- "text/html"
```

## 5. Log in

Implement `login_builder(user)`, which returns the builder itself, not the request.
It is a `RequestBuilder` for the method `"POST"` and the URL `/login`, with the query parameter `user` set to `user`.
The caller can add more to it before it is built.

```moonscript
builder = Requests.login_builder "ada"
builder\header "x-client", "cli"
request = builder\build!

request.method         -- "POST"
request.query.user     -- "ada"
request.headers["x-client"]  -- "cli"
```

## Source

### Created by

- @glennj