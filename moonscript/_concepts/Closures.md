# About

MoonScript functions compile to Lua functions, and Lua functions are **first-class values**.
They can be stored in variables and tables, passed as arguments, and returned from other functions.
A function that uses local variables from the code around it, and keeps access to them later, is called a **closure**.

## First-class and higher-order functions

A **higher-order function** takes a function as an argument, returns a function, or both:

```moonscript
compose = (first, second) -> (x) -> second first x

add_one = (n) -> n + 1
double = (n) -> n * 2

add_one_then_double = compose add_one, double
add_one_then_double 5  -- 12
```

`second first x` means `second(first(x))`: `first` runs first, and its result is passed to `second`.
So `add_one_then_double 5` adds one to 5, then doubles the result.

Functions can also live inside tables, which is how modules export them:

```moonscript
ops = {
  add: (a, b) -> a + b
  mul: (a, b) -> a * b
}

ops.mul 3, 4  -- 12
```

## Closures and upvalues

A function can read and write local variables from every enclosing scope (the surrounding functions and the file itself).
Lua calls such a variable an **upvalue** of the inner function.
The variable lives on after the enclosing function returns, because the inner function still refers to it:

```moonscript
make_accumulator = (start = 0) ->
  total = start
  (amount) ->
    total += amount
    total

acc = make_accumulator 100
acc 5   -- 105
acc 10  -- 115
```

The inner function keeps a link to the **variable** itself, not a copy of the value it had when the function was created.
So if two closures are created in the same scope, a change made by one is visible to the other:

```moonscript
make_pair = ->
  value = 0
  get = -> value
  set = (v) -> value = v
  get, set

get, set = make_pair!
set 42
get!  -- 42
```

Because `value = v` updates the existing outer `value`, `get` sees the change.

## Closures in loops

Each iteration of a `for` loop creates a new loop variable.
This means each closure created in the loop remembers its own value:

```moonscript
printers = [(-> i) for i = 1, 3]
[p! for p in *printers]  -- {1, 2, 3}
```

Each `-> i` returns the `i` from its own iteration, and `p!` calls the function `p`.
The parentheses mark where the function body ends.
Without them, the `for` clause would be read as part of the function body, and the code would not compile.

A variable declared outside the loop is shared by every closure, so all of them see its latest value.
The assignment `shared = i` updates the existing outer `shared` instead of creating a new local:

```moonscript
shared = 0
readers = {}
for i = 1, 3
  shared = i
  table.insert readers, -> shared

[r! for r in *readers]  -- {3, 3, 3}
```

## Stateful helpers

A factory can return several functions that share private state.
Because the state is reachable only through those functions, callers cannot change it by accident:

```moonscript
make_account = (balance = 0) ->
  deposit = (amount) ->
    balance += amount
    balance
  current = -> balance
  { :deposit, :current }

account = make_account 50
account.deposit 25  -- 75
account.current!    -- 75
```

~~~~exercism/advanced
This closure pattern gives you truly private state, because nothing outside `make_account` can reach `balance` directly.
However, standard object-oriented programming in Lua and MoonScript is built on tables and metatables rather than closures.
Classes and metatables are covered later in the syllabus.
If you are curious about how closure-based OO and metatable-based OO compare, see the [Lua Object Orientation tutorial][oo-tutorial].
~~~~

## Predicates, transforms, and pipelines

Small factory functions combine well with list comprehensions:

```moonscript
make_in_range = (low, high) ->
  (n) -> n >= low and n <= high
make_scale = (factor) -> (n) -> n * factor

in_teens = make_in_range 13, 19
tenfold = make_scale 10

scaled = [tenfold n for n in *{5, 14, 18, 30} when in_teens n]  -- {140, 180}
```

A pipeline applies several functions in order.
The factory below takes any number of steps and returns a new function that runs them.
The returned function remembers `steps` (an upvalue) and passes `value` through each step in turn.
`value` is a local parameter of the returned function, so reassigning `value = step value` does not change the caller's variable (though if `value` is a table, a step that mutates it in place will still affect the caller's table):

```moonscript
pipeline = (...) ->
  steps = {...}
  (value) ->
    for step in *steps
      value = step value
    value

add_one = (n) -> n + 1
double = (n) -> n * 2

add_then_double = pipeline add_one, double
add_then_double 4  -- 10
```

## Comparators and `table.sort`

`table.sort(list, comp)` sorts in place and calls `comp(a, b)` to ask whether `a` must come before `b`.
Return `true` only if it must; otherwise, including when the two are equal, return `false`.
In practice, compare with `<` or `>`, never `<=` or `>=`.
A comparator that returns `true` for equal elements can make `table.sort` fail with an "invalid order function" error.

```moonscript
people = {
  { name: 'Cy', age: 30 }
  { name: 'Al', age: 25 }
  { name: 'Bo', age: 25 }
}

by_age_then_name = (a, b) ->
  return a.name < b.name if a.age == b.age
  a.age < b.age

table.sort people, by_age_then_name
[p.name for p in *people]  -- {"Al", "Bo", "Cy"}
```

A _key function_ takes an element and returns the value to sort it by, such as the length of a word.
A factory can turn a key function into a comparator.
Here, `#w` is the length of the string `w`:

```moonscript
by_key = (key_fn) -> (a, b) -> key_fn(a) < key_fn(b)

words = {'pear', 'fig', 'banana'}
by_length = by_key (w) -> #w
table.sort words, by_length
-- words is now {'fig', 'pear', 'banana'}
```

The parentheses in `key_fn(a) < key_fn(b)` are needed: `key_fn a < key_fn b` would mean `key_fn(a < key_fn(b))`.

`table.sort` does not promise to keep equal elements in their original order.
If their order matters, add a tie-breaker, as `by_age_then_name` does.

## Inline callbacks

When the last argument of a call is a function, you can write its `->` definition directly in the call without wrapping it in parentheses.
Other arguments can come before it:

```moonscript
repeat_call = (times, fn) ->
  for i = 1, times
    fn i

total = 0
repeat_call 3, (i) ->
  total += i
-- total is 6
```

If a function is not the last argument, wrap it in parentheses to show where it ends:

```moonscript
compose = (first, second) -> (x) -> second first x
add_then_double = compose ((n) -> n + 1), ((n) -> n * 2)
add_then_double 4  -- 10
```

[oo-tutorial]: http://lua-users.org/wiki/ObjectOrientationTutorial
