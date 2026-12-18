# About

A `with` block evaluates an expression once, and then lets you write `.` and `\` in the block as shortcuts for that value.
It is useful whenever several lines in a row are about the same object.

## What the shortcuts mean

| You write | It means |
| --- | --- |
| `.field` | the field of the target |
| `.field = v` | assign to a field of the target |
| `\method args` | call a method on the target, passing it as `self` |
| `.func args` | call a function stored in the target, with no `self` |
| `[key] = v` | assign to a key of the target, where `key` is any expression |

The block can contain any other statements, such as `if` statements, and the shortcuts work in all of them, including in conditions.
In the example below, the `.count` in each condition means `target.count` too:

```moonscript
class Counter
  new: =>
    @count = 0

  add: (amount) =>
    @count += amount

counter = with Counter!
  \add 12
  .big = true if .count > 10
  .small = true if .count <= 10

counter.big    -- true
counter.small  -- nil
```

A `with` block is not a function.
A `return` inside it returns from the enclosing function.
A variable that you first assign inside the block exists only inside the block.
Inside a method, `@` is still the object of the method, not the target of the block:

```moonscript
class Maker
  new: =>
    @tag = "maker"

  build: =>
    with {}
      .made_by = @tag

Maker!\build!.made_by  -- "maker"
```

## The value of a `with`

The value of the block is the target, and nothing else.
The last line of the block does not change it:

```moonscript
result = with {}
  .x = 1
  7

result.x  -- 1, because result is the table and the 7 is discarded
```

A `with` as the last expression of a function is therefore returned, as in `make_counter` in the introduction.

If you use the block as a statement, the value is discarded.
The target expression is evaluated exactly once, so `with make_counter 3` calls `make_counter` one time.

The `with` block does not copy anything.
When the target is a variable, as in `with config`, the block changes the same table that `config` names.

If the expression is `nil`, the program stops with an error when the block first uses the target, like any other attempt to index `nil`:

```moonscript
with nil
  .x = 1  -- raises: attempt to index a nil value
```

## Blocks in blocks

Each nested block has its own target, and `.` always means the innermost one:

```moonscript
with {}
  .outer = 1
  with {}
    .inner = 2
    print .inner  -- 2
    print .outer  -- nil, because `.` is now the inner table
  print .outer    -- 1
```

To reach an outer target from an inner block, give it a name with `with name = expression`.
The name belongs to that block alone:

```moonscript
with parent = {name: "parent"}
  with {}
    .parent_name = parent.name
```

## A trap: a `with` value assigned to a field

Do not write `.field = with ...` inside another `with` block.
The assignment lands on the **inner** table, not the outer one.
The inner table gets a field that points at itself, and the outer table never gets the field:

```moonscript
outer = with {}
  .inner = with {}
    .name = "inner"

outer.inner  -- nil
```

Create the inner table first, with its own name, and assign that:

```moonscript
inner = with {}
  .name = "inner"

outer = with {}
  .inner = inner

outer.inner.name  -- "inner"
```

## `with` compared with other ways to configure an object

| Style | Looks like | Needs |
| --- | --- | --- |
| `with` | `with Thing!` then lines of `\set` and `.field =` | nothing from the class |
| Constructor arguments | `Thing {color: "red", size: 3}` | the constructor to accept a table |
| Chaining | `Thing!\color("red")\size 3` | every method to return `@` |

`with` is the only one that works with any object, even one whose class you cannot change, and whose methods do not return `@`.

## Tips

- Use the backslash for methods, and the dot for fields.
- Use `with name = expression` when the block needs to refer to the whole object.
- Keep a `with` block short: the reader has to remember what `.` means.
