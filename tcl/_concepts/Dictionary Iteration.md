# Dictionary Iteration

Tcl has three commands for working through a dictionary one key-value pair at a time.
`dict for` runs a script for each pair.
`dict map` does the same and also collects the results into a new dictionary.
`dict filter` builds a new dictionary containing only the pairs you want to keep.

`dict for`, `dict map` and the `script` form of `dict filter` take three arguments: a list of exactly two variable names (`{keyVar valueVar}`), a dictionary **value**, and a body script in braces.
Pairs are visited in insertion order.

## Iterating (`dict for`)

`dict for` assigns each key and value to the two variables and runs the body:

```tcl
set inventory [dict create apples 5 oranges 3 pears 8]

dict for {item qty} $inventory {
    puts "$item -> $qty"
}
# => apples -> 5
# => oranges -> 3
# => pears -> 8
```

As in other loops, `continue` skips the rest of the current iteration and `break` stops the loop:

```tcl
dict for {item qty} $inventory {
    if {$qty < 4} {
        continue
    }
    puts "$item -> $qty"
}
# => apples -> 5
# => pears -> 8

dict for {item qty} $inventory {
    if {$qty < 4} {
        break
    }
    puts "$item -> $qty"
}
# => apples -> 5
```

## Transforming (`dict map`)

`dict map` has the same syntax as `dict for`, but it also uses the result of the body.
The result of the last command in the body becomes the value stored under the current key in a new dictionary:

```tcl
set doubled [dict map {item qty} $inventory {
    expr {$qty * 2}
}]
puts $doubled
# => apples 10 oranges 6 pears 16
```

Inside `dict map`, `continue` skips adding the current key to the result dictionary:

```tcl
set large [dict map {item qty} $inventory {
    if {$qty < 4} {
        continue
    }
    expr {$qty * 2}
}]
puts $large
# => apples 10 pears 16
```

`break` stops the iteration and makes `dict map` return an empty dictionary, discarding the pairs collected so far:

```tcl
set result [dict map {item qty} $inventory {
    if {$qty < 4} {
        break
    }
    expr {$qty * 2}
}]
puts "<$result>"
# => <>
```

## Filtering (`dict filter`)

`dict filter dictionaryValue script {keyVar valueVar} body` runs the body for each pair and returns a new dictionary containing only the pairs for which the body is true:

```tcl
set minimum 5
set large [dict filter $inventory script {item qty} {expr {$qty >= $minimum}}]
puts $large
# => apples 5 pears 8
```

The body can read the variables of the code around it, such as `minimum` above.
Inside the body, `continue` leaves the current pair out of the result.
`break` stops the iteration and returns the pairs selected so far:

```tcl
set result [dict filter $inventory script {item qty} {
    if {$item eq "pears"} {
        break
    }
    expr {$qty > 0}
}]
puts $result
# => apples 5 oranges 3
```

Unlike in `dict map`, `break` here does not discard what was already collected.

`dict filter` also has `key` and `value` forms that select pairs by matching their keys or values against a glob (wildcard) pattern such as `al*`.
Glob patterns are covered in a later concept.

## Common Pitfalls

- **Forgetting to produce a value in `dict map`**: The result of the last command in the body becomes the value, so a body that ends with `puts` (or is empty) stores an empty string for every key.
  End the body with the value you want, such as `expr {$qty * 2}`.
- **Passing the variable name instead of the value**: `dict for {item qty} inventory {...}` fails with the confusing error `missing value to go with key`.
  Write `$inventory`.
- **Using a non-boolean result in `dict filter`**: The body must end with a true or false value, such as the result of `expr {$qty > 0}`.
  A body that ends with `puts` raises `expected boolean value but got ""`.
- **Using the wrong number of loop variables**: The first argument must name exactly two variables, otherwise Tcl raises `must have exactly two variable names`.
  To visit only the keys or only the values, use `foreach` with `dict keys` or `dict values`.
- **Expecting changes inside the body to affect the loop**: The loop walks the dictionary as it was when the loop started.
  Adding or removing keys in the dictionary variable inside the body does not change which pairs are visited:

  ```tcl
  set d [dict create a 1 b 2]
  dict for {key value} $d {
      dict set d "$key-copy" $value
  }
  puts $d
  # => a 1 b 2 a-copy 1 b-copy 2
  ```

  The loop runs only twice, once for `a` and once for `b`, even though `d` ends up with four keys.
