# Hints

## General

- Load the modules with `List = require 'pl.List'`, `Set = require 'pl.Set'`, and `tablex = require 'pl.tablex'`.
- Review the [Penlight documentation][penlight-docs].

## 1. Write the headline

- `List` makes a list that has the methods `slice`, `map`, and `join`.
- `slice` takes the first and the last position, and both are included.
- `map` can use a function that gets the name of an item.

## 2. Find the affordable items

- `filter` keeps the items for which a function is true, and `map` makes the names.
- The function that you give to `filter` can use the `limit` of your function.

## 3. Add up the prices

- Use `map` to make a list of prices, and `reduce` to add them.
- Check what `reduce` gives for an empty list.

## 4. Find the shared tags

- `Set` makes a set from a list.
- One of the operators of sets gives the values that are in both.

## 5. Collect all the tags

- Make a set for each item, and then combine them.
- One of the operators of sets gives the values that are in one set or in the other, and `reduce` can combine the sets.
- Check what `reduce` gives for an empty list.

## 6. Check the required tags

- Make a set of the wanted tags and a set of the tags of the item.
- One of the operators of sets checks if the first set is a subset of the second.
- Wrap the sets in parentheses, as in `Set(wanted)`, when the call is followed by an operator.

## 7. Take a snapshot

- `tablex.copy` copies only the top level, and the tables inside would still be shared.
- `tablex` has a function that copies the tables inside too.

## 8. Find the changed fields

- Merge `before` and `after` with `true` as the last argument to get a table containing all keys from both tables.
- `tablex` has a function that gives the keys of a table as a `List`.
- Filter that `List` of keys with `filter`, keeping only the fields where a deep comparison of the values in `before` and `after` is false.
- A `List` has a `sort` method that sorts it in place and returns the list.

## 9. Fill in the defaults

- `tablex.merge` gives a new table, and it does not change the two tables.
- Think about which of the two tables has to come last.
- Without `true` as the last argument, `tablex.merge` gives only the fields that are in both tables.

[penlight-docs]: https://lunarmodules.github.io/Penlight/