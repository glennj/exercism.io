# Inventory Management

Welcome to Inventory Management on Exercism's Bash Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Associative Arrays

Associative arrays use strings for indices, not numbers.
Everything described in the [Arrays][arrays] concept applies for associative arrays, but with a few small differences.
Generally, we use the term "key" not "index": associative arrays map keys to values.

### Declaring an Associative Array

Unlike arrays, associative arrays **must** be declared.
Use the `-A` option to `declare` (or `local` in a function):

```bash
declare -A mymap

myfunc() {
    local -A my_local_map
    # ...
}
```

### Initializing an Associative Array

The key-value pairs are specified within the parenthesized list:

```bash
mymap=([first]=foo [second]=bar [third]=baz)
declare -p mymap
```

This outputs:

```
declare -A mymap=([second]="bar" [first]="foo" [third]="baz")
```

~~~~exercism/note
Be aware that associative arrays are **unordered**.
~~~~

The declaration and initialization can happen in one line.

```bash
declare -A mymap=([first]=foo [second]=bar [third]=baz)
```

In recent Bash versions, the initialization can use a `(key value key value ...)` list.

```bash
declare -A mymap=(first foo second bar third baz)
```

~~~~exercism/caution
This `(key value ...)` syntax requires separate words in the compound assignment, so expanding another array directly does **not** work as expected in Bash 5.3+:

```bash
kv=(first foo second bar)
declare -A m=("${kv[@]}")
declare -p m
# => declare -A m=(["first foo second bar"]="")
```

Instead of splitting `"${kv[@]}"` into alternating keys and values, Bash treats the entire expansion as a single key with an empty value (and fails with `bad array subscript` if `kv` is empty).
To populate an associative array from an indexed array, loop over its indices two at a time and assign each pair explicitly.
~~~~

### Accessing Values

The same syntax as for numerically-indexed arrays is used to access elements: `${mymap[$key]}`.

Associative array keys are not evaluated in an arithmetic context.
The usual parameter expansion syntax (the `$`) is required.

### Checking whether a Key Exists

Use the `-v` test, similar to [numerically-indexed arrays][arrays]:

```bash
if [[ -v mymap[$key] ]]; then
    echo "$key is in the map"
fi
```

This distinguishes a missing key from a key whose value is an empty string.

### Assigning to an Associative Array

Assignment uses the same syntax as for numerically-indexed arrays:

```bash
mymap[$key]="$value"
```

### Removing a Key

Use the `unset` command, as you saw in the [Arrays][arrays] concept.

```bash
unset 'mymap[$key]'
```

~~~~exercism/note
The single quotes stop the _shell_ from expanding `$key`, so `unset` receives the literal text `mymap[$key]`.
The `unset` command itself then expands `$key` when it works out which element to remove.
This also keeps a key containing spaces or glob characters intact.
~~~~

### Counting the Keys

The number of key-value pairs is given by the same syntax as the length of an array:

```bash
echo "${#mymap[@]}"
```

### Iterating

You can use a `for value in "${mymap[@]}"` loop to iterate.
However, you typically also want the key to go along with the value.

Use the `"${!mymap[@]}"` syntax we saw in the [Arrays][arrays] concept.

```bash
for key in "${!mymap[@]}"; do
    echo "$key -> ${mymap[$key]}"
done
```

This outputs

```
second -> bar
first -> foo
third -> baz
```

Remember, there is no order to the keys.

[arrays]: https://exercism.org/tracks/bash/concepts/arrays

## Instructions

You are managing the inventory for a small workshop.
Each entry in the inventory maps an `item` (the key) to a `value` (its status or count), stored in an associative array.

You have five tasks, one for each operation.
Do not print anything other than the requested output.

This program uses a _subcommand interface_.
The first argument names the operation to perform, and the remaining arguments are that operation's own inputs.
In each task, the inventory's initial entries are passed as alternating `item` and `value` pairs.
The starter code in `inventory_management.sh` already handles the `case` dispatch and extracts the task-specific arguments for you.

## 1. Create an inventory and count its items

Given alternating `item` and `value` arguments, populate an associative array `inventory` and print the number of distinct items it contains.
If no items are given, print `0`.

```bash
bash inventory_management.sh create_inventory "gem" 3 "log" 2 "rock" 1
```

```text
3
```

## 2. Check an item in the inventory

Given an `item` followed by alternating `item` and `value` pairs for the inventory, check whether `item` exists in `inventory`.
If `item` exists (even if its value is an empty string), print `found: <value>`.
Otherwise, print `missing`.

```bash
bash inventory_management.sh check_item "gem" "gem" 3 "log" 2 "rock" 1
```

```text
found: 3
```

## 3. Add or update an item

Given an `item`, a `new_value`, and alternating `item` and `value` pairs for the inventory, set `item` to `new_value` in `inventory`.
If `item` already exists, its value is replaced and the item count does not change.
Print the total number of items on the first line, and `<item> -> <value>` on the second line.

```bash
bash inventory_management.sh update_item "rope" 5 "gem" 3 "log" 2
```

```text
3
rope -> 5
```

## 4. Remove an item from the inventory

Given an `item` and alternating `item` and `value` pairs for the inventory, remove `item` from `inventory` if it is present.
Print the remaining number of items in `inventory`.

```bash
bash inventory_management.sh remove_item "log" "gem" 3 "log" 2 "rock" 1
```

```text
2
```

## 5. List all items in the inventory

Given alternating `item` and `value` pairs for the inventory, print every entry as `<item>: <value>`, one per line, in any order.
If the inventory is empty, print nothing.

~~~~exercism/note
Remember, this exercise is about using associative arrays.
Store the input parameters into an associative array first, and then iterate over that array rather than printing the input arguments directly.
~~~~

```bash
bash inventory_management.sh list_inventory "gem" 3 "log" 2
```

```text
gem: 3
log: 2
```

## Source

### Created by

- @glennj