# Dictionaries

A Tcl dictionary (`dict`) is an ordered mapping from string keys to values.
Dictionaries preserve insertion order and allow arbitrary nesting.
Because they are **values** rather than variables, modifying a copy in one variable does not affect other variables holding the same dictionary.
You can also pass dictionaries to and return them from procedures just like strings or lists.
Iterating over a dictionary with `dict for` and `dict map` is covered later in the learning path.

## Dictionaries Are Values (and Even-Length Lists)

Every dictionary can also be read as an even-length list of alternating keys and values:

```tcl
set d {a 1 b 2 c 3}
puts [dict get $d b]
# => 2
```

Because dictionaries are values, `dict` subcommands fall into two groups:

- **Read or return-new-value subcommands** take a dictionary **value** (`$d`): `dict get`, `dict getwithdefault`, `dict exists`, `dict keys`, `dict values`, `dict size`, `dict replace`, `dict remove`, `dict merge`.
- **In-place mutating subcommands** take a dictionary **variable name** (`d`, without `$`): `dict set`, `dict unset`, `dict incr`, `dict append`, `dict lappend`, `dict update`, `dict with`.

Passing `$d` where a variable name is expected is a common mistake -- Tcl will treat the dictionary's string content as the name of a variable.

Because a dictionary is a value, assigning it to another variable makes an independent copy:

```tcl
set a [dict create x 1]
set b $a
dict set b x 2
puts [dict get $a x]
# => 1
```

## Creating and Inspecting Dictionaries

Use `dict create` to build a dictionary from key-value pairs:

```tcl
set empty [dict create]
set user [dict create "name" "Alice" "role" "maintainer"]
```

If the same key appears more than once in `dict create`, the last value wins while preserving the key's first position.

Check whether a key exists with `dict exists`, and check the number of entries with `dict size`:

```tcl
puts [dict exists $user "role"]
# => 1

puts [dict size $user]
# => 2
```

Retrieve all keys or values as a list with `dict keys` and `dict values`, optionally filtering with a glob (wildcard) pattern (such as `al*`):

```tcl
set scores [dict create "alice" 10 "bob" 20 "alex" 15]

puts [dict keys $scores]
# => alice bob alex

puts [dict keys $scores "al*"]
# => alice alex

puts [dict values $scores "1*"]
# => 10 15
```

## Reading Values Safely (`dict get` and `dict getwithdefault`)

`dict get` looks up a key and raises an error if the key is missing:

```tcl
puts [dict get $user "name"]
# => Alice
```

To avoid checking `dict exists` before every lookup, Tcl 9.0 introduced `dict getwithdefault` (and its shorter alias `dict getdef`):

```tcl
puts [dict getwithdefault $user "email" "unknown"]
# => unknown

puts [dict getdef $user "name" "anonymous"]
# => Alice
```

`dict getwithdefault` returns the fallback value if the key (or any key in a nested path) does not exist.
Note that if an intermediate value in a nested path is not a valid dictionary, `dict getwithdefault` still raises an error.

## Modifying Dictionaries

Use `dict set` to add or overwrite a key, and `dict unset` to remove one (removing a nonexistent key is a no-op):

```tcl
set cfg [dict create "host" "localhost"]

dict set cfg "port" 8080
dict set cfg "host" "127.0.0.1"
dict unset cfg "missing_key"

puts $cfg
# => host 127.0.0.1 port 8080
```

Tcl also provides convenience mutators for common value types:

- `dict incr dictVar key ?increment?` adds `increment` (default `1`) to the integer at `key`, initializing a missing key to `0`.
- `dict lappend dictVar key ?value ...?` appends list elements to the list at `key`, creating the key if needed.
- `dict append dictVar key ?string ...?` appends strings to the value at `key`, creating the key if needed.

```tcl
set counts [dict create]
dict incr counts "visits"
dict incr counts "visits" 4
dict lappend counts "tags" "tcl" "dict"
dict append counts "note" "ok"

puts $counts
# => visits 5 tags {tcl dict} note ok
```

When you want a modified copy without changing the original variable, use `dict replace`, `dict remove`, or `dict merge`:

```tcl
set base [dict create "a" 1 "b" 2]

puts [dict replace $base "b" 20 "c" 30]
# => a 1 b 20 c 30
puts [dict remove $base "a"]
# => b 2
puts [dict merge $base {b 99 d 4}]
# => a 1 b 99 d 4
```

With `dict merge`, later dictionaries overwrite keys from earlier ones.

## Scoped Updates (`dict update` and `dict with`)

`dict update` maps specific keys to variables, runs a script body, and writes the variables' final values back to the dictionary:

```tcl
set player [dict create "name" "Ada" "score" 100 "lives" 3]

dict update player "score" s "lives" l {
    incr s 50 ;# incr adds 50 to the variable s
    incr l -1 ;# and subtracts 1 from l
}
puts $player
# => name Ada score 150 lives 2
```

If a mapped key does not exist when `dict update` starts, its variable starts unset.
Setting that variable in the body adds the key to the dictionary.
Calling `unset` on a mapped variable in the body removes that key from the dictionary.

`dict with` works similarly, but automatically binds **every** key in the dictionary to a variable with the same name:

```tcl
set box [dict create "width" 10 "height" 20]

dict with box {
    set area [expr {$width * $height}]
}
puts $box
# => width 10 height 20
puts $area
# => 200
```

Notice two subtleties with `dict with`:

- Existing variables with the same name as a dictionary key will be overwritten when `dict with` enters the body.
- Assigning to a brand-new variable inside `dict with` (like `area` above) does **not** add it to the dictionary; only keys that already existed in the dictionary when `dict with` started are written back.

Because of potential variable name collisions when keys come from untrusted or dynamic data, prefer `dict update` when you only need a known set of keys.

## Nested Dictionaries

Nested dictionaries work naturally with `dict get`, `dict getwithdefault`, `dict exists`, `dict set`, `dict unset`, `dict incr`, `dict append`, and `dict lappend` by passing a sequence of keys:

```tcl
set teams [dict create]
dict set teams "alpha" "lead" "Alice"
dict set teams "alpha" "size" 4
dict set teams "beta" "lead" "Bob"

puts [dict get $teams "alpha" "lead"]
# => Alice

puts [dict exists $teams "beta" "size"]
# => 0

puts [dict getwithdefault $teams "beta" "size" 0]
# => 0

dict unset teams "alpha" "size"
```

You can also pass a key path before the body in `dict with` to scope into a nested sub-dictionary.
Here `string toupper` converts the lead's name to upper case:

```tcl
dict with teams "alpha" {
    set lead [string toupper $lead]
}
puts [dict get $teams "alpha" "lead"]
# => ALICE
```

## Common Pitfalls

- **Passing the value where a variable name is expected**: `dict set $d b 2` does not raise an error.
  Tcl treats the text of `$d` as a variable name, creates that variable, and leaves `d` unchanged.
  Write `dict set d b 2`.
- **Looking up a missing key with `dict get`**: It raises `key "nope" not known in dictionary`.
  Use `dict exists` or `dict getwithdefault` when the key might be absent.
- **Forgetting to assign the result of `dict replace`, `dict remove`, or `dict merge`**: These return a new dictionary and do not change the variable, so `dict remove $base a` on its own has no effect on `base`.
- **Using a list with an odd number of elements**: `dict get {a 1 b} a` raises `missing value to go with key`, because every key needs a value.
- **Expecting sorted keys**: A dictionary keeps keys in insertion order, not alphabetical order.
