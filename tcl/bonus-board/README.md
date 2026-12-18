# Bonus Board

Welcome to Bonus Board on Exercism's Tcl Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Dictionary Iteration

The [Loops][loops] concept introduced `foreach` for repeating a script.
The [Dictionaries][dictionaries] concept introduced key-value mappings.
Tcl has three commands for working through a dictionary pair by pair.
`dict for` runs a script for each pair.
`dict map` does the same and also builds a new dictionary from the results.
`dict filter` builds a new dictionary containing only the pairs you want to keep.

`dict for` and `dict map` take three arguments.
The first is a list of two variable names in braces.
The second is a dictionary value.
The third is a body script in braces.
For each pair, in insertion order, Tcl assigns the key to the first variable and the value to the second, then runs the body.
Unlike `dict for`, `dict map` uses what the body returns.
The value of the last command becomes the new value for that key in the returned dictionary:

```tcl
set prices [dict create apple 1.50 banana 0.80]

dict for {item price} $prices {
    puts "$item: $price"
}
# => apple: 1.50
# => banana: 0.80

set doubled [dict map {item price} $prices {
    expr {$price * 2}
}]
puts $doubled
# => apple 3.0 banana 1.6
```

### Skipping and Stopping

As in other loops, `continue` skips the rest of the current iteration and `break` stops the loop:

```tcl
set stock [dict create apples 5 oranges 0 pears 8]

dict for {item qty} $stock {
    if {$qty == 0} {
        continue
    }
    puts "$item: $qty"
}
# => apples: 5
# => pears: 8

dict for {item qty} $stock {
    if {$qty == 0} {
        break
    }
    puts "$item: $qty"
}
# => apples: 5
```

### Filtering (`dict filter`)

`dict filter dictionaryValue script {keyVar valueVar} body` runs the body for each pair and returns a new dictionary with only the pairs for which the body returns a true value (such as the `1` from a true `expr` comparison):

```tcl
set minimum 1
puts [dict filter $stock script {item qty} {expr {$qty >= $minimum}}]
# => apples 5 pears 8
```

The word `script` is literal: it selects this form of `dict filter`.
The body can use variables from the surrounding code, such as `minimum`.

`dict filter` also has `key` and `value` forms (`dict filter dictionaryValue key pattern ...` and `dict filter dictionaryValue value pattern ...`).
Rather than running a loop body, those forms select pairs by matching keys or values against a glob (wildcard) pattern.

[loops]: https://exercism.org/tracks/tcl/concepts/loops
[dictionaries]: https://exercism.org/tracks/tcl/concepts/dictionaries

## Instructions

In this exercise, you are helping an arcade run its weekly events using its score board.
You will format the board, hand out a Monday bonus, announce who is still playing, find a player who needs encouragement, and show off the leaders.

Each procedure below takes a score board dictionary, which maps player names to scores.

## 1. Format the score board

Implement `formatBoard`, which takes a `board` and returns a list of `"player: score"` strings in the board's insertion order.

```tcl
formatBoard {{The Best Ever} 1000000 Ada 2500}
# => {The Best Ever: 1000000} {Ada: 2500}
```

## 2. Apply a Monday bonus

Implement `applyMondayBonus`, which takes a `board` and returns a new board where every player's score is increased by `100`.

```tcl
applyMondayBonus {{The Best Ever} 1000000 Ada 2500}
# => {The Best Ever} 1000100 Ada 2600
```

## 3. List active players

Implement `activePlayers`, which takes a `board` and returns a list of the names of players whose score is not `0`, in insertion order.

```tcl
activePlayers {Ada 2500 Grace 0 Linus 100}
# => Ada Linus
```

## 4. Find the first player below a minimum

Implement `firstPlayerBelow`, which takes a `board` and a `minimum` score.
It returns the name of the first player, in insertion order, whose score is below `minimum`, or an empty string if there is no such player.

```tcl
firstPlayerBelow {Ada 2500 Grace 400 Linus 100} 500
# => Grace

firstPlayerBelow {Ada 2500 Grace 400} 100
# => ""
```

## 5. Keep the top players

Implement `topPlayers`, which takes a `board` and a `minimum` score.
It returns a new board containing only the players whose score is at least `minimum`.

```tcl
topPlayers {Ada 2500 Grace 400 Linus 100} 400
# => Ada 2500 Grace 400
```

## Source

### Created by

- @glennj