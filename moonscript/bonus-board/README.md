# Bonus Board

Welcome to Bonus Board on Exercism's MoonScript Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Table Comprehensions

MoonScript **table comprehensions** build a new key-value table in a single expression wrapped in curly braces (`{...}`).
Inside the braces, provide both a key expression and a value expression separated by a comma before the `for` clause: `{key_expr, val_expr for ...}`.

### Iterating key-value tables with `pairs`

Use Lua's `pairs(tbl)` iterator inside a table comprehension to loop over every key-value pair in a table:

```moonscript
prices = {apple: 2, banana: 1, cherry: 5}
doubled = {item, cost * 2 for item, cost in pairs prices}
-- {apple: 4, banana: 2, cherry: 10}
```

Because Lua hash tables do not preserve insertion order, `pairs` yields entries in an unspecified order.

### Filtering with `when`

Add a `when condition` clause at the end of a `for` clause to include only entries where `condition` is truthy:

```moonscript
scores = {alice: 92, bob: 58, carol: 85}
passing = {name, score for name, score in pairs scores when score >= 70}
-- {alice: 92, carol: 85}
```

### Inverting keys and values

Swap the key and value expressions to invert a mapping:

```moonscript
codes = {red: 1, green: 2, blue: 3}
by_code = {code, name for name, code in pairs codes}
-- {[1]: "red", [2]: "green", [3]: "blue"}
```

### Indexing sequences into lookup tables

A table comprehension can iterate over a sequence with `*seq` (or a numeric range) and produce a key-value lookup table:

```moonscript
allowed = {"read", "write", "admin"}
lookup = {role, true for role in *allowed}
-- {read: true, write: true, admin: true}
```

This turns repeated membership checks into constant-time `lookup[role]` lookups instead of scanning the sequence with a loop.

## Instructions

In this exercise, you will build scoreboard helpers for an arcade tournament's **Bonus Board**.
Each function takes player score tables or sequences and returns a new table without mutating its inputs.

## 1. Apply a score multiplier

Implement `apply_multiplier(scores, factor)`, which takes a table mapping player names to numeric scores and a numeric `factor`.
Return a new table with every player's score multiplied by `factor`:

```moonscript
apply_multiplier {alice: 10, bob: 25}, 3
-- {alice: 30, bob: 75}
```

## 2. Filter top scorers

Implement `top_scorers(scores, min_score)`, which returns a new table containing only the players whose score is at least `min_score` (`>= min_score`):

```moonscript
top_scorers {alice: 92, bob: 58, dave: 70}, 70
-- {alice: 92, dave: 70}
```

## 3. Index eligible players into a lookup table

Implement `index_players(players)`, which takes a sequence of player names and returns a lookup table mapping each player name to `true`:

```moonscript
index_players {"alice", "carol"}
-- {alice: true, carol: true}
```

## 4. Award bonuses to eligible players

Implement `award_bonuses(scores, eligible_players, bonus)`, which takes a `scores` table, a sequence `eligible_players` of player names, and a numeric `bonus`.
Return a new score table where every player in `scores` who appears in `eligible_players` has `bonus` added to their score, while other players keep their original score:

```moonscript
award_bonuses {alice: 100, bob: 80, carol: 90}, {"alice", "carol"}, 15
-- {alice: 115, bob: 80, carol: 105}
```

## 5. Invert a player-to-badge mapping

Implement `invert_badges(player_badges)`, which takes a table mapping unique player names to unique badge names and returns a new table mapping each badge name back to its player name:

```moonscript
invert_badges {alice: "gold", bob: "silver"}
-- {gold: "alice", silver: "bob"}
```

## Source

### Created by

- @glennj