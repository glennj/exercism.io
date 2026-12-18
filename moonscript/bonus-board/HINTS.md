# Hints

## General

- Every function in this exercise can be implemented using a `{key_expr, val_expr for ...}` table comprehension without mutating the input table.
- See the [MoonScript comprehensions reference][moonscript-comp] and the [Lua `pairs` reference][lua-pairs] for details.

## 1. Apply a score multiplier

- Iterate over `scores` using `pairs scores` inside a `{...}` table comprehension and multiply each score by `factor`.

## 2. Filter top scorers

- Add a `when` guard after `in pairs scores` to include only entries where the score is `>= min_score`.

## 3. Index eligible players into a lookup table

- Iterate over `*players` inside a `{...}` table comprehension, using each player name as the key and `true` as the value.

## 4. Award bonuses to eligible players

- Build a lookup table of `eligible_players` first (or reuse `index_players`).
- Then iterate over `pairs scores` in a table comprehension and use an inline `if ... then ... else ...` expression for the new score.

## 5. Invert a player-to-badge mapping

- Iterate over `pairs player_badges` and swap the key and value expressions before `for`.

[moonscript-comp]: https://moonscript.org/reference/#the-language/comprehensions
[lua-pairs]: https://www.lua.org/manual/5.5/manual.html#pdf-pairs