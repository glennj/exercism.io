# Hints

## General

- Review the `booleans` concept introduction for `not`, `and`, `or`, `or=`, and MoonScript/Lua truthiness rules.
- Export all five functions in the module table returned at the bottom of `annalyns_infiltration.moon`.
- See the [MoonScript Language Reference][moonscript-ref] and the [Lua 5.5 logical operators reference][lua-logical] for details on boolean expressions and precedence.

## 1. Check if a fast attack can be made

- Use the unary `not` operator on `knight_is_awake` to return `true` when the knight is sleeping.

## 2. Check if the group can be spied upon

- Combine the three awake flags with `or` so the expression evaluates to `true` when at least one character is awake.

## 3. Check if the prisoner can be signalled

- Combine `prisoner_is_awake` and `not archer_is_awake` with `and`.

## 4. Check if the prisoner can be freed

- Notice that the archer must be sleeping (`not archer_is_awake`) in both rescue paths.
- Use parentheses `(...)` to group the two conditions combined with `or` so operator precedence is explicit.

## 5. Determine the mission codename

- Use the `or=` update operator on `codename` with the fallback `"Operation Dawn"`, then return `codename` on the final line of the function.
- Remember that `=` and `or=` assignments do not return a value in MoonScript, so the final line of the function must be `codename`.
- Because `""` is truthy in MoonScript and Lua, `or=` leaves `""` unchanged while replacing `nil` and `false`.

[moonscript-ref]: https://moonscript.org/reference/
[lua-logical]: https://www.lua.org/manual/5.5/manual.html#3.4.5