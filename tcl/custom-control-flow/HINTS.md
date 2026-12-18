# Hints

## General

- Always pass an explicit stack level (`1`) to `uplevel` and `upvar` so caller scripts or variable names starting with digits are not misinterpreted as levels.
- To capture both the result and return options from `uplevel`, use `set code [catch {uplevel 1 $body} result opts]`.
- When propagating `return` (`2`), `break` (`3`), or `continue` (`4`) across a wrapper procedure boundary, increment `-level` in `$opts` with `dict incr opts -level` before calling `return -options $opts $result`.
- See the [uplevel manual page][uplevel-man], [return manual page][return-man], and [tailcall manual page][tailcall-man] for full details.

## 1. Run a block with temporary state

- Link `varName` in the caller's frame using `upvar 1 $varName target`.
- Check `info exists target` before overwriting `target` so you know whether to restore the old value or `unset` it afterward.
- Restore or unset `target` after evaluating `body` with `catch` and `uplevel`, before propagating the result and status code.
- Make sure non-zero status codes (`error`, `return`, `break`, `continue`) propagate to the caller by incrementing `-level` in the result options.

## 2. Retry a failing block

- Check `$maxAttempts < 1` at the start and raise an error with `error "maxAttempts must be at least 1"`.
- Inside the attempt loop, inspect `$code` from `catch {uplevel 1 $body} result opts`:
  - Code `0` (`ok`) returns `$result` immediately.
  - Code `1` (`error`) continues the loop unless it was the final attempt, in which case `return -options $opts $result` re-throws the error.
  - Any other code (`2`, `3`, `4`) should increment `-level` in `$opts` and propagate via `return -options $opts $result`.

## 3. Implement a post-test `repeat_until` loop

- Wrap the loop in `while {1}` and evaluate `body` with `catch {uplevel 1 $body} result opts`.
- On code `3` (`break`), `break` out of the `while {1}` loop.
- On code `0` (`ok`) or `4` (`continue`), proceed to evaluate `condition` in the caller's frame using `uplevel 1 [list expr $condition]`.
- On any other code (`1` or `2`), increment `-level` in `$opts` and propagate with `return -options $opts $result`.

## 4. Compute a tail-recursive sum with `tailcall`

- Handle the base case first by returning the accumulator when `n` is `0` or less.
- For the recursive step, use `tailcall` to invoke `sum_tail` with `n - 1` and the updated accumulator.

[uplevel-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/uplevel.html
[return-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/return.html
[tailcall-man]: https://www.tcl-lang.org/man/tcl9.0/TclCmd/tailcall.html