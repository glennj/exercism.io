# Help

## Running the tests

Each exercise contains a test file.
Because Exercism promotes [Test-Driven Development][tdd], the tests *are* the requirements.
Make sure to read the tests to understand how your program will be invoked, and what output is expected.

Testing on the MoonScript track is exactly like [testing on the Lua track][lua-tests].
From an exercise directory, enter:

```console
$ busted
```

## Pending tests

This track follows Exercism's [Test-Driven Development][tdd] methodology.
You are given a complete test suite, but only the first test is "active".

To enable the tests, change a test's command from `pending` to `it`.

For those of you that like to run all the tests all the time, you can use a command-line tool to change them all at once.
Here's an example using perl (which is installed just about everywhere):

```console
$ perl -i -pe 's/^\s+\Kpending\b/it/' two_fer_spec.moon
```

When you are working in the online editor, the test runner will automatically run all the tests.

## Debugging

You can add `print` statements to your solution to debug your code.
Printing a table directly with `print` only displays its type and memory address (for example, `table: 0x...`).
To inspect the contents of a table, import `p` from the `moon` module:

```moonscript
import p from require 'moon'

p my_complex_table
```

## Using LuaRocks

Lua by itself is a very small language.
[LuaRocks][luarocks] is the package manager for Lua modules.

You are free to use any module in your solutions, but not all of them will be available in the online test-runner.
The test-runner provides these:

**Already available as `busted` dependencies**

* [penlight][penlight-home]
* [dkjson][dkjson-home]

**Already available as MoonScript dependencies**

* [LPeg][lpeg-home]
* [LuaFileSystem][lfs-home]

**Datetime**

* [date][date-home]
* [lua-tz][lua-tz-home]
* [luatz][luatz-home]


[lua-tests]: https://exercism.org/docs/tracks/lua/tests
[tdd]: https://exercism.org/docs/using/solving-exercises/tdd
[luarocks]: https://luarocks.org/
[penlight-home]: https://lunarmodules.github.io/Penlight/
[dkjson-home]: https://dkolf.de/dkjson-lua/
[lpeg-home]: https://www.inf.puc-rio.br/~roberto/lpeg/lpeg.html
[lfs-home]: https://lunarmodules.github.io/luafilesystem/
[date-home]: https://github.com/Tieske/date
[lua-tz-home]: https://github.com/anaef/lua-tz
[luatz-home]: https://github.com/daurnimator/luatz

## Submitting your solution

You can submit your solution using the `exercism submit annalyns_infiltration.moon` command.
This command will upload your solution to the Exercism website and print the solution page's URL.

It's possible to submit an incomplete solution which allows you to:

- See how others have completed the exercise
- Request help from a mentor

## Need to get help?

If you'd like help solving the exercise, check the following pages:

- The [MoonScript track's documentation](https://exercism.org/docs/tracks/moonscript)
- The [MoonScript track's programming category on the forum](https://exercism.org/forum/search?q=track:moonscript)
- [Exercism's programming category on the forum](https://exercism.org/forum/programming)
- The [Frequently Asked Questions](https://exercism.org/docs/using/faqs)

Should those resources not suffice, you could submit your (incomplete) solution to request mentoring.

If you're having trouble, try these resources:

- [Learning Resources](https://moonscript.org/#learning) on the MoonScript website.
- The [`moonscript` channel](https://discord.com/channels/454435414044966913/454435533792346142) on the MoonScript Discord.
- The [`get-help` channel](https://discord.com/channels/854117591135027261/1082698079163134073) on Exercism's Discord.

Make sure you read the [installation instructions](https://exercism.org/docs/tracks/moonscript/installation) so you are set up correctly.