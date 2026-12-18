# Vehicle Purchase

Welcome to Vehicle Purchase on Exercism's Bash Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Conditionals

### Truthiness in bash

Bash does not have the concept of Boolean values.
There are strings and numbers, and arrays of strings or numbers.
So how do conditional commands deal with true and false?

### Exit Status

Commands produce an _exit status_ when they end.
An exit status is an integer between 0 and 255 inclusive.
Bash considers a **zero** exit status to represent _success_.
Any other exit status represents _failure_.

This applies to all commands, including bash builtin commands, keywords, and functions.

### The `if` Command

The basic syntax of the `if` command is

```bash
if CONDITIONAL_COMMANDS; then TRUE_COMMANDS; else FALSE_COMMANDS; fi
```

It starts with `if`; the condition commands are separated from the "success" commands by `then`; and it is terminated with `fi`.
The `else` clause is optional.

CONDITIONAL_COMMANDS can be a single command or it can be a [list of commands][command-list].

The CONDITIONAL_COMMANDS are executed, and

* if the exit status is zero (success), then the TRUE_COMMANDS are executed.
* if the exit status is non-zero (failure), then the FALSE_COMMANDS are executed, if they are present.

Cascading branches can be given with `elif`
```bash
if CONDITIONAL_COMMANDS; then
    TRUE_COMMANDS
elif CONDITIONAL_COMMANDS_2; then
    TRUE_COMMANDS_2
# more elif branches ...
else
    FALSE_COMMANDS
fi
```

There must be a semicolon or a newline before the `then`, `elif`, `else` and `fi` words.

~~~~exercism/note
The accepted style is to "cuddle" `then`: put `; then` on the same line as `if` and `elif`, as in the example above.
Bash also accepts `then` on a line of its own, but you will see that less often.
(See the [Google Shell Style Guide][goog-control].)

[goog-control]: https://google.github.io/styleguide/shellguide.html#s5.4-control-flow
~~~~

To emphasize: it is the **exit status** of the conditional commands that controls the flow.
As an example, `grep` returns 0 if a match is found, and 1 if a match is not found.
The `-q` option suppresses output, only producing the exit status.

```bash
if grep -q "my pattern" my_file; then
    echo "the pattern is found in the file"
fi
```

### The `[` and `test` Commands

~~~~exercism/note
Prefer `[[`, described in the next section, when you write conditional expressions in bash.
You still need to recognize `[` and `test`, because you will see them in other scripts.
~~~~

There is no special syntax around the CONDITIONAL_COMMANDS.
You may be used to seeing if statements that look like this:

```bash
if [ "$password" = "secure" ]; then
    echo "Welcome!"
fi
```

`[` is not special syntax.
It is a _command_ that evaluates the conditional expression and exits with a success/failure status.
Like all commands, whitespace is **required** between it and its arguments.

`[` is actually a synonym for the `test` command.
They are exactly the same, except that the last argument to `[` _must_ be `]`.

#### Conditional Expressions

Within `[` and `]`, you write a conditional expression.
Some typical conditional expressions include:

```bash
[ -f "$filename" ]             # file operations
[ "$string1" = "$string2" ]    # string comparisons
[ "$num1" -eq "$num2" ]        # arithmetic comparisons
```

There are many more operations available; they are listed in the [Bash Conditional Expressions][cond-expr] section of the manual.

~~~~exercism/note
In the examples above, notice that all the variables are quoted.
The `test` and `[` commands are plain commands, where the arguments are subject to word splitting and filename expansion like any other command.

This is important to point out because conditional expressions are evaluated differently based on _how many arguments_ you provide:

* 0 arguments: the exit status is non-zero (failure)
* 1 argument: the exit status is zero (success) if the argument is not empty, non-zero if it is empty.
* 2 arguments: the first argument must be a unary operator (such as `[ -z "$name" ]`), or a `!` (negating the status of the 1-argument test)
* and [more][test].

You can get unexpected results if you forget to quote:

```bash
str=""

# this prints "empty"
if [ -n "$str" ]; then echo "not empty"; else echo "empty"; fi

# leaving the variable unquoted results in incorrect "not empty" output
if [ -n $str ]; then echo "not empty"; else echo "empty"; fi
```

[test]: https://www.gnu.org/software/bash/manual/bash.html#index-test
~~~~

### The `[[` Keyword

The [`[[...]]` conditional construct][cond-construct] is not a _command_, it is a **keyword**.
This means that, although it is handled like any other command, it has special parsing rules.
What's special about `[[` is that the variables expanded within it are **not** subject to word splitting or filename expansion.
That means this command acts as you expect, even without quoting.

```bash
if [[ -n $str ]]; then echo "not empty"; else echo "empty"; fi
```

`[[` supports all the conditional expressions that `test` and `[` can handle.
In addition, `[[` provides

* the `=~` regular-expression matching operator,
* `==` and `!=` compare strings. An unquoted right-hand side is treated as a glob pattern; quote it to match it literally,
* `&&` and `||` as logical operators (special parsing rule),
* `<` and `>` as "bare" string comparison operators (special parsing rule: because these are redirection symbols, in `[` they must be escaped).

```bash
[[ $name == "Alice" ]]    # string equality
[[ $name == A* ]]         # pattern: starts with "A"
```

It is widely held that these special features offer so much benefit that `[[` should be used exclusively.
(For example, the [Google Shell Style Guide][goog-test].)

### Arithmetic Conditional

The arithmetic conditional is performed within double parentheses _without_ the leading `$`:

```bash
(( expression ))
```

This does not expand to the result of the expression.
However it produces an _exit status_.

* The exit status is 0 (success) if the expression's result is **non-zero**.
* The exit status is 1 (failure) if the expression's result is **zero**.

~~~~exercism/note
Inside `((` bash uses the same sense of true/false as the C language: zero is false, non-zero is true.
**This is the opposite of how bash evaluates exit statuses!**
~~~~

This syntax is typically used as the COMMAND part of an `if` statement or a [`while` loop][looping-while].

```bash
if (( x == y - 1 )); then ...
while (( y > 0 )); do ...
```

### The `case` Command

[`case`][case] is another control flow command.
It is like a "switch" statement in other languages.

```bash
case WORD in [PATTERN [| PATTERN]...) COMMANDS ;;]... esac
```

The WORD is matched against each PATTERN.
When one matches, the COMMANDS are executed.

```bash
read -p "Guess the secret word: " word
case "$word" in
    secret) echo "Yes, you guessed it!" ;;
    ??????) echo "That's the right number of letters." ;;
    s*)     echo "You guessed the first letter." ;;
    *)      echo "Not even close! Try again." ;;
esac
```

Each COMMANDS clause must end with **two** semicolons, `;;`.

~~~~exercism/note
1. There are alternatives that provide functionality for fall-through command execution, and for pattern matching to continue.
   Check [the manual][case] for details.
2. Recall that we talked about patterns in the [Filename Expansion][glob] section of the Quoting concept.

[case]: https://www.gnu.org/software/bash/manual/bash.html#index-case
[glob]: https://exercism.org/tracks/bash/concepts/quoting#h-filename-expansion
~~~~

[command-list]: https://www.gnu.org/software/bash/manual/bash.html#Lists
[if]: https://www.gnu.org/software/bash/manual/bash.html#index-if
[case]: https://www.gnu.org/software/bash/manual/bash.html#index-case
[cond-expr]: https://www.gnu.org/software/bash/manual/bash.html#Bash-Conditional-Expressions
[cond-construct]: https://www.gnu.org/software/bash/manual/bash.html#index-_005b_005b
[looping-while]: https://exercism.org/tracks/bash/concepts/looping#h-while-loops
[goog-test]: https://google.github.io/styleguide/shellguide.html#s6.3-tests

## Instructions

In this exercise, you will write some code to help you prepare to buy a vehicle.

You have three tasks: determine if you will need a license; choose between two vehicles; and estimate the acceptable price for a used vehicle.
Each task adds to the same script, so preserve the output from the previous tasks.
Do not print anything other than the requested output.

The script accepts five command-line arguments:

1. the kind of vehicle, such as `car` or `bike`.
2. the first vehicle you are considering.
3. the second vehicle you are considering.
4. the original price of the vehicle, as a whole number.
5. the age of the vehicle in years, as a whole number.

Run the script with:

```bash
bash vehicle_purchase.sh car 'Wuling Hongguang' 'Toyota Corolla' 1000 5
```

## 1. Determine if you will need a license

Some kinds of vehicles require a license to operate them.
Assume only the kinds `car` and `truck` require a license; everything else can be operated without a license.

The kind of vehicle is given as the first argument.
Print `License needed for KIND: yes` or `License needed for KIND: no`, with `KIND` replaced by that argument.

```text
$ bash vehicle_purchase.sh car 'Wuling Hongguang' 'Toyota Corolla' 1000 5
License needed for car: yes
```

## 2. Choose between two potential vehicles to buy

You have evaluated your options of available vehicles.
You managed to narrow it down to two options but you need help making the final decision.
The decision is the option that comes first in dictionary order.

Print the decision as a sentence.
For the arguments `'Wuling Hongguang' 'Toyota Corolla'`:

```text
$ bash vehicle_purchase.sh car 'Wuling Hongguang' 'Toyota Corolla' 1000 5
License needed for car: yes
Toyota Corolla is clearly the better choice.
```

## 3. Calculate an estimation for the price of a used vehicle

Now that you have made your decision, you want to make sure you get a fair price at the dealership.
Since you are interested in buying a used vehicle, the price depends on how old the vehicle is.
For a rough estimate, assume:

- if the vehicle is less than 3 years old, it costs 80% of the original price it had when it was brand new.
- if it is more than 10 years old, it costs 50%.
- if the vehicle is at least 3 years old but not older than 10 years, it costs 70% of the original price.

~~~~exercism/note
Bash cannot do floating point math, so you can't multiply by a decimal such as `0.3`.
Express each percentage with an integer arithmetic expression instead: 30% of `x` is `$(( x * 30 / 100 ))`.
Multiply before you divide.
Integer division discards the remainder, so if you divide 30 by 100 first, you get 0, and the price comes out as 0 too.
~~~~

Print the estimated price.
For an original price of `1000` and an age of `5`:

```text
$ bash vehicle_purchase.sh car 'Wuling Hongguang' 'Toyota Corolla' 1000 5
License needed for car: yes
Toyota Corolla is clearly the better choice.
Estimated price: 700
```

## Source

### Created by

- @glennj