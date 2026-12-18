# Ghost Gobble Arcade Game

Welcome to Ghost Gobble Arcade Game on Exercism's Bash Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Functions

Many Bash scripts are written in a strictly imperative style: execute one command, then execute another command, and so on.
Sometimes you need to group together a sequence of commands that conceptually perform a single purpose.
This is where _functions_ come in.

### Defining a Function

You define a function like this:

```bash
my_function () {
    COMMANDS
}
```

The empty set of parentheses simply denotes that you are defining a function.
Nothing goes inside them.

### Function Parameters

Functions, once defined, act like any other command (builtin or not).
Like any command, you can provide _arguments_ to your functions.
Inside the functions, you access the arguments using the _positional parameters_, `$1`, `$2`, etc.
(Recall, we learned about positional parameters in the [Variables][variables] concept.)

~~~~exercism/advanced
The special parameter `$0` is not changed inside a function; it is still the name of the executing script.
The currently executing function can access its name with the `$FUNCNAME` variable.

See [3.4.2 Special Parameters][special] in the manual.

[special]: https://www.gnu.org/software/bash/manual/bash.html#Special-Parameters
~~~~

### Variables

You can define variables inside a function.
If you declare the variables with the `local` command, the _scope_ of the variable is limited to the current function (and to any functions called by it).
Otherwise, the variable is placed in the _global scope_.

Local variables can have the same name as a global variable.
In that case, the local variable "shadows" the global variable.
For instance, a local variable declared in a function hides a global variable of the same name: references and assignments refer to the local variable, leaving the global variable unmodified.
When the function returns, the global variable is once again visible.

```bash
x=5

myfunc () {
    local x=100
    echo "in my function, $x == 100"
}

echo "in the global scope, $x == 5"

myfunc

echo "back in the global scope, $x == 5"
```

This outputs

```none
in the global scope, 5 == 5
in my function, 100 == 100
back in the global scope, 5 == 5
```

Inside a function, you can access variables from the _caller_'s scope.
That means you can use global variables, as well as local variables that were declared in the caller (or in some function that calls the caller).

~~~~exercism/advanced
Technically, "global" is not the right word to use.
To expand a variable in a function, Bash will traverse up the call stack, as far as the global scope, to find a function where that variable name has been declared.

This example is adapted from the [Shell Functions][man-funcs] section of the manual:

```bash
func1() {
    local var='func1 local'
    func2
}

func2() {
    echo "In func2, var = $var"
}

var=global
func1
func2
```

The output is:

```none
In func2, var = func1 local
In func2, var = global
```

Similarly, _assigning_ a value to a variable will assign it _in the scope where it was declared_.
This "action at a distance" can create hard-to-follow code, as it is not always obvious where a variable was assigned a value.

[man-funcs]: https://www.gnu.org/software/bash/manual/bash.html#Shell-Functions
~~~~

~~~~exercism/advanced
The call stack can be examined using [the `FUNCNAME` array variable][funcname].

[funcname]: https://www.gnu.org/software/bash/manual/bash.html#index-FUNCNAME
~~~~

### Return Values

A function, like any command, has an _exit status_.
By default, the status of a function is the exit status of the _last command executed_.

You can use the `return` command to return from a function with a specific exit status.

```bash
check_password () {
    if [[ $1 == "secret" ]]; then
        return 0
    else
        return 1
    fi
}

read -sp "Enter your password: " pass

if check_password "$pass"; then
    echo "Correct!"
else
    echo "Wrong password."
fi
```

Using `return` with no arguments returns the status of the last command executed.

~~~~exercism/note
Note that the `check_password` function can be simplified to:

```bash
check_password () { [[ $1 == "secret" ]]; }
```

1. The `[[...]]` conditional construct has an exit status: `0` for "true", `1` for "false.
2. The `{...}` grouping construct must have either a newline or a semicolon before the ending brace.
~~~~

### Function Output

The return status of a function is just a number.
How can a function produce output?

Your function can print to standard output.
Use the familiar _command substitution_ to capture it:

```bash
d6 () { echo "$(( 1 + RANDOM % 6 ))"; }

die=$( d6 )
echo "You rolled a $die."
```

#### Using Both the Output and the Status

The exit status of a function is available to use even when you are capturing the output.

```bash
roll () {
    local n=$1
    if (( 4 <= n && n <= 20 )); then
        echo "$(( 1 + RANDOM % n ))"  # exit status is 0
    else
        return 1
    fi
}

read -p "How many faces does your die have? " faces
if die=$( roll "$faces" ); then
    echo "You rolled a $die."
else
    echo "I can't roll a die with $faces faces."
fi
```

### Recursion

Functions can call themselves recursively.
By default, there is no limit to the depth of recursion.

An example:

```bash
fibonacci() {
    local n=$1
    if (( n <= 1 )); then
        echo "1"
    else
        local a=$(fibonacci "$(( n - 1 ))")
        local b=$(fibonacci "$(( n - 2 ))")
        echo "$(( a + b ))"
    fi
}

for i in {1..10}; do fibonacci "$i"; done
# => 1
# => 2
# => 3
# => 5
# => 8
# => 13
# => 21
# => 34
# => 55
# => 89
```

~~~~exercism/advanced
The recursion depth can be controlled with [the `FUNCNEST` variable][funcnest].

```bash
bash -c '
    recur() {
        echo $1
        recur $(($1 + 1))
    }
    FUNCNEST=5
    recur 1
'
```

```none
1
2
3
4
5
environment: line 1: recur: maximum function nesting level exceeded (5)
```

[funcnest]: https://www.gnu.org/software/bash/manual/bash.html#index-FUNCNEST
~~~~

[variables]: https://exercism.org/tracks/bash/concepts/variables

## Instructions

You are writing the rules for an arcade game in which Pac-Man gobbles dots while being chased by ghosts.

Write one function for each task, all in the same script.
The script you are given runs the function named by its first argument, and passes it the remaining arguments.

In tasks 1 to 4, each function answers a yes-or-no question.
Its arguments are each either `true` or `false`.
The function answers with its _exit status_: 0 means yes, and 1 means no.
It must not print anything.

## 1. Eat a ghost

Write the function `eat_ghost`.
Its arguments are whether a power pellet is active, and whether Pac-Man is touching a ghost.
Pac-Man can eat a ghost if a power pellet is active and Pac-Man is touching a ghost.

```text
$ bash ghost_gobble_arcade_game.sh eat_ghost false true
$ echo $?
1
```

## 2. Score points

Write the function `scored`.
Its arguments are whether Pac-Man is touching a power pellet, and whether Pac-Man is touching a dot.
Pac-Man scores if touching a power pellet or a dot.

```text
$ bash ghost_gobble_arcade_game.sh scored true false
$ echo $?
0
```

## 3. Lose the game

Write the function `lost`.
Its arguments are the same as for `eat_ghost`.
Pac-Man loses if touching a ghost that cannot be eaten.
Use your `eat_ghost` function.

```text
$ bash ghost_gobble_arcade_game.sh lost false true
$ echo $?
0
```

## 4. Win the game

Write the function `won`.
Its arguments are whether all the dots have been eaten, whether a power pellet is active, and whether Pac-Man is touching a ghost.
Pac-Man wins if all the dots have been eaten and the game is not lost.
Use your `lost` function.

```text
$ bash ghost_gobble_arcade_game.sh won true false true
$ echo $?
1
```

## 5. Count the points

Write the function `points`.
Each argument is something that Pac-Man ate, and there may be any number of them, including none.

| Argument | Points |
| -------- | ------ |
| `dot`    | 10     |
| `pellet` | 50     |
| `ghost`  | 200    |

Print the total number of points.
Declare the variables of your function as local.

```text
$ bash ghost_gobble_arcade_game.sh points dot dot ghost
220
```

## 6. Show the scoreboard

Write the function `scoreboard`.
Its arguments are the same as for `points`.
Print `Score: ` followed by the total number of points.
Capture the output of your `points` function to get the total.

```text
$ bash ghost_gobble_arcade_game.sh scoreboard dot pellet
Score: 60
```

## Source

### Created by

- @glennj