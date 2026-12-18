# Elyses Enchantments

Welcome to Elyses Enchantments on Exercism's Bash Track.
If you need help running the tests or submitting your code, check out `HELP.md`.
If you get stuck on the exercise, check out `HINTS.md`, but try and solve it without using those first :)

## Introduction

## Arrays

Bash provides two types of parameters: "scalar" values and arrays.
A scalar value can be a string or a number; it represents a single "thing".

Most of the time, scalar values are sufficient to contain your data.
Sometimes, you need to store a list of scalar values.
In this case you will use an _array_.

There are two kinds of arrays:

* Numerically-indexed arrays map an integer key to a string value.
  (Other languages might call this a "list" or a "sequence".)
* Associative arrays map a string key to a string value.
  (Other languages might call this a "map" or a "dictionary".)

This document covers numerically-indexed arrays (hereafter simply known as "arrays").
Associative arrays will be discussed later.

~~~~exercism/caution
Bash arrays can _only_ store scalar values.
There is no ability to create a two-dimensional array (array of arrays).
~~~~

### Declaring and Initializing an Array Variable

You can initialize an array by assigning a parenthesized list of elements (possibly empty) to a variable.

```bash
myarray=("one" "two" "three")
```

As is the case with every variable assignment, there must be no spaces around the equal sign.

Note that there are no comma separators between the elements; it is a whitespace-separated list of strings.

In fact, the amount of whitespace inside the parentheses is completely arbitrary.
Newlines are allowed; use as many as you want to improve readability.

```bash
myarray=(
    "first element"
    "second element"
    "this is the last element"
)
```

Assigning a list of strings to an array variable in this manner will store the first string at **index zero**, the next string at index one, the next at index two, and so on.

Bash arrays do not need to use consecutive indices.
A "sparse array" is one with gaps in its indices: some positions have a value, and the positions between or before them do not exist at all.
A missing element is not the same as an element holding an empty string.
It is possible to initialize a sparse array by specifying the indices you need.

```bash
raindrops=([3]="Pling" [5]="Plang" [7]="Plong")
```

This array has only three elements, at indices 3, 5 and 7.
There are no elements at indices 0, 1, 2, 4 or 6, so `"${#raindrops[@]}"` (the number of elements) is 3, not 8.

~~~~exercism/note
To reiterate: array indices are zero-based.
This snippet outputs "one":

```bash
myarray=("one" "two" "three")
echo "${myarray[0]}"
# => one
```
~~~~

You can use the `declare` (or `local` inside a function) command to specify that a variable will hold an array.

```bash
declare -a myarray
```

It is more idiomatic to just assign a (perhaps empty) parenthesized list to initialize the variable.

### Accessing Elements of an Array

As you saw in the note above, the syntax to access an array element is `${myarray[index]}`.
The index is given in square brackets.
The curly braces are required.

~~~~exercism/note
For numerically-indexed arrays, the index is an arithmetic expression.
The Bash manual [states][arithmetic]:

> Within an arithmetic expression, shell variables may also be referenced by name without using the parameter expansion syntax.

This means that the `$` is not required for "simple" variable expansion.
You can access elements like this, which is a bit easier to read:

```bash
i=5
echo "${myarray[i]}"
# ..............^
```

[arithmetic]: https://www.gnu.org/software/bash/manual/bash.html#Shell-Arithmetic
~~~~

If the given index does not exist in the array, the result of the expansion is **an empty string**, not an error.

#### Checking whether an Element Exists

To check whether an element exists, use the `-v` test in a conditional command (see the [Conditionals][conditionals] concept).
This distinguishes a missing element from an element that holds an empty string.

```bash
myarray=(one "" three)

if [[ -v myarray[1] ]]; then
    echo "index 1 is set"
else
    echo "index 1 is not set"
fi
# => index 1 is set

if [[ -v myarray[5] ]]; then
    echo "index 5 is set"
else
    echo "index 5 is not set"
fi
# => index 5 is not set
```

### Assigning to an Array

To assign to a particular array entry, use this syntax:

```bash
myarray[10]="hello"
```

To _append_ to an array, use the `+=` concatenating-assignment operator, and use parentheses:

```bash
myarray+=("new element 1" "new element 2")
```

### Removing an Element

To remove an element, use the `unset` command.
Quote the argument so the shell does not try to expand the brackets as a filename pattern.

```bash
myarray=(x y z)
unset 'myarray[1]'
declare -p myarray
# => declare -a myarray=([0]="x" [2]="z")
```

The remaining elements are **not** renumbered.
Removing an element from the middle leaves a gap, so the array becomes a sparse array.
The length is now 2, but the indices are 0 and 2.

To remove the entire array, give `unset` the name without brackets: `unset myarray`.

### Iterating over an Array

You will typically need to iterate over the _values_ of an array.
Use a for loop (discussed in the [Looping][looping] concept):

```bash
myarray=("one" "two" "three")
for value in "${myarray[@]}"; do
    echo "$value"
done
```

Note the special syntax to expand the array: `"${myarray[@]}"`
This form of parameter expansion substitutes the array values as separate words.
It is somewhat equivalent to:

```bash
for value in "${myarray[0]}" "${myarray[1]}" ... "${myarray[n]}"
```

The `"${myarray[@]}"` form works with sparse arrays, expanding to only defined values.

This special expansion, where the index is an "at sign" (`@`), is **only special within double quotes**.

#### Other Special Parameter Expansions

Here is more special syntax that we use for iterating over an array.
These are described in the manual in [Shell Parameter Expansion][man-expn].

To find the _length_ of an array, use `${#myarray[@]}`, with a `#` before the name.
The "length" of an array means the number of elements in it.

To extract the list of _indices_ of an array, use `"${!myarray[@]}"`, with a `!` before the name and the expansion in double quotes.
For numerically-indexed arrays, the indices are expanded in numerical order.

#### Iterating over Array Indices

Sometimes you need the index as well as the value.
There are a couple of ways to do this.

1. When you know the indices form an uninterrupted sequence, you can use an _arithmetic_ for loop.

   ```bash
   len=${#myarray[@]}
   for ((i = 0; i < len; i++)); do
       echo "$i -> ${myarray[i]}"
   done
   ```

   Note the `${#myarray[@]}` syntax, with the `#` character in front of the array name.
   Since arrays use zero-based indexing, the array's last index is one less than the array length.

2. When the array is sparse, you can use this form:

   ```bash
   for index in "${!raindrops[@]}"; do
       echo "$index -> ${raindrops[index]}"
   done
   ```

   Note the `${!myarray[@]}` syntax, with the `!` character in front of the array name.

### Inspecting an Array

If you want to look at the contents of an array, use the `declare` command with the `-p` option:

```bash
a=("the 'first' element"
   second
   third
   'the "last" element')
declare -p a
```

This outputs the contents with canonical shell quoting.

```bash
declare -a a=([0]="the 'first' element" [1]="second" [2]="third" [3]="the \"last\" element")
```

[conditionals]: https://exercism.org/tracks/bash/concepts/conditionals
[looping]: https://exercism.org/tracks/bash/concepts/looping
[man-expn]: https://www.gnu.org/software/bash/manual/bash.html#Shell-Parameter-Expansion

## Instructions

As a magician-to-be, Elyse needs to practice some basics.
She has a stack of cards that she wants to manipulate.

To make things a bit easier she only uses the cards 1 to 10, so her stack of cards can be represented by a list of numbers.
The position of a card corresponds to the index in the array: position 0 is the bottom card, position 1 is the card above it, and the highest position is the top card.

You have eight tasks, one for each operation that Elyse wants to perform.
Do not print anything other than the requested output.

This program uses a _subcommand interface_.
The first argument names the operation to perform, and the remaining arguments are that operation's own inputs.

The starter code selects the operation with a `case` command, which you read about in the [Conditionals][conditionals] concept.
That structure is already written for you: you only have to fill in the branches.

The cards of the stack are always the last arguments, ordered from the bottom card to the top card.
When a task asks you to print the stack, print all of its cards on a single line, separated by one space, with the bottom card first.

## 1. Retrieve a card from a stack

Print the card at the given position.
If there is no card at that position, print an empty line.

In the example below, the given position is the `2` that follows `get_card`, and the stack of cards is `3 2 6 4 8`.
The `2` inside the stack is just one of Elyse's cards, not a position.

```bash
bash elyses_enchantments.sh get_card 2 3 2 6 4 8
```

```text
6
```

## 2. Exchange a card in the stack

Perform some sleight of hand and exchange the card at the given position with the given card.
Print the adjusted stack.

In the example below, the given position is `2`, the card to exchange with is `9`, and the stack of cards is `3 2 6 4 8`.

```bash
bash elyses_enchantments.sh set_card 2 9 3 2 6 4 8
```

```text
3 2 9 4 8
```

## 3. Insert a card at the top of the stack

Make a card appear by inserting the given card at the top of the stack.
The top of the stack is the _end_ of the array.
Print the adjusted stack.

In the example below, the card to insert is `9`, and the stack of cards is `3 2 6 4 8`.

```bash
bash elyses_enchantments.sh insert_at_top 9 3 2 6 4 8
```

```text
3 2 6 4 8 9
```

## 4. Remove a card from the stack

Make a card disappear by removing the card at the given position.
Print the adjusted stack.

Removing an element does not renumber the remaining elements, so the array keeps a gap.
That does not matter here: when you print the _values_ of the array, the gap is skipped.

In the example below, the given position is `2`, and the stack of cards is `3 2 6 4 8`.

```bash
bash elyses_enchantments.sh remove_card 2 3 2 6 4 8
```

```text
3 2 4 8
```

## 5. Remove the top card from the stack

Make a card disappear by removing the top card, whatever the size of the stack happens to be.
Print the adjusted stack.

In the example below, the stack of cards is `3 2 6 4 8`; this operation takes no other argument.

```bash
bash elyses_enchantments.sh remove_at_top 3 2 6 4 8
```

```text
3 2 6 4
```

## 6. Insert a card at the bottom of the stack

Make a card appear by inserting the given card at the bottom of the stack.
The bottom of the stack is the _start_ of the array, so every card that is already there moves to a higher position: index 0 now holds the new card `9`, index 1 holds `3`, and so on.
Print the adjusted stack.

In the example below, the card to insert is `9`, and the stack of cards is `3 2 6 4 8`.

```bash
bash elyses_enchantments.sh insert_at_bottom 9 3 2 6 4 8
```

```text
9 3 2 6 4 8
```

## 7. Remove a card from the bottom of the stack

Make a card disappear by removing the bottom card.
Every remaining card moves to a lower position: index 0 now holds `2`, index 1 holds `6`, and so on.
Unlike removing a card from the middle of the stack, this leaves no gap behind.
Print the adjusted stack.

In the example below, the stack of cards is `3 2 6 4 8`; this operation takes no other argument.

```bash
bash elyses_enchantments.sh remove_at_bottom 3 2 6 4 8
```

```text
2 6 4 8
```

## 8. Check the size of the stack

Check whether the size of the stack is equal to the given size.
Print `true` if it is, and `false` if it is not.

In the example below, the given size is `5`, and the stack of cards is `3 2 6 4 8`.

```bash
bash elyses_enchantments.sh check_size 5 3 2 6 4 8
```

```text
true
```

[conditionals]: https://exercism.org/tracks/bash/concepts/conditionals

## Source

### Created by

- @glennj