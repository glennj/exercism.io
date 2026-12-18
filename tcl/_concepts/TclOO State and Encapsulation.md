# TclOO State and Encapsulation

TclOO separates an object's internal state and helper methods from its public interface, while allowing runtime extension at both the class and per-object levels.

## Class-Level `variable` Declarations

Declaring `variable var1 var2 ...` in a class definition (via `oo::class create` or `oo::define`) registers those variable names on the class.
Whenever any constructor, destructor, or method defined by that class runs, TclOO automatically maps those names to the object's private namespace.

Two important rules apply:

- Class-level `variable` declares variable **names** only -- it does not accept initial values (unlike the `variable name value` command inside a namespace or method). Initialize values in the `constructor`.
- Methods defined directly on an instance via `oo::objdefine` do not inherit the class's `variable` list automatically; declare `variable name` inside the object-level method (or in `oo::objdefine $obj { variable name }`).

## Variables and Inheritance

An object has a single namespace, shared by the variables of its class and of every ancestor class.
Two consequences follow:

- A class-level `variable` list applies only to methods defined by that class.
  A subclass method does not see an ancestor's variable unless the subclass declares it too (with `variable name` in the class body or `variable name` inside the method).
  Otherwise `set balance` refers to a method-local variable, and reading it raises `can't read "balance": no such variable`.
- If a base class and a subclass both declare the same variable name, they refer to the **same** variable.
  Use distinct names unless you intend to share the state.

```tcl
oo::class create Account {
    variable balance
    constructor {} {
        set balance 100
    }
    method balance {} {
        return $balance
    }
}

oo::class create Savings {
    superclass Account

    method addInterest {} {
        variable balance
        incr balance 5
    }
}

set s [Savings new]
puts [$s addInterest]
# => 105
$s destroy
```

Reaching into an ancestor's variables ties the subclass to the ancestor's internals.
Where possible, call the ancestor's methods instead: in `Savings`, `[my balance]` reads the balance through the `balance` method that `Account` defines, without declaring the variable at all.

## Encapsulation with `export` and `unexport`

TclOO determines method visibility by name convention unless overridden:

- Names starting with a lowercase ASCII letter (`a`--`z`) are **exported** by default.
- Names starting with an uppercase letter, digit, or symbol (such as `_helper` or `Helper`) are **unexported** by default.

Inside `oo::class create`, `oo::define`, or `oo::objdefine`, you can explicitly change visibility:

- `export name ?name ...?` -- exposes one or more methods as public subcommands on the object.
- `unexport name ?name ...?` -- hides one or more methods so they can only be invoked internally with `my`.

Even if a method is unexported, `my methodName ...` inside the object's own methods can always call it.

## Runtime Modification: `oo::define` and `oo::objdefine`

`oo::define className script` (or `oo::define className subcommand ...`) modifies an existing class.
Adding or replacing a method in `oo::define` immediately affects all existing and future instances of that class.

Existing objects also see other changes to their class, such as new superclasses or mixins.
However, a new or changed constructor does not run for objects that already exist, so variables it would have initialized are missing on those objects:

```tcl
oo::class create Counter {
    variable n
    constructor {} {
        set n 0
    }
}
set old [Counter new]

oo::define Counter {
    variable total
    constructor {} {
        set n 0
        set total 0
    }
    method total {} {
        return $total
    }
}

set new [Counter new]
puts [$new total]
# => 0
puts [catch {$old total} msg]
# => 1
puts $msg
# => can't read "total": no such variable
```

When you modify a class that already has instances, write the new methods so that they cope with state the old instances never initialized.

`oo::objdefine objName script` (or `oo::objdefine objName subcommand ...`) modifies only a single object instance.
Per-object methods take precedence over class methods of the same name for that instance only:

```tcl
oo::class create Car {
    variable speed
    constructor {} {
        set speed 10
    }
    method drive {} {
        return $speed
    }
}

set normal [Car new]
set turbo [Car new]
oo::objdefine $turbo {
    method drive {} {
        variable speed
        return [expr {$speed * 3}]
    }
}

puts [$normal drive]
# => 10
puts [$turbo drive]
# => 30
$normal destroy
$turbo destroy
```

You can also use `oo::define` / `oo::objdefine` with `deletemethod` or `renamemethod` to remove or rename methods dynamically.

## Dynamic Dispatch with `unknown`

When a method lookup fails on an object, TclOO invokes `my unknown methodName ?arg ...?` if an `unknown` method is defined on the object or its class.
Note that `unknown` is unexported by default when invoked directly, or you can define `method unknown {methodName args} { ... }` as a fallback handler for dynamic subcommands or custom error messages.

If no `unknown` method is defined, TclOO raises a standard error listing the available exported methods.
