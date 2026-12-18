# TclOO Inheritance and Mixins

TclOO separates *what an object is* (its class and superclasses) from *cross-cutting behaviors* (mixins and filters) using a single unified call chain navigated with `next`.

## Method Resolution Order (MRO)

When a method is invoked on an object, TclOO builds a linear chain of implementations in the following order:

1. **Filters** (instance filters, then class filters, then superclass filters).
2. **Mixins** (instance mixins, then class mixins, in left-to-right order).
3. **The object's own methods** (defined via `oo::objdefine`).
4. **The class's methods**, followed by its **superclasses** (depth-first, left-to-right, with shared diamond ancestors visited only once after all subclasses).

To see the chain for a given method, use `info object call $obj methodName` or `info class call Class methodName`.
Each element of the result is a list of `{type methodName source implementationType}`, in the order TclOO would run them:

```tcl
oo::class create Base {
    method m {} {}
}
oo::class create UpperMixin {
    method m {} {}
}
oo::class create Derived {
    superclass Base
    mixin UpperMixin
    method m {} {next}
}
puts [join [info class call Derived m] \n]
# => method m ::UpperMixin method
# => method m ::Derived method
# => method m ::Base method
```

Not every entry in the chain runs: an implementation runs only if the one before it calls `next`.
Inside a running method, `self call` returns the same chain along with the index of the current method.

Calling `next ?arg ...?` advances one step down this chain.
If `next` is called at the end of the chain with no further implementation, TclOO raises an error (unless a `filter` is delegating to a method that exists further down).

## `superclass` and `next`

`superclass ?Class ...?` supports both single and multiple inheritance:

```tcl
oo::class create Base {
    variable tag
    constructor {t} {
        set tag $t
    }
    method tag {} {
        return $tag
    }
}

oo::class create Tagged {
    superclass Base
    constructor {t} {
        next [string trim $t]
    }
}
```

Unlike some languages, TclOO does **not** automatically call parent constructors -- you must invoke `next` explicitly in the subclass constructor if parent initialization is needed.

The rule is about *defining* a constructor: if a subclass does not define one, it inherits the parent's, and that constructor runs when the object is created.
Destructors behave the same way:

```tcl
oo::class create Base {
    constructor {} {
        puts "Base constructor"
    }
    destructor {
        puts "Base destructor"
    }
}

oo::class create Inherits {
    superclass Base
}

oo::class create Overrides {
    superclass Base
    constructor {} {
        puts "Overrides constructor"
        next
    }
    destructor {
        puts "Overrides destructor"
        next
    }
}

set a [Inherits new]
# => Base constructor
$a destroy
# => Base destructor

set b [Overrides new]
# => Overrides constructor
# => Base constructor
$b destroy
# => Overrides destructor
# => Base destructor
```

Without the `next` calls in `Overrides`, only its own constructor and destructor would run.
To jump directly to a specific ancestor's implementation (skipping intermediate classes), use `nextto ClassName ?arg ...?`.

Each `superclass` statement **replaces** the previous list of superclasses rather than adding to it.
To add a superclass to an existing list, pass `-append`:

```tcl
oo::class create P1 {}
oo::class create P2 {}

oo::class create Both {
    superclass P1
    superclass -append P2
}
puts [info class superclasses Both]
# => ::P1 ::P2
```

## `mixin`

A mixin is an ordinary `oo::class` (or `oo::abstract`) attached with `mixin ?Class ...?` inside a class definition or via `oo::objdefine $obj mixin ?Class ...?`:

- Mixins run *before* the target class's own methods, making them ideal for decorators, caching, validation, and middleware pipelines.
- Passing `mixin` with no class names (`oo::objdefine $obj mixin`) removes all instance-level mixins.
- Mixin constructors do not run when attaching a mixin to an already-created object, so design mixins to rely on `variable` declarations or lazy initialization rather than mandatory constructors.
- Like `superclass`, each `mixin` statement **replaces** the previous list.
  Use `mixin -append ?Class ...?` to add to the existing mixins.

### Guarding `next` in a Reusable Mixin

A mixin's constructor typically calls `next` so that the class it is mixed into can still initialize itself.
If that class has no constructor, there is nothing to call and `next` raises `no next constructor implementation`.
Use `self next` -- which returns an empty list when the current method is the last in the chain -- to call `next` only when there is something to call:

```tcl
oo::class create Traced {
    constructor {args} {
        puts "Traced init"
        if {[llength [self next]]} {
            next {*}$args
        }
    }
}

oo::class create Plain {
    mixin Traced
}
oo::class create WithCtor {
    mixin Traced
    variable v
    constructor {x} {
        set v $x
    }
}

Plain new
# => Traced init
WithCtor new 5
# => Traced init
```

Without the `llength [self next]` guard, `Plain new` fails.

## `filter`

`filter ?methodName ...?` designates one or more methods on the class or object as filters that intercept *every* method invocation (including `my` calls inside the object):

```tcl
oo::class create Guarded {
    method _guard {args} {
        lassign [self target] _ methodName
        if {$methodName eq "secret"} {
            error "access denied"
        }
        return [next {*}$args]
    }

    method secret {} { return "42" }
    method public {} { return "ok" }

    filter _guard
}
```

Use `self target` to get `{definingClass methodName}` (or `self next` to inspect the next implementation in the chain).

Some things to keep in mind when writing filters:

- A filter runs for **every** method call, including calls the object makes to itself with `my`, so one outside call can trigger the filter several times.
  A filter must be written with that recursion in mind.
- Filters are bypassed for constructors, destructors, and `unknown`.
- A filter does not have to call `next`, and it may return the target's result, a modified version, or something else entirely.
- The `filter` declaration does not have to be in the class that defines the filter method, so a filter can be packaged in a mixin and attached only where needed.
- `filter -clear` removes all filters declared on the class or object.

As a rule of thumb, use a filter when behaviour should apply to many methods or acts as an observer (logging, access checks), and override a single method when only that method's behaviour changes.

## Tcl 9 `oo::abstract` and `oo::singleton`

### `oo::abstract`

`oo::abstract create Name { ... }` creates a class that cannot be instantiated directly with `new` or `create`:

```tcl
oo::abstract create PluginBase {
    method name {} {
        error "must override name"
    }
}
```

Subclasses inherit from `PluginBase` via `superclass PluginBase` and can be instantiated normally.

### `oo::singleton`

`oo::singleton create Name { ... }` ensures only one instance of `Name` exists; repeated calls to `Name new` return the exact same object command:

```tcl
oo::singleton create AppRegistry {
    variable count
    constructor {} {
        set count 0
    }
    method nextId {} {
        return [incr count]
    }
}

set a [AppRegistry new]
set b [AppRegistry new]
puts [expr {$a eq $b}]
# => 1
```
