# TclOO Basics

TclOO is Tcl's built-in object-oriented system, available in the `oo::` namespace.
Classes are objects too -- instances of `oo::class` -- and every object instance is a Tcl command backed by its own private namespace.

## Creating Classes and Methods

`oo::class create ClassName { ... }` defines a new class command.
Inside the class definition script, you typically declare:

- `constructor argList body` -- runs automatically when an instance is created with `new` or `create`.
- `destructor body` -- runs automatically when an instance is destroyed.
- `method name argList body` -- defines a method callable on instances of the class.

```tcl
oo::class create TempFile {
    constructor {label} {
        variable tag $label
    }

    destructor {
        variable tag
        # Cleanup resources for $tag when destroyed
    }

    method label {} {
        variable tag
        return $tag
    }
}
```

Method names starting with a lowercase letter are exported by default (callable from outside the object via `$obj methodName`), whereas method names starting with an uppercase letter or non-alphanumeric character are unexported by default (callable only via `my`).

## Instantiation: `new` vs `create`

`ClassName new ?arg ...?` allocates a unique command name (such as `::oo::Obj12`) and returns it.
Store that name in a variable and call methods with `$obj method ...`.

`ClassName create name ?arg ...?` creates the object at the exact command name `name` (relative to the current namespace unless qualified with `::`).
If a command with that name already exists, `create` replaces it (calling the old object's destructor first if it was an object).

In both cases, calling `$obj destroy` (or `rename $obj ""`) triggers the class `destructor` and removes the object command and its namespace.

Objects are not garbage collected: an object lives until it is destroyed explicitly, even if no variable refers to it any more.
Objects are also destroyed (running their destructors) when:

- their class is destroyed with `ClassName destroy`, which also destroys all of the class's subclasses and their instances.
- the namespace that contains the object is deleted.

A destructor takes no argument list, only a body: `destructor { ... }`.
Destroying a class is mostly useful for resetting state during interactive development.

## Object Namespaces and State

Each object has its own namespace (accessible via `self namespace`).
Using `variable varName ?value?` inside a constructor or method binds `varName` to that object's namespace, so separate instances never share state accidentally.

Note that `my variable varName` is also valid and equivalent to `variable varName` inside a method, and `oo::class` also supports class-level `variable` declarations (covered in the next concept on state and encapsulation).

## Self-Dispatch (`my`) and Introspection (`self`)

Inside a method, `my methodName ?arg ...?` dispatches a method call on the current object, including unexported methods.
If you want to pass a callback to another command (such as an event handler), `namespace code {my someMethod}` or `[list [self] someMethod]` can capture the object reference.

`self ?subcommand?` inspects the active method call:

- `self` or `self object` -- returns the fully qualified command name of the current object.
- `self class` -- returns the class that owns the currently executing method.
- `self method` -- returns the name of the currently executing method.
- `self caller` -- returns `{class object method}` of the caller when invoked from another method.
- `self namespace` -- returns the object's private namespace name.
- `self next` -- returns the next method in the call chain (used with inheritance and mixins).

## Inspecting Classes and Objects (`info class`, `info object`)

Tcl's `info` command includes subcommands for inspecting TclOO types at runtime:

- `info object isa object $val` -- returns `1` if `$val` is a TclOO object.
- `info object class $obj` -- returns the class of `$obj`.
- `info class instances $cls` -- returns a list of current instances of `$cls`.
- `info class methods $cls` -- returns the methods defined on `$cls`.
