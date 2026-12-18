# Namespaces

Namespaces organize Tcl commands and variables into hierarchical scopes rooted at the global namespace (`::`).
Every command and variable belongs to a namespace, and Tcl's `namespace` command provides tools to create, inspect, export, import, and compose them into ensemble APIs.

## Creating and Nesting Namespaces

`namespace eval ns arg ?arg ...?` creates `ns` if it does not exist, evaluates the body in that namespace's context, and returns the result of the last command.
Multiple arguments are concatenated with spaces, just like `eval`.
Namespaces can be nested using `::` as the separator:

```tcl
namespace eval app::config {
    variable env "production"

    proc getEnv {} {
        variable env
        return $env
    }
}

puts [app::config::getEnv]
# => production
```

Absolute names start with `::` (such as `::app::config`), while relative names are resolved relative to the current namespace.
Re-evaluating `namespace eval` on an existing namespace adds to or updates it without clearing existing commands or variables.

## Namespace Variables and Resolution

Inside `namespace eval`, `variable name ?value?` declares a variable in that namespace.
Inside a `proc` defined in that namespace, `variable name` links the procedure's local variable to the namespace variable of the same name.

Be careful with `set` inside `namespace eval`: in Tcl, `set x 1` inside `namespace eval foo` sets `::foo::x` only if `x` does not already exist in the global namespace `::` (or if `x` is already declared in `foo`).
Using `variable x 1` avoids accidental global lookups and makes namespace ownership explicit.

## Exporting and Importing Commands

`namespace export ?-clear? ?pattern ...?` marks commands in the current namespace as available for import or ensemble exposure.
Notice that `namespace export` accepts glob patterns, so you can export commands even before they are defined:

```tcl
namespace eval greetings {
    namespace export hello goodbye

    proc hello {name} {
        return "Hello, $name!"
    }

    proc goodbye {name} {
        return "Goodbye, $name!"
    }
}

namespace import greetings::hello
puts [hello "Tcl"]
# => Hello, Tcl!
```

By default, `namespace import` raises an error if an imported name already exists in the target namespace; pass `-force` to overwrite an existing command.
To remove previously imported commands, use `namespace forget pattern ...`.

## Command Search Path (`namespace path`)

`namespace import` copies command references at import time.
By contrast, `namespace path ?list?` configures a dynamic search path of namespaces that Tcl checks when resolving unqualified command names from inside the current namespace:

```tcl
namespace eval helpers {
    proc clamp {val lo hi} {
        return [expr {max($lo, min($hi, $val))}]
    }
}

namespace eval game {
    namespace path {::helpers}

    proc normalizeScore {s} {
        return [clamp $s 0 100]
    }
}

puts [game::normalizeScore 150]
# => 100
```

Unlike `namespace import`, `namespace path` does not require commands to be exported and reflects changes to the target namespace dynamically.
Calling `namespace path` with no arguments returns the current search path.

## Namespace Ensembles (`namespace ensemble`)

`namespace ensemble create ?option value ...?` creates a command (by default with the same name as the current namespace) whose subcommands dispatch to the namespace's exported commands:

```tcl
namespace eval geometry {
    namespace export area perimeter
    namespace ensemble create

    proc area {w h} {
        return [expr {$w * $h}]
    }

    proc perimeter {w h} {
        return [expr {2 * ($w + $h)}]
    }
}

puts [geometry area 3 4]
# => 12
```

Ensembles support several useful configuration options:

- `-command name` -- sets a custom name for the ensemble command instead of the namespace name.
- `-subcommands list` -- explicitly specifies the allowed subcommands (and their order in error messages), ignoring `namespace export`.
- `-map dict` -- maps subcommand names to arbitrary command prefixes, allowing a subcommand name to differ from the underlying procedure or include preset arguments.
- `-prefixes boolean` -- controls whether unambiguous subcommand abbreviations are accepted (default `1`).
- `-unknown cmdPrefix` -- specifies a handler invoked when a caller passes an unrecognized subcommand.

You can also inspect or modify an existing ensemble with `namespace ensemble configure` and `namespace ensemble exists`.

## Introspection and Lifecycle

Tcl provides several `namespace` subcommands for runtime inspection and cleanup:

- `namespace current` -- returns the fully qualified name of the current namespace.
- `namespace children ?ns? ?pattern?` -- lists child namespaces.
- `namespace parent ?ns?` -- returns the parent namespace.
- `namespace exists ns` -- returns `1` if `ns` exists, `0` otherwise.
- `namespace which ?-command|-variable? name` -- resolves `name` to its fully qualified name, or returns an empty string if not found.
- `namespace delete ?ns ...?` -- deletes one or more namespaces along with all commands, variables, and child namespaces inside them.
