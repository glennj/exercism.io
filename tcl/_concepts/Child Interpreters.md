# Child Interpreters

Tcl's `interp` command provides lightweight, in-process interpreter isolation with fine-grained capability control.

## Interpreter Naming and Lifecycle

`interp create ?-safe? ?path?` creates a child interpreter:

- Without `path`, Tcl generates a unique name such as `interp0`.
- `interp` paths are lists of names: `{}` is the current interpreter, `foo` is a direct child, and `{foo bar}` is a grandchild inside `foo`.
- Every child interpreter is also a Tcl command, so `$box eval $script` is shorthand for `interp eval $box $script`.
- `interp delete $box` destroys the child interpreter, all of its namespaces/variables, and any nested children.

## Safe Interpreters (`-safe`)

A `-safe` interpreter enforces Tcl's Safe Base policy:

- Commands that touch the filesystem, OS processes, network, or environment (`open`, `exec`, `socket`, `file`, `cd`, `pwd`, `glob`, `source`, `load`, `exit`) are either omitted or moved to the hidden command table.
- Safe computation commands (`expr`, `proc`, `namespace`, `string`, `list`, `dict`, `regexp`, `clock format`, `apply`) remain available.
- Note that `interp eval` evaluates `$script` in the child's global namespace; if `$script` is untrusted, wrap evaluation in `try` in the parent so errors from the plugin are handled cleanly.

## Aliases (`interp alias`)

`interp alias srcPath srcCmd targetPath targetCmd ?arg ...?` wires a command `srcCmd` in `srcPath` to invoke `targetCmd ?arg ...?` in `targetPath`:

```tcl
proc hostLog {prefix msg} {
    lappend ::auditLog "$prefix: $msg"
}

set ::auditLog [list]
set box [interp create -safe]
interp alias $box log {} hostLog "PLUGIN"
interp eval $box {log "started"}
interp delete $box
```

- Pass an empty `targetCmd` (`interp alias $box log {}`) to remove an alias.
- `interp aliases $box` lists all aliases defined in `$box`.
- Note that aliases execute `targetCmd` in the **target** (parent) interpreter's context, so always validate arguments coming from an untrusted child.

## Channels Across Interpreters (`interp share` / `interp transfer`)

- `interp share srcPath chanId destPath` shares an open channel between two interpreters; the underlying OS handle remains open until *every* interpreter sharing it calls `close`.
- `interp transfer srcPath chanId destPath` moves ownership of `chanId` to `destPath` and removes it from `srcPath`.

## Resource Limits (`interp limit`)

To protect the host against infinite loops or runaway recursion in untrusted scripts, set command or time limits on the child:

```tcl
set box [interp create -safe]
interp limit $box commands -value 1000
interp recursionlimit $box 50
```

Exceeding a limit raises an error in `interp eval`, returning control safely to the host interpreter.
