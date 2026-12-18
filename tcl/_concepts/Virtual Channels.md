# Virtual Channels

Tcl's I/O subsystem separates the channel API (`puts`, `gets`, `read`, `seek`, `chan copy`) from the channel driver.
With `chan create` and `chan push`, you can write both base drivers and layered transforms in pure Tcl.

## Reflected Channels (`chan create`)

`chan create modeList cmdPrefix` registers a handler command (commonly a TclOO object instance) and returns a new channel identifier.

### Required and Optional Handler Methods

When `chan create` runs, Tcl immediately invokes `$cmdPrefix initialize $chan $mode`:

- **Mandatory methods** in the returned list: `initialize`, `finalize`, and `watch`.
- **I/O methods** matching `modeList`: `read` (if `read` is in `modeList`) and `write` (if `write` is in `modeList`).
- **Optional methods**: `seek`, `configure`, `cget`, `cgetall`, `blocking`.

Tcl expects `read` and `write` to operate on **byte strings** (raw bytes before encoding translation):

- `write chan data` must return the integer number of bytes accepted (usually `[string length $data]`).
- `read chan count` must return at most `count` bytes, or `""` to signal end-of-file.
- Remember that `puts $chan ...` buffers output in Tcl's I/O layer until a buffer fills, `-buffering line` flushes a newline, or `flush $chan` is called.

### Supporting `seek`

If you include `seek` in `initialize`, Tcl calls `$cmdPrefix seek $chan $offset $base`, where `$base` is `start`, `current`, or `end`, and expects the new integer byte offset in return.

## Stacked Channel Transforms (`chan push` and `chan pop`)

`chan push channel cmdPrefix` pushes a transform onto `channel` and returns `channel`.
Multiple transforms form a LIFO stack:

- On **write**: data passes from the topmost transform down toward the underlying channel.
- On **read**: data passes from the underlying channel up through each transform.

Transform methods:

- `initialize chan mode`: returns supported methods, typically `{initialize finalize read write}` (or a subset matching the channel's direction).
- `write chan data`: transforms outgoing bytes and returns the transformed byte string.
- `read chan data`: transforms incoming bytes and returns the transformed byte string.
- `flush chan` / `drain chan`: optional methods called when flushing outgoing buffers or draining buffered read data at EOF or `chan pop`.
- `finalize chan`: called when `chan pop $channel` removes the transform or `close $channel` closes the channel.

```tcl
set ch [chan create {read write} [MemoryChannel new]]
chan push $ch [UpperTransform new]
puts $ch "secret"
flush $ch
puts [gets $ch]
# => SECRET
chan pop $ch
close $ch
```

Calling `chan pop $ch` finalizes and removes only the top transform, leaving the underlying channel open.
