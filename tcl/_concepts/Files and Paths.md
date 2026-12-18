# Files and Paths

Tcl abstracts platform filesystem differences behind the `file` and `glob` commands.
Even on Windows, Tcl accepts forward slashes `/` in paths, while `file` subcommands handle native path conventions cleanly.

## Path Manipulation

### `file join` and `file split`

`file join` combines one or more path components into a single path:

```tcl
puts [file join "projects" "tcl" "main.tcl"]
# => projects/tcl/main.tcl
```

If any argument to `file join` is an absolute path, all preceding arguments are discarded:

```tcl
puts [file join "projects" "/etc" "hosts"]
# => /etc/hosts
```

`file split` performs the reverse operation, returning a list of path components.
For an absolute Unix path, the first element of the returned list is `/`:

```tcl
puts [file split "/usr/local/bin/tclsh"]
# => / usr local bin tclsh
```

### `file dirname` and `file tail`

`file dirname` returns everything before the final path separator, and `file tail` returns the final component itself:

```tcl
set target "/home/ada/notes/todo.txt"

puts [file dirname $target]
# => /home/ada/notes

puts [file tail $target]
# => todo.txt
```

If a path has no directory component (such as `"todo.txt"`), `file dirname` returns `"."`.
`file extension` and `file rootname` complement these by splitting off the `.ext` suffix:

```tcl
puts [file extension "archive.tar.gz"]
# => .gz

puts [file rootname "archive.tar.gz"]
# => archive.tar
```

### `file normalize`

`file normalize` resolves `.` and `..` segments, eliminates redundant separators, resolves symbolic links in directory components, and converts a relative path into an absolute path based on the current working directory (as returned by `pwd`):

```tcl
puts [file normalize "./src/../lib/helper.tcl"]
# => /current/working/dir/lib/helper.tcl
```

Normalizing paths before comparing them prevents `"./a.tcl"` and `"a.tcl"` from being treated as different files.

## Inspecting the Filesystem

The `file` command provides boolean predicates that return `1` or `0`:

- `file exists path` returns `1` if `path` exists (following symbolic links).
- `file isdirectory path` returns `1` if `path` exists and is a directory.
- `file isfile path` returns `1` if `path` exists and is a regular file.

Because `file exists` returns `0` for broken symbolic links, check `file type` if you need to detect a symlink itself.

## Creating and Deleting Files and Directories

`file mkdir dir ?dir ...?` creates each listed directory along with any missing parent directories.
If a directory already exists, `file mkdir` succeeds without error:

```tcl
set outDir [file join "tmp" "output" "logs"]
file mkdir $outDir
```

`file delete ?-force? ?--? path ?path ...?` removes files and empty directories.
Deleting a path that does not exist is a silent no-op rather than an error.
To delete a directory that still contains files or subdirectories, pass `-force`:

```tcl
file delete -force -- $outDir
```

Always include `--` before a variable path so a filename starting with `-` is not parsed as an option.

## Matching Files with `glob`

`glob` finds filesystem entries matching one or more patterns.
It uses the same wildcard rules as `string match` (`*`, `?`, `[chars]`, `\x`), plus `{a,b}` brace alternation:

```tcl
set sources [glob -nocomplain -directory "src" {*.tcl,*.tm}]
```

### Essential `glob` Options

- `-nocomplain` returns an empty list instead of raising an error when no paths match.
- `-directory dir` searches relative to `dir` (and prefixes returned paths with `dir` unless `-tails` is also given).
- `-tails` strips the `-directory` prefix from each returned path.
- `-types typeList` filters entries by type, such as `f` (regular files), `d` (directories), `r` (readable), or `w` (writable).
- `--` ends option processing so patterns beginning with `-` are treated literally.

### Ordering and Hidden Files

`glob` returns matches in the order reported by the operating system, which varies across filesystems.
Wrap `glob` calls in `lsort` whenever deterministic order matters:

```tcl
set sorted [lsort [glob -nocomplain -directory "src" -types f *.tcl]]
```

By default, `*` and `?` in `glob` do not match filenames starting with a dot (`.` on Unix).
To include dotfiles, write a pattern that starts with an explicit dot, such as `.*`, or combine patterns (`{*,.*}`).
Beware that `.*` also matches `.` and `..` on Unix, so filter them out if you recurse into subdirectories.
