# Files and directories in core_alpha 10

Use `with_file` to read an existing file, `with_new_file` to create a file exclusively, and `replace_file` to publish a new version in a trusted directory. Each helper owns the handle and closes it when the callback finishes, including on error.

```bosatsu
# Read an existing file and close it on success or error.
with_file(input, Read, h -> read_all_bytes(h, 65536))

# Create a new private file. An existing entry is an error.
with_new_file(output, Private, h -> write_bytes(h, data))

# Publish a complete new version in a trusted directory.
replace_file(config, Private, h -> write_utf8(h, text))

# Open one directory, then work on one child without rebuilding a path.
with_dir(root, dir ->
  with_handle(open_file_at(dir, name, Read), h -> (
    info <- stat_handle(h).await()
    data <- read_all_bytes(h, 65536).await()
    pure((info, data))
  ))
)
```

The last example observes the same opened file twice. Its contents can still change.

## Migrating from Bosatsu/IO/Core

Use a matching core_alpha library, compiler and runtime. The six packages below replace `Bosatsu/IO/Core`. Their C symbols include the new package names, so an incompatible runtime fails at link time.

| Package | Exports |
|---|---|
| `Bosatsu/IO/Path` | Native paths, conversions, comparison and lexical operations |
| `Bosatsu/IO/Handle` | Open resources, streams, byte and UTF-8 IO, closing and `with_handle` |
| `Bosatsu/IO/File` | Files, directories, modes, metadata, temporary files and replacement |
| `Bosatsu/IO/Process` | Commands, child processes, pipes and capture |
| `Bosatsu/IO/System` | Environment queries (`get_env`, `env_names`), working directory and host information |
| `Bosatsu/IO/Time` | Instants, durations, clocks, sleep and timeouts |

`Bosatsu/IO/Bytes` moves to `Bosatsu/Bytes`. See [Migrating to core_alpha 10](core_alpha_10.html) for conversions and lookup changes. `Bosatsu/IO/Error`, `Bosatsu/IO/Std` and `Bosatsu/Prog` keep their package names.

| Old call | v10 spelling |
|---|---|
| `open_file(p, CreateNew)` | `create_file(p, Private)` or `create_file(p, DefaultPermissions)` |
| `open_file(p, Append)` | `open_file(p, AppendOrCreate(policy))` or `AppendExisting` |
| `open_file(p, WriteTruncate)` | Choose in-place `WriteExisting` then `truncate(h, 0)`, exclusive creation, or `replace_file`. These have different identity and missing-file behavior |
| `mkdir(p, False)` and `mkdir(p, True)` | `create_dir(p, policy)` and `ensure_dirs(p, policy)` on trusted paths. Choose `ensure_dirs_no_follow(p, policy)` to reject symlinks |
| `mkdir_with_mode(p, recursive, m)` | Select the directory operation above with `WithMode(m)`. Permissions can be reduced by the host |
| `remove(p, recursive)` | Select `remove_file`, `remove_dir` or `remove_tree` by intent |
| `rename(a, b)` | `rename(a, b, NoReplace)` or `rename(a, b, ReplaceExisting)` |

## Timing out an operation

Use `timeout` from `Bosatsu/IO/Time` for an optional result, or `timeout_or` to supply a fallback. For example, this read raises `TimedOut` if the timer cancels it.

```bosatsu
timeout_or(
  with_file(input, Read, h -> read_all_bytes(h, 65536)),
  seconds_to_Duration(30),
  raise_error(TimedOut("reading input"))
)
```

The timer requests cancellation. The caller waits for the operation to stop and the handle to close before the fallback runs. If `with_file` finishes while cancellation is being requested, it keeps its result. A read or close error takes precedence. C can withdraw parked pipe reads. JVM, Node and Python wait for a blocking host call to return before the timer can run. No backend interrupts pure code.

`sleep` now works with any program error type. Zero and negative durations return immediately.

## Paths and names

POSIX paths store nonempty, NUL-free bytes, including names that contain invalid UTF-8. Windows uses the supported Unicode profile with normalized separators. `string_to_Path`, `string_to_portable_Path` and `bytes_to_Path` validate their input. `path_to_Bytes` preserves the stored spelling. `path_to_String` returns `None` if the bytes cannot be decoded as UTF-8. Use `path_display` only in diagnostics. A display string may identify a different file if passed back to the OS.

`cmp_Path` compares spellings. An absolute child passed to `path_join` replaces the base. Neither function establishes identity or containment. Use `path_parent` and `path_file_name` to split a path lexically.

`canonicalize(path)` resolves symlinks, `.` and `..` to the absolute path of an existing entry. A missing component or dangling link gives `NotFound`. Use the result for display or as a cache key. Checking its prefix cannot confine later operations because the path can change between lookups. To stay inside a trusted directory, open it and descend one name at a time with `open_dir_at`.

A name argument to an `_at` operation must satisfy `is_file_name`. This checks the entire path for a single ordinary component, rejecting roots, separators, trailing separators, `.`, `..` and Windows drive prefixes. A backslash is an ordinary byte on POSIX. Both names to `rename_at` are checked before mutation. Invalid names yield `InvalidArgument` and a file used as a parent yields `NotDirectory`. Extracting the basename first would silently accept inputs such as `../child`.

## Creation and access

| Creation policy | POSIX file | POSIX directory |
|---|---|---|
| `Private` | 0600 | 0700 |
| `DefaultPermissions` | 0666 | 0777 |
| `WithMode(m)` | requested ordinary access bits | requested ordinary access bits |

Apply the policy in the creation operation. The ordinary access bits are a ceiling. A restrictive mask or inherited access policy can reduce access. Creation never changes the process mask or applies permissions in a second step. Keep special bits representable in metadata. Reject unsupported special-bit creation requests before creation. On Windows, `Private` requires an owner-restricted native policy or returns `Unsupported`. `DefaultPermissions` opts in to the host defaults. An existing object keeps its permissions.

Use `open_file(path, mode)` or `open_file_at(dir, name, mode)` for a handle you own. `create_file` and `create_file_at` select `CreateNew`. Opening a file or directory rejects a final symlink. Ordinary lookup can follow ancestor links. For untrusted descent, start at a trusted directory and call `open_dir_at` once per component.

To open a file that is reached through a symlink, use `open_file_follow(path, mode)` or `with_file_follow(path, mode, use)` on a trusted path. They take the same modes and follow every link, including the last. Anyone who can replace an entry on the path can redirect them. Bazel stages test data and sandbox inputs as symlinks, so tests read their data this way. `CreateNew` still fails on an existing link, while `AppendOrCreate` creates the target of a dangling one. These operations also work on hosts without no-follow opens.

| Mode | Missing entry | Existing regular file |
|---|---|---|
| `Read` | NotFound | Read from start |
| `WriteExisting` | NotFound | Write from start, no initial truncation |
| `ReadWriteExisting` | NotFound | Read and write, no initial truncation |
| `AppendExisting` | NotFound | Append writes |
| `AppendOrCreate(p)` | Create with p | Append writes |
| `CreateNew(p)` | Create exclusively with p | AlreadyExists |

No mode truncates on open. A failed write through `with_new_file` can leave a partial new file. Use `replace_file` when readers need to see a complete version.

## Symbolic links

`create_symlink(target, link)` stores the target's bytes and creates the link exclusively. An existing file, directory or link yields `AlreadyExists`. The target can be missing. A relative target is interpreted from the link's parent when followed. `read_link(link)` returns the stored target as a `Path`, including non-UTF-8 bytes on POSIX. Reading a regular file or directory yields `InvalidArgument`. Use `path_display` to show a target to a user.

The path-based operations resolve the link's parent by name. Use a trusted parent path, or use `create_symlink_at(dir, name, target)` and `read_link_at(dir, name)` with an open directory and a single ordinary name. An open handle continues to identify its directory after a rename. The `_at` operations return `Unsupported` where the backend lacks descriptor-relative link operations.

When the host binding can have truncated a target, the read returns `NameTooLong`. Node supports `read_link` on Linux. On other systems it returns `Unsupported` because libuv's path-limit query can follow the symlink.

A target returned by `read_link` is a snapshot of the stored spelling. A later open by name performs a new lookup. Treat link targets from untrusted directories as input, including absolute targets and relative targets containing `..`.

## Hard links

`create_hard_link(existing, link)` gives the same file a second name. Writes through either name change the same file. Removing one name leaves the other intact. A symlink at `existing` gets a second name for the symlink itself. The operation fails for directories, returns `AlreadyExists` if the destination is occupied and returns `CrossDeviceLink` across filesystems.

Use `create_hard_link_at(existing_dir, existing_name, link_dir, link_name)` to keep both lookups relative to open parents. Both names must be single ordinary components. The two handles may refer to the same directory.

## Working with an open object

`with_handle(acquire, use)` acquires an owned handle on each execution. It lends that handle to the callback and closes it afterward. The callback must leave closing to the owner. Repeated close is harmless. A retained handle used after closure yields `BadFileDescriptor`.

If both use and cleanup fail, the result is `MultipleErrors(context, first, second)`. The use error comes first. Further failures may nest.

```bosatsu
def first_error(err: IOError) -> IOError
def flatten_errors(err: IOError) -> (IOError, List[IOError])
def error_to_String(err: IOError) -> String
```

The pair contains the first leaf and all remaining leaves in order. A single error gives `(err, [])`. Rendering retains the context of each composite. Flattening and rendering use a trampoline for deeply nested values.

`stat` and `stat_at` observe the current entry, including a final symlink, and return `None` for a missing name. Another process can replace that entry immediately. `stat_handle`, `set_mode` and `same_file` use the open object even if it has moved. A handle preserves identity while other writers can still modify the contents.

`set_mtime(h, time)` sets the modification time of the open object. Supply an `Instant` from another file's `FileStat` or use `now_wall` to mark the object as modified now. With an open parent, `set_mtime_at(dir, name, time)` changes the named entry itself, including a final symlink. Both operations preserve the access time to host precision. The host can round timestamps, by up to two seconds on some filesystems. Use the value read back from the filesystem for comparisons.

```bosatsu
# Mark one entry as modified now, without opening it for writing.
with_dir(parent, dir -> (
  time <- now_wall.await()
  set_mtime_at(dir, name, time)
))
```

`seek` takes an absolute byte offset. `truncate` sets the size and preserves the offset. Reads can be short. `None` signals end of input and malformed text produces `InvalidUtf8`. `flush` drains runtime buffers. `sync` requests filesystem synchronization.

## Directory operations

- `with_dir` scopes an `open_dir` handle. Relative operations keep using the opened directory even if it moves. A child name can still be replaced.
- `list_dir` returns joined paths. `list_dir_handle` returns bare names. Both omit the dot entries and sort by native spelling.
- `create_dir` and `create_dir_at` fail on existing entries. Subsequent opens can observe a different object if someone can modify the parent.
- `ensure_dirs` creates missing directories along a trusted path. It follows directory symlinks, including a link at the last component. `ensure_dirs_no_follow` walks through open directories and rejects symlinks. Both reject `..` before creating anything and leave existing permissions unchanged. Both can create some directories before an IO error. An existing directory may be public even when you request `Private`.
- `remove_file` unlinks a non-directory entry, including a symlink. `remove_dir` removes an empty directory. `remove_tree` requires a directory root, rejects filesystem roots and descends through opened directories without following links. The corresponding `_at` functions use an open parent. Recursive operations can make partial progress before failure and provide no isolation from concurrent changes or mounts.
- `rename` and `rename_at` take `NoReplace` or `ReplaceExisting`. Both operate atomically on directory entries. An unavailable atomic operation returns an error. There is no preliminary existence check or cross-device copy fallback.

## Temporary files and publication

`create_temp_dir` returns a private directory path. `create_temp_file` returns a path and the original private read/write handle. The caller owns cleanup. Use `with_temp_file` for scoped cleanup, and `seek(h, 0)` to read the contents back. Passing `None` as the directory selects the host temporary directory.

**Use a directory where other parties cannot swap the temporary entry.** This applies to name-based cleanup and publication, including when you hold an open directory handle.

`replace_file` looks up the parent path again for publication and any cleanup. Keep the whole parent path stable throughout the call. `replace_file_at` uses the same open parent even if it moves. Both stage a fresh file in that directory with the requested creation policy, run the writer, flush, close and atomically rename. Failure before publication triggers cleanup. The old destination stays visible until publication. A symlink at the destination is replaced as an entry. Existing readers can keep using the old file. The new file has its own metadata. Atomic visibility alone provides neither crash durability nor coordination between writers.

## Choosing a portable operation

The ordinary path operations below are implemented by C, the JVM, Node and Python on their usual local POSIX filesystems. Use a trusted, stable base directory, ordinary files, and a single filesystem for atomic moves. Permissions, read-only mounts, concurrent changes and provider restrictions can still cause IO errors. A browser has no host filesystem. For code that also runs there, pass data as `Bytes` or `String`.

**Choose the operation before starting IO.** An `Unsupported` error may come from the callback, publication or cleanup after earlier effects succeeded. Retrying a weaker operation could run a writer twice. Propagate the error whenever the stronger guarantee is necessary.

| When you need | Portable choice | What you give up |
|---|---|---|
| Directory creation without following links | `ensure_dirs(p, policy)` on a trusted path | Directory symlinks are followed |
| Access relative to an open parent | Validate with `is_file_name`, then use `path_join(base, name)` and the path operation | Each lookup can see a different parent |
| Atomic publication through an open parent | `replace_file(p, policy, write)` in a trusted, stable directory | The parent is resolved by path. Publication still needs an atomic same-directory rename |
| Information about an open file | `stat(p)` | A snapshot of the current entry may describe another object |
| Two operations on the same file | Pass the same handle to both | This cannot test two independently opened handles for identity |
| Exclusive output when `NoReplace` is unavailable | `with_new_file(p, policy, write)` | The new file is visible while writing and may be incomplete on failure |
| Recursive deletion | Remove known files with `remove_file` and empty directories with `remove_dir` where typed removal is supported | There is no portable recursive walk with the same protection against symlink races |

Use `DefaultPermissions` only for data that may use the host defaults. If private creation is unavailable, keep sensitive content in memory or report the error. Creating first and changing permissions afterward can expose the contents.

## Backend availability

No runtime reconstructs a path from a directory handle to emulate relative IO.

| Backend | Restrictions |
|---|---|
| C on POSIX | Exclusive rename needs OS support such as Linux `renameat2` or macOS `renameatx_np`. Filesystems can impose additional restrictions. |
| Python on POSIX | Relative operations require the corresponding descriptor support in Python. Atomic `NoReplace` is unavailable. |
| JVM | Path-based symlink and hard link operations use native bytes on Linux and macOS. Directory handles, relative IO, `replace_file_at` and tree removal require `SecureDirectoryStream`. Even then, `create_dir_at`, `create_symlink_at`, `create_hard_link_at`, `read_link_at` and creating missing components with `ensure_dirs_no_follow` are unavailable. Regular files lack `stat_handle`, `same_file`, `set_mode` and `set_mtime`. Use `set_mtime_at` for a regular file or directory. Symlink timestamps are unsupported. Directory sync, extending with `truncate`, and `NoReplace` are unavailable. |
| Node on POSIX | The evaluator can operate on directory descriptors but lacks child lookup through them. This rules out the `_at` operations, `ensure_dirs_no_follow` and `remove_tree`. Hard links are supported on Linux. On macOS the host call follows a source symlink, so `create_hard_link` returns `Unsupported`. No atomic `NoReplace`. Offsets must fit a safe JavaScript integer. |

On the macOS JDK tested here, directory streams lack secure relative operations. Ordinary file and directory removal use separate native calls on that platform. JVM providers without either implementation can return `Unsupported` for typed removal, including temporary cleanup. The new symlink operations return `Unsupported` on Windows. Windows backends may also lack private creation, no-follow opens or POSIX mode support.
