module

public import Process.Types
public import Process.Argv
public import Process.FS
public import Process.Env
public import Process.Exec
public import Process.Worker
public import Process.Lock

/-!
# {lit}`process` ({lit}`lean-process`)

Session-isolated POSIX process execution, persistent line-framed worker IPC,
advisory {lit}`flock` locking, safe POSIX filesystem helpers, shell-style {lit}`argv`
quoting/splitting, and {lit}`PATH`/environment utilities for Lean 4.

## Modules

* {module}`Process.Types` — core configuration, command builder, exit status, telemetry, and result types.
* {module}`Process.Exec` — one-shot session-isolated process execution and live {name}`Process.pidUsage` / {name}`Process.pgroupAnonMemBytes` telemetry.
* {module}`Process.Worker` — persistent line-framed bidirectional worker processes.
* {module}`Process.Lock` — cross-process shared and exclusive {lit}`flock` advisory locks.
* {module}`Process.FS` — atomic writes, symlink-safe unlink, recursive {lit}`chmod` without following symlinks, executable checks, and CoW clone detection.
* {module}`Process.Argv` — POSIX shell quoting, joining, and splitting.
* {module}`Process.Env` — environment variable validation, encoding, and {lit}`PATH` lookup.

## Namespace note

If a module has {lit}`open IO` in scope alongside {lit}`import Process`, Lean's standard library also
defines {lit}`IO.Process` ({name}`IO.Process.run`, {name}`IO.Process.output`, {name}`IO.Process.spawn`)
and {lit}`IO.FS`. Qualify top-level helpers as {lit}`_root_.Process.run` / {lit}`_root_.Process.output`,
or avoid opening both {lit}`IO` and {lit}`Process` in the same scope.
-/
