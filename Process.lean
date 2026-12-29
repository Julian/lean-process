import Process.Types
import Process.Argv
import Process.FS
import Process.Env
import Process.Exec
import Process.Worker
import Process.Lock

/-!
# `lean-process` (`Process`)

Session-isolated POSIX process execution, persistent line-framed worker IPC,
advisory file locking, safe POSIX filesystem helpers, argv quoting/splitting,
and `PATH`/environment utilities for Lean 4.

Note on namespaces: if a file has `open IO` in scope, Lean's stdlib also defines
`IO.Process` (`run`, `output`, `spawn`) and `IO.FS`; qualify top-level helpers as
`_root_.Process.run` / `_root_.Process.output` or avoid opening `IO` and `Process`
in the same scope.
-/
