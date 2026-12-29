import VersoManual
import Process

open Verso.Genre Manual

set_option verso.docstring.elabMarkdown false

#doc (Manual) "Advisory Locks and Safe Filesystem Utilities" =>
%%%
tag := "fs-and-lock"
file := "fs-and-lock"
%%%

`Process.Lock` and `Process.FS` bundle cross-process advisory `flock` locking and symlink-safe
POSIX filesystem primitives needed by build tools, worktree managers, and benchmark harnesses.

# Advisory File Locks (`Process.Lock`)
%%%
tag := "lock"
file := "lock"
%%%

{docstring Process.Lock.Guard}

{docstring Process.Lock.Guard.release}

{docstring Process.Lock.acquireExclusive}

{docstring Process.Lock.tryAcquireExclusive}

{docstring Process.Lock.acquireShared}

{docstring Process.Lock.tryAcquireShared}

{docstring Process.Lock.withExclusive}

{docstring Process.Lock.tryWithExclusive}

{docstring Process.Lock.withShared}

{docstring Process.Lock.tryWithShared}

# Safe POSIX Filesystem Helpers (`Process.FS`)
%%%
tag := "fs"
file := "fs"
%%%

{docstring Process.FS.AtomicWriteResult}

{docstring Process.FS.writeFileAtomic}

{docstring Process.FS.writeFileAtomicInDir}

{docstring Process.FS.unlinkSymlinkSafe}

{docstring Process.FS.chmodTreeNoFollow}

{docstring Process.FS.isExecutable}

{docstring Process.FS.lstatType?}

{docstring Process.FS.supportsCowClone}
