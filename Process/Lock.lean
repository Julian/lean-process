module

/-!
# Advisory File Locking ({lit}`Process.Lock`)

Cross-process blocking and non-blocking shared/exclusive {lit}`flock` advisory locks
with symlink/non-regular refusal, RAII {name}`MonadFinally` brackets, and idempotent release.
-/
namespace Process.Lock

/-- Held advisory {lit}`flock` lock guard. Call {lit}`Guard.release` to unlock and drop the underlying
    file handle immediately (idempotent). -/
public structure Guard where private mk ::
  private handleRef : IO.Ref (Option IO.FS.Handle)

/-- Release the advisory lock and drop the open file descriptor immediately (idempotent). -/
public def Guard.release (g : Guard) : BaseIO Unit := do
  match ← g.handleRef.swap none with
  | none   => pure ()
  | some h => discard <| h.unlock.toBaseIO

-- Note: Lean's `IO.FS.Handle.mk` does not expose `O_NOFOLLOW`, so `openLockHandle` performs
-- pre- and post-open `symlinkMetadata` checks to reject non-regular targets (narrow TOCTOU window
-- remains if a concurrent attacker has write access to the lock file's parent directory).
def openLockHandle (path : System.FilePath) : IO (Except String IO.FS.Handle) := do
  let s := path.toString
  if s.isEmpty || s.contains '\x00' || (s.length > 1 && s.endsWith "/") then
    return .error "invalid lock file path"
  match ← path.symlinkMetadata.toBaseIO with
  | .ok m =>
    if m.type != .file then
      return .error s!"refusing to lock non-regular file '{s}'"
  | .error (.noFileOrDirectory ..) => pure ()
  | .error e => return .error (toString e)
  try
    let h ← IO.FS.Handle.mk path .append
    match ← path.symlinkMetadata.toBaseIO with
    | .ok m =>
      if m.type != .file then
        return .error s!"refusing to lock non-regular file '{s}'"
      return .ok h
    | .error e => return .error (toString e)
  catch e =>
    return .error (toString e)

def lockHandleRetry (h : IO.FS.Handle) (exclusive : Bool) : IO Unit := do
  while true do
    try
      h.lock (exclusive := exclusive)
      break
    catch
      | .interrupted .. => continue
      | e => throw e

def tryLockHandleRetry (h : IO.FS.Handle) (exclusive : Bool) : IO Bool := do
  while true do
    try
      return ← h.tryLock (exclusive := exclusive)
    catch
      | .interrupted .. => continue
      | e => throw e
  return false

def acquireAux (path : System.FilePath) (exclusive : Bool) : IO (Except String Guard) := do
  let h ← match ← openLockHandle path with
    | .ok x    => pure x
    | .error e => return .error e
  match ← (lockHandleRetry h exclusive).toBaseIO with
  | .error e => return .error (toString e)
  | .ok () =>
    let ref ← IO.mkRef (some h)
    return .ok { handleRef := ref }

def tryAcquireAux (path : System.FilePath) (exclusive : Bool) :
    IO (Except String (Option Guard)) := do
  let h ← match ← openLockHandle path with
    | .ok x    => pure x
    | .error e => return .error e
  match ← (tryLockHandleRetry h exclusive).toBaseIO with
  | .error e  => return .error (toString e)
  | .ok false => return .ok none
  | .ok true  =>
    let ref ← IO.mkRef (some h)
    return .ok (some { handleRef := ref })

/-- Acquire a blocking exclusive {lit}`flock(LOCK_EX)` on {name}`path`. Call {name}`Guard.release` when done. -/
public def acquireExclusive (path : System.FilePath) : IO (Except String Guard) :=
  acquireAux path true

/-- Try to acquire a non-blocking exclusive {lit}`flock(LOCK_EX | LOCK_NB)` on {name}`path`. -/
public def tryAcquireExclusive (path : System.FilePath) : IO (Except String (Option Guard)) :=
  tryAcquireAux path true

/-- Acquire a blocking shared {lit}`flock(LOCK_SH)` on {name}`path`. Call {name}`Guard.release` when done. -/
public def acquireShared (path : System.FilePath) : IO (Except String Guard) :=
  acquireAux path false

/-- Try to acquire a non-blocking shared {lit}`flock(LOCK_SH | LOCK_NB)` on {name}`path`. -/
public def tryAcquireShared (path : System.FilePath) : IO (Except String (Option Guard)) :=
  tryAcquireAux path false

/-- Run {name}`k` while holding an exclusive {lit}`flock(LOCK_EX)` on {name}`path`, always releasing in {lit}`finally`. -/
public def withExclusive [Monad m] [MonadFinally m] [MonadLiftT IO m]
    (path : System.FilePath) (k : m α) : m (Except String α) := do
  let g ← match ← (liftM (m := IO) (acquireExclusive path)) with
    | .ok x    => pure x
    | .error e => return .error e
  try
    return .ok (← k)
  finally
    liftM (m := IO) (g.release : IO Unit)

/-- Try to acquire a non-blocking exclusive {lit}`flock(LOCK_EX | LOCK_NB)` on {name}`path`.
    Returns {lit}`.ok none` immediately if contended, or {lit}`.ok (some result)` after running {name}`k`. -/
public def tryWithExclusive [Monad m] [MonadFinally m] [MonadLiftT IO m]
    (path : System.FilePath) (k : m α) : m (Except String (Option α)) := do
  match ← (liftM (m := IO) (tryAcquireExclusive path)) with
  | .error e    => return .error e
  | .ok none    => return .ok none
  | .ok (some g) =>
    try
      return .ok (some (← k))
    finally
      liftM (m := IO) (g.release : IO Unit)

/-- Run {name}`k` while holding a shared {lit}`flock(LOCK_SH)` on {name}`path`, always releasing in {lit}`finally`. -/
public def withShared [Monad m] [MonadFinally m] [MonadLiftT IO m]
    (path : System.FilePath) (k : m α) : m (Except String α) := do
  let g ← match ← (liftM (m := IO) (acquireShared path)) with
    | .ok x    => pure x
    | .error e => return .error e
  try
    return .ok (← k)
  finally
    liftM (m := IO) (g.release : IO Unit)

/-- Try to acquire a non-blocking shared {lit}`flock(LOCK_SH | LOCK_NB)` on {name}`path`.
    Returns {lit}`.ok none` immediately if an exclusive lock is held, or {lit}`.ok (some result)` after running {name}`k`. -/
public def tryWithShared [Monad m] [MonadFinally m] [MonadLiftT IO m]
    (path : System.FilePath) (k : m α) : m (Except String (Option α)) := do
  match ← (liftM (m := IO) (tryAcquireShared path)) with
  | .error e    => return .error e
  | .ok none    => return .ok none
  | .ok (some g) =>
    try
      return .ok (some (← k))
    finally
      liftM (m := IO) (g.release : IO Unit)

end Process.Lock
