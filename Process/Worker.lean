import Std.Sync.Channel
import Std.Sync.Mutex
import Std.Internal.UV.Timer
import Process.Types
import Process.FS
import Process.Env
import Process.Exec

/-!
# Persistent Line-Framed Worker IPC ({lit}`Process.Worker`)

Session-isolated persistent worker processes with bounded line-framed stdout reading,
continuous tail stderr draining, wall-clock IPC timeouts, and single-flight idempotent
shutdown with process-group orphan cleanup.
-/
namespace Process.Worker

/-- Outcome of reading a single newline-delimited line from a persistent worker's stdout. -/
inductive ReadLine where
  /-- Complete decoded line (trailing {lit}`\r\n` or {lit}`\n` stripped). -/
  | line (text : String)
  /-- Worker stdout reached EOF or the handle has been closed. -/
  | eof
  /-- Read timeout expired before a full line became available. -/
  | timedOut
  /-- Incoming line exceeded {lit}`Options.maxLineBytes` (remainder of that line is discarded). -/
  | lineTooLong
  deriving Repr, BEq

instance : Inhabited ReadLine := ⟨.eof⟩

/-- Configuration options for spawning a persistent bidirectional worker process. -/
structure Options where
  /-- Optional working directory for the worker ({name}`Option.none` inherits parent CWD). -/
  cwd            : Option System.FilePath := none
  /-- Environment variable policy for the worker process. -/
  env            : EnvPolicy := .inherit #[]
  /-- Maximum raw bytes per stdout line before {lit}`\n` (including any trailing {lit}`\r`). -/
  maxLineBytes   : Nat := 4 * 1024 * 1024
  /-- Maximum trailing stderr bytes retained in memory while continuously draining stderr ({lean}`0` discards all stderr). -/
  maxStderrBytes : Nat := 64 * 1024
  /-- macOS Apple Silicon only: opt-in to promoting parent QoS and launching via {lit}`/usr/sbin/taskpolicy -a --`.
      Caveat: because {lit}`/usr/sbin/taskpolicy` is SIP-protected, macOS {lit}`dyld` strips {lit}`DYLD_*`
      environment variables when {lit}`preferPCores := true`. -/
  preferPCores   : Bool := false
  deriving Repr, BEq, Inhabited

/-- Outcome returned when closing a worker process.
    Note: Lean's {name}`IO.Process.Child.wait` encodes POSIX signal termination as {lit}`128 + sig`,
    which shares the {lit}`129..255` range with explicit high exit codes ({lit}`rawExitCode` preserves the
    unmodified value returned by {name}`IO.Process.Child.wait`). -/
structure CloseResult where
  /-- Decoded {name}`ExitStatus` derived from {lit}`rawExitCode`. -/
  status      : ExitStatus
  /-- Unmodified status code returned by {name}`IO.Process.Child.wait`. -/
  rawExitCode : UInt32
  /-- Bounded trailing bytes captured from the worker's stderr. -/
  stderrBytes : ByteArray
  deriving Repr, BEq, Inhabited

/-- Signed exit-code view (delegates to {name}`ExitStatus.toInt`). -/
def CloseResult.exitCode (r : CloseResult) : Int :=
  r.status.toInt

/-- Lossy UTF-8 view of the captured trailing stderr bytes. -/
def CloseResult.stderr (r : CloseResult) : String :=
  String.fromUTF8Lossy r.stderrBytes

/-- {lean}`true` iff the worker exited normally with status {lit}`0`. -/
def CloseResult.succeeded (r : CloseResult) : Bool :=
  r.status == .exited 0

private def clampTimeoutMs (timeoutMs : Nat) : UInt64 :=
  (min timeoutMs (UInt64.size - 1)).toUInt64

-- Wait for `t` to finish within `timeoutMs` using a one-shot libuv timer (used for short timeouts
-- and shutdown paths where we do not want to disturb or rely on the long-lived cached timer).
private def waitTaskOneShot (t : Task α) (timeoutMs : Option Nat) : BaseIO (Option α) := do
  match timeoutMs with
  | none => return some (← IO.wait t)
  | some 0 =>
    if ← IO.hasFinished t then return some t.get
    return none
  | some ms =>
    if ← IO.hasFinished t then
      return some t.get
    let timer ← match ← (Std.Internal.UV.Timer.mk (clampTimeoutMs ms) false).toBaseIO with
      | .ok tm   => pure tm
      | .error _ => return if ← IO.hasFinished t then some t.get else none
    let res ←
      try
        match ← timer.nextResult.toBaseIO with
        | .error _ => pure none
        | .ok p =>
          let tRes : Task (Option α) := t.map (sync := true) some
          let tTimeout : Task (Option α) := p.result?.map (sync := true) (fun _ => none)
          IO.waitAny [tRes, tTimeout]
      finally
        discard <| timer.stop.toBaseIO
    match res with
    | some a => return some a
    | none =>
      if ← IO.hasFinished t then return some t.get
      return none

-- Pre-mapped sentinel tasks attached ONCE per cached timer so repeated `IO.waitAny` calls never
-- allocate `Task.map` closures or grow `m_dependent_tasks` on long-lived workers.
private structure CachedTimer where
  timer            : Std.Internal.UV.Timer
  promise          : IO.Promise (Except IO.Error Unit)
  timeoutWriteTask : Task (Option Bool)
  timeoutReadTask  : Task (Option ReadLine)
  fireAtNs         : Nat

private inductive WritePayload where
  | bytes (data : ByteArray)
  | line  (text : String)

private structure InQueueState where
  queue  : Array (WritePayload × IO.Promise Bool) := #[]
  head   : Nat := 0
  closed : Bool := false

private def decodeChildWaitStatus (code : UInt32) : ExitStatus :=
  if code > 128 && code < 256 then .signaled (UInt8.ofNat (code.toNat - 128))
  else if code < 256 then .exited (UInt8.ofNat code.toNat)
  else .unknown

/-- Resolve {name}`exe` against {name}`cwd?` and child {lit}`PATH` (honoring {name}`EnvPolicy.clear` and {name}`EnvPolicy.inherit`
    overrides/unsets). Used both to pre-validate before {lit}`/usr/sbin/taskpolicy -a --` (which otherwise
    exits 66) AND to enforce consistent {lit}`PATH` / {name}`cwd?` resolution across platforms. -/
private def resolveWorkerExec (exe : String) (cwd? : Option System.FilePath) (env : EnvPolicy) :
    IO (Except String String) := do
  let cwdStr := match cwd? with | some d => d.toString | none => ""
  if !cwdStr.isEmpty then
    if cwdStr.contains '\x00' || !(← (System.FilePath.mk cwdStr).isDir) then
      return .error s!"worker cwd does not exist: '{cwdStr}'"
  if exe.isEmpty || exe.contains '\x00' then
    return .error "worker executable is empty or contains NUL"
  if exe.contains '/' then
    let target : System.FilePath :=
      if exe.startsWith "/" || cwdStr.isEmpty then ⟨exe⟩
      else System.FilePath.mk cwdStr / exe
    if !(← Process.FS.isExecutable target) then
      return .error s!"worker exec failed: '{exe}' not found or not executable"
    return .ok exe
  let mut pathVal? : Option String ← match env with
    | .clear vars =>
      let mut pv : Option String := none
      for (k, v) in vars do
        if k == "PATH" then pv := some v
      pure pv
    | .inherit overrides =>
      let mut pv ← IO.getEnv "PATH"
      for (k, v?) in overrides do
        if k == "PATH" then pv := v?
      pure pv
  let pathStr := pathVal?.getD "/usr/bin:/bin"
  if pathStr.isEmpty then
    return .error s!"worker exec failed: '{exe}' not found in empty PATH"
  for dir in pathStr.splitOn ":" do
    let cand : System.FilePath :=
      if dir.isEmpty then
        if cwdStr.isEmpty then ⟨s!"./{exe}"⟩ else System.FilePath.mk cwdStr / exe
      else if dir.startsWith "/" || cwdStr.isEmpty then
        System.FilePath.mk dir / exe
      else
        System.FilePath.mk cwdStr / dir / exe
    if ← Process.FS.isExecutable cand then
      let execPath :=
        if dir.isEmpty then s!"./{exe}"
        else (System.FilePath.mk dir / exe).toString
      return .ok execPath
  return .error s!"worker exec failed: '{exe}' not found in PATH"

/-- Session-isolated POSIX worker process handle built on {name}`IO.Process.spawn` with {lit}`setsid := true`,
    providing optional Apple Silicon P-core QoS / {lit}`taskpolicy -a --`, process-group cleanup,
    continuous bounded tail stderr draining, and parent-enforced wall-clock IPC timeouts. -/
structure Handle where private mk ::
  private child          : IO.Process.Child { stdin := .null, stdout := .piped, stderr := .piped }
  private closedRef      : IO.Ref Bool
  private writeBrokenRef : IO.Ref Bool
  private closePromiseMu : Std.Mutex (Option (IO.Promise CloseResult))
  private inMu           : Std.Mutex InQueueState
  private inCv           : Std.Condvar
  private outCh          : Std.CloseableChannel ReadLine
  private pendingRecvMu  : Std.Mutex (Option (Task (Option ReadLine)))
  private timerMu        : Std.Mutex (Option CachedTimer)
  private errTailMu      : Std.Mutex (ByteArray × ByteArray)
  private maxStderrBytes : Nat
  private inTask         : Task (Except IO.Error Unit)
  private outTask        : Task (Except IO.Error Unit)
  private errTask        : Task (Except IO.Error ByteArray)

private def closeInQueue (inMu : Std.Mutex InQueueState) (inCv : Std.Condvar) : BaseIO Unit := do
  let pending ← inMu.atomically do
    let st ← get
    let rem := st.queue.extract st.head st.queue.size
    set ({ queue := #[], head := 0, closed := true } : InQueueState)
    return rem
  inCv.notifyAll
  for (_, done) in pending do
    done.resolve false

private def Handle.stopCachedTimer (w : Handle) : BaseIO Unit := do
  let old? ← w.timerMu.atomically do
    let cur ← get
    set (none : Option CachedTimer)
    return cur
  if let some ct := old? then
    discard <| ct.timer.stop.toBaseIO

-- Obtain a cached timer firing at or before `deadlineNs`, creating/replacing it only when absent,
-- already fired, or firing after `deadlineNs`.
private def Handle.getCachedTimer (w : Handle) (deadlineNs remMs : Nat) : BaseIO (Option CachedTimer) := do
  let reused? ← w.timerMu.atomically do
    match ← get with
    | some ct =>
      if !(← IO.hasFinished ct.promise.result?) && ct.fireAtNs <= deadlineNs then
        return some ct
      else
        return none
    | none => return none
  if reused?.isSome then
    return reused?
  let tm ← match ← (Std.Internal.UV.Timer.mk (clampTimeoutMs remMs) false).toBaseIO with
    | .ok tm   => pure tm
    | .error _ => return none
  match ← tm.nextResult.toBaseIO with
  | .error _ =>
    discard <| tm.stop.toBaseIO
    return none
  | .ok p =>
    let nowArm ← IO.monoNanosNow
    let ct : CachedTimer := {
      timer            := tm
      promise          := p
      timeoutWriteTask := p.result?.map (sync := true) (fun _ => none)
      timeoutReadTask  := p.result?.map (sync := true) (fun _ => some .timedOut)
      fireAtNs         := nowArm + remMs * 1000000
    }
    let (stopped, old?) ← w.timerMu.atomically do
      let prev ← get
      if ← w.closedRef.get then
        return (true, some ct)
      set (some ct)
      return (false, prev)
    if let some old := old? then
      discard <| old.timer.stop.toBaseIO
    if stopped then return none
    return some ct

-- Tail-recursive deadline wait for write completion (`Task (Option Bool)`), zero `Task.map` per call.
private partial def Handle.waitWriteLoop (w : Handle) (t : Task (Option Bool))
    (deadlineNs remMs : Nat) : BaseIO (Option (Option Bool)) := do
  if ← IO.hasFinished t then
    return some t.get
  if remMs < 250 then
    return ← waitTaskOneShot t (some remMs)
  match ← w.getCachedTimer deadlineNs remMs with
  | none =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ct =>
    match ← IO.waitAny [t, ct.timeoutWriteTask] with
    | some ok => return some (some ok)
    | none =>
      if ← IO.hasFinished t then
        return some t.get
      let now ← IO.monoNanosNow
      if now >= deadlineNs then
        return none
      let nextRem := max 1 ((deadlineNs - now + 999999) / 1000000)
      w.waitWriteLoop t deadlineNs nextRem

private def Handle.waitWrite (w : Handle) (t : Task (Option Bool)) (timeoutMs : Option Nat) :
    BaseIO (Option (Option Bool)) := do
  match timeoutMs with
  | none => return some (← IO.wait t)
  | some 0 =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ms =>
    if ← IO.hasFinished t then return some t.get
    if ms < 250 then return ← waitTaskOneShot t (some ms)
    let now ← IO.monoNanosNow
    w.waitWriteLoop t (now + ms * 1000000) ms

-- Tail-recursive deadline wait for line receipt (`Task (Option ReadLine)`), zero `Task.map` per call.
private partial def Handle.waitReadLoop (w : Handle) (t : Task (Option ReadLine))
    (deadlineNs remMs : Nat) : BaseIO (Option (Option ReadLine)) := do
  if ← IO.hasFinished t then
    return some t.get
  if remMs < 250 then
    return ← waitTaskOneShot t (some remMs)
  match ← w.getCachedTimer deadlineNs remMs with
  | none =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ct =>
    match ← IO.waitAny [t, ct.timeoutReadTask] with
    | some .timedOut =>
      if ← IO.hasFinished t then
        return some t.get
      let now ← IO.monoNanosNow
      if now >= deadlineNs then
        return none
      let nextRem := max 1 ((deadlineNs - now + 999999) / 1000000)
      w.waitReadLoop t deadlineNs nextRem
    | other => return some other

private def Handle.waitRead (w : Handle) (t : Task (Option ReadLine)) (timeoutMs : Option Nat) :
    BaseIO (Option (Option ReadLine)) := do
  match timeoutMs with
  | none => return some (← IO.wait t)
  | some 0 =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ms =>
    if ← IO.hasFinished t then return some t.get
    if ms < 250 then return ← waitTaskOneShot t (some ms)
    let now ← IO.monoNanosNow
    w.waitReadLoop t (now + ms * 1000000) ms

private def trimTrailingCR (bs : ByteArray) : ByteArray := Id.run do
  let mut n := bs.size
  while n > 0 && bs.get! (n - 1) == 0x0d do
    n := n - 1
  if n == bs.size then bs else bs.extract 0 n

private def combineErrTail (maxBytes : Nat) (prev curr : ByteArray) : ByteArray :=
  if maxBytes == 0 then ByteArray.empty
  else
    let total := prev.size + curr.size
    if total == 0 then ByteArray.empty
    else if total <= maxBytes then
      if prev.isEmpty then curr
      else if curr.isEmpty then prev
      else
        let out := ByteArray.emptyWithCapacity total
        let out := prev.copySlice 0 out 0 prev.size false
        curr.copySlice 0 out prev.size curr.size false
    else if curr.size >= maxBytes then
      curr.extract (curr.size - maxBytes) curr.size
    else
      let needPrev := maxBytes - curr.size
      let prevStart := prev.size - needPrev
      let out := ByteArray.emptyWithCapacity maxBytes
      let out := prev.copySlice prevStart out 0 needPrev false
      curr.copySlice 0 out needPrev curr.size false

private def updateErrTail (maxBytes : Nat) (prev curr chunk : ByteArray) : ByteArray × ByteArray :=
  if maxBytes == 0 || chunk.isEmpty then (prev, curr)
  else if chunk.size >= maxBytes then
    (ByteArray.empty, chunk.extract (chunk.size - maxBytes) chunk.size)
  else
    let curr' := curr ++ chunk
    if curr'.size >= maxBytes then
      (curr', ByteArray.emptyWithCapacity maxBytes)
    else
      (prev, curr')

private partial def readHandleRetry (h : IO.FS.Handle) (n : USize) : IO ByteArray := do
  try
    h.read n
  catch
    | .interrupted .. => readHandleRetry h n
    | _ => return ByteArray.empty

private partial def drainHandleDiscard (h : IO.FS.Handle) : IO Unit := do
  let chunk ← readHandleRetry h 4096
  if !chunk.isEmpty then
    drainHandleDiscard h

private partial def outReadLoop (stdout : IO.FS.Handle) (closedRef : IO.Ref Bool)
    (outCh : Std.CloseableChannel ReadLine) (maxLineBytes : Nat)
    (buf : ByteArray) (overCap : Bool) (counter : Nat) : IO Unit := do
  let b1 ← readHandleRetry stdout 1
  if b1.isEmpty then
    if !overCap && !buf.isEmpty then
      let lineBytes := trimTrailingCR buf
      let item := ReadLine.line (String.fromUTF8Lossy lineBytes)
      if !(← outCh.trySend item) then
        discard <| IO.wait (← outCh.send item)
    try outCh.close catch _ => pure ()
    return
  let byte := b1.get! 0
  if byte == 0x0a then
    if ← closedRef.get then
      drainHandleDiscard stdout
      return
    if overCap then
      outReadLoop stdout closedRef outCh maxLineBytes buf false 0
    else
      let lineBytes := trimTrailingCR buf
      let item := ReadLine.line (String.fromUTF8Lossy lineBytes)
      let sent ←
        if ← outCh.trySend item then pure true
        else match ← IO.wait (← outCh.send item) with
          | .ok ()   => pure true
          | .error _ => pure false
      if !sent then
        drainHandleDiscard stdout
        return
      outReadLoop stdout closedRef outCh maxLineBytes (ByteArray.emptyWithCapacity (min 512 maxLineBytes)) false 0
  else if overCap then
    let counter' := counter + 1
    if counter' >= 4096 then
      if ← closedRef.get then
        drainHandleDiscard stdout
        return
      outReadLoop stdout closedRef outCh maxLineBytes buf true 0
    else
      outReadLoop stdout closedRef outCh maxLineBytes buf true counter'
  else if buf.size >= maxLineBytes then
    let sent ←
      if ← outCh.trySend .lineTooLong then pure true
      else match ← IO.wait (← outCh.send .lineTooLong) with
        | .ok ()   => pure true
        | .error _ => pure false
    if !sent then
      drainHandleDiscard stdout
      return
    outReadLoop stdout closedRef outCh maxLineBytes ByteArray.empty true 0
  else
    let buf' := buf.push byte
    let counter' := counter + 1
    if counter' >= 4096 then
      if ← closedRef.get then
        drainHandleDiscard stdout
        return
      outReadLoop stdout closedRef outCh maxLineBytes buf' false 0
    else
      outReadLoop stdout closedRef outCh maxLineBytes buf' false counter'

/-- Spawn a persistent session-isolated worker process with line-framed stdout and bounded tail stderr. -/
def spawn (argv : Array String) (opts : Options := {}) : IO (Except String Handle) := do
  if argv.isEmpty || argv[0]!.isEmpty then
    return .error "worker argv must be non-empty"
  for tok in argv do
    if tok.contains '\x00' then
      return .error "worker argv cannot contain NUL"
  if let some d := opts.cwd then
    if d.toString.isEmpty then
      return .error "worker cwd cannot be empty"
  let (inheritEnv, spawnEnv) ← match Process.Env.encodeForSpawn opts.env with
    | .ok x    => pure x
    | .error e => return .error e
  let hetero ← if opts.preferPCores then Process.promoteToPCores else Process.hasHeterogeneousCores
  let useTp ←
    if opts.preferPCores && hetero && argv[0]! != "/usr/sbin/taskpolicy" then
      Process.FS.isExecutable ⟨"/usr/sbin/taskpolicy"⟩
    else pure false
  let mut spawnExe := argv[0]!
  let pathTouched := match opts.env with
    | .clear _          => true
    | .inherit overrides => overrides.any fun (k, _) => k == "PATH"
  let emptyInheritedPath ←
    if pathTouched then pure false
    else pure ((← IO.getEnv "PATH") == some "")
  if useTp || (!spawnExe.contains '/' && (pathTouched || opts.cwd.isSome || emptyInheritedPath)) then
    match ← resolveWorkerExec spawnExe opts.cwd opts.env with
    | .error e => return .error e
    | .ok resolved =>
      if !useTp then
        spawnExe := resolved
  else if let some d := opts.cwd then
    let ds := d.toString
    if ds.contains '\x00' || !(← d.isDir) then
      return .error s!"worker cwd does not exist: '{ds}'"
  let (cmd, args) :=
    if useTp then ("/usr/sbin/taskpolicy", #["-a", "--"] ++ argv)
    else (spawnExe, argv.extract 1 argv.size)
  let spawnArgs : IO.Process.SpawnArgs := {
    cmd
    args
    cwd := opts.cwd
    env := spawnEnv
    inheritEnv
    setsid := true
    stdin := .piped
    stdout := .piped
    stderr := .piped
  }
  let rawChild ← match ← (IO.Process.spawn spawnArgs).toBaseIO with
    | .ok c    => pure c
    | .error e => return .error (toString e)
  let (stdinHandle, child) ← rawChild.takeStdin
  let closedRef ← IO.mkRef false
  let writeBrokenRef ← IO.mkRef false
  let closePromiseMu ← Std.Mutex.new (none : Option (IO.Promise CloseResult))
  let inMu ← Std.Mutex.new ({} : InQueueState)
  let inCv ← Std.Condvar.new
  let outCh ← Std.CloseableChannel.new (some 16)
  let pendingRecvMu ← Std.Mutex.new (none : Option (Task (Option ReadLine)))
  let timerMu ← Std.Mutex.new (none : Option CachedTimer)
  let errTailMu ← Std.Mutex.new (ByteArray.empty, ByteArray.empty)
  let maxLineBytes := opts.maxLineBytes
  let maxStderrBytes := opts.maxStderrBytes

  let inTask ← IO.asTask (prio := .dedicated) do
    let h := stdinHandle
    while true do
      let next? ← inMu.atomically do
        inCv.waitUntil inMu.mutex do
          let st ← get
          return st.head < st.queue.size || st.closed
        let st ← get
        if hIdx : st.head < st.queue.size then
          let item := st.queue[st.head]
          let nextHead := st.head + 1
          if nextHead >= st.queue.size then
            set ({ st with queue := #[], head := 0 } : InQueueState)
          else if nextHead >= 16 then
            set ({ st with queue := st.queue.extract nextHead st.queue.size, head := 0 } : InQueueState)
          else
            set ({ st with head := nextHead } : InQueueState)
          return some item
        else
          return none
      match next? with
      | none => break
      | some (payload, done) =>
        let ok ←
          if ← writeBrokenRef.get then
            pure false
          else
            try
              match payload with
              | .bytes bs =>
                if !bs.isEmpty then
                  h.write bs
                  h.flush
              | .line s =>
                if !s.isEmpty then
                  h.putStr s
                h.putStr "\n"
                h.flush
              pure true
            catch _ =>
              pure false
        done.resolve ok
        if !ok then
          closeInQueue inMu inCv
          break

  let outTask ← IO.asTask (prio := .dedicated) do
    -- Read via `read 1` (buffered inside libc `FILE*`) so interactive line replies return
    -- immediately at `\n` without blocking for 4 KiB while handling raw NUL / non-UTF-8 bytes
    -- and strictly capping per-line memory at `maxLineBytes`.
    outReadLoop child.stdout closedRef outCh maxLineBytes
      (ByteArray.emptyWithCapacity (min 512 maxLineBytes)) false 0

  let errTask ← IO.asTask (prio := .dedicated) do
    if maxStderrBytes == 0 then
      drainHandleDiscard child.stderr
      return ByteArray.empty
    -- Read via `read 1` (buffered inside libc `FILE*`) so small (< 4 KiB) stderr tracebacks
    -- are delivered immediately instead of blocking inside `fread(..., 4096)` if an orphaned
    -- grandchild keeps the write end open.
    let mut localBuf := ByteArray.emptyWithCapacity (min 512 maxStderrBytes)
    let mut seenBytes : Nat := 0
    let flushLocal (buf : ByteArray) : IO Unit := do
      if buf.isEmpty then return
      errTailMu.atomically do
        let (prev, curr) ← get
        set (ByteArray.empty, ByteArray.empty)
        set (updateErrTail maxStderrBytes prev curr buf)
    while true do
      let b1 ← readHandleRetry child.stderr 1
      if b1.isEmpty then
        flushLocal localBuf
        break
      seenBytes := seenBytes + 1
      if seenBytes <= 256 then
        flushLocal b1
      else
        let byte := b1.get! 0
        localBuf := localBuf.push byte
        if byte == 0x0a || localBuf.size >= 512 then
          flushLocal localBuf
          localBuf := ByteArray.emptyWithCapacity (min 512 maxStderrBytes)
    errTailMu.atomically do
      let (prev, curr) ← get
      return combineErrTail maxStderrBytes prev curr

  return .ok {
    child, closedRef, writeBrokenRef, closePromiseMu, inMu, inCv, outCh, pendingRecvMu,
    timerMu, errTailMu, maxStderrBytes, inTask, outTask, errTask
  }

/-- Live child PID ({lit}`0` once closed). -/
def Handle.pid (w : Handle) : BaseIO UInt32 := do
  if ← w.closedRef.get then return 0
  return w.child.pid

/-- Query live resource telemetry for this worker (empty {name}`ResourceUsage` once closed or on non-macOS). -/
def Handle.usage (w : Handle) : IO ResourceUsage := do
  let p ← w.pid
  if p == 0 then return {}
  Process.pidUsage p

private def Handle.writePayload (w : Handle) (payload : WritePayload) (timeoutMs : Option Nat) : IO Bool := do
  if (← w.closedRef.get) || (← w.writeBrokenRef.get) then return false
  if timeoutMs == some 0 then return false
  let done ← IO.Promise.new
  let queued ← w.inMu.atomically do
    let st ← get
    if st.closed then return false
    set ({ st with queue := st.queue.push (payload, done) } : InQueueState)
    return true
  if !queued then return false
  w.inCv.notifyOne
  match ← w.waitWrite done.result? timeoutMs with
  | some (some ok) => return ok
  | some none      => return false
  | none =>
    -- `inTask` is blocked on a full stdin pipe and cannot drop `stdinHandle` to signal EOF.
    w.writeBrokenRef.set true
    return false

/-- Write raw {name}`data` to the worker's stdin and flush, returning {lean}`false` on EOF/EPIPE/timeout/closed.
    Note: an empty {name}`ByteArray` is a no-op returning whether the worker write channel is still open
    and healthy. Passing {lean}`some 0` for {name}`timeoutMs` fails immediately ({lean}`false`) without enqueueing or
    poisoning the worker. A positive timeout that expires marks stdin broken so subsequent writes
    fail fast and {lit}`close` escalates immediately to {lit}`SIGKILL`. -/
def Handle.writeBytes (w : Handle) (data : ByteArray) (timeoutMs : Option Nat := some 30000) : IO Bool := do
  let inClosed ← w.inMu.atomically do return (← get).closed
  if (← w.closedRef.get) || (← w.writeBrokenRef.get) || inClosed then return false
  if data.isEmpty then return true
  w.writePayload (.bytes data) timeoutMs

/-- Write {name}`line` followed by {lit}`\n` to the worker's stdin and flush. -/
def Handle.writeLine (w : Handle) (line : String) (timeoutMs : Option Nat := some 30000) : IO Bool :=
  w.writePayload (.line line) timeoutMs

/-- Read one newline-delimited line from the worker's stdout ({name}`Option.none` waits indefinitely; {lean}`some 0` polls without blocking). -/
def Handle.readLine (w : Handle) (timeoutMs : Option Nat := some 300000) : IO ReadLine := do
  if ← w.closedRef.get then
    return .eof
  let pending? ← w.pendingRecvMu.atomically do
    let cur ← get
    set (none : Option (Task (Option ReadLine)))
    return cur
  match pending? with
  | some t =>
    match ← w.waitRead t timeoutMs with
    | some (some r) => return r
    | some none     => return .eof
    | none =>
      if !(← w.closedRef.get) then
        w.pendingRecvMu.atomically do set (some t)
      return .timedOut
  | none =>
    if let some r ← w.outCh.tryRecv then
      return r
    if ← w.outCh.isClosed then
      if let some r ← w.outCh.tryRecv then return r
      return .eof
    match timeoutMs with
    | some 0 =>
      if let some r ← w.outCh.tryRecv then return r
      if ← w.outCh.isClosed then return .eof
      return .timedOut
    | _ =>
      let t ← w.outCh.recv
      match ← w.waitRead t timeoutMs with
      | some (some r) => return r
      | some none     => return .eof
      | none =>
        if !(← w.closedRef.get) then
          w.pendingRecvMu.atomically do set (some t)
        return .timedOut

/-- Idempotent, single-flight worker shutdown and reap.
    Closes stdin (signaling EOF), optionally sends {lit}`SIGTERM` to the session when {name}`sendTerm` is {lean}`true`,
    waits up to {name}`graceMs` before escalating to {lit}`SIGKILL` ({lean}`0` kills immediately),
    sweeps any orphaned grandchildren holding stdout/stderr open, and returns the captured tail stderr.
    Note: post-{name}`IO.Process.Child.wait` orphan sweeps via {name}`IO.Process.Child.kill` operate on the child's session/process group. -/
def Handle.close (w : Handle) (graceMs : Nat := 2000) (sendTerm : Bool := false) : IO CloseResult := do
  let claim ← w.closePromiseMu.atomically do
    match ← get with
    | some existing => return Sum.inr existing
    | none =>
      let p ← IO.Promise.new
      set (some p)
      return Sum.inl p
  let closePromise : IO.Promise CloseResult ← match claim with
    | .inr existing =>
      return (← IO.wait existing.result?).getD { status := .unknown, rawExitCode := 0, stderrBytes := ByteArray.empty }
    | .inl p        => pure p
  w.closedRef.set true
  closeInQueue w.inMu w.inCv
  try w.outCh.close catch _ => pure ()
  w.pendingRecvMu.atomically do set (none : Option (Task (Option ReadLine)))
  w.stopCachedTimer
  let effectiveGraceMs := if ← w.writeBrokenRef.get then 0 else graceMs
  let mut killed := false
  let codeRes ←
    if effectiveGraceMs == 0 then
      try w.child.kill (force := true) catch _ => pure ()
      killed := true
      w.child.wait.toBaseIO
    else
      if sendTerm then
        try w.child.kill (force := false) catch _ => pure ()
      let waitTask ← IO.asTask (prio := .dedicated) w.child.wait
      match ← waitTaskOneShot waitTask (some effectiveGraceMs) with
      | some res => pure res
      | none =>
        try w.child.kill (force := true) catch _ => pure ()
        killed := true
        IO.wait waitTask
  let (status, rawExitCode) : ExitStatus × UInt32 := match codeRes with
    | .ok c    => (decodeChildWaitStatus c, c)
    | .error _ => (.unknown, 0)
  if !killed then
    if !(← IO.hasFinished w.errTask) || !(← IO.hasFinished w.outTask) then
      discard <| waitTaskOneShot w.errTask (some 50)
      if !(← IO.hasFinished w.outTask) then
        discard <| waitTaskOneShot w.outTask (some 50)
      if !(← IO.hasFinished w.errTask) || !(← IO.hasFinished w.outTask) then
        try w.child.kill (force := true) catch _ => pure ()
  let errBytes ← match ← waitTaskOneShot w.errTask (some 200) with
    | some (.ok bs) => pure bs
    | _ =>
      w.errTailMu.atomically do
        let (prev, curr) ← get
        return combineErrTail w.maxStderrBytes prev curr
  discard <| waitTaskOneShot w.outTask (some 200)
  discard <| waitTaskOneShot w.inTask (some 200)
  let res : CloseResult := { status, rawExitCode, stderrBytes := errBytes }
  closePromise.resolve res
  return res

/-- Immediately {lit}`SIGKILL` and reap the worker without waiting for {lit}`graceMs`. -/
def Handle.abort (w : Handle) : IO CloseResult :=
  w.close (graceMs := 0)

/-- Scoped RAII bracket around a worker handle, polymorphic over any monad supporting
    {name}`MonadFinally` and {name}`MonadLiftT` {name}`IO`.
    Calls {name}`Handle.close` with {name}`graceMs` and {name}`sendTerm` on normal return (idempotent if
    {name}`k` already called {name}`Handle.close` to inspect {name}`CloseResult`) and calls {name}`Handle.abort`
    on uncaught exception so unwinding never stalls waiting for a wedged worker. -/
def withWorker [Monad m] [MonadFinally m] [MonadLiftT IO m]
    (argv : Array String) (k : Handle → m α)
    (opts : Options := {}) (graceMs : Nat := 2000) (sendTerm : Bool := false) :
    m (Except String α) := do
  let w ← match ← (liftM (m := IO) (spawn argv opts)) with
    | .ok h    => pure h
    | .error e => return .error e
  let normalExitRef : IO.Ref Bool ← liftM (m := IO) (IO.mkRef false)
  try
    let res ← k w
    liftM (m := IO) (normalExitRef.set true)
    return .ok res
  finally
    let normal ← liftM (m := IO) normalExitRef.get
    if normal then
      discard <| liftM (m := IO) (w.close graceMs sendTerm)
    else
      discard <| liftM (m := IO) w.abort

end Process.Worker
