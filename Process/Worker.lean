import Std.Sync.Channel
import Std.Sync.Mutex
import Std.Async.Select
import Std.Async.Timer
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

/-- Wait for {name}`t` to finish within {name}`timeoutMs` ({name}`Option.none` waits indefinitely; {lean}`some 0` performs a non-blocking poll).
    Never throws {name}`IO.Error` and always stops the libuv timer on completion. -/
private def waitTaskWithTimeout (t : Task α) (timeoutMs : Option Nat) : BaseIO (Option α) := do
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
  private inCh           : Std.CloseableChannel (ByteArray × IO.Promise Bool)
  private outCh          : Std.CloseableChannel ReadLine
  private errTailMu      : Std.Mutex (ByteArray × ByteArray)
  private maxStderrBytes : Nat
  private inTask         : Task (Except IO.Error Unit)
  private outTask        : Task (Except IO.Error Unit)
  private errTask        : Task (Except IO.Error ByteArray)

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

private def readHandleRetry (h : IO.FS.Handle) (n : USize) : IO ByteArray := do
  while true do
    try
      return ← h.read n
    catch
      | .interrupted .. => continue
      | _ => return ByteArray.empty
  return ByteArray.empty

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
  let inCh ← Std.CloseableChannel.new none
  let outCh ← Std.CloseableChannel.new (some 16)
  let errTailMu ← Std.Mutex.new (ByteArray.empty, ByteArray.empty)
  let maxLineBytes := opts.maxLineBytes
  let maxStderrBytes := opts.maxStderrBytes

  let inTask ← IO.asTask (prio := .dedicated) do
    let h := stdinHandle
    while true do
      match ← IO.wait (← inCh.recv) with
      | none => break
      | some (payload, done) =>
        let ok ←
          if ← writeBrokenRef.get then
            pure false
          else
            try
              if !payload.isEmpty then
                h.write payload
                h.flush
              pure true
            catch _ =>
              pure false
        done.resolve ok
        if !ok then
          try inCh.close catch _ => pure ()
          while true do
            match ← inCh.tryRecv with
            | some (_, pendingDone) => pendingDone.resolve false
            | none => break
          break

  let outTask ← IO.asTask (prio := .dedicated) do
    let sendItem (item : ReadLine) : IO Bool := do
      match ← IO.wait (← outCh.send item) with
      | .ok ()   => return true
      | .error _ => return false
    let drainDiscard : IO Unit := do
      while true do
        let chunk ← readHandleRetry child.stdout 4096
        if chunk.isEmpty then break
    -- Read via `read 1` (buffered inside libc `FILE*`) so interactive line replies return
    -- immediately at `\n` without blocking for 4 KiB while handling raw NUL / non-UTF-8 bytes
    -- and strictly capping per-line memory at `maxLineBytes`.
    let mut buf := ByteArray.emptyWithCapacity (min 512 maxLineBytes)
    let mut overCap := false
    let mut counter : Nat := 0
    while true do
      let b1 ← readHandleRetry child.stdout 1
      if b1.isEmpty then
        if !overCap && !buf.isEmpty then
          let lineBytes := trimTrailingCR buf
          discard <| sendItem (.line (String.fromUTF8Lossy lineBytes))
        try outCh.close catch _ => pure ()
        break
      let byte := b1.get! 0
      if byte == 0x0a then
        if ← closedRef.get then
          drainDiscard
          break
        if overCap then
          overCap := false
          counter := 0
        else
          let lineBytes := trimTrailingCR buf
          buf := ByteArray.emptyWithCapacity (min 512 maxLineBytes)
          counter := 0
          if !(← sendItem (.line (String.fromUTF8Lossy lineBytes))) then
            drainDiscard
            break
      else if overCap then
        counter := counter + 1
        if counter >= 4096 then
          counter := 0
          if ← closedRef.get then
            drainDiscard
            break
      else if buf.size >= maxLineBytes then
        overCap := true
        counter := 0
        buf := ByteArray.empty
        if !(← sendItem .lineTooLong) then
          drainDiscard
          break
      else
        buf := buf.push byte
        counter := counter + 1
        if counter >= 4096 then
          counter := 0
          if ← closedRef.get then
            drainDiscard
            break

  let errTask ← IO.asTask (prio := .dedicated) do
    if maxStderrBytes == 0 then
      while true do
        let chunk ← readHandleRetry child.stderr 4096
        if chunk.isEmpty then break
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
    child, closedRef, writeBrokenRef, closePromiseMu, inCh, outCh, errTailMu,
    maxStderrBytes, inTask, outTask, errTask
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

/-- Write raw {name}`data` to the worker's stdin and flush, returning {lean}`false` on EOF/EPIPE/timeout/closed.
    Note: an empty {name}`ByteArray` is a no-op returning whether the worker write channel is still open
    and healthy. Passing {lean}`some 0` for {name}`timeoutMs` fails immediately ({lean}`false`) without enqueueing or
    poisoning the worker. A positive timeout that expires marks stdin broken so subsequent writes
    fail fast and {lit}`close` escalates immediately to {lit}`SIGKILL`. -/
def Handle.writeBytes (w : Handle) (data : ByteArray) (timeoutMs : Option Nat := some 30000) : IO Bool := do
  if (← w.closedRef.get) || (← w.writeBrokenRef.get) || (← w.inCh.isClosed) then return false
  if data.isEmpty then return true
  if timeoutMs == some 0 then return false
  let done ← IO.Promise.new
  match ← IO.wait (← w.inCh.send (data, done)) with
  | .error _ => return false
  | .ok () =>
    match ← waitTaskWithTimeout done.result? timeoutMs with
    | some (some ok) => return ok
    | some none      => return false
    | none =>
      -- `inTask` is blocked on a full stdin pipe and cannot drop `stdinHandle` to signal EOF.
      w.writeBrokenRef.set true
      return false

/-- Write {name}`line` followed by {lit}`\n` to the worker's stdin and flush. -/
def Handle.writeLine (w : Handle) (line : String) (timeoutMs : Option Nat := some 30000) : IO Bool :=
  w.writeBytes (line.push '\n').toUTF8 timeoutMs

/-- Read one newline-delimited line from the worker's stdout ({name}`Option.none` waits indefinitely; {lean}`some 0` polls without blocking). -/
def Handle.readLine (w : Handle) (timeoutMs : Option Nat := some 300000) : IO ReadLine := do
  if ← w.closedRef.get then
    return .eof
  if let some r ← w.outCh.tryRecv then
    return r
  if ← w.outCh.isClosed then
    if let some r ← w.outCh.tryRecv then return r
    return .eof
  match timeoutMs with
  | none =>
    return (← IO.wait (← w.outCh.recv)).getD .eof
  | some 0 =>
    if let some r ← w.outCh.tryRecv then return r
    if ← w.outCh.isClosed then return .eof
    return .timedOut
  | some ms =>
    let clampedMs := min ms ((1 <<< 50) - 1)
    let sel : Std.Async.Async ReadLine := do
      let timerSel ← Std.Async.Selector.sleep (Std.Time.Millisecond.Offset.ofNat clampedMs)
      Std.Async.Selectable.one #[
        .case w.outCh.recvSelector fun
          | some r => pure r
          | none   => pure .eof,
        .case timerSel fun _ => pure .timedOut
      ]
    try sel.wait catch _ => return .eof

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
  try w.inCh.close catch _ => pure ()
  try w.outCh.close catch _ => pure ()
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
      match ← waitTaskWithTimeout waitTask (some effectiveGraceMs) with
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
      discard <| waitTaskWithTimeout w.errTask (some 50)
      if !(← IO.hasFinished w.outTask) then
        discard <| waitTaskWithTimeout w.outTask (some 50)
      if !(← IO.hasFinished w.errTask) || !(← IO.hasFinished w.outTask) then
        try w.child.kill (force := true) catch _ => pure ()
  let errBytes ← match ← waitTaskWithTimeout w.errTask (some 200) with
    | some (.ok bs) => pure bs
    | _ =>
      w.errTailMu.atomically do
        let (prev, curr) ← get
        return combineErrTail w.maxStderrBytes prev curr
  discard <| waitTaskWithTimeout w.outTask (some 200)
  discard <| waitTaskWithTimeout w.inTask (some 200)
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
