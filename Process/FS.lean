module

/-!
# POSIX Filesystem Safety Utilities ({lit}`Process.FS`)

Symlink-safe unlink, recursive {lit}`chmod` without following symlinks, atomic file creation/replace,
executable checks, and Copy-on-Write clone preflight detection.
-/
namespace Process.FS

/-- Inspect file type via {lit}`lstat` without following symlinks (detects dangling symlinks). -/
public def lstatType? (path : System.FilePath) : BaseIO (Option IO.FS.FileType) := do
  match ← path.symlinkMetadata.toBaseIO with
  | .ok m    => return some m.type
  | .error _ => return none

@[extern "lean_process_is_executable"]
opaque isExecutableRaw (path : @& String) : IO Bool

/-- Return {lean}`true` iff {name}`path` resolves to a regular file with at least one execute bit set
    that is executable by the current user ({lit}`X_OK`). Symlinks to regular executables return {lean}`true`. -/
public def isExecutable (path : System.FilePath) : IO Bool :=
  isExecutableRaw path.toString

@[extern "lean_process_unlink_symlink_safe"]
opaque unlinkSymlinkSafeRaw (root : @& String) (components : @& Array String)
    (unlockParents : Bool) : IO Bool

/-- Unlink a symlink at relative path {name}`relPath` under {name}`root` using {lit}`O_DIRECTORY | O_NOFOLLOW`
    at every intermediate directory component so a swapped parent symlink can never escape {name}`root`.
    Returns {lean}`true` if the symlink was unlinked or was already absent ({lit}`ENOENT`), and {lean}`false` on
    invalid paths, non-symlink leaves, symlink swaps, or permission failures.
    Set {name}`unlockParents` to {lean}`true` to restore owner {lit}`0o700` on {name}`root` and intermediate directories as
    they are traversed.
    Note: POSIX has no {lit}`AT_SYMLINK_ONLY` flag for {lit}`unlinkat`, so a concurrent writer with access to
    the leaf's parent directory can still race between {lit}`fstatat(..., AT_SYMLINK_NOFOLLOW)` and
    {lit}`unlinkat`; parent-directory traversal escape is strictly prevented. -/
public def unlinkSymlinkSafe (root : System.FilePath) (relPath : String)
    (unlockParents : Bool := false) : IO Bool := do
  let rootStr := root.toString
  if rootStr.isEmpty || rootStr.contains '\x00' || (rootStr.length > 1 && rootStr.endsWith "/") then
    return false
  if relPath.contains '\x00' then
    return false
  let parts := relPath.splitOn "/"
  if parts.any (fun p => p.isEmpty || p == "." || p == "..") then
    return false
  unlinkSymlinkSafeRaw rootStr parts.toArray unlockParents

@[extern "lean_process_chmod_tree_nofollow"]
opaque chmodTreeNoFollowRaw (root : @& String) (dirAddBits : UInt32) (fileAddBits : UInt32) : IO Bool

/-- Recursively add POSIX mode bits ({name}`dirAddBits` for directories, {name}`fileAddBits` for regular files)
    inside {name}`root` without ever following or chmodding symlinks.
    Defaults ({lit}`0o700` / {lit}`0o600`) make read-only build trees owner-writable/traversable for cleanup.
    Returns {lean}`true` when {name}`root` does not exist ({lit}`ENOENT`, idempotent cleanup), and {lean}`false` if {name}`root`
    is invalid, has a trailing {lit}`/`, is a symlink, exceeds the max recursion depth ({lean}`128`, holding
    up to {lit}`depth + 1` open directory fds), or encounters a permission/I/O error. -/
public def chmodTreeNoFollow (root : System.FilePath)
    (dirAddBits : UInt32 := 0o700) (fileAddBits : UInt32 := 0o600) : IO Bool :=
  chmodTreeNoFollowRaw root.toString dirAddBits fileAddBits

@[extern "lean_process_supports_cow_clone"]
opaque supportsCowCloneRaw (srcDir : @& String) (dstParent : @& String) : IO Bool

/-- O(1) preflight check that {name}`srcDir` and {name}`dstParent` reside on the same filesystem and that the
    filesystem supports Copy-on-Write clones (APFS {lit}`VOL_CAP_INT_CLONE` on macOS, {lit}`FICLONE` on Linux). -/
public def supportsCowClone (srcDir dstParent : System.FilePath) : IO Bool :=
  supportsCowCloneRaw srcDir.toString dstParent.toString

/-- Outcome of an atomic file write via {lit}`writeFileAtomic` or {lit}`writeFileAtomicInDir`. -/
public inductive AtomicWriteResult where
  /-- File was written and atomically published to the destination path. -/
  | ok
  /-- Destination regular file already existed and {lit}`overwrite` was {lean}`false`. -/
  | alreadyExists
  /-- Destination exists as a non-regular file (symlink, dangling symlink, directory, etc.) and was left untouched. -/
  | nonRegularTarget
  /-- Validation or filesystem I/O failure with diagnostic message {name}`msg`. -/
  | ioError (msg : String)
  deriving Repr, BEq

public instance : Inhabited AtomicWriteResult := ⟨.ioError ""⟩

def joinDirChild (dir : System.FilePath) (name : String) : System.FilePath :=
  if dir.toString == "/" then ⟨"/" ++ name⟩ else dir / name

def stripRedundantTrailingSlash (s : String) : String :=
  let trimmed := s.dropEndWhile (· == '/')
  if trimmed.isEmpty && !s.isEmpty then "/" else trimmed.copy

/-- Atomically write {name}`content` to {lean}`dir / fileName`, refusing symlinked parent directories,
    non-regular targets (symlinks, dangling symlinks, directories), and path separators in {name}`fileName`.
    When {name}`overwrite` is {lean}`false`, enforces kernel-level {lit}`EEXIST` via {name}`IO.FS.hardLink` (with
    {name}`IO.FS.renameIfNew` fallback when hard links are disallowed).
    {name}`accessRights?` (default owner {lit}`0o600`) is applied best-effort to the temporary file before
    publication (ignored if the underlying filesystem does not support POSIX {lit}`chmod`). -/
public def writeFileAtomicInDir (dir : System.FilePath) (fileName : String) (content : ByteArray)
    (overwrite : Bool := false)
    (accessRights? : Option IO.FileRight := some { user := { read := true, write := true } }) :
    IO AtomicWriteResult := do
  let dirStr := dir.toString
  if dirStr.isEmpty || fileName.isEmpty ||
      dirStr.contains '\x00' || fileName.contains '\x00' ||
      (dirStr.length > 1 && dirStr.endsWith "/") ||
      fileName.contains '/' || fileName == "." || fileName == ".." then
    return .ioError "invalid directory or filename"
  match ← dir.symlinkMetadata.toBaseIO with
  | .ok m =>
    if m.type != .dir then
      return .ioError "target directory is not a real directory"
  | .error e =>
    return .ioError (toString e)
  let dstPath := joinDirChild dir fileName
  match ← dstPath.symlinkMetadata.toBaseIO with
  | .ok m =>
    if m.type != .file then
      return .nonRegularTarget
    if !overwrite then
      return .alreadyExists
  | .error (.noFileOrDirectory ..) => pure ()
  | .error e =>
    return .ioError (toString e)
  let pid ← IO.Process.getPID
  let mut tmpPath? : Option System.FilePath := none
  let mut createErr? : Option String := none
  for attempt in 0...<32 do
    let ns ← IO.monoNanosNow
    let longName := s!".{fileName}.{pid}.{ns}.{attempt}.tmp"
    let tmpName :=
      if longName.utf8ByteSize < 240 then longName
      else s!".proc.{pid}.{ns}.{attempt}.tmp"
    let cand := joinDirChild dir tmpName
    match ← (IO.FS.Handle.mk cand .writeNew).toBaseIO with
    | .ok h =>
      if let some rights := accessRights? then
        try IO.setAccessRights cand rights catch _ => pure ()
      let writeRes ← (do h.write content; h.flush).toBaseIO
      match writeRes with
      | .ok () =>
        tmpPath? := some cand
        break
      | .error e =>
        try IO.FS.removeFile cand catch _ => pure ()
        return .ioError (toString e)
    | .error (.alreadyExists ..) => continue
    | .error e =>
      createErr? := some (toString e)
      break
  let some tmpPath := tmpPath?
    | return .ioError (createErr?.getD "failed to allocate unique temp file")
  let cleanupTmp : IO Unit :=
    try IO.FS.removeFile tmpPath catch _ => pure ()
  let classifyExisting : IO AtomicWriteResult := do
    match ← dstPath.symlinkMetadata.toBaseIO with
    | .ok m => return if m.type != .file then .nonRegularTarget else .alreadyExists
    | .error _ => return .alreadyExists
  if !overwrite then
    match ← (IO.FS.hardLink tmpPath dstPath).toBaseIO with
    | .ok () =>
      cleanupTmp
      return .ok
    | .error (.alreadyExists ..) =>
      cleanupTmp
      classifyExisting
    | .error (.permissionDenied ..) | .error (.unsupportedOperation ..) =>
      match ← (IO.FS.renameIfNew tmpPath dstPath).toBaseIO with
      | .ok () => return .ok
      | .error (.alreadyExists ..) =>
        cleanupTmp
        classifyExisting
      | .error e =>
        cleanupTmp
        return .ioError (toString e)
    | .error e =>
      cleanupTmp
      return .ioError (toString e)
  else
    match ← dstPath.symlinkMetadata.toBaseIO with
    | .ok m =>
      if m.type != .file then
        cleanupTmp
        return .nonRegularTarget
    | .error (.noFileOrDirectory ..) => pure ()
    | .error e =>
      cleanupTmp
      return .ioError (toString e)
    match ← (IO.FS.rename tmpPath dstPath).toBaseIO with
    | .ok () => return .ok
    | .error e =>
      cleanupTmp
      return .ioError (toString e)

/-- Atomically write {name}`content` to {name}`path` (convenience wrapper over {name}`writeFileAtomicInDir`).
    Rejects empty paths, trailing {lit}`/`, {lit}`.`, {lit}`..`, symlinked parent directories, and non-regular targets.
    Normalizes redundant internal slashes on the parent directory (e.g. {lit}`System.FilePath.mk tmpDir / "f"`
    when {lit}`$TMPDIR` ends with {lit}`/`). -/
public def writeFileAtomic (path : System.FilePath) (content : ByteArray)
    (overwrite : Bool := false)
    (accessRights? : Option IO.FileRight := some { user := { read := true, write := true } }) :
    IO AtomicWriteResult := do
  let raw := path.toString
  if raw.isEmpty || raw.contains '\x00' || raw.endsWith "/" then
    return .ioError "invalid file path"
  let some leaf := path.fileName
    | return .ioError "invalid file path"
  let parentRaw := (path.parent.getD ⟨"."⟩).toString
  let dir : System.FilePath := ⟨stripRedundantTrailingSlash parentRaw⟩
  writeFileAtomicInDir dir leaf content overwrite accessRights?

end Process.FS
