import Std.Data.HashMap
import Process.Types
import Process.FS

namespace Process.Env

/-- True when `key` is a valid POSIX environment variable name (non-empty, no `=` or NUL). -/
def isValidKey (key : String) : Bool :=
  !key.isEmpty && !key.contains '=' && !key.contains '\x00'

/-- True when `val` is a valid POSIX environment variable value (no NUL). -/
def isValidValue (val : String) : Bool :=
  !val.contains '\x00'

/-- Encode an `EnvPolicy` (plus optional phase-timing fd env var set to `"3"`) for `lean_process_exec`.
    Fails closed with `.error` if any key or value is invalid (empty, contains `=` in key, or NUL).
    Returns `(encodedEntries, isClear)`. -/
def encodeForExec (policy : EnvPolicy) (timingEnvVar? : Option String := none) :
    Except String (Array String × Bool) := do
  if let some ev := timingEnvVar? then
    if !isValidKey ev then
      throw s!"invalid phase-timing environment variable name '{ev}'"
  match policy with
  | .clear vars =>
    let mut map : Std.HashMap String String := {}
    for (k, v) in vars do
      if !isValidKey k then throw s!"invalid environment variable name '{k}'"
      if !isValidValue v then throw s!"invalid environment variable value for '{k}' (contains NUL)"
      map := map.insert k v
    if let some ev := timingEnvVar? then
      map := map.insert ev "3"
    let mut out : Array String := Array.mkEmpty map.size
    for (k, v) in map do
      out := out.push s!"{k}={v}"
    return (out, true)
  | .inherit overrides =>
    let mut map : Std.HashMap String (Option String) := {}
    for (k, v?) in overrides do
      if !isValidKey k then throw s!"invalid environment variable name '{k}'"
      if let some v := v? then
        if !isValidValue v then throw s!"invalid environment variable value for '{k}' (contains NUL)"
      map := map.insert k v?
    if let some ev := timingEnvVar? then
      map := map.insert ev (some "3")
    if map.isEmpty then
      return (#[], false)
    let mut out : Array String := Array.mkEmpty map.size
    for (k, v?) in map do
      match v? with
      | some v => out := out.push s!"{k}={v}"
      | none   => out := out.push k
    return (out, false)

/-- Encode an `EnvPolicy` for `IO.Process.SpawnArgs`, returning `(inheritEnv, envOverrides)`.
    Fails closed on invalid keys or NUL-containing values. -/
def encodeForSpawn (policy : EnvPolicy) :
    Except String (Bool × Array (String × Option String)) := do
  match policy with
  | .clear vars =>
    let mut map : Std.HashMap String String := {}
    for (k, v) in vars do
      if !isValidKey k then throw s!"invalid environment variable name '{k}'"
      if !isValidValue v then throw s!"invalid environment variable value for '{k}' (contains NUL)"
      map := map.insert k v
    let mut out : Array (String × Option String) := Array.mkEmpty map.size
    for (k, v) in map do
      out := out.push (k, some v)
    return (false, out)
  | .inherit overrides =>
    let mut map : Std.HashMap String (Option String) := {}
    for (k, v?) in overrides do
      if !isValidKey k then throw s!"invalid environment variable name '{k}'"
      if let some v := v? then
        if !isValidValue v then throw s!"invalid environment variable value for '{k}' (contains NUL)"
      map := map.insert k v?
    let mut out : Array (String × Option String) := Array.mkEmpty map.size
    for (k, v?) in map do
      out := out.push (k, v?)
    return (true, out)

private partial def stripTrailingSlash (s : String) : String :=
  if s.length > 1 && s.endsWith "/" then
    stripTrailingSlash (s.dropEnd 1).toString
  else
    s

private partial def stripLeadingDotSlash (s : String) : String :=
  if s.startsWith "./" then
    stripLeadingDotSlash (s.drop 2).toString
  else
    s

/-- Locate an executable `cmd` in `PATH` (or custom `path?`).
    - If `cmd` contains `/`, checks `FS.isExecutable` directly without searching `PATH` and returns
      `some ⟨cmd⟩` as given (preserving relative paths such as `"./tool"`).
    - Empty `PATH` segments (e.g. `PATH=""` or `":/usr/bin"`) are skipped rather than searched as `.`
      for security (matching Go's `exec.LookPath`; note that POSIX `execvp` treats empty segments
      inside a non-empty `PATH` as `.`).
    - Relative `PATH` entries are resolved against `IO.currentDir` without dereferencing symlinks
      (preserving virtualenv / multi-call binary names such as `.venv/bin/python`). -/
def findInPath (cmd : String) (path? : Option String := none) : IO (Option System.FilePath) := do
  if cmd.isEmpty || cmd.contains '\x00' then
    return none
  if cmd.contains '/' then
    let p : System.FilePath := ⟨cmd⟩
    if ← Process.FS.isExecutable p then return some p
    return none
  let pathStr ← match path? with
    | some p => pure p
    | none   => pure ((← IO.getEnv "PATH").getD "/usr/local/bin:/usr/bin:/bin")
  let mut cwd? : Option (Option System.FilePath) := none
  for rawDir in pathStr.splitOn ":" do
    if rawDir.isEmpty then continue
    let dir := stripTrailingSlash rawDir
    let cand : System.FilePath :=
      if dir == "/" then ⟨"/" ++ cmd⟩
      else if dir == "." then ⟨cmd⟩
      else System.FilePath.mk dir / cmd
    if ← Process.FS.isExecutable cand then
      if dir.startsWith "/" then
        return some cand
      let cur? ← match cwd? with
        | some cached => pure cached
        | none =>
          let c? := match ← IO.currentDir.toBaseIO with
            | .ok c    => some c
            | .error _ => none
          cwd? := some c?
          pure c?
      match cur? with
      | none => return some cand
      | some cur =>
        let rel := stripLeadingDotSlash cand.toString
        if rel.isEmpty then return some (cur / cmd)
        else return some (cur / rel)
  return none

end Process.Env
