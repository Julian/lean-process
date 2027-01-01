module

import Std.Data.HashMap
public import Process.Types
import Process.FS

/-!
# Environment Validation, Encoding, and {lit}`PATH` Lookup ({lit}`Process.Env`)

Helpers for validating POSIX environment variable keys and values, encoding
{name}`Process.EnvPolicy` for both the C shim and {name}`IO.Process.SpawnArgs`, and
locating executables on {lit}`PATH` without dereferencing symlinks.
-/
namespace Process.Env

/-- {lean}`true` when {name}`key` is a valid POSIX environment variable name (non-empty, no {lit}`=` or NUL). -/
public def isValidKey (key : String) : Bool :=
  !key.isEmpty && !key.contains '=' && !key.contains '\x00'

/-- {lean}`true` when {name}`val` is a valid POSIX environment variable value (no NUL). -/
public def isValidValue (val : String) : Bool :=
  !val.contains '\x00'

/-- Encode an {name}`EnvPolicy` (plus optional phase-timing fd env var set to {lean}`"3"`) for {lit}`lean_process_exec`.
    Fails closed with {name}`Except.error` if any key or value is invalid (empty, contains {lit}`=` in key, or NUL).
    Returns {lit}`(encodedEntries, isClear)`. -/
public def encodeForExec (policy : EnvPolicy) (timingEnvVar? : Option String := none) :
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
    let mut out : Array String := Array.emptyWithCapacity map.size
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
    let mut out : Array String := Array.emptyWithCapacity map.size
    for (k, v?) in map do
      match v? with
      | some v => out := out.push s!"{k}={v}"
      | none   => out := out.push k
    return (out, false)

/-- Encode an {name}`EnvPolicy` for {name}`IO.Process.SpawnArgs`, returning {lit}`(inheritEnv, envOverrides)`.
    Fails closed on invalid keys or NUL-containing values. -/
public def encodeForSpawn (policy : EnvPolicy) :
    Except String (Bool × Array (String × Option String)) := do
  match policy with
  | .clear vars =>
    let mut map : Std.HashMap String String := {}
    for (k, v) in vars do
      if !isValidKey k then throw s!"invalid environment variable name '{k}'"
      if !isValidValue v then throw s!"invalid environment variable value for '{k}' (contains NUL)"
      map := map.insert k v
    let mut out : Array (String × Option String) := Array.emptyWithCapacity map.size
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
    let mut out : Array (String × Option String) := Array.emptyWithCapacity map.size
    for (k, v?) in map do
      out := out.push (k, v?)
    return (true, out)

def stripTrailingSlash (s : String) : String :=
  let trimmed := s.dropEndWhile (· == '/')
  if trimmed.isEmpty && !s.isEmpty then "/" else trimmed.copy

def stripLeadingDotSlash (s : String) : String := Id.run do
  let mut sl := s.toSlice
  while let some rest := sl.dropPrefix? "./" do
    sl := rest
  return sl.copy

/-- Locate an executable {name}`cmd` in {lit}`PATH` (or custom {name}`path?`).
* If {name}`cmd` contains {lit}`/`, checks {name}`Process.FS.isExecutable` directly without searching {lit}`PATH` and returns
  {lean}`some (System.FilePath.mk cmd)` as given (preserving relative paths such as {lean}`"./tool"`).
* Empty {lit}`PATH` segments (e.g. {lit}`PATH=""` or {lit}`":/usr/bin"`) are skipped rather than searched as {lit}`.`
  for security (matching Go's {lit}`exec.LookPath`; note that POSIX {lit}`execvp` treats empty segments
  inside a non-empty {lit}`PATH` as {lit}`.`).
* Relative {lit}`PATH` entries are resolved against {name}`IO.currentDir` without dereferencing symlinks
  (preserving virtualenv / multi-call binary names such as {lit}`.venv/bin/python`). -/
public def findInPath (cmd : String) (path? : Option String := none) : IO (Option System.FilePath) := do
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
