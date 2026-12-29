/-!
# POSIX Shell Argv Splitting and Quoting ({lit}`Process.Argv`)

POSIX shell-compatible splitting ({lit}`split`, {lit}`splitStrict`), quoting ({lit}`quote`), and
joining ({lit}`join`) utilities modeled after Python's {lit}`shlex`.
-/
namespace Process.Argv

@[inline] private def byteAt (s : String) (n : Nat) (hn : n = s.utf8ByteSize)
    (i : Nat) (h : i < n) : UInt8 :=
  s.getUTF8Byte ⟨i⟩ (by rw [String.Pos.Raw.lt_iff]; simpa [String.rawEndPos, hn] using h)

@[inline] private def isWsByte (b : UInt8) : Bool :=
  b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D

@[inline] private def isDblQuoteEscapableByte (b : UInt8) : Bool :=
  b == 0x22 || b == 0x5C || b == 0x24 || b == 0x60

@[inline] private def isUnqSpecialByte (b : UInt8) : Bool :=
  (b <= 0x27 && (b == 0x20 || b == 0x27 || b == 0x22 || b == 0x09 || b == 0x0A || b == 0x0D)) ||
  b == 0x5C

@[inline] private def isDblSpecialByte (b : UInt8) : Bool :=
  b == 0x22 || b == 0x5C

@[inline] private def flushSpan (src cur : String) (segStart stop : Nat) : String :=
  if segStart < stop then
    let slice := String.Pos.Raw.extract src ⟨segStart⟩ ⟨stop⟩
    if cur.isEmpty then slice else cur ++ slice
  else
    cur

-- Tight inner byte scanners returning erased-proof `{ j : Nat // i ≤ j }` (bare `Nat` at runtime).
private def scanWs (s : String) (n : Nat) (hn : n = s.utf8ByteSize) (i : Nat) : { j : Nat // i ≤ j } :=
  if h : i < n then
    if isWsByte (byteAt s n hn i h) then
      let ⟨j, hj⟩ := scanWs s n hn (i + 1)
      ⟨j, Nat.le_trans (Nat.le_succ i) hj⟩
    else ⟨i, Nat.le_refl i⟩
  else ⟨i, Nat.le_refl i⟩
termination_by n - i

private def scanUnq (s : String) (n : Nat) (hn : n = s.utf8ByteSize) (i : Nat) : { j : Nat // i ≤ j } :=
  if h : i < n then
    if isUnqSpecialByte (byteAt s n hn i h) then ⟨i, Nat.le_refl i⟩
    else
      let ⟨j, hj⟩ := scanUnq s n hn (i + 1)
      ⟨j, Nat.le_trans (Nat.le_succ i) hj⟩
  else ⟨i, Nat.le_refl i⟩
termination_by n - i

private def scanSgl (s : String) (n : Nat) (hn : n = s.utf8ByteSize) (i : Nat) : { j : Nat // i ≤ j } :=
  if h : i < n then
    if byteAt s n hn i h == 0x27 then ⟨i, Nat.le_refl i⟩
    else
      let ⟨j, hj⟩ := scanSgl s n hn (i + 1)
      ⟨j, Nat.le_trans (Nat.le_succ i) hj⟩
  else ⟨i, Nat.le_refl i⟩
termination_by n - i

private def scanDbl (s : String) (n : Nat) (hn : n = s.utf8ByteSize) (i : Nat) : { j : Nat // i ≤ j } :=
  if h : i < n then
    if isDblSpecialByte (byteAt s n hn i h) then ⟨i, Nat.le_refl i⟩
    else
      let ⟨j, hj⟩ := scanDbl s n hn (i + 1)
      ⟨j, Nat.le_trans (Nat.le_succ i) hj⟩
  else ⟨i, Nat.le_refl i⟩
termination_by n - i

-- Span-oriented POSIX shell splitter. Every delimiter/escape trigger is ASCII (< 0x80),
-- so every slice boundary lies on a UTF-8 code-point boundary.
-- mode: 0 = unquoted, 1 = inSgl, 2 = inDbl
private def splitLoop (cmdLine : String) (i : Nat) (mode : UInt8)
    (hasToken : Bool) (cur : String) (tokens : Array String) :
    Array String × Option String :=
  if _h : i < cmdLine.utf8ByteSize then
    if mode == 0 then
      if !hasToken then
        let ⟨j, _⟩ := scanWs cmdLine cmdLine.utf8ByteSize rfl i
        if hj : j < cmdLine.utf8ByteSize then
          let b := cmdLine.getUTF8Byte ⟨j⟩ hj
          if b == 0x27 then
            splitLoop cmdLine (j + 1) 1 true "" tokens
          else if b == 0x22 then
            splitLoop cmdLine (j + 1) 2 true "" tokens
          else if b == 0x5C then
            if h2 : j + 1 < cmdLine.utf8ByteSize then
              let b2 := cmdLine.getUTF8Byte ⟨j + 1⟩ h2
              if b2 == 0x0A then
                splitLoop cmdLine (j + 2) 0 false "" tokens
              else
                let ⟨k, _⟩ := scanUnq cmdLine cmdLine.utf8ByteSize rfl (j + 2)
                let cur' := flushSpan cmdLine "" (j + 1) k
                splitLoop cmdLine k 0 true cur' tokens
            else
              (tokens.push "\\", some "trailing backslash escape in command line")
          else
            let ⟨k, _⟩ := scanUnq cmdLine cmdLine.utf8ByteSize rfl (j + 1)
            let span := String.Pos.Raw.extract cmdLine ⟨j⟩ ⟨k⟩
            if hk : k < cmdLine.utf8ByteSize then
              let bk := cmdLine.getUTF8Byte ⟨k⟩ hk
              if isWsByte bk then
                splitLoop cmdLine (k + 1) 0 false "" (tokens.push span)
              else
                splitLoop cmdLine k 0 true span tokens
            else
              (tokens.push span, none)
        else
          (tokens, none)
      else
        let ⟨j, _⟩ := scanUnq cmdLine cmdLine.utf8ByteSize rfl i
        let cur' := flushSpan cmdLine cur i j
        if hj : j < cmdLine.utf8ByteSize then
          let b := cmdLine.getUTF8Byte ⟨j⟩ hj
          if isWsByte b then
            splitLoop cmdLine (j + 1) 0 false "" (tokens.push cur')
          else if b == 0x27 then
            splitLoop cmdLine (j + 1) 1 true cur' tokens
          else if b == 0x22 then
            splitLoop cmdLine (j + 1) 2 true cur' tokens
          else -- '\\'
            if h2 : j + 1 < cmdLine.utf8ByteSize then
              let b2 := cmdLine.getUTF8Byte ⟨j + 1⟩ h2
              if b2 == 0x0A then
                splitLoop cmdLine (j + 2) 0 true cur' tokens
              else
                let ⟨k, _⟩ := scanUnq cmdLine cmdLine.utf8ByteSize rfl (j + 2)
                let cur'' := flushSpan cmdLine cur' (j + 1) k
                splitLoop cmdLine k 0 true cur'' tokens
            else
              (tokens.push (cur'.push '\\'), some "trailing backslash escape in command line")
        else
          (tokens.push cur', none)
    else if mode == 1 then
      let ⟨j, _⟩ := scanSgl cmdLine cmdLine.utf8ByteSize rfl i
      let cur' := flushSpan cmdLine cur i j
      if hj : j < cmdLine.utf8ByteSize then
        splitLoop cmdLine (j + 1) 0 hasToken cur' tokens
      else
        (tokens.push cur', some "unterminated single quote in command line")
    else -- mode == 2 (inDbl)
      let ⟨j, _⟩ := scanDbl cmdLine cmdLine.utf8ByteSize rfl i
      let cur' := flushSpan cmdLine cur i j
      if hj : j < cmdLine.utf8ByteSize then
        let b := cmdLine.getUTF8Byte ⟨j⟩ hj
        if b == 0x22 then
          splitLoop cmdLine (j + 1) 0 hasToken cur' tokens
        else -- '\\'
          if h2 : j + 1 < cmdLine.utf8ByteSize then
            let b2 := cmdLine.getUTF8Byte ⟨j + 1⟩ h2
            if b2 == 0x0A then
              splitLoop cmdLine (j + 2) 2 hasToken cur' tokens
            else if isDblQuoteEscapableByte b2 then
              let ⟨k, _⟩ := scanDbl cmdLine cmdLine.utf8ByteSize rfl (j + 2)
              let cur'' := flushSpan cmdLine cur' (j + 1) k
              splitLoop cmdLine k 2 true cur'' tokens
            else
              let ⟨k, _⟩ := scanDbl cmdLine cmdLine.utf8ByteSize rfl (j + 2)
              let cur'' := flushSpan cmdLine cur' j k
              splitLoop cmdLine k 2 true cur'' tokens
          else
            (tokens.push (cur'.push '\\'), some "trailing backslash escape in command line")
      else
        (tokens.push cur', some "unterminated double quote in command line")
  else
    let err? : Option String :=
      if mode == 1 then some "unterminated single quote in command line"
      else if mode == 2 then some "unterminated double quote in command line"
      else none
    let tokens := if hasToken then tokens.push cur else tokens
    (tokens, err?)
termination_by cmdLine.utf8ByteSize - i

private def splitAux (cmdLine : String) : Array String × Option String :=
  splitLoop cmdLine 0 0 false "" (Array.mkEmpty 8)

/-- Split a command string into argv tokens respecting POSIX single quotes, double quotes
    (escaping {lit}`\"`, {lit}`\\`, {lit}`\$`, {lit}`` \` ``, and {lit}`\\\n`), and unquoted backslash escapes
    (including {lit}`\\\n` line continuation).
    Total: recovers best-effort on unterminated quotes or trailing backslashes. -/
def split (cmdLine : String) : Array String :=
  (splitAux cmdLine).1

/-- Strict variant of {name}`split` returning {name}`Except.error` on unterminated quotes or trailing backslash. -/
def splitStrict (cmdLine : String) : Except String (Array String) :=
  let (toks, err?) := splitAux cmdLine
  match err? with
  | none   => .ok toks
  | some e => .error e

@[inline] private def isSafeShellByte (b : UInt8) : Bool :=
  (b >= 0x61 && b <= 0x7A) ||
  (b >= 0x41 && b <= 0x5A) ||
  (b >= 0x30 && b <= 0x39) ||
  b == 0x5F || b == 0x40 || b == 0x25 || b == 0x2B ||
  b == 0x3D || b == 0x3A || b == 0x2C || b == 0x2E ||
  b == 0x2F || b == 0x2D

-- Append remaining segments of arg starting at segStart, replacing each ' with '"'"', then close '.
private def appendQuotedSglLoop (arg : String) (n : Nat) (hn : n = arg.utf8ByteSize)
    (segStart i : Nat) (out : String) : String :=
  if h : i < n then
    if byteAt arg n hn i h == 0x27 then
      let out :=
        if segStart < i then out ++ String.Pos.Raw.extract arg ⟨segStart⟩ ⟨i⟩
        else out
      appendQuotedSglLoop arg n hn (i + 1) (i + 1) (out ++ "'\"'\"'")
    else
      appendQuotedSglLoop arg n hn segStart (i + 1) out
  else
    let out :=
      if segStart < n then out ++ String.Pos.Raw.extract arg ⟨segStart⟩ ⟨n⟩
      else out
    out.push '\''
termination_by n - i

-- Scan safe shell bytes; as soon as an unsafe byte is encountered, branch directly to single-quote handling.
private def appendQuotedScan (acc arg : String) (n : Nat) (hn : n = arg.utf8ByteSize) (i : Nat) : String :=
  if h : i < n then
    let b := byteAt arg n hn i h
    if isSafeShellByte b then
      appendQuotedScan acc arg n hn (i + 1)
    else
      let firstSgl := if b == 0x27 then i else (scanSgl arg n hn (i + 1)).1
      if firstSgl == n then
        ((acc.push '\'') ++ arg).push '\''
      else
        let out := (acc.push '\'') ++ String.Pos.Raw.extract arg ⟨0⟩ ⟨firstSgl⟩ ++ "'\"'\"'"
        appendQuotedSglLoop arg n hn (firstSgl + 1) (firstSgl + 1) out
  else
    if acc.isEmpty then arg else acc ++ arg
termination_by n - i

@[inline] private def appendQuoted (acc arg : String) : String :=
  let n := arg.utf8ByteSize
  if n == 0 then acc ++ "''"
  else appendQuotedScan acc arg n rfl 0

/-- Quote a single argument for POSIX shells (matches Python {lit}`shlex.quote`).
    For every {lit}`xs : Array String`, {lit}`splitStrict (join xs) == .ok xs`. -/
def quote (arg : String) : String :=
  appendQuoted "" arg

private def joinLoop (argv : Array String) (i : Nat) (out : String) : String :=
  if h : i < argv.size then
    joinLoop argv (i + 1) (appendQuoted (out.push ' ') argv[i])
  else
    out
termination_by argv.size - i

/-- Join argv tokens into a POSIX-shell-safe command string (matches Python {lit}`shlex.join`).
    Round-trips cleanly through {name}`splitStrict`. -/
def join (argv : Array String) : String :=
  if h : argv.size = 0 then ""
  else if argv.size == 1 then quote argv[0]
  else joinLoop argv 1 (appendQuoted "" argv[0])

end Process.Argv
