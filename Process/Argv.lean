/-!
# POSIX Shell Argv Splitting and Quoting ({lit}`Process.Argv`)

POSIX shell-compatible splitting ({lit}`split`, {lit}`splitStrict`), quoting ({lit}`quote`), and
joining ({lit}`join`) utilities modeled after Python's {lit}`shlex`.
-/
namespace Process.Argv

private def isWs (c : Char) : Bool :=
  c == ' ' || c == '\t' || c == '\n' || c == '\r'

private def isDblQuoteEscapable (c : Char) : Bool :=
  c == '"' || c == '\\' || c == '$' || c == '`'

private structure SplitState where
  tokens   : Array String := #[]
  cur      : String := ""
  hasToken : Bool := false
  inSgl    : Bool := false
  inDbl    : Bool := false
  esc      : Bool := false
  dblEsc   : Bool := false

private def stepSplit (st : SplitState) (c : Char) : SplitState :=
  if st.esc then
    if c == '\n' then
      -- POSIX unquoted line continuation omits both `\` and `\n`.
      { st with esc := false }
    else
      { st with cur := st.cur.push c, hasToken := true, esc := false }
  else if st.dblEsc then
    if c == '\n' then
      -- POSIX line continuation inside double quotes omits both `\` and `\n`.
      { st with dblEsc := false }
    else if isDblQuoteEscapable c then
      { st with cur := st.cur.push c, hasToken := true, dblEsc := false }
    else
      { st with cur := (st.cur.push '\\').push c, hasToken := true, dblEsc := false }
  else if st.inSgl then
    if c == '\'' then { st with inSgl := false }
    else { st with cur := st.cur.push c }
  else if st.inDbl then
    if c == '\\' then { st with dblEsc := true }
    else if c == '"' then { st with inDbl := false }
    else { st with cur := st.cur.push c }
  else
    if c == '\\' then { st with esc := true }
    else if c == '\'' then { st with inSgl := true, hasToken := true }
    else if c == '"' then { st with inDbl := true, hasToken := true }
    else if isWs c then
      if st.hasToken then
        { st with tokens := st.tokens.push st.cur, cur := "", hasToken := false }
      else
        st
    else
      { st with cur := st.cur.push c, hasToken := true }

private def splitAux (cmdLine : String) : Array String × Option String :=
  let st := cmdLine.foldl stepSplit {}
  let err? : Option String :=
    if st.esc || st.dblEsc then some "trailing backslash escape in command line"
    else if st.inSgl then some "unterminated single quote in command line"
    else if st.inDbl then some "unterminated double quote in command line"
    else none
  let (cur, hasToken) :=
    if st.esc || st.dblEsc then (st.cur.push '\\', true)
    else (st.cur, st.hasToken)
  let tokens := if hasToken then st.tokens.push cur else st.tokens
  (tokens, err?)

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

private def isSafeShellChar (c : Char) : Bool :=
  c.toNat < 128 &&
  (c.isAlphanum || c == '_' || c == '@' || c == '%' || c == '+' ||
   c == '=' || c == ':' || c == ',' || c == '.' || c == '/' || c == '-')

/-- Quote a single argument for POSIX shells (matches Python {lit}`shlex.quote`).
    For every {lit}`xs : Array String`, {lit}`splitStrict (join xs) == .ok xs`. -/
def quote (arg : String) : String :=
  if arg.isEmpty then "''"
  else if arg.all isSafeShellChar then arg
  else if !arg.contains '\'' then "'" ++ arg ++ "'"
  else
    let body := arg.foldl (fun acc c => if c == '\'' then acc ++ "'\"'\"'" else acc.push c) "'"
    body.push '\''

/-- Join argv tokens into a POSIX-shell-safe command string (matches Python {lit}`shlex.join`).
    Round-trips cleanly through {name}`splitStrict`. -/
def join (argv : Array String) : String :=
  String.intercalate " " (argv.toList.map quote)

end Process.Argv
