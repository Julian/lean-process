module

import Process

open Process

def check (label : String) (cond : Bool) : IO Unit := do
  if !cond then
    throw <| IO.userError s!"FAILED: {label}"
  IO.println s!"[PASS] {label}"

def lstatMode? (path : System.FilePath) : IO (Option UInt32) := do
  let s := path.toString
  if s.isEmpty || s.contains '\x00' then return none
  let (cmd, args) :=
    if System.Platform.isOSX then ("/usr/bin/stat", #["-f", "%Lp", "--", s])
    else ("stat", #["-c", "%a", "--", s])
  let r ← Process.exec cmd args { timeoutMs := some 5000 }
  if !r.succeeded then return none
  let txt := r.stdoutTrimmed
  if txt.isEmpty then return none
  let mut acc : UInt32 := 0
  for c in txt.toList do
    if c < '0' || c > '7' then return none
    acc := acc * 8 + UInt32.ofNat (c.toNat - '0'.toNat)
  return some (acc &&& 0o7777)

def testArgv : IO Unit := do
  check "Argv.split handles quotes, escapes, CRLF whitespace, line continuation, and empty quoted tokens" (
    Argv.split "./bin --lit '{input}' --ok" == #["./bin", "--lit", "{input}", "--ok"] &&
    Argv.split "a '' \"\" b\r\nc\td" == #["a", "", "", "b", "c", "d"] &&
    Argv.split "echo \"a\\\"b\\\\c\\$d\\`e\" \"keep\\nbackslash\"" ==
      #["echo", "a\"b\\c$d`e", "keep\\nbackslash"] &&
    Argv.split "echo \"line\\\ncont\"" == #["echo", "linecont"] &&
    Argv.split "echo foo\\\nbar" == #["echo", "foobar"] &&
    Argv.split "\\\n" == #[] &&
    Argv.split "" == #[] &&
    Argv.split " \t\r\n " == #[] &&
    Argv.split "\"\"a ''b" == #["a", "b"] &&
    Argv.split "echo \\" == #["echo", "\\"] &&
    Argv.split "foo\\" == #["foo\\"] &&
    Argv.split "echo \"a\\" == #["echo", "a\\"] &&
    Argv.split "foo\\ bar baz" == #["foo bar", "baz"] &&
    Argv.split "\\é \"\\é\" a\"\\\"b\"" == #["é", "\\é", "a\"b"]
  )
  check "Argv.splitStrict rejects unterminated quotes and trailing backslash" (
    (Argv.splitStrict "echo 'unterminated").toOption.isNone &&
    (Argv.splitStrict "echo \"unterminated").toOption.isNone &&
    (Argv.splitStrict "echo trailing\\").toOption.isNone &&
    (Argv.splitStrict "echo \"trailing\\").toOption.isNone &&
    (Argv.splitStrict "echo ok").toOption == some #["echo", "ok"]
  )
  let samples : Array (Array String) := #[
    #[],
    #[""],
    #["simple", "a/b-c_1.2@+:,=%"],
    #["café", "λ", "日本語 'quoted'"],
    #["hello world", "it's", "'", "\"quoted\"", "a\\nb", "multi\nline", "$HOME", "`id`", "", "a'\"\\ b"]
  ]
  let mut roundTripOk := true
  for xs in samples do
    if (Argv.splitStrict (Argv.join xs)).toOption != some xs then
      roundTripOk := false
  check "Argv.splitStrict (Argv.join xs) round-trips arbitrary and Unicode strings" roundTripOk

def testEnv : IO Unit := do
  check "Env.isValidKey, isValidValue, encodeForExec, and encodeForSpawn validate and deduplicate" (
    Env.isValidKey "PATH" && !Env.isValidKey "" && !Env.isValidKey "A=B" && !Env.isValidKey "A\x00B" &&
    Env.isValidValue "" && Env.isValidValue "a=b" && !Env.isValidValue "a\x00b" &&
    (Env.encodeForExec (.inherit #[("BAD=K", some "1")])).toOption.isNone &&
    (Env.encodeForExec (.clear #[("K", "a\x00b")])).toOption.isNone &&
    (Env.encodeForExec (.inherit #[]) (some "BAD=FD")).toOption.isNone &&
    (Env.encodeForSpawn (.inherit #[("K", some "v1"), ("K", some "v2")])).toOption ==
      some (true, #[("K", some "v2")]) &&
    (Env.encodeForSpawn (.clear #[("K", "v")])).toOption ==
      some (false, #[("K", some "v")])
  )
  IO.FS.withTempDir fun d => do
    let binDir := d / "bin"
    IO.FS.createDirAll binDir
    let target := d / "real_tool"
    IO.FS.writeFile target "#!/bin/sh\necho hi\n"
    let _ ← Process.exec "/bin/chmod" #["0755", target.toString] { timeoutMs := some 5000 }
    let symExe := binDir / "alias_tool"
    let _ ← Process.exec "ln" #["-s", "--", target.toString, symExe.toString] { timeoutMs := some 5000 }
    let foundPath ← Env.findInPath "alias_tool" (path? := some binDir.toString)
    let foundTrailSlash ← Env.findInPath "alias_tool" (path? := some s!"{binDir}/")
    let foundSkipEmpty ← Env.findInPath "alias_tool" (path? := some s!":{binDir}:")
    let foundDirect ← Env.findInPath symExe.toString
    let notFoundEmptyPath ← Env.findInPath "alias_tool" (path? := some "")
    let notFoundEmpty ← Env.findInPath ""
    let notFoundNul ← Env.findInPath "echo\x00"
    let notFoundMissing ← Env.findInPath "no_such_proc_tool_999" (path? := some binDir.toString)
    check "Env.findInPath handles custom/trailing-slash/empty PATH, direct paths, and preserves symlinks" (
      foundPath == some symExe &&
      foundTrailSlash == some symExe &&
      foundSkipEmpty == some symExe &&
      foundDirect == some symExe &&
      notFoundEmptyPath.isNone &&
      notFoundEmpty.isNone &&
      notFoundNul.isNone &&
      notFoundMissing.isNone
    )

def testExecCore : IO Unit := do
  -- Default instances fail closed (never report exit 0 success)
  check "default ExitStatus / ExecResult / CloseResult fail closed and ToString formats cleanly" (
    (default : ExitStatus) == .unknown &&
    !(default : ExitStatus).succeeded &&
    !(default : ExecResult).succeeded &&
    !(default : Worker.CloseResult).succeeded &&
    toString (ExitStatus.exited 0) == "exited(0)" &&
    toString (ExitStatus.signaled 9) == "signaled(9)" &&
    toString (ExitStatus.spawnFailed 2) == "spawnFailed(errno=2)" &&
    (Command.ofArgv #[]).isNone &&
    (Command.ofArgv #["echo", "hi"]).map Command.toArgv == some #["echo", "hi"]
  )

  -- Basic Command fluent builder, exec, run, output, outputBytes, status
  let cmd := Command.new "/bin/echo" |>.arg "hello" |>.arg "world" |>.withTimeoutMs 5000
  let r ← cmd.exec
  let rRun ← cmd.run
  let outStr ← cmd.output
  let outBs ← cmd.outputBytes
  let outTopBs ← Process.outputBytes "/bin/echo" #["top"] { timeoutMs := some 5000 }
  let outForceCap ← (Command.new "/bin/echo" |>.arg "forced" |>.withStdout .discard |>.withTimeoutMs 5000).output
  let outThrew ← try
    let _ ← (Command.new "/bin/sh" |>.appendArgs #["-c", "exit 3"] |>.withTimeoutMs 5000).output
    pure false
  catch _ => pure true
  let stOk ← (Command.new "true" |>.withTimeoutMs 5000).status
  let stTopOk ← Process.status "true" #[] { timeoutMs := some 5000 }
  let stFail ← (Command.new "/bin/sh" |>.appendArgs #["-c", "exit 7"] |>.withTimeoutMs 5000).status
  check "Command builder + exec/run/output/outputBytes/status succeed and output forces capture" (
    r.succeeded && r.status == .exited 0 && r.exitCode == 0 && r.exitCode? == some 0 &&
    r.signal?.isNone && r.spawnErrno == 0 && !r.timedOut && r.wallNs > 0 &&
    r.stdoutTrimmed == "hello world" && r.stdout? == some "hello world\n" &&
    rRun.isOk && outStr == "hello world\n" && outBs == "hello world\n".toUTF8 &&
    outTopBs == "top\n".toUTF8 && outForceCap == "forced\n" && outThrew &&
    stOk == .exited 0 && stTopOk == .exited 0 && stFail == .exited 7
  )

  -- Input validation: empty argv, NUL bytes, empty cwd, invalid env carry diagnostics without duplicate errno
  let rEmptyArgv ← Process.execArgv #[]
  let rNulArgv ← Process.exec "/bin/echo" #["a\x00b"]
  let rEmptyCwd ← Process.exec "/bin/echo" #["x"] { cwd := some ⟨""⟩ }
  let rNulCwd ← Process.exec "/bin/echo" #["x"] { cwd := some ⟨"/tmp\x00"⟩ }
  let errNoDup := match rEmptyCwd.check with
    | .error e =>
      let s := toString e
      (s.splitOn "errno=").length == 2 && s.contains "cwd cannot be empty"
    | .ok _ => false
  check "execArgv rejects empty argv, NUL bytes, and empty cwd with descriptive diagnostics" (
    rEmptyArgv.status == .spawnFailed 22 && rEmptyArgv.stderr.contains "non-empty" &&
    rNulArgv.status == .spawnFailed 22 &&
    rEmptyCwd.status == .spawnFailed 22 && rEmptyCwd.stderr.contains "cwd" &&
    rNulCwd.status == .spawnFailed 22 && errNoDup
  )

  -- ExitStatus distinguishes exited, signaled (including SIGHUP = 1!), and spawnFailed
  let r42 ← Process.exec "/bin/sh" #["-c", "exit 42"] { timeoutMs := some 5000 }
  let rHup ← Process.exec "/bin/sh" #["-c", "kill -HUP $$"] { timeoutMs := some 5000 }
  let rEnoent ← Process.exec "/nonexistent_lean_process_999" #[] { timeoutMs := some 5000 }
  let hupDistinct := rHup.status == .signaled 1 && rHup.signal? == some 1 && rHup.spawnErrno == 0
  let enoentOk := match rEnoent.status with
    | .spawnFailed e => e != 0 && rEnoent.spawnErrno == e && rEnoent.signal?.isNone &&
                        rEnoent.usage.instructions.isNone && rEnoent.usage.pCoreCycles.isNone
    | _ => false
  let checkedErrOk := match r42.check, rEnoent.check with
    | .error (.nonZeroExit (.exited 42) _), .error (.spawnFailed _ _) => true
    | _, _ => false
  check "ExitStatus distinguishes exited(42), signaled(SIGHUP=1), and spawnFailed without -1 collision"
    (!r42.succeeded && r42.status == .exited 42 && r42.exitCode == 42 &&
     hupDistinct && enoentOk && checkedErrOk)

  -- Binary/non-UTF-8 stdout & stderr preservation + strict vs lossy decoding + errSummary
  let rBin ← Process.exec "/bin/sh" #["-c", "printf 'ok\\000\\377end'; printf 'err\\377tail' >&2; exit 2"]
    { timeoutMs := some 5000 }
  let rStdoutFail ← Process.exec "/bin/sh" #["-c", "echo build_err_on_stdout; exit 1"] { timeoutMs := some 5000 }
  let rBothFail ← Process.exec "/bin/sh" #["-c", "echo warn_on_stderr >&2; echo FAILED_case; exit 1"] { timeoutMs := some 5000 }
  check "raw stdoutBytes/stderrBytes, strict vs lossy UTF-8, and errSummary work" (
    rBin.status == .exited 2 && rBin.stdoutBytes.size == 7 && rBin.stderrBytes.size == 8 &&
    rBin.stdout?.isNone && rBin.stderr?.isNone &&
    rBin.stdout.startsWith "ok" && rBin.stdout.endsWith "end" &&
    rBin.stderr.startsWith "err" && rBin.stderr.endsWith "tail" &&
    rStdoutFail.errSummary.contains "build_err_on_stdout" &&
    rBothFail.errSummary.contains "warn_on_stderr" &&
    rBothFail.errSummary.contains "FAILED_case"
  )

  -- Custom capture caps (including maxBytes := 0 with 0 output vs >0 output, without SIGPIPE)
  let rCap16 ← Process.exec "/bin/sh" #["-c", "printf '0123456789abcdefghijklmnopqrstuvwxyz'"]
    { stdout := .capture 16, timeoutMs := some 5000 }
  let rCap0Empty ← Process.exec "true" #[]
    { stdout := .capture 0, stderr := .capture 0, timeoutMs := some 5000 }
  let rCap0NonEmpty ← Process.exec "/bin/echo" #["abc"]
    { stdout := .capture 0, timeoutMs := some 5000 }
  check "capture maxBytes enforces cap, handles maxBytes=0 cleanly, and keeps draining without SIGPIPE" (
    rCap16.succeeded && rCap16.stdoutTruncated && rCap16.stdout == "0123456789abcdef" &&
    rCap0Empty.succeeded && !rCap0Empty.stdoutTruncated && !rCap0Empty.stderrTruncated &&
    rCap0NonEmpty.succeeded && rCap0NonEmpty.stdoutTruncated && rCap0NonEmpty.stdoutBytes.isEmpty
  )

  -- EnvPolicy.inherit, EnvPolicy.clear (including empty #[]), and fail-closed invalid env keys
  let rEnv ← (Command.new "/bin/sh"
    |>.appendArgs #["-c", "printf '%s|%s|%s|%s|%s' \"$P_A\" \"$P_EMPTY\" \"${HOME-UNSET}\" \"$P_B\" \"${PATH:+SET}\""]
    |>.setEnv "P_A" "first" |>.setEnv "P_EMPTY" "" |>.setEnv "P_B" "ok" |>.setEnv "P_A" "second"
    |>.unsetEnv "HOME" |>.unsetEnv "P_B" |>.setEnv "P_B" "ok"
    |>.withTimeoutMs 5000).exec
  let rClearEmpty ← (Command.new "/bin/sh"
    |>.appendArgs #["-c", "printf '%s|%s' \"${HOME-UNSET}\" \"${USER-UNSET}\""]
    |>.clearEnv |>.withTimeoutMs 5000).exec
  let rClearSet ← (Command.new "/bin/sh"
    |>.appendArgs #["-c", "printf '%s|%s' \"${HOME-UNSET}\" \"$ONLY_THIS\""]
    |>.clearEnv |>.setEnv "ONLY_THIS" "yes" |>.withTimeoutMs 5000).exec
  let rBadEnv ← (Command.new "/bin/echo" |>.arg "x" |>.setEnv "BAD=KEY" "1").exec
  let parentHomeStill := (← IO.getEnv "HOME").isSome
  check "EnvPolicy.inherit and EnvPolicy.clear work cleanly, invalid keys fail closed, parent environ untouched" (
    rEnv.succeeded && rEnv.stdout == "second||UNSET|ok|SET" &&
    rClearEmpty.succeeded && rClearEmpty.stdout == "UNSET|UNSET" &&
    rClearSet.succeeded && rClearSet.stdout == "UNSET|yes" &&
    rBadEnv.status == .spawnFailed 22 && parentHomeStill
  )

  -- Timeout: immediate SIGKILL (killGraceMs=0), immediate some 0 timeout, and SIGTERM -> grace -> SIGKILL escalation
  let rTo ← Process.exec "/bin/sleep" #["5"] { timeoutMs := some 120, killGraceMs := 0 }
  let rToZero ← Process.exec "/bin/sleep" #["5"] { timeoutMs := some 0, killGraceMs := 0 }
  let rGraceClean ← Process.exec "/bin/sh"
    #["-c", "trap 'echo graceful_shutdown; exit 0' TERM; echo armed; while :; do /bin/sleep 0.05; done"]
    { timeoutMs := some 300, killGraceMs := 1000 }
  let rGraceEsc ← Process.exec "/bin/sh"
    #["-c", "trap '' TERM; echo stubborn; while :; do /bin/sleep 0.05; done"]
    { timeoutMs := some 120, killGraceMs := 120 }
  check "timeout handles killGraceMs=0, some 0, graceful SIGTERM exit (timedOut=true & !succeeded), and SIGKILL escalation" (
    rTo.timedOut && rTo.status == .signaled 9 && rTo.wallNs < 2000000000 &&
    rToZero.timedOut && rToZero.status == .signaled 9 && rToZero.wallNs < 1000000000 &&
    rGraceClean.timedOut && rGraceClean.status == .exited 0 && !rGraceClean.succeeded &&
    rGraceClean.stdout.contains "graceful_shutdown" && rGraceClean.wallNs < 2000000000 &&
    rGraceEsc.timedOut && rGraceEsc.status == .signaled 9 && rGraceEsc.wallNs < 2000000000
  )

  -- Orphaned detached grandchild holding stdout open does not hang AND is killed on child exit
  let rGc ← Process.exec "/bin/sh" #["-c", "/bin/sleep 10 & echo $!; echo done"] { timeoutMs := some 2000 }
  let gcPid := (rGc.stdoutTrimmed.splitOn "\n").headD ""
  let mut gcGone := false
  if !gcPid.isEmpty && gcPid.all Char.isDigit then
    for _ in 0...<40 do
      let chk ← Process.exec "/bin/sh" #["-c", s!"kill -0 {gcPid} 2>/dev/null"] { timeoutMs := some 2000 }
      if !chk.succeeded then
        gcGone := true
        break
      IO.sleep 25
  check "exec does not hang on grandchild holding stdout and sweeps orphaned pgid on exit"
    (rGc.succeeded && !rGc.timedOut && rGc.wallNs < 1500000000 && gcGone)

  -- Early stdout/stderr close before process exit still waits cleanly
  let rEarlyClose ← Process.exec "/bin/sh" #["-c", "exec >&- 2>&-; /bin/sleep 0.05"] { timeoutMs := some 5000 }
  check "exec waits cleanly after child closes stdout/stderr before exiting"
    (rEarlyClose.succeeded && !rEarlyClose.timedOut && rEarlyClose.wallNs >= 35000000)

  -- Relative cwd + relative executable + child PATH override/unset/empty + relative PATH under cwd
  IO.FS.withTempDir fun tmp => do
    let sub := tmp / "sub"
    IO.FS.createDirAll sub
    let script := sub / "run_probe"
    IO.FS.writeFile script "#!/bin/sh\necho rel_path_ok\n"
    let _ ← Process.exec "/bin/chmod" #["+x", script.toString] { timeoutMs := some 5000 }
    let rRel ← Process.exec "./run_probe" #[] { cwd := some sub, timeoutMs := some 5000 }
    let rPath ← (Command.new "run_probe" |>.setEnv "PATH" sub.toString |>.withTimeoutMs 5000).exec
    let rRelPath ← (Command.new "run_probe" |>.withCwd tmp |>.setEnv "PATH" "sub" |>.withTimeoutMs 5000).exec
    let rEmptyPath ← (Command.new "run_probe" |>.withCwd sub |>.setEnv "PATH" "" |>.withTimeoutMs 5000).exec
    let rUnset ← (Command.new "run_probe" |>.unsetEnv "PATH" |>.withTimeoutMs 5000).exec
    let rClearPath ← (Command.new "run_probe" |>.clearEnv |>.setEnv "PATH" sub.toString |>.withTimeoutMs 5000).exec
    check "exec honors relative cwd/exe, PATH override/unset/clear, and refuses empty PATH='' cwd exec" (
      rRel.succeeded && rRel.stdoutTrimmed == "rel_path_ok" &&
      rPath.succeeded && rPath.stdoutTrimmed == "rel_path_ok" &&
      rRelPath.succeeded && rRelPath.stdoutTrimmed == "rel_path_ok" &&
      rEmptyPath.spawnErrno != 0 &&
      rUnset.spawnErrno != 0 &&
      rClearPath.succeeded && rClearPath.stdoutTrimmed == "rel_path_ok"
    )

  -- Flooding child still respects timeoutMs promptly
  if let some pyBin ← Env.findInPath "python3" then
    let t0 ← IO.monoNanosNow
    let rFlood ← Process.exec pyBin.toString #["-c",
      "import os\nchunk = b'X' * 65536\nwhile True:\n    try:\n        os.write(1, chunk)\n        os.write(2, chunk)\n    except OSError:\n        break\n"
    ] { timeoutMs := some 250 }
    let elapsed := (← IO.monoNanosNow) - t0
    check "bounded draining enforces timeoutMs promptly against continuously flooding child"
      (rFlood.timedOut && rFlood.status == .signaled 9 && elapsed < 3000000000)

def testExecStdio : IO Unit := do
  -- Stdin.null returns immediate EOF
  let rNull ← Process.exec "/bin/cat" #[] { stdin := .null, timeoutMs := some 2000 }
  check "Stdin.null redirects stdin to /dev/null (cat exits immediately)"
    (rNull.succeeded && rNull.stdoutBytes.isEmpty && rNull.wallNs < 1000000000)

  -- Stdin.bytes: empty, small UTF-8, large >256 KiB duplex without deadlock, and early-exit EPIPE
  let rEmptyIn ← (Command.new "/bin/cat" |>.withStdinBytes ByteArray.empty |>.withTimeoutMs 2000).exec
  let rTextIn ← (Command.new "/bin/cat" |>.withStdinText "hello from stdin\n" |>.withTimeoutMs 2000).exec
  let bigIn := ByteArray.mk (Array.replicate (300 * 1024) 0x41) -- 300 KiB > pipe buffer
  let rBigIn ← (Command.new "/bin/cat" |>.withStdinBytes bigIn |>.withTimeoutMs 10000).exec
  let rEarlyEpipe ← (Command.new "true" |>.withStdinBytes bigIn |>.withTimeoutMs 5000).exec
  check "Stdin.bytes handles empty, text, >256 KiB bidirectional echo without deadlock, and early-exit EPIPE" (
    rEmptyIn.succeeded && rEmptyIn.stdoutBytes.isEmpty &&
    rTextIn.succeeded && rTextIn.stdout == "hello from stdin\n" &&
    rBigIn.succeeded && rBigIn.stdoutBytes.size == bigIn.size && rBigIn.stdoutBytes == bigIn &&
    rEarlyEpipe.succeeded
  )

  -- Stdin.file, StdoutTarget.file (trunc & append & >4 MiB), StderrTarget.file / toStdout / discard / inherit
  IO.FS.withTempDir fun d => do
    let inFile := d / "in.txt"
    IO.FS.writeFile inFile "from_file_stdin\n"
    let rFileIn ← (Command.new "/bin/cat" |>.withStdinFile inFile |>.withTimeoutMs 5000).exec
    let rBadIn ← (Command.new "/bin/cat" |>.withStdinFile (d / "missing.txt") |>.withTimeoutMs 5000).exec

    let outFile := d / "out.txt"
    let rOut1 ← Process.exec "/bin/echo" #["line1"] { stdout := .file outFile false, timeoutMs := some 5000 }
    let rOut2 ← Process.exec "/bin/echo" #["line2"] { stdout := .file outFile true, timeoutMs := some 5000 }
    let outTxt ← IO.FS.readFile outFile

    let bigFile := d / "big.bin"
    let rBigFile ← Process.exec "/bin/sh" #["-c", "dd if=/dev/zero bs=65536 count=80 2>/dev/null | tr '\\0' 'A'"]
      { stdout := .file bigFile false, timeoutMs := some 10000 }
    let bigBytes ← IO.FS.readBinFile bigFile

    let errFile := d / "err.txt"
    let rErrFile ← Process.exec "/bin/sh" #["-c", "echo e1 >&2"]
      { stderr := .file errFile false, timeoutMs := some 5000 }
    let rErrApp ← Process.exec "/bin/sh" #["-c", "echo e2 >&2"]
      { stderr := .file errFile true, timeoutMs := some 5000 }
    let errTxt ← IO.FS.readFile errFile

    let rMerged ← Process.exec "/bin/sh" #["-c", "echo out_part; echo err_part >&2"]
      { stdout := .capture, stderr := .toStdout, timeoutMs := some 5000 }
    let mergedFile := d / "merged.txt"
    let rMergedFile ← Process.exec "/bin/sh" #["-c", "echo fo; echo fe >&2"]
      { stdout := .file mergedFile false, stderr := .toStdout, timeoutMs := some 5000 }
    let mergedTxt ← IO.FS.readFile mergedFile
    let rMergedDiscard ← Process.exec "/bin/sh" #["-c", "echo x; echo y >&2"]
      { stdout := .discard, stderr := .toStdout, timeoutMs := some 5000 }
    let rDiscard ← Process.exec "/bin/sh" #["-c", "echo x; echo y >&2"]
      { stdout := .discard, stderr := .discard, timeoutMs := some 5000 }
    let rInherit ← Process.exec "true" #[]
      { stdin := .inherit, stdout := .inherit, stderr := .inherit, timeoutMs := some 5000 }
    let rEmptyOutPath ← Process.exec "/bin/echo" #["x"]
      { stdout := .file ⟨""⟩ false, timeoutMs := some 5000 }
    let rBadOutDir ← Process.exec "/bin/echo" #["x"]
      { stdout := .file (d / "no_such_dir" / "out.txt") false, timeoutMs := some 5000 }
    let rMergedTrunc ← Process.exec "/bin/sh" #["-c", "printf '0123456789'; printf 'abcdefghij' >&2"]
      { stdout := .capture 8, stderr := .toStdout, timeoutMs := some 5000 }

    check "file/append/discard/toStdout/inherit stdio routing, bad file errors, and >4 MiB file streaming work" (
      rFileIn.succeeded && rFileIn.stdout == "from_file_stdin\n" && rBadIn.spawnErrno != 0 &&
      rOut1.succeeded && rOut2.succeeded && outTxt == "line1\nline2\n" &&
      rBigFile.succeeded && !rBigFile.stdoutTruncated && bigBytes.size == 5242880 &&
      rErrFile.succeeded && rErrApp.succeeded && errTxt == "e1\ne2\n" &&
      rMerged.succeeded && rMerged.stdout.contains "out_part" && rMerged.stdout.contains "err_part" &&
      rMerged.stderrBytes.isEmpty &&
      rMergedFile.succeeded && mergedTxt.contains "fo" && mergedTxt.contains "fe" &&
      rMergedDiscard.succeeded && rMergedDiscard.stdoutBytes.isEmpty && rMergedDiscard.stderrBytes.isEmpty &&
      rDiscard.succeeded && rDiscard.stdoutBytes.isEmpty && rDiscard.stderrBytes.isEmpty &&
      rInherit.succeeded && rEmptyOutPath.status == .spawnFailed 22 &&
      rBadOutDir.spawnErrno != 0 &&
      rMergedTrunc.succeeded && rMergedTrunc.stdoutTruncated && rMergedTrunc.stdoutBytes.size == 8
    )

def testPhaseTimingAndTelemetry : IO Unit := do
  -- Phase timing: default PROCESS_TIMING_FD & custom envVar, READY/DONE protocol edge cases
  let rPipeUnused ← Process.exec "/bin/sh" #["-c", "printf '%s' \"$MY_FD\""]
    { env := .inherit #[("MY_FD", some "99")], phaseTiming := some { envVar := "MY_FD" }, timeoutMs := some 5000 }
  let rDoneOnly ← Process.exec "/bin/sh" #["-c", "printf 'DONE\\n' >&3; echo ok"]
    { phaseTiming := some {}, timeoutMs := some 5000 }
  let rNoNl ← Process.exec "/bin/sh" #["-c", "printf 'READY' >&3; echo ok"]
    { phaseTiming := some {}, timeoutMs := some 5000 }
  let rSameWrite ← Process.exec "/bin/sh" #["-c", "printf 'READY\\nDONE\\n' >&3; echo ok"]
    { phaseTiming := some {}, timeoutMs := some 5000 }
  let rGcCtl ← Process.exec "/bin/sh" #["-c", "(/bin/sleep 5) >/dev/null 2>&1 & printf 'READY\\nDONE\\n' >&3; echo ok"]
    { phaseTiming := some {}, timeoutMs := some 3000 }
  let sameOk := match rSameWrite.phaseTiming with
    | some pt => pt.sawDone && pt.steadyNs == 0 && pt.startupNs + pt.steadyNs + pt.teardownNs == rSameWrite.wallNs
    | none    => false
  check "phaseTiming handles custom envVar, unused pipe, DONE-only, no-newline, same-write, and grandchild fd3" (
    rPipeUnused.succeeded && rPipeUnused.stdout == "3" && rPipeUnused.phaseTiming.isNone &&
    rPipeUnused.effectiveWallNs == rPipeUnused.wallNs &&
    rDoneOnly.succeeded && rDoneOnly.phaseTiming.isNone &&
    rNoNl.succeeded && rNoNl.phaseTiming.isNone &&
    rSameWrite.succeeded && sameOk &&
    rGcCtl.succeeded && !rGcCtl.timedOut && rGcCtl.wallNs < 1500000000 && rGcCtl.phaseTiming.isSome
  )

  if let some pyBin ← Env.findInPath "python3" then
    let rNulReady ← Process.exec pyBin.toString #["-c",
      "import os\nfd = int(os.environ['PROCESS_TIMING_FD'])\nos.write(fd, b'READY\\x00\\n')\nprint('nul_ok')\n"
    ] { phaseTiming := some {}, timeoutMs := some 5000 }
    let rReadyDone ← Process.exec pyBin.toString #["-c",
      "import os, time\nfd = int(os.environ['PROCESS_TIMING_FD'])\ntime.sleep(0.10)\nos.write(fd, b'READY\\n')\ntime.sleep(0.06)\nos.write(fd, b'DONE\\n')\ntime.sleep(0.10)\nprint('rd_ok')\n"
    ] { phaseTiming := some {}, timeoutMs := some 10000 }
    let rdOk := match rReadyDone.phaseTiming with
      | some pt =>
        pt.sawDone && pt.steadyNs >= 40000000 && pt.steadyNs <= 200000000 &&
        pt.startupNs >= 70000000 && pt.teardownNs >= 70000000 &&
        pt.startupNs + pt.steadyNs + pt.teardownNs == rReadyDone.wallNs &&
        rReadyDone.effectiveWallNs == pt.steadyNs
      | none => false
    let rPartial ← Process.exec pyBin.toString #["-c",
      "import os, time\nfd = int(os.environ['PROCESS_TIMING_FD'])\nos.write(fd, b'X'*200 + b'\\n')\nos.write(fd, b'RE')\ntime.sleep(0.05)\nos.write(fd, b'ADY\\r\\n')\ntime.sleep(0.06)\nos.write(fd, b'READY\\n')\nprint('p_ok')\n"
    ] { phaseTiming := some {}, timeoutMs := some 10000 }
    let partOk := match rPartial.phaseTiming with
      | some pt =>
        !pt.sawDone && pt.teardownNs == 0 && pt.steadyNs >= 40000000 &&
        pt.startupNs >= 40000000 && pt.startupNs + pt.steadyNs == rPartial.wallNs
      | none => false
    check "phaseTiming rejects embedded NUL, brackets READY/DONE accurately, and handles CRLF/partial/exit-as-DONE"
      (rNulReady.succeeded && rNulReady.phaseTiming.isNone &&
       rReadyDone.succeeded && rReadyDone.stdoutTrimmed == "rd_ok" && rdOk &&
       rPartial.succeeded && rPartial.stdoutTrimmed == "p_ok" && partOk)

  -- ResourceUsage telemetry helpers + pidUsage + wait4 rusage counters
  let mkUsage (inst? cyc? pCyc? : Option Nat) : ResourceUsage :=
    { instructions := inst?, cycles := cyc?, pCoreCycles := pCyc? }
  let myPid ← IO.Process.getPID
  let uSelf ← Process.pidUsage myPid
  let uZero ← Process.pidUsage 0
  let rUnameS ← Process.exec "uname" #["-s"] { timeoutMs := some 5000 }
  let osName := if rUnameS.succeeded then rUnameS.stdoutTrimmed else ""
  let isDarwinOrLinux := osName == "Darwin" || osName == "Linux"
  let rRusage ← Process.exec "/bin/sh" #["-c", "i=0; while [ $i -lt 50 ]; do i=$((i+1)); done"]
    { timeoutMs := some 5000 }
  let rNoTimeout ← Process.exec "/bin/sh" #["-c", "echo no_to_ok"] {}
  let rNoTimeoutEarlyClose ← Process.exec "/bin/sh" #["-c", "exec >&- 2>&-; /bin/sleep 0.05"] {}
  let rNoTimeoutMem ← (Command.new "/bin/sh" #["-c", "/bin/sleep 0.03"]
    |>.withProcessGroupMemory).exec
  let rToggledOff ← (Command.new "/bin/sh" #["-c", "echo off"]
    |>.withTelemetry .all
    |>.withHardwareCounters false
    |>.withProcessGroupMemory false
    |>.withTimeoutMs 5000).exec
  let rResetNone ← (Command.new "/bin/sh" #["-c", "echo reset"]
    |>.withTelemetry .all
    |>.withTelemetry .none
    |>.withTimeoutMs 5000).exec
  let rAllCross ← (Command.new "/bin/sh" #["-c", "i=0; while [ $i -lt 200 ]; do i=$((i+1)); done; /bin/sleep 0.02"]
    |>.withTelemetry
    |>.withTimeoutMs 5000).exec
  let rSpawnFail ← Process.exec "/nonexistent_lean_proc_rusage_999" #[] { timeoutMs := some 5000 }
  let buildersOk :=
    (Command.new "true" |>.withTelemetry .all |>.withHardwareCounters false |>.withProcessGroupMemory false).telemetry == TelemetryConfig.none &&
    (Command.new "true" |>.withTelemetry .all |>.withTelemetry .none).telemetry == TelemetryConfig.none &&
    (Command.new "true" |>.withHardwareCounters |>.withProcessGroupMemory).telemetry == TelemetryConfig.all
  let allCrossIpcOk :=
    if rAllCross.usage.instructions.isSome && rAllCross.usage.cycles.isSome then rAllCross.ipcX100.isSome
    else rAllCross.ipcX100.isNone
  let rusageOk :=
    buildersOk &&
    rRusage.succeeded &&
    rRusage.usage.peakMemBytes > 0 &&
    rRusage.usage.minorFaults.isSome && rRusage.usage.minorFaults.getD 0 > 0 &&
    rRusage.usage.majorFaults.isSome &&
    rRusage.usage.volCtxSwitches.isSome &&
    rRusage.usage.involCtxSwitches.isSome &&
    -- Default TelemetryConfig.none disables active polling and hardware counters
    rRusage.usage.anonPeakMemBytes.isNone &&
    rRusage.usage.instructions.isNone &&
    rRusage.usage.cycles.isNone &&
    rRusage.usage.pCoreInstructions.isNone &&
    rRusage.usage.pCoreCycles.isNone &&
    -- timeoutMs := none works cleanly with default event-driven wait (including early stdio close) and with processGroupMemory
    rNoTimeout.succeeded && rNoTimeout.stdoutTrimmed == "no_to_ok" &&
    rNoTimeout.usage.anonPeakMemBytes.isNone &&
    rNoTimeoutEarlyClose.succeeded && rNoTimeoutEarlyClose.wallNs >= 35000000 &&
    rNoTimeoutEarlyClose.usage.anonPeakMemBytes.isNone &&
    rNoTimeoutMem.succeeded &&
    (if isDarwinOrLinux then rNoTimeoutMem.usage.anonPeakMemBytes.isSome else rNoTimeoutMem.usage.anonPeakMemBytes.isNone) &&
    -- Builder toggles disabling active telemetry suppress both counters and pgroup memory polling
    rToggledOff.succeeded && rToggledOff.usage.anonPeakMemBytes.isNone &&
    rToggledOff.usage.instructions.isNone && rToggledOff.usage.cycles.isNone &&
    rResetNone.succeeded && rResetNone.usage.anonPeakMemBytes.isNone &&
    rResetNone.usage.instructions.isNone && rResetNone.usage.cycles.isNone &&
    -- Cross-platform TelemetryConfig.all check
    rAllCross.succeeded && allCrossIpcOk &&
    (if isDarwinOrLinux then rAllCross.usage.anonPeakMemBytes.isSome else rAllCross.usage.anonPeakMemBytes.isNone) &&
    rSpawnFail.usage.minorFaults.isNone &&
    rSpawnFail.usage.majorFaults.isNone &&
    rSpawnFail.usage.volCtxSwitches.isNone &&
    rSpawnFail.usage.involCtxSwitches.isNone &&
    rSpawnFail.usage.anonPeakMemBytes.isNone
  let pgSelf ← Process.pgroupAnonMemBytes myPid
  let pgZero ← Process.pgroupAnonMemBytes 0
  let pgHuge ← Process.pgroupAnonMemBytes 0x80000000
  check "ResourceUsage.ipcX100/pCoreShareBps, pidUsage, pgroupAnonMemBytes, TelemetryConfig modes, and wait4 rusage counters work" (
    (mkUsage (some 2500) (some 1000) (some 950)).ipcX100 == some 250 &&
    (mkUsage (some 2500) (some 1000) (some 950)).pCoreShareBps == some 9500 &&
    (mkUsage (some 2500) (some 1000) (some 0)).pCoreShareBps == some 0 &&
    (mkUsage (some 2500) (some 1000) (some 1200)).pCoreShareBps == some 10000 &&
    (mkUsage (some 0) (some 1000) (some 500)).ipcX100 == none &&
    (mkUsage (some 2500) (some 0) (some 0)).pCoreShareBps == none &&
    (mkUsage none (some 1000) none).ipcX100 == none &&
    (mkUsage (some 2500) (some 1000) none).pCoreShareBps == none &&
    myPid > 0 && (!System.Platform.isOSX || uSelf.peakMemBytes > 0) &&
    (!isDarwinOrLinux || pgSelf > 0) && pgZero == 0 && pgHuge == 0 &&
    uSelf.minorFaults.isNone && uSelf.majorFaults.isNone &&
    uSelf.volCtxSwitches.isNone && uSelf.involCtxSwitches.isNone &&
    uZero.peakMemBytes == 0 && uZero.cycles.isNone && uZero.pCoreCycles.isNone &&
    uZero.minorFaults.isNone && rusageOk
  )

  -- Multi-process process-group anonymous/physical memory accounting (opt-in on macOS & Linux; clean none on BSDs)
  if let some pyBin ← Env.findInPath "python3" then
    let rSingle ← (Command.new pyBin.toString #["-c",
      "import os, time\nchunk = os.urandom(1024 * 1024)\nb = bytearray(chunk) * 12\ntime.sleep(0.06)\nprint('single_ok')\n"
    ] |>.withProcessGroupMemory |>.withTimeoutMs 10000).exec
    let rMulti ← Process.exec pyBin.toString #["-c",
      "import os, time\n" ++
      "rel_r, rel_w = os.pipe()\n" ++
      "r_fds = []\npids = []\n" ++
      "for _ in range(3):\n" ++
      "    r, w = os.pipe()\n" ++
      "    pid = os.fork()\n" ++
      "    if pid == 0:\n" ++
      "        os.close(r)\n" ++
      "        os.close(rel_w)\n" ++
      "        for prev_r in r_fds: os.close(prev_r)\n" ++
      "        chunk = os.urandom(1024 * 1024)\n" ++
      "        b = bytearray(chunk) * 20\n" ++
      "        os.write(w, b'1')\n" ++
      "        os.close(w)\n" ++
      "        os.read(rel_r, 1)\n" ++
      "        os.close(rel_r)\n" ++
      "        os._exit(0)\n" ++
      "    os.close(w)\n" ++
      "    r_fds.append(r)\n" ++
      "    pids.append(pid)\n" ++
      "os.close(rel_r)\n" ++
      "for r in r_fds:\n" ++
      "    os.read(r, 1)\n" ++
      "    os.close(r)\n" ++
      "time.sleep(0.08)\n" ++
      "os.close(rel_w)\n" ++
      "for p in pids:\n" ++
      "    os.waitpid(p, 0)\n" ++
      "print('multi_ok')\n"
    ] { timeoutMs := some 10000, telemetry := { processGroupMemory := true } }
    let sAnon := rSingle.usage.anonPeakMemBytes.getD 0
    let mAnon := rMulti.usage.anonPeakMemBytes.getD 0
    let multiMemOk :=
      rSingle.succeeded && rSingle.stdoutTrimmed == "single_ok" &&
      rMulti.succeeded && rMulti.stdoutTrimmed == "multi_ok" &&
      -- processGroupMemory alone does not enable hardware counters
      rSingle.usage.instructions.isNone && rSingle.usage.cycles.isNone &&
      rSingle.usage.pCoreInstructions.isNone && rSingle.usage.pCoreCycles.isNone &&
      if isDarwinOrLinux then
        rSingle.usage.anonPeakMemBytes.isSome &&
        rMulti.usage.anonPeakMemBytes.isSome &&
        rSingle.usage.peakMemBytes >= sAnon &&
        rMulti.usage.peakMemBytes >= mAnon &&
        -- 3 concurrent forked workers touching 20 MiB each must exceed 45 MiB combined (> 2x a single worker)
        mAnon >= 45 * 1024 * 1024 &&
        rMulti.usage.peakMemBytes >= 45 * 1024 * 1024 &&
        mAnon > sAnon + 25 * 1024 * 1024
      else
        rSingle.usage.anonPeakMemBytes.isNone && rMulti.usage.anonPeakMemBytes.isNone
    if !multiMemOk then
      IO.eprintln s!"[diag pgroup mem] os={osName} single=(peak={rSingle.usage.peakMemBytes}, anon={repr rSingle.usage.anonPeakMemBytes}) multi=(peak={rMulti.usage.peakMemBytes}, anon={repr rMulti.usage.anonPeakMemBytes})"
    -- hardwareCounters alone must not drop descendant peakMemBytes from wait4 ru_maxrss
    let rChildMemHw ← (Command.new "/bin/sh" #["-c",
      s!"\"{pyBin}\" -c \"import os; b = bytearray(os.urandom(1024 * 1024)) * 20; print('hw_child_ok')\""
    ] |>.withHardwareCounters |>.withTimeoutMs 10000).exec
    let hwChildMemOk :=
      rChildMemHw.succeeded && rChildMemHw.stdoutTrimmed == "hw_child_ok" &&
      rChildMemHw.usage.anonPeakMemBytes.isNone &&
      rChildMemHw.usage.peakMemBytes >= 15 * 1024 * 1024
    check "exec opt-in processGroupMemory polls incompressible multi-worker memory and hardwareCounters preserves descendant peakMemBytes"
      (multiMemOk && hwChildMemOk)

    -- Enabling hardwareCounters alone preserves wait4 descendant peakMemBytes baseline (e.g. shell-wrapped Python; `; true` prevents shell tail-exec)
    let shPyCmd := s!"{Argv.quote pyBin.toString} -c 'b = bytearray(16 * 1024 * 1024)\nfor i in range(0, len(b), 4096): b[i] = 1'; true"
    let rWrapHw ← (Command.new "/bin/sh" #["-c", shPyCmd]
      |>.withHardwareCounters
      |>.withTimeoutMs 10000).exec
    check "hardwareCounters alone keeps wait4 descendant peakMemBytes baseline intact and leaves anonPeakMemBytes none"
      (rWrapHw.succeeded && rWrapHw.usage.peakMemBytes >= 16 * 1024 * 1024 &&
       rWrapHw.usage.anonPeakMemBytes.isNone)

  -- Child RLIMIT_STACK raising (minStackBytes): raise, clamp to rlim_max, never lower, preserve parent, and survive preferPCores/PATH/phaseTiming
  let rShStack ← (Command.new "sh" #["-c", "printf 'READY\\nDONE\\n' >&3; ulimit -s"]
    |>.withMinStackBytes (32 * 1024 * 1024)
    |>.withPhaseTiming {}
    |>.withTimeoutMs 5000).exec
  let rBadStackExe ← Process.exec "/nonexistent_lean_proc_stack_999" #[]
    { minStackBytes := some (32 * 1024 * 1024), timeoutMs := some 5000 }
  let rBadStackCwd ← Process.exec "/bin/sh" #["-c", "echo ok"]
    { cwd := some "/nonexistent_lean_proc_cwd_999", minStackBytes := some (32 * 1024 * 1024), timeoutMs := some 5000 }
  check "Command.withMinStackBytes works with PATH lookup, phaseTiming, and reports spawnFailed cleanly"
    (rShStack.succeeded && !rShStack.stdoutTrimmed.isEmpty && rShStack.phaseTiming.isSome &&
     rBadStackExe.spawnErrno != 0 && rBadStackCwd.spawnErrno != 0)

  if let some pyBin ← Env.findInPath "python3" then
    let pyRlimScript :=
      "import resource\ns, h = resource.getrlimit(resource.RLIMIT_STACK)\nprint(f'{s} {h}')\n"
    let parseRlim (r : ExecResult) : Option (Int × Int) :=
      if !r.succeeded then none
      else match r.stdoutTrimmed.splitOn " " with
        | [sStr, hStr] =>
          match sStr.toInt?, hStr.toInt? with
          | some s, some h => some (s, h)
          | _, _           => none
        | _ => none
    let queryRlim (opts : ExecOptions) : IO (Option (Int × Int)) := do
      let res ← Process.exec pyBin.toString #["-c", pyRlimScript] { opts with timeoutMs := some 5000 }
      return parseRlim res
    let base? ← queryRlim {}
    let zero? ← queryRlim { minStackBytes := some 0 }
    let tiny? ← queryRlim { minStackBytes := some 4096 }
    let req32 : Nat := 32 * 1024 * 1024
    let r32Res ← (Command.new pyBin.toString #["-c", pyRlimScript]
      |>.withMinStackBytes req32
      |>.withTimeoutMs 5000).exec
    let raised32? := parseRlim r32Res
    let clamped1G? ← queryRlim { minStackBytes := some (1024 * 1024 * 1024) }
    let hugeInf? ← queryRlim { minStackBytes := some UInt64.size }
    let pcore32? ← queryRlim { minStackBytes := some req32, preferPCores := true }
    let after? ← queryRlim {}
    let stackOk := match base?, zero?, tiny?, raised32?, clamped1G?, hugeInf?, pcore32?, after? with
      | some (bS, bH), some (zS, _), some (tS, _), some (r32S, _), some (c1GS, _), some (hInfS, _), some (p32S, _), some (aS, _) =>
        let expectedFor (req : Int) : Int :=
          if bS < 0 then bS
          else
            let want := max bS req
            if bH < 0 then want else min bH want
        let exp32 := expectedFor (Int.ofNat req32)
        let exp1G := expectedFor (Int.ofNat (1024 * 1024 * 1024))
        zS == bS && tS == bS && aS == bS &&
        (if exp32 < 0 then r32S < 0 else r32S >= exp32) &&
        (if exp1G < 0 then c1GS < 0 else c1GS >= exp1G) &&
        (if bH >= 0 then c1GS <= bH && hInfS == bH else hInfS < 0 || hInfS >= exp1G) &&
        (if exp32 < 0 then p32S < 0 else p32S >= exp32)
      | _, _, _, _, _, _, _, _ => false
    -- Also verify minorFaults reflects page touches in Python
    let rFaults ← Process.exec pyBin.toString #["-c", "b = bytearray(4 * 1024 * 1024); b[0] = 1; b[-1] = 2"]
      { timeoutMs := some 5000 }
    if !(stackOk && rFaults.succeeded && rFaults.usage.minorFaults.getD 0 > 0) then
      IO.eprintln s!"[diag] base={repr base?} zero={repr zero?} tiny={repr tiny?} r32={repr raised32?} c1G={repr clamped1G?} hugeInf={repr hugeInf?} p32={repr pcore32?} after={repr after?} faults={repr rFaults.usage.minorFaults}"
    check "minStackBytes raises RLIMIT_STACK, clamps to rlim_max/UInt64.size, never lowers, survives preferPCores, and isolates parent"
      (stackOk && rFaults.succeeded && rFaults.usage.minorFaults.getD 0 > 0)

    -- Concurrent minStackBytes spawns (raised and unraised in parallel) stay isolated without deadlocks
    let mut concTasks : Array (Task (Except IO.Error (Bool × Option (Int × Int)))) := #[]
    for idx in 0...<6 do
      let wantRaise := idx % 2 == 0
      let opts : ExecOptions :=
        if wantRaise then { minStackBytes := some req32 } else {}
      let t ← IO.asTask (prio := .dedicated) do
        let r ← queryRlim opts
        return (wantRaise, r)
      concTasks := concTasks.push t
    let mut concOk := true
    for t in concTasks do
      let (wantRaise, got?) ← IO.ofExcept (← IO.wait t)
      match base?, got? with
      | some (bS, bH), some (gS, _) =>
        let exp32 : Int :=
          if bS < 0 then bS
          else
            let want := max bS (Int.ofNat req32)
            if bH < 0 then want else min bH want
        if wantRaise then
          if !(if exp32 < 0 then gS < 0 else gS >= exp32) then concOk := false
        else
          if gS != bS then concOk := false
      | _, _ => concOk := false
    check "concurrent minStackBytes spawns stay isolated across threads without deadlocks" concOk

    -- FD isolation (macOS POSIX_SPAWN_CLOEXEC_DEFAULT parity), stdio/env/cwd/PATH, ENOEXEC script fallback, and timeout with minStackBytes
    IO.FS.withTempDir fun d => do
      let probeFile := d / "fd_leak_probe.txt"
      let hLeak ← IO.FS.Handle.mk probeFile .write
      hLeak.putStr "parent_fd\n"
      hLeak.flush
      let fdCheckScript :=
        "import os, sys\nst_t = os.stat(sys.argv[1])\nleaked = False\nfor fd in range(3, 128):\n    try:\n        st = os.fstat(fd)\n        if st.st_dev == st_t.st_dev and st.st_ino == st_t.st_ino:\n            leaked = True\n    except OSError:\n        pass\nprint('LEAKED' if leaked else 'CLEAN')\n"
      let rFdCheck ← Process.exec pyBin.toString #["-c", fdCheckScript, probeFile.toString]
        { minStackBytes := some req32, timeoutMs := some 5000 }
      -- Keep hLeak alive across the child spawn
      hLeak.putStr "still_open\n"
      hLeak.flush
      let fdIsoOk := rFdCheck.succeeded && (!System.Platform.isOSX || rFdCheck.stdoutTrimmed == "CLEAN")

      -- Shebang-less executable script (ENOEXEC -> /bin/sh fallback), relative PATH under cwd, EnvPolicy.clear, Stdin.bytes, StdoutTarget.file, StderrTarget.toStdout
      let binDir := d / "s_bin"
      IO.FS.createDirAll binDir
      let noShebang := binDir / "no_shebang_probe"
      IO.FS.writeFile noShebang "read line\nprintf 'in=%s env=%s home=%s\\n' \"$line\" \"$CUSTOM_V\" \"${HOME-UNSET}\"\nprintf 'err_line\\n' >&2\n"
      let _ ← Process.exec "/bin/chmod" #["+x", noShebang.toString] { timeoutMs := some 5000 }
      let outFile := d / "merged_stack.out"
      let rFeature ← Process.exec "no_shebang_probe" #[] {
        cwd := some d
        env := .clear #[("PATH", "s_bin:/usr/bin:/bin"), ("CUSTOM_V", "ok42")]
        stdin := .bytes "hello_stdin\n".toUTF8
        stdout := .file outFile false
        stderr := .toStdout
        minStackBytes := some req32
        timeoutMs := some 5000
      }
      let mergedTxt ← if rFeature.succeeded then IO.FS.readFile outFile else pure ""
      let rToStack ← Process.exec "/bin/sleep" #["5"]
        { minStackBytes := some req32, timeoutMs := some 120, killGraceMs := 0 }
      check "minStackBytes preserves FD isolation, stdio/env/cwd/PATH routing, ENOEXEC /bin/sh fallback, and timeouts"
        (fdIsoOk && rFeature.succeeded &&
         mergedTxt.contains "in=hello_stdin env=ok42 home=UNSET" &&
         mergedTxt.contains "err_line" &&
         rToStack.timedOut && rToStack.status == .signaled 9)

  -- Bare-metal macOS Apple Silicon RUSAGE_INFO_V6 + opt-in hardwareCounters / TelemetryConfig.all + preferPCores
  let rUname ← Process.exec "uname" #["-sm"] { timeoutMs := some 5000 }
  if rUname.succeeded && rUname.stdoutTrimmed == "Darwin arm64" then
    let rVmm ← Process.exec "/usr/sbin/sysctl" #["-n", "kern.hv_vmm_present"] { timeoutMs := some 5000 }
    let isVm := rVmm.succeeded && rVmm.stdoutTrimmed == "1"
    if !isVm then
      let hetero ← Process.hasHeterogeneousCores
      let rCpu ← (Command.new "/bin/sh" #["-c", "i=0; while [ $i -lt 200 ]; do i=$((i+1)); done"]
        |>.withTimeoutMs 5000
        |>.withPreferPCores true
        |>.withHardwareCounters).exec
      let rAll ← (Command.new "/bin/sh" #["-c", "i=0; while [ $i -lt 200 ]; do i=$((i+1)); done"]
        |>.withTimeoutMs 5000
        |>.withPreferPCores true
        |>.withTelemetry).exec
      let pOk :=
        if hetero then
          rCpu.usage.pCoreInstructions.isSome &&
          (match rCpu.pCoreShareBps with | some p => p <= 10000 | none => false)
        else
          rCpu.pCoreShareBps.isNone
      check "bare-metal macOS Apple Silicon opt-in hardwareCounters & TelemetryConfig.all populate instructions, cycles, IPC, and P-core share"
        (rCpu.succeeded && rCpu.usage.instructions.isSome && rCpu.usage.cycles.isSome &&
         rCpu.ipcX100.isSome && rCpu.usage.anonPeakMemBytes.isNone && pOk &&
         rAll.succeeded && rAll.usage.instructions.isSome && rAll.usage.cycles.isSome &&
         rAll.usage.anonPeakMemBytes.isSome)
  else if !System.Platform.isOSX then
    -- Linux / POSIX opt-in hardware counters via perf_event_open(2): consistent when host PMU permits, clean none when restricted
    let rCpu ← (Command.new "/bin/sh" #["-c", "i=0; while [ $i -lt 500 ]; do i=$((i+1)); done"]
      |>.withTimeoutMs 5000
      |>.withHardwareCounters).exec
    let ipcOk :=
      if rCpu.usage.instructions.isSome && rCpu.usage.cycles.isSome then rCpu.ipcX100.isSome
      else rCpu.ipcX100.isNone
    check "non-macOS opt-in hardwareCounters are self-consistent when PMU is available, skip pgroup mem polling, and never report macOS P-core stats"
      (rCpu.succeeded && ipcOk && rCpu.usage.anonPeakMemBytes.isNone &&
       rCpu.usage.pCoreInstructions.isNone && rCpu.usage.pCoreCycles.isNone && rCpu.pCoreShareBps.isNone)

def testWorker : IO Unit := do
  -- Nonexistent executable, empty/NUL argv/cwd, and invalid env fail immediately (both preferPCores false & true)
  let bad1 ← Worker.spawn #["/nonexistent_lean_proc_worker_999"] { preferPCores := false }
  let bad2 ← Worker.spawn #["/nonexistent_lean_proc_worker_999"] { preferPCores := true }
  let badEmptyArgv ← Worker.spawn #[] {}
  let badEmptyExe ← Worker.spawn #[""] {}
  let badNulArgv ← Worker.spawn #["/bin/echo", "a\x00b"] {}
  let badNulCwd ← Worker.spawn #["true"] { cwd := some ⟨"/tmp\x00"⟩ }
  let badEnv ← Worker.spawn #["true"] { env := .inherit #[("A=B", some "1")] }
  let badEmptyCwd ← Worker.spawn #["true"] { cwd := some ⟨""⟩ }
  check "Worker.spawn rejects nonexistent executable, empty/NUL argv/cwd, and invalid env keys immediately"
    (bad1.toOption.isNone && bad2.toOption.isNone &&
     badEmptyArgv.toOption.isNone && badEmptyExe.toOption.isNone &&
     badNulArgv.toOption.isNone && badNulCwd.toOption.isNone &&
     badEnv.toOption.isNone && badEmptyCwd.toOption.isNone)

  -- withWorker monad polymorphism (StateT Nat IO) + writeBytes(some 0) non-poisoning + empty writeBytes + abort + readLine after close
  let (stRes, stFinal) ← StateT.run (s := (0 : Nat)) (Worker.withWorker #["/bin/cat"] fun w => do
    modify (· + 1)
    let wEmptyOk ← w.writeBytes ByteArray.empty (some 0)
    let wZeroTo ← w.writeLine "not_sent" (some 0) -- must return false WITHOUT poisoning healthy worker
    let wRealOk ← w.writeLine "still_healthy" (some 5000)
    let rReal ← w.readLine (some 5000)
    let wNulOk ← w.writeLine "pre\x00post" (some 5000)
    let rNul ← w.readLine (some 5000)
    let rShortTo ← w.readLine (some 40) -- short timeout must not disrupt subsequent cached-timer reads
    let wAfterShort ← w.writeLine "after_short" (some 1000)
    let rAfterShort ← w.readLine (some 1000)
    let cr ← w.close 2000
    let wAfterClose ← w.writeBytes ByteArray.empty (some 5000)
    let rAfterClose ← w.readLine (some 5000)
    return (wEmptyOk && !wZeroTo && wRealOk && rReal == .line "still_healthy" &&
            wNulOk && rNul == .line "pre\x00post" && rShortTo == .timedOut &&
            wAfterShort && rAfterShort == .line "after_short" &&
            cr.succeeded && !wAfterClose && rAfterClose == .eof)
  )
  let abortOk ← match ← Worker.spawn #["/bin/sleep", "10"] {} with
    | .ok w =>
      let t0 ← IO.monoNanosNow
      let cr ← w.abort
      let el := (← IO.monoNanosNow) - t0
      pure (cr.status == .signaled 9 && cr.rawExitCode == 137 && el < 1500000000)
    | .error _ => pure false
  check "Worker supports StateT polymorphism, writeBytes(some 0) non-poisoning, empty writeBytes, post-close EOF, and abort"
    (stRes.toOption == some true && stFinal == 1 && abortOk)

  -- maxLineBytes := 0 and immediate .lineTooLong without newline
  let zeroCapRes ← Worker.withWorker #["/bin/sh", "-c", "printf '\\na\\n'"]
    (opts := { maxLineBytes := 0 }) fun w => do
      let rEmpty ← w.readLine (some 5000)
      let rOver ← w.readLine (some 5000)
      return (rEmpty == .line "" && rOver == .lineTooLong)
  let noNlHugeRes ← Worker.withWorker #["/bin/sh", "-c", "printf '0123456789abcdef'; /bin/sleep 5"]
    (opts := { maxLineBytes := 8 }) (graceMs := 0) fun w => do
      let rOver ← w.readLine (some 2000)
      discard <| w.abort
      return rOver == .lineTooLong
  check "Worker handles maxLineBytes := 0 and reports immediate .lineTooLong without waiting for newline"
    (zeroCapRes.toOption == some true && noNlHugeRes.toOption == some true)

  -- EnvPolicy.clear in Worker (verifies parent HOME is not leaked and PATH works)
  let clearRes ← Worker.withWorker #["/bin/sh", "-c", "printf '%s|%s\\n' \"${HOME-UNSET}\" \"$K\""]
    (opts := { env := .clear #[("K", "val")] }) fun w => w.readLine (some 5000)
  check "Worker.spawn with EnvPolicy.clear isolates environment and works with withWorker"
    (clearRes.toOption == some (.line "UNSET|val"))

  -- withWorker aborts promptly on exception without waiting graceMs
  let tEx0 ← IO.monoNanosNow
  let exCaught ← try
    let _ ← Worker.withWorker #["/bin/sleep", "10"] (graceMs := 5000) fun _w =>
      (throw (IO.userError "boom") : IO Unit)
    pure false
  catch _ => pure true
  let exEl := (← IO.monoNanosNow) - tEx0
  check "Worker.withWorker aborts promptly on uncaught exception without stalling for graceMs"
    (exCaught && exEl < 1500000000)

  -- Worker.close (sendTerm := true): graceful SIGTERM exit vs SIGKILL escalation
  match ← Worker.spawn #["/bin/sh", "-c", "trap 'echo term_ok >&2; exit 0' TERM; echo up; while :; do /bin/sleep 0.05; done"] {} with
  | .ok w =>
    let rUp ← w.readLine (some 5000)
    let cr ← w.close (graceMs := 1500) (sendTerm := true)
    check "Worker.close (sendTerm := true) lets child exit cleanly on SIGTERM"
      (rUp == .line "up" && cr.succeeded && cr.stderr.contains "term_ok")
  | .error e => throw <| IO.userError s!"worker sendTerm test failed: {e}"

  match ← Worker.spawn #["/bin/sh", "-c", "trap '' TERM; echo up; while :; do /bin/sleep 0.05; done"] {} with
  | .ok w =>
    let rUp ← w.readLine (some 5000)
    let t0 ← IO.monoNanosNow
    let cr ← w.close (graceMs := 150) (sendTerm := true)
    let el := (← IO.monoNanosNow) - t0
    check "Worker.close (sendTerm := true) escalates to SIGKILL when child ignores SIGTERM"
      (rUp == .line "up" && cr.status == .signaled 9 && cr.rawExitCode == 137 && el < 2000000000)
  | .error e => throw <| IO.userError s!"worker sendTerm escalation test failed: {e}"

  if let some pyBin ← Env.findInPath "python3" then
    -- Interactive round-trip, writeBytes, timeoutMs := none / some 0, EPIPE after exit, concurrent close
    match ← Worker.spawn #[pyBin.toString, "-c",
      "import sys\nfor line in sys.stdin:\n    s = line.strip()\n    sys.stdout.write('echo:' + s + '\\n')\n    sys.stdout.flush()\n    if s == 'quit':\n        sys.stderr.write('bye_err\\n')\n        sys.stderr.flush()\n        sys.exit(7)\n"
    ] {} with
    | .ok w =>
      let pidLive ← w.pid
      let uLive ← w.usage
      let w1 ← w.writeBytes "ping\n".toUTF8 (some 5000)
      let r1 ← w.readLine none
      let rPoll ← w.readLine (some 0)
      let w2 ← w.writeLine "quit" (some 5000)
      let r2 ← w.readLine (some 5000)
      let rEof ← w.readLine (some 5000)
      let mut wAfterExit := true
      for _ in 0...<5 do
        if !(← w.writeLine "after_exit" (some 1000)) then
          wAfterExit := false
          break
        IO.sleep 20
      let cA ← IO.asTask (prio := .dedicated) (w.close 2000)
      let cB ← IO.asTask (prio := .dedicated) (w.close 2000)
      let resA ← IO.ofExcept (← IO.wait cA)
      let resB ← IO.ofExcept (← IO.wait cB)
      let pidClosed ← w.pid
      check "Worker writeBytes/writeLine/readLine (none & some 0), pid/usage, post-exit EPIPE, and concurrent close agree"
        (pidLive > 0 && (!System.Platform.isOSX || uLive.peakMemBytes > 0) &&
         w1 && r1 == .line "echo:ping" && rPoll == .timedOut && w2 && r2 == .line "echo:quit" &&
         rEof == .eof && !wAfterExit && resA == resB && resA.status == .exited 7 &&
         resA.stderr.contains "bye_err" && pidClosed == 0)
    | .error e => throw <| IO.userError s!"worker interactive test failed: {e}"

    -- Tail stderr retention after >64 KiB warnings AND maxStderrBytes := 0 draining
    match ← Worker.spawn #[pyBin.toString, "-c",
      "import sys\nfor i in range(1500):\n    sys.stderr.write(f'warn_{i:04d}_' + 'W'*60 + '\\n')\nsys.stderr.write('TAIL_SENTINEL\\n')\nsys.stderr.flush()\nsys.exit(1)\n"
    ] { maxStderrBytes := 64 * 1024 } with
    | .ok w =>
      let _ ← w.readLine (some 5000)
      let cr ← w.close 2000
      check "Worker stderr retains tail traceback after >64 KiB of warnings"
        (cr.status == .exited 1 && cr.stderr.contains "TAIL_SENTINEL" && !cr.stderr.contains "warn_0000_")
    | .error e => throw <| IO.userError s!"worker tail stderr test failed: {e}"

    match ← Worker.spawn #[pyBin.toString, "-c",
      "import sys\nsys.stderr.write('X' * 131072)\nsys.stderr.flush()\nsys.stdout.write('ok\\n')\nsys.stdout.flush()\n"
    ] { maxStderrBytes := 0 } with
    | .ok w =>
      let r1 ← w.readLine (some 5000)
      let cr ← w.close 2000
      check "Worker maxStderrBytes := 0 drains large stderr without deadlock and returns empty stderr"
        (r1 == .line "ok" && cr.succeeded && cr.stderrBytes.isEmpty)
    | .error e => throw <| IO.userError s!"worker zero-stderr test failed: {e}"

    -- Small (< 4 KiB) stderr captured immediately even when detached setsid grandchild holds stderr open
    match ← Worker.spawn #[pyBin.toString, "-c",
      "import subprocess, sys\nsys.stderr.write('tiny_err_msg\\n'); sys.stderr.flush()\nsubprocess.Popen([sys.executable, '-c', 'import time; time.sleep(0.6)'], stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=sys.stderr, start_new_session=True)\nsys.stdout.write('ready\\n'); sys.stdout.flush()\n"
    ] {} with
    | .ok w =>
      let rReady ← w.readLine (some 5000)
      let cr ← w.close 2000
      check "Worker captures < 4 KiB stderr immediately even when detached grandchild holds stderr open"
        (rReady == .line "ready" && cr.succeeded && cr.stderr.contains "tiny_err_msg")
    | .error e => throw <| IO.userError s!"worker small-stderr grandchild test failed: {e}"

    -- Framing: timeout preserves next lines, CRLF, partial writes, custom maxLineBytes recovery, NUL/non-UTF-8, EOF without \n
    match ← Worker.spawn #[pyBin.toString, "-c",
      "import sys, time\ntime.sleep(0.15)\nsys.stdout.buffer.write(b'\\x00p1')\nsys.stdout.buffer.flush()\ntime.sleep(0.05)\nsys.stdout.buffer.write(b'_\\xffp2\\r\\n')\nsys.stdout.buffer.write(b'A' * 300 + b'\\n')\nsys.stdout.buffer.write(b'after_huge\\n')\nsys.stdout.buffer.write(b'eof_no_nl')\nsys.stdout.buffer.flush()\n"
    ] { maxLineBytes := 128 } with
    | .ok w =>
      let rTo ← w.readLine (some 40)
      let r1 ← w.readLine (some 5000)
      let rHuge ← w.readLine (some 5000)
      let r2 ← w.readLine (some 5000)
      let r3 ← w.readLine (some 5000)
      let rEof ← w.readLine (some 5000)
      let cr ← w.close 2000
      let r1Ok := match r1 with | .line s => s.contains "p1_" && s.contains "p2" | _ => false
      check "Worker readLine preserves lines after timeout, handles NUL/non-UTF-8/CRLF/EOF-no-NL, and recovers after maxLineBytes"
        (rTo == .timedOut && r1Ok && rHuge == .lineTooLong && r2 == .line "after_huge" &&
         r3 == .line "eof_no_nl" && rEof == .eof && cr.succeeded)
    | .error e => throw <| IO.userError s!"worker framing test failed: {e}"

    -- Chunked framing edge cases: split \r\n across reads, exact maxLineBytes boundaries (incl. split & \r\n), and >4096-byte multi-chunk line
    match ← Worker.spawn #[pyBin.toString, "-c",
      "import sys, time\n" ++
      "w = sys.stdout.buffer.write\nf = sys.stdout.buffer.flush\n" ++
      "w(b'split\\r'); f(); time.sleep(0.03); w(b'\\n'); f()\n" ++
      "w(b'0123456789abcdef\\n'); f()\n" ++
      "w(b'01234567'); f(); time.sleep(0.03); w(b'89abcdef\\n'); f()\n" ++
      "w(b'0123456789abcde\\r\\n'); f()\n" ++
      "w(b'0123456789abcdefX\\n'); f()\n"
    ] { maxLineBytes := 16 } with
    | .ok w =>
      let rSplitCrLf ← w.readLine (some 5000)
      let rExact ← w.readLine (some 5000)
      let rExactSplit ← w.readLine (some 5000)
      let rExactCrLf ← w.readLine (some 5000)
      let rOver1 ← w.readLine (some 5000)
      let rEof ← w.readLine (some 5000)
      let cr ← w.close 2000
      let rLong ← Worker.withWorker #[pyBin.toString, "-c",
        "import sys\nsys.stdout.write('M' * 12000 + '\\n')\nsys.stdout.flush()\n"
      ] fun wLong => wLong.readLine (some 5000)
      let longOk := match rLong with
        | .ok (.line s) => s.length == 12000 && s.all (· == 'M')
        | _ => false
      check "Worker chunked framing handles split CRLF, exact maxLineBytes boundaries, and >4 KiB multi-chunk lines"
        (rSplitCrLf == .line "split" &&
         rExact == .line "0123456789abcdef" &&
         rExactSplit == .line "0123456789abcdef" &&
         rExactCrLf == .line "0123456789abcde" &&
         rOver1 == .lineTooLong && rEof == .eof && cr.succeeded && longOk)
    | .error e => throw <| IO.userError s!"worker chunked framing edge-case test failed: {e}"

    -- Pipe-backpressure writeLine timeout marks handle broken so close kills immediately
    match ← Worker.spawn #[pyBin.toString, "-c",
      "import sys, time\nsys.stdout.write('up\\n'); sys.stdout.flush()\ntime.sleep(5)\n"
    ] {} with
    | .ok w =>
      let _ ← w.readLine (some 5000)
      let bigPayload := String.ofList (List.replicate (2 * 1024 * 1024) 'Z')
      let wTimedOut := !(← w.writeLine bigPayload (some 80))
      let t0 ← IO.monoNanosNow
      let cr ← w.close 2000
      let el := (← IO.monoNanosNow) - t0
      check "Worker writeLine timeout marks handle broken so close kills promptly without burning graceMs"
        (wTimedOut && cr.status == .signaled 9 && cr.rawExitCode == 137 && el < 1000000000)
    | .error e => throw <| IO.userError s!"worker write-timeout test failed: {e}"

    -- Orphaned grandchild holding stderr open is swept on close
    match ← Worker.spawn #["/bin/sh", "-c", "/bin/sleep 10 >&2 & echo $!; exit 0"] {} with
    | .ok w =>
      let rReady ← w.readLine (some 5000)
      let gcPid := match rReady with | .line s => s.trimAscii.copy | _ => ""
      let t0 ← IO.monoNanosNow
      let cr ← w.close 2000
      let el := (← IO.monoNanosNow) - t0
      let mut gcDead := false
      if !gcPid.isEmpty && gcPid.all Char.isDigit then
        for _ in 0...<40 do
          let chk ← Process.exec "/bin/sh" #["-c", s!"kill -0 {gcPid} 2>/dev/null"] { timeoutMs := some 2000 }
          if !chk.succeeded then
            gcDead := true
            break
          IO.sleep 25
      check "Worker.close kills orphaned grandchild holding stderr open promptly"
        (!gcPid.isEmpty && cr.succeeded && el < 2000000000 && gcDead)
    | .error e => throw <| IO.userError s!"worker grandchild test failed: {e}"

  -- Worker PATH override/unset/clear/relative exe/cwd validation
  IO.FS.withTempDir fun pDir => do
    let binDir := pDir / "custom_bin"
    IO.FS.createDirAll binDir
    let customExe := binDir / "proc_path_probe"
    IO.FS.writeFile customExe "#!/bin/sh\necho worker_path_ok\n"
    let _ ← Process.exec "/bin/chmod" #["+x", customExe.toString] { timeoutMs := some 5000 }
    let wFound ← Worker.withWorker #["proc_path_probe"]
      (opts := { cwd := some pDir, env := .inherit #[("PATH", some "custom_bin")] }) fun w => w.readLine (some 5000)
    let wClearFound ← Worker.withWorker #["proc_path_probe"]
      (opts := { cwd := some pDir, env := .clear #[("PATH", binDir.toString)] }) fun w => w.readLine (some 5000)
    let wClearMiss ← Worker.spawn #["proc_path_probe"] { cwd := some pDir, env := .clear #[] }
    let wUnsetMiss ← Worker.spawn #["proc_path_probe"] { cwd := some pDir, env := .inherit #[("PATH", none)] }
    let wEmptyPathMiss ← Worker.spawn #["proc_path_probe"] { cwd := some binDir, env := .inherit #[("PATH", some "")] }
    let wRelExe ← Worker.withWorker #["./custom_bin/proc_path_probe"]
      (opts := { cwd := some pDir }) fun w => w.readLine (some 5000)
    let wBadCwd ← Worker.spawn #["true"] { cwd := some (pDir / "no_such_cwd") }
    check "Worker.spawn honors PATH override/unset/clear/empty, relative exe, and cwd validation" (
      wFound.toOption == some (.line "worker_path_ok") &&
      wClearFound.toOption == some (.line "worker_path_ok") &&
      wClearMiss.toOption.isNone && wUnsetMiss.toOption.isNone &&
      wEmptyPathMiss.toOption.isNone &&
      wRelExe.toOption == some (.line "worker_path_ok") && wBadCwd.toOption.isNone
    )

  -- Worker distinguishes explicit high exit codes (e.g. 137) from signal termination (SIGKILL = 9)
  match ← Worker.spawn #["/bin/sh", "-c", "exit 137"] {} with
  | .ok w =>
    let _ ← w.readLine (some 5000)
    let cr ← w.close 2000
    check "Worker.close distinguishes explicit exit(137) from SIGKILL via waitpid"
      (cr.status == .exited 137 && cr.rawExitCode == 137 && !cr.succeeded)
  | .error e => throw <| IO.userError s!"worker high-exit-code test failed: {e}"

  -- Worker.Options.minStackBytes: pre-exec RLIMIT_STACK boost, clamping, never-lowering,
  -- preferPCores, concurrent isolation, FD isolation, ENOEXEC fallback, and error reporting
  let req32 : Nat := 32 * 1024 * 1024
  let wBadStackExe ← Worker.spawn #["/nonexistent_lean_proc_worker_stack_999"]
    { minStackBytes := some req32 }
  let wBadStackCwd ← Worker.spawn #["/bin/sh", "-c", "echo ok"]
    { cwd := some "/nonexistent_lean_proc_worker_cwd_999", minStackBytes := some req32 }
  check "Worker.spawn with minStackBytes rejects nonexistent exe and cwd cleanly"
    (wBadStackExe.toOption.isNone && wBadStackCwd.toOption.isNone)

  if let some pyBin ← Env.findInPath "python3" then
    let pyRlimScript :=
      "import resource, sys\ns, h = resource.getrlimit(resource.RLIMIT_STACK)\nsys.stdout.write(f'{s} {h}\\n')\nsys.stdout.flush()\n"
    let parseWorkerRlim (res : Except String Worker.ReadLine) : Option (Int × Int) :=
      match res with
      | .ok (.line s) =>
        match s.trimAscii.copy.splitOn " " with
        | [sStr, hStr] =>
          match sStr.toInt?, hStr.toInt? with
          | some sv, some hv => some (sv, hv)
          | _, _             => none
        | _ => none
      | _ => none
    let queryWorkerRlim (exe : String) (opts : Worker.Options) : IO (Option (Int × Int)) := do
      let res ← Worker.withWorker #[exe, "-c", pyRlimScript] (opts := opts) fun w =>
        w.readLine (some 5000)
      return parseWorkerRlim res
    let checkPyStack (exe : String) : IO Bool := do
      let base? ← queryWorkerRlim exe {}
      let zero? ← queryWorkerRlim exe { minStackBytes := some 0 }
      let tiny? ← queryWorkerRlim exe { minStackBytes := some 4096 }
      let raised32? ← queryWorkerRlim exe { minStackBytes := some req32 }
      let clamped1G? ← queryWorkerRlim exe { minStackBytes := some (1024 * 1024 * 1024) }
      let hugeInf? ← queryWorkerRlim exe { minStackBytes := some UInt64.size }
      let pcore32? ← queryWorkerRlim exe { minStackBytes := some req32, preferPCores := true }
      let after? ← queryWorkerRlim exe {}
      let ok := match base?, zero?, tiny?, raised32?, clamped1G?, hugeInf?, pcore32?, after? with
        | some (bS, bH), some (zS, _), some (tS, _), some (r32S, _), some (c1GS, _), some (hInfS, _), some (p32S, _), some (aS, _) =>
          let expectedFor (req : Int) : Int :=
            if bS < 0 then bS
            else
              let want := max bS req
              if bH < 0 then want else min bH want
          let exp32 := expectedFor (Int.ofNat req32)
          let exp1G := expectedFor (Int.ofNat (1024 * 1024 * 1024))
          zS == bS && tS == bS && aS == bS &&
          (if exp32 < 0 then r32S < 0 else r32S >= exp32) &&
          (if exp1G < 0 then c1GS < 0 else c1GS >= exp1G) &&
          (if bH >= 0 then c1GS <= bH && hInfS == bH else hInfS < 0 || hInfS >= exp1G) &&
          (if exp32 < 0 then p32S < 0 else p32S >= exp32)
        | _, _, _, _, _, _, _, _ => false
      if !ok then
        IO.eprintln s!"[diag worker minStackBytes {exe}] base={repr base?} zero={repr zero?} tiny={repr tiny?} r32={repr raised32?} c1G={repr clamped1G?} hugeInf={repr hugeInf?} p32={repr pcore32?} after={repr after?}"
      return ok

    let mut stackOk ← checkPyStack pyBin.toString
    -- On macOS, also exercise framework Python builds (Homebrew / CLT, linked with -Wl,-stack_size)
    -- when present so pre-exec RLIMIT_STACK raising is verified even if PATH resolves a non-framework Python.
    if System.Platform.isOSX then
      for extraPy in #["/opt/homebrew/bin/python3", "/usr/bin/python3"] do
        if extraPy != pyBin.toString && (← FS.isExecutable ⟨extraPy⟩) then
          if (← queryWorkerRlim extraPy {}).isSome then
            if !(← checkPyStack extraPy) then
              stackOk := false
    check "Worker.Options.minStackBytes raises RLIMIT_STACK pre-exec, clamps to rlim_max/UInt64.size, survives preferPCores, and isolates parent"
      stackOk

    -- Concurrent Worker minStackBytes spawns (raised and unraised in parallel) stay isolated
    let base? ← queryWorkerRlim pyBin.toString {}
    let mut concTasks : Array (Task (Except IO.Error (Bool × Option (Int × Int)))) := #[]
    for idx in 0...<6 do
      let wantRaise := idx % 2 == 0
      let opts : Worker.Options :=
        if wantRaise then { minStackBytes := some req32 } else {}
      let t ← IO.asTask (prio := .dedicated) do
        let r ← queryWorkerRlim pyBin.toString opts
        return (wantRaise, r)
      concTasks := concTasks.push t
    let mut concOk := true
    for t in concTasks do
      let (wantRaise, got?) ← IO.ofExcept (← IO.wait t)
      match base?, got? with
      | some (bS, bH), some (gS, _) =>
        let exp32 : Int :=
          if bS < 0 then bS
          else
            let want := max bS (Int.ofNat req32)
            if bH < 0 then want else min bH want
        if wantRaise then
          if !(if exp32 < 0 then gS < 0 else gS >= exp32) then concOk := false
        else
          if gS != bS then concOk := false
      | _, _ => concOk := false
    check "concurrent Worker minStackBytes spawns stay isolated across threads without deadlocks" concOk

    -- Worker minStackBytes preserves FD isolation (macOS) and ENOEXEC /bin/sh fallback with EnvPolicy.clear + relative PATH
    IO.FS.withTempDir fun d => do
      let probeFile := d / "worker_fd_leak_probe.txt"
      let hLeak ← IO.FS.Handle.mk probeFile .write
      hLeak.putStr "parent_fd\n"
      hLeak.flush
      let fdCheckScript :=
        "import os, sys\nst_t = os.stat(sys.argv[1])\nleaked = False\nfor fd in range(3, 128):\n    try:\n        st = os.fstat(fd)\n        if st.st_dev == st_t.st_dev and st.st_ino == st_t.st_ino:\n            leaked = True\n    except OSError:\n        pass\nsys.stdout.write(('LEAKED' if leaked else 'CLEAN') + '\\n')\nsys.stdout.flush()\n"
      let rFdCheck ← Worker.withWorker #[pyBin.toString, "-c", fdCheckScript, probeFile.toString]
        (opts := { minStackBytes := some req32 }) fun w => w.readLine (some 5000)
      hLeak.putStr "still_open\n"
      hLeak.flush
      let fdIsoOk := match rFdCheck with
        | .ok (.line s) => !System.Platform.isOSX || s == "CLEAN"
        | _ => false

      let binDir := d / "ws_bin"
      IO.FS.createDirAll binDir
      let noShebang := binDir / "worker_no_shebang"
      IO.FS.writeFile noShebang "read line\nprintf 'w=%s env=%s home=%s\\n' \"$line\" \"$W_CUSTOM\" \"${HOME-UNSET}\"\n"
      let _ ← Process.exec "/bin/chmod" #["+x", noShebang.toString] { timeoutMs := some 5000 }
      let rNoSh ← Worker.withWorker #["worker_no_shebang"]
        (opts := {
          cwd := some d
          env := .clear #[("PATH", "ws_bin:/usr/bin:/bin"), ("W_CUSTOM", "ok99")]
          minStackBytes := some req32
        }) fun w => do
          let _ ← w.writeLine "hello_w" (some 5000)
          w.readLine (some 5000)
      check "Worker minStackBytes preserves FD isolation, EnvPolicy.clear, relative PATH, and ENOEXEC /bin/sh fallback"
        (fdIsoOk && rNoSh.toOption == some (.line "w=hello_w env=ok99 home=UNSET"))

def testFSAndLock : IO Unit := do
  -- isExecutable & lstatType? (including FIFO non-regular rejection)
  IO.FS.withTempDir fun d => do
    let nonExec := d / "noexec"
    let yesExec := d / "yesexec"
    let subDir := d / "adir"
    let dang := d / "dang"
    let fifo := d / "afifo"
    IO.FS.writeFile nonExec "#!/bin/sh\n"
    IO.FS.writeFile yesExec "#!/bin/sh\n"
    IO.FS.createDirAll subDir
    let _ ← Process.exec "/bin/chmod" #["0644", nonExec.toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0755", yesExec.toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "ln" #["-s", "--", "/tmp/no_such_target_999", dang.toString] { timeoutMs := some 5000 }
    let rFifo ← Process.exec "mkfifo" #["-m", "0755", fifo.toString] { timeoutMs := some 5000 }
    let fifoNotExec ← if rFifo.succeeded then pure !(← FS.isExecutable fifo) else pure true
    check "FS.isExecutable and FS.lstatType? classify files, dirs, FIFOs, and dangling symlinks" (
      !(← FS.isExecutable nonExec) && !(← FS.isExecutable subDir) && (← FS.isExecutable yesExec) &&
      fifoNotExec &&
      (← FS.lstatType? yesExec) == some .file && (← FS.lstatType? subDir) == some .dir &&
      (← FS.lstatType? dang) == some .symlink && (← FS.lstatType? (d / "missing")).isNone
    )

  -- unlinkSymlinkSafe: unlockParents=false preserves RO dir mode; unlockParents=true unlocks; blocks swaps
  IO.FS.withTempDir fun d => do
    let wt := d / "wt"
    let ext := d / "ext"
    IO.FS.createDirAll (wt / "ro_dir")
    IO.FS.createDirAll (wt / "zero_dir")
    IO.FS.createDirAll ext
    let _ ← Process.exec "ln" #["-s", "--", ext.toString, (wt / "ro_dir" / "pkg").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "ln" #["-s", "--", ext.toString, (wt / "zero_dir" / "pkg").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0555", (wt / "ro_dir").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0000", (wt / "zero_dir").toString] { timeoutMs := some 5000 }
    -- Default unlockParents := false must NOT chmod 0555 parent
    let noUnlockFail := !(← FS.unlinkSymlinkSafe wt "ro_dir/pkg" (unlockParents := false))
    let stillRo := (← lstatMode? (wt / "ro_dir")) == some 0o555
    -- unlockParents := true unlocks 0555 & 0000 parents and unlinks
    let okRo ← FS.unlinkSymlinkSafe wt "ro_dir/pkg" (unlockParents := true)
    let goneRo := (← FS.lstatType? (wt / "ro_dir" / "pkg")).isNone
    let okZero ← FS.unlinkSymlinkSafe wt "zero_dir/pkg" (unlockParents := true)
    let goneZero := (← FS.lstatType? (wt / "zero_dir" / "pkg")).isNone
    -- Parent symlink swap & non-symlink leaves refused
    IO.FS.writeFile (wt / "reg.txt") "x\n"
    let _ ← Process.exec "ln" #["-s", "--", ext.toString, (ext / "pkg").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "ln" #["-s", "--", ext.toString, (wt / "swapped").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0555", ext.toString] { timeoutMs := some 5000 }
    try
      let swapFail := !(← FS.unlinkSymlinkSafe wt "swapped/pkg" (unlockParents := true))
      let extPkgStill := (← FS.lstatType? (ext / "pkg")) == some .symlink
      let extModeStill := (← lstatMode? ext) == some 0o555
      let rootSym := d / "root_link"
      let _ ← Process.exec "ln" #["-s", "--", wt.toString, rootSym.toString] { timeoutMs := some 5000 }
      let rootSymFail := !(← FS.unlinkSymlinkSafe rootSym "ro_dir/no_such_link")
      let trailRootFail := !(← FS.unlinkSymlinkSafe ⟨s!"{wt}/"⟩ "ro_dir/no_such_link")
      let missBadRelFail := !(← FS.unlinkSymlinkSafe (d / "no_such_wt") "../ext/pkg")
      let regFail := !(← FS.unlinkSymlinkSafe wt "reg.txt")
      let dirLeafFail := !(← FS.unlinkSymlinkSafe wt "ro_dir")
      let badRelsFail :=
        !(← FS.unlinkSymlinkSafe wt "") &&
        !(← FS.unlinkSymlinkSafe wt ".") &&
        !(← FS.unlinkSymlinkSafe wt "/abs") &&
        !(← FS.unlinkSymlinkSafe wt "a//b") &&
        !(← FS.unlinkSymlinkSafe wt "a/b/") &&
        !(← FS.unlinkSymlinkSafe wt "../ext/pkg")
      let missingOk ← FS.unlinkSymlinkSafe wt "ro_dir/no_such_link"
      check "FS.unlinkSymlinkSafe respects unlockParents, unlinks safely, and blocks symlink swaps / bad paths"
        (noUnlockFail && stillRo && okRo && goneRo && okZero && goneZero &&
         swapFail && extPkgStill && extModeStill && rootSymFail && trailRootFail &&
         missBadRelFail && regFail && dirLeafFail && badRelsFail && missingOk)
    finally
      let _ ← Process.exec "/bin/chmod" #["0755", ext.toString] { timeoutMs := some 5000 }

  -- chmodTreeNoFollow: default 0o700/0o600 and custom mode bits without touching external symlinks
  IO.FS.withTempDir fun d => do
    let wt := d / "wt"
    let extFile := d / "ext_ro.txt"
    let extDir := d / "ext_ro_dir"
    IO.FS.createDirAll (wt / "ro_sub")
    IO.FS.createDirAll (wt / "zero_sub")
    IO.FS.createDirAll extDir
    IO.FS.writeFile (wt / "ro_sub" / "in.txt") "in\n"
    IO.FS.writeFile (wt / "zero_sub" / "z.txt") "z\n"
    IO.FS.writeFile extFile "ext\n"
    let _ ← Process.exec "ln" #["-s", "--", extFile.toString, (wt / "ext_file_link").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "ln" #["-s", "--", extDir.toString, (wt / "ext_dir_link").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0444", (wt / "ro_sub" / "in.txt").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0444", (wt / "ro_sub").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0000", (wt / "zero_sub" / "z.txt").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0000", (wt / "zero_sub").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0444", extFile.toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "/bin/chmod" #["0555", extDir.toString] { timeoutMs := some 5000 }
    try
      let okCh ← FS.chmodTreeNoFollow wt
      let rejSlash := !(← FS.chmodTreeNoFollow ⟨s!"{wt}/"⟩)
      let rejSymRoot := !(← FS.chmodTreeNoFollow (wt / "ext_dir_link"))
      let missingRootOk ← FS.chmodTreeNoFollow (d / "does_not_exist_tree")
      let customFile := wt / "ro_sub" / "custom.txt"
      IO.FS.writeFile customFile "c\n"
      let _ ← Process.exec "/bin/chmod" #["0600", customFile.toString] { timeoutMs := some 5000 }
      let okCustom ← FS.chmodTreeNoFollow wt (dirAddBits := 0o750) (fileAddBits := 0o640)
      let customMode := (← lstatMode? customFile).map (· &&& 0o640) == some 0o640
      let inMode := (← lstatMode? (wt / "ro_sub" / "in.txt")).map (· &&& 0o600) == some 0o600
      let zMode := (← lstatMode? (wt / "zero_sub" / "z.txt")).map (· &&& 0o600) == some 0o600
      let extFileStill := (← lstatMode? extFile) == some 0o444
      let extDirStill := (← lstatMode? extDir) == some 0o555
      check "FS.chmodTreeNoFollow unlocks internal tree, handles custom bits/ENOENT/symlinks without touching external targets"
        (okCh && rejSlash && rejSymRoot && missingRootOk && okCustom && customMode &&
         inMode && zMode && extFileStill && extDirStill)
    finally
      let _ ← Process.exec "/bin/chmod" #["0644", extFile.toString] { timeoutMs := some 5000 }
      let _ ← Process.exec "/bin/chmod" #["0755", extDir.toString] { timeoutMs := some 5000 }

  -- supportsCowClone on macOS APFS
  if System.Platform.isOSX then
    IO.FS.withTempDir fun d => do
      let src := d / "src"
      let dst := d / "dst"
      IO.FS.createDirAll src
      IO.FS.createDirAll dst
      check "FS.supportsCowClone detects APFS CoW support on macOS" (← FS.supportsCowClone src dst)

  -- writeFileAtomic & writeFileAtomicInDir + Lock full matrix
  IO.FS.withTempDir fun d => do
    let dirReal ← IO.FS.realPath d
    let snap := dirReal / "snap.json"
    let w1 ← FS.writeFileAtomic snap "v1\n".toUTF8 (overwrite := false)
    let mode1 ← lstatMode? snap
    let wDup ← FS.writeFileAtomic snap "clobber\n".toUTF8 (overwrite := false)
    let txt1 ← IO.FS.readFile snap
    let wOv ← FS.writeFileAtomic snap "v2\n".toUTF8 (overwrite := true)
    let txt2 ← IO.FS.readFile snap
    let _ ← Process.exec "ln" #["-s", "--", "/tmp/no_such_atomic_target_999", (dirReal / "dang.json").toString] { timeoutMs := some 5000 }
    let _ ← Process.exec "ln" #["-s", "--", snap.toString, (dirReal / "sym.json").toString] { timeoutMs := some 5000 }
    IO.FS.createDirAll (dirReal / "adir")
    let symParent := dirReal / "sym_parent"
    let _ ← Process.exec "ln" #["-s", "--", (dirReal / "adir").toString, symParent.toString] { timeoutMs := some 5000 }
    let wDang ← FS.writeFileAtomic (dirReal / "dang.json") "x".toUTF8 (overwrite := true)
    let wDangNoOv ← FS.writeFileAtomic (dirReal / "dang.json") "x".toUTF8 (overwrite := false)
    let wSym ← FS.writeFileAtomic (dirReal / "sym.json") "x".toUTF8 (overwrite := true)
    let wDir ← FS.writeFileAtomic (dirReal / "adir") "x".toUTF8 (overwrite := true)
    let wSymPar ← FS.writeFileAtomic (symParent / "x.json") "x".toUTF8 (overwrite := true)
    let wBadLeaf ← FS.writeFileAtomicInDir dirReal "../escape.json" "x".toUTF8 (overwrite := true)
    let wTrailDir ← FS.writeFileAtomicInDir ⟨s!"{dirReal}/"⟩ "x.json" "x".toUTF8 (overwrite := true)
    -- Double-slash path (e.g. macOS `$TMPDIR` with trailing `/` joined via `/ "file"`) must succeed
    let dblSlashPath : System.FilePath := System.FilePath.mk s!"{dirReal}/" / "double_slash.json"
    let wDblSlash ← FS.writeFileAtomic dblSlashPath "ok\n".toUTF8 (overwrite := false)
    -- Long filename (>= 240 bytes) falls back to short temp name cleanly
    let longLeaf := String.ofList (List.replicate 235 'a') ++ ".txt"
    let wLongLeaf ← FS.writeFileAtomicInDir dirReal longLeaf "long\n".toUTF8 (overwrite := false)
    let wBadPaths :=
      (match ← FS.writeFileAtomic ⟨""⟩ "x".toUTF8 with | .ioError _ => true | _ => false) &&
      (match ← FS.writeFileAtomic ⟨"/"⟩ "x".toUTF8 with | .ioError _ => true | _ => false) &&
      (match ← FS.writeFileAtomic ⟨"."⟩ "x".toUTF8 with | .ioError _ => true | _ => false) &&
      (match ← FS.writeFileAtomic ⟨".."⟩ "x".toUTF8 with | .ioError _ => true | _ => false) &&
      (match ← FS.writeFileAtomic ⟨s!"{dirReal}/"⟩ "x".toUTF8 with | .ioError _ => true | _ => false)
    let noTmps := !(← dirReal.readDir).any fun e => e.fileName.endsWith ".tmp"

    -- Lock: exclusive, shared, try*, Guard.release idempotency, symlink/invalid refusal, exception release, StateT polymorphism, cross-process flock
    let lockPath := dirReal / ".test.lock"
    let (exStRes, exStN) ← StateT.run (s := (0 : Nat)) (Lock.withExclusive lockPath (do modify (· + 1); return "ex_ok"))
    let _ ← Process.exec "ln" #["-s", "--", lockPath.toString, (dirReal / ".sym.lock").toString] { timeoutMs := some 5000 }
    let symLockFail := (← Lock.withExclusive (dirReal / ".sym.lock") (pure "bad")).toOption.isNone
    let invalidLocksFail :=
      (← Lock.acquireExclusive ⟨""⟩).toOption.isNone &&
      (← Lock.acquireExclusive ⟨"/tmp/bad\x00.lock"⟩).toOption.isNone &&
      (← Lock.acquireExclusive ⟨s!"{dirReal}/"⟩).toOption.isNone &&
      (← Lock.acquireExclusive (dirReal / "adir")).toOption.isNone &&
      (← Lock.acquireExclusive (dirReal / "dang.json")).toOption.isNone
    let threwAndReleased ← do
      let threw ← try
        let _ ← Lock.withExclusive lockPath (throw (IO.userError "boom") : IO Unit)
        pure false
      catch _ => pure true
      let relock ← Lock.tryWithExclusive lockPath (pure true)
      let shThrew ← try
        let _ ← Lock.withShared lockPath (throw (IO.userError "boom2") : IO Unit)
        pure false
      catch _ => pure true
      let relock2 ← Lock.tryWithExclusive lockPath (pure true)
      pure (threw && relock.toOption == some (some true) && shThrew && relock2.toOption == some (some true))
    let sharedMatrixOk ← do
      match ← Lock.tryAcquireShared lockPath with
      | .error _ | .ok none => pure false
      | .ok (some g1) =>
        let innerOk ← try
          let sh2 ← Lock.withShared lockPath (pure true)
          let trySh ← Lock.tryWithShared lockPath (pure true)
          let exBlocked := (← Lock.tryWithExclusive lockPath (pure true)).toOption == some none
          pure (sh2.toOption == some true && trySh.toOption == some (some true) && exBlocked)
        finally
          g1.release
          g1.release -- idempotent double release
        let exAfter ← match ← Lock.tryAcquireExclusive lockPath with
          | .ok (some gEx) => gEx.release; pure true
          | _ => pure false
        pure (innerOk && exAfter)
    let exBlocksShared ← do
      match ← Lock.acquireExclusive lockPath with
      | .error _ => pure false
      | .ok g =>
        let blocked ← try
          pure ((← Lock.tryWithShared lockPath (pure true)).toOption == some none)
        finally
          g.release
        pure blocked
    let crossProcOk ←
      if let some pyBin ← Env.findInPath "python3" then
        let rCont ← Lock.withExclusive lockPath do
          let chk ← Process.exec pyBin.toString #["-c",
            "import fcntl, sys\nf = open(sys.argv[1], 'a')\ntry:\n    fcntl.flock(f.fileno(), fcntl.LOCK_EX | fcntl.LOCK_NB)\n    print('ACQUIRED')\nexcept BlockingIOError:\n    print('BLOCKED')\n",
            lockPath.toString] { timeoutMs := some 5000 }
          return chk.succeeded && chk.stdoutTrimmed == "BLOCKED"
        pure (rCont.toOption == some true)
      else pure true

    check "FS.writeFileAtomic and Lock enforce atomic no-clobber, 0600 mode, double-slash normalization, symlink safety, shared/exclusive flock, StateT polymorphism, and idempotent release"
      (w1 == .ok && mode1 == some 0o600 && wDup == .alreadyExists && txt1 == "v1\n" &&
       wOv == .ok && txt2 == "v2\n" && wDang == .nonRegularTarget && wDangNoOv == .nonRegularTarget &&
       wSym == .nonRegularTarget &&
       wDir == .nonRegularTarget && (match wSymPar with | .ioError _ => true | _ => false) &&
       (match wBadLeaf with | .ioError _ => true | _ => false) &&
       (match wTrailDir with | .ioError _ => true | _ => false) &&
       wDblSlash == .ok && wLongLeaf == .ok && wBadPaths && noTmps &&
       exStRes.toOption == some "ex_ok" && exStN == 1 && symLockFail && invalidLocksFail &&
       threwAndReleased && sharedMatrixOk && exBlocksShared && crossProcOk)

public def main : IO UInt32 := do
  testArgv
  testEnv
  testExecCore
  testExecStdio
  testPhaseTimingAndTelemetry
  testWorker
  testFSAndLock
  IO.println "All lean-process tests passed!"
  return 0
