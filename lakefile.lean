import Lake
open Lake DSL System

def strictWarnings : Bool :=
  get_config? wfail == some "true"

def sanitizeCompileFlags : Array String :=
  match get_config? sanitize with
  | some "ubsan" => #["-g", "-fsanitize=undefined", "-fno-sanitize-recover=all", "-fno-omit-frame-pointer", "-fstack-protector-strong"]
  | some "asan"  => #["-g", "-fsanitize=address", "-fno-omit-frame-pointer"]
  | some "all"   => #["-g", "-fsanitize=address,undefined", "-fno-sanitize-recover=all", "-fno-omit-frame-pointer", "-fstack-protector-strong"]
  | _            => #[]

def sanitizeLinkFlags : Array String :=
  match get_config? sanitizeLink with
  | some lib => if lib.isEmpty then #[] else #[lib]
  | none =>
    match get_config? sanitize with
    | some "ubsan" => #["-fsanitize=undefined", "-fno-sanitize-recover=all"]
    | some "asan"  => #["-fsanitize=address"]
    | some "all"   => #["-fsanitize=address,undefined", "-fno-sanitize-recover=all"]
    | _            => #[]

package process where
  leanOptions :=
    #[⟨`doc.verso, true⟩, ⟨`doc.verso.module, true⟩] ++
    (if strictWarnings then #[⟨`warningAsError, true⟩] else #[])
  moreLinkArgs := sanitizeLinkFlags

extern_lib libprocess_shim pkg := do
  let src ← inputTextFile (pkg.dir / "c_shim" / "process_shim.c")
  let lean ← getLeanInstall
  let cc := (← IO.getEnv "PROCESS_CC").getD ((← IO.getEnv "LEAN_CC").getD "cc")
  let cFlags :=
    #["-O2", "-Wall", "-Wextra", "-std=c99", "-fPIC"] ++
    (if strictWarnings then #["-Werror"] else #[]) ++
    sanitizeCompileFlags
  let obj ← buildO (pkg.buildDir / "c_shim" / "process_shim.o") src
    #["-I", lean.includeDir.toString] cFlags cc
  buildStaticLib (pkg.staticLibDir / nameToStaticLib "process_shim") #[obj]

@[default_target]
lean_lib «Process» where
  roots := #[
    `Process,
    `Process.Types,
    `Process.Argv,
    `Process.FS,
    `Process.Env,
    `Process.Exec,
    `Process.Worker,
    `Process.Lock
  ]

@[test_driver]
lean_exe «process-test» where
  root := `Test.Main

lean_exe «process-bench» where
  root := `Bench.Main
