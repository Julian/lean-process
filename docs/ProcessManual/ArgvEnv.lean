import VersoManual
import Process

open Verso.Genre Manual

set_option verso.docstring.elabMarkdown false

#doc (Manual) "Argv and Environment Utilities" =>
%%%
tag := "argv-and-env"
file := "argv-and-env"
%%%

`Process.Argv` implements POSIX shell quoting, joining, and splitting (with strict and total
variants), while `Process.Env` provides environment variable validation, policy encoding, and
symlink-preserving `PATH` resolution.

# POSIX Argv Splitting and Quoting (`Process.Argv`)
%%%
tag := "argv"
file := "argv"
%%%

{docstring Process.Argv.split}

{docstring Process.Argv.splitStrict}

{docstring Process.Argv.quote}

{docstring Process.Argv.join}

# Environment Validation and PATH Lookup (`Process.Env`)
%%%
tag := "env"
file := "env"
%%%

{docstring Process.Env.isValidKey}

{docstring Process.Env.isValidValue}

{docstring Process.Env.encodeForExec}

{docstring Process.Env.encodeForSpawn}

{docstring Process.Env.findInPath}
