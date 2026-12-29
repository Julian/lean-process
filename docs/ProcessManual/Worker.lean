import VersoManual
import Process

open Verso.Genre Manual

set_option verso.docstring.elabMarkdown false

#doc (Manual) "Persistent Worker IPC" =>
%%%
tag := "worker"
file := "worker"
%%%

`Process.Worker` manages long-lived, session-isolated child processes communicating over
newline-delimited stdout frames and raw/line-oriented stdin writes. Dedicated background reader
and writer tasks continuously drain stdout and bounded tail stderr so pipes never deadlock, while
enforcing parent-side wall-clock IPC timeouts and deterministic single-flight cleanup.

# Spawning and Scoped Lifecycle
%%%
tag := "worker-lifecycle"
file := "lifecycle"
%%%

{docstring Process.Worker.Options}

{docstring Process.Worker.ReadLine}

{docstring Process.Worker.CloseResult}

{docstring Process.Worker.CloseResult.succeeded}

{docstring Process.Worker.CloseResult.exitCode}

{docstring Process.Worker.CloseResult.stderr}

{docstring Process.Worker.Handle}

{docstring Process.Worker.spawn}

{docstring Process.Worker.withWorker}

# I/O, Telemetry, and Shutdown
%%%
tag := "worker-io"
file := "io"
%%%

{docstring Process.Worker.Handle.writeBytes}

{docstring Process.Worker.Handle.writeLine}

{docstring Process.Worker.Handle.readLine}

{docstring Process.Worker.Handle.pid}

{docstring Process.Worker.Handle.usage}

{docstring Process.Worker.Handle.close}

{docstring Process.Worker.Handle.abort}
