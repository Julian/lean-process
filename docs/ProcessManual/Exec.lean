import VersoManual
import Process

open Verso.Genre Manual

set_option verso.docstring.elabMarkdown false

#doc (Manual) "One-Shot Execution and Telemetry" =>
%%%
tag := "exec"
file := "exec"
%%%

`Process.Exec` and `Process.Types` provide session-isolated POSIX execution backed by the C99
shim (`c_shim/process_shim.c`). Every child runs in its own session (`setsid` /
`POSIX_SPAWN_SETSID`), and any orphaned grandchildren left in the child's process group are swept
with `kill(-pid, SIGKILL)` on exit or timeout.

# Configuration and Command Builder
%%%
tag := "exec-config"
file := "config"
%%%

Use record syntax on `ExecOptions` / `Command`, or compose fluent `Command` builders (`new`,
`ofArgv`, `toArgv`, `arg`, `appendArgs`, `withCwd`, `withEnvPolicy`, `clearEnv`, `setEnv`,
`setEnvs`, `unsetEnv`, `unsetEnvs`, `withStdin*`, `withStdout`, `withStderr`,
`withStderrToStdout`, `withInheritStdio`, `withTimeoutMs`, `withNoTimeout`, `withKillGraceMs`,
`withPhaseTiming`, `withPreferPCores`, `withMinStackBytes`, `withTelemetry`,
`withHardwareCounters`, `withProcessGroupMemory`).

{docstring Process.EnvPolicy}

{docstring Process.Stdin}

{docstring Process.StdoutTarget}

{docstring Process.StderrTarget}

{docstring Process.PhaseTimingConfig}

{docstring Process.TelemetryConfig}

{docstring Process.TelemetryConfig.none}

{docstring Process.TelemetryConfig.all}

{docstring Process.ExecOptions}

{docstring Process.Command}

{docstring Process.Command.new}

{docstring Process.Command.ofArgv}

{docstring Process.Command.toArgv}

{docstring Process.Command.setEnv}

{docstring Process.Command.setEnvs}

{docstring Process.Command.unsetEnv}

{docstring Process.Command.withInheritStdio}

{docstring Process.Command.withMinStackBytes}

{docstring Process.Command.withTelemetry}

{docstring Process.Command.withHardwareCounters}

{docstring Process.Command.withProcessGroupMemory}

# Execution Functions
%%%
tag := "exec-functions"
file := "functions"
%%%

{docstring Process.execArgv}

{docstring Process.exec}

{docstring Process.run}

{docstring Process.output}

{docstring Process.outputBytes}

{docstring Process.status}

{docstring Process.Command.exec}

{docstring Process.Command.run}

{docstring Process.Command.output}

{docstring Process.Command.outputBytes}

{docstring Process.Command.status}

# Exit Status, Outcomes, and Telemetry
%%%
tag := "exec-results"
file := "results"
%%%

{docstring Process.ExitStatus}

{docstring Process.ExitStatus.succeeded}

{docstring Process.ExitStatus.toInt}

{docstring Process.ExitStatus.exitCode?}

{docstring Process.ExitStatus.signal?}

{docstring Process.ExitStatus.spawnErrno}

{docstring Process.PhaseTiming}

{docstring Process.ResourceUsage}

{docstring Process.ResourceUsage.cpuNs}

{docstring Process.ResourceUsage.ipcX100}

{docstring Process.ResourceUsage.pCoreShareBps}

{docstring Process.ExecResult}

{docstring Process.ExecResult.succeeded}

{docstring Process.ExecResult.check}

{docstring Process.ExecResult.exitCode}

{docstring Process.ExecResult.exitCode?}

{docstring Process.ExecResult.signal?}

{docstring Process.ExecResult.spawnErrno}

{docstring Process.ExecResult.stdout}

{docstring Process.ExecResult.stderr}

{docstring Process.ExecResult.stdout?}

{docstring Process.ExecResult.stderr?}

{docstring Process.ExecResult.stdoutTrimmed}

{docstring Process.ExecResult.stderrTrimmed}

{docstring Process.ExecResult.effectiveWallNs}

{docstring Process.ExecResult.cpuNs}

{docstring Process.ExecResult.peakMemBytes}

{docstring Process.ExecResult.ipcX100}

{docstring Process.ExecResult.pCoreShareBps}

{docstring Process.ExecResult.errSummary}

{docstring Process.ExecError}

{docstring Process.ExecError.result}

{docstring Process.pidUsage}

{docstring Process.pgroupAnonMemBytes}

{docstring Process.hasHeterogeneousCores}

{docstring Process.promoteToPCores}
