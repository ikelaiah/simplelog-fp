# SimpleLog-FP Manual

## Overview

SimpleLog-FP is a focused logging unit for Free Pascal applications. It writes
timestamped messages to the console, a file, or both without requiring object
lifetime management or third-party dependencies.

The library is intended for single-process applications that need straightforward
text logs. It does not provide structured events, category hierarchies, network
sinks, or cross-process file coordination.

## Quick Start

```pascal
uses
  SimpleLog;

var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Both('application.log')
    .SetMinLevel(llInfo);

  Log.Info('Application started');
  Log.Warning('Low disk space: %d%% remaining', [8]);
end;
```

Always initialize a logger with `Console`, `FileLog`, or `Both`. A default,
zero-initialized `TSimpleLog` has no output destinations.

## Factories

```pascal
class function Console: TSimpleLog; static;
class function FileLog(const AFileName: string): TSimpleLog; static;
class function Both(const AFileName: string): TSimpleLog; static;
```

Factory defaults are:

- Minimum level: `llDebug`
- Maximum file size: 10 MiB
- Backups: 1 plain file, or 10 zip archives
- Zip archiving: disabled
- Silent mode: disabled
- Console color mode: `ccmAuto`, scope `ccsLevel`
- File error mode: `lemSilent`

## Logging

```pascal
Log.Debug('Diagnostic detail');
Log.Info('Normal operation');
Log.Warning('Potential problem');
Log.Error('Recoverable failure');
Log.Fatal('Critical failure');

Log.Info('Processed %d records', [RecordCount]);
Log.Log(llInfo, 'A message with an explicit level');
```

`Fatal` records the `llFatal` severity; it does not terminate the application.
The caller remains responsible for shutdown or recovery.

Formatted overloads do not call `Format` when their level is filtered or silent
mode is active.

## Configuration

Configuration methods update the record and return a copy for chaining:

```pascal
Log := TSimpleLog.Both('application.log')
  .SetOutputs([odConsole, odFile])
  .SetFile('application.log')
  .SetMinLevel(llInfo)
  .SetMaxFileSize(5 * 1024 * 1024)
  .SetSilent(False)
  .SetColorMode(ccmAuto)
  .SetErrorMode(lemSilent);
```

When chaining, assign the result back. Without `Log :=`, only the first call
affects `Log`; later calls change a discarded copy:

```pascal
Log := Log.SetMinLevel(llInfo).SetSilent(False);  // correct
Log.SetMinLevel(llInfo).SetSilent(False);         // SetSilent has no effect on Log
```

Available methods:

```pascal
function SetOutputs(AOutputs: TOutputDestinations): TSimpleLog;
function SetFile(const AFileName: string): TSimpleLog;
function SetMinLevel(ALevel: TLogLevel): TSimpleLog;
function SetMaxFileSize(ASize: Int64): TSimpleLog;
function SetSilent(ASilent: Boolean): TSimpleLog;
function SetColorMode(AMode: TConsoleColorMode): TSimpleLog;
function SetUseColors(AUseColors: Boolean): TSimpleLog;
function SetColorScope(AScope: TConsoleColorScope): TSimpleLog;
function SetErrorMode(AMode: TLogErrorMode): TSimpleLog;
function SetArchiveLogFiles(AArchive: Boolean): TSimpleLog;
function SetMaxRotateFiles(ACount: Integer): TSimpleLog;
```

`SetMaxFileSize` clamps values below 1 KiB to 1 KiB.

`SetMaxRotateFiles` sets how many backups to keep, plain or zipped, and clamps
to `1..MAX_ROTATE_FILES` (255). Until it is called, the limit is 1 plain backup
or `DEFAULT_MAX_ROTATE_FILES` (10) zip archives.

`SetUseColors` is a convenience API retained for compatibility:

- `SetUseColors(True)` selects `ccmAlways`
- `SetUseColors(False)` selects `ccmNever`

## Console Colors

```pascal
TConsoleColorMode = (ccmAuto, ccmAlways, ccmNever);
```

- `ccmAuto` is the default. Output is styled only when the current `Output` text
  handle is an interactive terminal and the `NO_COLOR` environment variable is
  unset or empty.
- `ccmAlways` requests styling even when output is redirected. On Unix this
  writes ANSI escape sequences.
- `ccmNever` writes plain console text.

Styled output colors the line and pads the level tag so messages line up. Plain
output matches the log file exactly.

```pascal
TConsoleColorScope = (ccsLevel, ccsLine);
```

- `ccsLevel` is the default. Only the `[LEVEL]` tag is colored.
- `ccsLine` colors the whole line (the 1.0 behavior).

| Level | `ccsLevel` tag | `ccsLine` line |
|---|---|---|
| DEBUG | gray | gray |
| INFO | blue | default |
| WARNING | yellow | yellow |
| ERROR | red | red |
| FATAL | white on red | white on red |

On Windows, SimpleLog restores the console attributes that were active before
each message rather than imposing a hardcoded default.

When `Output` is closed, as in Windows GUI applications, console output is
skipped without an error.

All console levels currently write to standard `Output`. SimpleLog does not
route warnings or errors to `StdErr` automatically.

## File Error Policy

```pascal
TLogErrorMode = (lemSilent, lemRaise);
```

`lemSilent` is the default and preserves the traditional best-effort behavior:
directory, file, and rotation failures do not escape the logging call.

Use `lemRaise` when the application must observe failures:

```pascal
Log := TSimpleLog.FileLog('required/application.log')
  .SetErrorMode(lemRaise);

try
  Log.Info('Required audit event');
except
  on E: ESimpleLogError do
    WriteLn(StdErr, E.Message);
end;
```

With `Both`, console output is written before file output. A file exception can
therefore occur after the message has already appeared on the console.

## File Rotation

A file that has reached `MaxFileSize` is rotated before the next write. Backups
are numbered newest first: `app.log.1`, `app.log.2`, and so on. With
`SetArchiveLogFiles(True)` they are zipped: `app.log.1.zip`, `app.log.2.zip`.

With `SetMaxRotateFiles(3)` and every slot in use:

```mermaid
flowchart LR
  subgraph before["Before"]
    direction TB
    b0["app.log (full)"]
    b1["app.log.1"]
    b2["app.log.2"]
    b3["app.log.3"]
  end
  subgraph after["After"]
    direction TB
    a0["app.log (new)"]
    a1["app.log.1"]
    a2["app.log.2"]
    a3["app.log.3"]
    gone["deleted"]
  end
  b0 --> a1
  b1 --> a2
  b2 --> a3
  b3 --> gone
```

1. **Stage**: the active file becomes `<log>.archive.tmp`.
2. **Shift**: backups move up into the first free number. If all are taken, the
   oldest is set aside as `<log>.expired.tmp`.
3. **Store**: the staged log becomes backup 1, moved or zipped. Zips are built as
   `<log>.zip.tmp`.
4. **Clean up**: the staged log and the expired backup are deleted.

Nothing is deleted before step 4. If an earlier step fails, files are moved back
and logging continues in the active file; `lemRaise` raises `ESimpleLogError`
instead, and that message is not written to the file. A staged log left by an
interrupted run is stored on the next rotation.

- One entry can push a file past `MaxFileSize`, because size is checked before
  writing.
- Zipping runs in the calling thread under the logging lock, so the triggering
  write waits for it.
- Each zip holds one entry named after the log file.
- Backups numbered above `MaxRotateFiles`, for example after lowering it, are
  left untouched. So are plain backups after switching to zip, and the reverse.
- Rotation is designed for one process. Multiple processes must not write or
  rotate the same file concurrently.

## Performance

The file is opened and closed for every message, so each message is handed
to the system before the call returns and no logger needs closing. The cost depends on the
system: where antivirus software scans each open, expect several milliseconds or
more per message. Use `SetMinLevel` to keep busy loops out of the file.

## Timestamps

The fixed text format is:

```text
[yyyy-mm-dd hh:nn:ss.zzz] [LEVEL] message
```

The format does not depend on the system locale. The timestamp comes from `Now`
and represents local wall-clock time. It displays milliseconds but does not
include a UTC offset or timezone. Wall-clock time can jump when the system clock
changes and should not be used as a monotonic performance timer.

Messages containing line endings produce multi-line log entries; SimpleLog does
not escape message content.

## Thread-Safety Contract

SimpleLog uses one unit-level critical section:

- Logging calls are serialized within the process.
- Each configuration method is serialized.
- Read-only property access is serialized.
- Formatted logging makes the filter decision and formats the message under the
  same lock.
- Independent logger values are also serialized because the lock is global.

A multi-method configuration chain is not one atomic operation. Configure a
logger before sharing it when other threads must not observe intermediate
settings.

`TSimpleLog` has value semantics. Passing or assigning it by value copies the
configuration; later changes to one copy do not update another copy.

On Unix, the host program must initialize thread support in the normal Free
Pascal way by placing `cthreads` first in its program `uses` list before using
threads.

## Read-Only Properties

```pascal
property Outputs: TOutputDestinations;
property LogFile: string;
property MinLevel: TLogLevel;
property MaxFileSize: Int64;
property Silent: Boolean;
property ColorMode: TConsoleColorMode;
property ColorScope: TConsoleColorScope;
property UseColors: Boolean;
property ErrorMode: TLogErrorMode;
property ArchiveLogFiles: Boolean;
property MaxRotateFiles: Integer;
```

`UseColors` is `False` only for `ccmNever`; inspect `ColorMode` when the
distinction between automatic and always-on behavior matters.

## Enumerations

```pascal
TLogLevel = (llDebug, llInfo, llWarning, llError, llFatal);

TOutputDestination = (odConsole, odFile);
TOutputDestinations = set of TOutputDestination;

TConsoleColorMode = (ccmAuto, ccmAlways, ccmNever);
TConsoleColorScope = (ccsLevel, ccsLine);
TLogErrorMode = (lemSilent, lemRaise);
```

## Lazarus Package

Open `packages/lazarus/simplelog_fp.lpk` and add the `simplelog_fp` package to
the project. The package name intentionally differs from the public `SimpleLog`
unit name so the generated package unit cannot shadow the library.

## Resource Management

`TSimpleLog` is an advanced record. It does not require `Create`, `Free`,
`Finalize`, or `Flush`; each file write is completed before the logging call
returns.
