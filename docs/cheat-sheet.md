# 📋 SimpleLog Cheat Sheet

## Create

```pascal
Log := TSimpleLog.Console;
Log := TSimpleLog.FileLog('app.log');
Log := TSimpleLog.Both('app.log');
```

## Log

```pascal
Log.Debug('Detail for developers');
Log.Info('Normal operation');
Log.Warning('Unexpected, but handled');
Log.Error('Something failed');
Log.Fatal('Cannot continue');          // does not stop the program

Log.Info('Loaded %d users', [Count]);  // same for every level
Log.Log(llInfo, 'Level chosen at run time');
```

## Configure

Assign chains back: `Log := Log.SetMinLevel(llInfo).SetSilent(False);`

| Method | Default | Effect |
|---|---|---|
| `SetMinLevel(llInfo)` | `llDebug` | Hide lower levels |
| `SetOutputs([odConsole, odFile])` | from factory | Choose destinations |
| `SetFile('app.log')` | from factory | Change the log file |
| `SetSilent(True)` | `False` | Turn all output off or on |
| `SetColorMode(ccmAuto)` | `ccmAuto` | `ccmAuto`, `ccmAlways`, `ccmNever` |
| `SetColorScope(ccsLevel)` | `ccsLevel` | `ccsLevel` (tag) or `ccsLine` |
| `SetUseColors(False)` | | Short for `ccmNever` / `ccmAlways` |
| `SetMaxFileSize(1024 * 1024)` | 10 MiB | Rotate at this size (minimum 1 KiB) |
| `SetMaxRotateFiles(5)` | 1 plain, 10 zip | Backups to keep (1 to 255) |
| `SetArchiveLogFiles(True)` | `False` | Zip the backups |
| `SetErrorMode(lemRaise)` | `lemSilent` | Raise `ESimpleLogError` on file failures |

Every setting has a read-only property: `Log.MinLevel`, `Log.LogFile`, and so on.

## Recipes

```pascal
// Production: warnings and above, five zipped backups
Log := TSimpleLog.FileLog('prod.log')
  .SetMinLevel(llWarning)
  .SetMaxRotateFiles(5)
  .SetArchiveLogFiles(True);

// The log must be written
Log := TSimpleLog.FileLog('audit.log').SetErrorMode(lemRaise);
try
  Log.Info('Payment approved');
except
  on E: ESimpleLogError do
    WriteLn(StdErr, E.Message);
end;

// Quiet during tests
Log := TSimpleLog.Console.SetSilent(True);
```

Details: [Manual](SimpleLogger.md).
