# 📝 SimpleLog-FP

<p align="center">
  <img src="assets/simplelog-fp-logo.svg" alt="SimpleLog-FP logo" width="640">
</p>

[![License: MIT](https://img.shields.io/badge/License-MIT-1E3A8A.svg)](https://opensource.org/licenses/MIT)
[![Free Pascal](https://img.shields.io/badge/Free%20Pascal-3.2.2+-3B82F6.svg)](https://www.freepascal.org/)
[![Lazarus](https://img.shields.io/badge/Lazarus-4.0+-60A5FA.svg)](https://www.lazarus-ide.org/)
![Supports Windows](https://img.shields.io/badge/support-Windows-F59E0B?logo=Windows)
![Supports Linux](https://img.shields.io/badge/support-Linux-F59E0B?logo=Linux)
[![Version](https://img.shields.io/badge/version-1.2.0-8B5CF6.svg)](CHANGELOG.md)
![No Dependencies](https://img.shields.io/badge/dependencies-none-10B981.svg)
[![Part of FP Toolkit](https://img.shields.io/badge/part%20of-FP%20Toolkit-1D3EC2.svg)](https://ikelaiah.github.io/fp-toolkit/)

Console and file logging for Free Pascal, in one unit you can learn in five minutes.

<p align="center">
  <img src="assets/console-output.svg" alt="Five log lines, one per level, with colored level tags and aligned messages" width="760">
</p>

```pascal
uses SimpleLog;

var
  Log: TSimpleLog;
begin
  Log := TSimpleLog.Both('app.log');   // or .Console, or .FileLog('app.log')
  Log.Info('User %s logged in', ['Ada']);
end.
```

Nothing to create, free, flush, or configure.

## ✨ What You Get

- **Five levels**: debug, info, warning, error, fatal
- **Console, file, or both**, with millisecond timestamps
- **Readable terminals**: colored, aligned level tags; plain text when redirected or when `NO_COLOR` is set
- **Rotation**: numbered backups, optionally zipped; a failed rotation never deletes a log
- **Thread-safe** within a process
- **Your choice on errors**: ignore logging failures (default) or raise them
- **No dependencies** beyond standard Free Pascal units

## 📦 Install

Copy [`src/SimpleLog.pas`](src/SimpleLog.pas) into your project, or open
`packages/lazarus/simplelog_fp.lpk` in Lazarus and choose **Use → Add to Project**.

## ⚙️ Configure

```pascal
Log := TSimpleLog.Both('app.log')
  .SetMinLevel(llInfo)               // hide debug messages
  .SetMaxFileSize(5 * 1024 * 1024)   // rotate at 5 MB
  .SetMaxRotateFiles(5)              // keep 5 backups
  .SetArchiveLogFiles(True);         // zip them
```

> [!IMPORTANT]
> Assign chained calls back. `Log := Log.SetMinLevel(llInfo).SetSilent(False);`
> works; without `Log :=`, only the first call takes effect.

## 🔍 How It Works

```mermaid
flowchart LR
  call["Log.Info(...)"] --> lock["Take the lock"]
  lock --> filter{"Level high enough,<br/>and not silent?"}
  filter -- no --> drop["Ignore"]
  filter -- yes --> line["Add timestamp and level"]
  line --> console["Console<br/>styled on a terminal"]
  line --> due{"File at its<br/>size limit?"}
  due -- yes --> rotate["Rotate"] --> append
  due -- no --> append["Append to file"]
```

## 📚 Learn More

| Read | For |
|---|---|
| [Getting Started](docs/getting-started.md) | A short walkthrough |
| [Cheat Sheet](docs/cheat-sheet.md) | The whole API on one page |
| [Manual](docs/SimpleLogger.md) | Exact behavior: rotation, colors, errors, threads |
| [Changelog](CHANGELOG.md) | What changed |

| Run | To see |
|---|---|
| [HelloLog](examples/HelloLog/HelloLog.pas) | Levels, formatting, filtering |
| [FileLogging](examples/FileLogging/FileLogging.pas) | Files, both outputs, silent mode |
| [Rotation](examples/Rotation/Rotation.pas) | Plain backups and zip archives |
| [FileErrors](examples/FileErrors/FileErrors.pas) | Silent and raised errors |
| [ThreadSafeExample](examples/ThreadSafeExample/ThreadSafeExample.pas) | Logging from several threads |

## 🎯 Is It for You?

**Yes** for command-line tools, utilities, and small to medium desktop applications.

**No** if you need JSON, network sinks, categories, configuration files, or
several processes writing one file. Keeping those out is what keeps this simple.

## 🧪 Tests

```bash
lazbuild --build-mode=Debug tests/TestRunner.lpi
tests/TestRunner.exe --all --format=plainnotiming
```

CI runs the suite on Windows and Ubuntu.

## 🤝 Contributing

Keep it simple: no feature bloat, easy to understand, focused on core logging.
See [CONTRIBUTING.md](CONTRIBUTING.md).

## ⚖️ License

MIT. See [LICENSE](LICENSE.md).

## 🙏 Acknowledgments

- [Free Pascal Dev Team](https://www.freepascal.org/) for the Pascal compiler
- [Lazarus IDE Team](https://www.lazarus-ide.org/) for such an amazing IDE
- The kind and helpful individuals on various online platforms such as:
    - [Unofficial Free Pascal discord server](https://discord.com/channels/570025060312547359/570091337173696513)
    - [Free Pascal & Lazarus forum](https://forum.lazarus.freepascal.org/index.php)
    - [Tweaking4All Delphi, Lazarus, Free Pascal forum](https://www.tweaking4all.com/forum/delphi-lazarus-free-pascal/)
    - [Laz Planet - Blogspot](https://lazplanet.blogspot.com/) / [Laz Planet - GitLab](https://lazplanet.gitlab.io/)
    - [Delphi Basics](https://www.delphibasics.co.uk/index.html)
    - @gcarreno for various suggestions and improvements
- All contributors who have helped improve this project
