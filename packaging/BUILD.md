# Building the Deliberation Lab installer (Windows)

One command builds `dist\DeliberationLab-Setup-<version>.exe`, a normal
Windows installer: no admin rights, no R needed on the target machine.

```powershell
& "C:\Program Files\R\R-4.4.3\bin\Rscript.exe" --vanilla "C:\R Projects\Debate Simulator\packaging\build_installer.R"
```

Options: `--version=2026.12.23` (default: today's date), `--no-installer`
(stop after the staging folder, for testing), `--from=6` (reuse the staging
folder and redo only the checks and the installer), `--stage=stage2` (stage in
`dist/stage2` instead). A fresh build wipes its staging folder first, so it
refuses while the staged app is running from there: close that copy, or build
with `--stage=` set to another folder.

**Needs, all already on the build machine:** the R 4.4 the project's packages
are built for, the project's renv library (`C:\R Projects\renv\...`),
Inno Setup 6, and the .NET Framework 4 C# compiler that ships with Windows.
Nothing is downloaded.

## What the build does

| Step | What |
|---|---|
| 1 | Copies the running R into `R\` (without its manuals and tests) |
| 2 | Finds every package the app's code calls, adds their dependencies, and copies them from the renv library into `library\` |
| 3 | Copies the app as a **whitelist**: `app.R`, `R\`, `config\`, `www\`, `README.md`. Keys, saved debates, reports, topics, the ledger, preferences, caches and drafts cannot come along |
| 4 | Adds `launch.R`, `README.txt` and an icon |
| 5 | Compiles `Deliberation Lab.exe` from `launcher\DeliberationLab.cs` |
| 6 | **Fails the build** if a private file name or a key-shaped string is found in the app files |
| 7 | Compiles the installer with `installer.iss` |

Staging folder: `dist\stage\Deliberation Lab\`. `dist\` is git-ignored.

## The installed app

```
%LOCALAPPDATA%\Programs\Deliberation Lab\
├─ Deliberation Lab.exe     launcher: starts R hidden, opens the browser
├─ launch.R                 R startup: bundled library only, free port, log
├─ R\  library\             bundled R 4.4 and packages
├─ app\                     the app; it writes sessions\, reports\, usage\, ... here
└─ run\                     launch.log, and port.txt while the app runs
```

- **Per-user install** keeps the app folder writable, so the app's own code
  for saving files is unchanged.
- **Start menu:** Deliberation Lab, Edit API keys (`--edit-keys` opens
  `app\.secrets\keys.txt` in Notepad, from a blank template), Read me, Uninstall.
- **Stopping:** the app stops about 90 s after the last browser tab closes,
  never while a background job runs (`R/desktop.R`, enabled only by
  `launch.R`; `run_local.R` and the tests are unaffected).
- **Updates:** run a newer installer over the old one. Files the app made
  (debates, reports, ledger, keys, preferences) and the user's `roles.json` and
  `invention_types.json` are kept. The installer asks to close a running copy.
- **Uninstall** removes the program files and `run\`, never the user's data.
- **Unsigned:** Windows SmartScreen may warn on first run ("More info" >
  "Run anyway"). Signing needs a code-signing certificate.
