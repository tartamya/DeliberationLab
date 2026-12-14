# Building the portable "Deliberation Lab" (Windows)

Produces a self-contained folder anyone can unzip and run — no R install, no
Rtools, no admin rights. Do this once on a machine with internet.

> **Your API keys must not travel with the build.** Keys live in
> `.secrets\keys.txt` — a *hidden* folder that Explorer does not show by
> default but *does* copy. Step 2 excludes it explicitly, and step 5 checks
> that nothing slipped through. Do not skip step 5.

## Final folder layout (this is what you zip)

```
DeliberationLab\                       <- ZIP this whole folder
├─ Start Deliberation Lab.bat          <- (from packaging\)  the launcher
├─ launch.R                            <- (from packaging\)  R startup script
├─ README.txt                          <- (from packaging\)  user instructions
├─ R-Portable\                         <- a portable R 4.4.x (see step 1)
│   └─ App\R-Portable\bin\Rscript.exe  <- (found automatically by the .bat)
├─ app\                                <- the app, copied WITHOUT private data (step 2)
│   ├─ app.R
│   ├─ R\ ...
│   ├─ config\   (*.json, critical_rules.txt, secrets.example.R -- NO keys)
│   └─ www\
└─ library\                            <- the app's R packages (see step 3)
    ├─ shiny\  bslib\  DT\  plotly\  ...
```

`sessions\`, `reports\` and `topics\` are created at runtime when the recipient first
saves or exports a debate.

## Steps

### 1. Get a portable R that MATCHES the packages (R 4.4.x)
Download **R-Portable 4.4.x** (e.g. from sourceforge.net/projects/rportable/)
and extract it into `DeliberationLab\R-Portable\`.
IMPORTANT: it must be R **4.4.x** — the packages below are compiled for R 4.4.

### 2. Copy the app — without keys or private data
Do **not** copy the folder in Explorer. Use `robocopy` with exclusions, from a
Command Prompt:

```bat
robocopy "C:\R Projects\Debate Simulator" "C:\...\DeliberationLab\app" /E ^
  /XD .secrets .git .claude .Rproj.user renv sessions reports topics outputs tests packaging ^
  /XF keys.txt secrets.R *.rds *.lnk *.docx *.pdf *.jpg roles.backup-*.json ~$* .Rhistory .RData
```

What each exclusion keeps out:

| Excluded | Why |
|---|---|
| `.secrets\`, `keys.txt`, `secrets.R` | your real API keys (`secrets.R` is the legacy location) |
| `sessions\`, `reports\`, `topics\`, `outputs\`, `*.rds` | your saved debates, exported reports, saved debate topics, dependency maps and workbench runs — private |
| `.git\`, `.claude\`, `.Rproj.user\` | version history and tool settings |
| `renv\` | the project package cache — `library\` (step 3) replaces it |
| `tests\`, `packaging\` | not needed to run |
| `*.docx`, `*.pdf`, `*.jpg` | research drafts and images in the project root — not used by the app |
| `roles.backup-*.json` | automatic backups of your role library — the app never reads them |

`robocopy` exit codes 0–7 mean success; 8 or above is a real error.
`config\secrets.example.R` (blank) is kept on purpose so the app starts with no keys.

### 3. Install the app's packages into `library\` (binaries, no Rtools)
From a Command Prompt, run R-Portable's Rscript to install the dependencies as
CRAN **binaries** straight into the bundled library (this is the robust way —
it avoids copying renv's cache links):

```bat
cd /d "C:\...\DeliberationLab"
"R-Portable\App\R-Portable\bin\Rscript.exe" -e "dir.create('library',showWarnings=FALSE); install.packages(c('shiny','bslib','DT','plotly','visNetwork','igraph','later','httr2','jsonlite','digest','chromote','htmltools'), lib='library', type='binary', repos='https://cran.r-project.org')"
```

`install.packages` pulls every transitive dependency (rlang, cli, httpuv, …)
automatically. No Rtools needed because these are prebuilt binaries.

### 4. Drop in the launcher files
Copy `launch.R`, `Start Deliberation Lab.bat`, and `README.txt` from this
`packaging\` folder into `DeliberationLab\` (the root, next to `app\`).

### 5. Check that no keys or private data were copied — must print NOTHING
```bat
dir /s /b /a "C:\...\DeliberationLab\app" | findstr /i /l /c:".secrets" /c:"keys.txt" /c:"\secrets.R" /c:"\sessions\" /c:"\topics\" /c:".rds"
```
If anything is listed, delete it and run the check again before going on.

### 6. Test
Double-click **Start Deliberation Lab.bat**. A console appears, the browser
opens to `http://127.0.0.1:<port>`, and the app loads. On a clean build no
provider has a key, so the Active Providers list starts empty apart from the
local ones. Enter a key on the **Settings** tab and run a short debate to
confirm.

### 7. Zip and distribute
Right-click `DeliberationLab` → Send to → Compressed (zipped) folder.
Recipients unzip anywhere and double-click the .bat. (Expect ~400-700 MB.)

## Notes
- **Chrome/Edge**: the styled PDF uses headless Edge/Chrome (present on Windows).
  If absent, PDFs fall back to plain text automatically — nothing to bundle.
- **Per-OS**: this build is Windows-only. Build separately on macOS/Linux.
- **Updating the app**: replace the contents of `app\` using the step 2
  command, re-run the step 5 check, and re-zip; `R-Portable\` and `library\`
  can stay.
