; =============================================================================
; installer.iss -- Inno Setup 6 script for the Deliberation Lab installer
; -----------------------------------------------------------------------------
; Do not compile this by hand: packaging/build_installer.R assembles the staging
; folder (bundled R, packages, app, launcher) and then calls ISCC with
;   /DStageDir=...  /DOutDir=...  /DAppVersion=...  /DIconFile=...
;
; A per-user install (no admin rights): {autopf} is
; %LOCALAPPDATA%\Programs, so the app folder stays writable and the app keeps
; its saved debates, reports, ledger and keys beside itself, as it always has.
; Those files are made while the app runs, so neither an update nor the
; uninstaller touches them.
; =============================================================================

#ifndef StageDir
  #error StageDir is not defined -- run packaging/build_installer.R
#endif

[Setup]
AppId={{6F1B7C1E-3E2A-4C55-9C1D-DE11BE7A7AB1}
AppName=Deliberation Lab
AppVersion={#AppVersion}
AppVerName=Deliberation Lab {#AppVersion}
AppPublisher=Deliberation Lab
DefaultDirName={autopf}\Deliberation Lab
DefaultGroupName=Deliberation Lab
DisableProgramGroupPage=yes
PrivilegesRequired=lowest
PrivilegesRequiredOverridesAllowed=
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
OutputDir={#OutDir}
OutputBaseFilename=DeliberationLab-Setup-{#AppVersion}
SetupIconFile={#IconFile}
UninstallDisplayIcon={app}\Deliberation Lab.exe
UninstallDisplayName=Deliberation Lab
Compression=lzma2/max
SolidCompression=yes
WizardStyle=modern
; The running app (hidden Rscript.exe) holds R's DLLs open: ask to close it
; before files are replaced.
CloseApplications=yes
RestartApplications=no

[Tasks]
Name: "desktopicon"; Description: "Create a &desktop shortcut"; GroupDescription: "Shortcuts:"

[Files]
; RuntimeExcludes (from the build script): folders a test run of the staging
; folder may have made -- saved debates, the ledger, keys, the launcher's log.
#ifndef RuntimeExcludes
  #define RuntimeExcludes "\app\.secrets,\run"
#endif
; The role library and invention profiles are edited from inside the app: an
; update must not overwrite the user's own versions.
Source: "{#StageDir}\*"; DestDir: "{app}"; Excludes: "\app\config\roles.json,\app\config\invention_types.json,{#RuntimeExcludes}"; Flags: recursesubdirs createallsubdirs ignoreversion
Source: "{#StageDir}\app\config\roles.json"; DestDir: "{app}\app\config"; Flags: onlyifdoesntexist uninsneveruninstall
Source: "{#StageDir}\app\config\invention_types.json"; DestDir: "{app}\app\config"; Flags: onlyifdoesntexist uninsneveruninstall

[Icons]
Name: "{group}\Deliberation Lab"; Filename: "{app}\Deliberation Lab.exe"; WorkingDir: "{app}"
Name: "{group}\Edit API keys"; Filename: "{app}\Deliberation Lab.exe"; Parameters: "--edit-keys"; WorkingDir: "{app}"
Name: "{group}\Read me"; Filename: "{app}\README.txt"
Name: "{group}\Uninstall Deliberation Lab"; Filename: "{uninstallexe}"
Name: "{userdesktop}\Deliberation Lab"; Filename: "{app}\Deliberation Lab.exe"; WorkingDir: "{app}"; Tasks: desktopicon

[Run]
Filename: "{app}\Deliberation Lab.exe"; Parameters: "--edit-keys"; Description: "Add my API keys now (opens Notepad)"; Flags: postinstall nowait skipifsilent unchecked
Filename: "{app}\Deliberation Lab.exe"; Description: "Start Deliberation Lab"; Flags: postinstall nowait skipifsilent

[UninstallDelete]
; Only the launcher's own log and port file. Saved debates, reports, the usage
; ledger, preferences and keys are left in place.
Type: filesandordirs; Name: "{app}\run"
