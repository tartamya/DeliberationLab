DELIBERATION LAB  -  desktop edition
====================================

WHAT THIS IS
  The Multi-LLM Deliberation Laboratory: several AI models from different
  providers debate a question you pose, under a chosen debate format, and a
  synthesis step writes up the consensus and the dissent. It brings its own
  copy of R; nothing else needs installing.

STARTING AND STOPPING
  Start:  Start menu (or desktop) > Deliberation Lab.
          A small "Starting..." window shows for a few seconds, then the app
          opens in your web browser.
  Again:  starting it while it already runs just opens it in the browser.
  Stop:   close the browser tab. The app stops by itself about 90 seconds
          after the last tab closes -- but not while a background job (the
          claim judge, the Workbench, an invention step) is still running.

API KEYS  (needed for the cloud providers; local models need none)
  Start menu > Deliberation Lab > Edit API keys.
  Notepad opens your keys file. Remove the # in front of a provider's line,
  paste your key after the = sign, and save:

      deepseek=sk-...
      mistral=...

  Names: openai, claude, grok, sarvam, gemini, celeris, deepseek, mistral,
  glm, perplexity. The app notices the change while it runs.

  Or, for one session only (nothing saved): the app's Settings tab.
  If a provider has a key in several places, the app uses the first of:
    1. an environment variable (e.g. OPENAI_API_KEY)
    2. a key typed on the Settings tab
    3. the keys file
  Keys are never written into saved debates or exported reports.

WHERE YOUR FILES ARE
  Everything lives in the install folder (by default
  %LOCALAPPDATA%\Programs\Deliberation Lab\app\):
    sessions\   saved debates          reports\   exported report bundles
    topics\     Topic Finder topics    usage\     the token and cost ledger
    prefs\      which tabs are shown   .secrets\keys.txt   your API keys
  Installing an update keeps all of these, and your participant library
  (config\roles.json). Uninstalling also leaves them in place; delete the
  folder yourself if you want them gone.

NOTES
  - Styled PDF export uses Chrome, or Microsoft Edge if Chrome is absent.
  - 64-bit Windows 10 or 11.

TROUBLESHOOTING
  - "stopped while starting": the message shows the end of the log. The
    full log is  run\launch.log  in the install folder.
  - The browser did not open: run\port.txt holds the port; visit
    http://127.0.0.1:<that port>/
  - A provider shows errors: check its key, and use the Settings tab's
    "Test keys" button.
