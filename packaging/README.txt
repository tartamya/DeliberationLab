DELIBERATION LAB  -  portable edition
=====================================

WHAT THIS IS
  A self-contained copy of the Multi-LLM Deliberation Laboratory: several
  AI models from different providers debate a question you pose, under a
  chosen debate format, and a synthesis step writes up the consensus and
  the dissent. Nothing to install - it brings its own copy of R.

HOW TO RUN
  1. Double-click   "Start Deliberation Lab.bat"
  2. Wait ~10-20 seconds. Your web browser opens automatically.
  3. Use the app in the browser.
  4. To STOP the app: close the black console window.

FIRST-TIME SETUP  -  API KEYS  (required for cloud providers)
  The app talks to LLM providers: OpenAI, Claude, Grok, Sarvam, Gemini,
  Celeris, DeepSeek, Mistral and Perplexity. You supply your own key(s).
  Local models (GPT4All, Ollama) need no key.

  EITHER  for one session only - nothing written to disk:
    Open the "Settings" tab, paste your key(s), click "Use these keys".

  OR      permanently:
    Create the folder   app\.secrets\   and in it a plain-text file
    keys.txt  with one line per provider, for example:

        openai=sk-...
        claude=sk-ant-...
        deepseek=sk-...

    Names: openai, claude, grok, sarvam, gemini, celeris, deepseek,
    mistral, perplexity. Lines starting with # are ignored.

  If the same provider has a key in several places, the app uses the
  first it finds in this order:
    1. an environment variable (e.g. OPENAI_API_KEY)
    2. a key typed on the Settings tab
    3. app\.secrets\keys.txt
  Keys are never written into saved debates or exported reports.

NOTES
  - Styled PDF export uses Microsoft Edge / Chrome (already present on
    Windows). If none is found, PDFs fall back to a plain-text layout.
  - Saved debates are written to   app\sessions\
    and exported report bundles to   app\reports\
  - Every debate shows a cost estimate and a "Run Integrity" report on the
    Consensus tab. Read the integrity report before trusting a result: it
    says whether the run actually did what you configured.
  - 64-bit Windows 10 / 11 required.

TROUBLESHOOTING
  - "Could not find Rscript.exe" : the R-Portable folder is missing or was
    not extracted next to the .bat.
  - Browser did not open : manually visit the  http://127.0.0.1:PORT
    address printed in the console window.
  - A provider shows errors : check the key on the Settings tab, and use
    the "Test keys" button.
