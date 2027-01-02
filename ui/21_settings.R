# ui/21_settings.R -- the Settings tab. app.R puts the parts together into the page.

# ---- Settings -----------------------------------------------------------
UI_PARTS$settings <- nav_panel(
  "Settings", icon = icon("gear"),
  layout_columns(
    col_widths = c(6),
    # R/ui_prefs.R: which tabs are shown, saved to prefs/ui_prefs.json and applied
    # whenever the app starts. Home and Settings are always shown.
    card(card_header("Tabs to show"), card_body(
      checkboxGroupInput("visible_tabs", NULL, choices = OPTIONAL_TABS, selected = OPTIONAL_TABS, inline = TRUE, width = "100%"),
      div(actionLink("tabs_all", "Check all"), " | ", actionLink("tabs_none", "Uncheck all"), " | ", actionLink("tabs_debate", "Debate only"), " | ",
          actionLink("tabs_invention", "Invention only")),
      p(class = "small text-muted", style = "margin-top:6px;",
        "Unticked tabs are hidden, and your choice is remembered the next time the app starts. Home and Settings are always shown. ",
        "Hiding a tab only hides it: nothing it does is switched off, and the app shows it again if it needs to take you there."))),
    # R/usage_ledger.R: every AI request the app has made, kept in usage/.
    card(card_header("Token and cost ledger"), card_body(fillable = FALSE,
      p(class = "small text-muted", "Every AI request the app has made -- debates (with their preparation), the Invention tab, ",
        "the Topic Finder, the Workbench, key tests -- recorded as the provider reported it and priced at the rates in ",
        "config/pricing.json when it was made. Kept in the usage/ folder, whether or not a session is saved."),
      uiOutput("ledger_totals"),
      DTOutput("ledger_table"),
      div(style = "margin-top:6px;", actionButton("ledger_refresh", "Refresh", class = "btn-sm"),
          downloadButton("dl_ledger", "Full ledger (CSV, one row per request)", class = "btn-sm")))),
    # R/settings_snapshot.R: every setting of every tab as text, for diagnosing a run.
    card(card_header("Diagnostics: all settings"), card_body(fillable = FALSE,
      p(class = "small text-muted", "Every setting of every tab, the participants, the plan, the state of the work, which ",
        "providers have keys (never the keys), the configuration files and the versions -- as one text file, for finding out ",
        "why a debate project went wrong. A copy is written automatically to the diagnostics folder each time a deliberation ",
        "starts, and the report bundle includes one. API keys and email addresses are never written; the topic, background ",
        "and rules are."),
      downloadButton("dl_settings", "Download all settings (text file)", class = "btn-sm"))),
    card(card_header("API keys"), card_body(
      # Must match resolve_api_key(): env var > key typed here > keys file.
      p(class = "text-muted", "Each provider's key comes from the first of: an environment variable, a key typed or loaded here, then .secrets/keys.txt. ",
        "Keys typed or loaded here are used for this session and are never written to the app's files (Remember, below, keeps them in your browser instead). A newly keyed provider is ticked unless it is opt-in (OpenAI, Claude, Perplexity): tick those yourself."),
      # A key file from the user's own computer (the same provider=key lines as
      # .secrets/keys.txt): read into this session, the uploaded copy deleted at once.
      fileInput("keys_file", NULL, buttonLabel = "Load keys from a file...", placeholder = "provider=key lines, as in keys.txt",
                accept = c(".txt", "text/plain"), width = "100%"),
      uiOutput("key_inputs"),
      checkboxInput("keys_remember", "Remember these keys on this computer, in this browser", value = FALSE, width = "100%"),
      p(class = "small text-muted", style = "margin-top:-6px;",
        "Remembered keys are kept in this browser's storage on your computer (not on the app's server) and filled in the next time ",
        "you open the app here. Anyone who uses this computer account and browser could find them: use it only on your own computer, ",
        "ideally with keys that have a spending limit. Untick to remove them."),
      actionButton("save_keys", "Use these keys", class = "btn-sm"),
      actionButton("test_keys", "Test keys and credits (turn off failing)", class = "btn-sm"),
      uiOutput("key_test_result"),
      hr(),
      actionButton("clear_cache", "Clear response cache", class = "btn-sm"),
      textOutput("cache_status"),
      hr(),
      # R/speech.R: Windows speech, one announcement at a time, never blocking the app.
      checkboxInput("speak_stages", "Announce completed stages aloud (debate rounds, consensus, invention stages, background jobs, workbench)",
                    value = TRUE, width = "100%"),
      actionButton("speak_test", "Test the voice", class = "btn-sm"))),
    # Claim adjudication, step 3: cited sources are looked up in open
    # scholarly databases. Free; no key needed for Crossref.
    card(card_header("Source checks (claim adjudication)"), card_body(
      checkboxInput("cae_check_sources", "Check cited sources against Crossref, Semantic Scholar and OpenAlex", value = TRUE),
      checkboxInput("cae_strict_sources", "A critical claim can be Supported only if at least one of its sources was found there (a preprint counts only once published)", value = TRUE),
      # arXiv (the user's choice, 2026-12-24): exact arXiv ids, abstracts other
      # services lack, and prior art for technical inventions. Reaches the
      # background jobs through DELIB_ARXIV (source_arxiv_on()).
      checkboxInput("src_arxiv", "Also look up arXiv: cited arXiv papers by their id, abstracts the other services lack, and prior art for technical inventions", value = TRUE),
      textInput("cae_crossref_email", "Contact email for Crossref's faster lane (optional)", value = "", placeholder = "leave blank -- nothing is sent"),
      p(class = "small text-muted", "The email, if given, is sent to Crossref only. Lookups are cached in cache/sources, so each source is looked up once. ",
        "Unticking the first box also stops the methodology audit looking up open-access full texts and abstracts (Europe PMC, Crossref, Semantic Scholar), ",
        "and unticks the Invention tab's literature search. arXiv allows one request every 3 seconds, so its lookups are slower. ",
        "A preprint (arXiv, bioRxiv, medRxiv, SSRN...) is marked as not peer reviewed; it counts as a reliable source only when its published version is known."),
      uiOutput("source_key_status")))
  )
)
