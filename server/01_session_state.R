# server/01_session_state.R -- the session's settings copy and its reactive state (rv).
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  cfg <- CONFIG
  # The Token Management Engine's mode chosen on the Tokens tab last time
  # (prefs/tme.json), for this session's copy of the settings.
  tme_saved <- tryCatch(tme_prefs_read(), error = function(e) list(mode = NA_character_))
  if (!is.na(tme_saved$mode)) cfg$tme$mode <- tme_saved$mode
  # Installed desktop build only (R/desktop.R): stop once the last tab is closed.
  desktop_watch(session)

  rv <- reactiveValues(
    agents = default_agents(cfg, DEFAULT_ACTIVE),
    plan = NULL, plan_msg = NULL,
    history = list(), kg = empty_kg(), analytics = NULL, consensus = NULL,
    running = FALSE, stop_requested = FALSE,
    current_speaker = NULL, formatted_output = "",
    ui_keys = list(),
    keys_rev = 0,            # bumped when .secrets/keys.txt is reloaded (refresh_api_keys)
    usage_log = list(),  # the debate's meter: one record per AI request (from the strict ledger)
    tme_plan = NULL, tme_plan_args = NULL,      # the debate's token budget (R/tme_budget.R), set when it starts
    roster_ready = FALSE,   # the Participants step done for the current plan (built from it, or composed by hand)
    gate_flash_until = NULL,   # after a premature Run click: show the missing steps above Run until then (30 s)
    tme_alerts = list(), tme_fired = character(0),   # the budget warnings shown for this debate
    debate_id = NULL,    # the debate the current transcript belongs to (set by Run, or by loading one)
    next_debate_id = new_debate_id(),   # the debate being prepared: planner / role calls count toward it
    run_log = list(),    # activity log: run clicks, API calls, warnings/errors (Debate Setup tab)
    loaded_providers = NULL,  # one-shot: providers a just-loaded debate needs active
    cae = NULL,              # Claim Adjudication Engine store for the current debate (R/claim_*.R)
    mth_attachments = list(),  # full texts attached for the methodology audit (this session only)
    inv = NULL,              # the invention run (R/invention_engine.R); saved with the session
    inv_docs = list(),       # documents read for the invention brief (this session only, never saved)
    inv_custom = NULL,       # a drafted profile for a custom kind of invention
    inv_token = 0,           # bumped when the invention run is replaced: stale job results are dropped
    inv_brief_rev = 0,       # bumped when the brief editor must be redrawn (drafted, loaded, reset)
    debate_token = 0         # bumped when a new debate starts or one is loaded: a background
                             # result for an older debate is then discarded, never applied
  )

