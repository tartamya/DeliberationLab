# The structured verdict and replicate runs (the combined study report, 31 Dec
# 2026): a fixed verdict field, and the same debate run again by the app's own
# loop and synthesis, with what the runs agree on. No request leaves the machine.

# ---- the verdict -----------------------------------------------------------------
test_that("verdicts are read onto the fixed scale; anything else is left unrecognised", {
  expect_equal(verdict_norm("yes_with_conditions"), "yes_with_conditions")
  expect_equal(verdict_norm("Yes, with conditions"), "yes_with_conditions")
  expect_equal(verdict_norm("GO"), "yes"); expect_equal(verdict_norm("conditional"), "yes_with_conditions")
  expect_equal(verdict_norm("limited"), "partial"); expect_equal(verdict_norm("Not now"), "not_now")
  expect_equal(verdict_norm("defer"), "not_now"); expect_equal(verdict_norm("reject"), "no")
  expect_equal(verdict_norm("No single answer"), "no_single_answer"); expect_equal(verdict_norm("it depends"), "no_single_answer")
  expect_equal(verdict_norm("maybe-ish"), ""); expect_equal(verdict_norm(NULL), ""); expect_equal(verdict_norm(list()), "")
  expect_equal(verdict_label("not_now"), "Not now"); expect_equal(verdict_label(""), "Not given"); expect_equal(verdict_label("junk"), "Not given")
})

test_that("the synthesis prompt asks for the verdict on the fixed scale, with a reason", {
  rp <- resolution_prompt(NULL)
  for (k in names(VERDICTS)) expect_match(rp$block, paste0("\"", k, "\""), fixed = TRUE)
  expect_match(rp$block, "verdict_reason", fixed = TRUE)
  expect_match(rp$fields, '"verdict": string, "verdict_reason": string', fixed = TRUE)
})

test_that("the audit keeps the verdict and checks it against the resolution", {
  a <- function(...) resolution_audit(list(consensus = "c", resolution_type = "resolved_with_tradeoffs", resolution_reason = "r", ...))
  ok <- a(verdict = "yes_with_conditions", verdict_reason = "A gated pilot.")
  expect_equal(ok$verdict, "yes_with_conditions"); expect_equal(ok$verdict_label, "Yes, with conditions"); expect_equal(ok$verdict_reason, "A gated pilot.")
  expect_false(any(grepl("verdict", resolution_warnings(ok), ignore.case = TRUE)))
  expect_match(paste(resolution_warnings(a()), collapse = " "), "gave no verdict", fixed = TRUE)
  expect_match(paste(resolution_warnings(a(verdict = "perhaps")), collapse = " "), "not one of the fixed values", fixed = TRUE)
  expect_match(paste(resolution_warnings(a(verdict = "no_single_answer")), collapse = " "), "no single answer, but the resolution says", fixed = TRUE)
  n <- resolution_audit(list(consensus = "c", resolution_type = "value_disagreement", resolution_reason = "r", minority_report = "m", verdict = "yes"))
  expect_true(any(vapply(n$flags, function(f) identical(f$level, "note") && grepl("read both reasons", f$text), NA)))
})

test_that("the verdict heads the resolution section in the app, the report and the text; older audits show none", {
  con <- list(consensus = "c", resolution_type = "resolved", resolution_reason = "r", verdict = "not_now", verdict_reason = "Measure first.")
  con$resolution_audit <- resolution_audit(con)
  h <- resolution_html(con)
  expect_match(h, "Verdict: Not now", fixed = TRUE); expect_match(h, "Measure first.", fixed = TRUE)
  expect_match(h, "<h5>Resolution</h5>", fixed = TRUE)                                  # the heading as before
  t <- resolution_text(con)
  expect_match(t, "## Verdict\nNot now -- Measure first.\n\n## Resolution", fixed = TRUE)
  old <- con; old$resolution_audit$verdict_label <- NULL; old$resolution_audit$verdict <- NULL
  expect_false(grepl("Verdict:", resolution_html(old), fixed = TRUE)); expect_false(grepl("## Verdict", resolution_text(old), fixed = TRUE))
  expect_match(consensus_to_text(con), "## Verdict\nNot now", fixed = TRUE)
  expect_match(as.character(consensus_html("T", con)), "Verdict: Not now", fixed = TRUE)
})

test_that("consensus_engine: a reply without a verdict is asked for it alone", {
  e <- load_app_env()
  orig <- e$llm_chat; withr::defer(assign("llm_chat", orig, envir = e))
  first <- '{"consensus": "Pilot first.", "minority_report": "None.", "recommendations": ["r"], "final_output": "plan", "resolution_type": "resolved", "resolution_reason": "x"}'
  sent <- list(); replies <- list(first, '{"verdict": "yes_with_conditions", "verdict_reason": "Only as a pilot."}')
  assign("llm_chat", function(cfg, pid, messages, ...) { sent[[length(sent) + 1]] <<- messages
    list(ok = TRUE, text = replies[[min(length(sent), 2)]], usage = list(prompt_tokens = 1, completion_tokens = 1), model = "m", cached = FALSE) }, envir = e)
  r <- e$consensus_engine(CFG, "Topic?", "A: yes", "mistral", "k")
  expect_true(r$ok); expect_length(sent, 2)
  expect_match(sent[[2]][[length(sent[[2]])]]$content, "\"verdict\"", fixed = TRUE)              # the completion asked for it
  expect_equal(r$data$verdict, "yes_with_conditions"); expect_equal(r$data$consensus, "Pilot first.")
})

# ---- replicate helpers ---------------------------------------------------------------
test_that("a minority report counts as dissent only when it records one", {
  for (s in c("", "None.", "None articulated in the deliberation.", "No minority position emerged; all converged.",
              "No minority report; all panelists converged.", "No formal minority position was recorded.", "N/A"))
    expect_false(rep_has_dissent(s), info = s)
  for (s in c("Conditional opposition: not until the fiscal test is done.", "The Challenger maintains that even a pilot is premature.",
              "Two panellists dissent on vehicle-class coverage."))
    expect_true(rep_has_dissent(s), info = s)
})

RUN <- function(label, verdict, recs, minority = "None.", cost = 0.2) list(label = label, verdict = verdict, verdict_label = verdict_label(verdict),
  verdict_reason = "", resolution = "resolved_with_tradeoffs", confidence = "70-80%", consensus = "c", minority = minority,
  dissent = rep_has_dissent(minority), recommendations = recs, cost = cost)
RUNS <- list(RUN("Run 1 (original)", "yes_with_conditions", c("Enact a state law first", "Ring-fence the revenue for buses")),
             RUN("Run 2", "partial", c("Pass enabling state legislation", "Run a baseline year"), minority = "The Skeptic opposes any pilot now."),
             RUN("Run 3", "yes_with_conditions", c("State legislation before any charge", "Ring-fence revenue for public transport", "Exempt two-wheelers")))

test_that("items carry run-based ids; a theme's runs are counted from its ids, never taken from the model", {
  it <- rep_items(RUNS)
  expect_equal(vapply(it, `[[`, "", "id"), c("R1.1", "R1.2", "R2.1", "R2.2", "M2", "R3.1", "R3.2", "R3.3"))
  th <- rep_validate_themes(list(
    list(label = "State law first", kind = "recommendation", items = list("R1.1", "R2.1", "R3.1", "R9.9"), runs = list(1, 2, 3, 4, 5)),  # unknown id dropped; "runs" ignored
    list(label = "Ring-fence revenue", kind = "recommendation", items = list("R1.2", "R3.2", "R1.1")),                                  # R1.1 already used
    list(label = "Mixed", kind = "recommendation", items = list("M2")),                                                                   # a dissent is not a recommendation
    list(label = "", kind = "dissent", items = list("M2"))), it)
  labs <- vapply(th, `[[`, "", "label")
  expect_equal(th[[1]]$runs, c(1, 2, 3)); expect_equal(th[[1]]$ids, c("R1.1", "R2.1", "R3.1"))
  expect_equal(th[[2]]$ids, c("R1.2", "R3.2")); expect_equal(th[[2]]$runs, c(1, 3))
  expect_true("The Skeptic opposes any pilot now." %in% labs)                                   # an unlabelled theme takes its first item's text
  expect_equal(sort(unlist(lapply(th, `[[`, "ids"))), sort(vapply(it, `[[`, "", "id")))        # every item placed exactly once
  expect_true("Exempt two-wheelers" %in% labs && "Run a baseline year" %in% labs)              # unplaced items stand alone
})

test_that("without the grouping call, items are grouped by shared words, by kind", {
  it <- rep_items(RUNS)
  g <- rep_validate_themes(rep_group_lexical(it), it)
  ring <- Filter(function(t) any(c("R1.2", "R3.2") %in% t$ids), g)
  expect_length(ring, 1); expect_equal(ring[[1]]$runs, c(1, 3))
  expect_true(all(vapply(g, function(t) length(unique(substr(t$ids, 1, 1))) == 1, NA)))     # never a recommendation with a dissent
})

test_that("the agreement sorts themes into every / most / some / one run, and says whether the verdict held", {
  it <- rep_items(RUNS)
  th <- rep_validate_themes(list(list(label = "State law first", kind = "recommendation", items = list("R1.1", "R2.1", "R3.1")),
                                 list(label = "Ring-fence revenue", kind = "recommendation", items = list("R1.2", "R3.2"))), it)
  ag <- replicate_agreement(RUNS, th)
  expect_equal(ag$n, 3); expect_false(ag$verdict_stable); expect_equal(ag$verdict_top, "yes_with_conditions"); expect_equal(ag$verdict_top_n, 2L)
  expect_equal(vapply(ag$themes_all, `[[`, "", "label"), "State law first")
  expect_equal(vapply(ag$themes_most, `[[`, "", "label"), "Ring-fence revenue")
  expect_setequal(vapply(ag$themes_once, `[[`, "", "label"), c("Run a baseline year", "Exempt two-wheelers"))
  expect_length(ag$dissent, 1); expect_equal(ag$dissent_runs, 1L); expect_equal(ag$cost, 0.6)
  rep <- list(runs = RUNS, agreement = ag, aborted = "")
  h <- replicate_html(rep)
  expect_match(h, "The verdict varied between runs: Yes, with conditions in 2, Partly / limited in 1 of 3", fixed = TRUE)
  expect_match(h, "In every run (3 of 3)", fixed = TRUE); expect_match(h, "\u25CF\u25CF\u25CF", fixed = TRUE)
  expect_match(h, "Dissent (recorded in 1 of 3 runs)", fixed = TRUE)
  tx <- replicate_text(rep)
  expect_match(tx, "## Replicates: what the runs agree on", fixed = TRUE); expect_match(tx, "\u25CF\u25CB\u25CF  Ring-fence revenue", fixed = TRUE)
  same <- lapply(RUNS, function(r) { r$verdict <- "no"; r })
  expect_match(replicate_html(list(runs = same, agreement = replicate_agreement(same, th))), "All 3 runs gave the same verdict: No.", fixed = TRUE)
  expect_equal(replicate_html(NULL), ""); expect_equal(replicate_text(list(runs = list())), "")
  expect_match(as.character(consensus_html("T", list(consensus = "c"), replicates = rep)), "Replicates: what the runs agree on", fixed = TRUE)
  expect_match(consensus_to_text(list(consensus = "c"), replicates = rep), "## Replicates", fixed = TRUE)
})

test_that("the grouping call: themes when it answers, a clean failure when it does not", {
  e <- load_app_env()
  orig <- e$llm_json; withr::defer(assign("llm_json", orig, envir = e))
  assign("llm_json", function(cfg, pid, messages, ..., required = NULL) {
    expect_equal(required, "themes"); expect_match(messages[[1]]$content, "R2.1 [recommendation] Pass enabling state legislation", fixed = TRUE)
    list(ok = TRUE, parsed = list(themes = list(list(label = "Law", kind = "recommendation", items = list("R1.1", "R2.1")))), usage = list(prompt_tokens = 1), provider = "mistral", model = "m") }, envir = e)
  r <- e$rep_align(CFG, rep_items(RUNS), "mistral", "k")
  expect_true(r$ok); expect_equal(r$themes[[1]]$label, "Law")
  assign("llm_json", function(...) list(ok = FALSE, error = "down"), envir = e)
  r2 <- e$rep_align(CFG, rep_items(RUNS), "mistral", "k")
  expect_false(r2$ok); expect_null(r2$themes); expect_match(r2$error, "down")
})

test_that("a debate's cost and duration are read from its own rows of the meter", {
  u <- list(list(debate_id = "d1", cost = 0.1, time = "2026-12-31 10:00:00"), list(debate_id = "d1", cost = 0.2, time = "2026-12-31 10:05:00"),
            list(debate_id = "d2", cost = 5, time = "2026-12-31 11:00:00"))
  expect_equal(rep_debate_cost(u, "d1"), 0.3); expect_equal(rep_debate_seconds(u, "d1"), 300); expect_true(is.na(rep_debate_seconds(u, "d2")))
})

# ---- the whole flow, in the app's server ------------------------------------------------
rep_stubs <- function(e, verdicts, env = parent.frame()) {
  names <- c("run_turn", "moderator_call", "consensus_engine", "llm_json")
  real <- lapply(names, get, envir = e); names(real) <- names
  withr::defer(for (n in names) assign(n, real[[n]], envir = e), envir = env)
  st <- new.env(); st$k <- 0L; st$turns <- 0L
  assign("run_turn", function(cfg, agent, phase_instruction, topic, history, kg, mode_name, objective_fragment, dimensions_txt, round_number, ...) {
    st$turns <- st$turns + 1L
    list(ok = TRUE, agent = agent$name, round = round_number, provider = agent$provider, model = "m",
         text = paste(agent$name, "turn", st$turns, "Confidence: 70%"), confidence = 70, usage = list(prompt_tokens = 100, completion_tokens = 50))
  }, envir = e)
  assign("moderator_call", function(cfg, topic, round_texts, round_number, ...)
    list(ok = TRUE, data = list(nodes = list(list(id = paste0("c", round_number), type = "Claim", label = paste("claim", round_number))), edges = list()),
         usage = list(prompt_tokens = 10, completion_tokens = 5)), envir = e)
  assign("consensus_engine", function(cfg, topic, full_history_txt, provider_id, api_key, ...) {
    st$k <- st$k + 1L; v <- verdicts[[min(st$k, length(verdicts))]]
    list(ok = TRUE, provider = "deepseek", model = "deepseek-chat", usage = list(prompt_tokens = 20, completion_tokens = 10),
         data = list(consensus = paste("Consensus", st$k), minority_report = if (st$k == 2) "The Skeptic opposes a pilot." else "None.",
                     recommendations = list(paste("Pass a state law, run", st$k), "Ring-fence revenue"), final_output = "",
                     resolution_type = "resolved_with_tradeoffs", resolution_reason = "r", verdict = v, verdict_reason = paste("Because", st$k)))
  }, envir = e)
  assign("llm_json", function(cfg, pid, messages, ..., required = NULL) {
    if ("themes" %in% required) return(list(ok = TRUE, provider = "deepseek", model = "deepseek-chat", usage = list(prompt_tokens = 5, completion_tokens = 5),
      parsed = list(themes = list(list(label = "Pass a state law", kind = "recommendation", items = list("R1.1", "R2.1", "R3.1")),
                                  list(label = "Ring-fence revenue", kind = "recommendation", items = list("R1.2", "R2.2", "R3.2"))))))
    list(ok = FALSE, error = "not stubbed")
  }, envir = e)
  st
}
rep_setup <- function(session, rv, e) {
  session$setInputs(active_providers = c("deepseek", "glm"), meta_provider = "deepseek", meta_model = "deepseek-chat",
    topic = "Should cities charge for congestion?", problem_details = "", critical_rules = "", apply_rules_debate = FALSE,
    apply_rules_consensus = FALSE, debate_title = "", mode = "Panel Discussion", moderator = "Neutral",
    objective = cfg_names(CFG$objectives)[1], n_rounds = 2, max_tokens = 4096, temperature = 0.7, reasoning_effort_idx = 2,
    language = "", auto_stop = FALSE, use_cache = FALSE, coordinator = "", narrative_type = "", narrative_type_custom = "",
    panel_design = "free", cae_live_level = "off", rep_n = 2)
  rv$ui_keys <- list(deepseek = "k", glm = "k")
  rv$agents <- list(agent_from_role(CFG, "Urban Economist", provider = "deepseek"), agent_from_role(CFG, "Public Health Epidemiologist", provider = "glm"))
  session$flushReact(); delib_ready(rv)
}
pump_until <- function(session, done, n = 400) for (i in seq_len(n)) { later::run_now(0.02); session$flushReact(); if (isTRUE(done())) break }

test_that("replicates: the debate runs again, the runs are compared, and the original run comes back intact (testServer)", {
  e <- load_app_env()
  orig_chat <- e$llm_chat; withr::defer(assign("llm_chat", orig_chat, envir = e))
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  assign("ollama_unload_all", function(...) character(0), envir = e)
  st <- rep_stubs(e, list("yes_with_conditions", "partial", "yes_with_conditions"))
  shiny::testServer(e$server, {
    rep_setup(session, rv, e)
    session$setInputs(run_discussion = 1); pump_until(session, function() !isTRUE(rv$running))
    session$setInputs(run_consensus = 1); session$flushReact()
    expect_equal(rv$consensus$resolution_audit$verdict, "yes_with_conditions")
    rv$decisions <- list(list(id = "D1", note = "work done on the original debate"))     # downstream work that must survive
    rv$hyp <- list(marker = "hypotheses of run 1")
    h1 <- rv$history; con1 <- rv$consensus; id1 <- rv$debate_id
    session$setInputs(run_replicates = 1)
    expect_true(isTRUE(repl$active))
    # the overall progress: a bar on the page and one in the corner, following the turns
    expect_false(is.null(rep_env$prog))
    p0 <- rep_fraction(); expect_true(p0$overall >= 0 && p0$overall < 0.5); expect_equal(p0$label, "repeat 1 of 2 -- starting"); expect_false(isTRUE(rv$running))   # the bar shows before the first turn starts
    pg <- paste(as.character(output$rep_progress$html))
    expect_match(pg, "progress-bar", fixed = TRUE); expect_match(pg, "repeat 1 of 2", fixed = TRUE)
    pump_until(session, function() length(rv$history) >= 4 || identical(repl$stage, "synthesising") || length(repl$runs) > 1)
    expect_gt(rep_fraction()$overall, p0$overall)                                   # it moves with the turns
    pump_until(session, function() !isTRUE(repl$active))
    expect_false(isTRUE(repl$active))
    expect_null(rep_env$prog); expect_equal(repl$stage, "")                     # the corner bar is closed at the end
    r <- rv$replicates
    expect_length(r$runs, 3)
    expect_equal(vapply(r$runs, `[[`, "", "label"), c("Run 1 (original)", "Run 2", "Run 3"))
    expect_equal(vapply(r$runs, `[[`, "", "verdict"), c("yes_with_conditions", "partial", "yes_with_conditions"))
    expect_false(r$agreement$verdict_stable); expect_equal(r$agreement$method, "model")
    expect_equal(vapply(r$agreement$themes_all, `[[`, "", "label"), c("Pass a state law", "Ring-fence revenue"))
    expect_equal(r$agreement$dissent_runs, 1L)
    expect_equal(r$settings$mode, "Panel Discussion"); expect_equal(r$settings$rounds, 2)
    # the original run, and the work done on it, are back
    expect_identical(rv$history, h1); expect_identical(rv$consensus, con1); expect_equal(rv$debate_id, id1)
    expect_equal(rv$decisions[[1]]$id, "D1"); expect_equal(rv$hyp$marker, "hypotheses of run 1")
    # each repeat ran the full debate (2 rounds x 2 seats) and its calls stay on the meter, under their own ids
    expect_equal(st$turns, 12L); expect_equal(st$k, 3L)
    ids <- unique(vapply(rv$usage_log, function(u) as.character(u$debate_id %||% ""), ""))
    expect_true(id1 %in% ids); expect_true(length(setdiff(ids, c(id1, ""))) >= 2)
    expect_true(any(vapply(rv$usage_log, function(u) identical(u$call_type, "replicate comparison"), NA)))
    # shown, saved with the debate, and in the report
    expect_match(paste(as.character(output$rep_view$html)), "Replicates: what the runs agree on", fixed = TRUE)
    expect_false(is.null(session_state()$replicates))
    expect_match(consensus_to_text(rv$consensus, replicates = rv$replicates), "In every run (3 of 3)", fixed = TRUE)
    # a new manual run of the debate clears them
    session$setInputs(run_discussion = 2); pump_until(session, function() !isTRUE(rv$running))
    expect_null(rv$replicates)
  })
})

test_that("replicates: stopping keeps the original run and discards an unfinished repeat (testServer)", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  assign("ollama_unload_all", function(...) character(0), envir = e)
  rep_stubs(e, list("yes", "no", "no"))
  shiny::testServer(e$server, {
    rep_setup(session, rv, e)
    session$setInputs(run_discussion = 1); pump_until(session, function() !isTRUE(rv$running))
    session$setInputs(run_consensus = 1); session$flushReact()
    h1 <- rv$history; id1 <- rv$debate_id
    session$setInputs(run_replicates = 1); pump_until(session, function() isTRUE(rv$running)); expect_true(isTRUE(rv$running))
    session$setInputs(stop_replicates = 1)                      # stops after the current turn
    pump_until(session, function() !isTRUE(repl$active))
    expect_false(isTRUE(repl$active)); expect_null(rv$replicates)
    expect_identical(rv$history, h1); expect_equal(rv$debate_id, id1)
    expect_true(any(vapply(rv$usage_log, function(u) !identical(u$debate_id, id1), NA)))   # the stopped repeat's calls still count
  })
})

test_that("replicates: refused without a consensus, while running, and the manual Run waits for them (testServer)", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  assign("ollama_unload_all", function(...) character(0), envir = e)
  rep_stubs(e, list("yes"))
  shiny::testServer(e$server, {
    rep_setup(session, rv, e)
    session$setInputs(run_replicates = 1); session$flushReact()
    expect_false(isTRUE(repl$active))                                                  # no debate yet
    session$setInputs(run_discussion = 1); pump_until(session, function() !isTRUE(rv$running))
    session$setInputs(run_replicates = 2); session$flushReact()
    expect_false(isTRUE(repl$active))                                                  # no consensus yet
    session$setInputs(run_consensus = 1); session$flushReact()
    session$setInputs(rep_n = 99, run_replicates = 3)
    expect_true(isTRUE(repl$active)); expect_equal(repl$target, REP_MAX_EXTRA + 1L)   # capped at four extra runs
    n_before <- st_n <- length(rv$history)
    session$setInputs(run_discussion = 2); session$flushReact()                       # ignored while replicates run
    session$setInputs(stop_replicates = 1); pump_until(session, function() !isTRUE(repl$active))
    expect_false(isTRUE(repl$active))
  })
})

test_that("replicates: refused when the topic or the rounds no longer match the debate; saved and reloaded with it (testServer)", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  assign("ollama_unload_all", function(...) character(0), envir = e)
  rep_stubs(e, list("yes", "yes"))
  shiny::testServer(e$server, {
    rep_setup(session, rv, e)
    session$setInputs(run_discussion = 1); pump_until(session, function() !isTRUE(rv$running))
    session$setInputs(run_consensus = 1); session$flushReact()
    session$setInputs(topic = "A different question?", run_replicates = 1); session$flushReact()
    expect_false(isTRUE(repl$active))                                                  # the topic box changed
    session$setInputs(topic = "Should cities charge for congestion?", n_rounds = 5, run_replicates = 2); session$flushReact()
    expect_false(isTRUE(repl$active))                                                  # the rounds changed
    session$setInputs(n_rounds = 2, rep_n = 1, run_replicates = 3)
    expect_true(isTRUE(repl$active)); pump_until(session, function() !isTRUE(repl$active))
    expect_length(rv$replicates$runs, 2)
    expect_match(rv$replicates$agreement$verdict_top, "yes")
    # saved with the debate and restored on load
    e$save_session(session_state(), "RepTestSaved")
    rv$replicates <- NULL; sessions_refresh(sessions_refresh() + 1); session$flushReact()
    m <- sessions_meta(); i <- which(grepl("RepTestSaved", m$file))
    expect_length(i, 1)
    session$setInputs(sessions_table_rows_selected = i); session$flushReact()
    expect_length(rv$replicates$runs, 2)
    expect_equal(rv$replicates$runs[[2]]$label, "Run 2")
  })
})

test_that("the next repeat can be started from a later::later callback, where there is no reactive context", {
  # The user's crash (31 Dec 2026): "Can't access reactive value 'running' outside of reactive
  # consumer", which stopped the app. testServer runs callbacks inside a reactive context, so the
  # launcher is captured here and called afterwards, from plain code -- as the callback does.
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  rep_stubs(e, list("yes"))
  grab <- new.env()
  shiny::testServer(e$server, {
    rep_setup(session, rv, e)
    start_run <- function(source) invisible(NULL)                # a run that does not start: the launcher then finishes
    repl$active <- TRUE; repl$target <- 2L; repl$runs <- list(list(label = "Run 1 (original)")); repl$cancel <- FALSE
    grab$launch <- rep_launch_next; grab$repl <- repl
  })
  msg <- tryCatch({ grab$launch(); "" }, error = function(err) conditionMessage(err))
  expect_false(grepl("outside of reactive consumer", msg, fixed = TRUE), info = msg)
  expect_false(isTRUE(shiny::isolate(grab$repl$active)))           # it reached the end and stood down
})
