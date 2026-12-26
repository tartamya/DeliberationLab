# The step order (the user's rule, 2026-12-26): the deliberation starts only
# after the Planner and the Participants steps; Stop ends it after the turn in
# progress; the consensus is available only once a deliberation exists and is
# not running. app.R: delib_gate, consensus_gate, run_seat. No network.

gate_stubs <- function(e, env = parent.frame()) {
  real <- lapply(c("run_turn", "moderator_call", "llm_json"), get, envir = e); names(real) <- c("run_turn", "moderator_call", "llm_json")
  withr::defer(for (n in names(real)) assign(n, real[[n]], envir = e), envir = env)
  log <- new.env(); log$turns <- 0L; log$mods <- 0L; log$cons <- 0L
  assign("run_turn", function(cfg, agent, phase_instruction, topic, history, kg, mode_name, objective_fragment, dimensions_txt, round_number, ...) {
    log$turns <- log$turns + 1L
    list(ok = TRUE, agent = agent$name, round = round_number, provider = agent$provider, model = "m",
         text = paste(agent$name, "turn", log$turns, "Confidence: 60%"), confidence = 60, usage = list(prompt_tokens = 10, completion_tokens = 5)) }, envir = e)
  assign("moderator_call", function(...) { log$mods <- log$mods + 1L
    list(ok = TRUE, data = list(nodes = list(), edges = list()), usage = list()) }, envir = e)
  assign("llm_json", function(cfg, provider_id, messages, ...) { log$cons <- log$cons + 1L
    list(ok = TRUE, provider = provider_id, usage = list(), quality = list(complete = TRUE),
         parsed = list(consensus = "c", minority_report = "m", recommendations = list("r"), final_output = "f", resolution_type = "resolved")) }, envir = e)
  log
}
setup_inputs <- function(session) session$setInputs(topic = "Water metering", n_rounds = 2, active_providers = c("deepseek", "mistral", "glm"),
                                                    meta_provider = "mistral", max_tokens = 1000, temperature = 0.5, reasoning_effort_idx = 2,
                                                    mode = "Panel Discussion", moderator = "Neutral", objective = "Truth Seeking", language = "",
                                                    problem_details = "", apply_rules_consensus = FALSE, critical_rules = "", use_cache = FALSE)
three <- function() lapply(c("deepseek", "mistral", "glm"), function(p) list(name = paste0("A-", p), provider = p, role = "Analyst", id = p))
msgs <- function(rv) vapply(rv$run_log, `[[`, "", "msg")

test_that("no deliberation before the Planner and the Participants steps; the banner says what is missing", {
  e <- load_app_env(); log <- gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    expect_false(isTRUE(rv$roster_ready))                                   # the starter roster does not count
    expect_match(paste(as.character(output$run_gate$html)), "The deliberation cannot start yet", fixed = TRUE)
    expect_match(paste(as.character(output$run_gate$html)), "Step 1 -- run the Planner", fixed = TRUE)
    session$setInputs(run_discussion = 1)
    expect_false(rv$running); expect_length(rv$history, 0); expect_equal(log$turns, 0L)
    expect_true(any(grepl("before the steps it needs: Step 1 -- run the Planner", msgs(rv), fixed = TRUE)))
    # the Planner has run, the participants are not built: still no
    rv$plan <- list(dimensions = list(), experts = list(list(role = "Health Economist"))); session$flushReact()
    expect_match(paste(as.character(output$run_gate2$html)), "Step 2 -- build the participants", fixed = TRUE)
    expect_no_match(paste(as.character(output$run_gate2$html)), "Step 1", fixed = TRUE)
    session$setInputs(run_discussion2 = 1)
    expect_equal(log$turns, 0L)
    # built from the plan: ready
    session$setInputs(apply_plan_agents = 1)
    expect_true(rv$roster_ready)
    expect_match(paste(as.character(output$run_gate$html)), "Ready: plan and", fixed = TRUE)
  })
})

test_that("a new plan needs its participants built again; composing them by hand counts", {
  e <- load_app_env(); gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    rv$plan <- list(dimensions = list()); rv$agents <- three(); rv$roster_ready <- TRUE
    src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
    expect_match(src, "if (!is.null(rv$plan)) rv$roster_ready <- FALSE", fixed = TRUE)   # after Run Planner
    expect_gte(lengths(regmatches(src, gregexpr("rv$roster_ready <- TRUE", src, fixed = TRUE))), 3)  # shuffle, seat from library, add agent
    expect_match(src, "rv$roster_ready <- !is.null(rv$plan) && length(rv$agents) > 0", fixed = TRUE)  # a loaded debate had both steps
  })
})

test_that("Stop ends the deliberation after the turn in progress -- part-way through a round", {
  e <- load_app_env(); log <- gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    rv$agents <- three(); delib_ready(rv)
    session$setInputs(stop_discussion = 1)                                   # nothing running: nothing to stop
    expect_true(any(grepl("^No deliberation", msgs(rv))) || !isTRUE(rv$stop_requested))
    session$setInputs(run_discussion = 1)
    expect_true(rv$running); n_before <- length(rv$history)
    expect_lt(n_before, 3)                                                   # turns run one step at a time
    session$setInputs(stop_discussion2 = 1)                                  # the Live Debate tab's Stop
    for (k in 1:5) { later::run_now(); session$flushReact() }
    expect_false(rv$running)
    expect_lt(length(rv$history), 3); expect_equal(log$mods, 0L)             # stopped before the round's end: no moderator
    expect_true(any(grepl("^Deliberation stopped by you during round 1, after [12] of 3 turns.$", msgs(rv))))
    expect_true(any(grepl("^Stop clicked: the deliberation stops after the current turn", msgs(rv))))
  })
})

test_that("a deliberation that runs to the end still works turn by turn", {
  e <- load_app_env(); log <- gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    rv$agents <- three(); delib_ready(rv)
    session$setInputs(run_discussion = 1)
    for (k in 1:20) { if (!isTRUE(rv$running)) break; later::run_now(); session$flushReact() }
    expect_false(rv$running); expect_length(rv$history, 6); expect_equal(log$mods, 2L)
    expect_equal(vapply(rv$history, function(h) as.integer(h$round), 0L), c(1L, 1L, 1L, 2L, 2L, 2L))
    expect_true(any(grepl("^Deliberation finished at round 2", msgs(rv))))
  })
})

test_that("the consensus is available only after a deliberation, and not while one runs", {
  e <- load_app_env(); log <- gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    expect_match(paste(as.character(output$consensus_gate_box$html)), "No deliberation has run yet", fixed = TRUE)
    session$setInputs(run_consensus = 1)
    expect_equal(log$cons, 0L); expect_null(rv$consensus)
    expect_true(any(grepl("^Generate Consensus clicked: No deliberation has run yet", msgs(rv))))
    rv$history <- list(list(round = 1, agent = "A", text = "Meter in stages."))
    rv$running <- TRUE; session$flushReact()
    expect_match(paste(as.character(output$consensus_gate_box$html)), "still running", fixed = TRUE)
    session$setInputs(run_consensus = 2)
    expect_equal(log$cons, 0L)
    rv$running <- FALSE; session$flushReact()
    expect_false(any(grepl("not available", as.character(output$consensus_gate_box$html), fixed = TRUE)))   # nothing shown
    session$setInputs(run_consensus = 3)
    expect_equal(log$cons, 1L); expect_equal(rv$consensus$consensus, "c")
  })
})

test_that("the interface: banners above both Run buttons, a Stop under each, button states sent from the server", {
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  for (s in c('uiOutput("run_gate")', 'uiOutput("run_gate2")', 'actionButton("stop_discussion2", "Stop deliberation"',
              'uiOutput("consensus_gate_box")', "Shiny.addCustomMessageHandler('set_disabled'",
              'ids = list("run_consensus"), disabled = !isTRUE(consensus_gate()$ok)'))
    expect_match(src, s, fixed = TRUE)
  css <- paste(readLines(file.path(APP, "www", "custom.css"), warn = FALSE), collapse = "\n")
  expect_match(css, ".gate-box.gate-big { font-size: 1.35rem;", fixed = TRUE)
})
