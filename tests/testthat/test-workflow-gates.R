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
    expect_false(any(grepl("cannot start", as.character(output$run_gate$html), fixed = TRUE)))   # nothing until Run is clicked
    session$setInputs(run_discussion = 1)
    expect_match(paste(as.character(output$run_gate$html)), "The deliberation cannot start yet", fixed = TRUE)   # then, large
    expect_match(paste(as.character(output$run_gate$html)), "Step 1 -- run the Planner", fixed = TRUE)
    expect_match(paste(as.character(output$run_gate$html)), "gate-big", fixed = TRUE)
    expect_false(rv$running); expect_length(rv$history, 0); expect_equal(log$turns, 0L)
    expect_true(any(grepl("before the steps it needs: Step 1 -- run the Planner", msgs(rv), fixed = TRUE)))
    # the Planner has run, the participants are not built: still no
    rv$plan <- list(dimensions = list(), experts = list(list(role = "Health Economist"))); session$flushReact()
    expect_match(paste(as.character(output$run_gate2$html)), "Step 2 -- build the participants", fixed = TRUE)
    expect_no_match(paste(as.character(output$run_gate2$html)), "Step 1", fixed = TRUE)
    session$setInputs(run_discussion2 = 1)
    expect_equal(log$turns, 0L)
    # built from the plan: ready, and the box is gone
    session$setInputs(apply_plan_agents = 1)
    expect_true(rv$roster_ready)
    expect_false(any(grepl("cannot start", as.character(output$run_gate$html), fixed = TRUE)))
    # ... and after its 30 seconds it is gone too
    rv$roster_ready <- FALSE; session$setInputs(run_discussion = 3)
    expect_match(paste(as.character(output$run_gate$html)), "cannot start", fixed = TRUE)
    rv$gate_flash_until <- Sys.time() - 1; session$flushReact()
    expect_false(any(grepl("cannot start", as.character(output$run_gate$html), fixed = TRUE)))
  })
})

test_that("a new plan needs its participants built again; composing them by hand counts", {
  e <- load_app_env(); gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    rv$plan <- list(dimensions = list()); rv$agents <- three(); rv$roster_ready <- TRUE
    src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
    expect_match(src, "rv$roster_stale <- isTRUE(rv$roster_ready) && length(rv$agents) > 0", fixed = TRUE)   # after Run Planner: remembered ...
    expect_match(src, "      rv$roster_ready <- FALSE\n    }", fixed = TRUE)                                         # ... then un-readied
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

# ---- the same gates elsewhere ------------------------------------------------------------------------
test_that("every step clicked before its prerequisite says so, large and aloud, and does nothing else", {
  e <- load_app_env(); log <- gate_stubs(e)
  said <- character(0)
  assign("speak_loudly", function(text, ...) { said <<- c(said, text); invisible(TRUE) }, envir = e)
  withr::defer(rm("speak_loudly", envir = e))
  shiny::testServer(e$server, {
    setup_inputs(session)
    blocked <- function(click, pattern) {
      n <- length(rv$run_log); do.call(session$setInputs, click)
      new <- vapply(utils::tail(rv$run_log, length(rv$run_log) - n), `[[`, "", "msg")
      expect_true(any(grepl(paste0("^Not done -- ", pattern), new)), info = names(click))
    }
    session$setInputs(topic = "")
    blocked(list(run_planner = 1), "The Planner needs a topic first")
    expect_null(rv$plan)
    blocked(list(apply_plan_agents = 1), "Run the Planner first")
    blocked(list(cae_run = 1), "There is no debate to adjudicate yet")
    blocked(list(rca_find = 1), "There is nothing to read yet")   # no debate, material or Problem definition (standalone Root Cause, 1 Jan 2027)
    blocked(list(gen_export = 1), "There is no debate to format yet")
    blocked(list(copy_debate = 1), "There is no debate to copy yet")
    blocked(list(copy_consensus = 1), "There is no consensus to copy yet")
    blocked(list(btn_save_reports = 1), "There is nothing to save yet")
    blocked(list(tf_extract = 1), "Upload a document first")
    blocked(list(tf_report_save = 1), "Extract the debatable issues first")
    blocked(list(wb_report_save = 1), "There is no workbench run to report on yet")
    blocked(list(inv_combine = 1), "Generate the ideas first")
    expect_true(any(grepl("The Planner needs a topic first", said, fixed = TRUE)))    # read aloud
    expect_true(any(grepl("There is no debate to adjudicate yet", said, fixed = TRUE)))
    expect_equal(log$turns, 0L); expect_equal(log$cons, 0L)
    # a running deliberation blocks planning and changing its participants
    session$setInputs(topic = "Water"); rv$running <- TRUE
    blocked(list(run_planner = 2), "A deliberation is running")
    rv$plan <- list(dimensions = list())
    blocked(list(apply_plan_agents = 2), "A deliberation is running")
    rv$running <- FALSE
  })
})

test_that("the Export tab says there is nothing to export; downloads stay off until their content exists", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Water"); session$flushReact()
    expect_match(paste(as.character(output$export_gate_box$html)), "Nothing to export yet", fixed = TRUE)
    rv$history <- list(list(round = 1, agent = "A", text = "x")); session$flushReact()
    expect_false(any(grepl("Nothing to export", as.character(output$export_gate_box$html), fixed = TRUE)))
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  for (s in c('off(c("dl_debate_pdf", "dl_txt", "dl_md", "dl_json", "dl_csv"), debate_ok)', 'off("dl_consensus_pdf", !is.null(rv$consensus))',
              'off("dl_plan_pdf", !is.null(rv$plan))', 'off(c("dl_graphml", "dl_kg_csv"), NROW(rv$kg$nodes) > 0)',
              'off(c("inv_pdf", "inv_md", "inv_csv")', 'off("tf_report_dl"', 'off("wb_report_dl"', 'uiOutput("export_gate_box")'))
    expect_match(src, s, fixed = TRUE)
  expect_false(grepl('showNotification("Wait for the deliberation to finish."', src, fixed = TRUE))   # all now the large message
})

test_that("participants built before the Planner ran again: the gate says why, and they can be kept (the user's report, 2026-12-27)", {
  e <- load_app_env(); log <- gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    rv$plan <- list(dimensions = list(list(name = "Cost", importance = 0.8, why = "")), experts = list())
    rv$agents <- three(); rv$roster_ready <- FALSE; rv$roster_stale <- TRUE   # as after a second Planner run
    session$flushReact()
    session$setInputs(run_discussion = 1)
    h <- paste(as.character(output$run_gate$html))
    expect_match(h, "the Planner ran again after these 3 participants were built", fixed = TRUE)
    expect_match(h, "Keep these 3 participants", fixed = TRUE)
    expect_false(rv$running); expect_equal(log$turns, 0L)
    session$setInputs(keep_roster = 1)
    expect_true(rv$roster_ready)
    expect_true(any(grepl("Kept the 3 participants built before the Planner ran again", msgs(rv), fixed = TRUE)))
    session$setInputs(run_discussion = 2)
    for (i in 1:30) { later::run_now(0.05); session$flushReact() }
    expect_true(log$turns > 0)                                              # the deliberation runs
  })
  st <- project_status(list(topic = "t", plan = list(dimensions = list()), agents = three(), roster_ready = FALSE, roster_stale = TRUE))
  expect_match(st$detail[st$key == "panel"], "the Planner ran again after they were built", fixed = TRUE)
})

# ---- a closed tab stops its work (memory review, 2026-12-28) ------------------------------
test_that("a tab closed during a deliberation stops it at the next turn: no more turns, no moderator", {
  e <- load_app_env(); log <- gate_stubs(e)
  shiny::testServer(e$server, {
    setup_inputs(session)
    rv$agents <- three(); delib_ready(rv)
    session$setInputs(run_discussion = 1)
    expect_true(rv$running); n_before <- log$turns
    expect_lt(n_before, 3)
    session$close()                                                         # the tab is closed (or reloaded)
    for (k in 1:10) { later::run_now(); session$flushReact() }
    expect_equal(log$turns, n_before)                                       # no further paid calls
    expect_equal(log$mods, 0L)
    expect_false(isTRUE(rv$running))
  })
})

test_that("a tab closed while a background job runs cancels the job and removes its folder", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    killed <- FALSE; d <- tempfile("job"); dir.create(d)
    proc <- list(is_alive = function() TRUE, kill = function() killed <<- TRUE)
    jobs$list <- list(rca = list(proc = proc, dir = d, label = "Root cause analysis"))
    session$close()
    expect_true(killed); expect_false(dir.exists(d))
  })
})
