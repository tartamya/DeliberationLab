# Workbench (R/workbench.R): a saved map run bottom-up, verdicts propagated.
# Fully offline: run_turn, moderator_call, consensus_engine and llm_json are
# stubbed; maps and runs live in temp folders.

WDOC <- "Groundwater depletion is accelerating. Free farm power encourages over-extraction."
w_iss <- normalize_issues(list(issues = lapply(1:2, function(i) list(rank = i, title = paste("T", i),
  proposition = paste0("Should policy ", i, " be adopted?"), importance = 90 - i, why_it_matters = paste("w", i),
  `for` = "f", against = "a"))), WDOC, n = 2)
w_pre <- function(q, k, inf) list(question = q, kind = k, why = "because", quote = "", informs = inf)
WMAP <- normalize_map(list(
  issue_kinds = list(list(issue = 1, kind = "causal"), list(issue = 2, kind = "value")),
  prerequisites = list(w_pre("How much is extraction driven by free power?", "factual", list(1)),
                       w_pre("Who bears the cost?", "value", list(2))),
  dependencies = list(list(before = 2, after = 1))), w_iss, WDOC, CFG)
WMAP$issues <- normalize_structures(list(structures = list(
  list(issue = 1, panel = "free", mode = "Delphi", moderator = "Statistician", rounds = 2, lenses = list("hydrology", "energy economics", "agronomy")),
  list(issue = 2, panel = "five_role", mode = "Adversarial Scrutiny", rounds = 2, lenses = list("welfare data", "economics", "public finance", "ethics")))),
  WMAP$issues, CFG)

# Install stubs for the four LLM-facing calls; return a log of what they saw.
wb_stubs <- function(env = globalenv(), verdict = "settled", stop_after = Inf, run_dir = NULL, fail_node = NULL) {
  names <- c("run_turn", "moderator_call", "consensus_engine", "llm_json")
  real <- lapply(names, get, envir = env); names(real) <- names
  withr::defer(for (n in names) assign(n, real[[n]], envir = env), envir = parent.frame())
  log <- new.env(); log$turns <- list(); log$mods <- list(); log$cons <- list(); log$llm <- list()
  assign("run_turn", function(cfg, agent, phase_instruction, topic, history, kg, mode_name, objective_fragment,
                              dimensions_txt, round_number, api_key, max_tokens, temperature, reasoning_effort,
                              ..., history_override_txt = NULL, problem_details = NULL) {
    if (!is.null(fail_node) && grepl(fail_node, topic, fixed = TRUE)) stop("simulated failure")
    log$turns[[length(log$turns) + 1]] <- list(topic = topic, agent = agent$name, round = round_number,
      n_hist = length(history), digest = !is.null(history_override_txt), provider = agent$provider,
      model = agent$model, key = api_key, pd = problem_details)
    list(ok = TRUE, agent = agent$name, round = round_number, provider = agent$provider, model = agent$model %||% "m",
         text = paste(agent$name, "argues about", topic), confidence = 70,
         usage = list(prompt_tokens = 100, completion_tokens = 50))
  }, envir = env)
  assign("moderator_call", function(cfg, topic, round_texts, round_number, provider_id, api_key, mode_name,
                                    moderator_name = "Neutral", use_cache = FALSE, fallbacks = list(), model = NULL, objective = NULL) {
    log$mods[[length(log$mods) + 1]] <- list(topic = topic, round = round_number, moderator = moderator_name, model = model, objective = objective)
    list(ok = TRUE, data = list(nodes = list(list(id = paste0("c", round_number), type = "Claim", label = paste("claim", round_number))),
                                edges = list()), usage = list(prompt_tokens = 10, completion_tokens = 5))
  }, envir = env)
  assign("consensus_engine", function(cfg, topic, full_history_txt, provider_id, api_key, ..., problem_details = NULL, model = NULL, objective = NULL) {
    log$cons[[length(log$cons) + 1]] <- list(topic = topic, pd = problem_details, model = model, objective = objective)
    if (length(log$cons) >= stop_after && !is.null(run_dir)) writeLines("stop", file.path(run_dir(), "STOP"))
    list(ok = TRUE, data = list(consensus = paste("Consensus on", topic), minority_report = "", final_output = ""),
         usage = list(prompt_tokens = 20, completion_tokens = 10))
  }, envir = env)
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    sys <- messages[[1]]$content
    kind <- if (grepl("classify where it landed", sys, fixed = TRUE)) "verdict" else "summary"
    log$llm[[length(log$llm) + 1]] <- list(kind = kind, user = messages[[2]]$content)
    parsed <- if (kind == "verdict") {
      q <- sub("\n.*", "", sub("^QUESTION: ", "", messages[[2]]$content))
      list(status = verdict, conclusion = paste("Finding for:", q), confidence = 72, dissent = "")
    } else list(overview = "The decision rests on extraction data.", hinges = list("S1"), next_steps = list("measure"))
    list(ok = TRUE, parsed = parsed, usage = list(prompt_tokens = 5, completion_tokens = 5), model = "mm", provider = provider_id)
  }, envir = env)
  log
}

# ---- nodes, context, panel ---------------------------------------------------------

test_that("nodes come out in resolution order with their structures", {
  n <- workbench_nodes(WMAP, CFG)
  expect_equal(vapply(n, function(x) x$id, ""), WMAP$order)
  s1 <- Filter(function(x) x$id == "S1", n)[[1]]
  expect_equal(c(s1$mode, as.character(s1$rounds)), c("Scientific Conference", "2"))   # by kind
  i1 <- Filter(function(x) x$id == "I1", n)[[1]]
  expect_equal(c(i1$mode, i1$moderator), c("Delphi", "Statistician"))
  m2 <- WMAP; m2$issues$mode <- ""                                                       # no structure -> app default
  expect_equal(Filter(function(x) x$id == "I1", workbench_nodes(m2, CFG))[[1]]$mode, "Adversarial Scrutiny")
})

test_that("a node's context carries the verdicts it depends on, open ones flagged as open", {
  expect_setequal(node_inputs(WMAP, "I1"), c("S1", "I2"))
  expect_length(node_inputs(WMAP, "S1"), 0)
  i1 <- Filter(function(x) x$id == "I1", workbench_nodes(WMAP, CFG))[[1]]
  res <- list(S1 = list(status = "settled", conclusion = "About 40% of extraction.", confidence = 80, dissent = ""),
              I2 = list(status = "contested", conclusion = "Split on fairness.", confidence = 50, dissent = "Smallholders lose most."))
  ctx <- node_context(i1, WMAP, res)
  expect_match(ctx, "[S1, SETTLED, confidence 80%]", fixed = TRUE)
  expect_match(ctx, "Finding: About 40% of extraction.", fixed = TRUE)
  expect_match(ctx, "[I2, CONTESTED, confidence 50%]", fixed = TRUE)
  expect_match(ctx, "Unrefuted objection: Smallholders lose most.", fixed = TRUE)
  expect_match(ctx, "argue conditionally", fixed = TRUE)
  expect_match(node_context(i1, WMAP, list()), "[S1, not yet answered]", fixed = TRUE)
  s1 <- Filter(function(x) x$id == "S1", workbench_nodes(WMAP, CFG))[[1]]
  expect_match(node_context(s1, WMAP, list()), "will be used by: I1 (Should policy 1 be adopted?)", fixed = TRUE)
})

test_that("panels: five-role seats with constraints, retrieval on Perplexity, providers dealt round-robin", {
  n <- workbench_nodes(WMAP, CFG); i2 <- Filter(function(x) x$id == "I2", n)[[1]]
  p <- wb_build_panel(CFG, i2, c("deepseek", "perplexity", "mistral"), models = list(mistral = "mistral-small-latest"))
  expect_equal(vapply(p, function(a) a$name, ""), c("Source Auditor", "Proposer", "Challenger", "Steelman"))
  expect_equal(p[[1]]$provider, "perplexity")                                       # the auditor retrieves
  expect_equal(vapply(p[2:4], function(a) a$provider, ""), c("deepseek", "mistral", "deepseek"))
  expect_true(all(vapply(p, function(a) nzchar(a$constraints), logical(1))))        # armed, not bare
  expect_equal(p[[2]]$expertise, "economics")
  expect_equal(p[[3]]$model, "mistral-small-latest")
  i1 <- Filter(function(x) x$id == "I1", n)[[1]]
  f <- wb_build_panel(CFG, i1, c("deepseek", "grok"))
  expect_equal(length(f), 3); expect_equal(f[[1]]$expertise, "hydrology")
  expect_equal(vapply(f, function(a) a$provider, ""), c("deepseek", "grok", "deepseek"))
  s1 <- Filter(function(x) x$id == "S1", n)[[1]]
  expect_equal(wb_build_panel(CFG, s1, c("perplexity", "deepseek"))[[1]]$provider, "perplexity")  # factual -> retrieve
  expect_error(wb_build_panel(CFG, s1, character(0)), "no debater providers")
})

# ---- one node's debate ---------------------------------------------------------------

test_that("a node's debate mirrors the app's run loop", {
  log <- wb_stubs()
  n <- workbench_nodes(WMAP, CFG)
  i1 <- Filter(function(x) x$id == "I1", n)[[1]]                       # Delphi: blind first round
  agents <- wb_build_panel(CFG, i1, c("deepseek", "grok"))
  d <- run_node_debate(CFG, i1, agents, "PD-TEXT", list(deepseek = "k1", grok = "k2"),
                       list(provider = "deepseek", key = "km", model = "deepseek-chat"), list(max_tokens = 4096L))
  expect_true(d$ok); expect_equal(d$turns, 6)                          # 3 agents x 2 rounds
  r1 <- Filter(function(t) t$round == 1, log$turns)
  expect_true(all(vapply(r1, function(t) t$n_hist, 0) == 0))           # blind: no same-round peers
  r2 <- Filter(function(t) t$round == 2, log$turns)
  expect_equal(r2[[1]]$n_hist, 3)
  expect_equal(unique(vapply(log$turns, function(t) t$pd, "")), "PD-TEXT")
  expect_equal(log$turns[[1]]$key, "k1"); expect_equal(log$turns[[2]]$key, "k2")
  expect_length(log$mods, 2); expect_equal(log$mods[[1]]$moderator, "Statistician")
  expect_equal(log$mods[[1]]$model, "deepseek-chat")
  with_mod <- vapply(d$history, function(h) !is.null(h$moderator), logical(1))
  expect_equal(which(with_mod), c(3L, 6L))                              # last turn of each round only
  expect_equal(log$cons[[1]]$pd, "PD-TEXT")
  expect_true(nzchar(i1$objective %||% ""))                             # the node's objective reaches the moderator and the consensus
  expect_equal(log$mods[[1]]$objective, i1$objective); expect_equal(log$cons[[1]]$objective, i1$objective)

  log2 <- wb_stubs()
  i2 <- Filter(function(x) x$id == "I2", n)[[1]]                        # five-role: auditor's digest window
  a2 <- wb_build_panel(CFG, i2, c("deepseek"))
  run_node_debate(CFG, i2, a2, "", list(deepseek = "k"), list(provider = "deepseek", key = "k"), list())
  aud <- Filter(function(t) t$agent == "Source Auditor", log2$turns)
  expect_equal(vapply(aud, function(t) t$digest, logical(1)), c(FALSE, TRUE))   # round 2 sees the digest

  sf <- tempfile(); writeLines("stop", sf)
  log3 <- wb_stubs()
  s <- run_node_debate(CFG, i2, a2, "", list(), list(provider = "deepseek", key = ""), list(), stop_file = sf)
  expect_true(s$aborted); expect_length(log3$turns, 0)
})

test_that("verdicts are strict: unreadable -> contested, no synthesis -> unknown without a call", {
  log <- wb_stubs(verdict = "SETTLED!")
  n1 <- workbench_nodes(WMAP, CFG)[[1]]
  v <- node_verdict(CFG, n1, list(consensus = "c"), TRUE, list(provider = "deepseek", key = "k"))
  expect_equal(v$status, "settled"); expect_equal(v$confidence, 72)
  wb_stubs(verdict = "probably fine")
  expect_equal(node_verdict(CFG, n1, list(consensus = "c"), TRUE, list(provider = "deepseek", key = "k"))$status, "contested")
  log2 <- wb_stubs()
  u <- node_verdict(CFG, n1, NULL, FALSE, list(provider = "deepseek", key = "k"))
  expect_equal(u$status, "unknown"); expect_length(log2$llm, 0)
})

# ---- the whole run ------------------------------------------------------------------------

new_wb_run <- function(settings = list()) {
  root <- tempfile("wb_"); dir.create(root)
  mp <- save_issue_map(WMAP, list(doc_name = "gw.pdf"), file.path(root, "maps"))
  base <- list(providers = c("deepseek", "grok"), models = list(), meta_provider = "deepseek", meta_model = "",
               include_prereqs = TRUE, apply_rules = TRUE, max_tokens = 4096L, temperature = 0.6,
               reasoning_effort = "low", language = "")
  wb_new_run(mp, utils::modifyList(base, settings), file.path(root, "workbench"))
}
KEYS <- list(deepseek = "k1", grok = "k2")

test_that("a run settles every node in order and feeds verdicts upward", {
  dir <- new_wb_run()
  log <- wb_stubs()
  st <- run_workbench(dir, CFG, KEYS)
  expect_equal(st$run_status, "done")
  expect_equal(vapply(log$cons, function(x) x$topic, ""),
               vapply(workbench_nodes(WMAP, CFG), function(x) x$question, ""))          # resolution order
  i1_pd <- Filter(function(x) x$topic == "Should policy 1 be adopted?", log$cons)[[1]]$pd
  expect_match(i1_pd, "Finding for: How much is extraction driven by free power?", fixed = TRUE)
  expect_match(i1_pd, "[I2, SETTLED", fixed = TRUE)
  back <- wb_load_state(dir)
  expect_setequal(names(back$results), WMAP$order)
  expect_true(all(vapply(back$results, function(r) r$status, "") == "settled"))
  expect_gt(back$results$I1$cost, 0)
  expect_equal(back$summary$overview, "The decision rests on extraction data.")
  expect_true(file.exists(file.path(dir, "nodes", "I1.rds")))
  n_before <- length(log$cons)
  run_workbench(dir, CFG, KEYS)                                         # everything finished: nothing reruns
  expect_equal(length(log$cons), n_before)
})

test_that("stop and resume: finished nodes are kept, the rest run on resume", {
  dir <- new_wb_run()
  log <- wb_stubs(stop_after = 2, run_dir = function() dir)
  st <- run_workbench(dir, CFG, KEYS)
  expect_equal(st$run_status, "stopped")
  done <- names(Filter(function(r) r$status %in% WB_STATUSES, wb_load_state(dir)$results))
  expect_length(done, 2)
  log2 <- wb_stubs()
  st2 <- run_workbench(dir, CFG, KEYS)                                  # resume clears the stop flag
  expect_equal(st2$run_status, "done")
  expect_length(log2$cons, length(WMAP$order) - 2)
})

test_that("a failing node is recorded, the run continues, and resume retries it", {
  dir <- new_wb_run()
  wb_stubs(fail_node = "Who bears the cost?")
  st <- run_workbench(dir, CFG, KEYS)
  r <- wb_load_state(dir)$results
  expect_equal(r$S2$status, "failed"); expect_match(r$S2$error, "simulated failure", fixed = TRUE)
  expect_equal(r$I1$status, "settled")
  log <- wb_stubs()
  run_workbench(dir, CFG, KEYS)
  expect_equal(wb_load_state(dir)$results$S2$status, "settled")
  expect_length(log$cons, 1)
})

test_that("prerequisites can be skipped; issues then run on their own", {
  dir <- new_wb_run(list(include_prereqs = FALSE))
  log <- wb_stubs()
  run_workbench(dir, CFG, KEYS)
  r <- wb_load_state(dir)$results
  expect_equal(c(r$S1$status, r$S2$status), c("skipped", "skipped"))
  expect_length(log$cons, 2)
})

test_that("the estimate and the report reflect the run", {
  e <- wb_estimate(WMAP, CFG, c("deepseek", "grok"), meta_provider = "deepseek")
  expect_equal(e$nodes, 4); expect_gt(e$high, e$low); expect_gt(e$low, 0)
  expect_equal(wb_estimate(WMAP, CFG, "deepseek", meta_provider = "deepseek", include_prereqs = FALSE)$nodes, 2)
  dir <- new_wb_run()
  wb_stubs(verdict = "contested")
  st <- run_workbench(dir, CFG, KEYS)
  status <- wb_status_of(st, WMAP)
  expect_true(all(status == "contested"))
  png <- map_to_png(WMAP, tempfile(fileext = ".png"), status = status)
  expect_false(is.null(png))
  html <- workbench_report_html(st, WMAP, png)
  expect_match(html, "Where the decision stands", fixed = TRUE)
  expect_match(html, "4 questions were debated in dependency order: 0 settled, 4 contested", fixed = TRUE)
  expect_match(html, "Built on: S1, I2", fixed = TRUE)
  expect_match(html, "data:image/png;base64,", fixed = TRUE)
  expect_match(workbench_report_text(st, WMAP), "I1 [contested]", fixed = TRUE)
  w <- map_visnetwork(WMAP, status = status)
  expect_true(all(w$x$nodes$color == WB_STATUS_COLOURS[["contested"]]))
})

test_that("the Workbench tab: pick a saved map, run, read the verdicts", {
  root <- tempfile("wbtab_"); dir.create(root)
  withr::local_envvar(DELIB_TOPIC_BANK = file.path(root, "topic_bank.json"), DELIB_WB_SYNC = "1")
  e <- load_app_env()
  mp <- save_issue_map(WMAP, list(doc_name = "gw.pdf"), map_dir(e$APP_DIR %||% APP))
  log <- wb_stubs(env = e)
  shiny::testServer(e$server, {
    session$setInputs(wb_map = mp, wb_providers = c("deepseek", "grok"), wb_meta_provider = "deepseek",
                      wb_meta_model = "deepseek-chat", wb_prereqs = TRUE, wb_rules = FALSE,
                      max_tokens = 4096, temperature = 0.6, reasoning_effort_idx = 2, language = "")
    expect_null(wb$dir)                                                 # no run for this map yet
    session$setInputs(wb_run = 1)                                       # DELIB_WB_SYNC: runs in-process
    st <- wb_state()
    expect_equal(st$run_status, "done")
    expect_equal(st$settings$meta_model, "deepseek-chat")
    expect_equal(log$mods[[1]]$model, "deepseek-chat")                 # the chosen model reaches the moderator
    expect_equal(nrow(wb_table()), 4)
    expect_true(all(wb_table()$Verdict == "settled"))
    session$setInputs(wb_nodes_rows_selected = 4)
    expect_match(as.character(output$wb_node_detail$html), "Built on", fixed = TRUE)
    expect_false(is.null(wb_report()))
  })
})

test_that("a run with no API keys at all (local models only) still launches", {
  # Regression: naming an empty key vector crashed wb_launch before the run began.
  dir <- new_wb_run()
  withr::local_envvar(DELIB_WB_SYNC = "1")
  log <- wb_stubs()
  expect_no_error(wb_launch(dir, APP, list(deepseek = "", grok = "")))
  expect_equal(wb_load_state(dir)$run_status, "done")
})

test_that("a run given the Problem tab's definition passes it to every question, and resume keeps it", {
  dir <- new_wb_run(settings = list(problem_definition = "THE OVERALL PROBLEM (agreed on the Problem tab): Clinics lose vaccines."))
  log <- wb_stubs()
  st <- run_workbench(dir, CFG, KEYS)
  expect_equal(st$run_status, "done")
  pds <- vapply(log$cons, function(x) x$pd, "")
  expect_true(all(startsWith(pds, "THE OVERALL PROBLEM (agreed on the Problem tab): Clinics lose vaccines.")))
  expect_equal(wb_load_state(dir)$settings$problem_definition, "THE OVERALL PROBLEM (agreed on the Problem tab): Clinics lose vaccines.")
  i1 <- Filter(function(x) x$id == "I1", workbench_nodes(WMAP, CFG))[[1]]
  expect_false(startsWith(node_context(i1, WMAP, list()), "THE OVERALL"))                      # none given: as before
})
