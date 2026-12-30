# Plan steps 2-4 (docs/Hypotheses_and_Options_Implementation_Plan_2026-12-28.md):
# the decision log and its review flags, the register after re-adjudication,
# the scorecard and reports, Option Evaluation (R/solution_evaluator.R) and the
# tabs joined up.

# ---- the decision log ---------------------------------------------------------------------------------
test_that("the decision log: who, when, why, the evidence's fingerprint; current, for review, deferred, rejected", {
  log <- dl_new()
  expect_equal(dl_state(log, "diagnosis", "x"), "none")
  log <- dl_add(log, "diagnosis", "accept", c("H1", "H3"), "A. Author", "", dl_fingerprint(list(1, 2)), "causes H1, H3")
  expect_equal(log[[1]]$id, "D1"); expect_equal(dl_latest(log, "diagnosis")$items, c("H1", "H3"))
  expect_equal(dl_state(log, "diagnosis", dl_fingerprint(list(1, 2))), "current")
  expect_equal(dl_state(log, "diagnosis", dl_fingerprint(list(1, 3))), "for review")              # the evidence changed
  expect_match(dl_state_line(log, "diagnosis", "other"), "FOR REVIEW", fixed = TRUE)
  log <- dl_add(log, "solution", "defer", "O2", "A. Author", "wait for the survey"); expect_equal(dl_state(log, "solution", ""), "deferred")
  log <- dl_add(log, "solution", "reject", "O2", "A. Author", "too costly"); expect_equal(dl_state(log, "solution", ""), "rejected")
  expect_error(dl_add(log, "nonsense", "accept"))
  h <- dl_html(log); expect_match(h, "Diagnosis approval", fixed = TRUE); expect_match(h, "too costly", fixed = TRUE)
  expect_match(dl_html(log, "diagnosis"), "causes H1, H3", fixed = TRUE); expect_false(grepl("too costly", dl_html(log, "diagnosis"), fixed = TRUE))
})

# ---- the register after re-adjudication; scorecard; report ----------------------------------------------------
op_cae <- function(status = "SUPPORTED", text = "Leaks lose 30% of the supply") {
  cae <- register_claim(cae_new("D1", topic = "Water?"), new_claim(text, "Engineer", 1, "EMPIRICAL", 0.9, "CRITICAL"))
  cae$claims[[1]]$resolution_status <- status; cae
}
test_that("re-adjudication: claim evidence follows the new status, by its text; a claim gone stops counting", {
  r <- hyp_new("Shortages"); r <- hyp_add(r, "Mains leakage"); r <- hyp_add(r, "Meters fail")
  r <- hyp_add_evidence(r, "Leaks lose 30% of the supply [sources: Pune report]", "claim_supported", ref = "EFF-01:CLM-000009", lineage = "Pune report")
  r <- hyp_add_evidence(r, "Tankers sell water at night", "claim_supported", ref = "CLM-000010")
  r <- hyp_set_mark(r, "E1", "H1", "C", "strong"); r <- hyp_update_statuses(r)
  r2 <- hyp_relink_claims(r, op_cae("UNRESOLVED"))
  expect_equal(r2$evidence$E1$kind, "claim_other"); expect_false(r2$evidence$E1$reliable)
  expect_equal(r2$evidence$E1$ref, "EFF-01:CLM-000001")                                            # relinked to the new id
  expect_match(r2$evidence$E2$label, "no longer in the claim register", fixed = TRUE); expect_false(r2$evidence$E2$reliable)
  expect_equal(unname(attr(r2, "relinked")), c(1L, 1L))
  r3 <- hyp_relink_claims(r, op_cae("SUPPORTED")); expect_true(r3$evidence$E1$reliable)
  # the diagnosis fingerprint changes with it
  expect_false(identical(dl_fingerprint(hyp_evidence_basis(r, "H1")), dl_fingerprint(hyp_evidence_basis(r2, "H1"))))
})

test_that("the register's scorecard and report: discrimination, checks, the decision", {
  r <- hyp_new("Shortages"); r <- hyp_add(r, "Mains leakage"); r <- hyp_add(r, "Meters fail"); r <- hyp_add(r, "A dry year", "null")
  r <- hyp_add_evidence(r, "Night flow high", "user_data"); r <- hyp_set_mark(r, "E1", "H1", "C", "strong"); r <- hyp_set_mark(r, "E1", "H0", "I", "strong")
  r <- hyp_add_check(r, "Meter the main pipe", c("H1", "H2"), "low"); r <- hyp_update_statuses(r)
  sc <- hyp_scorecard(r)
  expect_equal(sc$live, 2L); expect_equal(sc$discriminated, 1L); expect_equal(sc$checks, 1L); expect_equal(sc$checks_done, 0L)
  expect_match(sc$line, "1 of 2 live hypotheses have discriminating evidence (50%)", fixed = TRUE)
  h <- hyp_report_html(r, "<p>DECISION HERE</p>")
  for (x in c("Explaining:", "Evidence against each hypothesis", "Checks that tell them apart", "DECISION HERE", "Meter the main pipe")) expect_match(h, x, fixed = TRUE)
})

# ---- Option Evaluation: the arithmetic -----------------------------------------------------------------------
op_reg <- function() {
  r <- opt_new("Shortages")
  for (t in c("Repair leaks", "Close illegal connections", "Tiered tariff", "Do the same, worse")) r <- opt_add_option(r, t)
  for (k in list(c("Effectiveness", 40), c("Cost", 25), c("Time", 20), c("Equity", 15))) r <- opt_add_criterion(r, k[1], weight = as.numeric(k[2]))
  attr(r, "id") <- NULL
  rt <- list(O1 = c(5, 3, 3, 4), O2 = c(3, 4, 4, 3), O3 = c(2, 5, 5, 2), O4 = c(2, 3, 3, 2))
  for (o in names(rt)) for (j in 1:4) r$ratings[[paste0(o, "|C", j)]] <- list(a = list(score = rt[[o]][j], reason = "a"), b = list(score = rt[[o]][j], reason = "b"))
  r
}
test_that("scores are the weighted sum with normalised weights; Pareto; sensitivity is seeded; flip points", {
  r <- op_reg(); res <- opt_compute(r)
  expect_equal(unname(round(res$scores[c("O1", "O2", "O3", "O4")], 2)), c(3.95, 3.45, 3.35, 2.45))  # (5x40+3x25+3x20+4x15)/100 = 3.95; O4 (2x40+3x25+3x20+2x15)/100 = 2.45
  expect_equal(res$leader, "O1"); expect_equal(res$ranked, c("O1", "O2", "O3", "O4"))
  expect_setequal(res$pareto, c("O1", "O2", "O3")); expect_true("O4" %in% names(res$dominated_by))   # O2 beats O4 everywhere
  expect_equal(res$stability, opt_compute(r)$stability)                                             # seeded: the same every time
  expect_equal(res$flips$C1$at, 19L); expect_equal(res$flips$C1$to, "O3")
  expect_match(res$line, "O1 (Repair leaks) leads with 3.95 of 5", fixed = TRUE)
  # weights given directly, without touching the register
  expect_equal(opt_compute(r, c(C1 = 0, C2 = 50, C3 = 50, C4 = 0))$leader, "O3")
})

test_that("must-haves filter before scoring; unrated options are left out; disagreement is flagged; your rating wins", {
  r <- op_reg(); r <- opt_add_must(r, "Capital under Rs 500 crore")
  r$must_checks[["O1|M1"]] <- list(result = "fail", reason = "Rs 900 crore")
  res <- opt_compute(r)
  expect_equal(res$filtered$O1, "M1"); expect_false("O1" %in% res$ranked); expect_equal(res$leader, "O2")
  r$ratings[["O2|C1"]]$b$score <- 5                                                                # 3 vs 5: more than 1 apart
  cell <- opt_cell(r, "O2", "C1"); expect_true(cell$disagree); expect_equal(cell$value, 4)
  r <- opt_set_rating(r, "O2", "C1", 2); cell <- opt_cell(r, "O2", "C1")
  expect_true(cell$user); expect_false(cell$disagree); expect_equal(cell$value, 2)
  r$ratings[["O3|C4"]] <- NULL; res2 <- opt_compute(r)
  expect_true("O3" %in% res2$unrated); expect_false("O3" %in% res2$ranked)
  h <- opt_table_html(r, res2)
  expect_match(h, "Filtered: fails M1", fixed = TRUE); expect_match(h, "Not fully rated", fixed = TRUE); expect_match(h, "&#9998;", fixed = TRUE)
})

test_that("a disputed rating that could change the leader is named", {
  r <- op_reg()
  r$ratings[["O2|C1"]] <- list(a = list(score = 3, reason = "a"), b = list(score = 5, reason = "b"))  # mean 4, flagged
  r$ratings[["O1|C1"]] <- list(a = list(score = 3, reason = "a"), b = list(score = 5, reason = "b"))
  res <- opt_compute(r)
  expect_true(length(res$rating_flips) >= 1)
  expect_match(res$line, "A disputed rating could change the leader", fixed = TRUE)
})

test_that("intake: Invention ideas, the consensus, Root Cause actions, the Problem tab's criteria and constraints, general criteria", {
  inv <- list(version = 1L, ideas = list(`IDEA-001` = list(idea_id = "IDEA-001", title = "Recharge wells", summary = "Store monsoon water", shortlisted = TRUE),
                                         `IDEA-002` = list(idea_id = "IDEA-002", title = "Merged one", summary = "", merged_into = "IDEA-001")))
  r <- opt_from_inventions(opt_new("Q"), inv)
  expect_equal(unname(vapply(r$options, `[[`, "", "title")), "Recharge wells"); expect_equal(r$options$O1$origin$source, "invention")
  r <- opt_from_consensus(r, list(recommendations = list("Meter the main pipes"), decision_matrix = list(list(option = "Tiered tariff", pros = "fair", cons = "slow"))))
  expect_equal(length(r$options), 3); expect_match(r$options$O3$description, "Pros: fair", fixed = TRUE)
  rca <- list(analyses = list(`EFF-01` = list(ok = TRUE, actions = list(root = list("Replace old mains"), prevention = list("Pressure audits")))))
  r <- opt_from_rca(r, rca); expect_equal(length(r$options), 5)
  p <- list(original = "x", analysis = list(statement = "Water is short", criteria = list(list(criterion = "Fewer dry days", metric = "dry days", target = "under 5", timeframe = "1 year")),
                                            scope = list(constraints = c("No new dams"))))
  r <- opt_from_problem(r, p); r <- opt_add_general(r, c("cost", "risk"))
  expect_equal(unname(vapply(r$criteria, `[[`, "", "name")), c("Fewer dry days", "Cost", "Risk"))
  expect_match(r$criteria$C1$guide, "target under 5", fixed = TRUE); expect_equal(r$musts$M1$text, "No new dams")
  r <- opt_set_addresses(r, "O1", c("H1")); expect_equal(opt_weak_targets(r, list(hypotheses = list(H1 = list(status = "REJECTED")))), "O1")
  sc <- opt_scorecard(r); expect_match(sc$line, "options from 3 sources", fixed = TRUE)
})

# ---- Option Evaluation: the calls on saved replies ---------------------------------------------------------------
op_fake_llm <- function(env, broken = character(0)) {
  calls <- new.env(); calls$roles <- character(0)
  real <- get("llm_json", envir = env)
  assign("llm_json", function(cfg, provider_id, messages, key, ...) {
    sys <- messages[[1]]$content
    role <- if (grepl("CHALLENGER", sys, fixed = TRUE)) "challenger" else if (grepl("GENERATE INTERVENTIONS", sys, fixed = TRUE)) "generator"
            else if (grepl("MUST-HAVE", sys, fixed = TRUE)) "rater a" else "rater b"
    calls$roles <- c(calls$roles, role)
    sc <- if (role == "rater a") c(5, 3, 3) else c(4, 3, 1)             # rater b disagrees on O1|C3 (3 vs 1)
    parsed <- if (role %in% broken) NULL else switch(role,
      `rater a` = list(ratings = c(lapply(1:3, function(j) list(option_id = "O1", criterion_id = paste0("C", j), score = sc[j], reason = "a")),
                                   lapply(1:3, function(j) list(option_id = "O2", criterion_id = paste0("C", j), score = 3, reason = "a"))),
                       must_haves = list(list(option_id = "O2", must_id = "M1", result = "fail", reason = "needs a dam"))),
      `rater b` = list(ratings = c(lapply(1:3, function(j) list(option_id = "O1", criterion_id = paste0("C", j), score = sc[j], reason = "b")),
                                   lapply(1:3, function(j) list(option_id = "O2", criterion_id = paste0("C", j), score = 3, reason = "b")))),
      challenger = list(assumptions = list(list(assumption = "Leak repair costs stay as quoted", cells = list("O1|C2"), if_wrong = "O1 falls behind"))),
      generator = list(options = list(list(title = "District metering zones", description = "Find leaks fast", addresses = list("H1")))))
    list(ok = !is.null(parsed), parsed = parsed, error = if (is.null(parsed)) "unparseable" else NULL, provider = provider_id, model = "m",
         usage = list(prompt_tokens = 600, completion_tokens = 300))
  }, envir = env)
  withr::defer(assign("llm_json", real, envir = env), envir = parent.frame())
  calls
}
op_small <- function() {
  r <- opt_new("Shortages"); r <- opt_add_option(r, "Repair leaks"); r <- opt_add_option(r, "Build a dam")
  for (k in c("Effectiveness", "Cost", "Time")) r <- opt_add_criterion(r, k, weight = 50)
  r <- opt_add_must(r, "No new dams"); attr(r, "id") <- NULL; r
}
op_roles <- function() { x <- list(provider = "mistral", key = "k", model = NULL); list(rater_a = x, rater_b = modifyList(x, list(provider = "deepseek")), challenger = x) }

test_that("rating on saved replies: two raters, the must-haves, the arithmetic, the challenger; a broken second rater", {
  calls <- op_fake_llm(globalenv())
  r <- opt_rate(op_small(), CFG, op_roles())
  expect_true(r$ok); expect_equal(calls$roles, c("rater a", "rater b", "challenger"))
  expect_equal(r$must_checks[["O2|M1"]]$result, "fail")
  res <- opt_compute(r); expect_equal(names(res$filtered), "O2"); expect_equal(res$leader, "O1")
  expect_true(opt_cell(r, "O1", "C3")$disagree)                                                    # 3 vs 1
  expect_equal(r$assumptions[[1]]$cells, "O1|C2")
  expect_equal(vapply(r$usage, `[[`, "", "call_type"), c("options: rater a", "options: rater b", "options: challenger"))
  calls2 <- op_fake_llm(globalenv(), broken = "rater b")
  r2 <- opt_rate(op_small(), CFG, op_roles()); expect_true(r2$ok)
  expect_match(paste(r2$notes, collapse = " "), "second rater's reply was unusable", fixed = TRUE)
  r3 <- opt_generate(op_small(), CFG, list(generator = op_roles()$rater_a), c(H1 = "Mains leakage"))
  expect_true(r3$ok); expect_equal(r3$options$O3$addresses, "H1"); expect_equal(r3$options$O3$origin$source, "generator")
  e <- opt_estimate(CFG, op_roles(), r); expect_equal(e$calls, 3L); expect_gt(e$high, 0)
})

# ---- the tabs, joined up (testServer) ---------------------------------------------------------------------------
test_that("the gates in the app: diagnosis and solution approval, review flags, saving and loading, the tabs and stages (testServer)", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  expect_true(match("Options", APP_TABS) == match("Invention", APP_TABS) + 1)
  expect_true(all(c("hypotheses", "options") %in% names(BILL_STAGES)))
  expect_equal(timing_stage(data.frame(call_type = "options: rater a", round = NA, phase = "after run", context_type = "debate", stringsAsFactors = FALSE)), "Options")
  calls <- op_fake_llm(e)
  nm <- "ZZTestOptions"; paths <- file.path(e$sessions_dir(), paste0(nm, c(".rds", ".meta.json"))); withr::defer(unlink(paths))
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?", language = "", bill_name = "A. Author")
    r <- hyp_new("Shortages"); r <- hyp_add(r, "Mains leakage"); r <- hyp_add(r, "Meters fail"); attr(r, "id") <- NULL
    r <- hyp_add_evidence(r, "Night flow high", "user_data"); r <- hyp_set_mark(r, "E1", "H1", "C", "strong"); r <- hyp_update_statuses(r)
    rv$hyp <- r; session$flushReact()
    # diagnosis approval
    session$setInputs(hyp_dec_cause = "H1", hyp_dec_contrib = character(0), hyp_dec_why = "", hyp_dec_who = "A. Author", hyp_dec_accept = 1)
    expect_equal(dl_latest(rv$decisions, "diagnosis")$items, "H1")
    expect_equal(rv$hyp$hypotheses$H1$disposition, "accepted as a cause"); expect_equal(rv$hyp$hypotheses$H2$disposition, "set aside")
    expect_equal(hyp_diag_state(), "current"); expect_equal(names(hyp_accepted()), "H1")
    session$setInputs(hyp_dec_why = "", hyp_dec_reject = 1); expect_equal(length(rv$decisions), 1)   # no reason: refused
    # the evidence changes: for review
    rv$hyp <- hyp_set_mark(rv$hyp, "E1", "H1", "I", "strong") |> hyp_update_statuses(); session$flushReact()
    expect_equal(hyp_diag_state(), "for review")
    expect_equal(ps_stage_lines()$hypotheses$state, "out of date")
    st <- project_status_now(); expect_equal(st$state[st$key == "hypotheses"], "out of date")
    rv$hyp <- hyp_set_mark(rv$hyp, "E1", "H1", "C", "strong") |> hyp_update_statuses(); session$flushReact()
    # options: gather, rate, change a weight, approve, then a weight changes again
    rv$prob <- list(original = "x", analysis = list(statement = "Water is short", criteria = list(list(criterion = "Fewer dry days", target = "under 5")),
                                                   scope = list(constraints = c("No new dams"))))
    session$setInputs(opt_src_inv = FALSE, opt_src_con = FALSE, opt_src_rca = FALSE, opt_src_prob = FALSE, opt_general = character(0),
                      opt_user_text = "Repair leaks\nBuild a dam")
    session$setInputs(opt_gather = 1)
    expect_equal(length(rv$opt$options), 2)
    rv$opt <- op_small() |> (\(o) { o$options <- rv$opt$options; o })(); opt_bump(); session$flushReact()
    session$setInputs(opt_rater_a = "mistral", opt_rater_b = "deepseek", opt_challenger = "glm", opt_rate = 1)
    expect_equal(calls$roles, c("rater a", "rater b", "challenger"))
    expect_equal(opt_res()$leader, "O1"); expect_false(is.null(rv$opt$cost))
    expect_match(paste(as.character(output$opt_results$html), collapse = ""), "Sensitivity:", fixed = TRUE)
    session$setInputs(opt_dec_option = "O1", opt_dec_why = "", opt_dec_who = "A. Author", opt_dec_accept = 1)
    expect_equal(dl_latest(rv$decisions, "solution")$items, "O1"); expect_equal(opt_sol_state(), "current")
    do.call(session$setInputs, stats::setNames(list(95), opt_w_id("C2"))); session$flushReact()
    expect_equal(rv$opt$criteria$C2$weight, 95); expect_equal(opt_sol_state(), "for review")      # its basis changed
    # generate options for the accepted cause
    session$setInputs(opt_generator = "mistral", opt_generate = 1)
    expect_true(any(vapply(rv$opt$options, function(o) identical(o$addresses, "H1"), NA)))
    # reports
    expect_true(file.exists(output$hyp_pdf)); expect_true(file.exists(output$opt_pdf))
    # saved with the debate, loaded back
    do_save_session(nm)
  })
  shiny::testServer(e$server, {
    session$setInputs(topic = "x")
    session$setInputs(sessions_table_rows_selected = which(sessions_meta()$name == nm)); do_load_session()
    expect_true(hyp_present(rv$hyp)); expect_true(opt_present(rv$opt)); expect_equal(length(rv$decisions), 2)
    expect_equal(rv$opt$criteria$C2$weight, 95)
    session$setInputs(opt_w_0_C2 = 10, opt_w_1_C2 = 10); session$flushReact()      # sliders of an earlier drawing change nothing
    expect_equal(rv$opt$criteria$C2$weight, 95)
    session$setInputs(hyp_dec_cause = "H1", hyp_dec_why = "new data", hyp_dec_who = "A. Author", hyp_dec_reject = 1)
    expect_equal(dl_latest(rv$decisions, "diagnosis")$action, "reject"); expect_null(rv$hyp$hypotheses$H1$disposition)   # none left standing
    session$setInputs(fresh_go = 1); expect_null(rv$opt); expect_length(rv$decisions, 0)
  })
})

# ---- bugs found in review (28 Dec 2026) -------------------------------------------------------------------
test_that("removing an option, criterion or must-have before any rating works (no ratings yet)", {
  r <- op_small()
  expect_silent(r <- opt_remove_option(r, "O2")); expect_equal(names(r$options), "O1")
  expect_silent(r <- opt_remove_criterion(r, "C3")); expect_equal(names(r$criteria), c("C1", "C2"))
  expect_silent(r <- opt_remove_must(r, "M1")); expect_length(r$musts, 0)
  r2 <- op_reg(); r2 <- opt_remove_option(r2, "O1"); expect_false(any(startsWith(names(r2$ratings), "O1|")))
  r2 <- opt_remove_criterion(r2, "C4"); expect_false(any(endsWith(names(r2$ratings), "|C4")))
})
test_that("one scorable option: the challenger is told of no runner-up", {
  r <- op_reg(); for (o in c("O2", "O3", "O4")) r <- opt_remove_option(r, o)
  m <- opt_challenger_messages(r, opt_compute(r))[[2]]$content
  expect_false(grepl("RUNNER-UP", m, fixed = TRUE)); expect_false(grepl("[NA]", m, fixed = TRUE))
})
test_that("every weight at 0: the rated options are still listed, as not scored", {
  r <- op_reg(); for (c in names(r$criteria)) r <- opt_set_weight(r, c, 0)
  res <- opt_compute(r); expect_match(res$line, "Give at least one criterion a weight", fixed = TRUE)
  h <- opt_table_html(r, res)
  for (t in c("Repair leaks", "Close illegal connections", "Tiered tariff")) expect_match(h, t, fixed = TRUE)
  expect_match(h, "Not scored", fixed = TRUE)
})
test_that("pros and cons given as lists are kept whole", {
  r <- opt_from_consensus(opt_new("Q"), list(decision_matrix = list(list(option = "Tiered tariff", pros = list("fair", "cheap"), cons = c("slow", "unpopular")))))
  expect_match(r$options$O1$description, "Pros: fair; cheap. Cons: slow; unpopular.", fixed = TRUE)
})
test_that("a claim lost twice is said to be lost once, and unsaid when it comes back", {
  r <- hyp_new("Shortages"); r <- hyp_add(r, "Mains leakage"); r <- hyp_add(r, "Meters fail")
  r <- hyp_add_evidence(r, "Leaks lose 30% of the supply", "claim_supported", ref = "CLM-000009", label = "Claim")
  r <- hyp_relink_claims(hyp_relink_claims(r, op_cae("SUPPORTED", "Something else")), op_cae("SUPPORTED", "Something else"))
  expect_equal(lengths(regmatches(r$evidence$E1$label, gregexpr("no longer in the claim register", r$evidence$E1$label, fixed = TRUE))), 1L)
  r <- hyp_relink_claims(r, op_cae("SUPPORTED")); expect_equal(r$evidence$E1$label, "Claim"); expect_true(r$evidence$E1$reliable)
})

test_that("a tie at the top is reported as a tie, not as a leader", {
  r <- op_reg(); r$ratings[["O2|C1"]] <- list(a = list(score = 5, reason = "a"), b = list(score = 5, reason = "b"))
  r$ratings[["O2|C4"]] <- list(a = list(score = 4, reason = "a"), b = list(score = 4, reason = "b"))
  r$ratings[["O2|C2"]] <- list(a = list(score = 3, reason = "a"), b = list(score = 3, reason = "b")); r$ratings[["O2|C3"]] <- list(a = list(score = 3, reason = "a"), b = list(score = 3, reason = "b"))
  res <- opt_compute(r)                                                                             # O2 now rated exactly as O1
  expect_equal(res$tied, c("O1", "O2")); expect_match(res$line, "O1 and O2 tie for the lead with 3.95 of 5", fixed = TRUE)
  expect_false(grepl("leads with", res$line, fixed = TRUE))
  expect_length(opt_compute(op_reg())$tied, 0)
})

test_that("tests never write saved debates or reports into the project (integrity check, 29 Dec 2026)", {
  e <- load_app_env()
  tmp <- normalizePath(tempdir(), winslash = "/")
  expect_true(startsWith(normalizePath(e$sessions_dir(), winslash = "/"), tmp))
  expect_true(startsWith(normalizePath(Sys.getenv("DELIB_REPORTS_DIR"), winslash = "/", mustWork = FALSE), tmp))
  expect_true(startsWith(e$REPORTS_DIR %||% Sys.getenv("DELIB_REPORTS_DIR"), Sys.getenv("DELIB_REPORTS_DIR")))
})

test_that("the Participants table survives a seat with a missing or multi-valued field", {
  ag <- list(list(name = "A", role = "Proposer", provider = "mistral", reasoning = NULL, evidence = c("RCTs", "Reviews")),
             list(name = "B", role = NULL, provider = "deepseek", reasoning = "Skeptic", evidence = NA))
  d <- agents_to_df(ag)
  expect_equal(nrow(d), 2); expect_equal(d$Reasoning, c("", "Skeptic")); expect_equal(d$Evidence, c("RCTs, Reviews", "")); expect_equal(d$Role, c("Proposer", ""))
})
