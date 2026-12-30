# The Hypothesis Register (R/hypothesis_engine.R; implementation plan step 1,
# blueprint 3.3): intake, the fixed status rules, the next-check ranking,
# recorded results (no AI), the three calls on saved replies, the views.

hy_reg <- function() {
  r <- hyp_new("Shortages persist in the eastern wards despite metering")
  r <- hyp_add(r, "Mains leakage, not household use, causes the shortfall")               # H1
  r <- hyp_add(r, "Meters fail early in hard water, so bills stop curbing use")          # H2
  r <- hyp_add(r, "It is just a dry year", "null")                                         # H0
  attr(r, "id") <- NULL
  r
}

test_that("the rules: rejected, weak, unknown, plausible, strongly supported, verified -- in order", {
  r <- hy_reg()
  r <- hyp_add_evidence(r, "Night flow stays high at 2 am", "user_data", lineage = "flow logger")             # E1, reliable
  r <- hyp_set_mark(r, "E1", "H1", "C", "strong"); r <- hyp_set_mark(r, "E1", "H0", "I", "strong")
  r <- hyp_update_statuses(r)
  expect_equal(r$hypotheses$H0$status, "REJECTED")                                       # strong, reliable evidence against it
  expect_equal(r$hypotheses$H1$status, "PLAUSIBLE")                                      # discriminating, one source
  expect_equal(r$hypotheses$H2$status, "UNKNOWN")                                        # nothing bears on it
  r <- hyp_add_evidence(r, "Shortage also in non-metered wards", "claim_supported", lineage = "Ward survey 2025")   # E2
  r <- hyp_set_mark(r, "E2", "H1", "C", "moderate"); r <- hyp_set_mark(r, "E2", "H2", "I", "moderate")
  r <- hyp_update_statuses(r)
  expect_equal(r$hypotheses$H2$status, "WEAK")                                           # reliable evidence against it
  expect_equal(r$hypotheses$H1$status, "STRONGLY_SUPPORTED")                             # two independent sources
  r <- hyp_add_check(r, "Meter the main pipe into three wards for a week", c("H1", "H2"), "low")
  r <- hyp_record_result(r, "K1", "Main pipe read 40% above the household meters", c(H1 = "C", H2 = "I"))
  expect_equal(r$hypotheses$H1$status, "VERIFIED")                                       # plus a recorded result
  expect_equal(r$hypotheses$H2$status, "REJECTED")                                       # your strong, reliable I
  expect_equal(r$evidence[[r$checks$K1$result$evidence_id]]$kind, "result")
  expect_identical(r$marks[[paste0(r$checks$K1$result$evidence_id, "|H1")]]$by, "you")
})

test_that("independence and discrimination: one source counts once; evidence that fits every rival tells nothing", {
  r <- hy_reg()
  r <- hyp_add_evidence(r, "Study A: leaks lose 30%", "claim_supported", lineage = "Pune report")
  r <- hyp_add_evidence(r, "Study A again, other figure: 28%", "claim_supported", lineage = "Pune report")
  for (e in c("E1", "E2")) r <- hyp_set_mark(r, e, "H1", "C", "moderate")
  r <- hyp_update_statuses(r)
  expect_equal(r$hypotheses$H1$status, "PLAUSIBLE")                                      # one lineage, not two
  r2 <- hy_reg(); r2 <- hyp_add_evidence(r2, "Water is short", "user_data")
  for (h in c("H1", "H2", "H0")) r2 <- hyp_set_mark(r2, "E1", h, "C", "strong")
  r2 <- hyp_update_statuses(r2)
  expect_equal(r2$hypotheses$H1$status, "UNKNOWN")
  expect_match(r2$hypotheses$H1$reasons, "fits its rivals equally", fixed = TRUE)
  r3 <- hy_reg(); r3 <- hyp_add_evidence(r3, "An engineer thinks meters are fine", "reasoning")   # weak source, outweighs nothing for
  r3 <- hyp_set_mark(r3, "E1", "H2", "I", "moderate"); r3 <- hyp_update_statuses(r3)
  expect_equal(r3$hypotheses$H2$status, "WEAK")                                          # weight against > weight for
})

test_that("the rater may only make a status more cautious; a rejection the rules do not support is recorded as weak", {
  r <- hy_reg()
  r <- hyp_add_evidence(r, "Night flow high", "user_data", lineage = "a"); r <- hyp_add_evidence(r, "Non-metered wards short too", "claim_supported", lineage = "b")
  for (e in c("E1", "E2")) { r <- hyp_set_mark(r, e, "H1", "C", "strong"); r <- hyp_set_mark(r, e, "H2", "N") ; r <- hyp_set_mark(r, e, "H0", "N") }
  r$hypotheses$H1$rater_status <- "PLAUSIBLE"; r <- hyp_update_statuses(r)
  expect_equal(r$hypotheses$H1$status, "PLAUSIBLE")                                      # lowered from strongly supported
  r$hypotheses$H1$rater_status <- "VERIFIED"; r <- hyp_update_statuses(r)
  expect_equal(r$hypotheses$H1$status, "STRONGLY_SUPPORTED")                             # never raised
  r$hypotheses$H1$rater_status <- "REJECTED"; r <- hyp_update_statuses(r)
  expect_equal(r$hypotheses$H1$status, "WEAK")
})

test_that("the next check: live pairs separated per unit of cost; done checks and useless ones last", {
  r <- hy_reg(); r <- hyp_add(r, "Illegal connections draw water upstream")   # H3
  r <- hyp_add_evidence(r, "Rain was normal", "user_data"); r <- hyp_set_mark(r, "E1", "H0", "I", "strong"); r <- hyp_update_statuses(r)
  r <- hyp_add_check(r, "Compare main and household meters", c("H1", "H3"), "low")            # 1 pair / 1
  r <- hyp_add_check(r, "Dig up and inspect three streets", c("H1", "H2", "H3"), "high")       # 3 pairs / 3
  r <- hyp_add_check(r, "Check the rainfall record", c("H0", "H1"), "low")                     # H0 rejected: 0 pairs
  r <- hyp_add_check(r, "Survey meter ages", c("H1", "H2"), "medium")                         # 1 pair / 2
  k <- hyp_rank_checks(r)
  expect_equal(k$id, c("K1", "K2", "K4", "K3"))                                           # tie broken by the cheaper check
  r <- hyp_record_result(r, "K1", "No gap", c(H1 = "I", H3 = "I"))
  expect_equal(tail(hyp_rank_checks(r)$id, 1), "K1")                                      # done: ranked last
})

hy_rca <- function() {
  rca <- rca_new("Water?", "D1")
  rca <- rca_add_effect(rca, rca_effect("Shortages persist in the eastern wards", origin = "added")); id <- attr(rca, "id"); attr(rca, "id") <- NULL
  rca$analyses[[id]] <- list(ok = TRUE, statement = "Shortages persist in the eastern wards",
    causes = list(C1 = list(cause = "Mains leakage", status = "LIKELY"), C2 = list(cause = "Meters fail in hard water", status = "POSSIBLE"),
                  C3 = list(cause = "Sabotage", status = "UNLIKELY")),
    pack = list(list(id = "U1", text = "Night flow is high", source = "fact given by the user", strong = TRUE),
                list(id = "CLM-000001", text = "Leaks lose 30% [sources: Pune report]", source = "debate claim, judged SUPPORTED", strong = TRUE),
                list(id = "P1", text = "The panel agreed leaks matter", source = "the panel's consensus (expert opinion)", strong = FALSE)),
    tests = list(list(test = "Meter the main pipe", separates = c("C1", "C2"), if_positive = "leakage", if_negative = "meters")),
    data_gaps = c("Ward-level leakage figures"))
  rca
}

test_that("intake from a Root Cause analysis: chosen causes, the evidence pack with reliability and lineage, tests, data gaps", {
  r <- hyp_from_rca(hyp_new(), hy_rca(), "EFF-01")
  expect_equal(unname(vapply(r$hypotheses, `[[`, "", "statement")), c("Mains leakage", "Meters fail in hard water"))   # likely and possible only
  expect_match(r$hypotheses$H1$origin$label, "Root Cause EFF-01, likely cause C1", fixed = TRUE)
  expect_equal(unname(vapply(r$evidence, `[[`, "", "kind")), c("user_data", "claim_supported", "panel"))
  expect_equal(unname(vapply(r$evidence, function(e) e$reliable, NA)), c(TRUE, TRUE, FALSE))
  expect_equal(r$evidence$E2$lineage, "Pune report")
  expect_equal(r$checks$K1$separates, c("H1", "H2")); expect_match(r$checks$K1$note, "If positive: leakage", fixed = TRUE)
  expect_equal(r$data_gaps, "Ward-level leakage figures"); expect_equal(r$question, "Shortages persist in the eastern wards")
  r2 <- hyp_from_rca(hyp_new(), hy_rca(), "EFF-01", cause_ids = c("C1", "C3"))                     # the user's own choice
  expect_equal(unname(vapply(r2$hypotheses, `[[`, "", "statement")), c("Mains leakage", "Sabotage"))
  r3 <- hyp_from_symptoms(hyp_new(), list(original = "x", analysis = list(statement = "Water is short", symptoms = c("Taps dry at 6 pm", "Tankers ordered"))))
  expect_equal(length(r3$evidence), 2); expect_equal(r3$question, "Water is short")
})

hy_fake_llm <- function(env, broken = character(0)) {
  calls <- new.env(); calls$roles <- character(0)
  real <- get("llm_json", envir = env)
  assign("llm_json", function(cfg, provider_id, messages, key, ...) {
    sys <- messages[[1]]$content
    role <- if (grepl("COMPETING EXPLANATIONS", sys, fixed = TRUE)) "generator" else if (grepl("FALSIFIER", sys, fixed = TRUE)) "falsifier" else "rater"
    calls$roles <- c(calls$roles, role)
    parsed <- if (role %in% broken) NULL else switch(role,
      generator = list(rivals = list(list(statement = "Illegal connections draw water upstream", kind = "cause", why = "new estates")),
                       null_hypothesis = "Shortages are normal for this season"),
      falsifier = list(hypotheses = list(list(id = "H1", if_true = "Main pipe reads above household meters", if_false = "No gap", falsified_by = "No gap")),
                       pairs = list(list(a = "H1", b = "H3", relation = "coexist")),
                       checks = list(list(test = "Meter the main pipe", separates = list("H1", "H3"), expect = list(H1 = "gap downstream", H3 = "gap upstream"), cost = "low"))),
      rater = list(marks = list(list(evidence_id = "E1", hypothesis_id = "H1", mark = "C", strength = "strong", reason = "flow at night = leaks", quote = "Night flow"),
                                list(evidence_id = "E1", hypothesis_id = "H0", mark = "I", strength = "strong", reason = "a dry year does not raise night flow", quote = "Night flow")),
                   statuses = list(list(hypothesis_id = "H1", proposed = "PLAUSIBLE", rationale = "one strong item"))))
    list(ok = !is.null(parsed), parsed = parsed, error = if (is.null(parsed)) "unparseable" else NULL, provider = provider_id, model = "m",
         usage = list(prompt_tokens = 500, completion_tokens = 200))
  }, envir = env)
  withr::defer(assign("llm_json", real, envir = env), envir = parent.frame())
  calls
}
hy_roles <- function() { r <- list(provider = "mistral", key = "k", model = NULL); list(generator = r, falsifier = r, rater = r) }

test_that("a build on saved replies: rivals and the null, predictions, pairs, checks, marks, then the rules", {
  calls <- hy_fake_llm(globalenv())
  r <- hyp_from_rca(hyp_new(), hy_rca(), "EFF-01")
  r <- hyp_build(r, CFG, hy_roles())
  expect_true(r$ok); expect_equal(calls$roles, c("generator", "falsifier", "rater"))
  expect_equal(r$hypotheses$H3$statement, "Illegal connections draw water upstream"); expect_equal(r$hypotheses$H3$origin$source, "generator")
  expect_equal(r$hypotheses$H0$kind, "null"); expect_equal(r$hypotheses$H0$statement, "Shortages are normal for this season")
  expect_equal(r$hypotheses$H1$if_true, "Main pipe reads above household meters")
  expect_equal(r$pairs[[1]]$relation, "coexist")
  expect_true(any(vapply(r$checks, function(k) identical(k$expect$H3, "gap upstream"), NA)))
  expect_equal(r$hypotheses$H0$status, "REJECTED")                                        # strong reliable I
  expect_equal(r$hypotheses$H1$status, "PLAUSIBLE")
  expect_equal(vapply(r$usage, `[[`, "", "call_type"), c("hypotheses: generator", "hypotheses: falsifier", "hypotheses: rater"))
  # recording a result makes no call
  n <- length(calls$roles)
  r <- hyp_record_result(r, names(r$checks)[1], "The main pipe reads 40% above", c(H1 = "C", H2 = "I"))
  expect_equal(length(calls$roles), n)
})

test_that("a broken generator or rater: the null is still added; a failed rating says so, the register is kept", {
  calls <- hy_fake_llm(globalenv(), broken = c("generator"))
  r <- hyp_build(hyp_from_rca(hyp_new(), hy_rca(), "EFF-01"), CFG, hy_roles())
  expect_true(r$ok); expect_false(is.null(r$hypotheses$H0))
  expect_match(paste(r$notes, collapse = " "), "generator's reply was unusable", fixed = TRUE)
  calls2 <- hy_fake_llm(globalenv(), broken = c("rater"))
  r2 <- hyp_build(hyp_from_rca(hyp_new(), hy_rca(), "EFF-01"), CFG, hy_roles())
  expect_false(r2$ok); expect_match(r2$error, "rater's reply was unusable", fixed = TRUE)
  expect_gte(length(r2$hypotheses), 3)
})

test_that("the views: the table in status order, the matrix with marks, reasons and the inconsistency count; an estimate", {
  r <- hy_reg(); r <- hyp_add_evidence(r, "Night flow high", "user_data")
  r <- hyp_set_mark(r, "E1", "H1", "C", "strong", "leaks run all night", "Night flow"); r <- hyp_set_mark(r, "E1", "H0", "I", "strong", "not seasonal")
  r <- hyp_update_statuses(r)
  t <- hyp_table(r)
  expect_equal(t$ID, c("H1", "H2", "H0")); expect_equal(t$Status, c("Plausible", "Unknown", "Rejected"))
  h <- hyp_matrix_html(r)
  expect_match(h, "leaks run all night", fixed = TRUE); expect_match(h, "Inconsistent items (counted in R)", fixed = TRUE)
  expect_match(h, ">1</td></tr></tfoot>", fixed = TRUE)                                   # H0 has one I; the count is a footer, so it stays last when sorted
  e <- hyp_estimate(CFG, hy_roles(), r); expect_equal(e$calls, 3L); expect_gt(e$high, 0)
  expect_equal(hyp_estimate(CFG, hy_roles(), r, rate_only = TRUE)$calls, 1L)
  r <- hyp_remove(r, "H2"); expect_null(r$hypotheses$H2); expect_false(any(grepl("\\|H2$", names(r$marks))))
})

test_that("the tab: build from a Root Cause analysis in the background, record a result (no call), add and remove, cleared by a clean slate (testServer)", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  expect_match(as.character(e$ui), "id=\"hyp_build\"", fixed = TRUE)
  expect_true(match("Hypotheses", APP_TABS) == match("Root Cause", APP_TABS) + 1)
  calls <- hy_fake_llm(e)                                                                   # the app's jobs look their functions up in its environment
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?", language = "")
    rv$rca <- hy_rca(); session$flushReact()
    session$setInputs(hyp_generator = "mistral", hyp_falsifier = "deepseek", hyp_rater = "glm", hyp_from_effect = "EFF-01",
                      hyp_causes = c("C1", "C2"), hyp_use_claims = FALSE, hyp_use_symptoms = FALSE, hyp_user_text = "Pressure too low in the evening")
    session$setInputs(hyp_build = 1)
    expect_true(hyp_present(rv$hyp)); expect_equal(calls$roles, c("generator", "falsifier", "rater"))
    expect_setequal(names(rv$hyp$hypotheses), c("H1", "H2", "H3", "H4", "H0"))      # 2 causes, yours, a rival, the null
    expect_equal(rv$hyp$hypotheses$H0$status, "REJECTED")
    expect_false(is.null(rv$hyp$cost))
    expect_match(paste(as.character(output$hyp_summary$html), collapse = ""), "Explaining:", fixed = TRUE)
    expect_match(paste(as.character(output$hyp_matrix$html), collapse = ""), "flow at night = leaks", fixed = TRUE)
    expect_match(paste(as.character(output$hyp_checks$html), collapse = ""), "The most informative next check.", fixed = TRUE)
    # record a result: your marks, the rules again, no AI call
    n <- length(calls$roles); k1 <- hyp_rank_checks(rv$hyp)$id[1]
    session$setInputs(hyp_check_pick = k1, hyp_observed = "The main pipe reads 40% above the household meters")
    sep <- rv$hyp$checks[[k1]]$separates
    do.call(session$setInputs, stats::setNames(as.list(ifelse(sep == "H1", "C", "I")), paste0("hyp_mark_", sep)))
    session$setInputs(hyp_record = 1)
    expect_equal(length(calls$roles), n)
    expect_false(is.null(rv$hyp$checks[[k1]]$result))
    expect_true(rv$hyp$hypotheses$H1$status %in% c("PLAUSIBLE", "STRONGLY_SUPPORTED", "VERIFIED"))
    # add a hypothesis and an evidence item; remove the item
    session$setInputs(hyp_new_text = "Tankers divert water to builders", hyp_new_add = 1)
    expect_true(any(vapply(rv$hyp$hypotheses, function(h) identical(h$statement, "Tankers divert water to builders"), NA)))
    session$setInputs(hyp_ev_text = "Complaints peak on Mondays", hyp_ev_kind = "user_data", hyp_ev_add = 1)
    eid <- tail(names(rv$hyp$evidence), 1); expect_true(rv$hyp$evidence[[eid]]$reliable)
    session$setInputs(hyp_ev_pick = eid, hyp_ev_remove = 1); expect_null(rv$hyp$evidence[[eid]])
    # rate again: one call
    session$setInputs(hyp_rate = 1); expect_equal(tail(calls$roles, 1), "rater")
    # the clean slate lists and clears it
    expect_true(any(grepl("the hypothesis register", fresh_items(), fixed = TRUE)))
    session$setInputs(fresh_go = 1); expect_null(rv$hyp)
  })
  expect_equal(timing_stage(data.frame(call_type = "hypotheses: rater", round = NA, phase = "after run", context_type = "debate", stringsAsFactors = FALSE)), "Hypotheses")
})

test_that("a rejection proposed by the rater when the rules say weak stays weak (live run, 2026-12-28)", {
  r <- hy_reg(); r <- hyp_add_evidence(r, "An opinion against the null", "reasoning")
  r <- hyp_set_mark(r, "E1", "H0", "I", "moderate"); r$hypotheses$H0$rater_status <- "REJECTED"
  r <- hyp_update_statuses(r)
  expect_equal(r$hypotheses$H0$status, "WEAK")                                            # weight against > for, but nothing strong and reliable
  expect_match(r$hypotheses$H0$reasons, "which the rules do not support", fixed = TRUE)
})
