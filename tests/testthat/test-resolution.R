# How far the deliberation resolved the question (R/resolution_check.R; phase 3
# of the problem-structure work, the user's design, 2026-12-26). Models scripted.

RS_TEXT <- "Should the city build a new reservoir or invest in groundwater recharge?"
RS_ANALYSIS <- list(
  ambiguities = list(), assumptions = list(), symptoms = list("Summer shortages"),
  underlying_problem = "The city's water supply is unreliable in dry years.",
  scope = list(`in` = list("Municipal supply"), out = list(), constraints = list("Limited budget"), stakeholders = list("Residents", "Farmers"),
               time_horizon = "25 years", geography = "the basin"),
  success_criteria = list(
    list(criterion = "Reliable supply", metric = "days of shortage per year", baseline = "30", target = "under 5", timeframe = "by 2035", how_measured = "utility records"),
    list(criterion = "Affordable", metric = "tariff rise", baseline = "0%", target = "under 10%", timeframe = "by 2030", how_measured = "tariff orders")),
  precise_statement = "The city's water supply fails residents and farmers in dry years.")
rs_prob <- function(shape = "trade_off", stale = FALSE) {
  p <- prob_new(RS_TEXT, "Budget is limited.")
  p$analysis <- prob_clean(RS_ANALYSIS, RS_TEXT)
  p$structure <- list(ok = TRUE, signature = pst_signature(p), types = list(), answer_shape = shape, task_kind = "strategic_decision",
                      task_kind_name = "Strategic decision",
                      approach = list(primary = list(id = "mcda", name = "Multi-criteria decision analysis", what = "Weigh options.", output = "An options-by-criteria matrix with weights."),
                                      secondary = list(list(id = "stakeholder", name = "Stakeholder analysis", what = "Who gains.", output = "Who gains and who loses."),
                                                       list(id = "reframing", name = "Problem reframing", what = "Reframe.", output = "")),
                                      chosen = FALSE, settings = NULL))
  if (stale) p$background <- "Something else entirely."
  p
}
RS_GOOD <- list(consensus = "Do both in stages.", minority_report = "Farmers prefer recharge.", open_questions = list("Yield in drought?"),
                recommendations = list("Stage the reservoir."), decision_matrix = list(list(option = "Reservoir", pros = "p", cons = "c", verdict = "v")),
                final_output = "", resolution_type = "resolved_with_tradeoffs", resolution_reason = "Staging wins, at a cost to farmers.",
                criteria_assessment = list(list(n = 1, verdict = "meets", reason = "Storage covers dry years."),
                                           list(n = 2, verdict = "partly", reason = "Tariffs rise about 12%.")),
                required_outputs = list(list(n = 1, addressed = TRUE, where = "decision_matrix"),
                                        list(n = 2, addressed = TRUE, where = "minority_report")))

test_that("the context: criteria, required outputs and the expected answer; the structure only when up to date", {
  ctx <- resolution_context(rs_prob())
  expect_equal(ctx$criteria, c("Reliable supply -- days of shortage per year: 30 -> under 5 by 2035",
                               "Affordable -- tariff rise: 0% -> under 10% by 2030"))
  expect_equal(vapply(ctx$outputs, `[[`, "", "output"), c("An options-by-criteria matrix with weights", "Who gains and who loses"))   # the empty one left out
  expect_equal(ctx$answer_shape, "trade_off"); expect_equal(ctx$task_kind, "Strategic decision")
  st <- resolution_context(rs_prob(stale = TRUE))
  expect_length(st$criteria, 2); expect_length(st$outputs, 0); expect_equal(st$answer_shape, "")
  expect_null(resolution_context(prob_new(RS_TEXT, "")))                                 # not analysed
  expect_equal(prob_when("2035"), " by 2035"); expect_equal(prob_when("by 2035"), " by 2035")   # no "by by" (in the problem details too)
  expect_equal(prob_when("Within 12 months"), " Within 12 months")
  expect_match(prob_definition_text(rs_prob()), "under 5 by 2035 (utility records)", fixed = TRUE)
})

test_that("the context reaches only the debate it was sent to", {
  p <- rs_prob(); pd <- prob_problem_details(p, "")
  expect_null(resolution_context_for(p, RS_TEXT, pd))                                    # never sent
  p$used_statement <- p$analysis$statement
  p <- prob_mark_used(p, "debate", p$used_statement)
  expect_equal(resolution_context_for(p, p$used_statement, pd)$answer_shape, "trade_off")   # before phase 3: from the record
  expect_null(resolution_context_for(p, "Another topic", pd))
  expect_null(resolution_context_for(p, p$used_statement, "Background only."))           # the definition was removed
  p$used$debate$resolution <- list(criteria = "kept", outputs = list(), answer_shape = "")
  expect_equal(resolution_context_for(p, p$used_statement, pd)$criteria, "kept")         # what was sent wins
  p$used$debate$resolution <- NULL; p$structure$answer_shape <- "one_answer"
  expect_null(resolution_context_for(p, p$used_statement, pd))                           # changed since, nothing kept
})

test_that("the prompt: the five outcomes always; criteria and outputs numbered when sent", {
  r0 <- resolution_prompt(NULL)
  expect_match(r0$block, "no single defensible solution", fixed = TRUE)
  expect_match(r0$block, "\"insufficient_evidence\"", fixed = TRUE)
  expect_equal(r0$fields, ', "resolution_type": string, "resolution_reason": string')
  r1 <- resolution_prompt(resolution_context(rs_prob()))
  expect_match(r1$block, "1. Reliable supply", fixed = TRUE); expect_match(r1$block, "2. Who gains and who loses (Stakeholder analysis)", fixed = TRUE)
  expect_match(r1$fields, "criteria_assessment", fixed = TRUE); expect_match(r1$fields, "required_outputs", fixed = TRUE)
})

test_that("consensus_engine asks for the resolution and the checks", {
  got <- new.env()
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) { got$prompt <- messages[[1]]$content
    list(ok = TRUE, parsed = RS_GOOD, provider = provider_id, usage = list()) }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  r <- consensus_engine(CFG, RS_TEXT, "A: x", "mistral", "k", resolution = resolution_context(rs_prob()))
  expect_true(r$ok)
  expect_match(got$prompt, "RESOLUTION: Classify", fixed = TRUE); expect_match(got$prompt, "SUCCESS CRITERIA", fixed = TRUE)
  expect_match(got$prompt, "\"required_outputs\": [{", fixed = TRUE)
  consensus_engine(CFG, RS_TEXT, "A: x", "mistral", "k")
  expect_match(got$prompt, "\"resolution_type\": string", fixed = TRUE); expect_no_match(got$prompt, "SUCCESS CRITERIA", fixed = TRUE)
})

test_that("the audit: a complete, coherent verdict passes", {
  a <- resolution_audit(RS_GOOD, resolution_context(rs_prob()))
  expect_equal(a$type, "resolved_with_tradeoffs"); expect_false(a$no_single); expect_length(a$flags, 0)
  expect_equal(vapply(a$criteria, `[[`, "", "label"), c("Expected to meet", "Partly"))
  expect_true(all(vapply(a$outputs, `[[`, NA, "addressed")))
  expect_true(a$from_problem)
  expect_match(resolution_html(list(resolution_audit = a)), "Checks passed", fixed = TRUE)
  expect_equal(resolution_warnings(a), character(0))
})

test_that("the audit: each check", {
  ctx <- resolution_context(rs_prob())
  w <- function(con, c = ctx, ...) paste(vapply(resolution_audit(con, c, ...)$flags, `[[`, "", "text"), collapse = " | ")
  expect_match(w(modifyList(RS_GOOD, list(resolution_type = "a verdict"))), "did not say how far")
  expect_equal(resolution_audit(modifyList(RS_GOOD, list(resolution_type = "Resolved with trade-offs")), ctx)$type, "resolved_with_tradeoffs")
  expect_equal(resolution_audit(list(resolution_type = "Legitimate value disagreement"))$type, "value_disagreement")
  expect_match(w(modifyList(RS_GOOD, list(resolution_type = "resolved"))), "expected a trade-off")
  expect_match(w(RS_GOOD, modifyList(ctx, list(answer_shape = "disagreement"))), "expected a legitimate disagreement")
  expect_match(w(modifyList(RS_GOOD, list(resolution_type = "resolved")), modifyList(ctx, list(answer_shape = "evidence_limited"))), "fully resolved")
  one <- resolution_audit(modifyList(RS_GOOD, list(resolution_type = "underdetermined")), modifyList(ctx, list(answer_shape = "one_answer")))
  expect_equal(one$flags[[1]]$level, "note"); expect_true(one$no_single); expect_length(resolution_warnings(one), 0)
  vd <- RS_GOOD; vd$resolution_type <- "value_disagreement"; vd$minority_report <- ""
  expect_match(w(vd), "minority report is empty")
  ie <- RS_GOOD; ie$resolution_type <- "insufficient_evidence"; ie$open_questions <- list(); ie$future_experiments <- NULL
  expect_match(w(ie), "lists no open question")
  expect_match(w(RS_GOOD, claim_audit = list(premature_critical = "CLM-000003")), "CLM-000003")
  c1 <- RS_GOOD; c1$criteria_assessment <- c1$criteria_assessment[1]
  expect_match(w(c1), "not assessed: Affordable")
  c2 <- RS_GOOD; c2$criteria_assessment <- list(list(verdict = "not met", reason = "a"), list(verdict = "fails", reason = "b"))   # no numbers: by position
  expect_match(w(c2), "not expected to meet any success criterion")
  o1 <- RS_GOOD; o1$required_outputs[[2]]$addressed <- "false"
  expect_match(w(o1), "not covered: Who gains and who loses")
  o2 <- RS_GOOD; o2$decision_matrix <- list()
  expect_match(w(o2), "section that is empty: An options-by-criteria matrix with weights (decision_matrix)", fixed = TRUE)
  expect_match(resolution_html(list(resolution_audit = resolution_audit(o2, ctx))), "Decision matrix (empty)", fixed = TRUE)
  expect_equal(res_where_label("final output and minority_report"), "Final output and Minority report")
  bare <- resolution_audit(list(resolution_type = "resolved"))                           # not from the Problem tab
  expect_length(bare$flags, 0); expect_false(bare$from_problem)
  expect_match(resolution_html(list(resolution_audit = bare)), "Not checked against a Problem tab definition", fixed = TRUE)
})

test_that("the reports and Run Integrity carry it; an old consensus is unchanged", {
  con <- RS_GOOD; con$resolution_type <- "value_disagreement"; con$minority_report <- ""
  con$resolution_audit <- resolution_audit(con, resolution_context(rs_prob()))
  html <- as.character(consensus_html(RS_TEXT, con))
  expect_match(html, "<h5>Resolution</h5>", fixed = TRUE)
  expect_match(html, "Legitimate value disagreement -- no single defensible solution", fixed = TRUE)
  expect_match(html, "The Problem tab expected:", fixed = TRUE)
  txt <- consensus_to_text(con, RS_TEXT)
  expect_match(txt, "## Resolution", fixed = TRUE); expect_match(txt, "WARNING -- A value disagreement", fixed = TRUE)
  expect_true(regexpr("## Resolution", txt) < regexpr("## Consensus", txt))
  f <- .check_resolution(con); expect_equal(f$status, "warn"); expect_match(f$detail, "minority report")
  ok <- RS_GOOD; ok$resolution_audit <- resolution_audit(ok, resolution_context(rs_prob()))
  expect_equal(.check_resolution(ok)$status, "ok")
  old <- list(consensus = "c")
  expect_no_match(as.character(consensus_html(RS_TEXT, old)), "Resolution")
  expect_no_match(consensus_to_text(old, RS_TEXT), "## Resolution")
  expect_null(.check_resolution(old))
  expect_true(any(vapply(run_integrity(list(), consensus = con)$findings, function(x) x$name, "") == "Resolution"))
})

test_that("the app: Use for the debate keeps the context; the consensus is checked against it (testServer)", {
  e <- load_app_env()
  rec <- new.env(); rec$text <- list(); rec$prompts <- character(0)
  assign("updateTextAreaInput", function(session, inputId, label = NULL, value = NULL, ...) { rec$text[[inputId]] <- value; invisible() }, envir = e)
  orig <- get("llm_json", envir = e)
  bad <- RS_GOOD; bad$resolution_type <- "resolved"
  assign("llm_json", function(cfg, provider_id, messages, ...) { rec$prompts <- c(rec$prompts, messages[[1]]$content)
    list(ok = TRUE, provider = provider_id, usage = list(), parsed = bad) }, envir = e)
  withr::defer({ assign("llm_json", orig, envir = e); rm("updateTextAreaInput", envir = e) })
  shiny::testServer(e$server, {
    session$setInputs(topic = "old", problem_details = "", apply_rules_consensus = FALSE, critical_rules = "", use_cache = FALSE, meta_provider = "mistral")
    rv$prob <- rs_prob(); session$flushReact()
    session$setInputs(prob_statement_edit = rv$prob$analysis$statement, prob_use = 1)
    expect_length(rv$prob$used$debate$resolution$criteria, 2)
    expect_length(rv$prob$used$debate$resolution$outputs, 2)
    session$setInputs(topic = rec$text$topic, problem_details = rec$text$problem_details)
    rv$history <- list(list(round = 1, agent = "A", text = "Build in stages."))
    session$setInputs(run_consensus = 1)
    expect_match(tail(rec$prompts, 1), "SUCCESS CRITERIA", fixed = TRUE)
    a <- rv$consensus$resolution_audit
    expect_true(a$from_problem); expect_equal(a$type, "resolved")
    expect_match(paste(resolution_warnings(a), collapse = " "), "expected a trade-off")
    view <- paste(as.character(output$consensus_view$html))
    expect_match(view, "<h5>Resolution</h5>", fixed = TRUE); expect_match(view, "expected a trade-off", fixed = TRUE)
    session$setInputs(topic = "A different question")                                     # not the debate it was sent to
    session$setInputs(run_consensus = 2)
    expect_no_match(tail(rec$prompts, 1), "SUCCESS CRITERIA", fixed = TRUE)
    expect_false(rv$consensus$resolution_audit$from_problem)
  })
})
