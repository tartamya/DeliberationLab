# The dimension coverage check (the user's request, 1 Jan 2027; R/dimension_coverage.R):
# each dimension's share of the debate's attention (a word count), who gave it that
# attention, and for a one-expert-per-dimension panel whether each lead gave its own
# dimension more than an even share. No AI call.

DC_D <- function(n, why = "") list(name = n, importance = 0.7, why = why)
DC_T <- function(agent, text, round = 1L, ok = TRUE) list(round = round, agent = agent, text = text, ok = ok)
DC_DIMS <- list(DC_D("Economics"), DC_D("Safety & Risk"), DC_D("Ethics"), DC_D("Law & Regulation"))
DC_HIST <- list(
  DC_T("Econ", "The economic case is strong: costs fall, and the economics favour it."),
  DC_T("Risk", "The safety record is good, and the risk of harm is low; the known harms are small."),
  DC_T("Econ", "Incentives matter: the market rewards early adopters, so the economics are sound."),
  DC_T("Risk", "Tail risks and the safety of patients need a trial before any rollout."),
  DC_T("Ethic", "Costs again: the economics of scale are what count here, and the market agrees."),   # the Ethics lead talks money
  DC_T("Ethic", "[ERROR: HTTP 503]", ok = FALSE),                                                  # failed turns do not count
  DC_T("Law", "Is it legal? The law and the regulation are clear, and the economics do not change that."))
DC_AG <- list(list(name = "Econ", dimension = "Economics"), list(name = "Risk", dimension = "Safety & Risk"),
              list(name = "Ethic", dimension = "Ethics"), list(name = "Law", dimension = "Law & Regulation"))

test_that("keywords: the dimension's own name (short words too) and the words that describe it", {
  k <- dc_keywords(DC_D("Law & Regulation"), CFG)
  expect_setequal(k$strong, c("law", "regula"))
  expect_true(length(k$desc) > 0); expect_false(any(k$strong %in% k$desc))
  k2 <- dc_keywords(DC_D("Patient Autonomy", why = "Whether patients keep control over consent"), CFG)   # not in config: the planner's reason
  expect_true("consen" %in% k2$desc)
  expect_equal(.dc_tokens("Harms, costs and the LAW"), c("harm", "cost", "law"))     # plurals dropped, repeats kept, stopwords out
  expect_equal(.dc_score(c("law", "law", "regula", "legal"), k), 2 * 3 + sum("legal" %in% k$desc))
})

test_that("shares: each turn's attention split between the dimensions, averaged over the turns", {
  cv <- dimension_coverage(DC_HIST, DC_DIMS, DC_AG, CFG)
  expect_equal(cv$n_turns, 6); expect_equal(cv$even, 0.25)
  expect_equal(sum(vapply(cv$rows, `[[`, 0, "share")), 1, tolerance = 1e-9)          # every turn here marks some dimension
  r <- setNames(cv$rows, vapply(cv$rows, `[[`, "", "name"))
  expect_equal(cv$rows[[1]]$name, "Economics")                                        # sorted by share
  expect_equal(r$Economics$status, "covered"); expect_gt(r$Economics$focus_turns, 2)
  expect_equal(names(r$Economics$by)[1], "Econ"); expect_equal(sum(r$Economics$by), 1, tolerance = 1e-9)
  expect_equal(r$Ethics$share, 0); expect_equal(r$Ethics$status, "hardly discussed")
  expect_true(r$Ethics$owner_quiet); expect_equal(r$Ethics$owner_share, 0)           # its lead spoke, but not on it
  expect_false(r$Economics$owner_quiet); expect_false(r$`Safety & Risk`$owner_quiet)
  p <- dc_problems(cv)
  expect_true(any(grepl("^Ethics: hardly discussed \\(0% of the debate; an even share is 25%\\)", p)))
  expect_true(any(grepl("Ethics's lead Ethic gave it 0% of its own turns", p, fixed = TRUE)))
  expect_true(cv$owners)
})

test_that("little attention sits between hardly discussed and covered", {
  h <- c(lapply(1:9, function(i) DC_T("A", "economics costs market")), list(DC_T("B", "economics and some safety risk")))
  cv <- dimension_coverage(h, list(DC_D("Economics"), DC_D("Safety & Risk")), list(), CFG)
  r <- setNames(cv$rows, vapply(cv$rows, `[[`, "", "name"))
  expect_equal(r$`Safety & Risk`$status, "little attention")                          # about 6% against an even 50%
  expect_false(cv$owners)
})

test_that("only ticked dimensions count; nothing to say without turns or dimensions", {
  cv <- dimension_coverage(DC_HIST, DC_DIMS, DC_AG, CFG, active = c("Economics", "Safety & Risk"))
  expect_setequal(vapply(cv$rows, `[[`, "", "name"), c("Economics", "Safety & Risk")); expect_equal(cv$even, 0.5)
  expect_null(dimension_coverage(list(), DC_DIMS, DC_AG, CFG))
  expect_null(dimension_coverage(DC_HIST, list(), DC_AG, CFG))
  expect_null(dimension_coverage(DC_HIST, DC_DIMS, DC_AG, CFG, active = character(0)))
  free <- dimension_coverage(DC_HIST, DC_DIMS, list(list(name = "Econ")), CFG)          # no owners: no owner column
  expect_false(free$owners); expect_false(grepl("Leads on it", as.character(coverage_html(free)), fixed = TRUE))
  blank <- dimension_coverage(list(DC_T("A", "Nothing relevant was said at all.")), DC_DIMS, list(), CFG)   # no marks: no attention, no crash
  expect_true(all(vapply(blank$rows, `[[`, 0, "share") == 0))
})

test_that("Run Integrity: a warning naming the gaps, or ok when every dimension got a fair share", {
  plan <- list(dimensions = DC_DIMS)
  ri <- run_integrity(DC_HIST, DC_AG, CFG, plan = plan)
  f <- Filter(function(x) x$name == "Dimension coverage", ri$findings)[[1]]
  expect_equal(f$status, "warn"); expect_match(f$detail, "Ethics: hardly discussed", fixed = TRUE); expect_match(f$detail, "word count", fixed = TRUE)
  ok <- run_integrity(DC_HIST, DC_AG, CFG, plan = plan, settings = list(active_dimensions = c("Economics", "Safety & Risk")))
  f2 <- Filter(function(x) x$name == "Dimension coverage", ok$findings)[[1]]
  expect_equal(f2$status, "ok"); expect_match(f2$detail, "each taken up by its lead", fixed = TRUE)
  expect_false(any(vapply(run_integrity(DC_HIST, DC_AG, CFG)$findings, function(x) x$name == "Dimension coverage", logical(1))))   # no plan: no check
})

test_that("the table and the report: on screen, in the text and in the PDF's HTML", {
  cv <- dimension_coverage(DC_HIST, DC_DIMS, DC_AG, CFG)
  h <- as.character(coverage_html(cv))
  expect_match(h, "Dimension coverage", fixed = TRUE); expect_match(h, "Leads on it", fixed = TRUE)
  expect_match(h, "the dashed line is an even share (25%)", fixed = TRUE)
  expect_match(h, "(0% of its turns)", fixed = TRUE); expect_match(h, "A word count, not a judgement", fixed = TRUE)
  tx <- coverage_text(cv)
  expect_match(tx, "HARDLY DISCUSSED  Ethics", fixed = TRUE); expect_match(tx, "lead: Ethic (seldom on it)", fixed = TRUE)
  con <- list(summary = "s")
  expect_match(consensus_to_text(con, "t", coverage = cv), "DIMENSION COVERAGE", fixed = TRUE)
  expect_false(grepl("DIMENSION COVERAGE", consensus_to_text(con, "t"), fixed = TRUE))
  expect_match(consensus_html("t", con, coverage = cv), "Dimension coverage", fixed = TRUE)
})

test_that("the Consensus page shows the coverage, for the ticked dimensions (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    rv$plan <- list(dimensions = DC_DIMS, experts = list(), panel = "dimensions")
    rv$agents <- DC_AG; rv$history <- DC_HIST; session$flushReact()
    expect_match(paste(as.character(output$dimension_coverage_card$html)), "Ethics", fixed = TRUE)
    expect_equal(length(dcov()$rows), 4)
    invisible(output$dimensions_view)
    session$setInputs(active_dimensions = c("Economics", "Safety & Risk", "Ethics", "Law & Regulation"))
    session$setInputs(active_dimensions = c("Economics", "Ethics"))                   # the debate ran with two
    expect_setequal(vapply(dcov()$rows, `[[`, "", "name"), c("Economics", "Ethics"))
  })
})

# ---- the AI judgement --------------------------------------------------------------------
DJ_REPLY <- list(
  dimensions = list(
    list(name = "economics", verdict = "Substantial", by = list(list(participant = "econ", depth = "substantial"), list(participant = "Law", depth = "passing"),
                                                             list(participant = "Nobody", depth = "substantial")),
         quote = "\u201cthe economics are sound\u201d", missing = ""),                      # quote differs in case and punctuation only
    list(name = "Safety & Risk", verdict = "passing", by = list(list(participant = "Risk", depth = "passing")),
         quote = "safety is guaranteed by design", missing = "No harm data."),                # a quote not in the debate
    list(name = "Ethics", verdict = "absent", by = list(list(participant = "Ethic", depth = "passing")), quote = "", missing = "Fairness was never raised."),
    list(name = "Astrology", verdict = "substantial", by = list(), quote = "", missing = "")),
  overall = "The debate was mostly about money.")

test_that("the judge's prompt: the dimensions with their leads, the levels, and the debate (long turns cut)", {
  m <- dj_messages("AI triage", DC_DIMS, DC_AG, DC_HIST)[[1]]$content
  expect_match(m, "- Ethics (lead: Ethic)", fixed = TRUE)
  expect_match(m, "substantial: at least one participant made an argument specific to this dimension", fixed = TRUE)
  expect_match(m, "[Round 1] Econ: The economic case is strong", fixed = TRUE)
  expect_false(grepl("HTTP 503", m, fixed = TRUE))                                     # failed turns are not sent
  long <- c(DC_HIST, lapply(1:100, function(i) DC_T("Econ", strrep("economics ", 400))))
  expect_match(dj_messages("t", DC_DIMS, DC_AG, long)[[1]]$content, "long turns are cut, marked [...]", fixed = TRUE)
  expect_equal(.dj_level("Substantive"), "substantial"); expect_equal(.dj_level("only briefly mentioned"), "passing")
  expect_equal(.dj_level("Not addressed"), "absent"); expect_equal(.dj_level("maybe"), "")
  est <- dj_estimate(CFG, "mistral", NULL, "t", DC_DIMS, DC_AG, DC_HIST)
  expect_gt(est$tokens_in, 100); expect_true(is.numeric(est$usd))
})

test_that("the reply is checked: known dimensions and participants only, real quotes only", {
  j <- dj_validate(DJ_REPLY, DC_DIMS, DC_HIST)
  r <- setNames(j$rows, vapply(j$rows, `[[`, "", "name"))
  expect_equal(r$Economics$verdict, "substantial")
  expect_equal(r$Economics$by, c(Econ = "substantial", Law = "passing"))               # case fixed, "Nobody" dropped
  expect_equal(r$Economics$quote, "the economics are sound")                           # found in the debate
  expect_equal(r$`Safety & Risk`$quote, ""); expect_equal(j$quotes_dropped, 1L)         # invented: left out
  expect_equal(r$Ethics$verdict, "absent"); expect_length(r$Ethics$by, 0)               # absent: no one addressed it
  expect_equal(r$`Law & Regulation`$verdict, "")                                       # not in the reply: not judged
  expect_equal(j$unknown, 1L); expect_equal(j$overall, "The debate was mostly about money.")
})

test_that("the judgement belongs to one state of the debate; its problems replace the word count's", {
  cv <- dimension_coverage(DC_HIST, DC_DIMS, DC_AG, CFG)
  j <- dj_validate(DJ_REPLY, DC_DIMS, DC_HIST); j$n_turns <- 6L; j$dims <- vapply(DC_DIMS, `[[`, "", "name"); j$debate_id <- "d1"
  j$by_model <- "mistral / m"; j$at <- Sys.time(); j$cut <- FALSE
  expect_true(dj_current(j, cv, "d1")); expect_false(dj_current(j, cv, "d2"))
  expect_false(dj_current(j, dimension_coverage(c(DC_HIST, list(DC_T("Law", "more law"))), DC_DIMS, DC_AG, CFG)))   # a later turn: stale
  expect_false(dj_current(j, dimension_coverage(DC_HIST, DC_DIMS, DC_AG, CFG, active = c("Economics", "Ethics"))))  # other dimensions: stale
  cj <- dc_attach_judge(cv, j, "d1"); expect_false(is.null(cj$judge)); expect_null(dc_attach_judge(cv, j, "d2")$judge)
  p <- dc_problems(cj)
  expect_true("Safety & Risk: touched in passing (AI judgement)" %in% p)
  expect_true("Ethics: not addressed (AI judgement)" %in% p)
  expect_true("Law & Regulation: not judged (AI judgement)" %in% p)
  expect_false(any(grepl("word count|hardly discussed", p)))
  expect_false(any(grepl("Economics's lead", p, fixed = TRUE)))                        # its lead argued it
  h <- as.character(coverage_html(cj))
  expect_match(h, "AI judgement", fixed = TRUE); expect_match(h, "argued substantially", fixed = TRUE)
  expect_match(h, "Still lacks: Fairness was never raised.", fixed = TRUE)
  expect_match(h, "1 quote(s) not found in the debate were left out", fixed = TRUE)
  tx <- coverage_text(cj)
  expect_match(tx, "AI JUDGEMENT (mistral / m)", fixed = TRUE); expect_match(tx, "\"the economics are sound\"", fixed = TRUE)
  ri <- run_integrity(DC_HIST, DC_AG, CFG, plan = list(dimensions = DC_DIMS), settings = list(dim_judge = j))
  f <- Filter(function(x) x$name == "Dimension coverage", ri$findings)[[1]]
  expect_equal(f$status, "warn"); expect_match(f$detail, "Ethics: not addressed (AI judgement)", fixed = TRUE)
})

test_that("dimension_judge: one call, checked and stamped; a failure says why", {
  e <- load_app_env(); orig <- e$llm_json; seen <- new.env()
  assign("llm_json", function(cfg, provider_id, messages, api_key, ..., required = NULL) { seen$required <- required
    list(ok = TRUE, parsed = DJ_REPLY, provider = provider_id, model = "m", usage = list(prompt_tokens = 900, completion_tokens = 200)) }, envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  r <- e$dimension_judge(CFG, "t", DC_DIMS, DC_AG, DC_HIST, "mistral", "k", debate_id = "d1")
  expect_true(r$ok); expect_equal(seen$required, "dimensions")
  expect_equal(r$judgement$n_turns, 6L); expect_equal(r$judgement$debate_id, "d1"); expect_equal(r$judgement$by_model, "mistral / m")
  expect_false(e$dimension_judge(CFG, "t", list(), DC_AG, DC_HIST, "mistral", "k")$ok)
  assign("llm_json", function(...) list(ok = FALSE, error = "HTTP 503"), envir = e)
  f <- e$dimension_judge(CFG, "t", DC_DIMS, DC_AG, DC_HIST, "mistral", "k")
  expect_false(f$ok); expect_equal(f$error, "HTTP 503")
})

test_that("the button: judged on request, shown in the table, logged on the meter, stale after a new turn (testServer)", {
  e <- load_app_env(); orig <- e$llm_json; calls <- new.env(); calls$n <- 0L
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) { calls$n <- calls$n + 1L
    list(ok = TRUE, parsed = DJ_REPLY, provider = provider_id, model = "m", usage = list(prompt_tokens = 900, completion_tokens = 200)) }, envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    session$setInputs(meta_provider = "mistral", topic = "AI triage", use_cache = FALSE)
    rv$plan <- list(dimensions = DC_DIMS, experts = list(), panel = "dimensions")
    rv$agents <- DC_AG; rv$history <- DC_HIST; session$flushReact()
    expect_match(paste(as.character(output$dim_judge_box$html)), "Judge coverage with AI", fixed = TRUE)
    expect_equal(calls$n, 0L)                                                           # nothing is sent until asked
    session$setInputs(dim_judge_run = 1)
    expect_equal(calls$n, 1L); expect_false(is.null(rv$dim_judge))
    expect_match(paste(as.character(output$dimension_coverage_card$html)), "argued substantially", fixed = TRUE)
    expect_match(paste(as.character(output$dim_judge_box$html)), "Judge again", fixed = TRUE)
    expect_true(any(vapply(rv$usage_log, function(u) identical(u$call_type, "coverage judgement"), NA)))
    expect_false(is.null(dcov()$judge))
    rv$history <- c(rv$history, list(DC_T("Law", "The law is clear.", round = 2L))); session$flushReact()
    expect_null(dcov()$judge)                                                           # stale: not shown as current
    expect_match(paste(as.character(output$dim_judge_box$html)), "earlier state of this debate", fixed = TRUE)
  })
})

test_that("quotes: verbatim or one word short are kept; paraphrases and short near-misses are not", {
  body <- .dj_norm_text("Incumbent kerosene/diesel cold chains carry documented temperature excursions, fuel stockouts, absent monitoring, and silent potency loss.")
  expect_true(.dj_quote_ok("incumbent KEROSENE diesel cold chains carry documented temperature excursions", body))          # case and punctuation
  expect_true(.dj_quote_ok("Incumbent kerosene/diesel cold chains carry documented temperature excursions, fuel stockouts, absent monitoring, silent potency loss.", body))  # one word dropped
  expect_false(.dj_quote_ok("Old fuel-based cold chains often fail: fridges warm up and vaccines quietly lose potency.", body))   # a paraphrase
  expect_false(.dj_quote_ok("silent potency gain", body))                                                  # short: exact or nothing
})
