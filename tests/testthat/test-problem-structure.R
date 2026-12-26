# The Problem tab's Structure step (R/problem_structure.R; the user's design,
# 2026-12-26): what kind of problem this is, from config/problem_taxonomy.json.
# The models are scripted.

ST_TEXT <- "Should the city build a new reservoir or invest in groundwater recharge?"
ST_BG <- "Rainfall is uncertain; the budget is limited; farmers downstream and city residents compete for water."
ST_ANALYSIS <- list(
  ambiguities = list(), assumptions = list(list(assumption = "Only two options exist", if_false = "Better options are missed", testable = TRUE, test = "List options")),
  symptoms = list("Summer shortages"), underlying_problem = "The city's water supply is unreliable in dry years.",
  scope = list(`in` = list("Municipal supply"), out = list(), constraints = list("Limited capital budget"), stakeholders = list("Residents", "Farmers"),
               time_horizon = "25 years (assumed)", geography = "the city and its basin"),
  success_criteria = list(list(criterion = "Reliable supply", metric = "days of shortage per year", baseline = "30", target = "under 5",
                               timeframe = "by 2035", how_measured = "utility records")),
  precise_statement = "The city's water supply fails residents and farmers in dry years.")
st_prob <- function() { p <- prob_new(ST_TEXT, ST_BG); p$analysis <- prob_clean(ST_ANALYSIS, paste(ST_TEXT, ST_BG)); p }

ST_DRAFT <- list(
  types = list(
    list(id = 5, quote = "a new reservoir or invest in groundwater recharge", why = "Two options presented as the only ones.", implication = "Widen the options first.", confidence = "high", severity = "high"),
    list(id = 1, quote = "reservoir", why = "Different interventions with different benefit profiles.", implication = "Compare on common criteria.", confidence = "medium", severity = "high"),
    list(id = 34, quote = "Rainfall is uncertain", why = "Yields depend on rainfall that cannot be forecast well.", implication = "Use scenarios.", confidence = "high", severity = "high"),
    list(id = 59, quote = "the budget is limited", why = "Capital is scarce.", implication = "Find the best option within it.", confidence = "high", severity = "medium"),
    list(id = 61, quote = "reservoir", why = "argument type", implication = "", confidence = "low", severity = "low"),        # argument stage: left out
    list(id = 999, quote = "reservoir", why = "unknown", implication = "", confidence = "low", severity = "low"),          # not in the taxonomy
    list(id = 49, quote = "invented words", why = "no quote", implication = "", confidence = "low", severity = "low"),     # quote not found
    list(id = 84, quote = "reservoir", why = "ambiguity", implication = "", confidence = "low", severity = "low"),         # handled by Clarify
    list(id = 5, quote = "reservoir", why = "duplicate", implication = "", confidence = "low", severity = "low")),         # duplicate
  difficulty = "Two different interventions, uncertain rainfall and a fixed budget.",
  answer_shape = "trade-off",
  diagnostic_framing = "How can the city keep water supply reliable in dry years?",
  solution_neutral_framing = "How should the city achieve reliable, affordable and sustainable water for residents and farmers over 25 years?")
ST_CRIT <- list(
  missed = list(list(id = 49, quote = "farmers downstream and city residents compete for water", why = "Gains and losses fall on different groups.",
                     implication = "Map winners and losers.", confidence = "medium", severity = "high"),
                list(id = 5, quote = "reservoir", why = "already there", implication = "", confidence = "high", severity = "high")),
  overclaimed = list(list(id = 1, reason = "Both options serve the same goal and can be compared on yield and cost.")),
  framing_objections = list("The diagnostic framing leaves out affordability."))

stub_pst <- function(fail = character(0), env = parent.frame(), where = globalenv(), draft = ST_DRAFT) {
  calls <- new.env(); calls$roles <- character(0); calls$users <- character(0); calls$providers <- character(0)
  orig <- get("llm_json", envir = where)
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) {
    sys <- messages[[1]]$content
    role <- if (grepl("PROBLEM STRUCTURE CHALLENGER", sys)) "challenger" else if (grepl("PROBLEM STRUCTURE", sys)) "drafter" else "other"
    calls$roles <- c(calls$roles, role); calls$users <- c(calls$users, messages[[2]]$content); calls$providers <- c(calls$providers, provider_id)
    if (role %in% fail) return(list(ok = FALSE, error = "HTTP 503", parsed = NULL, provider = provider_id))
    list(ok = TRUE, parsed = switch(role, drafter = draft, challenger = ST_CRIT, NULL), provider = provider_id, model = "m",
         usage = list(prompt_tokens = 100, completion_tokens = 50))
  }, envir = where)
  withr::defer(assign("llm_json", orig, envir = where), envir = env)
  calls
}
ST_ROLES <- list(drafter = list(provider = "mistral", key = "k1"), challenger = list(provider = "deepseek", key = "k2"))

test_that("the taxonomy: 100 types in 14 families, every family and method known, problem-stage types only", {
  expect_length(CFG$problem_taxonomy$types, 100)
  expect_length(CFG$problem_taxonomy$families, 14)
  expect_equal(pst_taxonomy_problems(CFG), character(0))
  ids <- vapply(pst_types(CFG), function(t) as.integer(t$id), 0L)
  expect_true(all(c(1L, 5L, 34L, 59L, 100L) %in% ids))
  expect_false(any(c(27L, 61L, 65L, 87L, 90L) %in% ids))               # argument and evidence types: seen only in the debate
  expect_false(84L %in% ids)                                          # Ambiguity: Clarify covers it
  bad <- CFG; bad$problem_taxonomy$types[[1]]$family <- "Z"; bad$problem_taxonomy$types[[2]]$methods <- list("nope")
  bad$problem_taxonomy$types[[3]]$id <- 4
  pr <- pst_taxonomy_problems(bad)
  expect_true(any(grepl("unknown family", pr))); expect_true(any(grepl("unknown method", pr))); expect_true(any(grepl("Duplicate", pr)))
  expect_match(pst_taxonomy_problems(list()), "No problem taxonomy")
  # every argument/evidence-only type points to the debate's or the auditor's method
  for (t in CFG$problem_taxonomy$types) if (!("problem" %in% unlist(t$stages)))
    expect_true(any(unlist(t$methods) %in% c("argument_check", "evidence_grading", "measurement_review")), info = t$name)
})

test_that("diagnose and challenge: the checks keep only quoted problem-stage types; a dispute marks, never removes", {
  calls <- stub_pst()
  p <- pst_diagnose(st_prob(), CFG, ST_ROLES)
  expect_null(p$structure_error); expect_true(pst_present(p))
  expect_equal(calls$roles, c("drafter", "challenger")); expect_equal(calls$providers, c("mistral", "deepseek"))
  s <- p$structure
  expect_equal(vapply(s$types, `[[`, 0L, "id"), c(5L, 1L, 34L, 59L, 49L))
  expect_equal(s$types[[5]]$source, "challenger")
  expect_match(s$types[[2]]$dispute, "same goal"); expect_equal(s$types[[2]]$status, "suspected")
  expect_true(all(vapply(s$types, `[[`, "", "status") == "suspected"))
  expect_true(any(grepl("not in the taxonomy", s$notes))); expect_true(any(grepl("once the debate runs", s$notes)))
  expect_true(any(grepl("quoted words are not", s$notes))); expect_true(any(grepl("leaves out affordability", s$notes)))
  expect_equal(s$answer_shape, "trade_off")
  expect_equal(s$framings$original, ST_TEXT); expect_match(s$framings$solution_neutral, "reliable, affordable")
  # the prompt lists only the problem-stage types and carries the definition
  expect_match(calls$users[1], "5. False Dichotomy", fixed = TRUE)
  expect_false(grepl("61. False Analogy", calls$users[1], fixed = TRUE)); expect_false(grepl("84. Ambiguity", calls$users[1], fixed = TRUE))
  expect_match(calls$users[1], "Underlying problem: The city's water supply", fixed = TRUE)
  expect_match(calls$users[2], "DIAGNOSIS:", fixed = TRUE)
  expect_equal(vapply(s$usage, `[[`, "", "call_type"), c("structure: drafter", "structure: challenger"))
  expect_equal(s$roles$challenger$provider, "deepseek")
  expect_null(p$roles$drafter)                                         # the analysis' own roles are untouched
})

test_that("methods: scored from the types not rejected, confirmed ones weighted up", {
  calls <- stub_pst()
  s <- pst_diagnose(st_prob(), CFG, ST_ROLES)$structure
  # Apples and Oranges is disputed: its comparability check counts for half (2.1 x 0.5) and falls behind
  expect_equal(vapply(s$methods, `[[`, "", "id")[1:3], c("reframing", "robust_decision", "stakeholder"))
  expect_equal(s$methods[[1]]$because, "False Dichotomy")
  cmp <- function(st) Filter(function(m) m$id == "comparability", st$methods)[[1]]$score
  expect_equal(cmp(s), 1.05); expect_equal(cmp(pst_set_status(s, 2, "confirmed", CFG)), 3.15)   # confirmed: the dispute no longer discounts it
  s2 <- pst_set_status(s, 1, "rejected", CFG)                          # False Dichotomy rejected
  expect_false("reframing" %in% vapply(s2$methods, `[[`, "", "id"))
  s3 <- pst_set_status(s2, 4, "confirmed", CFG)                        # the budget confirmed: optimisation 2 x 1.5 = 3
  expect_equal(vapply(s3$methods, `[[`, "", "id")[1:2], c("robust_decision", "optimisation"))
  expect_equal(pst_set_status(s3, 99, "confirmed", CFG), s3); expect_equal(pst_set_status(s3, 1, "maybe", CFG), s3)
  rej <- s; for (k in seq_along(rej$types)) rej <- pst_set_status(rej, k, "rejected", CFG)
  expect_length(rej$methods, 0)
  s4 <- pst_add_type(s, CFG, 96)                                       # Constraint Conflict, added by the user
  expect_equal(s4$types[[6]]$source, "you"); expect_equal(s4$types[[6]]$status, "confirmed")
  expect_identical(pst_add_type(s4, CFG, 96), s4); expect_identical(pst_add_type(s4, CFG, 12345), s4)
})

test_that("failures: a failed diagnosis keeps the old structure; a failed challenge leaves it unchallenged", {
  stub_pst(fail = "drafter")
  old <- st_prob(); old$structure <- list(ok = TRUE, types = list(), marker = "old")
  p <- pst_diagnose(old, CFG, ST_ROLES)
  expect_match(p$structure_error, "unusable"); expect_equal(p$structure$marker, "old")
  expect_match(pst_diagnose(prob_new(ST_TEXT), CFG, ST_ROLES)$structure_error, "Analyse the problem first")
  stub_pst(fail = "challenger")
  p <- pst_diagnose(st_prob(), CFG, ST_ROLES)
  expect_true(pst_present(p)); expect_length(p$structure$types, 4)
  expect_true(any(grepl("not challenged", p$structure$notes)))
  expect_match(pst_diagnose(st_prob(), list(problem_taxonomy = list()), ST_ROLES)$structure_error, "No problem taxonomy")
})

test_that("framing flags, the out-of-date mark and the report section", {
  expect_true(any(grepl("may name a solution", pst_framing_flags(list(diagnostic = "x", solution_neutral = "The city should build a dam.")))))
  expect_true(any(grepl("no diagnostic framing", pst_framing_flags(list(diagnostic = "", solution_neutral = "x")))))
  stub_pst()
  p <- pst_diagnose(st_prob(), CFG, ST_ROLES)
  expect_false(pst_stale(p))
  p$analysis$criteria[[1]]$target <- "under 3"; expect_false(pst_stale(p))        # a table edit is not a new problem
  p$analysis$underlying_problem <- "Demand outgrows supply."; expect_true(pst_stale(p))
  p$structure <- pst_set_status(p$structure, 4, "rejected", CFG)
  h <- pst_html(p)
  expect_match(h, "<h3>Problem structure</h3>", fixed = TRUE); expect_match(h, "False Dichotomy", fixed = TRUE)
  expect_match(h, "Disputed by the challenger", fixed = TRUE); expect_match(h, "Primary: Problem reframing", fixed = TRUE)
  expect_match(h, "Considered and rejected by you: Resource-Constrained Optimisation", fixed = TRUE)
  expect_match(h, "Solution-neutral:</b> How should the city", fixed = TRUE)
  expect_match(h, "has changed since this was diagnosed", fixed = TRUE)
  expect_match(h, "A choice among trade-offs", fixed = TRUE)
  expect_match(prob_html(p), "<h3>Problem structure</h3>", fixed = TRUE)          # in the Problem report
  expect_equal(pst_html(st_prob()), "")                                           # none yet: no section
  expect_false(grepl("$", h, fixed = TRUE))                                        # no cost in the report
})

test_that("the tab: diagnose in the background, decide, add a type, use a framing, keep it with the record", {
  e <- load_app_env()
  calls <- stub_pst(where = e)
  rec <- new.env(); rec$text <- list()
  assign("updateTextAreaInput", function(session, inputId, label = NULL, value = NULL, ...) { rec$text[[inputId]] <- value; invisible() }, envir = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = ST_TEXT, prob_background = ST_BG, prob_drafter = "mistral", prob_challenger = "deepseek", language = "")
    expect_match(paste(as.character(output$pst_estimate$html)), "Analyse the problem first")
    session$setInputs(pst_run = 1); expect_length(calls$roles, 0)                  # nothing to diagnose yet
    rv$prob <- st_prob(); session$flushReact()
    expect_match(paste(as.character(output$pst_estimate$html)), "2 AI calls")
    session$setInputs(pst_run = 2)
    expect_equal(calls$roles, c("drafter", "challenger"))
    expect_true(pst_present(rv$prob)); expect_equal(rv$prob$structure$cost$calls, 2)
    v <- paste(as.character(output$pst_view$html))
    expect_match(v, "False Dichotomy", fixed = TRUE); expect_match(v, "Disputed by the challenger", fixed = TRUE)
    expect_match(paste(as.character(output$pst_methods_ui$html)), "Primary: Problem reframing", fixed = TRUE)
    session$setInputs(pst_status_1 = "rejected")
    expect_equal(rv$prob$structure$types[[1]]$status, "rejected")
    expect_false(grepl("Problem reframing", paste(as.character(output$pst_methods_ui$html)), fixed = TRUE))
    session$setInputs(pst_add_id = "96", pst_add = 1)
    expect_equal(tail(rv$prob$structure$types, 1)[[1]]$id, 96L)
    session$setInputs(pst_use_neutral = 1)
    expect_match(rec$text$prob_statement_edit, "^How should the city achieve")
    expect_match(rv$prob$analysis$statement, "^How should the city achieve")
    expect_match(prob_report_html(rv$prob), "Problem structure", fixed = TRUE)
    expect_false(is.null(session_state()$prob$structure))                          # saved with the debate
  })
})
