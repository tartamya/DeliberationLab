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
  solution_neutral_framing = "How should the city achieve reliable, affordable and sustainable water for residents and farmers over 25 years?",
  task_kind = "strategic_decision", task_kind_why = "A long-lived infrastructure choice.")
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
  s <- pst_set_task_kind(pst_diagnose(st_prob(), CFG, ST_ROLES)$structure, CFG, "")   # the types alone (the task kind: next test)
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
  expect_match(h, "Disputed by the challenger", fixed = TRUE); expect_match(h, "Primary: Scenario and robust decision analysis", fixed = TRUE)
  expect_match(h, "Kind of task:</b> Strategic decision", fixed = TRUE); expect_match(h, "Debate settings it suits: Delphi mode", fixed = TRUE)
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
    mu <- paste(as.character(output$pst_methods_ui$html))
    expect_match(mu, "Primary: Scenario and robust decision analysis", fixed = TRUE); expect_match(mu, "Secondary: Problem reframing", fixed = TRUE)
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

test_that("phase 2: task kinds and method settings in the taxonomy fit the app's configuration", {
  tk <- pst_task_kinds(CFG); expect_length(tk, 12)
  expect_true(all(c("unknown_cause", "strategic_decision", "forecasting", "conceptual") %in% vapply(tk, `[[`, "", "id")))
  for (m in CFG$problem_taxonomy$methods) {
    if (identical(m$id, "argument_check")) { expect_null(m$mode); next }
    expect_true(m$mode %in% cfg_names(CFG$debate_modes), info = m$id)
    expect_true(m$objective %in% cfg_names(CFG$objectives), info = m$id)
    expect_true(nzchar(m$output %||% ""), info = m$id)
    v <- validate_structure(list(mode = m$mode, objective = m$objective), CFG)
    expect_equal(v$structure_note, "", info = m$id)                                   # coherent with the app's own rules
    expect_equal(v$panel, if (m$mode == "Adversarial Scrutiny") "five_role" else "free", info = m$id)
  }
  bad <- CFG; bad$problem_taxonomy$task_kinds[[1]]$methods <- list("nope")
  expect_true(any(grepl("Task kind unknown_cause: unknown method", pst_taxonomy_problems(bad))))
})

test_that("phase 2: the task kind, the chosen primary method and the settings it suits", {
  stub_pst()
  s <- pst_diagnose(st_prob(), CFG, ST_ROLES)$structure
  expect_equal(s$task_kind, "strategic_decision"); expect_equal(s$task_kind_name, "Strategic decision")
  ids <- vapply(s$methods, `[[`, "", "id")
  expect_equal(ids[1:3], c("robust_decision", "reframing", "mcda"))               # the task adds 3 to its first method, 1.8 to the others
  expect_true("the task: Strategic decision" %in% s$methods[[1]]$because)
  ap <- s$approach
  expect_equal(ap$primary$id, "robust_decision"); expect_false(ap$chosen)
  expect_equal(vapply(ap$secondary, `[[`, "", "id"), c("reframing", "mcda"))
  expect_equal(ap$settings$mode, "Delphi"); expect_equal(ap$settings$objective, "Risk Analysis"); expect_equal(ap$settings$panel, "free")
  expect_match(ap$primary$output, "scenarios considered")
  c1 <- pst_set_primary(s, CFG, "causal")                                          # chosen by the user, though nothing scored it
  expect_true(c1$approach$chosen); expect_equal(c1$approach$primary$id, "causal"); expect_equal(c1$approach$primary$because, "your choice")
  expect_equal(c1$approach$settings$mode, "Adversarial Scrutiny"); expect_equal(c1$approach$settings$panel, "five_role")
  expect_equal(vapply(c1$approach$secondary, `[[`, "", "id"), c("robust_decision", "reframing"))
  expect_equal(pst_set_primary(s, CFG, "reframing")$approach$secondary[[1]]$id, "robust_decision")
  expect_equal(pst_set_primary(s, CFG, "argument_check")$primary, ""); expect_equal(pst_set_primary(s, CFG, "nope")$primary, "")
  f <- pst_set_task_kind(s, CFG, "forecasting")
  expect_equal(f$approach$primary$id, "delphi_forecast"); expect_true(f$approach$by_task)   # the kind of task leads (the user's report, 2026-12-26)
  expect_equal(f$task_kind_why, "Chosen by you."); expect_equal(pst_set_task_kind(f, CFG, "strategic_decision")$task_kind_why, "A long-lived infrastructure choice.")
  expect_equal(pst_set_task_kind(s, CFG, "nope")$task_kind, "")
  d2 <- ST_DRAFT; d2$task_kind <- "astrology"
  stub_pst(draft = d2)
  s2 <- pst_diagnose(st_prob(), CFG, ST_ROLES)$structure
  expect_equal(s2$task_kind, ""); expect_true(any(grepl("task kind 'astrology' is not in the list", s2$notes)))
})

test_that("phase 2: what the debate is sent -- confirmed and undisputed types, the approach; nothing when out of date", {
  stub_pst()
  p <- pst_diagnose(st_prob(), CFG, ST_ROLES)
  t <- pst_debate_text(p)
  expect_match(t, "^PROBLEM STRUCTURE"); expect_match(t, "Kind of task: Strategic decision", fixed = TRUE)
  expect_match(t, "- False Dichotomy (suspected): Widen the options first.", fixed = TRUE)
  expect_false(grepl("Apples and Oranges", t, fixed = TRUE))                          # disputed and not confirmed
  expect_match(t, "Primary method: Scenario and robust decision analysis", fixed = TRUE)
  expect_match(t, "The final synthesis must state: the scenarios considered", fixed = TRUE)
  expect_match(t, "more than one defensible answer", fixed = TRUE)                    # a trade-off was expected
  p$structure <- pst_set_status(p$structure, 2, "confirmed", CFG)
  p$structure <- pst_set_status(p$structure, 1, "rejected", CFG)
  t2 <- pst_debate_text(p)
  expect_match(t2, "- Apples and Oranges (confirmed)", fixed = TRUE); expect_false(grepl("False Dichotomy", t2, fixed = TRUE))
  pd <- prob_problem_details(p, "")
  expect_match(pd, "PROBLEM DEFINITION \\(agreed on the Problem tab.*PROBLEM STRUCTURE.*ANALYTICAL APPROACH")
  expect_equal(sum(gregexpr("PROBLEM STRUCTURE", prob_problem_details(p, pd), fixed = TRUE)[[1]] > 0), 1)   # sent again: replaced, not repeated
  # the Planner's copy goes out of date when the structure changes; the other modules' copies do not
  p <- prob_mark_used(prob_mark_used(p, "debate"), "invention")
  p$structure <- pst_set_status(p$structure, 3, "rejected", CFG)
  expect_equal(prob_use_state(p, "debate"), "changed"); expect_equal(prob_use_state(p, "invention"), "current")
  # out of date: nothing is sent
  p$analysis$underlying_problem <- "Demand outgrows supply."
  expect_equal(pst_debate_text(p), ""); expect_false(grepl("PROBLEM STRUCTURE", prob_problem_details(p, ""), fixed = TRUE))
  # a definition used before the Structure step keeps its state
  q <- st_prob(); expect_equal(prob_signature(q, "debate"), digest::digest(.prob_for_json(q$analysis)))
})

test_that("phase 2, the tab: choose the kind of task and the method, send it, apply the settings on the Planner tab", {
  e <- load_app_env()
  stub_pst(where = e)
  rec <- new.env(); rec$text <- list(); rec$sel <- list()
  assign("updateTextAreaInput", function(session, inputId, label = NULL, value = NULL, ...) { rec$text[[inputId]] <- value; invisible() }, envir = e)
  assign("updateSelectInput", function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) { if (!is.null(selected)) rec$sel[[inputId]] <- selected; invisible() }, envir = e)
  assign("updateRadioButtons", function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) { rec$sel[[inputId]] <- selected; invisible() }, envir = e)
  withr::defer({ rm("updateSelectInput", "updateRadioButtons", envir = e) })
  shiny::testServer(e$server, {
    session$setInputs(prob_text = ST_TEXT, prob_background = ST_BG, prob_drafter = "mistral", prob_challenger = "deepseek", language = "",
                      topic = "old", problem_details = "", mode = "Panel Discussion", moderator = "Neutral", objective = "Truth Seeking", panel_design = "five_role")
    rv$prob <- st_prob(); session$flushReact()
    session$setInputs(pst_run = 1)
    expect_match(paste(as.character(output$pst_view$html)), "Kind of task", fixed = TRUE)
    session$setInputs(pst_task_kind = "forecasting")
    expect_equal(rv$prob$structure$task_kind, "forecasting")
    session$setInputs(pst_primary = "causal")
    expect_equal(rv$prob$structure$approach$primary$id, "causal")
    mu <- paste(as.character(output$pst_methods_ui$html))
    expect_match(mu, "primary method chosen by you", fixed = TRUE); expect_match(mu, "Adversarial Scrutiny mode", fixed = TRUE)
    session$setInputs(prob_statement_edit = rv$prob$analysis$statement, prob_use = 1)
    expect_match(rec$text$problem_details, "ANALYTICAL APPROACH
Primary method: Causal analysis", fixed = TRUE)
    session$setInputs(topic = rec$text$topic)
    note <- paste(as.character(output$pst_planner_note$html))
    expect_match(note, "Approach from the Problem tab", fixed = TRUE); expect_match(note, "Apply these settings", fixed = TRUE)
    session$setInputs(pst_apply_settings = 1)
    expect_equal(rec$sel$mode, "Adversarial Scrutiny"); expect_equal(rec$sel$panel_design, "five_role"); expect_equal(rec$sel$objective, "Truth Seeking")
    session$setInputs(mode = rec$sel$mode, moderator = rec$sel$moderator, objective = rec$sel$objective, panel_design = rec$sel$panel_design)
    expect_match(paste(as.character(output$pst_planner_note$html)), "Your settings match", fixed = TRUE)
    session$setInputs(pst_status_1 = "confirmed")                                         # changed after it was sent
    expect_match(paste(as.character(output$prob_use_status$html)), "has changed since it was sent", fixed = TRUE)
  })
})

test_that("the kind of task leads the primary method; a change says what it did", {
  stub_pst(); s <- pst_set_task_kind(pst_diagnose(st_prob(), CFG, ST_ROLES)$structure, CFG, "")
  free <- s$approach$primary$id
  prims <- vapply(pst_task_kinds(CFG), function(k) pst_refresh(modifyList(s, list(task_kind = k$id)), CFG)$approach$primary$id, "")
  expect_equal(unname(prims), vapply(pst_task_kinds(CFG), function(k) as.character(unlist(k$methods))[1], ""))   # every kind: its first method
  f <- pst_set_task_kind(s, CFG, "forecasting")
  expect_true(f$approach$by_task); expect_equal(pst_approach_title(f$approach), "Suggested approach (primary method from the kind of task)")
  expect_match(pst_change_note(s, f), "Primary method: Delphi forecasting (was ", fixed = TRUE)
  expect_match(pst_change_note(s, f), "debate settings it suits: Delphi", fixed = TRUE)
  ch <- pst_set_primary(f, CFG, "causal"); ch2 <- pst_set_task_kind(ch, CFG, "policy")
  expect_equal(ch2$approach$primary$id, "causal")                                    # the user's choice wins
  expect_match(pst_change_note(ch, ch2), "stays your choice", fixed = TRUE)
  expect_equal(pst_set_task_kind(f, CFG, "")$approach$primary$id, free)              # not set: the best scored
  expect_match(pst_change_note(f, pst_set_task_kind(f, CFG, "forecasting")), "unchanged", fixed = TRUE)
})
