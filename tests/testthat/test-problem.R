# The Problem tab (R/problem_engine.R; the user's design, 2026-12-25): define a
# problem precisely before it is debated. The models are scripted.

PTEXT <- "Our rural clinics keep losing vaccines because the power is unreliable."
P_DRAFT <- list(
  ambiguities = list(list(quote = "unreliable", readings = list("frequent outages", "voltage swings"), question = "What does unreliable mean here?"),
                     list(quote = "invented words", readings = list("a"), question = "q?")),                    # not in the statement: dropped
  assumptions = list(list(assumption = "Power cuts cause the losses", if_false = "Fixing power changes nothing", testable = TRUE,
                          test = "Compare losses on days with and without outages")),
  symptoms = list("Vaccines discarded", "Clinic staff complain about outages"),
  underlying_problem = "Vaccines are not kept at 2-8 C through power interruptions.",
  scope = list(`in` = list("Rural primary health centres"), out = list("Urban hospitals"), constraints = list("No new grid connection"),
               stakeholders = list("Clinic staff", "Patients"), time_horizon = "two years (assumed)", geography = "one district (assumed)"),
  success_criteria = list(list(criterion = "Fewer doses lost", metric = "doses discarded per month", baseline = "unknown",
                               target = "below 2% of doses", timeframe = "within 12 months", how_measured = "stock registers"),
                          list(criterion = "Better cold chain", metric = "", baseline = "", target = "better", timeframe = "", how_measured = "")),
  precise_statement = "Rural primary health centres in one district lose vaccine doses when power interruptions break the 2-8 C cold chain.")
P_CRIT <- list(missed_ambiguities = list(list(quote = "keep losing", readings = list("every week", "now and then"), question = "How often?")),
               missed_assumptions = list(list(assumption = "Staff log discarded doses", if_false = "The baseline is unknowable", testable = TRUE, test = "Audit registers")),
               objections = list(list(section = "criteria", objection = "'Better cold chain' cannot be measured.")), solution_in_statement = FALSE)
P_REV <- P_DRAFT
P_REV$assumptions <- c(P_DRAFT$assumptions, P_CRIT$missed_assumptions)
P_REV$success_criteria <- P_DRAFT$success_criteria[1]
P_REV$precise_statement <- "Rural primary health centres in one district discard vaccine doses when power interruptions break the 2-8 C cold chain."

stub_prob <- function(fail = character(0), env = parent.frame(), where = globalenv()) {
  calls <- new.env(); calls$roles <- character(0); calls$users <- character(0); calls$providers <- character(0)
  orig <- get("llm_json", envir = where)
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) {
    sys <- messages[[1]]$content
    role <- if (grepl("PROBLEM DEFINITION CHALLENGER", sys)) "challenger" else if (grepl("You are REVISING", sys)) "reviser" else "drafter"
    calls$roles <- c(calls$roles, role); calls$users <- c(calls$users, messages[[2]]$content); calls$providers <- c(calls$providers, provider_id)
    if (role %in% fail) return(list(ok = FALSE, error = "HTTP 503", parsed = NULL, provider = provider_id))
    p <- switch(role, drafter = P_DRAFT, challenger = P_CRIT, reviser = P_REV)
    list(ok = TRUE, parsed = p, provider = provider_id, model = "m", usage = list(prompt_tokens = 100, completion_tokens = 50))
  }, envir = where)
  withr::defer(assign("llm_json", orig, envir = where), envir = env)
  calls
}
P_ROLES <- list(drafter = list(provider = "mistral", key = "k1"), challenger = list(provider = "deepseek", key = "k2"))

test_that("the fixed rules: quotes from the statement, measurable criteria, no solution in the statement", {
  expect_true(prob_quote_in("unreliable", PTEXT)); expect_true(prob_quote_in("Keep Losing", PTEXT))
  expect_false(prob_quote_in("unreliab", PTEXT)); expect_false(prob_quote_in("invented words", PTEXT))
  expect_equal(prob_measurable(list(metric = "doses", target = "below 2%", timeframe = "12 months"))$status, "measurable")
  expect_equal(prob_measurable(list(metric = "doses", target = "below 2%", timeframe = ""))$status, "measurable, no timeframe")
  m <- prob_measurable(list(metric = "", target = "better", timeframe = ""))
  expect_equal(m$status, "not measurable"); expect_setequal(m$missing, c("a metric", "a numeric target", "a timeframe"))
  expect_true(prob_solution_flag("Clinics should install solar fridges."))
  expect_false(prob_solution_flag("Clinics lose doses when the power fails."))
  a <- prob_clean(P_DRAFT, PTEXT)
  expect_equal(vapply(a$ambiguities, `[[`, "", "quote"), "unreliable")
  expect_match(attr(a, "notes"), "1 flagged ambiguity was left out")
  expect_equal(vapply(a$criteria, `[[`, "", "status"), c("measurable", "not measurable"))
  a2 <- prob_check(within(a, statement <- "Clinics should deploy solar fridges."))
  expect_true(any(grepl("may propose a solution", a2$flags)))
})

test_that("draft, challenge, revise: the revision is kept, every call is labelled and on record", {
  calls <- stub_prob()
  p <- prob_analyse(prob_new(PTEXT, "Twelve centres, kerosene fridges."), CFG, P_ROLES)
  expect_true(p$ok)
  expect_equal(calls$roles, c("drafter", "challenger", "reviser")); expect_equal(calls$providers, c("mistral", "deepseek", "mistral"))
  expect_match(p$analysis$statement, "discard vaccine doses")
  expect_length(p$analysis$assumptions, 2); expect_length(p$analysis$criteria, 1)
  expect_match(calls$users[3], "CHALLENGER'S CRITIQUE", fixed = TRUE); expect_match(calls$users[3], "cannot be measured", fixed = TRUE)
  expect_match(calls$users[1], "Twelve centres", fixed = TRUE)                                  # the background is read
  expect_equal(vapply(p$usage, `[[`, "", "call_type"), c("problem: drafter", "problem: challenger", "problem: reviser"))
  expect_equal(p$roles$challenger$provider, "deepseek")
  expect_equal(rca_cost(NULL, p$usage, CFG)$by_role$role, c("challenger", "drafter", "reviser"))   # the shared cost helper knows these calls
})

test_that("a failing challenger leaves the draft; a failing revision keeps the draft with the missed items", {
  calls <- stub_prob(fail = "challenger")
  p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  expect_true(p$ok); expect_equal(calls$roles, c("drafter", "challenger"))
  expect_match(p$analysis$statement, "lose vaccine doses"); expect_true(any(grepl("was not challenged", p$notes)))
  calls <- stub_prob(fail = "reviser")
  p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  expect_true(p$ok)
  expect_setequal(vapply(p$analysis$ambiguities, `[[`, "", "quote"), c("unreliable", "keep losing"))   # the challenger's, quote checked
  expect_length(p$analysis$assumptions, 2)
  expect_true(any(grepl("The revision failed", p$notes))); expect_true(any(grepl("Challenger: criteria", p$notes)))
  stub_prob(fail = "drafter")
  p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  expect_false(p$ok); expect_match(p$error, "drafter gave no usable analysis")
  expect_false(prob_analyse(prob_new("  "), CFG, P_ROLES)$ok)
})

test_that("refine sends the answers, corrections and edits; a failed refine keeps the analysis", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  calls <- stub_prob()
  p$answers <- list(list(quote = "unreliable", question = "What does unreliable mean here?", answer = "Outages of 6-10 hours, twice a week"))
  p$corrections <- "Out of scope: district hospitals"
  p$analysis$statement <- "My edited statement about rural centres."
  r <- prob_refine(p, CFG, P_ROLES)
  expect_true(r$ok); expect_equal(calls$roles, "reviser")
  for (s in c("Outages of 6-10 hours, twice a week", "Out of scope: district hospitals", "My edited statement about rural centres"))
    expect_match(calls$users[1], s, fixed = TRUE)
  expect_length(r$answers, 0); expect_equal(r$answered[[1]]$answer, "Outages of 6-10 hours, twice a week")
  stub_prob(fail = "reviser")
  r2 <- prob_refine(p, CFG, P_ROLES)
  expect_false(r2$ok); expect_identical(r2$analysis, p$analysis); expect_match(r2$error, "unchanged")
})

test_that("the tables can be edited, rows added and removed, and the rules apply again", {
  a <- prob_clean(P_DRAFT, PTEXT); attr(a, "notes") <- NULL
  t <- prob_tables(a)
  expect_equal(t$scope$Kind, c("In scope", "Out of scope", "Constraint", "Who is affected", "Who is affected"))
  cr <- t$criteria; cr$Metric[2] <- "share of days at 2-8 C"; cr$Target[2] <- "95%"; cr$Timeframe[2] <- "by March 2027"
  a2 <- prob_apply_table(a, "criteria", cr)
  expect_equal(vapply(a2$criteria, `[[`, "", "status"), c("measurable", "measurable"))
  sc <- t$scope; sc$Kind[1] <- "out of scope"; sc$Item[3] <- ""                              # moved, and one removed
  a3 <- prob_apply_table(a, "scope", sc)
  expect_equal(a3$scope$out, c("Rural primary health centres", "Urban hospitals")); expect_length(a3$scope$constraints, 0)
  as <- t$assumptions; as$Testable <- "no"
  expect_false(prob_apply_table(a, "assumptions", as)$assumptions[[1]]$testable)
  a4 <- prob_add_row(a, "criteria")
  expect_length(a4$criteria, 3); expect_equal(a4$criteria[[3]]$status, "not measurable")
  expect_equal(nrow(prob_tables(NULL)$criteria), 0)                                          # no analysis: empty tables
})

test_that("'Use for the debate' gives the Planner the statement and the definition, replacing an earlier one", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT, "Twelve centres, kerosene fridges."), CFG, P_ROLES)
  txt <- prob_definition_text(p)
  for (s in c("PROBLEM DEFINITION (agreed on the Problem tab", "Out of scope: Urban hospitals", "Assumptions to test",
              "doses discarded per month: unknown -> below 2% of doses within 12 months"))
    expect_match(txt, s, fixed = TRUE)
  pd <- prob_problem_details(p, "old background\n\nPROBLEM DEFINITION (agreed on the Problem tab; argue within it)\nUnderlying problem: old")
  expect_match(pd, "^Twelve centres, kerosene fridges\\.")
  expect_equal(lengths(regmatches(pd, gregexpr("PROBLEM DEFINITION", pd, fixed = TRUE))), 1L)  # replaced, not stacked
  p$background <- ""
  expect_match(prob_problem_details(p, "my own notes\n\nPROBLEM DEFINITION (agreed on the Problem tab; x)"), "^my own notes")
  h <- prob_html(p)
  expect_match(h, "Rural primary health centres in one district discard", fixed = TRUE)
  expect_match(prob_report_text(p), "Success criteria", fixed = TRUE)
})

test_that("the tab: analyse in the background, answer, edit, refine and use", {
  e <- load_app_env()
  calls <- stub_prob(where = e)
  rec <- new.env(); rec$text <- list()
  assign("updateTextAreaInput", function(session, inputId, label = NULL, value = NULL, ...) { rec$text[[inputId]] <- value; invisible() }, envir = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "Twelve centres.", prob_drafter = "mistral", prob_challenger = "deepseek",
                      language = "", topic = "old topic", problem_details = "")
    expect_match(paste(as.character(output$prob_estimate$html)), "3 AI calls")
    session$setInputs(prob_run = 1)
    expect_true(prob_analysed(rv$prob)); expect_equal(calls$roles, c("drafter", "challenger", "reviser"))
    expect_equal(rv$prob$cost$calls, 3)
    expect_match(paste(as.character(output$prob_clarify$html)), "unreliable", fixed = TRUE)
    session$setInputs(prob_criteria_cell_edit = list(row = 1, col = 4, value = "within 6 months"))   # Timeframe
    expect_equal(rv$prob$analysis$criteria[[1]]$timeframe, "within 6 months"); expect_true(isTRUE(rv$prob$edited))
    session$setInputs(prob_add_symptoms = 1)
    expect_length(rv$prob$analysis$symptoms, 3)
    session$setInputs(prob_ans_1 = "Outages twice a week", prob_corrections = "", prob_statement_edit = "", prob_refine = 1)
    expect_equal(tail(calls$roles, 1), "reviser"); expect_match(tail(calls$users, 1), "Outages twice a week", fixed = TRUE)
    expect_match(tail(calls$users, 1), "within 6 months", fixed = TRUE)                                # the edit went with it
    expect_equal(rv$prob$cost$calls, 4)                                                                 # refine adds to the cost
    session$setInputs(prob_statement_edit = "Rural centres lose doses during outages.", prob_use = 1)
    expect_equal(rec$text$topic, "Rural centres lose doses during outages.")
    expect_match(rec$text$problem_details, "^Twelve centres\\.\n\nPROBLEM DEFINITION")
    expect_equal(rv$prob$used_statement, "Rural centres lose doses during outages.")
    session$setInputs(topic = "Rural centres lose doses during outages.")
    expect_match(paste(as.character(output$topic_from_problem$html)), "Defined on the Problem tab", fixed = TRUE)
    expect_match(paste(as.character(output$prob_use_status$html)), "In use as the Planner", fixed = TRUE)
    expect_false(is.null(session_state()$prob))                                                       # saved with the debate
  })
})

test_that("the Problem tab is a known tab, shown to everyone, after the Topic Finder", {
  expect_equal(APP_TABS[2:3], c("Topic Finder", "Problem"))   # find, then define (tab order 2026-12-28)
  expect_true("Problem" %in% TABS_ADDED_LATER); expect_true("Problem" %in% TAB_PRESETS$debate)
  expect_equal(timing_stage(data.frame(call_type = "problem: challenger", round = NA, stringsAsFactors = FALSE)), "Problem")
  expect_true("problem definition" %in% get("PREP_CALL_TYPES", envir = load_app_env()))
})

test_that("quotes may come from the background, and only the kept version's notes are shown (first live run, 2026-12-25)", {
  d <- P_DRAFT; d$ambiguities <- c(d$ambiguities, list(list(quote = "kerosene fridges", readings = list("a", "b"), question = "Which models?")))
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) {
    sys <- messages[[1]]$content
    p <- if (grepl("CHALLENGER", sys)) P_CRIT else d                  # the revision repeats the draft's unquotable ambiguity
    list(ok = TRUE, parsed = p, provider = provider_id, model = "m", usage = list())
  }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  p <- prob_analyse(prob_new(PTEXT, "Twelve centres with kerosene fridges."), CFG, P_ROLES)
  expect_true("kerosene fridges" %in% vapply(p$analysis$ambiguities, `[[`, "", "quote"))      # from the background: kept
  expect_equal(sum(grepl("left out", p$notes)), 1L)                                            # once, not once per version
})

test_that("the tables show the rules' verdict in colour and assumptions in red", {
  e <- load_app_env()
  stub_prob(where = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "", prob_drafter = "mistral", prob_challenger = "deepseek", language = "", prob_run = 1)
    crit <- paste(output$prob_criteria); asm <- paste(output$prob_assumptions)
    expect_match(crit, "#2E7D32", fixed = TRUE); expect_match(asm, RCA_ASSUMPTION_RED, fixed = TRUE)
  })
})

# ---- the one problem record (2026-12-25) ------------------------------------------------------------
test_that("the record knows which version each module was given", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  expect_equal(prob_use_state(p, "debate"), "unused"); expect_equal(prob_uses_line(p), "")
  s1 <- prob_signature(p); expect_true(nzchar(s1)); expect_null(prob_signature(prob_new("x")))
  p <- prob_mark_used(p, "debate"); p <- prob_mark_used(p, "invention", "text")
  expect_equal(prob_use_state(p, "debate"), "current"); expect_equal(p$used$invention$text, "text")
  expect_equal(prob_uses_line(p), "Given to: the debate; the invention brief.")
  p$analysis <- prob_apply_table(p$analysis, "symptoms", data.frame(Symptom = "Only this symptom"))
  expect_false(identical(prob_signature(p), s1))
  expect_equal(prob_use_state(p, "debate"), "changed")
  expect_equal(prob_uses_line(p), "Given to: the debate (an earlier version); the invention brief (an earlier version).")
})

test_that("what each module reads from the record", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  inv <- prob_invention_problem(p)
  expect_true(startsWith(inv, p$analysis$statement)); expect_match(inv, "Success criteria:", fixed = TRUE)
  expect_match(prob_workbench_context(p), "^THE OVERALL PROBLEM \\(agreed on the Problem tab\\): Rural")
  ef <- prob_symptom_effects(p)
  expect_equal(vapply(ef, `[[`, "", "statement"), c("Vaccines discarded", "Clinic staff complain about outages"))
  expect_equal(ef[[1]]$kind, "observed"); expect_equal(ef[[1]]$raised_by, "Problem tab"); expect_equal(ef[[1]]$origin, "added")
  existing <- list(rca_effect("vaccines  discarded."))                                         # same words: not added again
  expect_equal(vapply(prob_symptom_effects(p, existing), `[[`, "", "statement"), "Clinic staff complain about outages")
  expect_length(prob_symptom_effects(prob_new("x")), 0); expect_equal(prob_invention_problem(prob_new("x")), "")
})

test_that("the tab feeds the Invention brief, Root Cause and the Planner, and says when the definition changed", {
  e <- load_app_env()
  stub_prob(where = e)
  rec <- new.env(); rec$text <- list()
  assign("updateTextAreaInput", function(session, inputId, label = NULL, value = NULL, ...) { rec$text[[inputId]] <- value; invisible() }, envir = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "", prob_drafter = "mistral", prob_challenger = "deepseek",
                      language = "", topic = "t", problem_details = "", prob_run = 1)
    # Invention
    session$setInputs(prob_statement_edit = "", prob_to_invention = 1)
    expect_equal(rec$text$inv_problem, prob_invention_problem(rv$prob))
    session$setInputs(inv_problem = rec$text$inv_problem)
    expect_match(paste(as.character(output$inv_from_problem$html)), "From the Problem tab.", fixed = TRUE)
    session$setInputs(prob_add_criteria = 1)                                                     # the definition changes
    expect_match(paste(as.character(output$inv_from_problem$html)), "has changed since it was copied here", fixed = TRUE)
    session$setInputs(inv_copy_problem = 1)                                                      # the link on the Invention tab
    session$setInputs(inv_problem = rec$text$inv_problem)
    expect_match(paste(as.character(output$inv_from_problem$html)), "From the Problem tab.", fixed = TRUE)
    # Root Cause
    expect_match(paste(as.character(output$rca_from_problem$html)), "Add the Problem tab's 2 symptoms", fixed = TRUE)
    session$setInputs(rca_add_symptoms = 1)
    expect_equal(unname(vapply(rv$rca$effects, `[[`, "", "statement")), c("Vaccines discarded", "Clinic staff complain about outages"))
    expect_equal(prob_use_state(rv$prob, "rootcause"), "current")
    expect_match(paste(as.character(output$rca_from_problem$html)), "symptoms are all listed", fixed = TRUE)
    session$setInputs(rca_add_symptoms = 2); expect_length(rv$rca$effects, 2)                   # never twice
    # Planner
    session$setInputs(prob_statement_edit = "Rural centres lose doses.", prob_use = 1, topic = "Rural centres lose doses.")
    expect_match(paste(as.character(output$topic_from_problem$html)), "Defined on the Problem tab.", fixed = TRUE)
    session$setInputs(prob_add_symptoms = 1)
    expect_match(paste(as.character(output$topic_from_problem$html)), "which has changed since", fixed = TRUE)
    expect_match(paste(as.character(output$prob_use_status$html)), "press 'Use for the debate' again", fixed = TRUE)
    expect_match(paste(as.character(output$wb_problem_note$html)), "Uses: ", fixed = TRUE)
  })
})

test_that("Root Cause says where an effect came from: the Problem tab, or you", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  r <- rca_new("t"); for (e in prob_symptom_effects(p)) { r <- rca_add_effect(r, e); attr(r, "id") <- NULL }
  r <- rca_add_effect(r, rca_effect("My own effect", origin = "added")); attr(r, "id") <- NULL
  expect_equal(rca_effects_table(r)$`Raised by`, c("Problem tab", "Problem tab", "you"))
})

# ---- iterations, the clarification log and saved definitions (2026-12-25) ----------------------------
test_that("every round is logged: answers, unanswered questions, corrections, hand edits, the statement", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT, "Twelve centres."), CFG, P_ROLES)
  expect_length(p$iterations, 1); r1 <- p$iterations[[1]]
  expect_equal(r1$kind, "analysis"); expect_equal(vapply(r1$raised, `[[`, "", "quote"), "unreliable")
  p$answers <- list(list(quote = "unreliable", question = "What does unreliable mean here?", answer = "Outages twice a week"),
                    list(quote = "keep losing", question = "How often?", answer = ""))
  p$corrections <- "Out of scope: district hospitals"; p$edited <- TRUE
  p$analysis$statement <- "Clinics lose vaccines (my wording)."                       # edited by the user before refining
  p <- prob_refine(p, CFG, P_ROLES)
  expect_length(p$iterations, 2); r2 <- p$iterations[[2]]
  expect_equal(r2$kind, "refinement"); expect_true(r2$edited); expect_equal(r2$corrections, "Out of scope: district hospitals")
  expect_equal(vapply(r2$answers, `[[`, "", "answer"), c("Outages twice a week", ""))
  expect_equal(r2$statement_before, "Clinics lose vaccines (my wording)."); expect_match(r2$statement, "discard vaccine doses")
  expect_false(isTRUE(p$edited))
  stub_prob(fail = "reviser"); p2 <- prob_refine(p, CFG, P_ROLES)
  expect_length(p2$iterations, 2)                                                      # a failed round is not logged
  h <- prob_html(p)
  for (s in c("Clarifications and revisions", "Round 1 -- analysis", "Round 2 -- refinement", "Your answers", "Outages twice a week",
              "Left unanswered", "How often?", "Your corrections:", "district hospitals", "edited by hand", "The statement changed",
              "Background: Twelve centres.")) expect_match(h, s, fixed = TRUE)
  expect_match(prob_report_text(p), "Round 2 -- refinement", fixed = TRUE)
})

test_that("definitions are saved, listed, opened and deleted -- only inside their folder", {
  d <- tempfile("probs_"); stub_prob(); p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  f <- prob_save(p, "Clinic cold chain / v1!", d)
  expect_equal(attr(f, "name"), "Clinic cold chain v1"); expect_false(attr(f, "replaced")); expect_true(file.exists(f))
  expect_true(attr(prob_save(p, "Clinic cold chain v1", d), "replaced"))
  f2 <- prob_save(p, NULL, d)                                                          # no name: the first words of the statement
  expect_match(attr(f2, "name"), "^Rural primary health centres")
  l <- prob_list(d); expect_equal(nrow(l), 2); expect_true(all(l$rounds == 1))
  back <- prob_load(f); expect_equal(back$name, "Clinic cold chain v1"); expect_equal(back$analysis, p$analysis); expect_length(back$usage, 0)
  junk <- file.path(d, "junk.rds"); saveRDS(list(a = 1), junk)
  expect_error(prob_load(junk), "not a problem definition"); expect_equal(nrow(prob_list(d)), 2)   # not listed either
  outside <- tempfile(fileext = ".rds"); saveRDS(p, outside)
  expect_false(prob_delete(outside, d)); expect_true(file.exists(outside))                # refused outside the folder
  expect_true(prob_delete(f, d)); expect_false(file.exists(f))
  expect_equal(nrow(prob_list(tempfile())), 0)
  expect_match(paste(readLines(file.path(APP, ".gitignore")), collapse = "\n"), "problems/", fixed = TRUE)
})

test_that("the tab: save, refine (saved again), analyse the same problem again (the log continues), open and delete", {
  d <- tempfile("probs_"); withr::local_envvar(DELIB_PROBLEMS_DIR = d)
  e <- load_app_env()
  stub_prob(where = e)
  rec <- new.env(); rec$text <- list()
  assign("updateTextAreaInput", function(session, inputId, label = NULL, value = NULL, ...) { rec$text[[inputId]] <- value; invisible() }, envir = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "", prob_drafter = "mistral", prob_challenger = "deepseek", language = "", prob_run = 1)
    session$setInputs(prob_save_name = "Cold chain", prob_statement_edit = "", prob_save = 1)
    expect_equal(rv$prob$name, "Cold chain"); expect_equal(prob_list(d)$rounds, 1)
    session$setInputs(prob_ans_1 = "Outages twice a week", prob_corrections = "", prob_refine = 1)
    expect_equal(prob_list(d)$rounds, 2)                                                 # saved again after the round
    session$setInputs(prob_run = 2)                                                      # the same problem analysed again
    expect_length(rv$prob$iterations, 3); expect_equal(rv$prob$name, "Cold chain"); expect_equal(prob_list(d)$rounds, 3)
    session$setInputs(prob_save_name = "", prob_save = 2)                                # blank: saved over its own name
    expect_equal(nrow(prob_list(d)), 1)
    session$setInputs(prob_text = "A different problem: staff turnover at rural clinics.", prob_run = 3)
    expect_null(rv$prob$name); expect_length(rv$prob$iterations, 1)                       # a new problem, a new record
    session$setInputs(prob_saved = prob_list(d)$file[1], prob_load = 1)
    expect_equal(rv$prob$name, "Cold chain"); expect_length(rv$prob$iterations, 3); expect_equal(rec$text$prob_text, PTEXT)
    session$setInputs(prob_delete = 1, prob_delete_ok = 1)
    expect_equal(nrow(prob_list(d)), 0); expect_null(rv$prob$name)                        # deleted; the open definition stays, unsaved
    expect_length(rv$prob$iterations, 3)
  })
})

test_that("the report carries no cost (the user's request, 2026-12-25)", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  p$cost <- rca_cost(NULL, list(list(call_type = "problem: drafter", provider = "mistral", model = "m",
                                     usage = list(prompt_tokens = 1000, completion_tokens = 500))), CFG)
  expect_false(grepl("Cost:", prob_html(p), fixed = TRUE)); expect_false(grepl("$", prob_report_text(p), fixed = TRUE))
})

test_that("the report lists every clarifying question with its answer -- used, typed but not yet used, or open", {
  stub_prob(); p <- prob_analyse(prob_new(PTEXT), CFG, P_ROLES)
  am <- p$analysis$ambiguities; expect_gte(length(am), 1)
  expect_match(prob_qa_html(p), "Not answered yet", fixed = TRUE)
  # typed on the tab, not yet refined
  p2 <- prob_with_pending(p, c("Outages twice a week", rep("", length(am) - 1)))
  expect_equal(prob_pending_for(p2)[1], "Outages twice a week")
  h <- prob_html(p2)
  expect_match(h, "<h3>Clarifying questions and answers</h3>", fixed = TRUE)
  expect_match(h, "Answer: <b>Outages twice a week</b> <i>(given on the Problem tab, not yet used in a refinement)</i>", fixed = TRUE)
  expect_match(prob_report_text(p2), "Outages twice a week", fixed = TRUE)                            # the plain PDF too
  # used in a refinement: listed as used (the latest answer to a question wins)
  p3 <- p; p3$answered <- list(list(quote = am[[1]]$quote, question = am[[1]]$question, answer = "Old answer"),
                               list(quote = am[[1]]$quote, question = am[[1]]$question, answer = "Six hours, twice a week"))
  h3 <- prob_qa_html(p3)
  expect_match(h3, "Answered, and used in this definition", fixed = TRUE); expect_match(h3, "Six hours, twice a week", fixed = TRUE)
  expect_false(grepl("Old answer", h3, fixed = TRUE)); expect_match(h3, "Questions from the latest round", fixed = TRUE)
  p4 <- p; p4$analysis$ambiguities <- list()
  expect_match(prob_qa_html(p4), "No clarifying questions were raised", fixed = TRUE)
  expect_false(grepl("Ambiguities still open", h, fixed = TRUE))                                    # folded into the section
})

test_that("the tab: answers typed in Clarify reach the report, a saved definition and the session, and come back", {
  withr::local_envvar(DELIB_PROBLEMS_DIR = tempfile("probs_"))
  e <- load_app_env()
  stub_prob(where = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "", prob_drafter = "mistral", prob_challenger = "deepseek", language = "")
    session$setInputs(prob_run = 1); expect_true(prob_analysed(rv$prob))
    session$setInputs(prob_ans_1 = "Outages twice a week", prob_statement_edit = "")
    p <- prob_now()
    expect_equal(p$pending[[1]]$answer, "Outages twice a week")
    expect_match(prob_html(p), "Outages twice a week", fixed = TRUE)                                  # what the PDF is made from
    expect_equal(session_state()$prob$pending[[1]]$answer, "Outages twice a week")                    # the session
    session$setInputs(prob_save_name = "clinics", prob_save = 1)                                       # a saved definition
    pd <- Sys.getenv("DELIB_PROBLEMS_DIR"); back <- prob_load(file.path(pd, list.files(pd, pattern = "clinics")[1]))
    expect_equal(back$pending[[1]]$answer, "Outages twice a week")
    rv$prob <- back; prob_bump(); session$flushReact()                                                 # opened again: the box is filled
    expect_match(paste(as.character(output$prob_clarify$html)), 'value="Outages twice a week"', fixed = TRUE)
  })
})

test_that("the Problem definition PDF is named from 'Save this definition as' (the user's request, 2026-12-26)", {
  p <- prob_new(PTEXT, ""); t0 <- as.POSIXct("2026-12-26 14:05:00")
  expect_equal(prob_pdf_filename(p, "Vaccine wastage, Pune: v2", t0), "Problem_Definition_Vaccine_wastage_Pune_v2_2026-12-26_14-05.pdf")
  p$name <- "Saved earlier"
  expect_equal(prob_pdf_filename(p, "  ", t0), "Problem_Definition_Saved_earlier_2026-12-26_14-05.pdf")          # blank box: the record's own name
  p$name <- NULL
  expect_match(prob_pdf_filename(p, "", t0), paste0("^Problem_Definition_", gsub(" ", "_", prob_default_name(p)), "_2026-12-26_14-05[.]pdf$"))   # else the first words
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "", prob_save_name = "My district plan")
    rv$prob <- prob_new(PTEXT, "")
    f <- output$prob_pdf
    expect_match(basename(f), "^Problem_Definition_My_district_plan_[0-9-]+_[0-9-]+[.]pdf$")
  })
})
