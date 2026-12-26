# What the Problem tab's definition does downstream (the user's choices,
# 2026-12-26): invention ideas are checked against its criteria, constraints
# and scope; its recommended method sets the debate's mode, moderator and
# objective; its categories are added to the plan's dimensions. No network.

PL_TEXT <- "Should the city build a new reservoir or invest in groundwater recharge?"
PL_ANALYSIS <- list(
  ambiguities = list(), assumptions = list(), symptoms = list("Summer shortages"),
  underlying_problem = "The city's water supply is unreliable in dry years.",
  scope = list(`in` = list("Municipal supply"), out = list("Industrial water use"), constraints = list("Capital budget under Rs 500 crore", "No new dams on the main river"),
               stakeholders = list("Residents", "Farmers"), time_horizon = "25 years", geography = "the basin"),
  success_criteria = list(
    list(criterion = "Reliable supply", metric = "days of shortage per year", baseline = "30", target = "under 5", timeframe = "by 2035", how_measured = "utility records"),
    list(criterion = "Affordable", metric = "tariff rise", baseline = "0%", target = "under 10%", timeframe = "by 2030", how_measured = "tariff orders")),
  precise_statement = "The city's water supply fails residents and farmers in dry years.")
pl_types <- function(...) lapply(list(...), function(x) { t <- pst_type(CFG, x[[1]])
  list(id = x[[1]], name = t$name, family = t$family, family_name = pst_family_name(CFG, t$family), severity = "high", confidence = "high",
       status = x[[2]], dispute = if (length(x) > 2) x[[3]] else "", implication = "", quote = "q", why = "w", source = "drafter") })
pl_prob <- function(settings = list(panel = "free", mode = "Delphi", moderator = "Facilitator", objective = "Truth Seeking"), types = pl_types(list(5, "confirmed"), list(49, "suspected"), list(20, "suspected", "disputed"))) {
  p <- prob_new(PL_TEXT, "Budget is limited.")
  p$analysis <- prob_clean(PL_ANALYSIS, PL_TEXT)
  p$structure <- list(ok = TRUE, signature = pst_signature(p), types = types, answer_shape = "trade_off", task_kind = "forecasting",
                      task_kind_name = "Forecasting",
                      approach = list(primary = list(id = "delphi_forecast", name = "Delphi forecasting", what = "w", output = "o"),
                                      secondary = list(), chosen = FALSE, by_task = TRUE, settings = settings))
  p
}

# ---- invention ideas checked against the definition --------------------------------------------------
test_that("what ideas are checked against: criteria, constraints, out of scope -- only from an analysed problem", {
  ctx <- prob_fit_context(pl_prob())
  expect_equal(ctx$statement, "The city's water supply fails residents and farmers in dry years.")
  expect_equal(ctx$criteria, c("Reliable supply (days of shortage per year): target under 5", "Affordable (tariff rise): target under 10%"))
  expect_equal(ctx$constraints, c("Capital budget under Rs 500 crore", "No new dams on the main river"))
  expect_equal(ctx$out_of_scope, "Industrial water use")
  expect_null(prob_fit_context(prob_new("x")))
  p <- pl_prob(); p <- prob_mark_used(p, "invention", prob_invention_problem(p))
  expect_true(prob_linked_invention(p, prob_invention_problem(p)))
  expect_false(prob_linked_invention(p, "A different problem typed by hand"))
  expect_false(prob_linked_invention(pl_prob(), prob_invention_problem(pl_prob())))        # never copied to the Invention tab
})

test_that("the fit verdict: a broken constraint or out of scope conflicts; all criteria met fits", {
  cr <- function(...) lapply(c(...), function(v) list(verdict = v))
  expect_equal(inv_fit_verdict(list(criteria = cr("meets", "meets"), constraints = list(list(respects = TRUE)))), "fits")
  expect_equal(inv_fit_verdict(list(criteria = cr("meets", "partly"))), "partly")
  expect_equal(inv_fit_verdict(list(criteria = cr("meets", "meets"), constraints = list(list(respects = FALSE)))), "conflicts")
  expect_equal(inv_fit_verdict(list(criteria = cr("meets"), out_of_scope = list(list(n = 1)))), "conflicts")
  expect_equal(inv_fit_verdict(list(criteria = cr("unclear", "does_not"))), "unclear")
  expect_equal(inv_fit_verdict(NULL), "")
})

FIT_IDEAS <- function() {
  mk <- function(id, title, short = TRUE) list(idea_id = id, title = title, summary = paste(title, "summary"), mechanism = "m", extra = "",
                                               novel_element = "", seats = "E", method = "TRIZ", round = 1L, shortlisted = short, addresses = list())
  inv <- inv_new("Physical product or device", list(idea_extra = list(name = "x", label = "X")))
  inv$ideas <- list(`IDEA-001` = mk("IDEA-001", "Off-river storage"), `IDEA-002` = mk("IDEA-002", "Recycled industrial water"),
                    `IDEA-003` = mk("IDEA-003", "Not shortlisted", short = FALSE))
  inv$problem_fit_context <- prob_fit_context(pl_prob())
  inv
}

test_that("the judge's verdicts are kept only for items that exist; conflicts are noted, never removed from the shortlist", {
  seen <- list(); orig <- get("llm_json", envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  assign("llm_json", function(cfg, provider_id, messages, ...) { seen[[length(seen) + 1L]] <<- messages
    list(ok = TRUE, provider = provider_id, model = "m", usage = list(prompt_tokens = 500, completion_tokens = 200), parsed = list(ideas = list(
      list(id = "IDEA-001", criteria = list(list(n = 1, verdict = "meets", reason = "storage"), list(n = 2, verdict = "meets", reason = "cheap"),
                                            list(n = 9, verdict = "meets", reason = "no such criterion")),
           constraints = list(list(n = 1, respects = TRUE), list(n = 2, respects = TRUE)), out_of_scope = list(), summary = "Fits."),
      list(id = "IDEA-002", criteria = list(list(n = 1, verdict = "partly", reason = "some"), list(n = 2, verdict = "bogus")),
           constraints = list(list(n = 2, respects = FALSE, reason = "needs a weir")), out_of_scope = list(list(n = 1, reason = "industrial water")), summary = "Conflicts."),
      list(id = "IDEA-999", criteria = list(list(n = 1, verdict = "meets")))))) }, envir = globalenv())
  inv <- inv_problem_fit(FIT_IDEAS(), CFG, list(provider = "mistral", key = "k", model = "mistral-small-latest"))
  expect_length(seen, 1)                                                            # one call for the shortlist
  usr <- seen[[1]][[2]]$content
  expect_match(usr, "SUCCESS CRITERIA:\n  1. Reliable supply", fixed = TRUE); expect_match(usr, "OUT OF SCOPE:\n  1. Industrial water use", fixed = TRUE)
  expect_false(grepl("Not shortlisted", usr, fixed = TRUE))
  expect_match(seen[[1]][[1]]$content, "^PROBLEM FIT\\.")
  f1 <- inv$ideas$`IDEA-001`$problem_fit; f2 <- inv$ideas$`IDEA-002`$problem_fit
  expect_equal(f1$verdict, "fits"); expect_length(f1$criteria, 2)                    # criterion 9 does not exist: dropped
  expect_equal(f2$verdict, "conflicts"); expect_length(f2$criteria, 1)               # "bogus" verdict dropped
  expect_equal(f2$constraints[[1]]$constraint, "No new dams on the main river"); expect_equal(f2$out_of_scope[[1]]$item, "Industrial water use")
  expect_null(inv$ideas$`IDEA-003`$problem_fit); expect_null(inv$ideas$`IDEA-999`)
  expect_true(inv$ideas$`IDEA-002`$shortlisted)                                     # flagged, not removed
  expect_true(any(grepl("in conflict with the problem definition .*IDEA-002", inv$notes)))
  expect_equal(inv$usage[[1]]$call_type, "invention problem fit")
  # the table, the report
  d <- inv_ideas_df(inv); expect_equal(d$problem_fit, c("fits", "conflicts", ""))
  fl <- inv_fit_lines(f2)
  expect_match(fl[1], "conflicts with the problem definition -- Conflicts.", fixed = TRUE)
  expect_true(any(grepl("breaks constraint 2 (No new dams on the main river): needs a weir", fl, fixed = TRUE)))
  expect_true(any(grepl("out of scope: Industrial water use -- industrial water", fl, fixed = TRUE)))
  inv$profile$name <- "Physical product or device"
  md <- tryCatch(inv_report_md(inv), error = function(e) "")
  if (nzchar(md)) expect_match(md, "**Problem definition:** fits the problem definition", fixed = TRUE)
  # a failed check leaves the ideas unchecked, with a note
  assign("llm_json", function(...) list(ok = FALSE, error = "down", usage = list()), envir = globalenv())
  bad <- inv_problem_fit(FIT_IDEAS(), CFG, list(provider = "mistral", key = "k"))
  expect_null(bad$ideas$`IDEA-001`$problem_fit); expect_match(bad$notes[1], "check against the problem definition failed")
  # no problem attached: no call at all
  n0 <- length(seen); plain <- FIT_IDEAS(); plain$problem_fit_context <- NULL
  expect_identical(inv_problem_fit(plain, CFG, list(provider = "mistral")), plain)
})

test_that("the run and a combination are checked when the problem is attached; the estimate counts the call", {
  src <- paste(readLines(file.path(APP, "R", "invention_engine.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "inv <- inv_shortlist(inv, shortlist_n)\n  inv <- inv_problem_fit(inv, cfg, judge, language, progress)", fixed = TRUE)
  expect_match(src, "inv_problem_fit(inv, cfg, judge, language, progress, ids = id)", fixed = TRUE)
  app <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(app, "inv$problem_fit_context <- if (linked) prob_fit_context(rv$prob) else NULL", fixed = TRUE)
  expect_match(app, "`Problem fit` = ifelse(nzchar(d$problem_fit), d$problem_fit", fixed = TRUE)
  sp <- inv_seat_plan(inv_profile(CFG, inv_type_names(CFG)[1]), "mistral")
  j <- list(provider = "mistral", model = "mistral-small-latest")
  e0 <- inv_estimate(CFG, sp, j, 2, 1, FALSE); e1 <- inv_estimate(CFG, sp, j, 2, 1, FALSE, fit = TRUE)
  expect_equal(e1$calls, e0$calls + 1L); expect_gte(e1$high, e0$high)
})

# ---- the debate: the method sets the mode; the categories add dimensions ----------------------------
test_that("the structure's additions: the method's settings and one dimension per category (not a disputed type's)", {
  a <- pst_plan_additions(pl_prob(), CFG)
  expect_equal(a$settings$mode, "Delphi"); expect_equal(a$method, "Delphi forecasting")
  fam <- function(id) pst_family_name(CFG, pst_type(CFG, id)$family)
  expect_setequal(vapply(a$dimensions, `[[`, "", "name"), unique(c(fam(5), fam(49))))
  if (!(fam(20) %in% c(fam(5), fam(49)))) expect_false(fam(20) %in% vapply(a$dimensions, `[[`, "", "name"))
  d5 <- Filter(function(d) d$name == fam(5), a$dimensions)[[1]]
  expect_equal(d5$importance, 0.8); expect_match(d5$why, "^From the Problem tab: the problem is of this kind")
  stale <- pl_prob(); stale$background <- "Something else entirely."
  expect_null(pst_plan_additions(stale, CFG))                                       # an out-of-date structure adds nothing
  expect_null(pst_plan_additions(prob_new("x"), CFG))
})

test_that("applied to a plan: dimensions added once, the method's mode, moderator and objective recommended, with the reason", {
  plan <- list(dimensions = list(list(name = "Economic", importance = 0.9, why = "cost")), recommended_mode = "Oxford", recommended_moderator = "Judge")
  a <- pst_plan_additions(pl_prob(), CFG)
  p2 <- pst_apply_to_plan(plan, a)
  expect_equal(p2$recommended_mode, "Delphi"); expect_equal(p2$recommended_moderator, "Facilitator"); expect_equal(p2$recommended_objective, "Truth Seeking")
  expect_match(p2$mode_rationale, "Set by the Problem tab's recommended method, Delphi forecasting: it suits the Delphi mode with the Truth Seeking objective.", fixed = TRUE)
  expect_equal(length(p2$dimensions), 1 + length(a$dimensions)); expect_equal(p2$dimensions[[1]]$name, "Economic")
  p3 <- pst_apply_to_plan(p2, a); expect_equal(length(p3$dimensions), length(p2$dimensions))   # not repeated
  expect_equal(p2$from_problem$method, "Delphi forecasting")
  expect_equal(length(plan_tidy(p2)$dimensions), length(p2$dimensions))           # survives the plan's tidy-up
  noset <- pst_apply_to_plan(plan, pst_plan_additions(pl_prob(settings = NULL), CFG))
  expect_equal(noset$recommended_mode, "Oxford")                                    # no method settings: the Planner's own choice stays
})

test_that("Use for the debate sets the mode, moderator and objective; the Planner adds the categories (testServer)", {
  e <- load_app_env()
  rec <- new.env(); rec$sel <- list()
  assign("updateSelectInput", function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) { rec$sel[[inputId]] <- selected; invisible() }, envir = e)
  withr::defer(rm("updateSelectInput", envir = e))
  shiny::testServer(e$server, {
    session$setInputs(topic = "", problem_details = "")
    rv$prob <- pl_prob(); session$flushReact()
    session$setInputs(prob_statement_edit = rv$prob$analysis$statement, prob_use = 1)
    expect_equal(rec$sel$mode, "Delphi"); expect_equal(rec$sel$moderator, "Facilitator"); expect_equal(rec$sel$objective, "Truth Seeking")
    expect_true(any(grepl("Debate settings from the problem's method (Delphi forecasting): Delphi mode", vapply(rv$run_log, `[[`, "", "msg"), fixed = TRUE)))
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "out$plan <- pst_apply_to_plan(out$plan, pa)", fixed = TRUE)
  expect_match(src, "if (nzchar(obj) && obj %in% cfg_names(cfg$objectives)) updateSelectInput(session, \"objective\", selected = obj)", fixed = TRUE)
})
