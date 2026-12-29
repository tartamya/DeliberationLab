# The user's chosen mode / moderator / objective must reach the planner and show
# up in the plan. Before this, run_planner never received them: the plan report
# displayed a recommendation the user had already overridden, and the objective
# -- which is meant to orient the whole deliberation -- never reached the
# planner at all.

test_that("a chosen mode and moderator override the planner's recommendation", {
  parsed <- list(experts = list(list(role = "X")),
                 recommended_mode = "Round Table", recommended_moderator = "Neutral")
  free <- .normalize_plan(parsed, CFG,
                          settings = list(mode = "Oxford", moderator = "Judge",
                                          objective = "Policy Recommendation"))
  expect_equal(free$recommended_mode, "Oxford")
  expect_equal(free$recommended_moderator, "Judge")
  expect_equal(free$objective, "Policy Recommendation")
})

test_that("with nothing chosen the planner's own recommendation stands", {
  parsed <- list(experts = list(list(role = "X")),
                 recommended_mode = "Socratic Dialogue", recommended_moderator = "Teacher")
  free <- .normalize_plan(parsed, CFG, settings = list())
  expect_equal(free$recommended_mode, "Socratic Dialogue")
  expect_equal(free$recommended_moderator, "Teacher")
  expect_equal(free$objective, "")
})

test_that("the five-role panel fixes the mode but keeps the chosen moderator", {
  # Its four seated roles ARE the Adversarial Scrutiny protocol, so a mode choice
  # cannot be honoured. The moderator can (2026-12-28: it was reset to Neutral,
  # so "Apply recommended" undid the Topic Finder's suggested moderator).
  five <- .normalize_plan_five_role(list(experts = list()), CFG,
            settings = list(mode = "Oxford", moderator = "Judge", objective = "Truth Seeking"))
  expect_equal(five$recommended_mode, "Adversarial Scrutiny")
  expect_equal(five$recommended_moderator, "Judge")
  expect_equal(five$objective, "Truth Seeking")      # objective still applies
  expect_equal(.setting_origin(five, "mode"), "five_role"); expect_equal(.setting_origin(five, "moderator"), "user")
  none <- .normalize_plan_five_role(list(experts = list()), CFG, settings = list())
  expect_equal(none$recommended_moderator, "Neutral"); expect_equal(.setting_origin(none, "moderator"), "five_role")
  h <- .apply_chosen(planner_heuristic_five_role("rooftop solar", CFG), list(moderator = "Scientific"), five = TRUE)
  expect_equal(h$recommended_moderator, "Scientific"); expect_equal(h$recommended_mode, "Adversarial Scrutiny")
})

test_that("the Topic Finder's structure survives the Planner, and the plan says where it came from (testServer)", {
  e <- load_app_env()
  real <- get("llm_json", envir = e); withr::defer(assign("llm_json", real, envir = e))
  assign("llm_json", function(cfg, provider_id, messages, key, ...) {
    list(ok = TRUE, provider = provider_id, model = "m", usage = list(prompt_tokens = 1, completion_tokens = 1),
         parsed = list(experts = list(list(role = "Economist", lens = "economics")), dimensions = list(list(name = "Cost")),
                       recommended_mode = "Oxford", recommended_moderator = "Neutral", mode_rationale = "Oxford suits a yes/no motion."))
  }, envir = e)
  rows <- list(list(topic = "Should the city meter household water?", panel = "free", mode = "Policy Hearing", moderator = "Policy Expert", objective = "Policy Recommendation", rounds = 4),
               list(topic = "Is the new metformin guidance sound?", panel = "five_role", mode = "Adversarial Scrutiny", moderator = "Scientific", objective = "Truth Seeking", rounds = 4))
  for (r in rows) shiny::testServer(e$server, {
    session$setInputs(meta_provider = "mistral", use_cache = FALSE)
    tf_use_apply(as.data.frame(c(r, list(why = "", source = "", saved_at = "")), stringsAsFactors = FALSE))
    session$setInputs(topic = r$topic, panel_design = r$panel, mode = r$mode, moderator = r$moderator, objective = r$objective, n_rounds = r$rounds)
    session$setInputs(run_planner = 1)
    expect_equal(rv$plan$recommended_mode, r$mode); expect_equal(rv$plan$recommended_moderator, r$moderator)
    expect_equal(.setting_origin(rv$plan, "moderator"), "topic_finder")
    v <- paste(as.character(output$planner_view$html), collapse = "")
    expect_match(v, "the Topic Finder's suggested structure", fixed = TRUE)
    if (r$panel == "free") expect_match(v, "Planner's comment: Oxford suits", fixed = TRUE)
    session$setInputs(moderator = "Neutral", run_planner = 2)                      # changed after: your own selection
    expect_equal(.setting_origin(rv$plan, "moderator"), "user")
  })
})

test_that("the origin of each setting is recorded", {
  chosen <- .normalize_plan(list(experts = list(list(role = "X"))), CFG,
                            settings = list(mode = "Oxford", objective = "Red Teaming"))
  expect_equal(.setting_origin(chosen, "mode"), "user")
  expect_equal(.setting_origin(chosen, "moderator"), "planner")   # not chosen
  auto <- .normalize_plan(list(experts = list(list(role = "X"))), CFG, settings = list())
  expect_equal(.setting_origin(auto, "mode"), "planner")
  expect_equal(.origin_note("user"), "your selection")
  expect_equal(.origin_note("five_role"), "fixed by the five-role panel")
})

test_that("the heuristic fallback also carries the chosen settings", {
  # Whenever the LLM planner fails the user would otherwise see defaults, with
  # no sign that their selection had been dropped.
  pl <- .apply_chosen(planner_heuristic("rooftop solar", CFG),
                      list(mode = "Delphi", moderator = "Statistician",
                           objective = "Decision Support"), five = FALSE)
  expect_equal(pl$recommended_mode, "Delphi")
  expect_equal(pl$recommended_moderator, "Statistician")
  expect_equal(pl$objective, "Decision Support")
})

test_that("the plan report states where each setting came from", {
  chosen <- .normalize_plan(list(experts = list(list(role = "X")),
                                 recommended_mode = "Round Table"), CFG,
            settings = list(mode = "Oxford", moderator = "Judge", objective = "Risk Analysis"))
  html <- paste(as.character(plan_html(chosen)), collapse = "")
  expect_match(html, "Oxford", fixed = TRUE)
  expect_match(html, "your selection", fixed = TRUE)
  expect_match(html, "Risk Analysis", fixed = TRUE)
  txt <- plan_to_text(chosen, "topic")
  expect_match(txt, "Oxford (your selection)", fixed = TRUE)
  expect_match(txt, "Judge (your selection)", fixed = TRUE)
  expect_match(txt, "Objective: Risk Analysis", fixed = TRUE)

  five <- .normalize_plan_five_role(list(experts = list()), CFG,
            settings = list(mode = "Oxford"))
  expect_match(plan_to_text(five, "topic"), "fixed by the five-role panel", fixed = TRUE)
})

test_that("the planner prompt carries the chosen settings", {
  msgs <- build_planner_messages("rooftop solar", CFG, 4, problem_details = "",
            settings = list(mode = "Oxford", moderator = "Judge", objective = "Policy Recommendation"))
  sys <- msgs[[1]]$content
  expect_match(sys, "SETTINGS THE USER HAS ALREADY CHOSEN", fixed = TRUE)
  expect_match(sys, "Debate mode: Oxford", fixed = TRUE)
  expect_match(sys, "Moderator: Judge", fixed = TRUE)
  expect_match(sys, "Objective: Policy Recommendation", fixed = TRUE)
  # The planner keeps its advisory voice: it may disagree in mode_rationale.
  expect_match(sys, "mode_rationale", fixed = TRUE)
  # ...and says nothing extra when nothing was chosen.
  bare <- build_planner_messages("rooftop solar", CFG, 4, problem_details = "")[[1]]$content
  expect_false(grepl("SETTINGS THE USER HAS ALREADY CHOSEN", bare, fixed = TRUE))
})

test_that("app.R actually passes the dropdowns", {
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "settings = list(mode = input$mode,", fixed = TRUE)
  expect_match(src, "objective = input$objective)", fixed = TRUE)
})

test_that("plan renderers still survive a plan with no settings at all", {
  bare <- .normalize_plan(list(), CFG)
  expect_true(nzchar(as.character(plan_html(bare))))
  expect_true(nzchar(plan_to_text(bare, "T")))
  expect_equal(plan_html(NULL), "")
  expect_match(plan_to_text(NULL, "T"), "No plan")
})

# ---- a plan whose fields came back as lists (reported 2026-12-25) ----------------------------------
LISTY <- list(
  dimensions = list(list(name = list("Feasibility"), importance = list(0.8), why = list("Cost", "Logistics"))),
  experts = list(list(role = list("Health Economist", "Engineer"), reasoning = list("Empirical", "Systems"),
                      evidence = list("trials", "reviews"), why = list("Costs drive adoption", "Field reliability"))),
  debate_questions = list("Q1", list("Q2")), recommended_mode = list("Round Table", "Delphi"),
  recommended_moderator = "Neutral", mode_rationale = list("Broad views", "then convergence"),
  rationale = list("Part one.", "Part two."), recommended_num_agents = "3")

test_that("the free-choice plan copes with fields sent as lists: one string each, and the page draws", {
  p <- .normalize_plan(LISTY, CFG)
  expect_equal(p$experts[[1]]$evidence, "trials; reviews"); expect_equal(p$experts[[1]]$role, "Health Economist")
  expect_equal(p$dimensions[[1]]$why, "Cost; Logistics"); expect_equal(p$dimensions[[1]]$importance, 0.8)
  expect_equal(p$recommended_mode, "Round Table"); expect_equal(p$rationale, "Part one.; Part two.")
  expect_equal(unlist(p$debate_questions), c("Q1", "Q2"))
  for (f in c("reasoning", "evidence", "why")) expect_length(p$experts[[1]][[f]], 1)
  expect_identical(plan_tidy(p), p)                                                  # idempotent
  p5 <- .normalize_plan_five_role(list(experts = list(list(role = "Challenger", lens = list("pharmacology", "statistics"),
                                                           evidence = list("RCTs", "cohorts")))), CFG)
  ch <- Filter(function(e) identical(e$name, "Challenger"), p5$experts)[[1]]
  expect_equal(ch$expertise, "pharmacology; statistics"); expect_equal(ch$evidence, "RCTs; cohorts")
  expect_no_error(plan_html(p)); expect_no_error(plan_to_text(p, "t"))
  ag <- agents_from_plan(CFG, p, c("deepseek", "mistral"))
  expect_true(all(vapply(ag, function(a) length(a$evidence %||% "") <= 1 && length(a$reasoning %||% "") <= 1, NA)))
})

test_that("the Planner tab draws such a plan -- also one saved before the fix, with list fields still in it", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    old <- .normalize_plan(LISTY, cfg); old$experts[[1]]$evidence <- c("trials", "reviews"); old$rationale <- c("a", "b")   # as saved before
    rv$plan <- old
    html <- paste(as.character(output$planner_view$html))
    expect_match(html, "trials; reviews", fixed = TRUE); expect_match(html, "a; b", fixed = TRUE)
  })
})
