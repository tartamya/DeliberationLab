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

test_that("the five-role panel still fixes mode and moderator", {
  # Its four seated roles ARE the Adversarial Scrutiny protocol, so a choice
  # cannot be honoured. The report must say that rather than echo the choice.
  five <- .normalize_plan_five_role(list(experts = list()), CFG,
            settings = list(mode = "Oxford", moderator = "Judge", objective = "Truth Seeking"))
  expect_equal(five$recommended_mode, "Adversarial Scrutiny")
  expect_equal(five$recommended_moderator, "Neutral")
  expect_equal(five$objective, "Truth Seeking")      # objective still applies
  expect_equal(.setting_origin(five, "mode"), "five_role")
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
