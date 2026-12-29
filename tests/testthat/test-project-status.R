# The project status on the Home tab (R/project_status.R; the user's request,
# 2026-12-27): one line per step, "Step .... state", with a line of detail.

ps_state <- function(st, key) st$state[st$key == key]
ps_detail <- function(st, key) st$detail[st$key == key]

test_that("an empty project: the required steps are not done, the optional ones not used; the topic is next", {
  st <- project_status(list())
  expect_equal(st$key, c("topics", "problem", "topic", "planner", "dimensions", "panel", "setup", "debate",   # the tabs' order (2026-12-28)
                         "kg", "consensus", "claims", "amap", "rca", "hypotheses", "invention", "options", "saved", "reports"))
  expect_equal(st$tab[st$key == "dimensions"], "Planner")                                    # a card on the Planner tab now
  expect_true(all(st$state[st$required] == "not done yet"))
  expect_true(all(st$state[st$key %in% c("problem", "topics", "invention", "claims", "rca")] == "not used"))
  expect_equal(project_next_step(st)$key, "topic")
  expect_equal(ps_state(st, "amap"), "not available")
})

test_that("a project part way: topic and plan done, panel not built, the plan out of date when the topic changes", {
  plan <- list(dimensions = list(list(name = "Cost"), list(name = "Safety")), experts = list(list(role = "Economist")),
               debate_questions = list("q1"), recommended_mode = "Panel Discussion")
  s <- list(topic = "Meter water?", plan = plan, plan_topic = "Meter water?", mode = "Panel Discussion", moderator = "Neutral",
            objective = "Truth Seeking", n_rounds = 3)
  st <- project_status(s)
  expect_equal(ps_state(st, "topic"), "done"); expect_equal(ps_state(st, "planner"), "done")
  expect_match(ps_detail(st, "planner"), "2 dimensions, 1 expert, 1 question; recommends Panel Discussion", fixed = TRUE)
  expect_equal(ps_state(st, "panel"), "not done yet"); expect_equal(project_next_step(st)$key, "panel")
  expect_equal(ps_state(st, "dimensions"), "done"); expect_match(ps_detail(st, "dimensions"), "All 2 of the plan's dimensions", fixed = TRUE)
  expect_equal(ps_state(project_status(modifyList(s, list(active_dimensions = character(0)))), "dimensions"), "not done yet")   # all unticked
  s$topic <- "Meter all water?"
  st2 <- project_status(s)
  expect_equal(ps_state(st2, "planner"), "out of date"); expect_equal(project_next_step(st2)$key, "planner")
})

test_that("a finished debate: rounds, turns, panel, consensus; running and stopped-early states", {
  ag <- list(list(name = "Asha", role = "Economist", provider = "mistral"), list(name = "Ravi", role = "Engineer", provider = "glm"))
  h <- list(list(round = 1), list(round = 1), list(round = 2), list(round = 2))
  s <- list(topic = "t", plan = list(dimensions = list(list(name = "Cost"))), agents = ag, roster_ready = TRUE, mode = "m", n_rounds = 2,
            history = h, consensus = list(consensus = "Stage it.", recommendations = list("a", "b")))
  st <- project_status(s)
  expect_match(ps_detail(st, "panel"), "2 participants: Asha (Economist, mistral); Ravi (Engineer, glm)", fixed = TRUE)
  expect_equal(ps_detail(st, "debate"), "2 rounds, 4 turns")
  expect_match(ps_detail(st, "consensus"), "Generated: 2 recommendations -- Stage it.", fixed = TRUE)
  expect_null(project_next_step(st))
  expect_match(ps_detail(project_status(modifyList(s, list(n_rounds = 4))), "debate"), "2 rounds of 4 (stopped early)", fixed = TRUE)
  run <- project_status(modifyList(s, list(running = TRUE, consensus = list())))
  expect_equal(ps_state(run, "debate"), "in progress"); expect_match(ps_detail(run, "debate"), "^Running: round 2 of 2, 4 turns")
  expect_equal(ps_state(project_status(modifyList(s, list(roster_ready = FALSE))), "panel"), "not done yet")                 # the starter panel
  expect_equal(ps_state(project_status(modifyList(s, list(roster_ready = FALSE, roster_stale = TRUE))), "panel"), "out of date")   # built for an earlier plan
})

test_that("the optional steps: problem (drafted, analysed, sent, changed), Topic Finder, claims and the argument map", {
  p <- list(original = "Water is short.", name = "Water")
  expect_equal(ps_state(project_status(list(prob = p)), "problem"), "in progress")
  expect_match(ps_detail(project_status(list(prob = p)), "problem"), "drafted, not analysed yet", fixed = TRUE)
  p$analysis <- list(statement = "Reduce household demand by 15%.")
  expect_match(ps_detail(project_status(list(prob = p)), "problem"), "analysed, not sent to the Planner yet", fixed = TRUE)
  p <- prob_mark_used(p, "debate", "Reduce household demand by 15%.")
  expect_equal(ps_state(project_status(list(prob = p)), "problem"), "done")
  expect_match(ps_detail(project_status(list(prob = p, topic = "Reduce household demand by 15%.")), "topic"), "(from the problem definition)", fixed = TRUE)   # older saves: inferred
  p$analysis$statement <- "Reduce demand by 20%."
  expect_equal(ps_state(project_status(list(prob = p)), "problem"), "out of date")
  expect_match(ps_detail(project_status(list(tf_issues = 10, tf_doc = "report.pdf")), "topics"), "10 issues found in report.pdf", fixed = TRUE)
  expect_equal(ps_state(project_status(list(topic = "t", topic_source = "topic_finder")), "topics"), "done")
  expect_match(ps_detail(project_status(list(topic = "t", topic_source = "topic_finder")), "topic"), "(from the Topic Finder)", fixed = TRUE)
  cae <- cae_new("D1", topic = "t")
  cae <- register_claim(cae, new_claim("Metering cut demand.", "A", 1)); cae$completed_at <- Sys.time()
  st <- project_status(list(topic = "t", cae = cae))
  expect_equal(ps_state(st, "claims"), "done"); expect_match(ps_detail(st, "claims"), "^1 claim, 0 objections")
  expect_equal(ps_state(st, "amap"), "done"); expect_match(ps_detail(st, "amap"), "^1 position")
})

test_that("the status as HTML and text, in the 'Step .... state' style", {
  st <- project_status(list(topic = "t"))
  h <- project_status_html(st, "My project", go_input = "ps_go")
  expect_match(h, "My project", fixed = TRUE); expect_match(h, "of 7 required steps done", fixed = TRUE)
  expect_match(h, "next: Planner", fixed = TRUE); expect_match(h, "Shiny.setInputValue('ps_go', 'Planner'", fixed = TRUE)
  expect_match(h, "class='ps-dots'", fixed = TRUE)
  tx <- project_status_text(st)
  expect_match(tx[st$key == "problem"], "^Problem definition \\.{3,} not used\n    Optional")
  expect_match(tx[1], "^Topic finding \\.{3,} not used")
  expect_match(tx[st$key == "planner"], "^Planner \\.{3,} not done yet")
  expect_match(project_status_html(project_status(list())), "Current debate (not saved)", fixed = TRUE)
})

test_that("the Home tab shows the status of the current project and follows it (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = ""); session$flushReact()
    h <- paste(as.character(output$project_status$html))
    expect_match(h, "next: Debate topic", fixed = TRUE)
    session$setInputs(topic = "Should the city meter water?")
    rv$plan <- list(dimensions = list(list(name = "Cost")), experts = list(), debate_questions = list())
    session$flushReact()
    h <- paste(as.character(output$project_status$html))
    expect_match(h, "next: Participants / panel", fixed = TRUE)
    session$setInputs(ps_go = "Planner")                                   # a step's link opens its tab (no error)
  })
})
