# The third panel design (the user's request, 1 Jan 2027): one expert per dimension, for
# analytical diversity. The Planner chooses the dimensions and seats one owner for each,
# no two with the same reasoning style; each participant is told which dimension it leads
# on; only ticked dimensions get a seat. The models are scripted: no AI call is made.

DP_DIM <- function(n, imp = 0.7) list(name = n, importance = imp, why = paste("why", n))
DP_PARSED <- list(
  dimensions = list(DP_DIM("Economics", 0.9), DP_DIM("Safety & Risk", 0.8), DP_DIM("Ethics", 0.6)),
  experts = list(   # out of order, one style repeated, one dimension with no expert, one expert for a dimension not in the plan
    list(dimension = "Safety & Risk", role = "Risk Analyst", lens = "clinical safety", reasoning = "Bayesian", evidence = "Trials", why = "harms"),
    list(dimension = "economics", role = "Health Economist", lens = "health economics", reasoning = "Bayesian", evidence = "Cost studies", why = "money"),
    list(dimension = "Astrology", role = "Stargazer", lens = "stars", reasoning = "Optimist", evidence = "Charts", why = "no")),
  debate_questions = list("Is it worth it?"), recommended_mode = "Round Table", recommended_moderator = "Neutral",
  mode_rationale = "Several angles.", rationale = "r")

test_that("the prompt asks for one expert per dimension, each with a different reasoning style", {
  m <- build_planner_messages_dimensions("Should clinics adopt AI triage?", CFG, n_dims = 4, settings = list(mode = "Oxford"))
  sys <- m[[1]]$content; usr <- m[[2]]$content
  expect_match(sys, "ONE expert per discussion dimension", fixed = TRUE)
  expect_match(sys, "DIFFERENT reasoning style", fixed = TRUE)
  expect_match(sys, '"dimension": string', fixed = TRUE)
  expect_match(sys, "Set `recommended_mode` to exactly this", fixed = TRUE)          # the user's chosen mode is honoured
  expect_match(usr, "choose about 4 dimensions", fixed = TRUE)
})

test_that("the plan: one owner per dimension, in the dimensions' order, no two reasoning styles alike", {
  p <- .normalize_plan_dimensions(DP_PARSED, CFG, settings = list())
  expect_equal(p$panel, "dimensions")
  expect_equal(vapply(p$experts, `[[`, "", "dimension"), c("Economics", "Safety & Risk", "Ethics"))   # ordered; Astrology gone
  expect_equal(p$experts[[1]]$role, "Health Economist"); expect_equal(p$experts[[1]]$expertise, "health economics")
  st <- vapply(p$experts, `[[`, "", "reasoning")
  expect_false(anyDuplicated(tolower(st)) > 0)
  expect_equal(st[1], "Bayesian")                                                    # the first keeps its style
  expect_true(isTRUE(p$experts[[3]]$auto))                                           # Ethics: filled from the role library
  expect_equal(p$recommended_num_agents, 3L)
  notes <- paste(unlist(p$panel_notes), collapse = " ")
  expect_match(notes, "reasoning style Bayesian was already taken", fixed = TRUE)
  expect_match(notes, "1 expert(s) named a dimension not in the plan", fixed = TRUE)
  expect_match(notes, "1 dimension(s) had no expert", fixed = TRUE)
  expect_equal(p$recommended_mode, "Round Table")                                    # mode stays a free choice
  expect_equal(.normalize_plan_dimensions(DP_PARSED, CFG, settings = list(mode = "Oxford"))$recommended_mode, "Oxford")
})

test_that("too many dimensions are capped; a dimension added later gets an owner; other panels are untouched", {
  many <- DP_PARSED; many$dimensions <- lapply(paste("Dim", 1:11), DP_DIM); many$experts <- list()
  p <- .normalize_plan_dimensions(many, CFG)
  expect_length(p$dimensions, 8); expect_length(p$experts, 8)
  expect_match(paste(unlist(p$panel_notes), collapse = " "), "first 8 were kept", fixed = TRUE)
  p2 <- .normalize_plan_dimensions(DP_PARSED, CFG)
  p2$dimensions <- c(p2$dimensions, list(DP_DIM("Law & Regulation")))                # as the Problem tab adds one
  p2 <- plan_fill_dimension_owners(p2, CFG)
  expect_equal(vapply(p2$experts, `[[`, "", "dimension"), c("Economics", "Safety & Risk", "Ethics", "Law & Regulation"))
  free <- list(panel = "free", dimensions = list(DP_DIM("X")), experts = list(list(role = "A")))
  expect_identical(plan_fill_dimension_owners(free, CFG), free)
})

test_that("without the AI planner: the heuristic seats one library expert per dimension", {
  h <- planner_heuristic_dimensions("the economics and safety of nuclear power", CFG, n = 4)
  expect_equal(h$panel, "dimensions"); expect_length(h$dimensions, 4); expect_length(h$experts, 4)
  expect_equal(vapply(h$experts, `[[`, "", "dimension"), vapply(h$dimensions, `[[`, "", "name"))
  st <- vapply(h$experts, `[[`, "", "reasoning"); expect_false(anyDuplicated(tolower(st)) > 0)
  e <- load_app_env()
  orig <- e$llm_json; assign("llm_json", function(...) list(ok = FALSE, error = "HTTP 503"), envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  r <- e$run_planner("nuclear power", CFG, "mistral", "k", n_agents_hint = 3, panel = "dimensions", use_cache = FALSE)
  expect_equal(r$plan$panel, "dimensions"); expect_length(r$plan$experts, 3)
  expect_match(r$error, "used heuristic", fixed = TRUE)
})

test_that("the AI planner is asked for this panel and its reply becomes the plan", {
  e <- load_app_env(); seen <- new.env()
  orig <- e$llm_json; assign("llm_json", function(cfg, provider_id, messages, api_key, ...) { seen$sys <- messages[[1]]$content
    list(ok = TRUE, parsed = DP_PARSED, provider = provider_id, model = "m") }, envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  r <- e$run_planner("AI triage", CFG, "mistral", "k", panel = "dimensions", use_cache = FALSE)
  expect_match(seen$sys, "ONE expert per discussion dimension", fixed = TRUE)
  expect_equal(vapply(r$plan$experts, `[[`, "", "dimension"), c("Economics", "Safety & Risk", "Ethics"))
})

test_that("participants carry their lead dimension, and their instructions say so", {
  p <- .normalize_plan_dimensions(DP_PARSED, CFG)
  ag <- agents_from_plan(CFG, p, c("mistral", "deepseek"))
  expect_equal(vapply(ag, `[[`, "", "dimension"), c("Economics", "Safety & Risk", "Ethics"))
  pers <- build_persona(ag[[1]], CFG)
  expect_match(pers, "Your lead dimension: Economics.", fixed = TRUE)
  expect_match(pers, "Other participants lead on the other dimensions", fixed = TRUE)
  d <- agents_to_df(ag); expect_equal(d$`Leads on`, c("Economics", "Safety & Risk", "Ethics"))
  # a free-choice participant is unchanged: no lead line, no extra column
  free <- agents_from_plan(CFG, list(experts = list(list(role = "Health Economist"))), "mistral")
  expect_null(free[[1]]$dimension); expect_false(grepl("lead dimension", build_persona(free[[1]], CFG), fixed = TRUE))
  expect_false("Leads on" %in% names(agents_to_df(free)))
})

test_that("the plan report names the panel and who leads on what", {
  p <- .normalize_plan_dimensions(DP_PARSED, CFG)
  tx <- plan_to_text(p, "AI triage")
  expect_match(tx, "Panel: one expert per dimension (analytical diversity)", fixed = TRUE)
  expect_match(tx, "Health Economist [leads on: Economics] [lens: health economics]", fixed = TRUE)
  expect_match(plan_html(p), "one expert per dimension (analytical diversity)", fixed = TRUE)
  expect_match(plan_html(p), "[leads on: Safety &amp; Risk]", fixed = TRUE)
})

test_that("the Planner tab: the third design, seats only for ticked dimensions (testServer)", {
  e <- load_app_env()
  orig <- e$llm_json; assign("llm_json", function(cfg, provider_id, messages, api_key, ...) list(ok = TRUE, parsed = DP_PARSED, provider = provider_id, model = "m"), envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should clinics adopt AI triage?", problem_details = "", panel_design = "dimensions", planner_n_hint = 3,
                      mode = "Round Table", moderator = "Neutral", objective = "", active_providers = c("mistral", "deepseek"))
    session$setInputs(run_planner = 1)
    expect_equal(rv$plan$panel, "dimensions"); expect_length(rv$plan$experts, 3)
    v <- paste(as.character(output$planner_view$html))
    expect_match(v, "Experts -- one per dimension", fixed = TRUE); expect_match(v, "[leads on: Economics]", fixed = TRUE)
    invisible(output$dimensions_view)
    session$setInputs(active_dimensions = c("Economics", "Safety & Risk", "Ethics"))
    session$setInputs(active_dimensions = c("Economics", "Ethics"))                  # Safety unticked
    session$setInputs(apply_plan_agents = 1)
    expect_equal(vapply(rv$agents, `[[`, "", "dimension"), c("Economics", "Ethics"))
  })
})

test_that("editing a participant keeps the dimension it leads on (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    rv$agents <- agents_from_plan(cfg, .normalize_plan_dimensions(DP_PARSED, cfg), "mistral")
    session$setInputs(agents_table_rows_selected = 2)
    session$setInputs(ag_name = "Risk lead", ag_role = "Custom", ag_expertise = "clinical safety", ag_reasoning = "Skeptic",
                      ag_evidence = "Trials", ag_rules = "", critical_rules = "", ag_apply_rules = TRUE, ag_goal = "",
                      ag_creativity = 0.5, ag_skepticism = 0.5, ag_risk = 0.5, ag_confidence = 0.5, ag_prompt = "",
                      ag_provider = "mistral", ag_add = 1)
    expect_equal(rv$agents[[2]]$name, "Risk lead")
    expect_equal(rv$agents[[2]]$dimension, "Safety & Risk")
  })
})
