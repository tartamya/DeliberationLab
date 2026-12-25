# The debate's objective reaches the moderator and the consensus, not only the
# Planner and the agents' turns (the user's request, 2026-12-25).

capture_prompt <- function(reply, env = parent.frame()) {
  seen <- new.env(); seen$prompts <- character(0)
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    seen$prompts <- c(seen$prompts, messages[[length(messages)]]$content)
    list(ok = TRUE, parsed = reply, provider = provider_id, model = "m", usage = list())
  }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()), envir = env)
  seen
}

test_that("every objective tells the consensus what to put first", {
  for (o in CFG$objectives) {
    expect_true(nzchar(o$synthesis_focus %||% ""), info = o$name)
    expect_true(nzchar(o$prompt_fragment %||% ""), info = o$name)
  }
  expect_match(objective_synthesis_block(CFG, "Brainstorming"), "Do not pick a single winner", fixed = TRUE)
  expect_match(objective_synthesis_block(CFG, "Research Agenda"), "open questions ranked by importance", fixed = TRUE)
  expect_match(objective_synthesis_block(CFG, "Risk Analysis"), "THE DELIBERATION'S OBJECTIVE: RISK ANALYSIS", fixed = TRUE)
  expect_match(objective_synthesis_block(CFG, "Risk Analysis"), "never which fields there are", fixed = TRUE)
  expect_equal(objective_synthesis_block(CFG, NULL), "")                   # none, or unknown: nothing added
  expect_equal(objective_synthesis_block(CFG, "No such objective"), "")
  expect_match(objective_moderator_line(CFG, "Red Teaming"), "shared objective is RED TEAMING", fixed = TRUE)
  expect_equal(objective_moderator_line(CFG, ""), "")
})

test_that("the moderator is told the objective; without one its prompt is as before", {
  seen <- capture_prompt(list(agreements = list("a"), nodes = list(), edges = list()))
  rt <- list(Proposer = "Solar fridges work.", Challenger = "Not in dust storms.")
  moderator_call(CFG, "Cold chains", rt, 1, "mistral", "k", "Panel Discussion", objective = "Risk Analysis")
  moderator_call(CFG, "Cold chains", rt, 1, "mistral", "k", "Panel Discussion")
  expect_match(seen$prompts[1], "shared objective is RISK ANALYSIS", fixed = TRUE)
  expect_false(grepl("shared objective", seen$prompts[2], fixed = TRUE))
  expect_equal(sub("The deliberation's shared objective is [^\n]*\n", "", seen$prompts[1]), seen$prompts[2])   # nothing else changed
  expect_match(seen$prompts[1], '"agreements": [string]', fixed = TRUE)                                         # same JSON asked for
})

test_that("the consensus is shaped by the objective, keeps its fields, and the rules still bind", {
  seen <- capture_prompt(list(consensus = "c", minority_report = "", open_questions = list(), recommendations = list()))
  consensus_engine(CFG, "Cold chains", "[Round 1] Proposer: ...", "mistral", "k", objective = "Brainstorming",
                   critical_rules = "Never invent evidence.")
  consensus_engine(CFG, "Cold chains", "[Round 1] Proposer: ...", "mistral", "k", critical_rules = "Never invent evidence.")
  p <- seen$prompts[1]
  expect_match(p, "THE DELIBERATION'S OBJECTIVE: BRAINSTORMING", fixed = TRUE)
  expect_match(p, "Do not pick a single winner", fixed = TRUE)
  expect_match(p, '{"consensus": string, "minority_report": string', fixed = TRUE)
  expect_lt(regexpr("THE DELIBERATION'S OBJECTIVE", p, fixed = TRUE), regexpr("CRITICAL RULES", p, fixed = TRUE))   # the rules come after
  expect_false(grepl("DELIBERATION'S OBJECTIVE", seen$prompts[2], fixed = TRUE))
})

test_that("the debate, the Consensus button and the Workbench pass the objective on", {
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "fallbacks = meta_fb, model = meta_mdl, objective = obj_name)", fixed = TRUE)
  expect_match(src, 'meta_key(),\n                              objective = input$objective %||% ""', fixed = TRUE)
  wb <- paste(readLines(file.path(APP, "R", "workbench.R"), warn = FALSE), collapse = "\n")
  expect_equal(lengths(regmatches(wb, gregexpr("objective = node$objective)", wb, fixed = TRUE))), 2L)
})
