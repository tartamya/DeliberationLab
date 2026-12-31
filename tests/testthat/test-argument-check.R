# Flaws in the debate's reasoning, by the taxonomy's argument-stage types
# (R/argument_check.R; phase 4 of the problem-structure work, the user's
# design, 2026-12-26). The moderator is scripted.

AC_ROUND <- list(
  Engineer = "Only two options exist: build the reservoir or accept shortages. Since we already spent 20 million on studies, we must build it.",
  Hydrologist = "Recharge is cheaper per cubic metre, and pilot data from the basin show aquifer levels rising after two wet seasons.")
AC_FLAGS <- list(
  list(type = 5, agent = "Engineer", quote = "Only two options exist: build the reservoir or accept shortages", why = "Recharge and demand management are left out."),
  list(type = 71, agent = "engineer", quote = "since we already spent 20 million on studies", why = "Past spending is sunk."),      # case of name and quote differ
  list(type = 5, agent = "Hydrologist", quote = "Only two options exist", why = "wrong speaker"),                               # not in this speaker's turn
  list(type = 1, agent = "Engineer", quote = "build the reservoir", why = "problem-stage only"),                                # not an argument-stage type
  list(type = 999, agent = "Engineer", quote = "build the reservoir", why = "unknown type"),
  list(type = 5, agent = "Farmer", quote = "Only two options exist", why = "not a speaker"),
  list(type = 27, agent = "Engineer", quote = "we", why = "too short"),
  list(type = 5, agent = "Engineer", quote = "Only two options exist: build the reservoir or accept shortages", why = "duplicate"))

test_that("the argument-stage types and the moderator's prompt", {
  ts <- arg_types(CFG)
  expect_length(ts, 26)
  expect_true(all(vapply(ts, function(t) "argument" %in% unlist(t$stages), NA)))
  expect_equal(arg_type(CFG, "87")$name, "Motte-and-Bailey"); expect_null(arg_type(CFG, 1)); expect_null(arg_type(CFG, "x"))
  ap <- arg_prompt(CFG)
  expect_match(ap$block, "5. False Dichotomy:", fixed = TRUE); expect_match(ap$block, "SHORT VERBATIM quote", fixed = TRUE)
  expect_no_match(ap$block, "1. Incommensurable", fixed = TRUE)
  expect_match(ap$field, "argument_issues", fixed = TRUE)
  expect_equal(arg_prompt(list())$block, "")
})

test_that("only flags that check out are kept", {
  r <- arg_clean(AC_FLAGS, CFG, AC_ROUND, 2)
  expect_equal(vapply(r$issues, `[[`, "", "name"), c("False Dichotomy", "Sunk-Cost Fallacy"))
  expect_equal(r$issues[[2]]$agent, "Engineer"); expect_equal(r$issues[[1]]$round, 2L); expect_equal(r$issues[[1]]$method, "reframing")
  expect_equal(r$dropped, 6L)
  many <- rep(list(AC_FLAGS[[1]]), 3); many[[2]]$quote <- "build the reservoir or accept"; many[[3]]$quote <- "we must build it"
  expect_length(arg_clean(c(many, list(modifyList(AC_FLAGS[[2]], list(type = 85)), modifyList(AC_FLAGS[[2]], list(type = 86)),
                                       modifyList(AC_FLAGS[[2]], list(type = 87)))), CFG, AC_ROUND, 1)$issues, ARG_MAX_PER_ROUND)
  expect_length(arg_clean(NULL, CFG, AC_ROUND, 1)$issues, 0)
})

test_that("moderator_call asks for and checks the flags", {
  got <- new.env()
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) { got$prompt <- messages[[1]]$content
    list(ok = TRUE, provider = provider_id, usage = list(),
         parsed = list(agreements = list(), disagreements = list("x"), fallacies = list("free text"), nodes = list(), edges = list(),
                       argument_issues = AC_FLAGS)) }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  m <- moderator_call(CFG, "Water", AC_ROUND, 2, "mistral", "k", "Panel Discussion")
  expect_match(got$prompt, "ARGUMENT CHECK", fixed = TRUE); expect_match(got$prompt, "\"argument_issues\": [{", fixed = TRUE)
  expect_length(m$data$argument_issues, 2); expect_equal(m$data$argument_issues_dropped, 6L)
  expect_equal(unlist(m$data$fallacies), "free text")                                  # unchanged
})

test_that("the flagged speaker is told next round; nobody else, and not later", {
  hist <- list(list(round = 1L, agent = "Engineer", text = AC_ROUND$Engineer),
               list(round = 1L, agent = "Hydrologist", text = AC_ROUND$Hydrologist,
                    moderator = list(argument_issues = arg_clean(AC_FLAGS, CFG, AC_ROUND, 1)$issues)))
  b <- arg_turn_block(hist, "Engineer", 2)
  expect_match(b, "REASONING CHECK", fixed = TRUE); expect_match(b, "- False Dichotomy: \"Only two options exist", fixed = TRUE)
  expect_match(b, "Do not repeat the point unchanged", fixed = TRUE)
  expect_equal(arg_turn_block(hist, "Hydrologist", 2), "")
  expect_equal(arg_turn_block(hist, "Engineer", 3), "")
  expect_length(arg_issues(hist), 2)
  expect_match(arg_summary_text(hist), "2 reasoning flags checked against the transcript: ", fixed = TRUE)
  expect_equal(arg_summary_text(list()), "")
})

test_that("a flag reaches the judge only for the claim it concerns", {
  fl <- arg_clean(AC_FLAGS, CFG, AC_ROUND, 1)$issues
  claim <- list(proposer_agent = "Engineer", round_created = 1L, claim_text = "Only two options exist: the reservoir or shortages.", current_text = "Only two options exist: the reservoir or shortages.")
  expect_true(arg_matches_claim(fl[[1]], claim)); expect_false(arg_matches_claim(fl[[2]], claim))
  expect_false(arg_matches_claim(fl[[1]], modifyList(claim, list(proposer_agent = "Hydrologist"))))
  expect_false(arg_matches_claim(fl[[1]], modifyList(claim, list(round_created = 2L))))
  ln <- arg_dossier_lines(fl, claim)
  expect_length(ln, 1); expect_match(ln, "Moderator's reasoning flag (round 1): False Dichotomy", fixed = TRUE)
  expect_match(ln, "A flag, not a ruling", fixed = TRUE)
  cae <- list(claims = list(`CLM-000001` = c(claim, list(claim_type = "FACTUAL", criticality = "CRITICAL", scope = list(population = "", context = "", conditions = list()),
                                                          assumptions = list(), challenge_ids = character(0), response_ids = character(0),
                                                          supporting_evidence_ids = character(0), opposing_evidence_ids = character(0)))),
              argument_flags = fl, tasks = list(), challenges = list(), responses = list(), evidence = list())
  expect_match(.claim_dossier(cae, "CLM-000001"), "reasoning flag (round 1): False Dichotomy", fixed = TRUE)
  cae$argument_flags <- NULL
  expect_no_match(.claim_dossier(cae, "CLM-000001"), "reasoning flag", fixed = TRUE)
})

test_that("reports and Run Integrity show the checked flags", {
  iss <- arg_clean(AC_FLAGS, CFG, AC_ROUND, 1)
  hist <- list(list(round = 1L, agent = "Hydrologist", text = "t",
                    moderator = list(agreements = list(), fallacies = list(), argument_issues = iss$issues, argument_issues_dropped = iss$dropped)))
  expect_match(moderator_comments_text(hist), "Reasoning flags (checked): False Dichotomy -- Engineer", fixed = TRUE)
  expect_match(as.character(moderator_comments_html(hist)), "Reasoning flags (checked)", fixed = TRUE)
  f <- .check_argument_flags(hist)
  expect_equal(f$status, "warn"); expect_match(f$detail, "2 kept; 6 raised by the moderator did not check out")
  hist[[1]]$moderator$argument_issues_dropped <- 1L
  expect_equal(.check_argument_flags(hist)$status, "ok")
  expect_null(.check_argument_flags(list(list(round = 1L, moderator = list(agreements = list())))))   # before phase 4: not recorded
  old <- list(list(round = 1L, agent = "A", text = "t", moderator = list(fallacies = list("x"))))
  expect_no_match(moderator_comments_text(old), "Reasoning flags", fixed = TRUE)
})

test_that("the app: flags are logged, shown, sent to the speaker next round, and can be turned off (testServer)", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  rec <- new.env(); rec$turns <- character(0)
  orig <- get("safe_api_post", envir = e)
  mod_json <- jsonlite::toJSON(list(summary = "s", nodes = list(), edges = list(), fallacies = list(),
    argument_issues = list(list(type = 5, agent = "Engineer", quote = "Only two options exist", why = "Others are left out."))), auto_unbox = TRUE)
  assign("safe_api_post", function(url, headers, body, ...) {
    all <- paste(vapply(body$messages, function(m) as.character(m$content %||% ""), ""), collapse = "\n")
    txt <- if (grepl("ARGUMENT CHECK", all, fixed = TRUE)) as.character(mod_json) else { rec$turns <- c(rec$turns, all)
      "Only two options exist: build it or suffer. Confidence: 60%" }
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = txt), finish_reason = "stop")),
                               usage = list(prompt_tokens = 900, completion_tokens = 100)))
  }, envir = e)
  assign("ollama_unload_all", function(...) character(0), envir = e)
  withr::defer(assign("safe_api_post", orig, envir = e))
  shiny::testServer(e$server, {
    run <- function(fb, click) {
      rec$turns <- character(0)
      session$setInputs(arg_feedback = fb)
      session$flushReact(); delib_ready(rv); session$setInputs(run_discussion = click)
      for (i in 1:80) { later::run_now(0.05); session$flushReact(); if (!isTRUE(rv$running)) break }
    }
    session$setInputs(active_providers = c("deepseek", "mistral"), meta_provider = "deepseek", meta_model = "deepseek-chat",
      topic = "Water for the city", problem_details = "", critical_rules = "", apply_rules_debate = FALSE,
      apply_rules_consensus = FALSE, debate_title = "", mode = "Panel Discussion", moderator = "Neutral",
      objective = cfg_names(CFG$objectives)[1], n_rounds = 2, max_tokens = 4096, temperature = 0.7, reasoning_effort_idx = 2,
      language = "", auto_stop = FALSE, use_cache = FALSE, coordinator = "", narrative_type = "", narrative_type_custom = "",
      panel_design = "free", cae_live_level = "off")
    rv$ui_keys <- list(deepseek = "k", mistral = "k")
    rv$agents <- list(agent_from_role(CFG, "Steelman", provider = "deepseek", overrides = list(name = "Engineer")),
                      agent_from_role(CFG, "Steelman", provider = "mistral", overrides = list(name = "Hydrologist")))
    run(TRUE, 1)
    expect_equal(length(rv$history), 4)
    m1 <- rv$history[[2]]$moderator
    expect_length(m1$argument_issues, 1); expect_equal(m1$argument_issues[[1]]$name, "False Dichotomy")
    r2 <- Filter(function(h) h$round == 2, rv$history)
    expect_equal(r2[[1]]$arg_feedback, "False Dichotomy"); expect_null(r2[[2]]$arg_feedback)
    expect_equal(sum(grepl("REASONING CHECK", rec$turns, fixed = TRUE)), 1L)           # the Engineer's second turn only
    expect_match(paste(as.character(output$moderator_view$html)), "Reasoning flags (checked against the transcript)", fixed = TRUE)
    run(FALSE, 2)
    expect_equal(sum(grepl("REASONING CHECK", rec$turns, fixed = TRUE)), 0L)
    expect_length(rv$history[[2]]$moderator$argument_issues, 1)                         # still detected, just not sent
  })
})

test_that("the Debate Quality scorecard counts checked flags when the free-text list is empty", {
  kg <- list(nodes = data.frame(id = c("n1", "n2"), type = c("Claim", "Claim"), label = c("a", "b"), round = 1, stringsAsFactors = FALSE),
             edges = data.frame(from = "n1", to = "n2", relation = "Supports", round = 1, stringsAsFactors = FALSE))
  fl <- arg_clean(AC_FLAGS, CFG, AC_ROUND, 1)$issues
  raw <- function(h) Filter(function(d) d$name == "Reasoning integrity", debate_quality(h, kg)$dims)[[1]]$raw
  h <- function(m) list(list(round = 1L, agent = "A", text = "t", moderator = m))
  expect_equal(raw(h(list(fallacies = list(), argument_issues = fl))), "2 fallacies flagged in 1 turn")         # typed field only
  expect_equal(raw(h(list(fallacies = list("x", "y", "z"), argument_issues = fl))), "3 fallacies flagged in 1 turn")   # the longer, not the sum
  expect_equal(raw(h(list(fallacies = list("x")))), "1 fallacies flagged in 1 turn")                           # before phase 4: as before
})
