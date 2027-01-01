# Methods and reproducibility (the user's request, 1 Jan 2027; R/methods_record.R): the nine
# questions a reader asks of an experiment, answered from the protocol recorded when the run
# starts (with each seat's system prompt as sent) and from what the run produced.

MR_AG <- function(name, provider, ...) modifyList(list(name = name, role = name, provider = provider, model = "", expertise = "x", reasoning = "Bayesian",
                                             evidence = "Trials", constraints = "", rules = "", apply_rules = TRUE, prompt = "", history_view = "",
                                             digest_rounds = 0L), list(...))
MR_SET <- list(mode = "Panel Discussion", moderator = "Neutral", objective = "Truth Seeking", n_rounds = 2, auto_stop = FALSE, temperature = 0.7,
               max_tokens = 4096, reasoning_effort = "medium", language = "", use_cache = FALSE, meta_provider = "mistral", meta_model = "mistral-small-latest",
               cae_level = "off", rules_debate = TRUE, rules_consensus = TRUE, panel_design = "free", dimensions = "Cost, Safety")
MR_SH <- list(topic = "Should cities charge for congestion?", problem_details = "Three cities.", critical_rules = "Rule one.\nRule two.", objective_fragment = "")
MR_T <- function(agent, provider, round, model = "m1", text = NULL) list(round = round, agent = agent, provider = provider, model = model, ok = TRUE,
                                                                        text = text %||% paste(agent, "argues. Confidence: 70%"))

test_that("the protocol: settings, shared material and each seat, with its web access and rules", {
  ag <- list(MR_AG("Economist", "deepseek"), MR_AG("Auditor", "perplexity", history_view = "claims_digest", digest_rounds = 2L),
             MR_AG("Skeptic", "glm", rules = "Only mine."), MR_AG("Free", "mistral", apply_rules = FALSE, prompt = "Be brief."))
  p <- protocol_new(MR_SET, MR_SH, ag, CFG, app = list(version = "v1"))
  expect_equal(names(p$seats), c("Economist", "Auditor", "Skeptic", "Free"))
  expect_true(p$seats$Auditor$web); expect_false(p$seats$Economist$web)                 # Perplexity searches; DeepSeek does not
  expect_equal(vapply(p$seats, `[[`, "", "rules"), c(Economist = "shared", Auditor = "shared", Skeptic = "own", Free = "none"))
  expect_true(p$seats$Free$extra_instructions); expect_equal(nchar(p$shared$md5), 12)
  p2 <- protocol_note_prompt(p, "Economist", list(list(role = "system", content = "You are the Economist."), list(role = "user", content = "round 1")))
  p2 <- protocol_note_prompt(p2, "Economist", list(list(role = "system", content = "You are the Economist."), list(role = "user", content = "round 2")))
  expect_equal(p2$seats$Economist$system_prompt, "You are the Economist."); expect_length(p2$seats$Economist$prompt_md5, 1)   # same every turn
  p3 <- protocol_note_prompt(p2, "Economist", list(list(role = "system", content = "Changed.")))
  expect_length(p3$seats$Economist$prompt_md5, 2); expect_equal(p3$seats$Economist$system_prompt, "You are the Economist.")   # the first kept in full
  expect_identical(protocol_note_prompt(p, "Nobody", list(list(role = "system", content = "x"))), p)
  expect_null(protocol_note_prompt(NULL, "Economist", list()))
})

mr_full <- function(human = NULL, replicates = NULL, cae = NULL) {
  ag <- list(MR_AG("Economist", "deepseek"), MR_AG("Auditor", "perplexity", history_view = "claims_digest", digest_rounds = 1L))
  p <- protocol_new(MR_SET, MR_SH, ag, CFG, app = list(version = "development copy, commit abc1234", r = "R 4.4.3", config = "0123456789ab"))
  for (n in names(p$seats)) p <- protocol_note_prompt(p, n, list(list(role = "system", content = paste("You are", n))))
  h <- list(MR_T("Economist", "deepseek", 1L, "deepseek-chat"), MR_T("Auditor", "perplexity", 1L, "sonar", "Audit.\nSources: [1] x"),
            MR_T("Economist", "deepseek", 2L, "deepseek-chat"), MR_T("Auditor", "perplexity", 2L, "sonar", "No sources this time."))
  h[[4]]$moderator <- list(nodes = list()); h[[2]]$moderator <- list(nodes = list())
  usage <- list(list(call_type = "moderator", agent = "", provider = "mistral", model = "mistral-small-latest"),
                list(call_type = "consensus", agent = "", provider = "mistral", model = "mistral-small-latest"))
  con <- list(consensus = "c", minority_report = "The Auditor doubts the revenue figures.",
              resolution_audit = list(verdict_label = "Yes, with conditions", warnings = character(0)))
  methods_record(p, h, usage, con, cae, replicates, human, list(), CFG)
}

test_that("the nine answers from a recorded run: each with a status, gaps stated", {
  r <- mr_full()
  expect_length(r$items, 9)
  s <- setNames(vapply(r$items, `[[`, "", "status"), vapply(r$items, `[[`, "", "id"))
  expect_equal(unname(s[c("models", "prompts", "material", "web", "rounds", "consensus")]), rep("recorded", 6))
  expect_equal(unname(s[c("refs", "replicates", "human")]), c("partly", "not done", "not done"))
  L <- function(id) paste(Filter(function(i) i$id == id, r$items)[[1]]$lines, collapse = "\n")
  expect_match(L("models"), "Economist: deepseek / deepseek-chat (2 turns)", fixed = TRUE)
  expect_match(L("models"), "consensus: mistral / mistral-small-latest (1 call)", fixed = TRUE)
  expect_match(L("models"), "temperature 0.7, output limit 4096 tokens, reasoning effort medium", fixed = TRUE)
  expect_match(L("prompts"), "same in every turn", fixed = TRUE); expect_match(L("prompts"), "Critical rules (2 lines", fixed = TRUE)
  expect_match(L("material"), "Auditor saw a conclusion-free claims digest instead of the transcript in rounds 1-1", fixed = TRUE)
  expect_match(L("material"), "Auditor could search the web", fixed = TRUE)
  expect_match(L("web"), "Auditor: 1 of 2 turns returned sources", fixed = TRUE); expect_match(L("web"), "The others (Economist) argued from training data", fixed = TRUE)
  expect_match(L("refs"), "Claim adjudication: not run", fixed = TRUE); expect_match(L("refs"), "No person checked the references", fixed = TRUE)
  expect_match(L("rounds"), "Rounds: 2 run of 2 planned.", fixed = TRUE); expect_match(L("rounds"), "round 1: Economist -> Auditor", fixed = TRUE)
  expect_match(L("rounds"), "Moderator (Neutral) summarised 2 rounds.", fixed = TRUE)
  expect_match(L("consensus"), "No vote was taken. One synthesis call (mistral / mistral-small-latest)", fixed = TRUE)
  expect_match(L("consensus"), "Minority position recorded: The Auditor doubts", fixed = TRUE)
  expect_match(L("replicates"), "Not run: this is a single run", fixed = TRUE)
  expect_match(L("human"), "No human review recorded", fixed = TRUE)
  expect_equal(c(r$n_recorded, r$n_partly, r$n_missing), c(6L, 1L, 2L))
})

test_that("human review and replicates fill their answers", {
  hr <- human_review_new("Dr A. Rao -- health economist\nB. Shah", TRUE, c("references", "consensus"), "2027-01-02", "Two figures unsupported.")
  expect_equal(hr$reviewers[[1]]$name, "Dr A. Rao"); expect_equal(hr$reviewers[[1]]$role, "health economist"); expect_equal(hr$reviewers[[2]]$role, "")
  r <- mr_full(human = hr, replicates = list(runs = list(list(agents = list(list(name = "E", provider = "deepseek"))), list(agents = list(list(name = "E", provider = "deepseek")))),
                                             settings = list(mode = "Panel Discussion", rounds = 2, moderator = "Neutral", objective = "Truth Seeking", meta = "mistral / default"),
                                             agreement = list(method = "model", verdict_stable = TRUE), aborted = ""))
  it <- setNames(r$items, vapply(r$items, `[[`, "", "id"))
  expect_equal(it$human$status, "recorded"); expect_match(paste(it$human$lines, collapse = " "), "independent: not involved", fixed = TRUE)
  expect_match(paste(it$human$lines, collapse = " "), "Findings: Two figures unsupported.", fixed = TRUE)
  expect_match(paste(it$refs$lines, collapse = " "), "A person checked references", fixed = TRUE)
  expect_equal(it$replicates$status, "recorded")
  expect_match(paste(it$replicates$lines, collapse = " "), "2 runs in all: the original and 1 repeat", fixed = TRUE)
  expect_match(paste(it$replicates$lines, collapse = " "), "The same seats on the same providers in every run", fixed = TRUE)
  expect_match(paste(it$replicates$lines, collapse = " "), "verdict the same in every run", fixed = TRUE)
  inv <- mr_full(human = human_review_new("C. Iyer", FALSE, "transcript", "", ""))
  expect_equal(Filter(function(i) i$id == "human", inv$items)[[1]]$status, "partly")   # involved, not independent
})

test_that("a debate saved before protocols: answers from its turns and saved settings, marked", {
  st <- list(topic = "T", problem_details = "D", critical_rules = "R", apply_rules_debate = TRUE, apply_rules_consensus = FALSE,
             agents = list(MR_AG("Economist", "deepseek")), config = list(mode = "Town Hall", moderator = "Facilitator", n_rounds = 1, temperature = 0.7))
  p <- protocol_from_saved(st, CFG)
  expect_true(p$reconstructed)
  r <- methods_record(p, list(MR_T("Economist", "deepseek", 1L)), list(), NULL, NULL, NULL, NULL, list(), CFG)
  it <- setNames(r$items, vapply(r$items, `[[`, "", "id"))
  expect_equal(it$prompts$status, "not done"); expect_match(it$prompts$lines[1], "before the app recorded its protocol", fixed = TRUE)
  expect_equal(it$material$status, "partly"); expect_equal(it$rounds$status, "partly")
  expect_match(paste(it$rounds$lines, collapse = " "), "Mode: Town Hall", fixed = TRUE)
  expect_equal(it$consensus$status, "not done")
  r0 <- methods_record(NULL, list(MR_T("Economist", "deepseek", 1L)), list(), NULL, NULL, NULL, NULL, list(), CFG)
  expect_match(methods_text(r0), "App version not recorded", fixed = TRUE)
})

test_that("the page, the report and the reproducibility pack", {
  r <- mr_full()
  h <- as.character(methods_html(r))
  expect_match(h, "Methods and reproducibility", fixed = TRUE); expect_match(h, "NOT DONE", fixed = TRUE)
  expect_match(h, "development copy, commit abc1234; R 4.4.3; configuration 0123456789ab", fixed = TRUE)
  tx <- methods_text(r)
  expect_match(tx, "1. Which exact LLMs and model versions participated? [RECORDED]", fixed = TRUE)
  expect_match(tx, "9. Were the evaluations performed by independent human reviewers? [NOT DONE]", fixed = TRUE)
  ag <- list(MR_AG("Economist", "deepseek")); p <- protocol_new(MR_SET, MR_SH, ag, CFG)
  p <- protocol_note_prompt(p, "Economist", list(list(role = "system", content = "You are the Economist, full prompt.")))
  pack <- methods_pack_text(r, p)
  expect_match(pack, "SYSTEM PROMPT -- Economist (deepseek / default", fixed = TRUE)
  expect_match(pack, "You are the Economist, full prompt.", fixed = TRUE)
  expect_match(pack, "--- critical rules ---\nRule one.\nRule two.", fixed = TRUE)
  con <- list(consensus = "c", minority_report = "None.")
  expect_match(consensus_to_text(con, "t", methods = r), "METHODS AND REPRODUCIBILITY", fixed = TRUE)
  tt <- consensus_to_text(con, "t", methods = r)
  expect_gt(regexpr("METHODS AND REPRODUCIBILITY", tt, fixed = TRUE), regexpr("## Recommendations", tt, fixed = TRUE))   # an appendix, at the end
  hh <- consensus_html("t", con, methods = r)
  expect_gt(regexpr("Methods and reproducibility", hh, fixed = TRUE), regexpr("Minority report", hh, fixed = TRUE))
  expect_match(consensus_html("t", con, methods = r), "Methods and reproducibility", fixed = TRUE)
  expect_false(grepl("METHODS AND", consensus_to_text(con, "t"), fixed = TRUE))
})

test_that("a run records its protocol and each seat's prompt as sent; reviewed, saved and reloaded with the debate (testServer)", {
  e <- load_app_env()
  real <- lapply(c("llm_chat", "moderator_call", "consensus_engine"), get, envir = e); names(real) <- c("llm_chat", "moderator_call", "consensus_engine")
  withr::defer(for (n in names(real)) assign(n, real[[n]], envir = e))
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  assign("ollama_unload_all", function(...) character(0), envir = e)
  sent <- new.env(); sent$sys <- character(0)
  assign("llm_chat", function(cfg, provider_id, messages, api_key, ...) { sent$sys <- c(sent$sys, messages[[1]]$content)
    list(ok = TRUE, text = "An argument. Confidence: 70%", model = paste0(provider_id, "-served-1"), usage = list(prompt_tokens = 100, completion_tokens = 50)) }, envir = e)
  assign("moderator_call", function(cfg, topic, round_texts, round_number, ...) list(ok = TRUE, data = list(nodes = list(), edges = list()),
                                                                                     usage = list(prompt_tokens = 10, completion_tokens = 5)), envir = e)
  assign("consensus_engine", function(...) list(ok = TRUE, provider = "deepseek", model = "deepseek-chat", usage = list(prompt_tokens = 20, completion_tokens = 10),
    data = list(consensus = "Agreed", minority_report = "The Epidemiologist dissents.", recommendations = list("r"), final_output = "",
                resolution_type = "resolved_with_tradeoffs", resolution_reason = "r", verdict = "yes_with_conditions", verdict_reason = "b")), envir = e)
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("deepseek", "glm"), meta_provider = "deepseek", meta_model = "deepseek-chat",
      topic = "Should cities charge for congestion?", problem_details = "Three cities.", critical_rules = "Accuracy first.", apply_rules_debate = TRUE,
      apply_rules_consensus = TRUE, debate_title = "", mode = "Panel Discussion", moderator = "Neutral", objective = cfg_names(CFG$objectives)[1],
      n_rounds = 2, max_tokens = 2048, temperature = 0.3, reasoning_effort_idx = 2, language = "", auto_stop = FALSE, use_cache = FALSE,
      coordinator = "", narrative_type = "", narrative_type_custom = "", panel_design = "free", cae_live_level = "off")
    rv$ui_keys <- list(deepseek = "k", glm = "k")
    rv$agents <- list(agent_from_role(CFG, "Urban Economist", provider = "deepseek"), agent_from_role(CFG, "Public Health Epidemiologist", provider = "glm"))
    session$flushReact(); delib_ready(rv)
    session$setInputs(run_discussion = 1)
    for (i in 1:400) { later::run_now(0.02); session$flushReact(); if (!isTRUE(rv$running)) break }
    expect_length(rv$history, 4)
    p <- rv$protocol
    expect_false(is.null(p)); expect_equal(p$settings$temperature, 0.3); expect_equal(p$shared$critical_rules, "Accuracy first.")
    expect_match(p$app$version, "development copy|\\d", perl = TRUE)
    s1 <- p$seats[[1]]
    expect_true(nzchar(s1$system_prompt)); expect_true(s1$system_prompt %in% sent$sys)      # captured exactly as sent
    expect_match(s1$system_prompt, "Accuracy first.", fixed = TRUE)
    expect_length(s1$prompt_md5, 1)                                                          # the same system prompt in both rounds
    session$setInputs(run_consensus = 1); session$flushReact()
    it <- setNames(mrec()$items, vapply(mrec()$items, `[[`, "", "id"))
    expect_equal(it$prompts$status, "recorded"); expect_equal(it$models$status, "recorded")
    expect_match(paste(it$models$lines, collapse = " "), "deepseek / deepseek-served-1 (2 turns)", fixed = TRUE)
    expect_match(paste(as.character(output$methods_view$html)), "Methods and reproducibility", fixed = TRUE)
    session$setInputs(hr_names = "Dr A. Rao -- economist", hr_independent = "yes", hr_reviewed = c("consensus"), hr_date = as.Date("2027-01-02"),
                      hr_findings = "Sound.", hr_save = 1)
    expect_equal(rv$human_review$reviewers[[1]]$name, "Dr A. Rao")
    expect_equal(setNames(mrec()$items, vapply(mrec()$items, `[[`, "", "id"))$human$status, "recorded")
    expect_match(consensus_to_text(rv$consensus, input$topic, methods = mrec()), "Dr A. Rao (economist) -- independent", fixed = TRUE)
    # saved and reloaded with the debate
    st <- session_state(); expect_false(is.null(st$protocol)); expect_false(is.null(st$human_review))
    for (k in 1:200) { if (later::loop_empty()) break; later::run_now(0.02); session$flushReact() }   # leave no scheduled callback to the next test
  })
})
