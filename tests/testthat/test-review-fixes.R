# Fixes from the conflict and redundancy review of 2026-12-27
# (docs/Conflict_Redundancy_Review_2026-12-27.md). No network.

test_that("A1/A2: both ways to apply the problem's method set the panel too; a narrative target keeps its mode (testServer)", {
  e <- load_app_env()
  rec <- new.env(); rec$sel <- list(); rec$radio <- list()
  assign("updateSelectInput", function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) { rec$sel[[inputId]] <- selected; invisible() }, envir = e)
  assign("updateRadioButtons", function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) { rec$radio[[inputId]] <- selected; invisible() }, envir = e)
  withr::defer({ rm("updateSelectInput", envir = e); rm("updateRadioButtons", envir = e) })
  st <- list(panel = "five_role", mode = "Adversarial Scrutiny", moderator = "Facilitator", objective = "Truth Seeking")
  shiny::testServer(e$server, {
    session$setInputs(mode = "Panel Discussion", narrative_type = "")
    p <- prob_new("x"); p$structure <- list(approach = list(primary = list(name = "Competing hypotheses"), settings = st)); rv$prob <- p
    session$setInputs(pst_apply_settings = 1)
    expect_equal(rec$sel$mode, "Adversarial Scrutiny"); expect_equal(rec$radio$panel_design, "five_role")
    rec$sel <- list(); rec$radio <- list()
    expect_match(apply_method_settings(st, "Competing hypotheses"), "five-role panel", fixed = TRUE)
    expect_equal(rec$radio$panel_design, "five_role")                                   # "Use for the debate" uses the same function
    # a narrative target works only in Narrative Forge: nothing is changed, and it says why
    rec$sel <- list(); rec$radio <- list()
    session$setInputs(mode = "Narrative Forge", narrative_type = "Founding myth")
    msg <- apply_method_settings(st, "Competing hypotheses")
    expect_match(msg, "your narrative target needs Narrative Forge, so the mode was kept", fixed = TRUE)
    expect_null(rec$sel$mode); expect_null(rec$radio$panel_design)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "set_msg <- if (!is.null(pa)) apply_method_settings(pa$settings, pa$method) else \"\"", fixed = TRUE)
})

test_that("A3: Mistral's default meta model is current, priced and does not think", {
  m <- meta_default_model(CFG, "mistral")
  expect_equal(m, "mistral-small-latest")
  expect_false(is.null(CFG$pricing$models[[m]])); expect_equal(tme_capability(CFG, "mistral", m)$status, "current")
  expect_equal(tme_capability(CFG, "mistral", "mistral-medium-3.5")$retires, "2027-04-30")
})

test_that("A4: one answer to 'does it think' -- the capability record, else the providers file", {
  expect_true(model_thinks(CFG, "claude", "claude-sonnet-5")); expect_true(model_thinks(CFG, "gemini", "gemini-3.6-flash"))
  expect_false(model_thinks(CFG, "deepseek", "deepseek-chat"))
  for (p in CFG$providers) for (m in unique(c(p$default_model, unlist(p$models)))) {
    cap <- tme_capability(CFG, p$id, m)
    if (isTRUE(cap$verified)) expect_identical(model_thinks(CFG, p$id, m), isTRUE(cap$thinks_by_default), info = paste(p$id, m))
  }
  expect_equal(meta_model_choices(CFG, "grok")$selected, "grok-4.5")                    # all think: the provider's default, not 4.7
  expect_equal(meta_model_choices(CFG, "claude")$selected, provider_by_id(CFG, "claude")$default_model)
})

test_that("A5: tokens are counted by script, so Marathi and Hindi are not under-counted", {
  en <- strrep("water ", 100); mr <- strrep("\u092a\u093e\u0923\u0940 ", 120)
  expect_equal(llm_count_tokens(en), ceiling(nchar(en) * 0.25))
  expect_equal(llm_count_tokens(mr), ceiling(nchar(mr) * 0.6))
  expect_gt(llm_count_tokens(mr) / nchar(mr), 2 * llm_count_tokens(en) / nchar(en))
  expect_equal(llm_count_tokens(NULL), 0L)
  # the context-window check uses it: a Marathi prompt over Sarvam's 32K window is caught before sending
  big <- list(list(role = "user", content = strrep("\u092a\u093e\u0923\u0940 ", 12000)))   # 60,000 characters: ~36,000 tokens
  expect_lt(nchar(big[[1]]$content) / 4, 32000)                                           # the old count would have let it through
  r <- llm_chat(CFG, "sarvam", big, "k", model = "sarvam-105b-conversations", max_tokens = 500, use_cache = FALSE)
  expect_false(r$ok); expect_equal(r$status, "context_exceeded")
})

test_that("local servers are free in the ledger and the estimates, whatever the model is called", {
  r <- usage_rates(CFG$pricing, "llama3.1:8b", "local")
  expect_equal(c(r$input, r$output, r$request), c(0, 0, 0)); expect_true(r$priced)
  row <- usage_row(CFG$pricing, "gpt4all", "Llama-3.2-3B-Instruct", list(prompt_tokens = 5000, completion_tokens = 900))
  expect_equal(row$cost_usd, 0); expect_true(row$priced)
  expect_gt(usage_row(CFG$pricing, "mistral", "no-such-model", list(prompt_tokens = 5000, completion_tokens = 900))$cost_usd, 0)   # others unchanged
  expect_equal(llm_cost(CFG$pricing, "mistral-small-latest", 1e6, 1e6), 0.15 + 0.6)       # one formula, Mistral's own rates
})

test_that("B9: a broken capability file is reported by Run Integrity", {
  bad <- CFG; bad$model_capabilities$models[[1]]$reasoning <- list(control = "telepathy")
  f <- .check_capabilities(list(list(provider = "mistral", model = "mistral-small-latest")), bad)
  expect_equal(f$status, "warn"); expect_match(f$detail, "capability file has problems", fixed = TRUE)
  expect_equal(.check_capabilities(list(list(provider = "mistral", model = "mistral-small-latest")), CFG)$status, "ok")
})

test_that("B3/B8/B10/B11: one join helper; unused functions and stale prices gone; the missing prices added", {
  expect_false(exists(".arg_str")); expect_false(exists(".res_str")); expect_equal(.cae_join(list("a", "b ")), "a b")
  for (f in c("role_categories", "roles_in_category", "llm_model_list", "list_sessions", "tme_limits")) expect_false(exists(f, mode = "function"), info = f)
  for (m in c("grok-3", "grok-2-latest", "sarvam-30b", "open-mistral-nemo", "sonar-reasoning")) expect_null(CFG$pricing$models[[m]], info = m)
  expect_equal(CFG$pricing$models$`gpt-6.2-sol-healthcare`$output, 10); expect_equal(CFG$pricing$models$`gpt-5.6-sol`$input, 5)
  expect_equal(CFG$pricing$models$`magistral-medium-latest`$output, 5)
  expect_null(CFG$tme$budget$turn_output_share)                                            # A6: the budget uses the estimator
})
