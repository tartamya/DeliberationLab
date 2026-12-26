# Token Management Engine, step 1: the model capability registry and the
# reasoning settings sent per model (R/tme_registry.R; config/model_capabilities.json,
# config/tme.json; docs/TME_Phase2_Specification.md). No network: requests are captured.

capture_post <- function(env = parent.frame(), reply = NULL, fail_first = NULL) {
  rec <- new.env(); rec$bodies <- list(); rec$urls <- character(0)
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(url, headers, body, ...) {
    rec$bodies[[length(rec$bodies) + 1L]] <- body; rec$urls <- c(rec$urls, url)
    if (!is.null(fail_first) && length(rec$bodies) == 1L) return(list(ok = FALSE, error = fail_first))
    if (grepl("anthropic", url)) return(list(ok = TRUE, raw = list(content = list(list(type = "text", text = reply %||% "ok")), stop_reason = "end_turn",
                                                                     usage = list(input_tokens = 10, output_tokens = 5, output_tokens_details = list(thinking_tokens = 2)))))
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = reply %||% "ok"), finish_reason = "stop")),
                               usage = list(prompt_tokens = 10, completion_tokens = 5)))
  }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()), envir = env)
  rec
}
MSG <- list(list(role = "user", content = "Say ok."))

test_that("the capability file loads, is consistent, and covers the models the app offers from the providers checked", {
  expect_true(length(CFG$model_capabilities$models) >= 30)
  expect_equal(tme_registry_problems(CFG), character(0))
  un <- tme_unverified_models(CFG)
  for (p in c("claude", "grok", "deepseek", "mistral", "glm", "sarvam", "perplexity"))
    expect_false(any(startsWith(un, paste0(p, ": "))), info = p)
  bad <- CFG; bad$model_capabilities$models[[1]]$reasoning <- list(control = "telepathy")
  expect_match(paste(tme_registry_problems(bad), collapse = " "), "unknown reasoning control 'telepathy'")
  dup <- CFG; dup$model_capabilities$models <- c(dup$model_capabilities$models, dup$model_capabilities$models[1])
  expect_match(paste(tme_registry_problems(dup), collapse = " "), "Duplicate record")
})

test_that("a record: the model's over its provider's over providers.json", {
  ds <- tme_capability(CFG, "deepseek", "deepseek-flash")
  expect_true(ds$verified); expect_equal(ds$context_window, 1e6); expect_equal(ds$max_output, 393216)
  expect_equal(ds$reasoning$control, "effort+toggle"); expect_true(ds$thinks_by_default)
  chat <- tme_capability(CFG, "deepseek", "deepseek-chat")
  expect_equal(chat$status, "alias"); expect_equal(chat$reasoning$control, "none"); expect_false(chat$thinks_by_default)
  expect_equal(tme_capability(CFG, "claude", "claude-haiku-4-5-20251001")$max_output, 64000)
  expect_equal(tme_capability(CFG, "claude", "claude-sonnet-5")$max_output, 128000)
  expect_false(tme_capability(CFG, "grok", "grok-4.7")$output_includes_reasoning)
  un <- tme_capability(CFG, "celeris", "celeris-1")
  expect_false(un$verified); expect_equal(un$status, "unverified"); expect_equal(un$context_window, 8192)   # from providers.json
  expect_null(tme_capability(CFG, "nope"))
})

test_that("levels: the nearest accepted, a tie up for turns and down for savings", {
  expect_equal(tme_nearest_level("medium", c("low", "high")), "high")
  expect_equal(tme_nearest_level("medium", c("low", "high"), tie = "down"), "low")
  expect_equal(tme_nearest_level("minimal", c("low", "medium", "high", "xhigh")), "low")
  expect_equal(tme_nearest_level("high", c("none", "high")), "high")
  expect_true(is.na(tme_nearest_level("medium", character(0))))
})

test_that("what each call sends: purpose defaults only to models that reason by default, never above their default", {
  e <- function(p, m, purpose = "structured", req = NULL) tme_effort(CFG, tme_capability(CFG, p, m), purpose, req)
  expect_equal(e("deepseek", "deepseek-flash"), "low")                 # default high -> low for structured work
  expect_true(is.na(e("deepseek", "deepseek-chat")))                   # would switch thinking on
  expect_equal(e("glm", "glm-5.4"), "low"); expect_equal(e("glm", "glm-5.4", "adjudication"), "high")
  expect_equal(e("glm", "glm-5.4", "synthesis"), "low")                # medium: between low and high, savings go down
  expect_equal(e("mistral", "mistral-large-4", "synthesis"), "medium")
  expect_true(is.na(e("mistral", "mistral-medium-3.5")))              # does not reason by default: nothing sent
  expect_equal(e("grok", "grok-4.3", "synthesis"), "low")              # its default is low: never raised
  expect_true(is.na(e("claude", "claude-haiku-4-5-20251001")))
  expect_true(is.na(e("perplexity", "sonar")))
  # a debate turn: the sidebar's level, nearest accepted, a tie up
  expect_equal(e("deepseek", "deepseek-flash", "turn", "medium"), "high")
  expect_equal(e("grok", "grok-4.7", "turn", "minimal"), "low")
  expect_equal(e("claude", "claude-sonnet-5", "turn", "medium"), "medium")
  expect_true(is.na(e("deepseek", "deepseek-flash", "turn", NULL)))
  off <- CFG; off$tme$enabled <- FALSE
  expect_true(is.na(tme_effort(off, tme_capability(off, "deepseek", "deepseek-flash"), "structured")))
  eco <- CFG; eco$tme$mode <- "comprehensive"
  expect_equal(tme_effort(eco, tme_capability(eco, "mistral", "mistral-large-4"), "synthesis"), "high")
})

test_that("the request fields per provider shape", {
  f <- function(p, m, l) tme_reasoning_fields(tme_capability(CFG, p, m), l)
  expect_equal(f("deepseek", "deepseek-flash", "low"), list(thinking = list(type = "enabled"), reasoning_effort = "low"))
  expect_equal(f("deepseek", "deepseek-flash", "none"), list(thinking = list(type = "disabled")))
  expect_equal(f("claude", "claude-sonnet-5", "medium"), list(output_config = list(effort = "medium")))
  expect_equal(f("grok", "grok-4.5", "high"), list(reasoning_effort = "high"))
  expect_equal(f("glm", "glm-5.4", NA), list())
})

test_that("llm_chat sends them: DeepSeek, Grok's field, Claude's effort, nothing for a non-thinking model", {
  rec <- capture_post()
  r <- llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-flash", max_tokens = 500, use_cache = FALSE)
  expect_true(r$ok); expect_equal(r$effort_sent, "low")
  expect_equal(rec$bodies[[1]]$thinking, list(type = "enabled")); expect_equal(rec$bodies[[1]]$reasoning_effort, "low")
  llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-chat", max_tokens = 500, use_cache = FALSE)
  expect_null(rec$bodies[[2]]$thinking); expect_null(rec$bodies[[2]]$reasoning_effort)
  llm_chat(CFG, "grok", MSG, "k", model = "grok-4.5", max_tokens = 500, reasoning_effort = "medium", use_cache = FALSE)
  b <- rec$bodies[[3]]; expect_equal(b$max_completion_tokens, 500); expect_null(b$max_tokens); expect_equal(b$reasoning_effort, "medium")
  llm_chat(CFG, "claude", MSG, "k", model = "claude-sonnet-5", max_tokens = 500, purpose = "synthesis", use_cache = FALSE)
  expect_equal(rec$bodies[[4]]$output_config, list(effort = "medium"))     # adaptive thinking is on by default: synthesis asks medium (default high)
  llm_chat(CFG, "claude", MSG, "k", model = "claude-sonnet-5", max_tokens = 500, reasoning_effort = "high", use_cache = FALSE)
  expect_equal(rec$bodies[[5]]$output_config, list(effort = "high"))
  llm_chat(CFG, "mistral", MSG, "k", model = "mistral-medium-3.5", max_tokens = 500, use_cache = FALSE)
  expect_null(rec$bodies[[6]]$reasoning_effort)
})

test_that("the model's own limits replace the provider's; Sarvam at its tier cap", {
  rec <- capture_post()
  llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-flash", max_tokens = 20000, use_cache = FALSE)
  expect_equal(rec$bodies[[1]]$max_tokens, 20000)                       # was clamped to 8,192
  llm_chat(CFG, "sarvam", MSG, "k", model = "sarvam-105b-conversations", max_tokens = 9000, use_cache = FALSE)
  expect_equal(rec$bodies[[2]]$max_tokens, 4096)
  expect_equal(effective_output_tokens(CFG, "claude", 20000, model = "claude-sonnet-5"), 20000)
  expect_equal(effective_output_tokens(CFG, "claude", 20000), 8192)    # no model: the provider's cap, as before
  big <- list(list(role = "user", content = strrep("word ", 200000)))   # ~250k tokens: over Sarvam's 32k window
  expect_match(llm_chat(CFG, "sarvam", big, "k", model = "sarvam-105b-conversations", use_cache = FALSE)$error, "32000-token context window")
})

test_that("a provider that rejects a reasoning field is asked again without it, and the reply says what was dropped", {
  rec <- capture_post(fail_first = "API error (400): unknown parameter: thinking")
  r <- llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-flash", max_tokens = 500, use_cache = FALSE)
  expect_true(r$ok); expect_true("thinking" %in% r$dropped); expect_null(rec$bodies[[2]]$thinking)
  rec2 <- capture_post(fail_first = "API error (400): output_config.effort is not supported")
  r2 <- llm_chat(CFG, "claude", MSG, "k", model = "claude-sonnet-5", max_tokens = 500, reasoning_effort = "high", use_cache = FALSE)
  expect_true(r2$ok); expect_true("effort(high)" %in% r2$dropped)
})

test_that("Claude's thinking tokens are read; usage not reported stays NA when two calls are combined", {
  rec <- capture_post()
  r <- llm_chat(CFG, "claude", MSG, "k", model = "claude-sonnet-5", max_tokens = 500, use_cache = FALSE)
  expect_equal(r$usage$reasoning_tokens, 2)
  orig <- get("llm_chat", envir = globalenv()); n <- 0
  assign("llm_chat", function(...) { n <<- n + 1; list(ok = TRUE, text = if (n == 1) "not json" else "{\"a\": 1}", usage = list(prompt_tokens = NA, completion_tokens = NA), model = "m") }, envir = globalenv())
  withr::defer(assign("llm_chat", orig, envir = globalenv()))
  j <- llm_json(CFG, "mistral", MSG, "k")
  expect_equal(j$parsed$a, 1); expect_true(is.na(j$usage$prompt_tokens)); expect_true(is.na(j$usage$completion_tokens))
})

test_that("the purpose reaches llm_chat from the consensus, the judge's caller and the moderator", {
  got <- character(0)
  orig <- get("llm_chat", envir = globalenv())
  assign("llm_chat", function(cfg, provider_id, messages, api_key, ..., purpose = NULL) { got <<- c(got, purpose %||% "NULL")
    list(ok = TRUE, text = "{\"consensus\": \"c\", \"agreements\": [], \"nodes\": [], \"edges\": []}", usage = list(), model = "m") }, envir = globalenv())
  withr::defer(assign("llm_chat", orig, envir = globalenv()))
  consensus_engine(CFG, "T", "A: x", "mistral", "k")
  moderator_call(CFG, "T", list(A = "x"), 1, "mistral", "k", "Panel Discussion")
  expect_equal(got, c("synthesis", "synthesis", "moderation"))   # the reply left fields empty: the completion call (step 6) carries the purpose too
})

test_that("retired models are gone from the lists; the old DeepSeek names stay as aliases", {
  ms <- function(p) unlist(provider_by_id(CFG, p)$models)
  expect_false("grok-3" %in% ms("grok")); expect_false("open-mistral-nemo" %in% ms("mistral"))
  expect_true(all(c("deepseek-chat", "deepseek-reasoner") %in% ms("deepseek")))
  expect_equal(provider_by_id(CFG, "sarvam")$max_tokens, 4096)
  expect_equal(CFG$pricing$models[["deepseek-reasoner"]]$output, 1.2)
})
