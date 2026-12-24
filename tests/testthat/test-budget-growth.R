# A reply cut off by its output budget is sent once more to the SAME provider
# with a larger budget (llm_chat), instead of failing over to another provider.
# No request leaves the machine: safe_api_post is replaced by a recorder.

oa_reply <- function(content, finish = "stop", pt = 900, ct = 400, reasoning = NULL)
  list(ok = TRUE, raw = list(choices = list(list(message = list(content = content), finish_reason = finish)),
                             usage = c(list(prompt_tokens = pt, completion_tokens = ct),
                                       if (!is.null(reasoning)) list(completion_tokens_details = list(reasoning_tokens = reasoning)))))
record_net <- function(replies, env = parent.frame()) {
  rec <- new.env(); rec$n <- 0L; rec$budgets <- integer(0)
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(url, headers, body, ...) {
    rec$n <- rec$n + 1L
    rec$budgets <- c(rec$budgets, as.integer(body$max_tokens %||% body$max_completion_tokens %||%
                                               body$generationConfig$maxOutputTokens %||% NA))
    if (is.function(replies)) replies(body, rec$n) else replies[[min(rec$n, length(replies))]]
  }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()), envir = env)
  rec
}
msgs <- list(list(role = "user", content = "Argue the case."))

test_that("the larger budget doubles (at least +2,048) and respects each provider's ceiling", {
  expect_equal(grown_output_tokens(CFG, "deepseek", 4096), 8192L)
  expect_equal(grown_output_tokens(CFG, "openai", 6000), 12000L)
  expect_equal(grown_output_tokens(CFG, "deepseek", 1200), 3248L)
  expect_equal(grown_output_tokens(CFG, "mistral", 6000), 8192L)      # clamped to Mistral's 8,192
  expect_equal(grown_output_tokens(CFG, "mistral", 8192), 8192L)      # already at the ceiling: no retry
  expect_equal(grown_output_tokens(CFG, "openai", 16000), 16000L)     # +384 is not worth a second request
  expect_equal(grown_output_tokens(CFG, "glm", 12000), 16384L)        # TOKEN_GROWTH_MAX
  g <- grown_output_tokens(CFG, "celeris", 2048, input_tokens = 1000)
  expect_equal(g %% 256L, 0L); expect_lte(g, 8192L - 1000L)          # Celeris: a multiple of 256, inside its window
})

test_that("an empty reply after hidden reasoning is sent again to the same provider with a larger budget", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  rec <- record_net(function(body, n)
    if (n == 1) oa_reply("", finish = "length", ct = 4096, reasoning = 4096) else oa_reply("A complete answer. Confidence: 70%"))
  r <- with_usage_context(list(context_type = "debate", context_id = "G1", job_id = "G1", process = "job"),
         llm_chat(CFG, "deepseek", msgs, "k", model = "deepseek-reasoner", max_tokens = 4096, use_cache = FALSE))
  expect_true(r$ok); expect_equal(r$provider, "deepseek")
  expect_equal(rec$budgets, c(4096L, 8192L))
  expect_equal(unname(r$budget_raised), c(4096, 8192))
  d <- usage_read(); d <- d[d$job_id == "G1", ]
  expect_equal(nrow(d), 2L)                                           # both requests are in the ledger
  expect_equal(d$status, c("failed_billed", "billed"))
  expect_equal(r$ledger_seq, max(attr(r$usage, "ledger_seq")))       # log_usage claims both rows
})

test_that("a reply stopped mid-text is completed; a reply that finished is never sent twice", {
  rec <- record_net(function(body, n) if (n == 1) oa_reply("The argument runs as fol", finish = "length") else oa_reply("Whole."))
  r <- llm_chat(CFG, "deepseek", msgs, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(r$text, "Whole."); expect_equal(rec$n, 2L)
  rec2 <- record_net(list(oa_reply("Done.")))
  r2 <- llm_chat(CFG, "deepseek", msgs, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(rec2$n, 1L); expect_null(r2$budget_raised); expect_false(isTRUE(r2$cut_off))
})

test_that("if the second request fails, the first reply's text is kept; at the ceiling no retry is made", {
  rec <- record_net(function(body, n) if (n == 1) oa_reply("Partial but useful", finish = "length")
                                      else list(ok = FALSE, error = "HTTP 503"))
  r <- llm_chat(CFG, "deepseek", msgs, "k", max_tokens = 2000, use_cache = FALSE)
  expect_true(r$ok); expect_equal(r$text, "Partial but useful"); expect_equal(rec$n, 2L)
  rec2 <- record_net(list(oa_reply("", finish = "length", reasoning = 8192)))
  r2 <- llm_chat(CFG, "mistral", msgs, "k", model = "mistral-large-latest", max_tokens = 8192, use_cache = FALSE)
  expect_false(r2$ok); expect_equal(rec2$n, 1L)                      # nothing larger to offer: fail over as before
})

test_that("Claude and Gemini report a cut-off reply in their own words", {
  cl <- record_net(function(body, n) list(ok = TRUE, raw = list(
    content = list(list(type = "text", text = if (n == 1) "Half" else "Whole")),
    stop_reason = if (n == 1) "max_tokens" else "end_turn", usage = list(input_tokens = 10, output_tokens = 5))))
  r <- llm_chat(CFG, "claude", msgs, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(r$text, "Whole"); expect_equal(cl$budgets, c(2000L, 4048L))
  ge <- record_net(function(body, n) list(ok = TRUE, raw = list(
    candidates = list(list(content = list(parts = list(list(text = if (n == 1) "Half" else "Whole"))),
                           finishReason = if (n == 1) "MAX_TOKENS" else "STOP")),
    usageMetadata = list(promptTokenCount = 10, candidatesTokenCount = 5))))
  r2 <- llm_chat(CFG, "gemini", msgs, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(r2$text, "Whole"); expect_equal(ge$n, 2L)
})

test_that("a meta (JSON) job keeps its provider when the larger budget completes the JSON", {
  rec <- record_net(function(body, n) if (n == 1) oa_reply('{"experts": [{"role": "A"', finish = "length")
                                      else oa_reply('{"experts": [{"role": "A"}]}'))
  r <- llm_json(CFG, "mistral", msgs, "k", max_tokens = META_MAX_TOKENS, required = "experts",
                fallbacks = list(list(provider = "deepseek", key = "k")))
  expect_equal(r$provider, "mistral"); expect_equal(rec$n, 2L); expect_length(r$failovers, 0)
})

test_that("a debate turn carries the raised budget to the Run log", {
  rec <- record_net(function(body, n) if (n == 1) oa_reply("", finish = "length", reasoning = 1200) else oa_reply("Turn. Confidence: 60%"))
  agent <- list(name = "Challenger", provider = "deepseek", model = "deepseek-reasoner", id = "a1", role = "Skeptic / Falsifier")
  t <- run_turn(CFG, agent, "Respond.", "Topic", list(), NULL, "debate", "", "", 2, "k", 1200, 0.7, NULL)
  expect_true(t$ok); expect_equal(unname(t$budget_raised), c(1200, 3248))
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "turn$budget_raised", fixed = TRUE)
})
