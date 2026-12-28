# Memory review (2026-12-28): the reply cache keeps everything but the raw
# JSON. (A closed tab stopping its work: test-workflow-gates.R.)

test_that("the reply cache keeps the reply but not its raw JSON; a cache hit still works", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  orig <- get("safe_api_post", envir = e); withr::defer(assign("safe_api_post", orig, envir = e))
  n_posts <- 0L
  assign("safe_api_post", function(url, headers, body, ...) {
    n_posts <<- n_posts + 1L
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = "Meters cut demand. Confidence: 60%",
                                                                  reasoning_content = strrep("thinking ", 2000)), finish_reason = "stop")),
                               usage = list(prompt_tokens = 900, completion_tokens = 100)))
  }, envir = e)
  e$llm_cache_clear()
  msgs <- list(list(role = "user", content = "Does metering cut demand?"))
  r1 <- e$llm_chat(CFG, "deepseek", msgs, api_key = "test-key", model = "deepseek-chat", use_cache = TRUE)
  expect_null(r1$error); expect_true(r1$ok); expect_equal(r1$text, "Meters cut demand. Confidence: 60%")
  expect_equal(e$llm_cache_size(), 1L)
  kept <- mget(ls(e$.LLM_CACHE), envir = e$.LLM_CACHE)[[1]]
  expect_null(kept$raw)                                                   # the raw JSON is not kept ...
  expect_equal(kept$text, r1$text); expect_false(is.null(kept$usage))      # ... the reply and its usage are
  expect_lt(as.numeric(object.size(kept)), as.numeric(object.size(r1)) / 2)
  r2 <- e$llm_chat(CFG, "deepseek", msgs, api_key = "test-key", model = "deepseek-chat", use_cache = TRUE)
  expect_true(isTRUE(r2$cached)); expect_equal(r2$text, r1$text); expect_equal(n_posts, 1L)   # served from the cache
  e$llm_cache_clear()
})
