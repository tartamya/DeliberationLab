# GLM (Z.ai), added 2026-12-22. No request leaves the machine: safe_api_post is
# replaced by a recorder.

capture_post <- function(env = parent.frame(), reply = list(ok = TRUE, raw = list(choices = list(list(
  message = list(content = "ok"), finish_reason = "stop")), usage = list(prompt_tokens = 10, completion_tokens = 5)))) {
  rec <- new.env(); rec$bodies <- list(); rec$urls <- character(0); rec$headers <- list()
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(url, headers, body, ...) {
    rec$urls <- c(rec$urls, url); rec$headers[[length(rec$headers) + 1]] <- headers; rec$bodies[[length(rec$bodies) + 1]] <- body
    reply
  }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()), envir = env)
  rec
}

test_that("GLM is registered: Z.ai endpoint, key name and variable, models, thinking, prices", {
  p <- provider_by_id(CFG, "glm")
  expect_false(is.null(p))
  expect_equal(p$endpoint, "https://api.z.ai/api/paas/v4/chat/completions")
  expect_equal(p$api_type, "openai_chat"); expect_true(isTRUE(p$needs_key))
  expect_equal(p$key_name, "glm"); expect_equal(p$key_env, "ZAI_API_KEY")
  expect_true(p$default_model %in% unlist(p$models))
  expect_true(isTRUE(p$thinking)); expect_setequal(unlist(p$thinking_models), unlist(p$models))
  for (m in unlist(p$models)) expect_false(is.null(CFG$pricing$models[[m]]), info = m)          # no fictional costs
  expect_equal(CFG$pricing$models[["glm-5.3-flash"]]$output, 0.5)
  expect_true("glm" %in% names(provider_choices(CFG)) || "glm" %in% provider_choices(CFG))
})

test_that("the app's effort levels reach GLM as low or high -- never left to GLM's default of max", {
  p <- provider_by_id(CFG, "glm")
  rec <- capture_post()
  sent <- vapply(c("minimal", "low", "medium", "high"), function(lv) {
    r <- .handler_openai_chat(p, list(list(role = "user", content = "hi")), "k-test", "glm-5.4", 4096, 0.7, lv)
    expect_true(isTRUE(r$ok))
    rec$bodies[[length(rec$bodies)]]$reasoning_effort %||% "(none)"
  }, "")
  expect_equal(unname(sent), c("low", "low", "high", "high"))
  b <- rec$bodies[[1]]
  expect_equal(b$model, "glm-5.4"); expect_equal(b$max_tokens, 4096); expect_null(b$max_completion_tokens)
  expect_equal(rec$urls[1], "https://api.z.ai/api/paas/v4/chat/completions")
  expect_equal(rec$headers[[1]]$Authorization, "Bearer k-test")
})

test_that("providers without a map are unchanged: legal levels pass, others are dropped", {
  rec <- capture_post()
  oa <- provider_by_id(CFG, "openai")
  .handler_openai_chat(oa, list(list(role = "user", content = "hi")), "k", unlist(oa$models)[1], 1000, 0.5, "medium")
  expect_equal(rec$bodies[[1]]$reasoning_effort, if ("medium" %in% unlist(oa$reasoning_effort_levels)) "medium" else NULL)
  ds <- provider_by_id(CFG, "deepseek")                                   # accepts no reasoning_effort at all
  .handler_openai_chat(ds, list(list(role = "user", content = "hi")), "k", "deepseek-chat", 1000, 0.5, "high")
  expect_null(rec$bodies[[2]]$reasoning_effort)
})

test_that("GLM joins the failover order at the end, after the user's own order", {
  src <- readLines(file.path(APP, "app.R"), warn = FALSE)
  line <- grep("^PROVIDER_PRIORITY <- ", src, value = TRUE)
  expect_length(line, 1)
  pri <- eval(parse(text = sub("^PROVIDER_PRIORITY <- ", "", line)))
  expect_equal(pri, c("deepseek", "mistral", "celeris", "claude", "openai", "glm"))
  expect_false(any(grepl('c\\("deepseek", "mistral", "celeris", "claude", "openai"\\)', src)))   # one list, not two copies
})
