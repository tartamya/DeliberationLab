# Providers out of credits (R/provider_credits.R; the user's request, 2026-12-25).
# No request leaves the machine: safe_api_post and pc_http_get are stubbed.

test_that("each provider's way of saying 'out of credits' is recognised; other failures are named", {
  k <- provider_failure_kind
  expect_equal(k("API error (429): You exceeded your current quota, please check your plan and billing details."), "credits")   # OpenAI
  expect_equal(k("API error (400): Your credit balance is too low to access the Anthropic API. Please go to Plans & Billing to upgrade or purchase credits."), "credits")
  expect_equal(k("API error (402): Insufficient Balance"), "credits")                                                          # DeepSeek
  expect_equal(k("API error (403): Your team has either used all available credits or reached its monthly spending limit."), "credits")  # xAI
  expect_equal(k("API error (429): Insufficient balance or no resource package. Please recharge."), "credits")                 # Z.ai
  expect_equal(k("API error (429): \u4f59\u989d\u4e0d\u8db3\u6216\u65e0\u53ef\u7528\u8d44\u6e90\u5305,\u8bf7\u5145\u503c\u3002"), "credits")
  expect_equal(k("API error (402): Payment Required"), "credits")
  # Gemini's per-minute limit uses the same words but says when to retry: pacing, not credits
  expect_equal(k("API error (429): You exceeded your current quota. Quota exceeded for metric: generate_content_free_tier_requests. Please retry in 34.2s. (gave up after 4 attempts)"), "rate_limit")
  expect_equal(k("API error (429): Rate limit reached for requests (gave up after 4 attempts)"), "rate_limit")
  expect_equal(k("API error (401): Incorrect API key provided: sk-...abcd"), "key")
  expect_equal(k("API error (403): Forbidden"), "key")
  expect_equal(k("Network/timeout error: Timeout was reached"), "network")
  expect_equal(k("API error (404): model 'x' not found"), "model")
  expect_equal(k("API error (503): Service Unavailable (gave up after 4 attempts)"), "server")
  expect_equal(k(""), "other"); expect_equal(k(NULL), "other")
})

test_that("a note is kept per provider with a key fingerprint (never the key), shared through the file, and cleared", {
  withr::local_envvar(DELIB_CREDITS_FILE = tempfile(fileext = ".rds"))
  credit_clear(names(credit_flags()))
  expect_false(credit_watch("openai", "API error (429): Rate limit reached", "sk-real-key"))          # not credits: nothing noted
  expect_length(credit_flags(), 0)
  expect_true(credit_watch("openai", "API error (429): You exceeded your current quota", "sk-real-key"))
  f <- credit_flags()$openai
  expect_equal(f$key_fp, pc_key_fp("sk-real-key")); expect_false(grepl("sk-real-key", paste(unlist(f), collapse = " "), fixed = TRUE))
  .PC$out <- list()                                                                                 # another process: only the file
  expect_named(credit_flags(), "openai")
  credit_ok("openai"); expect_length(credit_flags(), 0)                                             # a working call clears it
  credit_watch("deepseek", "API error (402): Insufficient Balance", "k")
  x <- readRDS(Sys.getenv("DELIB_CREDITS_FILE")); x$deepseek$at <- Sys.time() - 7 * 3600; saveRDS(x, Sys.getenv("DELIB_CREDITS_FILE")); .PC$out <- list()
  expect_length(credit_flags(), 0)                                                                  # older than 6 hours: dropped
  credit_clear("deepseek")
})

test_that("llm_chat notes an out-of-credits reply, and a later working reply clears it", {
  withr::local_envvar(DELIB_CREDITS_FILE = tempfile(fileext = ".rds"))
  credit_clear(names(credit_flags()))
  orig <- get("safe_api_post", envir = globalenv()); withr::defer(assign("safe_api_post", orig, envir = globalenv()))
  assign("safe_api_post", function(url, headers, body, ...) list(ok = FALSE, error = "API error (402): Insufficient Balance", raw = NULL), envir = globalenv())
  r <- llm_chat(CFG, "deepseek", list(list(role = "user", content = "hi")), "k-test", use_cache = FALSE)
  expect_false(r$ok); expect_named(credit_flags(), "deepseek")
  assign("safe_api_post", function(url, headers, body, ...) list(ok = TRUE, raw = list(choices = list(list(message = list(content = "OK"),
    finish_reason = "stop")), usage = list(prompt_tokens = 3, completion_tokens = 1))), envir = globalenv())
  expect_true(llm_chat(CFG, "deepseek", list(list(role = "user", content = "hi")), "k-test", use_cache = FALSE)$ok)
  expect_length(credit_flags(), 0)
})

test_that("the balance: read from DeepSeek's free query; providers without one are not asked", {
  expect_equal(provider_by_id(CFG, "deepseek")$balance_url, "https://api.deepseek.com/user/balance")
  expect_null(provider_balance(provider_by_id(CFG, "openai"), "k"))
  expect_null(provider_balance(provider_by_id(CFG, "deepseek"), ""))
  ok <- pc_parse_balance(list(status = 200L, body = list(is_available = TRUE, balance_infos = list(list(currency = "USD", total_balance = "3.20")))))
  expect_true(ok$available); expect_equal(ok$text, "USD 3.20")
  dry <- pc_parse_balance(list(status = 200L, body = list(is_available = FALSE, balance_infos = list(list(currency = "CNY", total_balance = "0.00")))))
  expect_false(dry$available)
  expect_false(pc_parse_balance(list(status = 401L, body = list(error = "bad key")))$ok)
  expect_false(pc_parse_balance(list(status = NA_integer_, error = "timeout"))$ok)
  expect_warning(b <- provider_balance(provider_by_id(CFG, "deepseek"), "k"), "blocked")            # the suite never reaches the network
  expect_false(b$ok)
})

test_that("the app turns off a provider that ran out during work, once, and only for the key that ran out", {
  withr::local_envvar(DELIB_CREDITS_FILE = tempfile(fileext = ".rds"))
  e <- load_app_env(); credit_clear(names(credit_flags()))
  rec <- new.env(); rec$sel <- NULL; rec$notes <- character(0)
  assign("updateCheckboxGroupInput", function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) { if (identical(inputId, "active_providers")) rec$sel <- selected; invisible() }, envir = e)
  assign("showNotification", function(ui, ...) { rec$notes <- c(rec$notes, as.character(ui)); invisible() }, envir = e)
  withr::defer({ rm("updateCheckboxGroupInput", "showNotification", envir = e) })
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("deepseek", "mistral"), meta_provider = "deepseek")
    key <- e$resolve_api_key(e$cfg, "deepseek", rv$ui_keys)
    credit_watch("deepseek", "API error (402): Insufficient Balance", key)           # e.g. inside a background job
    credit_turn_off()
    expect_equal(rec$sel, "mistral"); expect_match(rec$notes[1], "DeepSeek has run out of credits", fixed = TRUE)
    n <- length(rec$notes); credit_turn_off(); expect_length(rec$notes, n)            # once
    credit_watch("mistral", "API error (402): Payment Required", "some-other-key")    # another session's key
    rec$sel <- NULL; credit_turn_off(); expect_null(rec$sel)
  })
  credit_clear(c("deepseek", "mistral"))
})

test_that("every process that makes AI calls loads the credit watch and is told where to note it", {
  expect_true("provider_credits.R" %in% BG_MODULES); expect_true("provider_credits.R" %in% WB_MODULES)
  src <- paste(readLines(file.path(APP, "R", "bg_jobs.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'DELIB_CREDITS_FILE = Sys.getenv("DELIB_CREDITS_FILE")', fixed = TRUE)
  wb <- paste(readLines(file.path(APP, "R", "workbench.R"), warn = FALSE), collapse = "\n")
  expect_match(wb, 'DELIB_CREDITS_FILE = Sys.getenv("DELIB_CREDITS_FILE")', fixed = TRUE)
})

test_that("an out-of-credits 429 is not retried (no back-off wait); a pacing 429 still is", {
  env <- new.env(parent = globalenv())                                   # the real safe_api_post (the suite blocks the global one)
  for (f in c("llm_api.R", "provider_credits.R")) sys.source(file.path(APP, "R", f), envir = env)
  calls <- 0L
  reply <- function(msg) function(req) { calls <<- calls + 1L
    httr2::response(status_code = 429L, headers = list(`Content-Type` = "application/json"),
                    body = charToRaw(as.character(jsonlite::toJSON(list(error = list(message = msg, code = "x")), auto_unbox = TRUE)))) }
  httr2::with_mocked_responses(reply("You have no credits remaining. Add credits to continue using the API."), {
    r <- env$safe_api_post("https://example.invalid/v1/chat/completions", list(Authorization = "Bearer k"), list(a = 1), max_retries = 3)
  })
  expect_false(r$ok); expect_equal(calls, 1L); expect_match(r$error, "no credits remaining", fixed = TRUE)
  calls <- 0L
  httr2::with_mocked_responses(reply("Rate limit reached for requests"), {
    r2 <- env$safe_api_post("https://example.invalid/v1/chat/completions", list(Authorization = "Bearer k"), list(a = 1), max_retries = 1)
  })
  expect_equal(calls, 2L)                                                # retried once (pacing)
})
