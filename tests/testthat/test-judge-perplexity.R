# Perplexity as the default claim judge (the user's choice, 2026-12-23), with a
# fallback: its failed calls fall over to the meta fallbacks, and a breaker
# stops retrying a provider that keeps failing within one job (llm_breaker).

stub_chat <- function(fail = character(0), env = parent.frame()) {
  calls <- new.env(); calls$by <- character(0)
  orig <- get("llm_chat", envir = globalenv())
  assign("llm_chat", function(cfg, provider_id, messages, api_key, model = NULL, ...) {
    calls$by <- c(calls$by, provider_id)
    if (provider_id %in% fail) return(list(ok = FALSE, error = "HTTP 503", provider = provider_id, model = model))
    list(ok = TRUE, text = '{"claims": []}', provider = provider_id, model = model, usage = list())
  }, envir = globalenv())
  withr::defer(assign("llm_chat", orig, envir = globalenv()), envir = env)
  calls
}
msgs <- list(list(role = "user", content = "Judge."))
fb <- list(list(provider = "deepseek", key = "k"), list(provider = "mistral", key = "k"))

test_that("Perplexity is preselected as the judge when it is offered; otherwise DeepSeek, then the first", {
  expect_equal(cae_default_judge(c("deepseek", "mistral", "perplexity")), "perplexity")
  expect_equal(cae_default_judge(c(`Mistral` = "mistral", `Perplexity (Sonar / web)` = "perplexity")), "perplexity")
  expect_equal(cae_default_judge(c("mistral", "deepseek")), "deepseek")            # on the panel, or no key
  expect_equal(cae_default_judge(c("mistral", "glm")), "mistral")
})

test_that("both judge pickers offer Perplexity; the methodology auditor and fallbacks are unchanged", {
  src <- readLines(file.path(APP, "app.R"), warn = FALSE)
  expect_equal(sum(grepl("cae_default_judge(use)", src, fixed = TRUE)), 2)
  for (k in grep("cae_default_judge(use)", src, fixed = TRUE))           # each judge picker lets Perplexity in
    expect_match(paste(src[(k - 6):k], collapse = "\n"), '!(ch %in% c("local", "gpt4all"))', fixed = TRUE)
  mth <- grep('updateSelectInput(session, "mth_provider"', src, fixed = TRUE)
  expect_match(paste(src[(mth - 6):mth], collapse = "\n"), '"perplexity", "local", "gpt4all"', fixed = TRUE)
  mf <- grep("meta_fallbacks <- function", src, fixed = TRUE)
  expect_match(paste(src[mf:(mf + 9)], collapse = "\n"), '"perplexity"', fixed = TRUE)   # never a fallback itself
})

test_that("a failing judge falls over to the next provider on every call", {
  calls <- stub_chat(fail = "perplexity")
  r <- llm_json(CFG, "perplexity", msgs, "k", fallbacks = fb, model = "sonar")
  expect_false(is.null(r$parsed)); expect_equal(r$provider, "deepseek")
  expect_match(r$failovers[1], "^perplexity: HTTP 503")
})

test_that("the breaker skips a provider after two failures in a row, for the rest of the job", {
  calls <- stub_chat(fail = "perplexity")
  b <- llm_breaker()
  for (i in 1:5) r <- llm_json(CFG, "perplexity", msgs, "k", fallbacks = fb, model = "sonar", breaker = b)
  expect_equal(sum(calls$by == "perplexity"), 2L)                 # not 5
  expect_equal(sum(calls$by == "deepseek"), 5L)                   # every batch still judged
  expect_match(r$failovers[1], "perplexity: skipped (failed 2 times earlier in this job)", fixed = TRUE)
  calls2 <- stub_chat(fail = "perplexity")
  for (i in 1:3) llm_json(CFG, "perplexity", msgs, "k", fallbacks = fb, breaker = NULL)
  expect_equal(sum(calls2$by == "perplexity"), 3L)                # no breaker: unchanged behaviour
})

test_that("a success clears the count, and when every provider is tripped all are tried again", {
  b <- llm_breaker(); b$fails$perplexity <- 1L
  calls <- stub_chat()
  llm_json(CFG, "perplexity", msgs, "k", fallbacks = fb, breaker = b)
  expect_equal(b$fails$perplexity, 0L)
  b2 <- llm_breaker(); b2$fails <- list(perplexity = 2L, deepseek = 2L, mistral = 2L)
  calls2 <- stub_chat()
  r <- llm_json(CFG, "perplexity", msgs, "k", fallbacks = fb, breaker = b2)
  expect_equal(r$provider, "perplexity"); expect_equal(calls2$by, "perplexity")
})

test_that("the judge and the abstract checks share one breaker per job", {
  adj <- paste(readLines(file.path(APP, "R", "claim_adjudicator.R"), warn = FALSE), collapse = "\n")
  expect_match(adj, "breaker <- llm_breaker()", fixed = TRUE)
  expect_match(adj, "model = model, breaker = breaker", fixed = TRUE)
  ev <- paste(readLines(file.path(APP, "R", "evidence_grader.R"), warn = FALSE), collapse = "\n")
  expect_match(ev, "breaker = breaker)", fixed = TRUE)
})

test_that("the judge's cost estimate includes Perplexity's per-request search fee", {
  h <- lapply(1:6, function(i) list(round = ((i - 1) %/% 2) + 1, text = strrep("x", 4000)))
  with_fee <- cae_estimate(h, CFG, "perplexity", "sonar")
  cfg0 <- CFG; cfg0$pricing$models$sonar$request <- 0
  no_fee <- cae_estimate(h, cfg0, "perplexity", "sonar")
  fee <- CFG$pricing$models$sonar$request; expect_gt(fee, 0)                           # the Agent API's web-search fee
  expect_equal(with_fee$high - no_fee$high, round(with_fee$calls * fee * 1.6, 2), tolerance = 0.011)
  expect_equal(cae_estimate(h, CFG, "deepseek", "deepseek-chat")$high,
               cae_estimate(h, cfg0, "deepseek", "deepseek-chat")$high)   # no fee: unchanged
})
