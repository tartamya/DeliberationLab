# Token Management Engine, step 5: the Responses-format adapter (OpenAI's
# Responses API, Perplexity's Agent API) and Gemini's thinking level
# (R/llm_api.R; docs/TME_Phase2_Specification.md sections 11 and 19).
# No network: requests are captured and answered in each API's own format.

net <- function(reply, env = parent.frame()) {
  rec <- new.env(); rec$bodies <- list(); rec$urls <- character(0)
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(url, headers, body, ...) {
    rec$bodies[[length(rec$bodies) + 1L]] <- body; rec$urls <- c(rec$urls, url); rec$headers <- headers
    reply(body, length(rec$bodies), url)
  }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()), envir = env)
  rec
}
resp <- function(text, status = "completed", reason = NULL, it = 50, ot = 30, rt = NULL, extra = list(), usage_extra = list())
  list(ok = TRUE, raw = c(list(status = status, incomplete_details = if (!is.null(reason)) list(reason = reason),
                               output = c(list(list(type = "reasoning", summary = list())),
                                          if (!is.null(text)) list(list(type = "message", role = "assistant",
                                                                        content = list(list(type = "output_text", text = text, annotations = list()))))),
                               usage = c(list(input_tokens = it, output_tokens = ot, total_tokens = it + ot,
                                              input_tokens_details = list(cached_tokens = 10)),
                                         if (!is.null(rt)) list(output_tokens_details = list(reasoning_tokens = rt)), usage_extra)), extra))
MSG2 <- list(list(role = "system", content = "You are careful."), list(role = "user", content = "Explain tides."))
LONG <- paste(rep("Tides rise and fall twice a day because the Moon's gravity pulls the oceans unevenly across the Earth.", 3), collapse = " ")

test_that("a model offered only on OpenAI's Responses API is sent there, in that format, and not stored", {
  rec <- net(function(body, n, url) resp("Tides follow the Moon.", rt = 12))
  r <- llm_chat(CFG, "openai", MSG2, "k", model = "gpt-6.2-sol-healthcare", max_tokens = 800, use_cache = FALSE, reasoning_effort = "low")
  expect_true(r$ok); expect_equal(r$text, "Tides follow the Moon.")
  expect_equal(rec$urls, "https://api.openai.com/v1/responses")
  b <- rec$bodies[[1]]
  expect_equal(b$instructions, "You are careful."); expect_length(b$input, 1); expect_equal(b$input[[1]]$role, "user")
  expect_equal(b$max_output_tokens, 800L); expect_false(b$store); expect_equal(b$reasoning$effort, "low")
  expect_null(b$messages); expect_null(b$max_tokens)
  expect_equal(r$status, "complete"); expect_equal(r$finish_raw, "completed")
  expect_equal(r$usage$prompt_tokens, 50); expect_equal(r$usage$completion_tokens, 30)
  expect_equal(r$usage$reasoning_tokens, 12); expect_equal(r$usage$cached_prompt_tokens, 10)
  expect_equal(rec$headers$Authorization, "Bearer k")
  # other OpenAI models stay on Chat Completions
  rec2 <- net(function(body, n, url) list(ok = TRUE, raw = list(choices = list(list(message = list(content = "ok"), finish_reason = "stop")))))
  llm_chat(CFG, "openai", MSG2, "k", model = "gpt-5.5", max_tokens = 100, use_cache = FALSE)
  expect_equal(rec2$urls, "https://api.openai.com/v1/chat/completions")
})

test_that("Responses replies: cut off (continued in words), out of budget, refused, filtered, failed", {
  rec <- net(function(body, n, url) if (n == 1) resp(LONG, status = "incomplete", reason = "max_output_tokens") else resp(" The Sun adds a smaller pull."))
  r <- llm_chat(CFG, "openai", MSG2, "k", model = "gpt-6.2-sol-healthcare", max_tokens = 800, use_cache = FALSE)
  expect_equal(r$recovery$kind, "continued"); expect_equal(r$recovery$method, "message"); expect_equal(r$status, "complete")
  expect_equal(r$text, paste0(LONG, " The Sun adds a smaller pull."))
  b2 <- rec$bodies[[2]]
  expect_equal(vapply(b2$input, `[[`, "", "role"), c("user", "assistant", "user"))
  expect_match(b2$input[[3]]$content, "Continue EXACTLY", fixed = TRUE)
  st <- function(raw) { net(function(body, n, url) raw); llm_chat(CFG, "openai", MSG2, "k", model = "gpt-6.2-sol-healthcare", max_tokens = 800, use_cache = FALSE, json = TRUE) }
  e <- st(resp(NULL, status = "incomplete", reason = "max_output_tokens", rt = 800, ot = 800))
  expect_false(e$ok); expect_equal(e$finish_raw, "max_output_tokens"); expect_match(e$error, "reasoning counts against it")
  refusal <- list(ok = TRUE, raw = list(status = "completed", output = list(list(type = "message", content = list(list(type = "refusal", refusal = "I can't help with that."))))))
  rf <- st(refusal); expect_false(rf$ok); expect_equal(rf$status, "refused"); expect_match(rf$error, "^Model refused")
  fl <- st(resp("Partial", status = "incomplete", reason = "content_filter")); expect_equal(fl$status, "filtered")
  fa <- st(list(ok = TRUE, raw = list(status = "failed", error = list(code = "server_error", message = "boom"), output = list())))
  expect_false(fa$ok); expect_match(fa$error, "boom"); expect_equal(fa$status, "failed_before_output")
  # a refused temperature is dropped and the request sent again
  rec3 <- net(function(body, n, url) if (!is.null(body$temperature)) list(ok = FALSE, error = "API error (400): Unsupported parameter: 'temperature'") else resp("ok"))
  t <- llm_chat(CFG, "openai", MSG2, "k", model = "gpt-6.2-sol-healthcare", max_tokens = 100, temperature = 0.3, use_cache = FALSE)
  expect_true(t$ok); expect_match(t$dropped, "temperature"); expect_length(rec3$bodies, 2)
})

test_that("Perplexity goes to its Agent API: the app's sonar names become its model, effort and web search", {
  sr <- list(type = "search_results", queries = list("tides"),
             results = list(list(id = 2, url = "https://b.example/tides", title = "Tides B"), list(id = 1, url = "https://a.example/moon", title = "Moon A")))
  rec <- net(function(body, n, url) resp("Tides come from the Moon [1][2].", extra = list(), it = 400, ot = 60,
                                         usage_extra = list(cost = list(currency = "USD", total_cost = 0.00321))) |>
               (\(x) { x$raw$output <- c(list(sr), x$raw$output); x })())
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("pplx"))
  r <- with_usage_context(list(context_type = "debate", context_id = "PX", job_id = "PX", process = "job"),
         llm_chat(CFG, "perplexity", MSG2, "k", model = "sonar", max_tokens = 600, use_cache = FALSE))
  expect_equal(rec$urls, "https://api.perplexity.ai/v1/agent")
  b <- rec$bodies[[1]]
  expect_equal(b$model, "perplexity/sonar"); expect_equal(b$tools[[1]]$type, "web_search"); expect_false(b$store)
  expect_equal(b$tool_choice, "required"); expect_null(b[["_note"]])                 # it always searches; notes are not sent
  expect_equal(r$text, "Tides come from the Moon [1][2].\n\nSources:\n[1] Moon A -- https://a.example/moon\n[2] Tides B -- https://b.example/tides")
  d <- usage_read(); d <- d[d$job_id == "PX", ]
  expect_equal(d$cost_usd, 0.00321); expect_equal(d$cost_source, "provider")    # Perplexity's own reported cost
  rec2 <- net(function(body, n, url) resp("ok"))
  llm_chat(CFG, "perplexity", MSG2, "k", model = "sonar-pro", max_tokens = 600, use_cache = FALSE)
  expect_equal(rec2$bodies[[1]]$effort, "fast"); expect_null(rec2$bodies[[1]]$model)
  llm_chat(CFG, "perplexity", MSG2, "k", model = "sonar-reasoning-pro", max_tokens = 600, use_cache = FALSE)
  expect_equal(rec2$bodies[[2]]$effort, "low")
  expect_equal(provider_by_id(CFG, "perplexity")$api_type, "openai_responses")
})

test_that("Gemini is sent a thinking level its model accepts, dropped if refused", {
  gem <- function(text, finish = "STOP", thoughts = 40) list(ok = TRUE, raw = list(
    candidates = list(list(content = list(parts = list(list(text = text))), finishReason = finish)),
    usageMetadata = list(promptTokenCount = 30, candidatesTokenCount = 20, thoughtsTokenCount = thoughts)))
  rec <- net(function(body, n, url) gem("Tides follow the Moon."))
  r <- llm_chat(CFG, "gemini", MSG2, "k", model = "gemini-3.6-flash", max_tokens = 800, use_cache = FALSE)
  expect_equal(rec$bodies[[1]]$generationConfig$thinkingConfig$thinkingLevel, "LOW")   # structured: low, below its default
  expect_match(rec$urls[1], "gemini-3.6-flash:generateContent$")
  expect_equal(r$usage$completion_tokens, 60); expect_equal(r$usage$reasoning_tokens, 40)   # thoughts billed as output
  llm_chat(CFG, "gemini", MSG2, "k", model = "gemini-3.6-flash", max_tokens = 800, use_cache = FALSE, reasoning_effort = "high")
  expect_equal(rec$bodies[[2]]$generationConfig$thinkingConfig$thinkingLevel, "HIGH")   # a turn: the sidebar's level
  llm_chat(CFG, "gemini", MSG2, "k", model = "gemini-3.8-flash", max_tokens = 800, use_cache = FALSE, reasoning_effort = "minimal")
  expect_equal(rec$bodies[[3]]$generationConfig$thinkingConfig$thinkingLevel, "LOW")    # 3.8 Flash has no minimal
  rec2 <- net(function(body, n, url) if (!is.null(body$generationConfig$thinkingConfig)) list(ok = FALSE, error = "API error (400): thinking_level is not supported") else gem("ok"))
  r2 <- llm_chat(CFG, "gemini", MSG2, "k", model = "gemini-3.6-flash", max_tokens = 800, use_cache = FALSE)
  expect_true(r2$ok); expect_match(r2$dropped, "thinkingLevel"); expect_length(rec2$bodies, 2)
  # CONTINUATION (the per-request limit reached) is a cut-off like MAX_TOKENS
  rec3 <- net(function(body, n, url) if (n == 1) gem(LONG, finish = "CONTINUATION") else gem(" And the Sun.", finish = "STOP"))
  r3 <- llm_chat(CFG, "gemini", MSG2, "k", model = "gemini-3.6-flash", max_tokens = 800, use_cache = FALSE)
  expect_equal(r3$recovery$kind, "continued"); expect_equal(r3$text, paste0(LONG, " And the Sun."))
  expect_equal(as.character(tme_status(list(ok = FALSE, finish_raw = "MALFORMED_RESPONSE"))), "failed_before_output")
  expect_equal(as.character(tme_status(list(ok = TRUE, text = "x", finish_raw = "LANGUAGE"))), "filtered")
})

test_that("the configuration: current Gemini models with records; no retired ones; every adapter registered", {
  g <- provider_by_id(CFG, "gemini")
  expect_equal(g$default_model, "gemini-3.6-flash")
  expect_false(any(c("gemini-2.0-flash", "gemini-1.5-pro") %in% unlist(g$models)))
  for (m in unlist(g$models)) {
    cap <- tme_capability(CFG, "gemini", m)
    expect_true(cap$verified, info = m); expect_equal(cap$max_output, 65536, info = m)
    expect_false(is.null(CFG$pricing$models[[m]]), info = m)
  }
  expect_equal(tme_capability(CFG, "gemini", "gemini-3.1-pro-preview")$reasoning$default, "high")
  expect_equal(tme_registry_problems(CFG), character(0))
  expect_false(any(startsWith(tme_unverified_models(CFG), "gemini: ")))
  expect_equal(tme_capability(CFG, "openai", "gpt-6.2-astra-healthcare")$api, "openai_responses")
  expect_true(all(c("openai_chat", "anthropic", "gemini", "openai_responses") %in% names(API_HANDLERS)))
  expect_equal(tme_reasoning_fields(tme_capability(CFG, "gemini", "gemini-3.6-flash"), "medium"), list(gemini_thinking_level = "MEDIUM"))
  expect_equal(CFG$pricing$models$sonar$request, 0.0025)
  expect_false(any(startsWith(names(CFG$pricing$models), "_")))                  # notes sit outside the model list
})

test_that("a model's own reasoning levels replace its provider's list (step 1's merge kept the provider's)", {
  expect_equal(tme_capability(CFG, "gemini", "gemini-3.8-flash")$reasoning$levels, c("low", "medium", "high"))
  expect_equal(tme_capability(CFG, "glm", "glm-5.2")$reasoning$levels, c("none", "minimal", "low", "medium", "high", "xhigh", "max"))
  expect_equal(tme_capability(CFG, "glm", "glm-5.4")$reasoning$levels, c("low", "high", "max"))     # the provider's, unchanged
  expect_equal(tme_capability(CFG, "gemini", "gemini-3.8-flash")$reasoning$default, "medium")        # other fields kept
})
