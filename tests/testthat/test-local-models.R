# Local servers (Ollama, GPT4All) serve only what is installed; the app must
# offer those models, not the config's guesses. Network is never touched: the
# fetch function is injected.

clear_cache <- function() rm(list = ls(.local_models_cache), envir = .local_models_cache)

test_that("a running local server's installed models replace the config list", {
  clear_cache()
  seen <- NULL
  def <- provider_by_id(CFG, "local")$default_model                  # qwen2.5:7b
  pm <- provider_models(CFG, "local", fetch = function(url) { seen <<- url; c("qwen3:latest", def) })
  expect_equal(pm$source, "installed")
  expect_equal(pm$models, c(def, "qwen3:latest"))                    # configured default first when installed
  expect_match(seen, "/v1/models$")                                  # derived from the chat endpoint
})

test_that("an installed list without the configured default starts with an installed model", {
  clear_cache()
  pm <- provider_models(CFG, "local", fetch = function(url) "qwen3:latest")
  expect_equal(pm$models, "qwen3:latest")
  expect_false("mistral:7b" %in% pm$models)                          # the model that 404'd is no longer offered
})

test_that("server off, empty, or a cloud provider: the config list, unchanged", {
  clear_cache()
  off <- provider_models(CFG, "local", fetch = function(url) stop("connection refused"))
  expect_equal(off$source, "config"); expect_true("qwen2.5:7b" %in% off$models)
  clear_cache()
  expect_equal(provider_models(CFG, "local", fetch = function(url) character(0))$source, "config")
  called <- FALSE
  cloud <- provider_models(CFG, "deepseek", fetch = function(url) { called <<- TRUE; "x" })
  expect_false(called)                                               # cloud endpoints are never probed
  expect_equal(cloud$models[1], provider_by_id(CFG, "deepseek")$default_model)
  expect_equal(provider_models(CFG, "no-such-provider")$models, character(0))
})

test_that("results are cached, so the UI does not query the server on every redraw", {
  clear_cache()
  n <- 0
  f <- function(url) { n <<- n + 1; "qwen3:latest" }
  provider_models(CFG, "local", fetch = f); provider_models(CFG, "local", fetch = f)
  expect_equal(n, 1)
  clear_cache()
})

# ---- Thinking models (verified against the Mistral API, 2026-12-13) ---------
test_that("thinking models are read from providers.json", {
  expect_true(model_thinks(CFG, "mistral", "mistral-large-latest"))
  expect_true(model_thinks(CFG, "deepseek", "deepseek-reasoner"))
  expect_false(model_thinks(CFG, "mistral", "mistral-medium-3.5"))
  expect_false(model_thinks(CFG, "deepseek", "deepseek-chat"))
  expect_false(model_thinks(CFG, "no-such-provider", "x"))
  expect_false(model_thinks(CFG, "mistral", NA_character_))
})

test_that("meta pickers label thinking models and preselect a fast one", {
  mc <- meta_model_choices(CFG, "mistral")
  expect_equal(mc$selected, "mistral-small-latest")   # current, priced, does not think (2026-12-27)                 # not the thinking default
  expect_false(model_thinks(CFG, "mistral", mc$selected))
  lab <- names(mc$choices)[mc$choices == "mistral-large-latest"]
  expect_match(lab, "thinks")
  expect_equal(names(mc$choices)[mc$choices == "mistral-small-latest"], "mistral-small-latest")
  expect_setequal(unname(mc$choices), provider_models(CFG, "mistral")$models)  # values are still model ids
  expect_equal(meta_model_choices(CFG, "deepseek")$selected, "deepseek-chat")    # the only DeepSeek model that does not think
})

test_that("a provider whose models all think still gets a selection", {
  cfg2 <- cfg_thinks(CFG, "mistral", TRUE)
  mc <- meta_model_choices(cfg2, "mistral")
  expect_equal(mc$selected, provider_by_id(cfg2, "mistral")$default_model)     # every model thinks: the provider's default (2026-12-27)
  expect_true(all(grepl("thinks", names(mc$choices))))
})

test_that("an empty reply after hidden reasoning gives advice that fits the meta jobs", {
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(...) list(ok = TRUE, raw = list(
    choices = list(list(message = list(content = ""), finish_reason = "length")),
    usage = list(completion_tokens_details = list(reasoning_tokens = 5999)))), envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()))
  r <- llm_chat(CFG, "mistral", list(list(role = "user", content = "x")), "k",
                model = "mistral-large-latest", max_tokens = 6000, use_cache = FALSE)
  expect_false(r$ok)
  expect_match(r$error, "reasoning_tokens=5999")
  expect_match(r$error, "Choose a model that does not think")
  expect_no_match(r$error, "1500-2500")
})

# ---- Structured (meta) calls default to a model that does not think ---------
stub_llm_chat <- function(env = globalenv()) {
  calls <- new.env(); calls$log <- list()
  orig <- get("llm_chat", envir = env)
  assign("llm_chat", function(cfg, provider_id, messages, api_key, model = NULL, ...) {
    calls$log[[length(calls$log) + 1]] <- list(provider = provider_id, model = model)
    if (identical(provider_id, "mistral")) return(list(ok = FALSE, error = "empty content"))
    list(ok = TRUE, text = '{"a": 1}', model = model, usage = list())
  }, envir = env)
  withr::defer(assign("llm_chat", orig, envir = env), envir = parent.frame())
  calls
}

test_that("llm_json uses a fast model for the primary when none is chosen, and for every fallback", {
  calls <- stub_llm_chat()
  r <- llm_json(CFG, "mistral", list(list(role = "user", content = "x")), "k",
                fallbacks = list(list(provider = "deepseek", key = "k")))
  expect_true(r$ok); expect_equal(r$provider, "deepseek")
  models <- vapply(calls$log, function(x) x$model, "")
  expect_equal(models[1], "mistral-small-latest")         # not the thinking default mistral-large-latest
  expect_equal(tail(models, 1), "deepseek-chat")         # not deepseek-reasoner
  expect_false(any(vapply(calls$log, function(x) model_thinks(CFG, x$provider, x$model), TRUE)))
})

test_that("an explicitly chosen model is still honoured, thinking or not", {
  calls <- stub_llm_chat()
  llm_json(CFG, "deepseek", list(list(role = "user", content = "x")), "k", model = "deepseek-reasoner")
  expect_equal(calls$log[[1]]$model, "deepseek-reasoner")
})

test_that("planner and export pass the chosen model through", {
  calls <- stub_llm_chat()
  run_planner("Should cities ban cars?", CFG, "deepseek", "k", use_cache = FALSE, model = "deepseek-flash")
  expect_equal(calls$log[[1]]$model, "deepseek-flash")
  calls$log <- list()
  synthesize_format(CFG, CFG$output_formats[[which(vapply(CFG$output_formats, function(f) identical(f$kind, "llm"), TRUE))[1]]]$name,
                    "t", list(list(agent = "A", round = 1, text = "hi")), provider_id = "deepseek", api_key = "k")
  expect_equal(calls$log[[1]]$model, "deepseek-chat")    # no model chosen -> the fast default
})

test_that("slow-reasoning Grok models are marked, and grok-4.5 stays preselected (2026-12-14)", {
  mc <- meta_model_choices(CFG, "grok")
  expect_equal(mc$selected, "grok-4.5")
  expect_match(names(mc$choices)[mc$choices == "grok-4.7"], "thinks")
  expect_true(model_thinks(CFG, "grok", "grok-4.5"))                          # it reasons (its capability record); not marked slow
  expect_false(model_slow(CFG, "grok", "grok-4.5"))
  expect_match(names(mc$choices)[mc$choices == "grok-4.5"], "\\(thinks\\)$")
})

test_that("a timeout from a thinking model says what to do", {
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(...) list(ok = FALSE, error = "Network/timeout error: Timeout was reached [api.x.ai]"), envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()))
  r <- llm_chat(CFG, "grok", list(list(role = "user", content = "x")), "k", model = "grok-4.7", max_tokens = 10, use_cache = FALSE)
  expect_match(r$error, "grok-4.7 reasons at length"); expect_match(r$error, "Choose a model that does not think")
  r2 <- llm_chat(CFG, "grok", list(list(role = "user", content = "x")), "k", model = "grok-4.5", max_tokens = 10, use_cache = FALSE)
  expect_no_match(r2$error, "reasons at length")
})
