# The Source Auditor's providers (the user's choice, 2026-12-23): Grok by
# default, then Claude, then Perplexity, then the usual order. No request leaves
# the machine: the network is stubbed per provider.

FIVE <- list(experts = list(list(name = "Source Auditor", role = "Empirical Evidence Auditor"),
                            list(name = "Proposer", role = "Proponent / Causal Advocate"),
                            list(name = "Challenger", role = "Skeptic / Falsifier"),
                            list(name = "Steelman", role = "Steelman")))

test_that("the auditor role carries its order: Grok, Claude, Perplexity; roles without one carry none", {
  expect_equal(role_provider_order(CFG, "Empirical Evidence Auditor"), c("grok", "claude", "perplexity"))
  expect_length(role_provider_order(CFG, "Optimist"), 0)                       # a role without its own order
  expect_length(role_provider_order(CFG, "No such role"), 0)
})

test_that("seating: the auditor takes the first of its providers that is active; the others share the rest", {
  prov <- function(provs) vapply(agents_from_plan(CFG, FIVE, provs), `[[`, "", "provider")
  p <- prov(c("deepseek", "mistral", "grok", "claude"))
  expect_equal(p[1], "grok"); expect_false("grok" %in% p[-1])                 # the auditor alone on Grok
  expect_equal(p[-1], c("deepseek", "mistral", "claude"))
  expect_equal(prov(c("deepseek", "claude", "mistral"))[1], "claude")         # no Grok: Claude next
  expect_equal(prov(c("deepseek", "perplexity"))[1], "perplexity")
  # no auditor provider ticked: Proposer DeepSeek, Challenger Mistral (DeepSeek taken), Steelman shares DeepSeek
  # (its only ticked choice), and the auditor takes the remaining rotation
  expect_equal(prov(c("deepseek", "mistral")), c("deepseek", "deepseek", "mistral", "deepseek"))
  expect_equal(prov("grok"), rep("grok", 4))                                  # one provider: everyone on it
})

# A network where some providers fail: OpenAI-style and Anthropic-style replies.
fake_providers <- function(e, failing, env = parent.frame()) {
  rec <- new.env(); rec$hits <- character(0)
  orig <- get("safe_api_post", envir = e)
  host <- function(url) if (grepl("x.ai", url)) "grok" else if (grepl("anthropic", url)) "claude" else if (grepl("openai.com", url)) "openai"
                        else if (grepl("perplexity", url)) "perplexity" else if (grepl("deepseek", url)) "deepseek" else "other"
  assign("safe_api_post", function(url, headers, body, ...) {
    h <- host(url); rec$hits <- c(rec$hits, h)
    if (h %in% failing) return(list(ok = FALSE, error = "API error (500): down for the test"))
    if (h == "claude") return(list(ok = TRUE, raw = list(content = list(list(type = "text", text = "An audit. Confidence: 60%")),
                                                          usage = list(input_tokens = 900, output_tokens = 100))))
    sys <- body$messages[[1]]$content %||% body$instructions %||% ""
    txt <- if (grepl("JSON", sys)) '{"summary": "s", "nodes": [], "edges": []}' else "A turn. Confidence: 60%"
    # Perplexity answers in the Agent API's Responses format (step 5)
    if (h == "perplexity") return(list(ok = TRUE, raw = list(status = "completed",
      output = list(list(type = "message", content = list(list(type = "output_text", text = txt)))),
      usage = list(input_tokens = 900, output_tokens = 100))))
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = txt), finish_reason = "stop")),
                               usage = list(prompt_tokens = 900, completion_tokens = 100)))
  }, envir = e)
  withr::defer(assign("safe_api_post", orig, envir = e), envir = env)
  rec
}
run_two_rounds <- function(e, failing) {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  rec <- fake_providers(e, failing)
  assign("ollama_unload_all", function(...) character(0), envir = e)
  out <- NULL
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("grok", "deepseek"), meta_provider = "deepseek", meta_model = "deepseek-chat",
      topic = "Do speed cameras reduce deaths?", problem_details = "", critical_rules = "", apply_rules_debate = FALSE,
      apply_rules_consensus = FALSE, debate_title = "", mode = "Panel Discussion", moderator = "Neutral",
      objective = cfg_names(CFG$objectives)[1], n_rounds = 2, max_tokens = 4096, temperature = 0.7, reasoning_effort_idx = 2,
      language = "", auto_stop = FALSE, use_cache = FALSE, coordinator = "", narrative_type = "", narrative_type_custom = "",
      panel_design = "free", cae_live_level = "off")
    rv$ui_keys <- list(grok = "k", claude = "k", perplexity = "k", deepseek = "k")
    rv$agents <- list(agent_from_role(CFG, "Empirical Evidence Auditor", provider = "grok", overrides = list(name = "Source Auditor")),
                      agent_from_role(CFG, "Steelman", provider = "deepseek"))
    session$flushReact(); delib_ready(rv); session$setInputs(run_discussion = 1)
    for (i in 1:80) { later::run_now(0.05); session$flushReact(); if (!isTRUE(rv$running)) break }
    out <<- vapply(Filter(function(h) h$agent == "Source Auditor", rv$history), function(h) h$provider %||% "", "")
  })
  list(auditor = out, hits = rec$hits)
}

test_that("failover: when Grok fails the auditor moves to Perplexity, which can search -- and to Claude if Perplexity fails too (testServer)", {
  # The user's decision, 31 Dec 2026 (was Claude first): an evidence role falls back to a provider that can search.
  e <- load_app_env()
  r1 <- run_two_rounds(e, failing = "grok")
  expect_equal(r1$auditor, c("perplexity", "perplexity"))                     # not DeepSeek, the general order's first
  expect_true("perplexity" %in% r1$hits)                                      # allowed for the auditor alone
  r2 <- run_two_rounds(e, failing = c("grok", "perplexity"))
  expect_equal(r2$auditor, c("claude", "claude"))                             # then the rest of its own order
})

# ---- the other three seats (the user's choices, 2026-12-23) ------------------------------------------
test_that("Proposer, Challenger and Steelman carry the user's orders", {
  expect_equal(role_provider_order(CFG, "Proponent / Causal Advocate"), c("glm", "deepseek", "claude", "openai"))
  expect_equal(role_provider_order(CFG, "Skeptic / Falsifier"), c("deepseek", "openai", "sarvam", "mistral"))
  expect_equal(role_provider_order(CFG, "Steelman"), c("glm", "claude", "openai", "deepseek"))
})

test_that("seating claims providers in speaking order: the Steelman yields GLM to the Proposer when it has another choice", {
  prov <- function(provs) vapply(agents_from_plan(CFG, FIVE, provs), `[[`, "", "provider")
  ticked <- c("grok", "sarvam", "celeris", "mistral", "deepseek", "glm")          # the default ticks
  expect_equal(prov(ticked), c("grok", "glm", "deepseek", "glm"))                  # Steelman: Claude/OpenAI unticked -> shares GLM
  expect_equal(prov(c(ticked, "claude")), c("grok", "glm", "deepseek", "claude"))  # Claude ticked -> its own seat
  expect_equal(prov(c(ticked, "claude", "openai")), c("grok", "glm", "deepseek", "claude"))
  expect_equal(prov(c("grok", "openai", "glm", "claude")), c("grok", "glm", "openai", "claude"))   # Challenger: no DeepSeek -> OpenAI
})

test_that("failover: a Challenger whose DeepSeek fails moves to OpenAI, then Sarvam (testServer)", {
  e <- load_app_env()
  run_challenger <- function(failing) {
    withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
    rec <- fake_providers(e, failing)
    assign("ollama_unload_all", function(...) character(0), envir = e)
    out <- NULL
    shiny::testServer(e$server, {
      session$setInputs(active_providers = c("deepseek", "glm"), meta_provider = "glm", meta_model = "glm-5.3-flash",
        topic = "Do speed cameras reduce deaths?", problem_details = "", critical_rules = "", apply_rules_debate = FALSE,
        apply_rules_consensus = FALSE, debate_title = "", mode = "Panel Discussion", moderator = "Neutral",
        objective = cfg_names(CFG$objectives)[1], n_rounds = 1, max_tokens = 4096, temperature = 0.7, reasoning_effort_idx = 2,
        language = "", auto_stop = FALSE, use_cache = FALSE, coordinator = "", narrative_type = "", narrative_type_custom = "",
        panel_design = "free", cae_live_level = "off")
      rv$ui_keys <- list(deepseek = "k", glm = "k", openai = "k", sarvam = "k", mistral = "k")
      rv$agents <- list(agent_from_role(CFG, "Skeptic / Falsifier", provider = "deepseek", overrides = list(name = "Challenger")),
                        agent_from_role(CFG, "Steelman", provider = "glm"))
      session$flushReact(); delib_ready(rv); session$setInputs(run_discussion = 1)
      for (i in 1:80) { later::run_now(0.05); session$flushReact(); if (!isTRUE(rv$running)) break }
      out <<- vapply(Filter(function(h) h$agent == "Challenger", rv$history), function(h) h$provider %||% "", "")
    })
    out
  }
  expect_equal(run_challenger("deepseek"), "openai")
  expect_equal(run_challenger(c("deepseek", "openai")), "sarvam")
})
