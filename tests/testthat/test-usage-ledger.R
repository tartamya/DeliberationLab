# The strict token/cost ledger (R/usage_ledger.R). No request leaves the
# machine: the network call (safe_api_post) is replaced by a recorder that also
# counts every request, so "one ledger row per request" can be checked exactly.
# Each test writes to its own temporary ledger folder.

reply <- function(content, pt = 1000, ct = 200, cached = NULL, reasoning = NULL, finish = "stop")
  list(ok = TRUE, raw = list(choices = list(list(message = list(content = content), finish_reason = finish)),
                             usage = c(list(prompt_tokens = pt, completion_tokens = ct),
                                       if (!is.null(cached)) list(prompt_tokens_details = list(cached_tokens = cached)),
                                       if (!is.null(reasoning)) list(completion_tokens_details = list(reasoning_tokens = reasoning)))))
fake_network <- function(where, replies, env = parent.frame()) {
  rec <- new.env(); rec$n <- 0L; rec$urls <- character(0)
  orig <- get("safe_api_post", envir = where)
  assign("safe_api_post", function(url, headers, body, ...) {
    rec$n <- rec$n + 1L; rec$urls <- c(rec$urls, url)
    if (is.function(replies)) replies(body, rec$n) else replies[[min(rec$n, length(replies))]]
  }, envir = where)
  withr::defer(assign("safe_api_post", orig, envir = where), envir = env)
  rec
}

test_that("every provider's usage is read in full: cached input, reasoning, and Gemini's billed thinking", {
  oa <- .usage_from(list(usage = list(prompt_tokens = 1200, completion_tokens = 300,
                                      prompt_tokens_details = list(cached_tokens = 1000),
                                      completion_tokens_details = list(reasoning_tokens = 250))), "openai_chat")
  expect_equal(unlist(oa), c(prompt_tokens = 1200, completion_tokens = 300, cached_prompt_tokens = 1000, reasoning_tokens = 250))
  ds <- .usage_from(list(usage = list(prompt_tokens = 900, completion_tokens = 100, prompt_cache_hit_tokens = 640)), "openai_chat")
  expect_equal(ds$cached_prompt_tokens, 640)                                        # DeepSeek's own field
  an <- .usage_from(list(usage = list(input_tokens = 100, output_tokens = 50, cache_read_input_tokens = 400,
                                      cache_creation_input_tokens = 30)), "anthropic")
  expect_equal(c(an$prompt_tokens, an$cached_prompt_tokens), c(530, 400))           # cache reads and writes are billed input too
  ge <- .usage_from(list(usageMetadata = list(promptTokenCount = 800, candidatesTokenCount = 120, thoughtsTokenCount = 900)), "gemini")
  expect_equal(c(ge$completion_tokens, ge$reasoning_tokens), c(1020, 900))          # thinking was being missed
  expect_null(.usage_from(list(choices = list()), "openai_chat"))
})

test_that("each row is priced at the rates of its own model, with cached input at its own rate", {
  P <- CFG$pricing
  r <- usage_row(P, "glm", "glm-5.3-flash", list(prompt_tokens = 10000, completion_tokens = 2000, cached_prompt_tokens = 8000))
  expect_equal(r$cost_usd, (2000 * 0.15 + 8000 * 0.03 + 2000 * 0.5) / 1e6)
  expect_equal(r$status, "billed"); expect_true(r$priced)
  expect_equal(llm_cost(P, "glm-5.3-flash", 10000, 2000, cached_prompt_tokens = 8000), r$cost_usd)   # the meter agrees
  full <- usage_row(P, "mistral", "mistral-small-latest", list(prompt_tokens = 1000, completion_tokens = 0, cached_prompt_tokens = 900))
  expect_equal(full$cost_usd, 1000 * P$models[["mistral-small-latest"]]$input / 1e6)   # no cached price published: full rate
  dc <- usage_row(P, "deepseek", "deepseek-chat", list(prompt_tokens = 1000, completion_tokens = 0, cached_prompt_tokens = 900))
  expect_equal(dc$cost_usd, (100 * 0.3 + 900 * 0.006) / 1e6)                          # DeepSeek's cache-hit rate (pricing page, 2026-12-26)
  nr <- usage_row(P, "deepseek", "deepseek-chat", NULL)
  expect_true(is.na(nr$cost_usd)); expect_equal(nr$status, "no_usage_reported")    # unknown -- never a silent $0
  fl <- usage_row(P, "deepseek", "deepseek-chat", NULL, ok = FALSE)
  expect_equal(fl$cost_usd, 0); expect_equal(fl$status, "failed")                   # an error reply is not billed
  fb <- usage_row(P, "deepseek", "deepseek-reasoner", list(prompt_tokens = 500, completion_tokens = 4000), ok = FALSE)
  expect_equal(fb$status, "failed_billed"); expect_gt(fb$cost_usd, 0)
  ac <- usage_row(P, "deepseek", "deepseek-chat", list(prompt_tokens = 500, completion_tokens = 50), app_cached = TRUE)
  expect_equal(ac$cost_usd, 0); expect_equal(ac$status, "app_cache")
  up <- usage_row(P, "x", "no-such-model", list(prompt_tokens = 10, completion_tokens = 10))
  expect_false(up$priced)
})

test_that("llm_chat records every request: a JSON retry, a failover, and a reply that spent its budget thinking", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  rec <- fake_network(globalenv(), function(body, n) {
    if (grepl("deepseek", body$model)) reply("not json at all", pt = 1000, ct = 100)   # twice: the call and its retry
    else reply('{"ok": true}', pt = 1100, ct = 60)                                     # the fallback provider answers
  })
  msgs <- list(list(role = "system", content = "Reply with JSON."), list(role = "user", content = "go"))
  r <- with_usage_context(list(context_type = "debate", context_id = "D1", job_id = "J1", process = "job"),
         llm_json(CFG, "deepseek", msgs, "k", fallbacks = list(list(provider = "mistral", key = "k"))))
  expect_false(is.null(r$parsed)); expect_equal(r$provider, "mistral")
  d <- usage_read(); d <- d[d$job_id == "J1", ]
  expect_equal(nrow(d), rec$n); expect_equal(rec$n, 3L)                              # one row per request sent
  expect_equal(d$provider, c("deepseek", "deepseek", "mistral"))
  expect_equal(d$cost_usd, unname(mapply(function(m, p, c) llm_cost(CFG$pricing, m, p, c), d$model, d$prompt_tokens, d$completion_tokens)),
               ignore_attr = TRUE)                                                    # each at its own provider's price
  # a thinking model that spent its whole budget and returned nothing: still billed, still recorded
  rec2 <- fake_network(globalenv(), list(reply("", pt = 800, ct = 4000, reasoning = 4000, finish = "length")))
  x <- with_usage_context(list(context_type = "debate", context_id = "D1", job_id = "J2", process = "job"),
         llm_chat(CFG, "deepseek", msgs, "k", model = "deepseek-reasoner", use_cache = FALSE))
  expect_false(isTRUE(x$ok))
  b <- usage_read(); b <- b[b$job_id == "J2", ]
  # (sent twice: the second time with a larger budget -- both requests recorded)
  expect_equal(nrow(b), rec2$n); expect_equal(rec2$n, 2L)
  expect_equal(unique(b$status), "failed_billed"); expect_equal(b$reasoning_tokens, c(4000, 4000)); expect_true(all(b$cost_usd > 0))
})

test_that("the ledger is read back across files and summarised per debate, run or job", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  P <- CFG$pricing
  usage_write(rbind(
    usage_row(P, "deepseek", "deepseek-chat", list(prompt_tokens = 1000, completion_tokens = 100), ctx = list(context_type = "debate", context_id = "A", context_label = "Topic A")),
    usage_row(P, "deepseek", "deepseek-chat", NULL, ctx = list(context_type = "debate", context_id = "A")),
    usage_row(P, "x", "no-such-model", list(prompt_tokens = 10, completion_tokens = 10), ctx = list(context_type = "invention", context_id = "B"))))
  old <- .USAGE$process; .USAGE$process <- "job"; on.exit(.USAGE$process <- old)
  usage_write(usage_row(P, "glm", "glm-5.4", list(prompt_tokens = 50, completion_tokens = 5), ctx = list(context_type = "debate", context_id = "A")))
  d <- usage_read()
  expect_equal(nrow(d), 4L); expect_length(list.files(Sys.getenv("DELIB_USAGE_DIR")), 2)   # one file per process
  s <- usage_summary(d)
  a <- s[s$context_id == "A", ]
  expect_equal(a$calls, 3); expect_equal(a$unreported, 1); expect_equal(a$context_label, "Topic A")
  expect_equal(a$cost_usd, sum(d$cost_usd[d$context_id == "A"], na.rm = TRUE))
  expect_equal(s$unpriced[s$context_id == "B"], 1)
})

test_that("a debate's record holds every request of the debate and its preparation; other work stays out (testServer)", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  e <- load_app_env()
  rec <- fake_network(e, function(body, n) {
    sys <- body$messages[[1]]$content %||% ""
    if (grepl("JSON", sys)) reply('{"summary": "s", "nodes": [], "edges": [], "claims": []}', pt = 700, ct = 80, cached = 300)
    else reply("My position, with reasons. Confidence: 70%", pt = 1500, ct = 220, cached = 600)
  })
  assign("ollama_unload_all", function(...) character(0), envir = e)
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("deepseek", "mistral"), meta_provider = "deepseek", meta_model = "deepseek-chat",
      topic = "Should cities ban cars from their centres?", problem_details = "", critical_rules = "", apply_rules_debate = FALSE,
      apply_rules_consensus = FALSE, debate_title = "", mode = "Panel Discussion", moderator = "Neutral",
      objective = cfg_names(CFG$objectives)[1], n_rounds = 2, max_tokens = 4096, temperature = 0.7, reasoning_effort_idx = 2,
      language = "", auto_stop = FALSE, use_cache = FALSE, coordinator = "", narrative_type = "", narrative_type_custom = "",
      panel_design = "free", cae_live_level = "off")
    rv$ui_keys <- list(deepseek = "k-test", mistral = "k-test")
    # preparation: a planner call made before Run, exactly as the Planner tab makes it
    prep_id <- rv$next_debate_id
    p <- e$llm_chat(cfg, "deepseek", list(list(role = "user", content = "plan, as JSON")), "k-test", model = "deepseek-chat", use_cache = FALSE)   # the app's own copy: stubbed network
    log_usage("planner", p$provider, p$model, p$usage, p$cached)
    # an unrelated Invention call: its own record, never the debate's
    q <- e$llm_chat(cfg, "deepseek", list(list(role = "user", content = "ideas")), "k-test", model = "deepseek-chat", use_cache = FALSE)
    log_usage("invention ideas", q$provider, q$model, q$usage, q$cached)
    rv$agents <- lapply(1:2, function(k) new_agent(CFG, name = paste0("Speaker", k), role = "Proponent", expertise = "e",
                                                   provider = c("deepseek", "mistral")[k]))
    session$flushReact()
    delib_ready(rv); session$setInputs(run_discussion = 1)
    for (i in 1:80) { later::run_now(0.05); session$flushReact(); if (!isTRUE(rv$running)) break }
    expect_false(isTRUE(rv$running)); expect_length(rv$history, 4)
    session$elapse(6000)                                                       # any unlabelled rows are written too
    expect_equal(rv$debate_id, prep_id)                                         # the debate took the prepared id
    d <- usage_read()
    expect_equal(nrow(d), rec$n)                                                # STRICT: every request sent is in the ledger
    mine <- d[d$context_id == rv$debate_id, ]
    expect_true("preparation" %in% mine$phase); expect_true(all(c("planner", "agent turn") %in% mine$call_type))
    expect_equal(sum(mine$call_type == "agent turn"), 4)
    expect_false(any(mine$call_type == "invention ideas"))                      # other work stays out
    expect_true("invention" %in% d$context_type)
    meter <- usage_to_df(rv$usage_log, cfg$pricing)
    expect_equal(nrow(meter), nrow(mine))                                       # the meter IS the debate's ledger rows
    expect_equal(sum(meter$cost), sum(mine$cost_usd), tolerance = 1e-9)
    expect_true(all(meter$cached_prompt_tokens[meter$call_type == "agent turn"] == 600))
    expect_true(sum(meter$cost[meter$phase == "preparation"]) > 0)
    ui <- paste(as.character(output$cost_summary$html), collapse = "")
    expect_match(ui, "incl. preparation"); expect_match(ui, "cached")
  })
})

test_that("Settings shows the ledger: totals and one line per debate or run (testServer)", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  P <- CFG$pricing
  usage_write(rbind(
    usage_row(P, "deepseek", "deepseek-chat", list(prompt_tokens = 2000, completion_tokens = 300),
              ctx = list(context_type = "debate", context_id = "debate-x", context_label = "Should cities ban cars?")),
    usage_row(P, "deepseek", "deepseek-chat", NULL, ctx = list(context_type = "debate", context_id = "debate-x")),
    usage_row(P, "glm", "glm-5.4", list(prompt_tokens = 900, completion_tokens = 90),
              ctx = list(context_type = "invention", context_id = "invention-y", context_label = "Physical product or device"))))
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(ledger_refresh = 1)
    tot <- paste(as.character(output$ledger_totals$html), collapse = "")
    expect_match(tot, "over 3 requests in all")
    expect_match(output$ledger_table, "Subject")                    # DT sends its rows separately; check the data it shows
    sm <- usage_summary(ledger_now())
    expect_equal(sort(sm$context_type), c("debate", "invention"))
    expect_equal(sm$context_label[sm$context_type == "debate"], "Should cities ban cars?")
    expect_equal(sm$unreported[sm$context_type == "debate"], 1)
  })
})

# ---- review pass 1 (2026-12-23) -----------------------------------------------------------------------
test_that("several calls made before the first is logged: each log claims only its own row (no duplicates)", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  e <- load_app_env()
  rec <- fake_network(e, list(reply('{"a":1}', pt = 500, ct = 50), reply('{"b":2}', pt = 900, ct = 70)), env = globalenv())
  shiny::testServer(e$server, {
    m <- list(list(role = "user", content = "x"))
    r1 <- e$llm_chat(cfg, "deepseek", m, "k", model = "deepseek-chat", use_cache = FALSE)
    r2 <- e$llm_chat(cfg, "deepseek", m, "k", model = "deepseek-chat", use_cache = FALSE)
    log_usage("claim extraction", r1$provider, r1$model, r1$usage, r1$cached, round = 1)
    log_usage("claim challenges", r2$provider, r2$model, r2$usage, r2$cached, round = 1)
    log_usage("claim challenges", r2$provider, r2$model, r2$usage, r2$cached, round = 1)   # logged twice: no new row
    d <- usage_read()
    expect_equal(rec$n, 2); expect_equal(nrow(d), 2)
    expect_equal(d$call_type, c("claim extraction", "claim challenges"))
    expect_equal(d$prompt_tokens, c(500, 900))
  })
})

test_that("a call that never reached the provider (missing key) leaves no ledger row", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  e <- load_app_env()
  rec <- fake_network(e, list(reply("x")), env = globalenv())
  shiny::testServer(e$server, {
    r <- e$llm_chat(cfg, "deepseek", list(list(role = "user", content = "x")), "", model = "deepseek-chat", use_cache = FALSE)
    expect_false(r$ok); expect_match(r$error, "Missing API key")
    log_usage("agent turn", r$provider, r$model, r$usage, r$cached)
    session$elapse(6000)
    expect_equal(rec$n, 0); expect_equal(nrow(usage_read()), 0)
  })
})

test_that("a refusal is a billed request: its usage is kept", {
  raw <- list(choices = list(list(message = list(content = NULL, refusal = "I can't help with that."), finish_reason = "stop")),
              usage = list(prompt_tokens = 300, completion_tokens = 12))
  e <- load_app_env()
  assign("safe_api_post", function(...) list(ok = TRUE, raw = raw), envir = e)
  res <- e$.handler_openai_chat(provider_by_id(CFG, "deepseek"), list(list(role = "user", content = "x")), "k",
                                "deepseek-chat", 100, 0.2, NULL)
  expect_false(res$ok); expect_match(res$error, "refused")
  expect_equal(res$usage$prompt_tokens, 300); expect_equal(res$usage$completion_tokens, 12)
})

test_that("a job that fails or is cancelled still brings its billed calls into the debate's meter (review pass 3)", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  e <- load_app_env()
  shiny::testServer(e$server, {
    for (st in c("failed", "cancelled")) {
      jid <- paste0("job-", st)
      ctx <- list(context_type = "debate", context_id = rv$debate_id %||% "debate-x", context_label = "t", phase = "after run",
                  job_id = jid, process = "job")
      if (is.null(rv$debate_id)) rv$debate_id <- "debate-x"
      with_usage_context(ctx, { usage_note("claim adjudication"); usage_capture(cfg$pricing, "deepseek", "deepseek-chat",
                                                                                list(prompt_tokens = 800, completion_tokens = 60)) })
      before <- length(rv$usage_log)
      job <- list(id = jid, started = Sys.time() - 5, usage_ctx = ctx, label = "Claim adjudication (judge)", dir = tempfile("job"))
      job_finish("cae", job, list(state = st, error = "boom", elapsed = 1))
      expect_equal(length(rv$usage_log) - before, 1, info = st)
      expect_equal(rv$usage_log[[length(rv$usage_log)]]$prompt_tokens, 800, info = st)
    }
    expect_equal(nrow(usage_read()), 2)                       # read back, not written twice
  })
})
