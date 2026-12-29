# Call timings (R/timings.R; timing captured in llm_chat, stored in the ledger).
# No network: safe_api_post is stubbed; the ledger is a temporary folder.

timed_row <- function(call_type, prov, secs, ok = TRUE, round = NA, phase = "run", start = Sys.time(), ct = 300,
                      ctx_id = "debate-t", ctx_type = "debate", attempts = 1, cached = FALSE) {
  usage_row(CFG$pricing, prov, "m", if (cached) NULL else list(prompt_tokens = 1000, completion_tokens = ct), ok = ok,
            app_cached = cached, ctx = list(context_type = ctx_type, context_id = ctx_id, context_label = "T", phase = phase),
            note = list(call_type = call_type, round = round), timing = list(started = start, latency = secs, attempts = attempts))
}

test_that("every request is timed in the ledger: start, wall time, HTTP attempts", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  e <- load_app_env()
  assign("safe_api_post", function(...) {
    e$.LLM_NET$attempts <- 2L; Sys.sleep(0.25)
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = "hi"), finish_reason = "stop")),
                               usage = list(prompt_tokens = 5, completion_tokens = 2))) }, envir = e)
  res <- e$llm_chat(CFG, "deepseek", list(list(role = "user", content = "x")), "k", model = "deepseek-chat")
  d <- usage_read()
  expect_equal(nrow(d), 1)
  expect_gte(d$latency_s, 0.25); expect_lt(d$latency_s, 10); expect_equal(d$attempts, 2)
  expect_match(d$started, "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}\\.\\d{3}$")
  expect_gte(res$latency_s, 0.25)
  expect_match(basename(list.files(usage_dir())), "_v5[.]csv$")          # a new header: a new file name (v4, v5: the Token Management Engine's columns)
})

test_that("ledger files written before timings read back with blank timings", {
  d <- tempfile("old"); dir.create(d)
  old_cols <- setdiff(LEDGER_COLS, c("started", "latency_s", "attempts"))
  row <- usage_row(CFG$pricing, "deepseek", "m", list(prompt_tokens = 10, completion_tokens = 2))
  utils::write.csv(row[, old_cols], file.path(d, "ledger_2026-12-22_app_1.csv"), row.names = FALSE)
  x <- usage_read(d)
  expect_equal(nrow(x), 1); expect_true(is.na(x$latency_s)); expect_equal(x$started, "")
  expect_equal(nrow(timing_frame(x, list(type = "today"))), 0)          # untimed rows are not plotted
})

test_that("timing_frame: one scope in call order, stages, failures kept, cache hits out, no phantom rows", {
  t0 <- as.POSIXct("2026-12-23 10:00:00")
  d <- .usage_types(rbind(
    timed_row("planner", "glm", 20, phase = "preparation", start = t0),
    timed_row("agent turn", "deepseek", 120, ok = FALSE, round = 1, start = t0 + 60, attempts = 4),
    timed_row("agent turn", "grok", 15, round = 1, start = t0 + 30),            # made before the failed one
    timed_row("agent turn", "grok", 0, round = 2, start = t0 + 200, cached = TRUE),
    timed_row("consensus", "glm", 50, phase = "after run", start = t0 + 300),
    timed_row("claim adjudication", "mistral", 9, phase = "after run", start = t0 + 400),
    timed_row("invention ideas", "glm", 30, start = t0 + 500, ctx_id = "invention-1", ctx_type = "invention")))
  f <- timing_frame(d, list(type = "context", context_type = "debate", context_id = "debate-t"))
  expect_equal(f$call, 1:5)
  expect_equal(f$provider, c("glm", "grok", "deepseek", "glm", "mistral"))
  expect_equal(f$stage, c("Planning", "Round 1", "Round 1", "Consensus", "Adjudication"))
  expect_equal(f$failed, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_equal(timing_frame(d, list(type = "latest"))$stage, "Ideas")            # the latest activity: the invention run
  expect_equal(nrow(timing_frame(d, list(type = "context", context_type = "debate", context_id = "none"))), 0)
  expect_equal(nrow(timing_frame(d[0, ], list(type = "latest"))), 0)
  expect_match(timing_headline(f), "^5 requests, 1 failed\\. Waiting on AI providers: 3\\.6 min of")
  expect_equal(timing_headline(f[0, ]), "No timed requests yet in this scope.")

  s <- timing_summary(f)
  expect_equal(s$Provider[1], "deepseek")                                           # the biggest wait first
  expect_equal(s$Retries[s$Provider == "deepseek"], 3L)
  expect_equal(s$Calls[s$Provider == "glm"], 2L)
  sl <- timing_slowest(f, 2)
  expect_equal(sl$Seconds, c(120, 50)); expect_equal(sl$Status[1], "FAILED, billed")
  expect_match(timing_hover(f)[3], "Call 3.*Round 1.*120\\.0 s.*FAILED, billed.*4 attempts")
  ctx <- timing_contexts(d)
  expect_equal(unname(ctx), c("invention|invention-1", "debate|debate-t"))
  expect_match(names(ctx)[2], "^Debate: T \\(12-23 10:06, 5 calls\\)$")
})

test_that("the chart: one trace per provider plus the failures, fixed styles; empty and split views build", {
  t0 <- Sys.time()
  f <- timing_frame(.usage_types(rbind(timed_row("agent turn", "glm", 20, round = 1, start = t0),
                                       timed_row("agent turn", "deepseek", 90, ok = FALSE, round = 1, start = t0 + 30),
                                       timed_row("agent turn", "deepseek", 12, round = 2, start = t0 + 130))),
                    list(type = "latest"))
  b <- plotly::plotly_build(timing_plot(f))$x$data
  expect_equal(vapply(b, function(t) t$name, ""), c("glm", "deepseek", "failed request"))
  expect_equal(b[[2]]$marker$color, TIMING_STYLE$deepseek$colour)
  expect_equal(b[[2]]$marker$symbol, "circle"); expect_equal(b[[3]]$marker$symbol, "x-thin-open")
  expect_equal(timing_style("nobody")$colour, "#8c8c8c")
  expect_silent(plotly::plotly_build(timing_plot(f[0, ])))
  expect_silent(plotly::plotly_build(timing_plot(f, y = "per1k", log = TRUE, by_provider = TRUE)))
})

test_that("the app: the Call timings tab, the debate's live chart and its scope", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  usage_write(timed_row("agent turn", "glm", 20, round = 1, ctx_id = "debate-live"))
  usage_write(timed_row("agent turn", "deepseek", 40, ok = FALSE, round = 1, ctx_id = "debate-live", start = Sys.time() + 1))
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(tm_scope = "__latest__", tm_y = "seconds", tm_log = FALSE, tm_split = FALSE)
    expect_match(output$tm_headline, "^2 requests, 1 failed")
    expect_match(output$tm_summary, "deepseek")
    expect_true(nchar(output$tm_plot) > 1000)
    rv$next_debate_id <- "debate-live"; session$flushReact()
    expect_equal(nrow(debate_timings()), 2)
    expect_match(output$debate_timing_line, "^2 requests")
    session$setInputs(tm_scope = "debate|debate-live"); expect_match(output$tm_headline, "^2 requests")
  })
})

test_that("a tab added after the prefs were saved is shown, then remembered like any other", {
  f <- tempfile(fileext = ".json")
  writeLines('{"visible_tabs": ["Planner", "Live Debate"], "saved_at": "2026-12-23 09:35:15"}', f)   # saved before Call timings
  expect_equal(read_ui_prefs(f)$visible_tabs, c("Problem", "Planner", "Live Debate", "Root Cause", "Hypotheses", "Options", "Tokens", "Call timings", "Billing"))   # all new since (in tab order)
  expect_true(write_ui_prefs(c("Planner", "Live Debate"), f))                                     # the user unticks it
  expect_equal(read_ui_prefs(f)$visible_tabs, c("Planner", "Live Debate"))                        # ... and it stays hidden
  expect_true("Call timings" %in% unlist(jsonlite::fromJSON(f)$known_tabs))
  # Saved after Call timings but before Root Cause (2026-12-23): only Root Cause is new.
  jsonlite::write_json(list(visible_tabs = "Planner", known_tabs = setdiff(OPTIONAL_TABS, "Root Cause")), f)
  expect_equal(read_ui_prefs(f)$visible_tabs, c("Planner", "Root Cause"))
})

test_that("the PDF: chart page and table page(s), for the normal, split, log and empty views", {
  t0 <- Sys.time()
  rows <- lapply(1:30, function(i) timed_row(if (i == 1) "planner" else "agent turn", c("glm", "deepseek", "grok", "sarvam")[i %% 4 + 1],
                                             5 + i, ok = i != 7, round = if (i == 1) NA else (i %/% 10) + 1,
                                             phase = if (i == 1) "preparation" else "run", start = t0 + 60 * i))
  f <- timing_frame(.usage_types(do.call(rbind, rows)), list(type = "latest"))
  for (v in list(list(), list(by_provider = TRUE, log = TRUE, y = "per1k"), list(empty = TRUE))) {
    file <- tempfile(fileext = ".pdf")
    d <- if (isTRUE(v$empty)) f[0, ] else f
    expect_silent(timing_pdf(d, file, subtitle = "Debate: T", y = v$y %||% "seconds", log = isTRUE(v$log),
                             by_provider = isTRUE(v$by_provider)))
    expect_identical(readBin(file, "raw", 4), charToRaw("%PDF"))
    if (requireNamespace("pdftools", quietly = TRUE)) {
      expect_equal(pdftools::pdf_info(file)$pages, 2L)                     # chart page + table page
      txt <- paste(pdftools::pdf_text(file), collapse = "\n")
      if (!isTRUE(v$empty)) { expect_match(txt, "Where the waiting went"); expect_match(txt, "Slowest requests")
                              expect_match(txt, "30 requests, 1 failed") }
    }
  }
})

test_that("the Download PDF button names the file after the process shown", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  usage_write(timed_row("agent turn", "glm", 20, round = 1, ctx_id = "debate-pdf"))
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(tm_scope = "__latest__", tm_y = "seconds", tm_log = FALSE, tm_split = FALSE)
    expect_equal(tm_scope_label(), "Debate: T")
    session$setInputs(tm_scope = "__today__"); expect_match(tm_scope_label(), "^Everything on ")
  })
})

# ---- Grok cost and timing fixes (2026-12-23) -----------------------------------------------------
test_that("xAI: reasoning reported outside completion is billed as output; xAI's own charge is the record", {
  raw <- list(usage = list(prompt_tokens = 1262L, completion_tokens = 16L, total_tokens = 1522L,
                           prompt_tokens_details = list(cached_tokens = 1152L),
                           completion_tokens_details = list(reasoning_tokens = 244L), cost_in_usd_ticks = 21256000L))
  u <- .usage_from(raw, "openai_chat")
  expect_equal(u$completion_tokens, 260); expect_equal(u$reasoning_tokens, 244); expect_equal(u$provider_cost_usd, 0.0021256)
  r <- usage_row(CFG$pricing, "grok", "grok-4.5", u)
  expect_equal(r$cost_usd, 0.0021256); expect_equal(r$cost_source, "provider")
  u$provider_cost_usd <- NULL
  r <- usage_row(CFG$pricing, "grok", "grok-4.5", u)                         # xAI's price list gives the same figure
  expect_equal(r$cost_usd, 0.0021256, tolerance = 1e-9); expect_equal(r$cost_source, "rates")
  # OpenAI / DeepSeek: reasoning is already inside completion (total = prompt + completion): unchanged
  oa <- .usage_from(list(usage = list(prompt_tokens = 100L, completion_tokens = 500L, total_tokens = 600L,
                                      completion_tokens_details = list(reasoning_tokens = 300L))), "openai_chat")
  expect_equal(oa$completion_tokens, 500); expect_null(oa$provider_cost_usd)
})

test_that("ledger rows written before the fix: Grok corrected at read time, others and new rows untouched", {
  d <- tempfile("legacy"); dir.create(d)
  mk <- function(prov, model, ct, rt, source = "") {
    r <- usage_row(CFG$pricing, prov, model, list(prompt_tokens = 1691, completion_tokens = ct, reasoning_tokens = rt))
    r$rate_input <- 3; r$rate_output <- 15; r$cost_usd <- (1691 * 3 + ct * 15) / 1e6; r$cost_source <- source; r }
  rows <- rbind(mk("grok", "grok-4.5", 736, 1001), mk("deepseek", "deepseek-chat", 500, NA), mk("grok", "grok-4.5", 260, 244, "provider"))
  utils::write.csv(rows[, LEDGER_COLS], file.path(d, "ledger_2026-12-23_app_1_v2.csv"), row.names = FALSE)
  old <- .USAGE$pricing; on.exit(.USAGE$pricing <- old, add = TRUE)
  .USAGE$pricing <- NULL; raw <- usage_read(d)
  .USAGE$pricing <- CFG$pricing; x <- usage_read(d)
  expect_equal(x$completion_tokens[1], 1737)                                  # 736 + 1,001 reasoning
  expect_equal(x$cost_usd[1], (1691 * 2 + 1737 * 6) / 1e6); expect_equal(x$cost_source[1], "recomputed")
  expect_equal(x$cost_usd[2:3], raw$cost_usd[2:3])                            # DeepSeek, and a row that already had a source
  expect_equal(usage_correct_legacy(x, CFG$pricing)$cost_usd, x$cost_usd)     # applying it twice changes nothing
})

test_that("timings: pauses are not active time; calls are named; reasoning shown; a long topic fits the PDF", {
  t0 <- as.POSIXct("2026-12-23 12:00:00")
  rows <- list(timed_row("planner", "mistral", 10, phase = "preparation", start = t0),
               timed_row("agent turn", "grok", 30, round = 1, start = t0 + 600),       # a 10-minute pause before the run
               timed_row("moderator", "mistral", 12, round = 1, start = t0 + 631))
  rows[[2]]$reasoning_tokens <- 1001
  f <- timing_frame(.usage_types(do.call(rbind, rows)), list(type = "latest"))
  expect_equal(timing_active(f)$active, 10 + 43); expect_equal(timing_active(f)$pauses, 1L)
  expect_match(timing_headline(f), "52 s of 53 s active \\(98%\\); 1 pause over 2 min left out")
  expect_equal(f$who, c("Planner", "Agent Turn", "Moderator"))              # no agent: the call type names it
  sl <- timing_slowest(f)
  expect_true(all(c("Agent / call", "Reasoning") %in% names(sl))); expect_equal(sl$`Agent / call`[sl$Stage == "Round 1" & sl$Seconds == 12], "Moderator")
  expect_match(timing_hover(f)[2], "1,001 reasoning")
  file <- tempfile(fileext = ".pdf")
  long <- paste("Debate:", paste(rep("How genuine is the new recommendation of a long topic", 6), collapse = " "))
  timing_pdf(f, file, subtitle = long, note = "written 23 Dec 2026 12:50")
  if (requireNamespace("pdftools", quietly = TRUE)) {
    p1 <- pdftools::pdf_text(file)[1]
    expect_match(p1, "written 23 Dec 2026 12:50"); expect_match(p1, "3 requests, 0 failed"); expect_match(p1, "\\.\\.\\.")
  }
})

test_that("the latest activity is this run of the app's: older calls stay in the Process list only", {
  t0 <- as.POSIXct("2026-12-24 05:55:00")
  d <- .usage_types(rbind(
    timed_row("root cause: analyst", "deepseek", 10, start = t0, ctx_id = "maintenance", ctx_type = "maintenance"),
    timed_row("consensus", "glm", 20, phase = "after run", start = t0 + 3600),
    timed_row("agent turn", "grok", 15, round = 1, start = t0 + 7200)))
  expect_equal(nrow(timing_frame(d, list(type = "latest", since = t0 + 8000))), 0)       # app opened after them all
  f <- timing_frame(d, list(type = "latest", since = t0 + 1800))
  expect_equal(f$provider, c("glm", "grok"))                                               # this run's calls of the debate
  expect_equal(timing_frame(d, list(type = "latest"))$provider, c("glm", "grok"))          # no `since`: as before
  expect_true("maintenance|maintenance" %in% timing_contexts(d))                           # still choosable
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'list(type = "latest", since = APP_STARTED)', fixed = TRUE)
  expect_match(src, "No AI requests since the app started", fixed = TRUE)
})
