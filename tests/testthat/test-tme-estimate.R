# Token Management Engine, step 4: the estimator learnt from the ledger and the
# complexity classifier (R/tme_estimate.R; docs/TME_Phase2_Specification.md
# section 7). Estimates never change what is sent. No network.

lrow <- function(purpose = "turn", provider = "mistral", model = "mistral-small-latest", pt = 1000, ct = 500, rt = NA,
                 chars = 4000, script = "latin", status = "billed", rk = "", call_type = "agent turn", est = NA)
  data.frame(purpose = purpose, provider = provider, model = model, prompt_tokens = pt, completion_tokens = ct,
             reasoning_tokens = rt, prompt_chars = chars, script = script, status = status, recovery_kind = rk,
             call_type = call_type, est_output_tokens = est, stringsAsFactors = FALSE)
ledger_of <- function(...) do.call(rbind, list(...))

test_that("settings come from config/tme.json over the defaults", {
  es <- tme_estimate_settings(CFG)
  expect_equal(es$tokens_per_char$devanagari, 0.6); expect_equal(es$min_output_rows, 10)
  expect_equal(es$output_defaults$synthesis, 3000); expect_equal(es$effort_factor$high, 2)
  cs <- tme_complexity_settings(CFG)
  expect_equal(sum(unlist(cs$weights)), 1); expect_equal(cs$percentile_shift[["very high"]], 0.75)
  expect_equal(tme_estimate_settings(list())$reserve_pct, 0.15)
})

test_that("the script of a text: Latin, Devanagari, other", {
  expect_equal(tme_script("Why do reservoirs lose water?"), "latin")
  expect_equal(tme_script("\u091c\u0932\u093e\u0936\u092f\u093e\u0924\u0940\u0932 \u092a\u093e\u0923\u0940 \u0915\u093e \u0915\u092e\u0940 \u0939\u094b\u0924\u0947?"), "devanagari")
  expect_equal(tme_script("\u041f\u043e\u0447\u0435\u043c\u0443 \u0432\u043e\u0434\u0430 \u0438\u0441\u043f\u0430\u0440\u044f\u0435\u0442\u0441\u044f"), "other")
  expect_equal(tme_script(c("Mostly English text with one word ", "\u092a\u093e\u0923\u0940")), "latin")
  expect_equal(tme_script(""), "latin"); expect_equal(tme_script("1234 ... !!"), "latin")
  expect_equal(tme_purpose_of(c("agent turn", "moderator", "consensus", "claim judge", "planner")),
               c("turn", "moderation", "synthesis", "adjudication", "structured"))
})

test_that("the ledger summary: tokens per character and reply sizes, from first billed requests only", {
  led <- ledger_of(lrow(ct = 400, rt = 100), lrow(ct = 600, rt = 200), lrow(ct = 800, rt = NA),
                   lrow(ct = 5000, rk = "continuation"),                 # a recovery request: not a reply size
                   lrow(ct = 9000, status = "failed_billed"),            # not billed normally
                   lrow(purpose = "", call_type = "moderator", ct = 1500, chars = 2000, pt = 1000, script = "devanagari"))
  s <- tme_ledger_stats(led)
  expect_equal(s$rows, 4)
  o <- s$output[s$output$purpose == "turn", ]
  expect_equal(o$n, 3); expect_equal(o$visible_p50, 400)                  # 300, 400, 800: reasoning taken off where reported
  expect_equal(o$reasoning_n, 2); expect_equal(o$reasoning_p50, 150)
  expect_true("moderation" %in% s$output$purpose)                        # an older row's purpose, from its call type
  r <- s$ratio
  expect_equal(r$tokens[r$script == "latin"] / r$chars[r$script == "latin"], 0.25)
  expect_equal(r$tokens[r$script == "devanagari"] / r$chars[r$script == "devanagari"], 0.5)
  expect_equal(tme_ledger_stats(NULL)$rows, 0); expect_equal(nrow(tme_ledger_stats(led[0, ])$output), 0)
})

test_that("tokens per character: the model's own, then the provider's, then the prior", {
  many <- do.call(rbind, replicate(30, lrow(pt = 1200, chars = 4000), simplify = FALSE))     # 0.3 per character
  s <- tme_ledger_stats(many)
  expect_equal(tme_token_ratio(CFG, "mistral", "mistral-small-latest", "latin", s), list(ratio = 0.3, source = "ledger (model)"))
  expect_equal(tme_token_ratio(CFG, "mistral", "mistral-large-4", "latin", s)$source, "ledger (provider)")
  expect_equal(tme_token_ratio(CFG, "deepseek", "deepseek-flash", "latin", s), list(ratio = 0.25, source = "prior"))
  expect_equal(tme_token_ratio(CFG, "mistral", "mistral-small-latest", "devanagari", s), list(ratio = 0.6, source = "assumed"))
  few <- tme_ledger_stats(many[1:29, ])
  expect_equal(tme_token_ratio(CFG, "mistral", "mistral-small-latest", "latin", few)$source, "prior")
})

test_that("one call's estimate: input from characters, replies from the ledger or a default, reasoning reported or assumed", {
  e0 <- tme_estimate_call(CFG, "mistral", "mistral-small-latest", "synthesis", chars = 8000, max_tokens = 6000)
  expect_equal(e0$input, 2000 + 8); expect_equal(e0$visible_p50, 3000); expect_equal(e0$output_source, "default")   # + one message's fixed tokens
  expect_equal(e0$reasoning, 0); expect_equal(e0$reasoning_source, "does not reason")
  expect_equal(e0$expected, 5008); expect_equal(e0$grant_target, 3000 + max(1800, 450))   # p90 - p50 above 15%
  et <- tme_estimate_call(CFG, "deepseek", "deepseek-flash", "turn", chars = 400, effort = "high", max_tokens = 4000)
  expect_equal(et$reasoning_source, "assumed"); expect_equal(et$reasoning, 900 * 2)        # visible x the effort's factor
  expect_equal(et$expected_output, 2700)
  eo <- tme_estimate_call(CFG, "deepseek", "deepseek-flash", "turn", chars = 400, effort = "high", max_tokens = 1000)
  expect_equal(eo$expected_output, 1000); expect_equal(eo$grant_target, 1000)              # never above the call's limit
  rows <- do.call(rbind, lapply(1:10, function(i) lrow(provider = "deepseek", model = "deepseek-flash", ct = 300 + 100 * i, rt = 100 + 10 * i)))
  s <- tme_ledger_stats(rows)
  el <- tme_estimate_call(CFG, "deepseek", "deepseek-flash", "turn", chars = 400, effort = "high", max_tokens = 4000, stats = s)
  expect_equal(el$output_source, "ledger (model)"); expect_equal(el$reasoning_source, "ledger (model)")
  vis <- (300 + 100 * (1:10)) - (100 + 10 * (1:10)); rs <- 100 + 10 * (1:10)
  expect_equal(el$visible, stats::median(vis)); expect_equal(el$reasoning, stats::median(rs))
  ehi <- tme_estimate_call(CFG, "deepseek", "deepseek-flash", "turn", chars = 400, effort = "high", max_tokens = 4000, stats = s, shift = 1)
  expect_equal(ehi$visible, unname(stats::quantile(vis, 0.9))); expect_gt(ehi$expected_output, el$expected_output)
  # a model that does not reason by default, sent no effort: nothing added
  expect_equal(tme_estimate_call(CFG, "mistral", "mistral-small-latest", "turn", 400)$reasoning, 0)
})

test_that("estimate accuracy: the typical error and its direction per purpose and model", {
  led <- ledger_of(lrow(ct = 100, est = 150), lrow(ct = 200, est = 300), lrow(ct = 400, est = 600),
                   lrow(ct = 100, est = 999, rk = "reduce"),              # recovery requests are not judged
                   lrow(provider = "deepseek", model = "deepseek-flash", ct = 1000, est = 900))
  a <- tme_estimate_accuracy(led)
  m <- a[a$provider == "mistral", ]
  expect_equal(m$n, 3); expect_equal(m$median_abs_pct_error, 50); expect_equal(m$median_pct_error, 50)
  expect_equal(a$median_pct_error[a$provider == "deepseek"], -10)
  expect_equal(nrow(tme_estimate_accuracy(lrow()[0, ])), 0)
  t <- tme_dash_accuracy(led)
  expect_equal(t$Direction[t$Model == "mistral / mistral-small-latest"], "high by 50%")
  expect_equal(t$Direction[t$Model == "deepseek / deepseek-flash"], "about right")
  expect_match(tme_dash_accuracy(NULL)$Note, "No estimates recorded yet")
})

test_that("complexity comes from structure, never from length", {
  simple <- tme_classify(list(topic = "Should the city plant more trees?", agents = 2, rounds = 1, purpose = "turn"), CFG)
  expect_equal(simple$level, "low"); expect_equal(simple$features[["sub_questions"]], 1)
  long <- tme_classify(list(topic = "Should the city plant more trees?", details = strrep("Background on the parks budget. ", 400),
                            agents = 2, rounds = 1, purpose = "turn"), CFG)
  expect_equal(long$level, "low"); expect_equal(long$score, simple$score)            # 12,000 more characters, same level
  hard <- tme_classify(list(topic = "Compare three water policies: metering versus pricing or rationing?",
                            details = "1. Who pays?\n2. What happens in drought?\n3. How fast?\n- equity\n- cost",
                            dimensions = 6, agents = 7, rounds = 4, evidence = 2, outputs = 3, criteria = 2, deliverable = TRUE,
                            purpose = "synthesis"), CFG)
  expect_true(hard$level %in% c("high", "very high")); expect_gt(hard$shift, simple$shift)
  expect_equal(hard$features[["comparison"]], 2)                                      # words of comparison count at most 2
  expect_equal(tme_classify(list(topic = "x", options = 4), CFG)$features[["comparison"]], 4)
  expect_equal(tme_classify(list(), CFG)$features[["purpose_depth"]], 2)
  expect_match(tme_complexity_line(hard), "^(high|very high) \\(score")
  expect_equal(tme_complexity_line(NULL), "not assessed")
})

test_that("every request's estimate is in the ledger beside what it took; recovery requests carry only their size", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger5"))
  long <- paste(rep("Housing supply is constrained by permits and slow approvals in most growing cities.", 4), collapse = " ")
  orig <- get("safe_api_post", envir = globalenv()); n <- 0L
  assign("safe_api_post", function(url, headers, body, ...) { n <<- n + 1L
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = if (n == 1) long else " and rents follow."), finish_reason = if (n == 1) "length" else "stop")),
                               usage = list(prompt_tokens = 120, completion_tokens = 60))) }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()))
  msg <- list(list(role = "system", content = "You are a planner."), list(role = "user", content = strrep("abcd ", 100)))
  with_usage_context(list(context_type = "debate", context_id = "E5", job_id = "E5", process = "job"),
    llm_chat(CFG, "mistral", msg, "k", model = "mistral-small-latest", max_tokens = 2000, use_cache = FALSE, purpose = "moderation"))
  d <- usage_read(); d <- d[d$job_id == "E5", ]
  expect_equal(nrow(d), 2L)
  expect_equal(d$prompt_chars[1], nchar("You are a planner.") + 500); expect_equal(d$script[1], "latin")
  expect_equal(d$est_input_tokens[1], ceiling(518 * 0.25) + 2 * 8);   # two messages' fixed tokens expect_equal(d$est_output_tokens[1], 1500)   # the moderation default
  expect_equal(d$recovery_kind[2], "continuation")
  expect_true(is.na(d$est_output_tokens[2])); expect_gt(d$prompt_chars[2], d$prompt_chars[1])           # its own, larger prompt
  expect_true(all(grepl("_v5[.]csv$", list.files(Sys.getenv("DELIB_USAGE_DIR")))))
  # the cached summary is read from this ledger, and re-read on demand
  s <- tme_stats_cached(CFG, force = TRUE)
  expect_equal(s$rows, 1); expect_equal(s$output$purpose, "moderation")
  expect_identical(tme_stats_cached(CFG)$built, s$built)                                                  # not re-read within its age
})

test_that("the debate budget uses the ledger's reply sizes and the task's complexity", {
  rows <- do.call(rbind, lapply(1:10, function(i) lrow(ct = 200 + 100 * i)))            # turns: 300 to 1,200
  mod <- do.call(rbind, lapply(1:6, function(i) lrow(purpose = "moderation", call_type = "moderator", ct = 700)))
  s <- tme_ledger_stats(rbind(rows, mod))
  ag <- list(list(name = "A", provider = "mistral", model = "mistral-small-latest"))
  p <- tme_debate_plan(CFG, ag, 2, 4000, meta = list(provider = "mistral", model = "mistral-small-latest"), stats = s)
  expect_equal(p$agents$source, "ledger"); expect_equal(p$agents$turn_output, stats::median(300 + 100 * (0:9)))
  b <- tme_budget_settings(CFG)
  expect_equal(p$stages$est_tokens[p$stages$stage == "Moderation"], 2 * (b$moderator_base_input + 1 * 750) + 2 * 700)   # the ledger's 700
  cx <- list(level = "high", shift = 0.5, score = 0.6, features = c(sub_questions = 0, dimensions = 0, agents = 0, rounds = 0,
                                                                    evidence = 0, comparison = 0, expected_output = 0, purpose_depth = 2))
  ph <- tme_debate_plan(CFG, ag, 2, 4000, meta = list(provider = "mistral", model = "mistral-small-latest"), stats = s, complexity = cx)
  expect_gt(ph$agents$turn_output, p$agents$turn_output); expect_identical(ph$complexity, cx)
  st <- tme_budget_status(ph, list())
  expect_match(tme_dash_summary(ph, st)[["Complexity"]], "^high \\(score 0.60\\)")
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "stats = tme_stats_cached(cfg), complexity = cx", fixed = TRUE)
  expect_match(src, 'tableOutput("tme_accuracy")', fixed = TRUE)
})

test_that("a fitted ratio already includes each message's fixed tokens; a prior gets them added", {
  many <- do.call(rbind, replicate(30, lrow(pt = 1200, chars = 4000), simplify = FALSE))
  s <- tme_ledger_stats(many)
  expect_equal(tme_estimate_call(CFG, "mistral", "mistral-small-latest", "turn", chars = 1000, stats = s, messages = 3)$input, 300)
  expect_equal(tme_estimate_call(CFG, "deepseek", "deepseek-flash", "turn", chars = 1000, stats = s, messages = 3)$input, 250 + 24)
})
