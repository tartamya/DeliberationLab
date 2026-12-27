# Token Management Engine, step 3: a debate's token budget, its spending,
# warnings, modes, the ledger's new columns and the Tokens tab (R/tme_budget.R,
# R/tme_dashboard.R; docs/TME_Phase2_Specification.md sections 8, 12, 14, 15).
# Warnings only: nothing here ever stops a call. No network.

AG <- list(list(name = "Economist", provider = "mistral", model = "mistral-small-latest"),
           list(name = "Skeptic", provider = "deepseek", model = "deepseek-flash"))
META <- list(provider = "mistral", model = "mistral-small-latest")
rec <- function(call_type, agent = "", provider = "mistral", model = "mistral-small-latest", pt = 1000, ct = 500, rt = NA,
                cost = 0.001, reply = "complete", rk = "", round = 1, id = "D1", phase = "run", status = "billed", lat = 2)
  list(call_type = call_type, agent = if (nzchar(agent)) agent else NA, round = round, provider = provider, model = model,
       prompt_tokens = pt, completion_tokens = ct, reasoning_tokens = rt, cost = cost, status = status, phase = phase,
       debate_id = id, reply_status = reply, recovery_kind = rk, latency_s = lat, purpose = "turn", effort_sent = "")

test_that("modes and their settings come from config/tme.json", {
  expect_equal(tme_mode(CFG), "standard")
  expect_equal(tme_mode(list(tme = list(mode = "nonsense"))), "standard")
  expect_equal(tme_mode_settings(CFG, "economy")$budget_multiplier, 0.6)
  expect_equal(tme_mode_settings(CFG, "comprehensive")$reserve_share, 0.15)
  expect_equal(tme_alert_settings(CFG)$tokens, c(0.70, 0.85, 0.95))
  expect_match(tme_mode_line(CFG), "^Standard: .*moderator low, claim judge high, consensus medium.*continued at most 2 times")
  expect_equal(tme_budget_settings(CFG)$history_window, 12)
  eco <- CFG; eco$tme$mode <- "economy"
  expect_equal(tme_recovery_settings(eco)$max_continuations, 1)          # the mode's own limit
  com <- CFG; com$tme$mode <- "comprehensive"
  expect_equal(tme_recovery_settings(com)$max_continuations, 3)
  expect_equal(tme_purpose_level(com, "synthesis"), "high")              # the mode's effort table (step 1)
})

test_that("a turn's reply size: the ledger's median once it has 5 turns, else an assumed share of the limit", {
  a <- tme_turn_output(CFG, "mistral", "mistral-small-latest", 2000)
  expect_equal(a$source, "assumed")
  expect_equal(a$tokens, tme_estimate_call(CFG, "mistral", "mistral-small-latest", "turn", max_tokens = 2000)$expected_output)   # the estimator's turn (2026-12-27)
  expect_equal(a$tokens, 900)                                             # a turn's default; does not reason
  t <- tme_turn_output(CFG, "deepseek", "deepseek-flash", 2000)
  expect_equal(t$tokens, 2000)                                            # reasons: 900 + assumed reasoning, capped by the limit
  led <- data.frame(call_type = "agent turn", provider = "mistral", model = "mistral-small-latest",
                    completion_tokens = c(300, 400, 500, 600, 700), status = "billed", stringsAsFactors = FALSE)
  l <- tme_turn_output(CFG, "mistral", "mistral-small-latest", 2000, led)
  expect_equal(l$source, "ledger"); expect_equal(l$tokens, 500)
  expect_equal(tme_turn_output(CFG, "mistral", "mistral-small-latest", 2000, led[1:4, ])$source, "assumed")
  expect_equal(tme_turn_output(CFG, "mistral", "mistral-small-latest", 400, led)$tokens, 400)   # never above the limit
})

test_that("the debate plan: turns, moderation and consensus; the budget scales with the mode; a limit replaces it", {
  p <- tme_debate_plan(CFG, AG, 3, 2000, meta = META)
  expect_equal(p$stages$stage, c("Turns", "Moderation", "Consensus")); expect_true(all(p$stages$est_tokens > 0))
  expect_equal(p$n_agents, 2); expect_equal(p$rounds, 3)
  expect_equal(p$budget_tokens, p$est_tokens * 1.1)                       # standard: + 10% reserve, times 1
  expect_equal(sum(p$stages$allocated_tokens) + p$reserve_tokens, p$budget_tokens)
  expect_equal(sum(p$agents$allocated_tokens), p$stages$allocated_tokens[1])
  # a later turn is shown more earlier turns: the second agent's input is larger
  b <- tme_budget_settings(CFG)
  outs <- c(tme_turn_output(CFG, "mistral", "mistral-small-latest", 2000)$tokens, tme_turn_output(CFG, "deepseek", "deepseek-flash", 2000)$tokens)
  first_in <- sum(sapply(1:3, function(r) b$turn_base_input + min((r - 1) * 2, 12) * mean(outs)))
  expect_equal(p$agents$est_tokens[1], first_in + 3 * outs[1])
  expect_true(p$priced); expect_gt(p$budget_usd, 0); expect_equal(p$basis_tokens, "estimate")
  eco <- CFG; eco$tme$mode <- "economy"
  pe <- tme_debate_plan(eco, AG, 3, 2000, meta = META)
  expect_equal(pe$mode, "economy"); expect_equal(pe$budget_tokens, pe$est_tokens * 1.08 * 0.6)
  pl <- tme_debate_plan(CFG, AG, 3, 2000, meta = META, limits = list(tokens = 50000, usd = 0.02))
  expect_equal(pl$budget_tokens, 50000); expect_equal(pl$budget_usd, 0.02); expect_equal(pl$basis_tokens, "your limit")
  expect_equal(sum(pl$stages$allocated_tokens) + pl$reserve_tokens, 50000)
  un <- tme_debate_plan(CFG, list(list(name = "X", provider = "mistral", model = "no-such-model")), 1, 1000, meta = META)
  expect_false(un$priced)                                                  # money is not budgeted on a guessed price
  expect_equal(nrow(tme_debate_plan(CFG, list(), 2, 1000, meta = META)$agents), 0)
})

test_that("spending is measured per stage and agent; recovery requests belong to their call", {
  p <- tme_debate_plan(CFG, AG, 2, 2000, meta = META)
  recs <- list(rec("agent turn", "Economist"),
               rec("agent turn", "Skeptic", "deepseek", "deepseek-flash", reply = "truncated_visible", rt = 200),
               rec("agent turn", "Skeptic", "deepseek", "deepseek-flash", rk = "continuation", reply = "complete", rt = 100),
               rec("moderator"), rec("consensus", reply = "reasoning_exhausted"),
               rec("consensus", rk = "reduce", reply = "reasoning_exhausted"),
               rec("claim adjudication", status = "no_usage_reported", pt = NA, ct = NA, cost = NA))
  st <- tme_budget_status(p, recs)
  expect_equal(st$requests, 7); expect_equal(st$calls, 5)
  expect_equal(st$spent_tokens, 6 * 1500); expect_equal(st$unreported, 1)
  expect_equal(st$incomplete, 1)                                           # the consensus, still out of budget
  expect_equal(st$recovered, 2); expect_equal(st$recovered_ok, 1)
  expect_equal(as.integer(st$recovery_kinds[["continuation"]]), 1L)
  expect_equal(st$failures_in_row, 0)                                      # the last call was not recovered
  s <- st$by_stage
  expect_equal(s$spent_tokens[s$stage == "Turns"], 4500); expect_equal(s$calls[s$stage == "Turns"], 2)
  expect_true("Claims" %in% s$stage); expect_true(is.na(s$allocated_tokens[s$stage == "Claims"]))
  a <- st$by_agent
  expect_equal(a$turns[a$agent == "Skeptic"], 1); expect_equal(a$incomplete[a$agent == "Skeptic"], 0)
  expect_equal(a$reasoning_tokens[a$agent == "Skeptic"], 300); expect_equal(a$visible_tokens[a$agent == "Skeptic"], 700)
  expect_true(is.na(a$reasoning_tokens[a$agent == "Economist"]))          # not reported is not zero
  expect_equal(st$share_tokens, 9000 / p$budget_tokens)
  expect_equal(tme_stage_of(c("agent turn", "moderator", "consensus", "claim adjudication", "export")),
               c("Turns", "Moderation", "Consensus", "Claims", "Other"))
  # calls left incomplete after recovery, counted back from the latest
  st2 <- tme_budget_status(p, c(recs, list(rec("moderator", reply = "truncated_visible"), rec("moderator", rk = "continuation", reply = "truncated_visible"))))
  expect_equal(st2$failures_in_row, 1)                                     # the latest call; the claim call before it was not recovered
  st3 <- tme_budget_status(p, recs[5:6])
  expect_equal(st3$failures_in_row, 1)
})

test_that("warnings: each threshold once, the highest crossed; an agent over its allocation; failures in a row", {
  p <- tme_debate_plan(CFG, AG, 2, 2000, meta = META, limits = list(tokens = 10000, usd = 1))
  st <- tme_budget_status(p, list(rec("agent turn", "Economist", pt = 6000, ct = 2700)))   # 87% of 10,000
  a <- tme_alerts(p, st, CFG)
  ids <- vapply(a, `[[`, "", "id")
  expect_true("tokens_0.85" %in% ids); expect_false("tokens_0.7" %in% ids)              # only the highest crossed
  expect_match(a[[which(ids == "tokens_0.85")]]$text, "87% of its token budget (8,700 of 10,000 tokens; budget from your limit)", fixed = TRUE)
  expect_true("agent_Economist" %in% ids)                                                 # far past its share
  expect_length(tme_alerts(p, st, CFG, fired = ids), 0)                                   # shown once
  st_over <- tme_budget_status(p, list(rec("agent turn", "Economist", pt = 9000, ct = 3000)))
  ids2 <- vapply(tme_alerts(p, st_over, CFG, fired = ids), `[[`, "", "id")
  expect_true(all(c("tokens_0.95", "tokens_over") %in% ids2))
  expect_match(paste(vapply(tme_alerts(p, st_over, CFG), `[[`, "", "text"), collapse = " "), "warning only", fixed = TRUE)
  # money: only when every model is priced
  stm <- tme_budget_status(p, list(rec("agent turn", "Economist", pt = 10, ct = 10, cost = 0.9)))
  expect_true("money_0.8" %in% vapply(tme_alerts(p, stm, CFG), `[[`, "", "id"))
  pu <- p; pu$priced <- FALSE
  expect_true(is.na(tme_budget_status(pu, list(rec("agent turn", "Economist", cost = 0.9)))$share_usd))
  # two calls in a row incomplete after recovery
  bad <- list(rec("moderator", reply = "truncated_visible"), rec("moderator", rk = "continuation", reply = "truncated_visible"),
              rec("consensus", reply = "reasoning_exhausted"), rec("consensus", rk = "reduce", reply = "reasoning_exhausted"))
  stb <- tme_budget_status(p, bad)
  expect_equal(stb$failures_in_row, 2)
  expect_true(any(startsWith(vapply(tme_alerts(p, stb, CFG), `[[`, "", "id"), "recovery_")))
  # the estimate as the basis
  pe <- tme_debate_plan(CFG, AG, 2, 2000, meta = META)
  ste <- tme_budget_status(pe, list(rec("agent turn", "Economist", pt = pe$budget_tokens * 0.72, ct = 0)))
  expect_match(tme_alerts(pe, ste, CFG)[[1]]$text, "budget from the estimate for this debate", fixed = TRUE)
})

test_that("the Tokens tab's choices are saved in the preferences folder, never the project", {
  f <- tme_prefs_file()
  expect_false(startsWith(normalizePath(f, "/", mustWork = FALSE), normalizePath(APP, "/")))
  expect_true(is.na(tme_prefs_read(tempfile())$mode))
  g <- tempfile(fileext = ".json")
  expect_true(tme_prefs_write("economy", 200000, "", g))
  p <- tme_prefs_read(g)
  expect_equal(p$mode, "economy"); expect_equal(p$warn_tokens, 200000); expect_true(is.na(p$warn_usd))
  expect_true(tme_prefs_write("nonsense", NA, -3, g)); expect_equal(tme_prefs_read(g)$mode, "standard")
  writeLines("{ broken", g); expect_true(is.na(tme_prefs_read(g)$mode))
  expect_false(tme_prefs_write("economy", path = file.path(g, "no", "such", "dir.json")))
})

test_that("the ledger's new columns: purpose, effort, reply status, recovery kind, the grant", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger4"))
  long <- paste(rep("The supply of housing is constrained by permits and slow approvals in most cities.", 4), collapse = " ")
  rest <- " and rents follow prices with a lag."
  orig <- get("safe_api_post", envir = globalenv()); n <- 0L
  assign("safe_api_post", function(url, headers, body, ...) { n <<- n + 1L
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = if (n == 1) long else rest), finish_reason = if (n == 1) "length" else "stop")),
                               usage = list(prompt_tokens = 100, completion_tokens = 50, completion_tokens_details = list(reasoning_tokens = 10)))) },
    envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()))
  r <- with_usage_context(list(context_type = "debate", context_id = "L4", job_id = "L4", process = "job"),
         llm_chat(CFG, "deepseek", list(list(role = "user", content = "Go.")), "k", model = "deepseek-flash", max_tokens = 1500,
                  reasoning_effort = "high", use_cache = FALSE))
  d <- usage_read(); d <- d[d$job_id == "L4", ]
  expect_equal(nrow(d), 2L)
  expect_equal(d$purpose, c("turn", "turn")); expect_equal(d$effort_sent, c("high", "high"))
  expect_equal(d$reply_status, c("truncated_visible", "complete"))
  expect_equal(d$finish_raw, c("length", "stop")); expect_equal(d$recovery_kind, c("", "continuation"))
  expect_equal(d$grant_tokens, c(1500, 1500))
  expect_true(all(grepl("_v5[.]csv$", list.files(Sys.getenv("DELIB_USAGE_DIR")))))     # v5 since step 4's estimate columns
  # an older file (v3 columns) is still read; its new columns are empty
  old <- d[1, setdiff(LEDGER_COLS, c("purpose", "effort_sent", "reply_status", "finish_raw", "recovery_kind", "grant_tokens"))]
  old$job_id <- "OLD"
  utils::write.csv(old, file.path(Sys.getenv("DELIB_USAGE_DIR"), "ledger_2026-12-01_app_1_v3.csv"), row.names = FALSE, na = "")
  d2 <- usage_read(); o <- d2[d2$job_id == "OLD", ]
  expect_equal(nrow(o), 1L); expect_equal(o$reply_status, ""); expect_true(is.na(o$grant_tokens))
  # the debate meter's record carries them too
  x <- usage_row_to_record(d[2, ])
  expect_equal(x$recovery_kind, "continuation"); expect_equal(x$reply_status, "complete"); expect_equal(x$purpose, "turn")
})

test_that("a split and a JSON retry are marked as recovery in the ledger", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger4b"))
  orig <- get("safe_api_post", envir = globalenv()); n <- 0L
  assign("safe_api_post", function(url, headers, body, ...) { n <<- n + 1L
    txt <- if (n <= 2) '{"a": "cut' else '{"a": "A"}'
    list(ok = TRUE, raw = list(choices = list(list(message = list(content = txt), finish_reason = if (n <= 2) "length" else "stop")),
                               usage = list(prompt_tokens = 10, completion_tokens = 5))) }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()))
  with_usage_context(list(context_type = "debate", context_id = "J", job_id = "J", process = "job"),
    llm_json(CFG, "mistral", list(list(role = "user", content = "x")), "k", max_tokens = 500, model = "mistral-small-latest"))
  d <- usage_read(); d <- d[d$job_id == "J", ]
  expect_equal(d$recovery_kind, c("", "reduce", "json_retry")); expect_equal(d$purpose, rep("structured", 3))
})

test_that("the Tokens tab's tables say 'not reported' rather than zero, and flag models with no record", {
  p <- tme_debate_plan(CFG, AG, 2, 2000, meta = META)
  recs <- list(rec("agent turn", "Economist"), rec("agent turn", "Skeptic", "deepseek", "deepseek-flash", reply = "reasoning_exhausted", rt = 500),
               rec("agent turn", "Skeptic", "deepseek", "deepseek-flash", rk = "reduce", rt = 300))
  st <- tme_budget_status(p, recs)
  s <- tme_dash_summary(p, st)
  expect_equal(names(s), c("Mode", "Budget", "Spent", "Remaining", "Calls", "Recovery", "Complexity"))
  expect_match(s[["Mode"]], "Standard -- budget = estimate + 10% reserve, times 1", fixed = TRUE)
  expect_match(s[["Recovery"]], "1 call(s) recovered, 1 of them complete (reduce 1)", fixed = TRUE)
  expect_match(tme_dash_summary(NULL, NULL), "No debate has started yet")
  ag <- tme_dash_agents(p, st)
  expect_equal(ag$Reasoning[ag$Agent == "Economist"], "not reported"); expect_equal(ag$Reasoning[ag$Agent == "Skeptic"], "800")
  expect_match(ag$Allocated[1], " \\*$")                                    # assumed reply size
  expect_true(all(c("Stage", "Allocated", "Spent", "Share used", "Calls") %in% names(tme_dash_stages(p, st))))
  m <- tme_dash_models(c(recs, list(rec("other", provider = "openai", model = "gpt-made-up"))), CFG)
  ds <- m[m$Provider == "deepseek", ]
  expect_equal(ds$Calls, 1); expect_equal(ds$Requests, 2); expect_equal(ds$`Ran out of room`, "1 of 1")
  expect_match(ds$Capabilities, "^recorded"); expect_equal(m$Capabilities[m$Model == "gpt-made-up"], "no record: provider defaults")
  expect_equal(nrow(tme_dash_models(list(), CFG)), 0)
  al <- tme_dash_alerts(list(list(id = "a", text = "first", time = "10:00"), list(id = "b", text = "second", time = "10:05")))
  expect_equal(al$Alert, c("second", "first"))
  expect_equal(tme_fmt_tokens(c(1234.4, NA)), c("1,234", "not reported"))
})

test_that("Run Integrity: calls left incomplete, and models without a capability record", {
  ok <- .check_replies(list(rec("agent turn"), rec("agent turn", reply = "truncated_visible"), rec("agent turn", rk = "continuation")))
  expect_equal(ok$status, "ok"); expect_match(ok$detail, "all 2 calls ended complete (1 after recovery)", fixed = TRUE)
  bad <- .check_replies(list(rec("consensus", reply = "reasoning_exhausted"), rec("consensus", rk = "reduce", reply = "reasoning_exhausted")))
  expect_equal(bad$status, "warn"); expect_match(bad$detail, "1 of 1 calls ended incomplete")
  expect_null(.check_replies(list(list(call_type = "agent turn"))))         # records from before the engine
  cp <- .check_capabilities(list(rec("agent turn"), rec("x", provider = "openai", model = "gpt-made-up")), CFG)
  expect_equal(cp$status, "info"); expect_match(cp$detail, "openai / gpt-made-up", fixed = TRUE)
  expect_equal(.check_capabilities(list(rec("agent turn")), CFG)$status, "ok")
  ri <- run_integrity(list(), cfg = CFG, usage_log = list(rec("agent turn")))
  expect_true(any(vapply(ri$findings, `[[`, "", "name") == "Reply completeness"))
})

test_that("the Tokens tab: the mode is applied and remembered; the budget warns once and lists its warnings (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(tme_mode = "standard", tme_warn_tokens = NA, tme_warn_usd = NA, tme_scope = "debate")
    session$setInputs(tme_mode = "economy")
    # (testServer hands the test a copy of the server's variables: the session's
    # settings are read through an output, which runs in the server itself)
    expect_match(output$tme_mode_now, "^Economy: background work asks for low reasoning")
    expect_match(output$tme_mode_now, "continued at most once; the budget is 0.6 times", fixed = TRUE)
    expect_equal(tme_prefs_read()$mode, "economy")
    rv$debate_id <- "D1"
    rv$tme_plan_args <- list(agents = AG, rounds = 2, max_tokens = 2000, mode = "standard", meta = META, ledger = NULL)
    session$setInputs(tme_warn_tokens = 10000)                              # a limit: the plan is redone with it
    expect_equal(rv$tme_plan$budget_tokens, 10000); expect_equal(rv$tme_plan$mode, "standard")
    rv$usage_log <- list(rec("agent turn", "Economist", pt = 6000, ct = 2700), rec("planner", phase = "preparation", pt = 1e6))
    session$flushReact()
    expect_true("tokens_0.85" %in% rv$tme_fired)                            # preparation calls are not counted
    expect_false("tokens_over" %in% rv$tme_fired)
    n <- length(rv$tme_alerts)
    rv$usage_log <- c(rv$usage_log, list(rec("moderator", pt = 10, ct = 10)))
    session$flushReact()
    expect_equal(length(rv$tme_alerts), n)                                   # not shown again
    expect_true(any(grepl("^Tokens: This debate has used", vapply(rv$run_log, `[[`, "", "msg"))))
    expect_match(output$tme_summary, "10,000 tokens (your limit)", fixed = TRUE)
    expect_match(output$tme_alerts, "87% of its token budget", fixed = TRUE)
    expect_match(output$tme_models, "mistral-small-latest", fixed = TRUE)
  })
  write_ui <- tme_prefs_write("standard")                                   # leave the suite's prefs as found
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "rv$tme_plan <- tme_plan_now(rv$tme_plan_args)", fixed = TRUE)           # set when a debate starts
  expect_match(src, "tme_plan = rv$tme_plan, tme_alerts = rv$tme_alerts", fixed = TRUE)    # saved with the session
  expect_true("Tokens" %in% APP_TABS); expect_true("Tokens" %in% TABS_ADDED_LATER)
})
