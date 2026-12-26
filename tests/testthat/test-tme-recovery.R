# Token Management Engine, step 2: what is done when a reply is cut off or
# fails -- status, continuation with the overlap removed, a lower effort,
# bounded retries, and JSON split by fields (R/tme_recovery.R;
# docs/TME_Phase2_Specification.md sections 6 and 9). No network: every
# request is answered by a scripted stub.

# OpenAI-style reply; Claude- and Gemini-style below where needed.
oa <- function(text, finish = "stop", pt = 900, ct = 400, reasoning = NULL)
  list(ok = TRUE, raw = list(choices = list(list(message = list(content = text), finish_reason = finish)),
                             usage = c(list(prompt_tokens = pt, completion_tokens = ct),
                                       if (!is.null(reasoning)) list(completion_tokens_details = list(reasoning_tokens = reasoning)))))
script_net <- function(replies, env = parent.frame()) {
  rec <- new.env(); rec$n <- 0L; rec$bodies <- list(); rec$urls <- character(0)
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(url, headers, body, ...) {
    rec$n <- rec$n + 1L; rec$bodies[[rec$n]] <- body; rec$urls <- c(rec$urls, url)
    if (is.function(replies)) replies(body, rec$n) else replies[[min(rec$n, length(replies))]]
  }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()), envir = env)
  rec
}
budget_of <- function(b) as.integer(b$max_tokens %||% b$max_completion_tokens %||% b$generationConfig$maxOutputTokens %||% NA)
MSG <- list(list(role = "user", content = "Write the analysis."))
LONG1 <- paste0("1. The first point is that supply is constrained by permits and by the slow pace of approvals. ",
                "2. The second point is that demand keeps rising with incomes, migration and smaller households, ",
                "so prices climb even when interest rates are high. 3. The third point is that")
LONG2 <- " so prices climb even when interest rates are high. 3. The third point is that rents follow prices with a lag. Confidence: 70%"

test_that("each provider's finish signal maps to one normalised status", {
  st <- function(...) as.character(tme_status(list(...)))
  expect_equal(st(ok = TRUE, text = "Done.", finish_raw = "stop"), "complete")
  expect_equal(st(ok = TRUE, text = "Done.", finish_raw = "end_turn"), "complete")
  expect_equal(st(ok = TRUE, text = strrep("word ", 60), finish_raw = "length"), "truncated_visible")
  expect_equal(st(ok = TRUE, text = strrep("word ", 60), finish_raw = "MAX_TOKENS"), "truncated_visible")
  expect_equal(st(ok = FALSE, text = NULL, finish_raw = "length"), "reasoning_exhausted")
  short <- tme_status(list(ok = TRUE, text = "The answer is", finish_raw = "max_tokens"))
  expect_equal(as.character(short), "reasoning_exhausted"); expect_true(isTRUE(attr(short, "inferred")))
  # reasoning counts reported: a short cut-off that did NOT go on thinking is just cut off
  expect_equal(st(ok = TRUE, text = "The answer is", finish_raw = "length",
                  usage = list(completion_tokens = 100, reasoning_tokens = 10)), "truncated_visible")
  expect_equal(st(ok = TRUE, text = "The answer is", finish_raw = "length",
                  usage = list(completion_tokens = 100, reasoning_tokens = 95)), "reasoning_exhausted")
  expect_equal(st(ok = TRUE, text = "x", finish_raw = "content_filter"), "filtered")
  expect_equal(st(ok = FALSE, finish_raw = "SAFETY"), "filtered")
  expect_equal(st(ok = TRUE, text = "No.", finish_raw = "refusal"), "refused")
  expect_equal(st(ok = FALSE, error = "Model refused: no"), "refused")
  expect_equal(st(ok = TRUE, text = "x", finish_raw = "pause_turn"), "paused")
  expect_equal(st(ok = TRUE, text = "x", finish_raw = "model_context_window_exceeded"), "context_exceeded")
  expect_equal(st(ok = FALSE, error = "Network/timeout error: Timeout was reached"), "failed_before_output")
  expect_equal(tme_error_class("Network/timeout error: Timeout was reached"), "timeout")
  expect_equal(tme_error_class("Invalid/unparseable JSON response from provider."), "malformed")
  expect_equal(tme_error_class("API error (401): bad key"), "other")
  expect_true(all(c("complete", "truncated_visible", "reasoning_exhausted") %in% TME_STATUSES))
})

test_that("a continuation is stitched on with the repeated part removed; a restart is caught", {
  d <- tme_dedupe(LONG1, LONG2)
  expect_equal(d$text, paste0(LONG1, " rents follow prices with a lag. Confidence: 70%"))
  expect_gt(d$overlap, 30); expect_false(d$restarted); expect_true(is.na(d$numbering))   # numbers inline, not items
  # Mistral returns the prefix too: dropped
  d2 <- tme_dedupe("Alpha beta gamma.", "Alpha beta gamma. Delta.")
  expect_equal(d2$text, "Alpha beta gamma. Delta.")
  # whitespace and case differences do not hide the overlap
  d3 <- tme_dedupe(LONG1, toupper(gsub(" ", "  ", LONG2)))
  expect_match(d3$text, "RENTS +FOLLOW +PRICES"); expect_equal(lengths(regmatches(d3$text, gregexpr("third point", d3$text, ignore.case = TRUE))), 1)
  # no overlap: appended as written
  expect_equal(tme_dedupe("The argument runs as fol", "lows: first...")$text, "The argument runs as follows: first...")
  # the model started again: the longer version is kept
  restart <- paste0(substr(LONG1, 1, 150), " and much more besides, ending properly.", strrep(" More text.", 20))
  d4 <- tme_dedupe(LONG1, restart)
  expect_true(d4$restarted); expect_equal(d4$text, restart)
  # the model restates items before going on (Sarvam, live 2026-12-26): resume after the text so far
  so_far <- paste0("1. Sea levels rise and push water inland.\n2. Storm surges drive the ocean ashore.\n",
                   "3. Heavy rain exceeds the drains.\n4. Land subsidence lowers the ground.\n",
                   "5. Loss of wetlands and mangroves removes critical")
  again <- paste0("2. protection against waves. Their loss exposes shores.\n3. Heavy rain exceeds the drains.\n",
                  "4. Land subsidence lowers the ground.\n5. Loss of wetlands and mangroves removes critical ",
                  "protection against waves and storms.\n6. Paving stops rain soaking in.")
  d5 <- tme_dedupe(so_far, again)
  expect_true(isTRUE(d5$repeated)); expect_false(d5$restarted)
  expect_equal(d5$text, paste0(so_far, " protection against waves and storms.\n6. Paving stops rain soaking in."))
  expect_equal(lengths(regmatches(d5$text, gregexpr("Heavy rain", d5$text))), 1)
  # a dropped leading space is put back after a full stop; a word cut in two is not split
  expect_equal(tme_dedupe("5. Rain floods streets.\n\n6.", "Development replaced wetlands.")$text,
               "5. Rain floods streets.\n\n6. Development replaced wetlands.")
  expect_equal(tme_dedupe("The value is 3.", "14 exactly")$text, "The value is 3.14 exactly")
  # a repeated last word is dropped (Sarvam, live: "is often" + "often caused"), a word fragment is not
  expect_equal(tme_dedupe("This sinking is often", "often caused by pumping.")$text, "This sinking is often caused by pumping.")
  expect_equal(tme_dedupe("Rising water often", " often floods roads.")$text, "Rising water often floods roads.")
  expect_equal(tme_dedupe("It was soft", "ware all along")$text, "It was software all along")
  expect_equal(tme_dedupe("The plan", " plans ahead")$text, "The plan plans ahead")
  expect_match(tme_recovery_note(list(kind = "continued", steps = 1L, complete = TRUE, repeated = TRUE)), "repeat was removed")
  # numbering that jumps is flagged for the completeness check
  expect_equal(tme_dedupe("1. One.\n2. Two cut", "\n7. Seven.")$numbering, "gap")
  expect_equal(tme_dedupe("1. One.\n2. Two cut", " short.\n3. Three.")$numbering, "ok")
  expect_equal(tme_dedupe("x", "")$text, "x")
})

test_that("the continuation request follows each model's method", {
  cap_ds <- tme_capability(CFG, "deepseek", "deepseek-flash")
  m <- tme_continuation_messages(MSG, "1. Cut off here", cap_ds)
  expect_equal(m$kind, "prefix_flag"); expect_equal(m$endpoint, "https://api.deepseek.com/beta/chat/completions")
  last <- m$messages[[length(m$messages)]]
  expect_equal(last$role, "assistant"); expect_true(isTRUE(last$prefix)); expect_equal(last$content, "1. Cut off here")
  m2 <- tme_continuation_messages(MSG, "x", tme_capability(CFG, "mistral", "mistral-large-4"))
  expect_equal(m2$kind, "prefix_flag"); expect_null(m2$endpoint)
  m3 <- tme_continuation_messages(MSG, "1. One.\n2. Two is", tme_capability(CFG, "openai", NULL))
  expect_equal(m3$kind, "message"); expect_length(m3$messages, 3)
  expect_equal(m3$messages[[2]]$role, "assistant"); expect_equal(m3$messages[[3]]$role, "user")
  expect_match(m3$messages[[3]]$content, "next numbered item after the one in progress is 3", fixed = TRUE)
  expect_match(m3$messages[[3]]$content, "Do not repeat", fixed = TRUE)
  m4 <- tme_continuation_messages(MSG, "Text   \n", kind = "prefill")
  expect_equal(m4$messages[[2]]$content, "Text")                     # Claude rejects trailing whitespace
  expect_true(tme_looks_json('  {"a": 1')); expect_true(tme_looks_json("```json\n{")); expect_false(tme_looks_json("Plain text"))
})

test_that("effort is lowered one accepted step, never to 'none'", {
  ds <- tme_capability(CFG, "deepseek", "deepseek-flash")
  expect_equal(tme_lower_level(ds, "high"), "low")
  expect_equal(tme_lower_level(ds, "max"), "high")
  expect_true(is.na(tme_lower_level(ds, "low")))                     # 'none' would switch thinking off
  expect_equal(tme_lower_level(ds, NA), "low")                        # nothing sent: from its default (high)
  expect_equal(tme_lower_level(tme_capability(CFG, "glm", "glm-5.4"), "max"), "high")
  expect_true(is.na(tme_lower_level(tme_capability(CFG, "mistral", "mistral-small-latest"), NA)))   # does not think
  expect_true(is.na(tme_lower_level(tme_capability(CFG, "sarvam", "sarvam-105b-conversations"), NA)))   # no control
  expect_true(is.na(tme_lower_level(NULL, "high")))
})

test_that("a turn cut off mid-text is continued, not resent; the ledger claims every request", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  rec <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length") else oa(LONG2, pt = 1200, ct = 60))
  r <- with_usage_context(list(context_type = "debate", context_id = "C1", job_id = "C1", process = "job"),
         llm_chat(CFG, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE))
  expect_true(r$ok); expect_equal(rec$n, 2L)
  expect_equal(r$text, paste0(LONG1, " rents follow prices with a lag. Confidence: 70%"))
  expect_equal(r$status, "complete"); expect_false(isTRUE(r$cut_off))
  expect_equal(r$recovery$kind, "continued"); expect_equal(r$recovery$steps, 1L); expect_true(r$recovery$complete)
  b2 <- rec$bodies[[2]]
  expect_equal(budget_of(b2), 2000L)                                  # same budget: only the rest is wanted
  expect_equal(b2$messages[[2]]$content, LONG1)                        # the text so far, as the assistant's
  expect_match(b2$messages[[3]]$content, "Continue EXACTLY where it stops", fixed = TRUE)
  expect_null(r$budget_raised)
  expect_equal(r$usage$prompt_tokens, 2100); expect_equal(r$usage$completion_tokens, 460)
  d <- usage_read(); d <- d[d$job_id == "C1", ]
  expect_equal(nrow(d), 2L)
  expect_equal(r$ledger_seq, attr(r$usage, "ledger_seq"))
  expect_equal(r$ledger_seq, max(d$seq %||% r$ledger_seq))
})

test_that("DeepSeek continues through its prefix endpoint, and falls back to asking in words on a 400", {
  rec <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length") else oa(LONG2))
  r <- llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-flash", max_tokens = 2000, use_cache = FALSE)
  expect_equal(rec$urls[2], "https://api.deepseek.com/beta/chat/completions")
  expect_true(isTRUE(rec$bodies[[2]]$messages[[2]]$prefix)); expect_equal(r$recovery$method, "prefix_flag")
  expect_equal(r$status, "complete")
  rec2 <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length")
                                       else if (n == 2) list(ok = FALSE, error = "API error (400): prefix not supported")
                                       else oa(LONG2))
  r2 <- llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-flash", max_tokens = 2000, use_cache = FALSE)
  expect_equal(rec2$n, 3L); expect_equal(r2$recovery$method, "message"); expect_equal(r2$status, "complete")
  expect_match(rec2$bodies[[3]]$messages[[3]]$content, "Continue EXACTLY", fixed = TRUE)
  expect_equal(rec2$urls[3], CFG$providers[[which(vapply(CFG$providers, `[[`, "", "id") == "deepseek")]]$endpoint)
})

test_that("continuation is bounded, and text already received is kept", {
  piece <- function(i) paste0(" part ", i, " ", paste0("w", i, "x", 1:40, collapse = " "))
  rec <- script_net(function(body, n) oa(if (n == 1) LONG1 else piece(n), finish = "length"))
  r <- llm_chat(CFG, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(rec$n, 3L)                                              # first + max_continuations (2)
  expect_equal(r$status, "truncated_visible"); expect_true(r$cut_off); expect_false(r$recovery$complete)
  expect_true(startsWith(r$text, LONG1)); expect_match(r$text, "part 3", fixed = TRUE)
  rec2 <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length") else list(ok = FALSE, error = "API error (503): down"))
  r2 <- llm_chat(CFG, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE)
  expect_true(r2$ok); expect_equal(r2$text, LONG1); expect_match(r2$recovery$stopped, "503")
  # the cost cap: a continuation that cost far more than the first request stops the next one
  rec3 <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length", pt = 100, ct = 100)
                                       else oa(piece(n), finish = "length", pt = 5000, ct = 2000))
  r3 <- llm_chat(CFG, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(rec3$n, 2L)
  tight <- CFG; tight$tme$modes[[tme_mode(CFG)]]$max_continuations <- 0     # the mode's limit wins over "recovery"
  rec4 <- script_net(function(body, n) oa(LONG1, finish = "length"))
  r4 <- llm_chat(tight, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(rec4$n, 1L); expect_equal(r4$text, LONG1)
})

test_that("a web-search reply's Sources list stays at the end of a continued reply", {
  s1 <- "\n\nSources:\n[1] A -- https://a.example\n[2] https://b.example"
  expect_equal(tme_split_sources(paste0("Body", s1))$text, "Body")
  expect_equal(tme_split_sources(paste0("Body", s1))$sources, s1)
  expect_equal(tme_split_sources("No list")$sources, "")
  rec <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length") else oa(LONG2))
  orig <- get(".format_citations", envir = globalenv())
  assign(".format_citations", function(raw) "\n\nSources:\n[1] https://a.example", envir = globalenv())
  withr::defer(assign(".format_citations", orig, envir = globalenv()))
  r <- llm_chat(CFG, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(r$text, paste0(LONG1, " rents follow prices with a lag. Confidence: 70%", "\n\nSources:\n[1] https://a.example"))
  expect_false(grepl("Sources", rec$bodies[[2]]$messages[[2]]$content))   # the list is not continued
})

test_that("JSON is never stitched: a cut-off JSON reply is sent again with a larger budget", {
  js <- paste0('{"experts": [', strrep('{"role": "Analyst", "why": "covers the economics"}, ', 6), '{"role": "')
  rec <- script_net(function(body, n) if (n == 1) oa(js, finish = "length") else oa('{"experts": [{"role": "A"}]}'))
  r <- llm_chat(CFG, "mistral", MSG, "k", model = "mistral-small-latest", max_tokens = 2000, use_cache = FALSE)
  expect_equal(rec$n, 2L); expect_length(rec$bodies[[2]]$messages, 1)   # the same request, not a continuation
  expect_gt(budget_of(rec$bodies[[2]]), 2000L)
  expect_equal(r$recovery$kind, "reduced"); expect_equal(unname(r$budget_raised[1]), 2000)
  expect_equal(r$text, '{"experts": [{"role": "A"}]}')
  # a plain-text caller can say the reply is JSON
  rec2 <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length") else oa("whole"))
  r2 <- llm_chat(CFG, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE, json = TRUE)
  expect_equal(r2$recovery$kind, "reduced"); expect_equal(r2$text, "whole")
})

test_that("a reply that spent its budget thinking is sent again at a lower effort, never unchanged", {
  rec <- script_net(function(body, n) if (n == 1) oa("", finish = "length", ct = 2000, reasoning = 2000) else oa("Turn. Confidence: 60%"))
  r <- llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-flash", max_tokens = 2000, reasoning_effort = "high", use_cache = FALSE)
  expect_true(r$ok); expect_equal(rec$n, 2L)
  expect_equal(rec$bodies[[1]]$reasoning_effort, "high"); expect_equal(rec$bodies[[2]]$reasoning_effort, "low")
  expect_gt(budget_of(rec$bodies[[2]]), 2000L)
  expect_equal(r$recovery$kind, "reduced"); expect_equal(r$recovery$effort_from, "high"); expect_equal(r$recovery$effort_to, "low")
  expect_equal(r$effort_sent, "low")
  # nothing lower and nothing larger: no second request
  rec2 <- script_net(list(oa("", finish = "length", reasoning = 8192)))
  r2 <- llm_chat(CFG, "mistral", MSG, "k", model = "mistral-large-latest", max_tokens = 8192, use_cache = FALSE)
  expect_false(r2$ok); expect_equal(rec2$n, 1L); expect_equal(r2$recovery$kind, "none")
})

test_that("timeouts: a thinking model is never resent as-is; others once; local servers not at all", {
  to <- list(ok = FALSE, error = "Network/timeout error: Timeout was reached")
  rec <- script_net(function(body, n) if (n == 1) to else oa("ok"))
  r <- llm_chat(CFG, "deepseek", MSG, "k", model = "deepseek-flash", max_tokens = 500, reasoning_effort = "high", use_cache = FALSE)
  expect_equal(rec$n, 2L); expect_equal(rec$bodies[[2]]$reasoning_effort, "low"); expect_true(r$ok)
  expect_equal(r$recovery$cause, "timeout")
  rec2 <- script_net(list(to))                                         # grok-4.7 already at its lowest level
  llm_chat(CFG, "grok", MSG, "k", model = "grok-4.7", max_tokens = 10, use_cache = FALSE)
  expect_equal(rec2$n, 1L)
  rec3 <- script_net(function(body, n) if (n == 1) to else oa("ok"))
  r3 <- llm_chat(CFG, "mistral", MSG, "k", model = "mistral-small-latest", max_tokens = 10, use_cache = FALSE)
  expect_equal(rec3$n, 2L); expect_equal(r3$recovery$kind, "retried")
  rec4 <- script_net(list(to))
  llm_chat(CFG, "local", MSG, NULL, max_tokens = 10, use_cache = FALSE)   # Ollama
  expect_equal(rec4$n, 1L)
  rec5 <- script_net(function(body, n) if (n == 1) list(ok = FALSE, error = "Invalid/unparseable JSON response from provider.") else oa("ok"))
  r5 <- llm_chat(CFG, "openai", MSG, "k", max_tokens = 10, use_cache = FALSE)
  expect_equal(rec5$n, 2L); expect_equal(r5$recovery$cause, "malformed")
  rec6 <- script_net(list(list(ok = FALSE, error = "API error (401): bad key")))
  llm_chat(CFG, "openai", MSG, "k", max_tokens = 10, use_cache = FALSE)
  expect_equal(rec6$n, 1L)                                             # not a recoverable failure
})

test_that("a JSON reply still cut off is split by its fields and merged", {
  cut_js <- '{"consensus": "a long'
  rec <- script_net(function(body, n) {
    last <- body$messages[[length(body$messages)]]$content
    if (!grepl("this is part", last, fixed = TRUE)) return(oa(cut_js, finish = "length"))
    if (grepl("this is part 1", last, fixed = TRUE)) return(oa('{"consensus": "C", "minority_report": "M", "open_questions": ["Q"]}'))
    oa('{"recommendations": ["R"], "final_output": "F"}')
  })
  parts <- c("consensus", "minority_report", "recommendations", "final_output")
  r <- llm_json(CFG, "mistral", MSG, "k", max_tokens = 2000, model = "mistral-small-latest", parts = parts)
  expect_equal(r$recovery$kind, "decomposed"); expect_equal(r$recovery$parts, 2L); expect_true(r$recovery$complete)
  expect_equal(r$parsed$consensus, "C"); expect_equal(r$parsed$final_output, "F")
  expect_equal(names(r$parsed), parts)
  expect_equal(rec$n, 4L)                                              # first, reduced, then two parts
  p1 <- rec$bodies[[3]]$messages[[1]]$content
  expect_match(p1, "Write the analysis.", fixed = TRUE)                  # the whole request is repeated
  expect_match(p1, 'Leave out "recommendations", "final_output"', fixed = TRUE)
  expect_length(r$failovers, 0); expect_equal(r$provider, "mistral")
  # a part that fails is reported missing; the rest is kept
  rec2 <- script_net(function(body, n) {
    last <- body$messages[[length(body$messages)]]$content
    if (grepl("this is part 1", last, fixed = TRUE)) return(oa('{"consensus": "C", "minority_report": "M", "open_questions": []}'))
    oa(cut_js, finish = "length")
  })
  r2 <- llm_json(CFG, "mistral", MSG, "k", max_tokens = 2000, model = "mistral-small-latest", parts = parts)
  expect_equal(r2$parsed$consensus, "C"); expect_setequal(r2$recovery$missing, c("recommendations", "final_output"))
  expect_null(r2$parsed$open_questions)                                # a field outside the part's group is ignored
  expect_false(r2$recovery$complete)
  # without parts: the old JSON retry, as before
  rec3 <- script_net(function(body, n) if (n <= 2) oa(cut_js, finish = "length") else oa('{"consensus": "C"}'))
  r3 <- llm_json(CFG, "mistral", MSG, "k", max_tokens = 2000, model = "mistral-small-latest")
  expect_equal(r3$parsed$consensus, "C"); expect_false(identical(r3$recovery$kind, "decomposed")); expect_equal(rec3$n, 3L)
})

test_that("the consensus names its fields, read from its own JSON template", {
  tpl <- paste0('{"consensus": string, "open_questions": [string], ',
                '"decision_matrix": [{"option": string, "pros": string}], "final_output": string, ',
                '"criteria_assessment": [{"n": integer, "verdict": string}]}')
  expect_equal(tme_schema_fields(tpl), c("consensus", "open_questions", "decision_matrix", "final_output", "criteria_assessment"))
  expect_equal(tme_schema_fields(""), character(0))
  g <- tme_part_groups(c("a", "b", "c", "d", "e", "f", "g"))
  expect_length(g, 3); expect_equal(unname(unlist(g)), c("a", "b", "c", "d", "e", "f", "g"))
  expect_length(tme_part_groups(c("a", "b", "c")), 2); expect_length(tme_part_groups("a"), 1)
  src <- paste(readLines(file.path(APP, "R", "synthesis_engine.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "parts = if (exists(\"tme_schema_fields\", mode = \"function\")) setdiff(tme_schema_fields(schema), \"need_originals\")", fixed = TRUE)
  expect_match(src, "recovery = r$recovery", fixed = TRUE)
})

test_that("usage is summed without turning 'not reported' into zero", {
  a <- structure(list(prompt_tokens = 10, completion_tokens = 5, reasoning_tokens = NA_real_), ledger_seq = 3)
  b <- structure(list(prompt_tokens = 20, completion_tokens = NA_real_, reasoning_tokens = NA_real_), ledger_seq = 7)
  s <- tme_usage_sum(list(a, b, NULL))
  expect_equal(s$prompt_tokens, 30); expect_equal(s$completion_tokens, 5); expect_true(is.na(s$reasoning_tokens))
  expect_equal(attr(s, "ledger_seq"), 7)
  expect_null(tme_usage_sum(list(NULL)))
})

test_that("the Run log says in plain words what was done", {
  n1 <- tme_recovery_note(list(kind = "continued", steps = 1L, complete = TRUE))
  expect_equal(as.character(n1), "the reply reached its length limit and was continued in 1 more request.")
  expect_equal(attr(n1, "level"), "INFO")
  n2 <- tme_recovery_note(list(kind = "reduced", effort_from = "high", effort_to = "low", budget_from = 2000, budget_to = 4096, complete = FALSE))
  expect_match(n2, "lower reasoning effort (low, was high) with a 4096-token budget (was 2000)", fixed = TRUE)
  expect_match(n2, "still incomplete"); expect_equal(attr(n2, "level"), "WARN")
  expect_match(tme_recovery_note(list(kind = "decomposed", parts = 2L, missing = "final_output", complete = FALSE)), "missing: final_output")
  expect_equal(as.character(tme_recovery_note(NULL)), "")
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "tme_recovery_note(turn$recovery)", fixed = TRUE)
  expect_match(src, "tme_recovery_note(res$recovery)", fixed = TRUE)
  dsrc <- paste(readLines(file.path(APP, "R", "debate_engine.R"), warn = FALSE), collapse = "\n")
  expect_match(dsrc, "recovery = res$recovery", fixed = TRUE)
})

test_that("an error inside recovery returns the first reply; switched off, the old rule applies", {
  orig <- get("tme_recover", envir = globalenv())
  assign("tme_recover", function(res, ctx) stop("boom"), envir = globalenv())
  withr::defer(assign("tme_recover", orig, envir = globalenv()))
  script_net(list(oa(LONG1, finish = "length")))
  r <- llm_chat(CFG, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE)
  expect_true(r$ok); expect_equal(r$text, LONG1); expect_equal(r$tme_error, "boom")
  assign("tme_recover", orig, envir = globalenv())
  off <- CFG; off$tme$enabled <- FALSE
  rec <- script_net(function(body, n) if (n == 1) oa(LONG1, finish = "length") else oa("Whole."))
  r2 <- llm_chat(off, "openai", MSG, "k", max_tokens = 2000, use_cache = FALSE)
  expect_equal(r2$text, "Whole."); expect_length(rec$bodies[[2]]$messages, 1); expect_length(r2$budget_raised, 2)
  expect_null(r2$recovery)
})

test_that("the recovery settings come from config/tme.json", {
  s <- tme_recovery_settings(CFG)
  expect_equal(s$max_attempts, 3); expect_equal(s$max_continuations, 2); expect_equal(s$recovery_cost_cap, 1.5)
  expect_equal(s$min_visible_chars, 200); expect_equal(s$decompose_max_parts, 3)
  expect_equal(tme_recovery_settings(list())$max_attempts, 3L)
  expect_equal(tme_capability(CFG, "deepseek", "deepseek-flash")$continuation_endpoint, "https://api.deepseek.com/beta/chat/completions")
})
