# Token Management Engine, step 6: completeness checks with targeted
# completion, and checked compression of long transcripts for the consensus
# (R/tme_quality.R, R/tme_compress.R; docs/TME_Phase2_Specification.md
# sections 9.5, 10 and 13). No network.

oa_json <- function(txt, finish = "stop") list(ok = TRUE, raw = list(choices = list(list(message = list(content = txt), finish_reason = finish)),
                                                                     usage = list(prompt_tokens = 100, completion_tokens = 40)))
stub_net <- function(reply, env = parent.frame()) {
  rec <- new.env(); rec$bodies <- list()
  orig <- get("safe_api_post", envir = globalenv())
  assign("safe_api_post", function(url, headers, body, ...) { rec$bodies[[length(rec$bodies) + 1L]] <- body; reply(body, length(rec$bodies)) }, envir = globalenv())
  withr::defer(assign("safe_api_post", orig, envir = globalenv()), envir = env)
  rec
}

test_that("the completeness check: fields, sections, questions, numbering, length, a clean ending", {
  m <- tme_manifest("synthesis", fields = c("consensus", "recommendations", "final_output"))
  q <- tme_check(list(consensus = "Build in stages.", recommendations = list(), final_output = "N/A"), m)
  expect_false(q$complete); expect_equal(q$missing_fields, c("recommendations", "final_output"))
  expect_true(tme_check(list(consensus = "c", recommendations = list("r"), final_output = "f"), m)$complete)
  expect_equal(tme_check(list(consensus = "c", recommendations = list(list(a = "", b = "x")), final_output = "f"), m)$missing_fields, character(0))
  txt <- "## Recommendation\nAdopt metering in stages.\n## Risks\n1. Cost.\n2. Equity.\n4. Delay."
  q2 <- tme_check(txt, tme_manifest(sections = c("Recommendation", "Risks", "Timeline"), numbered = TRUE,
                                    questions = c("Who pays for metering?", "What about groundwater recharge?")))
  expect_equal(q2$missing_sections, "Timeline"); expect_equal(q2$unanswered, "What about groundwater recharge?")
  expect_true("numbering is not continuous" %in% q2$issues)
  expect_true(tme_ends_cleanly("It ends properly.")); expect_false(tme_ends_cleanly("It ends mid-wor"))
  expect_false(tme_ends_cleanly("A list (unfinished")); expect_false(tme_ends_cleanly("Code:\n```r\nx <- 1"))
  expect_true(tme_ends_cleanly("Confidence: 70%")); expect_true(tme_ends_cleanly("\u092a\u093e\u0923\u0940 \u0915\u092e\u0940 \u0939\u094b\u0924\u0947\u0964"))
  expect_match(tme_check("short", tme_manifest(min_chars = 100, must_end_cleanly = TRUE))$issues[1], "shorter than 100")
  expect_equal(tme_quality_note(list(complete = TRUE)), "")
  expect_match(tme_quality_note(q, "The consensus"), "^The consensus is incomplete: empty or missing: recommendations, final_output")
})

test_that("a JSON reply with empty required fields gets one call for those fields alone, merged in", {
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("q6"))
  rec <- stub_net(function(body, n) if (n == 1) oa_json('{"consensus": "Stage it.", "recommendations": [], "final_output": ""}')
                                    else oa_json('{"recommendations": ["Meter first"], "final_output": "Plan text", "consensus": "IGNORED"}'))
  m <- tme_manifest("synthesis", fields = c("consensus", "recommendations", "final_output"))
  r <- with_usage_context(list(context_type = "debate", context_id = "Q6", job_id = "Q6", process = "job"),
         llm_json(CFG, "mistral", list(list(role = "user", content = "Synthesise.")), "k", model = "mistral-small-latest", manifest = m))
  expect_equal(r$parsed$consensus, "Stage it.")                                        # nothing already given is replaced
  expect_equal(r$parsed$recommendations, list("Meter first")); expect_equal(r$parsed$final_output, "Plan text")
  expect_true(r$quality$complete); expect_equal(r$recovery$kind, "completion")
  expect_equal(r$recovery$filled, c("recommendations", "final_output"))
  b2 <- rec$bodies[[2]]$messages
  expect_equal(b2[[2]]$role, "assistant"); expect_match(b2[[3]]$content, '"recommendations", "final_output"', fixed = TRUE)
  expect_equal(r$usage$prompt_tokens, 200)
  d <- usage_read(); d <- d[d$job_id == "Q6", ]
  expect_equal(d$recovery_kind, c("", "completion"))
  expect_match(tme_recovery_note(r$recovery), "left out recommendations, final_output -- asked for those alone; filled: recommendations, final_output.")
  # nothing comes back: the reply is kept, marked incomplete
  stub_net(function(body, n) if (n == 1) oa_json('{"consensus": "Stage it.", "recommendations": [], "final_output": ""}') else oa_json("{}"))
  r2 <- llm_json(CFG, "mistral", list(list(role = "user", content = "Synthesise.")), "k", model = "mistral-small-latest", manifest = m)
  expect_false(r2$quality$complete); expect_equal(r2$parsed$consensus, "Stage it."); expect_length(r2$recovery$filled, 0)
  # a complete reply: no second call
  rec3 <- stub_net(function(body, n) oa_json('{"consensus": "c", "recommendations": ["r"], "final_output": "f"}'))
  r3 <- llm_json(CFG, "mistral", list(list(role = "user", content = "x")), "k", model = "mistral-small-latest", manifest = m)
  expect_length(rec3$bodies, 1); expect_true(r3$quality$complete); expect_null(r3$recovery)
})

test_that("the consensus asks for its essential fields, and says which turns are summaries", {
  rec <- stub_net(function(body, n) oa_json(if (n == 1) '{"consensus": "c", "minority_report": "m", "recommendations": [], "final_output": "f", "resolution_type": "resolved", "verdict": "yes"}'
                                            else '{"recommendations": ["r"]}'))
  r <- consensus_engine(CFG, "Water", "[Round 1] A:\nText\n", "mistral", "k", model = "mistral-small-latest", originals_note = "NOTE: turns T1 are summaries.\n")
  expect_true(r$ok); expect_equal(r$data$recommendations, list("r")); expect_true(r$quality$complete)
  p <- rec$bodies[[1]]$messages[[1]]$content
  expect_match(p, '"need_originals": [string]', fixed = TRUE); expect_match(p, "NOTE: turns T1 are summaries.", fixed = TRUE)
  stub_net(function(body, n) oa_json('{"consensus": "c", "minority_report": "m", "recommendations": ["r"], "final_output": "f", "resolution_type": "partly resolved", "verdict": "partial"}'))
  r2 <- consensus_engine(CFG, "Water", "x", "mistral", "k", model = "mistral-small-latest")
  expect_true(r2$quality$complete)
})

LONG_TURN <- paste0("Metering cut demand by 18% in Pune between 2019 and 2023 [1], see https://example.org/pune-study. ",
                    "This holds only if tariffs stay progressive; it may fail where supply is intermittent. CLM-000012 remains contested. ",
                    strrep("The wider point is that pricing alone does not fix leakage, which runs near forty per cent in older networks. ", 12))

test_that("what a summary must keep: numbers, years, citations, URLs, claim ids -- not list numbering", {
  f <- tme_turn_facts(paste0("1. First point.\n2. Demand fell 18% from 2019 to 2023 [1] (https://example.org/a.pdf). CLM-000012; 1,200 homes."))
  expect_setequal(f$numbers, c("18%", "2019", "2023", "1200")); expect_equal(f$citations, "[1]")
  expect_equal(f$urls, "https://example.org/a.pdf"); expect_equal(f$claim_ids, "CLM-000012")
})

test_that("the fidelity check: a faithful summary passes; a lossy, softened or long one does not", {
  good <- list(proposition = "Metering cut demand by 18% in Pune (2019-2023) [1], https://example.org/pune-study",
               arguments = list("Holds only if tariffs stay progressive; may fail where supply is intermittent", "Pricing does not fix leakage (near forty per cent)"),
               claim_ids = list("CLM-000012"), uncertainties = list("contested claim"), omitted = list())
  f <- tme_fidelity(LONG_TURN, good, CFG)
  expect_true(f$ok); expect_gt(f$saving, 0.3)
  lossy <- good; lossy$proposition <- "Metering cut demand in Pune [1], https://example.org/pune-study"
  fl <- tme_fidelity(LONG_TURN, lossy, CFG)
  expect_false(fl$ok); expect_setequal(fl$lost, c("18%", "2019", "2023"))
  covered <- lossy; covered$omitted <- list(list(what = "18% between 2019 and 2023", why = "detail"))
  expect_true(tme_fidelity(LONG_TURN, covered, CFG)$ok)                                  # listed as omitted, with a reason
  soft <- good; soft$arguments <- list("Holds where tariffs are progressive; fails where supply is intermittent", "Pricing does fix some leakage")
  fs <- tme_fidelity(LONG_TURN, soft, CFG)
  expect_false(fs$ok); expect_lt(fs$qualifier_rate, 0.8)
  long <- good; long$reasoning_summary <- LONG_TURN
  expect_match(paste(tme_fidelity(LONG_TURN, long, CFG)$problems, collapse = " "), "shorter")
  expect_match(tme_summary_text(good), "^Proposition: Metering cut demand by 18%")
})

test_that("summarising a turn: one retry naming what was lost; then the original is used", {
  good <- list(proposition = "Metering cut demand by 18% in Pune (2019-2023) [1], https://example.org/pune-study",
               arguments = list("Holds only if tariffs stay progressive; may fail where supply is intermittent", "Pricing does not fix leakage"),
               claim_ids = list("CLM-000012"), omitted = list())
  lossy <- good; lossy$proposition <- "Metering cut demand in Pune [1], https://example.org/pune-study"
  orig <- get("llm_json", envir = globalenv()); seen <- list()
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) { seen[[length(seen) + 1L]] <<- messages
    list(ok = TRUE, parsed = if (length(seen) == 1) lossy else good, provider = provider_id, model = "m", usage = list(prompt_tokens = 300, completion_tokens = 80)) },
    envir = globalenv())
  who <- list(provider = "mistral", key = "k", model = "mistral-small-latest")
  s <- tme_summarise_turn(CFG, list(round = 1, agent = "Economist", text = LONG_TURN), who)
  expect_true(s$ok); expect_length(s$usage, 2)
  expect_match(seen[[2]][[2]]$content, "lost these -- keep every one of them now: 18%; 2019; 2023", fixed = TRUE)
  expect_match(seen[[1]][[1]]$content, "WORD FOR WORD", fixed = TRUE); expect_match(seen[[1]][[1]]$content, "under [0-9]+ words")
  seen <- list()
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) { seen[[length(seen) + 1L]] <<- messages
    list(ok = TRUE, parsed = lossy, provider = provider_id, model = "m", usage = list()) }, envir = globalenv())
  s2 <- tme_summarise_turn(CFG, list(round = 1, agent = "Economist", text = LONG_TURN), who)
  expect_false(s2$ok); expect_null(s2$summary); expect_match(s2$problems[1], "lost: 18%")
})

test_that("when to compress, and the transcript the consensus reads", {
  turn <- function(r, a, txt = LONG_TURN) list(round = r, agent = a, text = txt)
  hist <- c(lapply(1:3, function(r) turn(r, "A")), lapply(1:3, function(r) turn(r, "B")), list(turn(1, "C", "[ERROR: down]"), turn(1, "D", "Short.")))
  expect_false(tme_compress_plan(CFG, hist)$needed)                                     # far below 60,000 tokens
  small <- CFG; small$tme$compression$synthesis_input_tokens <- 500
  p <- tme_compress_plan(small, hist)
  expect_true(p$needed); expect_equal(p$keep_from_round, 2)                              # standard: the last two rounds stay
  expect_equal(p$turns, c(1L, 4L))                                                        # round 1 only; errors and short turns stay
  eco <- small; eco$tme$mode <- "economy"; eco$tme$compression$economy_min_tokens <- 500
  expect_equal(tme_compress_plan(eco, hist)$turns, 1:6)                                   # economy: every round
  hist[[1]]$summary_ok <- TRUE; hist[[1]]$summary_text <- "Proposition: short"
  hist[[4]]$summary_ok <- FALSE
  t <- tme_consensus_transcript(hist)
  expect_match(t, "[T1 | Round 1] A (SUMMARY of the turn):\nProposition: short", fixed = TRUE)
  expect_match(t, paste0("[T4 | Round 1] B:\n", substr(LONG_TURN, 1, 30)), fixed = TRUE)   # a failed summary: the original
  expect_match(tme_consensus_transcript(hist, originals = "T1"), paste0("[T1 | Round 1] A:\n", substr(LONG_TURN, 1, 30)), fixed = TRUE)
  expect_match(tme_originals_note(hist, 3), "turns T1 are given as checked SUMMARIES", fixed = TRUE)
  expect_equal(tme_originals_note(list(turn(1, "A")), 3), "")
})

test_that("the app compresses a long transcript for the consensus and honours a request for originals (testServer)", {
  e <- load_app_env()
  e$CONFIG$tme$compression$synthesis_input_tokens <- 500
  rec <- new.env(); rec$prompts <- character(0); rec$n <- 0L; rec$sum <- 0L
  orig_lj <- get("llm_json", envir = e); orig_st <- get("tme_summarise_turn", envir = e)
  assign("tme_summarise_turn", function(cfg, turn, who) { rec$sum <- rec$sum + 1L
    list(summary = list(proposition = "p"), text = paste("Proposition: summary of", turn$agent), ok = TRUE, problems = character(0),
         usage = list(list(provider = "mistral", model = "m", usage = list(prompt_tokens = 10, completion_tokens = 5), cached = FALSE))) }, envir = e)
  assign("llm_json", function(cfg, provider_id, messages, ...) { rec$n <- rec$n + 1L; rec$prompts <- c(rec$prompts, messages[[1]]$content)
    list(ok = TRUE, provider = provider_id, usage = list(), quality = list(complete = TRUE),
         parsed = list(consensus = "c", minority_report = "m", recommendations = list("r"), final_output = "f",
                       need_originals = if (rec$n == 1) list("T1", "T9") else list())) }, envir = e)
  withr::defer({ assign("llm_json", orig_lj, envir = e); assign("tme_summarise_turn", orig_st, envir = e) })
  shiny::testServer(e$server, {
    session$setInputs(topic = "Water", problem_details = "", apply_rules_consensus = FALSE, critical_rules = "", use_cache = FALSE, meta_provider = "mistral")
    rv$history <- c(lapply(1:3, function(r) list(round = r, agent = "A", text = LONG_TURN)), lapply(1:3, function(r) list(round = r, agent = "B", text = LONG_TURN)))
    session$setInputs(run_consensus = 1)
    expect_equal(rec$sum, 2)                                                               # round 1's two turns
    expect_true(rv$history[[1]]$summary_ok)
    expect_match(rec$prompts[1], "(SUMMARY of the turn):\nProposition: summary of A", fixed = TRUE)
    expect_match(rec$prompts[1], "turns T1, T4 are given as checked SUMMARIES", fixed = TRUE)
    expect_equal(rec$n, 2)                                                                 # the verdict asked for T1 (T9 is no summary)
    expect_match(rec$prompts[2], paste0("[T1 | Round 1] A:\n", substr(LONG_TURN, 1, 30)), fixed = TRUE)
    expect_no_match(rec$prompts[2], "need_originals", fixed = TRUE)                        # no second request for originals
    expect_null(rv$consensus$need_originals)
    logs <- vapply(rv$run_log, `[[`, "", "msg")
    expect_true(any(grepl("^Compression: the transcript", logs))); expect_true(any(grepl("asked for T1 in full", logs, fixed = TRUE)))
    session$setInputs(run_consensus = 2)
    expect_equal(rec$sum, 2)                                                               # not summarised again
  })
})

test_that("the consensus always requires a resolution type and a verdict (both are always asked for)", {
  stub_net(function(body, n) oa_json('{"consensus": "c", "minority_report": "m", "recommendations": ["r"], "final_output": "f"}'))
  r <- consensus_engine(CFG, "Water", "x", "mistral", "k", model = "mistral-small-latest")
  expect_false(r$quality$complete); expect_equal(r$quality$missing_fields, c("resolution_type", "verdict"))
})

test_that("a summary that rephrases a condition is sent back with the exact clauses to keep", {
  f <- tme_fidelity(LONG_TURN, list(proposition = "Metering cut demand by 18% in Pune (2019-2023) [1], https://example.org/pune-study; CLM-000012",
                                    arguments = list("Needs progressive tariffs", "Pricing alone leaves leakage")), CFG)
  expect_false(f$ok); expect_true("only if" %in% f$lost_qualifiers)
  expect_true(any(grepl("This holds only if tariffs stay progressive", f$qualifier_clauses, fixed = TRUE)))
})
