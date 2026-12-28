# Prompts ordered for the providers' caches (token review, 2026-12-28): what
# stays the same comes first, what changes each turn comes last; Claude gets
# content blocks with a cache mark after the transcript; cache writes and reads
# are priced at Claude's rates.

pc_agent <- function() list(name = "Economist", provider = "claude", role = "Analyst", id = "claude",
                            creativity = 0.5, skepticism = 0.5, risk_tolerance = 0.5)
pc_turns <- function(n) lapply(seq_len(n), function(k) list(round = (k - 1) %/% 3 + 1, agent = c("Economist", "Engineer", "Skeptic")[(k - 1) %% 3 + 1],
                                                       text = paste("Point", k, "about metering and leakage.")))
pc_msgs <- function(hist, round, kg = "K", conf = NULL)
  build_turn_messages(topic = "Should the city meter household water?", history = hist, kg_summary = kg, agent = pc_agent(), cfg = CFG,
                      phase_instruction = paste("Instruction for round", round), mode_name = "Panel Discussion",
                      objective_fragment = "Seek the truth.", round_number = round, max_tokens = 1000,
                      dimensions_txt = "Cost, Equity", current_confidence = conf, language = "")

test_that("the system prompt stays the same through the debate; what changes each turn comes last", {
  a <- pc_msgs(pc_turns(3), 2, kg = "graph after round 1", conf = 55)
  b <- pc_msgs(pc_turns(6), 3, kg = "graph after round 2", conf = 70)
  expect_identical(a[[1]]$content, b[[1]]$content)                                   # same system prompt in rounds 2 and 3
  for (x in c("Round: 2", "graph after round 1", "Current group confidence", "Instruction for round 2"))
    expect_false(grepl(x, a[[1]]$content, fixed = TRUE))
  u <- a[[2]]$content
  expect_true(startsWith(u, "Topic: Should the city meter household water?"))
  turn_at <- regexpr(TURN_PROMPT_HEAD, u, fixed = TRUE)
  expect_gt(turn_at, regexpr("Point 3 about metering", u, fixed = TRUE))             # the turn section after the transcript
  expect_match(substring(u, turn_at), "Round: 2.\nCurrent group confidence: 55", fixed = TRUE)
  expect_true(endsWith(u, "INSTRUCTION FOR THIS TURN: Instruction for round 2"))
  # the next round's prompt starts with this one's, up to the end of the transcript
  pre <- substr(u, 1, turn_at - 1)
  expect_true(startsWith(b[[2]]$content, pre))
})

test_that("Claude's blocks: they make up the user message, the mark is after the last turn, and the next round reuses that boundary", {
  a <- pc_msgs(pc_turns(3), 2); b <- pc_msgs(pc_turns(6), 3)
  ba <- attr(a, "cache_blocks"); bb <- attr(b, "cache_blocks")
  expect_identical(paste(ba$text, collapse = ""), a[[2]]$content)
  expect_equal(length(ba$text), 1 + 3 + 1); expect_equal(ba$cache_at, 4L)            # topic, 3 turns, the turn section
  expect_match(ba$text[[ba$cache_at]], "Point 3", fixed = TRUE)
  expect_identical(bb$text[seq_len(ba$cache_at)], ba$text[seq_len(ba$cache_at)])      # round 2's cached prefix is a block prefix of round 3
  expect_null(attr(pc_msgs(list(), 1), "cache_blocks"))                              # no transcript yet: nothing to cache
})

test_that("the Claude request carries the blocks and one cache mark; other providers get plain text", {
  e <- load_app_env()
  withr::local_envvar(DELIB_USAGE_DIR = tempfile("ledger"))
  orig <- get("safe_api_post", envir = e); withr::defer(assign("safe_api_post", orig, envir = e))
  sent <- list()
  assign("safe_api_post", function(url, headers, body, ...) {
    sent[[length(sent) + 1L]] <<- body
    if (grepl("anthropic", url, fixed = TRUE))
      list(ok = TRUE, raw = list(content = list(list(type = "text", text = "Reply. Confidence: 60%")), stop_reason = "end_turn",
                                 usage = list(input_tokens = 300, output_tokens = 100, cache_read_input_tokens = 2000, cache_creation_input_tokens = 500)))
    else list(ok = TRUE, raw = list(choices = list(list(message = list(content = "Reply. Confidence: 60%"), finish_reason = "stop")),
                                    usage = list(prompt_tokens = 2800, completion_tokens = 100)))
  }, envir = e)
  m <- pc_msgs(pc_turns(6), 3)
  r <- e$llm_chat(CFG, "claude", m, api_key = "test-key", model = "claude-sonnet-5", use_cache = FALSE)
  expect_true(r$ok)
  um <- Filter(function(x) identical(x$role, "user"), sent[[1]]$messages)[[1]]
  expect_true(is.list(um$content)); expect_equal(length(um$content), 1 + 6 + 1)
  marks <- which(vapply(um$content, function(b) !is.null(b$cache_control), logical(1)))
  expect_equal(marks, 7L); expect_identical(um$content[[7]]$cache_control, list(type = "ephemeral"))
  expect_identical(paste(vapply(um$content, `[[`, "", "text"), collapse = ""), m[[2]]$content)
  # usage: reads and writes counted in the prompt; writes reported apart
  expect_equal(r$usage$prompt_tokens, 2800); expect_equal(r$usage$cached_prompt_tokens, 2000); expect_equal(r$usage$cache_write_tokens, 500)
  # text changed after the blocks were made (e.g. a retry): plain text, no mark
  m2 <- m; m2[[2]]$content <- paste(m2[[2]]$content, "extra"); attr(m2, "cache_blocks") <- attr(m, "cache_blocks")
  e$llm_chat(CFG, "claude", m2, api_key = "test-key", model = "claude-sonnet-5", use_cache = FALSE)
  expect_true(is.character(Filter(function(x) identical(x$role, "user"), sent[[2]]$messages)[[1]]$content))
  # another provider: the same messages as plain strings, no extra fields
  e$llm_chat(CFG, "deepseek", m, api_key = "test-key", model = "deepseek-chat", use_cache = FALSE)
  dm <- sent[[3]]$messages
  expect_true(all(vapply(dm, function(x) is.character(x$content) && setequal(names(x), c("role", "content")), logical(1))))
})

test_that("cache writes cost 1.25x input, reads Claude's cached rate; other costs unchanged", {
  r <- usage_rates(CFG$pricing, "claude-sonnet-5", "claude")
  expect_equal(r$input, 3); expect_equal(r$cached_input, 0.3); expect_equal(r$cache_write, 3.75)
  # 300 fresh + 2000 read + 500 written, 100 out
  expect_equal(.cost_at_rates(r, 2800, 100, 2000, 500), (300 * 3 + 2000 * 0.3 + 500 * 3.75 + 100 * 15) / 1e6)
  expect_equal(.cost_at_rates(r, 2800, 100, 0, 0), (2800 * 3 + 100 * 15) / 1e6)             # no cache: as before
  d <- usage_rates(CFG$pricing, "deepseek-flash", "deepseek")
  expect_equal(.cost_at_rates(d, 1000, 100, 400), .cost_at_rates(d, 1000, 100, 400, 0))       # no writes reported: unchanged
  row <- usage_row(CFG$pricing, "claude", "claude-sonnet-5",
                   list(prompt_tokens = 2800, completion_tokens = 100, cached_prompt_tokens = 2000, cache_write_tokens = 500))
  expect_equal(row$cost_usd, (300 * 3 + 2000 * 0.3 + 500 * 3.75 + 100 * 15) / 1e6)
  expect_equal(llm_cost(CFG$pricing, "claude-sonnet-5", 2800, 100, 2000, "claude", cache_write_tokens = 500), row$cost_usd)
})
