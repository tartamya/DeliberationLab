# A plan reply with one stray bracket (Sarvam, 2026-12-23: '..."]}' at the very
# end) used to parse as its experts ARRAY -- a fragment with no keys -- and the
# planner built an empty plan without a word. Two guards now: the brackets are
# mended when that makes the whole reply parse, and a reply without the fields
# the caller needs counts as unparseable (retry, fallbacks, then the heuristic).

test_that("a stray or forgotten bracket is mended; a truncated reply still fails", {
  stray <- '{"experts": [{"role": "Proposer", "lens": "Endocrinology"}], "dimensions": [{"name": "Evidence"}], "rationale": "Done."]}'
  p <- parse_json_response(stray)
  expect_equal(names(p), c("experts", "dimensions", "rationale"))
  expect_equal(p$experts[[1]]$lens, "Endocrinology")

  forgot <- '{"experts": [{"role": "Proposer"}, {"role": "Steelman"}, "rationale": "r"}'
  expect_null(.json_repair_brackets('{"a": [1, 2'))                       # truncated: never "completed"
  expect_equal(jsonlite::fromJSON(.json_repair_brackets('{"a": [1, 2}'), simplifyVector = FALSE)$a, list(1L, 2L))
  expect_equal(parse_json_response('{"a": "keep ] and } in strings", "b": 1]}')$a, "keep ] and } in strings")
  expect_null(.json_repair_brackets('{"a": 1}'))                           # nothing to mend
  expect_null(parse_json_response('{"experts": [{"role": "Proposer", "lens": "x"'))   # truncated reply: NULL, as before
  expect_equal(parse_json_response('{"a": 1}')$a, 1L)                      # valid replies are untouched
  # A forgotten bracket the mending cannot turn into valid JSON: NULL, so llm_json retries. It used to
  # return a fragment from inside the object (the debate-mode study, 31 Dec 2026; test-mode-study-fixes.R).
  expect_null(parse_json_response(forgot))
})

test_that("llm_json: a reply without the required fields is retried, then counts as a failure", {
  e <- load_app_env()
  orig_chat <- e$llm_chat; withr::defer(assign("llm_chat", orig_chat, envir = e))   # the app env is shared by every test file
  replies <- list('[{"role": "Proposer"}]', '{"experts": [{"role": "Proposer"}]}')
  n <- 0
  assign("llm_chat", function(...) { n <<- n + 1
    list(ok = TRUE, text = replies[[min(n, length(replies))]], usage = list(prompt_tokens = 1, completion_tokens = 1),
         model = "m", cached = FALSE) }, envir = e)
  r <- e$llm_json(CFG, "deepseek", list(list(role = "user", content = "x")), "k", required = "experts")
  expect_equal(n, 2); expect_equal(names(r$parsed), "experts")              # the fragment triggered the retry

  n <- 0; replies <- list('[{"role": "Proposer"}]')
  r <- e$llm_json(CFG, "deepseek", list(list(role = "user", content = "x")), "k", required = "experts")
  expect_null(r$parsed); expect_match(r$failovers, "no parseable JSON")
  n <- 0
  r <- e$llm_json(CFG, "deepseek", list(list(role = "user", content = "x")), "k")   # without `required`: as before
  expect_equal(n, 1); expect_false(is.null(r$parsed))
})

test_that("run_planner: the stray-bracket reply gives the full five-role plan; a keyless one falls back openly", {
  e <- load_app_env()
  orig_chat <- e$llm_chat; withr::defer(assign("llm_chat", orig_chat, envir = e))   # the app env is shared by every test file
  good <- paste0('{"experts": [{"role": "Source Auditor", "lens": "Biostatistics"}, {"role": "Proposer", "lens": "Endocrinology"},',
                 ' {"role": "Challenger", "lens": "Health economics"}, {"role": "Steelman", "lens": "Medical ethics"}],',
                 ' "dimensions": [{"name": "Evidence quality", "importance": 0.9}], "debate_questions": ["Is it genuine?"],',
                 ' "rationale": "Plan."]}')
  reply <- good
  assign("llm_chat", function(...) list(ok = TRUE, text = reply, usage = list(prompt_tokens = 1, completion_tokens = 1),
                                        model = "m", cached = FALSE), envir = e)
  out <- e$run_planner("Is metformin now third line?", CFG, "sarvam", "k", panel = "five_role")
  expect_null(out$error); expect_equal(out$plan$source, "llm")
  expect_equal(vapply(out$plan$experts, `[[`, "", "expertise"), c("Biostatistics", "Endocrinology", "Health economics", "Medical ethics"))
  expect_length(out$plan$dimensions, 1); expect_length(out$plan$debate_questions, 1)

  reply <- '[{"role": "Proposer", "lens": "x"}]'                               # a fragment, twice: the user is told
  out <- e$run_planner("Is metformin now third line?", CFG, "sarvam", "k", panel = "five_role")
  expect_match(out$error, "heuristic"); expect_false(identical(out$plan$source, "llm"))
})

test_that("the planner / moderator / synthesis provider starts on Mistral (the user's choice), then Sarvam", {
  e <- load_app_env()
  orig_chat <- e$llm_chat; withr::defer(assign("llm_chat", orig_chat, envir = e))   # the app env is shared by every test file
  da <- e$DEFAULT_ACTIVE
  expected <- if ("mistral" %in% da) "mistral" else if ("sarvam" %in% da) "sarvam" else da[1]
  expect_equal(e$META_DEFAULT_PROVIDER, expected)
  src <- paste(readLines(file.path(app_dir(), "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'selected = META_DEFAULT_PROVIDER', fixed = TRUE)
  pick <- function(active) { x <- intersect(c("mistral", "sarvam"), active); if (length(x)) x[1] else active[1] }
  expect_equal(pick(c("grok", "sarvam", "mistral")), "mistral"); expect_equal(pick(c("grok", "sarvam")), "sarvam")
})
