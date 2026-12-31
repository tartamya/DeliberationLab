# Three faults found by the debate-mode study (31 Dec 2026: every mode at 3 and
# 5 rounds, 32 debates):
#   1. the moderator returned each fallacy as an object {type, agent, quote, why};
#      length(unlist()) counted it four times and the transcript printed its parts
#      as four items;
#   2. the scorecard's connectivity and idea productivity read High in all 32
#      debates, and reasoning integrity divided per-turn flaws by graph claims, so
#      a longer debate scored lower for no other reason;
#   3. a synthesis whose JSON object had a flaw the bracket mending could not fix
#      came back as its decision_matrix array alone; the caller kept the fragment
#      and every other field was lost.

FALLACY_OBJ <- list(type = 28L, agent = "Economic Policy Analyst", quote = "I accept the London finding",
                    why = "conflates effect size with transferability")

kg_of <- function(n_nodes, edges) {
  ids <- paste0("n", seq_len(n_nodes))
  list(nodes = data.frame(id = ids, type = "Claim", label = ids, round = 1, stringsAsFactors = FALSE),
       edges = if (length(edges)) data.frame(from = ids[edges[, 1]], to = ids[edges[, 2]], relation = edges[, 3], round = 1, stringsAsFactors = FALSE)
               else data.frame(from = character(0), to = character(0), relation = character(0), round = numeric(0)))
}
hist_of <- function(n_turns, mods) {
  # one moderator record per round, attached to the round's last turn (as the app does); two turns a round
  h <- lapply(seq_len(n_turns), function(i) fake_turn(ceiling(i / 2), if (i %% 2) "A" else "B", text = paste("turn", i)))
  for (r in seq_along(mods)) h[[min(2 * r, n_turns)]]$moderator <- mods[[r]]
  h
}
dim_of <- function(q, name) Filter(function(d) d$name == name, q$dims)[[1]]

# ---- 1. fallacy objects --------------------------------------------------------
test_that("a fallacy returned as an object is one entry, read as one line", {
  expect_equal(mod_count(list(FALLACY_OBJ, FALLACY_OBJ)), 2L)
  expect_equal(mod_count(list("x", "y", "z")), 3L)                    # strings: as before
  expect_equal(mod_count(NULL), 0L); expect_equal(mod_count(list("", " ")), 0L)
  s <- mod_items(list(FALLACY_OBJ))
  expect_length(s, 1)
  expect_equal(s, 'Economic Policy Analyst: "I accept the London finding" (conflates effect size with transferability)')
  expect_false(grepl("28", s))                                         # a bare type code is not shown
  expect_equal(mod_items(list(list(type = "Straw man", agent = "B", quote = "q", why = "w"))), 'Straw man: B: "q" (w)')
})

test_that("canonicalize_extraction turns object entries into one string each; strings are untouched", {
  d <- canonicalize_extraction(list(fallacies = list(FALLACY_OBJ, FALLACY_OBJ), agreements = list("a", "b"),
                                    disagreements = list(list(point = "fiscal gate", who = "Economist")), nodes = list(), edges = list()))
  expect_length(d$fallacies, 2); expect_true(all(vapply(d$fallacies, is.character, NA)))
  expect_equal(d$agreements, list("a", "b"))
  expect_equal(d$disagreements, list("fiscal gate -- Economist"))
})

test_that("the scorecard counts each fallacy object once (sessions saved before the fix included)", {
  kg <- kg_of(10, cbind(1:9, 2:10, "Supports"))
  q <- debate_quality(hist_of(4, list(list(fallacies = list()), list(fallacies = list(FALLACY_OBJ, FALLACY_OBJ)))), kg)
  expect_equal(dim_of(q, "Reasoning integrity")$raw, "2 fallacies flagged in 4 turns")   # was 8
})

test_that("the transcript, the report and the app panel print one item per fallacy", {
  h <- hist_of(2, list(list(agreements = list("a"), disagreements = list(), new_hypotheses = list(),
                            fallacies = list(FALLACY_OBJ), group_confidence_pct = 70, uncertainty = "u")))
  txt <- moderator_comments_text(h)
  expect_match(txt, 'Fallacies: Economic Policy Analyst: "I accept the London finding" (conflates', fixed = TRUE)
  expect_false(grepl("Fallacies: 28;", txt, fixed = TRUE))
  html <- moderator_comments_html(h)
  expect_match(html, "Economic Policy Analyst: \"I accept the London finding\" (conflates", fixed = TRUE)
  li <- as.character(labelled_list("Fallacies", list(FALLACY_OBJ, FALLACY_OBJ)))
  expect_equal(lengths(regmatches(li, gregexpr("<li>", li, fixed = TRUE))), 2L)
  expect_match(as.character(labelled_list("Providers", c("A", "B"))), "<li>B</li>", fixed = TRUE)   # plain vectors: as before
})

# ---- 2. the scorecard's scales ----------------------------------------------------
test_that("connectivity: one link per node scores the middle, 1.5 High, 0.7 Low", {
  m <- list(list(fallacies = list()))
  band_for <- function(n, e) dim_of(debate_quality(hist_of(2, m), kg_of(n, e)), "Argument connectivity")$band
  chain <- function(k) cbind(c(1:9, 1:9)[1:k], c(2:10, 3:10, 1)[1:k], "Supports")
  expect_equal(band_for(10, chain(10)), "Medium")                    # 1.0 per node (was High)
  expect_equal(band_for(10, chain(15)), "High")                      # 1.5 per node
  expect_equal(band_for(10, chain(7)), "Low")                        # 0.7 per node (was High)
  expect_equal(dim_of(debate_quality(hist_of(2, m), kg_of(10, chain(10))), "Argument connectivity")$raw, "1.00 links per node")
})

test_that("reasoning integrity is a per-turn rate: the same rate scores the same at any length", {
  kg <- kg_of(10, cbind(1:9, 2:10, "Supports"))
  f <- function(n) as.list(rep("a fallacy", n))
  short <- debate_quality(hist_of(6, list(list(fallacies = f(1)), list(fallacies = f(0)), list(fallacies = f(0)))), kg)
  long  <- debate_quality(hist_of(12, lapply(1:6, function(r) list(fallacies = f(if (r <= 2) 1 else 0)))), kg)
  expect_equal(dim_of(short, "Reasoning integrity")$band, dim_of(long, "Reasoning integrity")$band)
  expect_equal(dim_of(short, "Reasoning integrity")$band, "High")    # 1 flagged fallacy in 6 turns, and 2 in 12
  heavy <- debate_quality(hist_of(4, list(list(fallacies = f(2)), list(fallacies = f(2)))), kg)
  expect_equal(dim_of(heavy, "Reasoning integrity")$band, "Low")     # one per turn
  expect_match(paste(heavy$capped, collapse = " "), "low reasoning integrity (4 fallacies flagged in 4 turns)", fixed = TRUE)
})

test_that("a failed turn is not counted as a turn", {
  kg <- kg_of(10, cbind(1:9, 2:10, "Supports"))
  h <- hist_of(4, list(list(fallacies = list("x")), list(fallacies = list())))
  h[[3]]$ok <- FALSE; h[[3]]$text <- "[ERROR] timeout"
  expect_equal(dim_of(debate_quality(h, kg), "Reasoning integrity")$raw, "1 fallacies flagged in 3 turns")
})

test_that("idea productivity counts ideas built on per turn; the new-hypotheses list alone no longer reads High", {
  m <- function(k) lapply(1:2, function(r) list(fallacies = list(), new_hypotheses = as.list(paste("h", 1:k))))
  none <- debate_quality(hist_of(4, m(5)), kg_of(10, cbind(1:9, 2:10, "Supports")))
  expect_equal(dim_of(none, "Idea productivity")$band, "Low")        # 10 hypotheses listed, nothing built on (was High)
  expect_equal(dim_of(none, "Idea productivity")$raw, "0 ideas built on in 4 turns (10 new hypotheses listed)")
  built <- debate_quality(hist_of(4, m(0)), kg_of(10, cbind(1:5, 2:6, c("Extends", "Refines", "Extends", "Refines", "Extends"))))
  expect_equal(dim_of(built, "Idea productivity")$band, "High")      # 5 links in 4 turns
})

# ---- 3. a fragment of the synthesis is never taken for the synthesis ---------------
BAD_SYNTH <- paste0('{"consensus": "Pilot "first", then decide", "minority_report": "None.", ',
                    '"decision_matrix": [{"option": "Pilot", "pros": "p", "cons": "c", "verdict": "Adopted"}, ',
                    '{"option": "Citywide", "pros": "p", "cons": "c", "verdict": "Rejected"}], "final_output": "Pilot plan"}')
GOOD_SYNTH <- paste0('{"consensus": "Pilot first, then decide", "minority_report": "None.", "open_questions": ["q"], ',
                     '"confidence_interval": "70-80%", "recommendations": ["r"], "future_experiments": [], ',
                     '"decision_matrix": [{"option": "Pilot", "pros": "p", "cons": "c", "verdict": "Adopted"}], "final_output": "Pilot plan", "resolution_type": "resolved_with_tradeoffs", "resolution_reason": "A pilot with gates.", "verdict": "yes_with_conditions", "verdict_reason": "Only as a pilot."}')

test_that("an object that cannot be parsed or mended does not yield the array inside it", {
  expect_null(parse_json_response(BAD_SYNTH))                                   # was the decision_matrix array
  expect_equal(parse_json_response(paste("Notes [1] and [2].", GOOD_SYNTH))$consensus, "Pilot first, then decide")   # a stray marker before the object: still skipped
  expect_equal(parse_json_response('[{"a": 1}, {"a": 2}]')[[2]]$a, 2L)        # a top-level array: as before
  stray <- '{"experts": [{"role": "Proposer"}], "rationale": "Done."]}'
  expect_equal(names(parse_json_response(stray)), c("experts", "rationale"))   # bracket mending: as before
})

test_that("consensus_engine: a reply that is only a fragment is retried, and the full synthesis kept", {
  e <- load_app_env()
  orig_chat <- e$llm_chat; withr::defer(assign("llm_chat", orig_chat, envir = e))   # the app env is shared by every test file
  replies <- list(BAD_SYNTH, GOOD_SYNTH); n <- 0
  assign("llm_chat", function(...) { n <<- n + 1
    list(ok = TRUE, text = replies[[min(n, length(replies))]], usage = list(prompt_tokens = 1, completion_tokens = 1),
         model = "m", cached = FALSE) }, envir = e)
  r <- e$consensus_engine(CFG, "Congestion charging?", "A: yes\nB: no", "mistral", "k")
  expect_true(r$ok); expect_equal(n, 2)
  expect_true(all(nzchar(names(r$data))))                                       # no nameless items at the top
  expect_equal(r$data$confidence_interval, "70-80%"); expect_length(r$data$decision_matrix, 1)

  # The decision_matrix array on its own (what the fault produced) is not a usable reply either.
  n <- 0; replies <- list('[{"option": "Pilot", "pros": "p", "cons": "c", "verdict": "Adopted"}]', GOOD_SYNTH)
  r <- e$consensus_engine(CFG, "Congestion charging?", "A: yes\nB: no", "mistral", "k")
  expect_equal(n, 2); expect_equal(r$data$consensus, "Pilot first, then decide")
})

test_that("moderator_call: a fragment of the round record is retried, not kept", {
  e <- load_app_env()
  orig_chat <- e$llm_chat; withr::defer(assign("llm_chat", orig_chat, envir = e))   # the app env is shared by every test file
  good <- '{"agreements": ["a"], "disagreements": [], "evidence_used": [], "fallacies": [{"type": 3, "agent": "A", "quote": "turn 1 text", "why": "w"}], "new_hypotheses": [], "uncertainty": "u", "group_confidence_pct": 70, "nodes": [], "edges": []}'
  replies <- list('[{"id": "n1", "type": "Claim", "label": "x"}]', good); n <- 0
  assign("llm_chat", function(...) { n <<- n + 1
    list(ok = TRUE, text = replies[[min(n, length(replies))]], usage = list(prompt_tokens = 1, completion_tokens = 1),
         model = "m", cached = FALSE) }, envir = e)
  r <- e$moderator_call(CFG, "Topic", list(A = "turn 1 text", B = "turn 2 text"), 1, "mistral", "k", mode_name = "Oxford")
  expect_true(r$ok); expect_equal(n, 2)
  expect_equal(r$data$fallacies, list('A: "turn 1 text" (w)'))                 # and its fallacy object is one string
})
