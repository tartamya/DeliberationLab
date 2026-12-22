# tools/corpus_graph.R -- cross-debate graph: attribution, merge, dedupe.
# Synthetic debates only; nothing is read from or written to the project.

source(file.path(APP, "tools", "corpus_graph.R"), local = TRUE)

mk_debate <- function(id, turn_texts, nodes, edges, topic = "T") {
  normalise_debate(list(
    topic = topic,
    history = lapply(seq_along(turn_texts), function(i) list(
      round = 1L, agent = c("Alpha", "Beta")[i], agent_id = paste0("a", i),
      provider = c("claude", "grok")[i], model = c("m1", "m2")[i], ok = TRUE,
      confidence = 70, text = turn_texts[i])),
    kg = list(nodes = nodes, edges = edges)), id, "session")
}

turns <- c("Statins reduce cardiovascular events substantially in secondary prevention.",
           "Overprescription harms elderly patients through muscle symptoms and polypharmacy.")
nodes <- data.frame(id = c("c1", "c2", "c3"), type = c("Claim", "Claim", "Claim"), round = 1L,
                    label = c("Statins reduce cardiovascular events",
                              "Overprescription harms elderly patients",
                              "Completely unrelated sentence here"), stringsAsFactors = FALSE)
edges <- data.frame(from = "c2", to = "c1", relation = "Contradicts", round = 1L, stringsAsFactors = FALSE)

test_that("nodes are attributed to the turn that contains their words, else left NA", {
  d <- mk_debate("d1", turns, nodes, edges)
  a <- attribute_nodes(d$nodes, d$turns)
  expect_equal(a$turn_index, c(1L, 2L, NA))
  expect_equal(a$score[1], 1)
})

test_that("merged graph carries models on nodes and both ends of edges", {
  g <- build_corpus_graph(list(mk_debate("d1", turns, nodes, edges)))
  expect_equal(g$nodes$model, c("claude/m1", "grok/m2", NA))
  expect_equal(g$edges$from_model, "grok/m2")
  expect_equal(g$edges$to_model, "claude/m1")
  sc <- model_scorecard(g, list(mk_debate("d1", turns, nodes, edges)))
  expect_equal(sc$contradicted_by_others[sc$model == "claude/m1"], 1)
  expect_equal(nrow(unchallenged_claims(g)), 2)   # c2 and c3 have no incoming edge
})

test_that("identical histories dedupe even when the topic was edited; continuations are kept", {
  a <- mk_debate("a", turns, nodes, edges, topic = "Original")
  b <- mk_debate("b", turns, nodes, edges, topic = "Edited topic")
  c <- mk_debate("c", c(turns[1], "A different second turn."), nodes, edges)
  expect_equal(vapply(dedupe_debates(list(a, b, c)), `[[`, "", "id"), c("a", "c"))
})
