# The argument map and the position matrix (R/argument_map.R; design note
# "Interactive deliberation", build step 3, view only, for automatic debates).
# Built from a small claim register made with the register's own functions.

am_cae <- function() {
  cae <- cae_new("D1", topic = "Should the city meter household water?")
  cae <- register_claim(cae, new_claim("Metering cut demand by 18% in Pune.", "Economist", 1, "EMPIRICAL", 0.9, "CRITICAL"))      # CLM-000001
  cae <- register_claim(cae, new_claim("Leakage, not use, is the larger loss.", "Engineer", 1, "EMPIRICAL", 0.9, "MATERIAL"))     # CLM-000002
  cae <- register_claim(cae, new_claim("The Pune fall came with a mains upgrade.", "Skeptic", 1, "CAUSAL", 0.9, "MATERIAL"))      # CLM-000003
  cae <- register_claim(cae, new_claim("Meters fail in 5 to 7 years in hard water.", "Engineer", 2, "EMPIRICAL", 0.9, "ANCILLARY")) # CLM-000004
  cae <- add_claim_relation(cae, "CLM-000003", "CLM-000001", "CONTRADICTS")       # an argument against claim 1
  cae <- add_claim_relation(cae, "CLM-000004", "CLM-000002", "SUPPORTS")          # an argument for claim 2
  cae <- add_claim_relation(cae, "CLM-000002", "CLM-000001", "QUALIFIES")         # a cross-link
  cae <- add_claim_provenance(cae, "CLM-000001", "Planner", 2)                    # restated
  cae <- add_challenge(cae, "CLM-000001", "Skeptic", 1, "CAUSAL", "The effect cannot be separated from the upgrade.")
  cae <- add_response(cae, "CLM-000001", "Economist", 2, "PARTIAL_CONCESSION", "Part of the fall was the upgrade.", answers = "Skeptic")
  cae <- add_challenge(cae, "CLM-000002", "Economist", 2, "EVIDENCE_BASED", "No ward-level leakage data was given.")   # not answered
  cae <- register_evidence(cae, list(source_title = "Pune metering study 2023", cited_by = "Economist", round = 1), supports = "CLM-000001")
  cae$claims[["CLM-000001"]]$resolution_status <- "CONTESTED"
  cae
}

test_that("the map: the question, positions, arguments for and against, objections, evidence and cross-links", {
  m <- amap_build(am_cae())
  n <- m$nodes
  expect_equal(n$kind[n$id == "Q"], "question")
  expect_equal(n$kind[n$id == "CLM-000001"], "position"); expect_equal(n$kind[n$id == "CLM-000002"], "position")
  expect_equal(n$kind[n$id == "CLM-000003"], "argument"); expect_equal(n$parent[n$id == "CLM-000003"], "CLM-000001")
  expect_equal(n$side[n$id == "CLM-000003"], "against"); expect_equal(n$side[n$id == "CLM-000004"], "for")
  obj <- n[n$kind == "objection", ]
  expect_equal(nrow(obj), 2); expect_equal(sum(obj$answered %in% TRUE), 1)
  expect_match(obj$detail[obj$answered %in% TRUE], "^answered by Economist \\(partial concession\\)")
  expect_equal(n$kind[startsWith(n$id, "EVD")], "evidence")
  expect_match(n$detail[n$id == "CLM-000001"], "also asserted by Planner", fixed = TRUE)
  e <- m$edges
  expect_equal(e$kind[e$from == "CLM-000003" & !e$cross], "attacks"); expect_equal(e$kind[e$from == "CLM-000004" & !e$cross], "supports")
  expect_true(any(e$cross & e$from == "CLM-000002" & e$to == "CLM-000001" & e$kind == "qualifies"))   # dotted, not a tree link
  expect_equal(m$counts$positions, 2); expect_equal(m$counts$unanswered, 1); expect_equal(m$counts$cross_links, 1)
  expect_match(amap_summary_line(m), "^2 positions, 2 arguments, 2 objections \\(1 not answered\\), 1 piece of evidence, 1 cross-link\\.$")
  expect_null(amap_build(cae_new()))
  expect_false(amap_present(NULL))
})

test_that("a loop of supports does not break the tree", {
  cae <- cae_new("D2", topic = "t")
  cae <- register_claim(cae, new_claim("A", "X", 1)); cae <- register_claim(cae, new_claim("B", "Y", 1))
  cae <- add_claim_relation(cae, "CLM-000001", "CLM-000002", "SUPPORTS")
  cae <- add_claim_relation(cae, "CLM-000002", "CLM-000001", "SUPPORTS")     # would close a loop: a cross-link instead
  m <- amap_build(cae)
  expect_equal(sum(m$nodes$kind == "position"), 1); expect_equal(sum(m$edges$cross), 1)
  expect_length(amap_outline_text(m), 6)                                       # question, position, argument; then the cross-link section (3 lines)
})

test_that("the matrix: each participant's latest stance; an empty cell is 'not asked'", {
  mx <- amap_matrix(am_cae())
  expect_equal(mx$agents[1:3], c("Economist", "Engineer", "Skeptic"))            # in the order they first spoke
  expect_true("Planner" %in% mx$agents)
  expect_equal(mx$cells["CLM-000001", "Economist"], "conceded")                   # asserted in round 1, conceded in round 2
  expect_match(mx$details["CLM-000001", "Economist"], "^R1 asserted.*R2 conceded", perl = TRUE)
  expect_equal(mx$cells["CLM-000001", "Skeptic"], "challenged")
  expect_equal(mx$cells["CLM-000001", "Planner"], "restated")
  expect_equal(mx$cells["CLM-000002", "Economist"], "challenged")
  expect_equal(mx$cells["CLM-000004", "Skeptic"], "")                             # not asked
  h <- amap_matrix_html(mx)
  expect_match(h, "not asked", fixed = TRUE); expect_match(h, "never agreement", fixed = TRUE)
  expect_match(h, "[contested]", fixed = TRUE); expect_match(h, "[not yet judged]", fixed = TRUE)
  tx <- amap_matrix_text(mx)
  expect_match(tx[1], "Economist: conceded; Engineer: not asked; Skeptic: challenged", fixed = TRUE)
  expect_null(amap_matrix(NULL))
})

test_that("the outline reads the tree in order; the interactive map builds", {
  m <- amap_build(am_cae())
  o <- amap_outline_text(m)
  expect_match(o[1], "^Question: Should the city meter household water\\?")
  expect_match(o[2], "^  - Position CLM-000001 \\[contested\\]: Metering cut demand by 18% in Pune\\. -- Economist, round 1")
  expect_true(any(grepl("^    - Against \\(CLM-000003", o)))                 # the argument against, under it
  expect_true(any(grepl("Objection \\(evidence based\\): No ward-level leakage data was given\\. -- Economist, round 2 -- not answered", o)))
  expect_true(any(grepl("^  - CLM-000002 qualifies CLM-000001$", o)))
  expect_match(amap_outline_html(m), "<ul class='amap-outline'>", fixed = TRUE)
  w <- amap_visnetwork(m)
  expect_s3_class(w, "visNetwork"); expect_equal(nrow(w$x$nodes), nrow(m$nodes))
  expect_true(all(w$x$edges$dashes[w$x$edges$from == "CLM-000003" | w$x$edges$from %in% m$nodes$id[m$nodes$kind == "objection"]]))   # attacks dashed
})

test_that("the interactive map: rows fixed by depth, links drawn from the parent; large maps collapse to claims", {
  cae <- am_cae()
  cae <- add_claim_provenance(cae, "CLM-000002", "Engineer", 2)                    # its own proposer restating it
  m <- amap_build(cae)
  expect_false(grepl("also asserted by Engineer", m$nodes$detail[m$nodes$id == "CLM-000002"], fixed = TRUE))
  expect_equal(amap_depth(m)[match(c("Q", "CLM-000001", "CLM-000003"), m$nodes$id)], c(0L, 1L, 2L))
  w <- amap_visnetwork(m)                                                           # 4 claims: drawn in full
  expect_equal(nrow(w$x$nodes), nrow(m$nodes))
  tree <- w$x$edges[w$x$edges$arrows == "from", ]
  expect_true(any(tree$from == "CLM-000001" & tree$to == "CLM-000003"))             # parent to child, arrowhead at the parent
  expect_false(any(w$x$edges$smooth.enabled & w$x$edges$arrows == "from"))          # no curves that would add hidden nodes
  c1 <- amap_visnetwork(m, detail = FALSE)                                          # collapsed: claims only, objections counted
  expect_setequal(c1$x$nodes$id, m$nodes$id[m$nodes$kind %in% c("question", "position", "argument")])
  expect_match(c1$x$nodes$label[c1$x$nodes$id == "CLM-000002"], "objections open 1/1", fixed = TRUE)
  expect_true(all(c1$x$edges$from %in% c1$x$nodes$id & c1$x$edges$to %in% c1$x$nodes$id))
  big <- cae_new("D3", topic = "t")
  for (i in 1:(AMAP_COLLAPSE_AT + 1)) big <- register_claim(big, new_claim(paste("Claim number", i), "X", 1))
  big <- add_challenge(big, "CLM-000001", "Y", 1, "SCOPE", "Too broad.")
  expect_false(any(grepl("^CHL", amap_visnetwork(amap_build(big))$x$nodes$id)))     # past 15 claims: collapsed by default
  expect_true(any(grepl("^CHL", amap_visnetwork(amap_build(big), detail = TRUE)$x$nodes$id)))
})

test_that("the Consensus document carries the map and the matrix (PDF and text); none without a register", {
  cae <- am_cae()
  h <- amap_report_html(cae, picture = FALSE)
  expect_match(h, "<h5>Argument map</h5>", fixed = TRUE); expect_match(h, "<h5>Position matrix</h5>", fixed = TRUE)
  t <- amap_report_text(cae)
  expect_match(t, "## Argument map", fixed = TRUE); expect_match(t, "## Position matrix", fixed = TRUE)
  con <- list(consensus = "Stage it.", minority_report = "m", recommendations = list("r"))
  expect_match(consensus_html("Water", con, cae = cae), "Position matrix", fixed = TRUE)
  expect_match(consensus_to_text(con, "Water", cae = cae), "## Argument map", fixed = TRUE)
  expect_false(grepl("Argument map", consensus_to_text(con, "Water", cae = NULL), fixed = TRUE))
  expect_equal(amap_report_html(NULL), "")
  png <- amap_png(amap_build(cae), tempfile(fileext = ".png"))
  if (!is.null(png)) { expect_true(file.exists(png)); unlink(png) }              # a picture when igraph is there
})

test_that("the Consensus tab has the page; it says what to do without a register (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Water"); session$flushReact()
    expect_match(paste(as.character(output$amap_summary$html)), "No claim register yet", fixed = TRUE)
    rv$cae <- am_cae(); session$flushReact()
    expect_match(paste(as.character(output$amap_summary$html)), "2 positions, 2 arguments", fixed = TRUE)
    expect_match(paste(as.character(output$amap_matrix_view$html)), "conceded", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'nav_panel("Argument map"', fixed = TRUE); expect_match(src, 'visNetworkOutput("amap_network"', fixed = TRUE)
})
