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
  expect_match(h, "<h2>Argument map</h2>", fixed = TRUE); expect_match(h, "Position matrix</h2>", fixed = TRUE)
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
    expect_match(paste(as.character(output$amap_summary$html)), "Nothing to map yet", fixed = TRUE)
    rv$cae <- am_cae(); session$flushReact()
    expect_match(paste(as.character(output$amap_summary$html)), "2 positions, 2 arguments", fixed = TRUE)
    expect_match(paste(as.character(output$amap_matrix_view$html)), "conceded", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'nav_panel("Argument map"', fixed = TRUE); expect_match(src, 'uiOutput("amap_cards"', fixed = TRUE)
})

# ---- the map from the knowledge graph (no claim register) ------------------------------
am_kg <- function() list(
  nodes = data.frame(id = c("r1_a", "r1_b", "r1_c", "r1_e", "r1_x", "r2_a", "r2_d"),
                     label = c("Metering cuts demand", "Leakage is the larger loss", "The fall came with a mains upgrade",
                               "Pune metering study 2023", "Households can read meters", "Metering cuts demand!", "Meters fail in hard water"),
                     type = c("Claim", "Claim", "Counterargument", "Evidence", "Assumption", "Claim", "Hypothesis"),
                     round = c(1, 1, 1, 1, 1, 2, 2), stringsAsFactors = FALSE),
  edges = data.frame(from = c("r1_c", "r1_e", "r1_x", "r1_b", "r2_d", "r2_a", "r1_a"),
                     to   = c("r1_a", "r1_a", "r1_a", "r1_a", "r1_b", "r1_b", "r2_d"),
                     relation = c("Contradicts", "Supports", "DependsOn", "Refines", "Supports", "Contradicts", "Supports"),
                     round = c(1, 1, 1, 1, 2, 2, 2), stringsAsFactors = FALSE))

test_that("the knowledge graph as an argument map: repeats merged, for and against, context, evidence, cross-links, no loop", {
  m <- amap_kg_build(am_kg(), "Should the city meter water?")
  expect_identical(m$source, "kg")
  n <- m$nodes; gid <- function(g) n$id[grepl(paste0("graph node ", g, "$"), n$detail)]
  expect_equal(m$counts$merged, 1L)                                                   # "Metering cuts demand!" is r1_a again
  expect_length(gid("r2_a"), 0)
  # through the merged r2_a, "metering cuts demand" contradicts "leakage is the larger loss": it goes under it
  expect_equal(n$kind[n$id == gid("r1_b")], "position")
  expect_equal(n$parent[n$id == gid("r1_a")], gid("r1_b")); expect_equal(n$side[n$id == gid("r1_a")], "against")
  expect_equal(n$parent[n$id == gid("r2_d")], gid("r1_b")); expect_equal(n$side[n$id == gid("r2_d")], "for")
  expect_equal(n$parent[n$id == gid("r1_c")], gid("r1_a")); expect_equal(n$side[n$id == gid("r1_c")], "against")
  expect_equal(n$kind[n$id == gid("r1_e")], "evidence"); expect_equal(n$parent[n$id == gid("r1_e")], gid("r1_a"))
  expect_equal(n$side[n$id == gid("r1_x")], "context"); expect_equal(n$relation[n$id == gid("r1_x")], "depends on")
  # r1_a already has its place, so "r1_a supports r2_d" and "r1_b refines r1_a" stay cross-links (dotted)
  ce <- m$edges[m$edges$cross, ]
  expect_true(any(ce$from == gid("r1_a") & ce$to == gid("r2_d") & ce$kind == "supports"))
  expect_true(any(ce$from == gid("r1_b") & ce$to == gid("r1_a") & ce$kind == "refines"))
  expect_true(all(!is.na(amap_depth(m))) && max(amap_depth(m)) < 10)
  expect_true(all(grepl("^K[0-9]+$", n$id[n$id != "Q"])))                             # short ids
  expect_match(amap_summary_line(m), "^From the knowledge graph: .*no position matrix\\.$")
  o <- amap_outline_text(m)
  expect_true(any(grepl("Against \\(K[0-9]+, counterargument\\): The fall came with a mains upgrade", o)))
  expect_true(any(grepl("Assumption \\(depends on\\) \\(K[0-9]+, assumption\\): Households can read meters", o)))
  expect_false(any(grepl("\\[\\]", o)))                                               # no empty status brackets
  w <- amap_visnetwork(m); expect_equal(nrow(w$x$nodes), nrow(n))
  expect_null(amap_kg_build(list(nodes = data.frame(id = "a", label = "x", type = "Evidence", round = 1), edges = NULL)))   # nothing claim-like
  expect_null(amap_kg_build(NULL))
})

test_that("without a register, the Consensus document carries the graph's map (no matrix); with one, the register's", {
  con <- list(consensus = "Stage it.", minority_report = "m", recommendations = list("r"))
  h <- consensus_html("Water", con, cae = NULL, kg = am_kg())
  expect_match(h, "Argument map (from the knowledge graph)", fixed = TRUE); expect_false(grepl("Position matrix", h, fixed = TRUE))
  expect_match(consensus_to_text(con, "Water", cae = NULL, kg = am_kg()), "## Argument map (from the knowledge graph)", fixed = TRUE)
  h2 <- consensus_html("Water", con, cae = am_cae(), kg = am_kg())
  expect_match(h2, "Position matrix", fixed = TRUE); expect_false(grepl("from the knowledge graph", h2, fixed = TRUE))
  expect_identical(amap_for(NULL, am_kg())$source, "kg"); expect_null(amap_for(NULL, NULL))
})

test_that("the Knowledge Graph tab shows the map; Consensus > Argument map falls back to it (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Water"); rv$kg <- am_kg(); session$flushReact()
    expect_match(paste(as.character(output$kg_amap_summary$html)), "From the knowledge graph", fixed = TRUE)
    expect_match(paste(as.character(output$amap_summary$html)), "drawn from the knowledge graph because the debate has not been adjudicated", fixed = TRUE)
    expect_match(paste(as.character(output$amap_matrix_view$html)), "needs the claim register", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'nav_panel("Argument map",\n          p(class = "text-muted small", "The same graph as a tree', fixed = TRUE)
})

# ---- the design note's look: cards (R/amap_cards.R) --------------------------------------
test_that("the cards: question box, speaker and round, Supports./Attacks., a dashed box for an objection not answered", {
  m <- amap_build(am_cae(), "Should the city meter water?")
  h <- amap_cards_html(m, "screen", id = "t1")
  expect_match(h, "class='am-card am-q'>Should the city meter water?", fixed = TRUE)
  expect_match(h, "<b>Economist</b>, round 1", fixed = TRUE)
  expect_match(h, "<span class='am-lead'>Attacks.</span>", fixed = TRUE)
  expect_match(h, "<span class='am-lead'>Supports.</span>", fixed = TRUE)
  expect_match(h, "am-att am-open", fixed = TRUE); expect_match(h, "Not answered yet", fixed = TRUE)
  expect_match(h, ">Contested</div>", fixed = TRUE)
  expect_false(grepl("am-large", h, fixed = TRUE)); expect_false(grepl("am-tools", h, fixed = TRUE))   # 4 claims: all open, no filters
  expect_match(h, "background:#257de0;", fixed = TRUE)                                  # the first speaker's dot
  p <- amap_cards_html(m, "page", id = "t2")                                          # the PDF: the same tree, static
  expect_match(p, "am-wrap am-page", fixed = TRUE); expect_match(p, "class='am-tree'", fixed = TRUE)
  expect_false(grepl("am-tools|amapMore|am-closed|zoom", p))                            # a shallow tree needs no scaling
  deep <- cae_new("D8", topic = "t")
  for (i in 1:7) deep <- register_claim(deep, new_claim(paste("Link", i), "X", 1))
  for (i in 2:7) deep <- add_claim_relation(deep, sprintf("CLM-%06d", i), sprintf("CLM-%06d", i - 1L), "SUPPORTS")
  expect_match(amap_cards_html(amap_build(deep), "page", id = "t5"), "style='zoom:0.", fixed = TRUE)   # scaled to the page's width
  expect_identical(amap_cards_html(NULL), "")
})

test_that("a large map (past 15 claims): positions closed with counts, filters, the most contested first, Show N more", {
  cae <- cae_new("D9", topic = "t")
  for (i in 1:(AMAP_COLLAPSE_AT + 1)) cae <- register_claim(cae, new_claim(paste("Claim number", i), "X", 1))
  for (j in 2:6) cae <- add_claim_relation(cae, sprintf("CLM-%06d", j), "CLM-000001", if (j == 4) "CONTRADICTS" else "SUPPORTS")
  cae$claims[["CLM-000005"]]$resolution_status <- "CONTESTED"
  h <- amap_cards_html(amap_build(cae), "screen", id = "t3")
  expect_match(h, "am-wrap am-screen am-large", fixed = TRUE)
  expect_match(h, "am-node am-l-pos am-closed' data-pos='1'", fixed = TRUE)
  expect_match(h, "5 arguments", fixed = TRUE)
  expect_match(h, "Find a claim", fixed = TRUE); expect_match(h, ">Contested ", fixed = TRUE); expect_match(h, ">Not answered ", fixed = TRUE)
  expect_match(h, "Show 2 more", fixed = TRUE)                                          # 5 arguments, 3 shown
  first <- regmatches(h, regexpr("CLM-00000[2-6]", h))
  expect_equal(first, "CLM-000005")                                                    # the contested argument comes first
})

test_that("cards from the knowledge graph: the point's type in place of a speaker; the note's matrix", {
  h <- amap_cards_html(amap_kg_build(am_kg(), "Water?"), "screen", id = "t4")
  expect_match(h, "<b>Counterargument</b>, round 1", fixed = TRUE)
  expect_match(h, "<span class='am-lead'>Assumption (depends on).</span>", fixed = TRUE)
  expect_match(h, "Assumption, question, method", fixed = TRUE)                         # the legend
  mx <- amap_matrix(am_cae())
  t <- amap_matrix_cards_html(mx)
  expect_match(t, "<b>Made this claim</b><div class='am-small'>made this claim, then conceded</div>", fixed = TRUE)   # the Economist
  expect_match(t, "<b>Disagrees</b><div class='am-small'>challenged</div>", fixed = TRUE)
  expect_match(t, "am-notasked'>Not asked", fixed = TRUE)
  expect_match(t, sprintf("%d of %d positions not asked yet", sum(!nzchar(mx$cells)), length(mx$cells)), fixed = TRUE)
  expect_match(t, "never agreement", fixed = TRUE)
  doc <- consensus_html("Water", list(consensus = "c", minority_report = "m", recommendations = list("r")), cae = am_cae())
  expect_match(doc, "<div class='amap-landscape'><h2>Argument map</h2>", fixed = TRUE)   # a landscape page of its own
  expect_match(doc, "am-wrap am-page", fixed = TRUE); expect_match(doc, "am-mx-table", fixed = TRUE)
  expect_match(doc, "@page amap { size: A4 landscape", fixed = TRUE)
})

test_that("the app shows the cards on Consensus > Argument map and the Knowledge Graph tab (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Water"); rv$cae <- am_cae(); rv$kg <- am_kg(); session$flushReact()
    expect_match(paste(as.character(output$amap_cards$html)), "id='amap-consensus'", fixed = TRUE)
    expect_match(paste(as.character(output$kg_amap_cards$html)), "id='amap-kg'", fixed = TRUE)
    expect_match(paste(as.character(output$amap_matrix_view$html)), "am-mx-table", fixed = TRUE)
  })
})

# ---- the selected card's Copy button ------------------------------------------------------
test_that("the selected card offers Copy, and only Copy, on the app's screen only", {
  m <- amap_build(am_cae(), "Water?")
  h <- amap_cards_html(m, "screen", id = "t6", actions = TRUE)
  expect_match(h, "amapCopy(this, event)", fixed = TRUE)
  expect_equal(lengths(regmatches(h, gregexpr("class='am-acts'", h, fixed = TRUE))),
               lengths(regmatches(h, gregexpr("<div class='am-card ", h, fixed = TRUE))))         # one bar per card
  expect_match(amap_cards_html(m, id = "t5", actions = TRUE), "class='am-acts'", fixed = TRUE)     # mode left at its default
  expect_false(grepl("amapSend", h, fixed = TRUE)); expect_false(grepl("To Root Cause", h, fixed = TRUE))   # Copy alone (2026-12-27)
  expect_false(grepl("amapSend", AMAP_CARDS_JS, fixed = TRUE))
  expect_match(AMAP_CARDS_JS, "btn.textContent = 'Copy'; }", fixed = TRUE)   # two quick clicks cannot leave it reading "Copied"
  expect_false(grepl("class='am-acts'", amap_cards_html(m, "screen", id = "t7"), fixed = TRUE))             # off unless asked
  expect_false(grepl("class='am-acts'", amap_cards_html(m, "page", id = "t8", actions = TRUE), fixed = TRUE))   # never on paper
  expect_false(grepl("class='am-acts'", amap_document_html(m, "Water?", interactive = TRUE), fixed = TRUE))    # nor in a download
})

test_that("the question card can be copied too, with the full question; an empty topic box falls back to the register's", {
  long <- paste(rep("Should the city meter household water in every ward?", 6), collapse = " ")   # past 200 characters
  m <- amap_build(am_cae(), long)
  expect_equal(m$question, long)
  h <- amap_cards_html(m, "screen", id = "t9", actions = TRUE)
  q <- regmatches(h, regexpr("<div class='am-card am-q'[^>]*>", h))
  expect_match(q, paste0("title='", long, "'"), fixed = TRUE); expect_match(q, "amapSelect(this)", fixed = TRUE)
  expect_false(grepl("amapSelect", regmatches(amap_cards_html(m, "page", id = "t10"), regexpr("<div class='am-card am-q'[^>]*>", amap_cards_html(m, "page", id = "t10"))), fixed = TRUE))
  m2 <- amap_build(am_cae(), "")                                                   # the topic box emptied after the debate
  expect_equal(m2$nodes$text[m2$nodes$id == "Q"], "Should the city meter household water?")
  k <- amap_kg_build(am_kg(), "  ")
  expect_equal(k$nodes$text[k$nodes$id == "Q"], "The question")
  expect_match(amap_document_html(m2, ""), "Should the city meter household water?", fixed = TRUE)
})
