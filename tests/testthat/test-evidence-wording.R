# Fixes from the review of the Coleman debate (28 Dec 2026): a tolerant passage
# check and honest "not located" wording; the document's date travels with the
# topic; shared evidence-wording rules in every prompt that weighs evidence; the
# process-quality headline capped; the Problem drafter asks about abbreviations.

test_that("passages are located through PDF damage: hyphenation, ligatures, a page break, an ellipsis, accents, two columns", {
  doc <- paste("He wrote that it is the most signifi-\ncant mathematical paper I have read or heard",
               "\n\nThe Mathematical Intelligencer 29\n\nabout in fifty years, and he meant it.",
               "The classi\uFB01cation of simple algebras was \uFB01nished in 1888.",
               "\u00C9lie Cartan's thesis of 1894 rests on it in many places.")
  expect_true(quote_in_document("the most significant mathematical paper I have read or heard about in fifty years", doc))
  expect_true(quote_in_document("The classification of simple algebras was finished in 1888", doc))
  expect_true(quote_in_document("the most significant mathematical paper ... in fifty years, and he meant it", doc))
  expect_true(quote_in_document("Elie Cartan's thesis of 1894 rests on it in many places", doc))
  # two columns read across: the sentence arrives interleaved with its neighbour
  cols <- "Killing found the roots of left column text the algebra by a right column words clever use of the eigenvalues"
  expect_true(quote_in_document("Killing found the roots of the algebra by a clever use of the eigenvalues", cols))
  # an invented sentence is not located; nor is a fragment too short to judge
  expect_false(quote_in_document("Killing proved every theorem rigorously in one short paper of ten pages", doc))
  expect_false(quote_in_document("in 1888", doc))
  # a long document is quick (the tokens are cached)
  big <- paste(rep(c("lorem ipsum dolor sit amet", doc), 4000), collapse = " ")
  t0 <- Sys.time(); for (i in 1:5) quote_in_document("the most significant mathematical paper I have read or heard about in fifty years", big)
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 10)
})

test_that("'not located' is never called misquotation; most passages not located points at the extraction", {
  expect_match(tf_extraction_warning(c(FALSE, FALSE, TRUE, FALSE)), "3 of 4 passages could not be located", fixed = TRUE)
  expect_equal(tf_extraction_warning(c(TRUE, TRUE, FALSE, TRUE)), "")
  expect_equal(tf_extraction_warning(c(FALSE, FALSE)), "")                                  # too few to say
  row <- list(title = "Ranking", quote = "the most significant mathematical paper", quote_found = FALSE, source = "coleman.pdf", doc_date = "1989")
  d <- topic_problem_details(row)
  expect_match(d, "NOT evidence that the passage is misquoted", fixed = TRUE)
  expect_false(grepl("could not be found", d, fixed = TRUE))
  expect_match(d, "The source document was written in 1989. Relative time phrases", fixed = TRUE)
  x <- tf_issue_to_problem(c(row, proposition = "Is it the greatest paper?"), "coleman.pdf")
  expect_match(x$background, "not evidence it is misquoted", fixed = TRUE)
  expect_match(x$background, "written in 1989", fixed = TRUE)
})

test_that("the document's date: asked for, read only when stated, saved with the topic; old banks load without it", {
  m <- build_issue_messages("Some text", "doc.pdf", n = 5)
  expect_match(m[[1]]$content, "\"document_date\"", fixed = TRUE)
  expect_equal(.tf_date(list(document_date = "1989")), "1989")
  expect_equal(.tf_date(list(document_date = "unknown")), "")
  expect_equal(.tf_date(list(document_date = "")), "")
  iss <- data.frame(rank = 1L, title = "t", proposition = "Is Killing's paper the greatest?", why = "", side_for = "", side_against = "",
                    importance = 80, quote = "q", quote_found = TRUE, stringsAsFactors = FALSE)
  b <- add_topics(load_topic_bank(tempfile()), iss, source = "coleman.pdf", doc_date = "1989")$bank
  expect_equal(b$doc_date, "1989")
  f <- tempfile(fileext = ".json"); jsonlite::write_json(data.frame(topic = "Old topic", stringsAsFactors = FALSE), f)
  expect_equal(load_topic_bank(f)$doc_date, "")
})

test_that("the evidence-wording rules reach the debate turns, the claim judge, the consensus and Root Cause; the drafter asks about abbreviations", {
  expect_match(EVIDENCE_WORDING_RULES, "never evidence that it was misquoted", fixed = TRUE)
  ag <- list(name = "A", provider = "mistral", role = "Analyst", id = "a", creativity = 0.5, skepticism = 0.5, risk_tolerance = 0.5)
  tm <- build_turn_messages("T", list(), "", ag, CFG, "Speak.", "Panel Discussion", "", 1, 500)
  expect_match(tm[[1]]$content, "EVIDENCE WORDING", fixed = TRUE)
  am <- build_adjudication_messages("T", c("CLM-000001 ..."))
  expect_match(am[[1]]$content, "database check: FOUND\" means only that a record with that title exists", fixed = TRUE)
  expect_match(.rca_rules(), "EVIDENCE WORDING", fixed = TRUE)
  seen <- NULL; orig <- get("llm_json", envir = globalenv()); withr::defer(assign("llm_json", orig, envir = globalenv()))
  assign("llm_json", function(cfg, provider_id, messages, ...) { seen <<- messages[[1]]$content; list(ok = FALSE, error = "stub") }, envir = globalenv())
  try(consensus_engine(CFG, "T", "transcript", "mistral", "k"), silent = TRUE)
  expect_match(seen, "EVIDENCE WORDING", fixed = TRUE)
  expect_match(.prob_rules(), "NEVER explained by a guess", fixed = TRUE)
  expect_match(.prob_rules(), "Z.v.G.", fixed = TRUE)
})

test_that("Root Cause reads the debate's background (the source passages) as context, not proof", {
  eff <- rca_effect("Shortages persist", origin = "added")
  pk <- rca_evidence_pack(eff, list(problem_details = "From the source document: \"the previous 200 years\"\nThe source document was written in 1989."))
  b <- Filter(function(f) identical(f$id, "B1"), pk)[[1]]
  expect_match(b$text, "written in 1989", fixed = TRUE); expect_false(b$strong)
})

test_that("the process-quality headline is capped and labelled; the index is unchanged", {
  q <- list(enough_data = TRUE, index = 80, label = "Moderate", capped = c("low reasoning integrity (20 fallacies flagged)", "no properly sourced citation"),
            dims = list(), n_rounds = 3, citations = NULL)
  h <- paste(as.character(quality_html(q)), collapse = "")
  expect_match(h, "Debate process quality", fixed = TRUE); expect_match(h, "process score 80 / 100", fixed = TRUE)
  expect_match(h, "Capped: low reasoning integrity", fixed = TRUE); expect_match(h, "not whether its conclusions are right", fixed = TRUE)
  expect_match(quality_text(q), "capped: low reasoning integrity", fixed = TRUE)
})
