# Two kinds of claims, told apart (the user's request, 2026-12-27): the
# knowledge graph's are the moderator's notes after each round, not checked
# (teal); the claim register's are graded by an independent judge (navy).

cs_kg <- function() list(
  nodes = data.frame(id = c("c1", "c2", "e1"), label = c("Metering cuts demand.", "Leakage is the larger loss.", "Pune study"),
                     type = c("Claim", "Claim", "Evidence"), round = c(1L, 2L, 2L), stringsAsFactors = FALSE),
  edges = data.frame(from = "e1", to = "c1", relation = "Supports", round = 2L, stringsAsFactors = FALSE))
cs_cae <- function() {
  cae <- cae_new("D1", topic = "Should the city meter household water?")
  cae <- register_claim(cae, new_claim("Metering cut demand by 18% in Pune.", "Economist", 1, "EMPIRICAL", 0.9, "CRITICAL"))
  register_claim(cae, new_claim("Leakage, not use, is the larger loss.", "Engineer", 1, "EMPIRICAL", 0.9, "MATERIAL"))
}
cs_html <- function(x) paste(as.character(x$html %||% x), collapse = "")

test_that("the Knowledge Graph tab and the Claims page each say whose claims they show", {
  e <- load_app_env()
  html <- as.character(e$ui)
  expect_match(html, "id=\"kg_source_strip\"", fixed = TRUE); expect_match(html, "id=\"cae_source_strip\"", fixed = TRUE)
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?")
    h <- cs_html(output$kg_source_strip)
    expect_match(h, "claim-src claim-src-kg", fixed = TRUE); expect_match(h, "not checked", fixed = TRUE)
    expect_match(h, "None noted yet.", fixed = TRUE)
    rv$kg <- cs_kg(); session$flushReact()
    h <- cs_html(output$kg_source_strip)
    expect_match(h, "2 claims noted up to round 2.", fixed = TRUE)                         # the evidence is not a claim
    expect_match(h, "adjudicate the debate", fixed = TRUE)
    h <- cs_html(output$cae_source_strip)
    expect_match(h, "claim-src claim-src-reg", fixed = TRUE); expect_match(h, "None yet", fixed = TRUE)
    rv$cae <- cs_cae(); session$flushReact()
    h <- cs_html(output$cae_source_strip)
    expect_match(h, "independent judge", fixed = TRUE); expect_match(h, "2 claims, ", fixed = TRUE)
    expect_match(cs_html(output$kg_source_strip), "The judged claims are on Consensus", fixed = TRUE)
  })
})

test_that("Consensus > Argument map shows the strip of its source, and says when it fell back to the graph", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?")
    rv$kg <- cs_kg(); rv$history <- fake_history(1, c("Economist", "Engineer")); session$flushReact()
    h <- cs_html(output$amap_summary)
    expect_match(h, "claim-src-kg", fixed = TRUE); expect_match(h, "has not been adjudicated", fixed = TRUE)
    rv$cae <- cs_cae(); session$flushReact()
    h <- cs_html(output$amap_summary)
    expect_match(h, "claim-src-reg", fixed = TRUE); expect_false(grepl("claim-src-kg", h, fixed = TRUE))
  })
})

test_that("the map's id chips carry the source's colour (K... teal, CLM-... navy), in the matrix too", {
  k <- amap_kg_build(cs_kg(), "Water?")
  hk <- amap_cards_html(k, "screen", id = "s1")
  expect_match(hk, "class='am-id am-id-kg'", fixed = TRUE); expect_false(grepl("am-id-reg", hk, fixed = TRUE))
  m <- amap_build(cs_cae(), "Water?")
  hr <- amap_cards_html(m, "page", id = "s2")
  expect_match(hr, "class='am-id am-id-reg'", fixed = TRUE); expect_false(grepl("am-id-kg'", hr, fixed = TRUE))
  expect_match(amap_matrix_cards_html(amap_matrix(cs_cae())), "am-id am-id-reg", fixed = TRUE)
  expect_match(AMAP_CARDS_CSS, ".am-id-kg{color:#0F5F58", fixed = TRUE)
})
