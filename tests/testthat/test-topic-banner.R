# The current debate topic at the top of every tab, and the Knowledge Graph
# tab's argument map downloads (the user's requests, 2026-12-27).

test_that("the topic banner shows the current topic, and says where to set one when there is none", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = ""); session$flushReact()
    expect_match(paste(as.character(output$topic_banner$html)), "No debate topic yet", fixed = TRUE)
    session$setInputs(topic = "Should the city meter household water?"); session$flushReact()
    h <- paste(as.character(output$topic_banner$html))
    expect_match(h, "class=\"topic-banner\"", fixed = TRUE); expect_match(h, "Debate topic", fixed = TRUE)
    expect_match(h, "Should the city meter household water?", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "header = tagList(tags$head(", fixed = TRUE)                     # in the navbar's header: every tab
  expect_match(src, "    uiOutput(\"topic_banner\")),", fixed = TRUE)
  css <- paste(readLines(file.path(APP, "www", "custom.css"), warn = FALSE), collapse = "\n")
  expect_match(css, ".topic-banner {", fixed = TRUE)
})

test_that("the argument map document: landscape cards for the PDF, the interactive page for the HTML", {
  m <- amap_kg_build(list(nodes = data.frame(id = c("a", "b"), label = c("Metering cuts demand", "It came with a mains upgrade"),
                                             type = c("Claim", "Counterargument"), round = 1, stringsAsFactors = FALSE),
                          edges = data.frame(from = "b", to = "a", relation = "Contradicts", round = 1, stringsAsFactors = FALSE)), "Water?")
  p <- amap_document_html(m, "Should the city meter water?", "From the knowledge graph.")
  expect_match(p, "^<!DOCTYPE html>"); expect_match(p, "@page { size: A4 landscape", fixed = TRUE)
  expect_match(p, "am-wrap am-page", fixed = TRUE); expect_false(grepl("<script>", p, fixed = TRUE))
  expect_match(p, "class='amd-topic'>Should the city meter water?", fixed = TRUE)
  h <- amap_document_html(m, "Water?", interactive = TRUE)
  expect_match(h, "am-wrap am-screen", fixed = TRUE); expect_match(h, "window.amapSelect", fixed = TRUE)
  expect_identical(amap_document_html(NULL), "")
})

test_that("the Knowledge Graph tab offers the map as HTML (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Water")
    rv$kg <- list(nodes = data.frame(id = c("a", "b"), label = c("Metering cuts demand", "It came with a mains upgrade"),
                                     type = c("Claim", "Counterargument"), round = 1, stringsAsFactors = FALSE),
                  edges = data.frame(from = "b", to = "a", relation = "Contradicts", round = 1, stringsAsFactors = FALSE))
    session$flushReact()
    f <- output$dl_kg_amap_html
    txt <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_match(txt, "Metering cuts demand", fixed = TRUE); expect_match(txt, "amapFilter|amapSelect")
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'downloadButton("dl_kg_amap_pdf", "Argument map (PDF)")', fixed = TRUE)
})
