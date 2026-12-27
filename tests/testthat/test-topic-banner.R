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

test_that("no default topic, and no dimensions before the Planner runs (the user's request, 2026-12-27)", {
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl("Are statins overprescribed", src, fixed = TRUE))
  expect_match(src, 'textAreaInput("topic", "Topic / question", rows = 2, width = "100%", value = "",', fixed = TRUE)
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$flushReact()
    expect_match(paste(as.character(output$topic_banner$html)), "No debate topic yet", fixed = TRUE)
    h <- paste(as.character(output$dimensions_view$html))
    expect_match(h, "No dimensions yet", fixed = TRUE); expect_false(grepl("active_dimensions", h, fixed = TRUE))
    session$setInputs(active_dimensions = c("Ethics", "History"))                  # an old tick-box value, no plan
    expect_identical(dimensions_txt(), "")
    rv$plan <- list(dimensions = list(list(name = "Cost", importance = 0.8, why = "money")), experts = list())
    session$flushReact()
    expect_match(paste(as.character(output$dimensions_view$html)), "active_dimensions", fixed = TRUE)   # with a plan: its own
  })
})

test_that("the debate uses the CURRENT plan's dimensions; untick all means none; a loaded debate's ticks come back (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    dim <- function(n) list(name = n, importance = 0.5, why = n)
    rv$plan <- list(dimensions = list(dim("Cost"), dim("Equity")), experts = list()); session$flushReact()
    expect_identical(dimensions_txt(), "Cost, Equity"); expect_null(dims_active())   # the tab never opened: all of them
    invisible(output$dimensions_view)                                                # the tab draws its tick-boxes
    session$setInputs(active_dimensions = c("Cost", "Equity")); session$setInputs(active_dimensions = "Cost")
    expect_identical(dimensions_txt(), "Cost")
    # The Planner runs again: the old tick-boxes (still "Cost") do not count.
    rv$plan <- list(dimensions = list(dim("Safety"), dim("Speed")), experts = list()); session$flushReact()
    expect_identical(dimensions_txt(), "Safety, Speed")
    h <- paste(as.character(output$dimensions_view$html))                            # redrawn for the new plan: all ticked
    expect_equal(lengths(regmatches(h, gregexpr("checked=\"checked\"", h, fixed = TRUE))), 2)
    session$setInputs(active_dimensions = c("Safety", "Speed")); session$setInputs(active_dimensions = NULL)   # every box unticked
    expect_identical(dims_active(), character(0)); expect_identical(dimensions_txt(), "")
    # A loaded debate's ticks wait for the tab, and are drawn when it opens.
    dims_state$restore <- list(names = c("Safety", "Speed"), sel = "Speed")
    expect_identical(dimensions_txt(), "Speed")
    rv$plan <- list(dimensions = list(dim("Safety"), dim("Speed")), experts = list(), stamp = 1); session$flushReact()
    h <- paste(as.character(output$dimensions_view$html))
    expect_equal(lengths(regmatches(h, gregexpr("checked=\"checked\"", h, fixed = TRUE))), 1)
    expect_null(dims_state$restore)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "active_dimensions = dims_active(), models = models", fixed = TRUE)   # saved as used
})
