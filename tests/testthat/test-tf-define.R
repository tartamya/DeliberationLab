# "Define this problem": a Topic Finder issue sent to the Problem tab (the
# user's choice, 2026-12-26). The issue becomes the problem text; its case for
# and against and the checked source passage become the background; the
# definition records where it came from. No network.

TFD_ISSUE <- data.frame(rank = 3L, title = "Groundwater first?", proposition = "The city should fund groundwater recharge before any new reservoir.",
                        why = "Shortages recur every summer.", side_for = "Recharge is cheaper and faster.", side_against = "Aquifers may not hold enough.",
                        quote = "recharge projects cost a third of storage", quote_found = FALSE, stringsAsFactors = FALSE)

test_that("an issue becomes the problem text, its evidence the background, its source the origin", {
  x <- tf_issue_to_problem(TFD_ISSUE, "water_plan.pdf")
  expect_equal(x$text, "The city should fund groundwater recharge before any new reservoir.")
  expect_equal(strsplit(x$background, "\n")[[1]],
               c("Why it matters: Shortages recur every summer.", "Case for: Recharge is cheaper and faster.", "Case against: Aquifers may not hold enough.",
                 "From the source document (water_plan.pdf): \"recharge projects cost a third of storage\" [not located in the extracted text -- that is not evidence it is misquoted; check it by hand]"))
  expect_equal(x$origin$document, "water_plan.pdf"); expect_equal(x$origin$issue, "Groundwater first?"); expect_equal(x$origin$rank, 3L)
  expect_false(x$origin$quote_found)
  expect_equal(prob_origin_line(x$origin), "From the Topic Finder: issue 3, \u201cGroundwater first?\u201d, in water_plan.pdf.")
  # a saved topic: its own text and source
  bank <- data.frame(topic = "Should tariffs rise in dry years?", source = "tariffs.docx", why = "", side_for = "", side_against = "", quote = "", stringsAsFactors = FALSE)
  y <- tf_issue_to_problem(bank)
  expect_equal(y$text, "Should tariffs rise in dry years?"); expect_equal(y$background, ""); expect_equal(y$origin$document, "tariffs.docx")
  expect_match(prob_origin_line(y$origin), "^From the Topic Finder: \u201cShould tariffs rise in dry years\\?\u201d, in tariffs.docx\\.$")
  expect_null(tf_issue_to_problem(data.frame(title = "", stringsAsFactors = FALSE)))
  # the definition's report names its origin
  p <- prob_new(x$text, x$background); p$analysis <- list(statement = "s", flags = character(0), underlying_problem = "u", symptoms = list(),
                                                          scope = list(), assumptions = list(), criteria = list())
  p[["origin"]] <- x$origin
  expect_match(tryCatch(prob_html(p), error = function(e) ""), "From the Topic Finder: issue 3", fixed = TRUE)
})

test_that("the button fills the Problem tab and opens it; another problem there is replaced only after asking (testServer)", {
  e <- load_app_env()
  rec <- new.env(); rec$text <- list(); rec$tabs <- character(0); rec$modal <- 0L
  assign("updateTextAreaInput", function(session, inputId, label = NULL, value = NULL, ...) { rec$text[[inputId]] <- value; invisible() }, envir = e)
  assign("showModal", function(ui, ...) { rec$modal <- rec$modal + 1L; invisible() }, envir = e)
  withr::defer({ rm("updateTextAreaInput", envir = e); rm("showModal", envir = e) })
  shiny::testServer(e$server, {
    session$setInputs(prob_text = "", prob_background = "")
    n0 <- length(rv$run_log)
    session$setInputs(tf_define = 1)                                               # nothing extracted yet
    expect_true(any(grepl("^Not done -- Extract the debatable issues first", vapply(rv$run_log, `[[`, "", "msg")))); rec$modal <- 0L
    tf$issues <- TFD_ISSUE; tf$doc_name <- "water_plan.pdf"
    session$setInputs(tf_issues_rows_selected = 1, tf_define = 2)
    expect_equal(rec$text$prob_text, TFD_ISSUE$proposition)
    expect_match(rec$text$prob_background, "Case against: Aquifers may not hold enough.", fixed = TRUE)
    expect_equal(rv$prob_origin$document, "water_plan.pdf"); expect_equal(rv$prob_origin$text, TFD_ISSUE$proposition)
    expect_equal(rec$modal, 0L)
    session$setInputs(prob_text = TFD_ISSUE$proposition); session$flushReact()
    expect_match(paste(as.character(output$prob_origin_note$html)), "From the Topic Finder: issue 3", fixed = TRUE)
    session$setInputs(prob_text = "Something I typed myself"); session$flushReact()
    expect_false(any(grepl("Topic Finder", as.character(output$prob_origin_note$html), fixed = TRUE)))   # edited away: no claim
    # another problem on the tab: ask first
    rec$text <- list()
    session$setInputs(tf_define = 3)
    expect_equal(rec$modal, 1L); expect_null(rec$text$prob_text)                  # nothing replaced yet
    session$setInputs(tf_define_confirm = 1)
    expect_equal(rec$text$prob_text, TFD_ISSUE$proposition)
    # a saved definition opened later still says where it came from
    rv$prob_origin <- NULL; p <- prob_new("Loaded problem"); p[["origin"]] <- list(source = "Topic Finder", issue = "Loaded issue", document = "old.pdf")
    rv$prob <- p; session$setInputs(prob_text = "Loaded problem"); session$flushReact()
    expect_match(paste(as.character(output$prob_origin_note$html)), "Loaded issue", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'actionButton("tf_define", "Define this problem"', fixed = TRUE)
  expect_match(src, 'actionButton("tf_define_bank", "Define this problem"', fixed = TRUE)
  expect_match(src, 'p[["origin"]] <- rv$prob_origin[setdiff(names(rv$prob_origin), "text")]', fixed = TRUE)   # the analysis keeps it
  expect_match(src, "p[[\"origin\"]] <- p[[\"origin\"]] %||% old[[\"origin\"]]", fixed = TRUE)
})
