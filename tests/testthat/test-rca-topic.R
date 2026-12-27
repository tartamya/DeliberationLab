# The Root Cause tab's own copy of the Topic / question (the user's request,
# 2026-12-27): copied in whenever root cause work starts, editable by hand, and
# a hand-typed wording is kept until "Use it here".

rt_add_effect <- function(session, text, n) {   # Add an effect, then Save it
  session$setInputs(rca_add = n)
  session$setInputs(rca_ed_statement = text, rca_ed_kind = names(RCA_KINDS)[1], rca_ed_severity = RCA_SEVERITIES[1],
                    rca_ed_facts = "", rca_ed_save = n)
}

test_that("the Root Cause tab has its own Topic / question box", {
  e <- load_app_env()
  html <- as.character(e$ui)
  expect_match(html, "id=\"rca_topic\"", fixed = TRUE)
  expect_match(html, "Topic / question for this analysis", fixed = TRUE)
})

test_that("root cause work copies the topic in; a typed wording is kept; 'Use it here' copies it again (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?")
    rv$history <- fake_history(1, c("Economist", "Skeptic")); session$flushReact()
    expect_equal(rca_topic_now(), "Should the city meter household water?")          # empty box: the topic itself
    # Add an effect: copied in, and onto the analysis.
    rt_add_effect(session, "Bills rose in the metered wards.", 1)
    expect_equal(rv$rca_topic, "Should the city meter household water?")
    expect_equal(rv$rca$topic, "Should the city meter household water?")
    expect_false(isTRUE(rv$rca_topic_manual))
    # The topic changes; the next start copies the new one.
    session$setInputs(topic = "Should the city meter water in slums?")
    rt_add_effect(session, "Meters fail early in hard water.", 2)
    expect_equal(rv$rca_topic, "Should the city meter water in slums?")
    expect_equal(rv$rca$topic, "Should the city meter water in slums?")
    # Typed by hand: kept when work starts again, used by the AI calls.
    session$setInputs(rca_topic = "Why do household meters fail early in hard-water wards?")
    expect_true(rv$rca_topic_manual)
    rt_add_effect(session, "Readings stop after two years.", 3)
    expect_length(rv$rca$effects, 3)
    expect_equal(rv$rca_topic, "Why do household meters fail early in hard-water wards?")
    expect_equal(rv$rca$topic, "Why do household meters fail early in hard-water wards?")
    expect_equal(rca_state_now()$topic, "Why do household meters fail early in hard-water wards?")
    expect_match(paste(as.character(output$rca_topic_note), collapse = ""), "Your own wording")
    expect_match(paste(as.character(output$rca_topic_note), collapse = ""), "\u201cShould the city meter water in slums?\u201d", fixed = TRUE)
    # Saved with the debate.
    expect_equal(session_state()$rca$topic, "Why do household meters fail early in hard-water wards?")
    # "Use it here": back to the Planner's topic.
    session$setInputs(rca_topic_copy = 1)
    expect_equal(rv$rca_topic, "Should the city meter water in slums?")
    expect_false(isTRUE(rv$rca_topic_manual))
    expect_equal(rv$rca$topic, "Should the city meter water in slums?")
    expect_match(paste(as.character(output$rca_topic_note), collapse = ""), "Same as the Topic / question")
    # Cleared by hand: the topic itself is used.
    session$setInputs(rca_topic = "")
    expect_equal(rca_topic_now(), "Should the city meter water in slums?")
    # Its own wording with the Planner's topic emptied: the note says so.
    session$setInputs(rca_topic = "Why do meters fail early?", topic = "")
    expect_match(paste(as.character(output$rca_topic_note), collapse = ""), "on the Planner tab is empty", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl("rca_report_html(rv$rca)", src, fixed = TRUE))   # every report is headed by the tab's own topic
})

test_that("a saved debate brings back the analysis's own topic (testServer)", {
  e <- load_app_env()
  nm <- "ZZTestRcaTopic"
  paths <- file.path(e$sessions_dir(), paste0(nm, c(".rds", ".meta.json")))
  withr::defer(unlink(paths))
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?")
    rv$history <- fake_history(1, c("Economist", "Skeptic")); session$flushReact()
    rt_add_effect(session, "Bills rose in the metered wards.", 1)
    session$setInputs(rca_topic = "Why do meters fail early?")
    do_save_session(nm)
  })
  shiny::testServer(e$server, {
    session$setInputs(topic = "Something else")
    session$setInputs(sessions_table_rows_selected = which(sessions_meta()$name == nm))
    do_load_session()
    expect_equal(rv$rca_topic, "Why do meters fail early?")
    expect_true(rv$rca_topic_manual)                                                  # differs from the debate's topic
    expect_equal(rv$rca$topic, "Why do meters fail early?")
  })
})
