# A clean slate for a new problem (the user's request, 2026-12-28): "Start a
# new problem" clears everything worked out for the current problem, and a
# different problem brought from the Topic Finder or the Problem tab offers it.

fs_bank <- function() {
  f <- tempfile(fileext = ".json")
  jsonlite::write_json(data.frame(topic = "Should the city cap groundwater pumping?", title = "Groundwater", why = "Wells are drying",
                                  stringsAsFactors = FALSE), f, auto_unbox = TRUE)
  load_topic_bank(f)
}
fs_fill <- function(rv) {        # a finished debate on the old problem
  rv$plan <- list(dimensions = list(list(name = "Cost", importance = 0.8, why = "")), experts = list(), topic_planned = "Should the city meter household water?")
  rv$history <- fake_history(2, c("Economist", "Engineer"))
  rv$kg <- list(nodes = data.frame(id = "c1", label = "Metering cuts demand.", type = "Claim", round = 1L, stringsAsFactors = FALSE),
                edges = data.frame(from = character(0), to = character(0), relation = character(0), round = integer(0), stringsAsFactors = FALSE))
  rv$consensus <- list(consensus = "c")
  rv$cae <- register_claim(cae_new("D1", topic = "Water?"), new_claim("Metering cut demand by 18% in Pune.", "Economist", 1, "EMPIRICAL", 0.9, "CRITICAL"))
  r <- rca_add_effect(rca_new("Should the city meter household water?", "D1"), rca_effect("Bills rose in the metered wards.", origin = "added")); attr(r, "id") <- NULL
  rv$rca <- r
  rv$prob <- prob_new("Water supply fails in dry years.")
  rv$debate_id <- "debate-old"; rv$work_topic <- "Should the city meter household water?"
  rv$saved_as <- "Water_meter"; rv$saved_at <- Sys.time() - 3600
  rv$usage_log <- list(list(cost = 0.01))
}

test_that("Home's 'Start a new problem' asks first, then clears the problem's work and keeps the settings", {
  e <- load_app_env()
  expect_match(as.character(e$ui), "id=\"fresh_open\"", fixed = TRUE)
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?", mode = "Oxford")
    fs_fill(rv); tf$bank <- fs_bank(); session$flushReact()
    m <- paste(as.character(fresh_modal()), collapse = "")
    for (x in c("Start a new problem?", "the transcript (4 turns)", "the claim register (1 claim)", "the root cause analysis (1 effect)",
                "the problem definition (Problem tab)", "Last saved as 'Water_meter'", "Save it, then start afresh", "Kept: your settings"))
      expect_match(m, x, fixed = TRUE)
    session$setInputs(fresh_open = 1)                       # the dialog: nothing cleared yet
    expect_length(rv$history, 4)
    tok <- rv$debate_token
    session$setInputs(fresh_go = 1)
    expect_null(rv$plan); expect_length(rv$history, 0); expect_equal(NROW(rv$kg$nodes), 0); expect_null(rv$consensus)
    expect_null(rv$cae); expect_null(rv$rca); expect_null(rv$prob); expect_length(rv$usage_log, 0)
    expect_null(rv$debate_id); expect_null(rv$saved_as); expect_null(rv$work_topic); expect_false(rv$roster_ready)
    expect_gt(rv$debate_token, tok)                          # late job results are discarded
    expect_equal(nrow(tf$bank), 1)                           # the Topic Finder's topics are kept
    expect_equal(input$mode, "Oxford")                       # settings untouched
    expect_true(any(grepl("^Started a new problem: the work on", vapply(rv$run_log, `[[`, "", "msg"))))
    expect_length(fresh_items(), 0)
  })
})

test_that("nothing is cleared while a deliberation runs", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    fs_fill(rv); rv$running <- TRUE; session$flushReact()
    session$setInputs(fresh_go = 1)
    expect_length(rv$history, 4); expect_false(is.null(rv$cae))
  })
})

test_that("a different problem from the Topic Finder offers a clean slate: keep, or start afresh", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(topic = "Should the city meter household water?")
    fs_fill(rv); tf$bank <- fs_bank(); session$flushReact()
    session$setInputs(tf_bank_rows_selected = 1, tf_use = 1)
    expect_true(is.function(fresh_ctx$then))                 # asked first
    expect_null(rv$topic_source)
    session$setInputs(fresh_keep = 1)                        # keep the old work: the topic comes in, the work stays
    expect_equal(rv$topic_source$source, "topic_finder"); expect_length(rv$history, 4)
    expect_equal(rv$work_topic, "Should the city cap groundwater pumping?")   # and now counts as this problem's
    session$setInputs(tf_use = 2); expect_null(fresh_ctx$then)                # the same problem again: no question
    fs_fill(rv); rv$topic_source <- NULL
    session$setInputs(tf_use = 3); expect_true(is.function(fresh_ctx$then))
    session$setInputs(fresh_go = 1)                          # start afresh: cleared, then the topic comes in
    expect_length(rv$history, 0); expect_null(rv$cae)
    expect_equal(rv$topic_source$text, "Should the city cap groundwater pumping?")
  })
})

test_that("the Problem tab's new definition survives the clean slate it offers", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    fs_fill(rv)
    p <- prob_new("Wells in the eastern wards dry up each summer.")
    p$analysis <- list(statement = "Groundwater in the eastern wards falls below the pumps each May-June.")
    rv$prob <- p; session$flushReact()
    m <- paste(as.character(fresh_modal(incoming = "x", keep_prob = TRUE)), collapse = "")
    expect_false(grepl("the problem definition (Problem tab)", m, fixed = TRUE))
    expect_match(m, "Keep the old work", fixed = TRUE)
    fresh_ctx$keep_prob <- TRUE; fresh_ctx$then <- function() NULL
    session$setInputs(fresh_go = 1)
    expect_length(rv$history, 0); expect_null(rv$rca)
    expect_equal(rv$prob$original, "Wells in the eastern wards dry up each summer.")   # kept
  })
})

test_that("the Planner flags a new topic typed while the tabs hold the old one's work", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    fs_fill(rv); session$setInputs(topic = "Should the city meter household water?")
    expect_null(output$fresh_hint$html %||% NULL)
    session$setInputs(topic = "Should the city cap groundwater pumping?")
    h <- paste(as.character(output$fresh_hint$html), collapse = "")
    expect_match(h, "still hold the work on \u201cShould the city meter household water?\u201d", fixed = TRUE)
    expect_match(h, "fresh_open_planner", fixed = TRUE)
  })
})

test_that("work not yet tied to a problem (Problem tab symptoms in Root Cause) brings no question", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    r <- rca_add_effect(rca_new("", ""), rca_effect("Vaccines discarded", origin = "added")); attr(r, "id") <- NULL
    rv$rca <- r; session$flushReact()
    called <- FALSE
    fresh_offer("Rural centres lose doses.", function() called <<- TRUE)
    expect_true(called); expect_null(fresh_ctx$then); expect_false(is.null(rv$rca))
  })
})
