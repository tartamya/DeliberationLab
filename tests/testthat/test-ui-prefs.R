# Which tabs are shown (R/ui_prefs.R). Preferences go to a temp folder in the
# suite (DELIB_PREFS_DIR, set in helper-app.R) -- never the project's prefs/.

test_that("the tab list matches the app's tabs exactly, and Home and Settings can never be hidden", {
  src <- paste(app_source_lines(APP), collapse = "\n")
  titles <- regmatches(src, gregexpr('(?m)^UI_PARTS\\$[a-z_]+ <- nav_panel\\(\\s*\\n\\s*"([^"]+)"', src, perl = TRUE))[[1]]   # ui/, one file per tab
  titles <- sub('^.*"([^"]+)"$', "\\1", titles)
  expect_equal(titles, APP_TABS)
  expect_true(all(ALWAYS_TABS %in% APP_TABS)); expect_false(any(ALWAYS_TABS %in% OPTIONAL_TABS))
  for (p in TAB_PRESETS) expect_true(all(p %in% OPTIONAL_TABS))
  expect_true(normalizePath(prefs_dir(), mustWork = FALSE) != normalizePath(file.path(APP, "prefs"), mustWork = FALSE))
})

test_that("the choice is saved and read back; a missing or broken file means every tab; odd names are dropped", {
  f <- tempfile(fileext = ".json")
  expect_equal(read_ui_prefs(f)$visible_tabs, OPTIONAL_TABS)                       # no file yet
  expect_true(write_ui_prefs(c("Invention", "Settings", "Nonsense", "Topic Finder"), f))
  expect_equal(read_ui_prefs(f)$visible_tabs, c("Topic Finder", "Invention"))       # tab order; extras dropped
  expect_true(write_ui_prefs(character(0), f))
  expect_equal(read_ui_prefs(f)$visible_tabs, character(0))                         # "show none" is kept, not reset
  writeLines("{ not json", f)
  expect_equal(read_ui_prefs(f)$visible_tabs, OPTIONAL_TABS)
  expect_false(write_ui_prefs("Invention", file.path(f, "cannot", "be", "here.json")))   # a write error never fails the app
})

test_that("the app hides the unchosen tabs at start, saves each change, and shows a hidden tab it moves to (testServer)", {
  write_ui_prefs(c("Invention", "Planner"))                                         # the saved choice before start
  e <- load_app_env()
  rec <- new.env(); rec$calls <- character(0)
  assign("nav_hide", function(id, target, ...) rec$calls <- c(rec$calls, paste("hide", target)), envir = e)
  assign("nav_show", function(id, target, ...) rec$calls <- c(rec$calls, paste("show", target)), envir = e)
  assign("nav_select", function(id, selected, ...) rec$calls <- c(rec$calls, paste("select", selected)), envir = e)
  shiny::testServer(e$server, {
    expect_true("hide Workbench" %in% rec$calls); expect_true("show Invention" %in% rec$calls)
    expect_false(any(grepl("Home|Settings", rec$calls)))                                # never touched
    # the browser first sends the checkboxes as they stand (the saved choice); the observer
    # skips that first value, as in the app, and reacts to the user's change after it
    session$setInputs(visible_tabs = c("Planner", "Invention"))
    rec$calls <- character(0)
    session$setInputs(visible_tabs = c("Workbench", "Consensus"))
    expect_true(all(c("show Workbench", "show Consensus", "hide Invention") %in% rec$calls))
    expect_equal(read_ui_prefs()$visible_tabs, c("Workbench", "Consensus"))       # remembered for the next start
    rec$calls <- character(0)
    go_tab("Participants")                                                          # hidden: shown, then selected
    expect_equal(rec$calls, c("show Participants", "select Participants"))
    rec$calls <- character(0); go_tab("Consensus")
    expect_equal(rec$calls, "select Consensus")                                         # already shown: just selected
  })
  unlink(prefs_file())
})
