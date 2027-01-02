# Static integrity of the source tree and the config files. These are the
# cheapest tests in the suite and have caught the most: a duplicate input id,
# an output rendered but never placed, and the `max = 8,192` thousands-comma
# that silently made the token slider's range run 256..8.

test_that("every R file parses", {
  files <- c(app_code_files(APP), list.files(file.path(APP, "R"), "[.]R$", full.names = TRUE))
  expect_gt(length(files), 5)
  for (f in files) expect_no_error(parse(f), message = paste("parse failed:", basename(f)))
})

test_that("no duplicate Shiny input ids", {
  ui <- paste(app_source_lines(APP), collapse = "\n")
  ids <- gsub('"', '', regmatches(ui,
    gregexpr('(?<!modalButton\\()(?<=(Input|Button|Panel)\\()"[a-zA-Z0-9_]+"', ui, perl = TRUE))[[1]])   # modalButton takes a label, not an id
  dup <- names(which(table(ids) > 1))
  expect_equal(dup, character(0),
               info = paste("duplicate input ids:", paste(dup, collapse = ", ")))
})

test_that("every rendered output is placed, and every placed output is rendered", {
  lines <- app_source_lines(APP)
  ui <- paste(lines, collapse = "\n")
  rendered <- unique(gsub('.*output\\$([a-zA-Z0-9_]+).*', '\\1',
                          grep("output\\$[a-zA-Z0-9_]+\\s*<-", lines, value = TRUE)))
  placers <- paste0("(uiOutput|textOutput|verbatimTextOutput|plotOutput|DTOutput|tableOutput|",
                    "plotlyOutput|visNetworkOutput|imageOutput|downloadButton)")
  placed <- unique(gsub('"', '', regmatches(ui,
    gregexpr(paste0('(?<=', placers, '\\()"[a-zA-Z0-9_]+"'), ui, perl = TRUE))[[1]]))
  expect_equal(setdiff(rendered, placed), character(0),
               info = "rendered but never placed in the UI")
  expect_equal(setdiff(placed, rendered), character(0),
               info = "placed in the UI but never rendered")
})

test_that("no numeric literal carries a thousands comma", {
  # `max = 8,192` is two arguments in R: max = 8 and a stray positional 192
  # that lands on `round`. It produced an inverted slider range (min 256 >
  # max 8) and a budget of 256 tokens, which starved every reasoning model.
  files <- c(app_code_files(APP), list.files(file.path(APP, "R"), "[.]R$", full.names = TRUE))
  offenders <- character(0)
  for (f in files) {
    ln <- readLines(f, warn = FALSE)
    ln <- ln[!grepl("^\\s*#", ln)]                      # skip comment lines
    hit <- grep("[=(,]\\s*[0-9]+,[0-9]{3}\\b", ln, value = TRUE)
    if (length(hit)) offenders <- c(offenders, paste0(basename(f), ": ", trimws(hit)))
  }
  expect_equal(offenders, character(0),
               info = paste(offenders, collapse = " | "))
})

test_that("every config JSON is valid and non-empty", {
  js <- list.files(file.path(APP, "config"), "[.]json$", full.names = TRUE)
  expect_gt(length(js), 10)
  for (f in js) {
    parsed <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
    expect_false(is.null(parsed), info = paste("invalid JSON:", basename(f)))
    expect_gt(length(parsed), 0)
  }
})

test_that("no function is defined twice across the source tree", {
  defs <- list()
  files <- c(app_code_files(APP), list.files(file.path(APP, "R"), "[.]R$", full.names = TRUE))
  for (f in files) {
    ln <- readLines(f, warn = FALSE)
    ln <- ln[!grepl("^\\s*#", ln)]                      # comment banners are not definitions
    for (h in grep("^[._A-Za-z][._A-Za-z0-9]*\\s*<-\\s*function", ln, value = TRUE)) {
      nm <- sub("\\s*<-\\s*function.*", "", h)
      defs[[nm]] <- c(defs[[nm]], basename(f))
    }
  }
  dups <- Filter(function(x) length(x) > 1, defs)
  expect_equal(names(dups), character(0),
               info = paste(names(dups), collapse = ", "))
})

test_that("the app's files: one module list, every interface part placed", {
  # R/app_files.R is the one list of modules (the app and the suite both use it).
  mods <- setdiff(list.files(file.path(APP, "R"), "[.]R$"), "app_files.R")
  expect_setequal(APP_MODULES, mods)
  expect_false(anyDuplicated(APP_MODULES) > 0)
  # The background processes' own lists name only modules that exist.
  expect_equal(setdiff(BG_MODULES, APP_MODULES), character(0))
  expect_equal(setdiff(WB_MODULES, APP_MODULES), character(0))
  # Each ui/ file adds one part to the page; app.R places every one of them.
  ui_files <- app_ui_files(APP)
  expect_gt(length(ui_files), 10)
  parts <- vapply(ui_files, function(f) {
    hit <- grep("^UI_PARTS\\$[a-z_]+ <- ", readLines(f, warn = FALSE), value = TRUE)
    expect_length(hit, 1)
    sub("^UI_PARTS\\$([a-z_]+) <- .*$", "\\1", hit[1])
  }, "")
  app <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  for (p in setdiff(parts, c("header", "sidebar"))) expect_match(app, sprintf('"%s"', p), fixed = TRUE, info = p)
  # The server parts run in file order: numbered, so the order is the name order.
  srv <- basename(app_server_files(APP))
  expect_gt(length(srv), 10)
  expect_true(all(grepl("^[0-9]{2}_[a-z_]+\\.R$", srv)))
})

test_that("the settings snapshot finds each input's tab in ui/", {
  m <- snapshot_tab_map(app_ui_lines(APP), APP_TABS)
  expect_equal(m[["active_providers"]], "Sidebar")
  expect_equal(m[["run_discussion"]], "Sidebar")
  expect_equal(m[["hr_names"]], "Consensus > Methods")
  expect_equal(m[["rca_paste"]], "Root Cause")
  expect_true(all(APP_TABS %in% c(unique(sub(" >.*$", "", m)), "Home")))
})
