# The installed desktop build stops itself once the last browser tab has been
# closed for a while, never while a background job runs (R/desktop.R).
# Off unless option delib.exit_when_idle is set (only packaging/launch.R sets it).

fake_session <- function() {
  s <- new.env(); s$ended <- list()
  s$onSessionEnded <- function(f) s$ended[[length(s$ended) + 1]] <- f
  s$close <- function() for (f in s$ended) f()
  s
}
reset_desktop <- function() { .DESKTOP$sessions <- 0L; .DESKTOP$pending <- FALSE; .DESKTOP$closed <- NULL }

test_that("off unless the launcher sets the option: run_local.R and the tests never stop", {
  reset_desktop()
  withr::local_options(delib.exit_when_idle = NULL)
  expect_null(desktop_idle_seconds())
  s <- fake_session()
  expect_false(desktop_watch(s))
  expect_length(s$ended, 0); expect_equal(.DESKTOP$sessions, 0L)
  withr::local_options(delib.exit_when_idle = 90)
  expect_equal(desktop_idle_seconds(), 90)
})

test_that("the last tab closing schedules a check; a reopened tab cancels the stop", {
  reset_desktop()
  queue <- list(); sched <- function(f, s) queue[[length(queue) + 1]] <<- list(f = f, s = s)
  stopped <- 0L
  a <- fake_session(); b <- fake_session()
  desktop_watch(a, after = 90, schedule = sched, stop = function() stopped <<- stopped + 1L, busy = function() 0L)
  desktop_watch(b, after = 90, schedule = sched, stop = function() stopped <<- stopped + 1L, busy = function() 0L)
  a$close(); expect_length(queue, 0)                     # one tab still open
  b$close(); expect_length(queue, 1); expect_equal(queue[[1]]$s, 90)
  c2 <- fake_session(); desktop_watch(c2, after = 90, schedule = sched)   # the page was reloaded
  queue[[1]]$f(); expect_equal(stopped, 0L)              # in use again: no stop
})

test_that("with no tab and no job the app stops; a running job postpones it", {
  reset_desktop()
  queue <- list(); sched <- function(f, s) queue[[length(queue) + 1]] <<- f
  stopped <- 0L; jobs <- 1L
  s <- fake_session()
  desktop_watch(s, after = 60, schedule = sched, stop = function() stopped <<- stopped + 1L, busy = function() jobs)
  s$close(); expect_length(queue, 1)
  .DESKTOP$closed <- Sys.time() - 61                                 # the wait has passed
  queue[[1]](); expect_equal(stopped, 0L); expect_length(queue, 2)   # a job runs: look again later
  jobs <- 0L
  queue[[2]](); expect_equal(stopped, 1L)                            # job done, no tab: stop
})

test_that("the app server calls desktop_watch and the launcher enables it", {
  src <- paste(app_source_lines(APP), collapse = "\n")
  expect_match(src, "desktop_watch(session)", fixed = TRUE)
  expect_true("desktop.R" %in% APP_MODULES)                  # the module list, R/app_files.R
  lr <- paste(readLines(file.path(APP, "packaging", "launch.R"), warn = FALSE), collapse = "\n")
  expect_match(lr, "delib.exit_when_idle", fixed = TRUE)
  expect_match(lr, ".libPaths(c(lib_dir, .Library))", fixed = TRUE)   # bundled packages only
  expect_type(desktop_busy_children(), "integer")
})

test_that("the installer build whitelists the app and leaves runtime folders out", {
  b <- paste(readLines(file.path(APP, "packaging", "build_installer.R"), warn = FALSE), collapse = "\n")
  for (d in c("app/.secrets", "app/sessions", "app/usage", "run")) expect_match(b, d, fixed = TRUE)
  expect_match(b, "key_re", fixed = TRUE)
  iss <- paste(readLines(file.path(APP, "packaging", "installer.iss"), warn = FALSE), collapse = "\n")
  expect_match(iss, "PrivilegesRequired=lowest", fixed = TRUE)
  expect_match(iss, "{#RuntimeExcludes}", fixed = TRUE)
  expect_match(iss, "roles.json\"; DestDir: \"{app}\\app\\config\"; Flags: onlyifdoesntexist", fixed = TRUE)
})

test_that("only R processes count as jobs: the PDF export's headless browser does not keep the app alive", {
  expect_equal(desktop_job_names(c("Rterm.exe", "R.exe", "Rscript.exe", "msedge.exe", "chrome.exe", "conhost.exe")),
               c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(desktop_job_names(character(0)), logical(0))
})

test_that("a tab reopened and closed again: the stop waits the full time from the last close", {
  reset_desktop()
  queue <- list(); sched <- function(f, s) queue[[length(queue) + 1]] <<- list(f = f, s = s)
  stopped <- 0L
  a <- fake_session()
  desktop_watch(a, after = 90, schedule = sched, stop = function() stopped <<- stopped + 1L, busy = function() 0L)
  a$close(); expect_length(queue, 1)
  b <- fake_session(); desktop_watch(b, after = 90, schedule = sched, stop = function() stopped <<- stopped + 1L, busy = function() 0L)
  b$close()                                                          # closed again; the first check is still pending
  .DESKTOP$closed <- Sys.time() - 30                                 # ... 30 s ago
  queue[[1]]$f(); expect_equal(stopped, 0L)                          # not yet: about 60 s left
  expect_length(queue, 2); expect_gt(queue[[2]]$s, 55); expect_lt(queue[[2]]$s, 61)
  .DESKTOP$closed <- Sys.time() - 91
  queue[[2]]$f(); expect_equal(stopped, 1L)
})
