# Spoken announcements (R/speech.R). Nothing is ever heard: the process that
# would speak is replaced by a recorder, and the suite runs with DELIB_SPEAK=0.

decode_ps <- function(b64) {
  raw <- base64enc::base64decode(b64)
  iconv(list(raw), "UTF-16LE", "UTF-8")
}
# A recorder standing in for PowerShell: each "process" stays alive until released.
fake_speech <- function(env = parent.frame()) {
  rec <- new.env(); rec$said <- character(0); rec$alive <- FALSE
  old <- list(spawn = .speech$spawn, queue = .speech$queue, proc = .speech$proc, waiting = .speech$waiting)
  .speech$queue <- character(0); .speech$proc <- NULL; .speech$waiting <- FALSE
  .speech$spawn <- function(encoded) {
    rec$said <- c(rec$said, sub("^.*\\$s\\.Speak\\('(.*)'\\)$", "\\1", decode_ps(encoded))); rec$alive <- TRUE
    list(is_alive = function() rec$alive)
  }
  withr::local_envvar(DELIB_SPEAK = "1", .local_envir = env)
  withr::defer({ for (k in names(old)) assign(k, old[[k]], envir = .speech) }, envir = env)
  rec
}

test_that("any text reaches PowerShell intact and inert: encoded, quotes doubled, nothing expanded", {
  nasty <- "Idea \"X\" & `whoami` $(Get-Date) it's ‘odd’\nsecond line"
  script <- speech_script(nasty)
  expect_match(script, "$s.Speak('Idea \"X\" & `whoami` $(Get-Date) it''s ''odd'' second line')", fixed = TRUE)
  expect_equal(decode_ps(speech_command(nasty)), script)                   # what PowerShell receives
  expect_false(grepl("[\r\n]", script))
  expect_lte(nchar(speech_script(strrep("a", 1000))), nchar(speech_script("")) + SPEECH_MAX_CHARS)
})

test_that("speech is off in the suite and off when switched off; empty text is never spoken", {
  expect_identical(Sys.getenv("DELIB_SPEAK"), "0")
  expect_false(speech_available()); expect_false(speak_loudly("hello"))
  rec <- fake_speech()
  expect_false(speak_loudly("")); expect_false(speak_loudly(NA)); expect_length(rec$said, 0)
})

test_that("announcements are spoken one at a time, in order; a burst keeps only the latest few", {
  skip_if_not(identical(.Platform$OS.type, "windows"))
  rec <- fake_speech()
  expect_true(speak_loudly("Round 1 of 3 complete."))
  speak_loudly("Round 2 of 3 complete.")
  expect_equal(rec$said, "Round 1 of 3 complete.")                        # the second waits its turn
  # The queue checks again by itself (later, every 0.5 s). run_now() returns after
  # ANY due callback -- other tests may leave some -- so keep running until it moves.
  rec$alive <- FALSE; t0 <- Sys.time()
  while (length(rec$said) < 2 && difftime(Sys.time(), t0, units = "secs") < 5) later::run_now(0.2)
  expect_equal(rec$said, c("Round 1 of 3 complete.", "Round 2 of 3 complete."))
  for (k in 1:9) speak_loudly(paste("Item", k))                           # all wait: the voice is still busy
  rec$alive <- FALSE; .speech_next()
  expect_length(.speech$queue, SPEECH_MAX_QUEUE - 1)
  expect_equal(tail(rec$said, 1), paste("Item", 10 - SPEECH_MAX_QUEUE))
})

test_that("invention stages are recognised from progress messages; other jobs' messages are not", {
  expect_equal(inv_stage_of("Ideas: Engineer (grok), seat 1 of 6..."), "ideas")
  expect_equal(inv_stage_of("Cross-pollination: Analogist on mistral, seat 2 of 6..."), "cross")
  expect_equal(inv_stage_of("Merging duplicate ideas..."), "merge")
  expect_equal(inv_stage_of("Prior art: searching for idea 7 of 20 (IDEA-000007)..."), "prior_art")
  expect_equal(inv_stage_of("Votes: Engineer, seat 1 of 6..."), "votes")
  expect_equal(inv_stage_of("Judging claims 1-10 of 40"), ""); expect_equal(inv_stage_of(NULL), "")
  expect_true(all(c("ideas", "cross", "merge", "prior_art") %in% names(INV_STAGE_SPEECH)))
})

test_that("the app announces finished jobs, not cancelled ones, and stays quiet when switched off (testServer)", {
  e <- load_app_env()
  said <- character(0)
  assign("speak_loudly", function(text) { said <<- c(said, text); invisible(TRUE) }, envir = e)
  shiny::testServer(e$server, {
    session$setInputs(speak_stages = TRUE)
    job_finish("inv", list(label = "Brief drafting"), list(state = "done"))
    job_finish("inv", list(label = "Invention run"), list(state = "failed", error = "x"))
    job_finish("inv", list(label = "Manual combination"), list(state = "cancelled"))
    expect_equal(said, c("Brief drafting complete.", "Invention run failed."))
    session$setInputs(speak_stages = FALSE)
    job_finish("cae", list(label = "Methodology audit"), list(state = "done"))
    expect_length(said, 2)
  })
})
