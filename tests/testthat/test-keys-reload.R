# .secrets/keys.txt is re-read when it changes (app.R: refresh_api_keys). The
# app is pointed at a temporary keys file -- the real one is never read or written.

point_at_temp_keys <- function(e, lines) {
  f <- tempfile(fileext = ".txt"); writeLines(lines, f)
  assign("keys_txt", f, envir = e)
  assign("API_KEYS", list(), envir = e)
  e$KEYS_STATE$mtime <- NA; e$KEYS_STATE$version <- 0L; e$KEYS_STATE$previous <- list()
  e$KEYS_STATE$checked <- Sys.time() - 10
  f
}
bump <- function(f, lines) { writeLines(lines, f); Sys.setFileTime(f, Sys.time() + stats::runif(1, 5, 60)) }

test_that("a changed keys file is reloaded; unchanged, throttled or vanished, the keys stay", {
  e <- load_app_env()
  withr::local_envvar(ZAI_API_KEY = "", DEEPSEEK_API_KEY = "")
  f <- point_at_temp_keys(e, c("# test keys", "deepseek=ds-test"))
  expect_true(e$refresh_api_keys(force = TRUE))
  expect_equal(e$API_KEYS$deepseek, "ds-test"); expect_equal(e$KEYS_STATE$version, 1L)
  expect_false(e$refresh_api_keys(force = TRUE))                                  # same file time: nothing to do
  bump(f, c("deepseek=ds-test", "glm=glm-test.abc"))
  expect_false(e$refresh_api_keys())                                              # within 2 s of the last look
  e$KEYS_STATE$checked <- Sys.time() - 10
  expect_equal(e$resolve_api_key(e$CONFIG, "glm"), "glm-test.abc")                # picked up on the next key lookup
  expect_equal(e$KEYS_STATE$version, 2L); expect_null(e$KEYS_STATE$previous$glm)
  expect_true("glm" %in% e$available_providers(e$CONFIG))
  expect_false("glm" %in% e$available_providers(e$CONFIG, file_keys = e$KEYS_STATE$previous))
  unlink(f)                                                                       # e.g. an editor's save-and-rename
  expect_false(e$refresh_api_keys(force = TRUE)); expect_equal(e$API_KEYS$glm, "glm-test.abc")
})

test_that("the sidebar ticks a provider whose key appears and unticks one whose key goes (testServer)", {
  e <- load_app_env()
  withr::local_envvar(ZAI_API_KEY = "", DEEPSEEK_API_KEY = "", MISTRAL_API_KEY = "", OPENAI_API_KEY = "")
  f <- point_at_temp_keys(e, c("deepseek=ds-test", "mistral=mi-test"))
  e$refresh_api_keys(force = TRUE)
  rec <- new.env(); rec$selected <- list(); rec$notes <- character(0)
  assign("updateCheckboxGroupInput", function(session, inputId, ..., selected = NULL) {
    if (identical(inputId, "active_providers")) rec$selected[[length(rec$selected) + 1]] <- selected }, envir = e)
  assign("showNotification", function(ui, ...) { rec$notes <- c(rec$notes, as.character(ui)); invisible() }, envir = e)
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("deepseek", "mistral"))
    rev0 <- rv$keys_rev
    bump(f, c("deepseek=ds-test", "glm=glm-test.abc", "openai=oa-test"))   # glm and openai added, mistral removed
    e$KEYS_STATE$checked <- Sys.time() - 10
    session$elapse(3100)
    expect_equal(rv$keys_rev, rev0 + 1)
    sel <- rec$selected[[length(rec$selected)]]
    expect_true("glm" %in% sel); expect_true("deepseek" %in% sel)
    expect_false("mistral" %in% sel)                                        # its key is gone
    expect_false("openai" %in% sel)                                         # opt-in: never ticked automatically
    expect_true(any(grepl("Now available:[^.]*GLM \\(Z.ai\\)", rec$notes)))
    expect_true(any(grepl("No longer available: Mistral AI", rec$notes)))
    expect_true("glm" %in% inv_keyed())                                     # provider lists follow the reload
    # a key typed in Settings is not a file reload: no "Keys reloaded" notice
    n_before <- length(rec$notes)
    rv$ui_keys <- list(grok = "typed-key"); session$elapse(3100)
    expect_equal(sum(grepl("Keys reloaded", rec$notes[-seq_len(n_before)])), 0)
  })
})

test_that("an empty keys file (an editor mid-save) keeps the keys; the full file then reloads (review pass 2)", {
  e <- load_app_env()
  withr::local_envvar(ZAI_API_KEY = "", DEEPSEEK_API_KEY = "")
  f <- point_at_temp_keys(e, c("deepseek=ds-test", "glm=glm-test.abc"))
  expect_true(e$refresh_api_keys(force = TRUE)); v <- e$KEYS_STATE$version
  bump(f, character(0))                                                           # emptied, not yet rewritten
  expect_false(e$refresh_api_keys(force = TRUE))
  expect_equal(e$API_KEYS$glm, "glm-test.abc"); expect_equal(e$KEYS_STATE$version, v)
  bump(f, c("deepseek=ds-test", "glm=glm-test.abc", "openai=sk-test"))           # the save completes
  expect_true(e$refresh_api_keys(force = TRUE)); expect_equal(e$API_KEYS$openai, "sk-test")
})
