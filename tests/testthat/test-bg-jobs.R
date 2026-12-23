# Background jobs (R/bg_jobs.R): long AI work in a separate R process. One test
# starts a REAL child process (no API call: the self-test task); the rest run
# in-process (DELIB_BG_SYNC=1, set by the helper).

test_that("secrets become markers in the arguments and come back only from the environment", {
  k <- bg_keys("PRIMARY-KEY", list(list(provider = "mistral", key = "FB-KEY")))
  expect_s3_class(k$api_key, "bg_secret"); expect_s3_class(k$fallbacks[[1]]$key, "bg_secret")
  expect_equal(unname(k$secrets), c("PRIMARY-KEY", "FB-KEY"))
  withr::local_envvar(DELIB_BGKEY_PRIMARY = "PRIMARY-KEY", DELIB_BGKEY_FB_MISTRAL = "FB-KEY")
  r <- .bg_resolve(list(api_key = k$api_key, fallbacks = k$fallbacks, other = 1, df = data.frame(a = 1)))
  expect_equal(r$api_key, "PRIMARY-KEY"); expect_equal(r$fallbacks[[1]]$key, "FB-KEY"); expect_equal(r$other, 1)
})

test_that("an in-process job runs, resolves its secret, and cleans up its folder", {
  job <- bg_start("bg_selftest", list(x = 7, secret = bg_secret("t")), secrets = c(t = "s3cret-value"), app_dir = APP)
  st <- bg_status(job)
  expect_equal(st$state, "done"); expect_equal(st$result$x, 7); expect_true(st$result$secret_ok)
  expect_equal(Sys.getenv("DELIB_BGKEY_T"), "")                            # the secret was not left in this process
  dec <- memDecompress(readBin(file.path(job$dir, "args.rds"), "raw", 1e6), "gzip", asChar = FALSE)
  expect_length(grepRaw(charToRaw("s3cret-value"), dec, fixed = TRUE), 0)
  bg_cleanup(job); expect_false(dir.exists(job$dir))
  assign("bg_fail_task", function(progress) stop("boom"), envir = globalenv())
  withr::defer(rm("bg_fail_task", envir = globalenv()))
  bad <- bg_start("bg_fail_task", list(), app_dir = APP)
  expect_equal(bg_status(bad)$state, "failed"); expect_match(bg_status(bad)$error, "boom")
})

test_that("a REAL background process loads the app, gets its secret from the environment, and reports back", {
  withr::local_envvar(DELIB_BG_SYNC = NA)
  job <- bg_start("bg_selftest", list(x = 42, secret = bg_secret("t")), secrets = c(t = "s3cret-value"), app_dir = APP)
  withr::defer({ bg_cancel(job); bg_cleanup(job) })
  expect_false(is.null(job$proc))
  raw <- readBin(file.path(job$dir, "args.rds"), "raw", 1e6)
  dec <- memDecompress(raw, "gzip", asChar = FALSE)
  expect_length(grepRaw(charToRaw("s3cret-value"), dec, fixed = TRUE), 0)          # the key is never on disk
  expect_gt(length(grepRaw(charToRaw("bg_secret"), dec, fixed = TRUE)), 0)          # only the marker is
  for (i in 1:120) { st <- bg_status(job); if (!identical(st$state, "running")) break; Sys.sleep(0.5) }
  expect_equal(st$state, "done")
  expect_equal(st$result$x, 42); expect_true(st$result$secret_ok); expect_true(st$result$modules_loaded)
  expect_equal(normalizePath(st$result$app_dir), normalizePath(APP))
})

test_that("a cancelled real job stops its process", {
  withr::local_envvar(DELIB_BG_SYNC = NA)
  job <- bg_start("bg_selftest", list(x = 1), app_dir = APP)
  bg_cancel(job); Sys.sleep(0.5)
  expect_false(job$proc$is_alive())
  bg_cleanup(job)
})

test_that("Topic Finder runs as a job and its result is applied (testServer, in-process)", {
  e <- load_app_env()
  orig <- get("llm_json", envir = e)
  issues <- list(issues = list(list(rank = 1, importance = 90, proposition = "Should X be done?", title = "X",
                                    why = "w", side_for = "f", side_against = "a", quote = "")))
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    sys <- messages[[1]]$content
    parsed <- if (grepl("debate structure|STRUCTURE", sys)) list(structures = list()) else c(issues, list(document_summary = "s"))
    list(ok = TRUE, parsed = parsed, provider = provider_id, model = "m", usage = list())
  }, envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    session$setInputs(tf_provider = "deepseek", tf_model = "deepseek-chat", tf_fallback = FALSE, tf_shape = "list",
                      tf_n = "10", tf_deep = FALSE, tf_focus = "", language = "", use_cache = FALSE)
    tf$doc <- list(ok = TRUE, text = "Should X be done? Some text about X.", chars = 36); tf$doc_name <- "doc.txt"
    session$setInputs(tf_extract = 1)
    expect_false(is.null(tf$issues)); expect_equal(nrow(tf$issues), 1L)
    expect_false(job_running("tf"))
    expect_true("topic extraction" %in% usage_read()$call_type)                # its own record in the ledger, not the debate's meter
  })
})
