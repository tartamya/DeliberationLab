# The settings snapshot (R/settings_snapshot.R; the user's request, 2026-12-25):
# every setting of every tab as text, for diagnosing a debate project. Never a
# key or an email address.

test_that("each input is placed on its tab, read from the interface", {
  m <- snapshot_tab_map(readLines(file.path(APP, "app.R"), warn = FALSE), APP_TABS)
  expect_true(any(startsWith(unname(m), "Consensus > ")))                                  # sub-tabs under their tab
  expect_equal(m[["n_rounds"]], "Sidebar"); expect_equal(m[["objective"]], "Sidebar")
  expect_equal(m[["topic"]], "Planner"); expect_equal(m[["prob_text"]], "Problem")
  expect_equal(m[["rca_find_provider"]], "Root Cause"); expect_equal(m[["inv_problem"]], "Invention")
  expect_equal(m[["keys_remember"]], "Settings"); expect_equal(m[["wb_problem"]], "Workbench")
  expect_false("Cancel" %in% names(m))                                                    # modalButton takes a label
  expect_equal(.snap_tab_for("prob_ans_3", m), "Problem")                                 # drawn while running: by its prefix
  expect_equal(.snap_tab_for("key_deepseek", m), "Settings"); expect_equal(.snap_tab_for("model_glm", m), "Debate Setup")
  expect_equal(.snap_tab_for("zzz", m), "Other")
})

test_that("values are written readably, and secrets never", {
  expect_equal(snapshot_value("key_deepseek", "sk-very-secret"), "(set -- not written)")
  expect_equal(snapshot_value("key_openai", ""), "(empty)")
  expect_equal(snapshot_value("keys_remembered", '{"deepseek":"sk-x"}'), "(set -- not written)")
  expect_equal(snapshot_value("cae_crossref_email", "me@example.org"), "(set -- not written)")
  expect_equal(snapshot_value("x", NULL), "(none)"); expect_equal(snapshot_value("x", TRUE), "yes")
  expect_equal(snapshot_value("x", c("grok", "glm")), "grok, glm"); expect_equal(snapshot_value("x", 2L), "2")
  expect_match(snapshot_value("x", "line one\nline two"), "\n      | line one\n      | line two", fixed = TRUE)
  expect_match(snapshot_value("x", strrep("a", 5000)), "more characters]", fixed = TRUE)
  expect_equal(snapshot_value("tf_file", data.frame(name = "report.pdf", datapath = "C:/tmp/x")), "(file chosen: report.pdf)")
})

test_that("the text: tabs in order, internal state and button clicks left out, extra sections", {
  btn <- structure(3L, class = c("integer", "shinyActionButtonValue"))
  vals <- list(n_rounds = 2, topic = "Cold chains", rca_table_rows_selected = 1:2, run_planner = btn,
               key_glm = "sk-zzz", prob_ans_1 = "Twice a week", mystery = "?")
  map <- c(n_rounds = "Sidebar", topic = "Planner", prob_text = "Problem", run_planner = "Planner")
  t <- snapshot_text(vals, map, tabs = c("Home", "Problem", "Planner"), sections = list(Plan = "panel five_role"), header = "Written: now")
  expect_match(t, "== Sidebar ==\n  n_rounds: 2", fixed = TRUE)
  expect_lt(regexpr("== Problem ==", t), regexpr("== Planner ==", t))                       # the app's tab order
  expect_match(t, "prob_ans_1: Twice a week", fixed = TRUE); expect_match(t, "== Other ==\n  mystery: ?", fixed = TRUE)
  expect_false(grepl("rows_selected|run_planner|sk-zzz", t)); expect_match(t, "key_glm: (set -- not written)", fixed = TRUE)
  expect_match(t, "== Plan ==\n  panel five_role", fixed = TRUE); expect_match(t, "Written: now", fixed = TRUE)
})

test_that("the app's snapshot covers every tab and what they do not show -- never a key", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(n_rounds = 2, topic = "Cold chains", key_deepseek = "sk-typed-secret-123", cae_crossref_email = "me@example.org",
                      prob_text = "Clinics lose vaccines", rca_find_provider = "mistral")
    rv$ui_keys <- list(deepseek = "sk-typed-secret-123")
    rv$agents <- agents_from_plan(cfg, .normalize_plan(list(experts = list(list(role = "Health Economist"))), cfg), "deepseek")
    t <- snapshot_now("test")
    for (s in c("== Sidebar ==", "n_rounds: 2", "== Planner ==", "topic: Cold chains", "== Problem ==", "prob_text: Clinics lose vaccines",
                "== Root Cause ==", "== Providers and keys (never the keys themselves) ==", "key set (typed, loaded or remembered this session)",
                "== Participants (the roster) ==", "Health Economist", "== The work so far ==", "== Configuration files ==", "providers.json", "App: "))
      expect_match(t, s, fixed = TRUE)
    expect_false(grepl("sk-typed-secret-123", t, fixed = TRUE)); expect_false(grepl("me@example.org", t, fixed = TRUE))
    f <- snapshot_save("deliberation started, debate-test", "debate-test")
    expect_true(file.exists(f)); expect_true(startsWith(normalizePath(f, "/"), normalizePath(Sys.getenv("DELIB_DIAG_DIR"), "/")))
    expect_match(paste(readLines(f), collapse = "\n"), "deliberation started, debate-test", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'snapshot_save(paste0("deliberation started, ", rv$debate_id), rv$debate_id)', fixed = TRUE)   # at every run's start
  expect_match(src, 'put("settings.txt", writeLines(snapshot_now("report bundle")', fixed = TRUE)                   # in the report bundle
  expect_match(paste(readLines(file.path(APP, ".gitignore")), collapse = "\n"), "diagnostics/", fixed = TRUE)
})

test_that("the version: the installer's stamp, else the development copy's commit", {
  d <- tempfile(); dir.create(d)
  expect_equal(snapshot_app_version(d), "development copy")
  dir.create(file.path(d, ".git", "refs", "heads"), recursive = TRUE)
  writeLines("ref: refs/heads/invention", file.path(d, ".git", "HEAD")); writeLines("0123456789abcdef", file.path(d, ".git", "refs", "heads", "invention"))
  expect_equal(snapshot_app_version(d), "development copy, branch invention, commit 0123456")
  writeLines("installer 2026.12.25, commit 0cdf8d9", file.path(d, "VERSION.txt"))
  expect_equal(snapshot_app_version(d), "installer 2026.12.25, commit 0cdf8d9")
  expect_match(paste(readLines(file.path(APP, "packaging", "build_installer.R")), collapse = "\n"), 'file.path(app_to, "VERSION.txt")', fixed = TRUE)
})
