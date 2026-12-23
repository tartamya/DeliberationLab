# The background-job and Workbench processes load only their own module lists
# (BG_MODULES, WB_MODULES), while the tests load everything -- so a missing module
# never shows in the other tests. Here each list is loaded on its own, away from
# the test session's globals. (Review pass 4, 2026-12-23: the Workbench's list
# lacked the claim engine, so every node's consensus failed in its own process.)

module_list <- function(file, name) {
  for (x in parse(file.path(app_dir(), "R", file)))
    if (is.call(x) && identical(as.character(x[[1]]), "<-") && identical(as.character(x[[2]]), name)) return(eval(x[[3]]))
  stop(name, " not found")
}
load_isolated <- function(mods) {
  e <- new.env(parent = parent.env(globalenv()))           # the search path, without the test session's globals
  for (f in mods) sys.source(file.path(app_dir(), "R", f), envir = e, chdir = TRUE)
  e
}
missing_functions <- function(e) {
  known <- unique(unlist(lapply(grep("^package:", search(), value = TRUE), function(s) ls(s, all.names = TRUE))))
  defined <- ls(e, all.names = TRUE); out <- character(0)
  for (f in defined) { fn <- get(f, envir = e); if (!is.function(fn)) next
    codetools::checkUsage(fn, name = f, all = FALSE, report = function(x) {
      if (grepl("no visible global function", x)) {
        v <- sub(".*['\u2018](.+)['\u2019].*", "\\1", x)
        if (!v %in% c(known, defined, ":=")) out <<- c(out, paste0(f, " -> ", v)) } }) }
  unique(out)
}

test_that("each process's module list defines every function its code calls", {
  skip_if_not_installed("codetools")
  expect_equal(missing_functions(load_isolated(module_list("bg_jobs.R", "BG_MODULES"))), character(0))
  expect_equal(missing_functions(load_isolated(module_list("workbench.R", "WB_MODULES"))), character(0))
})

test_that("a Workbench node's consensus runs with the Workbench's modules alone", {
  e <- load_isolated(module_list("workbench.R", "WB_MODULES"))
  assign("safe_api_post", function(...) list(ok = TRUE, raw = list(
    choices = list(list(message = list(content = '{"consensus": "c", "final_output": ""}'), finish_reason = "stop")),
    usage = list(prompt_tokens = 10, completion_tokens = 5))), envir = e)
  cfg <- e$load_config(file.path(app_dir(), "config"))
  con <- e$consensus_engine(cfg, "Topic", "[Round 1] A: text", "deepseek", "k")
  expect_true(isTRUE(con$ok))
})
