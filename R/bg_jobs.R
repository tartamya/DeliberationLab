# =============================================================================
# bg_jobs.R -- run long AI work in a separate R process (CAE step 5)
# -----------------------------------------------------------------------------
# A Shiny app is one R process: while it waits on an AI call, nothing else
# responds, which is why Topic Finder on a slow model and claim adjudication
# made the app look frozen. A job here runs in its own R process
# (callr::r_bg, as the Workbench already does); the app polls it once a second,
# shows its progress, and can cancel it.
#
# Secrets: API keys never touch disk. In the job's arguments a key is replaced
# by a bg_secret() marker; the real value travels only as an environment
# variable of the child process (DELIB_BGKEY_<NAME>), where the marker is
# resolved. The job folder (arguments, progress, result) is in the session's
# temp directory and is deleted once the result has been read.
#
# DELIB_BG_SYNC=1 runs a job in-process, synchronously (the test suite).
# =============================================================================

# Everything a job may need; ui_helpers.R (Shiny UI only) is not.
BG_MODULES <- c("config_loader.R", "llm_api.R", "prompt_templates.R", "planner.R", "agent_factory.R",
                "moderator.R", "knowledge_graph.R", "debate_engine.R", "synthesis_engine.R",
                "integrity.R", "dimension_coverage.R", "methods_record.R", "memory.R", "reports.R", "topic_finder.R", "issue_map.R", "workbench.R",
                "claim_registry.R", "evidence_grader.R", "claim_adjudicator.R", "methodology_auditor.R", "invention_engine.R", "rca_engine.R", "hypothesis_engine.R", "solution_evaluator.R", "problem_engine.R", "problem_structure.R", "resolution_check.R", "replicates.R", "argument_check.R", "argument_map.R", "amap_cards.R", "tme_registry.R", "tme_recovery.R", "tme_estimate.R", "tme_quality.R", "bg_jobs.R", "usage_ledger.R", "provider_credits.R")

#' A placeholder for a secret, resolved inside the job from its environment.
bg_secret <- function(name) structure(list(name = name), class = "bg_secret")
.bg_env_name <- function(name) paste0("DELIB_BGKEY_", toupper(gsub("[^A-Za-z0-9]", "_", name)))

# Replace every bg_secret marker in `x` with the value from the environment.
.bg_resolve <- function(x) {
  if (inherits(x, "bg_secret")) return(Sys.getenv(.bg_env_name(x$name)))
  if (is.list(x) && !is.data.frame(x)) { for (i in seq_along(x)) if (!is.null(x[[i]])) x[[i]] <- .bg_resolve(x[[i]]); return(x) }
  x
}

#' Key + fallbacks as markers, with the secrets to pass as environment.
#' @return list(api_key = marker, fallbacks = list with markers, secrets = named chr)
bg_keys <- function(api_key, fallbacks = list()) {
  secrets <- c(primary = api_key %||% "")
  fb <- lapply(fallbacks, function(f) {
    nm <- paste0("fb_", f$provider); secrets[[nm]] <<- f$key %||% ""
    list(provider = f$provider, key = bg_secret(nm))
  })
  list(api_key = bg_secret("primary"), fallbacks = fb, secrets = secrets)
}

#' Keys for a job whose calls go to several roles, each on its own provider
#' (root cause analysis: analyst, challenger, judge). `roles` is a named list
#' of list(provider, model, key, fallbacks = list(list(provider, key)));
#' every key becomes a marker, its value one of the returned secrets.
bg_keys_roles <- function(roles) {
  secrets <- character(0)
  out <- lapply(names(roles), function(r) {
    x <- roles[[r]]
    secrets[[paste0(r, "_primary")]] <<- x$key %||% ""
    x$key <- bg_secret(paste0(r, "_primary"))
    x$fallbacks <- lapply(x$fallbacks %||% list(), function(f) {
      nm <- paste0(r, "_fb_", f$provider); secrets[[nm]] <<- f$key %||% ""
      list(provider = f$provider, key = bg_secret(nm))
    })
    x
  })
  names(out) <- names(roles)
  list(roles = out, secrets = secrets)
}

# The function a job process runs (also used in-process in sync mode).
.bg_child <- function(app_dir, job_dir, task, modules, usage_ctx = NULL) {
  `%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
  assign("%||%", `%||%`, envir = globalenv())
  suppressMessages({ library(httr2); library(jsonlite); library(digest) })
  assign("APP_DIR", app_dir, envir = globalenv())        # keys file and lookup cache live there
  setwd(app_dir)
  for (f in modules) sys.source(file.path(app_dir, "R", f), envir = globalenv(), chdir = TRUE)
  args <- .bg_resolve(readRDS(file.path(job_dir, "args.rds")))
  args$progress <- function(msg) try(writeLines(enc2utf8(as.character(msg)), file.path(job_dir, "progress.txt")), silent = TRUE)
  # Every AI call the job makes goes to the strict ledger under the job's context.
  run <- function() do.call(get(task, envir = globalenv()), args)
  res <- tryCatch(if (!is.null(usage_ctx) && exists("with_usage_context", mode = "function"))
                    with_usage_context(usage_ctx, run()) else run(),
                  error = function(e) list(.bg_error = conditionMessage(e)))
  saveRDS(res, file.path(job_dir, "result.rds"))
  invisible(TRUE)
}

#' Start a job: `task` names a function that accepts `progress = function(msg)`.
#' @return a job handle for bg_status() / bg_cancel()
#' @param usage_ctx list(context_type, context_id, context_label, phase, call_type) for
#'   the strict ledger (R/usage_ledger.R); the job's id and process are added here.
bg_start <- function(task, args, secrets = character(0), app_dir = .app_dir(), label = task, usage_ctx = NULL) {
  id <- paste0(format(Sys.time(), "%H%M%S"), "_", as.integer(stats::runif(1, 1e5, 9e5)))
  job_dir <- file.path(tempdir(), "delib_jobs", id)
  dir.create(job_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(args, file.path(job_dir, "args.rds"))           # markers only; no key values
  job <- list(id = id, dir = job_dir, task = task, label = label, started = Sys.time(), proc = NULL)
  if (!is.null(usage_ctx)) usage_ctx <- utils::modifyList(list(call_type = label), c(usage_ctx, list(job_id = id)))
  job$usage_ctx <- usage_ctx
  env <- secrets
  if (length(env)) names(env) <- vapply(names(env), .bg_env_name, "")
  env <- env[nzchar(env)]
  # Settings the job's lookups follow (Settings > Source checks): passed on
  # explicitly rather than relying on the child inheriting them.
  if (nzchar(Sys.getenv("DELIB_ARXIV"))) env <- c(env, DELIB_ARXIV = Sys.getenv("DELIB_ARXIV"))
  # Where a job notes a provider out of credits, for the app to see (R/provider_credits.R).
  if (nzchar(Sys.getenv("DELIB_CREDITS_FILE"))) env <- c(env, DELIB_CREDITS_FILE = Sys.getenv("DELIB_CREDITS_FILE"))
  if (identical(Sys.getenv("DELIB_BG_SYNC"), "1")) {
    # In-process: set the secrets just for the call, then restore.
    old <- if (length(env)) Sys.getenv(names(env), unset = NA, names = TRUE) else character(0)
    if (length(env)) do.call(Sys.setenv, as.list(env))
    on.exit(for (n in names(env)) if (is.na(old[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, stats::setNames(list(old[[n]]), n)), add = TRUE)
    args2 <- .bg_resolve(args)
    args2$progress <- function(msg) invisible(NULL)
    run <- function() do.call(get(task, mode = "function"), args2)
    job$sync_result <- tryCatch(if (!is.null(usage_ctx) && exists("with_usage_context", mode = "function"))
                                  with_usage_context(usage_ctx, run()) else run(),
                                error = function(e) list(.bg_error = conditionMessage(e)))
    return(job)
  }
  job$proc <- callr::r_bg(.bg_child, args = list(app_dir = normalizePath(app_dir, winslash = "/"), job_dir = job_dir,
                                                  task = task, modules = BG_MODULES,
                                                  usage_ctx = if (is.null(usage_ctx)) NULL else c(usage_ctx, list(process = "job"))),
                          env = c(callr::rcmd_safe_env(), env),
                          stdout = file.path(job_dir, "process.log"), stderr = "2>&1", supervise = TRUE)
  job
}

#' Where a job is: state running / done / failed / cancelled, its latest
#' progress message, seconds elapsed, and (when done) its result.
bg_status <- function(job) {
  el <- round(as.numeric(difftime(Sys.time(), job$started, units = "secs")))
  if (!is.null(job$sync_result) || is.null(job$proc)) {
    r <- job$sync_result
    if (is.list(r) && !is.null(r$.bg_error)) return(list(state = "failed", error = r$.bg_error, elapsed = el))
    return(list(state = "done", result = r, elapsed = el))
  }
  pf <- file.path(job$dir, "progress.txt")
  prog <- if (file.exists(pf)) tryCatch(paste(readLines(pf, warn = FALSE, encoding = "UTF-8"), collapse = " "), error = function(e) "") else ""
  if (job$proc$is_alive()) return(list(state = "running", progress = prog, elapsed = el))
  rf <- file.path(job$dir, "result.rds")
  if (file.exists(rf)) {
    r <- tryCatch(readRDS(rf), error = function(e) list(.bg_error = paste("result unreadable:", conditionMessage(e))))
    if (is.list(r) && !is.null(r$.bg_error)) return(list(state = "failed", error = r$.bg_error, elapsed = el))
    return(list(state = "done", result = r, elapsed = el))
  }
  lg <- file.path(job$dir, "process.log")
  tail_txt <- if (file.exists(lg)) paste(utils::tail(readLines(lg, warn = FALSE), 3), collapse = " ") else ""
  list(state = "failed", error = paste0("the background process ended without a result", if (nzchar(tail_txt)) paste0(": ", tail_txt) else ""),
       elapsed = el)
}

#' Stop a job's process.
bg_cancel <- function(job) { if (!is.null(job$proc) && job$proc$is_alive()) try(job$proc$kill(), silent = TRUE); invisible(TRUE) }

#' Remove a job's folder (its arguments hold the document or the transcript).
bg_cleanup <- function(job) { unlink(job$dir, recursive = TRUE); invisible(TRUE) }

# ---- the jobs themselves ---------------------------------------------------------------

#' Topic Finder: find the issues (whole document or Deep Read), optionally the
#' dependency map, then suggest a debate structure for each issue.
tf_job <- function(cfg, text, doc_name, provider, api_key, model = "", n = TOPIC_N_ISSUES, focus = "", language = "",
                   fallbacks = list(), use_cache = FALSE, deep = FALSE, want_map = FALSE, progress = function(msg) NULL) {
  progress(if (deep) "Deep Read: reading the document section by section..." else "Finding debatable issues...")
  r <- if (deep)
    deep_read_issues(cfg, text, doc_name, provider, api_key, n = n, focus = focus, language = language,
                     fallbacks = fallbacks, use_cache = use_cache, model = model,
                     progress = function(i, tot, lab) progress(lab))
  else extract_issues(cfg, text, doc_name, provider, api_key, n = n, focus = focus, language = language,
                      fallbacks = fallbacks, use_cache = use_cache, model = model)
  out <- list(result = r, map = NULL, structures = NULL)
  if (!isTRUE(r$ok)) return(out)
  if (want_map) {
    progress("Mapping prerequisites and dependencies...")
    out$map <- extract_map(cfg, text, doc_name, r$issues, provider, api_key, language = language, fallbacks = fallbacks,
                           use_cache = use_cache, model = model,
                           prompt_text = if (deep) deep_focus_text(r$sections, r$issues) else NULL)
  }
  progress("Suggesting a debate structure for each issue...")
  out$structures <- suggest_structures(cfg, r$issues, provider, api_key, language = language, fallbacks = fallbacks,
                                       use_cache = use_cache, model = model)
  out
}

#' Claims page: adjudicate a whole debate.
cae_job_adjudicate <- function(state, cfg, provider, api_key, model = NULL, level = "standard", fallbacks = list(),
                               language = "", check_sources = TRUE, strict_sources = TRUE, crossref_email = "",
                               progress = function(msg) NULL) {
  adjudicate_debate(state, cfg, provider, api_key, model, level, fallbacks = fallbacks, language = language,
                    progress = progress, check_sources = check_sources, strict_sources = strict_sources,
                    crossref_email = crossref_email)
}

#' The judge's final pass over a register built during a debate.
cae_job_final_pass <- function(cae, cfg, provider, api_key, model = NULL, fallbacks = list(), topic = "", language = "",
                               progress = function(msg) NULL) {
  cae_final_pass(cae, cfg, provider, api_key, model, fallbacks, topic, language, progress = progress)
}

#' A job that calls no API: proves the background machinery (process start,
#' module loading, secret resolution, progress, result) in tests and diagnostics.
bg_selftest <- function(x = 1, secret = "", progress = function(msg) NULL) {
  progress("self-test running")
  list(x = x, secret_length = nchar(secret), secret_ok = identical(secret, "s3cret-value"),
       app_dir = if (exists("APP_DIR")) get("APP_DIR") else NA_character_, modules_loaded = exists("adjudicate_debate"))
}

#' Methodology audit of the key sources (R/methodology_auditor.R).
cae_job_method_audit <- function(cae, cfg, provider, api_key, model = NULL, fallbacks = list(), attachments = list(),
                                 max_sources = METHOD_MAX_SOURCES, language = "", online = TRUE, progress = function(msg) NULL) {
  cae_method_audit(cae, cfg, provider, api_key, model, fallbacks, attachments, max_sources, language = language,
                   progress = progress, online = online)
}

# ---- Invention Engine (R/invention_engine.R) -----------------------------------------------
#' Draft the brief.
inv_job_brief <- function(inv, cfg, judge, problem = "", docs = list(), language = "", progress = function(msg) NULL) {
  progress("Drafting the brief...")
  inv_draft_brief(inv, cfg, judge, problem, docs, language)
}
#' Phase 1: generate, cross-pollinate, merge, prior art, vote, shortlist.
inv_job_phase1 <- function(inv, cfg, seats, judge, n1 = 3, n2 = 2, shortlist_n = 6, online = TRUE, mailto = "",
                           language = "", progress = function(msg) NULL) {
  ctx <- if (isTRUE(online)) source_context(mailto = mailto, budget_secs = INV_PRIOR_SECS) else NULL
  inv_run_phase1(inv, cfg, seats, judge, n1, n2, shortlist_n, online, ctx, language, progress)
}
#' A manual combination: one seat combines the chosen ideas, then the new idea
#' is checked (duplicate of an existing one? prior art). Never voted on.
inv_job_combine <- function(inv, cfg, seat, ids, judge, direction = "", online = TRUE, mailto = "", language = "",
                            progress = function(msg) NULL) {
  progress(sprintf("Combining %s (%s on %s)...", paste(ids, collapse = " + "), seat$label, seat$provider))
  before <- names(inv$ideas)
  inv <- inv_combine(inv, cfg, seat, ids, direction, language)
  new <- setdiff(names(inv$ideas), before)
  if (!length(new)) return(inv)
  ctx <- if (isTRUE(online)) source_context(mailto = mailto, budget_secs = INV_PRIOR_SECS) else NULL
  inv_check_new_idea(inv, cfg, judge, new, ctx, online, language, progress)
}
#' Draft a profile for a custom kind of invention.
inv_job_profile <- function(cfg, judge, description, language = "", progress = function(msg) NULL) {
  progress("Drafting a profile for this kind of invention...")
  inv_draft_profile(cfg, judge, description, language)
}

# ---- Root Cause tab (R/rca_engine.R) ---------------------------------------------------------
#' Find the effects of a deliberation.
rca_job_find <- function(state, cfg, provider, api_key, model = NULL, fallbacks = list(), language = "", rca = NULL,
                         progress = function(msg) NULL) {
  rca_find_effects(state, cfg, provider, api_key, model, fallbacks, language, rca = rca, progress = progress)
}
#' Analyse the chosen effects (analyst, challenger, judge for each).
rca_job_analyse <- function(rca, state, cfg, roles, ids, language = "", search = FALSE, mailto = "",
                            progress = function(msg) NULL) {
  rca_analyse(rca, state, cfg, roles, ids, language, progress = progress, search = search, mailto = mailto)
}
#' The Hypothesis Register: generator, falsifier, rater, then the rules (R/hypothesis_engine.R).
hyp_job_build <- function(reg, cfg, roles, language = "", progress = function(msg) NULL) hyp_build(reg, cfg, roles, language, progress)
#' Rate the evidence again (the rater only).
hyp_job_rate <- function(reg, cfg, roles, language = "", progress = function(msg) NULL) hyp_rate(reg, cfg, roles, language, progress)
#' Option Evaluation: two raters, the arithmetic, the challenger (R/solution_evaluator.R).
opt_job_rate <- function(reg, cfg, roles, language = "", progress = function(msg) NULL) opt_rate(reg, cfg, roles, language, progress)
#' Options for the accepted causes (one call).
opt_job_generate <- function(reg, cfg, roles, causes, language = "", progress = function(msg) NULL) opt_generate(reg, cfg, roles, causes, language, progress)
#' The Problem tab: draft, challenge and revise a problem definition.
prob_job_analyse <- function(prob, cfg, roles, language = "", progress = function(msg) NULL) prob_analyse(prob, cfg, roles, language, progress)
#' Revise it with the user's answers, corrections and table edits.
prob_job_refine <- function(prob, cfg, roles, language = "", progress = function(msg) NULL) prob_refine(prob, cfg, roles, language, progress)
pst_job_diagnose <- function(prob, cfg, roles, language = "", progress = function(msg) NULL) pst_diagnose(prob, cfg, roles, language, progress)
#' Search for evidence on effects already analysed, then judge them again.
rca_job_search <- function(rca, state, cfg, roles, ids, language = "", mailto = "", progress = function(msg) NULL) {
  rca_search(rca, state, cfg, roles, ids, language, progress = progress, mailto = mailto)
}
