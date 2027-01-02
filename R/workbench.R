# =============================================================================
# workbench.R -- run a dependency map bottom-up.
# -----------------------------------------------------------------------------
# A saved map (R/issue_map.R) lists prerequisite questions (S) and debatable
# issues (I) in resolution order. The workbench runs one real debate per node,
# in that order, each with the node's own structure, and hands every verdict
# UP to the debates that depend on it:
#
#   settled   -> stated to dependent debates as their working basis
#   contested -> stated as open: dependants must argue conditionally
#   unknown   -> stated as open, evidence insufficient
#
# The per-node debate mirrors the app's run loop (server/13_debate_engine.R) exactly (blind first round,
# the Source Auditor's claims-digest window, one moderator record per round,
# then synthesis). A harness that drifts from the run loop measures a
# different system -- see Debate_Mode_Comparison.docx, Part IV.
#
# State lives on disk (topics/workbench/<run>/state.json) and is saved after
# every node, so a run can be stopped and resumed. The Workbench tab (server/07_workbench.R) launches the runner
# in a background R process (wb_launch) so a long run never blocks the UI.
# =============================================================================

WB_STATUSES <- c("settled", "contested", "unknown")
# Finished nodes are not rerun on resume. "failed" is NOT here: resuming retries it.
WB_DONE     <- c(WB_STATUSES, "skipped")
WB_MODULES  <- c("config_loader.R", "llm_api.R", "prompt_templates.R", "planner.R", "agent_factory.R",
                 "moderator.R", "knowledge_graph.R", "debate_engine.R", "synthesis_engine.R",
                 "integrity.R", "dimension_coverage.R", "methods_record.R", "memory.R", "reports.R", "topic_finder.R", "issue_map.R", "workbench.R", "usage_ledger.R",
                 "provider_credits.R",   # a provider out of credits is reported to the app
                 # the consensus prompt and its report call the claim engine (cae_for_synthesis ->
                 # cae_present ...): without these, every node's consensus failed in the Workbench process
                 "claim_registry.R", "evidence_grader.R", "claim_adjudicator.R", "argument_map.R", "amap_cards.R",
                 "resolution_check.R", "replicates.R", "argument_check.R", "tme_registry.R", "tme_recovery.R", "tme_estimate.R", "tme_quality.R")   # the consensus prompt asks how far the question was resolved

# ---- nodes and context --------------------------------------------------------

#' The map's nodes in resolution order, each with everything its debate needs.
#' Issues without a structure (none suggested yet) get the app default.
workbench_nodes <- function(m, cfg) {
  lapply(m$order, function(id) {
    if (startsWith(id, "S")) {
      x <- as.list(m$subs[m$subs$id == id, , drop = FALSE])
      s <- if (nzchar(x$mode %||% "")) x else kind_structure(x$kind, cfg)
      list(id = id, is_issue = FALSE, question = x$question, kind = x$kind, why = x$why %||% "",
           title = "", side_for = "", side_against = "", informs = paste0("I", informs_of(x$informs)),
           panel = s$panel, mode = s$mode, moderator = s$moderator, objective = s$objective,
           rounds = as.integer(s$rounds), lenses = s$lenses %||% "")
    } else {
      x <- as.list(m$issues[m$issues$id == id, , drop = FALSE])
      s <- if (nzchar(x$mode %||% "")) x else default_structure(cfg)
      list(id = id, is_issue = TRUE, question = x$proposition, kind = x$kind %||% "", why = x$why %||% "",
           title = x$title %||% "", side_for = x$side_for %||% "", side_against = x$side_against %||% "",
           informs = m$deps$after[m$deps$before == id],
           panel = s$panel, mode = s$mode, moderator = s$moderator, objective = s$objective,
           rounds = as.integer(s$rounds), lenses = s$lenses %||% "")
    }
  })
}

#' Which earlier nodes feed this one: its prerequisites and the issues it
#' must be settled after.
node_inputs <- function(m, id) {
  if (startsWith(id, "S")) return(character(0))
  i <- as.integer(sub("^I", "", id))
  c(m$subs$id[vapply(m$subs$informs, function(z) i %in% informs_of(z), logical(1))],
    m$deps$before[m$deps$after == id])
}

#' The problem details a node's debate receives: its place in the problem and
#' every verdict already reached on the questions it depends on.
node_context <- function(node, m, results, problem = "") {   # problem: the Problem tab's definition, if the run was given it
  q_of <- function(id) {
    if (startsWith(id, "S")) m$subs$question[m$subs$id == id] else m$issues$proposition[m$issues$id == id]
  }
  role <- if (node$is_issue)
    paste0("This is issue ", node$id, " of a larger decision problem.",
           if (nzchar(node$why)) paste0(" Why it matters: ", node$why) else "",
           if (nzchar(node$side_for)) paste0("\nCase for: ", node$side_for) else "",
           if (nzchar(node$side_against)) paste0("\nCase against: ", node$side_against) else "")
  else
    paste0("This is prerequisite question ", node$id, " (", node$kind, ") in a larger decision problem. ",
           "Its answer will be used by: ",
           paste(vapply(node$informs, function(i) paste0(i, " (", q_of(i), ")"), ""), collapse = "; "), ".",
           if (nzchar(node$why)) paste0(" Why it matters: ", node$why) else "")
  ins <- node_inputs(m, node$id)
  found <- if (length(ins)) {
    lines <- vapply(ins, function(id) {
      r <- results[[id]]
      if (is.null(r) || !(r$status %in% WB_STATUSES))
        return(paste0("- [", id, ", not yet answered] ", q_of(id)))
      paste0("- [", id, ", ", toupper(r$status), ", confidence ", r$confidence %||% "?", "%] ", q_of(id),
             "\n  Finding: ", r$conclusion,
             if (nzchar(r$dissent %||% "")) paste0("\n  Unrefuted objection: ", r$dissent) else "")
    }, "")
    paste0("\n\nFINDINGS ALREADY REACHED in earlier debates of this workbench. Treat SETTLED findings as ",
           "the working basis unless you have strong grounds to challenge them -- and say so if you do. Treat ",
           "CONTESTED and UNKNOWN ones as open: argue conditionally ('if X holds, then ...').\n",
           paste(lines, collapse = "\n"))
  } else ""
  paste0(if (nzchar(trimws(problem %||% ""))) paste0(trimws(problem), "\n\n") else "", role, found)
}

# ---- the panel ------------------------------------------------------------------

#' Seats for one node's debate, from its structure and suggested perspectives.
#' Providers are dealt round-robin for model diversity; the Source Auditor --
#' or, on a factual node, the first expert -- goes on Perplexity when it is
#' offered, because it is the seat that must retrieve.
wb_build_panel <- function(cfg, node, providers, models = list()) {
  providers <- providers[nzchar(providers)]
  if (!length(providers)) stop("no debater providers selected")
  lenses <- trimws(strsplit(node$lenses %||% "", ";", fixed = TRUE)[[1]])
  lenses <- lenses[nzchar(lenses)]
  retr <- "perplexity" %in% providers
  pool <- if (retr && length(providers) > 1) setdiff(providers, "perplexity") else providers
  k <- 0L
  next_prov <- function() { k <<- k + 1L; pool[((k - 1L) %% length(pool)) + 1L] }
  mdl <- function(p) { v <- models[[p]]; if (is.null(v) || !nzchar(v)) NULL else v }
  agents <- list()
  if (identical(node$panel, "five_role")) {
    for (j in seq_along(.FIVE_ROLE_PANEL)) {
      seat <- .FIVE_ROLE_PANEL[[j]]
      p <- if (retr && seat$panel == "Source Auditor") "perplexity" else next_prov()
      a <- agent_from_role(cfg, seat$lib, provider = p,
                           overrides = list(name = seat$panel, expertise = lenses[j] %||% ""))
      a$model <- mdl(p)
      agents[[j]] <- a
    }
  } else {
    if (!length(lenses)) lenses <- c("evidence and data", "critical scrutiny", "practical implementation")
    lenses <- utils::head(c(lenses, c("evidence and data", "critical scrutiny", "practical implementation")),
                          max(3L, min(4L, length(lenses))))
    reason <- c("Evidence Maximizer", "Skeptic", "Systems Thinker", "Pragmatist")
    evid   <- c("Systematic Reviews", "Real-world Data", "Government Reports", "Expert Consensus")
    for (j in seq_along(lenses)) {
      p <- if (retr && j == 1 && identical(node$kind, "factual")) "perplexity" else next_prov()
      a <- agent_from_role(cfg, lenses[j], provider = p,
                           overrides = list(name = paste0("Expert ", j, " (", substr(lenses[j], 1, 30), ")"),
                                            expertise = lenses[j], reasoning = reason[j], evidence = evid[j]))
      a$name <- unique_agent_name(a$name, agents)
      a$model <- mdl(p)
      agents[[j]] <- a
    }
  }
  agents
}

# ---- one node's debate ------------------------------------------------------------

#' Run one node's debate, mirroring the app's run loop (server/13_debate_engine.R).
#' @param keys  named list provider_id -> API key
#' @param meta  list(provider, key, model, fallbacks) for moderator + synthesis
#' @param opts  list(max_tokens, temperature, reasoning_effort, language, critical_rules)
#' @param stop_file checked before each turn; if it exists the debate stops
#' @return list(ok, aborted, history, kg, consensus, consensus_ok, usage, errors, turns)
run_node_debate <- function(cfg, node, agents, problem_details, keys, meta, opts, stop_file = NULL) {
  mode_cfg <- cfg_find(cfg$debate_modes, node$mode)
  if (is.null(mode_cfg)) stop("mode not configured: ", node$mode)
  rounds <- max(1L, as.integer(node$rounds %||% 3L))
  obj <- cfg_find(cfg$objectives, node$objective)$prompt_fragment %||% ""
  topic <- node$question
  hist <- list(); kg <- empty_kg(); usage <- list(); errors <- 0L
  use <- function(type, x) usage[[length(usage) + 1L]] <<- list(call_type = type, provider = x$provider,
    model = x$model, prompt_tokens = x$usage$prompt_tokens %||% NA,
    completion_tokens = x$usage$completion_tokens %||% NA, cached = isTRUE(x$cached))
  stopped <- function() !is.null(stop_file) && file.exists(stop_file)
  for (r in seq_len(rounds)) {
    round_texts <- list()
    for (i in seq_along(agents)) {
      if (stopped()) return(list(ok = FALSE, aborted = TRUE, history = hist, kg = kg, usage = usage,
                                 errors = errors, turns = length(hist), consensus = NULL, consensus_ok = FALSE))
      a <- agents[[i]]
      blind <- r == 1 && isTRUE(mode_cfg$independent_first_round)                      # as the app: blind round 1
      hfor <- if (blind) Filter(function(h) (h$round %||% 0) < r, hist) else hist
      digest_txt <- if (!blind && identical(a$history_view %||% "", "claims_digest") &&    # as the app: audit window
                        r <= (a$digest_rounds %||% 0)) claims_digest(hfor) else ""
      audit_view <- nzchar(digest_txt)
      confs <- suppressWarnings(as.numeric(vapply(hist, function(h) as.character(h$confidence %||% NA), "")))
      if (exists("usage_note", mode = "function")) usage_note("agent turn", a$name, r)
      tn <- run_turn(cfg, a, select_phase(mode_cfg, r, rounds, i), topic, hfor, kg, node$mode, obj, "",
                     r, keys[[a$provider]] %||% "", opts$max_tokens %||% 4096L, opts$temperature %||% 0.6,
                     opts$reasoning_effort %||% "low",
                     current_confidence = if (!blind && !audit_view && any(!is.na(confs)))
                       paste0(round(mean(confs, na.rm = TRUE)), "%") else NULL,
                     current_consensus = NULL, language = opts$language, use_cache = FALSE,
                     problem_details = problem_details, critical_rules = opts$critical_rules,
                     history_override_txt = if (audit_view) digest_txt else NULL)
      tn$citation <- citation_integrity(tn$text, provider_web_capable(cfg, tn$provider))
      if (!isTRUE(tn$ok)) errors <- errors + 1L
      hist[[length(hist) + 1L]] <- tn
      round_texts[[a$name]] <- tn$text
      use("agent turn", tn)
    }
    if (exists("usage_note", mode = "function")) usage_note("moderator", NULL, r)
    mod <- moderator_call(cfg, topic, round_texts, r, meta$provider, meta$key, node$mode, node$moderator,
                          fallbacks = meta$fallbacks %||% list(), model = meta$model, objective = node$objective)
    kg <- kg_add_round(kg, mod$data$nodes %||% list(), mod$data$edges %||% list(), r)
    hist[[length(hist)]]$moderator <- mod$data                                               # as the app: last turn only
    use("moderator", mod)
  }
  transcript <- paste(vapply(hist, function(h) paste0("[Round ", h$round, "] ", h$agent, ": ", h$text), ""),
                      collapse = "\n\n")
  if (exists("usage_note", mode = "function")) usage_note("consensus")
  con <- consensus_engine(cfg, topic, transcript, meta$provider, meta$key,
                          fallbacks = meta$fallbacks %||% list(), critical_rules = opts$critical_rules,
                          problem_details = problem_details, model = meta$model, objective = node$objective)
  use("consensus", con)
  list(ok = isTRUE(con$ok) && errors < length(hist), aborted = FALSE, history = hist, kg = kg,
       consensus = con$data, consensus_ok = isTRUE(con$ok), usage = usage, errors = errors, turns = length(hist))
}

#' Classify where a node's debate landed. No synthesis -> unknown, no call.
node_verdict <- function(cfg, node, con, consensus_ok, meta) {
  if (!isTRUE(consensus_ok) || is.null(con))
    return(list(status = "unknown", conclusion = "No synthesis was produced, so this question remains open.",
                confidence = NA_real_, dissent = "", usage = NULL, model = NULL, provider = NULL))
  r <- llm_json(cfg, meta$provider, build_verdict_messages(node$question, con), meta$key,
                max_tokens = 1500L, temperature = 0.1, fallbacks = meta$fallbacks %||% list(), model = meta$model)
  p <- r$parsed %||% list()
  st <- tolower(gsub("[^a-z]", "", tolower(as.character(p$status %||% "")[1])))
  conc <- trimws(paste(unlist(p$conclusion %||% ""), collapse = " "))
  if (!nzchar(conc)) conc <- substr(trimws(paste(unlist(con$consensus %||% con$final_output %||% ""), collapse = " ")), 1, 600)
  conf <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(p$confidence %||% NA)[1])))
  list(status = if (st %in% WB_STATUSES) st else "contested",   # unreadable verdict -> treat as open, not settled
       conclusion = conc, confidence = if (is.na(conf)) NA_real_ else min(100, max(0, conf)),
       dissent = trimws(paste(unlist(p$dissent %||% ""), collapse = " ")),
       usage = r$usage, model = r$model, provider = r$provider)
}

# ---- run state on disk --------------------------------------------------------------

wb_root <- function(app_dir = getwd()) file.path(dirname(topic_bank_file(app_dir)), "workbench")

#' Create a run folder for a saved map. Settings never include keys.
wb_new_run <- function(map_path, settings, root) {
  m <- load_issue_map(map_path)
  if (is.null(m)) stop("cannot read the map: ", map_path)
  dir.create(root, showWarnings = FALSE, recursive = TRUE)
  dir <- file.path(root, paste0(report_stamp(), "__", report_slug(m$source %||% "map", 40)))
  i <- 2L; base <- dir
  while (dir.exists(dir)) { dir <- paste0(base, "_", i); i <- i + 1L }
  dir.create(file.path(dir, "nodes"), recursive = TRUE)
  st <- list(map_path = normalizePath(map_path, "/"), source = m$source %||% "",
             created = format(Sys.time(), "%Y-%m-%d %H:%M"), settings = settings,
             run_status = "ready", current = "", results = list(), summary = NULL, log = list())
  wb_save_state(st, dir)
  dir
}

wb_save_state <- function(st, dir) {
  path <- file.path(dir, "state.json"); tmp <- paste0(path, ".tmp")
  writeLines(jsonlite::toJSON(st, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA),
             tmp, useBytes = TRUE)
  if (!file.rename(tmp, path)) { file.copy(tmp, path, overwrite = TRUE); unlink(tmp) }
  invisible(path)
}

wb_load_state <- function(dir) {
  st <- tryCatch(jsonlite::fromJSON(file.path(dir, "state.json"), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(st)) return(NULL)
  st$settings$providers <- as.character(unlist(st$settings$providers))
  st
}

wb_runs <- function(root) {
  d <- list.dirs(root, recursive = FALSE)
  d <- d[file.exists(file.path(d, "state.json"))]
  sort(d, decreasing = TRUE)
}

.wb_log <- function(st, msg) {
  st$log <- c(st$log, list(paste0(format(Sys.time(), "%H:%M:%S"), "  ", msg)))
  if (length(st$log) > 200) st$log <- utils::tail(st$log, 200)
  st
}

#' Run (or resume) a workbench in THIS process. Nodes already finished are
#' skipped, so calling it again after a stop resumes where it left off.
#' @param keys named list provider_id -> key (debaters and meta provider)
run_workbench <- function(dir, cfg, keys) {
  st <- wb_load_state(dir); if (is.null(st)) stop("no workbench state in ", dir)
  m <- load_issue_map(st$map_path); if (is.null(m)) stop("cannot read the map")
  s <- st$settings
  stop_file <- file.path(dir, "STOP"); if (file.exists(stop_file)) unlink(stop_file)
  meta <- list(provider = s$meta_provider, key = keys[[s$meta_provider]] %||% "",
               model = if (nzchar(s$meta_model %||% "")) s$meta_model else NULL, fallbacks = list())
  opts <- list(max_tokens = as.integer(s$max_tokens %||% 4096L), temperature = as.numeric(s$temperature %||% 0.6),
               reasoning_effort = s$reasoning_effort %||% "low",
               language = if (nzchar(s$language %||% "")) s$language else NULL,
               critical_rules = if (isTRUE(s$apply_rules)) cfg$critical_rules else NULL)
  models <- s$models %||% list()
  st$run_status <- "running"; st <- .wb_log(st, "run started"); wb_save_state(st, dir)
  for (node in workbench_nodes(m, cfg)) {
    done <- st$results[[node$id]]
    if (!is.null(done) && done$status %in% WB_DONE) next
    if (!node$is_issue && !isTRUE(s$include_prereqs)) {
      st$results[[node$id]] <- list(status = "skipped", conclusion = "", confidence = NA, dissent = "", cost = 0)
      next
    }
    if (file.exists(stop_file)) {
      st$run_status <- "stopped"; st$current <- ""; st <- .wb_log(st, "stopped by the user")
      wb_save_state(st, dir); return(invisible(st))
    }
    st$current <- node$id; st <- .wb_log(st, paste0(node$id, ": ", node$mode, ", ", node$rounds, " rounds"))
    wb_save_state(st, dir)
    # Strict ledger (R/usage_ledger.R): every call of this node's debate and verdict
    # is recorded under the run and the node; its cost is read back from there.
    node_ctx <- list(context_type = "workbench", context_id = basename(dir), context_label = node$question,
                     phase = node$id, job_id = basename(dir), process = "workbench", call_type = "workbench")
    in_node <- function(expr) if (exists("with_usage_context", mode = "function")) with_usage_context(node_ctx, expr) else expr
    node_started <- Sys.time()
    res <- in_node(tryCatch({
      agents <- wb_build_panel(cfg, node, s$providers, models)
      pd <- node_context(node, m, st$results, st$settings$problem_definition %||% "")   # saved with the run: resume uses the same text
      d <- run_node_debate(cfg, node, agents, pd, keys, meta, opts, stop_file = stop_file)
      saveRDS(list(node = node, problem_details = pd, history = d$history, kg = d$kg, consensus = d$consensus,
                   agents = lapply(agents, function(a) a[c("name", "role", "expertise", "provider", "model")])),
              file.path(dir, "nodes", paste0(node$id, ".rds")))
      d$panel <- vapply(agents, function(a) paste0(a$name, " [", a$provider, "]"), "")
      d
    }, error = function(e) list(error = conditionMessage(e))))
    # [["error"]], not $error: `$` partially matches the result's `errors` count
    # (0 on success), which would turn every successful debate into a failure.
    if (!is.null(res[["error"]])) {
      st$results[[node$id]] <- list(status = "failed", conclusion = "", confidence = NA, dissent = "",
                                    error = res[["error"]], cost = 0)
      st <- .wb_log(st, paste0(node$id, " FAILED: ", res[["error"]])); wb_save_state(st, dir); next
    }
    if (isTRUE(res$aborted)) {
      st$run_status <- "stopped"; st$current <- ""; st <- .wb_log(st, paste0(node$id, ": stopped mid-debate (will rerun on resume)"))
      wb_save_state(st, dir); return(invisible(st))
    }
    v <- in_node({ if (exists("usage_note", mode = "function")) usage_note("verdict"); node_verdict(cfg, node, res$consensus, res$consensus_ok, meta) })
    u <- c(res$usage, if (!is.null(v$usage)) list(list(call_type = "verdict", provider = v$provider, model = v$model,
             prompt_tokens = v$usage$prompt_tokens %||% NA, completion_tokens = v$usage$completion_tokens %||% NA,
             cached = FALSE)))
    # The node's cost from the ledger -- every request, retries and failovers
    # included -- falling back to the debate's own tally if the ledger is unreadable.
    cost <- tryCatch({
      led <- usage_read(since = node_started)
      led <- led[led$job_id == basename(dir) & led$phase == node$id, , drop = FALSE]
      if (nrow(led)) sum(led$cost_usd, na.rm = TRUE) else stop("no ledger rows")
    }, error = function(e) tryCatch(sum(usage_to_df(u, cfg$pricing)$cost, na.rm = TRUE), error = function(e) NA_real_))
    st$results[[node$id]] <- list(status = v$status, conclusion = v$conclusion, confidence = v$confidence,
                                  dissent = v$dissent, cost = round(cost, 4), turns = res$turns, errors = res$errors,
                                  mode = node$mode, rounds = node$rounds, panel = as.list(res$panel),
                                  finished = format(Sys.time(), "%Y-%m-%d %H:%M"))
    st <- .wb_log(st, sprintf("%s: %s (%s%%), $%.4f", node$id, v$status,
                              if (is.na(v$confidence)) "?" else round(v$confidence), cost))
    wb_save_state(st, dir)
  }
  st$current <- ""
  sum_ctx <- list(context_type = "workbench", context_id = basename(dir), context_label = "run summary", phase = "summary",
                  job_id = basename(dir), process = "workbench", call_type = "workbench summary")
  st$summary <- tryCatch(if (exists("with_usage_context", mode = "function"))
                           with_usage_context(sum_ctx, workbench_summary(cfg, m, st$results, meta, st$source, s$language))
                         else workbench_summary(cfg, m, st$results, meta, st$source, s$language), error = function(e) NULL)
  st$run_status <- "done"; st <- .wb_log(st, "run complete"); wb_save_state(st, dir)
  invisible(st)
}

#' One call: what the finished workbench adds up to.
workbench_summary <- function(cfg, m, results, meta, source = "", language = "") {
  lines <- vapply(m$order, function(id) {
    r <- results[[id]]
    if (is.null(r) || !(r$status %in% WB_STATUSES)) return(NA_character_)
    q <- if (startsWith(id, "S")) m$subs$question[m$subs$id == id] else m$issues$proposition[m$issues$id == id]
    paste0(id, " [", r$status, ", ", r$confidence %||% "?", "%] ", q, " -> ", r$conclusion)
  }, "")
  lines <- lines[!is.na(lines)]
  if (!length(lines)) return(NULL)
  r <- llm_json(cfg, meta$provider, build_workbench_summary_messages(lines, source, language), meta$key,
                max_tokens = 2500L, temperature = 0.2, fallbacks = meta$fallbacks %||% list(), model = meta$model)
  p <- r$parsed
  if (is.null(p)) return(NULL)
  list(overview = trimws(paste(unlist(p$overview %||% ""), collapse = " ")),
       hinges = as.list(trimws(as.character(unlist(p$hinges %||% character(0))))),
       next_steps = as.list(trimws(as.character(unlist(p$next_steps %||% character(0))))))
}

# ---- background launch ----------------------------------------------------------------

#' Start run_workbench() in a background R process. Keys go in as environment
#' variables of that process only -- never written to disk. DELIB_WB_SYNC=1
#' runs in-process instead (tests).
wb_launch <- function(dir, app_dir, keys) {
  # Name first, THEN drop blanks: with no non-blank keys (a local-models-only
  # run) the vector is empty, and naming an empty vector would error.
  env_keys <- unlist(keys)
  if (length(env_keys)) names(env_keys) <- paste0("DELIB_WBKEY_", toupper(names(env_keys)))
  env_keys <- env_keys[nzchar(env_keys)]
  if (nzchar(Sys.getenv("DELIB_CREDITS_FILE"))) env_keys <- c(env_keys, DELIB_CREDITS_FILE = Sys.getenv("DELIB_CREDITS_FILE"))
  if (identical(Sys.getenv("DELIB_WB_SYNC"), "1")) {
    cfg <- load_config(file.path(app_dir, "config"))
    run_workbench(dir, cfg, keys)
    return(NULL)
  }
  callr::r_bg(function(app_dir, dir, modules) {
    `%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
    suppressMessages({ library(httr2); library(jsonlite); library(digest) })
    for (f in modules) sys.source(file.path(app_dir, "R", f), envir = globalenv(), chdir = TRUE)
    cfg <- load_config(file.path(app_dir, "config"))
    ev <- Sys.getenv(); ev <- ev[startsWith(names(ev), "DELIB_WBKEY_")]
    keys <- setNames(as.list(unname(ev)), tolower(sub("^DELIB_WBKEY_", "", names(ev))))
    run_workbench(dir, cfg, keys)
  }, args = list(app_dir = app_dir, dir = dir, modules = WB_MODULES),
  env = c(callr::rcmd_safe_env(), env_keys),
  stdout = file.path(dir, "process.log"), stderr = "2>&1", supervise = TRUE)
}

#' Ask a running workbench to stop: it finishes nothing further and stops
#' before the next turn.
wb_request_stop <- function(dir) { writeLines("stop", file.path(dir, "STOP")); invisible(TRUE) }

# ---- estimate -------------------------------------------------------------------------

#' Rough cost of running the map: debater turns (input grows with history,
#' capped by the 12-turn window), a moderator call per round, synthesis and a
#' verdict per node. An ESTIMATE -- shown as a range.
wb_estimate <- function(m, cfg, providers, models = list(), meta_model = NULL, meta_provider = "",
                        include_prereqs = TRUE) {
  nodes <- workbench_nodes(m, cfg)
  if (!include_prereqs) nodes <- Filter(function(n) n$is_issue, nodes)
  price <- function(model) { pr <- model_price(cfg, "", model %||% ""); c(pr$input, pr$output) }
  dmodel <- function(pid) models[[pid]] %||% provider_by_id(cfg, pid)$default_model %||% ""
  dp <- rowMeans(vapply(providers, function(p) price(dmodel(p)), numeric(2)))
  mp <- price(meta_model %||% provider_by_id(cfg, meta_provider)$default_model)
  usd <- 0; turns <- 0L
  for (n in nodes) {
    k <- if (identical(n$panel, "five_role")) 4L else max(3L, min(4L, length(strsplit(n$lenses %||% "", ";")[[1]])))
    t <- k * n$rounds; turns <- turns + t
    tin <- sum(3500 + 900 * pmin(seq_len(t) - 1, 12)); tout <- 800 * t
    usd <- usd + (tin * dp[1] + tout * dp[2]) / 1e6 +
      n$rounds * (4000 * mp[1] + 2500 * mp[2]) / 1e6 +
      ((1200 * t) * mp[1] + 3000 * mp[2]) / 1e6 + (2500 * mp[1] + 400 * mp[2]) / 1e6
  }
  list(nodes = length(nodes), turns = turns, low = round(usd * 0.6, 2), high = round(usd * 1.6, 2))
}

# ---- report ---------------------------------------------------------------------------

WB_STATUS_COLOURS <- c(settled = "#2E7D32", contested = "#E69F00", unknown = "#7A8794",
                       failed = "#C0392B", skipped = "#D5DBE1", pending = "#FFFFFF", running = "#2C5F8A")

wb_status_of <- function(st, m) {
  ids <- c(m$issues$id, m$subs$id)
  setNames(vapply(ids, function(id) {
    if (identical(st$current %||% "", id) && identical(st$run_status, "running")) return("running")
    st$results[[id]]$status %||% "pending"
  }, ""), ids)
}

#' Detailed HTML report of a workbench run.
workbench_report_html <- function(st, m, map_png = NULL) {
  h <- htmltools::tags
  card <- function(title, ...) h$div(class = "info-card", h$h5(title), ...)
  status <- wb_status_of(st, m)
  q_of <- function(id) if (startsWith(id, "S")) m$subs$question[m$subs$id == id] else m$issues$proposition[m$issues$id == id]
  counts <- table(factor(status, levels = c(WB_STATUSES, "failed", "skipped", "pending")))
  sm <- st$summary
  rows <- lapply(m$order, function(id) {
    r <- st$results[[id]] %||% list()
    h$tr(h$td(id), h$td(q_of(id)),
         h$td(h$b(style = paste0("color:", WB_STATUS_COLOURS[[status[[id]]]] %||% "#000", ";"), status[[id]])),
         h$td(if (is.na(r$confidence %||% NA)) "" else paste0(round(as.numeric(r$confidence)), "%")),
         h$td(r$mode %||% ""))
  })
  nodes <- lapply(m$order, function(id) {
    r <- st$results[[id]] %||% list()
    if (!(status[[id]] %in% c(WB_STATUSES, "failed"))) return(NULL)
    ins <- node_inputs(m, id)
    card(paste0(id, " — ", toupper(status[[id]]),
                if (!is.na(r$confidence %||% NA)) paste0(", confidence ", round(as.numeric(r$confidence)), "%") else ""),
      h$p(h$b(q_of(id))),
      if (nzchar(r$conclusion %||% "")) h$p(r$conclusion),
      if (nzchar(r$dissent %||% "")) h$p(h$b("Unrefuted objection: "), r$dissent),
      if (nzchar(r[["error"]] %||% "")) h$p(class = "text-muted", h$b("Error: "), r[["error"]]),
      h$p(class = "text-muted",
          paste0("Debate: ", r$mode %||% "?", ", ", r$rounds %||% "?", " rounds, ", r$turns %||% "?", " turns",
                 if (length(r$panel)) paste0(". Panel: ", paste(unlist(r$panel), collapse = "; ")) else "",
                 if (length(ins)) paste0(". Built on: ", paste(ins, collapse = ", ")) else "")))   # no cost: reports carry no usage
  })
  img <- if (!is.null(map_png) && file.exists(map_png))
    h$div(class = "kg-landscape", h$h2("The map, by verdict"),
          h$img(src = paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(map_png, "raw", file.info(map_png)$size)))),
          h$div(class = "cap", "Green: settled. Amber: contested. Grey: unknown. Red: failed. White: not run."))
  body <- htmltools::tagList(
    h$style(".info-card p { white-space: normal; } table.dm th { word-break: normal; overflow-wrap: normal; }"),
    card("About this run",
      h$p(sprintf("%d questions were debated in dependency order: %d settled, %d contested, %d unknown%s.",
                  sum(counts[WB_STATUSES]), counts[["settled"]], counts[["contested"]], counts[["unknown"]],
                  if (counts[["failed"]] > 0) paste0(", ", counts[["failed"]], " failed") else "")),
      h$p("Each debate received the verdicts of the questions it depends on: settled findings as its working basis, ",
          "contested and unknown ones as open questions to argue conditionally."),
      h$p(sprintf("Run status: %s.", st$run_status %||% "?"))),
    if (!is.null(sm) && nzchar(sm$overview %||% "")) card("Where the decision stands",
      h$p(sm$overview),
      if (length(sm$hinges)) htmltools::tagList(h$p(h$b("The decision hinges on")), h$ul(lapply(unlist(sm$hinges), h$li))),
      if (length(sm$next_steps)) htmltools::tagList(h$p(h$b("What would reduce the uncertainty")), h$ul(lapply(unlist(sm$next_steps), h$li)))),
    h$h2("Verdicts in resolution order"),
    h$table(class = "dm", h$tr(h$th(style = "width:7%;", "Node"), h$th(style = "width:55%;", "Question"),
                               h$th(style = "width:12%;", "Verdict"), h$th(style = "width:10%;", "Conf."),
                               h$th(style = "width:16%;", "Mode")), rows),
    img,
    h$h2(class = if (is.null(img)) "newpage" else NULL, "Each question in detail"),
    nodes,
    h$h2("Caveats"),
    h$ul(h$li("Verdicts are a model's reading of each debate's synthesis, classified strictly: an unrefuted objection makes a question contested."),
         h$li("A wrong 'settled' verdict propagates to every question built on it. Check the settled findings that the most important issues rest on."),
         h$li("In controlled experiments, model panels tended to converge on the middle position. Treat a confident compromise with particular care.")))
  .html_doc(paste0("Decision Workbench: ", st$source %||% "map"), as.character(body),
            meta = paste0("Run created ", st$created %||% "", "  |  map: ", basename(st$map_path %||% "")))
}

workbench_report_text <- function(st, m) {
  status <- wb_status_of(st, m)
  L <- c(paste0("Source: ", st$source %||% ""), paste0("Run status: ", st$run_status %||% ""), "")
  if (!is.null(st$summary)) L <- c(L, "WHERE THE DECISION STANDS", st$summary$overview %||% "", "")
  for (id in m$order) {
    r <- st$results[[id]] %||% list()
    q <- if (startsWith(id, "S")) m$subs$question[m$subs$id == id] else m$issues$proposition[m$issues$id == id]
    L <- c(L, paste0(id, " [", status[[id]], "] ", q),
           if (nzchar(r$conclusion %||% "")) paste0("   ", r$conclusion),
           if (nzchar(r$dissent %||% "")) paste0("   Unrefuted objection: ", r$dissent), "")
  }
  paste(L, collapse = "\n")
}
