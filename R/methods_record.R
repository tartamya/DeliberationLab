# =============================================================================
# methods_record.R -- the debate as a reproducible experiment
# -----------------------------------------------------------------------------
# The user's request, 1 Jan 2027: a debate should record and answer the
# questions a reader asks of any experiment --
#   1. which exact models (and versions) took part;
#   2. what system prompts and role instructions they had;
#   3. whether they had identical source material;
#   4. whether they could research the web independently;
#   5. how references were verified;
#   6. how the rounds were structured;
#   7. how the consensus and minority positions were determined;
#   8. how replicate runs were configured;
#   9. whether independent human reviewers evaluated it.
#
# The PROTOCOL is recorded when a run starts (protocol_new: the settings, the
# shared material, each seat) and each seat's system prompt is captured as it
# is sent (protocol_note_prompt, through run_turn's on_prompt hook), so the
# record is what ran, not a reconstruction. methods_record() then answers the
# nine questions from the protocol and what the run produced (turns, usage
# log, consensus, claim register, replicates) plus the human review the user
# records. Each answer has a status: recorded / partly / not done -- a gap is
# stated, never filled in. Debates saved before 1 Jan 2027 have no protocol:
# their answers come from the turns alone and say so.
#
# Pure functions: no reactivity, no file I/O. The server (server/) records and renders.
# =============================================================================

.mr_md5 <- function(x) substr(digest::digest(paste(as.character(unlist(x)), collapse = "\n"), algo = "md5", serialize = FALSE), 1, 12)
.mr_s <- function(x) { v <- as.character(unlist(x)); if (!length(v) || is.na(v[1])) "" else paste(v, collapse = " ") }
.mr_n <- function(n, w) sprintf("%d %s%s", n, w, ifelse(n == 1, "", "s"))   # vectorised

#' The protocol of a run, recorded at its start.
#' @param settings list(mode, moderator, objective, n_rounds, auto_stop, temperature, max_tokens,
#'   reasoning_effort, language, use_cache, meta_provider, meta_model, cae_level, cae_judge, cae_model,
#'   rules_debate, rules_consensus, panel_design, dimensions)
#' @param shared list(topic, problem_details, critical_rules, objective_fragment)
#' @param agents the seats; cfg for web capability
protocol_new <- function(settings, shared, agents, cfg = NULL, app = list()) {
  seats <- lapply(agents %||% list(), function(a) list(
    name = .mr_s(a$name), role = .mr_s(a$role), provider = .mr_s(a$provider), model = .mr_s(a$model),
    expertise = .mr_s(a$expertise), reasoning = .mr_s(a$reasoning), evidence = .mr_s(a$evidence),
    constraints = nzchar(.mr_s(a$constraints)), dimension = .mr_s(a$dimension),
    rules = if (identical(a$apply_rules, FALSE)) "none" else if (nzchar(.mr_s(a$rules))) "own" else "shared",
    extra_instructions = nzchar(.mr_s(a$prompt)),
    history_view = .mr_s(a$history_view), digest_rounds = suppressWarnings(as.integer(a$digest_rounds %||% 0L)),
    web = if (is.null(cfg)) NA else isTRUE(tryCatch(provider_web_capable(cfg, .mr_s(a$provider)), error = function(e) FALSE)),
    system_prompt = "", prompt_md5 = character(0)))
  names(seats) <- vapply(seats, `[[`, "", "name")
  list(recorded_at = Sys.time(), settings = settings, app = app,
       shared = c(shared, list(md5 = .mr_md5(c(shared$topic, shared$problem_details)))),
       seats = seats, version = 1L)
}

#' A seat's system prompt as sent (the first one kept in full; every one fingerprinted).
protocol_note_prompt <- function(p, seat, msgs) {
  if (is.null(p) || is.null(p$seats[[seat]])) return(p)
  sys <- Filter(function(m) identical(m$role, "system"), msgs %||% list())
  txt <- if (length(sys)) .mr_s(sys[[1]]$content) else .mr_s(msgs[[1]]$content)
  h <- .mr_md5(txt)
  if (!nzchar(p$seats[[seat]]$system_prompt)) p$seats[[seat]]$system_prompt <- txt
  p$seats[[seat]]$prompt_md5 <- unique(c(p$seats[[seat]]$prompt_md5, h))
  p
}

# ---- the nine answers ----------------------------------------------------------------------
.mr_item <- function(id, q, status, lines) list(id = id, question = q, status = status, lines = lines[nzchar(lines)])
.mr_turns <- function(history) Filter(function(h) !isFALSE(h$ok) && !grepl("^\\[ERROR", .mr_s(h$text)), history %||% list())

.mr_models <- function(p, history, usage_log) {
  tt <- history %||% list(); seats <- if (!is.null(p)) p$seats else NULL
  names_all <- unique(c(names(seats), vapply(tt, function(h) .mr_s(h$agent), "")))
  per <- vapply(names_all, function(nm) {
    mine <- Filter(function(h) identical(.mr_s(h$agent), nm), tt)
    served <- if (length(mine)) table(vapply(mine, function(h) paste0(.mr_s(h$provider), " / ", if (nzchar(.mr_s(h$model))) .mr_s(h$model) else "?"), "")) else integer(0)
    conf <- if (!is.null(seats[[nm]])) paste0(seats[[nm]]$provider, " / ", if (nzchar(seats[[nm]]$model)) seats[[nm]]$model else "default") else ""
    sv <- if (length(served)) paste(sprintf("%s (%s)", names(served), .mr_n(as.integer(served), "turn")), collapse = "; ") else "no turns"
    paste0(nm, ": ", sv, if (nzchar(conf) && length(served) && !all(startsWith(names(served), paste0(seats[[nm]]$provider, " / ")))) paste0(" -- configured ", conf, "; a failover moved it") else "")
  }, "")
  meta <- Filter(function(u) !nzchar(.mr_s(u$agent)) && nzchar(.mr_s(u$call_type)), usage_log %||% list())
mt <- if (length(meta)) table(vapply(meta, function(u) paste0(.mr_s(u$call_type), ": ", .mr_s(u$provider), " / ", if (nzchar(.mr_s(u$model))) .mr_s(u$model) else "(model not reported)"), "")) else integer(0)
  st <- p$settings
  lines <- c(paste0("Debating seats (model as the provider reported it): "), paste0("  ", per),
             if (length(mt)) c("Other calls (planner, moderator, synthesis, checks):", paste0("  ", names(mt), " (", .mr_n(as.integer(mt), "call"), ")")),
             if (!is.null(st)) sprintf("Sampling: temperature %s, output limit %s tokens, reasoning effort %s%s.", .mr_s(st$temperature), .mr_s(st$max_tokens),
                                      if (nzchar(.mr_s(st$reasoning_effort))) .mr_s(st$reasoning_effort) else "default",
                                      if (isTRUE(st$use_cache)) "; cached replies allowed" else ""),
             "A name such as \"-latest\" is an alias: the provider may serve a newer model under it later.")
  .mr_item("models", "Which exact LLMs and model versions participated?",
           if (!length(tt)) "not done" else if (is.null(p) || any(vapply(tt, function(h) !nzchar(.mr_s(h$model)), logical(1)))) "partly" else "recorded", lines)
}

.mr_prompts <- function(p) {
  if (is.null(p) || isTRUE(p$reconstructed)) return(.mr_item("prompts", "What system prompts and role instructions were used?", "not done",
    "Not recorded: this debate was run before the app recorded its protocol (1 Jan 2027). The roster's roles are in the session, but not the prompts as sent."))
  sh <- p$shared
  seat_lines <- vapply(p$seats, function(s) paste0("  ", s$name, ": role ", s$role,
    if (nzchar(s$expertise)) paste0(", lens \"", s$expertise, "\"") else "", ", reasoning ", s$reasoning,
    if (nzchar(s$dimension)) paste0(", leads on ", s$dimension) else "",
    if (s$constraints) ", with a stay-in-role boundary" else "", "; rules: ", s$rules,
    if (s$extra_instructions) "; extra instructions" else "",
    if (length(s$prompt_md5)) paste0("; system prompt ", s$prompt_md5[1], if (length(s$prompt_md5) > 1) sprintf(" (changed: %d versions)", length(s$prompt_md5)) else " (same in every turn)") else "; no prompt captured"), "")
  got <- vapply(p$seats, function(s) length(s$prompt_md5) > 0, logical(1))
  .mr_item("prompts", "What system prompts and role instructions were used?",
           if (all(got)) "recorded" else if (any(got)) "partly" else "not done",
           c(sprintf("Each seat's system prompt was captured as sent; the full texts are in the reproducibility pack (Methods page). Mode \"%s\", objective \"%s\".",
                     .mr_s(p$settings$mode), .mr_s(p$settings$objective)),
             if (nzchar(.mr_s(sh$critical_rules))) sprintf("Critical rules (%s, fingerprint %s) were applied to the debate%s.", .mr_n(length(strsplit(.mr_s(sh$critical_rules), "\n")[[1]]), "line"),
                                                          .mr_md5(sh$critical_rules), if (isTRUE(p$settings$rules_consensus)) " and the synthesis" else "")
             else "No critical rules were applied to the debate.",
             seat_lines))
}

.mr_material <- function(p, history) {
  if (is.null(p)) return(.mr_item("material", "Were the models given identical source material?", "partly",
    "By the app's design every seat receives the same topic, problem details and transcript; this debate was run before the material was fingerprinted, so it cannot be confirmed."))
  sh <- p$shared; diff <- character(0)
  for (s in p$seats) {
    if (identical(s$history_view, "claims_digest") && isTRUE(s$digest_rounds > 0))
      diff <- c(diff, sprintf("%s saw a conclusion-free claims digest instead of the transcript in rounds 1-%d (its independent-audit window).", s$name, s$digest_rounds))
    if (!identical(s$rules, "shared")) diff <- c(diff, sprintf("%s had %s critical rules.", s$name, if (s$rules == "own") "its own" else "no"))
    if (s$extra_instructions) diff <- c(diff, sprintf("%s had extra instructions of its own.", s$name))
  }
  web <- Filter(function(s) isTRUE(s$web), p$seats)
  if (length(web)) diff <- c(diff, sprintf("%s could search the web, so %s material beyond what the others had.", paste(vapply(web, `[[`, "", "name"), collapse = ", "),
                                           if (length(web) == 1) "it could bring" else "they could bring"))
  .mr_item("material", "Were the models given identical source material?", if (isTRUE(p$reconstructed)) "partly" else "recorded",
           c(sprintf("Shared by every seat: the topic and the problem details (%s; fingerprint %s)%s, and the transcript as it grew.",
                     .mr_n(nchar(.mr_s(sh$problem_details)), "character"), sh$md5,
                     if (nzchar(.mr_s(sh$objective_fragment))) " with the objective's instructions" else ""),
             if (length(diff)) c("Differences between seats:", paste0("  ", diff)) else "No seat had material the others lacked.",
             if (isTRUE(p$reconstructed)) "Read from the saved settings: the debate ran before the material was fingerprinted as sent." else ""))
}

.mr_web <- function(p, history, cfg) {
  tt <- .mr_turns(history)
  seats <- if (!is.null(p)) p$seats else NULL
  nm <- unique(c(names(seats), vapply(tt, function(h) .mr_s(h$agent), "")))
  cap <- function(n) { if (!is.null(seats[[n]]) && !is.na(seats[[n]]$web)) return(isTRUE(seats[[n]]$web))
    pr <- unique(vapply(Filter(function(h) identical(.mr_s(h$agent), n), tt), function(h) .mr_s(h$provider), ""))
    !is.null(cfg) && any(vapply(pr, function(x) isTRUE(tryCatch(provider_web_capable(cfg, x), error = function(e) FALSE)), logical(1))) }
  srcd <- function(n) { m <- Filter(function(h) identical(.mr_s(h$agent), n), tt); c(sum(vapply(m, function(h) grepl("Sources:", .mr_s(h$text), fixed = TRUE), logical(1))), length(m)) }
  can <- nm[vapply(nm, cap, logical(1))]
  lines <- if (!length(can)) "No seat could search the web: every argument came from the models' training data and the material supplied."
           else c(sprintf("%s could search the web independently:", paste(can, collapse = ", ")),
                  vapply(can, function(n) { s <- srcd(n); sprintf("  %s: %d of %d turns returned sources", n, s[1], s[2]) }, ""),
                  if (length(setdiff(nm, can))) sprintf("The others (%s) argued from training data.", paste(setdiff(nm, can), collapse = ", ")))
  .mr_item("web", "Were they allowed independent web research?", if (length(nm)) "recorded" else "not done", lines)
}

.mr_refs <- function(history, cfg, cae, human) {
  f <- tryCatch(run_integrity(history %||% list(), cfg = cfg, cae = cae)$findings, error = function(e) list())
  pick <- function(n) { x <- Filter(function(y) identical(y$name, n), f); if (length(x)) sprintf("%s: %s.", n, x[[1]]$detail) else "" }
  has_cae <- !is.null(cae) && length(cae$claims)
  m <- if (has_cae) tryCatch(cae_metrics(cae), error = function(e) NULL) else NULL
  aud <- if (has_cae) length(cae$method_audits %||% list()) else 0L
  hum <- isTRUE("references" %in% (human$reviewed %||% character(0)))
  lines <- c("Automatic checks on every turn:", paste0("  ", c(pick("Citation integrity"), pick("Retrieval"), pick("Unsourced claims"))),
             if (has_cae) sprintf("Claim adjudication (%s level): %s registered, judged by %s / %s%s.", .mr_s(cae$level), .mr_n(m$claims_registered %||% length(cae$claims), "claim"),
                                  .mr_s(cae$judge$provider), .mr_s(cae$judge$model), if (isTRUE(m$overrides > 0)) sprintf("; %d status(es) overridden by hand", m$overrides) else "")
             else "Claim adjudication: not run -- no claim was checked against evidence by a judge.",
             if (has_cae && nzchar(pick("Sources"))) paste0("  ", pick("Sources")),
             if (aud) sprintf("Methodology audit: %s audited.", .mr_n(aud, "key source")) else "Methodology audit: not run.",
             if (hum) "A person checked references (Human review, below)." else "No person checked the references against their sources.")
  .mr_item("refs", "How were references verified?", if (has_cae && hum) "recorded" else if (has_cae || hum) "partly" else "partly", lines)
}

.mr_rounds <- function(p, history, cfg) {
  tt <- history %||% list(); st <- p$settings
  mode <- .mr_s(st$mode %||% "")
  mc <- if (!is.null(cfg) && nzchar(mode)) cfg_find(cfg$debate_modes, mode) else NULL
  rounds <- sort(unique(vapply(tt, function(h) suppressWarnings(as.integer(h$round %||% NA)), 1L)))
  per <- vapply(rounds, function(r) { m <- Filter(function(h) identical(as.integer(h$round), r), tt)
    paste0("round ", r, ": ", paste(vapply(m, function(h) .mr_s(h$agent), ""), collapse = " -> ")) }, "")
  mods <- sum(vapply(tt, function(h) !is.null(h$moderator), logical(1)))
  planned <- suppressWarnings(as.integer(st$n_rounds %||% NA))
  phases <- names(mc$phases %||% list()); seq <- unlist(lapply(mc$phase_sequence %||% list(), function(x) .mr_s(if (is.list(x)) x$name %||% x$phase %||% "" else x)))
  .mr_item("rounds", "How were the deliberation rounds structured?", if (length(tt)) if (is.null(p) || isTRUE(p$reconstructed)) "partly" else "recorded" else "not done",
           c(if (nzchar(mode)) sprintf("Mode: %s -- %s", mode, .mr_s(mc$suited_to %||% mc$description)) else "Mode: not recorded.",
             sprintf("Rounds: %d run%s%s.", length(rounds), if (!is.na(planned)) sprintf(" of %d planned", planned) else "",
                     if (isTRUE(st$auto_stop) && !is.na(planned) && length(rounds) < planned) " (stopped early when new ideas ran out)" else ""),
             if (length(seq)) sprintf("Staged protocol: %s.", paste(seq, collapse = " -> ")) else if (length(phases)) sprintf("Turn instructions by stage: %s.", paste(phases, collapse = ", ")),
             if (isTRUE(mc$independent_first_round)) "Round 1 was blind: each seat answered without seeing the others' round-1 turns." else "",
             "Speaking order:", paste0("  ", per),
             sprintf("Moderator (%s) summarised %s.", if (nzchar(.mr_s(st$moderator))) .mr_s(st$moderator) else "?", .mr_n(mods, "round"))))
}

.mr_consensus <- function(consensus, usage_log, p) {
  if (is.null(consensus)) return(.mr_item("consensus", "How were consensus and minority positions determined?", "not done", "No consensus was generated."))
  syn <- Filter(function(u) grepl("consensus|synthesis", .mr_s(u$call_type), ignore.case = TRUE), usage_log %||% list())
  who <- if (length(syn)) paste(unique(vapply(syn, function(u) paste0(.mr_s(u$provider), " / ", .mr_s(u$model)), "")), collapse = ", ") else "the meta provider (not on record)"
  a <- consensus$resolution_audit
  mr <- .mr_s(consensus$minority_report)
  dis <- nzchar(mr) && !grepl("^(none|no (minority|dissent)|n/?a)\\b", tolower(trimws(mr)))
  .mr_item("consensus", "How were consensus and minority positions determined?", "recorded",
           c(sprintf("No vote was taken. One synthesis call (%s) read the whole transcript%s and wrote the consensus, a minority report, open questions, recommendations and a verdict on a fixed six-point scale.",
                     who, if (!is.null(p) && isTRUE(p$settings$rules_consensus)) " under the critical rules" else ""),
             if (!is.null(a)) sprintf("Fixed rules then checked the verdict against how far the question was resolved: %s%s.", .mr_s(a$verdict_label %||% a$label),
                                      if (length(a$warnings %||% character(0))) paste0("; ", .mr_n(length(a$warnings), "warning")) else ""),
             if (dis) paste0("Minority position recorded: ", substr(mr, 1, 240), if (nchar(mr) > 240) "..." else "") else "No minority position was recorded.",
             "The consensus is a model's reading of the debate, not a measured agreement; the participants' final confidence figures are in the transcript."))
}

.mr_replicates <- function(rep, p) {
  if (is.null(rep) || !length(rep$runs)) return(.mr_item("replicates", "How were the replicated runs configured?", "not done",
    "Not run: this is a single run. Its verdict may not reproduce -- in the provider-shuffle study (31 Dec 2026) an identical rerun changed the verdict in 4 of 5 modes. Consensus tab, Replicates page."))
  s <- rep$settings %||% list(); ag <- rep$agreement %||% list()
  seats <- unique(lapply(rep$runs, function(r) sort(vapply(r$agents %||% list(), function(a) paste0(.mr_s(a$name), "@", .mr_s(a$provider)), ""))))
  .mr_item("replicates", "How were the replicated runs configured?", "recorded",
           c(sprintf("%s in all: the original and %s, run by the app's own loop and synthesis%s.", .mr_n(length(rep$runs), "run"), .mr_n(length(rep$runs) - 1L, "repeat"),
                     if (nzchar(.mr_s(rep$aborted))) paste0(" (stopped: ", .mr_s(rep$aborted), ")") else ""),
             sprintf("Held the same: mode %s, %s rounds, moderator %s, objective %s, synthesis %s.", .mr_s(s$mode), .mr_s(s$rounds), .mr_s(s$moderator), .mr_s(s$objective), .mr_s(s$meta)),
             if (length(seats) == 1) "The same seats on the same providers in every run; only the models' own randomness varied." else "The seating differed between runs.",
             sprintf("Runs compared by %s; verdict %s.", if (identical(ag$method, "words")) "shared words (the grouping call failed)" else "a grouping call",
                     if (isTRUE(ag$verdict_stable)) "the same in every run" else "not the same in every run")))
}

.mr_human <- function(h, cae, decisions) {
  ov <- if (!is.null(cae) && length(cae$claims)) sum(vapply(cae$claims, function(c) isTRUE(c$overridden), logical(1))) else 0L
  dec <- length(decisions %||% list())
  rv <- Filter(function(r) nzchar(.mr_s(r$name)), h$reviewers %||% list())
  ai <- "Every other evaluation here (moderator, synthesis, judge, checks) was made by an AI model or a fixed rule."
  if (!length(rv)) return(.mr_item("human", "Were the evaluations performed by independent human reviewers?", if (ov || dec) "partly" else "not done",
    c("No human review recorded (Methods page: Human review).", if (ov) sprintf("A person overrode %s by hand.", .mr_n(ov, "claim status")),
      if (dec) sprintf("%s recorded at the approval gates.", .mr_n(dec, "decision")), ai)))
  ind <- vapply(rv, function(r) isTRUE(r$independent), logical(1))
  .mr_item("human", "Were the evaluations performed by independent human reviewers?", if (any(ind)) "recorded" else "partly",
           c(vapply(rv, function(r) sprintf("%s%s -- %s", .mr_s(r$name), if (nzchar(.mr_s(r$role))) paste0(" (", .mr_s(r$role), ")") else "",
                                            if (isTRUE(r$independent)) "independent: not involved in setting up or running this debate" else "not independent: involved in the debate"), ""),
             if (length(h$reviewed)) sprintf("Reviewed: %s%s.", paste(h$reviewed, collapse = ", "), if (nzchar(.mr_s(h$date))) paste0(", on ", .mr_s(h$date)) else ""),
             if (nzchar(.mr_s(h$findings))) paste0("Findings: ", .mr_s(h$findings)),
             if (ov) sprintf("A person overrode %s by hand.", .mr_n(ov, "claim status")), ai))
}

#' The nine answers. Each: list(id, question, status = recorded | partly | not done, lines).
methods_record <- function(protocol, history, usage_log = list(), consensus = NULL, cae = NULL, replicates = NULL,
                           human = NULL, decisions = list(), cfg = NULL) {
  items <- list(.mr_models(protocol, history, usage_log), .mr_prompts(protocol), .mr_material(protocol, history),
                .mr_web(protocol, history, cfg), .mr_refs(history, cfg, cae, human), .mr_rounds(protocol, history, cfg),
                .mr_consensus(consensus, usage_log, protocol), .mr_replicates(replicates, protocol), .mr_human(human, cae, decisions))
  st <- vapply(items, `[[`, "", "status")
  list(items = items, n_recorded = sum(st == "recorded"), n_partly = sum(st == "partly"), n_missing = sum(st == "not done"),
       protocol = !is.null(protocol), app = protocol$app, recorded_at = protocol$recorded_at)
}

.MR_NOTE <- paste("LLM outputs vary from run to run (at any temperature above zero, and providers update models behind the same name):",
                  "this record lets the same protocol be run again; the Replicates page measures how much the result moves.")
.mr_head <- function(rec) {
  a <- rec$app %||% list()
  paste0(if (length(a)) paste0(.mr_s(a$version), if (nzchar(.mr_s(a$r))) paste0("; ", .mr_s(a$r)) else "", if (nzchar(.mr_s(a$config))) paste0("; configuration ", .mr_s(a$config)) else "") else "App version not recorded (run before 1 Jan 2027).",
         if (!is.null(rec$recorded_at)) paste0("; protocol recorded ", format(rec$recorded_at, "%d %b %Y %H:%M")) else "")
}

methods_text <- function(rec) {
  if (is.null(rec)) return("")
  out <- c("METHODS AND REPRODUCIBILITY", paste0("  ", .mr_head(rec)),
           sprintf("  %d of 9 questions answered in full, %d in part, %d not done.", rec$n_recorded, rec$n_partly, rec$n_missing))
  for (k in seq_along(rec$items)) { it <- rec$items[[k]]
    out <- c(out, "", sprintf("  %d. %s [%s]", k, it$question, toupper(it$status)), paste0("     ", it$lines)) }
  paste(c(out, "", paste0("  ", .MR_NOTE)), collapse = "\n")
}

methods_html <- function(rec) {
  if (is.null(rec)) return(NULL)
  h <- htmltools::tags
  col <- c(recorded = "#1E8449", partly = "#B9770E", `not done` = "#C0392B")
  lab <- c(recorded = "RECORDED", partly = "PARTLY", `not done` = "NOT DONE")
  h$div(class = "info-card", style = paste0("border-left-color:", if (rec$n_missing) "#B9770E" else "#1E8449", ";"),
    h$h5("Methods and reproducibility"),
    h$p(class = "small text-muted", style = "margin:2px 0 6px 0;", .mr_head(rec)),
    h$p(style = "margin:2px 0 8px 0;", sprintf("%d of 9 questions answered in full, %d in part, %d not done.", rec$n_recorded, rec$n_partly, rec$n_missing)),
    h$ol(style = "padding-left:1.2em;", lapply(rec$items, function(it) h$li(style = "margin-bottom:8px;",
      h$b(it$question), " ", h$span(style = paste0("font-size:0.75em; font-weight:700; color:", col[[it$status]], ";"), lab[[it$status]]),
      h$div(class = "small", style = "white-space:pre-wrap; margin-top:2px;", paste(it$lines, collapse = "\n"))))),
    h$p(class = "text-muted", style = "font-size:0.82em; margin:0;", .MR_NOTE))
}

#' Everything needed to run the debate again: the record, the settings, the shared material
#' and every seat's system prompt in full.
methods_pack_text <- function(rec, protocol) {
  if (is.null(rec)) return("")
  out <- c("DELIBERATION LAB -- REPRODUCIBILITY PACK", strrep("=", 40), "", methods_text(rec), "")
  if (is.null(protocol)) return(paste(c(out, "No protocol was recorded for this debate (run before 1 Jan 2027)."), collapse = "\n"))
  st <- protocol$settings
  out <- c(out, "SETTINGS", paste0("  ", names(st), ": ", vapply(st, .mr_s, "")), "",
           "SHARED MATERIAL", "--- topic ---", .mr_s(protocol$shared$topic), "--- problem details ---", .mr_s(protocol$shared$problem_details),
           "--- critical rules ---", if (nzchar(.mr_s(protocol$shared$critical_rules))) .mr_s(protocol$shared$critical_rules) else "(none)", "")
  for (s in protocol$seats) out <- c(out, sprintf("SYSTEM PROMPT -- %s (%s / %s; fingerprint %s)", s$name, s$provider, if (nzchar(s$model)) s$model else "default",
                                                  if (length(s$prompt_md5)) s$prompt_md5[1] else "none"),
                                     if (nzchar(s$system_prompt)) s$system_prompt else "(not captured: the seat had no turn)", "")
  paste(c(out, "Each turn's user message (the transcript so far and the turn's instruction) is not repeated here: it is the transcript itself."), collapse = "\n")
}

#' A human review as the Methods page records it.
human_review_new <- function(names_text, independent, reviewed, date, findings) {
  nm <- trimws(unlist(strsplit(.mr_s(names_text), "\n|;")))
  nm <- nm[nzchar(nm)]
  reviewers <- lapply(nm, function(x) { parts <- trimws(strsplit(x, "\\s+(--|[-\u2013\u2014])\\s+|,\\s*")[[1]])
    list(name = parts[1], role = if (length(parts) > 1) paste(parts[-1], collapse = ", ") else "", independent = isTRUE(independent)) })
  list(reviewers = reviewers, reviewed = as.character(unlist(reviewed)), date = .mr_s(date), findings = trimws(.mr_s(findings)), saved_at = Sys.time())
}

#' For a debate saved before protocols were recorded: what its saved settings say, marked
#' as reconstructed (no prompts were captured, the material was not fingerprinted then).
protocol_from_saved <- function(state, cfg = NULL) {
  cf <- state$config %||% list()
  p <- protocol_new(settings = list(mode = .mr_s(cf$mode), moderator = .mr_s(cf$moderator), objective = .mr_s(cf$objective),
                                    n_rounds = cf$n_rounds, auto_stop = cf$auto_stop, temperature = cf$temperature, max_tokens = cf$max_tokens,
                                    reasoning_effort = .mr_s(cf$reasoning_effort_idx), language = .mr_s(cf$language),
                                    meta_provider = .mr_s(cf$meta_provider), meta_model = .mr_s(cf$meta_model),
                                    cae_level = .mr_s(cf$cae_live_level), rules_debate = !identical(state$apply_rules_debate, FALSE),
                                    rules_consensus = !identical(state$apply_rules_consensus, FALSE), panel_design = .mr_s(cf$panel_design)),
                    shared = list(topic = .mr_s(state$topic %||% cf$topic), problem_details = .mr_s(state$problem_details),
                                  critical_rules = if (identical(state$apply_rules_debate, FALSE)) "" else .mr_s(state$critical_rules)),
                    agents = state$agents, cfg = cfg)
  p$reconstructed <- TRUE; p$recorded_at <- NULL
  p
}
