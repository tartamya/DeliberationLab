# =============================================================================
# claim_adjudicator.R -- Claim Adjudication Engine (CAE), part 3 of 3
# -----------------------------------------------------------------------------
# Decides the defensible STATUS of each registered claim, and keeps the record
# of why. Division of labour (spec 20.8, "hybrid"):
#
#   * The JUDGE -- an LLM on a provider that did NOT sit on the panel -- reads
#     each claim's record (its challenges, the claimant's answers, the cited
#     evidence) and grades it: how strong each objection is, whether each answer
#     actually addresses its objection, how strong the evidence is on each side,
#     what observation would falsify the claim. It PROPOSES a status.
#   * DETERMINISTIC RULES decide. The hard gates (spec 21) and the decision
#     sequence (spec 23) are plain R. The judge may make a verdict MORE cautious
#     than the rules allow; it can never promote a claim past them.
#   * Every status change goes through the state machine (spec 12) and leaves an
#     append-only history record. An adjudication without reasons is invalid.
#
# Procedural vs final: a claim never independently challenged stays
# CHALLENGE_REQUIRED (shown as "not adjudicated"); that is not the same as a
# claim examined and found UNRESOLVED.
# =============================================================================

CLAIM_STATUSES <- c("PROPOSED", "CHALLENGE_REQUIRED", "UNDER_REVIEW", "SUPPORTED", "CONTRADICTED",
                    "CONTESTED", "UNRESOLVED", "MODIFIED", "WITHDRAWN", "SUPERSEDED")
CAE_PROCEDURAL_STATUSES <- c("PROPOSED", "CHALLENGE_REQUIRED", "UNDER_REVIEW")
CAE_FINAL_STATUSES <- setdiff(CLAIM_STATUSES, CAE_PROCEDURAL_STATUSES)
FALSIFICATION_TYPES <- c("EMPIRICAL", "STATISTICAL", "CAUSAL", "LOGICAL", "PREDICTIVE", "NORMATIVE")
FALSIFICATION_STATUSES <- c("NOT_TESTED", "TESTED_NOT_SATISFIED", "SATISFIED", "PARTIALLY_SATISFIED",
                            "INCONCLUSIVE", "NOT_APPLICABLE")
# Plain-language falsification outcomes the judge reports -> the spec's statuses.
.FALSIFICATION_RESULT_MAP <- list(CLAIM_FAILED = "SATISFIED", CLAIM_SURVIVED = "TESTED_NOT_SATISFIED",
                                  MIXED = "PARTIALLY_SATISFIED", INCONCLUSIVE = "INCONCLUSIVE",
                                  NOT_TESTED = "NOT_TESTED", NOT_APPLICABLE = "NOT_APPLICABLE")
# Claim types whose truth turns on evidence: they need traceable supporting
# evidence and (when critical) an operational falsification condition.
CAE_EVIDENTIAL_TYPES <- c("EMPIRICAL", "CAUSAL", "MECHANISTIC", "STATISTICAL", "PREDICTIVE")

# Permitted transitions (spec 12.2), complete.
CLAIM_TRANSITIONS <- list(
  PROPOSED           = c("CHALLENGE_REQUIRED", "WITHDRAWN"),
  CHALLENGE_REQUIRED = c("UNDER_REVIEW", "UNRESOLVED", "WITHDRAWN"),
  UNDER_REVIEW       = c("SUPPORTED", "CONTRADICTED", "CONTESTED", "UNRESOLVED", "MODIFIED", "WITHDRAWN"),
  SUPPORTED          = c("CONTESTED", "CONTRADICTED", "MODIFIED", "SUPERSEDED"),
  CONTRADICTED       = c("CONTESTED", "MODIFIED", "SUPERSEDED"),
  CONTESTED          = c("SUPPORTED", "CONTRADICTED", "UNRESOLVED", "MODIFIED", "WITHDRAWN"),
  UNRESOLVED         = c("UNDER_REVIEW", "SUPPORTED", "CONTRADICTED", "CONTESTED", "MODIFIED", "WITHDRAWN"),
  MODIFIED           = c("CHALLENGE_REQUIRED", "UNDER_REVIEW", "SUPERSEDED"),
  WITHDRAWN          = c("SUPERSEDED"),
  SUPERSEDED         = character(0))

# Default adjudication policy (spec 24). The debate's settings may override it.
CAE_DEFAULT_POLICY <- list(minimum_criticality = "MATERIAL", challenge_quality_threshold = 2L,
                           require_claimant_response = TRUE, require_falsification = TRUE,
                           require_scope_definition = TRUE, allow_unresolved_verdict = TRUE,
                           judge_batch_size = 6L,
                           # Step 3: a CRITICAL evidential claim is SUPPORTED only if at least one
                           # supporting source was FOUND in Crossref / Semantic Scholar / OpenAlex
                           # (applies only when the sources were actually checked).
                           require_found_source_critical = TRUE)

#' Stop with a clear message unless current -> new is a permitted transition.
validate_claim_transition <- function(current_status, new_status) {
  if (!(current_status %in% names(CLAIM_TRANSITIONS)))
    stop("Invalid claim status: ", current_status)
  if (!(new_status %in% CLAIM_TRANSITIONS[[current_status]]))
    stop("Invalid claim status transition: ", current_status, " -> ", new_status)
  TRUE
}

#' Change a claim's status (spec 20.9): validate, record previous and new status,
#' reason, trigger and round, append to history. `override = TRUE` is the human
#' override path: any final status is allowed, and the record says so.
update_claim_status <- function(cae, claim_id, new_status, reason, trigger, round = NA,
                                operator = NULL, override = FALSE) {
  cl <- cae$claims[[claim_id]]
  if (is.null(cl)) stop("update_claim_status: unknown claim ", claim_id)
  if (!nzchar(reason %||% "")) stop("update_claim_status: a reason is required")
  if (!(new_status %in% CLAIM_STATUSES)) stop("update_claim_status: unknown status ", new_status)
  prev <- cl$resolution_status
  if (identical(prev, new_status)) return(cae)
  if (!isTRUE(override)) validate_claim_transition(prev, new_status)
  cae <- .cae_history(cae, claim_id, prev, new_status, reason, trigger, round, operator, override)
  cae$claims[[claim_id]]$resolution_status <- new_status
  cae$claims[[claim_id]]$updated_at <- Sys.time()
  cae
}

# Walk a claim to `target` along permitted transitions, recording each step.
# From a procedural status the canonical road is PROPOSED -> CHALLENGE_REQUIRED
# -> UNDER_REVIEW -> final; every intermediate step is a real history record.
.walk_status <- function(cae, claim_id, target, reason, trigger, round) {
  for (i in 1:4) {
    cur <- cae$claims[[claim_id]]$resolution_status
    if (identical(cur, target)) break
    nxt <- if (target %in% CLAIM_TRANSITIONS[[cur]]) target
           else if (identical(cur, "PROPOSED")) "CHALLENGE_REQUIRED"
           else if (cur %in% c("CHALLENGE_REQUIRED", "MODIFIED")) "UNDER_REVIEW"
           else stop("No permitted path from ", cur, " to ", target)
    why <- if (identical(nxt, target)) reason
           else if (identical(nxt, "CHALLENGE_REQUIRED")) "In-scope claim: an independent challenge is mandatory"
           else if (identical(cur, "MODIFIED")) "The narrowed claim is judged"
           else "Challenge on record; claim under review"
    trig <- if (identical(nxt, target)) trigger
            else if (identical(nxt, "CHALLENGE_REQUIRED")) "MANDATORY_CHALLENGE" else "CHALLENGE_RECORDED"
    cae <- update_claim_status(cae, claim_id, nxt, why, trig, round)
  }
  cae
}

# ---- hard gates (spec 20.7 / 21) ---------------------------------------------------

#' Deterministic acceptance gates for one claim. `assessment` is the judge's
#' normalised assessment (see .normalise_judgement); `challenges`/`responses`
#' are the claim's records with grades and adequacy filled in.
evaluate_hard_gates <- function(claim, challenges, responses, assessment, falsifications,
                                policy = CAE_DEFAULT_POLICY, evidence = NULL, sources_checked = FALSE) {
  # `evidence`: this claim's evidence records (named by id). NULL = statuses
  # unknown (before step 3, or a caller that does not pass them): all usable.
  usable <- function(ids) if (is.null(evidence)) ids else
    ids[vapply(ids, function(i) { e <- evidence[[i]]; !is.null(e) && is.null(e$merged_into) && !isTRUE(e$withdrawn) &&
      !((e$verification_status %||% "NOT_VERIFIED") %in% c("NOT_FOUND", "MISMATCH")) }, logical(1))]
  # A preprint with no known published version is not peer reviewed: it is
  # weighed like any source, but cannot by itself be the found source a critical
  # claim needs (the user's choice, 2026-12-24).
  found_support <- function() any(vapply(claim$supporting_evidence_ids, function(i) { e <- evidence[[i]]
    !is.null(e) && identical(e$verification_status, "FOUND") && !identical(e$finding_check, "CONTRADICTED_BY_ABSTRACT") &&
      !source_is_preprint(e$matched_record) && is.null(e$merged_into) && !isTRUE(e$withdrawn) }, logical(1)))
  thr <- policy$challenge_quality_threshold %||% 2L
  grade <- function(ch) as.integer(ch$quality_grade %||% 0L)
  substantive <- Filter(function(ch) grade(ch) >= thr && isTRUE(ch$independent), challenges)
  answered <- function(ch) length(.claimant_answers(ch, responses)) > 0
  adequately <- function(ch) any(vapply(.claimant_answers(ch, responses), function(x) isTRUE(x$adequate), logical(1)))
  decisive <- Filter(function(ch) grade(ch) >= 4L, challenges)
  evidential <- claim$claim_type %in% CAE_EVIDENTIAL_TYPES
  gates <- list(
    claim_scope_defined = !isTRUE(policy$require_scope_definition) || isTRUE(assessment$scope_defined) ||
      nzchar(claim$scope$population %||% "") || nzchar(claim$scope$context %||% ""),
    challenge_completed = length(substantive) > 0 || isTRUE(assessment$no_credible_counterargument),
    claimant_response_recorded = !isTRUE(policy$require_claimant_response) ||
      (!identical(claim$proposer_agent, CAE_TOPIC_AGENT) && all(vapply(substantive, answered, logical(1)))),
    decisive_objections_addressed = all(vapply(decisive, adequately, logical(1))),
    evidence_traceable = !evidential || length(usable(claim$supporting_evidence_ids)) > 0,
    opposing_evidence_considered = !is.null(assessment$opposing_strength),
    falsification_defined = !isTRUE(policy$require_falsification) || !evidential ||
      !identical(claim$criticality, "CRITICAL") || length(falsifications) > 0,
    provenance_complete = nzchar(claim$proposer_agent %||% "") && !is.na(claim$round_created %||% NA))
  # The strict source rule applies only if at least one of this claim's
  # supporting sources was actually checked: a claim whose sources could not be
  # looked up (outage, time limit) is not penalised for it (review, 2026-12-14).
  checked_any <- !is.null(evidence) && any(vapply(claim$supporting_evidence_ids, function(i) {
    st <- evidence[[i]]$verification_status %||% "NOT_VERIFIED"; !identical(st, "NOT_VERIFIED") }, logical(1)))
  if (isTRUE(policy$require_found_source_critical) && isTRUE(sources_checked) && checked_any &&
      evidential && identical(claim$criticality, "CRITICAL"))
    gates$source_found_in_database <- found_support()
  failed <- names(gates)[!vapply(gates, isTRUE, logical(1))]
  list(all_passed = !length(failed), gates = gates, failed_gates = failed)
}

# The claimant's answers to one objection: a response linked to it directly,
# or the one recorded on the challenge (an assigned answer may cover several
# objections to the same claim at once).
.claimant_answers <- function(ch, responses) {
  Filter(function(x) isTRUE(x$by_claimant) && (identical(x$challenge_id, ch$challenge_id) ||
           identical(x$response_id, ch$response_id %||% "") || ch$challenge_id %in% (x$also_answers %||% character(0))),
         responses)
}

# ---- decision (spec 23) ---------------------------------------------------------------

.strength_rank <- function(s) match(s %||% "NONE", EVIDENCE_STRENGTHS) - 1L

#' The rule-based status for one claim. Pure: no LLM, no store. Returns
#' list(status, reasons, rule). The judge's proposal is applied afterwards and
#' only in the cautious direction (see .apply_judge_caution).
determine_resolution_status <- function(claim, gates, assessment, challenges, responses, falsifications,
                                        policy = CAE_DEFAULT_POLICY, evidence = NULL) {
  # Opposing sources that count: a source shown not to exist cannot refute anything.
  opp_usable <- if (is.null(evidence)) claim$opposing_evidence_ids else
    claim$opposing_evidence_ids[vapply(claim$opposing_evidence_ids, function(i) { e <- evidence[[i]]
      !is.null(e) && is.null(e$merged_into) && !isTRUE(e$withdrawn) &&
        !((e$verification_status %||% "NOT_VERIFIED") %in% c("NOT_FOUND", "MISMATCH")) }, logical(1))]
  thr <- policy$challenge_quality_threshold %||% 2L
  claimant <- Filter(function(r) isTRUE(r$by_claimant), responses)
  rtype <- function(t) any(vapply(claimant, function(r) identical(r$response_type, t), logical(1)))
  adequately_answered <- function(ch) any(vapply(.claimant_answers(ch, responses), function(r) isTRUE(r$adequate), logical(1)))
  grade <- function(ch) as.integer(ch$quality_grade %||% 0L)

  # 1. The claimant withdrew it.
  if (rtype("WITHDRAW")) return(list(status = "WITHDRAWN", rule = "withdrawn",
                                     reasons = "The proponent withdrew the claim."))
  # 2. Contradiction needs no defence and no gates (spec 21.1): the absence of
  #    a reply must not protect a demonstrably false claim.
  sat <- Filter(function(f) identical(f$evaluation_status, "SATISFIED") && length(f$evaluation_evidence_ids) > 0, falsifications)
  if (length(sat)) return(list(status = "CONTRADICTED", rule = "falsified",
                               reasons = paste0("Falsification condition met by linked evidence: ", sat[[1]]$falsification_statement)))
  if (isTRUE(assessment$decisive_opposing_evidence) && identical(assessment$opposing_strength, "STRONG") &&
      length(opp_usable) > 0)
    return(list(status = "CONTRADICTED", rule = "decisive_evidence",
                reasons = c("Strong, decisive opposing evidence is on record within the claim's scope.",
                            assessment$opposing_rationale %||% character(0))))
  fatal <- Filter(function(ch) grade(ch) >= 4L && ch$challenge_type %in% c("LOGICAL", "STATISTICAL") &&
                    !adequately_answered(ch), challenges)
  if (length(fatal)) return(list(status = "CONTRADICTED", rule = "decisive_logic",
                                 reasons = paste0("Decisive ", tolower(fatal[[1]]$challenge_type),
                                                  " objection left unrebutted (", fatal[[1]]$challenge_id, "): ",
                                                  fatal[[1]]$challenge_text)))
  # 3. Never independently challenged: procedural, not a verdict.
  if (!isTRUE(gates$gates$challenge_completed))
    return(list(status = "CHALLENGE_REQUIRED", rule = "not_challenged",
                reasons = "No substantive independent challenge, and no documented finding that none exists."))
  # 4. The claimant narrowed or partly conceded it. That is recorded (the claim
  #    passes through MODIFIED, its original wording kept), and the NARROWED
  #    claim is then judged by rules 5-7 like any other. It used to stop here
  #    as MODIFIED, so a narrowed claim never got a verdict and later strong
  #    objections were ignored (review, 2026-12-13).
  rev <- Filter(function(r) r$response_type %in% c("REVISE", "PARTIAL_CONCESSION") && nzchar(r$modified_claim_text %||% ""), claimant)
  revised <- if (length(rev)) rev[[length(rev)]]$modified_claim_text else NULL
  tag <- function(out) {
    if (is.null(revised)) return(out)
    out$revised <- TRUE; out$modified_text <- revised
    out$reasons <- c(paste0("The proponent narrowed the claim under challenge to: ", revised,
                            " -- the verdict below is on the narrowed claim."), out$reasons)
    out
  }
  # 5. A strong objection still stands.
  open_strong <- Filter(function(ch) grade(ch) >= 3L && !adequately_answered(ch), challenges)
  if (length(open_strong)) return(tag(list(status = "CONTESTED", rule = "open_objection",
                                       reasons = paste0("Strong objection not adequately answered (", open_strong[[1]]$challenge_id,
                                                        "): ", open_strong[[1]]$challenge_text))))
  # 6. A gate failed: not acceptable, but not refuted either.
  if (!isTRUE(gates$all_passed))
    return(tag(list(status = "UNRESOLVED", rule = "gates",
                reasons = paste0("Acceptance gate(s) not met: ", paste(gsub("_", " ", gates$failed_gates), collapse = ", "), "."))))
  # 7. Evidence decides.
  if (isTRUE(assessment$evidence_insufficient) || .strength_rank(assessment$supporting_strength) < 2L)
    return(tag(list(status = "UNRESOLVED", rule = "insufficient_evidence",
                reasons = c("Evidence is insufficient for a defensible determination.",
                            assessment$supporting_rationale %||% character(0)))))
  tag(list(status = "SUPPORTED", rule = "survived",
       reasons = c("Survived independent challenge within its stated scope, with at least moderate supporting evidence.",
                   assessment$supporting_rationale %||% character(0))))
}

# The judge may only make the verdict MORE cautious than the rules.
.apply_judge_caution <- function(rule_out, proposed) {
  if (is.na(proposed) || identical(proposed, rule_out$status)) return(rule_out)
  if (identical(rule_out$status, "SUPPORTED") && proposed %in% c("CONTESTED", "UNRESOLVED")) {
    rule_out$status <- proposed
    rule_out$reasons <- c(rule_out$reasons, paste0("The judge judged it ", proposed, " -- more cautious than the rules require, so that stands."))
    return(rule_out)
  }
  if (identical(proposed, "CONTRADICTED") && identical(rule_out$status, "SUPPORTED")) {
    rule_out$status <- "CONTESTED"
    rule_out$reasons <- c(rule_out$reasons, "The judge proposed CONTRADICTED, but the rule conditions for a contradiction are not met; recorded as CONTESTED.")
    return(rule_out)
  }
  rule_out$reasons <- c(rule_out$reasons, paste0("The judge proposed ", proposed, "; the rules decide ", rule_out$status, "."))
  rule_out
}

# ---- the judge call ------------------------------------------------------------------

# One claim's full record, as text for the judge.
.claim_dossier <- function(cae, id) {
  c <- cae$claims[[id]]
  sc <- c$scope
  lines <- c(sprintf("=== %s [%s, %s] proposed by %s in round %d", id, c$claim_type, c$criticality,
                     c$proposer_agent, c$round_created),
             paste0("Claim: ", c$current_text),
             if (!identical(c$current_text, c$claim_text)) paste0("Originally: ", c$claim_text),
             sprintf("Scope: population=%s; context=%s; conditions=%s", if (nzchar(sc$population)) sc$population else "(unstated)",
                     if (nzchar(sc$context)) sc$context else "(unstated)",
                     if (length(sc$conditions)) paste(sc$conditions, collapse = "; ") else "(none)"),
             if (length(c$assumptions)) paste0("Assumptions: ", paste(c$assumptions, collapse = "; ")))
  for (h in c$challenge_ids) {
    ch <- cae$challenges[[h]]
    lines <- c(lines, sprintf("  %s (%s, by %s, round %d): %s%s%s", h, ch$challenge_type, ch$challenger_agent,
                              ch$round_created, ch$challenge_text,
                              if (nzchar(ch$counterexample)) paste0(" | counterexample: ", ch$counterexample) else "",
                              if (nzchar(ch$scope_objection)) paste0(" | scope: ", ch$scope_objection) else ""))
  }
  for (r in c$response_ids) {
    rp <- cae$responses[[r]]
    lines <- c(lines, sprintf("  %s answers %s (%s, by %s%s, round %d): %s%s", r,
                              paste(c(rp$challenge_id %||% "(no open challenge)", rp$also_answers %||% character(0)), collapse = ", "),
                              rp$response_type, rp$responding_agent, if (isTRUE(rp$by_claimant)) ", the claimant" else ", NOT the claimant",
                              rp$round_created, rp$response_text,
                              if (nzchar(rp$modified_claim_text)) paste0(" | narrowed claim: ", rp$modified_claim_text) else ""))
  }
  for (d in c$no_objection_found %||% list())
    lines <- c(lines, sprintf("  %s (round %d) was asked to challenge it and found NO credible objection: %s",
                              d$agent, d$round, d$rationale))
  for (t in Filter(function(t) identical(t$claim_id, id), cae$tasks %||% list()))
    lines <- c(lines, sprintf("  Assignment %s: %s to %s in round %d -- %s", t$task_id,
                              if (identical(t$task_type, "CITATION")) paste("fix citation", t$evidence_id) else
                              if (identical(t$task_type, "COUNTERARGUMENT")) "challenge" else
                                paste("answer", paste(t$challenge_ids %||% t$challenge_id, collapse = ", ")),
                              t$assigned_agent, t$round_assigned, t$outcome %||% tolower(t$status)))
  # The moderator's reasoning flags on this claim's argument (R/argument_check.R, phase 4).
  if (exists("arg_dossier_lines", mode = "function")) lines <- c(lines, arg_dossier_lines(cae$argument_flags, c))
  for (e in c(c$supporting_evidence_ids, c$opposing_evidence_ids)) {
    ev <- cae$evidence[[e]]
    dir <- if (e %in% c$supporting_evidence_ids) "SUPPORTS" else "OPPOSES"
    mr <- ev$matched_record
    lines <- c(lines, sprintf("  %s %s (%s, database check: %s, cited by %s): %s%s%s%s", e, dir, ev$source_type,
                              ev$verification_status %||% "NOT_VERIFIED", ev$cited_by %||% "?", ev$source_title,
                              if (nzchar(ev$extracted_finding %||% "")) paste0(" -- finding as cited: ", ev$extracted_finding) else "",
                              if (!is.null(mr)) sprintf(" | database record: \"%s\" (%s, %s%s)", mr$title, if (is.na(mr$year %||% NA)) "?" else mr$year,
                                                       mr$venue %||% "", if (source_is_preprint(mr)) paste0("; ", source_preprint_label) else "") else "",
                              if (!is.null(ev$finding_check)) paste0(" | abstract check: ", ev$finding_check,
                                                                      if (!is.null(ev$finding_quote)) paste0(" -- \"", ev$finding_quote, "\"") else "") else ""))
  }
  paste(lines[nzchar(lines)], collapse = "\n")
}

# Validate one judgement against the claim's real records: unknown ids are
# ignored, values outside the vocabularies are dropped, grades clamped.
.normalise_judgement <- function(j, claim, cae) {
  num <- function(x, lo, hi) { v <- suppressWarnings(as.numeric(.cae_str(x))); if (is.na(v)) NA else max(lo, min(hi, v)) }
  ch_grades <- list()
  for (g in j$challenges %||% list()) {
    id <- .cae_str(g$id)
    if (id %in% claim$challenge_ids) ch_grades[[id]] <- list(grade = as.integer(round(num(g$grade, 0, 4))),
                                                             rationale = .cae_str(g$rationale))
  }
  rs_adequacy <- list()
  for (r in j$responses %||% list()) {
    id <- .cae_str(r$id)
    if (id %in% claim$response_ids) rs_adequacy[[id]] <- list(adequate = isTRUE(as.logical(r$adequate)),
                                                              rationale = .cae_str(r$rationale))
  }
  known_ev <- c(claim$supporting_evidence_ids, claim$opposing_evidence_ids)
  fals <- lapply(j$falsification %||% list(), function(f) {
    # The judge reports the OUTCOME in plain words (CLAIM_FAILED / CLAIM_SURVIVED
    # / MIXED ...). The spec's own terms are ambiguous to a model: on the first
    # real run (2026-12-13) a judge marked "SATISFIED" meaning "the test passed",
    # which reads as "the claim is falsified". The mapping is done here, in code.
    res <- .cae_vocab(f$result, names(.FALSIFICATION_RESULT_MAP))
    st <- if (!is.na(res)) .FALSIFICATION_RESULT_MAP[[res]] else .cae_vocab(f$status, FALSIFICATION_STATUSES, "NOT_TESTED")
    ev <- intersect(.cae_chr(f$evidence_ids), known_ev)
    note <- NULL
    if (st %in% c("SATISFIED", "PARTIALLY_SATISFIED", "TESTED_NOT_SATISFIED") && !length(ev)) {
      note <- paste0("Judge said ", st, " without linking evidence on record; recorded as INCONCLUSIVE.")
      st <- "INCONCLUSIVE"
    }
    # A falsifying observation must OPPOSE the claim. If none of the cited
    # evidence is on record against it, the result is not taken as a refutation.
    if (st %in% c("SATISFIED", "PARTIALLY_SATISFIED") && !length(intersect(ev, claim$opposing_evidence_ids))) {
      note <- paste0("Judge said ", st, " but cited no evidence that opposes the claim; recorded as INCONCLUSIVE.")
      st <- "INCONCLUSIVE"
    }
    list(condition_type = .cae_vocab(f$type, FALSIFICATION_TYPES, "EMPIRICAL"),
         falsification_statement = .cae_str(f$statement), required_population = .cae_str(f$population),
         required_measurement = .cae_str(f$measurement), expected_observation = .cae_str(f$expected_observation),
         statistical_criterion = .cae_str(f$statistical_criterion), replication_requirement = .cae_str(f$replication),
         evaluation_status = st, evaluation_evidence_ids = ev, note = note)
  })
  fals <- Filter(function(f) nzchar(f$falsification_statement), fals)
  # A refutation needs a judge that agrees with itself. Live runs 3 and 4
  # (2026-12-13): judges proposed SUPPORTED / MODIFIED, wrote "no evidence
  # contradicts the claim", yet reported a falsification test as failed (one
  # had written the test the wrong way round). Falsification semantics are the
  # judges' weakest point, so a failed test counts ONLY if the judge itself
  # proposes CONTRADICTED; the rules then confirm it against linked opposing
  # evidence. The rules never refute a claim from a falsification flag alone.
  proposed <- .cae_vocab(j$proposed_status, CAE_FINAL_STATUSES)
  opp <- .cae_vocab(j$opposing_strength, EVIDENCE_STRENGTHS, "NONE")
  consistent <- identical(proposed, "CONTRADICTED")
  fals <- lapply(fals, function(f) {
    if (identical(f$evaluation_status, "SATISFIED") && !consistent) {
      f$evaluation_status <- "INCONCLUSIVE"
      f$note <- paste0("Judge reported this test as failed but proposed ", proposed %||% "no status",
                       " with ", tolower(opp), " opposing evidence; the inconsistency is recorded as INCONCLUSIVE.")
    }
    f
  })
  ncc <- j$no_credible_counterargument %||% list()
  # Six-dimension grades for this claim's sources (spec 16). A null score is
  # MISSING information, kept apart from a poor score (spec 16.2).
  known_all <- c(claim$supporting_evidence_ids, claim$opposing_evidence_ids)
  ev_grades <- list()
  for (g in j$evidence %||% list()) {
    gid <- .cae_str(g$id)
    if (!(gid %in% known_all)) next
    dims <- list()
    for (d in EVIDENCE_DIMENSIONS) {
      x <- g$dimensions[[d]]
      sc <- num(x$score, 0, 4)
      dims[[d]] <- list(score = if (is.na(sc)) NA_integer_ else as.integer(round(sc)), missing = is.na(sc), rationale = .cae_str(x$reason %||% x$rationale))
    }
    ev_grades[[gid]] <- list(quality_dimensions = dims, overall_grade = .cae_vocab(g$overall, EVIDENCE_GRADES, NA_character_),
                             same_study_as = intersect(.cae_chr(g$same_study_as), known_all))
  }
  list(scope_defined = isTRUE(as.logical(j$scope_defined)),
       evidence_grades = ev_grades,
       challenge_grades = ch_grades, response_adequacy = rs_adequacy,
       no_credible_counterargument = isTRUE(as.logical(ncc$found_none)) && nzchar(.cae_str(ncc$rationale)),
       no_counterargument_rationale = .cae_str(ncc$rationale),
       missing_objection = .cae_str(ncc$objection), missing_objection_type = ncc$type,
       missing_objection_grade = { g <- num(ncc$grade, 0, 4); if (is.na(g)) 2L else as.integer(round(g)) },
       supporting_strength = .cae_vocab(j$supporting_strength, EVIDENCE_STRENGTHS, "NONE"),
       supporting_rationale = .cae_str(j$supporting_rationale),
       opposing_strength = .cae_vocab(j$opposing_strength, EVIDENCE_STRENGTHS, "NONE"),
       opposing_rationale = .cae_str(j$opposing_rationale),
       decisive_opposing_evidence = isTRUE(as.logical(j$decisive_opposing_evidence)),
       evidence_insufficient = isTRUE(as.logical(j$evidence_insufficient)),
       evidence_gaps = .cae_chr(j$evidence_gaps),
       falsification = fals,
       proposed_status = .cae_vocab(j$proposed_status, CAE_FINAL_STATUSES),
       confidence = num(j$confidence, 0, 1),
       reasons = .cae_chr(j$reasons), unresolved_objections = .cae_chr(j$unresolved_objections))
}

#' Apply one judgement to the store and decide the claim's status.
cae_apply_judgement <- function(cae, id, j, policy = cae$policy %||% CAE_DEFAULT_POLICY, judge_label = "judge") {
  claim <- cae$claims[[id]]
  a <- .normalise_judgement(j, claim, cae)
  final_round <- max(c(claim$round_created, vapply(cae$challenges, function(x) x$round_created %||% 0L, integer(1))), na.rm = TRUE)
  # An objection the judge found for an unchallenged claim is recorded as a
  # challenge from the adjudicator (spec 20.1: generate_counterargument).
  if (!length(claim$challenge_ids) && !a$no_credible_counterargument && nzchar(a$missing_objection)) {
    cae <- add_challenge(cae, id, "Adjudicator", final_round, a$missing_objection_type, a$missing_objection,
                         source = "adjudicator")
    a$challenge_grades[[cae$last_id]] <- list(grade = a$missing_objection_grade,
                                              rationale = "Objection found by the adjudicator; never raised or answered in the debate.")
    claim <- cae$claims[[id]]
  }
  for (h in names(a$challenge_grades)) {
    cae$challenges[[h]]$quality_grade <- a$challenge_grades[[h]]$grade
    cae$challenges[[h]]$grade_rationale <- a$challenge_grades[[h]]$rationale
  }
  for (r in names(a$response_adequacy)) {
    cae$responses[[r]]$adequate <- a$response_adequacy[[r]]$adequate
    cae$responses[[r]]$adequacy_rationale <- a$response_adequacy[[r]]$rationale
  }
  for (f in a$falsification) {
    cae <- .cae_add(cae, "falsification", "FAL", c(list(claim_id = id, evaluator_agent = judge_label,
                                                        created_at = Sys.time()), f), "falsification_id")
    cae$claims[[id]]$falsification_ids <- c(cae$claims[[id]]$falsification_ids, cae$last_id)
  }
  claim <- cae$claims[[id]]
  chs <- unname(cae$challenges[claim$challenge_ids]); rss <- unname(cae$responses[claim$response_ids])
  fls <- unname(cae$falsification[claim$falsification_ids])
  evs <- cae$evidence[intersect(c(claim$supporting_evidence_ids, claim$opposing_evidence_ids), names(cae$evidence))]
  gates <- evaluate_hard_gates(claim, chs, rss, a, fls, policy, evidence = evs, sources_checked = isTRUE(cae$sources_checked))
  out <- determine_resolution_status(claim, gates, a, chs, rss, fls, policy, evidence = evs)
  for (gid in names(a$evidence_grades)) {
    g <- a$evidence_grades[[gid]]
    cae$evidence[[gid]]$grades[[id]] <- c(g[c("quality_dimensions", "overall_grade")], list(graded_by = judge_label))
    cae$evidence[[gid]]$quality_dimensions <- g$quality_dimensions
    cae$evidence[[gid]]$overall_grade <- g$overall_grade
    for (other in g$same_study_as) {
      grp <- min(c(gid, other, cae$evidence[[gid]]$independence_group, cae$evidence[[other]]$independence_group))
      cae$evidence[[gid]]$independence_group <- grp; cae$evidence[[other]]$independence_group <- grp
    }
  }
  if (out$status %in% CAE_FINAL_STATUSES) out <- .apply_judge_caution(out, a$proposed_status)
  prev <- claim$resolution_status
  cae <- .cae_add(cae, "adjudications", "ADJ",
                  list(claim_id = id, round_adjudicated = final_round, previous_status = prev,
                       final_status = out$status, rule = out$rule, judge_proposed_status = a$proposed_status,
                       evidence_assessment = a[c("supporting_strength", "supporting_rationale", "opposing_strength",
                                                 "opposing_rationale", "decisive_opposing_evidence",
                                                 "evidence_insufficient", "evidence_gaps")],
                       counterargument_assessment = list(grades = a$challenge_grades, adequacy = a$response_adequacy,
                                                         no_credible_counterargument = a$no_credible_counterargument,
                                                         rationale = a$no_counterargument_rationale),
                       falsification_assessment = lapply(fls, function(f) f[c("falsification_id", "evaluation_status")]),
                       scope_assessment = list(scope_defined = a$scope_defined),
                       unresolved_objections = a$unresolved_objections,
                       reasons = c(out$reasons, a$reasons), confidence = a$confidence,
                       gates = gates, hard_gates_passed = gates$all_passed,
                       adjudication_completeness = round(mean(vapply(gates$gates, isTRUE, logical(1))), 2),
                       adjudicator = judge_label, created_at = Sys.time()), "adjudication_id")
  cae$claims[[id]]$adjudication_id <- cae$last_id
  cae$claims[[id]]$confidence <- a$confidence
  # A narrowed claim: record the new wording and pass through MODIFIED (the
  # original text and the narrowing stay in the record), then go on to the
  # verdict on the narrowed claim.
  if (isTRUE(out$revised)) {
    cae <- update_claim(cae, id, list(claim_text = out$modified_text), "Narrowed by the proponent under challenge", final_round)
    cae <- .walk_status(cae, id, "MODIFIED", paste0("Narrowed by the proponent to: ", out$modified_text),
                        "CLAIMANT_REVISION", final_round)
  }
  # A procedural outcome (e.g. never substantively challenged) leaves the claim
  # where it is: it is "not adjudicated", which is not a verdict.
  if (out$status %in% CAE_FINAL_STATUSES && !identical(out$status, cae$claims[[id]]$resolution_status))
    cae <- .walk_status(cae, id, out$status, paste(out$reasons[1]), paste0("ADJUDICATION:", toupper(out$rule)), final_round)
  cae
}

#' Run the judge over the in-scope claims, in batches. A batch whose call fails
#' leaves its claims in their procedural status, with a note -- never a guess.
judge_claims <- function(cae, cfg, provider_id, api_key, model = NULL, fallbacks = list(),
                         policy = cae$policy %||% CAE_DEFAULT_POLICY, topic = "", language = "", progress = NULL) {
  ids <- names(cae_in_scope(cae))
  ids <- ids[vapply(ids, function(i) cae$claims[[i]]$resolution_status %in% CAE_PROCEDURAL_STATUSES, logical(1))]
  if (!length(ids)) return(cae)
  bs <- policy$judge_batch_size %||% 6L
  # A work queue: claims a reply leaves out are retried ONCE, two at a time.
  # (First real run: a 6-claim reply came back valid but covering none of its
  # claims.) A claim still unjudged after that stays not adjudicated -- never guessed.
  # Batches by weight, not count: each source adds a six-dimension grade to the
  # reply, so evidence-heavy claims go in smaller batches (reply budget).
  w <- vapply(ids, function(i) 1 + 0.5 * length(c(cae$claims[[i]]$supporting_evidence_ids, cae$claims[[i]]$opposing_evidence_ids)), numeric(1))
  grp <- integer(length(ids)); g <- 1L; acc <- 0
  for (k in seq_along(ids)) { if (acc > 0 && (acc + w[k] > bs || sum(grp == g) >= bs)) { g <- g + 1L; acc <- 0 }; grp[k] <- g; acc <- acc + w[k] }
  queue <- lapply(split(ids, grp), function(x) list(ids = x, attempt = 1L))
  done <- 0L
  breaker <- llm_breaker()   # a judge that keeps failing hands the remaining batches to its fallbacks at once
  while (length(queue)) {
    job <- queue[[1]]; queue <- queue[-1]; done <- done + 1L
    bids <- job$ids
    if (is.function(progress)) progress(sprintf("Adjudicating claims: batch %d of %d...", done, done + length(queue)))
    msgs <- build_adjudication_messages(topic, vapply(bids, function(i) .claim_dossier(cae, i), ""),
                                        policy, language)
    res <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS, temperature = 0.1,
                    use_cache = FALSE, fallbacks = fallbacks, model = model, breaker = breaker, purpose = "adjudication")
    cae$usage[[length(cae$usage) + 1]] <- list(call_type = "claim adjudication", round = NA,
                                               provider = res$provider %||% provider_id, model = res$model,
                                               usage = res$usage, cached = isTRUE(res$cached))
    judged <- if (isTRUE(res$ok)) res$parsed$claims %||% list() else list()
    by_id <- list()
    for (j in judged) { k <- .cae_str(j$claim_id); if (k %in% bids) by_id[[k]] <- j }
    missing <- setdiff(bids, names(by_id))
    if (length(missing)) {
      # Retry in pairs only when the reply came back but left claims out. A call
      # that failed outright already went through every fallback provider;
      # splitting it would only multiply failing calls (first real step-3 run,
      # during an outage: 23 calls instead of 6).
      if (job$attempt == 1L && isTRUE(res$ok)) {
        queue <- c(queue, lapply(split(missing, ceiling(seq_along(missing) / 2)), function(x) list(ids = x, attempt = 2L)))
      } else {
        cae$notes <- c(cae$notes, sprintf("Judge: no usable judgement for %s after a retry (%s); left not adjudicated.",
                                          paste(missing, collapse = ", "),
                                          if (isTRUE(res$ok)) "omitted from the reply" else substr(res$error %||% "call failed", 1, 160)))
      }
    }
    for (k in names(by_id)) {
      lbl <- paste0(res$provider %||% provider_id, " / ", res$model %||% model %||% "default")
      cae <- tryCatch(cae_apply_judgement(cae, k, by_id[[k]], policy, lbl), error = function(e) {
        cae$notes <- c(cae$notes, paste0(k, ": judgement could not be applied (", conditionMessage(e), ")."))
        cae })
    }
  }
  cae
}

#' Mark every in-scope claim as requiring an independent challenge, and move a
#' claim that already has one on record into review (spec 20.2).
assign_mandatory_challenges <- function(cae) {
  for (id in names(cae_in_scope(cae))) {
    c <- cae$claims[[id]]
    if (identical(c$resolution_status, "PROPOSED"))
      cae <- update_claim_status(cae, id, "CHALLENGE_REQUIRED", "In-scope claim: an independent challenge is mandatory",
                                 "MANDATORY_CHALLENGE", c$round_created)
    indep <- Filter(function(ch) isTRUE(ch$independent), cae$challenges[cae$claims[[id]]$challenge_ids])
    if (identical(cae$claims[[id]]$resolution_status, "CHALLENGE_REQUIRED") && length(indep))
      cae <- update_claim_status(cae, id, "UNDER_REVIEW", "Independent challenge on record; claim under review",
                                 "CHALLENGE_RECORDED", min(vapply(indep, function(x) x$round_created, integer(1))))
  }
  cae
}

#' Human override (spec 36.6): any final status, with a reason and an operator,
#' visibly distinguished from automatic adjudication.
cae_override <- function(cae, claim_id, new_status, reason, operator = NULL) {
  if (!(new_status %in% CAE_FINAL_STATUSES)) stop("Override: choose a final status (", paste(CAE_FINAL_STATUSES, collapse = ", "), ")")
  if (!nzchar(trimws(reason %||% ""))) stop("Override: a reason is required")
  op <- operator %||% Sys.info()[["user"]] %||% "operator"
  prev <- cae$claims[[claim_id]]$resolution_status
  cae <- update_claim_status(cae, claim_id, new_status, trimws(reason), "HUMAN_OVERRIDE", NA, operator = op, override = TRUE)
  cae <- .cae_add(cae, "adjudications", "ADJ",
                  list(claim_id = claim_id, previous_status = prev, final_status = new_status, rule = "human_override",
                       reasons = trimws(reason), adjudicator = paste0("Human override: ", op), override = TRUE,
                       gates = cae$adjudications[[cae$claims[[claim_id]]$adjudication_id %||% ""]]$gates,
                       created_at = Sys.time()), "adjudication_id")
  cae$claims[[claim_id]]$adjudication_id <- cae$last_id
  cae$claims[[claim_id]]$overridden <- TRUE
  cae
}

# ---- metrics (spec 31) ---------------------------------------------------------------

#' CAE quality metrics over the in-scope claims, in percent. Premature
#' consensus and unresolved-claim disclosure need the synthesis (step 4) and
#' are NA until then.
cae_metrics <- function(cae, audit = NULL) {
  cl <- cae_in_scope(cae)
  crit <- Filter(function(c) identical(c$criticality, "CRITICAL"), cl)
  pct <- function(k, n) if (n == 0) NA_real_ else round(100 * k / n)
  adj <- function(c) if (!is.null(c$adjudication_id)) cae$adjudications[[c$adjudication_id]] else NULL
  substantive <- function(c) {
    a <- adj(c)
    isTRUE(a$counterargument_assessment$no_credible_counterargument) ||
      any(vapply(cae$challenges[c$challenge_ids], function(ch) isTRUE(ch$independent) &&
                   (ch$quality_grade %||% 0L) >= CAE_DEFAULT_POLICY$challenge_quality_threshold, logical(1)))
  }
  eligible <- Filter(function(c) c$claim_type %in% CAE_EVIDENTIAL_TYPES, cl)
  status <- vapply(cae$claims, function(c) c$resolution_status, "")
  list(claims_registered = length(cae$claims), claims_in_scope = length(cl), critical = length(crit),
       challenges = length(cae$challenges),
       responses = sum(vapply(cae$responses, function(r) isTRUE(r$by_claimant), logical(1))),
       evidence = length(cae$evidence), falsification = length(cae$falsification),
       by_status = table(factor(status, levels = CLAIM_STATUSES)),
       adjudication_coverage = pct(sum(vapply(cl, function(c) c$resolution_status %in% CAE_FINAL_STATUSES, logical(1))), length(cl)),
       counterargument_coverage = pct(sum(vapply(crit, substantive, logical(1))), length(crit)),
       evidence_traceability = pct(sum(vapply(cl, function(c) length(c$supporting_evidence_ids) + length(c$opposing_evidence_ids) > 0 &&
                                                !is.null(adj(c)$evidence_assessment), logical(1))), length(cl)),
       falsifiability_coverage = pct(sum(vapply(eligible, function(c) length(c$falsification_ids) > 0, logical(1))), length(eligible)),
       sources_verified = calculate_evidence_coverage(cae)$sources_verified,
       sources = source_summary(cae),
       overrides = sum(vapply(cae$claims, function(c) isTRUE(c$overridden), logical(1))),
       tasks = table(factor(vapply(cae$tasks %||% list(), function(t) t$status, ""),
                            levels = c("OPEN", "FULFILLED", "MISSED", "EXPIRED"))),
       # Spec 31.5-31.6: filled once a consensus has been audited (step 4).
       premature_consensus_rate = audit$premature_consensus_rate %||% NA_real_,
       unresolved_disclosure = audit$unresolved_disclosure %||% NA_real_)
}

# ---- orchestrator ---------------------------------------------------------------------

# Source-check settings live on the store, so a saved debate says how it was judged.
.cae_configure <- function(cae, check_sources = TRUE, strict_sources = TRUE, crossref_email = "") {
  cae$check_sources <- isTRUE(check_sources)
  cae$crossref_email <- trimws(crossref_email %||% "")
  cae$policy <- utils::modifyList(CAE_DEFAULT_POLICY, list(require_found_source_critical = isTRUE(strict_sources)))
  cae
}

# Layer A (and, at the end, Layer B). Never stops adjudication: a failure
# leaves the sources NOT_VERIFIED, with a note.
.cae_run_source_checks <- function(cae, cfg, provider_id, api_key, model, fallbacks, src_ctx = NULL, progress = NULL,
                                   findings = FALSE, budget_secs = 180) {
  if (!isTRUE(cae$check_sources)) return(cae)
  ctx <- src_ctx %||% source_context(mailto = cae$crossref_email %||% "", budget_secs = budget_secs)
  # A service found failing earlier in this debate (e.g. Semantic Scholar's rate
  # limit) stays skipped for 10 minutes, rather than being retried every round
  # (live step-3 run: about 20 s lost per round).
  if (!is.null(cae$sources_down) && as.numeric(difftime(Sys.time(), cae$sources_down_at %||% Sys.time(), units = "mins")) < 10)
    ctx$state$down <- union(ctx$state$down, cae$sources_down)
  out <- tryCatch({
    cae <- cae_check_sources(cae, cfg, provider_id, api_key, model, fallbacks, ctx, progress)
    if (findings) cae <- cae_check_findings(cae, cfg, provider_id, api_key, model, fallbacks, ctx, progress)
    cae
  }, error = function(e) { cae$notes <- c(cae$notes, paste0("Source checks failed (", conditionMessage(e), "); sources left not verified.")); cae })
  if (length(ctx$state$down) && !identical(sort(ctx$state$down), sort(out$sources_down %||% character(0)))) {
    out$sources_down <- ctx$state$down; out$sources_down_at <- Sys.time()
  }
  # If no database could be reached at all, the strict rule must not apply.
  st <- source_summary(out)
  if (st$total > 0 && as.integer(st$by_status[["NOT_VERIFIED"]]) == st$total) {
    out$sources_checked <- FALSE
    out$notes <- unique(c(out$notes, "No scholarly database could be reached; sources are not verified and the source rule was not applied."))
  }
  out
}

#' Providers that sat on the panel. The judge must be none of them.
cae_panel_providers <- function(history = list(), agents = list()) {
  p <- unique(c(vapply(history, function(h) h$provider %||% "", ""), vapply(agents, function(a) a$provider %||% "", "")))
  p[nzchar(p)]
}

#' The judge preselected in both judge pickers, from the providers offered
#' there (keyed, and off the panel where possible). Perplexity first -- the
#' user's choice, 2026-12-23: a web-connected judge can check claims against
#' current sources. If it fails during a job, its calls fall over to the meta
#' fallbacks (DeepSeek, Mistral, ...; never a panel provider) and a breaker
#' stops retrying it for the rest of that job (llm_breaker).
CAE_JUDGE_ORDER <- c("perplexity", "deepseek")
cae_default_judge <- function(choices) {
  hit <- intersect(CAE_JUDGE_ORDER, unname(choices))
  if (length(hit)) hit[1] else unname(choices[1])
}

#' Rough call/cost estimate for adjudicating a debate.
cae_estimate <- function(history, cfg, provider_id, model = NULL, level = "standard") {
  rounds <- length(unique(vapply(history, function(h) as.integer(h$round %||% 0), integer(1))))
  chars <- sum(nchar(vapply(history, function(h) h$text %||% "", "")))
  per_round <- if (identical(level, "thorough")) 10 else if (identical(level, "light")) 4 else 7
  claims <- rounds * per_round
  batches <- ceiling(claims / CAE_DEFAULT_POLICY$judge_batch_size)
  pr <- model_price(cfg, provider_id, model)
  tin <- chars / 4 + rounds * 2500 + batches * (2500 + 600 * CAE_DEFAULT_POLICY$judge_batch_size)
  tout <- rounds * 2500 + batches * 3500
  # + a per-request fee where the provider charges one (Perplexity's web search)
  usd <- (tin * pr$input + tout * pr$output) / 1e6 + (rounds + batches) * pr$fee
  list(calls = rounds + batches, low = round(usd * 0.6, 2), high = round(usd * 1.6, 2), model = pr$model)
}

#' Adjudicate a finished (or saved) debate: extract the claim register from the
#' transcript (one call per round), mark mandatory challenges, run the judge in
#' batches, decide statuses by rule, compute metrics.
#' @param state a session state (or anything with history, agents, topic, kg)
#' @return the cae store, with $ok / $error and $metrics
adjudicate_debate <- function(state, cfg, provider_id, api_key, model = NULL, level = "standard",
                              fallbacks = list(), language = "", progress = NULL,
                              check_sources = TRUE, strict_sources = TRUE, crossref_email = "", src_ctx = NULL) {
  hist <- state$history %||% list()
  cae <- cae_new(debate_id = paste0("DEBATE-", substr(digest::digest(list(state$topic, length(hist),
                 vapply(hist, function(h) substr(h$text %||% "", 1, 200), ""))), 1, 10)),
                 topic = state$topic %||% "", level = level)
  cae <- .cae_configure(cae, check_sources, strict_sources, crossref_email)
  cae$judge <- list(provider = provider_id, model = model %||% meta_default_model(cfg, provider_id),
                    panel = cae_panel_providers(hist, state$agents %||% list()))
  if (!length(hist)) { cae$ok <- FALSE; cae$error <- "This debate has no transcript to adjudicate."; return(cae) }
  if (provider_id %in% cae$judge$panel)
    cae$notes <- c(cae$notes, paste0("The judge (", provider_id, ") also sat on the panel -- its verdicts are not independent."))
  cae <- extract_debate_claims(cae, cfg, hist, state$agents, state$topic %||% "", state$problem_details %||% "",
                               provider_id, api_key, model, fallbacks, language, progress)
  if (exists("arg_issues", mode = "function")) cae$argument_flags <- arg_issues(hist)   # the moderator's reasoning flags, for the judge
  failed <- attr(cae, "failed_rounds") %||% integer(0)
  if (!length(cae$claims)) {
    cae$ok <- FALSE
    cae$error <- if (length(failed)) paste(tail(cae$notes, 1)) else "No claims were found in the transcript."
    return(cae)
  }
  cae <- link_claims_to_kg(cae, state$kg)
  cae <- .cae_run_source_checks(cae, cfg, provider_id, api_key, model, fallbacks, src_ctx, progress, findings = TRUE)
  cae <- assign_mandatory_challenges(cae)
  cae <- judge_claims(cae, cfg, provider_id, api_key, model, fallbacks, cae$policy,
                      state$topic %||% "", language, progress)
  cae$metrics <- cae_metrics(cae)
  cae$completed_at <- Sys.time()
  cae$ok <- TRUE
  cae
}

# ---- in-debate assignments (step 2) ----------------------------------------------------
# After each round the claim engine reads the round, then ASSIGNS work into the
# next round's turns: an independent seat must challenge each in-scope claim
# nobody has challenged yet, and a claim's proponent must answer each open
# objection to it. The agents do the arguing inside the debate; the engine only
# links the results to the claim ids. Assignments are plain records (spec 25),
# so the record of who was asked to do what, and whether they did, is auditable.

CAE_TASK_CAP <- 2L        # challenge assignments per seat per round: never the whole turn
CAE_DEFENCE_CAP <- 3L     # answer assignments per seat per round. Separate and higher: a
                          # Proponent owns most claims, and with one shared cap its answers
                          # crowded out (first live run: 13 objections never answered).
CAE_TASK_ATTEMPTS <- 2L
CAE_ROUND_SOURCE_SECS <- 40  # source lookups allowed after each live round; the rest wait for the final pass   # a missed assignment is re-issued once, then left on record

# Preferred challenger by claim type (spec 19.1), matched on a seat's role or name.
# Empty pattern = any independent seat.
.CHALLENGER_PREFS <- c(EMPIRICAL = "audit|evidence|source", CAUSAL = "challeng|skeptic|sceptic|falsif|critic",
                       STATISTICAL = "challeng|skeptic|sceptic|statistic|falsif", NORMATIVE = "steelman",
                       ASSUMPTION = "challeng|skeptic|sceptic|review|falsif", MECHANISTIC = "", PREDICTIVE = "",
                       INTERPRETATIVE = "", UNCLASSIFIED = "challeng|skeptic|sceptic")


#' Assignments due in `round`, as lines for the extraction prompt.
cae_task_lines <- function(cae, round) {
  ts <- Filter(function(t) identical(t$round_assigned, as.integer(round)), cae$tasks %||% list())
  if (!length(ts)) return(character(0))
  vapply(ts, function(t) if (identical(t$task_type, "CITATION"))
    sprintf("%s: %s was asked to give the exact reference for %s (\"%s\") or withdraw it", t$task_id, t$assigned_agent,
            t$evidence_id, cae$evidence[[t$evidence_id]]$source_title %||% "") else
    if (identical(t$task_type, "COUNTERARGUMENT"))
    sprintf("%s: %s was asked to challenge %s", t$task_id, t$assigned_agent, t$claim_id) else
    sprintf("%s: %s was asked to answer %s (objection(s) to their claim %s)", t$task_id, t$assigned_agent,
            paste(t$challenge_ids %||% t$challenge_id, collapse = ", "), t$claim_id), "")
}

#' Plan the next round's assignments (spec 20.2): answers to open objections
#' first (closing loops), then challenges for unchallenged claims, critical
#' before material; never more than CAE_TASK_CAP per seat; never a seat
#' challenging its own claim.
#' @param seats list(names, roles) from cae_seats()
cae_plan_assignments <- function(cae, seats, round, cap = CAE_TASK_CAP) {
  round <- as.integer(round)
  names_ <- seats$names
  if (!length(names_)) return(cae)
  # Two separate loads: challenge assignments and answer assignments.
  load <- setNames(integer(length(names_)), names_)
  for (t in cae$tasks %||% list()) if (identical(t$round_assigned, round) && identical(t$task_type, "COUNTERARGUMENT") &&
                                       t$assigned_agent %in% names_)
    load[[t$assigned_agent]] <- load[[t$assigned_agent]] + 1L
  tasks_for <- function(type, key, value) Filter(function(t) identical(t$task_type, type) && identical(t[[key]], value),
                                                 cae$tasks %||% list())
  scope <- cae_in_scope(cae)
  if (!length(scope)) return(cae)          # nothing in scope yet (e.g. round 1's extraction failed)
  crit_rank <- function(c) match(c$criticality, CLAIM_CRITICALITY)
  scope <- scope[order(vapply(scope, crit_rank, integer(1)), names(scope))]
  add <- function(cae, rec) .cae_add(cae, "tasks", "TSK", c(rec, list(round_assigned = round, response_deadline_round = round,
                                                                       status = "OPEN", outcome = NULL, created_at = Sys.time())), "task_id")
  skipped <- 0L
  dload <- setNames(integer(length(names_)), names_)
  for (t in cae$tasks %||% list()) if (identical(t$round_assigned, round) && identical(t$task_type, "DEFENCE") && t$assigned_agent %in% names_)
    dload[[t$assigned_agent]] <- dload[[t$assigned_agent]] + 1L
  # 1. Answers: ONE assignment per claim, covering all its open independent
  #    objections, to the claim's proponent; their own cap.
  for (c in scope) {
    owner <- c$proposer_agent
    if (!(owner %in% names_)) next                                # TOPIC claims: no seat can answer
    prior <- Filter(function(t) identical(t$task_type, "DEFENCE") && identical(t$claim_id, c$claim_id), cae$tasks %||% list())
    open_h <- Filter(function(h) {
      ch <- cae$challenges[[h]]
      if (!isTRUE(ch$independent) || !is.null(ch$response_id) || !identical(ch$source, "debate")) return(FALSE)
      tried <- Filter(function(t) h %in% (t$challenge_ids %||% t$challenge_id), prior)
      !any(vapply(tried, function(t) identical(t$status, "OPEN"), logical(1))) && length(tried) < CAE_TASK_ATTEMPTS
    }, c$challenge_ids)
    open_h <- unlist(open_h)
    if (!length(open_h)) next
    if (dload[[owner]] >= CAE_DEFENCE_CAP) { skipped <- skipped + 1L; next }
    tried_n <- max(0L, vapply(open_h, function(h) length(Filter(function(t) h %in% (t$challenge_ids %||% t$challenge_id), prior)), integer(1)))
    cae <- add(cae, list(task_type = "DEFENCE", claim_id = c$claim_id, challenge_id = open_h[1], challenge_ids = open_h,
                         assigned_agent = owner, assigned_role = cae_role_of(seats$roles, owner), attempt = tried_n + 1L))
    dload[[owner]] <- dload[[owner]] + 1L
  }
  # 1b. Citations that could not be found: the seat that cited it must give the
  #     exact reference or withdraw it (spec 36.2). Counts against the answer cap.
  for (eid in names(cae$evidence %||% list())) {
    e <- cae$evidence[[eid]]
    if (!((e$verification_status %||% "") %in% c("NOT_FOUND", "MISMATCH")) || isTRUE(e$withdrawn) ||
        !is.null(e$merged_into) || !is.null(e$superseded_by)) next
    who <- e$cited_by %||% ""
    if (!(who %in% names_)) next
    prior <- Filter(function(t) identical(t$task_type, "CITATION") && identical(t$evidence_id, eid), cae$tasks %||% list())
    if (any(vapply(prior, function(t) t$status %in% c("OPEN", "FULFILLED"), logical(1))) || length(prior) >= CAE_TASK_ATTEMPTS) next
    if (dload[[who]] >= CAE_DEFENCE_CAP) { skipped <- skipped + 1L; next }
    cl <- c(e$supporting_claim_ids, e$opposing_claim_ids)
    cae <- add(cae, list(task_type = "CITATION", evidence_id = eid, claim_id = if (length(cl)) cl[1] else NA_character_,
                         challenge_id = NA_character_, assigned_agent = who, assigned_role = cae_role_of(seats$roles, who),
                         attempt = length(prior) + 1L))
    dload[[who]] <- dload[[who]] + 1L
  }
  # 2. Challenges: each in-scope claim with no independent challenge and no
  #    independent seat's documented "no credible objection".
  for (c in scope) {
    indep <- Filter(function(ch) isTRUE(ch$independent), cae$challenges[c$challenge_ids])
    declined <- Filter(function(d) !(d$agent %in% cae_owners(c)), c$no_objection_found %||% list())
    if (length(indep) || length(declined)) next
    prior <- tasks_for("COUNTERARGUMENT", "claim_id", c$claim_id)
    if (any(vapply(prior, function(t) t$status %in% c("OPEN", "FULFILLED"), logical(1))) || length(prior) >= CAE_TASK_ATTEMPTS) next
    cands <- setdiff(names_, cae_owners(c))
    cands <- cands[load[cands] < cap]
    if (!length(cands)) { skipped <- skipped + 1L; next }
    pat <- .CHALLENGER_PREFS[[c$claim_type]] %||% ""
    if (nzchar(pat)) {
      pref <- cands[grepl(pat, paste(cands, vapply(cands, function(n) cae_role_of(seats$roles, n), "")), ignore.case = TRUE)]
      if (length(pref)) cands <- pref
    }
    # A seat that already missed this claim gets a different seat if possible.
    missed_by <- vapply(prior, function(t) t$assigned_agent, "")
    if (length(setdiff(cands, missed_by))) cands <- setdiff(cands, missed_by)
    who <- cands[which.min(load[cands])]
    cae <- add(cae, list(task_type = "COUNTERARGUMENT", claim_id = c$claim_id, challenge_id = NA_character_,
                         assigned_agent = who, assigned_role = cae_role_of(seats$roles, who), attempt = length(prior) + 1L))
    load[[who]] <- load[[who]] + 1L
  }
  if (skipped) cae$notes <- c(cae$notes, sprintf("Round %d: %d assignment(s) deferred -- every eligible seat already had %d.",
                                                 round, skipped, cap))
  cae
}

#' The block added to one agent's turn instruction: its assignments for this
#' round, and the concessions it has already made (spec 29: an agent should not
#' go on defending what it has conceded). "" when there is nothing.
cae_turn_block <- function(cae, agent, round) {
  if (!cae_present(cae)) return("")
  ts <- Filter(function(t) identical(t$assigned_agent, agent) && identical(t$round_assigned, as.integer(round)) &&
                 identical(t$status, "OPEN"), cae$tasks %||% list())
  lines <- vapply(ts, function(t) {
    if (identical(t$task_type, "CITATION")) {
      e <- cae$evidence[[t$evidence_id]]
      return(sprintf("- [%s] Your citation %s (\"%s\") %s. Give the exact reference -- authors, year, title, or the DOI -- or say plainly that you withdraw it.",
                     t$task_id, t$evidence_id, e$source_title,
                     if (identical(e$verification_status, "MISMATCH")) "does not match the record at the DOI or details you gave"
                     else "could not be found in Crossref or Semantic Scholar"))
    }
    cl <- cae$claims[[t$claim_id]]
    if (identical(t$task_type, "COUNTERARGUMENT"))
      sprintf("- [%s] Challenge %s (asserted by %s): \"%s\". Make the strongest objection you can honestly make -- logical, evidential, methodological or about its scope. If after genuinely trying you find none, say \"No credible objection to %s\" and why. Do not invent disagreement.",
              t$task_id, t$claim_id, cl$proposer_agent, cl$current_text, t$claim_id)
    else {
      objs <- vapply(t$challenge_ids %||% t$challenge_id, function(h) {
        ch <- cae$challenges[[h]]; sprintf("%s from %s: \"%s\"", h, ch$challenger_agent, ch$challenge_text) }, "")
      sprintf("- [%s] Answer the objection(s) to your claim %s (\"%s\"): %s. Say plainly whether you DEFEND the claim (and why each objection fails), REVISE it (state the narrowed claim), PARTIALLY CONCEDE, or WITHDRAW it. Restating the claim is not an answer.",
              t$task_id, t$claim_id, cl$current_text, paste(objs, collapse = "; "))
    }
  }, "")
  conc <- Filter(function(r) identical(r$responding_agent, agent) && isTRUE(r$by_claimant) &&
                   r$response_type %in% c("REVISE", "PARTIAL_CONCESSION", "WITHDRAW"), cae$responses %||% list())
  conc_lines <- vapply(conc, function(r) if (identical(r$response_type, "WITHDRAW"))
    sprintf("- You withdrew %s.", r$target_claim_id) else
    sprintf("- You narrowed %s to: \"%s\".", r$target_claim_id,
            if (nzchar(r$modified_claim_text %||% "")) r$modified_claim_text else cae$claims[[r$target_claim_id]]$current_text), "")
  out <- character(0)
  if (length(lines)) out <- c(out, "CLAIM AUDIT ASSIGNMENTS for this turn -- address each one explicitly, citing its id, then continue your turn as normal:", lines)
  if (length(conc_lines)) out <- c(out, "Your recorded concessions -- do not argue for the original versions again unless new evidence changes them:", conc_lines)
  paste(out, collapse = "\n")
}

#' Labels of an agent's assignments for a round, for the transcript header.
cae_task_labels <- function(cae, agent, round) {
  ts <- Filter(function(t) identical(t$assigned_agent, agent) && identical(t$round_assigned, as.integer(round)),
               cae$tasks %||% list())
  unname(vapply(ts, function(t) if (identical(t$task_type, "CITATION")) paste("fix citation", t$evidence_id) else
                                if (identical(t$task_type, "COUNTERARGUMENT")) paste("challenge", t$claim_id)
                                else paste("answer", paste(t$challenge_ids %||% t$challenge_id, collapse = ", ")), ""))
}

#' After a round's extraction: was each assignment due this round done?
#' A challenge or a documented "no credible objection" by the assigned seat
#' fulfils a challenge assignment; an answer by the proponent fulfils a defence.
cae_settle_tasks <- function(cae, round) {
  round <- as.integer(round)
  for (id in names(cae$tasks %||% list())) {
    t <- cae$tasks[[id]]
    if (!identical(t$round_assigned, round) || !identical(t$status, "OPEN")) next
    if (identical(t$task_type, "CITATION")) {
      e <- cae$evidence[[t$evidence_id]]
      outcome <- if (isTRUE(e$withdrawn) && identical(e$withdrawn_round, round)) "withdrawn"
                 else if (!is.null(e$superseded_by)) paste("corrected:", e$superseded_by) else NULL
      cae$tasks[[id]]$status <- if (is.null(outcome)) "MISSED" else "FULFILLED"
      cae$tasks[[id]]$outcome <- outcome %||% "not done in the turn"
      next
    }
    cl <- cae$claims[[t$claim_id]]
    if (identical(t$task_type, "COUNTERARGUMENT")) {
      made <- Filter(function(ch) identical(ch$challenger_agent, t$assigned_agent) && identical(ch$round_created, round),
                     cae$challenges[cl$challenge_ids])
      none <- Filter(function(d) identical(d$agent, t$assigned_agent) && identical(d$round, round), cl$no_objection_found %||% list())
      outcome <- if (length(made)) paste("challenged:", names(made)[1]) else if (length(none)) "found no credible objection" else NULL
    } else {
      ans <- Filter(function(r) identical(r$responding_agent, t$assigned_agent) && identical(r$round_created, round),
                    cae$responses[cl$response_ids])
      outcome <- if (length(ans)) paste("answered:", names(ans)[1]) else NULL
      # The assignment asked for ONE answer to all its objections: record that
      # answer against each of them that has none yet.
      if (length(ans) && isTRUE(ans[[1]]$by_claimant)) {
        rid <- names(ans)[1]
        for (h in t$challenge_ids %||% t$challenge_id) if (!is.null(cae$challenges[[h]]) && is.null(cae$challenges[[h]]$response_id)) {
          cae$challenges[[h]]$response_id <- rid; cae$challenges[[h]]$status <- "ANSWERED"
          if (!identical(cae$responses[[rid]]$challenge_id, h))
            cae$responses[[rid]]$also_answers <- union(cae$responses[[rid]]$also_answers %||% character(0), h)
        }
      }
    }
    cae$tasks[[id]]$status <- if (is.null(outcome)) "MISSED" else "FULFILLED"
    cae$tasks[[id]]$outcome <- outcome %||% "not done in the turn"
  }
  cae
}

#' Assignments still open when the debate ends never had a turn: EXPIRED.
cae_expire_tasks <- function(cae) {
  for (id in names(cae$tasks %||% list())) if (identical(cae$tasks[[id]]$status, "OPEN")) {
    cae$tasks[[id]]$status <- "EXPIRED"; cae$tasks[[id]]$outcome <- "the debate ended before this turn"
  }
  cae
}

#' A new store for a debate adjudicated as it runs.
cae_live_new <- function(topic, level, judge_provider, judge_model, panel,
                         check_sources = TRUE, strict_sources = TRUE, crossref_email = "") {
  cae <- cae_new(debate_id = paste0("DEBATE-", format(Sys.time(), "%Y%m%d%H%M%S")), topic = topic, level = level)
  cae <- .cae_configure(cae, check_sources, strict_sources, crossref_email)
  cae$live <- TRUE
  cae$judge <- list(provider = judge_provider, model = judge_model, panel = panel)
  attr(cae, "failed_rounds") <- integer(0)
  cae
}

#' The hook the debate loop calls after each round (server/13_debate_engine.R run_round; the
#' Workbench will call the same function): read the round, settle its
#' assignments, require challenges for new in-scope claims, plan the next
#' round's assignments. Never stops the debate: errors become notes.
cae_after_round <- function(cae, cfg, history, round, agents, topic, problem_details = "",
                            provider_id, api_key, model = NULL, fallbacks = list(), language = "",
                            next_round = NULL, src_ctx = NULL) {
  seats <- cae_seats(agents, history)
  out <- tryCatch({
    cae <- cae_extract_round(cae, cfg, history, round, seats, topic, problem_details, provider_id, api_key,
                             model, fallbacks, language)
    # Look up this round's new citations now (free), so a debater whose source
    # cannot be found is asked about it in the next turn.
    # A short allowance per round: the debate waits for it. Anything not looked
    # up in time stays unchecked and is retried in the final pass (review: a
    # round could otherwise block the app for up to 3 minutes).
    cae <- .cae_run_source_checks(cae, cfg, provider_id, api_key, model, fallbacks, src_ctx, budget_secs = CAE_ROUND_SOURCE_SECS)
    cae <- cae_settle_tasks(cae, round)
    cae <- assign_mandatory_challenges(cae)
    if (!is.null(next_round)) cae <- cae_plan_assignments(cae, seats, next_round)
    cae
  }, error = function(e) {
    cae$notes <- c(cae$notes, sprintf("Round %d: claim engine error (%s); the debate continued.", round, conditionMessage(e)))
    cae
  })
  out
}

#' Final adjudication pass (spec 20.11), run before synthesis: close the
#' assignment record, judge every in-scope claim still in a procedural status,
#' and list what the debate left undone. Never promotes a claim by itself.
cae_final_pass <- function(cae, cfg, provider_id, api_key, model = NULL, fallbacks = list(), topic = "",
                           language = "", progress = NULL, src_ctx = NULL) {
  cae <- cae_expire_tasks(cae)
  cae <- .cae_run_source_checks(cae, cfg, provider_id, api_key, model, fallbacks, src_ctx, progress, findings = TRUE)
  cae <- assign_mandatory_challenges(cae)
  cae <- judge_claims(cae, cfg, provider_id, api_key, model, fallbacks, cae$policy %||% CAE_DEFAULT_POLICY,
                      topic %||% cae$topic, language, progress)
  sc <- cae_in_scope(cae)
  crit <- Filter(function(c) identical(c$criticality, "CRITICAL"), sc)
  never <- names(Filter(function(c) !any(vapply(cae$challenges[c$challenge_ids], function(ch) identical(ch$source, "debate") &&
                                                  isTRUE(ch$independent), logical(1))), crit))
  unanswered <- names(Filter(function(ch) identical(ch$source, "debate") && isTRUE(ch$independent) && is.null(ch$response_id),
                             cae$challenges[unlist(lapply(sc, function(c) c$challenge_ids))]))
  missed <- Filter(function(t) t$status %in% c("MISSED", "EXPIRED"), cae$tasks %||% list())
  if (length(never)) cae$notes <- c(cae$notes, paste0("Final pass: critical claim(s) never challenged by another seat during the debate: ",
                                                      paste(never, collapse = ", "), "."))
  if (length(unanswered)) cae$notes <- c(cae$notes, sprintf("Final pass: %d objection(s) were never answered by the claimant.", length(unanswered)))
  if (length(missed)) cae$notes <- c(cae$notes, sprintf("Final pass: %d assignment(s) were missed or ran out of rounds.", length(missed)))
  cae$metrics <- cae_metrics(cae)
  cae$completed_at <- Sys.time()
  cae$ok <- TRUE
  cae
}

#' Rough cost of adjudicating a debate WHILE it runs (before any turn exists).
cae_estimate_live <- function(n_rounds, n_agents, cfg, provider_id, model = NULL, level = "standard") {
  fake <- lapply(seq_len(max(1, n_rounds * n_agents)), function(i)
    list(round = ((i - 1) %/% max(1, n_agents)) + 1, text = strrep("x", 5500)))
  cae_estimate(fake, cfg, provider_id, model, level)
}
