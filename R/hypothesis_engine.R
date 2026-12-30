# =============================================================================
# hypothesis_engine.R -- the Hypothesis Register (implementation plan step 1,
# docs/Hypotheses_and_Options_Implementation_Plan_2026-12-28.md; blueprint 3.3)
# -----------------------------------------------------------------------------
# "Generate competing explanations, identify discriminating evidence and update
# hypothesis status as new data arrives."
#
#   * Intake: Root Cause causes (with their analysis's evidence pack and the
#     judge's tests), unsettled claims, the Problem tab's symptoms, your own.
#   * Three calls (one job): a GENERATOR adds rival explanations and the null; a
#     FALSIFIER writes each one's predictions, what would refute it, which pairs
#     exclude each other, and checks that tell rivals apart; a RATER marks each
#     evidence item against each hypothesis: C consistent, I inconsistent,
#     N says nothing -- with a strength, a reason and a quote.
#   * FIXED RULES decide each status (hyp_decide), in the blueprint's words:
#     verified, strongly supported, plausible, weak, rejected, unknown. The rater
#     may only make a status more cautious. Reliability of an item is set by rule
#     from where it came from, never by the rater.
#   * The next check is ranked in R (live pairs separated / cost). Recording a
#     check's result adds a reliable item with your marks: the rules run again,
#     with no AI call.
# =============================================================================

HYP_SCHEMA_VERSION <- 1L
HYP_STATUSES <- c("VERIFIED", "STRONGLY_SUPPORTED", "PLAUSIBLE", "UNKNOWN", "WEAK", "REJECTED")
HYP_STATUS_LABELS <- c(VERIFIED = "Verified", STRONGLY_SUPPORTED = "Strongly supported", PLAUSIBLE = "Plausible",
                       UNKNOWN = "Unknown", WEAK = "Weak", REJECTED = "Rejected")
# From most support to least: the rater may only move a status to the right.
HYP_CAUTION <- c("VERIFIED", "STRONGLY_SUPPORTED", "PLAUSIBLE", "UNKNOWN", "WEAK", "REJECTED")
HYP_KINDS <- c(cause = "Cause", mechanism = "Mechanism", forecast = "Forecast", null = "Null (no real cause)")
HYP_MARKS <- c("C", "I", "N")
HYP_STRENGTH_W <- c(weak = 1, moderate = 2, strong = 3)
HYP_COST_W <- c(low = 1, medium = 2, high = 3)
HYP_MAX <- 8L            # hypotheses in a register (the generator adds up to 3 rivals and the null)
HYP_MAX_EVIDENCE <- 30L  # evidence items rated in one call
HYP_MAX_CHECKS <- 8L
# Where an evidence item came from, and whether that makes it reliable (plan 9.3):
# a verified source, a Supported claim, your data, a recorded result.
HYP_SOURCE_KINDS <- c(user_data = "Your data or observation", result = "Recorded check result",
                      claim_supported = "Supported claim (judged)", claim_other = "Claim, not supported (judged)",
                      source = "A source, not checked", reasoning = "Reasoning or opinion",
                      panel = "The panel's consensus (opinion)", finding = "Search finding")
HYP_RELIABLE_KINDS <- c("user_data", "result", "claim_supported")

.hyp_str <- function(x) { x <- as.character(unlist(x %||% ""))[1]; if (is.na(x)) "" else trimws(x) }
.hyp_chr <- function(x) { x <- as.character(unlist(x %||% character(0))); x <- trimws(x[!is.na(x)]); x[nzchar(x)] }
.hyp_norm <- function(x) gsub("[^a-z0-9 ]", "", tolower(gsub("\\s+", " ", trimws(as.character(x)))))
.hyp_clip <- function(x, n = 400) { x <- .hyp_str(x); if (nchar(x) > n) paste0(substr(x, 1, n - 1), "\u2026") else x }

# ---- records ------------------------------------------------------------------------------------
#' A new register. `question`: what the hypotheses explain (an effect, a problem).
hyp_new <- function(question = "", topic = "", debate_id = "") {
  list(schema_version = HYP_SCHEMA_VERSION, question = .hyp_str(question), topic = .hyp_str(topic), debate_id = .hyp_str(debate_id),
       created_at = Sys.time(), hypotheses = list(), evidence = list(), marks = list(), checks = list(), pairs = list(),
       data_gaps = character(0), notes = character(0), usage = list(), roles = list(), cost = NULL, rated_at = NULL)
}
hyp_present <- function(h) is.list(h) && identical(h$schema_version, HYP_SCHEMA_VERSION) && is.list(h$hypotheses)
.hyp_next_id <- function(ids, prefix) {
  n <- suppressWarnings(as.integer(sub(paste0("^", prefix), "", ids[grepl(paste0("^", prefix, "[0-9]+$"), ids)])))
  paste0(prefix, if (length(n) && any(!is.na(n))) max(n, na.rm = TRUE) + 1L else 1L)
}
#' Add a hypothesis (a near-duplicate of one already there is not added).
#' @return the register; attr "id" = the new (or existing) id
hyp_add <- function(reg, statement, kind = "cause", origin = list(source = "user")) {
  st <- .hyp_str(statement); if (!nzchar(st)) return(reg)
  dup <- Filter(function(x) identical(.hyp_norm(x$statement), .hyp_norm(st)), reg$hypotheses)
  if (length(dup)) { attr(reg, "id") <- dup[[1]]$id; return(reg) }
  if (length(reg$hypotheses) >= HYP_MAX && !identical(kind, "null")) { reg$notes <- c(reg$notes, paste0("Not added (the register holds ", HYP_MAX, "): ", .hyp_clip(st, 80))); return(reg) }
  id <- if (identical(kind, "null")) "H0" else .hyp_next_id(names(reg$hypotheses), "H")
  if (identical(kind, "null") && !is.null(reg$hypotheses[["H0"]])) { attr(reg, "id") <- "H0"; return(reg) }
  reg$hypotheses[[id]] <- list(id = id, statement = st, kind = if (kind %in% names(HYP_KINDS)) kind else "cause",
                               origin = origin, if_true = "", if_false = "", falsified_by = "", status = "UNKNOWN",
                               reasons = "No evidence rated yet.", rater_status = NA_character_, confidence_rationale = "",
                               disposition = NULL, edited = FALSE)
  attr(reg, "id") <- id
  reg
}
hyp_edit <- function(reg, id, statement = NULL, kind = NULL) {
  h <- reg$hypotheses[[id]]; if (is.null(h)) return(reg)
  if (!is.null(statement) && nzchar(.hyp_str(statement))) h$statement <- .hyp_str(statement)
  if (!is.null(kind) && kind %in% names(HYP_KINDS)) h$kind <- kind
  h$edited <- TRUE; reg$hypotheses[[id]] <- h
  hyp_update_statuses(reg)
}
hyp_remove <- function(reg, id) {
  reg$hypotheses[[id]] <- NULL
  reg$marks <- reg$marks[!grepl(paste0("\\|", id, "$"), names(reg$marks))]
  reg$pairs <- Filter(function(p) !(id %in% c(p$a, p$b)), reg$pairs)
  reg$checks <- lapply(reg$checks, function(k) { k$separates <- setdiff(k$separates, id); k$expect[[id]] <- NULL; k })
  hyp_update_statuses(reg)
}
#' Add an evidence item. `kind` one of HYP_SOURCE_KINDS; `lineage` names the
#' source it rests on (two items with one lineage are not independent).
hyp_add_evidence <- function(reg, text, kind = "user_data", ref = "", lineage = NULL, label = "") {
  tx <- .hyp_clip(text); if (!nzchar(tx)) return(reg)
  dup <- Filter(function(e) identical(.hyp_norm(e$text), .hyp_norm(tx)), reg$evidence)
  if (length(dup)) { attr(reg, "id") <- dup[[1]]$id; return(reg) }
  kind <- if (kind %in% names(HYP_SOURCE_KINDS)) kind else "reasoning"
  id <- .hyp_next_id(names(reg$evidence), "E")
  reg$evidence[[id]] <- list(id = id, text = tx, kind = kind, ref = .hyp_str(ref), label = .hyp_str(label),
                             lineage = .hyp_str(lineage %||% (if (nzchar(.hyp_str(ref))) ref else id)),
                             reliable = kind %in% HYP_RELIABLE_KINDS, route = if (kind %in% c("reasoning", "panel")) "reasoning" else "lookup",
                             added_at = Sys.time())
  attr(reg, "id") <- id
  reg
}
hyp_remove_evidence <- function(reg, id) {
  reg$evidence[[id]] <- NULL
  reg$marks <- reg$marks[!startsWith(names(reg$marks), paste0(id, "|"))]
  hyp_update_statuses(reg)
}
hyp_set_mark <- function(reg, evidence_id, hypothesis_id, mark, strength = "moderate", reason = "", quote = "", by = "rater") {
  if (is.null(reg$evidence[[evidence_id]]) || is.null(reg$hypotheses[[hypothesis_id]])) return(reg)
  mark <- toupper(.hyp_str(mark)); if (!mark %in% HYP_MARKS) mark <- "N"
  strength <- tolower(.hyp_str(strength)); if (!strength %in% names(HYP_STRENGTH_W)) strength <- "moderate"
  reg$marks[[paste0(evidence_id, "|", hypothesis_id)]] <- list(mark = mark, strength = strength, reason = .hyp_clip(reason, 300),
                                                               quote = .hyp_clip(quote, 200), by = by)
  reg
}
hyp_set_pair <- function(reg, a, b, relation = c("exclusive", "coexist")) {
  relation <- match.arg(relation)
  if (identical(a, b) || is.null(reg$hypotheses[[a]]) || is.null(reg$hypotheses[[b]])) return(reg)
  key <- paste(sort(c(a, b)), collapse = "|")
  reg$pairs <- c(Filter(function(p) !identical(paste(sort(c(p$a, p$b)), collapse = "|"), key), reg$pairs),
                 list(list(a = sort(c(a, b))[1], b = sort(c(a, b))[2], relation = relation)))
  reg
}

# ---- intake ---------------------------------------------------------------------------------------
#' Kind of an evidence pack fact (R/rca_engine.R) by its id and source.
.hyp_pack_kind <- function(f) {
  src <- tolower(.hyp_str(f$source)); id <- .hyp_str(f$id)
  if (startsWith(id, "U")) "user_data"
  else if (grepl("^clm-", tolower(id))) if (isTRUE(f$strong)) "claim_supported" else "claim_other"
  else if (startsWith(id, "P") || grepl("consensus|minority|opinion", src)) "panel"
  else if (grepl("search|finding", src)) if (isTRUE(f$strong)) "user_data" else "finding"
  else if (isTRUE(f$strong)) "user_data" else "source"
}
#' Start (or extend) a register from a Root Cause analysis: the chosen causes
#' become hypotheses, its evidence pack the evidence, the judge's tests the
#' candidate checks, its data gaps the missing data.
hyp_from_rca <- function(reg, rca, effect_id, cause_ids = NULL) {
  a <- rca$analyses[[effect_id]]; eff <- rca$effects[[effect_id]]
  if (is.null(a) || !isTRUE(a$ok)) return(reg)
  if (!nzchar(reg$question)) reg$question <- .hyp_str(eff$statement %||% a$statement)
  causes <- a$causes %||% list()
  if (is.null(cause_ids)) cause_ids <- names(causes)[vapply(causes, function(c) .hyp_str(c$status) %in% c("LIKELY", "POSSIBLE"), NA)]
  map <- character(0)
  for (cid in intersect(cause_ids, names(causes))) {
    c0 <- causes[[cid]]
    reg <- hyp_add(reg, c0$cause, "cause", list(source = "rca", ref = paste0(effect_id, ":", cid),
                                               label = paste0("Root Cause ", effect_id, ", ", tolower(.hyp_str(c0$status)), " cause ", cid)))
    map[cid] <- attr(reg, "id")
  }
  for (f in a$pack %||% list()) {
    k <- .hyp_pack_kind(f)
    lin <- if (grepl("^clm-", tolower(.hyp_str(f$id)))) sub(".*\\[sources: ([^]]+)\\].*", "\\1", .hyp_str(f$text)) else .hyp_str(f$id)
    if (identical(lin, .hyp_str(f$text))) lin <- .hyp_str(f$id)
    reg <- hyp_add_evidence(reg, f$text, k, ref = paste0(effect_id, ":", .hyp_str(f$id)), lineage = lin, label = .hyp_str(f$source))
  }
  for (t in utils::head(a$tests %||% list(), HYP_MAX_CHECKS)) {
    sep <- unname(map[intersect(.hyp_chr(t$separates), names(map))])
    reg <- hyp_add_check(reg, t$test, sep, cost = "medium", origin = "rca",
                         note = paste(c(if (nzchar(.hyp_str(t$if_positive))) paste0("If positive: ", t$if_positive),
                                        if (nzchar(.hyp_str(t$if_negative))) paste0("If negative: ", t$if_negative)), collapse = " "))
  }
  reg$data_gaps <- unique(c(reg$data_gaps, .hyp_chr(a$data_gaps)))
  reg
}
#' Claims left Contested, Unresolved or Challenge required become hypotheses
#' (an unsettled assertion is an explanation still to be tested).
hyp_from_claims <- function(reg, cae, max = 3L) {
  if (!is.list(cae) || !length(cae$claims)) return(reg)
  open <- Filter(function(c) .hyp_str(c$resolution_status) %in% c("CONTESTED", "UNRESOLVED", "CHALLENGE_REQUIRED"), cae$claims)
  for (c in utils::head(open, max)) {
    id <- .hyp_str(c$claim_id %||% "")
    reg <- hyp_add(reg, c$current_text %||% c$claim_text, "cause",
                   list(source = "claim", ref = id, label = paste0("Claim ", id, ", ", tolower(gsub("_", " ", .hyp_str(c$resolution_status))))))
  }
  reg
}
#' The Problem tab's symptoms, as evidence (observations of the problem).
hyp_from_symptoms <- function(reg, prob) {
  for (s in prob$analysis$symptoms %||% list()) {
    tx <- if (is.list(s)) .hyp_str(s$symptom %||% s$text %||% s$statement) else .hyp_str(s)
    reg <- hyp_add_evidence(reg, tx, "user_data", ref = "problem", lineage = paste0("problem:", .hyp_norm(tx)), label = "Problem tab symptom")
  }
  if (!nzchar(reg$question)) reg$question <- .hyp_str(prob$analysis$statement %||% prob$original)
  reg
}
hyp_add_check <- function(reg, test, separates = character(0), cost = "medium", origin = "falsifier", note = "", expect = list()) {
  tx <- .hyp_str(test); if (!nzchar(tx)) return(reg)
  same <- Filter(function(k) identical(.hyp_norm(k$test), .hyp_norm(tx)), reg$checks)
  if (length(same)) {   # the same check proposed again (Root Cause's judge, then the falsifier): merge what it separates and predicts
    k <- same[[1]]
    k$separates <- intersect(unique(c(k$separates, .hyp_chr(separates))), names(reg$hypotheses))
    for (h in setdiff(names(expect), names(k$expect))) k$expect[[h]] <- expect[[h]]
    if (!nzchar(k$note) && nzchar(.hyp_str(note))) k$note <- .hyp_str(note)
    reg$checks[[k$id]] <- k
    return(reg)
  }
  if (length(reg$checks) >= HYP_MAX_CHECKS * 2L) return(reg)
  id <- .hyp_next_id(names(reg$checks), "K")
  reg$checks[[id]] <- list(id = id, test = tx, separates = intersect(unique(.hyp_chr(separates)), names(reg$hypotheses)),
                           expect = expect, cost = if (cost %in% names(HYP_COST_W)) cost else "medium", origin = origin,
                           note = .hyp_str(note), result = NULL)
  reg
}

# ---- the rules ------------------------------------------------------------------------------------
#' Is evidence item `eid` discriminating for hypothesis `hid`? Its mark for
#' `hid` differs from its mark for at least one other hypothesis.
.hyp_discriminating <- function(reg, eid, hid) {
  mk <- function(h) (reg$marks[[paste0(eid, "|", h)]] %||% list(mark = "N"))$mark
  mine <- mk(hid); others <- setdiff(names(reg$hypotheses), hid)
  length(others) > 0 && any(vapply(others, mk, "") != mine)
}
#' The status of one hypothesis by the fixed rules (plan step 1.5), checked in
#' order. @return list(status, reasons)
hyp_decide <- function(reg, hid) {
  items <- names(reg$evidence)
  get <- function(e) reg$marks[[paste0(e, "|", hid)]]
  ms <- Filter(Negate(is.null), stats::setNames(lapply(items, get), items))
  rel <- function(e) isTRUE(reg$evidence[[e]]$reliable)
  w <- function(m) HYP_STRENGTH_W[[m$strength %||% "moderate"]]
  I <- names(ms)[vapply(ms, function(m) m$mark == "I", NA)]; C <- names(ms)[vapply(ms, function(m) m$mark == "C", NA)]
  relI <- Filter(rel, I); relC <- Filter(rel, C)
  strongI <- Filter(function(e) identical(ms[[e]]$strength, "strong"), relI)
  wI <- sum(vapply(I, function(e) w(ms[[e]]), 0)); wC <- sum(vapply(C, function(e) w(ms[[e]]), 0))
  discC <- Filter(function(e) .hyp_discriminating(reg, e, hid), C)
  discRelC <- Filter(rel, discC)
  lineages <- unique(vapply(discRelC, function(e) reg$evidence[[e]]$lineage %||% e, ""))
  results <- Filter(function(e) identical(reg$evidence[[e]]$kind, "result"), discRelC)
  lab <- function(ids) paste(ids, collapse = ", ")
  if (length(strongI)) return(list(status = "REJECTED", reasons = paste0("Strong, reliable evidence against it: ", lab(strongI), ".")))
  if (length(relI)) return(list(status = "WEAK", reasons = paste0("Reliable evidence against it: ", lab(relI), ".")))
  if (wI > wC) return(list(status = "WEAK", reasons = sprintf("The evidence against it outweighs the evidence for it (%s against, %s for).", lab(I), if (length(C)) lab(C) else "none")))
  if (!length(discC)) return(list(status = "UNKNOWN", reasons = if (length(C)) paste0("The evidence for it (", lab(C), ") fits its rivals equally: nothing tells it apart yet.")
                                                       else "No evidence bears on it yet."))
  if (length(lineages) >= 2 && length(results))
    return(list(status = "VERIFIED", reasons = paste0("Discriminating, reliable evidence from ", length(lineages), " independent sources (", lab(discRelC),
                                                       "), including a recorded check result (", lab(results), "); nothing reliable against it.")))
  if (length(lineages) >= 2)
    return(list(status = "STRONGLY_SUPPORTED", reasons = paste0("Discriminating, reliable evidence from ", length(lineages), " independent sources (", lab(discRelC), "); nothing reliable against it.")))
  list(status = "PLAUSIBLE", reasons = paste0("Discriminating evidence for it (", lab(discC), ")",
                                              if (length(discRelC)) paste0(", from one independent source") else ", none of it reliable yet", "; nothing reliable against it."))
}
#' The rater's proposal applies only in the cautious direction: it may lower a
#' status, never raise it; a proposed rejection the rules do not support is
#' recorded as weak (as claim adjudication does with an unsupported contradiction).
.hyp_cautious <- function(rule, proposed) {
  if (is.null(proposed) || is.na(proposed) || !proposed %in% HYP_STATUSES || identical(proposed, rule$status)) return(rule)
  r <- match(rule$status, HYP_CAUTION); p <- match(proposed, HYP_CAUTION)
  if (p <= r) { rule$reasons <- paste0(rule$reasons, " (The rater proposed ", HYP_STATUS_LABELS[[proposed]], "; the rules decide.)"); return(rule) }
  if (identical(proposed, "REJECTED")) {   # only strong, reliable evidence against rejects (rule 1): a proposal alone goes no further than weak
    if (!identical(rule$status, "WEAK")) rule$status <- "WEAK"
    rule$reasons <- paste0(rule$reasons, " The rater proposed Rejected, which the rules do not support: recorded as Weak.")
    return(rule)
  }
  rule$status <- proposed; rule$reasons <- paste0(rule$reasons, " The rater judged it ", HYP_STATUS_LABELS[[proposed]], ", more cautious than the rules require, so that stands.")
  rule
}
#' Every hypothesis's status from the rules (and the rater's cautious proposals).
hyp_update_statuses <- function(reg) {
  for (id in names(reg$hypotheses)) {
    h <- reg$hypotheses[[id]]
    d <- .hyp_cautious(hyp_decide(reg, id), h$rater_status)
    h$status <- d$status; h$reasons <- d$reasons
    reg$hypotheses[[id]] <- h
  }
  reg
}
hyp_live <- function(reg) names(reg$hypotheses)[vapply(reg$hypotheses, function(h) !identical(h$status, "REJECTED"), NA)]

#' Candidate checks ranked: pairs of live hypotheses a check separates, per unit
#' of cost (plan step 1.6). Checks with a result, or separating fewer than two
#' live hypotheses, rank last. @return data.frame(id, test, separates, cost, pairs, score)
hyp_rank_checks <- function(reg) {
  live <- hyp_live(reg)
  if (!length(reg$checks)) return(data.frame(id = character(0), test = character(0), separates = character(0), cost = character(0),
                                             pairs = numeric(0), score = numeric(0), done = logical(0), stringsAsFactors = FALSE))
  rows <- lapply(reg$checks, function(k) {
    s <- intersect(k$separates, live); n <- length(s); pairs <- if (n >= 2) n * (n - 1) / 2 else 0
    done <- !is.null(k$result)
    data.frame(id = k$id, test = k$test, separates = paste(k$separates, collapse = ", "), cost = k$cost,
               pairs = pairs, score = if (done) -1 else pairs / HYP_COST_W[[k$cost]], done = done, stringsAsFactors = FALSE)
  })
  df <- do.call(rbind, rows)
  df[order(-df$score, match(df$cost, names(HYP_COST_W)), df$id), , drop = FALSE]
}
#' Record what a check found: an evidence item (a reliable, recorded result)
#' with YOUR marks for the hypotheses it bears on, then the rules again -- no AI.
#' `marks`: named character, hypothesis id -> "C" / "I" / "N".
hyp_record_result <- function(reg, check_id, observed, marks) {
  k <- reg$checks[[check_id]]; ob <- .hyp_str(observed)
  if (is.null(k) || !nzchar(ob)) return(reg)
  reg <- hyp_add_evidence(reg, paste0("Check ", check_id, " (", .hyp_clip(k$test, 120), "): ", ob), "result",
                          ref = check_id, lineage = paste0("check:", check_id), label = "Recorded check result")
  eid <- attr(reg, "id"); attr(reg, "id") <- NULL
  for (h in intersect(names(marks), names(reg$hypotheses)))
    reg <- hyp_set_mark(reg, eid, h, marks[[h]], strength = "strong", reason = "Your reading of the check's result.", by = "you")
  reg$checks[[check_id]]$result <- list(observed = ob, evidence_id = eid, at = Sys.time(), marks = as.list(marks))
  hyp_update_statuses(reg)
}

# ---- the three calls ------------------------------------------------------------------------------
.hyp_list_text <- function(reg) {
  if (!length(reg$hypotheses)) return("(none yet)")
  paste(vapply(reg$hypotheses, function(h) sprintf("[%s] (%s) %s", h$id, h$kind, h$statement), ""), collapse = "\n")
}
.hyp_evidence_text <- function(reg) {
  ev <- utils::head(reg$evidence, HYP_MAX_EVIDENCE)
  if (!length(ev)) return("(no evidence items yet)")
  paste(vapply(ev, function(e) sprintf("[%s] (%s) %s", e$id, HYP_SOURCE_KINDS[[e$kind]], e$text), ""), collapse = "\n")
}
.hyp_lang <- function(language) if (nzchar(.hyp_str(language))) paste0("\nWrite every text field in ", language, " (keep ids and JSON keys in English).") else ""

hyp_generator_messages <- function(reg, language = "") {
  sys <- paste0("You generate COMPETING EXPLANATIONS for a problem, for a hypothesis register. Your job is generation, not judgement: ",
                "others will test and rate what you propose. Propose rival explanations the list does not yet cover -- different ",
                "mechanisms, not rewordings -- that the evidence could plausibly support or refute. Also write the NULL hypothesis for ",
                "this problem: that nothing specific is going on (chance, season, measurement or reporting changes explain it). ",
                "Reply with ONLY a JSON object: {\"rivals\": [{\"statement\": string, \"kind\": \"cause\"|\"mechanism\"|\"forecast\", \"why\": string}], ",
                "\"null_hypothesis\": string}. At most 3 rivals.", .hyp_lang(language))
  usr <- paste0("WHAT IS TO BE EXPLAINED: ", reg$question, if (nzchar(reg$topic)) paste0("\nDEBATE TOPIC: ", reg$topic) else "",
                "\n\nHYPOTHESES ALREADY IN THE REGISTER:\n", .hyp_list_text(reg), "\n\nEVIDENCE SO FAR:\n", .hyp_evidence_text(reg),
                if (length(reg$data_gaps)) paste0("\n\nMISSING DATA NOTED SO FAR:\n- ", paste(reg$data_gaps, collapse = "\n- ")) else "")
  list(list(role = "system", content = sys), list(role = "user", content = usr))
}
hyp_falsifier_messages <- function(reg, language = "") {
  sys <- paste0("You are a FALSIFIER. For each hypothesis, say what we would observe if it were true and if it were false, and what ",
                "evidence would refute it. Say which pairs of hypotheses EXCLUDE each other and which can COEXIST (both true at once, ",
                "as contributing causes). Then propose practical CHECKS that would tell the hypotheses apart -- an observation, a ",
                "measurement or a comparison someone could actually make -- naming the hypotheses each check separates and what each ",
                "of them predicts for it. Prefer cheap checks. Reply with ONLY a JSON object: ",
                "{\"hypotheses\": [{\"id\": string, \"if_true\": string, \"if_false\": string, \"falsified_by\": string}], ",
                "\"pairs\": [{\"a\": string, \"b\": string, \"relation\": \"exclusive\"|\"coexist\"}], ",
                "\"checks\": [{\"test\": string, \"separates\": [string], \"expect\": {\"<hypothesis id>\": string}, \"cost\": \"low\"|\"medium\"|\"high\"}]}. ",
                "At most ", HYP_MAX_CHECKS, " checks.", .hyp_lang(language))
  usr <- paste0("WHAT IS TO BE EXPLAINED: ", reg$question, "\n\nHYPOTHESES:\n", .hyp_list_text(reg),
                "\n\nEVIDENCE SO FAR:\n", .hyp_evidence_text(reg))
  list(list(role = "system", content = sys), list(role = "user", content = usr))
}
hyp_rater_messages <- function(reg, language = "") {
  sys <- paste0("You RATE EVIDENCE against competing hypotheses (analysis of competing hypotheses). For EVERY evidence item and EVERY ",
                "hypothesis, give a mark: C = consistent (the item is what we would expect if the hypothesis were true), ",
                "I = inconsistent (we would not expect it if the hypothesis were true), N = the item says nothing about it. ",
                "Inconsistency matters most: an item consistent with every hypothesis tells them apart not at all. Give a strength ",
                "(weak / moderate / strong) for C and I marks, a one-line reason, and the words of the item you rely on. Judge only ",
                "from the items given; do not invent evidence. You may also propose a status for each hypothesis -- fixed rules decide ",
                "it, and your proposal can only make it more cautious. Statuses: VERIFIED, STRONGLY_SUPPORTED, PLAUSIBLE, UNKNOWN, WEAK, REJECTED. ",
                "Reply with ONLY a JSON object: {\"marks\": [{\"evidence_id\": string, \"hypothesis_id\": string, \"mark\": \"C\"|\"I\"|\"N\", ",
                "\"strength\": \"weak\"|\"moderate\"|\"strong\", \"reason\": string, \"quote\": string}], ",
                "\"statuses\": [{\"hypothesis_id\": string, \"proposed\": string, \"rationale\": string}]}. ",
                "N marks may be left out.", .hyp_lang(language))
  usr <- paste0("WHAT IS TO BE EXPLAINED: ", reg$question, "\n\nHYPOTHESES:\n", .hyp_list_text(reg),
                "\n\nEVIDENCE ITEMS:\n", .hyp_evidence_text(reg))
  list(list(role = "system", content = sys), list(role = "user", content = usr))
}

.hyp_call <- function(reg, role, r, cfg, msgs, required, temperature) {
  k <- role_call(reg, role, r, cfg, msgs, required, prefix = "hypotheses", temperature = temperature, add_role = TRUE)
  list(reg = k$rec, res = k$res)
}
#' Apply the generator's reply: up to 3 rivals and the null.
.hyp_apply_generator <- function(reg, parsed) {
  for (x in utils::head(parsed$rivals %||% list(), 3)) if (is.list(x))
    reg <- hyp_add(reg, x$statement, .hyp_str(x$kind) %||% "cause", list(source = "generator", label = "Generator (rival explanation)", why = .hyp_str(x$why)))
  nul <- .hyp_str(parsed$null_hypothesis)
  if (is.null(reg$hypotheses[["H0"]]))
    reg <- hyp_add(reg, if (nzchar(nul)) nul else "Nothing specific is going on: chance, season, or changes in measurement or reporting explain it.",
                   "null", list(source = "null", label = "Always added: the null"))
  attr(reg, "id") <- NULL
  reg
}
.hyp_apply_falsifier <- function(reg, parsed) {
  for (x in parsed$hypotheses %||% list()) {
    id <- .hyp_str(x$id); h <- reg$hypotheses[[id]]; if (is.null(h)) next
    h$if_true <- .hyp_clip(x$if_true, 300); h$if_false <- .hyp_clip(x$if_false, 300); h$falsified_by <- .hyp_clip(x$falsified_by, 300)
    reg$hypotheses[[id]] <- h
  }
  for (p in parsed$pairs %||% list()) {
    rel <- tolower(.hyp_str(p$relation)); if (!rel %in% c("exclusive", "coexist")) next
    reg <- hyp_set_pair(reg, .hyp_str(p$a), .hyp_str(p$b), rel)
  }
  for (k in utils::head(parsed$checks %||% list(), HYP_MAX_CHECKS)) if (is.list(k)) {
    ex <- k$expect %||% list(); ex <- ex[intersect(names(ex), names(reg$hypotheses))]
    reg <- hyp_add_check(reg, k$test, .hyp_chr(k$separates), tolower(.hyp_str(k$cost)), "falsifier",
                         expect = lapply(ex, function(v) .hyp_clip(v, 200)))
  }
  reg
}
.hyp_apply_rater <- function(reg, parsed) {
  for (m in parsed$marks %||% list()) if (is.list(m))
    reg <- hyp_set_mark(reg, .hyp_str(m$evidence_id), .hyp_str(m$hypothesis_id), m$mark, .hyp_str(m$strength), m$reason, m$quote)
  for (s in parsed$statuses %||% list()) {
    id <- .hyp_str(s$hypothesis_id); h <- reg$hypotheses[[id]]; if (is.null(h)) next
    p <- toupper(.hyp_str(s$proposed)); h$rater_status <- if (p %in% HYP_STATUSES) p else NA_character_
    h$confidence_rationale <- .hyp_clip(s$rationale, 400); reg$hypotheses[[id]] <- h
  }
  reg$rated_at <- Sys.time()
  hyp_update_statuses(reg)
}
#' Rate the evidence (one call): marks and the rater's cautious proposals, then the rules.
hyp_rate <- function(reg, cfg, roles, language = "", progress = NULL) {
  say <- function(m) if (is.function(progress)) progress(m)
  if (length(reg$hypotheses) < 2 || !length(reg$evidence)) {
    reg$notes <- c(reg$notes, "Nothing to rate: the register needs at least two hypotheses and one evidence item."); reg$ok <- TRUE; return(reg)
  }
  say("rater marking the evidence")
  k <- .hyp_call(reg, "rater", roles$rater, cfg, hyp_rater_messages(reg, language), "marks", 0.1); reg <- k$reg
  if (is.null(k$res$parsed)) { reg$ok <- FALSE; reg$error <- paste0("the rater's reply was unusable (", .hyp_str(k$res$error) %||% "?", ")"); return(reg) }
  reg <- .hyp_apply_rater(reg, k$res$parsed); reg$ok <- TRUE
  reg
}
#' Build the register: generator, falsifier, rater, then the rules. A failed
#' generator or falsifier weakens the register but does not stop it.
#' `roles`: list(generator =, falsifier =, rater =) each list(provider, key, model, fallbacks).
hyp_build <- function(reg, cfg, roles, language = "", progress = NULL) {
  say <- function(m) if (is.function(progress)) progress(m)
  reg$notes <- character(0)
  if (!is.null(roles$generator)) {
    say("generator adding rival explanations")
    k <- .hyp_call(reg, "generator", roles$generator, cfg, hyp_generator_messages(reg, language), "rivals", 0.6); reg <- k$reg
    if (!is.null(k$res$parsed)) reg <- .hyp_apply_generator(reg, k$res$parsed)
    else { reg$notes <- c(reg$notes, "The generator's reply was unusable: no rival explanations were added."); reg <- .hyp_apply_generator(reg, list()) }
  }
  if (length(reg$hypotheses) < 2) { reg$ok <- FALSE; reg$error <- "the register needs at least two hypotheses to compare"; return(reg) }
  if (!is.null(roles$falsifier)) {
    say("falsifier writing predictions and checks")
    k <- .hyp_call(reg, "falsifier", roles$falsifier, cfg, hyp_falsifier_messages(reg, language), "hypotheses", 0.3); reg <- k$reg
    if (!is.null(k$res$parsed)) reg <- .hyp_apply_falsifier(reg, k$res$parsed)
    else reg$notes <- c(reg$notes, "The falsifier's reply was unusable: no predictions or new checks were added.")
  }
  hyp_rate(reg, cfg, roles, language, progress)
}

#' Cost estimate of a build (3 calls) or a re-rating (1 call), from the register's size.
hyp_estimate <- function(cfg, roles, reg = NULL, rate_only = FALSE) {
  nh <- max(3L, length(reg$hypotheses %||% list()) + if (rate_only) 0L else 3L); ne <- max(3L, min(HYP_MAX_EVIDENCE, length(reg$evidence %||% list())))
  base <- 900 + 60 * nh + 70 * ne
  pr <- function(r) model_price(cfg, roles[[r]]$provider %||% "", roles[[r]]$model)
  usd <- if (rate_only) price_usd(pr("rater"), base + 400, 120 + 45 * nh * ne)
         else price_usd(pr("generator"), base, 700) + price_usd(pr("falsifier"), base + 400, 600 + 160 * nh) +
              price_usd(pr("rater"), base + 400, 120 + 45 * nh * ne)
  list(calls = if (rate_only) 1L else 3L, low = round(usd * 0.6, 3), high = round(usd * 1.6, 3))
}

# ---- views ------------------------------------------------------------------------------------------
#' The register as a table for the tab (one row per hypothesis).
hyp_table <- function(reg) {
  hs <- reg$hypotheses %||% list()
  if (!length(hs)) return(data.frame(ID = character(0), Hypothesis = character(0), Status = character(0), Origin = character(0), check.names = FALSE))
  ord <- order(match(vapply(hs, function(h) h$status, ""), HYP_STATUSES), names(hs))
  hs <- hs[ord]
  data.frame(ID = names(hs), Hypothesis = vapply(hs, function(h) h$statement, ""),
             Status = vapply(hs, function(h) HYP_STATUS_LABELS[[h$status]], ""),
             Origin = vapply(hs, function(h) .hyp_str(h$origin$label) %||% "", ""), check.names = FALSE, stringsAsFactors = FALSE)
}
.hyp_esc <- function(x) htmltools::htmlEscape(as.character(x), attribute = TRUE)
#' The evidence matrix (items by hypotheses) as HTML: marks in colour, reasons on
#' hover, the inconsistency count per hypothesis. Shared by the tab and the report.
hyp_matrix_html <- function(reg) {
  hs <- names(reg$hypotheses); ev <- reg$evidence
  if (!length(hs) || !length(ev)) return("<p class='text-muted'>No evidence matrix yet: build the register.</p>")
  col <- c(C = "#1b7a3d", I = "#b42318", N = "#6b7280")
  cell <- function(e, h) {
    m <- reg$marks[[paste0(e, "|", h)]]; if (is.null(m)) return("<td style='text-align:center;color:#9aa1a9'>&middot;</td>")
    tip <- paste0(m$mark, if (m$mark != "N") paste0(" (", m$strength, ")") else "", ": ", m$reason, if (nzchar(m$quote)) paste0(" \u2014 \u201c", m$quote, "\u201d") else "",
                  if (identical(m$by, "you")) " [your mark]" else "")
    sprintf("<td style='text-align:center;font-weight:600;color:%s' title='%s'>%s%s</td>", col[[m$mark]], .hyp_esc(tip), m$mark,
            if (identical(m$strength, "strong") && m$mark != "N") "<sup>+</sup>" else "")
  }
  rows <- vapply(names(ev), function(e) {
    x <- ev[[e]]
    paste0("<tr><td><b>", e, "</b> ", .hyp_esc(.hyp_clip(x$text, 140)), " <span style='color:#6b7280;font-size:0.85em'>(",
           .hyp_esc(HYP_SOURCE_KINDS[[x$kind]]), if (isTRUE(x$reliable)) ", reliable" else "", ")</span></td>",
           paste(vapply(hs, function(h) cell(e, h), ""), collapse = ""), "</tr>")
  }, "")
  nI <- vapply(hs, function(h) sum(vapply(names(ev), function(e) identical((reg$marks[[paste0(e, "|", h)]] %||% list(mark = ""))$mark, "I"), NA)), 0)
  paste0("<table class='table table-sm hyp-matrix'><thead><tr><th>Evidence</th>",
         paste(vapply(hs, function(h) sprintf("<th style='text-align:center' title='%s'>%s</th>", .hyp_esc(reg$hypotheses[[h]]$statement), h), ""), collapse = ""),
         "</tr></thead><tbody>", paste(rows, collapse = ""), "</tbody>",
         "<tfoot><tr><td style='color:#6b7280'>Inconsistent items (counted in R)</td>",   # a footer: stays last when the table is sorted
         paste(sprintf("<td style='text-align:center;font-weight:600'>%d</td>", as.integer(nI)), collapse = ""), "</tr></tfoot></table>",
         "<p style='color:#6b7280;font-size:0.85em'>C consistent &middot; I inconsistent &middot; N says nothing &middot; <sup>+</sup> strong. Hover a mark for its reason.</p>")
}

# ---- approval, re-adjudication, scorecard, report (plan steps 2 and 4) -----------------------------
#' What a diagnosis rests on, for its fingerprint: the chosen hypotheses' wording
#' and status, and every evidence item and mark bearing on them.
hyp_evidence_basis <- function(reg, ids) {
  ids <- intersect(ids, names(reg$hypotheses))
  list(h = lapply(reg$hypotheses[ids], function(h) list(h$statement, h$status)),
       e = lapply(reg$evidence, function(e) list(e$text, e$kind, e$reliable)),
       m = reg$marks[grepl(paste0("\\|(", paste(ids, collapse = "|"), ")$"), names(reg$marks))])
}
#' After the claim register is adjudicated again (claims numbered afresh, some
#' statuses changed): items that came from a claim are relinked by their text,
#' and their reliability follows the claim's NEW status. One that is no longer
#' in the register stops counting as reliable. @return the register (attr
#' "relinked" = c(kept, lost))
hyp_relink_claims <- function(reg, cae) {
  if (!hyp_present(reg) || !length(reg$evidence)) return(reg)
  cl <- if (is.list(cae)) cae$claims %||% list() else list()
  key <- function(x) .hyp_norm(sub("\\s*\\[sources:[^]]*\\]\\s*$", "", .hyp_str(x)))
  by_text <- stats::setNames(names(cl), vapply(cl, function(c) key(c$current_text %||% c$claim_text), ""))
  kept <- 0L; lost <- 0L
  for (id in names(reg$evidence)) {
    e <- reg$evidence[[id]]
    if (!e$kind %in% c("claim_supported", "claim_other") && !grepl("CLM-", e$ref, fixed = TRUE)) next
    gone <- " (no longer in the claim register)"; e$label <- sub(gone, "", .hyp_str(e$label), fixed = TRUE)   # said once; unsaid if the claim is back
    cid <- by_text[key(e$text)]
    if (length(cid) && !is.na(cid)) {
      st <- .hyp_str(cl[[cid]]$resolution_status)
      e$kind <- if (identical(st, "SUPPORTED")) "claim_supported" else "claim_other"
      e$ref <- sub("CLM-[0-9]+", cid, e$ref); if (!grepl("CLM-", e$ref, fixed = TRUE)) e$ref <- cid
      kept <- kept + 1L
    } else { e$kind <- "claim_other"; e$label <- paste0(e$label, gone); lost <- lost + 1L }
    e$reliable <- e$kind %in% HYP_RELIABLE_KINDS
    reg$evidence[[id]] <- e
  }
  reg <- hyp_update_statuses(reg)
  attr(reg, "relinked") <- c(kept = kept, lost = lost)
  reg
}
#' Hypothesis discrimination (blueprint 7), from the records: the share of live
#' hypotheses that have discriminating evidence, and the checks recorded.
hyp_scorecard <- function(reg) {
  if (!hyp_present(reg) || !length(reg$hypotheses)) return(NULL)
  live <- hyp_live(reg)
  disc <- vapply(live, function(h) any(vapply(names(reg$evidence), function(e)
    !is.null(reg$marks[[paste0(e, "|", h)]]) && reg$marks[[paste0(e, "|", h)]]$mark != "N" && .hyp_discriminating(reg, e, h), NA)), NA)
  done <- sum(vapply(reg$checks, function(k) !is.null(k$result), NA))
  list(live = length(live), discriminated = sum(disc), share = if (length(live)) round(100 * mean(disc)) else NA_integer_,
       checks = length(reg$checks), checks_done = done,
       line = sprintf("Hypothesis discrimination: %d of %d live hypotheses have discriminating evidence (%s%%); %d of %d checks recorded.",
                      sum(disc), length(live), if (length(live)) round(100 * mean(disc)) else "-", done, length(reg$checks)))
}
#' The register as an HTML report body (statuses with reasons, the matrix, the
#' checks and their results). `decision_html`: the diagnosis decision, written
#' by the caller (R/decision_log.R).
hyp_report_html <- function(reg, decision_html = "") {
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  hs <- reg$hypotheses[order(match(vapply(reg$hypotheses, function(h) h$status, ""), HYP_STATUSES), names(reg$hypotheses))]
  rows <- vapply(hs, function(h) paste0("<tr><td><b>", h$id, "</b></td><td>", esc(h$statement), "</td><td>", esc(HYP_STATUS_LABELS[[h$status]]),
                                        if (!is.null(h$disposition)) paste0("<br><i>", esc(h$disposition), "</i>") else "",
                                        "</td><td>", esc(h$reasons), if (nzchar(h$if_true)) paste0("<br><span class='text-muted'>If true: ", esc(h$if_true), "</span>") else "",
                                        "</td><td>", esc(.hyp_str(h$origin$label)), "</td></tr>"), "")
  k <- hyp_rank_checks(reg)
  checks <- if (nrow(k)) paste0("<ol>", paste(vapply(seq_len(nrow(k)), function(i) { ck <- reg$checks[[k$id[i]]]
    paste0("<li><b>", ck$id, "</b> ", esc(ck$test), " <span class='text-muted'>(tells apart ", esc(k$separates[i]), "; cost ", ck$cost, ")</span>",
           if (!is.null(ck$result)) paste0("<br>Found: ", esc(ck$result$observed)) else "", "</li>") }, ""), collapse = ""), "</ol>") else "<p>None.</p>"
  sc <- hyp_scorecard(reg)
  paste0("<p><b>Explaining:</b> ", esc(reg$question), "</p>",
         if (!is.null(sc)) paste0("<p class='text-muted'>", esc(sc$line), "</p>") else "",
         "<h2>Hypotheses</h2><table class='dm'><tr><th>#</th><th>Hypothesis</th><th>Status</th><th>Why (the rules)</th><th>Origin</th></tr>",
         paste(rows, collapse = ""), "</table>",
         "<h2>Evidence against each hypothesis</h2>", hyp_matrix_html(reg),
         "<h2>Checks that tell them apart</h2>", checks,
         if (length(reg$data_gaps)) paste0("<h2>Missing data</h2><ul>", paste0("<li>", esc(reg$data_gaps), "</li>", collapse = ""), "</ul>") else "",
         "<h2>Diagnosis decision</h2>", if (nzchar(decision_html)) decision_html else "<p class='text-muted'>Not decided yet.</p>",
         "<p class='text-muted' style='font-size:0.85em'>Statuses are set by fixed rules from the evidence; an AI rater marked the evidence and could only make a status more cautious.</p>")
}
