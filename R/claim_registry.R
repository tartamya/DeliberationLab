# =============================================================================
# claim_registry.R -- Claim Adjudication Engine (CAE), part 1 of 3
# -----------------------------------------------------------------------------
# The claim inventory: what was ASSERTED in a debate, by whom, in which round,
# about what population and under which conditions -- with a persistent id
# (CLM-000001 ...) that never changes for the life of the debate. This module
# never decides whether a claim is true; claim_adjudicator.R does that.
#
# Why a registry of its own: the knowledge graph's node ids are round-scoped
# ("r3_claim1"), because the moderator starts fresh each round, so the same
# proposition has a different id every round. The CAE keeps its own ids and
# LINKS them to graph nodes instead of changing the graph (Idea Evolution and
# the scorecard depend on the graph's scheme). See docs/CAE_Architecture_Mapping.md.
#
# Everything lives in ONE plain list -- the "cae" object -- made by cae_new()
# and saved inside the debate's session .rds as state$cae. All functions are
# pure: they take the cae object and return an updated copy. No reactivity, no
# file I/O, no package beyond what the app already uses.
# =============================================================================

CAE_SCHEMA_VERSION <- "1.0.0"

CLAIM_TYPES <- c("EMPIRICAL", "CAUSAL", "MECHANISTIC", "STATISTICAL", "PREDICTIVE",
                 "NORMATIVE", "ASSUMPTION", "INTERPRETATIVE")
CLAIM_CRITICALITY <- c("CRITICAL", "MATERIAL", "ANCILLARY")
CHALLENGE_TYPES <- c("LOGICAL", "EVIDENCE_BASED", "METHODOLOGICAL", "STATISTICAL", "CAUSAL",
                     "SCOPE", "COUNTEREXAMPLE", "PRACTICAL", "SAFETY")
RESPONSE_TYPES <- c("DEFEND", "REVISE", "PARTIAL_CONCESSION", "WITHDRAW")
CLAIM_RELATIONSHIPS <- c("SUPPORTS", "CONTRADICTS", "DEPENDS_ON", "QUALIFIES", "REFINES",
                         "SUPERSEDES", "PROVIDES_CONTEXT")

# Below this the extractor's type is recorded as UNCLASSIFIED (spec 6.1/14.3:
# never silently force an uncertain classification).
CAE_TYPE_CONFIDENCE_MIN <- 0.6

# Adjudication level -> which criticalities are in scope.
CAE_LEVELS <- list(light = "CRITICAL", standard = c("CRITICAL", "MATERIAL"),
                   thorough = c("CRITICAL", "MATERIAL", "ANCILLARY"))

# Proposer used for propositions that come from the debate question or a study
# under discussion rather than from a seat. No seat can defend them.
CAE_TOPIC_AGENT <- "TOPIC"

# ---- the store ---------------------------------------------------------------

#' An empty CAE store for one debate. Every record table is a named list keyed
#' by record id; ids come from per-prefix counters and are never reused.
cae_new <- function(debate_id = NULL, topic = "", level = "standard") {
  list(schema_version = CAE_SCHEMA_VERSION,
       debate_id = debate_id %||% paste0("DEBATE-", format(Sys.time(), "%Y%m%d%H%M%S")),
       topic = topic, level = level, created_at = Sys.time(),
       claims = list(), evidence = list(), challenges = list(), responses = list(),
       falsification = list(), adjudications = list(), status_history = list(),
       revisions = list(), relations = list(),
       tasks = list(),              # in-debate assignments (step 2): TSK-000001 ...
       counters = list(), last_id = NULL, notes = character(0), usage = list())
}

#' Is this a usable CAE store? (NULL for sessions saved before CAE existed.)
cae_present <- function(cae) is.list(cae) && !is.null(cae$schema_version) && is.list(cae$claims)

# Append one record to a table under a fresh id; the id is left in cae$last_id.
.cae_add <- function(cae, table, prefix, rec, id_field) {
  n <- (cae$counters[[prefix]] %||% 0L) + 1L
  cae$counters[[prefix]] <- n
  id <- sprintf("%s-%06d", prefix, n)
  rec[[id_field]] <- id
  rec$debate_id <- cae$debate_id
  cae[[table]][[id]] <- rec
  cae$last_id <- id
  cae
}

# Map a free-text label onto a controlled vocabulary: letters only, case-blind.
.cae_vocab <- function(x, vocab, default = NA_character_) {
  if (is.null(x) || length(x) != 1 || is.na(x)) return(default)
  hit <- match(gsub("[^A-Z]", "", toupper(as.character(x))), gsub("[^A-Z]", "", vocab))
  if (is.na(hit)) default else vocab[hit]
}

# The first value of a model's field as one trimmed string ("" if none). Shared by
# every engine (Root Cause and the Problem tab had their own copies; merged
# 2026-12-25). unlist() first: a JSON array starting with null used to crash it.
.cae_str <- function(x) {
  x <- unlist(x, use.names = FALSE)
  if (!length(x) || is.na(x[1])) "" else trimws(as.character(x[1]))
}
# Every element joined with a space (argument_check.R and resolution_check.R had
# identical copies; merged 2026-12-27).
.cae_join <- function(x) trimws(paste(unlist(x %||% ""), collapse = " "))
.cae_chr <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))
  v <- trimws(as.character(unlist(x, use.names = FALSE))); v[!is.na(v) & nzchar(v)]
}

# ---- text similarity (deterministic duplicate and graph-link checks) ----------
.CAE_STOP <- c("the", "a", "an", "of", "to", "in", "on", "and", "or", "is", "are", "be", "that",
               "this", "it", "for", "with", "as", "by", "at", "from", "its", "their", "was", "were")
.CAE_NEGATORS <- c("not", "no", "never", "none", "cannot", "without", "neither", "nor", "isnt",
                   "arent", "doesnt", "dont", "didnt", "wont", "independent", "unrelated", "fails",
                   # Hindi / Marathi: the app debates in these languages too
                   "\u0928\u0939\u0940\u0902", "\u0928\u0939\u0940", "\u0928", "\u0928\u093e",
                   "\u0928\u093e\u0939\u0940", "\u0928\u0915\u094b", "\u092e\u0924")

# Words of any script: letters and digits in the Unicode sense. A Latin-only
# pattern reduced every Devanagari claim to "" (review, 2026-12-13), and two
# empty texts compared as identical, so a Marathi debate collapsed into one claim.
.cae_tokens <- function(txt) {
  w <- strsplit(gsub("[^\\p{L}\\p{N}\\p{M} ]", " ", tolower(gsub("['’]", "", txt %||% "")), perl = TRUE), "\\s+")[[1]]
  w[nzchar(w)]
}

#' A seat's role from a named roles vector, "" if the seat is not in it.
#' (`roles[[name]]` raises an error for a missing name on an atomic vector.)
cae_role_of <- function(roles, name) {
  if (length(name) != 1 || is.na(name) || !(name %in% names(roles))) return("")
  r <- roles[[name]]; if (is.na(r)) "" else r
}

#' Everyone who has asserted a claim: its proponent and later restaters.
cae_owners <- function(claim) unique(c(claim$proposer_agent, vapply(claim$also_asserted_by %||% list(), function(p) p$agent, "")))
.cae_jaccard <- function(a, b) {
  a <- setdiff(unique(a), .CAE_STOP); b <- setdiff(unique(b), .CAE_STOP)
  if (!length(a) || !length(b)) return(0)
  length(intersect(a, b)) / length(union(a, b))
}
# Odd number of negators = negated. Two texts with different polarity are never
# duplicates, however many words they share ("X raises Y" / "X does not raise Y").
.cae_negated <- function(tokens) (sum(tokens %in% .CAE_NEGATORS) %% 2L) == 1L

# Two population descriptions name the same group if one contains (most of)
# the other. Unstated on either side: no evidence of a difference.
.cae_same_population <- function(p1, p2) {
  a <- setdiff(unique(.cae_tokens(p1 %||% "")), .CAE_STOP); b <- setdiff(unique(.cae_tokens(p2 %||% "")), .CAE_STOP)
  if (!length(a) || !length(b)) return(TRUE)
  length(intersect(a, b)) / min(length(a), length(b)) >= 0.5
}

#' Near-identical wording AND the same polarity. The extractor's semantic
#' judgement (duplicate_of) handles paraphrase; this only catches restatements
#' the extractor missed.
cae_same_claim_text <- function(a, b, threshold = 0.85) {
  ta <- .cae_tokens(a); tb <- .cae_tokens(b)
  .cae_negated(ta) == .cae_negated(tb) && .cae_jaccard(ta, tb) >= threshold
}

# ---- claims ----------------------------------------------------------------------

#' Build a claim record (spec section 6) from extractor output. Text is kept
#' verbatim; `current_text` changes only through update_claim().
new_claim <- function(text, agent, round, type = NA, type_confidence = NA, criticality = NA,
                      scope = list(), assumptions = character(0), source_turn = NULL,
                      compound_source = "", agent_model = "") {
  ty <- .cae_vocab(type, CLAIM_TYPES, "UNCLASSIFIED")
  tc <- suppressWarnings(as.numeric(type_confidence %||% NA))
  if (!is.na(tc) && tc < CAE_TYPE_CONFIDENCE_MIN) ty <- "UNCLASSIFIED"
  list(claim_text = .cae_str(text), current_text = .cae_str(text), normalized_text = NULL,
       claim_type = ty, type_confidence = tc,
       criticality = .cae_vocab(criticality, CLAIM_CRITICALITY, "MATERIAL"),
       proposer_agent = .cae_str(agent), proposer_model = .cae_str(agent_model),
       round_created = as.integer(round),
       also_asserted_by = list(),                # later restatements, provenance kept
       source_turn = source_turn, compound_source = .cae_str(compound_source),
       parent_claim_ids = character(0), dependency_claim_ids = character(0),
       scope = list(population = .cae_str(scope$population), context = .cae_str(scope$context),
                    geography = .cae_str(scope$geography), time_period = .cae_str(scope$time_period),
                    conditions = .cae_chr(scope$conditions)),
       assumptions = .cae_chr(assumptions),
       supporting_evidence_ids = character(0), opposing_evidence_ids = character(0),
       challenge_ids = character(0), response_ids = character(0), falsification_ids = character(0),
       kg_node_ids = character(0), evidence_grade = NULL,
       no_objection_found = list(),             # assigned challengers who found none, with reasons
       resolution_status = NA_character_, confidence = NULL, adjudication_id = NULL,
       overridden = FALSE, created_at = Sys.time(), updated_at = Sys.time())
}

#' Register a claim (spec 14.4). Validates required fields; a restatement of an
#' existing claim (same text and polarity) is NOT added again -- the existing
#' claim gains a provenance entry instead, and its id is returned in last_id
#' with attr(cae, "duplicate") = TRUE.
register_claim <- function(cae, claim) {
  if (!nzchar(claim$claim_text %||% "")) stop("register_claim: claim text is empty")
  if (!nzchar(claim$proposer_agent %||% "")) stop("register_claim: proposer agent is missing")
  if (is.na(claim$round_created %||% NA)) stop("register_claim: round is missing")
  dup <- find_duplicate_claims(claim, cae$claims, cae$responses %||% list())
  if (length(dup)) {
    cae <- add_claim_provenance(cae, dup[1], claim$proposer_agent, claim$round_created)
    cae$last_id <- dup[1]; attr(cae, "duplicate") <- TRUE
    return(cae)
  }
  claim$resolution_status <- "PROPOSED"
  cae <- .cae_add(cae, "claims", "CLM", claim, "claim_id")
  id <- cae$last_id
  cae <- .cae_history(cae, id, NA_character_, "PROPOSED", "Claim registered", "REGISTRATION",
                      claim$round_created)
  cae$last_id <- id; attr(cae, "duplicate") <- FALSE
  cae
}

#' Ids of existing claims that are the SAME proposition as `new_claim`
#' (spec 14.5, deterministic part). Contradictory claims and claims with a
#' different stated population are never returned.
find_duplicate_claims <- function(new_claim, existing_claims, responses = list()) {
  norm <- function(x) paste(.cae_tokens(x), collapse = " ")
  nt <- norm(new_claim$claim_text)
  if (!nzchar(nt)) return(character(0))          # no words at all: never "identical" to anything
  ids <- character(0)
  for (c in existing_claims) {
    # Every wording the claim has had: original, current, and any narrowed
    # version its proponent offered under challenge (a later restatement of
    # the narrowed claim is the same claim, not a new one).
    mods <- vapply(Filter(function(r) identical(r$target_claim_id, c$claim_id) && nzchar(r$modified_claim_text %||% ""),
                          responses), function(r) r$modified_claim_text, "")
    texts <- unique(c(c$claim_text, c$current_text, mods))
    if (!any(vapply(texts, function(t) identical(norm(t), nt) || cae_same_claim_text(t, new_claim$claim_text), logical(1)))) next
    # Different populations are different claims (spec 14.5) -- but the
    # population is the extractor's paraphrase, so test CONTAINMENT, not
    # equality: "community-dwelling adults" is within "largely non-deficient
    # community-dwelling adults over 65" (first live run kept an identical VITAL
    # sentence twice over exactly that); "healthy adults" and "type 2 diabetic
    # patients" are not.
    if (!.cae_same_population(c$scope$population, new_claim$scope$population)) next
    ids <- c(ids, c$claim_id)
  }
  ids
}

#' Record that `agent` asserted an existing claim again in `round`.
add_claim_provenance <- function(cae, claim_id, agent, round) {
  cl <- cae$claims[[claim_id]]
  if (is.null(cl)) return(cae)
  seen <- vapply(cl$also_asserted_by, function(p) paste(p$agent, p$round), "")
  if (!(paste(agent, round) %in% c(paste(cl$proposer_agent, cl$round_created), seen)))
    cl$also_asserted_by <- c(cl$also_asserted_by, list(list(agent = agent, round = as.integer(round))))
  cae$claims[[claim_id]] <- cl
  cae
}

#' Change a claim's content (spec 14.7). The original claim_text is NEVER
#' overwritten: a new wording goes to current_text, and every change leaves a
#' revision record with the old values.
update_claim <- function(cae, claim_id, changes, reason, round = NA) {
  cl <- cae$claims[[claim_id]]
  if (is.null(cl)) stop("update_claim: unknown claim ", claim_id)
  if (!nzchar(reason %||% "")) stop("update_claim: a reason is required")
  if (!is.null(changes$claim_text)) { changes$current_text <- changes$claim_text; changes$claim_text <- NULL }
  forbidden <- intersect(names(changes), c("claim_id", "resolution_status", "created_at", "debate_id"))
  if (length(forbidden)) stop("update_claim: use update_claim_status() for ", paste(forbidden, collapse = ", "))
  old <- cl[names(changes)]
  cae <- .cae_add(cae, "revisions", "REV",
                  list(claim_id = claim_id, old = old, new = changes, reason = reason,
                       round = as.integer(round), timestamp = Sys.time()), "revision_id")
  for (nm in names(changes)) cl[[nm]] <- changes[[nm]]
  cl$updated_at <- Sys.time()
  cae$claims[[claim_id]] <- cl
  cae
}

#' Claims filtered by status, criticality and round (spec 14.8).
get_claims <- function(cae, status = NULL, criticality = NULL, round_id = NULL) {
  Filter(function(c) (is.null(status) || c$resolution_status %in% status) &&
                     (is.null(criticality) || c$criticality %in% criticality) &&
                     (is.null(round_id) || c$round_created %in% round_id), cae$claims)
}

#' Claims in scope for the adjudication level.
cae_in_scope <- function(cae, level = cae$level %||% "standard") {
  get_claims(cae, criticality = CAE_LEVELS[[level]] %||% CAE_LEVELS$standard)
}

# Status history is append-only (spec 12.4). Used by register_claim() and by
# update_claim_status() in claim_adjudicator.R.
.cae_history <- function(cae, claim_id, previous, new, reason, trigger, round,
                         operator = NULL, override = FALSE) {
  .cae_add(cae, "status_history", "HIS",
           list(claim_id = claim_id, previous_status = previous, new_status = new,
                reason = reason, triggering_event = trigger, round = as.integer(round %||% NA),
                operator = operator, override = isTRUE(override), timestamp = Sys.time()),
           "history_id")
}

#' Dependency / relation edge between two registered claims (spec 14.6).
#' Rejected (returns cae unchanged, with a note) if either id is unknown or
#' the relation is outside the vocabulary: an LLM naming a relationship is
#' not enough to create an edge.
add_claim_relation <- function(cae, from, to, relation, strength = "MATERIAL") {
  rel <- .cae_vocab(relation, CLAIM_RELATIONSHIPS)
  # "X refines X" arises when a narrowed restatement is folded back into its
  # original claim: nothing to record, and nothing worth a note.
  if (identical(from, to)) return(cae)
  if (is.na(rel) || is.null(cae$claims[[from]]) || is.null(cae$claims[[to]])) {
    cae$notes <- c(cae$notes, paste0("Relation dropped (", from, " ", relation, " ", to, "): unknown id or relation."))
    return(cae)
  }
  key <- paste(from, rel, to)
  if (key %in% vapply(cae$relations, function(r) paste(r$source_claim_id, r$relationship, r$target_claim_id), ""))
    return(cae)
  cae$relations[[length(cae$relations) + 1]] <-
    list(source_claim_id = from, target_claim_id = to, relationship = rel, dependency_strength = strength)
  if (rel == "DEPENDS_ON")
    cae$claims[[from]]$dependency_claim_ids <- union(cae$claims[[from]]$dependency_claim_ids, to)
  cae
}

#' Link each claim to the knowledge-graph nodes that state it, by wording.
#' Deterministic; the graph itself is not modified.
link_claims_to_kg <- function(cae, kg, threshold = 0.35) {
  if (is.null(kg) || is.null(kg$nodes) || !nrow(kg$nodes)) return(cae)
  nodes <- kg$nodes[kg$nodes$type %in% c("Claim", "Assumption", "Evidence", "Counterargument", "Idea"), , drop = FALSE]
  if (!nrow(nodes)) return(cae)
  ntok <- lapply(nodes$label, .cae_tokens)
  for (id in names(cae$claims)) {
    ct <- .cae_tokens(cae$claims[[id]]$claim_text)
    sim <- vapply(ntok, function(t) .cae_jaccard(ct, t), numeric(1))
    cae$claims[[id]]$kg_node_ids <- nodes$id[sim >= threshold]
  }
  cae
}

# ---- extraction (one call per round) --------------------------------------------

#' The turns of one round, for the extraction prompt.
.cae_round_turns <- function(history, round, max_chars = 12000) {
  hs <- Filter(function(h) identical(as.integer(h$round %||% -1), as.integer(round)) && isTRUE(h$ok %||% TRUE), history)
  lapply(hs, function(h) list(agent = h$agent %||% "?", provider = h$provider %||% "",
                              model = h$model %||% "", text = substr(h$text %||% "", 1, max_chars)))
}

#' Compact one-line-per-claim listing of the registry, for the extractor.
.cae_registry_lines <- function(cae) {
  if (!length(cae$claims)) return("(none yet)")
  vapply(cae$claims, function(c) sprintf("%s [%s, %s] %s: %s", c$claim_id, c$claim_type, c$criticality,
                                         c$proposer_agent, c$current_text), "")
}

#' Resolve a reference from the extractor -- an existing CLM id or a key ("n3")
#' given to a new claim in the same reply -- to a registered claim id.
.cae_ref <- function(ref, keymap, cae) {
  r <- .cae_str(ref)
  if (!nzchar(r)) return(NA_character_)
  if (!is.null(cae$claims[[r]])) return(r)
  if (!is.null(keymap[[r]])) return(keymap[[r]])
  up <- toupper(r)                               # tolerate "clm-1" / "CLM-0001"
  if (grepl("^CLM-?[0-9]+$", up)) {
    id <- sprintf("CLM-%06d", as.integer(sub("^CLM-?", "", up)))
    if (!is.null(cae$claims[[id]])) return(id)
  }
  NA_character_
}

#' Seat names in a debate, used to resolve the extractor's agent field.
.cae_agent_name <- function(x, seats) {
  a <- .cae_str(x)
  if (!nzchar(a)) return("")
  if (grepl("^(topic|question|study|document|the study|the question)$", tolower(a))) return(CAE_TOPIC_AGENT)
  hit <- seats[tolower(seats) == tolower(a)]
  if (length(hit)) return(hit[1])
  # A seat name inside a longer label ("Policy Analyst (lead)"): whole words
  # only, and the LONGEST such seat -- otherwise "Analyst" would win over
  # "Policy Analyst" (review, 2026-12-13).
  esc <- function(s) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", s)
  hit <- seats[vapply(seats, function(s) grepl(paste0("(^|[^\\p{L}\\p{N}])", esc(tolower(s)), "($|[^\\p{L}\\p{N}])"),
                                                tolower(a), perl = TRUE), logical(1))]
  if (length(hit)) hit[which.max(nchar(hit))] else a
}

#' Fold one round's extraction into the store: new claims (with duplicate
#' checks), restatements, challenges, responses, evidence and relations. Every
#' item is validated; an item that refers to an unknown claim is dropped and
#' counted in cae$notes rather than stored half-linked (spec 36.1).
cae_ingest_round <- function(cae, parsed, round, seats, turn_models = list()) {
  keymap <- list(); dropped <- 0L
  # Narrowed wordings offered THIS round, by existing claim. The extractor
  # often also lists the narrowed claim as a new one in the same reply (live
  # run 3); it is the same claim, revised -- not a new one.
  narrowed <- list()
  for (rp in parsed$responses %||% list()) {
    tgt <- .cae_ref(rp$target, list(), cae); mt <- .cae_str(rp$modified_claim_text)
    if (!is.na(tgt) && nzchar(mt)) narrowed[[length(narrowed) + 1]] <- list(id = tgt, text = mt)
  }
  for (nc in parsed$new_claims %||% list()) {
    agent <- .cae_agent_name(nc$agent, seats)
    txt <- .cae_str(nc$text)
    if (!nzchar(txt) || !nzchar(agent)) { dropped <- dropped + 1L; next }
    tt <- paste(.cae_tokens(txt), collapse = " ")
    hit <- Filter(function(n) (nzchar(tt) && identical(paste(.cae_tokens(n$text), collapse = " "), tt)) ||
                    cae_same_claim_text(n$text, txt), narrowed)
    if (length(hit)) {
      cae <- add_claim_provenance(cae, hit[[1]]$id, agent, round)
      key <- .cae_str(nc$key); if (nzchar(key)) keymap[[key]] <- hit[[1]]$id
      next
    }
    cl <- new_claim(txt, agent, round, nc$type, nc$type_confidence, nc$criticality,
                    scope = nc$scope %||% list(), assumptions = nc$assumptions,
                    source_turn = list(round = as.integer(round), agent = agent),
                    compound_source = nc$part_of, agent_model = turn_models[[agent]] %||% "")
    cae <- register_claim(cae, cl)
    key <- .cae_str(nc$key)
    if (nzchar(key)) keymap[[key]] <- cae$last_id
  }
  # Claims split from one compound statement share a parent group. (A round
  # may add no new claims at all -- then there is nothing to group.)
  keys <- names(keymap) %||% character(0)
  groups <- if (length(keys) < 2) list() else split(keys, vapply(keys, function(k) {
    cs <- cae$claims[[keymap[[k]]]]$compound_source; if (nzchar(cs %||% "")) cs else k }, ""))
  for (g in groups) if (length(g) > 1) {
    ids <- unique(unlist(keymap[g]))
    for (id in ids) cae$claims[[id]]$parent_claim_ids <- setdiff(ids, id)
  }
  for (rs in parsed$restated %||% list()) {
    id <- .cae_ref(rs$id, keymap, cae)
    if (is.na(id)) { dropped <- dropped + 1L; next }
    cae <- add_claim_provenance(cae, id, .cae_agent_name(rs$agent, seats), round)
  }
  for (ch in parsed$challenges %||% list()) {
    target <- .cae_ref(ch$target, keymap, cae)
    txt <- .cae_str(ch$text)
    if (is.na(target) || !nzchar(txt)) { dropped <- dropped + 1L; next }
    cae <- add_challenge(cae, target, .cae_agent_name(ch$agent, seats), round, ch$type, txt,
                         counterexample = ch$counterexample, scope_objection = ch$scope_objection,
                         challenged_assumptions = ch$challenged_assumptions)
  }
  for (rp in parsed$responses %||% list()) {
    target <- .cae_ref(rp$target, keymap, cae)
    txt <- .cae_str(rp$text)
    if (is.na(target) || !nzchar(txt)) { dropped <- dropped + 1L; next }
    cae <- add_response(cae, target, .cae_agent_name(rp$agent, seats), round, rp$type, txt,
                        answers = .cae_agent_name(rp$answers, seats),
                        modified_claim_text = rp$modified_claim_text)
  }
  # An assigned challenger who honestly found no credible objection says so;
  # that is recorded (with the reason) rather than forced into a fake challenge.
  for (dc in parsed$declined %||% list()) {
    target <- .cae_ref(dc$target, keymap, cae)
    agent <- .cae_agent_name(dc$agent, seats)
    if (is.na(target) || !nzchar(agent)) { dropped <- dropped + 1L; next }
    cae$claims[[target]]$no_objection_found <- c(cae$claims[[target]]$no_objection_found %||% list(),
      list(list(agent = agent, round = as.integer(round), rationale = .cae_str(dc$rationale))))
  }
  for (ev in parsed$evidence %||% list()) {
    sup <- vapply(.cae_chr(ev$supports), .cae_ref, "", keymap = keymap, cae = cae)
    opp <- vapply(.cae_chr(ev$opposes), .cae_ref, "", keymap = keymap, cae = cae)
    sup <- unique(sup[!is.na(sup)]); opp <- unique(opp[!is.na(opp)])
    old <- .cae_str(ev$corrects); if (!nzchar(old) || is.null(cae$evidence[[old]])) old <- ""
    if (nzchar(old)) {   # a correction inherits the corrected citation's links
      sup <- union(sup, cae$evidence[[old]]$supporting_claim_ids); opp <- union(opp, cae$evidence[[old]]$opposing_claim_ids)
    }
    if (!nzchar(.cae_str(ev$title)) || (!length(sup) && !length(opp))) { dropped <- dropped + 1L; next }
    cae <- register_evidence(cae, list(source_title = ev$title, source_type = ev$type, doi = ev$doi,
                                       source_url = ev$url, publication_year = ev$year,
                                       extracted_finding = ev$finding, cited_by = .cae_agent_name(ev$agent, seats),
                                       round = round),
                             supports = sup, opposes = opp)
    new_id <- cae$last_id
    if (nzchar(old)) cae <- .cae_correct_citation(cae, old, new_id, ev$doi, round)
  }
  # A speaker withdrew a citation (e.g. after being told it could not be found):
  # it stops counting as evidence, and the record says so.
  for (wc in parsed$withdrawn_citations %||% list()) {
    eid <- .cae_str(wc$evidence)
    if (!nzchar(eid) || is.null(cae$evidence[[eid]])) { dropped <- dropped + 1L; next }
    cae <- .cae_unlink_evidence(cae, eid)
    cae$evidence[[eid]]$withdrawn <- TRUE; cae$evidence[[eid]]$withdrawn_round <- as.integer(round)
    cae$evidence[[eid]]$withdrawn_by <- .cae_agent_name(wc$agent, seats)
  }
  for (rl in parsed$relations %||% list()) {
    f <- .cae_ref(rl$from, keymap, cae); t <- .cae_ref(rl$to, keymap, cae)
    if (is.na(f) || is.na(t)) { dropped <- dropped + 1L; next }
    cae <- add_claim_relation(cae, f, t, rl$relation)
  }
  if (dropped) cae$notes <- c(cae$notes, sprintf("Round %d: %d extracted item(s) dropped -- they referred to no registered claim or were empty.", round, dropped))
  cae
}

# Remove an evidence record from its claims (it stays in the store, for the record).
.cae_unlink_evidence <- function(cae, eid) {
  e <- cae$evidence[[eid]]
  for (cid in c(e$supporting_claim_ids, e$opposing_claim_ids)) if (!is.null(cae$claims[[cid]])) {
    cae$claims[[cid]]$supporting_evidence_ids <- setdiff(cae$claims[[cid]]$supporting_evidence_ids, eid)
    cae$claims[[cid]]$opposing_evidence_ids <- setdiff(cae$claims[[cid]]$opposing_evidence_ids, eid)
  }
  cae$evidence[[eid]]$unlinked_from <- c(e$supporting_claim_ids, e$opposing_claim_ids)
  cae$evidence[[eid]]$supporting_claim_ids <- character(0); cae$evidence[[eid]]$opposing_claim_ids <- character(0)
  cae
}

# A speaker gave the exact reference for an earlier citation. If it is a new
# record, the old one is superseded; if it folded into the old one (same
# title), the old one is looked up again with the details now given.
.cae_correct_citation <- function(cae, old, new_id, doi, round) {
  if (identical(old, new_id)) {
    d <- .norm_doi(doi); if (.valid_doi(d)) cae$evidence[[old]]$doi <- d
    cae$evidence[[old]]$checked_at <- NULL; cae$evidence[[old]]$verification_status <- "NOT_VERIFIED"
    cae$evidence[[old]]$superseded_by <- old
    return(cae)
  }
  cae <- .cae_unlink_evidence(cae, old)
  cae$evidence[[old]]$superseded_by <- new_id
  cae$evidence[[old]]$superseded_round <- as.integer(round)
  cae
}

#' Record a challenge (spec section 8) against a registered claim.
add_challenge <- function(cae, target, agent, round, type, text, counterexample = "",
                          scope_objection = "", challenged_assumptions = character(0),
                          source = "debate") {
  if (is.null(cae$claims[[target]])) stop("add_challenge: unknown claim ", target)
  rec <- list(target_claim_id = target, challenger_agent = .cae_str(agent), round_created = as.integer(round),
              # No stated type is UNSPECIFIED -- never LOGICAL, which is the type
              # that can trigger an automatic contradiction (review, 2026-12-13).
              challenge_type = .cae_vocab(type, CHALLENGE_TYPES, "UNSPECIFIED"), challenge_text = .cae_str(text),
              challenged_assumptions = .cae_chr(challenged_assumptions), opposing_evidence_ids = character(0),
              logical_objections = character(0), counterexample = .cae_str(counterexample),
              scope_objection = .cae_str(scope_objection), quality_grade = NULL, grade_rationale = NULL,
              # Independent of EVERYONE who asserted it, not just its first proponent.
              independent = !(.cae_str(agent) %in% cae_owners(cae$claims[[target]])),
              source = source, claimant_response_required = TRUE, response_id = NULL,
              status = "OPEN", created_at = Sys.time())
  cae <- .cae_add(cae, "challenges", "CHL", rec, "challenge_id")
  id <- cae$last_id
  cae$claims[[target]]$challenge_ids <- c(cae$claims[[target]]$challenge_ids, id)
  cae$last_id <- id
  cae
}

#' Record a response (spec section 9). It is linked to the latest open challenge
#' on that claim -- from the named challenger if the extractor named one. Only a
#' response from the claim's proposer (or someone who asserted it too) counts as
#' the CLAIMANT's response; others are kept but flagged.
add_response <- function(cae, target, agent, round, type, text, answers = "", modified_claim_text = "") {
  cl <- cae$claims[[target]]
  if (is.null(cl)) stop("add_response: unknown claim ", target)
  open <- Filter(function(ch) identical(ch$target_claim_id, target) && is.null(ch$response_id) &&
                   (ch$round_created %||% 0L) <= round, cae$challenges)
  if (nzchar(answers %||% "")) {
    named <- Filter(function(ch) identical(ch$challenger_agent, answers), open)
    if (length(named)) open <- named
  }
  chl <- if (length(open)) names(open)[length(open)] else NA_character_
  owners <- c(cl$proposer_agent, vapply(cl$also_asserted_by, function(p) p$agent, ""))
  rec <- list(challenge_id = chl, target_claim_id = target, responding_agent = .cae_str(agent),
              by_claimant = .cae_str(agent) %in% owners,
              response_type = .cae_vocab(type, RESPONSE_TYPES, "DEFEND"), response_text = .cae_str(text),
              accepted_objections = character(0), rejected_objections = character(0),
              modified_claim_text = .cae_str(modified_claim_text), supporting_evidence_ids = character(0),
              remaining_disagreements = character(0), adequate = NULL, adequacy_rationale = NULL,
              round_created = as.integer(round), created_at = Sys.time())
  cae <- .cae_add(cae, "responses", "RSP", rec, "response_id")
  id <- cae$last_id
  cae$claims[[target]]$response_ids <- c(cae$claims[[target]]$response_ids, id)
  if (!is.na(chl) && rec$by_claimant) {
    cae$challenges[[chl]]$response_id <- id
    cae$challenges[[chl]]$status <- "ANSWERED"
  }
  cae$last_id <- id
  cae
}

#' The debate's seats (names) and their roles, for resolving the extractor's
#' agent field and labelling turns.
cae_seats <- function(agents, history = list()) {
  nm <- unique(c(vapply(agents %||% list(), function(a) a$name %||% "", ""),
                 vapply(history %||% list(), function(h) h$agent %||% "", "")))
  nm <- nm[nzchar(nm)]
  roles <- setNames(vapply(agents %||% list(), function(a) a$role %||% "", ""),
                    vapply(agents %||% list(), function(a) a$name %||% "", ""))
  list(names = nm, roles = roles)
}

#' Extract ONE round: one structured call. Shared by the after-the-fact path
#' (extract_debate_claims) and the live debate loop (cae_after_round), so the
#' two cannot drift apart. Assignments due this round are shown to the
#' extractor so the resulting challenge or answer lands on the right ids.
cae_extract_round <- function(cae, cfg, history, round, seats, topic, problem_details = "",
                              provider_id, api_key, model = NULL, fallbacks = list(), language = "") {
  turns <- .cae_round_turns(history, round)
  if (!length(turns)) return(cae)
  max_new <- if (identical(cae$level, "thorough")) 12L else if (identical(cae$level, "light")) 5L else 8L
  msgs <- build_claim_extraction_messages(topic, problem_details, round, turns, seats$roles,
                                          .cae_registry_lines(cae), cae$level, max_new, language,
                                          assignments = cae_task_lines(cae, round))
  res <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS, temperature = 0.1,
                  use_cache = FALSE, fallbacks = fallbacks, model = model)
  cae$usage[[length(cae$usage) + 1]] <- list(call_type = "claim extraction", round = round,
                                             provider = res$provider %||% provider_id, model = res$model,
                                             usage = res$usage, cached = isTRUE(res$cached))
  fail <- function(cae, why) {
    attr(cae, "failed_rounds") <- c(attr(cae, "failed_rounds") %||% integer(0), as.integer(round))
    cae$notes <- c(cae$notes, sprintf("Round %d: %s; its claims are missing from the register.", round, why))
    cae
  }
  if (!isTRUE(res$ok) || is.null(res$parsed))
    return(fail(cae, paste0("claim extraction failed (", substr(res$error %||% "no parseable JSON", 1, 200), ")")))
  models <- setNames(lapply(turns, function(t) t$model), vapply(turns, function(t) t$agent, ""))
  # One round's malformed reply must not abort the whole adjudication.
  ing <- tryCatch(cae_ingest_round(cae, res$parsed, round, seats$names, models), error = function(e) e)
  if (inherits(ing, "error"))
    return(fail(cae, paste0("the extraction could not be recorded (", conditionMessage(ing), ")")))
  attr(ing, "failed_rounds") <- attr(cae, "failed_rounds")
  ing
}

#' Extract claims, challenges, responses and evidence from a whole debate --
#' ONE structured call per round. Each round sees the registry built so far, so
#' a restated claim keeps its id and a later objection lands on the right claim.
#' @return the cae store; cae$usage gains one record per call; rounds whose
#'   call failed are listed in cae$notes and in attr(cae, "failed_rounds").
extract_debate_claims <- function(cae, cfg, history, agents, topic, problem_details = "",
                                  provider_id, api_key, model = NULL, fallbacks = list(),
                                  language = "", progress = NULL) {
  rounds <- sort(unique(vapply(history, function(h) as.integer(h$round %||% NA), integer(1))))
  rounds <- rounds[!is.na(rounds)]
  seats <- cae_seats(agents, history)
  attr(cae, "failed_rounds") <- integer(0)
  for (r in rounds) {
    if (is.function(progress)) progress(sprintf("Reading round %d of %d for claims...", r, max(rounds)))
    cae <- cae_extract_round(cae, cfg, history, r, seats, topic, problem_details, provider_id, api_key,
                             model, fallbacks, language)
  }
  cae
}

#' The claim register as a data frame, for tables and CSV export.
claims_table <- function(cae) {
  if (!cae_present(cae) || !length(cae$claims)) {
    return(data.frame(id = character(), claim = character(), type = character(), criticality = character(),
                      proposer = character(), round = integer(), status = character(), challenges = integer(),
                      responses = integer(), evidence = integer(), gates = character(), overridden = logical(),
                      narrowed = logical(), sources_found = integer(), sources_checked = logical(), stringsAsFactors = FALSE))
  }
  do.call(rbind, lapply(cae$claims, function(c) {
    adj <- if (!is.null(c$adjudication_id)) cae$adjudications[[c$adjudication_id]] else NULL
    g <- adj$gates
    data.frame(id = c$claim_id, claim = c$current_text, type = c$claim_type, criticality = c$criticality,
               proposer = c$proposer_agent, round = c$round_created, status = c$resolution_status,
               challenges = length(c$challenge_ids), responses = length(c$response_ids),
               evidence = length(c$supporting_evidence_ids) + length(c$opposing_evidence_ids),
               gates = if (is.null(g)) "" else sprintf("%d/%d", sum(unlist(g$gates)), length(g$gates)),
               overridden = isTRUE(c$overridden), narrowed = !identical(c$current_text, c$claim_text),
               sources_found = sum(vapply(c(c$supporting_evidence_ids, c$opposing_evidence_ids), function(i)
                 identical(cae$evidence[[i]]$verification_status, "FOUND"), logical(1))),
               sources_checked = isTRUE(cae$sources_checked), stringsAsFactors = FALSE)
  }))
}
