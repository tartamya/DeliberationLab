# Claim Adjudication Engine, step 1 (adjudicate a saved debate).
# No network: llm_json is replaced by scripted replies, so every outcome below
# is decided by the deterministic rules, which is exactly what is under test.

# ---- a small scripted debate ------------------------------------------------------
turn <- function(r, agent, prov, text) list(round = r, agent = agent, provider = prov, text = text, ok = TRUE)
MINI <- list(
  topic = "Does insulin secretion stay constant regardless of meal size?",
  agents = list(list(name = "Proposer", role = "Proponent", provider = "claude"),
                list(name = "Challenger", role = "Skeptic", provider = "grok"),
                list(name = "Steelman", role = "Steelman", provider = "openai")),
  history = list(turn(1, "Proposer", "claude", "Insulin rises with meal size in healthy adults (Smith 2019)."),
                 turn(1, "Challenger", "grok", "A null correlation is not equivalence."),
                 turn(1, "Steelman", "openai", "Incretin saturation can flatten the response in diabetes."),
                 turn(2, "Proposer", "claude", "The graded-meal trial stands."),
                 turn(2, "Challenger", "grok", "Small samples; and insulin does not rise with meal size in healthy adults."),
                 turn(2, "Steelman", "openai", "I narrow it: advanced diabetes only.")),
  kg = list(nodes = data.frame(id = c("r1_claim1", "r2_claim1"), label = c("Insulin rises with meal size in healthy adults", "Assays differ"),
                               type = c("Claim", "Claim"), round = 1:2, stringsAsFactors = FALSE),
            edges = data.frame(from = character(), to = character(), relation = character(), round = integer())))

EXTRACT <- list(
  `1` = list(
    new_claims = list(
      list(key = "n1", agent = "TOPIC", text = "A non-significant linear correlation shows insulin secretion is constant",
           type = "STATISTICAL", type_confidence = 0.9, criticality = "CRITICAL",
           scope = list(population = "study cohort", context = "", conditions = list())),
      list(key = "n2", agent = "Proposer", text = "Insulin secretion rises with meal size in healthy adults",
           type = "EMPIRICAL", type_confidence = 0.95, criticality = "CRITICAL",
           scope = list(population = "healthy adults", context = "graded meals", conditions = list())),
      list(key = "n3", agent = "Steelman", text = "Incretin saturation can flatten the insulin response in diabetes",
           type = "MECHANISTIC", type_confidence = 0.4, criticality = "MATERIAL",
           scope = list(population = "people with diabetes", context = "", conditions = list())),
      list(key = "n4", agent = "Challenger", text = "Insulin assays differ between laboratories",
           type = "EMPIRICAL", type_confidence = 0.8, criticality = "ANCILLARY", scope = list())),
    challenges = list(list(target = "n1", agent = "Challenger", type = "LOGICAL",
                           text = "Absence of significance is not evidence of equivalence")),
    evidence = list(list(agent = "Proposer", title = "Smith 2019 graded-meal trial", type = "RCT", doi = "10.1000/xyz123",
                         url = "", finding = "Insulin rose with meal size", supports = list("n2"), opposes = list("n1")),
                    list(agent = "Proposer", title = "An uncited hunch", type = "", supports = list(), opposes = list())),
    relations = list(list(from = "n3", to = "n2", relation = "QUALIFIES"),
                     list(from = "n3", to = "CLM-000099", relation = "SUPPORTS"))),
  `2` = list(
    new_claims = list(
      list(key = "m1", agent = "Steelman", text = "Insulin secretion rises with meal size in healthy adults.",
           type = "EMPIRICAL", type_confidence = 0.9, criticality = "CRITICAL",
           scope = list(population = "healthy adults")),
      list(key = "m2", agent = "Challenger", text = "Insulin secretion does not rise with meal size in healthy adults",
           type = "EMPIRICAL", type_confidence = 0.9, criticality = "MATERIAL",
           scope = list(population = "healthy adults"))),
    challenges = list(list(target = "CLM-000002", agent = "Challenger", type = "METHODOLOGICAL", text = "Samples were small"),
                      list(target = "CLM-000003", agent = "Challenger", type = "SCOPE", text = "Saturation is shown only in late disease")),
    responses = list(list(target = "CLM-000002", agent = "Proposer", answers = "Challenger", type = "DEFEND",
                          text = "The effect replicated in three cohorts"),
                     list(target = "CLM-000003", agent = "Steelman", type = "PARTIAL_CONCESSION",
                          text = "Agreed, narrowing", modified_claim_text = "Incretin saturation may flatten the response in advanced diabetes")),
    evidence = list(list(agent = "Proposer", title = "Smith 2019 graded meal trial", type = "RCT", doi = "https://doi.org/10.1000/XYZ123",
                         finding = "replicated", supports = list("CLM-000002"), opposes = list()))))

JUDGE <- list(
  `CLM-000001` = list(claim_id = "CLM-000001", scope_defined = TRUE,
                      challenges = list(list(id = "CHL-000001", grade = 4, rationale = "inference invalid")),
                      supporting_strength = "NONE", opposing_strength = "STRONG", decisive_opposing_evidence = TRUE,
                      falsification = list(list(type = "STATISTICAL", statement = "Equivalence test with a stated margin",
                                                status = "SATISFIED", evidence_ids = list())),
                      proposed_status = "CONTRADICTED", confidence = 0.9, reasons = list("nonsignificance misread")),
  `CLM-000002` = list(claim_id = "CLM-000002", scope_defined = TRUE,
                      challenges = list(list(id = "CHL-000002", grade = 2, rationale = "fair but answered")),
                      responses = list(list(id = "RSP-000001", adequate = TRUE, rationale = "replication cited")),
                      supporting_strength = "STRONG", opposing_strength = "WEAK",
                      falsification = list(list(type = "EMPIRICAL", statement = "No rise in insulin AUC across graded meals",
                                                status = "NOT_TESTED")),
                      proposed_status = "SUPPORTED", confidence = 0.8),
  `CLM-000003` = list(claim_id = "CLM-000003", scope_defined = TRUE,
                      challenges = list(list(id = "CHL-000003", grade = 3, rationale = "scope")),
                      responses = list(list(id = "RSP-000002", adequate = TRUE, rationale = "conceded and narrowed")),
                      supporting_strength = "WEAK", opposing_strength = "NONE", proposed_status = "UNRESOLVED"),
  `CLM-000005` = list(claim_id = "CLM-000005", scope_defined = TRUE,
                      no_credible_counterargument = list(found_none = FALSE, objection = "Contradicted by graded-meal data",
                                                         type = "EVIDENCE_BASED", grade = 2),
                      supporting_strength = "NONE", opposing_strength = "MODERATE", proposed_status = "SUPPORTED"))

with_scripted_llm <- function(extract = EXTRACT, judge = JUDGE, fail_rounds = integer(0), fail_judge = FALSE,
                              env = parent.frame(), where = globalenv()) {
  calls <- new.env(); calls$n <- list(extract = 0L, judge = 0L); calls$providers <- character(0)
  orig <- get("llm_json", envir = where)
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) {
    calls$providers <- c(calls$providers, provider_id)
    sys <- messages[[1]]$content; user <- messages[[2]]$content
    if (grepl("CLAIM REGISTRAR", sys)) {
      calls$n$extract <- calls$n$extract + 1L
      r <- sub(".*<<<ROUND ([0-9]+).*", "\\1", user)
      if (as.integer(r) %in% fail_rounds) return(list(ok = FALSE, error = "timeout", parsed = NULL, provider = provider_id))
      return(list(ok = TRUE, parsed = extract[[r]] %||% list(), provider = provider_id, model = "m", usage = list()))
    }
    calls$n$judge <- calls$n$judge + 1L
    if (fail_judge) return(list(ok = FALSE, error = "judge down", parsed = NULL, provider = provider_id))
    ids <- regmatches(user, gregexpr("=== (CLM-[0-9]+)", user))[[1]]
    ids <- sub("=== ", "", ids)
    list(ok = TRUE, parsed = list(claims = unname(judge[intersect(ids, names(judge))])), provider = provider_id,
         model = "m", usage = list())
  }, envir = where)
  withr::defer(assign("llm_json", orig, envir = where), envir = env)
  calls
}

run_mini <- function(...) {
  calls <- with_scripted_llm(..., env = parent.frame())
  cae <- adjudicate_debate(MINI, CFG, "deepseek", "k")
  attr(cae, "calls") <- calls
  cae
}

# ---- status machine ----------------------------------------------------------------
test_that("every permitted transition validates and forbidden ones are refused", {
  for (from in names(CLAIM_TRANSITIONS)) for (to in CLAIM_TRANSITIONS[[from]])
    expect_true(validate_claim_transition(from, to))
  expect_error(validate_claim_transition("PROPOSED", "SUPPORTED"), "Invalid claim status transition")
  expect_error(validate_claim_transition("CHALLENGE_REQUIRED", "SUPPORTED"), "Invalid")
  for (to in CLAIM_STATUSES) expect_error(validate_claim_transition("SUPERSEDED", to))
  expect_error(validate_claim_transition("NONSENSE", "SUPPORTED"), "Invalid claim status")
  expect_setequal(names(CLAIM_TRANSITIONS), CLAIM_STATUSES)
})

test_that("status history is append-only and keeps every previous status", {
  cae <- register_claim(cae_new(), new_claim("X causes Y", "Proposer", 1, "CAUSAL", 0.9, "CRITICAL"))
  id <- cae$last_id
  cae <- update_claim_status(cae, id, "CHALLENGE_REQUIRED", "mandatory", "MANDATORY_CHALLENGE", 1)
  cae <- update_claim_status(cae, id, "UNDER_REVIEW", "challenged", "CHALLENGE_RECORDED", 2)
  h <- unname(cae$status_history)
  expect_equal(vapply(h, `[[`, "", "new_status"), c("PROPOSED", "CHALLENGE_REQUIRED", "UNDER_REVIEW"))
  expect_equal(vapply(h, function(x) x$previous_status %||% NA_character_, ""), c(NA, "PROPOSED", "CHALLENGE_REQUIRED"))
  expect_equal(names(cae$status_history), sprintf("HIS-%06d", 1:3))
  expect_error(update_claim_status(cae, id, "PROPOSED", "back", "X", 2), "Invalid claim status transition")
  expect_error(update_claim_status(cae, id, "SUPPORTED", "", "X", 2), "reason")
  expect_length(cae$status_history, 3)                              # the failed attempts wrote nothing
})

# ---- registry ----------------------------------------------------------------------
test_that("ids are persistent, sequential and never reused; provenance is kept on restatement", {
  cae <- cae_new()
  cae <- register_claim(cae, new_claim("Insulin rises with meal size", "Proposer", 1, "EMPIRICAL", 0.9, "CRITICAL"))
  cae <- register_claim(cae, new_claim("Incretins amplify secretion", "Steelman", 1, "MECHANISTIC", 0.9, "MATERIAL"))
  expect_equal(names(cae$claims), c("CLM-000001", "CLM-000002"))
  cae <- register_claim(cae, new_claim("Insulin rises with meal size.", "Challenger", 3, "EMPIRICAL", 0.9, "CRITICAL"))
  expect_true(attr(cae, "duplicate")); expect_equal(cae$last_id, "CLM-000001")
  expect_length(cae$claims, 2)
  expect_equal(cae$claims[["CLM-000001"]]$also_asserted_by[[1]], list(agent = "Challenger", round = 3L))
  expect_equal(cae$claims[["CLM-000001"]]$proposer_agent, "Proposer")    # original provenance untouched
  expect_error(register_claim(cae, new_claim("", "P", 1)), "empty")
  expect_error(register_claim(cae, new_claim("x", "", 1)), "proposer")
})

test_that("a claim and its negation, or a different population, are never merged", {
  a <- "Insulin secretion rises with meal size in healthy adults"
  expect_true(cae_same_claim_text(a, "Insulin secretion rises with meal size in healthy adults."))
  expect_false(cae_same_claim_text(a, "Insulin secretion does not rise with meal size in healthy adults"))
  expect_false(cae_same_claim_text(a, "Insulin secretion never rises with meal size in healthy adults"))
  cae <- register_claim(cae_new(), new_claim(a, "P", 1, scope = list(population = "healthy adults")))
  dup <- find_duplicate_claims(new_claim(a, "Q", 2, scope = list(population = "type 2 diabetic patients")), cae$claims)
  expect_length(dup, 0)
})

test_that("uncertain types are UNCLASSIFIED and unknown vocabulary is never forced", {
  expect_equal(new_claim("x", "P", 1, "CAUSAL", 0.4)$claim_type, "UNCLASSIFIED")
  expect_equal(new_claim("x", "P", 1, "causal", 0.9)$claim_type, "CAUSAL")
  expect_equal(new_claim("x", "P", 1, "vibes", 0.9)$claim_type, "UNCLASSIFIED")
})

test_that("update_claim never overwrites the original wording and records a revision", {
  cae <- register_claim(cae_new(), new_claim("X always causes Y", "P", 1))
  cae <- update_claim(cae, "CLM-000001", list(claim_text = "X causes Y in adults"), "narrowed", 2)
  cl <- cae$claims[["CLM-000001"]]
  expect_equal(cl$claim_text, "X always causes Y"); expect_equal(cl$current_text, "X causes Y in adults")
  expect_equal(cae$revisions[[1]]$old$current_text, "X always causes Y")
  expect_error(update_claim(cae, "CLM-000001", list(claim_text = "z"), ""), "reason")
  expect_error(update_claim(cae, "CLM-000001", list(resolution_status = "SUPPORTED"), "r"), "update_claim_status")
})

# ---- evidence ----------------------------------------------------------------------
test_that("evidence starts NOT_VERIFIED, is de-duplicated by DOI, and keeps type apart from quality", {
  cae <- register_claim(cae_new(), new_claim("Insulin rises with meal size", "P", 1))
  cae <- register_evidence(cae, list(source_title = "Trial A", source_type = "rct", doi = "10.1000/abc"), supports = "CLM-000001")
  cae <- register_evidence(cae, list(source_title = "Trial A (reprint)", doi = "https://doi.org/10.1000/ABC"), opposes = character(0))
  expect_length(cae$evidence, 1)
  e <- cae$evidence[[1]]
  expect_equal(e$verification_status, "NOT_VERIFIED"); expect_false(e$source_verified)
  expect_equal(e$source_type, "RCT"); expect_equal(e$evidence_level, "E2"); expect_null(e$overall_grade)
  cae <- register_evidence(cae, list(source_title = "Made-up", doi = "not a doi", source_url = "www nowhere"))
  expect_null(cae$evidence[["EVD-000002"]]$doi); expect_null(cae$evidence[["EVD-000002"]]$source_url)
  expect_equal(validate_evidence_source(cae, "EVD-000001")$evidence[[1]]$verification_status, "NOT_VERIFIED")
  v <- validate_evidence_source(cae, "EVD-000001", function(e) list(status = "VERIFIED", method = "test"))
  expect_true(v$evidence[[1]]$source_verified)
  v2 <- validate_evidence_source(cae, "EVD-000001", function(e) stop("offline"))
  expect_equal(v2$evidence[[1]]$verification_status, "NOT_VERIFIED")    # a failed check is not a pass
})

# ---- decision rules ------------------------------------------------------------------
gate_all <- function(pass = TRUE, failed = character(0)) list(all_passed = pass, gates = list(challenge_completed = TRUE), failed_gates = failed)
ch <- function(id, grade, type = "LOGICAL") list(challenge_id = id, quality_grade = grade, challenge_type = type,
                                                 challenge_text = "obj", independent = TRUE)
rs <- function(cid, type = "DEFEND", adequate = TRUE, mod = "") list(challenge_id = cid, response_type = type,
                                                                     by_claimant = TRUE, adequate = adequate, modified_claim_text = mod)
cl0 <- new_claim("X", "Proposer", 1, "EMPIRICAL", 0.9, "CRITICAL")

test_that("a claim cannot be SUPPORTED while any gate fails, however strong the evidence", {
  a <- list(supporting_strength = "STRONG", opposing_strength = "NONE")
  out <- determine_resolution_status(cl0, gate_all(FALSE, "claimant_response_recorded"), a, list(ch("C1", 2)), list(), list())
  expect_equal(out$status, "UNRESOLVED"); expect_match(out$reasons[1], "claimant response recorded")
  expect_equal(determine_resolution_status(cl0, gate_all(), a, list(ch("C1", 2)), list(rs("C1")), list())$status, "SUPPORTED")
})

test_that("a contradicted claim needs no defence; a decisive logical objection left standing contradicts", {
  cl <- cl0; cl$opposing_evidence_ids <- "EVD-000001"
  a <- list(decisive_opposing_evidence = TRUE, opposing_strength = "STRONG")
  expect_equal(determine_resolution_status(cl, gate_all(FALSE, "claimant_response_recorded"), a, list(), list(), list())$status, "CONTRADICTED")
  # ...but not on the judge's word alone: no opposing evidence on record -> not contradicted that way
  expect_false(identical(determine_resolution_status(cl0, gate_all(), a, list(ch("C1", 2)), list(rs("C1")), list())$status, "CONTRADICTED"))
  out <- determine_resolution_status(cl0, gate_all(FALSE), list(), list(ch("C9", 4, "STATISTICAL")), list(), list())
  expect_equal(out$status, "CONTRADICTED"); expect_equal(out$rule, "decisive_logic")
  out2 <- determine_resolution_status(cl0, gate_all(), list(supporting_strength = "STRONG"), list(ch("C9", 4, "STATISTICAL")), list(rs("C9")), list())
  expect_false(identical(out2$status, "CONTRADICTED"))      # answered adequately -> stands
})

test_that("withdrawal, revision, open objections and insufficient evidence each get their own status", {
  a <- list(supporting_strength = "STRONG")
  expect_equal(determine_resolution_status(cl0, gate_all(), a, list(ch("C1", 2)), list(rs("C1", "WITHDRAW")), list())$status, "WITHDRAWN")
  out <- determine_resolution_status(cl0, gate_all(), a, list(ch("C1", 3)), list(rs("C1", "REVISE", TRUE, "X in adults")), list())
  expect_equal(out$status, "SUPPORTED"); expect_true(out$revised); expect_equal(out$modified_text, "X in adults")
  expect_equal(determine_resolution_status(cl0, gate_all(), a, list(ch("C1", 3)), list(rs("C1", adequate = FALSE)), list())$status, "CONTESTED")
  expect_equal(determine_resolution_status(cl0, gate_all(), list(supporting_strength = "WEAK"), list(ch("C1", 2)), list(rs("C1")), list())$status, "UNRESOLVED")
  g <- gate_all(); g$gates$challenge_completed <- FALSE
  expect_equal(determine_resolution_status(cl0, g, a, list(), list(), list())$status, "CHALLENGE_REQUIRED")
})

test_that("the judge may make a verdict more cautious, never less", {
  sup <- list(status = "SUPPORTED", reasons = "r", rule = "survived")
  expect_equal(.apply_judge_caution(sup, "UNRESOLVED")$status, "UNRESOLVED")
  expect_equal(.apply_judge_caution(sup, "CONTRADICTED")$status, "CONTESTED")
  unr <- list(status = "UNRESOLVED", reasons = "r", rule = "gates")
  expect_equal(.apply_judge_caution(unr, "SUPPORTED")$status, "UNRESOLVED")
})

test_that("hard gates: topic claims cannot pass the claimant-response gate; critical evidential claims need falsification", {
  cl <- cl0; cl$proposer_agent <- CAE_TOPIC_AGENT; cl$supporting_evidence_ids <- "E1"
  g <- evaluate_hard_gates(cl, list(ch("C1", 3)), list(), list(scope_defined = TRUE, opposing_strength = "NONE"), list())
  expect_false(g$gates$claimant_response_recorded); expect_false(g$gates$falsification_defined)
  expect_false(g$all_passed)
  norm <- new_claim("Cities should ban cars", "P", 1, "NORMATIVE", 0.9, "CRITICAL")
  g2 <- evaluate_hard_gates(norm, list(), list(), list(scope_defined = TRUE, no_credible_counterargument = TRUE,
                                                       opposing_strength = "NONE"), list())
  expect_true(g2$gates$evidence_traceable); expect_true(g2$gates$falsification_defined); expect_true(g2$all_passed)
})

# ---- end to end on the scripted debate ----------------------------------------------
test_that("a saved debate is adjudicated with one call per round plus judge batches", {
  cae <- run_mini()
  calls <- attr(cae, "calls")
  expect_true(cae$ok)
  expect_equal(calls$n$extract, 2L); expect_equal(calls$n$judge, 1L)       # 4 in-scope claims, one batch
  expect_true(all(calls$providers == "deepseek"))
  expect_length(cae$claims, 5)                                               # m1 was a restatement of CLM-000002
  expect_equal(cae$claims[["CLM-000002"]]$also_asserted_by[[1]]$agent, "Steelman")
  expect_length(cae$evidence, 1)                                             # the same trial cited twice
  expect_setequal(cae$evidence[[1]]$supporting_claim_ids, "CLM-000002")
  expect_equal(cae$evidence[[1]]$opposing_claim_ids, "CLM-000001")
  expect_length(cae$usage, 3)
  expect_true(any(grepl("dropped", cae$notes)))                              # the unlinked hunch and the bad relation
  expect_length(cae$relations, 1)
})

test_that("statuses on the scripted debate follow the rules", {
  cae <- run_mini()
  st <- vapply(cae$claims, `[[`, "", "resolution_status")
  expect_equal(unname(st[["CLM-000001"]]), "CONTRADICTED")   # topic claim: no defence possible, still adjudicable
  expect_equal(unname(st[["CLM-000002"]]), "SUPPORTED")
  expect_equal(unname(st[["CLM-000003"]]), "UNRESOLVED")     # narrowed, then judged: weak support
  path3 <- vapply(Filter(function(h) h$claim_id == "CLM-000003", cae$status_history), `[[`, "", "new_status")
  expect_true("MODIFIED" %in% path3)                         # the narrowing stays in the record
  expect_equal(unname(st[["CLM-000004"]]), "PROPOSED")       # ancillary: out of scope at Standard, never judged
  expect_equal(unname(st[["CLM-000005"]]), "UNRESOLVED")     # judge's own objection, never answered: not SUPPORTED
  m <- cae$claims[["CLM-000003"]]
  expect_equal(m$claim_text, "Incretin saturation can flatten the insulin response in diabetes")
  expect_equal(m$current_text, "Incretin saturation may flatten the response in advanced diabetes")
  expect_equal(m$claim_type, "UNCLASSIFIED")                                 # extractor was unsure
  adj <- cae$adjudications[[cae$claims[["CLM-000005"]]$adjudication_id]]
  expect_match(paste(adj$reasons, collapse = " "), "proposed SUPPORTED; the rules decide UNRESOLVED")
  expect_equal(cae$challenges[[tail(cae$claims[["CLM-000005"]]$challenge_ids, 1)]]$source, "adjudicator")
})

test_that("every status change on the scripted debate is a valid, reasoned history record", {
  cae <- run_mini()
  for (h in cae$status_history) {
    expect_true(nzchar(h$reason))
    if (!is.na(h$previous_status) && !isTRUE(h$override)) expect_true(validate_claim_transition(h$previous_status, h$new_status))
  }
  path <- vapply(Filter(function(h) h$claim_id == "CLM-000002", cae$status_history), `[[`, "", "new_status")
  expect_equal(unname(path), c("PROPOSED", "CHALLENGE_REQUIRED", "UNDER_REVIEW", "SUPPORTED"))
  for (id in names(cae$claims)) {
    c <- cae$claims[[id]]
    if (c$resolution_status %in% CAE_FINAL_STATUSES) {
      a <- cae$adjudications[[c$adjudication_id]]
      expect_true(length(a$reasons) > 0 && nzchar(a$reasons[1]))          # no status without reasons
    }
  }
})

test_that("a SATISFIED falsification without linked evidence is recorded as INCONCLUSIVE", {
  cae <- run_mini()
  f <- cae$falsification[[cae$claims[["CLM-000001"]]$falsification_ids[1]]]
  expect_equal(f$evaluation_status, "INCONCLUSIVE"); expect_match(f$note, "without linking evidence")
})

test_that("records cross-reference only things that exist", {
  cae <- run_mini()
  for (ch in cae$challenges) expect_false(is.null(cae$claims[[ch$target_claim_id]]))
  for (r in cae$responses) {
    expect_false(is.null(cae$claims[[r$target_claim_id]]))
    if (!is.na(r$challenge_id)) expect_false(is.null(cae$challenges[[r$challenge_id]]))
  }
  for (a in cae$adjudications) expect_false(is.null(cae$claims[[a$claim_id]]))
  for (c in cae$claims) for (e in c(c$supporting_evidence_ids, c$opposing_evidence_ids)) expect_false(is.null(cae$evidence[[e]]))
  expect_equal(cae$claims[["CLM-000002"]]$kg_node_ids, "r1_claim1")       # linked to the graph by wording
})

test_that("failures leave claims unjudged, never guessed", {
  cae <- run_mini(fail_rounds = 2L)
  expect_true(cae$ok)
  expect_true(any(grepl("Round 2: claim extraction failed", cae$notes)))
  expect_equal(attr(cae, "failed_rounds"), 2L)
  cae2 <- run_mini(fail_judge = TRUE)
  st <- vapply(cae_in_scope(cae2), `[[`, "", "resolution_status")
  expect_true(all(st %in% CAE_PROCEDURAL_STATUSES))
  expect_true(any(grepl("left not adjudicated", cae2$notes)))
  expect_equal(attr(cae2, "calls")$n$judge, 1L)               # a failed call is not re-split into pairs (it already used every fallback)
  expect_true(is.na(cae_metrics(cae2)$adjudication_coverage) || cae_metrics(cae2)$adjudication_coverage == 0)
  none <- adjudicate_debate(list(topic = "t", history = list()), CFG, "deepseek", "k")
  expect_false(none$ok); expect_match(none$error, "no transcript")
})

test_that("a judge that sat on the panel is flagged as not independent", {
  calls <- with_scripted_llm()
  cae <- adjudicate_debate(MINI, CFG, "claude", "k")
  expect_true(any(grepl("also sat on the panel", cae$notes)))
  expect_setequal(cae$judge$panel, c("claude", "grok", "openai"))
})

test_that("human override needs a reason, records the operator, and is marked as an override", {
  cae <- run_mini()
  expect_error(cae_override(cae, "CLM-000002", "CONTESTED", ""), "reason")
  expect_error(cae_override(cae, "CLM-000002", "UNDER_REVIEW", "x"), "final status")
  o <- cae_override(cae, "CLM-000002", "CONTESTED", "New trial contradicts it", operator = "rajeev")
  h <- o$status_history[[length(o$status_history)]]
  expect_equal(h$previous_status, "SUPPORTED"); expect_equal(h$new_status, "CONTESTED")
  expect_true(h$override); expect_equal(h$operator, "rajeev"); expect_equal(h$triggering_event, "HUMAN_OVERRIDE")
  expect_true(o$claims[["CLM-000002"]]$overridden)
  expect_match(o$adjudications[[o$claims[["CLM-000002"]]$adjudication_id]]$adjudicator, "Human override: rajeev")
  expect_true(claims_table(o)$overridden[claims_table(o)$id == "CLM-000002"])
})

test_that("metrics and the claims table describe the run", {
  cae <- run_mini()
  m <- cae$metrics
  expect_equal(m$claims_registered, 5L); expect_equal(m$claims_in_scope, 4L); expect_equal(m$critical, 2L)
  expect_equal(m$adjudication_coverage, 100)
  expect_equal(m$counterargument_coverage, 100)
  expect_equal(as.integer(m$by_status[["SUPPORTED"]]), 1L)
  expect_true(is.na(m$premature_consensus_rate))                             # needs the synthesis (step 4)
  tb <- claims_table(cae)
  expect_equal(nrow(tb), 5); expect_true(all(c("id", "status", "gates") %in% names(tb)))
  expect_equal(nrow(claims_table(NULL)), 0)
})

test_that("sessions saved before CAE existed are recognised as not adjudicated", {
  expect_false(cae_present(NULL)); expect_false(cae_present(list(topic = "x")))
  expect_true(cae_present(cae_new()))
})

test_that("the estimate counts one call per round plus judge batches", {
  e <- cae_estimate(MINI$history, CFG, "deepseek", level = "standard")
  expect_equal(e$model, "deepseek-chat")
  expect_equal(e$calls, 2 + ceiling(2 * 7 / CAE_DEFAULT_POLICY$judge_batch_size))
  expect_true(e$high >= e$low)
})

# ---- falsification outcome safeguards (first real run, 2026-12-13) ------------------
test_that("plain-language falsification results map to the spec's statuses", {
  cl <- new_claim("Larger meals raise insulin AUC", "Proposer", 1, "EMPIRICAL", 0.9, "CRITICAL")
  cl$supporting_evidence_ids <- "EVD-000001"; cl$opposing_evidence_ids <- "EVD-000002"
  f <- function(result, ev) list(statement = "No rise in AUC across graded meals", result = result, evidence_ids = ev)
  n <- .normalise_judgement(list(falsification = list(f("CLAIM_SURVIVED", list("EVD-000001")))), cl, NULL)
  expect_equal(n$falsification[[1]]$evaluation_status, "TESTED_NOT_SATISFIED")
  n <- .normalise_judgement(list(falsification = list(f("CLAIM_FAILED", list("EVD-000002"))),
                                 proposed_status = "CONTRADICTED"), cl, NULL)       # a self-consistent judge
  expect_equal(n$falsification[[1]]$evaluation_status, "SATISFIED")
})

test_that("a 'falsified' result citing only the claim's SUPPORTING evidence is not a refutation", {
  cl <- new_claim("Larger meals raise insulin AUC", "Proposer", 1, "EMPIRICAL", 0.9, "CRITICAL")
  cl$supporting_evidence_ids <- "EVD-000001"
  for (j in list(list(result = "CLAIM_FAILED"), list(status = "SATISFIED"))) {
    n <- .normalise_judgement(list(falsification = list(c(list(statement = "s", evidence_ids = list("EVD-000001")), j))), cl, NULL)
    expect_equal(n$falsification[[1]]$evaluation_status, "INCONCLUSIVE")
    expect_match(n$falsification[[1]]$note, "no evidence that opposes")
  }
  out <- determine_resolution_status(cl, gate_all(), list(supporting_strength = "MODERATE"), list(ch("C1", 2)), list(rs("C1")),
                                     list(list(evaluation_status = "INCONCLUSIVE", evaluation_evidence_ids = "EVD-000001")))
  expect_equal(out$status, "SUPPORTED")
})

test_that("a round with no new claims (only challenges or nothing) is handled", {
  ex <- EXTRACT
  ex[["2"]]$new_claims <- list()                               # round 2 adds no claims
  cae <- run_mini(extract = ex)
  expect_true(cae$ok); expect_length(cae$claims, 4)
  expect_false(any(grepl("could not be recorded", cae$notes)))
  ex[["2"]] <- list()                                          # round 2 extracts nothing at all
  expect_true(run_mini(extract = ex)$ok)
  ex[["2"]] <- list(new_claims = "garbage")                    # malformed: recorded as a failed round, not a crash
  bad <- run_mini(extract = ex)
  expect_true(bad$ok); expect_equal(attr(bad, "failed_rounds"), 2L)
})

test_that("claims a judge reply leaves out are retried once, in pairs", {
  partial <- JUDGE; partial[["CLM-000003"]] <- NULL; partial[["CLM-000005"]] <- NULL
  first <- TRUE
  calls <- with_scripted_llm(judge = JUDGE)
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    if (grepl("ADJUDICATOR", messages[[1]]$content) && first) {
      first <<- FALSE
      return(list(ok = TRUE, parsed = list(claims = unname(partial)), provider = provider_id, model = "m", usage = list()))
    }
    orig(cfg, provider_id, messages, ...)
  }, envir = globalenv())
  cae <- adjudicate_debate(MINI, CFG, "deepseek", "k")
  expect_equal(unname(cae$claims[["CLM-000003"]]$resolution_status), "UNRESOLVED")  # judged on the retry
  expect_equal(unname(cae$claims[["CLM-000005"]]$resolution_status), "UNRESOLVED")
  expect_false(any(grepl("left not adjudicated", cae$notes)))
})

# ---- the Claims page in the running app (testServer; no network) ---------------------
cae_inputs <- function(session) session$setInputs(
  active_providers = c("deepseek", "mistral"), meta_provider = "deepseek", topic = MINI$topic, problem_details = "",
  language = "", cae_level = "standard", cae_provider = "deepseek", cae_model = "deepseek-chat", cae_filter = "all")

test_that("the Claims page adjudicates the current debate, shows it, and records an override", {
  e <- load_app_env()
  calls <- with_scripted_llm(where = e)
  shiny::testServer(e$server, {
    cae_inputs(session)
    rv$history <- MINI$history; rv$agents <- MINI$agents; rv$kg <- MINI$kg
    session$flushReact()
    expect_match(paste(as.character(output$cae_estimate$html)), "AI calls on deepseek-chat")
    session$setInputs(cae_run = 1)
    expect_true(cae_present(rv$cae)); expect_true(rv$cae$ok)
    expect_equal(calls$n$extract, 2L)
    expect_true(any(vapply(rv$usage_log, function(u) identical(u$call_type, "claim adjudication"), logical(1))))
    summ <- paste(as.character(output$cae_summary$html))
    expect_match(summ, "Supported"); expect_match(summ, "Adjudication coverage 100%")
    expect_no_error(output$cae_table)                                   # rows go to the browser separately (server-side DT)
    expect_equal(cae_view()$id[1], "CLM-000001")
    session$setInputs(cae_table_rows_selected = 2)                     # CLM-000002
    det <- paste(as.character(output$cae_detail$html))
    expect_match(det, "CLM-000002"); expect_match(det, "Status history"); expect_match(det, "Smith 2019")
    session$setInputs(cae_filter = "CONTRADICTED")
    expect_equal(cae_view()$id, "CLM-000001")
    session$setInputs(cae_filter = "all", cae_table_rows_selected = 2)
    session$setInputs(cae_override_btn = 1, cae_ovr_status = "CONTESTED", cae_ovr_reason = "", cae_ovr_operator = "rajeev")
    session$setInputs(cae_ovr_ok = 1)
    expect_match(paste(as.character(output$cae_ovr_error$html)), "Give a reason")
    expect_equal(rv$cae$claims[["CLM-000002"]]$resolution_status, "SUPPORTED")     # nothing changed
    session$setInputs(cae_ovr_reason = "Newer trial disagrees", cae_ovr_ok = 2)
    expect_equal(rv$cae$claims[["CLM-000002"]]$resolution_status, "CONTESTED")
    expect_true(rv$cae$claims[["CLM-000002"]]$overridden)
    expect_true(cae_view()$overridden[cae_view()$id == "CLM-000002"])
    expect_match(paste(as.character(output$cae_detail$html)), "override by rajeev")
  })
})

test_that("the judge picker leaves out panel providers", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    cae_inputs(session)
    rv$history <- MINI$history; rv$agents <- MINI$agents
    session$flushReact()
    expect_setequal(cae_panel(), c("claude", "grok", "openai"))
  })
})

test_that("an adjudication is saved with the debate, and older sessions load as not adjudicated", {
  e <- load_app_env()
  nm <- "ZZTestCAE"
  paths <- file.path(e$sessions_dir(), paste0(nm, c(".rds", ".meta.json")))
  withr::defer(unlink(paths))
  calls <- with_scripted_llm(where = e)
  shiny::testServer(e$server, {
    cae_inputs(session)
    rv$history <- MINI$history; rv$agents <- MINI$agents
    session$setInputs(cae_run = 1)
    do_save_session(nm)
  })
  st <- e$load_session(paste0(nm, ".rds"))
  expect_true(cae_present(st$cae)); expect_equal(length(st$cae$claims), 5)
  st$cae <- NULL; saveRDS(st, paths[1])                                 # as if saved before CAE existed
  shiny::testServer(e$server, {
    cae_inputs(session)
    rv$cae <- cae_new()
    session$setInputs(sessions_table_rows_selected = which(sessions_meta()$name == nm))
    do_load_session()
    expect_null(rv$cae)
    expect_length(rv$history, length(MINI$history))
  })
})

# ==== step 2: adjudication during the debate ============================================
SEATS <- cae_seats(MINI$agents)
after <- function(cae, r, next_round = r + 1L, extract = EXTRACT, env = parent.frame()) {
  force(cae)    # an inner after(...) must run BEFORE this round's script is installed
  with_scripted_llm(extract = extract, env = env)
  cae_after_round(cae, CFG, MINI$history, r, MINI$agents, MINI$topic, "", "deepseek", "k", next_round = next_round)
}
live0 <- function() cae_live_new(MINI$topic, "standard", "deepseek", "deepseek-chat", c("claude", "grok", "openai"))

test_that("after round 1, unchallenged in-scope claims get an independent challenger; nobody challenges their own claim", {
  cae <- after(live0(), 1L)
  tk <- unname(cae$tasks)
  expect_equal(vapply(tk, `[[`, "", "task_type"), c("COUNTERARGUMENT", "COUNTERARGUMENT"))
  expect_equal(vapply(tk, `[[`, "", "claim_id"), c("CLM-000002", "CLM-000003"))   # critical first; CLM-1 already challenged
  for (t in tk) expect_false(t$assigned_agent %in% cae_owners(cae$claims[[t$claim_id]]))
  expect_true(all(vapply(tk, function(t) identical(t$round_assigned, 2L) && identical(t$status, "OPEN"), logical(1))))
  expect_equal(tk[[2]]$assigned_agent, "Challenger")                                # unclassified -> a skeptic seat
  expect_false(any(vapply(tk, function(t) identical(t$claim_id, "CLM-000004"), logical(1))))   # ancillary: out of scope
})

test_that("no seat gets more than the cap; the work spreads to the next eligible seat", {
  cae <- with_scripted_llm(env = environment())
  cae <- cae_extract_round(live0(), CFG, MINI$history, 1L, SEATS, MINI$topic, "", "deepseek", "k")
  cae <- assign_mandatory_challenges(cae)
  one <- cae_plan_assignments(cae, SEATS, 2L, cap = 1L)
  who <- vapply(unname(one$tasks), `[[`, "", "assigned_agent")
  expect_equal(anyDuplicated(who), 0L)
  expect_equal(who[2], "Proposer")                                                  # Challenger full; Proposer does not own CLM-3
})

test_that("a turn is told its assignments, and is not told anyone else's", {
  cae <- after(live0(), 1L)
  b <- cae_turn_block(cae, "Challenger", 2L)
  expect_match(b, "CLAIM AUDIT ASSIGNMENTS"); expect_match(b, "Challenge CLM-000002")
  expect_match(b, "Insulin secretion rises with meal size in healthy adults")
  expect_match(b, "No credible objection to CLM-000002"); expect_match(b, "Do not invent disagreement")
  expect_equal(cae_turn_block(cae, "Proposer", 2L), "")
  expect_equal(cae_turn_block(cae, "Challenger", 3L), "")                           # round 3 has nothing yet
  expect_equal(cae_task_labels(cae, "Challenger", 2L), c("challenge CLM-000002", "challenge CLM-000003"))
  expect_equal(cae_turn_block(NULL, "Challenger", 2L), "")
})

test_that("the extractor is shown the round's assignments and can record a declined challenge", {
  cae <- after(live0(), 1L)
  m <- build_claim_extraction_messages("t", "", 2, list(list(agent = "Challenger", text = "x")), list(), "(none)",
                                       assignments = cae_task_lines(cae, 2L))
  expect_match(m[[2]]$content, "ASSIGNMENTS THIS ROUND")
  expect_match(m[[2]]$content, "Challenger was asked to challenge CLM-000002")
  expect_match(m[[1]]$content, '"declined"')
})

test_that("assignments are settled: done, missed and re-issued once, then left on record", {
  cae <- after(live0(), 1L)
  cae2 <- after(cae, 2L)                                                             # Challenger challenges CLM-2 and CLM-3 in round 2
  st <- vapply(cae2$tasks[c("TSK-000001", "TSK-000002")], `[[`, "", "status")
  expect_equal(unname(st), c("FULFILLED", "FULFILLED"))
  expect_match(cae2$tasks[["TSK-000001"]]$outcome, "^challenged: CHL-")
  # Round 2 answered both objections, so no defence is due; the new negation
  # claim (CLM-5, the Challenger's) needs a challenger who is not its author.
  new <- Filter(function(t) identical(t$round_assigned, 3L), cae2$tasks)
  expect_true(all(vapply(new, function(t) t$task_type == "COUNTERARGUMENT" && t$assigned_agent != "Challenger", logical(1))))
  # A round in which nobody did the assignments: missed, re-issued to another seat, then not again.
  quiet <- list(`1` = EXTRACT[["1"]], `2` = list(), `3` = list())
  c1 <- after(live0(), 1L, extract = quiet)
  c2 <- after(c1, 2L, extract = quiet)
  expect_equal(unname(vapply(c2$tasks[1:2], `[[`, "", "status")), c("MISSED", "MISSED"))
  again <- Filter(function(t) identical(t$round_assigned, 3L), c2$tasks)
  expect_length(again, 2); expect_true(all(vapply(again, `[[`, 0L, "attempt") == 2L))
  expect_false(identical(again[[1]]$assigned_agent, c2$tasks[["TSK-000001"]]$assigned_agent))
  c3 <- after(c2, 3L, next_round = 4L, extract = quiet)
  expect_length(Filter(function(t) identical(t$round_assigned, 4L), c3$tasks), 0)  # two attempts were enough
})

test_that("an honest 'no credible objection' fulfils the assignment and is shown to the judge", {
  decl <- EXTRACT
  decl[["2"]] <- list(declined = list(list(target = "CLM-000002", agent = "Challenger",
                                           rationale = "the graded-meal data are direct and replicated")))
  cae <- after(after(live0(), 1L), 2L, extract = decl)
  t1 <- cae$tasks[["TSK-000001"]]
  expect_equal(t1$status, "FULFILLED"); expect_equal(t1$outcome, "found no credible objection")
  expect_equal(cae$claims[["CLM-000002"]]$no_objection_found[[1]]$agent, "Challenger")
  expect_length(Filter(function(t) identical(t$claim_id, "CLM-000002") && identical(t$round_assigned, 3L), cae$tasks), 0)
  d <- .claim_dossier(cae, "CLM-000002")
  expect_match(d, "found NO credible objection: the graded-meal data")
  expect_match(d, "Assignment TSK-000001: challenge to Challenger in round 2 -- found no credible objection")
})

test_that("concessions are carried into the conceding agent's later turns", {
  cae <- after(after(live0(), 1L), 2L)
  b <- cae_turn_block(cae, "Steelman", 3L)
  expect_match(b, "Your recorded concessions"); expect_match(b, "You narrowed CLM-000003 to")
  expect_match(b, "advanced diabetes")
})

test_that("the final pass expires unused assignments, judges, and reports what was left undone", {
  cae <- after(after(live0(), 1L), 2L)
  expect_true(any(vapply(cae$tasks, function(t) identical(t$status, "OPEN"), logical(1))))
  with_scripted_llm()
  fin <- cae_final_pass(cae, CFG, "deepseek", "k", topic = MINI$topic)
  expect_true(fin$ok); expect_false(is.null(fin$completed_at))
  expect_false(any(vapply(fin$tasks, function(t) identical(t$status, "OPEN"), logical(1))))
  expect_true(any(vapply(fin$tasks, function(t) identical(t$status, "EXPIRED"), logical(1))))
  expect_equal(unname(fin$claims[["CLM-000002"]]$resolution_status), "SUPPORTED")
  expect_true(any(grepl("ran out of rounds", fin$notes)))
  expect_equal(sum(fin$metrics$tasks), length(fin$tasks))
})

test_that("a claim-engine failure during a round never stops the debate", {
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(...) stop("network down"), envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  cae <- expect_no_error(cae_after_round(live0(), CFG, MINI$history, 1L, MINI$agents, MINI$topic, "", "deepseek", "k",
                                         next_round = 2L))
  expect_true(any(grepl("claim engine error|extraction failed", cae$notes)))
})

# ---- the real debate loop, with the claim engine on (testServer, scripted turns) ------
test_that("a debate run with claim adjudication assigns work into turns and is judged at the end", {
  e <- load_app_env()
  calls <- with_scripted_llm(where = e)
  seen <- new.env(); seen$phase <- list()
  stub <- function(name, f) { old <- get(name, envir = e); assign(name, f, envir = e)
                              withr::defer(assign(name, old, envir = e), envir = parent.frame(2)) }
  stub("run_turn", function(cfg, agent, phase_instruction, topic, history, kg, mode_name, objective_fragment,
                            dimensions_txt, round_number, ...) {
    seen$phase[[paste(round_number, agent$name)]] <- phase_instruction
    txt <- Filter(function(h) h$round == round_number && h$agent == agent$name, MINI$history)[[1]]$text
    list(round = as.integer(round_number), agent = agent$name, provider = agent$provider, agent_id = agent$id,
         text = txt, ok = TRUE, error = NULL, confidence = NA, usage = list(), model = "m", dropped = NULL, cached = FALSE)
  })
  stub("moderator_call", function(...) list(ok = TRUE, error = NULL, data = list(nodes = list(), edges = list()),
                                           provider = "deepseek", model = "m", usage = list(), cached = FALSE))
  stub("ollama_unload_all", function(...) character(0))
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("claude", "grok", "openai", "deepseek", "mistral"), meta_provider = "deepseek",
      topic = MINI$topic, problem_details = "", critical_rules = "", apply_rules_debate = FALSE, apply_rules_consensus = FALSE,
      debate_title = "", mode = "Panel Discussion", moderator = "Neutral", objective = cfg_names(CFG$objectives)[1],
      n_rounds = 2, max_tokens = 2560, temperature = 0.7, reasoning_effort_idx = 3, language = "", auto_stop = FALSE,
      use_cache = FALSE, coordinator = "", narrative_type = "", narrative_type_custom = "", panel_design = "free",
      cae_live_level = "standard", cae_live_provider = "deepseek", cae_live_model = "deepseek-chat")
    rv$agents <- lapply(MINI$agents, function(a) new_agent(CFG, name = a$name, role = a$role, expertise = "e", provider = a$provider))
    session$flushReact()
    delib_ready(rv); session$setInputs(run_discussion = 1)
    for (i in 1:50) { later::run_now(0.05); session$flushReact(); if (!isTRUE(rv$running)) break }
    expect_false(isTRUE(rv$running))
    expect_length(rv$history, 6)
    cae <- rv$cae
    expect_true(cae_present(cae)); expect_true(isTRUE(cae$live)); expect_false(is.null(cae$completed_at))
    expect_equal(calls$n$extract, 2L); expect_gte(calls$n$judge, 1L)
    expect_false("deepseek" %in% cae$judge$panel)
    expect_match(seen$phase[["2 Challenger"]], "CLAIM AUDIT ASSIGNMENTS")              # round-2 turn carried its assignment
    expect_no_match(seen$phase[["1 Challenger"]], "CLAIM AUDIT")                       # nothing assigned before round 1
    ch2 <- Filter(function(h) h$round == 2 && h$agent == "Challenger", rv$history)[[1]]
    expect_equal(ch2$cae_tasks, c("challenge CLM-000002", "challenge CLM-000003"))
    expect_true(all(c("claim extraction", "claim adjudication") %in% vapply(rv$usage_log, `[[`, "", "call_type")))
    expect_match(paste(as.character(output$cae_live_strip$html)), "Claim audit")
    expect_equal(unname(cae$claims[["CLM-000002"]]$resolution_status), "SUPPORTED")
  })
})

test_that("with adjudication Off the debate loop never calls the claim engine", {
  e <- load_app_env()
  calls <- with_scripted_llm(where = e)
  stub <- function(name, f) { old <- get(name, envir = e); assign(name, f, envir = e)
                              withr::defer(assign(name, old, envir = e), envir = parent.frame(2)) }
  stub("run_turn", function(cfg, agent, phase_instruction, topic, history, kg, mode_name, objective_fragment,
                            dimensions_txt, round_number, ...)
    list(round = as.integer(round_number), agent = agent$name, provider = agent$provider, agent_id = agent$id,
         text = "x", ok = TRUE, confidence = NA, usage = list(), model = "m", cached = FALSE))
  stub("moderator_call", function(...) list(ok = TRUE, data = list(nodes = list(), edges = list()), provider = "deepseek", usage = list()))
  stub("ollama_unload_all", function(...) character(0))
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("claude", "grok", "openai", "deepseek"), meta_provider = "deepseek",
      topic = "t", problem_details = "", critical_rules = "", apply_rules_debate = FALSE, mode = "Panel Discussion",
      moderator = "Neutral", objective = cfg_names(CFG$objectives)[1], n_rounds = 2, max_tokens = 2560, temperature = 0.7,
      reasoning_effort_idx = 3, language = "", auto_stop = FALSE, use_cache = FALSE, narrative_type = "",
      narrative_type_custom = "", panel_design = "free", cae_live_level = "off")
    rv$agents <- lapply(MINI$agents, function(a) new_agent(CFG, name = a$name, role = a$role, expertise = "e", provider = a$provider))
    session$flushReact(); delib_ready(rv); session$setInputs(run_discussion = 1)
    for (i in 1:50) { later::run_now(0.05); session$flushReact(); if (!isTRUE(rv$running)) break }
    expect_length(rv$history, 6); expect_null(rv$cae)
    expect_equal(calls$n$extract + calls$n$judge, 0L)
  })
})

test_that("duplicates: identical sentences merge across paraphrased populations, and narrowed wordings count", {
  vital <- "VITAL found no reduction in fractures with vitamin D3 2000 IU/day over 5 years"
  cae <- register_claim(cae_new(), new_claim(vital, "Proponent", 1, scope = list(population = "community-dwelling adults")))
  cae <- register_claim(cae, new_claim(vital, "Proponent", 2, scope = list(population = "largely non-deficient community-dwelling adults over 65")))
  expect_true(attr(cae, "duplicate")); expect_length(cae$claims, 1)
  expect_true(.cae_same_population("community-dwelling adults", "largely non-deficient community-dwelling adults over 65"))
  expect_false(.cae_same_population("healthy adults", "type 2 diabetic patients"))
  # A later restatement of the NARROWED wording is the same claim.
  cae <- add_challenge(cae, "CLM-000001", "Skeptic", 2, "SCOPE", "only replete adults")
  cae <- add_response(cae, "CLM-000001", "Proponent", 2, "REVISE", "narrowing", answers = "Skeptic",
                      modified_claim_text = "VITAL found no fracture reduction in largely vitamin D replete adults")
  cae <- register_claim(cae, new_claim("VITAL found no fracture reduction in largely vitamin D replete adults", "Auditor", 3))
  expect_true(attr(cae, "duplicate")); expect_length(cae$claims, 1)
})

test_that("one assigned answer covers every open objection to a claim, and is linked to each", {
  cae <- live0()
  cae <- register_claim(cae, new_claim("X lowers Y", "Proposer", 1, "CAUSAL", 0.9, "CRITICAL"))
  cae <- assign_mandatory_challenges(cae)
  cae <- add_challenge(cae, "CLM-000001", "Challenger", 1, "CAUSAL", "confounded")
  cae <- add_challenge(cae, "CLM-000001", "Steelman", 1, "SCOPE", "only in adults")
  cae <- cae_plan_assignments(cae, SEATS, 2L)
  d <- Filter(function(t) t$task_type == "DEFENCE", cae$tasks)
  expect_length(d, 1); expect_equal(d[[1]]$challenge_ids, c("CHL-000001", "CHL-000002"))
  expect_match(cae_turn_block(cae, "Proposer", 2L), "CHL-000001 from Challenger.*CHL-000002 from Steelman")
  cae <- add_response(cae, "CLM-000001", "Proposer", 2L, "DEFEND", "Randomised, and adults are the population")
  cae <- cae_settle_tasks(cae, 2L)
  expect_equal(cae$tasks[[names(d)]]$status, "FULFILLED")
  expect_false(is.null(cae$challenges[["CHL-000001"]]$response_id)); expect_false(is.null(cae$challenges[["CHL-000002"]]$response_id))
  g <- evaluate_hard_gates(cae$claims[["CLM-000001"]], unname(cae$challenges), unname(cae$responses),
                           list(scope_defined = TRUE, opposing_strength = "NONE"), list())
  expect_true(g$gates$claimant_response_recorded)
})

test_that("answers have their own cap, so a proponent's answers do not crowd out (or get crowded out by) challenges", {
  cae <- live0()
  for (i in 1:5) cae <- register_claim(cae, new_claim(paste("Claim number", i, "about distinct things", letters[i]), "Proposer", 1, "CAUSAL", 0.9, "CRITICAL"))
  cae <- assign_mandatory_challenges(cae)
  for (i in 1:5) cae <- add_challenge(cae, sprintf("CLM-%06d", i), "Challenger", 1, "CAUSAL", paste("objection", i))
  cae <- cae_plan_assignments(cae, SEATS, 2L)
  d <- Filter(function(t) t$task_type == "DEFENCE", cae$tasks)
  expect_length(d, CAE_DEFENCE_CAP)
  expect_true(any(grepl("deferred", cae$notes)))
})

test_that("a seat with answers to give still gets at most CAE_TASK_CAP challenges (live run 2 regression)", {
  cae <- live0()
  for (i in 1:3) cae <- register_claim(cae, new_claim(paste("Proposer claim", letters[i], "on topic", i), "Proposer", 1, "CAUSAL", 0.9, "CRITICAL"))
  for (i in 1:6) cae <- register_claim(cae, new_claim(paste("Steelman claim", letters[i + 5], "about item", i), "Steelman", 1, "EMPIRICAL", 0.9, "MATERIAL"))
  cae <- assign_mandatory_challenges(cae)
  for (i in 1:3) cae <- add_challenge(cae, sprintf("CLM-%06d", i), "Challenger", 1, "CAUSAL", paste("objection", i))
  cae <- cae_plan_assignments(cae, SEATS, 2L)
  per <- function(type) table(vapply(Filter(function(t) t$task_type == type, cae$tasks), `[[`, "", "assigned_agent"))
  expect_true(all(per("COUNTERARGUMENT") <= CAE_TASK_CAP))
  expect_true(all(per("DEFENCE") <= CAE_DEFENCE_CAP))
  expect_lte(length(cae_task_labels(cae, "Proposer", 2L)), CAE_TASK_CAP + CAE_DEFENCE_CAP)
})

test_that("a failed falsification test refutes a claim only when the judge itself proposes CONTRADICTED (live runs 3-4)", {
  cl <- new_claim("VITAL found no reduction in total fractures", "Proponent", 1, "EMPIRICAL", 0.9, "CRITICAL")
  cl$opposing_evidence_ids <- "EVD-000002"
  f <- list(list(statement = "significant increase in hip fractures", result = "CLAIM_FAILED", evidence_ids = list("EVD-000002")))
  n <- .normalise_judgement(list(falsification = f, proposed_status = "SUPPORTED", opposing_strength = "WEAK"), cl, NULL)
  expect_equal(n$falsification[[1]]$evaluation_status, "INCONCLUSIVE"); expect_match(n$falsification[[1]]$note, "inconsistency")
  n2 <- .normalise_judgement(list(falsification = f, proposed_status = "CONTRADICTED", opposing_strength = "WEAK"), cl, NULL)
  expect_equal(n2$falsification[[1]]$evaluation_status, "SATISFIED")
  # Live run 4: proposed MODIFIED with moderate opposing evidence -- still not a refutation.
  n3 <- .normalise_judgement(list(falsification = f, proposed_status = "MODIFIED", opposing_strength = "MODERATE"), cl, NULL)
  expect_equal(n3$falsification[[1]]$evaluation_status, "INCONCLUSIVE")
})

test_that("a narrowed claim listed again as new in the same reply is kept as the original claim (live run 3)", {
  cae <- register_claim(live0(), new_claim("Only calcium plus D in institutions showed a fracture signal", "Proposer", 1))
  parsed <- list(new_claims = list(list(key = "n1", agent = "Proposer", text = "Only calcium plus D in institutionalised deficient elders showed a signal",
                                        type = "EMPIRICAL", type_confidence = 0.9, criticality = "MATERIAL")),
                 challenges = list(list(target = "CLM-000001", agent = "Challenger", type = "SCOPE", text = "too broad")),
                 responses = list(list(target = "CLM-000001", agent = "Proposer", type = "REVISE", text = "narrowing",
                                       modified_claim_text = "Only calcium plus D in institutionalised deficient elders showed a signal")))
  cae <- cae_ingest_round(cae, parsed, 2L, SEATS$names)
  expect_length(cae$claims, 1)
  expect_equal(cae$claims[["CLM-000001"]]$also_asserted_by[[1]]$round, 2L)
})

test_that("a debate stopped before the final pass can be judged from the Claims page", {
  e <- load_app_env()
  calls <- with_scripted_llm(where = e)
  with_scripted_llm()      # the test's own direct call below resolves to the global copy -- never the network
  shiny::testServer(e$server, {
    cae_inputs(session)
    rv$history <- MINI$history; rv$agents <- MINI$agents
    rv$cae <- cae_after_round(live0(), CFG, MINI$history, 1L, MINI$agents, MINI$topic, "", "deepseek", "k", next_round = 2L)
    session$flushReact()
    expect_match(paste(as.character(output$cae_estimate$html)), "Run the judge")
    expect_match(paste(as.character(output$cae_estimate$html)), "replaces the record made during the run")
    session$setInputs(cae_finish_btn = 1)
    expect_false(is.null(rv$cae$completed_at))
    expect_true(all(vapply(rv$cae$tasks, function(t) t$status != "OPEN", logical(1))))
    expect_no_match(paste(as.character(output$cae_estimate$html)), "Run the judge")
  })
})

test_that("planning with nothing in scope yet does nothing, and does not fail", {
  expect_no_error(cae_plan_assignments(live0(), SEATS, 2L))
  with_scripted_llm(fail_rounds = 1L)
  cae <- cae_after_round(live0(), CFG, MINI$history, 1L, MINI$agents, MINI$topic, "", "deepseek", "k", next_round = 2L)
  expect_false(any(grepl("claim engine error", cae$notes)))
  expect_true(any(grepl("extraction failed", cae$notes)))
})


# ==== review fixes (2026-12-13) ===========================================================
test_that("a seat missing from the roster never crashes extraction or planning", {
  expect_equal(cae_role_of(c(Proposer = "Proponent"), "Ghost"), "")
  expect_equal(cae_role_of(setNames(character(0), character(0)), "Proposer"), "")
  expect_equal(cae_role_of(c(Proposer = "Proponent"), "Proposer"), "Proponent")
  m <- build_claim_extraction_messages("t", "", 1, list(list(agent = "Renamed", text = "x")), c(Proposer = "Proponent"), "(none)")
  expect_match(m[[2]]$content, "--- Renamed:")
  calls <- with_scripted_llm()
  cae <- adjudicate_debate(list(topic = MINI$topic, history = MINI$history, agents = list()), CFG, "deepseek", "k")
  expect_true(cae$ok)                                                     # no roster at all: still adjudicates
  seats <- list(names = c("Proposer", "Challenger", "Ghost"), roles = c(Proposer = "Proponent"))
  live <- assign_mandatory_challenges(cae_ingest_round(live0(), EXTRACT[["1"]], 1L, seats$names))
  expect_no_error(cae_plan_assignments(live, seats, 2L))
})

test_that("claims in Devanagari are told apart, and restatements still merge", {
  a <- "\u0907\u0928\u094d\u0938\u0941\u0932\u093f\u0928 \u0938\u094d\u0930\u093e\u0935 \u0938\u094d\u0925\u093f\u0930 \u0905\u0938\u0924\u094b"
  b <- "\u0935\u094d\u0939\u093f\u091f\u0945\u092e\u093f\u0928 \u0921\u0940 \u092b\u094d\u0930\u0945\u0915\u094d\u091a\u0930 \u0915\u092e\u0940 \u0915\u0930\u0924\u0947"
  expect_gt(length(.cae_tokens(a)), 2)
  cae <- register_claim(cae_new(), new_claim(a, "Proposer", 1))
  cae <- register_claim(cae, new_claim(b, "Challenger", 1))
  expect_length(cae$claims, 2)                                             # used to collapse into one
  cae <- register_claim(cae, new_claim(paste0(a, "."), "Steelman", 2))
  expect_true(attr(cae, "duplicate")); expect_length(cae$claims, 2)
  neg <- paste(a, "\u0928\u093e\u0939\u0940")                              # "... not" in Marathi
  expect_false(cae_same_claim_text(a, neg))
  expect_length(find_duplicate_claims(new_claim("...", "P", 1), cae$claims), 0)   # no words: never identical
})

test_that("an untyped objection is UNSPECIFIED and cannot trigger an automatic contradiction", {
  cae <- register_claim(cae_new(), new_claim("X causes Y", "Proposer", 1, "CAUSAL", 0.9, "CRITICAL"))
  cae <- add_challenge(cae, "CLM-000001", "Challenger", 1, NULL, "doubtful")
  expect_equal(cae$challenges[[1]]$challenge_type, "UNSPECIFIED")
  untyped <- ch("C1", 4); untyped$challenge_type <- "UNSPECIFIED"
  out <- determine_resolution_status(cl0, gate_all(FALSE), list(), list(untyped), list(), list())
  expect_false(identical(out$status, "CONTRADICTED")); expect_equal(out$status, "CONTESTED")
})

test_that("a narrowed claim gets its own verdict, and a later strong objection still counts", {
  late <- list(ch("C1", 3), ch("C2", 4, "EVIDENCE_BASED"))
  out <- determine_resolution_status(cl0, gate_all(), list(supporting_strength = "STRONG"), late,
                                     list(rs("C1", "REVISE", TRUE, "X in adults only")), list())
  expect_equal(out$status, "CONTESTED"); expect_true(out$revised)
  expect_match(out$reasons[1], "verdict below is on the narrowed claim")
  cae <- run_mini()
  c3 <- cae$claims[["CLM-000003"]]
  expect_equal(c3$current_text, "Incretin saturation may flatten the response in advanced diabetes")
  expect_equal(c3$claim_text, "Incretin saturation can flatten the insulin response in diabetes")
  h <- vapply(Filter(function(x) x$claim_id == "CLM-000003", cae$status_history), `[[`, "", "new_status")
  expect_equal(unname(tail(h, 3)), c("MODIFIED", "UNDER_REVIEW", "UNRESOLVED"))
  expect_true(claims_table(cae)$narrowed[claims_table(cae)$id == "CLM-000003"])
})

test_that("seat names resolve to the longest whole-word match", {
  seats <- c("Analyst", "Policy Analyst", "A")
  expect_equal(.cae_agent_name("Policy Analyst (lead)", seats), "Policy Analyst")
  expect_equal(.cae_agent_name("the Analyst", seats), "Analyst")
  expect_equal(.cae_agent_name("Banana", seats), "Banana")                # "A" inside a word is not a match
  expect_equal(.cae_agent_name("policy analyst", seats), "Policy Analyst")
})

test_that("a co-asserter's objection is not an independent challenge", {
  cae <- register_claim(cae_new(), new_claim("X lowers Y", "Proposer", 1, "CAUSAL", 0.9, "CRITICAL"))
  cae <- add_claim_provenance(cae, "CLM-000001", "Steelman", 1)
  cae <- add_challenge(cae, "CLM-000001", "Steelman", 2, "SCOPE", "a quibble")
  expect_false(cae$challenges[[1]]$independent)
  cae <- add_challenge(cae, "CLM-000001", "Challenger", 2, "SCOPE", "a real objection")
  expect_true(cae$challenges[[2]]$independent)
})

test_that("the Claims page survives an unexpected error, and loading a debate restores its judge", {
  e <- load_app_env()
  orig <- get("adjudicate_debate", envir = e)
  assign("adjudicate_debate", function(...) stop("boom"), envir = e)
  withr::defer(assign("adjudicate_debate", orig, envir = e))
  shiny::testServer(e$server, {
    cae_inputs(session)
    rv$history <- MINI$history; rv$agents <- MINI$agents
    expect_no_error(session$setInputs(cae_run = 1))
    expect_null(rv$cae)
    expect_true(any(grepl("unexpected error -- boom", vapply(rv$run_log, function(x) x$msg %||% x$message %||% paste(x, collapse = " "), ""))))
  })
  nm <- "ZZTestCAEJudge"
  paths <- file.path(e$sessions_dir(), paste0(nm, c(".rds", ".meta.json")))
  withr::defer(unlink(paths))
  shiny::testServer(e$server, {
    cae_inputs(session)
    session$setInputs(cae_live_level = "standard", cae_live_provider = "mistral", cae_live_model = "mistral-small-latest")
    rv$history <- MINI$history; rv$agents <- MINI$agents
    do_save_session(nm)
  })
  shiny::testServer(e$server, {
    cae_inputs(session)
    session$setInputs(cae_live_provider = "deepseek")
    session$flushReact()
    session$setInputs(sessions_table_rows_selected = which(sessions_meta()$name == nm))
    do_load_session()
    expect_equal(cae_pending$model, "mistral-small-latest")              # held for the model picker
    session$setInputs(cae_live_provider = "mistral")                      # the browser applies the restored provider
    session$flushReact()
    expect_null(cae_pending$model)                                        # consumed by the picker
  })
})

# ==== step 4: claim statuses in the consensus (2026-12-14) ===========================================
test_that("the synthesis is told the statuses, grouped, with the rules for using them", {
  cae <- run_mini()
  b <- cae_synthesis_block(cae)
  expect_match(b, "BINDING"); expect_match(b, "SUPPORTED -- survived"); expect_match(b, "\\[CLM-000002\\]")
  expect_match(b, "CONTRADICTED -- refuted"); expect_match(b, "ONLY on SUPPORTED claims"); expect_match(b, "established_claims")
  expect_equal(cae_synthesis_block(cae_new()), "")
  unfinished <- cae; unfinished$completed_at <- NULL
  expect_equal(cae_synthesis_block(unfinished), "")                       # a stopped live run is not yet binding
})

test_that("consensus_engine carries the block and asks for established_claims only when there are statuses", {
  cae <- run_mini()
  seen <- NULL
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, ...) { seen <<- messages[[1]]$content
    list(ok = TRUE, parsed = list(consensus = "c"), provider = provider_id, usage = list()) }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  consensus_engine(CFG, "t", "transcript", "deepseek", "k", cae = cae)
  expect_match(seen, "ADJUDICATED CLAIMS"); expect_match(seen, '"established_claims"')
  consensus_engine(CFG, "t", "transcript", "deepseek", "k")
  expect_no_match(seen, "ADJUDICATED CLAIMS"); expect_no_match(seen, "established_claims")
})

test_that("the audit catches a contradicted claim presented as established, and measures disclosure", {
  cae <- run_mini()     # CLM-1 CONTRADICTED, CLM-2 SUPPORTED, CLM-3 UNRESOLVED (narrowed), CLM-5 UNRESOLVED
  good <- list(consensus = "Insulin rises with meal size [CLM-000002].", recommendations = list("Act on [CLM-000002]"),
               open_questions = list("Saturation [CLM-000003] remains open", "[CLM-000005] too"),
               established_claims = list("CLM-000002"))
  a <- cae_synthesis_audit(cae, good)
  expect_equal(a$premature, character(0)); expect_equal(a$premature_consensus_rate, 0)
  expect_equal(a$unresolved_disclosure, 100)
  bad <- list(consensus = "x", recommendations = list("Rely on [CLM-000001]"), established_claims = list("CLM-000002", "CLM-999999"))
  b <- cae_synthesis_audit(cae, bad)
  expect_equal(b$premature, "CLM-000001"); expect_equal(b$premature_critical, "CLM-000001")   # cited in a recommendation
  expect_equal(b$premature_consensus_rate, 50); expect_equal(b$unresolved_disclosure, 0)
  expect_setequal(b$undisclosed, c("CLM-000003", "CLM-000005"))
  expect_false(cae_audit_stale(cae, a))
  later <- cae; later$completed_at <- cae$completed_at + 60
  expect_true(cae_audit_stale(later, a))
  m <- cae_metrics(cae, b)
  expect_equal(m$premature_consensus_rate, 50); expect_equal(m$unresolved_disclosure, 0)
})

test_that("the report's claim section is written from the store, with a warning for premature consensus", {
  cae <- run_mini()
  con <- list(consensus = "c", recommendations = list("Rely on [CLM-000001]"), established_claims = list("CLM-000001"))
  con$claim_audit <- cae_synthesis_audit(cae, con)
  html <- as.character(consensus_html("Insulin", con, cae = cae))
  expect_match(html, "Claim adjudication"); expect_match(html, "Supported \\(1\\)"); expect_match(html, "Contradicted \\(1\\)")
  expect_match(html, "Premature consensus"); expect_match(html, "narrowed by its proponent")
  txt <- consensus_to_text(con, "Insulin", cae = cae)
  expect_match(txt, "## Claim Adjudication"); expect_match(txt, "WARNING -- presented as established but not Supported: CLM-000001")
  expect_match(txt, "### Unresolved \\(2\\)")
  plain <- list(consensus = "c")
  expect_no_match(as.character(consensus_html("Insulin", plain)), "Claim adjudication")      # no adjudication: unchanged
  expect_match(consensus_to_text(plain, "Insulin", cae = cae), "written without the claim adjudication")
})

test_that("Run Integrity reports whether the consensus follows the adjudication", {
  cae <- run_mini()
  expect_null(.check_premature_consensus(NULL, cae)); expect_null(.check_premature_consensus(list(consensus = "c"), NULL))
  expect_equal(.check_premature_consensus(list(consensus = "c"), cae)$status, "info")
  ok <- list(consensus = "c", established_claims = list("CLM-000002")); ok$claim_audit <- cae_synthesis_audit(cae, ok)
  expect_equal(.check_premature_consensus(ok, cae)$status, "ok")
  bad <- list(consensus = "c", established_claims = list("CLM-000001")); bad$claim_audit <- cae_synthesis_audit(cae, bad)
  f <- .check_premature_consensus(bad, cae)
  expect_equal(f$status, "warn"); expect_match(f$detail, "CLM-000001"); expect_match(f$detail, "1 critical")
  later <- cae; later$completed_at <- cae$completed_at + 60
  expect_match(.check_premature_consensus(ok, later)$detail, "re-adjudicated")
})

test_that("Generate Consensus uses the adjudication and audits the result (testServer)", {
  e <- load_app_env()
  cae <- run_mini()
  orig <- get("llm_json", envir = e)
  assign("llm_json", function(cfg, provider_id, messages, ...) list(ok = TRUE, provider = provider_id, usage = list(),
    parsed = list(consensus = "Rises with meal size [CLM-000002]", recommendations = list("Use [CLM-000001]"),
                  established_claims = list("CLM-000002"))), envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    cae_inputs(session)
    session$setInputs(apply_rules_consensus = FALSE, critical_rules = "", use_cache = FALSE)
    rv$history <- MINI$history; rv$agents <- MINI$agents; rv$cae <- cae
    session$setInputs(run_consensus = 1)
    expect_false(is.null(rv$consensus$claim_audit))
    expect_equal(rv$consensus$claim_audit$premature, "CLM-000001")
    expect_match(paste(as.character(output$consensus_view$html)), "Claim adjudication")
  })
})
