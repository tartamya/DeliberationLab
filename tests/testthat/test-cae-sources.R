# Claim adjudication step 3: checking cited sources against Crossref,
# Semantic Scholar and OpenAlex. The network is never touched: `fake_fetch`
# answers from REAL replies recorded on 2026-12-14 (fixtures/sources/), and the
# judge model is scripted.

FIX <- file.path(APP, "tests", "testthat", "fixtures", "sources")
fx <- function(f) jsonlite::fromJSON(file.path(FIX, f), simplifyVector = FALSE)
VITAL_DOI <- "10.1056/NEJMoa2202106"
VITAL_TITLE <- "Supplemental Vitamin D and Incident Fractures in Midlife and Older Adults"

fake_fetch <- function(log = new.env()) {
  log$urls <- character(0)
  function(url, query = list(), headers = list(), timeout = 10) {
    log$urls <- c(log$urls, paste(url, paste(unlist(query), collapse = "&")))
    q <- tolower(paste(unlist(query), collapse = " "))
    if (grepl("api.crossref.org/works/", url, fixed = TRUE)) {
      if (grepl(tolower(VITAL_DOI), tolower(url), fixed = TRUE)) return(list(status = 200L, body = fx("crossref_doi_vital.json")))
      return(list(status = 404L, body = NULL))
    }
    if (identical(url, "https://api.crossref.org/works")) {
      f <- if (grepl("supplemental vitamin d", q)) "crossref_search_vital_title.json" else
           if (grepl("vital trial", q)) "crossref_search_vital_desc.json" else "crossref_search_fake.json"
      return(list(status = 200L, body = fx(f)))
    }
    if (grepl("search/match", url, fixed = TRUE)) {
      if (grepl("supplemental vitamin d", q)) return(list(status = 200L, body = fx("s2_match_vital.json")))
      return(list(status = 404L, body = NULL))
    }
    if (grepl("paper/PMCID:9716639", url, fixed = TRUE)) return(list(status = 200L, body = fx("s2_doi_vital.json")))
    if (grepl("paper/DOI:", url, fixed = TRUE)) {
      if (grepl(tolower(VITAL_DOI), tolower(url), fixed = TRUE)) return(list(status = 200L, body = fx("s2_doi_vital.json")))
      return(list(status = 404L, body = NULL))
    }
    list(status = 404L, body = NULL)
  }
}
ctx_fake <- function(log = new.env(), ...) {
  source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = fake_fetch(log),
                 cache_dir = file.path(tempdir(), paste0("srcache_", as.integer(runif(1, 1e6, 9e6)))),
                 sleep = function(s) invisible(NULL), ...)
}

# Scripted judge for the two new prompts. `match` / `findings` map evidence ids to answers.
script_judge <- function(match = list(), findings = list(), env = parent.frame()) {
  calls <- new.env(); calls$match <- 0L; calls$find <- 0L
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    sys <- messages[[1]]$content; user <- messages[[2]]$content
    ids <- unique(sub("^--- ", "", regmatches(user, gregexpr("--- EVD-[0-9]+", user))[[1]]))
    if (grepl("BIBLIOGRAPHIC MATCHER", sys)) {
      calls$match <- calls$match + 1L
      return(list(ok = TRUE, parsed = list(items = lapply(ids, function(i) c(list(id = i), match[[i]] %||% list(match = 0)))),
                  provider = provider_id, model = "m", usage = list()))
    }
    if (grepl("ABSTRACT CHECKER", sys)) {
      calls$find <- calls$find + 1L
      return(list(ok = TRUE, parsed = list(items = lapply(ids, function(i) c(list(id = i), findings[[i]] %||% list(verdict = "CANNOT_TELL")))),
                  provider = provider_id, model = "m", usage = list()))
    }
    list(ok = FALSE, error = "unexpected call")
  }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()), envir = env)
  calls
}

# A store with one claim and the given citations (all supporting it).
store_with <- function(..., type = "EMPIRICAL", crit = "CRITICAL") {
  cae <- .cae_configure(cae_new(), check_sources = TRUE, strict_sources = TRUE)
  cae <- register_claim(cae, new_claim("Vitamin D does not reduce fractures in replete adults", "Proponent", 1, type, 0.9, crit))
  for (ev in list(...)) cae <- register_evidence(cae, c(ev, list(cited_by = "Proponent", round = 1)), supports = "CLM-000001")
  cae
}
status_of <- function(cae, id) cae$evidence[[id]]$verification_status

# ---- Layer A ------------------------------------------------------------------------
test_that("a DOI that resolves to the cited paper is FOUND, with the database record kept", {
  script_judge()
  cae <- cae_check_sources(store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI)), CFG, "deepseek", "k", ctx = ctx_fake())
  e <- cae$evidence[["EVD-000001"]]
  expect_equal(e$verification_status, "FOUND"); expect_true(e$source_verified)
  expect_equal(e$matched_record$year, 2022L); expect_match(e$matched_record$venue, "New England")
  expect_equal(e$resolved_doi, tolower(VITAL_DOI)); expect_match(e$verification_method, "DOI resolves at crossref")
  expect_true(cae$sources_checked)
})

test_that("an exact title without a DOI finds the journal article, not a 'recommendation of' it", {
  script_judge()
  cae <- cae_check_sources(store_with(list(source_title = paste(VITAL_TITLE, "(LeBoff 2022)"))), CFG, "deepseek", "k", ctx = ctx_fake())
  e <- cae$evidence[["EVD-000001"]]
  expect_equal(e$verification_status, "FOUND")
  expect_equal(e$matched_record$type, "journal-article")                       # the dataset/peer-review hits ranked lower
  expect_equal(e$resolved_doi, tolower(VITAL_DOI))
})

test_that("a vague citation is identified by the judge but FOUND only once a database confirms it", {
  calls <- script_judge(match = list(`EVD-000001` = list(match = 0, suggested_reference = list(
    title = VITAL_TITLE, first_author = "LeBoff", year = 2022, journal = "NEJM"))))
  cae <- cae_check_sources(store_with(list(source_title = "VITAL trial vitamin D fractures NEJM 2022")), CFG, "deepseek", "k", ctx = ctx_fake())
  e <- cae$evidence[["EVD-000001"]]
  expect_equal(calls$match, 1L)
  expect_equal(e$verification_status, "FOUND"); expect_match(e$verification_method, "identified by the judge, confirmed at")
  # A suggestion no database confirms is never FOUND.
  script_judge(match = list(`EVD-000001` = list(match = 0, suggested_reference = list(title = "Quantum resonance of insulin secretion in graded lunar meals"))))
  cae2 <- cae_check_sources(store_with(list(source_title = "Smith 2017 lunar insulin study")), CFG, "deepseek", "k", ctx = ctx_fake())
  expect_false(identical(status_of(cae2, "EVD-000001"), "FOUND"))
})

test_that("an invented paper is NOT_FOUND; a report nobody indexes is NOT_CHECKABLE", {
  script_judge()
  cae <- cae_check_sources(store_with(
    list(source_title = "Quantum resonance of insulin secretion in graded lunar meals", publication_year = 2017),
    list(source_title = "USPSTF 2018 recommendation statement on vitamin D", source_type = "GOVERNMENT_REPORT")),
    CFG, "deepseek", "k", ctx = ctx_fake())
  expect_equal(status_of(cae, "EVD-000001"), "NOT_FOUND"); expect_equal(cae$evidence[["EVD-000001"]]$evidence_level, "E0")
  expect_equal(status_of(cae, "EVD-000002"), "NOT_CHECKABLE")
})

test_that("a DOI that belongs to a different paper is a MISMATCH", {
  script_judge()
  cae <- cae_check_sources(store_with(list(source_title = "Quantum resonance of insulin secretion in graded lunar meals",
                                           publication_year = 2015, doi = VITAL_DOI)), CFG, "deepseek", "k", ctx = ctx_fake())
  expect_equal(status_of(cae, "EVD-000001"), "MISMATCH")
  expect_match(cae$evidence[["EVD-000001"]]$verification_note, "different paper")
})

test_that("no network: sources stay NOT_VERIFIED, and the strict rule is not applied", {
  calls <- script_judge()
  cae <- .cae_run_source_checks(store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI)), CFG, "deepseek", "k",
                                NULL, list(), src_ctx = source_context(cache_dir = tempfile()))   # DELIB_SOURCE_OFFLINE = 1
  expect_equal(status_of(cae, "EVD-000001"), "NOT_VERIFIED")
  expect_false(isTRUE(cae$sources_checked)); expect_equal(calls$match, 0L)
  expect_true(any(grepl("No scholarly database could be reached", cae$notes)))
  expect_identical(.src_fetch("https://api.crossref.org/works")$error, "offline (test mode)")   # the suite never goes online
})

test_that("rate limits are retried, and lookups are cached so a source is fetched once", {
  n <- 0L
  flaky <- function(url, query = list(), headers = list(), timeout = 10) {
    n <<- n + 1L; if (n == 1L) list(status = 429L, body = NULL) else fake_fetch()(url, query, headers)
  }
  dir <- file.path(tempdir(), "srcache_retry"); unlink(dir, recursive = TRUE)
  ctx <- source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = flaky, cache_dir = dir, sleep = function(s) NULL)
  r1 <- cr_by_doi(ctx, VITAL_DOI)
  expect_equal(r1[[1]]$year, 2022L); expect_equal(n, 2L)                     # 429, then success
  r2 <- cr_by_doi(ctx, VITAL_DOI)
  expect_equal(n, 2L); expect_equal(ctx$state$cached, 1L)                    # served from the cache
})

test_that("two citations of the same paper become one source", {
  script_judge()
  cae <- store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI))
  cae <- register_claim(cae, new_claim("Another claim about fractures in older adults", "Skeptic", 1, "EMPIRICAL", 0.9, "MATERIAL"))
  cae <- register_evidence(cae, list(source_title = "LeBoff NEJM vitamin D fracture paper", doi = VITAL_DOI, cited_by = "Skeptic"),
                           opposes = "CLM-000002")
  expect_length(cae$evidence, 1)                                             # same DOI: merged at registration already
  cae <- register_evidence(cae, list(source_title = paste(VITAL_TITLE, "(LeBoff et al. 2022)"), cited_by = "Skeptic"), opposes = "CLM-000002")
  expect_length(cae$evidence, 2)                                             # no DOI given: two records until resolved
  cae <- cae_check_sources(cae, CFG, "deepseek", "k", ctx = ctx_fake())
  expect_equal(cae$evidence[["EVD-000002"]]$merged_into, "EVD-000001")
  expect_true("EVD-000001" %in% cae$claims[["CLM-000002"]]$opposing_evidence_ids)
  expect_false("EVD-000002" %in% cae$claims[["CLM-000002"]]$opposing_evidence_ids)
  expect_equal(source_summary(cae)$total, 1L)
})

# ---- Layer B --------------------------------------------------------------------------
test_that("an abstract verdict counts only with a quote that is really in the abstract", {
  ab <- fx("s2_doi_vital.json")$abstract
  real_quote <- regmatches(ab, regexpr("[^.]{40,}\\.", ab))
  cae <- cae_check_sources(store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI, extracted_finding = "no fracture reduction")),
                           CFG, "deepseek", "k", ctx = ctx_fake())
  script_judge(findings = list(`EVD-000001` = list(verdict = "SUPPORTED", quote = real_quote)))
  ok <- cae_check_findings(cae, CFG, "deepseek", "k", ctx = ctx_fake())
  expect_equal(ok$evidence[["EVD-000001"]]$finding_check, "SUPPORTED_BY_ABSTRACT")
  expect_match(ok$evidence[["EVD-000001"]]$abstract_from, "semantic_scholar")
  script_judge(findings = list(`EVD-000001` = list(verdict = "SUPPORTED", quote = "Vitamin D cut fractures by half in every subgroup.")))
  bad <- cae_check_findings(cae, CFG, "deepseek", "k", ctx = ctx_fake())
  expect_equal(bad$evidence[["EVD-000001"]]$finding_check, "CANNOT_TELL")
  expect_match(bad$evidence[["EVD-000001"]]$finding_note, "not in the abstract")
})

# ---- rules ------------------------------------------------------------------------------
test_that("sources shown not to exist are not evidence, and critical claims need a FOUND source", {
  cl <- new_claim("X", "Proponent", 1, "EMPIRICAL", 0.9, "CRITICAL"); cl$supporting_evidence_ids <- c("EVD-1", "EVD-2")
  ev <- list(`EVD-1` = list(verification_status = "NOT_FOUND"), `EVD-2` = list(verification_status = "MISMATCH"))
  a <- list(scope_defined = TRUE, opposing_strength = "NONE")
  g <- evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = ev, sources_checked = TRUE)
  expect_false(g$gates$evidence_traceable); expect_false(g$gates$source_found_in_database)
  ev$`EVD-2` <- list(verification_status = "NOT_CHECKABLE")
  g <- evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = ev, sources_checked = TRUE)
  expect_true(g$gates$evidence_traceable); expect_false(g$gates$source_found_in_database)   # traceable, but not found
  ev$`EVD-2` <- list(verification_status = "FOUND")
  expect_true(evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = ev, sources_checked = TRUE)$gates$source_found_in_database)
  ev$`EVD-2` <- list(verification_status = "FOUND", finding_check = "CONTRADICTED_BY_ABSTRACT")
  expect_false(evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = ev, sources_checked = TRUE)$gates$source_found_in_database)
  # Not checked (offline) or the rule switched off: no such gate.
  expect_null(evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = ev, sources_checked = FALSE)$gates$source_found_in_database)
  off <- utils::modifyList(CAE_DEFAULT_POLICY, list(require_found_source_critical = FALSE))
  expect_null(evaluate_hard_gates(cl, list(), list(), a, list(1), policy = off, evidence = ev, sources_checked = TRUE)$gates$source_found_in_database)
  mat <- cl; mat$criticality <- "MATERIAL"
  expect_null(evaluate_hard_gates(mat, list(), list(), a, list(1), evidence = ev, sources_checked = TRUE)$gates$source_found_in_database)
})

test_that("a contradiction cannot rest on a source that does not exist", {
  cl <- new_claim("X", "Proponent", 1, "EMPIRICAL", 0.9, "CRITICAL"); cl$opposing_evidence_ids <- "EVD-9"
  a <- list(decisive_opposing_evidence = TRUE, opposing_strength = "STRONG")
  g <- list(all_passed = FALSE, gates = list(challenge_completed = TRUE), failed_gates = "x")
  fake <- list(`EVD-9` = list(verification_status = "NOT_FOUND"))
  expect_false(identical(determine_resolution_status(cl, g, a, list(), list(), list(), evidence = fake)$status, "CONTRADICTED"))
  real <- list(`EVD-9` = list(verification_status = "FOUND"))
  expect_equal(determine_resolution_status(cl, g, a, list(), list(), list(), evidence = real)$status, "CONTRADICTED")
})

test_that("the judge's six-dimension grades are stored, with missing information kept apart", {
  cae <- store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI), list(source_title = "VITAL ancillary analysis"))
  cae <- assign_mandatory_challenges(add_challenge(cae, "CLM-000001", "Skeptic", 1, "SCOPE", "only replete adults"))
  j <- list(claim_id = "CLM-000001", scope_defined = TRUE, supporting_strength = "MODERATE", opposing_strength = "NONE",
            challenges = list(list(id = "CHL-000001", grade = 2)), proposed_status = "UNRESOLVED",
            evidence = list(list(id = "EVD-000001", overall = "strong", same_study_as = list("EVD-000002", "EVD-999"),
                                 dimensions = list(source_reliability = list(score = 4, reason = "NEJM RCT"),
                                                   replication = list(score = NULL, reason = "not stated")))))
  out <- cae_apply_judgement(cae, "CLM-000001", j)
  e <- out$evidence[["EVD-000001"]]
  expect_equal(e$overall_grade, "STRONG")
  expect_equal(e$quality_dimensions$source_reliability$score, 4L)
  expect_true(e$quality_dimensions$replication$missing); expect_true(is.na(e$quality_dimensions$replication$score))
  expect_setequal(names(e$quality_dimensions), EVIDENCE_DIMENSIONS)
  expect_equal(e$independence_group, "EVD-000001"); expect_equal(out$evidence[["EVD-000002"]]$independence_group, "EVD-000001")
  expect_false(is.null(e$grades[["CLM-000001"]]))
})

# ---- during the debate -----------------------------------------------------------------------
SEATS3 <- list(names = c("Proponent", "Skeptic", "Auditor"), roles = c(Proponent = "Proponent", Skeptic = "Skeptic", Auditor = "Auditor"))

test_that("a citation that cannot be found is put back to the debater who cited it", {
  script_judge()
  cae <- cae_check_sources(store_with(list(source_title = "Quantum resonance of insulin secretion in graded lunar meals", publication_year = 2017)),
                           CFG, "deepseek", "k", ctx = ctx_fake())
  cae <- cae_plan_assignments(assign_mandatory_challenges(cae), SEATS3, 2L)
  t <- Filter(function(t) t$task_type == "CITATION", cae$tasks)
  expect_length(t, 1); expect_equal(t[[1]]$assigned_agent, "Proponent"); expect_equal(t[[1]]$evidence_id, "EVD-000001")
  b <- cae_turn_block(cae, "Proponent", 2L)
  expect_match(b, "could not be found in Crossref or Semantic Scholar"); expect_match(b, "or say plainly that you withdraw it")
  expect_match(paste(cae_task_lines(cae, 2L), collapse = " "), "exact reference for EVD-000001")
  expect_equal(cae_task_labels(cae, "Proponent", 2L)[1], "fix citation EVD-000001")
  # The debater withdraws it: the task is done and the source no longer counts.
  w <- cae_ingest_round(cae, list(withdrawn_citations = list(list(evidence = "EVD-000001", agent = "Proponent"))), 2L, SEATS3$names)
  w <- cae_settle_tasks(w, 2L)
  expect_equal(w$tasks[[names(t)]]$status, "FULFILLED"); expect_equal(w$tasks[[names(t)]]$outcome, "withdrawn")
  expect_length(w$claims[["CLM-000001"]]$supporting_evidence_ids, 0)
  expect_true(w$evidence[["EVD-000001"]]$withdrawn)
})

test_that("a corrected reference supersedes the bad one and is looked up", {
  script_judge()
  cae <- cae_check_sources(store_with(list(source_title = "Quantum resonance of insulin secretion in graded lunar meals", publication_year = 2017)),
                           CFG, "deepseek", "k", ctx = ctx_fake())
  cae <- cae_plan_assignments(assign_mandatory_challenges(cae), SEATS3, 2L)
  fixd <- cae_ingest_round(cae, list(evidence = list(list(agent = "Proponent", title = VITAL_TITLE, doi = VITAL_DOI, type = "RCT",
                                                          corrects = "EVD-000001"))), 2L, SEATS3$names)
  fixd <- cae_settle_tasks(fixd, 2L)
  tid <- names(Filter(function(t) t$task_type == "CITATION", fixd$tasks))
  expect_equal(fixd$tasks[[tid]]$status, "FULFILLED"); expect_match(fixd$tasks[[tid]]$outcome, "corrected: EVD-000002")
  expect_equal(fixd$claims[["CLM-000001"]]$supporting_evidence_ids, "EVD-000002")   # inherited the old link
  fixd <- cae_check_sources(fixd, CFG, "deepseek", "k", ctx = ctx_fake())
  expect_equal(status_of(fixd, "EVD-000002"), "FOUND")
})

test_that("the claim engine runs source checks in all three paths, and offline changes nothing", {
  calls <- script_judge()
  cae <- .cae_configure(cae_new(), TRUE, TRUE)
  expect_true(cae$check_sources); expect_true(cae$policy$require_found_source_critical)
  live <- cae_live_new("t", "standard", "deepseek", "deepseek-chat", "claude", check_sources = FALSE, strict_sources = FALSE)
  expect_false(live$check_sources); expect_false(live$policy$require_found_source_critical)
  expect_identical(.cae_run_source_checks(live, CFG, "deepseek", "k", NULL, list()), live)   # switched off: untouched
})

test_that("the matching and abstract prompts carry what the judge needs, and nothing else", {
  e <- list(source_title = "VITAL trial NEJM 2022", extracted_finding = "no fracture benefit", doi = NULL)
  m <- build_source_match_messages(list(list(id = "EVD-000001", e = e, doi_given = FALSE,
                                             candidates = list(.cr_record(fx("crossref_doi_vital.json")$message)))))
  expect_match(m[[1]]$content, "Never invent a reference"); expect_match(m[[2]]$content, "\\[1\\] Supplemental Vitamin D")
  f <- build_finding_check_messages(list(list(id = "EVD-000001", title = VITAL_TITLE, abstract = "ABSTRACT TEXT",
                                              finding = "no benefit", supports = "claim A", opposes = character(0))))
  expect_match(f[[1]]$content, "copied EXACTLY"); expect_match(f[[2]]$content, "Abstract: ABSTRACT TEXT")
})

test_that("author names are read only from author-year patterns", {
  expect_equal(.cited_authors("Supplemental Vitamin D and Incident Fractures in Midlife and Older Adults (LeBoff 2022)"), "LeBoff")
  expect_equal(.cited_authors("Smith et al. 2019 graded-meal trial"), "Smith")
  expect_equal(.cited_authors("VITAL trial NEJM 2022"), character(0))
  expect_equal(.cited_authors("Midlife and Older Adults"), character(0))
})

test_that("Run Integrity reports whether cited sources exist, and the table counts found sources", {
  expect_null(.check_sources(NULL)); expect_null(.check_sources(cae_new()))
  un <- store_with(list(source_title = VITAL_TITLE))
  expect_equal(.check_sources(un)$status, "info")
  script_judge()
  cae <- cae_check_sources(store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI),
                                      list(source_title = "Quantum resonance of insulin secretion in graded lunar meals", publication_year = 2017)),
                           CFG, "deepseek", "k", ctx = ctx_fake())
  f <- .check_sources(cae)
  expect_equal(f$status, "warn"); expect_match(f$detail, "1 of 2 found; 1 not found")
  expect_equal(claims_table(cae)$sources_found, 1L); expect_true(claims_table(cae)$sources_checked)
  ri <- run_integrity(list(), cae = cae)
  expect_true(any(vapply(ri$findings, function(x) identical(x$name, "Cited sources exist"), logical(1))))
})


# ---- fixes from the first real step-3 run (2026-12-14) -------------------------------------
test_that("a year of 0 means unknown, not year zero", {
  cae <- store_with(list(source_title = paste(VITAL_TITLE, "(NEJM)"), publication_year = 0))
  expect_true(is.na(cae$evidence[[1]]$publication_year))
  expect_true(is.na(.cited_year(list(publication_year = 0L, source_title = "x"))))
  script_judge()
  expect_equal(status_of(cae_check_sources(cae, CFG, "deepseek", "k", ctx = ctx_fake()), "EVD-000001"), "FOUND")
})

test_that("a title cut short with '...' is matched on the part that was cited", {
  rec <- "Quantification of beta-cell insulin secretory function using a graded glucose infusion with C-peptide deconvolution"
  expect_gte(.title_sim("Quantification of beta-cell insulin secretory function using a ...", rec), 0.8)
  expect_lt(.title_sim("Quantification of beta-cell insulin secretory function using a", rec), 0.8)   # no ellipsis: no special treatment
})

test_that("a PubMed Central id in the citation is looked up directly", {
  log <- new.env(); script_judge()
  cae <- cae_check_sources(store_with(list(source_title = "Vitamin D fracture analysis (PMC9716639)")), CFG, "deepseek", "k", ctx = ctx_fake(log))
  expect_equal(status_of(cae, "EVD-000001"), "FOUND"); expect_match(cae$evidence[[1]]$verification_method, "PubMed Central id PMC9716639")
  expect_true(any(grepl("PMCID:9716639", log$urls)))
})

test_that("Crossref settles a clear match without asking Semantic Scholar", {
  log <- new.env(); script_judge()
  cae <- cae_check_sources(store_with(list(source_title = paste(VITAL_TITLE, "(LeBoff 2022)"))), CFG, "deepseek", "k", ctx = ctx_fake(log))
  expect_equal(status_of(cae, "EVD-000001"), "FOUND")
  expect_false(any(grepl("search/match", log$urls)))
})

test_that("a failing service is skipped after two failures, and lookups stop at the time limit", {
  n <- 0L
  down <- function(url, query = list(), headers = list(), timeout = 10) { n <<- n + 1L; list(status = 0L, body = NULL, error = "cannot resolve host") }
  ctx <- source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = down, cache_dir = tempfile(), sleep = function(s) NULL)
  for (i in 1:5) cr_by_doi(ctx, paste0("10.1000/x", i))
  expect_true("crossref" %in% ctx$state$down)
  expect_equal(n, 6L)                                            # 2 requests x 3 attempts, then skipped
  late <- source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = fake_fetch(), cache_dir = tempfile(),
                         sleep = function(s) NULL, budget_secs = 0)
  Sys.sleep(0.05)
  expect_match(cr_by_doi(late, VITAL_DOI)$error, "time limit")
  script_judge()
  cae <- cae_check_sources(store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI)), CFG, "deepseek", "k", ctx = late)
  expect_equal(status_of(cae, "EVD-000001"), "NOT_VERIFIED")
  expect_true(any(grepl("time limit", cae$notes)))
})

test_that("a short generic record title inside a long citation is not an automatic match", {
  expect_lt(.title_sim("Insulin secretion in NL and obese subjects and patients w/type II diabetes (NIH study)",
                       "Insulin Secretion in Type II Diabetes"), 0.8)
  expect_gte(.title_sim(paste(VITAL_TITLE, "(LeBoff 2022)"), VITAL_TITLE), 0.8)   # a long exact title still matches
})

test_that("a service that failed in one round is not retried in the next", {
  script_judge()
  calls <- 0L
  s2_down <- function(url, query = list(), headers = list(), timeout = 10) {
    if (grepl("semanticscholar", url, fixed = TRUE)) { calls <<- calls + 1L; return(list(status = 429L, body = NULL)) }
    fake_fetch()(url, query, headers)
  }
  mk <- function() source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = s2_down, cache_dir = tempfile(), sleep = function(s) NULL)
  cae <- store_with(list(source_title = "Quantum resonance of insulin secretion in graded lunar meals"),
                    list(source_title = "Another obscure lunar insulin paper title here"))
  cae <- .cae_run_source_checks(cae, CFG, "deepseek", "k", NULL, list(), src_ctx = mk())
  expect_true("s2" %in% cae$sources_down)
  before <- calls
  cae <- register_evidence(cae, list(source_title = "Yet another lunar insulin paper", cited_by = "Proponent"), supports = "CLM-000001")
  cae <- .cae_run_source_checks(cae, CFG, "deepseek", "k", NULL, list(), src_ctx = mk())       # the next round: a fresh context
  expect_equal(calls, before)                                                                   # Semantic Scholar not asked again
})

# ==== step-3 review fixes (2026-12-14) =========================================================
# A fetch where named services fail (status 0) and the rest answer from the recordings.
partly_down <- function(down = character(0), log = new.env()) {
  log$urls <- character(0); real <- fake_fetch()
  function(url, query = list(), headers = list(), timeout = 10) {
    log$urls <- c(log$urls, url)
    svc <- if (grepl("crossref", url)) "crossref" else if (grepl("semanticscholar", url)) "s2" else "other"
    if (svc %in% down) return(list(status = 0L, body = NULL, error = "cannot resolve host"))
    real(url, query, headers)
  }
}
ctx_with <- function(fetch, ...) source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = fetch,
                                                cache_dir = tempfile(), sleep = function(s) NULL, ...)

test_that("fix 1: a DOI that could not be checked never makes a MISMATCH", {
  dois <- 0L
  f <- function(url, query = list(), headers = list(), timeout = 10) {
    if (grepl("api.crossref.org/works/10", url, fixed = TRUE)) { dois <<- dois + 1L; return(list(status = 0L, body = NULL, error = "timeout")) }
    fake_fetch()(url, query, headers)
  }
  r <- resolve_source(ctx_with(f), list(source_title = VITAL_TITLE, doi = VITAL_DOI))
  expect_equal(r$status, "FOUND"); expect_match(r$note, "could not be checked"); expect_false(r$doi_given)
  # A DOI Crossref says does not exist, for a paper found by title: still a mismatch.
  r2 <- resolve_source(ctx_fake(), list(source_title = VITAL_TITLE, doi = "10.9999/no-such-doi"))
  expect_equal(r2$status, "MISMATCH"); expect_match(r2$note, "DOI given for it does not")
})

test_that("fix 2: without an answer from Crossref, a source is not verified rather than not found", {
  script_judge()
  r <- resolve_source(ctx_with(partly_down("crossref")), list(source_title = "Quantum resonance of insulin secretion in graded lunar meals"))
  expect_equal(r$status, "FAILED")
  cae <- cae_check_sources(store_with(list(source_title = "Quantum resonance of insulin secretion in graded lunar meals")),
                           CFG, "deepseek", "k", ctx = ctx_with(partly_down("crossref")))
  expect_equal(status_of(cae, "EVD-000001"), "NOT_VERIFIED"); expect_null(cae$evidence[[1]]$checked_at)   # retried later
  # The judge's suggestion cannot be looked up (all down): not verified, not absent.
  n <- 0L; f <- function(url, query = list(), headers = list(), timeout = 10) {
    n <<- n + 1L; if (n <= 2L) fake_fetch()(url, query, headers) else list(status = 0L, body = NULL, error = "down") }
  script_judge(match = list(`EVD-000001` = list(match = 0, suggested_reference = list(title = VITAL_TITLE))))
  cae2 <- cae_check_sources(store_with(list(source_title = "Some vague trial description 2022")), CFG, "deepseek", "k", ctx = ctx_with(f))
  expect_equal(status_of(cae2, "EVD-000001"), "NOT_VERIFIED")
})

test_that("fix 3: the strict rule skips a claim whose sources could not be checked", {
  cl <- new_claim("X", "Proponent", 1, "EMPIRICAL", 0.9, "CRITICAL"); cl$supporting_evidence_ids <- "EVD-1"
  a <- list(scope_defined = TRUE, opposing_strength = "NONE")
  unchecked <- list(`EVD-1` = list(verification_status = "NOT_VERIFIED"))
  expect_null(evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = unchecked, sources_checked = TRUE)$gates$source_found_in_database)
  absent <- list(`EVD-1` = list(verification_status = "NOT_FOUND"))
  expect_false(evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = absent, sources_checked = TRUE)$gates$source_found_in_database)
})

test_that("fix 4: a new citation is never folded into a withdrawn record", {
  cae <- store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI))
  cae <- .cae_unlink_evidence(cae, "EVD-000001"); cae$evidence[["EVD-000001"]]$withdrawn <- TRUE
  cae <- register_evidence(cae, list(source_title = VITAL_TITLE, doi = VITAL_DOI, cited_by = "Auditor"), supports = "CLM-000001")
  expect_equal(cae$last_id, "EVD-000002")                                  # a fresh record, not the withdrawn one
  expect_equal(cae$claims[["CLM-000001"]]$supporting_evidence_ids, "EVD-000002")
  script_judge()
  cae <- cae_check_sources(cae, CFG, "deepseek", "k", ctx = ctx_fake())
  expect_null(cae$evidence[["EVD-000002"]]$merged_into)                   # and not merged into it after resolving
  expect_equal(usable_evidence(cae, "EVD-000002"), "EVD-000002")
})

test_that("fix 5: keys and cache follow the app folder, not the working directory", {
  APP_DIR <- file.path(tempdir(), "appdir_test"); dir.create(file.path(APP_DIR, ".secrets"), recursive = TRUE, showWarnings = FALSE)
  writeLines("openalex=test-oa-key", file.path(APP_DIR, ".secrets", "keys.txt"))
  withr::defer(unlink(APP_DIR, recursive = TRUE))
  f <- function() source_keys()                                           # resolves APP_DIR from its caller's scope
  environment(f) <- environment()
  expect_equal(.app_dir(), ".")                                           # in the suite, no app folder is set
  e <- new.env(); e$APP_DIR <- APP_DIR
  g <- .app_dir; environment(g) <- e
  expect_equal(g(), APP_DIR)
  withr::local_envvar(DELIB_SOURCE_CACHE = NA)
  h <- source_cache_dir; environment(h) <- e; environment(h)$.app_dir <- g
  expect_equal(h(), file.path(APP_DIR, "cache", "sources"))
})

live_new_for_test <- function() cae_live_new("t", "standard", "deepseek", "deepseek-chat", "claude")
test_that("fix 6: a live round gets a short allowance for lookups", {
  expect_lte(CAE_ROUND_SOURCE_SECS, 60)
  seen <- NULL
  orig <- get(".cae_run_source_checks", envir = globalenv())
  assign(".cae_run_source_checks", function(cae, ..., budget_secs = 180) { seen <<- budget_secs; cae }, envir = globalenv())
  withr::defer(assign(".cae_run_source_checks", orig, envir = globalenv()))
  script_judge()
  invisible(cae_after_round(live_new_for_test(), CFG, list(list(round = 1L, agent = "Proponent", text = "x", ok = TRUE)), 1L,
                            list(list(name = "Proponent", role = "Proponent")), "t", "", "deepseek", "k"))
  expect_equal(seen, CAE_ROUND_SOURCE_SECS)
})

test_that("fix 7: an abstract check that could not run is not stored as a verdict", {
  cae <- cae_check_sources(store_with(list(source_title = VITAL_TITLE, doi = VITAL_DOI)), CFG, "deepseek", "k", ctx = ctx_fake())
  cae$evidence[[1]]$matched_record$abstract <- ""                         # force a fetch
  c1 <- cae_check_findings(cae, CFG, "deepseek", "k", ctx = ctx_with(partly_down("s2")))
  expect_null(c1$evidence[[1]]$finding_check)                             # S2 down: unchecked, not "no abstract"
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(...) list(ok = FALSE, error = "network down"), envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  c2 <- cae_check_findings(cae, CFG, "deepseek", "k", ctx = ctx_fake())
  expect_null(c2$evidence[[1]]$finding_check)                             # call failed: unchecked, not "can't tell"
  expect_true(any(grepl("Abstract check failed", c2$notes)))
})

test_that("fix 8: a reply that does not parse is retried and never cached", {
  n <- 0L
  f <- function(url, query = list(), headers = list(), timeout = 10) {
    n <<- n + 1L; if (n == 1L) list(status = 200L, body = NULL, error = "reply did not parse") else fake_fetch()(url, query, headers) }
  dir <- tempfile(); ctx <- source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = f, cache_dir = dir, sleep = function(s) NULL)
  r <- cr_by_doi(ctx, VITAL_DOI)
  expect_equal(r[[1]]$year, 2022L); expect_equal(n, 2L)
  expect_false(.src_ok(list(status = 200L, body = NULL)))
})

test_that("fix 9: a source found after a failed lookup gets its type's evidence level back", {
  cae <- store_with(list(source_title = "Something", source_type = "RCT"))
  cae <- .set_source(cae, "EVD-000001", "NOT_FOUND")
  expect_equal(cae$evidence[[1]]$evidence_level, "E0")
  cae <- .set_source(cae, "EVD-000001", "FOUND", list(title = "Something", doi = "10.1/x", year = 2020L))
  expect_equal(cae$evidence[[1]]$evidence_level, "E2")
})
