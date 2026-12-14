# Methodology Auditor, step 1 (R/methodology_auditor.R). No network: Europe PMC
# answers from fixtures (a real search reply for a non-open-access paper, and a
# synthetic open-access article written for these tests -- no third-party
# text), and the auditor model is scripted.

MFIX <- file.path(APP, "tests", "testthat", "fixtures", "method")
mfx <- function(f) file.path(MFIX, f)
SYN_DOI <- "10.9999/synthetic.meal.2026"
SYN_XML <- paste(readLines(mfx("epmc_fulltext_synthetic.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

m_fetch <- function(log = new.env()) {
  log$urls <- character(0)
  function(url, query = list(), headers = list(), timeout = 10) {
    log$urls <- c(log$urls, url)
    q <- paste(unlist(query), collapse = " ")
    if (grepl("europepmc/webservices/rest/search", url, fixed = TRUE)) {
      f <- if (grepl(SYN_DOI, q, fixed = TRUE)) "epmc_search_synthetic.json" else if (grepl("nejmoa2202106", tolower(q), fixed = TRUE)) "epmc_search_vital.json" else NULL
      if (is.null(f)) return(list(status = 200L, body = list(resultList = list(result = list()))))
      return(list(status = 200L, body = jsonlite::fromJSON(mfx(f), simplifyVector = FALSE)))
    }
    list(status = 404L, body = NULL)
  }
}
m_text <- function(log = new.env()) { log$n <- 0L
  function(url, timeout = 20) { log$n <- log$n + 1L
    if (grepl("PMC0000001/fullTextXML", url, fixed = TRUE)) list(status = 200L, text = SYN_XML) else list(status = 500L, text = NULL) } }
mctx_fake <- function(log = new.env(), tlog = new.env())
  method_context(source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = m_fetch(log),
                                cache_dir = tempfile(), sleep = function(s) NULL), fetch_text = m_text(tlog))

# A store: two claims, three sources (one open access, one not, one unindexed).
m_store <- function() {
  cae <- .cae_configure(cae_new(), TRUE, TRUE)
  cae <- register_claim(cae, new_claim("Insulin secretion does not depend on meal size", "TOPIC", 1, "EMPIRICAL", 0.9, "CRITICAL"))
  cae <- register_claim(cae, new_claim("Larger meals raise insulin in healthy adults", "Proposer", 1, "EMPIRICAL", 0.9, "MATERIAL"))
  cae <- register_evidence(cae, list(source_title = "Graded meal size and C-peptide secretion in healthy adults", doi = SYN_DOI,
                                     source_type = "RCT", cited_by = "Proposer"), supports = "CLM-000002", opposes = "CLM-000001")
  cae <- register_evidence(cae, list(source_title = "Supplemental Vitamin D and Incident Fractures", doi = "10.1056/NEJMoa2202106",
                                     cited_by = "Auditor"), supports = "CLM-000002")
  cae <- register_evidence(cae, list(source_title = "Correlation between insulin secretion and varying quantity of food (Badgujar, Dixit)",
                                     cited_by = "TOPIC"), supports = "CLM-000001")
  cae$evidence[["EVD-000001"]]$verification_status <- "FOUND"
  cae$evidence[["EVD-000002"]]$verification_status <- "FOUND"
  cae$evidence[["EVD-000002"]]$abstract <- strrep("The VITAL trial abstract text. ", 25)   # a real abstract is longer than 600 characters
  cae$evidence[["EVD-000003"]]$verification_status <- "NOT_FOUND"
  cae
}

AUDIT_REPLY <- list(
  study = list(question = "Does meal size change insulin?", design = "crossover", population = "healthy adults", sample = "12",
               measurements = "plasma insulin at 60 min", statistics = "Pearson"),
  strengths = list("meals of identical composition"),
  findings = list(
    list(dimension = "SAMPLING_POWER", claim_id = "CLM-000001", description = "Twelve adults and no power calculation",
         quote = "No power calculation was performed.", finding_type = "DEMONSTRATED_DEFECT", severity = "MAJOR", confidence = 0.9,
         recommended_action = "Treat the null result as uninformative"),
    list(dimension = "MEASUREMENT", claim_id = "CLM-000002", description = "One insulin sample; no C-peptide",
         quote = "C-peptide was never measured by anyone at all in this study", finding_type = "DEMONSTRATED_DEFECT",
         severity = "MAJOR", confidence = 0.8),
    list(dimension = "STATISTICS", claim_id = "CLM-000001", description = "Non-significance read as no effect",
         finding_type = "POTENTIAL_WEAKNESS", severity = "CRITICAL", confidence = 0.85),
    list(dimension = "REPRODUCIBILITY", claim_id = "CLM-999999", description = "Assay details not reported",
         finding_type = "INSUFFICIENT_INFORMATION", severity = "MODERATE"),
    list(dimension = "VIBES", description = "not a dimension", finding_type = "POTENTIAL_WEAKNESS"),
    list(dimension = "RESEARCH_DESIGN", description = "Crossover with randomised order is appropriate",
         finding_type = "NO_MAJOR_DEFECT_IDENTIFIED", severity = "MAJOR")),
  overall = list(assessment = "INADEQUATE_FOR_CLAIM", summary = "Cannot show constancy."),
  claim_implications = list(list(claim_id = "CLM-000001", implication = "Does not support constancy"),
                            list(claim_id = "CLM-777777", implication = "unknown claim")))
ADV_REPLY <- list(alternative_explanations = list(
  list(dimension = "STATISTICS", claim_id = "CLM-000001", description = "A nonlinear dose response would be missed by Pearson",
       finding_type = "POTENTIAL_WEAKNESS", severity = "MAJOR", confidence = 0.7)),
  decisive_test = "Randomised crossover with C-peptide and a mixed model")

script_auditor <- function(audit = AUDIT_REPLY, adv = ADV_REPLY, fail_audit = FALSE, fail_adv = FALSE, env = parent.frame()) {
  calls <- new.env(); calls$audit <- 0L; calls$adv <- 0L; calls$prompts <- list()
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    sys <- messages[[1]]$content
    calls$prompts[[length(calls$prompts) + 1]] <- messages
    if (grepl("ADVERSARIALLY", sys)) { calls$adv <- calls$adv + 1L
      return(if (fail_adv) list(ok = FALSE, error = "down") else list(ok = TRUE, parsed = adv, provider = provider_id, model = "m", usage = list())) }
    calls$audit <- calls$audit + 1L
    if (fail_audit) list(ok = FALSE, error = "down") else list(ok = TRUE, parsed = audit, provider = provider_id, model = "m", usage = list())
  }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()), envir = env)
  calls
}

# ---- material -------------------------------------------------------------------------
test_that("JATS full text becomes plain text without references or acknowledgements", {
  t <- jats_to_text(SYN_XML)
  expect_match(t, "## Abstract"); expect_match(t, "## Materials and Methods"); expect_match(t, "No power calculation was performed")
  expect_match(t, "## Results"); expect_no_match(t, "A reference that must not be audited"); expect_no_match(t, "Thanks to nobody")
  expect_equal(jats_to_text("not xml at all <<<"), "")
})

test_that("material: an attached text first, then open-access full text, then the abstract -- and it says which", {
  cae <- m_store()
  att <- list(list(evidence_id = "EVD-000003", name = "study.pdf", text = "The full study text."))
  m3 <- method_material(mctx_fake(), cae$evidence[["EVD-000003"]], att)
  expect_equal(m3$access, "full_text_uploaded"); expect_match(m3$source, "study.pdf")
  tlog <- new.env()
  m1 <- method_material(mctx_fake(tlog = tlog), cae$evidence[["EVD-000001"]])
  expect_equal(m1$access, "full_text_open_access"); expect_match(m1$source, "PMC0000001"); expect_match(m1$text, "Pearson correlation")
  tlog2 <- new.env()
  m2 <- method_material(mctx_fake(tlog = tlog2), cae$evidence[["EVD-000002"]])
  expect_equal(m2$access, "abstract"); expect_match(m2$note, "Not open access")
  expect_equal(tlog2$n, 0L)                                        # never asks for the full text of a non-open-access paper
  m0 <- method_material(mctx_fake(), cae$evidence[["EVD-000003"]])
  expect_equal(m0$access, "none")
})

test_that("a long text is trimmed to keep the methods", {
  long <- paste0("Abstract text. ", strrep("Introduction filler. ", 3000), "Materials and Methods: twelve adults; no power calculation.")
  t <- method_trim(long, limit = 20000)
  expect_lte(nchar(t), 20000); expect_match(t, "no power calculation"); expect_match(t, "^Abstract text")
})

# ---- selection ---------------------------------------------------------------------------
test_that("the most consequential sources are chosen; sources not found only if their text is attached", {
  cae <- m_store()
  s <- method_select_sources(cae)
  expect_equal(s[1], "EVD-000001")                                 # linked to a critical claim (and a material one)
  expect_false("EVD-000003" %in% s)                                # not found and no text attached
  s2 <- method_select_sources(cae, attachments = list(list(evidence_id = "EVD-000003", name = "x", text = "y")))
  expect_equal(s2[1], "EVD-000003")                                # the user attached it: first
  expect_length(method_select_sources(cae, max_sources = 1), 1)
})

# ---- checks on the auditor's reply ----------------------------------------------------------
test_that("findings are validated: vocabularies, verbatim quotes for defects, honest gaps", {
  e <- m_store()$evidence[["EVD-000001"]]; mat <- jats_to_text(SYN_XML)
  f <- lapply(AUDIT_REPLY$findings, .method_finding, e = e, claim_ids = c("CLM-000001", "CLM-000002"), material = mat, phase = "audit")
  expect_null(f[[5]])                                              # unknown dimension: dropped
  expect_equal(f[[1]]$finding_type, "DEMONSTRATED_DEFECT"); expect_equal(f[[1]]$supporting_material, "No power calculation was performed.")
  expect_equal(f[[2]]$finding_type, "POTENTIAL_WEAKNESS"); expect_match(f[[2]]$note, "without a quote found")   # invented quote
  expect_equal(f[[2]]$claimed_quote, "C-peptide was never measured by anyone at all in this study")
  expect_true(is.na(f[[4]]$claim_id)); expect_equal(f[[4]]$missing_information, "Assay details not reported")
  expect_equal(f[[6]]$severity, "INFORMATIONAL")                   # "no major defect" is never a severity
})

test_that("quotes from two-column PDFs are recognised; invented or shuffled ones are not", {
  left  <- "A Pearson correlation coefficient was used to study whether a linear correlation existed between glucose and insulin"
  right <- c("Table 3", "mean 31.7", "SD 25.4", "phase II", "F = 2.6", "p = 0.08", "n = 54", "Tukey", "CLIA", "CMIA")
  lw <- strsplit(left, " ")[[1]]
  interleaved <- paste(c(rbind(lw, rep(right, length.out = length(lw)))), collapse = " ")   # columns read across
  expect_false(.quote_in(left, interleaved))
  expect_true(method_quote_found(left, interleaved))
  expect_false(method_quote_found("The insulin level was measured continuously for twelve hours using a validated clamp technique", interleaved))
  expect_false(method_quote_found(paste(rev(lw), collapse = " "), interleaved))
  expect_false(method_quote_found("linear correlation existed", interleaved))        # short quotes must match exactly
})

# ---- the audit ---------------------------------------------------------------------------------
test_that("one source is audited with an adversarial pass, and the record is complete and traceable", {
  calls <- script_auditor()
  cae <- method_audit_source(m_store(), CFG, "EVD-000001", "deepseek", "k", mctx = mctx_fake())
  a <- cae$method_audits[["EVD-000001"]]
  expect_true(a$complete); expect_equal(a$material$access, "full_text_open_access"); expect_gt(a$material$chars, 500)
  expect_equal(calls$audit, 1L); expect_equal(calls$adv, 1L)
  expect_equal(a$overall$assessment, "INADEQUATE_FOR_CLAIM"); expect_equal(a$decisive_test, "Randomised crossover with C-peptide and a mixed model")
  expect_length(a$finding_ids, 6)                                   # 5 valid first-pass + 1 adversarial
  f <- method_findings_for(cae, "EVD-000001")
  expect_equal(f[[1]]$severity, "CRITICAL")                         # most severe first
  expect_true(any(vapply(f, function(x) identical(x$phase, "adversarial"), logical(1))))
  expect_equal(vapply(a$claim_implications, `[[`, "", "claim_id"), "CLM-000001")     # unknown claim dropped
  expect_equal(sum(vapply(cae$usage, function(u) u$call_type %in% c("methodology audit", "adversarial audit"), logical(1))), 2L)
  p <- calls$prompts[[1]]
  expect_match(p[[1]]$content, "SAMPLING_POWER"); expect_match(p[[1]]$content, "biologically constant")
  expect_match(p[[1]]$content, "MUST give 'quote'"); expect_match(p[[2]]$content, "open-access FULL TEXT")
  expect_match(p[[2]]$content, "\\[CLM-000001\\] \\(cited AGAINST\\)")
})

test_that("an unchanged source is not re-audited; failures leave honest records", {
  calls <- script_auditor()
  cae <- method_audit_source(m_store(), CFG, "EVD-000001", "deepseek", "k", mctx = mctx_fake())
  cae <- method_audit_source(cae, CFG, "EVD-000001", "deepseek", "k", mctx = mctx_fake())
  expect_equal(calls$audit, 1L)                                     # same material: cached
  bad <- script_auditor(fail_audit = TRUE)
  c2 <- method_audit_source(m_store(), CFG, "EVD-000001", "deepseek", "k", mctx = mctx_fake())
  expect_null(c2$method_audits[["EVD-000001"]]); expect_true(any(grepl("Methodology audit of EVD-000001 failed", c2$notes)))
  half <- script_auditor(fail_adv = TRUE)
  c3 <- method_audit_source(m_store(), CFG, "EVD-000001", "deepseek", "k", mctx = mctx_fake())
  expect_true(c3$method_audits[["EVD-000001"]]$complete); expect_false(c3$method_audits[["EVD-000001"]]$adversarial_ok)
  expect_true(any(grepl("Adversarial pass for EVD-000001 failed", c3$notes)))
  none <- script_auditor()
  c4 <- method_audit_source(m_store(), CFG, "EVD-000003", "deepseek", "k", mctx = mctx_fake())
  expect_equal(c4$method_audits[["EVD-000003"]]$overall$assessment, "CANNOT_ASSESS"); expect_equal(none$audit, 0L)   # no text: no call
})

test_that("the whole audit runs over the chosen sources, and says when none qualify", {
  calls <- script_auditor(); seen <- character(0)
  cae <- cae_method_audit(m_store(), CFG, "deepseek", "k", mctx = mctx_fake(), max_sources = 2,
                          progress = function(m) seen <<- c(seen, m))
  expect_length(cae$method_audits, 2); expect_length(seen, 2); expect_false(is.null(cae$method_audited_at))
  ms <- method_summary(cae); expect_equal(ms$sources, 2L); expect_gt(as.integer(ms$by_severity[["MAJOR"]]), 0)
  empty <- cae_method_audit(.cae_configure(cae_new(), TRUE, TRUE), CFG, "deepseek", "k", mctx = mctx_fake())
  expect_true(any(grepl("no source qualified", empty$notes)))
})

test_that("an attached document is matched to its source by title", {
  cae <- m_store()
  doc <- "Original Article. CORRELATION BETWEEN INSULIN SECRETION AND VARYING QUANTITY OF FOOD. Shraddha Badgujar, J V Dixit. Abstract..."
  expect_equal(method_match_attachment(cae, doc), "EVD-000003")
  expect_equal(method_match_attachment(cae, "A paper about something else entirely, such as volcanoes."), "")
})

test_that("the Claims page runs the audit with an attached text, and shows it (testServer)", {
  e <- load_app_env()
  orig <- get("llm_json", envir = e)
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    parsed <- if (grepl("ADVERSARIALLY", messages[[1]]$content)) ADV_REPLY else AUDIT_REPLY
    list(ok = TRUE, parsed = parsed, provider = provider_id, model = "m", usage = list()) }, envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    session$setInputs(active_providers = c("deepseek"), mth_provider = "deepseek", mth_model = "deepseek-chat", mth_max = 3, language = "")
    rv$cae <- m_store()
    rv$mth_attachments <- list(list(name = "study.pdf", evidence_id = "EVD-000003",
                                    text = "Twelve adults. No power calculation was performed. Pearson correlation only."))
    session$setInputs(mth_run = 1)
    expect_true("EVD-000003" %in% names(rv$cae$method_audits))
    expect_equal(rv$cae$method_audits[["EVD-000003"]]$material$access, "full_text_uploaded")
    expect_match(paste(as.character(output$mth_view$html)), "Methodology|source\\(s\\) audited")
    expect_match(paste(as.character(output$mth_view$html)), "Decisive test")
  })
})

# ---- fixes from the first real methodology audit (2026-12-14) -----------------------------------
test_that("a one-line summary is not audited; a real abstract is", {
  cae <- m_store()
  e <- cae$evidence[["EVD-000002"]]
  e$abstract <- "A short one-line summary of the trial."; e$abstract_from <- "semantic_scholar summary"
  m <- method_material(mctx_fake(), e)
  expect_equal(m$access, "none"); expect_match(m$note, "one-line summary")
  e$abstract <- strrep("A real abstract sentence about methods and results. ", 15); e$abstract_from <- "crossref"
  expect_equal(method_material(mctx_fake(), e)$access, "abstract")
  calls <- script_auditor()
  cae$evidence[["EVD-000002"]]$abstract <- "Too short."
  out <- method_audit_source(cae, CFG, "EVD-000002", "deepseek", "k", mctx = mctx_fake())
  expect_equal(calls$audit, 0L); expect_equal(out$method_audits[["EVD-000002"]]$overall$assessment, "CANNOT_ASSESS")
})

test_that("Europe PMC gets a longer timeout than the bibliographic databases", {
  seen <- list()
  f <- function(url, query = list(), headers = list(), timeout = 10) { seen[[length(seen) + 1]] <<- list(url = url, timeout = timeout)
    list(status = 404L, body = NULL) }
  ctx <- source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = f, cache_dir = tempfile(), sleep = function(s) NULL)
  .epmc_lookup(list(src = ctx), "10.1/x"); cr_by_doi(ctx, "10.1/x")
  expect_equal(seen[[1]]$timeout, 25); expect_equal(seen[[2]]$timeout, 10)
})

test_that("the audit prompt caps information-gap findings for abstract-only material", {
  m <- build_method_audit_messages(m_store()$evidence[["EVD-000002"]], list(), list(access = "abstract", text = "x"))
  expect_match(m[[1]]$content, "at most five INSUFFICIENT_INFORMATION")
})

# ---- design-conflict fixes (2026-12-14) -----------------------------------------------------------
test_that("a different auditor or changed claims re-audit; the old findings are replaced, not left behind", {
  calls <- script_auditor()
  cae <- method_audit_source(m_store(), CFG, "EVD-000001", "deepseek", "k", model = "deepseek-chat", mctx = mctx_fake())
  n1 <- length(cae$method_findings)
  cae <- method_audit_source(cae, CFG, "EVD-000001", "deepseek", "k", model = "deepseek-reasoner", mctx = mctx_fake())
  expect_equal(calls$audit, 2L)                                        # another auditor: audited again
  expect_length(cae$method_findings, n1)                               # ... and the first audit's findings are gone
  expect_true(all(cae$method_audits[["EVD-000001"]]$finding_ids %in% names(cae$method_findings)))
  cae$claims[["CLM-000002"]]$current_text <- "Larger meals raise insulin AND C-peptide in healthy adults"
  cae <- method_audit_source(cae, CFG, "EVD-000001", "deepseek", "k", model = "deepseek-reasoner", mctx = mctx_fake())
  expect_equal(calls$audit, 3L)                                        # the claim changed: audited again
  expect_equal(method_summary(cae)$sources, 1L)
  expect_equal(sum(method_summary(cae)$by_severity), length(cae$method_findings))
})

test_that("with online lookups off, nothing is fetched and the audit says so", {
  log <- new.env(); tlog <- new.env()
  mctx <- method_context(source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = m_fetch(log),
                                        cache_dir = tempfile(), sleep = function(s) NULL), fetch_text = m_text(tlog), online = FALSE)
  cae <- m_store()
  m1 <- method_material(mctx, cae$evidence[["EVD-000001"]])           # open access, but we may not look
  expect_equal(m1$access, "none"); expect_match(m1$note, "Online lookups are off")
  m2 <- method_material(mctx, cae$evidence[["EVD-000002"]])           # the abstract on record is still read
  expect_equal(m2$access, "abstract")
  expect_length(log$urls, 0); expect_equal(tlog$n, 0L)
  calls <- script_auditor()
  out <- cae_method_audit(cae, CFG, "deepseek", "k", online = FALSE, max_sources = 2,
                          mctx = NULL)                                 # the default context honours the switch too
  expect_false(any(vapply(out$method_audits, function(a) identical(a$material$access, "full_text_open_access"), logical(1))))
})

test_that("audits of sources later merged or withdrawn drop out of the counts", {
  calls <- script_auditor()
  cae <- cae_method_audit(m_store(), CFG, "deepseek", "k", mctx = mctx_fake(), max_sources = 2)
  expect_equal(method_summary(cae)$sources, 2L)
  cae$evidence[["EVD-000002"]]$withdrawn <- TRUE
  expect_equal(method_summary(cae)$sources, 1L)
  expect_equal(names(method_audits_active(cae)), "EVD-000001")
  expect_equal(sum(method_summary(cae)$by_severity), length(cae$method_audits[["EVD-000001"]]$finding_ids))
})

test_that("the Claims page: re-assigning an attachment sticks, and loading a session clears attachments (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    rv$cae <- m_store()
    rv$mth_attachments <- list(list(name = "a.pdf", evidence_id = "EVD-000003", text = "x"))
    session$flushReact()
    rv$mth_attachments <- c(rv$mth_attachments, list(list(name = "b.pdf", evidence_id = "", text = "y")))
    session$flushReact()
    session$setInputs(mth_att_2 = "EVD-000001")                        # a newly added attachment's picker
    expect_equal(rv$mth_attachments[[2]]$evidence_id, "EVD-000001")
    expect_equal(rv$mth_attachments[[1]]$evidence_id, "EVD-000003")
  })
})
