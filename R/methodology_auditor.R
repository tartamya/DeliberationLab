# =============================================================================
# methodology_auditor.R -- Methodology Auditor, step 1: the audit stage
# -----------------------------------------------------------------------------
# Asks of each important source: is the research design and analysis adequate
# to support the claim it is cited for? (The Source Auditor and the step-3
# source checks ask a different question: is the source real and accurately
# represented?)
#
# For each of the most consequential sources (default 5):
#   1. MATERIAL -- the best text legitimately available: a document the user
#      attached (e.g. the study under debate), else open-access full text from
#      Europe PMC (only if marked open access; never stored), else the abstract.
#      Every finding records which, so the report says what was read.
#   2. AUDIT -- one structured call over seven dimensions (design, sampling and
#      power, measurement, controls and confounding, statistics, interpretation,
#      reproducibility).
#   3. ADVERSARIAL PASS -- a second call that assumes the conclusion may be wrong
#      and asks what could explain the result.
#   4. CHECKS (code) -- a DEMONSTRATED_DEFECT must quote the material, and the
#      quote must really be there, else it becomes a POTENTIAL_WEAKNESS;
#      INSUFFICIENT_INFORMATION is never a negative judgement; NO_MAJOR_DEFECT
#      is informational only and never proof of correctness.
#
# The auditor never decides a claim's status (the claim adjudicator does), and
# step 1 does not yet feed its findings into the rules -- that is step 2.
# =============================================================================

METHOD_DIMENSIONS <- c("RESEARCH_DESIGN", "SAMPLING_POWER", "MEASUREMENT", "CONTROLS_CONFOUNDING",
                       "STATISTICS", "INTERPRETATION", "REPRODUCIBILITY")
METHOD_SEVERITIES <- c("CRITICAL", "MAJOR", "MODERATE", "MINOR", "INFORMATIONAL")
METHOD_FINDING_TYPES <- c("DEMONSTRATED_DEFECT", "POTENTIAL_WEAKNESS", "INSUFFICIENT_INFORMATION",
                          "NO_MAJOR_DEFECT_IDENTIFIED")
METHOD_ASSESSMENTS <- c("ADEQUATE", "ADEQUATE_WITH_RESERVATIONS", "INADEQUATE_FOR_CLAIM", "CANNOT_ASSESS")
METHOD_MAX_SOURCES <- 5L
METHOD_MATERIAL_CHARS <- 40000L
METHOD_MAX_TOKENS <- 8000L
# Below this there is nothing to audit: a one-line summary (Semantic Scholar's
# TLDR) is not an abstract. The first real run "audited" two such sentences.
METHOD_MIN_MATERIAL_CHARS <- 600L
.METHOD_SKIP_SECTIONS <- "reference|acknowledg|funding|conflict|competing|contributor|supplement|data availability|associated data|author information|abbreviation"

# ---- material ---------------------------------------------------------------------

# Plain-text GET for full texts (XML). Never cached: full texts stay with their
# publishers; only short quotes in findings are kept.
.method_fetch_text <- function(url, timeout = 20) {
  if (identical(Sys.getenv("DELIB_SOURCE_OFFLINE"), "1")) return(list(status = 0L, text = NULL, error = "offline (test mode)"))
  req <- httr2::req_timeout(httr2::req_error(httr2::req_user_agent(httr2::request(url), .SRC_UA),
                                             is_error = function(resp) FALSE), timeout)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  if (inherits(resp, "error")) return(list(status = 0L, text = NULL, error = conditionMessage(resp)))
  st <- httr2::resp_status(resp)
  list(status = st, text = if (st == 200) httr2::resp_body_string(resp) else NULL)
}

#' Context for an audit: the source-check context (cached JSON lookups) plus
#' the full-text fetcher. Both injectable for tests.
method_context <- function(src_ctx = source_context(), fetch_text = .method_fetch_text, online = TRUE) {
  list(src = src_ctx, fetch_text = fetch_text, online = isTRUE(online))
}

# Europe PMC: is this DOI in PMC, and open access? (JSON, cached via .src_get.)
.epmc_lookup <- function(mctx, doi) {
  res <- .src_get(mctx$src, "europepmc", "https://www.ebi.ac.uk/europepmc/webservices/rest/search",
                  list(query = sprintf('DOI:"%s"', doi), format = "json", resultType = "lite"))
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  r <- res$body$resultList$result %||% list()
  if (!length(r)) return(NULL)
  list(pmcid = .cae_str(r[[1]]$pmcid), open_access = identical(.cae_str(r[[1]]$isOpenAccess), "Y"),
       title = .cae_str(r[[1]]$title))
}

#' JATS full-text XML -> plain text: abstract first, then the body sections,
#' without references, acknowledgements, funding and the like.
jats_to_text <- function(xml_text) {
  doc <- tryCatch(xml2::read_xml(xml_text), error = function(e) NULL)
  if (is.null(doc)) return("")
  xml2::xml_ns_strip(doc)
  txt <- function(n) trimws(gsub("\\s+", " ", xml2::xml_text(n)))
  abs <- paste(vapply(xml2::xml_find_all(doc, "//front//abstract"), txt, ""), collapse = " ")
  secs <- xml2::xml_find_all(doc, "//body/sec")
  parts <- vapply(secs, function(s) {
    title <- txt(xml2::xml_find_first(s, "./title"))
    if (grepl(.METHOD_SKIP_SECTIONS, tolower(title))) return("")
    paste0("## ", title, "\n", txt(s))
  }, "")
  paste(c(if (nzchar(abs)) paste0("## Abstract\n", abs), parts[nzchar(parts)]), collapse = "\n\n")
}

#' Keep a long text within budget, favouring the abstract and the methods,
#' results and statistics over everything else.
method_trim <- function(text, limit = METHOD_MATERIAL_CHARS) {
  if (nchar(text) <= limit) return(text)
  low <- tolower(text)
  m <- regexpr("(materials? and methods|methods|methodology|study design|statistical analysis)", low)
  head_part <- substr(text, 1, 3000)
  if (m > 3000) paste0(head_part, "\n[...]\n", substr(text, m, m + limit - 3100)) else substr(text, 1, limit)
}

#' The best text available for one evidence record.
#' @return list(text, access = full_text_uploaded | full_text_open_access | abstract | none, source, note)
method_material <- function(mctx, e, attachments = list()) {
  att <- Filter(function(a) identical(a$evidence_id, e$evidence_id), attachments)
  if (length(att)) return(list(text = method_trim(att[[1]]$text), access = "full_text_uploaded",
                               source = paste("uploaded document:", att[[1]]$name)))
  doi <- e$resolved_doi %||% e$doi %||% ""
  note <- NULL
  online <- !identical(mctx$online, FALSE)
  # Settings -> "Check cited sources" off means nothing is looked up online --
  # the audit then reads attached texts and abstracts already on record only.
  if (!online) note <- "Online lookups are off (Settings, Source checks): only attached texts and abstracts already on record are read."
  if (online && nzchar(doi)) {
    lk <- .epmc_lookup(mctx, doi)
    if (.is_error(lk)) note <- paste0("Europe PMC could not be reached (", lk$error, ").")
    else if (!is.null(lk) && lk$open_access && nzchar(lk$pmcid)) {
      ft <- mctx$fetch_text(sprintf("https://www.ebi.ac.uk/europepmc/webservices/rest/%s/fullTextXML", lk$pmcid))
      if (identical(ft$status, 200L) && nzchar(ft$text %||% "")) {
        body <- jats_to_text(ft$text)
        if (nchar(body) > 500) return(list(text = method_trim(body), access = "full_text_open_access",
                                           source = paste0("open-access full text, Europe PMC ", lk$pmcid)))
      }
      note <- paste0("The open-access full text (", lk$pmcid, ") could not be retrieved.")
    } else if (!is.null(lk)) note <- "Not open access: only the abstract can be read."
  }
  ab <- .cae_str(e$abstract); from <- e$abstract_from %||% ""
  if (online && nchar(ab) < METHOD_MIN_MATERIAL_CHARS) {
    x <- tryCatch(source_abstract(mctx$src, e), error = function(err) NULL)
    if (is.list(x) && !isTRUE(x$failed) && !is.null(x$text) && nchar(x$text) > nchar(ab)) { ab <- x$text; from <- x$from %||% "" }
  }
  summary_only <- grepl("summary", from, fixed = TRUE)
  if (nchar(ab) >= METHOD_MIN_MATERIAL_CHARS && !summary_only)
    return(list(text = ab, access = "abstract", source = "abstract only", note = note))
  list(text = "", access = "none", source = "no text available",
       note = paste(c(note, if (nzchar(ab)) "Only a one-line summary was available -- too little to audit."), collapse = " "))
}

# ---- choosing what to audit ----------------------------------------------------------

#' The most consequential sources: linked to critical / material in-scope
#' claims, graded strong by the judge, or attached by the user. Sources shown
#' not to exist are skipped unless the user attached their text.
method_select_sources <- function(cae, attachments = list(), max_sources = METHOD_MAX_SOURCES) {
  attached <- vapply(attachments, function(a) a$evidence_id %||% "", "")
  scope <- names(cae_in_scope(cae))
  score <- vapply(cae$evidence %||% list(), function(e) {
    if (!.evidence_active(e)) return(-Inf)
    has_att <- e$evidence_id %in% attached
    if (!has_att && (e$verification_status %||% "") %in% c("NOT_FOUND", "MISMATCH")) return(-Inf)
    cl <- intersect(c(e$supporting_claim_ids, e$opposing_claim_ids), scope)
    if (!length(cl) && !has_att) return(-Inf)
    crit <- vapply(cl, function(i) identical(cae$claims[[i]]$criticality, "CRITICAL"), logical(1))
    3 * sum(crit) + sum(!crit) + 2 * ((e$overall_grade %||% "") %in% c("STRONG", "MODERATE")) + 5 * has_att
  }, numeric(1))
  ids <- names(score)[is.finite(score)]
  head(ids[order(-score[ids])], max_sources)
}

# ---- checks on the auditor's reply -----------------------------------------------------

#' Is a quote really in the material? Exact (after normalising case, spacing and
#' punctuation), or -- for text extracted from PDFs, where line breaks split and
#' join words ("BETWEENINSULIN") -- at least 80% of the quote's 5-word runs occur
#' in the material. A quote of under 8 words must match exactly.
method_quote_found <- function(quote, material) {
  if (.quote_in(quote, material)) return(TRUE)
  q <- strsplit(trimws(.norm_quote(quote)), " ")[[1]]; q <- q[nzchar(q)]
  if (length(q) < 8) return(FALSE)
  m <- paste0(" ", trimws(.norm_quote(material)), " ")
  sh <- vapply(seq_len(length(q) - 4), function(i) paste(q[i:(i + 4)], collapse = " "), "")
  if (mean(vapply(sh, function(x) grepl(paste0(" ", x, " "), m, fixed = TRUE), logical(1))) >= 0.8) return(TRUE)
  .quote_in_order(q, strsplit(trimws(.norm_quote(material)), " ")[[1]])
}

# Two-column PDFs: the extractor reads across both columns, so a real sentence
# arrives interleaved with fragments of its neighbour (the insulin study did
# exactly this). Accept a quote whose words occur IN ORDER within a short
# stretch -- at most three times its own length -- with 90% of its words found.
# An invented sentence's words do not line up like that.
.quote_in_order <- function(q, mt) {
  n <- length(q); span <- 3L * n + 10L
  starts <- unique(unlist(lapply(q[1:min(3, n)], function(w) which(mt == w))))
  for (s in starts) {
    pos <- s; hit <- 0L; lim <- min(length(mt), s + span)
    for (w in q) {
      nx <- which(mt[pos:lim] == w)
      if (length(nx)) { pos <- pos + nx[1]; hit <- hit + 1L; if (pos > lim) break }
    }
    if (hit / n >= 0.9) return(TRUE)
  }
  FALSE
}

# Validate one finding against the vocabularies and the material. A defect
# called DEMONSTRATED must quote the material, verbatim.
.method_finding <- function(f, e, claim_ids, material, phase) {
  dim <- .cae_vocab(f$dimension, METHOD_DIMENSIONS)
  desc <- .cae_str(f$description)
  if (is.na(dim) || !nzchar(desc)) return(NULL)
  type <- .cae_vocab(f$finding_type, METHOD_FINDING_TYPES, "POTENTIAL_WEAKNESS")
  sev <- .cae_vocab(f$severity, METHOD_SEVERITIES, "MINOR")
  quote <- .cae_str(f$quote)
  note <- NULL
  found <- nzchar(quote) && method_quote_found(quote, material)
  if (identical(type, "DEMONSTRATED_DEFECT") && !found) {
    type <- "POTENTIAL_WEAKNESS"
    note <- "Called a demonstrated defect, but without a quote found in the material; recorded as a potential weakness."
  }
  missing <- .cae_str(f$missing_information)
  if (identical(type, "INSUFFICIENT_INFORMATION") && !nzchar(missing)) missing <- desc
  if (identical(type, "NO_MAJOR_DEFECT_IDENTIFIED")) sev <- "INFORMATIONAL"
  cid <- .cae_str(f$claim_id); if (!cid %in% claim_ids) cid <- NA_character_
  conf <- suppressWarnings(as.numeric(.cae_str(f$confidence))); if (is.na(conf)) conf <- NA_real_ else conf <- max(0, min(1, conf))
  list(evidence_id = e$evidence_id, claim_id = cid, audit_dimension = dim, finding_description = desc,
       supporting_material = if (found) quote else "", claimed_quote = quote, severity = sev, confidence = conf,
       finding_type = type, missing_information = missing, recommended_action = .cae_str(f$recommended_action),
       phase = phase, note = note)
}

# ---- the audit -------------------------------------------------------------------------

#' Audit one evidence record: material, audit call, adversarial call, checks.
#' @return the cae store with cae$method_audits[[evidence_id]] and new MTH- findings
method_audit_source <- function(cae, cfg, eid, provider_id, api_key, model = NULL, fallbacks = list(),
                                mctx = method_context(), attachments = list(), language = "") {
  e <- cae$evidence[[eid]]
  claim_ids <- c(e$supporting_claim_ids, e$opposing_claim_ids)
  claims <- lapply(claim_ids, function(i) list(id = i, text = cae$claims[[i]]$current_text,
                                               direction = if (i %in% e$supporting_claim_ids) "cited FOR" else "cited AGAINST"))
  mat <- method_material(mctx, e, attachments)
  hash <- if (nzchar(mat$text)) digest::digest(list(mat$text, vapply(claims, function(x) paste(x$id, x$text, x$direction), ""),
                                                   provider_id, model %||% "")) else ""
  prev <- cae$method_audits[[eid]]
  if (!is.null(prev) && nzchar(hash) && identical(prev$material$hash, hash) && isTRUE(prev$complete)) return(cae)  # unchanged
  if (!is.null(prev)) cae$method_findings[prev$finding_ids %||% character(0)] <- NULL   # superseded by this audit
  rec <- list(evidence_id = eid, source_title = e$source_title,
              material = list(access = mat$access, source = mat$source, chars = nchar(mat$text), hash = hash, note = mat$note),
              finding_ids = character(0), audited_at = Sys.time(), complete = FALSE)
  if (identical(mat$access, "none")) {
    rec$overall <- list(assessment = "CANNOT_ASSESS", summary = "No text of this source could be obtained; nothing was audited.")
    rec$complete <- TRUE
    cae$method_audits[[eid]] <- rec
    return(cae)
  }
  call <- function(msgs, type) {
    r <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = METHOD_MAX_TOKENS, temperature = 0.1,
                  use_cache = FALSE, fallbacks = fallbacks, model = model)
    cae$usage[[length(cae$usage) + 1]] <<- list(call_type = type, round = NA, provider = r$provider %||% provider_id,
                                                model = r$model, usage = r$usage, cached = isTRUE(r$cached))
    r
  }
  a1 <- call(build_method_audit_messages(e, claims, mat, language), "methodology audit")
  if (!isTRUE(a1$ok) || is.null(a1$parsed)) {
    cae$notes <- c(cae$notes, sprintf("Methodology audit of %s failed (%s).", eid, substr(a1$error %||% "no parseable reply", 1, 160)))
    return(cae)
  }
  p <- a1$parsed
  a2 <- call(build_method_adversarial_messages(e, claims, mat, p, language), "adversarial audit")
  findings <- c(lapply(p$findings %||% list(), .method_finding, e = e, claim_ids = claim_ids, material = mat$text, phase = "audit"),
                if (isTRUE(a2$ok)) lapply(a2$parsed$alternative_explanations %||% list(), .method_finding, e = e,
                                          claim_ids = claim_ids, material = mat$text, phase = "adversarial"))
  findings <- Filter(Negate(is.null), findings)
  for (f in findings) {
    cae <- .cae_add(cae, "method_findings", "MTH", c(f, list(created_at = Sys.time())), "finding_id")
    rec$finding_ids <- c(rec$finding_ids, cae$last_id)
  }
  st <- p$study %||% list()
  rec$study <- list(question = .cae_str(st$question), design = .cae_str(st$design), population = .cae_str(st$population),
                    sample = .cae_str(st$sample), measurements = .cae_str(st$measurements), statistics = .cae_str(st$statistics))
  rec$strengths <- .cae_chr(p$strengths)
  rec$overall <- list(assessment = .cae_vocab(p$overall$assessment, METHOD_ASSESSMENTS, "CANNOT_ASSESS"),
                      summary = .cae_str(p$overall$summary))
  rec$claim_implications <- Filter(function(x) x$claim_id %in% claim_ids,
                                   lapply(p$claim_implications %||% list(), function(x)
                                     list(claim_id = .cae_str(x$claim_id), implication = .cae_str(x$implication))))
  rec$decisive_test <- if (isTRUE(a2$ok)) .cae_str(a2$parsed$decisive_test) else ""
  rec$adversarial_ok <- isTRUE(a2$ok)
  if (!isTRUE(a2$ok)) cae$notes <- c(cae$notes, sprintf("Adversarial pass for %s failed (%s); the audit is kept without it.",
                                                        eid, substr(a2$error %||% "no parseable reply", 1, 160)))
  rec$auditor <- paste0(a1$provider %||% provider_id, " / ", a1$model %||% model %||% "default")
  rec$complete <- TRUE
  cae$method_audits[[eid]] <- rec
  cae
}

#' Audit the most consequential sources of an adjudicated debate.
cae_method_audit <- function(cae, cfg, provider_id, api_key, model = NULL, fallbacks = list(), attachments = list(),
                             max_sources = METHOD_MAX_SOURCES, mctx = NULL, language = "", progress = NULL, online = TRUE) {
  mctx <- mctx %||% method_context(source_context(mailto = cae$crossref_email %||% ""), online = online)
  ids <- method_select_sources(cae, attachments, max_sources)
  if (!length(ids)) { cae$notes <- unique(c(cae$notes, "Methodology audit: no source qualified (none linked to in-scope claims).")); return(cae) }
  for (k in seq_along(ids)) {
    if (is.function(progress)) progress(sprintf("Methodology audit: source %d of %d (%s)...", k, length(ids), ids[k]))
    cae <- tryCatch(method_audit_source(cae, cfg, ids[k], provider_id, api_key, model, fallbacks, mctx, attachments, language),
                    error = function(err) { cae$notes <- c(cae$notes, sprintf("Methodology audit of %s failed (%s).", ids[k], conditionMessage(err))); cae })
  }
  cae$method_audited_at <- Sys.time()
  cae
}

#' Findings of one audited source, most severe first.
method_findings_for <- function(cae, eid) {
  ids <- cae$method_audits[[eid]]$finding_ids %||% character(0)
  f <- unname(cae$method_findings[ids])
  f[order(match(vapply(f, `[[`, "", "severity"), METHOD_SEVERITIES), match(vapply(f, `[[`, "", "finding_type"), METHOD_FINDING_TYPES))]
}

#' Audits of sources still in play (a source merged into another, withdrawn or
#' superseded after its audit drops out of the counts and the view).
method_audits_active <- function(cae)
  Filter(function(a) !is.null(cae$evidence[[a$evidence_id]]) && .evidence_active(cae$evidence[[a$evidence_id]]),
         cae$method_audits %||% list())

#' Counts by severity / type for the summary.
method_summary <- function(cae) {
  au <- method_audits_active(cae)
  f <- unname((cae$method_findings %||% list())[unlist(lapply(au, `[[`, "finding_ids"))])
  list(sources = length(au),
       by_severity = table(factor(vapply(f, `[[`, "", "severity"), levels = METHOD_SEVERITIES)),
       by_type = table(factor(vapply(f, `[[`, "", "finding_type"), levels = METHOD_FINDING_TYPES)),
       access = table(factor(vapply(au, function(a) a$material$access, ""),
                             levels = c("full_text_uploaded", "full_text_open_access", "abstract", "none"))))
}

#' Which attached document is which source? Best title match, or "" if none.
method_match_attachment <- function(cae, text) {
  head_txt <- substr(text, 1, 2500)
  best <- ""; best_s <- 0
  for (e in Filter(.evidence_active, cae$evidence %||% list())) {
    cand <- c(e$source_title, e$matched_record$title %||% "")
    s <- max(vapply(cand[nzchar(cand)], function(t) {
      tt <- unique(.title_tokens(t)); if (length(tt) < 3) return(0)
      length(intersect(tt, unique(.title_tokens(head_txt)))) / length(tt) }, numeric(1)), 0)
    if (s > best_s) { best_s <- s; best <- e$evidence_id }
  }
  if (best_s >= 0.6) best else ""
}

#' Rough cost of auditing n sources.
method_estimate <- function(cfg, provider_id, model = NULL, n = METHOD_MAX_SOURCES, chars_each = 20000) {
  m <- model %||% meta_default_model(cfg, provider_id)
  p <- cfg$pricing$models[[m %||% ""]] %||% cfg$pricing[["_default"]] %||% list(input = 1, output = 3)
  tin <- n * 2 * (chars_each / 4 + 1500); tout <- n * 2 * 2500
  usd <- (tin * as.numeric(p$input %||% 1) + tout * as.numeric(p$output %||% 3)) / 1e6
  list(calls = 2 * n, low = round(usd * 0.6, 2), high = round(usd * 1.8, 2), model = m)
}
