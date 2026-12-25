# =============================================================================
# evidence_grader.R -- Claim Adjudication Engine (CAE), part 2 of 3
# -----------------------------------------------------------------------------
# Evidence as RECORDS: every source a debater cites gets a persistent id
# (EVD-000001 ...), is linked to the claims it supports or opposes, and carries
# its verification status. Two rules from the specification shape everything:
#
#   * Never manufacture verification. A citation is NOT_VERIFIED until a real
#     check has been run on it. (Step 1 runs none; step 3 adds link/DOI checks
#     and, where Perplexity has a key, a check that the source says what was
#     claimed.) A model "remembering" a study is not verification.
#   * Evidence TYPE (what kind of source) and evidence QUALITY (how good it is
#     for THIS claim) are separate fields. A primary study can be weak; an
#     expert consensus can be authoritative for a guideline and indirect for a
#     mechanism.
#
# Pure functions on the cae store (see claim_registry.R).
# =============================================================================

EVIDENCE_TYPES <- c("PRIMARY_STUDY", "SYSTEMATIC_REVIEW", "META_ANALYSIS", "RCT",
                    "OBSERVATIONAL_STUDY", "MECHANISTIC_STUDY", "LABORATORY_STUDY", "ANIMAL_STUDY",
                    "EXPERT_CONSENSUS", "GOVERNMENT_REPORT", "THEORETICAL_ARGUMENT", "UNVERIFIED_SOURCE")
EVIDENCE_LEVELS <- c("E0", "E1", "E2", "E3", "E4", "E5")   # descriptive classes, not rankings
EVIDENCE_STRENGTHS <- c("NONE", "WEAK", "MODERATE", "STRONG")
# The six grading dimensions (spec 16), each scored 0-4 with a reason, or null = missing information.
EVIDENCE_DIMENSIONS <- c("source_reliability", "methodological_quality", "directness", "population_relevance",
                         "measurement_validity", "replication")
EVIDENCE_GRADES <- c("STRONG", "MODERATE", "LIMITED", "WEAK", "UNUSABLE")

# Descriptive evidence level from the type (spec 16.1). It says what KIND of
# design this is; whether that design fits the claim is the grader's job.
.evidence_level_for <- function(type) {
  switch(type %||% "",
         SYSTEMATIC_REVIEW = , META_ANALYSIS = "E1",
         RCT = "E2",
         OBSERVATIONAL_STUDY = , PRIMARY_STUDY = "E3",
         MECHANISTIC_STUDY = , LABORATORY_STUDY = , ANIMAL_STUDY = "E4",
         EXPERT_CONSENSUS = , GOVERNMENT_REPORT = , THEORETICAL_ARGUMENT = "E5",
         "E0")
}

.norm_doi <- function(x) {
  d <- tolower(.cae_str(x)); d <- sub("^https?://(dx\\.)?doi\\.org/", "", d); sub("^doi:\\s*", "", d)
}
# A DOI or URL is kept only if it looks like one -- the extractor is told never
# to invent them, and anything else is dropped rather than stored as fact.
.valid_doi <- function(d) grepl("^10\\.[0-9]{4,9}/\\S+$", d)
.valid_url <- function(u) grepl("^https?://[^ ]+\\.[^ ]+", u)

#' Register an evidence item (spec 17.1) and link it to claims. The same source
#' cited twice (same DOI, URL, or near-identical title) is ONE record with more
#' links -- citing a study again does not multiply the evidence (spec 36.3).
register_evidence <- function(cae, evidence_item, supports = character(0), opposes = character(0)) {
  title <- .cae_str(evidence_item$source_title)
  if (!nzchar(title)) stop("register_evidence: a source title or description is required")
  doi <- .norm_doi(evidence_item$doi); if (!.valid_doi(doi)) doi <- ""
  url <- .cae_str(evidence_item$source_url); if (!.valid_url(url)) url <- ""
  existing <- NULL
  # Only an ACTIVE record can absorb a new citation: folding a correct citation
  # into one that was withdrawn would make it vanish (review, 2026-12-14).
  for (e in Filter(.evidence_active, cae$evidence)) {
    if ((nzchar(doi) && identical(e$doi %||% "", doi)) || (nzchar(url) && identical(e$source_url %||% "", url)) ||
        .cae_jaccard(.cae_tokens(e$source_title), .cae_tokens(title)) >= 0.8) { existing <- e$evidence_id; break }
  }
  if (is.null(existing)) {
    type <- .cae_vocab(evidence_item$source_type, EVIDENCE_TYPES, "UNVERIFIED_SOURCE")
    yr <- suppressWarnings(as.integer(.cae_str(evidence_item$publication_year)))
    if (length(yr) && !is.na(yr) && (yr < 1800 || yr > 2100)) yr <- NA_integer_   # extractors write 0 for "unknown"
    rec <- list(source_title = title, source_type = type, source_url = if (nzchar(url)) url else NULL,
                doi = if (nzchar(doi)) doi else NULL, authors = .cae_chr(evidence_item$authors),
                publication_year = if (length(yr) && !is.na(yr)) yr else NA_integer_,
                source_verified = FALSE, verification_status = "NOT_VERIFIED", verification_method = NULL,
                evidence_level = .evidence_level_for(type), study_design = NULL, population = NULL,
                sample_size = NA_integer_, outcome_measured = NULL,
                supporting_claim_ids = character(0), opposing_claim_ids = character(0),
                extracted_finding = .cae_str(evidence_item$extracted_finding),
                cited_by = .cae_str(evidence_item$cited_by), round_cited = as.integer(evidence_item$round %||% NA),
                limitations = character(0), quality_dimensions = list(), overall_grade = NULL,
                independence_group = NULL, created_at = Sys.time())
    cae <- .cae_add(cae, "evidence", "EVD", rec, "evidence_id")
    existing <- cae$last_id
  }
  link_evidence(cae, existing, supports = supports, opposes = opposes)
}

#' Link an evidence record to claims, in both directions. Unknown claim ids are
#' ignored (and noted) -- an edge needs two real records.
link_evidence <- function(cae, evidence_id, supports = character(0), opposes = character(0)) {
  if (is.null(cae$evidence[[evidence_id]])) stop("link_evidence: unknown evidence ", evidence_id)
  bad <- setdiff(c(supports, opposes), names(cae$claims))
  if (length(bad)) cae$notes <- c(cae$notes, paste0("Evidence ", evidence_id, " link(s) to unknown claim(s) ignored: ",
                                                    paste(bad, collapse = ", ")))
  for (id in intersect(supports, names(cae$claims))) {
    cae$evidence[[evidence_id]]$supporting_claim_ids <- union(cae$evidence[[evidence_id]]$supporting_claim_ids, id)
    cae$claims[[id]]$supporting_evidence_ids <- union(cae$claims[[id]]$supporting_evidence_ids, evidence_id)
  }
  for (id in intersect(opposes, names(cae$claims))) {
    cae$evidence[[evidence_id]]$opposing_claim_ids <- union(cae$evidence[[evidence_id]]$opposing_claim_ids, id)
    cae$claims[[id]]$opposing_evidence_ids <- union(cae$claims[[id]]$opposing_evidence_ids, evidence_id)
  }
  cae$last_id <- evidence_id
  cae
}

#' Source validation (spec 17.2). Without a verification function the outcome
#' is recorded as NOT_VERIFIED -- honestly, never assumed. Step 3 supplies real
#' verification functions (link/DOI resolution; Perplexity source check). A
#' verification function takes the evidence record and returns
#' list(status = one of VERIFICATION_STATUSES, method = string).
validate_evidence_source <- function(cae, evidence_id, source_verification_function = NULL) {
  e <- cae$evidence[[evidence_id]]
  if (is.null(e)) stop("validate_evidence_source: unknown evidence ", evidence_id)
  out <- if (is.function(source_verification_function))
    tryCatch(source_verification_function(e), error = function(err) list(status = "NOT_VERIFIED",
             method = paste("verification failed:", conditionMessage(err)))) else
    list(status = "NOT_VERIFIED", method = "no verification available")
  st <- .cae_vocab(out$status, VERIFICATION_STATUSES, "NOT_VERIFIED")
  e$verification_status <- st
  e$source_verified <- st %in% c("VERIFIED", "FOUND")
  e$verification_method <- .cae_str(out$method)
  cae$evidence[[evidence_id]] <- e
  cae
}

#' Evidence coverage over the in-scope claims (spec 17.6), in percent.
calculate_evidence_coverage <- function(cae, level = cae$level %||% "standard") {
  cl <- cae_in_scope(cae, level)
  crit <- Filter(function(c) identical(c$criticality, "CRITICAL"), cl)
  pct <- function(k, n) if (n == 0) NA_real_ else round(100 * k / n)
  has_sup <- function(c) length(c$supporting_evidence_ids) > 0
  ev_ids <- unique(unlist(lapply(cl, function(c) c(c$supporting_evidence_ids, c$opposing_evidence_ids))))
  verified <- sum(vapply(ev_ids, function(i) isTRUE(cae$evidence[[i]]$source_verified), logical(1)))
  gaps <- sum(vapply(cl, function(c) {
    a <- if (!is.null(c$adjudication_id)) cae$adjudications[[c$adjudication_id]] else NULL
    length(a$evidence_assessment$evidence_gaps %||% character(0)) > 0 }, logical(1)))
  list(critical_with_support = pct(sum(vapply(crit, has_sup, logical(1))), length(crit)),
       opposing_examined = pct(sum(vapply(cl, function(c) {
         a <- if (!is.null(c$adjudication_id)) cae$adjudications[[c$adjudication_id]] else NULL
         !is.null(a$evidence_assessment$opposing_strength) }, logical(1))), length(cl)),
       sources_verified = pct(verified, length(ev_ids)),
       claims_with_gaps = pct(gaps, length(cl)))
}

# =============================================================================
# Step 3 -- checking sources against scholarly databases
# -----------------------------------------------------------------------------
# Layer A: does the cited source exist? Crossref (no key; the backbone),
#   Semantic Scholar (works without a key on a shared, throttled pool) and
#   OpenAlex (only with a key -- required since 13 Feb 2026). A model may
#   SUGGEST which paper a vague citation means; only a database record can make
#   it FOUND. Network failure is NOT_VERIFIED, never NOT_FOUND.
# Layer B: does the found source's abstract say what the debater claimed? The
#   judge must quote the abstract, and the code checks the quote is really there.
# All network access goes through ctx$fetch, so tests inject recorded replies;
# DELIB_SOURCE_OFFLINE=1 (set by the test helper) makes every lookup "offline".
# No email or personal data is sent; the Crossref contact email is used only
# if the user enters one in Settings.
# =============================================================================

SOURCE_STATUSES <- c("FOUND", "MISMATCH", "POSSIBLE_MATCH", "NOT_FOUND", "NOT_CHECKABLE", "NOT_VERIFIED")
VERIFICATION_STATUSES <- unique(c(SOURCE_STATUSES, "VERIFIED", "LINK_RESOLVES"))
FINDING_CHECKS <- c("SUPPORTED_BY_ABSTRACT", "CONTRADICTED_BY_ABSTRACT", "NOT_ADDRESSED", "CANNOT_TELL", "NO_ABSTRACT")
# Evidence that does not count: not found, or a real record that contradicts the citation.
.UNUSABLE_SOURCE <- c("NOT_FOUND", "MISMATCH")
.NON_SCHOLARLY_TYPES <- c("GOVERNMENT_REPORT", "EXPERT_CONSENSUS", "THEORETICAL_ARGUMENT")
.NON_SCHOLARLY_CUES <- "guideline|recommendation statement|report|website|web ?page|news|press release|white paper|policy|fact ?sheet|blog|book"
.SRC_UA <- "DeliberationLab/1.0 (claim adjudication)"
# Seconds between requests to a service, where it asks for more than the usual
# 1.1 s between searches -- for every request, lookups included.
.SRC_SPACING <- list(arxiv = 3.1)

#' Optional keys for the scholarly databases: environment first, then
#' .secrets/keys.txt (names `openalex`, `semantic_scholar`). Values are never logged.
# The app's own folder (APP_DIR in app.R), so keys and cache do not depend on
# the working directory R was started in (review, 2026-12-14).
.app_dir <- function() if (exists("APP_DIR", inherits = TRUE)) get("APP_DIR", inherits = TRUE) else "."
source_keys <- function(path = file.path(.app_dir(), ".secrets", "keys.txt")) {
  f <- if (file.exists(path)) tryCatch(read_keys_file(path), error = function(e) list()) else list()
  k <- function(env, name) { v <- Sys.getenv(env); if (nzchar(v)) v else as.character(f[[name]] %||% "") }
  list(openalex = k("OPENALEX_API_KEY", "openalex"), semantic_scholar = k("S2_API_KEY", "semantic_scholar"))
}
source_cache_dir <- function() Sys.getenv("DELIB_SOURCE_CACHE", file.path(.app_dir(), "cache", "sources"))

# The real network call. Returns list(status, body); status 0 = no connection.
.src_fetch <- function(url, query = list(), headers = list(), timeout = 10) {
  if (identical(Sys.getenv("DELIB_SOURCE_OFFLINE"), "1")) return(list(status = 0L, body = NULL, error = "offline (test mode)"))
  req <- httr2::request(url)
  if (length(query)) req <- do.call(httr2::req_url_query, c(list(req), query))
  req <- httr2::req_user_agent(req, .SRC_UA)
  if (length(headers)) req <- do.call(httr2::req_headers, c(list(req), headers))
  req <- httr2::req_timeout(httr2::req_error(req, is_error = function(resp) FALSE), timeout)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  if (inherits(resp, "error")) return(list(status = 0L, body = NULL, error = conditionMessage(resp)))
  st <- httr2::resp_status(resp)
  # arXiv answers in Atom XML: its text is passed on as body$xml, unparsed.
  ct <- tryCatch(httr2::resp_content_type(resp), error = function(e) "")
  body <- if (st != 200) NULL else if (grepl("xml", ct %||% "")) list(xml = httr2::resp_body_string(resp)) else
    tryCatch(jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE), error = function(e) NULL)
  list(status = st, body = body, error = if (st == 200 && is.null(body)) "reply did not parse" else NULL)
}

#' Is arXiv looked up? Settings > Source checks (on unless the user unticks it);
#' DELIB_ARXIV reaches the background jobs too.
source_arxiv_on <- function() !identical(Sys.getenv("DELIB_ARXIV"), "0")

#' A source-checking context: keys, the fetch function, the cache folder, and
#' mutable counters. Build one per adjudication.
source_context <- function(keys = source_keys(), mailto = "", fetch = .src_fetch, cache_dir = source_cache_dir(),
                           sleep = Sys.sleep, use_cache = TRUE, budget_secs = 180, arxiv = source_arxiv_on()) {
  st <- new.env(); st$last <- list(); st$requests <- 0L; st$cached <- 0L; st$failed <- 0L
  st$strikes <- list(); st$down <- character(0); st$started <- Sys.time()
  list(keys = keys, mailto = trimws(mailto %||% ""), fetch = fetch, cache_dir = cache_dir, sleep = sleep,
       use_cache = isTRUE(use_cache), state = st, budget_secs = budget_secs, arxiv = isTRUE(arxiv))
}
# Out of time for lookups? (First real run: an outage made 9 abstract fetches take 21 minutes.)
.src_out_of_time <- function(ctx) is.finite(ctx$budget_secs %||% Inf) &&
  as.numeric(difftime(Sys.time(), ctx$state$started, units = "secs")) > ctx$budget_secs

# A usable answer: 404 (no such record), or 200 with a body that parsed. A 200
# whose JSON did not parse is a failure -- retried, and never cached as "no
# record" (review, 2026-12-14).
.src_ok <- function(res) isTRUE(res$status == 404L) || (isTRUE(res$status == 200L) && !is.null(res$body))

# One GET with cache, politeness spacing (searches: one per ~1.1 s per service)
# and retries on 429 / 5xx / no connection. Only 200 and 404 are cached.
.src_get <- function(ctx, service, url, query = list(), search = FALSE) {
  key_q <- query[setdiff(names(query), c("api_key", "mailto"))]
  ck <- digest::digest(list(service, url, key_q))
  cf <- file.path(ctx$cache_dir, paste0(ck, ".rds"))
  if (ctx$use_cache && file.exists(cf)) {
    hit <- tryCatch(readRDS(cf), error = function(e) NULL)
    if (!is.null(hit)) { ctx$state$cached <- ctx$state$cached + 1L; return(hit) }
  }
  # A service that failed twice in a row (rate limit, outage) is skipped for the
  # rest of this run instead of being retried for every source.
  if (service %in% ctx$state$down) return(list(status = 0L, body = NULL, error = paste(service, "skipped after repeated failures")))
  if (.src_out_of_time(ctx)) return(list(status = 0L, body = NULL, error = "time limit for source checks reached"))
  headers <- list()
  if (identical(service, "s2") && nzchar(ctx$keys$semantic_scholar %||% "")) headers$`x-api-key` <- ctx$keys$semantic_scholar
  if (identical(service, "crossref") && nzchar(ctx$mailto)) query$mailto <- ctx$mailto
  res <- NULL
  for (attempt in 1:3) {
    # arXiv asks for one request every 3 seconds, lookups included.
    if (search || service %in% names(.SRC_SPACING)) {
      last <- ctx$state$last[[service]]
      gap <- .SRC_SPACING[[service]] %||% 1.1
      if (!is.null(last)) { wait <- gap - as.numeric(difftime(Sys.time(), last, units = "secs")); if (wait > 0) ctx$sleep(wait) }
      ctx$state$last[[service]] <- Sys.time()
    }
    ctx$state$requests <- ctx$state$requests + 1L
    # Europe PMC answers more slowly than the bibliographic databases (two
    # 10-second timeouts in the first real methodology audit).
    res <- tryCatch(ctx$fetch(url, query, headers, timeout = if (identical(service, "europepmc")) 25 else 10),
                    error = function(e) list(status = 0L, body = NULL, error = conditionMessage(e)))
    if (.src_ok(res)) break
    if (identical(res$error, "offline (test mode)")) break
    if (attempt < 3) ctx$sleep(c(2, 5)[attempt])
  }
  if (.src_ok(res)) {
    ctx$state$strikes[[service]] <- 0L
    if (ctx$use_cache) { dir.create(ctx$cache_dir, recursive = TRUE, showWarnings = FALSE)
                         try(saveRDS(res, cf), silent = TRUE) }
  } else {
    ctx$state$failed <- ctx$state$failed + 1L
    if (!identical(res$error, "offline (test mode)")) {
      ctx$state$strikes[[service]] <- (ctx$state$strikes[[service]] %||% 0L) + 1L
      if (ctx$state$strikes[[service]] >= 2L) ctx$state$down <- union(ctx$state$down, service)
    }
  }
  res
}

# ---- normalised records -----------------------------------------------------------
.html_unescape <- function(x) { for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&apos;", "'"), c("&amp;", "&")))
  x <- gsub(e[1], e[2], x, fixed = TRUE); x }
.strip_tags <- function(x) .html_unescape(trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", x %||% ""))))
.cr_record <- function(m) {
  yr <- tryCatch(as.integer(m$issued$`date-parts`[[1]][[1]]), error = function(e) NA_integer_)
  au <- vapply(m$author %||% list(), function(a) .cae_str(a$family %||% a$name), "")
  list(source = "crossref", doi = tolower(.cae_str(m$DOI)), title = .html_unescape(.cae_str(m$title)), authors = au[nzchar(au)],
       year = if (length(yr)) yr else NA_integer_, venue = .cae_str(m$`container-title`), type = .cae_str(m$type),
       abstract = .strip_tags(.cae_str(m$abstract)))
}
.s2_record <- function(p) {
  au <- vapply(p$authors %||% list(), function(a) .cae_str(a$name), "")
  list(source = "semantic_scholar", doi = tolower(.cae_str(p$externalIds$DOI)), title = .cae_str(p$title),
       authors = au[nzchar(au)], year = suppressWarnings(as.integer(.cae_str(p$year))), venue = .cae_str(p$venue),
       type = "journal-article", abstract = .cae_str(p$abstract), tldr = .cae_str(p$tldr$text), s2_id = .cae_str(p$paperId),
       arxiv_id = .cae_str(p$externalIds$ArXiv))
}
.oa_abstract <- function(inv) {
  if (!length(inv)) return("")
  pos <- unlist(lapply(names(inv), function(w) setNames(unlist(inv[[w]]), rep(w, length(inv[[w]])))))
  paste(names(sort(pos)), collapse = " ")
}
.oa_record <- function(w) {
  au <- vapply(w$authorships %||% list(), function(a) .cae_str(a$author$display_name), "")
  list(source = "openalex", doi = tolower(sub("^https?://doi.org/", "", .cae_str(w$doi))), title = .cae_str(w$display_name),
       authors = au[nzchar(au)], year = suppressWarnings(as.integer(.cae_str(w$publication_year))),
       venue = .cae_str(w$primary_location$source$display_name), type = .cae_str(w$type),
       abstract = .oa_abstract(w$abstract_inverted_index), openalex_id = .cae_str(w$id))
}

# ---- services (each returns records, NULL = no such record, or list(error=)) ------
.svc_failed <- function(res) !.src_ok(res)
cr_by_doi <- function(ctx, doi) {
  res <- .src_get(ctx, "crossref", paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = FALSE)))
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  if (res$status == 404L || is.null(res$body$message)) return(NULL)
  list(.cr_record(res$body$message))
}
cr_search <- function(ctx, q) {
  res <- .src_get(ctx, "crossref", "https://api.crossref.org/works",
                  list(query.bibliographic = q, rows = 5, select = "DOI,title,author,issued,container-title,abstract,type"), search = TRUE)
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  lapply(res$body$message$items %||% list(), .cr_record)
}
s2_match <- function(ctx, q) {
  res <- .src_get(ctx, "s2", "https://api.semanticscholar.org/graph/v1/paper/search/match",
                  list(query = q, fields = "title,year,authors,venue,abstract,tldr,externalIds"), search = TRUE)
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  if (res$status == 404L) return(NULL)
  lapply(res$body$data %||% list(), .s2_record)
}
s2_by_id <- function(ctx, id) {
  res <- .src_get(ctx, "s2", paste0("https://api.semanticscholar.org/graph/v1/paper/", id),
                  list(fields = "title,year,authors,venue,abstract,tldr,externalIds"))
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  if (res$status == 404L || is.null(res$body)) return(NULL)
  list(.s2_record(res$body))
}
s2_by_doi <- function(ctx, doi) {
  res <- .src_get(ctx, "s2", paste0("https://api.semanticscholar.org/graph/v1/paper/DOI:", doi),
                  list(fields = "title,year,authors,venue,abstract,tldr,externalIds"))
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  if (res$status == 404L || is.null(res$body)) return(NULL)
  list(.s2_record(res$body))
}
oa_search <- function(ctx, q) {
  if (!nzchar(ctx$keys$openalex %||% "")) return(NULL)
  res <- .src_get(ctx, "openalex", "https://api.openalex.org/works", list(search = q, per_page = 5, api_key = ctx$keys$openalex), search = TRUE)
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  lapply(res$body$results %||% list(), .oa_record)
}
oa_by_doi <- function(ctx, doi) {
  if (!nzchar(ctx$keys$openalex %||% "")) return(NULL)
  res <- .src_get(ctx, "openalex", paste0("https://api.openalex.org/works/doi:", doi), list(api_key = ctx$keys$openalex))
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  if (res$status == 404L || is.null(res$body)) return(NULL)
  list(.oa_record(res$body))
}
.is_error <- function(x) is.list(x) && identical(names(x), "error")   # a service failure marker, not a record list

# ---- arXiv (the user's choice, 2026-12-24) ------------------------------------------------
# Exact lookups of arXiv ids (and abstracts Semantic Scholar lacks for papers it
# knows by arXiv id), plus a topic search for the prior art of technical
# inventions. No key; one request every 3 seconds (.SRC_SPACING). Replies are
# Atom XML. An arXiv paper is a PREPRINT -- not peer reviewed -- unless arXiv
# lists its published version (a journal reference or a DOI).
ARXIV_API <- "https://export.arxiv.org/api/query"
.arxiv_bare_id <- function(x) sub("v[0-9]+$", "", sub("^.*arxiv\\.org/(abs|pdf)/", "", sub("\\.pdf$", "", x %||% "")))
.arxiv_records <- function(xml_text) {
  doc <- tryCatch(xml2::read_xml(xml_text %||% ""), error = function(e) NULL)
  if (is.null(doc)) return(list(error = "arXiv reply did not parse"))
  one <- function(node, name) { x <- xml2::xml_find_first(node, paste0("./*[local-name()='", name, "']"))
    if (inherits(x, "xml_missing")) "" else trimws(gsub("\\s+", " ", xml2::xml_text(x))) }
  entries <- xml2::xml_find_all(doc, "./*[local-name()='entry']")
  recs <- lapply(entries, function(en) {
    id <- one(en, "id")
    if (!nzchar(id) || grepl("api/errors", id, fixed = TRUE)) return(NULL)    # arXiv reports a bad id as an "entry"
    au <- xml2::xml_text(xml2::xml_find_all(en, "./*[local-name()='author']/*[local-name()='name']"))
    jref <- one(en, "journal_ref"); doi <- tolower(one(en, "doi"))
    yr <- suppressWarnings(as.integer(substr(one(en, "published"), 1, 4)))
    list(source = "arxiv", arxiv_id = .arxiv_bare_id(id), doi = doi, title = one(en, "title"), authors = trimws(au[nzchar(trimws(au))]),
         year = if (length(yr)) yr else NA_integer_, venue = if (nzchar(jref)) jref else "arXiv preprint",
         type = if (nzchar(jref) || nzchar(doi)) "journal-article" else "preprint", abstract = one(en, "summary"),
         preprint = !(nzchar(jref) || nzchar(doi)), published_as = if (nzchar(jref)) jref else if (nzchar(doi)) paste0("doi:", doi) else "",
         url = paste0("https://arxiv.org/abs/", .arxiv_bare_id(id)))
  })
  Filter(Negate(is.null), recs)
}
.arxiv_get <- function(ctx, query, search = FALSE) {
  res <- .src_get(ctx, "arxiv", ARXIV_API, query, search = search)
  if (.svc_failed(res)) return(list(error = res$error %||% paste("HTTP", res$status)))
  if (res$status == 404L || is.null(res$body$xml)) return(NULL)
  .arxiv_records(res$body$xml)
}
#' One arXiv paper by its id ("2301.01234", "hep-th/9901001"; a version is dropped).
arxiv_by_id <- function(ctx, id) {
  if (!isTRUE(ctx$arxiv) || !nzchar(id %||% "")) return(NULL)
  r <- .arxiv_get(ctx, list(id_list = .arxiv_bare_id(id), max_results = 1))
  if (.is_error(r) || !length(r)) r else r[1]
}
#' A topic search: every content word of the query must appear (up to five words).
arxiv_search <- function(ctx, q, n = 6) {
  if (!isTRUE(ctx$arxiv)) return(NULL)
  w <- utils::head(unique(gsub("[^a-z0-9-]", "", .title_tokens(q))), 5); w <- w[nchar(w) >= 3]
  if (!length(w)) return(list())
  .arxiv_get(ctx, list(search_query = paste0("all:", w, collapse = " AND "), max_results = n, sortBy = "relevance"), search = TRUE)
}
#' The arXiv id a citation carries -- "arXiv:2301.01234v2", an arxiv.org link, or
#' an arXiv DOI (10.48550/arXiv.2301.01234) -- or "".
arxiv_id_in <- function(...) {
  t <- paste(..., collapse = " ")
  pats <- c("(?i)10\\.48550/arxiv\\.([0-9]{4}\\.[0-9]{4,5})", "(?i)arxiv(?:\\.org/(?:abs|pdf)/|\\s*:\\s*|\\s+)([0-9]{4}\\.[0-9]{4,5})",
            "(?i)arxiv(?:\\.org/(?:abs|pdf)/|\\s*:\\s*)([a-z][a-z.-]+/[0-9]{7})")
  for (p in pats) { m <- regmatches(t, regexec(p, t, perl = TRUE))[[1]]; if (length(m) >= 2) return(m[2]) }
  ""
}

# ---- preprints --------------------------------------------------------------------------
# Not peer reviewed: shown as such, and never enough on its own where a source
# must be reliable (a critical claim's found source; a Root Cause "reliable
# fact"). Prior art is different: there a preprint counts in full.
.PREPRINT_DOI <- "^10\\.(48550/|1101/[0-9]|21203/rs|2139/ssrn|20944/preprints|31219/osf|31234/osf|26434/chemrxiv|36227/techrxiv)"
.PREPRINT_VENUE <- "arxiv|biorxiv|medrxiv|ssrn|research ?square|preprints\\.org|osf preprints|chemrxiv|techrxiv|psyarxiv|socarxiv|eartharxiv"
#' Is this database record a preprint without a known published version?
source_is_preprint <- function(r) {
  if (!is.list(r)) return(FALSE)
  if (!is.null(r$preprint)) return(isTRUE(r$preprint))
  doi <- tolower(r$doi %||% "")
  (r$type %||% "") %in% c("posted-content", "preprint") || grepl(.PREPRINT_DOI, doi) ||
    (!nzchar(doi) && grepl(.PREPRINT_VENUE, tolower(r$venue %||% "")))
}
source_preprint_label <- "preprint, not peer reviewed"

# ---- matching ---------------------------------------------------------------------------
.year_in <- function(txt) { y <- regmatches(txt, regexpr("\\b(19|20)[0-9]{2}\\b", txt)); if (length(y)) as.integer(y) else NA_integer_ }
.cited_year <- function(e) {
  y <- suppressWarnings(as.integer(e$publication_year %||% NA_integer_))
  if (!length(y) || is.na(y) || y < 1800 || y > 2100) .year_in(e$source_title %||% "") else y
}
.title_tokens <- function(x) { t <- setdiff(.cae_tokens(x), .CAE_STOP); t[!grepl("^(19|20)[0-9]{2}$", t)] }
#' How well a record's title matches the citation text, 0-1.
.title_sim <- function(cited, cand_title) {
  a <- unique(.title_tokens(cited)); b <- unique(.title_tokens(cand_title))
  if (!length(a) || !length(b)) return(0)
  jac <- length(intersect(a, b)) / length(union(a, b))
  # "All of the record's title words appear in the citation" is strong only for
  # a long title, or when the two largely overlap anyway: a short generic title
  # ("Insulin Secretion in Type II Diabetes") sits inside many long citations
  # (first real step-3 run). Such cases go to the judge instead.
  cov <- if (length(b) >= 6 || jac >= 0.5) 0.9 * length(intersect(a, b)) / length(b) else 0
  # A title cut short ("Quantification of beta-cell insulin secretory function using a ..."):
  # score how much of the cited fragment the record contains.
  trunc <- if (grepl("(\\.\\.\\.|\u2026)\\s*\\)?\\s*$", cited) && length(a) >= 5) 0.95 * length(intersect(a, b)) / length(a) else 0
  max(jac, cov, trunc)
}
.year_ok <- function(cited, rec) is.na(cited) || is.na(rec$year %||% NA) || abs(cited - rec$year) <= 1
# Author surnames named in a citation -- only the author-year pattern
# ("LeBoff 2022", "Smith et al. 2019", "(Bolland, 2018)"). A capitalised title
# word followed by "and" is not an author ("Midlife and Older Adults" once was),
# and an all-capitals acronym (NEJM, VITAL) is never one.
.cited_authors <- function(txt) {
  m <- regmatches(txt, gregexpr("\\b[A-Z][a-z][A-Za-z'-]*(?=\\s+(et al\\.?\\s*)?,?\\s*\\(?(19|20)[0-9]{2}\\b)", txt, perl = TRUE))[[1]]
  setdiff(unique(m), c("The", "In", "A", "An", "Trial", "Study", "Review", "Report", "Guideline", "Analysis", "Cohort"))
}
.authors_ok <- function(cited_txt, rec) {
  named <- .cited_authors(cited_txt)
  if (!length(named) || !length(rec$authors)) return(TRUE)
  any(vapply(named, function(n) any(grepl(n, rec$authors, ignore.case = TRUE)), logical(1)))
}
.type_rank <- function(t) if (t %in% c("dataset", "peer-review", "component", "reference-entry")) 0.5 else 1
.best <- function(cited, recs, year) {
  recs <- Filter(function(r) nzchar(r$title %||% ""), recs)
  if (!length(recs)) return(NULL)
  sc <- vapply(recs, function(r) .title_sim(cited, r$title) * .type_rank(r$type %||% "") * (if (.year_ok(year, r)) 1 else 0.6), numeric(1))
  list(record = recs[[which.max(sc)]], score = max(sc),
       ranked = recs[order(-sc)][seq_len(min(5, length(recs)))])
}
.dedupe_recs <- function(recs) {
  keyf <- function(r) if (nzchar(r$doi %||% "")) r$doi else tolower(r$title)
  recs[!duplicated(vapply(recs, keyf, ""))]
}
.non_scholarly <- function(e) (e$source_type %||% "") %in% .NON_SCHOLARLY_TYPES ||
  grepl(.NON_SCHOLARLY_CUES, tolower(e$source_title %||% ""))

#' Layer A for one evidence record, databases only (no LLM).
#' @return list(status = FOUND | AMBIGUOUS | NONE | MISMATCH | FAILED, record, candidates, method, note, doi_given)
resolve_source <- function(ctx, e) {
  cited <- e$source_title %||% ""; year <- .cited_year(e)
  failures <- 0L; calls <- 0L
  take <- function(x) { calls <<- calls + 1L; if (.is_error(x)) { failures <<- failures + 1L; list() } else x %||% list() }
  doi <- e$doi %||% ""
  # An arXiv id is an exact key. An arXiv DOI (10.48550/...) is registered with
  # DataCite, not Crossref -- which would call it absent, and a correct citation
  # a MISMATCH -- so it is looked up on arXiv instead.
  ax <- arxiv_id_in(cited, e$source_url %||% "", doi)
  if (grepl("^10\\.48550/", tolower(doi))) doi <- ""
  if (nzchar(ax) && isTRUE(ctx$arxiv)) {
    rec <- Filter(function(r) !is.null(r$title), take(arxiv_by_id(ctx, ax)))
    if (length(rec)) {
      r <- rec[[1]]
      words <- unique(.title_tokens(gsub(ax, " ", cited, fixed = TRUE)))   # the citation's own words, the id aside
      tw <- unique(.title_tokens(r$title))
      share <- if (length(tw)) length(intersect(words, tw)) / length(tw) else 0
      # A citation may describe the right paper in its own words ("Vaswani 2017,
      # the transformer paper"): the exact id with the named author and year is
      # found; a MISMATCH needs the year or a named author to disagree too, as on
      # the DOI path -- different wording alone goes to "check this".
      named <- length(.cited_authors(cited)) > 0; auth_ok <- .authors_ok(cited, r)
      yr_ok <- is.na(year) || is.na(r$year %||% NA) || abs(year - r$year) <= 2   # a preprint often predates the journal year
      if (length(words) < 3 || share >= 0.6 || (named && auth_ok && yr_ok))
        return(list(status = "FOUND", record = r, method = paste("arXiv id", ax, "at arxiv"), doi_given = FALSE))
      if (share < 0.2 && (!yr_ok || (named && !auth_ok)))
        return(list(status = "MISMATCH", record = r, method = paste("arXiv id", ax, "at arxiv"),
                    note = "The arXiv id belongs to a different paper.", doi_given = FALSE))
      return(list(status = "AMBIGUOUS", record = r, candidates = list(r), doi_given = FALSE,
                  note = "The arXiv id resolves, but the citation's wording does not clearly match the paper."))
    }
  }
  # What became of the DOI: "resolved" (a record), "absent" (Crossref says no
  # such DOI) or "unchecked" (the lookup failed). Only an ABSENT or a resolved
  # but different DOI can make a MISMATCH -- never one that was not checked
  # (review, 2026-12-14).
  doi_state <- "none"
  if (nzchar(doi)) {
    dres <- cr_by_doi(ctx, doi)
    doi_state <- if (.is_error(dres)) "unchecked" else if (is.null(dres)) "absent" else "resolved"
    rec <- c(take(dres), if (nzchar(ctx$keys$openalex %||% "")) take(oa_by_doi(ctx, doi)) else list())
    rec <- Filter(function(r) !is.null(r$title), rec)
    if (length(rec)) doi_state <- "resolved"
    if (length(rec)) {
      r <- rec[[1]]; sim <- .title_sim(cited, r$title)
      if (sim >= 0.5 && .year_ok(year, r)) return(list(status = "FOUND", record = r, method = paste("DOI resolves at", r$source), doi_given = TRUE))
      if (sim < 0.2 && !.year_ok(year, r))
        return(list(status = "MISMATCH", record = r, method = paste("DOI resolves at", r$source),
                    note = "The DOI belongs to a different paper (title and year differ).", doi_given = TRUE))
      return(list(status = "AMBIGUOUS", record = r, candidates = list(r), doi_given = TRUE,
                  note = "The DOI resolves, but the citation's wording does not clearly match the record."))
    }
  }
  # A PubMed Central / PubMed id in the citation is an exact key (Semantic Scholar).
  pmc <- regmatches(paste(cited, e$source_url %||% ""), regexpr("PMC[0-9]{5,9}", paste(cited, e$source_url %||% "")))
  if (length(pmc)) {
    r <- take(s2_by_id(ctx, paste0("PMCID:", sub("^PMC", "", pmc))))
    if (length(r) && !is.null(r[[1]]$title))
      return(list(status = "FOUND", record = r[[1]], method = paste("PubMed Central id", pmc, "at semantic_scholar"), doi_given = FALSE))
  }
  q <- trimws(paste(cited, if (!is.na(year) && !grepl(year, cited)) year else ""))
  # Crossref first; Semantic Scholar and OpenAlex only if it is not settled --
  # half the requests, and far fewer of Semantic Scholar's throttled ones.
  # Only services actually asked count: OpenAlex without a key is skipped, not
  # "searched and found nothing" -- otherwise an outage would read as NOT_FOUND.
  settled <- function(recs) { b <- .best(cited, recs, year)
    !is.null(b) && b$score >= 0.8 && .year_ok(year, b$record) && .authors_ok(cited, b$record) }
  cr <- cr_search(ctx, q)
  crossref_answered <- !.is_error(cr)
  recs <- take(cr)
  if (!settled(recs)) recs <- c(recs, take(s2_match(ctx, cited)))
  if (!settled(recs) && nzchar(ctx$keys$openalex %||% "")) recs <- c(recs, take(oa_search(ctx, q)))
  recs <- .dedupe_recs(Filter(function(r) is.list(r) && !is.null(r$title), recs))
  b <- .best(cited, recs, year)
  if (!is.null(b) && b$score >= 0.8 && .year_ok(year, b$record) && .authors_ok(cited, b$record)) {
    st <- if (identical(doi_state, "absent")) "MISMATCH" else "FOUND"
    note <- if (identical(doi_state, "absent")) "The paper exists, but the DOI given for it does not." else
            if (identical(doi_state, "unchecked")) "Found by title; the DOI given could not be checked." else NULL
    return(list(status = st, record = b$record, method = paste("title match at", b$record$source), note = note, doi_given = FALSE))
  }
  # "Not found" needs Crossref (the backbone) to have answered. If it did not,
  # the source is NOT_VERIFIED, not absent (review, 2026-12-14).
  if (!crossref_answered && (is.null(b) || failures == calls))
    return(list(status = "FAILED", note = "Crossref could not be reached, so the source was not checked."))
  if (!is.null(b)) return(list(status = "AMBIGUOUS", candidates = b$ranked, doi_given = FALSE))
  list(status = "NONE", doi_given = FALSE)
}

# Write a resolution onto the evidence record.
# final = FALSE: an attempt that failed for want of a connection or time; the
# source is retried at the next check (e.g. the final pass) rather than kept.
.set_source <- function(cae, id, status, record = NULL, method = "", note = NULL, final = TRUE) {
  e <- cae$evidence[[id]]
  e$verification_status <- status
  e$source_verified <- identical(status, "FOUND")
  e$verification_method <- method
  e$verification_note <- note
  e$matched_record <- record
  if (!is.null(record) && nzchar(record$doi %||% "")) e$resolved_doi <- record$doi
  # The level follows the latest result: E0 while not found, back to the type's
  # level once found (a corrected citation kept E0 before; review 2026-12-14).
  e$evidence_level <- if (status == "NOT_FOUND") "E0" else .evidence_level_for(e$source_type)
  e$checked_at <- if (isTRUE(final)) Sys.time() else NULL
  cae$evidence[[id]] <- e
  cae
}

# An evidence record that still counts: not merged away, not withdrawn, not
# replaced by a correction (a correction that kept the same record is active).
.evidence_active <- function(e) is.null(e$merged_into) && !isTRUE(e$withdrawn) &&
  (is.null(e$superseded_by) || identical(e$superseded_by, e$evidence_id))

#' Two citations resolved to the same work are ONE evidence record (spec 36.3):
#' the later one is folded into the earlier, links and all.
cae_merge_resolved_duplicates <- function(cae) {
  ids <- names(cae$evidence)
  seen <- list()
  for (id in ids) {
    e <- cae$evidence[[id]]
    d <- e$resolved_doi %||% ""
    if (!nzchar(d) || !.evidence_active(e)) next
    if (is.null(seen[[d]])) { seen[[d]] <- id; next }
    keep <- seen[[d]]
    cae <- link_evidence(cae, keep, supports = e$supporting_claim_ids, opposes = e$opposing_claim_ids)
    for (cid in c(e$supporting_claim_ids, e$opposing_claim_ids)) {
      cae$claims[[cid]]$supporting_evidence_ids <- setdiff(cae$claims[[cid]]$supporting_evidence_ids, id)
      cae$claims[[cid]]$opposing_evidence_ids <- setdiff(cae$claims[[cid]]$opposing_evidence_ids, id)
    }
    cae$evidence[[id]]$merged_into <- keep
    cae$evidence[[id]]$supporting_claim_ids <- character(0); cae$evidence[[id]]$opposing_claim_ids <- character(0)
    cae$notes <- c(cae$notes, sprintf("%s and %s cite the same paper (%s); counted once.", keep, id, d))
  }
  cae
}

#' Layer A over the evidence not yet checked: databases first, then ONE batched
#' judge call for the citations the databases could not settle -- the judge may
#' pick among candidates or suggest the exact reference, which is then looked up;
#' only a database record makes a source FOUND.
cae_check_sources <- function(cae, cfg, provider_id, api_key, model = NULL, fallbacks = list(), ctx = source_context(),
                              progress = NULL) {
  todo <- names(Filter(function(e) is.null(e$checked_at) && .evidence_active(e), cae$evidence))
  if (!length(todo)) return(cae)
  if (is.function(progress)) progress(sprintf("Looking up %d cited source(s) in Crossref and Semantic Scholar...", length(todo)))
  open <- list()
  for (id in todo) {
    e <- cae$evidence[[id]]
    r <- tryCatch(resolve_source(ctx, e), error = function(err) list(status = "FAILED", note = conditionMessage(err)))
    if (r$status %in% c("FOUND", "MISMATCH")) cae <- .set_source(cae, id, r$status, r$record, r$method, r$note)
    else if (r$status == "FAILED") cae <- .set_source(cae, id, "NOT_VERIFIED", NULL, "databases unreachable", r$note, final = FALSE)
    else open[[id]] <- r
  }
  if (length(open)) {
    items <- lapply(names(open), function(id) list(id = id, e = cae$evidence[[id]], candidates = open[[id]]$candidates %||% list(),
                                                  doi_given = isTRUE(open[[id]]$doi_given)))
    msgs <- build_source_match_messages(items)
    res <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS, temperature = 0.1,
                    use_cache = FALSE, fallbacks = fallbacks, model = model)
    cae$usage[[length(cae$usage) + 1]] <- list(call_type = "source matching", round = NA, provider = res$provider %||% provider_id,
                                               model = res$model, usage = res$usage, cached = isTRUE(res$cached))
    ans <- list()
    for (a in (if (isTRUE(res$ok)) res$parsed$items else NULL) %||% list()) ans[[.cae_str(a$id)]] <- a
    for (it in items) {
      id <- it$id; e <- it$e; a <- ans[[id]]
      k <- suppressWarnings(as.integer(.cae_str(a$match))); conf <- suppressWarnings(as.numeric(.cae_str(a$confidence)))
      if (is.null(a)) { cae <- .set_source(cae, id, "NOT_VERIFIED", NULL, "match not settled", "The judge gave no answer for this source."); next }
      if (!is.na(k) && k >= 1 && k <= length(it$candidates)) {
        rec <- it$candidates[[k]]
        ok <- !is.na(conf) && conf >= 0.6 && .authors_ok(e$source_title, rec) && .year_ok(.cited_year(e), rec)
        cae <- .set_source(cae, id, if (ok) "FOUND" else "POSSIBLE_MATCH", rec, paste("matched by the judge among", rec$source, "results"),
                           if (!ok) "A likely record, but the year, author or the judge's confidence does not settle it -- check it." else NULL)
        next
      }
      if (it$doi_given) { cae <- .set_source(cae, id, "MISMATCH", it$candidates[[1]] %||% NULL, "DOI checked by the judge",
                                             "The DOI resolves to a paper the judge says is not the one cited."); next }
      sug <- a$suggested_reference
      st_title <- .cae_str(sug$title)
      if (nzchar(st_title)) {
        sy <- suppressWarnings(as.integer(.cae_str(sug$year))); if (is.na(sy)) sy <- .cited_year(e)
        q <- trimws(paste(st_title, .cae_str(sug$first_author)))
        sres <- list(cr_search(ctx, q), s2_match(ctx, st_title))
        if (all(vapply(sres, .is_error, logical(1)))) {     # could not look the suggestion up: unknown, not absent
          cae <- .set_source(cae, id, "NOT_VERIFIED", NULL, "suggestion not looked up",
                             "The judge suggested a reference, but the databases could not be reached to confirm it.", final = FALSE)
          next
        }
        recs <- .dedupe_recs(Filter(function(r) is.list(r) && !is.null(r$title), c(sres[[1]] %||% list(), sres[[2]] %||% list())))
        b <- .best(st_title, recs, sy)
        if (!is.null(b) && b$score >= 0.8 && .year_ok(.cited_year(e), b$record) && .authors_ok(e$source_title, b$record)) {
          cae <- .set_source(cae, id, "FOUND", b$record, paste("identified by the judge, confirmed at", b$record$source),
                             paste0("The citation did not name the paper; the judge identified it as \"", b$record$title, "\"."))
          next
        }
        if (!is.null(b) && b$score >= 0.5) {
          cae <- .set_source(cae, id, "POSSIBLE_MATCH", b$record, "suggested by the judge", "Possibly this paper -- check it.")
          next
        }
      }
      cae <- .set_source(cae, id, if (.non_scholarly(e)) "NOT_CHECKABLE" else "NOT_FOUND", NULL,
                         "searched Crossref and Semantic Scholar", if (.non_scholarly(e))
                           "A report, guideline or other source these databases do not cover." else
                           "No matching record in the databases searched.")
    }
  }
  cae$sources_checked <- TRUE
  if (length(ctx$state$down)) cae$notes <- unique(c(cae$notes, paste0("Source checks: ", paste(ctx$state$down, collapse = ", "),
    " failed repeatedly (rate limit or outage) and was skipped for the rest of the run.")))
  if (.src_out_of_time(ctx)) cae$notes <- unique(c(cae$notes, "Source checks reached their time limit; sources not yet looked up are left not verified."))
  cae <- cae_merge_resolved_duplicates(cae)
  cae$source_stats <- list(requests = ctx$state$requests, cached = ctx$state$cached, failed = ctx$state$failed)
  cae
}

# ---- Layer B: the abstract ---------------------------------------------------------------
.norm_quote <- function(x) gsub("\\s+", " ", gsub("[^\\p{L}\\p{N} ]", " ", tolower(x %||% ""), perl = TRUE))
.quote_in <- function(quote, text) { q <- trimws(.norm_quote(quote)); nchar(q) >= 20 && grepl(q, .norm_quote(text), fixed = TRUE) }

#' Fetch an abstract for a FOUND source (record, then Semantic Scholar, then OpenAlex).
source_abstract <- function(ctx, e) {
  r <- e$matched_record
  ab <- .cae_str(r$abstract)
  if (nchar(ab) >= 80) return(list(text = ab, from = r$source))
  d <- e$resolved_doi %||% r$doi %||% ""
  failed <- FALSE
  if (nzchar(d)) {
    for (f in list(s2_by_doi, oa_by_doi)) {
      x <- f(ctx, d)
      if (.is_error(x)) { failed <- TRUE; next }
      if (is.list(x) && length(x) && !.is_error(x) && !is.null(x[[1]]$title)) {
        ab <- .cae_str(x[[1]]$abstract)
        if (nchar(ab) >= 80) return(list(text = ab, from = x[[1]]$source))
        if (nzchar(.cae_str(x[[1]]$tldr))) return(list(text = x[[1]]$tldr, from = paste(x[[1]]$source, "summary")))
      }
    }
  }
  # A paper known by its arXiv id (Semantic Scholar lists it) has its abstract
  # there, whatever the publisher's licence.
  ax <- .cae_str(r$arxiv_id)
  if (nzchar(ax) && isTRUE(ctx$arxiv)) {
    x <- arxiv_by_id(ctx, ax)
    if (.is_error(x)) failed <- TRUE
    else if (length(x) && nchar(.cae_str(x[[1]]$abstract)) >= 80) return(list(text = x[[1]]$abstract, from = "arxiv"))
  }
  # Nothing found because a lookup FAILED is not "no abstract": say so, so the
  # source is retried instead of being labelled for good (review, 2026-12-14).
  if (failed) list(failed = TRUE) else NULL
}

#' Layer B: for FOUND sources not yet checked, does the abstract say what the
#' debater claimed? Batched; a verdict counts only with a quote that really
#' appears in the abstract.
cae_check_findings <- function(cae, cfg, provider_id, api_key, model = NULL, fallbacks = list(), ctx = source_context(),
                               progress = NULL) {
  ids <- names(Filter(function(e) identical(e$verification_status, "FOUND") && is.null(e$finding_check) &&
                        is.null(e$merged_into) && !isTRUE(e$withdrawn), cae$evidence))
  if (!length(ids)) return(cae)
  if (is.function(progress)) progress(sprintf("Checking %d source(s) against their abstracts...", length(ids)))
  items <- list()
  for (id in ids) {
    ab <- tryCatch(source_abstract(ctx, cae$evidence[[id]]), error = function(e) list(failed = TRUE))
    if (isTRUE(ab$failed)) next                                   # unchecked: retried at the next pass
    if (is.null(ab)) { cae$evidence[[id]]$finding_check <- "NO_ABSTRACT"; next }
    cae$evidence[[id]]$abstract <- substr(ab$text, 1, 3000); cae$evidence[[id]]$abstract_from <- ab$from
    items[[length(items) + 1]] <- id
  }
  if (!length(items)) return(cae)                               # every fetch failed or had no abstract
  items <- unlist(items)
  breaker <- llm_breaker()   # a provider that keeps failing is skipped for the remaining batches
  for (batch in split(items, ceiling(seq_along(items) / 6))) {
    if (!length(batch)) next
    payload <- lapply(batch, function(id) {
      e <- cae$evidence[[id]]
      list(id = id, title = e$matched_record$title, abstract = e$abstract, finding = e$extracted_finding,
           supports = vapply(e$supporting_claim_ids, function(c) cae$claims[[c]]$current_text, ""),
           opposes = vapply(e$opposing_claim_ids, function(c) cae$claims[[c]]$current_text, ""))
    })
    res <- llm_json(cfg, provider_id, build_finding_check_messages(payload), api_key, max_tokens = META_MAX_TOKENS,
                    temperature = 0.1, use_cache = FALSE, fallbacks = fallbacks, model = model, breaker = breaker)
    cae$usage[[length(cae$usage) + 1]] <- list(call_type = "abstract check", round = NA, provider = res$provider %||% provider_id,
                                               model = res$model, usage = res$usage, cached = isTRUE(res$cached))
    if (!isTRUE(res$ok)) {                                        # the call failed: no verdicts, retried later
      cae$notes <- unique(c(cae$notes, paste0("Abstract check failed (", substr(res$error %||% "call failed", 1, 120),
                                              "); those sources stay unchecked.")))
      next
    }
    got <- list()
    for (a in res$parsed$items %||% list()) got[[.cae_str(a$id)]] <- a
    for (id in batch) {
      a <- got[[id]]
      v <- .cae_vocab(paste0(.cae_str(a$verdict), if (.cae_str(a$verdict) %in% c("SUPPORTED", "CONTRADICTED")) "_BY_ABSTRACT" else ""),
                      FINDING_CHECKS, "CANNOT_TELL")
      q <- .cae_str(a$quote)
      if (v %in% c("SUPPORTED_BY_ABSTRACT", "CONTRADICTED_BY_ABSTRACT") && !.quote_in(q, cae$evidence[[id]]$abstract)) {
        cae$evidence[[id]]$finding_note <- "The judge's quote is not in the abstract; recorded as cannot tell."
        v <- "CANNOT_TELL"
      }
      cae$evidence[[id]]$finding_check <- if (is.null(a)) "CANNOT_TELL" else v
      cae$evidence[[id]]$finding_quote <- if (v %in% c("SUPPORTED_BY_ABSTRACT", "CONTRADICTED_BY_ABSTRACT")) q else NULL
      cae$evidence[[id]]$finding_reason <- .cae_str(a$reason)
    }
  }
  cae
}

#' Evidence that counts: not merged, not withdrawn, not shown not to exist.
usable_evidence <- function(cae, ids) {
  ids[vapply(ids, function(i) { e <- cae$evidence[[i]]
    !is.null(e) && .evidence_active(e) && !((e$verification_status %||% "NOT_VERIFIED") %in% .UNUSABLE_SOURCE) },
    logical(1))]
}

#' Counts for the summary and the integrity report.
source_summary <- function(cae) {
  ev <- Filter(function(e) is.null(e$merged_into) && !isTRUE(e$withdrawn), cae$evidence %||% list())
  st <- vapply(ev, function(e) e$verification_status %||% "NOT_VERIFIED", "")
  fc <- vapply(ev, function(e) e$finding_check %||% "", "")
  list(total = length(ev), checked = isTRUE(cae$sources_checked),
       by_status = table(factor(st, levels = SOURCE_STATUSES)),
       abstract_supports = sum(fc == "SUPPORTED_BY_ABSTRACT"), abstract_contradicts = sum(fc == "CONTRADICTED_BY_ABSTRACT"),
       abstract_silent = sum(fc %in% c("NOT_ADDRESSED", "CANNOT_TELL")), no_abstract = sum(fc == "NO_ABSTRACT"))
}
