# arXiv (the user's choice, 2026-12-24): exact lookups of cited arXiv ids,
# abstracts other services lack, prior art for technical inventions, and the
# preprint rule. The network is never touched: the arXiv replies are REAL ones
# recorded on 2026-12-24 (fixtures/sources/arxiv_*.xml).

AXF <- file.path(APP, "tests", "testthat", "fixtures", "sources")
ax_xml <- function(f) paste(readLines(file.path(AXF, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ax_fetch <- function(log = new.env()) {
  log$urls <- character(0)
  function(url, query = list(), headers = list(), timeout = 10) {
    log$urls <- c(log$urls, paste(url, paste(names(query), unlist(query), sep = "=", collapse = "&")))
    if (identical(url, ARXIV_API)) {
      if (identical(query$id_list, "1706.03762")) return(list(status = 200L, body = list(xml = ax_xml("arxiv_id_attention.xml"))))
      if (!is.null(query$id_list)) return(list(status = 200L, body = list(xml = ax_xml("arxiv_id_missing.xml"))))
      if (grepl("adsorption", query$search_query %||% "")) return(list(status = 200L, body = list(xml = ax_xml("arxiv_search_adsorption.xml"))))
      return(list(status = 200L, body = list(xml = ax_xml("arxiv_search_empty.xml"))))
    }
    if (identical(url, "https://api.crossref.org/works")) return(list(status = 200L, body = list(message = list(items = list()))))
    if (grepl("semanticscholar", url, fixed = TRUE) && grepl("search", url)) return(list(status = 200L, body = list(data = list())))
    list(status = 404L, body = NULL)
  }
}
ax_ctx <- function(log = new.env(), arxiv = TRUE, sleeps = NULL) {
  source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = ax_fetch(log), cache_dir = tempfile(),
                 sleep = if (is.null(sleeps)) function(s) invisible(NULL) else function(s) sleeps$s <- c(sleeps$s, s),
                 use_cache = FALSE, arxiv = arxiv)
}

test_that("arXiv's Atom replies are read into records; a paper without a published version is a preprint", {
  a <- .arxiv_records(ax_xml("arxiv_id_attention.xml"))
  expect_length(a, 1); r <- a[[1]]
  expect_equal(r$title, "Attention Is All You Need"); expect_equal(r$arxiv_id, "1706.03762"); expect_equal(r$year, 2017L)
  expect_length(r$authors, 8); expect_equal(r$authors[1], "Ashish Vaswani")
  expect_gt(nchar(r$abstract), 500); expect_true(r$preprint); expect_equal(r$venue, "arXiv preprint")
  expect_true(source_is_preprint(r))
  expect_length(.arxiv_records(ax_xml("arxiv_id_missing.xml")), 0)
  s <- .arxiv_records(ax_xml("arxiv_search_adsorption.xml"))
  expect_length(s, 6)
  pub <- Filter(function(x) identical(x$doi, "10.1117/12.857925"), s)[[1]]       # published: a journal reference and a DOI
  expect_false(pub$preprint); expect_match(pub$venue, "Proceedings of the SPIE"); expect_false(source_is_preprint(pub))
  expect_true(.is_error(.arxiv_records("<not xml")))
})

test_that("arXiv ids are found in citations, links and arXiv DOIs -- not in any number", {
  expect_equal(arxiv_id_in("Vaswani 2017, arXiv:1706.03762v5"), "1706.03762")
  expect_equal(arxiv_id_in("see https://arxiv.org/abs/1706.03762"), "1706.03762")
  expect_equal(arxiv_id_in("", "https://arxiv.org/pdf/1706.03762v2.pdf"), "1706.03762")
  expect_equal(arxiv_id_in("10.48550/arXiv.1706.03762"), "1706.03762")
  expect_equal(arxiv_id_in("Witten, arXiv:hep-th/9802150"), "hep-th/9802150")
  expect_equal(arxiv_id_in("Smith 2019, pp. 1234.5678"), "")
  expect_equal(.arxiv_bare_id("http://arxiv.org/abs/1706.03762v7"), "1706.03762")
})

test_that("a cited arXiv id is looked up exactly: the right paper is found, a wrong one is a mismatch", {
  log <- new.env()
  r <- resolve_source(ax_ctx(log), list(source_title = "Vaswani et al. (2017). Attention is all you need. NeurIPS. arXiv:1706.03762"))
  expect_equal(r$status, "FOUND"); expect_match(r$method, "arXiv id 1706.03762"); expect_true(r$record$preprint)
  r <- resolve_source(ax_ctx(), list(source_title = "arXiv:1706.03762"))                                       # nothing else to compare
  expect_equal(r$status, "FOUND")
  r <- resolve_source(ax_ctx(), list(source_title = "Smith 2020. Deep reinforcement learning for warehouse robot picking. arXiv:1706.03762"))
  expect_equal(r$status, "MISMATCH"); expect_match(r$note, "belongs to a different paper")
  # an arXiv DOI is never sent to Crossref (where it would be "absent", and the citation a mismatch)
  log <- new.env()
  r <- resolve_source(ax_ctx(log), list(source_title = "Attention Is All You Need (Vaswani 2017)", doi = "10.48550/arXiv.1706.03762"))
  expect_equal(r$status, "FOUND"); expect_false(any(grepl("api.crossref.org/works/10.48550", log$urls, fixed = TRUE)))
  log <- new.env()
  r <- resolve_source(ax_ctx(log, arxiv = FALSE), list(source_title = "Attention Is All You Need (Vaswani 2017)", doi = "10.48550/arXiv.1706.03762"))
  expect_false(identical(r$status, "MISMATCH")); expect_false(any(grepl("arxiv", log$urls, ignore.case = TRUE) & grepl(ARXIV_API, log$urls, fixed = TRUE)))
  # an id arXiv does not know: the usual search goes on
  log <- new.env()
  r <- resolve_source(ax_ctx(log), list(source_title = "Some paper title about graphs and trees, arXiv:2501.99999"))
  expect_true(any(grepl("api.crossref.org/works ", log$urls, fixed = TRUE)))
})

test_that("arXiv is asked at most once every 3 seconds, lookups included", {
  sl <- new.env(); sl$s <- numeric(0)
  ctx <- ax_ctx(sleeps = sl)
  arxiv_by_id(ctx, "1706.03762"); arxiv_by_id(ctx, "2501.99999")
  expect_length(sl$s, 1); expect_gt(sl$s[1], 2.9)
})

test_that("an abstract Semantic Scholar lacks is taken from arXiv", {
  e <- list(matched_record = list(source = "semantic_scholar", title = "Attention Is All You Need", abstract = "", arxiv_id = "1706.03762"))
  a <- source_abstract(ax_ctx(), e)
  expect_equal(a$from, "arxiv"); expect_match(a$text, "Transformer")
  expect_null(source_abstract(ax_ctx(arxiv = FALSE), e))
})

test_that("preprints are recognised across services, and published papers are not", {
  expect_true(source_is_preprint(list(source = "crossref", type = "posted-content", doi = "10.1101/2020.03.01.123456")))
  expect_true(source_is_preprint(list(source = "semantic_scholar", venue = "arXiv.org", doi = "")))
  expect_true(source_is_preprint(list(source = "semantic_scholar", venue = "medRxiv", doi = "10.1101/2021.05.06.21256789")))
  expect_true(source_is_preprint(list(source = "openalex", type = "preprint", doi = "")))
  expect_false(source_is_preprint(list(source = "crossref", type = "journal-article", doi = "10.1101/gr.123456.111")))   # Genome Research
  expect_false(source_is_preprint(list(source = "semantic_scholar", venue = "Nature", doi = "10.1038/s41586-020-1234-5")))
  expect_false(source_is_preprint(list(source = "semantic_scholar", venue = "arXiv.org", doi = "10.1038/s41586-020-1234-5")))
  expect_false(source_is_preprint(NULL))
})

test_that("a critical claim's found source must not be an unpublished preprint", {
  cl <- new_claim("X", "Proponent", 1, "EMPIRICAL", 0.9, "CRITICAL"); cl$supporting_evidence_ids <- "EVD-1"
  a <- list(scope_defined = TRUE, opposing_strength = "NONE")
  pre <- list(`EVD-1` = list(verification_status = "FOUND", matched_record = list(source = "arxiv", preprint = TRUE)))
  expect_false(evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = pre, sources_checked = TRUE)$gates$source_found_in_database)
  pub <- list(`EVD-1` = list(verification_status = "FOUND", matched_record = list(source = "arxiv", preprint = FALSE, doi = "10.1117/12.857925")))
  expect_true(evaluate_hard_gates(cl, list(), list(), a, list(1), evidence = pub, sources_checked = TRUE)$gates$source_found_in_database)
})

test_that("Root Cause: a preprint confirmed by its abstract is shown, but is not a reliable fact", {
  f <- list(cause_id = "C1", finding = "Attention alone suffices", stance = "for", directness = "direct", title = "Attention Is All You Need",
            first_author = "Vaswani", year = 2017L, doi = "", url = "https://arxiv.org/abs/1706.03762", source_type = "study",
            quote = "based solely on attention mechanisms, dispensing with recurrence and convolutions entirely")
  v <- .rca_verify(ax_ctx(), f)
  expect_equal(v$status, "FOUND"); expect_true(v$record$preprint); expect_true(v$quote_ok)
  f$check <- v; f$confirmed <- TRUE
  s <- .rca_search_facts(list(S1 = f))[[1]]
  expect_false(s$strong); expect_match(s$source, "preprint, not peer reviewed", fixed = TRUE)
  f2 <- f; f2$source_type <- "news"; expect_equal(.rca_verify(ax_ctx(), f2)$status, "FOUND")    # an arXiv link is checked whatever its label
})

test_that("invention prior art searches arXiv for technical kinds only, with extra time for its pace", {
  log <- new.env(); ctx <- ax_ctx(log)
  s <- inv_search_literature(ctx, c("adsorption refrigeration sorbent", "second query"), arxiv = TRUE)
  expect_true("arxiv" %in% s$ok_services)
  expect_true(any(vapply(s$records, function(r) identical(r$source, "arxiv"), NA)))
  expect_equal(sum(grepl(ARXIV_API, log$urls, fixed = TRUE)), 1L)                     # the first query only
  log2 <- new.env(); s2 <- inv_search_literature(ax_ctx(log2), "adsorption refrigeration", arxiv = FALSE)
  expect_false(any(grepl(ARXIV_API, log2$urls, fixed = TRUE)))
  log3 <- new.env(); inv_search_literature(ax_ctx(log3, arxiv = FALSE), "adsorption refrigeration", arxiv = TRUE)   # switched off in Settings
  expect_false(any(grepl(ARXIV_API, log3$urls, fixed = TRUE)))
  expect_true(inv_profile(CFG, "Physical product or device")$arxiv)
  expect_true(inv_profile(CFG, "Software, algorithm or system")$arxiv)
  expect_false(inv_profile(CFG, "Service or business model")$arxiv)
  expect_false(inv_profile(CFG, "Social or policy intervention")$arxiv)
  expect_false(inv_validate_profile(list(name = "Old kind"))$profile$arxiv)           # an older profile: off
  sp <- inv_seat_plan(inv_profile(CFG, "Physical product or device"), "deepseek")
  j <- list(provider = "deepseek")
  expect_gt(inv_estimate(CFG, sp, j, arxiv = TRUE)$minutes, inv_estimate(CFG, sp, j, arxiv = FALSE)$minutes - 1)
})

test_that("the Settings switch reaches the lookups and the background jobs", {
  withr::local_envvar(DELIB_ARXIV = "0")
  expect_false(source_arxiv_on()); expect_false(source_context(cache_dir = tempfile())$arxiv)
  withr::local_envvar(DELIB_ARXIV = "1")
  expect_true(source_arxiv_on())
  withr::local_envvar(DELIB_ARXIV = NA)
  expect_true(source_arxiv_on())                                                      # on unless switched off
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_match(src, 'checkboxInput("src_arxiv"', fixed = TRUE)
  expect_match(src, 'Sys.setenv(DELIB_ARXIV = if (isTRUE(input$src_arxiv)) "1" else "0")', fixed = TRUE)
  bg <- paste(readLines(file.path(APP, "R", "bg_jobs.R"), warn = FALSE), collapse = "\n")
  expect_match(bg, 'env <- c(env, DELIB_ARXIV = Sys.getenv("DELIB_ARXIV"))', fixed = TRUE)
})


test_that("a citation describing the right paper in its own words is not a mismatch (bug check, 2026-12-25)", {
  r <- resolve_source(ax_ctx(), list(source_title = "Vaswani 2017, the transformer paper from Google Brain, arXiv:1706.03762"))
  expect_equal(r$status, "FOUND")                                                      # exact id + named author + year
  r <- resolve_source(ax_ctx(), list(source_title = "Google Brain paper on machine translation without recurrence, arXiv:1706.03762"))
  expect_equal(r$status, "AMBIGUOUS")                                                  # other words, nothing contradicts: check this
  r <- resolve_source(ax_ctx(), list(source_title = "Smith 2020. Deep reinforcement learning for warehouse robot picking. arXiv:1706.03762"))
  expect_equal(r$status, "MISMATCH")                                                   # another author and year: a different paper
})
