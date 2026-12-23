# Deep Read (R/topic_finder.R): the whole of a long document, in sections,
# then merged. Offline: llm_json is stubbed.

# A long document: 3 marked parts of ~38k characters each, in paragraphs (3 sections at 40k).
part <- function(tag, sentence) paste(rep(paste0(tag, " ", sentence), 520), collapse = "\n\n")   # ~38k chars each
LONG <- paste(part("ALPHA", "Free farm power drives groundwater extraction across the region."),
              part("BETA", "Metering electricity would cost the state dearly to administer."),
              part("GAMMA", "Sugarcane consumes most irrigation water in drought districts."), sep = "\n\n")

test_that("sections cover the whole text, at paragraph breaks, within the limit", {
  s <- split_sections(LONG, 40000)
  expect_gt(length(s), 2)
  expect_true(all(vapply(s, function(x) nchar(x$text) <= 40000, logical(1))))
  expect_equal(paste(vapply(s, function(x) x$text, ""), collapse = "\n\n"), LONG)   # nothing dropped
  for (x in s) expect_equal(substr(LONG, x$start, x$end), x$text)                   # offsets are exact
  expect_length(split_sections("short text", 40000), 1)
  big <- strrep("x", 95000)                                                          # one huge paragraph
  b <- split_sections(big, 40000)
  expect_equal(length(b), 3); expect_equal(sum(vapply(b, function(x) nchar(x$text), 0)), 95000)
  expect_equal(deep_per_section(10, 13), 4L); expect_equal(deep_per_section(10, 2), 10L)
  expect_equal(deep_per_section(20, 4), 10L)
})

# Stub: section calls return two candidates naming their section; the merge
# call returns `merge` (or fails if NULL).
deep_stub <- function(merge, fail_sections = integer(0), env = globalenv()) {
  real <- get("llm_json", envir = env)
  withr::defer(assign("llm_json", real, envir = env), envir = parent.frame())
  log <- new.env(); log$calls <- list()
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    sys <- messages[[1]]$content
    log$calls[[length(log$calls) + 1]] <- list(sys = sys, user = messages[[2]]$content)
    if (grepl("read section by section", sys, fixed = TRUE)) {
      if (is.null(merge)) return(list(ok = FALSE, error = "merge HTTP 500", parsed = NULL))
      return(list(ok = TRUE, parsed = merge, usage = list(prompt_tokens = 50, completion_tokens = 20)))
    }
    if (grepl("design debate structures", sys, fixed = TRUE))               # structure suggestions
      return(list(ok = TRUE, parsed = list(structures = list()), usage = list(prompt_tokens = 1, completion_tokens = 1)))
    one <- gsub("\n", " ", sys)
    k <- if (grepl("SECTION [0-9]+ OF", one)) as.integer(sub(".*SECTION ([0-9]+) OF.*", "\\1", one)) else 1L
    if (k %in% fail_sections) return(list(ok = FALSE, error = paste("section", k, "failed"), parsed = NULL))
    q <- c("Free farm power drives groundwater extraction across the region",
           "Metering electricity would cost the state dearly to administer",
           "Sugarcane consumes most irrigation water in drought districts")[min(k, 3)]
    list(ok = TRUE, usage = list(prompt_tokens = 100, completion_tokens = 40), model = "m", provider = provider_id,
         parsed = list(document_summary = paste("Summary of section", k),
                       issues = list(list(rank = 1, title = paste("Main", k), proposition = paste0("Issue A from section ", k, "?"),
                                          importance = 90 - k, quote = q, why_it_matters = "w", `for` = "f", against = "a"),
                                     list(rank = 2, title = paste("Minor", k), proposition = paste0("Issue B from section ", k, "?"),
                                          importance = 40, quote = "", why_it_matters = "w"))))
  }, envir = env)
  log
}

test_that("every section is read, then candidates are merged and ranked for the whole document", {
  K <- length(split_sections(LONG))
  log <- deep_stub(list(document_summary = "A whole-document summary.",
    issues = list(list(rank = 1, importance = 95, from = list("c1", "c3"), proposition = "Should farm power be metered?"),
                  list(rank = 2, importance = 70, from = list("c5"), proposition = ""),
                  list(rank = 3, importance = 60, from = list("c1", "c99"), proposition = "Duplicate use of c1?"))))
  steps <- integer(0)
  r <- deep_read_issues(CFG, LONG, "long.pdf", "deepseek", "k", n = 10, progress = function(i, tot, lab) steps <<- c(steps, i))
  expect_true(r$ok)
  expect_length(log$calls, K + 1)                                     # K sections + 1 merge
  expect_match(log$calls[[1]]$sys, paste0("SECTION 1 OF ", K), fixed = TRUE)
  expect_match(log$calls[[2]]$user, "BETA", fixed = TRUE)            # section 2 sees its own text
  expect_false(grepl("ALPHA", log$calls[[3]]$user, fixed = TRUE))
  m <- log$calls[[K + 1]]
  expect_match(m$user, "c1 [section 1]", fixed = TRUE)
  expect_match(m$user, "Section 2: Summary of section 2", fixed = TRUE)
  expect_equal(r$issues$proposition, c("Should farm power be metered?", "Issue A from section 3?"))   # c1 used once only
  expect_equal(r$issues$sections, c("1,2", "3"))
  expect_true(r$issues$quote_found[1])                                # checked against the FULL text
  expect_equal(r$summary, "A whole-document summary.")
  expect_true(r$excerpt$deep); expect_equal(r$excerpt$sections_read, K); expect_equal(r$excerpt$used, nchar(LONG) - 2 * (K - 1))
  expect_equal(r$batches, K + 1); expect_equal(r$usage$prompt_tokens, 100 * K + 50)
  expect_equal(steps, seq_len(K + 1))
  expect_equal(r$requested, 10)
})

test_that("a failed section is reported and skipped; all failing is a clean error", {
  log <- deep_stub(list(issues = list(list(rank = 1, importance = 80, from = list("c1")))), fail_sections = 2)
  r <- deep_read_issues(CFG, LONG, "long.pdf", "deepseek", "k")
  expect_true(r$ok)
  expect_equal(r$excerpt$failed, 2L)
  expect_match(r$note, "could not be read (section 2)", fixed = TRUE)
  K <- length(split_sections(LONG))
  deep_stub(list(), fail_sections = seq_len(K))
  r0 <- deep_read_issues(CFG, LONG, "long.pdf", "deepseek", "k")
  expect_false(r0$ok); expect_equal(nrow(r0$issues), 0)
})

test_that("if the merge fails, candidates are ranked by importance and the note says so", {
  deep_stub(NULL)
  r <- deep_read_issues(CFG, LONG, "long.pdf", "deepseek", "k", n = 3)
  expect_true(r$ok)
  expect_equal(nrow(r$issues), 3)
  expect_equal(r$issues$proposition[1], "Issue A from section 1?")    # highest importance (89)
  expect_match(r$note, "merge step failed", fixed = TRUE)
  expect_equal(r$issues$sections[1], "1")
})

test_that("the map after a Deep Read is built from the issues' own sections", {
  secs <- list("first section text", "second section text", "third section text")
  iss <- data.frame(proposition = c("A?", "B?"), sections = c("3", "1,3"), stringsAsFactors = FALSE)
  ft <- deep_focus_text(secs, iss)
  expect_match(ft, "[section 1]\nfirst section text", fixed = TRUE)
  expect_match(ft, "[section 3]", fixed = TRUE)
  expect_false(grepl("second", ft, fixed = TRUE))
  expect_null(deep_focus_text(secs, data.frame(proposition = "A?")))
  real <- get("llm_json", envir = globalenv()); withr::defer(assign("llm_json", real, envir = globalenv()))
  seen <- NULL
  assign("llm_json", function(cfg, pid, messages, ...) { seen <<- messages[[2]]$content; list(ok = TRUE, parsed = list()) },
         envir = globalenv())
  iss2 <- normalize_issues(list(issues = list(list(rank = 1, proposition = "Q?"))), "full text")
  extract_map(CFG, "FULL DOCUMENT TEXT", "d", iss2, "deepseek", "k", prompt_text = "ONLY THE SECTIONS")
  expect_match(seen, "ONLY THE SECTIONS", fixed = TRUE)
  expect_false(grepl("FULL DOCUMENT TEXT", seen, fixed = TRUE))
})

test_that("the report says the whole document was read, and where each issue came from", {
  iss <- normalize_issues(list(issues = list(list(rank = 1, proposition = "Q?", importance = 80))), "t")
  iss$sections <- "2,5"
  info <- list(doc_name = "long.pdf", excerpt = list(deep = TRUE, sections = 13, sections_read = 12, used = 450000,
                                                    total = 490509, failed = list(7)))
  html <- topic_report_html(list(chars = 490509L, pages = 188L), info, iss, CFG)
  expect_match(html, "Deep Read: the document (490,509 characters) was read in 13 sections, 12 successfully", fixed = TRUE)
  expect_match(html, "Section 7 could not be read.", fixed = TRUE)
  expect_match(html, "drawn from section 2, 5", fixed = TRUE)
})

test_that("in the tab: Deep Read runs only when ticked AND the document is too long", {
  bank <- tempfile(fileext = ".json")
  withr::local_envvar(DELIB_TOPIC_BANK = bank)
  e <- load_app_env()
  log <- deep_stub(list(issues = list(list(rank = 1, importance = 80, from = list("c1")))), env = e)
  long <- tempfile(fileext = ".txt"); writeLines(LONG, long)
  short <- tempfile(fileext = ".txt"); writeLines("A short memo about water policy and its costs.", short)
  up <- function(p, nm) data.frame(name = nm, size = file.size(p), type = "text/plain", datapath = p, stringsAsFactors = FALSE)
  shiny::testServer(e$server, {
    session$setInputs(use_cache = FALSE, language = "", tf_focus = "", tf_provider = "deepseek",
                      tf_model = "deepseek-chat", tf_fallback = FALSE, tf_shape = "list", tf_n = "10", tf_deep = TRUE)
    session$setInputs(tf_file = up(long, "long.txt"), tf_extract = 1)
    n_sec <- sum(vapply(log$calls, function(x) grepl("SECTION [0-9]+ OF", x$sys), logical(1)))
    expect_equal(n_sec, length(split_sections(LONG)))
    expect_true(isTRUE(tf$result$excerpt$deep))
    expect_true("topic deep read" %in% usage_read()$call_type)                 # its own record in the ledger, not the debate's meter
    before <- length(log$calls)
    session$setInputs(tf_file = up(short, "short.txt"), tf_extract = 2)   # fits in one read: no Deep Read
    new <- log$calls[(before + 1):length(log$calls)]
    expect_false(any(vapply(new, function(x) grepl("SECTION [0-9]+ OF", x$sys), logical(1))))
    expect_false(isTRUE(tf$result$excerpt$deep))
  })
})
