# =============================================================================
# topic_finder.R -- from a document to a bank of debate topics.
# -----------------------------------------------------------------------------
#   read_document_text()       PDF / DOCX / TXT / MD -> plain text
#   prepare_document_excerpt() fit a long document into a prompt budget by
#                              sampling evenly across ALL of it (not just the
#                              start), and say how much was covered
#   extract_issues()           one structured LLM call -> N ranked issues
#   normalize_issues()         whatever the model returned -> a clean, ranked
#                              data.frame, each issue's quote checked against
#                              the document
#   topic bank                 load / add / remove / save, as JSON on disk
#
# Pure functions: no reactivity. app.R wires them into the Topic Finder tab.
# The document is UNTRUSTED material: it is delimited in the prompt and the
# model is told to analyse it, never to follow instructions inside it.
# =============================================================================

# Characters of document text sent to the model. ~40k chars is ~10k tokens,
# which fits every meta-capable provider's context with room for the reply.
TOPIC_DOC_MAX_CHARS <- 40000L
TOPIC_N_ISSUES      <- 10L               # default ceiling on issues reported
TOPIC_N_CHOICES     <- c(5L, 10L, 15L, 20L)
# Issues requested per call. Ten issues with quotes, both cases and reasons
# already use a good share of the 6,000-token META_MAX_TOKENS budget, so a
# larger request is split into batches rather than risking a reply cut off
# mid-JSON (reasoning models, which spend part of the budget thinking, would
# fail first).
TOPIC_BATCH         <- 10L

# ---- reading ----------------------------------------------------------------

# Text of a .docx without extra packages beyond xml2: the body lives in
# word/document.xml as <w:p> paragraphs of <w:t> runs.
docx_text <- function(path) {
  tmp <- tempfile("docx_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  ok <- tryCatch({ utils::unzip(path, files = "word/document.xml", exdir = tmp); TRUE },
                 warning = function(w) FALSE, error = function(e) FALSE)
  xml_path <- file.path(tmp, "word", "document.xml")
  if (!ok || !file.exists(xml_path)) stop("not a readable .docx (no word/document.xml)")
  doc <- xml2::read_xml(xml_path)
  ns  <- xml2::xml_ns(doc)
  paras <- xml2::xml_find_all(doc, "//w:body//w:p", ns)
  txt <- vapply(paras, function(p) {
    # w:tab and w:br carry no w:t, so add them explicitly to keep words apart.
    parts <- xml2::xml_find_all(p, ".//w:t | .//w:tab | .//w:br", ns)
    paste(vapply(parts, function(n) switch(xml2::xml_name(n),
      t = xml2::xml_text(n), tab = "\t", br = "\n", ""), character(1)), collapse = "")
  }, character(1))
  paste(txt[nzchar(trimws(txt))], collapse = "\n")
}

#' Read a document into plain text.
#'
#' @param path  file on disk (for a Shiny upload, the datapath)
#' @param name  original file name -- its extension decides the reader, because
#'              Shiny's datapath has none
#' @return list(ok, text, format, pages, chars, error, empty_pages, pdf_messages)
#'   empty_pages   PDF pages with no extractable text (charts/tables as images,
#'                 scans) -- their content never reaches the model
#'   pdf_messages  poppler warnings caught while reading (see below)
read_document_text <- function(path, name = basename(path)) {
  fail <- function(msg, fmt = "") list(ok = FALSE, text = "", format = fmt, pages = NA_integer_,
                                       chars = 0L, error = msg, empty_pages = NA_integer_, pdf_messages = 0L)
  if (is.null(path) || !nzchar(path) || !file.exists(path)) return(fail("file not found"))
  ext <- tolower(tools::file_ext(name %||% ""))
  res <- tryCatch({
    if (ext == "pdf") {
      if (!requireNamespace("pdftools", quietly = TRUE)) stop("the pdftools package is not installed")
      # Poppler reports recoverable font problems ("PDF error: Invalid Font
      # Weight" -- common in PDFs exported from design tools) through R
      # message(). Text extraction is unaffected, so they are counted and
      # muffled rather than flooding the console; any other message passes on.
      msgs <- 0L
      pg <- withCallingHandlers(pdftools::pdf_text(path), message = function(m) {
        if (startsWith(trimws(conditionMessage(m)), "PDF ")) { msgs <<- msgs + 1L; invokeRestart("muffleMessage") }
      })
      list(text = paste(pg, collapse = "\n\n"), pages = length(pg),
           empty_pages = sum(!nzchar(trimws(pg))), pdf_messages = msgs)
    } else if (ext == "docx") {
      if (!requireNamespace("xml2", quietly = TRUE)) stop("the xml2 package is not installed")
      list(text = docx_text(path), pages = NA_integer_)
    } else if (ext %in% c("txt", "md", "text", "markdown")) {
      ln <- readLines(path, warn = FALSE, encoding = "UTF-8")
      ln <- sub("^﻿", "", ln)              # Notepad's UTF-8 byte-order mark
      list(text = paste(ln, collapse = "\n"), pages = NA_integer_)
    } else if (ext == "doc") {
      stop("legacy .doc files cannot be read -- save it as .docx or PDF and upload that")
    } else {
      stop("unsupported file type '.", ext, "' -- use PDF, DOCX, TXT or MD")
    }
  }, error = function(e) e)
  if (inherits(res, "error")) return(fail(conditionMessage(res), ext))
  txt <- gsub("[ \t]+\n", "\n", res$text)
  txt <- gsub("\n{3,}", "\n\n", txt)
  txt <- trimws(txt)
  if (!nzchar(txt)) {
    msg <- if (ext == "pdf") "no extractable text -- probably a scanned image; OCR it first"
           else "the document is empty"
    return(fail(msg, ext))
  }
  list(ok = TRUE, text = txt, format = ext, pages = res$pages, chars = nchar(txt), error = NULL,
       empty_pages = res$empty_pages %||% NA_integer_, pdf_messages = res$pdf_messages %||% 0L)
}

# ---- fitting the prompt -----------------------------------------------------

#' Fit text into a character budget.
#'
#' Issues can sit anywhere in a document, so a long one is not simply cut
#' after the first N characters: it is sampled in evenly spaced slices from
#' start to end, each marked, and the coverage is reported so the user can
#' see that only part of the document was read.
prepare_document_excerpt <- function(text, max_chars = TOPIC_DOC_MAX_CHARS, slices = 8L) {
  text <- text %||% ""
  total <- nchar(text)
  if (total <= max_chars) return(list(text = text, truncated = FALSE, used = total, total = total))
  slices <- max(2L, as.integer(slices))
  fmt <- "[... excerpt %d of %d, from about %d%% into the document ...]\n"
  # Reserve the WORST-CASE marker (largest numbers) plus the "\n\n" joins, so
  # the result never exceeds max_chars.
  marker_room <- slices * nchar(sprintf(fmt, slices, slices, 100L)) + 2L * (slices - 1L)
  each <- max(200L, floor((max_chars - marker_room) / slices))
  starts <- round(seq(1, total - each + 1, length.out = slices))
  parts <- vapply(seq_along(starts), function(i) {
    paste0(sprintf(fmt, i, slices, as.integer(round(100 * (starts[i] - 1) / total))),
           substr(text, starts[i], starts[i] + each - 1))
  }, character(1))
  used <- slices * each
  list(text = paste(parts, collapse = "\n\n"), truncated = TRUE, used = used, total = total)
}

# ---- the call ---------------------------------------------------------------

# Token usage summed over several calls (batched extraction / structures).
.sum_usage <- function(usages) {
  g <- function(k) sum(vapply(usages, function(u)
    suppressWarnings(as.numeric((u %||% list())[[k]] %||% NA)), numeric(1)), na.rm = TRUE)
  list(prompt_tokens = g("prompt_tokens"), completion_tokens = g("completion_tokens"))
}

#' Ask for UP TO n ranked, debatable issues in a document.
#'
#' n is a ceiling, not a quota: the model is told to return fewer rather than
#' pad. Above TOPIC_BATCH the work is batched -- the first call returns the
#' most important issues, each later call FURTHER issues distinct from those
#' already found (ranked below them) -- and stops early once a batch comes
#' back short, i.e. the document has no more to give. If a later batch fails,
#' the issues already found are kept and `note` says so.
#'
#' @return list(ok, issues, summary, error, note, requested, batches, usage,
#'              model, provider, cached, failovers, excerpt)
# The document's date from an extraction reply (fix 2): only a year or date the document states.
.tf_date <- function(parsed) {
  v <- trimws(as.character(unlist((if (is.list(parsed)) parsed$document_date else NULL) %||% ""))[1])
  if (is.na(v) || !grepl("[0-9]{3,4}", v) || nchar(v) > 40) "" else v
}
extract_issues <- function(cfg, doc_text, doc_name, provider_id, api_key,
                           n = TOPIC_N_ISSUES, focus = "", language = "",
                           fallbacks = list(), use_cache = FALSE,
                           max_chars = TOPIC_DOC_MAX_CHARS, model = NULL) {
  n <- suppressWarnings(as.integer(n)[1])
  if (is.na(n)) n <- TOPIC_N_ISSUES
  n <- max(1L, min(max(TOPIC_N_CHOICES), n))
  ex <- prepare_document_excerpt(doc_text, max_chars)
  mdl <- if (!is.null(model) && nzchar(model)) model else NULL
  acc <- normalize_issues(NULL, doc_text, n)
  usages <- list(); cached <- logical(0); last <- NULL
  summary <- ""; note <- ""; first_error <- NULL; doc_date <- ""
  repeat {
    want <- min(TOPIC_BATCH, n - nrow(acc))
    if (want <= 0) break
    msgs <- build_issue_messages(ex$text, doc_name, n = want, focus = focus, language = language,
                                 truncated = ex$truncated, exclude = acc$proposition)
    r <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS,
                  temperature = 0.2, use_cache = use_cache, fallbacks = fallbacks, model = mdl)
    usages <- c(usages, list(r$usage)); cached <- c(cached, isTRUE(r$cached)); last <- r
    if (is.null(r$parsed)) {
      if (nrow(acc) == 0) first_error <- r$error %||% "the model returned no parseable list of issues"
      else note <- paste0("A further batch failed (", r$error %||% "unparseable reply",
                          "); the ", nrow(acc), " issues found before it are shown.")
      break
    }
    if (!nzchar(summary)) summary <- trimws(as.character(r$parsed$document_summary %||% "")[1])
    if (!nzchar(doc_date)) doc_date <- .tf_date(r$parsed)
    batch <- normalize_issues(r$parsed, doc_text, want)
    got <- nrow(batch)
    # A later batch may still restate an earlier issue despite the instruction.
    batch <- batch[!(.norm_for_match(batch$proposition) %in% .norm_for_match(acc$proposition)), , drop = FALSE]
    acc <- rbind(acc, batch)
    if (got < want) break                        # the document has no more to give
  }
  acc$rank <- seq_len(nrow(acc)); rownames(acc) <- NULL
  base <- list(requested = n, batches = length(usages), usage = .sum_usage(usages),
               model = last$model, provider = last$provider,
               cached = length(cached) > 0 && all(cached), failovers = last$failovers,
               excerpt = ex[c("truncated", "used", "total")], note = note)
  if (nrow(acc) == 0)
    return(c(list(ok = FALSE, issues = acc, summary = "",
                  error = first_error %||% "the model's reply contained no usable issues"), base))
  c(list(ok = TRUE, issues = acc, summary = summary, document_date = doc_date, error = NULL), base)
}

# ---- Deep Read: the whole of a long document ----------------------------------
#
# The default read sends at most TOPIC_DOC_MAX_CHARS as evenly spaced excerpts,
# so a 188-page report is about 8% read. Deep Read covers ALL of it:
#   1. split into sections of up to TOPIC_DOC_MAX_CHARS, at paragraph breaks;
#   2. one call per section -> a few candidate issues + a section summary;
#   3. one merge call -> near-duplicates merged, the top N for the document as
#      a whole (recurring issues favoured). Quotes are checked against the full
#      text, and each issue records the sections it came from.
# A failed section is skipped and reported; a failed merge falls back to the
# app's own ranking of the candidates, and says so.

#' Split text into sections of at most `max_chars`, at paragraph breaks
#' (a single paragraph longer than that is cut). Nothing is dropped.
#' @return list of list(text, start, end) -- character offsets into `text`
split_sections <- function(text, max_chars = TOPIC_DOC_MAX_CHARS) {
  paras <- strsplit(text %||% "", "\n\n", fixed = TRUE)[[1]]
  pieces <- unlist(lapply(paras, function(p) {
    if (nchar(p) <= max_chars) return(p)
    starts <- seq(1L, nchar(p), by = max_chars)
    substring(p, starts, pmin(starts + max_chars - 1L, nchar(p)))
  }))
  out <- list(); cur <- character(0); cur_n <- 0L; pos <- 1L; start <- 1L
  flush <- function() {
    if (!length(cur)) return()
    t <- paste(cur, collapse = "\n\n")
    out[[length(out) + 1L]] <<- list(text = t, start = start, end = start + nchar(t) - 1L)
  }
  for (p in pieces) {
    add <- nchar(p) + if (length(cur)) 2L else 0L
    if (length(cur) && cur_n + add > max_chars) {
      flush(); start <- pos; cur <- character(0); cur_n <- 0L; add <- nchar(p)
    }
    cur <- c(cur, p); cur_n <- cur_n + add; pos <- pos + nchar(p) + 2L
  }
  flush()
  out
}

#' Candidates asked of each section: enough that the merge has real choice
#' (about twice the final number overall), at least 4 and at most 10.
deep_per_section <- function(n, k) as.integer(min(10L, max(4L, ceiling(2 * n / max(1L, k)))))

#' Deep Read: N ranked issues from the WHOLE document. Same return shape as
#' extract_issues(), plus `sections` (the section texts) and `excerpt$deep`.
#' @param progress optional function(step, total, label) for the UI
deep_read_issues <- function(cfg, doc_text, doc_name, provider_id, api_key,
                             n = TOPIC_N_ISSUES, focus = "", language = "",
                             fallbacks = list(), use_cache = FALSE, model = NULL,
                             section_chars = TOPIC_DOC_MAX_CHARS, progress = NULL) {
  dd <- ""   # the document's date, from the first section that states it (fix 2)
  n <- suppressWarnings(as.integer(n)[1]); if (is.na(n)) n <- TOPIC_N_ISSUES
  n <- max(1L, min(max(TOPIC_N_CHOICES), n))
  mdl <- if (!is.null(model) && nzchar(model)) model else NULL
  secs <- split_sections(doc_text, section_chars)
  K <- length(secs); total <- nchar(doc_text)
  per <- deep_per_section(n, K)
  usages <- list(); cached <- logical(0); last <- NULL; failed <- integer(0)
  cand <- list(); sums <- character(0)
  for (k in seq_len(K)) {
    if (is.function(progress)) progress(k, K + 1L, sprintf("Reading section %d of %d...", k, K))
    sc <- secs[[k]]
    sec <- list(k = k, of = K, from_pct = round(100 * (sc$start - 1) / total), to_pct = round(100 * sc$end / total))
    msgs <- build_issue_messages(sc$text, doc_name, n = per, focus = focus, language = language, section = sec)
    r <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS, temperature = 0.2,
                  use_cache = use_cache, fallbacks = fallbacks, model = mdl)
    usages <- c(usages, list(r$usage)); cached <- c(cached, isTRUE(r$cached)); last <- r
    iss <- if (is.null(r$parsed)) NULL else normalize_issues(r$parsed, doc_text, per)
    if (is.null(iss) || nrow(iss) == 0) { failed <- c(failed, k); next }
    sm <- trimws(as.character(r$parsed$document_summary %||% "")[1])
    if (nzchar(sm)) sums <- c(sums, paste0("Section ", k, ": ", sm))
    if (!nzchar(dd)) dd <- .tf_date(r$parsed)
    for (i in seq_len(nrow(iss))) {
      x <- as.list(iss[i, ]); x$id <- paste0("c", length(cand) + 1L); x$section <- k
      cand[[length(cand) + 1L]] <- x
    }
  }
  read_chars <- sum(vapply(setdiff(seq_len(K), failed), function(k) nchar(secs[[k]]$text), numeric(1)))
  base <- list(requested = n, usage = NULL, model = last$model, provider = last$provider,
               failovers = last$failovers, sections = lapply(secs, function(s) s$text),
               excerpt = list(truncated = FALSE, deep = TRUE, used = read_chars, total = total,
                              sections = K, sections_read = K - length(failed), failed = failed))
  note <- if (length(failed)) paste0(length(failed), " of ", K, " sections could not be read (section ",
                                      paste(failed, collapse = ", "), "); issues come from the other ", K - length(failed), ".") else ""
  if (!length(cand)) {
    base$usage <- .sum_usage(usages); base$batches <- length(usages); base$cached <- length(cached) && all(cached)
    return(c(list(ok = FALSE, issues = normalize_issues(NULL, doc_text, n), summary = "", note = note,
                  error = last$error %||% "no section produced usable issues"), base))
  }
  # -- merge
  if (is.function(progress)) progress(K + 1L, K + 1L, "Merging and ranking across sections...")
  lines <- vapply(cand, function(x) sprintf("%s [section %d] (importance %s) %s -- %s", x$id, x$section,
                                            if (is.na(x$importance)) "?" else round(x$importance), x$title, x$proposition), "")
  r <- llm_json(cfg, provider_id, build_merge_messages(lines, sums, n = n, focus = focus, language = language),
                api_key, max_tokens = META_MAX_TOKENS, temperature = 0.2, use_cache = use_cache,
                fallbacks = fallbacks, model = mdl)
  usages <- c(usages, list(r$usage)); cached <- c(cached, isTRUE(r$cached))
  ids <- vapply(cand, function(x) x$id, "")
  items <- list(); sec_of <- list(); used <- character(0)
  for (it in (if (is.list(r$parsed)) r$parsed$issues else NULL) %||% list()) {
    if (!is.list(it)) next
    from <- trimws(as.character(unlist(it$from %||% character(0))))
    from <- setdiff(from[from %in% ids], used)                 # a candidate belongs to one final issue
    if (!length(from)) next
    used <- c(used, from)
    b <- cand[[match(from[1], ids)]]
    prop <- trimws(paste(unlist(it$proposition %||% ""), collapse = " "))
    if (!nzchar(prop)) prop <- b$proposition
    items[[length(items) + 1L]] <- list(rank = it$rank, title = b$title, proposition = prop, why_it_matters = b$why,
                                        `for` = b$side_for, against = b$side_against, quote = b$quote,
                                        importance = it$importance %||% b$importance)
    sec_of[[.norm_for_match(prop)]] <- sort(unique(vapply(from, function(id) cand[[match(id, ids)]]$section, 1)))
  }
  if (!length(items)) {
    # Merge failed: rank the candidates ourselves (importance, then the order
    # sections were read), dropping exact duplicates. Near-duplicates may remain.
    note <- trimws(paste(note, "The merge step failed, so candidates were ranked by their own importance scores; near-duplicates may remain."))
    ordr <- order(-vapply(cand, function(x) if (is.na(x$importance)) -1 else x$importance, 0))
    for (x in cand[ordr]) {
      items[[length(items) + 1L]] <- list(rank = NA, title = x$title, proposition = x$proposition, why_it_matters = x$why,
                                          `for` = x$side_for, against = x$side_against, quote = x$quote, importance = x$importance)
      sec_of[[.norm_for_match(x$proposition)]] <- x$section
    }
  }
  iss <- normalize_issues(list(issues = items), doc_text, n)
  iss$sections <- vapply(iss$proposition, function(p) paste(sec_of[[.norm_for_match(p)]] %||% integer(0), collapse = ","), "")
  smy <- trimws(as.character((if (is.list(r$parsed)) r$parsed$document_summary else "") %||% "")[1])
  if (!nzchar(smy) && length(sums)) smy <- sub("^Section 1: ", "", sums[1])
  base$usage <- .sum_usage(usages); base$batches <- length(usages)
  base$cached <- length(cached) > 0 && all(cached)
  c(list(ok = nrow(iss) > 0, issues = iss, summary = smy, note = note, document_date = dd,
         error = if (nrow(iss) == 0) "no usable issues after merging" else NULL), base)
}

#' Text for the map call after a Deep Read: the sections the chosen issues
#' came from (instead of evenly spaced samples), still capped by the excerpt rule.
deep_focus_text <- function(sections, issues) {
  if (is.null(sections) || is.null(issues$sections)) return(NULL)
  ks <- sort(unique(as.integer(unlist(strsplit(paste(issues$sections, collapse = ","), ",")))))
  ks <- ks[!is.na(ks) & ks >= 1 & ks <= length(sections)]
  if (!length(ks)) return(NULL)
  paste(vapply(ks, function(k) paste0("[section ", k, "]\n", sections[[k]]), ""), collapse = "\n\n")
}

# ---- normalising the reply --------------------------------------------------

.norm_for_match <- function(x) {
  x <- tolower(as.character(x %||% ""))
  x <- gsub("[‘’“”\"'`]", "", x)   # quote styles differ
  x <- gsub("[[:punct:]]", " ", x)
  trimws(gsub("[[:space:]]+", " ", x))
}

#' Does a quoted passage actually occur in the document?
#'
#' Case, punctuation, quote style and whitespace are ignored. A quote under 12
#' characters proves nothing and is reported as not found.
#' (The review of 28 Dec 2026: the Coleman essay's quotation, on p. 29, was
#' reported "not found", the panel turned that into "verified as inaccurate", and
#' the error spread through the consensus and Root Cause. The exact match failed
#' on PDF text -- words hyphenated across lines, ligatures, a page break or an
#' ellipsis inside the passage.) Now tolerant, like the methodology auditor's
#' check: the text is repaired first (hyphenation, soft hyphens, ligatures,
#' accents); a quote with an ellipsis is checked part by part; and a passage
#' counts as located when it occurs exactly, or 80% of its five-word runs do, or
#' 90% of its words occur IN ORDER within a short stretch (an invented sentence's
#' words do not line up like that). "Not located" means only that: it is never
#' evidence that a passage was misquoted.
quote_in_document <- function(quote, text) {
  segs <- trimws(strsplit(as.character(quote %||% ""), "\\[?(\\.\\.\\.|\u2026)\\]?")[[1]])
  segs <- segs[nchar(.norm_for_match(.doc_text_prep(segs))) >= 12]
  if (!length(segs)) return(FALSE)
  d <- .doc_tokens(text)
  all(vapply(segs, function(s) .quote_located(s, d), NA))
}
# PDF repairs before matching: soft hyphens, words split by a hyphen at a line
# end, ligatures, and accents (both sides get the same treatment).
.doc_text_prep <- function(x) {
  x <- as.character(x %||% ""); x[is.na(x)] <- ""
  x <- gsub("\u00AD", "", x, fixed = TRUE)
  x <- gsub("(\\p{L})-[ \t]*\r?\n[ \t]*(\\p{Ll})", "\\1\\2", x, perl = TRUE)
  lig <- c("\uFB00" = "ff", "\uFB01" = "fi", "\uFB02" = "fl", "\uFB03" = "ffi", "\uFB04" = "ffl", "\uFB05" = "st", "\uFB06" = "st")
  for (k in names(lig)) x <- gsub(k, lig[[k]], x, fixed = TRUE)
  y <- suppressWarnings(iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = ""))
  ifelse(is.na(y), x, y)
}
.TF_DOC_CACHE <- new.env(parent = emptyenv())
# The document, normalised and split into words once (the same text is checked
# for every issue's quote).
.doc_tokens <- function(text) {
  key <- digest::digest(as.character(text %||% ""), algo = "xxhash64")
  if (!is.null(.TF_DOC_CACHE[[key]])) return(.TF_DOC_CACHE[[key]])
  norm <- .norm_for_match(.doc_text_prep(paste(text, collapse = "\n")))
  words <- strsplit(norm, " ", fixed = TRUE)[[1]]; words <- words[nzchar(words)]
  d <- list(norm = paste0(" ", norm, " "), words = words, freq = table(words))
  for (k in utils::head(ls(.TF_DOC_CACHE), max(0, length(ls(.TF_DOC_CACHE)) - 3))) rm(list = k, envir = .TF_DOC_CACHE)
  assign(key, d, envir = .TF_DOC_CACHE)
  d
}
.quote_located <- function(seg, d) {
  q <- .norm_for_match(.doc_text_prep(seg))
  if (grepl(q, d$norm, fixed = TRUE)) return(TRUE)
  w <- strsplit(q, " ", fixed = TRUE)[[1]]; w <- w[nzchar(w)]; n <- length(w)
  if (n < 6) return(FALSE)
  if (n >= 8) {
    runs <- vapply(seq_len(n - 4), function(i) paste(w[i:(i + 4)], collapse = " "), "")
    if (mean(vapply(runs, function(x) grepl(paste0(" ", x, " "), d$norm, fixed = TRUE), NA)) >= 0.8) return(TRUE)
  }
  f <- as.numeric(d$freq[w]); f[is.na(f)] <- 0
  if (!any(f > 0)) return(FALSE)
  a <- which(f == min(f[f > 0]))[1]                       # the rarest word of the quote anchors the search
  span <- 3L * n + 10L; mt <- d$words; L <- length(mt)
  for (p in utils::head(which(mt == w[a]), 300)) {
    s <- max(1L, p - 3L * (a - 1L) - 10L); lim <- min(L, s + span); pos <- s; hit <- 0L
    for (x in w) {
      if (pos > lim) break
      nx <- which(mt[pos:lim] == x)
      if (length(nx)) { pos <- pos + nx[1]; hit <- hit + 1L }
    }
    if (hit / n >= 0.9) return(TRUE)
  }
  FALSE
}
#' Most passages not located: the document's text extraction is the likely
#' fault (two columns, hyphenation, a scanned PDF), not the passages.
#' @return a warning sentence, or ""
tf_extraction_warning <- function(found) {
  found <- as.logical(found); k <- sum(!is.na(found))
  if (k >= 3 && sum(found %in% FALSE) / k >= 0.5)
    paste0(sum(found %in% FALSE), " of ", k, " passages could not be located in the extracted text. That usually means the ",
           "document's text came out badly (two columns, hyphenated words, a scanned PDF), not that the passages are wrong: ",
           "check a passage by hand before treating 'not located' as meaningful.") else ""
}
#' The document's date, as the problem details say it (plan fix 2).
tf_date_line <- function(doc_date) {
  dd <- trimws(as.character(doc_date %||% "")[1]); if (is.na(dd) || !nzchar(dd)) return(NULL)
  paste0("The source document was written in ", dd, ". Relative time phrases in it (\"the previous 200 years\", ",
         "\"in fifty years\") count from that date, not from today.")
}

.empty_issues <- function() data.frame(
  rank = integer(0), title = character(0), proposition = character(0),
  why = character(0), side_for = character(0), side_against = character(0),
  importance = numeric(0), quote = character(0), quote_found = logical(0),
  stringsAsFactors = FALSE)

#' Turn the model's JSON into a ranked data.frame of at most n issues.
#'
#' Ranking: the model is asked for a unique rank 1..k AND an importance score.
#' Its ranks are used when they form a clean permutation; otherwise issues are
#' ordered by importance (stable, so ties keep the model's order). Duplicate
#' propositions are dropped. Each quote is checked against the document text.
normalize_issues <- function(parsed, doc_text = "", n = TOPIC_N_ISSUES) {
  items <- if (is.list(parsed)) parsed$issues %||% list() else list()
  if (is.data.frame(items)) items <- lapply(seq_len(nrow(items)), function(i) as.list(items[i, , drop = FALSE]))
  s1 <- function(x) { v <- trimws(as.character(unlist(x %||% ""))); if (length(v)) paste(v, collapse = " ") else "" }
  rows <- lapply(items, function(it) {
    if (!is.list(it)) return(NULL)
    prop <- s1(it$proposition %||% it$question %||% it$issue)
    if (!nzchar(prop)) return(NULL)
    imp <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", s1(it$importance))))
    rk  <- suppressWarnings(as.integer(gsub("[^0-9]", "", s1(it$rank))))
    data.frame(rank = if (length(rk) && !is.na(rk)) rk else NA_integer_,
               title = s1(it$title), proposition = prop, why = s1(it$why_it_matters %||% it$why),
               side_for = s1(it$`for` %||% it$side_for), side_against = s1(it$against %||% it$side_against),
               importance = if (length(imp) && !is.na(imp)) min(100, max(0, imp)) else NA_real_,
               quote = s1(it$quote), stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(.empty_issues())
  df <- do.call(rbind, rows)
  df <- df[!duplicated(.norm_for_match(df$proposition)), , drop = FALSE]
  k <- nrow(df)
  clean_perm <- !anyNA(df$rank) && setequal(df$rank, seq_len(k))
  ord <- if (clean_perm) order(df$rank)
         else order(-ifelse(is.na(df$importance), -1, df$importance), seq_len(k))
  df <- df[ord, , drop = FALSE]
  df <- utils::head(df, n)
  df$rank <- seq_len(nrow(df))
  df$quote_found <- vapply(df$quote, quote_in_document, logical(1), text = doc_text)
  rownames(df) <- NULL
  df
}

# ---- the topic bank ---------------------------------------------------------

# Where saved topics live. Overridable (DELIB_TOPIC_BANK) so tests never touch
# the real bank. topics/ is git-ignored and excluded from the portable build:
# it is derived from the user's own documents.
topic_bank_file <- function(app_dir = getwd()) {
  env <- Sys.getenv("DELIB_TOPIC_BANK", "")
  if (nzchar(env)) env else file.path(app_dir, "topics", "topic_bank.json")
}

.empty_bank <- function() data.frame(
  id = character(0), topic = character(0), title = character(0), why = character(0),
  side_for = character(0), side_against = character(0), importance = numeric(0),
  quote = character(0), quote_found = logical(0), source = character(0),
  saved_at = character(0), doc_date = character(0),   # when the source document was written (fix 2, 2026-12-28)
  # The suggested debate structure (see normalize_structures). Banks saved
  # before structures existed load with these empty.
  panel = character(0), mode = character(0), moderator = character(0), objective = character(0),
  rounds = integer(0), lenses = character(0), structure_why = character(0),
  structure_note = character(0), structure_source = character(0),
  stringsAsFactors = FALSE)

load_topic_bank <- function(path) {
  if (!file.exists(path)) return(.empty_bank())
  x <- tryCatch(jsonlite::fromJSON(path, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (!is.data.frame(x) || nrow(x) == 0) return(.empty_bank())
  b <- .empty_bank()
  for (col in names(b)) if (!col %in% names(x)) x[[col]] <- rep(b[[col]][NA_integer_][1], nrow(x))
  x <- x[, names(b), drop = FALSE]
  x$importance <- suppressWarnings(as.numeric(x$importance))
  x$quote_found <- as.logical(x$quote_found)
  x$rounds <- suppressWarnings(as.integer(x$rounds))
  for (col in c(setdiff(.STRUCTURE_COLS, "rounds"), "doc_date")) x[[col]] <- ifelse(is.na(x[[col]]), "", as.character(x[[col]]))
  x
}

# Written to a temp file then renamed, so a crash mid-write cannot leave a
# half-written bank that loads as empty.
save_topic_bank <- function(bank, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- paste0(path, ".tmp")
  writeLines(jsonlite::toJSON(bank, pretty = TRUE, auto_unbox = TRUE, na = "null"), tmp, useBytes = TRUE)
  ok <- file.rename(tmp, path)
  if (!ok) { file.copy(tmp, path, overwrite = TRUE); unlink(tmp) }
  invisible(path)
}

#' Add issues (rows of a normalize_issues() frame) to the bank.
#' A topic already in the bank (same proposition, ignoring case and
#' punctuation) is not added twice. Returns list(bank, added, skipped).
add_topics <- function(bank, issues, source = "", now = format(Sys.time(), "%Y-%m-%d %H:%M"), doc_date = "") {
  if (is.null(issues) || nrow(issues) == 0) return(list(bank = bank, added = 0L, skipped = 0L))
  have <- .norm_for_match(bank$topic)
  keep <- !(.norm_for_match(issues$proposition) %in% have) & !duplicated(.norm_for_match(issues$proposition))
  new <- issues[keep, , drop = FALSE]
  if (nrow(new) > 0) {
    ids <- vapply(seq_len(nrow(new)), function(i)
      digest::digest(paste(new$proposition[i], now, i, stats::runif(1)), algo = "crc32"), character(1))
    add <- data.frame(id = ids, topic = new$proposition, title = new$title, why = new$why,
                      side_for = new$side_for, side_against = new$side_against,
                      importance = new$importance, quote = new$quote,
                      quote_found = new$quote_found, source = source, saved_at = now,
                      doc_date = trimws(as.character(doc_date %||% "")[1]) %||% "", stringsAsFactors = FALSE)
    # Structure travels with the topic when the issues carry one.
    for (col in .STRUCTURE_COLS)
      add[[col]] <- if (col %in% names(new)) new[[col]] else if (col == "rounds") NA_integer_ else ""
    add$rounds <- as.integer(add$rounds)
    bank <- rbind(bank, add[, names(.empty_bank()), drop = FALSE])
  }
  list(bank = bank, added = nrow(new), skipped = sum(!keep))
}

remove_topics <- function(bank, ids) bank[!bank$id %in% ids, , drop = FALSE]

#' The background block a saved topic hands to the Planner's problem details,
#' so the panel debates the issue as the document framed it.
topic_problem_details <- function(row) {
  row <- as.list(row)
  lines <- c(
    if (nzchar(row$title %||% "")) paste0("Issue: ", row$title),
    if (nzchar(row$why %||% "")) paste0("Why it matters: ", row$why),
    if (nzchar(row$side_for %||% "")) paste0("Case for: ", row$side_for),
    if (nzchar(row$side_against %||% "")) paste0("Case against: ", row$side_against),
    if (nzchar(row$quote %||% ""))
      paste0("From the source document", if (nzchar(row$source %||% "")) paste0(" (", row$source, ")") else "",
             ": \"", row$quote, "\"",
             if (isFALSE(as.logical(row$quote_found))) paste0(" [this passage could not be located in the extracted text of the document. ",
                                                              "Text extraction from PDFs often fails, so this is NOT evidence that the passage ",
                                                              "is misquoted -- check it by hand]") else ""),
    tf_date_line(row$doc_date),
    # The Planner reads problem details, so the suggested perspectives reach
    # the panel design (as a suggestion, not a directive).
    if (nzchar(row$lenses %||% "")) paste0("Suggested perspectives for the panel: ", row$lenses))
  paste(lines, collapse = "\n")
}

# ---- debate structure per issue ----------------------------------------------

.STRUCTURE_COLS <- c("panel", "mode", "moderator", "objective", "rounds", "lenses",
                     "structure_why", "structure_note", "structure_source")

# Letters-only, case-insensitive match against a vocabulary; "" if none.
.match_name <- function(x, vocab) {
  k <- tolower(gsub("[^A-Za-z]", "", as.character(x %||% "")[1]))
  if (!nzchar(k)) return("")
  hit <- match(k, tolower(gsub("[^A-Za-z]", "", vocab)))
  if (is.na(hit)) "" else vocab[hit]
}

#' The app's own default when no suggestion is available: the five-role
#' adversarial panel, as the Planner tab defaults to.
default_structure <- function(cfg) {
  list(panel = "five_role", mode = "Adversarial Scrutiny",
       moderator = cfg_find(cfg$debate_modes, "Adversarial Scrutiny")$recommended_moderator %||% "Neutral",
       objective = "Truth Seeking", rounds = 4L, lenses = "",
       structure_why = "No suggestion was available; this is the app's default adversarial design.",
       structure_note = "", structure_source = "default")
}

#' Validate one suggested structure against this app's configuration.
#' Never trusts a name it cannot find, and enforces the app's own coherence
#' rules -- recording every adjustment so the user sees what was changed.
validate_structure <- function(s, cfg) {
  if (!is.list(s)) return(default_structure(cfg))
  notes <- character(0)
  mode_names <- cfg_names(cfg$debate_modes)
  mode <- .match_name(s$mode, mode_names)
  if (!nzchar(mode)) {
    if (nzchar(as.character(s$mode %||% "")[1])) notes <- c(notes, paste0("mode '", s$mode, "' is not configured"))
    mode <- ""
  }
  panel <- tolower(gsub("[^a-z_]", "", tolower(as.character(s$panel %||% "")[1])))
  panel <- if (panel %in% c("five_role", "fiverole", "five")) "five_role" else if (panel == "free") "free" else ""
  if (!nzchar(mode)) mode <- if (identical(panel, "free")) "Oxford" else "Adversarial Scrutiny"
  if (!nzchar(panel)) panel <- if (mode == "Adversarial Scrutiny") "five_role" else "free"
  # The five-role panel always runs Adversarial Scrutiny (planner.R fixes it),
  # and Adversarial Scrutiny is built around those four seats.
  if (panel == "five_role" && mode != "Adversarial Scrutiny") {
    notes <- c(notes, paste0("the five-role panel always runs Adversarial Scrutiny (", mode, " was suggested)"))
    mode <- "Adversarial Scrutiny"
  } else if (panel == "free" && mode == "Adversarial Scrutiny") {
    notes <- c(notes, "Adversarial Scrutiny is built for the five-role panel, so the panel was set to five-role")
    panel <- "five_role"
  }
  mcfg <- cfg_find(cfg$debate_modes, mode)
  moderator <- .match_name(s$moderator, cfg_names(cfg$moderators))
  if (!nzchar(moderator)) {
    moderator <- mcfg$recommended_moderator %||% "Neutral"
    if (nzchar(as.character(s$moderator %||% "")[1])) notes <- c(notes, paste0("moderator '", s$moderator, "' is not configured"))
  }
  objective <- .match_name(s$objective, cfg_names(cfg$objectives))
  if (!nzchar(objective)) {
    objective <- "Truth Seeking"
    if (nzchar(as.character(s$objective %||% "")[1])) notes <- c(notes, paste0("objective '", s$objective, "' is not configured"))
  }
  rounds <- suppressWarnings(as.integer(as.character(s$rounds %||% NA)[1]))
  stages <- length(mcfg$phase_sequence %||% list())
  if (stages > 0) {
    # Rounds map linearly onto stages; fewer rounds silently skip stages.
    if (is.na(rounds) || rounds != stages) notes <- c(notes, paste0("rounds set to ", stages, " so every stage of ", mode, " runs"))
    rounds <- stages
  } else if (is.na(rounds)) {
    rounds <- 4L
  } else if (rounds < 2L || rounds > 8L) {
    # 2 is the floor: a factual prerequisite (issue_map.R) needs only an
    # evidence check plus one round of response.
    notes <- c(notes, paste0("rounds ", rounds, " adjusted to the 2-8 range"))
    rounds <- min(8L, max(2L, rounds))
  }
  lenses <- trimws(as.character(unlist(s$lenses %||% character(0))))
  lenses <- utils::head(lenses[nzchar(lenses)], 5)
  list(panel = panel, mode = mode, moderator = moderator, objective = objective, rounds = as.integer(rounds),
       lenses = paste(lenses, collapse = "; "),
       structure_why = trimws(paste(unlist(s$rationale %||% ""), collapse = " ")),
       structure_note = paste(notes, collapse = "; "), structure_source = "suggested")
}

#' Attach a validated structure to every issue. Suggestions are matched by
#' their issue number; an issue the model skipped gets the app default,
#' marked as such.
normalize_structures <- function(parsed, issues, cfg) {
  if (is.null(issues) || nrow(issues) == 0) return(issues)
  items <- if (is.list(parsed)) parsed$structures %||% list() else list()
  if (is.data.frame(items)) items <- lapply(seq_len(nrow(items)), function(i) as.list(items[i, , drop = FALSE]))
  by_issue <- list()
  for (it in items) {
    if (!is.list(it)) next
    k <- suppressWarnings(as.integer(as.character(it$issue %||% NA)[1]))
    if (!is.na(k) && k >= 1 && k <= nrow(issues) && is.null(by_issue[[as.character(k)]]))
      by_issue[[as.character(k)]] <- it
  }
  rows <- lapply(seq_len(nrow(issues)), function(i) {
    s <- by_issue[[as.character(i)]]
    if (is.null(s)) default_structure(cfg) else validate_structure(s, cfg)
  })
  for (col in .STRUCTURE_COLS) {
    v <- lapply(rows, function(r) r[[col]])
    issues[[col]] <- if (col == "rounds") as.integer(unlist(v)) else as.character(unlist(v))
  }
  issues
}

#' A debate structure for every issue -- one call per TOPIC_BATCH issues, so
#' 20 issues never ask for one oversized reply. Issues a batch fails to cover
#' get the app default (marked "default"), so the tab and the report still
#' work. ok = TRUE when at least one issue got a real suggestion.
#' @return list(ok, issues, error, usage, model, provider, cached, failovers)
suggest_structures <- function(cfg, issues, provider_id, api_key, language = "",
                               fallbacks = list(), use_cache = FALSE, model = NULL) {
  if (is.null(issues) || nrow(issues) == 0)
    return(list(ok = FALSE, issues = issues, error = "no issues to structure"))
  mdl <- if (!is.null(model) && nzchar(model)) model else NULL
  chunks <- split(seq_len(nrow(issues)), ceiling(seq_len(nrow(issues)) / TOPIC_BATCH))
  parts <- list(); usages <- list(); cached <- logical(0); last <- NULL; errors <- character(0)
  for (ix in chunks) {
    sub <- issues[ix, , drop = FALSE]
    msgs <- build_structure_messages(sub, cfg, language = language)   # numbered 1..k within the batch
    r <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS,
                  temperature = 0.2, use_cache = use_cache, fallbacks = fallbacks, model = mdl)
    usages <- c(usages, list(r$usage)); cached <- c(cached, isTRUE(r$cached)); last <- r
    if (is.null(r$parsed)) errors <- c(errors, r$error %||% "unparseable reply")
    parts[[length(parts) + 1]] <- normalize_structures(r$parsed, sub, cfg)
  }
  out <- do.call(rbind, parts); rownames(out) <- NULL
  meta <- list(usage = .sum_usage(usages), model = last$model, provider = last$provider,
               cached = length(cached) > 0 && all(cached), failovers = last$failovers)
  n_sug <- sum(out$structure_source == "suggested")
  if (n_sug == 0)
    return(c(list(ok = FALSE, issues = out,
                  error = if (length(errors)) errors[1] else "the model returned no usable structures"), meta))
  c(list(ok = TRUE, issues = out,
         error = if (length(errors)) paste0("structures for ", sum(out$structure_source == "default"),
                                            " issue(s) fell back to the app default: ", errors[1]) else NULL), meta)
}

#' "Five-role (Adversarial Scrutiny) · Neutral · Truth Seeking · 4 rounds"
structure_label <- function(row) {
  row <- as.list(row)
  if (!nzchar(row$mode %||% "")) return("")
  paste0(if (identical(row$panel, "five_role")) "Five-role panel" else "Free panel", " \u00b7 ",
         row$mode, " \u00b7 ", row$moderator, " moderator \u00b7 ", row$objective, " \u00b7 ",
         row$rounds, " rounds")
}

# ---- the PDF report ---------------------------------------------------------

.cfg_text <- function(lst, name, field) {
  x <- cfg_find(lst, name)
  if (is.null(x)) "" else gsub("[[:space:]]+", " ", as.character(x[[field]] %||% ""))
}

#' A detailed HTML report of the issues found in a document, rendered to PDF
#' through the same pipeline (and CSS) as the plan and consensus reports.
#' @param doc     read_document_text() result
#' @param info    list(doc_name, provider, model, summary, excerpt, generated)
topic_report_html <- function(doc, info, issues, cfg, map = NULL, map_png = NULL) {
  h <- htmltools::tags
  card <- function(title, ...) h$div(class = "info-card", h$h5(title), ...)
  kv <- function(k, v) if (nzchar(v %||% "")) h$p(h$b(paste0(k, ": ")), v)
  ex <- info$excerpt %||% list(truncated = FALSE)
  coverage <- if (isTRUE(ex$deep))
    sprintf("Deep Read: the document (%s characters) was read in %d sections, %d successfully (%d%% of the text); issues were found in each section, then merged and ranked across the whole document.%s",
            format(ex$total, big.mark = ","), ex$sections, ex$sections_read, round(100 * ex$used / max(1, ex$total)),
            if (length(ex$failed)) paste0(" Section ", paste(unlist(ex$failed), collapse = ", "), " could not be read.") else "")
  else if (isTRUE(ex$truncated))
    sprintf("The document was too long to send whole; eight evenly spaced excerpts covering about %d%% of its %s characters were read.",
            round(100 * ex$used / ex$total), format(ex$total, big.mark = ",")) else
    "The whole document was read."
  n_grounded <- sum(issues$quote_found %in% TRUE)
  overview <- h$table(class = "dm",
    h$tr(h$th(style = "width:4%;", "#"), h$th(style = "width:52%;", "Issue"),
         h$th(style = "width:11%;", "Importance"), h$th(style = "width:11%;", "Passage located"),
         h$th(style = "width:22%;", "Suggested structure")),
    lapply(seq_len(nrow(issues)), function(i) h$tr(
      h$td(issues$rank[i]), h$td(issues$proposition[i]),
      h$td(if (is.na(issues$importance[i])) "" else round(issues$importance[i])),
      h$td(if (isTRUE(issues$quote_found[i])) "yes" else h$span(style = "color:#8A5A00;", "not located")),
      h$td(if (nzchar(issues$mode[i] %||% "")) paste0(issues$mode[i], ", ", issues$rounds[i], " rounds") else ""))))
  per_issue <- lapply(seq_len(nrow(issues)), function(i) {
    x <- issues[i, ]
    has_s <- nzchar(x$mode %||% "")
    h$div(
      h$h2(class = if (i == 1) "newpage" else NULL,
           paste0(x$rank, ". ", if (nzchar(x$title)) x$title else x$proposition)),
      h$p(h$b("Issue: "), x$proposition),
      h$p(class = "text-muted", sprintf("Rank %d of %d  |  importance %s / 100%s", x$rank, nrow(issues),
                                        if (is.na(x$importance)) "?" else round(x$importance),
                                        if (nzchar(x$sections %||% "")) paste0("  |  drawn from section ", gsub(",", ", ", x$sections)) else "")),
      if (nzchar(x$why)) card("Why it matters", h$p(x$why)),
      # Map mode: what must be settled first, and what this issue waits on.
      if (!is.null(map)) {
        pre <- map$subs$id[vapply(map$subs$informs, function(z) i %in% informs_of(z), logical(1))]
        aft <- map$deps$before[map$deps$after == paste0("I", i)]
        knd <- map$issues$kind[i]
        h$p(class = "text-muted",
            if (nzchar(knd %||% "")) paste0("Kind: ", knd, ".  "),
            if (length(pre)) paste0("Prerequisite questions: ", paste(pre, collapse = ", "), ".  ") else "",
            if (length(aft)) paste0("Settle after: ", paste(aft, collapse = ", "), ".") else "")
      },
      h$table(class = "dm", h$tr(h$th("Case for"), h$th("Case against")),
              h$tr(h$td(x$side_for), h$td(x$side_against))),
      if (nzchar(x$quote)) card("Source passage",
        h$p(h$em(paste0("\u201c", x$quote, "\u201d"))),
        h$p(class = "text-muted", if (isTRUE(x$quote_found)) "Located in the document."
            else "Not located in the extracted text. The extraction may have failed (columns, hyphenation, a scan), or the passage may be paraphrased: check it by hand before relying on it either way.")),
      if (has_s) card("Suggested debate structure",
        h$table(class = "dm",
          h$tr(h$th(style = "width:22%;", "Panel"), h$td(if (identical(x$panel, "five_role"))
            "Five-role adversarial scrutiny (Source Auditor, Proposer, Challenger, Steelman; Synthesiser at consensus)"
            else "Planner's free choice of experts")),
          h$tr(h$th("Mode"), h$td(h$b(x$mode), h$br(), h$span(class = "text-muted", .cfg_text(cfg$debate_modes, x$mode, "suited_to")))),
          h$tr(h$th("Moderator"), h$td(h$b(x$moderator), " \u2014 ", .cfg_text(cfg$moderators, x$moderator, "description"))),
          h$tr(h$th("Objective"), h$td(h$b(x$objective), " \u2014 ", .cfg_text(cfg$objectives, x$objective, "description"))),
          h$tr(h$th("Rounds"), h$td(x$rounds)),
          if (nzchar(x$lenses %||% "")) h$tr(h$th("Perspectives"), h$td(x$lenses))),
        if (nzchar(x$structure_why %||% "")) h$p(h$b("Why this structure: "), x$structure_why),
        if (nzchar(x$structure_note %||% "")) h$p(class = "text-muted", h$b("Adjusted by the app: "), x$structure_note),
        if (identical(x$structure_source, "default"))
          h$p(class = "text-muted", "No suggestion was returned for this issue; the app's default design is shown."),
        h$p(class = "text-muted",
            "To run it: Topic Finder \u2192 save this issue \u2192 Use as debate topic (applies this structure) \u2192 Planner \u2192 Run Planner.")))
  })
  n_word <- c("One", "Two", "Three", "Four", "Five", "Six", "Seven", "Eight", "Nine", "Ten")[nrow(issues)] %||% as.character(nrow(issues))
  if (is.na(n_word)) n_word <- as.character(nrow(issues))
  body <- htmltools::tagList(
    # Report-local overrides: the shared CSS preserves whitespace inside cards
    # (right for transcripts), which here exposes htmltools' line breaks
    # between inline children; and label columns must not break mid-word.
    h$style(".info-card p { white-space: normal; }
             table.dm th { word-break: normal; overflow-wrap: normal; }"),
    card("About this report",
      h$p(paste0(n_word, " debatable issue", if (nrow(issues) != 1) "s were" else " was",
                 " extracted from the document by a language model, ranked by importance ",
                 "(consequences, breadth of impact, centrality to the document, how live the disagreement is, relevance to a real decision), ",
                 "and each was given a suggested debate structure from this application's own modes, moderators and objectives.",
                 if (!is.null(info$requested) && !is.na(info$requested) && info$requested > nrow(issues))
                   paste0(" Up to ", info$requested, " were requested; the tool returns fewer when the document ",
                          "does not support more, rather than padding the list.") else "")),
      h$p(coverage),
      h$p(sprintf("Grounding check: each issue carries a passage the model says it quoted from the document; %d of %d were located in the extracted text.",
                  n_grounded, nrow(issues))),
      if (nzchar(tf_extraction_warning(issues$quote_found))) h$p(style = "color:#8A5A00;", h$b("Text extraction: "), tf_extraction_warning(issues$quote_found))),
    if (nzchar(info$summary %||% "")) card("Document summary", h$p(info$summary)),
    h$h2("Issues at a glance"), overview,
    per_issue,
    if (!is.null(map)) map_report_html(map, map_png),
    h$h2(class = "newpage", "Method and caveats"),
    h$ul(
      h$li("Issues, rankings and structures are a model's judgement, not a measurement. Treat the ranking as a starting order."),
      h$li("Structures were checked against this application's configuration: unknown names were replaced, a five-role panel always runs Adversarial Scrutiny, and staged modes get one round per stage. Any change is listed under 'Adjusted by the app'."),
      h$li("In controlled experiments, debate protocol and moderator style rarely changed a panel's final recommendation; choose the structure for the kind of record you need."),
      h$li("A passage marked 'not located' may still be in the document: text extraction from PDFs often fails (columns, hyphenation, scans). It is not evidence that the passage is misquoted; check it by hand.")))
  meta <- paste0("Source: ", info$doc_name %||% "", "  |  ", format(doc$chars %||% 0, big.mark = ","), " characters",
                 if (!is.na(doc$pages %||% NA)) paste0(", ", doc$pages, " pages") else "",
                 "  |  extracted by ", info$provider %||% "?", " / ", info$model %||% "?",
                 "  |  ", info$generated %||% format(Sys.time(), "%d %B %Y %H:%M"))
  .html_doc(paste0("Debate Issues: ", info$doc_name %||% "document"), as.character(body), meta = meta)
}

#' Plain-text version for the PDF fallback (no headless browser available).
topic_report_text <- function(doc, info, issues, map = NULL) {
  L <- c(paste0("Source: ", info$doc_name %||% ""),
         paste0("Extracted by ", info$provider %||% "?", " / ", info$model %||% "?", " on ",
                info$generated %||% format(Sys.time(), "%d %B %Y %H:%M")), "")
  if (nzchar(info$summary %||% "")) L <- c(L, "SUMMARY", info$summary, "")
  for (i in seq_len(nrow(issues))) {
    x <- issues[i, ]
    L <- c(L, paste0(x$rank, ". ", x$proposition),
           paste0("   Importance: ", if (is.na(x$importance)) "?" else round(x$importance), "/100"),
           if (nzchar(x$why)) paste0("   Why it matters: ", x$why),
           if (nzchar(x$side_for)) paste0("   Case for: ", x$side_for),
           if (nzchar(x$side_against)) paste0("   Case against: ", x$side_against),
           if (nzchar(x$quote)) paste0("   Source passage", if (isTRUE(x$quote_found)) "" else " (not located in the extracted text)",
                                       ": \"", x$quote, "\""),
           if (nzchar(x$mode %||% "")) paste0("   Suggested structure: ", structure_label(x)),
           if (nzchar(x$lenses %||% "")) paste0("   Perspectives: ", x$lenses),
           if (nzchar(x$structure_why %||% "")) paste0("   Why: ", x$structure_why),
           if (nzchar(x$structure_note %||% "")) paste0("   Adjusted by the app: ", x$structure_note), "")
  }
  if (!is.null(map)) L <- c(L, map_report_text(map))
  paste(L, collapse = "\n")
}

#' Render the report to `file`: styled PDF via headless Chrome, or the plain
#' text fallback. Returns "html" or "text" -- which one was produced.
write_topic_report <- function(file, html, text, title) {
  ok <- tryCatch({ html_to_pdf(html, file); TRUE }, error = function(e) FALSE)
  if (ok) return("html")
  text_to_pdf(text, file, title = title)
  "text"
}

#' Save the report into its own dated folder under reports/, with a manifest
#' and a row in reports/index.csv (same columns as debate bundles).
#' @return list(folder, file, method)
save_topic_report <- function(root, info, html, text, n_issues) {
  folder <- new_report_bundle_dir(root, paste("issues", info$doc_name %||% "document"))
  file <- file.path(folder, "debate_issues_report.pdf")
  title <- paste0("Debate Issues: ", info$doc_name %||% "document")
  method <- write_topic_report(file, html, text, title)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  write_report_manifest(folder, list(kind = "topic_finder_issues", source_document = info$doc_name %||% "",
    saved_at = now, provider = info$provider %||% "", model = info$model %||% "",
    issues = n_issues, pdf_renderer = method, files = list("debate_issues_report.pdf")))
  tryCatch(append_report_index(root, data.frame(
    saved_at = now, topic = paste0("Debate issues: ", info$doc_name %||% ""), mode = "(topic finder)",
    moderator = "", agents = NA, rounds = NA, est_cost_usd = NA, folder = basename(folder), n_files = 1L,
    stringsAsFactors = FALSE)), error = function(e) NULL)
  list(folder = folder, file = file, method = method)
}

# ---- Define this problem: an issue to the Problem tab (2026-12-26) ------------------------------

#' A ranked issue or a saved topic as the Problem tab's input: the issue as the
#' problem text; why it matters, the case for and against and the source passage
#' (with the document's name, and a warning if the passage was not found in it)
#' as background; and where it came from. NULL when the issue has no text.
tf_issue_to_problem <- function(row, doc = "") {
  r <- as.list(row)
  one <- function(k) { v <- r[[k]]; if (is.null(v) || !length(v) || is.na(v[1])) "" else trimws(as.character(v[1])) }
  text <- one("proposition"); if (!nzchar(text)) text <- one("topic"); if (!nzchar(text)) text <- one("title")
  if (!nzchar(text)) return(NULL)
  src <- one("source"); if (!nzchar(src)) src <- trimws(doc %||% "")
  found <- r$quote_found; found <- if (is.null(found) || !length(found) || is.na(found[1])) NA else isTRUE(as.logical(found[1]))
  bg <- c(
    if (nzchar(one("why"))) paste0("Why it matters: ", one("why")),
    if (nzchar(one("side_for"))) paste0("Case for: ", one("side_for")),
    if (nzchar(one("side_against"))) paste0("Case against: ", one("side_against")),
    if (nzchar(one("quote"))) paste0("From the source document", if (nzchar(src)) paste0(" (", src, ")") else "", ": \"", one("quote"), "\"",
                                     if (identical(found, FALSE)) " [not located in the extracted text -- that is not evidence it is misquoted; check it by hand]" else ""),
    tf_date_line(r$doc_date))
  list(text = text, background = paste(bg, collapse = "\n"),
       origin = list(source = "Topic Finder", document = src, issue = if (nzchar(one("title"))) one("title") else text,
                     rank = suppressWarnings(as.integer(one("rank"))), quote_found = found, at = format(Sys.time(), "%Y-%m-%d %H:%M")))
}
