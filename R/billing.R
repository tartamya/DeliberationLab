# =============================================================================
# billing.R -- what each stage's report costs the client, and who wrote it for
# whom (the user's request, 2026-12-25)
# -----------------------------------------------------------------------------
# The Billing tab keeps a fee (INR) per project stage -- Problem, Topic finding,
# Planner, Deliberation, Consensus, Root Cause, Invention -- and the author's
# details and the client's name. They are edited in the tab or imported from a
# text file, and saved in prefs/billing.json (git-ignored; the installer leaves
# it out, so no one else's copy carries your details). Every report of a stage
# then carries, under its title:
#   Cost of this report: <rupees>      (bold, 14 pt)
#   Author: name, organisation, email, phone
#   Report requested by: client
# A stage with no fee entered shows no cost line; nothing entered, no block.
# =============================================================================

BILL_STAGES <- c(problem = "Problem", topic = "Topic finding", planner = "Planner", deliberation = "Deliberation",
                 consensus = "Consensus", rootcause = "Root Cause", hypotheses = "Hypotheses", invention = "Invention", options = "Options")
BILL_AUTHOR <- c(name = "Author", organisation = "Organisation", email = "Email", phone = "Phone")

billing_defaults <- function() list(fees = stats::setNames(rep(NA_real_, length(BILL_STAGES)), names(BILL_STAGES)),
                                    author = stats::setNames(as.list(rep("", length(BILL_AUTHOR))), names(BILL_AUTHOR)),
                                    requested_by = "")
billing_file <- function(...) file.path(prefs_dir(...), "billing.json")

#' A billing record with every field present and of the right type.
billing_clean <- function(b) {
  d <- billing_defaults(); b <- if (is.list(b)) b else list()
  fees <- d$fees
  for (k in names(fees)) { v <- suppressWarnings(as.numeric(unlist(b$fees[[k]] %||% NA))[1]); fees[[k]] <- if (length(v) && !is.na(v) && v >= 0) v else NA_real_ }
  # One line each: a client typed over two lines would break the text file (one setting per line).
  one_line <- function(x) trimws(gsub("\\s*[\r\n]+\\s*", ", ", .cae_str(x)))
  au <- d$author; for (k in names(au)) au[[k]] <- one_line(b$author[[k]])
  list(fees = fees, author = au, requested_by = one_line(b$requested_by))
}
billing_read <- function(path = billing_file()) {
  b <- if (file.exists(path)) tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL) else NULL
  billing_clean(b)
}
billing_write <- function(b, path = billing_file()) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  b <- billing_clean(b)
  out <- list(fees = lapply(b$fees, function(v) if (is.na(v)) NULL else v), author = b$author, requested_by = b$requested_by,
              saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  isTRUE(tryCatch({ jsonlite::write_json(out, path, auto_unbox = TRUE, pretty = TRUE, null = "null"); TRUE }, error = function(e) FALSE))
}

#' Rupees with Indian digit grouping: 1250000 -> "12,50,000"; paise only when there are any.
format_inr <- function(x) {
  x <- suppressWarnings(as.numeric(x)); if (!length(x) || is.na(x)) return("")
  neg <- x < 0; x <- abs(round(x, 2)); whole <- floor(x); paise <- round((x - whole) * 100)
  s <- as.character(format(whole, scientific = FALSE, trim = TRUE))
  if (nchar(s) > 3) {
    last3 <- substr(s, nchar(s) - 2, nchar(s)); rest <- substr(s, 1, nchar(s) - 3)
    pairs <- regmatches(rest, gregexpr("(\\d{1,2})(?=(\\d{2})*$)", rest, perl = TRUE))[[1]]
    s <- paste0(paste(pairs, collapse = ","), ",", last3)
  }
  paste0(if (neg) "-" else "", s, if (paise > 0) sprintf(".%02d", paise) else "")
}

# ---- import / export: a plain text file ---------------------------------------------------
#   # comments and blank lines are ignored
#   Problem = 5000
#   Topic finding = 3,000          (commas, "Rs", "INR" or the rupee sign are fine)
#   Author = Name ...  Organisation = ...  Email = ...  Phone = ...  Requested by = ...
.bill_key <- function(k) {
  k <- gsub("[^a-z]", "", tolower(k))
  stage <- c(problem = "problem", problemdefinition = "problem", topic = "topic", topicfinding = "topic", topicfinder = "topic",
             planner = "planner", plan = "planner", deliberation = "deliberation", debate = "deliberation",
             consensus = "consensus", rootcause = "rootcause", rca = "rootcause", invention = "invention",
             hypotheses = "hypotheses", hypothesisregister = "hypotheses", options = "options", optionevaluation = "options")
  author <- c(author = "name", name = "name", authorname = "name", organisation = "organisation", organization = "organisation",
              email = "email", phone = "phone", mobile = "phone", telephone = "phone")
  if (k %in% names(stage)) return(list(kind = "fee", key = stage[[k]]))
  if (k %in% names(author)) return(list(kind = "author", key = author[[k]]))
  if (k %in% c("requestedby", "client", "reportrequestedby")) return(list(kind = "requested_by"))
  NULL
}
#' A billing record from a text file's lines, starting from `b`.
#' @return list(billing, problems = character, read = how many settings were read)
billing_parse_text <- function(lines, b = billing_defaults()) {
  b <- billing_clean(b); probs <- character(0); n <- 0L
  lines <- sub("^\ufeff", "", lines)
  for (ln in trimws(lines)) {
    if (!nzchar(ln) || startsWith(ln, "#")) next
    eq <- regexpr("[=:]", ln)
    if (eq < 1) { probs <- c(probs, paste0("not 'name = value': ", substr(ln, 1, 60))); next }
    k <- trimws(substr(ln, 1, eq - 1)); v <- trimws(substr(ln, eq + 1, nchar(ln)))
    kk <- .bill_key(k)
    if (is.null(kk)) { probs <- c(probs, paste0("unknown name: ", substr(k, 1, 40))); next }
    # An empty value leaves the setting as it is: a file of fees only, or an old
    # export with no client yet, must not wipe what was typed on the tab.
    if (!nzchar(v)) next
    if (identical(kk$kind, "fee")) {
      num <- suppressWarnings(as.numeric(gsub("(?i)(rs\\.?|inr|\u20b9|,|\\s)", "", v, perl = TRUE)))
      if (is.na(num) || num < 0) probs <- c(probs, paste0(k, ": not an amount (", substr(v, 1, 30), ")"))
      else { b$fees[[kk$key]] <- num; n <- n + 1L }
    } else if (identical(kk$kind, "author")) { b$author[[kk$key]] <- v; n <- n + 1L }
    else { b$requested_by <- v; n <- n + 1L }
  }
  list(billing = b, problems = probs, read = n)
}
#' The record as a text file (the import format).
billing_to_text <- function(b) {
  b <- billing_clean(b)
  c("# Deliberation Lab billing -- fees per stage in INR. On import an empty value changes nothing;",
    "# clear a fee or a name on the Billing tab itself.",
    vapply(names(BILL_STAGES), function(k) paste0(BILL_STAGES[[k]], " = ", if (is.na(b$fees[[k]])) "" else format_inr(b$fees[[k]])), ""),
    "", "# Author of the reports, and the client",
    vapply(names(BILL_AUTHOR), function(k) paste0(BILL_AUTHOR[[k]], " = ", b$author[[k]]), ""),
    paste0("Requested by = ", b$requested_by))
}

# ---- on the reports ---------------------------------------------------------------------------
.bill_author_line <- function(b) {
  a <- b$author; parts <- Filter(nzchar, c(a$name, a$organisation, a$email, a$phone))
  if (length(parts)) paste(parts, collapse = " \u00b7 ") else ""
}
#' The block under a report's title, as HTML ("" when nothing is set).
billing_block_html <- function(b, stage) {
  b <- billing_clean(b); fee <- b$fees[[stage]]; au <- .bill_author_line(b)
  if (is.na(fee) && !nzchar(au) && !nzchar(b$requested_by)) return("")
  paste0("<div class='bill-block' style='margin:8px 0 14px 0;padding:8px 12px;border-left:4px solid #2C5F8A;background:#F5F8FB;'>",
         if (!is.na(fee)) paste0("<p style='font-weight:bold;font-size:14pt;margin:0 0 4px 0;'>Cost of this report: \u20b9", format_inr(fee), "</p>") else "",
         if (nzchar(au)) paste0("<p style='margin:2px 0;'><b>Author:</b> ", html_esc(au), "</p>") else "",
         if (nzchar(b$requested_by)) paste0("<p style='margin:2px 0;'><b>Report requested by:</b> ", html_esc(b$requested_by), "</p>") else "",
         "</div>")
}
#' The same as lines of plain text (the PDF made without Chrome has no rupee sign: "INR").
billing_block_text <- function(b, stage) {
  b <- billing_clean(b); fee <- b$fees[[stage]]; au <- .bill_author_line(b)
  c(if (!is.na(fee)) c(paste0("COST OF THIS REPORT: INR ", format_inr(fee)), ""),   # room under the 14 pt line
    if (nzchar(au)) paste0("Author: ", gsub("\u00b7", "-", au)),
    if (nzchar(b$requested_by)) paste0("Report requested by: ", b$requested_by))
}
#' The same in Markdown (the invention report): bold; 14 pt where the viewer honours HTML.
billing_block_md <- function(b, stage) {
  b <- billing_clean(b); fee <- b$fees[[stage]]; au <- .bill_author_line(b)
  c(if (!is.na(fee)) paste0("<span style=\"font-size:14pt\">**Cost of this report: \u20b9", format_inr(fee), "**</span>"),
    if (nzchar(au)) paste0("**Author:** ", au),
    if (nzchar(b$requested_by)) paste0("**Report requested by:** ", b$requested_by))
}
#' A report's HTML with the block under its title (after the date line, if any).
with_billing <- function(html, block) {
  if (!nzchar(block %||% "")) return(html)
  m <- regexpr("</h1>(\\s*<div class='doc-meta'>.*?</div>)?", html, perl = TRUE)
  if (m < 0) return(sub("<body>", paste0("<body>", block), html, fixed = TRUE))
  end <- m + attr(m, "match.length") - 1L
  paste0(substr(html, 1, end), block, substr(html, end + 1L, nchar(html)))
}
#' A plain-text report with the block's lines at the top.
with_billing_text <- function(text, lines) if (length(lines)) paste(c(lines, "", text), collapse = "\n") else text
#' The invention report's Markdown with the block after its title and date lines.
with_billing_md <- function(md, lines) {
  if (!length(lines)) return(md)
  x <- unlist(strsplit(paste(md, collapse = "\n"), "\n", fixed = TRUE))
  h <- which(startsWith(x, "# "))[1]; if (is.na(h)) return(paste(c(lines, "", x), collapse = "\n"))
  at <- h; nxt <- which(nzchar(x[(h + 1):length(x)]))[1] + h          # the date line, if it is next
  if (!is.na(nxt) && grepl("^\\*.*\\*$", x[nxt])) at <- nxt
  paste(c(x[seq_len(at)], "", lines, "", x[-seq_len(at)]), collapse = "\n")
}
#' The invention report as an HTML page (for its PDF): the Markdown rendered,
#' its title and date taken out for the page's own heading.
inv_report_page <- function(md) {
  x <- unlist(strsplit(paste(md, collapse = "\n"), "\n", fixed = TRUE))
  h <- which(startsWith(x, "# "))[1]; title <- if (is.na(h)) "Invention report" else sub("^# ", "", x[h])
  if (!is.na(h)) x <- x[-h]
  d <- which(grepl("^\\*[0-9]{4}-[0-9]{2}-[0-9]{2}.*\\*$", x))[1]
  meta <- if (is.na(d)) NULL else gsub("^\\*|\\*$", "", x[d]); if (!is.na(d)) x <- x[-d]
  .html_doc(title, commonmark::markdown_html(paste(x, collapse = "\n"), extensions = TRUE), meta = meta)
}
