# =============================================================================
# tme_quality.R -- did a reply give everything it was asked for? (Token
# Management Engine, step 6; docs/TME_Phase2_Specification.md sections 9.5
# and 10)
# -----------------------------------------------------------------------------
# A reply can end normally and still leave out part of what was asked. A
# MANIFEST says what a reply must have -- JSON fields that must not be empty,
# headings or labels, questions it must address, continuous numbering, a
# minimum length, a clean ending -- and tme_check() tests it in code (no AI
# call). When a JSON reply misses fields, llm_json() makes ONE targeted call
# for those fields only, given the reply so far, and merges them in: never a
# full regeneration. Whatever the check finds is recorded with the reply.
# =============================================================================

TME_STOPWORDS <- c("the", "and", "for", "with", "that", "this", "what", "which", "when", "where", "who", "whom", "why",
                   "how", "does", "did", "are", "was", "were", "will", "would", "should", "could", "can", "from", "into",
                   "about", "there", "their", "they", "them", "than", "then", "have", "has", "had", "been", "being",
                   "its", "our", "your", "you", "not", "but", "any", "all", "each", "more", "most", "such", "only")

#' What a reply must have. Every part is optional.
tme_manifest <- function(purpose = "structured", sections = character(0), fields = character(0), questions = character(0),
                         numbered = FALSE, min_chars = 0, must_end_cleanly = FALSE) {
  list(purpose = purpose, sections = as.character(sections), fields = as.character(fields), questions = as.character(questions),
       numbered = isTRUE(numbered), min_chars = as.numeric(min_chars %||% 0), must_end_cleanly = isTRUE(must_end_cleanly))
}

# A JSON value counts as given when it has content.
.tme_given <- function(v) {
  if (is.null(v) || !length(v)) return(FALSE)
  if (is.list(v)) return(any(vapply(v, .tme_given, NA)))
  if (is.character(v)) return(any(nzchar(trimws(v)) & !(tolower(trimws(v)) %in% c("", "n/a", "na", "null", "tbd", "..."))))
  !all(is.na(v))
}

# All the text of a JSON value, flattened.
tme_flat_text <- function(x) if (is.null(x)) "" else paste(as.character(unlist(x, use.names = FALSE)), collapse = " ")

#' Does the reply end mid-way (mid-word, open bracket or quote, open code fence)?
tme_ends_cleanly <- function(text) {
  t <- sub("[[:space:]]+$", "", text %||% "")
  if (!nzchar(t)) return(FALSE)
  if (lengths(regmatches(t, gregexpr("```", t, fixed = TRUE))) %% 2 == 1) return(FALSE)
  opens <- lengths(regmatches(t, gregexpr("[([{]", t))); closes <- lengths(regmatches(t, gregexpr("[])}]", t)))
  if (opens > closes) return(FALSE)
  if (lengths(regmatches(t, gregexpr("\"", t, fixed = TRUE))) %% 2 == 1) return(FALSE)
  last <- substring(t, nchar(t))
  # a full stop or other closing mark, a number, or a non-Latin letter (Devanagari ends with a danda or a letter)
  last %in% strsplit(".!?:;)]}\"'%*_`>|", "")[[1]] || grepl("[0-9]", last) || isTRUE(utf8ToInt(enc2utf8(last))[1] > 127)
}

#' Check a reply against a manifest. `x`: the reply's text, or its parsed JSON.
#' @return list(complete, missing_fields, missing_sections, unanswered, issues)
tme_check <- function(x, manifest) {
  m <- manifest %||% tme_manifest()
  txt <- if (is.list(x)) tme_flat_text(x) else as.character(x %||% "")
  low <- tolower(txt)
  mf <- if (length(m$fields)) m$fields[!vapply(m$fields, function(f) is.list(x) && .tme_given(x[[f]]), NA)] else character(0)
  ms <- if (length(m$sections)) m$sections[!vapply(m$sections, function(s) grepl(tolower(s), low, fixed = TRUE), NA)] else character(0)
  un <- character(0)
  for (q in m$questions) {
    w <- unique(strsplit(tolower(gsub("[^[:alnum:] ]+", " ", q)), "[[:space:]]+")[[1]])
    w <- w[nchar(w) >= 4 & !(w %in% TME_STOPWORDS)]
    if (length(w) && mean(vapply(w, function(k) grepl(k, low, fixed = TRUE), NA)) < 0.5) un <- c(un, q)
  }
  issues <- character(0)
  if (m$numbered && !is.list(x)) {
    n <- .tme_numbers(txt)
    if (length(n) > 1 && !all(diff(n) %in% c(0L, 1L))) issues <- c(issues, "numbering is not continuous")
  }
  if (m$min_chars > 0 && nchar(txt) < m$min_chars) issues <- c(issues, sprintf("shorter than %d characters", as.integer(m$min_chars)))
  if (m$must_end_cleanly && !is.list(x) && !tme_ends_cleanly(txt)) issues <- c(issues, "ends mid-way")
  if (length(mf)) issues <- c(issues, paste0("empty or missing: ", paste(mf, collapse = ", ")))
  if (length(ms)) issues <- c(issues, paste0("no section: ", paste(ms, collapse = ", ")))
  if (length(un)) issues <- c(issues, sprintf("%d question(s) not addressed", length(un)))
  list(complete = !length(issues), missing_fields = mf, missing_sections = ms, unanswered = un, issues = issues)
}

#' The words added to a request to ask only for the fields a reply left empty
#' (section 9.5): the reply so far is given, so nothing is regenerated.
tme_completion_instruction <- function(missing, so_far = NULL) {
  q <- function(x) paste0('"', x, '"', collapse = ", ")
  paste0("Your reply above left these fields empty or out: ", q(missing), ". Return ONLY a JSON object with exactly those ",
         "fields, filled in completely and consistently with the rest of your reply",
         if (!is.null(so_far)) paste0(" (shown here: ", substr(jsonlite::toJSON(so_far, auto_unbox = TRUE), 1, 6000), ")") else "",
         ". No other fields, no text outside the JSON.")
}

#' One line on a check's outcome, for the Run log ("" when complete).
tme_quality_note <- function(q, what = "The reply") {
  if (is.null(q) || isTRUE(q$complete)) return("")
  paste0(what, " is incomplete: ", paste(q$issues, collapse = "; "), ".")
}
