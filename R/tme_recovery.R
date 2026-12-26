# =============================================================================
# tme_recovery.R -- what to do when a reply is cut off or fails (Token
# Management Engine, step 2; docs/TME_Phase2_Specification.md sections 6 and 9)
# -----------------------------------------------------------------------------
# Every reply gets a normalised status (tme_status):
#   complete | truncated_visible | reasoning_exhausted | failed_before_output |
#   refused | filtered | context_exceeded | paused
# and llm_chat() hands it to tme_recover(), which acts by status:
#   * truncated_visible (text stopped mid-way): CONTINUE -- ask for the rest,
#     given the text so far, and stitch the pieces with the overlap removed.
#     Never resend the whole prompt. JSON is never stitched (a cut inside a
#     string cannot be repaired safely): it is treated as below.
#   * reasoning_exhausted (little or no visible text; the budget went on
#     thinking): REDUCE -- one more request with the effort one step lower and
#     a larger budget. llm_json() may then DECOMPOSE the request into parts
#     (tme_part_groups) when the caller named them.
#   * failed_before_output: a timeout on a thinking model is retried once at a
#     lower effort (never as-is); another timeout or a malformed body once.
#   * refused, filtered, context_exceeded, paused: recorded, not retried.
# Every recovery is bounded: max_attempts requests per call, and recovery
# stops once it has cost recovery_cost_cap times the first request. Text
# already received is never thrown away. Settings: config/tme.json "recovery".
# =============================================================================

TME_STATUSES <- c("complete", "truncated_visible", "reasoning_exhausted", "failed_before_output",
                  "refused", "filtered", "context_exceeded", "paused")

TME_RECOVERY_DEFAULTS <- list(max_attempts = 3L, max_continuations = 2L, recovery_cost_cap = 1.5,
                              min_visible_chars = 200L, reasoning_share_min = 0.8, decompose_max_parts = 3L)

#' Recovery settings: config/tme.json "recovery" over the defaults above; the
#' current mode's max_continuations (step 3) over both.
tme_recovery_settings <- function(cfg) {
  s <- TME_RECOVERY_DEFAULTS
  for (k in intersect(names(cfg$tme$recovery %||% list()), names(s))) {
    v <- suppressWarnings(as.numeric(unlist(cfg$tme$recovery[[k]]))[1])
    if (!is.na(v)) s[[k]] <- v
  }
  mode <- as.character(unlist(cfg$tme$mode %||% ""))[1]
  mc <- if (!is.na(mode) && nzchar(mode)) suppressWarnings(as.numeric(unlist(cfg$tme$modes[[mode]]$max_continuations))[1]) else NA
  if (length(mc) == 1 && !is.na(mc)) s$max_continuations <- mc
  s
}

# ---- Status -------------------------------------------------------------------

# Each API's finish values, grouped (section 6.1).
.TME_FINISH <- list(
  stop     = c("stop", "end_turn", "stop_sequence", "tool_use", "tool_calls", "STOP", "completed"),
  length   = c("length", "max_tokens", "MAX_TOKENS", "max_output_tokens", "incomplete:max_output_tokens", "CONTINUATION"),
  filtered = c("content_filter", "SAFETY", "PROHIBITED_CONTENT", "BLOCKLIST", "SPII", "RECITATION", "IMAGE_SAFETY",
               "IMAGE_PROHIBITED_CONTENT", "IMAGE_RECITATION", "LANGUAGE"),
  refused  = c("refusal"),
  paused   = c("pause_turn"),
  context  = c("model_context_window_exceeded"),
  failed   = c("schema_enforcement_failed", "reasoning_deadline_exceeded", "failed", "MALFORMED_RESPONSE", "MALFORMED_FUNCTION_CALL",
               "MISSING_THOUGHT_SIGNATURE", "UNEXPECTED_TOOL_CALL", "TOO_MANY_TOOL_CALLS")
)

#' The normalised status of one reply. `res` is a handler's result (ok, text,
#' error, usage, finish_raw). Returns the status, with attribute "inferred" =
#' TRUE when a cut-off was put down to reasoning without reasoning-token counts.
tme_status <- function(res, settings = TME_RECOVERY_DEFAULTS) {
  fin <- as.character(unlist(res$finish_raw %||% NA))[1]
  kind <- if (is.na(fin)) NA_character_ else {
    k <- names(.TME_FINISH)[vapply(.TME_FINISH, function(v) fin %in% v, NA)]
    if (length(k)) k[1] else "unknown"
  }
  if (is.na(kind)) {
    if (isTRUE(res$ok)) return("complete")
    if (grepl("^Model refused", res$error %||% "")) return("refused")
    if (grepl("exceeds .*context window", res$error %||% "")) return("context_exceeded")
    return("failed_before_output")
  }
  vis <- nchar(trimws(res$text %||% ""))
  switch(kind,
    stop = if (isTRUE(res$ok) && vis > 0) "complete" else "failed_before_output",
    unknown = if (isTRUE(res$ok) && vis > 0) "complete" else "failed_before_output",
    filtered = "filtered", refused = "refused", paused = "paused", context = "context_exceeded",
    failed = if (identical(fin, "reasoning_deadline_exceeded")) "reasoning_exhausted" else "failed_before_output",
    length = {
      if (vis == 0) return("reasoning_exhausted")
      if (vis >= settings$min_visible_chars) return("truncated_visible")
      rt <- suppressWarnings(as.numeric(res$usage$reasoning_tokens %||% NA))[1]
      ct <- suppressWarnings(as.numeric(res$usage$completion_tokens %||% NA))[1]
      if (is.na(rt) || is.na(ct) || ct <= 0) return(structure("reasoning_exhausted", inferred = TRUE))
      if (rt / ct >= settings$reasoning_share_min) "reasoning_exhausted" else "truncated_visible"
    })
}

#' What kind of failure an error message describes: "timeout", "malformed" or "other".
tme_error_class <- function(error) {
  e <- error %||% ""
  if (grepl("Timeout was reached|timed out", e, ignore.case = TRUE)) "timeout"
  else if (grepl("unparseable JSON", e, fixed = TRUE)) "malformed"
  else "other"
}

# ---- Continuation ---------------------------------------------------------------

# Lower-cased, whitespace-collapsed copy of `x`, with `map[i]` = the position in
# `x` of the i-th character of the copy (so a match found in the copy can be cut
# from the original).
.tme_norm <- function(x) {
  ch <- strsplit(x, "", fixed = TRUE)[[1]]
  if (!length(ch)) return(list(s = "", map = integer(0)))
  ws <- grepl("^[[:space:]]$", ch)
  keep <- !ws | c(TRUE, !ws[-length(ws)])          # the first of a run of spaces stays
  ch2 <- ch; ch2[ws] <- " "
  list(s = tolower(paste(ch2[keep], collapse = "")), map = which(keep))
}

.tme_trigrams <- function(x) {
  w <- strsplit(tolower(gsub("[^[:alnum:] ]+", " ", x)), "[[:space:]]+")[[1]]; w <- w[nzchar(w)]
  if (length(w) < 3) return(character(0))
  unique(paste(w[-c(length(w) - 1, length(w))], w[-c(1, length(w))], w[-(1:2)]))
}

# The last number that starts a list item or a heading ("3.", "3)", "## 3 ").
.tme_numbers <- function(x) {
  m <- regmatches(x, gregexpr("(^|\n)[[:space:]]*(#+[[:space:]]*)?([0-9]{1,3})[.)][[:space:]]", x))[[1]]
  as.integer(gsub("[^0-9]", "", gsub("^[[:space:]]*#+", "", m)))
}

#' Stitch a continuation onto the text so far (section 9.2). Returns
#' list(text = the full text, overlap = characters dropped from `cont`,
#' restarted = whether the model started again, repeated = TRUE when it restated
#' part of the text before going on, numbering = "ok" | "gap" | NA).
tme_dedupe <- function(partial, cont) {
  partial <- partial %||% ""; cont <- cont %||% ""
  out <- list(text = paste0(partial, cont), overlap = 0L, restarted = FALSE, numbering = NA_character_)
  if (!nzchar(cont)) { out$text <- partial; return(out) }
  np <- .tme_norm(partial); nc <- .tme_norm(cont)
  # The reply repeats all of the text so far (Mistral returns the prefix): drop it.
  if (nchar(np$s) >= 1 && startsWith(nc$s, np$s) && nchar(nc$s) > nchar(np$s)) {
    cut <- nc$map[nchar(np$s)]
    out$text <- paste0(partial, substring(cont, cut + 1L)); out$overlap <- cut
  } else {
    # The longest end of the text so far (last 400 characters) that the reply
    # starts with, at least 30 characters.
    tail <- substring(np$s, max(1L, nchar(np$s) - 399L))
    # Shorter than 30 characters only when it is whole words on both sides --
    # a model repeating the last word or two ("is often" + "often caused").
    best <- 0L; top <- min(nchar(tail), nchar(nc$s))
    alnum <- function(ch) grepl("[[:alnum:]]", ch)
    whole <- function(k) {
      before <- if (nchar(tail) > k) substr(tail, nchar(tail) - k, nchar(tail) - k) else " "
      first <- substr(nc$s, 1L, 1L); after <- substr(nc$s, k + 1L, k + 1L)
      (!alnum(before) || !alnum(first)) && (!nzchar(after) || !alnum(after) || !alnum(substr(nc$s, k, k)))
    }
    if (top >= 4L) for (k in seq(top, 4L, by = -1L)) {
      if (identical(substring(tail, nchar(tail) - k + 1L), substr(nc$s, 1L, k)) && (k >= 30L || whole(k))) { best <- k; break }
    }
    # The model restated some of the text before going on (seen live with
    # Sarvam, 2026-12-26: items 3 to 5 again, then 6 onwards): the last 40
    # characters of the text so far reappear further into the reply -- resume
    # after them. Searched within as much of the reply as the text so far, plus 400.
    pos <- -1L
    if (best == 0L && nchar(np$s) >= 40L) {
      tail40 <- substring(np$s, nchar(np$s) - 39L)
      pos <- regexpr(tail40, substr(nc$s, 1L, nchar(np$s) + 400L), fixed = TRUE)[1]
    }
    if (best > 0L) {
      cut <- nc$map[best]
      out$text <- paste0(partial, substring(cont, cut + 1L)); out$overlap <- cut
    } else if (pos > 0L) {
      cut <- nc$map[pos + 39L]
      out$text <- paste0(partial, substring(cont, cut + 1L)); out$overlap <- cut; out$repeated <- TRUE
    } else {
      # Restart check: the reply's opening shares most word triples with the
      # text's opening -- the model began again instead of continuing.
      a <- .tme_trigrams(substr(cont, 1L, 300L)); b <- .tme_trigrams(substr(partial, 1L, 400L))
      if (length(a) >= 3 && mean(a %in% b) >= 0.6) {
        out$restarted <- TRUE
        out$text <- if (nchar(cont) > nchar(partial)) cont else partial
        return(out)
      }
      # No overlap: the reply follows on as written (a word cut in two joins
      # up), with a space after a full stop or colon when the reply starts with
      # a letter (a model may drop the leading space: "6." + "Development").
      sep <- if (grepl("[.:;!?)]$", partial) && grepl("^[[:alpha:]]", cont)) " " else ""
      out$text <- paste0(partial, sep, cont)
    }
  }
  n_p <- .tme_numbers(partial); n_c <- .tme_numbers(substring(out$text, nchar(partial) + 1L))
  if (length(n_p) && length(n_c)) out$numbering <- if (n_c[1] %in% c(n_p[length(n_p)], n_p[length(n_p)] + 1L)) "ok" else "gap"
  out
}

#' The messages that ask for the rest of a reply cut off at `partial`
#' (section 9.2), by the model's continuation method: "prefill" (the text as
#' the last assistant message), "prefix_flag" (the same, marked prefix = TRUE,
#' Mistral and DeepSeek) or "message" (the text, then a request to go on).
#' Returns list(messages, kind, endpoint = a different URL to send to, or NULL).
tme_continuation_messages <- function(messages, partial, cap = NULL, kind = NULL) {
  kind <- kind %||% .tme_str(cap$continuation)
  if (!(kind %in% c("prefill", "prefix_flag", "message"))) kind <- "message"
  if (kind == "prefill") {
    # Claude rejects a final assistant message that ends in whitespace.
    return(list(messages = c(messages, list(list(role = "assistant", content = sub("[[:space:]]+$", "", partial)))),
                kind = kind, endpoint = NULL))
  }
  if (kind == "prefix_flag") {
    ep <- .tme_str(cap$continuation_endpoint)
    return(list(messages = c(messages, list(list(role = "assistant", content = partial, prefix = TRUE))),
                kind = kind, endpoint = if (nzchar(ep)) ep else NULL))
  }
  n <- .tme_numbers(partial)
  ask <- paste0("Your reply above was cut off by the length limit. Continue EXACTLY where it stops -- ",
                "mid-sentence if need be. Do not repeat, restate or summarise anything already written, ",
                "and do not start again. Keep the same headings, numbering and format",
                if (length(n)) paste0("; the next numbered item after the one in progress is ", n[length(n)] + 1L) else "",
                ". Reply with the continuation only.")
  list(messages = c(messages, list(list(role = "assistant", content = partial), list(role = "user", content = ask))),
       kind = "message", endpoint = NULL)
}

#' Split off the "Sources:" list a web-search provider appends (R/llm_api.R,
#' .format_citations): list(text, sources), sources "" when there is none.
tme_split_sources <- function(text) {
  text <- text %||% ""
  m <- regexpr("\n\nSources:\n\\[1\\] [^\n]*(\n\\[[0-9]+\\] [^\n]*)*$", text)
  if (m < 1) return(list(text = text, sources = ""))
  list(text = substr(text, 1L, m - 1L), sources = substring(text, m))
}

#' Does a reply look like JSON (and so must not be stitched)?
tme_looks_json <- function(text) grepl("^[[:space:]]*(\\{|\\[|```)", text %||% "")

# ---- Reasoning ------------------------------------------------------------------

#' The effort one step below `level` that the model accepts (never "none": that
#' would switch thinking off, a different model in effect), or NA. With no level
#' sent, a thinking model's own default is the starting point.
tme_lower_level <- function(cap, level = NA) {
  if (is.null(cap) || !isTRUE(cap$verified)) return(NA_character_)
  if (.tme_str(cap$reasoning$control) %in% c("none", "budget", "level", "")) return(NA_character_)
  cur <- .tme_str(level)
  if (!nzchar(cur)) { if (!isTRUE(cap$thinks_by_default)) return(NA_character_); cur <- .tme_str(cap$reasoning$default) }
  if (!(cur %in% TME_LEVELS)) return(NA_character_)
  lv <- setdiff(intersect(TME_LEVELS, cap$reasoning$levels), "none")
  below <- lv[match(lv, TME_LEVELS) < match(cur, TME_LEVELS)]
  if (length(below)) below[length(below)] else NA_character_
}

# ---- Usage ------------------------------------------------------------------------

#' Several requests' usage as one: each count summed, NA only when no request
#' reported it (not reported is not zero). Tagged with the last ledger row, so
#' the app's log_usage() claims every row of the call.
tme_usage_sum <- function(usages) {
  usages <- Filter(function(u) is.list(u) && length(u), usages)
  if (!length(usages)) return(NULL)
  keys <- unique(unlist(lapply(usages, names)))
  out <- lapply(stats::setNames(keys, keys), function(k) {
    v <- vapply(usages, function(u) suppressWarnings(as.numeric(u[[k]] %||% NA)[1]), 0)
    if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
  })
  seqs <- unlist(lapply(usages, function(u) attr(u, "ledger_seq", exact = TRUE)))
  if (is.numeric(seqs) && length(seqs)) attr(out, "ledger_seq") <- max(seqs)
  out
}

# ---- The recovery loop ------------------------------------------------------------

#' Recover from a cut-off or failed first reply (section 9). `ctx` comes from
#' llm_chat():
#'   send(budget, messages, level = NULL, endpoint = NULL, rkind) -> a reply with $status
#'   (rkind: the recovery kind recorded in the ledger)
#'   messages, budget (the first request's), grown (a larger budget, or `budget`
#'   when none fits), cap (capability record), level (effort sent, or NA),
#'   json (TRUE, FALSE or NULL = judge by the text), cost(reply) -> a number,
#'   local (a local server: no timeout retry), settings.
#' Returns the final reply, with $status and $recovery (NULL when nothing was done).
tme_recover <- function(res, ctx) {
  s <- ctx$settings %||% TME_RECOVERY_DEFAULTS
  st <- as.character(res$status %||% "complete")
  if (st %in% c("complete", "refused", "filtered", "context_exceeded", "paused")) return(res)
  first <- res; attempts <- 1L
  c0 <- ctx$cost(res); spent <- 0
  add_cost <- function(r) { v <- ctx$cost(r); if (length(v) == 1 && !is.na(v)) spent <<- spent + v }
  may_spend <- function() attempts < s$max_attempts && (is.na(c0) || c0 <= 0 || spent < s$recovery_cost_cap * c0)
  seq_of <- function(r) r$ledger_seq %||% attr(r$usage, "ledger_seq", exact = TRUE)
  json <- if (is.null(ctx$json)) tme_looks_json(res$text) else isTRUE(ctx$json)

  # -- Continue a reply cut off mid-text --------------------------------------
  if (st == "truncated_visible" && !json && !identical(.tme_str(ctx$cap$continuation), "none")) {
    # A web-search reply's "Sources:" list is kept aside and put back at the end,
    # so the continuation joins the text, not the list.
    sp <- tme_split_sources(res$text); sources <- sp$sources
    partial <- sp$text; usages <- list(res$usage); k <- 0L; done <- FALSE; info <- list()
    last_seq <- seq_of(res); kind_used <- NA_character_
    while (k < s$max_continuations && may_spend()) {
      k <- k + 1L; attempts <- attempts + 1L
      cm <- tme_continuation_messages(ctx$messages, partial, ctx$cap)
      r <- ctx$send(ctx$budget, cm$messages, endpoint = cm$endpoint, rkind = "continuation")
      # A prefix request the provider will not take (a 400): ask in words instead.
      if (!isTRUE(r$ok) && cm$kind != "message" && grepl("\\(4[0-9][0-9]\\)", r$error %||% "") && attempts < s$max_attempts) {
        usages <- c(usages, list(r$usage)); add_cost(r); last_seq <- seq_of(r) %||% last_seq
        attempts <- attempts + 1L
        cm <- tme_continuation_messages(ctx$messages, partial, ctx$cap, kind = "message")
        r <- ctx$send(ctx$budget, cm$messages, rkind = "continuation")
      }
      kind_used <- cm$kind
      usages <- c(usages, list(r$usage)); add_cost(r); last_seq <- seq_of(r) %||% last_seq
      if (!isTRUE(r$ok) || !nzchar(trimws(r$text %||% ""))) { info$stopped <- r$error %||% "the continuation was empty"; break }
      sr <- tme_split_sources(r$text); if (nzchar(sr$sources)) sources <- sr$sources
      d <- tme_dedupe(partial, sr$text)
      partial <- d$text
      info$overlap <- c(info$overlap, d$overlap); info$restarted <- isTRUE(info$restarted) || d$restarted
      if (isTRUE(d$repeated)) info$repeated <- TRUE
      if (!is.na(d$numbering)) info$numbering <- d$numbering
      if (identical(r$status, "complete") || d$restarted) { done <- identical(r$status, "complete"); break }
    }
    res$text <- paste0(partial, sources); res$status <- if (done) "complete" else "truncated_visible"; res$cut_off <- !done
    res$usage <- tme_usage_sum(usages); if (!is.null(last_seq)) res$ledger_seq <- last_seq
    if (!is.null(res$usage) && !is.null(last_seq)) attr(res$usage, "ledger_seq") <- last_seq
    res$recovery <- c(list(kind = "continued", steps = k, method = kind_used, complete = done), info)
    return(res)
  }

  # -- Reduce: a lower effort and a larger budget, once ------------------------
  if (st %in% c("truncated_visible", "reasoning_exhausted")) {
    lower <- tme_lower_level(ctx$cap, ctx$level)
    if (is.na(lower) && ctx$grown <= ctx$budget) {
      res$recovery <- list(kind = "none", reason = "no larger budget or lower effort to offer"); return(res)
    }
    r <- ctx$send(ctx$grown, ctx$messages, level = if (is.na(lower)) NULL else lower, rkind = "reduce")
    if (ctx$grown > ctx$budget) r$budget_raised <- c(from = ctx$budget, to = ctx$grown)
    rec <- list(kind = "reduced", effort_from = .tme_str(ctx$level), effort_to = if (is.na(lower)) "" else lower,
                budget_from = ctx$budget, budget_to = ctx$grown, complete = identical(r$status, "complete"))
    usage <- tme_usage_sum(list(first$usage, r$usage)); last_seq <- seq_of(r) %||% seq_of(first)
    # The second request did not help (a network error, say): keep the first
    # reply if it had text, so recovery can never make a reply worse.
    if (!isTRUE(r$ok) && isTRUE(first$ok)) { br <- r$budget_raised; r <- first; r$budget_raised <- br; rec$complete <- FALSE; rec$kept_first <- TRUE }
    r$usage <- usage; if (!is.null(last_seq)) { r$ledger_seq <- last_seq; if (!is.null(r$usage)) attr(r$usage, "ledger_seq") <- last_seq }
    r$recovery <- rec
    return(r)
  }

  # -- Failures before any output ------------------------------------------------
  if (st == "failed_before_output") {
    cls <- tme_error_class(res$error)
    thinking <- isTRUE(ctx$cap$thinks_by_default) || nzchar(.tme_str(ctx$level))
    lower <- if (cls == "timeout" && thinking) tme_lower_level(ctx$cap, ctx$level) else NA_character_
    again <- (cls == "timeout" && thinking && !is.na(lower)) ||        # never resent as-is
             (cls == "timeout" && !thinking && !isTRUE(ctx$local)) ||
             cls == "malformed"
    if (!again) return(res)
    r <- ctx$send(ctx$budget, ctx$messages, level = if (is.na(lower)) NULL else lower, rkind = "retry")
    usage <- tme_usage_sum(list(first$usage, r$usage)); last_seq <- seq_of(r) %||% seq_of(first)
    if (!is.null(usage)) r$usage <- usage
    if (!is.null(last_seq)) { r$ledger_seq <- last_seq; if (!is.null(r$usage)) attr(r$usage, "ledger_seq") <- last_seq }
    r$recovery <- list(kind = if (is.na(lower)) "retried" else "reduced", cause = cls,
                       effort_from = .tme_str(ctx$level), effort_to = if (is.na(lower)) "" else lower,
                       complete = identical(r$status, "complete"))
    return(r)
  }
  res
}

# ---- Decomposition (llm_json) -------------------------------------------------------

#' Split `parts` (a JSON reply's top-level fields, in order) into at most
#' `max_groups` groups of neighbouring fields.
tme_part_groups <- function(parts, max_groups = 3L) {
  parts <- unique(as.character(parts)); n <- length(parts)
  if (n < 2) return(list(parts))
  k <- min(as.integer(max_groups), n, if (n <= 4) 2L else 3L)
  split(parts, rep(seq_len(k), each = ceiling(n / k), length.out = n))
}

#' The words added to the request for one group of fields: what to return, and
#' which fields the other requests cover, so the parts do not drift apart.
tme_part_instruction <- function(group, others, i, k) {
  q <- function(x) paste0('"', x, '"', collapse = ", ")
  paste0("IMPORTANT -- the complete reply is too long for one response, so it is being produced in ", k,
         " parts; this is part ", i, ". Follow every instruction above, but return ONLY a JSON object with ",
         "these top-level fields: ", q(group), ".",
         if (length(others)) paste0(" Leave out ", q(others), ": separate requests produce them.") else "",
         " Give these fields in full; no text outside the JSON.")
}

#' The top-level field names of a JSON template written in a prompt, such as
#' '{"consensus": string, "items": [{"n": integer}]}' -> c("consensus", "items").
tme_schema_fields <- function(template) {
  ch <- strsplit(template %||% "", "", fixed = TRUE)[[1]]
  depth <- 0L; out <- character(0); i <- 1L; n <- length(ch)
  while (i <= n) {
    c1 <- ch[i]
    if (c1 %in% c("{", "[")) depth <- depth + 1L
    else if (c1 %in% c("}", "]")) depth <- depth - 1L
    else if (c1 == '"') {
      j <- i + 1L; while (j <= n && ch[j] != '"') j <- j + 1L
      key <- paste(ch[seq_len(j - i - 1L) + i], collapse = "")
      k <- j + 1L; while (k <= n && ch[k] == " ") k <- k + 1L
      if (depth == 1L && k <= n && ch[k] == ":") out <- c(out, key)
      i <- j
    }
    i <- i + 1L
  }
  unique(out)
}

# ---- Run log ----------------------------------------------------------------------

#' One plain sentence on what recovery did ("" when nothing), for the Run log.
#' Its level: "INFO" when the reply ended complete, else "WARN".
tme_recovery_note <- function(rec) {
  if (!is.list(rec) || !length(rec$kind)) return(structure("", level = "INFO"))
  ok <- isTRUE(rec$complete)
  end <- if (ok) "." else " -- the reply is still incomplete."
  txt <- switch(rec$kind,
    continued = paste0("the reply reached its length limit and was continued in ", rec$steps, " more request",
                       if (identical(as.integer(rec$steps), 1L)) "" else "s", end,
                       if (isTRUE(rec$restarted)) " The model started again; the longer version was kept." else "",
                       if (isTRUE(rec$repeated)) " The model repeated part of the text; the repeat was removed." else "",
                       if (identical(rec$numbering, "gap")) " Its numbering has a gap: check it." else "",
                       if (length(rec$stopped)) paste0(" Stopped: ", rec$stopped, ".") else ""),
    reduced = paste0(if (identical(rec$cause, "timeout")) "the request timed out" else "the reply used its whole budget",
                     " -- sent again",
                     if (nzchar(rec$effort_to %||% "")) paste0(" at a lower reasoning effort (", rec$effort_to,
                                                               if (nzchar(rec$effort_from %||% "")) paste0(", was ", rec$effort_from) else "", ")") else "",
                     if (length(rec$budget_to) && length(rec$budget_from) && rec$budget_to > rec$budget_from)
                       paste0(" with a ", rec$budget_to, "-token budget (was ", rec$budget_from, ")") else "",
                     if (isTRUE(rec$kept_first)) "; that failed, so the first reply was kept" else "", end),
    retried = paste0("the request failed (", if (identical(rec$cause, "malformed")) "an unreadable reply" else "a timeout",
                     ") -- sent once more", end),
    completion = paste0("the reply left out ", paste(rec$fields, collapse = ", "), " -- asked for those alone",
                        if (length(rec$filled)) paste0("; filled: ", paste(rec$filled, collapse = ", ")) else "; none came back",
                        if (ok) "." else " -- still incomplete."),
    decomposed = paste0("the reply was too long for one response -- produced in ", rec$parts, " parts",
                        if (length(rec$missing)) paste0("; missing: ", paste(rec$missing, collapse = ", "), ".") else "."),
    none = paste0("the reply was cut off and nothing larger could be offered (", rec$reason %||% "", ")."),
    "")
  structure(txt, level = if (ok) "INFO" else "WARN")
}
