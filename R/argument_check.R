# =============================================================================
# argument_check.R -- flaws in the debate's reasoning, by the taxonomy
# (phase 4 of the problem-structure work; the user's design, 2026-12-26)
# -----------------------------------------------------------------------------
# config/problem_taxonomy.json marks 26 types as 'argument' stage: flaws that
# show only once someone argues (false dichotomy, circular reasoning, moving
# goalposts, motte-and-bailey...). The moderator now looks for these in each
# round, naming the type, the speaker and the exact words. Code keeps a flag
# only if the type is an argument-stage type, the speaker spoke this round and
# the quote is in that speaker's turn. Then:
#   * the flagged speaker is told next round (unless the user turns it off),
#     and asked to repair, narrow or defend the point;
#   * with claim adjudication on, a flag that matches one of the speaker's
#     claims goes into that claim's dossier for the judge -- as a flag to weigh,
#     not a ruling.
# The moderator's free-text "fallacies" list is unchanged (the Debate Quality
# scorecard counts it).
# =============================================================================

ARG_MAX_PER_ROUND <- 5L
ARG_MIN_QUOTE <- 8L        # characters: shorter quotes match too easily

.arg_str <- function(x) trimws(paste(unlist(x %||% ""), collapse = " "))
.arg_norm <- function(x) trimws(gsub("\\s+", " ", gsub("[^a-z0-9 ]+", " ", tolower(.arg_str(x)))))

#' The argument-stage types (empty without a taxonomy).
arg_types <- function(cfg) Filter(function(t) "argument" %in% as.character(unlist(t$stages %||% list())),
                                  cfg$problem_taxonomy$types %||% list())
arg_type <- function(cfg, id) {
  id <- suppressWarnings(as.integer(.arg_str(id)))
  if (is.na(id)) return(NULL)
  for (t in arg_types(cfg)) if (identical(as.integer(t$id), id)) return(t)
  NULL
}

#' list(block, field) for the moderator prompt; empty strings without a taxonomy.
arg_prompt <- function(cfg) {
  ts <- arg_types(cfg)
  if (!length(ts)) return(list(block = "", field = ""))
  list(block = paste0(
    "\nARGUMENT CHECK: In \"argument_issues\", report flaws in THIS round's reasoning, using only these types:\n",
    paste(vapply(ts, function(t) paste0(t$id, ". ", t$name, ": ", t$description %||% ""), ""), collapse = "\n"),
    "\nFor each, give the type number, the speaker's name exactly as above, a SHORT VERBATIM quote of the flawed words from ",
    "that speaker's contribution, and one sentence on why it is that flaw. A claim you disagree with, or one that is merely ",
    "unproven, is not a flaw. Report only clear cases, at most ", ARG_MAX_PER_ROUND, "; an empty list is a good answer.\n"),
    field = ', "argument_issues": [{"type": integer, "agent": string, "quote": string, "why": string}]')
}

#' Keep the moderator's flags that check out. `round_texts` = named list
#' speaker -> text. Returns list(issues = [...], dropped = n).
arg_clean <- function(items, cfg, round_texts, round) {
  keep <- list(); dropped <- 0L; seen <- character(0)
  names_l <- tolower(trimws(names(round_texts)))
  for (it in Filter(is.list, items %||% list())) {
    t <- arg_type(cfg, it$type %||% it$id)
    k <- match(tolower(.arg_str(it$agent)), names_l)
    q <- .arg_str(it$quote); qn <- .arg_norm(q)
    ok <- !is.null(t) && !is.na(k) && nchar(qn) >= ARG_MIN_QUOTE &&
      grepl(qn, .arg_norm(round_texts[[k]]), fixed = TRUE)
    key <- paste(t$id %||% "", k, qn)
    if (!ok || key %in% seen || length(keep) >= ARG_MAX_PER_ROUND) { dropped <- dropped + 1L; next }
    seen <- c(seen, key)
    keep[[length(keep) + 1L]] <- list(type_id = as.integer(t$id), name = t$name, family = t$family %||% "",
                                      agent = names(round_texts)[k], quote = q, why = .arg_str(it$why),
                                      round = as.integer(round), method = as.character(unlist(t$methods %||% list()))[1] %||% "")
  }
  list(issues = keep, dropped = dropped)
}

#' Every flag in a history (each round's moderator record), oldest first.
arg_issues <- function(history) {
  out <- list()
  for (h in history %||% list()) if (length(h$moderator$argument_issues)) out <- c(out, h$moderator$argument_issues)
  out
}

#' The note added to a speaker's turn: the flags on its turn in the previous
#' round ("" when none).
arg_turn_block <- function(history, agent, round) {
  fl <- Filter(function(x) identical(x$agent, agent) && identical(as.integer(x$round), as.integer(round) - 1L), arg_issues(history))
  if (!length(fl)) return("")
  paste0("REASONING CHECK -- the moderator flagged your last turn:\n",
         paste(vapply(fl, function(x) paste0("- ", x$name, ": \"", x$quote, "\"", if (nzchar(x$why)) paste0(" -- ", x$why) else ""), ""), collapse = "\n"),
         "\nRepair the argument, narrow the claim, or explain briefly why the flag is mistaken. Do not repeat the point unchanged.")
}

# ---- the claim judge --------------------------------------------------------------------------
.arg_words <- function(x) { w <- strsplit(.arg_norm(x), " ", fixed = TRUE)[[1]]; unique(w[nchar(w) >= 4]) }
#' Does a flag concern this claim? Same speaker, same round, and most of the
#' quote's words in the claim (or most of the claim's in the quote).
arg_matches_claim <- function(flag, claim) {
  if (!identical(flag$agent, claim$proposer_agent) || !identical(as.integer(flag$round), as.integer(claim$round_created))) return(FALSE)
  qw <- .arg_words(flag$quote); cw <- .arg_words(paste(claim$claim_text, claim$current_text))
  if (!length(qw) || !length(cw)) return(FALSE)
  mean(qw %in% cw) >= 0.5 || mean(cw %in% qw) >= 0.6
}
#' The dossier lines for a claim's flags (character(0) when none).
arg_dossier_lines <- function(flags, claim) {
  fl <- Filter(function(f) arg_matches_claim(f, claim), flags %||% list())
  vapply(fl, function(f) sprintf("  Moderator's reasoning flag (round %d): %s -- \"%s\"%s. A flag, not a ruling: weigh whether the flaw is real and whether it was repaired.",
                                 f$round, f$name, f$quote, if (nzchar(f$why)) paste0(" -- ", f$why) else ""), "")
}

# ---- reports ----------------------------------------------------------------------------------
.arg_line <- function(x) paste0(x$name, " -- ", x$agent, ": \"", x$quote, "\"", if (nzchar(x$why)) paste0(" (", x$why, ")") else "")
#' One round's flags as text lines.
arg_round_lines <- function(m) vapply(m$argument_issues %||% list(), .arg_line, "")
#' A summary across the run: count by type, most frequent first ("" when none).
arg_summary_text <- function(history) {
  fl <- arg_issues(history)
  if (!length(fl)) return("")
  tb <- sort(table(vapply(fl, `[[`, "", "name")), decreasing = TRUE)
  paste0(length(fl), " reasoning flag", if (length(fl) != 1) "s", " checked against the transcript: ",
         paste0(names(tb), " (", as.integer(tb), ")", collapse = ", "), ".")
}
