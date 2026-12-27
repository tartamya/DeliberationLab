# =============================================================================
# tme_compress.R -- shorter transcripts for the consensus, without losing
# anything that matters (Token Management Engine, step 6;
# docs/TME_Phase2_Specification.md section 13)
# -----------------------------------------------------------------------------
# A long debate's transcript can outgrow what the consensus call should read.
# Then each OLDER turn is summarised on its own -- one low-effort JSON call on
# the meta provider (Mistral by default) -- so every agent's position, and
# every disagreement, survives by construction. The latest rounds stay
# verbatim.
#
# A summary is used only if it passes a check in code: every number,
# percentage, year, citation marker, URL and claim id of the turn appears in
# it (or is listed as omitted with a reason); most of the turn's qualifiers
# (only if, unless, may, not...) are kept; and it is shorter by at least
# min_saving. Failing that, one retry naming what was lost; failing again, the
# ORIGINAL turn is used. A lossy summary is never used.
#
# The consensus sees which turns are summaries (by id) and may ask for up to
# max_originals of them verbatim: a second consensus call then has them.
# Summaries are kept on the turn records, so a second consensus does not
# summarise again. Settings: config/tme.json "compression".
# =============================================================================

TME_COMPRESS_DEFAULTS <- list(synthesis_input_tokens = 60000, economy_min_tokens = 8000,
                              keep_recent_rounds = list(economy = 0, standard = 2, comprehensive = 2),
                              qualifier_keep = 0.8, min_saving = 0.3, min_turn_chars = 1200, max_originals = 3, max_tokens = 1500)
TME_QUALIFIERS <- c("only if", "unless", "except", "may", "might", "likely", "unlikely", "not", "no", "never",
                    "probably", "possibly", "uncertain", "assuming", "provided that")

tme_compress_settings <- function(cfg) {
  s <- TME_COMPRESS_DEFAULTS; o <- cfg$tme$compression %||% list()
  for (k in setdiff(intersect(names(o), names(s)), "keep_recent_rounds")) { v <- suppressWarnings(as.numeric(unlist(o[[k]]))[1]); if (!is.na(v)) s[[k]] <- v }
  for (m in names(o$keep_recent_rounds %||% list())) { v <- suppressWarnings(as.numeric(unlist(o$keep_recent_rounds[[m]]))[1]); if (!is.na(v)) s$keep_recent_rounds[[m]] <- v }
  s
}

#' A turn's id in the consensus transcript: T1, T2, ... in transcript order.
tme_turn_id <- function(i) paste0("T", i)

#' Should the transcript be compressed for the consensus, and which turns?
#' @return list(needed, tokens, budget, keep_from_round, turns = indices to summarise)
tme_compress_plan <- function(cfg, history, mode = tme_mode(cfg)) {
  s <- tme_compress_settings(cfg)
  txt <- vapply(history %||% list(), function(h) as.character(h$text %||% ""), "")
  tokens <- llm_count_tokens(txt)                         # by script, as everywhere (llm_api.R)
  budget <- if (identical(mode, "economy")) s$economy_min_tokens else s$synthesis_input_tokens
  rounds <- vapply(history %||% list(), function(h) as.integer(h$round %||% 0L), 0L)
  keep <- s$keep_recent_rounds[[mode]] %||% 2
  keep_from <- if (length(rounds)) max(rounds) - keep + 1L else 1L
  needed <- length(history) > 1 && tokens > budget
  turns <- if (needed) which(rounds < keep_from & nchar(txt) >= s$min_turn_chars & !grepl("^\\[ERROR", trimws(txt))) else integer(0)
  list(needed = needed && length(turns) > 0, tokens = tokens, budget = budget, keep_from_round = keep_from, turns = turns)
}

# ---- What must survive -----------------------------------------------------------------

#' The facts a summary must keep: numbers (with %), years, citation markers,
#' URLs and claim ids. List numbering ("1." at a line's start) does not count.
tme_turn_facts <- function(text) {
  t <- text %||% ""
  urls <- unique(sub("[.,;:)\\]]+$", "", regmatches(t, gregexpr("https?://[^[:space:]<>\"]+", t))[[1]], perl = TRUE))
  rest <- gsub("https?://[^[:space:]<>\"]+", " ", t)
  rest <- gsub("(^|\n)[[:space:]]*[0-9]{1,2}[.)][[:space:]]", "\\1 ", rest)            # list numbering
  cites <- unique(regmatches(rest, gregexpr("\\[[0-9]{1,3}\\]", rest))[[1]])
  claims <- unique(regmatches(rest, gregexpr("CLM-[0-9]+", rest))[[1]])
  rest <- gsub("\\[[0-9]{1,3}\\]|CLM-[0-9]+", " ", rest)
  nums <- unique(gsub(",", "", regmatches(rest, gregexpr("[0-9]+(?:[.,][0-9]+)*%?", rest, perl = TRUE))[[1]]))
  list(numbers = nums, citations = cites, urls = urls, claim_ids = claims)
}

#' The summary as text (what the consensus reads).
tme_summary_text <- function(s) {
  if (!is.list(s)) return("")
  f <- function(x) paste(Filter(nzchar, trimws(as.character(unlist(x %||% list(), use.names = FALSE)))), collapse = "; ")
  ev <- vapply(s$evidence %||% list(), function(e) if (is.list(e)) paste0(e$claim %||% "", if (nzchar(e$source %||% "")) paste0(" (", e$source, ")") else "",
                                                                            if (nzchar(e$quote %||% "")) paste0(" \"", e$quote, "\"") else "") else as.character(e), "")
  om <- vapply(s$omitted %||% list(), function(o) if (is.list(o)) paste0(o$what %||% "", " (", o$why %||% "", ")") else as.character(o), "")
  parts <- c(Proposition = f(s$proposition), Arguments = f(s$arguments), Evidence = paste(ev, collapse = "; "),
             Assumptions = f(s$assumptions), Reasoning = f(s$reasoning_summary), Counterarguments = f(s$counterarguments),
             Uncertainties = f(s$uncertainties), Confidence = f(s$confidence), Unresolved = f(s$unresolved),
             Claims = f(s$claim_ids), Omitted = paste(om, collapse = "; "))
  parts <- parts[nzchar(parts)]
  paste0(names(parts), ": ", parts, collapse = "\n")
}

#' Check a summary against its turn (section 13.3).
#' @return list(ok, lost = what is missing, qualifier_rate, saving)
tme_fidelity <- function(turn_text, summary, cfg = list()) {
  s <- tme_compress_settings(cfg)
  st <- tme_summary_text(summary); low <- tolower(st)
  om <- tolower(tme_flat_text(lapply(summary$omitted %||% list(), function(o) o$what %||% o)))
  facts <- tme_turn_facts(turn_text)
  has <- function(x) { k <- tolower(x); grepl(k, gsub(",", "", low), fixed = TRUE) || grepl(k, low, fixed = TRUE) || (nzchar(om) && grepl(k, om, fixed = TRUE)) }
  lost <- unlist(lapply(facts, function(v) v[!vapply(v, has, NA)]), use.names = FALSE)
  tl <- tolower(turn_text %||% "")
  word <- function(q, x) grepl(paste0("\\b", q, "\\b"), x, perl = TRUE)
  quals <- TME_QUALIFIERS[vapply(TME_QUALIFIERS, word, NA, x = tl)]
  kept <- if (length(quals)) mean(vapply(quals, word, NA, x = low)) else 1
  saving <- if (nchar(turn_text %||% "")) 1 - nchar(st) / nchar(turn_text) else 0
  gone <- quals[!vapply(quals, word, NA, x = low)]
  # the turn's sentences that carry a lost qualifier, for the retry to quote
  sents <- trimws(unlist(strsplit(turn_text %||% "", "(?<=[.!?])\\s+", perl = TRUE)))
  clauses <- unique(unlist(lapply(gone, function(q) utils::head(sents[vapply(sents, function(z) word(q, tolower(z)), NA)], 2))))
  problems <- c(if (length(lost)) paste0("lost: ", paste(lost, collapse = ", ")),
                if (kept < s$qualifier_keep) sprintf("qualifiers kept %.0f%% (%s)", 100 * kept, paste(gone, collapse = ", ")),
                if (saving < s$min_saving) sprintf("only %.0f%% shorter", 100 * saving))
  list(ok = !length(problems), lost = lost, qualifier_rate = kept, lost_qualifiers = gone, qualifier_clauses = clauses,
       saving = saving, problems = problems)
}

# ---- Summarising one turn ----------------------------------------------------------------

TME_SUMMARY_SCHEMA <- paste0('{"proposition": string, "arguments": [string], "evidence": [{"claim": string, "source": string, "quote": string}], ',
                             '"assumptions": [string], "reasoning_summary": string, "counterarguments": [string], "uncertainties": [string], ',
                             '"confidence": string, "unresolved": [string], "claim_ids": [string], "omitted": [{"what": string, "why": string}]}')

tme_summary_messages <- function(turn, lost = character(0)) {
  # A length to aim for: a summary no shorter than the turn is pointless (the
  # check rejects it). Half the turn's words, as terse phrases.
  words <- max(40L, as.integer(0.5 * lengths(strsplit(trimws(turn$text %||% ""), "[[:space:]]+"))))
  list(list(role = "system", content = paste0(
         "You compress one turn of a multi-agent debate for the final synthesis. Keep the agent's position exactly, ",
         "with every number, percentage, year, citation marker like [1], URL and claim id (CLM-...) written as in the turn, ",
         "and every qualifier. Copy each clause that contains only if, unless, except, may, might, likely, not, no or never ",
         "WORD FOR WORD into \"assumptions\" or \"uncertainties\": rephrasing a condition loses it. Do not add, judge or soften anything. ",
         "Anything you leave out goes in \"omitted\" with the reason. Write terse phrases, not sentences: all the values together ",
         "must stay under ", words, " words. Leave a field empty rather than repeat anything. Reply with ONLY a JSON object:\n", TME_SUMMARY_SCHEMA)),
       list(role = "user", content = paste0(
         "Turn by ", turn$agent %||% "an agent", " (round ", turn$round %||% "?", "):\n\n", turn$text %||% "",
         if (length(lost)) paste0("\n\nYour previous summary lost these -- keep every one of them now: ", paste(lost, collapse = "; ")) else "")))
}

#' Summarise one turn, checked; NULL summary (use the original) when it cannot
#' be done faithfully. `who`: list(provider, key, model, fallbacks).
#' @return list(summary, text, ok, problems, usage = list of each call's record)
tme_summarise_turn <- function(cfg, turn, who) {
  s <- tme_compress_settings(cfg); calls <- list(); lost <- character(0); last <- NULL
  for (attempt in 1:2) {
    r <- llm_json(cfg, who$provider, tme_summary_messages(turn, lost), who$key, max_tokens = s$max_tokens, temperature = 0.1,
                  fallbacks = who$fallbacks %||% list(), model = who$model, required = c("proposition", "arguments"), purpose = "compression")
    calls[[length(calls) + 1L]] <- list(provider = r$provider %||% who$provider, model = r$model, usage = r$usage, cached = isTRUE(r$cached))
    if (is.null(r$parsed)) { last <- list(problems = paste("no summary:", r$error %||% "unparseable")); break }
    fid <- tme_fidelity(turn$text, r$parsed, cfg)
    if (fid$ok) return(list(summary = r$parsed, text = tme_summary_text(r$parsed), ok = TRUE, problems = character(0), usage = calls))
    lost <- c(fid$lost, if (fid$qualifier_rate < s$qualifier_keep)
      paste0("these clauses word for word: ", paste0('"', fid$qualifier_clauses, '"', collapse = " "))); last <- fid
  }
  list(summary = NULL, text = NULL, ok = FALSE, problems = last$problems %||% character(0), usage = calls)
}

# ---- The transcript the consensus reads -----------------------------------------------------

#' The transcript with summaries for the turns that have a faithful one, the
#' rest verbatim; each turn labelled with its id. `originals`: ids to give
#' verbatim even if summarised (the consensus asked for them).
tme_consensus_transcript <- function(history, originals = character(0)) {
  paste(vapply(seq_along(history), function(i) {
    h <- history[[i]]; id <- tme_turn_id(i)
    use_sum <- isTRUE(h$summary_ok) && nzchar(h$summary_text %||% "") && !(id %in% originals)
    paste0("[", id, " | Round ", h$round, "] ", h$agent, if (use_sum) " (SUMMARY of the turn)" else "", ":\n",
           if (use_sum) h$summary_text else h$text, "\n")
  }, ""), collapse = "\n")
}

#' The note the consensus prompt gets when some turns are summaries.
tme_originals_note <- function(history, k = 3) {
  ids <- vapply(seq_along(history), function(i) if (isTRUE(history[[i]]$summary_ok)) tme_turn_id(i) else "", "")
  ids <- ids[nzchar(ids)]
  if (!length(ids)) return("")
  paste0("NOTE: to keep the transcript short, turns ", paste(ids, collapse = ", "), " are given as checked SUMMARIES ",
         "(every number, citation, URL and claim id kept). If the exact wording of a summarised turn matters to your verdict, ",
         "list its id in \"need_originals\" (at most ", k, "); you will then be given those turns in full.\n")
}
