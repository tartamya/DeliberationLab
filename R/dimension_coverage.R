# =============================================================================
# dimension_coverage.R -- how much of the debate went to each dimension, and from whom?
# -----------------------------------------------------------------------------
# The user's request, 1 Jan 2027, with the one-expert-per-dimension panel. The
# Planner names the dimensions a question must be judged on; nothing checked
# afterwards that the debate weighed them. This estimates each dimension's SHARE
# OF THE DEBATE'S ATTENTION, who gave it that attention, and for a
# dimension-anchored panel whether each owner gave its own dimension more than
# an even share.
#
# How: in every turn, the words that mark each dimension are counted -- its own
# name (weight 2) and the words that describe it (weight 1: its description and
# questions in config/domains.json, and the Planner's reason for choosing it).
# The turn's attention is split between the dimensions in proportion, and a
# dimension's share is its average over the turns. It is compared with an even
# split (1 / the number of dimensions): below 40% of that is "little attention",
# below 10% "hardly discussed".
#
# A yes/no "was it mentioned" test was tried first and dropped: real turns run
# to 800-1,000 words, so every dimension was "mentioned" in nearly every turn of
# three saved debates. Shares separate them. It is still a word count, not a
# judgement: a dimension argued in other words is undercounted, and a dimension
# with a long list of describing words can gain. The report says so. No API call.
#
# Pure functions: no reactivity, no file I/O.
# =============================================================================

.DC_STOP <- c("about", "above", "after", "again", "against", "also", "among", "another", "because", "before", "being",
  "below", "between", "both", "cannot", "could", "does", "doing", "down", "during", "each", "either", "enough", "even",
  "every", "from", "further", "have", "having", "here", "into", "itself", "just", "least", "less", "like", "made", "make",
  "many", "matter", "matters", "more", "most", "much", "must", "need", "other", "over", "same", "should", "since", "some",
  "such", "than", "that", "their", "them", "then", "there", "these", "they", "this", "those", "through", "under", "until",
  "upon", "very", "what", "when", "where", "whether", "which", "while", "will", "with", "within", "without", "would",
  "your", "question", "questions", "topic", "issue", "issues", "dimension", "dimensions", "consider", "considered",
  "important", "relevant", "known", "work", "works", "best", "well", "here", "debate", "really", "thing", "things",
  "whom", "who", "how", "why", "the", "and", "for", "are", "its", "not", "but", "can", "has", "was", "all", "any")
# A word's stem: lower case, letters only, a plural s dropped, first six letters (cost/costs, economic/economics).
.dc_stems <- function(text, min_chars = 4L) {
  w <- tolower(unlist(strsplit(paste(as.character(unlist(text)), collapse = " "), "[^[:alpha:]]+")))
  w <- w[nchar(w) >= min_chars & !(w %in% .DC_STOP)]
  w <- ifelse(nchar(w) > 4 & grepl("[^s]s$", w), sub("s$", "", w), w)   # plurals: harms -> harm, costs -> cost
  unique(substr(w, 1, 6))
}

#' The words that mark a dimension: strong (its own name) and descriptive (the rest).
dc_keywords <- function(dim, cfg = NULL) {
  nm <- as.character(dim$name %||% "")[1]
  cd <- if (!is.null(cfg)) cfg_find(cfg$dimensions, nm) else NULL
  strong <- .dc_stems(nm, min_chars = 3L)   # the name's own words, short ones too (law, tax)
  desc <- setdiff(.dc_stems(c(cd$description, unlist(cd$questions), dim$why)), strong)
  list(name = nm, strong = strong, desc = desc)
}

# Every word's stem in a text, repeats kept (for counting).
.dc_tokens <- function(text) {
  w <- tolower(unlist(strsplit(paste(as.character(unlist(text)), collapse = " "), "[^[:alpha:]]+")))
  w <- w[nchar(w) >= 3 & !(w %in% .DC_STOP)]
  w <- ifelse(nchar(w) > 4 & grepl("[^s]s$", w), sub("s$", "", w), w)
  substr(w, 1, 6)
}
.dc_score <- function(tokens, kw) 2 * sum(tokens %in% kw$strong) + sum(tokens %in% kw$desc)

.DC_LITTLE <- 0.4; .DC_HARDLY <- 0.1   # of an even share
#' Each dimension's share of the debate's attention, who gave it, and its owner.
#' @param dims the plan's dimensions (list of list(name, importance, why))
#' @param active the ticked dimension names (NULL = all of them)
dimension_coverage <- function(history, dims, agents = list(), cfg = NULL, active = NULL) {
  dims <- Filter(function(d) nzchar(as.character(d$name %||% "")[1]), dims %||% list())
  if (!is.null(active)) dims <- Filter(function(d) as.character(d$name)[1] %in% active, dims)
  turns <- Filter(function(h) !isFALSE(h$ok) && nzchar(as.character(h$text %||% "")[1]) &&
                    !grepl("^\\[ERROR", as.character(h$text)[1]), history %||% list())
  if (!length(dims) || !length(turns)) return(NULL)
  speakers <- vapply(turns, function(h) as.character(h$agent %||% "?")[1], "")
  kws <- lapply(dims, dc_keywords, cfg = cfg)
  toks <- lapply(turns, function(h) .dc_tokens(h$text))
  S <- matrix(vapply(toks, function(t) vapply(kws, .dc_score, 0, tokens = t), numeric(length(kws))), nrow = length(kws))
  S <- t(S)                                                         # turns x dimensions
  sh <- S / pmax(rowSums(S), 1)                                     # each turn's attention, split (a turn with no marks gives none)
  even <- 1 / length(dims)
  owner_of <- function(nm) {
    o <- Filter(function(a) identical(tolower(trimws(as.character(a$dimension %||% "")[1])), tolower(trimws(nm))), agents %||% list())
    if (length(o)) as.character(o[[1]]$name) else ""
  }
  focus <- apply(S, 1, function(r) if (max(r) > 0) which.max(r) else NA_integer_)
  rows <- lapply(seq_along(kws), function(j) {
    share <- mean(sh[, j])
    by <- tapply(sh[, j], factor(speakers, levels = unique(speakers)), sum); by <- by[!is.na(by) & by > 0]
    by <- if (length(by)) by / sum(by) else by; by <- by[order(-by)]      # who gave this dimension its attention
    own <- owner_of(kws[[j]]$name); mine <- speakers == own
    own_share <- if (nzchar(own) && any(mine)) mean(sh[mine, j]) else NA_real_
    list(name = kws[[j]]$name, owner = own, share = share, ratio = share / even,
         focus_turns = sum(focus == j, na.rm = TRUE), mentions = sum(S[, j] > 0),
         by = stats::setNames(as.numeric(by), names(by)),
         owner_share = own_share, owner_quiet = !is.na(own_share) && own_share < even,
         status = if (share / even < .DC_HARDLY) "hardly discussed" else if (share / even < .DC_LITTLE) "little attention" else "covered")
  })
  rows <- rows[order(-vapply(rows, `[[`, 0, "share"))]
  list(rows = rows, n_turns = length(turns), even = even,
       owners = any(vapply(rows, function(r) nzchar(r$owner), logical(1))))
}

#' Dimensions that need attention, as short phrases ("Ethics: little attention (2% of the debate)", ...).
dc_problems <- function(cv) {
  if (is.null(cv)) return(character(0))
  if (!is.null(cv$judge)) return(unlist(lapply(cv$rows, function(r) { j <- .dj_row(cv, r$name); if (is.null(j)) return(NULL)
    c(if (j$verdict %in% c("absent", "passing")) sprintf("%s: %s (AI judgement)", r$name, DJ_LEVELS[[j$verdict]]),
      if (identical(j$verdict, "")) sprintf("%s: not judged (AI judgement)", r$name),
      if (nzchar(r$owner) && !(j$verdict %in% c("absent", "")) && !(r$owner %in% names(j$by)))
        sprintf("%s's lead %s did not argue it (AI judgement)", r$name, r$owner)) })))
  c(unlist(lapply(cv$rows, function(r) if (r$status != "covered")
      sprintf("%s: %s (%.0f%% of the debate; an even share is %.0f%%)", r$name, r$status, 100 * r$share, 100 * cv$even))),
    unlist(lapply(cv$rows, function(r) if (isTRUE(r$owner_quiet))
      sprintf("%s's lead %s gave it %.0f%% of its own turns, less than an even share", r$name, r$owner, 100 * r$owner_share))))
}

.DC_NOTE <- paste("A word count, not a judgement: each turn's attention is split between the dimensions by the words",
                  "that mark them (the name counts double). A dimension argued in other words is undercounted.")
.dc_who <- function(r, n = 3) if (length(r$by)) paste(sprintf("%s %.0f%%", utils::head(names(r$by), n), 100 * utils::head(r$by, n)), collapse = ", ") else "--"

coverage_text <- function(cv) {
  if (is.null(cv)) return("")
  lines <- c("DIMENSION COVERAGE (share of the debate's attention)",
             sprintf("  %d debate turns; an even share is %.0f%%.", cv$n_turns, 100 * cv$even))
  for (r in cv$rows) lines <- c(lines, sprintf("  %-17s %-30s %4.0f%%  main focus of %d turn%s%s  -- %s", toupper(r$status), r$name, 100 * r$share,
                                               r$focus_turns, if (r$focus_turns == 1) "" else "s",
                                               if (nzchar(r$owner)) paste0("; lead: ", r$owner, if (r$owner_quiet) " (seldom on it)" else "") else "",
                                               .dc_who(r)))
  if (!is.null(cv$judge)) {
    lines <- c(lines, "", paste0("  AI JUDGEMENT (", cv$judge$by_model, ")"))
    for (r in cv$rows) { j <- .dj_row(cv, r$name); if (is.null(j)) next
      lines <- c(lines, sprintf("  %-30s %s%s", r$name, if (nzchar(j$verdict)) DJ_LEVELS[[j$verdict]] else "not judged", if (length(j$by)) paste0(" -- ", .dj_by(j)) else ""),
                 if (nzchar(j$quote)) paste0("      \"", j$quote, "\""), if (nzchar(j$missing)) paste0("      Still lacks: ", j$missing)) }
    if (nzchar(cv$judge$overall)) lines <- c(lines, paste0("  ", cv$judge$overall))
  }
  paste(c(lines, paste0("  ", .DC_NOTE)), collapse = "\n")
}

coverage_html <- function(cv) {
  if (is.null(cv)) return(NULL)
  h <- htmltools::tags
  col <- c(covered = "#1E8449", `little attention` = "#B9770E", `hardly discussed` = "#C0392B")
  bad <- if (!is.null(cv$judge)) length(dc_problems(cv)) else sum(vapply(cv$rows, function(r) r$status != "covered" || isTRUE(r$owner_quiet), logical(1)))
  top <- max(vapply(cv$rows, `[[`, 0, "share"), cv$even)
  bar <- function(r) h$div(style = "position:relative; height:10px; background:#EEF1F4; border-radius:3px; min-width:90px;",
    h$div(style = sprintf("position:absolute; left:0; top:0; bottom:0; width:%.1f%%; background:%s; border-radius:3px;", 100 * r$share / top, col[[r$status]])),
    h$div(title = "an even share", style = sprintf("position:absolute; top:-2px; bottom:-2px; left:%.1f%%; border-left:2px dashed #5D6D7E;", 100 * cv$even / top)))
  rows <- lapply(cv$rows, function(r) h$tr(
    h$td(h$b(r$name)),
    h$td(style = "width:22%;", bar(r)),
    h$td(style = "text-align:right; white-space:nowrap;", sprintf("%.0f%%", 100 * r$share)),
    h$td(style = "text-align:right;", r$focus_turns),
    if (cv$owners) h$td(if (nzchar(r$owner)) r$owner else h$span(class = "text-muted", "--"),
                        if (isTRUE(r$owner_quiet)) h$span(style = "color:#B9770E;", sprintf(" (%.0f%% of its turns)", 100 * r$owner_share)) else NULL),
    h$td(class = "small", .dc_who(r)),
    h$td(h$span(style = paste0("font-weight:700; color:", col[[r$status]], ";"), r$status)),
    if (!is.null(cv$judge)) .dj_cell(.dj_row(cv, r$name))))
  h$div(class = "info-card", style = paste0("border-left-color:", if (bad) "#B9770E" else "#1E8449", ";"),
    h$h5("Dimension coverage"),
    h$p(style = "margin:2px 0 6px 0;",
        sprintf("How the debate's attention was shared between %d dimension%s over %d turns; the dashed line is an even share (%.0f%%)%s.",
                length(cv$rows), if (length(cv$rows) == 1) "" else "s", cv$n_turns, 100 * cv$even,
                if (bad) sprintf("; %d need%s attention", bad, if (bad == 1) "s" else "") else "")),
    h$table(class = "table table-sm", style = "margin-bottom:4px;",
      h$thead(h$tr(h$th("Dimension"), h$th("Attention"), h$th(style = "text-align:right;", "Share"),
                   h$th(style = "text-align:right;", "Main focus (turns)"), if (cv$owners) h$th("Leads on it"),
                   h$th("Who gave it attention"), h$th("Status"), if (!is.null(cv$judge)) h$th("AI judgement"))),
      h$tbody(rows)),
    h$p(class = "text-muted", style = "font-size:0.82em; margin:0;",
        sprintf("Little attention: under %.0f%% of an even share; hardly discussed: under %.0f%%. ", 100 * .DC_LITTLE, 100 * .DC_HARDLY), .DC_NOTE),
    if (!is.null(cv$judge)) h$p(style = "font-size:0.88em; margin:6px 0 0 0;", h$b("AI judgement: "), cv$judge$overall,
      h$span(class = "text-muted", sprintf(" (%s, %s%s%s)", cv$judge$by_model, format(cv$judge$at, "%d %b %H:%M"),
        if (isTRUE(cv$judge$cut)) "; long turns were cut to fit" else "",
        if (cv$judge$quotes_dropped > 0) sprintf("; %d quote(s) not found in the debate were left out", cv$judge$quotes_dropped) else ""))))
}

# ---- the AI judgement (the user's request, 1 Jan 2027) ----------------------------------
# The word count above is free but rough. On request, one call to the meta provider
# reads the debate and says, for each dimension in play, whether it was argued
# SUBSTANTIALLY, touched IN PASSING or NOT ADDRESSED, by whom, with a verbatim quote
# of its strongest treatment and what a proper treatment still lacks. The reply is
# checked before it is shown: unknown dimensions and participants are dropped, and a
# quote that is not in the debate is left out. The judgement belongs to one debate at
# one length (dj_current): a later turn or another set of dimensions makes it stale.
DJ_LEVELS <- c(substantial = "argued substantially", passing = "touched in passing", absent = "not addressed")
.DJ_CHARS <- 120000L                                              # the transcript's budget (about 30k tokens)
.dj_key <- function(x) trimws(gsub("[^[:alnum:]]+", " ", tolower(paste(as.character(unlist(x)), collapse = " "))))
.dj_level <- function(x) {
  v <- .dj_key(x)
  if (!nzchar(v)) return("")
  if (grepl("\\b(absent|none|not|no|missing|ignored|unaddressed|never)\\b", v, perl = TRUE)) return("absent")   # "not substantial" is absent-leaning: checked first
  if (grepl("\\b(passing|pass|brief|briefly|mention|mentioned|superficial|superficially|partial|partially|light|lightly|weak|shallow|touched)\\b", v, perl = TRUE)) return("passing")
  if (grepl("\\b(substan|substantial|substantially|substantive|deep|deeply|thorough|thoroughly|strong|full|fully|extensive|extensively|detailed)\\b", v, perl = TRUE)) return("substantial")
  ""
}
.dj_turns <- function(history) Filter(function(h) !isFALSE(h$ok) && nzchar(as.character(h$text %||% "")[1]) &&
                                        !grepl("^\\[ERROR", as.character(h$text)[1]), history %||% list())
#' The debate as the judge reads it: one block per turn, each cut to its share of the budget.
dj_transcript <- function(history) {
  tt <- .dj_turns(history); if (!length(tt)) return(list(text = "", cut = FALSE, n = 0L))
  cap <- max(1500L, floor(.DJ_CHARS / length(tt)))
  txt <- vapply(tt, function(h) { s <- gsub("\\s+", " ", as.character(h$text)[1]); if (nchar(s) > cap) paste0(substr(s, 1, cap), " [...]") else s }, "")
  cut <- any(vapply(tt, function(h) nchar(gsub("\\s+", " ", as.character(h$text)[1])) > cap, logical(1)))
  list(text = paste(sprintf("[Round %s] %s: %s", vapply(tt, function(h) as.character(h$round %||% "?")[1], ""),
                            vapply(tt, function(h) as.character(h$agent %||% "?")[1], ""), txt), collapse = "\n\n"),
       cut = cut, n = length(tt))
}
.dj_dims <- function(dims, active) {
  dims <- Filter(function(d) nzchar(as.character(d$name %||% "")[1]), dims %||% list())
  if (!is.null(active)) dims <- Filter(function(d) as.character(d$name)[1] %in% active, dims)
  dims
}
dj_messages <- function(topic, dims, agents, history) {
  tr <- dj_transcript(history)
  lead <- function(nm) { o <- Filter(function(a) identical(.dj_key(a$dimension %||% ""), .dj_key(nm)), agents %||% list())
    if (length(o)) paste0(" (lead: ", o[[1]]$name, ")") else "" }
  dl <- paste(vapply(dims, function(d) paste0("- ", d$name, lead(d$name), if (nzchar(as.character(d$why %||% "")[1])) paste0(": ", d$why) else ""), ""), collapse = "\n")
  list(list(role = "user", content = paste0(
    "You are auditing a deliberation between AI participants. For each DIMENSION below, judge how the debate actually treated it:\n",
    "- substantial: at least one participant made an argument specific to this dimension, with reasons or evidence;\n",
    "- passing: it was named or gestured at, without a real argument;\n",
    "- absent: it was not addressed.\n",
    "Judge the content, not the labels: a participant seated to lead on a dimension who never argued it does not count. ",
    "For each dimension list the participants who addressed it and how deeply; copy VERBATIM one continuous passage (exactly as written, under 25 words; do not shorten, join or reword sentences) ",
    "the passage that treats it best, or \"\" if absent; and say in one sentence what a proper treatment still lacks (\"\" if nothing).\n\n",
    "TOPIC: ", topic %||% "", "\n\nDIMENSIONS:\n", dl, "\n\n",
    "THE DEBATE", if (tr$cut) " (long turns are cut, marked [...])" else "", ":\n", tr$text, "\n\n",
    "Respond with ONLY a JSON object: {\"dimensions\": [{\"name\": string (exactly as listed), ",
    "\"verdict\": \"substantial\" | \"passing\" | \"absent\", \"by\": [{\"participant\": string, \"depth\": \"substantial\" | \"passing\"}], ",
    "\"quote\": string, \"missing\": string}], \"overall\": string (one or two sentences on the balance of the debate)}")))
}
#' The call's likely size and price, for the button.
dj_estimate <- function(cfg, provider_id, model, topic, dims, agents, history) {
  m <- dj_messages(topic, dims, agents, history)
  tin <- ceiling(nchar(m[[1]]$content) / 3.6); tout <- 250 + 180 * length(dims)
  pr <- tryCatch(model_price(cfg, provider_id, model), error = function(e) NULL)
  list(tokens_in = tin, tokens_out = tout, usd = if (is.null(pr)) NA_real_ else price_usd(pr, tin, tout))
}
.dj_norm_text <- function(x) trimws(gsub("\\s+", " ", gsub("[^[:alnum:][:space:]]", " ", tolower(paste(as.character(unlist(x)), collapse = " ")))))
#' Is a quote in the debate? Verbatim, or near it: at least 80% of its words in one unbroken run
#' (a live judgement dropped a word from a 16-word quote; paraphrases matched 4-7 words in a row).
.dj_quote_ok <- function(q, body, min_frac = 0.8) {
  nq <- .dj_norm_text(q); if (!nzchar(nq)) return(FALSE)
  if (grepl(nq, body, fixed = TRUE)) return(TRUE)
  w <- strsplit(nq, " ", fixed = TRUE)[[1]]; need <- ceiling(min_frac * length(w))
  if (length(w) < 5) return(FALSE)
  for (i in seq_len(length(w) - need + 1)) if (grepl(paste(w[i:(i + need - 1)], collapse = " "), body, fixed = TRUE)) return(TRUE)
  FALSE
}
#' Check a reply against the debate: known dimensions and participants only, real quotes only.
dj_validate <- function(parsed, dims, history) {
  tt <- .dj_turns(history); speakers <- unique(vapply(tt, function(h) as.character(h$agent %||% "?")[1], ""))
  body <- .dj_norm_text(vapply(tt, function(h) as.character(h$text)[1], ""))
  got <- parsed$dimensions %||% list(); gk <- vapply(got, function(g) .dj_key(g$name), "")
  who <- function(p) { k <- .dj_key(p); hit <- speakers[.dj_key(speakers) == k]
    if (!length(hit) && nzchar(k)) hit <- speakers[vapply(speakers, function(s) { sk <- .dj_key(s); grepl(k, sk, fixed = TRUE) || grepl(sk, k, fixed = TRUE) }, logical(1))]
    if (length(hit)) hit[1] else "" }
  dropped_q <- 0L
  rows <- lapply(dims, function(d) {
    j <- which(gk == .dj_key(d$name))[1]
    if (is.na(j)) return(list(name = d$name, verdict = "", by = character(0), quote = "", missing = ""))
    g <- got[[j]]; v <- .dj_level(g$verdict)
    by <- character(0)
    for (b in g$by %||% list()) { nm <- who(if (is.list(b)) b$participant else b); dp <- .dj_level(if (is.list(b)) b$depth else "passing")
      if (nzchar(nm) && !(nm %in% names(by))) by[nm] <- if (dp == "substantial") "substantial" else "passing" }
    if (identical(v, "absent")) by <- character(0)
    q <- trimws(as.character(unlist(g$quote %||% ""))[1] %||% ""); q <- sub("^[\"\u201c']+(.*?)[\"\u201d']+$", "\\1", q, perl = TRUE)
    if (nzchar(q) && !.dj_quote_ok(q, body)) { q <- ""; dropped_q <<- dropped_q + 1L }
    list(name = d$name, verdict = v, by = by, quote = q, missing = trimws(paste(as.character(unlist(g$missing %||% "")), collapse = " ")))
  })
  list(rows = rows, overall = trimws(paste(as.character(unlist(parsed$overall %||% "")), collapse = " ")),
       quotes_dropped = dropped_q, unknown = sum(!(gk %in% vapply(dims, function(d) .dj_key(d$name), ""))))
}
#' The judgement: one call, checked. Returns list(ok, judgement, usage, provider, model, error).
dimension_judge <- function(cfg, topic, dims, agents, history, provider_id, api_key, model = NULL, fallbacks = list(),
                            active = NULL, debate_id = NULL, use_cache = TRUE) {
  dims <- .dj_dims(dims, active); tr <- dj_transcript(history)
  if (!length(dims) || tr$n == 0) return(list(ok = FALSE, error = "No debate turns or no dimensions to judge."))
  r <- tryCatch(llm_json(cfg, provider_id, dj_messages(topic, dims, agents, history), api_key, max_tokens = 3000, temperature = 0,
                         use_cache = use_cache, fallbacks = fallbacks, model = model, required = "dimensions", purpose = "structured"),
                error = function(e) list(ok = FALSE, error = conditionMessage(e)))
  if (!isTRUE(r$ok) || is.null(r$parsed$dimensions))
    return(list(ok = FALSE, error = r$error %||% "no judgement returned", usage = r$usage, provider = r$provider, model = r$model))
  j <- dj_validate(r$parsed, dims, history)
  j$n_turns <- tr$n; j$dims <- vapply(dims, function(d) as.character(d$name)[1], ""); j$debate_id <- debate_id
  j$cut <- tr$cut; j$by_model <- paste0(r$provider %||% provider_id, " / ", r$model %||% model %||% "default"); j$at <- Sys.time()
  list(ok = TRUE, judgement = j, usage = r$usage, provider = r$provider, model = r$model)
}
#' Does a judgement still belong to this debate (same turns, same dimensions in play)?
dj_current <- function(j, cv, debate_id = NULL) {
  !is.null(j) && !is.null(cv) && identical(as.integer(j$n_turns), as.integer(cv$n_turns)) &&
    setequal(j$dims, vapply(cv$rows, `[[`, "", "name")) &&
    (is.null(debate_id) || is.null(j$debate_id) || identical(j$debate_id, debate_id))
}
#' Attach a current judgement to a coverage result (reports and Run Integrity read it there).
dc_attach_judge <- function(cv, j, debate_id = NULL) { if (dj_current(j, cv, debate_id)) cv$judge <- j; cv }
.dj_row <- function(cv, name) { if (is.null(cv$judge)) return(NULL); for (r in cv$judge$rows) if (identical(r$name, name)) return(r); NULL }
.dj_by <- function(r) if (length(r$by)) paste(sprintf("%s (%s)", names(r$by), r$by), collapse = ", ") else ""

.dj_cell <- function(j) {
  h <- htmltools::tags
  if (is.null(j)) return(h$td(class = "text-muted", "--"))
  col <- c(substantial = "#1E8449", passing = "#B9770E", absent = "#C0392B")
  h$td(class = "small",
    if (nzchar(j$verdict)) h$span(style = paste0("font-weight:700; color:", col[[j$verdict]], ";"), DJ_LEVELS[[j$verdict]]) else h$span(class = "text-muted", "not judged"),
    if (length(j$by)) h$div(.dj_by(j)),
    if (nzchar(j$quote)) h$div(h$em(paste0("\u201c", j$quote, "\u201d"))),
    if (nzchar(j$missing)) h$div(class = "text-muted", paste0("Still lacks: ", j$missing)))
}
