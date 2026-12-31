# =============================================================================
# moderator.R -- per-round moderation + knowledge-graph extraction
# -----------------------------------------------------------------------------
# One structured-JSON LLM call per round (not per metric) keeps cost/latency
# bounded as rounds scale. The moderator's PERSONALITY comes from config
# (moderators.json -> style_prompt) but the OUTPUT SCHEMA is always the same,
# so downstream code (KG, analytics) doesn't care which moderator ran.
# Falls back to a base-R heuristic if the model doesn't return valid JSON, so
# a round never silently produces an empty graph.
# =============================================================================

# reasoning_effort is deliberately NULL here: structured-JSON call, reasoning
# tokens would starve the output budget and truncate the JSON.
# ---- the debate's objective, beyond the agents' turns (the user's request, 2026-12-25) ----
# The objective used to reach only the Planner and each agent's turn; the
# moderator and the consensus never saw it, so every debate ended in the same
# verdict shape whatever it was for. Both now get it. An unknown or empty
# objective adds nothing, so their prompts are as before.
#' The moderator's line about the objective ("" if none).
objective_moderator_line <- function(cfg, objective) {
  o <- if (nzchar(objective %||% "")) cfg_find(cfg$objectives, objective) else NULL
  if (is.null(o)) return("")
  paste0("The deliberation's shared objective is ", toupper(o$name), ": ", o$description %||% "", " ",
         "In the agreements, disagreements and uncertainty, report how far this round moved the panel toward that objective.\n")
}
#' The consensus block about the objective ("" if none): what the panel was
#' trying to achieve, and what the synthesis should put first.
objective_synthesis_block <- function(cfg, objective) {
  o <- if (nzchar(objective %||% "")) cfg_find(cfg$objectives, objective) else NULL
  if (is.null(o)) return("")
  paste0("THE DELIBERATION'S OBJECTIVE: ", toupper(o$name), " -- ", o$description %||% "", "\n",
         if (nzchar(o$synthesis_focus %||% "")) paste0("Shape the synthesis to serve it: ", o$synthesis_focus, "\n") else "",
         "Keep every field of the JSON below; the objective decides what each field emphasises, never which fields there are.\n\n")
}

moderator_call <- function(cfg, topic, round_texts, round_number, provider_id, api_key,
                           mode_name, moderator_name = "Neutral", use_cache = FALSE,
                           fallbacks = list(), model = NULL, objective = NULL) {
  # `model`: optional, for the primary provider only (NULL = its default_model,
  # as the main debate loop uses). The workbench passes the user's choice.
  mod_cfg <- cfg_find(cfg$moderators, moderator_name)
  style <- if (!is.null(mod_cfg)) mod_cfg$style_prompt else "You are a neutral moderator."
  # Flaws in the reasoning, by the taxonomy's argument-stage types (R/argument_check.R, phase 4).
  ap <- if (exists("arg_prompt", mode = "function")) arg_prompt(cfg) else list(block = "", field = "")
  prompt <- paste0(
    style, "\n",
    "You are moderating a multi-agent discussion on: \"", topic, "\".\n",
    objective_moderator_line(cfg, objective),
    "Below are this round's contributions (round ", round_number, ", mode: ", mode_name, ").\n\n",
    paste(vapply(names(round_texts), function(n) paste0(n, ": ", round_texts[[n]]), character(1)),
          collapse = "\n\n"),
    ap$block,
    "\n\nRespond with ONLY a single JSON object (no prose, no markdown fences) with this schema:\n",
    '{"agreements": [string], "disagreements": [string], "evidence_used": [string], ',
    '"fallacies": [string], "new_hypotheses": [string], "uncertainty": string, ',
    '"group_confidence_pct": number, ',
    '"nodes": [{"id": string, "type": "Idea|Claim|Evidence|Question|Assumption|Counterargument", "label": string}], ',
    '"edges": [{"from": string, "to": string, "relation": "Supports|Contradicts|DependsOn|Extends|Refines|Rejects"}]', ap$field, '}'
  )
  # 3500 gives the schema headroom once several agents are in a round.
  # 4000 tokens + a self-correcting retry (via llm_json): the nodes/edges JSON
  # grows with the number of agents, so truncation is the usual cause of an
  # unparseable reply.
  r <- llm_json(cfg, provider_id, list(list(role = "user", content = prompt)),
                api_key, max_tokens = META_MAX_TOKENS, temperature = 0.2, use_cache = use_cache,
                fallbacks = fallbacks, model = model, purpose = "moderation",
                # a reply with none of these is a fragment of the record (e.g. its nodes array): retried, never kept
                required = c("agreements", "disagreements", "fallacies", "new_hypotheses", "nodes", "edges", "group_confidence_pct"))
  meta <- list(usage = r$usage, model = r$model, cached = r$cached, provider = r$provider,
               failovers = r$failovers)   # why any earlier provider was passed over
  if (!isTRUE(r$ok)) {
    return(c(list(ok = FALSE, error = r$error,
                  data = heuristic_round_summary(round_texts, reason = "call failed")), meta))
  }
  if (is.null(r$parsed)) {
    return(c(list(ok = FALSE,
                  error = paste0("Moderator returned non-JSON after a retry; used heuristic. Output began: ",
                                 json_snippet(r$text)),
                  data = heuristic_round_summary(round_texts, reason = "unparseable reply")), meta))
  }
  d <- canonicalize_extraction(r$parsed)
  # Keep only the reasoning flags that check out: a known argument-stage type, a
  # speaker of this round, words that are in that speaker's turn.
  if (exists("arg_clean", mode = "function")) {
    ac <- arg_clean(d$argument_issues, cfg, round_texts, round_number)
    d$argument_issues <- ac$issues; d$argument_issues_dropped <- ac$dropped
  }
  c(list(ok = TRUE, error = NULL, data = d), meta)
}

# The schema above asks for a Title-case vocabulary, and a dozen places downstream
# match those strings exactly: node colours, Idea Evolution, the claim ledger handed
# to the Synthesiser, the windowed claims digest, and the contradiction counts behind
# the quality scorecard. Models answer "claim" or "contradicts" often enough, and
# every one of those matches then fails silently -- the claim drops out of the
# ledger, the edge draws grey instead of red, and the scorecard records zero
# challenges for a round that was full of them. Canonicalise case at the single
# point where moderator output enters the app. A value outside the vocabulary is
# returned untouched, so nothing that works today changes.
.KG_NODE_TYPES <- c("Idea", "Claim", "Evidence", "Question", "Assumption", "Counterargument")
.KG_RELATIONS  <- c("Supports", "Contradicts", "DependsOn", "Extends", "Refines", "Rejects")

# Letters-only comparison so "depends on", "depends_on" and "DependsOn" all land
# on the same canonical token.
.canon_token <- function(x, vocab) {
  if (is.null(x) || length(x) != 1 || is.na(x)) return(x)
  hit <- match(tolower(gsub("[^A-Za-z]", "", as.character(x))), tolower(vocab))
  if (is.na(hit)) x else vocab[hit]
}

# One readable string for an entry of a moderator list field. The schema asks
# for strings, but models sometimes return small objects: Mistral returned each
# fallacy as {type, agent, quote, why} (the debate-mode study, 31 Dec 2026).
# unlist() turns such an entry into four items, so the scorecard counted every
# fallacy four times and the transcript printed its parts as separate items.
# Every reader of these fields counts and prints through mod_items().
mod_item_text <- function(x) {
  if (is.null(x)) return("")
  flat <- function(v) trimws(paste(as.character(unlist(v, use.names = FALSE)), collapse = " "))
  if (!is.list(x)) return(flat(x))
  f <- function(k) flat(x[[k]])
  if (any(c("agent", "quote", "why", "reason", "explanation") %in% names(x))) {
    ty <- f("type"); if (grepl("^[0-9]+$", ty)) ty <- ""          # a bare code number tells a reader nothing
    who <- f("agent"); q <- f("quote")
    why <- if (nzchar(f("why"))) f("why") else if (nzchar(f("reason"))) f("reason") else f("explanation")
    lead <- paste0(if (nzchar(ty)) paste0(ty, ": ") else "", if (nzchar(who)) paste0(who, if (nzchar(q)) ": " else "") else "",
                   if (nzchar(q)) paste0("\"", q, "\"") else "")
    s <- if (nzchar(lead) && nzchar(why)) paste0(lead, " (", why, ")") else paste0(lead, why)
    if (nzchar(trimws(s))) return(trimws(s))
  }
  vals <- vapply(x, flat, "")
  paste(vals[nzchar(vals)], collapse = " -- ")
}
#' The entries of a moderator list field as strings, one per entry (empty ones dropped).
mod_items <- function(x) {
  if (is.null(x) || !length(x)) return(character(0))
  if (!is.list(x)) x <- as.list(x)
  v <- vapply(x, mod_item_text, "")
  v[nzchar(trimws(v))]
}
#' How many entries a moderator list field has (an object entry counts once).
mod_count <- function(x) length(mod_items(x))
.MOD_TEXT_LISTS <- c("agreements", "disagreements", "evidence_used", "fallacies", "new_hypotheses")

canonicalize_extraction <- function(data) {
  if (!is.list(data)) return(data)
  # Object entries in the string-list fields become one string each.
  for (k in intersect(.MOD_TEXT_LISTS, names(data)))
    if (is.list(data[[k]]) && any(vapply(data[[k]], is.list, NA))) data[[k]] <- as.list(mod_items(data[[k]]))
  if (is.list(data$nodes) && length(data$nodes) > 0)
    data$nodes <- lapply(data$nodes, function(n) {
      if (is.list(n) && !is.null(n$type)) n$type <- .canon_token(n$type, .KG_NODE_TYPES)
      n
    })
  if (is.list(data$edges) && length(data$edges) > 0)
    data$edges <- lapply(data$edges, function(e) {
      if (is.list(e) && !is.null(e$relation)) e$relation <- .canon_token(e$relation, .KG_RELATIONS)
      e
    })
  data
}

# Marks a round whose extraction failed and was replaced by
# heuristic_round_summary(). The writer (below) and the reader (the Run
# Integrity check, integrity.R) share this one constant, so rewording it cannot
# silently break detection. Sessions saved before the explicit `heuristic`
# flag existed carry only this string -- which is why the reader checks both.
.HEURISTIC_UNCERTAINTY <- "Not machine-extracted this round (heuristic fallback)."

# Pure base-R fallback so a round never fails outright. Synthesizes one Claim
# node per non-empty turn (label = the turn's first sentence) so the graph is
# never empty when the conversation isn't.
#
# The price: those nodes are pseudo-claims -- often a markdown heading -- with
# no edges, yet every downstream count takes them as real extraction. The
# record therefore says so explicitly (`heuristic = TRUE`, plus why), so the
# Run Integrity report can flag the round after the live run's toast is gone.
# `reason` is a short category ("call failed" / "unparseable reply"); the full
# error text goes to the run log, not into saved sessions.
heuristic_round_summary <- function(round_texts, reason = "") {
  all_txt <- paste(unlist(round_texts), collapse = " ")
  conf_matches <- regmatches(all_txt, gregexpr("Confidence:\\s*([0-9]{1,3})%", all_txt, ignore.case = TRUE))[[1]]
  confs <- as.numeric(gsub("[^0-9]", "", conf_matches))
  nm <- names(round_texts)
  nodes <- lapply(seq_along(round_texts), function(i) {
    txt <- round_texts[[i]]
    if (is.null(txt) || length(txt) == 0 || is.na(txt) ||
        nchar(trimws(txt)) == 0 || grepl("^\\[ERROR", trimws(txt))) return(NULL)
    flat <- gsub("\\s+", " ", substr(txt, 1, 400))
    first_sentence <- trimws(sub("([.!?]).*$", "\\1", flat))
    label <- if (nchar(first_sentence) > 0) first_sentence else trimws(substr(txt, 1, 160))
    label <- substr(label, 1, 160)
    agent_nm <- if (!is.null(nm) && length(nm) >= i && nzchar(nm[i])) nm[i] else paste0("agent", i)
    list(id = paste0("turn_", gsub("[^A-Za-z0-9]", "_", agent_nm)), type = "Claim", label = label)
  })
  nodes <- Filter(Negate(is.null), nodes)
  list(agreements = list(), disagreements = list(), evidence_used = list(),
       fallacies = list(), new_hypotheses = list(),
       uncertainty = .HEURISTIC_UNCERTAINTY,
       group_confidence_pct = if (length(confs) > 0) mean(confs) else 50,
       nodes = nodes, edges = list(),
       heuristic = TRUE, heuristic_reason = as.character(reason %||% "")[1])
}
