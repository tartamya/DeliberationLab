# =============================================================================
# planner.R -- the intelligence layer
# -----------------------------------------------------------------------------
# Input: a topic string. Output: a full deliberation design (dimensions,
# expert roles, reasoning styles, debate questions, recommended mode and
# moderator, expected agreements/controversies, required evidence, agent
# count). The planner uses an LLM with the config vocabulary injected; if the
# LLM call or JSON parse fails it falls back to a transparent keyword heuristic
# so the app never dead-ends. Nothing here is topic-specific.
# =============================================================================

# The five-role panel (from the adversarial-scrutiny model): panel label as it
# appears in the transcript -> library role that supplies constraints and dial
# presets. The Synthesiser is deliberately absent -- the consensus engine plays
# it after the debate, so seating it would double-count.
.FIVE_ROLE_PANEL <- list(
  # Seating order = speaking order. The Source Auditor speaks FIRST each round:
  # it audits the previous round's claims before this round's fresh argument
  # can anchor it, and the debaters then argue with the audit on the table.
  list(panel = "Source Auditor", lib = "Empirical Evidence Auditor"),
  list(panel = "Proposer",       lib = "Proponent / Causal Advocate"),
  list(panel = "Challenger",     lib = "Skeptic / Falsifier"),
  list(panel = "Steelman",       lib = "Steelman"))

# Normalize a five-role planner result: whatever the LLM returned, the panel is
# ALWAYS the four canonical roles in canonical order -- only the domain lenses
# and per-role reasoning/evidence come from the model (missing entries fall
# back to the library role's own defaults via empty overrides).
# The user's choice wins over the planner's recommendation, because the plan
# report is the record of the deliberation that will actually run. `chosen`
# records which fields the user set, so the report can say so rather than
# presenting their own selection back to them as advice.
# EXCEPTION: the five-role panel fixes mode and moderator architecturally --
# its four seated roles ARE the Adversarial Scrutiny protocol -- so a choice
# cannot be honoured there and the report says that instead.
# ---- every plan field in the shape the app expects ------------------------------------------
# A model may send a list where one text was expected ("evidence": ["trials",
# "reviews"]). Passed on as is, a field with two values broke the plan's page
# ("Text to be written must be a length-one character vector" -- reported with
# the Planner's free choice of experts, 2026-12-25) and the agents built from
# it. plan_tidy() joins such text into one string, keeps one value for a name or
# a recommendation, and makes numbers numbers. It is idempotent: run when a plan
# is made, when a saved debate is loaded, and before a plan is shown or printed.
.plan_text <- function(x, default = "") { v <- .cae_chr(x); if (length(v)) paste(v, collapse = "; ") else default }
.plan_one <- function(x, default = "") { v <- .cae_str(x); if (nzchar(v)) v else default }
.plan_num <- function(x, default) { v <- suppressWarnings(as.numeric(.cae_str(x))); if (length(v) == 1 && !is.na(v)) v else default }
plan_tidy <- function(plan) {
  if (!is.list(plan)) return(plan)
  plan$dimensions <- lapply(plan$dimensions %||% list(), function(d)
    list(name = .plan_one(d$name, "Uncategorized"), importance = .plan_num(d$importance, 0.6), why = .plan_text(d$why)))
  plan$experts <- lapply(plan$experts %||% list(), function(e) {
    e$role <- .plan_one(e$role, "Generalist Facilitator")
    if (!is.null(e$name)) e$name <- .plan_one(e$name)
    for (k in c("expertise", "reasoning", "evidence", "why")) e[[k]] <- .plan_text(e[[k]])
    e })
  for (k in c("recommended_mode", "recommended_moderator")) if (!is.null(plan[[k]])) plan[[k]] <- .plan_one(plan[[k]])
  for (k in c("rationale", "mode_rationale")) plan[[k]] <- .plan_text(plan[[k]])
  for (k in c("debate_questions", "expected_agreements", "expected_controversies", "required_evidence"))
    plan[[k]] <- as.list(.cae_chr(plan[[k]]))
  plan
}

.apply_chosen <- function(plan, settings, five = FALSE) {
  g <- function(k) trimws(as.character(settings[[k]] %||% ""))
  mode <- g("mode"); mod <- g("moderator"); obj <- g("objective")
  plan$objective <- obj
  # The five-role panel fixes only the MODE (its four seats are the Adversarial
  # Scrutiny protocol). The moderator is a free choice there too: the debate runs
  # with the selected one, so the plan keeps it -- replacing it with Neutral made
  # "Apply recommended" undo the Topic Finder's suggested moderator (2026-12-28).
  plan$chosen <- list(
    mode = if (!five && nzchar(mode)) mode else "",
    moderator = if (nzchar(mod)) mod else "",
    objective = obj)
  if (!five && nzchar(mode)) plan$recommended_mode <- mode
  if (nzchar(mod)) plan$recommended_moderator <- mod
  plan
}

.normalize_plan_five_role <- function(parsed, cfg, settings = list()) {
  as_chr_list <- function(x) if (is.null(x)) list() else as.list(unlist(x, use.names = FALSE))
  got <- parsed$experts %||% list()
  find_entry <- function(panel_name) {
    for (e in got) if (grepl(panel_name, as.character(e$role %||% ""), ignore.case = TRUE)) return(e)
    NULL
  }
  experts <- lapply(.FIVE_ROLE_PANEL, function(slot) {
    e <- find_entry(slot$panel)
    lens <- .plan_text(e$lens)     # one string even when the model sends a list (two values crashed the if() below)
    list(role = slot$lib, name = slot$panel,
         # the lens becomes the agent's expertise; shown as "Challenger" whose
         # expertise is e.g. "clinical pharmacology"
         expertise = lens,
         reasoning = as.character(e$reasoning %||% ""),
         evidence = as.character(e$evidence %||% ""),
         why = as.character(e$why %||% if (nzchar(lens)) paste0("Exercises the ", slot$panel, " function through a ", lens, " lens.") else ""))
  })
  dims <- lapply(parsed$dimensions %||% list(), function(d) {
    list(name = as.character(d$name %||% "Uncategorized"),
         importance = suppressWarnings(as.numeric(d$importance %||% 0.6)),
         why = as.character(d$why %||% ""))
  })
  .apply_chosen(list(
    dimensions = dims,
    experts = experts,
    debate_questions = as_chr_list(parsed$debate_questions),
    recommended_mode = "Adversarial Scrutiny",
    recommended_moderator = "Neutral",
    mode_rationale = paste("Fixed by the five-role panel: the four seated roles are the",
                           "Adversarial Scrutiny protocol, so the mode is not a free choice here."),
    expected_agreements = as_chr_list(parsed$expected_agreements),
    expected_controversies = as_chr_list(parsed$expected_controversies),
    required_evidence = as_chr_list(parsed$required_evidence),
    recommended_num_agents = length(experts),
    rationale = as.character(parsed$rationale %||% ""),
    panel = "five_role",
    source = "llm"
  ), settings, five = TRUE) |> plan_tidy()
}

# LLM-free five-role fallback: the fixed panel with no domain lenses (each role
# keeps its library expertise), so the app never dead-ends in this mode either.
planner_heuristic_five_role <- function(topic, cfg) {
  experts <- lapply(.FIVE_ROLE_PANEL, function(slot)
    list(role = slot$lib, name = slot$panel, expertise = "", reasoning = "", evidence = "",
         why = paste0("Fixed ", slot$panel, " function (heuristic fallback; no topic-specific lens).")))
  base <- planner_heuristic(topic, cfg, n_agents_hint = NULL)
  base$experts <- experts
  base$recommended_mode <- "Adversarial Scrutiny"
  base$recommended_moderator <- "Neutral"
  base$mode_rationale <- paste("Fixed by the five-role panel, not chosen: the seated roles are",
                               "the Adversarial Scrutiny protocol.")
  base$recommended_num_agents <- length(experts)
  base$panel <- "five_role"
  base
}

# Normalize a planner LLM result into the canonical plan shape, coercing types
# and clamping the agent count to a sane range.
.normalize_plan <- function(parsed, cfg, settings = list()) {
  as_chr_list <- function(x) if (is.null(x)) list() else as.list(unlist(x, use.names = FALSE))
  dims <- lapply(parsed$dimensions %||% list(), function(d) {
    list(name = as.character(d$name %||% "Uncategorized"),
         importance = suppressWarnings(as.numeric(d$importance %||% 0.6)),
         why = as.character(d$why %||% ""))
  })
  experts <- lapply(parsed$experts %||% list(), function(e) {
    list(role = as.character(e$role %||% "Generalist Facilitator"),
         name = NULL, expertise = "",
         reasoning = as.character(e$reasoning %||% ""),
         evidence = as.character(e$evidence %||% ""),
         why = as.character(e$why %||% ""))
  })
  n <- suppressWarnings(as.integer(round(as.numeric(parsed$recommended_num_agents %||% length(experts) %||% 3))))
  if (is.na(n) || n < 2) n <- max(2L, length(experts))
  n <- min(n, 20L)
  .apply_chosen(list(
    dimensions = dims,
    experts = experts,
    debate_questions = as_chr_list(parsed$debate_questions),
    recommended_mode = as.character(parsed$recommended_mode %||% "Round Table"),
    recommended_moderator = as.character(parsed$recommended_moderator %||% "Neutral"),
    # Why that mode, in the planner's own words. Empty when the model omitted it
    # (or when the mode came from a default rather than a choice).
    mode_rationale = as.character(parsed$mode_rationale %||% ""),
    expected_agreements = as_chr_list(parsed$expected_agreements),
    expected_controversies = as_chr_list(parsed$expected_controversies),
    required_evidence = as_chr_list(parsed$required_evidence),
    recommended_num_agents = n,
    rationale = as.character(parsed$rationale %||% ""),
    panel = "free",
    source = "llm"
  ), settings, five = FALSE) |> plan_tidy()
}

# Transparent, LLM-free fallback. Picks dimensions by keyword hits in the
# topic (defaulting to the highest-importance dimensions), derives experts
# from those dimensions' recommended categories, and makes conservative
# choices for mode/moderator. Clearly labeled source="heuristic".
planner_heuristic <- function(topic, cfg, n_agents_hint = NULL) {
  topic_l <- tolower(topic)
  score_dim <- function(d) {
    kws <- tolower(c(d$name, strsplit(d$description %||% "", "[ ,]+")[[1]]))
    hits <- sum(vapply(kws, function(k) if (nchar(k) > 3 && grepl(k, topic_l, fixed = TRUE)) 1 else 0, numeric(1)))
    (d$importance %||% 0.6) + 0.5 * hits
  }
  scored <- vapply(cfg$dimensions, score_dim, numeric(1))
  ord <- order(scored, decreasing = TRUE)
  chosen <- cfg$dimensions[utils::head(ord, 6)]
  dims <- lapply(chosen, function(d) list(name = d$name, importance = d$importance %||% 0.6,
                                          why = "Selected by keyword/importance heuristic."))
  cats <- unique(unlist(lapply(chosen, function(d) unlist(d$recommended_categories))))
  cats <- cats[!is.na(cats)]
  role_pool <- Filter(function(r) r$category %in% cats, cfg$roles)
  if (length(role_pool) == 0) role_pool <- cfg$roles
  n <- n_agents_hint %||% max(2L, min(4L, length(role_pool)))
  pick <- role_pool[utils::head(seq_along(role_pool), n)]
  experts <- lapply(pick, function(r) list(role = r$name, reasoning = r$reasoning %||% "",
                                           evidence = r$evidence %||% "",
                                           why = paste("Covers the", r$category, "dimension.")))
  list(
    dimensions = dims, experts = experts,
    debate_questions = lapply(chosen, function(d) (d$questions %||% list("What matters most here?"))[[1]]),
    recommended_mode = "Panel Discussion", recommended_moderator = "Neutral",
    mode_rationale = paste("Heuristic fallback, not a considered choice: Panel Discussion is the",
                           "safe default when the question's shape has not been assessed."),
    expected_agreements = list("The topic is consequential and multi-dimensional."),
    expected_controversies = list("How to weigh competing dimensions against each other."),
    required_evidence = unique(unlist(lapply(pick, function(r) r$evidence))),
    recommended_num_agents = length(experts), rationale = "Heuristic fallback (LLM planner unavailable).",
    panel = "free",
    source = "heuristic"
  )
}

# Main entry. Tries the LLM planner; falls back to the heuristic on any
# failure. reasoning_effort is deliberately NULL: this is a structured-JSON
# call and reasoning tokens would starve the JSON output budget.
run_planner <- function(topic, cfg, provider_id, api_key, n_agents_hint = NULL, use_cache = TRUE,
                        problem_details = NULL, fallbacks = list(), panel = "free",
                        settings = list(), model = NULL) {
  if (is.null(topic) || nchar(trimws(topic)) == 0) {
    return(list(ok = FALSE, error = "Empty topic.", plan = NULL))
  }
  five <- identical(panel, "five_role")
  msgs <- if (five) build_planner_messages_five_role(topic, cfg, problem_details = problem_details)
          else build_planner_messages(topic, cfg, n_agents_hint, problem_details = problem_details,
                                      settings = settings)
  fallback_plan <- function() {
    pl <- if (five) planner_heuristic_five_role(topic, cfg)
          else planner_heuristic(topic, cfg, n_agents_hint)
    .apply_chosen(pl, settings, five)
  }
  # 4000 tokens + a self-correcting retry (via llm_json): the plan JSON is large
  # and TRUNCATION is the most common cause of an unparseable reply. `fallbacks`
  # lets a failed/timed-out meta provider hand off to a working one.
  # required: a reply without "experts" is not a plan (a fragment parsed from a
  # broken reply once gave an empty plan with no warning).
  r <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS, temperature = 0.4,
                use_cache = use_cache, fallbacks = fallbacks, model = model, required = "experts")
  meta <- list(usage = r$usage, model = r$model, cached = r$cached, provider = r$provider,
               failovers = r$failovers)   # why any earlier provider was passed over
  if (!isTRUE(r$ok)) {
    return(c(list(ok = TRUE, error = paste("LLM planner failed, used heuristic:", r$error),
                  plan = fallback_plan()), meta))
  }
  if (is.null(r$parsed)) {
    return(c(list(ok = TRUE,
                  error = paste0("Planner returned non-JSON after a retry; used heuristic. Model output began: ",
                                 json_snippet(r$text)),
                  plan = fallback_plan()), meta))
  }
  plan <- if (five) .normalize_plan_five_role(parsed = r$parsed, cfg, settings = settings)
          else .normalize_plan(parsed = r$parsed, cfg, settings = settings)
  c(list(ok = TRUE, error = NULL, plan = plan), meta)
}
