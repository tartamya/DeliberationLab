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
    if (!is.null(e$dimension)) e$dimension <- .plan_one(e$dimension)   # the dimension-anchored panel: the dimension this expert owns
    e })
  for (k in c("recommended_mode", "recommended_moderator")) if (!is.null(plan[[k]])) plan[[k]] <- .plan_one(plan[[k]])
  for (k in c("rationale", "mode_rationale")) plan[[k]] <- .plan_text(plan[[k]])
  for (k in c("debate_questions", "expected_agreements", "expected_controversies", "required_evidence", "panel_notes"))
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

# ---- the dimension-anchored panel: one expert per dimension (the user's request, 1 Jan 2027) ----
# Analytical diversity by design: every dimension the plan names has exactly one
# owner, the experts are kept in the order of the dimensions, and no two of them
# share a reasoning style. build_planner_messages_dimensions() (R/prompt_templates.R)
# asks for this; the functions here make it true whatever the model returned.
.DIM_PANEL_MAX <- 8L
.dim_key <- function(x) trimws(gsub("[^[:alnum:]]+", " ", tolower(.cae_str(x))))
# A configured reasoning style not yet taken (the given one if it is still free).
.dim_free_style <- function(style, cfg, used) {
  style <- .cae_str(style); used <- tolower(used)
  if (nzchar(style) && !(tolower(style) %in% used)) return(style)
  styles <- cfg_names(cfg$reasoning_styles); free <- styles[!(tolower(styles) %in% used)]
  if (length(free)) free[1] else style
}
# A library expert for a dimension no one owns: a role from the dimension's recommended
# categories (config/domains.json) not yet seated, else any unseated role, else a generalist.
.dim_owner_for <- function(d, cfg, used_roles, used_styles) {
  cd <- cfg_find(cfg$dimensions, d$name); cats <- unlist(cd$recommended_categories)
  pool <- Filter(function(r) !(.cae_str(r$name) %in% used_roles) && !identical(r$category, "Epistemic"), cfg$roles %||% list())
  hit <- Filter(function(r) .cae_str(r$category) %in% cats, pool)
  r <- if (length(hit)) hit[[1]] else if (length(pool)) pool[[1]] else NULL
  list(dimension = .cae_str(d$name), role = .cae_str(r$name %||% "Generalist Facilitator"),
       expertise = paste0(.cae_str(d$name), if (nzchar(.cae_str(cd$description))) paste0(" -- ", .cae_str(cd$description)) else ""),
       reasoning = .dim_free_style(r$reasoning %||% "", cfg, used_styles), evidence = .cae_str(r$evidence),
       why = paste0("Owns the ", .cae_str(d$name), " dimension", if (nzchar(.cae_str(d$why))) paste0(": ", .cae_str(d$why)) else "."),
       auto = TRUE)
}
#' Give every dimension of a dimension-anchored plan an owner, in the order of the
#' dimensions (also used when the Problem tab adds dimensions to a plan). Other plans pass through.
plan_fill_dimension_owners <- function(plan, cfg) {
  if (!is.list(plan) || !identical(plan$panel %||% "", "dimensions")) return(plan)
  ex <- Filter(function(e) nzchar(.cae_str(e$dimension)), plan$experts %||% list())
  ex <- ex[!duplicated(vapply(ex, function(e) .dim_key(e$dimension), ""))]
  keys <- vapply(ex, function(e) .dim_key(e$dimension), "")
  for (d in plan$dimensions %||% list()) if (!(.dim_key(d$name) %in% keys)) {
    e <- .dim_owner_for(d, cfg, vapply(ex, function(e) .cae_str(e$role), ""), vapply(ex, function(e) .cae_str(e$reasoning), ""))
    ex <- c(ex, list(e)); keys <- c(keys, .dim_key(d$name))
  }
  dk <- vapply(plan$dimensions %||% list(), function(d) .dim_key(d$name), "")
  plan$experts <- ex[order(match(keys, dk), na.last = TRUE)]
  plan$experts <- Filter(function(e) .dim_key(e$dimension) %in% dk, plan$experts)   # an owner of a dimension no longer in the plan goes
  plan$recommended_num_agents <- length(plan$experts)
  plan
}
.normalize_plan_dimensions <- function(parsed, cfg, settings = list()) {
  as_chr_list <- function(x) if (is.null(x)) list() else as.list(unlist(x, use.names = FALSE))
  dims <- lapply(parsed$dimensions %||% list(), function(d)
    list(name = .plan_one(d$name, "Uncategorized"), importance = .plan_num(d$importance, 0.6), why = .plan_text(d$why)))
  dims <- dims[!duplicated(vapply(dims, function(d) .dim_key(d$name), ""))]
  notes <- character(0)
  if (length(dims) > .DIM_PANEL_MAX) {
    notes <- c(notes, sprintf("The planner proposed %d dimensions; the first %d were kept (one expert each).", length(dims), .DIM_PANEL_MAX))
    dims <- dims[seq_len(.DIM_PANEL_MAX)]
  }
  got <- parsed$experts %||% list(); taken <- logical(length(got)); experts <- list(); used_s <- character(0)
  gk <- vapply(got, function(e) .dim_key(e$dimension), "")
  for (d in dims) {
    k <- .dim_key(d$name)
    j <- which(!taken & gk == k)
    if (!length(j)) j <- which(!taken & nzchar(gk) & (vapply(gk, function(g) grepl(g, k, fixed = TRUE) || grepl(k, g, fixed = TRUE), logical(1))))
    if (!length(j)) next                                             # filled from the library below
    j <- j[1]; taken[j] <- TRUE; e <- got[[j]]
    st <- .plan_one(e$reasoning); st2 <- .dim_free_style(st, cfg, used_s); used_s <- c(used_s, st2)
    if (nzchar(st) && !identical(st, st2)) notes <- c(notes, sprintf("%s: reasoning style %s was already taken, so this expert reasons as %s.", d$name, st, st2))
    experts <- c(experts, list(list(dimension = d$name, role = .plan_one(e$role, "Generalist Facilitator"),
                                    expertise = .plan_text(e$lens %||% e$expertise), reasoning = st2,
                                    evidence = .plan_text(e$evidence), why = .plan_text(e$why))))
  }
  if (any(!taken & length(got))) notes <- c(notes, sprintf("%d expert(s) named a dimension not in the plan and were left out.", sum(!taken)))
  plan <- list(
    dimensions = dims, experts = experts,
    debate_questions = as_chr_list(parsed$debate_questions),
    recommended_mode = .plan_one(parsed$recommended_mode, "Round Table"),
    recommended_moderator = .plan_one(parsed$recommended_moderator, "Neutral"),
    mode_rationale = .plan_text(parsed$mode_rationale),
    expected_agreements = as_chr_list(parsed$expected_agreements),
    expected_controversies = as_chr_list(parsed$expected_controversies),
    required_evidence = as_chr_list(parsed$required_evidence),
    rationale = .plan_text(parsed$rationale), panel = "dimensions", source = "llm")
  n_before <- length(plan$experts); plan <- plan_fill_dimension_owners(plan, cfg)
  if (length(plan$experts) > n_before) notes <- c(notes, sprintf("%d dimension(s) had no expert in the reply and were given one from the role library.", length(plan$experts) - n_before))
  plan$panel_notes <- as.list(notes)
  .apply_chosen(plan, settings, five = FALSE) |> plan_tidy()
}
# LLM-free fallback: the keyword heuristic's dimensions, one library expert each.
planner_heuristic_dimensions <- function(topic, cfg, n = NULL) {
  n <- suppressWarnings(as.integer(n %||% 5L)); if (length(n) != 1 || is.na(n)) n <- 5L
  n <- max(2L, min(.DIM_PANEL_MAX, n))
  base <- planner_heuristic(topic, cfg, n_agents_hint = NULL)
  base$dimensions <- utils::head(base$dimensions, n)
  base$debate_questions <- utils::head(base$debate_questions, length(base$dimensions))
  base$experts <- list(); base$panel <- "dimensions"
  base <- plan_fill_dimension_owners(base, cfg)
  base$rationale <- "Heuristic fallback (LLM planner unavailable): one library expert per dimension, each with a different reasoning style."
  base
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
  five <- identical(panel, "five_role"); dimp <- identical(panel, "dimensions")
  msgs <- if (five) build_planner_messages_five_role(topic, cfg, problem_details = problem_details)
          else if (dimp) build_planner_messages_dimensions(topic, cfg, n_agents_hint, problem_details = problem_details, settings = settings)
          else build_planner_messages(topic, cfg, n_agents_hint, problem_details = problem_details,
                                      settings = settings)
  fallback_plan <- function() {
    pl <- if (five) planner_heuristic_five_role(topic, cfg)
          else if (dimp) planner_heuristic_dimensions(topic, cfg, n_agents_hint)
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
          else if (dimp) .normalize_plan_dimensions(parsed = r$parsed, cfg, settings = settings)
          else .normalize_plan(parsed = r$parsed, cfg, settings = settings)
  c(list(ok = TRUE, error = NULL, plan = plan), meta)
}
