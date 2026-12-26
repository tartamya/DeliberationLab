# =============================================================================
# tme_registry.R -- what each model can do, and the reasoning setting to send
# (Token Management Engine, step 1; docs/TME_Phase2_Specification.md sections
# 5 and 11)
# -----------------------------------------------------------------------------
# config/model_capabilities.json records, per model, its context window, output
# cap, reasoning control and levels, its documented default, and how its output
# cap treats reasoning -- from each provider's documentation and model list.
# llm_chat() asks here for the record of the model it is about to call, and for
# the reasoning fields to put in the request.
#
# The reasoning rule (step 1):
#   * a debate turn sends the sidebar's level -- mapped to the nearest level the
#     model accepts (a tie goes up, so a turn never thinks less than asked);
#   * any other call ("structured", "moderation", "synthesis", "adjudication")
#     sends the level config/tme.json gives its purpose, ONLY to a model that
#     reasons by default, mapped down to an accepted level and never above the
#     model's own default: it can only reduce what the model would spend;
#   * a model that does not reason by default is sent nothing on those calls
#     (on DeepSeek an effort value would switch thinking ON).
# =============================================================================

TME_LEVELS <- c("none", "minimal", "low", "medium", "high", "xhigh", "max")
TME_CONTROLS <- c("none", "effort", "effort+toggle", "effort+adaptive", "budget", "level")
TME_PURPOSES <- c("turn", "structured", "moderation", "synthesis", "adjudication", "compression")

.tme_str <- function(x) { v <- as.character(unlist(x %||% ""))[1]; if (is.na(v)) "" else v }
# b overrides a, one level deep into named lists. Each field of a nested list is
# replaced whole -- a model's own reasoning levels replace its provider's list
# (utils::modifyList would keep the provider's: it merges unnamed lists by name).
.tme_merge <- function(a, b) {
  for (k in names(b)) {
    if (is.list(a[[k]]) && is.list(b[[k]]) && !is.null(names(b[[k]]))) { for (j in names(b[[k]])) a[[k]][j] <- list(b[[k]][[j]]) }
    else a[k] <- list(b[[k]])
  }
  a
}

#' The capability record for a provider's model: the model's record over its
#' provider's, over what config/providers.json says. `verified` is FALSE when
#' the model has no record of its own.
tme_capability <- function(cfg, provider_id, model = NULL) {
  prov <- provider_by_id(cfg, provider_id %||% "")
  if (is.null(prov)) return(NULL)
  model <- model %||% prov$default_model
  mc <- cfg$model_capabilities %||% list()
  base <- list(provider = provider_id, model = model,
               context_window = suppressWarnings(as.numeric(prov$context_window %||% NA)),
               max_output = suppressWarnings(as.numeric(prov$max_tokens %||% NA)),
               reasoning = list(control = if (length(unlist(prov$reasoning_effort_levels))) "effort" else "none",
                                levels = as.character(unlist(prov$reasoning_effort_levels %||% list())), default = NA_character_,
                                can_disable = NA),
               thinks_by_default = model %in% as.character(unlist(prov$thinking_models %||% list())),
               output_includes_reasoning = NA, reports_reasoning_tokens = NA, continuation = "message",
               status = "unverified", verified_on = NA_character_, source = NA_character_)
  pr <- mc$providers[[provider_id]]
  if (!is.null(pr)) base <- .tme_merge(base, pr)
  rec <- Filter(function(r) identical(r$provider, provider_id) && identical(r$model, model), mc$models %||% list())
  verified <- length(rec) > 0
  if (verified) base <- .tme_merge(base, rec[[1]])
  if (verified && identical(base$status, "unverified") && is.null(rec[[1]]$status)) base$status <- "current"
  if (!verified) base$status <- "unverified"
  for (k in c("context_window", "max_output")) base[[k]] <- suppressWarnings(as.numeric(base[[k]] %||% NA))
  base$reasoning$levels <- as.character(unlist(base$reasoning$levels %||% list()))
  base$verified <- verified
  base
}

#' Problems in the capability file (for Run Integrity and the tests).
tme_registry_problems <- function(cfg) {
  mc <- cfg$model_capabilities; out <- character(0)
  if (is.null(mc) || !length(mc$models)) return("No model capabilities (config/model_capabilities.json is missing or empty).")
  pids <- provider_ids(cfg)
  for (p in names(mc$providers %||% list())) if (!(p %in% pids)) out <- c(out, sprintf("Unknown provider '%s' in the capability file.", p))
  seen <- character(0)
  for (r in mc$models) {
    key <- paste(r$provider, r$model)
    if (key %in% seen) out <- c(out, sprintf("Duplicate record: %s.", key)); seen <- c(seen, key)
    if (!(.tme_str(r$provider) %in% pids)) out <- c(out, sprintf("%s: unknown provider.", key))
    cap <- tme_capability(cfg, r$provider, r$model); if (is.null(cap)) next
    if (!(.tme_str(cap$reasoning$control) %in% TME_CONTROLS)) out <- c(out, sprintf("%s: unknown reasoning control '%s'.", key, .tme_str(cap$reasoning$control)))
    bad <- setdiff(cap$reasoning$levels, TME_LEVELS)
    if (length(bad)) out <- c(out, sprintf("%s: unknown level(s) %s.", key, paste(bad, collapse = ", ")))
    d <- .tme_str(cap$reasoning$default)
    if (nzchar(d) && length(cap$reasoning$levels) && !(d %in% cap$reasoning$levels)) out <- c(out, sprintf("%s: default '%s' is not one of its levels.", key, d))
    if (!is.na(cap$max_output) && !is.na(cap$context_window) && cap$max_output > cap$context_window)
      out <- c(out, sprintf("%s: output cap above the context window.", key))
  }
  out
}

#' Models the app offers that have no capability record (shown as unverified).
tme_unverified_models <- function(cfg) {
  out <- character(0)
  for (p in cfg$providers) for (m in unique(c(p$default_model, unlist(p$models)))) {
    cap <- tme_capability(cfg, p$id, m); if (!isTRUE(cap$verified)) out <- c(out, paste0(p$id, ": ", m))
  }
  out
}

#' The nearest of `allowed` to `level` on the TME_LEVELS scale. `tie` decides
#' between two equally near levels: "up" (debate turns) or "down" (savings).
tme_nearest_level <- function(level, allowed, tie = c("up", "down")) {
  tie <- match.arg(tie)
  allowed <- intersect(TME_LEVELS, allowed)
  if (!length(allowed) || !(level %in% TME_LEVELS)) return(NA_character_)
  if (level %in% allowed) return(level)
  d <- abs(match(allowed, TME_LEVELS) - match(level, TME_LEVELS))
  best <- allowed[d == min(d)]
  if (tie == "up") best[length(best)] else best[1]
}

#' The level the call's purpose asks for in the current mode ("" for a turn,
#' which takes the caller's level).
tme_purpose_level <- function(cfg, purpose) {
  t <- cfg$tme %||% list()
  mode <- .tme_str(t$mode); if (!nzchar(mode)) mode <- "standard"
  .tme_str(t$effort_tables[[mode]][[purpose %||% "structured"]])
}

#' The reasoning level to send for this call, or NA for none.
#' `requested`: the caller's level (a debate turn's sidebar value).
tme_effort <- function(cfg, cap, purpose = "structured", requested = NULL) {
  if (is.null(cap)) return(NA_character_)
  ctl <- .tme_str(cap$reasoning$control); lv <- cap$reasoning$levels
  if (ctl %in% c("none", "budget", "") || !length(lv)) return(NA_character_)   # budget (older Claude): not used by the app
  req <- .tme_str(requested)
  if (identical(purpose %||% "turn", "turn") || nzchar(req)) {
    if (!nzchar(req)) return(NA_character_)
    return(tme_nearest_level(req, lv, tie = "up"))
  }
  if (identical(cfg$tme$enabled, FALSE)) return(NA_character_)
  if (!isTRUE(cap$thinks_by_default)) return(NA_character_)
  want <- tme_purpose_level(cfg, purpose); if (!nzchar(want)) return(NA_character_)
  d <- .tme_str(cap$reasoning$default)
  if (nzchar(d) && d %in% TME_LEVELS && match(want, TME_LEVELS) > match(d, TME_LEVELS)) want <- d   # never above the default
  if (identical(want, "none") && !isTRUE(cap$reasoning$can_disable)) want <- "minimal"
  tme_nearest_level(want, lv, tie = "down")
}

#' The request-body fields that carry `level` for this capability (an empty
#' list when nothing is sent). OpenAI-compatible, Anthropic and Gemini shapes; the
#' Responses handler sends reasoning_effort as reasoning.effort.
tme_reasoning_fields <- function(cap, level) {
  if (is.null(cap) || is.na(level %||% NA) || !nzchar(level)) return(list())
  switch(.tme_str(cap$reasoning$control),
    "effort" = list(reasoning_effort = level),
    "effort+toggle" = if (identical(level, "none")) list(thinking = list(type = "disabled"))
                      else list(thinking = list(type = "enabled"), reasoning_effort = level),
    "effort+adaptive" = list(output_config = list(effort = level)),
    "level" = list(gemini_thinking_level = toupper(level)),     # Gemini: generationConfig.thinkingConfig.thinkingLevel
    list())
}

#' Output cap and context window for a model (NA when unknown).
tme_limits <- function(cfg, provider_id, model = NULL) {
  cap <- tme_capability(cfg, provider_id, model)
  list(max_output = cap$max_output %||% NA_real_, context_window = cap$context_window %||% NA_real_)
}
