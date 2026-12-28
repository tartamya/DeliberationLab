# =============================================================================
# llm_api.R -- provider abstraction layer
# -----------------------------------------------------------------------------
# One contract for every provider. The rest of the app calls llm_chat() and
# never knows which provider answered.
#
#   llm_chat(cfg, provider_id, messages, api_key, ...) -> list(
#       ok = TRUE/FALSE, text = "...", error = NULL/"...", raw = <parsed>,
#       usage = list(prompt_tokens=, completion_tokens=), cached = TRUE/FALSE)
#
# `messages` is always in OpenAI chat format: list(list(role=,content=), ...)
# with roles system/user/assistant. Each api_type handler converts to its own
# wire format. Three handlers cover everything:
#   - openai_chat : OpenAI, Grok, Sarvam, Ollama/LM Studio, any OpenAI-compat
#   - anthropic   : Claude
#   - gemini      : Google Gemini
# Adding an OpenAI-compatible provider is a config-only change. A genuinely
# new API shape means a new handler + a new api_type, registered in
# API_HANDLERS at the bottom.
# =============================================================================

# ---- Defensive HTTP POST ----------------------------------------------------
# Centralizes timeouts, retry-on-transient-error, and turning any failure into
# the common ok/error contract. Ported and generalized from the CIRL app.
# 429 = rate-limited, 529 = provider overloaded (Anthropic's "try again shortly");
# both are pacing signals answered with a longer, exponential backoff below. The
# 5xx codes are transient server faults retried with a gentler linear backoff.
RETRYABLE_STATUS_CODES <- c(429L, 500L, 502L, 503L, 504L, 529L)

safe_api_post <- function(url, headers, body, timeout_sec = 90, max_retries = 3) {
  attempt <- 0
  repeat {
    attempt <- attempt + 1
    .LLM_NET$attempts <- attempt          # HTTP attempts of the current request (call timings)
    result <- tryCatch({
      req <- httr2::request(url)
      for (h in names(headers)) req <- httr2::req_headers(req, !!h := headers[[h]])
      req <- httr2::req_body_json(req, body)
      req <- httr2::req_timeout(req, timeout_sec)
      req <- httr2::req_error(req, is_error = function(resp) FALSE) # we handle errors
      resp <- httr2::req_perform(req)
      status <- httr2::resp_status(resp)
      parsed <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE),
                         error = function(e) NULL)

      # NOTE: branches YIELD a value (no return()) -- a return() inside this
      # tryCatch would exit safe_api_post() and kill the retry loop. A 429 with
      # code "insufficient_quota" is billing, not pacing, so it is NOT retried.
      err_code <- tryCatch(parsed$error$code, error = function(e) NULL)
      quota_exhausted <- identical(err_code, "insufficient_quota")
      # Any provider's "out of credits" reply (R/provider_credits.R) -- e.g. OpenAI's
      # "You have no credits remaining", a 429 with another code: retrying cannot help.
      if (!quota_exhausted && status == 429L && exists("provider_failure_kind", mode = "function")) {
        m429 <- tryCatch(as.character(if (is.list(parsed$error)) parsed$error$message %||% "" else parsed$error %||% parsed$message %||% "")[1],
                         error = function(e) "")
        quota_exhausted <- identical(provider_failure_kind(paste0("API error (429): ", m429)), "credits")
      }
      if (status %in% RETRYABLE_STATUS_CODES && attempt <= max_retries && !quota_exhausted) {
        # Rate-limit / overloaded (429, 529): exponential backoff (2, 4, 8, ...s,
        # capped at 30) + up to 1s jitter so retries don't all fire in lockstep.
        # Other transient 5xx: gentler linear backoff.
        wait_s <- if (status %in% c(429L, 529L)) min(2^attempt, 30) + stats::runif(1, 0, 1) else 1.5 * attempt
        Sys.sleep(wait_s)
        list(retry = TRUE, last_status = status)
      } else if (status >= 400) {
        msg <- if (!is.null(parsed) && !is.null(parsed$error)) {
          if (is.list(parsed$error)) parsed$error$message %||% as.character(parsed$error) else parsed$error
        } else if (!is.null(parsed) && !is.null(parsed$message)) {
          parsed$message
        } else paste("HTTP", status)
        retry_note <- if (status %in% RETRYABLE_STATUS_CODES && attempt > 1) paste0(" (gave up after ", attempt, " attempts)") else ""
        # A local server (Ollama, GPT4All) answers 404 for a model that is not
        # installed; say what to do instead of leaving the bare error.
        if (status == 404 && grepl("not found", msg, ignore.case = TRUE) &&
            grepl("^https?://(localhost|127[.]0[.]0[.]1)", url))
          msg <- paste0(msg, " -- this model is not installed on the local server. Pick an installed model ",
                        "(the Model list shows what the server has), or install it, e.g. `ollama pull <model>`.")
        list(ok = FALSE, error = paste0("API error (", status, "): ", msg, retry_note), raw = parsed)
      } else if (is.null(parsed)) {
        list(ok = FALSE, error = "Invalid/unparseable JSON response from provider.", raw = NULL)
      } else {
        list(ok = TRUE, raw = parsed)
      }
    }, error = function(e) {
      list(ok = FALSE, error = paste("Network/timeout error:", conditionMessage(e)), raw = NULL)
    })
    if (!is.null(result$retry) && isTRUE(result$retry)) next
    return(result)
  }
}

# ---- Response cache ---------------------------------------------------------
# In-memory cache keyed by a hash of the full request. Cuts cost/latency when
# the same prompt is issued twice (e.g. re-running a planner on the same
# topic, or the Prompt Preview tab). Cleared when the R session ends.
.LLM_CACHE <- new.env(parent = emptyenv())
# Insertion order for eviction, kept in a mutable side-env (envs pass by
# reference, so helpers can update it). Capped so a long-lived app session
# can't grow the cache without bound; oldest entries are evicted first.
.LLM_CACHE_META <- new.env(parent = emptyenv())
.LLM_CACHE_META$keys <- character(0)
.LLM_CACHE_MAX <- 400L

.cache_key <- function(provider_id, model, messages, max_tokens, temperature, reasoning_effort) {
  digest::digest(list(provider_id, model, messages, max_tokens, temperature, reasoning_effort),
                 algo = "sha1")
}
.cache_put <- function(key, value) {
  if (!exists(key, envir = .LLM_CACHE, inherits = FALSE))
    .LLM_CACHE_META$keys <- c(.LLM_CACHE_META$keys, key)
  assign(key, value, envir = .LLM_CACHE)
  while (length(.LLM_CACHE_META$keys) > .LLM_CACHE_MAX) {
    oldest <- .LLM_CACHE_META$keys[1]
    .LLM_CACHE_META$keys <- .LLM_CACHE_META$keys[-1]
    if (exists(oldest, envir = .LLM_CACHE, inherits = FALSE)) rm(list = oldest, envir = .LLM_CACHE)
  }
}
# What the cache keeps of a reply: everything but `raw`, the provider's whole
# parsed JSON. It was read only while the reply was parsed, and it held a
# second copy of the text plus a reasoning model's thinking: about four times
# the rest of the entry (memory review, 2026-12-28).
.cache_slim <- function(res) { res$raw <- NULL; res }
llm_cache_clear <- function() {
  rm(list = ls(.LLM_CACHE), envir = .LLM_CACHE)
  .LLM_CACHE_META$keys <- character(0)
}
llm_cache_size  <- function() length(ls(.LLM_CACHE))

# ---- Free local (Ollama) RAM ------------------------------------------------
# The `local` provider's models run in a SEPARATE Ollama process that R cannot
# garbage-collect; each loaded model can hold several GB. When a debate uses no
# local model, we can ask Ollama to unload its models to free that RAM.
#
# ollama_base_url(): derive the server root from the local provider endpoint
# (strip the OpenAI-compat "/v1/..." path) -- config-driven, nothing hardcoded.
ollama_base_url <- function(cfg) {
  prov <- provider_by_id(cfg, "local")
  ep <- prov$endpoint %||% ""
  if (!nzchar(ep)) return(NULL)
  sub("/v1/.*$", "", ep)   # e.g. http://localhost:11434/v1/chat/completions -> http://localhost:11434
}

# ollama_unload_all(): query the loaded models (/api/ps) and unload each by
# issuing a keep_alive=0 request (/api/generate). Best-effort: every call is
# wrapped so a missing/offline Ollama (connection refused) fails fast and
# silently. Returns the names it asked to unload (character(0) if none/failed).
ollama_unload_all <- function(base_url, timeout_sec = 5) {
  if (is.null(base_url) || !nzchar(base_url)) return(character(0))
  loaded <- tryCatch({
    req <- httr2::request(paste0(base_url, "/api/ps"))
    req <- httr2::req_timeout(req, timeout_sec)
    req <- httr2::req_error(req, is_error = function(r) FALSE)
    parsed <- httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
    vapply(parsed$models %||% list(),
           function(m) as.character(m$name %||% m$model %||% ""), character(1))
  }, error = function(e) character(0))
  loaded <- loaded[nzchar(loaded)]
  for (m in loaded) {
    tryCatch({
      req <- httr2::request(paste0(base_url, "/api/generate"))
      req <- httr2::req_body_json(req, list(model = m, keep_alive = 0))
      req <- httr2::req_timeout(req, timeout_sec)
      req <- httr2::req_error(req, is_error = function(r) FALSE)
      httr2::req_perform(req)
    }, error = function(e) NULL)
  }
  loaded
}

# ---- Output budget for the structured meta calls ----------------------------
# Planner, moderator, consensus and role generation all ask for structured JSON.
# These used to carry separate literals of 3000-4000, which was fine when the
# providers' default models were not reasoners. They now are: on 2026-11-27
# mistral-large-latest spent reasoning_tokens=3999 of a 4000 budget on the
# moderator task and returned EMPTY, so every round fell back to the base-R
# heuristic and the knowledge graph came out nearly empty. The same model
# completed the task at 6000. One constant, so the four call sites cannot drift
# apart again, and effective_output_tokens() still clamps it per provider.
META_MAX_TOKENS <- 6000L

# ---- Rough token counter ----------------------------------------------------
# Provider-agnostic heuristic (~4 chars/token). Good enough for budgeting and
# the UI; not a substitute for a real tokenizer.
llm_count_tokens <- function(text) {
  if (is.null(text) || length(text) == 0) return(0L)
  txt <- paste(text, collapse = " ")
  # Tokens per character by script (R/tme_estimate.R's priors): Devanagari takes
  # about 2.4 times the tokens of English per character; counting every script
  # as characters / 4 under-counted Marathi and Hindi prompts, weakening the
  # context-window check and the output clamp (found 2026-12-27).
  r <- if (exists("tme_script", mode = "function") && exists("TME_ESTIMATE_DEFAULTS"))
    tryCatch(TME_ESTIMATE_DEFAULTS$tokens_per_char[[tme_script(txt)]], error = function(e) NULL) else NULL
  as.integer(ceiling(nchar(txt) * (r %||% 0.25)))
}

# ---- Handler: OpenAI-compatible chat ---------------------------------------
# Covers OpenAI, Grok (xAI), Sarvam, and any OpenAI-compatible endpoint
# (Ollama, LM Studio, vLLM). Differences are all data in the provider spec:
# endpoint, whether the key is needed, which reasoning_effort levels are legal,
# and which max-tokens field name to use.
# Attach xAI-style Live Search parameters to a chat-completions request body
# when the provider config enables it (config/providers.json `live_search`).
# Pure and network-free so it's independently testable. mode="auto" lets the
# model decide per-turn whether search helps; "on" would force it every call.
.with_live_search <- function(body, prov) {
  if (isTRUE(prov$live_search$enabled %||% FALSE)) {
    body$search_parameters <- list(mode = prov$live_search$mode %||% "auto", return_citations = TRUE)
  }
  body
}

# Token usage as every provider reports it, normalised for the ledger
# (R/usage_ledger.R): prompt and completion totals as billed, plus the cached part
# of the prompt (billed at a lower rate where the provider publishes one) and the
# reasoning part of the completion. NULL when the reply carries no usage at all.
.usage_from <- function(raw, api) {
  u <- tryCatch(switch(api,
    openai_chat = { x <- raw$usage; if (is.null(x)) NULL else {
      n <- function(v) { v <- suppressWarnings(as.numeric(v %||% NA))[1]; if (is.na(v)) 0 else v }
      ct <- x$completion_tokens; rt <- x$completion_tokens_details$reasoning_tokens
      # OpenAI and DeepSeek count reasoning INSIDE completion_tokens; xAI (Grok)
      # reports it outside (total = prompt + completion + reasoning) and bills it
      # at the output rate (checked against xAI's own charge, 2026-12-23). Either
      # way completion_tokens here = every billed output token.
      if (n(rt) > 0 && !is.null(x$total_tokens) && n(x$total_tokens) >= n(x$prompt_tokens) + n(ct) + n(rt) - 1)
        ct <- n(ct) + n(rt)
      out <- list(
        prompt_tokens = x$prompt_tokens, completion_tokens = ct,
        # OpenAI-style prompt_tokens_details; DeepSeek reports its cache hits separately
        cached_prompt_tokens = x$prompt_tokens_details$cached_tokens %||% x$prompt_cache_hit_tokens,
        reasoning_tokens = rt)
      # the provider's own charge for the request, only when it reports one (xAI:
      # cost_in_usd_ticks, 1 USD = 1e10 ticks, after cache discounts)
      if (!is.null(x$cost_in_usd_ticks)) out$provider_cost_usd <- n(x$cost_in_usd_ticks) / 1e10
      out } },
    anthropic = { x <- raw$usage; if (is.null(x)) NULL else {
      cr <- x$cache_read_input_tokens %||% 0; cw <- x$cache_creation_input_tokens %||% 0
      # input_tokens excludes the cache reads and writes, which are billed too
      # thinking tokens are reported inside output_tokens (docs, 2026-12-26)
      # cache writes are billed above the input rate (1.25x): reported apart so they are priced so
      list(prompt_tokens = (x$input_tokens %||% 0) + cr + cw, completion_tokens = x$output_tokens,
           cached_prompt_tokens = if (cr > 0) cr else NULL, cache_write_tokens = if (cw > 0) cw else NULL,
           reasoning_tokens = x$output_tokens_details$thinking_tokens) } },
    # Responses format (OpenAI Responses, Perplexity Agent API): output_tokens
    # includes the reasoning tokens (billed as output; the docs' example sums
    # so); Perplexity also reports its own cost (usage.cost.total_cost).
    responses = { x <- raw$usage; if (is.null(x)) NULL else {
      out <- list(prompt_tokens = x$input_tokens, completion_tokens = x$output_tokens,
                  cached_prompt_tokens = x$input_tokens_details$cached_tokens %||% x$input_tokens_details$cache_read_input_tokens,
                  reasoning_tokens = x$output_tokens_details$reasoning_tokens)
      tc <- suppressWarnings(as.numeric(x$cost$total_cost %||% NA))[1]
      if (!is.na(tc)) out$provider_cost_usd <- tc
      out } },
    gemini = { x <- raw$usageMetadata; if (is.null(x)) NULL else {
      th <- x$thoughtsTokenCount %||% 0
      # Gemini bills its thinking tokens as output but leaves them out of candidatesTokenCount
      list(prompt_tokens = x$promptTokenCount, completion_tokens = (x$candidatesTokenCount %||% 0) + th,
           cached_prompt_tokens = x$cachedContentTokenCount, reasoning_tokens = if (th > 0) th else NULL) } },
    NULL), error = function(e) NULL)
  if (is.null(u)) return(NULL)
  lapply(u, function(v) if (is.null(v)) NA_real_ else suppressWarnings(as.numeric(v)[1]))
}

# Tag a reply with its ledger row's sequence number, on the reply and on its
# usage, so the app's log_usage() claims exactly that row (and any retries
# before it), never a later call's.
# HTTP attempts of the request in flight: safe_api_post() counts, llm_chat() reads.
.LLM_NET <- new.env()
.LLM_NET$attempts <- 0L

.ledger_tag <- function(res, seq) {
  if (!is.numeric(seq) || !length(seq)) return(res)
  res$ledger_seq <- seq
  if (!is.null(res$usage)) attr(res$usage, "ledger_seq") <- seq
  res
}

.handler_openai_chat <- function(prov, messages, api_key, model, max_tokens, temperature, reasoning_effort) {
  if (isTRUE(prov$needs_key) && (is.null(api_key) || nchar(trimws(api_key)) == 0)) {
    return(list(ok = FALSE, text = NULL, error = paste0("Missing API key for ", prov$label, "."), not_sent = TRUE))
  }
  # OpenAI's newer models require max_completion_tokens; most compatible
  # servers still use max_tokens. Choose by endpoint, fall back on error.
  # A provider may name its field in providers.json (`max_tokens_field`): xAI marks
  # max_tokens deprecated in favour of max_completion_tokens (docs, 2026-12-26).
  use_completion_field <- grepl("openai.com", prov$endpoint, fixed = TRUE) || identical(prov$max_tokens_field, "max_completion_tokens")
  body <- list(model = model, messages = messages, temperature = temperature)
  if (use_completion_field) body$max_completion_tokens <- max_tokens else body$max_tokens <- max_tokens
  # Greedy sampling (temperature 0) is rejected by Mistral with
  #   400 "top_p must be 1 when using greedy sampling"
  # unless top_p is stated explicitly. top_p = 1 IS the universal default, so
  # saying it out loud changes nothing for the others -- verified 2026-11-20
  # against openai, grok, sarvam, celeris, mistral, deepseek and perplexity.
  if (is.numeric(temperature) && length(temperature) == 1 &&
      !is.na(temperature) && temperature == 0) body$top_p <- 1
  body <- .with_live_search(body, prov)

  # The Token Management Engine's registry (R/tme_registry.R) decides the
  # reasoning fields per MODEL when llm_chat() found a capability record:
  # reasoning_effort, DeepSeek's thinking switch, or nothing. Without one, the
  # provider-level rule below applies as before.
  if (!is.null(prov$tme_cap)) { for (k in names(prov$tme_fields)) body[[k]] <- prov$tme_fields[[k]]; reasoning_effort <- NULL }
  legal_levels <- unlist(prov$reasoning_effort_levels %||% list())
  # A provider whose scale differs from the app's (minimal/low/medium/high) maps
  # them in providers.json `reasoning_effort_map` -- GLM accepts only low/high/max
  # and, sent nothing, defaults to max, its slowest and costliest setting.
  if (!is.null(reasoning_effort) && length(reasoning_effort) == 1 && !is.na(reasoning_effort)) {
    mapped <- prov$reasoning_effort_map[[reasoning_effort]]
    if (!is.null(mapped)) reasoning_effort <- as.character(mapped)
  }
  if (!is.null(reasoning_effort) && nchar(trimws(reasoning_effort)) > 0 &&
      reasoning_effort %in% legal_levels) {
    body$reasoning_effort <- reasoning_effort
  }

  headers <- list(`Content-Type` = "application/json")
  if (!is.null(api_key) && nchar(trimws(api_key)) > 0) {
    headers$Authorization <- paste("Bearer", api_key)
  }
  # Local providers (CPU inference) need a much longer timeout than cloud APIs;
  # honour a per-provider `timeout_sec` (default 90s).
  tmo <- suppressWarnings(as.numeric(prov$timeout_sec %||% 90)); if (is.na(tmo)) tmo <- 90
  post <- function(b) safe_api_post(prov$endpoint, headers, b, timeout_sec = tmo)
  res <- post(body)
  dropped <- character(0)   # what the fallbacks below had to remove

  # Error-driven parameter fallbacks (learned the hard way in the CIRL app).
  if (!isTRUE(res$ok) && grepl("max_tokens", res$error %||% "", fixed = TRUE)) {
    body$max_completion_tokens <- NULL; body$max_tokens <- max_tokens; res <- post(body)
    if (isTRUE(res$ok)) dropped <- c(dropped, "max_completion_tokens->max_tokens")
  }
  if (!isTRUE(res$ok) && grepl("temperature", res$error %||% "", fixed = TRUE)) {
    body$temperature <- NULL; body$top_p <- NULL; res <- post(body)  # reasoning models accept only default temp
    if (isTRUE(res$ok)) dropped <- c(dropped, paste0("temperature(", temperature, ") ignored by this model"))
  }
  if (!isTRUE(res$ok) && grepl("reasoning_effort", res$error %||% "", fixed = TRUE) && !is.null(body$reasoning_effort)) {
    sent <- body$reasoning_effort; body$reasoning_effort <- NULL; res <- post(body)
    if (isTRUE(res$ok)) dropped <- c(dropped, paste0("reasoning_effort(", sent, ")"))
  }
  if (!isTRUE(res$ok) && grepl("thinking", res$error %||% "", fixed = TRUE) && !is.null(body$thinking)) {
    body$thinking <- NULL; res <- post(body)
    if (isTRUE(res$ok)) dropped <- c(dropped, "thinking")
  }
  # Live Search is ADDITIVE: if the request failed for ANY reason while it was
  # attached, drop it and retry once. Matching the error text was too narrow --
  # the API may reject the field with a message that never names it (generic
  # 400, "unknown field", a validation error on a model that lacks the
  # capability), and a feature we bolt on must never break a turn that would
  # otherwise have worked.
  if (!isTRUE(res$ok) && !is.null(body$search_parameters)) {
    body$search_parameters <- NULL; res <- post(body)
    if (isTRUE(res$ok)) dropped <- c(dropped, "live_search")
  }
  if (!isTRUE(res$ok)) {
    err <- res$error %||% "unknown error"
    # A timeout from a model that reasons at length is not a network fault: say
    # what to do (2026-12-14: grok-4.7 gave no reply to a Topic Finder
    # extraction within Grok's 300 s limit; grok-4.5 took 56 s).
    if (grepl("Timeout was reached|timed out", err, ignore.case = TRUE) &&
        model %in% unlist(prov$thinking_models %||% list(), use.names = FALSE))
      err <- paste0(err, " -- ", model, " reasons at length before answering and did not finish within ", tmo,
                    " s. Choose a model that does not think (marked in the model lists), or a shorter task.")
    return(list(ok = FALSE, text = NULL, error = err))
  }

  msg <- tryCatch(res$raw$choices[[1]]$message, error = function(e) NULL)
  finish_reason <- tryCatch(res$raw$choices[[1]]$finish_reason, error = function(e) NULL)
  txt <- NULL
  if (!is.null(msg)) {
    if (is.character(msg$content) && length(msg$content) == 1) {
      txt <- msg$content
    } else if (is.list(msg$content) && length(msg$content) > 0) {
      parts <- vapply(msg$content, function(p) {
        if (is.list(p) && !is.null(p$text)) p$text else if (is.character(p)) p else ""
      }, character(1))
      txt <- paste(parts, collapse = "")
    } else if (!is.null(msg$refusal) && nchar(trimws(msg$refusal)) > 0) {
      # a refusal is a completed, billed request: keep its usage for the ledger
      return(list(ok = FALSE, text = NULL, error = paste("Model refused:", msg$refusal), usage = .usage_from(res$raw, "openai_chat"),
                  finish_raw = "refusal"))
    }
  }
  # Thinking/reasoning models can spend the whole budget on hidden reasoning
  # and return empty content with finish_reason == "length". Surface that
  # clearly instead of a silently empty turn.
  if (is.null(txt) || nchar(trimws(txt)) == 0) {
    reasoning_tok <- tryCatch(res$raw$usage$completion_tokens_details$reasoning_tokens,
                              error = function(e) NULL)
    hint <- if (identical(finish_reason, "length")) {
      paste0(" (finish_reason=length",
             if (!is.null(reasoning_tok)) paste0(", reasoning_tokens=", reasoning_tok) else "",
             " -- this model reasons before answering and spent its whole reply budget ",
             "thinking. Choose a model that does not think (marked in the model lists); ",
             "for debate turns, raising Max Tokens in the sidebar can also help.)")
    } else paste0(" (finish_reason=", finish_reason %||% "unknown", ")")
    # The reasoning it spent IS billed: keep the usage for the ledger.
    return(list(ok = FALSE, text = NULL, error = paste0(prov$label, " returned empty content", hint),
                usage = .usage_from(res$raw, "openai_chat"), cut_off = identical(finish_reason, "length"),
                finish_raw = finish_reason %||% NA_character_))
  }
  # Web-connected providers (Perplexity always; Grok when live_search fires)
  # return citations; append them to the turn as a "Sources:" list so they
  # flow into the transcript, exports and the moderator's view. No-op for
  # providers/turns that return no citations.
  cites <- .format_citations(res$raw)
  if (nzchar(cites)) txt <- paste0(txt, cites)
  usage <- .usage_from(res$raw, "openai_chat")
  list(ok = TRUE, text = txt, error = NULL, raw = res$raw, usage = usage,
       dropped = if (length(dropped)) dropped else NULL, cut_off = identical(finish_reason, "length"),
       finish_raw = finish_reason %||% NA_character_)
}

# Format a web-search provider's citations into a plain "Sources:" block, or ""
# if there are none. Handles both Perplexity shapes: a top-level `citations`
# array of URL strings, and/or a `search_results` array of {title, url}.
.format_citations <- function(raw) {
  cites <- tryCatch(raw$citations, error = function(e) NULL)
  sr    <- tryCatch(raw$search_results, error = function(e) NULL)
  urls <- character(0); titles <- character(0)
  if (is.list(sr) && length(sr) > 0) {
    urls   <- vapply(sr, function(s) as.character((s$url %||% "")[1]), character(1))
    titles <- vapply(sr, function(s) as.character((s$title %||% "")[1]), character(1))
  } else if (is.list(cites) && length(cites) > 0) {
    urls <- vapply(cites, function(c) if (is.character(c)) c[1] else as.character((c$url %||% "")[1]), character(1))
    titles <- rep("", length(urls))
  }
  keep <- nzchar(urls); urls <- urls[keep]; titles <- titles[keep]
  if (length(urls) == 0) return("")
  lines <- vapply(seq_along(urls), function(i) {
    ttl <- if (length(titles) >= i && nzchar(titles[i])) paste0(titles[i], " -- ") else ""
    paste0("[", i, "] ", ttl, urls[i])
  }, character(1))
  paste0("\n\nSources:\n", paste(lines, collapse = "\n"))
}

# ---- Handler: Anthropic (Claude) -------------------------------------------
# Claude's Messages API: system is a top-level string (not a message), only
# user/assistant roles are allowed in `messages`, and max_tokens is required.
.handler_anthropic <- function(prov, messages, api_key, model, max_tokens, temperature, reasoning_effort) {
  if (is.null(api_key) || nchar(trimws(api_key)) == 0) {
    return(list(ok = FALSE, text = NULL, error = "Missing Anthropic (Claude) API key.", not_sent = TRUE))
  }
  sys_txt <- paste(vapply(Filter(function(m) m$role == "system", messages),
                          function(m) m$content, character(1)), collapse = "\n\n")
  convo <- Filter(function(m) m$role %in% c("user", "assistant"), messages)
  # Claude requires the first message to be from the user.
  if (length(convo) == 0 || convo[[1]]$role != "user") {
    convo <- c(list(list(role = "user", content = "(begin)")), convo)
  }
  body <- list(model = model, max_tokens = max_tokens, temperature = temperature,
               messages = lapply(convo, function(m) list(role = m$role, content = m$content)))
  # A debate turn's blocks (build_turn_messages): the user message as text
  # blocks with a cache mark after the transcript, so the agent's next turn
  # reads the transcript from Claude's cache (0.1x input) instead of paying
  # for it again. Used only when the blocks still make up that exact message.
  blk <- attr(messages, "cache_blocks")
  if (is.list(blk) && length(blk$text) >= 2 && isTRUE(blk$cache_at >= 1 && blk$cache_at <= length(blk$text)) &&
      all(nzchar(trimws(blk$text)))) {
    whole <- paste(blk$text, collapse = "")
    k <- which(vapply(body$messages, function(m) identical(m$role, "user") && identical(m$content, whole), logical(1)))
    if (length(k) == 1) body$messages[[k]]$content <- lapply(seq_along(blk$text), function(j) {
      b <- list(type = "text", text = blk$text[[j]])
      if (j == blk$cache_at) b$cache_control <- list(type = "ephemeral")
      b })
  }
  if (nchar(trimws(sys_txt)) > 0) body$system <- sys_txt
  # Effort (output_config.effort) from the registry, when it has a record and a level.
  if (!is.null(prov$tme_fields$output_config)) body$output_config <- prov$tme_fields$output_config
  dropped <- character(0)

  headers <- list(`x-api-key` = api_key, `anthropic-version` = "2023-06-01",
                  `Content-Type` = "application/json")
  tmo <- suppressWarnings(as.numeric(prov$timeout_sec %||% 90)); if (is.na(tmo)) tmo <- 90
  post <- function(b) safe_api_post(prov$endpoint, headers, b, timeout_sec = tmo)
  res <- post(body)
  # Some newer Claude models reject `temperature` ("temperature is deprecated
  # for this model"). Drop it and retry rather than failing the turn -- mirrors
  # the OpenAI handler's parameter-fallback behavior.
  if (!isTRUE(res$ok) && grepl("temperature", res$error %||% "", fixed = TRUE)) {
    body$temperature <- NULL
    res <- post(body)
  }
  if (!isTRUE(res$ok) && !is.null(body$output_config) && grepl("output_config|effort", res$error %||% "")) {
    sent <- body$output_config$effort; body$output_config <- NULL; res <- post(body)
    if (isTRUE(res$ok)) dropped <- c(dropped, paste0("effort(", sent, ")"))
  }
  if (!isTRUE(res$ok)) return(list(ok = FALSE, text = NULL, error = res$error))
  # content is an array of blocks; concatenate the text blocks.
  blocks <- tryCatch(res$raw$content, error = function(e) NULL)
  txt <- if (is.list(blocks)) {
    paste(vapply(blocks, function(b) if (!is.null(b$text)) b$text else "", character(1)), collapse = "")
  } else NULL
  stop_reason <- tryCatch(as.character(res$raw$stop_reason %||% NA)[1], error = function(e) NA_character_)
  cut <- identical(stop_reason, "max_tokens")
  if (is.null(txt) || nchar(trimws(txt)) == 0) {
    return(list(ok = FALSE, text = NULL, error = paste0("Claude returned empty content (stop_reason=", stop_reason, ")."),
                usage = .usage_from(res$raw, "anthropic"), cut_off = cut, finish_raw = stop_reason))
  }
  usage <- .usage_from(res$raw, "anthropic")
  list(ok = TRUE, text = txt, error = NULL, raw = res$raw, usage = usage, cut_off = cut,
       dropped = if (length(dropped)) dropped else NULL, finish_raw = stop_reason)
}

# ---- Handler: Google Gemini -------------------------------------------------
# generateContent API. NOTE: Gemini normally accepts the key as a ?key= query
# param, but the app's privacy rules forbid keys in URLs -- so we send it in
# the x-goog-api-key HEADER instead. Roles map: system->systemInstruction,
# assistant->model, user->user.
.handler_gemini <- function(prov, messages, api_key, model, max_tokens, temperature, reasoning_effort) {
  if (is.null(api_key) || nchar(trimws(api_key)) == 0) {
    return(list(ok = FALSE, text = NULL, error = "Missing Google Gemini API key.", not_sent = TRUE))
  }
  sys_txt <- paste(vapply(Filter(function(m) m$role == "system", messages),
                          function(m) m$content, character(1)), collapse = "\n\n")
  contents <- lapply(Filter(function(m) m$role %in% c("user", "assistant"), messages), function(m) {
    list(role = if (m$role == "assistant") "model" else "user",
         parts = list(list(text = m$content)))
  })
  body <- list(contents = contents,
               generationConfig = list(maxOutputTokens = max_tokens, temperature = temperature))
  if (nchar(trimws(sys_txt)) > 0) body$systemInstruction <- list(parts = list(list(text = sys_txt)))

  # Thinking level (Gemini 3 and later; generationConfig.thinkingConfig.thinkingLevel,
  # MINIMAL to XHIGH) from the registry; dropped if the model refuses it.
  if (!is.null(prov$tme_fields$gemini_thinking_level))
    body$generationConfig$thinkingConfig <- list(thinkingLevel = prov$tme_fields$gemini_thinking_level)
  url <- paste0(prov$endpoint, "/", model, ":generateContent")
  headers <- list(`x-goog-api-key` = api_key, `Content-Type` = "application/json")
  tmo <- suppressWarnings(as.numeric(prov$timeout_sec %||% 90)); if (is.na(tmo)) tmo <- 90
  res <- safe_api_post(url, headers, body, timeout_sec = tmo)
  dropped <- character(0)
  if (!isTRUE(res$ok) && !is.null(body$generationConfig$thinkingConfig) && grepl("thinking", res$error %||% "", ignore.case = TRUE)) {
    sent <- body$generationConfig$thinkingConfig$thinkingLevel; body$generationConfig$thinkingConfig <- NULL
    res <- safe_api_post(url, headers, body, timeout_sec = tmo)
    if (isTRUE(res$ok)) dropped <- c(dropped, paste0("thinkingLevel(", sent, ")"))
  }
  if (!isTRUE(res$ok)) return(list(ok = FALSE, text = NULL, error = res$error))
  txt <- tryCatch({
    parts <- res$raw$candidates[[1]]$content$parts
    paste(vapply(parts, function(p) p$text %||% "", character(1)), collapse = "")
  }, error = function(e) NULL)
  finish <- tryCatch(as.character(res$raw$candidates[[1]]$finishReason %||% NA)[1], error = function(e) NA_character_)
  cut <- finish %in% c("MAX_TOKENS", "CONTINUATION")
  if (is.null(txt) || nchar(trimws(txt)) == 0) {
    return(list(ok = FALSE, text = NULL, error = paste0("Gemini returned empty content (finishReason=", finish, ")."),
                usage = .usage_from(res$raw, "gemini"), cut_off = cut, finish_raw = finish))
  }
  usage <- .usage_from(res$raw, "gemini")
  list(ok = TRUE, text = txt, error = NULL, raw = res$raw, usage = usage, cut_off = cut, finish_raw = finish,
       dropped = if (length(dropped)) dropped else NULL)
}

# api_type -> handler. Register a new API shape here.

# ---- Handler: the Responses format (OpenAI Responses API, Perplexity Agent API)
# Token Management Engine, step 5 (docs/TME_Phase2_Specification.md). One shape
# for two providers, checked against their documentation on 2026-12-26:
#   * OpenAI: POST /v1/responses -- needed for models offered only there (the
#     capability record says `"api": "openai_responses"`); `store` is sent as
#     false, since Responses keeps replies on OpenAI's side by default and Chat
#     Completions never did.
#   * Perplexity: POST /v1/agent, which replaced Sonar Chat Completions. The
#     app's model names (sonar, sonar-pro, sonar-reasoning-pro) are translated
#     by providers.json `agent_models` into the Agent API's model, effort and
#     web-search tool; the sources it searched become the turn's "Sources:" list,
#     and its own reported cost is the ledger's cost.
# System messages become `instructions`; the rest go in `input`. The reply's text
# is in output[] items of type "message" (content type "output_text"); a cut-off
# reply has status "incomplete" with a reason, recorded as finish_raw.
.handler_responses <- function(prov, messages, api_key, model, max_tokens, temperature, reasoning_effort) {
  if (isTRUE(prov$needs_key) && (is.null(api_key) || nchar(trimws(api_key)) == 0))
    return(list(ok = FALSE, text = NULL, error = paste0("Missing API key for ", prov$label, "."), not_sent = TRUE))
  sys_txt <- paste(vapply(Filter(function(m) m$role == "system", messages), function(m) as.character(m$content), ""), collapse = "\n\n")
  convo <- lapply(Filter(function(m) m$role %in% c("user", "assistant"), messages),
                  function(m) list(role = m$role, content = as.character(m$content)))
  body <- list(model = model, input = convo, max_output_tokens = max(16L, as.integer(max_tokens)), store = FALSE)
  if (is.numeric(temperature) && length(temperature) == 1 && !is.na(temperature)) body$temperature <- temperature
  if (nzchar(sys_txt)) body$instructions <- sys_txt
  # Perplexity: the app's model name -> the Agent API's model / effort / tools.
  am <- prov$agent_models[[model]]
  if (!is.null(am)) {
    body$model <- NULL
    for (k in names(am)) if (!startsWith(k, "_")) body[[k]] <- am[[k]]
  }
  eff <- prov$tme_fields$reasoning_effort %||% (if (is.null(prov$tme_cap) && length(reasoning_effort) && !is.na(reasoning_effort[1]) &&
                                                  reasoning_effort[1] %in% unlist(prov$reasoning_effort_levels %||% list())) reasoning_effort[1])
  if (!is.null(eff) && nzchar(eff)) body$reasoning <- list(effort = eff)
  headers <- list(`Content-Type` = "application/json", Authorization = paste("Bearer", api_key))
  tmo <- suppressWarnings(as.numeric(prov$timeout_sec %||% 90)); if (is.na(tmo)) tmo <- 90
  post <- function(b) safe_api_post(prov$endpoint, headers, b, timeout_sec = tmo)
  res <- post(body); dropped <- character(0)
  if (!isTRUE(res$ok) && !is.null(body$temperature) && grepl("temperature|top_p", res$error %||% "")) {
    body$temperature <- NULL; res <- post(body); if (isTRUE(res$ok)) dropped <- c(dropped, paste0("temperature(", temperature, ") ignored by this model"))
  }
  if (!isTRUE(res$ok) && !is.null(body$reasoning) && grepl("reasoning|effort", res$error %||% "")) {
    sent <- body$reasoning$effort; body$reasoning <- NULL; res <- post(body); if (isTRUE(res$ok)) dropped <- c(dropped, paste0("reasoning.effort(", sent, ")"))
  }
  if (!isTRUE(res$ok)) return(list(ok = FALSE, text = NULL, error = res$error %||% "unknown error"))
  raw <- res$raw
  items <- raw$output %||% list()
  parts <- unlist(lapply(Filter(function(it) identical(it$type, "message"), items), function(it)
    vapply(it$content %||% list(), function(p) if (identical(p$type, "output_text")) as.character(p$text %||% "") else "", "")))
  refusal <- unlist(lapply(Filter(function(it) identical(it$type, "message"), items), function(it)
    vapply(it$content %||% list(), function(p) if (identical(p$type, "refusal")) as.character(p$refusal %||% "") else "", "")))
  txt <- paste(parts, collapse = "")
  st <- as.character(raw$status %||% NA)[1]
  why <- as.character(raw$incomplete_details$reason %||% NA)[1]
  finish <- if (identical(st, "incomplete") && !is.na(why)) why else st
  usage <- .usage_from(raw, "responses")
  if (!nzchar(txt) && length(refusal) && any(nzchar(refusal)))
    return(list(ok = FALSE, text = NULL, error = paste("Model refused:", paste(refusal[nzchar(refusal)], collapse = " ")), usage = usage, finish_raw = "refusal"))
  if (identical(st, "failed"))
    return(list(ok = FALSE, text = NULL, error = paste0(prov$label, " reported the response failed: ", raw$error$message %||% raw$error$code %||% "no reason given"),
                usage = usage, finish_raw = "failed"))
  cut <- identical(st, "incomplete") && identical(why, "max_output_tokens")
  if (!nzchar(trimws(txt)))
    return(list(ok = FALSE, text = NULL, error = paste0(prov$label, " returned empty content (status=", st, if (!is.na(why)) paste0(", reason=", why), ")",
                                                     if (cut) " -- the output limit was spent before any visible text (reasoning counts against it)." else "."),
                usage = usage, cut_off = cut, finish_raw = finish))
  # Perplexity's searched sources: a "search_results" item, results[] {id, url, title}.
  sr <- unlist(lapply(Filter(function(it) identical(it$type, "search_results"), items), function(it) it$results %||% list()), recursive = FALSE)
  if (length(sr)) {
    ord <- order(suppressWarnings(as.numeric(vapply(sr, function(s) as.character(s$id %||% NA), ""))))
    cites <- .format_citations(list(search_results = sr[ord]))
    if (nzchar(cites)) txt <- paste0(txt, cites)
  }
  list(ok = TRUE, text = txt, error = NULL, raw = raw, usage = usage, cut_off = cut, finish_raw = finish,
       dropped = if (length(dropped)) dropped else NULL)
}

API_HANDLERS <- list(
  openai_chat = .handler_openai_chat,
  anthropic   = .handler_anthropic,
  gemini      = .handler_gemini,
  openai_responses = .handler_responses
)

# ---- Public dispatch --------------------------------------------------------
# The single entry point. Handles caching, provider/model resolution, and
# dispatch to the correct api_type handler.
llm_chat <- function(cfg, provider_id, messages, api_key,
                     model = NULL, max_tokens = 1200, temperature = 0.7,
                     reasoning_effort = NULL, use_cache = TRUE, purpose = NULL, json = NULL, .recovery = "") {
  # `purpose` (Token Management Engine): "turn", "structured", "moderation",
  # "synthesis", "adjudication"... decides the reasoning level sent when the
  # caller gives none (R/tme_registry.R). NULL: a turn if a level is given, else structured.
  # `json`: TRUE when the reply must be JSON (llm_json), so a cut-off reply is
  # never stitched from pieces; NULL judges by the reply's first character.
  # `.recovery`: set by llm_json when this call itself recovers another
  # ("split", "json_retry"), for the ledger's recovery_kind column.
  purpose <- purpose %||% (if (length(reasoning_effort) && !is.na(reasoning_effort[1]) && nzchar(reasoning_effort[1])) "turn" else "structured")
  prov <- provider_by_id(cfg, provider_id)
  if (is.null(prov)) return(list(ok = FALSE, text = NULL, error = paste("Unknown provider:", provider_id)))
  model <- model %||% prov$default_model
  handler <- API_HANDLERS[[prov$api_type]]
  if (is.null(handler)) {
    return(list(ok = FALSE, text = NULL, error = paste("No handler for api_type:", prov$api_type)))
  }
  # Clamp the OUTPUT budget to the provider's limits (output cap, context
  # window relative to this prompt's size, and required multiple). This is what
  # stops small-context models (e.g. Celeris, 8192 total) from rejecting a
  # request when a long prompt + a big max_tokens would overflow the window.
  input_tok  <- llm_count_tokens(vapply(messages, function(m) as.character(m$content %||% ""), character(1)))
  # If the prompt itself is bigger than the provider's context window, no output
  # size can rescue it -- fail early with an actionable message rather than a
  # cryptic provider 400 (and don't waste an API call).
  # The model's capability record (R/tme_registry.R), when there is one: its own
  # context window and output cap, and the reasoning fields for this call.
  cap <- if (exists("tme_capability", mode = "function")) tryCatch(tme_capability(cfg, provider_id, model), error = function(e) NULL)
  if (isTRUE(cap$verified)) {
    lvl <- tme_effort(cfg, cap, purpose, requested = reasoning_effort)
    prov$tme_cap <- cap; prov$tme_level <- lvl; prov$tme_fields <- tme_reasoning_fields(cap, lvl)
  }
  # A model offered only on another API of its provider (OpenAI's Responses API):
  # the capability record names it, and the provider gives that API's address.
  if (isTRUE(cap$verified) && nzchar(.tme_str(cap$api)) && !identical(cap$api, prov$api_type) && !is.null(API_HANDLERS[[cap$api]])) {
    handler <- API_HANDLERS[[cap$api]]
    prov$endpoint <- prov[[paste0(cap$api, "_endpoint")]] %||% prov$endpoint
  }
  prov_ctx <- suppressWarnings(as.numeric(if (isTRUE(cap$verified) && !is.na(cap$context_window)) cap$context_window else prov$context_window %||% NA))
  if (!is.na(prov_ctx) && input_tok > prov_ctx - 128) {
    return(list(ok = FALSE, text = NULL, provider = provider_id, model = model, cached = FALSE, status = "context_exceeded",
                error = paste0("Prompt (~", input_tok, " tokens) exceeds ", prov$label, "'s ",
                               prov_ctx, "-token context window. Use a larger-context provider, or ",
                               "shorten the topic / reduce rounds.")))
  }
  max_tokens <- effective_output_tokens(cfg, provider_id, max_tokens, input_tok, model = model)
  # The estimate before sending (R/tme_estimate.R), recorded in the ledger beside
  # what the call took. It never changes the request.
  est <- if (exists("tme_estimate_call", mode = "function")) tryCatch({
    txt <- vapply(messages, function(m) as.character(m$content %||% ""), character(1))
    chars <- sum(nchar(txt)); scr <- tme_script(txt)
    e <- tme_estimate_call(cfg, provider_id, model, purpose, chars, scr, effort = prov$tme_level %||% NA,
                           max_tokens = max_tokens, stats = tme_stats_cached(cfg), messages = length(messages))
    list(prompt_chars = chars, script = scr, est_input_tokens = e$input, est_output_tokens = round(e$expected_output))
  }, error = function(e) NULL) else NULL
  key <- .cache_key(provider_id, model, messages, max_tokens, temperature, prov$tme_level %||% reasoning_effort)
  if (use_cache && exists(key, envir = .LLM_CACHE, inherits = FALSE)) {
    cached <- get(key, envir = .LLM_CACHE, inherits = FALSE)
    cached$cached <- TRUE
    if (exists("usage_capture", mode = "function"))
      cached <- .ledger_tag(cached, usage_capture(cfg$pricing, provider_id, model, NULL, app_cached = TRUE,
                                                  timing = list(started = Sys.time(), latency = 0, attempts = 0L),
                                                  tme = c(list(purpose = purpose, effort_sent = cached$effort_sent, reply_status = cached$status,
                                                               finish_raw = cached$finish_raw, recovery_kind = .recovery, grant_tokens = max_tokens), est)))
    return(cached)
  }
  # Call timings: the wall time of the request, retries and their back-off
  # waits included (that is the time the user waits), and the HTTP attempts.
  # Recovery (R/tme_recovery.R) may send the request again with other messages
  # (a continuation), a lower effort or another URL (DeepSeek's prefix endpoint).
  tme_on <- exists("tme_recover", mode = "function") && !identical(cfg$tme$enabled, FALSE)
  rset <- if (tme_on) tme_recovery_settings(cfg) else NULL
  send <- function(budget, msgs = messages, level = NULL, endpoint = NULL, rkind = .recovery) {
    p <- prov
    if (!is.null(level) && !is.null(p$tme_cap)) { p$tme_level <- level; p$tme_fields <- tme_reasoning_fields(p$tme_cap, level) }
    if (!is.null(endpoint)) p$endpoint <- endpoint
    .LLM_NET$attempts <- 0L
    t0 <- Sys.time()
    r <- handler(p, msgs, api_key, model, budget, temperature, reasoning_effort)
    r$effort_sent <- p$tme_level %||% NA_character_   # what the registry sent (NA: nothing)
    if (tme_on) r$status <- tme_status(r, rset)
    timing <- list(started = t0, latency = as.numeric(difftime(Sys.time(), t0, units = "secs")), attempts = .LLM_NET$attempts)
    r$latency_s <- timing$latency
    r$cached <- FALSE
    # Out of credits? Noted for the app, which turns the provider off (R/provider_credits.R).
    if (!isTRUE(r$ok) && !isTRUE(r$not_sent) && exists("credit_watch", mode = "function")) credit_watch(provider_id, r$error, api_key)
    else if (isTRUE(r$ok) && exists("credit_ok", mode = "function")) credit_ok(provider_id)
    # The strict ledger (R/usage_ledger.R): one row for every request that reached
    # the provider -- including a JSON retry, a failover attempt, a budget retry
    # and a failed reply that still consumed (and was billed for) tokens.
    # A reply marked not_sent (missing key) made no request and has no row.
    # Its usage is marked so log_usage() records nothing for it either.
    if (isTRUE(r$not_sent)) r$usage <- structure(list(), not_sent = TRUE)
    else if (exists("usage_capture", mode = "function"))
      r <- .ledger_tag(r, usage_capture(cfg$pricing, provider_id, model, r$usage, ok = isTRUE(r$ok), timing = timing,
                                        tme = c(list(purpose = purpose, effort_sent = r$effort_sent, reply_status = r$status %||% "",
                                                     finish_raw = r$finish_raw, recovery_kind = rkind, grant_tokens = budget),
                                                # the estimate belongs to the first request; a recovery request's prompt differs
                                                if (!nzchar(rkind)) est else list(prompt_chars = sum(nchar(vapply(msgs, function(m) as.character(m$content %||% ""), "")))))))
    r
  }
  res <- send(max_tokens)
  grown <- grown_output_tokens(cfg, provider_id, max_tokens, input_tok, model = model)
  if (tme_on) {
    # Token Management Engine, step 2: act on the reply's status -- continue a
    # reply cut off mid-text, lower the effort for one that spent its budget
    # thinking, retry a timeout or a malformed body once (R/tme_recovery.R).
    # Every request is in the ledger; the reply's ledger_seq is the last one's,
    # so log_usage() claims them all. Any error in recovery returns the first
    # reply as it was: the engine must never break a call that would have worked.
    num <- function(v) suppressWarnings(as.numeric(v %||% NA)[1])
    ctx <- list(send = send, messages = messages, budget = max_tokens, grown = grown, cap = cap,
                level = prov$tme_level %||% NA_character_, json = json, settings = rset,
                local = grepl("^https?://(localhost|127[.]0[.]0[.]1)", prov$endpoint %||% ""),
                cost = function(r) { u <- r$usage; if (!is.list(u) || !length(u)) return(NA_real_)
                  tryCatch(llm_cost(cfg$pricing, model, num(u$prompt_tokens), num(u$completion_tokens), num(u$cached_prompt_tokens), provider_id,
                                    cache_write_tokens = num(u$cache_write_tokens)),
                           error = function(e) NA_real_) })
    first <- res
    res <- tryCatch(tme_recover(res, ctx), error = function(e) { first$tme_error <- conditionMessage(e); first })
  } else if (isTRUE(res$cut_off) && grown > max_tokens) {
    # The engine switched off (config/tme.json "enabled": false): the earlier
    # rule -- a reply cut off by its output budget is sent ONCE more to the SAME
    # provider with a larger budget, instead of being handed to another provider.
    first <- res
    res <- send(grown, rkind = "reduce")
    res$budget_raised <- c(from = max_tokens, to = grown)
    # The larger budget did not help (a network error, say): keep the first
    # reply if it had text, so a retry can never make a turn worse.
    if (!isTRUE(res$ok) && isTRUE(first$ok)) {
      first$ledger_seq <- res$ledger_seq %||% first$ledger_seq
      if (!is.null(first$usage) && !is.null(res$ledger_seq)) attr(first$usage, "ledger_seq") <- res$ledger_seq
      first$budget_raised <- res$budget_raised
      res <- first
    }
  }
  # Record the resolved provider/model so callers can attribute token usage and
  # cost without having to re-derive which model actually ran.
  res$provider <- provider_id
  res$model <- model
  if (is.null(res$effort_sent)) res$effort_sent <- prov$tme_level %||% NA_character_
  if (use_cache && isTRUE(res$ok)) .cache_put(key, .cache_slim(res))
  res
}


# Effective output-token budget: `requested` clamped to the provider's optional
# `max_tokens` ceiling from providers.json (if that field is set and numeric).
# No field -> returns `requested` unchanged. Used by llm_chat() and the UI.
# Effective OUTPUT token budget for a request, honouring three provider limits:
#   - max_tokens     : the provider's output-token ceiling
#   - context_window : total input+output must fit (so output <= window - input)
#   - token_multiple : output must be a multiple of N (e.g. Celeris = 256)
# `input_tokens` is the estimated size of the prompt; pass 0 when unknown (the
# UI does this). Rounds DOWN to the multiple so the window is never exceeded.
effective_output_tokens <- function(cfg, provider_id, requested, input_tokens = 0, model = NULL) {
  prov <- provider_by_id(cfg, provider_id)
  if (is.null(prov)) return(as.integer(requested))
  out  <- requested
  cap  <- suppressWarnings(as.numeric(prov$max_tokens %||% NA))
  ctx  <- suppressWarnings(as.numeric(prov$context_window %||% NA))
  # A model's own limits (R/tme_registry.R) replace the provider's when it has a record.
  if (!is.null(model) && exists("tme_capability", mode = "function")) {
    mc <- tryCatch(tme_capability(cfg, provider_id, model), error = function(e) NULL)
    if (isTRUE(mc$verified)) { if (!is.na(mc$max_output)) cap <- mc$max_output; if (!is.na(mc$context_window)) ctx <- mc$context_window }
  }
  mult <- suppressWarnings(as.numeric(prov$token_multiple %||% NA))
  if (!is.na(cap)) out <- min(out, cap)
  # 768-token headroom absorbs role/formatting tokens and the input estimate's
  # imprecision, so input + output stays safely under the window.
  if (!is.na(ctx)) out <- min(out, ctx - input_tokens - 768)
  if (!is.na(mult) && mult >= 1) {
    out <- mult * floor(out / mult)   # round DOWN so we never exceed cap/window
    if (out < mult) out <- mult       # but never below one multiple
  }
  as.integer(max(1L, out))
}

# UI helper (no prompt in hand -> ignore the context window).
provider_max_tokens <- function(cfg, provider_id, requested) {
  effective_output_tokens(cfg, provider_id, requested, input_tokens = 0)
}

# The budget for llm_chat()'s one retry after a reply was cut off by its output
# budget: double it (at least +2,048), at most TOKEN_GROWTH_MAX, then clamped to
# the provider's own limits. Returns `budget` itself when it cannot usefully
# grow (the provider's ceiling is already reached) -- then no retry is made.
TOKEN_GROWTH_MAX <- 16384L
grown_output_tokens <- function(cfg, provider_id, budget, input_tokens = 0, model = NULL) {
  budget <- as.integer(budget)
  want <- min(max(2L * budget, budget + 2048L), max(TOKEN_GROWTH_MAX, budget))
  g <- effective_output_tokens(cfg, provider_id, want, input_tokens, model = model)
  if (g < budget + 512L) budget else g
}

# ---- Cost estimation --------------------------------------------------------
# Dollar cost of one call given a pricing config (see config/pricing.json),
# the model, and token counts. Unknown/NA token counts contribute 0; a model
# not in the table falls back to pricing$`_default`. Token rates are per 1e6
# tokens; an OPTIONAL flat per-call `request` fee (e.g. Perplexity's web-search
# fee) is added on top.
#' The prices an ESTIMATE uses for a provider's model (no model: its fast
#' default): per million input and output tokens, and any per-request fee.
#' One lookup for every estimate (five modules had their own copy; merged
#' 2026-12-25). Actual costs come from llm_cost() below.
model_price <- function(cfg, provider_id, model = NULL) {
  m <- model %||% meta_default_model(cfg, provider_id)
  r <- usage_rates(cfg$pricing %||% list(), m, provider_id)          # one lookup: local providers are free
  list(model = m, input = r$input, output = r$output, fee = r$request)
}
#' Dollars for one call at those prices (the request fee included).
price_usd <- function(pr, tin, tout) (tin * pr$input + tout * pr$output) / 1e6 + pr$fee

llm_cost <- function(pricing, model, prompt_tokens, completion_tokens, cached_prompt_tokens = 0, provider = NULL,
                     cache_write_tokens = 0) {
  # One formula (usage_ledger.R, .cost_at_rates) and one rate lookup (usage_rates)
  # for the ledger, the estimates and the recovery cap (merged 2026-12-27).
  if (is.null(pricing)) return(NA_real_)
  .cost_at_rates(usage_rates(pricing, model, provider), prompt_tokens, completion_tokens, cached_prompt_tokens, cache_write_tokens)
}

# ---- Models a provider can actually serve -----------------------------------
# For a LOCAL OpenAI-compatible server (Ollama, GPT4All) the config's model list
# is only a guess: the server serves what has been installed on this machine,
# and asking for anything else returns 404. Both servers answer the standard
# GET <base>/v1/models, so ask them. Short timeout and a 30 s cache, so a server
# that is off never stalls the UI; on any failure fall back to the config list.
.local_models_cache <- new.env(parent = emptyenv())

.fetch_model_ids <- function(url, timeout = 1) {
  resp <- httr2::req_perform(httr2::req_timeout(httr2::request(url), timeout))
  ids <- vapply(httr2::resp_body_json(resp)$data %||% list(), function(x) as.character(x$id %||% ""), "")
  ids[nzchar(ids)]
}

#' Installed models on a local server, or NULL if the provider is not local or
#' the server cannot be reached. `fetch` is injectable for tests.
local_models <- function(prov, fetch = .fetch_model_ids, ttl = 30) {
  ep <- as.character(prov$endpoint %||% "")
  if (!grepl("^https?://(localhost|127[.]0[.]0[.]1)", ep)) return(NULL)
  hit <- .local_models_cache[[ep]]
  if (!is.null(hit) && as.numeric(difftime(Sys.time(), hit$t, units = "secs")) < ttl) return(hit$models)
  url <- sub("/chat/completions/?$", "/models", ep)
  m <- tryCatch(fetch(url), error = function(e) NULL)
  assign(ep, list(t = Sys.time(), models = m), envir = .local_models_cache)
  m
}

#' The models to offer for a provider, default first.
#' Local provider with the server up: what is INSTALLED (the configured default
#' first if installed). Otherwise: the configured list.
#' @return list(models, source = "installed" | "config")
provider_models <- function(cfg, provider_id, fetch = .fetch_model_ids) {
  prov <- provider_by_id(cfg, provider_id %||% "")
  if (is.null(prov)) return(list(models = character(0), source = "config"))
  conf <- unique(c(prov$default_model, unlist(prov$models %||% list(), use.names = FALSE)))
  conf <- conf[!is.na(conf) & nzchar(conf)]
  inst <- local_models(prov, fetch = fetch)
  if (length(inst)) {
    def <- if (!is.null(prov$default_model) && prov$default_model %in% inst) prov$default_model else character(0)
    return(list(models = unique(c(def, inst)), source = "installed"))
  }
  list(models = conf, source = "config")
}

#' Does this model reason before answering? Data, not guesswork: the
#' provider's `thinking_models` list in providers.json.
model_thinks <- function(cfg, provider_id, model) {
  prov <- provider_by_id(cfg, provider_id %||% "")
  if (is.null(prov) || length(model) != 1 || is.na(model)) return(FALSE)
  # One answer for the whole app (2026-12-27): the model's capability record,
  # from its provider's documentation, when it has one (R/tme_registry.R);
  # otherwise providers.json `thinking_models`. The two used to disagree for 14
  # models, so the model lists and the reasoning settings told different stories.
  cap <- if (exists("tme_capability", mode = "function")) tryCatch(tme_capability(cfg, provider_id, model), error = function(e) NULL)
  if (isTRUE(cap$verified)) return(isTRUE(cap$thinks_by_default))
  model %in% unlist(prov$thinking_models %||% list(), use.names = FALSE)
}
#' Found slow in practice (providers.json `thinking_models`): the model lists say
#' "slow", and a timeout says to choose another model.
model_slow <- function(cfg, provider_id, model) {
  prov <- provider_by_id(cfg, provider_id %||% "")
  !is.null(prov) && length(model) == 1 && !is.na(model) && model %in% unlist(prov$thinking_models %||% list(), use.names = FALSE)
}

#' Model choices for the one-off structured jobs (Topic Finder, Workbench
#' meta calls): thinking models are labelled, and a model that does NOT think
#' is preselected when the provider has one -- a reasoner is slow on these
#' jobs and can spend its whole budget thinking and return nothing.
#' @return list(choices = named character (label -> model id), selected)
meta_model_choices <- function(cfg, provider_id, fetch = .fetch_model_ids) {
  m <- provider_models(cfg, provider_id, fetch = fetch)$models
  if (!length(m)) return(list(choices = character(0), selected = character(0)))
  thinks <- vapply(m, function(x) model_thinks(cfg, provider_id, x), logical(1))
  slow <- vapply(m, function(x) model_slow(cfg, provider_id, x), logical(1))
  fast <- m[!thinks]
  # A model that does not think, else -- when every model of the provider thinks
  # (Claude, Gemini, Grok) -- the provider's own default, never just the first
  # listed (that would make grok-4.7, which timed out on these jobs, the default).
  dm <- provider_by_id(cfg, provider_id)$default_model %||% ""
  list(choices = stats::setNames(m, ifelse(slow, paste0(m, "  (thinks: slow)"), ifelse(thinks, paste0(m, "  (thinks)"), m))),
       selected = if (length(fast)) fast[1] else if (dm %in% m) dm else m[1])
}

#' The model to use for a structured meta call when none was chosen: the
#' provider's first model that does not think, else its default_model.
meta_default_model <- function(cfg, provider_id) {
  sel <- tryCatch(meta_model_choices(cfg, provider_id)$selected, error = function(e) character(0))
  if (length(sel) == 1 && nzchar(sel)) sel else provider_by_id(cfg, provider_id %||% "")$default_model
}

# ---- Retrieval capability ---------------------------------------------------
# Whether a provider can actually fetch web content AS CURRENTLY CONFIGURED.
# Driven entirely by providers.json (`web_search`), so adding a retrieval-capable
# provider stays a config-only change, consistent with the rest of the registry:
#   "native"   -- retrieval is always on (Perplexity's sonar family)
#   "optional" -- retrieval exists but is opt-in; honours live_search.enabled
#   "none"/absent -- cannot retrieve
# Used to tell an honest citation from a fabricated one: a model that cannot
# retrieve has no legitimate way to produce a URL or a Sources block.
provider_web_capable <- function(cfg, provider_id) {
  p <- provider_by_id(cfg, provider_id)
  if (is.null(p)) return(FALSE)
  ws <- tolower(trimws(as.character(p$web_search %||% "none")))
  if (identical(ws, "native")) return(TRUE)
  if (identical(ws, "optional")) return(isTRUE(p$live_search$enabled))
  FALSE
}
