# =============================================================================
# provider_credits.R -- which providers have run out of credits (the user's
# request, 2026-12-25)
# -----------------------------------------------------------------------------
# Providers say so in their error replies, each in its own words:
#   OpenAI     429 "You exceeded your current quota" (code insufficient_quota)
#   Anthropic  400 "Your credit balance is too low ..."
#   DeepSeek   402 "Insufficient Balance"
#   xAI        "... used all available credits or reached its monthly spending limit"
#   Z.ai (GLM) code 1113 "Insufficient balance or no resource package" (Chinese text too)
#   Gemini     429 "exceeded your current quota" -- a per-minute limit says "retry in ...": that is pacing
# provider_failure_kind() reads an error and names its kind. Every request goes
# through llm_chat(), which calls credit_watch() on a failure: an out-of-credits
# reply is noted here and in a small shared file (DELIB_CREDITS_FILE), so a
# background job or the Workbench's own process reports it to the app at once.
# The app turns such a provider off (untick) and says so.
# A provider with a free balance query (balance_url in config/providers.json;
# DeepSeek has one) is also asked for its balance by "Test keys and credits".
# Key values are never stored: a flag carries a short fingerprint of the key,
# so a session using a different key for that provider is not affected.
# =============================================================================

PC_CREDIT_RX <- paste0("insufficient[ _-]?(balance|quota|credit|credits|funds)|credit balance|out of credits|",
                       "no (remaining |available )?credits|(used|exhausted|run out of) (all )?(available |your |of )?credits|",
                       "does not have any credits|exceeded your (current )?quota|spending limit|payment required|",
                       "billing (hard )?limit|purchase credits|recharge|top[ -]?up|\u4f59\u989d\u4e0d\u8db3|\u8d44\u6e90\u5305")
PC_KINDS <- c(credits = "out of credits", key = "key rejected", rate_limit = "rate limited (temporary)",
              network = "no connection or timed out", server = "the provider's own error", model = "model not available",
              other = "failed")

#' The HTTP status inside an error message ("API error (402): ..."), or NA.
pc_status <- function(error) {
  m <- regmatches(error %||% "", regexpr("API error \\(([0-9]{3})\\)", error %||% ""))
  if (!length(m)) NA_integer_ else as.integer(sub("\\D*([0-9]{3}).*", "\\1", m))
}
#' What kind of failure an error message describes (names of PC_KINDS).
provider_failure_kind <- function(error) {
  e <- as.character(error %||% "")[1]; if (is.na(e) || !nzchar(e)) return("other")
  st <- pc_status(e)
  credits <- isTRUE(st == 402L) || grepl(PC_CREDIT_RX, e, ignore.case = TRUE, perl = TRUE)
  pacing <- grepl("retry in [0-9]|per ?minute|PerMinute|rate.?limit|too many requests", e, ignore.case = TRUE)
  if (credits && !(isTRUE(st == 429L) && pacing && !grepl("insufficient|credit|balance", e, ignore.case = TRUE))) return("credits")
  if (isTRUE(st %in% c(401L, 403L)) || grepl("invalid.{0,20}(api )?key|incorrect api key|unauthori[sz]ed|authentication", e, ignore.case = TRUE)) return("key")
  if (isTRUE(st == 429L) || pacing) return("rate_limit")
  if (grepl("^Network/timeout error|timed? ?out|could not resolve|connection", e, ignore.case = TRUE)) return("network")
  if (isTRUE(st == 404L) || grepl("model.{0,40}(not found|does not exist|not installed)", e, ignore.case = TRUE)) return("model")
  if (isTRUE(st >= 500L)) return("server")
  "other"
}

# ---- the record: in this process, and in the shared file for the app ----------------------
.PC <- new.env(parent = emptyenv()); .PC$out <- list()
#' A short fingerprint of a key -- never the key.
pc_key_fp <- function(key) { k <- as.character(key %||% "")[1]; if (is.na(k) || !nzchar(k)) "" else substr(digest::digest(k, algo = "sha256"), 1, 12) }
.pc_file <- function() Sys.getenv("DELIB_CREDITS_FILE")
.pc_read_file <- function() { f <- .pc_file(); if (!nzchar(f) || !file.exists(f)) list() else tryCatch(readRDS(f), error = function(e) list()) }
.pc_write_file <- function(x) { f <- .pc_file(); if (nzchar(f)) try(saveRDS(x, f), silent = TRUE); invisible() }

#' Called by llm_chat() for every failed request: notes a provider out of credits.
credit_watch <- function(provider_id, error, api_key = "") {
  if (!identical(provider_failure_kind(error), "credits")) return(invisible(FALSE))
  flag <- list(provider = provider_id, at = Sys.time(), error = substr(as.character(error), 1, 300), key_fp = pc_key_fp(api_key))
  .PC$out[[provider_id]] <- flag
  if (nzchar(.pc_file())) { x <- .pc_read_file(); x[[provider_id]] <- flag; .pc_write_file(x) }
  invisible(TRUE)
}
PC_FLAG_HOURS <- 6   # a note older than this is dropped: credits may have been added since
#' Every provider noted as out of credits (this process and the shared file; the latest per provider).
credit_flags <- function() {
  x <- .pc_read_file()
  for (p in names(.PC$out)) if (is.null(x[[p]]) || .PC$out[[p]]$at > x[[p]]$at) x[[p]] <- .PC$out[[p]]
  Filter(function(f) difftime(Sys.time(), f$at, units = "hours") < PC_FLAG_HOURS, x)
}
#' Called by llm_chat() for every successful request: the provider has credits again.
credit_ok <- function(provider_id) {
  if (!is.null(.PC$out[[provider_id]])) .PC$out[[provider_id]] <- NULL
  f <- .pc_file()
  if (nzchar(f) && file.exists(f)) { x <- .pc_read_file(); if (!is.null(x[[provider_id]])) { x[[provider_id]] <- NULL; .pc_write_file(x) } }
  invisible()
}
#' A flag's identity, so each is acted on once.
credit_tag <- function(p, f) paste(p, format(f$at, "%Y%m%d%H%M%OS3"))
#' Forget the flags of these providers (a test found them working again).
credit_clear <- function(ids) {
  for (p in ids) .PC$out[[p]] <- NULL
  if (nzchar(.pc_file())) { x <- .pc_read_file(); for (p in ids) x[[p]] <- NULL; .pc_write_file(x) }
  invisible()
}

# ---- the free balance query (DeepSeek) ---------------------------------------------------------
#' The balance where the provider offers a free query (balance_url in providers.json).
#' @return NULL when it offers none; else list(ok, available, text, error)
provider_balance <- function(prov, api_key, timeout_sec = 15) {
  url <- prov$balance_url %||% ""; if (!nzchar(url) || !nzchar(api_key %||% "")) return(NULL)
  pc_parse_balance(pc_http_get(url, api_key, timeout_sec))
}
#' The one web request this module makes (the tests replace it).
pc_http_get <- function(url, api_key, timeout_sec = 15) {
  tryCatch({
    resp <- httr2::request(url) |> httr2::req_headers(Authorization = paste("Bearer", api_key), Accept = "application/json") |>
      httr2::req_timeout(timeout_sec) |> httr2::req_error(is_error = function(resp) FALSE) |> httr2::req_perform()
    list(status = httr2::resp_status(resp), body = tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL))
  }, error = function(e) list(status = NA_integer_, error = conditionMessage(e)))
}
#' Reads a balance reply ({is_available, balance_infos: [{currency, total_balance}]}).
pc_parse_balance <- function(r) {
  if (!is.null(r$error)) return(list(ok = FALSE, available = NA, text = "", error = paste("balance query failed:", r$error)))
  b <- r$body
  if (!isTRUE(r$status == 200L) || !is.list(b))
    return(list(ok = FALSE, available = NA, text = "", error = paste0("balance query failed (HTTP ", r$status, ")")))
  infos <- b$balance_infos %||% list()
  txt <- paste(vapply(infos, function(i) paste(i$currency %||% "", i$total_balance %||% "?"), ""), collapse = ", ")
  tot <- suppressWarnings(sum(as.numeric(vapply(infos, function(i) as.character(i$total_balance %||% NA), "")), na.rm = TRUE))
  avail <- if (!is.null(b$is_available)) isTRUE(b$is_available) else tot > 0
  list(ok = TRUE, available = avail, text = txt, error = NULL)
}
