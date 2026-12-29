# =============================================================================
# timings.R -- how long each AI request took: data, chart and bottleneck tables
# -----------------------------------------------------------------------------
# Every request is timed where it is made (llm_chat, R/llm_api.R) and the time
# goes into the strict ledger (R/usage_ledger.R: started, latency_s, attempts),
# by whichever process made it -- the app, a background job or the Workbench.
# This file only reads the ledger: one point per request, x = the call's place
# in the process, y = seconds to complete, colour AND shape = provider, a dark x
# over failed requests. The latency is wall time, retries and their back-off
# waits included: the time the user actually waits.
# =============================================================================

# Fixed per provider (colour follows the provider, never its rank): the eight
# slots of the validated categorical palette, each with its own shape, because
# on a scatter more than three colours cannot carry identity alone.
# Rare providers share a neutral grey and differ by shape.
TIMING_STYLE <- list(
  deepseek   = list(colour = "#257de0", symbol = "circle"),
  grok       = list(colour = "#f47230", symbol = "square"),
  glm        = list(colour = "#00b894", symbol = "triangle-up"),
  claude     = list(colour = "#f2a600", symbol = "diamond"),
  sarvam     = list(colour = "#ee7fac", symbol = "triangle-down"),
  mistral    = list(colour = "#008a17", symbol = "star"),
  openai     = list(colour = "#6a4ce2", symbol = "pentagon"),
  perplexity = list(colour = "#ec4647", symbol = "hexagon"),
  celeris    = list(colour = "#8c8c8c", symbol = "cross"),
  gemini     = list(colour = "#8c8c8c", symbol = "star-triangle-up"),
  local      = list(colour = "#8c8c8c", symbol = "circle-open"),
  gpt4all    = list(colour = "#8c8c8c", symbol = "square-open"))
TIMING_OTHER <- list(colour = "#8c8c8c", symbol = "asterisk-open")
TIMING_INK <- "#191919"                     # text and the failure mark: never a series colour
TIMING_INK_2 <- "#666666"

timing_style <- function(provider) TIMING_STYLE[[provider %||% ""]] %||% TIMING_OTHER

#' The stage a request belongs to, for the bands along the x axis: Planning,
#' Round k, Consensus, Adjudication, the Invention steps, Topic Finder steps, a
#' Workbench question... One value per ledger row.
timing_stage <- function(d) {
  if (!nrow(d)) return(character(0))
  inv <- c(brief = "Brief", ideas = "Ideas", `cross-pollination` = "Cross-pollination", merge = "Merging",
           queries = "Prior art", `prior art` = "Prior art", vote = "Vote", `manual combination` = "Combination",
           `same-idea check` = "Combination", profile = "Profile")
  vapply(seq_len(nrow(d)), function(i) {
    ct <- tolower(d$call_type[i] %||% ""); ph <- d$phase[i] %||% ""; r <- d$round[i]
    if (identical(d$context_type[i], "workbench")) return(if (nzchar(ph)) ph else "Summary")
    if (identical(ph, "preparation")) return("Planning")
    if (!is.na(r) && !grepl("^invention", ct)) return(paste("Round", r))
    if (grepl("^invention", ct)) { k <- sub("^invention ", "", ct); return(if (k %in% names(inv)) inv[[k]] else tools::toTitleCase(k)) }
    if (grepl("^topic", ct)) return(if (grepl("deep", ct)) "Deep Read" else if (grepl("map", ct)) "Map"
                                    else if (grepl("struct", ct)) "Structures" else "Issues")
    if (grepl("^hypotheses", ct)) return("Hypotheses")    # the Hypotheses tab (generator, falsifier, rater)
    if (grepl("^options", ct)) return("Options")          # the Options tab (raters, challenger, generator)
    if (grepl("^root cause", ct)) return("Root cause")    # before "judge" / "abstract": its own stage
    if (grepl("^problem", ct)) return("Problem")          # the Problem tab (drafter, challenger, reviser)
    if (grepl("consensus|synthes", ct)) return("Consensus")
    if (grepl("method", ct)) return("Method audit")
    if (grepl("claim|source|abstract|judge|adjud", ct)) return("Adjudication")
    if (grepl("export", ct)) return("Output")
    if (nzchar(ct)) tools::toTitleCase(ct) else "Other"
  }, "")
}

#' The requests of one scope, in the order they were made, with their call
#' number, stage and derived measures. Cache hits (no request) and rows written
#' before calls were timed are left out; failed requests are kept.
#' @param scope list(type = "context", context_type, context_id) | list(type = "today") | list(type = "latest")
#'   "latest" may carry `since` (a time): only requests from then on count -- the
#'   tab's "latest activity" is this run of the app's, not an older run's
#'   (the user's choice, 2026-12-24: a freshly opened app showed yesterday's calls).
timing_frame <- function(d, scope = list(type = "latest")) {
  keep <- d$status != "app_cache" & !is.na(d$latency_s)
  d <- d[keep, , drop = FALSE]
  if (nrow(d)) {
    if (identical(scope$type, "latest") && !is.null(scope$since)) {
      t <- .timing_start(d); d <- d[!is.na(t) & t >= scope$since, , drop = FALSE]
    }
    if (identical(scope$type, "latest") && nrow(d)) {
      last <- d[order(.timing_start(d), decreasing = TRUE)[1], ]
      scope <- list(type = "context", context_type = last$context_type, context_id = last$context_id)
    }
    if (identical(scope$type, "context"))
      d <- d[d$context_type == (scope$context_type %||% "") & d$context_id == (scope$context_id %||% ""), , drop = FALSE]
    else if (identical(scope$type, "today"))
      d <- d[substr(.timing_start_chr(d), 1, 10) == format(Sys.Date()), , drop = FALSE]
  }
  d <- d[order(.timing_start(d)), , drop = FALSE]
  d$call <- seq_len(nrow(d))
  d$stage <- timing_stage(d)
  rc <- grepl("^root cause: ", d$call_type)               # root cause calls: the effect and the role ("EFF-03 judge")
  d$who <- ifelse(nzchar(d$agent), ifelse(rc, paste(d$agent, sub("^root cause: ", "", d$call_type)), d$agent),
                  tools::toTitleCase(d$call_type))
  d$failed <- d$status %in% c("failed", "failed_billed")
  ct <- d$completion_tokens
  d$sec_per_1k <- ifelse(!is.na(ct) & ct > 0, d$latency_s / (ct / 1000), NA_real_)
  d$tok_per_s <- ifelse(!is.na(ct) & ct > 0 & d$latency_s > 0, ct / d$latency_s, NA_real_)
  rownames(d) <- NULL
  d
}
# (with no rows, ifelse() would return one NA -- and a phantom request)
.timing_start_chr <- function(d) {
  if (!nrow(d)) return(character(0))
  st <- if (is.null(d$started)) rep("", nrow(d)) else ifelse(is.na(d$started), "", d$started)
  ifelse(nzchar(st), st, d$time)
}
.timing_start <- function(d) as.POSIXct(.timing_start_chr(d), format = "%Y-%m-%d %H:%M:%OS")

#' The processes the ledger knows (last 7 days), newest first, for the chooser.
#' @return named character: label -> "context_type|context_id"
timing_contexts <- function(d) {
  d <- d[d$status != "app_cache" & !is.na(d$latency_s) & nzchar(d$context_type), , drop = FALSE]
  if (!nrow(d)) return(character(0))
  key <- paste(d$context_type, d$context_id, sep = "|")
  last <- tapply(.timing_start_chr(d), key, max)
  first_row <- d[match(names(last), key), ]
  type <- c(debate = "Debate", invention = "Invention", topic_finder = "Topic Finder", workbench = "Workbench",
            maintenance = "Key tests and other")
  tl <- ifelse(first_row$context_type %in% names(type), type[first_row$context_type], first_row$context_type)
  lab <- paste0(unname(tl),
                ifelse(nzchar(first_row$context_label), paste0(": ", substr(first_row$context_label, 1, 60)), ""),
                " (", substr(last, 6, 16), ", ", as.integer(table(key)[names(last)]), " calls)")
  o <- order(last, decreasing = TRUE)
  stats::setNames(names(last)[o], lab[o])
}

#' Plain-language summary line: calls, failures, the AI wait against the elapsed time.
timing_headline <- function(df, pause = TIMING_PAUSE_S) {
  if (!nrow(df)) return("No timed requests yet in this scope.")
  a <- timing_active(df, pause); wait <- sum(df$latency_s, na.rm = TRUE)
  sprintf("%d request%s, %d failed. Waiting on AI providers: %s of %s active%s%s.",
          nrow(df), if (nrow(df) == 1) "" else "s", sum(df$failed), .timing_dur(wait), .timing_dur(a$active),
          if (a$active > 0) sprintf(" (%d%%)", min(100L, as.integer(round(100 * wait / a$active)))) else "",
          if (a$pauses > 0) sprintf("; %d pause%s over %d min left out", a$pauses, if (a$pauses > 1) "s" else "", pause %/% 60) else "")
}
# A gap this long between one request's end and the next one's start is the user
# (reading, editing, re-planning), not the process: it does not count as active.
TIMING_PAUSE_S <- 120
#' Active time: the requests' spans merged, gaps longer than `pause` left out.
timing_active <- function(df, pause = TIMING_PAUSE_S) {
  st <- as.numeric(.timing_start(df)); en <- st + df$latency_s
  o <- order(st); st <- st[o]; en <- en[o]
  active <- 0; pauses <- 0L; s0 <- st[1]; e0 <- en[1]
  for (i in seq_along(st)[-1]) {
    if (st[i] - e0 > pause) { active <- active + (e0 - s0); pauses <- pauses + 1L; s0 <- st[i]; e0 <- en[i] }
    else e0 <- max(e0, en[i])
  }
  list(active = active + (e0 - s0), pauses = pauses)
}
.timing_dur <- function(s) if (is.na(s)) "?" else if (s < 90) sprintf("%.0f s", s) else if (s < 5400) sprintf("%.1f min", s / 60) else sprintf("%.1f h", s / 3600)

#' Bottlenecks by provider: where the waiting went, largest first.
timing_summary <- function(df) {
  if (!nrow(df)) return(data.frame())
  provs <- unique(df$provider)
  out <- do.call(rbind, lapply(provs, function(p) {
    x <- df[df$provider == p, , drop = FALSE]; s <- x$latency_s
    data.frame(Provider = p, Calls = nrow(x), Failed = sum(x$failed),
               `Median s` = round(stats::median(s), 1), `90th pct s` = round(stats::quantile(s, 0.9, names = FALSE), 1),
               `Slowest s` = round(max(s), 1), `Total wait` = .timing_dur(sum(s)),
               `Share of wait` = sprintf("%.0f%%", 100 * sum(s) / sum(df$latency_s)),
               `Output tokens/s` = if (all(is.na(x$tok_per_s))) NA_integer_ else as.integer(round(stats::median(x$tok_per_s, na.rm = TRUE))),
               Retries = as.integer(sum(pmax(0, x$attempts - 1), na.rm = TRUE)),
               .total = sum(s), check.names = FALSE, stringsAsFactors = FALSE)
  }))
  out <- out[order(out$.total, decreasing = TRUE), , drop = FALSE]
  out$.total <- NULL; rownames(out) <- NULL
  out
}

#' The slowest requests of the scope.
timing_slowest <- function(df, n = 8) {
  if (!nrow(df)) return(data.frame())
  x <- df[order(df$latency_s, decreasing = TRUE), , drop = FALSE][seq_len(min(n, nrow(df))), , drop = FALSE]
  # Output tokens: every billed output token, hidden reasoning included (of which: Reasoning)
  data.frame(Call = x$call, Stage = x$stage, `Agent / call` = x$who, Provider = paste0(x$provider, " / ", x$model),
             Seconds = round(x$latency_s, 1), `Output tokens` = as.integer(x$completion_tokens),
             Reasoning = as.integer(x$reasoning_tokens),
             Status = .timing_status(x$status), Attempts = as.integer(x$attempts), check.names = FALSE, stringsAsFactors = FALSE)
}
.timing_status <- function(s) {
  m <- c(billed = "ok", no_usage_reported = "ok (usage not reported)", failed = "FAILED", failed_billed = "FAILED, billed")
  unname(ifelse(s %in% names(m), m[s], s))
}

#' One hover text per request.
timing_hover <- function(df) {
  f <- function(v) ifelse(is.na(v), "?", format(v, big.mark = ","))
  paste0("<b>Call ", df$call, "</b> \u00b7 ", df$stage,
         ifelse(nzchar(df$who), paste0("<br>", df$who), ""),
         "<br>", df$provider, " / ", df$model,
         "<br><b>", sprintf("%.1f s", df$latency_s), "</b> \u00b7 ", f(df$prompt_tokens), " in / ", f(df$completion_tokens), " out tokens",
         ifelse(!is.na(df$reasoning_tokens) & df$reasoning_tokens > 0, paste0(" (", f(df$reasoning_tokens), " reasoning)"), ""),
         ifelse(!is.na(df$tok_per_s), sprintf(" (%.0f tokens/s)", df$tok_per_s), ""),
         "<br>", .timing_status(df$status),
         ifelse(!is.na(df$attempts) & df$attempts > 1, paste0(" \u00b7 ", df$attempts, " attempts (retried)"), ""))
}

#' The chart (plotly). y = "seconds" or "per1k" (seconds per 1,000 output
#' tokens: separates a slow provider from a long answer). by_provider: one
#' panel per provider, sharing the call axis.
timing_plot <- function(df, y = "seconds", log = FALSE, by_provider = FALSE, compact = FALSE) {
  yv <- if (identical(y, "per1k")) df$sec_per_1k else df$latency_s
  ytitle <- if (identical(y, "per1k")) "Seconds per 1,000 output tokens" else "Seconds to complete"
  base_layout <- function(p, show_bands = TRUE, ylab = ytitle) {
    bands <- if (show_bands) .timing_bands(df, compact) else list(shapes = list(), annotations = list())
    plotly::layout(p,
      xaxis = list(title = if (compact) "" else "Call (in the order made)", rangemode = "tozero", zeroline = FALSE,
                   showgrid = FALSE, tickfont = list(color = TIMING_INK_2), titlefont = list(color = TIMING_INK_2)),
      yaxis = list(title = ylab, type = if (isTRUE(log)) "log" else "linear", rangemode = "tozero",
                   gridcolor = "#ececec", zeroline = FALSE, tickfont = list(color = TIMING_INK_2), titlefont = list(color = TIMING_INK_2)),
      shapes = bands$shapes, annotations = bands$annotations, hovermode = "closest",
      legend = list(orientation = "h", x = 0, y = if (compact) -0.18 else -0.16, font = list(color = TIMING_INK)),
      margin = list(t = if (compact) 22 else 34, r = 10), paper_bgcolor = "#ffffff", plot_bgcolor = "#ffffff")
  }
  if (!nrow(df)) {
    p <- plotly::plot_ly(type = "scatter", mode = "markers")
    return(plotly::layout(base_layout(p, FALSE), annotations = list(list(text = "No timed requests yet", showarrow = FALSE,
                          xref = "paper", yref = "paper", x = 0.5, y = 0.5, font = list(color = TIMING_INK_2)))))
  }
  df$hover <- timing_hover(df); df$y <- yv
  one <- function(d, show_legend = TRUE) {
    p <- NULL
    add <- function(p, ...) if (is.null(p)) plotly::plot_ly(...) else plotly::add_trace(p, ...)
    for (pv in unique(d$provider)) {
      x <- d[d$provider == pv & !is.na(d$y), , drop = FALSE]; if (!nrow(x)) next
      s <- timing_style(pv)
      p <- add(p, data = x, x = ~call, y = ~y, type = "scatter", mode = "markers", name = pv,
                             legendgroup = pv, showlegend = show_legend, text = ~hover, hoverinfo = "text",
                             marker = list(color = s$colour, symbol = s$symbol, size = if (compact) 8 else 10,
                                           line = list(color = "#ffffff", width = 1.5)))
    }
    f <- d[d$failed & !is.na(d$y), , drop = FALSE]
    if (nrow(f)) p <- add(p, data = f, x = ~call, y = ~y, type = "scatter", mode = "markers",
                                        name = "failed request", legendgroup = "failed", showlegend = show_legend,
                                        text = ~hover, hoverinfo = "text",
                                        marker = list(color = TIMING_INK, symbol = "x-thin-open", size = if (compact) 13 else 16,
                                                      line = list(color = TIMING_INK, width = 2)))
    p %||% plotly::plot_ly(x = numeric(0), y = numeric(0), type = "scatter", mode = "markers")
  }
  if (isTRUE(by_provider) && length(unique(df$provider)) > 1) {
    panels <- lapply(unique(df$provider), function(pv) {
      d <- df[df$provider == pv, , drop = FALSE]
      plotly::layout(one(d, show_legend = FALSE),
                     yaxis = list(title = list(text = pv, font = list(size = 11, color = TIMING_INK)),
                                  type = if (isTRUE(log)) "log" else "linear", rangemode = "tozero", gridcolor = "#ececec"))
    })
    p <- plotly::subplot(panels, nrows = length(panels), shareX = TRUE, titleY = TRUE, margin = 0.02)
    bands <- .timing_bands(df, compact)                              # the same stage bands, across every panel
    return(plotly::config(plotly::layout(p, xaxis = list(title = "Call (in the order made)", range = c(0, max(df$call) + 1)),
                          shapes = bands$shapes, annotations = bands$annotations,
                          showlegend = FALSE, margin = list(t = 26, r = 10), hovermode = "closest"), displaylogo = FALSE))
  }
  plotly::config(base_layout(one(df)), displaylogo = FALSE)
}

# Light alternating bands for consecutive stages (Planning, Round 1, ...), each
# labelled at the top when it is wide enough to hold its name.
.timing_bands <- function(df, compact = FALSE) {
  if (!nrow(df)) return(list(shapes = list(), annotations = list()))
  r <- rle(df$stage); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  n <- max(df$call); shapes <- list(); ann <- list()
  for (k in seq_along(r$values)) {
    x0 <- starts[k] - 0.5; x1 <- ends[k] + 0.5
    if (k %% 2 == 0) shapes[[length(shapes) + 1]] <- list(type = "rect", xref = "x", yref = "paper", x0 = x0, x1 = x1,
                                                          y0 = 0, y1 = 1, fillcolor = "rgba(0,0,0,0.045)", line = list(width = 0), layer = "below")
    wide <- (x1 - x0) / max(n, 1) >= (if (compact) 0.09 else 0.05) || length(r$values) <= 6
    if (wide) ann[[length(ann) + 1]] <- list(text = r$values[k], x = (x0 + x1) / 2, xref = "x", y = 1, yref = "paper",
                                             yanchor = "bottom", showarrow = FALSE, font = list(size = if (compact) 10 else 11, color = TIMING_INK_2))
  }
  list(shapes = shapes, annotations = ann)
}

# ---- PDF: the chart and both tables, drawn with base graphics ------------------
# (The on-screen chart is plotly; a PDF of it would need a headless browser. This
# draws the same chart -- the same colours, shapes, failure marks and stage bands
# -- so the file needs nothing beyond R.)

#' Write the chart (page 1) and the two tables (following pages) to `file`.
#' @return the file, invisibly
timing_pdf <- function(df, file, title = "Call timings", subtitle = "", y = "seconds", log = FALSE,
                       by_provider = FALSE, slowest_n = 20, note = "") {
  opened <- tryCatch({ grDevices::cairo_pdf(file, width = 11.69, height = 8.27, onefile = TRUE); TRUE },
                     error = function(e) FALSE, warning = function(w) FALSE)
  if (!opened) grDevices::pdf(file, width = 11.69, height = 8.27, onefile = TRUE)
  on.exit(grDevices::dev.off(), add = TRUE)
  .tpdf_chart_page(df, title, subtitle, y, log, by_provider, note)
  .tpdf_table_pages(df, title, slowest_n)
  invisible(file)
}

# Title, then the process (a long topic is shortened to fit), then the summary
# line -- each fitted to the page width, never running off it.
.tpdf_header <- function(title, lines) {
  width <- graphics::par("din")[1] - 0.5
  graphics::mtext(title, side = 3, line = 3.3, adj = 0, cex = 1.35, font = 2, col = TIMING_INK, outer = TRUE)
  lines <- lines[nzchar(lines)]
  for (k in seq_along(lines))
    graphics::mtext(.tpdf_fit_in(lines[k], width, 0.85), side = 3, line = 2.05 - 1.1 * k + 0.95, adj = 0, cex = 0.85,
                    col = TIMING_INK_2, outer = TRUE)
}
.tpdf_fit_in <- function(s, width_in, cex) {
  if (graphics::strwidth(s, units = "inches", cex = cex) <= width_in) return(s)
  while (nchar(s) > 1 && graphics::strwidth(paste0(s, "..."), units = "inches", cex = cex) > width_in) s <- substr(s, 1, nchar(s) - 1)
  paste0(s, "...")
}

.tpdf_chart_page <- function(df, title, subtitle, y, log, by_provider, note = "") {
  op <- graphics::par(oma = c(0, 0.5, 5.4, 0.5), family = "sans"); on.exit(graphics::par(op), add = TRUE)
  yv <- if (identical(y, "per1k")) df$sec_per_1k else df$latency_s
  ylab <- if (identical(y, "per1k")) "Seconds per 1,000 output tokens" else "Seconds to complete"
  split <- isTRUE(by_provider) && length(unique(df$provider)) > 1
  head <- c(subtitle, paste0(if (nzchar(note)) paste0(note, "   |   ") else "", timing_headline(df),
                              if (split) paste0("   |   Height: ", tolower(ylab), if (isTRUE(log)) " (log scale)" else "") else ""))
  ok <- !is.na(yv) & (!isTRUE(log) | yv > 0)
  if (!nrow(df) || !any(ok)) {
    graphics::plot.new(); .tpdf_header(title, head)
    graphics::text(0.5, 0.5, "No timed requests in this scope.", col = TIMING_INK_2); return(invisible())
  }
  provs <- unique(df$provider)
  panels <- if (isTRUE(by_provider) && length(provs) > 1) provs else list(provs)
  layout_rows <- length(panels)
  graphics::layout(matrix(seq_len(layout_rows + 1), ncol = 1), heights = c(rep(1, layout_rows), if (layout_rows > 1) 0.35 else 0.18))
  xr <- c(0.5, max(df$call) + 0.5)
  for (k in seq_along(panels)) {
    pv <- panels[[k]]; sel <- df$provider %in% pv & ok
    last <- k == length(panels)
    graphics::par(mar = c(if (last) 3.6 else 0.6, 4.6, if (k == 1) 2.4 else 0.4, 1))
    yr <- range(yv[ok], na.rm = TRUE); yr <- if (isTRUE(log)) c(yr[1] / 1.3, yr[2] * 1.3) else c(0, yr[2] * 1.08)
    graphics::plot(NA, xlim = xr, ylim = yr, log = if (isTRUE(log)) "y" else "", xaxs = "i", axes = FALSE, ann = FALSE)
    .tpdf_bands(df, show_labels = k == 1)
    graphics::abline(h = graphics::axTicks(2), col = "#ececec", lwd = 0.8)
    graphics::axis(2, las = 1, col = NA, col.ticks = "#bbbbbb", col.axis = TIMING_INK_2, cex.axis = 0.8)
    if (last) {
      graphics::axis(1, col = "#bbbbbb", col.axis = TIMING_INK_2, cex.axis = 0.8)
      graphics::mtext("Call (in the order made)", side = 1, line = 2.3, cex = 0.8, col = TIMING_INK_2)
    }
    graphics::mtext(if (length(panels) > 1) pv else ylab, side = 2, line = 3.2, cex = if (length(panels) > 1) 0.75 else 0.85,
                    col = TIMING_INK)
    d <- df[sel, , drop = FALSE]; v <- yv[sel]
    for (i in seq_len(nrow(d))) .tpdf_marker(d$call[i], v[i], timing_style(d$provider[i]))
    f <- which(d$failed); for (i in f) .tpdf_x(d$call[i], v[i])
  }
  # the legend: each provider's colour and shape, and the failure mark
  graphics::par(mar = c(0, 4.6, 0, 1)); graphics::plot.new()
  labs <- c(provs, if (any(df$failed)) "failed request"); n <- length(labs)
  xs <- seq(0, by = 1 / max(n, 6), length.out = n)
  for (i in seq_len(n)) {
    if (labs[i] == "failed request") .tpdf_x(xs[i] + 0.012, 0.5) else .tpdf_marker(xs[i] + 0.012, 0.5, timing_style(labs[i]))
    graphics::text(xs[i] + 0.03, 0.5, labs[i], adj = 0, cex = 0.8, col = TIMING_INK)
  }
  .tpdf_header(title, head)
  invisible()
}

.tpdf_bands <- function(df, show_labels = TRUE) {
  r <- rle(df$stage); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  u <- graphics::par("usr"); ylo <- if (graphics::par("ylog")) 10^u[3] else u[3]; yhi <- if (graphics::par("ylog")) 10^u[4] else u[4]
  for (k in seq_along(r$values)) {
    x0 <- starts[k] - 0.5; x1 <- ends[k] + 0.5
    if (k %% 2 == 0) graphics::rect(x0, ylo, x1, yhi, col = "#f2f2f2", border = NA)
    if (!show_labels) next
    # a label wider than its band (a one-call stage) goes on a second line, clear of its neighbours'
    fits <- graphics::strwidth(r$values[k], cex = 0.7) < (x1 - x0) * 0.98
    graphics::text((x0 + x1) / 2, yhi, r$values[k], pos = 3, offset = if (fits) 0.25 else 1.05, cex = 0.7,
                   col = TIMING_INK_2, xpd = TRUE)
  }
}

# A marker drawn as a polygon, so every plotly shape has the same form in the PDF.
.tpdf_marker <- function(x, y, style, size = 0.055) {
  cx <- graphics::grconvertX(x, "user", "inches"); cy <- graphics::grconvertY(y, "user", "inches")
  poly <- function(px, py, fill = TRUE)
    graphics::polygon(graphics::grconvertX(cx + px * size, "inches", "user"), graphics::grconvertY(cy + py * size, "inches", "user"),
                      col = if (fill) style$colour else NA, border = if (fill) "#ffffff" else style$colour, lwd = if (fill) 0.8 else 1.4)
  seg <- function(px, py) graphics::segments(graphics::grconvertX(cx + px[c(TRUE, FALSE)] * size, "inches", "user"),
                                             graphics::grconvertY(cy + py[c(TRUE, FALSE)] * size, "inches", "user"),
                                             graphics::grconvertX(cx + px[c(FALSE, TRUE)] * size, "inches", "user"),
                                             graphics::grconvertY(cy + py[c(FALSE, TRUE)] * size, "inches", "user"),
                                             col = style$colour, lwd = 1.6)
  ngon <- function(n, rot = pi / 2, r = 1) { a <- rot + 2 * pi * (0:(n - 1)) / n; list(x = r * cos(a), y = r * sin(a)) }
  star <- function(n, rot = pi / 2) { a <- rot + pi * (0:(2 * n - 1)) / n; r <- rep(c(1.15, 0.48), n); list(x = r * cos(a), y = r * sin(a)) }
  s <- switch(style$symbol,
    circle = ngon(28), `circle-open` = ngon(28), square = ngon(4, pi / 4, 1.15), `square-open` = ngon(4, pi / 4, 1.15),
    `triangle-up` = ngon(3, pi / 2, 1.2), `triangle-down` = ngon(3, -pi / 2, 1.2), diamond = ngon(4, pi / 2, 1.2),
    star = star(5), `star-triangle-up` = star(3), pentagon = ngon(5, pi / 2, 1.1), hexagon = ngon(6, 0, 1.05), NULL)
  if (!is.null(s)) return(poly(s$x, s$y, fill = !grepl("-open$", style$symbol)))
  if (identical(style$symbol, "cross")) return(seg(c(-1, 1, 0, 0), c(0, 0, -1, 1)))
  seg(c(-1, 1, 0, 0, -0.7, 0.7, -0.7, 0.7), c(0, 0, -1, 1, -0.7, 0.7, 0.7, -0.7))      # asterisk
}
.tpdf_x <- function(x, y, size = 0.085) {
  cx <- graphics::grconvertX(x, "user", "inches"); cy <- graphics::grconvertY(y, "user", "inches")
  gx <- function(v) graphics::grconvertX(cx + v * size, "inches", "user"); gy <- function(v) graphics::grconvertY(cy + v * size, "inches", "user")
  graphics::segments(gx(c(-1, -1)), gy(c(-1, 1)), gx(c(1, 1)), gy(c(1, -1)), col = TIMING_INK, lwd = 2)
}

# The tables, as ruled text, continued over as many pages as they need.
.tpdf_table_pages <- function(df, title, slowest_n) {
  blocks <- list(list(h = "Where the waiting went, by provider (largest first)", d = timing_summary(df)),
                 list(h = sprintf("Slowest requests (up to %d)", slowest_n), d = timing_slowest(df, slowest_n)))
  new_page <- function() {
    graphics::par(mar = c(0, 0, 0, 0), oma = c(0, 0, 0, 0)); graphics::plot.new()
    graphics::plot.window(c(0, 1), c(0, 1))
    graphics::text(0.04, 0.965, paste0(title, " -- tables"), adj = 0, font = 2, cex = 1.1, col = TIMING_INK)
    0.92
  }
  ytop <- new_page(); lh <- 0.025
  for (b in blocks) {
    d <- b$d
    if (!nrow(d)) next
    d[] <- lapply(d, function(v) { v <- ifelse(is.na(v), "", if (is.numeric(v)) format(v, big.mark = ",", trim = TRUE) else as.character(v)); v })
    if (ytop < 0.2) ytop <- new_page()
    graphics::text(0.04, ytop, b$h, adj = 0, font = 2, cex = 0.9, col = TIMING_INK); ytop <- ytop - lh * 1.3
    cex <- 0.72
    w <- vapply(names(d), function(nm) max(graphics::strwidth(c(nm, d[[nm]]), cex = cex)), 0) + 0.018
    if (sum(w) > 0.92) w <- w * 0.92 / sum(w)
    xs <- 0.04 + c(0, cumsum(w))[seq_along(w)]
    header <- function(y) { graphics::text(xs, y, names(d), adj = 0, font = 2, cex = cex, col = TIMING_INK)
                            graphics::segments(0.04, y - lh / 2, 0.04 + sum(w), y - lh / 2, col = "#bbbbbb") }
    header(ytop); ytop <- ytop - lh
    for (i in seq_len(nrow(d))) {
      if (ytop < 0.05) { ytop <- new_page(); header(ytop); ytop <- ytop - lh }
      if (i %% 2 == 0) graphics::rect(0.04, ytop - lh / 2, 0.04 + sum(w), ytop + lh / 2, col = "#f6f6f6", border = NA)
      txt <- vapply(seq_along(w), function(j) .tpdf_fit(d[[j]][i], w[j] - 0.01, cex), "")
      graphics::text(xs, ytop, txt, adj = 0, cex = cex, col = TIMING_INK)
      ytop <- ytop - lh
    }
    ytop <- ytop - lh
  }
}
.tpdf_fit <- function(s, width, cex) {
  if (graphics::strwidth(s, cex = cex) <= width) return(s)
  while (nchar(s) > 1 && graphics::strwidth(paste0(s, "..."), cex = cex) > width) s <- substr(s, 1, nchar(s) - 1)
  paste0(s, "...")
}
