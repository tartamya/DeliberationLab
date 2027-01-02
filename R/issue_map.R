# =============================================================================
# issue_map.R -- the DEPENDENCY MAP of a decision problem.
# -----------------------------------------------------------------------------
# Topic Finder's list mode returns flat, independent issues. A real decision
# problem is a structure: some questions must be settled before others can be
# decided, and many of those prerequisites are FACTUAL questions the list mode
# deliberately excludes (they are not "debatable"). The map adds them:
#
#   top issues  (I1..In)   the debatable issues from extract_issues()
#   prerequisites (S1..Sk) questions that must be answered first -- each
#                          informs one or more top issues
#   dependencies           issue A should be settled before issue B
#
# Every node is classified by KIND, and the kind chooses how heavy a debate it
# needs: a factual prerequisite needs an evidence check, not a four-round
# adversarial panel. The resolution order (topological, leaves first) is what
# the workbench (R/workbench.R) runs bottom-up.
#
# Pure functions: no reactivity. server/06_topic_finder.R wires them into the tab.
# =============================================================================

MAP_KINDS <- c("factual", "causal", "value", "forecast", "design")
MAP_MAX_TOP <- 10L          # top issues in a map: a map of 20 x 3 is unreadable
MAP_SUBS_PER_ISSUE <- 3L

# The default structure for a PREREQUISITE question, by kind. Chosen from each
# mode's own suited_to description (config/debate_modes.json); the moderator is
# the mode's recommended one. Run through validate_structure(), so it always
# respects the app's coherence rules and current configuration.
MAP_KIND_STRUCTURE <- list(
  factual  = list(panel = "free", mode = "Scientific Conference", objective = "Truth Seeking", rounds = 2L,
                  why = "A factual prerequisite: an evidence check across competing readings, not a full adversarial debate. Seat a retrieval-capable Source Auditor (Perplexity)."),
  causal   = list(panel = "five_role", mode = "Adversarial Scrutiny", objective = "Truth Seeking", rounds = 3L,
                  why = "A causal claim must survive structured attack before anything is built on it."),
  forecast = list(panel = "free", mode = "Delphi", objective = "Truth Seeking", rounds = 3L,
                  why = "A forecast under genuine uncertainty: independent estimates first, then the honest range."),
  value    = list(panel = "free", mode = "Consensus Workshop", objective = "Consensus", rounds = 3L,
                  why = "A value question: map which values conflict rather than force a false agreement."),
  design   = list(panel = "free", mode = "Round Table", objective = "Brainstorming", rounds = 3L,
                  why = "A design question: generate the space of options before judging them."))

.norm_kind <- function(x) {
  k <- tolower(gsub("[^A-Za-z]", "", as.character(x %||% "")[1]))
  if (k %in% MAP_KINDS) k else ""
}

#' The structure a prerequisite of this kind gets (validated against config).
kind_structure <- function(kind, cfg) {
  spec <- MAP_KIND_STRUCTURE[[kind]] %||% MAP_KIND_STRUCTURE$factual
  mcfg <- cfg_find(cfg$debate_modes, spec$mode)
  s <- validate_structure(list(panel = spec$panel, mode = spec$mode,
                               moderator = mcfg$recommended_moderator %||% "Neutral",
                               objective = spec$objective, rounds = spec$rounds,
                               rationale = spec$why), cfg)
  s$structure_source <- "by kind"
  s
}

.ints <- function(x) {
  v <- suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(unlist(x %||% integer(0))))))
  unique(v[!is.na(v)])
}

# Comma string <-> integer vector, so `informs` survives a JSON round trip.
informs_of <- function(s) .ints(strsplit(as.character(s %||% ""), ",", fixed = TRUE)[[1]])

#' Normalise the model's map reply against the issues it was given.
#'
#' Prerequisites with no valid issue to inform are dropped; duplicates (same
#' question, ignoring case and punctuation) are merged; dependencies are kept
#' only between real, distinct issues, and any cycle is broken -- a resolution
#' order must exist -- with each dropped link recorded in `notes`.
#'
#' @return list(issues (+kind), subs, deps, order, level, notes)
normalize_map <- function(parsed, issues, doc_text = "", cfg = NULL) {
  n <- nrow(issues)
  notes <- character(0)
  p <- if (is.list(parsed)) parsed else list()
  as_items <- function(x) if (is.data.frame(x)) lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE])) else (x %||% list())
  s1 <- function(x) { v <- trimws(as.character(unlist(x %||% ""))); if (length(v)) paste(v, collapse = " ") else "" }

  # -- kinds of the top issues
  kinds <- rep("", n)
  for (k in as_items(p$issue_kinds)) {
    if (!is.list(k)) next
    i <- .ints(k$issue)[1]
    if (!is.na(i) && i >= 1 && i <= n) kinds[i] <- .norm_kind(k$kind)
  }
  issues$kind <- kinds
  issues$id <- paste0("I", seq_len(n))

  # -- prerequisites
  pre <- list()
  for (it in as_items(p$prerequisites %||% p$subquestions)) {
    if (!is.list(it)) next
    q <- s1(it$question); if (!nzchar(q)) next
    inf <- .ints(it$informs %||% it$issues); inf <- inf[inf >= 1 & inf <= n]
    if (!length(inf)) next
    key <- .norm_for_match(q)
    hit <- which(vapply(pre, function(x) identical(x$key, key), logical(1)))
    if (length(hit)) { pre[[hit[1]]]$informs <- sort(unique(c(pre[[hit[1]]]$informs, inf))); next }
    kd <- .norm_kind(it$kind)
    if (!nzchar(kd)) { kd <- "factual"; notes <- c(notes, paste0("an unclassified prerequisite was treated as factual: ", substr(q, 1, 60))) }
    pre[[length(pre) + 1]] <- list(key = key, question = q, kind = kd, why = s1(it$why),
                                   quote = s1(it$quote), informs = sort(inf))
  }
  # at most MAP_SUBS_PER_ISSUE prerequisites per issue (counted on the first issue each informs)
  per <- integer(n); keep <- logical(length(pre))
  for (j in seq_along(pre)) { f <- pre[[j]]$informs[1]; if (per[f] < MAP_SUBS_PER_ISSUE) { per[f] <- per[f] + 1L; keep[j] <- TRUE } }
  pre <- pre[keep]
  subs <- if (length(pre)) data.frame(
    id = paste0("S", seq_along(pre)),
    question = vapply(pre, function(x) x$question, ""), kind = vapply(pre, function(x) x$kind, ""),
    why = vapply(pre, function(x) x$why, ""), quote = vapply(pre, function(x) x$quote, ""),
    informs = vapply(pre, function(x) paste(x$informs, collapse = ","), ""),
    stringsAsFactors = FALSE) else
    data.frame(id = character(0), question = character(0), kind = character(0), why = character(0),
               quote = character(0), informs = character(0), stringsAsFactors = FALSE)
  subs$quote_found <- vapply(subs$quote, function(q) nzchar(q) && quote_in_document(q, doc_text), logical(1))

  # -- issue-to-issue dependencies: `before` must be settled before `after`
  dl <- list()
  for (d in as_items(p$dependencies)) {
    if (!is.list(d)) next
    a <- .ints(d$before %||% d$from)[1]; b <- .ints(d$after %||% d$to)[1]
    if (is.na(a) || is.na(b) || a == b || a < 1 || b < 1 || a > n || b > n) next
    if (any(vapply(dl, function(x) x$before == a && x$after == b, logical(1)))) next
    dl[[length(dl) + 1]] <- list(before = a, after = b, why = s1(d$why))
  }
  # Break cycles: while Kahn's algorithm cannot order every issue, drop the
  # most recently listed dependency that lies inside the unordered remainder.
  repeat {
    ord <- .topo_issues(n, dl, issues$rank)
    if (length(ord) == n) break
    rest <- setdiff(seq_len(n), ord)
    cyc <- which(vapply(dl, function(x) x$before %in% rest && x$after %in% rest, logical(1)))
    drop <- max(cyc)
    notes <- c(notes, sprintf("circular dependency broken: dropped 'I%d before I%d'", dl[[drop]]$before, dl[[drop]]$after))
    dl <- dl[-drop]
  }
  deps <- if (length(dl)) data.frame(before = paste0("I", vapply(dl, function(x) x$before, 1L)),
                                     after = paste0("I", vapply(dl, function(x) x$after, 1L)),
                                     why = vapply(dl, function(x) x$why, ""), stringsAsFactors = FALSE) else
    data.frame(before = character(0), after = character(0), why = character(0), stringsAsFactors = FALSE)

  # -- resolution order: for each issue in dependency order, its prerequisites
  # not yet listed, then the issue itself
  order <- character(0)
  for (i in ord) {
    mine <- subs$id[vapply(subs$informs, function(s) i %in% informs_of(s), logical(1))]
    order <- c(order, setdiff(mine, order), paste0("I", i))
  }
  # -- layout levels: prerequisites 0; an issue sits one above its highest predecessor issue
  lvl <- setNames(rep(1L, n), paste0("I", seq_len(n)))
  for (i in ord) for (x in dl) if (x$after == i) lvl[paste0("I", i)] <- max(lvl[paste0("I", i)], lvl[paste0("I", x$before)] + 1L)
  level <- c(setNames(rep(0L, nrow(subs)), subs$id), lvl)

  # -- structures for prerequisites, by kind
  if (!is.null(cfg) && nrow(subs) > 0) {
    st <- lapply(subs$kind, kind_structure, cfg = cfg)
    for (col in .STRUCTURE_COLS) {
      v <- lapply(st, function(s) s[[col]])
      subs[[col]] <- if (col == "rounds") as.integer(unlist(v)) else as.character(unlist(v))
    }
  }
  list(issues = issues, subs = subs, deps = deps, order = order, level = level, notes = notes)
}

# Kahn's algorithm over issue dependencies; ties broken by rank. Returns the
# issue indices it could order (fewer than n means a cycle remains).
.topo_issues <- function(n, dl, rank = seq_len(n)) {
  indeg <- integer(n)
  for (x in dl) indeg[x$after] <- indeg[x$after] + 1L
  done <- integer(0); avail <- which(indeg == 0)
  while (length(avail)) {
    i <- avail[order(rank[avail])][1]
    done <- c(done, i); avail <- setdiff(avail, i)
    for (x in dl) if (x$before == i) { indeg[x$after] <- indeg[x$after] - 1L; if (indeg[x$after] == 0) avail <- c(avail, x$after) }
  }
  done
}

#' One call: classify the issues, find their prerequisites and dependencies.
#' @return list(ok, map, error, usage, model, provider, cached, failovers)
extract_map <- function(cfg, doc_text, doc_name, issues, provider_id, api_key, language = "",
                        fallbacks = list(), use_cache = FALSE, model = NULL,
                        max_chars = TOPIC_DOC_MAX_CHARS, prompt_text = NULL) {
  if (is.null(issues) || nrow(issues) == 0) return(list(ok = FALSE, error = "no issues to map"))
  # prompt_text (Deep Read): the sections the issues came from, sent instead of
  # samples of the whole document. Quotes are still checked against doc_text.
  ex <- prepare_document_excerpt(if (!is.null(prompt_text) && nzchar(prompt_text)) prompt_text else doc_text, max_chars)
  msgs <- build_map_messages(ex$text, doc_name, issues, language = language, truncated = ex$truncated)
  r <- llm_json(cfg, provider_id, msgs, api_key, max_tokens = META_MAX_TOKENS, temperature = 0.2,
                use_cache = use_cache, fallbacks = fallbacks,
                model = if (!is.null(model) && nzchar(model)) model else NULL)
  meta <- list(usage = r$usage, model = r$model, provider = r$provider, cached = r$cached, failovers = r$failovers)
  if (is.null(r$parsed))
    return(c(list(ok = FALSE, map = NULL, error = r$error %||% "the model returned no parseable map"), meta))
  m <- normalize_map(r$parsed, issues, doc_text, cfg)
  c(list(ok = TRUE, map = m, error = NULL), meta)
}

# ---- drawing -----------------------------------------------------------------

MAP_KIND_COLOURS <- c(factual = "#4E79A7", causal = "#E15759", value = "#F28E2B",
                      forecast = "#76B7B2", design = "#59A14F")
.kind_col <- function(k) ifelse(k %in% names(MAP_KIND_COLOURS), MAP_KIND_COLOURS[k], "#9AA5B1")

#' All map edges: prerequisite -> issue ("informs"), issue -> issue ("before").
map_edges <- function(m) {
  e1 <- if (nrow(m$subs)) do.call(rbind, lapply(seq_len(nrow(m$subs)), function(j)
    data.frame(from = m$subs$id[j], to = paste0("I", informs_of(m$subs$informs[j])),
               relation = "informs", stringsAsFactors = FALSE))) else NULL
  e2 <- if (nrow(m$deps)) data.frame(from = m$deps$before, to = m$deps$after, relation = "before",
                                     stringsAsFactors = FALSE) else NULL
  out <- rbind(e1, e2)
  if (is.null(out)) data.frame(from = character(0), to = character(0), relation = character(0)) else out
}

.wrap <- function(x, w = 22) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")

#' Interactive map for the Topic Finder tab (visNetwork, bottom-up layout).
map_visnetwork <- function(m, status = NULL) {
  # status (workbench): named vector id -> settled/contested/... colours nodes by
  # verdict instead of kind.
  iss <- m$issues; subs <- m$subs
  colour <- function(ids, kinds) if (is.null(status)) .kind_col(kinds) else
    unname(WB_STATUS_COLOURS[ifelse(status[ids] %in% names(WB_STATUS_COLOURS), status[ids], "pending")])
  fcol <- function(ids) if (is.null(status)) "white" else ifelse(status[ids] %in% c("pending", "skipped"), "#16213E", "white")
  tip <- function(ids) if (is.null(status)) "" else paste0("<br><i>", status[ids], "</i>")
  nodes <- rbind(
    data.frame(id = iss$id, label = .wrap(paste0(iss$id, ": ", ifelse(nzchar(iss$title), iss$title, iss$proposition))),
               title = paste0("<b>", iss$id, "</b> (", ifelse(nzchar(iss$kind), iss$kind, "unclassified"), ")<br>",
                              htmltools::htmlEscape(iss$proposition), tip(iss$id)),
               shape = "box", level = unname(m$level[iss$id]), color = colour(iss$id, iss$kind),
               font.color = fcol(iss$id), borderWidth = 3, stringsAsFactors = FALSE),
    if (nrow(subs)) data.frame(id = subs$id, label = .wrap(paste0(subs$id, ": ", substr(subs$question, 1, 70)), 20),
               title = paste0("<b>", subs$id, "</b> (", subs$kind, ")<br>", htmltools::htmlEscape(subs$question), tip(subs$id)),
               shape = "ellipse", level = 0L, color = colour(subs$id, subs$kind),
               font.color = fcol(subs$id), borderWidth = 1, stringsAsFactors = FALSE))
  ed <- map_edges(m)
  edges <- data.frame(from = ed$from, to = ed$to, arrows = "to",
                      dashes = ed$relation == "informs", color = ifelse(ed$relation == "before", "#16213E", "#97A0AF"),
                      width = ifelse(ed$relation == "before", 2.5, 1), stringsAsFactors = FALSE)
  visNetwork::visNetwork(nodes, edges) |>
    visNetwork::visHierarchicalLayout(direction = "DU", levelSeparation = 130, nodeSpacing = 170,
                                      sortMethod = "directed") |>
    visNetwork::visOptions(highlightNearest = list(enabled = TRUE, degree = 1)) |>
    visNetwork::visInteraction(navigationButtons = TRUE) |>
    visNetwork::visPhysics(enabled = FALSE)
}

#' Static PNG of the map for the PDF report (igraph; no browser needed).
map_to_png <- function(m, file, width = 1700, height = 1100, status = NULL) {
  if (is.null(m) || nrow(m$issues) == 0 || !requireNamespace("igraph", quietly = TRUE)) return(NULL)
  ok <- tryCatch({
    ids <- c(m$issues$id, m$subs$id)
    ed <- map_edges(m)
    g <- igraph::graph_from_data_frame(ed[, c("from", "to")], vertices = data.frame(name = ids), directed = TRUE)
    lv <- m$level[igraph::V(g)$name]
    lay <- igraph::layout_with_sugiyama(g, layers = max(lv) - lv + 1L)$layout   # leaves at the bottom
    kinds <- c(m$issues$kind, m$subs$kind)[match(igraph::V(g)$name, ids)]
    is_issue <- igraph::V(g)$name %in% m$issues$id
    grDevices::png(file, width = width, height = height, res = 130)
    tryCatch({
      old <- graphics::par(mar = c(0.5, 0.5, 0.5, 0.5)); on.exit(graphics::par(old), add = TRUE)
      igraph::plot.igraph(g, layout = lay,
        vertex.shape = ifelse(is_issue, "rectangle", "circle"),
        vertex.size = ifelse(is_issue, 15, 9), vertex.size2 = ifelse(is_issue, 8, 9),
        vertex.color = if (is.null(status)) .kind_col(kinds) else
          unname(WB_STATUS_COLOURS[ifelse(status[igraph::V(g)$name] %in% names(WB_STATUS_COLOURS), status[igraph::V(g)$name], "pending")]),
        vertex.frame.color = ifelse(is_issue, "#16213E", "#9AA5B1"),
        vertex.label.color = if (is.null(status)) "white" else
          ifelse(status[igraph::V(g)$name] %in% c("pending", "skipped"), "#16213E", "white"),
        vertex.label = igraph::V(g)$name, vertex.label.cex = 0.9,
        vertex.label.family = "sans", vertex.label.font = 2,
        edge.arrow.size = 0.45,
        edge.color = ifelse(ed$relation == "before", "#16213E", "#97A0AF"),
        edge.lty = ifelse(ed$relation == "informs", 2, 1),
        edge.width = ifelse(ed$relation == "before", 2.2, 1.1))
      if (is.null(status)) graphics::legend("topleft", legend = names(MAP_KIND_COLOURS), fill = MAP_KIND_COLOURS,
                                            border = NA, bty = "n", cex = 0.85, title = "Kind")
      else graphics::legend("topleft", legend = c(WB_STATUSES, "failed", "not run"),
                            fill = unname(WB_STATUS_COLOURS[c(WB_STATUSES, "failed", "pending")]),
                            border = "#9AA5B1", bty = "n", cex = 0.85, title = "Verdict")
    }, finally = grDevices::dev.off())
    TRUE
  }, error = function(e) FALSE)
  if (isTRUE(ok) && file.exists(file) && file.info(file)$size > 2000) file else NULL
}

#' Resolution order as a table: what to settle first, with its structure.
map_order_table <- function(m) {
  rows <- lapply(seq_along(m$order), function(k) {
    id <- m$order[k]
    if (startsWith(id, "S")) {
      x <- m$subs[m$subs$id == id, ]
      data.frame(Step = k, Node = id, Question = x$question, Kind = x$kind,
                 Informs = paste0("I", informs_of(x$informs), collapse = ", "),
                 Structure = if (!is.null(x$mode)) paste0(x$mode, ", ", x$rounds, " rounds") else "",
                 stringsAsFactors = FALSE)
    } else {
      x <- m$issues[m$issues$id == id, ]
      after <- m$deps$after[m$deps$before == id]
      data.frame(Step = k, Node = id, Question = x$proposition, Kind = ifelse(nzchar(x$kind), x$kind, "-"),
                 Informs = if (length(after)) paste0("before ", paste(after, collapse = ", ")) else "",
                 Structure = if (!is.null(x$mode) && nzchar(x$mode %||% "")) paste0(x$mode, ", ", x$rounds, " rounds") else "",
                 stringsAsFactors = FALSE)
    }
  })
  do.call(rbind, rows)
}

# ---- persistence -------------------------------------------------------------

#' Maps are kept next to the topic bank (topics/maps/), so the workbench can
#' run them later and resume. Same privacy as the bank: git-ignored, excluded
#' from the portable build.
map_dir <- function(app_dir = getwd()) file.path(dirname(topic_bank_file(app_dir)), "maps")

save_issue_map <- function(m, info, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(dir, paste0(report_stamp(), "__", report_slug(info$doc_name %||% "map", 40), ".json"))
  i <- 2L; base <- sub("[.]json$", "", path)
  while (file.exists(path)) { path <- paste0(base, "_", i, ".json"); i <- i + 1L }
  obj <- list(saved_at = format(Sys.time(), "%Y-%m-%d %H:%M"), source = info$doc_name %||% "",
              provider = info$provider %||% "", model = info$model %||% "",
              issues = m$issues, subs = m$subs, deps = m$deps, order = m$order,
              level = as.list(m$level), notes = m$notes)
  writeLines(jsonlite::toJSON(obj, auto_unbox = TRUE, pretty = TRUE, na = "null", null = "null"), path, useBytes = TRUE)
  path
}

load_issue_map <- function(path) {
  x <- tryCatch(jsonlite::fromJSON(path, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (is.null(x) || !is.data.frame(x$issues)) return(NULL)
  df0 <- function(d) if (is.data.frame(d)) d else data.frame()
  subs <- df0(x$subs); deps <- df0(x$deps)
  if (!nrow(deps)) deps <- data.frame(before = character(0), after = character(0), why = character(0), stringsAsFactors = FALSE)
  lv <- unlist(x$level); lv <- setNames(as.integer(lv), names(lv))
  list(issues = x$issues, subs = subs, deps = deps, order = as.character(unlist(x$order)), level = lv,
       notes = as.character(unlist(x$notes)), source = x$source %||% "", saved_at = x$saved_at %||% "",
       provider = x$provider %||% "", model = x$model %||% "", path = path)
}

list_issue_maps <- function(dir) {
  f <- list.files(dir, pattern = "[.]json$", full.names = TRUE)
  if (!length(f)) return(data.frame(path = character(0), label = character(0), stringsAsFactors = FALSE))
  f <- sort(f, decreasing = TRUE)
  data.frame(path = f, label = basename(f), stringsAsFactors = FALSE)
}

# ---- report section ----------------------------------------------------------

#' HTML for the map part of the PDF report: picture, resolution order, and
#' each prerequisite with its reason and structure.
map_report_html <- function(m, map_png = NULL) {
  h <- htmltools::tags
  img <- if (!is.null(map_png) && file.exists(map_png))
    h$div(class = "kg-landscape", h$h2("Dependency map"),
          h$img(src = paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(map_png, "raw", file.info(map_png)$size))),
                alt = "Dependency map"),
          h$div(class = "cap", "Rectangles: the debatable issues (I). Circles: prerequisite questions (S), colour = kind. ",
                "Dashed arrows: a prerequisite informs an issue. Solid dark arrows: one issue should be settled before another."))
  ot <- map_order_table(m)
  order_tbl <- h$table(class = "dm",
    h$tr(h$th(style = "width:6%;", "Step"), h$th(style = "width:7%;", "Node"), h$th(style = "width:47%;", "Question"),
         h$th(style = "width:10%;", "Kind"), h$th(style = "width:12%;", "Informs"), h$th(style = "width:18%;", "Structure")),
    lapply(seq_len(nrow(ot)), function(k) h$tr(lapply(ot[k, ], function(v) h$td(as.character(v))))))
  subs <- m$subs
  pre <- if (nrow(subs)) lapply(seq_len(nrow(subs)), function(j) {
    x <- subs[j, ]
    h$div(class = "info-card",
      h$h5(paste0(x$id, " (", x$kind, ") — informs ", paste0("I", informs_of(x$informs), collapse = ", "))),
      h$p(h$b(x$question)),
      if (nzchar(x$why)) h$p(x$why),
      if (nzchar(x$quote)) h$p(class = "text-muted", h$em(paste0("“", x$quote, "”")),
                               if (isTRUE(x$quote_found)) " (found in the document)" else " (NOT found in the document)"),
      if (!is.null(x$mode)) h$p(class = "text-muted", h$b("Structure: "), structure_label(x)))
  })
  htmltools::tagList(
    img,
    h$h2(class = if (is.null(img)) "newpage" else NULL, "Resolution order"),
    h$p("Settle the questions in this order: each issue's prerequisites first, and an issue only after the issues it depends on. ",
        "This is the order the workbench runs."),
    order_tbl,
    if (length(m$notes)) h$p(class = "text-muted", h$b("Adjusted by the app: "), paste(m$notes, collapse = "; ")),
    if (nrow(subs)) h$h2("Prerequisite questions"), pre)
}

map_report_text <- function(m) {
  ot <- map_order_table(m)
  c("RESOLUTION ORDER",
    sprintf("%2d. %-4s [%s] %s%s", ot$Step, ot$Node, ot$Kind, ot$Question,
            ifelse(nzchar(ot$Informs), paste0("  (", ot$Informs, ")"), "")), "")
}
