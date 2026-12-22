# =============================================================================
# corpus_graph.R -- one knowledge graph across every saved debate
# -----------------------------------------------------------------------------
# Each debate already carries its own claim/evidence graph (knowledge_graph.R),
# but nothing links them. This tool reads every saved debate --
#   sessions/*.rds                 (full saved state)
#   reports/*/debate-data.json     (auto-saved report bundles)
# -- merges their graphs into one corpus, attributes each claim to the agent
# (and so the model) that most likely made it, and writes:
#
#   reports/_corpus/CORPUS_REPORT.md       plain-language summary
#   reports/_corpus/model_network.html     models as nodes; edges = how their
#                                          claims supported / contradicted
#                                          each other's
#   reports/_corpus/corpus_nodes.csv       every claim, with debate + model
#   reports/_corpus/corpus_edges.csv       every relation, with both models
#   reports/_corpus/model_scorecard.csv    per-model support/contradiction
#   reports/_corpus/model_interactions.csv model x model relation counts
#   reports/_corpus/unchallenged_claims.csv claims nothing ever linked to
#   reports/_corpus/topic_reruns.csv       topics debated more than once
#
# READ-ONLY on sessions/ and reports/ -- it only writes into reports/_corpus/.
# No API calls.
#
# ATTRIBUTION IS INFERRED. The moderator's nodes do not record who made them.
# Each node is matched to the turn in its round whose text shares the most of
# the node label's words; weak or tied matches stay "unattributed". The score
# is kept in corpus_nodes.csv so the inference can be audited.
#
#   Rscript --vanilla tools/corpus_graph.R            (from the app folder)
# =============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

ATTR_MIN_SCORE  <- 0.5   # share of a label's words that must appear in the turn
ATTR_MIN_MARGIN <- 0.1   # lead over the runner-up turn, else "unattributed"
CONTRA_RELS     <- c("Contradicts", "Rejects")
SUPPORT_RELS    <- c("Supports")
REFINE_RELS     <- c("Extends", "Refines")

# ---- loading -----------------------------------------------------------------

# Normalise one debate (from either source) to a common shape, or NULL if it
# has no usable history.
normalise_debate <- function(x, id, source) {
  hist <- x$history %||% list()
  if (is.data.frame(hist)) hist <- lapply(seq_len(nrow(hist)), function(i) as.list(hist[i, , drop = FALSE]))
  if (length(hist) == 0) return(NULL)
  turns <- do.call(rbind, lapply(hist, function(h) data.frame(
    round    = as.integer(h$round %||% NA),
    agent    = as.character(h$agent %||% NA),
    agent_id = as.character(h$agent_id %||% NA),
    provider = as.character(h$provider %||% NA),
    model    = as.character(h$model %||% NA),
    ok       = !isFALSE(h$ok),
    confidence = suppressWarnings(as.numeric(h$confidence %||% NA)),
    text     = paste(as.character(h$text %||% ""), collapse = " "),
    stringsAsFactors = FALSE)))
  kg <- x$kg %||% x$knowledge_graph %||% list()
  as_df <- function(v, cols) {
    if (is.data.frame(v) && nrow(v) > 0) return(v[, intersect(cols, names(v)), drop = FALSE])
    if (is.list(v) && length(v) > 0) return(do.call(rbind, lapply(v, function(r)
      as.data.frame(lapply(r[cols], function(z) z %||% NA), stringsAsFactors = FALSE))))
    stats::setNames(data.frame(matrix(nrow = 0, ncol = length(cols))), cols)
  }
  nodes <- as_df(kg$nodes, c("id", "label", "type", "round"))
  edges <- as_df(kg$edges, c("from", "to", "relation", "round"))
  list(id = id, source = source, topic = as.character(x$topic %||% ""),
       saved_at = substr(as.character(x$saved_at %||% NA), 1, 16), turns = turns,
       nodes = nodes, edges = edges)
}

load_corpus <- function(app_dir) {
  out <- list()
  for (p in list.files(file.path(app_dir, "sessions"), "[.]rds$", full.names = TRUE)) {
    x <- tryCatch(readRDS(p), error = function(e) NULL)
    d <- if (!is.null(x)) normalise_debate(x, sub("[.]rds$", "", basename(p)), "session") else NULL
    if (!is.null(d)) out[[length(out) + 1]] <- d
  }
  for (p in list.files(file.path(app_dir, "reports"), "^debate-data[.]json$",
                       full.names = TRUE, recursive = TRUE)) {
    if (grepl("_corpus", p, fixed = TRUE)) next
    x <- tryCatch(jsonlite::fromJSON(p, simplifyVector = FALSE), error = function(e) NULL)
    d <- if (!is.null(x)) normalise_debate(x, basename(dirname(p)), "report") else NULL
    if (!is.null(d)) out[[length(out) + 1]] <- d
  }
  dedupe_debates(out)
}

# The same debate can be stored twice: a report bundle plus a saved session, or
# one session re-saved under a new name (sometimes with the topic edited).
# Identical turn history = same debate; keep the first (sessions load first).
# A continuation with extra rounds has a different history and is kept.
dedupe_debates <- function(debates) {
  sig <- vapply(debates, function(d) digest::digest(paste(d$turns$round, d$turns$agent, d$turns$text)), "")
  debates[!duplicated(sig)]
}

# ---- attribution -------------------------------------------------------------

content_words <- function(s) {
  w <- unlist(strsplit(tolower(s), "[^\\p{L}\\p{N}]+", perl = TRUE))
  unique(w[nchar(w) >= 4])
}

# For each node, the agent (row of `turns`) in the same round whose text covers
# the largest share of the node label's words. Returns a data.frame aligned
# with `nodes`: turn_index (NA if unattributed) and score.
attribute_nodes <- function(nodes, turns, min_score = ATTR_MIN_SCORE, min_margin = ATTR_MIN_MARGIN) {
  n <- nrow(nodes)
  res <- data.frame(turn_index = rep(NA_integer_, n), score = rep(NA_real_, n))
  if (n == 0 || nrow(turns) == 0) return(res)
  turn_words <- lapply(turns$text, content_words)
  for (i in seq_len(n)) {
    lw <- content_words(nodes$label[i])
    if (length(lw) == 0) next
    cand <- which(turns$round == nodes$round[i] & turns$ok)
    if (length(cand) == 0) next
    sc <- vapply(cand, function(j) mean(lw %in% turn_words[[j]]), numeric(1))
    o <- order(sc, decreasing = TRUE)
    best <- sc[o[1]]; second <- if (length(o) > 1) sc[o[2]] else 0
    res$score[i] <- round(best, 3)
    if (best >= min_score && (best - second) >= min_margin) res$turn_index[i] <- cand[o[1]]
  }
  res
}

# ---- merge -------------------------------------------------------------------

model_key <- function(provider, model) {
  ifelse(is.na(provider) | provider == "", NA_character_,
         paste0(provider, "/", ifelse(is.na(model) | model == "", "?", model)))
}

build_corpus_graph <- function(debates) {
  all_nodes <- list(); all_edges <- list()
  for (d in debates) {
    if (nrow(d$nodes) == 0) next
    nd <- d$nodes
    nd$round <- as.integer(nd$round)
    att <- attribute_nodes(nd, d$turns)
    ti <- att$turn_index
    nd$node_id   <- paste0(d$id, "::", nd$id)
    nd$debate    <- d$id
    nd$topic     <- d$topic
    nd$agent     <- d$turns$agent[ti]
    nd$model     <- model_key(d$turns$provider[ti], d$turns$model[ti])
    nd$attr_score <- att$score
    all_nodes[[length(all_nodes) + 1]] <- nd[, c("node_id", "debate", "topic", "round", "type",
                                                 "label", "agent", "model", "attr_score")]
    if (nrow(d$edges) > 0) {
      ed <- d$edges
      ed$from <- paste0(d$id, "::", ed$from); ed$to <- paste0(d$id, "::", ed$to)
      ed <- ed[ed$from %in% nd$node_id & ed$to %in% nd$node_id, , drop = FALSE]
      if (nrow(ed) > 0) {
        ed$debate <- d$id
        all_edges[[length(all_edges) + 1]] <- ed[, c("debate", "from", "to", "relation", "round")]
      }
    }
  }
  nodes <- do.call(rbind, all_nodes)
  edges <- do.call(rbind, all_edges)
  if (is.null(edges)) edges <- data.frame(debate = character(), from = character(), to = character(),
                                          relation = character(), round = integer())
  m <- stats::setNames(nodes$model, nodes$node_id)
  edges$from_model <- unname(m[edges$from]); edges$to_model <- unname(m[edges$to])
  list(nodes = nodes, edges = edges)
}

# ---- analysis ----------------------------------------------------------------

model_scorecard <- function(g, debates) {
  turns <- do.call(rbind, lapply(debates, function(d) cbind(debate = d$id, d$turns)))
  turns$model <- model_key(turns$provider, turns$model)
  turns <- turns[!is.na(turns$model) & turns$ok, ]
  models <- sort(unique(turns$model))
  claims <- g$nodes[g$nodes$type %in% c("Claim", "Idea") & !is.na(g$nodes$model), ]
  e <- g$edges
  rows <- lapply(models, function(mk) {
    my <- claims$node_id[claims$model == mk]
    inc <- e[e$to %in% my, , drop = FALSE]
    other <- !is.na(inc$from_model) & inc$from_model != mk
    touched <- unique(inc$to)
    data.frame(
      model = mk,
      debates = length(unique(turns$debate[turns$model == mk])),
      turns = sum(turns$model == mk),
      mean_confidence = round(mean(turns$confidence[turns$model == mk], na.rm = TRUE), 1),
      claims_attributed = length(my),
      supported_by_others = sum(inc$relation %in% SUPPORT_RELS & other),
      contradicted_by_others = sum(inc$relation %in% CONTRA_RELS & other),
      refined_by_others = sum(inc$relation %in% REFINE_RELS & other),
      unchallenged_claims = length(setdiff(my, touched)),
      contradicted_rate = if (length(my)) round(length(unique(inc$to[inc$relation %in% CONTRA_RELS])) / length(my), 3) else NA,
      stringsAsFactors = FALSE)
  })
  sc <- do.call(rbind, rows)
  sc[order(-sc$claims_attributed), ]
}

model_interactions <- function(g) {
  e <- g$edges[!is.na(g$edges$from_model) & !is.na(g$edges$to_model), ]
  if (nrow(e) == 0) return(data.frame())
  e$kind <- ifelse(e$relation %in% CONTRA_RELS, "contradicts",
            ifelse(e$relation %in% SUPPORT_RELS, "supports",
            ifelse(e$relation %in% REFINE_RELS, "refines", "other")))
  t <- as.data.frame(table(from_model = e$from_model, to_model = e$to_model, kind = e$kind),
                     stringsAsFactors = FALSE)
  t <- t[t$Freq > 0, ]
  w <- stats::reshape(t, idvar = c("from_model", "to_model"), timevar = "kind", direction = "wide")
  names(w) <- sub("^Freq[.]", "", names(w))
  for (k in c("supports", "contradicts", "refines", "other")) if (is.null(w[[k]])) w[[k]] <- 0
  w[is.na(w)] <- 0
  w$self <- w$from_model == w$to_model
  w[order(-(w$supports + w$contradicts)), c("from_model", "to_model", "self", "supports",
                                            "contradicts", "refines", "other")]
}

unchallenged_claims <- function(g) {
  cl <- g$nodes[g$nodes$type %in% c("Claim", "Idea"), ]
  cl <- cl[!(cl$node_id %in% g$edges$to), ]
  cl[, c("debate", "round", "type", "label", "agent", "model")]
}

topic_key <- function(topic) {
  k <- tolower(gsub("[^\\p{L}\\p{N}]+", " ", topic, perl = TRUE))
  trimws(substr(trimws(k), 1, 80))
}

topic_reruns <- function(g, debates) {
  info <- do.call(rbind, lapply(debates, function(d) data.frame(
    debate = d$id, source = d$source, topic = d$topic, key = topic_key(d$topic),
    saved_at = d$saved_at, rounds = max(c(0, d$turns$round), na.rm = TRUE),
    models = paste(sort(unique(stats::na.omit(model_key(d$turns$provider, d$turns$model)))), collapse = "; "),
    stringsAsFactors = FALSE)))
  info <- info[nzchar(info$key), ]
  fam <- names(which(table(info$key) > 1))
  info <- info[info$key %in% fam, ]
  if (nrow(info) == 0) return(info)
  cnt <- function(f) vapply(info$debate, f, numeric(1))
  info$claims <- cnt(function(id) sum(g$nodes$debate == id & g$nodes$type %in% c("Claim", "Idea")))
  info$contradictions <- cnt(function(id) sum(g$edges$debate == id & g$edges$relation %in% CONTRA_RELS))
  info$supports <- cnt(function(id) sum(g$edges$debate == id & g$edges$relation %in% SUPPORT_RELS))
  info[order(info$key, info$saved_at), setdiff(names(info), "key")]
}

# ---- outputs -----------------------------------------------------------------

model_network_widget <- function(scorecard, inter) {
  vn <- data.frame(
    id = scorecard$model, label = scorecard$model,
    value = pmax(scorecard$claims_attributed, 1),
    title = sprintf("<b>%s</b><br>%d debates, %d turns<br>%d claims attributed<br>supported by others: %d<br>contradicted by others: %d<br>unchallenged: %d",
                    scorecard$model, scorecard$debates, scorecard$turns, scorecard$claims_attributed,
                    scorecard$supported_by_others, scorecard$contradicted_by_others,
                    scorecard$unchallenged_claims),
    group = sub("/.*", "", scorecard$model), stringsAsFactors = FALSE)
  ie <- inter[!inter$self & inter$from_model %in% vn$id & inter$to_model %in% vn$id, ]
  mk <- function(df, n, colour, word) {
    df <- df[df[[n]] > 0, ]
    if (nrow(df) == 0) return(NULL)
    data.frame(from = df$from_model, to = df$to_model, value = df[[n]], arrows = "to",
               color = colour, title = sprintf("%s %s %s's claims %d times", df$from_model, word, df$to_model, df[[n]]),
               stringsAsFactors = FALSE)
  }
  ve <- rbind(mk(ie, "supports", "#57D9A3", "supported"), mk(ie, "contradicts", "#FF5630", "contradicted"))
  if (is.null(ve)) ve <- data.frame(from = character(), to = character())
  visNetwork::visNetwork(vn, ve, width = "100%", height = "800px",
                         main = "How models responded to each other's claims",
                         submain = "Node size = claims attributed. Green = supports, red = contradicts. Hover for counts.") |>
    visNetwork::visOptions(highlightNearest = list(enabled = TRUE, degree = 1), nodesIdSelection = TRUE) |>
    visNetwork::visNodes(scaling = list(min = 15, max = 45), font = list(size = 18, strokeWidth = 4)) |>
    visNetwork::visEdges(smooth = list(type = "curvedCW", roundness = 0.2),
                         scaling = list(min = 1, max = 7), arrowStrikethrough = FALSE) |>
    visNetwork::visLayout(randomSeed = 42) |>
    visNetwork::visPhysics(solver = "forceAtlas2Based",
                           forceAtlas2Based = list(gravitationalConstant = -400, springLength = 260,
                                                   avoidOverlap = 1),
                           stabilization = list(iterations = 500))
}

md_table <- function(df, max_rows = 20) {
  if (is.null(df) || nrow(df) == 0) return("_(none)_\n")
  df <- utils::head(df, max_rows)
  esc <- function(v) gsub("|", "\\|", gsub("\n", " ", as.character(v)), fixed = TRUE)
  paste0("| ", paste(names(df), collapse = " | "), " |\n|", paste(rep("---", ncol(df)), collapse = "|"), "|\n",
         paste(apply(df, 1, function(r) paste0("| ", paste(esc(r), collapse = " | "), " |")), collapse = "\n"), "\n")
}

write_report <- function(out_dir, debates, g, sc, inter, unch, reruns) {
  n_att <- sum(!is.na(g$nodes$model))
  cross <- inter[!inter$self, ]
  self  <- inter[inter$self, ]
  lines <- c(
    "# Deliberation corpus report", "",
    sprintf("Generated %s from %d debates (%d with a knowledge graph).", format(Sys.time(), "%Y-%m-%d %H:%M"),
            length(debates), length(unique(g$nodes$debate))),
    sprintf("Corpus graph: **%d nodes, %d edges**.", nrow(g$nodes), nrow(g$edges)),
    sprintf("Claims attributed to a model: **%d of %d (%.0f%%)**. Attribution is inferred by word overlap between a node's label and the turns in its round; the rest are left unattributed rather than guessed.",
            n_att, nrow(g$nodes), 100 * n_att / max(1, nrow(g$nodes))), "",
    "## Model scorecard", "",
    "`contradicted_rate` = share of a model's attributed claims that anything contradicted or rejected.", "",
    md_table(sc), "",
    "## Strongest cross-model interactions", "",
    md_table(cross[, c("from_model", "to_model", "supports", "contradicts", "refines")], 15), "",
    sprintf("Self-interactions (a model's node acting on its own earlier claim): %d supports, %d contradicts.",
            sum(self$supports), sum(self$contradicts)), "",
    "## Topics debated more than once", "",
    md_table(reruns[, intersect(c("topic", "debate", "saved_at", "rounds", "claims", "supports", "contradictions", "models"), names(reruns))], 40), "",
    sprintf("## Unchallenged claims (%d)", nrow(unch)), "",
    "Claims and ideas no other node ever supported, contradicted or refined. First 25; full list in `unchallenged_claims.csv`.", "",
    md_table(unch[, c("debate", "round", "model", "label")], 25), "",
    "## Files", "",
    "- `model_network.html` -- interactive model-to-model graph (open in a browser)",
    "- `corpus_nodes.csv`, `corpus_edges.csv` -- the merged graph (`attr_score` shows how confident each attribution is)",
    "- `model_scorecard.csv`, `model_interactions.csv`, `unchallenged_claims.csv`, `topic_reruns.csv`")
  writeLines(enc2utf8(lines), file.path(out_dir, "CORPUS_REPORT.md"), useBytes = TRUE)
}

write_csv_utf8 <- function(df, path) {
  con <- file(path, open = "w", encoding = "UTF-8"); on.exit(close(con))
  utils::write.csv(df, con, row.names = FALSE)
}

run_corpus_graph <- function(app_dir = getwd(), out_dir = file.path(app_dir, "reports", "_corpus")) {
  debates <- load_corpus(app_dir)
  if (length(debates) == 0) stop("no saved debates found under ", app_dir)
  g <- build_corpus_graph(debates)
  if (is.null(g$nodes) || nrow(g$nodes) == 0) stop("no debate has a knowledge graph yet")
  sc <- model_scorecard(g, debates)
  inter <- model_interactions(g)
  unch <- unchallenged_claims(g)
  reruns <- topic_reruns(g, debates)

  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  write_csv_utf8(g$nodes, file.path(out_dir, "corpus_nodes.csv"))
  write_csv_utf8(g$edges, file.path(out_dir, "corpus_edges.csv"))
  write_csv_utf8(sc, file.path(out_dir, "model_scorecard.csv"))
  write_csv_utf8(inter, file.path(out_dir, "model_interactions.csv"))
  write_csv_utf8(unch, file.path(out_dir, "unchallenged_claims.csv"))
  write_csv_utf8(reruns, file.path(out_dir, "topic_reruns.csv"))
  w <- model_network_widget(sc, inter)
  unlink(file.path(out_dir, "lib"), recursive = TRUE)   # saveWidget warns if its deps already exist
  # saveWidget copies some dependencies twice and warns "already exists": harmless.
  withCallingHandlers(
    htmlwidgets::saveWidget(w, file.path(out_dir, "model_network.html"),
                            selfcontained = isTRUE(rmarkdown::pandoc_available()),
                            libdir = "lib", title = "Model network"),
    warning = function(cnd) if (grepl("already exists", conditionMessage(cnd))) invokeRestart("muffleWarning"))
  write_report(out_dir, debates, g, sc, inter, unch, reruns)

  cat(sprintf("Corpus: %d debates, %d nodes, %d edges, %d models. %d%% of nodes attributed.\nOutputs in %s\n",
              length(debates), nrow(g$nodes), nrow(g$edges), nrow(sc),
              round(100 * mean(!is.na(g$nodes$model))), normalizePath(out_dir, winslash = "/")))
  invisible(list(debates = debates, graph = g, scorecard = sc, interactions = inter,
                 unchallenged = unch, reruns = reruns))
}

# ---- entry point (only when run as a script, not when sourced) ---------------
if (sys.nframe() == 0L) {
  .lib <- "C:/R Projects/renv/library/windows/R-4.4/x86_64-w64-mingw32"
  if (dir.exists(.lib)) .libPaths(c(.lib, .libPaths()))
  .args <- commandArgs(FALSE)
  .script <- sub("^--file=", "", .args[grep("^--file=", .args)])
  .app <- if (length(.script)) normalizePath(file.path(dirname(.script[1]), ".."), winslash = "/") else getwd()
  run_corpus_graph(.app)
}
