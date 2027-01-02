# =============================================================================
# argument_map.R -- the argument map and the position matrix (design note
# "Interactive deliberation", 2026-12-27, build step 3: view only, for
# automatic debates)
# -----------------------------------------------------------------------------
# Both are drawn from the claim register (the Claim Adjudication Engine's cae
# object), never from the knowledge graph: the register keeps permanent claim
# ids, who said what in which round, objections and answers, evidence and the
# links between claims. No AI call is made here.
#
#   * ARGUMENT MAP -- a tree: the question; under it the positions (claims that
#     support or contradict no other claim); under each claim the arguments for
#     and against it (claims that SUPPORT or CONTRADICT it), the objections raised
#     (dashed while unanswered) and the evidence cited. Other links between
#     claims (refines, qualifies, depends on, supersedes, gives context, and any
#     second support or contradiction) are cross-links, drawn dotted.
#   * POSITION MATRIX -- claims as rows, participants as columns; each cell is
#     the participant's latest stance on the claim (asserted, restated, defended,
#     revised, conceded, withdrew, challenged, cited evidence for or against, or
#     found no objection), with every earlier one listed. An empty cell is "not
#     asked" -- never agreement. In an automatic debate each turn keeps its one
#     confidence figure: there is no confidence per claim.
#
# The Consensus tab shows both (an interactive map and the matrix); the
# Consensus PDF and text carry them (a picture of the map, an outline and the
# matrix as a table).
# =============================================================================

# Colours of a claim's status (also the Claims page's badges, server/21_claims.R).
CAE_STATUS_COLOURS <- c(SUPPORTED = "#2E7D32", CONTRADICTED = "#C62828", CONTESTED = "#B26A00",
                        UNRESOLVED = "#5F6B76", MODIFIED = "#1565C0", WITHDRAWN = "#5F6B76",
                        SUPERSEDED = "#5F6B76", PROPOSED = "#5F6B76", CHALLENGE_REQUIRED = "#5F6B76",
                        UNDER_REVIEW = "#5F6B76")
AMAP_EDGE <- c(supports = "#1F5FA8", attacks = "#D9822B", answers = "#5F6B76", cites = "#2E7D32", position = "#16213E", cross = "#9AA5B1",
               context = "#7A8794")   # context: an assumption, question or method under the point it serves (maps from the knowledge graph)
# Stances in the matrix: what each means, and its group (for the colour).
AMAP_STANCES <- c(asserted = "for", restated = "for", defended = "for", `cited for` = "for", `no objection` = "for",
                  challenged = "against", `cited against` = "against",
                  revised = "shifted", conceded = "shifted", withdrew = "shifted")
AMAP_GROUP_COLOURS <- c(`for` = "#E3F1E5", against = "#FBE7D6", shifted = "#E4ECF7")
AMAP_RESPONSE_STANCE <- c(DEFEND = "defended", REVISE = "revised", PARTIAL_CONCESSION = "conceded", WITHDRAW = "withdrew")
AMAP_TREE_LINKS <- c("SUPPORTS", "CONTRADICTS")
AMAP_EVIDENCE_PER_CLAIM <- 3L

# The map's question: the first non-empty of the candidates (the topic box may
# be empty -- it has no default -- while the register still holds the topic).
.amap_question <- function(...) {
  for (x in list(...)) { x <- gsub("[[:space:]]+", " ", trimws(paste(x %||% "", collapse = " "))); if (nzchar(x)) return(x) }
  "The question"
}
.amap_short <- function(x, n = 90) { x <- gsub("[[:space:]]+", " ", trimws(x %||% "")); if (nchar(x) > n) paste0(substr(x, 1, n - 1), "\u2026") else x }
.amap_fill <- function(n) {
  st <- unname(CAE_STATUS_COLOURS[ifelse(n$status %in% names(CAE_STATUS_COLOURS), n$status, "PROPOSED")])
  if ("fill" %in% names(n)) ifelse(!is.na(n$fill) & nzchar(n$fill), n$fill, st) else st
}
# The point's state for a label: its claim status, or (maps from the knowledge
# graph, which has no statuses) its node type.
.amap_state <- function(r) if (nzchar(r$status %||% "") || !("ktype" %in% names(r))) .amap_status_text(r$status) else .amap_kg_rel(r$ktype)
.amap_status_text <- function(s) if (is.na(s %||% NA) || !nzchar(s %||% "") || s == "PROPOSED") "not yet judged" else tolower(gsub("_", " ", s))

#' Does the debate have a claim register to draw from?
amap_present <- function(cae) cae_present(cae) && length(cae$claims) > 0

# ---- the map ---------------------------------------------------------------------------

#' The argument map's nodes and links, from the claim register.
#' @return list(nodes = data.frame(id, kind, parent, side, label, text, agent,
#'   round, status, answered, detail), edges = data.frame(from, to, kind, cross),
#'   counts = list(...)) -- or NULL when there is no register.
amap_build <- function(cae, topic = NULL) {
  if (!amap_present(cae)) return(NULL)
  cl <- cae$claims; ids <- names(cl)
  rel <- Filter(function(r) !is.null(cl[[r$source_claim_id]]) && !is.null(cl[[r$target_claim_id]]), cae$relations %||% list())
  # Each claim's place in the tree: under the first claim it supports or
  # contradicts, unless that would make a loop; otherwise a position.
  parent <- stats::setNames(rep(NA_character_, length(ids)), ids); side <- parent
  ancestors <- function(id) { out <- character(0); while (!is.na(parent[[id]]) && !(id %in% out)) { out <- c(out, id); id <- parent[[id]] }; c(out, id) }
  used <- logical(length(rel))
  for (k in seq_along(rel)) {
    r <- rel[[k]]; f <- r$source_claim_id; t <- r$target_claim_id
    if (!(r$relationship %in% AMAP_TREE_LINKS) || !is.na(parent[[f]]) || f %in% ancestors(t)) next
    parent[[f]] <- t; side[[f]] <- if (r$relationship == "SUPPORTS") "for" else "against"; used[k] <- TRUE
  }
  qfull <- .amap_question(topic, cae$topic); q <- .amap_short(qfull, 200)
  nodes <- list(data.frame(id = "Q", kind = "question", parent = NA_character_, side = NA_character_, label = .amap_short(q, 80),
                           text = q, agent = "", round = NA_integer_, status = "", answered = NA, detail = "", stringsAsFactors = FALSE))
  for (id in ids) {
    c1 <- cl[[id]]; others <- vapply(c1$also_asserted_by %||% list(), function(p) p$agent %||% "", "")
    others <- setdiff(others, c1$proposer_agent %||% "")                     # its proposer restating it is not "also"
    nodes[[length(nodes) + 1L]] <- data.frame(id = id, kind = if (is.na(parent[[id]])) "position" else "argument",
      parent = if (is.na(parent[[id]])) "Q" else parent[[id]], side = side[[id]],
      label = paste0(id, ": ", .amap_short(c1$current_text, 70)), text = c1$current_text %||% "", agent = c1$proposer_agent %||% "",
      round = as.integer(c1$round_created %||% NA), status = c1$resolution_status %||% "", answered = NA,
      detail = if (length(others[nzchar(others)])) paste0("also asserted by ", paste(unique(others[nzchar(others)]), collapse = ", ")) else "",
      stringsAsFactors = FALSE)
  }
  for (chid in names(cae$challenges %||% list())) {
    ch <- cae$challenges[[chid]]; if (is.null(cl[[ch$target_claim_id]])) next
    rs <- if (!is.null(ch$response_id)) cae$responses[[ch$response_id]] else NULL
    nodes[[length(nodes) + 1L]] <- data.frame(id = chid, kind = "objection", parent = ch$target_claim_id, side = "against",
      label = paste0("Objection: ", .amap_short(ch$challenge_text, 60)), text = ch$challenge_text %||% "", agent = ch$challenger_agent %||% "",
      round = as.integer(ch$round_created %||% NA), status = tolower(gsub("_", " ", ch$challenge_type %||% "")), answered = identical(ch$status, "ANSWERED"),
      detail = if (is.null(rs)) "not answered" else paste0("answered by ", rs$responding_agent, " (", tolower(gsub("_", " ", rs$response_type %||% "")), "): ", .amap_short(rs$response_text, 140)),
      stringsAsFactors = FALSE)
  }
  ev_count <- list()
  for (eid in names(cae$evidence %||% list())) {
    e <- cae$evidence[[eid]]; if (isTRUE(e$withdrawn) || !is.null(e$superseded_by)) next
    tg <- c(e$supporting_claim_ids, e$opposing_claim_ids); tg <- tg[tg %in% ids]
    if (!length(tg)) next
    first <- tg[1]; n <- (ev_count[[first]] %||% 0L) + 1L; ev_count[[first]] <- n
    if (n > AMAP_EVIDENCE_PER_CLAIM) next                                   # a readable map: the rest are counted
    nodes[[length(nodes) + 1L]] <- data.frame(id = eid, kind = "evidence", parent = first, side = if (first %in% e$opposing_claim_ids) "against" else "for",
      label = paste0("Evidence: ", .amap_short(e$source_title, 50)), text = e$source_title %||% "", agent = e$cited_by %||% "",
      round = as.integer(e$round %||% NA), status = tolower(gsub("_", " ", e$verification_status %||% "not verified")), answered = NA,
      detail = .amap_short(e$extracted_finding %||% "", 160), stringsAsFactors = FALSE)
  }
  nodes <- do.call(rbind, nodes)
  ed <- data.frame(from = nodes$id[!is.na(nodes$parent)], to = nodes$parent[!is.na(nodes$parent)], stringsAsFactors = FALSE)
  k <- nodes$kind[match(ed$from, nodes$id)]; s <- nodes$side[match(ed$from, nodes$id)]
  ed$kind <- ifelse(k == "position", "position", ifelse(k == "objection", "attacks", ifelse(k == "evidence", "cites", ifelse(s == "against", "attacks", "supports"))))
  ed$cross <- FALSE
  cross <- Filter(Negate(is.null), lapply(seq_along(rel), function(k) if (used[k]) NULL else
    data.frame(from = rel[[k]]$source_claim_id, to = rel[[k]]$target_claim_id, kind = tolower(gsub("_", " ", rel[[k]]$relationship)), cross = TRUE, stringsAsFactors = FALSE)))
  if (length(cross)) ed <- rbind(ed, do.call(rbind, cross))
  extra_ev <- sum(pmax(0L, unlist(ev_count) - AMAP_EVIDENCE_PER_CLAIM))
  list(nodes = nodes, edges = ed, question = qfull,   # the full question (the card shows it shortened; Copy copies this)
       counts = list(claims = length(ids), positions = sum(nodes$kind == "position"), arguments = sum(nodes$kind == "argument"),
                     objections = sum(nodes$kind == "objection"), unanswered = sum(nodes$kind == "objection" & !nodes$answered %in% TRUE),
                     evidence = sum(nodes$kind == "evidence"), evidence_not_drawn = extra_ev, cross_links = sum(ed$cross)))
}

#' The map in a line: how many positions, arguments, objections...
amap_summary_line <- function(m) {
  if (is.null(m)) return("No claim register: no argument map.")
  k <- m$counts
  if (identical(m$source, "kg"))
    return(sprintf("From the knowledge graph: %d position%s, %d argument%s for or against, %d linked point%s (assumptions, questions, methods), %d piece%s of evidence, %d cross-link%s%s. The graph records no speakers, so there is no position matrix.",
                   k$positions, if (k$positions == 1) "" else "s", k$arguments, if (k$arguments == 1) "" else "s",
                   k$context, if (k$context == 1) "" else "s", k$evidence, if (k$evidence == 1) "" else "s",
                   k$cross_links, if (k$cross_links == 1) "" else "s",
                   if (k$merged) sprintf("; %d repeated node%s merged", k$merged, if (k$merged == 1) "" else "s") else ""))
  sprintf("%d position%s, %d argument%s, %d objection%s (%d not answered), %d piece%s of evidence%s, %d cross-link%s.",
          k$positions, if (k$positions == 1) "" else "s", k$arguments, if (k$arguments == 1) "" else "s",
          k$objections, if (k$objections == 1) "" else "s", k$unanswered, k$evidence, if (k$evidence == 1) "" else "s",
          if (k$evidence_not_drawn) sprintf(" (%d more not drawn)", k$evidence_not_drawn) else "", k$cross_links, if (k$cross_links == 1) "" else "s")
}

# Past this many claims the map shows only the claims, each with a count of its
# objections (the design note: "collapsed branches" for large maps).
AMAP_COLLAPSE_AT <- 15L

#' Each claim's objections: "open/all", "" when it has none.
.amap_objection_counts <- function(m) {
  o <- m$nodes[m$nodes$kind == "objection", ]
  vapply(m$nodes$id, function(id) { k <- o$parent == id; if (!any(k)) "" else paste0(sum(!o$answered[k] %in% TRUE), "/", sum(k)) }, "", USE.NAMES = FALSE)
}

#' The interactive map (visNetwork; a left-to-right tree; cross-links dotted).
#' @param detail draw the objections and evidence as nodes (default: when the
#'   map has at most AMAP_COLLAPSE_AT claims); without them each claim's label
#'   counts its objections.
amap_visnetwork <- function(m, detail = NULL) {
  detail <- if (is.null(detail)) m$counts$claims <= AMAP_COLLAPSE_AT else isTRUE(detail)
  oc <- .amap_objection_counts(m); lv <- amap_depth(m); n <- m$nodes
  if (!detail) {
    claim <- n$kind %in% c("question", "position", "argument")
    n$label <- ifelse(n$kind != "question" & nzchar(oc), paste0(n$label, " [objections open ", oc, "]"), n$label)
    n <- n[claim, ]; lv <- lv[claim]
    m$edges <- m$edges[m$edges$from %in% n$id & m$edges$to %in% n$id, ]
  }
  wrap <- function(x, w) unname(mapply(function(s, k) paste(strwrap(s, k), collapse = "\n"), x, w))   # one width per label
  col <- ifelse(n$kind == "question", "#16213E", ifelse(n$kind %in% c("position", "argument"), .amap_fill(n),
                ifelse(n$kind == "objection", ifelse(n$answered %in% TRUE, "#F3C79C", "#FFFFFF"), "#DDEFE0")))
  esc <- function(x) htmltools::htmlEscape(x %||% "")
  nodes <- data.frame(id = n$id, label = wrap(n$label, ifelse(n$kind == "question", 40, 26)),
    title = paste0("<b>", esc(n$id), "</b> -- ", n$kind, ifelse(nzchar(n$agent), paste0(", by ", esc(n$agent)), ""),
                   ifelse(is.na(n$round), "", paste0(", round ", n$round)), "<br>", esc(n$text),
                   ifelse(n$kind %in% c("position", "argument"), paste0("<br><i>", vapply(seq_len(nrow(n)), function(i) .amap_state(n[i, ]), ""), "</i>"), ""),
                   ifelse(nzchar(n$detail), paste0("<br>", esc(n$detail)), "")),
    shape = ifelse(n$kind == "question", "box", ifelse(n$kind == "evidence", "ellipse", "box")),
    # an objection not answered yet: white, with a red border
    color.background = col, color.border = ifelse(n$kind == "objection", ifelse(n$answered %in% TRUE, "#D9822B", "#C62828"), "#16213E"),
    font.color = ifelse(n$kind %in% c("question", "position", "argument"), "white", "#16213E"),
    borderWidth = ifelse(n$kind == "question", 3, ifelse(n$kind == "objection" & !n$answered %in% TRUE, 2.5, 1.5)),
    level = lv, stringsAsFactors = FALSE)                                     # the tree's depth fixes the columns: cross-links cannot move them
  e <- m$edges
  # tree links run from the parent down to the child, the arrowhead at the parent
  # ("C3 attacks C1"); a cross-link runs from its source claim to its target
  edges <- data.frame(from = ifelse(e$cross, e$from, e$to), to = ifelse(e$cross, e$to, e$from), arrows = ifelse(e$cross, "to", "from"),
                      color = unname(AMAP_EDGE[ifelse(e$cross, "cross", e$kind)]),
                      dashes = e$cross | e$kind == "attacks", width = ifelse(e$cross, 1, 2),
                      title = e$kind, smooth.enabled = e$cross, smooth.type = "curvedCW", smooth.roundness = 0.2,   # "dynamic" curves add hidden nodes the fixed rows reject
                      stringsAsFactors = FALSE)
  visNetwork::visNetwork(nodes, edges) |>
    visNetwork::visHierarchicalLayout(direction = "LR", levelSeparation = 280, nodeSpacing = 75, treeSpacing = 90) |>
    visNetwork::visPhysics(enabled = FALSE) |>
    visNetwork::visEdges(arrows = list(to = list(scaleFactor = 0.5))) |>
    visNetwork::visOptions(highlightNearest = list(enabled = TRUE, degree = 1)) |>
    visNetwork::visInteraction(navigationButtons = TRUE)
}

#' A picture of the map for the PDF: the question and the claims only, each
#' labelled with its objections (open / all); objections, answers and evidence
#' are in the outline below it -- drawn as nodes they made the picture unreadable
#' (checked on a saved 22-claim debate, 2026-12-27). NULL when it cannot be drawn.
amap_png <- function(m, file, max_claims = 45L, width = 2200, height = 1250) {
  if (is.null(m) || !requireNamespace("igraph", quietly = TRUE)) return(NULL)
  n0 <- m$nodes; n <- n0[n0$kind %in% c("question", "position", "argument"), ]
  if (nrow(n) < 2 || nrow(n) - 1L > max_claims) return(NULL)
  ok <- tryCatch({
    tree <- m$edges[!m$edges$cross & m$edges$from %in% n$id & m$edges$to %in% n$id, ]
    g <- igraph::graph_from_data_frame(data.frame(from = tree$to, to = tree$from), vertices = data.frame(name = n$id), directed = TRUE)
    lay <- igraph::layout_as_tree(g, root = which(n$id == "Q"), mode = "out")
    obj <- n0[n0$kind == "objection", ]
    lab <- vapply(seq_len(nrow(n)), function(i) {
      if (n$kind[i] == "question") return("Question")
      o <- obj[obj$parent == n$id[i], ]; open <- sum(!o$answered %in% TRUE)
      paste0(sub("^CLM-0*", "C", n$id[i]), if (nrow(o)) paste0("\n", open, "/", nrow(o), " obj") else "")
    }, "")
    col <- ifelse(n$kind == "question", "#16213E", .amap_fill(n))
    ek <- tree$kind
    kg <- identical(m$source, "kg")
    if (kg) lab <- ifelse(n$kind == "question", "Question", n$id)   # K1, K2 ..., as the outline shows them
    busiest <- max(table(round(lay[, 2], 6)))                                 # the widest row sets the box width
    bw <- max(4.5, min(11, 150 / busiest))
    grDevices::png(file, width = width, height = height, res = 150)
    tryCatch({
      old <- graphics::par(mar = c(0.4, 0.4, 0.4, 0.4)); on.exit(graphics::par(old), add = TRUE)
      igraph::plot.igraph(g, layout = lay, vertex.shape = "rectangle",
        vertex.size = ifelse(n$kind == "question", 16, bw), vertex.size2 = ifelse(n$kind == "question", 6, 9), vertex.color = col,
        vertex.frame.color = ifelse(vapply(n$id, function(id) any(!obj$answered[obj$parent == id] %in% TRUE), NA), "#C62828", "#16213E"),
        vertex.label = lab, vertex.label.cex = if (bw < 7) 0.6 else 0.72, vertex.label.family = "sans", vertex.label.font = 2, vertex.label.color = "white",
        edge.arrow.size = 0, edge.color = unname(AMAP_EDGE[ek]), edge.lty = ifelse(ek == "attacks", 2, 1), edge.width = 1.8)
      if (kg) graphics::legend("topleft", bty = "n", cex = 0.75,
        legend = c("supports", "contradicts", "context (assumption, question, method)", "claim / hypothesis / idea", "counterargument"),
        col = c(AMAP_EDGE[["supports"]], AMAP_EDGE[["attacks"]], AMAP_EDGE[["context"]], AMAP_KG_FILL[["claim"]], AMAP_KG_FILL[["counter"]]),
        lty = c(1, 2, 1, NA, NA), pch = c(NA, NA, NA, 15, 15), lwd = 2)
      else graphics::legend("topleft", bty = "n", cex = 0.75,
        legend = c("argument for (supports)", "argument against (attacks)", "red border: an objection not answered"),
        col = c(AMAP_EDGE[["supports"]], AMAP_EDGE[["attacks"]], "#C62828"), lty = c(1, 2, NA), pch = c(NA, NA, 0), lwd = 2)
    }, finally = grDevices::dev.off())
    TRUE
  }, error = function(e) FALSE)
  if (isTRUE(ok) && file.exists(file) && file.info(file)$size > 2000) file else NULL
}

#' Each node's depth in the tree (the question 0, positions 1, ...).
amap_depth <- function(m) {
  n <- m$nodes; par <- stats::setNames(n$parent, n$id)
  vapply(n$id, function(id) { d <- 0L; while (!is.na(par[[id]]) && d < 1000L) { id <- par[[id]]; d <- d + 1L }; d }, 0L, USE.NAMES = FALSE)
}

# The tree, depth first: a list of list(node, depth).
.amap_walk <- function(m) {
  n <- m$nodes; kids <- split(n$id[!is.na(n$parent)], n$parent[!is.na(n$parent)])
  order_kids <- function(v) { k <- n[match(v, n$id), ]; v[order(match(k$kind, c("position", "argument", "objection", "evidence")), k$round, k$id)] }
  out <- list(); visit <- function(id, d) { out[[length(out) + 1L]] <<- list(id = id, depth = d)
    for (c in order_kids(kids[[id]] %||% character(0))) visit(c, d + 1L) }
  visit("Q", 0L); out
}
.amap_line <- function(r) {
  who <- if (nzchar(r$agent)) paste0(" -- ", r$agent, if (!is.na(r$round)) paste0(", round ", r$round) else "") else ""
  switch(r$kind,
    question = paste0("Question: ", r$text),
    position = paste0("Position ", r$id, " [", .amap_state(r), "]: ", r$text, who, if (nzchar(r$detail)) paste0("; ", r$detail) else ""),
    argument = paste0(switch(r$side %||% "for", against = "Against", context = paste0(r$ktype %||% "Context", " (", r$relation %||% "linked", ")"), "For"),
                      " (", r$id, ", ", .amap_state(r), "): ", r$text, who),
    objection = paste0("Objection", if (nzchar(r$status)) paste0(" (", r$status, ")") else "", ": ", r$text, who, " -- ", r$detail),
    evidence = paste0("Evidence ", if (identical(r$side, "against")) "against" else "for", ": ", r$text, who, if (nzchar(r$status %||% "")) paste0(" [", r$status, "]") else ""),
    r$text)
}

#' The map as an indented outline (text).
amap_outline_text <- function(m) {
  if (is.null(m)) return("")
  w <- .amap_walk(m); n <- m$nodes
  lines <- vapply(w, function(x) paste0(strrep("  ", x$depth), if (x$depth) "- " else "", .amap_line(n[n$id == x$id, ])), "")
  cr <- m$edges[m$edges$cross, ]
  c(lines, if (nrow(cr)) c("", "Cross-links:", paste0("  - ", cr$from, " ", cr$kind, " ", cr$to)))
}

#' The map as a nested HTML outline.
amap_outline_html <- function(m) {
  if (is.null(m)) return("")
  n <- m$nodes; kids <- split(n$id[!is.na(n$parent)], n$parent[!is.na(n$parent)])
  order_kids <- function(v) { k <- n[match(v, n$id), ]; v[order(match(k$kind, c("position", "argument", "objection", "evidence")), k$round, k$id)] }
  item <- function(id) {
    r <- n[n$id == id, ]; ch <- order_kids(kids[[id]] %||% character(0))
    col <- if (r$kind %in% c("position", "argument")) .amap_fill(r) else
           if (r$kind == "objection") (if (isTRUE(r$answered)) "#B26A00" else "#C62828") else "#333"
    paste0("<li><span style='color:", col, ";'>", html_esc(.amap_line(r)), "</span>",
           if (length(ch)) paste0("<ul>", paste(vapply(ch, item, ""), collapse = ""), "</ul>") else "", "</li>")
  }
  cr <- m$edges[m$edges$cross, ]
  paste0("<ul class='amap-outline'>", item("Q"), "</ul>",
         if (nrow(cr)) paste0("<p class='doc-meta'><b>Cross-links:</b> ", html_esc(paste0(cr$from, " ", cr$kind, " ", cr$to, collapse = "; ")), "</p>") else "")
}

# ---- the matrix --------------------------------------------------------------------------

#' The position matrix: one row per claim, one column per participant, the
#' cell the participant's latest stance ("" = not asked).
#' @return list(claims = data.frame(id, text, status), agents, cells = character
#'   matrix, details = character matrix (every stance, by round), groups)
amap_matrix <- function(cae) {
  if (!amap_present(cae)) return(NULL)
  cl <- cae$claims; ids <- names(cl)
  ev <- list(); add <- function(cid, agent, round, stance, note = "") {
    a <- .cae_str(agent); if (!nzchar(a) || identical(a, CAE_TOPIC_AGENT) || is.null(cl[[cid]])) return(invisible())
    ev[[length(ev) + 1L]] <<- list(claim = cid, agent = a, round = suppressWarnings(as.integer(round %||% NA)), stance = stance, note = note)
  }
  for (id in ids) {
    c1 <- cl[[id]]; add(id, c1$proposer_agent, c1$round_created, "asserted")
    for (p in c1$also_asserted_by %||% list()) add(id, p$agent, p$round, "restated")
    for (x in c1$no_objection_found %||% list()) add(id, x$agent, x$round, "no objection", .amap_short(x$rationale, 120))
  }
  for (ch in cae$challenges %||% list()) add(ch$target_claim_id, ch$challenger_agent, ch$round_created, "challenged", .amap_short(ch$challenge_text, 120))
  for (rs in cae$responses %||% list()) add(rs$target_claim_id, rs$responding_agent, rs$round_created,
                                            AMAP_RESPONSE_STANCE[[rs$response_type %||% "DEFEND"]] %||% "defended", .amap_short(rs$response_text, 120))
  for (e in cae$evidence %||% list()) if (!isTRUE(e$withdrawn)) {
    for (cid in e$supporting_claim_ids %||% character(0)) add(cid, e$cited_by, e$round, "cited for", .amap_short(e$source_title, 80))
    for (cid in e$opposing_claim_ids %||% character(0)) add(cid, e$cited_by, e$round, "cited against", .amap_short(e$source_title, 80))
  }
  # participants in the order they first appear (the panel's speaking order, round by round)
  agents <- unique(vapply(ev[order(vapply(ev, function(x) if (is.na(x$round)) 1e6 else x$round, 0))], function(x) x$agent, ""))
  cells <- matrix("", length(ids), length(agents), dimnames = list(ids, agents)); details <- cells
  prec <- c("withdrew", "conceded", "revised", "defended", "challenged", "cited against", "cited for", "no objection", "restated", "asserted")
  for (a in agents) for (id in ids) {
    x <- Filter(function(e) e$claim == id && e$agent == a, ev); if (!length(x)) next
    r <- vapply(x, function(e) if (is.na(e$round)) -1 else e$round, 0); p <- match(vapply(x, function(e) e$stance, ""), prec)
    o <- order(-r, p); last <- x[[o[1]]]
    cells[id, a] <- last$stance
    details[id, a] <- paste(vapply(x[order(r, -p)], function(e) paste0(if (is.na(e$round)) "" else paste0("R", e$round, " "), e$stance,
                                                                       if (nzchar(e$note)) paste0(": ", e$note) else ""), ""), collapse = " | ")
  }
  list(claims = data.frame(id = ids, text = vapply(cl, function(c) c$current_text %||% "", ""),
                           status = vapply(cl, function(c) c$resolution_status %||% "", ""),
                           proposer = vapply(cl, function(c) .cae_str(c$proposer_agent), ""), stringsAsFactors = FALSE),
       agents = agents, cells = cells, details = details)
}

#' The matrix as an HTML table (colour by stance group; "not asked" in grey).
amap_matrix_html <- function(mx, max_text = 110) {
  if (is.null(mx) || !length(mx$agents)) return("")
  head <- paste0("<tr><th>Claim</th>", paste0("<th>", html_esc(mx$agents), "</th>", collapse = ""), "</tr>")
  rows <- vapply(seq_len(nrow(mx$claims)), function(i) {
    id <- mx$claims$id[i]
    cells <- vapply(mx$agents, function(a) {
      s <- mx$cells[id, a]
      if (!nzchar(s)) return("<td style='color:#9AA5B1;font-style:italic;'>not asked</td>")
      paste0("<td style='background:", AMAP_GROUP_COLOURS[[AMAP_STANCES[[s]]]], ";' title='", html_esc(mx$details[id, a]), "'>", html_esc(s), "</td>")
    }, "")
    paste0("<tr><td><b>", html_esc(id), "</b> <span style='color:", CAE_STATUS_COLOURS[[if (mx$claims$status[i] %in% names(CAE_STATUS_COLOURS)) mx$claims$status[i] else "PROPOSED"]],
           ";'>[", html_esc(.amap_status_text(mx$claims$status[i])), "]</span><br>", html_esc(.amap_short(mx$claims$text[i], max_text)), "</td>",
           paste(cells, collapse = ""), "</tr>")
  }, "")
  paste0("<table class='dm amap-matrix'>", head, paste(rows, collapse = ""), "</table>",
         "<p class='doc-meta'>Each cell is the participant's latest stance on the claim. ",
         "<span style='background:", AMAP_GROUP_COLOURS[["for"]], ";'>&nbsp;for&nbsp;</span> asserted, restated, defended, cited evidence for, found no objection; ",
         "<span style='background:", AMAP_GROUP_COLOURS[["against"]], ";'>&nbsp;against&nbsp;</span> challenged, cited evidence against; ",
         "<span style='background:", AMAP_GROUP_COLOURS[["shifted"]], ";'>&nbsp;shifted&nbsp;</span> revised, conceded, withdrew. ",
         "\"Not asked\" means the participant did not address the claim -- never agreement.</p>")
}

#' The matrix as text (one line per claim).
amap_matrix_text <- function(mx) {
  if (is.null(mx) || !length(mx$agents)) return(character(0))
  vapply(seq_len(nrow(mx$claims)), function(i) {
    id <- mx$claims$id[i]
    paste0("- ", id, " [", .amap_status_text(mx$claims$status[i]), "] ", .amap_short(mx$claims$text[i], 80), "\n    ",
           paste(vapply(mx$agents, function(a) paste0(a, ": ", if (nzchar(mx$cells[id, a])) mx$cells[id, a] else "not asked"), ""), collapse = "; "))
  }, "")
}

# ---- in the Consensus document ------------------------------------------------------------

#' The argument map (picture and outline) and the position matrix, as HTML for
#' the Consensus PDF ("" without a claim register).
amap_report_html <- function(cae, topic = NULL, picture = TRUE, kg = NULL) {
  if (!amap_present(cae)) return(.amap_kg_report_html(kg, topic, picture))
  m <- amap_build(cae, topic); if (is.null(m)) return("")
  mx <- amap_matrix(cae)
  # the design note's look (R/amap_cards.R): cards as an indented list, every
  # branch open, and the matrix as its table; the CSS travels with them
  if (exists("amap_cards_html", mode = "function"))
    return(paste0("<style>", AMAP_CARDS_CSS, "</style>",   # the screen's cards on a landscape page of their own
           "<div class='amap-landscape'><h2>Argument map</h2>",
           "<p class='doc-meta'>From the claim register: ", html_esc(amap_summary_line(m)), "</p>", amap_cards_html(m, "page", id = "amap-doc"),
           "<h2 class='am-mx-h'>Position matrix</h2>", amap_matrix_cards_html(mx), "</div>"))
  paste0("<div class='info-card can-break' style='border-left-color:#1F5FA8;'><h5>Argument map</h5>",
         "<p class='doc-meta'>From the claim register: ", html_esc(amap_summary_line(m)), "</p>", amap_outline_html(m), "</div>",
         "<div class='info-card can-break' style='border-left-color:#1F5FA8;'><h5>Position matrix</h5>", amap_matrix_html(mx), "</div>")
}

#' The same for the Consensus text.
amap_report_text <- function(cae, topic = NULL, kg = NULL) {
  if (!amap_present(cae)) {
    m <- amap_kg_build(kg, topic); if (is.null(m)) return("")
    return(paste0("## Argument map (from the knowledge graph)\n", amap_summary_line(m), "\n\n", paste(amap_outline_text(m), collapse = "\n"), "\n"))
  }
  m <- amap_build(cae, topic); if (is.null(m)) return("")
  paste0("## Argument map\n", amap_summary_line(m), "\n\n", paste(amap_outline_text(m), collapse = "\n"),
         "\n\n## Position matrix\n(the participant's latest stance on each claim; \"not asked\" is never agreement)\n",
         paste(amap_matrix_text(amap_matrix(cae)), collapse = "\n"), "\n")
}

# ---- from the knowledge graph ------------------------------------------------------------
# The moderator's knowledge graph (rv$kg: nodes id/label/type/round, edges
# from/to/relation/round) laid out as an argument map -- for debates without a
# claim register (the user's request, 2026-12-27). Shown on the Knowledge Graph
# tab, and on Consensus > Argument map and in the Consensus document when there
# is no register. The graph records no speakers and no verdicts, so there is no
# position matrix and nodes are coloured by type; each round makes new nodes, so
# nodes with the same wording are merged into the first.
AMAP_KG_CLAIM <- c("Claim", "Hypothesis", "Idea", "Proposal", "Position", "Recommendation", "Solution", "Counterargument")
AMAP_KG_EVIDENCE <- c("Evidence", "Data", "Source", "Study")
AMAP_KG_FOR <- c("Supports", "Confirms", "Strengthens")
AMAP_KG_AGAINST <- c("Contradicts", "Rejects", "Refutes", "Attacks", "Weakens", "Challenges")
AMAP_KG_FILL <- c(claim = "#2F4A6D", counter = "#B26A00", context = "#7A8794")

.amap_kg_norm <- function(x) trimws(gsub("[^a-z0-9]+", " ", tolower(x %||% "")))
.amap_kg_rel <- function(r) tolower(gsub("([a-z])([A-Z])", "\\1 \\2", r %||% "linked"))   # "DependsOn" -> "depends on", "OutOfScope" -> "out of scope"

#' Does the knowledge graph have anything to map (a claim-like node)?
amap_kg_present <- function(kg) is.list(kg) && is.data.frame(kg$nodes) && nrow(kg$nodes) > 0 && any(kg$nodes$type %in% AMAP_KG_CLAIM)

#' The argument map from the knowledge graph, in amap_build()'s shape (plus
#' source = "kg" and the columns ktype, relation and fill); NULL when the graph
#' has no claim-like node.
amap_kg_build <- function(kg, topic = NULL) {
  if (!amap_kg_present(kg)) return(NULL)
  nd <- kg$nodes; ed <- if (is.data.frame(kg$edges)) kg$edges else data.frame(from = character(), to = character(), relation = character(), round = integer())
  nd$label <- as.character(nd$label); nd$type <- as.character(nd$type %||% "Idea")
  if (!"round" %in% names(nd)) nd$round <- NA_integer_
  # merge repeated wording into the first node with it
  key <- .amap_kg_norm(nd$label); first <- nd$id[match(key, key)]
  canon <- stats::setNames(first, nd$id); merged <- sum(nd$id != first)
  nd <- nd[nd$id == first & nzchar(key), ]
  ed$from <- unname(canon[as.character(ed$from)]); ed$to <- unname(canon[as.character(ed$to)])
  ed <- ed[!is.na(ed$from) & !is.na(ed$to) & ed$from != ed$to & ed$from %in% nd$id & ed$to %in% nd$id, ]
  ed <- ed[!duplicated(paste(ed$from, ed$to, ed$relation)), ]
  if ("round" %in% names(ed)) ed <- ed[order(ed$round), ]
  ids <- nd$id; type <- stats::setNames(nd$type, ids)
  cls <- ifelse(nd$type %in% AMAP_KG_EVIDENCE, "evidence", ifelse(nd$type %in% AMAP_KG_CLAIM, "claim", "context"))
  cls <- stats::setNames(cls, ids)
  parent <- stats::setNames(rep(NA_character_, length(ids)), ids); side <- parent; rel <- parent
  anc <- function(id) { out <- character(0); while (!is.na(parent[[id]]) && !(id %in% out)) { out <- c(out, id); id <- parent[[id]] }; c(out, id) }
  used <- logical(nrow(ed))
  attach <- function(k, child, to, sd) { parent[[child]] <<- to; side[[child]] <<- sd; rel[[child]] <<- .amap_kg_rel(ed$relation[k]); used[k] <<- TRUE }
  # 1. claims under the claim they support or contradict
  for (k in seq_len(nrow(ed))) {
    f <- ed$from[k]; t <- ed$to[k]; r <- ed$relation[k]
    if (cls[[f]] != "claim" || cls[[t]] != "claim" || !is.na(parent[[f]]) || f %in% anc(t)) next
    if (r %in% AMAP_KG_FOR) attach(k, f, t, "for") else if (r %in% AMAP_KG_AGAINST) attach(k, f, t, "against")
  }
  # 2. evidence under the point it bears on (either direction)
  for (k in seq_len(nrow(ed))) {
    f <- ed$from[k]; t <- ed$to[k]
    ev <- if (cls[[f]] == "evidence" && cls[[t]] != "evidence") f else if (cls[[t]] == "evidence" && cls[[f]] != "evidence") t else NA
    if (is.na(ev) || !is.na(parent[[ev]])) next
    attach(k, ev, if (ev == f) t else f, if (ed$relation[k] %in% AMAP_KG_AGAINST) "against" else "for")
  }
  # 3. assumptions, questions, methods ... under the point they serve
  for (k in seq_len(nrow(ed))) {
    f <- ed$from[k]; t <- ed$to[k]
    cx <- if (cls[[f]] == "context" && cls[[t]] != "context") f else if (cls[[t]] == "context" && cls[[f]] != "context") t else NA
    if (is.na(cx) || !is.na(parent[[cx]])) next
    other <- if (cx == f) t else f
    if (cx %in% anc(other)) next
    attach(k, cx, other, "context")
  }
  # 4. anything left: under the question
  qfull <- .amap_question(topic); q <- .amap_short(qfull, 200)
  fill <- function(id) if (cls[[id]] == "context") AMAP_KG_FILL[["context"]] else if (type[[id]] == "Counterargument") AMAP_KG_FILL[["counter"]] else if (cls[[id]] == "claim") AMAP_KG_FILL[["claim"]] else ""
  rows <- lapply(ids, function(id) {
    r <- nd[nd$id == id, ]
    kind <- if (cls[[id]] == "evidence") "evidence" else if (is.na(parent[[id]])) "position" else "argument"
    data.frame(id = id, kind = kind, parent = if (is.na(parent[[id]])) "Q" else parent[[id]], side = side[[id]],
               label = paste0(type[[id]], ": ", .amap_short(r$label, 70)), text = r$label, agent = "",
               round = suppressWarnings(as.integer(r$round)), status = "", answered = NA, detail = "",
               ktype = type[[id]], relation = rel[[id]] %||% NA_character_, fill = fill(id), stringsAsFactors = FALSE)
  })
  nodes <- rbind(data.frame(id = "Q", kind = "question", parent = NA_character_, side = NA_character_, label = .amap_short(q, 80), text = q,
                            agent = "", round = NA_integer_, status = "", answered = NA, detail = "", ktype = "", relation = NA_character_, fill = "",
                            stringsAsFactors = FALSE), do.call(rbind, rows))
  # short ids (K1, K2 ... in round order): the graph's own ids are long and fill the
  # boxes; each point's graph id stays in its detail line
  o <- nodes$id[-1][order(nodes$round[-1], match(nodes$id[-1], ids))]
  kid <- stats::setNames(c("Q", paste0("K", seq_along(o))), c("Q", o))
  nodes$detail <- ifelse(nodes$id == "Q", "", paste0("graph node ", nodes$id))
  nodes$id <- unname(kid[nodes$id]); nodes$parent <- unname(kid[nodes$parent])
  nodes$label <- ifelse(nodes$id == "Q", nodes$label, paste0(nodes$id, " ", nodes$label))
  ed$from <- unname(kid[ed$from]); ed$to <- unname(kid[ed$to])
  te <- nodes[!is.na(nodes$parent), ]
  edges <- data.frame(from = te$id, to = te$parent,
                      kind = ifelse(te$kind == "position", "position", ifelse(te$kind == "evidence", "cites",
                               ifelse(te$side %in% "against", "attacks", ifelse(te$side %in% "context", "context", "supports")))),
                      cross = FALSE, stringsAsFactors = FALSE)
  if (any(!used)) edges <- rbind(edges, data.frame(from = ed$from[!used], to = ed$to[!used], kind = vapply(ed$relation[!used], .amap_kg_rel, ""), cross = TRUE, stringsAsFactors = FALSE))
  list(nodes = nodes, edges = edges, source = "kg", question = qfull,
       counts = list(claims = sum(nodes$kind %in% c("position", "argument") & cls[nodes$id] %in% "claim"),
                     positions = sum(nodes$kind == "position"), arguments = sum(nodes$kind == "argument" & !nodes$side %in% "context"),
                     context = sum(nodes$side %in% "context"), objections = 0L, unanswered = 0L, evidence = sum(nodes$kind == "evidence"),
                     evidence_not_drawn = 0L, cross_links = sum(edges$cross), merged = merged))
}

#' The map to show: from the claim register when there is one, else from the
#' knowledge graph (NULL when neither has anything).
amap_for <- function(cae, kg, topic = NULL) if (amap_present(cae)) amap_build(cae, topic) else amap_kg_build(kg, topic)

.amap_kg_report_html <- function(kg, topic, picture = TRUE) {
  m <- amap_kg_build(kg, topic); if (is.null(m)) return("")
  if (exists("amap_cards_html", mode = "function"))
    return(paste0("<style>", AMAP_CARDS_CSS, "</style>",
           "<div class='amap-landscape'><h2>Argument map (from the knowledge graph)</h2>",
           "<p class='doc-meta'>", html_esc(amap_summary_line(m)), " Turn on claim adjudication for speakers, objections, verdicts and the position matrix.</p>",
           amap_cards_html(m, "page", id = "amap-doc"), "</div>"))
  png <- if (isTRUE(picture)) tryCatch(amap_png(m, tempfile(fileext = ".png")), error = function(e) NULL) else NULL
  img <- if (!is.null(png)) { b64 <- jsonlite::base64_enc(readBin(png, "raw", file.info(png)$size)); unlink(png)
    paste0("<p><img alt='Argument map' style='max-width:100%;' src='data:image/png;base64,", b64, "'/></p>",
           "<p class='doc-meta'>Labels are the points' ids, as in the outline below; colours are their types.</p>") } else ""
  paste0("<div class='info-card can-break' style='border-left-color:#1F5FA8;'><h5>Argument map (from the knowledge graph)</h5>",
         "<p class='doc-meta'>", html_esc(amap_summary_line(m)), " Turn on claim adjudication for speakers, objections, verdicts and the position matrix.</p>",
         img, amap_outline_html(m), "</div>")
}
