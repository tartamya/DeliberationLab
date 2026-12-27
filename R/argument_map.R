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

# Colours of a claim's status (also the Claims page's badges, app.R).
CAE_STATUS_COLOURS <- c(SUPPORTED = "#2E7D32", CONTRADICTED = "#C62828", CONTESTED = "#B26A00",
                        UNRESOLVED = "#5F6B76", MODIFIED = "#1565C0", WITHDRAWN = "#5F6B76",
                        SUPERSEDED = "#5F6B76", PROPOSED = "#5F6B76", CHALLENGE_REQUIRED = "#5F6B76",
                        UNDER_REVIEW = "#5F6B76")
AMAP_EDGE <- c(supports = "#1F5FA8", attacks = "#D9822B", answers = "#5F6B76", cites = "#2E7D32", position = "#16213E", cross = "#9AA5B1")
# Stances in the matrix: what each means, and its group (for the colour).
AMAP_STANCES <- c(asserted = "for", restated = "for", defended = "for", `cited for` = "for", `no objection` = "for",
                  challenged = "against", `cited against` = "against",
                  revised = "shifted", conceded = "shifted", withdrew = "shifted")
AMAP_GROUP_COLOURS <- c(`for` = "#E3F1E5", against = "#FBE7D6", shifted = "#E4ECF7")
AMAP_RESPONSE_STANCE <- c(DEFEND = "defended", REVISE = "revised", PARTIAL_CONCESSION = "conceded", WITHDRAW = "withdrew")
AMAP_TREE_LINKS <- c("SUPPORTS", "CONTRADICTS")
AMAP_EVIDENCE_PER_CLAIM <- 3L

.amap_short <- function(x, n = 90) { x <- gsub("[[:space:]]+", " ", trimws(x %||% "")); if (nchar(x) > n) paste0(substr(x, 1, n - 1), "\u2026") else x }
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
  q <- .amap_short(topic %||% cae$topic %||% "The question", 200)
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
  list(nodes = nodes, edges = ed,
       counts = list(claims = length(ids), positions = sum(nodes$kind == "position"), arguments = sum(nodes$kind == "argument"),
                     objections = sum(nodes$kind == "objection"), unanswered = sum(nodes$kind == "objection" & !nodes$answered %in% TRUE),
                     evidence = sum(nodes$kind == "evidence"), evidence_not_drawn = extra_ev, cross_links = sum(ed$cross)))
}

#' The map in a line: how many positions, arguments, objections...
amap_summary_line <- function(m) {
  if (is.null(m)) return("No claim register: no argument map.")
  k <- m$counts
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
  col <- ifelse(n$kind == "question", "#16213E", ifelse(n$kind %in% c("position", "argument"),
                unname(CAE_STATUS_COLOURS[ifelse(n$status %in% names(CAE_STATUS_COLOURS), n$status, "PROPOSED")]),
                ifelse(n$kind == "objection", ifelse(n$answered %in% TRUE, "#F3C79C", "#FFFFFF"), "#DDEFE0")))
  esc <- function(x) htmltools::htmlEscape(x %||% "")
  nodes <- data.frame(id = n$id, label = wrap(n$label, ifelse(n$kind == "question", 40, 26)),
    title = paste0("<b>", esc(n$id), "</b> -- ", n$kind, ifelse(nzchar(n$agent), paste0(", by ", esc(n$agent)), ""),
                   ifelse(is.na(n$round), "", paste0(", round ", n$round)), "<br>", esc(n$text),
                   ifelse(n$kind %in% c("position", "argument"), paste0("<br><i>", vapply(n$status, .amap_status_text, ""), "</i>"), ""),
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
    col <- ifelse(n$kind == "question", "#16213E", unname(CAE_STATUS_COLOURS[ifelse(n$status %in% names(CAE_STATUS_COLOURS), n$status, "PROPOSED")]))
    ek <- tree$kind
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
      graphics::legend("topleft", bty = "n", cex = 0.75,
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
  order_kids <- function(v) { k <- n[match(v, n$id), ]; v[order(match(k$kind, c("argument", "objection", "evidence", "position")), k$round, k$id)] }
  out <- list(); visit <- function(id, d) { out[[length(out) + 1L]] <<- list(id = id, depth = d)
    for (c in order_kids(kids[[id]] %||% character(0))) visit(c, d + 1L) }
  visit("Q", 0L); out
}
.amap_line <- function(r) {
  who <- if (nzchar(r$agent)) paste0(" -- ", r$agent, if (!is.na(r$round)) paste0(", round ", r$round) else "") else ""
  switch(r$kind,
    question = paste0("Question: ", r$text),
    position = paste0("Position ", r$id, " [", .amap_status_text(r$status), "]: ", r$text, who, if (nzchar(r$detail)) paste0("; ", r$detail) else ""),
    argument = paste0(if (identical(r$side, "against")) "Against" else "For", " (", r$id, ", ", .amap_status_text(r$status), "): ", r$text, who),
    objection = paste0("Objection", if (nzchar(r$status)) paste0(" (", r$status, ")") else "", ": ", r$text, who, " -- ", r$detail),
    evidence = paste0("Evidence ", if (identical(r$side, "against")) "against" else "for", ": ", r$text, who, " [", r$status, "]"),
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
  order_kids <- function(v) { k <- n[match(v, n$id), ]; v[order(match(k$kind, c("argument", "objection", "evidence", "position")), k$round, k$id)] }
  item <- function(id) {
    r <- n[n$id == id, ]; ch <- order_kids(kids[[id]] %||% character(0))
    col <- if (r$kind %in% c("position", "argument")) CAE_STATUS_COLOURS[[if (r$status %in% names(CAE_STATUS_COLOURS)) r$status else "PROPOSED"]] else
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
                           status = vapply(cl, function(c) c$resolution_status %||% "", ""), stringsAsFactors = FALSE),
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
amap_report_html <- function(cae, topic = NULL, picture = TRUE) {
  m <- amap_build(cae, topic); if (is.null(m)) return("")
  mx <- amap_matrix(cae)
  png <- if (isTRUE(picture)) tryCatch(amap_png(m, tempfile(fileext = ".png")), error = function(e) NULL) else NULL
  img <- if (!is.null(png)) { b64 <- jsonlite::base64_enc(readBin(png, "raw", file.info(png)$size)); unlink(png)
    paste0("<p><img alt='Argument map' style='max-width:100%;' src='data:image/png;base64,", b64, "'/></p>",
           "<p class='doc-meta'>C = claim; \"2/3 obj\" = 2 of its 3 objections not answered; colours are the claims' statuses ",
           "(green supported, red contradicted, amber contested, blue modified, grey not settled). The outline below has the wording, the objections and the evidence.</p>") } else ""
  paste0("<div class='info-card can-break' style='border-left-color:#1F5FA8;'><h5>Argument map</h5>",
         "<p class='doc-meta'>From the claim register: ", html_esc(amap_summary_line(m)), "</p>", img, amap_outline_html(m), "</div>",
         "<div class='info-card can-break' style='border-left-color:#1F5FA8;'><h5>Position matrix</h5>", amap_matrix_html(mx), "</div>")
}

#' The same for the Consensus text.
amap_report_text <- function(cae, topic = NULL) {
  m <- amap_build(cae, topic); if (is.null(m)) return("")
  paste0("## Argument map\n", amap_summary_line(m), "\n\n", paste(amap_outline_text(m), collapse = "\n"),
         "\n\n## Position matrix\n(the participant's latest stance on each claim; \"not asked\" is never agreement)\n",
         paste(amap_matrix_text(amap_matrix(cae)), collapse = "\n"), "\n")
}
