# =============================================================================
# amap_cards.R -- the argument map and the position matrix in the design note's
# look (Interactive deliberation design note, screens 2, 3 and 5; the user's
# request, 2026-12-27)
# -----------------------------------------------------------------------------
# HTML and CSS cards, no graph library: a dark question box; white position
# cards with the speaker and round on top, the wording, and the status; tinted
# argument cards, "Supports." (blue) and "Attacks." (orange), joined by
# right-angle connectors (solid blue / dashed orange); a dashed box for an
# objection not answered yet; a legend strip below.
#
#   screen: a left-to-right tree. Past AMAP_COLLAPSE_AT claims (screen 5) only
#           the positions show, each with "N arguments, M not answered"; one
#           branch is open at a time, its most contested arguments first, then
#           "Show N more"; a search box and filters (All / Contested / Not
#           answered). A few lines of JavaScript (AMAP_CARDS_JS, loaded once in
#           the page head) do this in the browser, with no call to the server.
#   page:   the same tree for the Consensus PDF, on its own landscape page:
#           every branch open (paper cannot be clicked), the full wording (nor
#           hovered), scaled down to the page's width when the tree is deep.
#
# Works on both maps: from the claim register (amap_build) and from the
# knowledge graph (amap_kg_build: no speakers or statuses, so the card says the
# point's type and round instead). View only: asking participants, adding claims
# and the right-hand panel come with Interactive mode.
# =============================================================================

# Participants' marks: the validated categorical palette (dataviz reference
# palette, light mode), in fixed order -- a participant keeps its colour for the
# whole debate (order of first appearance). Names stay in the text colour; the
# colour is a dot beside them (identity is never colour alone).
AMAP_SEAT_COLOURS <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")

#' Each speaker's colour, in order of first appearance (names -> hex).
amap_seat_colours <- function(agents) {
  a <- unique(agents[nzchar(agents)])
  stats::setNames(AMAP_SEAT_COLOURS[(seq_along(a) - 1L) %% length(AMAP_SEAT_COLOURS) + 1L], a)
}

.amc_esc <- function(x) htmltools::htmlEscape(x %||% "")
.amc_cap <- function(x) if (nzchar(x)) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x))) else x

# Each node's counts: arguments below it (for and against, objections) and how
# many are not answered (objections without a response).
.amc_counts <- function(m) {
  n <- m$nodes; kids <- split(n$id[!is.na(n$parent)], n$parent[!is.na(n$parent)])
  args <- function(id) { k <- kids[[id]] %||% character(0); k <- k[n$kind[match(k, n$id)] %in% c("argument", "objection")]
                         c(k, unlist(lapply(k, args))) }
  res <- lapply(n$id, function(id) { a <- args(id); list(args = length(a), open = sum(n$kind[match(a, n$id)] == "objection" & !n$answered[match(a, n$id)] %in% TRUE)) })
  stats::setNames(res, n$id)
}
# How contested a point is (for "most contested first"): its status, the
# attacks on it and the objections not answered.
.amc_heat <- function(m, id, counts) {
  n <- m$nodes; r <- n[n$id == id, ]
  kids <- n[n$parent %in% id, ]
  (r$status %in% c("CONTESTED", "CONTRADICTED", "CHALLENGE_REQUIRED")) * 3 + sum(kids$side %in% "against") + counts[[id]]$open
}

# One card.
.amc_card <- function(m, r, colours, counts, collapsed = FALSE, actions = FALSE) {
  kg <- identical(m$source, "kg")
  kind <- r$kind; side <- r$side %||% NA
  cls <- switch(kind, question = "am-q", position = "am-pos",
                argument = if (identical(side, "against")) "am-att" else if (identical(side, "context")) "am-ctx" else "am-sup",
                objection = if (isTRUE(r$answered)) "am-att" else "am-att am-open", evidence = "am-ev", "am-pos")
  # the selected card's bar: copy its full text (the app's screen only; the
  # user's request, 2026-12-27: Copy alone, no hand-off buttons)
  acts <- if (isTRUE(actions)) paste0("<div class='am-acts'>",
    "<button type='button' onclick='amapCopy(this, event)' title='Copy the full text'>Copy</button></div>") else ""
  if (kind == "question") return(if (!isTRUE(actions)) paste0("<div class='am-card am-q'>", .amc_esc(r$text), "</div>")
                                 else paste0("<div class='am-card am-q' title='", .amc_esc(m$question %||% r$text), "' onclick='amapSelect(this)'>", .amc_esc(r$text), acts, "</div>"))
  lead <- switch(kind, argument = if (identical(side, "against")) "Attacks." else if (identical(side, "context")) paste0(.amc_cap(.amap_kg_rel(r$ktype %||% "Context")), if (!is.na(r$relation %||% NA)) paste0(" (", r$relation, ")") else "", ".") else "Supports.",
                 objection = "Objection.", evidence = if (identical(side, "against")) "Evidence against." else "Evidence.", "")
  who <- if (nzchar(r$agent)) paste0("<span class='am-dot' style='background:", colours[[r$agent]] %||% "#5F6B76", ";'></span><b>", .amc_esc(r$agent), "</b>")
         else if (kg && kind %in% c("position", "argument") && !identical(side, "context")) paste0("<b>", .amc_esc(.amc_cap(.amap_kg_rel(r$ktype %||% ""))), "</b>") else ""
  rnd <- if (!is.na(r$round)) paste0(if (nzchar(who)) ", " else "", "round ", r$round) else ""
  head <- paste0("<div class='am-head'>", if (nzchar(lead)) paste0("<span class='am-lead'>", .amc_esc(lead), "</span> ") else "", who, rnd,
                 paste0(" <span class='am-id ", if (kg) "am-id-kg" else "am-id-reg", "'>", .amc_esc(r$id), "</span>"), "</div>")   # the id chip in the source's colour (K... / CLM-...)
  st <- if (kind %in% c("position", "argument") && nzchar(r$status %||% "")) {
          col <- CAE_STATUS_COLOURS[[if (r$status %in% names(CAE_STATUS_COLOURS)) r$status else "PROPOSED"]]
          paste0("<div class='am-status' style='color:", col, ";'>", .amc_esc(.amc_cap(.amap_status_text(r$status))), "</div>") }
        else if (kind == "objection") paste0("<div class='am-status'", if (!isTRUE(r$answered)) " style='color:#5F6B76;'" else "", ">",
                                              .amc_esc(if (isTRUE(r$answered)) .amc_cap(r$detail) else "Not answered yet"), "</div>")
        else if (kind == "evidence" && nzchar(r$status %||% "")) paste0("<div class='am-status am-small'>", .amc_esc(.amc_cap(r$status)), "</div>") else ""
  cnt <- counts[[r$id]]
  more <- if (collapsed && kind == "position") paste0("<div class='am-count'>", cnt$args, if (cnt$args == 1) " argument" else " arguments",
                                                       if (cnt$open) paste0(", ", cnt$open, " not answered") else "", "</div>") else ""
  also <- if (kind == "position" && nzchar(r$detail) && !kg) paste0("<div class='am-small'>", .amc_esc(.amc_cap(r$detail)), "</div>") else ""
  paste0("<div class='am-card ", cls, "' title='", .amc_esc(r$text), "' onclick='amapSelect(this)'>", head,
         "<div class='am-text'>", .amc_esc(r$text), "</div>", st, also, more, acts, "</div>")
}

#' The map as cards.
#' @param m a map from amap_build() or amap_kg_build()
#' @param mode "screen" (collapsible past AMAP_COLLAPSE_AT claims) or "page" (static, all open: the PDF)
#' @param id the container's id (unique on the page)
#' @param first how many arguments an open branch shows before "Show N more"
#' @param actions the selected card offers Copy (the app)
amap_cards_html <- function(m, mode = c("screen", "page"), id = "amap", first = 3L, actions = FALSE) {
  mode <- match.arg(mode)
  actions <- isTRUE(actions) && mode == "screen"
  if (is.null(m)) return("")
  n <- m$nodes; counts <- .amc_counts(m)
  colours <- amap_seat_colours(n$agent[order(n$round)])
  kids <- split(n$id[!is.na(n$parent)], n$parent[!is.na(n$parent)])
  large <- mode == "screen" && m$counts$claims > AMAP_COLLAPSE_AT
  order_kids <- function(v, parent) {
    if (!length(v)) return(v)
    k <- n[match(v, n$id), ]
    base <- order(match(k$kind, c("position", "argument", "objection", "evidence")), k$round, match(k$id, n$id))
    if (parent == "Q") return(v[base])
    heat <- vapply(v, function(x) .amc_heat(m, x, counts), 0)
    v[order(match(k$kind, c("argument", "objection", "evidence")), -heat, k$round)]   # most contested first
  }
  node <- function(id, depth) {
    r <- n[n$id == id, ]; ch <- order_kids(kids[[id]] %||% character(0), id)
    link <- if (r$kind %in% c("argument", "objection")) (if (identical(r$side, "for")) "am-l-sup" else if (identical(r$side, "context")) "am-l-ctx" else "am-l-att")
            else if (r$kind == "evidence") "am-l-ev" else "am-l-pos"
    attrs <- if (r$kind == "position") paste0(" data-pos='1' data-contested='", as.integer(.amc_heat(m, id, counts) > 0), "' data-open='", as.integer(counts[[id]]$open > 0), "'") else ""
    kid_html <- if (length(ch)) {
      items <- vapply(seq_along(ch), function(i) {
        h <- node(ch[i], depth + 1L)
        if (large && depth >= 1L && i > first) sub("^<div class='am-node", "<div class='am-node am-more", h) else h
      }, "")
      extra <- if (large && depth >= 1L && length(ch) > first)
        paste0("<div class='am-node am-l-pos am-morebtn'><button type='button' class='am-show' onclick='amapMore(this)'>Show ", length(ch) - first, " more</button></div>") else ""
      paste0("<div class='am-kids'>", paste(items, collapse = ""), extra, "</div>")
    } else ""
    paste0("<div class='am-node ", link, if (large && r$kind == "position") " am-closed" else "", "'", attrs, ">",
           .amc_card(m, r, colours, counts, collapsed = large, actions = actions), kid_html, "</div>")
  }
  root <- n[n$id == "Q", ]
  tops <- order_kids(kids[["Q"]] %||% character(0), "Q")
  body <- paste0("<div class='am-tree'><div class='am-node am-root'>", .amc_card(m, root, colours, counts, actions = actions),   # the question can be copied too
                 "<div class='am-kids'>", paste(vapply(tops, node, "", depth = 1L), collapse = ""), "</div></div></div>")
  # page: the tree's width (question 190px, then 250px cards and 28px connectors a
  # level) scaled to a landscape A4 page's ~1040px
  zoom <- if (mode == "page") { w <- 190 + max(amap_depth(m)) * 278 + 20; if (w > AMAP_PAGE_PX) round(AMAP_PAGE_PX / w, 3) else 1 } else 1
  npos <- length(tops); ncont <- sum(vapply(tops, function(x) .amc_heat(m, x, counts) > 0, NA)); nopen <- sum(vapply(tops, function(x) counts[[x]]$open > 0, NA))
  tools <- if (large) paste0(
    "<div class='am-tools'><input type='search' class='am-find' placeholder='Find a claim' oninput='amapFind(this)'>",
    "<button type='button' class='am-filter am-on' data-f='all' onclick='amapFilter(this)'>All ", npos, "</button>",
    "<button type='button' class='am-filter' data-f='contested' onclick='amapFilter(this)'>Contested ", ncont, "</button>",
    "<button type='button' class='am-filter' data-f='open' onclick='amapFilter(this)'>Not answered ", nopen, "</button></div>") else ""
  legend <- paste0("<div class='am-legend'><span><i class='am-lg am-lg-sup'></i>Supports</span><span><i class='am-lg am-lg-att'></i>Attacks</span>",
                   if (!identical(m$source, "kg")) "<span><i class='am-lg am-lg-open'></i>Not answered yet</span>" else "<span><i class='am-lg am-lg-ctx'></i>Assumption, question, method</span>",
                   if (mode == "screen") paste0("<span class='am-hint'>", if (large) "The most contested arguments come first. Click a position to open its branch." else "Hover a card for its full wording.", "</span>") else "", "</div>")
  who <- if (length(colours)) paste0("<div class='am-seats'>", paste0("<span><span class='am-dot' style='background:", colours, ";'></span>", .amc_esc(names(colours)), "</span>", collapse = ""), "</div>") else ""
  paste0("<div class='am-wrap am-", mode, if (large) " am-large" else "", "' id='", .amc_esc(id), "'", if (zoom < 1) paste0(" style='zoom:", zoom, ";'") else "", ">",
         tools, who, body, legend, "</div>")
}

# ---- the position matrix in the note's look (screen 3) ------------------------------------
# My stance words, in the note's words (the full history stays in the tooltip).
AMAP_NOTE_STANCE <- c(asserted = "Made this claim", restated = "Agrees", defended = "Agrees", `cited for` = "Agrees", `no objection` = "Agrees",
                      challenged = "Disagrees", `cited against` = "Disagrees", revised = "Partly agrees", conceded = "Partly agrees", withdrew = "Withdrew")
AMAP_NOTE_TINT <- c(`Made this claim` = "#E6EEF8", Agrees = "#E6EEF8", Disagrees = "#FDF1E6", `Partly agrees` = "#F0F2F5", Withdrew = "#F0F2F5")

#' The matrix as the note's table: claims as rows, participants as columns.
amap_matrix_cards_html <- function(mx, max_text = 120) {
  if (is.null(mx) || !length(mx$agents)) return("")
  colours <- amap_seat_colours(mx$agents)
  asked <- sum(nzchar(mx$cells)); total <- length(mx$cells)
  head <- paste0("<tr><th class='am-mx-claim'>Claim</th>", paste0("<th style='border-top:4px solid ", colours[mx$agents], ";'>",
                 "<span class='am-dot' style='background:", colours[mx$agents], ";'></span>", .amc_esc(mx$agents), "</th>", collapse = ""), "</tr>")
  rows <- vapply(seq_len(nrow(mx$claims)), function(i) {
    id <- mx$claims$id[i]; st <- mx$claims$status[i]
    stl <- if (nzchar(st)) paste0("<div class='am-small' style='color:", CAE_STATUS_COLOURS[[if (st %in% names(CAE_STATUS_COLOURS)) st else "PROPOSED"]], ";'>",
                                  .amc_esc(.amc_cap(.amap_status_text(st))), "</div>") else ""
    cells <- vapply(mx$agents, function(a) {
      s <- mx$cells[id, a]
      if (!nzchar(s)) return("<td><div class='am-notasked'>Not asked</div></td>")
      w <- AMAP_NOTE_STANCE[[s]] %||% .amc_cap(s)
      maker <- identical(a, mx$claims$proposer[i] %||% "")                     # the claim's own maker keeps "Made this claim"
      if (maker && w != "Made this claim") {                                  # agreeing again is still just "made this claim"; a shift is noted
        sub <- if (identical(AMAP_STANCES[[s]] %||% "", "for")) "" else paste0("made this claim, then ", s); w <- "Made this claim"
      } else sub <- if (w != .amc_cap(s) && w != "Made this claim") s else ""
      paste0("<td style='background:", AMAP_NOTE_TINT[[w]] %||% "#F0F2F5", ";' title='", .amc_esc(mx$details[id, a]), "'><b>", .amc_esc(w), "</b>",
             if (nzchar(sub)) paste0("<div class='am-small'>", .amc_esc(sub), "</div>") else "", "</td>")
    }, "")
    paste0("<tr><td class='am-mx-claim'><span class='am-id am-id-reg'>", .amc_esc(id), "</span> ", .amc_esc(.amap_short(mx$claims$text[i], max_text)), stl, "</td>",
           paste(cells, collapse = ""), "</tr>")
  }, "")
  paste0("<div class='am-mx'><div class='am-mx-top'>", total - asked, " of ", total, " positions not asked yet</div>",
         "<table class='am-mx-table'>", head, paste(rows, collapse = ""), "</table>",
         "<div class='am-small' style='margin-top:6px;'>A cell is the participant's latest stance on the claim (its history in the tooltip). ",
         "\"Not asked\" means the participant did not address the claim -- never agreement. Automatic debates keep one confidence per turn, so no confidence per claim is shown.</div></div>")
}

AMAP_PAGE_PX <- 1040   # a landscape A4 page's printable width at 96 px an inch, 10 mm margins

AMAP_CARDS_CSS <- "
.am-wrap{font-family:system-ui,-apple-system,'Segoe UI',Roboto,'Helvetica Neue','Noto Sans','Liberation Sans',Arial,sans-serif;font-size:13.5px;color:#16213E;margin:6px 0 4px 0}
.am-screen{overflow-x:auto;padding-bottom:6px}
.am-tree .am-node{display:flex;align-items:center;position:relative}
.am-tree .am-kids{display:flex;flex-direction:column;padding-left:28px;position:relative}
.am-tree .am-kids::before{content:'';position:absolute;left:0;top:50%;width:14px;border-top:2px solid #9AA5B1}
.am-tree .am-kids>.am-node{padding:6px 0}
.am-tree .am-kids>.am-node::before{content:'';position:absolute;left:-14px;top:50%;width:14px;border-top:2px solid #9AA5B1}
.am-tree .am-kids>.am-node::after{content:'';position:absolute;left:-14px;top:0;bottom:0;border-left:2px solid #9AA5B1}
.am-tree .am-kids>.am-node:first-child::after{top:50%}
.am-tree .am-kids>.am-node:last-child::after{bottom:50%}
.am-tree .am-kids>.am-node:only-child::after{display:none}
.am-tree .am-kids>.am-l-sup::before{border-top:2px solid #1F5FA8}
.am-tree .am-kids>.am-l-att::before{border-top:2px dashed #D9822B}
.am-tree .am-kids>.am-l-ctx::before{border-top:2px solid #9AA5B1}
.am-tree .am-kids>.am-l-ev::before{border-top:2px dotted #2E7D32}
.am-card{box-sizing:border-box;width:250px;flex:none;border:1px solid #CBD2D9;border-radius:9px;background:#fff;padding:9px 12px;cursor:default;line-height:1.35}
.am-card.am-q{width:190px;background:#1F3A5F;color:#fff;border:none;font-weight:600;font-size:14.5px;padding:14px 16px}
.am-card.am-sup{background:#EEF4FB;border-color:#BFD3EA}
.am-card.am-att{background:#FDF1E6;border-color:#F3C9A2}
.am-card.am-ctx{background:#F3F5F7;border-color:#D5DAE0}
.am-card.am-ev{width:220px;background:#F2F8F3;border-color:#C9DFCD;font-size:12.5px}
.am-card.am-open{border:2px dashed #8A96A3;background:#fff}
.am-card.am-sel{border:3px solid #1F5FA8;padding:7px 10px}
.am-head{font-size:12px;color:#3D4A57;margin-bottom:2px}
.am-lead{font-weight:700}
.am-sup .am-lead{color:#1F5FA8}.am-att .am-lead{color:#B0520F}.am-ev .am-lead{color:#2E7D32}.am-ctx .am-lead{color:#5F6B76}
.am-id{color:#8A96A3;font-size:11px;margin-left:4px;white-space:nowrap}
.am-id-kg,.am-id-reg{border-radius:4px;padding:0 4px;font-weight:600}
.am-id-kg{color:#0F5F58;background:#E3F4F1}
.am-id-reg{color:#1F3A5F;background:#E6EDF6}
.am-dot{display:inline-block;width:9px;height:9px;border-radius:50%;margin-right:5px;vertical-align:baseline}
.am-text{font-size:13.5px}
.am-screen .am-text{display:-webkit-box;-webkit-line-clamp:4;-webkit-box-orient:vertical;overflow:hidden}
.am-tree>.am-root{align-items:flex-start}
.am-tree>.am-root>.am-card.am-q{margin-top:6px}
.am-tree>.am-root>.am-kids::before{top:34px}
.am-tree>.am-root>.am-kids>.am-node:first-child::after{top:34px}
.am-tree>.am-root>.am-kids>.am-node:only-child::after{display:block;top:34px;bottom:50%}
.am-status{font-weight:700;font-size:12.5px;margin-top:3px;color:#B26A00}
.am-small{font-size:11.5px;color:#5F6B76}
.am-count{font-size:12px;color:#5F6B76;margin-top:3px}
.am-legend{display:flex;flex-wrap:wrap;gap:18px;align-items:center;border-top:1px solid #E6E9EE;margin-top:10px;padding-top:8px;font-size:12.5px;color:#3D4A57}
.am-legend .am-hint{margin-left:auto;color:#5F6B76}
.am-lg{display:inline-block;width:24px;height:0;vertical-align:middle;margin-right:6px}
.am-lg-sup{border-top:3px solid #1F5FA8}.am-lg-att{border-top:3px dashed #D9822B}.am-lg-ctx{border-top:3px solid #9AA5B1}
.am-lg-open{width:16px;height:11px;border:2px dashed #8A96A3;border-radius:3px}
.am-seats{display:flex;flex-wrap:wrap;gap:14px;font-size:12.5px;margin:2px 0 8px 0;color:#3D4A57}
.am-tools{display:flex;gap:8px;flex-wrap:wrap;margin-bottom:8px}
.am-find{flex:1;min-width:180px;border:1px solid #CBD2D9;border-radius:7px;padding:5px 9px}
.am-filter,.am-show{border:1px solid #CBD2D9;background:#fff;border-radius:7px;padding:5px 11px;font-weight:600;color:#1F3A5F;cursor:pointer}
.am-filter.am-on{background:#2B5F8F;color:#fff;border-color:#2B5F8F}
.am-show{width:250px;color:#2B5F8F}
.am-more{display:none!important}
.am-showall>.am-more{display:flex!important}
.am-showall>.am-morebtn{display:none!important}
.am-large .am-pos{cursor:pointer}
.am-large .am-closed>.am-kids{display:none}
.am-hide{display:none!important}
.am-acts{display:none;gap:6px;margin-top:7px;flex-wrap:wrap}
.am-sel .am-acts{display:flex}
.am-acts button{border:1px solid #9DB3CC;background:#fff;color:#1F3A5F;border-radius:6px;padding:2px 8px;font-size:12px;font-weight:600;cursor:pointer}
.am-acts button:hover{background:#EEF4FB}
.am-page .am-card{break-inside:avoid;page-break-inside:avoid}
.am-page{-webkit-print-color-adjust:exact;print-color-adjust:exact}
@page amap { size: A4 landscape; margin: 10mm; }
.amap-landscape{page:amap;page-break-before:always;break-before:page}
.amap-landscape h2{border-top:none;margin:0 0 4px 0;padding-top:0}
.amap-landscape .doc-meta{margin:0 0 6px 0}
.amap-landscape .am-mx-h{page-break-before:always;break-before:page;margin-top:0}
.am-mx{font-family:system-ui,-apple-system,'Segoe UI',Roboto,'Helvetica Neue','Noto Sans','Liberation Sans',Arial,sans-serif;color:#16213E}
.am-mx-top{text-align:right;font-size:12.5px;color:#3D4A57;margin-bottom:6px}
.am-mx-table{width:100%;border-collapse:collapse;font-size:13px}
.am-mx-table th{background:#F3F5F8;text-align:left;padding:8px 10px;font-weight:600}
.am-mx-table td{padding:8px 10px;border-top:1px solid #E6E9EE;vertical-align:top}
.am-mx-claim{min-width:240px;max-width:420px}
.am-notasked{border:1.5px dashed #8A96A3;border-radius:6px;padding:4px 8px;text-align:center;color:#3D4A57}
"

# The browser side: select a card, open one branch at a time, show the rest of a
# branch, find and filter (large maps). Loaded once in the page head.
AMAP_CARDS_JS <- "
window.amapSelect = function(card){
  var wrap = card.closest('.am-wrap'); if(!wrap) return;
  wrap.querySelectorAll('.am-sel').forEach(function(c){ c.classList.remove('am-sel'); });
  card.classList.add('am-sel');
  if(wrap.classList.contains('am-large') && card.classList.contains('am-pos')){
    var node = card.parentElement, was = node.classList.contains('am-closed');
    wrap.querySelectorAll('.am-tree > .am-root > .am-kids > .am-node[data-pos]').forEach(function(n){ n.classList.add('am-closed'); });
    if(was) node.classList.remove('am-closed');
  }
};
window.amapMore = function(btn){ btn.closest('.am-kids').classList.add('am-showall'); };
// The selected card's bar: copy its full text.
window.amapCopy = function(btn, ev){
  if(ev) ev.stopPropagation();
  var t = btn.closest('.am-card').getAttribute('title') || '';
  var say = function(w, ms){ btn.textContent = w; clearTimeout(btn._amT); btn._amT = setTimeout(function(){ btn.textContent = 'Copy'; }, ms); };
  var done = function(){ say('Copied', 1200); };
  var old = function(){   // a page that is not a secure context, or a refused clipboard
    var a = document.createElement('textarea'); a.value = t; a.style.position = 'fixed'; a.style.opacity = '0'; document.body.appendChild(a);
    a.select(); var ok = false; try{ ok = document.execCommand('copy'); }catch(e){} document.body.removeChild(a);
    if(ok) done(); else say('Copy failed', 1500);
  };
  if(navigator.clipboard && window.isSecureContext){ navigator.clipboard.writeText(t).then(done, old); return; }
  old();
};
window.amapApply = function(wrap){
  var q = (wrap.querySelector('.am-find') || {value: ''}).value.toLowerCase().trim();
  var on = wrap.querySelector('.am-filter.am-on'); var f = on ? on.getAttribute('data-f') : 'all';
  wrap.querySelectorAll('.am-tree > .am-root > .am-kids > .am-node[data-pos]').forEach(function(n){
    var ok = (f === 'all') || (f === 'contested' && n.getAttribute('data-contested') === '1') || (f === 'open' && n.getAttribute('data-open') === '1');
    if(ok && q) ok = n.textContent.toLowerCase().indexOf(q) >= 0;
    n.classList.toggle('am-hide', !ok);
  });
};
window.amapFind = function(inp){ amapApply(inp.closest('.am-wrap')); };
window.amapFilter = function(btn){
  var wrap = btn.closest('.am-wrap');
  wrap.querySelectorAll('.am-filter').forEach(function(b){ b.classList.remove('am-on'); });
  btn.classList.add('am-on'); amapApply(wrap);
};
"

#' A stand-alone argument map document (the Knowledge Graph tab's downloads):
#' the screen's cards on landscape pages for the PDF, or the interactive page
#' (the same click-to-open branches, search and filters) for the HTML.
amap_document_html <- function(m, topic = "", subtitle = "", interactive = FALSE) {
  if (is.null(m)) return("")
  if (!nzchar(trimws(topic %||% ""))) topic <- m$question %||% ""   # the topic box may be empty: the map's own question
  css <- paste0("@page { size: A4 landscape; margin: 10mm; }\n",
    "body{margin:", if (interactive) "24px" else "0", ";background:#fff;color:#16213E;",
    "font-family:system-ui,-apple-system,'Segoe UI',Roboto,'Helvetica Neue','Noto Sans','Liberation Sans',Arial,sans-serif}\n",
    ".amd-head{border-left:6px solid #F2A600;background:#FFF6E5;padding:10px 14px;border-radius:6px;margin-bottom:10px}\n",
    ".amd-k{font-size:12px;font-weight:700;color:#8A5A00;text-transform:uppercase;letter-spacing:.04em}\n",
    ".amd-topic{font-size:18px;font-weight:600;margin:2px 0}\n.amd-sub,.amd-sum{font-size:12.5px;color:#3D4A57}\n", AMAP_CARDS_CSS)
  head <- paste0("<div class='amd-head'><div class='amd-k'>Argument map</div><div class='amd-topic'>", .amc_esc(topic), "</div>",
                 if (nzchar(subtitle)) paste0("<div class='amd-sub'>", .amc_esc(subtitle), "</div>") else "",
                 "<div class='amd-sum'>", .amc_esc(amap_summary_line(m)), "</div></div>")
  paste0("<!DOCTYPE html><html><head><meta charset='utf-8'><title>Argument map</title><style>", css, "</style>",
         if (interactive) paste0("<script>", AMAP_CARDS_JS, "</script>") else "", "</head><body>",
         head, amap_cards_html(m, if (interactive) "screen" else "page", id = "amap-doc"), "</body></html>")
}
