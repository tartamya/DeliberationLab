# =============================================================================
# settings_snapshot.R -- every setting of the app in one text file, for finding
# out why a particular debate project went wrong (the user's request, 2026-12-25)
# -----------------------------------------------------------------------------
# The app (server/33_settings_snapshot.R) gathers the inputs of every tab and a few things the inputs do
# not show (participants, plan, the state of the work, keys, config files,
# versions); this file turns them into readable text, grouped by tab. Written
# when a deliberation starts (diagnostics/), on demand (Settings), and into the
# report bundle.
#
# Never written: any API key -- a key field shows only "(set)" or "(empty)",
# and the keys' section says where each provider's key comes from -- nor an
# email address. The debate's own text (topic, background, rules) IS written:
# a problem often depends on it.
# =============================================================================

# Inputs that are not settings: table and chart state, clicks, client details.
SNAP_SKIP_RX <- paste0("(_rows_(selected|current|all)|_cell_(clicked|edit|info)|_cells_selected|_columns_selected|_state$|",
                       "_search(_columns)?$|_row_last_clicked|^plotly_|^\\.clientValue|_bounds$|_center$|_zoom$|",
                       "^navbar$|_pages$|_selected$|^cancel_job_)")      # (_pages: which sub-tab is open -- navigation, not a setting)
# Inputs whose values must never be written.
SNAP_SECRET_RX <- "(^key_|_key$|api.?key|token|secret|password|keys_remembered|email|mailto|phone)"   # phone: the Billing tab's author
SNAP_MAX_TEXT <- 4000L          # longer text is cut (with a note) -- a pasted document is not a setting

#' The tab each input sits on, read from the interface's source (app_ui_lines():
#' the ui/ files in order; source with a `ui <-` line is read from there to the
#' server): inputs before the first nav_panel are the sidebar's; a panel that is
#' not one of `top_tabs` is a sub-tab ("Consensus > Claims").
#' @return named character (input id -> tab)
snapshot_tab_map <- function(src, top_tabs = character(0)) {
  tab <- "Sidebar"; top <- "Sidebar"; out <- character(0); n <- length(src)
  set_tab <- function(title) if (!length(top_tabs) || title %in% top_tabs) { top <<- title; tab <<- title } else tab <<- paste(top, ">", title)
  in_ui <- !any(grepl("^ui\\s*<-", src))   # the ui/ files alone: all of it is the interface
  for (i in seq_len(n)) {
    ln <- src[i]
    if (!in_ui && grepl("^ui\\s*<-", ln)) in_ui <- TRUE
    if (!in_ui) next
    if (grepl("^server\\s*<-\\s*function", ln)) break                  # the interface ends where the server begins
    m <- regmatches(ln, regexec('nav_panel\\(\\s*"([^"]+)"', ln))[[1]]
    if (length(m) >= 2) set_tab(m[2])
    else if (grepl("nav_panel\\(\\s*$", ln) && i < n) {
      m2 <- regmatches(src[i + 1], regexec('^\\s*"([^"]+)"', src[i + 1]))[[1]]
      if (length(m2) >= 2) set_tab(m2[2])
    }
    ids <- regmatches(ln, gregexpr('(?<![A-Za-z])(?!modalButton)[A-Za-z]+(Input|Button|Buttons|Link|Group)\\(\\s*"[A-Za-z0-9_.]+"', ln, perl = TRUE))[[1]]
    for (x in ids) { id <- sub('^.*"([A-Za-z0-9_.]+)"$', "\\1", x); if (!id %in% names(out)) out[[id]] <- tab }
  }
  out
}
#' The tab of an input the app draws while running (not in the static
#' interface): the tab most of the static inputs with its prefix sit on.
SNAP_PREFIX_TABS <- c(key = "Settings", model = "Debate Setup")   # inputs drawn by the server, by name
.snap_tab_for <- function(id, tab_map) {
  if (id %in% names(tab_map)) return(tab_map[[id]])
  pre <- sub("_.*$", "", id)
  if (pre %in% names(SNAP_PREFIX_TABS)) return(SNAP_PREFIX_TABS[[pre]])
  if (identical(pre, id)) return("Other")
  same <- tab_map[sub("_.*$", "", names(tab_map)) == pre]
  if (!length(same)) return("Other")
  names(sort(table(same), decreasing = TRUE))[1]
}
#' One input's value as text (secrets as "(set)" / "(empty)").
snapshot_value <- function(id, v) {
  if (grepl(SNAP_SECRET_RX, id, ignore.case = TRUE)) {
    set <- !is.null(v) && length(v) && any(nzchar(trimws(as.character(unlist(v)))))
    return(if (set) "(set -- not written)" else "(empty)")
  }
  if (is.null(v) || !length(v)) return("(none)")
  if (is.data.frame(v)) return(if ("name" %in% names(v)) paste0("(file chosen: ", paste(v$name, collapse = ", "), ")") else "(table)")
  if (is.list(v)) v <- unlist(v, use.names = FALSE)
  if (is.logical(v)) return(paste(ifelse(v, "yes", "no"), collapse = ", "))
  v <- as.character(v)
  if (length(v) > 1) return(paste(v, collapse = ", "))
  if (!nzchar(v)) return("(empty)")
  if (nchar(v) > SNAP_MAX_TEXT) v <- paste0(substr(v, 1, SNAP_MAX_TEXT), " [... ", nchar(v) - SNAP_MAX_TEXT, " more characters]")
  if (grepl("\n", v)) paste0("\n", paste0("      | ", strsplit(v, "\n", fixed = TRUE)[[1]], collapse = "\n")) else v
}
#' Is this an input to leave out (internal state, or a button's click count)?
.snap_skip <- function(id, v) grepl(SNAP_SKIP_RX, id, perl = TRUE) || inherits(v, "shinyActionButtonValue")

#' The snapshot as text. `values`: named list of input values; `tab_map`: from
#' snapshot_tab_map(); `tabs`: the tab order; `sections`: named list of extra
#' sections, each a character vector of lines; `header`: lines at the top.
snapshot_text <- function(values, tab_map, tabs = character(0), sections = list(), header = character(0)) {
  keep <- names(values)[!vapply(names(values), function(id) .snap_skip(id, values[[id]]), NA)]
  where <- vapply(keep, .snap_tab_for, "", tab_map = tab_map)
  found <- unique(where)
  subs_of <- function(t) sort(found[startsWith(found, paste0(t, " > "))])
  order_tabs <- unique(c("Sidebar", unlist(lapply(tabs, function(t) c(t, subs_of(t)))), sort(found)))   # a sub-tab right after its tab
  body <- unlist(lapply(order_tabs, function(t) {
    ids <- sort(keep[where == t]); if (!length(ids)) return(NULL)
    c("", paste0("== ", t, " =="), vapply(ids, function(id) paste0("  ", id, ": ", snapshot_value(id, values[[id]])), ""))
  }))
  extra <- unlist(lapply(names(sections), function(s) c("", paste0("== ", s, " =="), paste0("  ", sections[[s]]))))
  paste(c("DELIBERATION LAB -- SETTINGS SNAPSHOT", strrep("=", 38), header, "",
          "The settings of every tab (inputs grouped by tab), then what the tabs do not show.",
          "API keys and email addresses are never written.", body, extra, ""), collapse = "\n")
}

#' This copy of the app: the installer's version, or the git commit of a
#' development copy, or "development copy".
snapshot_app_version <- function(app_dir) {
  v <- file.path(app_dir, "VERSION.txt")
  if (file.exists(v)) return(paste(readLines(v, warn = FALSE), collapse = " "))
  head <- file.path(app_dir, ".git", "HEAD")
  if (file.exists(head)) {
    h <- trimws(readLines(head, warn = FALSE)[1])
    if (startsWith(h, "ref: ")) {
      ref <- sub("^ref: ", "", h); f <- file.path(app_dir, ".git", ref)
      sha <- if (file.exists(f)) trimws(readLines(f, warn = FALSE)[1]) else {
        pk <- file.path(app_dir, ".git", "packed-refs")
        l <- if (file.exists(pk)) grep(paste0(" ", ref, "$"), readLines(pk, warn = FALSE), value = TRUE) else character(0)
        if (length(l)) sub(" .*$", "", l[1]) else "" }
      return(paste0("development copy, branch ", sub("^refs/heads/", "", ref), if (nzchar(sha)) paste0(", commit ", substr(sha, 1, 7)) else ""))
    }
    return(paste0("development copy, commit ", substr(h, 1, 7)))
  }
  "development copy"
}
#' Each configuration file's size, time and fingerprint (secrets files left out).
snapshot_config_files <- function(config_dir) {
  fs <- list.files(config_dir, pattern = "\\.json$", full.names = TRUE)
  vapply(fs, function(f) sprintf("%-28s %7d bytes  %s  md5 %s", basename(f), file.size(f),
                                 format(file.mtime(f), "%Y-%m-%d %H:%M"), substr(digest::digest(file = f, algo = "md5"), 1, 12)), "")
}
#' The folder for snapshots written automatically; DELIB_DIAG_DIR overrides it (tests).
snapshot_dir <- function(app_dir) Sys.getenv("DELIB_DIAG_DIR", unset = file.path(app_dir, "diagnostics"))
