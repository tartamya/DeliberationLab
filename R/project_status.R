# =============================================================================
# project_status.R -- where a deliberation project stands, step by step
# (the user's request, 2026-12-27: "Problem definition .... not done yet /
# Topic finding ... done / Planner - Done / Participants - not done")
# -----------------------------------------------------------------------------
# project_status(s) reads a plain list describing the project (the app builds
# it from the current debate: a saved debate selected on the Home tab is loaded
# as the current one), so it needs no Shiny and works the same on a saved
# session's contents. One row per step, in the app's order, each with its
# state and a line of detail. No AI call is made.
#
# States: "done", "in progress", "not done yet", "out of date" (done, then
# something it rests on changed), "not used" (an optional step left out).
# =============================================================================

PS_STATE_COLOURS <- c(done = "#2E7D32", `in progress` = "#1565C0", `not done yet` = "#C62828",
                      `out of date` = "#B26A00", `not used` = "#5F6B76", `not available` = "#5F6B76")
PS_STATE_ICONS <- c(done = "circle-check", `in progress` = "spinner", `not done yet` = "circle-xmark",
                    `out of date` = "triangle-exclamation", `not used` = "circle-minus", `not available` = "circle-minus")

.ps_short <- function(x, n = 110) { x <- gsub("[[:space:]]+", " ", trimws(paste(unlist(x %||% ""), collapse = " "))); if (nchar(x) > n) paste0(substr(x, 1, n - 1), "\u2026") else x }
.ps_n <- function(n, one, many = paste0(one, "s")) paste(n, if (n == 1) one else many)
.ps_when <- function(t) if (inherits(t, "POSIXt")) format(t, "%d %b %Y, %H:%M") else ""

#' The project's steps and where each stands.
#' @param s list(name, topic, topic_source ("problem", "topic_finder",
#'   "invention" or ""), tf_issues, tf_doc, prob, inv, plan, plan_topic, agents,
#'   roster_ready, active_dimensions, mode, moderator, objective, n_rounds,
#'   history, running, kg, cae, consensus, rca, saved_as, saved_at, reports_at)
#' @return data.frame(key, step, tab, required, state, detail)
project_status <- function(s) {
  rows <- list()
  add <- function(key, step, tab, required, state, detail = "") rows[[length(rows) + 1L]] <<-
    data.frame(key = key, step = step, tab = tab, required = required, state = state, detail = detail, stringsAsFactors = FALSE)
  topic <- trimws(s$topic %||% "")
  src <- s$topic_source %||% ""
  # A debate saved before the source was recorded: the problem definition sent
  # this very topic to the Planner.
  if (!nzchar(src) && nzchar(topic) && prob_present(s$prob) && identical(trimws(s$prob$used$debate$text %||% ""), topic)) src <- "problem"

  # 1 -- Problem definition (optional)
  p <- s$prob
  if (!prob_present(p)) add("problem", "Problem definition", "Problem", FALSE, "not used", "Optional: define a messy problem precisely before debating it.")
  else {
    nm <- if (nzchar(p$name %||% "")) paste0("\u201c", p$name, "\u201d: ") else ""
    if (!prob_analysed(p)) add("problem", "Problem definition", "Problem", FALSE, "in progress", paste0(nm, "drafted, not analysed yet -- ", .ps_short(p$original, 90)))
    else {
      u <- prob_use_state(p, "debate"); st <- .ps_short(p$analysis$statement %||% p$original, 90)
      meth <- if (pst_present(p)) paste0("; method: ", p$structure$approach$primary$name %||% "none") else ""
      if (u == "current") add("problem", "Problem definition", "Problem", FALSE, "done", paste0(nm, "analysed and sent to the Planner", meth, " -- ", st))
      else if (u == "changed") add("problem", "Problem definition", "Problem", FALSE, "out of date", paste0(nm, "changed after it was sent to the Planner: send it again (Use for the debate)", meth))
      else add("problem", "Problem definition", "Problem", FALSE, "in progress", paste0(nm, "analysed, not sent to the Planner yet", meth, " -- ", st))
    }
  }

  # 2 -- Topic finding (optional)
  o <- if (prob_present(p)) p[["origin"]] else NULL
  nis <- as.integer(s$tf_issues %||% 0L)
  if (identical(src, "topic_finder")) add("topics", "Topic finding", "Topic Finder", FALSE, "done", "The debate's topic came from the Topic Finder's saved topics.")
  else if (!is.null(o)) add("topics", "Topic finding", "Topic Finder", FALSE, "done", paste0("The problem was defined from an issue it found. ", prob_origin_line(o)))
  else if (nis > 0) add("topics", "Topic finding", "Topic Finder", FALSE, "done",
                        paste0(.ps_n(nis, "issue"), " found", if (nzchar(s$tf_doc %||% "")) paste0(" in ", s$tf_doc) else "", "; none used as the topic yet."))
  else add("topics", "Topic finding", "Topic Finder", FALSE, "not used", "Optional: find debatable issues in a document.")

  # 3 -- Invention (optional)
  inv <- s$inv
  if (inv_present(inv)) {
    ideas <- length(inv_active(inv))
    add("invention", "Invention", "Invention", FALSE, if (ideas) "done" else "in progress",
        paste0(inv$type %||% "Invention", if (ideas) paste0(": ", .ps_n(ideas, "idea")) else ": brief set, no ideas yet"))
  } else add("invention", "Invention", "Invention", FALSE, "not used", "Optional: generate and test ideas for a problem.")

  # 4 -- Topic (required)
  if (!nzchar(topic)) add("topic", "Debate topic", "Planner", TRUE, "not done yet", "Type a topic on the Planner tab, or send one from the Problem, Topic Finder or Invention tab.")
  else add("topic", "Debate topic", "Planner", TRUE, "done", paste0(.ps_short(topic, 120),
           switch(src, problem = " (from the problem definition)", topic_finder = " (from the Topic Finder)", invention = " (from the Invention tab)", "")))

  # 5 -- Planner (required)
  pl <- s$plan
  if (is.null(pl)) add("planner", "Planner", "Planner", TRUE, "not done yet", "Run the Planner: it infers the dimensions, experts, questions, a mode and a moderator.")
  else {
    d <- paste0(.ps_n(length(pl$dimensions %||% list()), "dimension"), ", ", .ps_n(length(pl$experts %||% list()), "expert"),
                ", ", .ps_n(length(pl$debate_questions %||% list()), "question"),
                if (nzchar(pl$recommended_mode %||% "")) paste0("; recommends ", pl$recommended_mode) else "")
    stale <- nzchar(s$plan_topic %||% "") && nzchar(topic) && !identical(trimws(s$plan_topic), topic)
    add("planner", "Planner", "Planner", TRUE, if (stale) "out of date" else "done",
        if (stale) paste0("The topic changed after the Planner ran: run it again. (", d, ")") else d)
  }

  # 6 -- Participants / panel (required)
  ag <- s$agents %||% list()
  if (isTRUE(s$roster_ready) && length(ag)) {
    who <- vapply(ag, function(a) paste0(a$name %||% "?", " (", a$role %||% a$role_name %||% "", if (nzchar(a$provider %||% "")) paste0(", ", a$provider) else "", ")"), "")
    add("panel", "Participants / panel", "Participants", TRUE, "done", paste0(.ps_n(length(ag), "participant"), ": ", paste(sub(" \\(, ", " (", who), collapse = "; ")))
  } else if (length(ag)) add("panel", "Participants / panel", "Participants", TRUE, if (isTRUE(s$roster_stale)) "out of date" else "not done yet",
          paste0(.ps_n(length(ag), "participant"),
          if (isTRUE(s$roster_stale)) " on screen, but the Planner ran again after they were built: build them from the new plan, or keep them (Run Deliberation offers both)."
          else " shown: the starter panel, which does not count. Build the participants from the plan (Planner tab), or compose them on the Participants tab."))
  else add("panel", "Participants / panel", "Participants", TRUE, "not done yet",
           if (is.null(pl)) "Run the Planner first, then build the participants from the plan." else "Build the participants from the plan (Planner tab), or compose them on the Participants tab.")

  # 7 -- Dimensions and debate setup (settings: always have values)
  # NULL = the dimension tick-boxes never drawn: the debate uses all the plan's
  # dimensions (as dimensions_txt() in server/10_dimensions.R); character(0) = all unticked.
  dims <- s$active_dimensions
  all_plan <- is.null(dims)
  if (all_plan) dims <- vapply(pl$dimensions %||% list(), function(d) as.character(d$name %||% ""), "")
  add("dimensions", "Dimensions", "Planner", TRUE, if (length(dims)) "done" else "not done yet",
      if (length(dims)) paste0(if (all_plan) paste0("All ", length(dims), " of the plan's dimensions: ") else paste0(.ps_n(length(dims), "dimension"), " active: "),
                               .ps_short(paste(dims, collapse = ", "), 140))
      else if (is.null(pl)) "Set by the Planner (untick any on the Planner tab)." else "No dimension is active: tick at least one (Planner tab).")
  add("setup", "Debate setup", "Debate Setup", TRUE, if (nzchar(s$mode %||% "")) "done" else "not done yet",
      paste0("Mode: ", s$mode %||% "-", "; moderator: ", s$moderator %||% "-", "; objective: ", s$objective %||% "-", "; ", .ps_n(as.integer(s$n_rounds %||% 0L), "round")))

  # 8 -- The deliberation (required)
  h <- s$history %||% list()
  rounds <- if (length(h)) as.integer(max(vapply(h, function(x) as.numeric(x$round %||% 0), 0))) else 0L
  want <- as.integer(s$n_rounds %||% 0L)
  if (isTRUE(s$running)) add("debate", "Deliberation", "Live Debate", TRUE, "in progress", paste0("Running: round ", max(1L, rounds), if (want) paste0(" of ", want) else "", ", ", .ps_n(length(h), "turn"), " so far."))
  else if (!length(h)) add("debate", "Deliberation", "Live Debate", TRUE, "not done yet", "Run the deliberation (Run Deliberation, in the sidebar).")
  else add("debate", "Deliberation", "Live Debate", TRUE, "done",
           paste0(.ps_n(rounds, "round"), if (want && rounds < want) paste0(" of ", want, " (stopped early)") else "", ", ", .ps_n(length(h), "turn")))

  # 9 -- Claim adjudication (optional), the knowledge graph (automatic)
  cae <- s$cae
  if (cae_present(cae) && length(cae$claims)) {
    st <- table(vapply(cae$claims, function(c) tolower(gsub("_", " ", c$resolution_status %||% "proposed")), ""))
    add("claims", "Claim adjudication", "Consensus", FALSE, if (!is.null(cae$completed_at)) "done" else "in progress",
        paste0(.ps_n(length(cae$claims), "claim"), ", ", .ps_n(length(cae$challenges %||% list()), "objection"), " -- ",
               paste(paste0(as.integer(st), " ", names(st)), collapse = ", "), if (is.null(cae$completed_at)) " (not adjudicated in full yet)" else ""))
  } else add("claims", "Claim adjudication", "Consensus", FALSE, "not used", "Optional: turn on claim adjudication (sidebar), or adjudicate the debate on the Consensus > Claims page.")
  nk <- if (is.list(s$kg) && is.data.frame(s$kg$nodes)) nrow(s$kg$nodes) else 0L
  add("kg", "Knowledge graph", "Knowledge Graph", FALSE, if (nk) "done" else if (length(h)) "not available" else "not done yet",
      if (nk) paste0(.ps_n(nk, "node"), ", ", .ps_n(if (is.data.frame(s$kg$edges)) nrow(s$kg$edges) else 0L, "link")) else "Built during the deliberation.")

  # 10 -- Consensus (required)
  con <- s$consensus
  if (is.list(con) && length(con)) {
    rec <- length(con$recommendations %||% list())
    add("consensus", "Consensus", "Consensus", TRUE, "done", paste0("Generated", if (rec) paste0(": ", .ps_n(rec, "recommendation")) else "",
        if (nzchar(con$consensus %||% "")) paste0(" -- ", .ps_short(con$consensus, 100)) else ""))
  } else add("consensus", "Consensus", "Consensus", TRUE, "not done yet",
             if (length(h) && !isTRUE(s$running)) "Generate the consensus (Consensus tab)." else "After the deliberation.")

  # 11 -- Argument map and position matrix (from the claim register)
  if (exists("amap_present", mode = "function") && amap_present(cae)) {
    m <- tryCatch(amap_build(cae, topic), error = function(e) NULL)
    add("amap", "Argument map and position matrix", "Consensus", FALSE, "done", if (is.null(m)) "Available." else amap_summary_line(m))
  } else add("amap", "Argument map and position matrix", "Consensus", FALSE, "not available", "Drawn from the claim register: needs claim adjudication.")

  # 12 -- Root cause (optional)
  r <- s$rca
  if (rca_present(r) && length(r$effects)) {
    na <- sum(vapply(names(r$effects), function(id) !is.null(r$analyses[[id]]), NA))
    add("rca", "Root cause analysis", "Root Cause", FALSE, if (na) "done" else "in progress",
        paste0(.ps_n(length(r$effects), "effect"), " listed, ", na, " analysed"))
  } else add("rca", "Root cause analysis", "Root Cause", FALSE, "not used", "Optional: analyse the causes of the problems and risks the debate raised.")

  # 12b -- Hypotheses and Options (optional; plan steps 2-4): summaries made by
  # the app; recommended when the Problem tab's approach names their methods.
  m <- s$methods %||% character(0); sl <- s$stages %||% list()
  if (!is.null(sl$hypotheses)) add("hypotheses", "Hypotheses and diagnosis", "Hypotheses", FALSE, sl$hypotheses$state, sl$hypotheses$detail)
  else add("hypotheses", "Hypotheses and diagnosis", "Hypotheses", FALSE, "not used",
           if ("hypotheses" %in% m) "Recommended by the Problem tab's approach: test the competing explanations against the evidence."
           else "Optional: test competing explanations against the evidence, then approve the diagnosis.")
  if (!is.null(sl$options)) add("options", "Options and solution", "Options", FALSE, sl$options$state, sl$options$detail)
  else add("options", "Options and solution", "Options", FALSE, "not used",
           if (any(c("mcda", "pareto") %in% m)) "Recommended by the Problem tab's approach: compare the interventions against your criteria."
           else "Optional: compare the interventions against your criteria, then approve one.")

  # 13 -- Saved and reported
  add("saved", "Saved debate", "Home", FALSE, if (inherits(s$saved_at, "POSIXt")) "done" else "not done yet",
      if (inherits(s$saved_at, "POSIXt")) paste0("Saved as \u201c", s$saved_as %||% "", "\u201d, ", .ps_when(s$saved_at)) else "Not saved yet (Saved debates, below).")
  add("reports", "Report bundle", "Export", FALSE, if (inherits(s$reports_at, "POSIXt")) "done" else "not done yet",
      if (inherits(s$reports_at, "POSIXt")) paste0("Written ", .ps_when(s$reports_at)) else "Not written yet in this session (Export tab).")
  out <- do.call(rbind, rows)
  # In the order of the tabs (2026-12-28): find and define, prepare, debate,
  # diagnose and solve, deliver.
  out <- out[order(match(out$key, PS_ORDER)), , drop = FALSE]; rownames(out) <- NULL
  out
}
PS_ORDER <- c("topics", "problem", "topic", "planner", "dimensions", "panel", "setup", "debate", "kg", "consensus",
              "claims", "amap", "rca", "hypotheses", "invention", "options", "saved", "reports")

#' The first required step not done (or out of date), NULL when all are done.
project_next_step <- function(st) {
  k <- which(st$required & st$state %in% c("not done yet", "out of date", "in progress"))
  if (length(k)) st[k[1], ] else NULL
}

#' The status as HTML: one line per step in the "Step .... state" style, a line
#' of detail under each, and the next step at the top.
#' @param go_input the Shiny input id a step's link sets to its tab (NULL: no links)
project_status_html <- function(st, name = "", go_input = NULL) {
  req <- st[st$required, ]; done <- sum(req$state == "done")
  nx <- project_next_step(st)
  head <- paste0("<div class='ps-head'><div class='ps-name'>", html_esc(if (nzchar(name)) name else "Current debate (not saved)"), "</div>",
                 "<div class='ps-progress'><div class='ps-bar' style='width:", round(100 * done / max(1, nrow(req))), "%;'></div></div>",
                 "<div class='ps-sum'>", done, " of ", nrow(req), " required steps done",
                 if (!is.null(nx)) paste0(" -- <b>next: ", html_esc(nx$step), "</b> (", html_esc(nx$tab), " tab)") else " -- <b>all required steps are done</b>", "</div></div>")
  line <- function(i) {
    r <- st[i, ]; col <- PS_STATE_COLOURS[[r$state]]
    label <- if (is.null(go_input)) html_esc(r$step) else
      paste0("<a href='#' class='ps-go' onclick=\"Shiny.setInputValue('", go_input, "', '", html_esc(r$tab), "', {priority: 'event'}); return false;\" title='Open the ",
             html_esc(r$tab), " tab'>", html_esc(r$step), "</a>")
    paste0("<div class='ps-row", if (!r$required) " ps-opt" else "", "'><div class='ps-line'><span class='ps-step'>", label,
           if (!r$required) " <span class='ps-optional'>optional</span>" else "", "</span><span class='ps-dots'></span>",
           "<span class='ps-state' style='color:", col, ";'><i class='fa fa-", PS_STATE_ICONS[[r$state]], "'></i> ", html_esc(r$state), "</span></div>",
           if (nzchar(r$detail)) paste0("<div class='ps-detail'>", html_esc(r$detail), "</div>") else "", "</div>")
  }
  paste0(head, "<div class='ps-list'>", paste(vapply(seq_len(nrow(st)), line, ""), collapse = ""), "</div>")
}

#' The same as text lines (for a log or a copy).
project_status_text <- function(st) {
  w <- max(nchar(st$step)) + 4L
  paste0(st$step, " ", strrep(".", pmax(3L, w - nchar(st$step))), " ", st$state, ifelse(nzchar(st$detail), paste0("\n    ", st$detail), ""))
}

PS_CSS <- "
.ps-head{margin-bottom:10px}
.ps-name{font-weight:600;font-size:1.05rem;margin-bottom:4px}
.ps-progress{height:6px;background:#E6E9EE;border-radius:3px;overflow:hidden}
.ps-bar{height:100%;background:#2E7D32}
.ps-sum{font-size:.9rem;margin-top:4px}
.ps-row{padding:4px 0;border-bottom:1px solid #F0F2F5}
.ps-line{display:flex;align-items:baseline;gap:6px}
.ps-step{white-space:nowrap;font-weight:600}
.ps-opt .ps-step{font-weight:500}
.ps-optional{font-size:.72rem;color:#5F6B76;font-weight:400;border:1px solid #CBD2D9;border-radius:8px;padding:0 5px;margin-left:3px}
.ps-dots{flex:1;border-bottom:2px dotted #B8C0CA;transform:translateY(-3px);min-width:20px}
.ps-state{white-space:nowrap;font-weight:600}
.ps-detail{font-size:.84rem;color:#4A5560;margin:1px 0 0 2px}
.ps-go{color:inherit;text-decoration:none}
.ps-go:hover{text-decoration:underline}
"
