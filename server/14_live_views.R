# server/14_live_views.R -- Live Debate views, cost accounting, the argument map, the topic banner.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Live views ---------------------------------------------------------
  output$live_header <- renderText({
    if (isTRUE(rv$running)) paste0("Running... current speaker: ", rv$current_speaker %||% "-")
    else if (length(rv$history) > 0) "Deliberation complete" else "Not started"
  })
  output$conversation_view <- renderUI({
    if (length(rv$history) == 0) return(p("No deliberation yet. Configure and click Run Deliberation."))
    tags$div(lapply(rv$history, function(h) {
      is_err <- grepl("^\\[ERROR", trimws(h$text))
      conf <- h$confidence %||% NA
      chips <- if (isTRUE(input$cae_show_chips) && cae_present(rv$cae)) {
        cl <- Filter(function(c) identical(c$source_turn$agent, h$agent) && identical(c$source_turn$round, as.integer(h$round)),
                     rv$cae$claims)
        if (length(cl)) tags$div(style = "margin-top:4px;", lapply(cl, function(c) tags$span(style = "margin-right:4px;",
          title = c$current_text, cae_badge_id(c))))
      }
      tags$div(class = if (is_err) "turn-card turn-error" else "turn-card",
        tags$div(class = "turn-head",
                 paste0("Round ", h$round, " -- ", h$agent, " (", h$provider, ")"),
                 if (!is.na(conf)) tags$span(class = "conf-badge", paste0("conf ", conf, "%")),
                 if (length(h$cae_tasks)) tags$span(class = "small text-muted", style = "margin-left:6px;",
                                                     paste0("assigned: ", paste(h$cae_tasks, collapse = "; "))),
                 if (length(h$arg_feedback)) tags$span(class = "small text-muted", style = "margin-left:6px;",
                                                        paste0("asked to repair: ", paste(h$arg_feedback, collapse = "; ")))),
        tags$div(class = "turn-body", h$text), chips)
    }))
  })
  output$moderator_view <- renderUI({
    if (length(rv$history) == 0) return(p("No moderator summaries yet."))
    rounds <- sort(unique(vapply(rv$history, function(h) h$round, numeric(1))))
    cards <- lapply(rounds, function(r) {
      entries <- Filter(function(h) h$round == r && !is.null(h$moderator), rv$history)
      if (length(entries) == 0) return(NULL)
      m <- entries[[length(entries)]]$moderator
      info_card(paste("Round", r),
        tags$p(tags$b("Group confidence: "), paste0(m$group_confidence_pct %||% "NA", "%")),
        labelled_list("Agreements", m$agreements),
        labelled_list("Disagreements", m$disagreements),
        labelled_list("New hypotheses", m$new_hypotheses),
        labelled_list("Fallacies", m$fallacies),
        if (length(m$argument_issues)) labelled_list("Reasoning flags (checked against the transcript)", arg_round_lines(m)),
        tags$p(tags$b("Uncertainty: "), m$uncertainty %||% ""))
    })
    tags$div(Filter(Negate(is.null), cards))
  })
  # Per-agent line colours. plotly's default qualitative palette is Set2, which
  # caps at 8 -- a 9+ agent roster (one click via the participant library) made
  # every render warn and interpolate. Same Set2 look up to 8 agents; beyond
  # that, distinct hues from base R's hcl palette, which scales to any n.
  agent_palette <- function(agents) {
    n <- length(unique(agents))
    set2 <- c("#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3",
              "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3")
    if (n <= length(set2)) set2[seq_len(max(n, 1))] else grDevices::hcl.colors(n, "Dark 3")
  }
  output$plot_confidence <- renderPlotly({
    df <- rv$analytics; req(df, nrow(df) > 0)
    plot_ly(df, x = ~round, y = ~confidence, color = ~agent, colors = agent_palette(df$agent),
            type = "scatter", mode = "lines+markers") |>
      plotly::layout(yaxis = list(title = "Confidence %"), xaxis = list(title = "Round"))
  })
  output$plot_novelty <- renderPlotly({
    df <- rv$analytics; req(df, nrow(df) > 0)
    plot_ly(df, x = ~round, y = ~novelty, color = ~agent, colors = agent_palette(df$agent),
            type = "scatter", mode = "lines+markers") |>
      plotly::layout(yaxis = list(title = "Novelty"), xaxis = list(title = "Round"))
  })

  # ---- Cost / token accounting -------------------------------------------
  usage_df <- reactive(usage_to_df(rv$usage_log, cfg$pricing))
  observeEvent(input$reset_cost, {
    rv$usage_log <- list()
    showNotification("Meter cleared. The permanent ledger still has every call.", type = "message")
  })
  ledger_now <- reactive({
    input$ledger_refresh; rv$usage_log; rv$inv; jobs$list             # re-read after new calls
    tryCatch(usage_read(), error = function(e) usage_read(tempfile()))
  })
  # ---- Argument map and position matrix (Consensus tab; R/argument_map.R) ----
  amap_now <- reactive(tryCatch(amap_for(rv$cae, rv$kg, input$topic), error = function(e) NULL))   # the register's map, else the knowledge graph's
  output$amap_summary <- renderUI({
    m <- amap_now()
    if (is.null(m)) return(tags$div(class = "gate-box", tags$p(class = "gate-title", icon("circle-info"), " Nothing to map yet."),
      tags$p("The map is drawn from the claim register (claim adjudication: sidebar, or the Claims page) or, without one, from the knowledge graph the moderator builds each round. Run the deliberation first.")))
    tagList(if (identical(m$source, "kg")) claim_strip_kg(fallback = TRUE) else claim_strip_reg(),
            p(tags$b("Argument map: "), amap_summary_line(m)))
  })
  output$amap_cards <- renderUI({ m <- amap_now(); req(m); HTML(amap_cards_html(m, "screen", id = "amap-consensus", actions = TRUE)) })
  output$amap_matrix_view <- renderUI({
    if (!amap_present(rv$cae)) return(p(class = "text-muted", "The position matrix needs the claim register: it records who said what. The knowledge graph does not."))
    HTML(amap_matrix_cards_html(amap_matrix(rv$cae)))
  })
  # The Knowledge Graph tab's second view: the same graph as an argument map.
  kg_amap_now <- reactive(tryCatch(amap_kg_build(rv$kg, input$topic), error = function(e) NULL))
  # Two kinds of claims, told apart wherever they are shown (the user's request,
  # 2026-12-27): the knowledge graph's are the moderator's notes after each
  # round, not checked; the claim register's are extracted from the transcript
  # and graded by an independent judge. Each view says which it shows, in its
  # colour (www/custom.css .claim-src-*); the map's id chips match (K... / CLM-...).
  claim_strip <- function(cls, label, ...) tags$div(class = paste("claim-src", cls), tags$div(class = "claim-src-label", label), tags$div(class = "claim-src-text", ...))
  claim_strip_kg <- function(fallback = FALSE) {
    nd <- rv$kg$nodes
    n <- if (is.data.frame(nd) && nrow(nd)) sum(nd$type %in% "Claim") else 0L
    rd <- if (n) suppressWarnings(max(as.integer(nd$round[nd$type %in% "Claim"]), na.rm = TRUE)) else NA
    claim_strip("claim-src-kg", "Moderator's notes \u00b7 not checked",
      if (fallback) "This map is drawn from the knowledge graph because the debate has not been adjudicated, so its claims are the moderator's notes after each round. "
      else "The claims here are the moderator's notes after each round. ",
      "They carry no speakers or verdicts and are not checked against evidence. ",
      "Ids K1, K2\u2026 on the argument map. ",
      tags$span(class = "claim-src-count", if (n) sprintf("%d claim%s noted%s.", n, if (n == 1) "" else "s", if (is.finite(rd)) paste0(" up to round ", rd) else "") else "None noted yet."), " ",
      if (fallback) "Adjudicate it (Claims page) for the judged map, its speakers and the position matrix."
      else if (cae_present(rv$cae)) "The judged claims are on Consensus \u203a Claims."
      else "To have the claims judged, adjudicate the debate (Consensus \u203a Claims).")
  }
  claim_strip_reg <- function() {
    cae <- rv$cae
    n <- if (cae_present(cae)) length(cae$claims) else 0L
    k <- if (n) length(cae_in_scope(cae)) else 0L
    claim_strip("claim-src-reg", "Adjudicated claims \u00b7 judged",
      "Claims from the claim register: extracted from the transcript round by round, each with its speaker, then graded by an independent judge ",
      "(a provider not on the panel) against the objections and the evidence; fixed rules set its status. Ids CLM-\u2026 ",
      tags$span(class = "claim-src-count", if (n) sprintf("%d claim%s, %d in scope.", n, if (n == 1) "" else "s", k) else "None yet: adjudicate the debate below."), " ",
      "The moderator's own notes are on the Knowledge Graph tab.")
  }
  output$kg_source_strip <- renderUI(claim_strip_kg())
  output$cae_source_strip <- renderUI(claim_strip_reg())
  output$kg_amap_summary <- renderUI({
    m <- kg_amap_now()
    if (is.null(m)) return(p(class = "text-muted", "No claims in the knowledge graph yet: the moderator adds them after each round."))
    p(tags$b("Argument map: "), amap_summary_line(m))
  })
  output$kg_amap_cards <- renderUI({ m <- kg_amap_now(); req(m); HTML(amap_cards_html(m, "screen", id = "amap-kg", actions = TRUE)) })
  # The Knowledge Graph tab's map to download: a PDF (landscape pages, as on
  # screen) and an interactive HTML page. No usage or cost in either.
  kg_amap_sub <- function() paste0("From the knowledge graph of the current debate, ", format(Sys.time(), "%d %b %Y, %H:%M"), ".")
  output$dl_kg_amap_pdf <- downloadHandler(
    filename = function() out_filename("ArgumentMap", "pdf"),
    content = function(file) {
      ensure_writable(file); m <- kg_amap_now(); sub <- kg_amap_sub()
      pdf_or_text(file, function() amap_document_html(m, input$topic %||% "", sub),
                  function() paste(c(amap_summary_line(m), "", amap_outline_text(m)), collapse = "\n"),
                  title = paste("Argument map:", input$topic %||% ""), subtitle = sub, plain = isTRUE(rv$running))
    })
  output$dl_kg_amap_html <- downloadHandler(
    filename = function() out_filename("ArgumentMap", "html"),
    content = function(file) {
      ensure_writable(file)
      writeLines(enc2utf8(amap_document_html(kg_amap_now(), input$topic %||% "", kg_amap_sub(), interactive = TRUE)), file, useBytes = TRUE)
    })
  # The topic banner at the top of every tab.
  output$topic_banner <- renderUI({
    t <- trimws(input$topic %||% "")
    if (!nzchar(t)) return(tags$div(class = "topic-banner topic-banner-empty", icon("circle-info"),
      " No debate topic yet: write one on the Planner tab, or send one from the Problem, Topic Finder or Invention tab."))
    tags$div(class = "topic-banner", title = t, tags$span(class = "tb-label", "Debate topic"), tags$span(class = "tb-text", t))
  })

