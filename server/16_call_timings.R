# server/16_call_timings.R -- the Call timings tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # ---- Call timings (R/timings.R): read live from the ledger ---------------
  # Polls the ledger folder's file times (cheap) and re-reads only on a change;
  # polling stops by itself while no timing chart is on screen.
  timing_ledger <- reactivePoll(1500, session,
    checkFunc = function() {
      fs <- list.files(usage_dir(), pattern = "^ledger_.*[.]csv$", full.names = TRUE)
      if (!length(fs)) return("")
      i <- file.info(fs); paste(nrow(i), sum(i$size), max(i$mtime))
    },
    valueFunc = function() tryCatch(usage_read(since = Sys.time() - 7 * 86400), error = function(e) usage_read(tempfile())))
  timing_scope_df <- function(scope) tryCatch(timing_frame(timing_ledger(), scope), error = function(e) timing_frame(usage_read(tempfile())))
  debate_timings <- reactive({
    id <- if (length(Filter(function(r) identical(r$debate_id, rv$debate_id), rv$usage_log)) || isTRUE(rv$running)) rv$debate_id
          else rv$next_debate_id                                       # before the first run: the planning calls
    timing_scope_df(list(type = "context", context_type = "debate", context_id = id %||% ""))
  })
  inv_timings <- reactive({ rv$inv$created_at                         # a new run: follow it at once
    timing_scope_df(list(type = "context", context_type = "invention", context_id = inv_usage_id())) })
  output$debate_timing_plot <- renderPlotly(timing_plot(debate_timings(), compact = TRUE))
  output$debate_timing_line <- renderText(timing_headline(debate_timings()))
  output$inv_timing_plot <- renderPlotly(timing_plot(inv_timings(), compact = TRUE))
  output$inv_timing_line <- renderText(timing_headline(inv_timings()))
  observe({
    ch <- timing_contexts(timing_ledger())
    cur <- isolate(input$tm_scope)
    updateSelectInput(session, "tm_scope", choices = c("Latest activity since the app started" = "__latest__", "Everything today" = "__today__", ch),
                      selected = if (!is.null(cur) && cur %in% c("__latest__", "__today__", ch)) cur else "__latest__")
  })
  tm_df <- reactive({
    sc <- input$tm_scope %||% "__latest__"
    scope <- if (identical(sc, "__latest__")) list(type = "latest", since = APP_STARTED) else if (identical(sc, "__today__")) list(type = "today")
             else { k <- strsplit(sc, "|", fixed = TRUE)[[1]]; list(type = "context", context_type = k[1], context_id = paste(k[-1], collapse = "|")) }
    timing_scope_df(scope)
  })
  output$tm_headline <- renderText({
    df <- tm_df()
    if (!nrow(df) && identical(input$tm_scope %||% "__latest__", "__latest__"))
      return("No AI requests since the app started. Earlier processes are in the Process list.")
    timing_headline(df)
  })
  output$tm_plot <- renderPlotly(timing_plot(tm_df(), y = input$tm_y %||% "seconds", log = isTRUE(input$tm_log),
                                             by_provider = isTRUE(input$tm_split)))
  output$tm_summary <- renderTable(timing_summary(tm_df()), striped = TRUE, spacing = "xs", na = "", digits = 1)
  output$tm_slowest <- renderTable(timing_slowest(tm_df()), striped = TRUE, spacing = "xs", na = "", digits = 1)
  # The PDF follows the view on screen: the process, the height, log scale, panels.
  tm_scope_label <- reactive({
    df <- tm_df(); sc <- input$tm_scope %||% "__latest__"
    if (identical(sc, "__today__")) return(paste("Everything on", format(Sys.Date(), "%d %b %Y")))
    if (!nrow(df)) return("No requests yet")
    type <- c(debate = "Debate", invention = "Invention run", topic_finder = "Topic Finder", workbench = "Workbench",
              maintenance = "Key tests and other")
    ct <- df$context_type[1]
    paste0(if (ct %in% names(type)) type[[ct]] else ct, if (nzchar(df$context_label[1])) paste0(": ", df$context_label[1]) else "")
  })
  output$tm_pdf <- downloadHandler(
    filename = function() {
      slug <- substr(gsub("[^a-z0-9]+", "-", tolower(tm_scope_label())), 1, 50)
      paste0("call-timings_", gsub("^-|-$", "", slug), "_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".pdf")
    },
    content = function(file) {
      ensure_writable(file)
      df <- tm_df()
      tryCatch(timing_pdf(df, file, title = "Call timings", subtitle = tm_scope_label(),
                          note = paste("written", format(Sys.time(), "%d %b %Y %H:%M")), y = input$tm_y %||% "seconds",
                          log = isTRUE(input$tm_log), by_provider = isTRUE(input$tm_split)),
               error = function(e) { log_event("ERROR", paste("Call timings PDF failed:", conditionMessage(e))); stop(e) })
    })
  open_timings <- function(scope) { go_tab("Call timings"); updateSelectInput(session, "tm_scope", selected = scope) }
  observeEvent(input$go_timings_debate, open_timings(paste0("debate|", rv$debate_id %||% rv$next_debate_id)))
  observeEvent(input$go_timings_inv, open_timings(paste0("invention|", inv_usage_id())))

  output$ledger_totals <- renderUI({
    d <- ledger_now(); if (!nrow(d)) return(p(class = "text-muted", "No requests recorded yet."))
    month <- d[substr(d$time, 1, 7) == format(Sys.Date(), "%Y-%m"), , drop = FALSE]
    p(tags$b(sprintf("$%.4f", sum(d$cost_usd, na.rm = TRUE))), sprintf(" over %s requests in all", format(nrow(d), big.mark = ",")),
      span(class = "text-muted", sprintf("  \u2022  this month $%.4f (%s requests)", sum(month$cost_usd, na.rm = TRUE), nrow(month))))
  })
  output$ledger_table <- renderDT({
    sm <- usage_summary(ledger_now())
    show <- data.frame(When = substr(sm$first, 1, 16), What = gsub("_", " ", sm$context_type), Subject = substr(sm$context_label, 1, 70),
                       Requests = sm$calls, `Input tok` = sm$prompt_tokens, `Output tok` = sm$completion_tokens,
                       `Cost (USD)` = sprintf("$%.5f", sm$cost_usd),
                       Flags = paste0(ifelse(sm$unreported > 0, paste0(sm$unreported, " without usage; "), ""),
                                      ifelse(sm$unpriced > 0, paste0(sm$unpriced, " unpriced; "), ""),
                                      ifelse(sm$failed > 0, paste0(sm$failed, " failed"), "")),
                       check.names = FALSE, stringsAsFactors = FALSE)
    # A narrow column on the Settings tab: compact rows, and the table scrolls sideways rather than squashing its columns.
    DT::formatStyle(datatable(show, rownames = FALSE, class = "compact stripe", options = list(pageLength = 10, dom = "tip", order = list(), scrollX = TRUE)),
                    c("When", "What", "Requests", "Input tok", "Output tok", "Cost (USD)"), `white-space` = "nowrap") |>   # the subject alone wraps,
      DT::formatStyle("Subject", `min-width` = "240px")                                                          # in lines of a few words
  })
  output$dl_ledger <- downloadHandler(
    filename = function() out_filename("UsageLedger", "csv"),
    content = function(file) { ensure_writable(file); utils::write.csv(ledger_now(), file, row.names = FALSE) })
  output$dl_debate_usage <- downloadHandler(
    filename = function() out_filename("DebateUsage", "csv"),
    content = function(file) { ensure_writable(file); utils::write.csv(usage_to_df(rv$usage_log, cfg$pricing), file, row.names = FALSE) })
  output$cost_summary <- renderUI({
    df <- usage_df()
    if (nrow(df) == 0) return(p(class = "text-muted", "No AI calls for this debate yet."))
    f <- function(x) format(round(sum(x, na.rm = TRUE)), big.mark = ",")
    total <- sum(df$cost, na.rm = TRUE)
    prep <- df$phase %in% "preparation"
    n_unrep <- sum(df$status %in% "no_usage_reported")
    n_unpriced <- sum(!df$priced & !df$status %in% c("app_cache", "failed"), na.rm = TRUE)
    n_failbill <- sum(df$status %in% "failed_billed")
    flag <- function(n, txt) if (n > 0) tags$li(style = "color:#B26A00;", sprintf(txt, n, if (n > 1) "s" else ""))
    tags$div(
      tags$span(style = "font-size:150%; font-weight:600; color:#2C5F8A;", sprintf("$%.4f", total)),
      tags$span(class = "text-muted", style = "margin-left:10px;",
                sprintf("%s AI requests%s  \u2022  %s input tokens (%s cached)  \u2022  %s output tokens (%s reasoning)",
                        nrow(df), if (any(prep)) sprintf(", incl. preparation $%.4f", sum(df$cost[prep], na.rm = TRUE)) else "",
                        f(df$prompt_tokens), f(df$cached_prompt_tokens), f(df$completion_tokens), f(df$reasoning_tokens))),
      if (n_unrep + n_unpriced + n_failbill > 0) tags$ul(class = "small", style = "margin:6px 0 0 0;",
        flag(n_unrep, "%d request%s with no usage reported by the provider: its cost is unknown and NOT in the total."),
        flag(n_unpriced, "%d request%s on a model with no price in config/pricing.json: costed at the default rate."),
        flag(n_failbill, "%d failed request%s that still used (and was billed for) tokens: included in the total."))
    )
  })
  output$cost_table <- renderDT({
    bd <- cost_breakdown(usage_df())
    if (nrow(bd) > 0) bd$cost_usd <- sprintf("$%.5f", bd$cost_usd)
    datatable(bd, rownames = FALSE, options = list(dom = "t", pageLength = 50),
              colnames = c("Call type", "Requests", "From app cache", "Input tok", "of which cached", "Output tok",
                           "of which reasoning", "Usage not reported", "Cost (USD)"))
  })

