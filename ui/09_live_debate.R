# ui/09_live_debate.R -- the Live Debate tab. app.R puts the parts together into the page.

# ---- Live Debate --------------------------------------------------------
UI_PARTS$live_debate <- nav_panel(
  "Live Debate", icon = icon("comments"),
  layout_columns(
    col_widths = c(7, 5),
    card(card_header(textOutput("live_header")), card_body(
      uiOutput("cae_live_strip"),
      checkboxInput("cae_show_chips", "Show claim ids in the transcript", value = FALSE),
      uiOutput("conversation_view"))),
    card(card_header("Moderator (per round)"), card_body(uiOutput("moderator_view")))
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(card_header("Confidence"), card_body(plotlyOutput("plot_confidence", height = 260))),
    card(card_header("Novelty"), card_body(plotlyOutput("plot_novelty", height = 260)))
  ),
  card(
    card_header("Call timings of this debate (live)"),
    card_body(
      plotlyOutput("debate_timing_plot", height = 280),
      div(class = "small text-muted", textOutput("debate_timing_line", inline = TRUE), " ",
          actionLink("go_timings_debate", "Bottlenecks in detail"))
    )
  ),
  card(
    card_header("Token usage & cost of this debate"),
    # fillable = FALSE: in a fill container a table gets a fixed 400 px box and the
    # rest spills over what follows (the user saw buttons over the ledger, 2026-12-24).
    card_body(fillable = FALSE,
      uiOutput("cost_summary"),
      div(downloadButton("dl_debate_usage", "This debate's calls (CSV)", class = "btn-sm"),
          actionButton("reset_cost", "Clear this meter", class = "btn-sm"),
          span(class = "text-muted", style = "font-size:85%; margin-left:8px;",
               "Every AI request, as the provider reported it, priced at the rates in config/pricing.json. ",
               "Clearing the meter does not touch the permanent ledger (Settings > Token and cost ledger).")),
      br(),
      DTOutput("cost_table")
    )
  )
)
