# ui/19_call_timings.R -- the Call timings tab. app.R puts the parts together into the page.

# ---- Call timings ---------------------------------------------------------
UI_PARTS$call_timings <- nav_panel(
  "Call timings", icon = icon("stopwatch"),
  card(
    card_header("How long each AI request took"),
    card_body(
      div(class = "timing-controls",
          selectInput("tm_scope", "Process", choices = c("Latest activity since the app started" = "__latest__",
                                                          "Everything today" = "__today__"), width = "420px"),
          radioButtons("tm_y", "Height of each point", inline = TRUE,
                       choices = c("Seconds to complete" = "seconds", "Seconds per 1,000 output tokens" = "per1k")),
          checkboxInput("tm_log", "Log scale", FALSE),
          checkboxInput("tm_split", "One panel per provider", FALSE),
          downloadButton("tm_pdf", "Download PDF (chart and tables)", class = "btn-sm btn-outline-primary")),
      tags$p(tags$b(textOutput("tm_headline", inline = TRUE))),
      plotlyOutput("tm_plot", height = 440),
      helpText("One point per request, in the order made, coloured and shaped by provider; a dark × marks a request that failed. ",
               "The time is from sending the request to the full reply, retries and their waits included -- the time you wait. ",
               "Bands mark the stages (Planning, Round 1, Consensus, ...). Hover a point for its details. ",
               "Updates live while a process runs: between turns in a debate, continuously for background jobs and the Workbench. ",
               "Seconds per 1,000 output tokens separates a slow provider from a long answer."),
      tags$h6("Where the waiting went, by provider (largest first)"), tableOutput("tm_summary"),
      tags$h6("Slowest requests"), tableOutput("tm_slowest")
    )
  )
)
