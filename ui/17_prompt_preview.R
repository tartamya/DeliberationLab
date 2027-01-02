# ui/17_prompt_preview.R -- the Prompt Preview tab. app.R puts the parts together into the page.

# ---- Prompt Preview -----------------------------------------------------
UI_PARTS$prompt_preview <- nav_panel(
  "Prompt Preview", icon = icon("eye"),
  card(
    card_header("Exact prompt an agent will receive (no API call)"),
    card_body(
      layout_columns(
        col_widths = c(6, 6),
        selectInput("preview_agent", "Agent", choices = NULL),
        numericInput("preview_round", "Round", value = 1, min = 1, max = 20)
      ),
      h6("SYSTEM"), verbatimTextOutput("preview_system"),
      h6("USER"), verbatimTextOutput("preview_user")
    )
  )
)
