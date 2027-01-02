# ui/14_invention.R -- the Invention tab. app.R puts the parts together into the page.

# ---- Invention ----------------------------------------------------------
# The Invention Engine, phase 1 (R/invention_engine.R; design in
# docs/Invention_Engine_Design.md): widen out -- many ideas from different
# seats, with structured methods -- then narrow down: merge duplicates, check
# the literature for prior art, seats vote (never for their own), and the
# rules build the shortlist. Its record (`inv`) is separate from debates.
UI_PARTS$invention <- nav_panel(
  "Invention", icon = icon("lightbulb"),
  layout_columns(
    col_widths = c(5, 7),
    card(
      card_header("1. Kind of invention and problem"),
      card_body(
        fillable = FALSE,
        selectInput("inv_type", "Kind of invention", width = "100%",
                    choices = c(stats::setNames(inv_type_names(CONFIG), inv_type_names(CONFIG)), "Custom (describe it)" = ".custom")),
        uiOutput("inv_type_info"),
        conditionalPanel("input.inv_type == '.custom'",
          textAreaInput("inv_custom_desc", "Describe the kind of invention", rows = 2, width = "100%",
                        placeholder = "e.g. a kitchen tool for Indian cooking; a board-game mechanic; a crop-rotation practice"),
          actionButton("inv_custom_draft", "Draft a profile", class = "btn-sm"),
          uiOutput("inv_custom_view")),
        textAreaInput("inv_problem", "The problem", rows = 4, width = "100%",
                      placeholder = paste("What needs solving, for whom, and why today's answers fall short.",
                                          "Or leave it empty and attach documents: Draft the brief then frames the problem from them.")),
        uiOutput("inv_from_problem"),   # the Problem tab's definition (R/problem_engine.R)
        fileInput("inv_docs", "Documents (optional): papers, complaints, field notes", multiple = TRUE,
                  accept = c(".pdf", ".docx", ".txt", ".md")),
        uiOutput("inv_docs_info"),
        layout_columns(col_widths = c(6, 6),
          selectInput("inv_provider", "Judge (brief, merging, prior art)", choices = NULL),
          selectInput("inv_model", "Judge model", choices = NULL)),
        actionButton("inv_brief_btn", "Draft the brief", class = "btn-primary"),
        uiOutput("inv_brief_status"),
        helpText("Or fill in the brief yourself and go straight to step 3.")
      )
    ),
    card(
      card_header("2. Brief (edit it before generating)"),
      card_body(fillable = FALSE, uiOutput("inv_brief_ui"))
    )
  ),
  card(
    card_header("3. Generate and check ideas"),
    card_body(
      fillable = FALSE,
      layout_columns(col_widths = c(6, 2, 2, 2),
        checkboxGroupInput("inv_providers", "Providers for the seats (seats are spread across them; different models give more different ideas)",
                           choices = NULL, inline = TRUE),
        numericInput("inv_n1", "Ideas per seat", 3, min = 1, max = 5),
        numericInput("inv_n2", "Combined ideas per seat", 2, min = 0, max = 3),
        numericInput("inv_short", "Shortlist size", 6, min = 2, max = 12)),
      checkboxInput("inv_online", "Search the literature for prior art (sends search terms to Crossref, Semantic Scholar and, with a key, OpenAlex)",
                    value = TRUE, width = "100%"),
      uiOutput("inv_seats_view"),
      div(style = "margin:4px 0 8px 0;",
          actionButton("inv_shuffle", "Shuffle providers", icon = icon("shuffle"), class = "btn-sm btn-outline-secondary",
                       title = "Deal the ticked providers to different seats; each provider keeps its number of seats")),
      div(actionButton("inv_run", "Generate and check ideas", class = "btn-primary"), uiOutput("inv_estimate", inline = TRUE)),
      uiOutput("inv_job_status"),
      tags$details(class = "timing-fold", open = NA,
        tags$summary("Call timings of this run (live)"),
        plotlyOutput("inv_timing_plot", height = 250),
        div(class = "small text-muted", textOutput("inv_timing_line", inline = TRUE), " ",
            actionLink("go_timings_inv", "Bottlenecks in detail"))),
      helpText("Your problem and the ideas go to the AI providers chosen here, and search terms go to the literature services. ",
               "For something you may want to patent, keep a dated record first, and prefer providers whose terms do not allow ",
               "training on your inputs. 'No close match' means not found in the literature searched -- not that the idea is new.")
    )
  ),
  card(
    card_header("4. Ideas"),
    card_body(
      fillable = FALSE,
      uiOutput("inv_summary"),
      DTOutput("inv_table"),
      div(style = "margin-top:6px;",
          actionButton("inv_toggle", "Add to / remove from shortlist", class = "btn-sm"),
          downloadButton("inv_pdf", "Report (PDF)", class = "btn-sm"),
          downloadButton("inv_md", "Report (Markdown)", class = "btn-sm"),
          downloadButton("inv_csv", "Ideas (CSV)", class = "btn-sm"),
          actionButton("inv_reset", "New invention run", class = "btn-sm btn-outline-secondary")),
      # Manual cross-pollination after a run (inv_combine): checked like the run's
      # ideas, but never voted on -- so unranked; the user shortlists it or not.
      div(style = "margin-top:10px;padding:8px 10px;border:1px solid #e3e3e3;border-radius:4px;",
        tags$b("Combine ideas yourself"),
        helpText("Select 2 to 4 ideas in the table (Ctrl-click or Shift-click) and combine them into one new idea. ",
                 "It is checked for duplicates and, when the literature search is ticked in step 3, for prior art -- but it is ",
                 "not voted on, so it stays unranked: shortlist it yourself if you want it. About 3-5 AI calls, a few cents, ",
                 "1-3 minutes with the search."),
        layout_columns(col_widths = c(4, 8),
          selectInput("inv_comb_seat", "Combined by", choices = c("Automatic (a seat that wrote none of them)" = ""), width = "100%"),
          textInput("inv_comb_note", "Direction (optional)", width = "100%",
                    placeholder = "e.g. use the sensor of the first with the pricing of the second")),
        actionButton("inv_combine", "Combine selected ideas", class = "btn-sm btn-primary"),
        uiOutput("inv_comb_status")),
      uiOutput("inv_detail")
    )
  )
)
