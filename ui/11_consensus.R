# ui/11_consensus.R -- the Consensus tab. app.R puts the parts together into the page.

# ---- Consensus ----------------------------------------------------------
UI_PARTS$consensus <- nav_panel(
  "Consensus", icon = icon("handshake"),
  # Two pages: the synthesis (as before) and the claim register from the
  # Claim Adjudication Engine (R/claim_*.R). They sit together because the
  # synthesis will consume the adjudicated statuses (CAE step 4).
  navset_card_underline(
    id = "consensus_pages",
    nav_panel("Synthesis",
      uiOutput("consensus_gate_box"),
      div(
        actionButton("run_consensus", "Generate Consensus", class = "btn-primary"),
        actionButton("copy_consensus", "Copy to clipboard", icon = icon("clipboard")),
        downloadButton("dl_consensus_pdf", "PDF")
      ),
      checkboxInput("include_plan_in_consensus",
                    "Include the deliberation plan in the consensus report (PDF & clipboard)", value = TRUE),
      checkboxInput("include_kg_consensus",
                    "Append the knowledge graph as a landscape page (PDF only; adds a few seconds)", value = FALSE),
      uiOutput("run_integrity_card"),
      uiOutput("unsourced_card"),
      uiOutput("dimension_coverage_card"),
      uiOutput("dim_judge_box"),
      uiOutput("debate_quality_card"),
      uiOutput("consensus_view")
    ),
    # Repeat runs (R/replicates.R): the same debate run again by the app's own loop and
    # synthesis, and what the runs agree on. The studies of 31 Dec 2026 found a single
    # verdict label unreliable (an identical rerun changed it in four modes of five).
    nav_panel("Replicates", div(class = "claims-page",
      p(class = "text-muted small",
        "Runs this debate again, with the same plan, participants and settings, and compares the syntheses. ",
        "A single debate is one sample: in our tests an identical rerun often changed the verdict while the substance held. ",
        "What every run recommends is the robust core; what appears in one run only may be chance. ",
        "This debate (run 1) is kept as it is, with any work done on it; the repeats are stored with it and go into the Consensus PDF."),
      layout_columns(col_widths = c(3, 9),
        numericInput("rep_n", "Extra runs", value = 2, min = 1, max = REP_MAX_EXTRA, step = 1),
        uiOutput("rep_estimate")),
      div(actionButton("run_replicates", "Run replicates", class = "btn-primary", icon = icon("clone")),
          actionButton("stop_replicates", "Stop", class = "btn-outline-danger", icon = icon("stop"))),
      uiOutput("rep_progress"),
      uiOutput("rep_view"))),
    # Methods and reproducibility (R/methods_record.R; the user's request, 1 Jan 2027): the nine
    # questions a reader asks of an experiment, answered from the protocol recorded at the run's
    # start and what the run produced; the human review is recorded here.
    nav_panel("Methods", div(class = "claims-page",
      p(class = "text-muted small",
        "What a reader needs to judge or repeat this debate: the models, the prompts, the material, web access, how references were checked, ",
        "the round structure, how the consensus was reached, replicate runs and human review. Filled in from what actually ran; a gap is marked, never filled. ",
        "It also goes into the Consensus PDF."),
      div(downloadButton("dl_methods_pack", "Reproducibility pack (.txt)", class = "btn-sm btn-outline-secondary"),
          span(class = "small text-muted", style = "margin-left:8px;", "The record, the settings, the shared material and every seat's system prompt in full.")),
      uiOutput("methods_view"),
      card(card_header(icon("user-check"), " Human review"), card_body(
        p(class = "small text-muted", "Record who reviewed this debate. Nothing here is checked by the app: it is your statement, and the report quotes it."),
        textAreaInput("hr_names", "Reviewers, one per line (name -- role)", rows = 2, width = "100%", placeholder = "Dr A. Rao -- health economist"),
        radioButtons("hr_independent", NULL, inline = TRUE, choices = c("Independent: not involved in setting up or running this debate" = "yes",
                                                                        "Involved in the debate" = "no"), selected = "yes"),
        checkboxGroupInput("hr_reviewed", "What they reviewed", inline = TRUE,
                           choices = c("the transcript" = "transcript", "the references" = "references", "the claim rulings" = "claims", "the consensus" = "consensus")),
        layout_columns(col_widths = c(3, 9), dateInput("hr_date", "Date", value = Sys.Date()),
                       textAreaInput("hr_findings", "Findings", rows = 2, width = "100%")),
        div(actionButton("hr_save", "Save the review", class = "btn-sm btn-primary"), actionButton("hr_clear", "Clear it", class = "btn-sm btn-outline-secondary")))))),
    # The page sits in a fillable card (navset_card_underline). Left as fill
    # items, its parts -- the claims table above all -- were squeezed to the
    # height they had before adjudication, and once the claims arrived the table
    # overflowed onto the methodology audit below. A plain div takes its natural
    # height, and the card scrolls.
    # The argument map and the position matrix (design note "Interactive
    # deliberation", step 3: view only), drawn from the claim register.
    nav_panel("Argument map", div(class = "claims-page",
      p(class = "text-muted small",
        "Drawn from the claim register (turn on claim adjudication during the debate, or adjudicate it on the Claims page) or, without one, from the knowledge graph. ",
        "The map runs from the question to the positions, then to the arguments for and against, the objections (a dashed box while not answered) ",
        "and the evidence cited. Past 15 claims, click a position to open its branch. Hover a card for its full wording. Both also go into the Consensus PDF."),
      uiOutput("amap_summary"),
      uiOutput("amap_cards"),
      tags$h6(style = "margin-top:14px;", "Position matrix"),
      uiOutput("amap_matrix_view"))),
    nav_panel("Claims", div(class = "claims-page",
      uiOutput("cae_source_strip"),   # whose claims these are: the register's, judged (2026-12-27)
      p(class = "text-muted small",
        "Adjudicates the current debate claim by claim: extracts what was asserted, challenged, answered and cited ",
        "(one AI call per round), then an independent judge -- a provider that was NOT on the panel -- grades each ",
        "claim and fixed rules decide its status. To adjudicate a saved debate, load it first (Sessions)."),
      layout_columns(col_widths = c(3, 3, 3, 3),
        selectInput("cae_level", "Level", choices = c("Light (critical claims)" = "light",
                                                      "Standard (critical + material)" = "standard",
                                                      "Thorough (all claims)" = "thorough"), selected = "standard"),
        selectInput("cae_provider", "Judge (not on the panel)", choices = NULL),
        selectInput("cae_model", "Judge model", choices = NULL),
        div(style = "padding-top: 1.9rem;", actionButton("cae_run", "Adjudicate this debate", class = "btn-primary"))),
      uiOutput("cae_estimate"),
      uiOutput("cae_job_status"),
      uiOutput("cae_summary"),
      layout_columns(col_widths = c(4, 8),
        selectInput("cae_filter", "Show", choices = c("All claims" = "all", "In scope" = "scope",
                                                      "Supported" = "SUPPORTED", "Contradicted" = "CONTRADICTED",
                                                      "Contested" = "CONTESTED", "Unresolved" = "UNRESOLVED",
                                                      "Narrowed / withdrawn" = "changed",
                                                      "Not adjudicated" = "procedural")),
        div(style = "padding-top: 1.9rem; text-align: right;",
            downloadButton("cae_csv", "Claims CSV", class = "btn-sm"))),
      DT::DTOutput("cae_table"),
      uiOutput("cae_detail"),
      # Methodology Auditor, step 1 (R/methodology_auditor.R): is the research
      # behind the key sources adequate for the claims it is cited for?
      tags$hr(),
      h5("Methodology audit of key evidence"),
      p(class = "text-muted small",
        "Audits the most consequential sources of the adjudicated claims: research design, sampling and power, ",
        "measurement, controls, statistics, interpretation and reproducibility, then an adversarial pass. It reads ",
        "a full text you attach (e.g. the study under debate), else the open-access full text from Europe PMC, else ",
        "the abstract -- and says which. The auditor does not decide claim statuses. Runs in the background."),
      layout_columns(col_widths = c(3, 3, 2, 4),
        selectInput("mth_provider", "Auditor (preferably not on the panel)", choices = NULL),
        selectInput("mth_model", "Auditor model", choices = NULL),
        numericInput("mth_max", "Sources", value = 5, min = 1, max = 10, step = 1),
        fileInput("mth_files", "Attach full texts (optional)", multiple = TRUE, accept = c(".pdf", ".docx", ".txt", ".md"))),
      uiOutput("mth_attach_ui"),
      div(actionButton("mth_run", "Audit key evidence", class = "btn-primary"), uiOutput("mth_estimate", inline = TRUE)),
      uiOutput("mth_view")
    ))
  )
)
