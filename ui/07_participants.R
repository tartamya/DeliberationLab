# ui/07_participants.R -- the Participants tab. app.R puts the parts together into the page.

# ---- Participants -------------------------------------------------------
UI_PARTS$participants <- nav_panel(
  "Participants", icon = icon("users"),
  layout_columns(
    col_widths = c(4, 8),
    card(
      card_header("Add / edit agent"),
      card_body(
        textInput("ag_name", "Name", value = "New Agent"),
        selectInput("ag_role", "Role (from roles.json)",
                    # merged: the picker must offer the built-in panel roles too,
                    # otherwise they exist in the library but cannot be chosen here.
                    choices = c("Custom", cfg_names(merge_builtin_roles(CONFIG$roles)))),
        textInput("ag_expertise", "Expertise", value = ""),
        selectInput("ag_reasoning", "Reasoning style", choices = vocab_choices(CONFIG$reasoning_styles)),
        selectInput("ag_evidence", "Evidence preference", choices = vocab_choices(CONFIG$evidence_types)),
        selectInput("ag_provider", "Provider", choices = provider_choices(CONFIG)),
        textAreaInput("ag_goal", "Goal (optional)", rows = 2),
        sliderInput("ag_creativity", "Creativity", 0, 1, 0.5),
        sliderInput("ag_skepticism", "Skepticism", 0, 1, 0.5),
        sliderInput("ag_risk", "Risk tolerance", 0, 1, 0.5),
        sliderInput("ag_confidence", "Starting confidence", 0, 1, 0.5),
        helpText("Select a row in the roster to edit it. Instructions and rules for the ",
                 "selected participant are below the roster; Save is there too.")
      )
    ),
    card(
      card_header("Current roster"),
      # fillable=FALSE for the same reason as the library card below: a tall
      # roster table must push the buttons down, not flex over them.
      card_body(
        fillable = FALSE,
        DTOutput("agents_table"),
        br(),
        div(
          actionButton("shuffle_roster", "🎲 Shuffle roster", class = "btn-sm btn-outline-secondary"),
          actionButton("ag_remove", "Remove", class = "btn-danger btn-sm"),
          actionButton("ag_duplicate", "Duplicate", class = "btn-sm"),
          actionButton("ag_up", "Move up", class = "btn-sm"),
          actionButton("ag_down", "Move down", class = "btn-sm"),
          actionButton("ag_randomize", "Randomize dials", class = "btn-sm"),
          actionButton("ag_reset_dials", "Reset dials", class = "btn-sm"),
          actionButton("save_agent_to_library", "💾 Save to library", class = "btn-sm btn-outline-secondary")
        ),
        helpText("Shuffle roster replaces all participants with a fresh random set on the active providers. ",
                 "Save to library adds the selected agent's role to config/roles.json so it's reusable in future sessions ",
                 "(saves expertise/reasoning/evidence/communication/bias, any role constraints, and the dials as presets; ",
                 "goal, custom instructions and per-participant rules stay per-agent).")
      )
    )
  ),
  # Full width, directly under the roster: these are long free-text fields that
  # were unusable squeezed into the 4-wide editor column. Save lives here too,
  # so it is the last control in the top-to-bottom flow.
  card(
    card_header("Instructions & rules for the selected participant"),
    card_body(
      fillable = FALSE,
      textAreaInput("ag_prompt", "Custom instructions (optional)", rows = 3, width = "100%"),
      checkboxInput("ag_apply_rules", "Apply critical rules to this participant", value = TRUE),
      conditionalPanel("input.ag_apply_rules == true",
        # Seeded with the shipped ruleset so the box is never blank on load;
        # selecting a participant replaces it with what that agent receives.
        textAreaInput("ag_rules", "Rules for this participant", rows = 8, width = "100%",
                      value = CONFIG$critical_rules %||% ""),
        actionButton("ag_rules_reset", "↺ Use the Planner tab's rules",
                     class = "btn-sm btn-outline-secondary")),
      helpText("Starts from the Planner tab's ruleset. Edit to override it for this ",
               "participant only; leave it matching the Planner text to keep inheriting ",
               "future changes. Unticked, this participant debates with no rules at all."),
      # With the Planner default off, an INHERITING participant receives nothing
      # even though the box above shows the ruleset. Say so rather than let the
      # displayed text imply it is in force.
      conditionalPanel("input.apply_rules_debate == false && input.ag_apply_rules == true",
        tags$p(class = "text-warning", style = "margin-top:6px;",
               tags$b("Note: "), "the Planner tab's \"During deliberation\" setting is off, ",
               "so participants that inherit receive no rules. Edit the box above to give ",
               "this participant its own ruleset, or tick that setting to apply the shared one.")),
      hr(),
      actionButton("ag_add", "Add Agent", class = "btn-success"),
      helpText("Adds a new participant, or saves the one selected in the roster ",
               "(the button label changes). Click a selected row again to deselect.")
    )
  ),
  card(
    card_header("Participant library"),
    # fillable=FALSE: let the body flow top-to-bottom. The default fill layout
    # flexes the DT against the button row, which overlaps them once the
    # table is taller than the allotted space.
    card_body(
      fillable = FALSE,
      p(class = "text-muted",
        "Every role in roles.json. Click a participant to seat it on the roster AND open it ",
        "in the editor on the left -- your changes save back to that seated agent. ",
        "Search and filter with the boxes under the headers."),
      DTOutput("library_table"),
      br(),
      div(
        actionButton("lib_delete_selected", "🗑 Delete selected", class = "btn-sm btn-danger"),
        actionButton("lib_delete_all", "Delete all roles", class = "btn-sm btn-outline-danger"),
        span(class = "text-muted", style = "margin-left:8px;",
             "Rules ✓ = the role carries constraints (what it must not do).")
      ),
      helpText("Deleting edits config/roles.json. A timestamped backup is written beside it ",
               "first, and agents already seated on the roster are not affected."),
      hr(),
      tags$h6("Generate roles"),
      p(class = "text-muted",
        "Have the Planner/Moderator provider design new library roles. Name a field to ",
        "stay inside it, or leave it blank for a broad mix. Generated roles land in the ",
        "same preview below -- nothing is written until you press Import."),
      layout_columns(
        col_widths = c(7, 2, 3),
        textInput("gen_roles_field", NULL, value = "",
                  placeholder = "Field, e.g. automotive engineering (blank = broad mix)"),
        numericInput("gen_roles_n", NULL, value = 5, min = 1, max = 20),
        actionButton("gen_roles", "Generate", class = "btn-sm btn-primary")
      ),
      hr(),
      tags$h6("Import roles"),
      p(class = "text-muted",
        "The box starts with a ready-made prompt: copy it into any LLM, then replace it ",
        "with what comes back. It also accepts a markdown table or spreadsheet rows with a ",
        "header naming the columns (Name / Category / Expertise / Reasoning / Evidence / ",
        "Communication / Bias / Constraints, plus optional Creativity, Skepticism, Risk ",
        "tolerance). Preview first; importing appends to config/roles.json and the roles ",
        "are usable immediately."),
      # Pre-filled with the generation prompt: copy it into any LLM, then
      # replace it with the JSON that comes back. Built from the live config,
      # so it always names the real vocabulary and the real taken names.
      textAreaInput("lib_import_text", NULL, rows = 8, width = "100%",
                    # merged, so the prompt lists the built-ins as taken names too
                    value = role_prompt_text(CONFIG, 5, cfg_names(merge_builtin_roles(CONFIG$roles)))),
      div(
        actionButton("lib_import_preview", "Preview", class = "btn-sm"),
        actionButton("lib_import_do", "Import", class = "btn-sm btn-success"),
        actionButton("lib_import_reset", "↺ Restore prompt", class = "btn-sm btn-outline-secondary")
      ),
      uiOutput("lib_import_report")
    )
  )
)
