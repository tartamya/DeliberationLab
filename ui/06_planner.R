# ui/06_planner.R -- the Planner tab. app.R puts the parts together into the page.

# ---- Planner ------------------------------------------------------------
UI_PARTS$planner <- nav_panel(
  "Planner", icon = icon("brain"),
  layout_columns(
    col_widths = c(5, 7),
    card(
      card_header("Topic"),
      card_body(
        # No default topic (the user's request, 2026-12-27): the box starts
        # empty; the placeholder is an example, not a value.
        textAreaInput("topic", "Topic / question", rows = 2, width = "100%", value = "",
                      placeholder = "Type the question to debate, e.g. Should the city meter household water?"),
        uiOutput("fresh_hint"),   # a new topic typed while the tabs hold the old one's work
        uiOutput("topic_from_problem"),
        uiOutput("pst_planner_note"),   # the Problem tab's approach and its settings (R/problem_structure.R, phase 2)
        textAreaInput("problem_details", "Problem details / background (optional)", rows = 8, width = "100%",
                      placeholder = paste("Paste the full case, background, constraints, data...",
                                          "The Planner and every agent see this as context.",
                                          "(Longer text = more tokens per turn.)")),
        conditionalPanel("input.mode == 'Narrative Forge'",
          selectInput("narrative_type", "Narrative / myth type (optional)",
                      choices = c("None" = "",
                                  setNames(cfg_names(CONFIG$narrative_types), cfg_names(CONFIG$narrative_types)),
                                  "Custom..." = "__custom__")),
          conditionalPanel("input.narrative_type == '__custom__'",
            textAreaInput("narrative_type_custom", "Describe the narrative/myth type to engineer", rows = 3,
                          placeholder = paste("e.g. A lullaby-cycle that encodes water discipline",
                                              "for children of a drought region..."))),
          helpText("Every agent (and the Planner) receives this as the NARRATIVE TARGET for the ",
                   "8-stage myth-engineering loop. Seat the Narrative roles from the participant library.")),
        conditionalPanel("input.mode != 'Narrative Forge'",
          helpText(class = "text-muted",
                   "To engineer narratives/myths: pick the 'Narrative Forge' debate mode on the ",
                   "Debate Setup tab -- a narrative/myth type selector then appears here.")),
        tags$label(class = "control-label", "Apply critical rules"),
        # Not "every agent turn" any more: a participant with its own ruleset
        # keeps it whatever this says, and one with rules unticked gets none.
        checkboxInput("apply_rules_debate", "During deliberation (default for participants)", value = FALSE),
        checkboxInput("apply_rules_consensus", "At consensus (final verdict)", value = TRUE),
        # The moderator's reasoning flags (R/argument_check.R, phase 4) go back to the speaker.
        checkboxInput("arg_feedback", "Tell a participant, next round, when the moderator flags a flaw in their reasoning", value = TRUE),
        helpText("The deliberation setting is the default. On the Participants tab each ",
                 "participant can override this ruleset or opt out of rules entirely."),
        textAreaInput("critical_rules", "Critical rules (the ruleset applied above)",
                      value = CONFIG$critical_rules %||% "", rows = 10, width = "100%",
                      placeholder = paste("Epistemic ground rules injected into every turn as",
                                          "authoritative, overriding persuasion. Type freely --",
                                          "one rule per line. Edit, add, or clear as needed.")),
        actionButton("reset_critical_rules", "Reset to default rules",
                     class = "btn-sm btn-outline-secondary"),
        br(), br(),
        textInput("debate_title", "Debate title", value = "",
                  placeholder = "Short name used in all output filenames, e.g. Myth"),
        helpText("Files are named <type>_<title>_<date-time>: Plan_Myth_..., ",
                 "Deliberation_Myth_..., Consensus_Myth_... Leave blank to omit the title part."),
        textInput("coordinator", "Debate coordinator", value = "",
                  placeholder = "Name shown under the heading of every exported PDF"),
        radioButtons("panel_design", "Panel design",
                     choices = c("Five-role adversarial scrutiny (Proposer / Challenger / Steelman / Source Auditor + Synthesiser verdict)" = "five_role",
                                 "Planner's free choice of experts" = "free",
                                 "One expert per dimension -- analytical diversity (each leads on a different dimension, with a different reasoning style)" = "dimensions"),
                     selected = "five_role"),
        helpText("Five-role: the four debating roles are fixed; the Planner assigns each a ",
                 "topic-specific domain lens, and the consensus step acts as the Synthesiser. ",
                 "The Source Auditor speaks first each round and, for the first two rounds, ",
                 "sees only a claims-and-evidence digest -- not the other participants' ",
                 "conclusions -- so its audit is formed independently. ",
                 "Free choice: the Planner designs the panel from the full role library (previous behaviour). ",
                 "One per dimension: the Planner chooses the dimensions, then seats one expert to lead on each, no two with the ",
                 "same reasoning style, so every angle has an owner. Only ticked dimensions get a seat."),
        conditionalPanel("input.panel_design != 'five_role'",
          numericInput("planner_n_hint", "Target number of agents (hint; one per dimension: the number of dimensions, at most 8)", value = 4, min = 2, max = 20)),
        actionButton("run_planner", "Run Planner", class = "btn-primary"),
        br(), br(),
        actionButton("apply_plan_agents", "Build participants from plan", class = "btn-success"),
        actionButton("apply_plan_setup", "Apply recommended mode/moderator"),
        br(), br(),
        downloadButton("dl_plan_pdf", "Save plan as PDF", class = "btn-sm btn-outline-secondary"),
        helpText("The PDF includes the debate topic, the debate coordinator named above, ",
                 "and the full plan (panel, lenses, dimensions, questions, recommendations)."),
        uiOutput("planner_msg")
      )
    ),
    card(
      card_header("Deliberation plan"),
      card_body(uiOutput("planner_view"))
    )
  ),
  # The dimensions the Planner chose, to untick here (their own tab until
  # 2026-12-28: they are part of the plan, so they sit with it).
  card(
    card_header(icon("layer-group"), " Discussion dimensions"),
    card_body(
      p(class = "text-muted small", "The dimensions the Planner chose for this topic. Ticked dimensions are ",
        "emphasised to every agent during the debate."),
      uiOutput("dimensions_view")
    )
  )
)
