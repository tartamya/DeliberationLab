# ui/18_tokens.R -- the Tokens tab. app.R puts the parts together into the page.

# ---- Tokens (Token Management Engine, step 3; R/tme_budget.R, R/tme_dashboard.R)
# The debate's token budget, what it has spent and the warnings so far; the
# mode. Warnings only: nothing is ever stopped. A screen, never a report.
UI_PARTS$tokens <- nav_panel(
  "Tokens", icon = icon("coins"),
  layout_columns(col_widths = c(4, 8),
    card(card_header("Mode and warnings"), card_body(
      radioButtons("tme_mode", "Mode", choices = c("Economy" = "economy", "Standard" = "standard", "Comprehensive" = "comprehensive"),
                   selected = "standard"),
      tags$p(class = "small", textOutput("tme_mode_now", inline = TRUE)),
      helpText("The mode sets how much reasoning background work asks for, how many times a cut-off reply is continued, ",
               "and the size of the budget: Economy 0.6 times the estimate, Standard 1, Comprehensive 1.8. ",
               "It never changes the debate you designed. A new mode applies from the next debate's budget and the next call."),
      numericInput("tme_warn_tokens", "Warn at this many tokens per debate (optional)", value = NA, min = 0, step = 10000),
      numericInput("tme_warn_usd", "Warn at this many US dollars per debate (optional)", value = NA, min = 0, step = 0.1),
      helpText("Empty: the warnings use the debate's estimated budget. A limit here replaces it. ",
               "Warnings only -- no call is stopped or shortened."),
      uiOutput("tme_unverified"))),
    card(card_header("This debate"), card_body(
      tableOutput("tme_summary"),
      tags$h6("Stages"), tableOutput("tme_stages"),
      tags$h6("Agents"), tableOutput("tme_agents"),
      helpText("* the allocation assumes a reply size: the ledger has fewer than 5 turns of that model yet. ",
               "Reasoning and visible tokens are shown only where the provider reports them."),
      tags$h6("Warnings"), tableOutput("tme_alerts")))),
  card(card_header("Providers and models"), card_body(
    radioButtons("tme_scope", NULL, inline = TRUE, choices = c("This debate" = "debate", "Today, every process" = "today")),
    tableOutput("tme_models"),
    helpText("Ran out of room: first requests whose reply was cut off or spent its budget thinking (they were then recovered ",
             "where possible). Capabilities: whether the model has a record in config/model_capabilities.json."))),
  card(card_header("How good the estimates are (last 30 days)"), card_body(
    tableOutput("tme_accuracy"),
    helpText("Every request's output is estimated before it is sent -- from the ledger's own record of that purpose and model, ",
             "else a default -- and kept beside what it took. Typical error: the median absolute difference. The estimates ",
             "size the budget and its warnings; they never change what is sent.")))
)
