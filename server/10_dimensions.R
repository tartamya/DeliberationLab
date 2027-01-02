# server/10_dimensions.R -- the dimensions ticked for the plan.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # DIMENSIONS
  # =========================================================================
  output$dimensions_view <- renderUI({
    # The Planner chooses the dimensions for the topic from the library in
    # config/domains.json. Before it runs there are none: the library is not
    # shown as if it were this debate's (the user's request, 2026-12-27).
    if (is.null(rv$plan)) return(tags$div(class = "gate-box", tags$p(class = "gate-title", icon("circle-info"), " No dimensions yet."),
      tags$p("Run the Planner (above): it chooses the dimensions for your topic, and you can untick any of them here.")))
    dims <- rv$plan$dimensions
    if (length(dims) == 0) return(p("The plan has no dimensions."))
    default_sel <- dims_names(rv$plan)
    sel <- isolate(dims_active()); if (is.null(sel)) sel <- default_sel   # redrawn for the same plan, or restored: the ticks stay
    # The new boxes report only if their value differs from the input's: if it
    # is the same, the input is already right for them.
    same <- setequal(as.character(isolate(input$active_dimensions) %||% character(0)), sel)
    dims_state$seen_for <- if (same) default_sel else NULL
    dims_state$shown_for <- default_sel; dims_state$restore <- NULL
    tagList(
      checkboxGroupInput("active_dimensions", NULL, choices = default_sel, selected = sel),
      hr(),
      lapply(dims, function(d) info_card(d$name, tags$p(em(d$why)),
                                         tags$span(class = "phase-tag", sprintf("importance %.2f", d$importance %||% NA))))
    )
  })
  # The dimensions ticked for the CURRENT plan: NULL = all of them (the tab never
  # drawn for this plan), character(0) = all unticked. input$active_dimensions
  # counts only when its tick-boxes were drawn for this plan: after the Planner
  # runs again they hold the old plan's names until the tab is opened (a
  # debate then used the old plan's dimensions). A loaded debate's ticks wait
  # in dims_state$restore until the tab draws them or the user changes a tick.
  # The tick-boxes count once they have reported for this plan (seen_for):
  # just after a redraw the input still holds the old boxes' value until the
  # browser sends the new one. Shiny sends NULL, not character(0), when every
  # box is unticked: from boxes that have reported, NULL means none.
  dims_names <- function(plan) vapply(plan$dimensions %||% list(), function(d) as.character(d$name %||% ""), "")
  dims_state <- reactiveValues(shown_for = NULL, seen_for = NULL, restore = NULL)
  dims_active <- function() {
    if (is.null(rv$plan)) return(NULL)
    nm <- dims_names(rv$plan)
    r <- dims_state$restore
    if (!is.null(r) && identical(r$names, nm)) return(if (is.null(r$sel)) NULL else intersect(as.character(r$sel), nm))
    if (!identical(dims_state$shown_for, nm) || !identical(dims_state$seen_for, nm)) return(NULL)
    sel <- input$active_dimensions
    if (is.null(sel)) character(0) else intersect(as.character(sel), nm)
  }
  observeEvent(input$active_dimensions, {   # the boxes on screen reported (or the user changed a tick)
    dims_state$restore <- NULL; dims_state$seen_for <- dims_state$shown_for
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  dimensions_txt <- reactive({
    if (is.null(rv$plan)) return("")   # no plan, no dimensions (an old tick-box value does not count)
    d <- dims_active(); if (is.null(d)) d <- dims_names(rv$plan)
    paste(d, collapse = ", ")
  })

