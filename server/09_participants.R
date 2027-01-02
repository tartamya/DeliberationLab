# server/09_participants.R -- the Participants tab: roster, role library, import, role design.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # PARTICIPANTS
  # =========================================================================
  editing_idx <- reactiveVal(NULL)
  agents_proxy <- dataTableProxy("agents_table")

  # Keep the agent provider dropdown limited to active providers.
  observeEvent(input$active_providers, {
    cur <- input$ag_provider %||% ""   # NULL on the very first flush -> "" (avoids if(logical(0)))
    sel <- if (cur %in% input$active_providers) cur else
      if (length(input$active_providers)) input$active_providers[1] else character(0)
    updateSelectInput(session, "ag_provider",
                      choices = provider_choices(cfg)[provider_choices(cfg) %in% input$active_providers],
                      selected = sel)
    # Once the checkbox reflects a real selection (incl. the post-load update
    # arriving, or any manual change), drop the one-shot loaded-provider set so
    # it can't later re-enable a provider the user has since disabled.
    rv$loaded_providers <- NULL
  }, ignoreNULL = FALSE)

  # The starter roster (Optimist + Skeptic) exists so the app is usable before
  # anything is configured. Every add path APPENDS, so those two silently
  # survived into rosters the user had built -- a roster of "4 experts" was
  # really 6, and the extras debated. Clear them the first time the user seats
  # anything of their own. Returns TRUE if it cleared, so callers can say so.
  clear_seeded_roster <- function() {
    cur <- rv$agents
    if (length(cur) == 0 || !all(vapply(cur, function(a) isTRUE(a$seeded), logical(1)))) return(FALSE)
    log_event("INFO", paste0("Replaced the starter participants (",
                             paste(vapply(cur, function(a) a$name, character(1)), collapse = ", "),
                             ") with your own."))
    rv$agents <- list()
    TRUE
  }

  # Loading an existing agent into the form also changes ag_role, which re-fires
  # the prefill observer below on the next flush -- after the row observer has
  # written the agent's own values. Left unguarded it overwrites the agent's
  # customized expertise and dials with the role's defaults. The row observer
  # parks the role name here; the prefill skips that one firing.
  skip_role_prefill <- reactiveVal(NULL)

  # The startup config with its role list swapped for the LIVE library. Anything
  # that reads roles at runtime must use this: `cfg` is a snapshot from app
  # start, so a role imported/generated this session would be invisible to it
  # and a role deleted this session would still be found by it.
  cfg_live <- function() { c2 <- cfg; c2$roles <- role_lib(); c2 }

  # The live participant library. Starts as the roles loaded from roles.json and
  # grows when "Save to library" appends one, so a role saved this session is
  # immediately pickable and seatable -- previously only its NAME reached the
  # dropdown, so selecting it prefilled nothing.
  # Built-ins merged in for any name roles.json does not define, so the four
  # panel roles are visible and selectable everywhere -- not merely resolvable
  # deep inside agent_from_role.
  role_lib <- reactiveVal(merge_builtin_roles(CONFIG$roles))

  # Selecting a role prefills expertise/reasoning/evidence and any dial presets.
  observeEvent(input$ag_role, {
    if (identical(skip_role_prefill(), input$ag_role)) { skip_role_prefill(NULL); return() }
    skip_role_prefill(NULL)
    r <- cfg_find(role_lib(), input$ag_role)
    if (!is.null(r)) {
      updateTextInput(session, "ag_expertise", value = r$expertise %||% "")
      if ((r$reasoning %||% "") %in% cfg_names(cfg$reasoning_styles))
        updateSelectInput(session, "ag_reasoning", selected = r$reasoning)
      if ((r$evidence %||% "") %in% cfg_names(cfg$evidence_types))
        updateSelectInput(session, "ag_evidence", selected = r$evidence)
      # Optional per-role dial presets (Red-Team arrives sceptical, not neutral).
      for (d in list(c("ag_creativity", "creativity"), c("ag_skepticism", "skepticism"),
                     c("ag_risk", "risk_tolerance"))) {
        v <- suppressWarnings(as.numeric(r[[d[2]]] %||% NA))
        if (!is.na(v)) updateSliderInput(session, d[1], value = v)
      }
    }
  })

  reset_agent_form <- function() {
    skip_role_prefill(NULL)
    updateTextInput(session, "ag_name", value = "New Agent")
    updateSelectInput(session, "ag_role", selected = "Custom")
    updateTextInput(session, "ag_expertise", value = "")
    updateTextAreaInput(session, "ag_goal", value = "")
    updateTextAreaInput(session, "ag_prompt", value = "")
    # A new agent starts from the Planner tab's ruleset, rules applied.
    updateCheckboxInput(session, "ag_apply_rules", value = TRUE)
    updateTextAreaInput(session, "ag_rules", value = input$critical_rules %||% "")
    for (s in c("ag_creativity", "ag_skepticism", "ag_risk", "ag_confidence"))
      updateSliderInput(session, s, value = 0.5)
  }

  # Load a seated roster agent (by index) into the editor in "Save Changes"
  # mode. Shared by roster-row selection AND by seating from the library, so
  # both paths edit the agent in place rather than adding a duplicate.
  edit_roster_agent <- function(idx) {
    a <- rv$agents[[idx]]
    editing_idx(idx)
    updateTextInput(session, "ag_name", value = a$name)
    role_sel <- if (a$role %in% cfg_names(role_lib())) a$role else "Custom"
    # Keep the agent's own values, not the role defaults -- but only park the
    # skip if the dropdown will actually change (no change = no event = the
    # parked skip would go stale and swallow the next genuine selection).
    if (!identical(input$ag_role, role_sel)) skip_role_prefill(role_sel)
    updateSelectInput(session, "ag_role", selected = role_sel)
    updateTextInput(session, "ag_expertise", value = a$expertise)
    if (a$reasoning %in% cfg_names(cfg$reasoning_styles)) updateSelectInput(session, "ag_reasoning", selected = a$reasoning)
    if (a$evidence %in% cfg_names(cfg$evidence_types)) updateSelectInput(session, "ag_evidence", selected = a$evidence)
    updateSelectInput(session, "ag_provider", choices = union(input$active_providers, a$provider), selected = a$provider)
    updateTextAreaInput(session, "ag_goal", value = a$goal)
    updateSliderInput(session, "ag_creativity", value = a$creativity)
    updateSliderInput(session, "ag_skepticism", value = a$skepticism)
    updateSliderInput(session, "ag_risk", value = a$risk_tolerance)
    updateSliderInput(session, "ag_confidence", value = a$confidence)
    updateTextAreaInput(session, "ag_prompt", value = a$prompt)
    # Show this participant's own rules; an agent that inherits shows the
    # Planner text, so the box always displays what the agent will receive.
    updateCheckboxInput(session, "ag_apply_rules", value = isTRUE(a$apply_rules %||% TRUE))
    updateTextAreaInput(session, "ag_rules",
                        value = if (nzchar(a$rules %||% "")) a$rules else (input$critical_rules %||% ""))
    updateActionButton(session, "ag_add", label = "Save Changes")
  }
  observeEvent(input$agents_table_rows_selected, {
    sel <- input$agents_table_rows_selected
    if (length(sel) == 1 && sel <= length(rv$agents)) edit_roster_agent(sel)
    else { editing_idx(NULL); updateActionButton(session, "ag_add", label = "Add Agent") }
  }, ignoreNULL = FALSE)

  observeEvent(input$ag_add, {
    # One lookup for every role-derived field. Six separate cfg_find() calls used
    # to sit here, which is how this path drifted from the by-name resolution the
    # planner and shuffle use.
    r <- cfg_find(role_lib(), input$ag_role)
    dr <- suppressWarnings(as.integer((r$digest_rounds %||% 0)[1]))
    a <- new_agent(cfg, name = input$ag_name,
                   role = if (identical(input$ag_role, "Custom")) input$ag_name else input$ag_role,
                   category = if (is.null(r)) "Custom" else r$category,
                   expertise = input$ag_expertise, reasoning = input$ag_reasoning, evidence = input$ag_evidence,
                   communication = r$communication %||% "",
                   bias = r$bias %||% "",
                   constraints = r$constraints %||% "",
                   history_view = r$history_view %||% "",
                   digest_rounds = if (length(dr) == 0 || is.na(dr)) 0L else dr,
                   # Store "" when the box still matches the Planner text, so the
                   # agent keeps INHERITING later edits there; store the text only
                   # once it genuinely differs, which is what an override means.
                   rules = { txt <- trimws(input$ag_rules %||% "")
                             if (identical(txt, trimws(input$critical_rules %||% ""))) "" else txt },
                   apply_rules = isTRUE(input$ag_apply_rules),
                   goal = input$ag_goal, creativity = input$ag_creativity, skepticism = input$ag_skepticism,
                   risk_tolerance = input$ag_risk, confidence = input$ag_confidence,
                   prompt = input$ag_prompt, provider = input$ag_provider)
    idx <- editing_idx()
    if (!is.null(idx) && idx <= length(rv$agents)) {
      # Names key the transcript/analytics; uniquify against the OTHER agents
      # so an edit can keep its own name without being renamed to "(2)".
      a$name <- unique_agent_name(a$name, rv$agents[-idx])
      a$id <- rv$agents[[idx]]$id; a$dimension <- rv$agents[[idx]]$dimension; rv$agents[[idx]] <- a   # the lead dimension stays with the seat
      showNotification(paste("Saved:", a$name), type = "message")
    } else {
      # First participant of the user's own replaces the starter pair.
      cleared <- clear_seeded_roster()
      a$name <- unique_agent_name(a$name, rv$agents)
      rv$agents <- c(rv$agents, list(a))
      rv$roster_ready <- TRUE
      showNotification(paste0("Added: ", a$name,
                              if (cleared) " (replaced the starter participants)" else ""),
                       type = "message")
    }
    editing_idx(NULL); updateActionButton(session, "ag_add", label = "Add Agent")
    selectRows(agents_proxy, NULL); reset_agent_form()
  })

  output$agents_table <- renderDT({
    datatable(agents_to_df(rv$agents), selection = "single", rownames = FALSE,
              options = list(pageLength = 10, dom = "tp"))
  })

  observeEvent(input$ag_remove, {
    sel <- input$agents_table_rows_selected
    if (length(sel) == 1 && length(rv$agents) >= sel) rv$agents <- rv$agents[-sel]
    editing_idx(NULL); selectRows(agents_proxy, NULL); reset_agent_form()
  })
  observeEvent(input$ag_duplicate, {
    sel <- input$agents_table_rows_selected
    if (length(sel) == 1 && length(rv$agents) >= sel) {
      a <- rv$agents[[sel]]; a$id <- digest::digest(paste(a$name, Sys.time(), runif(1)), algo = "crc32")
      a$name <- paste0(a$name, " (copy)")
      rv$agents <- append(rv$agents, list(a), after = sel)
    }
  })
  move_agent <- function(dir) {
    sel <- input$agents_table_rows_selected
    if (length(sel) != 1) return()
    j <- sel + dir
    if (j < 1 || j > length(rv$agents)) return()
    tmp <- rv$agents[[sel]]; rv$agents[[sel]] <- rv$agents[[j]]; rv$agents[[j]] <- tmp
    selectRows(agents_proxy, j)
  }
  observeEvent(input$ag_up, move_agent(-1))
  observeEvent(input$ag_down, move_agent(1))
  # Randomize / reset the three personality dials by moving the FORM sliders,
  # exactly like every other field on this form: the change is visible and is
  # applied on Save/Add. Deliberately does NOT write rv$agents -- doing so would
  # re-render the roster table, drop the row selection, revert the button to
  # "Add Agent", and risk adding a duplicate on the next click.
  apply_to_agent_hint <- function()
    if (!is.null(editing_idx())) "Click 'Save Changes' to apply." else "Click 'Add Agent' to apply."
  observeEvent(input$ag_randomize, {
    cr <- round(runif(1), 2); sk <- round(runif(1), 2); rk <- round(runif(1), 2)
    updateSliderInput(session, "ag_creativity", value = cr)
    updateSliderInput(session, "ag_skepticism", value = sk)
    updateSliderInput(session, "ag_risk", value = rk)
    showNotification(sprintf("Randomized dials -- creativity %.2f, skepticism %.2f, risk %.2f. %s",
                             cr, sk, rk, apply_to_agent_hint()), type = "message")
  })
  observeEvent(input$ag_reset_dials, {
    updateSliderInput(session, "ag_creativity", value = 0.5)
    updateSliderInput(session, "ag_skepticism", value = 0.5)
    updateSliderInput(session, "ag_risk", value = 0.5)
    showNotification(sprintf("Reset dials to default (0.50). %s", apply_to_agent_hint()), type = "message")
  })
  observeEvent(input$shuffle_roster, {
    if (isTRUE(rv$running)) {
      showNotification("Stop the running deliberation before shuffling the roster.", type = "warning"); return()
    }
    # Shuffle draws from the live library, so roles added this session count.
    roster <- random_roster(cfg_live(), input$active_providers)
    if (length(roster) == 0) { showNotification("Could not build a roster.", type = "error"); return() }
    rv$agents <- roster
    rv$roster_ready <- TRUE       # composed on the Participants tab
    rv$loaded_providers <- NULL   # a fresh random roster, not a loaded debate's
    editing_idx(NULL); updateActionButton(session, "ag_add", label = "Add Agent")
    selectRows(agents_proxy, NULL); reset_agent_form()
    showNotification(paste0("Shuffled ", length(roster), " participants."), type = "message")
  })

  # Names saved to the library this session (so the role picker shows them and
  # a double-save can't duplicate the file entry -- without relying on mutating
  # the shared `cfg` from inside an observer).

  # ---- Participant library (browse / seat / edit-then-seat) ----------------
  # Flat view of role_lib() for the table. `Rules` marks roles that carry
  # constraints, since that is what distinguishes otherwise similar roles.
  library_df <- reactive({
    lib <- role_lib()
    if (length(lib) == 0)
      return(data.frame(Role = character(), Category = character(),
                        Expertise = character(), Rules = character(), Source = character()))
    data.frame(
      Role      = vapply(lib, function(r) r$name %||% "", character(1)),
      Category  = vapply(lib, function(r) r$category %||% "", character(1)),
      Expertise = vapply(lib, function(r) r$expertise %||% "", character(1)),
      Rules     = vapply(lib, function(r) if (nzchar(r$constraints %||% "")) "✓" else "", character(1)),
      # Built-in = supplied by the app, not from roles.json. Without this a role
      # the user never added simply appears, with no explanation.
      Source    = vapply(lib, function(r) if (is_builtin_record(r)) "built-in" else "library", character(1)),
      stringsAsFactors = FALSE)
  })

  output$library_table <- renderDT({
    datatable(library_df(), rownames = FALSE, selection = "single", filter = "top",
              options = list(pageLength = 8, lengthMenu = c(5, 8, 15, 30), dom = "ltip",
                             columnDefs = list(list(width = "46px", targets = 3),
                                               list(width = "70px", targets = 4))))
  })

  # The library table is rebuilt whenever role_lib() changes, which clears the
  # selection; keep a proxy so handlers can deselect deliberately.
  library_proxy <- dataTableProxy("library_table")

  # Selecting ONE participant in the library seats it on the roster AND opens it
  # in the editor for modification (edit_roster_agent puts the form in "Save
  # Changes" mode, so tweaks save back to this seated agent in place). The table
  # is single-selection, so each click seats exactly one. The library selection
  # is intentionally NOT cleared, so the Delete-selected button still has a
  # target -- note that selecting a role to delete it also seats a copy on the
  # roster, which you can remove if unwanted.
  observeEvent(input$library_table_rows_selected, {
    sel <- input$library_table_rows_selected
    if (length(sel) != 1) return()
    if (isTRUE(rv$running)) {
      showNotification("Stop the running deliberation before changing the roster.", type = "warning"); return()
    }
    provs <- input$active_providers
    if (length(provs) == 0) provs <- provider_ids(cfg)
    if (length(provs) == 0) { showNotification("No active providers to assign.", type = "error"); return() }
    r <- role_lib()[[sel]]
    cleared <- clear_seeded_roster()   # the user's first own pick replaces the starter pair
    a <- agent_from_role_record(cfg, r, provider = preferred_seat_provider(cfg, r$name, provs,
                                       taken = vapply(rv$agents, function(x) x$provider %||% "", "")) %||% provs[[1]])
    a$name <- unique_agent_name(r$name %||% "Agent", rv$agents)
    rv$agents <- c(rv$agents, list(a))
    rv$roster_ready <- TRUE
    idx <- length(rv$agents)
    edit_roster_agent(idx)             # load into the editor in Save-Changes mode
    selectRows(agents_proxy, idx)      # reflect the seated agent as the selected roster row
    showNotification(paste0("Seated '", a$name, "' on the roster",
                            if (cleared) " (replaced the starter participants)" else "",
                            " -- adjust it on the left; changes save to the roster."),
                     type = "message")
  }, ignoreNULL = TRUE)

  # ---- Delete roles from the library ---------------------------------------
  # Both paths stage the names, show what will go, and only write on confirm.
  delete_pending <- reactiveVal(character(0))

  # Roles the five-role panel seats by name -- deleting one silently degrades
  # that panel to a generic agent, so it is called out before the write.
  .panel_role_names <- function() vapply(.FIVE_ROLE_PANEL, function(x) x$lib, character(1))

  confirm_delete_modal <- function(names, all = FALSE) {
    needed <- intersect(names, .panel_role_names())
    showModal(modalDialog(
      title = if (all) "Delete every role?" else "Delete selected roles?",
      if (all)
        tags$p(tags$b(sprintf("This removes all %d roles from the library.", length(names))),
               " The library will be empty until you import or generate new ones.")
      else
        tagList(tags$p(sprintf("Removing %d role%s:", length(names), if (length(names) == 1) "" else "s")),
                tags$ul(lapply(names, tags$li))),
      if (length(needed))
        tags$p(class = "text-muted",
               tags$b("Note: "), paste(needed, collapse = ", "),
               if (length(needed) == 1) " is" else " are",
               " supplied by the app for the five-role panel. Deleting removes your ",
               "customization and reverts to the built-in definition -- the ",
               if (length(needed) == 1) "role stays" else "roles stay",
               " in the library and the panel keeps working.") else NULL,
      tags$p(class = "text-muted",
             "config/roles.json is backed up beside itself first. Seated agents are unaffected."),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("lib_delete_confirm", "Delete", class = "btn-danger")),
      easyClose = TRUE))
  }

  observeEvent(input$lib_delete_selected, {
    sel <- input$library_table_rows_selected
    if (length(sel) == 0) {
      showNotification("Tick the roles to delete in the library first.", type = "warning"); return()
    }
    nms <- vapply(role_lib()[sel], function(r) r$name %||% "", character(1))
    delete_pending(nms)
    confirm_delete_modal(nms, all = FALSE)
  })

  observeEvent(input$lib_delete_all, {
    nms <- cfg_names(role_lib())
    if (length(nms) == 0) { showNotification("The library is already empty.", type = "warning"); return() }
    delete_pending(nms)
    confirm_delete_modal(nms, all = TRUE)
  })

  observeEvent(input$lib_delete_confirm, {
    nms <- delete_pending()
    removeModal()
    if (length(nms) == 0) return()
    res <- tryCatch(delete_roles_from_library(CONFIG_DIR, nms),
                    error = function(e) { showNotification(paste("Delete failed:", conditionMessage(e)),
                                                           type = "error"); NULL })
    if (is.null(res)) return()
    # Re-merge after removing: deleting a role whose name is also a built-in
    # reverts it to the app's definition rather than making it vanish, which is
    # the same thing that happens on the next restart.
    role_lib(merge_builtin_roles(Filter(function(r) !((r$name %||% "") %in% nms), role_lib())))
    updateSelectInput(session, "ag_role", choices = c("Custom", cfg_names(role_lib())))
    selectRows(library_proxy, NULL)
    delete_pending(character(0))
    log_event("WARN", paste0("Deleted ", res$removed, " role(s) from the library: ",
                             paste(nms, collapse = ", "), ". Backup: ", basename(res$backup %||% "none"), "."))
    showNotification(paste0("Deleted ", res$removed, " role(s). Backup saved as ",
                            basename(res$backup %||% "none"), "."), type = "message", duration = 8)
  })

  # ---- Import roles (paste JSON / markdown table / spreadsheet rows) --------
  # Validated on Preview and held here, so Import can only ever write exactly
  # what was shown -- a bad paste cannot silently corrupt the library.
  import_staged <- reactiveVal(NULL)

  # Check a parsed batch against the live library and the config vocabularies.
  # Returns the roles that may be imported, plus per-role notes.
  validate_import <- function(roles) {
    existing <- cfg_names(role_lib())
    rs <- cfg_names(cfg$reasoning_styles); ev <- cfg_names(cfg$evidence_types)
    seen <- character(0); ok <- list(); rejected <- list(); notes <- list()
    for (r in roles) {
      why <- character(0)
      if (r$name %in% existing) why <- c(why, "a role with this name already exists")
      if (r$name %in% seen)     why <- c(why, "duplicated within this paste")
      if (length(why) > 0) { rejected[[length(rejected) + 1]] <- list(role = r, why = why); next }
      n <- character(0)
      # Unknown vocabulary is allowed (custom roles already do it) but the
      # persona then carries the raw text with no configured style fragment.
      if (!(r$reasoning %in% rs)) n <- c(n, paste0("reasoning '", r$reasoning, "' is not a configured style"))
      if (!(r$evidence %in% ev))  n <- c(n, paste0("evidence '", r$evidence, "' is not a configured type"))
      if (!nzchar(r$constraints)) n <- c(n, "no constraints -- the role has no enforced boundary")
      seen <- c(seen, r$name); ok[[length(ok) + 1]] <- r
      notes[[length(notes) + 1]] <- n
    }
    list(ok = ok, notes = notes, rejected = rejected)
  }

  # Put the prompt back (refreshed with the current library's taken names).
  observeEvent(input$lib_import_reset, {
    updateTextAreaInput(session, "lib_import_text",
                        value = role_prompt_text(cfg, 5, cfg_names(role_lib())))
    import_staged(NULL)
  })

  observeEvent(input$lib_import_preview, {
    txt <- input$lib_import_text %||% ""
    # The box ships pre-filled with the prompt; previewing it would otherwise
    # fail with a parser message that explains nothing about what to do next.
    if (grepl("Respond with ONLY a JSON object", txt, fixed = TRUE)) {
      import_staged(list(error = paste0(
        "That is still the prompt. Copy it into an LLM, then paste the JSON it returns ",
        "here -- or use Generate above to have the app do it.")))
      return()
    }
    res <- parse_roles_text(txt)
    if (!is.null(res$error)) {
      import_staged(list(error = res$error)); return()
    }
    v <- validate_import(res$roles)
    import_staged(c(v, list(error = NULL)))
  })

  # Ask the meta provider to design new roles. The result goes through the same
  # staging/preview/validate path as a paste, so generation is never a direct
  # write -- the model proposes, the preview shows, the user commits.
  observeEvent(input$gen_roles, {
    n <- suppressWarnings(as.integer(input$gen_roles_n))
    if (is.na(n) || n < 1) n <- 5
    n <- min(n, 20L)
    field <- trimws(input$gen_roles_field %||% "")
    prov <- input$meta_provider
    log_event("INFO", paste0("Generate roles clicked: n=", n,
                             if (nzchar(field)) paste0(", field='", field, "'") else ", no field",
                             ", provider=", prov, "."))
    msgs <- build_role_gen_messages(cfg, field, n, existing = cfg_names(role_lib()))
    r <- withProgress(message = "Designing roles...", value = 0.5, {
      # Warmer than the other meta calls: role design wants variety, and the
      # schema is simple enough that temperature does not threaten the JSON.
      llm_json(cfg, prov, msgs, meta_key(), max_tokens = META_MAX_TOKENS, temperature = 0.7,
               use_cache = FALSE, fallbacks = meta_fallbacks(prov),
               model = if (identical(prov, input$meta_provider)) meta_model() else NULL)
    })
    log_usage("role generation", r$provider %||% prov, r$model, r$usage, r$cached)
    if (!isTRUE(r$ok) || is.null(r$parsed)) {
      msg <- r$error %||% "the model did not return usable JSON"
      log_event("ERROR", paste("Role generation failed:", msg))
      import_staged(list(error = paste("Role generation failed:", msg)))
      return()
    }
    raw <- r$parsed
    if (!is.null(raw$roles)) raw <- raw$roles      # tolerate a {"roles": [...]} wrapper
    if (!is.null(raw$name)) raw <- list(raw)       # ...or a single object
    v <- validate_import(lapply(raw, .normalize_imported_role))
    if (length(v$ok) == 0 && length(v$rejected) == 0) {
      import_staged(list(error = "The model returned no usable roles.")); return()
    }
    import_staged(c(v, list(error = NULL)))
    showNotification(paste0("Designed ", length(v$ok), " role(s) -- review below, then Import."),
                     type = "message")
  })

  output$lib_import_report <- renderUI({
    s <- import_staged()
    if (is.null(s)) return(NULL)
    if (!is.null(s$error))
      return(tags$div(class = "text-danger", style = "margin-top:8px;", s$error))
    items <- lapply(seq_along(s$ok), function(i) {
      r <- s$ok[[i]]; n <- s$notes[[i]]
      tags$li(tags$b(r$name), tags$span(class = "text-muted",
        paste0(" [", r$category, "] ", r$reasoning, " / ", r$evidence)),
        if (length(n)) tags$div(class = "text-warning", style = "font-size:0.85em;",
                                paste("⚠", paste(n, collapse = "; "))) else NULL)
    })
    rej <- lapply(s$rejected, function(x)
      tags$li(tags$b(x$role$name), tags$span(class = "text-danger",
                                             paste0(" -- skipped: ", paste(x$why, collapse = "; ")))))
    tags$div(style = "margin-top:10px;",
      tags$p(tags$b(paste0(
        sprintf("%d role%s ready to import", length(s$ok), if (length(s$ok) == 1) "" else "s"),
        if (length(s$rejected)) sprintf(", %d skipped", length(s$rejected)) else ""))),
      if (length(items)) tags$ul(items) else NULL,
      if (length(rej)) tags$ul(rej) else NULL)
  })

  observeEvent(input$lib_import_do, {
    s <- import_staged()
    if (is.null(s) || !is.null(s$error) || length(s$ok %||% list()) == 0) {
      showNotification("Nothing staged -- press Preview first.", type = "warning"); return()
    }
    ok <- tryCatch({ append_roles_to_library(CONFIG_DIR, s$ok); TRUE },
                   error = function(e) { showNotification(paste("Import failed:", conditionMessage(e)),
                                                          type = "error"); FALSE })
    if (!ok) return()
    role_lib(c(role_lib(), s$ok))
    updateSelectInput(session, "ag_role", choices = c("Custom", cfg_names(role_lib())))
    import_staged(NULL)
    # Restore the prompt rather than blanking the box, and refresh it so the
    # just-imported names are listed as taken next time.
    updateTextAreaInput(session, "lib_import_text",
                        value = role_prompt_text(cfg, 5, cfg_names(role_lib())))
    log_event("INFO", paste0("Imported ", length(s$ok), " role(s) into the library: ",
                             paste(vapply(s$ok, function(r) r$name, character(1)), collapse = ", "), "."))
    showNotification(paste0("Imported ", length(s$ok), " role(s) into the library."), type = "message")
  })

  # Put the Planner tab's ruleset back in the box (drops this agent's override).
  observeEvent(input$ag_rules_reset, {
    updateTextAreaInput(session, "ag_rules", value = input$critical_rules %||% "")
  })

  # The box tracks the Planner ruleset until the user actually edits it. Without
  # this, editing the Planner rules while a participant is loaded leaves the box
  # holding the OLD text -- and saving then stores it as a frozen override of a
  # ruleset that no longer exists, silently. Only refresh a box that still holds
  # exactly what we last put there; a real edit is left alone.
  last_global_rules <- reactiveVal(CONFIG$critical_rules %||% "")
  observeEvent(input$critical_rules, {
    cur <- input$critical_rules %||% ""
    if (identical(trimws(input$ag_rules %||% ""), trimws(last_global_rules())))
      updateTextAreaInput(session, "ag_rules", value = cur)
    last_global_rules(cur)
  }, ignoreInit = TRUE)

  # Save the selected agent's role into config/roles.json so it becomes a
  # reusable, pickable role in future sessions (and this one's role picker).
  observeEvent(input$save_agent_to_library, {
    sel <- input$agents_table_rows_selected
    if (length(sel) != 1 || sel > length(rv$agents)) {
      showNotification("Select an agent in the roster first.", type = "warning"); return()
    }
    a <- rv$agents[[sel]]
    role_name <- trimws(a$name %||% "")
    if (!nzchar(role_name)) { showNotification("The agent needs a name first.", type = "warning"); return() }
    if (!is.null(cfg_find(role_lib(), role_name))) {
      showNotification(paste0("A library role named '", role_name, "' already exists -- rename the agent first."),
                       type = "warning"); return()
    }
    # constraints are part of the role's identity, not per-agent trim -- dropping
    # them here would silently save e.g. a Red-Team stripped of its prohibition.
    # Dials go too, so a saved role is re-seated with the temperament it had.
    role <- list(name = role_name,
                 category = if (nzchar(a$category %||% "")) a$category else "Custom",
                 expertise = a$expertise %||% "", reasoning = a$reasoning %||% "Pragmatist",
                 evidence = a$evidence %||% "Expert Consensus",
                 communication = a$communication %||% "", bias = a$bias %||% "",
                 constraints = a$constraints %||% "",
                 history_view = a$history_view %||% "",
                 digest_rounds = a$digest_rounds %||% 0,
                 creativity = a$creativity, skepticism = a$skepticism,
                 risk_tolerance = a$risk_tolerance)
    ok <- tryCatch({ append_role_to_library(CONFIG_DIR, role); TRUE },
                   error = function(e) { showNotification(paste("Could not save:", conditionMessage(e)), type = "error"); FALSE })
    if (!ok) return()
    # Append to the live library so the role is immediately usable this session:
    # it appears in the library table, the picker, and prefills when selected.
    role_lib(c(role_lib(), list(role)))
    updateSelectInput(session, "ag_role", choices = c("Custom", cfg_names(role_lib())))
    showNotification(paste0("Saved '", role_name, "' to the participant library (config/roles.json)."), type = "message")
  })

  # Randomize the run settings (mode, moderator, objective, rounds, tokens,
  # temperature, reasoning effort). Providers/keys are left alone on purpose.
  observeEvent(input$shuffle_settings, {
    updateSelectInput(session, "mode", selected = sample(cfg_names(cfg$debate_modes), 1))
    updateSelectInput(session, "moderator", selected = sample(cfg_names(cfg$moderators), 1))
    updateSelectInput(session, "objective", selected = sample(cfg_names(cfg$objectives), 1))
    updateSliderInput(session, "n_rounds", value = sample(2:6, 1))
    # On the slider's 256 grid and never below the thinking-model floor
    # (THINKING_MIN_TOKENS): a shuffle must not cause empty turns from GLM, Sarvam...
    updateSliderInput(session, "max_tokens", value = sample(seq(256 * ceiling(THINKING_MIN_TOKENS / 256), 6144, by = 256), 1))
    updateSliderInput(session, "temperature", value = round(runif(1, 0.3, 1.0) / 0.05) * 0.05)
    updateSliderInput(session, "reasoning_effort_idx", value = sample(seq_along(REASONING_EFFORT_LEVELS), 1))
    showNotification("Shuffled run settings.", type = "message")
  })

