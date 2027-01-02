# server/17_knowledge_graph.R -- the Knowledge Graph tab.
# Part of server() in app.R: runs in the session's environment, after the parts before it.

  # =========================================================================
  # KNOWLEDGE GRAPH
  # =========================================================================
  output$kg_plot <- renderVisNetwork(render_kg_visnetwork(rv$kg))
  output$idea_evolution_table <- renderDT({
    current_round <- if (length(rv$history) == 0) 1L else as.integer(max(vapply(rv$history, function(h) h$round, numeric(1))))
    datatable(idea_evolution_table(rv$kg, current_round), rownames = FALSE, options = list(dom = "tp"))
  })
  output$dl_graphml <- downloadHandler(
    filename = function() out_filename("KnowledgeGraph", "graphml"),
    content = function(file) { ensure_writable(file); export_graphml(rv$kg, file) })
  output$dl_kg_csv <- downloadHandler(
    filename = function() out_filename("KnowledgeGraph", "csv"),
    content = function(file) {
      ensure_writable(file)
      nodes_out <- if (nrow(rv$kg$nodes) > 0) data.frame(record_type = "NODE", id = rv$kg$nodes$id,
        label = rv$kg$nodes$label, type_or_relation = rv$kg$nodes$type, from = NA, to = NA,
        round = rv$kg$nodes$round, stringsAsFactors = FALSE) else NULL
      edges_out <- if (nrow(rv$kg$edges) > 0) data.frame(record_type = "EDGE", id = NA, label = NA,
        type_or_relation = rv$kg$edges$relation, from = rv$kg$edges$from, to = rv$kg$edges$to,
        round = rv$kg$edges$round, stringsAsFactors = FALSE) else NULL
      out <- rbind(nodes_out, edges_out)  # both NULL when the graph is empty
      if (is.null(out)) out <- data.frame(record_type = character(), id = character(),
        label = character(), type_or_relation = character(), from = character(),
        to = character(), round = integer(), stringsAsFactors = FALSE)
      write.csv(out, file, row.names = FALSE)
    })

