# ui/10_knowledge_graph.R -- the Knowledge Graph tab. app.R puts the parts together into the page.

# ---- Knowledge Graph ----------------------------------------------------
UI_PARTS$knowledge_graph <- nav_panel(
  "Knowledge Graph", icon = icon("diagram-project"),
  uiOutput("kg_source_strip"),   # whose claims these are: the moderator's notes, not checked (2026-12-27)
  layout_columns(
    col_widths = c(9, 3),
    # Two views of the moderator's graph: as drawn, and as an argument map
    # (R/argument_map.R, amap_kg_build; the user's request, 2026-12-27).
    navset_card_underline(id = "kg_views",
      nav_panel("Graph", visNetworkOutput("kg_plot", height = "560px")),
      nav_panel("Argument map",
        p(class = "text-muted small", "The same graph as a tree: the question, the positions, the arguments for (solid blue) and against (dashed orange), ",
          "assumptions, questions and methods under the point they serve (grey), and the evidence; other links are dotted. Repeated wording is merged. ",
          "The graph records no speakers or verdicts: with claim adjudication on, Consensus > Argument map has both, and the position matrix."),
        uiOutput("kg_amap_summary"),
        uiOutput("kg_amap_cards"))),
    card(card_header("Export"), card_body(fillable = FALSE,   # buttons stacked, not stretched to the card's height
      downloadButton("dl_graphml", "GraphML"), br(), br(),
      downloadButton("dl_kg_csv", "Nodes+Edges CSV"), br(), br(),
      # the Argument map view, as on screen (R/amap_cards.R)
      downloadButton("dl_kg_amap_pdf", "Argument map (PDF)"), br(), br(),
      downloadButton("dl_kg_amap_html", "Argument map (HTML)"),
      helpText("The PDF has the map's cards on landscape pages, every branch open; the HTML page opens in a browser and works as on screen.")))
  ),
  card(card_header("Idea evolution"), card_body(fillable = FALSE, DTOutput("idea_evolution_table")))
)
