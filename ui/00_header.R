# ui/00_header.R -- the page header: styles, scripts and the topic banner. app.R puts the parts together into the page.

UI_PARTS$header <- tagList(tags$head(
  # The argument map's cards and their few lines of JavaScript (R/amap_cards.R).
  tags$style(HTML(AMAP_CARDS_CSS)), tags$script(HTML(AMAP_CARDS_JS)),
  # Version the stylesheet with its own modification time. Browsers cache
  # www/custom.css aggressively, so a CSS edit appeared not to have taken
  # effect until the user happened to hard-refresh -- which is not something
  # they should have to know. The query changes whenever the file does.
  tags$link(rel = "stylesheet",
            href = paste0("custom.css?v=", as.integer(tryCatch(
              as.numeric(file.info(file.path(APP_DIR, "www", "custom.css"))$mtime),
              error = function(e) 0)))),
  # Click-to-sort for the app's own HTML tables (DT tables sort themselves).
  tags$script(src = paste0("sortable_tables.js?v=", as.integer(tryCatch(
    as.numeric(file.info(file.path(APP_DIR, "www", "sortable_tables.js"))$mtime), error = function(e) 0)))),
  # Client-side clipboard copy. Triggered from the server via
  # session$sendCustomMessage("clipboard_copy", <text>). Uses the async
  # Clipboard API in a secure context (localhost counts) and falls back to
  # a hidden-textarea execCommand for older/non-secure contexts.
  # Enable or disable buttons from the server (the step order: Run waits for the
  # Planner and Participants, Stop only while running, Consensus after a debate).
  tags$script(HTML(
    "Shiny.addCustomMessageHandler('set_disabled', function(m){",
    "  (m.ids || []).forEach(function(id){ var b=document.getElementById(id); if(b){ b.disabled=!!m.disabled; b.classList.toggle('disabled', !!m.disabled); } });",
    "});"
  )),
  tags$script(HTML(
    "Shiny.addCustomMessageHandler('clipboard_copy', function(text){",
    "  if (navigator.clipboard && window.isSecureContext){",
    "    navigator.clipboard.writeText(text);",
    "  } else {",
    "    var ta=document.createElement('textarea'); ta.value=text;",
    "    ta.style.position='fixed'; ta.style.top='-1000px'; ta.style.opacity='0';",
    "    document.body.appendChild(ta); ta.focus(); ta.select();",
    "    try{document.execCommand('copy');}catch(e){}",
    "    document.body.removeChild(ta);",
    "  }",
    "});"
  )),
  # Keys remembered in this browser (Settings > API keys, "Remember these
  # keys on this computer"): kept in localStorage on the user's computer,
  # never on the server's disk, and handed to the session when it connects.
  tags$script(HTML(
    "(function(){",
    "  var K='deliblab_keys';",
    "  Shiny.addCustomMessageHandler('deliblab_keys_store', function(m){ try{ localStorage.setItem(K, JSON.stringify(m)); }catch(e){} });",
    "  Shiny.addCustomMessageHandler('deliblab_keys_forget', function(m){ try{ localStorage.removeItem(K); }catch(e){} });",
    "  $(document).on('shiny:connected', function(){",
    "    var v=null; try{ v=localStorage.getItem(K); }catch(e){}",
    "    if (v) Shiny.setInputValue('keys_remembered', v, {priority:'event'});",
    "  });",
    "})();"
  ))
),
  # The current debate topic, at the top of every tab (the user's request,
  # 2026-12-27; www/custom.css .topic-banner).
  uiOutput("topic_banner"))
