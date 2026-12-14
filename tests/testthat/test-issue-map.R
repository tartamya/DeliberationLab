# Dependency map (R/issue_map.R): top issues, prerequisite questions,
# dependencies, resolution order. Offline: LLM calls stubbed, files in temp dirs.

MDOC <- paste("Groundwater depletion in Marathwada is accelerating. Free electricity for farm pumps",
              "encourages over-extraction, while crop choices favour sugarcane. Rainfall variability is rising.")
mk_iss <- function(k) normalize_issues(list(issues = lapply(seq_len(k), function(i)
  list(rank = i, title = paste("Issue", i), proposition = paste0("Should policy ", i, " be adopted?"),
       importance = 100 - i, quote = ""))), MDOC, n = k)
pre <- function(q, kind, informs, quote = "") list(question = q, kind = kind, why = "w", quote = quote, informs = informs)

test_that("a map is normalised: kinds, merged prerequisites, valid links only", {
  iss <- mk_iss(3)
  p <- list(
    issue_kinds = list(list(issue = 1, kind = "Value"), list(issue = 2, kind = "causal"), list(issue = 9, kind = "x")),
    prerequisites = list(
      pre("What is the depletion rate?", "factual", list(1, 2), "Groundwater depletion in Marathwada is accelerating"),
      pre("what is the  depletion rate", "factual", list(3)),          # duplicate -> merged into S1
      pre("Will rainfall variability keep rising?", "forecast", list(2)),
      pre("Orphan question?", "factual", list(7)),                     # informs nothing real -> dropped
      pre("Is it unclassifiable?", "mystery", list(3))),               # unknown kind -> factual, noted
    dependencies = list(list(before = 2, after = 1, why = "causes first"),
                        list(before = 2, after = 2), list(before = 5, after = 1)))
  m <- normalize_map(p, iss, MDOC, CFG)
  expect_equal(m$issues$kind, c("value", "causal", ""))
  expect_equal(m$issues$id, c("I1", "I2", "I3"))
  expect_equal(m$subs$question, c("What is the depletion rate?", "Will rainfall variability keep rising?",
                                  "Is it unclassifiable?"))
  expect_equal(m$subs$informs[1], "1,2,3")
  expect_true(m$subs$quote_found[1])
  expect_equal(m$subs$kind[3], "factual")
  expect_match(paste(m$notes, collapse = " "), "treated as factual", fixed = TRUE)
  expect_equal(nrow(m$deps), 1)                                         # self-loop and out-of-range dropped
  expect_equal(c(m$deps$before, m$deps$after), c("I2", "I1"))
})

test_that("the resolution order settles prerequisites first and respects dependencies", {
  iss <- mk_iss(3)
  p <- list(prerequisites = list(pre("A fact?", "factual", list(1)), pre("B fact?", "factual", list(2)),
                                 pre("C fact?", "factual", list(3))),
            dependencies = list(list(before = 3, after = 1), list(before = 2, after = 3)))
  m <- normalize_map(p, iss, MDOC, CFG)
  pos <- function(id) match(id, m$order)
  expect_setequal(m$order, c("S1", "S2", "S3", "I1", "I2", "I3"))
  expect_lt(pos("I2"), pos("I3")); expect_lt(pos("I3"), pos("I1"))    # 2 -> 3 -> 1
  for (k in 1:3) expect_lt(pos(paste0("S", k)), pos(paste0("I", k)))   # each prerequisite before its issue
  expect_equal(unname(m$level[c("S1", "I2", "I3", "I1")]), c(0L, 1L, 2L, 3L))
})

test_that("a cycle is broken, with a note, so an order always exists", {
  iss <- mk_iss(3)
  p <- list(dependencies = list(list(before = 1, after = 2), list(before = 2, after = 3), list(before = 3, after = 1)))
  m <- normalize_map(p, iss, MDOC, CFG)
  expect_length(m$order, 3)
  expect_equal(nrow(m$deps), 2)
  expect_match(m$notes, "circular dependency broken", fixed = TRUE)
})

test_that("at most three prerequisites per issue are kept", {
  iss <- mk_iss(1)
  m <- normalize_map(list(prerequisites = lapply(1:6, function(i) pre(paste0("Q", i, "?"), "factual", list(1)))),
                     iss, MDOC, CFG)
  expect_equal(nrow(m$subs), MAP_SUBS_PER_ISSUE)
})

test_that("each kind gets a lighter structure that the app's configuration accepts", {
  for (k in MAP_KINDS) {
    s <- kind_structure(k, CFG)
    expect_true(s$mode %in% cfg_names(CFG$debate_modes), info = k)
    expect_true(s$moderator %in% cfg_names(CFG$moderators), info = k)
    expect_equal(s$structure_source, "by kind")
  }
  f <- kind_structure("factual", CFG)
  expect_equal(c(f$mode, as.character(f$rounds)), c("Scientific Conference", "2"))
  expect_equal(f$structure_note, "")                                   # 2 rounds is allowed, not adjusted
  expect_equal(kind_structure("causal", CFG)$panel, "five_role")
  m <- normalize_map(list(prerequisites = list(pre("A?", "forecast", list(1)))), mk_iss(1), MDOC, CFG)
  expect_equal(m$subs$mode, "Delphi")
})

test_that("extract_map sends the numbered issues and the fenced document; failure is reported", {
  real <- get("llm_json", envir = globalenv())
  withr::defer(assign("llm_json", real, envir = globalenv()))
  seen <- NULL
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    seen <<- messages
    list(ok = TRUE, parsed = list(issue_kinds = list(list(issue = 1, kind = "value")),
                                  prerequisites = list(pre("A fact?", "factual", list(1)))))
  }, envir = globalenv())
  r <- extract_map(CFG, MDOC, "doc.pdf", mk_iss(2), "deepseek", "k", language = "Marathi")
  expect_true(r$ok)
  expect_match(seen[[2]]$content, "1. Should policy 1 be adopted?", fixed = TRUE)
  expect_match(seen[[2]]$content, "<<<DOCUMENT", fixed = TRUE)
  expect_match(seen[[1]]$content, "PREREQUISITE QUESTIONS", fixed = TRUE)
  expect_match(seen[[1]]$content, "in Marathi", fixed = TRUE)
  expect_equal(r$map$subs$id, "S1")
  assign("llm_json", function(...) list(ok = FALSE, error = "HTTP 429", parsed = NULL), envir = globalenv())
  f <- extract_map(CFG, MDOC, "doc.pdf", mk_iss(2), "deepseek", "k")
  expect_false(f$ok); expect_match(f$error, "429", fixed = TRUE)
  expect_false(extract_map(CFG, MDOC, "d", mk_iss(0), "deepseek", "k")$ok)
})

MAP3 <- normalize_map(list(
  issue_kinds = list(list(issue = 1, kind = "value"), list(issue = 2, kind = "causal")),
  prerequisites = list(pre("What is the depletion rate?", "factual", list(1, 2)),
                       pre("Will variability rise?", "forecast", list(2))),
  dependencies = list(list(before = 2, after = 1, why = "x"))), mk_iss(2), MDOC, CFG)

test_that("edges, order table, interactive map and PNG are all produced", {
  e <- map_edges(MAP3)
  expect_equal(nrow(e), 4)                                              # S1->I1, S1->I2, S2->I2, I2->I1
  expect_equal(sum(e$relation == "before"), 1)
  ot <- map_order_table(MAP3)
  expect_equal(nrow(ot), 4); expect_equal(ot$Node[nrow(ot)], "I1")
  w <- map_visnetwork(MAP3)
  expect_s3_class(w, "visNetwork")
  expect_equal(nrow(w$x$nodes), 4)
  png <- map_to_png(MAP3, tempfile(fileext = ".png"))
  expect_false(is.null(png)); expect_gt(file.size(png), 2000)
})

test_that("a map survives a save and load, and saved maps are listed newest first", {
  d <- tempfile("maps_")
  p1 <- save_issue_map(MAP3, list(doc_name = "ground water.pdf", provider = "deepseek", model = "deepseek-chat"), d)
  back <- load_issue_map(p1)
  expect_equal(back$issues$proposition, MAP3$issues$proposition)
  expect_equal(back$subs$informs, MAP3$subs$informs)
  expect_equal(back$order, MAP3$order)
  expect_equal(back$level[["I1"]], MAP3$level[["I1"]])
  expect_equal(back$source, "ground water.pdf")
  p2 <- save_issue_map(MAP3, list(doc_name = "ground water.pdf"), d)   # same name -> numbered, not overwritten
  expect_false(identical(p1, p2))
  expect_equal(nrow(list_issue_maps(d)), 2)
  expect_null(load_issue_map(tempfile()))
  withr::local_envvar(DELIB_TOPIC_BANK = file.path(d, "bank.json"))
  expect_equal(normalizePath(map_dir("C:/app"), "/", mustWork = FALSE),   # maps live beside the bank
               normalizePath(file.path(d, "maps"), "/", mustWork = FALSE))
})

test_that("the report carries the map: picture, resolution order, prerequisites", {
  iss <- MAP3$issues
  png <- map_to_png(MAP3, tempfile(fileext = ".png"))
  html <- topic_report_html(list(chars = 100L, pages = NA), list(doc_name = "d.pdf"), iss, CFG, map = MAP3, map_png = png)
  expect_match(html, "Dependency map", fixed = TRUE)
  expect_match(html, "data:image/png;base64,", fixed = TRUE)
  expect_match(html, "Resolution order", fixed = TRUE)
  expect_match(html, "Prerequisite questions: S1.", fixed = TRUE)     # in issue 1's own section
  expect_match(html, "Settle after: I2.", fixed = TRUE)
  expect_match(html, "Scientific Conference", fixed = TRUE)           # S1's structure by kind
  txt <- topic_report_text(list(), list(doc_name = "d"), iss, map = MAP3)
  expect_match(txt, "RESOLUTION ORDER", fixed = TRUE)
  expect_false(grepl("Resolution order", topic_report_html(list(chars = 1L, pages = NA), list(doc_name = "d"), iss, CFG),
                     fixed = TRUE))                                     # no map -> no map section
})

test_that("map mode in the tab: extract, map, structure, save", {
  bank <- tempfile(fileext = ".json")
  withr::local_envvar(DELIB_TOPIC_BANK = bank)
  e <- load_app_env()
  real <- get("llm_json", envir = e)
  withr::defer(assign("llm_json", real, envir = e))
  kinds <- character(0)
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    sys <- messages[[1]]$content
    kind <- if (grepl("PREREQUISITE QUESTIONS", sys, fixed = TRUE)) "map"
            else if (grepl("design debate structures", sys, fixed = TRUE)) "structure" else "extract"
    kinds <<- c(kinds, kind)
    parsed <- switch(kind,
      extract = list(issues = lapply(1:4, function(i) list(rank = i, proposition = paste0("Should we do ", i, "?"),
                                                           importance = 90 - i))),
      map = list(issue_kinds = list(list(issue = 1, kind = "value")),
                 prerequisites = list(pre("What does it cost?", "factual", list(1, 2))),
                 dependencies = list(list(before = 2, after = 1))),
      structure = list(structures = lapply(1:4, function(i) list(issue = i, panel = "free", mode = "Oxford", rounds = 4))))
    list(ok = TRUE, model = "m", provider = provider_id, usage = list(prompt_tokens = 1, completion_tokens = 1),
         parsed = parsed)
  }, envir = e)
  doc <- tempfile(fileext = ".txt"); writeLines(MDOC, doc)
  shiny::testServer(e$server, {
    session$setInputs(meta_provider = "deepseek", use_cache = FALSE, language = "", tf_focus = "",
                      tf_provider = "deepseek", tf_model = "deepseek-chat", tf_fallback = FALSE,
                      tf_shape = "map", tf_n = "20")
    session$setInputs(tf_file = data.frame(name = "gw.txt", size = file.size(doc), type = "text/plain",
                                           datapath = doc, stringsAsFactors = FALSE))
    session$setInputs(tf_extract = 1)
    expect_equal(kinds, c("extract", "map", "structure"))
    expect_false(is.null(tf$map))
    expect_equal(tf$map$deps$before, "I2")
    cm <- current_map()
    expect_equal(cm$issues$mode, rep("Oxford", 4))                     # structures merged into the map
    expect_match(as.character(output$tf_map_card$html), "id=\"tf_map_view\"", fixed = TRUE)
    session$setInputs(tf_map_save = 1)
    expect_equal(nrow(list_issue_maps(map_dir(APP_DIR))), 1)
    session$setInputs(tf_shape = "list", tf_extract = 2)               # list mode: no map call, map cleared
    expect_equal(sum(kinds == "map"), 1)
    expect_null(tf$map)
  })
})
