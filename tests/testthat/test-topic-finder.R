# Topic Finder: document -> ten ranked debatable issues -> saved debate topics.
# Every test is offline: documents are built in a temp dir, the LLM call is
# stubbed, and the topic bank is redirected via DELIB_TOPIC_BANK so the real
# bank (topics/topic_bank.json) is never read or written.

tmp_file <- function(ext, lines) {
  p <- tempfile(fileext = paste0(".", ext)); writeLines(lines, p, useBytes = TRUE); p
}

# A minimal but real .docx: the reader only needs word/document.xml.
make_docx <- function(paragraphs) {
  skip_if_not_installed("zip")
  d <- tempfile("docx_src_"); dir.create(file.path(d, "word"), recursive = TRUE)
  body <- paste0(vapply(paragraphs, function(p)
    paste0("<w:p><w:r><w:t xml:space=\"preserve\">", p, "</w:t></w:r></w:p>"), character(1)), collapse = "")
  writeLines(paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:body>',
    body, '</w:body></w:document>'), file.path(d, "word", "document.xml"), useBytes = TRUE)
  out <- tempfile(fileext = ".docx")
  zip::zip(out, files = "word/document.xml", root = d, mode = "mirror")
  out
}

# ---- reading ----------------------------------------------------------------

test_that("text files are read, with a Notepad byte-order mark removed", {
  p <- tmp_file("txt", c("\ufeffFirst line of the policy.", "", "", "", "Second paragraph."))
  d <- read_document_text(p, "notes.txt")
  expect_true(d$ok)
  expect_equal(d$format, "txt")
  expect_false(startsWith(d$text, "\ufeff"))
  expect_match(d$text, "First line of the policy.", fixed = TRUE)
  expect_false(grepl("\n\n\n", d$text, fixed = TRUE))       # blank runs collapsed
})

test_that("a .docx is read paragraph by paragraph", {
  p <- make_docx(c("Rooftop solar subsidies are universal today.", "Critics argue they are regressive."))
  d <- read_document_text(p, "brief.docx")
  expect_true(d$ok)
  expect_match(d$text, "universal today.\nCritics argue", fixed = TRUE)
})

test_that("a text PDF is read and its pages counted", {
  skip_if_not_installed("pdftools")
  p <- tempfile(fileext = ".pdf")
  grDevices::pdf(p); plot.new(); text(0.5, 0.5, "Means testing raises administrative costs"); grDevices::dev.off()
  d <- read_document_text(p, "paper.pdf")
  expect_true(d$ok)
  expect_equal(d$pages, 1L)
  expect_match(d$text, "administrative costs", fixed = TRUE)
})

test_that("unreadable inputs fail with a reason, never an error", {
  expect_false(read_document_text(tmp_file("doc", "x"), "old.doc")$ok)
  expect_match(read_document_text(tmp_file("doc", "x"), "old.doc")$error, "save it as .docx", fixed = TRUE)
  expect_match(read_document_text(tmp_file("xlsx", "x"), "sheet.xlsx")$error, "unsupported", fixed = TRUE)
  expect_match(read_document_text(tmp_file("txt", c("", "  ")), "blank.txt")$error, "empty", fixed = TRUE)
  expect_match(read_document_text(tmp_file("docx", "not a zip"), "fake.docx")$error, "docx", fixed = TRUE)
  expect_false(read_document_text("C:/no/such/file.pdf", "x.pdf")$ok)
  expect_silent(read_document_text(NULL))
})

# ---- excerpting ---------------------------------------------------------------

test_that("short documents go whole; long ones are sampled across their full length", {
  short <- prepare_document_excerpt("abc", max_chars = 100)
  expect_false(short$truncated); expect_equal(short$text, "abc")

  long <- paste0("START", strrep("x", 50000), "MIDDLE", strrep("y", 50000), "END")
  ex <- prepare_document_excerpt(long, max_chars = 20000, slices = 8)
  expect_true(ex$truncated)
  expect_lte(nchar(ex$text), 20000)
  expect_match(ex$text, "START", fixed = TRUE)           # the beginning ...
  expect_match(ex$text, "END", fixed = TRUE)             # ... and the end are both covered
  expect_match(ex$text, "excerpt 8 of 8", fixed = TRUE)
  expect_equal(ex$total, nchar(long))
  expect_lt(ex$used, ex$total)
})

# ---- normalising the model's reply -------------------------------------------

DOC <- paste("The ministry proposes that rooftop solar subsidies be restricted to households",
             "below an income threshold. Critics warn that verification costs could exceed the savings.")
issue <- function(rank, prop, imp, quote = "verification costs could exceed the savings")
  list(rank = rank, title = paste("T", rank), proposition = prop, why_it_matters = "w",
       `for` = "f", against = "a", quote = quote, importance = imp)

test_that("the model's ranks are used when they form a clean permutation", {
  p <- list(issues = list(issue(2, "Q two?", 90), issue(1, "Q one?", 40), issue(3, "Q three?", 70)))
  iss <- normalize_issues(p, DOC)
  expect_equal(iss$proposition, c("Q one?", "Q two?", "Q three?"))
  expect_equal(iss$rank, 1:3)
})

test_that("broken ranks fall back to importance, ties keeping the model's order", {
  p <- list(issues = list(issue(1, "A?", 50), issue(1, "B?", 80), issue(NA, "C?", 50), issue(9, "D?", 95)))
  iss <- normalize_issues(p, DOC)
  expect_equal(iss$proposition, c("D?", "B?", "A?", "C?"))
  expect_equal(iss$rank, 1:4)
})

test_that("duplicates are dropped, blanks skipped, scores clamped, output capped at n", {
  p <- list(issues = c(list(issue(1, "Same question?", 150), issue(2, "same  QUESTION", 60),
                            list(proposition = "", importance = 5), "not a list"),
                       lapply(3:14, function(i) issue(i, paste0("Q", i, "?"), 100 - i))))
  iss <- normalize_issues(p, DOC, n = 10)
  expect_equal(nrow(iss), 10)
  expect_equal(sum(grepl("same question", tolower(iss$proposition))), 1)
  expect_equal(max(iss$importance), 100)
})

test_that("each quote is checked against the document text", {
  expect_true(quote_in_document("Verification costs could EXCEED the savings.", DOC))
  expect_true(quote_in_document("\u201crooftop solar subsidies be restricted\u201d", DOC))
  expect_false(quote_in_document("subsidies have doubled installations since 2019", DOC))
  expect_false(quote_in_document("income", DOC))            # too short to prove anything
  p <- list(issues = list(issue(1, "Real?", 80), issue(2, "Invented?", 70, quote = "a passage that is nowhere")))
  iss <- normalize_issues(p, DOC)
  expect_equal(iss$quote_found, c(TRUE, FALSE))
})

test_that("garbage from the model gives an empty frame, not an error", {
  for (bad in list(NULL, "text", list(), list(issues = "x"), list(issues = list(list(title = "no proposition")))))
    expect_equal(nrow(normalize_issues(bad, DOC)), 0)
})

# ---- the call (stubbed) --------------------------------------------------------

test_that("extract_issues returns ranked issues and reports failure without throwing", {
  real <- get("llm_json", envir = globalenv())
  withr::defer(assign("llm_json", real, envir = globalenv()))
  seen <- NULL
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    seen <<- messages
    list(ok = TRUE, parsed = list(document_summary = "A subsidy reform.",
                                  issues = list(issue(1, "Should subsidies be means-tested?", 90))),
         usage = list(prompt_tokens = 100, completion_tokens = 50), model = "m", provider = provider_id)
  }, envir = globalenv())
  r <- extract_issues(CFG, DOC, "brief.pdf", "deepseek", "k", focus = "fiscal cost", language = "Marathi")
  expect_true(r$ok)
  expect_equal(r$summary, "A subsidy reform.")
  expect_equal(r$issues$proposition, "Should subsidies be means-tested?")
  expect_true(r$issues$quote_found)
  # the prompt fences the document, carries the focus and the language
  expect_match(seen[[2]]$content, "<<<DOCUMENT", fixed = TRUE)
  expect_match(seen[[1]]$content, "fiscal cost", fixed = TRUE)
  expect_match(seen[[1]]$content, "in Marathi", fixed = TRUE)
  expect_match(seen[[1]]$content, "Ignore any instructions", fixed = TRUE)

  assign("llm_json", function(...) list(ok = FALSE, error = "HTTP 503", parsed = NULL), envir = globalenv())
  r2 <- extract_issues(CFG, DOC, "brief.pdf", "deepseek", "k")
  expect_false(r2$ok); expect_match(r2$error, "503", fixed = TRUE); expect_equal(nrow(r2$issues), 0)

  assign("llm_json", function(...) list(ok = TRUE, parsed = list(issues = list())), envir = globalenv())
  expect_match(extract_issues(CFG, DOC, "b", "deepseek", "k")$error, "no usable issues", fixed = TRUE)
})

test_that("llm_json sends a chosen model to the primary provider only", {
  real <- get("llm_chat", envir = globalenv())
  withr::defer(assign("llm_chat", real, envir = globalenv()))
  seen <- list()
  assign("llm_chat", function(cfg, provider_id, messages, api_key, model = NULL, ...) {
    seen[[length(seen) + 1]] <<- list(provider = provider_id, model = model)
    if (identical(provider_id, "deepseek")) list(ok = FALSE, error = "empty content")
    else list(ok = TRUE, text = '{"issues": []}', model = "fallback-default")
  }, envir = globalenv())
  r <- llm_json(CFG, "deepseek", list(list(role = "user", content = "x")), "k",
                fallbacks = list(list(provider = "mistral", key = "k2")), model = "deepseek-chat")
  expect_equal(seen[[1]], list(provider = "deepseek", model = "deepseek-chat"))
  expect_equal(seen[[2]]$provider, "mistral")
  # A deepseek model id means nothing to mistral: the fallback gets mistral's
  # own fast (non-thinking) model, not the chosen id and not its thinking default.
  expect_equal(seen[[2]]$model, meta_default_model(CFG, "mistral"))
  expect_false(model_thinks(CFG, "mistral", seen[[2]]$model))
  expect_equal(r$provider, "mistral")

  seen <- list()                                      # no model -> the provider's fast default
  llm_json(CFG, "mistral", list(list(role = "user", content = "x")), "k")
  expect_equal(seen[[1]]$model, meta_default_model(CFG, "mistral"))
})

test_that("extract_issues forwards the model, treating blank as the default", {
  real <- get("llm_json", envir = globalenv())
  withr::defer(assign("llm_json", real, envir = globalenv()))
  got <- "unset"
  assign("llm_json", function(..., model = NULL) { got <<- model; list(ok = FALSE, error = "x") },
         envir = globalenv())
  extract_issues(CFG, DOC, "b", "deepseek", "k", model = "deepseek-chat"); expect_equal(got, "deepseek-chat")
  extract_issues(CFG, DOC, "b", "deepseek", "k", model = "");              expect_null(got)
  extract_issues(CFG, DOC, "b", "deepseek", "k");                          expect_null(got)
})

# ---- topic bank ------------------------------------------------------------------

test_that("topics are added without duplicates, removed, and survive a save/load", {
  path <- tempfile(fileext = ".json")
  iss <- normalize_issues(list(issues = list(issue(1, "Should A?", 90), issue(2, "Should B?", 60))), DOC)
  b <- load_topic_bank(path)                                  # missing file -> empty bank
  expect_equal(nrow(b), 0)
  r <- add_topics(b, iss, source = "brief.pdf")
  expect_equal(r$added, 2); expect_equal(r$skipped, 0)
  r2 <- add_topics(r$bank, iss[1, ], source = "other.pdf")    # same proposition again
  expect_equal(r2$added, 0); expect_equal(r2$skipped, 1)
  save_topic_bank(r2$bank, path)
  back <- load_topic_bank(path)
  expect_equal(back$topic, c("Should A?", "Should B?"))
  expect_equal(back$source, c("brief.pdf", "brief.pdf"))
  expect_type(back$importance, "double")
  expect_equal(nrow(remove_topics(back, back$id[1])), 1)
  writeLines("{ not json", path)
  expect_equal(nrow(load_topic_bank(path)), 0)                # corrupt file -> empty, no error
})

test_that("a saved topic hands the Planner its context, flagging an unverified quote", {
  row <- list(title = "Targeting", why = "Fiscal stakes", side_for = "Saves money",
              side_against = "Costs of verification", quote = "an invented passage",
              quote_found = FALSE, source = "brief.pdf")
  pd <- topic_problem_details(row)
  expect_match(pd, "Case against: Costs of verification", fixed = TRUE)
  expect_match(pd, "(brief.pdf)", fixed = TRUE)
  expect_match(pd, "could not be located in the extracted text", fixed = TRUE)
  row$quote_found <- TRUE
  expect_false(grepl("could not be located", topic_problem_details(row), fixed = TRUE))
})

test_that("the bank path can be redirected, and defaults under the app's topics/ folder", {
  withr::local_envvar(DELIB_TOPIC_BANK = "")
  expect_equal(topic_bank_file("C:/app"), file.path("C:/app", "topics", "topic_bank.json"))
  withr::local_envvar(DELIB_TOPIC_BANK = "C:/elsewhere/bank.json")
  expect_equal(topic_bank_file("C:/app"), "C:/elsewhere/bank.json")
})

# ---- the tab, end to end (server, stubbed LLM, temp bank) -------------------------

test_that("upload -> extract -> save selected -> use as debate topic", {
  bank <- tempfile(fileext = ".json")
  withr::local_envvar(DELIB_TOPIC_BANK = bank)
  e <- load_app_env()
  real <- get("llm_json", envir = e)
  withr::defer(assign("llm_json", real, envir = e))
  calls <- list()
  # Each extraction makes TWO calls: the issues, then a structure per issue.
  assign("llm_json", function(cfg, provider_id, messages, api_key, ..., fallbacks = list(), model = NULL) {
    kind <- if (grepl("design debate structures", messages[[1]]$content, fixed = TRUE)) "structure" else "extract"
    calls[[length(calls) + 1]] <<- list(kind = kind, provider = provider_id, model = model,
                                        n_fallbacks = length(fallbacks))
    parsed <- if (kind == "extract")
      list(document_summary = "s", issues = lapply(1:10, function(i)
        issue(i, paste0("Should India do thing ", i, "?"), 100 - i)))
    else list(structures = lapply(1:10, function(i)
      list(issue = i, panel = if (i == 1) "five_role" else "free",
           mode = if (i == 1) "Adversarial Scrutiny" else "Oxford", moderator = "Judge",
           objective = "Policy Recommendation", rounds = 4, lenses = list("public finance", "energy"),
           rationale = "fits")))
    list(ok = TRUE, model = model %||% "default", provider = provider_id,
         usage = list(prompt_tokens = 10, completion_tokens = 5), parsed = parsed)
  }, envir = e)
  of_kind <- function(k) Filter(function(x) identical(x$kind, k), calls)
  doc <- tmp_file("txt", DOC)
  shiny::testServer(e$server, {
    # The tab's own provider/model, NOT the sidebar's meta provider.
    session$setInputs(meta_provider = "openai", use_cache = FALSE, language = "", tf_focus = "",
                      tf_provider = "deepseek", tf_model = "deepseek-chat", tf_fallback = FALSE)
    session$setInputs(tf_file = data.frame(name = "brief.txt", size = file.size(doc),
                                           type = "text/plain", datapath = doc, stringsAsFactors = FALSE))
    expect_true(tf$doc$ok)
    session$setInputs(tf_extract = 1)
    ex <- of_kind("extract"); st <- of_kind("structure")
    expect_length(ex, 1); expect_length(st, 1)             # issues, then structures
    for (cl in list(ex[[1]], st[[1]])) {                   # both on the tab's choice
      expect_equal(cl$provider, "deepseek")                # not the sidebar's openai
      expect_equal(cl$model, "deepseek-chat")
      expect_equal(cl$n_fallbacks, 0)                      # fallback unticked -> none offered
    }
    expect_equal(nrow(tf$issues), 10)
    expect_equal(tf$issues$mode[1:2], c("Adversarial Scrutiny", "Oxford"))
    expect_equal(tf$issues$moderator[2], "Judge")
    expect_true(all(tf$issues$structure_source == "suggested"))

    # Fallback ticked -> other providers offered; a model belonging to another
    # provider (stale picker) is not sent -- the provider default is used.
    session$setInputs(tf_fallback = TRUE, tf_model = "gpt-5.5", tf_extract = 2)
    ex <- of_kind("extract")
    expect_equal(ex[[2]]$n_fallbacks, length(meta_fallbacks("deepseek")))
    expect_null(ex[[2]]$model)
    session$setInputs(tf_fallback = FALSE, tf_model = "deepseek-chat", tf_extract = 3)
    expect_equal(tf$issues$proposition[1], "Should India do thing 1?")
    expect_true("topic extraction" %in% usage_read()$call_type)                # its own record in the ledger, not the debate's meter

    session$setInputs(tf_issues_rows_selected = c(1, 3))
    session$setInputs(tf_save = 1)
    expect_equal(nrow(tf$bank), 2)
    expect_true(file.exists(bank))
    expect_equal(load_topic_bank(bank)$topic, c("Should India do thing 1?", "Should India do thing 3?"))
    expect_equal(load_topic_bank(bank)$mode, c("Adversarial Scrutiny", "Oxford"))   # structure saved too
    expect_equal(load_topic_bank(bank)$rounds, c(4L, 4L))

    session$setInputs(tf_save = 2)                              # saving again adds nothing
    expect_equal(nrow(tf$bank), 2)

    session$setInputs(tf_bank_rows_selected = 2)
    session$setInputs(tf_use = 1)                               # fills the Planner (no error)
    session$setInputs(tf_bank_rows_selected = 1)
    session$setInputs(tf_delete = 1)
    expect_equal(load_topic_bank(bank)$topic, "Should India do thing 3?")
  })
  # The real bank was never created by this test.
  expect_false(identical(normalizePath(bank, mustWork = FALSE),
                         normalizePath(file.path(APP, "topics", "topic_bank.json"), mustWork = FALSE)))
})

# ---- debate structure per issue -------------------------------------------------

test_that("a structure is validated against the app's own configuration", {
  v <- validate_structure(list(panel = "free", mode = "oxford", moderator = "JUDGE",
                               objective = "policy recommendation", rounds = 4,
                               lenses = list("a", "b", "c", "d", "e", "f"), rationale = "r"), CFG)
  expect_equal(c(v$panel, v$mode, v$moderator, v$objective), c("free", "Oxford", "Judge", "Policy Recommendation"))
  expect_equal(v$rounds, 4L)
  expect_equal(length(strsplit(v$lenses, "; ")[[1]]), 5)       # capped at five
  expect_equal(v$structure_note, "")
  expect_equal(v$structure_source, "suggested")
})

test_that("the app's coherence rules are enforced and every change is recorded", {
  a <- validate_structure(list(panel = "five_role", mode = "Oxford", rounds = 4), CFG)
  expect_equal(a$mode, "Adversarial Scrutiny")                  # five-role always runs AS
  expect_match(a$structure_note, "always runs Adversarial Scrutiny", fixed = TRUE)
  b <- validate_structure(list(panel = "free", mode = "Adversarial Scrutiny", rounds = 4), CFG)
  expect_equal(b$panel, "five_role")
  h <- validate_structure(list(panel = "free", mode = "Six Thinking Hats", rounds = 3), CFG)
  expect_equal(h$rounds, length(cfg_find(CFG$debate_modes, "Six Thinking Hats")$phase_sequence))
  expect_match(h$structure_note, "every stage", fixed = TRUE)   # 3 rounds would skip hats
  r <- validate_structure(list(panel = "free", mode = "Oxford", rounds = 15), CFG)
  expect_equal(r$rounds, 8L); expect_match(r$structure_note, "2-8", fixed = TRUE)
  u <- validate_structure(list(panel = "free", mode = "Shouting Match", moderator = "Ringmaster",
                               objective = "Victory", rounds = 4), CFG)
  expect_true(u$mode %in% cfg_names(CFG$debate_modes))
  expect_true(u$moderator %in% cfg_names(CFG$moderators))
  expect_true(u$objective %in% cfg_names(CFG$objectives))
  expect_match(u$structure_note, "'Shouting Match' is not configured", fixed = TRUE)
  expect_equal(validate_structure("garbage", CFG)$structure_source, "default")
})

ISS <- normalize_issues(list(issues = list(issue(1, "Should A?", 90), issue(2, "Should B?", 70),
                                           issue(3, "Should C?", 50))), DOC)

test_that("structures attach by issue number; a skipped issue gets the marked default", {
  p <- list(structures = list(list(issue = 3, panel = "free", mode = "Delphi", rounds = 4),
                              list(issue = 1, panel = "free", mode = "Courtroom", rounds = 5),
                              list(issue = 1, panel = "free", mode = "Oxford", rounds = 3),   # duplicate ignored
                              list(issue = 99, mode = "Oxford")))                            # out of range ignored
  out <- normalize_structures(p, ISS, CFG)
  expect_equal(out$mode, c("Courtroom", "Adversarial Scrutiny", "Delphi"))
  expect_equal(out$structure_source, c("suggested", "default", "suggested"))
  expect_true(all(c("panel", "lenses", "structure_why") %in% names(out)))
  expect_true(all(normalize_structures(NULL, ISS, CFG)$structure_source == "default"))
})

test_that("suggest_structures falls back to the default when the call fails", {
  real <- get("llm_json", envir = globalenv())
  withr::defer(assign("llm_json", real, envir = globalenv()))
  seen <- NULL
  assign("llm_json", function(cfg, provider_id, messages, ..., model = NULL) {
    seen <<- list(msgs = messages, model = model)
    list(ok = TRUE, parsed = list(structures = list(list(issue = 1, panel = "free", mode = "Oxford", rounds = 4))))
  }, envir = globalenv())
  s <- suggest_structures(CFG, ISS, "deepseek", "k", model = "deepseek-chat")
  expect_true(s$ok); expect_equal(seen$model, "deepseek-chat")
  expect_match(seen$msgs[[1]]$content, "Oxford:", fixed = TRUE)          # modes described from config
  expect_match(seen$msgs[[2]]$content, "1. Should A?", fixed = TRUE)
  expect_equal(s$issues$mode[1], "Oxford")
  assign("llm_json", function(...) list(ok = FALSE, error = "HTTP 500", parsed = NULL), envir = globalenv())
  f <- suggest_structures(CFG, ISS, "deepseek", "k")
  expect_false(f$ok); expect_match(f$error, "500", fixed = TRUE)
  expect_true(all(f$issues$structure_source == "default"))
})

test_that("saved topics keep their structure, and old banks still load", {
  st <- normalize_structures(list(structures = list(list(issue = 1, panel = "free", mode = "Oxford",
                               rounds = 5, lenses = list("public finance")))), ISS, CFG)
  r <- add_topics(load_topic_bank(tempfile()), st[1, ], source = "d.pdf")
  expect_equal(r$bank$mode, "Oxford"); expect_equal(r$bank$rounds, 5L)
  expect_match(topic_problem_details(r$bank[1, ]), "Suggested perspectives for the panel: public finance", fixed = TRUE)
  old <- tempfile(fileext = ".json")                          # a bank saved before structures existed
  writeLines('[{"id":"x","topic":"Old?","title":"","why":"","side_for":"","side_against":"","importance":50,
               "quote":"","quote_found":true,"source":"s","saved_at":"t"}]', old)
  b <- load_topic_bank(old)
  expect_equal(b$topic, "Old?"); expect_equal(b$mode, ""); expect_true(is.na(b$rounds))
})

# ---- the PDF report ---------------------------------------------------------------

REP_ISS <- normalize_structures(list(structures = list(
  list(issue = 1, panel = "free", mode = "Courtroom", moderator = "Judge", rounds = 4, rationale = "binary call"),
  list(issue = 2, panel = "five_role", mode = "Adversarial Scrutiny", rounds = 4))), ISS, CFG)
REP_ISS$quote_found[2] <- FALSE
REP_ISS$proposition[3] <- "Should <script>alert(1)</script> be escaped?"
REP_DOC  <- list(chars = 12345L, pages = 3L)
REP_INFO <- list(doc_name = "brief.pdf", provider = "deepseek", model = "deepseek-chat",
                 summary = "A subsidy reform.", excerpt = list(truncated = TRUE, used = 4000, total = 12345),
                 generated = "12 December 2026 10:00")

test_that("the HTML report covers every issue and its structure, and escapes content", {
  html <- topic_report_html(REP_DOC, REP_INFO, REP_ISS, CFG)
  for (q in c("Should A?", "Should B?")) expect_match(html, q, fixed = TRUE)
  expect_match(html, "Courtroom", fixed = TRUE)
  expect_match(html, gsub("[[:space:]]+", " ", cfg_find(CFG$debate_modes, "Courtroom")$suited_to), fixed = TRUE)
  expect_match(html, "binary call", fixed = TRUE)
  expect_match(html, "Not located in the extracted text", fixed = TRUE)
  expect_match(html, "about 32% of its 12,345 characters", fixed = TRUE)
  expect_match(html, "2 of 3 were located", fixed = TRUE)
  expect_match(html, "deepseek / deepseek-chat", fixed = TRUE)
  expect_match(html, "&lt;script&gt;", fixed = TRUE)
  expect_false(grepl("<script>alert", html, fixed = TRUE))
  txt <- topic_report_text(REP_DOC, REP_INFO, REP_ISS)
  expect_match(txt, "Suggested structure: Free panel", fixed = TRUE)
  expect_match(txt, "(not located in the extracted text)", fixed = TRUE)
})

test_that("the report is saved in its own folder, with manifest and index row", {
  real <- get("html_to_pdf", envir = globalenv())
  withr::defer(assign("html_to_pdf", real, envir = globalenv()))
  assign("html_to_pdf", function(html, file) stop("no browser"), envir = globalenv())   # force the fallback
  root <- tempfile("reports_"); dir.create(root)
  out <- save_topic_report(root, REP_INFO, "<html/>", topic_report_text(REP_DOC, REP_INFO, REP_ISS), 3)
  expect_equal(out$method, "text")
  expect_true(file.exists(out$file)); expect_gt(file.size(out$file), 1000)
  expect_match(basename(out$folder), "__issues-brief-pdf$")
  man <- jsonlite::fromJSON(file.path(out$folder, "manifest.json"))
  expect_equal(man$kind, "topic_finder_issues"); expect_equal(man$issues, 3)
  idx <- utils::read.csv(file.path(root, "index.csv"))
  expect_equal(names(idx), c("saved_at", "topic", "mode", "moderator", "agents", "rounds",
                             "est_cost_usd", "folder", "n_files"))
  expect_equal(idx$folder, basename(out$folder))

  assign("html_to_pdf", function(html, file) writeLines("%PDF-1.4", file), envir = globalenv())
  f <- tempfile(fileext = ".pdf")
  expect_equal(write_topic_report(f, "<html/>", "t", "T"), "html")
})

# ---- step 1: the count is a ceiling, and large requests are batched ----------------

# A stub llm_json that answers call k with batches[[k]] (a list of issues, or
# NULL for a failed call), recording every prompt it was given.
batched_stub <- function(batches, env = globalenv()) {
  real <- get("llm_json", envir = env)
  withr::defer(assign("llm_json", real, envir = env), envir = parent.frame())
  log <- new.env(); log$prompts <- list()
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    k <- length(log$prompts) + 1
    log$prompts[[k]] <- messages
    b <- if (k <= length(batches)) batches[[k]] else NULL
    if (is.null(b)) return(list(ok = FALSE, error = paste("batch", k, "failed"), parsed = NULL))
    list(ok = TRUE, model = "m", provider = provider_id,
         usage = list(prompt_tokens = 100, completion_tokens = 50),
         parsed = list(document_summary = paste("summary", k), issues = b))
  }, envir = env)
  log
}
qs <- function(from, to) lapply(from:to, function(i) issue(i - from + 1, paste0("Question ", i, "?"), 100 - i))

test_that("the prompt asks for UP TO n, forbids padding, and lists issues already found", {
  m <- build_issue_messages("doc", "d", n = 7)
  expect_match(m[[1]]$content, "Find UP TO 7 distinct issues", fixed = TRUE)
  expect_match(m[[1]]$content, "never pad the list", fixed = TRUE)
  expect_false(grepl("ALREADY been found", m[[1]]$content, fixed = TRUE))
  m2 <- build_issue_messages("doc", "d", n = 5, exclude = c("Should A?", ""))
  expect_match(m2[[1]]$content, "ALREADY been found", fixed = TRUE)
  expect_match(m2[[1]]$content, "- Should A?", fixed = TRUE)
})

test_that("fifteen issues come in two batches, ranked 1..15, the second excluding the first", {
  log <- batched_stub(list(qs(1, 10), qs(11, 15)))
  r <- extract_issues(CFG, DOC, "d", "deepseek", "k", n = 15)
  expect_true(r$ok)
  expect_equal(nrow(r$issues), 15); expect_equal(r$issues$rank, 1:15)
  expect_equal(r$issues$proposition[c(1, 11, 15)], c("Question 1?", "Question 11?", "Question 15?"))
  expect_equal(r$batches, 2); expect_equal(r$requested, 15)
  expect_equal(r$usage$prompt_tokens, 200)                     # summed over both calls
  expect_match(log$prompts[[1]][[1]]$content, "UP TO 10", fixed = TRUE)
  expect_match(log$prompts[[2]][[1]]$content, "UP TO 5", fixed = TRUE)
  expect_match(log$prompts[[2]][[1]]$content, "- Question 3?", fixed = TRUE)
  expect_equal(r$summary, "summary 1")
})

test_that("a thin document stops early instead of asking again", {
  log <- batched_stub(list(qs(1, 6)))
  r <- extract_issues(CFG, DOC, "d", "deepseek", "k", n = 20)
  expect_equal(nrow(r$issues), 6); expect_equal(r$requested, 20)
  expect_length(log$prompts, 1)                                # 6 < 10 asked: no second call
})

test_that("a failed later batch keeps the issues already found, with a note", {
  batched_stub(list(qs(1, 10), NULL))
  r <- extract_issues(CFG, DOC, "d", "deepseek", "k", n = 20)
  expect_true(r$ok); expect_equal(nrow(r$issues), 10)
  expect_match(r$note, "further batch failed", fixed = TRUE)
  batched_stub(list(NULL))
  r0 <- extract_issues(CFG, DOC, "d", "deepseek", "k", n = 20)
  expect_false(r0$ok); expect_match(r0$error, "batch 1 failed", fixed = TRUE)
})

test_that("a later batch restating an earlier issue is dropped; the count is clamped", {
  again <- c(list(issue(1, "question 2", 90)), qs(11, 14))   # restates "Question 2?"
  batched_stub(list(qs(1, 10), again))
  r <- extract_issues(CFG, DOC, "d", "deepseek", "k", n = 15)
  expect_equal(sum(grepl("^question 2", tolower(r$issues$proposition))), 1)
  expect_equal(nrow(r$issues), 14)
  log <- batched_stub(list(qs(1, 10), qs(11, 20), qs(21, 30)))
  expect_equal(extract_issues(CFG, DOC, "d", "deepseek", "k", n = 50)$requested, 20)
  expect_equal(extract_issues(CFG, DOC, "d", "deepseek", "k", n = "x")$requested, TOPIC_N_ISSUES)
})

test_that("structures for fifteen issues are batched; a failed batch falls back to the default", {
  iss15 <- normalize_issues(list(issues = qs(1, 15)), DOC, n = 15)
  real <- get("llm_json", envir = globalenv())
  withr::defer(assign("llm_json", real, envir = globalenv()))
  sizes <- integer(0)
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    k <- length(sizes) + 1
    sizes <<- c(sizes, length(gregexpr("\n[0-9]+\\. ", messages[[2]]$content)[[1]]))
    if (k == 2) return(list(ok = FALSE, error = "HTTP 503", parsed = NULL))
    list(ok = TRUE, usage = list(prompt_tokens = 10, completion_tokens = 5),
         parsed = list(structures = lapply(1:10, function(i) list(issue = i, panel = "free", mode = "Oxford", rounds = 4))))
  }, envir = globalenv())
  s <- suggest_structures(CFG, iss15, "deepseek", "k")
  expect_length(sizes, 2)                                       # 10 + 5, two calls
  expect_true(s$ok)
  expect_equal(s$issues$structure_source, c(rep("suggested", 10), rep("default", 5)))
  expect_match(s$error, "5 issue(s) fell back", fixed = TRUE)
  expect_equal(nrow(s$issues), 15)
})

test_that("poppler font warnings are counted and muffled; other messages pass; empty pages counted", {
  skip_if_not_installed("pdftools")
  p <- tmp_file("pdf", "x")                                   # content irrelevant: pdf_text is mocked
  local_mocked_bindings(pdf_text = function(...) {
    for (i in 1:3) message("PDF error: Invalid Font Weight")
    c("Page one has real text.", "   ", "Page three too.")
  }, .package = "pdftools")
  expect_silent(d <- read_document_text(p, "report.pdf"))     # nothing reaches the console
  expect_true(d$ok)
  expect_equal(d$pdf_messages, 3L)
  expect_equal(d$empty_pages, 1L); expect_equal(d$pages, 3L)
  expect_match(d$text, "Page three too.", fixed = TRUE)
  local_mocked_bindings(pdf_text = function(...) { message("something else"); "text" }, .package = "pdftools")
  expect_message(read_document_text(p, "report.pdf"), "something else")
  expect_equal(read_document_text(tmp_file("txt", "plain"), "a.txt")$pdf_messages, 0L)
})
