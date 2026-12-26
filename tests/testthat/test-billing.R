# The Billing tab (R/billing.R; the user's design, 2026-12-25): a fee per stage
# in INR, the author and the client, on every report of that stage.

B_FULL <- list(fees = list(problem = 5000, topic = 3000, planner = 2500, deliberation = 1500000, consensus = 5000,
                           rootcause = 8000, invention = 12345.5),
               author = list(name = "A. Author", organisation = "Lab & Co", email = "a@example.org", phone = "+91 98000 00000"),
               requested_by = "Client <Ltd>")

test_that("rupees are written with Indian digit grouping", {
  expect_equal(format_inr(0), "0"); expect_equal(format_inr(999), "999"); expect_equal(format_inr(1000), "1,000")
  expect_equal(format_inr(12500), "12,500"); expect_equal(format_inr(125000), "1,25,000")
  expect_equal(format_inr(1250000), "12,50,000"); expect_equal(format_inr(123456789), "12,34,56,789")
  expect_equal(format_inr(12345.5), "12,345.50"); expect_equal(format_inr(NA), "")
})

test_that("a text file is read -- names in any case, amounts with commas, Rs, INR or the rupee sign", {
  r <- billing_parse_text(c("# fees", "", "Problem = 5,000", "topic finding: Rs. 3000", "PLANNER = INR 2500", "Debate = \u20b915,00,000",
                            "Root cause = 8000", "rca = ", "Invention = twelve", "Author = A. Author", "Organization = Lab",
                            "e-mail = a@example.org", "Mobile = 98000", "Client = Client Ltd", "Colour = blue", "no equals sign"))
  b <- r$billing
  expect_equal(b$fees[["problem"]], 5000); expect_equal(b$fees[["topic"]], 3000); expect_equal(b$fees[["planner"]], 2500)
  expect_equal(b$fees[["deliberation"]], 1500000); expect_equal(b$fees[["rootcause"]], 8000)          # "rca =" (empty) changes nothing
  expect_true(is.na(b$fees[["invention"]]))
  expect_equal(b$author$name, "A. Author"); expect_equal(b$author$organisation, "Lab"); expect_equal(b$author$email, "a@example.org")
  expect_equal(b$author$phone, "98000"); expect_equal(b$requested_by, "Client Ltd")
  expect_equal(r$read, 10L)
  expect_length(r$problems, 3)                                                                       # twelve, Colour, no equals sign
  expect_match(paste(r$problems, collapse = "|"), "Invention: not an amount", fixed = TRUE)
  back <- billing_parse_text(billing_to_text(B_FULL))$billing                                        # export, then import again
  expect_equal(back, billing_clean(B_FULL))
})

test_that("the details are saved and read back; a damaged file gives the defaults", {
  f <- tempfile(fileext = ".json")
  expect_true(billing_write(B_FULL, f)); expect_equal(billing_read(f), billing_clean(B_FULL))
  writeLines("{ not json", f); expect_equal(billing_read(f), billing_defaults())
  expect_equal(billing_read(tempfile()), billing_defaults())
})

test_that("the block: the cost in bold 14 pt with the rupee sign, the author, the client -- or nothing", {
  h <- billing_block_html(B_FULL, "deliberation")
  expect_match(h, "<p style='font-weight:bold;font-size:14pt;margin:0 0 4px 0;'>Cost of this report: \u20b915,00,000</p>", fixed = TRUE)
  expect_match(h, "<b>Author:</b> A. Author \u00b7 Lab &amp; Co \u00b7 a@example.org \u00b7 +91 98000 00000", fixed = TRUE)
  expect_match(h, "<b>Report requested by:</b> Client &lt;Ltd&gt;", fixed = TRUE)
  b2 <- B_FULL; b2$fees$consensus <- NA
  expect_false(grepl("Cost of this report", billing_block_html(b2, "consensus"))); expect_match(billing_block_html(b2, "consensus"), "Author:")
  expect_equal(billing_block_html(billing_defaults(), "consensus"), "")
  expect_equal(billing_block_text(B_FULL, "planner")[1], "COST OF THIS REPORT: INR 2,500")
  expect_match(billing_block_md(B_FULL, "invention")[1], "**Cost of this report: \u20b912,345.50**", fixed = TRUE)
})

test_that("the block goes under the report's title, after its date line", {
  blk <- billing_block_html(B_FULL, "consensus")
  doc <- .html_doc("Consensus: X", "<h2>Body</h2>", meta = "2026-12-25")
  out <- with_billing(doc, blk)
  expect_lt(regexpr("class='doc-meta'", out, fixed = TRUE), regexpr("bill-block", out, fixed = TRUE))
  expect_lt(regexpr("bill-block", out, fixed = TRUE), regexpr("<h2>Body</h2>", out, fixed = TRUE))
  no_meta <- with_billing(.html_doc("T", "<p>b</p>"), blk)
  expect_lt(regexpr("</h1>", no_meta, fixed = TRUE), regexpr("bill-block", no_meta, fixed = TRUE))
  expect_identical(with_billing(doc, ""), doc)
  expect_equal(with_billing_text("body", c("COST: INR 1")), "COST: INR 1\n\nbody")
})

test_that("the invention report: the block after its title and date; a PDF page with the same", {
  md <- paste(c("# Invention run: Device", "", "*2026-12-25 10:00*", "", "## Brief", "", "Text"), collapse = "\n")
  m2 <- strsplit(with_billing_md(md, billing_block_md(B_FULL, "invention")), "\n")[[1]]
  expect_equal(m2[3], "*2026-12-25 10:00*"); expect_match(m2[5], "Cost of this report", fixed = TRUE)
  pg <- inv_report_page(md)
  expect_match(pg, "<h1>Invention run: Device</h1>", fixed = TRUE); expect_match(pg, "<h2>Brief</h2>", fixed = TRUE)
  expect_false(grepl("# Invention", pg, fixed = TRUE))
  expect_match(with_billing(pg, billing_block_html(B_FULL, "invention")), "2026-12-25 10:00</div><div class='bill-block'", fixed = TRUE)
})

test_that("the tab: edits are saved automatically, and reports carry them", {
  withr::local_envvar(DELIB_PREFS_DIR = tempfile("prefs_"))
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(bill_fee_consensus = NA, bill_name = "", bill_organisation = "", bill_email = "", bill_phone = "",
                      bill_requested_by = "")                                          # the tab as it opens: never saved over the file
    session$elapse(1500)
    expect_false(file.exists(bill_file))
    session$setInputs(bill_fee_consensus = 5000, bill_name = "A. Author", bill_requested_by = "Client Ltd")   # the user's edits
    session$elapse(1500)                                                               # the save waits for typing to stop
    saved <- billing_read(bill_file)
    expect_equal(saved$fees[["consensus"]], 5000); expect_equal(saved$requested_by, "Client Ltd")
    rv$consensus <- list(summary = "s")                                                # a consensus to bill
    out <- billed_html(.html_doc("Consensus: X", "<p>body</p>", meta = "m"), "consensus")
    expect_match(out, "Cost of this report: \u20b95,000", fixed = TRUE); expect_match(out, "Report requested by:</b> Client Ltd", fixed = TRUE)
    expect_match(billed_text("body", "consensus"), "^COST OF THIS REPORT: INR 5,000")
    expect_match(paste(as.character(output$bill_preview$html)), "Cost of this report", fixed = TRUE)
    expect_equal(session_state()$billing_requested_by, "Client Ltd")                   # the client is saved with the debate
  })
})

test_that("every stage's report carries the block (downloads and the report bundle)", {
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  n <- function(stage) lengths(regmatches(src, gregexpr(paste0('"', stage, '")'), src, fixed = TRUE)))
  expect_gte(n("problem"), 4); expect_gte(n("topic"), 2); expect_gte(n("planner"), 2); expect_gte(n("deliberation"), 4)
  expect_gte(n("consensus"), 4); expect_gte(n("rootcause"), 4); expect_gte(n("invention"), 3)
  expect_match(src, 'downloadButton("inv_pdf", "Report (PDF)"', fixed = TRUE)
  expect_true("Billing" %in% APP_TABS); expect_true("Billing" %in% TABS_ADDED_LATER)
})

test_that("no report carries the AI calls' usage or dollar cost; the Root Cause tab still shows it", {
  eff <- list(id = "E1", statement = "Late deliveries", kind = "observed")
  a <- list(ok = TRUE, root_cause = "Old routing", confidence = "medium", causes = list(), cost = list(calls = 2, tokens_in = 10, tokens_out = 5,
            exact = TRUE, usd = 0.123, by_role = data.frame(role = "analyst", calls = 2, usd = 0.123)))
  expect_match(rca_analysis_html(eff, a), "$0.123", fixed = TRUE)                       # the Root Cause tab
  rca <- list(schema_version = 1L, topic = "T", effects = list(E1 = eff), analyses = list(E1 = a))
  expect_false(grepl("$0.123", rca_report_html(rca), fixed = TRUE)); expect_false(grepl("$0.123", rca_report_text(rca), fixed = TRUE))
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl('put("usage.csv"', src, fixed = TRUE)); expect_false(grepl("estimated_cost_usd", src, fixed = TRUE))
  expect_false(grepl("inv_report_md(inv, ", src, fixed = TRUE))
  wb <- paste(readLines(file.path(APP, "R", "workbench.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl("Total cost", wb, fixed = TRUE)); expect_false(grepl('". Cost: $', wb, fixed = TRUE))
})

test_that("import: an empty value keeps what is on the tab (fees-only files, old exports)", {
  start <- billing_clean(list(requested_by = "Client Ltd", author = list(name = "A. Author"), fees = list(problem = 100)))
  r <- billing_parse_text(c("Problem = 5000", "Author = ", "Requested by = "), start)
  expect_equal(r$billing$requested_by, "Client Ltd"); expect_equal(r$billing$author$name, "A. Author")
  expect_equal(r$billing$fees[["problem"]], 5000); expect_equal(r$read, 1L); expect_length(r$problems, 0)
})

test_that("saving: not before the saved details are on the tab; the Save button; on close", {
  withr::local_envvar(DELIB_PREFS_DIR = tempfile("prefs_"))
  e <- load_app_env()
  billing_write(list(fees = list(problem = 5000), requested_by = "Client Ltd"), billing_file(e$APP_DIR))
  shiny::testServer(e$server, {
    session$setInputs(bill_fee_problem = NA, bill_name = "", bill_organisation = "", bill_email = "", bill_phone = "",
                      bill_requested_by = "")                                          # the tab before the saved details arrive
    session$elapse(1000)
    expect_equal(billing_read(bill_file)$requested_by, "Client Ltd")                  # not overwritten
    session$setInputs(bill_fee_problem = 5000, bill_requested_by = "Client Ltd")       # the saved details arrive
    session$elapse(1000); expect_true(bill_ready())
    session$setInputs(bill_requested_by = "New Client")
    session$elapse(1000); expect_equal(billing_read(bill_file)$requested_by, "New Client")
    session$setInputs(bill_requested_by = "Typed Then Saved", bill_save = 1)           # Save, before the pause
    expect_equal(billing_read(bill_file)$requested_by, "Typed Then Saved")
    session$setInputs(bill_requested_by = "Closed At Once")
  })                                                                                   # the session ends here
  expect_equal(billing_read(billing_file(e$APP_DIR))$requested_by, "Closed At Once")
})

test_that("the server: placeholders get no block; text and Markdown transcripts and generated formats do", {
  withr::local_envvar(DELIB_PREFS_DIR = tempfile("prefs_"))
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(bill_fee_deliberation = 1000, bill_fee_planner = 500, bill_name = "A. Author", bill_organisation = "",
                      bill_email = "", bill_phone = "", bill_requested_by = "Client Ltd")
    expect_equal(billed_text("No debate yet.", "deliberation"), "No debate yet.")          # nothing run: nothing to bill
    expect_false(grepl("bill-block", billed_html(.html_doc("Plan", "<p>No plan.</p>"), "planner")))
    rv$history <- list(list(round = 1)); rv$plan <- list(panel = "x")
    expect_match(billed_text("transcript", "deliberation"), "^COST OF THIS REPORT: INR 1,000")
    md <- strsplit(billed_md("# Deliberation: X\n\nbody", "deliberation"), "\n")[[1]]
    expect_equal(md[1], "# Deliberation: X"); expect_match(md[3], "Cost of this report: \u20b91,000", fixed = TRUE)
    expect_match(billed_html(.html_doc("Plan", "<p>p</p>"), "planner"), "\u20b9500", fixed = TRUE)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  for (s in c('billed_text(paste0(export_txt(rv$history), mod_comments()), "deliberation")',
              'billed_md(paste0(export_markdown(input$topic, rv$history), mod_comments()), "deliberation")',
              'md = billed_md(out, "deliberation"), txt = billed_text(out, "deliberation")',
              'billed_text(plan_to_text(rv$plan, topic), "planner")', 'billed_text(consensus_to_text(rv$consensus, topic'))
    expect_match(src, s, fixed = TRUE)
})

test_that("the settings snapshot hides the author's phone and email", {
  expect_match("bill_phone", SNAP_SECRET_RX); expect_match("bill_email", SNAP_SECRET_RX)
  expect_false(grepl(SNAP_SECRET_RX, "bill_name")); expect_false(grepl(SNAP_SECRET_RX, "bill_fee_problem"))
})

test_that("a client over two lines becomes one line, so the text file still imports", {
  b <- billing_clean(list(requested_by = "Client Ltd\r\n  12 MG Road, Pune\n", author = list(name = "A\nB")))
  expect_equal(b$requested_by, "Client Ltd, 12 MG Road, Pune"); expect_equal(b$author$name, "A, B")
  r <- billing_parse_text(billing_to_text(b))
  expect_length(r$problems, 0); expect_equal(r$billing$requested_by, "Client Ltd, 12 MG Road, Pune")
})

test_that("the tab presets that keep stage tabs also keep Billing (its fees go on their reports)", {
  expect_true("Billing" %in% TAB_PRESETS$debate); expect_true("Billing" %in% TAB_PRESETS$invention)
})

test_that("a first use with no billing file saves what is typed", {
  withr::local_envvar(DELIB_PREFS_DIR = tempfile("prefs_"))
  e <- load_app_env()
  shiny::testServer(e$server, {
    expect_false(file.exists(bill_file))
    session$setInputs(bill_fee_problem = NA, bill_name = "", bill_requested_by = "")   # the empty tab, as the browser first sends it
    session$elapse(1000)
    session$setInputs(bill_requested_by = "First Client"); session$elapse(1000)
    expect_equal(billing_read(bill_file)$requested_by, "First Client")
  })
})
