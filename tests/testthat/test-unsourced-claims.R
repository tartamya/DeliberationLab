# Evidence claims that name no source (the user's request, 1 Jan 2027; R/integrity.R): prose
# such as "studies show" or "found in legal databases" with nothing specific behind it. The
# citation check only sees numbered markers, so a debate that cited "access-to-justice studies"
# for a 60% figure four times was marked clean. A word pattern: no AI call.

UN_T <- function(agent, text, round = 1L, ok = TRUE) list(round = round, agent = agent, text = text, ok = ok)

test_that("flagged: claims of a body of evidence, or a vague place, with nothing specific", {
  flag <- function(s) unsourced_claims(list(UN_T("A", s)))$n
  expect_equal(flag("Access-to-justice studies in comparable jurisdictions (found in legal databases) show abandonment rates exceeding 60% here."), 1)
  expect_equal(flag("Cost-benefit analyses of analogous regimes under the IT Act show that bright-line safe harbours preserve participation."), 1)   # a law is not a source
  expect_equal(flag("The importer-liability doctrine (found in Indian product-liability commentary) supports precisely this structure here."), 1)
  expect_equal(flag("Historical evidence from Western Maharashtra hill-cutting projects shows that engineered substitutes cost more."), 1)          # a place is not a source
  expect_equal(flag("It is well documented that victims abandon claims when the defendant is unclear to them."), 1)
})

test_that("not flagged: a named source, a negation, a hypothetical, a back-reference, an honest caveat, a fragment", {
  flag <- function(s) unsourced_claims(list(UN_T("A", s)))$n
  expect_equal(flag("A 2021 study of 4,000 claims shows abandonment rates of about 30% in the sample."), 0)              # a year
  expect_equal(flag("Studies show the effect is small in randomised trials of adults [3] and children."), 0)             # a marker
  expect_equal(flag("IMA surveys report that about 75% of doctors have faced violence at work."), 0)                      # an organisation's acronym
  expect_equal(flag("Surveys published in the *Indian Journal of Psychiatry* report burnout rates among residents."), 0)  # a journal
  expect_equal(flag("The major literature (Shanafelt, West, Tawfik and others) has shown links to patient safety."), 0)   # authors
  expect_equal(flag("Rural-posting avoidance is well documented (NMC and WHO HRH data show severe maldistribution)."), 0) # named just after
  expect_equal(flag("But these studies do not show that the gains were caused by the distress of the workers."), 0)      # a negation
  expect_equal(flag("No evidence suggests ethanol affects body structure or crashworthiness directly in cars."), 0)
  expect_equal(flag("The tribunal may pierce the default where lineage evidence shows a specific component defect."), 0)  # a hypothetical
  expect_equal(flag("The cited user surveys and parliamentary statements establish that many drivers notice the cost."), 0)   # points back
  expect_equal(flag("What the evidence strongly shows here."), 0)                                                         # a fragment
  u <- unsourced_claims(list(UN_T("A", "This mirrors instruments India already uses (a found lead only: studies show this, but I have not read the passages, so I do not present them as verified).")))
  expect_equal(u$n, 0); expect_equal(u$hedged, 1L)                                                                        # honest: counted apart
  expect_equal(unsourced_claims(list(UN_T("A", "[ERROR: HTTP 503] studies show everything is fine today.", ok = FALSE)))$n, 0)   # failed turns
})

test_that("per participant, and the same figure repeated in several unsourced claims", {
  h <- list(
    UN_T("Advocate (Lawyer)", "Access-to-justice studies in multi-party contexts (found in legal databases) show abandonment rates exceeding 60% for victims."),
    UN_T("Economist", "Economic models of multi-party software liability show that residual risk is a fixed cost for small firms.", 2L),
    UN_T("Advocate (Lawyer)", "Access-to-justice studies in liability contexts (found in legal databases) show abandonment rates exceeding 60% when capped.", 3L))
  u <- unsourced_claims(h)
  expect_equal(u$n, 3); expect_equal(u$by_agent[["Advocate (Lawyer)"]], 2L)
  expect_equal(u$repeats[[1]]$figure, "60%"); expect_equal(u$repeats[[1]]$times, 2L)
  f <- .check_unsourced(h)
  expect_equal(f$status, "warn")                                                                   # a figure with no source
  expect_match(f$detail, "3 evidence claims name no source (Advocate 2, Economist 1)", fixed = TRUE)
  expect_match(f$detail, "Advocate used 60% in 2 of them", fixed = TRUE)
  ok <- .check_unsourced(list(UN_T("A", "Research suggests that examples can improve ideation, though they can also cause fixation.")))
  expect_equal(ok$status, "ok"); expect_match(ok$detail, "1 evidence claim name no source", fixed = TRUE)   # a few general claims: listed, not a warning
  expect_match(.check_unsourced(list(UN_T("A", "A plain argument with no evidence claims at all in it.")))$detail, "no claim of", fixed = TRUE)
  expect_null(.check_unsourced(list()))
})

test_that("in Run Integrity, and listed with each claim's round and speaker", {
  h <- list(UN_T("Advocate", "Access-to-justice studies (found in legal databases) show abandonment rates exceeding 60% for victims."))
  ri <- run_integrity(h)
  expect_true(any(vapply(ri$findings, function(x) x$name == "Unsourced claims", logical(1))))
  html <- as.character(unsourced_html(unsourced_claims(h)))
  expect_match(html, "Evidence claims with no source (1)", fixed = TRUE)
  expect_match(html, "Round 1, Advocate:", fixed = TRUE); expect_match(html, "<mark>", fixed = TRUE)
  expect_null(unsourced_html(unsourced_claims(list(UN_T("A", "Nothing to see in this plain sentence here.")))))
})

test_that("the Consensus page lists them (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    rv$history <- list(UN_T("Advocate", "Access-to-justice studies (found in legal databases) show abandonment rates exceeding 60% for victims."))
    session$flushReact()
    expect_match(paste(as.character(output$unsourced_card$html)), "Evidence claims with no source (1)", fixed = TRUE)
    expect_match(paste(as.character(output$run_integrity_card$html)), "Unsourced claims", fixed = TRUE)
  })
})
