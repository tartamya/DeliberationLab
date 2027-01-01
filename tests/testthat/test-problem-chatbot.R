# Answering the Clarify questions through an outside chatbot (the user's request, 1 Jan
# 2027): the questions and the problem copied as a prompt, the chatbot's reply pasted back
# and the answer boxes filled. The answers are the chatbot's, not the user's: the
# refinement gets them as working assumptions, and the report says so. No AI call is made.

# The scripted models and fixtures of test-problem.R (test files do not share them).
PTEXT <- "Our rural clinics keep losing vaccines because the power is unreliable."
P_DRAFT <- list(
  ambiguities = list(list(quote = "unreliable", readings = list("frequent outages", "voltage swings"), question = "What does unreliable mean here?"),
                     list(quote = "invented words", readings = list("a"), question = "q?")),                    # not in the statement: dropped
  assumptions = list(list(assumption = "Power cuts cause the losses", if_false = "Fixing power changes nothing", testable = TRUE,
                          test = "Compare losses on days with and without outages")),
  symptoms = list("Vaccines discarded", "Clinic staff complain about outages"),
  underlying_problem = "Vaccines are not kept at 2-8 C through power interruptions.",
  scope = list(`in` = list("Rural primary health centres"), out = list("Urban hospitals"), constraints = list("No new grid connection"),
               stakeholders = list("Clinic staff", "Patients"), time_horizon = "two years (assumed)", geography = "one district (assumed)"),
  success_criteria = list(list(criterion = "Fewer doses lost", metric = "doses discarded per month", baseline = "unknown",
                               target = "below 2% of doses", timeframe = "within 12 months", how_measured = "stock registers"),
                          list(criterion = "Better cold chain", metric = "", baseline = "", target = "better", timeframe = "", how_measured = "")),
  precise_statement = "Rural primary health centres in one district lose vaccine doses when power interruptions break the 2-8 C cold chain.")
P_CRIT <- list(missed_ambiguities = list(list(quote = "keep losing", readings = list("every week", "now and then"), question = "How often?")),
               missed_assumptions = list(list(assumption = "Staff log discarded doses", if_false = "The baseline is unknowable", testable = TRUE, test = "Audit registers")),
               objections = list(list(section = "criteria", objection = "'Better cold chain' cannot be measured.")), solution_in_statement = FALSE)
P_REV <- P_DRAFT
P_REV$assumptions <- c(P_DRAFT$assumptions, P_CRIT$missed_assumptions)
P_REV$success_criteria <- P_DRAFT$success_criteria[1]
P_REV$precise_statement <- "Rural primary health centres in one district discard vaccine doses when power interruptions break the 2-8 C cold chain."

stub_prob <- function(fail = character(0), env = parent.frame(), where = globalenv()) {
  calls <- new.env(); calls$roles <- character(0); calls$users <- character(0); calls$providers <- character(0)
  orig <- get("llm_json", envir = where)
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) {
    sys <- messages[[1]]$content
    role <- if (grepl("PROBLEM DEFINITION CHALLENGER", sys)) "challenger" else if (grepl("You are REVISING", sys)) "reviser" else "drafter"
    calls$roles <- c(calls$roles, role); calls$users <- c(calls$users, messages[[2]]$content); calls$providers <- c(calls$providers, provider_id)
    if (role %in% fail) return(list(ok = FALSE, error = "HTTP 503", parsed = NULL, provider = provider_id))
    p <- switch(role, drafter = P_DRAFT, challenger = P_CRIT, reviser = P_REV)
    list(ok = TRUE, parsed = p, provider = provider_id, model = "m", usage = list(prompt_tokens = 100, completion_tokens = 50))
  }, envir = where)
  withr::defer(assign("llm_json", orig, envir = where), envir = env)
  calls
}
P_ROLES <- list(drafter = list(provider = "mistral", key = "k1"), challenger = list(provider = "deepseek", key = "k2"))

CB_P <- list(original = "Should our clinics cut waiting times?", background = "Three rural clinics.",
  analysis = list(statement = "Reduce the median wait at three rural clinics.", ambiguities = list(
    list(quote = "waiting times", question = "Which wait: booking or in the room?", readings = list("days to appointment", "minutes in the waiting room")),
    list(quote = "our clinics", question = "All clinics or the rural ones?", readings = list()),
    list(quote = "cut", question = "By how much, and by when?", readings = list()))))

test_that("the prompt carries the problem, the background, the numbered questions and a fixed reply form", {
  pr <- prob_chatbot_prompt(CB_P)
  expect_match(pr, "PROBLEM:\nShould our clinics cut waiting times?", fixed = TRUE)
  expect_match(pr, "CURRENT WORKING STATEMENT OF IT:\nReduce the median wait", fixed = TRUE)
  expect_match(pr, "BACKGROUND:\nThree rural clinics.", fixed = TRUE)
  expect_match(pr, 'Q1. About "waiting times": Which wait: booking or in the room? (it could mean: days to appointment / minutes in the waiting room)', fixed = TRUE)
  expect_match(pr, 'Q3. About "cut": By how much, and by when?', fixed = TRUE)
  expect_match(pr, "A1: <your answer>\nA2: <your answer>", fixed = TRUE); expect_match(pr, "from A1 to A3", fixed = TRUE)
  expect_match(pr, "write UNKNOWN", fixed = TRUE)
  same <- CB_P; same$analysis$statement <- CB_P$original
  expect_false(grepl("CURRENT WORKING STATEMENT", prob_chatbot_prompt(same), fixed = TRUE))      # not repeated when unchanged
  expect_equal(prob_chatbot_prompt(list(original = "x", analysis = list(ambiguities = list()))), "")
})

test_that("the reply is read in the forms chatbots use; UNKNOWN and missing answers stay blank", {
  pa <- function(t) prob_parse_chatbot_answers(t, 3)
  expect_equal(pa("A1: Minutes in the room.\nA2: The three rural clinics.\nA3: UNKNOWN"), c("Minutes in the room.", "The three rural clinics.", ""))
  expect_equal(pa("Sure! Here you go:\n\n**A1:** Days to an appointment.\n**A2.** All clinics\nbut rural first.\n**A3** - Halve it within a year."),
               c("Days to an appointment.", "All clinics but rural first.", "Halve it within a year."))   # preamble, bold, a second line
  expect_equal(pa("1. Waiting room minutes\n2) rural only\n3. Not known."), c("Waiting room minutes", "rural only", ""))
  expect_equal(pa("Q1: Which wait?\nA1: booking\nQ2: which clinics\nA2: rural\nQ3: how much\nA3: 30% by 2028"), c("booking", "rural", "30% by 2028"))
  expect_equal(pa("A1 \u2013 booking days\nA5: out of range\nA2: \"rural\""), c("booking days", "rural", ""))
  expect_equal(pa("Answer 3: a third by 2028\nAnswer 1: booking"), c("booking", "", "a third by 2028"))         # any order
  expect_equal(pa("A1: first\nA1: second"), c("first", "", ""))                                                 # the first of a repeat
  expect_equal(pa(""), c("", "", "")); expect_equal(pa("no labels at all"), c("", "", ""))
  expect_equal(prob_parse_chatbot_answers("A1: x", 0), character(0))
})

test_that("chatbot answers reach the refinement apart from the user's, as working assumptions", {
  m <- prob_draft_messages("P", previous = CB_P$analysis, answers = list(
    list(quote = "waiting times", question = "Which wait?", answer = "Days to appointment", source = "chatbot"),
    list(quote = "our clinics", question = "Which clinics?", answer = "The rural three", source = "user"),
    list(quote = "cut", question = "How much?", answer = "", source = "chatbot")))[[2]]$content
  expect_match(m, "THE USER'S ANSWERS:\n- \"our clinics\" (Which clinics?): The rural three", fixed = TRUE)
  expect_match(m, "ANSWERS SUGGESTED BY AN AI CHATBOT (not confirmed by the user). Treat them as working assumptions", fixed = TRUE)
  expect_match(m, "- \"waiting times\" (Which wait?): Days to appointment", fixed = TRUE)
  user_part <- sub("ANSWERS SUGGESTED.*$", "", m)
  expect_false(grepl("Days to appointment", user_part, fixed = TRUE))                              # never under the user's answers
  plain <- prob_draft_messages("P", previous = CB_P$analysis, answers = list(list(quote = "q", question = "?", answer = "a")))[[2]]$content
  expect_false(grepl("AI CHATBOT", plain, fixed = TRUE)); expect_match(plain, "THE USER'S ANSWERS", fixed = TRUE)   # unmarked answers: the user's, as before
})

test_that("the record keeps whose each answer was: pending, in the log, and in the report", {
  p <- prob_with_pending(CB_P, c("Days to appointment", "The rural three", ""), c("chatbot", "user", "chatbot"))
  expect_equal(vapply(p$pending, `[[`, "", "source"), c("chatbot", "user"))
  expect_equal(prob_pending_source_for(p), c("chatbot", "user", ""))
  h <- prob_qa_html(p)
  expect_match(h, "Days to appointment</b> <i>(suggested by an AI chatbot; not confirmed)</i>", fixed = TRUE)
  expect_false(grepl("The rural three</b> <i>(suggested", h, fixed = TRUE))
  expect_equal(prob_with_pending(CB_P, c("x", "", ""))$pending[[1]]$source, "user")             # no sources given: the user's
  lg <- prob_log_round(CB_P, "refinement", answers = list(list(quote = "q", question = "?", answer = "a", source = "chatbot"), list(quote = "r", question = "?", answer = "b")))
  expect_equal(vapply(lg$iterations[[1]]$answers, `[[`, "", "source"), c("chatbot", "user"))
  done <- CB_P; done$answered <- list(list(quote = "waiting times", question = "Which wait: booking or in the room?", answer = "Days", source = "chatbot"))
  expect_match(prob_qa_html(done), "Days</b> <i>(suggested by an AI chatbot; not confirmed)</i>", fixed = TRUE)
})

test_that("the Problem tab: copy, paste, fill; the user's own answers are kept; whose answer it is reaches the refinement (testServer)", {
  e <- load_app_env()
  calls <- stub_prob(where = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "Twelve centres.", prob_drafter = "mistral", prob_challenger = "deepseek",
                      language = "", topic = "old topic", problem_details = "")
    session$setInputs(prob_run = 1)
    expect_true(prob_analysed(rv$prob)); n <- length(rv$prob$analysis$ambiguities); expect_equal(n, 1)
    ui <- paste(as.character(output$prob_clarify$html))
    expect_match(ui, "No one can answer? Ask a chatbot", fixed = TRUE); expect_match(ui, "Copy questions as a chatbot prompt", fixed = TRUE)
    expect_match(output$prob_chatbot_prompt_txt, "Q1. About \"unreliable\"", fixed = TRUE)
    session$setInputs(prob_chatbot_copy = 1)                                                     # the prompt goes to the clipboard (no error)
    # a reply with no labels: nothing filled, and the user is told why
    session$setInputs(prob_chatbot_reply = "I think it means outages.", prob_chatbot_fill = 1)
    expect_length(rv$prob_ai_filled %||% list(), 0)
    expect_match(paste(as.character(output$prob_chatbot_status$html)), "No answers found", fixed = TRUE)
    # an answer the user typed is kept unless they ask to replace it
    session$setInputs(prob_ans_1 = "Outages twice a week", prob_chatbot_reply = "A1: Frequent outages, several a week.", prob_chatbot_replace = FALSE, prob_chatbot_fill = 2)
    expect_length(rv$prob_ai_filled %||% list(), 0)
    expect_match(paste(as.character(output$prob_chatbot_status$html)), "kept 1 you had typed", fixed = TRUE)
    session$setInputs(prob_chatbot_replace = TRUE, prob_chatbot_fill = 3)
    expect_equal(unname(unlist(rv$prob_ai_filled)), "Frequent outages, several a week.")
    expect_match(paste(as.character(output$prob_chatbot_status$html)), "Filled 1 of 1 answer from the chatbot", fixed = TRUE)
    # the box now holds the chatbot's answer (as the browser would after the update): it is the chatbot's
    session$setInputs(prob_ans_1 = "Frequent outages, several a week.")
    expect_equal(prob_now()$pending[[1]]$source, "chatbot")
    expect_match(prob_qa_html(prob_now()), "suggested by an AI chatbot", fixed = TRUE)
    # refined as the chatbot's suggestion, not as the user's answer
    session$setInputs(prob_corrections = "", prob_statement_edit = "", prob_refine = 1)
    u <- tail(calls$users, 1)
    expect_match(u, "ANSWERS SUGGESTED BY AN AI CHATBOT", fixed = TRUE); expect_match(u, "Frequent outages, several a week.", fixed = TRUE)
    expect_false(grepl("THE USER'S ANSWERS", u, fixed = TRUE))
    expect_equal(rv$prob$iterations[[length(rv$prob$iterations)]]$answers[[1]]$source, "chatbot")
    expect_length(rv$prob_ai_filled, 0)                                                         # a new round: the marks go with the old questions
  })
})

test_that("an answer the user changes after filling is the user's (testServer)", {
  e <- load_app_env()
  calls <- stub_prob(where = e)
  shiny::testServer(e$server, {
    session$setInputs(prob_text = PTEXT, prob_background = "", prob_drafter = "mistral", prob_challenger = "deepseek", language = "", topic = "t", problem_details = "")
    session$setInputs(prob_run = 1)
    session$setInputs(prob_chatbot_reply = "A1: Frequent outages.", prob_chatbot_fill = 1)
    session$setInputs(prob_ans_1 = "Frequent outages, I checked: three a week.")                 # edited by the user
    expect_equal(prob_now()$pending[[1]]$source, "user")
    session$setInputs(prob_corrections = "", prob_statement_edit = "", prob_refine = 1)
    u <- tail(calls$users, 1)
    expect_match(u, "THE USER'S ANSWERS:\n- \"unreliable\"", fixed = TRUE); expect_false(grepl("AI CHATBOT", u, fixed = TRUE))
  })
})
