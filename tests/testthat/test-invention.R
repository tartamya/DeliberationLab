# Invention Engine, phase 1 (R/invention_engine.R). No network and no paid
# calls: the models are scripted (dispatched on the task name that starts each
# system prompt) and the literature services answer from replies built here.

DEV <- "Physical product or device"
iprof <- function(name = DEV) inv_profile(CFG, name)
JUDGE <- list(provider = "deepseek", key = "k-judge", model = NULL, fallbacks = list())

# ---- scripted models -------------------------------------------------------------------------
idea_reply <- function(tag, n = 3, parents = NULL) list(ideas = lapply(seq_len(n), function(k) c(list(
  title = sprintf("%s idea %d", tag, k), summary = sprintf("Summary of %s idea %d.", tag, k),
  mechanism = sprintf("Works by %s principle %d.", tag, k), components = "a box, a valve",
  novel_element = sprintf("the %s twist %d", tag, k), addresses = list("OPP-1", "OPP-99"), method = "ANALOGY"),
  if (!is.null(parents)) list(parents = parents, method = "CROSS_POLLINATION"))))

script_inv <- function(env = parent.frame(), fail = character(0), merge_groups = list(), compare = NULL, votes = NULL,
                       follow_pairs = FALSE, same_as = "",
                       framed = list(statement = "Rural clinics lose vaccines when the power fails for days; kerosene fridges are unreliable.",
                                     quotes = list("Clinics lose power for days at a time", "a quote the documents never contain"),
                                     other_problems = list("Staff are not trained to read fridge thermometers", ""))) {
  calls <- new.env(); calls$n <- list(); calls$msgs <- list()
  orig <- get("llm_json", envir = globalenv())
  fake <- function(cfg, provider_id, messages, api_key, ...) {
    sys <- messages[[1]]$content; task <- sub("^([A-Z -]+)\\..*$", "\\1", substr(sys, 1, 40))
    calls$n[[task]] <- (calls$n[[task]] %||% 0L) + 1L
    calls$msgs[[length(calls$msgs) + 1]] <- list(task = task, provider = provider_id, key = api_key, messages = messages)
    ok <- function(x) list(ok = TRUE, parsed = x, provider = provider_id, model = "m", usage = list(prompt_tokens = 1000, completion_tokens = 500))
    if (task %in% fail) return(list(ok = FALSE, error = "down", provider = provider_id))
    usr <- messages[[2]]$content
    switch(task,
      "INVENTION BRIEF" = ok(c(if (grepl("NO PROBLEM STATEMENT WAS GIVEN", sys)) list(problem = framed),
                               list(fields = list("function" = "Keep vaccines at 2-8 C", environment = "rural clinics",
                                                constraints = "no grid power", success = "30 days", current = "kerosene fridges"),
        opportunities = list(list(kind = "TRADEOFF", text = "Insulation vs access", improve = "insulation", worsens = "access",
                                  quote = "Clinics lose power for days at a time"),
                             list(kind = "NEED", text = "Cheap cold storage", quote = "a sentence that is not in the document at all"),
                             list(kind = "WHATEVER", text = "Unknown kind becomes a need"),
                             list(kind = "LIMIT", text = ""))))),
      "GENERATE IDEAS" = ok(idea_reply(sub("^GENERATE IDEAS. You are the ([^ ]+).*$", "\\1", sys))),
      "CROSS-POLLINATE" = {
        pr <- regmatches(usr, regexpr("YOUR ASSIGNED PAIR: \\[IDEA-[0-9]{6}\\] and \\[IDEA-[0-9]{6}\\]", usr))
        par <- if (follow_pairs && length(pr)) as.list(regmatches(pr, gregexpr("IDEA-[0-9]{6}", pr))[[1]])
               else list("IDEA-000001", "IDEA-999999")
        ok(idea_reply(paste0("X", calls$n[[task]]), 2, parents = par)) },
      "DUPLICATE IDEAS" = ok(list(groups = merge_groups)),
      "COMBINE IDEAS" = { cm <- sub("^.*\nCombine: ([^\n]*)\n.*$", "\\1", usr)
        ok(idea_reply(paste0("M", calls$n[[task]]), 1, parents = as.list(regmatches(cm, gregexpr("IDEA-[0-9]{6}", cm))[[1]]))) },
      "SAME IDEA CHECK" = ok(list(same_as = same_as, why = "same principle")),
      "SEARCH QUERIES" = ok(list(queries = lapply(regmatches(usr, gregexpr("IDEA-[0-9]{6}", usr))[[1]], function(id)
                                   list(idea_id = id, queries = list(paste("query for", id)))))),
      "PRIOR ART COMPARISON" = ok(compare %||% list(closest = list(list(ref = "R1", relation = "CLOSE", shared = "cooling",
                                                                        difference = "uses ice", quote = "")),
                                                   difference_summary = "Uses ice rather than sorbent")),
      "VOTE" = ok(votes %||% list(ranking = lapply(regmatches(usr, gregexpr("\\[IDEA-[0-9]{6}\\]", usr))[[1]], function(x)
                                   list(idea_id = gsub("[][]", "", x), reason = "good")))),
      "INVENTION PROFILE" = ok(list(profile = list(name = "Kitchen tool", description = "Tools for Indian cooking",
        brief_fields = list(list(name = "Dish", label = "Dish", hint = "which dish")), idea_extra = list(name = "parts", label = "Parts"),
        method_weights = list(ANALOGY = 1, TRADEOFF = "x"), seats = list(list(seat = "ENGINEER", label = "Cook"), list(seat = "NOBODY"), "USER")))),
      list(ok = FALSE, error = paste("unscripted task", task)))
  }
  assign("llm_json", fake, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()), envir = env)
  calls
}

# ---- fake literature services ------------------------------------------------------------------
cr_item <- function(title, doi, abstract = "") list(DOI = doi, title = list(title), author = list(list(family = "Rao")),
  issued = list(`date-parts` = list(list(2019))), `container-title` = list("J Cold"), abstract = abstract, type = "journal-article")
s2_item <- function(title, doi, abstract = "") list(paperId = paste0("p", doi), title = title, year = 2021, authors = list(list(name = "Iyer")),
  venue = "Cool Conf", abstract = abstract, tldr = NULL, externalIds = list(DOI = doi))
lit_fetch <- function(log = new.env(), cr = "ok", s2 = "ok") {
  log$urls <- character(0)
  function(url, query = list(), headers = list(), timeout = 10) {
    log$urls <- c(log$urls, url)
    if (grepl("crossref", url)) {
      if (cr == "down") return(list(status = 503L, body = NULL))
      return(list(status = 200L, body = list(message = list(items = list(
        cr_item("Solar sorption cooling for vaccine storage", "10.1/sorb", "<jats:p>A zeolite water sorption cooler keeps vaccines cold without grid power.</jats:p>"),
        cr_item("A survey of cold chains", "10.1/survey"))))))
    }
    if (grepl("semanticscholar", url)) {
      if (s2 == "down") return(list(status = 429L, body = NULL))
      if (s2 == "empty") return(list(status = 200L, body = list(data = list())))
      return(list(status = 200L, body = list(data = list(
        s2_item("Solar sorption cooling for vaccine storage", "10.1/sorb", "Duplicate of the Crossref record."),
        s2_item("Phase change packs for rural clinics", "10.1/pcm", "Phase change material packs hold 2-8 C for a week.")))))
    }
    list(status = 404L, body = NULL)
  }
}
# arXiv off: these tests are about Crossref and Semantic Scholar (arXiv has its own, test-arxiv.R).
lit_ctx <- function(..., arxiv = FALSE) source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = lit_fetch(...),
                                        cache_dir = tempfile(), sleep = function(s) NULL, use_cache = FALSE, arxiv = arxiv)

with_brief <- function(name = DEV) {
  inv <- inv_new(name, iprof(name))
  inv_set_brief(inv, list("function" = "Keep vaccines at 2-8 C without grid power"), extra = "insulation / without slowing access")
}

# ---- profiles ----------------------------------------------------------------------------------------
test_that("all shipped kinds of invention load and validate cleanly", {
  n <- inv_type_names(CFG)
  expect_gte(length(n), 7)
  expect_true(all(c(DEV, "Research hypothesis or experiment", "Software, algorithm or system") %in% n))
  for (k in n) { v <- inv_validate_profile(cfg_find(inv_types(CFG), k)); expect_true(v$ok, info = paste(k, paste(v$problems, collapse = "; "))) }
  p <- iprof("Research hypothesis or experiment")
  expect_equal(p$idea_extra$name, "prediction"); expect_true("ANALOGY" %in% names(p$method_weights))
})

test_that("a broken profile is repaired, not fatal", {
  v <- inv_validate_profile(list(name = "", brief_fields = list(list(name = "Dish!", label = "Dish")),
                                 method_weights = stats::setNames(as.list(rep(0, length(INV_METHODS))), names(INV_METHODS)),   # every method off
                                 seats = list(list(seat = "NOBODY"))))
  expect_false(v$ok)
  expect_equal(v$profile$brief_fields[[1]]$name, "dish_")
  expect_true(all(unlist(v$profile$method_weights) == 0.5))
  # a profile written before the TRIZ methods existed keeps its weights; the new ones get the default
  old <- inv_validate_profile(list(name = "Old", method_weights = list(ANALOGY = 0, TRADEOFF = 1)))$profile$method_weights
  expect_equal(c(old$ANALOGY, old$TRADEOFF, old$TRIZ_PRINCIPLES, old$IFR), c(0, 1, 0.5, 0.5))
  expect_length(v$profile$seats, length(INV_SEATS))
  expect_equal(v$profile$idea_extra$name, "details")
})

test_that("a custom profile is drafted, validated, and saved to a library file (never the real config in tests)", {
  calls <- script_inv()
  d <- inv_draft_profile(CFG, JUDGE, "Kitchen tools for Indian cooking")
  expect_true(d$ok)
  expect_equal(d$profile$name, "Kitchen tool")
  expect_equal(vapply(d$profile$seats, `[[`, "", "seat"), c("ENGINEER", "USER"))     # unknown seat dropped
  expect_equal(d$profile$method_weights$TRADEOFF, 0.5)                                  # bad weight -> default
  tmp <- tempfile(); dir.create(tmp); file.copy(file.path(APP, "config", "invention_types.json"), tmp)
  inv_save_profile(tmp, d$profile); inv_save_profile(tmp, d$profile)                    # saved twice: replaced, not duplicated
  t2 <- jsonlite::fromJSON(file.path(tmp, "invention_types.json"), simplifyVector = FALSE)$invention_types
  expect_equal(sum(vapply(t2, function(t) identical(t$name, "Kitchen tool"), logical(1))), 1L)
  expect_equal(length(t2), length(inv_types(CFG)) + 1L)
})

# ---- brief ----------------------------------------------------------------------------------------------
test_that("the brief is drafted into the profile's fields; document quotes are checked", {
  calls <- script_inv()
  inv <- inv_draft_brief(inv_new(DEV, iprof()), CFG, JUDGE, "Vaccines spoil in rural clinics",
                         docs = list(list(name = "notes.txt", text = "Field notes. Clinics lose power for days at a time, so vaccines spoil.")))
  b <- inv$brief
  expect_equal(b$fields[["function"]], "Keep vaccines at 2-8 C"); expect_equal(b$fields$current, "kerosene fridges")
  expect_length(b$opportunities, 3)                                                     # the empty one dropped
  expect_equal(vapply(b$opportunities, `[[`, "", "kind"), c("TRADEOFF", "NEED", "NEED"))
  expect_true(b$opportunities[[1]]$quote_found); expect_false(b$opportunities[[2]]$quote_found)
  expect_equal(b$opportunities[[1]]$id, "OPP-1"); expect_equal(b$docs, "notes.txt")
  expect_equal(inv$usage[[1]]$call_type, "invention brief")
  bad <- script_inv(fail = "INVENTION BRIEF")
  inv2 <- inv_draft_brief(inv_new(DEV, iprof()), CFG, JUDGE, "x")
  expect_null(inv2$brief); expect_match(inv2$notes, "Drafting the brief failed")
})

test_that("the user's edits and extra lines shape what the seats see", {
  calls <- script_inv()
  inv <- inv_draft_brief(inv_new(DEV, iprof()), CFG, JUDGE, "Vaccines spoil")
  inv <- inv_set_brief(inv, list(success = "45 days"), include = c("OPP-1", "OPP-3"), extra = "weight / without losing capacity\nmust be repairable locally")
  bt <- inv_brief_text(inv)
  expect_match(bt, "45 days"); expect_match(bt, "\\[OPP-1\\]"); expect_no_match(bt, "\\[OPP-2\\]")
  expect_match(bt, "\\[OPP-U1\\] TRADEOFF: improving weight conflicts with without losing capacity")
  expect_match(bt, "\\[OPP-U2\\] NEED: must be repairable locally")
  inv <- inv_set_brief(inv, extra = "only this line")                                  # user lines are re-read, not piled up
  expect_equal(sum(vapply(inv$brief$opportunities, function(o) identical(o$source, "user"), logical(1))), 1L)
  expect_false(inv_brief_ready(inv_new(DEV, iprof())))
  expect_true(inv_brief_ready(inv))
})

# ---- seats ---------------------------------------------------------------------------------------------------
test_that("seats are spread over providers, renamed per kind, and use only the kind's methods", {
  p <- iprof()
  sp <- inv_seat_plan(p, c("deepseek", "mistral"))
  expect_length(sp, length(p$seats))
  expect_equal(vapply(sp, `[[`, "", "provider"), rep(c("deepseek", "mistral"), length.out = length(sp)))
  expect_true("Manufacturing and cost" %in% vapply(sp, `[[`, "", "label"))
  p2 <- p; p2$method_weights$ANALOGY <- 0
  an <- Filter(function(s) s$seat == "ANALOGIST", inv_seat_plan(p2, "deepseek"))[[1]]
  expect_false("ANALOGY" %in% an$methods); expect_length(an$methods, 2)
  expect_length(inv_seat_plan(p, character(0)), 0)
})

# ---- generation ---------------------------------------------------------------------------------------------
test_that("round 1 is independent and validated; round 2 credits real parents only", {
  calls <- script_inv()
  sp <- inv_seat_plan(iprof(), c("deepseek", "mistral"))[1:3]
  inv <- with_brief()
  inv <- inv_set_brief(inv, extra = "")
  inv$brief$opportunities <- list(list(id = "OPP-1", kind = "NEED", text = "cold", include = TRUE, source = "problem", quote = ""))
  inv <- inv_generate_round1(inv, CFG, sp, n = 3)
  expect_length(inv$ideas, 9)
  i1 <- inv$ideas[[1]]
  expect_equal(i1$addresses, "OPP-1")                         # the invented OPP-99 dropped
  expect_equal(i1$extra, "a box, a valve")                    # the kind's extra field (components) read
  expect_equal(i1$round, 1L); expect_equal(i1$seat, "ENGINEER")
  p1 <- calls$msgs[[1]]$messages
  expect_no_match(p1[[2]]$content, "IDEA-")                   # round 1 sees no one's ideas
  expect_match(p1[[1]]$content, "Trade-off resolution")
  inv <- inv_generate_round2(inv, CFG, sp, n = 2)
  r2 <- Filter(function(i) i$round == 2L, inv$ideas)
  expect_length(r2, 6)
  expect_true(all(vapply(r2, function(i) identical(i$parents, "IDEA-000001"), logical(1))))   # IDEA-999999 dropped
  expect_true(all(vapply(r2, function(i) i$method == "CROSS_POLLINATION", logical(1))))
  cp <- Filter(function(m) m$task == "CROSS-POLLINATE", calls$msgs)[[1]]$messages[[2]]$content
  expect_match(cp, "IDEA-000009")
  # The Engineer's call has no memory of round 1: its own ideas are marked, no one else's are.
  expect_match(cp, "[IDEA-000001] (your own idea)", fixed = TRUE)
  expect_no_match(cp, "[IDEA-000004] (your own idea)", fixed = TRUE)
  expect_equal(sum(gregexpr("(your own idea)", cp, fixed = TRUE)[[1]] > 0), 3L)
  # Every scripted combination builds on IDEA-000001, the Engineer's: flagged on the Engineer's only.
  own_only <- vapply(r2, function(i) identical(i$note, "Built only on this seat's own first-round ideas."), logical(1))
  expect_equal(unname(own_only), unname(vapply(r2, function(i) i$seat == "ENGINEER", logical(1))))
})

test_that("a combination is credited to its parents' seats: they cannot vote for it", {
  calls <- script_inv()
  sp <- inv_seat_plan(iprof(), "deepseek")[1:3]                  # Engineer, Analogist, Combiner
  inv <- inv_generate_round1(with_brief(), CFG, sp, n = 2)        # IDEA-1..2 Engineer, 3..4 Analogist, 5..6 Combiner
  inv <- inv_generate_round2(inv, CFG, sp, n = 2)                 # 7..12, every one built on IDEA-000001 (Engineer's)
  inv <- inv_vote(inv, CFG, sp)
  for (i in inv_active(inv)) for (v in i$votes) expect_false(v$seat %in% inv_contributors(inv, i))
  vp <- Filter(function(m) m$task == "VOTE", calls$msgs)
  eng <- vp[[1]]$messages[[2]]$content; ana <- vp[[2]]$messages[[2]]$content
  r2_ids <- sprintf("[IDEA-%06d]", 7:12)
  for (id in r2_ids) expect_false(grepl(id, eng, fixed = TRUE))  # all built on the Engineer's idea
  expect_true(grepl("[IDEA-000011]", ana, fixed = TRUE))          # the Combiner's combination: fair game for the Analogist
  expect_false(grepl("[IDEA-000009]", ana, fixed = TRUE))         # but not its own
  # Merged duplicates bring their parents' authors along.
  m <- list(ideas = list(
    "IDEA-000001" = list(idea_id = "IDEA-000001", seats = "ENGINEER"),
    "IDEA-000002" = list(idea_id = "IDEA-000002", seats = "USER", parents = "IDEA-000001", merged_into = "IDEA-000003"),
    "IDEA-000003" = list(idea_id = "IDEA-000003", seats = c("COMBINER", "USER"), merged_from = "IDEA-000002")))
  expect_setequal(inv_contributors(m, m$ideas[["IDEA-000003"]]), c("COMBINER", "USER", "ENGINEER"))
  expect_equal(inv_contributors(m, m$ideas[["IDEA-000001"]]), "ENGINEER")
})

test_that("a seat that fails is noted and the others carry on; ideas without a mechanism are dropped", {
  calls <- script_inv(fail = "GENERATE IDEAS")
  inv <- inv_generate_round1(with_brief(), CFG, inv_seat_plan(iprof(), "deepseek")[1:2], n = 2)
  expect_length(inv$ideas, 0); expect_length(inv$notes, 2)
  expect_null(.inv_idea(list(title = "No mechanism"), list(seat = "ENGINEER", label = "E", provider = "p"), list(), 1L, "TRADEOFF", character(0)))
})

test_that("duplicates are merged into the first of a group, with credit; bad groups are ignored", {
  calls <- script_inv(merge_groups = list(list(ids = list("IDEA-000002", "IDEA-000004")), list(ids = list("IDEA-000004", "IDEA-000005")),
                                          list(ids = list("IDEA-000006", "IDEA-777777")), list("IDEA-000003", "IDEA-000001")))
  sp <- inv_seat_plan(iprof(), "deepseek")[1:2]
  inv <- inv_generate_round1(with_brief(), CFG, sp, n = 3)
  inv <- inv_merge_duplicates(inv, CFG, JUDGE)
  expect_equal(inv$ideas[["IDEA-000004"]]$merged_into, "IDEA-000002")
  expect_equal(inv$ideas[["IDEA-000002"]]$seats, c("ENGINEER", "ANALOGIST"))
  expect_null(inv$ideas[["IDEA-000005"]]$merged_into)           # its group overlapped an earlier one
  expect_null(inv$ideas[["IDEA-000006"]]$merged_into)           # partner unknown
  expect_equal(inv$ideas[["IDEA-000001"]]$merged_into, "IDEA-000003")   # a bare list of ids works too
  expect_length(inv_active(inv), 4)
})

# ---- prior art ------------------------------------------------------------------------------------------------
test_that("literature searches combine services, drop duplicates and put records with abstracts first", {
  s <- inv_search_literature(lit_ctx(), "sorption cooler vaccine")
  expect_setequal(s$ok_services, c("crossref", "s2"))
  titles <- vapply(s$records, `[[`, "", "title")
  expect_equal(sum(titles == "Solar sorption cooling for vaccine storage"), 1L)
  expect_equal(titles[length(titles)], "A survey of cold chains")       # no abstract: last
  s2 <- inv_search_literature(lit_ctx(cr = "down", s2 = "down"), "x")
  expect_length(s2$ok_services, 0); expect_gt(length(s2$errors), 0)
})

test_that("ANTICIPATED needs a verified quote; the rules, not the model, set the verdict", {
  recs <- inv_search_literature(lit_ctx(), "q")$records
  idea <- list(idea_id = "IDEA-000001")
  j <- inv_judge_prior_art(idea, recs, list(closest = list(
    list(ref = "R1", relation = "DISCLOSES_ALL", quote = "A zeolite water sorption cooler keeps vaccines cold without grid power"),
    list(ref = "R9", relation = "CLOSE"), "not an object")))
  expect_equal(j$verdict, "ANTICIPATED"); expect_length(j$closest, 1)
  j2 <- inv_judge_prior_art(idea, recs, list(closest = list(list(ref = "R2", relation = "DISCLOSES_ALL", quote = "an invented sentence about everything"))))
  expect_equal(j2$verdict, "CLOSE"); expect_match(j2$closest[[1]]$note, "without a quote")
  expect_equal(j2$closest[[1]]$claimed_quote, "an invented sentence about everything")
  expect_equal(inv_judge_prior_art(idea, recs, list(closest = list(list(ref = "R2", relation = "RELATED"))))$verdict, "NO_CLOSE_MATCH")
})

test_that("prior art: a failed search is never reported as 'no match'; offline means not searched", {
  calls <- script_inv()
  inv <- inv_generate_round1(with_brief(), CFG, inv_seat_plan(iprof(), "deepseek")[1], n = 2)
  ok <- inv_prior_art(inv, CFG, JUDGE, ctx = lit_ctx())
  pa <- ok$ideas[[1]]$prior_art
  expect_equal(pa$verdict, "CLOSE"); expect_equal(pa$queries, "query for IDEA-000001")
  expect_equal(pa$difference, "Uses ice rather than sorbent"); expect_setequal(pa$searched, c("crossref", "s2"))
  expect_equal(calls$n[["SEARCH QUERIES"]], 1L); expect_equal(calls$n[["PRIOR ART COMPARISON"]], 2L)
  down <- inv_prior_art(inv, CFG, JUDGE, ctx = lit_ctx(cr = "down", s2 = "down"))
  expect_equal(down$ideas[[1]]$prior_art$verdict, "SEARCH_FAILED"); expect_match(down$ideas[[1]]$prior_art$note, "novelty unknown")
  off <- inv_prior_art(inv, CFG, JUDGE, online = FALSE)
  expect_equal(off$ideas[[1]]$prior_art$verdict, "NOT_SEARCHED")
  bad <- script_inv(fail = "PRIOR ART COMPARISON")
  un <- inv_prior_art(inv, CFG, JUDGE, ctx = lit_ctx())
  expect_equal(un$ideas[[1]]$prior_art$verdict, "UNKNOWN")
  noq <- script_inv(fail = "SEARCH QUERIES")
  fb <- inv_prior_art(inv, CFG, JUDGE, ctx = lit_ctx())
  expect_match(fb$ideas[[1]]$prior_art$queries, "idea 1")       # the title is the fallback query
})

# ---- votes and shortlist -------------------------------------------------------------------------------------------
test_that("seats never vote for their own ideas; anticipated ideas are never shortlisted", {
  calls <- script_inv()
  sp <- inv_seat_plan(iprof(), "deepseek")[1:3]
  inv <- inv_generate_round1(with_brief(), CFG, sp, n = 2)
  inv$ideas[["IDEA-000003"]]$prior_art <- list(verdict = "ANTICIPATED")
  inv$ideas[["IDEA-000005"]]$prior_art <- list(verdict = "NO_CLOSE_MATCH")
  inv <- inv_vote(inv, CFG, sp)
  for (i in inv$ideas) for (v in i$votes) expect_false(v$seat %in% i$seats)
  prompt1 <- Filter(function(m) m$task == "VOTE", calls$msgs)[[1]]$messages[[2]]$content
  expect_no_match(prompt1, "IDEA-000001\\]")                     # the Engineer's own ideas are not offered to it
  inv <- inv_shortlist(inv, n = 3)
  expect_false(isTRUE(inv$ideas[["IDEA-000003"]]$shortlisted))
  expect_equal(sum(vapply(inv$ideas, function(i) isTRUE(i$shortlisted), logical(1))), 3L)
  expect_equal(unname(sort(vapply(inv$ideas, `[[`, 0L, "rank"))), 1:6)
  inv <- inv_toggle_shortlist(inv, "IDEA-000003")
  expect_true(inv$ideas[["IDEA-000003"]]$shortlisted)            # the user may overrule, deliberately
})

# ---- the whole run -------------------------------------------------------------------------------------------------
test_that("phase 1 end to end: ideas, merge, prior art, votes, shortlist -- and no keys in the record", {
  calls <- script_inv(merge_groups = list(list(ids = list("IDEA-000001", "IDEA-000004"))))
  sp <- lapply(inv_seat_plan(iprof(), c("deepseek", "mistral"))[1:3], function(s) { s$key <- paste0("SECRET-KEY-", s$provider); s })
  seen <- character(0)
  inv <- inv_run_phase1(with_brief(), CFG, sp, JUDGE, n1 = 2, n2 = 1, shortlist_n = 3, ctx = lit_ctx(),
                        progress = function(m) seen <<- c(seen, m))
  expect_length(inv$ideas, 9); expect_length(inv_active(inv), 8)
  expect_equal(sum(vapply(inv$ideas, function(i) isTRUE(i$shortlisted), logical(1))), 3L)
  expect_true(all(vapply(inv_active(inv), function(i) !is.null(i$prior_art$verdict), logical(1))))
  expect_true(any(grepl("Votes", seen))); expect_true(any(grepl("Prior art", seen)))
  expect_equal(inv$run$judge$provider, "deepseek"); expect_length(inv$run$seats, 3)
  expect_false(any(grepl("SECRET-KEY", capture.output(str(inv, max.level = 10)))))
  expect_false(any(grepl("SECRET-KEY|k-judge", rawToChar(serialize(inv, NULL, ascii = TRUE)))))
  expect_true(all(c("invention ideas", "invention cross-pollination", "invention merge", "invention queries",
                    "invention prior art", "invention votes") %in% vapply(inv$usage, `[[`, "", "call_type")))
  again <- inv_run_phase1(inv, CFG, sp[1], JUDGE, n1 = 1, n2 = 0, online = FALSE)     # a new run replaces the ideas
  expect_length(again$ideas, 1); expect_equal(names(again$ideas), "IDEA-000001")
  expect_match(inv_run_phase1(inv_new(DEV, iprof()), CFG, sp, JUDGE)$notes, "No brief")
})

test_that("outputs: table rows, Markdown report with honest limits, cost, estimate", {
  calls <- script_inv()
  sp <- inv_seat_plan(iprof(), "deepseek")[1:2]
  inv <- inv_run_phase1(with_brief(), CFG, sp, JUDGE, n1 = 2, n2 = 0, shortlist_n = 2, ctx = lit_ctx())
  d <- inv_ideas_df(inv)
  expect_equal(nrow(d), 4); expect_true(all(c("id", "rank", "shortlisted", "prior_art", "votes", "seats") %in% names(d)))
  expect_match(d$seats[1], "Engineer")
  md <- inv_report_md(inv, 0.0123)
  expect_match(md, "# Invention run: Physical product or device")
  expect_match(md, "## Shortlist \\(2\\)"); expect_match(md, "close prior art found")
  expect_match(md, "not that the idea is new"); expect_match(md, "patents")
  expect_false(grepl("cost about|AI calls", md))                          # reports carry no usage or cost
  expect_gt(inv_cost(inv, CFG$pricing), 0)
  e <- inv_estimate(CFG, inv_seat_plan(iprof(), "deepseek"), JUDGE, 3, 2, TRUE)
  expect_gt(e$calls, 20); expect_lt(e$low, e$high)
  expect_lt(inv_estimate(CFG, sp, JUDGE, 3, 2, FALSE)$calls, e$calls)
})

# ---- the Invention tab ------------------------------------------------------------------------------------------------
test_that("the Invention tab: brief, run in the background job, table, shortlist toggle, session save (testServer)", {
  e <- load_app_env()
  orig <- get("llm_json", envir = e)
  calls <- script_inv()                                          # scripts the global copy (used by the sync job)
  assign("llm_json", get("llm_json", envir = globalenv()), envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    session$setInputs(inv_type = DEV, inv_provider = "deepseek", inv_model = "", inv_providers = c("deepseek"),
                      inv_problem = "Vaccines spoil in rural clinics without power", inv_n1 = 2, inv_n2 = 1, inv_short = 3,
                      inv_online = FALSE, language = "")
    session$setInputs(inv_brief_btn = 1)
    expect_equal(rv$inv$brief$fields[["function"]], "Keep vaccines at 2-8 C")
    session$setInputs(inv_bf_function = "Keep vaccines at 2-8 C for 30 days", inv_opps = c("OPP-1"), inv_opps_extra = "")
    session$setInputs(inv_run = 1)
    expect_gt(length(rv$inv$ideas), 0)
    expect_equal(rv$inv$brief$fields[["function"]], "Keep vaccines at 2-8 C for 30 days")    # the edit reached the run
    expect_true(all(vapply(inv_active(rv$inv), function(i) i$prior_art$verdict == "NOT_SEARCHED", logical(1))))
    expect_true(any(grepl("^invention", usage_read()$call_type)))               # the ledger; a debate's meter excludes it
    d <- inv_df(); expect_gt(nrow(d), 0)
    first <- d$id[1]; was <- isTRUE(rv$inv$ideas[[first]]$shortlisted)
    session$setInputs(inv_table_rows_selected = 1, inv_toggle = 1)
    expect_equal(isTRUE(rv$inv$ideas[[first]]$shortlisted), !was)
    expect_match(paste(as.character(output$inv_detail$html)), "How it works")
    expect_true(inv_present(session_state()$inv))
    expect_null(session_state()$inv_docs)
    session$setInputs(inv_reset = 1)
    expect_null(rv$inv)
  })
})

# ---- fixes from the first real runs (2026-12-14) ----------------------------------------------------------
test_that("the search budget starts with the searches, not with the run", {
  calls <- script_inv()
  inv <- inv_generate_round1(with_brief(), CFG, inv_seat_plan(iprof(), "deepseek")[1], n = 2)
  ctx <- lit_ctx(); ctx$budget_secs <- 60
  ctx$state$started <- Sys.time() - 3600                          # generation "took an hour"
  out <- inv_prior_art(inv, CFG, JUDGE, ctx = ctx)
  expect_equal(out$ideas[[1]]$prior_art$verdict, "CLOSE")         # searched, not "time limit reached"
})

test_that("the judge's own knowledge caps novelty but can never make an idea anticipated", {
  calls <- script_inv(compare = list(closest = list(), known = list(status = "ESTABLISHED", approach = "solar direct-drive refrigerator",
                                                                     note = "WHO-prequalified")))
  sp <- inv_seat_plan(iprof(), "deepseek")[1:2]
  inv <- inv_generate_round1(with_brief(), CFG, sp, n = 2)
  inv <- inv_prior_art(inv, CFG, JUDGE, ctx = lit_ctx())
  pa <- inv$ideas[[1]]$prior_art
  expect_equal(pa$verdict, "NO_CLOSE_MATCH")                       # literature verdict unchanged ...
  expect_equal(pa$known$status, "ESTABLISHED"); expect_equal(pa$known$approach, "solar direct-drive refrigerator")
  inv <- inv_shortlist(inv, 4)
  expect_lte(inv$ideas[[1]]$score, 0.6 * 0 + 0.4 * 0.1 + 1e-9)    # ... but novelty capped at 0.1 (no votes here)
  expect_true(any(vapply(inv$ideas, function(i) isTRUE(i$shortlisted), logical(1))))   # not excluded
  md <- inv_report_md(inv)
  expect_match(md, "judge knows this as established"); expect_match(md, "not verified")
  expect_equal(inv_ideas_df(inv)$known[1], "ESTABLISHED")
  v <- build_inv_vote_messages(inv$profile, "b", sp[[1]], inv$ideas[3:4], 2)[[2]]$content
  expect_match(v, "the judge knows it as established")
})

test_that("with search off or failing, the judge's knowledge is still asked; the search status stands", {
  calls <- script_inv(compare = list(closest = list(list(ref = "R1", relation = "CLOSE")), known = list(status = "VARIANT_OF_KNOWN", approach = "ice-lined fridge")))
  inv <- inv_generate_round1(with_brief(), CFG, inv_seat_plan(iprof(), "deepseek")[1], n = 1)
  off <- inv_prior_art(inv, CFG, JUDGE, online = FALSE)
  expect_equal(off$ideas[[1]]$prior_art$verdict, "NOT_SEARCHED"); expect_equal(off$ideas[[1]]$prior_art$known$status, "VARIANT_OF_KNOWN")
  expect_length(off$ideas[[1]]$prior_art$closest, 0)              # "R1" with no records is ignored
  expect_null(calls$n[["SEARCH QUERIES"]])                         # nothing written for a search that is not run
  p <- Filter(function(m) m$task == "PRIOR ART COMPARISON", calls$msgs)[[1]]$messages[[2]]$content
  expect_match(p, "none found, or the search was not run")
  down <- inv_prior_art(inv, CFG, JUDGE, ctx = lit_ctx(cr = "down", s2 = "down"))
  expect_equal(down$ideas[[1]]$prior_art$verdict, "SEARCH_FAILED"); expect_equal(down$ideas[[1]]$prior_art$known$status, "VARIANT_OF_KNOWN")
})

test_that("ideas dropped for lacking a mechanism are reported", {
  calls <- script_inv()
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, ...) list(ok = TRUE, provider = provider_id, model = "m", usage = list(),
    parsed = list(ideas = list(list(title = "Good", mechanism = "works"), list(title = "No mechanism"), "junk"))), envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  inv <- inv_generate_round1(with_brief(), CFG, inv_seat_plan(iprof(), "deepseek")[1], n = 3)
  expect_length(inv$ideas, 1); expect_match(inv$notes, "2 of 3 ideas lacked")
})

test_that("figure and peer-review records are not prior art; HTML entities are decoded", {
  f <- function(url, query = list(), headers = list(), timeout = 10) {
    if (grepl("crossref", url)) return(list(status = 200L, body = list(message = list(items = list(
      c(cr_item("Figure 8: Subgroups over AUGC", "10.1/fig"), list(type = "component")),
      cr_item("Figure 2. Insulin curves", "10.1/fig2"),
      cr_item("Reaven &amp; Miller revisited", "10.1/rm", "<p>Glucose &lt; 5 mmol</p>"))))))
    list(status = 404L, body = NULL)
  }
  ctx <- source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = f, cache_dir = tempfile(), sleep = function(s) NULL, use_cache = FALSE)
  r <- inv_search_literature(ctx, "q")$records
  expect_equal(vapply(r, `[[`, "", "title"), "Reaven & Miller revisited")
  expect_equal(r[[1]]$abstract, "Glucose < 5 mmol")
})

# ---- cross-pollination improvements and the prior-art budget (2026-12-16) -------------------------------------
# From the four real runs of 14-15 Dec: every round-2 combination came back "search failed"
# (the budget was spent by the judge's comparison calls before the combinations, last in the
# list, were searched), and in one run 6 of 12 combinations merged back into round-1 ideas.

pool_fixture <- function() {
  mk <- function(id, seat, title, mech) list(idea_id = id, seats = seat, seat = seat, round = 1L, title = title, mechanism = mech)
  list("IDEA-000001" = mk("IDEA-000001", "ENGINEER",  "Solar sorption cooler", "zeolite water sorption cooling driven by solar heat"),
       "IDEA-000002" = mk("IDEA-000002", "ENGINEER",  "Ice-lined carrier", "an ice lining keeps the vaccine chamber cold"),
       "IDEA-000003" = mk("IDEA-000003", "ANALOGIST", "Termite mound vents", "passive ventilation shaped like termite mounds cools the air"),
       "IDEA-000004" = mk("IDEA-000004", "ANALOGIST", "Zeolite sorption pack", "zeolite water sorption pack, cooling regenerated by solar heat"),
       "IDEA-000005" = mk("IDEA-000005", "COMBINER",  "Pedal compressor", "pedal power drives a small vapour compressor"),
       "IDEA-000006" = mk("IDEA-000006", "COMBINER",  "Phase-change tiles", "phase change material tiles hold the chamber temperature"))
}

test_that("assigned pairs: two other seats' ideas, as unlike as possible, every idea used once", {
  pool <- pool_fixture()
  seats <- lapply(c("ENGINEER", "ANALOGIST", "COMBINER"), function(k) list(seat = k))
  pr <- inv_assign_pairs(pool, seats)
  expect_named(pr, c("ENGINEER", "ANALOGIST", "COMBINER"))
  for (k in names(pr)) {
    p <- pr[[k]]; expect_length(p, 2)
    expect_false(k %in% c(pool[[p[1]]]$seats, pool[[p[2]]]$seats))          # never the seat's own idea
    expect_false(identical(pool[[p[1]]]$seats, pool[[p[2]]]$seats))          # two different authors
  }
  expect_setequal(unlist(pr), names(pool))                                   # the pool is spread: each idea once
  # The first seat chooses freely among unused pairs: it gets the least alike of them.
  others <- Filter(function(p) !any(c(pool[[p[1]]]$seats, pool[[p[2]]]$seats) == "ENGINEER") &&
                     pool[[p[1]]]$seats != pool[[p[2]]]$seats, utils::combn(names(pool), 2, simplify = FALSE))
  sims <- vapply(others, function(p) .inv_idea_sim(pool[[p[1]]], pool[[p[2]]]), numeric(1))
  expect_equal(.inv_idea_sim(pool[[pr$ENGINEER[1]]], pool[[pr$ENGINEER[2]]]), min(sims))
  expect_gt(.inv_idea_sim(pool[["IDEA-000001"]], pool[["IDEA-000004"]]), 0.3)  # the near-twins really are alike
  # Two seats only: own idea + the other seat's. Fewer than two ideas: nothing.
  two <- inv_assign_pairs(pool[1:4], seats[1:2])
  for (k in names(two)) expect_equal(sum(vapply(two[[k]], function(id) k %in% pool[[id]]$seats, logical(1))), 1L)
  expect_length(inv_assign_pairs(pool[1], seats), 0)
})

test_that("round 2: the assigned pair is in the prompt, honoured ideas are marked, ignored pairs are noted", {
  calls <- script_inv(follow_pairs = TRUE)
  sp <- inv_seat_plan(iprof(), "deepseek")[1:3]
  inv <- inv_generate_round1(with_brief(), CFG, sp, n = 2)
  inv <- inv_generate_round2(inv, CFG, sp, n = 2)
  cp <- Filter(function(m) m$task == "CROSS-POLLINATE", calls$msgs)
  expect_length(cp, 3)
  expect_match(cp[[1]]$messages[[1]]$content, "ASSIGNED PAIR: your FIRST idea must combine")
  pairs <- inv$round2$pairs
  expect_match(cp[[1]]$messages[[2]]$content, sprintf("YOUR ASSIGNED PAIR: [%s] and [%s]", pairs$ENGINEER[1], pairs$ENGINEER[2]), fixed = TRUE)
  r2 <- Filter(function(i) i$round == 2L, inv$ideas)
  expect_true(all(vapply(r2, function(i) isTRUE(i$assigned_pair), logical(1))))
  expect_false(any(grepl("assigned pair", inv$notes)))
  # A seat that ignores its pair: noted, and its ideas are not marked.
  calls2 <- script_inv()                                                     # parents IDEA-000001 only
  inv2 <- inv_generate_round2(inv_generate_round1(with_brief(), CFG, sp, n = 2), CFG, sp, n = 2)
  expect_true(any(grepl("did not combine its assigned pair", inv2$notes)))
  # With one combined idea per seat, that idea is the pair.
  one <- build_inv_crosspoll_messages(iprof(), "b", sp[[1]], pool_fixture(), n = 1, pair = c("IDEA-000003", "IDEA-000005"))
  expect_match(one[[1]]$content, "your idea must combine \\[IDEA-000003\\]"); expect_no_match(one[[1]]$content, "own choice")
  expect_no_match(build_inv_crosspoll_messages(iprof(), "b", sp[[1]], pool_fixture(), n = 2)[[1]]$content, "ASSIGNED PAIR")
})

test_that("round 2 is pointed at needs no round-1 idea addresses", {
  calls <- script_inv()
  sp <- inv_seat_plan(iprof(), "deepseek")[1:2]
  inv <- with_brief()
  inv$brief$opportunities <- list(
    list(id = "OPP-1", kind = "NEED", text = "cold for 3 days", include = TRUE, source = "problem", quote = ""),
    list(id = "OPP-2", kind = "TRADEOFF", text = "insulation vs access", improve = "", worsens = "", include = TRUE, source = "problem", quote = ""),
    list(id = "OPP-3", kind = "LIMIT", text = "under USD 400", include = FALSE, source = "problem", quote = ""))   # unticked
  inv <- inv_generate_round1(inv, CFG, sp, n = 2)                            # scripted ideas address OPP-1 only
  expect_equal(vapply(.inv_uncovered(inv, inv$ideas), `[[`, "", "id"), "OPP-2")
  inv <- inv_generate_round2(inv, CFG, sp, n = 2)
  u <- Filter(function(m) m$task == "CROSS-POLLINATE", calls$msgs)[[1]]$messages
  expect_match(u[[2]]$content, "NOT ADDRESSED BY ANY IDEA YET:\n[OPP-2] tradeoff: insulation vs access", fixed = TRUE)
  expect_match(u[[1]]$content, "Aim your free-choice ideas at them")
  expect_equal(inv$round2$gaps, "OPP-2")
  # Everything covered: no gap section.
  inv$brief$opportunities <- inv$brief$opportunities[1]
  expect_length(.inv_uncovered(inv, inv$ideas), 0)
})

test_that("round 2 runs each seat on another seat's provider, key and all", {
  calls <- script_inv()
  sp <- lapply(inv_seat_plan(iprof(), c("deepseek", "mistral"))[1:3], function(s) { s$key <- paste0("key-", s$provider); s })
  expect_equal(vapply(sp, `[[`, "", "provider"), c("deepseek", "mistral", "deepseek"))
  sw <- inv_swap_providers(sp)
  expect_equal(vapply(sw, `[[`, "", "provider"), c("mistral", "deepseek", "mistral"))
  expect_equal(vapply(sw, `[[`, "", "key"), c("key-mistral", "key-deepseek", "key-mistral"))   # the key travels with its provider
  expect_equal(vapply(sw, `[[`, "", "label"), vapply(sp, `[[`, "", "label"))               # the persona stays
  one <- inv_seat_plan(iprof(), "deepseek")[1:3]
  expect_identical(inv_swap_providers(one), one)                                           # one provider: unchanged
  inv <- inv_generate_round2(inv_generate_round1(with_brief(), CFG, sp, n = 2), CFG, sp, n = 1)
  cp <- Filter(function(m) m$task == "CROSS-POLLINATE", calls$msgs)
  expect_equal(vapply(cp, `[[`, "", "provider"), c("mistral", "deepseek", "mistral"))
  expect_equal(vapply(cp, `[[`, "", "key"), c("key-mistral", "key-deepseek", "key-mistral"))
  expect_equal(unname(inv$round2$providers), c("mistral", "deepseek", "mistral"))
  noswap <- inv_generate_round2(inv_generate_round1(with_brief(), CFG, sp, n = 2), CFG, sp, n = 1, swap_providers = FALSE)
  expect_equal(unname(noswap$round2$providers), c("deepseek", "mistral", "deepseek"))
})

test_that("prior art: every search runs before any comparison, alternating rounds, so slow comparisons cannot starve the combinations", {
  calls <- script_inv()
  sp <- inv_seat_plan(iprof(), "deepseek")[1:2]
  inv <- inv_generate_round2(inv_generate_round1(with_brief(), CFG, sp, n = 2), CFG, sp, n = 1)   # 4 round-1 + 2 round-2
  expect_equal(.inv_interleave_rounds(inv$ideas), sprintf("IDEA-%06d", c(1, 5, 2, 6, 3, 4)))
  # The comparisons are slow (0.2 s each, 1.2 s in all); the search budget is 0.5 s.
  fake <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, ...) {
    if (startsWith(messages[[1]]$content, "PRIOR ART COMPARISON")) Sys.sleep(0.2)
    fake(cfg, provider_id, messages, ...) }, envir = globalenv())
  withr::defer(assign("llm_json", fake, envir = globalenv()))
  base <- lit_fetch(); seen <- integer(0); order_q <- character(0)
  f <- function(url, query = list(), headers = list(), timeout = 10) {
    seen <<- c(seen, calls$n[["PRIOR ART COMPARISON"]] %||% 0L)
    if (grepl("crossref", url)) order_q <<- c(order_q, query$query %||% "")
    base(url, query, headers, timeout)
  }
  ctx <- source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = f, cache_dir = tempfile(),
                        sleep = function(s) NULL, use_cache = FALSE, budget_secs = 0.5)
  out <- inv_prior_art(inv, CFG, JUDGE, ctx = ctx)
  expect_true(all(seen == 0L))                                                # no comparison before the last search
  expect_equal(sub("query for ", "", unique(order_q)), sprintf("IDEA-%06d", c(1, 5, 2, 6, 3, 4)))
  v <- vapply(inv_active(out), function(i) i$prior_art$verdict, "")
  expect_true(all(v == "CLOSE"))                                              # combinations included -- none "search failed"
})

test_that("the run record and report show round-2 providers and assigned pairs", {
  calls <- script_inv(follow_pairs = TRUE)
  sp <- inv_seat_plan(iprof(), c("deepseek", "mistral"))[1:2]
  inv <- inv_run_phase1(with_brief(), CFG, sp, JUDGE, n1 = 2, n2 = 1, shortlist_n = 6, online = FALSE)
  expect_equal(vapply(inv$run$seats, `[[`, "", "provider_r2"), c("mistral", "deepseek"))
  md <- inv_report_md(inv)
  expect_match(md, "Engineer (deepseek; round 2 on mistral)", fixed = TRUE)
  expect_match(md, "(its assigned pair)", fixed = TRUE)
  again <- inv_run_phase1(inv, CFG, sp, JUDGE, n1 = 1, n2 = 0, online = FALSE)  # no round 2: no stale round-2 record
  expect_null(again$round2)
  e1 <- inv_estimate(CFG, sp, JUDGE, 3, 2, TRUE); expect_gt(e1$high, 0)
})

# ---- manual combinations after a run (2026-12-16) ---------------------------------------------------------
# A finished, offline run: Engineer (deepseek) IDEA-1..2, Analogist (mistral) 3..4, Combiner (deepseek) 5..6, then 7..9 combined.
manual_fixture <- function() {
  sp <- inv_seat_plan(iprof(), c("deepseek", "mistral"))[1:3]
  list(sp = sp, inv = inv_run_phase1(with_brief(), CFG, sp, JUDGE, n1 = 2, n2 = 1, shortlist_n = 3, online = FALSE))
}

test_that("the automatic combiner is a seat that wrote none of the ideas, on another model if possible", {
  sp <- inv_seat_plan(iprof(), c("deepseek", "mistral"))[1:3]
  ideas <- list(list(seats = "ENGINEER", provider = "deepseek"), list(seats = "ANALOGIST", provider = "mistral"))
  expect_equal(inv_pick_combiner(sp, ideas)$seat, "COMBINER")                       # wrote none of them
  ideas2 <- list(list(seats = "ENGINEER", provider = "deepseek"), list(seats = "COMBINER", provider = "deepseek"))
  expect_equal(inv_pick_combiner(sp, ideas2)$seat, "ANALOGIST")                     # and on mistral, not deepseek
  expect_null(inv_pick_combiner(list(), ideas))
})

test_that("a manual combination: one call, the user's ideas and direction, credited, checked, never ranked", {
  calls <- script_inv(); f <- manual_fixture(); inv <- f$inv
  ranks <- vapply(inv_active(inv), function(i) as.integer(i$rank %||% NA), integer(1))
  n_calls <- length(calls$msgs)
  ids <- c("IDEA-000002", "IDEA-000004")
  out <- inv_combine(inv, CFG, f$sp[[3]], ids, direction = "use the valve of one with the box of the other")
  cm <- calls$msgs[(n_calls + 1):length(calls$msgs)]
  expect_equal(vapply(cm, `[[`, "", "task"), "COMBINE IDEAS")
  u <- cm[[1]]$messages[[2]]$content
  expect_match(u, "[IDEA-000002] + [IDEA-000004]", fixed = TRUE)
  expect_match(u, "DIRECTION FROM THE PERSON: use the valve", fixed = TRUE)
  expect_false(grepl("[IDEA-000001]", u, fixed = TRUE))                             # only the chosen ideas
  new <- setdiff(names(out$ideas), names(inv$ideas)); expect_length(new, 1)
  i <- out$ideas[[new]]
  expect_true(i$manual); expect_equal(i$round, 3L); expect_equal(i$parents, ids); expect_equal(i$method, "CROSS_POLLINATION")
  expect_equal(i$seats, "COMBINER"); expect_null(i$rank); expect_null(i$score)
  expect_setequal(inv_contributors(out, i), c("COMBINER", "ENGINEER", "ANALOGIST"))  # parents' authors credited
  expect_equal(tail(vapply(out$usage, `[[`, "", "call_type"), 1), "invention manual combination")
  # checked: no duplicate -> prior art for this idea only; the run's ideas and ranks untouched
  n2 <- length(calls$msgs)
  chk <- inv_check_new_idea(out, CFG, JUDGE, new, online = FALSE)
  expect_equal(vapply(calls$msgs[(n2 + 1):length(calls$msgs)], `[[`, "", "task"), c("SAME IDEA CHECK", "PRIOR ART COMPARISON"))
  expect_equal(chk$ideas[[new]]$prior_art$verdict, "NOT_SEARCHED")
  expect_null(chk$ideas[[new]]$merged_into)
  expect_equal(vapply(chk$ideas[names(ranks)], function(i) as.integer(i$rank %||% NA), integer(1)), ranks)
  expect_identical(chk$ideas[names(inv$ideas)], out$ideas[names(inv$ideas)])
  expect_equal(nrow(inv_ideas_df(chk)), length(chk$ideas)); expect_true(inv_ideas_df(chk)$manual[nrow(inv_ideas_df(chk))])
  # the user may shortlist it; the report says it was not voted on
  chk <- inv_toggle_shortlist(chk, new)
  md <- inv_report_md(chk)
  expect_match(md, "manual combination, chosen by the user", fixed = TRUE)
  expect_match(md, "none -- added after the vote, so unranked", fixed = TRUE)
  expect_match(md, "direction given: \"use the valve", fixed = TRUE)
  expect_match(md, "manual, unranked (from IDEA-000002 IDEA-000004)", fixed = TRUE)
  expect_match(md, "Manual combinations after the run: 1", fixed = TRUE)
  # a new run replaces it
  again <- inv_run_phase1(chk, CFG, f$sp[1], JUDGE, n1 = 1, n2 = 0, online = FALSE)
  expect_length(inv_manual(again), 0)
})

test_that("a manual combination that repeats an idea is merged into it -- never the other way -- and not searched", {
  calls <- script_inv(same_as = "IDEA-000004"); f <- manual_fixture()
  out <- inv_combine(f$inv, CFG, f$sp[[3]], c("IDEA-000002", "IDEA-000004"))
  new <- setdiff(names(out$ideas), names(f$inv$ideas))
  n <- length(calls$msgs)
  chk <- inv_check_new_idea(out, CFG, JUDGE, new, online = FALSE)
  expect_equal(chk$ideas[[new]]$merged_into, "IDEA-000004")
  expect_match(chk$ideas[[new]]$note, "same invention as IDEA-000004: same principle")
  expect_true(new %in% chk$ideas[["IDEA-000004"]]$merged_from)
  expect_null(chk$ideas[["IDEA-000004"]]$merged_into)
  expect_equal(chk$ideas[["IDEA-000004"]]$rank, f$inv$ideas[["IDEA-000004"]]$rank)
  expect_false("PRIOR ART COMPARISON" %in% vapply(calls$msgs[(n + 1):length(calls$msgs)], `[[`, "", "task"))
  # an id the judge made up is ignored: kept as new, and checked
  calls2 <- script_inv(same_as = "IDEA-999999")
  chk2 <- inv_check_new_idea(out, CFG, JUDGE, new, online = FALSE)
  expect_null(chk2$ideas[[new]]$merged_into); expect_equal(chk2$ideas[[new]]$prior_art$verdict, "NOT_SEARCHED")
  # a failed check keeps it, with a note
  calls3 <- script_inv(fail = "SAME IDEA CHECK")
  chk3 <- inv_check_new_idea(out, CFG, JUDGE, new, online = FALSE)
  expect_null(chk3$ideas[[new]]$merged_into); expect_match(tail(chk3$notes, 1), "duplicate check of .* failed")
})

test_that("prior art for one idea searches only that idea and keeps the run's search statistics", {
  calls <- script_inv(); f <- manual_fixture()
  inv <- f$inv; inv$search_stats <- list(requests = 99)
  out <- inv_combine(inv, CFG, f$sp[[3]], c("IDEA-000001", "IDEA-000003")); new <- setdiff(names(out$ideas), names(inv$ideas))
  n <- length(calls$msgs)
  chk <- inv_prior_art(out, CFG, JUDGE, lit_ctx(), online = TRUE, ids = new)
  t <- vapply(calls$msgs[(n + 1):length(calls$msgs)], `[[`, "", "task")
  expect_equal(t, c("SEARCH QUERIES", "PRIOR ART COMPARISON"))
  expect_false(grepl("IDEA-000001", calls$msgs[[n + 1]]$messages[[2]]$content))
  expect_equal(chk$ideas[[new]]$prior_art$verdict, "CLOSE")
  expect_equal(chk$search_stats$requests, 99)
})

test_that("bad manual combinations are refused with a note, and a failed call adds nothing", {
  calls <- script_inv(); f <- manual_fixture(); inv <- f$inv
  merged <- inv; merged$ideas[["IDEA-000003"]]$merged_into <- "IDEA-000001"
  expect_match(tail(inv_combine(merged, CFG, f$sp[[1]], c("IDEA-000003", "IDEA-000002"))$notes, 1), "not an active idea")
  expect_match(tail(inv_combine(inv, CFG, f$sp[[1]], "IDEA-000002")$notes, 1), "needs 2 to 4 ideas")
  expect_match(tail(inv_combine(inv, CFG, f$sp[[1]], sprintf("IDEA-%06d", 1:5))$notes, 1), "needs 2 to 4 ideas")
  expect_match(tail(inv_combine(inv, CFG, NULL, c("IDEA-000001", "IDEA-000003"))$notes, 1), "no seat")
  bad <- script_inv(fail = "COMBINE IDEAS")
  out <- inv_combine(inv, CFG, f$sp[[1]], c("IDEA-000001", "IDEA-000003"))
  expect_equal(names(out$ideas), names(inv$ideas)); expect_match(tail(out$notes, 1), "failed")
  r <- inv_job_combine(inv, CFG, f$sp[[1]], c("IDEA-000001", "IDEA-000003"), JUDGE, online = FALSE)   # the job stops there too
  expect_equal(names(r$ideas), names(inv$ideas))
})

test_that("the Invention tab: combine selected ideas, unranked; a new run asks before replacing them (testServer)", {
  e <- load_app_env()
  orig <- get("llm_json", envir = e)
  calls <- script_inv()
  assign("llm_json", get("llm_json", envir = globalenv()), envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    session$setInputs(inv_type = DEV, inv_provider = "deepseek", inv_model = "", inv_providers = c("deepseek"),
                      inv_problem = "Vaccines spoil in rural clinics without power", inv_n1 = 2, inv_n2 = 0, inv_short = 3,
                      inv_online = FALSE, language = "", inv_comb_seat = "", inv_comb_note = "")
    session$setInputs(inv_brief_btn = 1)
    session$setInputs(inv_bf_function = "Keep vaccines at 2-8 C", inv_opps = c("OPP-1"), inv_opps_extra = "")
    session$setInputs(inv_run = 1)
    n0 <- length(rv$inv$ideas); expect_gt(n0, 2)
    session$setInputs(inv_table_rows_selected = 1, inv_combine = 1)              # one idea: refused
    expect_length(rv$inv$ideas, n0)
    d <- inv_df(); pick <- d$id[1:2]
    session$setInputs(inv_table_rows_selected = 1:2, inv_comb_note = "join them", inv_combine = 2)
    expect_length(rv$inv$ideas, n0 + 1)
    new <- tail(names(rv$inv$ideas), 1); i <- rv$inv$ideas[[new]]
    expect_true(i$manual); expect_equal(i$parents, pick); expect_equal(i$direction, "join them")
    expect_equal(i$prior_art$verdict, "NOT_SEARCHED")
    expect_true("invention manual combination" %in% usage_read()$call_type)
    d <- inv_df(); expect_equal(tail(d$id, 1), new)
    session$setInputs(inv_table_rows_selected = c(1, nrow(d)))                    # detail: the last clicked
    expect_match(paste(as.character(output$inv_detail$html)), "unranked")
    expect_match(paste(as.character(output$inv_summary$html)), "1 manual combination (unranked)", fixed = TRUE)
    session$setInputs(inv_toggle = 1)                                             # both selected flip
    expect_true(isTRUE(rv$inv$ideas[[new]]$shortlisted))
    session$setInputs(inv_run = 2)                                                # asks first: nothing replaced yet
    expect_true(new %in% names(rv$inv$ideas))
    session$setInputs(inv_run_confirm = 1)                                        # confirmed: a fresh run
    expect_length(inv_manual(rv$inv), 0)
  })
})

# ---- shuffling the seats' providers (2026-12-16) -----------------------------------------------------------
test_that("a shuffle deals the same providers to different seats; personas, methods and counts stay", {
  p <- iprof(); n <- length(p$seats); provs <- c("grok", "mistral", "deepseek")
  base <- inv_seat_plan(p, provs)
  set.seed(7)
  for (k in 1:20) {
    perm <- inv_shuffle_perm(n, provs)
    sh <- inv_seat_plan(p, provs, perm = perm)
    expect_false(identical(vapply(sh, `[[`, "", "provider"), vapply(base, `[[`, "", "provider")))
    expect_equal(table(vapply(sh, `[[`, "", "provider")), table(vapply(base, `[[`, "", "provider")))
    expect_equal(lapply(sh, function(s) s[c("seat", "label", "persona", "methods")]),
                 lapply(base, function(s) s[c("seat", "label", "persona", "methods")]))
    again <- inv_shuffle_perm(n, provs, current = perm)                              # a second shuffle changes it again
    expect_false(identical(vapply(inv_seat_plan(p, provs, perm = again), `[[`, "", "provider"), vapply(sh, `[[`, "", "provider")))
  }
  expect_null(inv_shuffle_perm(n, "deepseek"))                                         # nothing to shuffle
  expect_null(inv_shuffle_perm(1, provs))
  # a shuffle that no longer fits (another kind, another seat count) is ignored
  expect_equal(inv_seat_plan(p, provs, perm = c(2L, 1L)), base)
  expect_equal(inv_seat_plan(p, provs, perm = rep(1L, n)), base)
  # with two seats on two providers the only other deal is the swap
  expect_equal(inv_shuffle_perm(2, c("a", "b")), c(2L, 1L))
  # round 2 still moves every seat to another model
  sh <- inv_seat_plan(p, provs, perm = inv_shuffle_perm(n, provs))
  r2 <- inv_swap_providers(sh)
  expect_true(all(vapply(seq_along(sh), function(k) sh[[k]]$provider != r2[[k]]$provider, logical(1))))
})

test_that("the Invention tab: Shuffle providers changes the next run's seats; reset and a new kind undo it (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    keyed <- inv_keyed()
    skip_if(length(keyed) < 2, "needs two keyed providers in this environment")
    two <- head(keyed, 2)
    session$setInputs(inv_type = DEV, inv_providers = two, inv_n2 = 2)
    base <- vapply(inv_seats_now(), `[[`, "", "provider")
    session$setInputs(inv_providers = two[1], inv_shuffle = 1)                      # one provider: nothing to shuffle
    expect_null(rv$inv_perm)
    session$setInputs(inv_providers = two, inv_shuffle = 2)
    sh <- vapply(inv_seats_now(), `[[`, "", "provider")
    expect_false(identical(sh, base)); expect_equal(sort(sh), sort(base))
    expect_match(paste(as.character(output$inv_seats_view$html)), "Providers shuffled")
    session$setInputs(inv_shuffle_reset = 1)
    expect_equal(vapply(inv_seats_now(), `[[`, "", "provider"), base)
    session$setInputs(inv_shuffle = 3); expect_false(is.null(rv$inv_perm))
    other <- setdiff(inv_type_names(cfg), DEV)[1]
    session$setInputs(inv_type = other); expect_null(rv$inv_perm)
  })
})

# ---- framing the problem from the documents (2026-12-16) ---------------------------------------------------
DOCS <- list(list(name = "notes.txt", text = "Field notes. Clinics lose power for days at a time, so vaccines spoil."))

test_that("with no problem typed, the brief frames one from the documents, with quotes checked and other problems kept", {
  calls <- script_inv()
  inv <- inv_draft_brief(inv_new(DEV, iprof()), CFG, JUDGE, "", docs = DOCS)
  sys <- calls$msgs[[1]]$messages[[1]]$content
  expect_match(sys, "NO PROBLEM STATEMENT WAS GIVEN. First FRAME the problem", fixed = TRUE)
  expect_match(sys, '"problem": { "statement"', fixed = TRUE)
  b <- inv$brief
  expect_equal(b$problem, "Rural clinics lose vaccines when the power fails for days; kerosene fridges are unreliable.")
  expect_equal(b$framed$statement, b$problem)
  expect_equal(vapply(b$framed$quotes, function(q) q$found, logical(1)), c(TRUE, FALSE))       # checked against the documents
  expect_equal(b$framed$other_problems, "Staff are not trained to read fridge thermometers")   # blanks dropped
  expect_equal(b$fields[["function"]], "Keep vaccines at 2-8 C")                              # the brief is still drafted
  expect_match(inv_brief_text(inv), "PROBLEM: Rural clinics lose vaccines", fixed = TRUE)     # and the seats see the framed problem
  md <- inv_report_md(inv)
  expect_match(md, "*(framed from the documents)*", fixed = TRUE)
  expect_match(md, "\"a quote the documents never contain\" (quote NOT found in the documents)", fixed = TRUE)
  # the user edits the framed problem: the report says so
  inv$brief$problem <- "Rural clinics lose vaccines in long power cuts."
  expect_match(inv_report_md(inv), "framed from the documents, then edited by the user", fixed = TRUE)
})

test_that("a typed problem is never reframed; without documents nothing is framed; a reply without one is noted", {
  calls <- script_inv()
  typed <- inv_draft_brief(inv_new(DEV, iprof()), CFG, JUDGE, "Vaccines spoil in rural clinics", docs = DOCS)
  expect_false(grepl("NO PROBLEM STATEMENT", calls$msgs[[1]]$messages[[1]]$content))
  expect_null(typed$brief$framed); expect_equal(typed$brief$problem, "Vaccines spoil in rural clinics")
  expect_false(grepl("framed from the documents", inv_report_md(typed)))
  calls2 <- script_inv(framed = list(statement = ""))
  none <- inv_draft_brief(inv_new(DEV, iprof()), CFG, JUDGE, "", docs = DOCS)
  expect_null(none$brief$framed); expect_match(tail(none$notes, 1), "No problem statement could be framed")
  calls3 <- script_inv(framed = "Vaccines spoil when clinics lose power.")             # a bare string is accepted too
  s <- inv_draft_brief(inv_new(DEV, iprof()), CFG, JUDGE, "", docs = DOCS)
  expect_equal(s$brief$problem, "Vaccines spoil when clinics lose power."); expect_length(s$brief$framed$quotes, 0)
})

test_that("the Invention tab: Draft the brief with only documents fills the problem box; another problem can be chosen (testServer)", {
  e <- load_app_env()
  orig <- get("llm_json", envir = e)
  calls <- script_inv()
  assign("llm_json", get("llm_json", envir = globalenv()), envir = e)
  withr::defer(assign("llm_json", orig, envir = e))
  shiny::testServer(e$server, {
    session$setInputs(inv_type = DEV, inv_provider = "deepseek", inv_model = "", inv_providers = c("deepseek"),
                      inv_problem = "", language = "")
    rv$inv_docs <- DOCS
    session$setInputs(inv_brief_btn = 1)
    expect_false(is.null(rv$inv$brief$framed))
    expect_equal(rv$inv$brief$problem, "Rural clinics lose vaccines when the power fails for days; kerosene fridges are unreliable.")
    ui <- paste(as.character(output$inv_brief_ui$html))
    expect_match(ui, "Problem framed from your documents"); expect_match(ui, "NOT found in the documents")
    expect_match(ui, "use this instead")
    # the box is filled on the client (updateTextAreaInput); mirror it, then redraft: still the framed problem
    session$setInputs(inv_problem = rv$inv$brief$problem, inv_brief_btn = 2)
    expect_false(is.null(rv$inv$brief$framed))
    session$setInputs(inv_use_alt = 1)                                                  # picks another problem (fills the box)
    session$setInputs(inv_problem = "Staff are not trained to read fridge thermometers", inv_brief_btn = 3)
    expect_null(rv$inv$brief$framed)                                                    # a different, chosen problem
    expect_equal(rv$inv$brief$problem, "Staff are not trained to read fridge thermometers")
  })
})

# ---- job progress beside the button that started it (2026-12-16) ----------------------------------------------
test_that("a running invention job shows its status and a progress bar beside its own button (testServer)", {
  e <- load_app_env()
  # load_app_env() caches ONE app environment for the whole session, so a stub
  # left here would make every later job-based testServer test -- in this file
  # and in others -- see its job stuck "running" and never finish.
  orig_status <- get("bg_status", envir = e)
  withr::defer(assign("bg_status", orig_status, envir = e))
  assign("bg_status", function(job) list(state = "running", progress = job$msg, elapsed = 4), envir = e)   # no real process
  shiny::testServer(e$server, {
    html <- function(o) paste(as.character(o$html), collapse = "")
    show <- function(label, msg) {                       # a job "running" in the background, as the poller would see it
      l <- jobs$list; l$inv <- list(label = label, msg = msg); jobs$list <- l
      p <- jobs$progress; p$inv <- list(progress = msg, elapsed = 4); jobs$progress <- p
      session$flushReact()
    }
    show("Brief drafting", "Drafting the brief...")
    expect_match(html(output$inv_brief_status), "Brief drafting")
    expect_match(html(output$inv_brief_status), "progress-bar-striped progress-bar-animated")   # one step: a moving bar
    expect_false(grepl("job-status", html(output$inv_job_status) %||% ""))
    expect_false(grepl("job-status", html(output$inv_comb_status) %||% ""))
    show("Invention run", "Prior art: searching for idea 7 of 20 (IDEA-000007)...")
    expect_match(html(output$inv_job_status), "width:35%", fixed = TRUE)                   # 7 of 20 -> 35%
    expect_false(grepl("job-status", html(output$inv_brief_status) %||% ""))
    show("Manual combination", "Combining IDEA-000001 + IDEA-000004 (Engineer on grok)...")
    expect_match(html(output$inv_comb_status), "Manual combination")
    show("Profile drafting", "Drafting a profile for this kind of invention...")
    expect_match(html(output$inv_brief_status), "Profile drafting")
    l <- jobs$list; l$inv <- NULL; jobs$list <- l; session$flushReact()
    expect_false(grepl("job-status", paste(html(output$inv_brief_status), html(output$inv_job_status), html(output$inv_comb_status))))
  })
})

# ---- TRIZ: the 40 inventive principles and the Ideal Final Result (2026-12-16) -------------------------------
test_that("the TRIZ methods exist, the Engineer and the Constraint-breaker carry them, and every shipped kind can use them", {
  expect_length(INV_TRIZ_PRINCIPLES, 40)
  expect_equal(inv_triz_label(13), "13 The other way round"); expect_equal(inv_triz_label(1), "1 Segmentation")
  expect_true(all(c("TRIZ_PRINCIPLES", "IFR") %in% names(INV_METHODS)))
  expect_equal(INV_SEATS$ENGINEER$methods, c("TRADEOFF", "TRIZ_PRINCIPLES"))
  expect_equal(INV_SEATS$BREAKER$methods, c("RELAXATION", "IFR"))
  for (k in c(DEV, "Process or method")) {
    sp <- inv_seat_plan(iprof(k), "deepseek"); m <- unlist(lapply(sp, `[[`, "methods"))
    expect_true(all(c("TRIZ_PRINCIPLES", "IFR") %in% m), info = k)
  }
  # the service and policy kinds seat no Engineer: the Ideal Final Result, but not the 40 principles
  m <- unlist(lapply(inv_seat_plan(iprof("Social or policy intervention"), "deepseek"), `[[`, "methods"))
  expect_true("IFR" %in% m); expect_false("TRIZ_PRINCIPLES" %in% m)
  # a kind that switches TRIZ off: the Engineer is topped up with that kind's favoured methods instead
  p <- iprof(); p$method_weights$TRIZ_PRINCIPLES <- 0
  eng <- Filter(function(s) s$seat == "ENGINEER", inv_seat_plan(p, "deepseek"))[[1]]
  expect_false("TRIZ_PRINCIPLES" %in% eng$methods); expect_length(eng$methods, 2)
})

test_that("round 1: the TRIZ seat sees the 40 principles and cites them; the IFR seat states its ideal; others see neither", {
  sp <- inv_seat_plan(iprof(), "deepseek"); by <- function(code) Filter(function(s) s$seat == code, sp)[[1]]
  eng <- build_inv_generate_messages(iprof(), "BRIEF", by("ENGINEER"))[[1]]$content
  expect_match(eng, "THE 40 TRIZ INVENTIVE PRINCIPLES:", fixed = TRUE)
  expect_match(eng, "13. The other way round", fixed = TRUE); expect_match(eng, "40. Composite materials", fixed = TRUE)
  expect_match(eng, '"principles": [principle numbers', fixed = TRUE); expect_false(grepl("ideal_final_result", eng))
  brk <- build_inv_generate_messages(iprof(), "BRIEF", by("BREAKER"))[[1]]$content
  expect_match(brk, "Ideal Final Result", fixed = TRUE); expect_match(brk, '"ideal_final_result": string', fixed = TRUE)
  expect_false(grepl("THE 40 TRIZ", brk))
  ana <- build_inv_generate_messages(iprof(), "BRIEF", by("ANALOGIST"))[[1]]$content
  expect_false(grepl("THE 40 TRIZ|ideal_final_result|\"principles\"", ana))
})

test_that("cited principles are kept only if valid; the ideal is recorded; both reach the detail, report and CSV", {
  s <- list(seat = "ENGINEER", label = "Engineer", provider = "deepseek")
  x <- list(title = "Self-cooling box", mechanism = "Evaporative walls", method = "TRIZ_PRINCIPLES",
            principles = list(13, "35", "Principle 36 (phase transitions)", 0, 41, "x", 13),
            ideal_final_result = "The vaccine keeps itself cold")
  i <- .inv_idea(x, s, list(), 1L, c("TRADEOFF", "TRIZ_PRINCIPLES"), character(0))
  expect_equal(i$principles, c(13L, 35L, 36L)); expect_equal(i$ideal, "The vaccine keeps itself cold")
  expect_equal(i$method, "TRIZ_PRINCIPLES")
  plain <- .inv_idea(list(title = "t", mechanism = "m"), s, list(), 1L, "TRADEOFF", character(0))
  expect_length(plain$principles, 0); expect_equal(plain$ideal, "")
  inv <- with_brief(); inv <- .inv_add_idea(inv, i); id <- names(inv$ideas)[1]
  inv$ideas[[id]]$shortlisted <- TRUE; inv$ideas[[id]]$rank <- 1L
  md <- inv_report_md(inv)
  expect_match(md, "**TRIZ principles:** 13 The other way round; 35 Parameter changes; 36 Phase transitions", fixed = TRUE)
  expect_match(md, "**Ideal final result:** The vaccine keeps itself cold", fixed = TRUE)
  d <- inv_ideas_df(inv)
  expect_equal(d$triz_principles, "13 The other way round; 35 Parameter changes; 36 Phase transitions")
  expect_equal(d$ideal_final_result, "The vaccine keeps itself cold")
})

# ---- SIT, biomimicry, SCAMPER and strong inference (2026-12-16) ----------------------------------------------
test_that("the new methods sit on the right seats, and each kind gets the ones that suit it", {
  expect_true(all(c("SIT", "BIOMIMICRY", "SCAMPER", "STRONG_INFERENCE") %in% names(INV_METHODS)))
  expect_equal(INV_SEATS$ANALOGIST$methods, c("ANALOGY", "COMBINATION", "BIOMIMICRY"))
  expect_equal(INV_SEATS$USER$methods, c("SCAMPER", "TRADEOFF"))
  expect_equal(INV_SEATS$ECONOMIST$methods, c("SUBTRACTION", "RELAXATION", "SIT"))
  meth <- function(k) { sp <- inv_seat_plan(iprof(k), "deepseek"); stats::setNames(lapply(sp, `[[`, "methods"), vapply(sp, `[[`, "", "seat")) }
  dev <- meth(DEV)
  expect_true(all(c("SIT", "BIOMIMICRY", "SCAMPER") %in% unlist(dev))); expect_false("STRONG_INFERENCE" %in% unlist(dev))
  # research hypotheses: the kind gives two of its seats strong inference
  h <- meth("Research hypothesis or experiment")
  expect_equal(h$ENGINEER, c("STRONG_INFERENCE", "TRADEOFF")); expect_equal(h$BREAKER, c("RELAXATION", "STRONG_INFERENCE"))
  expect_equal(inv_seat_labels(iprof("Research hypothesis or experiment"), "ENGINEER"), "Experimentalist")
  # services and policy: no biomimicry, so their Analogist keeps analogy and combination
  pol <- meth("Social or policy intervention")
  expect_false("BIOMIMICRY" %in% unlist(pol)); expect_equal(pol$ANALOGIST, c("ANALOGY", "COMBINATION")); expect_true("SCAMPER" %in% unlist(pol))
  # combination and constraint relaxation keep two seats each, as before the new methods
  n <- table(unlist(dev)); expect_equal(unname(n[["COMBINATION"]]), 2L); expect_equal(unname(n[["RELAXATION"]]), 2L)
  # a seat with three methods and only two ideas is told to choose
  eco <- Filter(function(s) s$seat == "ECONOMIST", inv_seat_plan(iprof(), "deepseek"))[[1]]
  expect_match(build_inv_generate_messages(iprof(), "B", eco, n = 2)[[1]]$content, "fewer ideas than methods: use the most promising ones", fixed = TRUE)
  expect_match(build_inv_generate_messages(iprof(), "B", eco, n = 3)[[1]]$content, "at least one idea per method", fixed = TRUE)
})

test_that("a kind's own seat methods are validated: unknown ones dropped, at most three, else the seat's defaults", {
  v <- inv_validate_profile(list(name = "K", seats = list(
    list(seat = "ENGINEER", methods = list("strong_inference", "NOPE", "SCAMPER", "SIT", "IFR")),   # a fourth is dropped
    list(seat = "USER", methods = list("NOPE")), list(seat = "ANALOGIST"))))$profile
  expect_equal(v$seats[[1]]$methods, c("STRONG_INFERENCE", "SCAMPER", "SIT"))
  expect_null(v$seats[[2]]$methods); expect_null(v$seats[[3]]$methods)
  sp <- inv_seat_plan(v, "deepseek")
  expect_equal(sp[[1]]$methods, c("STRONG_INFERENCE", "SCAMPER", "SIT")); expect_equal(sp[[2]]$methods, INV_SEATS$USER$methods)
})

test_that("each seat's prompt asks for exactly what its methods record", {
  sp <- inv_seat_plan(iprof(), "deepseek"); by <- function(code) Filter(function(s) s$seat == code, sp)[[1]]
  msg <- function(code, prof = iprof()) build_inv_generate_messages(prof, "BRIEF", by(code))[[1]]$content
  eco <- msg("ECONOMIST"); expect_match(eco, "CLOSED WORLD", fixed = TRUE)
  expect_match(eco, '"template": "MULTIPLICATION|DIVISION|TASK_UNIFICATION|ATTRIBUTE_DEPENDENCY"', fixed = TRUE)
  usr <- msg("USER"); expect_match(usr, '"scamper": "SUBSTITUTE|COMBINE|ADAPT|MODIFY|PUT_TO_OTHER_USE|ELIMINATE|REVERSE"', fixed = TRUE)
  ana <- msg("ANALOGIST"); expect_match(ana, "Biologise the question", fixed = TRUE); expect_match(ana, '"biological_model": string', fixed = TRUE)
  expect_false(grepl('"template"|"scamper"|"rival_hypotheses"', ana))
  hp <- iprof("Research hypothesis or experiment"); hsp <- inv_seat_plan(hp, "deepseek")
  exp <- build_inv_generate_messages(hp, "BRIEF", Filter(function(s) s$seat == "ENGINEER", hsp)[[1]])[[1]]$content
  expect_match(exp, "Strong inference (Platt)", fixed = TRUE)
  expect_match(exp, '"rival_hypotheses": [string], "crucial_experiment": string', fixed = TRUE)
})

test_that("SIT templates and SCAMPER operators come only from their lists; all method notes reach the detail, report and CSV", {
  s <- list(seat = "ECONOMIST", label = "Cost and scale", provider = "deepseek")
  mk <- function(...) .inv_idea(c(list(title = "t", mechanism = "m"), list(...)), s, list(), 1L, c("SIT", "SUBTRACTION"), character(0))
  expect_equal(mk(template = "task unification")$template, "TASK_UNIFICATION")
  expect_equal(mk(template = "Attribute-dependency")$template, "ATTRIBUTE_DEPENDENCY")
  expect_equal(mk(template = "teleportation")$template, "")
  expect_equal(mk(scamper = "Put to other use")$scamper, "PUT_TO_OTHER_USE")
  expect_equal(mk(scamper = "Modify / magnify")$scamper, "MODIFY")
  expect_equal(mk(scamper = "reverse")$scamper, "REVERSE"); expect_equal(mk(scamper = "")$scamper, "")
  i <- mk(template = "division", scamper = "eliminate", biological_model = "Termite mound: passive ventilation",
          rival_hypotheses = list("Incretin saturation", "Assay drift", ""), crucial_experiment = "Clamp glucose, vary meal size")
  expect_equal(i$rivals, c("Incretin saturation", "Assay drift"))
  notes <- inv_method_notes(i)
  expect_equal(names(notes), c("SIT template", "SCAMPER", "Biological model", "Rival hypotheses", "Crucial experiment"))
  expect_equal(unname(notes[["SIT template"]]), "division")
  inv <- with_brief(); inv <- .inv_add_idea(inv, i); id <- names(inv$ideas)[1]
  inv$ideas[[id]]$shortlisted <- TRUE; inv$ideas[[id]]$rank <- 1L
  md <- inv_report_md(inv)
  for (k in c("**SIT template:** division", "**SCAMPER:** eliminate", "**Biological model:** Termite mound: passive ventilation",
              "**Rival hypotheses:** Incretin saturation; Assay drift", "**Crucial experiment:** Clamp glucose, vary meal size"))
    expect_match(md, k, fixed = TRUE)
  d <- inv_ideas_df(inv)
  expect_equal(c(d$sit_template, d$scamper, d$biological_model, d$rival_hypotheses),
               c("division", "eliminate", "Termite mound: passive ventilation", "Incretin saturation | Assay drift"))
  expect_equal(inv_method_text(c("SIT", "SCAMPER", "STRONG_INFERENCE", "BIOMIMICRY")), c("SIT", "SCAMPER", "strong inference", "biomimicry"))
})

# ---- TRIZ: abstract the contradiction before choosing principles (2026-12-17) ----------------
test_that("the abstracted contradiction is kept, however the seat phrases it", {
  expect_equal(.inv_contradiction(NULL), list(improving = "", worsens = ""))
  o <- .inv_contradiction(list(improving = "a store of cold lasts longer", worsens = "the thing stays cheap"))
  expect_equal(o$improving, "a store of cold lasts longer"); expect_equal(o$worsens, "the thing stays cheap")
  for (one in c("longer cold store versus lower cost", "longer cold store vs. lower cost",
                "longer cold store against lower cost", "longer cold store / lower cost")) {
    p <- .inv_contradiction(one)
    expect_equal(p$improving, "longer cold store", info = one); expect_equal(p$worsens, "lower cost", info = one)
  }
  expect_equal(.inv_contradiction("just one property")$improving, "just one property")
})

test_that("a TRIZ idea records its contradiction, and the prompt demands the abstraction first", {
  seat <- list(seat = "ENGINEER", label = "Engineer", provider = "deepseek", methods = c("TRADEOFF", "TRIZ_PRINCIPLES"))
  i <- .inv_idea(list(title = "Swap-brick cold library", mechanism = "bricks are frozen centrally and swapped",
                      method = "TRIZ_PRINCIPLES", principles = list(1, "40. composite", 99, 1),
                      contradiction = list(improving = "cold held for longer", worsens = "unit stays cheap and light")),
                 seat, list(), 1L, seat$methods, character(0))
  expect_equal(i$principles, c(1L, 40L))                      # out of range and duplicates dropped
  expect_equal(i$contradiction$improving, "cold held for longer")
  n <- inv_method_notes(i)
  expect_match(n[["Contradiction (abstracted)"]], "cold held for longer  versus  unit stays cheap")
  expect_match(n[["TRIZ principles"]], "^1 Segmentation")
  how <- INV_METHODS$TRIZ_PRINCIPLES$how
  expect_match(how, "ABSTRACT it")
  expect_match(how, "domain-free terms")
  expect_match(how, "judge them against the general form")
  expect_lt(regexpr("ABSTRACT it", how), regexpr("Choose, from the 40", how))    # abstraction comes first
  expect_match(INV_METHOD_FIELDS$TRIZ_PRINCIPLES, '"contradiction"')
})

# ---- merging in batches (2026-12-24) --------------------------------------------------------------------------
# Ideas of known size, and a judge whose context window is made small.
mk_ideas <- function(n, mech = strrep("mechanism words ", 40)) {
  ids <- sprintf("IDEA-%06d", seq_len(n))
  stats::setNames(lapply(seq_len(n), function(k) list(idea_id = ids[k], title = paste("Idea", k), summary = "A way to keep vaccines cold",
                                                     mechanism = mech, novel_element = "", seats = paste0("SEAT", k))), ids)
}
small_cfg <- function(ctx) { cfg <- CFG; i <- which(vapply(cfg$providers, function(p) p$id, "") == "deepseek")
  cfg$providers[[i]]$context_window <- ctx; cfg }
merge_stub <- function(reply, env = parent.frame()) {
  calls <- new.env(); calls$ids <- list()
  orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, api_key, ...) {
    ids <- regmatches(messages[[2]]$content, gregexpr("IDEA-[0-9]{6}", messages[[2]]$content))[[1]]
    calls$ids[[length(calls$ids) + 1]] <- unique(ids)
    reply(unique(ids), length(calls$ids))
  }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()), envir = env)
  calls
}
okj <- function(groups) list(ok = TRUE, parsed = list(groups = groups), provider = "deepseek", model = "m", usage = list())

test_that("ideas that fit go in one call; more are split into batches and every pair of batches is compared", {
  ideas <- mk_ideas(12)
  expect_length(inv_merge_plan(ideas, CFG, JUDGE)$calls, 1)                # deepseek's real window: one call
  cfg <- small_cfg(4000)
  p <- inv_merge_plan(ideas, cfg, JUDGE)
  expect_gt(p$batches, 2); expect_equal(length(p$calls), choose(p$batches, 2)); expect_false(p$short)
  expect_true(all(vapply(p$calls, function(x) sum(vapply(ideas[x], function(i) llm_count_tokens(.inv_idea_line(i, full = TRUE)) + 1L, 1L)), 1) <= p$room))
  pairs <- utils::combn(names(ideas), 2)                                   # every two ideas meet in some call
  expect_true(all(apply(pairs, 2, function(pr) any(vapply(p$calls, function(x) all(pr %in% x), NA)))))
  expect_true(all(names(ideas) %in% unlist(p$calls[seq_len(p$batches - 1)])))   # adjacent pairs first: all batches early
  q <- inv_merge_plan(ideas, cfg, JUDGE, max_calls = 2)                    # too many calls: shortened, then the rest skipped
  expect_true(q$short); expect_length(q$calls, min(2, q$pairs)); expect_equal(q$skipped, max(0, q$pairs - 2))
  expect_true(all(nchar(vapply(q$ideas, `[[`, "", "mechanism")) <= INV_MERGE_SHORT_MECH))
})

test_that("duplicates in different batches are merged, and an idea merged earlier stands for its keeper", {
  ideas <- mk_ideas(12); cfg <- small_cfg(4000)
  inv <- list(ideas = ideas, notes = character(0), usage = list())
  calls <- merge_stub(function(ids, k) {
    g <- list()
    if (all(c("IDEA-000001", "IDEA-000012") %in% ids)) g <- c(g, list(list(ids = list("IDEA-000001", "IDEA-000012"))))
    if (all(c("IDEA-000012", "IDEA-000006") %in% ids)) g <- c(g, list(list(ids = list("IDEA-000012", "IDEA-000006"))))
    okj(g) })
  inv <- inv_merge_duplicates(inv, cfg, JUDGE)
  expect_gt(length(calls$ids), 1)
  # 1 and 12 (first and last: different batches) and 6 (same as 12) end as one idea, whichever call came first
  trio <- c("IDEA-000001", "IDEA-000006", "IDEA-000012")
  kept <- trio[vapply(inv$ideas[trio], function(i) is.null(i$merged_into), NA)]
  expect_length(kept, 1)
  expect_true(all(vapply(setdiff(trio, kept), function(i) identical(inv$ideas[[i]]$merged_into, kept), NA)))   # no chains
  expect_setequal(inv$ideas[[kept]]$merged_from, setdiff(trio, kept))
  expect_setequal(inv$ideas[[kept]]$seats, c("SEAT1", "SEAT12", "SEAT6"))
  expect_length(inv_active(inv), 10)
  expect_true(any(grepl("did not fit deepseek's context window in one call", inv$notes, fixed = TRUE)))
  expect_equal(length(inv$usage), length(calls$ids))                        # every call on record
})

test_that("a reply cut off mid-JSON still gives its complete groups", {
  cut <- '{ "groups": [ { "ids": ["IDEA-000002", "IDEA-000004"], "why": "same" }, { "ids": ["IDEA-000005", "IDEA-000003"], "why": "same pri'
  expect_equal(inv_salvage_groups(cut), list(list(ids = c("IDEA-000002", "IDEA-000004")), list(ids = c("IDEA-000005", "IDEA-000003"))))
  expect_length(inv_salvage_groups('{ "groups": [ { "ids": ["IDEA-000002", "IDEA-0'), 0)   # the id list itself is cut: nothing
  expect_length(inv_salvage_groups(NULL), 0)
  inv <- list(ideas = mk_ideas(6, mech = "short"), notes = character(0), usage = list())
  merge_stub(function(ids, k) list(ok = TRUE, parsed = NULL, text = cut, provider = "deepseek", model = "m", usage = list()))
  inv <- inv_merge_duplicates(inv, CFG, JUDGE)
  expect_equal(inv$ideas[["IDEA-000004"]]$merged_into, "IDEA-000002")
  expect_equal(inv$ideas[["IDEA-000003"]]$merged_into, "IDEA-000005")
  expect_true(any(grepl("the reply was cut off; the 2 complete groups in it were used", inv$notes, fixed = TRUE)))
  inv2 <- list(ideas = mk_ideas(6, mech = "short"), notes = character(0), usage = list())
  merge_stub(function(ids, k) list(ok = FALSE, parsed = NULL, error = "HTTP 503", provider = "deepseek", usage = list()))
  inv2 <- inv_merge_duplicates(inv2, CFG, JUDGE)
  expect_length(inv_active(inv2), 6); expect_true(any(grepl("failed (HTTP 503); all ideas kept", inv2$notes, fixed = TRUE)))
})

test_that("the estimate counts the extra merge calls of a small-window judge", {
  sp <- inv_seat_plan(iprof(), "deepseek")
  expect_gt(inv_estimate(small_cfg(4000), sp, JUDGE, 3, 2, TRUE)$calls, inv_estimate(CFG, sp, JUDGE, 3, 2, TRUE)$calls)
})

# ---- arXiv in prior art (2026-12-24; more in test-arxiv.R) -------------------------------------------------
test_that("prior art: arXiv alone can show an idea is known, never that it is new", {
  calls <- script_inv()
  inv <- inv_generate_round1(with_brief(), CFG, inv_seat_plan(iprof(), "deepseek")[1], n = 1)
  expect_true(isTRUE(inv$profile$arxiv))                                             # a device: arXiv is searched
  ax_xml <- function(f) paste(readLines(file.path(APP, "tests", "testthat", "fixtures", "sources", f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  only_ax <- function(found) {
    function(url, query = list(), headers = list(), timeout = 10) {
      if (identical(url, ARXIV_API)) return(if (found) list(status = 200L, body = list(xml = ax_xml("arxiv_search_adsorption.xml")))
                                            else list(status = 200L, body = list(xml = ax_xml("arxiv_search_empty.xml"))))
      list(status = 503L, body = NULL) } }                                              # Crossref and Semantic Scholar down
  ctx_of <- function(found) source_context(keys = list(openalex = "", semantic_scholar = ""), fetch = only_ax(found),
                                           cache_dir = tempfile(), sleep = function(s) NULL, use_cache = FALSE, arxiv = TRUE)
  a <- inv_prior_art(inv, CFG, JUDGE, ctx = ctx_of(FALSE))$ideas[[1]]$prior_art
  expect_equal(a$verdict, "SEARCH_FAILED"); expect_match(a$note, "Only arXiv answered, which holds preprints only")
  b <- inv_prior_art(inv, CFG, JUDGE, ctx = ctx_of(TRUE))$ideas[[1]]$prior_art
  expect_equal(b$searched, "arxiv"); expect_gt(b$n_records, 0)
  expect_false(identical(b$verdict, "NO_CLOSE_MATCH"))                               # never "new" on preprints alone
})
