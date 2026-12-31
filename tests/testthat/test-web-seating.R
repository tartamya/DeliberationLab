# Evidence roles are seated on a provider that can search the web (the
# provider-shuffle study, 31 Dec 2026): on Perplexity such roles sourced every
# turn; on any other model, none. No request leaves the machine.

PANEL4 <- c("perplexity", "deepseek", "grok", "glm")
FIVE_W <- list(experts = list(list(name = "Source Auditor", role = "Empirical Evidence Auditor"),
                              list(name = "Proposer", role = "Proponent / Causal Advocate"),
                              list(name = "Challenger", role = "Skeptic / Falsifier"),
                              list(name = "Steelman", role = "Steelman")))
# A planner-built panel whose evidence role is invented and does not speak first.
FREE_W <- list(experts = list(list(name = "Urban Economist", role = "Urban Economist"),
                              list(name = "Quantitative Synthesis Analyst", role = "Quantitative Synthesis Analyst"),
                              list(name = "Public Health Epidemiologist", role = "Public Health Epidemiologist"),
                              list(name = "Legal & Policy Analyst", role = "Legal & Policy Analyst")))
with_grok_search <- function(cfg) {
  i <- which(vapply(cfg$providers, function(p) identical(p$id, "grok"), NA))
  cfg$providers[[i]]$live_search$enabled <- TRUE
  cfg
}
seats <- function(cfg, plan, provs) { a <- agents_from_plan(cfg, plan, provs); list(p = vapply(a, `[[`, "", "provider"), notes = attr(a, "seating_notes")) }

test_that("which roles are evidence roles, and which providers can search", {
  expect_true(role_needs_web(CFG, "Empirical Evidence Auditor"))                 # the built-in says so
  expect_true(role_needs_web(CFG, "Quantitative Synthesis Analyst"))             # a planner-invented name
  expect_true(role_needs_web(CFG, "Custom", "Fact-checker"))                     # the seat name counts too
  expect_false(role_needs_web(CFG, "Urban Economist"))
  expect_false(role_needs_web(CFG, "Proponent / Causal Advocate"))
  lib <- CFG; lib$roles <- c(lib$roles, list(list(name = "Data Analyst", needs_web = FALSE)))
  expect_false(role_needs_web(lib, "Data Analyst"))                              # an explicit library flag wins
  expect_equal(web_providers(CFG, PANEL4), "perplexity")                         # Grok's Live Search is off
  expect_equal(web_providers(with_grok_search(CFG), PANEL4), c("perplexity", "grok"))
  expect_length(web_providers(CFG, c("deepseek", "glm")), 0)
})

test_that("the Source Auditor goes to the provider that can search, not the first of its order that cannot", {
  s <- seats(CFG, FIVE_W, PANEL4)
  expect_equal(s$p[1], "perplexity")                                             # was Grok, which cannot search as configured
  expect_false("perplexity" %in% s$p[-1])                                       # the other seats keep their own orders
  expect_equal(s$p[-1], c("glm", "deepseek", "glm"))                             # as before: the Steelman's list wins over spreading seats
  expect_null(s$notes)
  # With Grok's Live Search on, the user's order (Grok first) applies among the providers that can search.
  expect_equal(seats(with_grok_search(CFG), FIVE_W, PANEL4)$p[1], "grok")
})

test_that("a planner-invented evidence role takes the searching provider wherever it speaks", {
  s <- seats(CFG, FREE_W, PANEL4)
  expect_equal(s$p[2], "perplexity")                                             # the Quantitative Synthesis Analyst
  expect_false("perplexity" %in% s$p[-2]); expect_length(unique(s$p), 4)
})

test_that("no searching provider: seating as before, and the user is told", {
  s <- seats(CFG, FIVE_W, c("deepseek", "mistral", "grok", "claude"))
  expect_equal(s$p[1], "grok")                                                   # the role's own order, unchanged
  expect_match(s$notes, "No active provider can search the web, so Source Auditor will work without live sources", fixed = TRUE)
})

test_that("two evidence roles and one searching provider share it, and the user is told", {
  two <- list(experts = c(FREE_W$experts[1:2], list(list(name = "Source Auditor", role = "Empirical Evidence Auditor")), FREE_W$experts[3]))
  s <- seats(CFG, two, PANEL4)
  expect_equal(s$p[2:3], c("perplexity", "perplexity"))
  expect_match(s$notes, "2 evidence roles share 1 searching provider", fixed = TRUE)
})

test_that("a panel without an evidence role is seated exactly as before", {
  plain <- list(experts = list(list(name = "A", role = "Urban Economist"), list(name = "B", role = "Public Health Epidemiologist"),
                               list(name = "C", role = "Legal & Policy Analyst")))
  s <- seats(CFG, plain, PANEL4)
  expect_equal(s$p, c("perplexity", "deepseek", "grok"))                         # round-robin in the ticked order
  expect_null(s$notes)
})

test_that("Run Integrity flags an evidence role that ran without web access", {
  aud <- function(p) agent_from_role(CFG, "Empirical Evidence Auditor", provider = p, overrides = list(name = "Source Auditor"))
  econ <- agent_from_role(CFG, "Urban Economist", provider = "deepseek")
  f <- function(agents) Filter(function(x) x$name == "Evidence seats", run_integrity(list(), agents, CFG)$findings)
  w <- f(list(aud("deepseek"), econ))
  expect_length(w, 1); expect_equal(w[[1]]$status, "warn"); expect_match(w[[1]]$detail, "Source Auditor (deepseek)", fixed = TRUE)
  expect_equal(f(list(aud("perplexity"), econ))[[1]]$status, "ok")
  expect_length(f(list(econ)), 0)                                                # no evidence role: no line
})

test_that("Build participants from plan seats the auditor on Perplexity and keeps no stray attribute (testServer)", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(active_providers = PANEL4)
    rv$plan <- FIVE_W; session$flushReact()
    session$setInputs(apply_plan_agents = 1); session$flushReact()
    expect_equal(rv$agents[[1]]$provider, "perplexity")
    expect_null(attr(rv$agents, "seating_notes"))
  })
})

test_that("when an evidence role's provider fails mid-debate, providers that can search are tried first", {
  expect_equal(seat_fallback_order(CFG, "Empirical Evidence Auditor"), c("perplexity", "grok", "claude"))  # Grok cannot search as configured
  expect_equal(seat_fallback_order(with_grok_search(CFG), "Empirical Evidence Auditor")[1:2], c("grok", "perplexity"))
  expect_equal(seat_fallback_order(CFG, "Proponent / Causal Advocate"), role_provider_order(CFG, "Proponent / Causal Advocate"))  # other roles: unchanged
  expect_equal(seat_fallback_order(CFG, "Quantitative Synthesis Analyst"), "perplexity")                 # an invented evidence role
})
