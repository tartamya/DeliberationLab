# Helpers shared after the redundancy review (2026-12-25): one copy each of the
# text helper, HTML escaping and plain-text conversion, the PDF fallback, the
# estimate prices, the role call and the model picker.

test_that("the shared text helper handles every shape a model's JSON can take", {
  expect_equal(.cae_str(list(NULL, "a")), "a")                                   # crashed before the merge
  expect_equal(.cae_str(jsonlite::fromJSON('{"a": [null, "x"]}', simplifyVector = FALSE)$a), "x")
  expect_equal(.cae_str(NULL), ""); expect_equal(.cae_str(list()), ""); expect_equal(.cae_str(NA), "")
  expect_equal(.cae_str("  a "), "a"); expect_equal(.cae_str(c("x", "y")), "x"); expect_equal(.cae_str(3), "3")
  expect_equal(.cae_str(list(list("n"))), "n"); expect_equal(.cae_str(c(NA, "b")), "")
  expect_equal(.cae_chr(list("a", NULL, " ", NA, " b")), c("a", "b"))
  expect_false(exists(".rca_str")); expect_false(exists(".rca_chr")); expect_false(exists(".rca_h")); expect_false(exists(".prob_h"))
})

test_that("one HTML escape, one list builder, one plain-text conversion", {
  expect_equal(as.character(html_esc("<b>&'")), "&lt;b&gt;&amp;'"); expect_equal(as.character(html_esc(NULL)), "")
  expect_equal(html_ul(character(0), "None given."), "<p><i>None given.</i></p>")
  expect_equal(html_ul(c("a<", "b")), "<ul><li>a&lt;</li><li>b</li></ul>")
  h <- "<html><head><title>x</title></head><body><h2>T</h2><p>A &rarr; B &ldquo;q&rdquo; &middot; &lt;x&gt; &amp;amp;</p><table><tr><td>1</td><td>2</td></tr></table></body></html>"
  expect_equal(html_to_plain(h), "T\nA -> B \"q\" - <x> &amp;\n1 | 2 |")
  expect_equal(.rca_ul(character(0)), "<p><i>None given.</i></p>"); expect_equal(.prob_ul(character(0)), "<p><i>None.</i></p>")
})

test_that("the PDF fallback: HTML through Chrome, plain text when it fails or is not wanted, and only what is needed is built", {
  e <- new.env(); e$calls <- character(0)
  with_mocked <- function(html_fails, code) {
    oh <- get("html_to_pdf", envir = globalenv()); ot <- get("text_to_pdf", envir = globalenv())
    assign("html_to_pdf", function(html, file) { force(html); e$calls <- c(e$calls, "html"); if (html_fails) stop("no Chrome") }, envir = globalenv())
    assign("text_to_pdf", function(text, file, title = NULL, subtitle = NULL) { force(text); e$calls <- c(e$calls, paste("text", title)) }, envir = globalenv())
    on.exit({ assign("html_to_pdf", oh, envir = globalenv()); assign("text_to_pdf", ot, envir = globalenv()) })
    code
  }
  built <- character(0)
  h <- function() { built <<- c(built, "h"); "<p>x</p>" }; t <- function() { built <<- c(built, "t"); "x" }
  expect_true(with_mocked(FALSE, pdf_or_text("f.pdf", h, t, title = "T")))
  expect_equal(e$calls, "html"); expect_equal(built, "h")                       # the text was never built
  e$calls <- character(0); built <- character(0)
  expect_false(with_mocked(TRUE, pdf_or_text("f.pdf", h, t, title = "T")))
  expect_equal(e$calls, c("html", "text T"))
  e$calls <- character(0); built <- character(0)
  expect_false(with_mocked(FALSE, pdf_or_text("f.pdf", h, t, title = "T", plain = TRUE)))
  expect_equal(e$calls, "text T"); expect_equal(built, "t")                     # during a run: no Chrome at all
})

test_that("one price lookup for every estimate", {
  pr <- model_price(CFG, "perplexity")
  expect_equal(pr$model, meta_default_model(CFG, "perplexity")); expect_true(pr$fee > 0)   # Perplexity's request fee
  expect_equal(price_usd(list(input = 2, output = 10, fee = 0.005), 1e6, 1e5), 2 + 1 + 0.005)
  expect_equal(model_price(CFG, "", "no-such-model")[c("input", "output")],
               list(input = as.numeric(CFG$pricing[["_default"]]$input), output = as.numeric(CFG$pricing[["_default"]]$output)))
  files <- c(file.path(APP, "app.R"), list.files(file.path(APP, "R"), full.names = TRUE))
  hits <- sum(vapply(files, function(f) sum(grepl("cfg$pricing$models[[", readLines(f, warn = FALSE), fixed = TRUE)), 0))
  expect_equal(hits, 0)                                     # nothing looks prices up by hand: usage_rates() does (2026-12-27)
  src <- paste(readLines(file.path(APP, "R", "llm_api.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "r <- usage_rates(cfg$pricing %||% list(), m, provider_id)", fixed = TRUE)       # model_price
  expect_match(src, ".cost_at_rates(usage_rates(pricing, model, provider)", fixed = TRUE)              # llm_cost
  expect_equal(model_price(CFG, "local", "llama3.1:8b")[c("input", "output", "fee")], list(input = 0, output = 0, fee = 0))   # local: free
  expect_equal(llm_cost(CFG$pricing, "qwen2.5:7b", 1e6, 1e6, provider = "local"), 0)
})

test_that("one role call: the ledger label, the usage, who answered and why a provider was passed over", {
  seen <- new.env(); orig <- get("llm_json", envir = globalenv())
  assign("llm_json", function(cfg, provider_id, messages, api_key, max_tokens = 4000, breaker = NULL, ...) {
    seen$max <- max_tokens; seen$breaker <- breaker
    list(ok = TRUE, parsed = list(x = 1), provider = "deepseek", model = "deepseek-chat", usage = list(prompt_tokens = 5),
         failovers = "mistral: HTTP 503")
  }, envir = globalenv())
  withr::defer(assign("llm_json", orig, envir = globalenv()))
  rec <- list(usage = list(), notes = character(0), roles = list(judge = list(provider = "mistral")))
  k <- role_call(rec, "judge", list(provider = "mistral", key = "k"), CFG, list(), "x", prefix = "root cause", max_tokens = 123)
  expect_equal(seen$max, 123)
  expect_equal(k$rec$usage[[1]]$call_type, "root cause: judge"); expect_equal(k$rec$usage[[1]]$provider, "deepseek")
  expect_equal(k$rec$roles$judge$answered_by, "deepseek / deepseek-chat"); expect_equal(k$rec$roles$judge$provider, "mistral")
  expect_equal(k$rec$notes, "Judge: mistral: HTTP 503")
  k2 <- role_call(rec, "analyst", list(provider = "glm", key = "k"), CFG, list(), "x", prefix = "root cause")
  expect_null(k2$rec$roles$analyst)                                             # only existing roles are updated ...
  k3 <- role_call(list(usage = list()), "drafter", list(provider = "glm", key = "k"), CFG, list(), "x", prefix = "problem", add_role = TRUE)
  expect_equal(k3$rec$roles$drafter$provider, "glm"); expect_equal(k3$rec$roles$drafter$model, meta_default_model(CFG, "glm"))   # ... unless asked
})

test_that("one model picker: models follow the provider, and a model of another provider is never used", {
  e <- load_app_env()
  shiny::testServer(e$server, {
    session$setInputs(meta_provider = "mistral", meta_model = "")
    expect_null(meta_model())
    m <- provider_models(cfg, "mistral")$models[1]
    session$setInputs(meta_model = m); expect_equal(meta_model(), m)
    session$setInputs(meta_provider = "deepseek"); expect_null(meta_model())  # the old provider's model: not used
    session$setInputs(rca_judge = "", rca_judge_model = m); expect_null(rca_judge_model())
    session$setInputs(rca_judge = "mistral"); expect_equal(rca_judge_model(), m)
    session$setInputs(cae_provider = "mistral", cae_model = "nonsense"); expect_null(cae_model())
    session$setInputs(mth_provider = "mistral", mth_model = m); expect_equal(mth_model(), m)
    session$setInputs(rca_find_provider = "mistral", rca_find_model = m); expect_equal(rca_find_model(), m)
  })
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  expect_equal(lengths(regmatches(src, gregexpr("mc <- meta_model_choices(cfg", src, fixed = TRUE))), 2L)   # the helper, and the live judge (restores a loaded model)
})
