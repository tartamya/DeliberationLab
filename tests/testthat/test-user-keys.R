# Keys the user brings (Settings > API keys; the user's request, 2026-12-24): a
# key file from the user's computer, and keys remembered in the browser. The app
# is pointed at an empty temporary keys file -- the real one is never read.

keys_app <- function() {
  e <- load_app_env()
  f <- tempfile(fileext = ".txt"); writeLines(character(0), f)
  assign("keys_txt", f, envir = e); assign("API_KEYS", list(), envir = e)
  e$KEYS_STATE$mtime <- NA; e$KEYS_STATE$version <- 0L; e$KEYS_STATE$previous <- list()
  rec <- new.env(); rec$notes <- character(0); rec$logs <- character(0)
  assign("showNotification", function(ui, ...) { rec$notes <- c(rec$notes, as.character(ui)); invisible() }, envir = e)
  list(e = e, rec = rec)
}
key_file <- function(lines) { f <- tempfile(fileext = ".txt"); writeLines(lines, f)
  data.frame(name = "keys.txt", size = file.size(f), type = "text/plain", datapath = f, stringsAsFactors = FALSE) }

test_that("only known provider keys are taken, and messages name providers, never keys", {
  k <- keys_known(CFG, list(deepseek = " sk-abc ", mistral = "", bogus = "x", glm = "has space", openai = strrep("a", 401), claude = 7))
  expect_equal(k$deepseek, "sk-abc"); expect_equal(names(k), "deepseek")
  expect_equal(attr(k, "ignored"), 5L)
  expect_equal(keys_labels(CFG, c("deepseek", "mistral")), c("DeepSeek", "Mistral AI"))
})

test_that("a key file is read into the session, its uploaded copy deleted, the keys never shown", {
  a <- keys_app(); e <- a$e; rec <- a$rec
  withr::local_envvar(DEEPSEEK_API_KEY = "", MISTRAL_API_KEY = "")
  shiny::testServer(e$server, {
    up <- key_file(c("# my keys", "deepseek=sk-file-1", "mistral=mi-file-2", "nonsense=zz", "not a key line"))
    session$setInputs(keys_file = up)
    expect_equal(rv$ui_keys$deepseek, "sk-file-1"); expect_equal(rv$ui_keys$mistral, "mi-file-2")
    expect_null(rv$ui_keys$nonsense)
    expect_false(file.exists(up$datapath))                                   # the uploaded copy is gone
    expect_equal(e$resolve_api_key(cfg, "deepseek", rv$ui_keys), "sk-file-1")
    expect_true("deepseek" %in% keyed_now())
    msg <- paste(rec$notes, collapse = " | ")
    expect_match(msg, "Keys loaded for: DeepSeek, Mistral AI.", fixed = TRUE)
    expect_match(msg, "1 line not recognised", fixed = TRUE)
    expect_false(grepl("sk-file-1|mi-file-2", msg))
    session$setInputs(keys_file = key_file("deepseek=sk-file-3"))             # a second file adds to the keys
    expect_equal(rv$ui_keys$deepseek, "sk-file-3"); expect_equal(rv$ui_keys$mistral, "mi-file-2")
    session$setInputs(keys_file = key_file(c("hello", "world")))
    expect_match(rec$notes[length(rec$notes)], "No usable keys in that file", fixed = TRUE)
    expect_equal(rv$ui_keys$deepseek, "sk-file-3")                           # unchanged
  })
})

test_that("remembered keys: loaded when the page connects, stored when ticked, removed when unticked", {
  a <- keys_app(); e <- a$e; rec <- a$rec
  withr::local_envvar(DEEPSEEK_API_KEY = "", MISTRAL_API_KEY = "", ZAI_API_KEY = "")
  sent <- new.env(); sent$x <- list()
  assign("keys_browser_send", function(session, keys) sent$x[[length(sent$x) + 1]] <- keys, envir = e)   # the page's storage, recorded
  shiny::testServer(e$server, {
    rv$ui_keys <- list(mistral = "mi-typed")
    session$setInputs(keys_remembered = '{"deepseek":"sk-remembered","mistral":"mi-old","bogus":"x"}')
    expect_true(keys_remember_on())
    expect_equal(rv$ui_keys$deepseek, "sk-remembered")
    expect_equal(rv$ui_keys$mistral, "mi-typed")                             # typed this session wins
    expect_true(any(grepl("remembered on this computer were loaded for: DeepSeek, Mistral AI", rec$notes, fixed = TRUE)))
    n <- length(sent$x)
    session$setInputs(keys_remember = TRUE)                                  # the page ticking it: no second store
    expect_equal(length(sent$x), n)
    session$setInputs(key_deepseek = "sk-new", key_mistral = "", save_keys = 1)
    expect_equal(sent$x[[length(sent$x)]], list(deepseek = "sk-new"))            # a change is stored again
    session$setInputs(keys_remember = FALSE)
    expect_false(keys_remember_on()); expect_equal(sent$x[[length(sent$x)]], list())   # empty = forget
    expect_equal(rv$ui_keys$deepseek, "sk-new")                              # still used this session
    session$setInputs(key_deepseek = "sk-newer", save_keys = 2)
    expect_equal(sent$x[[length(sent$x)]], list())                               # not remembered any more
    session$setInputs(keys_remembered = "not json")                          # a damaged stored copy is cleared
    expect_equal(sent$x[[length(sent$x)]], list())
    expect_false(any(grepl("sk-", rec$notes)))
  })
})

test_that("the page stores keys only in the browser, and the key boxes show what the session has", {
  src <- paste(readLines(file.path(APP, "app.R"), warn = FALSE), collapse = "\n")
  for (s in c("localStorage.setItem(K, JSON.stringify(m))", "localStorage.removeItem(K)", "Shiny.setInputValue('keys_remembered', v",
              "var K='deliblab_keys'", 'fileInput("keys_file"', 'checkboxInput("keys_remember"', "unlink(path)"))
    expect_match(src, s, fixed = TRUE)
  expect_match(src, 'passwordInput(paste0("key_", p$key_name), p$label, value = have[[p$key_name]] %||% "")', fixed = TRUE)
  expect_false(grepl("keys_remember[^\n]*writeLines|saveRDS\\(rv\\$ui_keys", src))   # never written on the server
})

test_that("applying keys keeps the user's provider ticks and never ticks opt-in providers (bug check, 2026-12-25)", {
  a <- keys_app(); e <- a$e
  withr::local_envvar(DEEPSEEK_API_KEY = "", MISTRAL_API_KEY = "", OPENAI_API_KEY = "", GROK_API_KEY = "")
  sel <- new.env(); sel$s <- list()
  assign("updateCheckboxGroupInput", function(session, inputId, ..., selected = NULL) {
    if (identical(inputId, "active_providers")) sel$s[[length(sel$s) + 1]] <- selected; invisible() }, envir = e)
  assign("keys_browser_send", function(session, keys) invisible(), envir = e)
  shiny::testServer(e$server, {
    session$setInputs(active_providers = "grok")                                # the user's own choice
    rv$ui_keys <- list(grok = "gk-typed")
    session$setInputs(keys_remembered = '{"deepseek":"sk-r","openai":"oa-r"}')
    last <- sel$s[[length(sel$s)]]
    expect_true("grok" %in% last)                                               # kept
    expect_true("deepseek" %in% last)                                           # newly keyed: ticked
    expect_false("openai" %in% last)                                            # opt-in: left for the user to tick
    session$setInputs(active_providers = last, key_grok = "", key_deepseek = "sk-r", key_openai = "oa-r", save_keys = 1)
    expect_false("grok" %in% sel$s[[length(sel$s)]])                            # its key was removed: unticked
  })
})
