# =============================================================================
# launch.R -- starts the installed Deliberation Lab (see packaging/BUILD.md)
# -----------------------------------------------------------------------------
# Run by "Deliberation Lab.exe" with the bundled R:
#     R\bin\x64\Rscript.exe --vanilla launch.R
# with no console window. Layout of the installed folder:
#     Deliberation Lab.exe   launch.R   R\ (R 4.4)   library\ (packages)   app\
#     run\  (made here: port.txt while the app runs, launch.log)
# The launcher waits for the port to answer, then opens the browser itself.
# =============================================================================

.args   <- commandArgs(FALSE)
.script <- sub("^--file=", "", .args[grep("^--file=", .args)])
root    <- normalizePath(if (length(.script)) dirname(.script[1]) else getwd(), winslash = "/")
app_dir <- file.path(root, "app")
lib_dir <- file.path(root, "library")
run_dir <- file.path(root, "run")
dir.create(run_dir, showWarnings = FALSE)

# Everything R prints goes to run/launch.log (there is no console to read).
log_file <- file.path(run_dir, "launch.log")
log_con  <- file(log_file, open = "wt")
sink(log_con); sink(log_con, type = "message")
cat("Deliberation Lab starting", format(Sys.time()), "\nroot:", root, "\n")

# Only the bundled packages and R's own: never a library of an R installed on
# this machine, whose versions could differ. Background jobs (callr) inherit it.
.libPaths(c(lib_dir, .Library))
Sys.setenv(R_LIBS_USER = lib_dir, R_LIBS = lib_dir)

# The styled PDF export drives a Chromium browser (chromote). Chrome is found
# by chromote itself; failing that, Microsoft Edge, which every Windows 10/11 has.
if (!nzchar(Sys.getenv("CHROMOTE_CHROME"))) {
  has_chrome <- tryCatch(nzchar(chromote::find_chrome() %||% ""), error = function(e) FALSE)
  if (!isTRUE(has_chrome)) {
    edge <- c(file.path(Sys.getenv("ProgramFiles(x86)"), "Microsoft/Edge/Application/msedge.exe"),
              file.path(Sys.getenv("ProgramFiles"), "Microsoft/Edge/Application/msedge.exe"))
    edge <- edge[file.exists(edge)]
    if (length(edge)) Sys.setenv(CHROMOTE_CHROME = edge[1])
  }
}

# A port is free only if httpuv -- what Shiny itself uses -- can bind it on
# 127.0.0.1. (base R's serverSocket() binds a different address, so on Windows
# it "succeeds" on a port another copy of the app already serves.)
free_port <- function(candidates = 7840:7880) {
  for (p in c(candidates, sample(20000:60000, 20))) {
    s <- tryCatch(httpuv::startServer("127.0.0.1", p, list(call = function(req) NULL)), error = function(e) NULL)
    if (!is.null(s)) { httpuv::stopServer(s); return(p) }
  }
  stop("no free port found")
}
port <- free_port()
port_file <- file.path(run_dir, "port.txt")
writeLines(as.character(port), port_file)
on.exit(unlink(port_file), add = TRUE)
cat("port:", port, "\n")

# Stop by itself once the last browser tab has been closed for this long
# (R/desktop.R) -- never while a background job is still running.
options(delib.exit_when_idle = 90)

res <- tryCatch({
  shiny::runApp(app_dir, port = port, host = "127.0.0.1", launch.browser = FALSE, quiet = FALSE)
  "stopped"
}, error = function(e) { cat("ERROR:", conditionMessage(e), "\n"); "error" })
unlink(port_file)
cat("Deliberation Lab", res, format(Sys.time()), "\n")
sink(type = "message"); sink(); close(log_con)
quit(save = "no", status = if (identical(res, "error")) 1L else 0L)
