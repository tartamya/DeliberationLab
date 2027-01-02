# =============================================================================
# build_installer.R -- builds  dist/DeliberationLab-Setup-<version>.exe
# -----------------------------------------------------------------------------
# Run from anywhere, with the R 4.4 the project's packages are built for:
#   "C:\Program Files\R\R-4.4.3\bin\Rscript.exe" --vanilla packaging\build_installer.R
# Options:  --version=2026.12.23   (default: today's date)
#           --no-installer          (stop after the staging folder: for testing)
#           --from=6                (reuse the staging folder and start at step 6:
#                                    after editing only the checks or installer.iss)
#
# Nothing is downloaded. It assembles  dist/stage/Deliberation Lab/  from
#   R\        a copy of the R that runs this script (minus manuals and tests)
#   library\  the app's packages and their dependencies, from the project's
#             renv library (resolved here, never a hand-kept list)
#   app\      app.R, R\, ui\, server\, config\ and www\ only -- a whitelist, so keys, saved
#             debates, reports, the ledger and drafts cannot come along
#   launch.R, README.txt, Deliberation Lab.exe (compiled here) and its icon
# then checks that no key or private file slipped in, and compiles the
# installer with Inno Setup 6 (packaging/installer.iss).
# =============================================================================

.args <- commandArgs(TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), .args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
version   <- opt("version", format(Sys.Date(), "%Y.%m.%d"))
installer <- !("--no-installer" %in% .args)
from      <- as.integer(opt("from", "1"))

.file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
pkg_dir <- normalizePath(dirname(.file[1]), winslash = "/")       # packaging/
proj    <- dirname(pkg_dir)                                        # the project
renv_lib <- file.path(dirname(proj), "renv", "library", "windows",
                      paste0("R-", R.version$major, ".", sub("[.].*", "", R.version$minor)), "x86_64-w64-mingw32")
dist    <- file.path(proj, "dist")
stage_root <- file.path(dist, opt("stage", "stage"))               # --stage=stage2 while a test run uses dist/stage
stage   <- file.path(stage_root, "Deliberation Lab")
icon    <- file.path(dist, "DeliberationLab.ico")

say  <- function(...) cat(format(Sys.time(), "%H:%M:%S"), " ", ..., "\n", sep = "")
fail <- function(...) { cat("\nBUILD FAILED: ", ..., "\n", sep = ""); quit(save = "no", status = 1) }
if (!dir.exists(file.path(renv_lib, "shiny"))) fail("the project library was not found at ", renv_lib)

# robocopy: exit codes 0-7 are success, 8+ a real failure.
robocopy <- function(from, to, extra = character(0)) {
  st <- system2("robocopy", c(shQuote(normalizePath(from, winslash = "\\")), shQuote(gsub("/", "\\\\", to)),
                              "/E", "/NFL", "/NDL", "/NJH", "/NJS", "/NP", "/R:1", "/W:1", extra),
                stdout = FALSE, stderr = FALSE)
  if (st >= 8) fail("robocopy ", from, " -> ", to, " (exit ", st, ")")
  invisible(st)
}

# ---- 0. a clean staging folder ---------------------------------------------
say("Deliberation Lab ", version, ": staging in ", stage)
if (from > 1) {
  if (!file.exists(file.path(stage, "Deliberation Lab.exe"))) fail("--from needs a complete staging folder: build once without it")
  say("reusing the staging folder; starting at step ", from)
} else {
  # A test run of the staged app locks its R and would be broken by wiping it.
  in_use <- tryCatch({
    loadNamespace("ps", lib.loc = renv_lib)
    exe <-vapply(ps::ps_pids(), function(p) tryCatch(ps::ps_exe(ps::ps_handle(p)), error = function(e) ""), "")
    any(startsWith(tolower(normalizePath(exe, winslash = "/", mustWork = FALSE)),
                   tolower(normalizePath(stage, winslash = "/", mustWork = FALSE))))
  }, error = function(e) FALSE)
  if (in_use) fail("the staged app is running from ", stage, " -- close it, or build with --stage=stage2")
  unlink(stage_root, recursive = TRUE)
  dir.create(stage, recursive = TRUE)
}
if (from <= 5) {

# ---- 1. the bundled R --------------------------------------------------------
say("1/7 copying R ", R.version$major, ".", R.version$minor, " from ", R.home())
robocopy(R.home(), file.path(stage, "R"), c("/XD", file.path(R.home(), "doc", "manual"), file.path(R.home(), "tests")))

# ---- 2. the packages -------------------------------------------------------
# Every package the app calls (found in its own code, so a new one is never
# forgotten), plus their dependencies; R's own base/recommended packages come
# with step 1.
say("2/7 resolving packages")
code <- unlist(lapply(c(file.path(proj, "app.R"), unlist(lapply(c("R", "ui", "server"), function(d) list.files(file.path(proj, d), "[.]R$", full.names = TRUE)))),
                      readLines, warn = FALSE))
used <- unique(c(sub("::$", "", unlist(regmatches(code, gregexpr("\\b[A-Za-z][A-Za-z0-9.]+(?=::)", code, perl = TRUE)))),
                 sub("^.*\\(\"?", "", unlist(regmatches(code, gregexpr("(library|require|requireNamespace)\\(\"?[A-Za-z][A-Za-z0-9.]+", code))))))
ip <- installed.packages(lib.loc = c(renv_lib, .Library))
base_pkgs <- rownames(ip)[ip[, "LibPath"] == .Library]
used <- intersect(used, rownames(ip))                      # drops words like "app.R" or "CONFIG"
deps <- unique(c(used, unlist(tools::package_dependencies(used, db = ip, which = c("Depends", "Imports", "LinkingTo"),
                                                          recursive = TRUE))))
deps <- sort(setdiff(deps, base_pkgs))
missing <- setdiff(deps, rownames(installed.packages(renv_lib)))
if (length(missing)) fail("not in the project library: ", paste(missing, collapse = ", "))
say("    ", length(deps), " packages; copying")
for (p in deps) robocopy(file.path(renv_lib, p), file.path(stage, "library", p))

# ---- 3. the app (whitelist) ------------------------------------------------
say("3/7 copying the app")
app_to <- file.path(stage, "app")
dir.create(app_to, recursive = TRUE, showWarnings = FALSE)
if (!file.copy(file.path(proj, "app.R"), file.path(app_to, "app.R"))) fail("could not copy app.R")
# /MIR: a file removed from the project is removed from the staging copy too,
# even when the old staging folder could not be fully cleared (a locked file).
robocopy(file.path(proj, "R"), file.path(app_to, "R"), c("/MIR", "/XF", "*.rds", "*.RData"))
# The interface (one file per tab) and the server parts (app.R puts them together).
for (d in c("ui", "server")) robocopy(file.path(proj, d), file.path(app_to, d), c("/MIR", "/XF", "*.rds", "*.RData"))
robocopy(file.path(proj, "www"), file.path(app_to, "www"), "/MIR")
robocopy(file.path(proj, "config"), file.path(app_to, "config"), c("/XF", "secrets.R", "keys.txt", "roles.backup-*.json", "*.rds"))
file.copy(file.path(proj, "README.md"), file.path(app_to, "README.md"))
# The version, for the app's settings snapshot (R/settings_snapshot.R): the
# installer's date and the commit it was built from.
commit <- tryCatch(system2("git", c("-C", shQuote(proj), "rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE)[1], error = function(e) "")
writeLines(paste0("installer ", version, if (length(commit) && !is.na(commit) && nzchar(commit)) paste0(", commit ", commit) else ""), file.path(app_to, "VERSION.txt"))

# ---- 4. launcher files and icon --------------------------------------------
say("4/7 launcher, read-me and icon")
file.copy(file.path(pkg_dir, "launch.R"), stage)
file.copy(file.path(pkg_dir, "README.txt"), stage)
# (icon path: defined at the top, as steps 5 and 7 need it too)
local({
  # Three speakers around a shared point, in three of the app's provider colours.
  draw <- function(px, f) {
    grDevices::png(f, width = px, height = px, bg = "transparent", type = "cairo")
    op <- graphics::par(mar = c(0, 0, 0, 0)); on.exit({ graphics::par(op); grDevices::dev.off() })
    graphics::plot.new(); graphics::plot.window(c(0, 1), c(0, 1), asp = 1)
    t <- seq(0, 2 * pi, length.out = 200)
    graphics::polygon(0.5 + 0.48 * cos(t), 0.5 + 0.48 * sin(t), col = "#1f2d3d", border = NA)
    ang <- c(90, 210, 330) * pi / 180
    cols <- c("#257de0", "#f47230", "#00b894")
    for (i in 1:3) graphics::segments(0.5, 0.5, 0.5 + 0.27 * cos(ang[i]), 0.5 + 0.27 * sin(ang[i]),
                                      col = "#d9e2ec", lwd = max(1, px / 40))
    for (i in 1:3) graphics::polygon(0.5 + 0.27 * cos(ang[i]) + 0.13 * cos(t), 0.5 + 0.27 * sin(ang[i]) + 0.13 * sin(t),
                                     col = cols[i], border = NA)
    graphics::polygon(0.5 + 0.07 * cos(t), 0.5 + 0.07 * sin(t), col = "#d9e2ec", border = NA)
  }
  sizes <- c(16L, 32L, 48L, 256L)
  pngs <- vapply(sizes, function(s) { f <- tempfile(fileext = ".png"); draw(s, f); f }, "")
  data <- lapply(pngs, function(f) readBin(f, "raw", file.info(f)$size))
  le <- function(x, n) writeBin(as.integer(x), raw(), size = n, endian = "little")
  head <- c(le(0, 2), le(1, 2), le(length(sizes), 2))
  off <- 6 + 16 * length(sizes); dir <- raw(0)
  for (i in seq_along(sizes)) {
    s <- if (sizes[i] >= 256) 0L else sizes[i]
    dir <- c(dir, as.raw(s), as.raw(s), as.raw(0), as.raw(0), le(1, 2), le(32, 2), le(length(data[[i]]), 4), le(off, 4))
    off <- off + length(data[[i]])
  }
  writeBin(c(head, dir, unlist(data)), icon)
})
file.copy(icon, file.path(stage, "DeliberationLab.ico"))

# ---- 5. compile Deliberation Lab.exe ---------------------------------------
say("5/7 compiling Deliberation Lab.exe")
csc <- file.path(Sys.getenv("WINDIR"), "Microsoft.NET", "Framework64", "v4.0.30319", "csc.exe")
if (!file.exists(csc)) fail("the .NET Framework C# compiler was not found: ", csc)
out <- system2(csc, c("/nologo", "/target:winexe", "/optimize+",
                      paste0("/out:", shQuote(gsub("/", "\\\\", file.path(stage, "Deliberation Lab.exe")))),
                      paste0("/win32icon:", shQuote(gsub("/", "\\\\", icon))),
                      "/r:System.Windows.Forms.dll", "/r:System.Drawing.dll",
                      shQuote(gsub("/", "\\\\", file.path(pkg_dir, "launcher", "DeliberationLab.cs")))),
               stdout = TRUE, stderr = TRUE)
if (!file.exists(file.path(stage, "Deliberation Lab.exe"))) fail("C# compile:\n", paste(out, collapse = "\n"))

}  # steps 1-5

# ---- 6. nothing private may travel -----------------------------------------
say("6/7 checking that no key or private file is included")
# Folders the app or launcher make while running (a test run from the staging
# folder makes them): never packaged -- the installer leaves them out (ISCC
# Excludes below) and the check skips them. Anything private ELSEWHERE fails.
RUNTIME <- c("app/.secrets", "app/sessions", "app/reports", "app/topics", "app/prefs", "app/usage", "app/cache", "app/problems", "app/rootcause", "app/diagnostics", "run")
all_files <- list.files(stage, recursive = TRUE, all.files = TRUE, full.names = FALSE)
runtime_hit <- Reduce(`|`, lapply(RUNTIME, function(d) startsWith(all_files, paste0(d, "/"))), FALSE)
if (any(runtime_hit)) say("    left out (made by a test run): ", paste(unique(sub("^((app/)?[^/]+)/.*$", "\\1", all_files[runtime_hit])), collapse = ", "))
all_files <- all_files[!runtime_hit]
app_files <- all_files[startsWith(all_files, "app/")]
bad_names <- app_files[grepl("(^|/)(\\.secrets|sessions|reports|topics|prefs|usage|cache|problems|rootcause|diagnostics|\\.git|\\.claude)(/|$)|keys\\.txt$|(^|/)secrets\\.R$|\\.rds$|\\.RData$|\\.Rhistory$|roles\\.backup-",
                             app_files)]
if (length(bad_names)) fail("private files in the build:\n  ", paste(bad_names, collapse = "\n  "))
# A key-shaped string in any of the app's text files (the real keys file is
# never read here; this catches a key pasted into code or config by mistake).
key_re <- "(sk-[A-Za-z0-9_-]{20,}|sk-ant-[A-Za-z0-9_-]{20,}|xai-[A-Za-z0-9]{20,}|AIza[0-9A-Za-z_-]{30,}|pplx-[A-Za-z0-9]{20,})"
hits <- character(0)
for (f in app_files[grepl("\\.(R|json|txt|css|md|js|html)$", app_files)]) {
  x <- readLines(file.path(stage, f), warn = FALSE)
  if (any(grepl(key_re, x, perl = TRUE))) hits <- c(hits, f)    # file names only -- never the matched text
}
if (length(hits)) fail("key-like strings found in: ", paste(hits, collapse = ", "))
# (No size total here: Windows' virus scan makes file.info() on 11,000 new
# files take minutes.)
say("    clean: ", length(all_files), " files")

# ---- 7. the installer ------------------------------------------------------
if (!installer) { say("stopped before the installer (--no-installer). Staging: ", stage); quit(save = "no") }
say("7/7 compiling the installer (takes a few minutes)")
iscc <- c(file.path(Sys.getenv("ProgramFiles(x86)"), "Inno Setup 6", "ISCC.exe"),
          file.path(Sys.getenv("ProgramFiles"), "Inno Setup 6", "ISCC.exe"),
          file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Inno Setup 6", "ISCC.exe"))
iscc <- iscc[file.exists(iscc)]
if (!length(iscc)) fail("Inno Setup 6 (ISCC.exe) is not installed")
w <- function(p) gsub("/", "\\\\", p)
out <- system2(iscc[1], c("/Qp", paste0("/DStageDir=", shQuote(w(stage))), paste0("/DOutDir=", shQuote(w(dist))),
                          paste0("/DAppVersion=", version), paste0("/DIconFile=", shQuote(w(icon))),
                          paste0("/DRuntimeExcludes=", shQuote(paste0("\\", w(RUNTIME), collapse = ","))),
                          shQuote(w(file.path(pkg_dir, "installer.iss")))), stdout = TRUE, stderr = TRUE)
setup <- file.path(dist, paste0("DeliberationLab-Setup-", version, ".exe"))
if (!file.exists(setup)) fail("Inno Setup:\n", paste(tail(out, 30), collapse = "\n"))
say("done: ", setup, " (", round(file.info(setup)$size / 2^20), " MB)")
