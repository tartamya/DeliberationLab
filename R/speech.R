# =============================================================================
# speech.R -- spoken announcements when a stage of the app completes
# -----------------------------------------------------------------------------
# Built on the user's speak_loudly() (Windows .NET speech through PowerShell),
# with three changes so it can run inside a Shiny app:
#   * NON-BLOCKING. system(..., intern = TRUE) froze the whole app while the
#     voice spoke. Each announcement now runs in its own PowerShell process, one
#     at a time from a small queue, so voices never overlap and the app stays live.
#   * SAFE FOR ANY TEXT. The text reaches PowerShell base64-encoded
#     (-EncodedCommand), so no character in it -- double quotes, ampersands,
#     backticks, typographic quotes -- can break the command or run anything.
#     Inside the script it is a single-quoted literal, so it is never expanded.
#   * SWITCHABLE. Off when DELIB_SPEAK=0 (the test suite sets it) and off on
#     systems other than Windows; the app adds a switch in Settings.
# =============================================================================

SPEECH_MAX_CHARS <- 300L   # an announcement, not a reading
SPEECH_MAX_QUEUE <- 5L     # a burst of announcements keeps only the latest few

speech_available <- function()
  identical(.Platform$OS.type, "windows") && !identical(Sys.getenv("DELIB_SPEAK"), "0")

#' The PowerShell script that speaks `text`, encoded for -EncodedCommand
#' (base64 of UTF-16LE). Line breaks become spaces; the text is shortened.
speech_script <- function(text) {
  text <- trimws(gsub("[[:space:]]+", " ", enc2utf8(as.character(text %||% ""))))
  text <- substr(text, 1, SPEECH_MAX_CHARS)
  # In a single-quoted PowerShell string the only special character is the quote:
  # it is doubled. PowerShell also treats typographic single quotes as quotes, so
  # those are made plain first.
  text <- gsub("[‘’‚‛]", "'", text)
  paste0("Add-Type -AssemblyName System.Speech; ",
         "$s = New-Object System.Speech.Synthesis.SpeechSynthesizer; ",
         "$s.Speak('", gsub("'", "''", text, fixed = TRUE), "')")
}
speech_command <- function(text)
  base64enc::base64encode(iconv(speech_script(text), "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]])

.speech <- new.env()
.speech$queue <- character(0); .speech$proc <- NULL; .speech$waiting <- FALSE
# Starts one PowerShell that speaks; replaceable in tests (nothing is heard there).
.speech$spawn <- function(encoded)
  processx::process$new("powershell", c("-NoProfile", "-NonInteractive", "-EncodedCommand", encoded),
                        stdout = NULL, stderr = NULL, windows_hide_window = TRUE)

#' Announce `text` aloud. Returns at once; FALSE when speech is off or the text empty.
speak_loudly <- function(text) {
  text <- trimws(as.character(text %||% "")[1])
  if (!speech_available() || is.na(text) || !nzchar(text)) return(invisible(FALSE))
  .speech$queue <- utils::tail(c(.speech$queue, text), SPEECH_MAX_QUEUE)
  .speech_next()
  invisible(TRUE)
}

# Start the next announcement when the previous one has finished.
.speech_next <- function() {
  busy <- !is.null(.speech$proc) && isTRUE(tryCatch(.speech$proc$is_alive(), error = function(e) FALSE))
  if (!busy && length(.speech$queue)) {
    t <- .speech$queue[1]; .speech$queue <- .speech$queue[-1]
    .speech$proc <- tryCatch(.speech$spawn(speech_command(t)),
      error = function(e) { message("Text-to-speech failed - ensure .NET Speech components are installed"); NULL })
  }
  if (length(.speech$queue) && !.speech$waiting) {             # more to say: check again shortly
    .speech$waiting <- TRUE
    later::later(function() { .speech$waiting <- FALSE; .speech_next() }, 0.5)
  }
  invisible()
}

#' The stage a background job's progress message belongs to, when it is one worth
#' announcing at its end ("Prior art: searching for idea 7 of 20" -> "prior_art"),
#' else "". Only the Invention run's stages are announced: other jobs report
#' progress per item, which would make far too many announcements.
INV_STAGE_SPEECH <- c(ideas = "Round one ideas complete.", cross = "Cross-pollination complete.",
                      merge = "Duplicates merged.", prior_art = "Prior art check complete.")
inv_stage_of <- function(msg) {
  msg <- msg %||% ""
  if (startsWith(msg, "Ideas:")) "ideas" else if (startsWith(msg, "Cross-pollination:")) "cross"
  else if (startsWith(msg, "Merging duplicate")) "merge" else if (startsWith(msg, "Prior art:")) "prior_art"
  else if (startsWith(msg, "Votes:")) "votes" else ""
}
