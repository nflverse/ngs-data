# Run by the workflow. Logs of public repos are public, and backtraces can show
# URLs. Warnings become annotations of the run.
options(rlang_backtrace_on_error = "none")
pkgload::load_all(quiet = TRUE)

# A JSON array of the action season-matrix, e.g. "[2025,2026]"
seasons <- Sys.getenv("NFLVERSE_UPDATE_SEASONS")
seasons <- as.integer(strsplit(gsub("[][[:space:]]", "", seasons), ",")[[1]])
if (length(seasons) == 0 || anyNA(seasons)) {
  stop("NFLVERSE_UPDATE_SEASONS has no seasons.", call. = FALSE)
}

withCallingHandlers(
  release_update(seasons),
  warning = function(w) {
    cat(
      "::warning::",
      gsub("[\r\n]+", " ", conditionMessage(w)),
      "\n",
      sep = ""
    )
    invokeRestart("muffleWarning")
  }
)
