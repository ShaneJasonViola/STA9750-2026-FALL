# =============================================================================
# STA 9750 | Group 5 "Beat the Odds" | One command for the overnight download
# Author: Shane Jason Viola
#
# 1. Open SQ_Team_Project.Rproj in RStudio.
# 2. In the Console run:   source("START_HERE.R", encoding = "UTF-8")
#
# The first run requests the missing team prices from Kalshi. A later run
# resumes from the saved requests or, if everything is complete, only renders.
#   New download on purpose:   options(team.redownload = TRUE)   then source again
#   Skip the replication audit: options(team.skip.replication = TRUE)
#   Render only:               open individual_report_1.qmd and click Render
# =============================================================================

local({

  # ---- Settings --------------------------------------------------------------
  report_file  <- "individual_report_1.qmd"
  max_attempts <- 6L      # automatic resumes if the connection drops overnight
  wait_minutes <- 10      # pause before each automatic resume
  complete_pattern <- "^[0-9-]+ [0-9:]+ COMPLETE:"

  team_dir <- file.path("data", "sq3", "team")
  state <- file.path(team_dir, "STATUS.txt")
  core_pkgs <- c("httr2", "jsonlite")
  report_pkgs <- c("dplyr", "tibble", "ggplot2", "knitr", "scales", "digest",
                   "plotly", "htmlwidgets", "htmltools", "rmarkdown")

  # ---- Checks that take a second ---------------------------------------------
  stopifnot(file.exists("SQ_Team_Project.Rproj"), file.exists("SQ3_TEST_ONLY.txt"),
            file.exists("SQ_Team_Run.R"), file.exists("inputs/market_times.csv"),
            file.exists(report_file))
  if (getRversion() < "4.1.0") stop("R 4.1 or newer is required.")

  fresh <- isTRUE(getOption("team.redownload", FALSE))
  skip_replication <- isTRUE(getOption("team.skip.replication", FALSE))
  options(team.redownload = FALSE)
  old <- options(sq3.pilot.only = FALSE, team.replicate = FALSE)
  on.exit(options(old), add = TRUE)

  has <- function(pkg) requireNamespace(pkg, quietly = TRUE)
  missing_pkgs <- function(x) x[!vapply(x, has, logical(1))]
  missing <- missing_pkgs(core_pkgs)
  if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
  if (length(missing_pkgs(core_pkgs))) stop("Install httr2 and jsonlite first.")
  if (!"retry_on_failure" %in% names(formals(httr2::req_retry))) {
    stop("Install a recent httr2 package and restart R.")
  }

  # Thousands of small files are written. Check the folder before starting.
  here <- normalizePath(".", winslash = "/")
  dir.create(team_dir, recursive = TRUE, showWarnings = FALSE)
  probe <- file.path(team_dir, "write_test.tmp")
  can_write <- tryCatch({
    writeLines("ok", probe)
    file.remove(probe)
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!isTRUE(can_write)) stop("R cannot write inside ", team_dir, ". Move the project to a folder you own.")
  if (grepl("OneDrive|Dropbox|Google Drive|iCloud", here, ignore.case = TRUE)) {
    message("NOTE: this project is inside a synced folder (", here, ").\n",
            "      Pause syncing before a long run; a file locked by the sync ",
            "client can stop a save.")
  }
  if (nchar(here) > 150) {
    message("NOTE: the project path is long. If Windows reports that a file ",
            "cannot be saved, move the project closer to the drive root.")
  }

  finished <- function() {
    file.exists(state) &&
      any(grepl(complete_pattern, readLines(state, warn = FALSE))) &&
      all(file.exists(file.path(team_dir, "full",
          c("team_analysis.csv", "SQ1_scored.csv", "SQ4_summary.csv",
            "coverage.csv", "SQ4_paired.csv")))) &&
      file.exists("data/sq3/overnight/full/hourly/SQ3_summary.csv")
  }
  replication_file <- file.path(team_dir, "full", "replication_summary.csv")
  replicated <- function() {
    file.exists(replication_file) &&
      sum(read.csv(replication_file)$request_errors) == 0
  }
  replication_state <- file.path(team_dir, "REPLICATION_STATUS.txt")
  read_status <- function(path) {
    if (file.exists(path)) paste(readLines(path, warn = FALSE), collapse = " ") else ""
  }

  # A typing mistake in the script should stop here, not after a ten-minute wait.
  tryCatch(parse("SQ_Team_Run.R", encoding = "UTF-8"), error = function(e) {
    stop("SQ_Team_Run.R cannot be read by R: ", conditionMessage(e), call. = FALSE)
  })

  # A deliberate redownload archives only this test project's previous team files.
  if (fresh && dir.exists("data/sq3")) {
    archive <- file.path("data", paste0("sq3_backup_", format(Sys.time(), "%Y%m%d_%H%M%S")))
    if (!file.rename("data/sq3", archive)) stop("Close any open CSVs and try again.")
    dir.create(team_dir, recursive = TRUE, showWarnings = FALSE)
    message("Previous team files retained at ", archive)
  }

  # ---- Download, resuming automatically after a dropped connection -----------
  # SQ_Team_Run.R reuses every saved response, so running it again continues
  # where the last attempt stopped. Three situations need a person instead of
  # a retry: a manual interrupt, a failed live check on the first attempt, and
  # a first attempt that fails within seconds (a setup problem).
  run_stage <- function(label, is_done, status_path) {
    for (attempt in seq_len(max_attempts)) {
      began <- Sys.time()
      ok <- tryCatch({
        source("SQ_Team_Run.R", encoding = "UTF-8", local = new.env())
        TRUE
      }, error = function(e) {
        message(label, " stopped: ", conditionMessage(e))
        FALSE
      })
      if (ok && is_done()) return(TRUE)
      note <- read_status(status_path)
      seconds <- as.numeric(difftime(Sys.time(), began, units = "secs"))
      if (grepl("INTERRUPTED", note)) return(FALSE)
      if (attempt == 1L && (seconds < 90 || grepl("LIVE CHECK FAILED", note))) {
        return(FALSE)
      }
      if (attempt < max_attempts) {
        message(format(Sys.time(), "%H:%M"), " Waiting ", wait_minutes,
                " minutes, then resuming from the saved requests (attempt ",
                attempt + 1L, " of ", max_attempts, ").")
        Sys.sleep(wait_minutes * 60)
      }
    }
    is_done()
  }

  # Render the report from saved CSVs. TRUE = rendered, FALSE = Quarto reported
  # an error, NA = Quarto or a report package is not available from this session.
  render_report <- function() {
    missing <- missing_pkgs(report_pkgs)
    if (length(missing)) try(install.packages(missing, repos = "https://cloud.r-project.org"))
    quarto_bin <- unname(Sys.which("quarto"))
    if (!nzchar(quarto_bin)) {
      # RStudio ships its own Quarto and exposes it through these variables.
      known <- c(Sys.getenv("QUARTO_PATH"), Sys.getenv("RSTUDIO_QUARTO"))
      known <- known[nzchar(known) & file.exists(known) & !dir.exists(known)]
      if (length(known)) quarto_bin <- known[1]
    }
    if (!nzchar(quarto_bin) && has("quarto")) {
      found <- tryCatch(quarto::quarto_path(), error = function(e) NULL)
      if (length(found) == 1L && !is.na(found) && nzchar(found)) quarto_bin <- found
    }
    if (!nzchar(quarto_bin) || length(missing_pkgs(report_pkgs))) {
      message("Could not render from the Console. Open ", report_file,
              " in RStudio and click Render.")
      if (length(missing_pkgs(report_pkgs))) {
        message("Install first: ", paste(missing_pkgs(report_pkgs), collapse = ", "))
      }
      return(invisible(NA))
    }
    message("Rendering ", report_file, " from saved CSVs ...")
    rc <- system2(quarto_bin, c("render", report_file, "--to", "html"))
    if (identical(rc, 0L)) {
      message("Report: ", normalizePath(sub("[.]qmd$", ".html", report_file)))
    } else {
      message("The render stopped with an error. Saved downloads are not affected: ",
              "fix the error and click Render; no new download is needed.")
    }
    invisible(identical(rc, 0L))
  }

  # ---- Preview render from the saved snapshot (no API requests) --------------
  # This runs every part of the report except the team extras, so a problem in
  # the report shows up now, while someone is watching, and not in the morning.
  # The download starts either way, because it does not depend on the report.
  if (!finished()) {
    message("Preview render from the saved snapshot (about 1 to 3 minutes) ...")
    preview <- render_report()
    writeLines(paste(format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                     if (isTRUE(preview)) "PREVIEW RENDER OK"
                     else if (is.na(preview)) "PREVIEW RENDER NOT RUN (Quarto or a package not found)"
                     else "PREVIEW RENDER FAILED"),
               file.path(team_dir, "RENDER_STATUS.txt"))
    if (identical(preview, FALSE)) {
      message("\n*** PREVIEW RENDER FAILED. Copy the error above. ***\n",
              "*** The download still starts now; it does not need the report. ***\n")
    }
  }

  if (!finished()) {
    message("Starting the one-hour and hourly downloads. Keep this R session open ",
            "and the computer awake.")
    if (!run_stage("Download", finished, state)) {
      stop("Incomplete acquisition. Read ", state, " and run START_HERE.R again. ",
           "Saved requests are kept.", call. = FALSE)
    }
  } else {
    message("Reusing completed team files. No Kalshi requests for the team data.")
  }
  cat(readLines(state, warn = FALSE), "\n")
  print(read.csv(file.path(team_dir, "full", "coverage.csv")), row.names = FALSE)
  message("Master file: ", normalizePath(file.path(team_dir, "full", "team_analysis.csv")))
  message("For teammates: ",
          normalizePath(file.path(team_dir, "share_with_team"), mustWork = FALSE))

  # If rendering fails, the acquisition is still complete. No rerun is necessary.
  render_report()

  # ---- Optional: ask Kalshi for the original SQ1 prices again ----------------
  # About one more hour. It cannot change the team files or the report inputs.
  if (!skip_replication && !replicated()) {
    message("Starting the replication audit of the original SQ1 prices.")
    options(team.replicate = TRUE)
    if (run_stage("Replication audit", replicated, replication_state)) {
      render_report()
    } else {
      message("Replication audit not finished. The team files and the report ",
              "are unaffected. Run START_HERE.R again to resume it.")
    }
  }
  message("Done. Status files are in ", normalizePath(team_dir), ".")
})
