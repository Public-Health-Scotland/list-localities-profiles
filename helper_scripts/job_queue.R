# Shared queue. All changes are made under a lock and published by rename.
queue_columns <- c(
  "id",
  "requester",
  "selection",
  "localities",
  "create_sdc",
  "create_data_workbook",
  "overwrite",
  "queued",
  "started",
  "ended",
  "status",
  "progress",
  "outputs",
  "errors"
)

queue_time <- function() {
  format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
}

# The lock files must be writable by all LIST analysts, not just their creator.
init_queue <- function(queue_dir) {
  if (!dir.exists(queue_dir)) {
    fs::dir_create(queue_dir, mode = "2770")
    fs::file_chown(queue_dir, group_id = "LIST_analytics")
    fs::file_chmod(queue_dir, "2770")
  }

  # Initialise once from a single analyst session. Never replace existing locks.
  locks <- fs::path(queue_dir, c("queue.lock", "worker.lock"))
  missing <- locks[!file.exists(locks)]
  if (length(missing)) {
    fs::file_create(missing, mode = "660")
    fs::file_chown(missing, group_id = "LIST_analytics")
    fs::file_chmod(missing, "660")
  }
}

read_queue <- function(queue_dir) {
  path <- fs::path(queue_dir, "jobs.csv")
  if (!file.exists(path)) {
    return(tibble::as_tibble(setNames(
      rep(list(character()), length(queue_columns)),
      queue_columns
    )))
  }
  readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(),
    trim_ws = FALSE,
    lazy = FALSE,
    show_col_types = FALSE
  )
}

update_queue <- function(queue_dir, update) {
  lock <- filelock::lock(fs::path(queue_dir, "queue.lock"), timeout = 5000)
  if (is.null(lock)) {
    stop("The job queue is busy. Please try again.")
  }
  on.exit(filelock::unlock(lock))

  previous <- read_queue(queue_dir)
  jobs <- update(previous)
  if (identical(jobs, previous)) {
    return(jobs)
  }
  temporary <- tempfile(tmpdir = queue_dir)
  on.exit(unlink(temporary), add = TRUE)
  readr::write_csv(jobs, temporary, na = "")
  fs::file_chown(temporary, group_id = "LIST_analytics")
  fs::file_chmod(temporary, "660")
  if (!file.rename(temporary, fs::path(queue_dir, "jobs.csv"))) {
    stop("Cannot save the job queue.")
  }
  jobs
}

# Names must match the standalone builder.
requested_files <- function(
  localities,
  hscps,
  create_sdc,
  create_data_workbook,
  output_dir
) {
  c(
    fs::path(
      output_dir,
      paste0(gsub("[/\\\\]", "-", localities), " - Locality Profile.docx")
    ),
    if (create_sdc) {
      fs::path(
        output_dir,
        "SDC",
        paste0(hscps, " - Locality Profile SDC highlight.xlsx")
      )
    },
    if (create_data_workbook) {
      fs::path(
        output_dir,
        "background data",
        paste0(hscps, " - Locality Profile data.xlsx")
      )
    }
  )
}

existing_files <- function(files) {
  files <- files[file.exists(files)]
  tibble::tibble(
    file = basename(files),
    modified = format(file.info(files)$mtime, "%Y-%m-%d %H:%M:%S %Z")
  )
}

submit_job <- function(queue_dir, request, overwrite) {
  update_queue(queue_dir, function(jobs) {
    active <- jobs$status %in% c("queued", "running")
    duplicate <- active &
      jobs$localities == request$localities &
      jobs$create_sdc == request$create_sdc &
      jobs$create_data_workbook == request$create_data_workbook
    if (any(duplicate)) {
      stop("An identical build is already queued or running.")
    }
    request$overwrite <- as.character(overwrite)
    request$queued <- queue_time()
    dplyr::bind_rows(jobs, request)
  })
}

change_job <- function(queue_dir, id, ...) {
  changes <- list(...)
  update_queue(queue_dir, function(jobs) {
    for (name in names(changes)) {
      jobs[[name]][jobs$id == id] <- changes[[name]]
    }
    jobs
  })
}

start_queue_worker <- function(queue_dir, output_dir) {
  # Avoid starting a process when another analyst's worker owns the lock.
  lock <- filelock::lock(fs::path(queue_dir, "worker.lock"), timeout = 0)
  if (is.null(lock)) {
    return(invisible(NULL))
  }
  filelock::unlock(lock)

  # The worker acquires the lock itself, so simultaneous launches are safe.
  processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    args = c("helper_scripts/job_worker.R", queue_dir, output_dir),
    env = c(
      "current",
      R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
    ),
    cleanup = FALSE,
    supervise = FALSE,
    stdout = NULL,
    stderr = NULL
  )
}
