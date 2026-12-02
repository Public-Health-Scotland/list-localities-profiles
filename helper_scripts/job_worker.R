source("helper_scripts/job_queue.R")

# A worker owns worker.lock until all queued jobs have been processed.
run_job_queue <- function(queue_dir, output_dir) {
  lock <- filelock::lock(fs::path(queue_dir, "worker.lock"), timeout = 0)
  if (is.null(lock)) {
    return(invisible(NULL))
  }
  on.exit(if (!is.null(lock)) filelock::unlock(lock))

  # Acquiring this lock proves the previous worker is no longer running.
  update_queue(queue_dir, function(jobs) {
    interrupted <- jobs$status == "running"
    jobs$status[interrupted] <- "failed"
    jobs$ended[interrupted] <- queue_time()
    jobs$errors[interrupted] <- paste(
      jobs$errors[interrupted],
      "Build interrupted before completion."
    )
    jobs
  })

  repeat {
    jobs <- update_queue(queue_dir, function(jobs) {
      next_job <- which(jobs$status == "queued")
      if (length(next_job)) {
        row <- next_job[1]
        jobs$status[row] <- "running"
        jobs$started[row] <- queue_time()
      } else {
        # Release the worker lock while still holding the queue lock.
        # A new submission can then start a worker without an exit-time race.
        filelock::unlock(lock)
        lock <<- NULL
      }
      jobs
    })
    job <- dplyr::filter(jobs, status == "running")
    if (!nrow(job)) {
      break
    }
    run_profile_job(job, queue_dir, output_dir)
  }
}

run_profile_job <- function(job, queue_dir, output_dir) {
  localities <- strsplit(job$localities, "\n", fixed = TRUE)[[1]]
  create_sdc <- as.logical(job$create_sdc)
  create_data_workbook <- as.logical(job$create_data_workbook)
  outputs <- character()
  errors <- character()

  progress <- function(event) {
    name <- if (event$type == "locality_profile") {
      paste0(event$locality, " (", event$position, "/", event$total, ")")
    } else {
      paste(event$hscp, event$type)
    }
    if (!is.na(event$output_path)) {
      outputs <<- c(outputs, event$output_path)
    }
    if (!is.na(event$error)) {
      errors <<- c(errors, paste0(name, ": ", event$error))
    }
    change_job(
      queue_dir,
      job$id,
      progress = paste(name, event$status),
      outputs = paste(outputs, collapse = "\n"),
      errors = paste(errors, collapse = "\n")
    )
  }

  status <- tryCatch(
    {
      source("helper_scripts/global_script.R", local = TRUE)
      lookup <- read_in_localities()
      hscps <- unique(lookup$hscp2019name[lookup$hscp_locality %in% localities])
      files <- requested_files(
        localities,
        hscps,
        create_sdc,
        create_data_workbook,
        output_dir
      )
      # Files may have appeared since the job was submitted.
      if (!as.logical(job$overwrite) && any(file.exists(files))) {
        stop("Requested outputs now exist. Resubmit and confirm overwriting.")
      }
      outcome <- build_profiles(
        localities = localities,
        output_dir = output_dir,
        create_sdc = create_sdc,
        create_data_workbook = create_data_workbook,
        progress = progress
      )
      statuses <- c(outcome$results$status, outcome$workbook_results$status)
      if (all(statuses == "succeeded")) {
        "succeeded"
      } else if (any(statuses == "succeeded")) {
        "partially succeeded"
      } else {
        "failed"
      }
    },
    error = function(e) {
      errors <<- c(errors, conditionMessage(e))
      "failed"
    }
  )

  change_job(
    queue_dir,
    job$id,
    status = status,
    ended = queue_time(),
    progress = "",
    outputs = paste(outputs, collapse = "\n"),
    errors = paste(errors, collapse = "\n")
  )
}

# Run in a separate Rscript process.
args <- commandArgs(trailingOnly = TRUE)
run_job_queue(args[1], args[2])
