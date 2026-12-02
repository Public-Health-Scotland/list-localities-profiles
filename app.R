library(shiny)
library(bslib)
source("helper_scripts/global_script.R")
source("helper_scripts/job_queue.R")

output_dir <- fs::path(lp_path, "Profiles Output")
queue_dir <- fs::path(lp_path, "Profile Build Queue")
init_queue(queue_dir)

lookup <- read_in_localities() |>
  distinct(hscp2019name, hscp_locality) |>
  arrange(hscp2019name, hscp_locality)

ui <- page_fluid(
  theme = bs_theme(
    version = 5,
    primary = phsstyles::phs_colours("phs-purple")
  ),
  h1("Locality Profile Builder"),
  card(
    card_header("New build"),
    radioButtons(
      "mode",
      "Select by",
      c("HSCP", "Locality", "All Scotland"),
      inline = TRUE
    ),
    conditionalPanel(
      "input.mode === 'HSCP'",
      selectizeInput(
        "hscps",
        "HSCPs",
        choices = unique(lookup$hscp2019name),
        selected = character(),
        multiple = TRUE
      )
    ),
    conditionalPanel(
      "input.mode === 'Locality'",
      selectizeInput(
        "localities",
        "Localities",
        choices = split(lookup$hscp_locality, lookup$hscp2019name),
        selected = character(),
        multiple = TRUE
      )
    ),
    p("Word profiles are always generated."),
    conditionalPanel(
      "input.mode !== 'Locality'",
      checkboxInput("sdc", "SDC workbook"),
      checkboxInput("data", "Background data workbook")
    ),
    actionButton("submit", "Submit build", class = "btn-primary"),
    p("Output location:", code(output_dir))
  ),
  card(
    card_header("Shared job queue"),
    p(
      "All active jobs and the 20 most recent submissions. Select a job below for details."
    ),
    tableOutput("jobs"),
    selectInput("job_id", "Job details", choices = NULL),
    verbatimTextOutput("details")
  )
)

server <- function(input, output, session) {
  requester <- session$user
  if (is.null(requester) || is.na(requester) || !nzchar(requester)) {
    requester <- Sys.getenv("USER", unset = "Unknown")
  }

  jobs <- reactiveFileReader(
    2000,
    session,
    fs::path(queue_dir, "jobs.csv"),
    function(path) read_queue(dirname(path))
  )

  recent_jobs <- reactive({
    jobs() |>
      filter(status %in% c("queued", "running") | row_number() > n() - 20L)
  })

  # Any open application can start the worker; the lock permits only one.
  launch_worker <- function() {
    tryCatch(
      start_queue_worker(queue_dir, output_dir),
      error = function(e) showNotification(conditionMessage(e), type = "error")
    )
  }

  observe({
    invalidateLater(3000, session)
    if (any(jobs()$status %in% c("queued", "running"))) {
      launch_worker()
    }
  })

  pending <- reactiveVal(NULL)
  enqueue <- function(request, overwrite) {
    tryCatch(
      {
        submit_job(queue_dir, request, overwrite)
        showNotification("Build queued.", type = "message")
        launch_worker()
      },
      error = function(e) {
        showNotification(conditionMessage(e), type = "error")
      }
    )
  }

  observeEvent(input$submit, {
    all_scotland <- input$mode == "All Scotland"
    by_hscp <- input$mode != "Locality"
    areas <- switch(
      input$mode,
      HSCP = input$hscps,
      Locality = input$localities,
      "All Scotland" = unique(lookup$hscp2019name)
    )
    req(areas)
    valid <- if (by_hscp) lookup$hscp2019name else lookup$hscp_locality
    req(all(areas %in% valid))
    localities <- if (by_hscp) {
      lookup$hscp_locality[lookup$hscp2019name %in% areas]
    } else {
      areas
    }
    localities <- sort(unique(localities))
    sdc <- by_hscp && isTRUE(input$sdc)
    data <- by_hscp && isTRUE(input$data)

    request <- tibble(
      id = paste0(
        format(Sys.time(), "%Y%m%d%H%M%S"),
        "-",
        basename(tempfile("job-"))
      ),
      requester = requester,
      selection = if (all_scotland) {
        "All Scotland"
      } else {
        paste(areas, collapse = "; ")
      },
      localities = paste(localities, collapse = "\n"),
      create_sdc = as.character(sdc),
      create_data_workbook = as.character(data),
      overwrite = "FALSE",
      queued = queue_time(),
      started = "",
      ended = "",
      status = "queued",
      progress = "",
      outputs = "",
      errors = ""
    )
    files <- requested_files(localities, areas, sdc, data, output_dir)
    existing <- existing_files(files)
    overwrite <- nrow(existing) > 0L
    if (all_scotland || overwrite) {
      pending(list(request = request, overwrite = overwrite))
      showModal(modalDialog(
        title = if (all_scotland) {
          "Build all Scotland profiles?"
        } else {
          "Overwrite existing outputs?"
        },
        if (all_scotland) {
          p(
            "This will generate",
            length(localities),
            "locality profiles and any selected workbooks. It may take a long time."
          )
        },
        if (overwrite) {
          tagList(
            p("The following requested files already exist:"),
            tags$ul(lapply(
              paste(existing$file, existing$modified, sep = " — "),
              tags$li
            )),
            p(
              "Approval allows replacement of the requested outputs when this job runs."
            )
          )
        },
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            "confirm",
            if (overwrite) "Overwrite and queue" else "Confirm and queue",
            class = "btn-primary"
          )
        )
      ))
    } else {
      enqueue(request, FALSE)
    }
  })

  observeEvent(input$confirm, {
    req(pending())
    removeModal()
    enqueue(pending()$request, pending()$overwrite)
    pending(NULL)
  })

  output$jobs <- renderTable({
    recent_jobs() |>
      transmute(
        Selection = selection,
        Requester = requester,
        SDC = if_else(create_sdc == "TRUE", "Yes", "No"),
        Data = if_else(create_data_workbook == "TRUE", "Yes", "No"),
        Queued = queued,
        Status = status,
        Progress = progress
      ) |>
      arrange(desc(Queued))
  })

  observe({
    entries <- recent_jobs()
    choices <- setNames(
      entries$id,
      paste(
        entries$queued,
        entries$selection,
        entries$status,
        sep = " | "
      )
    )
    selected <- isolate(input$job_id)
    updateSelectInput(
      session,
      "job_id",
      choices = rev(choices),
      selected = selected
    )
  })

  output$details <- renderText({
    req(input$job_id)
    job <- filter(jobs(), id == input$job_id)
    req(nrow(job) == 1L)
    paste(
      paste("Job ID:", job$id),
      paste("Status:", job$status),
      paste("Requested by:", job$requester),
      paste("Queued:", job$queued),
      paste("Started:", job$started),
      paste("Ended:", job$ended),
      paste("Progress:", job$progress),
      "Localities:",
      job$localities,
      "Generated files:",
      str_remove_all(job$outputs, fixed(paste0(output_dir, "/"))),
      "Errors:",
      job$errors,
      sep = "\n"
    )
  })
}

shinyApp(ui, server)
