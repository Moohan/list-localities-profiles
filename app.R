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
      c("HSCP", "Locality"),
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
      "input.mode === 'HSCP'",
      checkboxInput("sdc", "SDC workbook"),
      checkboxInput("data", "Background data workbook")
    ),
    actionButton("submit", "Submit build", class = "btn-primary"),
    p("Output location:", code(output_dir))
  ),
  card(
    card_header("Shared job queue"),
    p(
      "All active jobs and the 50 most recent submissions. Select any job below for details."
    ),
    tableOutput("jobs"),
    selectInput("job_id", "Job details", choices = NULL),
    actionButton("cancel", "Cancel queued job"),
    verbatimTextOutput("details")
  )
)

server <- function(input, output, session) {
  requester <- session$user
  if (is.null(requester) || is.na(requester) || !nzchar(requester)) {
    requester <- Sys.getenv("USER", unset = "Unknown")
  }

  jobs <- reactivePoll(
    2000,
    session,
    checkFunc = function() {
      file.info(fs::path(queue_dir, "jobs.csv"))[, c("mtime", "size")]
    },
    valueFunc = function() read_queue(queue_dir)
  )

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
    by_hscp <- input$mode == "HSCP"
    areas <- if (by_hscp) input$hscps else input$localities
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
      selection = paste(areas, collapse = "; "),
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
    if (nrow(existing)) {
      pending(request)
      showModal(modalDialog(
        title = "Overwrite existing outputs?",
        p("The following requested files already exist:"),
        tags$ul(lapply(seq_len(nrow(existing)), function(i) {
          tags$li(existing$file[i], " — ", existing$modified[i])
        })),
        p(
          "Approval allows replacement of the requested outputs when this job runs."
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("confirm", "Overwrite and queue", class = "btn-primary")
        )
      ))
    } else {
      enqueue(request, FALSE)
    }
  })

  observeEvent(input$confirm, {
    req(pending())
    removeModal()
    enqueue(pending(), TRUE)
    pending(NULL)
  })

  output$jobs <- renderTable({
    entries <- jobs()
    entries <- bind_rows(
      filter(entries, status %in% c("queued", "running")),
      slice_tail(entries, n = 50)
    ) |>
      distinct(id, .keep_all = TRUE)

    entries |>
      transmute(
        Selection = selection,
        Requester = requester,
        Word = "Yes",
        SDC = if_else(create_sdc == "TRUE", "Yes", "No"),
        Data = if_else(create_data_workbook == "TRUE", "Yes", "No"),
        Queued = queued,
        Status = status,
        Progress = progress
      ) |>
      arrange(desc(Queued))
  })

  observe({
    entries <- jobs()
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
    paste0(
      "Job ID: ",
      job$id,
      "\n",
      "Status: ",
      job$status,
      "\n",
      "Requested by: ",
      job$requester,
      "\n",
      "Queued: ",
      job$queued,
      "\n",
      "Started: ",
      job$started,
      "\n",
      "Ended: ",
      job$ended,
      "\n",
      "Progress: ",
      job$progress,
      "\n",
      "Localities:\n",
      job$localities,
      "\n",
      "Generated files:\n",
      job$outputs,
      "\n",
      "Errors:\n",
      job$errors
    )
  })

  observeEvent(input$cancel, {
    req(input$job_id)
    tryCatch(
      cancel_job(queue_dir, input$job_id),
      error = function(e) showNotification(conditionMessage(e), type = "error")
    )
  })
}

shinyApp(ui, server)
