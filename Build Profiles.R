source(
  "Master RMarkdown Document & Render Code/Global Script.R",
  keep.source = TRUE
)

output_dir <- fs::path(lp_path, "Profiles Output")
lookup <- read_in_localities()

hscp_list <- c("Orkney Islands")
create_sdc <- FALSE
create_data_workbook <- FALSE

unknown_hscps <- setdiff(hscp_list, lookup$hscp2019name)
if (length(unknown_hscps) > 0) {
  stop("Unknown HSCPs: ", toString(unknown_hscps), call. = FALSE)
}

# Keep localities in the selected HSCP order.
localities <- lookup |>
  filter(hscp2019name %in% hscp_list) |>
  arrange(match(hscp2019name, hscp_list)) |>
  pull(hscp_locality)

warning_messages <- character()
outcome <- withCallingHandlers(
  build_profiles(
    localities = localities,
    output_dir = output_dir,
    create_sdc = create_sdc,
    create_data_workbook = create_data_workbook
  ),
  warning = function(w) {
    call <- purrr::detect(
      rev(sys.calls()),
      \(x) !is.null(attr(x, "srcref"))
    )
    location <- if (!is.null(call)) {
      paste0(
        utils::getSrcFilename(call),
        ":",
        utils::getSrcLocation(call),
        ": "
      )
    } else if (!is.null(conditionCall(w))) {
      paste0(deparse1(conditionCall(w)), ": ")
    } else {
      ""
    }
    warning_messages <<- c(
      warning_messages,
      paste0(location, conditionMessage(w))
    )
    invokeRestart("muffleWarning")
  }
)

# Build outcome ----
outputs <- bind_rows(
  transmute(outcome$results, type = "Word", name = locality, status, error),
  transmute(
    outcome$workbook_results,
    type = if_else(type == "sdc", "SDC", "Background workbook"),
    name = hscp,
    status,
    error
  )
)

cli::cli_h1("Build outcome")
outputs |>
  group_by(type) |>
  summarise(
    succeeded = sum(status == "succeeded"),
    failed = sum(status == "failed"),
    skipped = sum(status == "skipped")
  ) |>
  purrr::pwalk(\(type, succeeded, failed, skipped) {
    cli::cli_text(
      "{type}: {succeeded} succeeded, {failed} failed, {skipped} skipped"
    )
  })

if (length(warning_messages)) {
  cli::cli_h2("Warnings ({length(warning_messages)} total)")
  purrr::walk(unique(warning_messages), \(w) cli::cli_text("{w}"))
}

outputs |>
  filter(status != "succeeded") |>
  purrr::pwalk(\(type, name, status, error) {
    cli::cli_alert_danger("{name} ({type}, {status}): {error}")
  })

if (any(outputs$status != "succeeded")) {
  cli::cli_abort("Some requested outputs were not generated.")
}
