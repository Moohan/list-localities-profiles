source("Master RMarkdown Document & Render Code/Global Script.R")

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

outcome <- build_profiles(
  localities = localities,
  output_dir = output_dir,
  create_sdc = create_sdc,
  create_data_workbook = create_data_workbook,
  progress = function(event) {
    if (event$type != "locality_profile") {
      message(sprintf("%s (%s): %s", event$hscp, event$type, event$status))
    } else if (event$status %in% c("succeeded", "failed")) {
      message(sprintf(
        "[%d/%d] %s: %s",
        event$position,
        event$total,
        event$locality,
        event$status
      ))
    }
  }
)

# Report all outcomes and diagnostics together, without truncating errors.
local({
  cat("\nBuild outcome\n")
  cat(sprintf(
    "Word profiles: %d succeeded, %d failed.\n",
    outcome$succeeded,
    outcome$failed
  ))
  print(
    select(outcome$results, -error, -warnings),
    n = Inf,
    width = Inf
  )

  if (create_sdc || create_data_workbook) {
    cat(sprintf(
      "\nHSCP workbooks: %d succeeded, %d failed, %d skipped.\n",
      sum(outcome$workbook_results$status == "succeeded"),
      outcome$workbook_failed,
      outcome$workbook_skipped
    ))
    print(
      select(outcome$workbook_results, -error, -warnings),
      n = Inf,
      width = Inf
    )
  }

  diagnostics <- bind_rows(
    outcome$results |>
      transmute(
        output = paste(locality, "(Word profile / locality processing)"),
        error,
        warnings
      ),
    outcome$workbook_results |>
      transmute(
        output = paste(hscp, paste0("(", type, ")")),
        error,
        warnings
      )
  )

  purrr::pwalk(diagnostics, function(output, error, warnings) {
    if (!is.na(error) || length(warnings) > 0L) {
      cat("\n", output, ":\n", sep = "")
      if (!is.na(error)) {
        cat("  Error: ", error, "\n", sep = "")
      }
      if (length(warnings) > 0L) {
        cat(paste0("  Warning: ", warnings, "\n"), sep = "")
      }
    }
  })
})
