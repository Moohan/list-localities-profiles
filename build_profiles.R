source("helper_scripts/global_script.R")

output_dir <- fs::path(lp_path, "Profiles Output")
hscp_list <- c("West Lothian", "Angus")
create_sdc <- FALSE
create_data_workbook <- FALSE

outcome <- build_profiles(
  hscps = hscp_list,
  output_dir = output_dir,
  create_sdc = create_sdc,
  create_data_workbook = create_data_workbook
)

report_build_outcome(outcome)
