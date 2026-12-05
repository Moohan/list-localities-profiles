##### LOCALITY PROFILES MASTER DOC RENDER CODE #####

library(openxlsx)

rm(list = ls())


# Set file path
lp_path <- "/conf/LIST_analytics/West Hub/02 - Scaled Up Work/RMarkdown/Locality Profiles/"

# Source in functions code
source("Master RMarkdown Document & Render Code/Global Script.R")
lookup <- read_in_localities()
# Specify HSCP(s) ----
# use `unique(lookup$hscp2019name)` for all
# hscp_list <- unique(lookup$hscp2019name)
hscp_list <- "Angus"

# NOTE - This checks that it exactly matches the lookup
stopifnot(all(hscp_list %in% unique(lookup$hscp2019name)))

# Loop over HSCP ----
# 'looping' over one HSCP is fine.
for (HSCP in hscp_list) {
  loop_env <- c(ls(), "loop_env")

  # demographics
  source("Demographics/1. Demographics - Population.R")
  population_estimates <- pops |>
    filter(hscp2019name == HSCP, hscp_locality == "Partnership Total")
  source("Demographics/2. Demographics - SIMD.R")
  # lifestyle & risk factors
  source("Lifestyle & Risk Factors/2. Lifestyle & Risk Factors Outputs.R")

  # unscheduled care
  source("Unscheduled Care/2. Unscheduled Care outputs.R")

  # general health
  source("Population Health/3. Population Health Outputs.R")

  # housing
  source("Households/Households Code.R")

  # services
  source("Services/2. Services data manipulation & table.R")

  # Define data frames and their corresponding sheet names
  df <- list(
    "Population_Estimates" = population_estimates,
    "Population_Projections" = pop_proj_dat,
    "SIMD_HSCP_2022" = simd_perc_breakdown,
    "SIMD_Domains_2016" = simd2016_dom,
    "SIMD_Domains_2022" = simd2020_dom,
    "Care_Home" = markers_care_home,
    "Emergency_Dep" = markers_emergency_dep,
    "GP" = markers_gp,
    "Minor_Injuries_Unit" = markers_miu,
    "Housing_Data" = house_dat1,
    "Housing_Council_Tax_Band" = house_dat2,
    "Life_Expectancy" = filter(
      life_exp,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Deaths_Aged_15_44" = filter(
      deaths_15_44,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Long_Term_Conditions" = filter(ltc, hscp2019name == HSCP),
    "Cancer_Registrations" = filter(
      cancer_reg,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Early_Deaths_Cancer" = filter(
      early_deaths_cancer,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Asthma_Hospitalisations" = filter(
      asthma_hosp,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "CHD_Hospitalisations" = filter(
      chd_hosp,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "COPD_Hospitalisations" = filter(
      copd_hosp,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "MH_Prescriptions" = filter(
      adp_presc,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Alcohol_Admissions" = filter(
      alcohol_hosp,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Alcohol_Deaths" = filter(
      alcohol_deaths,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Drug_Admissions" = filter(
      drug_hosp,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Bowel_Screening" = filter(
      bowel_screening,
      area_name == HSCP,
      area_type == "HSCP"
    ),
    "Emergency_Admissions" = filter(
      emergency_adm_areas,
      location == HSCP,
      area_type == "HSCP"
    ),
    "Emergency_Admissions_Age" = emergency_adm_age,
    "Unscheduled_Bed_Days" = filter(
      bed_days_areas,
      location == HSCP,
      area_type == "HSCP"
    ),
    "Unscheduled_Bed_Days_Age" = bed_days_age,
    "AE_attendances" = filter(
      ae_att_areas,
      location == HSCP,
      area_type == "HSCP"
    ),
    "AE_attendances_Age" = ae_att_age,
    "Readmissions" = filter(
      readmissions_areas,
      location == HSCP,
      area_type == "HSCP"
    ),
    "Readmissions_Age" = readmissions_age,
    "Delayed_Discharge" = filter(
      delayed_disch_areas,
      location == HSCP,
      area_type == "HSCP"
    ),
    "Fall_Admissions" = filter(
      falls_areas,
      location == HSCP,
      area_type == "HSCP"
    ), # Need to add Scotland & HB to this
    "Preventable_admission_PPA" = filter(
      ppa_areas,
      location == HSCP,
      area_type == "HSCP"
    ), # Need to add Scotland & HB to this
    "psych_admissions" = filter(
      psych_hosp,
      area_name == HSCP,
      area_type == "HSCP"
    ), # Need to add Scotland & HB to this
    "MH_bed_days" = filter(
      bed_days_mh_areas,
      location == HSCP,
      area_type == "HSCP"
    ),
    "bed_days_mh_age" = bed_days_mh_age
  )

  excel_output <- map(df, \(output) mutate(output, HSCP = .env$HSCP))

  wb <- createWorkbook()

  excel_names <- names(df)

  # Loop over each combined dataframe
  for (i in seq_along(excel_output)) {
    # Get the current combined dataframe
    output <- excel_output[[i]]

    # Get the dataframe name
    dataframe_name <- excel_names[[i]]

    # Create a new sheet with the dataframe name as the sheet name
    addWorksheet(wb, sheetName = dataframe_name)

    # Write the combined dataframe to the current sheet
    writeData(wb, sheet = dataframe_name, x = output)

    setColWidths(
      wb,
      sheet = dataframe_name,
      cols = seq_len(ncol(output)),
      widths = "auto"
    )
  }

  index_data <- data.frame(Sheet_name = excel_names)

  addWorksheet(wb, sheetName = "Index")

  writeData(wb, sheet = "Index", x = index_data)

  # Save the workbook to a file
  output_dir <- path(
    lp_path,
    "Master RMarkdown Document & Render Code",
    "Output",
    "background data"
  )
  dir_create(output_dir, recurse = TRUE)
  saveWorkbook(
    wb,
    path(
      output_dir,
      paste0(gsub("[/\\\\]", "-", HSCP), " - HSCP Profile data.xlsx")
    ),
    overwrite = TRUE
  )
  rm(list = setdiff(ls(), loop_env))
  # Force garbage collection to free up memory
  gc()
}
