source("Master RMarkdown Document & Render Code/Global Script.R")

output_dir <- fs::path(lp_path, "Profiles Output")
lookup <- read_in_localities()

hscp_list <- c("Orkney Islands")
create_sdc <- TRUE
create_data_workbook <- TRUE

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
  create_data_workbook = create_data_workbook
)

report_build_outcome(outcome)
