# Run from the tool repository after rebuilding the workshop data.
args <- commandArgs(trailingOnly = TRUE)
workshop <- if (length(args)) args[[1]] else "../bioeconomy-workshop"
sources <- file.path(workshop, c(
  "data/bd/arg_scn.rds", "data/config/arg_lookups.xlsx", "scripts/english-labels.R"
))
destinations <- c("data/arg_scn.rds", "data/arg_lookups.xlsx", "R/00-english-labels.R")

if (!all(file.exists(sources))) {
  stop("Missing workshop files: ", paste(sources[!file.exists(sources)], collapse = ", "), call. = FALSE)
}
if (!all(file.copy(sources, destinations, overwrite = TRUE))) {
  stop("Could not refresh all tool files.", call. = FALSE)
}
message("Updated the SUT data, lookup workbook, and English display terms.")
