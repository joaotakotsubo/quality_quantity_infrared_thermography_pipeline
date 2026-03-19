cran_pkgs <- c(
  "data.table",
  "dplyr",
  "readr",
  "stringr",
  "tidyr",
  "purrr",
  "tibble",
  "ggplot2",
  "igraph",
  "Matrix",
  "openxlsx",
  "writexl",
  "readxl",
  "janitor",
  "countrycode",
  "forcats"
)

to_install <- cran_pkgs[!cran_pkgs %in% installed.packages()[, "Package"]]
if (length(to_install)) install.packages(to_install, dependencies = TRUE)

message("Package installation step completed.")
