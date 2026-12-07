# Load the pipeline's packages and functions, as run_pipeline.R does.
suppressPackageStartupMessages({
  library(xml2); library(rvest); library(dplyr); library(purrr); library(glue); library(stringr)
  library(lubridate); library(tidyr); library(readr); library(tsibble); library(feasts); library(fabletools)
})
for (f in sort(list.files(file.path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE))) source(f)
