# imports.R

# Source project functions
source("R/prepare_data.R")
source("R/compute_effects.R")
source("R/model_diagnostics.R")
source("R/plots.R")
source("R/sensitivity/compare_bart_software.R")
source("R/sensitivity/cross_validation.R")
source("R/sensitivity/sens_unmeas_conf.R")
source("R/sensitivity/proxy_measurement.R")
source("R/sensitivity/proxy_models.R")

# Required packages
pkgs <- c(
  "tidyverse",
  "bartCause",
  "BART",
  "dbarts",
  "flexBART",
  "posterior",
  "yaml",
  "mice",
  "knitr",
  "officer",
  "flextable",
  "kableExtra",
  "patchwork",
  "cowplot",
  "grid",
  "iml",
  "ggbeeswarm"
)

missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0L) {
  stop(
    "Missing required packages: ",
    paste(missing_pkgs, collapse = ", "),
    ". Run renv::restore() from the study_1 directory."
  )
}

# Load packages quietly
suppressPackageStartupMessages({
  for (pkg in pkgs) {
    library(pkg, character.only = TRUE)
  }
})

invisible(TRUE)
