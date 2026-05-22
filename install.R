# install.R
# This script installs all required dependencies for the diamond analysis portfolio.

# Define the required packages
required_packages <- c(
  "tidyverse",
  "ggplot2",
  "dplyr",
  "rmarkdown",
  "knitr"
)

# Install any missing packages
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages) > 0) {
  cat("Installing missing packages: ", paste(new_packages, collapse=", "), "\n")
  install.packages(new_packages, repos="https://cloud.r-project.org/")
} else {
  cat("All required packages are already installed.\n")
}
