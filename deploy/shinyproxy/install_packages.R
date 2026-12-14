# Install the R packages used by the Living SEB app inside the Docker image.
#
# Versions mirror the maintainer's local library used for the shinyapps.io
# release: most packages come from a Posit Package Manager (PPM) snapshot taken
# in mid-2025; metaSEM >= 2.0 and lavaan >= 0.7-3 (required by
# masem_require_versions()) come from a later snapshot. Both dates are build
# arguments, so a new image can be pinned to newer packages deliberately.
# pak also installs the Ubuntu system libraries the binaries need.

base_snapshot <- Sys.getenv("CRAN_BASE_DATE", "2025-08-22")
masem_snapshot <- Sys.getenv("CRAN_MASEM_DATE", "2026-11-20")
ppm <- function(date) sprintf("https://p3m.dev/cran/__linux__/noble/%s", date)

app_packages <- c(
  "shiny", "bslib", "htmltools", "shinyjs", "shinycssloaders", "DT",
  "tidyverse", "dplyr", "tidyr", "stringr", "ggplot2", "readxl",
  "metafor", "OpenMx", "RefManageR", "corrplot", "stringdist",
  "rmarkdown", "knitr", "bookdown", "zip"
)

options(repos = c(CRAN = ppm(base_snapshot)))
install.packages("pak")
pak::pkg_install(app_packages, upgrade = FALSE)

# MASEM packages from the later snapshot; installed dependencies are kept
# unless these versions require newer ones.
options(repos = c(CRAN = ppm(masem_snapshot)))
pak::pkg_install(c("lavaan", "metaSEM"), upgrade = FALSE)

# Fail the build early if the app's version requirements are not met.
minimum <- c(metaSEM = "2.0", lavaan = "0.7-3")
for (package in c(app_packages, names(minimum))) {
  if (!requireNamespace(package, quietly = TRUE)) stop("Package not installed: ", package)
}
for (package in names(minimum)) {
  if (packageVersion(package) < minimum[[package]]) {
    stop(package, " ", packageVersion(package), " is older than ", minimum[[package]])
  }
}

pak::cache_clean()
installed <- installed.packages()[, "Version"]
print(installed[c(app_packages, names(minimum))])
