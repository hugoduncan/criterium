# Install R packages, and fail if one of them does not load.
#
# install.packages gives only a warning when a package does not build, thus
# its exit status is not sufficient.
#
# Usage: Rscript scripts/install-r-packages.R repository package ...

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) {
  stop("Usage: Rscript install-r-packages.R repository package ...")
}
repository <- args[1]
packages <- args[-1]

install.packages(packages, repos = repository)

# requireNamespace prints why a package does not load.
loads <- vapply(packages, requireNamespace, logical(1))
if (!all(loads)) {
  stop("R packages not installed: ", paste(packages[!loads], collapse = ", "))
}
