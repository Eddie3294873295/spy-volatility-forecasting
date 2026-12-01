# Run once from the extracted project root with Rscript setup.R.
library_dir <- file.path("renv", "library", R.version$platform, as.character(getRversion()))
dir.create(library_dir, recursive = TRUE, showWarnings = FALSE)
library_dir <- normalizePath(library_dir)
.libPaths(c(library_dir, .libPaths()))
options(repos = c(CRAN = "https://cloud.r-project.org"))
if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv", lib = library_dir)
}
renv::restore(library = library_dir, lockfile = "renv.lock", prompt = FALSE)
