# Called by Setup.bat. Installs only packages this repository actually uses.
# Explicitly supports a user library, avoiding administrator privileges.
options(repos = c(CRAN = "https://cloud.r-project.org"))
packages <- c("yaml", "readxl", "writexl", "ggplot2", "flextable", "officer", "gridExtra", "svglite", "openxlsx")

# Windows often defaults to a system R library that ordinary users cannot write.
user_library <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(user_library)) {
  user_library <- strsplit(user_library, .Platform$path.sep, fixed = TRUE)[[1L]][1L]
  user_library <- path.expand(user_library)
}
if (!nzchar(user_library)) {
  ver <- paste0(R.version$major, ".", strsplit(R.version$minor, "\\.")[[1L]][1L])
  base <- Sys.getenv("LOCALAPPDATA", unset = file.path(path.expand("~"), "AppData", "Local"))
  user_library <- file.path(base, "R", "win-library", ver)
}
if (!dir.exists(user_library)) {
  dir.create(user_library, recursive = TRUE, showWarnings = FALSE)
}
if (!dir.exists(user_library)) stop("Cannot create the personal R package library: ", user_library)
.libPaths(c(user_library, .libPaths()))
cat("R version: ", R.version.string, "\n", sep = "")
cat("Package library: ", user_library, "\n", sep = "")

missing <- packages[!vapply(packages, requireNamespace, logical(1L), quietly = TRUE)]
if (length(missing)) {
  cat("Installing missing packages: ", paste(missing, collapse = ", "), "\n", sep = "")
  tryCatch(
    install.packages(missing, lib = user_library, dependencies = NA, quiet = FALSE),
    error = function(e) stop("Package installation failed: ", conditionMessage(e))
  )
} else {
  cat("All required packages are already available; nothing to install.\n")
}

still_missing <- packages[!vapply(packages, requireNamespace, logical(1L), quietly = TRUE)]
if (length(still_missing)) stop("These packages are still missing: ", paste(still_missing, collapse = ", "))
cat("All BART R packages are installed and loadable.\n")
