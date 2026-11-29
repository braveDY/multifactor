entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
root <- dirname(dirname(normalizePath(entry, mustWork = TRUE)))
library_path <- file.path(root, ".library")
dir.create(library_path, showWarnings = FALSE)
.libPaths(c(library_path, .libPaths()))
r_bin <- normalizePath(file.path(R.home(), "..", "..", "bin"), mustWork = FALSE)
if (dir.exists(r_bin)) Sys.setenv(PATH = paste(r_bin, Sys.getenv("PATH"), sep = .Platform$path.sep))
if (!nzchar(Sys.getenv("RENV_PATHS_ROOT"))) {
  Sys.setenv(RENV_PATHS_ROOT = file.path(root, ".cache", "renv"))
}
options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 300)
if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv", lib = library_path)
renv::restore(project = root, lockfile = file.path(root, "renv.lock"),
  library = library_path, prompt = FALSE, clean = FALSE)
