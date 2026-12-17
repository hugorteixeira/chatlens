args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 2L)
source <- normalizePath(args[1], mustWork = TRUE)
library <- args[2]
dir.create(library, recursive = TRUE, showWarnings = FALSE)
library <- normalizePath(library)
.libPaths(c(library, .libPaths()))
has_source <- length(args) >= 3L && nzchar(args[3])
if (!dir.exists(file.path(library, "genflow")) && has_source) {
  dependencies <- trimws(strsplit(read.dcf(file.path(args[3], "DESCRIPTION"))[1, "Imports"], ",")[[1]])
  missing <- dependencies[!vapply(dependencies, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) install.packages(missing, lib = library, repos = "https://cloud.r-project.org")
  install.packages(args[3], repos = NULL, type = "source", lib = library)
}
if (!requireNamespace("genflow", quietly = TRUE) ||
    !all(c("gen_model_choices", "gen_capabilities", "gen_credentials", "gen_update_models") %in%
      getNamespaceExports("genflow"))) {
  stop("A compatible Genflow is required (tested with 0.0.54). Set GENFLOW_BUILD_SOURCE for a fresh install or stage a new runtime in Bibliotecas. See saas/README.md")
}
extra <- c("testthat", "base64enc")
missing <- extra[!vapply(extra, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, lib = library, repos = "https://cloud.r-project.org")
db <- installed.packages()
deps <- unique(c("genflow", "testthat", "base64enc", unlist(tools::package_dependencies(c("genflow", "testthat"), db = db, recursive = TRUE))))
for (pkg in deps) {
  if (is.na(db[pkg, "Priority"]) && !dir.exists(file.path(library, pkg))) {
    if (!file.copy(find.package(pkg), library, recursive = TRUE)) stop("Cannot pin dependency: ", pkg)
  }
}
# Setup is idempotent and never overwrites a registered motor. Use releases for updates.
if (!dir.exists(file.path(library, "chatlens"))) {
  install.packages(source, repos = NULL, type = "source", lib = library)
}
cat("Private R library ready:", library, "\n")
