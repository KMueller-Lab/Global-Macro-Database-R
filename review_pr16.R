# review_pr16.R
# Try out PR #16 ("Address CRAN review of 1.2.0 and bump to 2.0.0") by hand.
#
# How to run: in the R GUI, File > Source File... and pick this file,
# or type  source("review_pr16.R", echo = TRUE)  with the repo as working directory.
#
# It does not touch your normal R library: the PR version of the package and any
# missing dependencies are installed into a temporary folder that R deletes on exit.
#
# Two switches below. With both FALSE the script takes about 1 minute.

RUN_FULL_DOWNLOAD <- FALSE  # TRUE: time one gmd() call that downloads the full 43 MB dataset
RUN_CRAN_CHECK    <- FALSE  # TRUE: run R CMD check --as-cran, which also runs the \donttest
                            #       examples (many full downloads; can take 10+ minutes)

PR_TARBALL <- "https://api.github.com/repos/KMueller-Lab/Global-Macro-Database-R/tarball/refs/pull/16/head"
CRAN_REPO  <- "https://cloud.r-project.org"

section <- function(title) cat("\n", strrep("=", 70), "\n", title, "\n", strrep("=", 70), "\n", sep = "")
verdict <- function(ok, text) cat(if (ok) "[OK]    " else "[ISSUE] ", text, "\n", sep = "")

# ---------------------------------------------------------------------------
section("1. Download the PR source and install it into a temporary library")
# ---------------------------------------------------------------------------
work_dir <- file.path(tempdir(), "gmd_pr16")
tmp_lib  <- file.path(work_dir, "lib")
dir.create(tmp_lib, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(tmp_lib, .libPaths()))

tarball <- file.path(work_dir, "pr16.tar.gz")
download.file(PR_TARBALL, tarball, mode = "wb", quiet = TRUE)
untar(tarball, exdir = work_dir)
src_dir <- list.dirs(work_dir, recursive = FALSE)
src_dir <- src_dir[file.exists(file.path(src_dir, "DESCRIPTION"))][1]
cat("PR source unpacked in:", src_dir, "\n")

deps <- c("haven", "httr2", "readr")
need <- deps[!vapply(deps, requireNamespace, logical(1), quietly = TRUE)]
if (length(need)) {
  cat("Installing missing dependencies into the temporary library:", paste(need, collapse = ", "), "\n")
  install.packages(need, lib = tmp_lib, repos = CRAN_REPO, quiet = TRUE)
}
install.packages(src_dir, lib = tmp_lib, repos = NULL, type = "source", quiet = TRUE)
if ("package:globalmacrodata" %in% search()) detach("package:globalmacrodata", unload = TRUE)
library(globalmacrodata, lib.loc = tmp_lib)
cat("Loaded globalmacrodata", as.character(packageVersion("globalmacrodata", lib.loc = tmp_lib)),
    "from", tmp_lib, "\n")

# ---------------------------------------------------------------------------
section("2. DESCRIPTION: title, version, maintainer")
# ---------------------------------------------------------------------------
desc <- read.dcf(file.path(src_dir, "DESCRIPTION"))
cat("Title:     ", desc[, "Title"], "\n")
cat("Version:   ", desc[, "Version"], "\n")
cat("Maintainer:", maintainer("globalmacrodata"), "\n")
verdict(!grepl("R Package", desc[, "Title"]), "Title no longer says 'R Package' (CRAN request)")
cat("Check yourself: CRAN will send the confirmation link to the Maintainer email above.\n")

imports <- trimws(strsplit(desc[, "Imports"], ",")[[1]])
cat("Imports:   ", paste(imports, collapse = ", "), "\n")
verdict(!grepl("No dependencies beyond standard packages", desc[, "Description"]),
        "Description does not claim 'No dependencies beyond standard packages'")

# ---------------------------------------------------------------------------
section("3. The new example that runs without any download")
# ---------------------------------------------------------------------------
t <- system.time(gmd(print_option = "GMD"))
cat(sprintf("Took %.2f seconds\n", t[["elapsed"]]))

# ---------------------------------------------------------------------------
section("4. Light examples (small files, with offline fallbacks)")
# ---------------------------------------------------------------------------
timed <- function(label, expr) {
  t <- system.time(res <- tryCatch(expr, error = function(e) e))
  if (inherits(res, "error")) {
    cat(sprintf("%-30s ERROR after %.1f s: %s\n", label, t[["elapsed"]], conditionMessage(res)))
  } else {
    cat(sprintf("%-30s %.1f s\n", label, t[["elapsed"]]))
  }
  invisible(res)
}
v <- timed("get_available_versions()", get_available_versions())
print(head(v))
timed("get_current_version()", print(get_current_version()))
vars <- timed("gmd(vars = TRUE)", gmd(vars = TRUE))
iso  <- timed("gmd(iso = TRUE)", gmd(iso = TRUE))
if (is.data.frame(iso)) print(head(iso))
timed("gmd(cite = 'GMD')", gmd(cite = "GMD"))

# ---------------------------------------------------------------------------
section("5. How much the \\donttest examples download")
# ---------------------------------------------------------------------------
ex_file <- file.path(work_dir, "gmd-examples.R")
tools::Rd2ex(file.path(src_dir, "man", "gmd.Rd"), ex_file, commentDonttest = FALSE)
ex <- readLines(ex_file)
calls <- trimws(grep("gmd\\(", ex, value = TRUE))
calls <- calls[!grepl("^#", calls)]
full <- calls[!grepl("print_option|vars = TRUE|iso = TRUE|cite =|version = \"list\"|sources = \"list\"|sources = \"IMF_WEO\"|raw = TRUE", calls)]
cat("Example calls in gmd.Rd:\n"); cat(paste0("  ", calls), sep = "\n")
cat("\nCalls that download the full 43 MB dataset:\n"); cat(paste0("  ", full), sep = "\n")
cat(sprintf("\nThat is %d full downloads, about %d MB, every time CRAN runs the \\donttest examples.\n",
            length(full), 43L * length(full)))
verdict(length(full) <= 1, "At most one full-dataset download in the \\donttest examples")

if (RUN_FULL_DOWNLOAD) {
  df <- timed("gmd() full dataset", gmd())
  if (is.data.frame(df)) cat("Rows:", nrow(df), " Columns:", ncol(df), "\n")
} else {
  cat("(Set RUN_FULL_DOWNLOAD <- TRUE at the top to time one full download.)\n")
}

# ---------------------------------------------------------------------------
section("6. cran-comments.md: leftover text from 1.2.0")
# ---------------------------------------------------------------------------
cc <- readLines(file.path(src_dir, "cran-comments.md"), warn = FALSE)
stale <- grep("v1\\.2\\.0|R Package|Authors\\*\\*:", cc, value = TRUE)
cat(paste0("  ", stale), sep = "\n")
verdict(length(stale) == 0, "No outdated lines in cran-comments.md")

# ---------------------------------------------------------------------------
section("7. R CMD check --as-cran (optional)")
# ---------------------------------------------------------------------------
if (RUN_CRAN_CHECK) {
  r_bin <- file.path(R.home("bin"), "R")
  libs_env <- paste0("R_LIBS=", paste(.libPaths(), collapse = .Platform$path.sep))
  old_wd <- setwd(work_dir)
  cat("Building the package...\n")
  out <- system2(r_bin, c("CMD", "build", "--no-build-vignettes", shQuote(src_dir)),
                 stdout = TRUE, stderr = TRUE, env = libs_env)
  cat(out, sep = "\n")
  pkg_tar <- list.files(work_dir, pattern = "^globalmacrodata_.*\\.tar\\.gz$", full.names = TRUE)[1]
  cat("\nChecking", basename(pkg_tar), "(this runs the \\donttest examples)...\n")
  t <- system.time(
    out <- system2(r_bin, c("CMD", "check", "--as-cran", "--no-manual", shQuote(pkg_tar)),
                   stdout = TRUE, stderr = TRUE, env = c(libs_env, "_R_CHECK_CRAN_INCOMING_REMOTE_=false"))
  )
  cat(out, sep = "\n")
  cat(sprintf("\nR CMD check took %.1f minutes\n", t[["elapsed"]] / 60))
  setwd(old_wd)
} else {
  cat("(Set RUN_CRAN_CHECK <- TRUE at the top to run the full CRAN check.)\n")
}

section("Done")
cat("Everything was installed under", work_dir, "and is removed when you quit R.\n")
