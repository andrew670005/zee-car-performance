#!/usr/bin/env Rscript
# =============================================================================
# install_packages.R -- R 4.6.1 package setup for "ZEE Car Performance"
#
# Usage (from any directory; Rscript is NOT on PATH):
#   "D:/Program files/R/R-4.6.1/bin/Rscript.exe" --vanilla \
#       "D:/赵泽弘作业/ZEE Car Performance/setup/install_packages.R"
# Optional flags (after the script path):
#   --verify-only   skip installation; only run library() checks and rewrite
#                   setup/packages_lock.csv
#
# What this script does
#   1. Creates the R 4.6 user library
#      C:/Users/31150/AppData/Local/R/win-library/4.6 and puts it FIRST on
#      .libPaths() for this process (and for every worker it starts).
#   2. Installs the requested packages + all recursive CRAN dependencies as
#      Windows binaries from https://cloud.r-project.org.  Packages that are
#      already installed are skipped, so re-running the script is idempotent.
#      * TOPSIS: the CRAN package is named `topsis` (lower case); it is
#        installed under that name and mapped back in the lock CSV.
#      * ahp and MCDM are no longer on CRAN (archived); they are pure R
#        (NeedsCompilation: no) and are installed from their CRAN Archive
#        source tarballs, after their CRAN dependencies.  No Rtools needed.
#      * topsis and every other requested package come from the CRAN binary
#        index, so no source compilation is needed at all.
#   3. Verifies every requested package with library() and writes
#      setup/packages_lock.csv (UTF-8, no BOM):
#        package, requested_as, installed, version, loadable, source,
#        library, note
#      `source` is "binary" (CRAN Windows binary or R's preinstalled binary
#      recommended package), "source" (CRAN Archive tarball) or "none".
#
# Robustness
#   * options(timeout = 300): a stalled download fails after 300 s.
#   * Every download is retried once; a failure is recorded and the script
#     continues with the remaining packages.
#   * Every package installation runs in a child Rscript with a 300 s
#     timeout (system2(timeout=)); a package that hangs is killed, recorded
#     as failed and skipped.  Installations are ordered by dependencies so
#     a missing dependency is reported explicitly instead of crashing.
#   * Failures never abort the run; the verification table and the CSV are
#     always written.  Exit status is 0 only if every requested package is
#     installed and loadable.
#
# Files written
#   <this dir>/packages_lock.csv   (only workspace file written by this script)
#   C:/Users/31150/AppData/Local/R/win-library/4.6/<pkg>   (installed packages)
#   tempdir()                      (download cache, worker logs, worker script)
# =============================================================================

args_all <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args_all, value = TRUE)
SCRIPT_PATH <- if (length(file_arg)) {
  normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/", mustWork = FALSE)
} else {
  normalizePath(file.path(getwd(), "setup", "install_packages.R"), winslash = "/", mustWork = FALSE)
}
SETUP_DIR <- dirname(SCRIPT_PATH)
.args <- commandArgs(trailingOnly = TRUE)
VERIFY_ONLY <- "--verify-only" %in% .args
T0 <- Sys.time()

LIB <- "C:/Users/31150/AppData/Local/R/win-library/4.6"
CRAN <- "https://cloud.r-project.org"
PKG_TIMEOUT <- 300L
RSCRIPT <- file.path(R.home("bin"), "Rscript.exe")

if (!dir.exists(LIB)) dir.create(LIB, recursive = TRUE, showWarnings = FALSE)
# User library first; never duplicate it.
.libPaths(c(LIB, setdiff(.libPaths(), LIB)))
options(repos = c(CRAN = CRAN), timeout = PKG_TIMEOUT, warn = 1, stringsAsFactors = FALSE)

log_msg <- function(fmt, ...) {
  cat(sprintf(fmt, ...), "\n", sep = "")
  flush(stdout())
}

# ---------------------------------------------------------------------------
# Requested packages (order follows the task description; duplicates dropped)
# ---------------------------------------------------------------------------
REQUESTED <- c(
  # --- main list ---
  "tidyverse", "dplyr", "ggplot2", "knitr", "rmarkdown", "car", "factoextra",
  "FactoMineR", "corrplot", "effectsize", "psych", "mclust", "mice", "lmtest",
  "sandwich", "boot", "mgcv", "readxl", "openxlsx", "scales", "ggrepel",
  "patchwork", "viridis", "fmsb", "cluster", "DT",
  # --- additional list ---
  "MCDM", "TOPSIS", "ahp", "sensitivity", "bootstrap", "moments", "DescTools",
  "robustbase", "fpc", "clValid", "arules", "igraph", "ggalluvial", "ggpubr",
  "cowplot", "GGally", "ggcorrplot", "lavaan", "semTools",
  # --- ML grading module (07_ml_grade.R): RF + GBM + AUC DeLong CI ---
  "randomForest", "gbm", "pROC",
  # --- clustering module (05_clustering.R): DBSCAN ---
  "dbscan",
  # --- visualization module (08_viz.R): interactive widgets ---
  "plotly", "htmlwidgets", "ggiraph", "crosstalk"
)
stopifnot(!anyDuplicated(REQUESTED))
# CRAN name of TOPSIS is lower-case `topsis` (version 1.0, on CRAN).
PKG_ALIAS <- c(TOPSIS = "topsis")
ACTUAL <- unname(ifelse(REQUESTED %in% names(PKG_ALIAS), PKG_ALIAS[REQUESTED], REQUESTED))

# Archived on CRAN (not in the current binary index); both pure R.
ARCHIVE_URLS <- c(
  ahp  = "https://cran.r-project.org/src/contrib/Archive/ahp/ahp_0.2.12.tar.gz",
  MCDM = "https://cran.r-project.org/src/contrib/Archive/MCDM/MCDM_1.2.tar.gz"
)
# Their non-base Imports, so they are installed as binaries together with the
# rest of the dependency closure.
ARCHIVE_DEPS <- c("data.tree", "yaml", "formattable", "DiagrammeR", "RankAggreg")

REASONS <- new.env(parent = emptyenv())
set_reason <- function(pkg, msg) {
  msg <- gsub("[\r\n]+", " ", msg)
  msg <- gsub("\\s+", " ", msg)
  assign(pkg, msg, envir = REASONS)
}
get_reason <- function(pkg) {
  if (exists(pkg, envir = REASONS, inherits = FALSE)) get(pkg, envir = REASONS) else ""
}

# ---------------------------------------------------------------------------
# Child-process worker: install exactly one local .zip / .tar.gz into LIB and
# report whether the package directory appeared.  All timeouts are enforced
# by the parent via system2(timeout = 300).
# ---------------------------------------------------------------------------
WORKER <- file.path(tempdir(), "r_setup_worker.R")
writeLines(c(
  "args <- commandArgs(trailingOnly = TRUE)",
  "file <- args[[1]]; lib <- args[[2]]; type <- args[[3]]",
  ".libPaths(c(lib, .libPaths()))",
  "options(warn = 1, timeout = 300)",
  "entries <- tryCatch(if (type == 'binary') utils::unzip(file, list = TRUE)$Name else utils::untar(file, list = TRUE), error = function(e) character(0))",
  "desc <- entries[grepl('^[^/]+/DESCRIPTION$', entries)]",
  "pkg <- if (length(desc)) sub('/.*$', '', desc[[1]]) else NA_character_",
  "if (is.na(pkg)) { cat('WORKER: cannot determine package name from', file, '\\n'); quit(status = 2L) }",
  "cat('WORKER installing', pkg, 'from', basename(file), 'type =', type, '\\n')",
  "tryCatch(",
  "  utils::install.packages(file, lib = lib, repos = NULL, type = type, dependencies = FALSE, quiet = TRUE),",
  "  error = function(e) cat('WORKER ERROR:', conditionMessage(e), '\\n')",
  ")",
  "installed <- file.exists(file.path(lib, pkg, 'DESCRIPTION'))",
  "cat('WORKER result:', pkg, 'installed =', installed, '\\n')",
  "quit(status = if (installed) 0L else 1L)"
), WORKER, useBytes = TRUE)

LOGDIR <- file.path(tempdir(), "r_setup_logs")
dir.create(LOGDIR, recursive = TRUE, showWarnings = FALSE)
ZIPDIR <- file.path(tempdir(), "r_setup_zips")
dir.create(ZIPDIR, recursive = TRUE, showWarnings = FALSE)

version_in_lib <- function(pkg) {
  out <- tryCatch(as.character(utils::packageDescription(pkg, lib.loc = LIB)$Version),
                  error = function(e) NA_character_, warning = function(w) NA_character_)
  if (length(out) != 1L || is.na(out) || !nzchar(out)) "?" else out
}

install_local <- function(file, type, pkg, timeout = PKG_TIMEOUT) {
  logf <- file.path(LOGDIR, paste0(pkg, ".log"))
  if (file.exists(logf)) unlink(logf)
  t1 <- Sys.time()
  st <- tryCatch(
    system2(RSCRIPT,
            args = c("--vanilla", shQuote(WORKER), shQuote(file), shQuote(LIB), type),
            stdout = logf, stderr = logf, timeout = timeout),
    error = function(e) {
      cat("PARENT ERROR:", conditionMessage(e), "\n", file = logf, append = TRUE)
      99L
    },
    warning = function(w) {
      cat("PARENT WARNING:", conditionMessage(w), "\n", file = logf, append = TRUE)
      98L
    }
  )
  el <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
  ok <- file.exists(file.path(LIB, pkg, "DESCRIPTION"))
  msg <- ""
  if (!ok) {
    tail_txt <- if (file.exists(logf)) utils::tail(readLines(logf, warn = FALSE), 4) else character(0)
    tail_txt <- gsub("\\s+", " ", paste(tail_txt, collapse = " | "))
    if (el >= timeout - 2) {
      msg <- sprintf("timed out after %d s; skipped", timeout)
    } else {
      msg <- sprintf("install failed (exit %s): %s", st, tail_txt)
    }
    if (nchar(msg) > 400L) msg <- paste0(substr(msg, 1L, 400L), "...")
  }
  list(ok = ok, status = st, elapsed = el, msg = msg)
}

DL_METHOD <- if (capabilities("libcurl")) "libcurl" else "auto"

download_retry <- function(url, dest, tries = 2L) {
  for (k in seq_len(tries)) {
    if (file.exists(dest)) unlink(dest)
    ok <- tryCatch({
      utils::download.file(url, dest, mode = "wb", method = DL_METHOD, quiet = TRUE)
      file.exists(dest) && file.size(dest) > 0
    },
    error = function(e) {
      log_msg("    download error (try %d/%d) %s: %s", k, tries, basename(dest), conditionMessage(e))
      FALSE
    },
    warning = function(w) {
      log_msg("    download warning (try %d/%d) %s: %s", k, tries, basename(dest), conditionMessage(w))
      FALSE
    })
    if (isTRUE(ok)) return(TRUE)
    if (k < tries) Sys.sleep(2)
  }
  FALSE
}

# ===========================================================================
# 1. INSTALL (skipped entirely with --verify-only)
# ===========================================================================
if (!VERIFY_ONLY) {
  log_msg("=====================================================================")
  log_msg("R package setup  |  %s", R.version.string)
  log_msg("User library (first on .libPaths): %s", .libPaths()[[1]])
  log_msg("Repos: %s", CRAN)
  log_msg("Start: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  log_msg("=====================================================================")

  inst_now <- rownames(installed.packages())

  # --- CRAN binary index (one fetch; also gives the dependency metadata) ---
  ap <- NULL
  last_err <- ""
  for (attempt in 1:2) {
    ap <- tryCatch(
      available.packages(type = "binary", fields = c("Depends", "Imports", "LinkingTo",
                                                      "Suggests", "License", "NeedsCompilation",
                                                      "File", "Version", "Package")),
      error = function(e) { last_err <<- conditionMessage(e); NULL },
      warning = function(w) { last_err <<- conditionMessage(w); NULL }
    )
    if (!is.null(ap) && nrow(ap) > 0L) break
    log_msg("CRAN index attempt %d failed: %s", attempt, last_err)
    Sys.sleep(3)
  }
  if (is.null(ap) || nrow(ap) == 0L) {
    stop("Cannot fetch the CRAN binary package index; check network/proxy. Last error: ", last_err)
  }
  log_msg("CRAN binary index: %d packages (R %s)", nrow(ap), paste(R.version$major, R.version$minor, sep = "."))

  # --- what needs installing (requested + recursive dependencies) ---
  unavailable <- setdiff(ACTUAL, c(rownames(ap), names(ARCHIVE_URLS)))
  for (p in unavailable) set_reason(p, "not available in CRAN binary index and no archive URL configured")

  want_bin <- intersect(c(ACTUAL, ARCHIVE_DEPS), rownames(ap))
  deps_rec <- tools::package_dependencies(want_bin, db = ap,
                                          which = c("Depends", "Imports", "LinkingTo"),
                                          recursive = TRUE)
  bin_closure <- unique(c(want_bin, unlist(deps_rec, use.names = FALSE)))
  bin_closure <- intersect(bin_closure, rownames(ap))
  need <- setdiff(bin_closure, inst_now)
  missing_meta <- setdiff(unique(c(want_bin, unlist(deps_rec, use.names = FALSE))), c(inst_now, rownames(ap)))
  if (length(missing_meta)) log_msg("WARNING: not in binary index (skipped): %s", paste(missing_meta, collapse = ", "))

  log_msg("Requested: %d unique packages (%d already installed).", length(ACTUAL), sum(ACTUAL %in% inst_now))
  log_msg("CRAN binary closure: %d packages; to install now: %d (incl. dependencies).", length(bin_closure), length(need))

  if (length(need) == 0L) {
    log_msg("Nothing to install: all requested packages and their dependencies are already present.")
  } else {
    # --- download all needed binary zips (per-file 300 s timeout, 1 retry) ---
    to_dl <- intersect(need, rownames(ap))
    file_for <- function(pkg) {
      fn <- ap[pkg, "File"]
      if (is.na(fn) || !nzchar(fn)) fn <- paste0(pkg, "_", ap[pkg, "Version"], ".zip")
      file.path(ZIPDIR, fn)
    }
    dl_fail <- character(0)
    t_dl <- Sys.time()
    total_mb <- 0
    log_msg("Downloading %d binary packages ...", length(to_dl))
    for (i in seq_along(to_dl)) {
      pkg <- to_dl[[i]]
      dest <- file_for(pkg)
      url <- paste0(contrib.url(CRAN, type = "binary"), "/", basename(dest))
      if (!download_retry(url, dest)) {
        dl_fail <- c(dl_fail, pkg)
        set_reason(pkg, sprintf("download failed after 2 attempts (300 s timeout each): %s", url))
      } else {
        zip_ok <- tryCatch({
          z <- utils::unzip(dest, list = TRUE)
          is.data.frame(z) && nrow(z) > 0L
        }, error = function(e) FALSE, warning = function(w) FALSE)
        if (!isTRUE(zip_ok)) {
          dl_fail <- c(dl_fail, pkg)
          set_reason(pkg, sprintf("downloaded zip is invalid/corrupt: %s", basename(dest)))
        } else {
          total_mb <- total_mb + file.size(dest) / 1024^2
        }
      }
      if (i %% 10L == 0L || i == length(to_dl)) {
        log_msg("  downloaded %d/%d (%.1f MB, %.0f s)", i, length(to_dl), total_mb,
                as.numeric(difftime(Sys.time(), t_dl, units = "secs")))
      }
    }
    for (p in dl_fail) log_msg("DOWNLOAD FAILED: %s -- %s", p, get_reason(p))
    dl_ok <- setdiff(to_dl, dl_fail)
    log_msg("Download finished: %d ok, %d failed (%.0f s).", length(dl_ok), length(dl_fail),
            as.numeric(difftime(Sys.time(), t_dl, units = "secs")))

    # --- download archived source tarballs (ahp, MCDM) ---
    ARCHDIR <- file.path(ZIPDIR, "archive")
    dir.create(ARCHDIR, recursive = TRUE, showWarnings = FALSE)
    arch_path <- setNames(file.path(ARCHDIR, basename(ARCHIVE_URLS)), names(ARCHIVE_URLS))
    arch_ok <- setNames(logical(length(ARCHIVE_URLS)), names(ARCHIVE_URLS))
    for (p in names(ARCHIVE_URLS)) {
      if (p %in% inst_now) next
      dest <- arch_path[[p]]
      if (download_retry(ARCHIVE_URLS[[p]], dest)) {
        entries <- tryCatch(utils::untar(dest, list = TRUE), error = function(e) character(0))
        if (length(entries) > 0L) {
          arch_ok[[p]] <- TRUE
        } else {
          set_reason(p, "downloaded archive tarball is invalid/corrupt")
          log_msg("ARCHIVE DOWNLOAD INVALID: %s", p)
        }
      } else {
        set_reason(p, "archive tarball download failed after 2 attempts (300 s timeout each)")
        log_msg("ARCHIVE DOWNLOAD FAILED: %s", p)
      }
    }

    # --- install binaries in dependency order, one child R process per pkg ---
    deps_direct <- tools::package_dependencies(need, db = ap,
                                               which = c("Depends", "Imports", "LinkingTo"),
                                               recursive = FALSE)
    inst_set <- inst_now
    remaining <- dl_ok
    n_done <- 0L
    n_total <- length(dl_ok)
    n_ok <- 0L
    t_inst <- Sys.time()
    log_msg("Installing %d binary packages (300 s timeout per package) ...", n_total)
    while (length(remaining) > 0L) {
      ready <- remaining[vapply(remaining, function(p) {
        all(setdiff(deps_direct[[p]], "R") %in% inst_set)
      }, logical(1))]
      if (length(ready) == 0L) {
        for (p in remaining) {
          miss <- setdiff(setdiff(deps_direct[[p]], "R"), inst_set)
          msg <- sprintf("dependency not installed: %s", paste(miss, collapse = ", "))
          set_reason(p, msg)
          log_msg("BLOCKED %-16s %s", p, msg)
        }
        break
      }
      for (p in ready) {
        n_done <- n_done + 1L
        res <- install_local(file_for(p), "binary", p)
        if (res$ok) {
          inst_set <- union(inst_set, p)
          n_ok <- n_ok + 1L
          log_msg("[%3d/%3d] %-16s OK   %-8s (%.1f s, binary)", n_done, n_total, p,
                  version_in_lib(p), res$elapsed)
        } else {
          set_reason(p, res$msg)
          log_msg("[%3d/%3d] %-16s FAIL (%.1f s) %s", n_done, n_total, p, res$elapsed, res$msg)
        }
      }
      remaining <- setdiff(remaining, ready)
    }
    log_msg("Binary install phase: %d ok, %d failed, %d blocked (%.0f s).", n_ok,
            n_total - n_ok - length(remaining), length(remaining),
            as.numeric(difftime(Sys.time(), t_inst, units = "secs")))

    # --- install archived pure-R source packages (ahp, MCDM) ---
    arch_deps <- list(ahp = c("data.tree", "yaml", "formattable", "DiagrammeR"),
                      MCDM = c("RankAggreg"))
    for (p in names(ARCHIVE_URLS)) {
      if (p %in% inst_now) next
      if (!isTRUE(arch_ok[[p]])) next
      miss <- setdiff(arch_deps[[p]], inst_set)
      if (length(miss) > 0L) {
        msg <- sprintf("dependency not installed: %s", paste(miss, collapse = ", "))
        set_reason(p, msg)
        log_msg("ARCHIVE %-10s SKIP %s", p, msg)
        next
      }
      res <- install_local(arch_path[[p]], "source", p)
      if (res$ok) {
        inst_set <- union(inst_set, p)
        log_msg("ARCHIVE %-10s OK   %-8s (%.1f s, source tarball, pure R)", p, version_in_lib(p), res$elapsed)
      } else {
        set_reason(p, res$msg)
        log_msg("ARCHIVE %-10s FAIL (%.1f s) %s", p, res$elapsed, res$msg)
      }
    }
  }
}

# ===========================================================================
# 2. VERIFY: library() load test for every requested package + lock CSV
# ===========================================================================
log_msg("")
log_msg("=== Verification: library() load test (%d requested packages) ===", length(ACTUAL))

installed_pkgs <- rownames(installed.packages())
lock <- data.frame(
  package = ACTUAL,
  requested_as = REQUESTED,
  installed = NA,
  version = NA_character_,
  loadable = NA,
  source = NA_character_,
  library = NA_character_,
  note = "",
  stringsAsFactors = FALSE
)

norm_lib <- normalizePath(LIB, winslash = "/", mustWork = FALSE)
ALL_WARNINGS <- list()

for (i in seq_along(ACTUAL)) {
  pkg <- ACTUAL[[i]]
  is_installed <- pkg %in% installed_pkgs
  lock$installed[[i]] <- is_installed

  if (!is_installed) {
    lock$version[[i]] <- NA_character_
    lock$loadable[[i]] <- FALSE
    lock$source[[i]] <- "none"
    lock$library[[i]] <- "none"
    reason <- get_reason(pkg)
    lock$note[[i]] <- if (nzchar(reason)) reason else "not installed (no reason recorded)"
    next
  }

  lock$version[[i]] <- tryCatch(as.character(utils::packageVersion(pkg)),
                                error = function(e) NA_character_)

  err <- ""
  warns <- character(0)
  ok <- tryCatch({
    withCallingHandlers(
      suppressPackageStartupMessages(
        library(pkg, character.only = TRUE, quietly = TRUE, warn.conflicts = FALSE)
      ),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    TRUE
  }, error = function(e) {
    err <<- gsub("[\r\n]+", " ", conditionMessage(e))
    FALSE
  })
  lock$loadable[[i]] <- ok
  if (length(warns) > 0L) ALL_WARNINGS[[pkg]] <- unique(warns)

  pkg_path <- tryCatch(find.package(pkg, quiet = TRUE), error = function(e) NA_character_)
  in_user <- !is.na(pkg_path) && startsWith(normalizePath(pkg_path, winslash = "/", mustWork = FALSE), norm_lib)
  lock$library[[i]] <- if (in_user) "user" else "system"

  # NB: packageDescription()'s lib.loc is a *library root*, not the package dir.
  desc <- tryCatch(
    utils::packageDescription(pkg, lib.loc = if (is.na(pkg_path)) NULL else dirname(pkg_path)),
    error = function(e) NULL, warning = function(w) NULL
  )
  built <- if (is.null(desc) || length(desc) == 0L) NA_character_ else desc$Built
  if (pkg %in% names(ARCHIVE_URLS)) {
    src <- "source"
    note <- "archived on CRAN (not in current index); installed from CRAN Archive source tarball (pure R, no compilation)"
  } else if (in_user) {
    src <- if (!is.na(built) && grepl("windows", built, ignore.case = TRUE)) "binary" else "source"
    note <- if (identical(src, "binary")) "CRAN Windows binary" else "installed from source"
  } else {
    src <- "binary"
    note <- "preinstalled in R system library; not reinstalled"
  }
  lock$source[[i]] <- src

  if (pkg == "topsis") {
    note <- paste0(note, "; requested as TOPSIS: the CRAN package name is lower-case 'topsis'")
  }
  # CRAN's current R 4.6 binary repository is partly built under R 4.6.2, while
  # the local R is 4.6.1: loading still works, but R prints a version warning.
  built_vers <- unique(sub(".*built under R version ([0-9.]+).*", "\\1",
                           warns[grepl("built under R version", warns)]))
  if (length(built_vers) > 0L && in_user && src == "binary") {
    note <- paste0(note, "; built under R ", paste(built_vers, collapse = "/"),
                   " (newer patch), so library() emits a benign version warning on R ",
                   as.character(getRversion()))
  }
  reason <- get_reason(pkg)
  if (nzchar(reason)) note <- paste0(note, "; install note: ", reason)
  if (!ok) note <- paste0(note, "; LOAD ERROR: ", err)
  lock$note[[i]] <- note
}

# --- console table ---
for (i in seq_len(nrow(lock))) {
  log_msg("%-16s %-9s loadable=%-5s source=%-6s %s", lock$package[[i]],
          ifelse(is.na(lock$version[[i]]), "-", lock$version[[i]]),
          lock$loadable[[i]], lock$source[[i]], lock$note[[i]])
}

# --- lock CSV (UTF-8, no BOM; write.csv + fileEncoding does not add a BOM) ---
lock_file <- file.path(SETUP_DIR, "packages_lock.csv")
utils::write.csv(lock, file = lock_file, row.names = FALSE, na = "", quote = TRUE, fileEncoding = "UTF-8")
log_msg("")
log_msg("Wrote: %s", lock_file)

# --- summary ---
n_req <- nrow(lock)
n_inst <- sum(lock$installed)
n_load <- sum(lock$loadable)
bad <- lock[!lock$loadable, c("package", "installed", "version", "note"), drop = FALSE]
elapsed <- as.numeric(difftime(Sys.time(), T0, units = "secs"))

log_msg("=====================================================================")
log_msg("SUMMARY  %s", R.version.string)
log_msg("  requested: %d | installed: %d | loadable: %d | not loadable: %d", n_req, n_inst, n_load, n_req - n_load)
if (nrow(bad) > 0L) {
  log_msg("  NOT LOADABLE:")
  for (i in seq_len(nrow(bad))) {
    log_msg("    - %-14s installed=%-5s %s", bad$package[[i]], bad$installed[[i]], bad$note[[i]])
  }
} else {
  log_msg("  All %d requested packages loaded successfully via library().", n_req)
}
log_msg("  source: binary=%d, source=%d, none=%d",
        sum(lock$source == "binary"), sum(lock$source == "source"), sum(lock$source == "none"))
if (length(ALL_WARNINGS) > 0L) {
  all_w <- unlist(ALL_WARNINGS, use.names = FALSE)
  n_built_warn <- sum(vapply(ALL_WARNINGS, function(w) any(grepl("built under R version", w)), logical(1)))
  log_msg("  load warnings: %d package(s) emitted 'built under R version' warnings (CRAN binary built under R 4.6.2 on local R 4.6.1); all loaded OK",
          n_built_warn)
  other <- unique(all_w[!grepl("built under R version", all_w)])
  if (length(other) > 0L) {
    log_msg("  other load warnings (%d unique):", length(other))
    for (w in utils::head(other, 10L)) log_msg("    - %s", w)
  }
}
log_msg("  total elapsed: %.0f s (%.1f min)", elapsed, elapsed / 60)
log_msg("  Rtools/make: %s", if (nzchar(Sys.which("make"))) Sys.which("make") else "not installed")
log_msg("  source compilation: %s", if (any(lock$source == "source")) "archived ahp/MCDM installed from pure-R tarballs (NeedsCompilation: no; no compiler used)" else "none")
log_msg("=====================================================================")

quit(status = if (n_load == n_req) 0L else 1L, save = "no")
