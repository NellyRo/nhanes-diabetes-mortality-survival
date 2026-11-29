# Download NHANES 1999-2018 and the NCHS public-use Linked Mortality Files, then verify
# every file against the SHA-256 manifest.
#
# Sources
#   * NHANES continuous survey, 10 two-year cycles 1999-2000 ... 2017-2018 (CDC/NCHS,
#     public domain): https://wwwn.cdc.gov/nchs/nhanes/
#     Components per cycle: DEMO (demographics, survey design), GHB (glycohaemoglobin,
#     called LAB10 / L10 in 1999-2004), DIQ (diabetes questionnaire), BMX (body
#     measures), SMQ (smoking), MCQ (medical conditions), BPQ (blood pressure questionnaire).
#   * NCHS public-use Linked Mortality Files, follow-up through 31 December 2019:
#     https://ftp.cdc.gov/pub/Health_Statistics/NCHS/datalinkage/linked_mortality/
#
# Reproducibility
#   reports/data_manifest.json (tracked in Git) pins the SHA-256 of every file. A normal run
#   downloads anything missing and verifies everything. If NCHS re-releases a file and its
#   hash changes, the script stops and lists the changes; `--accept-new-version` re-pins.
#
# Usage:
#   Rscript R/download_data.R
#   Rscript R/download_data.R --accept-new-version

suppressPackageStartupMessages({
  library(jsonlite)
  library(digest)
})

args <- commandArgs(trailingOnly = TRUE)
accept_new <- "--accept-new-version" %in% args

raw_dir <- file.path("data", "raw")
manifest_path <- file.path("reports", "data_manifest.json")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

cycles <- data.frame(
  start = seq(1999, 2017, by = 2),
  suffix = c("", "_B", "_C", "_D", "_E", "_F", "_G", "_H", "_I", "_J"),
  stringsAsFactors = FALSE
)
# Glycohaemoglobin file names changed in 2005-2006.
ghb_name <- function(i) c("LAB10", "L10_B", "L10_C")[i] %||% paste0("GHB", cycles$suffix[i])
`%||%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a

nhanes_base <- "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/%d/DataFiles/%s.xpt"
lmf_base <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/datalinkage/linked_mortality/%s"

files <- list()
for (i in seq_len(nrow(cycles))) {
  s <- cycles$suffix[i]
  y <- cycles$start[i]
  comps <- c(paste0("DEMO", s), ghb_name(i), paste0(c("DIQ", "BMX", "SMQ", "MCQ", "BPQ"), s))
  for (comp in comps) {
    files[[length(files) + 1]] <- list(name = paste0(comp, ".xpt"),
                                       url = sprintf(nhanes_base, y, comp))
  }
  lmf <- sprintf("NHANES_%d_%d_MORT_2019_PUBLIC.dat", y, y + 1)
  files[[length(files) + 1]] <- list(name = lmf, url = sprintf(lmf_base, lmf))
}

download_one <- function(f) {
  dest <- file.path(raw_dir, f$name)
  if (file.exists(dest) && file.size(dest) > 0) return(invisible(dest))
  tmp <- paste0(dest, ".part")
  for (attempt in 1:4) {
    ok <- tryCatch({
      utils::download.file(f$url, tmp, mode = "wb", quiet = TRUE)
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok && file.size(tmp) > 0) break
    Sys.sleep(2^attempt)
  }
  if (!ok) stop("Failed to download ", f$url)
  # Guard against a web page (e.g. a moved-file notice) being saved in place of the data.
  head_bytes <- readBin(tmp, "raw", 6)
  if (grepl("\\.xpt$", f$name) && rawToChar(head_bytes) != "HEADER") {
    stop(f$url, " did not return a SAS transport file")
  }
  file.rename(tmp, dest)
  message("downloaded ", f$name)
  invisible(dest)
}

invisible(lapply(files, download_one))

hashes <- vapply(files, function(f) digest(file.path(raw_dir, f$name), algo = "sha256", file = TRUE), "")
current <- setNames(lapply(seq_along(files), function(i) {
  list(url = files[[i]]$url, sha256 = hashes[[i]],
       bytes = unname(file.size(file.path(raw_dir, files[[i]]$name))))
}), vapply(files, `[[`, "", "name"))

if (file.exists(manifest_path)) {
  pinned <- fromJSON(manifest_path, simplifyVector = FALSE)$files
  changed <- names(current)[vapply(names(current), function(n) {
    is.null(pinned[[n]]) || !identical(pinned[[n]]$sha256, current[[n]]$sha256)
  }, TRUE)]
  if (length(changed) > 0 && !accept_new) {
    stop("SHA-256 differs from reports/data_manifest.json for: ", paste(changed, collapse = ", "),
         "\nRe-run with --accept-new-version to accept and re-pin these files.", call. = FALSE)
  }
  if (length(changed) == 0) {
    message("all ", length(current), " files match reports/data_manifest.json")
    quit(save = "no", status = 0)
  }
}

write_json(list(
  description = "SHA-256 pins for NHANES 1999-2018 component files and NCHS Linked Mortality Files (follow-up through 2019-12-31)",
  pinned_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  files = current
), manifest_path, auto_unbox = TRUE, pretty = TRUE)
message("pinned ", length(current), " files in ", manifest_path)
