# internal constants -----------------------------------------------------

# Version record for corpus v1.1. tbmmR 0.1.0 defaults to this version.
# Override with `record=` or options(tbmmR.record = "...").
.tbmm_default_record <- "21529855"   # corpus v1.1

# Concept record id, used only by tbmm_latest_record().
.tbmm_concept_id <- "19713325"       # concept record (all versions)

.tbmm_files <- c(
  core_min = "tbmm_speeches_v1_1_floor_core_min.parquet",
  core     = "tbmm_speeches_v1_1_floor_core.parquet",
  linked   = "tbmm_speeches_v1_1_linked.parquet",
  base     = "tbmm_speeches_v1.parquet",
  manifest = "RELEASE_MANIFEST.csv",
  issues   = "known_issue_rows.csv",
  summary  = "release_summary.json",
  layers   = "match_layer_dictionary.csv",
  parties  = "party_crosswalk.csv"
)

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Cache directory used by tbmmR
#'
#' Files are cached under `tools::R_user_dir("tbmmR", "cache")`, in a
#' subdirectory named after the Zenodo record id, so different corpus
#' versions never overwrite each other. Override the root with
#' `options(tbmmR.cache = "/some/path")`.
#'
#' @param record Optional record id; if supplied, the version-specific
#'   subdirectory is returned (and created).
#' @return Path to the cache directory.
#' @export
tbmm_cache_dir <- function(record = NULL) {
  root <- getOption("tbmmR.cache", tools::R_user_dir("tbmmR", "cache"))
  dir <- if (is.null(record)) root else file.path(root, as.character(record))
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  dir
}

#' Clear the tbmmR cache
#'
#' @param record Optional record id; clears only that version's cache.
#' @param confirm Ask before deleting (default `TRUE` when interactive).
#' @return Invisibly `TRUE` if files were deleted, `FALSE` otherwise.
#' @export
tbmm_cache_clear <- function(record = NULL, confirm = interactive()) {
  dir <- tbmm_cache_dir(record)
  if (confirm) {
    ans <- readline(sprintf("Delete cached files in %s? [y/N] ", dir))
    if (!tolower(ans) %in% c("y", "yes")) return(invisible(FALSE))
  }
  unlink(file.path(dir, "*"), recursive = TRUE)
  invisible(TRUE)
}

#' Look up the most recent published Zenodo version
#'
#' Queries the Zenodo search API for all versions of the corpus concept
#' record and returns the newest record id. `tbmmR` does *not* call this
#' automatically: by default it uses a pinned version record so that a
#' script keeps returning the same data. Use this to check whether a newer
#' corpus version exists, then pass it explicitly via `record=`.
#'
#' @return Character record id of the most recent published version.
#' @examples
#' \dontrun{
#' newest <- tbmm_latest_record()
#' core <- tbmm_core(record = newest)
#' }
#' @export
tbmm_latest_record <- function() {
  # Ask the pinned record which concept it belongs to, then query that
  # concept for its newest version. Falls back to the hard-coded concept
  # id if the record lookup fails.
  concept <- tryCatch({
    r <- jsonlite::fromJSON(sprintf("https://zenodo.org/api/records/%s",
                                    .tbmm_default_record))
    as.character(r$conceptrecid %||% .tbmm_concept_id)
  }, error = function(e) .tbmm_concept_id)

  api <- paste0("https://zenodo.org/api/records",
                "?q=conceptrecid:", concept,
                "&all_versions=true&sort=mostrecent&size=1")
  resp <- tryCatch(jsonlite::fromJSON(api),
    error = function(e) stop("Could not reach the Zenodo API.\n",
                             conditionMessage(e), call. = FALSE))
  hits <- resp$hits$hits
  if (is.null(hits) || !NROW(hits))
    stop("No published version found for concept ", concept, ".",
         call. = FALSE)
  as.character(hits$id[[1]])
}

.tbmm_resolve_record <- function(record = NULL) {
  as.character(record %||% getOption("tbmmR.record", .tbmm_default_record))
}

# Zenodo API: record -> named vector of download URLs --------------------
.tbmm_record_files <- function(record) {
  api <- sprintf("https://zenodo.org/api/records/%s", record)
  resp <- tryCatch(jsonlite::fromJSON(api),
    error = function(e) stop(
      "Could not reach Zenodo (record ", record, "). ",
      "Check your connection, or pass a valid version record id.\n",
      conditionMessage(e), call. = FALSE))
  files <- resp$files
  if (is.null(files) || !NROW(files))
    stop("Zenodo record ", record, " lists no files.", call. = FALSE)
  # Zenodo has shipped both link shapes; prefer `content` when present.
  urls <- if ("content" %in% names(files$links)) files$links$content
          else files$links$self
  names(urls) <- files$key
  attr(urls, "record")  <- as.character(resp$id)
  attr(urls, "version") <- resp$metadata$version %||% NA_character_
  urls
}

.tbmm_sha256 <- function(path) digest::digest(file = path, algo = "sha256")

.tbmm_fetch <- function(url, dest, quiet = TRUE) {
  tmp <- tempfile(pattern = paste0(basename(dest), "-"),
                  tmpdir = dirname(dest))
  curl::curl_download(url, destfile = tmp, quiet = quiet, mode = "wb")
  tmp
}

.tbmm_manifest <- function(urls, dir) {
  key <- .tbmm_files[["manifest"]]
  if (!key %in% names(urls)) return(NULL)
  tmp <- .tbmm_fetch(urls[[key]], file.path(dir, key))
  on.exit(unlink(tmp), add = TRUE)
  man <- readr::read_csv(tmp, show_col_types = FALSE)
  file.copy(tmp, file.path(dir, key), overwrite = TRUE)
  man
}

# Manifest paths may be nested (e.g. "data/x.parquet"); match on basename.
.tbmm_manifest_sha <- function(man, key) {
  if (is.null(man) || !"file" %in% names(man)) return(NA_character_)
  hit <- man$sha256[basename(man$file) == key]
  if (length(hit) == 1) hit else NA_character_
}

#' Download corpus files from Zenodo (verified and cached)
#'
#' Downloads one or more release files, verifies each against the release
#' SHA-256 manifest, and stores them in a version-specific cache
#' directory. Files already cached with a matching checksum are not
#' re-downloaded. Downloads are written to a temporary file and moved into
#' place only after verification, so an interrupted transfer cannot leave a
#' corrupt file in the cache.
#'
#' @param files Character vector of short names: `"core_min"` (default;
#'   recommended analytical file, ~230 MB), `"core"` (~240 MB),
#'   `"linked"` (~1.1 GB), `"base"` (~1.9 GB), and the metadata files
#'   `"issues"`, `"summary"`, `"layers"`, `"parties"`.
#' @param record Zenodo *version* record id. Defaults to the corpus version
#'   this package release was built against; see [tbmm_latest_record()].
#' @param quiet Suppress progress messages.
#' @return (Invisibly) a named character vector of local file paths.
#' @examples
#' \dontrun{
#' paths <- tbmm_download(c("core_min", "issues"))
#' }
#' @export
tbmm_download <- function(files = "core_min", record = NULL, quiet = FALSE) {
  stopifnot(all(files %in% names(.tbmm_files)))
  rec <- .tbmm_resolve_record(record)
  if (grepl("^FILL", rec))
    stop("tbmmR: no Zenodo record configured. Set the corpus version with ",
         "options(tbmmR.record = \"<record id>\") or pass `record=`.",
         call. = FALSE)
  urls <- .tbmm_record_files(rec)
  dir  <- tbmm_cache_dir(rec)
  man  <- .tbmm_manifest(urls, dir)
  out  <- character(0)

  for (f in files) {
    key  <- .tbmm_files[[f]]
    dest <- file.path(dir, key)
    want <- .tbmm_manifest_sha(man, key)

    if (file.exists(dest) &&
        (is.na(want) ||
         identical(tolower(.tbmm_sha256(dest)), tolower(want)))) {
      if (!quiet) message("cached  : ", key)
      out[f] <- dest; next
    }
    if (!key %in% names(urls))
      stop("File not present in Zenodo record ", rec, ": ", key,
           "\nThe record may point to an older corpus version.",
           call. = FALSE)
    if (!quiet) message("download: ", key)
    tmp <- .tbmm_fetch(urls[[key]], dest, quiet = quiet)
    if (!is.na(want)) {
      got <- .tbmm_sha256(tmp)
      if (!identical(tolower(got), tolower(want))) {
        unlink(tmp)
        stop("Checksum mismatch for ", key,
             " - download corrupted or manifest out of sync.", call. = FALSE)
      }
      if (!quiet) message("verified: sha256 ok")
    } else if (!quiet) {
      message("note    : no manifest entry for ", key, "; not verified")
    }
    if (!file.rename(tmp, dest)) {
      file.copy(tmp, dest, overwrite = TRUE); unlink(tmp)
    }
    out[f] <- dest
  }
  invisible(out)
}
