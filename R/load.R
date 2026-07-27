# Loading ----------------------------------------------------------------

#' Load a corpus file
#'
#' Loads a (cached, verified) corpus file. With `lazy = TRUE` (default for
#' the parquet files) an Arrow Dataset is returned: it supports dplyr verbs
#' without reading the file into memory — recommended for `linked`/`base`.
#'
#' @param file One of `"core_min"` (default), `"core"`, `"linked"`, `"base"`.
#' @param lazy Return an Arrow Dataset (`TRUE`) or a tibble (`FALSE`).
#' @param record Optional Zenodo version record id (see [tbmm_download()]).
#' @return An Arrow Dataset when `lazy = TRUE`, otherwise a tibble.
#' @examples
#' \dontrun{
#' linked <- tbmm_load("linked")            # lazy, memory-efficient
#' core <- tbmm_load("core_min", lazy = FALSE)
#' }
#' @export
tbmm_load <- function(file = "core_min", lazy = TRUE, record = NULL) {
  path <- tbmm_download(file, record = record, quiet = TRUE)[[file]]
  if (lazy) arrow::open_dataset(path)
  else      tibble::as_tibble(arrow::read_parquet(path))
}

#' Row-level issue flags
#'
#' @param record Optional Zenodo version record id.
#' @return A tibble of `known_issue_rows.csv` (`speech_id`, `issue_code`,
#'   description, recommended action).
#' @export
tbmm_issues <- function(record = NULL) {
  p <- tbmm_download("issues", record = record, quiet = TRUE)[["issues"]]
  readr::read_csv(p, show_col_types = FALSE)
}

#' Party crosswalk (raw name to canonical code, TR/EN labels)
#'
#' @param record Optional Zenodo version record id.
#' @return A tibble mapping roster party names to canonical codes.
#' @export
tbmm_parties <- function(record = NULL) {
  p <- tbmm_download("parties", record = record, quiet = TRUE)[["parties"]]
  readr::read_csv(p, show_col_types = FALSE)
}

#' Match-layer dictionary
#'
#' @param record Optional Zenodo version record id.
#' @return A tibble describing every linkage layer: rule, confidence tier,
#'   and whether it enters the analytical core.
#' @export
tbmm_layers <- function(record = NULL) {
  p <- tbmm_download("layers", record = record, quiet = TRUE)[["layers"]]
  readr::read_csv(p, show_col_types = FALSE)
}

#' Release summary (machine-readable headline numbers)
#'
#' @param record Optional Zenodo version record id.
#' @return A named list parsed from `release_summary.json`.
#' @export
tbmm_summary <- function(record = NULL) {
  p <- tbmm_download("summary", record = record, quiet = TRUE)[["summary"]]
  jsonlite::fromJSON(p)
}

# Analytical entry point --------------------------------------------------

#' Load the analytical core with issue flags attached
#'
#' Returns the recommended analytical file (`core_min`) as a tibble, with
#' two columns appended from the row-level issue file: `flagged` (logical)
#' and `issue_code`. Nothing is dropped: filtering decisions stay explicit
#' and are delegated to [tbmm_clean()].
#'
#' Two properties of the core to keep in mind (see the corpus README):
#' the core has a built-in minimum length of 50 words (it is not suitable
#' for counting interventions), and party linkage is designed for the
#' elected chambers — most analyses should filter
#' `meclis_turu %in% c("TBMM", "MILLET")`.
#'
#' @param record Optional Zenodo version record id.
#' @return A tibble with the core columns plus `issue_code` and `flagged`.
#' @examples
#' \dontrun{
#' core <- tbmm_core() |> tbmm_clean()
#' }
#' @export
tbmm_core <- function(record = NULL) {
  core <- tbmm_load("core_min", lazy = FALSE, record = record)
  iss  <- tbmm_issues(record = record)
  iss  <- iss[!duplicated(iss$speech_id), c("speech_id", "issue_code")]
  out  <- dplyr::left_join(core, iss, by = "speech_id")
  out$flagged <- !is.na(out$issue_code)
  out
}

#' Apply the recommended analytical filters
#'
#' @param df A data frame from [tbmm_core()].
#' @param drop_flagged Drop rows flagged in `known_issue_rows.csv`
#'   (boundary-inflated speeches etc.). Default `TRUE`.
#' @param chambers Keep only these chambers. Default `c("TBMM","MILLET")`,
#'   the corpus README's recommendation; set `NULL` to keep all.
#' @param confidence Keep only these confidence tiers. Default keeps
#'   HIGH and MEDIUM (the core already contains only these).
#' @return Filtered tibble; a message reports what was removed.
#' @export
tbmm_clean <- function(df,
                       drop_flagged = TRUE,
                       chambers = c("TBMM", "MILLET"),
                       confidence = c("HIGH", "MEDIUM")) {
  n0 <- nrow(df)
  if (drop_flagged && "flagged" %in% names(df)) df <- df[!df$flagged, ]
  if (!is.null(chambers) && "meclis_turu" %in% names(df))
    df <- df[df$meclis_turu %in% chambers, ]
  if (!is.null(confidence) && "final_confidence" %in% names(df))
    df <- df[df$final_confidence %in% confidence, ]
  message(sprintf("tbmm_clean: %s -> %s rows (removed %s)",
                  format(n0, big.mark = ","),
                  format(nrow(df), big.mark = ","),
                  format(n0 - nrow(df), big.mark = ",")))
  df
}
