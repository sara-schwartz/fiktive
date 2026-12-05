# Runtime loader for schema code systems declared as
# values_from.kind = "fixed_width": a published file with one record per line
# and fields at fixed positions. The one case so far is icd8, read from
# Sundhedsdatastyrelsen's SGDklass_ICD8.txt. Same opt-in pattern as
# load_csv_code_system(): never fetched unless the user asks, cached under
# tools::R_user_dir(), so tests and offline runs stay deterministic.

.fiktive_fw_cs_cache <- new.env(parent = emptyenv())

#' Load a `values_from.kind = "fixed_width"` code system's published codes
#'
#' The guide's schema describes Sundhedsdatastyrelsen's ICD-8 list
#' (`SGDklass_ICD8.txt`) as a fixed-width file: where on each line the code,
#' its label and its validity dates sit. fiktive does not ship the file. A
#' column that held ICD-8 (LPR2 diagnoses and `dodsaars` causes before 1994)
#' errors with a `SCHEMA GAP` until this is loaded.
#'
#' Point option `fiktive.<cs_id>` or env `FIKTIVE_<CS_ID>` at an
#' already-downloaded copy, or set option `fiktive.fetch_<cs_id> = TRUE` (or
#' env `FIKTIVE_FETCH_<CS_ID> = "true"`) to download the schema's own
#' `values_from.url` into the user cache.
#'
#' @param cs_id Code system id, e.g. `"icd8"`.
#' @param vf The code system's `values_from` spec: `url`, `encoding`, and
#'   1-based inclusive `start`/`end` positions for `code` and, where the file
#'   has them, `label`, `valid_from`, `valid_to` and `record_type` (with the
#'   `value` a line must have).
#' @param path Path to an already-downloaded copy of the file.
#' @param cache_dir Runtime cache under [tools::R_user_dir()]. Default:
#'   `file.path(tools::R_user_dir("fiktive", "cache"), "fixed-width-catalogues", cs_id)`.
#' @param fetch If `TRUE`, download `values_from.url` when no local copy is
#'   configured. Default: option `fiktive.fetch_<cs_id>` (or env
#'   `FIKTIVE_FETCH_<CS_ID>`), else `FALSE`.
#'
#' @return A data frame with one row per version of a code: `code`, `label`,
#'   `valid_from` and `valid_to` (Dates, `NA` when the file has no such field),
#'   or `NULL` if nothing resolved.
#' @export
load_fixed_width_code_system <- function(cs_id, vf, path = NULL, cache_dir = NULL, fetch = NULL) {
  cs_id <- as.character(cs_id)[[1]]
  if (isTRUE(getOption(paste0("fiktive.", cs_id, "_disable")))) {
    return(NULL)
  }
  cache_dir <- cache_dir %||%
    file.path(tools::R_user_dir("fiktive", "cache"), "fixed-width-catalogues", cs_id)

  mem <- .fiktive_fw_cs_cache[[cs_id]]
  if (!is.null(mem) && is.null(path)) {
    return(mem)
  }

  # The option/env/fetch/cache order is the same as for csv catalogues, so the
  # csv resolver is reused. Its cached download is named catalogue.csv
  # whatever the format; the parser below does not care about the name.
  resolved <- resolve_csv_cs_source(
    cs_id, toupper(cs_id), vf,
    path = path, cache_dir = cache_dir, fetch = fetch
  )
  if (is.null(resolved)) {
    return(NULL)
  }

  catalogue <- parse_fixed_width_cs_source(resolved, vf)
  if (is.null(catalogue) || !nrow(catalogue)) {
    return(NULL)
  }
  .fiktive_fw_cs_cache[[cs_id]] <- catalogue
  catalogue
}

parse_fixed_width_cs_source <- function(path, vf) {
  lines <- readLines(path, encoding = "unknown", warn = FALSE)
  lines <- iconv(lines, from = as.character(vf$encoding %||% "latin1"), to = "UTF-8")
  lines <- sub("\r$", "", lines)

  field <- function(spec) {
    if (is.null(spec$start) || is.null(spec$end)) {
      return(NULL)
    }
    trimws(substr(lines, as.integer(spec$start), as.integer(spec$end)))
  }
  if (!is.null(vf$record_type$value)) {
    lines <- lines[field(vf$record_type) == as.character(vf$record_type$value)]
  }
  if (!length(lines)) {
    return(NULL)
  }

  code <- field(vf$code)
  if (is.null(code)) {
    return(NULL)
  }
  as_date <- function(x) {
    if (is.null(x)) {
      return(rep(as.Date(NA), length(code)))
    }
    as.Date(x, format = as.character(vf$date_format %||% "%Y%m%d"))
  }
  out <- data.frame(
    code = code,
    label = field(vf$label) %||% code,
    valid_from = as_date(field(vf$valid_from)),
    valid_to = as_date(field(vf$valid_to)),
    stringsAsFactors = FALSE
  )
  out[nzchar(out$code), , drop = FALSE]
}

# Draw codes valid on each row's date. A code can have several versions, and
# some change meaning (ICD-8 07000 is epidemic hepatitis until 1986, acute
# viral hepatitis A with coma from 1987), so the set depends on the date.
# The validity dates cut time into a handful of eras with the same valid set;
# drawing per era instead of per date keeps this fast for 10,000 versions.
# Rows dated outside every version (dodsaars runs from 1970, the ICD-8 list
# from April 1971) get NA with a warning: no code is valid then, and fiktive
# does not invent one.
sample_fixed_width_codes <- function(catalogue, n, when, cs_id) {
  n <- as.integer(n)[[1]]
  out <- rep(NA_character_, n)
  if (n == 0L) {
    return(out)
  }
  from <- catalogue$valid_from
  to <- catalogue$valid_to
  from[is.na(from)] <- as.Date("0001-01-01")
  to[is.na(to)] <- as.Date("9999-12-31")

  if (is.null(when) || !length(when)) {
    return(sample_cs_keys(unique(catalogue$code), n, cs_id))
  }
  when <- as.Date(when)
  if (length(when) == 1L) {
    when <- rep(when, n)
  }

  starts <- sort(unique(c(from, to + 1)))
  era <- findInterval(when, starts)
  for (e in sort(unique(era[!is.na(era) & era > 0L]))) {
    idx <- which(era == e)
    day <- starts[[e]]
    keys <- unique(catalogue$code[from <= day & to >= day])
    if (length(keys)) {
      out[idx] <- sample_cs_keys(keys, length(idx), cs_id)
    }
  }
  if (anyNA(out)) {
    warning(sprintf(
      "%s: %d row(s) dated where no %s code is valid (the list covers %s to %s); left NA.",
      cs_id, sum(is.na(out)), cs_id, format(min(from)), format(max(to))
    ), call. = FALSE)
  }
  out
}
