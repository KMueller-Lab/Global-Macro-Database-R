.gmd_safe_get <- function(url, quiet = FALSE) {
  tryCatch(
    {
      # Disable httr2's default "HTTP >= 400 is an error" so we can handle
      # non-200 the same way as a network failure (return NULL), while still
      # being able to report the status code.
      req <- httr2::req_error(httr2::request(url), is_error = function(resp) FALSE)
      response <- httr2::req_perform(req)
      status <- httr2::resp_status(response)
      if (status == 200) {
        response
      } else {
        if (!quiet) message(sprintf("Request to %s returned HTTP status %d.", url, status))
        NULL
      }
    },
    error = function(e) {
      if (!quiet) message(sprintf("Request to %s failed: %s", url, conditionMessage(e)))
      NULL
    }
  )
}

# Country sources are listed as CS<n>_<ISO3> (e.g. "CS10_ITA") but stored as
# <ISO3>_<n>.dta ("ITA_10.dta"), and their data columns keep the CS<n> prefix
# ("CS10_CPI"). Return the file name and column prefix for a source name.
.gmd_source_names <- function(source) {
  m <- regmatches(source, regexec("^CS([0-9]+)_([A-Za-z]{3})$", source, ignore.case = TRUE))[[1]]
  if (length(m) == 0) return(list(file = source, prefix = source))
  list(file = paste0(toupper(m[3]), "_", m[2]), prefix = paste0("CS", m[2]))
}

.gmd_load_versions_df <- function() {
  versions_url <- "https://gmd-releases.s3.ap-southeast-2.amazonaws.com/data/helpers/versions.csv"

  response <- .gmd_safe_get(versions_url)
  if (!is.null(response)) {
    versions_df <- readr::read_csv(
      httr2::resp_body_string(response, encoding = "UTF-8"),
      col_types = readr::cols(versions = readr::col_character())
    )
    if ("versions" %in% names(versions_df)) {
      return(versions_df)
    }
  }

  fallback_path <- system.file("versions.csv", package = "globalmacrodata")
  if (nzchar(fallback_path) && file.exists(fallback_path)) {
    message("Loading version list from local fallback.")
    return(readr::read_csv(fallback_path,
                           col_types = readr::cols(versions = readr::col_character())))
  }

  stop("Unable to access version information. Check internet connection or reinstall the package.")
}

#' Get available versions of the Global Macro Database
#'
#' @return A character vector of available versions
#' @examples
#' \donttest{
#' get_available_versions()
#' }
#' @export
get_available_versions <- function() {
  versions_df <- .gmd_load_versions_df()
  if (!"versions" %in% names(versions_df)) {
    stop("Version information is malformed.")
  }

  versions <- sort(unique(versions_df$versions), decreasing = TRUE)
  if (length(versions) == 0) {
    stop("Version information is empty.")
  }

  versions
}

#' Get current version of the Global Macro Database
#'
#' @return A string representing the current version
#' @examples
#' \donttest{
#' get_current_version()
#' }
#' @export
get_current_version <- function() {
  versions <- get_available_versions()
  versions[1]
}
