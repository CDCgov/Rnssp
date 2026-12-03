#' Generate a random authentication key.
#'
#' @noRd
#' @keywords internal
.rnd_string <- function() {
  chars <- c(
    letters, LETTERS, as.character(0:9),
    "*", "-", "+", "=", "/", "_", "$", "@", ".", "?", "!", "%",
    "|", ";", ":", "#", "~", "<", ">", "(", ")", "[", "]", "`", "'"
  )

  paste0(
    sample(chars, size = 1024L, replace = TRUE),
    collapse = ""
  )
}

#' An \code{Auth} Class is an abstract authentication class
#'
#' @description
#' An \code{Auth} has a private key attribute.

Auth <- R6::R6Class(
  "NSSPAuth",
  private = list(
    ..__ = NSSPContainer$new(.rnd_string())
  ),
  public = list(
    #' @description
    #' Get API data
    #' @param url a character of API URL
    #' @param fromCSV a logical, defines whether data are returned in .csv format or .json format
    #' @param ... further arguments and CSV parsing parameters to be passed to \code{\link[readr]{read_csv}} when \code{fromCSV = TRUE}.
    #' @return a dataframe (\code{fromCSV = TRUE}) or a list containing a dataframe and its metadata (\code{fromCSV = TRUE})
    get_api_data = function(url, fromCSV = FALSE, ...) {
      assertions::assert_string(url)
      apir <- self$get_api_response(url)
      if (apir$status_code == 200) {
        if (any("data.frame" %in% class(httr::content(apir, as = "text")))) {
          return(httr::content(apir, as = "text"))
        }
        if (fromCSV) {
          return(
            httr::content(apir, by = "text/csv") |> I() |> readr::read_csv(...)
          )
        } else {
          return(
            httr::content(apir, as = "text") |> jsonlite::fromJSON()
          )
        }
      }
    }
  )
)

