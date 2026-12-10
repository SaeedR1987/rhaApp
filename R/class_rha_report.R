#' RHAReport R6 Class
#'
#' @description
#' Rapid Health Assessment report. Extends \code{\link[phr]{Report}}, which
#' holds a protocol, datasets and data analytics objects.
#'
#' @importFrom R6 R6Class
#' @export
RHAReport <- R6::R6Class(
  "RHAReport",
  inherit = phr::Report,
  public = list(
    #' @description
    #' Creates a new RHAReport object.
    #' @param ... Arguments passed to \code{phr::Report$new()}.
    #' @return A new RHAReport object.
    initialize = function(...) {
      super$initialize(...)
      phrutils::phr_message(
        "RHAReport initialized.",
        origin = "RHAReport$initialize"
      )
      invisible(self)
    }
  )
)
