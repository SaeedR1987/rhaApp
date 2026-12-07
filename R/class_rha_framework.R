#' RHAFramework R6 Class
#'
#' @description
#' Subclass of \code{\link[phr]{Framework}} for the Rapid Health Assessment
#' (RHA) conceptual framework. On initialisation the bundled resources are
#' loaded:
#' \itemize{
#'   \item \code{rha_objectives.xlsx} as \code{master_objectives_schema};
#'   \item \code{rha_indicator_bank.xlsx} as \code{master_indicator_bank} and
#'     \code{modified_indicator_bank};
#'   \item \code{rapid_health_ecological_v4.svg} as \code{master_svg} and
#'     \code{adjusted_svg}.
#' }
#'
#' @importFrom R6 R6Class
#' @export
RHAFramework <- R6::R6Class(
  "RHAFramework",
  inherit = phr::Framework,
  public = list(

    #' @description
    #' Creates a new RHAFramework object with the RHA SVG diagram preloaded.
    #' @return A new RHAFramework object.
    initialize = function() {
      origin <- "RHAFramework$initialize"
      super$initialize()
      private$..touch(log = TRUE, touch = FALSE, name = origin, message = "Started initialization of RHAFramework.")

      result <- private$..phr_try_step({
        objectives <- .rha_read_xlsx("rha_objectives.xlsx")
        if (!is.null(objectives)) {
          self$master_objectives_schema <- objectives
          private$..touch(
            log = TRUE, touch = TRUE, name = paste0(origin, "[load_objectives]"),
            message = paste0("Loaded master objectives schema (", nrow(objectives), " rows).")
          )
        } else {
          phrutils::phr_warning(
            message = private$..phr_txt(
              "RHAFramework: rha_objectives.xlsx could not be loaded; master_objectives_schema is NULL."
            ),
            origin = origin,
            hint = private$..phr_txt("Ensure rha_objectives.xlsx is present in inst/resources.")
          )
        }
      }, step = "Loading master objectives schema")
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[load_objectives]"), display = TRUE, message = result$error, level = "error")
      }

      result <- private$..phr_try_step({
        indicators <- .rha_read_xlsx("rha_indicator_bank.xlsx")
        if (!is.null(indicators)) {
          self$master_indicator_bank   <- indicators
          self$modified_indicator_bank <- indicators
          private$..touch(
            log = TRUE, touch = TRUE, name = paste0(origin, "[load_indicators]"),
            message = paste0("Loaded indicator bank (", nrow(indicators), " rows).")
          )
        } else {
          phrutils::phr_warning(
            message = private$..phr_txt(
              "RHAFramework: rha_indicator_bank.xlsx could not be loaded; master_indicator_bank is NULL."
            ),
            origin = origin,
            hint = private$..phr_txt("Ensure rha_indicator_bank.xlsx is present in inst/resources.")
          )
        }
      }, step = "Loading indicator bank")
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[load_indicators]"), display = TRUE, message = result$error, level = "error")
      }

      result <- private$..phr_try_step({
        svg_file <- system.file("resources", "rapid_health_ecological_v4.svg", package = "rhaApp")
        if (!nzchar(svg_file) || !file.exists(svg_file)) {
          svg_file <- file.path("inst", "resources", "rapid_health_ecological_v4.svg")
        }
        if (file.exists(svg_file)) {
          svg_content <- paste(readLines(svg_file, warn = FALSE), collapse = "\n")
          self$master_svg   <- svg_content
          self$adjusted_svg <- svg_content
          private$..touch(
            log = TRUE, touch = TRUE, name = paste0(origin, "[load_svg]"),
            message = "Loaded master SVG from rapid_health_ecological_v4.svg."
          )
        } else {
          phrutils::phr_warning(
            message = private$..phr_txt(
              "RHAFramework: rapid_health_ecological_v4.svg could not be found; master_svg is NULL."
            ),
            origin = origin,
            hint = private$..phr_txt(
              "Ensure rapid_health_ecological_v4.svg is present in inst/resources."
            )
          )
        }
      }, step = "Loading master SVG")
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = paste0(origin, "[load_svg]"), display = TRUE, message = result$error, level = "error")
      }

      private$..touch(log = TRUE, touch = FALSE, name = origin, message = "Completed initialization of RHAFramework.")
      invisible(self)
    }
  )
)

# Read an xlsx bundled in inst/resources as a plain data frame; NULL if
# missing, unreadable or empty.
.rha_read_xlsx <- function(filename) {
  file <- system.file("resources", filename, package = "rhaApp")
  if (!nzchar(file) || !file.exists(file)) {
    file <- file.path("inst", "resources", filename)
  }
  if (!file.exists(file)) return(NULL)
  df <- tryCatch(
    as.data.frame(readxl::read_xlsx(file), stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  if (is.null(df) || nrow(df) == 0) NULL else df
}
