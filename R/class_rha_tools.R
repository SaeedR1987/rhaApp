#' RHA XLSForm tool classes
#'
#' @description
#' Four \code{\link[phr]{Tool}} subclasses that load the bundled RHA XLSForm
#' drafts from \code{inst/resources} on initialisation (survey, choices and
#' settings sheets). Explicit \code{survey}/\code{choices}/\code{settings}
#' arguments override the defaults.
#' \itemize{
#'   \item \code{RHAHouseholdTool}: \code{tool_household_rha_v2.xlsx}
#'   \item \code{RHACommunityKIITool}: \code{tool_kii_community_rha_v1.xlsx}
#'   \item \code{RHAHealthKIITool}: \code{tool_kii_health_service_provider_rha_v1.xlsx}
#'   \item \code{RHAHealthFacilityObsTool}: \code{tool_obs_health_facility_rha_v1.xlsx}
#' }
#'
#' @param name Optional name for the tool.
#' @param survey Optional data.frame to use as the master survey.
#' @param choices Optional data.frame to use as the master choices.
#' @param settings Optional data.frame to use as settings.
#' @name rha_tools
NULL


# Shared initialisation: loads the bundled default xlsform unless the caller
# supplied a survey or choices data frame.
.rha_tool_load_default <- function(tool, private, filename, survey, choices, origin) {
  if (!is.null(survey) || !is.null(choices)) return(invisible(NULL))
  result <- private$..phr_try_step(
    {
      path <- system.file("resources", filename, package = "rhaApp")
      if (!nzchar(path) || !file.exists(path)) {
        path <- file.path("inst", "resources", filename)
      }
      private$..load_default_tool(path)
    },
    step = paste("Loading default tool", filename)
  )
  if (phrutils::phr_failed(result)) {
    private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
    phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
  }
  invisible(NULL)
}


#' @rdname rha_tools
#' @export
RHAHouseholdTool <- R6::R6Class(
  "RHAHouseholdTool",
  inherit = phr::Tool,
  public = list(
    #' @description Creates a new RHAHouseholdTool.
    initialize = function(name = NULL, survey = NULL, choices = NULL, settings = NULL) {
      origin <- "RHAHouseholdTool$initialize"
      super$initialize(name = name %||% "RHA Household Survey", survey = survey,
                       choices = choices, settings = settings)
      self$set(field = "..tool_type", value = "household")
      .rha_tool_load_default(self, private, "tool_household_rha_v2.xlsx", survey, choices, origin)
      invisible(self)
    }
  ),
  private = list(
    ..additional_get_fields = function() unique(c(super$..additional_get_fields(), "..tool_type")),
    ..additional_set_fields = function() unique(c(super$..additional_set_fields(), "..tool_type"))
  )
)


#' @rdname rha_tools
#' @export
RHACommunityKIITool <- R6::R6Class(
  "RHACommunityKIITool",
  inherit = phr::Tool,
  public = list(
    #' @description Creates a new RHACommunityKIITool.
    initialize = function(name = NULL, survey = NULL, choices = NULL, settings = NULL) {
      origin <- "RHACommunityKIITool$initialize"
      super$initialize(name = name %||% "RHA Community Key Informant Interview",
                       survey = survey, choices = choices, settings = settings)
      self$set(field = "..tool_type", value = "key_informant")
      self$set(field = "..kii_type", value = "community")
      .rha_tool_load_default(self, private, "tool_kii_community_rha_v1.xlsx", survey, choices, origin)
      invisible(self)
    }
  ),
  private = list(
    ..kii_type = NULL,
    ..additional_get_fields = function() unique(c(super$..additional_get_fields(), "..tool_type", "..kii_type")),
    ..additional_set_fields = function() unique(c(super$..additional_set_fields(), "..tool_type", "..kii_type"))
  )
)


#' @rdname rha_tools
#' @export
RHAHealthKIITool <- R6::R6Class(
  "RHAHealthKIITool",
  inherit = phr::Tool,
  public = list(
    #' @description Creates a new RHAHealthKIITool.
    initialize = function(name = NULL, survey = NULL, choices = NULL, settings = NULL) {
      origin <- "RHAHealthKIITool$initialize"
      super$initialize(name = name %||% "RHA Health Service Provider Key Informant Interview",
                       survey = survey, choices = choices, settings = settings)
      self$set(field = "..tool_type", value = "key_informant")
      self$set(field = "..kii_type", value = "health")
      .rha_tool_load_default(self, private, "tool_kii_health_service_provider_rha_v1.xlsx", survey, choices, origin)
      invisible(self)
    }
  ),
  private = list(
    ..kii_type = NULL,
    ..additional_get_fields = function() unique(c(super$..additional_get_fields(), "..tool_type", "..kii_type")),
    ..additional_set_fields = function() unique(c(super$..additional_set_fields(), "..tool_type", "..kii_type"))
  )
)


#' @rdname rha_tools
#' @export
RHAHealthFacilityObsTool <- R6::R6Class(
  "RHAHealthFacilityObsTool",
  inherit = phr::Tool,
  public = list(
    #' @description Creates a new RHAHealthFacilityObsTool.
    initialize = function(name = NULL, survey = NULL, choices = NULL, settings = NULL) {
      origin <- "RHAHealthFacilityObsTool$initialize"
      super$initialize(name = name %||% "RHA Health Facility Observation",
                       survey = survey, choices = choices, settings = settings)
      self$set(field = "..tool_type", value = "observation")
      self$set(field = "..observation_type", value = "health_facility")
      .rha_tool_load_default(self, private, "tool_obs_health_facility_rha_v1.xlsx", survey, choices, origin)
      invisible(self)
    }
  ),
  private = list(
    ..observation_type = NULL,
    ..additional_get_fields = function() unique(c(super$..additional_get_fields(), "..tool_type", "..observation_type")),
    ..additional_set_fields = function() unique(c(super$..additional_set_fields(), "..tool_type", "..observation_type"))
  )
)
