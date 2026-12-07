#' RHAProtocol R6 Class
#'
#' @description
#' Subclass of \code{\link[phr]{SurveyProtocol}} for Rapid Health Assessments.
#' The protocol's \code{framework} defaults to an \code{\link{RHAFramework}}
#' (RHA objectives, indicator bank and ecological SVG diagram).
#'
#' @importFrom R6 R6Class
#' @export
RHAProtocol <- R6::R6Class(
  "RHAProtocol",
  inherit = phr::SurveyProtocol,
  public = list(

    #' @description Returns the tool types this protocol allows.
    #' @return Character vector of allowable tool types.
    get_allowable_tools = function() private$..rha_tools,

    #' @description Adds an RHA tool to the protocol.
    #' @param tool_type One of \code{get_allowable_tools()}.
    #' @param tool_name Optional key for the tool; generated when \code{NULL}.
    add_tools = function(tool_type = "tool_household_rha_v2", tool_name = NULL) {
      origin <- "RHAProtocol$add_tools"
      result <- private$..phr_try_step(
        {
          phrutils::phr_assert(
            tool_type %in% private$..rha_tools,
            message = paste0("tool_type must be one of: ",
                             paste(private$..rha_tools, collapse = ", "), "."),
            origin = origin
          )
          if (is.null(tool_name) || !nzchar(tool_name)) {
            n_same <- sum(grepl(paste0("^", tool_type, "(_[0-9]+)?$"), names(self$tools)))
            tool_name <- if (n_same == 0) tool_type else paste0(tool_type, "_", n_same + 1L)
          }
          tool <- switch(
            tool_type,
            "tool_household_rha_v2" = RHAHouseholdTool$new(name = tool_name),
            "tool_kii_community_rha_v1" = RHACommunityKIITool$new(name = tool_name),
            "tool_kii_health_service_provider_rha_v1" = RHAHealthKIITool$new(name = tool_name),
            "tool_obs_health_facility_rha_v1" = RHAHealthFacilityObsTool$new(name = tool_name)
          )
          if (is.null(self$tools)) self$tools <- list()
          self$tools[[tool_name]] <- tool
          private$..sync_state()
          self$diagnose_coherence()
        },
        step = "Adding tool to protocol",
        hint = "Check tool_type and tool_name."
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }
      invisible(self)
    },

    #' @description
    #' Creates a new RHAProtocol object.
    #' @param assessment_title Character. Title of the assessment.
    #' @param country_name Character. Country where the assessment takes place.
    #' @param month_year Character. Month and year of data collection.
    #' @param sampling_frame Optional data frame for the sampling frame.
    #' @param reference_doc_filename Optional document template filename/path.
    #' @param reference_ppt_filename Optional PowerPoint template filename/path.
    #' @return A new RHAProtocol object.
    initialize = function(
      assessment_title = NULL,
      country_name = NULL,
      month_year = NULL,
      sampling_frame = NULL,
      reference_doc_filename = NULL,
      reference_ppt_filename = NULL
    ) {
      origin <- "RHAProtocol$initialize"
      super$initialize(
        assessment_title = assessment_title,
        country_name = country_name,
        month_year = month_year,
        framework_type = "none",
        sampling_frame = sampling_frame,
        reference_doc_filename = reference_doc_filename,
        reference_ppt_filename = reference_ppt_filename
      )

      result <- private$..phr_try_step(
        {
          self$valid_tool_types <- private$..rha_tools
          self$framework <- RHAFramework$new()
          private$..sync_state()
        },
        step = "Creating RHAFramework"
      )
      if (phrutils::phr_failed(result)) {
        private$..touch(log = TRUE, touch = FALSE, name = origin, display = TRUE, message = result$error, level = "error")
        phrutils::phr_error(message = result$error, origin = origin, hint = result$hint)
      }

      private$..touch(log = TRUE, touch = FALSE, name = origin, message = "RHAProtocol initialized with an RHAFramework.")
      invisible(self)
    }
  ),

  active = list(
    #' @field .tool_household_rha Logical flag: the RHA household tool is registered.
    .tool_household_rha = function(value) {
      if (!missing(value)) return(invisible(FALSE))
      private$..has_tool_role("tool_household_rha_v2")
    },

    #' @field .tool_community_kii Logical flag: the RHA community KII tool is registered.
    .tool_community_kii = function(value) {
      if (!missing(value)) return(invisible(FALSE))
      private$..has_tool_role("tool_kii_community_rha_v1")
    },

    #' @field .tool_health_facility_kii Logical flag: the RHA health service provider KII tool is registered.
    .tool_health_facility_kii = function(value) {
      if (!missing(value)) return(invisible(FALSE))
      private$..has_tool_role("tool_kii_health_service_provider_rha_v1")
    },

    #' @field .tool_health_facility_observation Logical flag: the RHA health facility observation tool is registered.
    .tool_health_facility_observation = function(value) {
      if (!missing(value)) return(invisible(FALSE))
      private$..has_tool_role("tool_obs_health_facility_rha_v1")
    }
  ),

  private = list(
    # Tool types (xlsx basenames in inst/resources) this protocol allows.
    ..rha_tools = c(
      "tool_household_rha_v2",
      "tool_kii_community_rha_v1",
      "tool_kii_health_service_provider_rha_v1",
      "tool_obs_health_facility_rha_v1"
    )
  )
)
