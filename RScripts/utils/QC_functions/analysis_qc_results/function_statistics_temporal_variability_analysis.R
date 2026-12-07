#======================================================================
# Script name: function_statistics_temporal_variability_analysis.R
# Function name: statistics_temporal_variability_analysis()
#======================================================================


#' @title Calculate Statistics of Temporal Variability
#'
#' @description Calculates descriptive statistics for signed temporal differences
#' (\code{delta}) and their absolute values (\code{abs_delta}),
#' grouped by selected temporal variables.
#'
#' @section Role in the analysis workflow:
#' This function represents the second step of the temporal
#' variability analysis workflow:
#' \enumerate{
#'   \item \code{preparation_temporal_variability_analysis()}
#'   prepares the measurement time series and calculates temporal
#'   differences and, if applicable, hourly aggregates.
#'   \item \code{statistics_temporal_variability_analysis()}
#'   calculates descriptive statistics for the selected temporal
#'   groupings.
#'   \item \code{plot_temporal_variability_analysis()}
#'   visualizes the prepared observations and statistical results.
#' }
#'
#' @section Temporal grouping:
#' The \code{grouping} argument accepts one or more of the following
#' temporal grouping variables:
#' \itemize{
#'   \item \code{"hour"}: Groups observations by hour of the day
#'   across the entire observation period.
#'   \item \code{"month"}: Groups observations by calendar month,
#'   combining observations from different years.
#'   \item \code{"period"}: Groups observations according to the
#'   period assignments stored in \code{seasonal_information}.
#' }
#' Multiple grouping variables can be combined to investigate,
#' for example, hourly variability within individual months or
#' predefined periods.
#'
#' @section Statistical analysis:
#' Statistics are calculated for \code{delta} and \code{abs_delta}
#' at one temporal resolution. If hourly aggregated data are
#' available, they are used; otherwise, the original measurement
#' resolution is used.
#'
#' The calculated statistics comprise:
#' \itemize{
#'   \item Number of valid observations (\code{n}).
#'   \item Mean and standard deviation.
#'   \item Minimum and maximum.
#'   \item Median and selected quantiles (5th, 25th, 75th and
#'   95th percentiles).
#'   \item Additional user-defined percentiles.
#' }
#'
#' @param preparation_result A list returned by
#'   \code{preparation_temporal_variability_analysis()}, containing
#'   \code{original_resolution} and, optionally,
#'   \code{hourly_aggregated}.
#' @param grouping A character vector specifying one or more
#'   temporal grouping variables. Accepted values are
#'   \code{"hour"}, \code{"month"} and \code{"period"}.
#'   At least one and at most three unique values must be supplied.
#' @param percentiles A numeric vector of additional percentiles
#'   to calculate, expressed as values between 1 and 100.
#'   Defaults to \code{c(5, 25, 75, 95)}.
#'
#' @param resolution Character string specifying the temporal resolution
#'   used for the analysis. Must be explicitly specified as either
#'   `"aggregated"` or `"original"`. If `"aggregated"` is selected, the
#'   hourly aggregated dataset is used if available. If no separate hourly
#'   aggregated dataset exists because the original input data are already
#'   hourly, the original-resolution dataset is used instead. If `"original"`
#'   is selected, the original-resolution dataset is used.   
#'   
#' @return A named list containing separate statistical results
#'   for \code{delta} and \code{abs_delta}, or their hourly
#'   equivalents (\code{hourly_delta} and \code{hourly_abs_delta}).
#'   Each list element contains one row per selected temporal group
#'   and the following statistics:
#'   \code{n}, \code{mean}, \code{sd}, \code{q5}, \code{q25},
#'   \code{median}, \code{q75}, \code{q95}, \code{percentile},
#'   \code{min} and \code{max}.
#'   The \code{percentile} column contains a list of the
#'   user-defined percentile values for each group.
#'
#' @details
#' If \code{hourly_aggregated} is available, the function uses
#' differences between consecutive hourly aggregates. Otherwise,
#' it uses differences at the original measurement resolution.
#' Thus, for sub-hourly input data, the two possible resolutions
#' represent different temporal scales of variability.
#'
#' When \code{grouping = "period"} is selected, the
#' \code{seasonal_information} column generated during preparation
#' must be available.
#'
#' Groups containing only missing values receive \code{NA} for
#' the corresponding statistics, while \code{n} is zero.
#'
#' The function calculates descriptive reference statistics only.
#' It does not derive or validate QC thresholds, classify QC
#' episodes or modify measurement values.
#'
#' @seealso
#' \code{\link{preparation_temporal_variability_analysis}},
#' \code{\link{plot_temporal_variability_analysis}}
#'
#' @author Kai Albert Zwießler
#'
#' @export

statistics_temporal_variability_analysis <- function(
    preparation_result,
    grouping = "hour",
    percentiles = c(5, 25, 75, 95),
    resolution
    ){

  # Input validation
  
  # Validation preparation result
  if (!is.list(preparation_result) ||
      !all(c("original_resolution", "hourly_aggregated") %in% names(preparation_result)) ||
      !is.data.frame(preparation_result$original_resolution) ||
      (!is.null(preparation_result$hourly_aggregated) &&
       !is.data.frame(preparation_result$hourly_aggregated))) {
    stop("`preparation_result` must be a valid output from `preparation_temporal_variability_analysis()`.")
  }
  
  # grouping validation
  if (!is.character(grouping) ||
      length(grouping) < 1 ||
      length(grouping) > 3 ||
      anyNA(grouping) ||
      any(!nzchar(grouping)) || # checks whether at least one empty string is present
      anyDuplicated(grouping)) {
    stop("`grouping` must be a character vector containing 1 to 3 unique grouping variables.")
  }
  
  if (any(!grouping %in% c("hour", "month", "period"))) {
    stop("Invalid `grouping`. Choose from 'hour', 'month' and 'period'.")
  }
  
  # connecting the grouping assignment "period" to the correct column name "seasonal_information"
  grouping_columns <- ifelse(
    grouping == "period",
    "seasonal_information",
    grouping
  )
  
  # percentile validation
  if (!is.numeric(percentiles) ||
      length(percentiles) == 0 ||
      any(!is.finite(percentiles)) ||
      anyNA(percentiles) ||
      any(percentiles < 1 | percentiles > 100) ||
      anyDuplicated(percentiles)) {
    stop("`percentiles` must be a numeric vector containing unique values between 1 and 100.")
  }
  
  # resolution validation
  if (missing(resolution) ||
      !is.character(resolution) ||
      length(resolution) != 1 ||
      is.na(resolution) ||
      !resolution %in% c("aggregated", "original")) {
    stop(
      "`resolution` must be explicitly specified as either 'aggregated' or 'original'. "
    )
  }
  
  # required columns validation
  required_columns <- c(
    "year",
    "month",
    "day",
    "hour"
  )
  
  # column validation in case period is provided
  if ("period" %in% grouping) {
    required_columns <- c(required_columns, "seasonal_information")
  }
  
  data_frames <- list(
    original_resolution = list(
      df = preparation_result$original_resolution,
      required = c(required_columns, "delta", "abs_delta")
    ),
    hourly_aggregated = list(
      df = preparation_result$hourly_aggregated,
      required = c(required_columns, "hourly_delta", "hourly_abs_delta")
    )
  )
  
  for (name in names(data_frames)) {
    
    current_df <- data_frames[[name]]$df
    current_required_columns <- data_frames[[name]]$required
    
    if (!is.null(current_df)) {
      
      missing_columns <- setdiff(current_required_columns, names(current_df))
      
      if (length(missing_columns) > 0) {
        stop(
          paste0(
            "Missing required columns in `",
            name,
            "`: ",
            paste(missing_columns, collapse = ", ")
          )
        )
      }
    }
  }
  
  
  # selecting data source and corresponding variables
  
  if (resolution == "aggregated" && !is.null(preparation_result$hourly_aggregated)) {
    
    input_df <- preparation_result$hourly_aggregated
    
    loop_variables <- c(
      "hourly_delta",
      "hourly_abs_delta"
    )
    
  } else {
    
    input_df <- preparation_result$original_resolution
    
    loop_variables <- c(
      "delta",
      "abs_delta"
    )
    
  }
  # generating list in which the loop will store the results
  statistics <- list()
  
  
  # calculating statistics for the selected variables
  for (variable in loop_variables) {
    
    grouped_df <- input_df |>
      group_by(across(all_of(grouping_columns))) |> # all_of character vector to columns. across as a solution to use all_of
      summarise(
        n = sum(!is.na(.data[[variable]])),
        mean = if (all(is.na(.data[[variable]]))) {
          NA_real_
        }else {mean(.data[[variable]], na.rm = TRUE)
          },
        sd = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else { sd(.data[[variable]], na.rm = TRUE)
          },
        q5 = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else{ quantile(.data[[variable]], probs = 0.05, na.rm = TRUE)
          },
        q25 = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else{ quantile(.data[[variable]], probs = 0.25, na.rm = TRUE)
          },
        median = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else{ median(.data[[variable]], na.rm = TRUE)
          },
        q75 = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else{ quantile(.data[[variable]], probs = 0.75, na.rm = TRUE)
          },
        q95 = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else{ quantile(.data[[variable]], probs = 0.95, na.rm = TRUE)
          },
        percentile = list(
          if (all(is.na(.data[[variable]]))) {
            rep(NA_real_, length(percentiles))
          }else {
            quantile(
              .data[[variable]],
              probs = .env$percentiles / 100, #.env$ to ensure no unwanted collision with a column named percentile
              na.rm = TRUE
            )
          }
        ),
        min = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else {
          min(.data[[variable]], na.rm = TRUE)
        },
        max = if (all(is.na(.data[[variable]]))) {
          NA_real_
        } else {
          max(.data[[variable]], na.rm = TRUE)
        },
        .groups = "drop"
      )
    
    statistics[[variable]] <- grouped_df # assignment of the result to the respective spot in the list.
    
  }
  
  
  return(statistics)
    
}