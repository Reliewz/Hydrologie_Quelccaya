#======================================================================
# Script name: function_preparation_temporal_variability_analysis.R
# Function name: preparation_temporal_variability_analysis()
#======================================================================


#' @title Prepare Time Series for Temporal Variability Analysis
#'
#' @description
#' Prepares hydrological and meteorological time series for the descriptive
#' analysis of temporal variability and the investigation of potentially
#' unusual measurement changes.
#'
#' The function calculates signed and absolute differences between consecutive
#' observations, extracts temporal attributes, and optionally aggregates
#' 15-minute observations into hourly means.
#'
#' @details
#' #' \strong{Role in the analysis workflow}
#'
#' #' The function is designed to be used within the hydrometeorological
#' quality-control workflow, where prepared time series can be combined
#' with the results of \code{qc_persistence_test()} and
#' \code{qc_step_test()} for the subsequent investigation of potentially
#' unusual measurement episodes.
#' 
#' This function is the first step in a three-step workflow for the
#' investigation of potentially unusual measurement episodes and originally
#' used within the hydrometeorological quality-control pipeline. This implies
#' that crucual actions (e.g. POSIXct conversion, completeness tests (...)) have
#' been executed beforehand to ensure data quality.
#'
#' \enumerate{
#'   \item \code{preparation_temporal_variability_analysis()}: Prepares the time
#'   series by calculating temporal differences and extracting
#'   temporal attributes. The prepared data can be combined with
#'   the results of \code{qc_persistence_test()} and
#'   \code{qc_step_test()}.
#'
#'   \item \code{statistics_temporal_variability_analysis()}: Performs descriptive
#'   statistical analyses of the prepared time series and
#'   potentially unusual measurement episodes.
#'
#'   \item \code{plot_temporal_variability_analysis()}: Visualizes the results of the
#'   statistical analyses and the temporal behaviour of the
#'   investigated episodes.
#' }
#' 
#' This function provides the temporal preparation required by
#' downstream analysis functions. The timestamp column is renamed to
#' \code{timestamp} to establish a consistent column name across the
#' workflow. Temporal attributes (\code{year}, \code{month},
#' \code{day}, and \code{hour}) are extracted to support flexible
#' temporal grouping in subsequent statistical analyses.
#'
#' The function does not perform statistical grouping or calculate
#' descriptive statistics. These tasks are handled by
#' \code{statistics_temporal_variability_analysis()}.
#'
#' Hourly means generated from 15-minute input data are provided as
#' supplementary output for exploratory analysis and visualization.
#' They are not intended to replace the original observations or
#' serve as the general aggregation basis for subsequent analyses.
#' For dedicated temporal aggregation, use \code{aggregate_timeseries()}.
#' 
#' \strong{Temporal differences}
#'
#' Observations are sorted chronologically and, if specified, processed
#' separately for each source. Differences are only calculated if the actual
#' interval between consecutive observations matches the expected time step
#' (15 or 60 minutes). Otherwise, the corresponding difference is set to
#' \code{NA}. The actual interval duration is retained in the output.
#'
#' The following variables are generated:
#' \describe{
#'   \item{\code{delta}}{Signed difference between consecutive observations.}
#'   \item{\code{abs_delta}}{Absolute difference between consecutive observations.}
#'   \item{\code{interval_minutes}}{Actual interval duration in minutes.}
#' }
#'
#' \strong{Hourly aggregation}
#'
#' For \code{time_step = "15 min"}, observations are additionally aggregated
#' into hourly means. The assignment to hourly bins is controlled by
#' \code{aggregation_method}, using either \code{lubridate::floor_date()} or
#' \code{lubridate::ceiling_date()}.
#'
#' Hourly means are calculated from all available non-missing observations.
#' A complete set of four observations is not required. The output contains:
#' \describe{
#'   \item{\code{mean_<measurement_variable>}}{Dynamically named column containing the hourly mean.}
#'   \item{\code{n_aggregation}}{Number of non-missing observations contributing to the hourly mean.}
#'   \item{\code{hourly_delta}}{Signed difference between consecutive hourly means.}
#'   \item{\code{hourly_abs_delta}}{Absolute difference between consecutive hourly means.}
#'   \item{\code{hourly_interval_minutes}}{Actual interval between consecutive hourly records in minutes.}
#' }
#'
#' Hours with timestamps but no valid measurements are retained with an
#' hourly mean of \code{NA} and \code{n_aggregation = 0}. Hours without any
#' input timestamps are not generated. Values based on fewer than four
#' observations should be interpreted cautiously.
#'
#' The original observations and their differences are retained separately
#' and are not overwritten by the hourly aggregation.
#'
#' \strong{Temporal attributes and period mapping}
#'
#' The function extracts \code{year}, \code{month}, \code{day}, and
#' \code{hour} from the respective observation or aggregation timestamps.
#'
#' Optionally, \code{period_mapping} can assign calendar months to
#' user-defined periods, such as wet and dry seasons. It must be a named
#' character vector with month numbers (1--12) as names and period labels
#' as values. Unmapped months receive \code{NA}. If supplied, the resulting
#' \code{seasonal_information} column is added to both output data frames.
#'
#' The function does not impute missing observations, calculate descriptive
#' statistics, classify suspicious episodes, or modify the original
#' measurements.
#'
#' @param df A data frame or tibble containing the time series observations.
#'
#' @param measurement_variable A character string specifying the name of
#'   the numeric measurement variable to be analysed, e.g. \code{"Abs_pres"}
#'   or \code{"Temp"}.
#'
#' @param date_column A character string specifying the name of the
#'   timestamp column. Must be of class \code{POSIXct}.
#'
#' @param time_step Input temporal resolution. Supported values are
#'   \code{"15 min"} and \code{"hourly"}. For 15-minute data, both original
#'   and hourly results are returned. For hourly data, only the original
#'   resolution is processed.
#'
#' @param source_column Optional character string specifying the column
#'   containing source identifiers. If supplied, calculations are performed
#'   separately for each source.
#'
#' @param source_ids Optional character string or character vector selecting
#'   specific sources from \code{source_column}. Can only be used if
#'   \code{source_column} is specified.
#'
#' @param aggregation_method Method for assigning 15-minute observations
#'   to hourly bins. Supported values are \code{"floor"} and \code{"ceiling"}.
#'   Only relevant for \code{time_step = "15 min"}.
#'
#' @param period_mapping Optional named character vector assigning month
#'   numbers (1-12) to user-defined period labels. Unmapped months receive
#'   \code{NA}. If \code{NULL}, no \code{seasonal_information} column is
#'   created.
#'
#' @return A named list containing two elements:
#' \describe{
#'   \item{\code{original_resolution}}{
#'     Data frame containing the original observations, calculated
#'     differences, interval durations, and temporal attributes.
#'   }
#'   \item{\code{hourly}}{
#'     For 15-minute input data, a data frame containing hourly means,
#'     aggregation counts, hourly differences, and temporal attributes.
#'     For hourly input data, this element is \code{NULL}.
#'   }
#' }
#'
#' The original timestamp column is renamed to \code{date_column} in both
#' output data frames. Measurement and source identifier columns retain
#' their original names.
#' 
#' #' @note
#' The user must ensure that the input data represent coherent time series.
#' If multiple independent time series are contained in one data frame,
#' \code{source_column} should be specified to prevent differences from
#' being calculated across different sources.
#'
#' Hourly means derived from 15-minute observations may be based on fewer
#' than four valid observations. The \code{n_aggregation} column should
#' therefore be inspected before interpreting hourly results.
#'
#' The function does not generate missing timestamps or interpolate
#' missing measurements. Consequently, incomplete time series remain
#' incomplete after preparation.
#'
#' @examples
#' pressure_prepared <- preparation_temporal_variability_analysis(
#'   df = hydro_data,
#'   measurement_variable = "Abs_pres",
#'   date_column = "Date",
#'   time_step = "15 min",
#'   source_column = "Source.Code",
#'   aggregation_method = "floor",
#'   period_mapping = c(
#'     "12" = "wet", "1" = "wet", "2" = "wet",
#'     "6" = "dry", "7" = "dry", "8" = "dry"
#'   )
#' )
#'
#' # Original 15-minute observations and differences
#' pressure_prepared$original_resolution
#'
#' # Aggregated hourly data
#' pressure_prepared$hourly
#'
#' @seealso
#' \code{\link{statistics_temporal_variability_analysis}},
#' \code{\link{aggregate_timeseries}},
#' \code{lubridate::floor_date()},
#' \code{lubridate::ceiling_date()}
#' \code{\link{qc_persistence_test}},
#' \code{\link{qc_step_test}}
#'
#' @author Kai Albert Zwießler
#'
#' @export


preparation_temporal_variability_analysis <- function(
    df,
    measurement_variable,
    date_column,
    time_step = c("15 min", "hourly"),
    source_column = NULL,
    source_ids = NULL,
    aggregation_method = c("floor", "ceiling"),
    period_mapping = NULL){



  # --- Input validation
    
  # df
  if(!is.data.frame(df)) {
    stop("`df` must be a data.frame or tibble. ")
  }
  
  # measurement_variable
  if(!is.character(measurement_variable) || length(measurement_variable) != 1){
    stop("The parameter `measurement_variable` must be a single character string, not a vector. ")
  }
    
  if(is.na(measurement_variable) || measurement_variable == ""){
    stop("The parameter `measurement_variable` must be a single character string, not a vector. ")
  }
  
  if(!measurement_variable %in% names(df)){
    stop("The selected measurement variable, specified in `measurement_variable` does not exist in `df`. ")
  }
  
  if(!is.numeric(df[[measurement_variable]])){
    stop("The values in `measurement_variable` must be numeric. ")
  }
  
  # date column validation
  if (!is.character(date_column) || length(date_column) != 1) {
    stop(
      "`date_column` must be a single character string not a character vector. "
    )
  }
    
  if(is.na(date_column) || date_column == ""){
    stop("The parameter `date_column` must be a single character string, not a vector. ")
  }
    
  if (!date_column %in% names(df)) {
    stop(sprintf("`date_column` '%s' not found in `df`.", date_column))
  }
  
  if (!inherits(df[[date_column]], "POSIXct")) {
    stop(sprintf("The column '%s' must be of type POSIXct. ", date_column))
  }
  
  if (identical(measurement_variable, date_column)) {
    stop("`measurement_variable` and `date_column` must refer to different columns.")
  }
  
  # time step
  time_step <- match.arg(
    time_step,
    choices = c("15 min", "hourly"))
  
  # Convert time_step to minutes
  time_step_table <- c(
    "15 min" = 15,
    "hourly" = 60
  )
  
  time_step_minutes <- unname(time_step_table[time_step])
  
  
  # source_column
  if (!is.null(source_column) &&
      (!is.character(source_column) || length(source_column) != 1 || is.na(source_column) || source_column == "")) {
    stop("`source_column` must be a single character string or NULL.")
  }
  
  if (!is.null(source_column) && !source_column %in% names(df)) {
    stop(sprintf("`source_column` '%s' not found in `df`.", source_column))
  }
  
  if (identical(source_column, date_column)) {
    stop("`source_column` and `date_column` must refer to different columns.")
  }
  if (identical(source_column, measurement_variable)) {
    stop("`source_column` and `measurement_variable` must refer to different columns.")
  }
  
  # source_ids
  if (!is.null(source_ids) &&
      (!is.character(source_ids) || length(source_ids) == 0 || anyNA(source_ids) || any(source_ids == ""))) {
    stop("`source_ids` must be a character string or character vector.")
  }
  
  if (!is.null(source_ids) && is.null(source_column)) {
    stop("The `source_column` parameter must be specified if `source_ids` are provided. Please specify the column in which the `source_ids` information can be found.")
  }

  # Check if source_ids values exist in source_column
  if(!is.null(source_ids)){
    missing_source_ids <- source_ids[!source_ids %in% df[[source_column]]]
    if (length(missing_source_ids) > 0) {
      stop(paste0(
        "The following `source_ids` values were not found in provided source_column. '", source_column, "': ",
        paste(missing_source_ids, collapse = ", "), "."
      ))
    }
  }
  
  # aggregation method
  
  if (time_step == "15 min") {
    
    if (!is.character(aggregation_method) ||
        length(aggregation_method) != 1 ||
        is.na(aggregation_method) ||
        aggregation_method == "") {
      stop("`aggregation_method` must be a single character string: 'floor' or 'ceiling'.")
    }
    
    if (!aggregation_method %in% c("floor", "ceiling")) {
      stop("Invalid `aggregation_method`. Choose either 'floor' or 'ceiling'.")
    }
  }
  
  
  # period_mapping
  if(!is.null(period_mapping)){
    if(!is.character(period_mapping) || is.null(names(period_mapping))){
      stop("`period_mapping` must be a named character vector. ")
    }
    
    if(anyDuplicated(names(period_mapping)) || anyNA(period_mapping) || any(!nzchar(trimws(period_mapping)))){ #nzchar & trimws also detects sign chains which consist completely out of space-bar signs. More robust compared to any(period_mapping == "").
      stop("`period_mapping` must contain unique month names and non-empty period values. ")
    }
    
    month_numbers <- as.numeric(names(period_mapping))
    
    if (anyNA(month_numbers) || any(month_numbers %% 1 != 0)) {
      stop("The names of `period_mapping` must be whole numbers representing months. ")
    }
    
    if (!setequal(month_numbers, 1:12)) {
      stop("`period_mapping` must contain an assignment for all 12 months of the year. ")
    }
  }


  # Filter master df if source_ids are provided
  filtered_df <- df
  
  if (!is.null(source_ids)) {
    filtered_df <- filtered_df |>
      filter(.data[[source_column]] %in% source_ids)
  }
  
  # Group mechanism if source_column is provided
  if (!is.null(source_column)) {
    filtered_df <- filtered_df |>
      group_by(.data[[source_column]])
  }
  # sort mechanism chronologically
  filtered_df <- filtered_df |>
    arrange(.data[[date_column]], .by_group = TRUE)

  
  # select required columns, rename columns for the 3 function workflow (see roxygen2 documentation)
  # source_column = NULL removes source_column automatically from the character vector, therefore it will not appear in the select function. ->No error with all_of()
  required_columns <- c(date_column, measurement_variable, source_column)
  
  renamed_df <- filtered_df |>
    select(all_of(required_columns)) |>
    rename(datetime = all_of(date_column))
  
  
  # Calculating time differences between consecutive values and checking
  # whether the difference corresponds to the expected time_step.
  # Works for hourly and 15-minute values.
  # If the time difference does not match, delta is set to NA_real.
  timediff_df <- renamed_df |>
    mutate(
      interval_minutes = as.numeric(
        difftime(
          .data[["datetime"]],
          lag(.data[["datetime"]]),
          units = "mins"
        )
      ),
      delta = if_else(
        interval_minutes == time_step_minutes,
        .data[[measurement_variable]] - lag(.data[[measurement_variable]]),
        NA_real_
      ),
      abs_delta = abs(delta) # Calculating absolute differences
    )
  
  
  # Additional hourly processing for 15-minute timestep input data
  hourly_aggregated_df <- NULL
  
  if (time_step_minutes == 15) {
    
    # For 15-minute timestep input data: hourly flooring or ceiling.
    timediff_df <- timediff_df |>
      mutate(
        aggregation_hour = if (aggregation_method == "floor") {
          floor_date(
            .data[["datetime"]],
            unit = "hour"
          )
        } else {
          ceiling_date(
            .data[["datetime"]],
            unit = "hour"
          )
        }
      ) |>
      ungroup()
    
    
    # Establishing new groups. Subsequent steps are performed on the established groups.
    if (!is.null(source_column)) {
      timediff_df <- timediff_df |>
        group_by(.data[[source_column]], aggregation_hour)
    } else {
      timediff_df <- timediff_df |>
        group_by(aggregation_hour)
    }
    
    
    # Working with the newly established groups: executing the aggregation and calculating the number of actual values that contribute to the aggregation.
    # generating the object mean_variable to have a object for the dynamic column-name assignment.
    mean_variable <- paste0("mean_", measurement_variable) # mean_variable assignment to use as column name and later for mean calculation
    
    # Calculating statistics for the original 15-minute timestep data and aggregating the 15-minute values into hourly values.
    hourly_aggregated_df <- timediff_df |>
      summarise(
        !!mean_variable := if (all(is.na(.data[[measurement_variable]]))) { # using := as this operator can handle dynamic column names.
          NA_real_ # If all values are NA, summarise() produces NaN; this is corrected to NA_real.
        } else {
          mean(.data[[measurement_variable]], na.rm = TRUE) # Calculation of the arithmetic mean of the 15-minute values within the respective hourly group.
        },
        n_aggregation = sum(!is.na(.data[[measurement_variable]])), # Number of values contributing to the aggregation. Used to evaluate the robustness of the individual aggregated hours.
        .groups = "drop"
      )
    
    
    ## Hourly data
    
    # In case an identifier is provided.
    if (!is.null(source_column)) {
      hourly_aggregated_df <- hourly_aggregated_df |> # Taking the previously generated data frame
        arrange(.data[[source_column]], aggregation_hour) |>
        group_by(.data[[source_column]])
    } else {
      hourly_aggregated_df <- hourly_aggregated_df |>
        arrange(aggregation_hour)
    }
    
    # Creating a column for hourly interval minutes and checking the hourly time differences.
    hourly_aggregated_df <- hourly_aggregated_df |>
      mutate(
        hourly_interval_minutes = as.numeric(
          difftime(
            aggregation_hour,
            lag(aggregation_hour),
            units = "mins"
          )
        ),
        hourly_delta = if_else(
          hourly_interval_minutes == 60 &
            !is.na(.data[[mean_variable]]) &
            !is.na(lag(.data[[mean_variable]])),
          .data[[mean_variable]] - lag(.data[[mean_variable]]),
          NA_real_
         ),
        hourly_abs_delta = abs(hourly_delta) # Calculating absolute differences
      ) |>
      ungroup()
    
  } # End of the 15-minute workflow
     
    # temporal categorization in preparation of period_mapping
  # this temporal categorization is the preparation step that allows the user to customize for which seasons the statistical metric is calculated. (seasonal, 3 months (...)
  timediff_df <- timediff_df |> # using timediff_df for hourly input values
    mutate( 
      year = year(.data[["datetime"]]),
      month = month(.data[["datetime"]]), # the command month does not provide the name of the month it provides the number of the month
      day = day(.data[["datetime"]]),
      hour = hour(.data[["datetime"]])
    )
  
  # in case of 15 min input data. 
  hourly_aggregated_df <- hourly_aggregated_df |> # hourly_aggregated_df is used. Note that if no 15 min input time steps exist
    #this data frame = NULL.
    mutate(
      year = year(aggregation_hour),
      month = month(aggregation_hour),
      day = day(aggregation_hour),
      hour = hour(aggregation_hour)
    )
  
  if(!is.null(period_mapping)){ # adding an additional seasonal grouping possibility.
    timediff_df <- timediff_df |> 
      mutate(
        seasonal_information = unname( # optional: unname to access the value of the names character vector, representing the information for the individual month
          period_mapping[as.character(month)] # examples: period_mapping[c("1", "2", "3", "6", "12")] -> c("wet", "wet", NA, "dry", "wet")
        )
      )
        
        
        
    hourly_aggregated_df <- hourly_aggregated_df |> # hourly_aggregated_df is used. Note that if no 15 min input time steps exist
      #this data frame = NULL.
      mutate(
        seasonal_information = unname( # optional: unname to access the value of the names character vector, representing the information for the individual month
          period_mapping[as.character(month)] # examples: period_mapping[c("1", "2", "3", "6", "12")] -> c("wet", "wet", NA, "dry", "wet")
        )
      )
  }
  
  # return two lists with the information of the original time step and the aggregated time steps
  return(list(
    original_resolution = timediff_df,
    hourly_aggregated = hourly_aggregated_df)
    )
}