#======================================================================
# Script name: function_complete_timeseries.R
# Function name: complete_timeseries()

# Author: Kai Albert Zwießler
# Date: 2026.07.02
# Outputs:
  # 
#======================================================================

#' @title Function to complete time series
#' 
#' @description Completes temporal gaps in a time series by inserting missing time stamps and filling associated measurement values with \code{NA}
#' 
#' @details Reports the number and percentage of rows inserted for each completed group.
#' 
#' The function internally calculates temporal differences between consecutive observations and therefore does not require \code{calc_time_diff()} 
#' to be executed beforehand.
#' 
#' Input records are automatically sorted chronologically within each selected group before temporal validation and completion.
#' 
#' Before completion, the function verifies that all observed time intervals are integer multiples of the specified \code{time_step}. 
#' This prevents the insertion of timestamps into irregular or fractionally spaced time series. Or fractional time steps 
#' which can occur in maintenance-/ or data collection events.
#' 
#' 
#' @note This function is intended for multi-sensor data sets where individual series are identified via a grouping column (e.g. Source.Code or ID).
#' A master data frame is required.
#' Individual files inside a master data frame are selected via \code{source_ids}. These identifiers are matched against the group variable
#' specified in \code{source_column}. 
#' Whole hydrological sensors or meteorological stations can be completed by providing a shared identification ID describing the whole sensor group.
#' 
#' Currently supported intervals range from 15 minutes to one day. Monthly and yearly intervals 
#' are not supported because their varying lengths require different handling.
#' 
#' @param df master data frame or tibble.
#' @param date_column Character string. Column which contains the temporal information to derive the beginning and end of the completion range.
#' @param time_step Temporal resolution that is assumed for the input time series and used interval for the generation of missing time steps
#' @examples possible entries are:
#' "15 min", "30 min", "60 min", "1 hour" or "1 day"
#' @param source_column Character string. Specifying the column for identification.
#' @param source_ids Character vector. Containing the values inside of \code{source_column} that further identify the data in which the time series completion
#' occurs.
#' 
#' @return Returns the input data frame with missing timestamps inserted for the selected groups. Newly created observations contain \code{NA}
#' in all measurement columns.
#' 
#' @author Kai Albert Zwießler
#' @export

complete_timeseries <- function(df, date_column = NULL, time_step = NULL, source_column = NULL, source_ids = NULL){
  
  
  
  
  # --- Input validation
  if (!is.data.frame(df)) {
    stop("`df` must be a data.frame or tibble.")
  }
  # date column validation
  if (is.null(date_column)) {
    stop("The name of the `date_column` must be specified as a character string.")
  }
  # date_column character & vector validation
  if (!is.character(date_column) || length(date_column) != 1) {
    stop(
      "`date_column` must be a single character string not a character vector."
    )
  }
  if (!date_column %in% names(df)) {
    stop(paste("`date_column`", date_column, "not found in `df`."))
  }
  if (!inherits(df[[date_column]], "POSIXct")) {
    stop(paste(
      "Column",
      date_column,
      "must be of type POSIXct."))
  }
  
  # Present temporal interval validation / time_step validation
  if (is.null(time_step)) {
    stop(
      "Please specify the `time_step` parameter according to the temporal interval the input data possesses. "
    )
  }
  if (!is.character(time_step)) {
    stop(
      "The `time_step` parameter must be a character string. e.g. (e.g. \"15 min\", \"60 min\", or \"1 day\"). "
    )
  }
    # Match.arg restriction of time_step parameter
    time_step <- match.arg(
      time_step,
      c(
        "15 min",
        "30 min",
        "60 min",
        "1 hour",
        "1 day"
      )
    )
    
    # conversion of character type time_step parameter input to a numeric value. f.e. "15 mins" to 15 for later use in the function
    time_step_table <- c(
      "15 min" = 15,
      "30 min" = 30,
      "60 min" = 60,
      "1 hour" = 60,
      "1 day" = 1440
    )
    
    # unname() function to remove the name and generate the corresponding numeric value.
    time_step_minutes <- unname(time_step_table[time_step])
    
    
   
     # source_column and source_ids
    if (is.null(source_column) && is.null(source_ids)) {
      stop("Both `source_column` and `source_ids` must be specified.\n",
            "This function is designed for master data frames used in semi-automatic data pipelines.\n",
            "`source_column` defines the grouping column and `source_ids` define either individual files or whole groups (f.e. for complete sensors) that", 
           "should undergo temporal completion."
            )
        }
    if(!is.null(source_column) && is.null(source_ids)){
      stop("The `source_ids` parameter must be specified if `source_column` is provided. Please specify the ID-code for individual data files or sensors. ")
    }
    if(is.null(source_column) && !is.null(source_ids)){
      stop("The `source_column` parameter must be specified if `source_ids` are provided. Please specify the column in which the `source_ids` information can be found.")
    }
    if (!is.character(source_column)) {
      stop("`source_column` must be a character string. ")
    }
    if (length(source_column) != 1) {
      stop("`source_column` must be a single character string. No character vector. ")
    }
    if (!source_column %in% names(df)) {
      stop(paste0("`source_column` '", source_column, "' not found in `df`."))
    }
    
    # source_ids
    if (!is.character(source_ids)) {
      stop("`source_ids` must be a character string or character vector.")
    }
    # Check if source_ids values exist in source_column
    missing_source_ids <- source_ids[!source_ids %in% df[[source_column]]]
    if (length(missing_source_ids) > 0) {
      stop(paste0(
        "The following `source_ids` values were not found in provided source_column. '",
        source_column, "': ",
        paste(missing_source_ids, collapse = ", "), "."
      ))
    }
    
    
    # Add missing time steps according to the selected character vector
    if (!is.null(source_column) && !is.null(source_ids)) {
      df <- df %>%
        group_by(.data[[source_column]]) %>%
        arrange(.data[[source_column]], .data[[date_column]]) %>%
    
        group_modify(function(.x, .y) {
          #.x is the grouped data frame; .y is the group key containing the group information
          if (.y[[source_column]] %in% source_ids) {
            group_name <- .y[[source_column]] # extraction of the group name and .y contains a sample.
            
            n_original <- nrow(.x) # determine the total amount of records for the user report
    
            timestep_check <- difftime( 
              .x[[date_column]], # end date
              lag(.x[[date_column]]), # previous date. function lag() shifts back the time series.
              units = "mins" # output time difference in minutes
            )
            timestep_check <- as.numeric(timestep_check) # convert difftime object to numeric.
            timestep_check <- timestep_check[!is.na(timestep_check)] # remove first NA value in the vector.
    
            # Intermediate check that more than two records exist. As a requirement for correct timediff calculation.
            if (length(timestep_check) == 0) {
              # 0 because the expected NA generation of difftime have been removed beforehand. Therefore the case of 1 record for this validation is included.
              stop(
                paste0(
                  "Group '",
                  group_name,
                  "' contains fewer than two observations. ",
                  "Temporal verification cannot be performed."
                )
              )
            }
    
            if (all(timestep_check %% time_step_minutes == 0)) {
              # modulo sign %% checking if timestep_check is a multiple of time_step. No rest allowed. Supposed to protect agsinst fractional or irregular time steps.
              
              completed <- tidyr::complete(
                  .x,
                  !!rlang::sym(date_column) := seq(
                    # := tidy evaluation sign to allow dynamic columns (!!date_column) on the left side which usually expects expressions
                    from = min(.x[[date_column]]),
                    to = max(.x[[date_column]]),
                    by = time_step
                  )
                )
              # information collection user report
              n_final <- nrow(completed)
              n_added <- n_final - n_original
              percent_added <- n_added / n_final * 100 
              
              message(
                sprintf(
                  "Group: %s | %d original -> %d final records | Added: %d (%.2f%%)", 
                  # %s = character string, %d = integer value %.2f = float number rounded to two digits.
                  group_name,
                  n_original,
                  n_final,
                  n_added,
                  percent_added
                )
              )
              
              return(completed)
            } else {
              stop(
                paste0(
                  "Input Group '",
                  group_name,
                  "' contains time intervals that are not multiples ",
                  "of the specified 'time_step' ('",
                  time_step,
                  "').",
                  "This occurs when the input data contains fractional time steps or different temporal intervals. ",
                  "Please correct the temporal structure before re-running `complete_timeseries()`. "
                )
              )
            }
          } else {
            return(.x) # return .x if the time step was present it will be returned unchanged.
          }
        }) %>%
        ungroup() # release group selection from group_by mechanism
      
      return(df)
    }
}