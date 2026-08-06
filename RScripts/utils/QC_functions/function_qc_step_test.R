#======================================================================
# Script name: function_step_test.R
# Function name: qc_step_test()
#======================================================================

#' @title Step Test - Quality control to detect abrupt shifts in consecutive observations
#' 
#' @description 
#' Step test using the range metric to detect abrupt shifts of the previous and present time step.
#' A sliding window approach is used to examine the values of a data set. The present value (value in question) is flagged if a pre-defined \code{threshold}
#' value is exceeded.
#'
#' @details  
#' The function is able to process multi-sensor data sets where individual files or whole sensor groups are identified via a grouping column (e.g. Source.Code or ID).
#' The function can also be applied on a single data frame without identifier by not providing \code{source_column} and \code{source_ids}.
#' 
#' The sliding window has to fully form before any outputs are generated. This results in the labeling of the first value for each data set as \code{NA}.
#' 
#' The function uses a sliding window with a fixed range of two. Comparing previous and present observations.
#' When a new temporal window is formed, some values can not be tested. Therefore, they will be reported in \code{$untested_values} for manual review.
#' This also occurs after a series of \code{NA} values when the value in question is an actual measurement value. This case is also encompassed
#' inside the \code{$untested_values} report.
#' 
#' The test can be executed even if the time series contains \code{NA} values. NA handling is executed as following:
#' 1. Reported is if the test could not have been executed, resulting in a labeled \code{NA} in the generated column \code{<var>_step_exceeded}. 
#' This case is then reported in \code{$untested_values}.
#' This is the case when either the sliding window is not fully formed or the previous window slot \code{NA}.
#' 2. If the value in question is \code{NA} the function continues, no reporting takes place.
#' 3. For the edge-case when all values of a measurement variable within a given group are \code{NA}. The function returns \code{NA} in the final summary 
#' for this group's statistic.
#' 
#' Individual \code{thresholds} can be assigned \code{NULL} inside the named list provided to the \code{thresholds} parameter. An example is demonstrated below.
#' The function automatically filters these measurement variables and deploys a warning message that the respective variables will be skipped and not
#' be covered by the test. 
#' 
#' The Function itself does not apply QC flags. The output of this function can be used as the input for \code{apply_qc_flags} to apply QC flags. (see below)
#' 
#' @note 
#' 
#' The \code{thresholds} parameter is a named list and to maintain its structure is mandatory! 
#' The names have to match the column names of the tested measurement variables in \code{df}. 
#' Additionally, each element must be a of type \code{numeric}.
#' 
#' The test is failed if the step between the previous value and the value in question > \code{thresholds} value defined for this measurement variable.
#' If the calculated step and the \code{threshold} value are equal, the test is passed.
#' 
#' The function can be applied on a single file or station or on a master data frame containing multiple sensors separated with an identifier.
#' If no \code{source_column} and \code{source_ids} are specified the function is applied to the whole \code{df}. Please note that this can lead to
#' undesired outputs when applied on a master data frame.
#' If a master data frame is used as input, \code{source_column} and \code{source_ids} need to be specified.
#' 
#' The same row can appear in \code{$data} and \code{$untested_values}. This is not an error but a possible test outcome. 
#' As the test is variable-based, inside the same row different outcomes for different measurement variables are possible.
#' (e.g. an untested value can occur while values from another variable failed the test.
#' 
#' @param df master data frame, data frame or tibble
#' @param date_column Character string. Column which contains the temporal information for the time series has to be of type \code{POSIXct}.
#' Used for sort mechanism for final report in $data.
#' @param thresholds Named list with numeric scalar with the length 1 or \code{NULL}. The names of the named list has to match the column name of the respective measurement 
#' variable in \code{df}.
#' The exact match is important as the names define the selection process of the measurement variable which should undergo the test.
#' See the example provided at the end of the roxygen2 documentation on how to structure the input for this variable.
#' @param source_column Character string. Specifying the column that contains the values provided in \code{source_ids}.
#' "source_column" and "source_ids" are interdependent.
#' @param source_ids Character string or vector defining the groups that should undergo the test. 
#' Values usually represent file identifiers (f.e. Source.Code or Sensor ID).
#' Individual files of a master data frame can be selected by providing a character vector containing their source name or another clear identifier. 
#' This enables testing of complete hydrological sensors or meteorological stations by providing a shared identification ID describing the whole sensor group.
#' 
#' @return list with a data frame containing the rows who failed the test, summary report on how many values have been detected by the test and a untested value part
#' containing the rows where at least one value could not be tested.
#' The generated data frame can then be used for further flagging workflows.
#'  \describe{
#'    \item{$data}{Contains all records where at least one measurement variable did not pass the test. The variable that did not pass the test
#'       is marked as \code{TRUE} in the respective column that ends with \code{<var>_step_exceeded}.}
#'    \item{$detection_summary}{Contains further information how many values for each measurement variable have been detected.
#'       On a group level (if \code{source_column} & \code{source_ids} are provided) or for the entire data frame (if not), \code{n_total_tested} reports the total 
#'       number of tested values across all measurement variables ignoring \code{NA}.
#'       \code{n_total_detected} the total number of values that did not pass the test. 
#'       \code{pct_total_detected} the respective percentage from the previous two. (Detected values compared to the total number of examined values). 
#'       These three column names are used identically in both scenarios (grouped and single data frame).
#'       On a per-variable level, \code{n_group_<var>} reflects the total number of values of the respective variable.
#'       \code{n_detected_<var>} is the total amount of detected values for the respective variable.
#'       \code{pct_detected<var>} is the percentage of the detected values in relation to the total number of values examined. 
#'       All three metrics are reported for each measurement variable individually (e.g. \code{n_detected_Abs_pres}, \code{pct_detected_Abs_pres}). 
#'       In all statistics, rows or values where \code{NA} occurs inside the respective measurement column(s) are excluded from this calculation.} 
#'    \item{$untested_values}{Contains the rows where at least one variable could not be tested. This is caused due to the case when:
#'       1. The value in question dictated by the sliding window is an actual measurement value and the previous slot is \code{NA}.
#'       2. The sliding window is not fully formed. usually the case for the first value in a data set.
#'       The variable causing the threshold violation can be identified, as it is marked as \code{NA} in the column \code{<var>_not_tested}.}
#'  }
#'  
#' @references Approach for the sliding time window and first threshold benchmarks are adopted here:
#' Zahumenský, Igor, 2004. - Guidelines on Quality Control Procedures for Data from Automatic Weather Stations,
#' Chapter 2 - BASIC QUALITY CONTROL PROCEDURES b) Page 6.
#' Slovak Hydrometeorological Institute, Slovakia. 
#' Originally published in: 
#' WMO, 1993: WMO Guide on Global Data Processing System (WMO-No. 305).
#' World Meteorological Organization, Geneva, No. 305,
#' VI.1-VI.27, ISBN: 92-63-13305-0 
#' 978-92-63-13305-2.
#' 
#' @export
#' 
#' @author Kai Albert Zwießler
#' @seealso Documentation Workflow suggestion using the generated test result with other functions:
#' \code{\link{apply_qc_flags}} to assign the respective QC flags using the generated \code{$data} &
#' \code{\link{log_qc_decisions}} to generate a log file containing valuable information about the process and framework conditions.
#' @examples Example on how to structure the named list for the \code{thresholds} parameter. The names have to match the measurement column in \code{df}.
#' \dontrun{
#' my_thresholds <- list(
#'   AirTC    = 3,
#'   RH       = 15,
#'   Wind_gust = NULL)
#' qc_step_test(df = my_data, thresholds = my_thresholds)}

qc_step_test <- function(df, 
                        date_column = NULL, 
                        thresholds = NULL, 
                        source_column = NULL, 
                        source_ids = NULL){
  
  # --- Input validation
  if (!is.data.frame(df)) {
    stop("`df` must be a data.frame or tibble.")
  }
  
  # date column validation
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
    stop(sprintf("The column '%s' must be of type POSIXct.", date_column))
  }
  
  # thresholds validation
  if (is.null(thresholds)) {
    stop(
      "The threshold parameter must be provided within a named numeric vector. Please specify the `thresholds` parameter according to the following scheme\n",
      "{Exact name of the column of the measurement variable in `df` = threshold value} e.g\n",
      "c(AirTC = 3, RH = 10), (...). "
    )
  }
  
  if (is.null(names(thresholds))) {
    stop(
      "The threshold parameter must be provided within a named numeric vector. Please specify the `thresholds` parameter according to the following scheme\n",
      "{Exact name of the column of the measurement variable in `df` = threshold value} e.g\n",
      "c(AirTC = 3, RH = 10), (...). "
    )
  }
  
  if (!is.list(thresholds)) {
    stop(
      "The `thresholds` parameter must be a list. "
    )
  }
  
  if (anyDuplicated(names(thresholds))) {
    stop(
      "The names inside the named list contain duplicates. Please specify one name for each measurment variable.\n",
      "{Exact name of the column of the measurement variable in `df` = threshold value} e.g\n",
      "list(AirTC = 3, RH = 10), (...)). "
    )
  }
  
  missing_threshold_values <- names(thresholds)[purrr::map_lgl(thresholds, ~ is.null(.x))] # map_lgl iterates over thresholds and provides a logical vector where 
  #the condition
  if(length(missing_threshold_values) > 0) {
    warning(
      paste0("For the following variables no threshold value is specified:\n",
             paste(missing_threshold_values, collapse = ", "), ".",
             "The test will continue and the respective variables will be skipped and therefore not be part of the test. "
      )
    )
  }
    
    # filter thresholds where value = NULL
    thresholds_valid <- purrr::compact(thresholds) # creating thresholds_valid by filtering the NULL thresholds and variables
  
  
  if (!purrr::every(thresholds_valid, ~ is.numeric(.x) && length(.x) == 1)) { # every checks if every element of that list full-fills the condition.
    stop(
      "The values inside the `thresholds` parameter list must be of type numeric and length 1. Please specify only one threshold value."
    ) 
  }
  
  if (any(thresholds_valid <= 0)) {
    stop("thresholds must be  > 0. ")
  }
  
  #extract missing column names in the configuration list
  missing_names_measurement_columns <- names(thresholds)[!names(thresholds) %in% names(df)] # extraction of the names inside thresholds which are not inside df.
  # "!" used to extract the missing ones. names(thresholds)[] used to extract specifically the names of the result instead of a TRUE/FALSE logical vector.
  if (length(missing_names_measurement_columns) > 0) {                                                   
    stop(
      paste0("The following names of measurement variables, specified in the `thresholds` parameter do not match the names of the columns in `df`\n",
             "for the respective measurement variables.: ",
             paste(missing_names_measurement_columns, collapse = ", "), "."
      ))
  }
  
  # source_column and source_ids
  
  if(!is.null(source_column) && is.null(source_ids)){
    stop("The `source_ids` parameter must be specified if `source_column` is provided. Please specify the ID-code for individual data files or sensor groups. ")
  }
  if(is.null(source_column) && !is.null(source_ids)){
    stop("The `source_column` parameter must be specified if `source_ids` are provided. Please specify the column in which the `source_ids` information can be found.")
  }
  if (!is.null(source_column) && !is.character(source_column)) {
    stop("`source_column` must be a character string or NULL.")
  }
  if (!is.null(source_ids) && !is.character(source_ids)) {
    stop("`source_ids` must be a character string or character vector.")
  }
  if (!is.null(source_column) && length(source_column) != 1) {
    stop("`source_column` must be a single character string. No character vector. ")
  }
  if (!is.null(source_column) && !source_column %in% names(df)) {
    stop(paste0("`source_column` '", source_column, "' not found in `df`."))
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
  
  # filter condition for the master data frame workflow
  if(!is.null(source_column) && !is.null(source_ids)){
    # filter the required source_ids
    filtered_df <- df |> 
      filter(.data[[source_column]] %in% source_ids) |> 
      # preparing the use of slider package with group_by mechanism and sort mechanism for date column
      group_by(.data[[source_column]]) |>
      arrange(.data[[source_column]], .data[[date_column]])
  
  
  
  marked_detections_df <- filtered_df |>
    mutate( # uses the output of the across() function to generate a column for each variable in names(thresholds). The name is provided by .names.
      across(
        .cols = names(thresholds_valid),
        .fns = ~ slider::slide_lgl( # slide_dbl function as the function argument for across to run for every measurement variable
          .x = .x, # .x the vector from the across command. means the current variable.
          # "." convention as placeholder to separate the operational area of across and slider_dbl placeholder
          .f = ~ if(any(is.na(.))) { # NA check before the statistical metric is calculated. For the cases 
            # last and first values of the windows = NA. Return NA.
            NA
          }else {
            max(., na.rm = TRUE) - min(., na.rm = TRUE) > thresholds_valid[[cur_column()]] # cur_column get the name of the variable 
          #currently processed 
          #accessing the set threshold for comparison with [[]] as the variable is resolved
          # . as we still operate inside the sliding window. How many values are inside the sliding window.
          },
          .before = 1,
          .after = 0,
          .complete = TRUE),
        .names = "{.col}_step_exceeded"
      )
    ) |> 
    ungroup()
  
  
  # Reporting section
  marked_detections_df <- marked_detections_df |>
    mutate(
      across(
        .cols = ends_with("_step_exceeded"),
        .fns = ~ {
          original_col <- stringr::str_remove(cur_column(), "_step_exceeded")
          is.na(.x) & !is.na(marked_detections_df[[original_col]])
        },
        .names = "{stringr::str_remove(.col, '_step_exceeded')}_not_tested"
      )
    )
  
  
  # $data filter
  untested_values <- marked_detections_df |>
    filter(
      if_any(
        .cols = ends_with("_not_tested"), # Column selection scheme using the end of the column names defined in .names above to select the columns
        # containing the detection information generated from the marked_detections_df pipeline.
        .fns = ~ .x #Report all rows that could not have been tested = TRUE
      )
    )
  
  detected_records <- marked_detections_df|>
    filter(
      if_any(
        .cols = ends_with("_step_exceeded"), # Column selection scheme using the end of the column names defined in .names above to select the columns
        # containing the detection information generated from the marked_detections_df pipeline.
        .fns = ~ !is.na(.x) & .x # Stores the values in detected_records that are detected by the test (TRUE) and not NA.
      )
    )
  
  detection_summary <- marked_detections_df |> 
    group_by(.data[[source_column]]) |> 
    summarise( # summarise always summarises the row-based results and expresses them in a number.
      n_total_tested     = sum(!is.na(c_across(ends_with("_step_exceeded")))), #c_across to aggregate the statistics over multiple columns. Counts TRUE and FALSE
      n_total_detected   = sum(c_across(ends_with("_step_exceeded")), na.rm = TRUE), # na.rm ignores NA to achieve a calculation result. Counts only TRUE
      pct_total_detected = if_else( # additional condition in case of NA series inside a certain group. prevent divide by 0.
        n_total_tested > 0,
        round(n_total_detected / n_total_tested * 100, digits = 2),
        NA_real_
      ),
      
      across( #Entering variable specific reporting workflow using across()
        .cols = ends_with("_step_exceeded"),
        .fns = list(
          n_group          = ~ sum(!is.na(.x)),
          n_detected       = ~ sum(.x, na.rm = TRUE), # sum for all records inside a certain group that are TRUE (detected)
          pct_detected     = ~ round(sum(.x, na.rm = TRUE) / sum(!is.na(.x)) * 100, digits = 2)),
        .names = "{.fn}_{.col}"
      )
    ) |> 
    rename_with(~ stringr::str_remove(.x, "_step_exceeded"), .cols = contains("_step_exceeded")) |> # remove the _CVE content from the column names
    ungroup()
  
  total_tested   <- sum(detection_summary$n_total_tested)
  total_detected <- sum(detection_summary$n_total_detected)
  total_pct      <- round(total_detected / total_tested * 100, digits = 2)
  
  message(
    paste0(
      "Step test has been executed successfully ✓.\n",
      "In total '", total_tested, "' values have been examined.\n",
      "From which '", total_detected, "' values failed the test.\n",
      "This makes a total percentage of '", total_pct, "'%.\n\n", 
      "Check detection_summary in the generated list inside the global environment ",
      "for a detailed description for each measurement value.\n\n", 
      "The $data point inside this list shows all rows where at least one\n ",
      "measurement value has failed the test.\n",
      "$coverage_problems shows the values which have not been tested, due to NA values inside the window. "
    )
  )
  
  return(list(
    data = detected_records,
    detection_summary = detection_summary,
    untested_values = untested_values
  ))
  
  
  }else{
    arranged_df <- df |> 
    arrange(.data[[date_column]])
    
  
    marked_detections_df <- arranged_df |>
      mutate( # uses the output of the across() function to generate a column for each variable in names(thresholds). The name is provided by .names.
        across(
          .cols = names(thresholds_valid),
          .fns = ~ slider::slide_lgl( # slide_dbl function as the function argument for across to run for every measurement variable
            .x = .x, # .x the vector from the across command. means the current variable.
            # "." convention as placeholder to separate the operational area of across and slider_dbl placeholder
            .f = ~ if(any(is.na(.))) { # NA check before the statistical metric is calculated. For the cases 
              # last and first values of the windows = NA. Return NA.
              NA
            }else {
              max(., na.rm = TRUE) - min(., na.rm = TRUE) > thresholds_valid[[cur_column()]] # cur_column with [[]] gets the resolved threshold value for the respective name
              # of the measurement variable currently processed 
              # accessing the set threshold for comparison.
              # . as we still operate inside the sliding window. How many values are inside the sliding window.
            },
            .before = 1,
            .after = 0,
            .complete = TRUE),
          .names = "{.col}_step_exceeded"
        )
      )
    
    # Reporting section
    
    # Check if NA in columns step exceeded and original value not NA.
    marked_detections_df <- marked_detections_df |>
      mutate(
        across(
          .cols = ends_with("_step_exceeded"),
          .fns = ~ {
            original_col <- stringr::str_remove(cur_column(), "_step_exceeded")
            is.na(.x) & !is.na(marked_detections_df[[original_col]])
          },
          .names = "{stringr::str_remove(.col, '_step_exceeded')}_not_tested"
        )
      )
    
    # untested values
    untested_values <- marked_detections_df |>
      filter(
        if_any(
          .cols = ends_with("_not_tested"), # Column selection scheme using the end of the column names defined in .names above to select the columns
          # containing the detection information generated from the marked_detections_df pipeline.
          .fns = ~ .x #Report all rows that could not have been tested = TRUE
        )
      )
    
    # $data filter
    detected_records <- marked_detections_df|>
      filter(
        if_any(
          .cols = ends_with("_step_exceeded"), # Column selection scheme using the end of the column names defined in .names above to select the columns
          # containing the detection information generated from the marked_detections_df pipeline.
          .fns = ~ !is.na(.x) & .x # Stores the values in detected_records that are detected by the test (TRUE) and not NA.
        )
      )
    
    detection_summary <- marked_detections_df |>
      summarise( # summarise always summarises the row-based results and expresses them in a number.
        n_total_tested     = sum(!is.na(c_across(ends_with("_step_exceeded")))), #c_across to aggregate the statistics over multiple columns and rows. Counts TRUE and FALSE
        n_total_detected   = sum(c_across(ends_with("_step_exceeded")), na.rm = TRUE), # na.rm ignores NA to achieve a calculation result. Counts only TRUE
        pct_total_detected = if_else( # additional condition in case of NA series inside a certain group. prevent divide by 0.
          n_total_tested > 0,
          round(n_total_detected / n_total_tested * 100, digits = 2),
          NA_real_
        ),
        
        across( #Entering variable specific reporting workflow using across()
          .cols = ends_with("_step_exceeded"),
          .fns = list(
            n_group          = ~ sum(!is.na(.x)),
            n_detected       = ~ sum(.x, na.rm = TRUE), # sum for all records inside a certain group that are TRUE (detected)
            pct_detected     = ~ round(sum(.x, na.rm = TRUE) / sum(!is.na(.x)) * 100, digits = 2)),
          .names = "{.fn}_{.col}"
        )
      ) |> 
      rename_with(~ stringr::str_remove(.x, "_step_exceeded"), .cols = contains("_step_exceeded")) # remove the _CVE content from the column names
    
    message(
      paste0(
        "In total '", detection_summary$n_total_tested, "' values have been examined.\n",
        "From which '", detection_summary$n_total_detected, "' values failed the test.\n",
        "This makes a total percentage of '", detection_summary$pct_total_detected, "'%.\n\n", 
        "Check detection_summary in the generated list inside the global environment ",
        "for a detailed description for each measurement value.\n\n", 
        "The $data point inside this list shows all rows where at least one\n ",
        "measurement value has failed the test.\n",
        "$coverage_problems shows the values which have not been tested, due to NA values inside the window. "
      )
    )
    
    return(list(
      data = detected_records,
      detection_summary = detection_summary,
      untested_values = untested_values
    ))
    
  }
}