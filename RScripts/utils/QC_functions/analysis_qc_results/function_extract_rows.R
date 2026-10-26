#======================================================================
# Script name: function_extract_rows.R
# Function name: extract_rows()
#======================================================================

#' @title Extracting rows posterior and prior to a selected baseline.
#' 
#' @description 
#' The function is designed to help with the analysis of episodes of low variability detected with \code{\link{qc_persistence_test}}.
#' Since the flagged row is related to the previous rows, set with the window parameter in \code{\link{qc_persistence_test}}, this function
#' allows to extract the temporal subset of a data frame around a specified anchor value. The anchor is identified using \code{anchor_col} and
#' \code{anchor_value}. A defined number of preceding rows and a defined number of rows including the anchor and following rows can be extracted.
#'
#' @details 
#' The mechanism to set a baseline with \code{anchor_col} and \code{anchor_value} is bound to the column containing the date and time information
#' in \code{POSIXct} format. The function assumes that this conversion steps have been executed beforehand.
#' 
#' Sorting logic: \code{df} must be sorted in ascending order by \code{anchor_col}. Master data frames cannot be processed with this function.
#' The operator has to filter the required data set beforehand, using an additional station identifier (like ID or Source.Code).
#' 
#' The function validates that \code{anchor_col} and \code{anchor_value} have the same timezone. The same timezone is therefore required.
#' 
#' @note 
#' This function can be used in a loop when providing a data frame that contains all rows serving as the baseline information.
#' 
#' In case the selected number of the parameters \code{pre_window} and \code{post_window} exceeds the number of available rows within the data set
#' the function stops with an error message.
#' 
#' When using this function to analyse episodes of \code{\link{persistence_test}}
#' 1. The start value of the episode can be chosen as the anchor.
#' 2. it is suggested to extract more rows with \code{post_window}than the length of the episode to evaluate the step after a potential sensor freeze.
#' 
#' As this function is part of the pipeline framework it is assumed that the time series has already been completed and contains no missing time steps.
#' This assumption arises from the function design which extracts a number of rows before and after a selected baseline. The operator has to assure
#' that this rows are consecutive time steps.
#' To fill temporal gaps, see \code{\link{complete_timeseries}}.
#' 
#' @examples
#' # ---- Minimal example on a small, self-contained data set ----
#' # Illustrates a single extraction: one baseline row, with a defined
#' # number of preceding and following rows.
#' df <- data.frame(
#'   Date = seq(as.POSIXct("2025-01-01 00:00", tz = "UTC"), by = "15 min", length.out = 10),
#'   value = 1:10
#' )
#'
#' result <- extract_rows(
#'   df = df,
#'   anchor_col = "Date",
#'   anchor_value = as.POSIXct("2025-01-01 01:00", tz = "UTC"),
#'   pre_window = 2,
#'   post_window = 2
#' )
#'
#' result
#' attr(result, "anchor_value")   # baseline timestamp used for this extraction
#' attr(result, "anchor_index")   # row index of the baseline within `df`
#'
#' \dontrun{
#' # ---- Pipeline context: batch extraction with purrr::map() ----
#' # Used to inspect the results of `persistence_test()`: for each flagged
#' # episode listed in `final_sample`, the surrounding rows are extracted
#' # from the full data set for closer analysis.
#' #
#' # `final_sample` provides, per row, one episode:
#' #   - Start_date: POSIXct timestamp of the episode's baseline (first flagged row)
#' #   - n_episode:  length of the episode in rows
#' #
#' # Window sizing:
#' #   - pre_window = 4: at a 15-minute time step, this covers a full hour
#' #     together with the baseline row itself (5 rows = 1 hour). These are
#' #     exactly the preceding values that contributed to the persistence flag,
#' #     so they are always extracted alongside the baseline.
#' #   - post_window = n_episode + 3: extracts all rows belonging to the
#' #     episode itself, plus a small buffer of 3 additional rows to inspect
#' #     whether the sensor recovers after the flagged episode ends.
#' extracted_episodes <- purrr::map(
#'   1:nrow(final_sample), \(i) {
#'     # `cfg` holds one row of `final_sample`, i.e. one episode's
#'     # baseline timestamp and episode length
#'     cfg <- final_sample[i, ]
#'
#'     # `extract_rows()` performs the actual extraction for this one
#'     # episode; `map()` repeats this call for every row in `final_sample`
#'     # and collects the results into a list
#'     extract_rows(
#'       df = evaluation_persistence15_flags,
#'       anchor_col = "Date",
#'       anchor_value = cfg$Start_date,
#'       pre_window = 4,
#'       post_window = cfg$n_episode + 3
#'     )
#'   }
#' )
#' }
#' 
#' @param df data frame or tibble
#' @param anchor_col Character string. Name of the column which contains the anchor information. The Date column can be suitable for this.
#' @param anchor_value A single \code{POSIXct} value identifying the baseline row. Must match one, and exactly one, value in \code{anchor_col}
#' and use the same time zone. Character input (e.g. \code{"2025-04-22 15:15:00"}) is not accepted directly and must be converted beforehand, e.g. 
#' with \code{as.POSIXct(x, tz = "...")}, using the same time zone as the column referenced by \code{df[[anchor_col]]}.
#' @param pre_window Single non-negative integer. Number of rows to extract prior to the baseline set with the combination of \code{anchor_col} and
#' \code{anchor_value}.
#' @param post_window Single non-negative integer. Number of rows to extract including the baseline row identified by the combination of
#' \code{anchor_col} and \code{anchor_value}. Need to be set to 1 if you want to extract the specific anchor as well
#' 
#' @return A data frame (or tibble, matching the structure of the original \code{df}). containing the extracted rows, i.e. the baseline row identified
#' by \code{anchor_value} together with the number of preceding rows defined with \code{pre_window} and number of following rows with \code{post_window}
#' All original columns are preserved.
#'   The returned object carries two attributes, which remain attached even if the
#'   package is later separated from other extracted packages (e.g. when stored in a list):
#'   \describe{
#'     \item{\code{anchor_value}}{The value inside \code{anchor_col} used to identify the baseline row for this extraction, 
#'     accessible via \code{attr(x, "anchor_value")}.}
#'     \item{\code{anchor_index}}{The row index of the baseline row within the original \code{df}, accessible via \code{attr(x, "anchor_index")}.}
#'   }
#' @author Kai Albert Zwießler
#' 
#' @export



extract_rows <- function(
    df,
    anchor_col = NULL,
    anchor_value = NULL,
    pre_window = NULL,
    post_window = NULL){
  
  
  # --- Input validation
  if(!is.data.frame(df)) {
    stop("`df` must be a data.frame or tibble. ")
  }
  
  
  # anchor_col validation
  if (is.null(anchor_col)) { 
    stop("The `anchor_col` parameter must be specified\n",
         "Please specify the column in which the `anchor_value` information can be found. For time series data this can be the Datetime column. ") }
  
  if (!is.character(anchor_col) || length(anchor_col) != 1) {
    stop(
      "`anchor_col` must be a single character string not a character vector."
    )
  }
  if (!anchor_col %in% names(df)) {
    stop(paste("`anchor_col`", anchor_col, "not found in `df`."))
  }
  
  if (!inherits(df[[anchor_col]], "POSIXct")) {
    stop(sprintf("The column '%s' must be of type POSIXct.", anchor_col))
  }
  
  if(is.unsorted(df[[anchor_col]])){
    stop("The data frame needs to be sorted to extract consecutive rows. Use a sort mechanism involving `anchor_col`. ")
  }
  
  # anchor_value
  if (is.null(anchor_value)) { 
    stop("The `anchor_value` parameter must be specified\n",
         "Please provide an identifier of the rows, serving as the baseline for extraction. For time series data this can be the Datetime in POSIXct format. ") }
  
  if (!inherits(anchor_value, "POSIXct") || length(anchor_value) != 1) {
    stop(sprintf(
      "`anchor_value` must be POSIXct of length 1, but is class '%s' of length %d.", #%s for text %d for whole numbers
      class(anchor_value)[1], length(anchor_value) # index [1] as POSIXct is selected instead of POSIXt
    ))
  }
  
  # time zone check: warn if the zone of `anchor_value` and `anchor_col` differ,
  # or if either one is not set explicitly since a empty tzone assumes system time zone
  tz_col   <- attr(df[[anchor_col]], "tzone")
  tz_value <- attr(anchor_value, "tzone")
  
  if (is.null(tz_col))   tz_col   <- "" 
  if (is.null(tz_value)) tz_value <- ""
  
  if (!identical(tz_col, tz_value) || !nzchar(tz_col) || !nzchar(tz_value)) {
    warning(paste0(
      sprintf("Time zone of `anchor_value` ('%s') and `%s` ('%s') differ or are not set explicitly. ",
              ifelse(nzchar(tz_value), tz_value, "system time zone"),
              anchor_col,
              ifelse(nzchar(tz_col), tz_col, "system time zone")),
      "Make sure both use the same, explicitly set time zone."
    ))
  }
  
  if (is.na(anchor_value)) {
    stop("The `anchor_value` is NA. This can be an indication that an error occured during the conversion process. ")
  }
  
  
  # pre_window validation
  if(is.null(pre_window)){
    pre_window <- 0 # if the variable is NULL it gets treated as 0 to summarize both cases for the input validation
  }
  
  if(!is.numeric(pre_window) || length(pre_window) != 1){
    stop("`pre_window` has to be a single, positive numeric value. ")
  }
  
  if (is.na(pre_window)) {
    stop("The `pre_window` value cannot be NA. It must be NULL, 0 or any positive numeric value")
  }
  
  if(pre_window < 0){
    stop("`pre_window` needs to be a positive number." )
  }
  
  if(pre_window %% 1 != 0){
    stop("`pre_window` has to be a whole number (share of natural/counting numbers) fractions and decimal number are not allowed. ")
  }
  
  
  # post window validation
  if(is.null(post_window)){
    post_window <- 0 # if the variable is NULL it gets treated as 0 to summarize both cases for the input validation
  }
  
  if(!is.numeric(post_window) || length(post_window) != 1){
    stop("`post_window` has to be a single, positive numeric value. ")
  }
  
  if (is.na(post_window)) {
    stop("The `post_window` value cannot be NA. It must be NULL, 0 or any positive numeric value")
  }
  
  if(post_window < 0){
    stop("`post_window` needs to be a positive number." )
  }
  
  if(post_window %% 1 != 0){
    stop("`post_window` has to be a whole number (share of natural/counting numbers) fractions and decimal number are not allowed. ")
  }
  
  
  # pre_window and post_window combinations
  if(pre_window == 0 && post_window == 0){
    stop("`pre_window` and `post_window` cannot be NULL or 0 at the same time. Please specify at least one of the Parameters to extract rows. ")
  }
  
  #search
  anchor_index <- which(df[[anchor_col]] == anchor_value)
  
  #interpretation
  if(length(anchor_index) == 0){
    stop(sprintf("In the column: %s, no value has been found, matching %s. ",
    anchor_col, format(anchor_value, "%Y-%m-%d %H:%M:%S %Z")))
  }
  
  if (length(anchor_index) > 1) {
    stop(paste0(
      sprintf("%d findings match the provided value inside %s. ",
              length(anchor_index), anchor_col),
      "This can be caused by duplicates from the chosen identifier.\n",
      "Please select a unique identifier."
    ))
  }
  
  
  #extraction
  #calculation of start-/ and end row
    start <- anchor_index - pre_window 
    end <- anchor_index + post_window - 1
  
  # boundary conditions
    if(start < 1){
      stop(sprintf("The defined length of the window: %d, set with the parameter `pre_window` exceeds the number of available rows: %d at the beginning of the data set",
                   pre_window, anchor_index - 1), "\nPlease adjust the parameter according to the available rows before the set baseline and re-run the function. ")
    }
    
    if(end > nrow(df)){
      stop(sprintf("The defined length of the window: %d, set with the parameter `post_window` exceeds the number of available rows: %d towards the end of the data set",
                   post_window, nrow(df) - anchor_index), "\nPlease adjust the parameter according to the available rows after the set baseline and re-run the function. ")
    }
    
    
   #sequence extraction
  extracted_rows <- df[start:end, ]
  
  # attach metadata as attributes, so each extracted package stays
  # identifiable even when separated from the original trigger list
  attr(extracted_rows, "anchor_value") <- anchor_value
  attr(extracted_rows, "anchor_index") <- anchor_index
  
  return(extracted_rows)
}