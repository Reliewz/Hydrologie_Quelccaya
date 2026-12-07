#======================================================================
# Script name: function_plot_temporal_variability_analysis.R
# Function name: plot_temporal_variability_analysis()
#======================================================================


#' @title Plot temporal variability of hydrometeorological data
#'
#' @description Creates histograms, boxplots and/or time series plots based on the
#' output of [preparation_temporal_variability_analysis()].
#' The resulting ggplot objects can be further customized by the user.
#'
#' @param preparation_result A list returned by
#'   [preparation_temporal_variability_analysis()], containing the data
#'   frames `original_resolution` and `hourly_aggregated`.
#' @param source_column Optional character string specifying the column
#'   identifying individual data sources or measurement stations.
#'   If supplied, time series are grouped and coloured by this column.
#'   If `NULL`, all observations are treated as one time series.
#' @param grouping Optional character vector specifying the grouping
#'   variables. Supported values are `"hour"`, `"month"` and `"period"`.
#'   Up to three unique grouping variables can be supplied.
#'   Grouping affects the boxplot and, when `"period"` is included,
#'   the seasonal histogram.
#' @param plots Character vector specifying which plots to create.
#'   Supported values are `"histogram"`, `"boxplot"` and `"timeseries"`.
#' @param resolution Character string specifying the data resolution.
#'   Must be either `"original"` or `"aggregated"`.
#'   If aggregated data are unavailable, the original-resolution data
#'   are used.
#' @param binwidth Numeric value specifying the bin width of the
#'   histogram. Required when `"histogram"` is included in `plots`.
#'
#' @return A named list containing the requested ggplot objects.
#'   Possible elements are `histogram`, `boxplot` and `timeseries`.
#'   Only plots specified in `plots` are returned.
#'
#' @details
#' Histograms and boxplots display absolute differences, whereas
#' time series plots display signed differences.
#'
#' When `"period"` is included in `grouping`, histograms display
#' seasonal distributions using separate colours for each period.
#' Boxplots use the first grouping variable on the x-axis and
#' additional grouping variables for faceting.
#'
#' @seealso [preparation_temporal_variability_analysis()]
#' @author Kai Albert zwießler
#' @export



plot_temporal_variability_analysis <- function(
    preparation_result,
    source_column,
    grouping = NULL,
    plots = c("histogram", "boxplot", "timeseries"),
    resolution,
    binwidth
){
  
  # Input Validation
  
  # Validation preparation result
  if (!is.list(preparation_result) ||
      !all(c("original_resolution", "hourly_aggregated") %in% names(preparation_result)) ||
      !is.data.frame(preparation_result$original_resolution) ||
      (!is.null(preparation_result$hourly_aggregated) &&
       !is.data.frame(preparation_result$hourly_aggregated))) {
    stop("`preparation_result` must be a valid output from `preparation_temporal_variability_analysis()`.")
  }
  
  # Validation source_column
  if (!is.null(source_column) &&
      (!is.character(source_column) ||
       length(source_column) != 1 ||
       is.na(source_column) ||
       !nzchar(trimws(source_column)))) {
    stop("`source_column` must be a single non-empty character string or NULL.")
  }
  
  # grouping validation
  if(!is.null(grouping)){
  if (!is.character(grouping) ||
      length(grouping) < 1 ||
      length(grouping) > 3 ||
      anyNA(grouping) ||
      any(!nzchar(trimws(grouping))) || # checks whether at least one empty string is present trimws checks for only space bar signs.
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
  }
  
  # validation plots
  if (!is.character(plots) ||
      length(plots) < 1 ||
      length(plots) > 3 ||
      anyNA(plots) || # anyNA works better with more than one option for selection
      any(!nzchar(plots)) ||
      anyDuplicated(plots) ||
      any(!plots %in% c("histogram", "boxplot", "timeseries"))) {
    stop(
      "`plots` must be a character vector containing one to three unique plot types: 'histogram', 'boxplot' or 'timeseries'. "
    )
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
  
  # Binwidth validation
  
  if ("histogram" %in% plots) {
    
    if (missing(binwidth) ||
        !is.numeric(binwidth) ||
        length(binwidth) != 1 ||
        !is.finite(binwidth) ||
        binwidth <= 0) {
      stop(
        "`binwidth` must be a single positive finite numeric value when 'histogram' is selected."
      )
    }
  }
  
  
  # dataset select in consideration when hourly_aggregated = NULL. Selection different temporal resolutions.
  # definition of the different variables
  if(resolution == "aggregated" && !is.null(preparation_result$hourly_aggregated)) {
    
    input_df <- preparation_result$hourly_aggregated
    
    delta_variable <- "hourly_delta"
    abs_delta_variable <- "hourly_abs_delta"
    datetime_variable <- "aggregation_hour"
    }
  
  else{
    input_df <- preparation_result$original_resolution
    
    delta_variable <- "delta"
    abs_delta_variable <- "abs_delta"
    datetime_variable <- "datetime"
  }
  
  unique(input_df$seasonal_information)
  
  # Validation source_column
  if (!is.null(source_column) &&
      !source_column %in% names(input_df)) {
    stop(sprintf("`source_column` '%s' not found in `input_df`.", source_column))
  }
  
  if (!is.null(source_column) &&
      source_column %in% c(datetime_variable, delta_variable, abs_delta_variable)) {
    stop("`source_column` must refer to a different column than the datetime and difference variables.")
  }
  
  # column validation in case period is provided
  # required columns validation
  required_columns <- c(
    "year",
    "month",
    "day",
    "hour"
  )
  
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

  # grouping mechanism
  if(!is.null(grouping)) {
    
    grouped_df <- input_df |>
      group_by(across(all_of(grouping_columns)))
    
  } else {
    
    grouped_df <- input_df
    
  }
  
  # plot section - General plot theme
  plot_theme <- theme_classic() + # theme classic with soft grid
    theme(
      text = element_text(size = 11),
      axis.text = element_text(size = 9),
      axis.title = element_text(size = 10),
      plot.title = element_text(size = 12, face = "bold"),
      panel.grid.major = element_line(
        colour = "grey85",
        linewidth = 0.3
      ),
      panel.grid.minor = element_blank(), # deactivation of secondary grid elements
      legend.position = "right", # position of the legend
      legend.justification = "center"
    )
  
  
  # Histogram section
  if ("histogram" %in% plots) {
    
    histogram <- ggplot(
      data = input_df,
      aes(x = .data[[abs_delta_variable]])
    )
    
    # Seasonal histogram
    if (!is.null(grouping) && "period" %in% grouping) {
      
      histogram <- histogram +
        aes(fill = .data[["seasonal_information"]]) +
        scale_fill_manual(
          values = c(
            "Wet Season" = "steelblue",
            "Dry Season" = "sandybrown"
          )
        ) +
        geom_histogram(
          binwidth = binwidth,
          position = "dodge", # overlap histograms
          alpha = 1,
          colour = "black",
          linewidth = 0.2
        ) +
        labs(fill = "Season")
      
    } else {
      
      # General histogram
      histogram <- histogram +
        geom_histogram(
          binwidth = binwidth,
          fill = "steelblue",
          alpha = 0.8,
          colour = "black"
        )
    }
    
    histogram <- histogram +
      labs(
        title = "Distribution of absolute differences",
        x = "Absolute difference (unit)",
        y = "Count"
      ) +
      plot_theme
  }
  
  
    
  # Boxplot section
  if ("boxplot" %in% plots) {
    
    # Definition of the basic ggplot object depending on grouping
    if (is.null(grouping)) {
      boxplot <- ggplot(
        data = input_df,
        aes(y = .data[[abs_delta_variable]])
      )
    } else {
      boxplot <- ggplot(
        data = input_df,
        aes(
          x = factor(.data[[grouping_columns[1]]]), # groping variable factors used to interpret 0-24 as individual categories
          y = .data[[abs_delta_variable]] # values displayed
        )
      )
    }
    
    # Definition of seasonal fill colours
    if (!is.null(grouping) && "period" %in% grouping) {
      boxplot <- boxplot +
        aes(fill = .data[["seasonal_information"]]) +
        scale_fill_manual( # determination of the colors for seasonal_information categorization
          values = c(
            "Wet Season" = "steelblue",
            "Dry Season" = "sandybrown"
          )
        )
    }
    
    # Creation of the boxplot
    if (is.null(grouping) || !"period" %in% grouping) {
      boxplot <- boxplot +
        geom_boxplot(
          outlier.colour = "black",
          outlier.alpha = 0.8,
          outlier.size = 1.5,
          colour = "black",
          fill = "steelblue",
          staplewidth = 0.5
        ) +
        labs(
          title = "Distribution of absolute differences",
          x = if (is.null(grouping)) NULL else grouping_columns[1], # displays the grouping variable if specified.
          y = "Absolute difference (unit)",
        ) +
        plot_theme
      
    } else {
      boxplot <- boxplot +
        geom_boxplot(
          outlier.colour = "black",
          outlier.alpha = 0.8,
          outlier.size = 1.5,
          colour = "black",
          staplewidth = 0.5
        ) +
        labs(
          title = "Distribution of absolute differences",
          x = if (is.null(grouping)) NULL else grouping_columns[1], # displays the grouping variable if specified.
          y = "Absolute difference (unit)",
          fill = "Season"
        ) +
        plot_theme
    }
     
    
    # Faceting by additional grouping variables
    if (!is.null(grouping) && length(grouping_columns) > 1) { # if more grouping variables are chosen face_wrap is used for grouping.
      boxplot <- boxplot +
        facet_wrap(
          reformulate(grouping_columns[-1]) # -1 removes first grouping variable as it is chosen for the x-achsis already.
          # reformulate generates a formula for facet_wrap ~grouping_columns
        )
    }
  }
  
  # Timeseries section
  if ("timeseries" %in% plots) {
    
    # Creation of the basic timeseries object
    timeseries <- ggplot(
      data = input_df,
      aes(
        x = .data[[datetime_variable]],
        y = .data[[delta_variable]]
      )
    )
    
    # Grouping and colouring by measurement station
    if (!is.null(source_column)) {
      timeseries <- timeseries +
        aes(
          group = .data[[source_column]],
          colour = .data[[source_column]]
        )
    }
    
    # Creation of the timeseries plot
    timeseries <- timeseries +
      geom_line(
        linewidth = 0.4
      ) +
      labs(
        title = "Temporal development of differences",
        x = "Date",
        y = "Difference (unit)",
        colour = "Identifier"
      ) +
      plot_theme
  }
  
  # Return selected plots
  plot_list <- list()
  
  if ("histogram" %in% plots) {
    plot_list$histogram <- histogram
  }
  
  if ("boxplot" %in% plots) {
    plot_list$boxplot <- boxplot
  }
  
  if ("timeseries" %in% plots) {
    plot_list$timeseries <- timeseries
  }
  
  return(plot_list)

}