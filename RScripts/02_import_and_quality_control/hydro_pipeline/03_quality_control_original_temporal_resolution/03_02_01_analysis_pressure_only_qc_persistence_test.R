#======================================================================
# Script name: 03_02_01_analysis_pressure_only_qc_persistence_test.R
# Goal(s): 
# Analyze, visualize absolute pressure records of barometer data set 15 min time step
# Author: Kai Albert Zwießler
# Date: 2026.10.26
# Input Data set:
  # hydro results persistence test 15
  # data_hydro15_persistence_test_flagged
  # Pipeline Hydro Configuration

# Output: 
# Knowledge about the range of temperature deviation.
#======================================================================
source("RScripts/utils/QC_functions/analysis_qc_results/function_extract_rows.R")

#preliminary config
HYDRO_DATAFRAME_PREP_CONFIG <- list(
  MEASUREMENT_COLUMNS = "Abs_pres",
  JOIN_RESULT_SELECTION = c("Date", "Abs_pres_CVE", "Temp_CVE"),
  DROP_COLUMNS = c("Host_connected", "Connection_on", "Data_end", "COMPLETENESS_TEST", "Connection_off", "ID")
)

# preparation of the relevant columns from test results. Merging the information flagged df with test results

detection_information <- hydro_results_persistence_test[[1]] |> 
  select(all_of(HYDRO_DATAFRAME_PREP_CONFIG$JOIN_RESULT_SELECTION))  # preparation of the relevant columns for the join. excluding coverage problems.
# filter only the barometer data set
# Join test information together with the flagged master data frame into a new data frame used for evaluation.  

evaluation_persistence15_flags <- data_hydro15_persistence_test_flagged |>
  filter(Source.Code %in% HYDRO_QC_CONFIG$PERSISTENCE_TEST15$SOURCE_IDS) |> # %in% instead of == to keep all values.
  select(-all_of(HYDRO_DATAFRAME_PREP_CONFIG$DROP_COLUMNS)) |> # all_of used to evaluate a character vector instead of single column name
  left_join(detection_information, join_by(Date)
  )

# -------------------------------------------------
# Building episodes of constant pressure
# -------------------------------------------------

hydro_CVE <- evaluation_persistence15_flags |>
  group_by(Source.Code) |> 
  arrange(HYDRO_DATAFRAME_PREP_CONFIG$DATE_COLUMN) |>
  mutate(
    is_cve = if_any(all_of(paste0(HYDRO_DATAFRAME_PREP_CONFIG$MEASUREMENT_COLUMNS, "_CVE")), ~ .x), # definition of CVE episode. If one of the two is TRUE and the variable carries _CVE. Only Pressure is analyzed
    was_cve_before = lag(is_cve), # integration of the previous time step using the criteria defined above
    new_episode = case_when( # case when defining different criteria for the episode start and the desired result (TRUE FALSE)
      is.na(is_cve)                        ~ FALSE, # If an NA value occurs in is_cve -> FALSE
      is_cve & is.na(was_cve_before)        ~ TRUE, # If the present is TRUE but the previous is NA -> TRUE new episode begins
      is_cve & !was_cve_before              ~ TRUE, # TRUE but previous timestep FALSE. Standard episode criteria
      TRUE                                  ~ FALSE # case_when standard case for all other cases, not defined above = FALSE
    )
  ) |>
  mutate(
    episode = cumsum(new_episode) # using the cumsum-command to assign a number to TRUE and FALSE values, it only increases by +1 when a new episode is defined.
  ) |> 
  filter(is_cve) #filter only rows with = TRUE. FALSE and NA will be automatically removed.

# -------------------------------------------------
# statistics of the determined episodes
# -------------------------------------------------

hydro_CVE_statistics <- hydro_CVE |>
  group_by(Source.Code, episode) |> # Source.code and episode as the cumsum numbers reset since the episode mechanism follows a group logic
  summarise(
    Start_date = min(Date),
    End_date = max(Date),
    n_episode = n(),
    span_hours = as.numeric(difftime(End_date, Start_date, units = "hours")),
    power_criteria = any(Abs_pres_CVE & Temp_CVE, na.rm = TRUE), # is in any timestep of the analyzed episode both, absolute pressure and temperature detected as CVE TRUE.
    n_power_criteria_pct = round(sum(Abs_pres_CVE & Temp_CVE, na.rm = TRUE) / n_episode * 100, digits = 2),
    Range_Abs_pres = max(Abs_pres) - min(Abs_pres),
    SD_Abs_pres = sd(Abs_pres),
    Mean_Abs_pres = mean(Abs_pres),
    Max_Abs_pres = max(Abs_pres),
    Min_Abs_pres = min(Abs_pres),
    Range_Temp = max(Temp) - min (Temp)
  ) |> 
  ungroup()
print(hydro_CVE_statistics, n = Inf, width = Inf)

# Analysis of the distribution
library(ggplot2)
# Histogram - right skewed distribution
ggplot(hydro_CVE_statistics, aes(x = n_episode)) +
  geom_histogram(binwidth = 1, col = "steelblue")
hydro_CVE_statistics |>
  count(n_episode) |>
  mutate(
    percentage = n / sum(n) * 100
  ) |>
  print(n = Inf)

# -------------------------------------------------
# Flagged value filering + previous time steps who contributed to the flag result
# -------------------------------------------------
# Extraction with function extract rows, extracting the previous rows according to the start date and episode length provided by hydro_CVE_statistics
extracted_episodes <- purrr::map(
  1:nrow(hydro_CVE_statistics), \(row_number) {  # 1:nrow(hydro_CVE_statistics) as the iteration is done from row 1 to the last row of the data frame
    #using column_content as a placeholder.
    # cfg is the list provided by hydro_CVE_statistics.
    cfg <- hydro_CVE_statistics[row_number, ] # cfg is renamed for every processing step and deleted afterwards. final sample is the df containing the start date which serve as anchor_values. The expression is base R and allows to access every column available in hydro_CVE_statistics, while bound to to row number
    # executing the function with row specific parameter
    temporal_result <- extract_rows(
      df = evaluation_persistence15_flags, 
      anchor_col = HYDRO_MASTER_DF_FRAMEWORK$DATE_COLUMN,
      anchor_value = cfg$Start_date,
      pre_window = 20,
      post_window = cfg$n_episode + 19
    )
  }
)
print(extracted_episodes[[1]], n = Inf)
print(extracted_episodes[[2]], n = Inf)


# -------------------------------------------------
# Column assignment for the detected persistent episode (flagged value + window)
# -------------------------------------------------
extracted_episodes_1 <- extracted_episodes[[1]] |>
  mutate(
    persistent_period =
      (PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 1, default = FALSE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 2, default = FALSE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 3, default = FALSE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 4, default = FALSE)
  )


extracted_episodes_2 <- extracted_episodes[[2]] |>
  mutate(
    persistent_period =
      (PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 1, default = FALSE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 2, default = FALSE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 3, default = FALSE) |
      lead(PERSISTENCE_TEST15 == "CVE" & Abs_pres_CVE == TRUE, 4, default = FALSE)
  )

print(extracted_episodes_1, n = Inf)
print(extracted_episodes_2, n = Inf)

# -------------------------------------------------
#  Visualization of the two persistence episodes (absolute pressure)
# -------------------------------------------------

p1 <- ggplot(extracted_episodes_1, aes(x = Date, y = Abs_pres)) +
  geom_line(color = "grey30", linewidth = 0.5) +
  geom_line(
    data = subset(extracted_episodes_1, persistent_period == TRUE),
    color = "red3",
    linewidth = 0.8
  ) +
  geom_point(
    data = subset(extracted_episodes_1, persistent_period == TRUE),
    color = "red3",
    size = 1.5
  ) +
  scale_x_datetime(
    date_breaks = "1 hour",
    date_labels = "%H:%M"
  ) +
  labs(
    title = "Persistence Episode 1",
    subtitle = "22–23 February 2026",
    x = "Time (HH:mm)",
    y = "Absolute pressure (kPa)"
  ) +
  theme_minimal()




p2 <- ggplot(extracted_episodes_2, aes(x = Date, y = Abs_pres)) +
  geom_line(color = "grey30", linewidth = 0.5) +
  geom_line(
    data = subset(extracted_episodes_2, persistent_period == TRUE),
    color = "red3",
    linewidth = 0.8
  ) +
  geom_point(
    data = subset(extracted_episodes_2, persistent_period == TRUE),
    color = "red3",
    size = 1.5
  ) +
  scale_x_datetime(
    date_breaks = "1 hour",
    date_labels = "%H:%M"
  ) +
  labs(
    title = "Persistence Episode 2",
    subtitle = "09–10 March 2026",
    x = "Time (HH:mm)",
    y = "Absolute pressure (kPa)"
  ) +
  theme_minimal()

print(p1)
print(p2)

# -------------------------------------------------
# Plot Export
# -------------------------------------------------

ggsave(
  file.path(HYDRO_OUTPUT_DIRECTORIES$DIR_PLOTS, "persistence_test", "barometer15",
            "persistence_episode_1.png"),
  plot = p1,
  width = 15,
  height = 8.5,
  units = "cm",
  dpi = 300,
  bg = "white"
)


ggsave(
  file.path(HYDRO_OUTPUT_DIRECTORIES$DIR_PLOTS, "persistence_test", "barometer15",
            "persistence_episode_2.png"),
  plot = p2,
  width = 15,
  height = 8.5,
  units = "cm",
  dpi = 300,
  bg = "white"
)







# -------------------------------------------------
# unbind generated list and removal of list entries with anit_join()
# -------------------------------------------------
extracted_episodes_merged <- extracted_episodes |> 
  list_rbind() |>  # list rbind binds rows from a list together. Not variable required due to pipeline operator
  distinct()

print(extracted_episodes_merged)

# removal of flag relevant episodes to create reference values for diurnal analysis
unflagged_values <- evaluation_persistence15_flags |>
  anti_join(extracted_episodes_merged, by = HYDRO_MASTER_DF_FRAMEWORK$DATE_COLUMN) # all rows returned that do not match extracted_episodes_merged
