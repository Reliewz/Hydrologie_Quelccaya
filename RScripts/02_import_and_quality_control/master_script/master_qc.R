#=================================================================================================================
# Script name: master_qc.R
# Goal(s):
  # Orchestrating the individual modular pipeline parts to generate a flagged master data frame for either hydrological or meteorological measurement devices.
# Author: Kai Albert Zwießler
#=================================================================================================================

# ==============================================================================
#  MASTER SCRIPT
# ==============================================================================

run_pipeline <- function(mode = c("HYDRO", "METEO"), keep_intermediate = FALSE) {
  
  mode <- match.arg(mode)
  
  # ----------------------------------------------------------------------------
  # CHECKPOINT-SETUP
  # ----------------------------------------------------------------------------
  checkpoint_dir <- if (mode == "HYDRO") {
    "results/quality_control/hydro_pipeline/pipeline_debugging"
  } else {
    "results/quality_control/meteo_pipeline/pipeline_debugging"
  }
  if (keep_intermediate) dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
  
  # Sichert ein Objekt nur, wenn keep_intermediate = TRUE.
  # Läuft direkt nach jeder erfolgreichen exists()-Prüfung -> im Fehlerfall
  # ist der letzte erfolgreiche Schritt automatisch schon gesichert.
  checkpoint <- function(filename, obj_name) {
    if (keep_intermediate) {
      saveRDS(get(obj_name), file.path(checkpoint_dir, filename))
      cat(sprintf("  [checkpoint] %s gesichert (%s)\n", obj_name, filename))
    }
  }
  
  cat(sprintf("Running pipeline: %s (keep_intermediate = %s)\n", mode, keep_intermediate))
  
  #### SOURCES ####
  # ----------------------------------------------------------------------------
  # 0. CONFIGURATION
  # ----------------------------------------------------------------------------
  cat("=== Loading Configuration ===\n")
  # Loading packages for both pipelines
  source("RScripts/02_import_and_quality_control/hydro_pipeline/00_configuration_hydro/00_setup_packages_QC.R")
  
  # ------------------------------------------------------------------------------
  # Load Functions
  # ------------------------------------------------------------------------------
  # Data cleaning and Import functions
  source("RScripts/utils/QC_functions/function_clean_header_qk.R")
  source("RScripts/utils/QC_functions/function_translate_headers_qk.R")
  source("RScripts/utils/QC_functions/function_load_hobo_csv.R")
  source("RScripts/utils/QC_functions/function_load_senamhi_csv.R")
  source("RScripts/utils/QC_functions/function_rename_columns.R")
  source("RScripts/utils/QC_functions/function_ensure_required_columns_qk.R")
  source("RScripts/utils/QC_functions/function_parse_datetime_column.R")
  source("RScripts/utils/QC_functions/function_drop_columns.R")
  source("RScripts/utils/QC_functions/function_load_qk_csv.R")
  # Harmonization Functions
  source("RScripts/utils/QC_functions/function_harmonize_NA_codes.R")
  source("RScripts/utils/QC_functions/function_convert_column_types.R")
  source("RScripts/utils/QC_functions/function_calc_time_diff.R")
  source("RScripts/utils/QC_functions/function_timediff_sum.R")
  source("RScripts/utils/QC_functions/function_complete_timeseries.R")
  source("RScripts/utils/QC_functions/function_vector_mean_wd.R")
  source("RScripts/utils/QC_functions/function_aggregate_15min_to_hourly.R")
  source("RScripts/utils/QC_functions/function_check_temporal_inconsistencies.R")
  source("RScripts/utils/QC_functions/function_coordinate_transformation.R")
  # QC Tests and Functions for Flagging Workflow
  source("RScripts/utils/QC_functions/function_qc_completeness_test.R")
  source("RScripts/utils/QC_functions/function_qc_gross_error_check.R")
  source("RScripts/utils/QC_functions/function_qc_persistence_test.R")
  source("RScripts/utils/QC_functions/function_qc_step_test.R")
  source("RScripts/utils/QC_functions/function_apply_qc_flags.R")
  source("RScripts/utils/QC_functions/function_log_qc_decision.R")
  
  if (mode == "METEO") {
    source("RScripts/02_import_and_quality_control/meteo_pipeline/00_configuration_meteo/00_config_meteo.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/00_configuration_hydro/00_config_hydro.R")
  }
  
  # ------------------------------------------------------------------------------
  # 1. LOAD & STANDARDIZE
  # ------------------------------------------------------------------------------
  cat("\n=== Step 1: Load and Standardize ===\n")
  if (mode == "METEO") {
    # Load and standardize Station Data QUELCCAYA & SENAMHI meteorological stations
    source("RScripts/02_import_and_quality_control/meteo_pipeline/01_import/01_00_import_stationQQ.R")
    source("RScripts/02_import_and_quality_control/meteo_pipeline/01_import/01_01_import_SENAMHI_stations.R")
    # Load Qori-Kalis meteorological station and standardize meteorological master data frame
    source("RScripts/02_import_and_quality_control/meteo_pipeline/01_import/01_02_load_and_standardize_meteo.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/01_import/01_00_load_and_standardize_hydro.R")
  }
  
  # Verify expected outputs were generated
  expected_obj <- if (mode == "METEO") "data_meteo_standardized" else "data_hydro_standardized"
  if (!exists(expected_obj)) {
    stop(sprintf("ERROR: %s not created in step 1", expected_obj))
  }
  checkpoint("01_data_standardized.rds", expected_obj)
  
  # ------------------------------------------------------------------------------
  # 2. TEMPORAL HARMONIZATION AND DOCUMENTATION
  # ------------------------------------------------------------------------------
  cat("\n=== Step 2: Temporal Harmonization ===\n")
  if (mode == "METEO") {
    # Temporal harmonization and documentation steps
    source("RScripts/02_import_and_quality_control/meteo_pipeline/02_temporal_harmonization_15/02_01_temporal_harmonization_meteo15.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/02_temporal_harmonization_15/02_01_temporal_harmonization_hydro15.R")
  }
  
  # Verify expected outputs were generated
  expected_obj <- if (mode == "METEO") "data_meteo15_harmonized" else "data_hydro15_harmonized"
  if (!exists(expected_obj)) {
    stop(sprintf("ERROR: %s not created in step 2", expected_obj))
  }
  checkpoint("02_data_harmonized.rds", expected_obj)
  
  # ------------------------------------------------------------------------------
  # 3.0 Completeness Test
  # ------------------------------------------------------------------------------
  cat("\n=== Step 3: Completeness Test ===\n")
  if (mode == "METEO") {
    source("RScripts/02_import_and_quality_control/meteo_pipeline/03_quality_control_original_temporal_resolution/03_00_qc_completeness_test.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/03_quality_control_original_temporal_resolution/03_00_qc_completeness_test.R")
  }
  
  # Verify expected outputs were generated
  expected_obj <- if (mode == "METEO") "data_meteo15_completeness_flagged" else "data_hydro15_completeness_flagged"
  if (!exists(expected_obj)) {
    stop(sprintf("ERROR: %s not created in step 3", expected_obj))
  }
  checkpoint("03_data_completeness_test.rds", expected_obj)
  
  # ------------------------------------------------------------------------------
  # 3.1 WMO's Gross Error Check
  # ------------------------------------------------------------------------------
  cat("\n=== Step 3.1: Gross Error Check ===\n")
  if (mode == "METEO") {
    source("RScripts/02_import_and_quality_control/meteo_pipeline/03_quality_control_original_temporal_resolution/03_01_qc_gross_error_check.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/03_quality_control_original_temporal_resolution/03_01_qc_gross_error_check.R")
  }
  
  # Verify expected outputs were generated
  expected_obj <- if (mode == "METEO") "data_meteo15_gross_error_flagged" else "data_hydro15_gross_error_flagged"
  if (!exists(expected_obj)) {
    stop(sprintf("ERROR: %s not created in step 3.1", expected_obj))
  }
  checkpoint("03_data_gross_error.rds", expected_obj)
  
  # ------------------------------------------------------------------------------
  # 3.2.1 Temporal Consistency: Persistence Test
  # ------------------------------------------------------------------------------
  cat("\n=== Step 3.2.1: Persistence Test ===\n")
  if (mode == "METEO") {
    source("RScripts/02_import_and_quality_control/meteo_pipeline/03_quality_control_original_temporal_resolution/03_02_01_qc_persistence_test.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/03_quality_control_original_temporal_resolution/03_02_01_qc_persistence_test.R")
  }
  
  # Verify expected outputs were generated
  expected_obj <- if (mode == "METEO") "data_meteo15_persistence_flagged" else "data_hydro15_persistence_flagged"
  if (!exists(expected_obj)) {
    stop(sprintf("ERROR: %s not created in step 3.2.1", expected_obj))
  }
  checkpoint("03_data_persistent.rds", expected_obj)
  
  # ------------------------------------------------------------------------------
  # 3.2.2 Temporal Consistency: Step Test
  # ------------------------------------------------------------------------------
  cat("\n=== Step 3.2.2: Step Test ===\n")
  if (mode == "METEO") {
    source("RScripts/02_import_and_quality_control/meteo_pipeline/03_quality_control_original_temporal_resolution/03_02_02_qc_step_test.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/03_quality_control_original_temporal_resolution/03_02_02_qc_step_test.R")
  }
  
  # Verify expected outputs were generated
  expected_obj <- if (mode == "METEO") "data_meteo15_step_test_flagged" else "data_hydro15_step_test_flagged"
  if (!exists(expected_obj)) {
    stop(sprintf("ERROR: %s not created in step 3.2.2", expected_obj))
  }
  checkpoint("03_data_step.rds", expected_obj)
  
  # ------------------------------------------------------------------------------
  # 4 Execute QC-decisions
  # ------------------------------------------------------------------------------
  cat("\n=== Step 3.2.2: Step Test ===\n")
  if (mode == "METEO") {
    source("RScripts/02_import_and_quality_control/meteo_pipeline/04_qc-decisions_original_temporal_resolution/04_qc-decision_barometer15.R")
  }
  if (mode == "HYDRO") {
    source("RScripts/02_import_and_quality_control/hydro_pipeline/04_qc-decisions_original_temporal_resolution/04_qc-decision_barometer15.R")
  }
  
  # Verify expected outputs were generated
  expected_obj <- if (mode == "METEO") "master_df_meteo_flagged_cleaned" else "master_df_hydro_flagged_cleaned"
  if (!exists(expected_obj)) {
    stop(sprintf("ERROR: %s not created in step 4", expected_obj))
  }
  checkpoint("03_data_step.rds", expected_obj)
  # ------------------------------------------------------------------------------
  # FINAL OUTPUT
  # ------------------------------------------------------------------------------
  final_obj <- if (mode == "HYDRO") "master_df_hydro_flagged_cleaned" else "master_df_meteo_flagged_cleaned"
  

  
 
  
  cat("\n╔════════════════════════════════════════════════════════════╗\n")
  cat("║                  PIPELINE COMPLETE                         ║\n")
  cat("╚════════════════════════════════════════════════════════════╝\n")
  cat("Final dataset:", nrow(get(final_obj)), "rows\n")
  
  return(get(final_obj))
}