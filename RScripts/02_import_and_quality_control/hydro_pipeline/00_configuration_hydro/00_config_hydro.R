#=================================================================================================================
# Scriptname: 00_config_hydro.R
# Goal(s): 
  # Provides the required parameters for the hydrological data
# Author: Kai Albert Zwießler
# Date: 2025.12.24
#=================================================================================================================
# ==============================================================================
# HYDRO QC PIPELINE - CONFIGURATION
# ==============================================================================

#------------------------------------------------------------------------------
# IMPORT Section
# -----------------------------------------------------------------------------
HYDRO_IMPORT_FRAMEWORK <- list(
  DATE_COLUMN = "Datum.Zeit..GMT.05.00" , DROP_COLUMNS_FINAL = c("Datum.Zeit..GMT.05.00", "Record", "Angehalten")
  )
  
HYDRO_SENSOR_IMPORTS <- list(
  WLS_O = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\waterlevel_outlet\\outlet_input_data",
               KEEP_FILES = c("21826515_QK_salida_25_02_2025.csv", "21826515_QK_salida_19_11_25.csv",
                              "21826515_QK_salida_24_03_26.csv"), ID = "WLS_O"),
  WLS_L = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\waterlevel_lagoon\\lagoon_input_data",
               KEEP_FILES = c("21826493_QK_lag_24_02_25.csv", "21826493_QK_lag_14_08_25.csv", "21826493_QK_lag_20_11_25.csv"), ID = "WLS_L"),
  PZ1  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ01",
              KEEP_FILES = NULL, ID = "PZ01"),
  PZ2  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ02", 
              KEEP_FILES = NULL, ID = "PZ02"),
  PZ3  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ03", 
              KEEP_FILES = NULL, ID = "PZ03"),
  PZ4  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ04", 
              KEEP_FILES = NULL, ID = "PZ04"),
  PZ5  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ05", 
              KEEP_FILES = NULL, ID = "PZ05"),
  PZ6  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ06", 
              KEEP_FILES = NULL, ID = "PZ06"),
  PZ7  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ07", 
              KEEP_FILES = NULL, ID = "PZ07"),
  PZ8  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ08", 
              KEEP_FILES = NULL, ID = "PZ08"),
  PZ9  = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ09", 
              KEEP_FILES = NULL, ID = "PZ09"),
  PZ10 = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ10", 
              KEEP_FILES = NULL, ID = "PZ10"),
  PZ11 = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ11", 
              KEEP_FILES = NULL, ID = "PZ11"),
  PZ12 = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\piezometer_data\\PZ12", 
              KEEP_FILES = NULL, ID = "PZ12"),
  BAROM = list(FOLDER = "D:\\RProjekte\\Hydrologie_Quelccaya\\Datenquellen\\Hydrological_data\\barometer_data\\baro_input_data", 
               KEEP_FILES = c("21826507_QK_baro_06_08_24.csv", "21826507_QK_baro_12_11_24.csv", "21826507_QK_baro_24_02_25.csv",
                              "21826507_QK_baro_19_11_25.csv", "21826507_QK_baro_24_03_26.csv"), ID = "BAROM")
  )


# Import Framework for all sensors
TIMEZONE_DATA <- "America/Lima"
TIMEZONE_PROCESS <- "Europe/Berlin"

# Column names hydrological sensors for rename_columns() old column = new column
HYDRO_COLUMN_RENAME_MAP <- c(
  "Anz."               = "Record",
  "Abs.Druck..kPa"     = "Abs_pres",
  "Temp....C"          = "Temp",
  "Koppler.abgetrennt" = "Connection_off",
  "Koppler.verbunden"  = "Connection_on",
  "Host.verbunden"     = "Host_connected",
  "Dateiende"          = "Data_end"
)

# Generate global missing codes among every data set
HYDRO_MISSING_CODES <- c(
    "",
    " ",
    "S/D",
    "-999",
    "-888.88",
    "-888.9",
    "N/A"
  )

# Harmonization of column order and column types.
HYDRO_COLUMN_ORDER_TYPES <- list(
  Date           = "POSIXct",
  ID             = "character",
  Abs_pres       = "numeric",
  Temp           = "numeric",
  Connection_off = "character",
  Connection_on  = "character",
  Host_connected = "character",
  Data_end       = "character",
  Source.Code    = "character"
)

# Hydro Master DF pre standardization
HYDRO_MASTER_DF_FRAMEWORK <- list(
  DATE_COLUMN = "Date", SOURCE_COLUMN_STATION = "ID", SOURCE_COLUMN_FILE = "Source.Code",
  SOURCE_IDS15 = c("21826493_QK_lag_14_08_25.csv", "21826493_QK_lag_20_11_25.csv", "21826507_QK_baro_19_11_25.csv",
                   "21826507_QK_baro_24_03_26.csv", "21826515_QK_salida_19_11_25.csv", "21826515_QK_salida_24_03_26.csv",
                   "PZ01_02_14_08_2025_21826509.csv", "PZ02_02_14_08_2025_21826502.csv", "PZ03_02_14_08_2025_21826497.csv",
                   "PZ04_02_14_08_2025_21826519.csv", "PZ05_02_14_08_2025_21826512.csv", "PZ06_02_14_08_2025_21826504.csv",
                   "PZ07_02_14_08_2025_21826505.csv", "PZ08_02_14_08_2025_21826496.csv", "PZ09_02_14_08_2025_21826494.csv",
                   "PZ10_02_14_08_2025_21826516.csv", "PZ11_02_14_08_2025_21826500.csv", "PZ12_02_14_08_2025_21826503.csv"),
  MEASUREMENT_COLUMNS = c("Abs_pres", "Temp"), INFO_COLUMNS = c("Connection_off", "Connection_on", "Host_connected", "Data_end"),
  MEASUREMENT_UNITS = list(Abs_pres = "kPa", Temp = "°C")
)

# Master DF after load and standardization
HYDRO_MASTER_DF_STANDARDIZED <- list(
  TIME_STEP15 = "15 min",
  TEMPORAL_AGGREGATION_FUNCTIONS = c(Abs_pres = "mean", Temp = "mean"), MIN_COVERAGE_AGGREGATION = 0.5
  )

#------------------------------------------------------------------------------
# QC Parametrization
# -----------------------------------------------------------------------------
# General configuration QC testing UNITS: Abs_pres = "kPa", Temp = "°C"
HYDRO_QC_CONFIG <- list(
  
  # ---------------------------------------------------------------------------
  # COMPLETENESS TEST
  # ---------------------------------------------------------------------------
  
  COMPLETENESS_TEST = list(
    FLAG_VALUE = "MISSING_VALUE"
  ),
  
  
  # ---------------------------------------------------------------------------
  # GROSS ERROR TEST - CALIBRATION RANGE
  # ---------------------------------------------------------------------------
  
  GROSS_ERROR_CALIBRATION = list(
    FLAG_VALUE = "OUT_OF_CALIBRATION_RANGE",
    
    THRESHOLDS = list(
      Abs_pres = c(
        lower = 69,
        upper = 207
      ), # Factory calibration range HOBO U20-L sensor - conservative threshold
      
      Temp = c(
        lower = 0,
        upper = 40
      )
    )
  ),
  
  
  # ---------------------------------------------------------------------------
  # GROSS ERROR TEST - OPERATION RANGE
  # ---------------------------------------------------------------------------
  
  GROSS_ERROR_OPERATION = list(
    FLAG_VALUE = "OUT_OF_OPERATION_RANGE",
    
    THRESHOLDS = list(
      Abs_pres = c(
        lower = 0,
        upper = 207
      ), # Operation range of the HOBO U20-L sensor
      
      Temp = c(
        lower = -20,
        upper = 50
      )
    )
  ),
  
  
  # ===========================================================================
  # PERSISTENCE TEST - 15 MINUTES
  # ===========================================================================
  
  PERSISTENCE_TEST15 = list(
    
    FLAG_VALUE = "CVE",
    METRIC = "range",
    
    # Barometric pressure sensor
    THRESHOLDS_BARO = list(
      Abs_pres = list(
        range = 0,
        sd = NULL
      ),
      
      Temp = list(
        range = 0,
        sd = NULL
      )
    ),
    
    # Water level sensor
    THRESHOLDS_WLS = list(
      Abs_pres = list(
        range = NULL,
        sd = NULL
      ),
      
      Temp = list(
        range = NULL,
        sd = NULL
      )
    ),
    
    # Piezometer / soil temperature
    THRESHOLDS_PZ = list(
      Abs_pres = list(
        range = 0.01,
        sd = NULL
      ),
      
      Temp = list(
        range = 0.1,
        sd = NULL
      )
    ),
  
  WINDOW = 5,
  MIN_COVERAGE = 0.5,
  
  SOURCE_IDS = c(
    "21826507_QK_baro_19_11_25.csv",
    "21826507_QK_baro_24_03_26.csv"
  )),
  
  
  # ===========================================================================
  # PERSISTENCE TEST - HOURLY
  # ===========================================================================
  
  PERSISTENCE_TEST_HOURLY = list(
    
    FLAG_VALUE = "CVE",
    WINDOW = 3,
    
    # Barometric pressure sensor
    THRESHOLDS_BARO = list(
      Abs_pres = list(
        range = 0.01,
        sd = NULL
      ),
      
      Temp = list(
        range = 0.1,
        sd = NULL
      )
    ),
    
    # Water level sensor
    THRESHOLDS_WLS = list(
      Abs_pres = list(
        range = NULL,
        sd = NULL
      ),
      
      Temp = list(
        range = NULL,
        sd = NULL
      )
    ),
    
    # Piezometer / soil temperature
    THRESHOLDS_PZ = list(
      Abs_pres = list(
        range = 0.01,
        sd = NULL
      ),
      
      Temp = list(
        range = 0.1,
        sd = NULL
      )
    ),
    
    MIN_COVERAGE = 0.66,
    
    METRIC = "range"
  ),
  
  
  # ===========================================================================
  # STEP TEST - 15 MINUTES
  # ===========================================================================
  
  STEP_TEST15 = list(
    
    FLAG_VALUE = "STEP_EXCEEDED",
    
    SOURCE_IDS = c(
      "21826507_QK_baro_19_11_25.csv",
      "21826507_QK_baro_24_03_26.csv"
    ),
    
    # Barometric pressure sensor
    THRESHOLDS_BARO = list(
      Abs_pres = 0.05,
      Temp = 3
    ),
    
    # Water level sensor
    THRESHOLDS_WLS = list(
      Abs_pres = NULL, # tbd threshold
      Temp = NULL      # tbd threshold water temperature
    ),
    
    # Piezometer / soil temperature
    THRESHOLDS_PZ = list(
      Abs_pres = NULL, # tbd threshold PZ soil
      Temp = 0.1
    )
  ),
  
  
  # ===========================================================================
  # STEP TEST - HOURLY
  # ===========================================================================
  
  STEP_TEST_HOURLY = list(
    
    FLAG_VALUE = "STEP_EXCEEDED",
    
    # Barometric pressure sensor
    THRESHOLDS_BARO = list(
      Abs_pres = 0.05,
      Temp = 3 # threshold reflects a compromise between AirTC and soil temperature
    ),
    
    # Water level sensor
    THRESHOLDS_WLS = list(
      Abs_pres = NULL, # tbd threshold
      Temp = NULL      # tbd threshold water temperature
    ),
    
    # Piezometer / soil temperature
    THRESHOLDS_PZ = list(
      Abs_pres = NULL, # tbd threshold PZ soil
      Temp = 0.1
    )
  )
)




#------------------------------------------------------------------------------
# Documentation of flagging and decision making
# -----------------------------------------------------------------------------
# QC Tests executed in the pipeline workflow - for apply_qc_flags -function
ALLOWED_QC_TESTS <- names(HYDRO_QC_CONFIG) # names derived from HYDRO_QC_CONFIG.

# List where records inside the pipeline will be stored for final master_log bind_row execution
qc_logs <- list()


#------------------------------------------------------------------------------
# EXPORT Section
# -----------------------------------------------------------------------------
HYDRO_OUTPUT_FILES <- list(
  QC_LOG = "results/quality_control/hydro_pipeline/logs/qc_log.csv")

HYDRO_OUTPUT_DIRECTORIES <- list(
  DIR_RESULTS = "results/quality_control/hydro_pipeline",
  DIR_LOGS = "results/quality_control/hydro_pipeline/logs", DIR_QC_SUMMARY = "results/quality_control/hydro_pipeline/qc_summary",
  DIR_CHECKPOINTS = "results/quality_control/hydro_pipeline/pipeline_debugging",
  DIR_PLOTS = "results/quality_control/hydro_pipeline/plots", DIR_TEMPORAL_RESULTS = "results/quality_control/temporal", 
  DIR_TABLES = "results/quality_control/hydro_pipeline/tables"
)

#------------------------------------------------------------------------------
# Metadata Section
# -----------------------------------------------------------------------------

# WLS Serial Number
SENSOR_SN_WLS <- list(
  WLS_O_SN = "21826515",
  WLS_L_SN = "21826493"
  
)
SENSOR_SN_PIEZOMETER <- list(
  PZ01_SN = "21826509",
  PZ02_SN = "21826502",
  PZ03_SN = "21826497",
  PZ04_SN = "21826519",
  PZ05_SN = "21826512",
  PZ06_SN = "21826504",
  PZ07_SN = "21826505",
  PZ08_SN = "21826596",
  PZ09_SN = "21826594",
  PZ10_SN = "21826516",
  PZ11_SN = "21826500",
  PZ12_SN = "21826503"
)
SENSOR_SN_BARO <- "21826507"


