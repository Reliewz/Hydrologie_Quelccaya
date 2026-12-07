# Hydrometeorological Quality Control Pipeline

A modular and reproducible framework for importing, harmonizing, quality-controlling, flagging and documenting hydrometeorological monitoring data.

The project was originally developed and tested as part of a glacio-hydrological modeling workflow within the hydrometeorological monitoring network of the Qori-Kalis catchment, Quelccaya Ice Cap (Peru), and is designed for broader use in environmental monitoring programs, NGOs, governmental agencies and applied research projects.

## Why this project?

Hydrometeorological monitoring networks often combine data from multiple sensors, manufacturers and file formats. Before these data can be used for scientific analyses, hydrological modeling or operational decision-making, they must be standardized, validated and documented.

While individual tools exist for specific quality control tasks, integrated and reproducible workflows for hydrometeorological data harmonization, quality control and documentation remain limited within the R ecosystem. A central objective of this project is to provide transparent and reproducible quality control workflows while preserving full traceability of all quality control decisions.

Beyond quality control, the framework supports reproducible data management by integrating data harmonization, quality assessment, flagging and audit documentation within a single environment.

Key components include:

* Data import and harmonization
* Temporal continuity assessment & aggregation
* Quality control procedures
* Flexible QC flagging
* QC documentation and audit logging

## Current Features

### Data Import and Harmonization

Implemented utility functions support:

* Folder-based batch Imports for .csv data
* Automatic time stamp conversion according to ISO 8601 and Time zone handling
* Column harmonization
* Header cleaning
* Translation of station-specific headers
* Column rename and/or removal
* Source file tracking
* Missing-Code (NA) harmonization
* Standardized output structures

Fully automatic and specialized import workflows are currently available for:

* INAIGEM automatic weather station data
* HOBO pressure loggers

### Temporal Continuity Assessment

Implemented temporal continuity workflows include:

1. Time-step calculation
2. Summarization of the calculated intervals (<15, 15-60, 60-1440, >1440)
3. Display of full records and categorization in the mentioned intervals.
4. Gap detection and completion
5. Aggregation from 15 minute to hourly or daily time steps

These functions support the detection of missing observations, unexpected sampling intervals and temporal gaps.

### QC Flagging Framework

The framework follows a flagging-based approach. Observations are not automatically removed but annotated, allowing users to make context-specific decisions during subsequent analyses.

The QC flagging system supports:

* User-defined QC stage columns (e.g. range_test, persistence_test, step_test)
* Fully customizable flag values and classification schemes (e.g. VALID, SUSPECT, REVIEW, DELETE)
* Conflict detection in case old flags are in danger to be overwritten for Merge-safe flag assignment workflows
* Initial flag assignment and reclassification workflows
* Documentation of expert reviews and design decisions independent of flag assignments

### QC Documentation

Every QC decision can be documented through an audit-log framework that records:

* Timestamp
* Operator
* Device
* Action
* Process step
* Previous flag state
* New flag state
* Reason for decision
* Threshold value
* Number of affected observations
* Support for both flag-based and non-flag-based documentation

This supports reproducibility and transparent data governance by documenting expert reviews, preprocessing decisions and QC results.

## Implemented Quality Control Tests

### Completeness Test

* Missing value assessment

### WMO Gross Error Check

* Gross Error Check (Range test) - Test is a value is within the sensors measurement range.

### Temporal Consistency

* Persistence Test - Customizable sliding window of previous timesteps using range metric for comparison. Used to detect a sensor errors.
* Modified Persistence Test - Customizable sliding window using Standard Deviation (SD) metric to detect sensor drift.

* Step Test - Detects abrupt shifts of the past and present timestep

## Post-Test Analysis

The framework provides supplementary analysis functions for the detailed examination and interpretation of QC test results. These functions operate on flagged observations and support the assessment of detected anomalies before subsequent QC decisions are made.

Implemented analysis workflows include:
#### Persistence Episode Extraction

A helper function for extracting temporal subsets around selected baseline observations flagged by the persistence test. It allows the examination of preceding values that contributed to the flag assignment and subsequent measurements to assess the continuation of the episodes of low-variability.

#### Temporal Variability Analysis

A three-step modular workflow for investigating temporal changes in hydrometeorological measurements. It supports the assessment of flagged observations by characterizing typical temporal variability at individual measurement sites and comparing flagged QC results against natural variability across different temporal contexts (e.g. hours of the day, calendar months or seasonal periods).

The workflow consists of:

1. **Data Preparation** – Calculation of signed and absolute temporal differences at the original measurement resolution. Sub-hourly data are additionally aggregated to hourly resolution, while existing hourly data are used directly. Temporal information, including optional seasonal classifications, is retained for subsequent analyses.
2. **Statistical Analysis** – Calculation of descriptive statistics and user-defined quantiles to characterize temporal variability across flexible temporal groupings (e.g. hour of day, calendar month and seasonal periods).
3. **Visualization** – Graphical examination of temporal variability using histograms, boxplots and time series. These plots support the interpretation of variability distributions and temporal patterns and can be further customized by the user.

The modular structure allows statistical and graphical analyses to be performed independently using the same prepared data.

## Repository Structure

```text
RScripts/
├── hydro_pipeline/
├── meteo_pipeline/
├── master_script/
└── utils/
    └── QC_functions/
	└── analysis_qc_results/

CITATION.cff
LICENSE
README.md
renv.lock
```

## Development Background

The quality control framework is informed by international guidance and literature on hydrometeorological quality control, environmental monitoring and reproducible scientific computing, including recommendations from WMO (2011), Estévez et al. (2011), Bushnell & Worthington (2016), Manola et al. (2020), Zahumenský (2004) and Wilson et al. (2017).

## Citation

If you use this software in academic work, please cite the repository using the information provided in `CITATION.cff`.

## License

Licensed under the Apache License 2.0.
