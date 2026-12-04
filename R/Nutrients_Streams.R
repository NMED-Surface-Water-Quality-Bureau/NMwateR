#' Analysis of stream nutrient data against ALU standards and/or thresholds
#'
#' This function compares stream nutrient data against water quality
#' standards and/or thresholds for aquatic life use (ALU). For more information, see the \href{https://www.env.nm.gov/surface-water-quality/calm/}{NMED Consolidated Assessment and Listing Methodology (CALM)} document.
#'
#' @param Chem_table Compiled water chemistry data from Data_Prep function. Usually
#' contains a combination of grab, LTD, and lake profile data.
#' @param DU_table Quality controlled Stations DU table from Data_Prep function.
#'
#' @returns A list of three dataframes. The first contains analyzed stream nutrient
#' data compared to ALU water quality criteria. The second, labeled "Indiv_Res"
#' is an intermediate file used for QA/QC purposes. `TN_Calculation_QC` reports
#' TN calculation status and component counts for each AU/station/date.
#'
#' @details TN and TP medians are calculated by AU, station, parameter, and
#' criterion, pooling sample metadata and projects. Each station is assessed
#' before selecting the most conservative station conclusion for the AU:
#' exceedance with sufficient data, limited-data exceedance, no exceedance with
#' sufficient data, then limited-data no exceedance. The intermediate output
#' identifies the selected station, median, and that station's sample count;
#' TN/TP n_Exceed is always zero or one when a threshold is available. Delta DO
#' retains individual-observation counts summed across stations. Site classes
#' are assigned once per AU; if supplied classes differ, the class with the
#' lowest threshold is used (TN: Steep, Moderate, Flat; TP: Steep,
#' Flat-Moderate, High-Volcanic). Metadata differences do not create additional
#' medians or nutrient decisions.
#' TKN and NO2+NO3 are paired by AU, station, and date, independently of time,
#' project metadata, and assessability code. Non-detect reporting limits are
#' retained in the sum. One distinct finite result per component is required;
#' conflicting same-day results are flagged instead of arbitrarily paired.
#' Calculated TN retains the conservative component qualifier (NEITHER, NON,
#' then BOTH), with no shared collection time assigned. Missing or invalid
#' components are reported in TN_Calculation_QC and do not become TN samples.
#'
#' @examples
#' df_Chem_combined <- NMwateR::example_chemistry_processed
#' df_DU_processed <- NMwateR::example_DU_processed
#'
#' Nutrients_Streams_list <- Nutrients_Streams(Chem_table = df_Chem_combined
#' , DU_table = df_DU_processed)
#'
#' df_Nutrients_Streams <- Nutrients_Streams_list$Nutrients_Streams
#' df_Nutrients_Streams_Indiv_Res <- Nutrients_Streams_list$Nutrients_Streams_Indiv_Res
#'
#' @export
Nutrients_Streams <- function(Chem_table
                              , DU_table){

  # QC ####
  # QC messages for required files
  if (missing(Chem_table)) {
    stop(paste0("Error: 'Chem_table' is required but was not provided. ",
                "This is an output from the Data_Prep function."
    ))}

  if (missing(DU_table)) {
    stop(paste0("Error: 'DU_table' is required but was not provided. ",
                "This is an output from the Data_Prep function."
    ))}

  # Nutrients AL ####
  # Only relevant criteria in DU table
  ALUs <- c("ColdWAL", "CoolWAL", "HQColdWAL", "LAL", "MCWAL", "MWWAL", "WWAL")

  # set CHR_UID to numeric for this script
  Chem_table$CHR_UID <- as.numeric(Chem_table$CHR_UID)
  DU_table$CHR_UID <- as.numeric(DU_table$CHR_UID)

  # Filter for relevant DUs, and exclude to only DO.
  # TN and TP are not included in the DU or criteria tables and will be hard-coded.
  # Note: growing season is included in the CALM but as "preferred", so no need to filter here.
  df_DU_v2 <- DU_table %>%
    # intermittent and ephemeral streams as well as large are excluded per the CALM
    # These waterbody types will be retained in the output but flagged.
    dplyr::filter(Waterbody %in% c("STREAM, PERENNIAL", "RIVER", "STREAM, INTERMITTENT", "STREAM, EPHEMERAL")) %>%
    dplyr::filter(DU %in% ALUs) %>%
    dplyr::filter(Criteria_Name %in% c("DO_WQC"))

  # Assign one TN and TP site class to the whole AU, across uses and stations.
  site_class <- function(x, classes) {
    available <- classes[classes %in% x]
    if (length(available) == 0) NA_character_ else available[1]
  }
  df_DU_v2 <- df_DU_v2 %>%
    dplyr::group_by(WATER_ID) %>%
    dplyr::mutate(TN_SITE_CLASS = site_class(TN_SITE_CLASS, c("Steep", "Moderate", "Flat"))
                  , TP_SITE_CLASS = site_class(TP_SITE_CLASS, c("Steep", "Flat-Moderate", "High-Volcanic"))) %>%
    dplyr::ungroup()

  df_Ecoregion <- df_DU_v2 %>%
    dplyr::select(WATER_ID, ECOREGION) %>%
    # extract Level III ecoregion from the Level IV ecoregion
    dplyr::mutate(ECOREGION_L3 = substr(ECOREGION, 1, 2)) %>%
    dplyr::select(WATER_ID, ECOREGION_L3) %>%
    dplyr::distinct()

  df_DU_v2_subset <- df_DU_v2 %>%
    dplyr::select(WATER_ID, DU, Waterbody, TN_SITE_CLASS, TP_SITE_CLASS, ECOREGION, ELEVATION) %>%
    dplyr::distinct()

  ## Trim chem data ####

  # Note: in 2025, DO concentration was removed from the method (CHR_UID = 985)
  # CHR_UIDs for TN, TP, chlorophyll, DO saturation
  # 1418 (NO2 + NO3)
  # 1416 (TKN)
  # 1674 (TP)
  # 999919 (daily delta DO)

  CHR_UID_Unique <- c(1418, 1416, 1674, 999919)

  df_Chem_v2a <- Chem_table %>%
    # filter for stream chemistry and deployments
    dplyr::filter(SAMPLING_EVENT_TYPE %in% c("RIVER/STREAM-CHEMICAL", "LONG TERM DEPLOYMENT")) %>%
    # filter for TN, TP, and DO
    dplyr::filter(CHR_UID %in% CHR_UID_Unique)

  ## Calculate total nitrogen by AU, station, and date ####
  events <- df_Chem_v2a %>%
    dplyr::filter(SAMPLING_EVENT_TYPE %in% c("LAKE-CHEMICAL", "RIVER/STREAM-CHEMICAL")) %>%
    dplyr::group_by(WATER_ID, STATION, DATE) %>%
    dplyr::group_split()
  calculated <- list()
  qc <- list()
  for (i in seq_along(events)) {
    event <- events[[i]]
    tkn <- event[event$CHR_UID == 1416, , drop = FALSE]
    nox <- event[event$CHR_UID == 1418, , drop = FALSE]
    tkn_values <- unique(tkn$MEASUREMENT_num[is.finite(tkn$MEASUREMENT_num)])
    nox_values <- unique(nox$MEASUREMENT_num[is.finite(nox$MEASUREMENT_num)])
    units <- tolower(gsub("[/[:space:]]", "", c(tkn$UNITS, nox$UNITS)))
    status <- if (is.na(event$STATION[1]) || !nzchar(trimws(event$STATION[1]))
                  || is.na(event$DATE[1])) "Missing station/date"
      else if (nrow(tkn) == 0 && nrow(nox) == 0) "Missing TKN and NO2+NO3"
      else if (nrow(tkn) == 0) "Missing TKN"
      else if (nrow(nox) == 0) "Missing NO2+NO3"
      else if (length(tkn_values) == 0 || length(nox_values) == 0) "Invalid component result"
      else if (length(tkn_values) > 1 || length(nox_values) > 1) "Ambiguous same-day components"
      else if (any(is.na(units) | units != "mgl")) "Unsupported component units"
      else "Calculated"
    total <- if (status == "Calculated") tkn_values + nox_values else NA_real_
    qc[[i]] <- data.frame(WATER_ID = event$WATER_ID[1], STATION = event$STATION[1]
                          , DATE = event$DATE[1], n_TKN = length(tkn_values)
                          , n_NO2_NO3 = length(nox_values), TN = total
                          , TN_Status = status)
    if (status != "Calculated") next

    # Use a deterministic TKN row for descriptive metadata; retain the date
    # match in QC rather than inventing a shared collection time.
    tkn <- tkn[is.finite(tkn$MEASUREMENT_num), , drop = FALSE]
    tkn <- tkn[do.call(order, lapply(tkn, as.character)), , drop = FALSE]
    row <- tkn[1, , drop = FALSE]
    row$CHR_UID <- 1415
    row$CHARACTERISTIC_NAME <- "Total Nitrogen"
    row$MEASUREMENT_num <- total
    row$SAMPLE_FRACTION <- "Total"
    row$UNITS <- "mgL"
    # TN is date-paired; the two components need not have a common time.
    row$TIME[] <- NA
    if ("MEASUREMENT" %in% names(row)) row$MEASUREMENT <- as.character(total)
    if ("LESS_THAN_YN" %in% names(row)) {
      row$LESS_THAN_YN <- if (any(c(tkn$LESS_THAN_YN, nox$LESS_THAN_YN) == "Y", na.rm = TRUE)) "Y" else "N"
    }
    if ("ASSESSABILITY_QUALIFIER_CODE" %in% names(row)) {
      codes <- c("NEITHER", "NON", "BOTH")
      row$ASSESSABILITY_QUALIFIER_CODE <- codes[match(TRUE, codes %in%
        c(tkn$ASSESSABILITY_QUALIFIER_CODE, nox$ASSESSABILITY_QUALIFIER_CODE))]
    }
    calculated[[i]] <- row
  }
  tn <- dplyr::bind_rows(calculated)
  result <- dplyr::bind_rows(df_Chem_v2a[!df_Chem_v2a$CHR_UID %in% c(1416, 1418), , drop = FALSE], tn)
  # Keep the QC schema stable when there are no chemical sampling events.
  qc_empty <- data.frame(WATER_ID = character(), STATION = character(), DATE = as.Date(character())
                         , n_TKN = integer(), n_NO2_NO3 = integer(), TN = numeric(), TN_Status = character())
  TN_results <- list(Chemistry = result, TN_Calculation_QC = dplyr::bind_rows(qc_empty, dplyr::bind_rows(qc)))
  df_Chem_v2 <- TN_results$Chemistry %>%
    dplyr::mutate(CHARACTERISTIC_NAME = dplyr::case_when(CHARACTERISTIC_NAME == "Phosphorus as P" ~ "Total Phosphorus",
                                           TRUE ~ CHARACTERISTIC_NAME)) %>%
    # Keep each observation identifiable when DU/context joins repeat rows.
    dplyr::mutate(.sample_id = dplyr::row_number())

  rm(df_Chem_v2a)

  df_AU_projects <- df_Chem_v2 %>%
    dplyr::group_by(WATER_ID) %>%
    dplyr::summarise(PROJECT_NAME = paste(sort(unique(stats::na.omit(PROJECT_NAME))), collapse = "; ")
                     , .groups = "drop")

  df_results <- df_Chem_v2 %>%
    dplyr::full_join(., df_DU_v2_subset, by = intersect(names(.), names(df_DU_v2_subset)), relationship = "many-to-many") %>%
    dplyr::left_join(., df_Ecoregion, by = "WATER_ID") %>%
    dplyr::mutate(Criteria_Value = dplyr::case_when(
      # TN
      CHR_UID == 1415 & TN_SITE_CLASS == "Flat" ~ 0.69,
      CHR_UID == 1415 & TN_SITE_CLASS == "Moderate" ~ 0.42,
      CHR_UID == 1415 & TN_SITE_CLASS == "Steep" ~ 0.3,
      # TP
      CHR_UID == 1674  & TP_SITE_CLASS == "High-Volcanic" ~ 0.105,
      CHR_UID == 1674  & TP_SITE_CLASS == "Flat-Moderate" ~ 0.061,
      CHR_UID == 1674  & TP_SITE_CLASS == "Steep" ~ 0.030,
      # DO Daily Delta
      CHR_UID == 999919  & TP_SITE_CLASS == "High-Volcanic" ~ 5.02,
      CHR_UID == 999919  & TP_SITE_CLASS == "Flat-Moderate" ~ 4.08,
      CHR_UID == 999919  & TP_SITE_CLASS == "Steep" ~ 1.79)) %>%
    dplyr::mutate(Criteria_Name = dplyr::case_when(CHR_UID == 1415 ~ "TN_WQC",
                                                   CHR_UID == 1674 ~ "TP_WQC",
                                                   CHR_UID == 999919 ~ "DODELTA_WQC")) %>%
    # TN and TP are on site medians, not on single samples.
    dplyr::group_by(WATER_ID, STATION, CHR_UID, Criteria_Name, Criteria_Value) %>%
    dplyr::mutate(MEASUREMENT_median = dplyr::case_when(CHR_UID %in% c(1415, 1674) ~ median(MEASUREMENT_num[!duplicated(.sample_id)], na.rm = TRUE)),
                  MEASUREMENT_p75 = dplyr::case_when(CHR_UID %in% c(1415, 1674) ~ quantile(MEASUREMENT_num[!duplicated(.sample_id)], 0.75, na.rm = TRUE)),
                  MEASUREMENT_IQR = dplyr::case_when(CHR_UID %in% c(1415, 1674) ~ quantile(MEASUREMENT_num[!duplicated(.sample_id)], 0.75, na.rm = TRUE) - quantile(MEASUREMENT_num[!duplicated(.sample_id)], 0.25, na.rm = TRUE)),
                  MEASUREMENT_outlierthreshold = dplyr::case_when(CHR_UID %in% c(1415, 1674) ~ MEASUREMENT_p75 + 3 * MEASUREMENT_IQR)) %>%
    dplyr::ungroup() %>%
    # "Exceed" determines whether median is exceeded for TN and TP or whether a sample is exceeded for DO.
    dplyr::mutate(Exceed = dplyr::case_when(MEASUREMENT_median > Criteria_Value &
                                              Criteria_Name %in% c("TN_WQC",
                                                                   "TP_WQC")
                                            ~ "Yes",
                                            MEASUREMENT_median <= Criteria_Value  &
                                              Criteria_Name %in% c("TN_WQC",
                                                                   "TP_WQC")
                                            ~ "No",
                                            # DO should be assessed as individual observation, not site median.
                                            MEASUREMENT_num > Criteria_Value &
                                              Criteria_Name %in% c("DODELTA_WQC")
                                            ~ "Yes",
                                            MEASUREMENT_num <= Criteria_Value  &
                                              Criteria_Name %in% c("DODELTA_WQC")
                                            ~ "No"),
                  # if all dates are outside the growing season, set up for a flag.
                  DO_within_gs = dplyr::case_when(ECOREGION_L3 %in% c(22, 23) &
                                                    ELEVATION >7500 &
                                                    # July 1
                                                    lubridate::yday(ACT_START_DATE) >= 182 |
                                                    # October 15
                                                    lubridate::yday(ACT_END_DATE) <= 288 ~ "Yes",
                                                  ECOREGION_L3 %in% c(22, 23) &
                                                    ELEVATION >7500 &
                                                    # July 1
                                                    lubridate::yday(ACT_START_DATE) < 182 &
                                                    # October 15
                                                    lubridate::yday(ACT_END_DATE) > 288 ~ "No",
                                                  ECOREGION_L3 %in% c(20, 21, 22, 23) &
                                                    ELEVATION <= 7500 &
                                                    # June 15
                                                    lubridate::yday(ACT_START_DATE) >= 166 |
                                                    # November 1
                                                    lubridate::yday(ACT_END_DATE) <= 305 ~ "Yes",
                                                  ECOREGION_L3 %in% c(20, 21, 22, 23) &
                                                    ELEVATION <= 7500 &
                                                    # June 15
                                                    lubridate::yday(ACT_START_DATE) < 166 &
                                                    # November 1
                                                    lubridate::yday(ACT_END_DATE) > 305 ~ "No",
                                                  ECOREGION_L3 %in% c(24, 25, 26, 79) &
                                                    # May 15
                                                    lubridate::yday(ACT_START_DATE) >= 135 |
                                                    # November 15
                                                    lubridate::yday(ACT_END_DATE) <= 319 ~ "Yes",
                                                  ECOREGION_L3 %in% c(24, 25, 26, 79) &
                                                    # May 15
                                                    lubridate::yday(ACT_START_DATE) < 135 &
                                                    # November 15
                                                    lubridate::yday(ACT_END_DATE) > 319 ~ "No"),
                  # Flag outliers as 75th percentile + 3xIQR.
                  # Note that sample size was not taken into account, and results may be skewed at small sample size.
                  MEASUREMENT_outlier = dplyr::case_when(CHR_UID %in% c(1415, 1674) & MEASUREMENT_num > MEASUREMENT_outlierthreshold ~ "Yes",
                                                         CHR_UID %in% c(1415, 1674) & MEASUREMENT_num <= MEASUREMENT_outlierthreshold ~ "No"))




  # Qualifiers retain the existing conservative priority across the whole AU.
  assessment_code <- function(x) {
    priority <- c("NEITHER", "NON", "BOTH")
    priority[match(TRUE, priority %in% x)]
  }

  df_results_v2 <- df_results %>%
    tidyr::drop_na(WATER_NAME) %>%
    # Decide each station first, without splitting on sample metadata.
    dplyr::group_by(WATER_ID, STATION, Waterbody, DU, CHR_UID, Criteria_Name, Criteria_Value) %>%
    dplyr::summarise(WATER_NAME = dplyr::first(WATER_NAME)
                     , PROJECT_NAME = paste(sort(unique(stats::na.omit(PROJECT_NAME))), collapse = "; ")
                     , STATION_NAME = dplyr::first(STATION_NAME)
                     , CHARACTERISTIC_NAME = dplyr::first(CHARACTERISTIC_NAME)
                     , UNITS = dplyr::first(UNITS)
                     , MEASUREMENT_median = dplyr::first(MEASUREMENT_median)
                     , n_Samples = dplyr::n_distinct(.sample_id)
                     , n_Exceed = if (dplyr::first(Criteria_Name) == "DODELTA_WQC") {
                         dplyr::n_distinct(.sample_id[Exceed %in% "Yes"])
                       } else if (all(is.na(Exceed))) NA_real_
                       else as.numeric(any(Exceed == "Yes", na.rm = TRUE))
                     , ASSESSABILITY_QUALIFIER_CODE = assessment_code(ASSESSABILITY_QUALIFIER_CODE)
                     , outlier_flag = ifelse(any(MEASUREMENT_outlier == "Yes", na.rm = TRUE), "Yes", "")
                     , .groups = "drop") %>%
    dplyr::mutate(.station_rank = dplyr::case_when(n_Exceed == 1 & n_Samples > 3 ~ 1
                                                  , n_Exceed == 1 ~ 2
                                                  , n_Exceed == 0 & n_Samples > 3 ~ 3
                                                  , n_Exceed == 0 ~ 4
                                                  , TRUE ~ 5)) %>%
    # Select the most conservative nutrient station, independent of sample share.
    dplyr::group_by(WATER_ID, Waterbody, DU, CHR_UID, Criteria_Name, Criteria_Value) %>%
    dplyr::arrange(.station_rank, dplyr::desc(n_Samples), STATION, .by_group = TRUE) %>%
    dplyr::summarise(WATER_NAME = dplyr::first(WATER_NAME)
                     , PROJECT_NAME = paste(sort(unique(PROJECT_NAME)), collapse = "; ")
                     , STATION = if (dplyr::first(Criteria_Name) == "DODELTA_WQC") NA_character_ else dplyr::first(STATION)
                     , STATION_NAME = if (dplyr::first(Criteria_Name) == "DODELTA_WQC") NA_character_ else dplyr::first(STATION_NAME)
                     , CHARACTERISTIC_NAME = dplyr::first(CHARACTERISTIC_NAME)
                     , UNITS = dplyr::first(UNITS)
                     , MEASUREMENT_median = dplyr::first(MEASUREMENT_median)
                     , n_Samples = if (dplyr::first(Criteria_Name) == "DODELTA_WQC") sum(n_Samples) else dplyr::first(n_Samples)
                     , n_Exceed = if (dplyr::first(Criteria_Name) == "DODELTA_WQC") sum(n_Exceed) else dplyr::first(n_Exceed)
                     , ASSESSABILITY_QUALIFIER_CODE = assessment_code(ASSESSABILITY_QUALIFIER_CODE)
                     , outlier_flag = ifelse(any(outlier_flag == "Yes"), "Yes", "")
                     , .groups = "drop") %>%
    # Note: TN and TP are assessed by median, so any number of excursions leads to non-support.
    dplyr::mutate(Exceed = dplyr::case_when(Criteria_Name %in% c("TN_WQC", "TP_WQC")
                                            & n_Exceed == 1 & n_Samples > 3
                                            ~ "Yes",
                                            Criteria_Name %in% c("TN_WQC", "TP_WQC")
                                            & n_Exceed == 0 & n_Samples > 3
                                            ~ "No",
                                            Criteria_Name %in% c("TN_WQC", "TP_WQC")
                                            & n_Exceed == 1 & n_Samples <= 3
                                            ~ "Limited Data, Exceedance",
                                            Criteria_Name %in% c("TN_WQC", "TP_WQC")
                                            & n_Exceed == 0 & n_Samples <= 3
                                            ~ "Limited Data, No Exceedance",
                                            Criteria_Name %in% c("DODELTA_WQC")
                                            & n_Exceed >= 1
                                            ~ "Yes",
                                            Criteria_Name %in% c("DODELTA_WQC")
                                            & n_Exceed < 1
                                            ~ "No"),
                  Delist_eligible = dplyr::case_when(Criteria_Name %in% c("TN_WQC", "TP_WQC")
                                                     & n_Samples > 3
                                                     & n_Exceed == 0
                                                     ~ "Yes",
                                                     Criteria_Name %in% c("TN_WQC", "TP_WQC")
                                                     & n_Samples <= 3
                                                     ~ "No",
                                                     Criteria_Name %in% c("TN_WQC", "TP_WQC")
                                                     & n_Exceed == 1
                                                     ~ "No",
                                                     Criteria_Name %in% c("DODELTA_WQC")
                                                     & n_Samples >= 1
                                                     & n_Exceed < 1
                                                     ~ "Yes",
                                                     Criteria_Name %in% c("DODELTA_WQC")
                                                     & n_Exceed >= 1
                                                     ~ "No")) %>%
    dplyr::distinct() %>%
    dplyr::mutate(Enrichment_causal = dplyr::case_when(
      Criteria_Name %in% c("TN_WQC", "TP_WQC") & Exceed == "Yes" & Waterbody == "STREAM, PERENNIAL" ~ "Yes",
      Criteria_Name %in% c("TN_WQC", "TP_WQC") & Exceed == "No" & Waterbody == "STREAM, PERENNIAL"~ "No",
      Criteria_Name %in% c("TN_WQC", "TP_WQC") & Exceed == "Limited Data, No Exceedance" & Waterbody == "STREAM, PERENNIAL"~ "Limited Data, No Exceedance",
      Criteria_Name %in% c("TN_WQC", "TP_WQC") & Exceed == "Limited Data, Exceedance" & Waterbody == "STREAM, PERENNIAL"~ "Limited Data, Exceedance",
      Criteria_Name %in% c("TN_WQC", "TP_WQC") &
        Waterbody %in% c("RIVER", "STREAM, INTERMITTENT", "STREAM, EPHEMERAL") ~ "Not Assessable: Waterbody Type Mismatch"),
      Enrichment_DODELTA = dplyr::case_when(
        Criteria_Name %in% c("DODELTA_WQC") & Exceed == "Yes" ~ "Yes",
        Criteria_Name %in% c("DODELTA_WQC") & Exceed == "No" ~ "No")) %>%
    dplyr::group_by(WATER_ID, WATER_NAME) %>%
    # Set up support indicators corresponding to Appendix C
    # Yes needs to trump No
    dplyr::mutate(Enrichment_causal = ifelse(any(Enrichment_causal == "Not Assessable: Waterbody Type Mismatch", na.rm = TRUE), "Not Assessable: Waterbody Type Mismatch", ifelse(
      any(Enrichment_causal == "Yes", na.rm = TRUE), "Yes", ifelse(
        any(Enrichment_causal == "Limited Data, Exceedance", na.rm = TRUE), "Limited Data, Exceedance", ifelse(
          any(Enrichment_causal == "No", na.rm = TRUE), "No", ifelse(
            any(Enrichment_causal == "Limited Data, No Exceedance", na.rm = TRUE), "Limited Data, No Exceedance", NA
          ))))),
      Enrichment_DODELTA = ifelse(any(Enrichment_DODELTA == "Yes", na.rm = TRUE), "Yes", ifelse(
        any(Enrichment_DODELTA == "No", na.rm = TRUE), "No", NA)),
      ASSESSABILITY_QUALIFIER_CODE = ifelse(any(ASSESSABILITY_QUALIFIER_CODE == "NEITHER", na.rm = TRUE), "NEITHER", ifelse(
        any(ASSESSABILITY_QUALIFIER_CODE == "NON", na.rm = TRUE), "NON", ifelse(
          any(ASSESSABILITY_QUALIFIER_CODE == "BOTH", na.rm = TRUE), "BOTH", NA
        ))),
      Delist_eligible = ifelse(any(Delist_eligible == "No"), "No", Delist_eligible)) %>%
    # format for results output
    dplyr::ungroup() %>%
    dplyr::mutate(R_Script_Name = "Nutrients_Streams") %>%
    # Retain the controlling station and median for QA/QC.
    dplyr::select(WATER_ID, WATER_NAME, PROJECT_NAME, Waterbody, STATION, STATION_NAME,
                  CHR_UID, CHARACTERISTIC_NAME, UNITS, R_Script_Name, DU,
                  n_Samples, MEASUREMENT_median, Criteria_Value, Exceed, n_Exceed,
                  Enrichment_causal, Enrichment_DODELTA,
                  ASSESSABILITY_QUALIFIER_CODE, outlier_flag, Delist_eligible)

  # Optional: if df_results_v2 was exported and edited, uncomment the lines below and re-upload here.
  # Please replace myDate with the date of the desired spreadsheet, if applicable.

  # df_results_v2 <- read_csv(file.path(wd, output.dir, results.dir
  #                                     , paste0("Nutrients_Stream_ALU_Results_Intermediate"
  #                                              , myDate, ".csv"))
  #                           , na = c("NA",""), trim_ws = TRUE, skip = 0
  #                           , col_names = TRUE, guess_max = 100000)


  df_results_v3 <- df_results_v2 %>%
    dplyr::select(-PROJECT_NAME) %>%
    dplyr::left_join(df_AU_projects, by = "WATER_ID") %>%
    dplyr::group_by(WATER_ID, WATER_NAME) %>%
    dplyr::mutate(Char_Exceeding = paste(unique(CHARACTERISTIC_NAME[Exceed == "Yes"]), collapse = ","),
                  outlier_flag = ifelse(any(outlier_flag == "Yes", na.rm = TRUE), "Yes", "")) %>%
    dplyr::ungroup() %>%
    dplyr::select(WATER_ID, WATER_NAME, PROJECT_NAME, Waterbody, DU,
                  Enrichment_causal, Enrichment_DODELTA,
                  ASSESSABILITY_QUALIFIER_CODE, outlier_flag, Delist_eligible,
                  Char_Exceeding) %>%
    dplyr::distinct() %>%
    # Apply flowchart in Appendix C
    dplyr::mutate(Category = dplyr::case_when(
      # Not supporting
      Enrichment_causal == "Yes" & Enrichment_DODELTA == "Yes" &
        ASSESSABILITY_QUALIFIER_CODE %in% c("BOTH", "NON") ~ "4 or 5",
      # Fully supporting
      Enrichment_causal == "No" & Enrichment_DODELTA == "No" ~ "1 or 2",
      Enrichment_causal == "No" & Enrichment_DODELTA == "Yes" ~ "1 or 2; high delta DO - check upstream AU for TN/TP",
      Enrichment_causal == "Yes" & Enrichment_DODELTA == "No" &
        ASSESSABILITY_QUALIFIER_CODE %in% c("BOTH") ~ "3c",
      # Limited data, exceedance(s)
      Enrichment_causal == "Limited Data, Exceedance" ~ "3c",
      Enrichment_causal == "Yes" & is.na(Enrichment_DODELTA) ~ "3c",
      is.na(Enrichment_causal) & Enrichment_DODELTA == "Yes" ~ "3c",
      Enrichment_causal == "Yes" & Enrichment_DODELTA == "Yes" &
        ASSESSABILITY_QUALIFIER_CODE %in% c("NEITHER") ~ "3c",
      Enrichment_causal == "Yes" & Enrichment_DODELTA == "No" &
        ASSESSABILITY_QUALIFIER_CODE %in% c("NEITHER", "NON") ~ "3c",
      # Limited data, no exceedance(s)
      Enrichment_causal == "Limited Data, No Exceedance" ~ "3b",
      Enrichment_causal == "No" & is.na(Enrichment_DODELTA) ~ "3b",
      is.na(Enrichment_causal) & Enrichment_DODELTA == "No" ~ "3b",
      # Not assessed
      Enrichment_causal == "Not Assessable: Waterbody Type Mismatch" ~ "Not Assessable: Waterbody Type Mismatch",
      is.na(Enrichment_causal) & is.na(Enrichment_DODELTA) ~ "3a",
      is.na(Enrichment_causal) & is.na(Enrichment_DODELTA) ~ "3a"
    )) %>%
    # category 3s are NA for delist eligibility
    dplyr::mutate(Delist_eligible = dplyr::case_when(Category %in%
                                                       c("3a", "3b", "3c") ~ NA,
                                              TRUE ~ Delist_eligible))

  # Export data ####
  return(list(
    Nutrients_Streams = df_results_v3,
    Nutrients_Streams_Indiv_Res = df_results_v2,
    TN_Calculation_QC = TN_results$TN_Calculation_QC))


} # END ~ Function
