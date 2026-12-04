#' Analysis of adjusted gross alpha against DWS and LW standards
#'
#' This function adjusts gross alpha and compares the results against water
#' quality criteria for domestic water supply (DWS) and livestock watering (LW).
#' For more information, see Tables 3.9 and 3.13 of the
#' \href{https://www.env.nm.gov/surface-water-quality/wp-content/uploads/sites/18/2025/11/2025-CALM_FINAL_all-appendices-updated.pdf}{2025 NMED CALM}.
#'
#' @param Chem_table Compiled water chemistry data in the format returned by
#' Data_Prep, including any supporting radionuclide results. Data_Prep filters
#' parameters; append supporting results removed during preparation before
#' calling this function. Results must include STATION, DATE, and TIME.
#' @param Criteria_table Quality controlled criteria table from Data_Prep function.
#'
#' @returns A dataframe of AU/DU gross alpha exceedance summaries, following the
#' toxics functions. The `Sample_Results` attribute contains the selected gross
#' alpha results, uranium and other subtractions, and adjusted gross alpha in
#' pCi/L. Retrieve it with `attr(df_Gross_Alpha, "Sample_Results")`.
#' Supply the summary to `assessment(Gross_Alpha_table = df_Gross_Alpha)`.
#' Matching unadjusted gross alpha rows from the DWS/LW toxics inputs are
#' replaced by these adjusted results during assessment.
#'
#' @details Natural uranium and thorium-230 reference standards are preferred.
#' Within that preference, the highest reported gross alpha result per sampling
#' event is retained; otherwise the highest available result is retained.
#' Events are matched on AU, project, station, date, time, sampling event type,
#' sample type, and fraction, plus activity type and depth when supplied.
#'
#' Total uranium (CHR_UID 1981002) is subtracted once, using 0.67 pCi/ug for
#' ug/L and 670 pCi/mg for mg/L; activity results are used directly. If total
#' uranium is unavailable, available U-234, U-235 (or U-235/236), and U-238
#' activities are used. U-238 alone is allowed as the CALM fallback. Measured
#' Am-241, Np-237, Pu-238, Pu-239 (or Pu-239/240), Th-228, Th-230, and Th-232
#' activities are also subtracted, using the IDs in the development script.
#' Combined and individual isotope results are never both subtracted.
#' Missing, negative, and non-detect supporting results contribute zero;
#' duplicate supporting results use the smallest subtraction conservatively.
#' Radium-226 is retained as required by 20.6.4.7(A)(6) NMAC. Negative adjusted
#' results are retained. Non-detect gross alpha at or above the criterion is
#' nonassessable; its reporting limit is not reduced by supporting results.
#'
#' Sample excursions use a strict greater-than comparison. More than one
#' excursion indicates an exceedance for any dataset size; the single-sample
#' Exceed flag follows the existing toxics functions, with Data Insufficient.
#' At least four assessable samples are needed for Data Sufficient unless more
#' than one excursion establishes Data Sufficient; Low N Samples. Criteria are
#' taken from Criteria_table rather than supplied as a hard-coded fallback.
#'
#' @examples
#' df_Gross_Alpha <- Gross_Alpha(
#'   Chem_table = NMwateR::example_chemistry_processed
#'   , Criteria_table = NMwateR::example_criteria_processed)
#' @export
Gross_Alpha <- function(Chem_table
                        , Criteria_table){
  # QC ####
  # QC messages for required files
  if (missing(Chem_table)) {
    stop(paste0("Error: 'Chem_table' is required but was not provided. ",
                "This is an output from the Data_Prep function."
    ))}

  if (missing(Criteria_table)) {
    stop(paste0("Error: 'Criteria_table' is required but was not provided. ",
                "This is an output from the Data_Prep function."
    ))}

  required_cols <- c("WATER_ID", "WATER_NAME", "PROJECT_NAME", "STATION", "DATE"
                     , "TIME", "SAMPLING_EVENT_TYPE", "SAMPLE_TYPE"
                     , "SAMPLE_FRACTION", "CHR_UID", "CHARACTERISTIC_NAME"
                     , "MEASUREMENT_num", "UNITS", "LESS_THAN_YN")
  missing_cols <- setdiff(required_cols, names(Chem_table))
  if (length(missing_cols) > 0) {
    stop(paste("The following required columns are missing from Chem_table:"
               , paste(missing_cols, collapse = ", ")))
  }
  missing_cols <- setdiff(c("CHR_UID", "Criteria_Type", "Magnitude_Numeric"
                            , "UNITS"), names(Criteria_table))
  if (length(missing_cols) > 0) {
    stop(paste("The following required columns are missing from Criteria_table:"
               , paste(missing_cols, collapse = ", ")))
  }

  # Gross Alpha ####
  RFunctionName <- "Gross_Alpha"

  # Filter only relevant criteria; use the canonical gross alpha parameter ID
  df_Crit_v2 <- Criteria_table %>%
    dplyr::filter(CHR_UID == "2337" & Criteria_Type %in% c("DWS", "LW")) %>%
    dplyr::select(Criteria_Type, Magnitude_Numeric, UNITS) %>%
    dplyr::distinct()

  # Normalize prepared and SQUID unit spellings
  normalize_units <- function(x) {
    gsub("[/[:space:]]", "", tolower(gsub("[\u00b5\u03bc]", "u", x)))
  }
  if (any(!normalize_units(df_Crit_v2$UNITS) %in% "pcil")
      || any(!is.finite(suppressWarnings(as.numeric(as.character(
        df_Crit_v2$Magnitude_Numeric)))))
      || anyDuplicated(df_Crit_v2$Criteria_Type)) {
    stop("Gross alpha criteria must contain one numeric pCi/L value per DWS/LW use.")
  }
  df_Crit_v2$Magnitude_Numeric <- as.numeric(as.character(df_Crit_v2$Magnitude_Numeric))

  ## Trim chem data ####
  # IDs follow dev/GA_RADS_NM2023_multi_GA.R. Ra-226 remains in gross alpha.
  component_ids <- c("1981002", "198004", "198007", "198005", "198003"
                      , "100000", "500000", "300000", "300002", "300001"
                      , "20000", "20001", "20002")
  df_Chem_v2 <- Chem_table %>%
    dplyr::mutate(CHR_UID = as.character(CHR_UID)) %>%
    dplyr::filter(CHR_UID == "2337" | CHR_UID %in% component_ids
                  | grepl("gross alpha", CHARACTERISTIC_NAME, ignore.case = TRUE)) %>%
    dplyr::mutate(MEASUREMENT_num = suppressWarnings(as.numeric(as.character(MEASUREMENT_num))))

  # Require complete event keys to avoid matching unrelated undated samples
  for (key in c("STATION", "DATE", "TIME")) {
    if (any(is.na(df_Chem_v2[[key]]) | trimws(as.character(df_Chem_v2[[key]])) == "")) {
      stop(paste("Gross alpha event matching requires nonmissing", key))
    }
  }
  event_cols <- c("WATER_ID", "PROJECT_NAME", "STATION", "DATE", "TIME"
                   , "SAMPLING_EVENT_TYPE", "SAMPLE_TYPE", "SAMPLE_FRACTION")
  event_cols <- c(event_cols, intersect(c("ACTIVITY_TYPE", "RES_DEPTH_HEIGHT")
                                         , names(df_Chem_v2)))

  df_Gross <- df_Chem_v2 %>%
    dplyr::filter(CHR_UID == "2337"
                  | grepl("gross alpha", CHARACTERISTIC_NAME, ignore.case = TRUE))
  if (any(!normalize_units(df_Gross$UNITS) %in% "pcil")) {
    stop("Gross alpha measurements must be reported in pCi/L.")
  }

  # Select one gross alpha reference result per event before joining components
  df_Gross$Reference_Rank <- ifelse(grepl(
    "nat(ural)?[ -]*uranium|thorium[ -]*230|th[ -]*230|nat[ -]*u([^a-z]|$)"
    , df_Gross$CHARACTERISTIC_NAME, ignore.case = TRUE), 1, 2)
  df_Gross <- df_Gross %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(event_cols))) %>%
    dplyr::arrange(Reference_Rank, dplyr::desc(MEASUREMENT_num)
                   , .by_group = TRUE) %>%
    dplyr::slice_head(n = 1) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(CHR_UID = "2337", UNITS = "pCiL")

  df_Components <- df_Chem_v2 %>%
    dplyr::filter(CHR_UID %in% component_ids)
  component_units <- normalize_units(df_Components$UNITS)
  if (any(!component_units %in% c("pcil", "ugl", "mgl"))
      || any(component_units != "pcil" & df_Components$CHR_UID != "1981002")) {
    stop("Supporting radionuclides require pCi/L; total uranium also accepts ug/L or mg/L.")
  }
  # Reporting limits cannot be treated as measured subtraction activities
  df_Components$Subtraction <- ifelse(
    is.finite(df_Components$MEASUREMENT_num) & !is.na(df_Components$LESS_THAN_YN)
    & df_Components$LESS_THAN_YN != "Y"
    , pmax(df_Components$MEASUREMENT_num, 0)
      * ifelse(component_units == "ugl", 0.67
               , ifelse(component_units == "mgl", 670, 1)), NA_real_)
  df_Components <- df_Components %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(event_cols, "CHR_UID")))) %>%
    dplyr::summarise(Subtraction = if (all(is.na(Subtraction))) NA_real_
                      else min(Subtraction, na.rm = TRUE), .groups = "drop") %>%
    tidyr::pivot_wider(names_from = CHR_UID, values_from = Subtraction)
  df_Adjusted <- df_Gross %>%
    dplyr::left_join(df_Components, by = event_cols)

  # Missing components contribute zero; preserve absence until alternatives chosen
  for (id in component_ids) {
    if (!id %in% names(df_Adjusted)) df_Adjusted[[id]] <- NA_real_
  }
  component_value <- function(id) dplyr::coalesce(df_Adjusted[[id]], 0)
  df_Adjusted$Uranium_pCiL <- dplyr::coalesce(df_Adjusted[["1981002"]]
    , component_value("198004") + component_value("198003")
      + dplyr::coalesce(df_Adjusted[["198005"]], df_Adjusted[["198007"]], 0))
  df_Adjusted$Other_pCiL <- (component_value("100000") + component_value("500000")
    + component_value("300000")
    + dplyr::coalesce(df_Adjusted[["300001"]], df_Adjusted[["300002"]], 0)
    + component_value("20000") + component_value("20001") + component_value("20002"))
  df_Adjusted$ADJ_GROSS_ALPHA <- (df_Adjusted$MEASUREMENT_num
    - df_Adjusted$Uranium_pCiL - df_Adjusted$Other_pCiL)

  ## AU Loop ####
  Unique_AUIDs <- unique(df_Adjusted$WATER_ID) %>% stats::na.omit()
  result_list <- list()
  counter <- 0

  for(i in Unique_AUIDs){
    df_subset <- df_Adjusted %>%
      dplyr::filter(WATER_ID == i)

    # Cycle through designated uses with gross alpha criteria
    for(j in unique(df_Crit_v2$Criteria_Type)){
      counter <- counter + 1
      df_Crit_v3 <- df_Crit_v2 %>%
        dplyr::filter(Criteria_Type == j)
      Crit_GA <- df_Crit_v3$Magnitude_Numeric
      n_Samples <- nrow(df_subset)

      results <- df_subset %>%
        dplyr::mutate(FLAG_MRLgrtrCrit = !is.finite(MEASUREMENT_num)
                        | is.na(LESS_THAN_YN)
                        | (LESS_THAN_YN == "Y" & MEASUREMENT_num >= Crit_GA)
                      , bad_samp = dplyr::case_when(
                        FLAG_MRLgrtrCrit ~ 0
                        , LESS_THAN_YN == "Y" ~ 0
                        , ADJ_GROSS_ALPHA > Crit_GA ~ 1
                        , TRUE ~ 0))
      n_Samples_assessable_value <- n_Samples - sum(results$FLAG_MRLgrtrCrit)
      bad_tot <- sum(results$bad_samp)

      # Create results table in the same format as the toxics functions
      df_results <- df_subset %>%
        dplyr::select(WATER_ID, WATER_NAME, PROJECT_NAME, SAMPLING_EVENT_TYPE
                      , SAMPLE_TYPE, SAMPLE_FRACTION, CHR_UID, UNITS) %>%
        dplyr::distinct() %>%
        dplyr::mutate(CHARACTERISTIC_NAME = "Adjusted gross alpha"
                      , DU = j
                      , R_Script_Name = RFunctionName
                      , n_Samples = n_Samples
                      , Criteria_Type = j
                      , Criteria_value = Crit_GA
                      , n_Samples_assessable = n_Samples_assessable_value)

      # Apply the no-more-than-one-exceedance method for all sample sizes
      df_results$Method <- "No more than one exceedance"
      df_results$Rationale <- ifelse(n_Samples_assessable_value >= 4
                                     , "Data Sufficient"
                                     , ifelse(bad_tot > 1
                                              , "Data Sufficient; Low N Samples"
                                              , "Data Insufficient"))
      df_results$Exceed <- ifelse(n_Samples == 1, ifelse(bad_tot == 1, 'Yes', 'No')
                                  , ifelse(bad_tot > 1, 'Yes', 'No'))
      df_results$n_Exceed <- bad_tot
      result_list[[counter]] <- df_results
    } # END ~ DU for loop
  } # END ~ AU for loop

  # Combine results from for loop
  df_Gross_Alpha <- as.data.frame(do.call("rbind", result_list))
  attr(df_Gross_Alpha, "Sample_Results") <- as.data.frame(df_Adjusted)

  # Export data ####
  return(df_Gross_Alpha)
} # END ~ Function
