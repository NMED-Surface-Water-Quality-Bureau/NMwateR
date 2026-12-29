# Supporting activities used by both preparation and adjustment.
.uranium_isotopes <- c("198004", "198007", "198005", "198003")
.alpha_components <- c("1981002", .uranium_isotopes,
                       "100000", "500000", "300000", "300002", "300001",
                       "20000", "20001", "20002")
.radium_ids <- c("1757", "1759")

.is_gross_alpha <- function(id, name) {
  id %in% c("2337", "3682") | grepl("gross alpha", name, ignore.case = TRUE)
}

#' Assess adjusted gross alpha and combined radium
#'
#' @param Chem_table Prepared chemistry from Data_Prep().
#' @param Criteria_table Formatted criteria from Data_Prep().
#' @returns AU and designated use summaries for `assessment(Gross_Alpha_table = ...)`.
#'   The `Sample_Results` attribute contains gross alpha adjustments by event.
#'   `Uranium_Source` reports total U, isotopes, or none. AV summaries list all
#'   sources used in the AU. The `Radium_Results` attribute contains paired
#'   activities and sums in pCi/L.
#'
#' @details The highest gross alpha result per AU, station, date and time is
#' retained across reference standards. Supporting measurements match on AU,
#' station and date alone.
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
#' Combined radium uses the highest reported Ra-226 and Ra-228 values on
#' each AU/station/date, including non-detect limits. Both must be present.
#' The 30 pCi/L criterion applies to DWS/LW uses listed for both isotopes.
#' The internal combined identifier is 1757+1759.
#'
#' Values strictly above the criterion count as excursions. With fewer than
#' four assessable samples, any excursion gives 3C and none gives 3B.
#' With at least four samples, more than one excursion indicates impairment.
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
  component_ids <- .alpha_components
  df_Chem_v2 <- Chem_table %>%
    dplyr::mutate(CHR_UID = as.character(CHR_UID)) %>%
    dplyr::filter(.is_gross_alpha(CHR_UID, CHARACTERISTIC_NAME) |
                    CHR_UID %in% c(component_ids, .radium_ids)) %>%
    dplyr::mutate(MEASUREMENT_num = suppressWarnings(as.numeric(as.character(MEASUREMENT_num))))

  event_cols <- c("WATER_ID", "STATION", "DATE")
  for (key in event_cols) {
    if (any(is.na(df_Chem_v2[[key]]) | trimws(as.character(df_Chem_v2[[key]])) == "")) {
      stop(paste("Radionuclide matching requires nonmissing", key))
    }
  }

  df_Gross <- df_Chem_v2 %>%
    dplyr::filter(.is_gross_alpha(CHR_UID, CHARACTERISTIC_NAME))
  if (any(!normalize_units(df_Gross$UNITS) %in% "pcil")) {
    stop("Gross alpha measurements must be reported in pCi/L.")
  }

  if (any(is.na(df_Gross$TIME) | trimws(as.character(df_Gross$TIME)) == "")) {
    stop("Gross alpha event matching requires nonmissing TIME")
  }
  df_Gross <- df_Gross %>%
    dplyr::group_by(WATER_ID, STATION, DATE, TIME) %>%
    dplyr::slice_max(MEASUREMENT_num, with_ties = FALSE) %>%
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
    , ifelse(df_Components$LESS_THAN_YN == "Y", 0, pmax(df_Components$MEASUREMENT_num, 0))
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
  df_Adjusted$Uranium_Source <- dplyr::case_when(
    !is.na(df_Adjusted[["1981002"]]) ~ "total U",
    rowSums(!is.na(df_Adjusted[.uranium_isotopes])) > 0 ~ "isotopes",
    TRUE ~ "none")
  df_Adjusted$Uranium_pCiL <- dplyr::coalesce(df_Adjusted[["1981002"]]
    , component_value("198004") + component_value("198003")
      + dplyr::coalesce(df_Adjusted[["198005"]], df_Adjusted[["198007"]], 0))
  df_Adjusted$Other_pCiL <- (component_value("100000") + component_value("500000")
    + component_value("300000")
    + dplyr::coalesce(df_Adjusted[["300001"]], df_Adjusted[["300002"]], 0)
    + component_value("20000") + component_value("20001") + component_value("20002"))
  df_Adjusted$ADJ_GROSS_ALPHA <- (df_Adjusted$MEASUREMENT_num
    - df_Adjusted$Uranium_pCiL - df_Adjusted$Other_pCiL)

  # A reporting limit is conservative for a sum, unlike a subtraction.
  ra <- df_Chem_v2 %>%
    dplyr::filter(CHR_UID %in% .radium_ids, is.finite(MEASUREMENT_num))
  if (any(!normalize_units(ra$UNITS) %in% "pcil")) {
    stop("Radium measurements must be reported in pCi/L.")
  }
  ra <- ra %>%
    dplyr::group_by(WATER_ID, STATION, DATE, CHR_UID) %>%
    dplyr::slice_max(MEASUREMENT_num, with_ties = FALSE) %>%
    dplyr::ungroup()
  paired <- ra %>%
    dplyr::filter(CHR_UID == "1757") %>%
    dplyr::rename(Ra226_pCiL = MEASUREMENT_num, Ra226_LT = LESS_THAN_YN) %>%
    dplyr::inner_join(ra %>%
      dplyr::filter(CHR_UID == "1759") %>%
      dplyr::select(WATER_ID, STATION, DATE, Ra228_pCiL = MEASUREMENT_num,
                    Ra228_LT = LESS_THAN_YN), by = event_cols) %>%
    dplyr::mutate(Combined_pCiL = Ra226_pCiL + Ra228_pCiL,
                  CHR_UID = "1757+1759", CHARACTERISTIC_NAME = "Radium", UNITS = "pCiL")

  ra_criteria <- Criteria_table %>%
    dplyr::filter(CHR_UID %in% .radium_ids, Criteria_Type %in% c("DWS", "LW")) %>%
    dplyr::group_by(Criteria_Type) %>%
    dplyr::filter(all(.radium_ids %in% CHR_UID)) %>%
    dplyr::summarise(Magnitude_Numeric = 30, .groups = "drop")

  result <- dplyr::bind_rows(
    .radionuclide_summary(df_Adjusted, df_Crit_v2, "Gross Alpha, Adjusted"),
    .radionuclide_summary(paired, ra_criteria, "Radium"))
  attr(result, "Sample_Results") <- as.data.frame(df_Adjusted)
  attr(result, "Radium_Results") <- as.data.frame(paired)
  result
}

.radionuclide_summary <- function(samples, criteria, label) {
  if (!nrow(samples) || !nrow(criteria)) return(data.frame())
  alpha <- "ADJ_GROSS_ALPHA" %in% names(samples)
  results <- lapply(seq_len(nrow(criteria)), function(i) {
    limit <- criteria$Magnitude_Numeric[i]
    use <- criteria$Criteria_Type[i]
    if (alpha) {
      detected <- samples$LESS_THAN_YN != "Y"
      valid <- is.finite(samples$MEASUREMENT_num) & !is.na(detected) &
        (detected | samples$MEASUREMENT_num < limit)
      above <- valid & detected & samples$ADJ_GROSS_ALPHA > limit
    } else {
      valid <- is.finite(samples$Combined_pCiL)
      above <- valid & samples$Combined_pCiL > limit
    }
    samples$.valid <- valid
    samples$.above <- above
    samples %>%
      dplyr::group_by(WATER_ID) %>%
      dplyr::summarise(
        dplyr::across(c(WATER_NAME, PROJECT_NAME, SAMPLING_EVENT_TYPE, SAMPLE_TYPE,
                        SAMPLE_FRACTION, CHR_UID, UNITS), dplyr::first),
        CHARACTERISTIC_NAME = label, DU = use, R_Script_Name = "Gross_Alpha",
        Criteria_Type = use, Criteria_value = limit,
        Uranium_Source = if (alpha) paste(sort(unique(Uranium_Source)), collapse = ", ")
                         else NA_character_,
        n_Samples = dplyr::n(), n_Samples_assessable = sum(.valid),
        n_Exceed = sum(.above), .groups = "drop") %>%
      dplyr::mutate(Method = "No more than one exceedance",
                    Rationale = ifelse(n_Samples_assessable >= 4, "Data Sufficient",
                                       "Data Insufficient"),
                    Exceed = ifelse(n_Exceed > 1 | (n_Samples == 1 & n_Exceed == 1),
                                    "Yes", "No"))
  })
  as.data.frame(dplyr::bind_rows(results))
}
