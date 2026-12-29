gross_alpha_chem <- function(value = c(16, 16, 15, 2)) {
  data.frame(WATER_ID = "AU1", WATER_NAME = "River", PROJECT_NAME = "Survey"
             , STATION = "Site1", DATE = as.Date("2026-09-01") + seq_along(value)
             , TIME = "10:00", SAMPLING_EVENT_TYPE = "RIVER/STREAM-CHEMICAL"
             , SAMPLE_TYPE = "Surface Water", SAMPLE_FRACTION = "Total"
             , CHR_UID = "2337", CHARACTERISTIC_NAME = "Gross alpha"
             , MEASUREMENT_num = value, UNITS = "pCiL", LESS_THAN_YN = "N")
}

gross_alpha_criteria <- function() {
  data.frame(CHR_UID = "2337", Criteria_Type = c("DWS", "LW")
             , Magnitude_Numeric = 15, UNITS = "pCiL")
}

gross_alpha_component <- function(chem, id, value, units = "pCiL") {
  chem$CHR_UID <- id
  chem$CHARACTERISTIC_NAME <- "Supporting radionuclide"
  chem$MEASUREMENT_num <- value
  chem$UNITS <- units
  chem
}

test_that("Data_Prep retains supporting activities without parameter rows", {
  raw <- NMwateR::example_SQUID_RStudio_table
  ids <- c("1981002", "198004", "198007", "198005", "198003", "1757", "1759",
           "100000", "500000", "300000", "300002", "300001", "20000", "20001", "20002")
  support <- raw[rep(which(raw$CHR_UID == 1757)[1], length(ids)), ]
  support$CHR_UID <- ids
  params <- NMwateR::example_parameter_table
  prepared <- Data_Prep(NMwateR::example_criteria_table,
                        params[!params$CHR_UID %in% ids, ], support,
                        NMwateR::example_SQUID_DU_table)
  expect_true(all(ids %in% prepared$Chem_Combined$CHR_UID))
})

test_that("Gross Alpha follows sample-count and strict criterion rules", {
  crit <- gross_alpha_criteria()
  result <- Gross_Alpha(gross_alpha_chem(), crit)
  expect_equal(result$n_Samples, c(4L, 4L))
  expect_equal(result$n_Exceed, c(2, 2))
  expect_equal(result$Exceed, c("Yes", "Yes"))
  expect_equal(result$Rationale, rep("Data Sufficient", 2))

  for (n in c(1, 2, 3, 4, 10, 20)) {
    chem <- gross_alpha_chem(c(16, rep(15, n - 1)))
    result <- Gross_Alpha(chem, crit)
    expect_equal(result$n_Exceed, c(1, 1))
    expect_equal(result$Exceed, rep(ifelse(n == 1, "Yes", "No"), 2))
    expect_equal(result$Rationale, rep(ifelse(n < 4, "Data Insufficient"
                                             , "Data Sufficient"), 2))
  }
  expect_equal(Gross_Alpha(gross_alpha_chem(c(16, 17)), crit)$Rationale
               , rep("Data Insufficient", 2))
})

test_that("Gross Alpha keeps the highest result across reference standards", {
  chem <- gross_alpha_chem(c(16, 15))
  chem$CHARACTERISTIC_NAME <- "Gross alpha (nat-Uranium ref std)"
  thorium <- chem
  thorium$CHARACTERISTIC_NAME <- "Gross alpha (Thorium-230 ref std)"
  thorium$MEASUREMENT_num <- c(20, 17)
  americium <- chem
  americium$CHARACTERISTIC_NAME <- "Gross alpha (Americium-241 ref std)"
  americium$MEASUREMENT_num <- 50
  result <- Gross_Alpha(rbind(chem, thorium, americium, chem), gross_alpha_criteria())
  expect_equal(result$n_Samples, c(2L, 2L))
  expect_equal(attr(result, "Sample_Results")$MEASUREMENT_num, c(50, 50))
  expect_equal(result$n_Exceed, c(2, 2))
  chem$CHARACTERISTIC_NAME <- "Gross alpha"
  thorium$CHARACTERISTIC_NAME <- "Gross alpha"
  result <- Gross_Alpha(rbind(chem, thorium), gross_alpha_criteria())
  expect_equal(attr(result, "Sample_Results")$MEASUREMENT_num, c(20, 17))
})

test_that("Gross Alpha converts uranium once and retains radium-226", {
  chem <- gross_alpha_chem(c(20, 20, 20))
  u <- gross_alpha_component(chem, "1981002", c(10, 0.01, 6.7)
                             , c("ug/l", "mgL", "pCi/L"))
  isotope <- gross_alpha_component(chem, "198003", 9)
  ra <- gross_alpha_component(chem, "1757", 5)
  am <- gross_alpha_component(chem, "100000", c(1, -2, 8))
  am$LESS_THAN_YN[3] <- "Y"
  result <- Gross_Alpha(rbind(chem, u, u, isotope, ra, am), gross_alpha_criteria())
  samples <- attr(result, "Sample_Results")
  expect_equal(samples$Uranium_pCiL, rep(6.7, 3))
  expect_equal(samples$ADJ_GROSS_ALPHA, c(12.3, 13.3, 13.3))
  expect_equal(result$n_Samples, c(3L, 3L))
  expect_equal(result$n_Exceed, c(0, 0))
})

test_that("Gross Alpha handles isotope alternatives without overlapping sums", {
  chem <- gross_alpha_chem(50)
  ids <- c("198004", "198007", "198005", "198003", "300002", "300001"
            , "300000", "20000", "20001", "20002", "500000")
  values <- c(1, 2, 3, 4, 5, 6, 1, 1, 1, 1, 1)
  components <- Map(function(id, value) gross_alpha_component(chem, id, value)
                     , ids, values)
  result <- Gross_Alpha(do.call(rbind, c(list(chem), components)), gross_alpha_criteria())
  samples <- attr(result, "Sample_Results")
  expect_equal(samples$Uranium_pCiL, 8)
  expect_equal(samples$Other_pCiL, 11)
  expect_equal(samples$ADJ_GROSS_ALPHA, 31)
  result <- Gross_Alpha(rbind(chem, gross_alpha_component(chem, "198003", 4))
                         , gross_alpha_criteria())
  expect_equal(attr(result, "Sample_Results")$ADJ_GROSS_ALPHA, 46)
})

test_that("Gross Alpha never borrows supporting results across events", {
  chem <- gross_alpha_chem(c(20, 20))
  chem$STATION[2] <- "Site2"
  u <- gross_alpha_component(chem[1, ], "1981002", 10, "ugL")
  unmatched <- u
  unmatched$TIME <- "11:00"
  unmatched$MEASUREMENT_num <- 100
  result <- Gross_Alpha(rbind(chem, u, unmatched), gross_alpha_criteria())
  expect_equal(attr(result, "Sample_Results")$ADJ_GROSS_ALPHA, c(13.3, 20))
})

test_that("daily matching records the uranium source even for non-detects", {
  chem <- gross_alpha_chem(rep(20, 4))
  u <- gross_alpha_component(chem[1:2, ], "1981002", 10, "ugL")
  u$TIME <- NA_character_
  u$PROJECT_NAME <- "Other"
  u$SAMPLE_FRACTION <- "Dissolved"
  u$SAMPLING_EVENT_TYPE <- "Other"
  u$LESS_THAN_YN[2] <- "Y"
  isotope <- gross_alpha_component(chem[1:3, ], "198003", 5)
  other <- gross_alpha_component(chem[4, ], "1981002", 12)
  other$WATER_ID <- "Different AU"
  result <- Gross_Alpha(rbind(chem, u, isotope, other), gross_alpha_criteria())
  samples <- attr(result, "Sample_Results")
  expect_equal(samples$Uranium_Source, c("total U", "total U", "isotopes", "none"))
  expect_equal(samples$Uranium_pCiL, c(6.7, 0, 5, 0))
  av <- assessment(Gross_Alpha_table = result)$Assess_DU_Res
  expect_equal(unique(av$Uranium_Source), "isotopes, none, total U")
})

test_that("combined radium pairs daily maxima, counts reported limits and uses shared criteria", {
  chem <- gross_alpha_chem(c(1, 2, 3))
  ra226 <- gross_alpha_component(chem, "1757", c(10, 12, 40))
  ra228 <- gross_alpha_component(chem[1:2, ], "1759", 20)
  ra228$TIME <- "11:00"
  ra228$LESS_THAN_YN <- "Y"
  duplicate <- gross_alpha_component(ra226[1, ], "1757", 5)
  crit <- data.frame(CHR_UID = c("1757", "1759", "1757"),
                     Criteria_Type = c("LW", "LW", "DWS"),
                     Magnitude_Numeric = c(15, 15, 2.5), UNITS = "pCiL")
  for (second in c(12, 10)) {
    ra226$MEASUREMENT_num[2] <- second
    result <- Gross_Alpha(rbind(duplicate, ra226, ra228), crit)
    expect_equal(result$DU, "LW")
    expect_equal(result$n_Samples, 2)
    expect_equal(result$Criteria_value, 30)
    expect_equal(attr(result, "Radium_Results")$Combined_pCiL, c(30, 20 + second))
    upload <- assessment(Gross_Alpha_table = result)$Assess_Upload_Report_3C3B
    expect_equal(upload$PARAM_NAME, "Radium")
    expect_equal(upload$PARAM_STATE_IR_CAT, if (second > 10) "3C" else "3B")
  }
})

test_that("Gross Alpha excludes nonassessable reporting limits and missing values", {
  chem <- gross_alpha_chem(c(20, 15, 14, NA, 16))
  chem$LESS_THAN_YN <- c("Y", "Y", "Y", "N", "N")
  u <- gross_alpha_component(chem, "1981002", 10, "ugL")
  u$LESS_THAN_YN <- "N"
  result <- Gross_Alpha(rbind(chem, u), gross_alpha_criteria())
  expect_equal(result$n_Samples_assessable, c(2L, 2L))
  expect_equal(result$n_Exceed, c(0, 0))
  expect_equal(result$Rationale, rep("Data Insufficient", 2))
})

test_that("Gross Alpha reproduces the workbook's two-event counting example", {
  # dev/66Animas017.3_Adj_Gross_Alpha_datachecks.xlsx: two preferred refs/event.
  # Retain Ra-226 per NMAC, so adjusted values differ from workbook subtraction.
  chem <- gross_alpha_chem(c(2, 89.5))
  other_ref <- chem
  other_ref$MEASUREMENT_num <- c(1.8, 83.2)
  u <- gross_alpha_component(chem, "1981002", c(3, 4), "ugL")
  ra <- gross_alpha_component(chem, "1757", c(0.16, 4.61))
  result <- Gross_Alpha(rbind(chem, other_ref, u, ra), gross_alpha_criteria())
  expect_equal(result$n_Samples, c(2L, 2L))
  expect_equal(result$n_Exceed, c(1, 1))
  expect_equal(result$Exceed, c("No", "No"))
  expect_equal(attr(result, "Sample_Results")$ADJ_GROSS_ALPHA, c(-0.01, 86.82))
})

test_that("Gross Alpha validates inputs and supports absent parameters", {
  chem <- gross_alpha_chem()
  crit <- gross_alpha_criteria()
  expect_error(Gross_Alpha(), "Chem_table.*required")
  expect_error(Gross_Alpha(chem), "Criteria_table.*required")
  expect_error(Gross_Alpha(chem[, names(chem) != "TIME"], crit), "TIME")
  chem$UNITS <- "mgL"
  expect_error(Gross_Alpha(chem, crit), "pCi/L")
  chem$UNITS <- "pCiL"
  chem$TIME[1] <- NA
  expect_error(Gross_Alpha(chem, crit), "nonmissing TIME")
  crit$Magnitude_Numeric[1] <- NA
  expect_error(Gross_Alpha(gross_alpha_chem(), crit), "one numeric")
  expect_equal(nrow(Gross_Alpha(gross_alpha_chem()[FALSE, ], gross_alpha_criteria())), 0L)
  crit <- gross_alpha_criteria()[FALSE, ]
  expect_equal(nrow(Gross_Alpha(gross_alpha_chem(), crit)), 0L)
})

test_that("assessment accepts Gross Alpha alongside toxics and uses adjusted results", {
  chem <- gross_alpha_chem(c(20, 20, 20, 20))
  u <- gross_alpha_component(chem, "1981002", 10, "ugL")
  crit <- gross_alpha_criteria()
  crit$TOXIC <- "Y"
  crit$DU <- crit$Criteria_Type
  crit$FRACTION <- "Total"
  gross <- Gross_Alpha(rbind(chem, u), crit)
  raw_dws <- Toxics_DWS(chem, crit)
  raw_lw <- Toxics_LW(chem, crit)
  expect_equal(raw_dws$n_Exceed, 4)
  other <- raw_dws
  other$CHR_UID <- "1234"
  other$CHARACTERISTIC_NAME <- "Other toxic"
  other$n_Exceed <- 0
  other$Exceed <- "No"

  expect_silent(result <- assessment(Gross_Alpha_table = gross
    , Toxics_DWS_table = rbind(raw_dws, other), Toxics_LW_table = raw_lw
    , Criteria_table = crit))
  rows <- result$Assess_DU_Res
  ga <- rows[rows$CHR_UID == 2337, ]
  expect_equal(nrow(ga), 2L)
  expect_equal(ga$Analysis_Source, rep("Gross_Alpha", 2))
  expect_equal(ga$n_Exceed, c(0, 0))
  expect_equal(ga$Individual_Category, c("2", "2"))
  expect_equal(nrow(rows[rows$CHR_UID == 1234, ]), 1L)
  expect_equal(nrow(result$Assess_Upload_Report_NS), 0L)
  expect_length(result, 7L)
  expect_silent(verified <- assessment(Verified_results_table = rows))
  expect_equal(verified$Assess_Upload_Report, result$Assess_Upload_Report)
})

test_that("assessment keeps low-N Gross Alpha out of toxic 5C", {
  for (values in list(c(16), c(15, 15), c(16, 15), c(16, 17), c(16, 17, 15, 15))) {
    gross <- Gross_Alpha(gross_alpha_chem(values), gross_alpha_criteria())
    expect_silent(result <- assessment(Gross_Alpha_table = gross))
    expected <- if (length(values) >= 4) "5" else if (any(values > 15)) "3c" else "3b"
    expect_equal(result$Assess_DU_Res$Individual_Category, rep(expected, 2))
    upload <- if (expected == "5") result$Assess_Upload_Report_NS else result$Assess_Upload_Report_3C3B
    expect_equal(unique(upload$PARAM_NAME), "Gross Alpha, Adjusted")
    expect_equal(unique(upload$PARAM_STATE_IR_CAT), if (expected == "5") "5A" else toupper(expected))
    expect_equal(unique(result$Assess_DU_Res$Uranium_Source), "none")
  }
  expect_error(assessment(Gross_Alpha_table = gross
    , Verified_results_table = result$Assess_DU_Res), "alone")
})
