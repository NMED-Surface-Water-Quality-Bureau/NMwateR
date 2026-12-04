test_that("Nutrients Streams calc works", {
  df_Chem_combined <- NMwateR::example_chemistry_processed
  df_DU_processed <- NMwateR::example_DU_processed

  ## Nutrients (Streams) ####
  Nutrients_Streams_list <- Nutrients_Streams(Chem_table = df_Chem_combined
                                              , DU_table = df_DU_processed)

  df_Nutrients_Streams <- Nutrients_Streams_list$Nutrients_Streams

  n_row_code <- nrow(df_Nutrients_Streams)
  n_unique_WATER_ID_code <- length(unique(df_Nutrients_Streams$WATER_ID))
  n_unique_Category_code <- length(unique(df_Nutrients_Streams$Category))

  # dev values taken from run of R code that was developed by Tetra Tech
  # dev code ran on 12/05/2025 using Chama project
  n_row_dev <- 46
  n_unique_WATER_ID_dev <- 46
  n_unique_Category_dev <- 3

  testthat::expect_equal(n_row_code, n_row_dev)
  testthat::expect_equal(n_unique_WATER_ID_code, n_unique_WATER_ID_dev)
  testthat::expect_equal(n_unique_Category_code, n_unique_Category_dev)

})

stream_nutrient_fixture <- function(samples = c(4, 6), tn = c(0.8, 0.1)
                                    , tp = c(0.08, 0.01), delta = c(0.5, 0.5)) {
  chem <- dplyr::bind_rows(lapply(seq_along(samples), function(i) {
    n <- samples[i]
    data.frame(WATER_ID = "AU1", WATER_NAME = "Test stream", PROJECT_NAME = "Survey"
               , STATION = paste0("Site", i), STATION_NAME = paste0("Station ", i)
               , SAMPLING_EVENT_TYPE = rep(c("RIVER/STREAM-CHEMICAL", "RIVER/STREAM-CHEMICAL"
                                             , "RIVER/STREAM-CHEMICAL", "LONG TERM DEPLOYMENT"), n)
               , DATE = rep(as.Date("2026-07-01") + seq_len(n), each = 4)
               , TIME = "10:00", ACTIVITY_TYPE = "Sample-Routine"
               , SAMPLE_TYPE = "Surface Water", SAMPLE_FRACTION = "Total"
               , CHR_UID = rep(c(1418, 1416, 1674, 999919), n)
               , CHARACTERISTIC_NAME = rep(c("NO2+NO3", "TKN", "Phosphorus as P", "Daily delta DO"), n)
               , MEASUREMENT_num = rep(c(tn[i]/2, tn[i]/2, tp[i], delta[i]), n)
               , UNITS = "mgL", ASSESSABILITY_QUALIFIER_CODE = "BOTH"
               , ACT_START_DATE = as.Date("2026-07-01"), ACT_END_DATE = as.Date("2026-07-02"))
  }))
  du <- data.frame(WATER_ID = "AU1", DU = "ColdWAL", Waterbody = "STREAM, PERENNIAL"
                   , TN_SITE_CLASS = "Steep", TP_SITE_CLASS = "Steep", ECOREGION = "21d"
                   , ELEVATION = 6000, Criteria_Name = "DO_WQC", Criteria_Value = 6
                   , CHR_UID = 985, CHR_UID_Unique = "985")
  list(chem = chem, du = du)
}

test_that("mixed stations give binary nutrient exceedances and one AU conclusion (issue #7)", {
  input <- stream_nutrient_fixture()
  result <- Nutrients_Streams(input$chem, input$du)
  rows <- subset(result$Nutrients_Streams_Indiv_Res, CHR_UID %in% c(1415, 1674))
  expect_equal(nrow(rows), 2L)
  expect_equal(rows$n_Exceed, c(1, 1))
  expect_equal(rows$Exceed, c("Yes", "Yes"))
  expect_equal(rows$Delist_eligible, c("No", "No"))
  expect_equal(rows$STATION, c("Site1", "Site1"))
  expect_equal(rows$n_Samples, c(4L, 4L))
  expect_equal(rows$MEASUREMENT_median, c(0.8, 0.08))
  expect_equal(nrow(result$Nutrients_Streams), 1L)
  expect_equal(result$Nutrients_Streams$Category, "3c")
  reversed <- Nutrients_Streams(input$chem[nrow(input$chem):1, ], input$du)
  expect_equal(reversed, result)
})

test_that("station medians pool activity, sample, fraction, qualifier and project metadata", {
  input <- stream_nutrient_fixture(samples = 4, tn = 0.1, tp = 0.01, delta = 0.5)
  last <- input$chem$DATE == max(input$chem$DATE)
  input$chem$MEASUREMENT_num[last & input$chem$CHR_UID %in% c(1418, 1416)] <- 0.45
  input$chem$MEASUREMENT_num[last & input$chem$CHR_UID == 1674] <- 0.2
  input$chem$ACTIVITY_TYPE[last] <- "Sample-Replicate"
  input$chem$SAMPLE_TYPE[last] <- "Other"
  input$chem$SAMPLE_FRACTION[last] <- "Total Recoverable"
  input$chem$ASSESSABILITY_QUALIFIER_CODE[last] <- "NON"
  input$chem$PROJECT_NAME[last] <- "Other survey"
  result <- Nutrients_Streams(input$chem, input$du)
  rows <- subset(result$Nutrients_Streams_Indiv_Res, CHR_UID %in% c(1415, 1674))
  expect_equal(nrow(rows), 2L)
  expect_equal(rows$MEASUREMENT_median, c(0.1, 0.01))
  expect_equal(rows$n_Samples, c(4L, 4L))
  expect_equal(rows$n_Exceed, c(0, 0))
  expect_equal(rows$Exceed, c("No", "No"))
  expect_equal(rows$Delist_eligible, c("Yes", "Yes"))
  expect_equal(result$Nutrients_Streams$Category, "1 or 2")
})

test_that("limited station data cannot borrow sample sufficiency from another station", {
  input <- stream_nutrient_fixture(samples = c(1, 6))
  result <- Nutrients_Streams(input$chem, input$du)
  rows <- subset(result$Nutrients_Streams_Indiv_Res, CHR_UID %in% c(1415, 1674))
  expect_equal(rows$n_Samples, c(1L, 1L))
  expect_equal(rows$n_Exceed, c(1, 1))
  expect_equal(rows$Exceed, rep("Limited Data, Exceedance", 2))
  expect_equal(result$Nutrients_Streams$Category, "3c")

  input <- stream_nutrient_fixture(samples = c(2, 2), tn = c(0.1, 0.1), tp = c(0.01, 0.01))
  result <- Nutrients_Streams(input$chem, input$du)
  rows <- subset(result$Nutrients_Streams_Indiv_Res, CHR_UID %in% c(1415, 1674))
  expect_equal(rows$Exceed, rep("Limited Data, No Exceedance", 2))
  expect_equal(result$Nutrients_Streams$Category, "3b")
})

test_that("site classes apply to the whole AU without multiplying samples by DU rows", {
  input <- stream_nutrient_fixture(samples = 4, tn = 0.4, tp = 0.05, delta = 0.5)
  other <- input$du
  other$DU <- "WWAL"
  other$TN_SITE_CLASS <- "Flat"
  other$TP_SITE_CLASS <- "High-Volcanic"
  input$du <- rbind(input$du, other, input$du)
  result <- Nutrients_Streams(input$chem, input$du)
  rows <- subset(result$Nutrients_Streams_Indiv_Res, CHR_UID %in% c(1415, 1674))
  expect_equal(nrow(rows), 4L)
  expect_true(all(rows$n_Samples == 4))
  expect_true(all(rows$n_Exceed == 1))
  expect_equal(sort(unique(rows$Criteria_Value)), c(0.03, 0.3))
  expect_equal(nrow(result$Nutrients_Streams), 2L)
  expect_true(all(result$Nutrients_Streams$Category == "3c"))
})

test_that("delta DO retains observation counts and nutrient results work with assessment", {
  input <- stream_nutrient_fixture(delta = c(2, 0.5))
  result <- Nutrients_Streams(input$chem, input$du)
  delta <- subset(result$Nutrients_Streams_Indiv_Res, CHR_UID == 999919)
  expect_equal(delta$n_Samples, 10L)
  expect_equal(delta$n_Exceed, 4)
  expect_equal(delta$Exceed, "Yes")
  expect_equal(result$Nutrients_Streams$Category, "4 or 5")
  expect_silent(assessed <- assessment(Nutrients_Streams_table = result$Nutrients_Streams))
  expect_equal(assessed$Assess_DU_Res$Determination, "Not Supporting")
  expect_equal(assessed$Assess_AU_Res$Overall_Category, "5")
})

test_that("limited nutrient excursions take precedence over supporting nutrient data", {
  input <- stream_nutrient_fixture(samples = c(1, 6), tp = c(0.01, 0.01))
  result <- Nutrients_Streams(input$chem, input$du)
  rows <- result$Nutrients_Streams_Indiv_Res
  expect_equal(rows$Exceed[rows$CHR_UID == 1415], "Limited Data, Exceedance")
  expect_equal(rows$Exceed[rows$CHR_UID == 1674], "No")
  expect_equal(result$Nutrients_Streams$Enrichment_causal, "Limited Data, Exceedance")
  expect_equal(result$Nutrients_Streams$Category, "3c")
})

test_that("projects do not split AU conclusions and equality is not an excursion", {
  input <- stream_nutrient_fixture(samples = 4, tn = 0.3, tp = 0.03, delta = 0.5)
  input$chem$PROJECT_NAME[input$chem$CHR_UID %in% c(1418, 1416)] <- "Nitrogen survey"
  result <- Nutrients_Streams(input$chem, input$du)
  expect_equal(nrow(result$Nutrients_Streams), 1L)
  expect_equal(result$Nutrients_Streams$PROJECT_NAME, "Nitrogen survey; Survey")
  expect_equal(result$Nutrients_Streams$Category, "1 or 2")
  rows <- subset(result$Nutrients_Streams_Indiv_Res, CHR_UID %in% c(1415, 1674))
  expect_equal(rows$n_Exceed, c(0, 0))
})
