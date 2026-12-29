#### R script used to test NMED assessment workflow
# Developed by Ben Block, Tetra Tech; Ben.Block@tetratech.com
## Hannah Ferriby, Tetra Tech; Hannah.Ferriby@tetratech.com
### and Kateri Salk, Tetra Tech; Kateri.SalkGundersen@tetratech.com
# Date created: 11/07/2025
# Date last updated: 11/24/2026
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# R version 4.5.2 (2025-10-31 ucrt) -- "[Not] Part in a Rumble"

# Libraries needed
library(devtools)

# Load package before accessing its example data.
devtools::load_all()

# specify input files ####
data(example_criteria_table)
data(example_parameter_table)
data(example_SQUID_RStudio_table)
data(example_SQUID_DU_table)
data(example_SQUID_LTD_table)
data(example_SQUID_LakeProfile_table)

# Data Prep ####
my_data_list <- Data_Prep(criteria_table = example_criteria_table
                          , parameter_table = example_parameter_table
                          , SQUID_RStudio_table = example_SQUID_RStudio_table
                          , SQUID_DU_table = example_SQUID_DU_table
                          , SQUID_LTD_table = example_SQUID_LTD_table
                          , SQUID_LakeProfile_table = example_SQUID_LakeProfile_table)

## Pull out dataframes ####
df_Chem_combined <- my_data_list$Chem_Combined
df_DU_processed <- my_data_list$DU_Processed
df_Criteria <- my_data_list$Criteria_Formatted

# cleanup
rm(example_criteria_table, example_parameter_table, example_SQUID_RStudio_table
   , example_SQUID_DU_table, example_SQUID_LTD_table
   , example_SQUID_LakeProfile_table, my_data_list)

# Water quality analyses ####
## Conventionals ALU ####
df_Conv_ALU <- Conventionals_ALU(Chem_table = df_Chem_combined
                                 , DU_table = df_DU_processed)

## Toxics ALU (nonHDM) ####
# Hardness-dependent metals excluded
df_Tox_ALU_nHDM <- Toxics_ALU_nonHDM(Chem_table = df_Chem_combined
                                     , DU_table = df_DU_processed
                                     , Criteria_table = df_Criteria)

## Toxics ALU (HDM) ####
# Hardness-dependent metals only
Toxics_ALU_HDM_list <- Toxics_ALU_HDM(Chem_table = df_Chem_combined
                                    , DU_table = df_DU_processed
                                    , Criteria_table = df_Criteria)


df_Toxics_ALU_HDM <- Toxics_ALU_HDM_list$Toxics_ALU_HDM
df_Toxics_ALU_HDM_Indiv_Res <- Toxics_ALU_HDM_list$Toxics_ALU_HDM_Indiv_Res

# cleanup
rm(Toxics_ALU_HDM_list)

## Conventionals LW ####
df_Conventionals_LW <- Conventionals_LW(Chem_table = df_Chem_combined
                                        , DU_table = df_DU_processed
                                        , Criteria_table = df_Criteria)

## Salinity IRR ####
df_Salinity_IRR <- Salinity_IRR(Chem_table = df_Chem_combined
                                , DU_table = df_DU_processed)

## Toxics HH ####
df_Toxics_HH <- Toxics_HH(Chem_table = df_Chem_combined
                          , Criteria_table = df_Criteria)

## Toxics DWS ####
df_Toxics_DWS <- Toxics_DWS(Chem_table = df_Chem_combined
                            , Criteria_table = df_Criteria)

## Toxics IRR ####
df_Toxics_IRR <- Toxics_IRR(Chem_table = df_Chem_combined
                            , Criteria_table = df_Criteria)

## Toxics WH ####
df_Toxics_WH <- Toxics_WH(Chem_table = df_Chem_combined
                          , Criteria_table = df_Criteria)

## Toxics LW ####
df_Toxics_LW <- Toxics_LW(Chem_table = df_Chem_combined
                          , Criteria_table = df_Criteria)

## Adjusted gross alpha and combined radium
df_Gross_Alpha <- Gross_Alpha(df_Chem_combined, df_Criteria)

## Bacteria PCR/SCR ###
df_Bacteria_PCR_SCR <- Bacteria_PCR_SCR(Chem_table = df_Chem_combined
                                        , DU_table = df_DU_processed)

## pH PCR ####
df_pH_PCR <- pH_PCR(Chem_table = df_Chem_combined
                    , DU_table = df_DU_processed)

## Turbidity ALU ####
Turbidity_ALU_list <- Turbidity_ALU(Chem_table = df_Chem_combined
                                    , DU_table = df_DU_processed
                                    , Criteria_table = df_Criteria)

df_Turbidity_ALU <- Turbidity_ALU_list$Turbidity_ALU
df_Turbidity_ALU_Indiv_Res <- Turbidity_ALU_list$Turbidity_ALU_Indiv_Res

## LTD ALU ####
df_LTD_ALU <- LTD_ALU(Chem_table = df_Chem_combined
                      , DU_table = df_DU_processed)

## Nutrients (Lakes) ####
Nutrients_Lakes_list <- Nutrients_Lakes(Chem_table = df_Chem_combined
                                        , DU_table = df_DU_processed)

df_Nutrients_Lakes <- Nutrients_Lakes_list$Nutrients_Lakes
df_Nutrients_Lakes_Indiv_Res <- Nutrients_Lakes_list$Nutrients_Lakes_Indiv_Res

## Nutrients (Streams) ####
Nutrients_Streams_list <- Nutrients_Streams(Chem_table = df_Chem_combined
                                        , DU_table = df_DU_processed)

df_Nutrients_Streams <- Nutrients_Streams_list$Nutrients_Streams
df_Nutrients_Streams_Indiv_Res <- Nutrients_Streams_list$Nutrients_Streams_Indiv_Res

# Assessment ####
assessment_list <- assessment(Conventionals_ALU_table = df_Conv_ALU
                       , Bacteria_PCR_SCR_table = df_Bacteria_PCR_SCR
                       , Conventionals_LW_table = df_Conventionals_LW
                       , LTD_ALU_table = df_LTD_ALU
                       , Nutrients_Lakes_table = df_Nutrients_Lakes
                       , Nutrients_Streams_table = df_Nutrients_Streams
                       , pH_PCR_table = df_pH_PCR
                       , Salinity_IRR_table = df_Salinity_IRR
                       , Toxics_ALU_nonHDM_table = df_Tox_ALU_nHDM
                       , Toxics_ALU_HDM_table = df_Toxics_ALU_HDM
                       , Toxics_DWS_table = df_Toxics_DWS
                       , Toxics_HH_table = df_Toxics_HH
                       , Toxics_IRR_table = df_Toxics_IRR
                       , Toxics_LW_table = df_Toxics_LW
                       , Gross_Alpha_table = df_Gross_Alpha
                       , Toxics_WH_table = df_Toxics_WH
                       , Turbidity_ALU_table = df_Turbidity_ALU
                       , Criteria_table = df_Criteria
                       , Cycle = 2028)

df_Assess_Indiv_Res <- assessment_list$Assess_Indiv_Res
df_Assess_DU_Res <- assessment_list$Assess_DU_Res
df_Assess_AU_Res <- assessment_list$Assess_AU_Res
df_Assess_Upload_Report <- assessment_list$Assess_Upload_Report

df_Assess_Upload_Report_FS <- assessment_list$Assess_Upload_Report_FS
df_Assess_Upload_Report_NS <- assessment_list$Assess_Upload_Report_NS
df_Assess_Upload_Report_3C3B <- assessment_list$Assess_Upload_Report_3C3B

# Export every current output by name, including empty reports with headers.
# FS includes F/X use records; there is no separate _NA report.
export_assessment <- function(results, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  for (nm in names(results)) {
    readr::write_csv(results[[nm]], file.path(output_dir, paste0(nm, ".csv")))
  }
}
export_assessment(assessment_list, file.path("outputs", "assessment_initial"))

# Post-AV workflow (run after reviewing the exported Assess_DU_Res.csv) ####
# Keep the complete table and supporting statistics. Edit Individual_Category,
# add AV_Notes, and enter DELISTING_REASON for explicit delistings. Use
# assessment_delisting_reasons() to view reason choices and suggested categories.
# Keep Original_R_Category for automatic AV change notes. Clear
# ASSESSMENT_FRACTION only when it should be resolved again from criteria.
# Resolve any missing DU values against the project's designated-use data
# before the final run; verified rows require a nonblank DU.
#
# verified_results <- readr::read_csv(
#   file.path("outputs", "assessment_initial", "Assess_DU_Res.csv"),
#   col_types = readr::cols(.default = readr::col_character()))
# final_assessment <- assessment(Verified_results_table = verified_results,
#                                Criteria_table = df_Criteria, Cycle = 2028)
# export_assessment(final_assessment, file.path("outputs", "assessment_post_AV"))

