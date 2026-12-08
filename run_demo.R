# ==============================================================================
# Quick Demo: Offline Free-Text Medication Coding on Synthetic Sample Data
# ==============================================================================
# Run from the repository root directory:
#   source("run_demo.R")
#
# What this script does:
#   1. If you have already built your real RxNorm reference bundle
#      (`local_rxnorm_atc_reference.rds`), it uses that automatically.
#   2. Otherwise, it builds a tiny SYNTHETIC demo reference in tempdir()
#      covering the medications in `example_data/sample_medications.csv` so you
#      can test the full pipeline immediately—even before downloading NLM RxNorm.
#   3. Codes `example_data/sample_medications.csv` into binary (1/0) indicators
#      and saves the 4 output tables into `demo_output/`.
# ==============================================================================

source("rxnorm_atc_med_coder.R")

sample_csv <- file.path("example_data", "sample_medications.csv")
if (!file.exists(sample_csv)) {
  stop("Cannot find ", sample_csv, ". Run this script from the repository root directory.")
}

out_dir <- "demo_output"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# Helper to build a tiny synthetic RRF vocabulary ONLY for the quick demo
build_synthetic_demo_reference <- function() {
  tmp_dir <- tempfile("rxnorm_demo_")
  rrf_dir <- file.path(tmp_dir, "rrf")
  dir.create(rrf_dir, recursive = TRUE)

  mk_conso <- function(rxcui, sab, tty, code, str) {
    paste(rxcui, "ENG", "", "", "", "", "", "A1", "", "", "", sab, tty, code, str, "", "N", "",
          sep = "|") %>% paste0("|")
  }
  mk_rel <- function(cui1, cui2, rela) {
    paste(cui1, "", "CUI", "RO", cui2, "", "CUI", rela, "", "", "RXNORM", "", "", "", "N", "",
          sep = "|") %>% paste0("|")
  }

  conso_lines <- c(
    # Base ingredients (IN)
    mk_conso("101", "RXNORM", "IN", "101", "fluoxetine"),
    mk_conso("102", "RXNORM", "IN", "102", "olanzapine"),
    mk_conso("103", "RXNORM", "IN", "103", "lisinopril"),
    mk_conso("104", "RXNORM", "IN", "104", "hydrochlorothiazide"),
    mk_conso("105", "RXNORM", "IN", "105", "metformin"),
    mk_conso("106", "RXNORM", "IN", "106", "lithium"),
    mk_conso("107", "RXNORM", "IN", "107", "prochlorperazine"),
    mk_conso("108", "RXNORM", "IN", "108", "metoprolol"),
    mk_conso("109", "RXNORM", "IN", "109", "timolol"),
    mk_conso("110", "RXNORM", "IN", "110", "bupropion"),
    mk_conso("111", "RXNORM", "IN", "111", "naltrexone"),
    mk_conso("112", "RXNORM", "IN", "112", "semaglutide"),
    mk_conso("113", "RXNORM", "IN", "113", "clonidine"),
    mk_conso("114", "RXNORM", "IN", "114", "quetiapine"),
    mk_conso("115", "RXNORM", "IN", "115", "risperidone"),
    mk_conso("116", "RXNORM", "IN", "116", "insulin isophane"),
    mk_conso("117", "RXNORM", "IN", "117", "sertraline"),
    mk_conso("118", "RXNORM", "IN", "118", "amlodipine"),
    mk_conso("119", "RXNORM", "IN", "119", "atorvastatin"),
    mk_conso("120", "RXNORM", "IN", "120", "losartan"),
    mk_conso("121", "RXNORM", "IN", "121", "sitagliptin"),
    mk_conso("122", "RXNORM", "IN", "122", "aripiprazole"),
    mk_conso("123", "RXNORM", "IN", "123", "trazodone"),
    mk_conso("124", "RXNORM", "IN", "124", "lamotrigine"),
    mk_conso("125", "RXNORM", "IN", "125", "terbinafine"),
    mk_conso("126", "RXNORM", "IN", "126", "aspirin"),
    # Brand names (BN)
    mk_conso("401", "RXNORM", "BN", "401", "Prozac"),
    mk_conso("402", "RXNORM", "BN", "402", "Symbyax"),
    mk_conso("403", "RXNORM", "BN", "403", "Toprol-XL"),
    mk_conso("404", "RXNORM", "BN", "404", "Humulin N"),
    mk_conso("405", "RXNORM", "BN", "405", "Wellbutrin"),
    mk_conso("406", "RXNORM", "BN", "406", "Contrave"),
    mk_conso("407", "RXNORM", "BN", "407", "Timoptic"),
    mk_conso("408", "RXNORM", "BN", "408", "Ozempic"),
    mk_conso("409", "RXNORM", "BN", "409", "Seroquel"),
    mk_conso("410", "RXNORM", "BN", "410", "Risperdal"),
    mk_conso("411", "RXNORM", "BN", "411", "Janumet"),
    mk_conso("412", "RXNORM", "BN", "412", "Abilify"),
    mk_conso("413", "RXNORM", "BN", "413", "Lamictal"),
    mk_conso("414", "RXNORM", "BN", "414", "Lamisil"),
    # Multi-ingredient brand chains (Symbyax, Contrave, Janumet)
    mk_conso("501", "RXNORM", "SBD",  "501", "fluoxetine 25 MG / olanzapine 6 MG Oral Capsule [Symbyax]"),
    mk_conso("502", "RXNORM", "SCD",  "502", "fluoxetine 25 MG / olanzapine 6 MG Oral Capsule"),
    mk_conso("503", "RXNORM", "SCDC", "503", "fluoxetine 25 MG"),
    mk_conso("504", "RXNORM", "SCDC", "504", "olanzapine 6 MG"),
    mk_conso("511", "RXNORM", "SBD",  "511", "bupropion 90 MG / naltrexone 8 MG Oral Tablet [Contrave]"),
    mk_conso("512", "RXNORM", "SCD",  "512", "bupropion 90 MG / naltrexone 8 MG Oral Tablet"),
    mk_conso("513", "RXNORM", "SCDC", "513", "bupropion 90 MG"),
    mk_conso("514", "RXNORM", "SCDC", "514", "naltrexone 8 MG"),
    mk_conso("521", "RXNORM", "SBD",  "521", "metformin 500 MG / sitagliptin 50 MG Oral Tablet [Janumet]"),
    mk_conso("522", "RXNORM", "SCD",  "522", "metformin 500 MG / sitagliptin 50 MG Oral Tablet"),
    mk_conso("523", "RXNORM", "SCDC", "523", "metformin 500 MG"),
    mk_conso("524", "RXNORM", "SCDC", "524", "sitagliptin 50 MG"),
    # WHO ATC Level-5 codes
    mk_conso("101", "ATC", "IN", "N06AB03", "fluoxetine"),
    mk_conso("102", "ATC", "IN", "N05AH03", "olanzapine"),
    mk_conso("103", "ATC", "IN", "C09AA03", "lisinopril"),
    mk_conso("104", "ATC", "IN", "C03AA03", "hydrochlorothiazide"),
    mk_conso("105", "ATC", "IN", "A10BA02", "metformin"),
    mk_conso("106", "ATC", "IN", "N05AN01", "lithium"),
    mk_conso("107", "ATC", "IN", "N05AB04", "prochlorperazine"),
    mk_conso("108", "ATC", "IN", "C07AB02", "metoprolol"),
    mk_conso("109", "ATC", "IN", "C07AA06", "timolol"),
    mk_conso("110", "ATC", "IN", "N06AX12", "bupropion"),
    mk_conso("111", "ATC", "IN", "N07BB04", "naltrexone"),
    mk_conso("112", "ATC", "IN", "A10BJ06", "semaglutide"),
    mk_conso("113", "ATC", "IN", "C02AC01", "clonidine"),
    mk_conso("114", "ATC", "IN", "N05AH04", "quetiapine"),
    mk_conso("115", "ATC", "IN", "N05AX08", "risperidone"),
    mk_conso("116", "ATC", "IN", "A10AC01", "insulin (human)"),
    mk_conso("117", "ATC", "IN", "N06AB06", "sertraline"),
    mk_conso("118", "ATC", "IN", "C08CA01", "amlodipine"),
    mk_conso("119", "ATC", "IN", "C10AA05", "atorvastatin"),
    mk_conso("120", "ATC", "IN", "C09CA01", "losartan"),
    mk_conso("121", "ATC", "IN", "A10BH01", "sitagliptin"),
    mk_conso("122", "ATC", "IN", "N05AX12", "aripiprazole"),
    mk_conso("123", "ATC", "IN", "N06AX05", "trazodone"),
    mk_conso("124", "ATC", "IN", "N03AX09", "lamotrigine"),
    mk_conso("125", "ATC", "IN", "D01BA02", "terbinafine"),
    mk_conso("126", "ATC", "IN", "B01AC06", "acetylsalicylic acid")
  )

  rel_lines <- c(
    mk_rel("401", "101", "tradename_of"),
    mk_rel("403", "108", "tradename_of"),
    mk_rel("404", "116", "tradename_of"),
    mk_rel("405", "110", "tradename_of"),
    mk_rel("407", "109", "tradename_of"),
    mk_rel("408", "112", "tradename_of"),
    mk_rel("409", "114", "tradename_of"),
    mk_rel("410", "115", "tradename_of"),
    mk_rel("412", "122", "tradename_of"),
    mk_rel("413", "124", "tradename_of"),
    mk_rel("414", "125", "tradename_of"),
    # Symbyax -> fluoxetine + olanzapine
    mk_rel("402", "501", "ingredient_of"),
    mk_rel("501", "502", "tradename_of"),
    mk_rel("502", "503", "consists_of"),
    mk_rel("502", "504", "consists_of"),
    mk_rel("503", "101", "has_ingredient"),
    mk_rel("504", "102", "has_ingredient"),
    # Contrave -> bupropion + naltrexone
    mk_rel("406", "511", "ingredient_of"),
    mk_rel("511", "512", "tradename_of"),
    mk_rel("512", "513", "consists_of"),
    mk_rel("512", "514", "consists_of"),
    mk_rel("513", "110", "has_ingredient"),
    mk_rel("514", "111", "has_ingredient"),
    # Janumet -> metformin + sitagliptin
    mk_rel("411", "521", "ingredient_of"),
    mk_rel("521", "522", "tradename_of"),
    mk_rel("522", "523", "consists_of"),
    mk_rel("522", "524", "consists_of"),
    mk_rel("523", "105", "has_ingredient"),
    mk_rel("524", "121", "has_ingredient")
  )

  writeLines(conso_lines, file.path(rrf_dir, "RXNCONSO.RRF"))
  writeLines(rel_lines,   file.path(rrf_dir, "RXNREL.RRF"))

  demo_rds <- file.path(tmp_dir, "synthetic_demo_ref.rds")
  build_rxnorm_atc_tables(rrf_dir, demo_rds, overwrite = TRUE)
  list(rds = demo_rds, tmp_dir = tmp_dir)
}

# Use real RxNorm reference if already built locally; otherwise use synthetic demo vocabulary
demo_tmp <- NULL
if (file.exists(CONFIG$ref_rds_path)) {
  message("Using your real local RxNorm/ATC reference: ", CONFIG$ref_rds_path)
  ref_path <- CONFIG$ref_rds_path
} else {
  message("No real RxNorm reference found at '", CONFIG$ref_rds_path, "'.")
  message("Running with a small SYNTHETIC demo vocabulary (for testing only; download NLM RxNorm for real data).")
  demo_obj <- build_synthetic_demo_reference()
  ref_path <- demo_obj$rds
  demo_tmp <- demo_obj$tmp_dir
}

med_ref <- load_med_reference(ref_path, config = CONFIG)

sample_df <- utils::read.csv(
  sample_csv,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

res <- code_medications(
  participant_df = sample_df,
  id_col         = "participant_id",
  text_col       = "raw_med_text",
  ref            = med_ref,
  config         = CONFIG
)

utils::write.csv(res$participant_classes, file.path(out_dir, "coded_medication_classes.csv"),       row.names = FALSE)
utils::write.csv(res$participant_review,  file.path(out_dir, "medication_participant_review.csv"),  row.names = FALSE)
utils::write.csv(res$audit_matches,       file.path(out_dir, "medication_match_audit.csv"),         row.names = FALSE)
utils::write.csv(res$review_queue,        file.path(out_dir, "medication_manual_review_queue.csv"), row.names = FALSE)
utils::write.csv(res$suppressed_segments, file.path(out_dir, "medication_suppressed_qc.csv"),       row.names = FALSE)

cat("\n=== Coded Participant-Level Classes (1 = yes, 0 = no) ===\n")
print(res$participant_classes, n = 30)

cat("\n=== Participants Flagged for Manual Review (separate table) ===\n")
print(res$participant_review %>% filter(.data$needs_manual_review == 1L), n = 30)

cat("\n=== Manual Review Queue (unmatched / ambiguous tokens) ===\n")
print(res$review_queue, n = 30)

cat("\n=== Suppressed Segments QC (negated / non-systemic) ===\n")
print(res$suppressed_segments, n = 30)

cat("\nDemo CSV outputs written to: ", normalizePath(out_dir), "\n", sep = "")

if (!is.null(demo_tmp)) unlink(demo_tmp, recursive = TRUE)
