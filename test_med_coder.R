# ==============================================================================
# End-to-End Synthetic Test Suite for rxnorm_atc_med_coder.R
# ==============================================================================
# Builds synthetic NLM-format RXNCONSO.RRF & RXNREL.RRF files in tempdir(),
# executes build_rxnorm_atc_tables(), load_med_reference(), and code_medications(),
# and asserts every audited bug fix and edge case passes.

# Run from the repository root directory:
#   source("test_med_coder.R")
# Requires CRAN packages: dplyr, tibble, stringdist
# Install first: install.packages(c("dplyr", "tibble", "stringdist"))

source("rxnorm_atc_med_coder.R")

tmp_dir <- tempfile("rxnorm_test_")
dir.create(tmp_dir, recursive = TRUE)
rrf_dir <- file.path(tmp_dir, "rrf")
dir.create(rrf_dir)

# Helper to format valid 18-col + trailing-pipe RXNCONSO lines
mk_conso <- function(rxcui, sab, tty, code, str, lat = "ENG", suppress = "N") {
  paste(
    rxcui, lat, "", "", "", "", "", "A1", "", "", "", sab, tty, code, str, "", suppress, "",
    sep = "|"
  ) %>% paste0("|")
}

# Helper to format valid 16-col + trailing-pipe RXNREL lines
mk_rel <- function(cui1, cui2, rela, sab = "RXNORM", suppress = "N") {
  paste(
    cui1, "", "CUI", "RO", cui2, "", "CUI", rela, "", "", sab, "", "", "", suppress, "",
    sep = "|"
  ) %>% paste0("|")
}

# --- Synthetic RXNCONSO.RRF ---
conso_lines <- c(
  # Ingredients (IN)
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
  mk_conso("117", "RXNORM", "IN", "117", "valproic acid"),
  mk_conso("118", "RXNORM", "IN", "118", "aspirin"),
  mk_conso("119", "RXNORM", "IN", "119", "lamotrigine"),
  mk_conso("120", "RXNORM", "IN", "120", "terbinafine"),
  mk_conso("121", "RXNORM", "IN", "121", "losartan"),
  # Stray quote resilience test
  mk_conso("199", "RXNORM", "IN", "199", 'bandage 2" gauze'),

  # Precise ingredient (PIN)
  mk_conso("201", "RXNORM", "PIN", "201", "valproate sodium"),

  # Multi-ingredient (MIN with slash -> should not pollute match_dict)
  mk_conso("301", "RXNORM", "MIN", "301", "fluoxetine / olanzapine"),

  # Brand names (BN)
  mk_conso("401", "RXNORM", "BN", "401", "Prozac"),
  mk_conso("402", "RXNORM", "BN", "402", "Symbyax"),
  mk_conso("403", "RXNORM", "BN", "403", "Toprol-XL"),
  mk_conso("404", "RXNORM", "BN", "404", "Humulin N"),
  mk_conso("405", "RXNORM", "BN", "405", "Wellbutrin"),
  mk_conso("406", "RXNORM", "BN", "406", "Contrave"),
  mk_conso("407", "RXNORM", "BN", "407", "Timoptic"),
  mk_conso("408", "RXNORM", "BN", "408", "Wegovy"),
  mk_conso("409", "RXNORM", "BN", "409", "Seroquel"),
  mk_conso("410", "RXNORM", "BN", "410", "Risperdal"),
  mk_conso("411", "RXNORM", "BN", "411", "Lamictal"),
  mk_conso("412", "RXNORM", "BN", "412", "Lamisil"),

  # SBD / SCD / SCDC chain for combo brand Symbyax (402) and Contrave (406)
  mk_conso("501", "RXNORM", "SBD",  "501", "fluoxetine 25 MG / olanzapine 6 MG Oral Capsule [Symbyax]"),
  mk_conso("502", "RXNORM", "SCD",  "502", "fluoxetine 25 MG / olanzapine 6 MG Oral Capsule"),
  mk_conso("503", "RXNORM", "SCDC", "503", "fluoxetine 25 MG"),
  mk_conso("504", "RXNORM", "SCDC", "504", "olanzapine 6 MG"),
  mk_conso("511", "RXNORM", "SBD",  "511", "bupropion 90 MG / naltrexone 8 MG Oral Tablet [Contrave]"),
  mk_conso("512", "RXNORM", "SCD",  "512", "bupropion 90 MG / naltrexone 8 MG Oral Tablet"),
  mk_conso("513", "RXNORM", "SCDC", "513", "bupropion 90 MG"),
  mk_conso("514", "RXNORM", "SCDC", "514", "naltrexone 8 MG"),

  # Suppressed row (must be ignored)
  mk_conso("999", "RXNORM", "IN", "999", "obsoletedrug", suppress = "Y"),
  # Non-RXNORM/ATC row (must be ignored)
  mk_conso("101", "NDDF", "IN", "9999", "fluoxetine"),

  # WHO ATC codes (including 5-char Level-4 N05AN trap on Lithium!)
  mk_conso("101", "ATC", "IN", "N06AB03", "fluoxetine"),
  mk_conso("102", "ATC", "IN", "N05AH03", "olanzapine"),
  mk_conso("103", "ATC", "IN", "C09AA03", "lisinopril"),
  mk_conso("104", "ATC", "IN", "C03AA03", "hydrochlorothiazide"),
  mk_conso("105", "ATC", "IN", "A10BA02", "metformin"),
  mk_conso("106", "ATC", "PT", "N05AN",   "Lithium"),          # 5-char Level-4 trap!
  mk_conso("106", "ATC", "IN", "N05AN01", "lithium"),          # 7-char Level-5
  mk_conso("107", "ATC", "IN", "N05AB04", "prochlorperazine"),
  mk_conso("108", "ATC", "IN", "C07AB02", "metoprolol"),
  mk_conso("109", "ATC", "IN", "C07AA06", "timolol"),
  mk_conso("109", "ATC", "IN", "S01ED01", "timolol"),
  mk_conso("110", "ATC", "IN", "N06AX12", "bupropion"),
  mk_conso("111", "ATC", "IN", "N07BB04", "naltrexone"),
  mk_conso("112", "ATC", "IN", "A10BJ06", "semaglutide"),
  mk_conso("113", "ATC", "IN", "C02AC01", "clonidine"),
  mk_conso("114", "ATC", "IN", "N05AH04", "quetiapine"),
  mk_conso("115", "ATC", "IN", "N05AX08", "risperidone"),
  mk_conso("116", "ATC", "IN", "A10AC01", "insulin (human)"),
  mk_conso("117", "ATC", "IN", "N03AG01", "valproic acid"),
  mk_conso("118", "ATC", "IN", "B01AC06", "acetylsalicylic acid"),
  mk_conso("119", "ATC", "IN", "N03AX09", "lamotrigine"),
  mk_conso("120", "ATC", "IN", "D01BA02", "terbinafine"),
  mk_conso("121", "ATC", "IN", "C09CA01", "losartan")
)
writeLines(conso_lines, file.path(rrf_dir, "RXNCONSO.RRF"))

# --- Synthetic RXNREL.RRF ---
rel_lines <- c(
  # PIN -> IN
  mk_rel("201", "117", "form_of"),
  # MIN -> IN
  mk_rel("301", "101", "has_part"),
  mk_rel("301", "102", "has_part"),
  # Single-ingredient BNs -> IN
  mk_rel("401", "101", "tradename_of"), # Prozac -> fluoxetine
  mk_rel("403", "108", "tradename_of"), # Toprol-XL -> metoprolol
  mk_rel("404", "116", "tradename_of"), # Humulin N -> insulin isophane
  mk_rel("405", "110", "tradename_of"), # Wellbutrin -> bupropion
  mk_rel("407", "109", "tradename_of"), # Timoptic -> timolol
  mk_rel("408", "112", "tradename_of"), # Wegovy -> semaglutide
  mk_rel("409", "114", "tradename_of"), # Seroquel -> quetiapine
  mk_rel("410", "115", "tradename_of"), # Risperdal -> risperidone
  mk_rel("411", "119", "tradename_of"), # Lamictal -> lamotrigine
  mk_rel("412", "120", "tradename_of"), # Lamisil -> terbinafine
  # Combo BN Symbyax via SBD -> SCD -> SCDC -> IN
  mk_rel("402", "501", "ingredient_of"),
  mk_rel("501", "502", "tradename_of"),
  mk_rel("502", "503", "consists_of"),
  mk_rel("502", "504", "consists_of"),
  mk_rel("503", "101", "has_ingredient"),
  mk_rel("504", "102", "has_ingredient"),
  # Combo BN Contrave via SBD -> SCD -> SCDC -> IN
  mk_rel("406", "511", "ingredient_of"),
  mk_rel("511", "512", "tradename_of"),
  mk_rel("512", "513", "consists_of"),
  mk_rel("512", "514", "consists_of"),
  mk_rel("513", "110", "has_ingredient"),
  mk_rel("514", "111", "has_ingredient")
)
writeLines(rel_lines, file.path(rrf_dir, "RXNREL.RRF"))

# --- Test 1: Build flat R reference bundle & CSVs + overwrite=FALSE check ---
ref_rds <- file.path(tmp_dir, "test_ref.rds")
csv_dir <- file.path(tmp_dir, "csv_out")
build_rxnorm_atc_tables(rrf_dir, ref_rds, out_csv_dir = csv_dir, overwrite = TRUE)
stopifnot(file.exists(ref_rds))
stopifnot(file.exists(file.path(csv_dir, "term_to_ing.csv")))
stopifnot(file.exists(file.path(csv_dir, "ing_to_atc.csv")))

# Should skip cleanly without crashing when overwrite = FALSE
build_rxnorm_atc_tables(rrf_dir, ref_rds, overwrite = FALSE)

# Verify no 5-char ATC codes entered ing_to_atc
bundle <- readRDS(ref_rds)
stopifnot(all(nchar(bundle$ing_to_atc$atc_code) == 7L))
stopifnot(!any(grepl("/", bundle$term_to_ing$term_str, fixed = TRUE)))

# --- Test 2: Load reference & run comprehensive cohort test ---
cfg <- CONFIG
cfg$manual_crosswalk_path <- "manual_crosswalk_template.csv"
med_ref <- load_med_reference(ref_rds, config = cfg)

cohort <- tibble::tribble(
  ~study_id, ~meds_raw,
  "P01_fuzzy_and_exact",   "Lisinorprill 10mg daily, Metforman 500 mg BID, Prozac 20mg",
  "P02_combo_and_neg_and", "Symbyax 6/25, stopped taking seroquel and risperdal, Vitamin D3",
  "P03_lithium_prochlor",  "lithium 300mg, prochlorperazine 10mg",
  "P04_toprol_humulin",    "Toprol-XL 50mg daily; Humulin-N 20 units",
  "P05_toprol_space",      "Toprol XL 25mg, valproate sodium 500mg",
  "P06_hyphen_combo",      "lisinopril-hctz 20/12.5, olanzapine-fluoxetine",
  "P07_wellbutrin_xl",     "Wellbutrin XL 150mg, valproic acd 500mg",
  "P08_brand_overrides",   "Contrave, Timoptic",
  "P09_quit_stop_paren",   "bupropion to quit smoking, lisinopril (formerly took losartan)",
  "P10_paren_stopped",     "seroquel (stopped), risperdal stopped, timolol 0.5% eye drops",
  "P11_patch_and_phrase",  "clonidine skin patch, take a water pill daily",
  "P12_partial_review",    "prozac xyzunknownmed, lamisal, heart pill",
  "P13_na_string",         "N/A",
  "P14_long_mixed",        NA_character_,
  "P14_long_mixed",        "prozac helps stop panic",
  "P15_all_na",            NA_character_
)

res <- code_medications(
  participant_df = cohort,
  id_col         = "study_id",
  text_col       = "meds_raw",
  ref            = med_ref,
  config         = cfg
)

pc <- res$participant_classes
get_row <- function(id) pc[pc$study_id == id, ]

check_cls <- function(id, ap, ad, dm, htn) {
  r <- get_row(id)
  ok <- identical(c(r$antipsychotic, r$antidepressant, r$antidiabetic, r$antihypertensive),
                  as.integer(c(ap, ad, dm, htn)))
  if (!ok) {
    stop(sprintf(
      "FAIL %s: expected (%d,%d,%d,%d), got (%d,%d,%d,%d)",
      id, ap, ad, dm, htn, r$antipsychotic, r$antidepressant, r$antidiabetic, r$antihypertensive
    ))
  }
}

# Assert exact 1/0 expectations for every single test participant
check_cls("P01_fuzzy_and_exact",   0, 1, 1, 1) # lisinorprill + metforman + prozac
check_cls("P02_combo_and_neg_and", 1, 1, 0, 0) # Symbyax = AP+AD; seroquel+risperdal negated
check_cls("P03_lithium_prochlor",  0, 0, 0, 0) # Lithium (N05AN/N05AN01) + prochlorperazine excluded
check_cls("P04_toprol_humulin",    0, 0, 1, 1) # Toprol-XL + Humulin N
check_cls("P05_toprol_space",      0, 0, 0, 1) # Toprol XL (space variant) + valproate sodium PIN
check_cls("P06_hyphen_combo",      1, 1, 0, 1) # lisinopril-hctz + olanzapine-fluoxetine
check_cls("P07_wellbutrin_xl",     0, 1, 0, 0) # Wellbutrin XL stripped fallback + valproic acd fuzzy
check_cls("P08_brand_overrides",   0, 0, 0, 0) # Contrave & Timoptic excluded at brand level
check_cls("P09_quit_stop_paren",   0, 1, 0, 1) # "quit smoking" & "(formerly took losartan)" NOT negated
check_cls("P10_paren_stopped",     0, 0, 0, 0) # seroquel (stopped) + risperdal stopped + timolol eye drops
check_cls("P11_patch_and_phrase",  0, 0, 0, 1) # clonidine skin patch + embedded "water pill"
check_cls("P12_partial_review",    0, 1, 0, 0) # prozac matched; xyzunknownmed, lamisal & heart pill queued
check_cls("P13_na_string",         0, 0, 0, 0) # N/A -> 0s
check_cls("P14_long_mixed",        0, 1, 0, 0) # long-format participant with NA + prozac
check_cls("P15_all_na",            0, 0, 0, 0) # na_if_missing_response=FALSE -> strictly 0s

# Verify P06 matched BOTH lisinopril and hydrochlorothiazide
p06_ings <- res$audit_matches %>% filter(participant_id == "P06_hyphen_combo") %>% pull(ing_name)
stopifnot(all(c("lisinopril", "hydrochlorothiazide", "olanzapine", "fluoxetine") %in% p06_ings))

# Verify P05 exact-matched valproate sodium PIN -> valproic acid IN
p05_ings <- res$audit_matches %>% filter(participant_id == "P05_toprol_space") %>% pull(ing_name)
stopifnot("valproic acid" %in% p05_ings)

# Verify P07 full-phrase fuzzy match ("valproic acd" -> "valproic acid") WITHOUT leaking "acd"
p07_ings <- res$audit_matches %>% filter(participant_id == "P07_wellbutrin_xl") %>% pull(ing_name)
stopifnot("valproic acid" %in% p07_ings)
stopifnot(!("acd" %in% res$review_queue$unresolved_token))

# Verify P02 kept negated clause intact as 1 suppressed record covering BOTH drugs
p02_neg <- res$audit_matches %>%
  filter(participant_id == "P02_combo_and_neg_and", is_negated)
stopifnot(nrow(p02_neg) == 1L, grepl("seroquel and risperdal", p02_neg$raw_segment, ignore.case = TRUE))

# Verify P10 negated "risperdal stopped" (trailing stopped) as well as "seroquel (stopped)"
p10_neg <- res$audit_matches %>%
  filter(participant_id == "P10_paren_stopped", is_negated)
stopifnot(nrow(p10_neg) == 2L)

# Verify P12 partial multi-word unresolved word, look-alike tie ("lamisal"), AND stopword-only ("heart pill")
rq <- res$review_queue
stopifnot("xyzunknownmed" %in% rq$unresolved_token)
stopifnot("heart pill" %in% rq$unresolved_token)
lamisal_row <- rq[rq$unresolved_token == "lamisal", ]
stopifnot(nrow(lamisal_row) == 1L, lamisal_row$match_tier == "review_ambiguous_fuzzy")

# Verify participant_review separate table (1/0 flag + human-readable reason)
pr <- res$participant_review
stopifnot(nrow(pr) == nrow(pc))
stopifnot(identical(names(pr)[1], "study_id"))
stopifnot(all(pr$needs_manual_review %in% c(0L, 1L)))
flagged <- pr[pr$needs_manual_review == 1L, ]
stopifnot(nrow(flagged) == 1L, identical(flagged$study_id, "P12_partial_review"))
stopifnot(identical(flagged$n_review_items, 3L))
stopifnot(grepl("heart pill", flagged$review_reason, fixed = TRUE))
stopifnot(grepl("lamisal", flagged$review_reason, fixed = TRUE))
stopifnot(grepl("xyzunknownmed", flagged$review_reason, fixed = TRUE))
stopifnot(all(is.na(pr$review_reason[pr$needs_manual_review == 0L])))

# Verify N/A did NOT leak into review_queue and DID appear in suppressed_segments
stopifnot(!any(rq$unresolved_token %in% c("n", "a", "na", "n/a")))
stopifnot("N/A" %in% res$suppressed_segments$raw_segment)

# --- Test 3: na_if_missing_response = TRUE on long-format data ---
cfg_na <- cfg
cfg_na$na_if_missing_response <- TRUE
res_na <- code_medications(cohort, id_col = "study_id", text_col = "meds_raw", ref = med_ref, config = cfg_na)
p14_na <- res_na$participant_classes[res_na$participant_classes$study_id == "P14_long_mixed", ]
p15_na <- res_na$participant_classes[res_na$participant_classes$study_id == "P15_all_na", ]
stopifnot(identical(p14_na$antidepressant, 1L))       # NOT wiped to NA!
stopifnot(is.na(p15_na$antidepressant))               # All rows NA -> NA_integer_

# --- Test 4: Brand sensitivity toggle (Wegovy excluded from antidiabetic) ---
cfg_glp <- cfg
cfg_glp$exclude_brand_antidiabetic <- c("wegovy")
ref_glp <- load_med_reference(ref_rds, config = cfg_glp)
res_wegovy_default <- code_medications(tibble(id = "W1", txt = "Wegovy"), "id", "txt", med_ref, cfg)
res_wegovy_excl    <- code_medications(tibble(id = "W1", txt = "Wegovy"), "id", "txt", ref_glp, cfg_glp)
stopifnot(identical(res_wegovy_default$participant_classes$antidiabetic, 1L))
stopifnot(identical(res_wegovy_excl$participant_classes$antidiabetic,    0L))
# Verify zero-flagged-participant cohort edge case in participant_review
stopifnot(identical(res_wegovy_default$participant_review$needs_manual_review, 0L))
stopifnot(identical(res_wegovy_default$participant_review$n_review_items, 0L))
stopifnot(is.na(res_wegovy_default$participant_review$review_reason))

# --- Test 5: Crosswalk validation MUST error loudly on bad target / plural class ---
bad_mc1 <- file.path(tmp_dir, "bad_mc1.csv")
writeLines(c(
  "raw_token_clean,target_ingredient_name,target_class_override,action",
  "hctz,hydrochlorthiazide_typo,,map_ingredient"
), bad_mc1)
err1 <- tryCatch({ load_and_validate_crosswalk(bad_mc1, med_ref); FALSE }, error = function(e) TRUE)
stopifnot(err1)

bad_mc2 <- file.path(tmp_dir, "bad_mc2.csv")
writeLines(c(
  "raw_token_clean,target_ingredient_name,target_class_override,action",
  "bp pill,,antihypertensives,map_class_only"
), bad_mc2)
err2 <- tryCatch({ load_and_validate_crosswalk(bad_mc2, med_ref); FALSE }, error = function(e) TRUE)
stopifnot(err2)

# --- Test 6: Missing participant ID MUST error loudly ---
err3 <- tryCatch({
  code_medications(tibble(id = c("A", NA), txt = c("Prozac", "Prozac")), "id", "txt", med_ref, cfg)
  FALSE
}, error = function(e) TRUE)
stopifnot(err3)

cat("\nALL TESTS PASSED! Summary of coded test cohort:\n")
print(pc, n = 20)
cat("\nReview Queue:\n")
print(rq)
cat("\nSuppressed Segments QC:\n")
print(res$suppressed_segments)

unlink(tmp_dir, recursive = TRUE)
