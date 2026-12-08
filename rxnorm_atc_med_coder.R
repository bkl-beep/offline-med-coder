# ==============================================================================
# Offline Free-Text Medication Coder (RxNorm + WHO ATC, Flat R Tables)
# ==============================================================================
# Purpose:
#   100% local/offline, database-free R pipeline that:
#     1. Streams NLM RxNorm Full Monthly Release RRF files (`RXNCONSO.RRF` and
#        `RXNREL.RRF`) in low-memory chunks into compact flat R tables (`.rds`
#        and optional `.csv`).
#     2. Cleans and parses messy free-text self-reported medication responses
#        with negation, route, hyphenated-combo, and brand-override guardrails.
#     3. Applies tiered manual + exact + guarded fuzzy matching against the full
#        RxNorm vocabulary.
#     4. Outputs participant-level binary indicators (1 = yes, 0 = no) for:
#          - antipsychotic
#          - antidepressant
#          - antidiabetic
#          - antihypertensive
#
# Prerequisites:
#   1. Required CRAN R packages (must be installed before running):
#      install.packages(c("dplyr", "tibble", "stringdist"))
#   2. Download the NLM RxNorm FULL Monthly Release (free UMLS account required;
#      the public "Current Prescribable Content" subset omits SAB='ATC'):
#      https://www.nlm.nih.gov/research/umls/rxnorm/docs/rxnormfiles.html
#      Unzip so `rrf/RXNCONSO.RRF` and `rrf/RXNREL.RRF` exist locally.
#
# Privacy / Security:
#   - Zero network calls and zero external database servers. Everything stays
#     in local flat files on your encrypted workstation or HIPAA enclave.
# ==============================================================================

REQUIRED_PKGS <- c("dplyr", "tibble", "stringdist")
missing_pkgs <- REQUIRED_PKGS[!vapply(REQUIRED_PKGS, requireNamespace, logical(1L), quietly = TRUE)]
if (length(missing_pkgs) > 0L) {
  stop(
    "Missing required R package(s): ", paste(missing_pkgs, collapse = ", "), "\n",
    "Install them first with:\n  install.packages(c(",
    paste(sprintf('"%s"', missing_pkgs), collapse = ", "), "))",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(stringdist)
})


# ==============================================================================
# SECTION 0: CONFIGURATION
# ==============================================================================

CONFIG <- list(
  # Paths to NLM RxNorm Full Monthly Release RRF files & flat R reference output
  rxnorm_rrf_dir = "path/to/RxNorm_full_YYYYMMDD/rrf",
  ref_rds_path   = "local_rxnorm_atc_reference.rds",
  ref_csv_dir    = NULL, # Optional directory to also write term_to_ing.csv & ing_to_atc.csv

  # Optional local CSV for custom synonyms & manually adjudicated tokens
  # Required columns: raw_token_clean, target_ingredient_name, target_class_override, action
  # Optional column:  notes
  # Allowed action values: "map_ingredient", "map_class_only", "ignore"
  manual_crosswalk_path = "manual_crosswalk_template.csv",

  # Fuzzy-matching guardrails
  fuzzy_min_nchar     = 5L,   # Never fuzzy-match tokens shorter than 5 chars
  fuzzy_jw_threshold  = 0.90, # Minimum Jaro-Winkler similarity (0-1)
  fuzzy_max_dl_short  = 1L,   # Max Damerau-Levenshtein edits for 5-6 char tokens
  fuzzy_max_dl_long   = 2L,   # Max Damerau-Levenshtein edits for >=7 char tokens
  fuzzy_min_margin_jw = 0.03, # Min gap between best & 2nd-best distinct ingredient
  nthread             = {
    nc <- suppressWarnings(parallel::detectCores(logical = FALSE))
    if (is.na(nc) || nc < 2L) 1L else as.integer(nc) - 1L
  },

  # ATC-level exclusions (supports both exact 7-char codes and prefixes like "N05AN" / "C03CA")
  # Antipsychotics: N05A excluding lithium (N05AN / N05AN01) & prochlorperazine (N05AB04)
  exclude_antipsychotic_atc    = c("N05AN", "N05AB04"),
  # Antidepressants: N06A (optional sensitivity: add "N06AX05" for trazodone)
  exclude_antidepressant_atc   = character(0),
  # Antidiabetics: A10 (insulins A10A + non-insulin glucose-lowering agents A10B)
  exclude_antidiabetic_atc     = character(0),
  # Antihypertensives: C02, C03, C07, C08, C09
  # Optional sensitivity presets:
  #   - Off-label autism/ADHD/anxiety/PTSD meds: c("C02AC01", "C02AC02", "C07AA05", "C02CA01")
  #     (clonidine, guanfacine, propranolol, prazosin)
  #   - Loop diuretics (often HF/edema in older adults): add "C03CA"
  exclude_antihypertensive_atc = character(0),

  # Brand-level exclusions applied BEFORE collapsing brand names (BN) to ingredients (IN).
  # Prevents non-target indication brands from inheriting a target class via shared ingredient.
  exclude_brand_antipsychotic    = character(0),
  exclude_brand_antidepressant   = c("contrave", "zyban"),
  exclude_brand_antidiabetic     = character(0), # Optional weight-loss GLP-1 preset: c("wegovy", "zepbound", "saxenda")
  exclude_brand_antihypertensive = c(
    "timoptic", "timoptic xe", "timoptic-xe", "betimol", "istalol", "rogaine"
    # Optional ADHD-only brand preset for autistic cohorts: "intuniv", "kapvay"
  ),

  # Missing-response handling:
  # FALSE -> strictly 1/0 for every participant (including blank/NA free text)
  # TRUE  -> NA for participants whose ALL input rows have NA raw_text
  na_if_missing_response = FALSE
)

TARGET_CLASSES <- c("antipsychotic", "antidepressant", "antidiabetic", "antihypertensive")


# ==============================================================================
# SECTION 1: FLAT-FILE RXNORM / ATC TABLE BUILDER (NO EXTERNAL DATABASE)
# ==============================================================================

#' Stream-read a pipe-delimited RxNorm RRF file in chunks with fast regex pre-filtering
#'
#' Completely immune to embedded quotes, stray backslashes, and trailing pipes
#' because fields are split literally on `|` via `strsplit(..., fixed = TRUE)`.
read_rrf_filtered <- function(path,
                              prefilter_regex,
                              keep_indices,
                              col_names,
                              min_cols,
                              chunk_size = 250000L) {
  if (!file.exists(path)) stop("Missing RxNorm RRF file: ", path)

  con <- file(path, open = "r", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)

  chunks <- list()
  chunk_i <- 0L
  n_keep <- length(keep_indices)

  repeat {
    lines <- readLines(con, n = chunk_size, warn = FALSE)
    if (length(lines) == 0L) break

    lines <- lines[nzchar(lines)]
    if (length(lines) == 0L) next

    # Fast line-level pre-filter before splitting pipes
    if (!is.null(prefilter_regex)) {
      lines <- lines[grepl(prefilter_regex, lines, perl = TRUE)]
      if (length(lines) == 0L) next
    }

    split_list <- strsplit(lines, "|", fixed = TRUE)
    lens <- lengths(split_list)
    if (any(lens < min_cols)) {
      bad_n <- sum(lens < min_cols)
      stop(sprintf(
        "Malformed RRF rows in %s: %d lines have fewer than %d pipe-delimited columns.",
        basename(path), bad_n, min_cols
      ))
    }

    # Extract only needed columns directly into a list of character vectors
    cols_list <- vector("list", n_keep)
    names(cols_list) <- col_names
    for (j in seq_len(n_keep)) {
      idx <- keep_indices[j]
      cols_list[[j]] <- vapply(split_list, `[[`, character(1L), idx)
    }

    chunk_i <- chunk_i + 1L
    chunks[[chunk_i]] <- tibble::as_tibble(cols_list)
  }

  if (length(chunks) == 0L) {
    empty_cols <- stats::setNames(replicate(n_keep, character(0L), simplify = FALSE), col_names)
    return(tibble::as_tibble(empty_cols))
  }

  dplyr::bind_rows(chunks)
}

#' Build compact flat R tables (`term_to_ing` and `ing_to_atc`) from RxNorm RRF files
#'
#' Saves an `.rds` list (and optional flat `.csv` files) containing:
#'   - term_to_ing : Normalized lookup from IN/PIN/MIN/BN strings to base IN RXCUI(s)
#'   - ing_to_atc  : Base IN RXCUI to WHO ATC Level-5 (7-character) code(s)
#'   - metadata    : Build timestamp and row counts
build_rxnorm_atc_tables <- function(rxnorm_rrf_dir,
                                    out_rds_path,
                                    out_csv_dir = NULL,
                                    overwrite = TRUE,
                                    chunk_size = 250000L) {
  if (!overwrite && file.exists(out_rds_path)) {
    message("Reference file already exists and overwrite = FALSE: ", out_rds_path)
    return(invisible(out_rds_path))
  }

  rxnconso_path <- file.path(rxnorm_rrf_dir, "RXNCONSO.RRF")
  rxnrel_path   <- file.path(rxnorm_rrf_dir, "RXNREL.RRF")

  keep_ttys <- c("IN", "PIN", "MIN", "BN", "SBD", "SCD", "SCDC")
  keep_relas <- c(
    "tradename_of", "has_tradename",
    "has_ingredient", "ingredient_of",
    "has_part", "part_of",
    "form_of", "has_form",
    "consists_of", "constitutes"
  )

  # RXNCONSO.RRF columns (1-based):
  #   1=RXCUI, 2=LAT, 12=SAB, 13=TTY, 14=CODE, 15=STR, 17=SUPPRESS (18 data cols + trailing pipe)
  message("[1/4] Streaming RXNCONSO.RRF (RXNORM + ATC active records)...")
  conso <- read_rrf_filtered(
    path            = rxnconso_path,
    prefilter_regex = "\\|(RXNORM|ATC)\\|",
    keep_indices    = c(1L, 2L, 12L, 13L, 14L, 15L, 17L),
    col_names       = c("rxcui", "lat", "sab", "tty", "code", "str", "suppress"),
    min_cols        = 18L,
    chunk_size      = chunk_size
  ) %>%
    filter(
      .data$suppress == "N",
      (.data$sab == "RXNORM" & .data$lat == "ENG" & .data$tty %in% keep_ttys) |
        (.data$sab == "ATC")
    ) %>%
    select("rxcui", "sab", "tty", "code", "str") %>%
    distinct()

  n_atc <- sum(conso$sab == "ATC")
  if (n_atc == 0L) {
    stop(
      "No SAB='ATC' rows found in RXNCONSO.RRF. Make sure you downloaded the ",
      "NLM RxNorm FULL Monthly Release (not the public Current Prescribable Content subset)."
    )
  }

  # RXNREL.RRF columns (1-based):
  #   1=RXCUI1, 5=RXCUI2, 8=RELA, 11=SAB, 15=SUPPRESS (16 data cols + trailing pipe)
  message("[2/4] Streaming RXNREL.RRF (active RXNORM ingredient/brand relationships)...")
  rel <- read_rrf_filtered(
    path            = rxnrel_path,
    prefilter_regex = "\\|RXNORM\\|",
    keep_indices    = c(1L, 5L, 8L, 11L, 15L),
    col_names       = c("rxcui1", "rxcui2", "rela", "sab", "suppress"),
    min_cols        = 16L,
    chunk_size      = chunk_size
  ) %>%
    filter(
      .data$suppress == "N",
      .data$sab == "RXNORM",
      .data$rela %in% keep_relas,
      nzchar(.data$rxcui1),
      nzchar(.data$rxcui2)
    ) %>%
    distinct(.data$rxcui1, .data$rxcui2, .data$rela)

  message("[3/4] Resolving brands, salts (PIN), and combinations (MIN/SBD) to base IN + ATC...")

  rxn_only <- conso %>% filter(.data$sab == "RXNORM")

  ing_nodes <- rxn_only %>%
    filter(.data$tty == "IN") %>%
    distinct(ing_rxcui = .data$rxcui, ing_name = .data$str)

  pin_nodes <- rxn_only %>%
    filter(.data$tty == "PIN") %>%
    distinct(pin_rxcui = .data$rxcui, term_str = .data$str)

  min_nodes <- rxn_only %>%
    filter(.data$tty == "MIN") %>%
    distinct(min_rxcui = .data$rxcui, term_str = .data$str)

  bn_nodes <- rxn_only %>%
    filter(.data$tty == "BN") %>%
    distinct(bn_rxcui = .data$rxcui, term_str = .data$str)

  sbd_ids  <- rxn_only %>% filter(.data$tty == "SBD")  %>% distinct(sbd_rxcui  = .data$rxcui)
  scd_ids  <- rxn_only %>% filter(.data$tty == "SCD")  %>% distinct(scd_rxcui  = .data$rxcui)
  scdc_ids <- rxn_only %>% filter(.data$tty == "SCDC") %>% distinct(scdc_rxcui = .data$rxcui)

  # Helper: make relationship subset bidirectional on (from_cui, to_cui) to eliminate
  # any RXCUI1/RXCUI2 directionality pitfalls even if only one reciprocal edge exists
  rel_edges <- function(relas) {
    sub <- rel %>% filter(.data$rela %in% relas)
    bind_rows(
      transmute(sub, from_cui = .data$rxcui1, to_cui = .data$rxcui2),
      transmute(sub, from_cui = .data$rxcui2, to_cui = .data$rxcui1)
    ) %>%
      distinct()
  }

  e_form   <- rel_edges(c("form_of", "has_form"))
  e_part   <- rel_edges(c("has_part", "part_of"))
  e_trade  <- rel_edges(c("tradename_of", "has_tradename"))
  e_ing    <- rel_edges(c("has_ingredient", "ingredient_of"))
  e_tr_ing <- bind_rows(e_trade, e_ing) %>% distinct()
  e_cons   <- rel_edges(c("consists_of", "constitutes"))

  # PIN -> IN
  pin_to_in <- pin_nodes %>%
    inner_join(e_form, by = c("pin_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(ing_nodes, by = c("to_cui" = "ing_rxcui"), relationship = "many-to-many") %>%
    distinct(.data$pin_rxcui, .data$term_str, ing_rxcui = .data$to_cui, .data$ing_name)

  # MIN -> constituent IN(s) (direct or via PIN)
  min_to_in_direct <- min_nodes %>%
    inner_join(e_part, by = c("min_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(ing_nodes, by = c("to_cui" = "ing_rxcui"), relationship = "many-to-many") %>%
    distinct(.data$min_rxcui, .data$term_str, ing_rxcui = .data$to_cui, .data$ing_name)

  min_to_in_pin <- min_nodes %>%
    inner_join(e_part, by = c("min_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(
      pin_to_in %>% select("pin_rxcui", "ing_rxcui", "ing_name"),
      by = c("to_cui" = "pin_rxcui"),
      relationship = "many-to-many"
    ) %>%
    distinct(.data$min_rxcui, .data$term_str, .data$ing_rxcui, .data$ing_name)

  min_to_in <- bind_rows(min_to_in_direct, min_to_in_pin) %>% distinct()

  # BN -> IN (direct)
  bn_to_in_direct <- bn_nodes %>%
    inner_join(e_tr_ing, by = c("bn_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(ing_nodes, by = c("to_cui" = "ing_rxcui"), relationship = "many-to-many") %>%
    transmute(
      term_rxcui = .data$bn_rxcui, term_str = .data$term_str, term_tty = "BN",
      ing_rxcui = .data$to_cui, ing_name = .data$ing_name
    ) %>%
    distinct()

  # BN -> MIN -> IN
  bn_to_in_via_min <- bn_nodes %>%
    inner_join(e_tr_ing, by = c("bn_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(
      min_to_in %>% select("min_rxcui", "ing_rxcui", "ing_name"),
      by = c("to_cui" = "min_rxcui"),
      relationship = "many-to-many"
    ) %>%
    transmute(
      term_rxcui = .data$bn_rxcui, term_str = .data$term_str, term_tty = "BN",
      ing_rxcui = .data$ing_rxcui, ing_name = .data$ing_name
    ) %>%
    distinct()

  # BN -> SBD -> SCD -> SCDC -> IN (or PIN -> IN) for multi-ingredient brands (Symbyax, Janumet, etc.)
  bn_to_scdc <- bn_nodes %>%
    inner_join(e_ing, by = c("bn_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(sbd_ids, by = c("to_cui" = "sbd_rxcui")) %>%
    rename(sbd_rxcui = "to_cui") %>%
    inner_join(e_trade, by = c("sbd_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(scd_ids, by = c("to_cui" = "scd_rxcui")) %>%
    rename(scd_rxcui = "to_cui") %>%
    inner_join(e_cons, by = c("scd_rxcui" = "from_cui"), relationship = "many-to-many") %>%
    inner_join(scdc_ids, by = c("to_cui" = "scdc_rxcui")) %>%
    distinct(.data$bn_rxcui, .data$term_str, scdc_rxcui = .data$to_cui)

  bn_to_in_via_sbd <- bind_rows(
    bn_to_scdc %>%
      inner_join(e_ing, by = c("scdc_rxcui" = "from_cui"), relationship = "many-to-many") %>%
      inner_join(ing_nodes, by = c("to_cui" = "ing_rxcui"), relationship = "many-to-many") %>%
      transmute(
        term_rxcui = .data$bn_rxcui, term_str = .data$term_str, term_tty = "BN",
        ing_rxcui = .data$to_cui, ing_name = .data$ing_name
      ),
    bn_to_scdc %>%
      inner_join(e_ing, by = c("scdc_rxcui" = "from_cui"), relationship = "many-to-many") %>%
      inner_join(
        pin_to_in %>% select("pin_rxcui", "ing_rxcui", "ing_name"),
        by = c("to_cui" = "pin_rxcui"),
        relationship = "many-to-many"
      ) %>%
      transmute(
        term_rxcui = .data$bn_rxcui, term_str = .data$term_str, term_tty = "BN",
        ing_rxcui = .data$ing_rxcui, ing_name = .data$ing_name
      )
  ) %>%
    distinct()

  term_to_ing <- bind_rows(
    ing_nodes %>% transmute(
      term_rxcui = .data$ing_rxcui, term_str = .data$ing_name, term_tty = "IN",
      ing_rxcui = .data$ing_rxcui, ing_name = .data$ing_name
    ),
    pin_to_in %>% transmute(
      term_rxcui = .data$pin_rxcui, term_str = .data$term_str, term_tty = "PIN",
      ing_rxcui = .data$ing_rxcui, ing_name = .data$ing_name
    ),
    # Omit slash-delimited MIN strings (e.g. "fluoxetine / olanzapine") since input
    # text splits on "/" into individual ingredients; keep non-slash MIN if any exist
    min_to_in %>%
      filter(!grepl("/", .data$term_str, fixed = TRUE)) %>%
      transmute(
        term_rxcui = .data$min_rxcui, term_str = .data$term_str, term_tty = "MIN",
        ing_rxcui = .data$ing_rxcui, ing_name = .data$ing_name
      ),
    bn_to_in_direct,
    bn_to_in_via_min,
    bn_to_in_via_sbd
  ) %>%
    distinct()

  # Map base IN RXCUIs to WHO ATC Level-5 (strictly 7-character chemical substance) codes.
  # Checks both direct IN->ATC and PIN->ATC (rolled up to base IN).
  atc_level5 <- conso %>%
    filter(.data$sab == "ATC", nchar(.data$code) == 7L) %>%
    distinct(.data$rxcui, atc_code = .data$code, atc_name = .data$str)

  ing_to_atc <- bind_rows(
    ing_nodes %>%
      inner_join(atc_level5, by = c("ing_rxcui" = "rxcui"), relationship = "many-to-many") %>%
      select("ing_rxcui", "ing_name", "atc_code", "atc_name"),
    pin_to_in %>%
      select("pin_rxcui", "ing_rxcui", "ing_name") %>%
      distinct() %>%
      inner_join(atc_level5, by = c("pin_rxcui" = "rxcui"), relationship = "many-to-many") %>%
      select("ing_rxcui", "ing_name", "atc_code", "atc_name")
  ) %>%
    distinct()

  ref_bundle <- list(
    term_to_ing = term_to_ing,
    ing_to_atc  = ing_to_atc,
    metadata    = list(
      built_at       = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      rxnorm_rrf_dir = normalizePath(rxnorm_rrf_dir, mustWork = FALSE),
      n_term_to_ing  = nrow(term_to_ing),
      n_ing_to_atc   = nrow(ing_to_atc)
    )
  )

  message("[4/4] Writing flat R reference bundle to: ", out_rds_path)
  out_dir <- dirname(out_rds_path)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  saveRDS(ref_bundle, file = out_rds_path, compress = "xz")

  if (!is.null(out_csv_dir)) {
    if (!dir.exists(out_csv_dir)) dir.create(out_csv_dir, recursive = TRUE)
    utils::write.csv(term_to_ing, file.path(out_csv_dir, "term_to_ing.csv"), row.names = FALSE)
    utils::write.csv(ing_to_atc,  file.path(out_csv_dir, "ing_to_atc.csv"),  row.names = FALSE)
    message("      Also exported flat CSV tables to: ", out_csv_dir)
  }

  invisible(out_rds_path)
}


# ==============================================================================
# SECTION 2: NORMALIZATION, CLASS ASSIGNMENT & BRAND-LEVEL OVERRIDES
# ==============================================================================

#' Consistent string normalizer shared by dictionary, crosswalk, and input tokens
#' Keeps letters, digits, spaces, and internal hyphens; trims dangling hyphens.
normalize_med_string <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("[^a-z0-9\\s-]", " ", x, perl = TRUE)
  x <- gsub("-{2,}", "-", x, perl = TRUE)
  x <- gsub("(^|\\s)-+|-+(\\s|$)", " ", x, perl = TRUE)
  x <- trimws(gsub("\\s+", " ", x, perl = TRUE))
  x
}

#' Check whether each ATC code matches any code or prefix in `exclusions`
matches_atc_exclusion <- function(atc_codes, exclusions) {
  if (length(exclusions) == 0L) return(rep(FALSE, length(atc_codes)))
  exclusions <- toupper(trimws(exclusions))
  exclusions <- exclusions[nzchar(exclusions)]
  if (length(exclusions) == 0L) return(rep(FALSE, length(atc_codes)))
  rx <- paste0("^(", paste(exclusions, collapse = "|"), ")")
  grepl(rx, toupper(atc_codes), perl = TRUE)
}

#' Load flat `.rds` reference bundle and build target-class matching dictionary
load_med_reference <- function(ref_rds_path, config = CONFIG) {
  if (!file.exists(ref_rds_path)) {
    stop("Reference RDS file not found: ", ref_rds_path,
         "\nRun build_rxnorm_atc_tables() first.")
  }

  bundle <- readRDS(ref_rds_path)
  term_to_ing <- tibble::as_tibble(bundle$term_to_ing)
  ing_to_atc  <- tibble::as_tibble(bundle$ing_to_atc)

  # 1. Assign target classes per base ingredient (IN) from WHO ATC Level-5 codes
  ing_classes <- ing_to_atc %>%
    mutate(
      is_antipsychotic = grepl("^N05A", .data$atc_code) &
        !matches_atc_exclusion(.data$atc_code, config$exclude_antipsychotic_atc),

      is_antidepressant = grepl("^N06A", .data$atc_code) &
        !matches_atc_exclusion(.data$atc_code, config$exclude_antidepressant_atc),

      is_antidiabetic = grepl("^A10", .data$atc_code) &
        !matches_atc_exclusion(.data$atc_code, config$exclude_antidiabetic_atc),

      is_antihypertensive = grepl("^(C02|C03|C07|C08|C09)", .data$atc_code) &
        !matches_atc_exclusion(.data$atc_code, config$exclude_antihypertensive_atc)
    ) %>%
    group_by(.data$ing_rxcui, .data$ing_name) %>%
    summarise(
      atc_codes        = paste(sort(unique(.data$atc_code)), collapse = ";"),
      antipsychotic    = as.integer(any(.data$is_antipsychotic)),
      antidepressant   = as.integer(any(.data$is_antidepressant)),
      antidiabetic     = as.integer(any(.data$is_antidiabetic)),
      antihypertensive = as.integer(any(.data$is_antihypertensive)),
      .groups = "drop"
    )

  # 2. Build full normalized matching dictionary across ALL RxNorm ingredients
  #    (keeps non-target drugs so fuzzy matching never pulls them onto target drugs).
  #    Also adds space-separated variants for hyphenated terms (e.g., "toprol-xl" -> "toprol xl").
  base_dict <- term_to_ing %>%
    mutate(term_clean = normalize_med_string(.data$term_str)) %>%
    filter(nzchar(.data$term_clean), !grepl("^[0-9]+$", .data$term_clean))

  hyphen_variants <- base_dict %>%
    filter(grepl("-", .data$term_clean, fixed = TRUE)) %>%
    mutate(term_clean = normalize_med_string(gsub("-", " ", .data$term_clean, fixed = TRUE))) %>%
    filter(nzchar(.data$term_clean))

  ex_ap  <- normalize_med_string(config$exclude_brand_antipsychotic)
  ex_ad  <- normalize_med_string(config$exclude_brand_antidepressant)
  ex_dm  <- normalize_med_string(config$exclude_brand_antidiabetic)
  ex_htn <- normalize_med_string(config$exclude_brand_antihypertensive)

  match_dict <- bind_rows(base_dict, hyphen_variants) %>%
    mutate(
      tty_priority = case_when(
        .data$term_tty == "IN"  ~ 1L,
        .data$term_tty == "BN"  ~ 2L,
        .data$term_tty == "PIN" ~ 3L,
        .data$term_tty == "MIN" ~ 4L,
        TRUE                    ~ 5L
      )
    ) %>%
    # Enforce tty_priority: if identical term_clean appears under multiple TTYs,
    # keep ONLY rows from the highest-priority TTY (preserves all ingredients of combo BNs)
    group_by(.data$term_clean) %>%
    filter(.data$tty_priority == min(.data$tty_priority)) %>%
    ungroup() %>%
    distinct(.data$term_clean, .data$term_tty, .data$ing_rxcui, .data$ing_name) %>%
    left_join(ing_classes, by = c("ing_rxcui", "ing_name")) %>%
    mutate(
      antipsychotic    = ifelse(is.na(.data$antipsychotic),    0L, .data$antipsychotic),
      antidepressant   = ifelse(is.na(.data$antidepressant),   0L, .data$antidepressant),
      antidiabetic     = ifelse(is.na(.data$antidiabetic),     0L, .data$antidiabetic),
      antihypertensive = ifelse(is.na(.data$antihypertensive), 0L, .data$antihypertensive),

      # Apply brand-level indication exclusions BEFORE final classification
      bn_ex_ap  = .data$term_tty == "BN" & (.data$term_clean %in% ex_ap),
      bn_ex_ad  = .data$term_tty == "BN" & (.data$term_clean %in% ex_ad),
      bn_ex_dm  = .data$term_tty == "BN" & (.data$term_clean %in% ex_dm),
      bn_ex_htn = .data$term_tty == "BN" & (.data$term_clean %in% ex_htn),

      antipsychotic    = ifelse(.data$bn_ex_ap,  0L, .data$antipsychotic),
      antidepressant   = ifelse(.data$bn_ex_ad,  0L, .data$antidepressant),
      antidiabetic     = ifelse(.data$bn_ex_dm,  0L, .data$antidiabetic),
      antihypertensive = ifelse(.data$bn_ex_htn, 0L, .data$antihypertensive),

      brand_override_note = ifelse(
        .data$bn_ex_ap | .data$bn_ex_ad | .data$bn_ex_dm | .data$bn_ex_htn,
        "brand_class_excluded",
        NA_character_
      )
    ) %>%
    select(
      "term_clean", "term_tty", "ing_rxcui", "ing_name", "atc_codes",
      "antipsychotic", "antidepressant", "antidiabetic", "antihypertensive",
      "brand_override_note"
    )

  # Unique term strings for fuzzy matching (indexed with distinct ingredient key)
  fuzzy_vocab <- match_dict %>%
    filter(nchar(.data$term_clean) >= config$fuzzy_min_nchar) %>%
    group_by(.data$term_clean) %>%
    summarise(
      ing_rxcui_key = paste(sort(unique(.data$ing_rxcui)), collapse = "|"),
      .groups = "drop"
    )

  list(
    match_dict  = match_dict,
    ing_classes = ing_classes,
    fuzzy_vocab = fuzzy_vocab
  )
}


# ==============================================================================
# SECTION 3: FREE-TEXT PARSING, NEGATION/ROUTE FLAGGING & TIERED MATCHING
# ==============================================================================

MED_STOPWORDS <- c(
  "take", "taking", "took", "currently", "still", "daily", "everyday", "every",
  "morning", "night", "bedtime", "evening", "afternoon", "once", "twice", "three",
  "times", "week", "weekly", "month", "monthly", "needed", "sometimes", "occasionally",
  "prescribed", "doctor", "nurse", "clinic", "hospital", "pharmacy", "refill",
  "medication", "medications", "medicine", "medicines", "meds", "med", "drug", "drugs",
  "pill", "pills", "tablet", "tablets", "capsule", "capsules", "dose", "dosage",
  "strength", "generic", "brand", "name", "blood", "pressure", "sugar", "heart",
  "sleep", "anxiety", "depression", "mood", "pain", "nerve", "seizure", "seizures",
  "diabetes", "cholesterol", "thyroid", "stomach", "reflux", "allergy", "allergies",
  "asthma", "smoking", "panic", "helps", "help", "quit", "stop", "patch", "skin",
  "transdermal", "vitamin", "vitamins", "supplement",
  "supplements", "other", "about", "started", "since", "years", "year", "months",
  "days", "with", "without", "food", "water", "from", "have", "been", "that", "this",
  "they", "them", "also", "just", "only", "very", "some", "many", "more", "less",
  "half", "full", "high", "low", "little", "white", "blue", "pink", "yellow", "round",
  "oval", "small", "large", "for", "and", "the", "my", "on", "of", "in", "to", "at", "as"
)

# Fallback release-suffix & salt regex (shared by parser & residual word splitter)
SUFFIX_SALT_RX <- paste0(
  "\\b(er|xr|xl|sr|cr|dr|la|ir|odt|cd|ec|sa|",
  "hcl|hydrochloride|sodium|potassium|calcium|",
  "tartrate|succinate|maleate|fumarate|mesylate|besylate|sulfate|phosphate|",
  "acetate|bromide|chloride|citrate|nitrate|oxalate|gluconate|pamoate|",
  "extended\\s+release|delayed\\s+release|sustained\\s+release|immediate\\s+release)\\b"
)

#' Split raw participant free text into cleaned segments with clause-aware negation
parse_free_text_meds <- function(df, id_col = "participant_id", text_col = "raw_med_text") {
  # Medication-action negation patterns (avoids false hits on "bupropion to quit smoking"
  # or "prozac helps stop panic")
  clause_negation_rx <- paste0(
    "\\b(",
    "stopped(\\s+(taking|using))?|",
    "stopping(\\s+(taking|using))?|",
    "discontinued(\\s+(taking|using))?|",
    "discontinuing|",
    "no\\s+longer\\s+(take|taking|on|use|using)|",
    "used\\s+to\\s+(take|be\\s+on|use)|",
    "formerly\\s+(took|taking|on)|",
    "previously\\s+(took|taking|on)|",
    "quit\\s+(taking|using)|",
    "off\\s+of|",
    "allergic\\s+to|",
    "allergy\\s+to|",
    "never\\s+took|",
    "don'?t\\s+take|",
    "do\\s+not\\s+take|",
    "not\\s+taking",
    ")\\b"
  )

  # Standalone whole-segment "no medications" answers (checked BEFORE "/" splitting)
  no_med_whole_rx <- paste0(
    "^\\s*(none|nothing|n/a|na|nil|zero|no\\s+med(s|ications?)?|",
    "no\\s+current\\s+med(s|ications?)?|none\\s+currently)\\s*$"
  )

  # Short status-only parentheticals like "(stopped)" or "(discontinued)"
  paren_status_neg_rx <- paste0(
    "^\\s*(stopped|discontinued|past|former|formerly|no\\s+longer\\s+taking|",
    "not\\s+taking|off|allergic|allergy)\\s*$"
  )

  # Non-systemic routes (NOTE: "skin patch" intentionally omitted because clonidine,
  # selegiline, and asenapine transdermal patches ARE systemic medications!)
  non_systemic_rx <- paste0(
    "\\b(eye\\s*drops?|ophthalmic|ear\\s*drops?|otic|topical|cream|ointment|",
    "lotion|shampoo|foam|gel|nasal\\s*spray|inhaler|nebulizer|rogaine)\\b"
  )

  # Core boilerplate: explicit numeric doses/ratios + frequency/oral form words
  # Keeps release suffixes (XL/XR/ER), single letters (Humulin N/R), and salt words
  core_boilerplate_rx <- paste0(
    "\\b\\d+(\\.\\d+)?\\s*/\\s*\\d+(\\.\\d+)?\\s*(?:mg|mcg|ug|units?)?\\b|",
    "\\b\\d+(\\.\\d+)?\\s*(?:(?:mg|mcg|ug|g|gm|ml|iu|meq|units?|tabs?|tablets?|caps?|capsules?|pills?|puffs?|drops?)\\b|%)|",
    "\\b(oral|tablet|tablets|tab|tabs|capsule|capsules|cap|caps|",
    "daily|once|twice|bid|tid|qid|qhs|qd|prn|qday|am|pm|weekly|monthly|",
    "as\\s+needed|every\\s+day|per\\s+day)\\b"
  )

  # Fallback suffix/salt stripping uses shared SUFFIX_SALT_RX constant

  ids   <- df[[id_col]]
  texts <- as.character(df[[text_col]])

  out_rows <- vector("list", length(ids))

  for (i in seq_along(ids)) {
    raw_i <- texts[i]
    if (is.na(raw_i) || !nzchar(trimws(raw_i))) next

    # Step A: Split on strong clause delimiters FIRST (keeps "stopped seroquel and risperdal"
    # together so negation propagates to both drugs!)
    clauses <- unlist(strsplit(raw_i, "[,;\\n\\r|]+", perl = TRUE))
    clauses <- trimws(clauses)
    clauses <- clauses[nzchar(clauses)]

    seg_records <- list()
    rec_k <- 0L

    for (cl in clauses) {
      cl_low <- tolower(cl)

      # Check whole-clause "none" / "N/A" BEFORE any "/" splitting
      if (grepl(no_med_whole_rx, cl_low, perl = TRUE)) {
        rec_k <- rec_k + 1L
        seg_records[[rec_k]] <- tibble(
          participant_id  = ids[i],
          raw_text        = raw_i,
          raw_segment     = cl,
          seg_core        = "",
          seg_stripped    = "",
          is_negated      = TRUE,
          is_non_systemic = FALSE
        )
        next
      }

      # Extract parenthetical contents separately from main clause so "(formerly took losartan)"
      # does NOT negate main-clause "lisinopril", while "(stopped)" DOES negate it!
      paren_matches <- regmatches(cl_low, gregexpr("\\(([^()]*)\\)", cl_low, perl = TRUE))[[1]]
      paren_inner <- gsub("^\\(|\\)$", "", paren_matches)
      paren_neg <- any(grepl(paren_status_neg_rx, paren_inner, perl = TRUE))

      main_clause <- trimws(gsub("\\([^()]*\\)", " ", cl_low, perl = TRUE))
      clause_neg  <- paren_neg || grepl(clause_negation_rx, main_clause, perl = TRUE)

      # If the entire clause is already negated (e.g. "stopped taking seroquel and risperdal"),
      # keep the whole clause intact as one suppressed record for clean QC auditing.
      if (clause_neg) {
        rec_k <- rec_k + 1L
        seg_records[[rec_k]] <- tibble(
          participant_id  = ids[i],
          raw_text        = raw_i,
          raw_segment     = cl,
          seg_core        = normalize_med_string(main_clause),
          seg_stripped    = normalize_med_string(gsub(SUFFIX_SALT_RX, " ", main_clause, perl = TRUE)),
          is_negated      = TRUE,
          is_non_systemic = grepl(non_systemic_rx, main_clause, perl = TRUE)
        )
        next
      }

      # Step B: Split active clause into drug segments on " and ", " & ", " + ", and letter-to-letter "/"
      # (Lookahead handles 3+ slash-separated lists like "a/b/c"; preserves numeric ratios like "6/25".)
      sub_work <- gsub("\\s+and\\s+|\\s*&\\s*|\\s*\\+\\s*", ";", main_clause, perl = TRUE)
      sub_work <- gsub("([a-z])\\s*/\\s*(?=[a-z])", "\\1;", sub_work, perl = TRUE)
      segs <- trimws(unlist(strsplit(sub_work, ";", fixed = TRUE)))
      segs <- segs[nzchar(segs)]

      for (sg in segs) {
        seg_neg <- grepl(no_med_whole_rx, sg, perl = TRUE)
        seg_ns  <- grepl(non_systemic_rx, sg, perl = TRUE)

        s_core <- gsub(core_boilerplate_rx, " ", sg, perl = TRUE)
        # Drop isolated standalone numbers (e.g., stray "500" or "25") but keep alphanumeric brand tokens
        s_core <- gsub("\\b\\d+(\\.\\d+)?\\b", " ", s_core, perl = TRUE)
        s_core <- normalize_med_string(s_core)

        s_strip <- gsub(SUFFIX_SALT_RX, " ", s_core, perl = TRUE)
        s_strip <- normalize_med_string(s_strip)

        rec_k <- rec_k + 1L
        display_seg <- if (length(segs) == 1L) cl else sg
        seg_records[[rec_k]] <- tibble(
          participant_id  = ids[i],
          raw_text        = raw_i,
          raw_segment     = display_seg,
          seg_core        = s_core,
          seg_stripped    = s_strip,
          is_negated      = seg_neg,
          is_non_systemic = seg_ns
        )
      }
    }

    if (length(seg_records) > 0L) {
      out_rows[[i]] <- bind_rows(seg_records)
    }
  }

  non_null <- Filter(Negate(is.null), out_rows)
  if (length(non_null) == 0L) {
    return(tibble(
      participant_id  = ids[0L],
      raw_text        = character(0L),
      raw_segment     = character(0L),
      seg_core        = character(0L),
      seg_stripped    = character(0L),
      is_negated      = logical(0L),
      is_non_systemic = logical(0L)
    ))
  }

  bind_rows(non_null)
}


#' Validate manual crosswalk CSV at load time (fail loud instead of silent 0s)
load_and_validate_crosswalk <- function(path, ref) {
  if (is.null(path) || !file.exists(path)) return(NULL)

  raw_mc <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    colClasses = "character",
    na.strings = c("", "NA")
  ) %>%
    tibble::as_tibble()

  req_cols <- c("raw_token_clean", "target_ingredient_name", "target_class_override", "action")
  missing_cols <- setdiff(req_cols, names(raw_mc))
  if (length(missing_cols) > 0L) {
    stop("manual_crosswalk is missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  mc <- raw_mc %>%
    mutate(
      raw_token_clean        = normalize_med_string(.data$raw_token_clean),
      target_ingredient_name = ifelse(
        is.na(.data$target_ingredient_name), NA_character_,
        normalize_med_string(.data$target_ingredient_name)
      ),
      target_class_override = ifelse(
        is.na(.data$target_class_override), NA_character_,
        tolower(trimws(.data$target_class_override))
      ),
      action = tolower(trimws(.data$action))
    ) %>%
    filter(!is.na(.data$raw_token_clean), nzchar(.data$raw_token_clean))

  # 1. Validate actions
  allowed_actions <- c("map_ingredient", "map_class_only", "ignore")
  bad_actions <- setdiff(unique(mc$action), allowed_actions)
  if (length(bad_actions) > 0L) {
    stop("Invalid action(s) in manual_crosswalk: ", paste(bad_actions, collapse = ", "),
         ". Allowed: ", paste(allowed_actions, collapse = ", "))
  }

  # 2. Validate map_ingredient targets exist in RxNorm match_dict
  dict_terms <- unique(ref$match_dict$term_clean)
  ing_rows <- mc %>% filter(.data$action == "map_ingredient")
  bad_ing <- ing_rows %>%
    filter(is.na(.data$target_ingredient_name) | !(.data$target_ingredient_name %in% dict_terms))
  if (nrow(bad_ing) > 0L) {
    stop(
      "manual_crosswalk has map_ingredient target(s) not found in RxNorm dictionary: ",
      paste(sprintf("'%s' -> '%s'", bad_ing$raw_token_clean, bad_ing$target_ingredient_name), collapse = "; ")
    )
  }

  # 3. Validate map_class_only target class names
  cls_rows <- mc %>% filter(.data$action == "map_class_only")
  if (nrow(cls_rows) > 0L) {
    for (k in seq_len(nrow(cls_rows))) {
      val <- cls_rows$target_class_override[k]
      toks <- if (is.na(val)) character(0L) else trimws(unlist(strsplit(val, "[,;|]+")))
      toks <- toks[nzchar(toks)]
      if (length(toks) == 0L || any(!(toks %in% TARGET_CLASSES))) {
        stop(sprintf(
          "manual_crosswalk row '%s' has invalid target_class_override '%s'. Allowed: %s",
          cls_rows$raw_token_clean[k], as.character(val), paste(TARGET_CLASSES, collapse = ", ")
        ))
      }
    }
  }

  mc %>% distinct(.data$raw_token_clean, .keep_all = TRUE)
}

#' Guarded fuzzy matcher over unique candidate strings (length-bucketed + margin check)
run_guarded_fuzzy <- function(unique_cands, ref, config = CONFIG) {
  unique_cands <- unique(unique_cands[!is.na(unique_cands) & nzchar(unique_cands)])
  if (length(unique_cands) == 0L) {
    return(tibble(
      cand = character(0L), status = character(0L), matched_str = character(0L),
      sim_jw = numeric(0L), edit_dist_dl = integer(0L), runner_up_str = character(0L)
    ))
  }

  vocab_vec <- ref$fuzzy_vocab$term_clean
  vocab_key <- ref$fuzzy_vocab$ing_rxcui_key
  vocab_nch <- nchar(vocab_vec)

  cand_lens <- nchar(unique_cands)
  buckets   <- split(unique_cands, cand_lens)
  res_list  <- vector("list", length(buckets))

  for (b_idx in seq_along(buckets)) {
    q_vec  <- buckets[[b_idx]]
    q_len  <- as.integer(names(buckets)[b_idx])
    max_dl <- if (q_len <= 6L) config$fuzzy_max_dl_short else config$fuzzy_max_dl_long

    # Pre-filter up to max_dl + 1 so close distinct-ingredient runner-ups at
    # distance (max_dl + 1) are still evaluated by the ambiguity margin check
    runner_dl <- max_dl + 1L
    idx <- which(abs(vocab_nch - q_len) <= runner_dl)
    if (length(idx) == 0L) {
      res_list[[b_idx]] <- tibble(
        cand = q_vec, status = "unmatched", matched_str = NA_character_,
        sim_jw = NA_real_, edit_dist_dl = NA_integer_, runner_up_str = NA_character_
      )
      next
    }

    sub_vocab <- vocab_vec[idx]
    sub_key   <- vocab_key[idx]

    # Length-bucketed matrix DL computation (parallelized via OpenMP in stringdist)
    dl_mat <- stringdist::stringdistmatrix(
      q_vec, sub_vocab, method = "dl", nthread = config$nthread
    )

    bucket_rows <- vector("list", length(q_vec))
    for (i in seq_along(q_vec)) {
      q <- q_vec[i]
      dl_row <- dl_mat[i, ]
      best_pool <- which(dl_row <= max_dl)

      if (length(best_pool) == 0L) {
        bucket_rows[[i]] <- tibble(
          cand = q, status = "unmatched", matched_str = NA_character_,
          sim_jw = NA_real_, edit_dist_dl = NA_integer_, runner_up_str = NA_character_
        )
        next
      }

      keep_j  <- which(dl_row <= runner_dl)
      c_vocab <- sub_vocab[keep_j]
      c_key   <- sub_key[keep_j]
      c_dl    <- as.integer(dl_row[keep_j])
      c_jw    <- 1 - stringdist::stringdist(q, c_vocab, method = "jw", p = 0.1, nthread = 1L)

      # Best match must satisfy c_dl <= max_dl
      elig    <- which(c_dl <= max_dl)
      ord_el  <- elig[order(-c_jw[elig], c_dl[elig])]
      best_i   <- ord_el[1]
      best_jw  <- c_jw[best_i]
      best_dl  <- c_dl[best_i]
      best_str <- c_vocab[best_i]
      best_key <- c_key[best_i]

      # Best runner-up pointing to a DIFFERENT RxNorm ingredient set (within max_dl + 1)
      ord_all  <- order(-c_jw, c_dl)
      diff_idx <- ord_all[c_key[ord_all] != best_key]
      if (length(diff_idx) > 0L) {
        second_jw  <- c_jw[diff_idx[1]]
        second_str <- c_vocab[diff_idx[1]]
      } else {
        second_jw  <- 0.0
        second_str <- NA_character_
      }

      if (best_jw >= config$fuzzy_jw_threshold) {
        status <- if ((best_jw - second_jw) >= config$fuzzy_min_margin_jw) {
          "tier2_fuzzy_accepted"
        } else {
          "review_ambiguous_fuzzy"
        }
      } else {
        status <- "unmatched"
      }

      bucket_rows[[i]] <- tibble(
        cand          = q,
        status        = status,
        matched_str   = best_str,
        sim_jw        = round(best_jw, 4),
        edit_dist_dl  = best_dl,
        runner_up_str = second_str
      )
    }

    res_list[[b_idx]] <- bind_rows(bucket_rows)
  }

  bind_rows(res_list)
}

#' Tiered matcher for unique `(seg_core, seg_stripped)` pairs
#'
#' Matching hierarchy per unique segment:
#'   1. Tier 0 whole-segment match on `seg_core`, then `seg_stripped`
#'   2. Tier 1a exact RxNorm match on `seg_core`, then `seg_stripped`
#'   3. For unmatched segments (multi-word or hyphenated combos like "lisinopril-hctz"
#'      or "take water pill" or "prozac seroqul"):
#'      - Match multi-word Tier 0 phrases inside segment (e.g. "water pill")
#'      - Split remaining text into candidate words (splitting spaces & internal hyphens)
#'      - For each non-stopword candidate: Tier 0 word -> Tier 1b exact word -> Tier 2 fuzzy
#'      - Surface EVERY unmatched/ambiguous residual word to `unmatched_queue`!
match_unique_segments <- function(seg_pairs,
                                  ref,
                                  manual_crosswalk = NULL,
                                  config = CONFIG) {
  seg_tbl <- seg_pairs %>%
    distinct(.data$seg_core, .data$seg_stripped) %>%
    filter(nzchar(.data$seg_core))

  dict_terms <- unique(ref$match_dict$term_clean)

  has_mc <- !is.null(manual_crosswalk) && nrow(manual_crosswalk) > 0L
  mc_lookup <- if (has_mc) {
    manual_crosswalk %>%
      select("raw_token_clean", "target_ingredient_name", "target_class_override", "action")
  } else {
    tibble(
      raw_token_clean = character(0L), target_ingredient_name = character(0L),
      target_class_override = character(0L), action = character(0L)
    )
  }
  # Sort multi-word crosswalk phrases longest-first so more specific phrases match first
  mc_multi_phrases <- mc_lookup %>%
    filter(grepl("\\s", .data$raw_token_clean)) %>%
    arrange(desc(nchar(.data$raw_token_clean)))

  hit_rows <- list()
  hit_k <- 0L
  unmatched_word_rows <- list()
  unm_k <- 0L

  # Collect candidate words/phrases that need Tier 2 fuzzy evaluation in a single batch
  fuzzy_jobs <- list()
  fj_k <- 0L

  add_hit <- function(seg_core, seg_stripped, match_tier, matched_str,
                      action = "rxnorm", target_class_override = NA_character_,
                      sim_jw = 1.0, edit_dist_dl = 0L) {
    hit_k <<- hit_k + 1L
    hit_rows[[hit_k]] <<- tibble(
      seg_core              = seg_core,
      seg_stripped          = seg_stripped,
      match_tier            = match_tier,
      matched_str           = matched_str,
      action                = action,
      target_class_override = target_class_override,
      sim_jw                = sim_jw,
      edit_dist_dl          = as.integer(edit_dist_dl)
    )
  }

  for (i in seq_len(nrow(seg_tbl))) {
    sc <- seg_tbl$seg_core[i]
    ss <- seg_tbl$seg_stripped[i]

    # --- Tier 0 whole-segment (core, then stripped) ---
    if (has_mc) {
      m0 <- which(mc_lookup$raw_token_clean == sc)
      if (length(m0) == 0L && nzchar(ss) && ss != sc) {
        m0 <- which(mc_lookup$raw_token_clean == ss)
      }
      if (length(m0) > 0L) {
        row0 <- mc_lookup[m0[1], ]
        add_hit(
          sc, ss,
          match_tier            = "tier0_manual",
          matched_str           = if (row0$action == "map_ingredient") row0$target_ingredient_name else NA_character_,
          action                = row0$action,
          target_class_override = row0$target_class_override
        )
        next
      }
    }

    # --- Tier 1a exact RxNorm (core first to preserve Humulin N / Toprol-XL / valproate sodium,
    #     space-variant for e.g. "humulin-n" -> "humulin n", then stripped fallback) ---
    if (sc %in% dict_terms) {
      add_hit(sc, ss, match_tier = "tier1_exact_core", matched_str = sc)
      next
    }
    sc_sp <- if (grepl("-", sc, fixed = TRUE)) normalize_med_string(gsub("-", " ", sc, fixed = TRUE)) else ""
    if (nzchar(sc_sp) && sc_sp != sc && (sc_sp %in% dict_terms)) {
      add_hit(sc, ss, match_tier = "tier1_exact_core_space", matched_str = sc_sp)
      next
    }
    if (nzchar(ss) && ss != sc && (ss %in% dict_terms)) {
      add_hit(sc, ss, match_tier = "tier1_exact_stripped", matched_str = ss)
      next
    }

    # --- Embedded Tier 0 multi-word phrase match (check core first so phrases with
    #     release suffixes/salts still match, then fall back to stripped residual) ---
    seg_had_hit <- FALSE
    work_text <- sc
    if (nrow(mc_multi_phrases) > 0L && grepl("\\s", work_text)) {
      for (p_i in seq_len(nrow(mc_multi_phrases))) {
        phr <- mc_multi_phrases$raw_token_clean[p_i]
        phr_rx <- paste0("(^|\\s)", gsub("([.^$*+?()\\[\\]{}|\\\\-])", "\\\\\\1", phr, perl = TRUE), "($|\\s)")
        if (grepl(phr_rx, work_text, perl = TRUE)) {
          row0 <- mc_multi_phrases[p_i, ]
          add_hit(
            sc, ss,
            match_tier            = "tier0_embedded_phrase",
            matched_str           = if (row0$action == "map_ingredient") row0$target_ingredient_name else NA_character_,
            action                = row0$action,
            target_class_override = row0$target_class_override
          )
          seg_had_hit <- TRUE
          work_text <- trimws(gsub(phr_rx, " ", work_text, perl = TRUE))
        }
      }
    }

    # Strip release suffixes/salts from remaining residual text before word splitting
    work_text <- normalize_med_string(gsub(SUFFIX_SALT_RX, " ", work_text, perl = TRUE))
    if (!nzchar(work_text)) {
      if (!seg_had_hit) {
        unm_k <- unm_k + 1L
        unmatched_word_rows[[unm_k]] <- tibble(
          seg_core = sc, seg_stripped = ss, unresolved_token = sc,
          match_tier = "unmatched_stopwords_only", suggested_match = NA_character_,
          sim_jw = NA_real_, edit_dist_dl = NA_integer_, runner_up_str = NA_character_
        )
      }
      next
    }

    # --- Split remaining text on spaces AND internal hyphens (handles "lisinopril-hctz"
    #     and space-separated lists like "prozac seroqul") ---
    words <- unique(unlist(strsplit(work_text, "[\\s-]+", perl = TRUE)))
    words <- words[nzchar(words) & !grepl("^[0-9]+$", words) & !(words %in% MED_STOPWORDS)]

    if (length(words) == 0L) {
      # If ONLY stopwords remained AND nothing in this segment matched (e.g., "heart pill"
      # or "blood pressure"), surface the cleaned segment to review_queue instead of dropping it!
      if (!seg_had_hit) {
        unm_k <- unm_k + 1L
        unmatched_word_rows[[unm_k]] <- tibble(
          seg_core = sc, seg_stripped = ss, unresolved_token = sc,
          match_tier = "unmatched_stopwords_only", suggested_match = NA_character_,
          sim_jw = NA_real_, edit_dist_dl = NA_integer_, runner_up_str = NA_character_
        )
      }
      next
    }

    # Also test stopword-cleaned multi-word phrase (<=30 chars) as a fuzzy candidate for 2-word
    # drugs (e.g., "take valproic acd" -> "valproic acd" -> "valproic acid")
    cleaned_phrase <- paste(words, collapse = " ")
    phrase_cand <- if (length(words) >= 2L && length(words) <= 3L && nchar(cleaned_phrase) <= 30L) {
      cleaned_phrase
    } else {
      NULL
    }

    unresolved_words <- character(0L)

    for (w in words) {
      # Tier 0 word match (catches "hctz" inside "lisinopril-hctz" or "lisinopril hctz"!)
      if (has_mc) {
        mw <- which(mc_lookup$raw_token_clean == w)
        if (length(mw) > 0L) {
          row0 <- mc_lookup[mw[1], ]
          add_hit(
            sc, ss,
            match_tier            = "tier0_embedded_word",
            matched_str           = if (row0$action == "map_ingredient") row0$target_ingredient_name else NA_character_,
            action                = row0$action,
            target_class_override = row0$target_class_override
          )
          next
        }
      }

      # Tier 1b exact word match (require >= 4 chars to reduce English-word BN collisions;
      # valid 2-3 char abbreviations like "asa" or "hctz" are handled by Tier 0 crosswalk)
      if (nchar(w) >= 4L && (w %in% dict_terms)) {
        add_hit(sc, ss, match_tier = "tier1_embedded_exact", matched_str = w)
        next
      }

      unresolved_words <- c(unresolved_words, w)
    }

    if (length(unresolved_words) > 0L) {
      # Queue words >= fuzzy_min_nchar for batched Tier 2 fuzzy matching;
      # short unresolved non-stopword tokens (3-4 chars, e.g. unknown abbrev) go straight to review!
      for (uw in unresolved_words) {
        if (nchar(uw) >= config$fuzzy_min_nchar) {
          fj_k <- fj_k + 1L
          fuzzy_jobs[[fj_k]] <- tibble(
            seg_core = sc, seg_stripped = ss, cand = uw, is_full_phrase = FALSE
          )
        } else if (nchar(uw) >= 2L) {
          unm_k <- unm_k + 1L
          unmatched_word_rows[[unm_k]] <- tibble(
            seg_core = sc, seg_stripped = ss, unresolved_token = uw,
            match_tier = "unmatched_short_token", suggested_match = NA_character_,
            sim_jw = NA_real_, edit_dist_dl = NA_integer_, runner_up_str = NA_character_
          )
        }
      }
      if (!is.null(phrase_cand) && length(unresolved_words) == length(words)) {
        fj_k <- fj_k + 1L
        fuzzy_jobs[[fj_k]] <- tibble(
          seg_core = sc, seg_stripped = ss, cand = phrase_cand, is_full_phrase = TRUE
        )
      }
    }
  }

  # --- Batched Tier 2 Guarded Fuzzy Evaluation ---
  if (length(fuzzy_jobs) > 0L) {
    fj_tbl <- bind_rows(fuzzy_jobs) %>% distinct()
    fuzzy_eval <- run_guarded_fuzzy(fj_tbl$cand, ref = ref, config = config)
    fj_joined  <- fj_tbl %>% left_join(fuzzy_eval, by = "cand")

    # Prefer full-phrase fuzzy hit if it passed; otherwise evaluate each word independently
    full_hits <- fj_joined %>%
      filter(.data$is_full_phrase, .data$status == "tier2_fuzzy_accepted")

    word_eval <- fj_joined %>%
      filter(!.data$is_full_phrase) %>%
      anti_join(full_hits, by = c("seg_core", "seg_stripped"))

    word_hits <- word_eval %>%
      filter(.data$status == "tier2_fuzzy_accepted")

    tier2_hits <- bind_rows(full_hits, word_hits) %>%
      transmute(
        seg_core              = .data$seg_core,
        seg_stripped          = .data$seg_stripped,
        match_tier            = "tier2_fuzzy_accepted",
        matched_str           = .data$matched_str,
        action                = "rxnorm",
        target_class_override = NA_character_,
        sim_jw                = .data$sim_jw,
        edit_dist_dl          = .data$edit_dist_dl
      )

    # Every unresolved word that did NOT pass Tier 2 goes to review_queue
    # (even if another drug in the SAME multi-word segment matched!)
    word_misses <- word_eval %>%
      filter(.data$status != "tier2_fuzzy_accepted") %>%
      transmute(
        seg_core         = .data$seg_core,
        seg_stripped     = .data$seg_stripped,
        unresolved_token = .data$cand,
        match_tier       = .data$status,
        suggested_match  = .data$matched_str,
        sim_jw           = .data$sim_jw,
        edit_dist_dl     = .data$edit_dist_dl,
        runner_up_str    = .data$runner_up_str
      )
    short_misses <- if (length(unmatched_word_rows) > 0L) {
      bind_rows(unmatched_word_rows) %>%
        anti_join(full_hits, by = c("seg_core", "seg_stripped"))
    } else {
      NULL
    }
  } else {
    tier2_hits <- tibble(
      seg_core = character(0L), seg_stripped = character(0L),
      match_tier = character(0L), matched_str = character(0L),
      action = character(0L), target_class_override = character(0L),
      sim_jw = numeric(0L), edit_dist_dl = integer(0L)
    )
    word_misses <- tibble(
      seg_core = character(0L), seg_stripped = character(0L),
      unresolved_token = character(0L), match_tier = character(0L),
      suggested_match = character(0L), sim_jw = numeric(0L),
      edit_dist_dl = integer(0L), runner_up_str = character(0L)
    )
    short_misses <- if (length(unmatched_word_rows) > 0L) bind_rows(unmatched_word_rows) else NULL
  }

  all_seg_hits <- bind_rows(
    if (length(hit_rows) > 0L) bind_rows(hit_rows) else NULL,
    tier2_hits
  ) %>%
    distinct()

  all_unmatched <- bind_rows(short_misses, word_misses) %>%
    distinct()

  list(
    hits            = all_seg_hits,
    unmatched_words = all_unmatched
  )
}


# ==============================================================================
# SECTION 4: END-TO-END PARTICIPANT-LEVEL CODER (1 = YES, 0 = NO)
# ==============================================================================

#' Build a concise human-readable explanation for why an item needs manual review
format_review_reason <- function(unresolved_token,
                                 match_tier,
                                 suggested_match,
                                 sim_jw,
                                 runner_up_str) {
  n_rows <- length(unresolved_token)
  if (n_rows == 0L) return(character(0L))

  out <- character(n_rows)
  for (i in seq_len(n_rows)) {
    tok  <- unresolved_token[i]
    tier <- match_tier[i]
    sugg <- suggested_match[i]
    jw   <- sim_jw[i]
    run2 <- runner_up_str[i]

    out[i] <- if (identical(tier, "review_ambiguous_fuzzy")) {
      sprintf(
        "Ambiguous look-alike '%s' ('%s' [JW=%.3f] vs '%s')",
        tok, sugg, jw, ifelse(is.na(run2), "other", run2)
      )
    } else if (identical(tier, "unmatched_stopwords_only")) {
      sprintf("Vague wording '%s' (no specific drug name found)", tok)
    } else if (identical(tier, "unmatched_short_token")) {
      sprintf("Short unrecognized token '%s' (<5 chars; skipped by fuzzy guardrail)", tok)
    } else if (!is.na(sugg) && nzchar(sugg)) {
      sprintf(
        "Unrecognized term '%s' (closest '%s' below threshold [JW=%.3f])",
        tok, sugg, jw
      )
    } else {
      sprintf("Unrecognized term '%s' (no RxNorm or crosswalk match)", tok)
    }
  }
  out
}

#' Code participant free-text medication data into 1/0 class indicators
#'
#' @param participant_df Data frame (wide or long) with participant ID and free-text med column.
#' @param id_col         Name of participant ID column (must not contain NA).
#' @param text_col       Name of free-text medication column.
#' @param ref            Reference list returned by load_med_reference().
#' @param config         Configuration list.
#'
#' @return A list with 5 flat tibbles:
#'   - participant_classes : 1 row/participant with 4 binary (1/0) class columns
#'   - participant_review  : 1 row/participant with needs_manual_review (1/0), tokens & brief reason
#'   - audit_matches       : Segment- and ingredient-level match provenance
#'   - review_queue        : Frequency-sorted unique unresolved/ambiguous tokens across cohort
#'   - suppressed_segments : Frequency-sorted negated & non-systemic segments for QC
code_medications <- function(participant_df,
                             id_col = "participant_id",
                             text_col = "raw_med_text",
                             ref,
                             config = CONFIG) {
  if (!(id_col %in% names(participant_df))) {
    stop("Column '", id_col, "' not found in participant_df.")
  }
  if (!(text_col %in% names(participant_df))) {
    stop("Column '", text_col, "' not found in participant_df.")
  }
  if (anyNA(participant_df[[id_col]])) {
    stop("Column '", id_col, "' contains NA values; every row must have a valid participant ID.")
  }

  manual_crosswalk <- load_and_validate_crosswalk(config$manual_crosswalk_path, ref = ref)

  # 1. Parse raw free text into segments with clause-aware negation & route flags
  parsed <- parse_free_text_meds(participant_df, id_col = id_col, text_col = text_col)

  # 2. Match all non-negated unique segments
  matchable_segs <- parsed %>%
    filter(!.data$is_negated, nzchar(.data$seg_core)) %>%
    distinct(.data$seg_core, .data$seg_stripped)

  matched_res <- match_unique_segments(
    seg_pairs        = matchable_segs,
    ref              = ref,
    manual_crosswalk = manual_crosswalk,
    config           = config
  )

  # 3. Resolve hits to base ingredients & target class flags
  dict_lookup <- ref$match_dict %>%
    select(
      "term_clean", "term_tty", "ing_rxcui", "ing_name", "atc_codes",
      "antipsychotic", "antidepressant", "antidiabetic", "antihypertensive",
      "brand_override_note"
    ) %>%
    distinct()

  rxnorm_hits <- matched_res$hits %>%
    filter(.data$action %in% c("rxnorm", "map_ingredient")) %>%
    select("seg_core", "seg_stripped", "match_tier", "matched_str", "sim_jw", "edit_dist_dl") %>%
    left_join(dict_lookup, by = c("matched_str" = "term_clean"), relationship = "many-to-many")

  class_only_hits <- matched_res$hits %>%
    filter(.data$action == "map_class_only") %>%
    transmute(
      seg_core            = .data$seg_core,
      seg_stripped        = .data$seg_stripped,
      match_tier          = paste0(.data$match_tier, "_class_only"),
      matched_str         = .data$target_class_override,
      sim_jw              = 1.0,
      edit_dist_dl        = 0L,
      term_tty            = NA_character_,
      ing_rxcui           = NA_character_,
      ing_name            = paste0("[UNSPECIFIED:", .data$target_class_override, "]"),
      atc_codes           = NA_character_,
      antipsychotic       = as.integer(grepl("\\bantipsychotic\\b",    .data$target_class_override)),
      antidepressant      = as.integer(grepl("\\bantidepressant\\b",   .data$target_class_override)),
      antidiabetic        = as.integer(grepl("\\bantidiabetic\\b",     .data$target_class_override)),
      antihypertensive    = as.integer(grepl("\\bantihypertensive\\b", .data$target_class_override)),
      brand_override_note = NA_character_
    )

  ignored_hits <- matched_res$hits %>%
    filter(.data$action == "ignore") %>%
    transmute(
      seg_core            = .data$seg_core,
      seg_stripped        = .data$seg_stripped,
      match_tier          = paste0(.data$match_tier, "_ignore"),
      matched_str         = NA_character_,
      sim_jw              = 1.0,
      edit_dist_dl        = 0L,
      term_tty            = NA_character_,
      ing_rxcui           = NA_character_,
      ing_name            = "[IGNORED]",
      atc_codes           = NA_character_,
      antipsychotic       = 0L,
      antidepressant      = 0L,
      antidiabetic        = 0L,
      antihypertensive    = 0L,
      brand_override_note = NA_character_
    )

  all_hits <- bind_rows(rxnorm_hits, class_only_hits, ignored_hits)

  # 4. Join back to participant segments & apply negation/non-systemic guardrails
  audit_matches <- parsed %>%
    left_join(all_hits, by = c("seg_core", "seg_stripped"), relationship = "many-to-many") %>%
    mutate(
      valid_current = !.data$is_negated & !.data$is_non_systemic & !is.na(.data$match_tier),
      antipsychotic    = ifelse(.data$valid_current & !is.na(.data$antipsychotic),    .data$antipsychotic,    0L),
      antidepressant   = ifelse(.data$valid_current & !is.na(.data$antidepressant),   .data$antidepressant,   0L),
      antidiabetic     = ifelse(.data$valid_current & !is.na(.data$antidiabetic),     .data$antidiabetic,     0L),
      antihypertensive = ifelse(.data$valid_current & !is.na(.data$antihypertensive), .data$antihypertensive, 0L)
    )

  # 5. Aggregate to 1 row per participant (handles both wide and long input safely)
  all_participants <- participant_df %>%
    transmute(
      participant_id = .data[[id_col]],
      raw_text_val   = as.character(.data[[text_col]])
    ) %>%
    group_by(.data$participant_id) %>%
    summarise(
      is_missing_raw    = all(is.na(.data$raw_text_val)),
      raw_text_combined = ifelse(
        all(is.na(.data$raw_text_val)),
        NA_character_,
        paste(stats::na.omit(.data$raw_text_val), collapse = " | ")
      ),
      .groups = "drop"
    )

  coded_summary <- audit_matches %>%
    group_by(.data$participant_id) %>%
    summarise(
      antipsychotic    = as.integer(any(.data$antipsychotic == 1L)),
      antidepressant   = as.integer(any(.data$antidepressant == 1L)),
      antidiabetic     = as.integer(any(.data$antidiabetic == 1L)),
      antihypertensive = as.integer(any(.data$antihypertensive == 1L)),
      .groups = "drop"
    )

  participant_classes <- all_participants %>%
    left_join(coded_summary, by = "participant_id") %>%
    mutate(
      across(
        all_of(TARGET_CLASSES),
        ~ {
          val <- ifelse(is.na(.x), 0L, as.integer(.x))
          if (isTRUE(config$na_if_missing_response)) {
            ifelse(.data$is_missing_raw, NA_integer_, val)
          } else {
            val
          }
        }
      )
    ) %>%
    select("participant_id", all_of(TARGET_CLASSES))

  names(participant_classes)[1] <- id_col

  # 6. Participant-level manual review table & cohort-level frequency-sorted review queue
  #    (captures BOTH fully unmatched segments AND unresolved/ambiguous residual words
  #    inside partially matched multi-word segments!)
  participant_unmatched <- parsed %>%
    filter(!.data$is_negated, !.data$is_non_systemic, nzchar(.data$seg_core)) %>%
    inner_join(
      matched_res$unmatched_words,
      by = c("seg_core", "seg_stripped"),
      relationship = "many-to-many"
    )

  participant_review_summary <- participant_unmatched %>%
    distinct(
      .data$participant_id,
      .data$unresolved_token,
      .data$match_tier,
      .data$suggested_match,
      .data$sim_jw,
      .data$runner_up_str
    ) %>%
    mutate(
      item_reason = format_review_reason(
        unresolved_token = .data$unresolved_token,
        match_tier       = .data$match_tier,
        suggested_match  = .data$suggested_match,
        sim_jw           = .data$sim_jw,
        runner_up_str    = .data$runner_up_str
      )
    ) %>%
    arrange(.data$participant_id, .data$unresolved_token) %>%
    group_by(.data$participant_id) %>%
    summarise(
      n_review_items = as.integer(n()),
      review_tokens  = paste(.data$unresolved_token, collapse = "; "),
      review_reason  = paste(.data$item_reason, collapse = "; "),
      .groups = "drop"
    )

  participant_review <- all_participants %>%
    left_join(participant_review_summary, by = "participant_id") %>%
    transmute(
      participant_id      = .data$participant_id,
      needs_manual_review = as.integer(!is.na(.data$n_review_items) & .data$n_review_items > 0L),
      n_review_items      = ifelse(is.na(.data$n_review_items), 0L, .data$n_review_items),
      review_tokens       = .data$review_tokens,
      review_reason       = .data$review_reason,
      raw_med_text        = .data$raw_text_combined
    )

  names(participant_review)[1] <- id_col

  review_queue <- participant_unmatched %>%
    group_by(
      .data$unresolved_token,
      .data$match_tier,
      .data$suggested_match,
      .data$sim_jw,
      .data$edit_dist_dl,
      .data$runner_up_str
    ) %>%
    summarise(
      n_occurrences   = n(),
      example_segment = first(.data$raw_segment),
      .groups = "drop"
    ) %>%
    arrange(desc(.data$n_occurrences), .data$unresolved_token)

  # 7. Suppressed segments QC table (negated & non-systemic responses for quick audit)
  suppressed_segments <- parsed %>%
    filter(.data$is_negated | .data$is_non_systemic) %>%
    mutate(
      suppression_reason = case_when(
        .data$is_negated & .data$is_non_systemic ~ "negated_and_non_systemic",
        .data$is_negated                         ~ "negated",
        TRUE                                     ~ "non_systemic"
      )
    ) %>%
    group_by(.data$raw_segment, .data$suppression_reason) %>%
    summarise(n_occurrences = n(), .groups = "drop") %>%
    arrange(desc(.data$n_occurrences), .data$raw_segment)

  list(
    participant_classes = participant_classes,
    participant_review  = participant_review,
    audit_matches       = audit_matches,
    review_queue        = review_queue,
    suppressed_segments = suppressed_segments
  )
}


# ==============================================================================
# SECTION 5: EXAMPLE WORKFLOW (UNCOMMENT AFTER DOWNLOADING RXNORM RRF FILES)
# ==============================================================================

if (FALSE) {
  # Step 1 (Run once per monthly RxNorm release): Build compact flat `.rds` bundle
  build_rxnorm_atc_tables(
    rxnorm_rrf_dir = CONFIG$rxnorm_rrf_dir,
    out_rds_path   = CONFIG$ref_rds_path,
    out_csv_dir    = CONFIG$ref_csv_dir,
    overwrite      = TRUE
  )

  # Step 2: Load flat reference tables into memory (<1 sec)
  med_ref <- load_med_reference(
    ref_rds_path = CONFIG$ref_rds_path,
    config       = CONFIG
  )

  # Step 3: Load your local survey dataset (never leaves your machine)
  # survey_df <- utils::read.csv("local_private_survey.csv", stringsAsFactors = FALSE)
  survey_df <- tibble::tribble(
    ~participant_id, ~raw_med_text,
    "P001", "Lisinorprill 10mg daily, Metforman 500 mg BID, Prozac 20mg",
    "P002", "Symbyax 6/25, stopped taking seroquel and risperdal, Vitamin D3",
    "P003", "lithium 300mg, Toprol-XL 50mg, timolol eye drops",
    "P004", "Contrave, bupropion to quit smoking, lisinopril-hctz 20/12.5",
    "P005", "Humulin N 20 units, clonidine skin patch, prozac seroqul",
    "P006", "N/A",
    "P007", NA_character_
  )

  # Step 4: Code medications into 1/0 participant-level class indicators
  res <- code_medications(
    participant_df = survey_df,
    id_col         = "participant_id",
    text_col       = "raw_med_text",
    ref            = med_ref,
    config         = CONFIG
  )

  print(res$participant_classes)
  utils::write.csv(res$participant_classes, "coded_medication_classes.csv",        row.names = FALSE)
  utils::write.csv(res$participant_review,  "medication_participant_review.csv",   row.names = FALSE)
  utils::write.csv(res$audit_matches,       "medication_match_audit.csv",          row.names = FALSE)
  utils::write.csv(res$review_queue,        "medication_manual_review_queue.csv",  row.names = FALSE)
  utils::write.csv(res$suppressed_segments, "medication_suppressed_qc.csv",        row.names = FALSE)
}
