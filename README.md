# Offline Free-Text Medication Coder (RxNorm + WHO ATC in R)

A **100% local, offline, database-free R pipeline** for coding messy self-reported free-text medications into standardized binary (`1 = yes`, `0 = no`) therapeutic class indicators without uploading participant data to any cloud service.

Currently configured for four medication classes:
* **`antipsychotic`** — WHO ATC `N05A` (excluding lithium `N05AN` and prochlorperazine `N05AB04` by default)
* **`antidepressant`** — WHO ATC `N06A`
* **`antidiabetic`** — WHO ATC `A10` (insulins `A10A` + non-insulin agents `A10B`)
* **`antihypertensive`** — WHO ATC `C02`, `C03`, `C07`, `C08`, `C09`

> **Privacy & Licensing Guardrail:** Never commit real participant datasets or licensed NLM RxNorm `.RRF`/`.zip` files to Git. `.gitignore` is pre-configured to block `*.RRF`, `*.rds`, `*.zip`, `data/`, `output/`, and `demo_output/`.

---

## 1. Prerequisites

Install the three required CRAN packages in R:

```r
install.packages(c("dplyr", "tibble", "stringdist"))
```

No external databases (SQLite, DuckDB, PostgreSQL) or Python environments are needed.

---

## 2. Quick Try-It-Now Demo (No RxNorm Download Needed Yet)

Clone or download this repository, open R/RStudio with the **repository root as your working directory**, and run:

```r
source("run_demo.R")
```

This runs the full pipeline on the included synthetic dataset ([`example_data/sample_medications.csv`](example_data/sample_medications.csv), 20 mock participants with typos, brand names, combination drugs, stopped medications, eye drops, skin patches, and vague terms) using a tiny built-in synthetic vocabulary. Results are printed to the console and saved to `demo_output/`.

To also run the automated assertion test suite:

```r
source("test_med_coder.R")
```

---

## 3. Full Setup with the Real NLM RxNorm Full Monthly Release

For real research cohorts, download the complete RxNorm/ATC vocabulary once from the U.S. National Library of Medicine (NLM):

1. **Request a free UMLS Terminology Services (UTS) account/license** *(one-time)*:
   * Sign up at [https://uts.nlm.nih.gov/uts/signup-login](https://uts.nlm.nih.gov/uts/signup-login) using Login.gov, Microsoft/institutional login, Google, or Research Organization credentials, and accept the free UMLS Metathesaurus License.
   * Approval typically takes up to **3 business days**.
2. **Download one `.zip` file — the RxNorm Full Monthly Release:**
   * Sign in at [https://www.nlm.nih.gov/research/umls/rxnorm/docs/rxnormfiles.html](https://www.nlm.nih.gov/research/umls/rxnorm/docs/rxnormfiles.html) and download the latest **RxNorm Full Monthly Release** `.zip` (e.g., `RxNorm_full_MMDDYYYY.zip`).
   * **Important:** Do *not* use the smaller public "Current Prescribable Content" subset—it omits WHO ATC codes (`SAB = 'ATC'`).
3. **Unzip locally:**
   * Unzip the archive on your encrypted workstation or institutional HIPAA enclave. Inside you will find an `rrf/` directory containing `RXNCONSO.RRF` and `RXNREL.RRF` (no MetamorphoSys needed).
4. **Build the flat R reference bundle once:**
   ```r
   source("rxnorm_atc_med_coder.R")

   build_rxnorm_atc_tables(
     rxnorm_rrf_dir = "path/to/RxNorm_full_YYYYMMDD/rrf",
     out_rds_path   = "local_rxnorm_atc_reference.rds",
     overwrite      = TRUE
   )
   ```
   This streams `RXNCONSO.RRF` and `RXNREL.RRF` in low-memory chunks and saves a compact `local_rxnorm_atc_reference.rds` file that reloads in under a second for all future coding runs. Record the RxNorm zip date for your Methods section.

---

## 4. Running on Your Own Data

Your input data frame needs two columns: a non-missing participant ID column and a free-text medication column (supports both wide one-row-per-participant and long multi-row-per-participant formats).

```r
source("rxnorm_atc_med_coder.R")

# 1. Load your local RxNorm/ATC reference bundle
med_ref <- load_med_reference("local_rxnorm_atc_reference.rds", config = CONFIG)

# 2. Load your private local dataset (never leaves your machine)
my_data <- read.csv("data/my_private_meds.csv", stringsAsFactors = FALSE, na.strings = c("", "NA"))

# 3. Code into 1/0 class variables
res <- code_medications(
  participant_df = my_data,
  id_col         = "participant_id", # replace with your ID column name
  text_col       = "raw_med_text",   # replace with your free-text column name
  ref            = med_ref,
  config         = CONFIG
)

# 4. Save outputs locally
write.csv(res$participant_classes, "output/coded_medication_classes.csv",     row.names = FALSE)
write.csv(res$audit_matches,       "output/medication_match_audit.csv",       row.names = FALSE)
write.csv(res$review_queue,        "output/medication_manual_review_queue.csv", row.names = FALSE)
write.csv(res$suppressed_segments, "output/medication_suppressed_qc.csv",     row.names = FALSE)
```

### Outputs Produced
| Table | Purpose |
| :--- | :--- |
| `participant_classes` | **Primary analysis table:** 1 row per participant with strictly integer `1` (yes) / `0` (no) indicators for `antipsychotic`, `antidepressant`, `antidiabetic`, and `antihypertensive`. |
| `audit_matches` | Full segment- and ingredient-level provenance (raw text, match tier, similarity scores, RxNorm ingredient, ATC codes, brand overrides, negation/route flags). |
| `review_queue` | Frequency-sorted unmatched tokens, stopword-only hints (e.g., `"heart pill"`), and ambiguous look-alike fuzzy matches (e.g., `"lamisal"` between *Lamisil* and *Lamictal*). |
| `suppressed_segments` | Frequency-sorted negated (`"stopped taking..."`, `"N/A"`) and non-systemic (`"eye drops"`, `"cream"`) segments for quick QC review. |

---

## 5. Iterative Manual Adjudication & Sensitivity Toggles

* **Iterative QC with `manual_crosswalk_template.csv`:** Open `medication_manual_review_queue.csv` sorted by descending frequency. Add resolved entries (abbreviations, severe typos, colloquial terms, or non-medication ignores) to `manual_crosswalk_template.csv` and re-run `code_medications()`. The loader validates every target ingredient and class name at runtime so typos fail loudly instead of silently coding as `0`.
* **Sensitivity toggles in `CONFIG` ([`rxnorm_atc_med_coder.R`](rxnorm_atc_med_coder.R)):**
  * `exclude_antipsychotic_atc`: excludes lithium (`N05AN`) and prochlorperazine (`N05AB04`) by default.
  * `exclude_antihypertensive_atc`: includes commented presets to exclude autism/ADHD/anxiety off-label agents (clonidine `C02AC01`, guanfacine `C02AC02`, propranolol `C07AA05`, prazosin `C02CA01`) or loop diuretics (`C03CA`).
  * `exclude_brand_*`: excludes non-target indication brands *before* brand-to-ingredient collapse (`Contrave`/`Zyban` from `antidepressant`; `Timoptic`/`Betimol`/`Istalol`/`Rogaine` from `antihypertensive`; optional presets for `Wegovy`/`Zepbound`/`Saxenda` and `Intuniv`/`Kapvay`).
  * `na_if_missing_response`: defaults to `FALSE` (strict `1`/`0` for all participants); set to `TRUE` to output `NA` when all rows for a participant have `NA` free text.

---

## Repository Structure

```text
.
├── rxnorm_atc_med_coder.R         # Core offline RRF builder, parser, fuzzy matcher & coder
├── manual_crosswalk_template.csv  # Editable Tier-0 synonyms, class-only phrases & ignores
├── run_demo.R                     # One-command demo on synthetic sample data
├── test_med_coder.R               # Automated assertion test suite
├── example_data/
│   └── sample_medications.csv     # Synthetic 20-participant test dataset (no PII)
├── .gitignore                     # Blocks real participant data, RxNorm RRFs & outputs
└── LICENSE                        # MIT License
```

## References
* U.S. National Library of Medicine. *RxNorm Files (Full Monthly Release).* https://www.nlm.nih.gov/research/umls/rxnorm/docs/rxnormfiles.html
* WHO Collaborating Centre for Drug Statistics Methodology. *ATC/DDD Index.* https://atcddd.fhi.no/atc_ddd_index/
