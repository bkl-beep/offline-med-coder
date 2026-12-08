# Offline Free-Text Medication Coder (RxNorm + WHO ATC in R)

A **100% local, offline R pipeline** for coding messy self-reported free-text medications into standardized binary (`1 = yes`, `0 = no`) therapeutic class indicators without uploading participant data to any cloud service.

Currently configured for four medication classes:
* **`antipsychotic`** — WHO ATC `N05A` (excluding lithium `N05AN` and prochlorperazine `N05AB04` by default)
* **`antidepressant`** — WHO ATC `N06A`
* **`antidiabetic`** — WHO ATC `A10` (insulins `A10A` + non-insulin agents `A10B`)
* **`antihypertensive`** — WHO ATC `C02`, `C03`, `C07`, `C08`, `C09`

> **Privacy & Licensing Guardrail:** Never commit real participant datasets or licensed NLM RxNorm `.RRF`/`.zip` files to Git. `.gitignore` is pre-configured to block `*.RRF`, `*.rds`, `*.zip`, `data/`, `output/`, and `demo_output/`.

---

## How It Works (Plain Language & Examples)

Instead of trying to guess broad drug classes directly from messy text, the pipeline works in **four transparent steps**, completely offline on your computer:

1. **Clean & split each response into individual medications:**
   * Breaks comma-, semicolon-, newline-, `"and"`-, and slash-separated lists into segments while checking for **past/stopped use** (e.g., `"stopped taking seroquel and risperdal"`, `"risperdal stopped"`, `"none"`, `"N/A"`) and **non-systemic routes** (e.g., `"timolol 0.5% eye drops"`). Systemic skin patches (e.g., clonidine patch) are kept, and phrases like `"bupropion to quit smoking"` are *not* falsely negated.
   * Strips doses and schedules (`10mg`, `BID`, `daily`, `6/25`), while keeping release/product details (`Toprol-XL`, `Humulin N`, `valproate sodium`) intact for exact matching first, and splitting hyphenated combinations (`lisinopril-hctz`, `olanzapine-fluoxetine`) into individual drugs.
2. **Match each medication name to standardized active ingredient(s) using RxNorm:**
   * **Tier 0 (Custom crosswalk):** Checks your editable `manual_crosswalk_template.csv` first (e.g., `hctz` → `hydrochlorothiazide`, `water pill` → antihypertensive, `vitamin d3` → ignore).
   * **Tier 1 (Exact RxNorm lookup):** Matches exact generic names, salts, and brand names—automatically expanding combination brands like **Symbyax** into *olanzapine + fluoxetine* and **Janumet** into *metformin + sitagliptin*.
   * **Tier 2 (Guarded fuzzy matching):** Fixes clear typos (e.g., `Lisinorprill` → `lisinopril`, `Metforman` → `metformin`, `risperdone` → `risperidone`) using Damerau-Levenshtein edit distance + Jaro-Winkler similarity against the **entire** RxNorm vocabulary. Short tokens (`<5` characters) are never guessed, and near-ties between two different drugs (e.g., `lamisal` sitting between *Lamisil* and *Lamictal*) are rejected and sent to manual review instead of auto-accepted.
3. **Map ingredients to WHO ATC therapeutic classes (1 = yes, 0 = no):**
   * Assigns `1` or `0` per participant for `antipsychotic`, `antidepressant`, `antidiabetic`, and `antihypertensive` using WHO ATC Level-5 codes plus study-specific rules (e.g., excluding **lithium** and **prochlorperazine** from antipsychotics, and excluding non-target brands like **Contrave** and **Timoptic** before collapsing brand names to ingredients).
4. **Flag participants and tokens that need manual review:**
   * Any participant with an unrecognized term, short unknown abbreviation, vague wording (e.g., `"heart pill"`), or ambiguous look-alike fuzzy match is flagged `needs_manual_review = 1` in a separate `participant_review` table—complete with a brief plain-English `review_reason` and their original `raw_med_text`.
   * *(Note: Unfamiliar non-stopword text such as a prescriber's name or clinic will also be flagged for review, since deterministic code cannot distinguish a surname from a heavily misspelled medication.)*

### Concrete Examples (from `example_data/sample_medications.csv`)

**Column key (`1` = yes, `0` = no):** `AP` = `antipsychotic` | `AD` = `antidepressant` | `DM` = `antidiabetic` | `HTN` = `antihypertensive` | `Review` = `needs_manual_review`

| Raw Free-Text Response | What the Coder Does | AP | AD | DM | HTN | Review |
| :--- | :--- | :-: | :-: | :-: | :-: | :-: |
| `"Lisinorprill 10mg daily, Metforman 500 mg BID, Prozac 20mg"` | Fuzzy-matches `lisinopril` & `metformin`; exact-matches `Prozac` → `fluoxetine` | 0 | **1** | **1** | **1** | 0 |
| `"Symbyax 6/25, stopped taking seroquel and risperdal, melatonin 3mg"` | Expands `Symbyax` → `olanzapine` + `fluoxetine`; suppresses negated clause; ignores `melatonin` | **1** | **1** | 0 | 0 | 0 |
| `"lithium 300mg, prochlorperazine 10mg PRN"` | Exact-matches both, then excludes `N05AN01` (lithium) & `N05AB04` (antiemetic) from antipsychotics | 0 | 0 | 0 | 0 | 0 |
| `"lisinopril-hctz 20/12.5, Ozempic weekly"` | Splits hyphenated combo into `lisinopril` + `hydrochlorothiazide`; exact-matches `Ozempic` → `semaglutide` | 0 | 0 | **1** | **1** | 0 |
| `"Contrave, Timoptic"` | Applies brand-level exclusions (weight-loss bupropion/naltrexone & glaucoma timolol drops) before ingredient mapping | 0 | 0 | 0 | 0 | 0 |
| `"seroquel (stopped), risperdal stopped, timolol 0.5% eye drops"` | Suppresses both stopped drugs and ophthalmic route (logged in `suppressed_segments`) | 0 | 0 | 0 | 0 | 0 |
| `"clonidine skin patch, take a water pill daily"` | Keeps systemic transdermal clonidine patch; catches embedded `"water pill"` via crosswalk | 0 | 0 | 0 | **1** | 0 |
| `"prozac mysterydrug99, lamisal, heart pill"` | Codes `Prozac` (`antidepressant = 1`), flags participant for `mysterydrug99` (unrecognized), `lamisal` (ambiguous between *Lamisil* & *Lamictal*), and `heart pill` (vague wording) | 0 | **1** | 0 | 0 | **1** |

---

## 1. Prerequisites

Install the three required CRAN packages in R:

```r
install.packages(c("dplyr", "tibble", "stringdist"))
```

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
write.csv(res$participant_classes, "output/coded_medication_classes.csv",       row.names = FALSE)
write.csv(res$participant_review,  "output/medication_participant_review.csv",  row.names = FALSE)
write.csv(res$audit_matches,       "output/medication_match_audit.csv",         row.names = FALSE)
write.csv(res$review_queue,        "output/medication_manual_review_queue.csv", row.names = FALSE)
write.csv(res$suppressed_segments, "output/medication_suppressed_qc.csv",       row.names = FALSE)
```

### Outputs Produced
| Table | Purpose |
| :--- | :--- |
| `participant_classes` | **Primary analysis table:** 1 row per participant with strictly integer `1` (yes) / `0` (no) indicators for `antipsychotic`, `antidepressant`, `antidiabetic`, and `antihypertensive`. |
| `participant_review` | **Participant-level QC table:** 1 row per participant with `needs_manual_review` (`1`/`0`), `n_review_items`, `review_tokens`, a brief human-readable `review_reason`, and the participant's `raw_med_text`. |
| `audit_matches` | Full segment- and ingredient-level provenance (raw text, match tier, similarity scores, RxNorm ingredient, ATC codes, brand overrides, negation/route flags). |
| `review_queue` | Frequency-sorted unique unmatched tokens, stopword-only hints (e.g., `"heart pill"`), and ambiguous look-alike fuzzy matches (e.g., `"lamisal"` between *Lamisil* and *Lamictal*). |
| `suppressed_segments` | Frequency-sorted negated (`"stopped taking..."`, `"N/A"`) and non-systemic (`"eye drops"`, `"cream"`) segments for quick QC review. |

---

## 5. Typical Workflow on Real Data (Iterative Review & Crosswalk)

You do **not** need to build a drug list from scratch before running on your cohort. `manual_crosswalk_template.csv` comes **pre-populated with 18 starter rows** (common abbreviations like `hctz`/`asa`, colloquial terms like `water pill`/`sugar pill`/`bp med`, and OTC supplements like `vitamin d3`/`melatonin`), while RxNorm + fuzzy matching handles the vast majority of medications automatically.

### Step-by-Step Real-Data Workflow
1. **Copy the crosswalk template locally (recommended for privacy):**
   * Copy `manual_crosswalk_template.csv` into a local gitignored folder (e.g., `data/study_crosswalk.csv`) and set `CONFIG$manual_crosswalk_path <- "data/study_crosswalk.csv"`. That way, if you later add local clinic names or study-specific notes, they can never be pushed to GitHub.
   * Review the 18 starter rows—if your study protocol prefers *not* to code vague terms like `"water pill"` or `"sugar pill"` as `1`, delete those rows or change their `action` to `ignore`.
2. **Run Pass 1 on your dataset:**
   * Run `code_medications()` and export all five output tables.
3. **Adjudicate high-frequency items from `medication_manual_review_queue.csv`:**
   * Open `medication_manual_review_queue.csv`, which is sorted from **most frequent to least frequent**.
   * Add resolved recurring items (severe typos, abbreviations, OTC supplements, or non-drug words) as new rows in your local crosswalk using one of three `action` values:

   | `action` | Columns to Fill | Effect | Example Row |
   | :--- | :--- | :--- | :--- |
   | `map_ingredient` | `raw_token_clean`, `target_ingredient_name` | Maps a typo or abbreviation to an exact RxNorm name, which is then classified via WHO ATC. | `seroqul,quetiapine,,map_ingredient,Severe typo` |
   | `map_class_only` | `raw_token_clean`, `target_class_override` | Directly codes `1` for one (or more, comma-separated) of the 4 classes when no specific drug was named. | `water pill,,antihypertensive,map_class_only,Colloquial diuretic` |
   | `ignore` | `raw_token_clean` only | Codes `0` across all classes and removes the token from `review_queue` and `needs_manual_review`. | `fish oil,,,ignore,OTC supplement` |

4. **Re-run `code_medications()`:**
   * Each crosswalk row resolves that term consistently across every participant who wrote it and clears them from `participant_review`. The loader validates every `target_ingredient_name` and `target_class_override` at runtime so typos stop loudly instead of silently coding as `0`.
5. **Final participant-level & QC checks:**
   * Filter `medication_participant_review.csv` to `needs_manual_review == 1` to adjudicate any remaining rare or ambiguous individual cases (each row includes `review_tokens`, a brief plain-English `review_reason`, and `raw_med_text`).
   * Spot-check `medication_suppressed_qc.csv` to confirm no current systemic medications were accidentally suppressed as negated/non-systemic, and optionally sample `medication_match_audit.csv` (especially `tier2_fuzzy_accepted` rows) to estimate sensitivity/PPV for your Methods section.

---

## 6. Sensitivity Toggles in `CONFIG` ([`rxnorm_atc_med_coder.R`](rxnorm_atc_med_coder.R))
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
