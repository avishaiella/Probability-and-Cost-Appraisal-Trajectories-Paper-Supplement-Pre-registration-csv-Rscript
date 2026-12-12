## ============================================================================
## PCQ v43 - SINGLE-FILE REPRODUCTION SCRIPT
## Manuscript PCQ_manuscript_JCCP_v43_BLINDED.docx and PCQ_Supplement_JCCP_v43_BLINDED.docx
## ----------------------------------------------------------------------------
## ONE FILE, NOTHING ELSE. Running this script reproduces every number reported
## in the Results section of the manuscript, every main-text table and figure,
## and every table in the supplement. It sources nothing. Earlier rounds shipped
## a driver plus seventeen block scripts; those blocks are inlined here in the
## same execution order, so a reviewer needs this file and the data file and
## nothing more.
##
##     Rscript R/PCQ_v43_reproduction.R    # from the project folder (R/ and data/)
##
## Runtime is roughly 5-12 minutes on a laptop.
##
## DATA. data/pcq_analysis_public.csv (override the location with the
## PCQ_DATA_PATH environment variable). The file carries item-level responses in
## addition to scale scores; the item columns are what make the confirmatory
## factor analyses in Section 2 and the latent models in Sections 3-5 possible.
## The de-identification script that builds it is maintainer-only and lives
## outside this package.
##
## REQUIREMENTS. R >= 4.3 with: readr, readxl, dplyr, tidyr, purrr, tibble, lme4,
## lmerTest, broom.mixed, emmeans, car, ggplot2, lavaan, MissMech, and MASS
## (installed with R). All models use
## full-information maximum likelihood and every available observation; nothing
## is imputed.
##
## ---------------------------------------------------------------------------
## THE REPORTED PANEL MODEL. Earlier versions of the three-construct RI-CLPM fixed the
## covariance of every random intercept with every Session 1 within-person
## component to zero and reported transition-specific lagged paths beside pooled
## ones. Now each random intercept covaries with its own construct's
## Session 1 within-person component (Andersen, 2022; the switch FREE_RI_T1_OWN,
## defined before Section 1), and the reported model holds every lagged path
## equal across the three transitions. Section 5 fits it, with the conventional
## specification, the specification that frees all nine covariances, and the
## transition-specific model beside it. Every other RI-CLPM in the script
## (Sections 3, 7, 8, 9, 9b, 13 and 18) uses the same switch; the latent curve
## models of Section 14 do not.
## main-text Figure 2 draws those covariances, and Section 5 adds a check in
## which the lagged paths are held equal on the standardized scale.
## the main text no longer has a panel-model table (former Table 1); its
## numbers are in the Results and Figure 2, and the former Tables 2-4 are now
## Tables 1-3. Section 5 adds the indirect path from cost through probability
## to anxiety (Discussion; supplement S12).
##
## ---------------------------------------------------------------------------
## VOCABULARY. This script uses the manuscript's terms.
##
##   INTERVAL   the span over which a change score is taken. The three intervals
##              are in-session (pre- to post-speech), across-session (post-speech
##              to the next session's pre-speech assessment) and follow-up (end
##              of treatment to the 2-week follow-up). Earlier versions of this
##              code called these "windows"; the column, the factor, the objects
##              and the exported file names now all read "interval", matching the
##              Method and the Results.
##   COST       the PCQ-Cost subscale. The instrument names it Consequences and
##              the Measures section says so once; every table and every result
##              in the paper calls it cost, and so does this script.
##   TRAJECTORY MODEL   Aim 1 model 1, score ~ time x subscale.
##   INTERVAL-LEVEL MODEL   Aim 1 model 2, delta ~ interval x subscale.
##
## ---------------------------------------------------------------------------
## NAMING OF THE AIMS. The manuscript states three questions rather than
## numbered hypotheses, and names them in the Results headings:
##
##   Aim 1  Trajectories of PCQ Change Across Treatment
##   Aim 2  Directional Coupling of Appraisals and Affect Across Sessions
##   Aim 3  Longitudinal Trajectories of Clinical Outcomes
##
## The section map below uses those names. Object names inside the analysis code
## still carry the older h1_/h2_/h3_ prefixes, and some printed headings still
## say H1, H2 or H3; renaming them would risk the analysis without changing any
## result. Read them as Aim 1, Aim 2 and Aim 3 respectively.
##
## The preregistration has its own hypothesis numbering, which does NOT line up
## with the three aims: preregistered H1b concerns Aim 1, preregistered H4
## concerns Aim 2, and preregistered H2 concerns Aim 3. Supplement Section S1
## keeps those labels when it quotes the preregistration, and only there.
##
## ---------------------------------------------------------------------------
## MULTIPLICITY. Benjamini-Hochberg correction is applied to the time x
## appraisal interactions within each clinical outcome. The lagged paths of the
## panel models (main-text Figure 2; the
## four-construct companion and supplement Figure S2) test preregistered
## hypotheses and are reported unadjusted, so no panel-model output below
## carries a BH column. Main-text Table 1 (the within and between
## decomposition) is unadjusted; Section 13 still writes BH values for Table 1
## to its CSV, for reference only.
##
## ---------------------------------------------------------------------------
## CONDITION. No model reported in the main text contains condition. The three
## active arms are pooled, and condition enters only in Section 9 (every main
## model refitted with condition crossed with its focal predictors; the panel
## model with condition as a time-invariant covariate) and Section 9b (the
## multiple-group panel model and the exploratory arm-level probes).
##
## ---------------------------------------------------------------------------
## STANDARDIZATION. Every standardized time x appraisal interaction divides by
## the SD of the predictor taken over participants across the full sample, and
## by the SD of the outcome over the analysis frame. That convention is defined
## once, as pred_sd_person in Section 1, and main-text Table 2, supplement Table
## S9, supplement Table S17 and the arm-specific estimates of Section 9b
## (supplement S6.4 and S9) all read it from there. The Aim 1 interval
## contrasts are reported in raw PCQ points; Section 1 also refits them in
## baseline-SD units as a sensitivity check.
##
## ---------------------------------------------------------------------------
## WHICH SECTION PRODUCES WHICH PART OF THE PAPER
## ---------------------------------------------------------------------------
##  1  Aim 1 trajectory and interval-level multilevel models (Figure 1), the
##     unconditional ICCs (PCQ subscales: quoted in the Results; clinical
##     outcomes: supplement S5), and the Aim 3 longitudinal models (main-text Table
##     3, plus supplement Tables S9, S10 and S12). Defines pred_sd_person. Also counts
##     the cartoon-audience alternative, which the Method quotes.
##  2  PCQ-SA dimensionality at all nine occasions, one factor against two, under
##     MLR and WLSMV, plus the bifactor decomposition reported as descriptive
##     only. Results, first paragraph of the trajectories subsection; supplement
##     S3, Table S4.
##  3  Aim 2 COMPANION: the four-construct RI-CLPM adding positive affect. One
##     Results paragraph; supplement S4.1 (Table S6), S4.3 (Table S8), S7.
##  4  Longitudinal measurement invariance for PCQ, BSAM and PANAS-PA over the
##     four pre-speech occasions. Results; supplement S8.
##  5  PRIMARY Aim 2 model (main-text Figure 2): the three-construct
##     RI-CLPM with lagged paths equal across transitions, its
##     transition-specific counterpart, the tests that the paths are equal
##     across transitions, and the initial-condition specifications (supplement
##     S11; S12, Table S14).
##  6  Aim 2, second part: the nested sequence of multilevel models predicting
##     next-session pre-speech state anxiety. Supplement S10.
##  7  Figure 2 and its positive-affect companion; supplement Figure S2.
##  8  The shared measurement layer for the eight-occasion models, then the
##     drop-one test behind supplement S4.2 (Table S7). In earlier versions the
##     measurement layer was a separate file that this block source()d.
##  9  Condition sensitivity (supplement S6, Table S11): every model reported in the main
##     text refitted with condition crossed with its focal predictor(s), and the
##     primary panel model with condition as a time-invariant covariate on the
##     random intercepts and on the within-person components. Also the
##     analytic-sample accounting and the missing-data evidence.
##  9b Condition as an effect-coded time-invariant covariate on the random
##     intercepts, the multiple-group test of whether the arms produce the same
##     amount of latent change in each construct, and the multiple-group
##     RI-CLPM. Supplement S6.2 and S6.4.
## 10  The disattenuated version of the nested model. Supplement S10.
## 11  Achieved precision (supplement S9), the direct coefficient comparisons and
##     the general dominance percentages (supplement S10, Table S12).
## 12  The demonstration that the two reciprocal directions are not jointly
##     identified in a multilevel framework. Not reported in the paper (it was formerly supplement S4.3); retained for transparency.
## 13  The RI-CLPM equality constraint sequence (supplement S11 and S12, Tables S13
##     and S14), condition decomposed (S6), pre- and post-speech measurement
##     invariance (S13, Table S15), the within and between decomposition that is
##     main-text Table 1 (S14, Table S16), and clinical-outcome specificity with
##     retention and attrition (S15 and S16, Tables S17 to S19).
## 14  Function of time, the LCM-SR family, the between-person component.
##     Supplement S4.4 and S4.5.
## 15  The missing-data mechanism: Jamshidian et al. (2014) nonparametric
##     MCAR tests over every repeated-measure family, each over 100 imputations.
##     Also writes data/pcq_analysis_no_cartoon.csv, the complete-case sample.
##     Supplement S17.1, Table S20.
##     SKIPPED when PCQ_SENSITIVITY=1, which is how the second pass is run.
## 16  RESULTS CHECKLIST: every value quoted in the Results, recomputed and
##     printed beside the sentence it belongs to.
## 17  The complete-case comparison table (supplement S17.2, Table S21), built
##     from this run and a sensitivity run. Skipped, with a printed note, until
##     the sensitivity pass exists.
## 18  Single-appraisal models: the pooled primary panel model of Section 5, the
##     hybrid model of next-session anxiety (main-text Table 1) and the
##     clinical-outcome models (main-text Table 2), each refitted with
##     probability alone and with cost alone beside the joint fit, to separate
##     each appraisal's unique association from the part it shares with the
##     other. Supplement S18, Table S22.
##
## ---------------------------------------------------------------------------
## THE COMPLETE-CASE SENSITIVITY (supplement S17) is a second pass of this same
## file against the filtered data file the first pass writes. Run:
##
##     Rscript R/PCQ_v43_reproduction.R
##     mkdir -p sens_no_cartoon && cp R/PCQ_v43_reproduction.R sens_no_cartoon/
##     mkdir -p sens_no_cartoon/data && cp data/pcq_analysis_no_cartoon.csv sens_no_cartoon/data/
##     cd sens_no_cartoon && PCQ_SENSITIVITY=1 \
##         PCQ_DATA_PATH=data/pcq_analysis_no_cartoon.csv \
##         Rscript PCQ_v43_reproduction.R && cd ..
##     Rscript R/PCQ_v43_reproduction.R    # Section 17 now writes the table
##
## Nothing is re-implemented for the sensitivity: it is the same code on a
## smaller sample.
##
## NOT INCLUDED. PCQ_figure_main_riclpm.R and PCQ_sem_figures.R both drew
## models the paper no longer reports, and both read .rds files nothing here
## produces. Main-text Figure 2 comes from Section 7: its
## figure_riclpm_freed_anx_arfree.png is the image embedded in the manuscript
## (One diagram with the random intercepts, the same-session
## correlations and the lagged paths). Supplement Figure S2 is Section 7's
## figure_s2_fourconstruct.png. Main-text Figure 1 comes from Section 1
## (figure1_pcq_trajectories.png).
## ============================================================================

t_start <- Sys.time()
options(width = 100)

## ---------------------------------------------------------------------------
## Preflight
## ---------------------------------------------------------------------------
.need <- c("readr", "dplyr", "tidyr", "purrr", "tibble", "lme4", "lmerTest",
           "broom.mixed", "emmeans", "car", "ggplot2", "readxl", "lavaan", "MissMech")
.miss <- .need[!sapply(.need, requireNamespace, quietly = TRUE)]
if (length(.miss)) stop("install these packages first: ", paste(.miss, collapse = ", "))

.data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
if (!file.exists(.data_path))
  stop("data file not found: ", .data_path,
       "\nSet PCQ_DATA_PATH to its location.")
.hdr <- names(readr::read_csv(.data_path, n_max = 0, show_col_types = FALSE))
.has_items <- any(grepl("^pcq_pre_likelihood_[0-9]+_p1$", .hdr))
.has_fu    <- "pcq_pre_likelihood_1_p5" %in% .hdr
cat(sprintf("Data: %s\n  %d columns; item-level responses %s; follow-up items %s\n  R %s; lavaan %s\n",
            .data_path, length(.hdr),
            if (.has_items) "present" else "ABSENT - Sections 2-5 will stop",
            if (.has_fu) "present" else "ABSENT - Section 2 will report 8 occasions",
            getRversion(), utils::packageVersion("lavaan")))
if (!.has_items) stop("item columns are required from Section 2 onward")

## ---------------------------------------------------------------------------
## Data integrity check. Stops if a scale total lies outside its
## possible range, if a stored PCQ, BSAM or PANAS-PA total disagrees with its
## items, or if a speech-linked state measure is present at a session where the
## cartoon-audience alternative was chosen. The data file corrects three
## errors in an earlier version of the file:
##   1. participant 328's 6-month BFOES (total and subscales), LSAS-SR and OASIS
##      were stored as 0, the value an unanswered questionnaire takes when its
##      items are summed; they are now missing, as in the parent trial's file;
##   2. PANAS-PA totals had been kept at the 21 Session 2 and 3 cartoon-audience
##      choices although their items, and that session's BSAM and PCQ, were
##      missing; they are now missing too;
##   3. the BFOES total and its inter-valent subscale omitted scored item 20;
##      the total is now the 16-item score (16-80) that the Method describes.
## data/data_corrections_v43.csv lists every changed cell (participant, column,
## original value, corrected value, reason).
## ---------------------------------------------------------------------------
.ic_dat <- readr::read_csv(.data_path, show_col_types = FALSE)
.ic_rng <- list(
  "^pcq_(pre|post)_(likelihood|consequences)_p[0-9]_total$" = c(7, 35),
  "^bsam_(pre|post)_speech_total_p[0-9]$" = c(1, 4),   # stored as item means
  "^panas_(pre|post)_total_p[0-9]$"       = c(1, 5),   # stored as item means
  "^bfoes_total_p[0-9]$" = c(16, 80), "^bfoes_fne_p[0-9]$"  = c(4, 20),
  "^bfoes_fpe_p[0-9]$"   = c(7, 35),  "^bfoes_ivfe_p[0-9]$" = c(5, 25),
  "^psas_total_p[0-9]$"  = c(17, 85), "^lsas_total_p[0-9]$" = c(0, 144),
  "^oasis_total_p[0-9]$" = c(0, 20))
for (.ic_p in names(.ic_rng)) for (.ic_v in grep(.ic_p, names(.ic_dat), value = TRUE)) {
  .ic_x <- suppressWarnings(as.numeric(.ic_dat[[.ic_v]]))
  if (any(.ic_x < .ic_rng[[.ic_p]][1] | .ic_x > .ic_rng[[.ic_p]][2], na.rm = TRUE))
    stop("data integrity: out-of-range value in ", .ic_v)
}
.ic_items <- function(total, items, f) {
  if (!all(c(total, items) %in% names(.ic_dat))) return(invisible())
  .t <- .ic_dat[[total]]
  .r <- apply(as.matrix(.ic_dat[, items]), 1, f)
  .bad <- xor(is.na(.t), is.na(.r)) | (!is.na(.t) & !is.na(.r) & abs(.t - .r) > 1e-6)
  if (any(.bad)) stop("data integrity: ", total, " disagrees with its items in ",
                      sum(.bad), " rows")
}
.ic_mean <- function(z) if (all(is.na(z))) NA_real_ else mean(z, na.rm = TRUE)
for (.ic_s in 1:5) for (.ic_w in c("pre", "post")) {
  for (.ic_k in c("likelihood", "consequences"))
    .ic_items(sprintf("pcq_%s_%s_p%d_total", .ic_w, .ic_k, .ic_s),
              sprintf("pcq_%s_%s_%d_p%d", .ic_w, .ic_k, 1:7, .ic_s), sum)
  .ic_items(sprintf("bsam_%s_speech_total_p%d", .ic_w, .ic_s),
            sprintf("bsam_%s_speech_%d_p%d", .ic_w, 1:6, .ic_s), .ic_mean)
  .ic_items(sprintf("panas_%s_total_p%d", .ic_w, .ic_s),
            sprintf("panas_%s_speech_%d_p%d", .ic_w, 1:5, .ic_s), .ic_mean)
}
for (.ic_s in 2:4) {
  .ic_a <- .ic_dat[[if (.ic_s == 4) "audience_choice_baseline_p4" else
                      sprintf("audience_choice_p%d", .ic_s)]]
  .ic_v <- grep(sprintf("^(pcq_(pre|post)_(likelihood|consequences)_p%d_total|bsam_(pre|post)_speech_total_p%d|panas_(pre|post)_total_p%d)$",
                        .ic_s, .ic_s, .ic_s), names(.ic_dat), value = TRUE)
  if (any(!is.na(as.matrix(.ic_dat[which(.ic_a == 0), .ic_v]))))
    stop("data integrity: a state measure is present at a Session ", .ic_s,
         " cartoon-audience choice")
}
rm(list = ls(pattern = "^\\.ic_", all.names = TRUE))
cat("Data integrity check passed: every scale total in range and consistent with its items;\n",
    "no state measure at a cartoon-audience session.\n", sep = "")
dir.create("csv", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

## ---------------------------------------------------------------------------
## initial-condition specification (Andersen, 2022). The conventional
## RI-CLPM fixes the covariance of every random intercept with every Session 1
## within-person component to zero, which assumes that the process was already
## in its usual state at the first occasion. TRUE frees the covariance of each
## random intercept with its OWN construct's Session 1 within-person component;
## the cross-construct ones stay fixed at 0. Set to FALSE to obtain the
## conventional specification throughout.
FREE_RI_T1_OWN <- TRUE
## One line of lavaan syntax: the covariance of random intercept `a` with the
## Session 1 within-person component of construct `b`. `fixed` names random
## intercepts whose variance a model fixes to zero; their covariances stay 0.
ri_t1 <- function(a, b, fixed = character(0))
  sprintf("RI%s ~~ %sw%s1", a,
          if (FREE_RI_T1_OWN && a == b && !(a %in% fixed)) "" else "0*", b)


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 1 - Aim 1 and Aim 3 multilevel models\n")
cat("## Figure 1, main-text Table 2, supplement coefficient and dominance tables\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## SECTION 1 — Aim 1 and Aim 3 multilevel models
## ----------------------------------------------------------------------------
## Reproduces the Aim 1 and Aim 3 multilevel results reported in:
##   PCQ_manuscript_JCCP_v43_BLINDED.docx  (main text Tables 1–3, Figures 1–2;
##                                          Table 3 collates estimates printed
##                                          by Sections 1, 3, 5 and 13)
##   PCQ_Supplement_JCCP_v43_BLINDED.docx  (supplementary tables)
##
## NOTE ON SCOPE. Within Section 1, parts 2a2, 2b, 3.0, 3a, 3b, 3c, 3d, 3e,
## 4d and 5 fit models that neither document now reports. They are retained so earlier rounds
## remain reproducible, and each is labeled below with what became of it. In
## particular 3c and 3d are the reciprocal multilevel models that were REMOVED
## from the paper as not jointly identified (Section 12 shows why). Nothing here
## reads a supplement table number from before the supplement was renumbered any more; the
## old S2–S8 and S13 labels in these comments pointed at tables that now hold
## entirely different content.
##
## HOW TO USE
##   1. This section reads data/pcq_analysis_public.csv
##      (override with the PCQ_DATA_PATH environment variable). Each block
##      prints its own table and its results are saved into a named object
##      (e.g., h1_trajectory_table, table_1_h2a, etc.).
##   2. Figure 1 is written to ./figures/figure1_pcq_trajectories.png.
##   3. A final block (the end-of-section summary) prints a one-screen summary of
##      this section's key results.
##
## R version: 4.6.0. Packages used (install once if missing):
##   readxl, readr, dplyr, tidyr, purrr, tibble, lme4, lmerTest, broom.mixed,
##   emmeans, car, ggplot2.
##
## Sign conventions used throughout (PCQ aligned with BSAM):
##   * PCQ in-session change     = post − pre              (NEGATIVE = improvement)
##   * PCQ across-session change = pre_{t+1} − post_t      (NEGATIVE = improvement)
##   * BSAM                       = post − pre              (NEGATIVE = improvement)
##   * PANAS-PA                    = post − pre              (POSITIVE = improvement; unchanged)
## Under this convention, PCQ and BSAM change scores share the same direction:
## a more negative change indicates greater appraisal or state-anxiety reduction.
##
## Multiple testing: BH-FDR is applied within the focal families identified in
## each section. Both unadjusted p and BH-FDR-adjusted p are retained in the
## tidy outputs so the manuscript can label them accurately. The panel-model
## lagged paths are the exception: they are reported unadjusted (MULTIPLICITY,
## above).
## ============================================================================

# ---------------------------------------------------------------------------
# Section 0. Setup
# ---------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(readxl)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(lme4)
  library(lmerTest)
  library(broom.mixed)
  library(emmeans)
  library(car)
  library(ggplot2)
})

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
SCRIPT_DIR <- if (length(script_arg)) {
  dirname(normalizePath(sub("^--file=", "", script_arg[1])))
} else {
  normalizePath(getwd())
}
## The script lives in R/; outputs and data are relative to the project folder above it.
if (basename(SCRIPT_DIR) == "R" && dir.exists(file.path(dirname(SCRIPT_DIR), "data"))) SCRIPT_DIR <- dirname(SCRIPT_DIR)

DATA_PATH <- Sys.getenv(
  "PCQ_DATA_PATH",
  unset = file.path(SCRIPT_DIR, "data", "pcq_analysis_public.csv")
)
FIG_DIR <- file.path(SCRIPT_DIR, "figures")
if (!dir.exists(FIG_DIR)) dir.create(FIG_DIR, recursive = TRUE)

read_pcq_data <- function(path) {
  if (tolower(tools::file_ext(path)) == "csv") {
    readr::read_csv(path, show_col_types = FALSE)
  } else {
    readxl::read_xlsx(path)
  }
}

# Convenience: clean p formatter for printout
fmt_p <- function(p) ifelse(is.na(p), NA_character_,
                            ifelse(p < .001, "< .001", sprintf(".%03d", round(p * 1000))))

# ---------------------------------------------------------------------------
# Section 1. Load data and build all change-score variables
# ---------------------------------------------------------------------------
# Scale notes: PCQ variables in the analysis file are already stored as integer
# subscale totals on the 7–35 scale. BSAM and PANAS-PA are stored as mean item
# scores; they are multiplied by 6 and 5, respectively, so coefficients are
# reported on the raw-total scales used in the manuscript.

parse_numeric <- function(x) readr::parse_number(as.character(x), na = c("", "NA", "NaN"))

raw <- read_pcq_data(DATA_PATH) |>
  mutate(across(matches("^(pcq_|bsam_|panas_|bcss_|fbca_|bfoes_|psas_|lsas_|oasis_)"),
                parse_numeric)) |>
  mutate(
    across(matches("^bsam_(pre|post)_speech_total_p[0-9]+$"),
           ~ round(. * 6)),
    across(matches("^panas_(pre|post)_total_p[0-9]+$"),
           ~ round(. * 5)),
    final_condition = factor(
      final_condition,
      levels = c("Imagined Supportive Other", "Self-Talk", "Exposure Only")
    )
  )

cat(sprintf("Loaded N = %d participants (active conditions only).\n",
            n_distinct(raw$participant_id)))

# ----- PCQ change scores (aligned with BSAM; negative = improvement) --------
# In-session change at session s:     post_s − pre_s            (negative = improvement)
# Across-session change s → s+1:      pre_{s+1} − post_s        (negative = improvement)
pcq_deltas <- raw |>
  transmute(
    participant_id, final_condition,
    # PCQ-Probability in-session change at sessions 1..4
    L_in_1 = pcq_post_likelihood_p1_total - pcq_pre_likelihood_p1_total,
    L_in_2 = pcq_post_likelihood_p2_total - pcq_pre_likelihood_p2_total,
    L_in_3 = pcq_post_likelihood_p3_total - pcq_pre_likelihood_p3_total,
    L_in_4 = pcq_post_likelihood_p4_total - pcq_pre_likelihood_p4_total,
    # PCQ-Cost in-session change at sessions 1..4
    C_in_1 = pcq_post_consequences_p1_total - pcq_pre_consequences_p1_total,
    C_in_2 = pcq_post_consequences_p2_total - pcq_pre_consequences_p2_total,
    C_in_3 = pcq_post_consequences_p3_total - pcq_pre_consequences_p3_total,
    C_in_4 = pcq_post_consequences_p4_total - pcq_pre_consequences_p4_total,
    # PCQ-Probability across-session change s → s+1  (s = 1..3)
    L_ax_1 = pcq_pre_likelihood_p2_total - pcq_post_likelihood_p1_total,
    L_ax_2 = pcq_pre_likelihood_p3_total - pcq_post_likelihood_p2_total,
    L_ax_3 = pcq_pre_likelihood_p4_total - pcq_post_likelihood_p3_total,
    # PCQ-Cost across-session change s → s+1
    C_ax_1 = pcq_pre_consequences_p2_total - pcq_post_consequences_p1_total,
    C_ax_2 = pcq_pre_consequences_p3_total - pcq_post_consequences_p2_total,
    C_ax_3 = pcq_pre_consequences_p4_total - pcq_post_consequences_p3_total
  )

# ----- Affect change scores (BSAM, PANAS-PA) ----------------------------------
# BSAM:    in-session = post − pre  (NEGATIVE = state-anxiety reduction)
# PANAS-PA: in-session = post − pre  (POSITIVE = positive-affect increase)
affect_deltas <- raw |>
  transmute(
    participant_id,
    BSAM_in_1 = bsam_post_speech_total_p1 - bsam_pre_speech_total_p1,
    BSAM_in_2 = bsam_post_speech_total_p2 - bsam_pre_speech_total_p2,
    BSAM_in_3 = bsam_post_speech_total_p3 - bsam_pre_speech_total_p3,
    BSAM_in_4 = bsam_post_speech_total_p4 - bsam_pre_speech_total_p4,
    PAN_in_1  = panas_post_total_p1 - panas_pre_total_p1,
    PAN_in_2  = panas_post_total_p2 - panas_pre_total_p2,
    PAN_in_3  = panas_post_total_p3 - panas_pre_total_p3,
    PAN_in_4  = panas_post_total_p4 - panas_pre_total_p4,
    BSAM_ax_1 = bsam_pre_speech_total_p2 - bsam_post_speech_total_p1,
    BSAM_ax_2 = bsam_pre_speech_total_p3 - bsam_post_speech_total_p2,
    BSAM_ax_3 = bsam_pre_speech_total_p4 - bsam_post_speech_total_p3,
    PAN_ax_1  = panas_pre_total_p2 - panas_post_total_p1,
    PAN_ax_2  = panas_pre_total_p3 - panas_post_total_p2,
    PAN_ax_3  = panas_pre_total_p4 - panas_post_total_p3
  )

# ----- Person-level (between-person) means -----------------------------------
person_means <- pcq_deltas |>
  rowwise() |>
  mutate(L_in_mean = mean(c(L_in_1, L_in_2, L_in_3, L_in_4), na.rm = TRUE),
         C_in_mean = mean(c(C_in_1, C_in_2, C_in_3, C_in_4), na.rm = TRUE),
         L_ax_mean = mean(c(L_ax_1, L_ax_2, L_ax_3),         na.rm = TRUE),
         C_ax_mean = mean(c(C_ax_1, C_ax_2, C_ax_3),         na.rm = TRUE)) |>
  ungroup() |>
  select(participant_id, final_condition,
         L_in_mean, C_in_mean, L_ax_mean, C_ax_mean) |>
  mutate(across(c(L_in_mean, C_in_mean, L_ax_mean, C_ax_mean),
                ~ ifelse(is.nan(.), NA_real_, .)))

person_affect_means <- affect_deltas |>
  rowwise() |>
  mutate(BSAM_in_mean = mean(c(BSAM_in_1, BSAM_in_2, BSAM_in_3, BSAM_in_4), na.rm = TRUE),
         BSAM_ax_mean = mean(c(BSAM_ax_1, BSAM_ax_2, BSAM_ax_3),            na.rm = TRUE)) |>
  ungroup() |>
  select(participant_id, BSAM_in_mean, BSAM_ax_mean) |>
  mutate(across(c(BSAM_in_mean, BSAM_ax_mean), ~ ifelse(is.nan(.), NA_real_, .)))

person_means <- person_means |> left_join(person_affect_means, by = "participant_id")

# ----- Standardization convention for the person-level predictors ------------
# Every standardized time x appraisal interaction reported in this paper divides
# by the SD of the predictor taken over PARTICIPANTS, one value each, across the
# full sample of 352 - not over the rows of a long analysis frame, where each
# participant's value is repeated once per occasion and rows with a missing
# outcome are dropped. The two differ (the long frame reweights participants by
# how many occasions they completed), so the convention is fixed here once and
# every table in the main text and the supplement reads it from this vector.
pred_sd_person <- vapply(
  c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean",
    "BSAM_in_mean", "BSAM_ax_mean"),
  function(v) sd(person_means[[v]], na.rm = TRUE), numeric(1))

# Clinical outcomes carried at every available timepoint
clinical <- raw |>
  transmute(
    participant_id,
    bfoes_t1 = bfoes_total_p1, bfoes_t4 = bfoes_total_p4, bfoes_t5 = bfoes_total_p5,
    bfoes_t6 = bfoes_total_p6, bfoes_t7 = bfoes_total_p7,
    bfoes_fne_t1 = bfoes_fne_p1, bfoes_fne_t4 = bfoes_fne_p4, bfoes_fne_t5 = bfoes_fne_p5,
    bfoes_fne_t6 = bfoes_fne_p6, bfoes_fne_t7 = bfoes_fne_p7,
    bfoes_fpe_t1 = bfoes_fpe_p1, bfoes_fpe_t4 = bfoes_fpe_p4, bfoes_fpe_t5 = bfoes_fpe_p5,
    bfoes_fpe_t6 = bfoes_fpe_p6, bfoes_fpe_t7 = bfoes_fpe_p7,
    bfoes_ivfe_t1 = bfoes_ivfe_p1, bfoes_ivfe_t4 = bfoes_ivfe_p4, bfoes_ivfe_t5 = bfoes_ivfe_p5,
    bfoes_ivfe_t6 = bfoes_ivfe_p6, bfoes_ivfe_t7 = bfoes_ivfe_p7,
    psas_t1  = psas_total_p1,  psas_t4  = psas_total_p4,  psas_t5  = psas_total_p5,
    psas_t6  = psas_total_p6,  psas_t7  = psas_total_p7,
    lsas_t1  = lsas_total_p1,  lsas_t4  = lsas_total_p4,  lsas_t5  = lsas_total_p5,
    lsas_t7  = lsas_total_p7,
    oasis_t1 = oasis_total_p1, oasis_t4 = oasis_total_p4, oasis_t5 = oasis_total_p5,
    oasis_t7 = oasis_total_p7
  )

cat("Data ready: pcq_deltas, affect_deltas, person_means, clinical.\n")

# ----- The cartoon-audience alternative --------------------------------------
# Participants could view a cartoon audience instead of delivering a speech, in
# which case the speech-linked PCQ, BSAM and PANAS-PA assessments were not
# administered.
# This is one of the two reasons the later models run on fewer participants, the
# other being nonattendance, and unlike nonattendance it is not missing at
# random. The counts quoted in the Method are computed here rather than asserted.
#
# Sessions 2 to 4 only. Every participant delivered a Session 1 speech, so
# although a zero was selectable there it does not mark the alternative: all 40
# Session 1 zeros have complete PCQ, BSAM and PANAS-PA, whereas every zero at
# Sessions 2 to 4 has a missing pre-speech PCQ.
cartoon_cols <- c(`2` = "audience_choice_p2", `3` = "audience_choice_p3",
                  `4` = "audience_choice_baseline_p4")
cartoon_table <- imap_dfr(cartoon_cols, function(col, sess) {
  choice <- raw[[col]]
  pcq    <- raw[[sprintf("pcq_pre_likelihood_p%s_total", sess)]]
  chose  <- !is.na(choice) & choice == 0
  tibble(session = paste("Session", sess),
         attended = sum(!is.na(choice)),
         cartoon = sum(chose),
         pct_of_attended = 100 * sum(chose) / sum(!is.na(choice)),
         pcq_missing = sum(is.na(pcq)),
         cartoon_share_of_missing = 100 * sum(chose) / sum(is.na(pcq)))
})
cartoon_any <- rowSums(sapply(cartoon_cols, function(col)
  !is.na(raw[[col]]) & raw[[col]] == 0))
cartoon_summary <- list(
  instances = sum(cartoon_table$cartoon),
  attended = sum(cartoon_table$attended),
  pct_instances = 100 * sum(cartoon_table$cartoon) / sum(cartoon_table$attended),
  participants = sum(cartoon_any > 0),
  pct_participants = 100 * sum(cartoon_any > 0) / nrow(raw),
  per_participant = table(cartoon_any[cartoon_any > 0]))
cat("\n--- Cartoon-audience alternative (Sessions 2 to 4) ---\n")
print(cartoon_table |> mutate(across(where(is.numeric), ~ round(., 1))), n = Inf)
cat(sprintf(paste0("Total: %d instances of %d attended sessions (%.1f%%), by %d of %d ",
                   "participants (%.1f%%).\n"),
            cartoon_summary$instances, cartoon_summary$attended,
            cartoon_summary$pct_instances, cartoon_summary$participants,
            nrow(raw), cartoon_summary$pct_participants))
cat("Choices per participant among those who used it: ")
cat(paste(names(cartoon_summary$per_participant),
          as.integer(cartoon_summary$per_participant), sep = " x ",
          collapse = ", "), "\n")
dir.create("csv", showWarnings = FALSE)
write.csv(cartoon_table, "csv/cartoon_audience.csv", row.names = FALSE)

# ===========================================================================
# Section 2. H1 — Trajectories of PCQ Change Across Treatment
# ===========================================================================

# --- 2a) H1 Model 1 (PREREGISTERED): linear trajectory, 8 treatment
# assessments -----------------------------------------------------------------
# Eight treatment-phase assessments: t1_pre, t1_post, ..., t4_pre, t4_post
# (time_idx 1..8), long format with a dimension factor. Raw score regressed
# on centered time × dimension with a participant random intercept and
# random time slope. The per-dimension slopes test H1a (both subscales
# decline); the time × dimension interaction is the preregistered rate
# comparison (H1b: steeper overall decline for probability). Implied
# endpoint totals are deliberately NOT reported: endpoints anchored at
# post-speech occasions inherit the post-speech gap (see Model 2, 2a2),
# so totals are anchor-dependent (2026-07-16 decision).
pcq_long <- map_dfr(1:4, function(s) {
  raw |>
    transmute(
      participant_id,
      session = s,
      Probability_pre  = .data[[paste0("pcq_pre_likelihood_p",  s, "_total")]],
      Probability_post = .data[[paste0("pcq_post_likelihood_p", s, "_total")]],
      Cost_pre  = .data[[paste0("pcq_pre_consequences_p",  s, "_total")]],
      Cost_post = .data[[paste0("pcq_post_consequences_p", s, "_total")]]
    )
}) |>
  pivot_longer(cols = matches("^(Probability|Cost)_(pre|post)$"),
               names_to = c("dimension", "phase"),
               names_sep = "_",
               values_to = "score") |>
  filter(!is.na(score)) |>
  mutate(
    time_idx = (session - 1) * 2 + ifelse(phase == "pre", 1, 2),  # 1..8
    dimension = factor(dimension, levels = c("Probability", "Cost"))
  )

# Center time at the final post-speech assessment (t4_post, time_idx = 8), so
# the intercept is the model-implied end-of-treatment level (2026-07-16
# decision). Centering does not affect slopes or contrasts.
pcq_long$time_c <- pcq_long$time_idx - 8
sd_base <- c(Probability   = sd(raw$pcq_pre_likelihood_p1_total,   na.rm = TRUE),
             Cost = sd(raw$pcq_pre_consequences_p1_total, na.rm = TRUE))

h1_trajectory_fit <- lmer(
  score ~ time_c * dimension + (time_c | participant_id),
  data = pcq_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000))
)
h1_trajectory_table <- broom.mixed::tidy(h1_trajectory_fit, effects = "fixed",
                                          conf.int = TRUE)
cat("\n--- H1 Model 1 (preregistered): score ~ time × dimension ---\n")
print(h1_trajectory_table, width = Inf)
# Per-dimension slopes (points per assessment) and the preregistered rate
# comparison (H1b)
h1_slopes <- emtrends(h1_trajectory_fit, ~ dimension, var = "time_c")
h1_slopes_table <- summary(h1_slopes, infer = TRUE)
cat("\nPer-dimension linear slopes:\n")
print(h1_slopes_table)
h1_slope_diff <- summary(pairs(h1_slopes), infer = TRUE)
cat("\nRate comparison, Probability − Cost (preregistered H1b test):\n")
print(h1_slope_diff)
# both are quoted in the Results and both are compared in the complete-case
# sensitivity, so they are exported here, by the block that computes them.
dir.create("csv", showWarnings = FALSE)
write.csv(as.data.frame(h1_slopes_table),
          "csv/h1_model1_dimension_slopes.csv", row.names = FALSE)
write.csv(as.data.frame(h1_slope_diff),
          "csv/h1_model1_rate_comparison.csv", row.names = FALSE)

# --- 2a2) Descriptive occasion-level model (descriptive only; not reported) ---------
# The PRIMARY H1 Model 2 is the interval-level change
# model in 2a2-w below; this occasion-level model is retained to produce the
# descriptive absolute-score estimates (occasion means and
# probability − cost gaps) and the specification-sensitivity comparison for
# the across-session cost step (−0.44, p = .069 here vs −0.51, p = .005 in
# the interval model).
# score ~ occasion × dimension + (time_c9 | pid), occasion a 9-level factor
# (8 treatment assessments + 2-week follow-up), time_c9 the occasion index
# centered at t4_post (random part only: person-level linear tilt).
# Saturated in occasion means, so there is no trajectory functional form to
# misfit — the constant-interval-slope piecewise model inflated the follow-up
# step (+1.49/+1.35 "significant" vs raw +0.6 ns).
# Estimand families, all emmeans contrasts from this one model:
#   (i)   Probability − Cost gap at each occasion: pre-speech equivalence,
#         post-speech and follow-up gaps favoring cost (the follow-up is
#         anchored to the same session-4 speech, i.e., a post-type occasion);
#   (ii)  averaged in-session (pre→post) and across-session (post→next-pre)
#         steps per dimension, plus their C − L interval contrasts — the
#         preregistered interval decomposition without an equal-step assumption;
#   (iii) maintenance: follow-up − post-t4 step per dimension.
occ_levels <- c("t1_pre","t1_post","t2_pre","t2_post","t3_pre","t3_post",
                "t4_pre","t4_post","fu")
pcq_occ_long <- bind_rows(
  pcq_long |>
    transmute(participant_id, dimension, score,
              occasion = paste0("t", session, "_", phase), time_idx),
  map_dfr(c(Probability = "likelihood", Cost = "consequences"),
          function(dim) {
    tibble(participant_id = raw$participant_id,
           dimension = names(which(c(Probability = "likelihood",
                                     Cost = "consequences") == dim)),
           score = raw[[paste0("pcq_pre_", dim, "_p5_total")]],
           occasion = "fu", time_idx = 9L)
  }) |> filter(!is.na(score))
) |>
  mutate(occasion  = factor(occasion, levels = occ_levels),
         dimension = factor(dimension, levels = c("Probability","Cost")),
         time_c9   = time_idx - 8)
# Reference occasion = t4_post (final post-speech assessment): the intercept is
# the end-of-treatment level and each occasion dummy is the contrast vs t4_post.
# emmeans contrasts below are invariant to this choice.
contrasts(pcq_occ_long$occasion) <- contr.treatment(length(occ_levels),
                                                    base = which(occ_levels == "t4_post"))

h1_occ_fit <- lmer(
  score ~ occasion * dimension + (time_c9 | participant_id),
  data = pcq_occ_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)
cat(sprintf("\n--- H1 descriptive occasion-level model: saturated occasion × dimension (singular: %s; N obs = %d) ---\n",
            isSingular(h1_occ_fit), nrow(pcq_occ_long)))

# (i) Gap (Probability − Cost) at each of the nine occasions
h1_occ_em    <- emmeans(h1_occ_fit, ~ dimension | occasion)
h1_gap_table <- summary(pairs(h1_occ_em), infer = TRUE, adjust = "none")
cat("\nGap (Probability − Cost) at each occasion:\n")
print(h1_gap_table)
h1_occ_means <- summary(h1_occ_em)

# (ii)+(iii) Averaged interval steps, interval contrasts, and maintenance steps
h1_occ_full <- emmeans(h1_occ_fit, ~ occasion * dimension)
occ_grid <- as.data.frame(h1_occ_full)[, c("occasion", "dimension")]
ivec <- function(plus, minus, dim) {
  as.numeric(occ_grid$occasion %in% plus  & occ_grid$dimension == dim) / length(plus) -
  as.numeric(occ_grid$occasion %in% minus & occ_grid$dimension == dim) / length(minus)
}
posts   <- paste0("t", 1:4, "_post"); pres    <- paste0("t", 1:4, "_pre")
pres_nx <- paste0("t", 2:4, "_pre");  posts_p <- paste0("t", 1:3, "_post")
h1_occ_win_wts <- list(
  "in-session step, Probability"          = ivec(posts,   pres,    "Probability"),
  "in-session step, Cost"                = ivec(posts,   pres,    "Cost"),
  "across-session step, Probability"      = ivec(pres_nx, posts_p, "Probability"),
  "across-session step, Cost"            = ivec(pres_nx, posts_p, "Cost"),
  "in-session interval contrast (C − L)"   = ivec(posts,   pres,    "Cost") -
                                           ivec(posts,   pres,    "Probability"),
  "across-session interval contrast (C − L)" = ivec(pres_nx, posts_p, "Cost") -
                                             ivec(pres_nx, posts_p, "Probability"),
  "follow-up step, Probability"           = ivec("fu", "t4_post", "Probability"),
  "follow-up step, Cost"                 = ivec("fu", "t4_post", "Cost")
)
h1_interval_steps <- summary(contrast(h1_occ_full, h1_occ_win_wts),
                           infer = TRUE, adjust = "none")
cat("\nAveraged interval steps, interval contrasts (C − L), and maintenance steps:\n")
print(h1_interval_steps)

# --- 2a2-w) H1 Model 2 (PRIMARY): interval-level change model ---------------
# Each observation is one change score: pre→post within a session (in-session,
# up to 4 per participant), post→next-session pre (across-session, up to 3),
# and end-of-treatment→2-week follow-up (follow-up interval, 1). Modeling the
# change scores compares the subscales' RATES of change directly and is not
# affected by their different absolute response anchoring (2026-07-17
# decision; occasion-level absolute estimates are descriptive only).
#   delta ~ interval × subscale + (1 | pid)
# The participant intercept variance is ≈ 0 (singular fit) — consistent with
# the low change-score ICCs (see 2a4): interval-to-interval change is almost
# entirely within-person. The random intercept is retained for structure.
pcq_int_long <- local({
  rows <- list()
  for (dim in c(Probability = "likelihood", Cost = "consequences")) {
    nm <- names(which(c(Probability = "likelihood",
                        Cost = "consequences") == dim))
    for (s in 1:4) rows[[length(rows) + 1]] <- tibble(
      participant_id = raw$participant_id, subscale = nm,
      interval = "in-session", instance = s,
      delta = raw[[paste0("pcq_post_", dim, "_p", s, "_total")]] -
              raw[[paste0("pcq_pre_",  dim, "_p", s, "_total")]])
    for (s in 1:3) rows[[length(rows) + 1]] <- tibble(
      participant_id = raw$participant_id, subscale = nm,
      interval = "across-session", instance = s,
      delta = raw[[paste0("pcq_pre_",  dim, "_p", s + 1, "_total")]] -
              raw[[paste0("pcq_post_", dim, "_p", s, "_total")]])
    rows[[length(rows) + 1]] <- tibble(
      participant_id = raw$participant_id, subscale = nm,
      interval = "follow-up", instance = 1L,
      delta = raw[[paste0("pcq_pre_",  dim, "_p5_total")]] -
              raw[[paste0("pcq_post_", dim, "_p4_total")]])
  }
  bind_rows(rows) |>
    filter(!is.na(delta)) |>
    mutate(interval   = factor(interval, levels = c("in-session",
                                                "across-session", "follow-up")),
           subscale = factor(subscale,
                             levels = c("Probability", "Cost")))
})
h1_int_fit <- lmer(
  delta ~ interval * subscale + (1 | participant_id),
  data = pcq_int_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)
cat(sprintf("\n--- H1 Model 2 (PRIMARY): interval-level change model (singular: %s; N = %d change scores, %d participants) ---\n",
            isSingular(h1_int_fit), nrow(pcq_int_long),
            n_distinct(pcq_int_long$participant_id)))
print(broom.mixed::tidy(h1_int_fit, effects = "fixed", conf.int = TRUE),
      width = Inf)
h1_int_em <- emmeans(h1_int_fit, ~ subscale | interval)
h1_int_means <- summary(h1_int_em, infer = TRUE)
cat("\nMean step per interval × subscale:\n")
print(h1_int_means)
h1_int_contrasts <- summary(pairs(h1_int_em, reverse = TRUE), infer = TRUE,
                            adjust = "none")
cat("\nSubscale contrasts (Cost − Probability) per interval:\n")
print(h1_int_contrasts)

# these two tables ARE the Aim 1 numbers in the Results and Figure 1, and the
# contrasts are read again by the achieved-precision block. Previously they were
# written only by an earlier export script, which the driver did not run, so a clean
# checkout silently lost them. They are exported here, by the block that computes
# them, so this file alone reproduces every reported value.
dir.create("csv", showWarnings = FALSE)
write.csv(as.data.frame(h1_int_means),
          "csv/h1_model2_interval_means.csv", row.names = FALSE)
write.csv(as.data.frame(h1_int_contrasts),
          "csv/h1_model2_interval_subscale_contrasts.csv", row.names = FALSE)

# --- 2a4) Unconditional ICCs --------------------------------------------------
# Intercept-only models: proportion of variance between persons, for the raw
# PCQ scores (nine occasions), the treatment-phase change scores, and the H2
# repeated outcomes (pre-speech BSAM and PANAS-PA, t1–t4).
h1_icc <- function(df, label) {
  fit <- suppressMessages(lmer(y ~ 1 + (1 | participant_id), data = df,
                               REML = TRUE))
  v <- as.data.frame(VarCorr(fit))
  tibble(measure = label, icc = v$vcov[1] / sum(v$vcov),
         n_obs = nrow(df), n_pid = n_distinct(df$participant_id))
}
h1_icc_table <- bind_rows(
  h1_icc(pcq_occ_long |> filter(dimension == "Probability") |>
           transmute(participant_id, y = score), "PCQ-Probability scores"),
  h1_icc(pcq_occ_long |> filter(dimension == "Cost") |>
           transmute(participant_id, y = score), "PCQ-Cost scores"),
  h1_icc(pcq_int_long |> filter(interval == "in-session",
                                subscale == "Probability") |>
           transmute(participant_id, y = delta), "Probability in-session change"),
  h1_icc(pcq_int_long |> filter(interval == "in-session",
                                subscale == "Cost") |>
           transmute(participant_id, y = delta), "Cost in-session change"),
  h1_icc(pcq_int_long |> filter(interval == "across-session",
                                subscale == "Probability") |>
           transmute(participant_id, y = delta), "Probability across-session change"),
  h1_icc(pcq_int_long |> filter(interval == "across-session",
                                subscale == "Cost") |>
           transmute(participant_id, y = delta), "Cost across-session change"),
  h1_icc(map_dfr(1:4, function(s) tibble(
    participant_id = raw$participant_id,
    y = raw[[paste0("bsam_pre_speech_total_p", s)]])) |> filter(!is.na(y)),
    "Pre-speech BSAM (t1-t4)"),
  h1_icc(map_dfr(1:4, function(s) tibble(
    participant_id = raw$participant_id,
    y = raw[[paste0("panas_pre_total_p", s)]])) |> filter(!is.na(y)),
    "Pre-speech PANAS-PA (t1-t4)")
)
cat("\n--- 2a4) Unconditional ICCs ---\n")
print(h1_icc_table |> mutate(icc = round(icc, 3)), n = Inf)
# quoted in the Results, so exported by the block that computes them.
write.csv(as.data.frame(h1_icc_table), "csv/h1_unconditional_iccs.csv",
          row.names = FALSE)

# --- 2a3) Review checks (2026-07-16) -----------------------------------------
# (a) Baseline-SD-standardized sensitivity: probability and cost use different
# response anchors, so raw-point comparisons assume commensurate units. Refit
# both H1 models on score / baseline SD of the respective subscale and verify
# the slope comparison and interval pattern are unchanged in SD units.
pcq_long$score_z     <- pcq_long$score /
  sd_base[ifelse(pcq_long$dimension == "Probability", "Probability", "Cost")]
pcq_int_long$delta_z <- pcq_int_long$delta /
  sd_base[ifelse(pcq_int_long$subscale == "Probability", "Probability", "Cost")]
h1_traj_z_fit <- lmer(
  score_z ~ time_c * dimension + (time_c | participant_id),
  data = pcq_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)
h1_slopes_z <- summary(emtrends(h1_traj_z_fit, ~ dimension, var = "time_c"),
                       infer = TRUE)
h1_slope_diff_z <- summary(pairs(emtrends(h1_traj_z_fit, ~ dimension,
                                          var = "time_c")), infer = TRUE)
cat("\n(a) Standardized (baseline-SD units) Model 1 slopes and rate comparison:\n")
print(h1_slopes_z); print(h1_slope_diff_z)
h1_int_z_fit <- lmer(
  delta_z ~ interval * subscale + (1 | participant_id),
  data = pcq_int_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)
h1_int_z_means <- summary(emmeans(h1_int_z_fit, ~ subscale | interval),
                          infer = TRUE)
h1_int_z_contrasts <- summary(pairs(emmeans(h1_int_z_fit, ~ subscale | interval),
                                    reverse = TRUE), infer = TRUE,
                              adjust = "none")
cat("\nStandardized interval-model steps and subscale contrasts (SD units):\n")
print(h1_int_z_means)
print(h1_int_z_contrasts)

# (a2) Error-structure sensitivity: probability and cost come from the same
# person at the same occasion; add a random subscale-within-person intercept
# to absorb within-occasion residual correlation and check the time × subscale
# interaction is unchanged.
h1_traj_rsub_fit <- lmer(
  score ~ time_c * dimension + (time_c | participant_id) +
    (1 | participant_id:dimension),
  data = pcq_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)
cat(sprintf("\n(a2) Random subscale-intercept sensitivity (singular: %s):\n",
            isSingular(h1_traj_rsub_fit)))
print(broom.mixed::tidy(h1_traj_rsub_fit, effects = "fixed", conf.int = TRUE) |>
        dplyr::filter(term == "time_c:dimensionCost"), width = Inf)

# (b) Within-person SDs of the four H2 change scores: a within-person null can
# only be interpreted as dissociation if the predictor has comparable
# within-person variance. Report SD of participant-mean-centered deviations.
h1_wp_sd <- sapply(list(L_in = paste0("L_in_", 1:4), C_in = paste0("C_in_", 1:4),
                        L_ax = paste0("L_ax_", 1:3), C_ax = paste0("C_ax_", 1:3)),
                   function(cols) {
  long <- pcq_deltas |>
    select(participant_id, all_of(cols)) |>
    pivot_longer(-participant_id, values_to = "v") |>
    filter(!is.na(v))
  sd(long$v - ave(long$v, long$participant_id), na.rm = TRUE)
})
cat("\n(b) Within-person SDs of H2 change scores (deviation components):\n")
print(round(h1_wp_sd, 2))

# --- 2b) Descriptive in-session/across-session means per measure (not reported) -
# Each row is the population mean change for one (measure × interval) cell.
# Eight tests; BH-FDR within the eight tests.
make_intercept_only <- function(df, value_col) {
  d <- df |> filter(!is.na(.data[[value_col]]))
  fit <- tryCatch(
    lmer(as.formula(paste(value_col, "~ 1 + (1 | participant_id)")),
         data = d, REML = FALSE,
         control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
    error = function(e) NULL
  )
  if (is.null(fit) || isSingular(fit, tol = 1e-4)) {
    fit_ols <- lm(as.formula(paste(value_col, "~ 1")), data = d)
    s <- summary(fit_ols)$coefficients[1, ]
    ci <- confint(fit_ols)[1, ]
    tibble(estimate = s["Estimate"], std.error = s["Std. Error"],
           conf.low = ci[1], conf.high = ci[2], p.value = s["Pr(>|t|)"],
           n_obs = nrow(d))
  } else {
    s <- broom.mixed::tidy(fit, effects = "fixed", conf.int = TRUE)
    tibble(estimate = s$estimate[1], std.error = s$std.error[1],
           conf.low = s$conf.low[1], conf.high = s$conf.high[1],
           p.value = s$p.value[1], n_obs = nrow(d))
  }
}

# Build long-format frames per (measure × interval). PCQ uses pcq_deltas (negative
# = improvement); BSAM and PANAS-PA use affect_deltas with their original signs.
TS1_rows <- list(
  c("PCQ-Probability","In-session",     paste0("L_in_", 1:4),  "pcq_deltas"),
  c("PCQ-Probability","Across-session", paste0("L_ax_", 1:3),  "pcq_deltas"),
  c("PCQ-Cost",      "In-session",     paste0("C_in_", 1:4),  "pcq_deltas"),
  c("PCQ-Cost",      "Across-session", paste0("C_ax_", 1:3),  "pcq_deltas"),
  c("BSAM",          "In-session",     paste0("BSAM_in_", 1:4),"affect_deltas"),
  c("BSAM",          "Across-session", paste0("BSAM_ax_", 1:3),"affect_deltas"),
  c("PANAS-PA",       "In-session",     paste0("PAN_in_", 1:4), "affect_deltas"),
  c("PANAS-PA",       "Across-session", paste0("PAN_ax_", 1:3), "affect_deltas")
)

table_S1 <- map_dfr(TS1_rows, function(spec) {
  src <- get(spec[[length(spec)]])
  cols <- spec[3:(length(spec) - 1)]
  long <- src |>
    select(participant_id, all_of(cols)) |>
    pivot_longer(cols = -participant_id, names_to = "occasion", values_to = "y") |>
    filter(!is.na(y))
  m <- make_intercept_only(long, "y")
  tibble(measure = spec[1], interval = spec[2], !!!m)
}) |>
  mutate(p_FDR = p.adjust(p.value, method = "BH"))

cat("\n--- H1 (b) descriptive mean change per measure × interval (not reported) ---\n")
print(table_S1, width = Inf)

# (former 2c change-score dim × interval model removed 2026-07-17: it is the
# treatment-interval subset of the primary interval-level model in 2a2-w, up to
# the sign convention of pcq_deltas.)

# --- 2d) Figure 1 — PCQ trajectories ---------------------------------------
# Pre/post offsets around each session integer; t5_pre plotted at x = 5.
tp_labels <- c("t1_pre","t1_post","t2_pre","t2_post","t3_pre","t3_post",
               "t4_pre","t4_post","t5_pre")
long_pcq <- map_dfr(c("likelihood","consequences"), function(dim) {
  bind_rows(
    map_dfr(1:4, function(s) {
      pre  <- raw[[paste0("pcq_pre_",  dim, "_p", s, "_total")]]
      post <- raw[[paste0("pcq_post_", dim, "_p", s, "_total")]]
      bind_rows(
        tibble(participant_id = raw$participant_id, dimension = dim,
               timepoint = paste0("t", s, "_pre"),  score = pre),
        tibble(participant_id = raw$participant_id, dimension = dim,
               timepoint = paste0("t", s, "_post"), score = post)
      )
    }),
    tibble(participant_id = raw$participant_id, dimension = dim,
           timepoint = "t5_pre",
           score = raw[[paste0("pcq_pre_", dim, "_p5_total")]])
  )
})
x_pos <- function(tp) {
  if (tp == "t5_pre") return(5.0)
  s <- as.integer(sub("t([0-9]+)_.*", "\\1", tp))
  if (grepl("_pre$", tp)) s - 0.2 else s + 0.2
}
summ <- long_pcq |>
  filter(!is.na(score)) |>
  mutate(timepoint = factor(timepoint, levels = tp_labels),
         x = vapply(as.character(timepoint), x_pos, numeric(1)),
         dimension = factor(dimension, levels = c("consequences","likelihood"),
                            labels = c("PCQ-Cost","PCQ-Probability"))) |>
  group_by(dimension, timepoint, x) |>
  summarise(mean = mean(score, na.rm = TRUE),
            se   = sd(score, na.rm = TRUE) / sqrt(sum(!is.na(score))),
            .groups = "drop") |>
  mutate(session = ifelse(timepoint == "t5_pre", 5L,
                          as.integer(sub("t([0-9]+)_.*", "\\1",
                                         as.character(timepoint)))),
         phase = ifelse(grepl("_pre$", as.character(timepoint)), "pre", "post"))

within_seg <- summ |>
  filter(timepoint != "t5_pre") |>
  pivot_wider(id_cols = c(dimension, session),
              names_from = phase, values_from = c(x, mean)) |>
  rename(x_start = x_pre, x_end = x_post,
         y_start = mean_pre, y_end = mean_post)
between_seg <- map_dfr(1:4, function(t)
    tibble(session_from = t, session_to = ifelse(t == 4, 5L, t + 1L))) |>
  rowwise() |>
  mutate(
    tp_from = paste0("t", session_from, "_post"),
    tp_to   = if (session_to == 5) "t5_pre" else paste0("t", session_to, "_pre")
  ) |>
  ungroup() |>
  crossing(dimension = unique(summ$dimension)) |>
  left_join(summ |> select(dimension, timepoint, x, mean),
            by = c("dimension", "tp_from" = "timepoint")) |>
  rename(x_start = x, y_start = mean) |>
  left_join(summ |> select(dimension, timepoint, x, mean),
            by = c("dimension", "tp_to" = "timepoint")) |>
  rename(x_end = x, y_end = mean)

## Drawing (APA style). Display only: summ, within_seg and between_seg
## above are unchanged, so the plotted means and SEs are exactly as before.
##   * no title or subtitle in the image; the caption carries the title
##   * subscale = color AND point shape (Okabe-Ito vermillion and blue, which
##     stay distinct under color-vision deficiency and in grayscale)
##   * in-session segments solid and heavier; across-session segments (post-
##     speech to the next assessment, the last one being the follow-up
##     interval) long-dashed and lighter. No dotted lines anywhere.
##   * a pale gray band, not a dashed rule, sets off the 2-week follow-up
##   * the two subscales are nudged 0.035 apart on x so that coinciding means
##     and error bars (Pre t2, Pre t4) stay readable
##   * sized for the printed page: 6.5 in wide, 300 dpi
col_vals   <- c("PCQ-Probability" = "#D55E00", "PCQ-Cost" = "#0072B2")
shape_vals <- c("PCQ-Probability" = 16, "PCQ-Cost" = 17)
seg_lab    <- c(within  = "In-session (pre to post)",
                between = "Across-session (post to next assessment)")
fig1_dx <- function(dim) c("PCQ-Probability" = -0.035, "PCQ-Cost" = 0.035)[as.character(dim)]
fig1_pts <- summ |> mutate(x = x + fig1_dx(dimension))
fig1_in  <- within_seg |>
  mutate(x_start = x_start + fig1_dx(dimension), x_end = x_end + fig1_dx(dimension))
fig1_ax  <- between_seg |>
  mutate(x_start = x_start + fig1_dx(dimension), x_end = x_end + fig1_dx(dimension))
g_fig1 <- ggplot() +
  annotate("rect", xmin = 4.62, xmax = Inf, ymin = -Inf, ymax = Inf,
           fill = "grey94", colour = NA) +
  geom_segment(data = fig1_ax,
               aes(x = x_start, xend = x_end, y = y_start, yend = y_end,
                   colour = dimension, linetype = seg_lab[["between"]],
                   linewidth = seg_lab[["between"]])) +
  geom_segment(data = fig1_in,
               aes(x = x_start, xend = x_end, y = y_start, yend = y_end,
                   colour = dimension, linetype = seg_lab[["within"]],
                   linewidth = seg_lab[["within"]])) +
  geom_errorbar(data = fig1_pts,
                aes(x = x, ymin = mean - se, ymax = mean + se, colour = dimension),
                width = 0.07, linewidth = 0.45, show.legend = FALSE) +
  geom_point(data = fig1_pts,
             aes(x = x, y = mean, colour = dimension, shape = dimension),
             size = 2.0) +
  # Tick at every pre-/post-speech assessment plus the 2-week follow-up.
  scale_x_continuous(
    breaks = c(0.8, 1.2, 1.8, 2.2, 2.8, 3.2, 3.8, 4.2, 5.0),
    labels = c("Pre\nt1", "Post\nt1",
               "Pre\nt2", "Post\nt2",
               "Pre\nt3", "Post\nt3",
               "Pre\nt4", "Post\nt4",
               "2-week\nfollow-up"),
    limits = c(0.55, 5.30), expand = c(0, 0)
  ) +
  scale_y_continuous(breaks = seq(18, 28, 1)) +
  scale_colour_manual(values = col_vals, breaks = names(col_vals), name = "Subscale") +
  scale_shape_manual(values = shape_vals, breaks = names(col_vals), name = "Subscale") +
  scale_linetype_manual(values = setNames(c("solid", "52"), seg_lab),
                        breaks = unname(seg_lab), name = "Interval") +
  scale_linewidth_manual(values = setNames(c(0.85, 0.5), seg_lab),
                         breaks = unname(seg_lab), name = "Interval") +
  guides(colour   = guide_legend(order = 1,
                                 override.aes = list(linetype = "solid", linewidth = 0.6)),
         shape    = guide_legend(order = 1),
         linetype = guide_legend(order = 2, override.aes = list(colour = "grey20")),
         linewidth = guide_legend(order = 2)) +
  labs(x = "Assessment", y = "Mean PCQ subscale score (±1 SE)") +
  theme_classic(base_size = 9, base_family = "sans") +
  theme(legend.position = "top", legend.box = "vertical",
        legend.box.just = "left", legend.justification = "left",
        legend.spacing.y = unit(0, "pt"), legend.margin = margin(0, 0, 0, 0),
        legend.key.width = unit(26, "pt"), legend.key.height = unit(10, "pt"),
        legend.title = element_text(size = 8.5), legend.text = element_text(size = 8.5),
        axis.text = element_text(size = 8, colour = "black"),
        axis.text.x = element_text(lineheight = 0.9),
        axis.title = element_text(size = 9),
        axis.line = element_line(linewidth = 0.4), axis.ticks = element_line(linewidth = 0.4),
        plot.margin = margin(4, 8, 4, 4))

## 300 dpi with the resolution tag written into the PNG: ragg does that when
## it is installed (ggsave then uses it); otherwise ask png() for cairo, since
## the default quartz device on macOS omits the tag.
fig1_dev <- if (!requireNamespace("ragg", quietly = TRUE) && isTRUE(capabilities("cairo")))
  list(type = "cairo") else list()
do.call(ggsave, c(list(filename = file.path(FIG_DIR, "figure1_pcq_trajectories.png"),
                       plot = g_fig1, width = 6.5, height = 3.9, units = "in",
                       dpi = 300, bg = "white"), fig1_dev))
cat(sprintf("\nFigure 1 written to %s\n",
            file.path(FIG_DIR, "figure1_pcq_trajectories.png")))

# ===========================================================================
# Section 3. H2 — Hybrid forward and reciprocal predictions of next-session state
# ===========================================================================
# All H2 models share a long-format transitions frame: one row per pid ×
# transition t ∈ {1,2,3}.
#   y_next        = next-session pre-X value at session t+1
#   focal change preds at session t entered as within (mean-centered) + between
#       (participant mean), with AR control on the same-family pre score at t,
#       plus z-scored session-1 baselines of the focal predictor family as
#       level-2 covariates (between-person effects net of initial severity).

# Build transitions long-format frame
trans_long <- map_dfr(1:3, function(t) {
  tibble(
    participant_id = raw$participant_id,
    transition   = t,
    # Outcomes at t+1
    bsam_next    = raw[[paste0("bsam_pre_speech_total_p", t + 1)]],
    panas_next   = raw[[paste0("panas_pre_total_p",       t + 1)]],
    pre_L_next   = raw[[paste0("pcq_pre_likelihood_p",    t + 1, "_total")]],
    pre_C_next   = raw[[paste0("pcq_pre_consequences_p",  t + 1, "_total")]],
    # AR predictors at t
    bsam_at_t    = raw[[paste0("bsam_pre_speech_total_p", t)]],
    panas_at_t   = raw[[paste0("panas_pre_total_p",       t)]],
    pre_L_at_t   = raw[[paste0("pcq_pre_likelihood_p",    t, "_total")]],
    pre_C_at_t   = raw[[paste0("pcq_pre_consequences_p",  t, "_total")]],
    # Focal change predictors at session t
    L_in    = pcq_deltas[[paste0("L_in_", t)]],
    C_in    = pcq_deltas[[paste0("C_in_", t)]],
    L_ax    = pcq_deltas[[paste0("L_ax_", t)]],
    C_ax    = pcq_deltas[[paste0("C_ax_", t)]],
    BSAM_in = affect_deltas[[paste0("BSAM_in_", t)]],
    BSAM_ax = affect_deltas[[paste0("BSAM_ax_", t)]],
    PAN_in  = affect_deltas[[paste0("PAN_in_",  t)]],
    PAN_ax  = affect_deltas[[paste0("PAN_ax_",  t)]]
  )
})

# Hybrid (Curran & Bauer) decomposition: for each focal predictor v, create
# v_mean = participant mean across transitions; v_dev = v − v_mean.
hybrid_decompose <- function(df, vars) {
  for (v in vars) {
    grp <- ave(df[[v]], df$participant_id,
               FUN = function(z) ifelse(is.nan(mean(z, na.rm = TRUE)),
                                        NA_real_, mean(z, na.rm = TRUE)))
    df[[paste0(v, "_mean")]] <- grp
    df[[paste0(v, "_dev")]]  <- df[[v]] - grp
  }
  df
}
focal_pcq    <- c("L_in","C_in","L_ax","C_ax")
focal_affect <- c("BSAM_in","BSAM_ax","PAN_in","PAN_ax")
trans_long <- hybrid_decompose(trans_long,
                               c(focal_pcq, focal_affect,
                                 "bsam_at_t","panas_at_t",
                                 "pre_L_at_t","pre_C_at_t"))
trans_long$transition <- factor(trans_long$transition, levels = 1:3)

# Baseline (session-1 pre-speech) levels of each predictor family, z-scored.
# The four hybrid models include the two baselines of their focal predictor
# family (not the outcome family) as level-2 covariates, so between-person
# change effects are estimated net of initial severity (higher-baseline
# participants have more room to change).
baseline_covs <- raw |>
  transmute(
    participant_id,
    base_L    = as.numeric(scale(pcq_pre_likelihood_p1_total)),
    base_C    = as.numeric(scale(pcq_pre_consequences_p1_total)),
    base_BSAM = as.numeric(scale(bsam_pre_speech_total_p1)),
    base_PAN  = as.numeric(scale(panas_pre_total_p1))
  )
trans_long <- left_join(trans_long, baseline_covs, by = "participant_id")
covars_pcq    <- c("base_L", "base_C")
covars_affect <- c("base_BSAM", "base_PAN")

# --- 3.0) Undecomposed lagged model (superseded by the Section 6 nested build) ------------------------------
# Raw (undecomposed) interval-level PCQ change predictors of next-session
# pre-speech BSAM, with same-family autoregressive control, transition fixed
# effects, and a participant random intercept. No longer reported; an earlier
# version quoted it in the H2 Results (standardized β: L_in = 0.150,
# C_in = 0.147, L_ax = 0.200, C_ax = 0.179; all p < .001).
h2_undec_d <- trans_long |>
  drop_na(bsam_next, L_in, C_in, L_ax, C_ax, bsam_at_t)
h2_undec_fit <- lmer(
  bsam_next ~ L_in + C_in + L_ax + C_ax + bsam_at_t + transition +
    (1 | participant_id),
  data = h2_undec_d, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)
h2_undec_table <- broom.mixed::tidy(h2_undec_fit, effects = "fixed",
                                    conf.int = TRUE)
h2_undec_table$std_beta <- vapply(seq_len(nrow(h2_undec_table)), function(i) {
  v <- h2_undec_table$term[i]
  if (!v %in% names(h2_undec_d)) return(NA_real_)
  h2_undec_table$estimate[i] * sd(h2_undec_d[[v]], na.rm = TRUE) /
    sd(h2_undec_d$bsam_next, na.rm = TRUE)
}, numeric(1))
cat("\n--- H2 (step 1) Undecomposed lagged model: next-session pre-speech BSAM ---\n")
print(h2_undec_table, width = Inf)
cat(sprintf("N = %d transitions, %d participants\n",
            nrow(h2_undec_d), n_distinct(h2_undec_d$participant_id)))

# Helper: fit one hybrid forward/reciprocal model and return tidy table with
# BH-FDR-corrected p values for the focal eight predictors + standardized β.
# covars: level-2 covariates (z-scored session-1 baselines of the focal
# predictor family in the main models) appended to the fixed part; they are
# adjustments, not tests, so they stay outside the focal BH-FDR family
# (coefficients reported, p_FDR left NA).
fit_hybrid <- function(outcome, focal, ar_stem, label, covars = character(0)) {
  cols <- c(outcome,
            paste0(focal, "_dev"), paste0(focal, "_mean"),
            paste0(ar_stem, "_dev"), paste0(ar_stem, "_mean"), covars)
  d <- trans_long |> drop_na(any_of(cols))
  fm <- as.formula(paste0(
    outcome, " ~ ",
    paste(paste0(focal, "_dev"), collapse = " + "), " + ",
    paste(paste0(focal, "_mean"), collapse = " + "), " + ",
    ar_stem, "_dev + ", ar_stem, "_mean",
    if (length(covars)) paste0(" + ", paste(covars, collapse = " + ")) else "",
    " + transition + (1 | participant_id)"
  ))
  fit <- lmer(fm, data = d, REML = FALSE,
              control = lmerControl(optimizer = "bobyqa",
                                    optCtrl = list(maxfun = 1e5)))
  td <- broom.mixed::tidy(fit, effects = "fixed", conf.int = TRUE)
  focal_terms <- c(paste0(focal, "_dev"), paste0(focal, "_mean"))
  td$is_focal <- td$term %in% focal_terms
  td$p_FDR <- NA_real_
  td$p_FDR[td$is_focal] <- p.adjust(td$p.value[td$is_focal], method = "BH")
  mf <- model.frame(fit); ysd <- sd(model.response(mf), na.rm = TRUE)
  td$std_beta <- NA_real_
  for (i in seq_len(nrow(td))) {
    if (!(td$term[i] %in% c(focal_terms, paste0(ar_stem, "_dev"),
                            paste0(ar_stem, "_mean"), covars))) next
    pred_sd <- sd(d[[td$term[i]]], na.rm = TRUE)
    if (!is.na(pred_sd) && pred_sd > 0)
      td$std_beta[i] <- td$estimate[i] * pred_sd / ysd
  }
  td$model <- label
  td$n_rows <- nrow(d); td$n_pid <- n_distinct(d$participant_id)
  td
}

# --- 3a) H2a: forward prediction of next-session pre-BSAM (superseded by the Section 13 model of main-text Table 1; not reported) ---------
table_1_h2a <- fit_hybrid("bsam_next",  focal_pcq,    "bsam_at_t",  "H2a BSAM forward",
                          covars = covars_pcq)
cat("\n--- H2a forward: next-session pre-BSAM (superseded by the Section 13 model of main-text Table 1; not reported) ---\n")
print(table_1_h2a |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

# --- 3b) Forward PANAS-PA (superseded by the four-construct RI-CLPM; not reported) -----------------------------------------
table_S_PANAS <- fit_hybrid("panas_next", focal_pcq,   "panas_at_t","Forward PANAS-PA",
                            covars = covars_pcq)
cat("\n--- Forward PANAS-PA (superseded by the four-construct RI-CLPM; not reported) ---\n")
print(table_S_PANAS |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

# --- 3c) Reciprocal: affect change → next pre-PCQ-L (REMOVED from the paper; formerly supplement S4.3) ---------------
table_S3 <- fit_hybrid("pre_L_next", focal_affect, "pre_L_at_t", "Reciprocal → pre-L",
                       covars = covars_affect)
cat("\n--- Reciprocal next pre-PCQ-Probability (REMOVED from the paper; formerly supplement S4.3) ---\n")
print(table_S3 |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

# --- 3d) Reciprocal: affect change → next pre-PCQ-C (REMOVED from the paper; formerly supplement S4.3) --------------
table_S4 <- fit_hybrid("pre_C_next", focal_affect, "pre_C_at_t", "Reciprocal → pre-C",
                       covars = covars_affect)
cat("\n--- Reciprocal next pre-PCQ-Cost (REMOVED from the paper; formerly supplement S4.3) ---\n")
print(table_S4 |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

# --- 3e) Approximate fixed-effect diagnostics (not reported) ---------------------
h2_diagnostics <- function(label, td, outcome) {
  ar_stem <- sub("Reciprocal → pre-(L|C)", "pre_\\1_at_t", label)
  if (grepl("BSAM forward", label))   { ar_stem <- "bsam_at_t";  focal <- focal_pcq;    covars <- covars_pcq }
  else if (grepl("PANAS-PA", label))    { ar_stem <- "panas_at_t"; focal <- focal_pcq;    covars <- covars_pcq }
  else if (grepl("pre-L", label))      { ar_stem <- "pre_L_at_t"; focal <- focal_affect; covars <- covars_affect }
  else                                 { ar_stem <- "pre_C_at_t"; focal <- focal_affect; covars <- covars_affect }
  cols <- c(outcome, paste0(focal, "_dev"), paste0(focal, "_mean"),
            paste0(ar_stem, "_dev"), paste0(ar_stem, "_mean"), covars)
  d <- trans_long |> drop_na(any_of(cols))
  fit_lm <- lm(as.formula(paste0(outcome, " ~ ",
                                  paste(cols[-1], collapse = " + "))), data = d)
  vifs <- car::vif(fit_lm)
  focal_terms <- c(paste0(focal, "_dev"), paste0(focal, "_mean"))
  r <- residuals(fit_lm); f <- fitted(fit_lm)
  tibble(model = label,
         max_VIF = max(vifs),
         max_focal_VIF = max(vifs[names(vifs) %in% focal_terms]),
         resid_skew = (function(x) mean((x-mean(x))^3)/sd(x)^3)(r),
         cor_abs_resid_fit = cor(abs(r), f),
         max_cooks_D = max(cooks.distance(fit_lm)),
         R2 = summary(fit_lm)$r.squared)
}
table_S6 <- bind_rows(
  h2_diagnostics("H2a BSAM forward",     table_1_h2a,  "bsam_next"),
  h2_diagnostics("Forward PANAS-PA",      table_S_PANAS,"panas_next"),
  h2_diagnostics("Reciprocal → pre-L",   table_S3,     "pre_L_next"),
  h2_diagnostics("Reciprocal → pre-C",   table_S4,     "pre_C_next")
)
cat("\n--- Approximate H2 fixed-effect diagnostics (not reported) ---\n")
print(table_S6, width = Inf)

# ===========================================================================
# Section 4. H3 — Longitudinal MLMs of clinical outcomes
# ===========================================================================

# Helper: build long-format outcome × time data, joined with person_means.
build_outcome_long <- function(outcome_name, timepoints) {
  cols <- paste0(outcome_name, "_", timepoints)
  clinical |>
    select(participant_id, all_of(cols)) |>
    pivot_longer(-participant_id, names_to = "time_f", values_to = "y") |>
    mutate(time_f = sub(paste0("^", outcome_name, "_"), "", time_f)) |>
    filter(!is.na(y)) |>
    inner_join(person_means, by = "participant_id")
}

# --- 4a0) Unconditional ICCs for the clinical outcomes -----------------------
# Reported in supplement S5. Previously they also opened the Aim 3 Results; the
# main text no longer carries them. Intercept-only models on every available observation of each outcome,
# over the same occasions the H3 models use. No person_means join here: the
# unconditional model has no appraisal predictors, so restricting to
# participants with complete appraisal data would understate the sample.
h3_outcome_occasions <- list(bfoes = c("t1","t4","t5","t6","t7"),
                             psas  = c("t1","t4","t5","t6","t7"),
                             lsas  = c("t1","t4","t5","t7"),
                             oasis = c("t1","t4","t5","t7"))
h3_icc_table <- bind_rows(Map(function(nm, tps) {
  h1_icc(clinical |>
           select(participant_id, all_of(paste0(nm, "_", tps))) |>
           pivot_longer(-participant_id, values_to = "y") |>
           filter(!is.na(y)) |>
           select(participant_id, y),
         c(bfoes = "BFOES", psas = "PSAS", lsas = "LSAS-SR", oasis = "OASIS")[[nm]])
}, names(h3_outcome_occasions), h3_outcome_occasions))
cat("\n--- 4a0) Unconditional ICCs, H3 clinical outcomes ---\n")
print(h3_icc_table |> mutate(icc = round(icc, 3)), n = Inf)

# Helper: fit one H3 longitudinal model and return tidy + FDR + std β.
#
# As stated in the manuscript Method, a random slope for time was attempted
# but yielded a singular fit for every primary outcome; we therefore retain a
# random-intercept-only specification. The code below documents that attempt
# for reproducibility: we first try (time_f | participant_id); if lme4 reports a
# singular fit (or the optimizer fails to converge), we fall back to
# (1 | participant_id). The fallback path is the one used to produce all
# reported values.
fit_h3 <- function(outcome_name, timepoints, extra_preds = character(0)) {
  d <- build_outcome_long(outcome_name, timepoints) |>
    drop_na(y, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean,
            all_of(extra_preds))
  d$time_f <- factor(d$time_f, levels = timepoints)
  d$time_f <- relevel(d$time_f, ref = "t1")
  preds <- c("L_in_mean","C_in_mean","L_ax_mean","C_ax_mean", extra_preds)
  # Condition is NOT in the reported model (the three active arms are pooled);
  # Section 9 refits every model with condition crossed with the predictors.
  fixed_part <- paste0("y ~ time_f * (", paste(preds, collapse = " + "), ")")
  # Attempt random slope for time:
  fm_rs <- as.formula(paste0(fixed_part, " + (time_f | participant_id)"))
  fit_rs <- tryCatch(
    lmer(fm_rs, data = d, REML = FALSE,
         control = lmerControl(optimizer = "bobyqa",
                               optCtrl = list(maxfun = 1e5))),
    error = function(e) NULL)
  if (!is.null(fit_rs) && !lme4::isSingular(fit_rs, tol = 1e-4)) {
    cat(sprintf("  fit_h3(%s): random-slope (time_f | participant) accepted.\n",
                outcome_name))
    fit <- fit_rs
  } else {
    cat(sprintf("  fit_h3(%s): random slope singular; falling back to (1 | participant).\n",
                outcome_name))
    fm <- as.formula(paste0(fixed_part, " + (1 | participant_id)"))
    fit <- lmer(fm, data = d, REML = FALSE,
                control = lmerControl(optimizer = "bobyqa",
                                      optCtrl = list(maxfun = 1e5)))
  }
  td <- broom.mixed::tidy(fit, effects = "fixed", conf.int = TRUE) |>
    mutate(outcome = outcome_name)
  focal_pat <- paste0("^time_ft.*:(", paste(preds, collapse = "|"), ")$")
  td$is_focal <- grepl(focal_pat, td$term)
  td$p_FDR <- NA_real_
  td$p_FDR[td$is_focal] <- p.adjust(td$p.value[td$is_focal], method = "BH")
  mf <- model.frame(fit); ysd <- sd(model.response(mf), na.rm = TRUE)
  td$std_beta <- NA_real_
  for (i in seq_len(nrow(td))) {
    if (!td$is_focal[i]) next
    mech <- sub("^time_ft[0-9]+:", "", td$term[i])
    if (mech %in% names(d) && is.numeric(d[[mech]])) {
      # Person-level predictor SD (see pred_sd_person above), falling back to
      # the analysis frame only for a predictor not covered by that vector.
      xsd <- if (mech %in% names(pred_sd_person)) pred_sd_person[[mech]]
             else sd(d[[mech]], na.rm = TRUE)
      if (!is.na(xsd) && xsd > 0 && ysd > 0)
        td$std_beta[i] <- td$estimate[i] * xsd / ysd
    }
  }
  list(td = td, fit = fit, d = d,
       n_rows = nrow(d), n_pid = n_distinct(d$participant_id))
}

# --- 4a) Main four outcomes (Table 2 main) ----------------------------------
h3_bfoes  <- fit_h3("bfoes",  c("t1","t4","t5","t6","t7"))
h3_psas   <- fit_h3("psas",   c("t1","t4","t5","t6","t7"))
h3_lsas   <- fit_h3("lsas",   c("t1","t4","t5","t7"))
h3_oasis  <- fit_h3("oasis",  c("t1","t4","t5","t7"))

table_2 <- bind_rows(h3_bfoes$td, h3_psas$td, h3_lsas$td, h3_oasis$td) |>
  filter(is_focal) |>
  mutate(time = sub(":.*", "", sub("^time_f", "", term)),
         mech = sub("^time_ft[0-9]+:", "", term)) |>
  arrange(outcome, time, mech) |>
  select(outcome, time, mech, estimate, std.error,
         conf.low, conf.high, p.value, p_FDR, std_beta)
cat("\n--- H3 main: Table 2 — primary clinical outcomes ---\n")
print(table_2, n = Inf, width = Inf)

# Written here rather than by a separate export script, so that main-text
# Table 2, supplement Table S9 and the achieved-precision block all read a file
# this run produced. Its std_beta column is the standardization defined by
# pred_sd_person above, and rounding it to two decimals gives main-text Table 2.
dir.create("csv", showWarnings = FALSE)
write.csv(table_2, "csv/table2_h3_primary_outcomes.csv", row.names = FALSE)

# --- 4a2) General dominance of the appraisal predictor bundles (Table S12) ----
# Exploratory. For each outcome, marginal R2 (Nakagawa & Schielzeth, 2013) is
# computed for every subset of the predictor bundles, a bundle being one
# person-level predictor together with its time interactions, with time retained
# in every model; the general dominance of a bundle is its average incremental
# contribution to marginal R2 across all subsets (Azen & Budescu, 2003), and the
# focal share is that value as a proportion of the bundles' summed contributions.
# Two analyses per outcome: the four interval-by-subscale bundles of Table 2,
# and the two subscales entered as nondecomposed total change (the in-session
# plus the across-session person mean).
r2_marginal <- function(fit) {
  vf <- var(as.vector(model.matrix(fit) %*% fixef(fit)))
  vr <- sum(as.numeric(VarCorr(fit))) + sigma(fit)^2
  vf / (vf + vr)
}
h3_dominance <- function(outcome_name, timepoints, preds, label) {
  d <- build_outcome_long(outcome_name, timepoints) |>
    drop_na(y, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean) |>
    mutate(L_tot_mean = L_in_mean + L_ax_mean, C_tot_mean = C_in_mean + C_ax_mean)
  d$time_f <- relevel(factor(d$time_f, levels = timepoints), ref = "t1")
  key <- function(x) if (length(x)) paste(sort(x), collapse = ",") else "(none)"
  subsets <- unlist(lapply(0:length(preds), function(k)
    combn(preds, k, simplify = FALSE)), recursive = FALSE)
  r2 <- setNames(vapply(subsets, function(x) {
    f <- paste0("y ~ time_f", if (length(x)) paste0(" * (", paste(x, collapse = " + "), ")") else "",
                " + (1 | participant_id)")
    r2_marginal(lmer(as.formula(f), data = d, REML = FALSE,
                     control = lmerControl(optimizer = "bobyqa",
                                           optCtrl = list(maxfun = 1e5))))
  }, numeric(1)), vapply(subsets, key, character(1)))
  gd <- vapply(preds, function(p_) {
    others <- setdiff(preds, p_)
    mean(unlist(lapply(0:length(others), function(k)
      vapply(combn(others, k, simplify = FALSE), function(x)
        r2[[key(c(x, p_))]] - r2[[key(x)]], numeric(1)))))
  }, numeric(1))
  PL <- c(L_in_mean = "Probability in-session", L_ax_mean = "Probability across-session",
          C_in_mean = "Cost in-session", C_ax_mean = "Cost across-session",
          L_tot_mean = "Probability", C_tot_mean = "Cost")
  tibble(outcome = outcome_name, analysis = label, predictor = PL[preds],
         general_dominance = gd, focal_share = gd / sum(gd)) |>
    arrange(desc(general_dominance))
}
table_S10_h3 <- bind_rows(lapply(names(h3_outcome_occasions), function(o) bind_rows(
  h3_dominance(o, h3_outcome_occasions[[o]],
               c("L_in_mean", "L_ax_mean", "C_in_mean", "C_ax_mean"), "interval by dimension"),
  h3_dominance(o, h3_outcome_occasions[[o]],
               c("L_tot_mean", "C_tot_mean"), "non-decomposed total change"))))
cat("\n--- H3 general dominance of the predictor bundles (supplement Table S12) ---\n")
print(as.data.frame(table_S10_h3 |>
        mutate(general_dominance = round(general_dominance, 4),
               focal_share = sprintf("%.1f%%", 100 * focal_share))), row.names = FALSE)
tot_share <- table_S10_h3 |> filter(analysis == "non-decomposed total change",
                                    predictor == "Probability")
cat(sprintf("Probability's share of the two-bundle contribution ranges from %.0f%% to %.0f%% across outcomes\n",
            100 * min(tot_share$focal_share), 100 * max(tot_share$focal_share)))
write.csv(table_S10_h3, "csv/table_S12_h3_dominance.csv", row.names = FALSE)

# --- 4b) BFOES subscales (supplement S5, Table S10) ------------------------------------
# The preregistration specified that the fear-of-evaluation effects would also be
# analyzed for the three BFOES subscales: fear of negative evaluation (FNE), fear
# of positive evaluation (FPE) and fear of inter-valent evaluation (IVFE). They are
# fitted here with exactly the specification used for the total score in block 4a,
# the same occasions, the same four person-level appraisal predictors, the same
# random-intercept structure and the same Benjamini-Hochberg correction within
# outcome, and are reported in supplement Table S10.
#
# Cleanup: the BCSS self-positive/self-negative and FBCA outcomes are dropped
# (irrelevant for this manuscript), as is the BFOES BSAM-adjusted sensitivity
# (within/between-person decomposition of state anxiety as a covariate for trait
# clinical outcomes is not the right person-level specification).
h3_fne    <- fit_h3("bfoes_fne",  c("t1","t4","t5","t6","t7"))
h3_fpe    <- fit_h3("bfoes_fpe",  c("t1","t4","t5","t6","t7"))
h3_ivfe   <- fit_h3("bfoes_ivfe", c("t1","t4","t5","t6","t7"))

table_S2 <- bind_rows(h3_fne$td, h3_fpe$td, h3_ivfe$td) |>
  filter(is_focal) |>
  mutate(time = sub(":.*", "", sub("^time_f", "", term)),
         mech = sub("^time_ft[0-9]+:", "", term)) |>
  arrange(outcome, time, mech) |>
  select(outcome, time, mech, estimate, std.error,
         conf.low, conf.high, p.value, p_FDR, std_beta)
cat("\n--- H3 BFOES subscale outcomes (preregistered; supplement Table S10) ---\n")
print(table_S2, n = Inf, width = Inf)
write.csv(table_S2, "csv/table_S10_bfoes_subscales.csv", row.names = FALSE)
lik_sub <- table_S2[grepl("^L_", table_S2$mech), ]
cst_sub <- table_S2[grepl("^C_", table_S2$mech), ]
cat(sprintf("Probability interactions surviving BH within subscale: %d of %d; cost: %d of %d\n",
            sum(lik_sub$p_FDR < .05), nrow(lik_sub),
            sum(cst_sub$p_FDR < .05), nrow(cst_sub)))
for (o in unique(table_S2$outcome)) {
  z <- table_S2[table_S2$outcome == o & grepl("^L_", table_S2$mech), ]
  cat(sprintf("  %-11s probability cells surviving BH: %d of %d (beta %.2f to %.2f)\n",
              o, sum(z$p_FDR < .05), nrow(z), min(z$std_beta), max(z$std_beta)))
}

# --- 4d) Per-outcome timepoint sample sizes (superseded by supplement Table S3) ----------------------
table_S_N <- tibble(
  outcome = c("BFOES","PSAS","LSAS","OASIS"),
  t1 = c(sum(!is.na(clinical$bfoes_t1)),
         sum(!is.na(clinical$psas_t1)),
         sum(!is.na(clinical$lsas_t1)),
         sum(!is.na(clinical$oasis_t1))),
  t4 = c(sum(!is.na(clinical$bfoes_t4)),
         sum(!is.na(clinical$psas_t4)),
         sum(!is.na(clinical$lsas_t4)),
         sum(!is.na(clinical$oasis_t4))),
  t5 = c(sum(!is.na(clinical$bfoes_t5)),
         sum(!is.na(clinical$psas_t5)),
         sum(!is.na(clinical$lsas_t5)),
         sum(!is.na(clinical$oasis_t5))),
  t6 = c(sum(!is.na(clinical$bfoes_t6)),
         sum(!is.na(clinical$psas_t6)), NA_integer_, NA_integer_),
  t7 = c(sum(!is.na(clinical$bfoes_t7)),
         sum(!is.na(clinical$psas_t7)),
         sum(!is.na(clinical$lsas_t7)),
         sum(!is.na(clinical$oasis_t7)))
)
cat("\n--- Per-outcome timepoint Ns (superseded by supplement Table S3) ---\n")
print(table_S_N)

# ===========================================================================
# Section 5. Cross-dimension PCQ lag (exploratory; not reported)
# ===========================================================================
# Four models, each with same-interval same-dimension control:
#   1a) Cost in-session  → next Probability across-session  |  Probability in-session
#   1b) Probability in-session → next Cost across-session    |  Cost in-session
#   2a) Cost across-session → next Probability in-session   |  Probability across-session
#   2b) Probability across-session → next Cost in-session   |  Cost across-session
# Each focal cross-dim predictor enters as within (mean-centered deviation) +
# between (participant mean). The same-dim control enters identically. BH-FDR
# is applied within the two focal cross-dim predictors per model.

build_xl_wsc_to_bsc <- function(target, other) {
  # target: predicted dimension; predict across-session change at transition t
  # other:  source dimension; predictor is in-session change at session t
  # control: same-interval in-session change of the target dimension at session t
  T_in <- paste0(toupper(target), "_in_", 1:4)
  T_ax <- paste0(toupper(target), "_ax_", 1:3)
  O_in <- paste0(toupper(other),  "_in_", 1:4)
  rows <- map_dfr(1:3, function(t) {
    tibble(participant_id = pcq_deltas$participant_id,
           transition   = t,
           y_ax         = pcq_deltas[[T_ax[t]]],
           x_in_O       = pcq_deltas[[O_in[t]]],
           x_in_T       = pcq_deltas[[T_in[t]]])
  })
  rows |>
    group_by(participant_id) |>
    mutate(O_mean = mean(x_in_O, na.rm = TRUE),
           O_dev  = x_in_O - O_mean,
           T_mean = mean(x_in_T, na.rm = TRUE),
           T_dev  = x_in_T - T_mean) |>
    ungroup() |>
    mutate(across(c(O_mean, O_dev, T_mean, T_dev),
                  ~ ifelse(is.nan(.), NA_real_, .)))
}
build_xl_bsc_to_wsc <- function(target, other) {
  T_in <- paste0(toupper(target), "_in_", 1:4)
  T_ax <- paste0(toupper(target), "_ax_", 1:3)
  O_ax <- paste0(toupper(other),  "_ax_", 1:3)
  rows <- map_dfr(1:3, function(t) {
    tibble(participant_id = pcq_deltas$participant_id,
           transition   = t,
           y_in_next    = pcq_deltas[[T_in[t + 1]]],
           x_ax_O       = pcq_deltas[[O_ax[t]]],
           x_ax_T       = pcq_deltas[[T_ax[t]]])
  })
  rows |>
    group_by(participant_id) |>
    mutate(O_mean = mean(x_ax_O, na.rm = TRUE),
           O_dev  = x_ax_O - O_mean,
           T_mean = mean(x_ax_T, na.rm = TRUE),
           T_dev  = x_ax_T - T_mean) |>
    ungroup() |>
    mutate(across(c(O_mean, O_dev, T_mean, T_dev),
                  ~ ifelse(is.nan(.), NA_real_, .)))
}
fit_xl <- function(d, y_var, label) {
  d <- d |> drop_na(all_of(c(y_var, "O_dev","O_mean","T_dev","T_mean"))) |>
    mutate(transition = factor(transition))
  fm <- as.formula(paste(y_var,
                          "~ O_dev + O_mean + T_dev + T_mean + transition + (1 | participant_id)"))
  fit <- lmer(fm, data = d, REML = FALSE,
              control = lmerControl(optimizer = "bobyqa",
                                    optCtrl = list(maxfun = 1e5)))
  td <- broom.mixed::tidy(fit, effects = "fixed", conf.int = TRUE) |>
    mutate(model = label)
  td$is_focal <- td$term %in% c("O_dev","O_mean")
  td$p_FDR <- NA_real_
  td$p_FDR[td$is_focal] <- p.adjust(td$p.value[td$is_focal], method = "BH")
  mf <- model.frame(fit); ysd <- sd(model.response(mf), na.rm = TRUE)
  td$std_beta <- NA_real_
  for (i in seq_len(nrow(td))) {
    if (!(td$term[i] %in% c("O_dev","O_mean","T_dev","T_mean"))) next
    pred_sd <- sd(d[[td$term[i]]], na.rm = TRUE)
    if (!is.na(pred_sd) && pred_sd > 0)
      td$std_beta[i] <- td$estimate[i] * pred_sd / ysd
  }
  td
}

xl_1a <- fit_xl(build_xl_wsc_to_bsc("l","c"), "y_ax",
                "1a: C in-session → next L across-session | L in-session")
xl_1b <- fit_xl(build_xl_wsc_to_bsc("c","l"), "y_ax",
                "1b: L in-session → next C across-session | C in-session")
xl_2a <- fit_xl(build_xl_bsc_to_wsc("l","c"), "y_in_next",
                "2a: C across-session → next L in-session | L across-session")
xl_2b <- fit_xl(build_xl_bsc_to_wsc("c","l"), "y_in_next",
                "2b: L across-session → next C in-session | C across-session")

table_S_XL <- bind_rows(xl_1a, xl_1b, xl_2a, xl_2b) |>
  filter(is_focal) |>
  select(model, term, estimate, std.error, conf.low, conf.high,
         p.value, p_FDR, std_beta)
cat("\n--- Cross-dimension PCQ lag (exploratory; not reported) ---\n")
print(table_S_XL, n = Inf, width = Inf)

# ---------------------------------------------------------------------------
# NOTE FOR THE AUTHOR / REVIEWER on Model 1a sign convention
# ---------------------------------------------------------------------------
# With PCQ change coded so negative values indicate improvement for both
# in-session and across-session intervals, the model
#   y_across = β·x_in + …
# returns:
#   Model 1a (Cost in-session → next Probability across-session): β = −0.073
#   Model 2b (Probability across-session → next Cost in-session): β = +0.119
# The two cross-lag directions are therefore numerically asymmetric: Model 2b
# is positive (more Probability across-session improvement → more next-session
# Cost in-session improvement), while Model 1a is negative (more Cost
# in-session improvement → less subsequent Probability across-session
# improvement). An earlier draft reported Model 1a as +0.073 and framed the
# pair as bidirectional. Flipping both predictor and outcome sign leaves β
# unchanged, so the correct value is −0.073, as reproduced here. The
# substantive consequence is that the data support a
# unidirectional "probability-leads" coupling (Model 2b) rather than a
# bidirectional cascade. These models are not reported in the paper.
# ---------------------------------------------------------------------------

# ===========================================================================
# End-of-section summary — the key Section 1 results, one screen
# ===========================================================================
cat("\n",
    "============================================================\n",
    " PCQ v43 reproduction — SECTION 1 KEY RESULTS SUMMARY\n",
    "============================================================\n", sep = "")

cat("\n[H1] MODEL 1 — preregistered linear trajectory (8 treatment assessments):\n")
print(h1_slopes_table)
cat("  Rate comparison (H1b), Probability − Cost:\n")
print(h1_slope_diff)

cat("\n[H1] MODEL 2 (PRIMARY) — interval-level mean steps per subscale:\n")
print(h1_int_means)

cat("\n[H1] MODEL 2 — subscale contrasts (Cost − Probability) per interval:\n")
print(h1_int_contrasts)

cat("\n[H1] Unconditional ICCs:\n")
print(h1_icc_table |> mutate(icc = round(icc, 3)), n = Inf)

cat("\n[H3] Unconditional ICCs, clinical outcomes:\n")
print(h3_icc_table |> mutate(icc = round(icc, 3)), n = Inf)

cat("\n[H1] occasion-level gaps (descriptive only; not reported):\n")
print(h1_gap_table)

cat("\n[H2a] FORWARD next-session pre-BSAM (superseded; not reported):\n")
print(table_1_h2a |> filter(is_focal) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

cat("\n[H3] PRIMARY CLINICAL OUTCOMES (Table 2):\n")
print(table_2, n = Inf, width = Inf)

cat("\n[CROSS-LAG] Within-person cross-dimension effects (not reported):\n")
print(table_S_XL |> filter(grepl("_dev$", term)), n = Inf, width = Inf)

cat("\nAll figures, tables, and tidy data frames are kept in memory:\n")
cat("  h1_trajectory_table, h1_slopes_table, h1_slope_diff, h1_int_means,\n")
cat("  h1_int_contrasts, h1_icc_table, h1_gap_table, h1_interval_steps,\n")
cat("  h1_occ_means, table_S1, h3_icc_table,\n")
cat("  table_1_h2a, table_S_PANAS, table_S3, table_S4, table_S6,\n")
cat("  table_2, table_S2, table_S_N,\n")
cat("  g_fig1   (Figure 1 ggplot object)\n")

capture.output(
  sessionInfo(),
  file = file.path(SCRIPT_DIR, "sessionInfo_v43_reproduction.txt")
)

# End of Section 1.


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 2 - PCQ dimensionality at all nine occasions\n")
cat("## Results, first paragraph of the trajectories subsection; supplement S3, Table S4\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 - MEASUREMENT: ARE PROBABILITY AND COST ONE FACTOR OR TWO?
## ----------------------------------------------------------------------------
## Everything in H1-H3 rests on the premise that PCQ-Probability and PCQ-Cost are
## distinguishable constructs. The instrument's design (Rapee & Abbott, 2007;
## Shnier et al., 2022) and the administration of the two subscales in separate
## blocks suggest this; this section TESTS the dimensionality in this sample
## (Results, trajectories subsection; supplement S3).
##
## Three competing measurement models are fitted to the 14 PCQ items at EVERY ONE
## of the nine assessment occasions (pre and post, Sessions 1-4, plus the 2-week
## follow-up):
##
##   1F   one factor - a single "perceived threat" dimension; the subscale
##        distinction is scoring convention, not measurement
##   2F   two correlated factors - probability and cost, the manuscript's premise.
##        Note that 1F is 2F with the factor correlation fixed to 1, so the
##        1F-vs-2F comparison IS the test of whether phi differs from unity.
##   BI   bifactor - a general threat factor plus orthogonal probability-specific
##        and cost-specific factors. This is the model that answers "one or two"
##        properly, because it lets both be true at once and quantifies how much
##        of each item's reliable variance is general versus specific.
##
## FOR THE BIFACTOR we report the quantities that actually decide the question:
##   ECV      explained common variance - share of common variance due to the
##            general factor. ECV > ~.70 with high omega-H means the scale is
##            "essentially unidimensional" and subscale scores are hard to defend.
##   omegaH   reliability of the GENERAL factor for the total score
##   omegaHS  reliability of each SPECIFIC factor for its subscale score, after
##            the general factor is partialled out. This is the decisive number:
##            it is the proportion of subscale-score variance that is uniquely
##            that subscale. omegaHS below ~.50 means the subscale score, once you
##            remove general threat, is mostly noise - and any finding that
##            contrasts the two subscales is then on thin ice.
##
## WHY THIS MATTERS FOR H2. Nine H2 specifications have disagreed about whether
## probability or cost carries the prospective signal, and the in-session changes
## of the two correlate r = .26-.54. If the items are largely one dimension with
## weak specifics, that disagreement is not a modeling problem to be solved by a
## better model - it is the measurement telling us the contrast is underdetermined.
##
## ESTIMATION. lavaan, MLR (robust to the nonnormality of 5-point items), FIML,
## all 352 participants. A WLSMV ordinal-treatment replication is run alongside,
## because the items are ordered-categorical and MLR treats them as continuous.
## ============================================================================

suppressPackageStartupMessages({library(lavaan); library(tibble)})

data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw <- readr::read_csv(data_path, show_col_types = FALSE)

STEM <- c(pre_L = "pcq_pre_likelihood_%d_p%d",   post_L = "pcq_post_likelihood_%d_p%d",
          pre_C = "pcq_pre_consequences_%d_p%d", post_C = "pcq_post_consequences_%d_p%d")

## All NINE assessment occasions: the eight treatment assessments (pre and post,
## Sessions 1-4) plus the 2-week follow-up (t5), which carries a single
## pre-speech administration referring back to the Session 4 speech. The
## follow-up occasion was added so the dimensionality claim covers every
## occasion the manuscript reports, not only the treatment phase.
OCCASIONS <- list(
  list(label = "S1 pre",  phase = "pre",  t = 1),
  list(label = "S1 post", phase = "post", t = 1),
  list(label = "S2 pre",  phase = "pre",  t = 2),
  list(label = "S2 post", phase = "post", t = 2),
  list(label = "S3 pre",  phase = "pre",  t = 3),
  list(label = "S3 post", phase = "post", t = 3),
  list(label = "S4 pre",  phase = "pre",  t = 4),
  list(label = "S4 post", phase = "post", t = 4),
  list(label = "2-week follow-up", phase = "pre", t = 5)
)
OCC <- vapply(OCCASIONS, `[[`, character(1), "label")

cols <- function(phase, dim, t) sprintf(STEM[paste0(phase, "_", dim)], 1:7, t)

FITM <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr")

## ---------------------------------------------------------------------------
## Bifactor variance decomposition
## ---------------------------------------------------------------------------
## ECV     = sum(general loadings^2) / (sum(general^2) + sum(specific^2))
## omegaH  = (sum general)^2 / total variance of the 14-item total
## omegaHS = (sum specific_s)^2 / total variance of that subscale's 7-item total
## ---------------------------------------------------------------------------
bifactor_indices <- function(f, iL, iC) {
  pe <- parameterEstimates(f, standardized = TRUE)
  ld <- pe[pe$op == "=~", ]
  g  <- ld$std.all[ld$lhs == "G"]
  sL <- ld$std.all[ld$lhs == "SL"]
  sC <- ld$std.all[ld$lhs == "SC"]
  th <- pe$std.all[pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs %in% c(iL, iC)]
  ecv <- sum(g^2) / (sum(g^2) + sum(sL^2) + sum(sC^2))
  tot <- sum(g)^2 + sum(sL)^2 + sum(sC)^2 + sum(th)
  gL <- g[seq_along(iL)]; gC <- g[length(iL) + seq_along(iC)]
  thL <- th[seq_along(iL)]; thC <- th[length(iL) + seq_along(iC)]
  c(ECV = ecv,
    omegaH  = sum(g)^2 / tot,
    omegaHS_L = sum(sL)^2 / (sum(gL)^2 + sum(sL)^2 + sum(thL)),
    omegaHS_C = sum(sC)^2 / (sum(gC)^2 + sum(sC)^2 + sum(thC)),
    omega_L = (sum(gL)^2 + sum(sL)^2) / (sum(gL)^2 + sum(sL)^2 + sum(thL)),
    omega_C = (sum(gC)^2 + sum(sC)^2) / (sum(gC)^2 + sum(sC)^2 + sum(thC)))
}

## ---------------------------------------------------------------------------
## Fit the three models at one occasion
## ---------------------------------------------------------------------------
one_occasion <- function(phase, t, ordinal = FALSE) {
  iL <- cols(phase, "L", t); iC <- cols(phase, "C", t)
  ok <- c(iL, iC) %in% names(raw)
  if (!all(ok)) return(NULL)
  est <- if (ordinal) list(estimator = "WLSMV", ordered = c(iL, iC))
         else list(estimator = "MLR", missing = "fiml")

  m1 <- paste0("F =~ ", paste(c(iL, iC), collapse = " + "))
  m2 <- paste0("L =~ ", paste(iL, collapse = " + "), "\n",
               "C =~ ", paste(iC, collapse = " + "))
  mb <- paste0("G  =~ ", paste(c(iL, iC), collapse = " + "), "\n",
               "SL =~ ", paste(iL, collapse = " + "), "\n",
               "SC =~ ", paste(iC, collapse = " + "), "\n",
               "G ~~ 0*SL\nG ~~ 0*SC\nSL ~~ 0*SC")

  f1 <- try(do.call(cfa, c(list(m1, data = raw, std.lv = TRUE), est)), silent = TRUE)
  f2 <- try(do.call(cfa, c(list(m2, data = raw, std.lv = TRUE), est)), silent = TRUE)
  fb <- try(do.call(cfa, c(list(mb, data = raw, std.lv = TRUE), est)), silent = TRUE)
  list(f1 = f1, f2 = f2, fb = fb, iL = iL, iC = iC)
}

grab <- function(f, scaled = TRUE) {
  if (inherits(f, "try-error") || !lavInspect(f, "converged")) return(rep(NA, 6))
  nm <- if (scaled && "cfi.scaled" %in% names(fitMeasures(f)))
          c("chisq.scaled", "df", "cfi.scaled", "tli.scaled",
            "rmsea.scaled", "srmr") else FITM
  out <- fitMeasures(f, nm); names(out) <- FITM; out
}

run_all <- function(ordinal = FALSE) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(sprintf("PCQ DIMENSIONALITY AT EACH OCCASION  (%s)\n",
              if (ordinal) "WLSMV, items treated as ordered-categorical"
              else "MLR, items treated as continuous, FIML"))
  cat(strrep("=", 78), "\n", sep = "")

  rows <- list(); bif <- list(); k <- 0
  for (occ in OCCASIONS) {
    k <- k + 1
    r <- one_occasion(occ$phase, occ$t, ordinal)
    if (is.null(r)) next
    a <- grab(r$f1); b <- grab(r$f2); c3 <- grab(r$fb)
    ## factor correlation from the two-factor model, with its CI
    phi <- NA; phi_lo <- NA; phi_hi <- NA
    if (!inherits(r$f2, "try-error") && lavInspect(r$f2, "converged")) {
      ss <- standardizedSolution(r$f2)
      i <- which(ss$op == "~~" & ss$lhs == "L" & ss$rhs == "C")
      phi <- ss$est.std[i]; phi_lo <- ss$ci.lower[i]; phi_hi <- ss$ci.upper[i]
    }
    rows[[k]] <- data.frame(
      occasion = OCC[k],
      `1F_cfi` = a[["cfi"]], `1F_rmsea` = a[["rmsea"]], `1F_srmr` = a[["srmr"]],
      `2F_cfi` = b[["cfi"]], `2F_rmsea` = b[["rmsea"]], `2F_srmr` = b[["srmr"]],
      `BI_cfi` = c3[["cfi"]], `BI_rmsea` = c3[["rmsea"]],
      phi = phi, phi_CI = sprintf("[%.2f, %.2f]", phi_lo, phi_hi),
      check.names = FALSE)
    if (!inherits(r$fb, "try-error") && lavInspect(r$fb, "converged"))
      bif[[k]] <- data.frame(occasion = OCC[k],
                             t(round(bifactor_indices(r$fb, r$iL, r$iC), 3)))
  }
  tab <- do.call(rbind, rows)
  num <- sapply(tab, is.numeric)
  tab[num] <- lapply(tab[num], function(x) round(x, 3))
  cat("\n---- Fit of the three measurement models, by occasion ----\n")
  print(tab, row.names = FALSE)
  cat("\n  phi = correlation between the probability and cost factors in the\n")
  cat("  two-factor model. The one-factor model IS the two-factor model with\n")
  cat("  phi fixed to 1, so a CI excluding 1.00 is the discriminant-validity test.\n")

  bt <- do.call(rbind, bif)
  if (!is.null(bt)) {
    cat("\n---- Bifactor variance decomposition ----\n")
    print(bt, row.names = FALSE)
    cat("\n  ECV       share of common variance carried by the GENERAL threat factor\n")
    cat("  omegaH    reliability of the general factor for the 14-item total\n")
    cat("  omegaHS_* reliability of each SUBSCALE score for its own specific factor,\n")
    cat("            after the general factor is removed  <- the decisive number\n")
    cat("  omega_*   ordinary reliability of each subscale score (general + specific)\n")
    cat(sprintf("\n  MEDIAN ACROSS OCCASIONS:  ECV %.3f | omegaH %.3f | omegaHS_L %.3f | omegaHS_C %.3f\n",
                median(bt$ECV), median(bt$omegaH),
                median(bt$omegaHS_L), median(bt$omegaHS_C)))
  }
  invisible(list(fit = tab, bifactor = bt))
}

res_mlr <- run_all(ordinal = FALSE)
res_wls <- run_all(ordinal = TRUE)

## ---------------------------------------------------------------------------
## Formal 1F vs 2F test at each occasion (robust scaled difference)
## ---------------------------------------------------------------------------
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("FORMAL COMPARISON: does splitting into two factors improve fit?\n")
cat(strrep("=", 78), "\n", sep = "")
k <- 0
out <- list()
for (occ in OCCASIONS) {
  k <- k + 1
  r <- one_occasion(occ$phase, occ$t, FALSE)
  if (is.null(r) || inherits(r$f1, "try-error") || inherits(r$f2, "try-error")) next
  lr <- try(lavTestLRT(r$f2, r$f1), silent = TRUE)
  if (inherits(lr, "try-error")) next
  out[[k]] <- data.frame(occasion = OCC[k],
                         chisq_diff = round(lr$`Chisq diff`[2], 2),
                         df = lr$`Df diff`[2],
                         p = signif(lr$`Pr(>Chisq)`[2], 3),
                         BIC_1F = round(BIC(r$f1)), BIC_2F = round(BIC(r$f2)),
                         prefers = ifelse(BIC(r$f2) < BIC(r$f1), "2F", "1F"))
}
print(do.call(rbind, out), row.names = FALSE)

saveRDS(list(mlr = res_mlr, wlsmv = res_wls), "cfa_pcq_dimensionality.rds")
cat("\nSaved to cfa_pcq_dimensionality.rds\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 3 - Aim 2 COMPANION: four-construct RI-CLPM including positive affect\n")
cat("## positive-affect companion paragraph; supplement S4.1, S4.3, S7\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 — RI-CLPM with LATENT constructs (multiple indicators)
## ----------------------------------------------------------------------------
## The total-score RI-CLPM treats each scale score as if it were measured
## without error. Random measurement error attenuates autoregressive paths and
## biases cross-lagged paths unpredictably. This section re-estimates the model
## with each construct represented as a latent factor with multiple indicators,
## so the error component is purged (Mulder & Hamaker, 2021, "Three extensions
## of the RI-CLPM": the multiple-indicator extension).
##
## TWO ANCHORS, FITTED SEPARATELY
##   pre   the four PRE-speech occasions  (anticipatory state; PRIMARY, and the
##         anchor of the preregistered primary outcome)
##   post  the four POST-speech occasions. Retained in fit_anchor() but no
##         longer fitted or reported, no longer.
## Both series are homogeneous in measurement type and both lags span one
## session-to-session interval (two to four days) plus exactly one speech, so the two models are directly comparable. They are
## deliberately NOT combined into one eight-occasion model: the pre/post
## alternation produces a within-person sawtooth that a single random intercept
## cannot absorb (see the eight-occasion comparison in the supplement).
##
## STRUCTURE, per construct v and wave t
##   parcels          three item parcels load on a wave-specific factor F_vt
##   invariance       loadings and intercepts held equal across waves
##   decomposition    F_vt = RI_v + w_vt, both loadings fixed to 1, residual
##                    variance of F_vt fixed to 0
##   dynamics         cross-lagged and autoregressive paths among the w_vt,
##                    held equal across the three transitions
##   residuals        the same parcel may covary with itself across waves
##
## SCALING. Every construct is divided by one constant (the wave-1 SD of its own
## parcel mean), so latent variances are comparable across constructs and the
## cross-equation Wald tests compare like with like.
##
## PARCELS. Items are ranked by their loading in a one-factor CFA at wave 1 and
## assigned to three parcels in serpentine order. PCQ subscales have 7 items
## (3/2/2), BSAM 6 (2/2/2), PANAS-PA 5 (1/2/2).
## ============================================================================

suppressPackageStartupMessages({library(dplyr); library(tibble); library(lavaan)})

data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw <- readr::read_csv(data_path, show_col_types = FALSE)

V      <- c("L", "C", "B", "P")
NMFULL <- c(L = "PCQ-Probability", C = "PCQ-Cost",
            B = "State anxiety",  P = "Positive affect")
n_items <- c(L = 7, C = 7, B = 6, P = 5)
STEMS <- list(
  pre  = c(L = "pcq_pre_likelihood_%d_p%d",  C = "pcq_pre_consequences_%d_p%d",
           B = "bsam_pre_speech_%d_p%d",     P = "panas_pre_speech_%d_p%d"),
  post = c(L = "pcq_post_likelihood_%d_p%d", C = "pcq_post_consequences_%d_p%d",
           B = "bsam_post_speech_%d_p%d",    P = "panas_post_speech_%d_p%d"))

if (!(sprintf(STEMS$pre["L"], 1, 1) %in% names(raw)))
  stop("item columns are missing from ", data_path)

## ---------------------------------------------------------------------------
## parcels + scaling for one anchor
## ---------------------------------------------------------------------------
make_parcels <- function(anchor) {
  stem <- STEMS[[anchor]]
  pmap <- lapply(V, function(v) {
    cols <- sprintf(stem[v], seq_len(n_items[v]), 1)
    f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")),
             data = raw, missing = "fiml", std.lv = TRUE)
    ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
    split(seq_len(n_items[v])[order(ld$est.std, decreasing = TRUE)],
          rep_len(c(1, 2, 3, 3, 2, 1), n_items[v]))
  })
  names(pmap) <- V
  d <- tibble(pid = raw$participant_id)
  for (v in V) for (t in 1:4) for (p in 1:3) {
    items <- sprintf(stem[v], pmap[[v]][[as.character(p)]], t)
    d[[sprintf("%s%d_%d", v, t, p)]] <- rowMeans(raw[, items], na.rm = FALSE)
  }
  for (v in V) {
    b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
    for (t in 1:4) for (p in 1:3)
      d[[sprintf("%s%d_%d", v, t, p)]] <- d[[sprintf("%s%d_%d", v, t, p)]] / b
  }
  list(data = d, parcels = pmap)
}

build <- function(constrain = TRUE, drop_ri = character(0)) {
  s <- c()
  for (v in V) {
    for (t in 1:4) {
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    }
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
  }
  for (v in drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1],
                      if (any(q %in% drop_ri)) "0*" else "", q[2]))
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b, drop_ri))
  for (t in 2:4) {
    for (y in V)
      s <- c(s, paste0("w", y, t, " ~ ",
             paste(sprintf("%sw%s%d", if (constrain) sprintf("k_%s%s*", y, V) else "",
                           V, t - 1), collapse = " + ")))
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

admissible <- function(f)
  min(eigen(lavInspect(f, "cov.lv"), only.values = TRUE)$values) > -1e-6

report <- function(f, label) {
  cat("\n########", label, "########\n")
  if (!lavInspect(f, "converged")) { cat("DID NOT CONVERGE\n"); return(invisible(NULL)) }
  print(round(fitMeasures(f, c("chisq","df","pvalue","cfi","tli","rmsea","srmr")), 3))
  cat(sprintf("admissible solution: %s\n", ifelse(admissible(f), "YES", "NO")))
  ss <- standardizedSolution(f)
  a  <- ss[grepl("^k_", ss$label) & ss$op == "~", ]
  a  <- a[!duplicated(a$label), ]
  a$pred <- NMFULL[substr(a$label, 4, 4)]; a$out <- NMFULL[substr(a$label, 3, 3)]
  a <- a[order(match(a$pred, NMFULL), match(a$out, NMFULL)), ]
  print(data.frame(predictor = a$pred, outcome = a$out,
                   beta = round(a$est.std, 3), se = round(a$se, 3),
                   CI = sprintf("[%.3f, %.3f]", a$ci.lower, a$ci.upper),
                   p = round(a$pvalue, 4)),
        row.names = FALSE)
  invisible(a)
}

## ---------------------------------------------------------------------------
## fit one anchor
## ---------------------------------------------------------------------------
fit_anchor <- function(anchor) {
  cat("\n\n", strrep("=", 74), "\n", sep = "")
  cat(sprintf("ANCHOR: %s-speech occasions\n", toupper(anchor)))
  cat(strrep("=", 74), "\n", sep = "")
  pk <- make_parcels(anchor); d <- pk$data
  cat("parcel composition (item numbers):\n")
  for (v in V) cat(sprintf("  %-16s P1={%s} P2={%s} P3={%s}\n", NMFULL[v],
    paste(pk$parcels[[v]][["1"]], collapse = ","),
    paste(pk$parcels[[v]][["2"]], collapse = ","),
    paste(pk$parcels[[v]][["3"]], collapse = ",")))

  f_full <- sem(build(), data = d, missing = "fiml", estimator = "ML")
  report(f_full, "all four random intercepts free")

  ## If that solution is inadmissible, one random intercept is fixed to zero.
  ## Previously the rule was to drop the construct with the least determined
  ## between-person variance (largest p), which selected PCQ-Cost. Now, with
  ## the own-construct initial-condition covariances free (FREE_RI_T1_OWN) the
  ## same rule can select a different construct. The PCQ-Cost random intercept
  ## is kept fixed, so that the companion remains the model reported before
  ## with only the initial-condition change, and the rule's choice is fitted
  ## and printed as a sensitivity analysis (supplement S7).
  drop <- character(0); rule <- character(0); fit_rule <- NULL
  if (!admissible(f_full)) {
    ri <- subset(parameterEstimates(f_full), op == "~~" & lhs == rhs & grepl("^RI", lhs))
    rule <- substr(ri$lhs[which.max(ri$pvalue)], 3, 3)
    drop <- "C"
    cat(sprintf("\n  -> inadmissible; fixing the %s random intercept to zero\n",
                NMFULL[drop]))
    cat(sprintf("     (least determined random intercept in this fit: %s)\n", NMFULL[rule]))
  }
  fit <- if (length(drop))
    sem(build(drop_ri = drop), data = d, missing = "fiml", estimator = "ML") else f_full
  if (length(drop)) {
    report(fit, sprintf("COMPANION - %s random intercept fixed to zero", NMFULL[drop]))
    cat("\nLRT for dropping it:\n"); print(anova(fit, f_full))
    if (!identical(rule, drop)) {
      fit_rule <- sem(build(drop_ri = rule), data = d, missing = "fiml", estimator = "ML")
      a_rule <- report(fit_rule, sprintf(
        "SENSITIVITY (supplement S7) - %s random intercept fixed to zero instead", NMFULL[rule]))
      if (!is.null(a_rule)) {
        if (!dir.exists("csv")) dir.create("csv")
        write.csv(data.frame(fixed_random_intercept = NMFULL[rule],
                             admissible = admissible(fit_rule),
                             predictor = a_rule$pred, outcome = a_rule$out,
                             beta = a_rule$est.std, se = a_rule$se, p = a_rule$pvalue),
                  "csv/h2_riclpm_companion_alt_ri.csv", row.names = FALSE)
      }
    }
  }

  pe <- parameterEstimates(fit, standardized = TRUE)
  cat("\nstandardized parcel loadings at wave 1:\n")
  for (v in V) {
    l <- pe[pe$op == "=~" & pe$lhs == paste0("F", v, "1"), ]
    cat(sprintf("  %-16s %s\n", NMFULL[v], paste(sprintf("%.2f", l$std.all), collapse = "  ")))
  }
  cat("\nrandom-intercept variances:\n")
  ri <- subset(parameterEstimates(fit), op == "~~" & lhs == rhs & grepl("^RI", lhs))
  print(data.frame(factor = NMFULL[substr(ri$lhs, 3, 3)], variance = round(ri$est, 3),
                   se = round(ri$se, 3), p = round(ri$pvalue, 4)), row.names = FALSE)

  cat("\nloading invariance across waves (free vs equal):\n")
  ff <- sem(gsub("l([LCBP])([23])\\*", "", build(drop_ri = drop)),
            data = d, missing = "fiml", estimator = "ML")
  if (lavInspect(ff, "converged")) print(anova(ff, fit))

  cat("\ndirectional asymmetry tests:\n")
  for (pr in list(c("k_BL", "k_LB", "probability <-> anxiety"),
                  c("k_BC", "k_CB", "cost <-> anxiety"),
                  c("k_PL", "k_LP", "probability <-> positive affect"),
                  c("k_PC", "k_CP", "cost <-> positive affect"))) {
    tst <- lavTestWald(fit, constraints = paste0(pr[1], " == ", pr[2]))
    cat(sprintf("  %-32s Wald chi2(%d) = %6.3f, p = %.3f\n",
                pr[3], tst$df, tst$stat, tst$p.value))
  }

  ## A comparison of two PREDICTORS of the same outcome, not a directional
  ## asymmetry, which is why it sits outside the loop above. The Results sentence
  ## "probability was a reliably stronger predictor of next-session anxiety than
  ## positive affect was" quotes this test. Its only previous source was
  ## PCQ_supervisor_followups.R, which the earlier driver did not run, so the value was
  ## unreproducible from the documented pipeline. Computed and exported here.
  w_pred <- lavTestWald(fit, constraints = "k_BL == k_BP")
  cat("\npredictor comparison, same outcome:\n")
  cat(sprintf("  %-32s Wald chi2(%d) = %6.3f, p = %.4f\n",
              "probability vs pos. affect", w_pred$df, w_pred$stat, w_pred$p.value))

  list(fit = fit, fit_full = f_full, parcels = pk$parcels, dropped = drop,
       data = d, syntax = build(drop_ri = drop), wald_pred = w_pred)
}

res_pre <- fit_anchor("pre")

## The post-speech anchor was fitted in earlier versions and reported as a
## sensitivity analysis. It is removed now: the pre-speech series is the
## preregistered outcome anchor and the only one in which each assessment refers
## to a speech not yet delivered, so the post-speech comparison confused rather
## than informed the account. fit_anchor() still accepts "post" for anyone who
## wants to refit it, but nothing in the paper depends on it.

## ---------------------------------------------------------------------------
## focal cross-lagged paths of the reported model
## ---------------------------------------------------------------------------
grab <- function(f) {
  ss <- standardizedSolution(f)
  a  <- ss[grepl("^k_", ss$label) & ss$op == "~", ]; a <- a[!duplicated(a$label), ]
  a
}
A <- grab(res_pre$fit)
key <- c("k_BL","k_LB","k_PL","k_LP","k_BC","k_CB","k_PC","k_CP")
lab <- c(k_BL = "Probability -> anxiety",     k_LB = "Anxiety -> probability",
         k_PL = "Probability -> pos. affect", k_LP = "Pos. affect -> probability",
         k_BC = "Cost -> anxiety",           k_CB = "Anxiety -> cost",
         k_PC = "Cost -> pos. affect",       k_CP = "Pos. affect -> cost")
cat("\n\n=== Pre-speech anchor: focal cross-lagged paths (standardized) ===\n")
print(data.frame(
  path = lab[key],
  estimate = sprintf("%.3f (p %.3f)", A$est.std[match(key, A$label)],
                     A$pvalue[match(key, A$label)])),
  row.names = FALSE)

## ---------------------------------------------------------------------------
## CONTEMPORANEOUS (same-session) associations among the within-person parts
## ---------------------------------------------------------------------------
## Addition. The cross-lagged paths above describe what one session's
## deviation predicts about the NEXT session. They say nothing about how the
## four constructs move together WITHIN a session, which is a separate and
## substantively important question: an appraisal can be tightly coupled to
## concurrent affect and still carry no prospective information.
##
## In an RI-CLPM these associations are the covariances among the within-person
## components at each wave. At wave 1 that is the covariance among the w_v1
## themselves. At waves 2-4 the w_vt are endogenous (they are regressed on the
## previous wave), so the corresponding parameter is the covariance among their
## RESIDUALS, i.e. the same-session association net of everything predictable
## from the preceding session. Both are reported below as standardized values.
contemporaneous <- function(f) {
  ss <- standardizedSolution(f)
  w  <- ss[ss$op == "~~" &
           grepl("^w[LCBP][1-4]$", ss$lhs) & grepl("^w[LCBP][1-4]$", ss$rhs) &
           ss$lhs != ss$rhs, ]
  data.frame(
    session   = as.integer(substr(w$lhs, 3, 3)),
    construct_1 = NMFULL[substr(w$lhs, 2, 2)],
    construct_2 = NMFULL[substr(w$rhs, 2, 2)],
    r  = w$est.std, se = w$se,
    ci_lower = w$ci.lower, ci_upper = w$ci.upper, p = w$pvalue,
    row.names = NULL)
}

ct <- contemporaneous(res_pre$fit)
ct <- ct[order(ct$session), ]
cat("\n\n=== CONTEMPORANEOUS within-person associations, pre-speech anchor ===\n")
cat("(session 1 = covariance among the within-person components;\n")
cat(" sessions 2-4 = residual covariance, net of the lagged paths)\n\n")
print(data.frame(session = ct$session,
                 pair = paste(ct$construct_1, "-", ct$construct_2),
                 r = round(ct$r, 3), se = round(ct$se, 3),
                 CI = sprintf("[%.3f, %.3f]", ct$ci_lower, ct$ci_upper),
                 p = ifelse(ct$p < .001, "< .001", sprintf("%.3f", ct$p))),
      row.names = FALSE)

if (!dir.exists("csv")) dir.create("csv")
write.csv(ct, "csv/h2_riclpm_contemporaneous.csv", row.names = FALSE)

## Lagged paths of the four-construct companion model (p unadjusted); the Results
## paragraph on the companion model and supplement Figure S2 quote them.
paths_out <- local({
  a <- grab(res_pre$fit)
  data.frame(predictor = NMFULL[substr(a$label, 4, 4)],
             outcome   = NMFULL[substr(a$label, 3, 3)],
             beta = a$est.std, se = a$se,
             ci_lower = a$ci.lower, ci_upper = a$ci.upper,
             p = a$pvalue,
             autoregressive = substr(a$label, 3, 3) == substr(a$label, 4, 4),
             row.names = NULL)
})
write.csv(paths_out, "csv/h2_riclpm_table1_paths.csv", row.names = FALSE)

## the two Wald tests the Results quote for this model, exported so neither is
## console-only. k_BL == k_LB is the probability/anxiety asymmetry; k_BL == k_BP is
## the probability-versus-positive-affect predictor comparison.
w_asym <- lavTestWald(res_pre$fit, constraints = "k_BL == k_LB")
## Both are FOUR-construct estimates. The asymmetry the Results quote, chi2(1) = 9.72,
## is the THREE-construct pooled model fitted in Section 5; the row below
## is its four-construct counterpart and is a different number on purpose.
h2_wald_tests <- data.frame(
  test = c("four-construct: probability -> anxiety vs anxiety -> probability (asymmetry)",
           "four-construct: probability vs positive affect as predictors of next-session anxiety (Results)"),
  chisq = c(w_asym$stat, res_pre$wald_pred$stat),
  df    = c(w_asym$df,   res_pre$wald_pred$df),
  p     = c(w_asym$p.value, res_pre$wald_pred$p.value))
write.csv(h2_wald_tests, "csv/h2_riclpm_wald_tests.csv", row.names = FALSE)
cat("\nWrote csv/h2_riclpm_contemporaneous.csv, csv/h2_riclpm_table1_paths.csv",
    "and csv/h2_riclpm_wald_tests.csv\n")

saveRDS(list(latent = res_pre$fit,
             parcels = res_pre$parcels, dropped_pre = res_pre$dropped,
             data_pre = res_pre$data, syntax_pre = res_pre$syntax,
             contemporaneous = ct, wald_tests = h2_wald_tests),
        "sem_latent_riclpm_fit.rds")
cat("\nFits saved to sem_latent_riclpm_fit.rds\n")

## Suppression check quoted in supplement S4.3: the cost -> next-session
## positive-affect path in the same four-construct specification with
## PCQ-Probability omitted (same parcels, same dropped random intercepts).
V_all <- V; V <- c("C", "B", "P")
f_noL <- sem(build(drop_ri = intersect(res_pre$dropped, V)), data = res_pre$data,
             missing = "fiml", estimator = "ML")
V <- V_all
ss_noL <- standardizedSolution(f_noL); i_noL <- match("k_PC", ss_noL$label)
cat(sprintf(paste0("\nS4.3 check: cost -> next-session positive affect with ",
                   "probability omitted: beta = %.3f, p = %.3f\n"),
            ss_noL$est.std[i_noL], ss_noL$pvalue[i_noL]))
rm(V_all, f_noL, ss_noL, i_noL)

## Supplement S7: the four-construct model cannot support lagged paths that are
## free at every transition. Same parcels and the same fixed random intercept as
## the companion, with the equality constraints on the lagged paths removed.
f_free4 <- suppressWarnings(sem(build(constrain = FALSE, drop_ri = res_pre$dropped),
                                data = res_pre$data, missing = "fiml", estimator = "ML"))
if (lavInspect(f_free4, "converged")) {
  S4 <- lavInspect(f_free4, "cov.lv"); S4 <- (S4 + t(S4)) / 2
  s4 <- suppressWarnings(standardizedSolution(f_free4))
  cat(sprintf(paste0("\nS7 check: four-construct model with lagged paths free at every transition: ",
                     "min eigenvalue of the latent covariance matrix %.3f; largest |standardized lagged estimate| %.3f\n"),
              min(Re(eigen(S4, only.values = TRUE)$values)),
              max(abs(s4$est.std[s4$op == "~"]), na.rm = TRUE)))
} else cat("\nS7 check: four-construct model with lagged paths free at every transition did not converge.\n")
rm(f_free4)


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 4 - longitudinal measurement invariance\n")
cat("## Results, first paragraph of Trajectories of PCQ Change Across Treatment; supplement S8\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 — LONGITUDINAL MEASUREMENT INVARIANCE
## ----------------------------------------------------------------------------
## Follows the standard workflow for longitudinal factor analysis:
##   * a longitudinal CFA repeating the same measurement structure at each
##     occasion, with residual covariances for the same indicator across
##     occasions included FROM THE OUTSET, so item-specific continuity is not
##     misattributed to latent-factor stability;
##   * identification by reference occasion and anchor indicator: the t1 factor
##     mean is fixed to 0 and its variance to 1, and the first indicator of each
##     factor has its loading and intercept equated across occasions;
##   * a bottom-up nested sequence, configural -> weak -> strong, stopping at
##     strong (strict invariance is not tested: it adds no inferential gain here
##     and can displace misfit into the latent covariance structure);
##   * evaluation by likelihood-ratio test TOGETHER WITH change in fit indices,
##     because the LRT is highly powered for intercepts at this N;
##   * where strong invariance fails, modification indices are inspected and one
##     constraint at a time is released to test partial strong invariance.
##
## MEASURES TESTED. Only those that enter the reported analyses:
##   PCQ, two correlated factors, pre-speech t1-t4   (H1, H2)
##   BSAM, one factor, pre-speech t1-t4              (H2)
##   PANAS-PA, one factor, pre-speech t1-t4          (H2 companion)
## Only the pre-speech series is tested here. The post-speech PCQ assessments
## enter Aim 1 as one endpoint of the in-session change score; invariance across
## all eight pre- and post-speech assessments is tested in Section 13
## (supplement S13, Table S15).
##
## LEVEL. Tests are run on the three item parcels per factor that the
## substantive models use, so the invariance assumption is tested at the level
## at which it is actually made.
##
## WHAT EACH LEVEL LICENSES:
##   strong      absolute level and difference scores  -> required by H1
##   weak        covariances, regressions, lagged paths -> required by H2
## ============================================================================

suppressPackageStartupMessages({library(lavaan); library(dplyr)})
options(width = 112)
sep <- function(s) cat("\n\n", strrep("=", 92), "\n", s, "\n", strrep("=", 92), "\n", sep = "")

raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                       show_col_types = FALSE)

## ---------------------------------------------------------------------------
## parcels, identical to the RI-CLPM measurement layer
## ---------------------------------------------------------------------------
make_parcels <- function(stem, n_items, tag) {
  c1 <- sprintf(stem, seq_len(n_items), 1)
  f <- cfa(paste0("f =~ ", paste(c1, collapse = " + ")), data = raw,
           missing = "fiml", std.lv = TRUE)
  ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
  grp <- split(seq_len(n_items)[order(ld$est.std, decreasing = TRUE)],
               rep_len(c(1, 2, 3, 3, 2, 1), n_items))
  for (t in 1:4) for (p in 1:3)
    raw[[sprintf("%s_t%d_p%d", tag, t, p)]] <<-
      rowMeans(raw[, sprintf(stem, grp[[as.character(p)]], t)], na.rm = FALSE)
}
make_parcels("pcq_pre_likelihood_%d_p%d",    7, "Lpre")
make_parcels("pcq_pre_consequences_%d_p%d",  7, "Cpre")
make_parcels("bsam_pre_speech_%d_p%d",       6, "B")
make_parcels("panas_pre_speech_%d_p%d",      5, "P")

## ---------------------------------------------------------------------------
## syntax builder.  tags: named vector factor -> parcel prefix
## level: configural | weak | strong ; free_int: intercepts to leave free
## ---------------------------------------------------------------------------
build <- function(tags, level, free_int = character(0)) {
  s <- c()
  for (f in names(tags)) for (t in 1:4) {
    cols <- sprintf("%s_t%d_p%d", tags[[f]], t, 1:3)
    tm <- character(3)
    for (i in 1:3) {
      ## indicator 1 is the anchor: its loading is equated across occasions in
      ## every model, which is the minimal identification condition.
      lab <- if (i == 1) sprintf("la%s*", f)
             else if (level == "configural") sprintf("l%s_%d_%d*", f, t, i)
             else sprintf("l%s_%d*", f, i)
      tm[i] <- paste0(lab, cols[i])
    }
    s <- c(s, sprintf("F%s%d =~ %s", f, t, paste(tm, collapse = " + ")))
    for (i in 1:3) {
      key <- sprintf("%s_%d_%d", f, t, i)
      lab <- if (i == 1) sprintf("ia%s*", f)
             else if (level %in% c("configural", "weak") || key %in% free_int)
               sprintf("i%s_%d_%d*", f, t, i)
             else sprintf("i%s_%d*", f, i)
      s <- c(s, sprintf("%s ~ %s1", cols[i], lab))
    }
    ## reference occasion carries the metric
    s <- c(s, if (t == 1) c(sprintf("F%s1 ~ 0*1", f), sprintf("F%s1 ~~ 1*F%s1", f, f))
              else c(sprintf("F%s%d ~ 1", f, t), sprintf("F%s%d ~~ F%s%d", f, t, f, t)))
  }
  ## residual covariances for the same parcel across occasions, from the outset
  for (f in names(tags)) for (i in 1:3) {
    ci <- sprintf("%s_t%d_p%d", tags[[f]], 1:4, i)
    for (a in 1:4) for (b in 1:4) if (a < b) s <- c(s, sprintf("%s ~~ %s", ci[a], ci[b]))
  }
  if (length(tags) > 1) for (q in combn(names(tags), 2, simplify = FALSE))
    for (t in 1:4) s <- c(s, sprintf("F%s%d ~~ F%s%d", q[1], t, q[2], t))
  paste(s, collapse = "\n")
}

G <- c("chisq.scaled", "df", "cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")
row_of <- function(f, nm) {
  v <- fitMeasures(f, G)
  data.frame(model = nm, chisq = round(v[[1]], 2), df = v[[2]],
             CFI = round(v[[3]], 3), TLI = round(v[[4]], 3),
             RMSEA = round(v[[5]], 3), SRMR = round(v[[6]], 3))
}

run_seq <- function(tags, label) {
  fits <- list(); tab <- data.frame()
  for (lv in c("configural", "weak", "strong")) {
    ## auto.fix.first must be OFF: lavaan fixes the first loading to 1 even when it
    ## carries a label, which combined with Var(eta_1) = 1 over-identifies the
    ## model and produces a spurious extra df and catastrophic misfit.
    f <- cfa(build(tags, lv), data = raw, estimator = "MLR", missing = "fiml",
             auto.fix.first = FALSE)
    fits[[lv]] <- f; tab <- rbind(tab, row_of(f, lv))
  }
  tab$dCFI <- c(NA, round(diff(tab$CFI), 3))
  tab$dRMSEA <- c(NA, round(diff(tab$RMSEA), 3))
  cat(sprintf("\n---- %s ----\n", label)); print(tab, row.names = FALSE)
  for (i in 2:3) {
    lr <- lavTestLRT(fits[[i - 1]], fits[[i]], method = "satorra.bentler.2010")
    cat(sprintf("  %-10s vs %-6s: scaled chi2(%d) = %6.2f, p = %.4f\n",
                names(fits)[i - 1], names(fits)[i],
                lr$`Df diff`[2], lr$`Chisq diff`[2], lr$`Pr(>Chisq)`[2]))
  }
  ## If strong invariance is rejected, find WHICH intercept equality is
  ## responsible. modindices() cannot do this: it ignores equality constraints
  ## and returns residual covariances instead. lavTestScore() gives a score
  ## test per constraint, which is what identifies the offending intercept.
  lr <- lavTestLRT(fits$weak, fits$strong, method = "satorra.bentler.2010")
  if (lr$`Pr(>Chisq)`[2] < .05) {
    cat("\n  strong invariance rejected by the LRT. Score tests on the intercept\n")
    cat("  equality constraints (largest first):\n")
    pt <- parTable(fits$strong)
    sc <- lavTestScore(fits$strong, univariate = TRUE)$uni
    ## map each constraint back to the parameter it equates
    lab_of <- function(id) {
      r <- pt[pt$plabel == id, ]
      if (!nrow(r)) return(id)
      sprintf("%s %s %s", r$lhs[1], r$op[1], r$rhs[1])
    }
    sc$what <- vapply(seq_len(nrow(sc)),
                      function(i) sprintf("%s = %s", lab_of(sc$lhs[i]), lab_of(sc$rhs[i])),
                      character(1))
    sc <- sc[grepl("~1", sc$what), ]
    sc <- sc[order(-sc$X2), ]
    print(head(sc[, c("what", "X2", "df", "p.value")], 5), row.names = FALSE)

    ## release the single largest intercept constraint and refit
    tgt <- sub(" ~1.*$", "", head(sc$what, 1))
    key <- NULL
    for (f in names(tags)) for (t in 1:4) for (i in 2:3)
      if (identical(sprintf("%s_t%d_p%d", tags[[f]], t, i), tgt))
        key <- sprintf("%s_%d_%d", f, t, i)
    if (!is.null(key)) {
      fp <- cfa(build(tags, "strong", free_int = key), data = raw,
                estimator = "MLR", missing = "fiml", auto.fix.first = FALSE)
      cat(sprintf("\n  partial strong invariance, freeing the intercept of %s:\n", tgt))
      print(row_of(fp, "partial strong"), row.names = FALSE)
      lr2 <- lavTestLRT(fits$weak, fp, method = "satorra.bentler.2010")
      cat(sprintf("  weak vs partial strong: scaled chi2(%d) = %6.2f, p = %.4f\n",
                  lr2$`Df diff`[2], lr2$`Chisq diff`[2], lr2$`Pr(>Chisq)`[2]))
      ## magnitude: how far the freed intercept sits from the common value,
      ## expressed in indicator SD units
      pe <- parameterEstimates(fp)
      free_v <- pe$est[pe$op == "~1" & pe$lhs == tgt][1]
      sib <- grep(sprintf("^%s_t[0-9]_p%s$", sub("_t[0-9]_p[0-9]$", "", tgt),
                          sub("^.*_p", "", tgt)), pe$lhs, value = TRUE)
      others <- pe$est[pe$op == "~1" & pe$lhs %in% setdiff(sib, tgt)]
      sdv <- sd(raw[[tgt]], na.rm = TRUE)
      cat(sprintf("  freed intercept %.3f vs common %.3f -> difference %.2f indicator SD\n",
                  free_v, mean(others), abs(free_v - mean(others)) / sdv))
      fits$partial <- fp
    }
  }
  invisible(fits)
}

sep("PCQ, TWO CORRELATED FACTORS, PRE-SPEECH OCCASIONS t1-t4")
pre <- run_seq(c(L = "Lpre", C = "Cpre"), "PCQ pre-speech")

sep("BSAM, ONE FACTOR, PRE-SPEECH OCCASIONS t1-t4")
bsam <- run_seq(c(B = "B"), "BSAM pre-speech")

sep("PANAS-PA, ONE FACTOR, PRE-SPEECH OCCASIONS t1-t4")
panas <- run_seq(c(P = "P"), "PANAS-PA pre-speech")

saveRDS(list(pcq_pre = pre, bsam = bsam, panas = panas),
        "longitudinal_invariance.rds")
cat("\nSaved longitudinal_invariance.rds\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 5 - PRIMARY Aim 2 model: three-construct RI-CLPM\n")
cat("## main-text Figure 2 and its numbers in the Results\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 — PRIMARY H2 MODEL
## ----------------------------------------------------------------------------
## Pre-speech RI-CLPM over probability, cost and state anxiety.
##
## Each random intercept covaries with its own construct's Session 1
## within-person component (FREE_RI_T1_OWN; Andersen, 2022), and the REPORTED
## model holds every lagged path equal across the three session-to-session
## transitions on the unstandardized scale (`fit_pooled`). It produces the
## main-text panel-model results; Figure 2 is drawn from the same specification,
## refitted in Section 7.
##
## The transition-specific model (`fit`) estimates every lagged path separately
## at each transition EXCEPT the Session 1 -> 2 autoregressions, which are tied
## to Session 2 -> 3 (24 of the 27 lagged parameters; freeing the last three as
## well is inadmissible, see Section 13). It is fitted first, tested against the
## reported model, and reported in supplement Table S14.
##
## The block "Initial-condition specification" at the end of this section fits
## the conventional specification (all nine covariances fixed at 0) and the
## specification that frees all nine, and tests them against the reported model
## (supplement S11).
##
## The four-construct model that adds positive affect is retained as a
## companion and is fitted in Section 3.
## ============================================================================

suppressPackageStartupMessages({library(lavaan); library(dplyr); library(tibble)})
options(width = 108)

raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                       show_col_types = FALSE)

V  <- c("B", "L", "C")                       # anxiety, probability, cost
NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
N_ITEMS <- c(L = 7, C = 7, B = 6)
STEM <- c(L = "pcq_pre_likelihood_%d_p%d", C = "pcq_pre_consequences_%d_p%d",
          B = "bsam_pre_speech_%d_p%d")

pmap <- lapply(V, function(v) {
  cols <- sprintf(STEM[v], seq_len(N_ITEMS[v]), 1)
  f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = raw,
           missing = "fiml", std.lv = TRUE)
  ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
  split(seq_len(N_ITEMS[v])[order(ld$est.std, decreasing = TRUE)],
        rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS[v]))
}); names(pmap) <- V
d <- tibble(pid = raw$participant_id)
for (v in V) for (t in 1:4) for (p in 1:3)
  d[[sprintf("%s%d_%d", v, t, p)]] <-
    rowMeans(raw[, sprintf(STEM[v], pmap[[v]][[as.character(p)]], t)], na.rm = FALSE)
for (v in V) {
  b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
  for (t in 1:4) for (p in 1:3)
    d[[sprintf("%s%d_%d", v, t, p)]] <- d[[sprintf("%s%d_%d", v, t, p)]] / b
}

lab_of <- function(y, x, t) if (y == x && t %in% c(1, 2)) "AR12" else paste0("T", t)

syn <- local({
  s <- c()
  for (v in V) {
    for (t in 1:4)
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("RI%s ~~ RI%s", q[1], q[2]))
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b))
  for (t in 2:4) {
    for (y in V) {
      tm <- vapply(V, function(x)
        sprintf("k%s_%s%s*w%s%d", lab_of(y, x, t - 1), y, x, x, t - 1), character(1))
      s <- c(s, paste0("w", y, t, " ~ ", paste(tm, collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
})

fit <- sem(syn, data = d, missing = "fiml", estimator = "ML")
## The reported model: the same syntax with every lagged path given one label
## across the three transitions.
syn_pooled <- gsub("k(T[123]|AR12)_", "kALL_", syn)
fit_pooled <- sem(syn_pooled, data = d, missing = "fiml", estimator = "ML")
h2_adm <- function(f) {
  S <- lavInspect(f, "cov.lv"); S <- (S + t(S)) / 2
  min(Re(eigen(S, only.values = TRUE)$values))
}
ev <- h2_adm(fit)
fm <- fitMeasures(fit, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))

cat("\n================ PRIMARY H2 MODEL ================\n")
cat("Transition-specific model (supplement Table S14):\n")
cat(sprintf("admissible: %s (min eigenvalue %.4f)\n", ev > -1e-6, ev))
cat(sprintf("chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f\n",
            fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]],
            fm[["rmsea"]], fm[["srmr"]]))

ss <- standardizedSolution(fit)

## ---- Block A: same-session (contemporaneous) associations ------------------
## Main-text Figure 2. Taken from the REPORTED model (fit_pooled) now.
ssA <- standardizedSolution(fit_pooled)
w <- ssA[ssA$op == "~~" & grepl("^w[BLC][1-4]$", ssA$lhs) &
        grepl("^w[BLC][1-4]$", ssA$rhs) & ssA$lhs != ssA$rhs, ]
blockA <- data.frame(session = as.integer(substr(w$lhs, 3, 3)),
                     construct_1 = NM[substr(w$lhs, 2, 2)],
                     construct_2 = NM[substr(w$rhs, 2, 2)],
                     r = w$est.std, se = w$se,
                     ci_lower = w$ci.lower, ci_upper = w$ci.upper, p = w$pvalue,
                     row.names = NULL)
blockA <- blockA[order(blockA$session), ]
cat("\n---- Block A: same-session associations among within-person components ----\n")
cat("     (reported model: lagged paths equal across transitions; main-text Figure 2)\n")
print(data.frame(session = blockA$session,
                 pair = paste(blockA$construct_1, "-", blockA$construct_2),
                 r = round(blockA$r, 3), se = round(blockA$se, 3),
                 p = ifelse(blockA$p < .001, "< .001", sprintf("%.3f", blockA$p))),
      row.names = FALSE)

## ---- Block B: lagged paths, per transition ---------------------------------
rows <- list()
for (t in 1:3) for (y in V) for (x in V) {
  l <- sprintf("k%s_%s%s", lab_of(y, x, t), y, x)
  r <- ss[ss$label == l & ss$op == "~" & ss$lhs == paste0("w", y, t + 1), ][1, ]
  rows[[length(rows) + 1]] <- data.frame(
    transition = sprintf("t%d to t%d", t, t + 1),
    predictor = NM[x], outcome = NM[y],
    type = if (x == y) "autoregression" else "cross-lag",
    beta = r$est.std, se = r$se, ci_lower = r$ci.lower, ci_upper = r$ci.upper,
    p = r$pvalue, tied = (x == y && t %in% c(1, 2)))
}
blockB <- do.call(rbind, rows)
## Transition-specific lagged paths (supplement Table S14), unadjusted p values.
## The Results and Figure 2 report the pooled paths printed further down.
cat("\n---- Block B: lagged paths by transition, transition-specific model (p unadjusted) ----\n")
print(data.frame(transition = blockB$transition, predictor = blockB$predictor,
                 outcome = blockB$outcome, beta = round(blockB$beta, 3),
                 p = round(blockB$p, 4)),
      row.names = FALSE)

## ---- directional asymmetry, per transition --------------------------------
cat("\n---- Directional asymmetry (Wald), per transition ----\n")
for (t in 1:3) for (pr in list(c("B", "L"), c("B", "C"))) {
  a <- sprintf("k%s_%s%s", lab_of(pr[1], pr[2], t), pr[1], pr[2])
  b <- sprintf("k%s_%s%s", lab_of(pr[2], pr[1], t), pr[2], pr[1])
  w <- try(lavTestWald(fit, constraints = paste0(a, " == ", b)), silent = TRUE)
  if (!inherits(w, "try-error"))
    cat(sprintf("  t%d->t%d  %s <-> %s: chi2(%d) = %6.3f, p = %.4f\n",
                t, t + 1, NM[pr[2]], NM[pr[1]], w$df, w$stat, w$p.value))
}
## Per-path Wald tests that a lagged path is equal across transitions, in the
## transition-specific model. Together with the likelihood-ratio test of the
## pooled against the transition-specific model (printed below) they license
## reporting a single pooled path per predictor. They are exported as well as
## printed, because the supplement quotes them. An autoregression has 1 df
## because its first two transitions are already tied.
cat("\n---- Per-path tests of equality across transitions (transition-specific model) ----\n")
h2_transition_homogeneity <- do.call(rbind, lapply(
  list(c("B", "L"), c("B", "C"), c("L", "B"), c("L", "C"), c("C", "B"), c("C", "L"),
       c("B", "B"), c("L", "L"), c("C", "C")), function(q) {
    y <- q[1]; x <- q[2]
    cc <- if (x == y) sprintf("kAR12_%s%s == kT3_%s%s", y, x, y, x)
          else sprintf("kT1_%s%s == kT2_%s%s\nkT2_%s%s == kT3_%s%s", y, x, y, x, y, x, y, x)
    wt <- lavTestWald(fit, constraints = cc)
    data.frame(path = sprintf("%s -> next-session %s", NM[x], tolower(NM[y])),
               chisq = wt$stat, df = wt$df, p = wt$p.value)
  }))
print(data.frame(path = h2_transition_homogeneity$path,
                 chisq = round(h2_transition_homogeneity$chisq, 3),
                 df = h2_transition_homogeneity$df,
                 p = round(h2_transition_homogeneity$p, 4)), row.names = FALSE)
dir.create("csv", showWarnings = FALSE)
write.csv(h2_transition_homogeneity, "csv/h2_transition_homogeneity.csv",
          row.names = FALSE)

## ---- autoregressive paths of the transition-specific model -----------------
## The pooled autoregressions, which main-text Figure 2 draws, are in
## csv/h2_v43_pooled_lagged.csv.
h2_autoregressions <- blockB[blockB$type == "autoregression",
                             c("transition", "predictor", "beta", "se",
                               "ci_lower", "ci_upper", "p", "tied")]
cat("\n---- Autoregressive paths of the transition-specific model ----\n")
print(data.frame(transition = h2_autoregressions$transition,
                 construct = h2_autoregressions$predictor,
                 beta = round(h2_autoregressions$beta, 3),
                 p = round(h2_autoregressions$p, 4),
                 tied = h2_autoregressions$tied), row.names = FALSE)
write.csv(h2_autoregressions, "csv/h2_autoregressions.csv", row.names = FALSE)

## ---------------------------------------------------------------------------
## THE REPORTED MODEL: every lagged path equal across the three transitions.
## Estimating one path separately at each of the three transitions costs
## precision: the three estimates are the same conceptual path, not three
## hypotheses, and with four occasions the transition-specific estimates are
## weakly determined. The Results report each path standardized at the
## Session 1 -> 2 transition, with that standardized estimate's p value; the
## unstandardized estimate, which is the single pooled parameter, is exported
## beside it (b, CI and p).
## ---------------------------------------------------------------------------
sp <- standardizedSolution(fit_pooled)
kp <- sp[grepl("^kALL_", sp$label) & sp$op == "~", ]
kp_all <- kp                                  # standardized at every transition
kp <- kp[!duplicated(kp$label), ]
kp$type <- ifelse(substr(kp$label, 6, 6) == substr(kp$label, 7, 7),
                  "autoregression", "cross-lag")
pu <- parameterEstimates(fit_pooled)
pu <- pu[grepl("^kALL_", pu$label) & pu$op == "~", ]; pu <- pu[match(kp$label, pu$label), ]
std_at <- function(t) kp_all$est.std[match(paste(kp$label, t + 1),
                                           paste(kp_all$label, substr(kp_all$lhs, 3, 3)))]
fmp <- fitMeasures(fit_pooled, c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic"))
evp <- h2_adm(fit_pooled)
cat("\n---- REPORTED MODEL: lagged paths equal across transitions ----\n")
cat(sprintf("admissible: %s (min eigenvalue %.4f)\n", evp > -1e-6, evp))
cat(sprintf("chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f, AIC = %.2f, BIC = %.2f\n",
            fmp[["df"]], fmp[["chisq"]], fmp[["cfi"]], fmp[["tli"]], fmp[["rmsea"]],
            fmp[["srmr"]], fmp[["aic"]], fmp[["bic"]]))
cat("Standardized at t1->t2 (beta, CI, p: Results), at t2->t3 and t3->t4,\n")
cat("and the unstandardized pooled parameter (b, CI, p):\n")
print(data.frame(predictor = NM[substr(kp$label, 7, 7)],
                 outcome = NM[substr(kp$label, 6, 6)],
                 type = kp$type, beta = round(kp$est.std, 3),
                 ci = sprintf("[%.3f, %.3f]", kp$ci.lower, kp$ci.upper),
                 p = round(kp$pvalue, 4),
                 beta_t2t3 = round(std_at(2), 3), beta_t3t4 = round(std_at(3), 3),
                 b = round(pu$est, 3),
                 b_ci = sprintf("[%.2f, %.2f]", pu$ci.lower, pu$ci.upper),
                 b_p = round(pu$pvalue, 4)), row.names = FALSE)
lr <- lavTestLRT(fit_pooled, fit)
cat(sprintf("\nLRT transition-specific vs pooled: chi2(%d) = %.2f, p = %.4f\n",
            lr$`Df diff`[2], lr$`Chisq diff`[2], lr$`Pr(>Chisq)`[2]))
cat(sprintf("AIC: transition-specific %.2f vs pooled %.2f | BIC: transition-specific %.2f vs pooled %.2f\n",
            fitMeasures(fit, "aic"), fmp[["aic"]], fitMeasures(fit, "bic"), fmp[["bic"]]))

## ---- Wald tests on the reported model --------------------------------------
## Directional asymmetry of each pair, and the two appraisals compared as
## predictors of next-session anxiety.
h2_pooled_wald <- do.call(rbind, lapply(list(
  c("kALL_BL == kALL_LB", "probability -> anxiety vs anxiety -> probability"),
  c("kALL_BC == kALL_CB", "cost -> anxiety vs anxiety -> cost"),
  c("kALL_CL == kALL_LC", "probability -> cost vs cost -> probability"),
  c("kALL_BL == kALL_BC", "probability -> anxiety vs cost -> anxiety")), function(z) {
    wt <- lavTestWald(fit_pooled, constraints = z[1])
    data.frame(test = z[2], chisq = wt$stat, df = wt$df, p = wt$p.value)
  }))
cat("\n---- Wald tests, reported model ----\n")
for (i in seq_len(nrow(h2_pooled_wald)))
  cat(sprintf("  %-50s chi2(%d) = %.2f, p = %.4f\n", h2_pooled_wald$test[i],
              h2_pooled_wald$df[i], h2_pooled_wald$chisq[i], h2_pooled_wald$p[i]))
wp <- lavTestWald(fit_pooled, constraints = "kALL_BL == kALL_LB")

## ---- Indirect path: cost -> probability -> anxiety ---------------------
## Discussion; supplement S12. Cost at one session predicts probability at the
## next, which predicts anxiety at the session after. The unstandardized
## indirect effect is the product of the two pooled parameters (kALL_LC x
## kALL_BL). The standardized indirect effect from Session s to Session s + 2 is
## the product of the two standardized paths at the transitions involved. Both
## get a Monte Carlo 95% CI: 20,000 draws of ALL free parameters from their joint
## sampling distribution; for each draw the solution is re-standardized (so the
## variances used for standardizing vary with the draw too) and the products are
## recomputed. The global random-number stream is restored afterwards, so later
## sections are unaffected. The standardized estimate is set against the sum of
## all three two-step routes from cost to anxiety (through anxiety, cost and
## probability at the middle session), which gives the share carried by
## probability.
h2_indirect <- tryCatch({
  pt_i <- parTable(fit_pooled)
  x0 <- lavaan:::lav_model_get_parameters(fit_pooled@Model)
  Vc <- vcov(fit_pooled)
  stopifnot(length(x0) == nrow(Vc))
  std_of <- function(x) {
    M <- lavaan:::lav_model_set_parameters(fit_pooled@Model, x = x)
    lavaan:::lav_standardize_all(fit_pooled,
                                 est = lavaan:::lav_model_get_parameters(M, type = "user"))
  }
  at <- function(l, t) which(pt_i$label == l & pt_i$op == "~" &
                               pt_i$lhs == paste0("w", substr(l, 6, 6), t))[1]
  ixu <- c(pt_i$free[at("kALL_LC", 2)], pt_i$free[at("kALL_BL", 2)])
  s0 <- std_of(x0)
  stopifnot(abs(s0[at("kALL_BL", 2)] -
                  sp$est.std[sp$label == "kALL_BL" & sp$lhs == "wB2"][1]) < 1e-8)
  route <- function(s, s1) {
    ind <- s[at("kALL_LC", s1 + 1)] * s[at("kALL_BL", s1 + 2)]
    tot <- ind + s[at("kALL_BC", s1 + 1)] * s[at("kALL_BB", s1 + 2)] +
      s[at("kALL_CC", s1 + 1)] * s[at("kALL_BC", s1 + 2)]
    c(ind, tot)
  }
  keep <- if (exists(".Random.seed", envir = .GlobalEnv))
    get(".Random.seed", envir = .GlobalEnv) else NULL
  set.seed(20261114)
  dr <- MASS::mvrnorm(20000, x0, Vc)
  if (is.null(keep)) rm(".Random.seed", envir = .GlobalEnv) else
    assign(".Random.seed", keep, envir = .GlobalEnv)
  ab <- dr[, ixu[1]] * dr[, ixu[2]]
  sd_draws <- t(apply(dr, 1, function(x) {
    s <- std_of(x); c(route(s, 1)[1], route(s, 2)[1]) }))
  ci <- function(z) unname(quantile(z, c(.025, .975), na.rm = TRUE))
  pmc <- function(z) 2 * min(mean(z <= 0, na.rm = TRUE), mean(z >= 0, na.rm = TRUE))
  std_rows <- do.call(rbind, lapply(1:2, function(s1) {
    r0 <- route(s0, s1)
    data.frame(quantity = sprintf("standardized, Session %d to %d", s1, s1 + 2),
               estimate = r0[1], ci_lower = ci(sd_draws[, s1])[1],
               ci_upper = ci(sd_draws[, s1])[2], p_mc = pmc(sd_draws[, s1]),
               total_two_step = r0[2], share_through_probability = r0[1] / r0[2],
               n_draws_used = sum(!is.na(sd_draws[, s1])))
  }))
  rbind(data.frame(quantity = "unstandardized product of the pooled paths",
                   estimate = unname(x0[ixu[1]] * x0[ixu[2]]),
                   ci_lower = ci(ab)[1], ci_upper = ci(ab)[2], p_mc = pmc(ab),
                   total_two_step = NA, share_through_probability = NA,
                   n_draws_used = length(ab)),
        std_rows)
}, error = function(e) { message("indirect path skipped: ", conditionMessage(e)); NULL })
if (!is.null(h2_indirect)) {
  cat("\n---- indirect path cost -> probability -> anxiety (supplement S12) ----\n")
  print(data.frame(h2_indirect[1], lapply(h2_indirect[-1], function(z) round(z, 4))),
        row.names = FALSE)
}

## ---- random intercepts of the reported model -------------------------------
ri <- subset(parameterEstimates(fit_pooled), op == "~~" & lhs == rhs & grepl("^RI", lhs))
cat("\n---- Random-intercept variances (unstandardized), reported model ----\n")
print(data.frame(construct = NM[substr(ri$lhs, 3, 3)], variance = round(ri$est, 3),
                 se = round(ri$se, 3), p = round(ri$pvalue, 4)), row.names = FALSE)
ric <- sp[sp$op == "~~" & grepl("^RI", sp$lhs) & grepl("^RI", sp$rhs) & sp$lhs != sp$rhs, ]
cat("\n---- Random-intercept correlations, reported model ----\n")
print(data.frame(pair = paste(NM[substr(ric$lhs, 3, 3)], "-", NM[substr(ric$rhs, 3, 3)]),
                 r = round(ric$est.std, 3), p = round(ric$pvalue, 4)), row.names = FALSE)

## ---------------------------------------------------------------------------
## INITIAL-CONDITION SPECIFICATION (Andersen, 2022). Supplement S11.
## The conventional RI-CLPM fixes the covariance of each random intercept with
## the Session 1 within-person components to zero. Three specifications are
## compared, all with the lagged paths equal across transitions:
##   conventional  all nine covariances fixed at 0 (the model reported in earlier versions)
##   A             each random intercept covaries with its OWN construct's
##                 Session 1 component (3 free): the reported model
##   B             all nine covariances free
## and the transition-specific forms of A (`fit`, above) and B.
## ---------------------------------------------------------------------------
syn_ic <- function(s, mode) {        # mode "none": conventional; "all": B
  L <- strsplit(s, "\n")[[1]]
  i <- grepl("^RI[BLC] ~~ (0\\*)?w[BLC]1$", L)
  stopifnot(sum(i) == 9)
  L[i] <- sub("~~ (0\\*)?w", if (mode == "none") "~~ 0*w" else "~~ w", L[i])
  paste(L, collapse = "\n")
}
IC <- list(
  "Conventional, pooled (no covariance free)"          =
    sem(syn_ic(syn_pooled, "none"), data = d, missing = "fiml", estimator = "ML"),
  "A, pooled (own-construct covariances free): reported" = fit_pooled,
  "A, transition-specific"                             = fit,
  "B, pooled (all nine covariances free)"              =
    sem(syn_ic(syn_pooled, "all"), data = d, missing = "fiml", estimator = "ML"),
  "B, transition-specific"                             =
    suppressWarnings(sem(syn_ic(syn, "all"), data = d, missing = "fiml", estimator = "ML")))
h2_ic_models <- do.call(rbind, lapply(names(IC), function(n) {
  f <- IC[[n]]
  if (!lavInspect(f, "converged"))
    return(data.frame(model = n, npar = NA, chisq = NA, df = NA, cfi = NA, tli = NA,
                      rmsea = NA, srmr = NA, aic = NA, bic = NA, admissible = FALSE,
                      min_eigenvalue = NA))
  m <- fitMeasures(f, c("npar", "chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic"))
  e <- h2_adm(f)
  data.frame(model = n, npar = m[["npar"]], chisq = m[["chisq"]], df = m[["df"]],
             cfi = m[["cfi"]], tli = m[["tli"]], rmsea = m[["rmsea"]], srmr = m[["srmr"]],
             aic = m[["aic"]], bic = m[["bic"]],
             admissible = lavInspect(f, "converged") && e > -1e-6, min_eigenvalue = e)
}))
cat("\n\n---- initial-condition specifications (supplement S11) ----\n")
print(data.frame(model = h2_ic_models$model,
                 chisq = round(h2_ic_models$chisq, 2), df = h2_ic_models$df,
                 cfi = round(h2_ic_models$cfi, 3), tli = round(h2_ic_models$tli, 3),
                 rmsea = round(h2_ic_models$rmsea, 3), srmr = round(h2_ic_models$srmr, 3),
                 aic = round(h2_ic_models$aic, 2), bic = round(h2_ic_models$bic, 2),
                 admissible = h2_ic_models$admissible), row.names = FALSE)
ic_lrt <- function(restricted, general, label) {
  z <- lavTestLRT(IC[[restricted]], IC[[general]])
  data.frame(test = label, chisq = z$`Chisq diff`[2], df = z$`Df diff`[2],
             p = z$`Pr(>Chisq)`[2])
}
h2_ic_tests <- rbind(
  ic_lrt(1, 2, "A pooled vs conventional pooled (the three own-construct covariances)"),
  ic_lrt(2, 4, "B pooled vs A pooled (the six cross-construct covariances)"),
  ic_lrt(2, 3, "A transition-specific vs A pooled (equality across transitions)"))
cat("\nLikelihood-ratio tests:\n")
for (i in seq_len(nrow(h2_ic_tests)))
  cat(sprintf("  %-72s chi2(%d) = %.2f, p = %.4f\n", h2_ic_tests$test[i],
              h2_ic_tests$df[i], h2_ic_tests$chisq[i], h2_ic_tests$p[i]))
ic_cov <- function(f, tag) {
  z <- standardizedSolution(f)
  z <- z[z$op == "~~" & grepl("^RI", z$lhs) & grepl("^w[BLC]1$", z$rhs) & z$se > 0, ]
  data.frame(model = tag, random_intercept = NM[substr(z$lhs, 3, 3)],
             session1_component = NM[substr(z$rhs, 2, 2)],
             r = z$est.std, se = z$se, p = z$pvalue, row.names = NULL)
}
h2_ic_cov <- rbind(ic_cov(fit_pooled, "A, pooled (reported)"),
                   ic_cov(fit, "A, transition-specific"),
                   ic_cov(IC[[4]], "B, pooled"))
cat("\nCovariance of each random intercept with a Session 1 within-person component\n")
cat("(standardized):\n")
print(data.frame(h2_ic_cov[, 1:3], r = round(h2_ic_cov$r, 3), se = round(h2_ic_cov$se, 3),
                 p = round(h2_ic_cov$p, 4)), row.names = FALSE)
## The pooled lagged paths under the three specifications, standardized at
## t1 -> t2 (beta, p) and unstandardized (b, p).
ic_paths <- function(f, tag) {
  z <- standardizedSolution(f); z <- z[grepl("^kALL_", z$label) & z$op == "~", ]
  z <- z[!duplicated(z$label), ]
  u <- parameterEstimates(f); u <- u[grepl("^kALL_", u$label) & u$op == "~", ]
  u <- u[match(z$label, u$label), ]
  data.frame(specification = tag, predictor = NM[substr(z$label, 7, 7)],
             outcome = NM[substr(z$label, 6, 6)], beta = z$est.std, p = z$pvalue,
             b = u$est, b_se = u$se, b_p = u$pvalue, row.names = NULL)
}
h2_ic_paths <- rbind(ic_paths(IC[[1]], "conventional"), ic_paths(fit_pooled, "A (reported)"),
                     ic_paths(IC[[4]], "B"))
cat("\nPooled lagged paths under the three specifications (beta standardized at t1->t2):\n")
print(data.frame(h2_ic_paths[, 1:3], beta = round(h2_ic_paths$beta, 3),
                 p = round(h2_ic_paths$p, 4), b = round(h2_ic_paths$b, 3),
                 b_p = round(h2_ic_paths$b_p, 4)), row.names = FALSE)
ic_riv <- function(f, tag) {
  z <- subset(parameterEstimates(f), op == "~~" & lhs == rhs & grepl("^RI", lhs))
  data.frame(specification = tag, construct = NM[substr(z$lhs, 3, 3)], variance = z$est,
             se = z$se, p = z$pvalue, row.names = NULL)
}
h2_ic_riv <- rbind(ic_riv(IC[[1]], "conventional"), ic_riv(fit_pooled, "A (reported)"),
                   ic_riv(IC[[4]], "B"))
cat("\nRandom-intercept variances (unstandardized) under the three specifications:\n")
print(data.frame(h2_ic_riv[, 1:2], variance = round(h2_ic_riv$variance, 3),
                 se = round(h2_ic_riv$se, 3), p = round(h2_ic_riv$p, 4)), row.names = FALSE)
wc <- lavTestWald(IC[[1]], constraints = "kALL_BL == kALL_LB")
cat(sprintf("\nConventional specification, asymmetry probability <-> anxiety: chi2(%d) = %.2f, p = %.4f\n",
            wc$df, wc$stat, wc$p.value))

## ---------------------------------------------------------------------------
## EQUALITY ON THE STANDARDIZED SCALE (sensitivity; supplement S11).
## The reported model holds each lagged path equal across transitions on the
## UNSTANDARDIZED scale, the scale of the model's parameters, so its standardized
## values differ slightly by transition. Here the paths are held equal on the
## standardized scale instead (same degrees of freedom), in two ways:
##   (a) maximum likelihood with the within-person components given unit variance
##       at every occasion through nonlinear constraints, so that the lagged
##       coefficients among them are standardized coefficients;
##   (b) a fixed-point solution: starting from the reported model, each
##       transition's unstandardized path is tied to the first transition's by
##       the ratio of the current within-person standard deviations, the model is
##       refitted and the ratios updated until the standardized values agree.
##       Its standard errors treat those ratios as known, so its p values are
##       approximate.
## Skipped in the complete-case pass.
## ---------------------------------------------------------------------------
h2_std_eq <- NULL
if (!nzchar(Sys.getenv("PCQ_SENSITIVITY"))) {
  cat("\n\n---- lagged paths equal on the STANDARDIZED scale (supplement S11) ----\n")
  se_k <- function(y, x) sprintf("g_%s%s", y, x)
  se_R <- function(t, a, b) {
    if (a == b) return("1"); qq <- V[sort(match(c(a, b), V))]
    if (t == 1) sprintf("c1_%s%s", qq[1], qq[2]) else sprintf("r%d_%s%s", t, qq[1], qq[2])
  }
  syn_std <- local({
    s <- c()
    for (v in V) {
      for (t in 1:4)
        s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                          v, t, v, t, v, v, t, v, v, t),
                  sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                  sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                  sprintf("%s%d_3 ~ i%s3*1", v, t, v))
      for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
        s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
      s <- c(s, sprintf("F%s1 ~ 0*1", v))
      for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
      s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
      for (t in 1:4) s <- c(s, sprintf("w%s%d =~ NA*F%s%d + s%s%d*F%s%d", v, t, v, t, v, t, v, t),
                               sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
      s <- c(s, sprintf("w%s1 ~~ 1*w%s1", v, v))
      for (t in 2:4) s <- c(s, sprintf("w%s%d ~~ u%s%d*w%s%d", v, t, v, t, v, t))
    }
    for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("RI%s ~~ RI%s", q[1], q[2]))
    for (a in V) for (b in V) s <- c(s, ri_t1(a, b))
    for (t in 2:4) {
      for (y in V)
        s <- c(s, paste0("w", y, t, " ~ ",
               paste(sprintf("%s*w%s%d", vapply(V, function(x) se_k(y, x), ""), V, t - 1),
                     collapse = " + ")))
      for (q in combn(V, 2, simplify = FALSE))
        s <- c(s, sprintf("w%s%d ~~ c%d_%s%s*w%s%d", q[1], t, t, q[1], q[2], q[2], t))
    }
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("w%s1 ~~ c1_%s%s*w%s1", q[1], q[1], q[2], q[2]))
    ## unit variance of every endogenous within-person component
    for (t in 2:4) {
      ex <- function(y, y2) paste(unlist(lapply(V, function(x) lapply(V, function(x2)
        sprintf("%s*%s*%s", se_k(y, x), se_k(y2, x2), se_R(t - 1, x, x2))))), collapse = " + ")
      for (y in V) s <- c(s, sprintf("u%s%d == 1 - (%s)", y, t, ex(y, y)))
      if (t < 4) for (q in combn(V, 2, simplify = FALSE))
        s <- c(s, sprintf("r%d_%s%s := %s + c%d_%s%s", t, q[1], q[2], ex(q[1], q[2]), t, q[1], q[2]))
    }
    paste(s, collapse = "\n")
  })
  fit_std_ml <- try(suppressWarnings(sem(syn_std, data = d, missing = "fiml", estimator = "ML",
                    control = list(iter.max = 20000, eval.max = 40000))), silent = TRUE)
  ## (b) fixed-point solution from the reported model
  syn27 <- local({
    L <- strsplit(gsub("kAR12_", "kT1_", syn), "\n")[[1]]
    ifelse(grepl("^w[BLC]3 ~", L), gsub("kT1_(BB|LL|CC)", "kT2_\\1", L), L)
  })
  fit_std_fp <- fit_pooled; fp_spread <- NA_real_; fp_iter <- 0L
  for (fp_iter in 1:40) {
    Sw <- lavInspect(fit_std_fp, "cov.lv")
    sdw <- function(v, t) sqrt(Sw[sprintf("w%s%d", v, t), sprintf("w%s%d", v, t)])
    cons <- c()
    for (y in V) for (x in V) for (t in 2:3)
      cons <- c(cons, sprintf("kT%d_%s%s == %.10f*kT1_%s%s", t, y, x,
                              (sdw(y, t + 1) / sdw(x, t)) / (sdw(y, 2) / sdw(x, 1)), y, x))
    fit_std_fp <- sem(paste(c(syn27, cons), collapse = "\n"), data = d, missing = "fiml",
                      estimator = "ML")
    zf <- standardizedSolution(fit_std_fp); zf <- zf[grepl("^kT", zf$label) & zf$op == "~", ]
    fp_spread <- max(tapply(zf$est.std, sub("kT[123]_", "", zf$label), function(z) diff(range(z))))
    if (fp_spread < 1e-4) break
  }
  se_row <- function(f, tag) {
    if (inherits(f, "try-error") || !lavInspect(f, "converged"))
      return(data.frame(solution = tag, chisq = NA, df = NA, cfi = NA, rmsea = NA, srmr = NA,
                        aic = NA, bic = NA, admissible = FALSE, min_eigenvalue = NA))
    m <- fitMeasures(f, c("chisq", "df", "cfi", "rmsea", "srmr", "aic", "bic")); e <- h2_adm(f)
    data.frame(solution = tag, chisq = m[["chisq"]], df = m[["df"]], cfi = m[["cfi"]],
               rmsea = m[["rmsea"]], srmr = m[["srmr"]], aic = m[["aic"]], bic = m[["bic"]],
               admissible = e > -1e-6, min_eigenvalue = e)
  }
  h2_std_eq <- rbind(se_row(fit_pooled, "reported: equal on the unstandardized scale"),
                     se_row(fit_std_ml, "standardized scale, maximum likelihood"),
                     se_row(fit_std_fp, "standardized scale, fixed-point solution"))
  print(data.frame(solution = h2_std_eq$solution, chisq = round(h2_std_eq$chisq, 2),
                   df = h2_std_eq$df, cfi = round(h2_std_eq$cfi, 3),
                   rmsea = round(h2_std_eq$rmsea, 3), srmr = round(h2_std_eq$srmr, 3),
                   aic = round(h2_std_eq$aic, 2), bic = round(h2_std_eq$bic, 2),
                   admissible = h2_std_eq$admissible), row.names = FALSE)
  cat(sprintf("fixed-point solution: %d iterations, largest remaining difference in a standardized path across transitions %.5f\n",
              fp_iter, fp_spread))
  zf1 <- zf[grepl("^kT1_", zf$label), ]
  h2_std_eq_paths <- data.frame(
    predictor = NM[substr(zf1$label, 6, 6)], outcome = NM[substr(zf1$label, 5, 5)],
    beta_fixed_point = zf1$est.std, p_fixed_point = zf1$pvalue,
    beta_reported = kp$est.std[match(sub("kT1_", "kALL_", zf1$label), kp$label)],
    p_reported = kp$pvalue[match(sub("kT1_", "kALL_", zf1$label), kp$label)], row.names = NULL)
  if (!inherits(fit_std_ml, "try-error") && lavInspect(fit_std_ml, "converged")) {
    gm <- parameterEstimates(fit_std_ml); gm <- gm[grepl("^g_", gm$label) & gm$op == "~", ]
    gm <- gm[!duplicated(gm$label), ]
    h2_std_eq_paths$beta_ml <- gm$est[match(sub("kT1_", "g_", zf1$label), gm$label)]
  }
  cat("Standardized lagged paths (fixed-point p values are approximate):\n")
  print(data.frame(h2_std_eq_paths[, 1:2],
                   lapply(h2_std_eq_paths[, -(1:2)], function(z) round(z, 4))), row.names = FALSE)
  write.csv(h2_std_eq, "csv/h2_standardized_equality.csv", row.names = FALSE)
  write.csv(h2_std_eq_paths, "csv/h2_standardized_equality_paths.csv", row.names = FALSE)
}

if (!dir.exists("csv")) dir.create("csv")
write.csv(data.frame(predictor = NM[substr(kp$label, 7, 7)],
                     outcome = NM[substr(kp$label, 6, 6)], type = kp$type,
                     beta = kp$est.std, se = kp$se, ci_lower = kp$ci.lower,
                     ci_upper = kp$ci.upper, p = kp$pvalue,
                     beta_t2t3 = std_at(2), beta_t3t4 = std_at(3),
                     b = pu$est, b_se = pu$se, b_ci_lower = pu$ci.lower,
                     b_ci_upper = pu$ci.upper, b_p = pu$pvalue),
          "csv/h2_v43_pooled_lagged.csv", row.names = FALSE)
write.csv(blockA, "csv/h2_v43_table1_blockA_contemporaneous.csv", row.names = FALSE)
write.csv(blockB, "csv/h2_v43_table1_blockB_lagged.csv", row.names = FALSE)
write.csv(h2_pooled_wald, "csv/h2_pooled_wald_tests.csv", row.names = FALSE)
if (!is.null(h2_indirect))
  write.csv(h2_indirect, "csv/h2_indirect_cost_probability_anxiety.csv", row.names = FALSE)
write.csv(h2_ic_models, "csv/h2_initial_condition_models.csv", row.names = FALSE)
write.csv(h2_ic_tests,  "csv/h2_initial_condition_tests.csv",  row.names = FALSE)
write.csv(h2_ic_cov,    "csv/h2_initial_condition_covariances.csv", row.names = FALSE)
write.csv(h2_ic_paths,  "csv/h2_initial_condition_paths.csv",  row.names = FALSE)
write.csv(h2_ic_riv,    "csv/h2_initial_condition_ri_variances.csv", row.names = FALSE)
saveRDS(list(fit = fit, fit_pooled = fit_pooled, blockA = blockA,
             blockB = blockB, pooled = kp, data = d, syntax = syn,
             syntax_pooled = syn_pooled, wald_pooled = h2_pooled_wald,
             ic_models = h2_ic_models, ic_tests = h2_ic_tests, ic_cov = h2_ic_cov,
             ic_paths = h2_ic_paths, ri_var = ri, ri_cor = ric,
             homogeneity = h2_transition_homogeneity,
             fit_conventional = IC[[1]], std_eq = h2_std_eq, indirect = h2_indirect),
        "sem_h2_primary_v43.rds")
cat("\nWrote csv/h2_v43_*.csv, csv/h2_pooled_wald_tests.csv, csv/h2_initial_condition_*.csv\n")
cat("and sem_h2_primary_v43.rds\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 6 - Aim 2, second part: nested build predicting next-session anxiety\n")
cat("## the model behind main-text Table 1; supplement S10\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 — H2, second part: nested build predicting NEXT-SESSION pre-speech
## state anxiety.
##
## Sequence (supervisor-specified):
##   1  autoregression only            previous pre-speech anxiety
##   2  + pre -> post change           in-session change in probability and cost
##   3  + post -> pre change           across-session change in each
##   4  + entry levels                 pre-speech probability and cost
##   5  + (pre -> post) x entry        does the effect of in-session change
##                                     depend on where the session started?
##
## Pre -> pre change is deliberately NOT used: it equals in-session change plus
## across-session change exactly, so a model containing all three is rank
## deficient (verified below).
##
## The best model is chosen on AIC/BIC with sequential likelihood-ratio tests,
## and step 5 is dropped if the interactions are not significant.
##
## ESTIMAND WARNING, carried into the manuscript as a limitation: across-session
## change (post of session t to pre of session t+1) ENDS at the outcome
## occasion. It therefore contains the same pre-speech assessment that the
## outcome is measured alongside, and is a concurrent change-change coupling
## rather than a prospective prediction. Only in-session change is fully lagged.
## ============================================================================

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(tibble)
  library(lme4); library(lmerTest)
})
options(width = 108)

raw <- read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                show_col_types = FALSE)

g <- function(stem, s) raw[[sprintf(stem, s)]]
trans <- bind_rows(lapply(1:3, function(s) tibble(
  pid = raw$participant_id, trans = s,
  entry_L = g("pcq_pre_likelihood_p%d_total", s),
  entry_C = g("pcq_pre_consequences_p%d_total", s),
  entry_B = g("bsam_pre_speech_total_p%d", s) * 6,
  post_L  = g("pcq_post_likelihood_p%d_total", s),
  post_C  = g("pcq_post_consequences_p%d_total", s),
  next_L  = g("pcq_pre_likelihood_p%d_total", s + 1),
  next_C  = g("pcq_pre_consequences_p%d_total", s + 1),
  y       = g("bsam_pre_speech_total_p%d", s + 1) * 6))) |>
  mutate(in_L = post_L - entry_L, in_C = post_C - entry_C,
         ax_L = next_L - post_L, ax_C = next_C - post_C,
         pp_L = next_L - entry_L, pp_C = next_C - entry_C)

cat("Rank check: in-session + across-session equals pre-to-pre exactly?\n")
cat(sprintf("  max |(in + ax) - pp| = %.12f   correlation = %.12f\n",
            max(abs((trans$in_L + trans$ax_L) - trans$pp_L), na.rm = TRUE),
            cor(trans$in_L + trans$ax_L, trans$pp_L, use = "complete.obs")))
cat("  -> pre-to-pre change is excluded; any two of the three span the same space.\n")

ZC <- c("entry_L", "entry_C", "entry_B", "in_L", "in_C", "ax_L", "ax_C")
d <- trans |>
  mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(ZC))
cat(sprintf("\nAnalytic set: %d transitions from %d participants\n",
            nrow(d), n_distinct(d$pid)))

fitm <- function(rhs, label) {
  m <- lmer(as.formula(paste("y ~", rhs, "+ (1 | pid)")), data = d, REML = FALSE,
            control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5)))
  list(label = label, fit = m, rhs = rhs)
}

steps <- list(
  fitm("entry_B", "1. autoregression only"),
  fitm("entry_B + in_L + in_C", "2. + in-session change (pre to post)"),
  fitm("entry_B + in_L + in_C + ax_L + ax_C", "3. + across-session change (post to pre)"),
  fitm("entry_B + in_L + in_C + ax_L + ax_C + entry_L + entry_C", "4. + entry levels"),
  fitm(paste("entry_B + in_L + in_C + ax_L + ax_C + entry_L + entry_C +",
             "in_L:entry_L + in_C:entry_C"), "5. + in-session change x entry level")
)

cat("\n---- Model comparison ----\n")
cmp <- data.frame(
  step = sapply(steps, `[[`, "label"),
  npar = sapply(steps, function(s) attr(logLik(s$fit), "df")),
  AIC  = round(sapply(steps, function(s) AIC(s$fit)), 1),
  BIC  = round(sapply(steps, function(s) BIC(s$fit)), 1))
cmp$dAIC <- round(cmp$AIC - min(cmp$AIC), 1)
cmp$dBIC <- round(cmp$BIC - min(cmp$BIC), 1)
print(cmp, row.names = FALSE)

cat("\n---- Sequential likelihood-ratio tests ----\n")
for (i in 2:length(steps)) {
  a <- anova(steps[[i - 1]]$fit, steps[[i]]$fit)
  cat(sprintf("  step %d vs %d: chi2(%d) = %6.2f, p = %.4f\n",
              i - 1, i, a$Df[2], a$Chisq[2], a$`Pr(>Chisq)`[2]))
}

cat("\n---- Coefficients at each step ----\n")
for (s in steps) {
  co <- summary(s$fit)$coefficients
  co <- co[rownames(co) != "(Intercept)", , drop = FALSE]
  cat("\n", s$label, "\n", sep = "")
  print(data.frame(term = rownames(co), b = round(co[, "Estimate"], 3),
                   se = round(co[, "Std. Error"], 3),
                   p = round(co[, "Pr(>|t|)"], 4)), row.names = FALSE)
}

## ---- choose ---------------------------------------------------------------
int_p <- summary(steps[[5]]$fit)$coefficients
int_p <- int_p[grepl(":", rownames(int_p)), "Pr(>|t|)"]
lrt5  <- anova(steps[[4]]$fit, steps[[5]]$fit)
cat(sprintf("\nInteraction step: individual p = %s; joint chi2(%d) = %.2f, p = %.4f\n",
            paste(sprintf("%.3f", int_p), collapse = ", "),
            lrt5$Df[2], lrt5$Chisq[2], lrt5$`Pr(>Chisq)`[2]))
keep_int <- lrt5$`Pr(>Chisq)`[2] < .05
cat(sprintf("  -> interactions %s\n",
            if (keep_int) "RETAINED" else "DROPPED (not significant)"))

cand <- if (keep_int) steps else steps[1:4]
best <- cand[[which.min(sapply(cand, function(s) BIC(s$fit)))]]
cat(sprintf("\nBEST MODEL by BIC: %s\n", best$label))
co <- summary(best$fit)$coefficients
co <- co[rownames(co) != "(Intercept)", , drop = FALSE]
tab <- data.frame(term = rownames(co), b = co[, "Estimate"], se = co[, "Std. Error"],
                  df = co[, "df"], t = co[, "t value"], p = co[, "Pr(>|t|)"])
ci <- confint(best$fit, method = "Wald", parm = rownames(co))
tab$ci_low <- ci[, 1]; tab$ci_high <- ci[, 2]
tab$p_BH <- p.adjust(tab$p, "BH")
print(tab |> mutate(across(where(is.numeric), ~ round(., 4))), row.names = FALSE)

cat(sprintf("\nMarginal/conditional pseudo-R2 not reported; residual SD = %.2f\n",
            sigma(best$fit)))

if (!dir.exists("csv")) dir.create("csv")
write.csv(cmp, "csv/h2_nested_model_comparison.csv", row.names = FALSE)
write.csv(tab, "csv/h2_nested_best_model.csv", row.names = FALSE)
saveRDS(list(steps = lapply(steps, `[[`, "fit"), best = best$fit,
             comparison = cmp, best_table = tab, data = d),
        "h2_nested_build.rds")
cat("\nWrote csv/h2_nested_model_comparison.csv, csv/h2_nested_best_model.csv,",
    "h2_nested_build.rds\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 7 - Figure 2 and its positive-affect companion\n")
cat("## figures/figure_riclpm_freed_anx_all (main-text Figure 2)\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 — Figures: the three-construct pre-speech RI-CLPM.
##
## Two versions, identical in every other respect:
##   1. state anxiety, probability, cost
##        figure_riclpm_freed_anx_all.{png,pdf}     scheme "all" (every lagged
##                                                  path equal across the
##                                                  transitions): the reported
##                                                  model, main-text Figure 2
##        figure_riclpm_freed_anx_arfree.{png,pdf}  scheme "arfree": the
##                                                  transition-specific model
##        figure_riclpm_freed_anx.{png,pdf}         scheme "pooled"
##   2. positive affect, probability, cost (the companion)
##        figure_riclpm_freed_pa.{png,pdf}          scheme "pooled", the only
##                                                  admissible one for it
## Row order in both: the affect measure first, then probability, then cost.
##
## Layout . One diagram drawn at the printed size, 6.5 in
## wide (300 dpi PNG and a PDF with embedded fonts). No title and no
## explanatory text inside the image: both belong in the APA caption and figure
## note, and run() prints the model-specific numbers the note quotes.
##   left   Between person. One random intercept (RI) per construct, with its
##          variance and its correlations with the other RIs. Each RI loads,
##          with the loading fixed at 1, on its construct's four occasion
##          scores (score = RI + w, the RI-CLPM decomposition); the loadings
##          are not drawn, the note states them.
##   right  Within person, one column per occasion t1-t4. Inside each column,
##          the same-session correlations among the within-person components
##          (t1: the correlations; t2-t4: residual correlations, net of the
##          lagged paths), matching main-text Figure 2. Between the columns,
##          the autoregressive and cross-lagged paths, standardized.
## The outer pair's same-session correlation (top row with bottom row) is an arc
## around the middle node. It leaves the top node near its bottom center so that
## it does not run along the long diagonal paths, and it crosses only the three
## paths entering the middle node from the left, which no layout can avoid.
##
## Design notes
##   * every estimate sits ON its own arrow in a knockout box, at a point
##     between the places where other arrows cross that arrow, so no label can
##     be read against the wrong path. check_layout() reports any label that
##     overlaps another label or a node, or lies on a crossing path.
##   * scheme "arfree" only: the tied t1->t2 and t2->t3 autoregressions are
##     marked with a dagger. Under scheme "all" nothing is marked, because
##     every lagged path is equal across the transitions.
##   * scheme "all": the covariance of each random intercept with its own
##     Session 1 within-person component  is drawn as a double-headed arrow
##     between the two ; note_numbers() prints it as well
##   * p < .05 (unadjusted): black, bold label with stars. Nonsignificant:
##     thin, pale gray, gray label. Same convention throughout.
##
## Supplement Figure S2 is drawn at the end of this section in the same style,
## from the four-construct model that Section 3 fits and saves.
## ============================================================================

suppressPackageStartupMessages({library(lavaan); library(dplyr); library(tibble)})

raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                       show_col_types = FALSE)

N_ITEMS <- c(L = 7, C = 7, B = 6, P = 5)
STEM <- c(L = "pcq_pre_likelihood_%d_p%d", C = "pcq_pre_consequences_%d_p%d",
          B = "bsam_pre_speech_%d_p%d",    P = "panas_pre_speech_%d_p%d")
LABEL <- c(L = "PCQ\nProbability", C = "PCQ\nCost",
           B = "State\nanxiety",  P = "Positive\naffect")

## ---------------------------------------------------------------------------
## measurement layer, identical to the main analysis
## ---------------------------------------------------------------------------
make_data <- function(V) {
  pmap <- lapply(V, function(v) {
    cols <- sprintf(STEM[v], seq_len(N_ITEMS[v]), 1)
    f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = raw,
             missing = "fiml", std.lv = TRUE)
    ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
    split(seq_len(N_ITEMS[v])[order(ld$est.std, decreasing = TRUE)],
          rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS[v]))
  }); names(pmap) <- V
  d <- tibble(pid = raw$participant_id)
  for (v in V) for (t in 1:4) for (p in 1:3)
    d[[sprintf("%s%d_%d", v, t, p)]] <-
      rowMeans(raw[, sprintf(STEM[v], pmap[[v]][[as.character(p)]], t)], na.rm = FALSE)
  for (v in V) {
    b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
    for (t in 1:4) for (p in 1:3)
      d[[sprintf("%s%d_%d", v, t, p)]] <- d[[sprintf("%s%d_%d", v, t, p)]] / b
  }
  d
}

## Which paths share an estimate. Three schemes are used:
##   "all"     every lagged path equal across the three transitions (9 of 27
##             lagged parameters): the reported model and main-text Figure 2.
##   "arfree"  every lagged path free per transition EXCEPT the Session 1 -> 2
##             autoregressions, which are tied to Session 2 -> 3.
##             24 of 27 lagged parameters. Admissible with state anxiety only.
##   "pooled"  the first two transitions share one set of estimates, the third
##             has its own. 18 of 27. Admissible with BOTH affect measures, so
##             it is the scheme that makes the two figures comparable.
SCHEME <- "pooled"   # set per call by run()
## Scheme "all" (main-text Figure 2) also draws the covariance of each
## random intercept with its own Session 1 within-person component, as a
## double-headed arrow across the between | within divider; the within-person
## columns start IC_SHIFT further right to make room for it.
IC_SHIFT <- 0.22
XS_BASE <- NULL      # set after the geometry block
lab_of <- function(y, x, t) {
  if (SCHEME == "all") return("ALL")
  if (SCHEME == "arfree")
    return(if (y == x && t %in% c(1, 2)) "AR12" else paste0("T", t))
  if (t == 3) "LATE" else "EARLY"
}

build <- function(V, drop_cost_ri = FALSE) {
  s <- c()
  for (v in V) {
    for (t in 1:4)
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
  }
  if (drop_cost_ri) s <- c(s, "RIC ~~ 0*RIC")
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1],
                      if (drop_cost_ri && "C" %in% q) "0*" else "", q[2]))
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b, if (drop_cost_ri) "C" else character(0)))
  for (t in 2:4) {
    for (y in V) {
      tm <- vapply(V, function(x)
        sprintf("k%s_%s%s*w%s%d", lab_of(y, x, t - 1), y, x, x, t - 1), character(1))
      s <- c(s, paste0("w", y, t, " ~ ", paste(tm, collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

## ---------------------------------------------------------------------------
## geometry. The figure is drawn at its printed size: 6.5 in wide, one plot
## unit = one inch, device pointsize 8 (cex = 1 is 8 pt on the page).
##   left   between person: the random intercepts, one per row
##   right  within person: columns XS for t1-t4, rows YS for the three
##          constructs (affect measure, probability, cost)
## ---------------------------------------------------------------------------
FIG_W <- 6.5
RX  <- 0.29; RY  <- 0.14                  # within-person nodes
XR  <- 0.80; RXR <- 0.38; RYR <- 0.21     # random-intercept nodes
SEP <- 1.30                               # between | within divider
XS  <- seq(SEP + 0.22 + RX, FIG_W - 0.03 - RX, length.out = 4)
XS_BASE <- XS
xs_for <- function(scheme)      # column positions of the within-person nodes
  if (scheme == "all") seq(SEP + 0.22 + IC_SHIFT + RX, FIG_W - 0.03 - RX, length.out = 4) else XS_BASE
ROW <- 0.80
YS  <- 0.06 + RY + c(2, 1, 0) * ROW
Y_T <- YS[1] + RY + 0.15                  # t1 ... t4
Y_H <- Y_T + 0.19                         # Between person / Within person
FIG_H <- Y_H + 0.10
VX    <- 0.09     # x offset of the neighboring-row same-session arrows
A0    <- 263      # where the outer same-session arc leaves the top node (deg)
APEX  <- 0.075    # how far that arc clears the middle node
ARC_T <- 0.74     # where along that arc its estimate sits
NODE_CEX <- 0.9
SHORT <- c(L = "Probability", C = "Cost", B = "Anxiety", P = "Pos. affect")
## Where each lagged estimate sits along its arrow, as a fraction from the
## source node (rows: source row, columns: target row). Every fraction lies
## between the points where other arrows cross that arrow.
LAGF <- matrix(c(0.50, 0.30, 0.37,
                 0.70, 0.50, 0.30,
                 0.63, 0.30, 0.50), 3, byrow = TRUE)

fmt   <- function(b)                         # true minus sign, no leading zero
  sub("^-", "\u2212", sub("^(-?)0\\.", "\\1.", sprintf("%.2f", b)))
fmt_v <- function(b) sprintf("%.2f", b)      # variances keep the leading zero
stars <- function(p) if (is.na(p)) "" else
  if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""

## significant = black and bold, nonsignificant = pale gray (all panels)
COL_SIG <- "black"; COL_NS_LINE <- "grey72"; COL_NS_TXT <- "grey50"
BAND <- "grey93"                    # pooled scheme: the shared-estimate band

## Everything drawn is registered so that check_layout() can report label
## collisions instead of leaving them to the eye.
.lay <- new.env()
lay_reset <- function() { .lay$lab <- list(); .lay$seg <- list(); .lay$node <- list() }
reg_seg <- function(x, y, id) {
  n <- length(x)
  if (n > 1) for (k in seq_len(n - 1))
    .lay$seg[[length(.lay$seg) + 1]] <- list(x0 = x[k], y0 = y[k], x1 = x[k + 1],
                                             y1 = y[k + 1], id = id)
}
ellipse <- function(x, y, rx = RX, ry = RY, lty = 1, border = "grey15", lwd = 1.1) {
  th <- seq(0, 2 * pi, length.out = 220)
  polygon(x + rx * cos(th), y + ry * sin(th), border = border, col = "white",
          lwd = lwd, lty = lty)
  .lay$node[[length(.lay$node) + 1]] <- c(x, y, rx, ry)
}
edge <- function(x1, y1, x2, y2, rx = RX, ry = RY) {
  dx <- x2 - x1; dy <- y2 - y1
  s <- sqrt((dx / rx)^2 + (dy / ry)^2)
  c(x1 + dx / s, y1 + dy / s)
}
on_ellipse <- function(x, y, rx, ry, deg)
  c(x + rx * cos(deg * pi / 180), y + ry * sin(deg * pi / 180))
boxed <- function(x, y, txt, col, cex, font, id = "", adj = 0.5, bg = "white") {
  w <- strwidth(txt, cex = cex, font = font); h <- strheight(txt, cex = cex, font = font)
  x <- x + (0.5 - adj) * w              # adj = 0: x is the left edge of the text
  pw <- w / 2 + 0.025; ph <- h / 2 + 0.022
  rect(x - pw, y - ph, x + pw, y + ph, col = bg, border = NA)
  text(x, y, txt, cex = cex, font = font, col = col)
  .lay$lab[[length(.lay$lab) + 1]] <- list(x0 = x - pw, x1 = x + pw, y0 = y - ph,
                                           y1 = y + ph, id = id, txt = txt)
}
arrow_seg <- function(x0, y0, x1, y1, id, code = 2, length = 0.05, ...) {
  arrows(x0, y0, x1, y1, code = code, length = length, ...)
  reg_seg(c(x0, x1), c(y0, y1), id)
}
## double-headed quadratic Bezier; returns its midpoint (where the label goes)
arc2 <- function(p0, p1, ctrl, id, col, lwd, lty = 1, length = 0.045) {
  t <- seq(0, 1, length.out = 80)
  x <- (1 - t)^2 * p0[1] + 2 * t * (1 - t) * ctrl[1] + t^2 * p1[1]
  y <- (1 - t)^2 * p0[2] + 2 * t * (1 - t) * ctrl[2] + t^2 * p1[2]
  lines(x, y, col = col, lwd = lwd, lty = lty)
  n <- length(x)
  arrows(x[4], y[4], x[1], y[1], length = length, col = col, lwd = lwd)
  arrows(x[n - 3], y[n - 3], x[n], y[n], length = length, col = col, lwd = lwd)
  reg_seg(x, y, id)
  c((p0[1] + 2 * ctrl[1] + p1[1]) / 4, (p0[2] + 2 * ctrl[2] + p1[2]) / 4)
}
## Collision report: label against label, label against node, and label
## against any line that is not its own path.
check_layout <- function(tag) {
  L <- .lay$lab; S <- .lay$seg; N <- .lay$node
  ovl <- function(a, b) a$x0 < b$x1 && b$x0 < a$x1 && a$y0 < b$y1 && b$y0 < a$y1
  hit_seg <- function(r, s) {            # Liang-Barsky clip of segment s to box r
    dx <- s$x1 - s$x0; dy <- s$y1 - s$y0
    p <- c(-dx, dx, -dy, dy)
    q <- c(s$x0 - r$x0, r$x1 - s$x0, s$y0 - r$y0, r$y1 - s$y0)
    u0 <- 0; u1 <- 1
    for (k in 1:4) {
      if (abs(p[k]) < 1e-12) { if (q[k] < 0) return(FALSE) } else {
        u <- q[k] / p[k]
        if (p[k] < 0) u0 <- max(u0, u) else u1 <- min(u1, u)
        if (u0 > u1) return(FALSE)
      }
    }
    TRUE
  }
  in_node <- function(r, n) {
    g <- expand.grid(x = seq(r$x0, r$x1, length.out = 7), y = seq(r$y0, r$y1, length.out = 5))
    any(((g$x - n[1]) / n[3])^2 + ((g$y - n[2]) / n[4])^2 < 1)
  }
  out <- character(0)
  if (length(L) > 1) for (i in seq_along(L)[-length(L)]) for (j in (i + 1):length(L))
    if (ovl(L[[i]], L[[j]])) out <- c(out, sprintf("label/label: '%s' x '%s'", L[[i]]$txt, L[[j]]$txt))
  for (l in L) for (n in N) if (in_node(l, n))
    out <- c(out, sprintf("label/node: '%s'", l$txt))
  crossing <- character(0)
  for (l in L) {
    ids <- unique(vapply(Filter(function(s) s$id != l$id && hit_seg(l, s), S),
                         function(s) s$id, ""))
    if (length(ids)) crossing <- c(crossing, sprintf("'%s' sits on %s", l$txt,
                                                    paste(ids, collapse = ", ")))
  }
  cat(sprintf("  layout check [%s]: %d labels, %d overlaps%s\n", tag, length(L),
              length(out), if (length(out)) ":" else ""))
  if (length(out)) cat(paste0("    ", out, "\n"), sep = "")
  if (length(crossing))
    cat("    labels lying on another path (knocked out behind the label):\n",
        paste0("      ", crossing, "\n"), sep = "")
  invisible(out)
}

## ---------------------------------------------------------------------------
## the estimates each panel draws
## ---------------------------------------------------------------------------
ri_values <- function(fit, V) {
  pe <- parameterEstimates(fit); ss <- standardizedSolution(fit)
  var <- do.call(rbind, lapply(V, function(v) {
    r <- pe[pe$op == "~~" & pe$lhs == paste0("RI", v) & pe$rhs == paste0("RI", v), ][1, ]
    data.frame(construct = v, variance = r$est, se = r$se, p = r$pvalue,
               fixed = is.na(r$pvalue) && abs(r$est) < 1e-10)
  }))
  cor <- do.call(rbind, lapply(combn(seq_along(V), 2, simplify = FALSE), function(q) {
    a <- paste0("RI", V[q[1]]); b <- paste0("RI", V[q[2]])
    r <- ss[ss$op == "~~" & ((ss$lhs == a & ss$rhs == b) | (ss$lhs == b & ss$rhs == a)), ][1, ]
    data.frame(i = q[1], j = q[2], r = r$est.std, p = r$pvalue,
               fixed = any(var$fixed[q]))
  }))
  list(var = var, cor = cor)
}
same_session <- function(fit, V) {
  ss <- standardizedSolution(fit)
  do.call(rbind, lapply(1:4, function(t) do.call(rbind, lapply(
    combn(seq_along(V), 2, simplify = FALSE), function(q) {
      a <- sprintf("w%s%d", V[q[1]], t); b <- sprintf("w%s%d", V[q[2]], t)
      r <- ss[ss$op == "~~" & ((ss$lhs == a & ss$rhs == b) | (ss$lhs == b & ss$rhs == a)), ][1, ]
      data.frame(t = t, i = q[1], j = q[2], r = r$est.std, p = r$pvalue)
    }))))
}

## ---------------------------------------------------------------------------
## drawing. Labels are collected and drawn after the arrows, nodes last.
## ---------------------------------------------------------------------------
lab_box <- function(q, bg = "white")
  boxed(q$x, q$y, q$txt, col = if (q$sig) COL_SIG else COL_NS_TXT,
        cex = if (q$sig) 1.0 else 0.97, font = if (q$sig) 2 else 1, id = q$id, bg = bg)
bez <- function(p0, p1, c, t) c((1 - t)^2 * p0[1] + 2 * t * (1 - t) * c[1] + t^2 * p1[1],
                                (1 - t)^2 * p0[2] + 2 * t * (1 - t) * c[2] + t^2 * p1[2])

## Between person: the random intercepts, their variances and correlations.
## Neighboring rows are joined by a straight arrow, the outer pair by an arc
## on the left. A random intercept whose variance is fixed at zero is drawn in
## gray and has no correlations. Returns the labels for the caller to draw.
draw_ri <- function(fit, V, xr, rxr, ryr, ys, labs) {
  RV <- ri_values(fit, V); out <- list()
  for (k in seq_len(nrow(RV$cor))) {
    q <- RV$cor[k, ]
    if (q$fixed) next
    sig <- !is.na(q$p) && q$p < .05
    col <- if (sig) COL_SIG else COL_NS_LINE; lw <- if (sig) 1.0 else 0.8
    id <- sprintf("ri_cor_%d%d", q$i, q$j); txt <- paste0(fmt(q$r), stars(q$p))
    if (q$j - q$i == 1) {
      y0 <- ys[q$i] - ryr; y1 <- ys[q$j] + ryr
      arrow_seg(xr, y0, xr, y1, id, code = 3, length = 0.04, lwd = lw, col = col)
      out[[length(out) + 1]] <- list(x = xr, y = (y0 + y1) / 2, txt = txt, sig = sig, id = id)
    } else {
      p0 <- on_ellipse(xr, ys[q$i], rxr, ryr, 200); p1 <- on_ellipse(xr, ys[q$j], rxr, ryr, 160)
      m <- arc2(p0, p1, c(xr - rxr - 0.40, mean(ys[c(q$i, q$j)])), id, col = col, lwd = lw)
      out[[length(out) + 1]] <- list(x = m[1], y = m[2], txt = txt, sig = sig, id = id)
    }
  }
  for (i in seq_along(V)) {
    v <- RV$var[i, ]; fx <- v$fixed; sig <- !fx && !is.na(v$p) && v$p < .05
    ellipse(xr, ys[i], rxr, ryr, lwd = 1.0, border = if (fx) "grey55" else "grey15")
    text(xr, ys[i] + 0.055, labs[i], cex = 0.9, col = if (fx) "grey40" else "black")
    text(xr, ys[i] - 0.065,
         if (fx) "var fixed at 0" else paste0("var = ", fmt_v(v$variance), stars(v$p)),
         cex = 0.9, font = if (sig) 2 else 1, col = if (sig) COL_SIG else COL_NS_TXT)
  }
  out
}

draw_fig2 <- function(fit, V) {
  par(mar = c(0, 0, 0, 0), xpd = NA, family = "sans")
  plot.new()
  plot.window(xlim = c(0, FIG_W), ylim = c(0, FIG_H), xaxs = "i", yaxs = "i")
  lay_reset()
  text(XR, Y_H, "Between person", cex = 1.0, font = 2)
  text(mean(XS[c(1, 4)]), Y_H, "Within person", cex = 1.0, font = 2)
  for (j in 1:4) text(XS[j], Y_T, paste0("t", j), cex = 1.0, font = 2)
  segments(SEP, 0.04, SEP, Y_H + 0.06, col = "grey70", lwd = 0.8)
  ## Under the pooled scheme the first two transitions share one set of
  ## estimates, so their labels repeat by design; a shaded band, from the t1
  ## nodes to the t3 nodes, says so.
  BX <- c(XS[1] + RX + 0.02, XS[3] - RX - 0.02)
  if (SCHEME == "pooled")
    rect(BX[1], YS[3] - RY - 0.05, BX[2], YS[1] + RY + 0.05, col = BAND, border = NA)
  ## a label's knockout box is white, and band gray where it lies over the band
  band_box <- function(q) {
    cex <- if (q$sig) 1.0 else 0.97; font <- if (q$sig) 2 else 1
    pw <- strwidth(q$txt, cex = cex, font = font) / 2 + 0.025
    ph <- strheight(q$txt, cex = cex, font = font) / 2 + 0.022
    rect(q$x - pw, q$y - ph, q$x + pw, q$y + ph, col = "white", border = NA)
    x0 <- max(q$x - pw, BX[1]); x1 <- min(q$x + pw, BX[2])
    if (x0 < x1) rect(x0, q$y - ph, x1, q$y + ph, col = BAND, border = NA)
  }

  for (q in draw_ri(fit, V, XR, RXR, RYR, YS, paste(SHORT[V], "RI"))) lab_box(q)

  ## Scheme "all": covariance of each random intercept with its own Session 1
  ## within-person component (standardized), estimate above the arrow
  if (SCHEME == "all") {
    zz <- standardizedSolution(fit)
    for (i in seq_along(V)) {
      r <- zz[zz$op == "~~" & zz$lhs == paste0("RI", V[i]) & zz$rhs == paste0("w", V[i], 1), ][1, ]
      if (is.na(r$se) || r$se == 0) next
      sig <- !is.na(r$pvalue) && r$pvalue < .05
      x0 <- XR + RXR; x1 <- XS[1] - RX
      arrow_seg(x0, YS[i], x1, YS[i], sprintf("ic_%d", i), code = 3, length = 0.04,
                lwd = if (sig) 0.9 else 0.8, col = if (sig) COL_SIG else COL_NS_LINE)
      boxed((SEP + x1) / 2 + 0.01, YS[i] + 0.085, paste0(fmt(r$est.std), stars(r$pvalue)),
            col = if (sig) COL_SIG else COL_NS_TXT, cex = if (sig) 1.0 else 0.97,
            font = if (sig) 2 else 1, id = sprintf("ic_%d", i))
    }
  }

  ## lagged paths
  ss <- standardizedSolution(fit)
  getp <- function(y, x, t) {
    l <- sprintf("k%s_%s%s", lab_of(y, x, t), y, x)
    r <- ss[ss$label == l & ss$op == "~" & ss$lhs == paste0("w", y, t + 1), ]
    if (!nrow(r)) r <- ss[ss$label == l & ss$op == "~", ][1, ]
    ## Scheme "all": each path is one parameter, so it gets one significance
    ## verdict at all three transitions, that of the estimate standardized
    ## at t1 -> t2 (the p values quoted in the Results).
    p_use <- if (SCHEME == "all")
      ss$pvalue[ss$label == l & ss$op == "~" & ss$lhs == paste0("w", y, 2)][1] else r$pvalue[1]
    list(est = r$est.std[1], p = p_use, tied = (y == x && t %in% c(1, 2)))
  }
  labs <- list()
  for (t in 1:3) for (iy in seq_along(V)) for (ix in seq_along(V)) {
    pr <- getp(V[iy], V[ix], t); sig <- !is.na(pr$p) && pr$p < .05
    a <- edge(XS[t], YS[ix], XS[t + 1], YS[iy]); b <- edge(XS[t + 1], YS[iy], XS[t], YS[ix])
    id <- sprintf("lag_%d_%s%s", t, V[ix], V[iy])
    arrow_seg(a[1], a[2], b[1], b[2], id, length = 0.05,
              lwd = if (sig) 0.6 + 2.6 * abs(pr$est) else 0.7,
              col = if (sig) COL_SIG else COL_NS_LINE)
    f <- LAGF[ix, iy]
    labs[[length(labs) + 1]] <- list(x = a[1] + f * (b[1] - a[1]), y = a[2] + f * (b[2] - a[2]),
      id = id, sig = sig,
      txt = paste0(fmt(pr$est), stars(pr$p), if (SCHEME == "arfree" && pr$tied) "\u2020" else ""))
  }

  ## same-session correlations inside each column
  SS <- same_session(fit, V)
  p0x <- RX * cos(A0 * pi / 180); arc_out <- RX + 2 * APEX + p0x
  for (j in 1:4) {
    x <- XS[j]
    for (k in which(SS$t == j)) {
      q <- SS[k, ]; sig <- !is.na(q$p) && q$p < .05
      col <- if (sig) COL_SIG else COL_NS_LINE; lw <- if (sig) 0.9 else 0.8
      id <- sprintf("ss_%d_%d%d", j, q$i, q$j); txt <- paste0(fmt(q$r), stars(q$p))
      if (q$j - q$i == 1) {                # neighboring rows: straight arrow
        xv <- x + VX; dy <- RY * sqrt(1 - (VX / RX)^2)
        y0 <- YS[q$i] - dy; y1 <- YS[q$j] + dy
        arrow_seg(xv, y0, xv, y1, id, code = 3, length = 0.04, lwd = lw, col = col)
        labs[[length(labs) + 1]] <- list(x = xv, y = (y0 + y1) / 2, id = id, sig = sig, txt = txt)
      } else {                             # outer pair: arc around the middle node
        p0 <- on_ellipse(x, YS[q$i], RX, RY, A0); p1 <- on_ellipse(x, YS[q$j], RX, RY, 360 - A0)
        ctrl <- c(x - RX - arc_out, YS[2])
        arc2(p0, p1, ctrl, id, col = col, lwd = lw, length = 0.04)
        m <- bez(p0, p1, ctrl, ARC_T)
        labs[[length(labs) + 1]] <- list(x = m[1], y = m[2], id = id, sig = sig, txt = txt)
      }
    }
  }

  for (q in labs) if (SCHEME == "pooled") { band_box(q); lab_box(q, bg = NA) } else lab_box(q)
  for (t in 1:4) for (i in seq_along(V)) {
    ellipse(XS[t], YS[i], RX, RY, lwd = 1.0); text(XS[t], YS[i], SHORT[V[i]], cex = NODE_CEX)
  }
}

## ---------------------------------------------------------------------------
## The explanatory text that earlier versions printed inside the image now
## belongs in the figure note (APA). note_numbers() prints the note's model-
## specific numbers to the console instead.
## ---------------------------------------------------------------------------
NOTE_EXTRA <- ""
draw_one <- function(fit, V, path, dev) {
  dev(path)
  draw_fig2(fit, V)
  chk <- check_layout(basename(path))
  dev.off()
  invisible(chk)
}

## The numbers the figure note quotes, printed once per figure.
note_numbers <- function(fit, V) {
  if (SCHEME == "all") {
    ub <- parameterEstimates(fit)
    ub <- ub[grepl("^kALL_", ub$label) & ub$op == "~", ]; ub <- ub[!duplicated(ub$label), ]
    cat("  note: all lagged paths are equal across transitions on the unstandardized scale;\n",
        "       the values drawn are standardized at each transition.\n", sep = "")
    cat("  note: unstandardized autoregressions: ",
        paste(sprintf("%s %.2f", sub("\n", " ", LABEL[substr(ub$label, 7, 7)]), ub$est)[
          substr(ub$label, 6, 6) == substr(ub$label, 7, 7)], collapse = ", "), "\n", sep = "")
    z <- standardizedSolution(fit)
    z <- z[z$op == "~~" & grepl("^RI", z$lhs) & grepl("^w[A-Z]1$", z$rhs) & z$se > 0, ]
    if (nrow(z))
      cat("  note: random intercept with its own Session 1 within-person component (drawn as the\n",
          "       double-headed arrow between them),\n",
          "       standardized: ",
          paste(sprintf("%s %.2f (p = %.4f)", sub("\n", " ", LABEL[substr(z$lhs, 3, 3)]),
                        z$est.std, z$pvalue), collapse = ", "), "\n", sep = "")
  } else if (SCHEME == "arfree") {
    ub <- parameterEstimates(fit)
    ub <- ub[grepl("^kAR12_", ub$label) & ub$op == "~", ]
    ub <- ub[!duplicated(ub$label), ]
    cat("  note: tied (dagger) autoregressions, common unstandardized value: ",
        paste(sprintf("%s %.2f", sub("\n", " ", LABEL[substr(ub$label, 7, 7)]), ub$est),
              collapse = ", "), "\n", sep = "")
  } else {
    cat("  note: shaded band = t1->t2 and t2->t3 share one set of lagged coefficients",
        "(unstandardized); t3->t4 estimated separately.\n")
  }
  if (nzchar(NOTE_EXTRA)) cat("  note:", NOTE_EXTRA, "\n")
}

## The random-intercept and same-session values the figure draws, printed
## so they can be checked against the tables without opening the image.
print_drawn <- function(fit, V) {
  nm <- function(i) sub("\n", " ", LABEL[V[i]])
  RV <- ri_values(fit, V)
  cat("  Between person, random-intercept variances (unstandardized):\n")
  for (i in seq_along(V))
    cat(sprintf("    %-16s %s\n", nm(i), if (RV$var$fixed[i]) "fixed at 0" else
      sprintf("%.3f (SE %.3f, p = %.4f)", RV$var$variance[i], RV$var$se[i], RV$var$p[i])))
  cat("  Between person, random-intercept correlations:\n")
  for (k in seq_len(nrow(RV$cor))) with(RV$cor[k, ],
    cat(sprintf("    %-16s with %-16s %s\n", nm(i), nm(j),
                if (fixed) "not estimated (variance fixed at 0)" else
                  sprintf("r = %.3f (p = %.4f)", r, p))))
  SS <- same_session(fit, V)
  cat("  Within person, same-session correlations (t2-t4 residual):\n")
  for (k in seq_len(nrow(SS))) with(SS[k, ],
    cat(sprintf("    t%d  %-16s with %-16s r = %.3f  (drawn %s, p = %.2g)\n", t, nm(i),
                nm(j), r, fmt(r), p)))
}

## ---------------------------------------------------------------------------
run <- function(affect, tag, scheme = "pooled") {
  SCHEME <<- scheme
  XS <<- xs_for(scheme)
  V <- c(affect, "L", "C")          # affect first, then probability, then cost
  d <- make_data(V)
  ## The probability/cost/positive-affect model is inadmissible with all three
  ## random intercepts free, exactly as the four-construct model in the main
  ## text was: the cost random intercept is not separable from the
  ## positive-affect one. Fixing it to zero is the same remedy used there.
  drop_c <- (affect == "P")
  NOTE_EXTRA <<- if (drop_c)
    "The PCQ-Cost random intercept is fixed to zero, as in the four-construct model." else ""
  fit <- sem(build(V, drop_cost_ri = drop_c), data = d,
             missing = "fiml", estimator = "ML")
  cat(sprintf("\n=== %s, probability, cost  [scheme: %s%s] ===\n",
              sub("\n", " ", LABEL[affect]), SCHEME,
              if (drop_c) ", cost RI fixed to 0" else ""))
  if (!lavInspect(fit, "converged")) {
    cat("  -> DID NOT CONVERGE: figure not drawn.\n"); return(invisible(fit))
  }
  S <- lavInspect(fit, "cov.lv"); S <- (S + t(S)) / 2
  ev <- min(Re(eigen(S, only.values = TRUE)$values))
  fm <- fitMeasures(fit, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
  cat(sprintf("  admissible: %s (min eigenvalue %.4f)\n", ev > -1e-6, ev))
  cat(sprintf("  chi2(%d) = %.1f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f\n",
              fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]],
              fm[["rmsea"]], fm[["srmr"]]))
  ss <- standardizedSolution(fit)
  k <- ss[grepl("^k", ss$label) & ss$op == "~", ]
  cat(sprintf("  largest |standardized estimate|: %.3f\n", max(abs(k$est.std))))
  if (ev <= -1e-6) { cat("  -> INADMISSIBLE: figure not drawn.\n"); return(invisible(fit)) }
  if (!dir.exists("figures")) dir.create("figures")
  ## printed size, 300 dpi. Cairo writes the resolution tag into the PNG and
  ## embeds the fonts in the PDF; the plain devices are the fallback.
  cairo <- isTRUE(capabilities("cairo"))
  draw_one(fit, V, sprintf("figures/figure_riclpm_freed_%s.png", tag),
           function(p) png(p, width = FIG_W, height = FIG_H, units = "in", res = 300,
                           pointsize = 8, bg = "white",
                           type = if (cairo) "cairo" else getOption("bitmapType")))
  draw_one(fit, V, sprintf("figures/figure_riclpm_freed_%s.pdf", tag),
           function(p) if (cairo) cairo_pdf(p, width = FIG_W, height = FIG_H, pointsize = 8)
                       else pdf(p, width = FIG_W, height = FIG_H, pointsize = 8))
  cat(sprintf("  wrote figures/figure_riclpm_freed_%s.{png,pdf} (%.1f x %.2f in)\n",
              tag, FIG_W, FIG_H))
  print_drawn(fit, V)
  note_numbers(fit, V)
  cat("\n  focal cross-lags by transition:\n")
  for (t in 1:3) for (x in c("L", "C")) {
    l <- sprintf("k%s_%s%s", lab_of(affect, x, t), affect, x)
    r <- ss[ss$label == l & ss$op == "~" & ss$lhs == paste0("w", affect, t + 1), ][1, ]
    cat(sprintf("    %-16s -> %-16s S%d->S%d  beta = %6.3f, p = %.4f\n",
                sub("\n", " ", LABEL[x]), sub("\n", " ", LABEL[affect]),
                t, t + 1, r$est.std, r$pvalue))
  }
  invisible(fit)
}

## Two schemes x two affect measures. Inadmissible combinations are reported
## and skipped rather than drawn.
fit_anx_all  <- run("B", "anx_all",    scheme = "all")      # main-text Figure 2
fit_anx_pool <- run("B", "anx",        scheme = "pooled")
fit_pa_pool  <- run("P", "pa",         scheme = "pooled")
fit_anx_free <- run("B", "anx_arfree", scheme = "arfree")
fit_pa_free  <- run("P", "pa_arfree",  scheme = "arfree")

## ---------------------------------------------------------------------------
## Supplement Figure S2: the four-construct companion model (state anxiety,
## positive affect, probability, cost) that Section 3 fits and saves, drawn in
## the style of main-text Figure 2.
##   * Its lagged paths are held equal across the three transitions on the
##     unstandardized scale, so ONE transition is drawn, t1 -> t2, standardized
##     there: the values the main text quotes.
##   * Same-session correlations: t1 on the left of the t1 column, t2 (residual)
##     on the right of the t2 column, so none crosses a lagged path. The t3 and
##     t4 values are in supplement Table S6.
##   * The PCQ-Cost random intercept is fixed at zero in this model (Section 3).
##   * Sixteen lagged estimates share one gap, so each is placed by
##     s2_place(): the point on its own arrow with the fewest other lines
##     under or near it, clear of placed labels and nodes.
## ---------------------------------------------------------------------------
S2_V     <- c("B", "P", "L", "C")
S2_NODE  <- c(B = "Anxiety", P = "Positive\naffect", L = "Probability", C = "Cost")
S2_RI    <- c(B = "Anxiety RI", P = "Pos. affect RI", L = "Probability RI", C = "Cost RI")
S2_RX <- 0.31; S2_RY <- 0.18
S2_XR <- 0.92; S2_RXR <- 0.40; S2_SEP <- 1.42
S2_X  <- c(2.60, 5.24)
S2_YS <- 0.06 + S2_RY + c(3, 2, 1, 0) * 0.80
S2_YT <- S2_YS[1] + S2_RY + 0.15; S2_YH <- S2_YT + 0.19; S2_H <- S2_YH + 0.10
## outer same-session arcs: angle on the upper node, on the lower node, and how
## far the control point sits beyond the node edge (mirrored at t2)
S2_ARCS <- list("1-3" = c(213, 147, 0.70), "2-4" = c(213, 147, 0.70), "1-4" = c(180, 180, 1.30))

s2_seg_box <- function(r, s) {           # Liang-Barsky: does segment s cross box r?
  dx <- s$x1 - s$x0; dy <- s$y1 - s$y0; p <- c(-dx, dx, -dy, dy)
  q <- c(s$x0 - r$x0, r$x1 - s$x0, s$y0 - r$y0, r$y1 - s$y0); u0 <- 0; u1 <- 1
  for (k in 1:4) {
    if (abs(p[k]) < 1e-12) { if (q[k] < 0) return(FALSE) } else {
      u <- q[k] / p[k]; if (p[k] < 0) u0 <- max(u0, u) else u1 <- min(u1, u)
      if (u0 > u1) return(FALSE) } }
  TRUE
}
s2_in_node <- function(r, n) {
  g <- expand.grid(x = seq(r$x0, r$x1, length.out = 7), y = seq(r$y0, r$y1, length.out = 5))
  any(((g$x - n[1]) / n[3])^2 + ((g$y - n[2]) / n[4])^2 < 1)
}
S2_PLACED <- list()
s2_box <- function(x, y, txt, sig) {
  cex <- if (sig) 1.0 else 0.97; font <- if (sig) 2 else 1
  w <- strwidth(txt, cex = cex, font = font) / 2 + 0.025
  h <- strheight(txt, cex = cex, font = font) / 2 + 0.022
  list(x0 = x - w, x1 = x + w, y0 = y - h, y1 = y + h)
}
s2_place <- function(p0, p1, id, txt, sig, fr = seq(0.15, 0.85, by = 0.01)) {
  best <- NULL; bc <- Inf
  for (f in fr) {
    x <- p0[1] + f * (p1[1] - p0[1]); y <- p0[2] + f * (p1[2] - p0[2])
    r <- s2_box(x, y, txt, sig); pad <- 0.035
    rp <- list(x0 = r$x0 - pad, x1 = r$x1 + pad, y0 = r$y0 - pad, y1 = r$y1 + pad)
    hits <- sum(vapply(.lay$seg, function(s) s$id != id && s2_seg_box(r, s), logical(1)))
    soft <- sum(vapply(.lay$seg, function(s) s$id != id && s2_seg_box(rp, s), logical(1))) - hits
    ovl  <- sum(vapply(S2_PLACED, function(b) r$x0 < b$x1 && b$x0 < r$x1 &&
                         r$y0 < b$y1 && b$y0 < r$y1, logical(1)))
    near <- sum(vapply(S2_PLACED, function(b) {
      dx <- max(b$x0 - r$x1, r$x0 - b$x1, 0); dy <- max(b$y0 - r$y1, r$y0 - b$y1, 0)
      sqrt(dx^2 + dy^2) < 0.12 }, logical(1)))
    nd <- sum(vapply(.lay$node, function(n) s2_in_node(r, n), logical(1)))
    cst <- 10 * hits + 2.5 * soft + 100 * ovl + 100 * nd + 6 * near + abs(f - 0.5)
    if (cst < bc) { bc <- cst; best <- c(x, y) }
  }
  S2_PLACED[[length(S2_PLACED) + 1]] <<- s2_box(best[1], best[2], txt, sig)
  list(x = best[1], y = best[2], id = id, txt = txt, sig = sig)
}

draw_s2 <- function(fit, path, dev) {
  V <- S2_V
  dev(path)
  par(mar = c(0, 0, 0, 0), xpd = NA, family = "sans")
  plot.new(); plot.window(xlim = c(0, FIG_W), ylim = c(0, S2_H), xaxs = "i", yaxs = "i")
  lay_reset(); S2_PLACED <<- list()
  ## nodes registered first so that label placement can avoid them
  for (x in S2_X) for (i in seq_along(V))
    .lay$node[[length(.lay$node) + 1]] <- c(x, S2_YS[i], S2_RX, S2_RY)
  text(S2_XR, S2_YH, "Between person", cex = 1.0, font = 2)
  text(mean(S2_X), S2_YH, "Within person", cex = 1.0, font = 2)
  text(S2_X[1], S2_YT, "t1", cex = 1.0, font = 2); text(S2_X[2], S2_YT, "t2", cex = 1.0, font = 2)
  segments(S2_SEP, 0.04, S2_SEP, S2_YH + 0.06, col = "grey70", lwd = 0.8)
  labs <- draw_ri(fit, V, S2_XR, S2_RXR, RYR, S2_YS, S2_RI[V])

  ## same-session correlations: t1 left of its column, t2 right of its column
  SS <- same_session(fit, V)
  for (j in 1:2) {
    x <- S2_X[j]; side <- if (j == 1) -1 else 1
    for (k in which(SS$t == j)) {
      q <- SS[k, ]; sig <- !is.na(q$p) && q$p < .05
      col <- if (sig) COL_SIG else COL_NS_LINE; lw <- if (sig) 0.9 else 0.8
      id <- sprintf("ss_%d_%d%d", j, q$i, q$j); txt <- paste0(fmt(q$r), stars(q$p))
      if (q$j - q$i == 1) {
        y0 <- S2_YS[q$i] - S2_RY; y1 <- S2_YS[q$j] + S2_RY
        arrow_seg(x, y0, x, y1, id, code = 3, length = 0.04, lwd = lw, col = col)
        labs[[length(labs) + 1]] <- list(x = x, y = (y0 + y1) / 2, id = id, sig = sig, txt = txt)
      } else {
        a <- S2_ARCS[[sprintf("%d-%d", q$i, q$j)]]
        ang <- function(d) if (side < 0) d else 180 - d
        p0 <- on_ellipse(x, S2_YS[q$i], S2_RX, S2_RY, ang(a[1]))
        p1 <- on_ellipse(x, S2_YS[q$j], S2_RX, S2_RY, ang(a[2]))
        ctrl <- c(x + side * (S2_RX + a[3]), mean(S2_YS[c(q$i, q$j)]))
        arc2(p0, p1, ctrl, id, col = col, lwd = lw, length = 0.04)
        m <- bez(p0, p1, ctrl, 0.5)
        labs[[length(labs) + 1]] <- list(x = m[1], y = m[2], id = id, sig = sig, txt = txt)
      }
    }
  }

  ## lagged paths t1 -> t2 (labels k_<outcome><predictor>, equal across transitions)
  ss <- standardizedSolution(fit); lag <- list()
  for (iy in seq_along(V)) for (ix in seq_along(V)) {
    r <- ss[ss$label == sprintf("k_%s%s", V[iy], V[ix]) & ss$op == "~" &
            ss$lhs == paste0("w", V[iy], 2), ]
    sig <- !is.na(r$pvalue) && r$pvalue < .05
    a <- edge(S2_X[1], S2_YS[ix], S2_X[2], S2_YS[iy], S2_RX, S2_RY)
    b <- edge(S2_X[2], S2_YS[iy], S2_X[1], S2_YS[ix], S2_RX, S2_RY)
    id <- sprintf("lag_%s%s", V[ix], V[iy])
    arrow_seg(a[1], a[2], b[1], b[2], id, length = 0.05,
              lwd = if (sig) 0.6 + 2.6 * abs(r$est.std) else 0.7,
              col = if (sig) COL_SIG else COL_NS_LINE)
    lag[[length(lag) + 1]] <- list(a = a, b = b, id = id, sig = sig, ar = ix == iy,
                                   d = abs(ix - iy), txt = paste0(fmt(r$est.std), stars(r$pvalue)))
  }
  ## fixed labels first, then the lagged ones: autoregressions, significant
  ## cross-lags, the rest
  for (q in labs) S2_PLACED[[length(S2_PLACED) + 1]] <<- s2_box(q$x, q$y, q$txt, TRUE)
  ord <- order(!vapply(lag, `[[`, TRUE, "ar"), !vapply(lag, `[[`, TRUE, "sig"),
               vapply(lag, `[[`, 1, "d"))
  for (q in lag[ord]) labs[[length(labs) + 1]] <- s2_place(q$a, q$b, q$id, q$txt, q$sig)

  for (q in labs) lab_box(q)
  .lay$node <- list()
  for (x in S2_X) for (i in seq_along(V)) {
    ellipse(x, S2_YS[i], S2_RX, S2_RY, lwd = 1.0); text(x, S2_YS[i], S2_NODE[V[i]], cex = 0.9)
  }
  chk <- check_layout(basename(path))
  dev.off()
  invisible(chk)
}

if (!file.exists("sem_latent_riclpm_fit.rds")) {
  cat("  sem_latent_riclpm_fit.rds not found - Section 3 must run first; Figure S2 not drawn.\n")
} else {
  fit_4c <- readRDS("sem_latent_riclpm_fit.rds")$latent      # written by Section 3
  cairo <- isTRUE(capabilities("cairo"))
  draw_s2(fit_4c, "figures/figure_s2_fourconstruct.png",
          function(p) png(p, width = FIG_W, height = S2_H, units = "in", res = 300, pointsize = 8,
                          bg = "white", type = if (cairo) "cairo" else getOption("bitmapType")))
  draw_s2(fit_4c, "figures/figure_s2_fourconstruct.pdf",
          function(p) if (cairo) cairo_pdf(p, width = FIG_W, height = S2_H, pointsize = 8)
                      else pdf(p, width = FIG_W, height = S2_H, pointsize = 8))
  cat(sprintf("  wrote figures/figure_s2_fourconstruct.{png,pdf} (%.1f x %.2f in): supplement Figure S2\n",
              FIG_W, S2_H))
}


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 8 - Aim 2 drop-one test\n")
cat("## shared measurement layer, then supplement S4.2, Table S7\n")
cat(strrep("#", 78), "\n", sep = "")


## --- inlined: the shared measurement layer for the eight-occasion models,
## --- which earlier versions kept in PCQ_sem_h2_prep.R and source()d here.

## ============================================================================
## PCQ v43 - H2: SHARED MEASUREMENT / DATA PREP FOR THE EIGHT-OCCASION MODELS
## ----------------------------------------------------------------------------
## Defined once (earlier versions source()d it from three block scripts) so
## that every candidate Aim 2 model sits on an
## IDENTICAL measurement layer - the same 24 observed scores, the same scaling,
## and the same fixed measurement-error variances. That is what makes their
## chi-square, AIC and BIC directly comparable.
##
## Guarded: running it twice is a no-op.
## ============================================================================
if (!exists(".pcq_h2_prep_done")) {

suppressPackageStartupMessages({library(dplyr); library(tibble); library(lavaan)})

data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw <- readr::read_csv(data_path, show_col_types = FALSE)

NMFULL <- c(L = "PCQ-Probability", C = "PCQ-Cost",
            B = "State anxiety",  P = "Positive affect")
n_items <- c(L = 7, C = 7, B = 6, P = 5)

## total-score columns, session t
TOT <- list(
  L = c(pre = "pcq_pre_likelihood_p%d_total",   post = "pcq_post_likelihood_p%d_total"),
  C = c(pre = "pcq_pre_consequences_p%d_total", post = "pcq_post_consequences_p%d_total"),
  B = c(pre = "bsam_pre_speech_total_p%d",      post = "bsam_post_speech_total_p%d"),
  P = c(pre = "panas_pre_total_p%d",            post = "panas_post_total_p%d"))

## item columns, sprintf(stem, item, session)
ITEM <- list(
  L = c(pre = "pcq_pre_likelihood_%d_p%d",   post = "pcq_post_likelihood_%d_p%d"),
  C = c(pre = "pcq_pre_consequences_%d_p%d", post = "pcq_post_consequences_%d_p%d"),
  B = c(pre = "bsam_pre_speech_%d_p%d",      post = "bsam_post_speech_%d_p%d"),
  P = c(pre = "panas_pre_speech_%d_p%d",     post = "panas_post_speech_%d_p%d"))

stopifnot(all(sapply(names(TOT), function(v)
  all(c(sprintf(TOT[[v]]["pre"], 1:4), sprintf(TOT[[v]]["post"], 1:4)) %in% names(raw)))))

cat("\n", strrep("=", 78), "\n", sep = "")
cat("H2: SHARED MEASUREMENT LAYER FOR THE EIGHT-OCCASION MODELS\n")
cat(strrep("=", 78), "\n", sep = "")
cat(sprintf("N in file: %d participants\n", nrow(raw)))

## ---------------------------------------------------------------------------
## STEP 1. Occasion-specific McDonald's omega from the item data
## ---------------------------------------------------------------------------
## The manuscript reports omega RANGES (PCQ .91-.96, BSAM .78-.92, PANAS-PA
## .89-.95). The residual variance we fix needs one number per construct per
## occasion, so we recompute omega at each occasion from a one-factor model on
## that occasion's items and verify it lands inside the reported range.
## ---------------------------------------------------------------------------
omega_1f <- function(cols) {
  ok <- colSums(!is.na(raw[, cols])) > 0
  cols <- cols[ok]
  f <- try(cfa(paste0("f =~ ", paste(cols, collapse = " + ")),
               data = raw, missing = "fiml", std.lv = TRUE), silent = TRUE)
  if (inherits(f, "try-error") || !lavInspect(f, "converged")) return(NA_real_)
  pe <- parameterEstimates(f)
  lam <- pe$est[pe$op == "=~"]
  th  <- pe$est[pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs %in% cols]
  sum(lam)^2 / (sum(lam)^2 + sum(th))
}

OMEGA <- list()
for (v in names(ITEM)) {
  m <- matrix(NA_real_, 2, 4, dimnames = list(c("pre", "post"), paste0("S", 1:4)))
  for (a in c("pre", "post")) for (t in 1:4)
    m[a, t] <- omega_1f(sprintf(ITEM[[v]][a], seq_len(n_items[v]), t))
  OMEGA[[v]] <- m
}
cat("\n--- STEP 1. Occasion-specific McDonald's omega (from items) ---\n")
for (v in names(OMEGA)) {
  cat(sprintf("  %-16s pre : %s\n", NMFULL[v],
              paste(sprintf("%.3f", OMEGA[[v]]["pre", ]), collapse = "  ")))
  cat(sprintf("  %-16s post: %s   [range %.2f-%.2f]\n", "",
              paste(sprintf("%.3f", OMEGA[[v]]["post", ]), collapse = "  "),
              min(OMEGA[[v]]), max(OMEGA[[v]])))
}

## ---------------------------------------------------------------------------
## STEP 2. Scaled analysis data set (baseline-SD units) + fixed error variances
## ---------------------------------------------------------------------------
sdv <- sapply(names(TOT), function(v) sd(raw[[sprintf(TOT[[v]]["pre"], 1)]], na.rm = TRUE))
cat("\n--- STEP 2. Session-1 pre-speech SDs used for scaling ---\n")
cat("  ", paste(sprintf("%s = %.2f", names(sdv), sdv), collapse = "   "), "\n", sep = "")

d <- tibble(pid = raw$participant_id)
for (v in names(TOT)) for (t in 1:4) {
  d[[sprintf("%spre%d",  v, t)]] <- raw[[sprintf(TOT[[v]]["pre"],  t)]] / sdv[[v]]
  d[[sprintf("%spost%d", v, t)]] <- raw[[sprintf(TOT[[v]]["post"], t)]] / sdv[[v]]
}

## e_vt = (1 - omega_vt) * s2_vt, with s2 the observed variance AT THAT OCCASION
## in the scaled metric. Occasion-specific rather than baseline-constant because
## the variances change materially over treatment. The baseline-constant variant
## (EV_base, below) is no longer used by any model in this file.
EV <- list()
for (v in names(TOT)) {
  m <- matrix(NA_real_, 2, 4, dimnames = list(c("pre", "post"), paste0("S", 1:4)))
  for (a in c("pre", "post")) for (t in 1:4)
    m[a, t] <- (1 - OMEGA[[v]][a, t]) * var(d[[sprintf("%s%s%d", v, a, t)]], na.rm = TRUE)
  EV[[v]] <- m
}
EV_base <- lapply(names(TOT), function(v) {
  s2 <- var(d[[sprintf("%spre1", v)]], na.rm = TRUE)
  matrix((1 - mean(OMEGA[[v]])) * s2, 2, 4,
         dimnames = list(c("pre", "post"), paste0("S", 1:4)))
})
names(EV_base) <- names(TOT)

cat("\n--- Fixed residual (measurement-error) variances, baseline-SD units ---\n")
for (v in names(EV)) cat(sprintf("  %-16s pre %s | post %s\n", NMFULL[v],
  paste(sprintf("%.3f", EV[[v]]["pre", ]), collapse = " "),
  paste(sprintf("%.3f", EV[[v]]["post", ]), collapse = " ")))



## ---------------------------------------------------------------------------
## STEP 3. Model builder
## ---------------------------------------------------------------------------
##  V             three construct letters
##  ev            list of 2x4 fixed residual-variance matrices
##  constrain     TRUE  = structural paths equal across the three transitions
##                FALSE = free at every transition (used for the equality LRT)
##  predict_delta TRUE  = also regress next-session delta on the six predictors
##  pc_equal      TRUE  = one proportional-change parameter per construct
##  drop_ri       constructs whose random-intercept variance is fixed to zero
##  no_ri         TRUE  = no random intercepts at all (comparison model)
## ---------------------------------------------------------------------------
build_lcs <- function(V, ev, constrain = TRUE, predict_delta = FALSE,
                      pc_equal = TRUE, drop_ri = character(0), no_ri = FALSE) {
  s <- character(0)

  for (v in V) {
    ## --- random intercept on LEVELS: unit loading on all eight occasions -----
    if (!no_ri) {
      s <- c(s, sprintf("RI%s =~ %s", v, paste(c(
        sprintf("1*%spre%d",  v, 1:4),
        sprintf("1*%spost%d", v, 1:4)), collapse = " + ")))
      s <- c(s, sprintf("RI%s ~ 0*1", v))
      if (v %in% drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
    }
    for (t in 1:4) {
      ## --- within-person LEVEL deviation: loads on pre AND post -------------
      s <- c(s, sprintf("w%s%d =~ 1*%spre%d + 1*%spost%d", v, t, v, t, v, t))
      ## --- latent within-session CHANGE: unit loading on post only ----------
      s <- c(s, sprintf("d%s%d =~ 1*%spost%d", v, t, v, t))
      ## --- fixed measurement error, free latent means, zero intercepts ------
      s <- c(s, sprintf("%spre%d  ~~ %.8f*%spre%d",  v, t, ev[[v]]["pre",  t], v, t),
                sprintf("%spost%d ~~ %.8f*%spost%d", v, t, ev[[v]]["post", t], v, t),
                sprintf("%spre%d  ~ 0*1", v, t),
                sprintf("%spost%d ~ 0*1", v, t),
                sprintf("w%s%d ~ 1", v, t),
                sprintf("d%s%d ~ 1", v, t))
      ## --- proportional change: delta on its own same-session entry level ---
      s <- c(s, sprintf("d%s%d ~ %sw%s%d", v, t,
                        if (pc_equal) sprintf("pc_%s*", v) else "", v, t))
    }
  }

  ## --- random intercepts and the wave-1 within components (see ri_t1) --------
  if (!no_ri) {
    for (a in V) for (b in V) s <- c(s, ri_t1(a, b, drop_ri))
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1],
                        if (any(q %in% drop_ri)) "0*" else "", q[2]))
  }

  ## --- structural block, held equal across the three transitions ------------
  for (t in 2:4) {
    lab <- function(pfx, y, x) if (constrain) sprintf("%s_%s%s*", pfx, y, x)
                               else sprintf("%s%d_%s%s*", pfx, t, y, x)
    for (y in V) {
      s <- c(s, paste0("w", y, t, " ~ ",
        paste(c(sprintf("%sw%s%d", sapply(V, function(x) lab("kL", y, x)), V, t - 1),
                sprintf("%sd%s%d", sapply(V, function(x) lab("kD", y, x)), V, t - 1)),
              collapse = " + ")))
      if (predict_delta)
        s <- c(s, paste0("d", y, t, " ~ ",
          paste(c(sprintf("%sw%s%d", sapply(V, function(x) lab("mL", y, x)), V, t - 1),
                  sprintf("%sd%s%d", sapply(V, function(x) lab("mD", y, x)), V, t - 1)),
                collapse = " + ")))
    }
  }

  ## --- same-occasion covariances among the within components ----------------
  for (t in 1:4) for (q in combn(V, 2, simplify = FALSE)) {
    s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
    s <- c(s, sprintf("d%s%d ~~ d%s%d", q[1], t, q[2], t))
  }

  paste(unique(s), collapse = "\n")
}

.pcq_h2_prep_done <- TRUE
}

## ============================================================================
## PCQ v43 - DOES COST PREDICT NEXT-SESSION ANXIETY WHEN PROBABILITY IS ABSENT?
## ----------------------------------------------------------------------------
## THE CLAIM BEING TESTED
## The bifactor decomposition says the two PCQ subscale scores are built very
## differently. At all but one occasion the general factor - what all 14 items share
## - is carried almost entirely by the COST items (general loadings .68-.88,
## cost-specific loadings .06-.53), whereas the PROBABILITY items load only
## moderately on the general factor (.40-.51) and strongly on their own specific
## factor (.31-.78). Expressed as reliable variance in the subscale total:
## probability keeps ~60% that is uniquely probability, cost keeps ~5-8%.
##
## If that is right, it makes a testable prediction about every model that enters
## BOTH subscales at once. The general component sits inside both predictors, so
## a regression cannot assign it to either; each coefficient reflects only the
## predictor's UNIQUE part. Cost has almost no unique part, so its coefficient
## should collapse toward zero when probability is present - but cost should
## predict perfectly well ON ITS OWN, because alone it carries the general factor.
##
## PREDICTION:  cost -> next-session anxiety is null when probability is in the
##              model, and non-null when it is not.
##
## This is a genuine test, not a restatement: the prediction could fail. If cost
## stays null even alone, the bifactor account of the H2 pattern is wrong and the
## simpler reading (cost carries no prospective information at all) is right.
##
## THE MODEL. A pre-speech RI-CLPM over the four pre-speech occasions - the same
## design as the manuscript's primary Aim 2 model - but with each construct a
## single-indicator latent whose residual is FIXED to (1 - omega) * s2, rather
## than a three-parcel latent. That keeps it directly comparable to everything
## else in this package and lets constructs be added and removed cheaply. It is
## NOT proposed as a replacement for the manuscript's parcel-based model; the
## reported estimates stand. This block exists only to answer the drop-one
## question, which the parcel model was never fitted to answer.
##
## ESTIMATION. lavaan, FIML, ML, all 352 participants. Lagged paths held equal
## across the three transitions, as in main-text Figure 2.
## ============================================================================

## (measurement layer inlined immediately above)

CTL  <- list(iter.max = 20000, eval.max = 40000)
FITM <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "bic")

## ---------------------------------------------------------------------------
## Pre-speech RI-CLPM on single-indicator latents
## ---------------------------------------------------------------------------
build_riclpm <- function(V, drop_ri = character(0)) {
  s <- character(0)
  for (v in V) {
    s <- c(s, sprintf("RI%s =~ %s", v,
                      paste(sprintf("1*%spre%d", v, 1:4), collapse = " + ")),
              sprintf("RI%s ~ 0*1", v))
    if (v %in% drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
    for (t in 1:4)
      s <- c(s, sprintf("w%s%d =~ 1*%spre%d", v, t, v, t),
                sprintf("%spre%d ~~ %.8f*%spre%d", v, t, EV[[v]]["pre", t], v, t),
                sprintf("%spre%d ~ 0*1", v, t),
                sprintf("w%s%d ~ 1", v, t))
  }
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b, drop_ri))
  if (length(V) > 1) for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1],
                      if (any(q %in% drop_ri)) "0*" else "", q[2]))
  for (t in 2:4) for (y in V)
    s <- c(s, paste0("w", y, t, " ~ ",
      paste(sprintf("k_%s%s*w%s%d", y, V, V, t - 1), collapse = " + ")))
  if (length(V) > 1) for (t in 1:4) for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  paste(unique(s), collapse = "\n")
}

adm <- function(f) {
  if (!lavInspect(f, "converged")) return(NA)
  psi <- lavInspect(f, "cov.lv"); pe <- parameterEstimates(f)
  vv <- subset(pe, op == "~~" & lhs == rhs & se > 0)
  rr <- suppressWarnings(cov2cor(psi))
  min(eigen(psi, only.values = TRUE)$values) > -1e-6 && !any(vv$est < 0) &&
    !any(abs(rr[row(rr) != col(rr)]) > 1.0001, na.rm = TRUE)
}

get1 <- function(f, lab) {
  ss <- standardizedSolution(f); i <- match(lab, ss$label)
  if (is.na(i)) return(NULL)
  sprintf("%6.3f  SE %.3f  [%6.3f, %6.3f]  p = %.4f",
          ss$est.std[i], ss$se[i], ss$ci.lower[i], ss$ci.upper[i], ss$pvalue[i])
}

fit_one <- function(V, tag) {
  f <- sem(build_riclpm(V), data = d, missing = "fiml", estimator = "ML",
           control = CTL)
  drop <- character(0)
  if (!isTRUE(adm(f))) {
    ri <- subset(parameterEstimates(f), op == "~~" & lhs == rhs &
                                        grepl("^RI", lhs) & se > 0)
    if (nrow(ri)) {
      drop <- substr(ri$lhs[which.max(ri$pvalue)], 3, 3)
      f <- sem(build_riclpm(V, drop_ri = drop), data = d, missing = "fiml",
               estimator = "ML", control = CTL)
    }
  }
  fm <- fitMeasures(f, FITM)
  cat(sprintf("\n-- %s --\n   chi2(%d) = %.1f  CFI %.3f  RMSEA %.3f  SRMR %.3f  BIC %.0f  admissible %s%s\n",
              tag, fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["rmsea"]],
              fm[["srmr"]], fm[["bic"]], ifelse(isTRUE(adm(f)), "yes", "NO"),
              if (length(drop)) sprintf("  [%s RI fixed to 0]", NMFULL[drop]) else ""))
  for (p in c("L", "C")) {
    g <- get1(f, paste0("k_B", p))
    if (!is.null(g)) cat(sprintf("   %-16s -> next-session anxiety:  %s\n", NMFULL[p], g))
  }
  g <- get1(f, "k_BB"); if (!is.null(g)) cat(sprintf("   %-16s (autoregression):      %s\n", "anxiety", g))
  f
}

cat("\n", strrep("=", 78), "\n", sep = "")
cat("DROP-ONE TEST, pre-speech RI-CLPM, outcome = next-session pre-speech anxiety\n")
cat(strrep("=", 78), "\n", sep = "")

f_both <- fit_one(c("L", "C", "B"), "BOTH subscales in the model")
f_Cb   <- fit_one(c("C", "B"),      "COST only (probability removed)")
f_Lb   <- fit_one(c("L", "B"),      "PROBABILITY only (cost removed)")

cat("\n", strrep("-", 78), "\n", sep = "")
cat("VERDICT\n")
cat(strrep("-", 78), "\n", sep = "")
cat("The bifactor account predicts that cost is null WITH probability and non-null\n")
cat("WITHOUT it. Compare the two cost rows above. If cost is null in both, the\n")
cat("bifactor explanation of the H2 pattern does not hold and cost simply carries\n")
cat("no prospective information about next-session anxiety.\n")

## ---------------------------------------------------------------------------
## Same question at the level of the two subscales' SHARED variance
## ---------------------------------------------------------------------------
## A second, complementary look: how much of each subscale's within-person
## pre-speech variance is shared with the other, in this model?
## ---------------------------------------------------------------------------
cat("\n---- Within-person same-occasion correlation of the two subscales ----\n")
psi <- lavInspect(f_both, "cov.lv")
r <- sapply(1:4, function(t)
  psi[paste0("wL", t), paste0("wC", t)] /
    sqrt(psi[paste0("wL", t), paste0("wL", t)] * psi[paste0("wC", t), paste0("wC", t)]))
print(round(setNames(r, paste0("session ", 1:4)), 3))
cat("\n---- Random-intercept variances ----\n")
ri <- subset(parameterEstimates(f_both), op == "~~" & lhs == rhs & grepl("^RI", lhs))
print(data.frame(factor = NMFULL[substr(ri$lhs, 3, 3)], variance = round(ri$est, 4),
                 SE = round(ri$se, 4), p = round(ri$pvalue, 4)), row.names = FALSE)

saveRDS(list(both = f_both, cost_only = f_Cb, lik_only = f_Lb),
        "sem_h2_unique_variance_check.rds")
cat("\nSaved to sem_h2_unique_variance_check.rds\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 9 - condition sensitivity for all three aims, and the analytic sample\n")
cat("## Results, Condition as Sensitivity Analyses; supplement S6 (Table S11) and S2 (analytic sample, MAR evidence)\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 — CONDITION SENSITIVITY ACROSS AIMS 1, 2 AND 3
##                + ANALYTIC-SAMPLE ACCOUNTING AND THE MISSING-DATA EVIDENCE
## ----------------------------------------------------------------------------
## The three active conditions (other-imagery, self-imagery and exposure only in
## the manuscript; coded Imagined Supportive Other, Self-Talk and Exposure Only in
## the data file) differ only in a brief preparatory imagery procedure before Speeches 2
## and 3. The condition comparison itself belongs to the parent outcome trial,
## not to this paper. But every claim made here is a claim about appraisal
## change, and a reviewer is entitled to ask whether any of it is really a
## condition effect in disguise, or whether differential attrition across
## conditions has shaped it.
##
## This section answers that question ONCE, with the same recipe, for every
## model reported in the main text. No reported model contains condition. Each
## is refitted with condition (three levels, sum-to-zero contrasts, so that the
## focal terms of the sensitivity model remain the arm-averaged effects) crossed
## with its focal predictor(s), and two things are reported:
##
##   (i)  an omnibus likelihood-ratio test of every term involving condition,
##        against the reported model, and the highest-order block on its own;
##   (ii) the focal estimates, reported beside condition-crossed, and whether
##        any verdict changes.
##
## For the primary panel model the analogue is condition as a time-invariant
## covariate (TIC), first on the random intercepts (stable level) and then also
## on the within-person components at Sessions 2 to 4 (the panel analogue of
## condition x time); the multiple-group model is in Section 9b. The
## comparison is of the focal estimates, not of model fit: the question is
## whether any conclusion moves, not whether condition explains variance.
##
## It also produces the analytic-sample accounting reported in the Results and
## the empirical basis for the missing-at-random assumption stated in the Data
## Analytic Approach.
##
## RUN ORDER. This block expects Section 1 (Aim 1 and Aim 3 objects), Section 5
## (the primary panel fit and its parcel data) and Section 3 (the four-construct
## companion fit) to have run already; they precede it in this file.
## ============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(tibble)
  library(lme4); library(lmerTest); library(broom.mixed); library(emmeans)
  library(lavaan)
})

.need_obj <- c("raw", "pcq_long", "pcq_int_long", "person_means", "clinical")
.missing  <- .need_obj[!vapply(.need_obj, exists, logical(1), envir = .GlobalEnv)]
if (length(.missing))
  stop("Section 1 of this script must run first; missing objects: ",
       paste(.missing, collapse = ", "))

CONDS <- c("Imagined Supportive Other", "Self-Talk", "Exposure Only")
cond_lookup <- raw |>
  select(participant_id, final_condition) |>
  mutate(final_condition = factor(final_condition, levels = CONDS))

cmp <- function(label, reported, adjusted, cond_time = NULL) {
  out <- data.frame(estimate = label, reported = round(reported, 3),
                    plus_condition = round(adjusted, 3),
                    difference = round(adjusted - reported, 3))
  if (!is.null(cond_time)) {
    out$plus_condition_x_time <- round(cond_time, 3)
    out$difference_x_time     <- round(cond_time - reported, 3)
  }
  out
}

## ===========================================================================
## PART 1. ANALYTIC SAMPLE, ATTRITION, AND THE BASIS FOR ASSUMING MAR
## ===========================================================================
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 1 — ANALYTIC SAMPLE, ATTRITION, AND THE MISSING-DATA EVIDENCE\n")
cat(strrep("=", 78), "\n", sep = "")

## Who is in the denominator. All 352 are randomized active-condition
## participants who completed the Session 1 baseline; screening exclusions
## never enter this file, so everything below is attrition DURING the study,
## not eligibility filtering.
N_TOTAL <- n_distinct(raw$participant_id)
cat(sprintf("\nActive-condition participants with a Session 1 assessment: %d\n", N_TOTAL))

## Participants with a valid pre-speech PCQ at each session, and at the
## 2-week follow-up.
sess_n <- tibble(
  occasion = c(paste("Session", 1:4), "2-week follow-up"),
  n = c(vapply(1:4, function(s)
          sum(!is.na(raw[[paste0("pcq_pre_likelihood_p", s, "_total")]])), integer(1)),
        sum(!is.na(raw$pcq_pre_likelihood_p5_total))))
sess_n$percent_of_352 <- round(100 * sess_n$n / N_TOTAL, 1)
cat("\nParticipants contributing a pre-speech PCQ at each occasion:\n")
print(as.data.frame(sess_n), row.names = FALSE)

## Session-to-session transitions. A transition needs a post-speech score at
## session s and a pre-speech score at session s + 1, for BOTH subscales.
trans_ok <- map_dfr(1:3, function(s) {
  tibble(participant_id = raw$participant_id, transition = s,
         ok = !is.na(raw[[paste0("pcq_post_likelihood_p", s, "_total")]]) &
              !is.na(raw[[paste0("pcq_pre_likelihood_p", s + 1, "_total")]]) &
              !is.na(raw[[paste0("pcq_post_consequences_p", s, "_total")]]) &
              !is.na(raw[[paste0("pcq_pre_consequences_p", s + 1, "_total")]]))
}) |> filter(ok)

per_pid <- trans_ok |> count(participant_id, name = "k")
cat(sprintf("\nValid session-to-session transitions: %d of %d possible (%d x 3)\n",
            nrow(trans_ok), 3 * N_TOTAL, N_TOTAL))
cat("Participants by number of transitions contributed:\n")
print(as.data.frame(table(transitions = per_pid$k)), row.names = FALSE)

incl <- per_pid$participant_id
excl <- setdiff(raw$participant_id, incl)
cat(sprintf("\nContributed at least one transition: %d.  Contributed none: %d.\n",
            length(incl), length(excl)))

## How far did the non-contributors get? Last session with a pre-speech PCQ.
last_sess <- vapply(excl, function(pid) {
  r <- raw[raw$participant_id == pid, ]
  pres <- vapply(1:4, function(s)
    !is.na(r[[paste0("pcq_pre_likelihood_p", s, "_total")]]), logical(1))
  if (!any(pres)) 0L else max(which(pres))
}, integer(1))
cat("Last session reached by those contributing no transition:\n")
print(as.data.frame(table(last_session = last_sess)), row.names = FALSE)

## ---- The MAR evidence ------------------------------------------------------
## Missing at random is not testable against missing NOT at random from the
## observed data alone. What CAN be shown is the two things that make MAR
## defensible here: (1) missingness is discontinuation, not selective item
## skipping, and (2) those who discontinued did not differ at baseline on the
## variables the models condition on. Both are printed below.
base_vars <- c(`PCQ-Probability` = "pcq_pre_likelihood_p1_total",
               `PCQ-Cost`       = "pcq_pre_consequences_p1_total",
               `State anxiety (BSAM)` = "bsam_pre_speech_total_p1",
               `Positive affect (PANAS-PA)` = "panas_pre_total_p1",
               BFOES            = "bfoes_total_p1",
               PSAS             = "psas_total_p1",
               `LSAS-SR`        = "lsas_total_p1",
               OASIS            = "oasis_total_p1")

baseline_compare <- map_dfr(names(base_vars), function(nm) {
  v <- base_vars[[nm]]
  x <- raw[[v]][raw$participant_id %in% incl]
  y <- raw[[v]][raw$participant_id %in% excl]
  nx <- sum(!is.na(x)); ny <- sum(!is.na(y))
  sp <- sqrt(((nx - 1) * var(x, na.rm = TRUE) + (ny - 1) * var(y, na.rm = TRUE)) /
               (nx + ny - 2))
  tt <- tryCatch(t.test(x, y), error = function(e) NULL)
  tibble(measure = nm, n_incl = nx, n_excl = ny,
         m_incl = mean(x, na.rm = TRUE), sd_incl = sd(x, na.rm = TRUE),
         m_excl = mean(y, na.rm = TRUE), sd_excl = sd(y, na.rm = TRUE),
         d = (mean(x, na.rm = TRUE) - mean(y, na.rm = TRUE)) / sp,
         p = if (is.null(tt)) NA_real_ else tt$p.value)
})
## BSAM and PANAS-PA are item means here; supplement Table S2 reports them as
## sum scores (item mean x 6 and x 5). d and p are the same on either metric.
cat("\n---- Baseline comparison: contributed a transition vs did not ----\n")
print(as.data.frame(baseline_compare |>
        mutate(across(where(is.numeric), ~ round(., 3)))), row.names = FALSE)
cat(sprintf("\nSmallest p = %.3f; largest |d| = %.2f\n",
            min(baseline_compare$p, na.rm = TRUE),
            max(abs(baseline_compare$d), na.rm = TRUE)))

cat("\n---- Attrition by condition ----\n")
cond_tab <- table(contributed = ifelse(raw$participant_id %in% incl, "yes", "no"),
                  condition = factor(raw$final_condition, levels = CONDS))
print(cond_tab)
cond_chisq <- chisq.test(cond_tab)
cat(sprintf("chi2(%d) = %.2f, p = %.3f\n",
            cond_chisq$parameter, cond_chisq$statistic, cond_chisq$p.value))

analytic_sample <- list(n_total = N_TOTAL, session_n = sess_n,
                        n_transitions = nrow(trans_ok),
                        transitions_per_pid = table(per_pid$k),
                        n_included = length(incl), n_excluded = length(excl),
                        last_session_excluded = table(last_sess),
                        baseline_compare = baseline_compare,
                        condition_table = cond_tab, condition_chisq = cond_chisq)

## ===========================================================================
## SHARED HELPERS FOR PARTS 2 TO 5
## ===========================================================================
ctl   <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
ecode <- function(x) C(factor(x, levels = CONDS), contr.sum)   # sum-to-zero
lrt   <- function(m0, m1) {   # likelihood-ratio test of two nested ML fits,
  l0 <- logLik(m0); l1 <- logLik(m1)   # computed directly so that the reported
  stopifnot(nobs(m0) == nobs(m1))       # fit and the refit may live in
  chisq <- as.numeric(2 * (l1 - l0))    # different data frames
  df <- attr(l1, "df") - attr(l0, "df")
  c(chisq = chisq, df = df, p = pchisq(chisq, df, lower.tail = FALSE))
}
cmp <- function(label, reported, crossed) {
  data.frame(estimate = label, reported = round(reported, 3),
             condition_crossed = round(crossed, 3),
             difference = round(crossed - reported, 3))
}
COND_ROWS <- list()
add_row <- function(id, analysis, sensitivity, omnibus, block, block_label,
                    n_focal, largest_change, verdict_changes) {
  COND_ROWS[[id]] <<- data.frame(
    analysis = analysis, sensitivity_model = sensitivity,
    omnibus_chisq = unname(omnibus["chisq"]), omnibus_df = unname(omnibus["df"]),
    omnibus_p = unname(omnibus["p"]),
    block = block_label,
    block_chisq = unname(block["chisq"]), block_df = unname(block["df"]),
    block_p = unname(block["p"]),
    n_focal = n_focal, largest_change = largest_change,
    verdict_changes = verdict_changes, stringsAsFactors = FALSE)
}

## ===========================================================================
## PART 2. AIM 1 TRAJECTORY MODELS: CONDITION x TIME x SUBSCALE
## ===========================================================================
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 2 — AIM 1 TRAJECTORY MODELS, CONDITION CROSSED WITH TIME x SUBSCALE\n")
cat(strrep("=", 78), "\n", sep = "")

pcq_long_c     <- pcq_long     |> left_join(cond_lookup, by = "participant_id")
pcq_int_long_c <- pcq_int_long |> left_join(cond_lookup, by = "participant_id")
pcq_long_c$cond_e     <- ecode(pcq_long_c$final_condition)
pcq_int_long_c$cond_e <- ecode(pcq_int_long_c$final_condition)

## ---- First model: score ~ time x subscale (x condition) --------------------
h1m1_cxt <- lmer(score ~ time_c * dimension * cond_e + (time_c | participant_id),
                 data = pcq_long_c, REML = FALSE, control = ctl)
h1m1_no3 <- lmer(score ~ time_c * dimension + time_c * cond_e + dimension * cond_e +
                   (time_c | participant_id),
                 data = pcq_long_c, REML = FALSE, control = ctl)
o_h1m1  <- lrt(h1_trajectory_fit, h1m1_cxt)   # every condition term
b_h1m1  <- lrt(h1m1_no3, h1m1_cxt)            # condition x time x subscale only

slopes_of <- function(f) as.data.frame(summary(emtrends(f, ~ dimension, var = "time_c")))
diff_of   <- function(f) as.data.frame(summary(pairs(emtrends(f, ~ dimension, var = "time_c")),
                                               infer = TRUE))
s0 <- slopes_of(h1_trajectory_fit); s2 <- slopes_of(h1m1_cxt)
d0 <- diff_of(h1_trajectory_fit);   d2 <- diff_of(h1m1_cxt)
h1m1_compare <- rbind(
  cmp("Probability slope", s0$time_c.trend[1], s2$time_c.trend[1]),
  cmp("Cost slope",        s0$time_c.trend[2], s2$time_c.trend[2]),
  cmp("time x subscale (Probability - Cost)", d0$estimate, d2$estimate))
cat("\n--- Aim 1 first model: per-subscale slopes and the rate comparison ---\n")
print(h1m1_compare, row.names = FALSE)
cat(sprintf("p for the time x subscale interaction:  reported %.3f | condition-crossed %.3f\n",
            d0$p.value, d2$p.value))
cat(sprintf("omnibus, all condition terms: chi2(%d) = %.2f, p = %.3f\n",
            o_h1m1["df"], o_h1m1["chisq"], o_h1m1["p"]))
cat(sprintf("condition x time x subscale:  chi2(%d) = %.2f, p = %.3f\n",
            b_h1m1["df"], b_h1m1["chisq"], b_h1m1["p"]))
add_row("h1_traj", "Aim 1, trajectory model (Model 1)",
        "score ~ time x subscale x condition",
        o_h1m1, b_h1m1, "condition x time x subscale",
        1, max(abs(h1m1_compare$difference)),
        as.integer((d0$p.value < .05) != (d2$p.value < .05)))

## ---- Second model: interval-level change (x condition) ---------------------
h1m2_cxt <- lmer(delta ~ interval * subscale * cond_e + (1 | participant_id),
                 data = pcq_int_long_c, REML = FALSE, control = ctl)
h1m2_no3 <- lmer(delta ~ interval * subscale + interval * cond_e + subscale * cond_e +
                   (1 | participant_id),
                 data = pcq_int_long_c, REML = FALSE, control = ctl)
o_h1m2 <- lrt(h1_int_fit, h1m2_cxt)
b_h1m2 <- lrt(h1m2_no3, h1m2_cxt)

steps_of <- function(f) as.data.frame(summary(emmeans(f, ~ subscale | interval), infer = TRUE))
contr_of <- function(f) as.data.frame(summary(pairs(emmeans(f, ~ subscale | interval),
                                                    reverse = TRUE),
                                              infer = TRUE, adjust = "none"))
w0 <- steps_of(h1_int_fit); w2 <- steps_of(h1m2_cxt)
c0 <- contr_of(h1_int_fit); c2 <- contr_of(h1m2_cxt)
w0$key <- paste(w0$interval, w0$subscale); w2$key <- paste(w2$interval, w2$subscale)
w2 <- w2[match(w0$key, w2$key), ]
c2 <- c2[match(c0$interval, c2$interval), ]

cat("\n--- Aim 1 second model: mean step per interval x subscale ---\n")
h1m2_steps <- do.call(rbind, lapply(seq_len(nrow(w0)), function(i)
  cmp(w0$key[i], w0$emmean[i], w2$emmean[i])))
print(h1m2_steps, row.names = FALSE)
cat("\n--- Aim 1 second model: subscale contrast (Cost - Probability) per interval ---\n")
h1m2_contr <- do.call(rbind, lapply(seq_len(nrow(c0)), function(i)
  cmp(as.character(c0$interval[i]), c0$estimate[i], c2$estimate[i])))
h1m2_contr$p_reported <- round(c0$p.value, 4)
h1m2_contr$p_crossed  <- round(c2$p.value, 4)
print(h1m2_contr, row.names = FALSE)
cat(sprintf("omnibus, all condition terms:     chi2(%d) = %.2f, p = %.3f\n",
            o_h1m2["df"], o_h1m2["chisq"], o_h1m2["p"]))
cat(sprintf("condition x interval x subscale:  chi2(%d) = %.2f, p = %.3f\n",
            b_h1m2["df"], b_h1m2["chisq"], b_h1m2["p"]))
add_row("h1_int", "Aim 1, interval-level change model (Model 2)",
        "change ~ interval x subscale x condition",
        o_h1m2, b_h1m2, "condition x interval x subscale",
        nrow(w0) + nrow(c0), max(abs(c(h1m2_steps$difference, h1m2_contr$difference))),
        sum((c0$p.value < .05) != (c2$p.value < .05)))

## ===========================================================================
## PART 3. AIM 2 PRIMARY PANEL MODEL: CONDITION AS A TIME-INVARIANT COVARIATE
## ===========================================================================
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 3 — AIM 2 PRIMARY PANEL MODEL (three constructs, pooled), CONDITION AS A TIC\n")
cat(strrep("=", 78), "\n", sep = "")

## In an RI-CLPM the cross-lagged paths are defined on the within-person
## components, so a covariate on the random intercepts alone tests whether the
## arms differ in STABLE LEVEL. Under the conventional specification it could
## not move the lagged paths at all; with the own-construct Session 1
## covariances free  the random intercepts and the Session 1 components are
## no longer orthogonal, so the paths can shift slightly. Model B also lets
## condition predict the within-person components at Sessions 2 to 4, which is
## the panel analogue of condition x time. Effect codes: cE1 = Imagined
## Supportive Other vs Exposure Only, cE2 = Self-Talk vs Exposure Only.
h2_tic_compare <- NULL
if (!file.exists("sem_h2_primary_v43.rds")) {
  cat("\n  sem_h2_primary_v43.rds not found - Section 5 must run first.\n")
} else {
  P <- readRDS("sem_h2_primary_v43.rds")
  if (is.null(P$syntax_pooled)) {
    cat("\n  saved primary fit carries no pooled syntax - re-run Section 5.\n")
  } else {
    dp <- P$data |> left_join(cond_lookup, by = c("pid" = "participant_id"))
    dp$cE1 <- ifelse(dp$final_condition == CONDS[1], 1,
                     ifelse(dp$final_condition == CONDS[3], -1, 0))
    dp$cE2 <- ifelse(dp$final_condition == CONDS[2], 1,
                     ifelse(dp$final_condition == CONDS[3], -1, 0))
    V3 <- c("L", "C", "B")
    tic_ri <- sprintf("RI%s ~ tR%s1*cE1 + tR%s2*cE2", V3, V3, V3)
    tic_w  <- unlist(lapply(2:4, function(t)
      sprintf("w%s%d ~ tW%s%d1*cE1 + tW%s%d2*cE2", V3, t, V3, t, V3, t)))
    fitA <- try(sem(paste(c(P$syntax_pooled, tic_ri), collapse = "\n"),
                    data = dp, missing = "fiml", estimator = "ML"), silent = TRUE)
    fitB <- try(sem(paste(c(P$syntax_pooled, tic_ri, tic_w), collapse = "\n"),
                    data = dp, missing = "fiml", estimator = "ML"), silent = TRUE)
    ok <- function(f) !inherits(f, "try-error") && lavInspect(f, "converged")
    pull_k <- function(f) {
      ss <- standardizedSolution(f)
      a <- ss[grepl("^kALL_", ss$label) & ss$op == "~", ]
      a <- a[!duplicated(a$label), c("label", "est.std", "pvalue")]
      a <- a[substr(a$label, 6, 6) != substr(a$label, 7, 7), ]   # cross-lags only
      a
    }
    NM3 <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
    k0 <- pull_k(P$fit_pooled)
    if (ok(fitA)) {
      wA <- lavTestWald(fitA, constraints = paste(sprintf("tR%s1 == 0\ntR%s2 == 0", V3, V3),
                                                 collapse = "\n"))
      pe <- parameterEstimates(fitA, standardized = TRUE)
      pe <- pe[grepl("^tR", pe$label), ]
      cat("\n--- Model A: condition on the three random intercepts ---\n")
      print(data.frame(construct = NM3[substr(pe$label, 3, 3)],
                       contrast = ifelse(substr(pe$label, 4, 4) == "1",
                                         "ISO vs grand mean", "ST vs grand mean"),
                       b = round(pe$est, 3), se = round(pe$se, 3),
                       p = round(pe$pvalue, 4), beta = round(pe$std.all, 3)),
            row.names = FALSE)
      cat(sprintf("omnibus, condition -> random intercepts: Wald chi2(%d) = %.2f, p = %.3f\n",
                  wA$df, wA$stat, wA$p.value))
      for (v in V3) {
        wv <- lavTestWald(fitA, constraints = sprintf("tR%s1 == 0\ntR%s2 == 0", v, v))
        cat(sprintf("  %-16s chi2(%d) = %.2f, p = %.3f\n", NM3[v], wv$df, wv$stat, wv$p.value))
      }
      kA <- pull_k(fitA); kA <- kA[match(k0$label, kA$label), ]
      cat(sprintf("largest change in a cross-lagged path under Model A: %.3f\n",
                  max(abs(kA$est.std - k0$est.std))))
    } else cat("\n  Model A did not converge.\n")
    if (ok(fitB)) {
      wB  <- lavTestWald(fitB, constraints = paste(
        unlist(lapply(2:4, function(t) sprintf("tW%s%d1 == 0\ntW%s%d2 == 0", V3, t, V3, t))),
        collapse = "\n"))
      wBa <- lavTestWald(fitB, constraints = paste(c(
        sprintf("tR%s1 == 0\ntR%s2 == 0", V3, V3),
        unlist(lapply(2:4, function(t) sprintf("tW%s%d1 == 0\ntW%s%d2 == 0", V3, t, V3, t)))),
        collapse = "\n"))
      kB <- pull_k(fitB); kB <- kB[match(k0$label, kB$label), ]
      h2_tic_compare <- data.frame(
        predictor = NM3[substr(k0$label, 7, 7)], outcome = NM3[substr(k0$label, 6, 6)],
        reported = round(k0$est.std, 3), p_rep = round(k0$pvalue, 4),
        condition_tic = round(kB$est.std, 3), p_tic = round(kB$pvalue, 4),
        difference = round(kB$est.std - k0$est.std, 3))
      h2_tic_compare$flip <- (h2_tic_compare$p_rep < .05) != (h2_tic_compare$p_tic < .05)
      cat("\n--- Model B: condition on the random intercepts AND the within-person components ---\n")
      cat(sprintf("condition -> within-person components (Sessions 2-4): Wald chi2(%d) = %.2f, p = %.3f\n",
                  wB$df, wB$stat, wB$p.value))
      cat(sprintf("all condition paths:                                 Wald chi2(%d) = %.2f, p = %.3f\n",
                  wBa$df, wBa$stat, wBa$p.value))
      cat("\n--- Cross-lagged paths, reported (pooled) vs Model B ---\n")
      print(h2_tic_compare, row.names = FALSE)
      cat(sprintf("largest change in a cross-lagged path: %.3f; verdict changes: %d of %d\n",
                  max(abs(h2_tic_compare$difference)), sum(h2_tic_compare$flip),
                  nrow(h2_tic_compare)))
      fm <- fitMeasures(fitB, c("cfi", "rmsea", "srmr"))
      cat(sprintf("Model B fit: CFI = %.3f, RMSEA = %.3f, SRMR = %.3f\n",
                  fm[["cfi"]], fm[["rmsea"]], fm[["srmr"]]))
      add_row("h2_tic", "Aim 2, panel model (Figure 2, pooled)",
              "condition as TIC on random intercepts and within-person components",
              c(chisq = wBa$stat, df = wBa$df, p = wBa$p.value),
              c(chisq = wB$stat, df = wB$df, p = wB$p.value),
              "condition -> within-person components",
              nrow(h2_tic_compare), max(abs(h2_tic_compare$difference)),
              sum(h2_tic_compare$flip))
      write.csv(h2_tic_compare, "csv/sensitivity_h2_primary_condition_tic.csv", row.names = FALSE)
    } else cat("\n  Model B did not converge.\n")
    ## the multiple-group RI-CLPM (arms as groups, focal paths free) is Section 9b Part 3
    if (file.exists("csv/s6b_mg_focal_crosslags_by_arm.csv"))
      cat("\n  (multiple-group RI-CLPM: see Section 9b Part 3 and csv/s6b_mg_focal_crosslags_by_arm.csv)\n")
  }
}

## ---- Companion four-construct model, same TIC specification ---------------
cat("\n--- Companion (four-construct) model, condition on random intercepts and within-person components ---\n")
riclpm_rds <- "sem_latent_riclpm_fit.rds"
h2c_compare <- NULL
if (!file.exists(riclpm_rds)) {
  cat("  sem_latent_riclpm_fit.rds not found - Section 3 must run first.\n")
} else {
  R <- readRDS(riclpm_rds)
  if (is.null(R$data_pre)) {
    cat("  saved fit carries no parcel data - re-run Section 3.\n")
  } else {
    dp4 <- R$data_pre |>
      left_join(cond_lookup, by = c("pid" = "participant_id")) |>
      mutate(cE1 = ifelse(final_condition == CONDS[1], 1, ifelse(final_condition == CONDS[3], -1, 0)),
             cE2 = ifelse(final_condition == CONDS[2], 1, ifelse(final_condition == CONDS[3], -1, 0)))
    free_ri <- setdiff(c("L", "C", "B", "P"), R$dropped_pre)
    extra <- c(sprintf("RI%s ~ cE1 + cE2", free_ri),
               unlist(lapply(2:4, function(t)
                 sprintf("w%s%d ~ cE1 + cE2", c("L", "C", "B", "P"), t))))
    fit_c <- try(sem(paste(c(R$syntax_pre, extra), collapse = "\n"), data = dp4,
                     missing = "fiml", estimator = "ML"), silent = TRUE)
    if (inherits(fit_c, "try-error") || !lavInspect(fit_c, "converged")) {
      cat("  companion model with condition did not converge.\n")
    } else {
      pull_k4 <- function(f) {
        ss <- standardizedSolution(f)
        a <- ss[grepl("^k_", ss$label) & ss$op == "~", ]
        a <- a[!duplicated(a$label), c("label", "est.std", "pvalue")]
        a
      }
      k0 <- pull_k4(R$latent); k1 <- pull_k4(fit_c); k1 <- k1[match(k0$label, k1$label), ]
      NM4 <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety", P = "Positive affect")
      h2c_compare <- data.frame(
        predictor = NM4[substr(k0$label, 4, 4)], outcome = NM4[substr(k0$label, 3, 3)],
        reported = round(k0$est.std, 3), p_rep = round(k0$pvalue, 4),
        condition_tic = round(k1$est.std, 3), p_tic = round(k1$pvalue, 4),
        difference = round(k1$est.std - k0$est.std, 3))
      h2c_compare <- h2c_compare[h2c_compare$predictor != h2c_compare$outcome, ]
      h2c_compare$flip <- (h2c_compare$p_rep < .05) != (h2c_compare$p_tic < .05)
      print(h2c_compare, row.names = FALSE)
      cat(sprintf("largest change in a cross-lagged path: %.3f; verdict changes: %d of %d\n",
                  max(abs(h2c_compare$difference)), sum(h2c_compare$flip), nrow(h2c_compare)))
      write.csv(h2c_compare, "csv/sensitivity_h2_companion_condition_tic.csv", row.names = FALSE)
    }
  }
}

## ===========================================================================
## PART 4. AIM 2 SECOND PART, TABLE 2: CONDITION x EVERY PREDICTOR
## ===========================================================================
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 4 — TABLE 2 HYBRID MODEL, CONDITION CROSSED WITH EVERY PREDICTOR\n")
cat(strrep("=", 78), "\n", sep = "")

## Rebuilt exactly as in Section 13 Part 4 (818 transitions, 301 participants).
gcol <- function(stem, s) raw[[sprintf(stem, s)]]
hy_trans <- bind_rows(lapply(1:3, function(s) tibble(
  pid = raw$participant_id,
  entry_L = gcol("pcq_pre_likelihood_p%d_total", s),
  entry_C = gcol("pcq_pre_consequences_p%d_total", s),
  entry_B = gcol("bsam_pre_speech_total_p%d", s) * 6,
  post_L  = gcol("pcq_post_likelihood_p%d_total", s),
  post_C  = gcol("pcq_post_consequences_p%d_total", s),
  next_L  = gcol("pcq_pre_likelihood_p%d_total", s + 1),
  next_C  = gcol("pcq_pre_consequences_p%d_total", s + 1),
  y       = gcol("bsam_pre_speech_total_p%d", s + 1) * 6))) |>
  mutate(in_L = post_L - entry_L, in_C = post_C - entry_C,
         ax_L = next_L - post_L, ax_C = next_C - post_C)
ZC <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
hy <- hy_trans |> mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |> drop_na(y, all_of(ZC))
FOCAL <- c("in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
hy <- hy |> group_by(pid) |>
  mutate(across(all_of(FOCAL), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                .names = "{.col}_{.fn}")) |> ungroup() |>
  left_join(cond_lookup, by = c("pid" = "participant_id"))
hy$cond_e <- ecode(hy$final_condition)
RHS_h <- paste(c("entry_B", paste0(FOCAL, "_btw"), paste0(FOCAL, "_wth")), collapse = " + ")
hy_rep <- lmer(as.formula(paste("y ~", RHS_h, "+ (1 | pid)")), hy, REML = FALSE, control = ctl)
hy_c   <- lmer(as.formula(paste("y ~", RHS_h, "+ cond_e + (1 | pid)")), hy, REML = FALSE, control = ctl)
hy_cx  <- lmer(as.formula(paste("y ~ cond_e * (", RHS_h, ") + (1 | pid)")), hy, REML = FALSE, control = ctl)
o_hy <- lrt(hy_rep, hy_cx); b_hy <- lrt(hy_c, hy_cx)
cat(sprintf("N = %d transitions, %d participants\n", nrow(hy), n_distinct(hy$pid)))
cat(sprintf("omnibus, all condition terms:        chi2(%d) = %.2f, p = %.3f\n",
            o_hy["df"], o_hy["chisq"], o_hy["p"]))
cat(sprintf("condition x the 13 predictors:       chi2(%d) = %.2f, p = %.3f\n",
            b_hy["df"], b_hy["chisq"], b_hy["p"]))
ysd_hy <- sd(hy$y)
grab_hy <- function(f) {
  td <- broom.mixed::tidy(f, effects = "fixed")
  td <- td[grepl("^(in|ax|entry)_[LC]_(btw|wth)$", td$term), ]
  td$p_FDR <- p.adjust(td$p.value, "BH")
  td[, c("term", "estimate", "p.value", "p_FDR")]
}
g0 <- grab_hy(hy_rep); g1 <- grab_hy(hy_cx); g1 <- g1[match(g0$term, g1$term), ]
LABH <- c(in_L = "PCQ-Probability, in-session change", in_C = "PCQ-Cost, in-session change",
          ax_L = "PCQ-Probability, across-session change", ax_C = "PCQ-Cost, across-session change",
          entry_L = "PCQ-Probability, pre-speech level", entry_C = "PCQ-Cost, pre-speech level")
hyb_cond_compare <- data.frame(
  predictor = LABH[sub("_(btw|wth)$", "", g0$term)],
  component = ifelse(grepl("_btw$", g0$term), "between", "within"),
  reported = round(g0$estimate / ysd_hy, 3), pFDR_rep = round(g0$p_FDR, 4),
  condition_crossed = round(g1$estimate / ysd_hy, 3), pFDR_crossed = round(g1$p_FDR, 4),
  difference = round((g1$estimate - g0$estimate) / ysd_hy, 3))
## Verdicts here are counted on Benjamini-Hochberg adjusted p values, although
## main-text Table 1 reports its p values unadjusted.
hyb_cond_compare$flip_FDR <- (hyb_cond_compare$pFDR_rep < .05) != (hyb_cond_compare$pFDR_crossed < .05)
cat("\n--- Table 1 coefficients (standardized), reported vs condition-crossed ---\n")
print(hyb_cond_compare, row.names = FALSE)
cat(sprintf("largest change: %.3f; BH verdict changes: %d of %d\n",
            max(abs(hyb_cond_compare$difference)), sum(hyb_cond_compare$flip_FDR),
            nrow(hyb_cond_compare)))
add_row("hybrid", "Aim 2, multilevel model of next-session anxiety (Table 1)",
        "anxiety ~ condition x (all 13 predictors)",
        o_hy, b_hy, "condition x predictors",
        nrow(hyb_cond_compare), max(abs(hyb_cond_compare$difference)),
        sum(hyb_cond_compare$flip_FDR))
write.csv(hyb_cond_compare, "csv/sensitivity_h2_hybrid_condition.csv", row.names = FALSE)

## ===========================================================================
## PART 5. AIM 3 CLINICAL OUTCOMES: CONDITION x TIME x APPRAISAL
## ===========================================================================
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 5 — AIM 3 CLINICAL-OUTCOME MODELS, CONDITION CROSSED WITH TIME x APPRAISAL\n")
cat(strrep("=", 78), "\n", sep = "")

PRED4 <- c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean")
H3REP <- list(bfoes = h3_bfoes, psas = h3_psas, lsas = h3_lsas, oasis = h3_oasis)
h3_cx <- lapply(names(H3REP), function(o) {
  rep_fit <- H3REP[[o]]$fit
  tp <- levels(H3REP[[o]]$d$time_f)
  d <- build_outcome_long(o, tp) |> drop_na(y, all_of(PRED4), final_condition)
  d$time_f <- relevel(factor(d$time_f, levels = tp), ref = "t1")
  d$cond_e <- ecode(d$final_condition)
  re <- if (ncol(as.matrix(VarCorr(rep_fit)$participant_id)) > 1)
          "(time_f | participant_id)" else "(1 | participant_id)"
  P4 <- paste(PRED4, collapse = " + ")
  m_cx <- lmer(as.formula(paste0("y ~ time_f * (", P4, ") * cond_e + ", re)),
               data = d, REML = FALSE, control = ctl)
  m_ct <- lmer(as.formula(paste0("y ~ time_f * (", P4, ") + time_f * cond_e + ", re)),
               data = d, REML = FALSE, control = ctl)
  om <- lrt(rep_fit, m_cx); bl <- lrt(m_ct, m_cx)
  td <- broom.mixed::tidy(m_cx, effects = "fixed") |>
    filter(grepl(paste0("^time_ft[0-9]+:(", paste(PRED4, collapse = "|"), ")$"), term))
  ysd <- sd(d$y)
  td <- td |> mutate(outcome = o,
                     time = sub(":.*", "", sub("^time_f", "", term)),
                     mech = sub("^time_ft[0-9]+:", "", term),
                     std_beta_cx = estimate * pred_sd_person[mech] / ysd,
                     p_cx = p.value, pFDR_cx = p.adjust(p.value, "BH")) |>
    select(outcome, time, mech, std_beta_cx, p_cx, pFDR_cx)
  list(omnibus = om, block = bl, td = td, n_rows = nrow(d), n_pid = n_distinct(d$participant_id))
})
names(h3_cx) <- names(H3REP)
h3_cond_tests <- bind_rows(lapply(names(h3_cx), function(o) data.frame(
  outcome = toupper(o),
  omnibus_chisq = h3_cx[[o]]$omnibus["chisq"], omnibus_df = h3_cx[[o]]$omnibus["df"],
  omnibus_p = h3_cx[[o]]$omnibus["p"],
  cxa_chisq = h3_cx[[o]]$block["chisq"], cxa_df = h3_cx[[o]]$block["df"],
  cxa_p = h3_cx[[o]]$block["p"])))
h3_cond_tests$omnibus_p_BH <- p.adjust(h3_cond_tests$omnibus_p, "BH")
h3_cond_tests$cxa_p_BH     <- p.adjust(h3_cond_tests$cxa_p, "BH")
cat("\n--- Per outcome: omnibus (all condition terms) and condition x appraisal (incl. x time) ---\n")
print(as.data.frame(h3_cond_tests |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)

h3_reported <- table_2 |> select(outcome, time, mech, std_beta_rep = std_beta,
                                 p_rep = p.value, pFDR_rep = p_FDR)
h3_cond_compare <- h3_reported |>
  inner_join(bind_rows(lapply(h3_cx, `[[`, "td")), by = c("outcome", "time", "mech")) |>
  mutate(difference = std_beta_cx - std_beta_rep,
         flip_FDR = (pFDR_rep < .05) != (pFDR_cx < .05))
cat("\n--- Focal time x appraisal interactions, reported vs condition-crossed (arm-averaged) ---\n")
print(as.data.frame(h3_cond_compare |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)
cat(sprintf("\nLargest absolute change in a standardized interaction: %.3f\n",
            max(abs(h3_cond_compare$difference))))
cat(sprintf("Cells whose BH-adjusted verdict changes: %d of %d\n",
            sum(h3_cond_compare$flip_FDR), nrow(h3_cond_compare)))
if (any(h3_cond_compare$flip_FDR))
  print(as.data.frame(h3_cond_compare |> filter(flip_FDR)), row.names = FALSE)
for (o in names(h3_cx)) {
  cc <- h3_cond_compare |> filter(outcome == o)
  add_row(paste0("h3_", o),
          sprintf("Aim 3, %s (Table 2)", c(bfoes = "fear of evaluation", psas = "public speaking anxiety",
                                          lsas = "social anxiety", oasis = "overall anxiety and impairment")[o]),
          "outcome ~ time x appraisal x condition",
          h3_cx[[o]]$omnibus, h3_cx[[o]]$block, "condition x appraisal (incl. x time)",
          nrow(cc), max(abs(cc$difference)), sum(cc$flip_FDR))
}
write.csv(h3_cond_compare, "csv/sensitivity_h3_condition_x_predictor.csv", row.names = FALSE)
write.csv(h3_cond_tests, "csv/sensitivity_h3_condition_tests.csv", row.names = FALSE)

## ===========================================================================
## SUMMARY — one row per reported model (supplement S6)
## ===========================================================================
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("SUMMARY — CONDITION SENSITIVITY, ONE ROW PER REPORTED MODEL\n")
cat(strrep("=", 78), "\n", sep = "")
COND_SUMMARY <- bind_rows(COND_ROWS)
print(as.data.frame(COND_SUMMARY |> mutate(across(where(is.numeric), ~ round(., 3)))),
      row.names = FALSE)
if (!dir.exists("csv")) dir.create("csv")
write.csv(COND_SUMMARY, "csv/sensitivity_condition_summary.csv", row.names = FALSE)
write.csv(h1m1_compare, "csv/sensitivity_h1_trajectory_condition.csv", row.names = FALSE)
write.csv(h1m2_contr,   "csv/sensitivity_h1_interval_condition.csv", row.names = FALSE)
write.csv(baseline_compare, "csv/analytic_sample_baseline_comparison.csv", row.names = FALSE)
write.csv(sess_n, "csv/analytic_sample_by_occasion.csv", row.names = FALSE)
cat("\nWrote sensitivity and analytic-sample CSVs to csv/\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 9b - condition as a time-invariant covariate and in multiple-group SEM\n")
cat("## supplement S6.2 and S6.4\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## CONDITION: TIME-INVARIANT COVARIATE AND MULTIPLE-GROUP SEM
## ----------------------------------------------------------------------------
## Section 9 enters condition inside the multilevel models and, for the panel
## model, as a predictor of the within-person components. This block answers the
## questions that leaves open, and is the source of supplement S6.2 and S6.4.
##
##   PART 1  Condition effect-coded as a time-invariant covariate on the random
##           intercepts of the four-construct panel model. Do the arms differ in
##           STABLE LEVEL? Reported because "no difference" is a claim that
##           needs a test; the change in each cross-lagged path is printed too.
##
##   PART 2  Do all arms produce the same AMOUNT OF CHANGE? This is the quantity
##           a mediated account of differential treatment effect requires
##           (Falkenstrom, 2024). A multiple-group longitudinal CFA per
##           construct, with Session 1 as the reference occasion, so the Session
##           2 to 4 latent means ARE the change from Session 1 on a metric
##           common to the three arms.
##
##   PART 3  Multiple-group RI-CLPM. "Same intercepts" is the measurement and
##           latent-mean steps; "same relationships among the variables" is the
##           lagged-path, random-intercept and within-wave covariance steps.
##
##   PART 4  Clinical outcomes: the adjusted condition x appraisal tests, the
##           arm-specific slopes, the single-arm precision (supplement S9) and
##           the fear-of-evaluation probes quoted in supplement S6.4.
##
## MODEL BUILDING. Each model is compared with the LAST ACCEPTED model, never
## with one just rejected; admissibility is checked BEFORE any fit index is read;
## retention requires admissible AND p >= .05 AND |dCFI| <= .010.
##
## SELF-CONTAINED. This block rebuilds its own parcels from `raw`, so it does not
## depend on objects created by Sections 3 to 8, and can be moved or run alone.
## Most of its runtime is in Part 3.
## ============================================================================


## The whole block runs inside local() so that nothing it creates - in
## particular its own copy of the raw data and its own parcel set - can reach
## the rest of the script. Everything it reports is written to csv/ and to
## s6b_condition_multigroup.rds.
local({

  suppressPackageStartupMessages({
    library(readr); library(dplyr); library(tibble); library(purrr); library(tidyr)
    library(lavaan)
  })
  options(width = 132)

  DATA_PATH <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
  raw <- read_csv(DATA_PATH, show_col_types = FALSE)

  CONDS <- c("Exposure Only", "Imagined Supportive Other", "Self-Talk")
  raw$cond <- factor(raw$final_condition, levels = CONDS)
  NG <- length(CONDS)

  V       <- c("B", "L", "C", "P")
  NMFULL  <- c(L = "PCQ-Probability", C = "PCQ-Cost",
               B = "State anxiety",   P = "Positive affect")
  N_ITEMS <- c(L = 7, C = 7, B = 6, P = 5)
  STEM    <- c(L = "pcq_pre_likelihood_%d_p%d",  C = "pcq_pre_consequences_%d_p%d",
               B = "bsam_pre_speech_%d_p%d",     P = "panas_pre_speech_%d_p%d")

  CTL <- list(iter.max = 30000, eval.max = 60000)
  if (!dir.exists("csv")) dir.create("csv")
  hdr <- function(x) cat("\n\n", strrep("=", 100), "\n", x, "\n", strrep("=", 100), "\n", sep = "")

  cat("Arm sizes:\n"); print(table(raw$cond, useNA = "ifany"))

  ## ---------------------------------------------------------------------------
  ## Parcels: identical construction to the reported models.
  ## ---------------------------------------------------------------------------
  pmap <- lapply(V, function(v) {
    cols <- sprintf(STEM[v], seq_len(N_ITEMS[v]), 1)
    f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = raw,
             missing = "fiml", std.lv = TRUE)
    ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
    split(seq_len(N_ITEMS[v])[order(ld$est.std, decreasing = TRUE)],
          rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS[v]))
  }); names(pmap) <- V

  d <- tibble(pid = raw$participant_id, cond = raw$cond)
  for (v in V) for (t in 1:4) for (p in 1:3)
    d[[sprintf("%s%d_%d", v, t, p)]] <-
      rowMeans(raw[, sprintf(STEM[v], pmap[[v]][[as.character(p)]], t)], na.rm = FALSE)
  for (v in V) {
    b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
    for (t in 1:4) for (p in 1:3)
      d[[sprintf("%s%d_%d", v, t, p)]] <- d[[sprintf("%s%d_%d", v, t, p)]] / b
  }

  ## Effect (deviation) coding: the intercept is the grand mean of the three arms
  ## and each code is that arm's deviation from it. Preferred to dummy coding
  ## because no arm is a control and the reference choice would otherwise drive
  ## the estimates.
  d$cE1 <- ifelse(d$cond == CONDS[1], 1, ifelse(d$cond == CONDS[3], -1, 0))
  d$cE2 <- ifelse(d$cond == CONDS[2], 1, ifelse(d$cond == CONDS[3], -1, 0))

  ## ---------------------------------------------------------------------------
  ## Admissibility gate, applied BEFORE any fit index is read.
  ## ---------------------------------------------------------------------------
  admiss <- function(f) {
    if (is.null(f) || inherits(f, "try-error")) return(list(ok = FALSE, why = "not fitted"))
    if (!lavInspect(f, "converged")) return(list(ok = FALSE, why = "did not converge"))
    cv  <- lavInspect(f, "cov.lv"); cvl <- if (is.list(cv)) cv else list(cv)
    ev  <- min(vapply(cvl, function(S) { S <- (S + t(S)) / 2
                        min(Re(eigen(S, only.values = TRUE)$values)) }, numeric(1)))
    neg <- any(vapply(cvl, function(S) any(diag(S) < -1e-6), logical(1)))
    ss  <- standardizedSolution(f)
    mx  <- suppressWarnings(max(abs(ss$est.std[ss$op == "~"]), na.rm = TRUE))
    why <- c(if (ev < -1e-6) sprintf("latent cov not PD (min eig %.4f)", ev),
             if (neg) "negative latent variance",
             if (is.finite(mx) && mx > 1.001) sprintf("standardized path %.3f > 1", mx))
    list(ok = length(why) == 0,
         why = if (length(why)) paste(why, collapse = "; ") else "admissible")
  }
  ok_fit <- function(f) !is.null(f) && !inherits(f, "try-error") && lavInspect(f, "converged")

  FM  <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic")
  FMR <- c("chisq.scaled", "df", "cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")

  ## Cross-group label helper: one label = equal across arms;
  ## c(a_g1, a_g2, a_g3) = free across arms.
  gl <- function(base, free_across_groups) {
    if (free_across_groups) sprintf("c(%s)*", paste0(base, "_g", seq_len(NG), collapse = ","))
    else paste0(base, "*")
  }

  ## Nested-ladder driver implementing the retention rule.
  run_ladder <- function(fits, est = "MLR", label = "") {
    rows <- list(); accepted <- NULL; acc_nm <- NA_character_
    for (nm in names(fits)) {
      f <- fits[[nm]]
      if (!ok_fit(f)) {
        cat(sprintf("  %-40s FAILED TO FIT / DID NOT CONVERGE\n", nm))
        rows[[length(rows) + 1]] <- tibble(model = label, step = nm, verdict = "failed to fit")
        next
      }
      a <- admiss(f); m <- fitMeasures(f, if (est == "MLR") FMR else FM)
      chi <- m[[1]]; cfi <- m[[3]]; rms <- m[[5]]
      if (is.null(accepted)) {
        if (a$ok) { accepted <- f; acc_nm <- nm }
        cat(sprintf("  %-40s chi2(%d)=%8.1f CFI %.3f RMSEA %.3f | %s\n",
                    nm, m[["df"]], chi, cfi, rms,
                    if (a$ok) "baseline, accepted" else paste("INADMISSIBLE:", a$why)))
        rows[[length(rows) + 1]] <- tibble(model = label, step = nm, chisq = chi,
          df = m[["df"]], cfi = cfi, rmsea = rms, srmr = m[[6]], compared_with = NA_character_,
          d_chisq = NA_real_, d_df = NA_real_, p = NA_real_, d_cfi = NA_real_,
          admissible = a$ok,
          verdict = if (a$ok) "baseline, accepted" else paste("inadmissible:", a$why))
        next
      }
      lr <- try(if (est == "MLR") lavTestLRT(accepted, f, method = "satorra.bentler.2010")
                else lavTestLRT(accepted, f), silent = TRUE)
      okl <- !inherits(lr, "try-error")
      dch <- if (okl) abs(lr$`Chisq diff`[2]) else NA_real_
      ddf <- if (okl) abs(lr$`Df diff`[2])    else NA_real_
      pv  <- if (okl) lr$`Pr(>Chisq)`[2]      else NA_real_
      dcf <- as.numeric(fitMeasures(accepted, if (est == "MLR") "cfi.scaled" else "cfi") - cfi)
      keep <- a$ok && !is.na(pv) && pv >= .05 && abs(dcf) <= .010
      cat(sprintf("  %-40s chi2(%d)=%8.1f CFI %.3f RMSEA %.3f | vs %s: dchi2(%s)=%s p=%s dCFI=%+.3f | %s\n",
                  nm, m[["df"]], chi, cfi, rms, sub(" .*", "", acc_nm),
                  ifelse(is.na(ddf), "-", ddf), ifelse(is.na(dch), "-", sprintf("%.2f", dch)),
                  ifelse(is.na(pv), "-", sprintf("%.4f", pv)), dcf,
                  if (!a$ok) paste("INADMISSIBLE:", a$why) else if (keep) "retained" else "REJECTED"))
      rows[[length(rows) + 1]] <- tibble(model = label, step = nm, chisq = chi, df = m[["df"]],
        cfi = cfi, rmsea = rms, srmr = m[[6]], compared_with = acc_nm, d_chisq = dch,
        d_df = ddf, p = pv, d_cfi = dcf, admissible = a$ok,
        verdict = if (!a$ok) paste("inadmissible:", a$why) else if (keep) "retained" else "rejected")
      if (keep) { accepted <- f; acc_nm <- nm }
    }
    list(tab = bind_rows(rows), final = acc_nm, fit = accepted)
  }


  ## ###########################################################################
  ## PART 1. CONDITION AS A TIME-INVARIANT COVARIATE
  ## ###########################################################################
  hdr("PART 1  Condition as a time-invariant covariate: do the arms differ in stable level?")

  ## NOTE. The four-construct model requires the PCQ-Cost random intercept to be
  ## fixed to zero (supplement S7). A random intercept with zero variance cannot
  ## be regressed on anything, so PCQ-Cost is excluded from the covariate paths
  ## here; its trait-level arm comparison is not identified in this model.
  build_tic <- function(vv = V, with_cond = TRUE, drop_ri = character(0)) {
    s <- c()
    for (v in vv) {
      for (t in 1:4)
        s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                          v, t, v, t, v, v, t, v, v, t),
                  sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                  sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                  sprintf("%s%d_3 ~ i%s3*1", v, t, v))
      for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
        s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
      s <- c(s, sprintf("F%s1 ~ 0*1", v))
      for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
      s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
      if (v %in% drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
      for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                               sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
      ## THE TIC — only for random intercepts that have free variance
      if (with_cond && !(v %in% drop_ri))
        s <- c(s, sprintf("RI%s ~ b%s1*cE1 + b%s2*cE2", v, v, v))
    }
    for (q in combn(vv, 2, simplify = FALSE))
      s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1], if (any(q %in% drop_ri)) "0*" else "", q[2]))
    for (a in vv) for (b in vv) s <- c(s, ri_t1(a, b, drop_ri))
    for (t in 2:4) {
      for (y in vv)
        s <- c(s, paste0("w", y, t, " ~ ",
               paste(sprintf("k_%s%s*w%s%d", y, vv, vv, t - 1), collapse = " + ")))
      for (q in combn(vv, 2, simplify = FALSE))
        s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
    }
    for (q in combn(vv, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
    paste(s, collapse = "\n")
  }

  DROP4 <- "C"
  HAVE_RI <- setdiff(V, DROP4)
  fit_nocond <- sem(build_tic(V, FALSE, DROP4), d, missing = "fiml", estimator = "ML", control = CTL)
  fit_cond   <- sem(build_tic(V, TRUE,  DROP4), d, missing = "fiml", estimator = "ML", control = CTL)

  for (nm in c("without condition", "with condition on the random intercepts")) {
    f <- if (nm == "without condition") fit_nocond else fit_cond
    a <- admiss(f); m <- fitMeasures(f, FM)
    cat(sprintf("\n%-42s chi2(%d) = %.1f  CFI %.3f  RMSEA %.3f  SRMR %.3f  [%s]\n",
                nm, m[["df"]], m[["chisq"]], m[["cfi"]], m[["rmsea"]], m[["srmr"]], a$why))
  }
  cat(sprintf("\n  (PCQ-Cost is excluded from the covariate paths: its random intercept is\n"))
  cat(sprintf("   fixed to zero in the four-construct model, per supplement S7.)\n"))

  cat("\n--- Condition effect codes predicting each random intercept ---\n")
  pe <- parameterEstimates(fit_cond, standardized = TRUE)
  tic_tab <- pe |>
    filter(grepl("^b[BLCP][12]$", label)) |>
    transmute(construct = NMFULL[substr(label, 2, 2)],
              arm = ifelse(substr(label, 3, 3) == "1", CONDS[1], CONDS[2]),
              b = est, se, z = est / se, p = pvalue, beta = std.all)
  print(as.data.frame(tic_tab |> mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)

  cat("\n--- Omnibus Wald tests ---\n")
  con_all <- paste(c(sprintf("b%s1 == 0", HAVE_RI), sprintf("b%s2 == 0", HAVE_RI)), collapse = "\n")
  w_all <- lavTestWald(fit_cond, constraints = con_all)
  cat(sprintf("  all condition -> random-intercept paths = 0 : chi2(%d) = %.3f, p = %.4f\n",
              w_all$df, w_all$stat, w_all$p.value))
  tic_omnibus <- tibble(test = "all condition -> random-intercept paths = 0",
                        chisq = w_all$stat, df = w_all$df, p = w_all$p.value)
  for (v in HAVE_RI) {
    ww <- lavTestWald(fit_cond, constraints = sprintf("b%s1 == 0\nb%s2 == 0", v, v))
    cat(sprintf("  %-18s trait level                : chi2(%d) = %6.3f, p = %.4f\n",
                NMFULL[v], ww$df, ww$stat, ww$p.value))
    tic_omnibus <- bind_rows(tic_omnibus,
      tibble(test = paste("condition ->", NMFULL[v], "trait level"),
             chisq = ww$stat, df = ww$df, p = ww$p.value))
  }
  tic_omnibus$p_BH <- p.adjust(tic_omnibus$p, "BH")

  cat("\n--- Do the cross-lagged paths move? ---\n")
  grab_k <- function(f, tag) {
    ss <- standardizedSolution(f); a <- ss[grepl("^k_", ss$label) & ss$op == "~", ]
    a <- a[!duplicated(a$label), ]
    tibble(model = tag, predictor = NMFULL[substr(a$label, 4, 4)],
           outcome = NMFULL[substr(a$label, 3, 3)], beta = a$est.std)
  }
  k_wide <- bind_rows(grab_k(fit_nocond, "without condition"), grab_k(fit_cond, "with condition")) |>
    filter(predictor != outcome) |>
    pivot_wider(names_from = model, values_from = beta) |>
    mutate(difference = `with condition` - `without condition`)
  print(as.data.frame(k_wide |> mutate(across(where(is.numeric), ~round(., 4)))), row.names = FALSE)
  cat(sprintf("\n  largest absolute movement in any cross-lagged path: %.4f\n",
              max(abs(k_wide$difference), na.rm = TRUE)))

  write.csv(tic_tab,     "csv/s6b_condition_tic_paths.csv",     row.names = FALSE)
  write.csv(tic_omnibus, "csv/s6b_condition_tic_omnibus.csv",   row.names = FALSE)
  write.csv(k_wide,      "csv/s6b_condition_tic_crosslags.csv", row.names = FALSE)


  ## ###########################################################################
  ## PART 2. DO ALL ARMS PRODUCE THE SAME AMOUNT OF CHANGE?
  ## ###########################################################################
  hdr("PART 2  Multiple-group latent means: do the arms produce the same amount of change?")

  ## free_int_parcels: parcel numbers whose INTERCEPT is allowed to differ across
  ## arms (partial scalar invariance across groups). Loadings and intercepts stay
  ## invariant across WAVES throughout, as in every reported model.
  build_mg_cfa <- function(v, loadings_eq = TRUE, intercepts_eq = TRUE,
                           free_int_parcels = integer(0), means = "free") {
    s <- c()
    for (t in 1:4) {
      l2 <- gl(sprintf("l%s2", v), !loadings_eq); l3 <- gl(sprintf("l%s3", v), !loadings_eq)
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + %s%s%d_2 + %s%s%d_3", v, t, v, t, l2, v, t, l3, v, t))
      for (p in 1:3)
        s <- c(s, sprintf("%s%d_%d ~ %s1", v, t, p,
                          gl(sprintf("i%s%d", v, p), !intercepts_eq || p %in% free_int_parcels)))
    }
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    for (t in 1:4) s <- c(s, sprintf("F%s%d ~~ F%s%d", v, t, v, t))
    for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("F%s%d ~~ F%s%d", v, q[1], v, q[2]))
    if (means == "free") {
      s <- c(s, sprintf("F%s1 ~ c(0,NA,NA)*1", v))
      for (t in 2:4) s <- c(s, sprintf("F%s%d ~ %s1", v, t, gl(sprintf("m%s%d", v, t), TRUE)))
    } else if (means == "eqbase") {
      s <- c(s, sprintf("F%s1 ~ 0*1", v))
      for (t in 2:4) s <- c(s, sprintf("F%s%d ~ %s1", v, t, gl(sprintf("m%s%d", v, t), TRUE)))
    } else {
      s <- c(s, sprintf("F%s1 ~ 0*1", v))
      for (t in 2:4) s <- c(s, sprintf("F%s%d ~ %s1", v, t, gl(sprintf("m%s%d", v, t), FALSE)))
    }
    paste(s, collapse = "\n")
  }
  mgcfa <- function(v, ...) try(cfa(build_mg_cfa(v, ...), d, group = "cond",
    missing = "fiml", estimator = "MLR", control = CTL), silent = TRUE)

  mg_all <- list(); mg_means <- list(); mg_partial <- list()
  for (v in V) {
    cat(sprintf("\n\n---- %s ----\n", NMFULL[v]))

    f_form <- mgcfa(v, loadings_eq = FALSE, intercepts_eq = FALSE, means = "free")
    f_load <- mgcfa(v, loadings_eq = TRUE,  intercepts_eq = FALSE, means = "free")
    f_int  <- mgcfa(v, loadings_eq = TRUE,  intercepts_eq = TRUE,  means = "free")

    ## Is full scalar invariance ACROSS ARMS tenable? If not, free one parcel
    ## intercept across arms (partial scalar) and use that as the anchor model.
    free_par <- integer(0)
    if (ok_fit(f_load) && ok_fit(f_int)) {
      lr <- try(lavTestLRT(f_load, f_int, method = "satorra.bentler.2010"), silent = TRUE)
      if (!inherits(lr, "try-error") && !is.na(lr$`Pr(>Chisq)`[2]) && lr$`Pr(>Chisq)`[2] < .05) {
        cand <- map_dfr(1:3, function(p) {
          fp <- mgcfa(v, loadings_eq = TRUE, intercepts_eq = TRUE,
                      free_int_parcels = p, means = "free")
          if (!ok_fit(fp)) return(tibble(parcel = p, p_vs_loadings = NA_real_))
          l2 <- try(lavTestLRT(f_load, fp, method = "satorra.bentler.2010"), silent = TRUE)
          tibble(parcel = p,
                 p_vs_loadings = if (inherits(l2, "try-error")) NA_real_ else l2$`Pr(>Chisq)`[2])
        })
        cat("  full scalar invariance across arms rejected; freeing one parcel intercept:\n")
        print(as.data.frame(cand |> mutate(across(where(is.numeric), ~round(., 4)))),
              row.names = FALSE)
        best <- cand$parcel[which.max(replace(cand$p_vs_loadings, is.na(cand$p_vs_loadings), -1))]
        free_par <- best
        cat(sprintf("  -> parcel %d intercept freed across arms (partial scalar invariance)\n", best))
      }
    }
    mg_partial[[v]] <- tibble(construct = NMFULL[v],
                              freed_parcel = if (length(free_par)) free_par else NA_integer_)

    fits <- list(
      "1 measurement form free across arms" = f_form,
      "2 loadings equal across arms"        = f_load,
      "3 parcel intercepts equal"           = if (length(free_par))
          mgcfa(v, loadings_eq = TRUE, intercepts_eq = TRUE,
                free_int_parcels = free_par, means = "free") else f_int,
      "4 arms equal at Session 1"           = mgcfa(v, loadings_eq = TRUE, intercepts_eq = TRUE,
          free_int_parcels = free_par, means = "eqbase"),
      "5 arms equal at every occasion"      = mgcfa(v, loadings_eq = TRUE, intercepts_eq = TRUE,
          free_int_parcels = free_par, means = "eqall"))
    if (length(free_par))
      names(fits)[3] <- sprintf("3 parcel intercepts equal (parcel %d freed)", free_par)

    L <- run_ladder(fits, "MLR", NMFULL[v])
    mg_all[[v]] <- L$tab

    f_anchor <- fits[[3]]
    if (ok_fit(f_anchor)) {
      ## lavaan numbers the groups in order of first appearance in the data, not
      ## in the order of CONDS, so the arm names are read from the fit.
      mm <- parameterEstimates(f_anchor) |>
        filter(op == "~1", grepl(sprintf("^F%s[1-4]$", v), lhs)) |>
        transmute(construct = NMFULL[v], arm = lavInspect(f_anchor, "group.label")[group],
                  occasion = as.integer(substr(lhs, 3, 3)), latent_mean = est, se)
      mg_means[[v]] <- mm
      cat("\n  arm-specific latent means (Session 1 = 0 in the reference arm; baseline-SD units):\n")
      print(as.data.frame(mm |> select(arm, occasion, latent_mean) |>
        pivot_wider(names_from = occasion, values_from = latent_mean,
                    names_prefix = "S") |>
        mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
    }
  }
  mg_table    <- bind_rows(mg_all)
  mg_mean_tab <- bind_rows(mg_means)
  write.csv(mg_table,            "csv/s6b_mg_latent_mean_ladder.csv", row.names = FALSE)
  write.csv(mg_mean_tab,         "csv/s6b_mg_latent_means.csv",       row.names = FALSE)
  write.csv(bind_rows(mg_partial), "csv/s6b_mg_partial_invariance.csv", row.names = FALSE)

  cat("\n\n--- FOCAL TEST: do the arms produce the same amount of change? ---\n")
  focal <- mg_table |> filter(grepl("^5 ", step)) |>
    transmute(construct = model, d_chisq = round(d_chisq, 2), d_df, p = round(p, 4),
              d_cfi = round(d_cfi, 3))
  focal$p_BH <- round(p.adjust(focal$p, "BH"), 4)
  focal$verdict <- ifelse(focal$p_BH >= .05, "no arm difference in amount of change",
                                             "ARMS DIFFER in amount of change")
  print(as.data.frame(focal), row.names = FALSE)
  write.csv(focal, "csv/s6b_mg_focal_change_test.csv", row.names = FALSE)

  ## Baseline (randomization) check on the latent metric
  cat("\n--- Randomization check: were the arms equal at Session 1 on the latent metric? ---\n")
  base_chk <- mg_table |> filter(grepl("^4 ", step)) |>
    transmute(construct = model, d_chisq = round(d_chisq, 2), d_df, p = round(p, 4))
  base_chk$p_BH <- round(p.adjust(base_chk$p, "BH"), 4)
  print(as.data.frame(base_chk), row.names = FALSE)
  write.csv(base_chk, "csv/s6b_mg_baseline_check.csv", row.names = FALSE)


  ## ###########################################################################
  ## PART 3. MULTIPLE-GROUP RI-CLPM
  ## ###########################################################################
  hdr("PART 3  Multiple-group RI-CLPM: do the panel model's assumptions hold across arms?")

  ## Three constructs — the main-text model. Adding positive affect requires a
  ## fixed random intercept even in a single group (S7) and is not viable at
  ## n ~ 117 per arm.
  V3 <- c("B", "L", "C")

  build_mg_riclpm <- function(loadings_eq = TRUE, intercepts_eq = TRUE,
                              free_int = list(), means_eq = FALSE, paths_eq = FALSE,
                              focal_free = FALSE, ri_eq = FALSE, rescov_eq = FALSE,
                              drop_ri = character(0)) {
    s <- c()
    for (v in V3) {
      for (t in 1:4) {
        l2 <- gl(sprintf("l%s2", v), !loadings_eq); l3 <- gl(sprintf("l%s3", v), !loadings_eq)
        s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + %s%s%d_2 + %s%s%d_3", v, t, v, t, l2, v, t, l3, v, t))
        for (p in 1:3)
          s <- c(s, sprintf("%s%d_%d ~ %s1", v, t, p,
                   gl(sprintf("i%s%d", v, p),
                      !intercepts_eq || (p %in% (free_int[[v]] %||% integer(0))))))
      }
      for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
        s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
      s <- c(s, sprintf("F%s1 ~ 0*1", v))
      for (t in 2:4)
        s <- c(s, sprintf("F%s%d ~ %s1", v, t, gl(sprintf("m%s%d", v, t), !means_eq)))
      s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")),
                sprintf("RI%s ~ 0*1", v))
      if (v %in% drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
      else s <- c(s, sprintf("RI%s ~~ %sRI%s", v, gl(sprintf("rv%s", v), !ri_eq), v))
      for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                               sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    }
    for (q in combn(V3, 2, simplify = FALSE))
      s <- c(s, if (any(q %in% drop_ri)) sprintf("RI%s ~~ 0*RI%s", q[1], q[2])
                else sprintf("RI%s ~~ %sRI%s", q[1], gl(sprintf("rc%s%s", q[1], q[2]), !ri_eq), q[2]))
    ## Own-construct initial-condition covariances (MG_OWN, set below): one
    ## value per arm, or one common value when the random-intercept structure is
    ## held equal across arms (ri_eq).
    for (a in V3) for (b in V3) s <- c(s,
      if (MG_OWN && a == b && !(a %in% drop_ri))
        sprintf("RI%s ~~ %sw%s1", a, gl(sprintf("rw%s", a), !ri_eq), a)
      else sprintf("RI%s ~~ 0*w%s1", a, b))
    for (t in 2:4) {
      for (y in V3)
        s <- c(s, paste0("w", y, t, " ~ ",
               paste(sprintf("%sw%s%d", vapply(V3, function(x) {
                 is_focal <- (y == "B" && x %in% c("L", "C"))
                 gl(sprintf("k_%s%s", y, x), !paths_eq || (focal_free && is_focal))
               }, character(1)), V3, t - 1), collapse = " + ")))
      for (q in combn(V3, 2, simplify = FALSE))
        s <- c(s, sprintf("w%s%d ~~ %sw%s%d", q[1], t,
                          gl(sprintf("wc%s%s", q[1], q[2]), !rescov_eq), q[2], t))
    }
    for (q in combn(V3, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
    paste(s, collapse = "\n")
  }
  `%||%` <- function(a, b) if (is.null(a)) b else a

  ## Carry over whatever partial scalar invariance Part 2 established.
  FREE_INT <- list()
  for (v in V3) {
    fp <- bind_rows(mg_partial)$freed_parcel[match(NMFULL[v], bind_rows(mg_partial)$construct)]
    if (!is.na(fp)) FREE_INT[[v]] <- fp
  }
  if (length(FREE_INT))
    cat("Partial scalar invariance carried over from Part 2:\n  ",
        paste(sprintf("%s parcel %d", NMFULL[names(FREE_INT)], unlist(FREE_INT)),
              collapse = "; "), "\n", sep = "")

  mgri <- function(...) try(sem(build_mg_riclpm(..., free_int = FREE_INT), d, group = "cond",
    missing = "fiml", estimator = "MLR", control = CTL), silent = TRUE)

  cat("\n--- Ladder (MLR, Satorra-Bentler scaled differences) ---\n")
  mg_ladder <- function() list(
    "1 measurement form free across arms" = mgri(loadings_eq = FALSE, intercepts_eq = FALSE),
    "2 loadings equal across arms"        = mgri(loadings_eq = TRUE,  intercepts_eq = FALSE),
    "3 parcel intercepts equal"           = mgri(loadings_eq = TRUE,  intercepts_eq = TRUE),
    "4 latent occasion means equal"       = mgri(means_eq = TRUE),
    "5 lagged paths equal"                = mgri(means_eq = TRUE, paths_eq = TRUE),
    "6 random-intercept structure equal"  = mgri(means_eq = TRUE, paths_eq = TRUE, ri_eq = TRUE),
    "7 within-wave covariances equal"     = mgri(means_eq = TRUE, paths_eq = TRUE, ri_eq = TRUE,
                                                 rescov_eq = TRUE))
  ## The targeted test below needs model 6 to be admissible. With about 117
  ## participants per arm the own-construct initial-condition covariances may
  ## not be supportable; if model 6 is then inadmissible, the multiple-group
  ## model keeps the conventional specification (all fixed at 0), and the run
  ## says so.
  MG_OWN <- FREE_RI_T1_OWN
  MGF <- mg_ladder()
  if (MG_OWN && !(ok_fit(MGF[[6]]) && admiss(MGF[[6]])$ok)) {
    cat(sprintf("  Now, with the own-construct initial-condition covariances free, model 6 is\n  inadmissible [%s].\n  The multiple-group model therefore keeps the conventional specification.\n",
                if (ok_fit(MGF[[6]])) admiss(MGF[[6]])$why else "did not converge"))
    MG_OWN <- FALSE
    MGF <- mg_ladder()
  }
  cat(sprintf("  initial-condition specification of the multiple-group model: %s\n",
              if (MG_OWN) "own-construct covariances free" else "conventional (all fixed at 0)"))
  LMG <- run_ladder(MGF, "MLR", "multiple-group RI-CLPM")
  write.csv(LMG$tab, "csv/s6b_mg_riclpm_ladder.csv", row.names = FALSE)
  cat(sprintf("\nSelected: %s\n", LMG$final))

  ## ---------------------------------------------------------------------------
  ## TARGETED TEST. Freeing all 27 lagged parameters across three arms of n ~ 117
  ## is not supportable. The question the paper actually needs answered is narrower:
  ## are the TWO FOCAL cross-lags the same in every arm? This model holds
  ## everything equal across arms except those two, which costs 4 parameters
  ## instead of 18 and is far better determined.
  ## ---------------------------------------------------------------------------
  ## The baseline for this test must itself be ADMISSIBLE. Freeing the
  ## random-intercept structure across arms is not supportable at n ~ 117 (steps
  ## 1-5 above are all inadmissible: the between-person half collapses when split
  ## three ways). The first admissible model is the one that forces the
  ## random-intercept structure equal across arms, so the targeted test is run on
  ## top of that model, not on top of a rejected one.
  cat("\n--- TARGETED: everything equal across arms EXCEPT the two focal cross-lags ---\n")
  f_eq    <- MGF[["6 random-intercept structure equal"]]
  f_focal <- mgri(means_eq = TRUE, paths_eq = TRUE, ri_eq = TRUE, focal_free = TRUE)
  cat(sprintf("  baseline for this test: '6 random-intercept structure equal' [%s]\n",
              admiss(f_eq)$why))
  if (ok_fit(f_eq) && ok_fit(f_focal)) {
    a <- admiss(f_focal); m <- fitMeasures(f_focal, FMR)
    cat(sprintf("  focal-free model: chi2(%d)=%.1f CFI %.3f RMSEA %.3f [%s]\n",
                m[["df"]], m[["chisq.scaled"]], m[["cfi.scaled"]], m[["rmsea.scaled"]], a$why))
    lr <- try(lavTestLRT(f_eq, f_focal, method = "satorra.bentler.2010"), silent = TRUE)
    if (!inherits(lr, "try-error"))
      cat(sprintf("  do the two focal cross-lags differ across arms? scaled chi2(%d) = %.2f, p = %.4f\n",
                  abs(lr$`Df diff`[2]), abs(lr$`Chisq diff`[2]), lr$`Pr(>Chisq)`[2]))
    ss <- standardizedSolution(f_focal)
    ## group numbers follow lavaan's group order (see the note in Part 2)
    foc <- ss |> filter(op == "~", grepl("^k_B[LC]_g[123]$", label)) |>
      transmute(path = ifelse(grepl("k_BL", label), "Probability -> next anxiety",
                                                    "Cost -> next anxiety"),
                arm = lavInspect(f_focal, "group.label")[as.integer(sub(".*_g", "", label))],
                beta = est.std, se, ci_lo = ci.lower, ci_hi = ci.upper, p = pvalue) |>
      distinct(path, arm, .keep_all = TRUE)
    cat("\n  focal cross-lags, estimated separately in each arm:\n")
    print(as.data.frame(foc |> mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
    write.csv(foc, "csv/s6b_mg_focal_crosslags_by_arm.csv", row.names = FALSE)
    for (pth in c("k_BL", "k_BC")) {
      wf <- try(lavTestWald(f_focal, constraints =
        sprintf("%s_g1 == %s_g2\n%s_g2 == %s_g3", pth, pth, pth, pth)), silent = TRUE)
      if (!inherits(wf, "try-error"))
        cat(sprintf("  %s equal across arms: Wald chi2(%d) = %.3f, p = %.4f\n",
                    ifelse(pth == "k_BL", "probability -> anxiety", "cost -> anxiety      "),
                    wf$df, wf$stat, wf$p.value))
    }
  } else {
    cat("  targeted model could not be fitted.\n")
  }

  ## ###########################################################################
  ## PART 4. THE CLINICAL-OUTCOME CLAUSE
  ## ###########################################################################
  hdr("PART 4  Clinical outcomes: exact adjusted moderation p values, and cost by arm")

  ## Supplement S6.4 depends on numbers that Section 9 does not print.
  ##
  ##   (a) Whether condition moderates the appraisal-to-outcome association in
  ##       each outcome, with Benjamini-Hochberg adjustment across the four
  ##       outcomes: as condition x appraisal (4a) and as the three-way time x
  ##       condition x appraisal that matches the estimand of Table 2 (4b).
  ##
  ##   (b) What happens in each arm. The pooled Table 2 shows no cost association
  ##       surviving correction, and a moderation test is not an arm-specific
  ##       estimate. This part fits the arm-specific simple slopes directly, so
  ##       what S6.4 says about single arms rests on estimates rather than on
  ##       inference from an omnibus test.
  ##
  ## Uses the Section 1 objects when this block runs inside the reproduction
  ## script, and rebuilds them from `raw` when it is run standalone.

  suppressPackageStartupMessages({library(lme4); library(lmerTest); library(broom.mixed)})
  ctl4 <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))

  if (exists("build_outcome_long", envir = globalenv()) &&
      exists("person_means",       envir = globalenv())) {
    cat("Using person_means / clinical / build_outcome_long from Section 1.\n")
    .bol <- get("build_outcome_long", envir = globalenv())
  } else {
    cat("Standalone run: rebuilding person_means and clinical from raw.\n")
    pcq_deltas4 <- raw |> dplyr::transmute(
      participant_id, final_condition,
      L_in_1 = pcq_post_likelihood_p1_total - pcq_pre_likelihood_p1_total,
      L_in_2 = pcq_post_likelihood_p2_total - pcq_pre_likelihood_p2_total,
      L_in_3 = pcq_post_likelihood_p3_total - pcq_pre_likelihood_p3_total,
      L_in_4 = pcq_post_likelihood_p4_total - pcq_pre_likelihood_p4_total,
      C_in_1 = pcq_post_consequences_p1_total - pcq_pre_consequences_p1_total,
      C_in_2 = pcq_post_consequences_p2_total - pcq_pre_consequences_p2_total,
      C_in_3 = pcq_post_consequences_p3_total - pcq_pre_consequences_p3_total,
      C_in_4 = pcq_post_consequences_p4_total - pcq_pre_consequences_p4_total,
      L_ax_1 = pcq_pre_likelihood_p2_total - pcq_post_likelihood_p1_total,
      L_ax_2 = pcq_pre_likelihood_p3_total - pcq_post_likelihood_p2_total,
      L_ax_3 = pcq_pre_likelihood_p4_total - pcq_post_likelihood_p3_total,
      C_ax_1 = pcq_pre_consequences_p2_total - pcq_post_consequences_p1_total,
      C_ax_2 = pcq_pre_consequences_p3_total - pcq_post_consequences_p2_total,
      C_ax_3 = pcq_pre_consequences_p4_total - pcq_post_consequences_p3_total)
    person_means <- pcq_deltas4 |> rowwise() |>
      mutate(L_in_mean = mean(c(L_in_1, L_in_2, L_in_3, L_in_4), na.rm = TRUE),
             C_in_mean = mean(c(C_in_1, C_in_2, C_in_3, C_in_4), na.rm = TRUE),
             L_ax_mean = mean(c(L_ax_1, L_ax_2, L_ax_3), na.rm = TRUE),
             C_ax_mean = mean(c(C_ax_1, C_ax_2, C_ax_3), na.rm = TRUE)) |> ungroup() |>
      select(participant_id, final_condition, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean) |>
      mutate(across(c(L_in_mean, C_in_mean, L_ax_mean, C_ax_mean),
                    ~ ifelse(is.nan(.), NA_real_, .)))
    clinical <- raw |> dplyr::transmute(participant_id,
      bfoes_t1 = bfoes_total_p1, bfoes_t4 = bfoes_total_p4, bfoes_t5 = bfoes_total_p5,
      bfoes_t6 = bfoes_total_p6, bfoes_t7 = bfoes_total_p7,
      psas_t1 = psas_total_p1, psas_t4 = psas_total_p4, psas_t5 = psas_total_p5,
      psas_t6 = psas_total_p6, psas_t7 = psas_total_p7,
      lsas_t1 = lsas_total_p1, lsas_t4 = lsas_total_p4, lsas_t5 = lsas_total_p5,
      lsas_t7 = lsas_total_p7,
      oasis_t1 = oasis_total_p1, oasis_t4 = oasis_total_p4, oasis_t5 = oasis_total_p5,
      oasis_t7 = oasis_total_p7)
    .bol <- function(outcome_name, timepoints) {
      cols <- paste0(outcome_name, "_", timepoints)
      clinical |> select(participant_id, all_of(cols)) |>
        pivot_longer(-participant_id, names_to = "time_f", values_to = "y") |>
        mutate(time_f = sub(paste0("^", outcome_name, "_"), "", time_f)) |>
        filter(!is.na(y)) |> inner_join(person_means, by = "participant_id")
    }
  }

  PRED4 <- c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean")
  ## Standardization as in main-text Table 2: predictor SD over participants in
  ## the full sample (pred_sd_person, Section 1), outcome SD over the analysis
  ## frame of all arms. Rebuilt here only when this block is run standalone.
  if (!exists("pred_sd_person"))
    pred_sd_person <- vapply(PRED4, function(v) sd(person_means[[v]], na.rm = TRUE), numeric(1))
  H3SET <- list(bfoes = c("t1","t4","t5","t6","t7"), psas = c("t1","t4","t5","t6","t7"),
                lsas  = c("t1","t4","t5","t7"),      oasis = c("t1","t4","t5","t7"))
  h3_dat <- function(o) {
    dd <- .bol(o, H3SET[[o]]) |> drop_na(y, all_of(PRED4), final_condition)
    dd$time_f <- relevel(factor(dd$time_f, levels = H3SET[[o]]), ref = "t1")
    dd$final_condition <- factor(dd$final_condition, levels = CONDS)
    dd
  }
  base_rhs <- paste0("y ~ time_f * (", paste(PRED4, collapse = " + "), ")")

  ## --- 4a. Condition x appraisal moderation, with BH-adjusted p ---------------
  cond_moderation <- map_dfr(names(H3SET), function(o) {
    dd <- h3_dat(o)
    m0 <- lmer(as.formula(paste(base_rhs, "+ time_f * final_condition + (1 | participant_id)")),
               dd, REML = FALSE, control = ctl4)
    m1 <- lmer(as.formula(paste(base_rhs, "+ time_f * final_condition +",
               paste(sprintf("final_condition:%s", PRED4), collapse = " + "),
               "+ (1 | participant_id)")), dd, REML = FALSE, control = ctl4)
    z <- anova(m0, m1)
    tibble(outcome = toupper(o), chisq = z$Chisq[2], df = z$Df[2], p = z$`Pr(>Chisq)`[2])
  })
  cond_moderation$p_BH <- p.adjust(cond_moderation$p, "BH")
  cat("\n--- Does condition moderate the appraisal-to-outcome association? ---\n")
  print(as.data.frame(cond_moderation |> mutate(across(where(is.numeric), ~round(., 4)))),
        row.names = FALSE)
  cat(sprintf("\n  SMALLEST BH-adjusted p across the four outcomes = %.3f\n",
              min(cond_moderation$p_BH)))
  write.csv(cond_moderation, "csv/s6b_h3_condition_moderation.csv", row.names = FALSE)

  ## --- 4b. Three-way moderation: does condition modify the REPORTED estimand? --
  ## The test in 4a adds condition x appraisal, which asks whether condition
  ## modifies the appraisal MAIN effect. The quantity actually reported in Table 2
  ## is the TIME x appraisal interaction, so the test that matches the reported
  ## estimand is the THREE-WAY time x condition x appraisal. Both are printed;
  ## the three-way is the one that matches the reported estimand.
  full_rhs <- paste0("y ~ time_f * final_condition * (", paste(PRED4, collapse = " + "), ")")
  cond_moderation3 <- map_dfr(names(H3SET), function(o) {
    dd <- h3_dat(o)
    m0 <- lmer(as.formula(paste(base_rhs, "+ time_f * final_condition + (1 | participant_id)")),
               dd, REML = FALSE, control = ctl4)
    m3 <- lmer(as.formula(paste(full_rhs, "+ (1 | participant_id)")),
               dd, REML = FALSE, control = ctl4)
    z <- anova(m0, m3)
    tibble(outcome = toupper(o), chisq = z$Chisq[2], df = z$Df[2], p = z$`Pr(>Chisq)`[2])
  })
  cond_moderation3$p_BH <- p.adjust(cond_moderation3$p, "BH")
  cat("\n--- THREE-WAY: does condition modify the time x appraisal interaction? ---\n")
  print(as.data.frame(cond_moderation3 |> mutate(across(where(is.numeric), ~round(., 4)))),
        row.names = FALSE)
  cat(sprintf("\n  SMALLEST BH-adjusted p (three-way) = %.3f\n", min(cond_moderation3$p_BH)))
  write.csv(cond_moderation3, "csv/s6b_h3_condition_moderation_3way.csv", row.names = FALSE)

  ## --- 4c. Arm-specific time x appraisal slopes -------------------------------
  ## Read from the full three-way model with condition releveled to each arm in
  ## turn, so each row is that arm's own time x appraisal interaction at the last
  ## available occasion of the outcome - which is where the pooled probability
  ## effects are largest and where a cost effect, if one existed in any arm, would
  ## be most visible. This is what supports the phrase "in any arm".
  arm_slopes <- map_dfr(names(H3SET), function(o) {
    dd <- h3_dat(o); last_t <- tail(H3SET[[o]], 1)
    map_dfr(CONDS, function(g) {
      dd$final_condition <- relevel(factor(dd$final_condition, levels = CONDS), ref = g)
      m <- lmer(as.formula(paste(full_rhs, "+ (1 | participant_id)")),
                dd, REML = FALSE, control = ctl4)
      td <- broom.mixed::tidy(m, effects = "fixed", conf.int = TRUE)
      ysd <- sd(model.response(model.frame(m)), na.rm = TRUE)
      map_dfr(PRED4, function(pv) {
        r <- td[td$term == sprintf("time_f%s:%s", last_t, pv), ]
        if (!nrow(r)) return(NULL)
        tibble(outcome = toupper(o), occasion = last_t, arm = g, predictor = pv,
               b = r$estimate, se = r$std.error, p = r$p.value,
               ## same standardization as main-text Table 2
               std_beta = r$estimate * pred_sd_person[[pv]] / ysd)
      })
    })
  })
  arm_slopes <- arm_slopes |> group_by(predictor) |> mutate(p_BH = p.adjust(p, "BH")) |> ungroup()

  cat("\n--- Arm-specific time x appraisal interactions at the final occasion ---\n")
  cat("    (BH correction within predictor family, across the 12 outcome x arm cells)\n")
  for (pv in PRED4) {
    cat(sprintf("\n  %s\n", pv))
    print(as.data.frame(arm_slopes |> filter(predictor == pv) |>
      select(outcome, arm, std_beta, p, p_BH) |>
      mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
  }
  cost_rows <- arm_slopes |> filter(predictor %in% c("C_in_mean", "C_ax_mean"))
  cat(sprintf("\n  COST, across all %d outcome x arm cells: %d nominally significant, %d surviving BH.\n",
              nrow(cost_rows), sum(cost_rows$p < .05), sum(cost_rows$p_BH < .05)))
  prob_rows <- arm_slopes |> filter(predictor %in% c("L_in_mean", "L_ax_mean"))
  cat(sprintf("  PROBABILITY, across all %d outcome x arm cells: %d nominally significant, %d surviving BH.\n",
              nrow(prob_rows), sum(prob_rows$p < .05), sum(prob_rows$p_BH < .05)))
  write.csv(arm_slopes, "csv/s6b_h3_arm_specific_slopes.csv", row.names = FALSE)

  ## --- 4c2. Achieved precision within one arm (supplement S9; main-text
  ## Discussion, 'single-arm estimates had limited power'). Each arm holds about a third of the sample, so the smallest
  ## standardized interaction detectable at alpha = .05 with 80% power (2.80
  ## standard errors, as in S9) is larger than the full-sample 0.23. The standard
  ## error is put on the standardized scale with the same factor as std_beta.
  arm_detect <- arm_slopes |>
    mutate(se_std = se * abs(std_beta / b), detectable = 2.80 * se_std,
           appraisal = ifelse(grepl("^L_", predictor), "probability", "cost"))
  arm_detect_sum <- arm_detect |> group_by(outcome, appraisal) |>
    summarise(min_detectable = min(detectable), max_detectable = max(detectable),
              .groups = "drop")
  cat("\n--- Smallest detectable standardized interaction within one arm (final occasion) ---\n")
  print(as.data.frame(arm_detect_sum |> mutate(across(where(is.numeric), ~round(., 2)))),
        row.names = FALSE)
  cat(sprintf("  Range over the four outcomes: probability %.2f to %.2f, cost %.2f to %.2f (full sample: 0.23).\n",
              min(arm_detect$detectable[arm_detect$appraisal == "probability"]),
              max(arm_detect$detectable[arm_detect$appraisal == "probability"]),
              min(arm_detect$detectable[arm_detect$appraisal == "cost"]),
              max(arm_detect$detectable[arm_detect$appraisal == "cost"])))
  write.csv(arm_detect, "csv/s9_single_arm_detectable.csv", row.names = FALSE)

  ## --- 4d. Localizing the three-way effect around the feedback booster ---------
  ## Where the three-way test is significant, it matters WHEN. Individually
  ## tailored written feedback plus a booster exposure was delivered at t6, and the
  ## manuscript already brackets t6 and t7 as reflecting the exposures and the
  ## feedback combined. The same three-way test is therefore refitted on the
  ## PRE-feedback occasions alone (t1, t4, t5), which are the occasions the central
  ## findings rest on, and on baseline plus the POST-feedback occasions (t1, t6, t7).
  loc3 <- map_dfr(c("bfoes", "psas"), function(o) {
    map_dfr(list(list(tp = H3SET[[o]],          lab = "all occasions"),
                 list(tp = c("t1","t4","t5"),   lab = "pre-feedback only"),
                 list(tp = c("t1","t6","t7"),   lab = "baseline + post-feedback")),
      function(s) {
        dd <- .bol(o, s$tp) |> drop_na(y, all_of(PRED4), final_condition)
        dd$time_f <- relevel(factor(dd$time_f, levels = s$tp), ref = "t1")
        dd$final_condition <- factor(dd$final_condition, levels = CONDS)
        m0 <- lmer(as.formula(paste0("y ~ time_f*(", paste(PRED4, collapse = "+"),
                   ") + time_f*final_condition + (1|participant_id)")),
                   dd, REML = FALSE, control = ctl4)
        m3 <- lmer(as.formula(paste0("y ~ time_f*final_condition*(",
                   paste(PRED4, collapse = "+"), ") + (1|participant_id)")),
                   dd, REML = FALSE, control = ctl4)
        z <- anova(m0, m3)
        tibble(outcome = toupper(o), occasions = s$lab, chisq = z$Chisq[2],
               df = z$Df[2], p = z$`Pr(>Chisq)`[2],
               n_rows = nrow(dd), n_pid = n_distinct(dd$participant_id))
      })
  })
  cat("\n--- Where is the three-way effect located, relative to the t6 feedback? ---\n")
  print(as.data.frame(loc3 |> mutate(across(where(is.numeric), ~round(., 4)))), row.names = FALSE)
  cat("\n  The occasions the central findings rest on are t4 and t5, which precede\n")
  cat("  the feedback entirely. Read the 'pre-feedback only' rows for those.\n")
  write.csv(loc3, "csv/s6b_h3_threeway_localisation.csv", row.names = FALSE)

  ## --- 4e. Probing the fear-of-evaluation three-way ---------------------------
  ## Where a three-way test is significant it has to be unpacked, and the unpacking
  ## has to survive the obvious alternative explanations. Four steps:
  ##   (i)   which predictor carries the omnibus (drop its three-way terms);
  ##   (ii)  the arm-specific association at each occasion, read off the same model
  ##         (the association with the LEVEL at that occasion, baseline included;
  ##         the change-from-baseline interactions supplement S6.4 quotes are
  ##         computed in (iv));
  ##   (iii) whether the pattern survives outside the 75-parameter three-way model,
  ##         by refitting the ORDINARY Aim 3 model separately within each arm, and
  ##         whether it is explained by restricted predictor range in one arm;
  ##   (iv)  whether the cost reversal is a suppression effect of the correlated
  ##         probability predictors.
  probe_out <- "bfoes"
  pd_ <- .bol(probe_out, H3SET[[probe_out]]) |> drop_na(y, all_of(PRED4), final_condition)
  pd_$time_f <- relevel(factor(pd_$time_f, levels = H3SET[[probe_out]]), ref = "t1")
  pd_$final_condition <- factor(pd_$final_condition, levels = CONDS)
  ## Same standardization as main-text Table 2 (pred_sd_person; outcome SD over
  ## the analysis frame of all arms), so the arm-specific estimates below are on
  ## the scale of the pooled estimates they are compared with
  ysd_ <- sd(pd_$y, na.rm = TRUE); xsd_ <- pred_sd_person[PRED4]
  m3_ <- lmer(as.formula(paste0("y ~ time_f*final_condition*(", paste(PRED4, collapse = "+"),
              ") + (1|participant_id)")), pd_, REML = FALSE, control = ctl4)

  cat("\n--- (i) Which predictor carries the three-way? ---\n")
  per_pred <- map_dfr(PRED4, function(v) {
    oth <- setdiff(PRED4, v)
    m0 <- lmer(as.formula(paste0("y ~ time_f*final_condition*(", paste(oth, collapse = "+"),
               ") + time_f*", v, " + final_condition*", v, " + (1|participant_id)")),
               pd_, REML = FALSE, control = ctl4)
    z <- anova(m0, m3_)
    tibble(predictor = v, chisq = z$Chisq[2], df = z$Df[2], p = z$`Pr(>Chisq)`[2])
  })
  per_pred$p_BH <- p.adjust(per_pred$p, "BH")
  print(as.data.frame(per_pred |> mutate(across(where(is.numeric), ~round(., 4)))), row.names = FALSE)

  cat("\n--- (ii) Arm-specific slope at each occasion (standardized) ---\n")
  cat("    PCQ change is coded NEGATIVE = appraisal reduction and higher BFOES = more\n")
  cat("    fear, so a POSITIVE slope means greater reduction predicts LOWER fear.\n")
  armslope <- map_dfr(PRED4, function(v) {
    et <- emmeans::emtrends(m3_, ~ final_condition | time_f, var = v)
    s <- as.data.frame(summary(et, infer = TRUE))
    names(s)[names(s) == paste0(v, ".trend")] <- "trend"
    tibble(predictor = v, arm = as.character(s$final_condition),
           occasion = as.character(s$time_f), b = s$trend, se = s$SE,
           p = s$p.value, std_b = s$trend * xsd_[[v]] / ysd_)
  })
  for (v in PRED4) {
    cat(sprintf("\n  %s\n", v))
    print(as.data.frame(armslope |> filter(predictor == v) |> select(arm, occasion, std_b) |>
      pivot_wider(names_from = occasion, values_from = std_b) |>
      mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
  }
  armctr <- map_dfr(PRED4, function(v) {
    et <- emmeans::emtrends(m3_, ~ final_condition | time_f, var = v)
    s <- as.data.frame(summary(pairs(et), infer = TRUE))
    tibble(predictor = v, contrast = as.character(s$contrast),
           occasion = as.character(s$time_f), std_diff = s$estimate * xsd_[[v]] / ysd_,
           p = s$p.value)
  })

  cat("\n--- (iii) Does it survive OUTSIDE the three-way model? ---\n")
  cat("    Ordinary Aim 3 model refitted separately within each arm (standardized\n")
  cat("    as in Table 2, by the pooled SDs, so the arms are on one scale).\n")
  sep_arm <- map_dfr(CONDS, function(g) {
    d1 <- pd_ |> filter(final_condition == g)
    d1$time_f <- relevel(factor(d1$time_f, levels = H3SET[[probe_out]]), ref = "t1")
    m <- lmer(as.formula(paste0("y ~ time_f*(", paste(PRED4, collapse = "+"),
              ") + (1|participant_id)")), d1, REML = FALSE, control = ctl4)
    td <- broom.mixed::tidy(m, effects = "fixed")
    map_dfr(PRED4, function(v) map_dfr(H3SET[[probe_out]][-1], function(tt) {
      r <- td[td$term == sprintf("time_f%s:%s", tt, v), ]
      if (!nrow(r)) return(NULL)
      tibble(arm = g, predictor = v, occasion = tt,
             std_b = r$estimate * xsd_[[v]] / ysd_, p = r$p.value)
    }))
  })
  for (v in PRED4) {
    cat(sprintf("\n  %s\n", v))
    print(as.data.frame(sep_arm |> filter(predictor == v) |> select(arm, occasion, std_b) |>
      pivot_wider(names_from = occasion, values_from = std_b) |>
      mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
  }
  cat("\n  Predictor SD by arm (a restricted range in one arm would attenuate its slope):\n")
  print(as.data.frame(pd_ |> distinct(participant_id, .keep_all = TRUE) |>
    group_by(final_condition) |>
    summarise(n = n(), across(all_of(PRED4), ~round(sd(., na.rm = TRUE), 2)))), row.names = FALSE)

  ## (iv) Is the cost reversal a suppression effect? Probability and cost change
  ##      overlap, and a weaker predictor entered with a correlated, stronger one
  ##      can take the opposite sign (suppression; Conger, 1974). Its signature:
  ##      near zero or positive on its own, negative once the stronger predictor
  ##      is added, and the stronger predictor's coefficient grows. The three-way
  ##      model of (ii) is therefore refitted with each appraisal alone (its two
  ##      person-level predictors, as in Section 18), and the overlap of the two
  ##      appraisals is reported by arm. The estimate compared is each arm's time x
  ##      appraisal interaction, the quantity of main-text Table 2: the slope at an
  ##      occasion minus the slope at baseline, i.e. the association with change
  ##      from baseline. (The slopes printed in (ii) are the associations with the
  ##      level at each occasion and include the baseline slope.) Supplement S6.4.
  cat("\n--- (iv) Is the cost reversal a suppression effect? ---\n")
  sup_cor <- pd_ |> distinct(participant_id, .keep_all = TRUE) |> group_by(final_condition) |>
    summarise(n = n(), r_in = cor(L_in_mean, C_in_mean), r_ax = cor(L_ax_mean, C_ax_mean),
              .groups = "drop")
  cat("  Correlation of person-level probability and cost change, by arm\n")
  cat("  (r_in in-session, r_ax across-session):\n")
  print(as.data.frame(sup_cor |> mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)
  arm_int <- function(m, preds, label) map_dfr(preds, function(v) {
    et <- emmeans::emtrends(m, ~ time_f | final_condition, var = v)
    s <- as.data.frame(summary(emmeans::contrast(et, "trt.vs.ctrl", ref = 1, adjust = "none"),
                               infer = TRUE))
    tibble(model = label, predictor = v, arm = as.character(s$final_condition),
           occasion = sub(" - .*", "", as.character(s$contrast)),
           std_int = s$estimate * xsd_[[v]] / ysd_, p = s$p.value)
  })
  one_appraisal <- function(preds, label) {
    f <- as.formula(paste0("y ~ time_f*final_condition*(", paste(preds, collapse = "+"),
                           ") + (1|participant_id)"))
    m <- lmer(f, pd_, REML = FALSE, control = ctl4)
    tests <- map_dfr(preds, function(v) {
      m0 <- lmer(update(f, as.formula(paste0(". ~ . - time_f:final_condition:", v))),
                 pd_, REML = FALSE, control = ctl4)
      z <- anova(m0, m)
      tibble(model = label, predictor = v, chisq = z$Chisq[2], df = z$Df[2], p = z$`Pr(>Chisq)`[2])
    })
    tests$p_BH <- p.adjust(tests$p, "BH")
    list(int = arm_int(m, preds, label), tests = tests)
  }
  sup_cost <- one_appraisal(c("C_in_mean", "C_ax_mean"), "cost alone")
  sup_prob <- one_appraisal(c("L_in_mean", "L_ax_mean"), "probability alone")
  sup_tab <- bind_rows(arm_int(m3_, PRED4, "both appraisals"), sup_cost$int, sup_prob$int)
  cat("\n  Arm-specific time x appraisal interactions (standardized; change from\n")
  cat("  baseline), both appraisals entered vs each alone:\n")
  for (v in PRED4) {
    cat(sprintf("\n  %s\n", v))
    print(as.data.frame(sup_tab |> filter(predictor == v) |> select(model, arm, occasion, std_int) |>
      pivot_wider(names_from = occasion, values_from = std_int) |> arrange(arm, model) |>
      mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
  }
  sup_tests <- bind_rows(sup_cost$tests, sup_prob$tests)
  cat("\n  Arm x time x predictor, each appraisal alone (BH within model; with both\n")
  cat("  appraisals entered, see (i)):\n")
  print(as.data.frame(sup_tests |> mutate(across(where(is.numeric), ~round(., 4)))), row.names = FALSE)
  rng <- function(x) sprintf("%.2f to %.2f", min(x), max(x))
  ca <- sup_tab |> filter(model == "cost alone")
  cat(sprintf("\n  Cost alone: %d of %d arm x occasion interactions negative (range %s).\n",
              sum(ca$std_int < 0), nrow(ca), rng(ca$std_int)))
  pick <- function(mod, v) sup_tab$std_int[sup_tab$model == mod & sup_tab$predictor == v &
                                             sup_tab$arm == "Self-Talk"]
  cat(sprintf("  Self-imagery, in-session cost: alone %s; with probability %s.\n",
              rng(pick("cost alone", "C_in_mean")), rng(pick("both appraisals", "C_in_mean"))))
  cat(sprintf("  Self-imagery, in-session probability: alone %s; with cost %s.\n",
              rng(pick("probability alone", "L_in_mean")), rng(pick("both appraisals", "L_in_mean"))))
  write.csv(sup_cor,   "csv/s6b_bfoes_suppression_cor.csv",    row.names = FALSE)
  write.csv(sup_tab,   "csv/s6b_bfoes_suppression_interactions.csv", row.names = FALSE)
  write.csv(sup_tests, "csv/s6b_bfoes_suppression_tests.csv",  row.names = FALSE)

  write.csv(per_pred, "csv/s6b_bfoes_per_predictor_threeway.csv", row.names = FALSE)
  write.csv(armslope, "csv/s6b_bfoes_armslopes_by_occasion.csv", row.names = FALSE)
  write.csv(armctr,   "csv/s6b_bfoes_arm_contrasts.csv",         row.names = FALSE)
  write.csv(sep_arm,  "csv/s6b_bfoes_separate_by_arm.csv",       row.names = FALSE)
  saveRDS(list(tic = fit_cond, tic_nocond = fit_nocond,
               mg_cfa_table = mg_table, mg_means = mg_mean_tab,
               mg_partial = bind_rows(mg_partial), mg_riclpm = MGF,
               mg_riclpm_ladder = LMG$tab, focal = if (exists("f_focal")) f_focal else NULL),
          "s6b_condition_multigroup.rds")
  cat("\n\nWrote csv/s6b_*.csv and s6b_condition_multigroup.rds\n")
})   ## end of Section 9b local()


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 10 - latent (disattenuated) version of the nested model\n")
cat("## supplement S10\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## Latent (disattenuated) version of the Aim 2 nested model.
## Each predictor is a single-indicator latent variable whose residual variance
## is fixed at (1 - reliability) x observed variance, so the structural
## coefficients are corrected for measurement error.
##
## Reliability of a change score d = x2 - x1 with equally reliable components:
##     rel(d) = 1 - 2(1 - omega) * s^2 / var(d)
## computed here from one omega per scale (OMEGA below), the mean variance s^2
## of the two scores and the observed variance of the difference. Levels use
## omega directly.
## ============================================================================
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(tibble); library(lavaan)
})
options(width = 108)

raw <- read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                show_col_types = FALSE)
g <- function(stem, s) raw[[sprintf(stem, s)]]
trans <- bind_rows(lapply(1:3, function(s) tibble(
  pid = raw$participant_id,
  entry_L = g("pcq_pre_likelihood_p%d_total", s),
  entry_C = g("pcq_pre_consequences_p%d_total", s),
  entry_B = g("bsam_pre_speech_total_p%d", s) * 6,
  post_L  = g("pcq_post_likelihood_p%d_total", s),
  post_C  = g("pcq_post_consequences_p%d_total", s),
  next_L  = g("pcq_pre_likelihood_p%d_total", s + 1),
  next_C  = g("pcq_pre_consequences_p%d_total", s + 1),
  y       = g("bsam_pre_speech_total_p%d", s + 1) * 6))) |>
  mutate(in_L = post_L - entry_L, in_C = post_C - entry_C,
         ax_L = next_L - post_L,  ax_C = next_C - post_C)

OMEGA <- c(L = .96, C = .96, B = .91)     # scale reliabilities used throughout

## reliability of a difference of two measurements of the same scale
rel_diff <- function(x1, x2, omega) {
  s2 <- mean(c(var(x1, na.rm = TRUE), var(x2, na.rm = TRUE)))
  vd <- var(x2 - x1, na.rm = TRUE)
  max(0, 1 - (2 * (1 - omega) * s2) / vd)
}
rel <- c(
  in_L = rel_diff(trans$entry_L, trans$post_L, OMEGA["L"]),
  in_C = rel_diff(trans$entry_C, trans$post_C, OMEGA["C"]),
  ax_L = rel_diff(trans$post_L,  trans$next_L, OMEGA["L"]),
  ax_C = rel_diff(trans$post_C,  trans$next_C, OMEGA["C"]),
  entry_L = OMEGA[["L"]], entry_C = OMEGA[["C"]], entry_B = OMEGA[["B"]])
cat("Reliabilities used to fix residual variances:\n")
print(round(rel, 3))

PR <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
d <- trans |> mutate(across(all_of(PR), ~ as.numeric(scale(.)))) |> drop_na(y, all_of(PR))
d$y <- as.numeric(scale(d$y))
cat(sprintf("\nN rows = %d (transitions), participants = %d\n",
            nrow(d), n_distinct(d$pid)))

## observed (all predictors z-scored so variance is 1)
build <- function(latent) {
  s <- c()
  for (p in PR) {
    if (latent) {
      s <- c(s, sprintf("f%s =~ 1*%s", p, p),
                sprintf("%s ~~ %.6f*%s", p, 1 - rel[[p]], p))
    }
  }
  rhs <- if (latent) paste0("f", PR) else PR
  s <- c(s, paste("y ~", paste(sprintf("b_%s*%s", PR, rhs), collapse = " + ")))
  ## let the predictors covary
  vv <- if (latent) paste0("f", PR) else PR
  for (i in seq_along(vv)) for (j in seq_along(vv)) if (i < j)
    s <- c(s, sprintf("%s ~~ %s", vv[i], vv[j]))
  paste(s, collapse = "\n")
}

fit_o <- sem(build(FALSE), data = d, missing = "fiml", estimator = "MLR")
fit_l <- sem(build(TRUE),  data = d, missing = "fiml", estimator = "MLR")

show <- function(f, lab) {
  ss <- standardizedSolution(f)
  k <- ss[grepl("^b_", ss$label) & ss$op == "~", ]
  k <- k[!duplicated(k$label), ]
  cat(sprintf("\n---- %s ----\n", lab))
  print(data.frame(predictor = sub("^b_", "", k$label),
                   beta = round(k$est.std, 3), se = round(k$se, 3),
                   CI = sprintf("[%.3f, %.3f]", k$ci.lower, k$ci.upper),
                   p = round(k$pvalue, 4)), row.names = FALSE)
  invisible(k)
}
ko <- show(fit_o, "OBSERVED-SCORE (single level, ignores clustering)")
kl <- show(fit_l, "LATENT, residual variances fixed from reliability")

cat("\n---- Change in each coefficient after disattenuation ----\n")
cmp <- data.frame(predictor = sub("^b_", "", ko$label),
                  observed = round(ko$est.std, 3),
                  latent = round(kl$est.std[match(ko$label, kl$label)], 3))
cmp$change <- round(cmp$latent - cmp$observed, 3)
print(cmp, row.names = FALSE)

cat("\n---- Probability versus cost, tested in each model ----\n")
for (f in list(list(fit_o, "observed"), list(fit_l, "latent"))) {
  for (pr in list(c("b_in_L", "b_in_C", "in-session"),
                  c("b_ax_L", "b_ax_C", "across-session"),
                  c("b_entry_L", "b_entry_C", "pre-speech level"))) {
    w <- try(lavTestWald(f[[1]], constraints = paste0(pr[1], " == ", pr[2])), silent = TRUE)
    if (!inherits(w, "try-error"))
      cat(sprintf("  %-8s %-18s chi2(%d) = %6.3f, p = %.4f\n",
                  f[[2]], pr[3], w$df, w$stat, w$p.value))
  }
}
saveRDS(list(observed = fit_o, latent = fit_l, rel = rel), "h2_nested_latent.rds")
cat("\nSaved h2_nested_latent.rds\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 11 - achieved precision, coefficient comparison and dominance\n")
cat("## Data Analytic Approach precision sentence; supplement S9 and S10\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## Precision, coefficient comparison and dominance 
##  A. Achieved-precision sensitivity (minimum detectable effect) per model
##     family, to replace the simulation-based power sentence that is
##     inconsistent with the freed RI-CLPM.
##  B. Which change coefficient better predicts next-session anxiety:
##     coefficient comparison plus a general dominance analysis.
##  C. Within- versus between-person decomposition of the nested model.
##  D. Feasibility of a latent (disattenuated) version of the nested model.
## A is reported in supplement S9; B and B2 in supplement S10 (B2 in the note
## to Table S12). C and D are superseded by Section 13 Part 4 and Section 10.
## ============================================================================
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(tibble)
  library(lme4); library(lmerTest); library(lavaan)
})
options(width = 110)
sep <- function(s) cat("\n\n", strrep("=", 88), "\n", s, "\n", strrep("=", 88), "\n", sep = "")

MDE <- function(se) 2.802 * se          # 80% power, two-tailed alpha = .05

## ---------------------------------------------------------------------------
sep("A. ACHIEVED PRECISION: MINIMUM DETECTABLE EFFECT (80% POWER)")
cat("MDE = (z_.975 + z_.80) x SE = 2.80 x SE. Derived from the same standard\n")
cat("errors that produced the reported p values, so it cannot contradict them.\n")

## H2 freed and pooled
P <- readRDS("sem_h2_primary_v43.rds")
bb <- P$blockB
cl <- bb[bb$type == "cross-lag", ]
cat(sprintf("\nAim 2 freed RI-CLPM, cross-lags: median SE = %.3f -> MDE |beta| = %.2f\n",
            median(cl$se), MDE(median(cl$se))))
cat(sprintf("  (range of SEs %.3f to %.3f -> MDE %.2f to %.2f)\n",
            min(cl$se), max(cl$se), MDE(min(cl$se)), MDE(max(cl$se))))
kp <- P$pooled
kpc <- kp[kp$type == "cross-lag", ]
cat(sprintf("H2 pooled RI-CLPM, cross-lags: median SE = %.3f -> MDE |beta| = %.2f\n",
            median(kpc$se), MDE(median(kpc$se))))
cat("  Freeing the paths costs precision: each estimate uses one transition.\n")
if (!is.null(P$fit_conventional)) {
  zc <- standardizedSolution(P$fit_conventional)
  zc <- zc[grepl("^kALL_", zc$label) & zc$op == "~", ]; zc <- zc[!duplicated(zc$label), ]
  zc <- zc[substr(zc$label, 6, 6) != substr(zc$label, 7, 7), ]
  cat(sprintf("  Conventional specification, pooled cross-lags: median SE = %.3f -> MDE |beta| = %.2f\n",
              median(zc$se), MDE(median(zc$se))))
}

## H1 interval model
## these reads used to be wrapped in if (file.exists(...)). Previously nothing in
## the driver wrote the contrasts file - only the out-of-driver export script did - so
## on a clean checkout the guard skipped the block silently, the run still exited 0,
## and supplement S9's interval-contrast threshold had no reproducible source. Section 1
## now writes both files, so a missing input is a genuine failure and must stop.
h1f <- "csv/h1_model2_interval_subscale_contrasts.csv"
if (!file.exists(h1f))
  stop("missing ", h1f, " - Section 1 must run first")
h1 <- read.csv(h1f)
secol <- grep("^SE$|std.error", names(h1), value = TRUE)[1]
cat(sprintf("\nAim 1 interval-level subscale contrasts: SE = %s -> MDE = %s (raw points)\n",
            paste(sprintf("%.3f", h1[[secol]]), collapse = ", "),
            paste(sprintf("%.2f", MDE(h1[[secol]])), collapse = ", ")))

## H3
h3f <- "csv/table2_h3_primary_outcomes.csv"
if (!file.exists(h3f))
  stop("missing ", h3f, " - Section 1 must run first")
h3 <- read.csv(h3f)
h3$se_std <- h3$std_beta / (h3$estimate / h3$std.error)
cat(sprintf("H3 time x appraisal interactions: median SE(std) = %.3f -> MDE |beta| = %.2f\n",
            median(abs(h3$se_std), na.rm = TRUE),
            MDE(median(abs(h3$se_std), na.rm = TRUE))))

## ---------------------------------------------------------------------------
## Nested-model data, rebuilt exactly as in Section 6
## ---------------------------------------------------------------------------
raw <- read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                show_col_types = FALSE)
g <- function(stem, s) raw[[sprintf(stem, s)]]
trans <- bind_rows(lapply(1:3, function(s) tibble(
  pid = raw$participant_id, trans = s,
  entry_L = g("pcq_pre_likelihood_p%d_total", s),
  entry_C = g("pcq_pre_consequences_p%d_total", s),
  entry_B = g("bsam_pre_speech_total_p%d", s) * 6,
  post_L  = g("pcq_post_likelihood_p%d_total", s),
  post_C  = g("pcq_post_consequences_p%d_total", s),
  next_L  = g("pcq_pre_likelihood_p%d_total", s + 1),
  next_C  = g("pcq_pre_consequences_p%d_total", s + 1),
  y       = g("bsam_pre_speech_total_p%d", s + 1) * 6))) |>
  mutate(in_L = post_L - entry_L, in_C = post_C - entry_C,
         ax_L = next_L - post_L,  ax_C = next_C - post_C)
ZC <- c("entry_L", "entry_C", "entry_B", "in_L", "in_C", "ax_L", "ax_C")
d <- trans |> mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |> drop_na(y, all_of(ZC))
ctl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
FX <- "entry_B + in_L + in_C + ax_L + ax_C + entry_L + entry_C"
m_best <- lmer(as.formula(paste("y ~", FX, "+ (1|pid)")), data = d, REML = FALSE,
               control = ctl)

sep("B. WHICH CHANGE COEFFICIENT PREDICTS NEXT-SESSION ANXIETY BETTER?")
co <- summary(m_best)$coefficients
ysd <- sd(d$y, na.rm = TRUE)
tabB <- data.frame(term = rownames(co), b = co[, "Estimate"], se = co[, "Std. Error"],
                   p = co[, "Pr(>|t|)"])
tabB <- tabB[tabB$term != "(Intercept)", ]
tabB$beta_std <- tabB$b / ysd            # predictors already z-scored
cat("\nSelected model, unstandardized and fully standardized:\n")
print(tabB |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)

## Wald tests on the linear contrast b(probability) - b(cost). Both predictors are
## in the same model and both are z-scored, so the contrast is interpretable and
## its standard error comes from the fitted variance-covariance matrix.
##
## WHAT THESE COMPARE. Predictive strength, not rate of change: the outcome is the
## NEXT session's pre-speech state anxiety, and each predictor is a change score, so
## a larger coefficient means a one-SD difference in that appraisal's change is
## associated with a larger difference in next-session anxiety. The rate-of-change
## comparison between the subscales is a different test entirely and lives in
## Section 1 (trajectory Model 1, probability minus cost = 0.065, p = .303).
##
## WHICH VARIANCE. This model enters each predictor as a single z-scored term, so
## these contrasts POOL within-person and between-person variance. The contrasts
## computed separately for the two components are in Section 13
## PART 4, which fits the hybrid decomposition that main-text Table 1 reports.
## Earlier versions printed these to the console only, which is why the supplement
## quoted a number no file carried.
cat("\nDirect comparison of paired coefficients (Wald), pooled model:\n")
h2_lvc_pooled <- do.call(rbind, lapply(
  list(c("in_L", "in_C", "in-session change"),
       c("ax_L", "ax_C", "across-session change"),
       c("entry_L", "entry_C", "pre-speech level")), function(pr) {
  L <- rep(0, nrow(co)); names(L) <- rownames(co)
  L[pr[1]] <- 1; L[pr[2]] <- -1
  est <- sum(L * co[, "Estimate"])
  V <- as.matrix(vcov(m_best))
  se <- sqrt(as.numeric(t(L) %*% V %*% L))
  z <- est / se
  cat(sprintf("  %-36s difference = %6.3f, SE = %.3f, z = %5.2f, p = %.4f\n",
              paste(pr[3], "probability vs cost"), est, se, z, 2 * pnorm(-abs(z))))
  data.frame(component = "pooled", predictor = pr[3], difference = est,
             se = se, z = z, p = 2 * pnorm(-abs(z)))
}))
dir.create("csv", showWarnings = FALSE)
write.csv(h2_lvc_pooled, "csv/h2_likelihood_vs_cost_pooled.csv", row.names = FALSE)
cat("  (positive = probability coefficient larger, i.e. probability change is the\n")
cat("   stronger predictor of next-session anxiety)\n")
cat("  Wrote csv/h2_likelihood_vs_cost_pooled.csv\n")

## general dominance over the four change predictors (levels always retained)
sep("B2. GENERAL DOMINANCE ANALYSIS (marginal R-squared)")
r2m <- function(fit) {
  vf <- var(as.vector(model.matrix(fit) %*% fixef(fit)))
  vr <- sum(as.numeric(VarCorr(fit))) + sigma(fit)^2
  vf / (vf + vr)
}
preds <- c("in_L", "in_C", "ax_L", "ax_C")
base <- "entry_B + entry_L + entry_C"        # always retained
subsets <- unlist(lapply(0:length(preds), function(k) combn(preds, k, simplify = FALSE)),
                  recursive = FALSE)
r2 <- setNames(vapply(subsets, function(sset) {
  f <- paste("y ~", base, if (length(sset)) paste("+", paste(sset, collapse = " + ")) else "",
             "+ (1|pid)")
  r2m(lmer(as.formula(f), data = d, REML = FALSE, control = ctl))
}, numeric(1)), vapply(subsets, function(s)
   if (length(s)) paste(sort(s), collapse = ",") else "(none)", character(1)))

gd <- setNames(numeric(length(preds)), preds)
for (p_ in preds) {
  others <- setdiff(preds, p_)
  contrib <- c()
  for (k in 0:length(others)) {
    for (sset in combn(others, k, simplify = FALSE)) {
      a <- if (length(sset)) paste(sort(sset), collapse = ",") else "(none)"
      b <- paste(sort(c(sset, p_)), collapse = ",")
      contrib <- c(contrib, r2[[b]] - r2[[a]])
    }
  }
  gd[p_] <- mean(contrib)
}
cat("\nAverage incremental contribution to marginal R-squared, over all subsets\n")
cat("(pre-speech levels and the autoregression retained in every model):\n")
print(data.frame(predictor = names(gd), general_dominance = round(gd, 5),
                 share = sprintf("%.1f%%", 100 * gd / sum(gd))), row.names = FALSE)

sep("C. WITHIN- VERSUS BETWEEN-PERSON DECOMPOSITION")
dw <- d |> group_by(pid) |>
  mutate(across(all_of(c("in_L", "in_C", "ax_L", "ax_C")),
                list(bw = ~ mean(.x), wi = ~ .x - mean(.x)), .names = "{.col}_{.fn}")) |>
  ungroup()
m_wb <- lmer(y ~ entry_B + entry_L + entry_C +
               in_L_bw + in_C_bw + ax_L_bw + ax_C_bw +
               in_L_wi + in_C_wi + ax_L_wi + ax_C_wi + (1 | pid),
             data = dw, REML = FALSE, control = ctl)
co2 <- summary(m_wb)$coefficients
co2 <- co2[rownames(co2) != "(Intercept)", , drop = FALSE]
print(data.frame(term = rownames(co2), b = round(co2[, "Estimate"], 3),
                 se = round(co2[, "Std. Error"], 3),
                 p = round(co2[, "Pr(>|t|)"], 4)), row.names = FALSE)
## refit the undecomposed model on the SAME frame so the LRT is legal
m_base_wb <- lmer(y ~ entry_B + entry_L + entry_C + in_L + in_C + ax_L + ax_C + (1 | pid),
                  data = dw, REML = FALSE, control = ctl)
.lr <- anova(m_base_wb, m_wb)
cat(sprintf("\nLRT against the undecomposed model: chi2(%d) = %.2f, p = %.4f\n",
            .lr$Df[2], .lr$Chisq[2], .lr$`Pr(>Chisq)`[2]))
for (pr in list(c("in_L_bw", "in_L_wi", "probability in-session, between vs within"),
                c("in_C_bw", "in_C_wi", "cost in-session, between vs within"),
                c("ax_L_bw", "ax_L_wi", "probability across-session, between vs within"),
                c("ax_C_bw", "ax_C_wi", "cost across-session, between vs within"))) {
  L <- rep(0, nrow(summary(m_wb)$coefficients))
  names(L) <- rownames(summary(m_wb)$coefficients)
  L[pr[1]] <- 1; L[pr[2]] <- -1
  est <- sum(L * summary(m_wb)$coefficients[, "Estimate"])
  V <- as.matrix(vcov(m_wb)); se <- sqrt(as.numeric(t(L) %*% V %*% L)); z <- est / se
  cat(sprintf("  %-44s difference = %6.3f, p = %.4f\n", pr[3], est, 2 * pnorm(-abs(z))))
}

sep("D. LATENT (DISATTENUATED) VERSION: IS IT FEASIBLE?")
## Single-indicator latents with residual variance fixed from reliability of the
## change score. omega for each PCQ subscale is about .96, so the reliability of
## a difference of two such scores is 1 - (1-.96)/(1-r_pre_post).
rel_change <- function(x1, x2, omega = .96) {
  r <- cor(x1, x2, use = "complete.obs")
  1 - (2 * (1 - omega)) / (2 * (1 - r))
}
cat("\nEstimated reliability of each observed change score:\n")
for (nm in list(c("entry_L", "post_L", "probability in-session"),
                c("entry_C", "post_C", "cost in-session"),
                c("post_L", "next_L", "probability across-session"),
                c("post_C", "next_C", "cost across-session"))) {
  rr <- rel_change(trans[[nm[1]]], trans[[nm[2]]])
  cat(sprintf("  %-28s reliability = %.3f\n", nm[3], rr))
}
cat("\nA latent version fixes each change score's residual variance at (1 - rel) x var,\n")
cat("which is a one-line addition in lavaan. Feasibility is reported above: any\n")
cat("reliability at or below zero cannot support a latent factor.\n")

saveRDS(list(best = m_best, wb = m_wb, dominance = gd, tabB = tabB),
        "v43_precision_and_nested.rds")
cat("\nSaved v43_precision_and_nested.rds\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 12 - why the reciprocal multilevel models were removed\n")
cat("## not reported in the paper (formerly supplement S4.3)\n")
cat(strrep("#", 78), "\n", sep = "")


## This block (formerly PCQ_mlm_adequacy_checks.R) defines a helper of its own called
## person_means, which masks the participant-level data frame of the same name
## built in Section 1 and needed again by Sections 13 and 14. Keep a copy and put
## it back, so the sections after this one see the data frame they expect.
.person_means_section1 <- person_means


## ============================================================================
## MLM adequacy checks
## ----------------------------------------------------------------------------
## Addresses the three limitations of univariate time-varying-predictor MLMs
## (Curran & Bauer, 2011; centerstat MLM-L §6.4):
##
##   L1  Observed (manifest) person means carry sampling error, which biases the
##       BETWEEN-person effect toward the WITHIN-person effect.
##   L2  Person-mean centering assumes the time-varying predictor has no
##       systematic trajectory.
##   L3  Reciprocal lead-lag effects cannot be estimated in a univariate model;
##       fitting two separate models is not equivalent to the joint system.
##
## This block reads the data file directly and writes no files. It does replace
## person_means with a helper function; the Section 1 data frame is saved
## above and restored after the block.
##
## Parts
##   1. Reliability of the person-mean change scores            -> L1
##   2. Do the change scores themselves trend across occasions?  -> L2
##   3. H2 / H3 robustness: occasion-centering & complete cases  -> L1 + L2
##   4. Joint bivariate (multivariate) MLM of the two directions -> L3
## ============================================================================

suppressMessages({
  library(dplyr); library(tidyr); library(purrr); library(tibble)
  library(lme4);  library(lmerTest); library(broom.mixed); library(nlme)
})

data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw <- readr::read_csv(data_path, show_col_types = FALSE)
g   <- function(p) raw[[p]]
z   <- function(x) as.numeric(scale(x))

## Interval change scores, same conventions as Section 1
## (negative = improvement for PCQ and BSAM)
deltas <- raw |> transmute(
  pid = participant_id, cond = final_condition,
  L_in_1 = pcq_post_likelihood_p1_total   - pcq_pre_likelihood_p1_total,
  L_in_2 = pcq_post_likelihood_p2_total   - pcq_pre_likelihood_p2_total,
  L_in_3 = pcq_post_likelihood_p3_total   - pcq_pre_likelihood_p3_total,
  L_in_4 = pcq_post_likelihood_p4_total   - pcq_pre_likelihood_p4_total,
  C_in_1 = pcq_post_consequences_p1_total - pcq_pre_consequences_p1_total,
  C_in_2 = pcq_post_consequences_p2_total - pcq_pre_consequences_p2_total,
  C_in_3 = pcq_post_consequences_p3_total - pcq_pre_consequences_p3_total,
  C_in_4 = pcq_post_consequences_p4_total - pcq_pre_consequences_p4_total,
  L_ax_1 = pcq_pre_likelihood_p2_total    - pcq_post_likelihood_p1_total,
  L_ax_2 = pcq_pre_likelihood_p3_total    - pcq_post_likelihood_p2_total,
  L_ax_3 = pcq_pre_likelihood_p4_total    - pcq_post_likelihood_p3_total,
  C_ax_1 = pcq_pre_consequences_p2_total  - pcq_post_consequences_p1_total,
  C_ax_2 = pcq_pre_consequences_p3_total  - pcq_post_consequences_p2_total,
  C_ax_3 = pcq_pre_consequences_p4_total  - pcq_post_consequences_p3_total)

fams <- list(L_in = paste0("L_in_", 1:4), C_in = paste0("C_in_", 1:4),
             L_ax = paste0("L_ax_", 1:3), C_ax = paste0("C_ax_", 1:3))

# ===========================================================================
# Part 1. L1 — reliability of the observed person means
# ===========================================================================
# The hybrid decomposition enters each participant's ARITHMETIC MEAN change as
# the between-person predictor. That mean is a manifest score with sampling
# error. Its reliability is the Spearman-Brown function of the change score's
# ICC and the number of intervals the participant actually contributed.

cat("\n=== 1. Reliability of the person-mean change scores (L1) ===\n")
rel_table <- map_dfr(names(fams), function(f) {
  long <- deltas |> select(pid, all_of(fams[[f]])) |>
    pivot_longer(-pid, names_to = "occ", values_to = "y") |> drop_na()
  m   <- lmer(y ~ 1 + (1 | pid), data = long, REML = TRUE)
  v   <- as.data.frame(VarCorr(m)); icc <- v$vcov[1] / sum(v$vcov)
  k   <- long |> count(pid) |> pull(n)
  ci  <- try(suppressWarnings(suppressMessages(
           confint(m, parm = "theta_", method = "profile", oldNames = FALSE))),
         silent = TRUE)
  tibble(family = f,
         between_SD = v$sdcor[1],
         between_SD_lo = if (inherits(ci, "try-error")) NA_real_ else ci[1, 1],
         between_SD_hi = if (inherits(ci, "try-error")) NA_real_ else ci[1, 2],
         icc = icc, n_pid = length(k), k_mean = mean(k),
         reliability_person_mean = mean(k * icc / (1 + (k - 1) * icc)))
})
print(as.data.frame(rel_table |> mutate(across(where(is.numeric), ~round(., 3)))))

cat("\n-- empirical split-half check --\n")
for (f in c("L_in", "C_in")) {
  v <- fams[[f]]
  r <- cor(rowMeans(deltas[, v[c(1, 3)]]), rowMeans(deltas[, v[c(2, 4)]]),
           use = "complete.obs")
  cat(sprintf("%-5s odd/even halves r = %+.3f -> Spearman-Brown = %.3f\n",
              f, r, 2 * r / (1 + r)))
}
for (f in c("L_ax", "C_ax")) {
  v <- fams[[f]]; r <- cor(deltas[[v[1]]], deltas[[v[3]]], use = "complete.obs")
  cat(sprintf("%-5s occ1 vs occ3   r = %+.3f -> Spearman-Brown(3) = %.3f\n",
              f, r, 3 * r / (1 + 2 * r)))
}

# ===========================================================================
# Part 2. L2 — do the change scores themselves trend across occasions?
# ===========================================================================
# Differencing is the standard remedy for a trending predictor, but it only
# works if the DIFFERENCES are themselves stationary. If they trend, a person
# mean taken over an unbalanced set of intervals is not on a common scale across
# participants.

cat("\n=== 2. Occasion means of each change score (L2) ===\n")
for (f in names(fams)) {
  mm <- sapply(fams[[f]], function(v) mean(deltas[[v]], na.rm = TRUE))
  cat(sprintf("%-5s : %s | range %.2f\n", f,
              paste(sprintf("%6.2f", mm), collapse = " "), diff(range(mm))))
}

cat("\n-- person mean by number of intervals contributed (k) --\n")
print(as.data.frame(map_dfr(names(fams), function(f) {
  M <- as.matrix(deltas[, fams[[f]]])
  tibble(family = f, k = rowSums(!is.na(M)), pm = rowMeans(M, na.rm = TRUE)) |>
    filter(k > 0) |> group_by(family, k) |>
    summarise(n = n(), mean_person_mean = round(mean(pm), 2), .groups = "drop")
})))

# ===========================================================================
# Part 3. Aim 2 / Aim 3 robustness to L1 + L2
# ===========================================================================
# Spec 1 = as published (raw person means)
# Spec 2 = person means of occasion-centered deltas (removes the L2 trend)
# Spec 3 = complete cases only (maximum reliability of the person means)

mk_trans <- function(t) tibble(
  pid = raw$participant_id, transition = t,
  bsam_next = g(paste0("bsam_pre_speech_total_p", t + 1)),
  bsam_at_t = g(paste0("bsam_pre_speech_total_p", t)),
  L_in = g(paste0("pcq_post_likelihood_p",   t, "_total")) - g(paste0("pcq_pre_likelihood_p",   t, "_total")),
  C_in = g(paste0("pcq_post_consequences_p", t, "_total")) - g(paste0("pcq_pre_consequences_p", t, "_total")),
  L_ax = g(paste0("pcq_pre_likelihood_p",   t + 1, "_total")) - g(paste0("pcq_post_likelihood_p",   t, "_total")),
  C_ax = g(paste0("pcq_pre_consequences_p", t + 1, "_total")) - g(paste0("pcq_post_consequences_p", t, "_total")))

trans <- map_dfr(1:3, mk_trans) |>
  left_join(raw |> transmute(pid = participant_id,
                             base_L = z(pcq_pre_likelihood_p1_total),
                             base_C = z(pcq_pre_consequences_p1_total)), by = "pid")
trans$transition <- factor(trans$transition)
foc <- c("L_in", "C_in", "L_ax", "C_ax")

decompose <- function(df, center_occasion = FALSE) {
  for (v in c(foc, "bsam_at_t")) {
    x <- df[[v]]
    if (center_occasion)
      x <- x - ave(x, df$transition, FUN = function(u) mean(u, na.rm = TRUE))
    m <- ave(x, df$pid, FUN = function(u)
           ifelse(is.nan(mean(u, na.rm = TRUE)), NA_real_, mean(u, na.rm = TRUE)))
    df[[paste0(v, "_mean")]] <- m
    df[[paste0(v, "_dev")]]  <- x - m
  }
  df
}

run_h2 <- function(df, label) {
  d <- df |> drop_na(bsam_next, L_in_dev, C_in_dev, L_ax_dev, C_ax_dev,
                     bsam_at_t_dev, base_L, base_C)
  f <- lmer(bsam_next ~ L_in_dev + C_in_dev + L_ax_dev + C_ax_dev +
              L_in_mean + C_in_mean + L_ax_mean + C_ax_mean +
              bsam_at_t_dev + bsam_at_t_mean + base_L + base_C +
              transition + (1 | pid),
            data = d, REML = FALSE,
            control = lmerControl(optimizer = "bobyqa",
                                  optCtrl = list(maxfun = 1e5)))
  ys <- sd(d$bsam_next, na.rm = TRUE)
  tidy(f, effects = "fixed") |>
    filter(grepl("^[LC]_(in|ax)_(dev|mean)$", term)) |>
    mutate(spec = label,
           beta = round(estimate * sapply(term, function(v) sd(d[[v]], na.rm = TRUE)) / ys, 3),
           p_FDR = round(p.adjust(p.value, "BH"), 3)) |>
    select(spec, term, beta, p_FDR)
}

cat("\n=== 3a. Aim 2 (Table 1) across the three specifications ===\n")
h2_robust <- bind_rows(
  run_h2(decompose(trans, FALSE), "1_as_published"),
  run_h2(decompose(trans, TRUE),  "2_occasion_centered"),
  run_h2(decompose(trans |> group_by(pid) |>
                     filter(sum(!is.na(L_ax)) == 3) |> ungroup(), FALSE),
         "3_complete_cases"))
print(as.data.frame(h2_robust |>
  pivot_wider(id_cols = term, names_from = spec, values_from = c(beta, p_FDR))))

person_means <- function(center_occ, complete_only) {
  o <- tibble(pid = deltas$pid)
  for (f in names(fams)) {
    M <- as.matrix(deltas[, fams[[f]]])
    if (center_occ) M <- sweep(M, 2, colMeans(M, na.rm = TRUE))
    k <- rowSums(!is.na(M)); v <- rowMeans(M, na.rm = TRUE)
    if (complete_only) v[k < ncol(M)] <- NA
    o[[paste0(f, "_mean")]] <- v
  }
  o |> left_join(deltas |> select(pid, cond), by = "pid")
}

run_h3 <- function(stem, tps, P, label) {
  dat <- map_dfr(tps, function(t) {
    cn <- paste0(stem, "_total_p", t)
    if (!cn %in% names(raw)) return(NULL)
    tibble(pid = raw$participant_id, time = paste0("t", t), y = raw[[cn]])
  }) |> drop_na(y) |> inner_join(P, by = "pid") |>
    drop_na(L_in_mean, C_in_mean, L_ax_mean, C_ax_mean)
  dat$time <- factor(dat$time, levels = paste0("t", tps))
  f <- lmer(y ~ time * (L_in_mean + L_ax_mean + C_in_mean + C_ax_mean) +
              (1 | pid), data = dat, REML = FALSE,
            control = lmerControl(optimizer = "bobyqa",
                                  optCtrl = list(maxfun = 1e5)))
  ys <- sd(dat$y, na.rm = TRUE)
  tidy(f, effects = "fixed") |> filter(grepl("^time.*_mean$", term)) |>
    mutate(pred = sub("^time[^:]*:", "", term),
           tp   = sub(":.*", "", sub("^time", "", term)),
           beta = round(estimate * sapply(pred, function(v) sd(P[[v]], na.rm = TRUE)) / ys, 2),
           p_FDR = round(p.adjust(p.value, "BH"), 3),
           outcome = stem, spec = label) |>
    select(outcome, spec, tp, pred, beta, p_FDR)
}

cat("\n=== 3b. H3 (Table 2) across the three specifications ===\n")
specs <- list("1_as_published"      = person_means(FALSE, FALSE),
              "2_occasion_centered" = person_means(TRUE,  FALSE),
              "3_complete_cases"    = person_means(FALSE, TRUE))
for (o in list(list("bfoes", c(1,4,5,6,7)), list("psas", c(1,4,5,6,7)),
               list("lsas",  c(1,4,5,7)),   list("oasis", c(1,4,5,7)))) {
  res <- imap_dfr(specs, function(P, nm) run_h3(o[[1]], o[[2]], P, nm))
  cat("\n--", toupper(o[[1]]), "--\n")
  print(as.data.frame(res |> pivot_wider(id_cols = c(tp, pred),
                                         names_from = spec,
                                         values_from = c(beta, p_FDR))))
}

# ===========================================================================
# Part 4. L3 — the two reciprocal directions as ONE joint model
# ===========================================================================
# The two directions are stacked into a single bivariate multilevel model: one
# long frame, a `dv` indicator, every term interacted with `dv`, correlated
# person random effects across equations, and a free cross-equation residual
# correlation. Forcing the equations independent reproduces the two separate
# models exactly; freeing the cross-equation correlation is the joint system.
#
# NOTE ON THE ACROSS-SESSION INTERVAL. By construction
#     L_ax(t) = pre_L(t+1) - post_L(t)   contains pre_L(t+1), the reciprocal
#                                        equation's OUTCOME
#     B_ax(t) = bsam_pre(t+1) - bsam_post(t) contains bsam_next, the forward
#                                        equation's OUTCOME
# so each equation's outcome sits algebraically inside the other equation's
# predictor. The joint model is therefore NOT identified in that interval: the
# residual cross-equation correlation runs to the -1 boundary and the
# log-likelihood diverges. Only the in-session interval is free of this overlap.

bi <- map_dfr(1:3, function(t) tibble(
  pid = raw$participant_id, transition = t,
  bsam_next = g(paste0("bsam_pre_speech_total_p", t + 1)),
  L_next    = g(paste0("pcq_pre_likelihood_p", t + 1, "_total")),
  bsam_at   = g(paste0("bsam_pre_speech_total_p", t)),
  L_at      = g(paste0("pcq_pre_likelihood_p", t, "_total")),
  L_in = g(paste0("pcq_post_likelihood_p", t, "_total")) - g(paste0("pcq_pre_likelihood_p", t, "_total")),
  L_ax = g(paste0("pcq_pre_likelihood_p", t + 1, "_total")) - g(paste0("pcq_post_likelihood_p", t, "_total")),
  B_in = g(paste0("bsam_post_speech_total_p", t)) - g(paste0("bsam_pre_speech_total_p", t)),
  B_ax = g(paste0("bsam_pre_speech_total_p", t + 1)) - g(paste0("bsam_post_speech_total_p", t))))
dec1 <- function(df, v) {
  m <- ave(df[[v]], df$pid, FUN = function(u)
         ifelse(is.nan(mean(u, na.rm = TRUE)), NA_real_, mean(u, na.rm = TRUE)))
  df[[paste0(v, "_dev")]] <- df[[v]] - m; df[[paste0(v, "_mean")]] <- m; df
}
for (v in c("L_in","L_ax","B_in","B_ax","bsam_at","L_at")) bi <- dec1(bi, v)
bi <- bi |> drop_na(bsam_next, L_next, L_in_dev, L_ax_dev, B_in_dev, B_ax_dev,
                    bsam_at_dev, L_at_dev)
bi$transition <- factor(bi$transition)

cat("\n=== 4a. Overlap between the two equations ===\n")
cat(sprintf("cor(L_ax, L_next)     = %+.3f  <- fwd predictor vs reciprocal OUTCOME\n", cor(bi$L_ax, bi$L_next)))
cat(sprintf("cor(B_ax, bsam_next)  = %+.3f  <- reciprocal predictor vs fwd OUTCOME\n", cor(bi$B_ax, bi$bsam_next)))
cat(sprintf("cor(L_in, L_next)     = %+.3f  <- in-session: no overlap\n", cor(bi$L_in, bi$L_next)))
cat(sprintf("cor(B_in, bsam_next)  = %+.3f  <- in-session: no overlap\n", cor(bi$B_in, bi$bsam_next)))

eqA <- bi |> transmute(pid, transition, dv = "A", y = z(bsam_next),
  x_in = z(L_in_dev), x_ax = z(L_ax_dev),
  xb_in = z(L_in_mean), xb_ax = z(L_ax_mean),
  ar = z(bsam_at_dev), arb = z(bsam_at_mean))
eqB <- bi |> transmute(pid, transition, dv = "B", y = z(L_next),
  x_in = z(B_in_dev), x_ax = z(B_ax_dev),
  xb_in = z(B_in_mean), xb_ax = z(B_ax_mean),
  ar = z(L_at_dev), arb = z(L_at_mean))
st <- bind_rows(eqA, eqB) |>
  mutate(dv = factor(dv), occ = factor(paste0(pid, "_", transition))) |>
  arrange(pid, occ, dv)

fml_all <- y ~ 0 + dv + dv:x_in + dv:x_ax + dv:xb_in + dv:xb_ax +
                dv:ar + dv:arb + dv:transition
fml_in  <- y ~ 0 + dv + dv:x_in + dv:xb_in + dv:ar + dv:arb + dv:transition

cat("\n=== 4b. All intervals, equations forced INDEPENDENT (= two separate models) ===\n")
m_ind <- lme(fml_all, random = list(pid = pdDiag(~ 0 + dv)),
             weights = varIdent(form = ~ 1 | dv), data = st, method = "ML",
             control = lmeControl(opt = "optim", msMaxIter = 500))
print(round(summary(m_ind)$tTable[grep("x_in|x_ax|xb_in|xb_ax",
      rownames(summary(m_ind)$tTable)), c("Value","Std.Error","p-value")], 3))

cat("\n=== 4c. All intervals, cross-equation correlation FREED (joint system) ===\n")
m_joint <- lme(fml_all, random = ~ 0 + dv | pid,
               correlation = corCompSymm(form = ~ 1 | pid/occ),
               data = st, method = "ML",
               control = lmeControl(opt = "optim", msMaxIter = 1000, niterEM = 50))
print(round(summary(m_joint)$tTable[grep("x_in|x_ax|xb_in|xb_ax",
      rownames(summary(m_joint)$tTable)), c("Value","Std.Error","p-value")], 3))
cat(sprintf("residual cross-equation r = %+.4f (a value at -1 = NOT IDENTIFIED)\n",
            as.numeric(coef(m_joint$modelStruct$corStruct, unconstrained = FALSE))[1]))
cat(sprintf("logLik independent = %.1f ; logLik joint = %.1f (divergence = degenerate)\n",
            as.numeric(logLik(m_ind)), as.numeric(logLik(m_joint))))

cat("\n=== 4d. IN-SESSION ONLY: the joint system IS identified here ===\n")
m_in <- lme(fml_in, random = ~ 0 + dv | pid,
            correlation = corCompSymm(form = ~ 1 | pid/occ),
            data = st, method = "ML",
            control = lmeControl(opt = "optim", msMaxIter = 1000, niterEM = 50))
print(round(summary(m_in)$tTable[grep("x_in|xb_in",
      rownames(summary(m_in)$tTable)), c("Value","Std.Error","p-value")], 4))
cat(sprintf("person-level cross-equation r = %+.3f | residual cross-equation r = %+.3f\n",
            as.numeric(VarCorr(m_in)[2, 3]),
            as.numeric(coef(m_in$modelStruct$corStruct, unconstrained = FALSE))[1]))
b <- fixef(m_in); V <- vcov(m_in)
for (p in c("x_in", "xb_in")) {
  k <- rep(0, length(b))
  k[match(paste0("dvA:", p), names(b))] <-  1
  k[match(paste0("dvB:", p), names(b))] <- -1
  e <- sum(k * b); se <- sqrt(as.numeric(t(k) %*% V %*% k))
  cat(sprintf("directional asymmetry %-5s: diff = %+.4f (SE %.4f), p = %.3f\n",
              p, e, se, 2 * pnorm(-abs(e / se))))
}

cat("\nDone.\n")


if (!is.data.frame(person_means)) {
  person_means <- .person_means_section1
  cat("\nRestored the Section 1 person_means data frame, which Section 12 masked.\n")
}


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 13 - constraint ladder, condition, invariance, decomposition, specificity\n")
cat("## main-text Table 1; supplement S6, S11, S12, S13, S14, S15, S16\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## FIVE ADDED ANALYSES
## ----------------------------------------------------------------------------
## One block, five parts. Each part answers a question that an earlier version either asserted
## without testing or did not address at all.
##
##   PART 1  RI-CLPM temporal equality constraints as a transparent nested
##           sequence. Supplement Tables S13 and S14, and the constraint
##           sentences in the Data Analytic Approach and the H2 Results.
##
##   PART 2  Condition decomposed. The omnibus condition x time test in the H1
##           trajectory model is separated into the term that would threaten a
##           reported claim and the terms that would not, and a direct
##           moderation test is fitted for every model family. Supplement S6.
##
##   PART 3  Pre- and post-speech measurement invariance. The interval model
##           compares pre with post means, so it needs invariance across the
##           eight assessments, not only across the four pre-speech occasions.
##           Results (first paragraph of Trajectories of PCQ Change Across
##           Treatment), and supplement S13 with
##           Table S15. (An earlier table was cut in an earlier version; see the fix in PART 3.)
##
##   PART 4  Hybrid within and between decomposition of the Table 1 predictors
##           (Curran & Bauer, 2011), with the lagged outcome retained as an
##           undecomposed control. Supplement S14 with Table S16, and main-text
##           Table 1.
##
##   PART 5  Specificity of the Aim 3 probability effects against a
##           within-treatment state anxiety competitor, plus the retention table and
##           the attrition comparison on the appraisal predictors themselves.
##           Tables S17 to S19.
##
## RUN ORDER. Expects Section 1 (the Aim 1 and Aim 3 objects) and Section 5
## (the saved primary panel fit, sem_h2_primary_v43.rds) to have run.
## ============================================================================

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(purrr); library(tibble)
  library(lme4); library(lmerTest); library(broom.mixed); library(emmeans)
  library(lavaan); library(car)
})
options(width = 130)
emm_options(lmerTest.limit = 60000, pbkrtest.limit = 60000)
ctl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
if (!dir.exists("csv")) dir.create("csv")

.need <- c("raw", "pcq_long", "person_means", "clinical", "build_outcome_long")
.miss <- .need[!vapply(.need, exists, logical(1), envir = .GlobalEnv)]
if (length(.miss))
  stop("Section 1 must run first. Missing objects: ",
       paste(.miss, collapse = ", "))

CONDS <- c("Imagined Supportive Other", "Self-Talk", "Exposure Only")
cond_lookup <- raw |>
  select(participant_id, final_condition) |>
  mutate(final_condition = factor(final_condition, levels = CONDS))
PRED4 <- c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean")
H3SET <- list(bfoes = c("t1", "t4", "t5", "t6", "t7"),
              psas  = c("t1", "t4", "t5", "t6", "t7"),
              lsas  = c("t1", "t4", "t5", "t7"),
              oasis = c("t1", "t4", "t5", "t7"))

hdr <- function(txt) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(txt, "\n"); cat(strrep("=", 78), "\n", sep = "")
}

## ###########################################################################
## PART 1. RI-CLPM TEMPORAL EQUALITY CONSTRAINTS
## ###########################################################################
hdr("PART 1  RI-CLPM temporal equality constraints, nested sequence")

## An earlier text reported the freed model and its fully constrained counterpart
## and noted that the two do not differ in fit. What it never showed is the
## sequence that licenses the constrained model, or the fact that the fully
## free model cannot be the starting point because it is inadmissible.

P <- readRDS("sem_h2_primary_v43.rds")
dpar <- P$data
V  <- c("B", "L", "C")
NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")

## The syntax generator from Section 5, with the label scheme exposed
## so that the constraint pattern can be varied.
build_syn <- function(lab_of, res_equal = FALSE) {
  s <- c()
  for (v in V) {
    for (t in 1:4)
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    s <- c(s, paste0("RI", v, " =~ ",
                     paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
  }
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ RI%s", q[1], q[2]))
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b))
  for (t in 2:4) {
    for (y in V) {
      tm <- vapply(V, function(x)
        sprintf("k%s_%s%s*w%s%d", lab_of(y, x, t - 1), y, x, x, t - 1), character(1))
      s <- c(s, paste0("w", y, t, " ~ ", paste(tm, collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, if (res_equal)
                  sprintf("w%s%d ~~ rc%s%s*w%s%d", q[1], t, q[1], q[2], q[2], t)
                else sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  }
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

LABS <- list(
  `M1 all lagged paths free` =
    function(y, x, t) paste0("T", t),
  `M2 t1 to t2 autoregressions tied` =
    function(y, x, t) if (y == x && t %in% c(1, 2)) "AR12" else paste0("T", t),
  `M3 autoregressions time invariant` =
    function(y, x, t) if (y == x) "ARALL" else paste0("T", t),
  `M4 cross lags also time invariant` =
    function(y, x, t) if (y == x) "ARALL" else "CLALL",
  `M5 within wave covariances also invariant` =
    function(y, x, t) if (y == x) "ARALL" else "CLALL")

## A model is admissible only if the latent covariance matrix is positive
## definite, no latent variance is negative, and no standardized lagged
## estimate exceeds one. Fit indices are not evidence when a solution is
## improper, which is why this is checked before anything is compared.
admiss <- function(f) {
  if (!lavInspect(f, "converged"))
    return(list(ok = FALSE, why = "did not converge", ev = NA, mx = NA))
  S <- lavInspect(f, "cov.lv"); S <- (S + t(S)) / 2
  ev <- min(Re(eigen(S, only.values = TRUE)$values))
  th <- lavInspect(f, "est")$psi
  ss <- standardizedSolution(f)
  mx <- max(abs(ss$est.std[ss$op == "~"]), na.rm = TRUE)
  why <- c(if (ev < -1e-6) "latent covariance matrix not positive definite",
           if (any(diag(th) < -1e-8)) "negative latent variance",
           if (mx > 1) sprintf("standardized lagged estimate %.3f exceeds one", mx))
  list(ok = length(why) == 0,
       why = if (length(why)) paste(why, collapse = ", ") else "admissible",
       ev = ev, mx = mx)
}

fit_sequence <- function(est) {
  out <- list()
  for (nm in names(LABS)) {
    syn <- build_syn(LABS[[nm]], res_equal = grepl("^M5", nm))
    f <- try(sem(syn, data = dpar, missing = "fiml", estimator = est), silent = TRUE)
    out[[nm]] <- if (inherits(f, "try-error")) NULL else f
  }
  out
}
cat("\nFitting the sequence under ML\n");  FIT_ML  <- fit_sequence("ML")
cat("Fitting the sequence under MLR\n");   FIT_MLR <- fit_sequence("MLR")

sum_row <- function(f, nm, est) {
  if (is.null(f)) return(tibble(model = nm, estimator = est))
  if (!lavInspect(f, "converged"))
    return(tibble(model = nm, estimator = est, admissible = FALSE,
                  admissibility = "did not converge"))
  a <- admiss(f)
  m <- fitMeasures(f, c("npar", "chisq", "df", "cfi", "tli", "rmsea", "srmr",
                        "aic", "bic"))
  tibble(model = nm, estimator = est, npar = m[["npar"]], chisq = m[["chisq"]],
         df = m[["df"]], cfi = m[["cfi"]], tli = m[["tli"]], rmsea = m[["rmsea"]],
         srmr = m[["srmr"]], aic = m[["aic"]], bic = m[["bic"]],
         admissible = a$ok, admissibility = a$why)
}
riclpm_models <- bind_rows(
  map_dfr(names(FIT_ML),  ~ sum_row(FIT_ML[[.x]],  .x, "ML")),
  map_dfr(names(FIT_MLR), ~ sum_row(FIT_MLR[[.x]], .x, "MLR")))

cat("\n--- Absolute fit and admissibility of every specification, ML ---\n")
print(as.data.frame(riclpm_models |> filter(estimator == "ML") |>
  select(model, npar, chisq, df, cfi, tli, rmsea, srmr, aic, bic,
         admissible, admissibility) |>
  mutate(across(where(is.numeric), ~ round(., 3)))), row.names = FALSE)

## Each constrained model is compared with the last model whose constraints
## were retained, never with the model just rejected.
ladder <- function(FIT, est) {
  rows <- list(); accepted <- NULL; acc_nm <- NA_character_
  for (nm in names(FIT)) {
    f <- FIT[[nm]]; if (is.null(f)) next
    a <- admiss(f)
    if (is.null(accepted)) {
      if (a$ok) { accepted <- f; acc_nm <- nm }
      rows[[length(rows) + 1]] <- tibble(
        model = nm, compared_with = NA_character_, d_chisq = NA_real_,
        d_df = NA_real_, p = NA_real_, d_cfi = NA_real_,
        verdict = if (a$ok) "baseline, accepted" else paste("not admissible,", a$why))
      next
    }
    z <- try(if (est == "MLR")
               lavTestLRT(accepted, f, method = "satorra.bentler.2001")
             else lavTestLRT(accepted, f), silent = TRUE)
    if (inherits(z, "try-error")) next
    dcfi <- as.numeric(fitMeasures(accepted, "cfi") - fitMeasures(f, "cfi"))
    pv <- z$`Pr(>Chisq)`[2]
    keep <- a$ok && pv >= .05 && abs(dcfi) <= .010
    rows[[length(rows) + 1]] <- tibble(
      model = nm, compared_with = acc_nm, d_chisq = abs(z$`Chisq diff`[2]),
      d_df = abs(z$`Df diff`[2]), p = pv, d_cfi = dcfi,
      verdict = if (!a$ok) paste("not admissible,", a$why)
                else if (keep) "retained" else "rejected, revert")
    if (keep) { accepted <- f; acc_nm <- nm }
  }
  list(tab = bind_rows(rows), final = acc_nm, fit = accepted)
}
LAD_ML  <- ladder(FIT_ML,  "ML")
LAD_MLR <- ladder(FIT_MLR, "MLR")

cat("\n--- Nested sequence under ML, each against the last accepted model ---\n")
print(as.data.frame(LAD_ML$tab |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)
cat(sprintf("\nSelected under ML  %s\n", LAD_ML$final))
cat("\n--- Nested sequence under MLR, Satorra-Bentler scaled difference ---\n")
print(as.data.frame(LAD_MLR$tab |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)
cat(sprintf("\nSelected under MLR %s\n", LAD_MLR$final))

## Parameter estimates from the richest admissible model and from the fully
## time invariant model, which is the pair the supplement reports.
grab_paths <- function(f, tag) {
  ss <- standardizedSolution(f)
  a <- ss[grepl("^k", ss$label) & ss$op == "~", ]
  a <- a[!duplicated(paste(a$label, a$lhs)), ]
  tibble(spec = tag, outcome = NM[substr(a$lhs, 2, 2)],
         transition = paste0("t", as.integer(substr(a$lhs, 3, 3)) - 1,
                             " to t", substr(a$lhs, 3, 3)),
         predictor = NM[substr(a$rhs, 2, 2)],
         type = ifelse(substr(a$lhs, 2, 2) == substr(a$rhs, 2, 2),
                       "autoregression", "cross lag"),
         beta = a$est.std, se = a$se, p = a$pvalue)
}
riclpm_params <- bind_rows(
  grab_paths(FIT_ML[["M2 t1 to t2 autoregressions tied"]], "richest admissible"),
  grab_paths(FIT_ML[["M4 cross lags also time invariant"]], "fully time invariant"))

## Do the substantive conclusions depend on which admissible model is chosen?
riclpm_sens <- map_dfr(names(FIT_ML), function(nm) {
  f <- FIT_ML[[nm]]; if (is.null(f) || !admiss(f)$ok) return(NULL)
  ss <- standardizedSolution(f); a <- ss[grepl("^k", ss$label) & ss$op == "~", ]
  bl <- a[substr(a$lhs, 2, 2) == "B" & substr(a$rhs, 2, 2) == "L", ]
  bc <- a[substr(a$lhs, 2, 2) == "B" & substr(a$rhs, 2, 2) == "C", ]
  tibble(model = nm,
         lik_sig = sum(bl$pvalue < .05), lik_n = nrow(bl),
         lik_range = sprintf("%.3f to %.3f", min(bl$est.std), max(bl$est.std)),
         cost_sig = sum(bc$pvalue < .05), cost_n = nrow(bc),
         cost_range = sprintf("%.3f to %.3f", min(bc$est.std), max(bc$est.std)))
})
cat("\n--- Substantive conclusions under each admissible specification ---\n")
print(as.data.frame(riclpm_sens), row.names = FALSE)

write.csv(riclpm_models, "csv/v43_riclpm_model_table.csv", row.names = FALSE)
write.csv(LAD_ML$tab,  "csv/v43_riclpm_ladder_ML.csv",  row.names = FALSE)
write.csv(LAD_MLR$tab, "csv/v43_riclpm_ladder_MLR.csv", row.names = FALSE)
write.csv(riclpm_params, "csv/v43_riclpm_parameters.csv", row.names = FALSE)
write.csv(riclpm_sens, "csv/v43_riclpm_sensitivity.csv", row.names = FALSE)

## ###########################################################################
## PART 2. CONDITION, DECOMPOSED
## ###########################################################################
hdr("PART 2  Condition and condition x time, decomposed")

## Condition was randomized, so the question is not confounding. It is effect
## modification. Each omnibus test is therefore separated into the term that
## would threaten a reported claim and the terms that would not.

pl <- pcq_long |> left_join(cond_lookup, by = "participant_id") |>
  filter(!is.na(final_condition))
A_base <- lmer(score ~ time_c * dimension +
                 (time_c | participant_id), pl, REML = FALSE, control = ctl)
A_c    <- lmer(score ~ time_c * dimension + final_condition +
                 (time_c | participant_id), pl, REML = FALSE, control = ctl)
A_ct   <- lmer(score ~ time_c * dimension + final_condition +
                 time_c:final_condition + (time_c | participant_id),
               pl, REML = FALSE, control = ctl)
A_cd   <- lmer(score ~ time_c * dimension + final_condition +
                 time_c:final_condition + dimension:final_condition +
                 (time_c | participant_id), pl, REML = FALSE, control = ctl)
A_full <- lmer(score ~ time_c * dimension * final_condition +
                 (time_c | participant_id), pl, REML = FALSE, control = ctl)

step_lrt <- function(ms) {
  nm <- names(ms)
  map_dfr(2:length(ms), function(i) {
    z <- anova(ms[[i - 1]], ms[[i]])
    tibble(step = nm[i], chisq = z$Chisq[2], df = z$Df[2], p = z$`Pr(>Chisq)`[2])
  })
}
h1_cond_steps <- step_lrt(list(base = A_base,
                               `plus condition` = A_c,
                               `plus condition x time` = A_ct,
                               `plus condition x subscale` = A_cd,
                               `plus condition x time x subscale` = A_full))
cat("\n--- H1 trajectory model, sequential decomposition of the omnibus ---\n")
print(as.data.frame(h1_cond_steps |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)

cat("\n--- The preregistered rate comparison under each specification ---\n")
for (nm in c("A_base", "A_ct", "A_full")) {
  dd <- as.data.frame(summary(pairs(emtrends(get(nm), ~ dimension, var = "time_c")),
                              infer = TRUE))
  cat(sprintf("  %-7s probability minus cost = %6.3f, SE %.3f, p = %.3f\n",
              sub("A_", "", nm), dd$estimate, dd$SE, dd$p.value))
}

## Does condition moderate the appraisal to outcome association anywhere?
base_rhs <- paste0("y ~ time_f * (", paste(PRED4, collapse = " + "), ")")
h3_dat <- function(o, tp) {
  d <- build_outcome_long(o, tp) |> drop_na(y, all_of(PRED4), final_condition)
  d$time_f <- relevel(factor(d$time_f, levels = tp), ref = "t1")
  d$final_condition <- factor(d$final_condition, levels = CONDS)
  d
}
cond_moderation <- map_dfr(names(H3SET), function(o) {
  d <- h3_dat(o, H3SET[[o]])
  m0 <- lmer(as.formula(paste(base_rhs,
        "+ time_f * final_condition + (1 | participant_id)")), d,
        REML = FALSE, control = ctl)
  m1 <- lmer(as.formula(paste(base_rhs, "+ time_f * final_condition +",
        paste(sprintf("final_condition:%s", PRED4), collapse = " + "),
        "+ (1 | participant_id)")), d, REML = FALSE, control = ctl)
  z <- anova(m0, m1)
  tibble(outcome = toupper(o), chisq = z$Chisq[2], df = z$Df[2],
         p = z$`Pr(>Chisq)`[2])
})
cond_moderation$p_BH <- p.adjust(cond_moderation$p, "BH")
cat("\n--- Does condition moderate the appraisal to outcome association? ---\n")
print(as.data.frame(cond_moderation |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)

write.csv(h1_cond_steps,   "csv/v43_condition_h1_decomposition.csv", row.names = FALSE)
write.csv(cond_moderation, "csv/v43_condition_moderation.csv", row.names = FALSE)

## ###########################################################################
## PART 3. PRE AND POST SPEECH MEASUREMENT INVARIANCE
## ###########################################################################
hdr("PART 3  Measurement invariance across the eight pre and post assessments")

## The interval model compares a pre speech mean with a post speech mean, so the
## interpretable comparison needs intercept invariance across pre and post, not
## only across the four pre speech occasions that an earlier version tested.

N_ITEMS <- c(L = 7, C = 7)
STEM <- list(L = c(pre  = "pcq_pre_likelihood_%d_p%d",
                   post = "pcq_post_likelihood_%d_p%d"),
             C = c(pre  = "pcq_pre_consequences_%d_p%d",
                   post = "pcq_post_consequences_%d_p%d"))
pmap <- lapply(names(N_ITEMS), function(v) {
  cols <- sprintf(STEM[[v]][["pre"]], seq_len(N_ITEMS[v]), 1)
  f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = raw,
           missing = "fiml", std.lv = TRUE)
  ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
  split(seq_len(N_ITEMS[v])[order(ld$est.std, decreasing = TRUE)],
        rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS[v]))
}); names(pmap) <- names(N_ITEMS)

OCC <- do.call(rbind, lapply(1:4, function(s)
  data.frame(sess = s, half = c("pre", "post"), stringsAsFactors = FALSE)))
OCC$tag <- paste0(OCC$half, OCC$sess)

mk_parcels <- function(v) {
  d <- tibble(pid = raw$participant_id)
  for (i in seq_len(nrow(OCC))) for (p in 1:3)
    d[[sprintf("%s_%s_%d", v, OCC$tag[i], p)]] <-
      rowMeans(raw[, sprintf(STEM[[v]][[OCC$half[i]]],
                             pmap[[v]][[as.character(p)]], OCC$sess[i])], na.rm = FALSE)
  d
}
inv_syn <- function(v, level, free_int = character(0)) {
  s <- c()
  for (i in seq_len(nrow(OCC))) {
    tg <- OCC$tag[i]
    s <- c(s, if (level == "configural")
                sprintf("F%s =~ 1*%s_%s_1 + %s_%s_2 + %s_%s_3", tg, v, tg, v, tg, v, tg)
              else
                sprintf("F%s =~ 1*%s_%s_1 + l2*%s_%s_2 + l3*%s_%s_3", tg, v, tg, v, tg, v, tg))
    for (p in 1:3) {
      key <- sprintf("%s_%d", tg, p)
      lab <- if (level != "strong" || key %in% free_int) "1" else sprintf("i%d*1", p)
      s <- c(s, sprintf("%s_%s_%d ~ %s", v, tg, p, lab))
    }
    s <- c(s, if (level == "strong" && i > 1) sprintf("F%s ~ 1", tg)
              else sprintf("F%s ~ 0*1", tg))
  }
  for (p in 1:3) for (q in combn(seq_len(nrow(OCC)), 2, simplify = FALSE))
    s <- c(s, sprintf("%s_%s_%d ~~ %s_%s_%d", v, OCC$tag[q[1]], p, v, OCC$tag[q[2]], p))
  paste(s, collapse = "\n")
}

prepost_invariance <- list(); prepost_means <- list()
for (v in c("L", "C")) {
  lab <- c(L = "PCQ-Probability", C = "PCQ-Cost")[v]
  dv <- mk_parcels(v); fits <- list()
  for (lev in c("configural", "weak", "strong"))
    fits[[lev]] <- sem(inv_syn(v, lev), data = dv, missing = "fiml", estimator = "ML")
  for (lev in names(fits)) {
    f <- fits[[lev]]
    m <- fitMeasures(f, c("chisq", "df", "cfi", "rmsea", "srmr"))
    prev <- if (lev == "weak") fits$configural else if (lev == "strong") fits$weak
    z <- if (!is.null(prev)) lavTestLRT(prev, f) else NULL
    prepost_invariance[[length(prepost_invariance) + 1]] <- tibble(
      subscale = lab, level = lev, chisq = m[["chisq"]], df = m[["df"]],
      cfi = m[["cfi"]], rmsea = m[["rmsea"]], srmr = m[["srmr"]],
      d_chisq = if (is.null(z)) NA else abs(z$`Chisq diff`[2]),
      d_df    = if (is.null(z)) NA else abs(z$`Df diff`[2]),
      p       = if (is.null(z)) NA else z$`Pr(>Chisq)`[2],
      d_cfi   = if (is.null(prev)) NA
                else as.numeric(fitMeasures(prev, "cfi") - m[["cfi"]]))
  }
  ## locate the worst violation and refit freeing it
  pt <- parameterTable(fits$strong); sc <- lavTestScore(fits$strong)$uni
  nm_of <- function(pp) pt$lhs[as.integer(gsub("[^0-9]", "", pp))]
  sc$par1 <- vapply(sc$lhs, nm_of, character(1))
  sc$par2 <- vapply(sc$rhs, nm_of, character(1))
  sc <- sc[order(-sc$X2), ]
  worst <- sub(sprintf("^%s_", v), "", unique(c(sc$par1[1], sc$par2[1])))
  worst <- worst[grepl("^(pre|post)[1-4]_[1-3]$", worst)]
  cat(sprintf("\n  %s largest score test against strong invariance  %s vs %s, X2 = %.2f, p = %.4f\n",
              lab, sc$par1[1], sc$par2[1], sc$X2[1], sc$p.value[1]))
  fpart <- if (length(worst))
    sem(inv_syn(v, "strong", free_int = worst), data = dv,
        missing = "fiml", estimator = "ML") else fits$strong
  lat_mean <- function(f, tag) {
    pe <- parameterEstimates(f)
    m <- pe[pe$op == "~1" & grepl("^F", pe$lhs), c("lhs", "est")]
    m$occ <- sub("^F", "", m$lhs)
    mu <- setNames(c(0, m$est[match(OCC$tag[-1], m$occ)]), OCC$tag)
    tibble(subscale = lab, spec = tag, session = 1:4,
           in_session_change = as.numeric(sapply(1:4, function(s)
             mu[paste0("post", s)] - mu[paste0("pre", s)])))
  }
  ## BUG FIX. `worst` is filtered to indicator-intercept names, and for PCQ-Cost
  ## that filter returns empty: its largest score-test departure is not an intercept,
  ## so no partial strong model is needed. The old code still called lat_mean() a
  ## second time on fits$strong and labeled it "strong", emitting the strong block
  ## twice. A supplement table since cut (then numbered S16) reproduced those duplicate rows verbatim. Only append
  ## the second specification when one was actually fitted.
  rows <- list(lat_mean(fits$strong, "strong"))
  if (length(worst))
    rows[[2]] <- lat_mean(fpart, paste("partial strong, freeing",
                                       paste(worst, collapse = " and ")))
  else
    cat(sprintf("  %s: no indicator-intercept violation, so no partial strong refit\n",
                lab))
  prepost_means[[length(prepost_means) + 1]] <- bind_rows(rows)
}
prepost_invariance <- bind_rows(prepost_invariance)
prepost_means <- bind_rows(prepost_means)
cat("\n--- Invariance across the eight pre and post speech assessments ---\n")
print(as.data.frame(prepost_invariance |>
        mutate(across(where(is.numeric), ~ round(., 4)))), row.names = FALSE)
cat("\n--- Latent in session mean change under strong and partial strong invariance ---\n")
print(as.data.frame(prepost_means |>
        mutate(across(where(is.numeric), ~ round(., 3)))), row.names = FALSE)
write.csv(prepost_invariance, "csv/v43_prepost_invariance.csv", row.names = FALSE)
write.csv(prepost_means, "csv/v43_prepost_latent_means.csv", row.names = FALSE)

## ###########################################################################
## PART 4. WITHIN AND BETWEEN DECOMPOSITION OF THE TABLE 2 PREDICTORS
## ###########################################################################
hdr("PART 4  Table 1 predictors, hybrid within and between decomposition")

gcol <- function(stem, s) raw[[sprintf(stem, s)]]
trans <- bind_rows(lapply(1:3, function(s) tibble(
  pid = raw$participant_id,
  entry_L = gcol("pcq_pre_likelihood_p%d_total", s),
  entry_C = gcol("pcq_pre_consequences_p%d_total", s),
  entry_B = gcol("bsam_pre_speech_total_p%d", s) * 6,
  post_L  = gcol("pcq_post_likelihood_p%d_total", s),
  post_C  = gcol("pcq_post_consequences_p%d_total", s),
  next_L  = gcol("pcq_pre_likelihood_p%d_total", s + 1),
  next_C  = gcol("pcq_pre_consequences_p%d_total", s + 1),
  y       = gcol("bsam_pre_speech_total_p%d", s + 1) * 6))) |>
  mutate(in_L = post_L - entry_L, in_C = post_C - entry_C,
         ax_L = next_L - post_L, ax_C = next_C - post_C)
ZC <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
dn <- trans |> mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(ZC))

M_rep <- lmer(as.formula(paste("y ~", paste(ZC, collapse = " + "), "+ (1 | pid)")),
              dn, REML = FALSE, control = ctl)

## The reported hybrid (Curran & Bauer, 2011). Each APPRAISAL predictor is split
## into a participant mean and a participant-mean-centered deviation. The lagged
## outcome is deliberately left undecomposed: within-transforming a lagged
## dependent variable over at most three transitions produces Nickell bias, and
## the demonstration of that is kept below as a diagnostic rather than reported.
FOCAL <- c("in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
dh <- dn |> group_by(pid) |>
  mutate(across(all_of(FOCAL), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                .names = "{.col}_{.fn}")) |> ungroup()
RHS_h <- paste(c("entry_B", paste0(FOCAL, "_btw"), paste0(FOCAL, "_wth")),
               collapse = " + ")
M_hyb <- lmer(as.formula(paste("y ~", RHS_h, "+ (1 | pid)")), dh,
              REML = FALSE, control = ctl)
M_wth <- lmer(as.formula(paste("y ~ entry_B +",
  paste(paste0(FOCAL, "_wth"), collapse = " + "), "+ (1 | pid)")), dh,
  REML = FALSE, control = ctl)

ysd <- sd(dn$y, na.rm = TRUE)
LAB <- c(in_L = "PCQ-Probability, in-session change",
         in_C = "PCQ-Cost, in-session change",
         ax_L = "PCQ-Probability, across-session change",
         ax_C = "PCQ-Cost, across-session change",
         entry_L = "PCQ-Probability, pre-speech level",
         entry_C = "PCQ-Cost, pre-speech level")
td <- broom.mixed::tidy(M_hyb, effects = "fixed", conf.int = TRUE)
foc <- td[grepl("_(btw|wth)$", td$term), ]
foc$p_BH <- p.adjust(foc$p.value, "BH")
nested_decomposition <- foc |>
  transmute(predictor = LAB[sub("_(btw|wth)$", "", term)],
            component = ifelse(grepl("_btw$", term), "between", "within"),
            b = estimate, se = std.error, ci_low = conf.low, ci_high = conf.high,
            beta = estimate / ysd, p = p.value, p_BH = p_BH) |>
  arrange(match(predictor, LAB), component)

cat("\n--- Hybrid decomposition of the Table 1 predictors ---\n")
print(as.data.frame(nested_decomposition |>
        mutate(across(where(is.numeric), ~ round(., 3)))), row.names = FALSE)
ar <- td[td$term == "entry_B", ]
cat(sprintf("\nAutoregressive control, left undecomposed: b = %.3f, beta = %.3f, p < .001\n",
            ar$estimate, ar$estimate / ysd))

## ---------------------------------------------------------------------------
## PROBABILITY VERSUS COST, TESTED SEPARATELY WITHIN EACH COMPONENT
## ---------------------------------------------------------------------------
## Section 11 tests b(probability) - b(cost) on the POOLED model, which confounds
## within- and between-person variance. The Discussion claims specifically that
## probability shows the larger PERSON-LEVEL association, so the contrast that
## matches that claim has to be run on the between-person terms of this hybrid.
## Both components are tested here on the same fitted model (M_hyb), each as a
## Wald test on a linear contrast of the fixed effects.
##
## Sign convention: in_L = post minus pre, so a reduction is negative and a
## POSITIVE coefficient means greater reduction predicts LOWER next-session
## anxiety. A positive difference therefore means probability is the stronger
## predictor. This is predictive strength, not rate of change.
Vh <- as.matrix(vcov(M_hyb)); ch <- summary(M_hyb)$coefficients
lvc_one <- function(a, b, comp, label) {
  L <- rep(0, nrow(ch)); names(L) <- rownames(ch)
  L[a] <- 1; L[b] <- -1
  est <- sum(L * ch[, "Estimate"])
  se <- sqrt(as.numeric(t(L) %*% Vh %*% L))
  z <- est / se
  data.frame(component = comp, predictor = label, difference = est,
             difference_std = est / ysd, se = se, z = z,
             p = 2 * pnorm(-abs(z)))
}
lvc <- do.call(rbind, c(
  lapply(list(c("in_L", "in_C", "in-session change"),
              c("ax_L", "ax_C", "across-session change"),
              c("entry_L", "entry_C", "pre-speech level")),
         function(pr) lvc_one(paste0(pr[1], "_btw"), paste0(pr[2], "_btw"),
                              "between", pr[3])),
  lapply(list(c("in_L", "in_C", "in-session change"),
              c("ax_L", "ax_C", "across-session change"),
              c("entry_L", "entry_C", "pre-speech level")),
         function(pr) lvc_one(paste0(pr[1], "_wth"), paste0(pr[2], "_wth"),
                              "within", pr[3]))))
lvc$p_BH <- p.adjust(lvc$p, "BH")
likelihood_vs_cost_components <- lvc
cat("\n--- Probability minus cost, tested within each component (Wald) ---\n")
cat("    positive = probability is the stronger predictor of next-session anxiety\n")
print(as.data.frame(lvc |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)
write.csv(lvc, "csv/v43_likelihood_vs_cost_components.csv", row.names = FALSE)
cat("Wrote csv/v43_likelihood_vs_cost_components.csv\n")
zM <- anova(M_wth, M_hyb)
cat(sprintf("Mundlak test, all between-person terms zero: chi2(%d) = %.2f, p = %.3g\n",
            zM$Df[2], zM$Chisq[2], zM$`Pr(>Chisq)`[2]))
cat(sprintf("Largest variance inflation factor among the focal terms: %.2f\n",
            max(car::vif(M_hyb))))

## Diagnostic only, never reported as an estimate. Decomposing the lagged
## outcome as well drives its coefficient negative, which is the Nickell bias
## signature and the reason the reported hybrid leaves it undecomposed.
dh2 <- dn |> group_by(pid) |>
  mutate(across(all_of(ZC), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                .names = "{.col}_{.fn}")) |> ungroup()
M_all <- lmer(as.formula(paste("y ~",
  paste(c(paste0(ZC, "_btw"), paste0(ZC, "_wth")), collapse = " + "),
  "+ (1 | pid)")), dh2, REML = FALSE, control = ctl)
ar2 <- broom.mixed::tidy(M_all, effects = "fixed")
cat(sprintf("\nDiagnostic. Decomposing the autoregression as well moves it from %.3f to %.3f.\n",
            ar$estimate / ysd,
            ar2$estimate[ar2$term == "entry_B_wth"] / ysd))
cat("A negative within-person autoregression for state anxiety is not credible.\n")
cat("It is the within-transformation bias, which is why the reported hybrid\n")
cat("retains the lagged outcome as a single undecomposed control.\n")

write.csv(nested_decomposition, "csv/v43_table1c_decomposition.csv", row.names = FALSE)

## ###########################################################################
## PART 5. H3 SPECIFICITY, RETENTION, AND ATTRITION ON THE PREDICTORS
## ###########################################################################
hdr("PART 5  H3 specificity, retention, and attrition on the appraisal predictors")

bs <- tibble(participant_id = raw$participant_id)
for (s in 1:4) {
  bs[[paste0("pre", s)]]  <- raw[[sprintf("bsam_pre_speech_total_p%d", s)]] * 6
  bs[[paste0("post", s)]] <- raw[[sprintf("bsam_post_speech_total_p%d", s)]] * 6
}
bsam_means <- tibble(
  participant_id = raw$participant_id,
  B_in_mean = as.numeric(rowMeans(sapply(1:4, function(s)
    bs[[paste0("post", s)]] - bs[[paste0("pre", s)]]), na.rm = TRUE)),
  B_ax_mean = as.numeric(rowMeans(sapply(1:3, function(s)
    bs[[paste0("pre", s + 1)]] - bs[[paste0("post", s)]]), na.rm = TRUE)))

## Same standardization as main-text Table 2: the predictor SD is taken over
## participants across the full sample (pred_sd_person, defined in Section 1),
## not over the rows of the long analysis frame. The state anxiety competitor
## is scaled the same way, from its own person-level table.
sd_person_spec <- c(pred_sd_person[c("L_in_mean", "C_in_mean",
                                     "L_ax_mean", "C_ax_mean")],
                    B_in_mean = sd(bsam_means$B_in_mean, na.rm = TRUE),
                    B_ax_mean = sd(bsam_means$B_ax_mean, na.rm = TRUE))

h3_specificity <- map_dfr(names(H3SET), function(o) {
  tp <- H3SET[[o]]
  d <- build_outcome_long(o, tp) |>
    left_join(bsam_means, by = "participant_id") |>
    drop_na(y, all_of(PRED4), B_in_mean, B_ax_mean)
  d$time_f <- relevel(factor(d$time_f, levels = tp), ref = "t1")
  ysd <- sd(d$y, na.rm = TRUE)
  fit_of <- function(preds) lmer(as.formula(paste0(
    "y ~ time_f * (", paste(preds, collapse = " + "),
    ") + (1 | participant_id)")), d, REML = FALSE, control = ctl)
  grab <- function(f, tag) broom.mixed::tidy(f, effects = "fixed") |>
    filter(grepl("^time_ft.*:(L_|C_|B_)", term)) |>
    transmute(outcome = toupper(o), spec = tag,
              time = sub(":.*", "", sub("^time_f", "", term)),
              mech = sub("^time_ft[0-9]+:", "", term),
              beta = estimate * sd_person_spec[sub("^time_ft[0-9]+:", "", term)] / ysd,
              p = p.value)
  bind_rows(grab(fit_of(PRED4), "reported"),
            grab(fit_of(c(PRED4, "B_in_mean", "B_ax_mean")),
                 "plus state anxiety change"))
})
## Benjamini-Hochberg is applied within outcome over the original four-predictor
## family in BOTH specifications, so the competitor is treated as a covariate and
## the inferential family does not change size between the two models.
h3_specificity <- h3_specificity |>
  group_by(outcome, spec) |>
  mutate(p_BH = ifelse(grepl("^B_", mech), NA_real_,
                       p.adjust(ifelse(grepl("^B_", mech), NA, p), "BH"))) |>
  ungroup()
lik <- h3_specificity |> filter(grepl("^L_", mech)) |>
  select(outcome, time, mech, spec, beta, p, p_BH) |>
  pivot_wider(names_from = spec, values_from = c(beta, p, p_BH))
cat("\n--- Probability interactions before and after the state anxiety competitor ---\n")
print(as.data.frame(lik |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)
cat(sprintf("\nProbability cells, uncorrected  %d of %d reported, %d with the competitor\n",
            sum(lik$p_reported < .05), nrow(lik),
            sum(lik$`p_plus state anxiety change` < .05)))
cat(sprintf("Probability cells, BH within outcome  %d of %d reported, %d with the competitor\n",
            sum(lik$p_BH_reported < .05), nrow(lik),
            sum(lik$`p_BH_plus state anxiety change` < .05)))
cat("\nBy outcome, probability cells surviving BH before and after the competitor:\n")
print(as.data.frame(lik |> group_by(outcome) |>
  summarise(n = n(), reported = sum(p_BH_reported < .05),
            with_competitor = sum(`p_BH_plus state anxiety change` < .05),
            .groups = "drop")), row.names = FALSE)
cat(sprintf("\nMedian absolute change in a probability beta: %.3f\n",
            median(abs(lik$beta_reported - lik$`beta_plus state anxiety change`))))
banx <- h3_specificity |> filter(grepl("^B_", mech))
cat(sprintf("State anxiety change cells significant  %d of %d\n",
            sum(banx$p < .05), nrow(banx)))

retention <- tibble(
  occasion = c(paste0("t", 1:4), "t5, 2 week follow up"),
  n_pre_speech_PCQ = c(vapply(1:4, function(s)
    sum(!is.na(raw[[sprintf("pcq_pre_likelihood_p%d_total", s)]])), integer(1)),
    sum(!is.na(raw$pcq_pre_likelihood_p5_total))))
retention$percent_of_352 <- round(100 * retention$n_pre_speech_PCQ / nrow(raw), 1)
cat("\n--- Retention by occasion ---\n")
print(as.data.frame(retention), row.names = FALSE)

completed_t4 <- !is.na(raw$pcq_pre_likelihood_p4_total)
pm <- person_means |>
  mutate(completer = completed_t4[match(participant_id, raw$participant_id)])
attrition_on_predictors <- map_dfr(PRED4, function(v) {
  x <- pm[[v]][pm$completer]; y <- pm[[v]][!pm$completer]
  nx <- sum(!is.na(x)); ny <- sum(!is.na(y))
  sp <- sqrt(((nx - 1) * var(x, na.rm = TRUE) + (ny - 1) * var(y, na.rm = TRUE)) /
               (nx + ny - 2))
  tt <- tryCatch(t.test(x, y), error = function(e) NULL)
  tibble(predictor = v, n_completer = nx, n_noncompleter = ny,
         m_completer = mean(x, na.rm = TRUE), m_noncompleter = mean(y, na.rm = TRUE),
         d = (mean(x, na.rm = TRUE) - mean(y, na.rm = TRUE)) / sp,
         p = if (is.null(tt)) NA_real_ else tt$p.value)
})
cat("\n--- Completers against noncompleters on the H3 appraisal predictors ---\n")
print(as.data.frame(attrition_on_predictors |>
        mutate(across(where(is.numeric), ~ round(., 3)))), row.names = FALSE)

write.csv(h3_specificity, "csv/v43_h3_specificity.csv", row.names = FALSE)
write.csv(retention, "csv/v43_retention.csv", row.names = FALSE)
write.csv(attrition_on_predictors, "csv/v43_attrition_on_predictors.csv",
          row.names = FALSE)

cat("\n\nPART 1 to PART 5 complete. Fourteen CSVs written to csv/.\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 14 - function of time, LCM-SR family, between-person component\n")
cat("## supplement S4.4 and S4.5\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 — THREE ADDED ANALYSES
## ----------------------------------------------------------------------------
## One block, three parts. Each part answers a question raised by the model
## building standard of Curran, Howard, Bainter, Lane and McGinley (2014) and by
## the treatment of this model family in Bauer and Curran's longitudinal SEM
## course notes (2023, section 6.5), which an earlier version either asserted without testing or
## did not report at all.
##
##   PART 1  THE FUNCTION OF TIME. Curran et al. (2014) establish the optimal
##           function of time within each construct separately before fitting any
##           multivariate model. An earlier version went straight to the panel model. This part
##           runs that step, then shows what the panel model's freely estimated
##           latent occasion means already do with the resulting growth, and
##           tests whether a straight line would do as well.
##           Supplement S4.4.
##
##   PART 2  THE LCM-SR FAMILY AT FOUR OCCASIONS. The course notes state that a
##           random intercept cross lagged panel model assumes no growth process
##           and can be biased where growth exists, with the latent curve model
##           with structured residuals as the alternative that carries growth
##           factors. This part fits that alternative on the same four occasions
##           and the same measurement layer, and reports admissibility.
##           Supplement S4.4.
##
##   PART 3  THE BETWEEN-PERSON COMPONENT. Curran et al. (2014) present the
##           simultaneous estimation of the between-person and the within-person
##           process as the reason to use this family. an earlier version reported only the
##           within-person half. This part reports the random intercept
##           variances and their intercorrelations from the model already fitted
##           for main-text Figure 2.
##           Supplement S4.5. Main-text Figure 2 draws the random intercepts of
##           the same model; the person-level associations the main
##           text interprets come from Table 1, as S4.5 states.
##
## Every model here is fitted to P$data, the parcel set saved by
## Section 5 (sem_h2_primary_v43.rds), so the measurement layer is identical to the
## model behind main-text Figure 2 and the fit statistics are directly
## comparable. Specification A below reproduces the conventional form of that
## model (no initial-condition covariance free) exactly, which is checked at run
## time.
##
## RUN ORDER. Expects Section 5 to have run; it saves sem_h2_primary_v43.rds.
## ============================================================================

suppressPackageStartupMessages({library(lavaan); library(dplyr); library(tibble)})
options(width = 130)
if (!dir.exists("csv")) dir.create("csv")

if (!file.exists("sem_h2_primary_v43.rds"))
  stop("sem_h2_primary_v43.rds not found - run Section 5 first")

P  <- readRDS("sem_h2_primary_v43.rds")
d  <- P$data
V  <- c("L", "C", "B")
NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
CTL <- list(iter.max = 20000, eval.max = 40000)

hdr <- function(txt) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(txt, "\n"); cat(strrep("=", 78), "\n", sep = "")
}

## Admissibility, applied before any fit index is read. A solution is admissible
## only if the latent covariance matrix is positive definite, no latent variance
## is negative, and no standardized estimate exceeds one in absolute value.
diagnose <- function(f) {
  if (!lavInspect(f, "converged")) return(list(ok = FALSE, why = "did not converge"))
  cv   <- lavInspect(f, "cov.lv")
  eig  <- min(eigen(cv, only.values = TRUE)$values)
  vars <- diag(cv)
  ss   <- standardizedSolution(f)
  big  <- ss[ss$op %in% c("~", "~~") & abs(ss$est.std) > 1.001 & ss$lhs != ss$rhs, ]
  why  <- character(0)
  if (eig < -1e-6)       why <- c(why, sprintf("min eigenvalue %.4f", eig))
  if (any(vars < -1e-6)) why <- c(why, sprintf("negative latent variance: %s",
                                    paste(names(vars)[vars < -1e-6], collapse = ", ")))
  if (nrow(big))         why <- c(why, sprintf("standardized estimate above one: %s",
                                    paste(sprintf("%s with %s = %.2f", big$lhs, big$rhs,
                                                  big$est.std), collapse = ", ")))
  r <- residuals(f, type = "cor")$cov; r <- r[lower.tri(r)]
  list(ok = length(why) == 0, why = paste(why, collapse = ", "),
       n_resid = sum(abs(r) > .15), max_resid = max(abs(r)))
}

## ###########################################################################
## PART 1. THE FUNCTION OF TIME
## ###########################################################################
hdr("PART 1  The function of time, one construct at a time, then the panel model")

## ---------------------------------------------------------------------------
## 1a. Curran et al. (2014) step one. A second order latent curve model per
## construct, intercept only against intercept plus linear slope. The occasion
## specific residual is the free residual variance of the occasion factor and is
## allowed to differ over time. No structured residuals at this stage.
## ---------------------------------------------------------------------------
uni_syntax <- function(v, slope) {
  s <- c()
  for (t in 1:4) s <- c(s,
    sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", v, t, v, t, v, v, t, v, v, t),
    sprintf("%s%d_1 ~ i%s1*1", v, t, v),
    sprintf("%s%d_2 ~ i%s2*1", v, t, v),
    sprintf("%s%d_3 ~ i%s3*1", v, t, v),
    sprintf("F%s%d ~ 0*1", v, t),
    sprintf("F%s%d ~~ F%s%d", v, t, v, t))
  for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
    s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
  s <- c(s, paste0("I", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")),
            sprintf("I%s ~ 1", v))
  if (slope) s <- c(s, paste0("S", v, " =~ ",
                      paste(sprintf("%d*F%s%d", 0:3, v, 1:4), collapse = " + ")),
                      sprintf("S%s ~ 1", v))
  paste(s, collapse = "\n")
}

function_of_time <- do.call(rbind, lapply(V, function(v) {
  f0 <- sem(uni_syntax(v, FALSE), data = d, missing = "fiml", estimator = "ML", control = CTL)
  f1 <- sem(uni_syntax(v, TRUE),  data = d, missing = "fiml", estimator = "ML", control = CTL)
  lr <- anova(f0, f1)
  pe <- parameterEstimates(f1)
  sv <- pe[pe$op == "~~" & pe$lhs == paste0("S", v) & pe$rhs == paste0("S", v), ]
  sm <- pe[pe$op == "~1" & pe$lhs == paste0("S", v), ]
  data.frame(construct = NM[v],
             cfi_intercept_only = fitMeasures(f0, "cfi"),
             srmr_intercept_only = fitMeasures(f0, "srmr"),
             cfi_with_slope = fitMeasures(f1, "cfi"),
             srmr_with_slope = fitMeasures(f1, "srmr"),
             lrt_chisq = lr$`Chisq diff`[2], lrt_df = lr$`Df diff`[2],
             lrt_p = lr$`Pr(>Chisq)`[2],
             slope_mean = sm$est, slope_variance = sv$est,
             slope_var_se = sv$se, slope_var_p = sv$pvalue,
             admissible = diagnose(f1)$ok, row.names = NULL)
}))
cat("\n--- Second order latent curve model per construct, four pre speech occasions ---\n")
print(function_of_time |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
cat("\nAll three constructs carry a declining mean and reliable slope variance when\n")
cat("fitted alone, so a growth process is present and the question is whether the\n")
cat("panel model already accommodates it.\n")

## ---------------------------------------------------------------------------
## 1b. What the panel model already does with that growth. The random intercept
## cross lagged panel model estimates a free latent mean at every occasion, so
## the mean trajectory is saturated at the latent level and takes whatever shape
## the data have. The increments below are what a linear slope factor would be
## required to hold equal.
## ---------------------------------------------------------------------------
FP <- P$fit_pooled
wave_means <- local({
  pe <- parameterEstimates(FP)
  m  <- pe[pe$op == "~1" & grepl("^F[LCB][1-4]$", pe$lhs), ]
  do.call(rbind, lapply(V, function(v) {
    s <- m[substr(m$lhs, 2, 2) == v, ]
    s <- s[order(substr(s$lhs, 3, 3)), ]
    data.frame(construct = NM[v], occasion = 1:4, latent_mean = s$est, se = s$se,
               increment = c(NA, diff(s$est)), row.names = NULL)
  }))
})
cat("\n--- Latent occasion means from the model behind main-text Figure 2 ---\n")
cat("    (baseline SD units, Session 1 fixed at zero for identification)\n")
print(wave_means |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)

## ---------------------------------------------------------------------------
## 1c. Would a straight line do as well? The pooled panel model is refitted with
## the three free latent means of each construct constrained to lie on a line
## through the Session 1 origin, which is the mean structure a linear latent
## curve model with structured residuals imposes. Two degrees of freedom per
## construct.
## ---------------------------------------------------------------------------
## The pooled syntax is the freed syntax with every transition specific label
## collapsed, exactly as Section 5 builds it.
syn_pooled <- gsub("k(T[123]|AR12)_", "kALL_", P$syntax)
linear_mean_syntax <- local({
  s <- syn_pooled
  for (v in V) {
    for (t in 2:4)
      s <- sub(sprintf("F%s%d ~ 1(?![0-9*])", v, t),
               sprintf("F%s%d ~ a%s%d*1", v, t, v, t), s, perl = TRUE)
    s <- paste0(s, sprintf("\na%s3 == 2*a%s2\na%s4 == 3*a%s2", v, v, v, v))
  }
  s
})
fit_linear_mean <- sem(linear_mean_syntax, data = d, missing = "fiml",
                       estimator = "ML", control = CTL)
lrt_linear_mean <- anova(FP, fit_linear_mean)
cat("\n--- Are the freely estimated occasion means needed? ---\n")
cat("    Free occasion means (the reported model) against means constrained to a line\n")
print(lrt_linear_mean)
cat(sprintf("\nConstraining the occasion means to a straight line worsens fit,\n"))
cat(sprintf("chi-square(%d) = %.2f, p = %s. The decline decelerates, so the freely\n",
            lrt_linear_mean$`Df diff`[2], lrt_linear_mean$`Chisq diff`[2],
            format.pval(lrt_linear_mean$`Pr(>Chisq)`[2], digits = 3, eps = 1e-4)))
cat("estimated occasion means of the panel model fit the growth that Part 1a found\n")
cat("more closely than a linear slope factor could.\n")

write.csv(function_of_time, "csv/v43_function_of_time.csv", row.names = FALSE)
write.csv(wave_means, "csv/v43_latent_occasion_means.csv", row.names = FALSE)

## ###########################################################################
## PART 2. THE LCM-SR FAMILY AT FOUR OCCASIONS
## ###########################################################################
hdr("PART 2  Latent curve models with structured residuals on the same four occasions")

## Specification A is the pooled panel model in its conventional form (every
## covariance of a growth factor with a Session 1 within-person component fixed
## at zero). The reported model frees the own-construct covariances
## (Section 5); this family is left on the conventional specification, so that
## A to F differ only in their growth structure. B and C carry growth
## factors with the mean structure the growth function implies, which is the
## latent curve model with structured residuals of Curran et al. (2014). D, E and
## F retain the panel model's free occasion means and add slope variance only,
## which isolates individual differences in rate of change from mean level
## change and is the detrending check of Falkenstrom, Solomonov and Rubel (2026).
build_lcmsr <- function(slope = character(0), free_means = TRUE) {
  s <- c()
  for (v in V) {
    for (t in 1:4) s <- c(s,
      sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", v, t, v, t, v, v, t, v, v, t),
      sprintf("%s%d_1 ~ i%s1*1", v, t, v),
      sprintf("%s%d_2 ~ i%s2*1", v, t, v),
      sprintf("%s%d_3 ~ i%s3*1", v, t, v),
      sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    s <- c(s, paste0("I", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    if (v %in% slope)
      s <- c(s, paste0("S", v, " =~ ",
                       paste(sprintf("%d*F%s%d", 0:3, v, 1:4), collapse = " + ")))
    if (free_means) {
      s <- c(s, sprintf("F%s1 ~ 0*1", v))
      for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
      if (v %in% slope) s <- c(s, sprintf("S%s ~ 0*1", v))
    } else {
      for (t in 1:4) s <- c(s, sprintf("F%s%d ~ 0*1", v, t))
      s <- c(s, sprintf("I%s ~ 1", v))
      if (v %in% slope) s <- c(s, sprintf("S%s ~ 1", v))
    }
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t))
  }
  ## paste0("S", character(0)) returns "S", so the empty case is guarded
  sl <- intersect(V, slope)
  gf <- c(paste0("I", V), if (length(sl)) paste0("S", sl) else character(0))
  for (q in combn(gf, 2, simplify = FALSE)) s <- c(s, sprintf("%s ~~ %s", q[1], q[2]))
  for (g in gf) for (b in V) s <- c(s, sprintf("%s ~~ 0*w%s1", g, b))
  for (t in 2:4) {
    for (y in V)
      s <- c(s, paste0("w", y, t, " ~ ",
             paste(sprintf("k_%s%s*w%s%d", y, V, V, t - 1), collapse = " + ")))
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

SPECS <- list(
  A = list(lab = "A  Panel model, random intercepts only (conventional)", slope = character(0), free_means = TRUE),
  B = list(lab = "B  LCM-SR, linear slope on all three",              slope = V,            free_means = FALSE),
  C = list(lab = "C  LCM-SR, linear slope on probability only",        slope = "L",          free_means = FALSE),
  D = list(lab = "D  Panel model plus slope variance, all three",     slope = V,            free_means = TRUE),
  E = list(lab = "E  Panel model plus slope variance, probability",    slope = "L",          free_means = TRUE),
  F = list(lab = "F  Panel model plus slope variance, anxiety",       slope = "B",          free_means = TRUE))

lcmsr_fits <- list(); rows <- list()
for (nm in names(SPECS)) {
  sp <- SPECS[[nm]]
  f  <- try(sem(build_lcmsr(sp$slope, sp$free_means), data = d, missing = "fiml",
                estimator = "ML", control = CTL), silent = TRUE)
  if (inherits(f, "try-error") || !lavInspect(f, "converged")) {
    rows[[nm]] <- data.frame(spec = nm, model = sp$lab, chisq = NA, df = NA, cfi = NA,
                             rmsea = NA, srmr = NA, bic = NA, admissible = "no",
                             note = "did not converge", row.names = NULL)
    next
  }
  lcmsr_fits[[nm]] <- f
  dg <- diagnose(f)
  fm <- fitMeasures(f, c("chisq", "df", "cfi", "rmsea", "srmr", "bic"))
  rows[[nm]] <- data.frame(spec = nm, model = sp$lab, chisq = fm[["chisq"]],
                           df = fm[["df"]], cfi = fm[["cfi"]], rmsea = fm[["rmsea"]],
                           srmr = fm[["srmr"]], bic = fm[["bic"]],
                           admissible = ifelse(dg$ok, "yes", "no"),
                           note = dg$why, row.names = NULL)
}
lcmsr_table <- do.call(rbind, rows)

## Specification A must reproduce the conventional pooled model of Section 5
## exactly.
stopifnot(!is.null(lcmsr_fits$A))
FPc <- P$fit_conventional
cat(sprintf("\nCheck. Specification A against the saved conventional pooled model: log likelihood %.4f and %.4f\n",
            as.numeric(logLik(lcmsr_fits$A)), as.numeric(logLik(FPc))))
stopifnot(abs(as.numeric(logLik(lcmsr_fits$A)) - as.numeric(logLik(FPc))) < 1e-3)
cat("Specification A reproduces it, so every row below shares one measurement layer.\n")

cat("\n--- Fit and admissibility, identical observed data throughout ---\n")
print(lcmsr_table |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)

cat("\n--- Growth factor variances wherever they were estimated ---\n")
lcmsr_growth <- do.call(rbind, lapply(names(lcmsr_fits), function(nm) {
  if (!length(SPECS[[nm]]$slope)) return(NULL)
  pe <- parameterEstimates(lcmsr_fits[[nm]])
  g  <- pe[pe$op == "~~" & pe$lhs == pe$rhs & grepl("^[IS][LCB]$", pe$lhs), ]
  data.frame(spec = nm, factor = g$lhs,
             meaning = ifelse(substr(g$lhs, 1, 1) == "I", "intercept", "slope"),
             construct = NM[substr(g$lhs, 2, 2)],
             variance = g$est, se = g$se, p = g$pvalue, row.names = NULL)
}))
print(lcmsr_growth |> mutate(across(where(is.numeric), ~ round(., 4))), row.names = FALSE)

cat("\n--- Focal within-person paths, appraisal at one session to anxiety at the next ---\n")
lcmsr_focal <- do.call(rbind, lapply(names(lcmsr_fits), function(nm) {
  ss <- standardizedSolution(lcmsr_fits[[nm]])
  a  <- ss[ss$label %in% c("k_BL", "k_BC") & ss$op == "~", ]
  a  <- a[!duplicated(a$label), ]
  data.frame(spec = nm,
             admissible = lcmsr_table$admissible[match(nm, lcmsr_table$spec)],
             path = c(k_BL = "Probability to anxiety", k_BC = "Cost to anxiety")[a$label],
             beta = a$est.std, se = a$se, ci_lower = a$ci.lower, ci_upper = a$ci.upper,
             p = a$pvalue, row.names = NULL)
}))
print(lcmsr_focal |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
cat("\nThe estimate in the inadmissible specifications is not a different finding.\n")
cat("Its standard error is several times larger, which is what an unidentified\n")
cat("between-person structure produces.\n")

write.csv(lcmsr_table,  "csv/v43_lcmsr_family.csv", row.names = FALSE)
write.csv(lcmsr_growth, "csv/v43_lcmsr_growth_factors.csv", row.names = FALSE)
write.csv(lcmsr_focal,  "csv/v43_lcmsr_focal_paths.csv", row.names = FALSE)

## ###########################################################################
## PART 3. THE BETWEEN-PERSON COMPONENT
## ###########################################################################
hdr("PART 3  The between-person half of the reported model")

between_person <- local({
  pe <- parameterEstimates(FP); ss <- standardizedSolution(FP)
  v  <- pe[pe$op == "~~" & pe$lhs == pe$rhs & grepl("^RI[LCB]$", pe$lhs), ]
  r  <- ss[ss$op == "~~" & grepl("^RI[LCB]$", ss$lhs) & grepl("^RI[LCB]$", ss$rhs) &
           ss$lhs != ss$rhs, ]
  list(variances = data.frame(construct = NM[substr(v$lhs, 3, 3)], variance = v$est,
                              se = v$se, p = v$pvalue, row.names = NULL),
       correlations = data.frame(
         pair = paste(NM[substr(r$lhs, 3, 3)], "with", NM[substr(r$rhs, 3, 3)]),
         r = r$est.std, se = r$se, ci_lower = r$ci.lower, ci_upper = r$ci.upper,
         p = r$pvalue, row.names = NULL))
})
cat("\n--- Random intercept variances ---\n")
print(between_person$variances |> mutate(across(where(is.numeric), ~ round(., 3))),
      row.names = FALSE)
cat("\n--- Random intercept intercorrelations ---\n")
print(between_person$correlations |> mutate(across(where(is.numeric), ~ round(., 3))),
      row.names = FALSE)
cat("\nOver four sessions the stable between-person component of these constructs is\n")
cat("small and imprecisely estimated, which is reported in supplement S4.5 as a\n")
cat("qualification on the random intercepts rather than as a positive finding.\n")

write.csv(between_person$variances,    "csv/v43_lcmsr_between_person_variances.csv", row.names = FALSE)
write.csv(between_person$correlations, "csv/v43_lcmsr_between_person_correlations.csv", row.names = FALSE)

saveRDS(list(function_of_time = function_of_time, wave_means = wave_means,
             lrt_linear_mean = lrt_linear_mean, lcmsr_table = lcmsr_table,
             lcmsr_growth = lcmsr_growth, lcmsr_focal = lcmsr_focal,
             between_person = between_person),
        "v43_additions.rds")

cat("\n\nPART 1 to PART 3 complete. Seven CSVs written to csv/ and v43_additions.rds saved.\n")


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 15 - missing-data mechanism and the complete-case sample\n")
cat("## MCAR tests (supplement Table S20) and data/pcq_analysis_no_cartoon.csv\n")
cat(strrep("#", 78), "\n", sep = "")


if (nzchar(Sys.getenv("PCQ_SENSITIVITY"))) {
  cat("\nSection 15 skipped: PCQ_SENSITIVITY is set, so this is the complete-case pass.\n")
} else {

## ============================================================================
## PCQ v43 — MISSINGNESS MECHANISM AND THE COMPLETE-CASE SENSITIVITY SAMPLE
## ----------------------------------------------------------------------------
## Two things, both about the missing-at-random assumption the models rest on.
##
## PART 1  THE MECHANISM. Jamshidian and Jalal's nonparametric test (Jamshidian et al., 2014) of
##         whether the observed data are homoscedastic across missing-data
##         patterns, run on every repeated-measure family the paper analyzes.
##         It is reported alongside the Hawkins test, which the same package
##         returns and which tests MCAR AND multivariate normality jointly.
##         Hawkins is expected to reject here, because these scales are not
##         multivariate normal, which is exactly the situation the
##         nonparametric test was designed for.
##
##         Both are run over 100 imputations rather than once. A single run
##         depends on the imputation seed: at seed 110 LSAS-SR returns p = .004,
##         which looks like a rejection, yet it rejects in only 3 of 100
##         imputations and its median p is .51. Jamshidian and Jalal recommend
##         the repeated version for this reason, and the median is what is
##         reported.
##
##         WHAT THE TEST CANNOT DO. It compares observed means and covariances
##         across patterns, so it can speak to MCAR against a MAR alternative
##         but not to MNAR, and it cannot see a mechanism that operates through
##         the unobserved values themselves. The cartoon-audience alternative is
##         exactly such a mechanism, which is why PART 2 exists.
##
## PART 2  THE COMPLETE-CASE SAMPLE. From Session 2 onward a participant could
##         view a cartoon audience instead of delivering a speech, and the
##         speech-linked PCQ and BSAM assessments were then not administered.
##         Those data are missing by choice. This part writes a filtered copy of
##         the analysis file with every such participant removed, so that the
##         models can be refit on a subsample in which no appraisal observation
##         is missing for that reason.
##
## RUNNING THE SENSITIVITY. The refit is a second pass of this same pipeline
## against the filtered file, so it cannot be a block inside the first pass.
## After a normal run has written data/pcq_analysis_no_cartoon.csv:
##
##     mkdir -p sens_no_cartoon && cp R/PCQ_v43_reproduction.R sens_no_cartoon/
##     mkdir -p sens_no_cartoon/data
##     cp data/pcq_analysis_no_cartoon.csv sens_no_cartoon/data/
##     cd sens_no_cartoon
##     PCQ_SENSITIVITY=1 PCQ_DATA_PATH=data/pcq_analysis_no_cartoon.csv \
##       Rscript PCQ_v43_reproduction.R
##     cd .. && Rscript R/PCQ_v43_reproduction.R    # Section 17 now writes the table
##
## PCQ_SENSITIVITY=1 makes the script skip this section on the second pass, so the
## filtered file is never filtered again. No model is re-implemented anywhere:
## every estimate in the comparison is produced by the same script that produced
## its full-sample counterpart.
## ============================================================================

suppressPackageStartupMessages({library(readr); library(dplyr)})
if (!requireNamespace("MissMech", quietly = TRUE))
  stop("install MissMech first: install.packages('MissMech')")

data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw_mm <- read_csv(data_path, show_col_types = FALSE)
if (!dir.exists("csv")) dir.create("csv")

hdr_mm <- function(t) {
  cat("\n", strrep("=", 78), "\n", sep = ""); cat(t, "\n")
  cat(strrep("=", 78), "\n", sep = "")
}

## ###########################################################################
## PART 1. Does the missingness look completely at random?
## ###########################################################################
hdr_mm("PART 1  Jamshidian and Jalal nonparametric MCAR test, by measure family")

mcar_families <- list(
  "PCQ-Probability, pre-speech and follow-up" =
    sprintf("pcq_pre_likelihood_p%d_total", 1:5),
  "PCQ-Cost, pre-speech and follow-up" =
    sprintf("pcq_pre_consequences_p%d_total", 1:5),
  "PCQ-Probability, all nine assessments" =
    c(rbind(sprintf("pcq_pre_likelihood_p%d_total", 1:4),
            sprintf("pcq_post_likelihood_p%d_total", 1:4)),
      "pcq_pre_likelihood_p5_total"),
  "PCQ-Cost, all nine assessments" =
    c(rbind(sprintf("pcq_pre_consequences_p%d_total", 1:4),
            sprintf("pcq_post_consequences_p%d_total", 1:4)),
      "pcq_pre_consequences_p5_total"),
  "State anxiety, pre-speech"   = sprintf("bsam_pre_speech_total_p%d", 1:4),
  "Positive affect, pre-speech" = sprintf("panas_pre_total_p%d", 1:4),
  "Fear of evaluation (BFOES)"  = paste0("bfoes_total_p", c(1, 4, 5, 6, 7)),
  "Public-speaking anxiety (PSAS)" = paste0("psas_total_p", c(1, 4, 5, 6, 7)),
  "Social anxiety (LSAS-SR)"    = paste0("lsas_total_p", c(1, 4, 5, 7)),
  "Overall anxiety and impairment (OASIS)" = paste0("oasis_total_p", c(1, 4, 5, 7)))

mcar_tests <- do.call(rbind, lapply(names(mcar_families), function(nm) {
  cols <- mcar_families[[nm]]
  stopifnot(all(cols %in% names(raw_mm)))
  y <- as.matrix(raw_mm[, cols])
  o <- MissMech::TestMCARNormality(data = y, imputation.number = 100, seed = 110)
  data.frame(family = nm, k_variables = length(cols),
             n_analyzed = nrow(o$analyzed.data), n_patterns = o$g,
             np_p_median = median(o$pnormality),
             np_p_lo = unname(quantile(o$pnormality, .025)),
             np_p_hi = unname(quantile(o$pnormality, .975)),
             np_pct_reject = 100 * mean(o$pnormality < .05),
             hawkins_p_median = median(o$pvalcomb))
}))

print(mcar_tests |>
        mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
write.csv(mcar_tests, "csv/mcar_tests.csv", row.names = FALSE)

.rej <- mcar_tests$family[mcar_tests$np_p_median < .05]
cat(sprintf(
  "\nThe nonparametric test does not reject MCAR at alpha = .05 in %d of the %d families.\n",
  sum(mcar_tests$np_p_median >= .05), nrow(mcar_tests)))
if (length(.rej))
  cat(sprintf("Exceptions: %s.\n", paste(.rej, collapse = ", ")))
cat(sprintf(paste0(
  "Lowest median p is %.3f (%s), which rejects in %.0f%% of the 100 imputations.\n",
  "Hawkins rejects in every family (median p from %.4f to %.4f), the expected\n",
  "signature of nonnormality rather than of nonrandom missingness, which is why\n",
  "the nonparametric test is the one interpreted.\n"),
  min(mcar_tests$np_p_median),
  mcar_tests$family[which.min(mcar_tests$np_p_median)],
  mcar_tests$np_pct_reject[which.min(mcar_tests$np_p_median)],
  min(mcar_tests$hawkins_p_median), max(mcar_tests$hawkins_p_median)))

## ###########################################################################
## PART 2. The complete-case sample: drop every cartoon-audience participant
## ###########################################################################
hdr_mm("PART 2  Complete-case sample for the cartoon-audience sensitivity")

## Sessions 2 to 4 only, the same rule Section 1 uses to count the alternative.
## Every participant delivered a Session 1 speech, so a zero there does not mark
## it: all 40 Session 1 zeros have complete PCQ, BSAM and PANAS-PA.
cartoon_cols_mm <- c("audience_choice_p2", "audience_choice_p3",
                     "audience_choice_baseline_p4")
stopifnot(all(cartoon_cols_mm %in% names(raw_mm)))
n_uses_mm <- rowSums(sapply(cartoon_cols_mm, function(col)
  !is.na(raw_mm[[col]]) & raw_mm[[col]] == 0))
keep_mm <- n_uses_mm == 0

cat(sprintf("Full sample                      %d\n", nrow(raw_mm)))
cat(sprintf("Ever chose the cartoon audience  %d (%.1f%%)\n",
            sum(!keep_mm), 100 * mean(!keep_mm)))
cat(sprintf("Retained for the sensitivity     %d\n", sum(keep_mm)))
cat("Uses per excluded participant:   ")
cat(paste(names(table(n_uses_mm[!keep_mm])),
          as.integer(table(n_uses_mm[!keep_mm])), sep = " x ", collapse = ", "), "\n")

## Are the excluded a selected group? This decides how the sensitivity is read.
base_vars_mm <- c("PCQ-Probability" = "pcq_pre_likelihood_p1_total",
                  "PCQ-Cost"       = "pcq_pre_consequences_p1_total",
                  "State anxiety"  = "bsam_pre_speech_total_p1",
                  "Positive affect" = "panas_pre_total_p1",
                  "BFOES"   = "bfoes_total_p1", "PSAS" = "psas_total_p1",
                  "LSAS-SR" = "lsas_total_p1",  "OASIS" = "oasis_total_p1")
no_cartoon_baseline <- do.call(rbind, lapply(names(base_vars_mm), function(nm) {
  v <- raw_mm[[base_vars_mm[[nm]]]]
  a <- v[keep_mm]; b <- v[!keep_mm]
  a <- a[!is.na(a)]; b <- b[!is.na(b)]
  tt <- t.test(a, b)
  sp <- sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) /
               (length(a) + length(b) - 2))
  data.frame(measure = nm, n_retained = length(a), n_excluded = length(b),
             m_retained = mean(a), sd_retained = sd(a),
             m_excluded = mean(b), sd_excluded = sd(b),
             d = (mean(a) - mean(b)) / sp, p = tt$p.value)
}))
cat("\nBaseline comparison, retained versus excluded (Welch t, pooled-SD d):\n")
print(no_cartoon_baseline |>
        mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
write.csv(no_cartoon_baseline, "csv/no_cartoon_baseline_comparison.csv",
          row.names = FALSE)

out_mm <- file.path(dirname(data_path), "pcq_analysis_no_cartoon.csv")
write_csv(raw_mm[keep_mm, ], out_mm)
write.csv(data.frame(n_full = nrow(raw_mm), n_excluded = sum(!keep_mm),
                     n_retained = sum(keep_mm)),
          "csv/no_cartoon_counts.csv", row.names = FALSE)
cat(sprintf("\nWrote %s (%d rows).\n", out_mm, sum(keep_mm)))
cat("Wrote csv/mcar_tests.csv, csv/no_cartoon_counts.csv and",
    "csv/no_cartoon_baseline_comparison.csv\n")
cat("\nTo produce the sensitivity comparison, see the recipe in this file's header.\n")


}  ## end Section 15 guard


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 16 - RESULTS CHECKLIST\n")
cat("## every value quoted in the Results, recomputed beside its claim\n")
cat(strrep("#", 78), "\n", sep = "")


## ===========================================================================
## RESULTS CHECKLIST
## ---------------------------------------------------------------------------
## Values quoted in the Results section of the manuscript, recomputed from the
## saved fits and printed beside the sentence they belong to. Aim 1 values are
## printed by Section 1 and the single-appraisal values by Section 18; entries
## that belong to the supplement are labeled as such.
## ===========================================================================
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("RESULTS CHECKLIST - recomputed values for each claim in the Results\n")
cat(strrep("=", 78), "\n", sep = "")

suppressPackageStartupMessages(library(lavaan))
say <- function(where, claim, value)
  cat(sprintf("\n[%s]\n  %s\n  -> %s\n", where, claim, value))

## ---- Measures / Results: PCQ dimensionality at nine occasions --------------
if (file.exists("cfa_pcq_dimensionality.rds")) {
  CF <- readRDS("cfa_pcq_dimensionality.rds")
  C  <- CF$mlr$fit; W <- CF$wlsmv$fit
  say("Results, dimensionality", "number of occasions tested",
      sprintf("%d (%s)", nrow(C), paste(C$occasion, collapse = ", ")))
  say("Supplement S3, Table S4", "two-factor fit across the occasions",
      sprintf("CFI %.3f-%.3f, RMSEA %.3f-%.3f, SRMR %.3f-%.3f",
              min(C$`2F_cfi`), max(C$`2F_cfi`), min(C$`2F_rmsea`), max(C$`2F_rmsea`),
              min(C$`2F_srmr`), max(C$`2F_srmr`)))
  say("Supplement S3, Table S4", "one-factor fit across the occasions",
      sprintf("CFI %.3f-%.3f, RMSEA %.3f-%.3f",
              min(C$`1F_cfi`), max(C$`1F_cfi`), min(C$`1F_rmsea`), max(C$`1F_rmsea`)))
  say("Results, dimensionality", "latent correlation, MLR",
      sprintf("phi = %.3f to %.3f", min(C$phi), max(C$phi)))
  say("Results, dimensionality", "latent correlation, WLSMV (ordered-categorical)",
      sprintf("phi = %.3f to %.3f", min(W$phi), max(W$phi)))
} else cat("\n  (cfa_pcq_dimensionality.rds not found - run Section 2)\n")

## ---- Aim 2 primary: three-construct model, lagged paths pooled ---------------
if (file.exists("sem_h2_primary_v43.rds")) {
  P <- readRDS("sem_h2_primary_v43.rds")
  NM16 <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
  fm <- fitMeasures(P$fit_pooled, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
  say("Aim 2, para 1", "fit of the reported model (lagged paths equal across transitions)",
      sprintf("chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f",
              fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]],
              fm[["rmsea"]], fm[["srmr"]]))
  it <- P$ic_tests
  say("Aim 2, para 1; supplement S11", "initial-condition and pooling tests",
      paste(sprintf("%s: chi2(%d) = %.2f, p = %.4f", it$test, it$df, it$chisq, it$p),
            collapse = "\n     "))
  im <- P$ic_models
  say("Aim 2, para 1; supplement S11, Table S13", "AIC and BIC by specification",
      paste(sprintf("%s: AIC %.2f, BIC %.2f%s", im$model, im$aic, im$bic,
                    ifelse(im$admissible, "", " (INADMISSIBLE)")), collapse = "\n     "))
  if (!is.null(P$std_eq))
    say("Supplement S11", "lagged paths held equal on the standardized scale instead",
        paste(sprintf("%s: chi2(%s) = %.2f, AIC %.2f, admissible %s", P$std_eq$solution,
                      P$std_eq$df, P$std_eq$chisq, P$std_eq$aic, P$std_eq$admissible),
              collapse = "\n     "))
  if (!is.null(P$indirect)) {
    z <- P$indirect
    say("Discussion; supplement S12", "indirect path cost -> probability -> anxiety",
        paste(c(sprintf("unstandardized %.3f, 95%% Monte Carlo CI [%.3f, %.3f]",
                        z$estimate[1], z$ci_lower[1], z$ci_upper[1]),
                sprintf("%s: beta = %.3f, 95%% Monte Carlo CI [%.3f, %.3f], of a two-step total of %.3f (share %.2f)",
                        z$quantity[-1], z$estimate[-1], z$ci_lower[-1], z$ci_upper[-1],
                        z$total_two_step[-1], z$share_through_probability[-1])),
              collapse = "\n     "))
  }
  ic <- P$ic_cov[P$ic_cov$model == "A, pooled (reported)", ]
  say("Aim 2, para 1; Figure 2 note",
      "random intercept with its own Session 1 within-person component (standardized)",
      paste(sprintf("%s r = %.3f (p = %.4f)", ic$random_intercept, ic$r, ic$p), collapse = "; "))
  a <- P$blockA
  say("Aim 2, para 1; Figure 2", "same-session associations, range across sessions",
      paste(vapply(split(a, paste(a$construct_1, "-", a$construct_2)), function(z)
        sprintf("%s: %.3f to %.3f (largest p = %.4f)",
                paste(z$construct_1[1], "-", z$construct_2[1]), min(z$r), max(z$r), max(z$p)),
        character(1)), collapse = "\n     "))
  kp <- P$pooled
  pu <- parameterEstimates(P$fit_pooled)
  pu <- pu[match(kp$label, pu$label), ]
  say("Aim 2, para 2; Figure 2",
      "pooled lagged paths: beta standardized at t1->t2 (p); unstandardized b [95% CI] (p)",
      paste(sprintf("%s -> %s: beta = %.3f (p = %.4f); b = %.2f [%.2f, %.2f] (p = %.4f)",
                    NM16[substr(kp$label, 7, 7)], NM16[substr(kp$label, 6, 6)], kp$est.std,
                    kp$pvalue, pu$est, pu$ci.lower, pu$ci.upper, pu$pvalue),
            collapse = "\n     "))
  w <- P$wald_pooled
  say("Aim 2, para 2", "Wald tests on the reported model",
      paste(sprintf("%s: chi2(%d) = %.2f, p = %.4f", w$test, w$df, w$chisq, w$p),
            collapse = "\n     "))
  say("Figure 2", "random-intercept variances (unstandardized)",
      paste(sprintf("%s %.3f (p = %.4f)", NM16[substr(P$ri_var$lhs, 3, 3)], P$ri_var$est,
                    P$ri_var$pvalue), collapse = "; "))
  b <- P$blockB
  fl <- b[b$predictor == "PCQ-Probability" & b$outcome == "State anxiety", ]
  say("Supplement Table S14", "probability -> next-session anxiety, transition-specific model",
      paste(sprintf("%s beta = %.3f (p = %.4f)", fl$transition, fl$beta, fl$p),
            collapse = "; "))
  fc <- b[b$predictor == "PCQ-Cost" & b$outcome == "State anxiety", ]
  say("Supplement Table S14", "cost -> next-session anxiety, transition-specific model",
      paste(sprintf("%s beta = %.3f (p = %.4f)", fc$transition, fc$beta, fc$p),
            collapse = "; "))
} else cat("\n  (sem_h2_primary_v43.rds not found - run Section 5)\n")

## ---- Aim 2, second part: nested build --------------------------------------
if (file.exists("h2_nested_build.rds")) {
  NB <- readRDS("h2_nested_build.rds")
  say("Aim 2, selected multilevel model (supplement S10)", "nested model comparison",
      paste(sprintf("%s AIC %.1f BIC %.1f", NB$comparison$step,
                    NB$comparison$AIC, NB$comparison$BIC), collapse = "; "))
  t <- NB$best_table
  say("Aim 2, selected multilevel model (supplement S10)", "selected model coefficients",
      paste(sprintf("%s b = %.3f (p = %.4f)", t$term, t$b, t$p), collapse = "; "))
} else cat("\n  (h2_nested_build.rds not found - run Section 6)\n")

## ---- Main-text Table 1: the within and between components -----------------
## Section 13 PART 4 fits the hybrid decomposition. Its standardized coefficients
## are main-text Table 1, so they are printed here rather than left in a CSV.
if (file.exists("csv/v43_table1c_decomposition.csv")) {
  DC <- read.csv("csv/v43_table1c_decomposition.csv", stringsAsFactors = FALSE)
  DC$predictor <- trimws(gsub("\\s+", " ", DC$predictor))
  for (cmp in c("between", "within")) {
    z <- DC[DC$component == cmp, ]
    say("Aim 2, Table 1", sprintf("%s-person standardized coefficients", cmp),
        paste(sprintf("%s beta = %.3f (p = %.4f)", z$predictor, z$beta, z$p),
              collapse = "; "))
  }
} else cat("\n  (csv/v43_table1c_decomposition.csv not found - run Section 13)\n")

## ---- Aim 2 companion: four-construct model ---------------------------------
if (file.exists("sem_latent_riclpm_fit.rds")) {
  R <- readRDS("sem_latent_riclpm_fit.rds")
  f <- R$latent
  fm <- fitMeasures(f, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
  say("Supplement S7, Figure S2 note", "model fit of the four-construct companion RI-CLPM",
      sprintf("chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f",
              fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]],
              fm[["rmsea"]], fm[["srmr"]]))

  ## same-session block of the four-construct model (supplement Table S6)
  if (!is.null(R$contemporaneous)) {
    ct <- R$contemporaneous
    say("Aim 2, para 2; supplement Table S6", "same-session associations, four-construct model, range across sessions",
        paste(vapply(split(ct, paste(ct$construct_1, "-", ct$construct_2)), function(z)
          sprintf("%s: %.3f to %.3f", paste(z$construct_1[1], "-", z$construct_2[1]),
                  min(z$r), max(z$r)), character(1)), collapse = "\n     "))
  }

  ss <- standardizedSolution(f)
  a  <- ss[grepl("^k_", ss$label) & ss$op == "~", ]; a <- a[!duplicated(a$label), ]
  g <- function(lab) { i <- match(lab, a$label)
    sprintf("beta = %.3f, p = %.3f", a$est.std[i], a$pvalue[i]) }
  say("Aim 2, para 2 (four-construct companion; Figure S2)", "probability -> next-session state anxiety", g("k_BL"))
  say("Aim 2, para 2 (four-construct companion; Figure S2)", "probability -> next-session positive affect", g("k_PL"))
  say("Aim 2, para 2 (four-construct companion; Figure S2)", "state anxiety -> next-session probability", g("k_LB"))
  say("Aim 2, para 2 (four-construct companion; Figure S2)", "positive affect -> next-session probability", g("k_LP"))
  say("Aim 2, para 2 (four-construct companion; Figure S2)", "cost -> next-session state anxiety", g("k_BC"))
  say("Aim 2, para 2 (four-construct companion; Figure S2)", "cost -> next-session positive affect", g("k_PC"))
  say("Aim 2, para 2 (four-construct companion; Figure S2)", "probability <-> cost reciprocal coupling",
      paste(g("k_CL"), "|", g("k_LC")))
  ## These two come from the FOUR-construct companion model. The
  ## Wald chi2(1) = 9.72 the Results quote is the THREE-construct pooled model and
  ## is printed in the Aim 2 primary block above, so the checklist no longer prints
  ## one model's value beside another model's claim.
  w <- lavTestWald(f, constraints = "k_BL == k_LB")
  say("Aim 2, companion model", "asymmetry, probability <-> anxiety (four constructs)",
      sprintf("Wald chi2(%d) = %.2f, p = %.3f", w$df, w$stat, w$p.value))
  wpred <- lavTestWald(f, constraints = "k_BL == k_BP")
  say("Aim 2, para 2",
      "probability vs positive affect predicting next-session anxiety",
      sprintf("Wald chi2(%d) = %.2f, p = %.4f", wpred$df, wpred$stat, wpred$p.value))
} else cat("\n  (sem_latent_riclpm_fit.rds not found - run Section 3)\n")

## ---- Aim 2 drop-one --------------------------------------------------------
if (file.exists("sem_h2_unique_variance_check.rds")) {
  u <- readRDS("sem_h2_unique_variance_check.rds")
  pick <- function(fit, lab) { s <- standardizedSolution(fit); i <- match(lab, s$label)
    if (is.na(i)) "n/a" else sprintf("beta = %.3f, p = %.3f", s$est.std[i], s$pvalue[i]) }
  say("Aim 2, supplement S4.2", "cost -> next-session anxiety, probability REMOVED",
      pick(u$cost_only, "k_BC"))
  say("Aim 2, supplement S4.2", "probability -> next-session anxiety, cost REMOVED",
      pick(u$lik_only, "k_BL"))
  say("Aim 2, supplement S4.2", "probability -> next-session anxiety, both present",
      pick(u$both, "k_BL"))
} else cat("\n  (sem_h2_unique_variance_check.rds not found - run Section 8)\n")

## ---- function of time, LCM-SR family, between-person component --------
if (file.exists("v43_additions.rds")) {
  A14 <- readRDS("v43_additions.rds")
  ft <- A14$function_of_time
  say("Supplement S4.4, function of time",
      "slope variance per construct when each is fitted alone",
      paste(sprintf("%s %.3f (p = %.3f)", ft$construct, ft$slope_variance,
                    ft$slope_var_p), collapse = "; "))
  lm14 <- A14$lrt_linear_mean
  say("Supplement S4.4, function of time",
      "occasion means constrained to a straight line against freely estimated",
      sprintf("chi2(%d) = %.2f, p = %.4f", lm14$`Df diff`[2],
              lm14$`Chisq diff`[2], lm14$`Pr(>Chisq)`[2]))
  lt <- A14$lcmsr_table
  say("Supplement S4.4", "admissibility of the LCM-SR family",
      paste(sprintf("%s %s", lt$spec, lt$admissible), collapse = "; "))
  fo <- A14$lcmsr_focal
  fo <- fo[fo$path == "Probability to anxiety", ]
  say("Supplement S4.4", "probability to next-session anxiety across the family",
      paste(sprintf("%s beta = %.3f (SE %.3f, %s)", fo$spec, fo$beta, fo$se,
                    ifelse(fo$admissible == "yes", "admissible", "inadmissible")),
            collapse = "; "))
  bv <- A14$between_person$variances
  say("Aim 2, supplement S4.5", "random intercept variances",
      paste(sprintf("%s %.3f (p = %.3f)", bv$construct, bv$variance, bv$p),
            collapse = "; "))
  bc <- A14$between_person$correlations
  say("Aim 2, supplement S4.5", "random intercept intercorrelations",
      paste(sprintf("%s r = %.3f (p = %.3f)", bc$pair, bc$r, bc$p), collapse = "; "))
} else cat("\n  (v43_additions.rds not found - run Section 14)\n")

## ---- Analytic sample and condition sensitivity -----------------------------
if (exists("analytic_sample")) {
  A <- analytic_sample
  say("Supplement S2, Table S3", "participants by occasion",
      paste(sprintf("%s n = %d", A$session_n$occasion, A$session_n$n), collapse = "; "))
  say("Aim 2, para 3; Supplement S2", "valid session-to-session transitions",
      sprintf("%d of %d possible; %s",
              A$n_transitions, 3 * A$n_total,
              paste(sprintf("%s transition(s): %d participants",
                            names(A$transitions_per_pid),
                            as.integer(A$transitions_per_pid)), collapse = ", ")))
  say("Supplement S2", "contributed no transition",
      sprintf("%d participants; %d of them stopped after Session 1",
              A$n_excluded, as.integer(A$last_session_excluded[["1"]])))
  say("Supplement S2, Table S2", "baseline comparison, contributors vs not",
      sprintf("all p >= %.3f, all |d| <= %.2f, across %d baseline measures",
              min(A$baseline_compare$p, na.rm = TRUE),
              max(abs(A$baseline_compare$d), na.rm = TRUE),
              nrow(A$baseline_compare)))
  say("Supplement S2", "attrition by condition",
      sprintf("chi2(%d) = %.2f, p = %.3f",
              A$condition_chisq$parameter, A$condition_chisq$statistic,
              A$condition_chisq$p.value))
}
if (exists("COND_SUMMARY")) {
  cat("\n[Results, condition paragraph; Supplement S6]\n  condition sensitivity, one row per reported model\n")
  print(as.data.frame(COND_SUMMARY |> mutate(across(where(is.numeric), ~ round(., 3)))),
        row.names = FALSE)
}
if (exists("table_S10_h3"))
  say("Results, Aim 3 dominance sentence", "probability's share, nondecomposed total change",
      paste(with(table_S10_h3 |> filter(analysis == "non-decomposed total change",
                                        predictor == "Probability"),
                 sprintf("%s %.0f%%", outcome, 100 * focal_share)), collapse = "; "))

if (file.exists("csv/mcar_tests.csv")) {
  MM <- read.csv("csv/mcar_tests.csv", stringsAsFactors = FALSE)
  say("Supplement S17, Table S20", "nonparametric MCAR test, median p by family",
      paste(sprintf("%s %.3f", MM$family, MM$np_p_median), collapse = "; "))
  say("Supplement S17", "families not rejecting MCAR at .05",
      sprintf("%d of %d", sum(MM$np_p_median >= .05), nrow(MM)))
}
if (file.exists("csv/no_cartoon_counts.csv")) {
  NC <- read.csv("csv/no_cartoon_counts.csv")
  say("Supplement S17, Table S21", "complete-case sample",
      sprintf("%d of %d retained; %d excluded for ever choosing the cartoon audience",
              NC$n_retained, NC$n_full, NC$n_excluded))
}

cat("\n", strrep("=", 78), "\n", sep = "")
cat("Aim 1 values are printed in full by Section 1 above. Main-text Table 2 is the\n")
cat("standardized time x appraisal interaction block of that output, exported to\n")
cat("csv/table2_h3_primary_outcomes.csv, which this run wrote, and the\n")
cat("supplement's complete-coefficient table is its counterpart.\n")
cat(strrep("=", 78), "\n", sep = "")



cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 17 - complete-case sensitivity comparison\n")
cat("## supplement S17, Table S21 - needs the sensitivity pass to exist\n")
cat(strrep("#", 78), "\n", sep = "")


FULL <- Sys.getenv("PCQ_FULL_DIR", ".")
SENS <- Sys.getenv("PCQ_SENS_DIR", "sens_no_cartoon")

.have_both <- all(vapply(c(FULL, SENS), function(d)
  any(file.exists(file.path(d, "csv",
      c("h1_model2_interval_means.csv", "h1_model2_window_means.csv")))),
  logical(1)))
## A sensitivity run made before the interval rename carries the old file names.
rd <- function(dir, f) {
  p <- file.path(dir, "csv", f)
  if (!file.exists(p)) {
    legacy <- sub("_interval_", "_window_", f)
    if (file.exists(file.path(dir, "csv", legacy))) p <- file.path(dir, "csv", legacy)
  }
  d <- read.csv(p, stringsAsFactors = FALSE)
  if ("window" %in% names(d)) names(d)[names(d) == "window"] <- "interval"
  if ("subscale" %in% names(d)) d$subscale[d$subscale == "Consequences"] <- "Cost"
  if ("dimension" %in% names(d)) d$dimension[d$dimension == "Consequences"] <- "Cost"
  d
}
fm <- function(x, nd = 3) formatC(as.numeric(x), format = "f", digits = nd)
star <- function(p) {
  p <- suppressWarnings(as.numeric(p))
  out <- ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "")))
  out[is.na(out)] <- ""   # summary rows carry no p value
  out
}

if (!.have_both) {
  cat("\nSection 17 skipped: no completed sensitivity run found in '", SENS,
      "'.\n", sep = "")
  cat("This is expected on a first pass. Run the three commands in this file's\n")
  cat("header to produce the complete-case pass, then run this file once more and\n")
  cat("Section 17 will write csv/no_cartoon_comparison.csv (supplement Table S21).\n")
} else {


rows <- list()
## p values are passed unrounded: stars come from the exact value and the printed
## value is "<0.001" below .001 (fix; an earlier version starred the rounded string, so a
## p of .00098 printed as "0.001" with two stars instead of three).
fp <- function(x, nd = 3) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "", ifelse(x < .001, "<0.001", formatC(x, format = "f", digits = nd)))
}
add <- function(aim, quantity, est_full, p_full, est_sens, p_sens)
  rows[[length(rows) + 1]] <<- data.frame(
    aim = aim, quantity = quantity,
    full = est_full, p_full = fp(p_full), sens = est_sens, p_sens = fp(p_sens),
    sig_full = star(p_full), sig_sens = star(p_sens))

## ---- Aim 1, trajectory model -----------------------------------------------
sa <- rd(FULL, "h1_model1_dimension_slopes.csv"); sb <- rd(SENS, "h1_model1_dimension_slopes.csv")
for (i in seq_len(nrow(sa))) {
  j <- match(sa$dimension[i], sb$dimension)
  add("Aim 1", sprintf("%s, slope per assessment", sa$dimension[i]),
      fm(sa$time_c.trend[i]), sa$p.value[i],
      fm(sb$time_c.trend[j]), sb$p.value[j])
}
ra <- rd(FULL, "h1_model1_rate_comparison.csv"); rb <- rd(SENS, "h1_model1_rate_comparison.csv")
add("Aim 1", "Probability minus Cost, overall rate (preregistered)",
    fm(ra$estimate[1]), ra$p.value[1], fm(rb$estimate[1]), rb$p.value[1])

## ---- Aim 1, interval-level change model --------------------------------------
wa <- rd(FULL, "h1_model2_interval_means.csv"); wb <- rd(SENS, "h1_model2_interval_means.csv")
key <- function(d) paste(d$subscale, d$interval)
for (i in seq_len(nrow(wa))) {
  j <- match(key(wa)[i], key(wb))
  add("Aim 1", sprintf("%s, %s step", wa$subscale[i], wa$interval[i]),
      fm(wa$emmean[i], 2), wa$p.value[i], fm(wb$emmean[j], 2), wb$p.value[j])
}
ca <- rd(FULL, "h1_model2_interval_subscale_contrasts.csv")
cb <- rd(SENS, "h1_model2_interval_subscale_contrasts.csv")
for (i in seq_len(nrow(ca))) {
  j <- match(ca$interval[i], cb$interval)
  add("Aim 1", sprintf("Cost minus Probability, %s", ca$interval[i]),
      fm(ca$estimate[i], 2), ca$p.value[i], fm(cb$estimate[j], 2), cb$p.value[j])
}

## ---- Aim 2, pooled panel model ---------------------------------------------
pa <- rd(FULL, "h2_v43_pooled_lagged.csv"); pb <- rd(SENS, "h2_v43_pooled_lagged.csv")
pk <- function(d) paste(d$predictor, d$outcome)
for (i in which(pa$type == "cross-lag")) {
  j <- match(pk(pa)[i], pk(pb))
  add("Aim 2", sprintf("%s to %s, pooled", pa$predictor[i], pa$outcome[i]),
      fm(pa$beta[i]), pa$p[i], fm(pb$beta[j]), pb$p[j])
}

## ---- Aim 2, companion model with positive affect ---------------------------
qa <- rd(FULL, "h2_riclpm_table1_paths.csv"); qb <- rd(SENS, "h2_riclpm_table1_paths.csv")
qk <- function(d) paste(d$predictor, d$outcome)
focal <- c("PCQ-Probability State anxiety", "PCQ-Probability Positive affect",
           "PCQ-Cost State anxiety", "PCQ-Cost Positive affect",
           "Positive affect State anxiety", "Positive affect PCQ-Probability")
for (k in focal) {
  i <- match(k, qk(qa)); j <- match(k, qk(qb))
  add("Aim 2", sprintf("%s to %s, companion", qa$predictor[i], qa$outcome[i]),
      fm(qa$beta[i]), qa$p[i], fm(qb$beta[j]), qb$p[j])
}
za <- rd(FULL, "h2_riclpm_wald_tests.csv"); zb <- rd(SENS, "h2_riclpm_wald_tests.csv")
for (i in seq_len(nrow(za)))
  add("Aim 2", sprintf("Wald, %s", sub("^four-construct: ", "", za$test[i])),
      sprintf("chi2(%d) = %s", za$df[i], fm(za$chisq[i], 2)), za$p[i],
      sprintf("chi2(%d) = %s", zb$df[i], fm(zb$chisq[i], 2)), zb$p[i])

## ---- Aim 2, between and within components ----------------------------------
da <- rd(FULL, "v43_table1c_decomposition.csv"); db <- rd(SENS, "v43_table1c_decomposition.csv")
dk <- function(d) paste(trimws(gsub("\\s+", " ", d$predictor)), d$component)
for (i in seq_len(nrow(da))) {
  j <- match(dk(da)[i], dk(db))
  add("Aim 2", sprintf("%s, %s persons",
                       trimws(gsub("\\s+", " ", da$predictor[i])), da$component[i]),
      fm(da$beta[i]), da$p_BH[i], fm(db$beta[j]), db$p_BH[j])
}

## ---- Aim 3, the 56 clinical-outcome interactions ---------------------------
ta <- rd(FULL, "table2_h3_primary_outcomes.csv")
tb <- rd(SENS, "table2_h3_primary_outcomes.csv")
tk <- function(d) paste(d$outcome, d$time, d$mech)
m <- match(tk(ta), tk(tb))
ok <- !is.na(m)
lik <- ok & grepl("^L_", ta$mech); cst <- ok & grepl("^C_", ta$mech)
d_abs <- abs(tb$std_beta[m[ok]] - ta$std_beta[ok])
flip <- (ta$p_FDR[ok] < .05) != (tb$p_FDR[m[ok]] < .05)
add("Aim 3", "probability interactions surviving BH",
    sprintf("%d of %d", sum(ta$p_FDR[lik] < .05), sum(lik)), "",
    sprintf("%d of %d", sum(tb$p_FDR[m[lik]] < .05), sum(lik)), "")
add("Aim 3", "cost interactions surviving BH",
    sprintf("%d of %d", sum(ta$p_FDR[cst] < .05), sum(cst)), "",
    sprintf("%d of %d", sum(tb$p_FDR[m[cst]] < .05), sum(cst)), "")
add("Aim 3", "cells changing their BH verdict", "-", "", sum(flip), "")
add("Aim 3", "median absolute change in a standardized beta", "-", "",
    fm(median(d_abs)), "")
add("Aim 3", "largest change in a standardized beta", "-", "", fm(max(d_abs)), "")

out <- do.call(rbind, rows)
cat("\n", strrep("=", 100), "\n", sep = "")
cat("CARTOON-AUDIENCE SENSITIVITY: full sample against complete cases\n")
cat(strrep("=", 100), "\n", sep = "")
print(out[, c("aim", "quantity", "full", "p_full", "sens", "p_sens")], row.names = FALSE)
write.csv(out, "csv/no_cartoon_comparison.csv", row.names = FALSE)
cat("\nWrote csv/no_cartoon_comparison.csv\n")


}  ## end Section 17 guard


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 18 - single-appraisal models\n")
cat("## supplement S18, Table S22\n")
cat(strrep("#", 78), "\n", sep = "")


## ============================================================================
## PCQ v43 - EACH APPRAISAL ENTERED ALONE
## ----------------------------------------------------------------------------
## Every main model enters PCQ-Probability and PCQ-Cost jointly (they correlate
## about .5), so each reported coefficient is that appraisal's UNIQUE
## association, net of the other. This section refits the three model families
## with each appraisal entered on its own, which shows how much of each
## association is unique to it and how much it shares with the other appraisal.
##
##   PART 1  The PRIMARY panel model of Section 5, pooled counterpart (main-text
##           Figure 2). Two-construct pooled RI-CLPMs,
##           {probability, anxiety} and {cost, anxiety}: the same parcels, the
##           same scaling, the same constraints, FIML and ML.
##   PART 2  The hybrid model of next-session anxiety of Section 13 PART 4
##           (main-text Table 1) with only the three probability terms, or only
##           the three cost terms, each split into between and within.
##   PART 3  The clinical-outcome models of Section 1 (fit_h3, main-text Table
##           3) with time x (L_in + L_ax) only, or time x (C_in + C_ax) only.
##
## SAMPLES. Parts 2 and 3 fit the single-appraisal models on exactly the rows of
## the joint model (an appraisal entered alone needs fewer variables and would
## otherwise gain rows), so every comparison is like for like. Part 1 uses FIML
## over all participants, as Section 5 does. Standardization and the
## Benjamini-Hochberg families follow the source sections; in a single-appraisal
## model the BH family is the focal terms of that model.
##
## JOINT MODELS FIRST. Each part refits the joint model through the same code
## path as its single-appraisal models and, when the CSV the source section
## wrote earlier in this run is present, stops unless it is reproduced.
##
## Independent of the earlier sections: it rereads the data file and rebuilds
## each family's data exactly as its source section does, so it can also be run
## on its own. Supplement S4.2 (Table S7, Section 8) asks a related question of
## the four-occasion pre-speech single-indicator panel model and is unchanged.
## ============================================================================

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(tibble)
  library(lme4); library(lmerTest); library(broom.mixed); library(lavaan)
})
options(width = 130)
if (!dir.exists("csv")) dir.create("csv")

s18_raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                           show_col_types = FALSE)
S18_CTL <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
s18_hdr <- function(txt) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(txt, "\n"); cat(strrep("=", 78), "\n", sep = "")
}
s18_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "<.001", sprintf("%.3f", p)))
s18_b <- function(b) ifelse(is.na(b), "", sprintf("%.3f", b))

## Reproduction check. Compares the joint model refitted here with the CSV its
## source section wrote earlier in this run, matching rows on `key`.
s18_check <- function(file, new, key, cols, tol = 1e-4) {
  f <- file.path("csv", file)
  if (!file.exists(f)) {
    cat(sprintf("  Reproduction check skipped: %s is not present (Section 18 run on its own).\n", f))
    return(invisible(NA_real_))
  }
  ref <- read.csv(f, stringsAsFactors = FALSE)
  m <- match(do.call(paste, ref[key]), do.call(paste, as.data.frame(new)[key]))
  if (anyNA(m) || nrow(ref) != nrow(new))
    stop("Section 18: the refitted joint model does not have the rows of ", f)
  dif <- max(vapply(cols, function(cc)
    max(abs(ref[[cc]] - as.data.frame(new)[[cc]][m]), na.rm = TRUE), numeric(1)))
  cat(sprintf("  Reproduction check against %s: largest absolute difference %.2e over %d values.\n",
              f, dif, nrow(ref) * length(cols)))
  if (dif > tol)
    stop("Section 18: the joint model refitted here does not reproduce ", f,
         " (largest difference ", signif(dif, 3), "); the single-appraisal models are not comparable.")
  invisible(dif)
}


## ###########################################################################
## PART 1. PRIMARY PANEL MODEL, POOLED, EACH APPRAISAL ALONE
## ###########################################################################
s18_hdr("PART 1  Primary panel model (pooled RI-CLPM), each appraisal entered alone")

S18_STEM <- c(L = "pcq_pre_likelihood_%d_p%d", C = "pcq_pre_consequences_%d_p%d",
              B = "bsam_pre_speech_%d_p%d")
S18_NI <- c(L = 7, C = 7, B = 6)
S18_NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")

## Measurement layer, built exactly as in Section 5: three parcels per construct,
## assigned from the wave-1 one-factor loadings, and every parcel divided by the
## wave-1 SD of the construct's parcel mean. A construct's parcels depend on its
## own items only, so they are the same whichever constructs a model contains.
s18_pd <- local({
  pmap <- lapply(c("B", "L", "C"), function(v) {
    cols <- sprintf(S18_STEM[v], seq_len(S18_NI[v]), 1)
    f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = s18_raw,
             missing = "fiml", std.lv = TRUE)
    ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
    split(seq_len(S18_NI[v])[order(ld$est.std, decreasing = TRUE)],
          rep_len(c(1, 2, 3, 3, 2, 1), S18_NI[v]))
  }); names(pmap) <- c("B", "L", "C")
  d <- tibble(pid = s18_raw$participant_id)
  for (v in c("B", "L", "C")) for (t in 1:4) for (p in 1:3)
    d[[sprintf("%s%d_%d", v, t, p)]] <-
      rowMeans(s18_raw[, sprintf(S18_STEM[v], pmap[[v]][[as.character(p)]], t)], na.rm = FALSE)
  for (v in c("B", "L", "C")) {
    b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
    for (t in 1:4) for (p in 1:3)
      d[[sprintf("%s%d_%d", v, t, p)]] <- d[[sprintf("%s%d_%d", v, t, p)]] / b
  }
  d
})

## Section 5's model syntax written as a function of the construct set. With
## V = c("B", "L", "C") it returns Section 5's `syn_pooled` character for
## character. fix_ri fixes a random-intercept variance (and its covariances) to
## zero, the remedy Sections 3 and 7 use when a solution is inadmissible.
s18_lab <- function(y, x, t) if (y == x && t %in% c(1, 2)) "AR12" else paste0("T", t)
s18_syntax <- function(V, fix_ri = character(0)) {
  s <- c()
  for (v in V) {
    for (t in 1:4)
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
  }
  for (v in fix_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1], if (any(q %in% fix_ri)) "0*" else "", q[2]))
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b, fix_ri))
  for (t in 2:4) {
    for (y in V) {
      tm <- vapply(V, function(x)
        sprintf("k%s_%s%s*w%s%d", s18_lab(y, x, t - 1), y, x, x, t - 1), character(1))
      s <- c(s, paste0("w", y, t, " ~ ", paste(tm, collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  ## the pooled counterpart, as in Section 5: every lagged path equal across
  ## the three transitions
  gsub("k(T[123]|AR12)_", "kALL_", paste(s, collapse = "\n"))
}

## Fit one pooled RI-CLPM and collect what the supplement reports. Lagged paths
## are read exactly as Section 5 reads them: the standardized estimate of the
## first occurrence of each pooled label (the Session 1 -> 2 transition), with
## p unadjusted, as in main-text Figure 2.
s18_riclpm_one <- function(V, model, fix_ri = character(0)) {
  warn <- character(0)
  fit <- withCallingHandlers(
    sem(s18_syntax(V, fix_ri), data = s18_pd, missing = "fiml", estimator = "ML"),
    warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") })
  S <- lavInspect(fit, "cov.lv"); S <- (S + t(S)) / 2
  ev <- min(Re(eigen(S, only.values = TRUE)$values))
  pc <- suppressWarnings(lavInspect(fit, "post.check"))
  ok <- isTRUE(lavInspect(fit, "converged")) && ev > -1e-6 && isTRUE(pc)
  sp <- standardizedSolution(fit)
  kp <- sp[grepl("^kALL_", sp$label) & sp$op == "~", ]
  kp <- kp[!duplicated(kp$label), ]
  kp$type <- ifelse(substr(kp$label, 6, 6) == substr(kp$label, 7, 7),
                    "autoregression", "cross-lag")
  paths <- data.frame(predictor = unname(S18_NM[substr(kp$label, 7, 7)]),
                      outcome = unname(S18_NM[substr(kp$label, 6, 6)]), type = kp$type,
                      beta = kp$est.std, se = kp$se, ci_lower = kp$ci.lower,
                      ci_upper = kp$ci.upper, p = kp$pvalue)
  w <- sp[sp$op == "~~" & grepl("^w[BLC][1-4]$", sp$lhs) &
          grepl("^w[BLC][1-4]$", sp$rhs) & sp$lhs != sp$rhs, ]
  same <- data.frame(session = as.integer(substr(w$lhs, 3, 3)),
                     construct_1 = unname(S18_NM[substr(w$lhs, 2, 2)]),
                     construct_2 = unname(S18_NM[substr(w$rhs, 2, 2)]),
                     r = w$est.std, se = w$se, ci_lower = w$ci.lower,
                     ci_upper = w$ci.upper, p = w$pvalue)
  ri <- subset(parameterEstimates(fit), op == "~~" & lhs == rhs & grepl("^RI", lhs))
  fm <- if (isTRUE(lavInspect(fit, "converged")))
          fitMeasures(fit, c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr"))
        else c(chisq = NA_real_, df = NA_real_, pvalue = NA_real_, cfi = NA_real_,
               tli = NA_real_, rmsea = NA_real_, srmr = NA_real_)
  cat(sprintf("\n%s  [%s%s]\n", model, paste(S18_NM[V], collapse = ", "),
              if (length(fix_ri)) paste0("; ", S18_NM[fix_ri], " random intercept fixed to zero") else ""))
  cat(sprintf("  N = %d; converged %s; admissible %s (min eigenvalue of the latent covariance matrix %.1e)\n",
              lavInspect(fit, "ntotal"), lavInspect(fit, "converged"), ok, ev))
  cat(sprintf("  chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f\n",
              fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]], fm[["rmsea"]], fm[["srmr"]]))
  cat(sprintf("  random-intercept variances: %s\n",
              paste(sprintf("%s %.3f (p %s)", S18_NM[substr(ri$lhs, 3, 3)], ri$est,
                            s18_p(ri$pvalue)), collapse = "; ")))
  if (length(warn)) cat(paste0("  lavaan warning: ", unique(warn), "\n"), sep = "")
  list(fit = fit, model = model, V = V, fix_ri = fix_ri, admissible = ok, min_ev = ev,
       n = lavInspect(fit, "ntotal"), fm = fm, paths = paths, same = same, ri = ri,
       warnings = unique(warn))
}

## If a solution is inadmissible, fix the random intercept whose between-person
## variance is least determined (largest p) to zero and refit, which is the rule
## Section 3 applies to its four-construct model.
s18_riclpm <- function(V, model) {
  a <- s18_riclpm_one(V, model)
  if (a$admissible) return(a)
  drop <- substr(a$ri$lhs[which.max(a$ri$pvalue)], 3, 3)
  cat(sprintf("  -> inadmissible; refitting with the %s random intercept fixed to zero\n",
              S18_NM[drop]))
  b <- s18_riclpm_one(V, model, fix_ri = drop)
  lr <- lavTestLRT(b$fit, a$fit)
  cat(sprintf("  LRT for fixing it: chi2(%d) = %.2f, p = %.4f\n",
              lr$`Df diff`[2], lr$`Chisq diff`[2], lr$`Pr(>Chisq)`[2]))
  b
}

s18_rc <- list(joint = s18_riclpm(c("B", "L", "C"), "JOINT (Section 5 pooled model)"),
               L     = s18_riclpm(c("B", "L"),      "PROBABILITY ALONE"),
               C     = s18_riclpm(c("B", "C"),      "COST ALONE"))
cat("\nJoint model:\n")
s18_check("h2_v43_pooled_lagged.csv", s18_rc$joint$paths, c("predictor", "outcome"),
          c("beta", "se", "ci_lower", "ci_upper", "p"))

s18_riclpm_out <- bind_rows(lapply(names(s18_rc), function(k) {
  a <- s18_rc[[k]]
  info <- data.frame(model = c(joint = "joint", L = "probability alone", C = "cost alone")[[k]],
                     constructs = paste(S18_NM[a$V], collapse = " + "),
                     ri_fixed_to_zero = if (length(a$fix_ri)) S18_NM[a$fix_ri] else "none",
                     admissible = a$admissible, min_eigenvalue = a$min_ev, n = a$n,
                     chisq = a$fm[["chisq"]], df = a$fm[["df"]], cfi = a$fm[["cfi"]],
                     tli = a$fm[["tli"]], rmsea = a$fm[["rmsea"]], srmr = a$fm[["srmr"]])
  bind_rows(
    cbind(info, row_type = "lagged path (pooled)", session = NA_integer_, a$paths),
    cbind(info, row_type = "same-session within-person r",
          data.frame(session = a$same$session, predictor = a$same$construct_1,
                     outcome = a$same$construct_2, type = "covariance",
                     beta = a$same$r, se = a$same$se, ci_lower = a$same$ci_lower,
                     ci_upper = a$same$ci_upper, p = a$same$p)))
}))
write.csv(s18_riclpm_out, "csv/s18_single_appraisal_riclpm.csv", row.names = FALSE)


## ###########################################################################
## PART 2. HYBRID MODEL OF NEXT-SESSION ANXIETY, EACH APPRAISAL ALONE
## ###########################################################################
s18_hdr("PART 2  Hybrid model of next-session anxiety (main-text Table 1), each appraisal alone")

## Data built exactly as in Section 13 PART 4: one row per transition, every
## predictor z-scored over the transition file, then rows missing the outcome
## or any of the joint model's predictors dropped. The single-appraisal models
## use these same rows.
s18_gcol <- function(stem, s) s18_raw[[sprintf(stem, s)]]
s18_trans <- bind_rows(lapply(1:3, function(s) tibble(
  pid = s18_raw$participant_id,
  entry_L = s18_gcol("pcq_pre_likelihood_p%d_total", s),
  entry_C = s18_gcol("pcq_pre_consequences_p%d_total", s),
  entry_B = s18_gcol("bsam_pre_speech_total_p%d", s) * 6,
  post_L  = s18_gcol("pcq_post_likelihood_p%d_total", s),
  post_C  = s18_gcol("pcq_post_consequences_p%d_total", s),
  next_L  = s18_gcol("pcq_pre_likelihood_p%d_total", s + 1),
  next_C  = s18_gcol("pcq_pre_consequences_p%d_total", s + 1),
  y       = s18_gcol("bsam_pre_speech_total_p%d", s + 1) * 6))) |>
  mutate(in_L = post_L - entry_L, in_C = post_C - entry_C,
         ax_L = next_L - post_L, ax_C = next_C - post_C)
S18_ZC <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
s18_dn <- s18_trans |> mutate(across(all_of(S18_ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(S18_ZC))
S18_LAB <- c(in_L = "PCQ-Probability, in-session change",
             in_C = "PCQ-Cost, in-session change",
             ax_L = "PCQ-Probability, across-session change",
             ax_C = "PCQ-Cost, across-session change",
             entry_L = "PCQ-Probability, pre-speech level",
             entry_C = "PCQ-Cost, pre-speech level")

## The reported hybrid, as a function of the focal appraisal terms: each split
## into a participant mean and a participant-mean-centered deviation, the lagged
## outcome left undecomposed, beta = b / SD(outcome), BH across the focal terms.
s18_hybrid <- function(focal, model) {
  dh <- s18_dn |> group_by(pid) |>
    mutate(across(all_of(focal), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                  .names = "{.col}_{.fn}")) |> ungroup()
  rhs <- paste(c("entry_B", paste0(focal, "_btw"), paste0(focal, "_wth")), collapse = " + ")
  fit <- lmer(as.formula(paste("y ~", rhs, "+ (1 | pid)")), dh, REML = FALSE, control = S18_CTL)
  ysd <- sd(s18_dn$y, na.rm = TRUE)
  td <- broom.mixed::tidy(fit, effects = "fixed", conf.int = TRUE)
  foc <- td[grepl("_(btw|wth)$", td$term), ]
  foc$p_BH <- p.adjust(foc$p.value, "BH")
  tab <- foc |>
    transmute(predictor = unname(S18_LAB[sub("_(btw|wth)$", "", term)]),
              component = ifelse(grepl("_btw$", term), "between", "within"),
              b = estimate, se = std.error, ci_low = conf.low, ci_high = conf.high,
              beta = estimate / ysd, p = p.value, p_BH = p_BH) |>
    arrange(match(predictor, S18_LAB), component)
  ar <- td[td$term == "entry_B", ]
  own <- s18_trans |> mutate(across(all_of(S18_ZC), ~ as.numeric(scale(.)))) |>
    drop_na(y, entry_B, all_of(focal))
  cat(sprintf("\n%s: %d transitions, %d participants; singular fit %s\n",
              model, nrow(dh), n_distinct(dh$pid), isSingular(fit)))
  if (length(focal) < length(S18_LAB))
    cat(sprintf("  (requiring only this model's own variables would give %d transitions, %d participants)\n",
                nrow(own), n_distinct(own$pid)))
  cat(sprintf("  autoregressive control (entry_B): b = %.3f, beta = %.3f\n",
              ar$estimate, ar$estimate / ysd))
  list(fit = fit, table = tab, n = nrow(dh), n_pid = n_distinct(dh$pid),
       ar = data.frame(predictor = "State anxiety, pre-speech (undecomposed control)",
                       component = "undecomposed", b = ar$estimate, se = ar$std.error,
                       ci_low = ar$conf.low, ci_high = ar$conf.high, beta = ar$estimate / ysd,
                       p = ar$p.value, p_BH = NA_real_))
}
s18_hy <- list(joint = s18_hybrid(c("in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C"),
                                  "JOINT (Section 13 PART 4)"),
               L     = s18_hybrid(c("in_L", "ax_L", "entry_L"), "PROBABILITY ALONE"),
               C     = s18_hybrid(c("in_C", "ax_C", "entry_C"), "COST ALONE"))
cat("\nJoint model:\n")
s18_check("v43_table1c_decomposition.csv", s18_hy$joint$table, c("predictor", "component"),
          c("b", "se", "ci_low", "ci_high", "beta", "p", "p_BH"))
s18_hybrid_out <- bind_rows(lapply(names(s18_hy), function(k)
  cbind(model = c(joint = "joint", L = "probability alone", C = "cost alone")[[k]],
        n_transitions = s18_hy[[k]]$n, n_participants = s18_hy[[k]]$n_pid,
        bind_rows(s18_hy[[k]]$table, s18_hy[[k]]$ar))))
write.csv(s18_hybrid_out, "csv/s18_single_appraisal_hybrid.csv", row.names = FALSE)


## ###########################################################################
## PART 3. CLINICAL-OUTCOME MODELS, EACH APPRAISAL ALONE
## ###########################################################################
s18_hdr("PART 3  Clinical-outcome models (main-text Table 2), each appraisal alone")

## Person-level predictors and pred_sd_person built exactly as in Section 1.
s18_pn <- function(x) readr::parse_number(as.character(x), na = c("", "NA", "NaN"))
s18_pm <- local({
  r <- s18_raw |> mutate(across(matches("^(pcq_|bfoes_|psas_|lsas_|oasis_)"), s18_pn))
  g <- function(w, k, s) r[[sprintf("pcq_%s_%s_p%d_total", w, k, s)]]
  x <- tibble(participant_id = r$participant_id)
  for (s in 1:4) {
    x[[paste0("L_in_", s)]] <- g("post", "likelihood", s)   - g("pre", "likelihood", s)
    x[[paste0("C_in_", s)]] <- g("post", "consequences", s) - g("pre", "consequences", s)
  }
  for (s in 1:3) {
    x[[paste0("L_ax_", s)]] <- g("pre", "likelihood", s + 1)   - g("post", "likelihood", s)
    x[[paste0("C_ax_", s)]] <- g("pre", "consequences", s + 1) - g("post", "consequences", s)
  }
  x |> rowwise() |>
    mutate(L_in_mean = mean(c(L_in_1, L_in_2, L_in_3, L_in_4), na.rm = TRUE),
           C_in_mean = mean(c(C_in_1, C_in_2, C_in_3, C_in_4), na.rm = TRUE),
           L_ax_mean = mean(c(L_ax_1, L_ax_2, L_ax_3),         na.rm = TRUE),
           C_ax_mean = mean(c(C_ax_1, C_ax_2, C_ax_3),         na.rm = TRUE)) |>
    ungroup() |>
    select(participant_id, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean) |>
    mutate(across(c(L_in_mean, C_in_mean, L_ax_mean, C_ax_mean),
                  ~ ifelse(is.nan(.), NA_real_, .)))
})
S18_PSD <- vapply(c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean"),
                  function(v) sd(s18_pm[[v]], na.rm = TRUE), numeric(1))
S18_H3 <- list(bfoes = c("t1", "t4", "t5", "t6", "t7"),
               psas  = c("t1", "t4", "t5", "t6", "t7"),
               lsas  = c("t1", "t4", "t5", "t7"),
               oasis = c("t1", "t4", "t5", "t7"))
S18_PRED <- list(joint = c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean"),
                 L = c("L_in_mean", "L_ax_mean"), C = c("C_in_mean", "C_ax_mean"))

## The analysis frame of fit_h3: long outcome x occasion, joined to the person
## means, rows missing the outcome or any of the four joint predictors dropped.
s18_h3_frame <- function(o, tps) {
  d <- tibble(participant_id = s18_raw$participant_id)
  for (tp in tps) d[[tp]] <- s18_pn(s18_raw[[sprintf("%s_total_p%s", o, substring(tp, 2))]])
  d <- d |> pivot_longer(-participant_id, names_to = "time_f", values_to = "y") |>
    filter(!is.na(y)) |>
    inner_join(s18_pm, by = "participant_id") |>
    drop_na(y, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean)
  d$time_f <- relevel(factor(d$time_f, levels = tps), ref = "t1")
  d
}
## fit_h3's random-effects rule: try a random slope for time and fall back to
## a random intercept if that fit is singular (or fails).
s18_h3_re <- function(d, preds) {
  fixed <- paste0("y ~ time_f * (", paste(preds, collapse = " + "), ")")
  fit_rs <- tryCatch(suppressMessages(suppressWarnings(
    lmer(as.formula(paste0(fixed, " + (time_f | participant_id)")), data = d,
         REML = FALSE, control = S18_CTL))), error = function(e) NULL)
  if (!is.null(fit_rs) && !lme4::isSingular(fit_rs, tol = 1e-4))
    "(time_f | participant_id)" else "(1 | participant_id)"
}
## fit_h3 with the appraisal set as an argument. The joint model takes its
## random effects from fit_h3's rule; the single-appraisal models are given the
## joint model's structure, so that only the fixed part differs.
s18_h3 <- function(o, d, preds, model, re) {
  fixed <- paste0("y ~ time_f * (", paste(preds, collapse = " + "), ")")
  fit <- lmer(as.formula(paste0(fixed, " + ", re)), data = d, REML = FALSE, control = S18_CTL)
  td <- broom.mixed::tidy(fit, effects = "fixed", conf.int = TRUE)
  td <- td[grepl(paste0("^time_ft.*:(", paste(preds, collapse = "|"), ")$"), td$term), ]
  td$p_FDR <- p.adjust(td$p.value, method = "BH")
  ysd <- sd(model.response(model.frame(fit)), na.rm = TRUE)
  mech <- sub("^time_ft[0-9]+:", "", td$term)
  data.frame(model = model, outcome = o,
             time = sub(":.*", "", sub("^time_f", "", td$term)), mech = mech,
             estimate = td$estimate, std.error = td$std.error,
             conf.low = td$conf.low, conf.high = td$conf.high,
             p.value = td$p.value, p_FDR = td$p_FDR,
             std_beta = td$estimate * S18_PSD[mech] / ysd,
             random_effects = re, n_rows = nrow(d), n_pid = n_distinct(d$participant_id),
             row.names = NULL)
}
s18_cl <- bind_rows(lapply(names(S18_H3), function(o) {
  d <- s18_h3_frame(o, S18_H3[[o]])
  j <- s18_h3(o, d, S18_PRED$joint, "joint", re = s18_h3_re(d, S18_PRED$joint))
  own <- vapply(c("L", "C"), function(k) {
    dk <- tibble(participant_id = s18_raw$participant_id)
    for (tp in S18_H3[[o]]) dk[[tp]] <- s18_pn(s18_raw[[sprintf("%s_total_p%s", o, substring(tp, 2))]])
    dk <- dk |> pivot_longer(-participant_id, values_to = "y") |> filter(!is.na(y)) |>
      inner_join(s18_pm, by = "participant_id") |> drop_na(y, all_of(S18_PRED[[k]]))
    sprintf("%d rows/%d participants, random-slope rule gives %s", nrow(dk),
            n_distinct(dk$participant_id), s18_h3_re(d, S18_PRED[[k]]))
  }, character(1))
  cat(sprintf("  %-6s %d rows, %d participants; random effects %s (the joint model's, used for all three)\n",
              o, nrow(d), n_distinct(d$participant_id), j$random_effects[1]))
  cat(sprintf("         probability alone on its own variables: %s\n", own[["L"]]))
  cat(sprintf("         cost alone on its own variables:        %s\n", own[["C"]]))
  bind_rows(j,
            s18_h3(o, d, S18_PRED$L, "probability alone", re = j$random_effects[1]),
            s18_h3(o, d, S18_PRED$C, "cost alone",        re = j$random_effects[1]))
})) |>
  mutate(appraisal = ifelse(grepl("^L_", mech), "probability", "cost"),
         interval = ifelse(grepl("_in_", mech), "in-session", "across-session")) |>
  arrange(match(model, c("joint", "probability alone", "cost alone")), outcome, time, mech)
cat("\nJoint models:\n")
s18_check("table2_h3_primary_outcomes.csv",
          s18_cl[s18_cl$model == "joint", ], c("outcome", "time", "mech"),
          c("estimate", "std.error", "conf.low", "conf.high", "p.value", "p_FDR", "std_beta"))
write.csv(s18_cl, "csv/s18_single_appraisal_clinical.csv", row.names = FALSE)


## ###########################################################################
## COMPACT COMPARISON: JOINT AGAINST ALONE
## ###########################################################################
s18_hdr("Section 18 summary  Each appraisal's association, entered jointly and alone")

cat("\n--- Panel model, pooled lagged paths (standardized; p unadjusted) ---\n")
s18_get <- function(a, x, y) a$paths[a$paths$predictor == S18_NM[x] & a$paths$outcome == S18_NM[y], ]
s18_row <- function(lab, x, y, k) {
  j <- s18_get(s18_rc$joint, x, y); s <- s18_get(s18_rc[[k]], x, y)
  f <- function(z) sprintf("%s (p %s)", s18_b(z$beta), s18_p(z$p))
  data.frame(path = lab, joint = f(j), alone = f(s))
}
s18_rng <- function(a, x) {
  z <- a$same[a$same$construct_1 == S18_NM["B"] & a$same$construct_2 == S18_NM[x], ]
  sprintf("%.2f to %.2f", min(z$r), max(z$r))
}
print(rbind(
  s18_row("Probability -> next anxiety", "L", "B", "L"),
  s18_row("Anxiety -> next probability", "B", "L", "L"),
  s18_row("Cost -> next anxiety",        "C", "B", "C"),
  s18_row("Anxiety -> next cost",        "B", "C", "C"),
  s18_row("Anxiety AR (probability model)", "B", "B", "L"),
  s18_row("Anxiety AR (cost model)",        "B", "B", "C"),
  s18_row("Probability AR",              "L", "L", "L"),
  s18_row("Cost AR",                     "C", "C", "C"),
  data.frame(path = "Same-session r, anxiety-probability",
             joint = s18_rng(s18_rc$joint, "L"), alone = s18_rng(s18_rc$L, "L")),
  data.frame(path = "Same-session r, anxiety-cost",
             joint = s18_rng(s18_rc$joint, "C"), alone = s18_rng(s18_rc$C, "C"))),
  row.names = FALSE, right = FALSE)
for (k in names(s18_rc)) with(s18_rc[[k]], cat(sprintf(
  "  %-34s chi2(%d) = %.2f, CFI = %.3f, RMSEA = %.3f, SRMR = %.3f, admissible %s%s\n",
  model, fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["rmsea"]], fm[["srmr"]], admissible,
  if (length(fix_ri)) paste0(" (", S18_NM[fix_ri], " RI fixed to zero)") else "")))

cat("\n--- Hybrid model of next-session anxiety (standardized beta, unadjusted p) ---\n")
s18_hj <- s18_hy$joint$table
s18_ha <- bind_rows(s18_hy$L$table, s18_hy$C$table)
s18_m  <- match(paste(s18_hj$predictor, s18_hj$component), paste(s18_ha$predictor, s18_ha$component))
print(data.frame(predictor = sub("^PCQ-", "", s18_hj$predictor), component = s18_hj$component,
                 joint = sprintf("%s (p %s)", s18_b(s18_hj$beta), s18_p(s18_hj$p)),
                 alone = sprintf("%s (p %s)", s18_b(s18_ha$beta[s18_m]), s18_p(s18_ha$p[s18_m])),
                 ratio = sprintf("%.2f", s18_hj$beta / s18_ha$beta[s18_m])),
      row.names = FALSE, right = FALSE)
cat(sprintf("  %d transitions, %d participants in all three models. ratio = joint / alone.\n",
            s18_hy$joint$n, s18_hy$joint$n_pid))

cat("\n--- Clinical outcomes: standardized time x appraisal interactions ---\n")
s18_cs <- s18_cl |>
  mutate(model = ifelse(model == "joint", "joint", "alone")) |>
  group_by(outcome, appraisal, model) |>
  summarise(k = n(), beta_min = min(std_beta), beta_max = max(std_beta),
            n_p05 = sum(p.value < .05), n_BH05 = sum(p_FDR < .05), .groups = "drop")
s18_cw <- s18_cs |>
  mutate(cell = sprintf("%.2f to %.2f; p<.05 %d/%d; BH %d/%d",
                        beta_min, beta_max, n_p05, k, n_BH05, k)) |>
  select(outcome, appraisal, model, cell) |>
  pivot_wider(names_from = model, values_from = cell) |>
  arrange(match(outcome, names(S18_H3)), desc(appraisal))
print(as.data.frame(s18_cw[, c("outcome", "appraisal", "joint", "alone")]),
      row.names = FALSE, right = FALSE)
s18_tot <- s18_cs |> group_by(appraisal, model) |>
  summarise(k = sum(k), n_p05 = sum(n_p05), n_BH05 = sum(n_BH05), .groups = "drop") |>
  arrange(desc(appraisal), desc(model))
for (i in seq_len(nrow(s18_tot))) cat(sprintf(
  "  %-11s %-5s  %2d of %d interactions p < .05, %2d survive BH within outcome\n",
  s18_tot$appraisal[i], s18_tot$model[i], s18_tot$n_p05[i], s18_tot$k[i], s18_tot$n_BH05[i]))

cat("\nWrote csv/s18_single_appraisal_riclpm.csv, csv/s18_single_appraisal_hybrid.csv,\n")
cat("csv/s18_single_appraisal_clinical.csv\n")

## end of Section 18




## ===========================================================================
cat("\n", strrep("=", 78), "\n", sep = "")
cat("Aim 1 values are printed in full by Section 1 above. Main-text Table 2 is the\n")
cat("standardized time x appraisal interaction block of that output, exported to\n")
cat("csv/table2_h3_primary_outcomes.csv, which this run wrote, and the\n")
cat("supplement's complete-coefficient table is its counterpart.\n")
cat(strrep("=", 78), "\n", sep = "")

cat(sprintf("\nTotal run time: %.1f minutes\n",
            as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
writeLines(capture.output(sessionInfo()), "sessionInfo_v43_reproduction.txt")
cat("\nSession info written to sessionInfo_v43_reproduction.txt\n")
