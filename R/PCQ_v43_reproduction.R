## =============================================================================
## PCQ v43 - REPRODUCTION SCRIPT
## Manuscript: PCQ_manuscript_JCCP_v43_BLINDED.docx
## Supplement: PCQ_Supplement_JCCP_v43_BLINDED.docx
## =============================================================================
## This one file reproduces every number in the Results, every main-text table and
## figure, and every supplement table. It sources no other file.
##
## HOW TO RUN
##   From the project folder (the folder that holds R/ and data/):
##       Rscript R/PCQ_v43_reproduction.R
##   Or open this file in RStudio, set the working directory to the project folder
##   (Session > Set Working Directory), and run it top to bottom or line by line
##   with Ctrl+Enter (Cmd+Enter on a Mac). Run the sections in order: later sections
##   use objects and .rds files that earlier sections create.
##
## DATA      data/pcq_analysis_public.csv. To use a file elsewhere, set the
##           environment variable PCQ_DATA_PATH to its location. The file holds the
##           item-level responses as well as the scale totals.
## PACKAGES  R >= 4.3 with readr, readxl, dplyr, tidyr, purrr, tibble, lme4, lmerTest,
##           broom.mixed, emmeans, car, ggplot2, lavaan, MissMech, and MASS (ships
##           with R).
## RUNTIME   About 10-15 minutes on a laptop.
## OUTPUT    Tables go to csv/, figures to figures/, and one summary graph per section
##           to figures/summary/. Fitted lavaan models are cached as .rds files.
##
## -----------------------------------------------------------------------------
## CONVENTIONS
## -----------------------------------------------------------------------------
## INTERVAL       The span a change score covers: in-session (pre- to post-speech),
##                across-session (post-speech to the next session's pre-speech), and
##                follow-up (end of treatment to the 2-week follow-up).
## COST           The PCQ-Cost subscale (the instrument calls it Consequences). Data
##                columns still say "consequences" for cost and "likelihood" for
##                probability.
## SIGN           Change = later minus earlier. For PCQ and BSAM (state anxiety) a
##                negative change is improvement; for PANAS-PA (positive affect) a
##                positive change is improvement.
## TRAJECTORY MODEL       Aim 1 Model 1: score ~ time x subscale, eight treatment
##                        assessments.
## INTERVAL-LEVEL MODEL   Aim 1 Model 2 (primary): change score ~ interval x subscale.
## AIMS           Aim 1 Trajectories of PCQ change across treatment; Aim 2 Directional
##                coupling of appraisals and affect across sessions; Aim 3
##                Longitudinal trajectories of clinical outcomes.
## h1_/h2_/h3_    Object prefixes (and "H1/H2/H3" in printed headings) mean Aim 1/2/3.
##                The preregistration numbers differently (its H1b = Aim 1, H4 = Aim 2,
##                H2 = Aim 3); those labels appear only in supplement S1.
## MULTIPLICITY   Benjamini-Hochberg (BH) correction within each clinical outcome for
##                the time x appraisal interactions. Panel-model lagged paths and
##                main-text Table 1 are reported unadjusted (Section 13 writes BH
##                values for Table 1 to its CSV for reference only).
## CONDITION      No main-text model contains condition; the three active arms are
##                pooled. Condition enters only in Sections 9 and 9b.
## STANDARDIZATION  A standardized time x appraisal interaction = b x SD of the
##                predictor over participants (full sample; pred_sd_person, Section 1)
##                / SD of the outcome over the analysis frame. Aim 1 contrasts are in
##                raw PCQ points (Section 1 also refits them in baseline-SD units).
## PANEL MODELS   Each random intercept covaries with its own construct's Session 1
##                within-person component (Andersen, 2022; switch FREE_RI_T1_OWN in the
##                setup). Used by every RI-CLPM, not by the latent curve models.
##
## -----------------------------------------------------------------------------
## SECTION MAP (what each section produces)
## -----------------------------------------------------------------------------
##  1  Aim 1 trajectory and interval-level models (main-text Figure 1); unconditional
##     ICCs (PCQ: Results; clinical outcomes: supplement S5); Aim 3 clinical-outcome
##     models (main-text Table 2; supplement Tables S9, S10, S12). Defines
##     pred_sd_person and counts the cartoon-audience alternative (Method).
##  2  PCQ dimensionality at all nine occasions: one factor against two, under MLR and
##     WLSMV, plus a descriptive bifactor model. Results; supplement S3, Table S4.
##  3  Aim 2 companion: four-construct RI-CLPM adding positive affect. Supplement S4.1
##     (Table S6), S4.3 (Table S8), S7.
##  4  Longitudinal measurement invariance of PCQ, BSAM and PANAS-PA over the four
##     pre-speech occasions. Supplement S8.
##  5  Four-occasion Aim 2 panel model (pre-speech assessments only): three-construct
##     RI-CLPM with lagged paths equal across transitions, its transition-specific counterpart, the
##     equality tests, the initial-condition specifications, and the indirect path
##     from cost through probability to anxiety. Supplement S11; S12, Table S14.
##  6  Aim 2, second part: nested multilevel models of next-session pre-speech state
##     anxiety. Supplement S10.
##  7  Path diagrams of the four-occasion panel model and its companions, and
##     supplement Figure S2 (figure_s2_fourconstruct.png). Main-text Figure 2 (the
##     eight-assessment model) is drawn by PCQ_v43_lag_specific_model.R.
##  8  Shared measurement layer for the eight-occasion models, and the drop-one test.
##     Supplement S4.2 (Table S7).
##  9  Condition sensitivity: every main-text model refitted with condition crossed
##     with its focal predictors; the primary panel model with condition as a
##     time-invariant covariate; analytic-sample accounting and missing-data
##     evidence. Supplement S6, Table S11.
##  9b Condition as an effect-coded covariate on the random intercepts, the
##     multiple-group test of equal latent change across arms, and the multiple-group
##     RI-CLPM. Supplement S6.2 and S6.4.
## 10  Disattenuated version of the nested model. Supplement S10.
## 11  Achieved precision (supplement S9), direct coefficient comparisons and general
##     dominance percentages (supplement S10, Table S12).
## 12  Shows that the two reciprocal directions are not jointly identified in a
##     multilevel framework. Not reported in the paper; kept for transparency.
## 13  RI-CLPM equality-constraint sequence (S11, S12; Tables S13, S14), condition
##     decomposed (S6), pre- and post-speech measurement invariance (S13, Table S15),
##     the within and between decomposition that is main-text Table 1 (S14, Table
##     S16), clinical-outcome specificity, retention and attrition (S15, S16; Tables
##     S17-S19).
## 14  Function of time, the LCM-SR family, the between-person component. Supplement
##     S4.4 and S4.5.
## 15  Missing-data mechanism: nonparametric MCAR tests (Jamshidian et al., 2014) over
##     every repeated-measure family, 100 imputations each; writes
##     data/pcq_analysis_no_cartoon.csv. Supplement S17.1, Table S20. Skipped when
##     PCQ_SENSITIVITY=1.
## 16  Results checklist: every value quoted in the Results, recomputed and printed
##     beside the sentence it belongs to.
## 17  Complete-case comparison table (supplement S17.2, Table S21). Skipped, with a
##     printed note, until the sensitivity pass below exists.
## 18  Single-appraisal models: the primary panel model, the hybrid model of
##     next-session anxiety (main-text Table 1) and the clinical-outcome models
##     (main-text Table 2), each refitted with probability alone and cost alone.
##     Supplement S18, Table S22.
##
## -----------------------------------------------------------------------------
## COMPLETE-CASE SENSITIVITY (supplement S17): a second pass of this same file on the
## filtered data file the first pass writes. From the project folder:
##
##     Rscript R/PCQ_v43_reproduction.R
##     mkdir -p sens_no_cartoon && cp R/PCQ_v43_reproduction.R sens_no_cartoon/
##     mkdir -p sens_no_cartoon/data && cp data/pcq_analysis_no_cartoon.csv sens_no_cartoon/data/
##     cd sens_no_cartoon && PCQ_SENSITIVITY=1 \
##         PCQ_DATA_PATH=data/pcq_analysis_no_cartoon.csv \
##         Rscript PCQ_v43_reproduction.R && cd ..
##     Rscript R/PCQ_v43_reproduction.R    # Section 17 now writes the table
##
## Nothing is re-implemented for the sensitivity: it is the same code on a smaller
## sample.
## =============================================================================


## =============================================================================
## SETUP. Packages, data checks, shared settings
## =============================================================================
## What it does : checks packages and the data file, loads the packages, defines the
##                summary-graph helper, and verifies the data file's integrity.
## Produces     : the folders csv/ and figures/; FREE_RI_T1_OWN and ri_t1() for the
##                panel models; PAL_SUMMARY and save_summary() for the summary graphs.
## Needs        : data file only

## ---- 0.1 Start the clock and set the console width ---------------------------
t_start <- Sys.time()
options(width = 100)

## ---- 0.2 Check that every package is installed --------------------------------
.need <- c("readr", "dplyr", "tidyr", "purrr", "tibble", "lme4", "lmerTest",
           "broom.mixed", "emmeans", "car", "ggplot2", "readxl", "lavaan", "MissMech")
.miss <- .need[!sapply(.need, requireNamespace, quietly = TRUE)]
if (length(.miss)) stop("install these packages first: ", paste(.miss, collapse = ", "))

## ---- 0.3 Locate the data file and check it has item-level columns -------------
.data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
if (!file.exists(.data_path))
  stop("data file not found: ", .data_path,
       "\nSet PCQ_DATA_PATH to its location.")
.hdr <- names(readr::read_csv(.data_path, n_max = 0, show_col_types = FALSE))
.has_items <- any(grepl("^pcq_pre_likelihood_[0-9]+_p1$", .hdr))  # PCQ items present?
.has_fu    <- "pcq_pre_likelihood_1_p5" %in% .hdr                  # follow-up items?
cat(sprintf("Data: %s\n  %d columns; item-level responses %s; follow-up items %s\n  R %s; lavaan %s\n",
            .data_path, length(.hdr),
            if (.has_items) "present" else "ABSENT - Sections 2-5 will stop",
            if (.has_fu) "present" else "ABSENT - Section 2 will report 8 occasions",
            getRversion(), utils::packageVersion("lavaan")))
if (!.has_items) stop("item columns are required from Section 2 onward")

## ---- 0.4 Load the packages ----------------------------------------------------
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

## Colours used in every summary graph
PAL_SUMMARY <- c(Probability = "#D55E00", Cost = "#0072B2", `State anxiety` = "#009E73",
                 `Positive affect` = "#CC79A7", Neutral = "#7F7F7F")

## Save a section's summary graph to figures/summary/ and show it in the Plots pane
save_summary <- function(plot, file, width = 8, height = 5) {
  dir.create("figures/summary", recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path("figures/summary", file), plot,
                  width = width, height = height, dpi = 200)
  print(plot)
  invisible(plot)
}

## ---- 0.5 Data integrity check -------------------------------------------------
## Stops if a scale total is outside its possible range, if a stored PCQ, BSAM or
## PANAS-PA total disagrees with its items, or if a speech-linked state measure is
## present at a session where the cartoon-audience alternative was chosen.
## data/data_corrections_v43.csv lists every cell the data file corrects
## (participant, column, original value, corrected value, reason).
.ic_dat <- readr::read_csv(.data_path, show_col_types = FALSE)

## Possible range of each scale total (BSAM and PANAS-PA are stored as item means)
.ic_rng <- list(
  "^pcq_(pre|post)_(likelihood|consequences)_p[0-9]_total$" = c(7, 35),
  "^bsam_(pre|post)_speech_total_p[0-9]$" = c(1, 4),
  "^panas_(pre|post)_total_p[0-9]$"       = c(1, 5),
  "^bfoes_total_p[0-9]$" = c(16, 80),
  "^bfoes_fne_p[0-9]$"   = c(4, 20),
  "^bfoes_fpe_p[0-9]$"   = c(7, 35),
  "^bfoes_ivfe_p[0-9]$"  = c(5, 25),
  "^psas_total_p[0-9]$"  = c(17, 85),
  "^lsas_total_p[0-9]$"  = c(0, 144),
  "^oasis_total_p[0-9]$" = c(0, 20))

## Range check: loop over every scale pattern and every column that matches it
for (.ic_p in names(.ic_rng)) for (.ic_v in grep(.ic_p, names(.ic_dat), value = TRUE)) {
  .ic_x <- suppressWarnings(as.numeric(.ic_dat[[.ic_v]]))
  if (any(.ic_x < .ic_rng[[.ic_p]][1] | .ic_x > .ic_rng[[.ic_p]][2], na.rm = TRUE))
    stop("data integrity: out-of-range value in ", .ic_v)
}

## Helper: stop if the stored `total` column differs from f() applied to its `items`
## (sum for PCQ, item mean for BSAM and PANAS-PA). Skips scales absent from the file.
.ic_items <- function(total, items, f) {
  if (!all(c(total, items) %in% names(.ic_dat))) return(invisible())
  .t <- .ic_dat[[total]]
  .r <- apply(as.matrix(.ic_dat[, items]), 1, f)
  .bad <- xor(is.na(.t), is.na(.r)) | (!is.na(.t) & !is.na(.r) & abs(.t - .r) > 1e-6)
  if (any(.bad)) stop("data integrity: ", total, " disagrees with its items in ",
                      sum(.bad), " rows")
}
## Helper: item mean that is NA (not NaN) when every item is missing
.ic_mean <- function(z) if (all(is.na(z))) NA_real_ else mean(z, na.rm = TRUE)

## Item check: loop over sessions 1-5 and pre/post, checking PCQ, BSAM and PANAS-PA
for (.ic_s in 1:5) for (.ic_w in c("pre", "post")) {
  for (.ic_k in c("likelihood", "consequences"))
    .ic_items(sprintf("pcq_%s_%s_p%d_total", .ic_w, .ic_k, .ic_s),
              sprintf("pcq_%s_%s_%d_p%d", .ic_w, .ic_k, 1:7, .ic_s), sum)
  .ic_items(sprintf("bsam_%s_speech_total_p%d", .ic_w, .ic_s),
            sprintf("bsam_%s_speech_%d_p%d", .ic_w, 1:6, .ic_s), .ic_mean)
  .ic_items(sprintf("panas_%s_total_p%d", .ic_w, .ic_s),
            sprintf("panas_%s_speech_%d_p%d", .ic_w, 1:5, .ic_s), .ic_mean)
}

## Cartoon check: loop over Sessions 2-4; no state measure where the cartoon
## audience (audience choice 0) was chosen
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

## ---- 0.6 Output folders, project folder and data path -------------------------
dir.create("csv", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

## SCRIPT_DIR is the project folder: the folder above R/ when run with Rscript,
## otherwise the working directory (RStudio).
script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
SCRIPT_DIR <- if (length(script_arg)) {
  dirname(normalizePath(sub("^--file=", "", script_arg[1])))
} else {
  normalizePath(getwd())
}
if (basename(SCRIPT_DIR) == "R" && dir.exists(file.path(dirname(SCRIPT_DIR), "data")))
  SCRIPT_DIR <- dirname(SCRIPT_DIR)

## The same data file as .data_path, as a path anchored at the project folder
DATA_PATH <- Sys.getenv(
  "PCQ_DATA_PATH",
  unset = file.path(SCRIPT_DIR, "data", "pcq_analysis_public.csv")
)
FIG_DIR <- file.path(SCRIPT_DIR, "figures")
if (!dir.exists(FIG_DIR)) dir.create(FIG_DIR, recursive = TRUE)

## ---- 0.7 Initial-condition setting for every RI-CLPM (Andersen, 2022) ---------
## TRUE frees the covariance of each random intercept with its OWN construct's
## Session 1 within-person component; cross-construct ones stay fixed at 0.
## FALSE gives the conventional RI-CLPM (all of them fixed at 0).
FREE_RI_T1_OWN <- TRUE

## Helper: one line of lavaan syntax, the covariance of random intercept `a` with
## the Session 1 within-person component of construct `b`. `fixed` names random
## intercepts whose variance a model fixes to zero; their covariances stay 0.
ri_t1 <- function(a, b, fixed = character(0))
  sprintf("RI%s ~~ %sw%s1", a,
          if (FREE_RI_T1_OWN && a == b && !(a %in% fixed)) "" else "0*", b)


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 1 - Aim 1 and Aim 3 multilevel models\n")
cat("## Figure 1, main-text Table 2, supplement coefficient and dominance tables\n")
cat(strrep("#", 78), "\n", sep = "")


## =============================================================================
## SECTION 1. Aim 1 and Aim 3 multilevel models (main-text Figure 1, Table 2)
## =============================================================================
## What it does : builds the change scores, fits the Aim 1 trajectory and
##                interval-level models, draws Figure 1, and fits the Aim 3 models
##                of the clinical outcomes. Also fits several exploratory models
##                that the paper does not report (labelled "not reported").
## Produces     : figures/figure1_pcq_trajectories.png (Figure 1); main-text Table 2
##                and supplement Table S9 (csv/table2_h3_primary_outcomes.csv);
##                supplement Tables S10 and S12 and the S5 ICCs; the cartoon-audience
##                counts (Method); csv/h1_*.csv (Aim 1 numbers quoted in the Results).
## Needs        : data file only (and the setup above)

## ---- 1.0 Helper functions for this section -----------------------------------

## Unconditional ICC. In: data frame with participant_id and y; a label.
## Out: one-row tibble with the ICC, number of observations and participants.
h1_icc <- function(df, label) {
  fit <- suppressMessages(lmer(y ~ 1 + (1 | participant_id), data = df,
                               REML = TRUE))
  v <- as.data.frame(VarCorr(fit))
  tibble(measure = label, icc = v$vcov[1] / sum(v$vcov),
         n_obs = nrow(df), n_pid = n_distinct(df$participant_id))
}

## Contrast weights over the occasion x subscale grid `occ_grid` (built in 1.7):
## mean of the `plus` occasions minus mean of the `minus` occasions for one subscale.
ivec <- function(plus, minus, dim) {
  as.numeric(occ_grid$occasion %in% plus  & occ_grid$dimension == dim) / length(plus) -
  as.numeric(occ_grid$occasion %in% minus & occ_grid$dimension == dim) / length(minus)
}

## Population mean change. In: a long data frame and the column name of the change
## score. Out: one-row tibble (estimate, SE, CI, p, n). Intercept-only multilevel
## model; falls back to OLS when the random intercept is singular.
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

## Figure 1 x position of an assessment label such as "t2_pre": pre-speech at
## session - 0.2, post-speech at session + 0.2, the 2-week follow-up at 5.
x_pos <- function(tp) {
  if (tp == "t5_pre") return(5.0)
  s <- as.integer(sub("t([0-9]+)_.*", "\\1", tp))
  if (grepl("_pre$", tp)) s - 0.2 else s + 0.2
}

## Figure 1 horizontal nudge per subscale, so coinciding means stay readable
fig1_dx <- function(dim) c("PCQ-Probability" = -0.035, "PCQ-Cost" = 0.035)[as.character(dim)]

## Hybrid (within/between) model of a next-session outcome (not reported).
## In: outcome column; focal predictor stems; autoregressive stem; label; level-2
## covariates. Out: tidy fixed effects with BH p (focal terms only) and std beta.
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
  mf <- model.frame(fit)
  ysd <- sd(model.response(mf), na.rm = TRUE)
  td$std_beta <- NA_real_
  for (i in seq_len(nrow(td))) {
    if (!(td$term[i] %in% c(focal_terms, paste0(ar_stem, "_dev"),
                            paste0(ar_stem, "_mean"), covars))) next
    pred_sd <- sd(d[[td$term[i]]], na.rm = TRUE)
    if (!is.na(pred_sd) && pred_sd > 0)
      td$std_beta[i] <- td$estimate[i] * pred_sd / ysd
  }
  td$model <- label
  td$n_rows <- nrow(d)
  td$n_pid <- n_distinct(d$participant_id)
  td
}

## OLS diagnostics for one hybrid model (not reported). In: the model label used
## with fit_hybrid() and its outcome. Out: one row of VIFs, residual checks, R2.
h2_diagnostics <- function(label, outcome) {
  if (grepl("BSAM forward", label)) {
    ar_stem <- "bsam_at_t"
    focal <- focal_pcq
    covars <- covars_pcq
  } else if (grepl("PANAS-PA", label)) {
    ar_stem <- "panas_at_t"
    focal <- focal_pcq
    covars <- covars_pcq
  } else if (grepl("pre-L", label)) {
    ar_stem <- "pre_L_at_t"
    focal <- focal_affect
    covars <- covars_affect
  } else {
    ar_stem <- "pre_C_at_t"
    focal <- focal_affect
    covars <- covars_affect
  }
  cols <- c(outcome, paste0(focal, "_dev"), paste0(focal, "_mean"),
            paste0(ar_stem, "_dev"), paste0(ar_stem, "_mean"), covars)
  d <- trans_long |> drop_na(any_of(cols))
  fit_lm <- lm(as.formula(paste0(outcome, " ~ ",
                                  paste(cols[-1], collapse = " + "))), data = d)
  vifs <- car::vif(fit_lm)
  focal_terms <- c(paste0(focal, "_dev"), paste0(focal, "_mean"))
  r <- residuals(fit_lm)
  f <- fitted(fit_lm)
  tibble(model = label,
         max_VIF = max(vifs),
         max_focal_VIF = max(vifs[names(vifs) %in% focal_terms]),
         resid_skew = mean((r - mean(r))^3) / sd(r)^3,
         cor_abs_resid_fit = cor(abs(r), f),
         max_cooks_D = max(cooks.distance(fit_lm)),
         R2 = summary(fit_lm)$r.squared)
}

## Long outcome x occasion frame for one clinical outcome, joined to the person-
## level appraisal means. In: outcome stem (e.g. "bfoes") and occasions ("t1", ...).
## Also used by Sections 9, 13 and 18.
build_outcome_long <- function(outcome_name, timepoints) {
  cols <- paste0(outcome_name, "_", timepoints)
  clinical |>
    select(participant_id, all_of(cols)) |>
    pivot_longer(-participant_id, names_to = "time_f", values_to = "y") |>
    mutate(time_f = sub(paste0("^", outcome_name, "_"), "", time_f)) |>
    filter(!is.na(y)) |>
    inner_join(person_means, by = "participant_id")
}

## Aim 3 model of one clinical outcome: y ~ time x (four person-level appraisal
## means). Tries a random time slope first; if it is singular (it is for every
## outcome) it refits with a random intercept only, which is the reported model.
## Out: list(td = tidy table with BH p and std beta, fit, d, n_rows, n_pid).
fit_h3 <- function(outcome_name, timepoints, extra_preds = character(0)) {
  d <- build_outcome_long(outcome_name, timepoints) |>
    drop_na(y, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean,
            all_of(extra_preds))
  d$time_f <- factor(d$time_f, levels = timepoints)
  d$time_f <- relevel(d$time_f, ref = "t1")
  preds <- c("L_in_mean","C_in_mean","L_ax_mean","C_ax_mean", extra_preds)
  fixed_part <- paste0("y ~ time_f * (", paste(preds, collapse = " + "), ")")
  # Attempt the random slope for time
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
  # Focal terms = the time x appraisal interactions; BH within this outcome
  focal_pat <- paste0("^time_ft.*:(", paste(preds, collapse = "|"), ")$")
  td$is_focal <- grepl(focal_pat, td$term)
  td$p_FDR <- NA_real_
  td$p_FDR[td$is_focal] <- p.adjust(td$p.value[td$is_focal], method = "BH")
  mf <- model.frame(fit)
  ysd <- sd(model.response(mf), na.rm = TRUE)
  td$std_beta <- NA_real_
  for (i in seq_len(nrow(td))) {
    if (!td$is_focal[i]) next
    mech <- sub("^time_ft[0-9]+:", "", td$term[i])
    if (mech %in% names(d) && is.numeric(d[[mech]])) {
      # Predictor SD over participants (pred_sd_person); the analysis frame SD only
      # for a predictor that vector does not cover
      xsd <- if (mech %in% names(pred_sd_person)) pred_sd_person[[mech]]
             else sd(d[[mech]], na.rm = TRUE)
      if (!is.na(xsd) && xsd > 0 && ysd > 0)
        td$std_beta[i] <- td$estimate[i] * xsd / ysd
    }
  }
  list(td = td, fit = fit, d = d,
       n_rows = nrow(d), n_pid = n_distinct(d$participant_id))
}

## Marginal R2 of a fitted lmer model (Nakagawa & Schielzeth, 2013)
r2_marginal <- function(fit) {
  vf <- var(as.vector(model.matrix(fit) %*% fixef(fit)))
  vr <- sum(as.numeric(VarCorr(fit))) + sigma(fit)^2
  vf / (vf + vr)
}

## General dominance (Azen & Budescu, 2003) of predictor bundles for one outcome.
## A bundle = one person-level predictor with its time interactions; time stays in
## every model. Out: one row per bundle with its dominance and share of the total.
h3_dominance <- function(outcome_name, timepoints, preds, label) {
  d <- build_outcome_long(outcome_name, timepoints) |>
    drop_na(y, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean) |>
    mutate(L_tot_mean = L_in_mean + L_ax_mean, C_tot_mean = C_in_mean + C_ax_mean)
  d$time_f <- relevel(factor(d$time_f, levels = timepoints), ref = "t1")
  key <- function(x) if (length(x)) paste(sort(x), collapse = ",") else "(none)"
  # Marginal R2 of every subset of the bundles
  subsets <- unlist(lapply(0:length(preds), function(k)
    combn(preds, k, simplify = FALSE)), recursive = FALSE)
  r2 <- setNames(vapply(subsets, function(x) {
    f <- paste0("y ~ time_f",
                if (length(x)) paste0(" * (", paste(x, collapse = " + "), ")") else "",
                " + (1 | participant_id)")
    r2_marginal(lmer(as.formula(f), data = d, REML = FALSE,
                     control = lmerControl(optimizer = "bobyqa",
                                           optCtrl = list(maxfun = 1e5))))
  }, numeric(1)), vapply(subsets, key, character(1)))
  # Average increment of each bundle over all subsets of the others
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

## Cross-dimension lag frames (not reported). `target` = predicted subscale, `other`
## = source subscale ("l" probability, "c" cost). Out: one row per participant x
## transition with the outcome, the source (O_) and the same-subscale control (T_),
## each split into participant mean and deviation.
## In-session change at session t -> across-session change after session t:
build_xl_wsc_to_bsc <- function(target, other) {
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
## Across-session change after session t -> in-session change at session t + 1:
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

## Fit one cross-dimension lag model. In: a frame from build_xl_*(), the outcome
## column, a label. Out: tidy fixed effects, BH p over the two source terms, std beta.
fit_xl <- function(d, y_var, label) {
  d <- d |>
    drop_na(all_of(c(y_var, "O_dev","O_mean","T_dev","T_mean"))) |>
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
  mf <- model.frame(fit)
  ysd <- sd(model.response(mf), na.rm = TRUE)
  td$std_beta <- NA_real_
  for (i in seq_len(nrow(td))) {
    if (!(td$term[i] %in% c("O_dev","O_mean","T_dev","T_mean"))) next
    pred_sd <- sd(d[[td$term[i]]], na.rm = TRUE)
    if (!is.na(pred_sd) && pred_sd > 0)
      td$std_beta[i] <- td$estimate[i] * pred_sd / ysd
  }
  td
}

## ---- 1.1 Load the data --------------------------------------------------------
## PCQ subscales are stored as totals (7-35). BSAM and PANAS-PA are stored as item
## means; multiplying by 6 and 5 puts them on the raw-total scales of the paper.
raw <- if (tolower(tools::file_ext(DATA_PATH)) == "csv") {
  readr::read_csv(DATA_PATH, show_col_types = FALSE)
} else {
  readxl::read_xlsx(DATA_PATH)
}
## Make every scale column numeric (blank, "NA" and "NaN" become missing)
raw <- raw |>
  mutate(across(matches("^(pcq_|bsam_|panas_|bcss_|fbca_|bfoes_|psas_|lsas_|oasis_)"),
                ~ readr::parse_number(as.character(.x), na = c("", "NA", "NaN"))))
## Rescale BSAM and PANAS-PA to totals; order the condition factor
raw <- raw |>
  mutate(
    across(matches("^bsam_(pre|post)_speech_total_p[0-9]+$"), ~ round(. * 6)),
    across(matches("^panas_(pre|post)_total_p[0-9]+$"), ~ round(. * 5)),
    final_condition = factor(
      final_condition,
      levels = c("Imagined Supportive Other", "Self-Talk", "Exposure Only")
    )
  )

cat(sprintf("Loaded N = %d participants (active conditions only).\n",
            n_distinct(raw$participant_id)))

## ---- 1.2 Change scores, one column per session (wide) -------------------------
## L = probability, C = cost. _in_s = in-session change at session s (post - pre);
## _ax_s = across-session change from session s to s + 1 (next pre - post).
## Negative = improvement for PCQ and BSAM; positive = improvement for PANAS-PA.
pcq_deltas <- raw |>
  transmute(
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
    C_ax_3 = pcq_pre_consequences_p4_total - pcq_post_consequences_p3_total
  )

## Same for state anxiety (BSAM) and positive affect (PAN = PANAS-PA)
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

## ---- 1.3 Person-level mean change and the standardization SDs -----------------
## Each participant's mean in-session and mean across-session change (NA if none).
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

## Standardization convention used by every standardized time x appraisal
## interaction in the paper: SD of each person-level predictor over PARTICIPANTS
## (one value each, full sample), not over the rows of a long analysis frame.
pred_sd_person <- vapply(
  c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean",
    "BSAM_in_mean", "BSAM_ax_mean"),
  function(v) sd(person_means[[v]], na.rm = TRUE), numeric(1))

## ---- 1.4 Clinical outcomes at every available occasion ------------------------
## t1 = baseline; t4-t7 = later assessments (LSAS-SR and OASIS have no t6).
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

## ---- 1.5 Cartoon-audience alternative (counts quoted in the Method) -----------
## At Sessions 2-4 a participant could view a cartoon audience instead of giving a
## speech (audience choice 0); the speech-linked PCQ, BSAM and PANAS-PA were then
## not given. Session 1 is excluded: every participant gave a Session 1 speech.
cartoon_cols <- c(`2` = "audience_choice_p2", `3` = "audience_choice_p3",
                  `4` = "audience_choice_baseline_p4")
## Loop over Sessions 2-4: attended, chose the cartoon, and missing pre-speech PCQ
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
## Number of cartoon choices per participant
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
write.csv(cartoon_table, "csv/cartoon_audience.csv", row.names = FALSE)

## ---- 1.6 Aim 1 trajectory model (Model 1, preregistered) ----------------------
## Long format: one row per participant x subscale x treatment assessment
## (t1 pre, t1 post, ..., t4 post; time_idx 1-8). Loop over Sessions 1-4.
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

## Time is centred at the last post-speech assessment (time_idx 8), so the
## intercept is the end-of-treatment level; slopes and contrasts are unaffected.
pcq_long$time_c <- pcq_long$time_idx - 8
## Baseline (Session 1 pre-speech) SD of each subscale, for the check in 1.10
sd_base <- c(Probability = sd(raw$pcq_pre_likelihood_p1_total,   na.rm = TRUE),
             Cost        = sd(raw$pcq_pre_consequences_p1_total, na.rm = TRUE))

## score ~ time x subscale, random intercept and time slope per participant
h1_trajectory_fit <- lmer(
  score ~ time_c * dimension + (time_c | participant_id),
  data = pcq_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000))
)
h1_trajectory_table <- broom.mixed::tidy(h1_trajectory_fit, effects = "fixed",
                                          conf.int = TRUE)
cat("\n--- H1 Model 1 (preregistered): score ~ time × dimension ---\n")
print(h1_trajectory_table, width = Inf)

## Slope per subscale (PCQ points per assessment) and their difference, which is
## the preregistered rate comparison (probability steeper than cost?)
h1_slopes <- emtrends(h1_trajectory_fit, ~ dimension, var = "time_c")
h1_slopes_table <- summary(h1_slopes, infer = TRUE)
cat("\nPer-dimension linear slopes:\n")
print(h1_slopes_table)
h1_slope_diff <- summary(pairs(h1_slopes), infer = TRUE)
cat("\nRate comparison, Probability − Cost (preregistered H1b test):\n")
print(h1_slope_diff)
write.csv(as.data.frame(h1_slopes_table),
          "csv/h1_model1_dimension_slopes.csv", row.names = FALSE)
write.csv(as.data.frame(h1_slope_diff),
          "csv/h1_model1_rate_comparison.csv", row.names = FALSE)

## ---- 1.7 Descriptive occasion-level model (not reported) ----------------------
## Saturated in occasion means: score ~ occasion x subscale over nine occasions
## (eight treatment assessments + 2-week follow-up), with a person-level random
## intercept and linear tilt. Gives the probability - cost gap at each occasion.
occ_levels <- c("t1_pre","t1_post","t2_pre","t2_post","t3_pre","t3_post",
                "t4_pre","t4_post","fu")
## Follow-up rows: loop over the two subscales
s01_fu_rows <- imap_dfr(c(Probability = "likelihood", Cost = "consequences"),
                        function(item, subscale) {
  tibble(participant_id = raw$participant_id,
         dimension = subscale,
         score = raw[[paste0("pcq_pre_", item, "_p5_total")]],
         occasion = "fu", time_idx = 9L)
}) |>
  filter(!is.na(score))
pcq_occ_long <- bind_rows(
  pcq_long |>
    transmute(participant_id, dimension, score,
              occasion = paste0("t", session, "_", phase), time_idx),
  s01_fu_rows
) |>
  mutate(occasion  = factor(occasion, levels = occ_levels),
         dimension = factor(dimension, levels = c("Probability","Cost")),
         time_c9   = time_idx - 8)
rm(s01_fu_rows)
## Reference occasion = t4_post, so the intercept is the end-of-treatment level
contrasts(pcq_occ_long$occasion) <- contr.treatment(length(occ_levels),
                                                    base = which(occ_levels == "t4_post"))

h1_occ_fit <- lmer(
  score ~ occasion * dimension + (time_c9 | participant_id),
  data = pcq_occ_long, REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)
cat(sprintf("\n--- H1 descriptive occasion-level model: saturated occasion × dimension (singular: %s; N obs = %d) ---\n",
            isSingular(h1_occ_fit), nrow(pcq_occ_long)))

## Gap (probability - cost) at each of the nine occasions
h1_occ_em    <- emmeans(h1_occ_fit, ~ dimension | occasion)
h1_gap_table <- summary(pairs(h1_occ_em), infer = TRUE, adjust = "none")
cat("\nGap (Probability − Cost) at each occasion:\n")
print(h1_gap_table)
h1_occ_means <- summary(h1_occ_em)

## Averaged in-session and across-session steps, their cost - probability
## contrasts, and the follow-up step, as custom contrasts of the occasion means
h1_occ_full <- emmeans(h1_occ_fit, ~ occasion * dimension)
occ_grid <- as.data.frame(h1_occ_full)[, c("occasion", "dimension")]
posts   <- paste0("t", 1:4, "_post")   # post-speech, Sessions 1-4
pres    <- paste0("t", 1:4, "_pre")    # pre-speech, Sessions 1-4
pres_nx <- paste0("t", 2:4, "_pre")    # next session's pre-speech
posts_p <- paste0("t", 1:3, "_post")   # post-speech before it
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

## ---- 1.8 Aim 1 interval-level model (Model 2, primary) ------------------------
## One row per change score: in-session (up to 4 per participant), across-session
## (up to 3) and follow-up (1). Comparing change scores compares the subscales'
## rates of change, unaffected by their different response anchoring.
## Loop over the two subscales and collect every change score.
s01_items <- c(Probability = "likelihood", Cost = "consequences")
s01_rows <- list()
for (s01_sub in names(s01_items)) {
  s01_it <- s01_items[[s01_sub]]
  for (s01_s in 1:4) s01_rows[[length(s01_rows) + 1]] <- tibble(
    participant_id = raw$participant_id, subscale = s01_sub,
    interval = "in-session", instance = s01_s,
    delta = raw[[paste0("pcq_post_", s01_it, "_p", s01_s, "_total")]] -
            raw[[paste0("pcq_pre_",  s01_it, "_p", s01_s, "_total")]])
  for (s01_s in 1:3) s01_rows[[length(s01_rows) + 1]] <- tibble(
    participant_id = raw$participant_id, subscale = s01_sub,
    interval = "across-session", instance = s01_s,
    delta = raw[[paste0("pcq_pre_",  s01_it, "_p", s01_s + 1, "_total")]] -
            raw[[paste0("pcq_post_", s01_it, "_p", s01_s, "_total")]])
  s01_rows[[length(s01_rows) + 1]] <- tibble(
    participant_id = raw$participant_id, subscale = s01_sub,
    interval = "follow-up", instance = 1L,
    delta = raw[[paste0("pcq_pre_",  s01_it, "_p5_total")]] -
            raw[[paste0("pcq_post_", s01_it, "_p4_total")]])
}
pcq_int_long <- bind_rows(s01_rows) |>
  filter(!is.na(delta)) |>
  mutate(interval = factor(interval, levels = c("in-session",
                                                "across-session", "follow-up")),
         subscale = factor(subscale, levels = c("Probability", "Cost")))
rm(s01_items, s01_rows, s01_sub, s01_it, s01_s)

## change ~ interval x subscale + random intercept. The intercept variance is
## about 0 (singular fit): interval-to-interval change is almost all within-person.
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
## Mean change per interval and subscale (Results; Figure 1), and cost - probability
h1_int_em <- emmeans(h1_int_fit, ~ subscale | interval)
h1_int_means <- summary(h1_int_em, infer = TRUE)
cat("\nMean step per interval × subscale:\n")
print(h1_int_means)
h1_int_contrasts <- summary(pairs(h1_int_em, reverse = TRUE), infer = TRUE,
                            adjust = "none")
cat("\nSubscale contrasts (Cost − Probability) per interval:\n")
print(h1_int_contrasts)
write.csv(as.data.frame(h1_int_means),
          "csv/h1_model2_interval_means.csv", row.names = FALSE)
write.csv(as.data.frame(h1_int_contrasts),
          "csv/h1_model2_interval_subscale_contrasts.csv", row.names = FALSE)

## ---- 1.9 Unconditional ICCs (quoted in the Results) ---------------------------
## Share of variance between persons: PCQ scores (nine occasions), the treatment-
## phase change scores, and pre-speech BSAM and PANAS-PA (Sessions 1-4).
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
write.csv(as.data.frame(h1_icc_table), "csv/h1_unconditional_iccs.csv",
          row.names = FALSE)

## ---- 1.10 Aim 1 robustness checks ---------------------------------------------
## (a) Baseline-SD units: the subscales use different response anchors, so both
## Aim 1 models are refitted on score / baseline SD of the subscale.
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
print(h1_slopes_z)
print(h1_slope_diff_z)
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

## (a2) Error structure: add a random subscale-within-person intercept to absorb
## the correlation of probability and cost at the same occasion.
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

## (b) Within-person SD of each PCQ change score (deviation from the participant's
## own mean). Loop over the four change-score families.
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

## ---- 1.11 Mean change per measure and interval (descriptive; not reported) ----
## One intercept-only model per measure x interval; BH over the eight tests.
s01_ts1_specs <- list(
  list("PCQ-Probability", "In-session",     paste0("L_in_", 1:4),    pcq_deltas),
  list("PCQ-Probability", "Across-session", paste0("L_ax_", 1:3),    pcq_deltas),
  list("PCQ-Cost",        "In-session",     paste0("C_in_", 1:4),    pcq_deltas),
  list("PCQ-Cost",        "Across-session", paste0("C_ax_", 1:3),    pcq_deltas),
  list("BSAM",            "In-session",     paste0("BSAM_in_", 1:4), affect_deltas),
  list("BSAM",            "Across-session", paste0("BSAM_ax_", 1:3), affect_deltas),
  list("PANAS-PA",        "In-session",     paste0("PAN_in_", 1:4),  affect_deltas),
  list("PANAS-PA",        "Across-session", paste0("PAN_ax_", 1:3),  affect_deltas)
)
## Loop over the eight specs: stack the session columns, fit, collect one row
table_S1 <- map_dfr(s01_ts1_specs, function(spec) {
  long <- spec[[4]] |>
    select(participant_id, all_of(spec[[3]])) |>
    pivot_longer(cols = -participant_id, names_to = "occasion", values_to = "y") |>
    filter(!is.na(y))
  m <- make_intercept_only(long, "y")
  tibble(measure = spec[[1]], interval = spec[[2]], !!!m)
}) |>
  mutate(p_FDR = p.adjust(p.value, method = "BH"))
rm(s01_ts1_specs)

cat("\n--- H1 (b) descriptive mean change per measure × interval (not reported) ---\n")
print(table_S1, width = Inf)

## ---- 1.12 Figure 1: PCQ trajectories -------------------------------------------
## Means (+-1 SE) at each assessment. Pre-speech at session - 0.2, post-speech at
## session + 0.2, the 2-week follow-up at 5.
tp_labels <- c("t1_pre","t1_post","t2_pre","t2_post","t3_pre","t3_post",
               "t4_pre","t4_post","t5_pre")
## Long scores: loop over subscales, then sessions (pre and post), then follow-up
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
## Mean and SE per subscale and assessment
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

## In-session segments: pre to post within each session
within_seg <- summ |>
  filter(timepoint != "t5_pre") |>
  pivot_wider(id_cols = c(dimension, session),
              names_from = phase, values_from = c(x, mean)) |>
  rename(x_start = x_pre, x_end = x_post,
         y_start = mean_pre, y_end = mean_post)
## Across-session segments: post-speech to the next pre-speech (or follow-up)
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

## Drawing (APA style): subscale = colour and shape; in-session segments solid,
## across-session segments dashed; grey band marks the follow-up; the subscales
## are nudged 0.035 apart on x; 6.5 in wide at 300 dpi.
col_vals   <- c("PCQ-Probability" = "#D55E00", "PCQ-Cost" = "#0072B2")
shape_vals <- c("PCQ-Probability" = 16, "PCQ-Cost" = 17)
seg_lab    <- c(within  = "In-session (pre to post)",
                between = "Across-session (post to next assessment)")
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

## Save at 300 dpi with the resolution tag in the PNG: ggsave uses ragg when it is
## installed; otherwise ask for the cairo device (macOS quartz omits the tag).
fig1_file <- file.path(FIG_DIR, "figure1_pcq_trajectories.png")
if (!requireNamespace("ragg", quietly = TRUE) && isTRUE(capabilities("cairo"))) {
  ggsave(filename = fig1_file, plot = g_fig1, width = 6.5, height = 3.9,
         units = "in", dpi = 300, bg = "white", type = "cairo")
} else {
  ggsave(filename = fig1_file, plot = g_fig1, width = 6.5, height = 3.9,
         units = "in", dpi = 300, bg = "white")
}
cat(sprintf("\nFigure 1 written to %s\n", fig1_file))
rm(fig1_file)

## ---- 1.13 Transitions frame for the next-session models (not reported) -------
## One row per participant x transition t (1-3): the next session's pre-speech
## values (outcomes), this session's pre-speech values (autoregressive controls),
## and this session's change scores (predictors).
trans_long <- map_dfr(1:3, function(t) {
  tibble(
    participant_id = raw$participant_id,
    transition   = t,
    # Outcomes at t+1
    bsam_next    = raw[[paste0("bsam_pre_speech_total_p", t + 1)]],
    panas_next   = raw[[paste0("panas_pre_total_p",       t + 1)]],
    pre_L_next   = raw[[paste0("pcq_pre_likelihood_p",    t + 1, "_total")]],
    pre_C_next   = raw[[paste0("pcq_pre_consequences_p",  t + 1, "_total")]],
    # Autoregressive controls at t
    bsam_at_t    = raw[[paste0("bsam_pre_speech_total_p", t)]],
    panas_at_t   = raw[[paste0("panas_pre_total_p",       t)]],
    pre_L_at_t   = raw[[paste0("pcq_pre_likelihood_p",    t, "_total")]],
    pre_C_at_t   = raw[[paste0("pcq_pre_consequences_p",  t, "_total")]],
    # Change-score predictors at session t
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

## Hybrid decomposition (Curran & Bauer): for each predictor v, v_mean is the
## participant's mean over transitions and v_dev = v - v_mean. Loop over predictors.
focal_pcq    <- c("L_in","C_in","L_ax","C_ax")
focal_affect <- c("BSAM_in","BSAM_ax","PAN_in","PAN_ax")
for (s01_v in c(focal_pcq, focal_affect,
                "bsam_at_t","panas_at_t", "pre_L_at_t","pre_C_at_t")) {
  s01_grp <- ave(trans_long[[s01_v]], trans_long$participant_id,
                 FUN = function(z) ifelse(is.nan(mean(z, na.rm = TRUE)),
                                          NA_real_, mean(z, na.rm = TRUE)))
  trans_long[[paste0(s01_v, "_mean")]] <- s01_grp
  trans_long[[paste0(s01_v, "_dev")]]  <- trans_long[[s01_v]] - s01_grp
}
rm(s01_v, s01_grp)
trans_long$transition <- factor(trans_long$transition, levels = 1:3)

## z-scored Session 1 pre-speech levels, entered as level-2 covariates so that
## between-person change effects are net of initial severity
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

## ---- 1.14 Undecomposed lagged model (not reported) ------------------------------
## Next-session pre-speech BSAM ~ the four PCQ change scores + BSAM at t +
## transition + random intercept (superseded by the Section 6 nested models).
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
## Standardized beta = b x SD(predictor) / SD(outcome), numeric predictors only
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

## ---- 1.15 Hybrid forward and reciprocal models (not reported) ------------------
## Forward: PCQ change -> next-session pre-speech BSAM (superseded by the Section
## 13 model of main-text Table 1).
table_1_h2a <- fit_hybrid("bsam_next",  focal_pcq,    "bsam_at_t",  "H2a BSAM forward",
                          covars = covars_pcq)
cat("\n--- H2a forward: next-session pre-BSAM (superseded by the Section 13 model of main-text Table 1; not reported) ---\n")
print(table_1_h2a |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

## Forward: PCQ change -> next-session pre-speech PANAS-PA (superseded by the
## four-construct RI-CLPM of Section 3)
table_S_PANAS <- fit_hybrid("panas_next", focal_pcq,   "panas_at_t","Forward PANAS-PA",
                            covars = covars_pcq)
cat("\n--- Forward PANAS-PA (superseded by the four-construct RI-CLPM; not reported) ---\n")
print(table_S_PANAS |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

## Reciprocal: affect change -> next pre-speech probability and cost. Removed from
## the paper as not jointly identified (Section 12 shows why).
table_S3 <- fit_hybrid("pre_L_next", focal_affect, "pre_L_at_t", "Reciprocal → pre-L",
                       covars = covars_affect)
cat("\n--- Reciprocal next pre-PCQ-Probability (REMOVED from the paper; formerly supplement S4.3) ---\n")
print(table_S3 |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

table_S4 <- fit_hybrid("pre_C_next", focal_affect, "pre_C_at_t", "Reciprocal → pre-C",
                       covars = covars_affect)
cat("\n--- Reciprocal next pre-PCQ-Cost (REMOVED from the paper; formerly supplement S4.3) ---\n")
print(table_S4 |> filter(is_focal | grepl("at_t|^base_", term)) |>
        select(term, estimate, std.error, conf.low, conf.high,
               p.value, p_FDR, std_beta), width = Inf)

## ---- 1.16 Diagnostics of the four hybrid models (not reported) ----------------
table_S6 <- bind_rows(
  h2_diagnostics("H2a BSAM forward",   "bsam_next"),
  h2_diagnostics("Forward PANAS-PA",   "panas_next"),
  h2_diagnostics("Reciprocal → pre-L", "pre_L_next"),
  h2_diagnostics("Reciprocal → pre-C", "pre_C_next")
)
cat("\n--- Approximate H2 fixed-effect diagnostics (not reported) ---\n")
print(table_S6, width = Inf)

## ---- 1.17 Aim 3: unconditional ICCs of the clinical outcomes (supplement S5) ---
## Every available observation, over the occasions the Aim 3 models use. No join
## to the appraisal means, so participants without appraisal data still count.
h3_outcome_occasions <- list(bfoes = c("t1","t4","t5","t6","t7"),
                             psas  = c("t1","t4","t5","t6","t7"),
                             lsas  = c("t1","t4","t5","t7"),
                             oasis = c("t1","t4","t5","t7"))
## Loop over the four outcomes: stack their occasions and compute the ICC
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

## ---- 1.18 Aim 3 primary clinical-outcome models (main-text Table 2) ------------
## Each outcome ~ time x (probability and cost, in-session and across-session
## person means); condition is not in the model (arms pooled).
h3_bfoes  <- fit_h3("bfoes",  c("t1","t4","t5","t6","t7"))
h3_psas   <- fit_h3("psas",   c("t1","t4","t5","t6","t7"))
h3_lsas   <- fit_h3("lsas",   c("t1","t4","t5","t7"))
h3_oasis  <- fit_h3("oasis",  c("t1","t4","t5","t7"))

## Keep the time x appraisal interactions; std_beta rounded to two decimals is
## main-text Table 2 (also supplement Table S9)
table_2 <- bind_rows(h3_bfoes$td, h3_psas$td, h3_lsas$td, h3_oasis$td) |>
  filter(is_focal) |>
  mutate(time = sub(":.*", "", sub("^time_f", "", term)),
         mech = sub("^time_ft[0-9]+:", "", term)) |>
  arrange(outcome, time, mech) |>
  select(outcome, time, mech, estimate, std.error,
         conf.low, conf.high, p.value, p_FDR, std_beta)
cat("\n--- H3 main: Table 2 — primary clinical outcomes ---\n")
print(table_2, n = Inf, width = Inf)
write.csv(table_2, "csv/table2_h3_primary_outcomes.csv", row.names = FALSE)

## ---- 1.19 General dominance of the appraisal predictors (supplement Table S12) -
## Exploratory. Two analyses per outcome: the four interval x subscale bundles of
## Table 2, and the two subscales as total change (in-session + across-session).
## Loop over the four outcomes.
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

## ---- 1.20 BFOES subscales (preregistered; supplement S5, Table S10) ------------
## Fear of negative (FNE), positive (FPE) and inter-valent (IVFE) evaluation, with
## exactly the specification of the total score in 1.18.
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
## How many probability and cost interactions survive BH
lik_sub <- table_S2[grepl("^L_", table_S2$mech), ]
cst_sub <- table_S2[grepl("^C_", table_S2$mech), ]
cat(sprintf("Probability interactions surviving BH within subscale: %d of %d; cost: %d of %d\n",
            sum(lik_sub$p_FDR < .05), nrow(lik_sub),
            sum(cst_sub$p_FDR < .05), nrow(cst_sub)))
## Loop over the three subscales: probability cells surviving BH and their beta range
for (s01_o in unique(table_S2$outcome)) {
  s01_z <- table_S2[table_S2$outcome == s01_o & grepl("^L_", table_S2$mech), ]
  cat(sprintf("  %-11s probability cells surviving BH: %d of %d (beta %.2f to %.2f)\n",
              s01_o, sum(s01_z$p_FDR < .05), nrow(s01_z),
              min(s01_z$std_beta), max(s01_z$std_beta)))
}
rm(s01_o, s01_z)

## ---- 1.21 Observations per outcome and occasion (superseded by Table S3) -------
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

## ---- 1.22 Cross-dimension PCQ lag (exploratory; not reported) -----------------
## Four models, each controlling the same subscale's change over the same interval:
##   1a cost in-session -> next probability across-session
##   1b probability in-session -> next cost across-session
##   2a cost across-session -> next probability in-session
##   2b probability across-session -> next cost in-session
## With negative = improvement for both, 1a is negative (b = -0.073) and 2b positive
## (b = +0.119): the coupling runs one way, from probability to cost.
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

## ---- 1.23 End-of-section summary: the key Section 1 results on one screen -----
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

## Record the R session (package versions) next to the script's outputs
capture.output(
  sessionInfo(),
  file = file.path(SCRIPT_DIR, "sessionInfo_v43_reproduction.txt")
)

## ---- 1.24 Summary graph ---------------------------------------------------------
## Left: Aim 1 linear slope per assessment and mean change per interval (PCQ points;
## below 0 = improvement). Other panels: Aim 3 standardized time x appraisal
## interactions per clinical outcome (each later occasion vs t1). Bars = 95% CIs.
s01_ci_names <- function(nm) sub("^(asymp\\.UCL|upper\\.CL)$", "hi",
                                 sub("^(asymp\\.LCL|lower\\.CL)$", "lo", nm))
s01_int_lab <- c(`in-session` = "In-session", `across-session` = "Across-session",
                 `follow-up` = "Follow-up")
s01_aim1 <- bind_rows(
  as.data.frame(h1_slopes_table) |>
    rename_with(s01_ci_names) |>
    transmute(panel = "Aim 1: linear slope\n(PCQ points per assessment)",
              row = as.character(dimension), subscale = as.character(dimension),
              interval = "Linear trajectory", estimate = time_c.trend, lo, hi),
  as.data.frame(h1_int_means) |>
    rename_with(s01_ci_names) |>
    transmute(panel = "Aim 1: mean change per interval\n(PCQ points)",
              row = s01_int_lab[as.character(interval)],
              subscale = as.character(subscale),
              interval = s01_int_lab[as.character(interval)],
              estimate = emmean, lo, hi)
)
## Standardized CI = raw CI x (std_beta / estimate), the same scaling as the beta
s01_out_lab <- c(bfoes = "BFOES", psas = "PSAS", lsas = "LSAS-SR", oasis = "OASIS")
s01_aim3 <- table_2 |>
  transmute(panel = paste0("Aim 3: ", s01_out_lab[outcome], "\n(standardized beta)"),
            row = paste(time, "vs t1"),
            subscale = ifelse(grepl("^L_", mech), "Probability", "Cost"),
            interval = ifelse(grepl("_in_", mech), "In-session", "Across-session"),
            lo = conf.low * std_beta / estimate,
            hi = conf.high * std_beta / estimate,
            estimate = std_beta)
s01_plot_df <- bind_rows(s01_aim1, s01_aim3) |>
  mutate(interval = factor(interval, levels = c("In-session", "Across-session",
                                                "Follow-up", "Linear trajectory")),
         subscale = factor(subscale, levels = c("Probability", "Cost")),
         panel = factor(panel, levels = unique(panel)),
         row = factor(row, levels = rev(unique(row))))
s01_plot <- ggplot(s01_plot_df,
                   aes(x = estimate, y = row, colour = subscale, shape = interval,
                       group = interaction(subscale, interval))) +
  geom_vline(xintercept = 0, colour = PAL_SUMMARY[["Neutral"]], linewidth = 0.4) +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.3,
                  position = position_dodge(width = 0.7)) +
  facet_wrap(~ panel, scales = "free", ncol = 3) +
  scale_colour_manual(values = PAL_SUMMARY[c("Probability", "Cost")], name = "Subscale") +
  scale_shape_manual(values = c(`In-session` = 16, `Across-session` = 17,
                                `Follow-up` = 15, `Linear trajectory` = 18),
                     name = "Interval", drop = FALSE) +
  labs(title = "Section 1: Aim 1 PCQ change and Aim 3 appraisal x time interactions",
       x = "Estimate with 95% CI", y = NULL) +
  theme_bw(base_size = 9) +
  theme(legend.position = "bottom", strip.text = element_text(size = 8))
save_summary(s01_plot, "S01_aim1_aim3_multilevel_models.png", width = 10, height = 7)
rm(s01_ci_names, s01_int_lab, s01_aim1, s01_aim3, s01_out_lab, s01_plot_df, s01_plot)

## End of Section 1.


## =============================================================================
## SECTION 2. PCQ dimensionality: one factor or two (supplement S3, Table S4)
## =============================================================================
## What it does : Fits three measurement models to the 14 PCQ items at each of the nine
##                assessments (pre and post speech in Sessions 1-4, plus the 2-week
##                follow-up), first under MLR and then under WLSMV, and tests one factor
##                against two at each assessment.
## Produces     : console tables (Results, first paragraph of the trajectories
##                subsection; supplement S3, Table S4); cfa_pcq_dimensionality.rds
## Needs        : data file only
##
## The three models:
##   1F  one factor: a single perceived-threat dimension.
##   2F  two correlated factors, probability and cost. 1F is 2F with the factor
##       correlation (phi) fixed to 1, so a CI for phi that excludes 1 is the
##       discriminant-validity test.
##   BI  bifactor: a general threat factor plus orthogonal probability-specific and
##       cost-specific factors. Reported as descriptive only, through:
##         ECV      share of the common variance carried by the general factor
##         omegaH   reliability of the general factor for the 14-item total
##         omegaHS  reliability of each subscale score for its own specific factor,
##                  after the general factor is removed
## Estimation: MLR with FIML (items treated as continuous), and WLSMV as a replication
## that treats the 5-point items as ordered-categorical.

## Printed section heading (appears in the console output)
cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 2 - PCQ dimensionality at all nine occasions\n")
cat("## Results, first paragraph of the trajectories subsection; supplement S3, Table S4\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 2.1 Packages and data -----------------------------------------------------
suppressPackageStartupMessages(library(lavaan))
suppressPackageStartupMessages(library(tibble))
data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw <- readr::read_csv(data_path, show_col_types = FALSE)

## ---- 2.2 Item columns and the nine assessments ---------------------------------
## Item columns are <stem>_<item>_p<session>; "L" = probability items, "C" = cost items.
STEM <- c(pre_L = "pcq_pre_likelihood_%d_p%d",
          post_L = "pcq_post_likelihood_%d_p%d",
          pre_C = "pcq_pre_consequences_%d_p%d",
          post_C = "pcq_post_consequences_%d_p%d")

## The eight treatment assessments plus the 2-week follow-up (stored as session 5,
## with a single pre-speech administration).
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

## Fit indices reported for every model
FITM <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr")

## ---- 2.3 Helper functions for this section -------------------------------------

## Column names of the seven items of one subscale (dim "L" or "C") at one assessment.
cols <- function(phase, dim, t) sprintf(STEM[paste0(phase, "_", dim)], 1:7, t)

## Bifactor variance decomposition of a fitted bifactor model (iL, iC = item names).
## Returns ECV, omegaH, omegaHS and ordinary omega for each subscale.
##   ECV     = sum(general^2) / (sum(general^2) + sum(specific^2))
##   omegaH  = (sum general)^2 / variance of the 14-item total
##   omegaHS = (sum specific)^2 / variance of that subscale's 7-item total
bifactor_indices <- function(f, iL, iC) {
  pe <- parameterEstimates(f, standardized = TRUE)
  ld <- pe[pe$op == "=~", ]
  g  <- ld$std.all[ld$lhs == "G"]
  sL <- ld$std.all[ld$lhs == "SL"]
  sC <- ld$std.all[ld$lhs == "SC"]
  th <- pe$std.all[pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs %in% c(iL, iC)]
  ecv <- sum(g^2) / (sum(g^2) + sum(sL^2) + sum(sC^2))
  tot <- sum(g)^2 + sum(sL)^2 + sum(sC)^2 + sum(th)
  gL <- g[seq_along(iL)]
  gC <- g[length(iL) + seq_along(iC)]
  thL <- th[seq_along(iL)]
  thC <- th[length(iL) + seq_along(iC)]
  c(ECV = ecv,
    omegaH  = sum(g)^2 / tot,
    omegaHS_L = sum(sL)^2 / (sum(gL)^2 + sum(sL)^2 + sum(thL)),
    omegaHS_C = sum(sC)^2 / (sum(gC)^2 + sum(sC)^2 + sum(thC)),
    omega_L = (sum(gL)^2 + sum(sL)^2) / (sum(gL)^2 + sum(sL)^2 + sum(thL)),
    omega_C = (sum(gC)^2 + sum(sC)^2) / (sum(gC)^2 + sum(sC)^2 + sum(thC)))
}

## Fit the one-factor (f1), two-factor (f2) and bifactor (fb) models at one assessment.
## Returns the three fits (or try-errors) and the item names; NULL if items are absent.
one_occasion <- function(phase, t, ordinal = FALSE) {
  iL <- cols(phase, "L", t)
  iC <- cols(phase, "C", t)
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

## The six fit indices of one model (scaled versions when the estimator has them);
## NA if the model failed or did not converge.
grab <- function(f, scaled = TRUE) {
  if (inherits(f, "try-error") || !lavInspect(f, "converged")) return(rep(NA, 6))
  nm <- if (scaled && "cfi.scaled" %in% names(fitMeasures(f)))
          c("chisq.scaled", "df", "cfi.scaled", "tli.scaled",
            "rmsea.scaled", "srmr") else FITM
  out <- fitMeasures(f, nm)
  names(out) <- FITM
  out
}

## From the per-assessment fits, build the fit table (with phi and its CI) and the
## bifactor table. Returns list(fit = <table>, bifactor = <table or NULL>).
dimensionality_tables <- function(fits) {
  rows <- list()
  bif <- list()
  for (k in seq_along(fits)) {
    r <- fits[[k]]
    if (is.null(r)) next
    a <- grab(r$f1)
    b <- grab(r$f2)
    c3 <- grab(r$fb)
    ## factor correlation from the two-factor model, with its CI
    phi <- NA
    phi_lo <- NA
    phi_hi <- NA
    if (!inherits(r$f2, "try-error") && lavInspect(r$f2, "converged")) {
      ss <- standardizedSolution(r$f2)
      i <- which(ss$op == "~~" & ss$lhs == "L" & ss$rhs == "C")
      phi <- ss$est.std[i]
      phi_lo <- ss$ci.lower[i]
      phi_hi <- ss$ci.upper[i]
    }
    rows[[k]] <- data.frame(
      occasion = OCC[k],
      `1F_cfi` = a[["cfi"]], `1F_rmsea` = a[["rmsea"]], `1F_srmr` = a[["srmr"]],
      `2F_cfi` = b[["cfi"]], `2F_rmsea` = b[["rmsea"]], `2F_srmr` = b[["srmr"]],
      `BI_cfi` = c3[["cfi"]], `BI_rmsea` = c3[["rmsea"]],
      phi = phi, phi_CI = sprintf("[%.2f, %.2f]", phi_lo, phi_hi),
      check.names = FALSE)
    if (!inherits(r$fb, "try-error") && lavInspect(r$fb, "converged")) {
      bif[[k]] <- data.frame(occasion = OCC[k],
                             t(round(bifactor_indices(r$fb, r$iL, r$iC), 3)))
    }
  }
  tab <- do.call(rbind, rows)
  num <- sapply(tab, is.numeric)
  tab[num] <- lapply(tab[num], function(x) round(x, 3))
  list(fit = tab, bifactor = do.call(rbind, bif))
}

## Print the fit table and the bifactor table for one estimator.
print_dimensionality <- function(res, estimator) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(sprintf("PCQ DIMENSIONALITY AT EACH OCCASION  (%s)\n", estimator))
  cat(strrep("=", 78), "\n", sep = "")
  cat("\n---- Fit of the three measurement models, by occasion ----\n")
  print(res$fit, row.names = FALSE)
  cat("\n  phi = correlation between the probability and cost factors in the\n")
  cat("  two-factor model. The one-factor model IS the two-factor model with\n")
  cat("  phi fixed to 1, so a CI excluding 1.00 is the discriminant-validity test.\n")
  bt <- res$bifactor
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
  invisible(NULL)
}

## ---- 2.4 MLR: items treated as continuous, missing data by FIML -----------------
## One list element per assessment, each holding the 1F, 2F and bifactor fits.
fits_mlr <- lapply(OCCASIONS, function(occ) one_occasion(occ$phase, occ$t, ordinal = FALSE))
res_mlr <- dimensionality_tables(fits_mlr)
print_dimensionality(res_mlr, "MLR, items treated as continuous, FIML")

## ---- 2.5 WLSMV: items treated as ordered-categorical ---------------------------
fits_wls <- lapply(OCCASIONS, function(occ) one_occasion(occ$phase, occ$t, ordinal = TRUE))
res_wls <- dimensionality_tables(fits_wls)
print_dimensionality(res_wls, "WLSMV, items treated as ordered-categorical")

## ---- 2.6 Does splitting into two factors improve fit? --------------------------
## Robust (scaled) likelihood-ratio test of 1F against 2F at each assessment, using
## the MLR fits, with each model's BIC.
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("FORMAL COMPARISON: does splitting into two factors improve fit?\n")
cat(strrep("=", 78), "\n", sep = "")
out <- list()
for (k in seq_along(fits_mlr)) {
  r <- fits_mlr[[k]]
  if (is.null(r) || inherits(r$f1, "try-error") || inherits(r$f2, "try-error")) next
  lr <- try(lavTestLRT(r$f2, r$f1), silent = TRUE)
  if (inherits(lr, "try-error")) next
  out[[k]] <- data.frame(occasion = OCC[k],
                         chisq_diff = round(lr$`Chisq diff`[2], 2),
                         df = lr$`Df diff`[2],
                         p = signif(lr$`Pr(>Chisq)`[2], 3),
                         BIC_1F = round(BIC(r$f1)),
                         BIC_2F = round(BIC(r$f2)),
                         prefers = ifelse(BIC(r$f2) < BIC(r$f1), "2F", "1F"))
}
print(do.call(rbind, out), row.names = FALSE)

## ---- 2.7 Save the fit and bifactor tables --------------------------------------
saveRDS(list(mlr = res_mlr, wlsmv = res_wls), "cfa_pcq_dimensionality.rds")
cat("\nSaved to cfa_pcq_dimensionality.rds\n")

## ---- 2.8 Summary graph ---------------------------------------------------------
## Correlation between the probability and cost factors (two-factor model) at each
## assessment, with its 95% CI, under each estimator. The dashed line at 1 is the
## one-factor model: intervals that stay below it mean the two subscales are distinct.

## Factor correlation and CI at each assessment, one row per converged two-factor fit.
s02_phi_rows <- function(fits, estimator) {
  rows <- list()
  for (k in seq_along(fits)) {
    f2 <- fits[[k]]$f2
    if (is.null(f2) || inherits(f2, "try-error") || !lavInspect(f2, "converged")) next
    ss <- standardizedSolution(f2)
    ss <- ss[ss$op == "~~" & ss$lhs == "L" & ss$rhs == "C", ]
    rows[[k]] <- data.frame(estimator = estimator, occasion = OCC[k],
                            phi = ss$est.std, lo = ss$ci.lower, hi = ss$ci.upper)
  }
  do.call(rbind, rows)
}
s02_plot_df <- rbind(s02_phi_rows(fits_mlr, "MLR (continuous)"),
                     s02_phi_rows(fits_wls, "WLSMV (ordinal)"))
s02_plot_df$occasion <- factor(sub("^S(\\d)", "Session \\1", s02_plot_df$occasion),
                               levels = sub("^S(\\d)", "Session \\1", OCC))
s02_plot <- ggplot(s02_plot_df, aes(x = occasion, y = phi, ymin = lo, ymax = hi,
                                    shape = estimator)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_pointrange(position = position_dodge(width = 0.5),
                  colour = PAL_SUMMARY[["Neutral"]]) +
  scale_shape_manual(values = c(16, 17)) +
  labs(title = "PCQ dimensionality: probability-cost factor correlation at each assessment",
       subtitle = "Two-factor CFA; dashed line = one-factor model (correlation fixed at 1)",
       x = "Assessment", y = "Factor correlation (95% CI)", shape = "Estimator") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1), legend.position = "bottom")
save_summary(s02_plot, "S02_pcq_dimensionality.png")
rm(s02_phi_rows, s02_plot_df, s02_plot, fits_mlr, fits_wls)

# End of Section 2.


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 3 - Aim 2 COMPANION: four-construct RI-CLPM including positive affect\n")
cat("## positive-affect companion paragraph; supplement S4.1, S4.3, S7\n")
cat(strrep("#", 78), "\n", sep = "")


## =============================================================================
## SECTION 3. Aim 2 companion: four-construct latent RI-CLPM with positive affect
##            (supplement S4.1, S4.3, S7)
## =============================================================================
## What it does : Fits the random-intercept cross-lagged panel model (RI-CLPM) over the
##                four pre-speech assessments with probability, cost, state anxiety and
##                positive affect each measured by three item parcels, and reports its
##                lagged paths, same-session associations and Wald tests.
## Produces     : csv/h2_riclpm_contemporaneous.csv, csv/h2_riclpm_table1_paths.csv,
##                csv/h2_riclpm_wald_tests.csv, csv/h2_riclpm_companion_alt_ri.csv
##                (S7 sensitivity), sem_latent_riclpm_fit.rds; the positive-affect
##                paragraph of the Results; supplement S4.1 (Table S6), S4.3 (Table S8), S7
## Needs        : data file; ri_t1() and FREE_RI_T1_OWN from the setup
##
## Model, per construct v and session t:
##   parcels         three item parcels load on a session-specific factor F_vt
##   invariance      loadings and intercepts equal across sessions
##   decomposition   F_vt = RI_v + w_vt (random intercept + within-person component),
##                   both loadings 1, residual variance of F_vt fixed to 0
##   initial cond.   each RI covaries with its own construct's Session 1 component
##   dynamics        lagged paths among the w_vt, equal across the three transitions
##   residuals       the same parcel may covary with itself across sessions
## Scaling: each construct is divided by one constant, the Session 1 SD of its parcel
## mean, so latent variances are comparable across constructs.

## ---- 3.1 Packages and data -----------------------------------------------------
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tibble))
suppressPackageStartupMessages(library(lavaan))
data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw <- readr::read_csv(data_path, show_col_types = FALSE)

## ---- 3.2 Constructs and item columns -------------------------------------------
## L = probability, C = cost, B = state anxiety (BSAM), P = positive affect (PANAS-PA)
V      <- c("L", "C", "B", "P")
NMFULL <- c(L = "PCQ-Probability", C = "PCQ-Cost",
            B = "State anxiety",  P = "Positive affect")
n_items <- c(L = 7, C = 7, B = 6, P = 5)
## Pre-speech item columns: <stem>_<item>_p<session>
STEMS_PRE <- c(L = "pcq_pre_likelihood_%d_p%d",  C = "pcq_pre_consequences_%d_p%d",
               B = "bsam_pre_speech_%d_p%d",     P = "panas_pre_speech_%d_p%d")
## Stop early if the item-level columns are missing
if (!(sprintf(STEMS_PRE["L"], 1, 1) %in% names(raw)))
  stop("item columns are missing from ", data_path)

## ---- 3.3 Helper functions for this section -------------------------------------

## lavaan syntax of the latent RI-CLPM over the constructs in V (a global, so that
## 3.12 can refit it without probability). constrain = TRUE holds each lagged path
## equal across transitions (labels k_<outcome><predictor>); drop_ri = constructs
## whose random intercept is fixed to zero.
build <- function(constrain = TRUE, drop_ri = character(0)) {
  s <- c()
  for (v in V) {
    ## measurement part: loadings and intercepts equal across sessions
    for (t in 1:4) {
      s <- c(s,
             sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                     v, t, v, t, v, v, t, v, v, t),
             sprintf("%s%d_1 ~ i%s1*1", v, t, v),
             sprintf("%s%d_2 ~ i%s2*1", v, t, v),
             sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    }
    ## the same parcel's residuals covary across sessions
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE)) {
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    }
    ## factor means: 0 at Session 1, free afterwards
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    ## random intercept and within-person components
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) {
      s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    }
  }
  ## random-intercept (co)variances; dropped intercepts are fixed to zero
  for (v in drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
  for (q in combn(V, 2, simplify = FALSE)) {
    fix0 <- if (any(q %in% drop_ri)) "0*" else ""
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1], fix0, q[2]))
  }
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b, drop_ri))
  ## lagged paths and same-session residual covariances at Sessions 2-4
  for (t in 2:4) {
    for (y in V) {
      lab <- if (constrain) sprintf("k_%s%s*", y, V) else ""
      s <- c(s, paste0("w", y, t, " ~ ",
                       paste(sprintf("%sw%s%d", lab, V, t - 1), collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE)) {
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
    }
  }
  ## same-session covariances at Session 1
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

## TRUE when the latent covariance matrix is positive semi-definite (admissible).
admissible <- function(f)
  min(eigen(lavInspect(f, "cov.lv"), only.values = TRUE)$values) > -1e-6

## Standardized lagged paths (labels k_...) of a fitted model, one row per label.
grab <- function(f) {
  ss <- standardizedSolution(f)
  a  <- ss[grepl("^k_", ss$label) & ss$op == "~", ]
  a  <- a[!duplicated(a$label), ]
  a
}

## Print fit, admissibility and the standardized lagged paths of a fitted model;
## returns the lagged-path rows invisibly (NULL if the model did not converge).
report <- function(f, label) {
  cat("\n########", label, "########\n")
  if (!lavInspect(f, "converged")) {
    cat("DID NOT CONVERGE\n")
    return(invisible(NULL))
  }
  print(round(fitMeasures(f, c("chisq","df","pvalue","cfi","tli","rmsea","srmr")), 3))
  cat(sprintf("admissible solution: %s\n", ifelse(admissible(f), "YES", "NO")))
  a <- grab(f)
  a$pred <- NMFULL[substr(a$label, 4, 4)]
  a$out <- NMFULL[substr(a$label, 3, 3)]
  a <- a[order(match(a$pred, NMFULL), match(a$out, NMFULL)), ]
  print(data.frame(predictor = a$pred, outcome = a$out,
                   beta = round(a$est.std, 3), se = round(a$se, 3),
                   CI = sprintf("[%.3f, %.3f]", a$ci.lower, a$ci.upper),
                   p = round(a$pvalue, 4)),
        row.names = FALSE)
  invisible(a)
}

## ---- 3.4 Item parcels for the four pre-speech assessments ----------------------
## Items are ranked by their loading in a one-factor CFA at Session 1 and dealt into
## three parcels in serpentine order (1,2,3,3,2,1,...): PCQ subscales 3/2/2 items,
## BSAM 2/2/2, PANAS-PA 1/2/2.
cat("\n\n", strrep("=", 74), "\n", sep = "")
cat("ANCHOR: PRE-speech occasions\n")
cat(strrep("=", 74), "\n", sep = "")
companion_parcels <- lapply(V, function(v) {
  item_cols <- sprintf(STEMS_PRE[v], seq_len(n_items[v]), 1)
  f1 <- cfa(paste0("f =~ ", paste(item_cols, collapse = " + ")),
            data = raw, missing = "fiml", std.lv = TRUE)
  ld <- standardizedSolution(f1)
  ld <- ld[ld$op == "=~", ]
  split(seq_len(n_items[v])[order(ld$est.std, decreasing = TRUE)],
        rep_len(c(1, 2, 3, 3, 2, 1), n_items[v]))
})
names(companion_parcels) <- V

## Parcel score = mean of its items (missing if any item is missing), in columns
## named <construct><session>_<parcel>, e.g. L1_1.
companion_data <- tibble(pid = raw$participant_id)
for (v in V) for (t in 1:4) for (p in 1:3) {
  items <- sprintf(STEMS_PRE[v], companion_parcels[[v]][[as.character(p)]], t)
  companion_data[[sprintf("%s%d_%d", v, t, p)]] <- rowMeans(raw[, items], na.rm = FALSE)
}
## Divide each construct by the Session 1 SD of its parcel mean
for (v in V) {
  b <- sd(rowMeans(companion_data[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
  for (t in 1:4) for (p in 1:3) {
    pc <- sprintf("%s%d_%d", v, t, p)
    companion_data[[pc]] <- companion_data[[pc]] / b
  }
}
cat("parcel composition (item numbers):\n")
for (v in V) {
  cat(sprintf("  %-16s P1={%s} P2={%s} P3={%s}\n", NMFULL[v],
              paste(companion_parcels[[v]][["1"]], collapse = ","),
              paste(companion_parcels[[v]][["2"]], collapse = ","),
              paste(companion_parcels[[v]][["3"]], collapse = ",")))
}

## ---- 3.5 Fit with all four random intercepts free ------------------------------
## (The short names f_full, fit and ff are kept because anova() prints them as row labels.)
f_full <- sem(build(), data = companion_data, missing = "fiml", estimator = "ML")
report(f_full, "all four random intercepts free")

## ---- 3.6 The companion model: cost random intercept fixed to zero --------------
## If the solution above is inadmissible, one random intercept is fixed to zero. The
## reported companion fixes the cost random intercept. The usual rule (fix the random
## intercept whose variance is least determined, i.e. largest p) is recorded in
## companion_rule; when it picks another construct, that model is fitted as a
## sensitivity analysis (supplement S7).
companion_drop <- character(0)
companion_rule <- character(0)
if (!admissible(f_full)) {
  ri_var <- subset(parameterEstimates(f_full),
                   op == "~~" & lhs == rhs & grepl("^RI", lhs))
  companion_rule <- substr(ri_var$lhs[which.max(ri_var$pvalue)], 3, 3)
  companion_drop <- "C"
  cat(sprintf("\n  -> inadmissible; fixing the %s random intercept to zero\n",
              NMFULL[companion_drop]))
  cat(sprintf("     (least determined random intercept in this fit: %s)\n",
              NMFULL[companion_rule]))
}
## fit = the companion model reported in the paper
fit <- if (length(companion_drop)) {
  sem(build(drop_ri = companion_drop), data = companion_data, missing = "fiml", estimator = "ML")
} else f_full

## Report the companion, its likelihood-ratio test against the model with all random
## intercepts free, and (S7) the model that fixes the rule's choice instead.
if (length(companion_drop)) {
  report(fit, sprintf("COMPANION - %s random intercept fixed to zero",
                                NMFULL[companion_drop]))
  cat("\nLRT for dropping it:\n")
  print(anova(fit, f_full))
  if (!identical(companion_rule, companion_drop)) {
    fit_rule <- sem(build(drop_ri = companion_rule), data = companion_data,
                    missing = "fiml", estimator = "ML")
    a_rule <- report(fit_rule, sprintf(
      "SENSITIVITY (supplement S7) - %s random intercept fixed to zero instead",
      NMFULL[companion_rule]))
    if (!is.null(a_rule)) {
      if (!dir.exists("csv")) dir.create("csv")
      write.csv(data.frame(fixed_random_intercept = NMFULL[companion_rule],
                           admissible = admissible(fit_rule),
                           predictor = a_rule$pred, outcome = a_rule$out,
                           beta = a_rule$est.std, se = a_rule$se, p = a_rule$pvalue),
                "csv/h2_riclpm_companion_alt_ri.csv", row.names = FALSE)
    }
    rm(fit_rule, a_rule)
  }
}

## ---- 3.7 Measurement checks of the companion -----------------------------------
## Standardized parcel loadings at Session 1
pe <- parameterEstimates(fit, standardized = TRUE)
cat("\nstandardized parcel loadings at wave 1:\n")
for (v in V) {
  l <- pe[pe$op == "=~" & pe$lhs == paste0("F", v, "1"), ]
  cat(sprintf("  %-16s %s\n", NMFULL[v], paste(sprintf("%.2f", l$std.all), collapse = "  ")))
}
## Random-intercept variances (unstandardized)
cat("\nrandom-intercept variances:\n")
ri_var <- subset(parameterEstimates(fit), op == "~~" & lhs == rhs & grepl("^RI", lhs))
print(data.frame(factor = NMFULL[substr(ri_var$lhs, 3, 3)], variance = round(ri_var$est, 3),
                 se = round(ri_var$se, 3), p = round(ri_var$pvalue, 4)), row.names = FALSE)
## Loading invariance across sessions: remove the loading labels (loadings free) and
## compare with the companion
cat("\nloading invariance across waves (free vs equal):\n")
ff <- sem(gsub("l([LCBP])([23])\\*", "", build(drop_ri = companion_drop)),
          data = companion_data, missing = "fiml", estimator = "ML")
if (lavInspect(ff, "converged")) print(anova(ff, fit))

## ---- 3.8 Wald tests on the companion -------------------------------------------
## Directional asymmetry: is the path one way equal to the path the other way?
cat("\ndirectional asymmetry tests:\n")
for (pr in list(c("k_BL", "k_LB", "probability <-> anxiety"),
                c("k_BC", "k_CB", "cost <-> anxiety"),
                c("k_PL", "k_LP", "probability <-> positive affect"),
                c("k_PC", "k_CP", "cost <-> positive affect"))) {
  tst <- lavTestWald(fit, constraints = paste0(pr[1], " == ", pr[2]))
  cat(sprintf("  %-32s Wald chi2(%d) = %6.3f, p = %.3f\n",
              pr[3], tst$df, tst$stat, tst$p.value))
}
## Two predictors of the same outcome: probability vs positive affect as predictors of
## next-session anxiety (quoted in the Results)
w_pred <- lavTestWald(fit, constraints = "k_BL == k_BP")
cat("\npredictor comparison, same outcome:\n")
cat(sprintf("  %-32s Wald chi2(%d) = %6.3f, p = %.4f\n",
            "probability vs pos. affect", w_pred$df, w_pred$stat, w_pred$p.value))

## Collect the companion's results (saved to sem_latent_riclpm_fit.rds in 3.11)
res_pre <- list(fit = fit, fit_full = f_full,
                parcels = companion_parcels, dropped = companion_drop,
                data = companion_data, syntax = build(drop_ri = companion_drop),
                wald_pred = w_pred)
rm(companion_parcels, companion_data, f_full, fit,
   companion_drop, companion_rule, ri_var, pe, l, ff, w_pred, items, pc)

## ---- 3.9 Focal cross-lagged paths ----------------------------------------------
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

## ---- 3.10 Same-session (contemporaneous) associations --------------------------
## Correlations among the within-person components in the same session. At Session 1
## these are correlations among the w_v1 themselves; at Sessions 2-4 the w_vt are
## regressed on the previous session, so these are residual correlations, net of
## everything predictable from the preceding session.
ss_w <- standardizedSolution(res_pre$fit)
ss_w <- ss_w[ss_w$op == "~~" &
             grepl("^w[LCBP][1-4]$", ss_w$lhs) & grepl("^w[LCBP][1-4]$", ss_w$rhs) &
             ss_w$lhs != ss_w$rhs, ]
ct <- data.frame(
  session   = as.integer(substr(ss_w$lhs, 3, 3)),
  construct_1 = NMFULL[substr(ss_w$lhs, 2, 2)],
  construct_2 = NMFULL[substr(ss_w$rhs, 2, 2)],
  r  = ss_w$est.std, se = ss_w$se,
  ci_lower = ss_w$ci.lower, ci_upper = ss_w$ci.upper, p = ss_w$pvalue,
  row.names = NULL)
ct <- ct[order(ct$session), ]
rm(ss_w)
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

## ---- 3.11 Export the lagged paths, the Wald tests and the fit ------------------
## All 16 lagged paths of the companion (p unadjusted); the Results paragraph on the
## companion and supplement Figure S2 quote them.
paths_out <- data.frame(predictor = NMFULL[substr(A$label, 4, 4)],
                        outcome   = NMFULL[substr(A$label, 3, 3)],
                        beta = A$est.std, se = A$se,
                        ci_lower = A$ci.lower, ci_upper = A$ci.upper,
                        p = A$pvalue,
                        autoregressive = substr(A$label, 3, 3) == substr(A$label, 4, 4),
                        row.names = NULL)
write.csv(paths_out, "csv/h2_riclpm_table1_paths.csv", row.names = FALSE)

## The two Wald tests quoted for this model. Both are four-construct estimates: the
## asymmetry the Results quote for the primary model comes from Section 5.
w_asym <- lavTestWald(res_pre$fit, constraints = "k_BL == k_LB")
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

## ---- 3.12 Supplement S4.3: the companion without probability -------------------
## The cost -> next-session positive affect path when PCQ-Probability is omitted (same
## parcels, same fixed random intercept). build() reads the constructs from V, so V is
## set to the other three constructs for this one fit and restored afterwards.
V_all <- V
V <- c("C", "B", "P")
f_noL <- sem(build(drop_ri = intersect(res_pre$dropped, V)), data = res_pre$data,
             missing = "fiml", estimator = "ML")
V <- V_all
ss_noL <- standardizedSolution(f_noL)
i_noL <- match("k_PC", ss_noL$label)
cat(sprintf(paste0("\nS4.3 check: cost -> next-session positive affect with ",
                   "probability omitted: beta = %.3f, p = %.3f\n"),
            ss_noL$est.std[i_noL], ss_noL$pvalue[i_noL]))
rm(V_all, f_noL, ss_noL, i_noL)

## ---- 3.13 Supplement S7: lagged paths free at every transition -----------------
## The companion with the equality constraints on the lagged paths removed. This model
## is not supported by the data: the check prints the smallest eigenvalue of the latent
## covariance matrix and the largest standardized lagged estimate.
f_free4 <- suppressWarnings(sem(build(constrain = FALSE, drop_ri = res_pre$dropped),
                                data = res_pre$data, missing = "fiml", estimator = "ML"))
if (lavInspect(f_free4, "converged")) {
  S4 <- lavInspect(f_free4, "cov.lv")
  S4 <- (S4 + t(S4)) / 2
  s4 <- suppressWarnings(standardizedSolution(f_free4))
  cat(sprintf(paste0("\nS7 check: four-construct model with lagged paths free at every transition: ",
                     "min eigenvalue of the latent covariance matrix %.3f; largest |standardized lagged estimate| %.3f\n"),
              min(Re(eigen(S4, only.values = TRUE)$values)),
              max(abs(s4$est.std[s4$op == "~"]), na.rm = TRUE)))
} else {
  cat("\nS7 check: four-construct model with lagged paths free at every transition did not converge.\n")
}
rm(f_free4)

## ---- 3.14 Summary graph --------------------------------------------------------
## The twelve cross-lagged paths of the companion (standardized, 95% CI), one panel per
## next-session outcome, coloured by predictor. Intervals that cross 0 are not reliable.
s03_names <- c(`PCQ-Probability` = "Probability", `PCQ-Cost` = "Cost",
               `State anxiety` = "State anxiety", `Positive affect` = "Positive affect")
s03_plot_df <- paths_out[!paths_out$autoregressive, ]
s03_plot_df$predictor <- factor(s03_names[s03_plot_df$predictor], levels = s03_names)
s03_plot_df$outcome <- factor(paste("Next-session", tolower(s03_names[s03_plot_df$outcome])),
                              levels = paste("Next-session", tolower(s03_names)))
s03_plot <- ggplot(s03_plot_df, aes(x = beta, y = predictor, xmin = ci_lower, xmax = ci_upper,
                                    colour = predictor)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_pointrange() +
  facet_wrap(~ outcome, ncol = 2, scales = "free_y") +
  scale_colour_manual(values = PAL_SUMMARY, guide = "none") +
  labs(title = "Four-construct companion model: cross-lagged paths",
       subtitle = "Pre-speech Sessions 1-4; paths equal across transitions; cost random intercept fixed at 0",
       x = "Standardized lagged path (beta, 95% CI)", y = "Predictor (previous session)") +
  theme_minimal(base_size = 11)
save_summary(s03_plot, "S03_companion_four_construct.png")
rm(s03_names, s03_plot_df, s03_plot)

# End of Section 3.


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 4 - longitudinal measurement invariance\n")
cat("## Results, first paragraph of Trajectories of PCQ Change Across Treatment; supplement S8\n")
cat(strrep("#", 78), "\n", sep = "")


## =============================================================================
## SECTION 4. Longitudinal measurement invariance of PCQ, BSAM and PANAS-PA
##            (supplement S8)
## =============================================================================
## What it does : Tests whether each measure means the same thing at the four
##                pre-speech assessments: configural -> weak (equal loadings) ->
##                strong (equal intercepts), and, where strong invariance is rejected,
##                partial strong invariance with the most discrepant intercept freed.
## Produces     : console tables (Results, first paragraph of the trajectories
##                subsection; supplement S8); longitudinal_invariance.rds
## Needs        : data file only
##
## Conventions:
##   * the same three item parcels per factor as the panel models (so the assumption is
##     tested at the level at which it is made);
##   * the same parcel's residuals covary across sessions from the outset;
##   * identification: Session 1 factor mean 0 and variance 1; the first parcel's
##     loading and intercept are equal across sessions in every model;
##   * evaluation by scaled likelihood-ratio test together with the change in CFI and
##     RMSEA (the LRT is highly powered at this N). Strong invariance licenses levels
##     and difference scores (Aim 1); weak invariance licenses lagged paths (Aim 2).
## Invariance across all eight pre- and post-speech assessments is in Section 13.

## ---- 4.1 Packages and data -----------------------------------------------------
suppressPackageStartupMessages(library(lavaan))
suppressPackageStartupMessages(library(dplyr))
options(width = 112)
raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                       show_col_types = FALSE)

## ---- 4.2 Helper functions for this section -------------------------------------

## Print a heading framed by lines of "=".
sep <- function(s) cat("\n\n", strrep("=", 92), "\n", s, "\n", strrep("=", 92), "\n", sep = "")

## Add parcel columns <tag>_t<session>_p<parcel> for one scale to dat and return it.
## Items are ranked and dealt into three parcels exactly as in Section 3.
add_parcels <- function(dat, stem, n_items, tag) {
  item_cols <- sprintf(stem, seq_len(n_items), 1)
  f1 <- cfa(paste0("f =~ ", paste(item_cols, collapse = " + ")), data = dat,
            missing = "fiml", std.lv = TRUE)
  ld <- standardizedSolution(f1)
  ld <- ld[ld$op == "=~", ]
  grp <- split(seq_len(n_items)[order(ld$est.std, decreasing = TRUE)],
               rep_len(c(1, 2, 3, 3, 2, 1), n_items))
  for (t in 1:4) for (p in 1:3) {
    dat[[sprintf("%s_t%d_p%d", tag, t, p)]] <-
      rowMeans(dat[, sprintf(stem, grp[[as.character(p)]], t)], na.rm = FALSE)
  }
  dat
}

## lavaan syntax of the longitudinal CFA. tags: named vector factor -> parcel prefix;
## level: "configural", "weak" or "strong"; free_int: intercepts ("<factor>_<t>_<i>")
## left free in a strong model (partial strong invariance).
build <- function(tags, level, free_int = character(0)) {
  s <- c()
  for (f in names(tags)) for (t in 1:4) {
    cols <- sprintf("%s_t%d_p%d", tags[[f]], t, 1:3)
    ## loadings: parcel 1 is the anchor (equal across sessions in every model)
    tm <- character(3)
    for (i in 1:3) {
      lab <- if (i == 1) sprintf("la%s*", f)
             else if (level == "configural") sprintf("l%s_%d_%d*", f, t, i)
             else sprintf("l%s_%d*", f, i)
      tm[i] <- paste0(lab, cols[i])
    }
    s <- c(s, sprintf("F%s%d =~ %s", f, t, paste(tm, collapse = " + ")))
    ## intercepts: equal across sessions only in the strong model
    for (i in 1:3) {
      key <- sprintf("%s_%d_%d", f, t, i)
      lab <- if (i == 1) sprintf("ia%s*", f)
             else if (level %in% c("configural", "weak") || key %in% free_int)
               sprintf("i%s_%d_%d*", f, t, i)
             else sprintf("i%s_%d*", f, i)
      s <- c(s, sprintf("%s ~ %s1", cols[i], lab))
    }
    ## Session 1 carries the metric: mean 0, variance 1
    s <- c(s, if (t == 1) c(sprintf("F%s1 ~ 0*1", f), sprintf("F%s1 ~~ 1*F%s1", f, f))
              else c(sprintf("F%s%d ~ 1", f, t), sprintf("F%s%d ~~ F%s%d", f, t, f, t)))
  }
  ## residual covariances of the same parcel across sessions
  for (f in names(tags)) for (i in 1:3) {
    ci <- sprintf("%s_t%d_p%d", tags[[f]], 1:4, i)
    for (a in 1:4) for (b in 1:4) if (a < b) s <- c(s, sprintf("%s ~~ %s", ci[a], ci[b]))
  }
  ## two-factor measures: the factors covary within each session
  if (length(tags) > 1) for (q in combn(names(tags), 2, simplify = FALSE))
    for (t in 1:4) s <- c(s, sprintf("F%s%d ~~ F%s%d", q[1], t, q[2], t))
  paste(s, collapse = "\n")
}

## One row of scaled fit indices for a fitted model labelled nm.
G <- c("chisq.scaled", "df", "cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")
row_of <- function(f, nm) {
  v <- fitMeasures(f, G)
  data.frame(model = nm, chisq = round(v[[1]], 2), df = v[[2]],
             CFI = round(v[[3]], 3), TLI = round(v[[4]], 3),
             RMSEA = round(v[[5]], 3), SRMR = round(v[[6]], 3))
}

## Partial strong invariance, used by run_seq() when strong invariance is rejected.
## Score tests per intercept equality constraint (modindices() ignores equality
## constraints) find the most discrepant intercept; that one is freed and the model
## refitted. Prints the results; returns the partial-strong fit, or NULL.
partial_strong <- function(fits, tags) {
  cat("\n  strong invariance rejected by the LRT. Score tests on the intercept\n")
  cat("  equality constraints (largest first):\n")
  pt <- parTable(fits$strong)
  sc <- lavTestScore(fits$strong, univariate = TRUE)$uni
  ## describe each constraint by the two parameters it equates
  par_name <- function(id) {
    r <- pt[pt$plabel == id, ]
    if (!nrow(r)) return(id)
    sprintf("%s %s %s", r$lhs[1], r$op[1], r$rhs[1])
  }
  sc$what <- vapply(seq_len(nrow(sc)),
                    function(i) sprintf("%s = %s", par_name(sc$lhs[i]), par_name(sc$rhs[i])),
                    character(1))
  sc <- sc[grepl("~1", sc$what), ]
  sc <- sc[order(-sc$X2), ]
  print(head(sc[, c("what", "X2", "df", "p.value")], 5), row.names = FALSE)
  ## free the intercept with the largest score test and refit
  tgt <- sub(" ~1.*$", "", head(sc$what, 1))
  key <- NULL
  for (f in names(tags)) for (t in 1:4) for (i in 2:3) {
    if (identical(sprintf("%s_t%d_p%d", tags[[f]], t, i), tgt))
      key <- sprintf("%s_%d_%d", f, t, i)
  }
  if (is.null(key)) return(NULL)
  fp <- cfa(build(tags, "strong", free_int = key), data = raw,
            estimator = "MLR", missing = "fiml", auto.fix.first = FALSE)
  cat(sprintf("\n  partial strong invariance, freeing the intercept of %s:\n", tgt))
  print(row_of(fp, "partial strong"), row.names = FALSE)
  lr2 <- lavTestLRT(fits$weak, fp, method = "satorra.bentler.2010")
  cat(sprintf("  weak vs partial strong: scaled chi2(%d) = %6.2f, p = %.4f\n",
              lr2$`Df diff`[2], lr2$`Chisq diff`[2], lr2$`Pr(>Chisq)`[2]))
  ## size of the non-invariance: freed intercept vs the mean of the other sessions'
  ## intercepts of the same parcel, in indicator SD units
  pe <- parameterEstimates(fp)
  free_v <- pe$est[pe$op == "~1" & pe$lhs == tgt][1]
  sib <- grep(sprintf("^%s_t[0-9]_p%s$", sub("_t[0-9]_p[0-9]$", "", tgt),
                      sub("^.*_p", "", tgt)), pe$lhs, value = TRUE)
  others <- pe$est[pe$op == "~1" & pe$lhs %in% setdiff(sib, tgt)]
  sdv <- sd(raw[[tgt]], na.rm = TRUE)
  cat(sprintf("  freed intercept %.3f vs common %.3f -> difference %.2f indicator SD\n",
              free_v, mean(others), abs(free_v - mean(others)) / sdv))
  fp
}

## Fit configural, weak and strong models for one measure, print the fit table and the
## scaled LRTs, and test partial strong invariance if strong is rejected.
## Returns the fits invisibly (list: configural, weak, strong[, partial]).
run_seq <- function(tags, label) {
  fits <- list()
  tab <- data.frame()
  for (lv in c("configural", "weak", "strong")) {
    ## auto.fix.first = FALSE: otherwise lavaan also fixes the (labelled) first loading
    ## to 1, which with Var(F1) = 1 over-identifies the model.
    f <- cfa(build(tags, lv), data = raw, estimator = "MLR", missing = "fiml",
             auto.fix.first = FALSE)
    fits[[lv]] <- f
    tab <- rbind(tab, row_of(f, lv))
  }
  tab$dCFI <- c(NA, round(diff(tab$CFI), 3))
  tab$dRMSEA <- c(NA, round(diff(tab$RMSEA), 3))
  cat(sprintf("\n---- %s ----\n", label))
  print(tab, row.names = FALSE)
  for (i in 2:3) {
    lr <- lavTestLRT(fits[[i - 1]], fits[[i]], method = "satorra.bentler.2010")
    cat(sprintf("  %-10s vs %-6s: scaled chi2(%d) = %6.2f, p = %.4f\n",
                names(fits)[i - 1], names(fits)[i],
                lr$`Df diff`[2], lr$`Chisq diff`[2], lr$`Pr(>Chisq)`[2]))
  }
  lr <- lavTestLRT(fits$weak, fits$strong, method = "satorra.bentler.2010")
  if (lr$`Pr(>Chisq)`[2] < .05) {
    fp <- partial_strong(fits, tags)
    if (!is.null(fp)) fits$partial <- fp
  }
  invisible(fits)
}

## ---- 4.3 Parcels for the four pre-speech assessments ---------------------------
raw <- add_parcels(raw, "pcq_pre_likelihood_%d_p%d",    7, "Lpre")
raw <- add_parcels(raw, "pcq_pre_consequences_%d_p%d",  7, "Cpre")
raw <- add_parcels(raw, "bsam_pre_speech_%d_p%d",       6, "B")
raw <- add_parcels(raw, "panas_pre_speech_%d_p%d",      5, "P")

## ---- 4.4 PCQ: two correlated factors (probability, cost) -----------------------
sep("PCQ, TWO CORRELATED FACTORS, PRE-SPEECH OCCASIONS t1-t4")
pre <- run_seq(c(L = "Lpre", C = "Cpre"), "PCQ pre-speech")

## ---- 4.5 BSAM (state anxiety): one factor --------------------------------------
sep("BSAM, ONE FACTOR, PRE-SPEECH OCCASIONS t1-t4")
bsam <- run_seq(c(B = "B"), "BSAM pre-speech")

## ---- 4.6 PANAS-PA (positive affect): one factor --------------------------------
sep("PANAS-PA, ONE FACTOR, PRE-SPEECH OCCASIONS t1-t4")
panas <- run_seq(c(P = "P"), "PANAS-PA pre-speech")

## ---- 4.7 Save the fits ---------------------------------------------------------
saveRDS(list(pcq_pre = pre, bsam = bsam, panas = panas),
        "longitudinal_invariance.rds")
cat("\nSaved longitudinal_invariance.rds\n")

## ---- 4.8 Summary graph ---------------------------------------------------------
## Scaled CFI and RMSEA of each measure at each level of invariance. Flat lines mean
## the added equality constraints cost little fit.
s04_fits <- list(PCQ = pre, `State anxiety` = bsam, `Positive affect` = panas)
s04_plot_df <- do.call(rbind, lapply(names(s04_fits), function(m) {
  rows <- do.call(rbind, lapply(names(s04_fits[[m]]),
                                function(lv) row_of(s04_fits[[m]][[lv]], lv)))
  data.frame(measure = m, rows)
}))
s04_plot_df <- rbind(
  data.frame(s04_plot_df[, c("measure", "model")], index = "CFI (scaled)",
             value = s04_plot_df$CFI),
  data.frame(s04_plot_df[, c("measure", "model")], index = "RMSEA (scaled)",
             value = s04_plot_df$RMSEA))
s04_plot_df$model <- factor(s04_plot_df$model,
                            levels = c("configural", "weak", "strong", "partial"),
                            labels = c("Configural", "Weak", "Strong", "Partial strong"))
s04_plot_df$measure <- factor(s04_plot_df$measure, levels = names(s04_fits))
s04_plot <- ggplot(s04_plot_df, aes(x = model, y = value, colour = measure, group = measure)) +
  geom_line() +
  geom_point(size = 2.5) +
  facet_wrap(~ index, scales = "free_y") +
  scale_colour_manual(values = c(PCQ = PAL_SUMMARY[["Neutral"]],
                                 `State anxiety` = PAL_SUMMARY[["State anxiety"]],
                                 `Positive affect` = PAL_SUMMARY[["Positive affect"]])) +
  labs(title = "Longitudinal measurement invariance across the four pre-speech assessments",
       subtitle = "PCQ: two factors (probability, cost); state anxiety (BSAM) and positive affect (PANAS-PA): one factor",
       x = "Level of invariance", y = "Fit index", colour = "Measure") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
save_summary(s04_plot, "S04_measurement_invariance.png")
rm(s04_fits, s04_plot_df, s04_plot)

# End of Section 4.


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 5 - PRIMARY Aim 2 model: three-construct RI-CLPM\n")
cat("## main-text Figure 2 and its numbers in the Results\n")
cat(strrep("#", 78), "\n", sep = "")


## =============================================================================
## SECTION 5. Four-occasion Aim 2 panel model (supplement S11, S12)
## =============================================================================
## What it does : Fits the pre-speech latent RI-CLPM over probability, cost and state
##                anxiety. The reported model holds every lagged path equal across the
##                three transitions (fit_pooled); the transition-specific model (fit) is
##                tested against it. Then: Wald tests, the indirect path cost ->
##                probability -> anxiety, the initial-condition specifications, and the
##                paths held equal on the standardized scale.
## Produces     : the four-occasion panel-model numbers; supplement S11,
##                S12 (Table S14); csv/h2_transition_homogeneity.csv,
##                csv/h2_autoregressions.csv, csv/h2_v43_pooled_lagged.csv,
##                csv/h2_v43_table1_block{A,B}_*.csv, csv/h2_pooled_wald_tests.csv,
##                csv/h2_indirect_cost_probability_anxiety.csv,
##                csv/h2_initial_condition_*.csv, csv/h2_standardized_equality*.csv;
##                sem_h2_primary_v43.rds (read by later sections)
## Needs        : data file; ri_t1() and FREE_RI_T1_OWN from the setup
##
## Measurement and scaling are those of Section 3 (three parcels per construct; each
## construct divided by its Session 1 SD). Each random intercept covaries with its own
## construct's Session 1 within-person component (Andersen, 2022). In the
## transition-specific model each lagged path is estimated at each transition, except
## that the Session 1->2 and 2->3 autoregressions share one parameter (label AR12):
## freeing them too is inadmissible (Section 13).
## Lagged-path labels: k<tag>_<outcome><predictor>, tag = T1, T2, T3 (transition),
## AR12 (tied autoregression) or ALL (reported model, one parameter per path).
## Construct letters: B = state anxiety, L = probability, C = cost.

## ---- 5.1 Packages and data -----------------------------------------------------
suppressPackageStartupMessages(library(lavaan))
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tibble))
options(width = 108)
raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                       show_col_types = FALSE)
dir.create("csv", showWarnings = FALSE)

## ---- 5.2 Constructs and item columns -------------------------------------------
V  <- c("B", "L", "C")                       # anxiety, probability, cost
NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
N_ITEMS <- c(L = 7, C = 7, B = 6)
STEM <- c(L = "pcq_pre_likelihood_%d_p%d", C = "pcq_pre_consequences_%d_p%d",
          B = "bsam_pre_speech_%d_p%d")

## ---- 5.3 Helper functions for this section -------------------------------------

## Label tag of the lagged path predictor x -> outcome y at transition t (t -> t+1):
## "AR12" for the tied Session 1->2 and 2->3 autoregressions, otherwise "T<t>".
lab_of <- function(y, x, t) if (y == x && t %in% c(1, 2)) "AR12" else paste0("T", t)

## Measurement lines of one construct v: parcels load on F<v><t> (loadings and
## intercepts equal across sessions), residual covariances of each parcel across
## sessions, factor means (0 at Session 1), and the random intercept RI<v>.
measurement_lines <- function(v) {
  s <- c()
  for (t in 1:4) {
    s <- c(s,
           sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                   v, t, v, t, v, v, t, v, v, t),
           sprintf("%s%d_1 ~ i%s1*1", v, t, v),
           sprintf("%s%d_2 ~ i%s2*1", v, t, v),
           sprintf("%s%d_3 ~ i%s3*1", v, t, v))
  }
  for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE)) {
    s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
  }
  s <- c(s, sprintf("F%s1 ~ 0*1", v))
  for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
  s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
  s
}

## Smallest eigenvalue of the latent covariance matrix (admissible if > -1e-6).
h2_adm <- function(f) {
  S <- lavInspect(f, "cov.lv")
  S <- (S + t(S)) / 2
  min(Re(eigen(S, only.values = TRUE)$values))
}

## Standardized value of each pooled lagged path (in the row order of kp) at
## transition t -> t+1. Reads kp and kp_all (step 5.11).
std_at <- function(t) kp_all$est.std[match(paste(kp$label, t + 1),
                                           paste(kp_all$label, substr(kp_all$lhs, 3, 3)))]

## Helpers for the indirect path (step 5.13). They read fit_pooled and its parameter
## table pt_i.
## std_of: all standardized estimates of fit_pooled for a vector x of free parameters.
std_of <- function(x) {
  M <- lavaan:::lav_model_set_parameters(fit_pooled@Model, x = x)
  lavaan:::lav_standardize_all(fit_pooled,
                               est = lavaan:::lav_model_get_parameters(M, type = "user"))
}
## at: row of pt_i holding pooled path label l in the equation of session t.
at <- function(l, t) which(pt_i$label == l & pt_i$op == "~" &
                             pt_i$lhs == paste0("w", substr(l, 6, 6), t))[1]
## route: standardized indirect effect cost -> probability -> anxiety from Session s1
## to s1 + 2, and the sum of all three two-step routes from cost to anxiety.
route <- function(s, s1) {
  ind <- s[at("kALL_LC", s1 + 1)] * s[at("kALL_BL", s1 + 2)]
  tot <- ind + s[at("kALL_BC", s1 + 1)] * s[at("kALL_BB", s1 + 2)] +
    s[at("kALL_CC", s1 + 1)] * s[at("kALL_BC", s1 + 2)]
  c(ind, tot)
}
## Monte Carlo 95% CI and two-sided p of a vector of draws.
mc_ci <- function(z) unname(quantile(z, c(.025, .975), na.rm = TRUE))
mc_p <- function(z) 2 * min(mean(z <= 0, na.rm = TRUE), mean(z >= 0, na.rm = TRUE))

## Helpers for the initial-condition specifications (step 5.15).
## syn_ic: rewrite the nine RI ~~ Session 1 component lines of syntax s; mode "none"
## fixes all nine at 0 (conventional), "all" frees all nine (specification B).
syn_ic <- function(s, mode) {
  L <- strsplit(s, "\n")[[1]]
  i <- grepl("^RI[BLC] ~~ (0\\*)?w[BLC]1$", L)
  stopifnot(sum(i) == 9)
  L[i] <- sub("~~ (0\\*)?w", if (mode == "none") "~~ 0*w" else "~~ w", L[i])
  paste(L, collapse = "\n")
}
## ic_lrt: likelihood-ratio test of IC[[restricted]] against IC[[general]].
ic_lrt <- function(restricted, general, label) {
  z <- lavTestLRT(IC[[restricted]], IC[[general]])
  data.frame(test = label, chisq = z$`Chisq diff`[2], df = z$`Df diff`[2],
             p = z$`Pr(>Chisq)`[2])
}
## ic_cov: standardized covariances of each random intercept with the Session 1
## within-person components that are free in model f.
ic_cov <- function(f, tag) {
  z <- standardizedSolution(f)
  z <- z[z$op == "~~" & grepl("^RI", z$lhs) & grepl("^w[BLC]1$", z$rhs) & z$se > 0, ]
  data.frame(model = tag, random_intercept = NM[substr(z$lhs, 3, 3)],
             session1_component = NM[substr(z$rhs, 2, 2)],
             r = z$est.std, se = z$se, p = z$pvalue, row.names = NULL)
}
## ic_paths: pooled lagged paths of model f, standardized at Session 1->2 (beta, p) and
## unstandardized (b, se, p).
ic_paths <- function(f, tag) {
  z <- standardizedSolution(f)
  z <- z[grepl("^kALL_", z$label) & z$op == "~", ]
  z <- z[!duplicated(z$label), ]
  u <- parameterEstimates(f)
  u <- u[grepl("^kALL_", u$label) & u$op == "~", ]
  u <- u[match(z$label, u$label), ]
  data.frame(specification = tag, predictor = NM[substr(z$label, 7, 7)],
             outcome = NM[substr(z$label, 6, 6)], beta = z$est.std, p = z$pvalue,
             b = u$est, b_se = u$se, b_p = u$pvalue, row.names = NULL)
}
## ic_riv: unstandardized random-intercept variances of model f.
ic_riv <- function(f, tag) {
  z <- subset(parameterEstimates(f), op == "~~" & lhs == rhs & grepl("^RI", lhs))
  data.frame(specification = tag, construct = NM[substr(z$lhs, 3, 3)], variance = z$est,
             se = z$se, p = z$pvalue, row.names = NULL)
}

## Helpers for the paths held equal on the standardized scale (step 5.16).
## se_k: label of the standardized lagged path x -> y.
se_k <- function(y, x) sprintf("g_%s%s", y, x)
## se_R: correlation of within-person components a and b at session t, as a number or
## a label (c1_ = Session 1 correlation; r<t>_ = model-implied, defined in the syntax).
se_R <- function(t, a, b) {
  if (a == b) return("1")
  qq <- V[sort(match(c(a, b), V))]
  if (t == 1) sprintf("c1_%s%s", qq[1], qq[2]) else sprintf("r%d_%s%s", t, qq[1], qq[2])
}
## se_ex: the part of the (co)variance of within-person components y and y2 at session t
## explained by the lagged paths: sum over predictor pairs of path * path * correlation.
se_ex <- function(y, y2, t) {
  terms <- lapply(V, function(x) lapply(V, function(x2)
    sprintf("%s*%s*%s", se_k(y, x), se_k(y2, x2), se_R(t - 1, x, x2))))
  paste(unlist(terms), collapse = " + ")
}
## sdw: SD of within-person component w<v><t> in latent covariance matrix S.
sdw <- function(S, v, t) sqrt(S[sprintf("w%s%d", v, t), sprintf("w%s%d", v, t)])
## se_row: one row of fit indices and admissibility for model f (NA if it failed).
se_row <- function(f, tag) {
  if (inherits(f, "try-error") || !lavInspect(f, "converged"))
    return(data.frame(solution = tag, chisq = NA, df = NA, cfi = NA, rmsea = NA, srmr = NA,
                      aic = NA, bic = NA, admissible = FALSE, min_eigenvalue = NA))
  m <- fitMeasures(f, c("chisq", "df", "cfi", "rmsea", "srmr", "aic", "bic"))
  e <- h2_adm(f)
  data.frame(solution = tag, chisq = m[["chisq"]], df = m[["df"]], cfi = m[["cfi"]],
             rmsea = m[["rmsea"]], srmr = m[["srmr"]], aic = m[["aic"]], bic = m[["bic"]],
             admissible = e > -1e-6, min_eigenvalue = e)
}

## ---- 5.4 Item parcels and scaling ----------------------------------------------
## Same parcel rule as Section 3: rank items by their Session 1 loading, deal them into
## three parcels in serpentine order.
pmap <- lapply(V, function(v) {
  item_cols <- sprintf(STEM[v], seq_len(N_ITEMS[v]), 1)
  f1 <- cfa(paste0("f =~ ", paste(item_cols, collapse = " + ")), data = raw,
            missing = "fiml", std.lv = TRUE)
  ld <- standardizedSolution(f1)
  ld <- ld[ld$op == "=~", ]
  split(seq_len(N_ITEMS[v])[order(ld$est.std, decreasing = TRUE)],
        rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS[v]))
})
names(pmap) <- V
## Parcel scores in columns <construct><session>_<parcel>
d <- tibble(pid = raw$participant_id)
for (v in V) for (t in 1:4) for (p in 1:3) {
  d[[sprintf("%s%d_%d", v, t, p)]] <-
    rowMeans(raw[, sprintf(STEM[v], pmap[[v]][[as.character(p)]], t)], na.rm = FALSE)
}
## Divide each construct by the Session 1 SD of its parcel mean
for (v in V) {
  b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
  for (t in 1:4) for (p in 1:3) {
    d[[sprintf("%s%d_%d", v, t, p)]] <- d[[sprintf("%s%d_%d", v, t, p)]] / b
  }
}

## ---- 5.5 Model syntax: transition-specific RI-CLPM -----------------------------
## Measurement part, then each factor = random intercept + within-person component.
syn_lines <- c()
for (v in V) {
  syn_lines <- c(syn_lines, measurement_lines(v))
  for (t in 1:4) {
    syn_lines <- c(syn_lines, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                              sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
  }
}
## Random intercepts covary; each covaries with its own Session 1 component (ri_t1)
for (q in combn(V, 2, simplify = FALSE)) {
  syn_lines <- c(syn_lines, sprintf("RI%s ~~ RI%s", q[1], q[2]))
}
for (v1 in V) for (v2 in V) syn_lines <- c(syn_lines, ri_t1(v1, v2))
## Lagged paths at Sessions 2-4 (labelled per transition) and same-session residual
## covariances
for (t in 2:4) {
  for (y in V) {
    tm <- vapply(V, function(x) sprintf("k%s_%s%s*w%s%d", lab_of(y, x, t - 1), y, x, x, t - 1),
                 character(1))
    syn_lines <- c(syn_lines, paste0("w", y, t, " ~ ", paste(tm, collapse = " + ")))
  }
  for (q in combn(V, 2, simplify = FALSE)) {
    syn_lines <- c(syn_lines, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
  }
}
## Same-session covariances at Session 1
for (q in combn(V, 2, simplify = FALSE)) {
  syn_lines <- c(syn_lines, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
}
syn <- paste(syn_lines, collapse = "\n")
rm(syn_lines, tm, v1, v2)

## ---- 5.6 Fit the transition-specific and the reported (pooled) model -----------
fit <- sem(syn, data = d, missing = "fiml", estimator = "ML")
## The reported model: the same syntax with one label per lagged path across the three
## transitions
syn_pooled <- gsub("k(T[123]|AR12)_", "kALL_", syn)
fit_pooled <- sem(syn_pooled, data = d, missing = "fiml", estimator = "ML")
## Admissibility and fit of the transition-specific model
ev <- h2_adm(fit)
fm <- fitMeasures(fit, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
cat("\n================ PRIMARY H2 MODEL ================\n")
cat("Transition-specific model (supplement Table S14):\n")
cat(sprintf("admissible: %s (min eigenvalue %.4f)\n", ev > -1e-6, ev))
cat(sprintf("chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f\n",
            fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]],
            fm[["rmsea"]], fm[["srmr"]]))
ss <- standardizedSolution(fit)

## ---- 5.7 Block A: same-session associations (four-occasion model) ---------------
## Correlations among the within-person components in the same session (residual
## correlations at Sessions 2-4).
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

## ---- 5.8 Block B: lagged paths by transition (transition-specific model) -------
## Supplement Table S14; p unadjusted. One row per transition x outcome x predictor.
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
cat("\n---- Block B: lagged paths by transition, transition-specific model (p unadjusted) ----\n")
print(data.frame(transition = blockB$transition, predictor = blockB$predictor,
                 outcome = blockB$outcome, beta = round(blockB$beta, 3),
                 p = round(blockB$p, 4)),
      row.names = FALSE)

## Directional asymmetry at each transition: appraisal -> anxiety vs anxiety -> appraisal
cat("\n---- Directional asymmetry (Wald), per transition ----\n")
for (t in 1:3) for (pr in list(c("B", "L"), c("B", "C"))) {
  a <- sprintf("k%s_%s%s", lab_of(pr[1], pr[2], t), pr[1], pr[2])
  b <- sprintf("k%s_%s%s", lab_of(pr[2], pr[1], t), pr[2], pr[1])
  w <- try(lavTestWald(fit, constraints = paste0(a, " == ", b)), silent = TRUE)
  if (!inherits(w, "try-error"))
    cat(sprintf("  t%d->t%d  %s <-> %s: chi2(%d) = %6.3f, p = %.4f\n",
                t, t + 1, NM[pr[2]], NM[pr[1]], w$df, w$stat, w$p.value))
}

## ---- 5.9 Is each lagged path equal across transitions? -------------------------
## Wald test per path in the transition-specific model (2 df; 1 df for an
## autoregression, whose first two transitions are already tied). With the LRT in 5.11
## these license reporting one pooled path per predictor.
cat("\n---- Per-path tests of equality across transitions (transition-specific model) ----\n")
h2_transition_homogeneity <- do.call(rbind, lapply(
  list(c("B", "L"), c("B", "C"), c("L", "B"), c("L", "C"), c("C", "B"), c("C", "L"),
       c("B", "B"), c("L", "L"), c("C", "C")),
  function(q) {
    y <- q[1]
    x <- q[2]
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
write.csv(h2_transition_homogeneity, "csv/h2_transition_homogeneity.csv",
          row.names = FALSE)

## ---- 5.10 Autoregressive paths of the transition-specific model ----------------
## The pooled autoregressions are in csv/h2_v43_pooled_lagged.csv.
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

## ---- 5.11 The reported model: lagged paths equal across transitions ------------
## The Results report each path standardized at the Session 1->2 transition, with that
## estimate's p value; the unstandardized estimate (the single pooled parameter) is
## shown beside it as b, CI and p.
sp <- standardizedSolution(fit_pooled)
kp <- sp[grepl("^kALL_", sp$label) & sp$op == "~", ]
kp_all <- kp                                  # standardized at every transition
kp <- kp[!duplicated(kp$label), ]             # first occurrence = Session 1->2
kp$type <- ifelse(substr(kp$label, 6, 6) == substr(kp$label, 7, 7),
                  "autoregression", "cross-lag")
pu <- parameterEstimates(fit_pooled)
pu <- pu[grepl("^kALL_", pu$label) & pu$op == "~", ]
pu <- pu[match(kp$label, pu$label), ]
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
## Likelihood-ratio test and information criteria: transition-specific vs pooled
lr <- lavTestLRT(fit_pooled, fit)
cat(sprintf("\nLRT transition-specific vs pooled: chi2(%d) = %.2f, p = %.4f\n",
            lr$`Df diff`[2], lr$`Chisq diff`[2], lr$`Pr(>Chisq)`[2]))
cat(sprintf("AIC: transition-specific %.2f vs pooled %.2f | BIC: transition-specific %.2f vs pooled %.2f\n",
            fitMeasures(fit, "aic"), fmp[["aic"]], fitMeasures(fit, "bic"), fmp[["bic"]]))

## ---- 5.12 Wald tests on the reported model -------------------------------------
## Directional asymmetry of each pair, and the two appraisals compared as predictors of
## next-session anxiety.
h2_pooled_wald <- do.call(rbind, lapply(list(
  c("kALL_BL == kALL_LB", "probability -> anxiety vs anxiety -> probability"),
  c("kALL_BC == kALL_CB", "cost -> anxiety vs anxiety -> cost"),
  c("kALL_CL == kALL_LC", "probability -> cost vs cost -> probability"),
  c("kALL_BL == kALL_BC", "probability -> anxiety vs cost -> anxiety")),
  function(z) {
    wt <- lavTestWald(fit_pooled, constraints = z[1])
    data.frame(test = z[2], chisq = wt$stat, df = wt$df, p = wt$p.value)
  }))
cat("\n---- Wald tests, reported model ----\n")
for (i in seq_len(nrow(h2_pooled_wald))) {
  cat(sprintf("  %-50s chi2(%d) = %.2f, p = %.4f\n", h2_pooled_wald$test[i],
              h2_pooled_wald$df[i], h2_pooled_wald$chisq[i], h2_pooled_wald$p[i]))
}
wp <- lavTestWald(fit_pooled, constraints = "kALL_BL == kALL_LB")

## ---- 5.13 Indirect path: cost -> probability -> anxiety (supplement S12) -------
## Unstandardized indirect effect = product of the two pooled parameters (kALL_LC x
## kALL_BL). Standardized indirect effect from Session s to s + 2 = product of the two
## standardized paths at the transitions involved; it is set against the sum of all
## three two-step routes from cost to anxiety, giving the share carried by probability.
## 95% CIs by Monte Carlo: 20,000 draws of all free parameters from their joint sampling
## distribution, each re-standardized. The random-number stream is restored afterwards,
## so later sections are unaffected.
## The step uses lavaan internals; if an installed lavaan lacks them it is skipped.
h2_indirect <- NULL
indirect_ok <- all(vapply(c("lav_model_get_parameters", "lav_model_set_parameters",
                            "lav_standardize_all"),
                          exists, logical(1), envir = asNamespace("lavaan")))
if (indirect_ok) {
  ## free parameters of the reported model and their covariance matrix
  pt_i <- parTable(fit_pooled)
  x0 <- lavaan:::lav_model_get_parameters(fit_pooled@Model)
  Vc <- vcov(fit_pooled)
  stopifnot(length(x0) == nrow(Vc))
  ## positions of the two pooled paths among the free parameters
  ixu <- c(pt_i$free[at("kALL_LC", 2)], pt_i$free[at("kALL_BL", 2)])
  ## check: re-standardizing the estimates reproduces the standardized solution
  s0 <- std_of(x0)
  stopifnot(abs(s0[at("kALL_BL", 2)] -
                  sp$est.std[sp$label == "kALL_BL" & sp$lhs == "wB2"][1]) < 1e-8)
  ## 20,000 draws with a fixed seed; the previous random-number state is restored
  seed_before <- if (exists(".Random.seed", envir = .GlobalEnv))
    get(".Random.seed", envir = .GlobalEnv) else NULL
  set.seed(20261114)
  dr <- MASS::mvrnorm(20000, x0, Vc)
  if (is.null(seed_before)) rm(".Random.seed", envir = .GlobalEnv) else
    assign(".Random.seed", seed_before, envir = .GlobalEnv)
  ## the unstandardized product, and the standardized indirect effect per draw
  ab <- dr[, ixu[1]] * dr[, ixu[2]]
  sd_draws <- t(apply(dr, 1, function(x) {
    s <- std_of(x)
    c(route(s, 1)[1], route(s, 2)[1])
  }))
  ## one row per starting session (1 and 2) for the standardized effect
  std_rows <- do.call(rbind, lapply(1:2, function(s1) {
    r0 <- route(s0, s1)
    data.frame(quantity = sprintf("standardized, Session %d to %d", s1, s1 + 2),
               estimate = r0[1], ci_lower = mc_ci(sd_draws[, s1])[1],
               ci_upper = mc_ci(sd_draws[, s1])[2], p_mc = mc_p(sd_draws[, s1]),
               total_two_step = r0[2], share_through_probability = r0[1] / r0[2],
               n_draws_used = sum(!is.na(sd_draws[, s1])))
  }))
  h2_indirect <- rbind(data.frame(quantity = "unstandardized product of the pooled paths",
                                  estimate = unname(x0[ixu[1]] * x0[ixu[2]]),
                                  ci_lower = mc_ci(ab)[1], ci_upper = mc_ci(ab)[2],
                                  p_mc = mc_p(ab),
                                  total_two_step = NA, share_through_probability = NA,
                                  n_draws_used = length(ab)),
                       std_rows)
  rm(pt_i, x0, Vc, ixu, s0, seed_before, dr, ab, sd_draws, std_rows)
} else {
  message("indirect path skipped: lavaan internals not available")
}
rm(indirect_ok)
if (!is.null(h2_indirect)) {
  cat("\n---- indirect path cost -> probability -> anxiety (supplement S12) ----\n")
  print(data.frame(h2_indirect[1], lapply(h2_indirect[-1], function(z) round(z, 4))),
        row.names = FALSE)
}

## ---- 5.14 Random intercepts of the reported model ------------------------------
ri <- subset(parameterEstimates(fit_pooled), op == "~~" & lhs == rhs & grepl("^RI", lhs))
cat("\n---- Random-intercept variances (unstandardized), reported model ----\n")
print(data.frame(construct = NM[substr(ri$lhs, 3, 3)], variance = round(ri$est, 3),
                 se = round(ri$se, 3), p = round(ri$pvalue, 4)), row.names = FALSE)
ric <- sp[sp$op == "~~" & grepl("^RI", sp$lhs) & grepl("^RI", sp$rhs) & sp$lhs != sp$rhs, ]
cat("\n---- Random-intercept correlations, reported model ----\n")
print(data.frame(pair = paste(NM[substr(ric$lhs, 3, 3)], "-", NM[substr(ric$rhs, 3, 3)]),
                 r = round(ric$est.std, 3), p = round(ric$pvalue, 4)), row.names = FALSE)

## ---- 5.15 Initial-condition specifications (Andersen, 2022; supplement S11) ----
## Covariances of each random intercept with the Session 1 within-person components:
##   conventional  all nine fixed at 0
##   A             each random intercept with its own construct's component (3 free):
##                 the reported model
##   B             all nine free
## all with pooled lagged paths, plus the transition-specific forms of A (fit) and B.
fit_conventional <- sem(syn_ic(syn_pooled, "none"), data = d, missing = "fiml", estimator = "ML")
fit_B_pooled <- sem(syn_ic(syn_pooled, "all"), data = d, missing = "fiml", estimator = "ML")
fit_B_transition <- suppressWarnings(sem(syn_ic(syn, "all"), data = d, missing = "fiml",
                                         estimator = "ML"))
IC <- list(
  "Conventional, pooled (no covariance free)"            = fit_conventional,
  "A, pooled (own-construct covariances free): reported" = fit_pooled,
  "A, transition-specific"                               = fit,
  "B, pooled (all nine covariances free)"                = fit_B_pooled,
  "B, transition-specific"                               = fit_B_transition)
rm(fit_conventional, fit_B_pooled, fit_B_transition)

## Fit and admissibility of the five models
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

## Likelihood-ratio tests between the specifications
h2_ic_tests <- rbind(
  ic_lrt(1, 2, "A pooled vs conventional pooled (the three own-construct covariances)"),
  ic_lrt(2, 4, "B pooled vs A pooled (the six cross-construct covariances)"),
  ic_lrt(2, 3, "A transition-specific vs A pooled (equality across transitions)"))
cat("\nLikelihood-ratio tests:\n")
for (i in seq_len(nrow(h2_ic_tests))) {
  cat(sprintf("  %-72s chi2(%d) = %.2f, p = %.4f\n", h2_ic_tests$test[i],
              h2_ic_tests$df[i], h2_ic_tests$chisq[i], h2_ic_tests$p[i]))
}

## The free random intercept - Session 1 covariances (standardized)
h2_ic_cov <- rbind(ic_cov(fit_pooled, "A, pooled (reported)"),
                   ic_cov(fit, "A, transition-specific"),
                   ic_cov(IC[[4]], "B, pooled"))
cat("\nCovariance of each random intercept with a Session 1 within-person component\n")
cat("(standardized):\n")
print(data.frame(h2_ic_cov[, 1:3], r = round(h2_ic_cov$r, 3), se = round(h2_ic_cov$se, 3),
                 p = round(h2_ic_cov$p, 4)), row.names = FALSE)

## The pooled lagged paths under the three specifications
h2_ic_paths <- rbind(ic_paths(IC[[1]], "conventional"),
                     ic_paths(fit_pooled, "A (reported)"),
                     ic_paths(IC[[4]], "B"))
cat("\nPooled lagged paths under the three specifications (beta standardized at t1->t2):\n")
print(data.frame(h2_ic_paths[, 1:3], beta = round(h2_ic_paths$beta, 3),
                 p = round(h2_ic_paths$p, 4), b = round(h2_ic_paths$b, 3),
                 b_p = round(h2_ic_paths$b_p, 4)), row.names = FALSE)

## Random-intercept variances under the three specifications
h2_ic_riv <- rbind(ic_riv(IC[[1]], "conventional"),
                   ic_riv(fit_pooled, "A (reported)"),
                   ic_riv(IC[[4]], "B"))
cat("\nRandom-intercept variances (unstandardized) under the three specifications:\n")
print(data.frame(h2_ic_riv[, 1:2], variance = round(h2_ic_riv$variance, 3),
                 se = round(h2_ic_riv$se, 3), p = round(h2_ic_riv$p, 4)), row.names = FALSE)

## Probability/anxiety asymmetry under the conventional specification
wc <- lavTestWald(IC[[1]], constraints = "kALL_BL == kALL_LB")
cat(sprintf("\nConventional specification, asymmetry probability <-> anxiety: chi2(%d) = %.2f, p = %.4f\n",
            wc$df, wc$stat, wc$p.value))

## ---- 5.16 Lagged paths equal on the standardized scale (supplement S11) --------
## The reported model holds each path equal across transitions on the unstandardized
## scale, so its standardized values differ slightly by transition. Here the paths are
## held equal on the standardized scale instead (same df), in two ways:
##   (a) maximum likelihood with every within-person component given unit variance
##       through nonlinear constraints, so the lagged paths are standardized paths;
##   (b) a fixed-point solution: starting from the reported model, each transition's
##       path is tied to the first transition's by the ratio of the current
##       within-person SDs, refitted until the standardized values agree. Its standard
##       errors treat the ratios as known, so its p values are approximate.
## Skipped in the complete-case pass (PCQ_SENSITIVITY set), which does not report it.
h2_std_eq <- NULL
if (!nzchar(Sys.getenv("PCQ_SENSITIVITY"))) {
  cat("\n\n---- lagged paths equal on the STANDARDIZED scale (supplement S11) ----\n")

  ## (a) syntax: within-person components with free loadings s<v><t>, unit variance at
  ## Session 1, residual variances u<v><t> at Sessions 2-4, lagged paths g_<y><x>
  syn_std_lines <- c()
  for (v in V) {
    syn_std_lines <- c(syn_std_lines, measurement_lines(v))
    for (t in 1:4) {
      syn_std_lines <- c(syn_std_lines,
                         sprintf("w%s%d =~ NA*F%s%d + s%s%d*F%s%d", v, t, v, t, v, t, v, t),
                         sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    }
    syn_std_lines <- c(syn_std_lines, sprintf("w%s1 ~~ 1*w%s1", v, v))
    for (t in 2:4) {
      syn_std_lines <- c(syn_std_lines, sprintf("w%s%d ~~ u%s%d*w%s%d", v, t, v, t, v, t))
    }
  }
  for (q in combn(V, 2, simplify = FALSE)) {
    syn_std_lines <- c(syn_std_lines, sprintf("RI%s ~~ RI%s", q[1], q[2]))
  }
  for (v1 in V) for (v2 in V) syn_std_lines <- c(syn_std_lines, ri_t1(v1, v2))
  for (t in 2:4) {
    for (y in V) {
      preds <- sprintf("%s*w%s%d", vapply(V, function(x) se_k(y, x), ""), V, t - 1)
      syn_std_lines <- c(syn_std_lines,
                         paste0("w", y, t, " ~ ", paste(preds, collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE)) {
      syn_std_lines <- c(syn_std_lines, sprintf("w%s%d ~~ c%d_%s%s*w%s%d",
                                                q[1], t, t, q[1], q[2], q[2], t))
    }
  }
  for (q in combn(V, 2, simplify = FALSE)) {
    syn_std_lines <- c(syn_std_lines, sprintf("w%s1 ~~ c1_%s%s*w%s1", q[1], q[1], q[2], q[2]))
  }
  ## unit variance of every endogenous within-person component: u = 1 - explained part;
  ## r<t>_ defines the model-implied correlations used at the next transition
  for (t in 2:4) {
    for (y in V) {
      syn_std_lines <- c(syn_std_lines, sprintf("u%s%d == 1 - (%s)", y, t, se_ex(y, y, t)))
    }
    if (t < 4) for (q in combn(V, 2, simplify = FALSE)) {
      syn_std_lines <- c(syn_std_lines, sprintf("r%d_%s%s := %s + c%d_%s%s", t, q[1], q[2],
                                                se_ex(q[1], q[2], t), t, q[1], q[2]))
    }
  }
  syn_std <- paste(syn_std_lines, collapse = "\n")
  fit_std_ml <- try(suppressWarnings(sem(syn_std, data = d, missing = "fiml", estimator = "ML",
                    control = list(iter.max = 20000, eval.max = 40000))), silent = TRUE)

  ## (b) fixed-point solution. syn27: the transition-specific syntax with the tied
  ## autoregressions split into their own transitions (27 lagged parameters).
  syn27_lines <- strsplit(gsub("kAR12_", "kT1_", syn), "\n")[[1]]
  syn27 <- ifelse(grepl("^w[BLC]3 ~", syn27_lines),
                  gsub("kT1_(BB|LL|CC)", "kT2_\\1", syn27_lines), syn27_lines)
  ## Iterate: tie each later-transition path to the Session 1->2 path by the ratio of
  ## within-person SDs, refit, stop when the standardized paths agree within 1e-4.
  fit_std_fp <- fit_pooled
  fp_spread <- NA_real_
  fp_iter <- 0L
  for (fp_iter in 1:40) {
    Sw <- lavInspect(fit_std_fp, "cov.lv")
    cons <- c()
    for (y in V) for (x in V) for (t in 2:3) {
      ratio <- (sdw(Sw, y, t + 1) / sdw(Sw, x, t)) / (sdw(Sw, y, 2) / sdw(Sw, x, 1))
      cons <- c(cons, sprintf("kT%d_%s%s == %.10f*kT1_%s%s", t, y, x, ratio, y, x))
    }
    fit_std_fp <- sem(paste(c(syn27, cons), collapse = "\n"), data = d, missing = "fiml",
                      estimator = "ML")
    zf <- standardizedSolution(fit_std_fp)
    zf <- zf[grepl("^kT", zf$label) & zf$op == "~", ]
    fp_spread <- max(tapply(zf$est.std, sub("kT[123]_", "", zf$label),
                            function(z) diff(range(z))))
    if (fp_spread < 1e-4) break
  }

  ## Fit of the reported model and of the two standardized-scale solutions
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

  ## Standardized paths: fixed-point, reported (at Session 1->2) and ML (if converged)
  zf1 <- zf[grepl("^kT1_", zf$label), ]
  h2_std_eq_paths <- data.frame(
    predictor = NM[substr(zf1$label, 6, 6)], outcome = NM[substr(zf1$label, 5, 5)],
    beta_fixed_point = zf1$est.std, p_fixed_point = zf1$pvalue,
    beta_reported = kp$est.std[match(sub("kT1_", "kALL_", zf1$label), kp$label)],
    p_reported = kp$pvalue[match(sub("kT1_", "kALL_", zf1$label), kp$label)],
    row.names = NULL)
  if (!inherits(fit_std_ml, "try-error") && lavInspect(fit_std_ml, "converged")) {
    gm <- parameterEstimates(fit_std_ml)
    gm <- gm[grepl("^g_", gm$label) & gm$op == "~", ]
    gm <- gm[!duplicated(gm$label), ]
    h2_std_eq_paths$beta_ml <- gm$est[match(sub("kT1_", "g_", zf1$label), gm$label)]
  }
  cat("Standardized lagged paths (fixed-point p values are approximate):\n")
  print(data.frame(h2_std_eq_paths[, 1:2],
                   lapply(h2_std_eq_paths[, -(1:2)], function(z) round(z, 4))), row.names = FALSE)
  write.csv(h2_std_eq, "csv/h2_standardized_equality.csv", row.names = FALSE)
  write.csv(h2_std_eq_paths, "csv/h2_standardized_equality_paths.csv", row.names = FALSE)
  rm(syn_std_lines, preds, syn27_lines, v1, v2, ratio)
}

## ---- 5.17 Write the CSV files and sem_h2_primary_v43.rds -----------------------
## Pooled lagged paths: standardized at each transition, and unstandardized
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
## Everything later sections need from the primary model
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

## ---- 5.18 Summary graph --------------------------------------------------------
## Lagged paths of the four-occasion model: coloured points are the pooled paths
## standardized at Session 1->2 with 95% CIs, coloured by predictor; grey shapes are the
## same paths in the transition-specific model, one per transition.
s05_names <- c(L = "Probability", C = "Cost", B = "State anxiety")
s05_full <- c(`PCQ-Probability` = "Probability", `PCQ-Cost` = "Cost",
              `State anxiety` = "State anxiety")
s05_plot_df <- data.frame(predictor = s05_names[substr(kp$label, 7, 7)],
                          outcome = s05_names[substr(kp$label, 6, 6)],
                          type = ifelse(kp$type == "cross-lag", "Cross-lagged paths",
                                        "Autoregressive paths"),
                          beta = kp$est.std, lo = kp$ci.lower, hi = kp$ci.upper)
s05_plot_df$path <- paste(s05_plot_df$predictor, "->", s05_plot_df$outcome)
s05_trans_df <- data.frame(path = paste(s05_full[blockB$predictor], "->",
                                        s05_full[blockB$outcome]),
                           type = ifelse(blockB$type == "cross-lag", "Cross-lagged paths",
                                         "Autoregressive paths"),
                           transition = sub("t(\\d) to t(\\d)", "Session \\1->\\2",
                                            blockB$transition),
                           beta = blockB$beta)
s05_plot <- ggplot() +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_point(data = s05_trans_df, aes(x = beta, y = path, shape = transition),
             colour = PAL_SUMMARY[["Neutral"]], size = 1.8, alpha = 0.8) +
  geom_pointrange(data = s05_plot_df,
                  aes(x = beta, y = path, xmin = lo, xmax = hi, colour = predictor)) +
  facet_grid(type ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = PAL_SUMMARY) +
  scale_shape_manual(values = c(1, 2, 0)) +
  labs(title = "Four-occasion panel model: lagged paths among within-person components",
       subtitle = "Probability, cost and state anxiety, pre-speech Sessions 1-4",
       x = "Standardized lagged path (beta, 95% CI)", y = NULL,
       colour = "Predictor (pooled)", shape = "Transition-specific model") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", legend.box = "vertical")
save_summary(s05_plot, "S05_primary_panel_model.png", height = 5.5)
rm(s05_names, s05_full, s05_plot_df, s05_trans_df, s05_plot)

# End of Section 5.


## =============================================================================
## SECTION 6. Aim 2, second part: nested models of next-session state anxiety (supplement S10)
## =============================================================================
## What it does : Fits five nested multilevel models that predict next-session
##                pre-speech state anxiety from in-session change, across-session
##                change and entry levels of probability and cost; compares them
##                (AIC, BIC, likelihood-ratio tests) and reports the best by BIC.
## Produces     : csv/h2_nested_model_comparison.csv, csv/h2_nested_best_model.csv,
##                h2_nested_build.rds (read again in Section 16); supplement S10.
## Needs        : data file only.
##
## The five steps (each adds to the one before):
##   1  autoregression only        previous pre-speech state anxiety
##   2  + in-session change        pre- to post-speech change in probability and cost
##   3  + across-session change    post-speech to next pre-speech change in each
##   4  + entry levels             pre-speech probability and cost
##   5  + in-session change x entry level
## Pre-to-pre change is not used: it equals in-session plus across-session change
## exactly, so a model with all three is rank deficient (checked in 6.3).
## Estimand: across-session change ENDS at the outcome occasion, so it is a
## concurrent change-change coupling, not a prospective prediction. Only
## in-session change is fully lagged.

## Printed section heading (appears in the console output)
cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 6 - Aim 2, second part: nested build predicting next-session anxiety\n")
cat("## the model behind main-text Table 1; supplement S10\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 6.1 Packages and data -----------------------------------------------------
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lme4)
  library(lmerTest)
})
options(width = 108)   # console width for the printed tables

raw <- read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                show_col_types = FALSE)

## ---- 6.2 Helper functions for this section ----------------------------------------
## g(): the data column for a column-name stem and a session number,
## e.g. g("pcq_pre_likelihood_p%d_total", 2) is pre-speech probability at Session 2.
g <- function(stem, s) raw[[sprintf(stem, s)]]

## fitm(): fits one step of the nested sequence. In: right-hand side of the
## formula and a label. Out: list(label, fit = lmer fit by ML, rhs).
## Every model has a random intercept per participant.
fitm <- function(rhs, label) {
  m <- lmer(as.formula(paste("y ~", rhs, "+ (1 | pid)")), data = d, REML = FALSE,
            control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5)))
  list(label = label, fit = m, rhs = rhs)
}

## ---- 6.3 One row per transition (Session 1->2, 2->3, 3->4) --------------------------
## entry_ = pre-speech level at session t, post_ = post-speech level at t,
## next_ = pre-speech level at t+1; y = state anxiety at the next pre-speech
## assessment. L = probability, C = cost, B = state anxiety (BSAM total x 6).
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
  mutate(in_L = post_L - entry_L, in_C = post_C - entry_C,   # in-session change
         ax_L = next_L - post_L,  ax_C = next_C - post_C,    # across-session change
         pp_L = next_L - entry_L, pp_C = next_C - entry_C)   # pre-to-pre change

## Rank check: in-session + across-session change reproduces pre-to-pre change exactly
cat("Rank check: in-session + across-session equals pre-to-pre exactly?\n")
cat(sprintf("  max |(in + ax) - pp| = %.12f   correlation = %.12f\n",
            max(abs((trans$in_L + trans$ax_L) - trans$pp_L), na.rm = TRUE),
            cor(trans$in_L + trans$ax_L, trans$pp_L, use = "complete.obs")))
cat("  -> pre-to-pre change is excluded; any two of the three span the same space.\n")

## ---- 6.4 Standardize the predictors and keep complete rows --------------------------
## Predictors are z-scored over all transitions, so each coefficient is the change
## in next-session state anxiety per SD of the predictor.
ZC <- c("entry_L", "entry_C", "entry_B", "in_L", "in_C", "ax_L", "ax_C")
d <- trans |>
  mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(ZC))
cat(sprintf("\nAnalytic set: %d transitions from %d participants\n",
            nrow(d), n_distinct(d$pid)))

## ---- 6.5 Fit the five nested models -------------------------------------------------
steps <- list(
  fitm("entry_B", "1. autoregression only"),
  fitm("entry_B + in_L + in_C", "2. + in-session change (pre to post)"),
  fitm("entry_B + in_L + in_C + ax_L + ax_C", "3. + across-session change (post to pre)"),
  fitm("entry_B + in_L + in_C + ax_L + ax_C + entry_L + entry_C", "4. + entry levels"),
  fitm(paste("entry_B + in_L + in_C + ax_L + ax_C + entry_L + entry_C +",
             "in_L:entry_L + in_C:entry_C"), "5. + in-session change x entry level")
)

## ---- 6.6 Compare the models on AIC and BIC ------------------------------------------
cat("\n---- Model comparison ----\n")
cmp <- data.frame(
  step = sapply(steps, `[[`, "label"),
  npar = sapply(steps, function(s) attr(logLik(s$fit), "df")),
  AIC  = round(sapply(steps, function(s) AIC(s$fit)), 1),
  BIC  = round(sapply(steps, function(s) BIC(s$fit)), 1))
cmp$dAIC <- round(cmp$AIC - min(cmp$AIC), 1)   # distance from the best AIC
cmp$dBIC <- round(cmp$BIC - min(cmp$BIC), 1)   # distance from the best BIC
print(cmp, row.names = FALSE)

## ---- 6.7 Sequential likelihood-ratio tests (each step against the one before) -------
cat("\n---- Sequential likelihood-ratio tests ----\n")
for (i in 2:length(steps)) {
  a <- anova(steps[[i - 1]]$fit, steps[[i]]$fit)
  cat(sprintf("  step %d vs %d: chi2(%d) = %6.2f, p = %.4f\n",
              i - 1, i, a$Df[2], a$Chisq[2], a$`Pr(>Chisq)`[2]))
}

## ---- 6.8 Fixed effects at each step -------------------------------------------------
## Loop over the five models; print b, SE and p for every term except the intercept.
cat("\n---- Coefficients at each step ----\n")
for (s in steps) {
  co <- summary(s$fit)$coefficients
  co <- co[rownames(co) != "(Intercept)", , drop = FALSE]
  cat("\n", s$label, "\n", sep = "")
  print(data.frame(term = rownames(co), b = round(co[, "Estimate"], 3),
                   se = round(co[, "Std. Error"], 3),
                   p = round(co[, "Pr(>|t|)"], 4)), row.names = FALSE)
}

## ---- 6.9 Keep or drop the interaction step ------------------------------------------
## Step 5 is kept as a candidate only if its two interactions are jointly
## significant (likelihood-ratio test of step 5 against step 4).
int_p <- summary(steps[[5]]$fit)$coefficients
int_p <- int_p[grepl(":", rownames(int_p)), "Pr(>|t|)"]
lrt5  <- anova(steps[[4]]$fit, steps[[5]]$fit)
cat(sprintf("\nInteraction step: individual p = %s; joint chi2(%d) = %.2f, p = %.4f\n",
            paste(sprintf("%.3f", int_p), collapse = ", "),
            lrt5$Df[2], lrt5$Chisq[2], lrt5$`Pr(>Chisq)`[2]))
keep_int <- lrt5$`Pr(>Chisq)`[2] < .05
cat(sprintf("  -> interactions %s\n",
            if (keep_int) "RETAINED" else "DROPPED (not significant)"))

## ---- 6.10 The best model by BIC, with Wald 95% CIs ----------------------------------
## p_BH (Benjamini-Hochberg within this model) is written to the CSV for reference.
cand <- if (keep_int) steps else steps[1:4]
best <- cand[[which.min(sapply(cand, function(s) BIC(s$fit)))]]
cat(sprintf("\nBEST MODEL by BIC: %s\n", best$label))
co <- summary(best$fit)$coefficients
co <- co[rownames(co) != "(Intercept)", , drop = FALSE]
tab <- data.frame(term = rownames(co), b = co[, "Estimate"], se = co[, "Std. Error"],
                  df = co[, "df"], t = co[, "t value"], p = co[, "Pr(>|t|)"])
ci <- confint(best$fit, method = "Wald", parm = rownames(co))
tab$ci_low <- ci[, 1]
tab$ci_high <- ci[, 2]
tab$p_BH <- p.adjust(tab$p, "BH")
print(tab |> mutate(across(where(is.numeric), ~ round(., 4))), row.names = FALSE)

cat(sprintf("\nMarginal/conditional pseudo-R2 not reported; residual SD = %.2f\n",
            sigma(best$fit)))

## ---- 6.11 Write the tables and the fitted models ------------------------------------
if (!dir.exists("csv")) dir.create("csv")
write.csv(cmp, "csv/h2_nested_model_comparison.csv", row.names = FALSE)
write.csv(tab, "csv/h2_nested_best_model.csv", row.names = FALSE)
saveRDS(list(steps = lapply(steps, `[[`, "fit"), best = best$fit,
             comparison = cmp, best_table = tab, data = d),
        "h2_nested_build.rds")
cat("\nWrote csv/h2_nested_model_comparison.csv, csv/h2_nested_best_model.csv,",
    "h2_nested_build.rds\n")

## ---- 6.12 Summary graph ----------------------------------------------------------
## Fixed effects of the best model (by BIC) with Wald 95% CIs. Each point is the
## change in next-session state anxiety per SD of the predictor; colour = construct.
s06_term_lab <- c(entry_B = "Previous state anxiety (autoregression)",
                  in_L = "In-session change: Probability",
                  in_C = "In-session change: Cost",
                  ax_L = "Across-session change: Probability",
                  ax_C = "Across-session change: Cost",
                  entry_L = "Entry level: Probability",
                  entry_C = "Entry level: Cost",
                  `in_L:entry_L` = "In-session change x entry: Probability",
                  `in_C:entry_C` = "In-session change x entry: Cost")
s06_plot_df <- data.frame(term = tab$term, b = tab$b,
                          lo = tab$ci_low, hi = tab$ci_high)
s06_plot_df$label <- factor(s06_term_lab[s06_plot_df$term],
                            levels = rev(s06_term_lab[s06_plot_df$term]))
s06_plot_df$construct <- ifelse(grepl("_B$", s06_plot_df$term), "State anxiety",
                                ifelse(grepl("_L", s06_plot_df$term), "Probability", "Cost"))
s06_plot <- ggplot(s06_plot_df, aes(x = b, y = label, colour = construct)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = PAL_SUMMARY[["Neutral"]]) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.2, orientation = "y") +
  geom_point(size = 2.5) +
  scale_colour_manual(values = PAL_SUMMARY, name = NULL) +
  labs(title = "Predictors of next-session pre-speech state anxiety",
       subtitle = paste0("Best nested model by BIC: ", best$label,
                         "  (", nrow(d), " transitions, ", n_distinct(d$pid), " participants)"),
       x = "b (state-anxiety points per SD of predictor), Wald 95% CI", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
save_summary(s06_plot, "S06_nested_next_session_anxiety.png")
rm(s06_term_lab, s06_plot_df, s06_plot)


## =============================================================================
## SECTION 7. Path diagrams of the four-occasion panel model; supplement Figure S2
## =============================================================================
## What it does : Fits the three-construct pre-speech RI-CLPM (state anxiety,
##                probability, cost) and its positive-affect companion under three
##                schemes for the lagged paths, prints the numbers each figure
##                draws, and draws the path diagrams. Then draws Figure S2 from the
##                four-construct model that Section 3 fits.
## Produces     : figures/figure_riclpm_freed_anx_all.{png,pdf} (four-occasion model;
##                main-text Figure 2 itself comes from PCQ_v43_lag_specific_model.R);
##                figures/figure_riclpm_freed_{anx,anx_arfree}.{png,pdf} (companions).
##                The positive-affect models are drawn only if they converge and are
##                admissible; with the current data neither is (console says why);
##                figures/figure_s2_fourconstruct.{png,pdf} (supplement Figure S2).
## Needs        : data file; ri_t1() and FREE_RI_T1_OWN (set up before Section 1);
##                sem_latent_riclpm_fit.rds (Section 3).
##
## Figure layout. One diagram at the printed size, 6.5 in wide (300 dpi PNG and a
## PDF with embedded fonts). No title or explanatory text inside the image; both
## belong in the APA caption and note, and the console output gives the numbers
## the note quotes.
##   left   Between person: one random intercept (RI) per construct, with its
##          variance and its correlations with the other RIs. Each RI loads (fixed
##          at 1) on its construct's four occasion scores; the loadings are not drawn.
##   right  Within person, one column per occasion t1-t4: same-session correlations
##          inside each column (t2-t4 residual, net of the lagged paths) and the
##          standardized autoregressive and cross-lagged paths between columns.
## Conventions: every estimate sits on its own arrow in a white knockout box;
## p < .05 (unadjusted) is black and bold with stars, nonsignificant is pale gray.
## Scheme "arfree" marks the tied Session 1->2 and 2->3 autoregressions with a
## dagger. Scheme "all" also draws the covariance of each RI with its own Session 1
## within-person component.

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 7 - Figure 2 and its positive-affect companion\n")
cat("## figures/figure_riclpm_freed_anx_all (main-text Figure 2)\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 7.1 Packages and data -----------------------------------------------------
suppressPackageStartupMessages({
  library(lavaan)
  library(dplyr)
  library(tibble)
})

raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                       show_col_types = FALSE)

## ---- 7.2 Constructs: item counts, item-column stems and labels --------------------
## L = probability, C = cost, B = state anxiety, P = positive affect.
## Item column = sprintf(STEM, item, session).
N_ITEMS <- c(L = 7, C = 7, B = 6, P = 5)
STEM <- c(L = "pcq_pre_likelihood_%d_p%d", C = "pcq_pre_consequences_%d_p%d",
          B = "bsam_pre_speech_%d_p%d",    P = "panas_pre_speech_%d_p%d")
LABEL <- c(L = "PCQ\nProbability", C = "PCQ\nCost",
           B = "State\nanxiety",  P = "Positive\naffect")

## ---- 7.3 Helper functions: measurement layer and model syntax ---------------------
## make_data(): three parcels per construct per occasion, as in the main analysis.
## In: construct letters V. Out: tibble with columns <construct><session>_<parcel>,
## in Session 1 SD units. Items are assigned to parcels by their Session 1
## loadings (highest loadings spread across parcels 1, 2, 3, 3, 2, 1, ...).
make_data <- function(V) {
  pmap <- lapply(V, function(v) {
    cols <- sprintf(STEM[v], seq_len(N_ITEMS[v]), 1)
    f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = raw,
             missing = "fiml", std.lv = TRUE)
    ld <- standardizedSolution(f)
    ld <- ld[ld$op == "=~", ]
    split(seq_len(N_ITEMS[v])[order(ld$est.std, decreasing = TRUE)],
          rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS[v]))
  })
  names(pmap) <- V
  d <- tibble(pid = raw$participant_id)
  ## parcel means for every construct, session and parcel
  for (v in V) for (t in 1:4) for (p in 1:3)
    d[[sprintf("%s%d_%d", v, t, p)]] <-
      rowMeans(raw[, sprintf(STEM[v], pmap[[v]][[as.character(p)]], t)], na.rm = FALSE)
  ## divide by the SD of the Session 1 parcel mean
  for (v in V) {
    b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
    for (t in 1:4) for (p in 1:3)
      d[[sprintf("%s%d_%d", v, t, p)]] <- d[[sprintf("%s%d_%d", v, t, p)]] / b
  }
  d
}

## Which lagged paths share an estimate. Three schemes:
##   "all"     every lagged path equal across the three transitions (9 of 27 lagged
##             parameters): the four-occasion model with equal paths.
##   "arfree"  every lagged path free per transition except the Session 1->2
##             autoregressions, tied to Session 2->3 (24 of 27). Admissible with
##             state anxiety only.
##   "pooled"  the first two transitions share one set of estimates, the third has
##             its own (18 of 27). Admissible with both affect measures, so it makes
##             the two figures comparable.
SCHEME <- "pooled"   # set per call by run()
## Under scheme "all" the within-person columns start IC_SHIFT further right, to
## make room for the RI-with-Session-1 covariance arrows.
IC_SHIFT <- 0.22
XS_BASE <- NULL      # set after the geometry block

## lab_of(): parameter-label stem for the path x -> y at transition t (1 = t1->t2)
## under the current SCHEME, e.g. "ALL", "AR12", "T2", "EARLY", "LATE".
lab_of <- function(y, x, t) {
  if (SCHEME == "all") return("ALL")
  if (SCHEME == "arfree")
    return(if (y == x && t %in% c(1, 2)) "AR12" else paste0("T", t))
  if (t == 3) "LATE" else "EARLY"
}

## build(): lavaan syntax of the parcel-based pre-speech RI-CLPM.
## In: construct letters V; drop_cost_ri = TRUE fixes the cost RI variance (and its
## covariances) to zero. Out: one model string. Lagged-path labels follow lab_of().
build <- function(V, drop_cost_ri = FALSE) {
  s <- c()
  for (v in V) {
    ## occasion factors on three parcels, loadings and intercepts equal over time
    for (t in 1:4)
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    ## each parcel's residual correlated with itself over time
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    ## random intercept and within-person components
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
  }
  if (drop_cost_ri) s <- c(s, "RIC ~~ 0*RIC")
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1],
                      if (drop_cost_ri && "C" %in% q) "0*" else "", q[2]))
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b, if (drop_cost_ri) "C" else character(0)))
  ## lagged paths and same-session residual covariances, Sessions 2-4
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

## ---- 7.4 Figure geometry (inches; one plot unit = one inch; 8-pt text at cex 1) ---
FIG_W <- 6.5
RX  <- 0.29                               # within-person nodes: x radius
RY  <- 0.14                               #                      y radius
XR  <- 0.80                               # random-intercept nodes: x centre
RXR <- 0.38                               #                         x radius
RYR <- 0.21                               #                         y radius
SEP <- 1.30                               # between | within divider
XS  <- seq(SEP + 0.22 + RX, FIG_W - 0.03 - RX, length.out = 4)   # t1-t4 columns
XS_BASE <- XS
## xs_for(): column positions of the within-person nodes for a scheme
xs_for <- function(scheme)
  if (scheme == "all") seq(SEP + 0.22 + IC_SHIFT + RX, FIG_W - 0.03 - RX, length.out = 4) else
    XS_BASE
ROW <- 0.80
YS  <- 0.06 + RY + c(2, 1, 0) * ROW       # rows: affect measure, probability, cost
Y_T <- YS[1] + RY + 0.15                  # y of the t1 ... t4 headings
Y_H <- Y_T + 0.19                         # y of "Between person" / "Within person"
FIG_H <- Y_H + 0.10
VX    <- 0.09     # x offset of the neighbouring-row same-session arrows
A0    <- 263      # where the outer same-session arc leaves the top node (deg)
APEX  <- 0.075    # how far that arc clears the middle node
ARC_T <- 0.74     # where along that arc its estimate sits
NODE_CEX <- 0.9
SHORT <- c(L = "Probability", C = "Cost", B = "Anxiety", P = "Pos. affect")
## Where each lagged estimate sits along its arrow, as a fraction from the source
## node (rows: source row, columns: target row); chosen between arrow crossings.
LAGF <- matrix(c(0.50, 0.30, 0.37,
                 0.70, 0.50, 0.30,
                 0.63, 0.30, 0.50), 3, byrow = TRUE)

## ---- 7.5 Helper functions: number formatting and colours -------------------------
## fmt(): estimate as text with a true minus sign and no leading zero ("−.12")
fmt   <- function(b)
  sub("^-", "\u2212", sub("^(-?)0\\.", "\\1.", sprintf("%.2f", b)))
## fmt_v(): variances keep the leading zero ("0.45")
fmt_v <- function(b) sprintf("%.2f", b)
## stars(): significance stars for a p value
stars <- function(p) if (is.na(p)) "" else
  if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""

## significant = black and bold, nonsignificant = pale gray
COL_SIG <- "black"
COL_NS_LINE <- "grey72"
COL_NS_TXT <- "grey50"
BAND <- "grey93"                    # pooled scheme: the shared-estimate band

## ---- 7.6 Helper functions: drawing primitives and the layout check ---------------
## Everything drawn is registered in .lay (labels, line segments, nodes) so that
## check_layout() can report label collisions.
.lay <- new.env()

## lay_reset(): empty the registry before a new figure
lay_reset <- function() {
  .lay$lab <- list()
  .lay$seg <- list()
  .lay$node <- list()
}

## reg_seg(): register the polyline (x, y) as segments of path `id`
reg_seg <- function(x, y, id) {
  n <- length(x)
  if (n > 1) for (k in seq_len(n - 1))
    .lay$seg[[length(.lay$seg) + 1]] <- list(x0 = x[k], y0 = y[k], x1 = x[k + 1],
                                             y1 = y[k + 1], id = id)
}

## ellipse(): draw a white node at (x, y) and register it
ellipse <- function(x, y, rx = RX, ry = RY, lty = 1, border = "grey15", lwd = 1.1) {
  th <- seq(0, 2 * pi, length.out = 220)
  polygon(x + rx * cos(th), y + ry * sin(th), border = border, col = "white",
          lwd = lwd, lty = lty)
  .lay$node[[length(.lay$node) + 1]] <- c(x, y, rx, ry)
}

## edge(): the point where the line from node (x1, y1) to (x2, y2) leaves node 1
edge <- function(x1, y1, x2, y2, rx = RX, ry = RY) {
  dx <- x2 - x1
  dy <- y2 - y1
  s <- sqrt((dx / rx)^2 + (dy / ry)^2)
  c(x1 + dx / s, y1 + dy / s)
}

## on_ellipse(): the point at angle `deg` on the border of a node
on_ellipse <- function(x, y, rx, ry, deg)
  c(x + rx * cos(deg * pi / 180), y + ry * sin(deg * pi / 180))

## boxed(): text in a knockout box; registers the box as a label.
## adj = 0 means x is the left edge of the text.
boxed <- function(x, y, txt, col, cex, font, id = "", adj = 0.5, bg = "white") {
  w <- strwidth(txt, cex = cex, font = font)
  h <- strheight(txt, cex = cex, font = font)
  x <- x + (0.5 - adj) * w
  pw <- w / 2 + 0.025
  ph <- h / 2 + 0.022
  rect(x - pw, y - ph, x + pw, y + ph, col = bg, border = NA)
  text(x, y, txt, cex = cex, font = font, col = col)
  .lay$lab[[length(.lay$lab) + 1]] <- list(x0 = x - pw, x1 = x + pw, y0 = y - ph,
                                           y1 = y + ph, id = id, txt = txt)
}

## arrow_seg(): a straight arrow, registered as path `id`
arrow_seg <- function(x0, y0, x1, y1, id, code = 2, length = 0.05, ...) {
  arrows(x0, y0, x1, y1, code = code, length = length, ...)
  reg_seg(c(x0, x1), c(y0, y1), id)
}

## arc2(): double-headed quadratic Bezier from p0 to p1 with control point ctrl;
## returns its midpoint (where the label goes)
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

## seg_hits_box(): does segment s cross box r? (Liang-Barsky clipping)
seg_hits_box <- function(r, s) {
  dx <- s$x1 - s$x0
  dy <- s$y1 - s$y0
  p <- c(-dx, dx, -dy, dy)
  q <- c(s$x0 - r$x0, r$x1 - s$x0, s$y0 - r$y0, r$y1 - s$y0)
  u0 <- 0
  u1 <- 1
  for (k in 1:4) {
    if (abs(p[k]) < 1e-12) {
      if (q[k] < 0) return(FALSE)
    } else {
      u <- q[k] / p[k]
      if (p[k] < 0) u0 <- max(u0, u) else u1 <- min(u1, u)
      if (u0 > u1) return(FALSE)
    }
  }
  TRUE
}

## box_in_node(): does box r overlap node n = c(x, y, rx, ry)? (grid of test points)
box_in_node <- function(r, n) {
  g <- expand.grid(x = seq(r$x0, r$x1, length.out = 7), y = seq(r$y0, r$y1, length.out = 5))
  any(((g$x - n[1]) / n[3])^2 + ((g$y - n[2]) / n[4])^2 < 1)
}

## check_layout(): print a collision report for the figure just drawn: label
## against label, label against node, and label lying on another path.
check_layout <- function(tag) {
  L <- .lay$lab
  S <- .lay$seg
  N <- .lay$node
  ovl <- function(a, b) a$x0 < b$x1 && b$x0 < a$x1 && a$y0 < b$y1 && b$y0 < a$y1
  out <- character(0)
  if (length(L) > 1) for (i in seq_along(L)[-length(L)]) for (j in (i + 1):length(L))
    if (ovl(L[[i]], L[[j]]))
      out <- c(out, sprintf("label/label: '%s' x '%s'", L[[i]]$txt, L[[j]]$txt))
  for (l in L) for (n in N) if (box_in_node(l, n))
    out <- c(out, sprintf("label/node: '%s'", l$txt))
  crossing <- character(0)
  for (l in L) {
    ids <- unique(vapply(Filter(function(s) s$id != l$id && seg_hits_box(l, s), S),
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

## ---- 7.7 Helper functions: the estimates the figures draw ------------------------
## ri_values(): random-intercept variances (unstandardized) and correlations.
## Out: list(var = one row per construct, cor = one row per pair i < j);
## `fixed` marks an RI whose variance is fixed at zero.
ri_values <- function(fit, V) {
  pe <- parameterEstimates(fit)
  ss <- standardizedSolution(fit)
  var <- do.call(rbind, lapply(V, function(v) {
    r <- pe[pe$op == "~~" & pe$lhs == paste0("RI", v) & pe$rhs == paste0("RI", v), ][1, ]
    data.frame(construct = v, variance = r$est, se = r$se, p = r$pvalue,
               fixed = is.na(r$pvalue) && abs(r$est) < 1e-10)
  }))
  cor <- do.call(rbind, lapply(combn(seq_along(V), 2, simplify = FALSE), function(q) {
    a <- paste0("RI", V[q[1]])
    b <- paste0("RI", V[q[2]])
    r <- ss[ss$op == "~~" & ((ss$lhs == a & ss$rhs == b) | (ss$lhs == b & ss$rhs == a)), ][1, ]
    data.frame(i = q[1], j = q[2], r = r$est.std, p = r$pvalue,
               fixed = any(var$fixed[q]))
  }))
  list(var = var, cor = cor)
}

## same_session(): standardized same-session correlations of the within-person
## components at t1-t4 (t2-t4 residual). Out: one row per session and pair.
same_session <- function(fit, V) {
  ss <- standardizedSolution(fit)
  do.call(rbind, lapply(1:4, function(t) do.call(rbind, lapply(
    combn(seq_along(V), 2, simplify = FALSE), function(q) {
      a <- sprintf("w%s%d", V[q[1]], t)
      b <- sprintf("w%s%d", V[q[2]], t)
      r <- ss[ss$op == "~~" & ((ss$lhs == a & ss$rhs == b) | (ss$lhs == b & ss$rhs == a)), ][1, ]
      data.frame(t = t, i = q[1], j = q[2], r = r$est.std, p = r$pvalue)
    }))))
}

## ---- 7.8 Helper functions: drawing the path diagrams ------------------------------
## Labels are collected and drawn after the arrows, nodes last.

## lab_box(): draw one collected label q (x, y, txt, sig, id) in the house style
lab_box <- function(q, bg = "white")
  boxed(q$x, q$y, q$txt, col = if (q$sig) COL_SIG else COL_NS_TXT,
        cex = if (q$sig) 1.0 else 0.97, font = if (q$sig) 2 else 1, id = q$id, bg = bg)

## bez(): point at fraction t along a quadratic Bezier
bez <- function(p0, p1, c, t) c((1 - t)^2 * p0[1] + 2 * t * (1 - t) * c[1] + t^2 * p1[1],
                                (1 - t)^2 * p0[2] + 2 * t * (1 - t) * c[2] + t^2 * p1[2])

## draw_ri(): the between-person panel. Neighbouring rows are joined by a straight
## arrow, the outer pair by an arc on the left; an RI with variance fixed at zero
## is gray and has no correlations. Returns the labels for the caller to draw.
draw_ri <- function(fit, V, xr, rxr, ryr, ys, labs) {
  RV <- ri_values(fit, V)
  out <- list()
  for (k in seq_len(nrow(RV$cor))) {
    q <- RV$cor[k, ]
    if (q$fixed) next
    sig <- !is.na(q$p) && q$p < .05
    col <- if (sig) COL_SIG else COL_NS_LINE
    lw <- if (sig) 1.0 else 0.8
    id <- sprintf("ri_cor_%d%d", q$i, q$j)
    txt <- paste0(fmt(q$r), stars(q$p))
    if (q$j - q$i == 1) {
      y0 <- ys[q$i] - ryr
      y1 <- ys[q$j] + ryr
      arrow_seg(xr, y0, xr, y1, id, code = 3, length = 0.04, lwd = lw, col = col)
      out[[length(out) + 1]] <- list(x = xr, y = (y0 + y1) / 2, txt = txt, sig = sig, id = id)
    } else {
      p0 <- on_ellipse(xr, ys[q$i], rxr, ryr, 200)
      p1 <- on_ellipse(xr, ys[q$j], rxr, ryr, 160)
      m <- arc2(p0, p1, c(xr - rxr - 0.40, mean(ys[c(q$i, q$j)])), id, col = col, lwd = lw)
      out[[length(out) + 1]] <- list(x = m[1], y = m[2], txt = txt, sig = sig, id = id)
    }
  }
  for (i in seq_along(V)) {
    v <- RV$var[i, ]
    fx <- v$fixed
    sig <- !fx && !is.na(v$p) && v$p < .05
    ellipse(xr, ys[i], rxr, ryr, lwd = 1.0, border = if (fx) "grey55" else "grey15")
    text(xr, ys[i] + 0.055, labs[i], cex = 0.9, col = if (fx) "grey40" else "black")
    text(xr, ys[i] - 0.065,
         if (fx) "var fixed at 0" else paste0("var = ", fmt_v(v$variance), stars(v$p)),
         cex = 0.9, font = if (sig) 2 else 1, col = if (sig) COL_SIG else COL_NS_TXT)
  }
  out
}

## draw_fig2(): the whole diagram of a three-construct model on the open device
draw_fig2 <- function(fit, V) {
  par(mar = c(0, 0, 0, 0), xpd = NA, family = "sans")
  plot.new()
  plot.window(xlim = c(0, FIG_W), ylim = c(0, FIG_H), xaxs = "i", yaxs = "i")
  lay_reset()
  text(XR, Y_H, "Between person", cex = 1.0, font = 2)
  text(mean(XS[c(1, 4)]), Y_H, "Within person", cex = 1.0, font = 2)
  for (j in 1:4) text(XS[j], Y_T, paste0("t", j), cex = 1.0, font = 2)
  segments(SEP, 0.04, SEP, Y_H + 0.06, col = "grey70", lwd = 0.8)
  ## Pooled scheme: the first two transitions share one set of estimates, so their
  ## labels repeat by design; a shaded band from the t1 to the t3 nodes says so.
  BX <- c(XS[1] + RX + 0.02, XS[3] - RX - 0.02)
  if (SCHEME == "pooled")
    rect(BX[1], YS[3] - RY - 0.05, BX[2], YS[1] + RY + 0.05, col = BAND, border = NA)
  ## band_box(): a label's knockout box, white, and band gray where it lies over the band
  band_box <- function(q) {
    cex <- if (q$sig) 1.0 else 0.97
    font <- if (q$sig) 2 else 1
    pw <- strwidth(q$txt, cex = cex, font = font) / 2 + 0.025
    ph <- strheight(q$txt, cex = cex, font = font) / 2 + 0.022
    rect(q$x - pw, q$y - ph, q$x + pw, q$y + ph, col = "white", border = NA)
    x0 <- max(q$x - pw, BX[1])
    x1 <- min(q$x + pw, BX[2])
    if (x0 < x1) rect(x0, q$y - ph, x1, q$y + ph, col = BAND, border = NA)
  }

  for (q in draw_ri(fit, V, XR, RXR, RYR, YS, paste(SHORT[V], "RI"))) lab_box(q)

  ## Scheme "all": covariance of each RI with its own Session 1 within-person
  ## component (standardized), estimate above the arrow
  if (SCHEME == "all") {
    zz <- standardizedSolution(fit)
    for (i in seq_along(V)) {
      r <- zz[zz$op == "~~" & zz$lhs == paste0("RI", V[i]) & zz$rhs == paste0("w", V[i], 1), ][1, ]
      if (is.na(r$se) || r$se == 0) next
      sig <- !is.na(r$pvalue) && r$pvalue < .05
      x0 <- XR + RXR
      x1 <- XS[1] - RX
      arrow_seg(x0, YS[i], x1, YS[i], sprintf("ic_%d", i), code = 3, length = 0.04,
                lwd = if (sig) 0.9 else 0.8, col = if (sig) COL_SIG else COL_NS_LINE)
      boxed((SEP + x1) / 2 + 0.01, YS[i] + 0.085, paste0(fmt(r$est.std), stars(r$pvalue)),
            col = if (sig) COL_SIG else COL_NS_TXT, cex = if (sig) 1.0 else 0.97,
            font = if (sig) 2 else 1, id = sprintf("ic_%d", i))
    }
  }

  ## lagged paths
  ss <- standardizedSolution(fit)
  ## getp(): standardized estimate and p of the path x -> y at transition t.
  ## Scheme "all": each path is one parameter, so it gets one significance verdict
  ## at all three transitions, that of the estimate standardized at t1 -> t2
  ## (the p values quoted in the Results).
  getp <- function(y, x, t) {
    l <- sprintf("k%s_%s%s", lab_of(y, x, t), y, x)
    r <- ss[ss$label == l & ss$op == "~" & ss$lhs == paste0("w", y, t + 1), ]
    if (!nrow(r)) r <- ss[ss$label == l & ss$op == "~", ][1, ]
    p_use <- if (SCHEME == "all")
      ss$pvalue[ss$label == l & ss$op == "~" & ss$lhs == paste0("w", y, 2)][1] else r$pvalue[1]
    list(est = r$est.std[1], p = p_use, tied = (y == x && t %in% c(1, 2)))
  }
  labs <- list()
  ## loop over transitions, outcome rows and predictor rows: draw the arrow, keep its label
  for (t in 1:3) for (iy in seq_along(V)) for (ix in seq_along(V)) {
    pr <- getp(V[iy], V[ix], t)
    sig <- !is.na(pr$p) && pr$p < .05
    a <- edge(XS[t], YS[ix], XS[t + 1], YS[iy])
    b <- edge(XS[t + 1], YS[iy], XS[t], YS[ix])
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
  p0x <- RX * cos(A0 * pi / 180)
  arc_out <- RX + 2 * APEX + p0x
  for (j in 1:4) {
    x <- XS[j]
    for (k in which(SS$t == j)) {
      q <- SS[k, ]
      sig <- !is.na(q$p) && q$p < .05
      col <- if (sig) COL_SIG else COL_NS_LINE
      lw <- if (sig) 0.9 else 0.8
      id <- sprintf("ss_%d_%d%d", j, q$i, q$j)
      txt <- paste0(fmt(q$r), stars(q$p))
      if (q$j - q$i == 1) {                # neighbouring rows: straight arrow
        xv <- x + VX
        dy <- RY * sqrt(1 - (VX / RX)^2)
        y0 <- YS[q$i] - dy
        y1 <- YS[q$j] + dy
        arrow_seg(xv, y0, xv, y1, id, code = 3, length = 0.04, lwd = lw, col = col)
        labs[[length(labs) + 1]] <- list(x = xv, y = (y0 + y1) / 2, id = id, sig = sig, txt = txt)
      } else {                             # outer pair: arc around the middle node
        p0 <- on_ellipse(x, YS[q$i], RX, RY, A0)
        p1 <- on_ellipse(x, YS[q$j], RX, RY, 360 - A0)
        ctrl <- c(x - RX - arc_out, YS[2])
        arc2(p0, p1, ctrl, id, col = col, lwd = lw, length = 0.04)
        m <- bez(p0, p1, ctrl, ARC_T)
        labs[[length(labs) + 1]] <- list(x = m[1], y = m[2], id = id, sig = sig, txt = txt)
      }
    }
  }

  ## labels, then nodes on top
  for (q in labs) {
    if (SCHEME == "pooled") {
      band_box(q)
      lab_box(q, bg = NA)
    } else lab_box(q)
  }
  for (t in 1:4) for (i in seq_along(V)) {
    ellipse(XS[t], YS[i], RX, RY, lwd = 1.0)
    text(XS[t], YS[i], SHORT[V[i]], cex = NODE_CEX)
  }
}

## draw_one(): open a device with dev(path), draw the figure, print the layout check
NOTE_EXTRA <- ""     # extra sentence for the figure note, set by run()
draw_one <- function(fit, V, path, dev) {
  dev(path)
  draw_fig2(fit, V)
  chk <- check_layout(basename(path))
  dev.off()
  invisible(chk)
}

## note_numbers(): print the model-specific numbers the figure note quotes
note_numbers <- function(fit, V) {
  if (SCHEME == "all") {
    ub <- parameterEstimates(fit)
    ub <- ub[grepl("^kALL_", ub$label) & ub$op == "~", ]
    ub <- ub[!duplicated(ub$label), ]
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

## print_drawn(): print the random-intercept and same-session values the figure
## draws, so they can be checked against the tables without opening the image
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

## ---- 7.9 Helper function: fit one model, report it and draw it ------------------
## run(): In: the affect measure ("B" state anxiety or "P" positive affect), a file
## tag and a scheme. Fits the model on parcels (FIML, ML), prints fit and
## admissibility, draws the PNG and PDF if admissible, prints the drawn values and
## the note numbers. Out: the lavaan fit (invisibly).
## With positive affect the cost RI is not separable from the positive-affect RI,
## so its variance is fixed to zero, the same remedy as in the four-construct model.
run <- function(affect, tag, scheme = "pooled") {
  SCHEME <<- scheme
  XS <<- xs_for(scheme)
  V <- c(affect, "L", "C")          # affect first, then probability, then cost
  d <- make_data(V)
  drop_c <- (affect == "P")
  NOTE_EXTRA <<- if (drop_c)
    "The PCQ-Cost random intercept is fixed to zero, as in the four-construct model." else ""
  fit <- sem(build(V, drop_cost_ri = drop_c), data = d,
             missing = "fiml", estimator = "ML")
  cat(sprintf("\n=== %s, probability, cost  [scheme: %s%s] ===\n",
              sub("\n", " ", LABEL[affect]), SCHEME,
              if (drop_c) ", cost RI fixed to 0" else ""))
  if (!lavInspect(fit, "converged")) {
    cat("  -> DID NOT CONVERGE: figure not drawn.\n")
    return(invisible(fit))
  }
  ## admissible = latent covariance matrix positive (semi)definite
  S <- lavInspect(fit, "cov.lv")
  S <- (S + t(S)) / 2
  ev <- min(Re(eigen(S, only.values = TRUE)$values))
  fm <- fitMeasures(fit, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
  cat(sprintf("  admissible: %s (min eigenvalue %.4f)\n", ev > -1e-6, ev))
  cat(sprintf("  chi2(%d) = %.1f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f\n",
              fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]],
              fm[["rmsea"]], fm[["srmr"]]))
  ss <- standardizedSolution(fit)
  k <- ss[grepl("^k", ss$label) & ss$op == "~", ]
  cat(sprintf("  largest |standardized estimate|: %.3f\n", max(abs(k$est.std))))
  if (ev <= -1e-6) {
    cat("  -> INADMISSIBLE: figure not drawn.\n")
    return(invisible(fit))
  }
  if (!dir.exists("figures")) dir.create("figures")
  ## printed size, 300 dpi; Cairo embeds fonts, the plain devices are the fallback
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
  ## the two appraisal -> affect paths at each transition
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

## ---- 7.10 Fit and draw: two affect measures x three schemes -----------------------
## Inadmissible combinations are reported and not drawn.
fit_anx_all  <- run("B", "anx_all",    scheme = "all")      # four-occasion model, equal paths
fit_anx_pool <- run("B", "anx",        scheme = "pooled")
fit_pa_pool  <- run("P", "pa",         scheme = "pooled")
fit_anx_free <- run("B", "anx_arfree", scheme = "arfree")
fit_pa_free  <- run("P", "pa_arfree",  scheme = "arfree")

## ---- 7.11 Supplement Figure S2: geometry and label placement ----------------------
## The four-construct model (state anxiety, positive affect, probability, cost) of
## Section 3, in the style of Figure 2. Its lagged paths are equal across the three
## transitions, so one transition is drawn, t1 -> t2, standardized there (the values
## the main text quotes). Same-session correlations: t1 left of the t1 column, t2
## (residual) right of the t2 column; t3 and t4 are in supplement Table S6. The cost
## RI is fixed at zero in this model. Sixteen lagged estimates share one gap, so
## s2_place() puts each at the point on its own arrow with the fewest other lines
## under or near it, clear of placed labels and nodes.
S2_V     <- c("B", "P", "L", "C")
S2_NODE  <- c(B = "Anxiety", P = "Positive\naffect", L = "Probability", C = "Cost")
S2_RI    <- c(B = "Anxiety RI", P = "Pos. affect RI", L = "Probability RI", C = "Cost RI")
S2_RX <- 0.31
S2_RY <- 0.18
S2_XR <- 0.92
S2_RXR <- 0.40
S2_SEP <- 1.42
S2_X  <- c(2.60, 5.24)
S2_YS <- 0.06 + S2_RY + c(3, 2, 1, 0) * 0.80
S2_YT <- S2_YS[1] + S2_RY + 0.15
S2_YH <- S2_YT + 0.19
S2_H <- S2_YH + 0.10
## outer same-session arcs: angle on the upper node, on the lower node, and how far
## the control point sits beyond the node edge (mirrored at t2)
S2_ARCS <- list("1-3" = c(213, 147, 0.70), "2-4" = c(213, 147, 0.70), "1-4" = c(180, 180, 1.30))

S2_PLACED <- list()  # label boxes placed so far in the current Figure S2

## s2_box(): the knockout box of a label at (x, y)
s2_box <- function(x, y, txt, sig) {
  cex <- if (sig) 1.0 else 0.97
  font <- if (sig) 2 else 1
  w <- strwidth(txt, cex = cex, font = font) / 2 + 0.025
  h <- strheight(txt, cex = cex, font = font) / 2 + 0.022
  list(x0 = x - w, x1 = x + w, y0 = y - h, y1 = y + h)
}

## s2_place(): choose where along the arrow p0 -> p1 its label goes, by a cost
## that penalises crossing lines, nearby lines, overlap with placed labels and
## nodes, and distance from the arrow's midpoint. Records the box in S2_PLACED.
s2_place <- function(p0, p1, id, txt, sig, fr = seq(0.15, 0.85, by = 0.01)) {
  best <- NULL
  bc <- Inf
  for (f in fr) {
    x <- p0[1] + f * (p1[1] - p0[1])
    y <- p0[2] + f * (p1[2] - p0[2])
    r <- s2_box(x, y, txt, sig)
    pad <- 0.035
    rp <- list(x0 = r$x0 - pad, x1 = r$x1 + pad, y0 = r$y0 - pad, y1 = r$y1 + pad)
    hits <- sum(vapply(.lay$seg, function(s) s$id != id && seg_hits_box(r, s), logical(1)))
    soft <- sum(vapply(.lay$seg, function(s) s$id != id && seg_hits_box(rp, s), logical(1))) - hits
    ovl  <- sum(vapply(S2_PLACED, function(b) r$x0 < b$x1 && b$x0 < r$x1 &&
                         r$y0 < b$y1 && b$y0 < r$y1, logical(1)))
    near <- sum(vapply(S2_PLACED, function(b) {
      dx <- max(b$x0 - r$x1, r$x0 - b$x1, 0)
      dy <- max(b$y0 - r$y1, r$y0 - b$y1, 0)
      sqrt(dx^2 + dy^2) < 0.12
    }, logical(1)))
    nd <- sum(vapply(.lay$node, function(n) box_in_node(r, n), logical(1)))
    cst <- 10 * hits + 2.5 * soft + 100 * ovl + 100 * nd + 6 * near + abs(f - 0.5)
    if (cst < bc) {
      bc <- cst
      best <- c(x, y)
    }
  }
  S2_PLACED[[length(S2_PLACED) + 1]] <<- s2_box(best[1], best[2], txt, sig)
  list(x = best[1], y = best[2], id = id, txt = txt, sig = sig)
}

## ---- 7.12 Supplement Figure S2: the drawing function ------------------------------
## draw_s2(): draw Figure S2 for the four-construct fit to the device dev(path)
## and print its layout check.
draw_s2 <- function(fit, path, dev) {
  V <- S2_V
  dev(path)
  par(mar = c(0, 0, 0, 0), xpd = NA, family = "sans")
  plot.new()
  plot.window(xlim = c(0, FIG_W), ylim = c(0, S2_H), xaxs = "i", yaxs = "i")
  lay_reset()
  S2_PLACED <<- list()
  ## nodes registered first so that label placement can avoid them
  for (x in S2_X) for (i in seq_along(V))
    .lay$node[[length(.lay$node) + 1]] <- c(x, S2_YS[i], S2_RX, S2_RY)
  text(S2_XR, S2_YH, "Between person", cex = 1.0, font = 2)
  text(mean(S2_X), S2_YH, "Within person", cex = 1.0, font = 2)
  text(S2_X[1], S2_YT, "t1", cex = 1.0, font = 2)
  text(S2_X[2], S2_YT, "t2", cex = 1.0, font = 2)
  segments(S2_SEP, 0.04, S2_SEP, S2_YH + 0.06, col = "grey70", lwd = 0.8)
  labs <- draw_ri(fit, V, S2_XR, S2_RXR, RYR, S2_YS, S2_RI[V])

  ## same-session correlations: t1 left of its column, t2 right of its column
  SS <- same_session(fit, V)
  for (j in 1:2) {
    x <- S2_X[j]
    side <- if (j == 1) -1 else 1
    for (k in which(SS$t == j)) {
      q <- SS[k, ]
      sig <- !is.na(q$p) && q$p < .05
      col <- if (sig) COL_SIG else COL_NS_LINE
      lw <- if (sig) 0.9 else 0.8
      id <- sprintf("ss_%d_%d%d", j, q$i, q$j)
      txt <- paste0(fmt(q$r), stars(q$p))
      if (q$j - q$i == 1) {
        y0 <- S2_YS[q$i] - S2_RY
        y1 <- S2_YS[q$j] + S2_RY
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
  ss <- standardizedSolution(fit)
  lag <- list()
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
    ellipse(x, S2_YS[i], S2_RX, S2_RY, lwd = 1.0)
    text(x, S2_YS[i], S2_NODE[V[i]], cex = 0.9)
  }
  chk <- check_layout(basename(path))
  dev.off()
  invisible(chk)
}

## ---- 7.13 Draw supplement Figure S2 (PNG and PDF) ---------------------------------
## Skipped, with a note, if Section 3 has not written its fit.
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

## ---- 7.14 Summary graph ----------------------------------------------------------
## Standardized lagged paths from Session 1 to Session 2, with 95% CIs, for each
## model in this section that converged and is admissible: the reported
## state-anxiety model (Figure 2), the positive-affect companion (left out when
## it does not converge, as with the current data) and the four-construct model
## (Figure S2). Colour = predictor; dashed line = zero.
s07_name <- c(B = "State anxiety", P = "Positive affect", L = "Probability", C = "Cost")
s07_models <- list(list(panel = "Four-occasion model: state anxiety", fit = fit_anx_all),
                   list(panel = "Positive-affect companion", fit = fit_pa_pool))
if (exists("fit_4c"))
  s07_models[[3]] <- list(panel = "Figure S2: four-construct model", fit = fit_4c)
s07_plot_df <- NULL
## loop over the models: keep the t1 -> t2 lagged paths of each admissible fit
for (s07_m in s07_models) {
  if (!lavInspect(s07_m$fit, "converged")) next
  s07_cov <- lavInspect(s07_m$fit, "cov.lv")
  if (min(Re(eigen((s07_cov + t(s07_cov)) / 2, only.values = TRUE)$values)) <= -1e-6) next
  s07_ss <- standardizedSolution(s07_m$fit)
  s07_ss <- s07_ss[s07_ss$op == "~" & grepl("^w[A-Z]2$", s07_ss$lhs), ]
  s07_plot_df <- rbind(s07_plot_df, data.frame(
    panel = s07_m$panel,
    predictor = unname(s07_name[substr(s07_ss$rhs, 2, 2)]),
    outcome = unname(s07_name[substr(s07_ss$lhs, 2, 2)]),
    est = s07_ss$est.std, lo = s07_ss$ci.lower, hi = s07_ss$ci.upper))
}
s07_plot_df$path <- paste(s07_plot_df$predictor, "\u2192", s07_plot_df$outcome)
s07_plot_df$panel <- factor(s07_plot_df$panel, levels = unique(s07_plot_df$panel))
s07_plot <- ggplot(s07_plot_df, aes(x = est, y = path, colour = predictor)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = PAL_SUMMARY[["Neutral"]]) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y") +
  geom_point(size = 2) +
  facet_wrap(~ panel, scales = "free_y", ncol = 3) +
  scale_colour_manual(values = PAL_SUMMARY, name = "Predictor") +
  labs(title = "Lagged paths of the panel models, Session 1 \u2192 Session 2",
       x = "Standardized estimate (95% CI)", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")
save_summary(s07_plot, "S07_panel_model_lagged_paths.png", width = 12, height = 6)
rm(s07_name, s07_models, s07_m, s07_cov, s07_ss, s07_plot_df, s07_plot)


## =============================================================================
## SECTION 8. Shared measurement layer, then the drop-one test (supplement S4.2, Table S7)
## =============================================================================
## What it does : (a) Builds the measurement layer shared by the single-indicator
##                panel models: occasion-specific omega for every construct, scores
##                in Session 1 SD units, and fixed measurement-error variances.
##                (b) Asks whether cost predicts next-session state anxiety when
##                probability is absent: a pre-speech RI-CLPM fitted with both
##                appraisals, with cost only and with probability only.
## Produces     : sem_h2_unique_variance_check.rds (read again in Section 16);
##                supplement S4.2, Table S7.
## Needs        : data file; ri_t1() (set up before Section 1).
##
## Why the drop-one test. The bifactor decomposition (Section 2) puts most of the
## general factor shared by all 14 PCQ items in the cost items; probability keeps
## about 60% of its reliable variance as unique variance, cost about 5-8%. A model
## that enters both subscales assigns the shared part to neither, so cost's
## coefficient should collapse toward zero with probability present but not when
## cost is alone. If cost stays null even alone, the bifactor account is wrong and
## cost carries no prospective information about next-session state anxiety.
## The model is a pre-speech RI-CLPM over the four pre-speech occasions (lagged
## paths equal across transitions, FIML, ML, all participants), with each construct
## a single-indicator latent whose residual is fixed to (1 - omega) * s2. It answers
## only the drop-one question; the parcel-based estimates of Section 5 stand.

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 8 - Aim 2 drop-one test\n")
cat("## shared measurement layer, then supplement S4.2, Table S7\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 8.1 to 8.4: the shared measurement layer (runs once) -----------------------
## This block is skipped if the layer is already in memory (.pcq_h2_prep_done is
## set at its end), so re-running the section does not rebuild it. To step through
## it line by line, run the lines inside the braces.
if (!exists(".pcq_h2_prep_done")) {

## ---- 8.1 Packages, data and column names -----------------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(lavaan)
})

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

## stop if any total-score column is missing from the data file
stopifnot(all(sapply(names(TOT), function(v)
  all(c(sprintf(TOT[[v]]["pre"], 1:4), sprintf(TOT[[v]]["post"], 1:4)) %in% names(raw)))))

cat("\n", strrep("=", 78), "\n", sep = "")
cat("H2: SHARED MEASUREMENT LAYER FOR THE EIGHT-OCCASION MODELS\n")
cat(strrep("=", 78), "\n", sep = "")
cat(sprintf("N in file: %d participants\n", nrow(raw)))

## ---- 8.2 Occasion-specific McDonald's omega from the items -----------------------
## The fixed error variance needs one omega per construct per occasion (pre and
## post speech, Sessions 1-4). Each comes from a one-factor model on that
## occasion's items; it should fall inside the ranges the manuscript reports
## (PCQ .91-.96, BSAM .78-.92, PANAS-PA .89-.95).

## omega_1f(): In: item column names. Out: omega = (sum of loadings)^2 /
## ((sum of loadings)^2 + sum of residual variances), or NA if the CFA fails.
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

## loop over constructs: a 2 x 4 matrix (pre/post x Session 1-4) of omegas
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

## ---- 8.3 Scores in Session 1 SD units and fixed error variances ------------------
## Every total score is divided by its Session 1 pre-speech SD.
sdv <- sapply(names(TOT), function(v) sd(raw[[sprintf(TOT[[v]]["pre"], 1)]], na.rm = TRUE))
cat("\n--- STEP 2. Session-1 pre-speech SDs used for scaling ---\n")
cat("  ", paste(sprintf("%s = %.2f", names(sdv), sdv), collapse = "   "), "\n", sep = "")

## d: one column per construct, assessment (pre/post) and session, e.g. Lpre1, Bpost3
d <- tibble(pid = raw$participant_id)
for (v in names(TOT)) for (t in 1:4) {
  d[[sprintf("%spre%d",  v, t)]] <- raw[[sprintf(TOT[[v]]["pre"],  t)]] / sdv[[v]]
  d[[sprintf("%spost%d", v, t)]] <- raw[[sprintf(TOT[[v]]["post"], t)]] / sdv[[v]]
}

## Fixed error variance e = (1 - omega) * s2, with s2 the observed variance at that
## occasion in the scaled metric (occasion-specific, because variances change
## materially over treatment).
EV <- list()
for (v in names(TOT)) {
  m <- matrix(NA_real_, 2, 4, dimnames = list(c("pre", "post"), paste0("S", 1:4)))
  for (a in c("pre", "post")) for (t in 1:4)
    m[a, t] <- (1 - OMEGA[[v]][a, t]) * var(d[[sprintf("%s%s%d", v, a, t)]], na.rm = TRUE)
  EV[[v]] <- m
}

cat("\n--- Fixed residual (measurement-error) variances, baseline-SD units ---\n")
for (v in names(EV)) cat(sprintf("  %-16s pre %s | post %s\n", NMFULL[v],
  paste(sprintf("%.3f", EV[[v]]["pre", ]), collapse = " "),
  paste(sprintf("%.3f", EV[[v]]["post", ]), collapse = " ")))

## ---- 8.4 Syntax builder for the eight-occasion (pre and post speech) model -------
## build_lcs(): lavaan syntax with, per construct and session, a within-person level
## (loads on pre and post) and a latent in-session change (loads on post only).
## Not fitted in this script; kept as the definition of the eight-occasion model
## that this measurement layer serves.
##  V             three construct letters
##  ev            list of 2x4 fixed residual-variance matrices
##  constrain     TRUE  = structural paths equal across the three transitions
##                FALSE = free at every transition
##  predict_delta TRUE  = also regress next-session change on the six predictors
##  pc_equal      TRUE  = one proportional-change parameter per construct
##  drop_ri       constructs whose random-intercept variance is fixed to zero
##  no_ri         TRUE  = no random intercepts at all (comparison model)
build_lcs <- function(V, ev, constrain = TRUE, predict_delta = FALSE,
                      pc_equal = TRUE, drop_ri = character(0), no_ri = FALSE) {
  s <- character(0)

  for (v in V) {
    ## random intercept on levels: unit loading on all eight occasions
    if (!no_ri) {
      s <- c(s, sprintf("RI%s =~ %s", v, paste(c(
        sprintf("1*%spre%d",  v, 1:4),
        sprintf("1*%spost%d", v, 1:4)), collapse = " + ")))
      s <- c(s, sprintf("RI%s ~ 0*1", v))
      if (v %in% drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
    }
    for (t in 1:4) {
      ## within-person level deviation: loads on pre and post
      s <- c(s, sprintf("w%s%d =~ 1*%spre%d + 1*%spost%d", v, t, v, t, v, t))
      ## latent within-session change: unit loading on post only
      s <- c(s, sprintf("d%s%d =~ 1*%spost%d", v, t, v, t))
      ## fixed measurement error, free latent means, zero intercepts
      s <- c(s, sprintf("%spre%d  ~~ %.8f*%spre%d",  v, t, ev[[v]]["pre",  t], v, t),
                sprintf("%spost%d ~~ %.8f*%spost%d", v, t, ev[[v]]["post", t], v, t),
                sprintf("%spre%d  ~ 0*1", v, t),
                sprintf("%spost%d ~ 0*1", v, t),
                sprintf("w%s%d ~ 1", v, t),
                sprintf("d%s%d ~ 1", v, t))
      ## proportional change: change on its own same-session entry level
      s <- c(s, sprintf("d%s%d ~ %sw%s%d", v, t,
                        if (pc_equal) sprintf("pc_%s*", v) else "", v, t))
    }
  }

  ## random intercepts and the Session 1 within components (see ri_t1)
  if (!no_ri) {
    for (a in V) for (b in V) s <- c(s, ri_t1(a, b, drop_ri))
    for (q in combn(V, 2, simplify = FALSE))
      s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1],
                        if (any(q %in% drop_ri)) "0*" else "", q[2]))
  }

  ## structural block, equal across the three transitions if constrain = TRUE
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

  ## same-occasion covariances among the within components
  for (t in 1:4) for (q in combn(V, 2, simplify = FALSE)) {
    s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
    s <- c(s, sprintf("d%s%d ~~ d%s%d", q[1], t, q[2], t))
  }

  paste(unique(s), collapse = "\n")
}

.pcq_h2_prep_done <- TRUE
}   # end of the measurement-layer block

## ---- 8.5 Helper functions for the drop-one test ----------------------------------
CTL  <- list(iter.max = 20000, eval.max = 40000)                   # optimizer limits
FITM <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "bic")    # fit indices printed

## build_riclpm(): syntax of the pre-speech RI-CLPM on single-indicator latents.
## In: construct letters V; drop_ri = constructs whose RI variance is fixed to zero.
## Residual of each score fixed to EV (8.3); lagged paths k_<outcome><predictor>
## equal across the three transitions.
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

## adm(): is a fit admissible? TRUE if converged, latent covariance matrix positive
## semidefinite, no negative variances and no correlation beyond 1; NA if not converged.
adm <- function(f) {
  if (!lavInspect(f, "converged")) return(NA)
  psi <- lavInspect(f, "cov.lv")
  pe <- parameterEstimates(f)
  vv <- subset(pe, op == "~~" & lhs == rhs & se > 0)
  rr <- suppressWarnings(cov2cor(psi))
  min(eigen(psi, only.values = TRUE)$values) > -1e-6 && !any(vv$est < 0) &&
    !any(abs(rr[row(rr) != col(rr)]) > 1.0001, na.rm = TRUE)
}

## get1(): one standardized parameter (by label) as printed text: estimate, SE,
## 95% CI and p; NULL if the label is not in the model.
get1 <- function(f, lab) {
  ss <- standardizedSolution(f)
  i <- match(lab, ss$label)
  if (is.na(i)) return(NULL)
  sprintf("%6.3f  SE %.3f  [%6.3f, %6.3f]  p = %.4f",
          ss$est.std[i], ss$se[i], ss$ci.lower[i], ss$ci.upper[i], ss$pvalue[i])
}

## fit_one(): fit the RI-CLPM for constructs V and print its fit and the paths into
## next-session state anxiety. If the fit is inadmissible, the RI variance with the
## largest p value is fixed to zero and the model refitted. Out: the lavaan fit.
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
  g <- get1(f, "k_BB")
  if (!is.null(g)) cat(sprintf("   %-16s (autoregression):      %s\n", "anxiety", g))
  f
}

## ---- 8.6 Fit the three models: both appraisals, cost only, probability only -------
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

## ---- 8.7 How much within-person variance the two subscales share -----------------
## Same-session correlation of the probability and cost within-person components,
## and the random-intercept variances, in the model with both appraisals.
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

## ---- 8.8 Save the three fits ------------------------------------------------------
saveRDS(list(both = f_both, cost_only = f_Cb, lik_only = f_Lb),
        "sem_h2_unique_variance_check.rds")
cat("\nSaved to sem_h2_unique_variance_check.rds\n")

## ---- 8.9 Summary graph ----------------------------------------------------------
## The drop-one test: standardized paths into next-session state anxiety (95% CIs)
## in each of the three models. Compare the cost rows with and without probability.
s08_fits <- list(`Both appraisals` = f_both, `Cost only` = f_Cb, `Probability only` = f_Lb)
s08_plot_df <- NULL
## loop over the three fits: keep the paths k_BL, k_BC, k_BB that each model has
for (s08_model in names(s08_fits)) {
  s08_ss <- standardizedSolution(s08_fits[[s08_model]])
  s08_i <- match(c("k_BL", "k_BC", "k_BB"), s08_ss$label)
  s08_i <- s08_i[!is.na(s08_i)]
  s08_plot_df <- rbind(s08_plot_df, data.frame(
    model = s08_model,
    predictor = unname(c(k_BL = "Probability", k_BC = "Cost",
                         k_BB = "State anxiety")[s08_ss$label[s08_i]]),
    est = s08_ss$est.std[s08_i], lo = s08_ss$ci.lower[s08_i], hi = s08_ss$ci.upper[s08_i]))
}
s08_plot_df$model <- factor(s08_plot_df$model, levels = rev(names(s08_fits)))
s08_plot <- ggplot(s08_plot_df, aes(x = est, y = model, colour = predictor)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = PAL_SUMMARY[["Neutral"]]) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.2, orientation = "y",
                position = position_dodge(width = 0.5)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.5)) +
  scale_colour_manual(values = PAL_SUMMARY, name = "Predictor (Session t)") +
  labs(title = "Drop-one test: paths into next-session pre-speech state anxiety",
       subtitle = "Pre-speech RI-CLPM on single-indicator latents; paths equal across transitions",
       x = "Standardized estimate, Session 1 to 2 (95% CI)", y = "Appraisals in the model") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
save_summary(s08_plot, "S08_drop_one_test.png")
rm(s08_fits, s08_model, s08_ss, s08_i, s08_plot_df, s08_plot)


## =============================================================================
## SECTION 9. Condition sensitivity across Aims 1-3 (supplement S6, Table S11; S2)
## =============================================================================
## What it does : Refits every model reported in the main text with condition
##                (three arms, sum-to-zero codes) crossed with its focal
##                predictor(s), and asks whether any focal estimate or verdict
##                moves. Also counts the analytic sample and shows the evidence
##                behind the missing-at-random assumption.
## Produces     : csv/analytic_sample_*.csv (supplement S2);
##                csv/sensitivity_*.csv and the summary table COND_SUMMARY
##                (supplement S6, Table S11); objects analytic_sample and
##                COND_SUMMARY, which Section 16 prints.
## Needs        : raw, pcq_long, pcq_int_long, person_means, clinical,
##                h1_trajectory_fit, h1_int_fit, h3_bfoes/psas/lsas/oasis,
##                table_2, build_outcome_long, pred_sd_person (Section 1);
##                sem_h2_primary_v43.rds (Section 5);
##                sem_latent_riclpm_fit.rds (Section 3).
##
## The three arms (other-imagery, self-imagery and exposure only in the
## manuscript; coded Imagined Supportive Other, Self-Talk and Exposure Only in
## the data file) differ only in a brief imagery procedure before Speeches 2
## and 3. No reported model contains condition. For each one this section
## prints (i) a likelihood-ratio test of every term involving condition, and of
## the highest-order condition block on its own, and (ii) the focal estimates
## beside their condition-crossed values. Sum-to-zero codes keep the focal
## terms of the sensitivity model equal to the arm-averaged effects.
## For the panel models condition enters as a time-invariant covariate; the
## multiple-group panel model is in Section 9b.

## Printed section heading (appears in the console output)
cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 9 - condition sensitivity for all three aims, and the analytic sample\n")
cat("## Results, Condition as Sensitivity Analyses; supplement S6 (Table S11) and S2 (analytic sample, MAR evidence)\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 9.1 Packages and the objects this section needs ------------------------
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(tibble)
  library(lme4); library(lmerTest); library(broom.mixed); library(emmeans)
  library(lavaan)
})

## Stop early, with a clear message, if Section 1 has not been run
.need_obj <- c("raw", "pcq_long", "pcq_int_long", "person_means", "clinical")
.missing  <- .need_obj[!vapply(.need_obj, exists, logical(1), envir = .GlobalEnv)]
if (length(.missing))
  stop("Section 1 of this script must run first; missing objects: ",
       paste(.missing, collapse = ", "))

## The three arms, and one row per participant with that participant's arm
CONDS <- c("Imagined Supportive Other", "Self-Talk", "Exposure Only")
cond_lookup <- raw |>
  select(participant_id, final_condition) |>
  mutate(final_condition = factor(final_condition, levels = CONDS))

## ---- 9.2 Helper functions for this section ----------------------------------
## lmer settings used by every refit in this section
ctl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))

## Arm as a factor with sum-to-zero (effect) contrasts
ecode <- function(x) C(factor(x, levels = CONDS), contr.sum)

## Likelihood-ratio test of two nested ML fits -> c(chisq, df, p).
## Computed from logLik directly, so the two fits may use different data frames
## (they must use the same rows).
lrt <- function(m0, m1) {
  l0 <- logLik(m0)
  l1 <- logLik(m1)
  stopifnot(nobs(m0) == nobs(m1))
  chisq <- as.numeric(2 * (l1 - l0))
  df <- attr(l1, "df") - attr(l0, "df")
  c(chisq = chisq, df = df, p = pchisq(chisq, df, lower.tail = FALSE))
}

## One comparison row: label, reported estimate, condition-crossed estimate, difference
cmp <- function(label, reported, crossed) {
  data.frame(estimate = label, reported = round(reported, 3),
             condition_crossed = round(crossed, 3),
             difference = round(crossed - reported, 3))
}

## One row of the summary table (supplement Table S11). omnibus and block are
## the c(chisq, df, p) vectors returned by lrt() or built from a Wald test.
cond_row <- function(analysis, sensitivity, omnibus, block, block_label,
                     n_focal, largest_change, verdict_changes) {
  data.frame(
    analysis = analysis, sensitivity_model = sensitivity,
    omnibus_chisq = unname(omnibus["chisq"]), omnibus_df = unname(omnibus["df"]),
    omnibus_p = unname(omnibus["p"]),
    block = block_label,
    block_chisq = unname(block["chisq"]), block_df = unname(block["df"]),
    block_p = unname(block["p"]),
    n_focal = n_focal, largest_change = largest_change,
    verdict_changes = verdict_changes, stringsAsFactors = FALSE)
}

## Aim 1 trajectory model: per-subscale time slopes, and their difference
slopes_of <- function(f) as.data.frame(summary(emtrends(f, ~ dimension, var = "time_c")))
diff_of   <- function(f) as.data.frame(summary(pairs(emtrends(f, ~ dimension, var = "time_c")),
                                               infer = TRUE))

## Aim 1 interval-level model: mean step per interval x subscale, and the
## Cost - Probability contrast within each interval
steps_of <- function(f) as.data.frame(summary(emmeans(f, ~ subscale | interval), infer = TRUE))
contr_of <- function(f) as.data.frame(summary(pairs(emmeans(f, ~ subscale | interval),
                                                    reverse = TRUE),
                                              infer = TRUE, adjust = "none"))

## TRUE if a lavaan fit exists and converged
ok <- function(f) !inherits(f, "try-error") && lavInspect(f, "converged")

## Standardized cross-lagged paths of the three-construct panel model
## (labels kALL_<outcome><predictor>); autoregressions are dropped
pull_k <- function(f) {
  ss <- standardizedSolution(f)
  a <- ss[grepl("^kALL_", ss$label) & ss$op == "~", ]
  a <- a[!duplicated(a$label), c("label", "est.std", "pvalue")]
  a <- a[substr(a$label, 6, 6) != substr(a$label, 7, 7), ]   # cross-lags only
  a
}

## Standardized lagged paths of the four-construct panel model (labels k_<outcome><predictor>)
pull_k4 <- function(f) {
  ss <- standardizedSolution(f)
  a <- ss[grepl("^k_", ss$label) & ss$op == "~", ]
  a <- a[!duplicated(a$label), c("label", "est.std", "pvalue")]
  a
}

## Column of raw for session s, from a sprintf stem such as "pcq_pre_likelihood_p%d_total"
gcol <- function(stem, s) raw[[sprintf(stem, s)]]

## Table 1 coefficients (between and within components) of a hybrid model,
## with Benjamini-Hochberg p values across those 12 terms
grab_hy <- function(f) {
  td <- broom.mixed::tidy(f, effects = "fixed")
  td <- td[grepl("^(in|ax|entry)_[LC]_(btw|wth)$", td$term), ]
  td$p_FDR <- p.adjust(td$p.value, "BH")
  td[, c("term", "estimate", "p.value", "p_FDR")]
}

## Aim 3: refit one clinical outcome o with condition crossed with time x appraisal.
## Returns the omnibus and block tests, the standardized focal interactions
## (same standardization as main-text Table 2), and the sample size.
fit_h3_with_condition <- function(o) {
  rep_fit <- H3REP[[o]]$fit
  tp <- levels(H3REP[[o]]$d$time_f)
  d <- build_outcome_long(o, tp) |> drop_na(y, all_of(PRED4), final_condition)
  d$time_f <- relevel(factor(d$time_f, levels = tp), ref = "t1")
  d$cond_e <- ecode(d$final_condition)
  ## same random-effects structure as the reported fit
  re <- if (ncol(as.matrix(VarCorr(rep_fit)$participant_id)) > 1)
          "(time_f | participant_id)" else "(1 | participant_id)"
  P4 <- paste(PRED4, collapse = " + ")
  m_cx <- lmer(as.formula(paste0("y ~ time_f * (", P4, ") * cond_e + ", re)),
               data = d, REML = FALSE, control = ctl)
  m_ct <- lmer(as.formula(paste0("y ~ time_f * (", P4, ") + time_f * cond_e + ", re)),
               data = d, REML = FALSE, control = ctl)
  om <- lrt(rep_fit, m_cx)   # every condition term
  bl <- lrt(m_ct, m_cx)      # condition x appraisal, including x time
  td <- broom.mixed::tidy(m_cx, effects = "fixed") |>
    filter(grepl(paste0("^time_ft[0-9]+:(", paste(PRED4, collapse = "|"), ")$"), term))
  ysd <- sd(d$y)
  td <- td |>
    mutate(outcome = o,
           time = sub(":.*", "", sub("^time_f", "", term)),
           mech = sub("^time_ft[0-9]+:", "", term),
           std_beta_cx = estimate * pred_sd_person[mech] / ysd,
           p_cx = p.value,
           pFDR_cx = p.adjust(p.value, "BH")) |>
    select(outcome, time, mech, std_beta_cx, p_cx, pFDR_cx)
  list(omnibus = om, block = bl, td = td, n_rows = nrow(d),
       n_pid = n_distinct(d$participant_id))
}

## ---- 9.3 Analytic sample: participants at each occasion ---------------------
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 1 — ANALYTIC SAMPLE, ATTRITION, AND THE MISSING-DATA EVIDENCE\n")
cat(strrep("=", 78), "\n", sep = "")

## Everyone in the file was randomized to an active arm and completed the
## Session 1 baseline, so everything below is attrition during the study.
N_TOTAL <- n_distinct(raw$participant_id)
cat(sprintf("\nActive-condition participants with a Session 1 assessment: %d\n", N_TOTAL))

## Participants with a pre-speech PCQ at Sessions 1-4 and at the 2-week follow-up (p5)
sess_n <- tibble(
  occasion = c(paste("Session", 1:4), "2-week follow-up"),
  n = c(vapply(1:4, function(s)
          sum(!is.na(raw[[paste0("pcq_pre_likelihood_p", s, "_total")]])), integer(1)),
        sum(!is.na(raw$pcq_pre_likelihood_p5_total))))
sess_n$percent_of_352 <- round(100 * sess_n$n / N_TOTAL, 1)
cat("\nParticipants contributing a pre-speech PCQ at each occasion:\n")
print(as.data.frame(sess_n), row.names = FALSE)

## ---- 9.4 Session-to-session transitions -------------------------------------
## A transition s -> s+1 counts when both subscales have a post-speech score at
## session s and a pre-speech score at session s + 1. One row per valid transition.
trans_ok <- map_dfr(1:3, function(s) {
  tibble(participant_id = raw$participant_id, transition = s,
         ok = !is.na(raw[[paste0("pcq_post_likelihood_p", s, "_total")]]) &
              !is.na(raw[[paste0("pcq_pre_likelihood_p", s + 1, "_total")]]) &
              !is.na(raw[[paste0("pcq_post_consequences_p", s, "_total")]]) &
              !is.na(raw[[paste0("pcq_pre_consequences_p", s + 1, "_total")]]))
}) |> filter(ok)

## Number of transitions each participant contributes
per_pid <- trans_ok |> count(participant_id, name = "k")
cat(sprintf("\nValid session-to-session transitions: %d of %d possible (%d x 3)\n",
            nrow(trans_ok), 3 * N_TOTAL, N_TOTAL))
cat("Participants by number of transitions contributed:\n")
print(as.data.frame(table(transitions = per_pid$k)), row.names = FALSE)

## Included = at least one transition; excluded = none
incl <- per_pid$participant_id
excl <- setdiff(raw$participant_id, incl)
cat(sprintf("\nContributed at least one transition: %d.  Contributed none: %d.\n",
            length(incl), length(excl)))

## For the excluded: last session with a pre-speech PCQ (0 = none)
last_sess <- vapply(excl, function(pid) {
  r <- raw[raw$participant_id == pid, ]
  pres <- vapply(1:4, function(s)
    !is.na(r[[paste0("pcq_pre_likelihood_p", s, "_total")]]), logical(1))
  if (!any(pres)) 0L else max(which(pres))
}, integer(1))
cat("Last session reached by those contributing no transition:\n")
print(as.data.frame(table(last_session = last_sess)), row.names = FALSE)

## ---- 9.5 Missing-at-random evidence: baseline comparison ---------------------
## MAR cannot be tested against missing not at random from the observed data.
## What can be shown: missingness is discontinuation rather than item skipping,
## and those who discontinued did not differ at baseline on the model variables.
base_vars <- c(`PCQ-Probability` = "pcq_pre_likelihood_p1_total",
               `PCQ-Cost`       = "pcq_pre_consequences_p1_total",
               `State anxiety (BSAM)` = "bsam_pre_speech_total_p1",
               `Positive affect (PANAS-PA)` = "panas_pre_total_p1",
               BFOES            = "bfoes_total_p1",
               PSAS             = "psas_total_p1",
               `LSAS-SR`        = "lsas_total_p1",
               OASIS            = "oasis_total_p1")

## One row per baseline measure: means and SDs of included vs excluded,
## Cohen's d (pooled SD) and the Welch t-test p
baseline_compare <- map_dfr(names(base_vars), function(nm) {
  v <- base_vars[[nm]]
  x <- raw[[v]][raw$participant_id %in% incl]
  y <- raw[[v]][raw$participant_id %in% excl]
  nx <- sum(!is.na(x))
  ny <- sum(!is.na(y))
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

## ---- 9.6 Attrition by condition ---------------------------------------------
cat("\n---- Attrition by condition ----\n")
cond_tab <- table(contributed = ifelse(raw$participant_id %in% incl, "yes", "no"),
                  condition = factor(raw$final_condition, levels = CONDS))
print(cond_tab)
cond_chisq <- chisq.test(cond_tab)
cat(sprintf("chi2(%d) = %.2f, p = %.3f\n",
            cond_chisq$parameter, cond_chisq$statistic, cond_chisq$p.value))

## Everything above, kept together for the Results checklist (Section 16)
analytic_sample <- list(n_total = N_TOTAL, session_n = sess_n,
                        n_transitions = nrow(trans_ok),
                        transitions_per_pid = table(per_pid$k),
                        n_included = length(incl), n_excluded = length(excl),
                        last_session_excluded = table(last_sess),
                        baseline_compare = baseline_compare,
                        condition_table = cond_tab, condition_chisq = cond_chisq)

## One summary row per reported model is collected here (supplement Table S11)
COND_ROWS <- list()

## ---- 9.7 Aim 1 trajectory model: condition x time x subscale ----------------
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 2 — AIM 1 TRAJECTORY MODELS, CONDITION CROSSED WITH TIME x SUBSCALE\n")
cat(strrep("=", 78), "\n", sep = "")

## Add each participant's arm (effect-coded) to the two Aim 1 data frames
pcq_long_c     <- pcq_long     |> left_join(cond_lookup, by = "participant_id")
pcq_int_long_c <- pcq_int_long |> left_join(cond_lookup, by = "participant_id")
pcq_long_c$cond_e     <- ecode(pcq_long_c$final_condition)
pcq_int_long_c$cond_e <- ecode(pcq_int_long_c$final_condition)

## Full model (condition crossed with time x subscale) and the same model
## without the three-way term
h1m1_cxt <- lmer(score ~ time_c * dimension * cond_e + (time_c | participant_id),
                 data = pcq_long_c, REML = FALSE, control = ctl)
h1m1_no3 <- lmer(score ~ time_c * dimension + time_c * cond_e + dimension * cond_e +
                   (time_c | participant_id),
                 data = pcq_long_c, REML = FALSE, control = ctl)
o_h1m1  <- lrt(h1_trajectory_fit, h1m1_cxt)   # every condition term
b_h1m1  <- lrt(h1m1_no3, h1m1_cxt)            # condition x time x subscale only

## Slopes and slope difference, reported model (s0, d0) vs condition-crossed (s2, d2)
s0 <- slopes_of(h1_trajectory_fit)
s2 <- slopes_of(h1m1_cxt)
d0 <- diff_of(h1_trajectory_fit)
d2 <- diff_of(h1m1_cxt)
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
COND_ROWS[["h1_traj"]] <- cond_row(
  "Aim 1, trajectory model (Model 1)",
  "score ~ time x subscale x condition",
  o_h1m1, b_h1m1, "condition x time x subscale",
  1, max(abs(h1m1_compare$difference)),
  as.integer((d0$p.value < .05) != (d2$p.value < .05)))

## ---- 9.8 Aim 1 interval-level model: condition x interval x subscale --------
h1m2_cxt <- lmer(delta ~ interval * subscale * cond_e + (1 | participant_id),
                 data = pcq_int_long_c, REML = FALSE, control = ctl)
h1m2_no3 <- lmer(delta ~ interval * subscale + interval * cond_e + subscale * cond_e +
                   (1 | participant_id),
                 data = pcq_int_long_c, REML = FALSE, control = ctl)
o_h1m2 <- lrt(h1_int_fit, h1m2_cxt)
b_h1m2 <- lrt(h1m2_no3, h1m2_cxt)

## Mean steps (w) and Cost - Probability contrasts (c), reported (0) vs crossed (2),
## with the crossed rows put in the reported order
w0 <- steps_of(h1_int_fit)
w2 <- steps_of(h1m2_cxt)
c0 <- contr_of(h1_int_fit)
c2 <- contr_of(h1m2_cxt)
w0$key <- paste(w0$interval, w0$subscale)
w2$key <- paste(w2$interval, w2$subscale)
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
COND_ROWS[["h1_int"]] <- cond_row(
  "Aim 1, interval-level change model (Model 2)",
  "change ~ interval x subscale x condition",
  o_h1m2, b_h1m2, "condition x interval x subscale",
  nrow(w0) + nrow(c0), max(abs(c(h1m2_steps$difference, h1m2_contr$difference))),
  sum((c0$p.value < .05) != (c2$p.value < .05)))

## ---- 9.9 Aim 2 primary panel model: condition as a time-invariant covariate --
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 3 — AIM 2 PRIMARY PANEL MODEL (three constructs, pooled), CONDITION AS A TIC\n")
cat(strrep("=", 78), "\n", sep = "")

## Model A: condition predicts the three random intercepts (do the arms differ
## in stable level?). Because each random intercept covaries with its own
## Session 1 within-person component, the lagged paths can shift slightly.
## Model B: condition also predicts the within-person components at Sessions
## 2-4 (the panel analogue of condition x time).
## Effect codes: cE1 = Imagined Supportive Other vs Exposure Only,
## cE2 = Self-Talk vs Exposure Only.
## The if-blocks skip this step, with a message, if Section 5's saved fit is missing.
h2_tic_compare <- NULL
if (!file.exists("sem_h2_primary_v43.rds")) {
  cat("\n  sem_h2_primary_v43.rds not found - Section 5 must run first.\n")
} else {
  P <- readRDS("sem_h2_primary_v43.rds")
  if (is.null(P$syntax_pooled)) {
    cat("\n  saved primary fit carries no pooled syntax - re-run Section 5.\n")
  } else {
    ## Section 5's parcel data with the two effect codes added
    dp <- P$data |> left_join(cond_lookup, by = c("pid" = "participant_id"))
    dp$cE1 <- ifelse(dp$final_condition == CONDS[1], 1,
                     ifelse(dp$final_condition == CONDS[3], -1, 0))
    dp$cE2 <- ifelse(dp$final_condition == CONDS[2], 1,
                     ifelse(dp$final_condition == CONDS[3], -1, 0))
    ## Covariate lines added to the reported model syntax (L = probability,
    ## C = cost, B = state anxiety)
    V3 <- c("L", "C", "B")
    tic_ri <- sprintf("RI%s ~ tR%s1*cE1 + tR%s2*cE2", V3, V3, V3)
    tic_w  <- unlist(lapply(2:4, function(t)
      sprintf("w%s%d ~ tW%s%d1*cE1 + tW%s%d2*cE2", V3, t, V3, t, V3, t)))
    fitA <- try(sem(paste(c(P$syntax_pooled, tic_ri), collapse = "\n"),
                    data = dp, missing = "fiml", estimator = "ML"), silent = TRUE)
    fitB <- try(sem(paste(c(P$syntax_pooled, tic_ri, tic_w), collapse = "\n"),
                    data = dp, missing = "fiml", estimator = "ML"), silent = TRUE)
    NM3 <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
    k0 <- pull_k(P$fit_pooled)   # reported cross-lags

    ## Model A: condition effects on the random intercepts, and Wald tests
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
      ## one two-df Wald test per construct
      for (v in V3) {
        wv <- lavTestWald(fitA, constraints = sprintf("tR%s1 == 0\ntR%s2 == 0", v, v))
        cat(sprintf("  %-16s chi2(%d) = %.2f, p = %.3f\n", NM3[v], wv$df, wv$stat, wv$p.value))
      }
      kA <- pull_k(fitA)
      kA <- kA[match(k0$label, kA$label), ]
      cat(sprintf("largest change in a cross-lagged path under Model A: %.3f\n",
                  max(abs(kA$est.std - k0$est.std))))
    } else cat("\n  Model A did not converge.\n")

    ## Model B: Wald tests of the within-person paths (wB) and of all
    ## condition paths (wBa), then the cross-lags beside the reported ones
    if (ok(fitB)) {
      wB  <- lavTestWald(fitB, constraints = paste(
        unlist(lapply(2:4, function(t) sprintf("tW%s%d1 == 0\ntW%s%d2 == 0", V3, t, V3, t))),
        collapse = "\n"))
      wBa <- lavTestWald(fitB, constraints = paste(c(
        sprintf("tR%s1 == 0\ntR%s2 == 0", V3, V3),
        unlist(lapply(2:4, function(t) sprintf("tW%s%d1 == 0\ntW%s%d2 == 0", V3, t, V3, t)))),
        collapse = "\n"))
      kB <- pull_k(fitB)
      kB <- kB[match(k0$label, kB$label), ]
      h2_tic_compare <- data.frame(
        predictor = NM3[substr(k0$label, 7, 7)], outcome = NM3[substr(k0$label, 6, 6)],
        reported = round(k0$est.std, 3), p_rep = round(k0$pvalue, 4),
        condition_tic = round(kB$est.std, 3), p_tic = round(kB$pvalue, 4),
        difference = round(kB$est.std - k0$est.std, 3))
      ## flip = the p < .05 verdict differs between the two models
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
      COND_ROWS[["h2_tic"]] <- cond_row(
        "Aim 2, panel model (Figure 2, pooled)",
        "condition as TIC on random intercepts and within-person components",
        c(chisq = wBa$stat, df = wBa$df, p = wBa$p.value),
        c(chisq = wB$stat, df = wB$df, p = wB$p.value),
        "condition -> within-person components",
        nrow(h2_tic_compare), max(abs(h2_tic_compare$difference)),
        sum(h2_tic_compare$flip))
      write.csv(h2_tic_compare, "csv/sensitivity_h2_primary_condition_tic.csv", row.names = FALSE)
    } else cat("\n  Model B did not converge.\n")
    ## The multiple-group panel model (arms as groups) is Section 9b, step 9b.6
    if (file.exists("csv/s6b_mg_focal_crosslags_by_arm.csv"))
      cat("\n  (multiple-group RI-CLPM: see Section 9b Part 3 and csv/s6b_mg_focal_crosslags_by_arm.csv)\n")
  }
}

## ---- 9.10 Four-construct companion model: same covariate specification -----
## Condition on every free random intercept and on the within-person components
## at Sessions 2-4. Skipped, with a message, if Section 3's saved fit is missing.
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
    ## Section 3's parcel data with the two effect codes added
    dp4 <- R$data_pre |>
      left_join(cond_lookup, by = c("pid" = "participant_id")) |>
      mutate(cE1 = ifelse(final_condition == CONDS[1], 1,
                          ifelse(final_condition == CONDS[3], -1, 0)),
             cE2 = ifelse(final_condition == CONDS[2], 1,
                          ifelse(final_condition == CONDS[3], -1, 0)))
    ## Random intercepts that have free variance in Section 3's model
    free_ri <- setdiff(c("L", "C", "B", "P"), R$dropped_pre)
    extra <- c(sprintf("RI%s ~ cE1 + cE2", free_ri),
               unlist(lapply(2:4, function(t)
                 sprintf("w%s%d ~ cE1 + cE2", c("L", "C", "B", "P"), t))))
    fit_c <- try(sem(paste(c(R$syntax_pre, extra), collapse = "\n"), data = dp4,
                     missing = "fiml", estimator = "ML"), silent = TRUE)
    if (inherits(fit_c, "try-error") || !lavInspect(fit_c, "converged")) {
      cat("  companion model with condition did not converge.\n")
    } else {
      ## Reported (k0) vs with condition (k1), cross-lags only
      k0 <- pull_k4(R$latent)
      k1 <- pull_k4(fit_c)
      k1 <- k1[match(k0$label, k1$label), ]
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

## ---- 9.11 Aim 2 multilevel model of next-session anxiety (Table 1) ----------
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 4 — TABLE 2 HYBRID MODEL, CONDITION CROSSED WITH EVERY PREDICTOR\n")
cat(strrep("=", 78), "\n", sep = "")

## Transitions s -> s+1 (818 transitions, 301 participants), built as in
## Section 13. Change is post minus pre (in-session) and next pre minus post
## (across-session); BSAM item means are rescaled to sums (x 6).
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

## z-score the predictors, keep complete rows, split each focal predictor into
## its person mean (_btw) and the deviation from it (_wth), add the arm
ZC <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
hy <- hy_trans |>
  mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(ZC))
FOCAL <- c("in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
hy <- hy |>
  group_by(pid) |>
  mutate(across(all_of(FOCAL), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                .names = "{.col}_{.fn}")) |>
  ungroup() |>
  left_join(cond_lookup, by = c("pid" = "participant_id"))
hy$cond_e <- ecode(hy$final_condition)

## Reported model, + condition main effect, and condition x every predictor
RHS_h <- paste(c("entry_B", paste0(FOCAL, "_btw"), paste0(FOCAL, "_wth")), collapse = " + ")
hy_rep <- lmer(as.formula(paste("y ~", RHS_h, "+ (1 | pid)")), hy, REML = FALSE, control = ctl)
hy_c   <- lmer(as.formula(paste("y ~", RHS_h, "+ cond_e + (1 | pid)")), hy,
               REML = FALSE, control = ctl)
hy_cx  <- lmer(as.formula(paste("y ~ cond_e * (", RHS_h, ") + (1 | pid)")), hy,
               REML = FALSE, control = ctl)
o_hy <- lrt(hy_rep, hy_cx)
b_hy <- lrt(hy_c, hy_cx)
cat(sprintf("N = %d transitions, %d participants\n", nrow(hy), n_distinct(hy$pid)))
cat(sprintf("omnibus, all condition terms:        chi2(%d) = %.2f, p = %.3f\n",
            o_hy["df"], o_hy["chisq"], o_hy["p"]))
cat(sprintf("condition x the 13 predictors:       chi2(%d) = %.2f, p = %.3f\n",
            b_hy["df"], b_hy["chisq"], b_hy["p"]))

## Coefficients standardized by the outcome SD, reported (g0) vs crossed (g1)
ysd_hy <- sd(hy$y)
g0 <- grab_hy(hy_rep)
g1 <- grab_hy(hy_cx)
g1 <- g1[match(g0$term, g1$term), ]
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
hyb_cond_compare$flip_FDR <- (hyb_cond_compare$pFDR_rep < .05) !=
                             (hyb_cond_compare$pFDR_crossed < .05)
cat("\n--- Table 1 coefficients (standardized), reported vs condition-crossed ---\n")
print(hyb_cond_compare, row.names = FALSE)
cat(sprintf("largest change: %.3f; BH verdict changes: %d of %d\n",
            max(abs(hyb_cond_compare$difference)), sum(hyb_cond_compare$flip_FDR),
            nrow(hyb_cond_compare)))
COND_ROWS[["hybrid"]] <- cond_row(
  "Aim 2, multilevel model of next-session anxiety (Table 1)",
  "anxiety ~ condition x (all 13 predictors)",
  o_hy, b_hy, "condition x predictors",
  nrow(hyb_cond_compare), max(abs(hyb_cond_compare$difference)),
  sum(hyb_cond_compare$flip_FDR))
write.csv(hyb_cond_compare, "csv/sensitivity_h2_hybrid_condition.csv", row.names = FALSE)

## ---- 9.12 Aim 3 clinical outcomes: condition x time x appraisal -------------
cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("PART 5 — AIM 3 CLINICAL-OUTCOME MODELS, CONDITION CROSSED WITH TIME x APPRAISAL\n")
cat(strrep("=", 78), "\n", sep = "")

## The four person-level appraisal predictors and the four reported fits (Section 1)
PRED4 <- c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean")
H3REP <- list(bfoes = h3_bfoes, psas = h3_psas, lsas = h3_lsas, oasis = h3_oasis)

## Refit each outcome with condition crossed in (see fit_h3_with_condition above)
h3_cx <- lapply(names(H3REP), fit_h3_with_condition)
names(h3_cx) <- names(H3REP)

## Per outcome: omnibus and condition x appraisal tests, BH-adjusted across outcomes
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

## Focal time x appraisal interactions: main-text Table 2 beside the crossed refit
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

## One summary row per outcome
H3_NAMES <- c(bfoes = "fear of evaluation", psas = "public speaking anxiety",
              lsas = "social anxiety", oasis = "overall anxiety and impairment")
for (o in names(h3_cx)) {
  cc <- h3_cond_compare |> filter(outcome == o)
  COND_ROWS[[paste0("h3_", o)]] <- cond_row(
    sprintf("Aim 3, %s (Table 2)", H3_NAMES[o]),
    "outcome ~ time x appraisal x condition",
    h3_cx[[o]]$omnibus, h3_cx[[o]]$block, "condition x appraisal (incl. x time)",
    nrow(cc), max(abs(cc$difference)), sum(cc$flip_FDR))
}
write.csv(h3_cond_compare, "csv/sensitivity_h3_condition_x_predictor.csv", row.names = FALSE)
write.csv(h3_cond_tests, "csv/sensitivity_h3_condition_tests.csv", row.names = FALSE)

## ---- 9.13 Summary table, one row per reported model (supplement Table S11) ---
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

## ---- 9.14 Summary graph ------------------------------------------------------
## Each point is one focal estimate: x = reported model, y = the same estimate
## with condition added. Points on the dashed line were not moved by condition.
## Aim 1 panels are in raw PCQ points; Aims 2 and 3 are standardized.
s09_plot_df <- bind_rows(
  data.frame(panel = "Aim 1: trajectory slopes",
             appraisal = c("Probability", "Cost", "Neutral"),
             reported = h1m1_compare$reported,
             adjusted = h1m1_compare$condition_crossed),
  data.frame(panel = "Aim 1: interval-level steps and contrasts",
             appraisal = c(ifelse(grepl("Probability", h1m2_steps$estimate), "Probability", "Cost"),
                           rep("Neutral", nrow(h1m2_contr))),
             reported = c(h1m2_steps$reported, h1m2_contr$reported),
             adjusted = c(h1m2_steps$condition_crossed, h1m2_contr$condition_crossed)),
  if (!is.null(h2_tic_compare))
    data.frame(panel = "Aim 2: panel model cross-lags",
               appraisal = sub("PCQ-", "", unname(h2_tic_compare$predictor)),
               reported = h2_tic_compare$reported,
               adjusted = h2_tic_compare$condition_tic),
  if (!is.null(h2c_compare))
    data.frame(panel = "Aim 2: four-construct cross-lags",
               appraisal = sub("PCQ-", "", unname(h2c_compare$predictor)),
               reported = h2c_compare$reported,
               adjusted = h2c_compare$condition_tic),
  data.frame(panel = "Aim 2: next-session anxiety (Table 1)",
             appraisal = ifelse(grepl("Probability", hyb_cond_compare$predictor),
                                "Probability", "Cost"),
             reported = hyb_cond_compare$reported,
             adjusted = hyb_cond_compare$condition_crossed),
  data.frame(panel = "Aim 3: time x appraisal (Table 2)",
             appraisal = ifelse(grepl("^L_", h3_cond_compare$mech), "Probability", "Cost"),
             reported = h3_cond_compare$std_beta_rep,
             adjusted = h3_cond_compare$std_beta_cx))
s09_plot_df$appraisal <- factor(s09_plot_df$appraisal, levels = names(PAL_SUMMARY))
s09_plot_df$panel <- factor(s09_plot_df$panel, levels = unique(s09_plot_df$panel))   # Aim order
s09_plot <- ggplot2::ggplot(s09_plot_df,
                            ggplot2::aes(x = reported, y = adjusted, colour = appraisal)) +
  ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                       colour = PAL_SUMMARY[["Neutral"]]) +
  ggplot2::geom_point(size = 2, alpha = 0.8) +
  ggplot2::facet_wrap(~ panel, scales = "free") +
  ggplot2::scale_colour_manual(values = PAL_SUMMARY, name = "Predictor", drop = TRUE,
                               labels = function(x) ifelse(x == "Neutral", "Contrast / difference", x)) +
  ggplot2::labs(title = "Condition sensitivity: focal estimates without and with condition",
                subtitle = "Dashed line = no change. Aim 1 in raw PCQ points; Aims 2 and 3 standardized.",
                x = "Reported model (no condition)",
                y = "Same model with condition") +
  ggplot2::theme_bw()
save_summary(s09_plot, "S09_condition_sensitivity.png", width = 11, height = 7)
rm(s09_plot_df, s09_plot)


cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 9b - condition as a time-invariant covariate and in multiple-group SEM\n")
cat("## supplement S6.2 and S6.4\n")
cat(strrep("#", 78), "\n", sep = "")


## =============================================================================
## SECTION 9b. Condition as a covariate and the multiple-group models (supplement S6.2, S6.4)
## =============================================================================
## What it does : Part 1 asks whether the arms differ in stable level (condition
##                predicting the random intercepts of the four-construct panel
##                model). Part 2 asks whether the arms produce the same amount of
##                latent change (multiple-group longitudinal CFA per construct).
##                Part 3 fits the multiple-group panel model and tests the two
##                focal cross-lags across arms. Part 4 probes the clinical
##                outcomes arm by arm.
## Produces     : csv/s6b_*.csv (supplement S6.2, S6.4), csv/s9_single_arm_detectable.csv
##                (supplement S9), s6b_condition_multigroup.rds.
## Needs        : the data file (this section builds its own parcels);
##                FREE_RI_T1_OWN and ri_t1() (setup); person_means, clinical,
##                build_outcome_long, pred_sd_person (Section 1).
##
## Model building: each model is compared with the LAST ACCEPTED model, never
## with one just rejected; admissibility is checked before any fit index is
## read; a step is retained if admissible AND p >= .05 AND |dCFI| <= .010.
## Nothing this section creates is needed later: its results go to csv/ and the
## .rds file, and step 9b.12 removes its working objects. Note the arm order
## here (ARMS_9B) puts Exposure Only first, unlike CONDS in Section 9.

## ---- 9b.1 Packages, data and constants ---------------------------------------
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tibble); library(purrr); library(tidyr)
  library(lavaan)
})
options(width = 132)

## A fresh copy of the data file, with the arm as a factor
raw_9b <- read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                   show_col_types = FALSE)
ARMS_9B <- c("Exposure Only", "Imagined Supportive Other", "Self-Talk")
raw_9b$cond <- factor(raw_9b$final_condition, levels = ARMS_9B)
NG <- length(ARMS_9B)

## Constructs (B = state anxiety, L = probability, C = cost, P = positive
## affect), their item counts and item-column stems (item, session)
V_9B      <- c("B", "L", "C", "P")
NMFULL_9B <- c(L = "PCQ-Probability", C = "PCQ-Cost",
               B = "State anxiety",   P = "Positive affect")
N_ITEMS_9B <- c(L = 7, C = 7, B = 6, P = 5)
STEM_9B    <- c(L = "pcq_pre_likelihood_%d_p%d",  C = "pcq_pre_consequences_%d_p%d",
                B = "bsam_pre_speech_%d_p%d",     P = "panas_pre_speech_%d_p%d")

## lavaan optimizer limits, and the fit indices read (ML and MLR-scaled)
CTL_9B <- list(iter.max = 30000, eval.max = 60000)
FM  <- c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic")
FMR <- c("chisq.scaled", "df", "cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")
if (!dir.exists("csv")) dir.create("csv")

## ---- 9b.2 Helper functions for this section ----------------------------------
## Print a section heading framed by two rules of "="
hdr <- function(x) cat("\n\n", strrep("=", 100), "\n", x, "\n", strrep("=", 100), "\n", sep = "")

## Admissibility of a lavaan fit -> list(ok, why). Checks convergence, a
## positive-definite latent covariance matrix, no negative latent variance and
## no standardized path above 1.
admiss <- function(f) {
  if (is.null(f) || inherits(f, "try-error")) return(list(ok = FALSE, why = "not fitted"))
  if (!lavInspect(f, "converged")) return(list(ok = FALSE, why = "did not converge"))
  cv  <- lavInspect(f, "cov.lv")
  cvl <- if (is.list(cv)) cv else list(cv)
  ev  <- min(vapply(cvl, function(S) {
    S <- (S + t(S)) / 2
    min(Re(eigen(S, only.values = TRUE)$values))
  }, numeric(1)))
  neg <- any(vapply(cvl, function(S) any(diag(S) < -1e-6), logical(1)))
  ss  <- standardizedSolution(f)
  mx  <- suppressWarnings(max(abs(ss$est.std[ss$op == "~"]), na.rm = TRUE))
  why <- c(if (ev < -1e-6) sprintf("latent cov not PD (min eig %.4f)", ev),
           if (neg) "negative latent variance",
           if (is.finite(mx) && mx > 1.001) sprintf("standardized path %.3f > 1", mx))
  list(ok = length(why) == 0,
       why = if (length(why)) paste(why, collapse = "; ") else "admissible")
}

## TRUE if a lavaan fit exists and converged
ok_fit <- function(f) !is.null(f) && !inherits(f, "try-error") && lavInspect(f, "converged")

## Cross-group parameter label: "a*" = equal across arms;
## "c(a_g1,a_g2,a_g3)*" = free across arms
gl <- function(base, free_across_groups) {
  if (free_across_groups) sprintf("c(%s)*", paste0(base, "_g", seq_len(NG), collapse = ","))
  else paste0(base, "*")
}

## `%||%`: a if not NULL, else b (base R from 4.4; defined for older R)
`%||%` <- function(a, b) if (is.null(a)) b else a

## Run a nested sequence of fits (a named list) with the retention rule above.
## Prints one line per step; returns list(tab = one row per step,
## final = name of the last accepted step, fit = that fit).
run_ladder <- function(fits, est = "MLR", label = "") {
  rows <- list()
  accepted <- NULL
  acc_nm <- NA_character_
  for (nm in names(fits)) {
    f <- fits[[nm]]
    if (!ok_fit(f)) {
      cat(sprintf("  %-40s FAILED TO FIT / DID NOT CONVERGE\n", nm))
      rows[[length(rows) + 1]] <- tibble(model = label, step = nm, verdict = "failed to fit")
      next
    }
    a <- admiss(f)
    m <- fitMeasures(f, if (est == "MLR") FMR else FM)
    chi <- m[[1]]
    cfi <- m[[3]]
    rms <- m[[5]]
    ## the first admissible fit becomes the baseline
    if (is.null(accepted)) {
      if (a$ok) {
        accepted <- f
        acc_nm <- nm
      }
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
    ## later steps: scaled chi-square difference and dCFI against the last accepted fit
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
    if (keep) {
      accepted <- f
      acc_nm <- nm
    }
  }
  list(tab = bind_rows(rows), final = acc_nm, fit = accepted)
}

## Four-construct RI-CLPM syntax (Part 1). with_cond adds condition (cE1, cE2)
## as a predictor of every random intercept with free variance; drop_ri lists
## constructs whose random intercept is fixed to zero.
build_tic <- function(vv = V_9B, with_cond = TRUE, drop_ri = character(0)) {
  s <- c()
  for (v in vv) {
    ## measurement: three parcels per occasion, loadings and intercepts equal over time
    for (t in 1:4)
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    ## the same parcel's residuals covary across occasions
    for (p in 1:3) for (q in combn(1:4, 2, simplify = FALSE))
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
    ## latent means: 0 at Session 1, free at Sessions 2-4
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    ## random intercept and within-person components
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    if (v %in% drop_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    ## the covariate, only on random intercepts that have free variance
    if (with_cond && !(v %in% drop_ri))
      s <- c(s, sprintf("RI%s ~ b%s1*cE1 + b%s2*cE2", v, v, v))
  }
  ## random-intercept covariances and the initial-condition covariances (ri_t1, setup)
  for (q in combn(vv, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1], if (any(q %in% drop_ri)) "0*" else "", q[2]))
  for (a in vv) for (b in vv) s <- c(s, ri_t1(a, b, drop_ri))
  ## lagged paths (labelled k_<outcome><predictor>) and within-wave covariances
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

## Standardized cross-lagged paths of a four-construct fit, tagged with a model name
grab_k <- function(f, tag) {
  ss <- standardizedSolution(f)
  a <- ss[grepl("^k_", ss$label) & ss$op == "~", ]
  a <- a[!duplicated(a$label), ]
  tibble(model = tag, predictor = NMFULL_9B[substr(a$label, 4, 4)],
         outcome = NMFULL_9B[substr(a$label, 3, 3)], beta = a$est.std)
}

## Multiple-group longitudinal CFA syntax for one construct v (Part 2).
## loadings_eq / intercepts_eq: equal across arms; free_int_parcels: parcels
## whose intercept may differ across arms (partial scalar invariance).
## Loadings and intercepts are always equal across occasions.
## means: "free" (Session 1 = 0 in the first arm only), "eqbase" (all arms 0 at
## Session 1), "eqall" (also equal across arms at Sessions 2-4).
build_mg_cfa <- function(v, loadings_eq = TRUE, intercepts_eq = TRUE,
                         free_int_parcels = integer(0), means = "free") {
  s <- c()
  for (t in 1:4) {
    l2 <- gl(sprintf("l%s2", v), !loadings_eq)
    l3 <- gl(sprintf("l%s3", v), !loadings_eq)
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

## Fit build_mg_cfa(v, ...) with arms as groups (MLR, FIML); try-error if it fails
mgcfa <- function(v, ...) try(cfa(build_mg_cfa(v, ...), parcels_9b, group = "cond",
  missing = "fiml", estimator = "MLR", control = CTL_9B), silent = TRUE)

## Multiple-group three-construct RI-CLPM syntax (Part 3). Each *_eq argument
## holds that block equal across arms; focal_free frees only the two focal
## cross-lags (probability -> anxiety, cost -> anxiety) across arms;
## free_int lists parcels with arm-specific intercepts; MG_OWN (set in 9b.6)
## decides whether each random intercept covaries with its own Session 1 component.
build_mg_riclpm <- function(loadings_eq = TRUE, intercepts_eq = TRUE,
                            free_int = list(), means_eq = FALSE, paths_eq = FALSE,
                            focal_free = FALSE, ri_eq = FALSE, rescov_eq = FALSE,
                            drop_ri = character(0)) {
  s <- c()
  for (v in V3_9B) {
    ## measurement, latent means, random intercept, within-person components
    for (t in 1:4) {
      l2 <- gl(sprintf("l%s2", v), !loadings_eq)
      l3 <- gl(sprintf("l%s3", v), !loadings_eq)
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
  ## random-intercept covariances
  for (q in combn(V3_9B, 2, simplify = FALSE))
    s <- c(s, if (any(q %in% drop_ri)) sprintf("RI%s ~~ 0*RI%s", q[1], q[2])
              else sprintf("RI%s ~~ %sRI%s", q[1], gl(sprintf("rc%s%s", q[1], q[2]), !ri_eq), q[2]))
  ## own-construct initial-condition covariances: one per arm, or one common
  ## value when the random-intercept structure is equal across arms (ri_eq)
  for (a in V3_9B) for (b in V3_9B) s <- c(s,
    if (MG_OWN && a == b && !(a %in% drop_ri))
      sprintf("RI%s ~~ %sw%s1", a, gl(sprintf("rw%s", a), !ri_eq), a)
    else sprintf("RI%s ~~ 0*w%s1", a, b))
  ## lagged paths and within-wave covariances
  for (t in 2:4) {
    for (y in V3_9B)
      s <- c(s, paste0("w", y, t, " ~ ",
             paste(sprintf("%sw%s%d", vapply(V3_9B, function(x) {
               is_focal <- (y == "B" && x %in% c("L", "C"))
               gl(sprintf("k_%s%s", y, x), !paths_eq || (focal_free && is_focal))
             }, character(1)), V3_9B, t - 1), collapse = " + ")))
    for (q in combn(V3_9B, 2, simplify = FALSE))
      s <- c(s, sprintf("w%s%d ~~ %sw%s%d", q[1], t,
                        gl(sprintf("wc%s%s", q[1], q[2]), !rescov_eq), q[2], t))
  }
  for (q in combn(V3_9B, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

## Fit build_mg_riclpm(...) with arms as groups (MLR, FIML), carrying FREE_INT
mgri <- function(...) try(sem(build_mg_riclpm(..., free_int = FREE_INT), parcels_9b,
  group = "cond", missing = "fiml", estimator = "MLR", control = CTL_9B), silent = TRUE)

## The seven-step multiple-group RI-CLPM sequence, as a named list of fits
mg_ladder <- function() list(
  "1 measurement form free across arms" = mgri(loadings_eq = FALSE, intercepts_eq = FALSE),
  "2 loadings equal across arms"        = mgri(loadings_eq = TRUE,  intercepts_eq = FALSE),
  "3 parcel intercepts equal"           = mgri(loadings_eq = TRUE,  intercepts_eq = TRUE),
  "4 latent occasion means equal"       = mgri(means_eq = TRUE),
  "5 lagged paths equal"                = mgri(means_eq = TRUE, paths_eq = TRUE),
  "6 random-intercept structure equal"  = mgri(means_eq = TRUE, paths_eq = TRUE, ri_eq = TRUE),
  "7 within-wave covariances equal"     = mgri(means_eq = TRUE, paths_eq = TRUE, ri_eq = TRUE,
                                               rescov_eq = TRUE))

## Long-format data of clinical outcome o at its occasions (H3SET), with
## complete predictors and arm; t1 is the reference occasion
h3_dat <- function(o) {
  dd <- build_outcome_long(o, H3SET[[o]]) |> drop_na(y, all_of(PRED4), final_condition)
  dd$time_f <- relevel(factor(dd$time_f, levels = H3SET[[o]]), ref = "t1")
  dd$final_condition <- factor(dd$final_condition, levels = ARMS_9B)
  dd
}

## Arm-specific time x appraisal interactions (change from baseline) of model m
## for the predictors preds, standardized as in Table 2; label names the model
arm_int <- function(m, preds, label) map_dfr(preds, function(v) {
  et <- emmeans::emtrends(m, ~ time_f | final_condition, var = v)
  s <- as.data.frame(summary(emmeans::contrast(et, "trt.vs.ctrl", ref = 1, adjust = "none"),
                             infer = TRUE))
  tibble(model = label, predictor = v, arm = as.character(s$final_condition),
         occasion = sub(" - .*", "", as.character(s$contrast)),
         std_int = s$estimate * xsd_[[v]] / ysd_, p = s$p.value)
})

## Fear-of-evaluation three-way model with one appraisal's predictors only.
## Returns list(int = arm-specific interactions, tests = arm x time x predictor
## likelihood-ratio tests with BH p).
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

## "min to max" of a vector, two decimals
rng <- function(x) sprintf("%.2f to %.2f", min(x), max(x))

## Self-Talk arm's interactions for model mod and predictor v (from sup_tab)
pick <- function(mod, v) sup_tab$std_int[sup_tab$model == mod & sup_tab$predictor == v &
                                           sup_tab$arm == "Self-Talk"]

cat("Arm sizes:\n")
print(table(raw_9b$cond, useNA = "ifany"))

## ---- 9b.3 Parcels and effect codes ---------------------------------------------
## Parcels built as in the reported models: items ranked by their Session 1
## loading and dealt to three parcels in the order 1, 2, 3, 3, 2, 1.
pmap_9b <- lapply(V_9B, function(v) {
  cols <- sprintf(STEM_9B[v], seq_len(N_ITEMS_9B[v]), 1)
  f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = raw_9b,
           missing = "fiml", std.lv = TRUE)
  ld <- standardizedSolution(f)
  ld <- ld[ld$op == "=~", ]
  split(seq_len(N_ITEMS_9B[v])[order(ld$est.std, decreasing = TRUE)],
        rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS_9B[v]))
})
names(pmap_9b) <- V_9B

## Parcel scores (mean of their items) for each construct, session and parcel,
## then divided by the SD of the Session 1 parcel mean (baseline-SD units)
parcels_9b <- tibble(pid = raw_9b$participant_id, cond = raw_9b$cond)
for (cn in V_9B) for (t in 1:4) for (p in 1:3)
  parcels_9b[[sprintf("%s%d_%d", cn, t, p)]] <-
    rowMeans(raw_9b[, sprintf(STEM_9B[cn], pmap_9b[[cn]][[as.character(p)]], t)], na.rm = FALSE)
for (cn in V_9B) {
  base_sd <- sd(rowMeans(parcels_9b[, sprintf("%s1_%d", cn, 1:3)], na.rm = TRUE), na.rm = TRUE)
  for (t in 1:4) for (p in 1:3)
    parcels_9b[[sprintf("%s%d_%d", cn, t, p)]] <- parcels_9b[[sprintf("%s%d_%d", cn, t, p)]] / base_sd
}

## Effect (deviation) codes: the intercept is the grand mean of the three arms
## and each code is one arm's deviation from it (no arm is a control).
## cE1 = Exposure Only, cE2 = Imagined Supportive Other; Self-Talk is -1 on both.
parcels_9b$cE1 <- ifelse(parcels_9b$cond == ARMS_9B[1], 1,
                         ifelse(parcels_9b$cond == ARMS_9B[3], -1, 0))
parcels_9b$cE2 <- ifelse(parcels_9b$cond == ARMS_9B[2], 1,
                         ifelse(parcels_9b$cond == ARMS_9B[3], -1, 0))

## ---- 9b.4 Part 1: condition as a covariate on the random intercepts -----------
hdr("PART 1  Condition as a time-invariant covariate: do the arms differ in stable level?")

## The four-construct model needs the cost random intercept fixed to zero
## (supplement S7), so cost cannot be regressed on condition here.
DROP4 <- "C"
HAVE_RI <- setdiff(V_9B, DROP4)
fit_nocond <- sem(build_tic(V_9B, FALSE, DROP4), parcels_9b, missing = "fiml", estimator = "ML",
                  control = CTL_9B)
fit_cond   <- sem(build_tic(V_9B, TRUE,  DROP4), parcels_9b, missing = "fiml", estimator = "ML",
                  control = CTL_9B)

## Fit and admissibility of the two models
tic_fits <- list(`without condition` = fit_nocond,
                 `with condition on the random intercepts` = fit_cond)
for (nm in names(tic_fits)) {
  adm_9b <- admiss(tic_fits[[nm]])
  fit_9b <- fitMeasures(tic_fits[[nm]], FM)
  cat(sprintf("\n%-42s chi2(%d) = %.1f  CFI %.3f  RMSEA %.3f  SRMR %.3f  [%s]\n",
              nm, fit_9b[["df"]], fit_9b[["chisq"]], fit_9b[["cfi"]], fit_9b[["rmsea"]],
              fit_9b[["srmr"]], adm_9b$why))
}
cat(sprintf("\n  (PCQ-Cost is excluded from the covariate paths: its random intercept is\n"))
cat(sprintf("   fixed to zero in the four-construct model, per supplement S7.)\n"))

## Condition paths b<construct>1 (cE1) and b<construct>2 (cE2)
cat("\n--- Condition effect codes predicting each random intercept ---\n")
tic_pe <- parameterEstimates(fit_cond, standardized = TRUE)
tic_tab <- tic_pe |>
  filter(grepl("^b[BLCP][12]$", label)) |>
  transmute(construct = NMFULL_9B[substr(label, 2, 2)],
            arm = ifelse(substr(label, 3, 3) == "1", ARMS_9B[1], ARMS_9B[2]),
            b = est, se, z = est / se, p = pvalue, beta = std.all)
print(as.data.frame(tic_tab |> mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)

## Wald tests: all condition paths at once, then one construct at a time
cat("\n--- Omnibus Wald tests ---\n")
con_all <- paste(c(sprintf("b%s1 == 0", HAVE_RI), sprintf("b%s2 == 0", HAVE_RI)), collapse = "\n")
w_all <- lavTestWald(fit_cond, constraints = con_all)
cat(sprintf("  all condition -> random-intercept paths = 0 : chi2(%d) = %.3f, p = %.4f\n",
            w_all$df, w_all$stat, w_all$p.value))
tic_omnibus <- tibble(test = "all condition -> random-intercept paths = 0",
                      chisq = w_all$stat, df = w_all$df, p = w_all$p.value)
for (cn in HAVE_RI) {
  ww <- lavTestWald(fit_cond, constraints = sprintf("b%s1 == 0\nb%s2 == 0", cn, cn))
  cat(sprintf("  %-18s trait level                : chi2(%d) = %6.3f, p = %.4f\n",
              NMFULL_9B[cn], ww$df, ww$stat, ww$p.value))
  tic_omnibus <- bind_rows(tic_omnibus,
    tibble(test = paste("condition ->", NMFULL_9B[cn], "trait level"),
           chisq = ww$stat, df = ww$df, p = ww$p.value))
}
tic_omnibus$p_BH <- p.adjust(tic_omnibus$p, "BH")

## Cross-lagged paths without and with condition
cat("\n--- Do the cross-lagged paths move? ---\n")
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

## ---- 9b.5 Part 2: do all arms produce the same amount of change? --------------
hdr("PART 2  Multiple-group latent means: do the arms produce the same amount of change?")

## One multiple-group longitudinal CFA sequence per construct. Session 1 is the
## reference occasion, so the Session 2-4 latent means are change from Session 1
## on a metric common to the arms (Falkenstrom, 2024). Steps: 1 form free,
## 2 loadings equal, 3 parcel intercepts equal (one freed if full equality is
## rejected), 4 arms equal at Session 1, 5 arms equal at every occasion.
## Collected per construct: the ladder (mg_all), the latent means of the
## step-3 model (mg_means) and the parcel freed, if any (mg_partial).
mg_all <- list()
mg_means <- list()
mg_partial <- list()
for (cn in V_9B) {
  cat(sprintf("\n\n---- %s ----\n", NMFULL_9B[cn]))

  f_form <- mgcfa(cn, loadings_eq = FALSE, intercepts_eq = FALSE, means = "free")
  f_load <- mgcfa(cn, loadings_eq = TRUE,  intercepts_eq = FALSE, means = "free")
  f_int  <- mgcfa(cn, loadings_eq = TRUE,  intercepts_eq = TRUE,  means = "free")

  ## If equal intercepts across arms is rejected (p < .05), free the one parcel
  ## intercept whose release fits best, and use that as the anchor model
  free_par <- integer(0)
  if (ok_fit(f_load) && ok_fit(f_int)) {
    lr_test <- try(lavTestLRT(f_load, f_int, method = "satorra.bentler.2010"), silent = TRUE)
    if (!inherits(lr_test, "try-error") && !is.na(lr_test$`Pr(>Chisq)`[2]) &&
        lr_test$`Pr(>Chisq)`[2] < .05) {
      cand_parcels <- map_dfr(1:3, function(p) {
        fp <- mgcfa(cn, loadings_eq = TRUE, intercepts_eq = TRUE,
                    free_int_parcels = p, means = "free")
        if (!ok_fit(fp)) return(tibble(parcel = p, p_vs_loadings = NA_real_))
        l2 <- try(lavTestLRT(f_load, fp, method = "satorra.bentler.2010"), silent = TRUE)
        tibble(parcel = p,
               p_vs_loadings = if (inherits(l2, "try-error")) NA_real_ else l2$`Pr(>Chisq)`[2])
      })
      cat("  full scalar invariance across arms rejected; freeing one parcel intercept:\n")
      print(as.data.frame(cand_parcels |> mutate(across(where(is.numeric), ~round(., 4)))),
            row.names = FALSE)
      ## the parcel with the largest p against the loadings model (failed fits count as -1)
      best_parcel <- cand_parcels$parcel[which.max(replace(cand_parcels$p_vs_loadings,
                                                           is.na(cand_parcels$p_vs_loadings), -1))]
      free_par <- best_parcel
      cat(sprintf("  -> parcel %d intercept freed across arms (partial scalar invariance)\n", best_parcel))
      rm(cand_parcels, best_parcel)
    }
  }
  mg_partial[[cn]] <- tibble(construct = NMFULL_9B[cn],
                            freed_parcel = if (length(free_par)) free_par else NA_integer_)

  ## The five-step sequence, run with the retention rule
  fits <- list(
    "1 measurement form free across arms" = f_form,
    "2 loadings equal across arms"        = f_load,
    "3 parcel intercepts equal"           = if (length(free_par))
        mgcfa(cn, loadings_eq = TRUE, intercepts_eq = TRUE,
              free_int_parcels = free_par, means = "free") else f_int,
    "4 arms equal at Session 1"           = mgcfa(cn, loadings_eq = TRUE, intercepts_eq = TRUE,
        free_int_parcels = free_par, means = "eqbase"),
    "5 arms equal at every occasion"      = mgcfa(cn, loadings_eq = TRUE, intercepts_eq = TRUE,
        free_int_parcels = free_par, means = "eqall"))
  if (length(free_par))
    names(fits)[3] <- sprintf("3 parcel intercepts equal (parcel %d freed)", free_par)
  L <- run_ladder(fits, "MLR", NMFULL_9B[cn])
  mg_all[[cn]] <- L$tab

  ## Arm-specific latent means of the step-3 (anchor) model. lavaan numbers the
  ## groups in order of first appearance in the data, so arm names come from the fit.
  f_anchor <- fits[[3]]
  if (ok_fit(f_anchor)) {
    mm <- parameterEstimates(f_anchor) |>
      filter(op == "~1", grepl(sprintf("^F%s[1-4]$", cn), lhs)) |>
      transmute(construct = NMFULL_9B[cn], arm = lavInspect(f_anchor, "group.label")[group],
                occasion = as.integer(substr(lhs, 3, 3)), latent_mean = est, se)
    mg_means[[cn]] <- mm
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

## Focal test = step 5 against the last accepted step, BH-adjusted over constructs
cat("\n\n--- FOCAL TEST: do the arms produce the same amount of change? ---\n")
focal <- mg_table |>
  filter(grepl("^5 ", step)) |>
  transmute(construct = model, d_chisq = round(d_chisq, 2), d_df, p = round(p, 4),
            d_cfi = round(d_cfi, 3))
focal$p_BH <- round(p.adjust(focal$p, "BH"), 4)
focal$verdict <- ifelse(focal$p_BH >= .05, "no arm difference in amount of change",
                                           "ARMS DIFFER in amount of change")
print(as.data.frame(focal), row.names = FALSE)
write.csv(focal, "csv/s6b_mg_focal_change_test.csv", row.names = FALSE)

## Randomization check = step 4 (arms equal at Session 1 on the latent metric)
cat("\n--- Randomization check: were the arms equal at Session 1 on the latent metric? ---\n")
base_chk <- mg_table |>
  filter(grepl("^4 ", step)) |>
  transmute(construct = model, d_chisq = round(d_chisq, 2), d_df, p = round(p, 4))
base_chk$p_BH <- round(p.adjust(base_chk$p, "BH"), 4)
print(as.data.frame(base_chk), row.names = FALSE)
write.csv(base_chk, "csv/s6b_mg_baseline_check.csv", row.names = FALSE)

## ---- 9b.6 Part 3: multiple-group RI-CLPM, the seven-step sequence -------------
hdr("PART 3  Multiple-group RI-CLPM: do the panel model's assumptions hold across arms?")

## Three constructs, as in the main-text model. Positive affect would need a
## fixed random intercept even in one group (S7) and is not viable at about
## 117 participants per arm.
V3_9B <- c("B", "L", "C")

## Carry over the parcel intercepts that Part 2 freed across arms
FREE_INT <- list()
for (cn in V3_9B) {
  fp <- bind_rows(mg_partial)$freed_parcel[match(NMFULL_9B[cn], bind_rows(mg_partial)$construct)]
  if (!is.na(fp)) FREE_INT[[cn]] <- fp
}
if (length(FREE_INT))
  cat("Partial scalar invariance carried over from Part 2:\n  ",
      paste(sprintf("%s parcel %d", NMFULL_9B[names(FREE_INT)], unlist(FREE_INT)),
            collapse = "; "), "\n", sep = "")

cat("\n--- Ladder (MLR, Satorra-Bentler scaled differences) ---\n")
## The targeted test (9b.7) needs step 6 to be admissible. If freeing the
## own-construct initial-condition covariances makes step 6 inadmissible at
## this sample size, the sequence is refitted with the conventional
## specification (all fixed at 0), and the run says so.
MG_OWN <- FREE_RI_T1_OWN
MGF <- mg_ladder()
if (MG_OWN && !(ok_fit(MGF[[6]]) && admiss(MGF[[6]])$ok)) {
  cat(sprintf(paste0("  Now, with the own-construct initial-condition covariances free, model 6 is\n",
                     "  inadmissible [%s].\n",
                     "  The multiple-group model therefore keeps the conventional specification.\n"),
              if (ok_fit(MGF[[6]])) admiss(MGF[[6]])$why else "did not converge"))
  MG_OWN <- FALSE
  MGF <- mg_ladder()
}
cat(sprintf("  initial-condition specification of the multiple-group model: %s\n",
            if (MG_OWN) "own-construct covariances free" else "conventional (all fixed at 0)"))
LMG <- run_ladder(MGF, "MLR", "multiple-group RI-CLPM")
write.csv(LMG$tab, "csv/s6b_mg_riclpm_ladder.csv", row.names = FALSE)
cat(sprintf("\nSelected: %s\n", LMG$final))

## ---- 9b.7 Part 3: are the two focal cross-lags the same in every arm? ---------
## Freeing all lagged paths across three arms of about 117 is not supportable.
## The narrower question: are probability -> anxiety and cost -> anxiety the
## same in every arm? The baseline is step 6 (random-intercept structure equal),
## the first admissible model; the comparison model frees only those two paths
## across arms (4 extra parameters).
cat("\n--- TARGETED: everything equal across arms EXCEPT the two focal cross-lags ---\n")
f_eq    <- MGF[["6 random-intercept structure equal"]]
f_focal <- mgri(means_eq = TRUE, paths_eq = TRUE, ri_eq = TRUE, focal_free = TRUE)
cat(sprintf("  baseline for this test: '6 random-intercept structure equal' [%s]\n",
            admiss(f_eq)$why))
foc <- NULL
if (ok_fit(f_eq) && ok_fit(f_focal)) {
  adm_9b <- admiss(f_focal)
  fit_9b <- fitMeasures(f_focal, FMR)
  cat(sprintf("  focal-free model: chi2(%d)=%.1f CFI %.3f RMSEA %.3f [%s]\n",
              fit_9b[["df"]], fit_9b[["chisq.scaled"]], fit_9b[["cfi.scaled"]],
              fit_9b[["rmsea.scaled"]], adm_9b$why))
  lr_test <- try(lavTestLRT(f_eq, f_focal, method = "satorra.bentler.2010"), silent = TRUE)
  if (!inherits(lr_test, "try-error"))
    cat(sprintf("  do the two focal cross-lags differ across arms? scaled chi2(%d) = %.2f, p = %.4f\n",
                abs(lr_test$`Df diff`[2]), abs(lr_test$`Chisq diff`[2]), lr_test$`Pr(>Chisq)`[2]))
  ## Arm-specific standardized focal paths (group numbers follow lavaan's order)
  ss_focal <- standardizedSolution(f_focal)
  foc <- ss_focal |>
    filter(op == "~", grepl("^k_B[LC]_g[123]$", label)) |>
    transmute(path = ifelse(grepl("k_BL", label), "Probability -> next anxiety",
                                                  "Cost -> next anxiety"),
              arm = lavInspect(f_focal, "group.label")[as.integer(sub(".*_g", "", label))],
              beta = est.std, se, ci_lo = ci.lower, ci_hi = ci.upper, p = pvalue) |>
    distinct(path, arm, .keep_all = TRUE)
  cat("\n  focal cross-lags, estimated separately in each arm:\n")
  print(as.data.frame(foc |> mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
  write.csv(foc, "csv/s6b_mg_focal_crosslags_by_arm.csv", row.names = FALSE)
  ## Two-df Wald test that each focal path is equal across the three arms
  for (pth in c("k_BL", "k_BC")) {
    wf <- try(lavTestWald(f_focal, constraints =
      sprintf("%s_g1 == %s_g2\n%s_g2 == %s_g3", pth, pth, pth, pth)), silent = TRUE)
    if (!inherits(wf, "try-error"))
      cat(sprintf("  %s equal across arms: Wald chi2(%d) = %.3f, p = %.4f\n",
                  ifelse(pth == "k_BL", "probability -> anxiety", "cost -> anxiety      "),
                  wf$df, wf$stat, wf$p.value))
  }
  rm(pth, wf)
} else {
  cat("  targeted model could not be fitted.\n")
}

## ---- 9b.8 Part 4: does condition moderate the appraisal-outcome associations? -
hdr("PART 4  Clinical outcomes: exact adjusted moderation p values, and cost by arm")

## (a) condition x appraisal, and the three-way time x condition x appraisal
## that matches the estimand of main-text Table 2, BH-adjusted over the four
## outcomes; (b) the arm-specific slopes, so what supplement S6.4 says about
## single arms rests on estimates rather than on an omnibus test.
suppressPackageStartupMessages({library(lme4); library(lmerTest); library(broom.mixed)})
ctl4 <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
cat("Using person_means / clinical / build_outcome_long from Section 1.\n")

## Predictors, occasions per outcome, and the reported model's right-hand side.
## Standardization as in Table 2: predictor SD over participants
## (pred_sd_person, Section 1), outcome SD over the analysis frame.
PRED4 <- c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean")
H3SET <- list(bfoes = c("t1","t4","t5","t6","t7"), psas = c("t1","t4","t5","t6","t7"),
              lsas  = c("t1","t4","t5","t7"),      oasis = c("t1","t4","t5","t7"))
base_rhs <- paste0("y ~ time_f * (", paste(PRED4, collapse = " + "), ")")

## 4a. Condition x appraisal: model with time x condition (m0) vs + condition x each predictor (m1)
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

## 4b. Three-way: m0 vs the full time x condition x appraisal model (m3). This
## is the test that matches the reported estimand (time x appraisal).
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

## ---- 9b.9 Part 4: arm-specific slopes and single-arm precision -----------------
## 4c. Each arm's own time x appraisal interaction at the outcome's last
## occasion, read from the three-way model with each arm in turn as the
## reference level. Loop: outcome x arm x predictor.
arm_slopes <- map_dfr(names(H3SET), function(o) {
  dd <- h3_dat(o)
  last_t <- tail(H3SET[[o]], 1)
  map_dfr(ARMS_9B, function(g) {
    dd$final_condition <- relevel(factor(dd$final_condition, levels = ARMS_9B), ref = g)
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
arm_slopes <- arm_slopes |>
  group_by(predictor) |>
  mutate(p_BH = p.adjust(p, "BH")) |>
  ungroup()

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

## 4c2. Smallest standardized interaction detectable within one arm at
## alpha = .05 with 80% power = 2.80 standard errors (supplement S9; the full
## sample's value is 0.23). The SE is standardized with the same factor as std_beta.
arm_detect <- arm_slopes |>
  mutate(se_std = se * abs(std_beta / b), detectable = 2.80 * se_std,
         appraisal = ifelse(grepl("^L_", predictor), "probability", "cost"))
arm_detect_sum <- arm_detect |>
  group_by(outcome, appraisal) |>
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

## ---- 9b.10 Part 4: where is the three-way effect, relative to the feedback? ----
## 4d. Written feedback plus a booster exposure came at t6. The three-way test
## is refitted on all occasions, on the pre-feedback occasions (t1, t4, t5),
## and on baseline plus the post-feedback occasions (t1, t6, t7).
loc3 <- map_dfr(c("bfoes", "psas"), function(o) {
  map_dfr(list(list(tp = H3SET[[o]],          lab = "all occasions"),
               list(tp = c("t1","t4","t5"),   lab = "pre-feedback only"),
               list(tp = c("t1","t6","t7"),   lab = "baseline + post-feedback")),
    function(s) {
      dd <- build_outcome_long(o, s$tp) |> drop_na(y, all_of(PRED4), final_condition)
      dd$time_f <- relevel(factor(dd$time_f, levels = s$tp), ref = "t1")
      dd$final_condition <- factor(dd$final_condition, levels = ARMS_9B)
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

## ---- 9b.11 Part 4: probing the fear-of-evaluation three-way --------------------
## 4e. (i) which predictor carries the omnibus; (ii) arm-specific slopes at each
## occasion (association with the level, baseline included); (iii) the ordinary
## Aim 3 model fitted within each arm, and predictor range by arm; (iv) whether
## the cost reversal is a suppression effect.
## Data: BFOES at its five occasions; ysd_ and xsd_ are the Table 2 outcome and
## predictor SDs, so arm-specific estimates are on the pooled scale.
probe_out <- "bfoes"
pd_ <- build_outcome_long(probe_out, H3SET[[probe_out]]) |>
  drop_na(y, all_of(PRED4), final_condition)
pd_$time_f <- relevel(factor(pd_$time_f, levels = H3SET[[probe_out]]), ref = "t1")
pd_$final_condition <- factor(pd_$final_condition, levels = ARMS_9B)
ysd_ <- sd(pd_$y, na.rm = TRUE)
xsd_ <- pred_sd_person[PRED4]
m3_ <- lmer(as.formula(paste0("y ~ time_f*final_condition*(", paste(PRED4, collapse = "+"),
            ") + (1|participant_id)")), pd_, REML = FALSE, control = ctl4)

## (i) drop one predictor's three-way terms at a time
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

## (ii) arm x occasion slopes (armslope) and pairwise arm contrasts (armctr)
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
for (pv in PRED4) {
  cat(sprintf("\n  %s\n", pv))
  print(as.data.frame(armslope |> filter(predictor == pv) |> select(arm, occasion, std_b) |>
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

## (iii) the ordinary Aim 3 model within each arm, standardized by the pooled SDs
cat("\n--- (iii) Does it survive OUTSIDE the three-way model? ---\n")
cat("    Ordinary Aim 3 model refitted separately within each arm (standardized\n")
cat("    as in Table 2, by the pooled SDs, so the arms are on one scale).\n")
sep_arm <- map_dfr(ARMS_9B, function(g) {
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
for (pv in PRED4) {
  cat(sprintf("\n  %s\n", pv))
  print(as.data.frame(sep_arm |> filter(predictor == pv) |> select(arm, occasion, std_b) |>
    pivot_wider(names_from = occasion, values_from = std_b) |>
    mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
}
cat("\n  Predictor SD by arm (a restricted range in one arm would attenuate its slope):\n")
print(as.data.frame(pd_ |> distinct(participant_id, .keep_all = TRUE) |>
  group_by(final_condition) |>
  summarise(n = n(), across(all_of(PRED4), ~round(sd(., na.rm = TRUE), 2)))), row.names = FALSE)

## (iv) Suppression (Conger, 1974): a weaker predictor entered with a correlated,
## stronger one can take the opposite sign. The three-way model is refitted with
## each appraisal alone (as in Section 18), and the overlap of the two appraisals
## is shown by arm. Compared: each arm's time x appraisal interaction (change
## from baseline, the quantity of Table 2). Supplement S6.4.
cat("\n--- (iv) Is the cost reversal a suppression effect? ---\n")
sup_cor <- pd_ |>
  distinct(participant_id, .keep_all = TRUE) |>
  group_by(final_condition) |>
  summarise(n = n(), r_in = cor(L_in_mean, C_in_mean), r_ax = cor(L_ax_mean, C_ax_mean),
            .groups = "drop")
cat("  Correlation of person-level probability and cost change, by arm\n")
cat("  (r_in in-session, r_ax across-session):\n")
print(as.data.frame(sup_cor |> mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)
sup_cost <- one_appraisal(c("C_in_mean", "C_ax_mean"), "cost alone")
sup_prob <- one_appraisal(c("L_in_mean", "L_ax_mean"), "probability alone")
sup_tab <- bind_rows(arm_int(m3_, PRED4, "both appraisals"), sup_cost$int, sup_prob$int)
cat("\n  Arm-specific time x appraisal interactions (standardized; change from\n")
cat("  baseline), both appraisals entered vs each alone:\n")
for (pv in PRED4) {
  cat(sprintf("\n  %s\n", pv))
  print(as.data.frame(sup_tab |> filter(predictor == pv) |> select(model, arm, occasion, std_int) |>
    pivot_wider(names_from = occasion, values_from = std_int) |> arrange(arm, model) |>
    mutate(across(where(is.numeric), ~round(., 3)))), row.names = FALSE)
}
sup_tests <- bind_rows(sup_cost$tests, sup_prob$tests)
cat("\n  Arm x time x predictor, each appraisal alone (BH within model; with both\n")
cat("  appraisals entered, see (i)):\n")
print(as.data.frame(sup_tests |> mutate(across(where(is.numeric), ~round(., 4)))), row.names = FALSE)
ca <- sup_tab |> filter(model == "cost alone")
cat(sprintf("\n  Cost alone: %d of %d arm x occasion interactions negative (range %s).\n",
            sum(ca$std_int < 0), nrow(ca), rng(ca$std_int)))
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

## Save the main fits and tables of this section
saveRDS(list(tic = fit_cond, tic_nocond = fit_nocond,
             mg_cfa_table = mg_table, mg_means = mg_mean_tab,
             mg_partial = bind_rows(mg_partial), mg_riclpm = MGF,
             mg_riclpm_ladder = LMG$tab, focal = f_focal),
        "s6b_condition_multigroup.rds")
cat("\n\nWrote csv/s6b_*.csv and s6b_condition_multigroup.rds\n")

## ---- 9b.12 Summary graph ---------------------------------------------------------
## The two focal cross-lags (probability -> next-session anxiety, cost ->
## next-session anxiety) estimated separately in each arm, with 95% CIs, from
## the multiple-group panel model of 9b.7. Overlapping intervals = similar paths.
if (!is.null(foc)) {
  s9b_plot_df <- foc
  s9b_plot_df$appraisal <- ifelse(grepl("^Probability", foc$path), "Probability", "Cost")
  s9b_plot_df$appraisal <- factor(s9b_plot_df$appraisal, levels = c("Probability", "Cost"))
  ## Arm labels as in the manuscript (the data file keeps the trial's working labels)
  s9b_plot_df$arm <- factor(s9b_plot_df$arm,
                            levels = c("Exposure Only", "Self-Talk", "Imagined Supportive Other"),
                            labels = c("Exposure only", "Exposure with self-imagery",
                                       "Exposure with other-imagery"))
  s9b_plot <- ggplot2::ggplot(s9b_plot_df,
                              ggplot2::aes(x = arm, y = beta, colour = appraisal)) +
    ggplot2::geom_hline(yintercept = 0, colour = PAL_SUMMARY[["Neutral"]]) +
    ggplot2::geom_pointrange(ggplot2::aes(ymin = ci_lo, ymax = ci_hi),
                             position = ggplot2::position_dodge(width = 0.4)) +
    ggplot2::scale_colour_manual(values = PAL_SUMMARY,
                                 name = "Predictor of next-session state anxiety") +
    ggplot2::labs(title = "Multiple-group panel model: focal cross-lagged paths by arm",
                  subtitle = "Each arm estimated separately; everything else held equal across arms",
                  x = NULL, y = "Standardized cross-lagged path (95% CI)") +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "bottom")
  save_summary(s9b_plot, "S09b_condition_multigroup.png")
  rm(s9b_plot_df, s9b_plot)
}

## Remove this section's working objects (its results are in csv/ and the .rds file)
rm(raw_9b, ARMS_9B, NG, V_9B, NMFULL_9B, N_ITEMS_9B, STEM_9B, CTL_9B, FM, FMR,
   hdr, admiss, ok_fit, gl, `%||%`, run_ladder, build_tic, grab_k, build_mg_cfa, mgcfa,
   build_mg_riclpm, mgri, mg_ladder, h3_dat, arm_int, one_appraisal, rng, pick,
   pmap_9b, parcels_9b, DROP4, HAVE_RI, fit_nocond, fit_cond, tic_fits, tic_pe, tic_tab,
   con_all, w_all, tic_omnibus, ww, k_wide,
   mg_all, mg_means, mg_partial, f_form, f_load, f_int, free_par, fits, L, f_anchor, mm,
   mg_table, mg_mean_tab, focal, base_chk,
   V3_9B, FREE_INT, MG_OWN, MGF, LMG, f_eq, f_focal, foc,
   ctl4, H3SET, base_rhs, full_rhs, cond_moderation, cond_moderation3,
   arm_slopes, cost_rows, prob_rows, arm_detect, arm_detect_sum, loc3,
   probe_out, pd_, ysd_, xsd_, m3_, per_pred, armslope, armctr, sep_arm,
   sup_cor, sup_cost, sup_prob, sup_tab, sup_tests, ca, nm, fp, pv, cn, base_sd, adm_9b, fit_9b)
rm(list = intersect(c("lr_test", "ss_focal"), ls()))   # exist only if those fits succeeded


## =============================================================================
## SECTION 10. Latent (disattenuated) version of the Aim 2 nested model (supplement S10)
## =============================================================================
## What it does : Refits the model of next-session pre-speech state anxiety with
##                each predictor as a single-indicator latent variable whose error
##                variance is fixed from its reliability, and compares the
##                coefficients with the observed-score fit.
## Produces     : console tables (supplement S10); h2_nested_latent.rds;
##                figures/summary/S10_latent_nested_model.png
## Needs        : data file only
##
## Reliability of a change score d = x2 - x1 with equally reliable components:
##     rel(d) = 1 - 2(1 - omega) * s^2 / var(d)
## where omega is the scale reliability (OMEGA below), s^2 the mean variance of
## the two scores and var(d) the observed variance of the difference. Levels use
## omega directly.

## Printed section heading (appears in the console output)
cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 10 - latent (disattenuated) version of the nested model\n")
cat("## supplement S10\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 10.1 Packages and data -------------------------------------------------
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lavaan)
})
options(width = 108)   # console width for the printed tables

raw <- read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                show_col_types = FALSE)

## Helper: the column whose name is sprintf(stem, s), e.g. session s of a scale
g <- function(stem, s) raw[[sprintf(stem, s)]]

## One row per participant x transition (Session s to Session s + 1, s = 1-3).
## entry = pre-speech level at Session s, post = post-speech level at Session s,
## next = pre-speech level at Session s + 1, y = next-session state anxiety.
## State anxiety (BSAM) is multiplied by 6 to put it on its total-score metric.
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
  mutate(in_L = post_L - entry_L,      # in-session change, probability
         in_C = post_C - entry_C,      # in-session change, cost
         ax_L = next_L - post_L,       # across-session change, probability
         ax_C = next_C - post_C)       # across-session change, cost

## ---- 10.2 Reliability of each predictor --------------------------------------
OMEGA <- c(L = .96, C = .96, B = .91)     # scale reliabilities used throughout

## Helper: reliability of the difference x2 - x1 of two measurements of the same
## scale with reliability omega (formula in the banner); floored at zero
rel_diff <- function(x1, x2, omega) {
  s2 <- mean(c(var(x1, na.rm = TRUE), var(x2, na.rm = TRUE)))
  vd <- var(x2 - x1, na.rm = TRUE)
  max(0, 1 - (2 * (1 - omega) * s2) / vd)
}

## Change scores get rel_diff(); pre-speech levels get omega itself
rel <- c(
  in_L = rel_diff(trans$entry_L, trans$post_L, OMEGA["L"]),
  in_C = rel_diff(trans$entry_C, trans$post_C, OMEGA["C"]),
  ax_L = rel_diff(trans$post_L,  trans$next_L, OMEGA["L"]),
  ax_C = rel_diff(trans$post_C,  trans$next_C, OMEGA["C"]),
  entry_L = OMEGA[["L"]],
  entry_C = OMEGA[["C"]],
  entry_B = OMEGA[["B"]])
cat("Reliabilities used to fix residual variances:\n")
print(round(rel, 3))

## ---- 10.3 Analysis frame --------------------------------------------------------
## Every predictor and the outcome are z-scored, so each predictor has variance 1
## and its error variance is simply 1 - reliability.
PR <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
d <- trans |>
  mutate(across(all_of(PR), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(PR))
d$y <- as.numeric(scale(d$y))
cat(sprintf("\nN rows = %d (transitions), participants = %d\n",
            nrow(d), n_distinct(d$pid)))

## ---- 10.4 Fit the observed-score and the latent model -------------------------------
## Helper: lavaan syntax for the model. latent = FALSE regresses y on the observed
## z-scores; latent = TRUE wraps each predictor in a single-indicator factor f<name>
## whose indicator residual variance is fixed at 1 - reliability. Predictors covary freely.
s10_build_syntax <- function(latent) {
  s <- c()
  if (latent) {
    for (p in PR) {
      s <- c(s, sprintf("f%s =~ 1*%s", p, p),
                sprintf("%s ~~ %.6f*%s", p, 1 - rel[[p]], p))
    }
  }
  rhs <- if (latent) paste0("f", PR) else PR
  s <- c(s, paste("y ~", paste(sprintf("b_%s*%s", PR, rhs), collapse = " + ")))
  for (i in seq_along(rhs)) {
    for (j in seq_along(rhs)) {
      if (i < j) s <- c(s, sprintf("%s ~~ %s", rhs[i], rhs[j]))
    }
  }
  paste(s, collapse = "\n")
}

## Single-level fits (clustering is ignored), FIML, robust ML
fit_o <- sem(s10_build_syntax(FALSE), data = d, missing = "fiml", estimator = "MLR")
fit_l <- sem(s10_build_syntax(TRUE),  data = d, missing = "fiml", estimator = "MLR")

## ---- 10.5 Standardized coefficients of both models -----------------------------
## Helper: print the standardized regression coefficients (labels b_*) of fit f
## under heading lab; returns those rows of standardizedSolution() invisibly
s10_print_betas <- function(f, lab) {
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
ko <- s10_print_betas(fit_o, "OBSERVED-SCORE (single level, ignores clustering)")
kl <- s10_print_betas(fit_l, "LATENT, residual variances fixed from reliability")

## Side by side: how much each standardized coefficient moves after disattenuation
cat("\n---- Change in each coefficient after disattenuation ----\n")
cmp <- data.frame(predictor = sub("^b_", "", ko$label),
                  observed = round(ko$est.std, 3),
                  latent = round(kl$est.std[match(ko$label, kl$label)], 3))
cmp$change <- round(cmp$latent - cmp$observed, 3)
print(cmp, row.names = FALSE)

## ---- 10.6 Probability versus cost (Wald tests) -----------------------------------
## In each model, test b(probability) = b(cost) for in-session change,
## across-session change and pre-speech level
cat("\n---- Probability versus cost, tested in each model ----\n")
s10_models <- list(observed = fit_o, latent = fit_l)
s10_pairs <- list(c("b_in_L", "b_in_C", "in-session"),
                  c("b_ax_L", "b_ax_C", "across-session"),
                  c("b_entry_L", "b_entry_C", "pre-speech level"))
for (s10_m in names(s10_models)) {
  for (s10_pr in s10_pairs) {
    s10_w <- try(lavTestWald(s10_models[[s10_m]],
                             constraints = paste0(s10_pr[1], " == ", s10_pr[2])),
                 silent = TRUE)
    if (!inherits(s10_w, "try-error"))
      cat(sprintf("  %-8s %-18s chi2(%d) = %6.3f, p = %.4f\n",
                  s10_m, s10_pr[3], s10_w$df, s10_w$stat, s10_w$p.value))
  }
}

saveRDS(list(observed = fit_o, latent = fit_l, rel = rel), "h2_nested_latent.rds")
cat("\nSaved h2_nested_latent.rds\n")

## ---- 10.7 Summary graph -----------------------------------------------------------
## Standardized coefficients (95% CI) for next-session state anxiety, observed-score
## model beside the disattenuated (latent) model; colour marks the construct.
s10_labels <- c(b_entry_B = "State anxiety, pre-speech level",
                b_in_L    = "Probability, in-session change",
                b_in_C    = "Cost, in-session change",
                b_ax_L    = "Probability, across-session change",
                b_ax_C    = "Cost, across-session change",
                b_entry_L = "Probability, pre-speech level",
                b_entry_C = "Cost, pre-speech level")
s10_plot_df <- rbind(
  data.frame(model = "Observed scores", label = ko$label, beta = ko$est.std,
             lo = ko$ci.lower, hi = ko$ci.upper),
  data.frame(model = "Latent (disattenuated)", label = kl$label, beta = kl$est.std,
             lo = kl$ci.lower, hi = kl$ci.upper))
s10_plot_df$predictor <- factor(s10_labels[s10_plot_df$label], levels = rev(s10_labels))
s10_plot_df$construct <- ifelse(grepl("_L$", s10_plot_df$label), "Probability",
                                ifelse(grepl("_C$", s10_plot_df$label), "Cost",
                                       "State anxiety"))
s10_plot_df$model <- factor(s10_plot_df$model,
                            levels = c("Observed scores", "Latent (disattenuated)"))
s10_plot <- ggplot(s10_plot_df, aes(x = predictor, y = beta, ymin = lo, ymax = hi,
                                    colour = construct, shape = model)) +
  geom_hline(yintercept = 0, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
  geom_pointrange(position = position_dodge(width = 0.6)) +
  coord_flip() +
  scale_colour_manual(values = PAL_SUMMARY) +
  scale_shape_manual(values = c(16, 17)) +
  labs(title = "Section 10: observed versus disattenuated predictors",
       subtitle = "Outcome: next-session pre-speech state anxiety (transitions pooled)",
       x = NULL, y = "Standardized coefficient (95% CI)",
       colour = "Construct", shape = "Model") +
  theme_minimal(base_size = 11)
save_summary(s10_plot, "S10_latent_nested_model.png")
rm(s10_labels, s10_plot_df, s10_plot, s10_models, s10_pairs, s10_m, s10_pr, s10_w)


## =============================================================================
## SECTION 11. Achieved precision, coefficient comparison and general dominance
##             (supplement S9, S10, Table S12)
## =============================================================================
## What it does : (A) minimum detectable effects for each model family; (B) which
##                appraisal's change predicts next-session state anxiety more
##                strongly (Wald contrasts) and (B2) general dominance of the four
##                change predictors; (C, D) a within/between split and a latent
##                feasibility check, both superseded by Section 13 Part 4 and
##                Section 10 but still printed.
## Produces     : A in supplement S9; B and B2 in supplement S10 (B2 in the note
##                to Table S12); csv/h2_likelihood_vs_cost_pooled.csv;
##                v43_precision_and_nested.rds;
##                figures/summary/S11_general_dominance.png
## Needs        : sem_h2_primary_v43.rds (Section 5);
##                csv/h1_model2_interval_subscale_contrasts.csv and
##                csv/table2_h3_primary_outcomes.csv (Section 1); data file

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 11 - achieved precision, coefficient comparison and dominance\n")
cat("## Data Analytic Approach precision sentence; supplement S9 and S10\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 11.1 Packages and helper functions for this section --------------------------
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lme4)
  library(lmerTest)
  library(lavaan)
})
options(width = 110)

## Helper: print heading s between two rules of '='
sep <- function(s) cat("\n\n", strrep("=", 88), "\n", s, "\n", strrep("=", 88), "\n", sep = "")

## Helper: minimum detectable effect for a standard error se,
## 80% power, two-tailed alpha = .05: (z_.975 + z_.80) x SE = 2.802 x SE
MDE <- function(se) 2.802 * se

## ---- 11.2 A. Achieved precision: minimum detectable effects ----------------------
sep("A. ACHIEVED PRECISION: MINIMUM DETECTABLE EFFECT (80% POWER)")
cat("MDE = (z_.975 + z_.80) x SE = 2.80 x SE. Derived from the same standard\n")
cat("errors that produced the reported p values, so it cannot contradict them.\n")

## Aim 2 panel model (Section 5): cross-lags of the transition-specific fit
P <- readRDS("sem_h2_primary_v43.rds")
bb <- P$blockB
cl <- bb[bb$type == "cross-lag", ]
cat(sprintf("\nAim 2 freed RI-CLPM, cross-lags: median SE = %.3f -> MDE |beta| = %.2f\n",
            median(cl$se), MDE(median(cl$se))))
cat(sprintf("  (range of SEs %.3f to %.3f -> MDE %.2f to %.2f)\n",
            min(cl$se), max(cl$se), MDE(min(cl$se)), MDE(max(cl$se))))

## ... and of the pooled fit (paths equal across transitions)
kp <- P$pooled
kpc <- kp[kp$type == "cross-lag", ]
cat(sprintf("H2 pooled RI-CLPM, cross-lags: median SE = %.3f -> MDE |beta| = %.2f\n",
            median(kpc$se), MDE(median(kpc$se))))
cat("  Freeing the paths costs precision: each estimate uses one transition.\n")

## ... and of the conventional specification, when Section 5 saved it.
## Pooled paths carry labels kALL_<outcome><predictor>; cross-lags have
## different outcome and predictor letters (characters 6 and 7 of the label).
if (!is.null(P$fit_conventional)) {
  zc <- standardizedSolution(P$fit_conventional)
  zc <- zc[grepl("^kALL_", zc$label) & zc$op == "~", ]
  zc <- zc[!duplicated(zc$label), ]
  zc <- zc[substr(zc$label, 6, 6) != substr(zc$label, 7, 7), ]
  cat(sprintf("  Conventional specification, pooled cross-lags: median SE = %.3f -> MDE |beta| = %.2f\n",
              median(zc$se), MDE(median(zc$se))))
}

## Aim 1 interval-level subscale contrasts (raw PCQ points); Section 1 writes the file
h1f <- "csv/h1_model2_interval_subscale_contrasts.csv"
if (!file.exists(h1f))
  stop("missing ", h1f, " - Section 1 must run first")
h1 <- read.csv(h1f)
secol <- grep("^SE$|std.error", names(h1), value = TRUE)[1]   # the SE column
cat(sprintf("\nAim 1 interval-level subscale contrasts: SE = %s -> MDE = %s (raw points)\n",
            paste(sprintf("%.3f", h1[[secol]]), collapse = ", "),
            paste(sprintf("%.2f", MDE(h1[[secol]])), collapse = ", ")))

## Aim 3 time x appraisal interactions (main-text Table 2): standardized SE =
## standardized beta / z
h3f <- "csv/table2_h3_primary_outcomes.csv"
if (!file.exists(h3f))
  stop("missing ", h3f, " - Section 1 must run first")
h3 <- read.csv(h3f)
h3$se_std <- h3$std_beta / (h3$estimate / h3$std.error)
cat(sprintf("H3 time x appraisal interactions: median SE(std) = %.3f -> MDE |beta| = %.2f\n",
            median(abs(h3$se_std), na.rm = TRUE),
            MDE(median(abs(h3$se_std), na.rm = TRUE))))

## ---- 11.3 Nested-model data and the selected model (as in Section 6) ---------------
raw <- read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                show_col_types = FALSE)

## Helper: the column whose name is sprintf(stem, s)
g <- function(stem, s) raw[[sprintf(stem, s)]]

## One row per participant x transition; same definitions as Section 10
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
  mutate(in_L = post_L - entry_L,
         in_C = post_C - entry_C,
         ax_L = next_L - post_L,
         ax_C = next_C - post_C)

## Predictors z-scored (outcome left in raw units); complete rows only
ZC <- c("entry_L", "entry_C", "entry_B", "in_L", "in_C", "ax_L", "ax_C")
d <- trans |>
  mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(ZC))
ctl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))

## The selected nested model: autoregression, in-session and across-session change,
## pre-speech levels, random intercept per participant
FX <- "entry_B + in_L + in_C + ax_L + ax_C + entry_L + entry_C"
m_best <- lmer(as.formula(paste("y ~", FX, "+ (1|pid)")), data = d, REML = FALSE,
               control = ctl)

## ---- 11.4 B. Which change coefficient predicts next-session anxiety better? ---------
sep("B. WHICH CHANGE COEFFICIENT PREDICTS NEXT-SESSION ANXIETY BETTER?")
co <- summary(m_best)$coefficients
ysd <- sd(d$y, na.rm = TRUE)
tabB <- data.frame(term = rownames(co), b = co[, "Estimate"], se = co[, "Std. Error"],
                   p = co[, "Pr(>|t|)"])
tabB <- tabB[tabB$term != "(Intercept)", ]
tabB$beta_std <- tabB$b / ysd            # predictors already z-scored
cat("\nSelected model, unstandardized and fully standardized:\n")
print(tabB |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)

## Wald test of the contrast b(probability) - b(cost) for each pair of predictors.
## This compares predictive strength, not rate of change (the rate comparison is the
## Aim 1 trajectory model in Section 1). Each predictor enters as one z-scored term,
## so the contrast pools within- and between-person variance; the separate
## components are tested in Section 13 Part 4.
## Positive difference = probability is the stronger predictor.
cat("\nDirect comparison of paired coefficients (Wald), pooled model:\n")
s11_pairs <- list(c("in_L", "in_C", "in-session change"),
                  c("ax_L", "ax_C", "across-session change"),
                  c("entry_L", "entry_C", "pre-speech level"))
s11_V <- as.matrix(vcov(m_best))
s11_rows <- list()
for (s11_pr in s11_pairs) {
  s11_L <- rep(0, nrow(co))                 # contrast vector over the fixed effects
  names(s11_L) <- rownames(co)
  s11_L[s11_pr[1]] <- 1
  s11_L[s11_pr[2]] <- -1
  s11_est <- sum(s11_L * co[, "Estimate"])
  s11_se <- sqrt(as.numeric(t(s11_L) %*% s11_V %*% s11_L))
  s11_z <- s11_est / s11_se
  cat(sprintf("  %-36s difference = %6.3f, SE = %.3f, z = %5.2f, p = %.4f\n",
              paste(s11_pr[3], "probability vs cost"), s11_est, s11_se, s11_z,
              2 * pnorm(-abs(s11_z))))
  s11_rows[[length(s11_rows) + 1]] <- data.frame(
    component = "pooled", predictor = s11_pr[3], difference = s11_est,
    se = s11_se, z = s11_z, p = 2 * pnorm(-abs(s11_z)))
}
h2_lvc_pooled <- do.call(rbind, s11_rows)
dir.create("csv", showWarnings = FALSE)
write.csv(h2_lvc_pooled, "csv/h2_likelihood_vs_cost_pooled.csv", row.names = FALSE)
cat("  (positive = probability coefficient larger, i.e. probability change is the\n")
cat("   stronger predictor of next-session anxiety)\n")
cat("  Wrote csv/h2_likelihood_vs_cost_pooled.csv\n")

## ---- 11.5 B2. General dominance of the four change predictors ------------------------
## Fit the model for every subset of the four change predictors (the three
## pre-speech levels always retained), record its marginal R-squared, and average
## each predictor's increment over all subsets of the others.
sep("B2. GENERAL DOMINANCE ANALYSIS (marginal R-squared)")

## Helper: marginal R-squared of an lmer fit (fixed-effect variance over total)
r2m <- function(fit) {
  vf <- var(as.vector(model.matrix(fit) %*% fixef(fit)))
  vr <- sum(as.numeric(VarCorr(fit))) + sigma(fit)^2
  vf / (vf + vr)
}
preds <- c("in_L", "in_C", "ax_L", "ax_C")
base <- "entry_B + entry_L + entry_C"        # always retained

## All 16 subsets of the four change predictors
subsets <- unlist(lapply(0:length(preds), function(k) combn(preds, k, simplify = FALSE)),
                  recursive = FALSE)

## Marginal R-squared of each subset model, named by its sorted predictors
r2 <- setNames(vapply(subsets, function(sset) {
  f <- paste("y ~", base, if (length(sset)) paste("+", paste(sset, collapse = " + ")) else "",
             "+ (1|pid)")
  r2m(lmer(as.formula(f), data = d, REML = FALSE, control = ctl))
}, numeric(1)), vapply(subsets, function(s)
   if (length(s)) paste(sort(s), collapse = ",") else "(none)", character(1)))

## For each predictor: mean increment in R-squared when it is added to any subset
## of the other three
gd <- setNames(numeric(length(preds)), preds)
for (s11_p in preds) {
  s11_others <- setdiff(preds, s11_p)
  s11_contrib <- c()
  for (s11_k in 0:length(s11_others)) {
    for (s11_sset in combn(s11_others, s11_k, simplify = FALSE)) {
      s11_without <- if (length(s11_sset)) paste(sort(s11_sset), collapse = ",") else "(none)"
      s11_with <- paste(sort(c(s11_sset, s11_p)), collapse = ",")
      s11_contrib <- c(s11_contrib, r2[[s11_with]] - r2[[s11_without]])
    }
  }
  gd[s11_p] <- mean(s11_contrib)
}
cat("\nAverage incremental contribution to marginal R-squared, over all subsets\n")
cat("(pre-speech levels and the autoregression retained in every model):\n")
print(data.frame(predictor = names(gd), general_dominance = round(gd, 5),
                 share = sprintf("%.1f%%", 100 * gd / sum(gd))), row.names = FALSE)

## ---- 11.6 C. Within- versus between-person split (superseded by Section 13 Part 4) ----
sep("C. WITHIN- VERSUS BETWEEN-PERSON DECOMPOSITION")

## Each change score split into the participant mean (_bw) and the deviation from it (_wi)
dw <- d |>
  group_by(pid) |>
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

## Likelihood-ratio test against the undecomposed model, refitted on the same frame
m_base_wb <- lmer(y ~ entry_B + entry_L + entry_C + in_L + in_C + ax_L + ax_C + (1 | pid),
                  data = dw, REML = FALSE, control = ctl)
s11_lrt <- anova(m_base_wb, m_wb)
cat(sprintf("\nLRT against the undecomposed model: chi2(%d) = %.2f, p = %.4f\n",
            s11_lrt$Df[2], s11_lrt$Chisq[2], s11_lrt$`Pr(>Chisq)`[2]))

## Wald test of between minus within for each change score
s11_coef <- summary(m_wb)$coefficients
s11_V <- as.matrix(vcov(m_wb))
for (s11_pr in list(c("in_L_bw", "in_L_wi", "probability in-session, between vs within"),
                    c("in_C_bw", "in_C_wi", "cost in-session, between vs within"),
                    c("ax_L_bw", "ax_L_wi", "probability across-session, between vs within"),
                    c("ax_C_bw", "ax_C_wi", "cost across-session, between vs within"))) {
  s11_L <- rep(0, nrow(s11_coef))
  names(s11_L) <- rownames(s11_coef)
  s11_L[s11_pr[1]] <- 1
  s11_L[s11_pr[2]] <- -1
  s11_est <- sum(s11_L * s11_coef[, "Estimate"])
  s11_se <- sqrt(as.numeric(t(s11_L) %*% s11_V %*% s11_L))
  s11_z <- s11_est / s11_se
  cat(sprintf("  %-44s difference = %6.3f, p = %.4f\n",
              s11_pr[3], s11_est, 2 * pnorm(-abs(s11_z))))
}

## ---- 11.7 D. Feasibility of a latent version (superseded by Section 10) ----------------
sep("D. LATENT (DISATTENUATED) VERSION: IS IT FEASIBLE?")

## Helper: reliability of the change x2 - x1 for a scale with reliability omega,
## from the pre-post correlation r: 1 - (1 - omega) / (1 - r)
rel_change <- function(x1, x2, omega = .96) {
  r <- cor(x1, x2, use = "complete.obs")
  1 - (2 * (1 - omega)) / (2 * (1 - r))
}
cat("\nEstimated reliability of each observed change score:\n")
for (s11_nm in list(c("entry_L", "post_L", "probability in-session"),
                    c("entry_C", "post_C", "cost in-session"),
                    c("post_L", "next_L", "probability across-session"),
                    c("post_C", "next_C", "cost across-session"))) {
  s11_rr <- rel_change(trans[[s11_nm[1]]], trans[[s11_nm[2]]])
  cat(sprintf("  %-28s reliability = %.3f\n", s11_nm[3], s11_rr))
}
cat("\nA latent version fixes each change score's residual variance at (1 - rel) x var,\n")
cat("which is a one-line addition in lavaan. Feasibility is reported above: any\n")
cat("reliability at or below zero cannot support a latent factor.\n")

saveRDS(list(best = m_best, wb = m_wb, dominance = gd, tabB = tabB),
        "v43_precision_and_nested.rds")
cat("\nSaved v43_precision_and_nested.rds\n")

## ---- 11.8 Summary graph --------------------------------------------------------------
## Share of the marginal R-squared that each change predictor adds (general
## dominance, part B2); the four bars sum to 100%.
s11_labels <- c(in_L = "Probability,\nin-session change",
                in_C = "Cost,\nin-session change",
                ax_L = "Probability,\nacross-session change",
                ax_C = "Cost,\nacross-session change")
s11_plot_df <- data.frame(predictor = factor(s11_labels[names(gd)], levels = s11_labels),
                          construct = ifelse(grepl("_L$", names(gd)), "Probability", "Cost"),
                          share = 100 * as.numeric(gd) / sum(gd))
s11_plot <- ggplot(s11_plot_df, aes(x = predictor, y = share, fill = construct)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", share)), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = PAL_SUMMARY) +
  labs(title = "Section 11: general dominance of the four change predictors",
       subtitle = "Outcome: next-session pre-speech state anxiety; pre-speech levels in every model",
       x = NULL, y = "Share of explained variance (%)", fill = "Appraisal") +
  theme_minimal(base_size = 11)
save_summary(s11_plot, "S11_general_dominance.png")
rm(s11_labels, s11_plot_df, s11_plot, s11_pairs, s11_rows, s11_pr, s11_L, s11_est,
   s11_se, s11_z, s11_V, s11_coef, s11_lrt, s11_p, s11_others, s11_contrib, s11_k,
   s11_sset, s11_without, s11_with, s11_nm, s11_rr)


## =============================================================================
## SECTION 12. Multilevel-model adequacy checks (not reported in the paper)
## =============================================================================
## What it does : Checks three limitations of multilevel models with time-varying
##                predictors (Curran & Bauer, 2011): (1) reliability of the observed
##                person means, (2) whether the change scores trend over occasions,
##                (3) robustness of the Aim 2 and Aim 3 models to both, and (4) shows
##                that the two reciprocal directions (appraisal -> anxiety and
##                anxiety -> appraisal) are not jointly identified across sessions.
##                Retained for transparency.
## Produces     : console output only; figures/summary/S12_mlm_adequacy.png
## Needs        : person_means (Section 1); data file
##
## Part 3 defines a helper function called person_means, which masks the Section 1
## data frame of the same name that Sections 13 and 14 need. The data frame is
## kept here and put back at the end of the section.

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 12 - why the reciprocal multilevel models were removed\n")
cat("## not reported in the paper (formerly supplement S4.3)\n")
cat(strrep("#", 78), "\n", sep = "")

.person_means_section1 <- person_means   # restored in 12.9

## ---- 12.1 Packages, helpers and change scores -------------------------------------------
suppressMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(lme4)
  library(lmerTest)
  library(broom.mixed)
  library(nlme)
})

data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw <- readr::read_csv(data_path, show_col_types = FALSE)

## Helper: column p of the data file
g   <- function(p) raw[[p]]
## Helper: z-score a vector
z   <- function(x) as.numeric(scale(x))

## Change scores per session (negative = improvement for PCQ and state anxiety):
## in-session (post minus pre, Sessions 1-4) and across-session (next pre minus post,
## Sessions 1->2, 2->3, 3->4), for probability (L) and cost (C)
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

## The four families of change scores and their columns
fams <- list(L_in = paste0("L_in_", 1:4), C_in = paste0("C_in_", 1:4),
             L_ax = paste0("L_ax_", 1:3), C_ax = paste0("C_ax_", 1:3))

## ---- 12.2 Part 1: reliability of the observed person means ---------------------------
## The between-person predictor is each participant's arithmetic mean change, which
## carries sampling error. Its reliability is the Spearman-Brown function of the
## change score's ICC and the number of intervals k the participant contributed.
cat("\n=== 1. Reliability of the person-mean change scores (L1) ===\n")

## Helper: for change family f, fit an intercept-only model and return the
## between-person SD (with profile CI), ICC, n and mean k, and the mean reliability
## of the person means
s12_family_reliability <- function(f) {
  long <- deltas |>
    select(pid, all_of(fams[[f]])) |>
    pivot_longer(-pid, names_to = "occ", values_to = "y") |>
    drop_na()
  m   <- lmer(y ~ 1 + (1 | pid), data = long, REML = TRUE)
  v   <- as.data.frame(VarCorr(m))
  icc <- v$vcov[1] / sum(v$vcov)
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
}
rel_table <- map_dfr(names(fams), s12_family_reliability)
print(as.data.frame(rel_table |> mutate(across(where(is.numeric), ~round(., 3)))))

## Empirical check: correlate halves of each family, then step up with Spearman-Brown
cat("\n-- empirical split-half check --\n")
for (f in c("L_in", "C_in")) {
  v <- fams[[f]]
  r <- cor(rowMeans(deltas[, v[c(1, 3)]]), rowMeans(deltas[, v[c(2, 4)]]),
           use = "complete.obs")
  cat(sprintf("%-5s odd/even halves r = %+.3f -> Spearman-Brown = %.3f\n",
              f, r, 2 * r / (1 + r)))
}
for (f in c("L_ax", "C_ax")) {
  v <- fams[[f]]
  r <- cor(deltas[[v[1]]], deltas[[v[3]]], use = "complete.obs")
  cat(sprintf("%-5s occ1 vs occ3   r = %+.3f -> Spearman-Brown(3) = %.3f\n",
              f, r, 3 * r / (1 + 2 * r)))
}

## ---- 12.3 Part 2: do the change scores trend across occasions? -----------------------
## Differencing removes a trend only if the differences are themselves stationary.
## If they trend, a person mean over an unbalanced set of intervals is not on a
## common scale across participants.
cat("\n=== 2. Occasion means of each change score (L2) ===\n")
for (f in names(fams)) {
  mm <- sapply(fams[[f]], function(v) mean(deltas[[v]], na.rm = TRUE))
  cat(sprintf("%-5s : %s | range %.2f\n", f,
              paste(sprintf("%6.2f", mm), collapse = " "), diff(range(mm))))
}

## Mean of the person means, by the number of intervals k each participant contributed
cat("\n-- person mean by number of intervals contributed (k) --\n")
s12_k_rows <- list()
for (s12_f in names(fams)) {
  s12_M <- as.matrix(deltas[, fams[[s12_f]]])
  s12_k_rows[[length(s12_k_rows) + 1]] <-
    tibble(family = s12_f, k = rowSums(!is.na(s12_M)), pm = rowMeans(s12_M, na.rm = TRUE)) |>
    filter(k > 0) |>
    group_by(family, k) |>
    summarise(n = n(), mean_person_mean = round(mean(pm), 2), .groups = "drop")
}
print(as.data.frame(bind_rows(s12_k_rows)))

## ---- 12.4 Part 3: helper functions for the robustness checks -------------------------
## Three specifications of the person means:
##   1 = as published (raw person means)
##   2 = person means of occasion-centered change scores (removes the trend of Part 2)
##   3 = complete cases only (most reliable person means)

## Helper: the transition-t frame (t = 1-3): next-session and current state anxiety,
## and in-session and across-session change in probability (L) and cost (C)
mk_trans <- function(t) tibble(
  pid = raw$participant_id, transition = t,
  bsam_next = g(paste0("bsam_pre_speech_total_p", t + 1)),
  bsam_at_t = g(paste0("bsam_pre_speech_total_p", t)),
  L_in = g(paste0("pcq_post_likelihood_p",   t, "_total")) -
         g(paste0("pcq_pre_likelihood_p",   t, "_total")),
  C_in = g(paste0("pcq_post_consequences_p", t, "_total")) -
         g(paste0("pcq_pre_consequences_p", t, "_total")),
  L_ax = g(paste0("pcq_pre_likelihood_p",   t + 1, "_total")) -
         g(paste0("pcq_post_likelihood_p",   t, "_total")),
  C_ax = g(paste0("pcq_pre_consequences_p", t + 1, "_total")) -
         g(paste0("pcq_post_consequences_p", t, "_total")))

## Helper: add <v>_mean (participant mean) and <v>_dev (deviation from it) for each
## focal predictor and current anxiety; center_occasion = TRUE first removes each
## transition's mean
s12_decompose <- function(df, center_occasion = FALSE) {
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

## Helper: fit the Aim 2 hybrid model of next-session anxiety on decomposed frame df;
## returns standardized betas and BH-adjusted p of the eight focal terms, tagged label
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

## Helper (masks the Section 1 data frame until 12.9): one row per participant with
## the person mean of each change family; center_occ removes occasion means first,
## complete_only keeps only participants with every interval
person_means <- function(center_occ, complete_only) {
  o <- tibble(pid = deltas$pid)
  for (f in names(fams)) {
    M <- as.matrix(deltas[, fams[[f]]])
    if (center_occ) M <- sweep(M, 2, colMeans(M, na.rm = TRUE))
    k <- rowSums(!is.na(M))
    v <- rowMeans(M, na.rm = TRUE)
    if (complete_only) v[k < ncol(M)] <- NA
    o[[paste0(f, "_mean")]] <- v
  }
  o |> left_join(deltas |> select(pid, cond), by = "pid")
}

## Helper: fit the Aim 3 model (outcome stem at time points tps ~ time x four person
## means) with person-mean table P; returns standardized time x predictor betas and
## BH-adjusted p, tagged label
run_h3 <- function(stem, tps, P, label) {
  dat <- map_dfr(tps, function(t) {
    cn <- paste0(stem, "_total_p", t)
    if (!cn %in% names(raw)) return(NULL)
    tibble(pid = raw$participant_id, time = paste0("t", t), y = raw[[cn]])
  }) |>
    drop_na(y) |>
    inner_join(P, by = "pid") |>
    drop_na(L_in_mean, C_in_mean, L_ax_mean, C_ax_mean)
  dat$time <- factor(dat$time, levels = paste0("t", tps))
  f <- lmer(y ~ time * (L_in_mean + L_ax_mean + C_in_mean + C_ax_mean) +
              (1 | pid), data = dat, REML = FALSE,
            control = lmerControl(optimizer = "bobyqa",
                                  optCtrl = list(maxfun = 1e5)))
  ys <- sd(dat$y, na.rm = TRUE)
  tidy(f, effects = "fixed") |>
    filter(grepl("^time.*_mean$", term)) |>
    mutate(pred = sub("^time[^:]*:", "", term),
           tp   = sub(":.*", "", sub("^time", "", term)),
           beta = round(estimate * sapply(pred, function(v) sd(P[[v]], na.rm = TRUE)) / ys, 2),
           p_FDR = round(p.adjust(p.value, "BH"), 3),
           outcome = stem, spec = label) |>
    select(outcome, spec, tp, pred, beta, p_FDR)
}

## ---- 12.5 Part 3a: Aim 2 hybrid model under the three specifications --------------------
## Transition frame plus z-scored Session 1 probability and cost as baseline covariates
trans <- map_dfr(1:3, mk_trans) |>
  left_join(raw |> transmute(pid = participant_id,
                             base_L = z(pcq_pre_likelihood_p1_total),
                             base_C = z(pcq_pre_consequences_p1_total)), by = "pid")
trans$transition <- factor(trans$transition)
foc <- c("L_in", "C_in", "L_ax", "C_ax")

cat("\n=== 3a. Aim 2 (Table 1) across the three specifications ===\n")
h2_robust <- bind_rows(
  run_h2(s12_decompose(trans, FALSE), "1_as_published"),
  run_h2(s12_decompose(trans, TRUE),  "2_occasion_centered"),
  run_h2(s12_decompose(trans |> group_by(pid) |>
                         filter(sum(!is.na(L_ax)) == 3) |> ungroup(), FALSE),
         "3_complete_cases"))
print(as.data.frame(h2_robust |>
  pivot_wider(id_cols = term, names_from = spec, values_from = c(beta, p_FDR))))

## ---- 12.6 Part 3b: Aim 3 clinical-outcome models under the three specifications ---------
cat("\n=== 3b. H3 (Table 2) across the three specifications ===\n")
specs <- list("1_as_published"      = person_means(FALSE, FALSE),
              "2_occasion_centered" = person_means(TRUE,  FALSE),
              "3_complete_cases"    = person_means(FALSE, TRUE))
## Loop over the four clinical outcomes (stem, assessment time points)
for (o in list(list("bfoes", c(1,4,5,6,7)), list("psas", c(1,4,5,6,7)),
               list("lsas",  c(1,4,5,7)),   list("oasis", c(1,4,5,7)))) {
  res <- imap_dfr(specs, function(P, nm) run_h3(o[[1]], o[[2]], P, nm))
  cat("\n--", toupper(o[[1]]), "--\n")
  print(as.data.frame(res |> pivot_wider(id_cols = c(tp, pred),
                                         names_from = spec,
                                         values_from = c(beta, p_FDR))))
}

## ---- 12.7 Part 4: the two reciprocal directions as one joint model ----------------------
## Both directions are stacked in one bivariate multilevel model: equation A predicts
## next-session anxiety from probability change, equation B predicts next-session
## probability from anxiety change. Each row carries a dv indicator, every term is
## interacted with dv, person random effects correlate across equations, and a
## cross-equation residual correlation is free.
## Across-session change contains the OTHER equation's outcome:
##     L_ax(t) = pre_L(t+1) - post_L(t)          contains pre_L(t+1), equation B's outcome
##     B_ax(t) = bsam_pre(t+1) - bsam_post(t)    contains bsam_next, equation A's outcome
## so the joint model is not identified for that interval (the residual
## cross-equation correlation runs to -1). Only in-session change is free of this.
bi <- map_dfr(1:3, function(t) tibble(
  pid = raw$participant_id, transition = t,
  bsam_next = g(paste0("bsam_pre_speech_total_p", t + 1)),
  L_next    = g(paste0("pcq_pre_likelihood_p", t + 1, "_total")),
  bsam_at   = g(paste0("bsam_pre_speech_total_p", t)),
  L_at      = g(paste0("pcq_pre_likelihood_p", t, "_total")),
  L_in = g(paste0("pcq_post_likelihood_p", t, "_total")) -
         g(paste0("pcq_pre_likelihood_p", t, "_total")),
  L_ax = g(paste0("pcq_pre_likelihood_p", t + 1, "_total")) -
         g(paste0("pcq_post_likelihood_p", t, "_total")),
  B_in = g(paste0("bsam_post_speech_total_p", t)) -
         g(paste0("bsam_pre_speech_total_p", t)),
  B_ax = g(paste0("bsam_pre_speech_total_p", t + 1)) -
         g(paste0("bsam_post_speech_total_p", t))))

## Helper: add <v>_dev (deviation from participant mean) and <v>_mean to df
dec1 <- function(df, v) {
  m <- ave(df[[v]], df$pid, FUN = function(u)
         ifelse(is.nan(mean(u, na.rm = TRUE)), NA_real_, mean(u, na.rm = TRUE)))
  df[[paste0(v, "_dev")]] <- df[[v]] - m
  df[[paste0(v, "_mean")]] <- m
  df
}
## Decompose every change score and both lagged outcomes; keep complete rows
for (v in c("L_in","L_ax","B_in","B_ax","bsam_at","L_at")) bi <- dec1(bi, v)
bi <- bi |> drop_na(bsam_next, L_next, L_in_dev, L_ax_dev, B_in_dev, B_ax_dev,
                    bsam_at_dev, L_at_dev)
bi$transition <- factor(bi$transition)

cat("\n=== 4a. Overlap between the two equations ===\n")
cat(sprintf("cor(L_ax, L_next)     = %+.3f  <- fwd predictor vs reciprocal OUTCOME\n",
            cor(bi$L_ax, bi$L_next)))
cat(sprintf("cor(B_ax, bsam_next)  = %+.3f  <- reciprocal predictor vs fwd OUTCOME\n",
            cor(bi$B_ax, bi$bsam_next)))
cat(sprintf("cor(L_in, L_next)     = %+.3f  <- in-session: no overlap\n",
            cor(bi$L_in, bi$L_next)))
cat(sprintf("cor(B_in, bsam_next)  = %+.3f  <- in-session: no overlap\n",
            cor(bi$B_in, bi$bsam_next)))

## Stack the two equations: x = within-person change, xb = person-mean change,
## ar / arb = within / between part of the lagged outcome; all z-scored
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

## Fixed parts: all intervals, and in-session only
fml_all <- y ~ 0 + dv + dv:x_in + dv:x_ax + dv:xb_in + dv:xb_ax +
                dv:ar + dv:arb + dv:transition
fml_in  <- y ~ 0 + dv + dv:x_in + dv:xb_in + dv:ar + dv:arb + dv:transition

## Equations forced independent: reproduces two separate models
cat("\n=== 4b. All intervals, equations forced INDEPENDENT (= two separate models) ===\n")
m_ind <- lme(fml_all, random = list(pid = pdDiag(~ 0 + dv)),
             weights = varIdent(form = ~ 1 | dv), data = st, method = "ML",
             control = lmeControl(opt = "optim", msMaxIter = 500))
print(round(summary(m_ind)$tTable[grep("x_in|x_ax|xb_in|xb_ax",
      rownames(summary(m_ind)$tTable)), c("Value","Std.Error","p-value")], 3))

## Cross-equation correlation freed: the joint system, all intervals
cat("\n=== 4c. All intervals, cross-equation correlation FREED (joint system) ===\n")
## This joint model is not identified, so the fitting routine may stop with an error
## (for example "Singularity in backsolve") instead of returning a degenerate fit.
## Either outcome shows the same thing; on an error the script reports it and continues.
m_joint <- tryCatch(
  lme(fml_all, random = ~ 0 + dv | pid,
      correlation = corCompSymm(form = ~ 1 | pid/occ),
      data = st, method = "ML",
      control = lmeControl(opt = "optim", msMaxIter = 1000, niterEM = 50)),
  error = function(e) {
    cat("the joint model could not be estimated (", conditionMessage(e),
        "): it is NOT IDENTIFIED\n", sep = "")
    NULL
  })
if (!is.null(m_joint)) {
  print(round(summary(m_joint)$tTable[grep("x_in|x_ax|xb_in|xb_ax",
        rownames(summary(m_joint)$tTable)), c("Value","Std.Error","p-value")], 3))
  cat(sprintf("residual cross-equation r = %+.4f (a value at -1 = NOT IDENTIFIED)\n",
              as.numeric(coef(m_joint$modelStruct$corStruct, unconstrained = FALSE))[1]))
  cat(sprintf("logLik independent = %.1f ; logLik joint = %.1f (divergence = degenerate)\n",
              as.numeric(logLik(m_ind)), as.numeric(logLik(m_joint))))
}

## ---- 12.8 Part 4d: in-session only, where the joint system is identified ------------------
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

## Directional asymmetry: equation A's coefficient minus equation B's (Wald)
b <- fixef(m_in)
V <- vcov(m_in)
for (p in c("x_in", "xb_in")) {
  k <- rep(0, length(b))
  k[match(paste0("dvA:", p), names(b))] <-  1
  k[match(paste0("dvB:", p), names(b))] <- -1
  e <- sum(k * b)
  se <- sqrt(as.numeric(t(k) %*% V %*% k))
  cat(sprintf("directional asymmetry %-5s: diff = %+.4f (SE %.4f), p = %.3f\n",
              p, e, se, 2 * pnorm(-abs(e / se))))
}

cat("\nDone.\n")

## ---- 12.9 Restore the Section 1 person_means data frame ------------------------------------
if (!is.data.frame(person_means)) {
  person_means <- .person_means_section1
  cat("\nRestored the Section 1 person_means data frame, which Section 12 masked.\n")
}

## ---- 12.10 Summary graph ---------------------------------------------------------------------
## Part 3a: standardized coefficients of the Aim 2 hybrid model of next-session state
## anxiety under the three person-mean specifications (points close together =
## robust). Left panel: participant means (between); right: deviations (within).
s12_plot_df <- as.data.frame(h2_robust)
s12_plot_df$construct <- ifelse(grepl("^L_", s12_plot_df$term), "Probability", "Cost")
s12_plot_df$component <- ifelse(grepl("_mean$", s12_plot_df$term),
                                "Between-person (participant mean)",
                                "Within-person (deviation)")
s12_plot_df$predictor <- factor(
  ifelse(grepl("_in_", s12_plot_df$term), "In-session change", "Across-session change"),
  levels = c("Across-session change", "In-session change"))
s12_plot_df$specification <- factor(s12_plot_df$spec,
  levels = c("1_as_published", "2_occasion_centered", "3_complete_cases"),
  labels = c("As published", "Occasion-centered", "Complete cases"))
s12_plot <- ggplot(s12_plot_df, aes(x = predictor, y = beta, colour = construct,
                                    shape = specification)) +
  geom_hline(yintercept = 0, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
  geom_point(size = 2.5, position = position_dodge(width = 0.7)) +
  coord_flip() +
  facet_wrap(~ component) +
  scale_colour_manual(values = PAL_SUMMARY) +
  labs(title = "Section 12: Aim 2 hybrid model under three person-mean specifications",
       subtitle = "Outcome: next-session pre-speech state anxiety",
       x = NULL, y = "Standardized coefficient", colour = "Appraisal",
       shape = "Specification") +
  theme_minimal(base_size = 11) +
  theme(panel.spacing = unit(2, "lines"))
save_summary(s12_plot, "S12_mlm_adequacy.png", width = 9)
rm(s12_plot_df, s12_plot, s12_k_rows, s12_f, s12_M)


## =============================================================================
## SECTION 13. Five added analyses: RI-CLPM constraint sequence, condition,
##             pre/post invariance, within/between decomposition (main-text
##             Table 1), clinical-outcome specificity
##             (supplement S6, S11-S16; Tables S13-S19)
## =============================================================================
## What it does : Part 1 fits the Aim 2 RI-CLPM with progressively stronger
##                equality constraints over time and keeps each step only if it
##                is admissible and does not worsen fit. Part 2 splits the
##                condition tests into their parts. Part 3 tests measurement
##                invariance across the eight pre- and post-speech assessments.
##                Part 4 splits the Table 1 predictors into within- and
##                between-person parts. Part 5 tests whether the Aim 3 probability
##                effects survive a state anxiety competitor, and reports
##                retention and attrition.
## Produces     : Part 1 supplement S11, S12 (Tables S13, S14); Part 2 S6;
##                Part 3 S13 (Table S15); Part 4 main-text Table 1 and S14
##                (Table S16); Part 5 S15, S16 (Tables S17-S19).
##                Fourteen CSVs in csv/ (v43_*); figures/summary/S13_table1_within_between.png
## Needs        : raw, pcq_long, person_means, clinical, build_outcome_long,
##                pred_sd_person (Section 1); ri_t1 (setup);
##                sem_h2_primary_v43.rds (Section 5)

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 13 - constraint ladder, condition, invariance, decomposition, specificity\n")
cat("## main-text Table 1; supplement S6, S11, S12, S13, S14, S15, S16\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 13.1 Packages, settings and shared definitions ------------------------------------
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(lme4)
  library(lmerTest)
  library(broom.mixed)
  library(emmeans)
  library(lavaan)
  library(car)
})
options(width = 130)
emm_options(lmerTest.limit = 60000, pbkrtest.limit = 60000)
ctl <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
if (!dir.exists("csv")) dir.create("csv")

## Stop early if Section 1 has not run
.need <- c("raw", "pcq_long", "person_means", "clinical", "build_outcome_long")
.miss <- .need[!vapply(.need, exists, logical(1), envir = .GlobalEnv)]
if (length(.miss))
  stop("Section 1 must run first. Missing objects: ",
       paste(.miss, collapse = ", "))

## Condition per participant, the four Aim 3 person-mean predictors, and the
## assessment time points of each clinical outcome
CONDS <- c("Imagined Supportive Other", "Self-Talk", "Exposure Only")
cond_lookup <- raw |>
  select(participant_id, final_condition) |>
  mutate(final_condition = factor(final_condition, levels = CONDS))
PRED4 <- c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean")
H3SET <- list(bfoes = c("t1", "t4", "t5", "t6", "t7"),
              psas  = c("t1", "t4", "t5", "t6", "t7"),
              lsas  = c("t1", "t4", "t5", "t7"),
              oasis = c("t1", "t4", "t5", "t7"))

## Helper: print heading txt between two rules of '='
hdr <- function(txt) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(txt, "\n")
  cat(strrep("=", 78), "\n", sep = "")
}

## ---- 13.2 Part 1: helper functions for the RI-CLPM constraint sequence -------------------
## The fully free model cannot be the starting point because it is inadmissible, so
## the sequence starts from the richest admissible model and adds constraints one
## step at a time.
hdr("PART 1  RI-CLPM temporal equality constraints, nested sequence")

## Parcel data of the primary panel model (Section 5); constructs B = state anxiety,
## L = probability, C = cost
P <- readRDS("sem_h2_primary_v43.rds")
dpar <- P$data
V  <- c("B", "L", "C")
NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")

## Helper: lavaan syntax of the three-construct RI-CLPM of Section 5. lab_of(y, x, t)
## returns the label of the lag-t path from x to y (equal labels = equal paths);
## res_equal = TRUE also holds the within-session residual covariances equal over time.
build_syn <- function(lab_of, res_equal = FALSE) {
  s <- c()
  for (v in V) {
    ## measurement: three parcels per session, loadings and intercepts equal over time
    for (t in 1:4) {
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    }
    ## the same parcel's residuals correlate across sessions
    for (p in 1:3) {
      for (q in combn(1:4, 2, simplify = FALSE)) {
        s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
      }
    }
    ## latent means: Session 1 fixed at zero, Sessions 2-4 free
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    ## random intercept and within-person components
    s <- c(s, paste0("RI", v, " =~ ",
                     paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) {
      s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    }
  }
  ## random intercepts covary; random intercept with Session 1 components (ri_t1, setup)
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("RI%s ~~ RI%s", q[1], q[2]))
  for (a in V) for (b in V) s <- c(s, ri_t1(a, b))
  ## lagged paths and within-session residual covariances, Sessions 2-4
  for (t in 2:4) {
    for (y in V) {
      tm <- vapply(V, function(x)
        sprintf("k%s_%s%s*w%s%d", lab_of(y, x, t - 1), y, x, x, t - 1), character(1))
      s <- c(s, paste0("w", y, t, " ~ ", paste(tm, collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE)) {
      if (res_equal) {
        s <- c(s, sprintf("w%s%d ~~ rc%s%s*w%s%d", q[1], t, q[1], q[2], q[2], t))
      } else {
        s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
      }
    }
  }
  ## Session 1 within-person covariances
  for (q in combn(V, 2, simplify = FALSE))
    s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

## The five models of the sequence, as labelling rules for the lagged paths
## (T<t> = specific to transition t; AR12, ARALL, CLALL = held equal)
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

## Helper: admissibility of lavaan fit f. Admissible = converged, latent covariance
## matrix positive definite, no negative latent variance, no standardized path above
## one. Returns ok, reason, smallest eigenvalue, largest standardized path.
admiss <- function(f) {
  if (!lavInspect(f, "converged"))
    return(list(ok = FALSE, why = "did not converge", ev = NA, mx = NA))
  S <- lavInspect(f, "cov.lv")
  S <- (S + t(S)) / 2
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

## Helper: fit all five models with estimator est ("ML" or "MLR"); a model that
## fails returns NULL
fit_sequence <- function(est) {
  out <- list()
  for (nm in names(LABS)) {
    syn <- build_syn(LABS[[nm]], res_equal = grepl("^M5", nm))
    f <- try(sem(syn, data = dpar, missing = "fiml", estimator = est), silent = TRUE)
    out[[nm]] <- if (inherits(f, "try-error")) NULL else f
  }
  out
}

## Helper: one row of fit indices and admissibility for fit f (model nm, estimator est)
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

## Helper: walk the sequence in FIT. Each model is compared with the last model whose
## constraints were retained (never with one just rejected); a constraint is retained
## if the model is admissible, p >= .05 and |delta CFI| <= .010. MLR uses the
## Satorra-Bentler (2001) scaled difference. Returns the table, the selected model
## name and its fit.
ladder <- function(FIT, est) {
  rows <- list()
  accepted <- NULL
  acc_nm <- NA_character_
  for (nm in names(FIT)) {
    f <- FIT[[nm]]
    if (is.null(f)) next
    a <- admiss(f)
    if (is.null(accepted)) {
      if (a$ok) {
        accepted <- f
        acc_nm <- nm
      }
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
    if (keep) {
      accepted <- f
      acc_nm <- nm
    }
  }
  list(tab = bind_rows(rows), final = acc_nm, fit = accepted)
}

## Helper: standardized lagged paths (labels k*) of fit f as a tidy table tagged tag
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

## ---- 13.3 Part 1: fit the sequence and walk it -------------------------------------------
cat("\nFitting the sequence under ML\n")
FIT_ML  <- fit_sequence("ML")
cat("Fitting the sequence under MLR\n")
FIT_MLR <- fit_sequence("MLR")

## Fit and admissibility of every model under both estimators
riclpm_models <- bind_rows(
  map_dfr(names(FIT_ML),  ~ sum_row(FIT_ML[[.x]],  .x, "ML")),
  map_dfr(names(FIT_MLR), ~ sum_row(FIT_MLR[[.x]], .x, "MLR")))

cat("\n--- Absolute fit and admissibility of every specification, ML ---\n")
print(as.data.frame(riclpm_models |> filter(estimator == "ML") |>
  select(model, npar, chisq, df, cfi, tli, rmsea, srmr, aic, bic,
         admissible, admissibility) |>
  mutate(across(where(is.numeric), ~ round(., 3)))), row.names = FALSE)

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

## Paths of the richest admissible model and of the fully time-invariant model,
## the pair the supplement reports
riclpm_params <- bind_rows(
  grab_paths(FIT_ML[["M2 t1 to t2 autoregressions tied"]], "richest admissible"),
  grab_paths(FIT_ML[["M4 cross lags also time invariant"]], "fully time invariant"))

## Do the conclusions depend on which admissible model is chosen? For each admissible
## ML model: how many probability -> anxiety and cost -> anxiety paths reach p < .05,
## and their range
s13_sens_rows <- list()
for (s13_nm in names(FIT_ML)) {
  s13_f <- FIT_ML[[s13_nm]]
  if (is.null(s13_f) || !admiss(s13_f)$ok) next
  s13_ss <- standardizedSolution(s13_f)
  s13_a <- s13_ss[grepl("^k", s13_ss$label) & s13_ss$op == "~", ]
  s13_bl <- s13_a[substr(s13_a$lhs, 2, 2) == "B" & substr(s13_a$rhs, 2, 2) == "L", ]
  s13_bc <- s13_a[substr(s13_a$lhs, 2, 2) == "B" & substr(s13_a$rhs, 2, 2) == "C", ]
  s13_sens_rows[[length(s13_sens_rows) + 1]] <- tibble(
    model = s13_nm,
    lik_sig = sum(s13_bl$pvalue < .05), lik_n = nrow(s13_bl),
    lik_range = sprintf("%.3f to %.3f", min(s13_bl$est.std), max(s13_bl$est.std)),
    cost_sig = sum(s13_bc$pvalue < .05), cost_n = nrow(s13_bc),
    cost_range = sprintf("%.3f to %.3f", min(s13_bc$est.std), max(s13_bc$est.std)))
}
riclpm_sens <- bind_rows(s13_sens_rows)
cat("\n--- Substantive conclusions under each admissible specification ---\n")
print(as.data.frame(riclpm_sens), row.names = FALSE)

write.csv(riclpm_models, "csv/v43_riclpm_model_table.csv", row.names = FALSE)
write.csv(LAD_ML$tab,  "csv/v43_riclpm_ladder_ML.csv",  row.names = FALSE)
write.csv(LAD_MLR$tab, "csv/v43_riclpm_ladder_MLR.csv", row.names = FALSE)
write.csv(riclpm_params, "csv/v43_riclpm_parameters.csv", row.names = FALSE)
write.csv(riclpm_sens, "csv/v43_riclpm_sensitivity.csv", row.names = FALSE)

## ---- 13.4 Part 2: condition and condition x time, decomposed ------------------------------
## Condition was randomized, so the question is effect modification, not confounding.
## Each omnibus test is split into the term that would threaten a reported claim and
## the terms that would not.
hdr("PART 2  Condition and condition x time, decomposed")

## Aim 1 trajectory model with condition terms added one block at a time
pl <- pcq_long |>
  left_join(cond_lookup, by = "participant_id") |>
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

## Likelihood-ratio test of each model against the one before it
s13_steps <- list(base = A_base,
                  `plus condition` = A_c,
                  `plus condition x time` = A_ct,
                  `plus condition x subscale` = A_cd,
                  `plus condition x time x subscale` = A_full)
s13_step_rows <- list()
for (s13_i in 2:length(s13_steps)) {
  s13_z <- anova(s13_steps[[s13_i - 1]], s13_steps[[s13_i]])
  s13_step_rows[[s13_i - 1]] <- tibble(step = names(s13_steps)[s13_i], chisq = s13_z$Chisq[2],
                                       df = s13_z$Df[2], p = s13_z$`Pr(>Chisq)`[2])
}
h1_cond_steps <- bind_rows(s13_step_rows)
cat("\n--- H1 trajectory model, sequential decomposition of the omnibus ---\n")
print(as.data.frame(h1_cond_steps |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)

## The preregistered probability-minus-cost rate comparison, with and without condition
cat("\n--- The preregistered rate comparison under each specification ---\n")
for (nm in c("A_base", "A_ct", "A_full")) {
  dd <- as.data.frame(summary(pairs(emtrends(get(nm), ~ dimension, var = "time_c")),
                              infer = TRUE))
  cat(sprintf("  %-7s probability minus cost = %6.3f, SE %.3f, p = %.3f\n",
              sub("A_", "", nm), dd$estimate, dd$SE, dd$p.value))
}

## Does condition moderate the appraisal -> outcome association? For each clinical
## outcome, compare the Aim 3 model (plus condition x time) with and without
## condition x appraisal terms
base_rhs <- paste0("y ~ time_f * (", paste(PRED4, collapse = " + "), ")")
s13_mod_rows <- list()
for (s13_o in names(H3SET)) {
  s13_tp <- H3SET[[s13_o]]
  s13_d <- build_outcome_long(s13_o, s13_tp) |> drop_na(y, all_of(PRED4), final_condition)
  s13_d$time_f <- relevel(factor(s13_d$time_f, levels = s13_tp), ref = "t1")
  s13_d$final_condition <- factor(s13_d$final_condition, levels = CONDS)
  s13_m0 <- lmer(as.formula(paste(base_rhs,
              "+ time_f * final_condition + (1 | participant_id)")), s13_d,
              REML = FALSE, control = ctl)
  s13_m1 <- lmer(as.formula(paste(base_rhs, "+ time_f * final_condition +",
              paste(sprintf("final_condition:%s", PRED4), collapse = " + "),
              "+ (1 | participant_id)")), s13_d, REML = FALSE, control = ctl)
  s13_z <- anova(s13_m0, s13_m1)
  s13_mod_rows[[length(s13_mod_rows) + 1]] <- tibble(
    outcome = toupper(s13_o), chisq = s13_z$Chisq[2], df = s13_z$Df[2],
    p = s13_z$`Pr(>Chisq)`[2])
}
cond_moderation <- bind_rows(s13_mod_rows)
cond_moderation$p_BH <- p.adjust(cond_moderation$p, "BH")
cat("\n--- Does condition moderate the appraisal to outcome association? ---\n")
print(as.data.frame(cond_moderation |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)

write.csv(h1_cond_steps,   "csv/v43_condition_h1_decomposition.csv", row.names = FALSE)
write.csv(cond_moderation, "csv/v43_condition_moderation.csv", row.names = FALSE)

## ---- 13.5 Part 3: helper functions for pre/post measurement invariance --------------------
## The interval model compares pre-speech with post-speech means, so it needs
## intercept invariance across all eight assessments (pre and post, Sessions 1-4).
hdr("PART 3  Measurement invariance across the eight pre and post assessments")

## Seven items per subscale; column-name patterns (item, session) for pre and post
N_ITEMS <- c(L = 7, C = 7)
STEM <- list(L = c(pre  = "pcq_pre_likelihood_%d_p%d",
                   post = "pcq_post_likelihood_%d_p%d"),
             C = c(pre  = "pcq_pre_consequences_%d_p%d",
                   post = "pcq_post_consequences_%d_p%d"))

## Item-to-parcel map: rank the items by their Session 1 pre-speech loading and deal
## them into three parcels in the order 1, 2, 3, 3, 2, 1, ...
pmap <- list()
for (s13_v in names(N_ITEMS)) {
  s13_cols <- sprintf(STEM[[s13_v]][["pre"]], seq_len(N_ITEMS[s13_v]), 1)
  s13_f <- cfa(paste0("f =~ ", paste(s13_cols, collapse = " + ")), data = raw,
               missing = "fiml", std.lv = TRUE)
  s13_ld <- standardizedSolution(s13_f)
  s13_ld <- s13_ld[s13_ld$op == "=~", ]
  pmap[[s13_v]] <- split(seq_len(N_ITEMS[s13_v])[order(s13_ld$est.std, decreasing = TRUE)],
                         rep_len(c(1, 2, 3, 3, 2, 1), N_ITEMS[s13_v]))
}

## The eight assessments, tagged pre1, post1, ..., pre4, post4
OCC <- do.call(rbind, lapply(1:4, function(s)
  data.frame(sess = s, half = c("pre", "post"), stringsAsFactors = FALSE)))
OCC$tag <- paste0(OCC$half, OCC$sess)

## Helper: parcel scores (item means) of subscale v at all eight assessments,
## columns <v>_<tag>_<parcel>
mk_parcels <- function(v) {
  d <- tibble(pid = raw$participant_id)
  for (i in seq_len(nrow(OCC))) {
    for (p in 1:3) {
      d[[sprintf("%s_%s_%d", v, OCC$tag[i], p)]] <-
        rowMeans(raw[, sprintf(STEM[[v]][[OCC$half[i]]],
                               pmap[[v]][[as.character(p)]], OCC$sess[i])], na.rm = FALSE)
    }
  }
  d
}

## Helper: lavaan syntax for subscale v at invariance level "configural", "weak"
## (equal loadings) or "strong" (also equal intercepts, latent means free after the
## first assessment). free_int lists "<tag>_<parcel>" intercepts left free.
inv_syn <- function(v, level, free_int = character(0)) {
  s <- c()
  for (i in seq_len(nrow(OCC))) {
    tg <- OCC$tag[i]
    if (level == "configural") {
      s <- c(s, sprintf("F%s =~ 1*%s_%s_1 + %s_%s_2 + %s_%s_3", tg, v, tg, v, tg, v, tg))
    } else {
      s <- c(s, sprintf("F%s =~ 1*%s_%s_1 + l2*%s_%s_2 + l3*%s_%s_3", tg, v, tg, v, tg, v, tg))
    }
    for (p in 1:3) {
      key <- sprintf("%s_%d", tg, p)
      lab <- if (level != "strong" || key %in% free_int) "1" else sprintf("i%d*1", p)
      s <- c(s, sprintf("%s_%s_%d ~ %s", v, tg, p, lab))
    }
    if (level == "strong" && i > 1) {
      s <- c(s, sprintf("F%s ~ 1", tg))
    } else {
      s <- c(s, sprintf("F%s ~ 0*1", tg))
    }
  }
  ## the same parcel's residuals correlate across assessments
  for (p in 1:3) {
    for (q in combn(seq_len(nrow(OCC)), 2, simplify = FALSE)) {
      s <- c(s, sprintf("%s_%s_%d ~~ %s_%s_%d", v, OCC$tag[q[1]], p, v, OCC$tag[q[2]], p))
    }
  }
  paste(s, collapse = "\n")
}

## Helper: name (lhs) of the parameter whose ".p<n>." label is pp in parameter table pt
nm_of <- function(pp, pt) pt$lhs[as.integer(gsub("[^0-9]", "", pp))]

## Helper: latent in-session mean change (post minus pre) per session from fit f,
## for subscale label lab, tagged spec = tag
lat_mean <- function(f, tag, lab) {
  pe <- parameterEstimates(f)
  m <- pe[pe$op == "~1" & grepl("^F", pe$lhs), c("lhs", "est")]
  m$occ <- sub("^F", "", m$lhs)
  mu <- setNames(c(0, m$est[match(OCC$tag[-1], m$occ)]), OCC$tag)
  tibble(subscale = lab, spec = tag, session = 1:4,
         in_session_change = as.numeric(sapply(1:4, function(s)
           mu[paste0("post", s)] - mu[paste0("pre", s)])))
}

## ---- 13.6 Part 3: fit the invariance models for probability and cost ----------------------
## For each subscale: configural, weak and strong models, each tested against the one
## before; then free the indicator intercept with the largest score-test departure
## (partial strong invariance) and compare latent in-session change.
prepost_invariance <- list()
prepost_means <- list()
for (v in c("L", "C")) {
  lab <- c(L = "PCQ-Probability", C = "PCQ-Cost")[v]
  dv <- mk_parcels(v)
  fits <- list()
  for (lev in c("configural", "weak", "strong"))
    fits[[lev]] <- sem(inv_syn(v, lev), data = dv, missing = "fiml", estimator = "ML")
  ## fit indices, and the likelihood-ratio test against the previous level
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
  ## locate the largest score-test departure from strong invariance
  pt <- parameterTable(fits$strong)
  sc <- lavTestScore(fits$strong)$uni
  sc$par1 <- vapply(sc$lhs, nm_of, character(1), pt = pt)
  sc$par2 <- vapply(sc$rhs, nm_of, character(1), pt = pt)
  sc <- sc[order(-sc$X2), ]
  worst <- sub(sprintf("^%s_", v), "", unique(c(sc$par1[1], sc$par2[1])))
  worst <- worst[grepl("^(pre|post)[1-4]_[1-3]$", worst)]   # indicator intercepts only
  cat(sprintf("\n  %s largest score test against strong invariance  %s vs %s, X2 = %.2f, p = %.4f\n",
              lab, sc$par1[1], sc$par2[1], sc$X2[1], sc$p.value[1]))
  ## refit freeing that intercept (if the departure is an intercept at all)
  fpart <- if (length(worst))
    sem(inv_syn(v, "strong", free_int = worst), data = dv,
        missing = "fiml", estimator = "ML") else fits$strong
  ## latent in-session change under strong, and under partial strong when fitted
  rows <- list(lat_mean(fits$strong, "strong", lab))
  if (length(worst)) {
    rows[[2]] <- lat_mean(fpart, paste("partial strong, freeing",
                                       paste(worst, collapse = " and ")), lab)
  } else {
    cat(sprintf("  %s: no indicator-intercept violation, so no partial strong refit\n",
                lab))
  }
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

## ---- 13.7 Part 4: within- and between-person decomposition (main-text Table 1) ----------
hdr("PART 4  Table 1 predictors, hybrid within and between decomposition")

## Helper: the column whose name is sprintf(stem, s)
gcol <- function(stem, s) raw[[sprintf(stem, s)]]

## One row per participant x transition; same definitions as Sections 10 and 11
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
  mutate(in_L = post_L - entry_L,
         in_C = post_C - entry_C,
         ax_L = next_L - post_L,
         ax_C = next_C - post_C)

## Predictors z-scored, outcome in raw units, complete rows
ZC <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
dn <- trans |>
  mutate(across(all_of(ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(ZC))

## The undecomposed model (as in Section 11)
M_rep <- lmer(as.formula(paste("y ~", paste(ZC, collapse = " + "), "+ (1 | pid)")),
              dn, REML = FALSE, control = ctl)

## The reported hybrid (Curran & Bauer, 2011): each appraisal predictor split into the
## participant mean (_btw) and the deviation from it (_wth). The lagged outcome
## (entry_B) stays undecomposed, because within-transforming a lagged outcome over at
## most three transitions produces Nickell bias (shown in 13.9).
FOCAL <- c("in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
dh <- dn |>
  group_by(pid) |>
  mutate(across(all_of(FOCAL), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                .names = "{.col}_{.fn}")) |>
  ungroup()
RHS_h <- paste(c("entry_B", paste0(FOCAL, "_btw"), paste0(FOCAL, "_wth")),
               collapse = " + ")
M_hyb <- lmer(as.formula(paste("y ~", RHS_h, "+ (1 | pid)")), dh,
              REML = FALSE, control = ctl)
## Within-person terms only (for the Mundlak test in 13.8)
M_wth <- lmer(as.formula(paste("y ~ entry_B +",
  paste(paste0(FOCAL, "_wth"), collapse = " + "), "+ (1 | pid)")), dh,
  REML = FALSE, control = ctl)

## Table 1: b, 95% CI, beta = b / SD(outcome) (predictors already z-scored),
## p and BH-adjusted p (the BH column is for reference; Table 1 is unadjusted)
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

## ---- 13.8 Part 4: probability versus cost within each component ---------------------------
## Wald test of b(probability) - b(cost) separately for the between-person and the
## within-person terms of M_hyb (the Discussion's person-level claim needs the
## between-person contrast). Sign: change = post minus pre, so a positive coefficient
## means greater reduction predicts lower next-session anxiety, and a positive
## difference means probability is the stronger predictor (predictive strength, not
## rate of change).
Vh <- as.matrix(vcov(M_hyb))
ch <- summary(M_hyb)$coefficients

## Helper: Wald contrast of coefficient a minus coefficient b of M_hyb; one row
## labelled comp (component) and label (predictor pair)
lvc_one <- function(a, b, comp, label) {
  L <- rep(0, nrow(ch))
  names(L) <- rownames(ch)
  L[a] <- 1
  L[b] <- -1
  est <- sum(L * ch[, "Estimate"])
  se <- sqrt(as.numeric(t(L) %*% Vh %*% L))
  z <- est / se
  data.frame(component = comp, predictor = label, difference = est,
             difference_std = est / ysd, se = se, z = z,
             p = 2 * pnorm(-abs(z)))
}
## Three pairs x two components (between first, then within)
s13_pairs <- list(c("in_L", "in_C", "in-session change"),
                  c("ax_L", "ax_C", "across-session change"),
                  c("entry_L", "entry_C", "pre-speech level"))
s13_suffix <- c(between = "_btw", within = "_wth")
s13_lvc_rows <- list()
for (s13_comp in names(s13_suffix)) {
  for (s13_pr in s13_pairs) {
    s13_lvc_rows[[length(s13_lvc_rows) + 1]] <-
      lvc_one(paste0(s13_pr[1], s13_suffix[[s13_comp]]),
              paste0(s13_pr[2], s13_suffix[[s13_comp]]), s13_comp, s13_pr[3])
  }
}
lvc <- do.call(rbind, s13_lvc_rows)
lvc$p_BH <- p.adjust(lvc$p, "BH")
likelihood_vs_cost_components <- lvc
cat("\n--- Probability minus cost, tested within each component (Wald) ---\n")
cat("    positive = probability is the stronger predictor of next-session anxiety\n")
print(as.data.frame(lvc |> mutate(across(where(is.numeric), ~ round(., 4)))),
      row.names = FALSE)
write.csv(lvc, "csv/v43_likelihood_vs_cost_components.csv", row.names = FALSE)
cat("Wrote csv/v43_likelihood_vs_cost_components.csv\n")

## Mundlak test (are all between-person terms zero?) and collinearity check
zM <- anova(M_wth, M_hyb)
cat(sprintf("Mundlak test, all between-person terms zero: chi2(%d) = %.2f, p = %.3g\n",
            zM$Df[2], zM$Chisq[2], zM$`Pr(>Chisq)`[2]))
cat(sprintf("Largest variance inflation factor among the focal terms: %.2f\n",
            max(car::vif(M_hyb))))

## ---- 13.9 Part 4: diagnostic, decomposing the lagged outcome as well ----------------------
## Diagnostic only, never reported as an estimate: decomposing the lagged outcome
## drives its within-person coefficient negative (the Nickell bias signature).
dh2 <- dn |>
  group_by(pid) |>
  mutate(across(all_of(ZC), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                .names = "{.col}_{.fn}")) |>
  ungroup()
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

## ---- 13.10 Part 5: helper functions for the specificity check -----------------------------
hdr("PART 5  H3 specificity, retention, and attrition on the appraisal predictors")

## Helper: Aim 3 model for clinical-outcome frame d: y ~ time x person-mean predictors
## preds, random intercept per participant
s13_fit_spec <- function(d, preds) {
  lmer(as.formula(paste0("y ~ time_f * (", paste(preds, collapse = " + "),
                         ") + (1 | participant_id)")),
       d, REML = FALSE, control = ctl)
}

## Helper: standardized time x predictor interactions of fit f for outcome o, tagged
## spec = tag; beta = b x person-level SD of the predictor / SD of the outcome (ysd)
s13_grab_spec <- function(f, tag, o, ysd) {
  broom.mixed::tidy(f, effects = "fixed") |>
    filter(grepl("^time_ft.*:(L_|C_|B_)", term)) |>
    transmute(outcome = toupper(o), spec = tag,
              time = sub(":.*", "", sub("^time_f", "", term)),
              mech = sub("^time_ft[0-9]+:", "", term),
              beta = estimate * sd_person_spec[sub("^time_ft[0-9]+:", "", term)] / ysd,
              p = p.value)
}

## ---- 13.11 Part 5: specificity against a state anxiety competitor -------------------------
## State anxiety (x 6) before and after the speech at each session, and each
## participant's mean in-session and across-session change in it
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

## Same standardization as main-text Table 2: predictor SD over participants
## (pred_sd_person, Section 1); the state anxiety competitor scaled the same way
sd_person_spec <- c(pred_sd_person[c("L_in_mean", "C_in_mean",
                                     "L_ax_mean", "C_ax_mean")],
                    B_in_mean = sd(bsam_means$B_in_mean, na.rm = TRUE),
                    B_ax_mean = sd(bsam_means$B_ax_mean, na.rm = TRUE))

## For each clinical outcome: the reported model, and the same model with the two
## state anxiety change means added
s13_spec_rows <- list()
for (s13_o in names(H3SET)) {
  s13_tp <- H3SET[[s13_o]]
  s13_d <- build_outcome_long(s13_o, s13_tp) |>
    left_join(bsam_means, by = "participant_id") |>
    drop_na(y, all_of(PRED4), B_in_mean, B_ax_mean)
  s13_d$time_f <- relevel(factor(s13_d$time_f, levels = s13_tp), ref = "t1")
  s13_ysd <- sd(s13_d$y, na.rm = TRUE)
  s13_spec_rows[[length(s13_spec_rows) + 1]] <- bind_rows(
    s13_grab_spec(s13_fit_spec(s13_d, PRED4), "reported", s13_o, s13_ysd),
    s13_grab_spec(s13_fit_spec(s13_d, c(PRED4, "B_in_mean", "B_ax_mean")),
                  "plus state anxiety change", s13_o, s13_ysd))
}
h3_specificity <- bind_rows(s13_spec_rows)

## BH within outcome over the four appraisal predictors in both specifications, so the
## competitor is a covariate and the family size does not change
h3_specificity <- h3_specificity |>
  group_by(outcome, spec) |>
  mutate(p_BH = ifelse(grepl("^B_", mech), NA_real_,
                       p.adjust(ifelse(grepl("^B_", mech), NA, p), "BH"))) |>
  ungroup()

## Probability interactions side by side, before and after the competitor
lik <- h3_specificity |>
  filter(grepl("^L_", mech)) |>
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
print(as.data.frame(lik |>
  group_by(outcome) |>
  summarise(n = n(), reported = sum(p_BH_reported < .05),
            with_competitor = sum(`p_BH_plus state anxiety change` < .05),
            .groups = "drop")), row.names = FALSE)
cat(sprintf("\nMedian absolute change in a probability beta: %.3f\n",
            median(abs(lik$beta_reported - lik$`beta_plus state anxiety change`))))
banx <- h3_specificity |> filter(grepl("^B_", mech))
cat(sprintf("State anxiety change cells significant  %d of %d\n",
            sum(banx$p < .05), nrow(banx)))

## ---- 13.12 Part 5: retention and attrition ------------------------------------------------
## Participants with a pre-speech PCQ at each session and at the 2-week follow-up
retention <- tibble(
  occasion = c(paste0("t", 1:4), "t5, 2 week follow up"),
  n_pre_speech_PCQ = c(
    vapply(1:4, function(s) sum(!is.na(raw[[sprintf("pcq_pre_likelihood_p%d_total", s)]])),
           integer(1)),
    sum(!is.na(raw$pcq_pre_likelihood_p5_total))))
retention$percent_of_352 <- round(100 * retention$n_pre_speech_PCQ / nrow(raw), 1)
cat("\n--- Retention by occasion ---\n")
print(as.data.frame(retention), row.names = FALSE)

## Completers (pre-speech PCQ at Session 4) against noncompleters on each Aim 3
## appraisal predictor: means, Cohen's d (pooled SD) and Welch t-test p
completed_t4 <- !is.na(raw$pcq_pre_likelihood_p4_total)
pm <- person_means |>
  mutate(completer = completed_t4[match(participant_id, raw$participant_id)])
s13_att_rows <- list()
for (s13_v in PRED4) {
  s13_x <- pm[[s13_v]][pm$completer]
  s13_y <- pm[[s13_v]][!pm$completer]
  s13_nx <- sum(!is.na(s13_x))
  s13_ny <- sum(!is.na(s13_y))
  s13_sp <- sqrt(((s13_nx - 1) * var(s13_x, na.rm = TRUE) +
                  (s13_ny - 1) * var(s13_y, na.rm = TRUE)) / (s13_nx + s13_ny - 2))
  s13_tt <- tryCatch(t.test(s13_x, s13_y), error = function(e) NULL)
  s13_att_rows[[length(s13_att_rows) + 1]] <- tibble(
    predictor = s13_v, n_completer = s13_nx, n_noncompleter = s13_ny,
    m_completer = mean(s13_x, na.rm = TRUE), m_noncompleter = mean(s13_y, na.rm = TRUE),
    d = (mean(s13_x, na.rm = TRUE) - mean(s13_y, na.rm = TRUE)) / s13_sp,
    p = if (is.null(s13_tt)) NA_real_ else s13_tt$p.value)
}
attrition_on_predictors <- bind_rows(s13_att_rows)
cat("\n--- Completers against noncompleters on the H3 appraisal predictors ---\n")
print(as.data.frame(attrition_on_predictors |>
        mutate(across(where(is.numeric), ~ round(., 3)))), row.names = FALSE)

write.csv(h3_specificity, "csv/v43_h3_specificity.csv", row.names = FALSE)
write.csv(retention, "csv/v43_retention.csv", row.names = FALSE)
write.csv(attrition_on_predictors, "csv/v43_attrition_on_predictors.csv",
          row.names = FALSE)

cat("\n\nPART 1 to PART 5 complete. Fourteen CSVs written to csv/.\n")

## ---- 13.13 Summary graph -------------------------------------------------------------------
## Main-text Table 1: standardized between-person (participant mean) and within-person
## (deviation) associations of each appraisal predictor with next-session pre-speech
## state anxiety, with 95% CIs (b and its CI divided by the outcome SD).
s13_plot_df <- as.data.frame(nested_decomposition)
s13_plot_df$lo <- s13_plot_df$ci_low / ysd
s13_plot_df$hi <- s13_plot_df$ci_high / ysd
s13_plot_df$construct <- ifelse(grepl("^PCQ-Probability", s13_plot_df$predictor),
                                "Probability", "Cost")
s13_plot_df$predictor <- factor(sub("^PCQ-", "", s13_plot_df$predictor),
                                levels = rev(sub("^PCQ-", "", LAB)))
s13_plot_df$component <- factor(s13_plot_df$component, levels = c("between", "within"),
                                labels = c("Between-person", "Within-person"))
s13_plot <- ggplot(s13_plot_df, aes(x = predictor, y = beta, ymin = lo, ymax = hi,
                                    colour = construct)) +
  geom_hline(yintercept = 0, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
  geom_pointrange() +
  coord_flip() +
  facet_wrap(~ component) +
  scale_colour_manual(values = PAL_SUMMARY) +
  labs(title = "Section 13: within- and between-person predictors (Table 1)",
       subtitle = "Outcome: next-session pre-speech state anxiety; lagged anxiety controlled",
       x = NULL, y = "Standardized coefficient (95% CI)", colour = "Appraisal") +
  theme_minimal(base_size = 11) +
  theme(panel.spacing = unit(2, "lines"))
save_summary(s13_plot, "S13_table1_within_between.png", width = 9)
rm(s13_plot_df, s13_plot, s13_sens_rows, s13_nm, s13_f, s13_ss, s13_a, s13_bl, s13_bc,
   s13_steps, s13_step_rows, s13_i, s13_z, s13_mod_rows, s13_o, s13_tp, s13_d, s13_m0,
   s13_m1, s13_v, s13_cols, s13_ld, s13_pairs, s13_suffix, s13_lvc_rows, s13_comp,
   s13_pr, s13_spec_rows, s13_ysd, s13_att_rows, s13_x, s13_y, s13_nx, s13_ny, s13_sp,
   s13_tt)


## =============================================================================
## SECTION 14. Function of time, LCM-SR family, between-person component (supplement S4.4, S4.5)
## =============================================================================
## What it does : Three checks on the growth assumptions of the reported panel model
##                (Curran et al., 2014; Bauer & Curran, 2023). (1) Fits a latent curve model
##                to each construct alone and tests whether the panel model's free occasion
##                means could be a straight line. (2) Fits the family of latent curve models
##                with structured residuals (LCM-SR, A to F) and checks admissibility.
##                (3) Reports the random-intercept (between-person) variances and correlations.
## Produces     : csv/v43_function_of_time.csv, csv/v43_latent_occasion_means.csv,
##                csv/v43_lcmsr_family.csv, csv/v43_lcmsr_growth_factors.csv,
##                csv/v43_lcmsr_focal_paths.csv, csv/v43_lcmsr_between_person_variances.csv,
##                csv/v43_lcmsr_between_person_correlations.csv (supplement S4.4, S4.5);
##                v43_additions.rds (read by Section 16)
## Needs        : sem_h2_primary_v43.rds (Section 5): its parcel data, the reported pooled
##                model and the conventional pooled model

## Printed section heading (appears in the console output)
cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 14 - function of time, LCM-SR family, between-person component\n")
cat("## supplement S4.4 and S4.5\n")
cat(strrep("#", 78), "\n", sep = "")

suppressPackageStartupMessages({
  library(lavaan)
  library(dplyr)
  library(tibble)
})
options(width = 130)                       # wide console, so the tables print on one line
if (!dir.exists("csv")) dir.create("csv")

## ---- 14.1 Helper functions for this section -----------------------------------

## Print a section heading framed by two rules of "=".
hdr <- function(txt) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(txt, "\n")
  cat(strrep("=", 78), "\n", sep = "")
}

## Admissibility of a fitted lavaan model, checked before any fit index is read.
## In: a fit. Out: list(ok, why, n_resid, max_resid). Admissible = converged, latent covariance
## matrix positive definite, no negative latent variance, no standardized estimate above one.
diagnose <- function(f) {
  if (!lavInspect(f, "converged")) return(list(ok = FALSE, why = "did not converge"))
  cv <- lavInspect(f, "cov.lv")
  eig <- min(eigen(cv, only.values = TRUE)$values)
  vars <- diag(cv)
  ss <- standardizedSolution(f)
  big <- ss[ss$op %in% c("~", "~~") & abs(ss$est.std) > 1.001 & ss$lhs != ss$rhs, ]
  why <- character(0)
  if (eig < -1e-6) why <- c(why, sprintf("min eigenvalue %.4f", eig))
  if (any(vars < -1e-6)) {
    why <- c(why, sprintf("negative latent variance: %s",
                          paste(names(vars)[vars < -1e-6], collapse = ", ")))
  }
  if (nrow(big)) {
    why <- c(why, sprintf("standardized estimate above one: %s",
                          paste(sprintf("%s with %s = %.2f", big$lhs, big$rhs, big$est.std),
                                collapse = ", ")))
  }
  r <- residuals(f, type = "cor")$cov
  r <- r[lower.tri(r)]
  list(ok = length(why) == 0, why = paste(why, collapse = ", "),
       n_resid = sum(abs(r) > .15), max_resid = max(abs(r)))
}

## lavaan syntax for a second-order latent curve model of ONE construct v ("L", "C" or "B").
## Three parcels per occasion, loadings and intercepts equal over occasions, free occasion
## residual variances, no structured residuals. slope = FALSE: intercept only; TRUE: + linear slope.
uni_syntax <- function(v, slope) {
  s <- c()
  for (t in 1:4) {
    s <- c(s,
           sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", v, t, v, t, v, v, t, v, v, t),
           sprintf("%s%d_1 ~ i%s1*1", v, t, v),
           sprintf("%s%d_2 ~ i%s2*1", v, t, v),
           sprintf("%s%d_3 ~ i%s3*1", v, t, v),
           sprintf("F%s%d ~ 0*1", v, t),
           sprintf("F%s%d ~~ F%s%d", v, t, v, t))
  }
  for (p in 1:3) {
    for (q in combn(1:4, 2, simplify = FALSE)) {
      s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))   # same parcel over time
    }
  }
  s <- c(s,
         paste0("I", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")),
         sprintf("I%s ~ 1", v))
  if (slope) {
    s <- c(s,
           paste0("S", v, " =~ ", paste(sprintf("%d*F%s%d", 0:3, v, 1:4), collapse = " + ")),
           sprintf("S%s ~ 1", v))
  }
  paste(s, collapse = "\n")
}

## lavaan syntax for one member of the three-construct LCM-SR family (same measurement layer
## as the panel model). slope = constructs given a linear slope factor; free_means = TRUE keeps
## the panel model's free occasion means (slope variance only), FALSE puts the means on the
## growth factors (a true LCM-SR). Growth factors never covary with the Session 1 components.
build_lcmsr <- function(slope = character(0), free_means = TRUE) {
  s <- c()
  for (v in V) {
    for (t in 1:4) {
      s <- c(s,
             sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", v, t, v, t, v, v, t, v, v, t),
             sprintf("%s%d_1 ~ i%s1*1", v, t, v),
             sprintf("%s%d_2 ~ i%s2*1", v, t, v),
             sprintf("%s%d_3 ~ i%s3*1", v, t, v),
             sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    }
    for (p in 1:3) {
      for (q in combn(1:4, 2, simplify = FALSE)) {
        s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
      }
    }
    s <- c(s, paste0("I", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    if (v %in% slope) {
      s <- c(s, paste0("S", v, " =~ ",
                       paste(sprintf("%d*F%s%d", 0:3, v, 1:4), collapse = " + ")))
    }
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
  ## growth factors: intercepts of all three, slopes where requested
  ## (paste0("S", character(0)) would return "S", hence the guard)
  sl <- intersect(V, slope)
  gf <- c(paste0("I", V), if (length(sl)) paste0("S", sl) else character(0))
  for (q in combn(gf, 2, simplify = FALSE)) s <- c(s, sprintf("%s ~~ %s", q[1], q[2]))
  for (g in gf) {
    for (b in V) s <- c(s, sprintf("%s ~~ 0*w%s1", g, b))
  }
  ## lagged paths (one label per path, so equal across transitions) and same-session covariances
  for (t in 2:4) {
    for (y in V) {
      s <- c(s, paste0("w", y, t, " ~ ",
                       paste(sprintf("k_%s%s*w%s%d", y, V, V, t - 1), collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE)) {
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
    }
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  paste(s, collapse = "\n")
}

## ---- 14.2 Load the reported panel model and its parcel data ----------------------
## Every model here is fitted to the parcels Section 5 saved, so the measurement layer is the
## one behind main-text Figure 2 and fit statistics are directly comparable.
if (!file.exists("sem_h2_primary_v43.rds"))
  stop("sem_h2_primary_v43.rds not found - run Section 5 first")
P <- readRDS("sem_h2_primary_v43.rds")
d <- P$data                                                # parcels, in baseline-SD units
V <- c("L", "C", "B")                                      # construct codes
NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
CTL <- list(iter.max = 20000, eval.max = 40000)            # optimizer limits for every fit

## ---- 14.3 Part 1a: function of time, one construct at a time ---------------------
hdr("PART 1  The function of time, one construct at a time, then the panel model")

## For each construct: intercept-only against intercept + linear slope, compared by a
## likelihood-ratio test; keep the slope mean and the slope variance (a growth process).
s14_rows <- list()
for (v in V) {
  s14_f0 <- sem(uni_syntax(v, FALSE), data = d, missing = "fiml", estimator = "ML", control = CTL)
  s14_f1 <- sem(uni_syntax(v, TRUE), data = d, missing = "fiml", estimator = "ML", control = CTL)
  s14_lr <- anova(s14_f0, s14_f1)
  s14_pe <- parameterEstimates(s14_f1)
  s14_sv <- s14_pe[s14_pe$op == "~~" & s14_pe$lhs == paste0("S", v) &
                     s14_pe$rhs == paste0("S", v), ]       # slope variance
  s14_sm <- s14_pe[s14_pe$op == "~1" & s14_pe$lhs == paste0("S", v), ]   # slope mean
  s14_rows[[length(s14_rows) + 1]] <- data.frame(
    construct = NM[v],
    cfi_intercept_only = fitMeasures(s14_f0, "cfi"),
    srmr_intercept_only = fitMeasures(s14_f0, "srmr"),
    cfi_with_slope = fitMeasures(s14_f1, "cfi"),
    srmr_with_slope = fitMeasures(s14_f1, "srmr"),
    lrt_chisq = s14_lr$`Chisq diff`[2], lrt_df = s14_lr$`Df diff`[2],
    lrt_p = s14_lr$`Pr(>Chisq)`[2],
    slope_mean = s14_sm$est, slope_variance = s14_sv$est,
    slope_var_se = s14_sv$se, slope_var_p = s14_sv$pvalue,
    admissible = diagnose(s14_f1)$ok, row.names = NULL)
}
function_of_time <- do.call(rbind, s14_rows)
rm(s14_rows, s14_f0, s14_f1, s14_lr, s14_pe, s14_sv, s14_sm, v)

cat("\n--- Second order latent curve model per construct, four pre speech occasions ---\n")
print(function_of_time |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
cat("\nAll three constructs carry a declining mean and reliable slope variance when\n")
cat("fitted alone, so a growth process is present and the question is whether the\n")
cat("panel model already accommodates it.\n")

## ---- 14.4 Part 1b: latent occasion means of the reported panel model -------------
## The panel model estimates a free latent mean at every occasion (Session 1 fixed at 0), so
## the mean trajectory takes whatever shape the data have. `increment` = change from the
## previous session, which a linear slope would force to be equal.
FP <- P$fit_pooled                                         # the reported model (Figure 2)
s14_pe <- parameterEstimates(FP)
s14_m <- s14_pe[s14_pe$op == "~1" & grepl("^F[LCB][1-4]$", s14_pe$lhs), ]   # occasion means
s14_rows <- list()
for (v in V) {
  s14_s <- s14_m[substr(s14_m$lhs, 2, 2) == v, ]
  s14_s <- s14_s[order(substr(s14_s$lhs, 3, 3)), ]         # Sessions 1-4 in order
  s14_rows[[length(s14_rows) + 1]] <- data.frame(
    construct = NM[v], occasion = 1:4, latent_mean = s14_s$est, se = s14_s$se,
    increment = c(NA, diff(s14_s$est)), row.names = NULL)
}
wave_means <- do.call(rbind, s14_rows)
rm(s14_pe, s14_m, s14_rows, s14_s, v)

cat("\n--- Latent occasion means from the model behind main-text Figure 2 ---\n")
cat("    (baseline SD units, Session 1 fixed at zero for identification)\n")
print(wave_means |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)

## ---- 14.5 Part 1c: would a straight line do as well? ----------------------------
## Refit the reported model with each construct's three free occasion means constrained to a
## line through the Session 1 origin (mean at Session t = (t - 1) x mean at Session 2), the
## mean structure a linear LCM-SR imposes: two degrees of freedom per construct.
## First the pooled syntax, built from Section 5's syntax exactly as Section 5 builds it.
syn_pooled <- gsub("k(T[123]|AR12)_", "kALL_", P$syntax)
linear_mean_syntax <- syn_pooled
for (v in V) {
  for (t in 2:4) {
    ## label the free mean of occasion t, e.g. "FL2 ~ 1" becomes "FL2 ~ aL2*1"
    linear_mean_syntax <- sub(sprintf("F%s%d ~ 1(?![0-9*])", v, t),
                              sprintf("F%s%d ~ a%s%d*1", v, t, v, t),
                              linear_mean_syntax, perl = TRUE)
  }
  linear_mean_syntax <- paste0(linear_mean_syntax,
                               sprintf("\na%s3 == 2*a%s2\na%s4 == 3*a%s2", v, v, v, v))
}
rm(v, t)
fit_linear_mean <- sem(linear_mean_syntax, data = d, missing = "fiml",
                       estimator = "ML", control = CTL)
lrt_linear_mean <- anova(FP, fit_linear_mean)              # free means against linear means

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

## ---- 14.6 Part 2: fit the LCM-SR family A to F ----------------------------------
hdr("PART 2  Latent curve models with structured residuals on the same four occasions")

## A is the pooled panel model in its conventional form (no growth factor covaries with a
## Session 1 component), so A to F differ only in their growth structure.
## B, C: LCM-SR proper (growth factors carry the means; Curran et al., 2014).
## D, E, F: the panel model's free occasion means plus slope variance only, which separates
## individual differences in rate of change from mean change (Falkenstrom et al., 2026).
SPECS <- list(
  A = list(lab = "A  Panel model, random intercepts only (conventional)", slope = character(0), free_means = TRUE),
  B = list(lab = "B  LCM-SR, linear slope on all three",              slope = V,            free_means = FALSE),
  C = list(lab = "C  LCM-SR, linear slope on probability only",        slope = "L",          free_means = FALSE),
  D = list(lab = "D  Panel model plus slope variance, all three",     slope = V,            free_means = TRUE),
  E = list(lab = "E  Panel model plus slope variance, probability",    slope = "L",          free_means = TRUE),
  F = list(lab = "F  Panel model plus slope variance, anxiety",       slope = "B",          free_means = TRUE))

## Loop over the six specifications; keep each converged fit and one row of fit indices and
## admissibility per specification (a row of NAs if it did not converge).
lcmsr_fits <- list()
s14_rows <- list()
for (nm in names(SPECS)) {
  s14_sp <- SPECS[[nm]]
  s14_f <- try(sem(build_lcmsr(s14_sp$slope, s14_sp$free_means), data = d, missing = "fiml",
                   estimator = "ML", control = CTL), silent = TRUE)
  if (inherits(s14_f, "try-error") || !lavInspect(s14_f, "converged")) {
    s14_rows[[nm]] <- data.frame(spec = nm, model = s14_sp$lab, chisq = NA, df = NA, cfi = NA,
                                 rmsea = NA, srmr = NA, bic = NA, admissible = "no",
                                 note = "did not converge", row.names = NULL)
    next
  }
  lcmsr_fits[[nm]] <- s14_f
  s14_dg <- diagnose(s14_f)
  s14_fm <- fitMeasures(s14_f, c("chisq", "df", "cfi", "rmsea", "srmr", "bic"))
  s14_rows[[nm]] <- data.frame(spec = nm, model = s14_sp$lab, chisq = s14_fm[["chisq"]],
                               df = s14_fm[["df"]], cfi = s14_fm[["cfi"]],
                               rmsea = s14_fm[["rmsea"]], srmr = s14_fm[["srmr"]],
                               bic = s14_fm[["bic"]],
                               admissible = ifelse(s14_dg$ok, "yes", "no"),
                               note = s14_dg$why, row.names = NULL)
}
lcmsr_table <- do.call(rbind, s14_rows)                    # one row per specification
rm(s14_rows, s14_sp, s14_f, s14_dg, s14_fm, nm)

## ---- 14.7 Check that A reproduces Section 5's conventional pooled model -----------
stopifnot(!is.null(lcmsr_fits$A))
FPc <- P$fit_conventional
cat(sprintf("\nCheck. Specification A against the saved conventional pooled model: log likelihood %.4f and %.4f\n",
            as.numeric(logLik(lcmsr_fits$A)), as.numeric(logLik(FPc))))
stopifnot(abs(as.numeric(logLik(lcmsr_fits$A)) - as.numeric(logLik(FPc))) < 1e-3)
cat("Specification A reproduces it, so every row below shares one measurement layer.\n")

cat("\n--- Fit and admissibility, identical observed data throughout ---\n")
print(lcmsr_table |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)

## ---- 14.8 Growth factor variances ----------------------------------------------
## Loop over the converged specifications that have a slope; collect the intercept and slope
## factor variances.
cat("\n--- Growth factor variances wherever they were estimated ---\n")
s14_rows <- list()
for (nm in names(lcmsr_fits)) {
  if (!length(SPECS[[nm]]$slope)) next                     # A has no growth factors
  s14_pe <- parameterEstimates(lcmsr_fits[[nm]])
  s14_g <- s14_pe[s14_pe$op == "~~" & s14_pe$lhs == s14_pe$rhs &
                    grepl("^[IS][LCB]$", s14_pe$lhs), ]
  s14_rows[[length(s14_rows) + 1]] <- data.frame(
    spec = nm, factor = s14_g$lhs,
    meaning = ifelse(substr(s14_g$lhs, 1, 1) == "I", "intercept", "slope"),
    construct = NM[substr(s14_g$lhs, 2, 2)],
    variance = s14_g$est, se = s14_g$se, p = s14_g$pvalue, row.names = NULL)
}
lcmsr_growth <- do.call(rbind, s14_rows)
rm(s14_rows, s14_pe, s14_g, nm)
print(lcmsr_growth |> mutate(across(where(is.numeric), ~ round(., 4))), row.names = FALSE)

## ---- 14.9 Focal paths: appraisal at one session to anxiety at the next -------------
## Loop over the converged specifications; collect the standardized probability -> anxiety
## (k_BL) and cost -> anxiety (k_BC) paths, first occurrence of each label.
cat("\n--- Focal within-person paths, appraisal at one session to anxiety at the next ---\n")
s14_rows <- list()
for (nm in names(lcmsr_fits)) {
  s14_ss <- standardizedSolution(lcmsr_fits[[nm]])
  s14_a <- s14_ss[s14_ss$label %in% c("k_BL", "k_BC") & s14_ss$op == "~", ]
  s14_a <- s14_a[!duplicated(s14_a$label), ]
  s14_rows[[length(s14_rows) + 1]] <- data.frame(
    spec = nm,
    admissible = lcmsr_table$admissible[match(nm, lcmsr_table$spec)],
    path = c(k_BL = "Probability to anxiety", k_BC = "Cost to anxiety")[s14_a$label],
    beta = s14_a$est.std, se = s14_a$se, ci_lower = s14_a$ci.lower, ci_upper = s14_a$ci.upper,
    p = s14_a$pvalue, row.names = NULL)
}
lcmsr_focal <- do.call(rbind, s14_rows)
rm(s14_rows, s14_ss, s14_a, nm)
print(lcmsr_focal |> mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
cat("\nThe estimate in the inadmissible specifications is not a different finding.\n")
cat("Its standard error is several times larger, which is what an unidentified\n")
cat("between-person structure produces.\n")

write.csv(lcmsr_table,  "csv/v43_lcmsr_family.csv", row.names = FALSE)
write.csv(lcmsr_growth, "csv/v43_lcmsr_growth_factors.csv", row.names = FALSE)
write.csv(lcmsr_focal,  "csv/v43_lcmsr_focal_paths.csv", row.names = FALSE)

## ---- 14.10 Part 3: the between-person half of the reported model ------------------
## Random-intercept variances (unstandardized) and their correlations (standardized), read
## from the model behind main-text Figure 2.
hdr("PART 3  The between-person half of the reported model")

s14_pe <- parameterEstimates(FP)
s14_ss <- standardizedSolution(FP)
s14_v <- s14_pe[s14_pe$op == "~~" & s14_pe$lhs == s14_pe$rhs & grepl("^RI[LCB]$", s14_pe$lhs), ]
s14_r <- s14_ss[s14_ss$op == "~~" & grepl("^RI[LCB]$", s14_ss$lhs) &
                  grepl("^RI[LCB]$", s14_ss$rhs) & s14_ss$lhs != s14_ss$rhs, ]
between_person <- list(
  variances = data.frame(construct = NM[substr(s14_v$lhs, 3, 3)], variance = s14_v$est,
                         se = s14_v$se, p = s14_v$pvalue, row.names = NULL),
  correlations = data.frame(
    pair = paste(NM[substr(s14_r$lhs, 3, 3)], "with", NM[substr(s14_r$rhs, 3, 3)]),
    r = s14_r$est.std, se = s14_r$se, ci_lower = s14_r$ci.lower, ci_upper = s14_r$ci.upper,
    p = s14_r$pvalue, row.names = NULL))
rm(s14_pe, s14_ss, s14_v, s14_r)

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

## ---- 14.11 Save the results for the Results checklist (Section 16) -----------------
saveRDS(list(function_of_time = function_of_time, wave_means = wave_means,
             lrt_linear_mean = lrt_linear_mean, lcmsr_table = lcmsr_table,
             lcmsr_growth = lcmsr_growth, lcmsr_focal = lcmsr_focal,
             between_person = between_person),
        "v43_additions.rds")

cat("\n\nPART 1 to PART 3 complete. Seven CSVs written to csv/ and v43_additions.rds saved.\n")

## ---- 14.12 Summary graph ----------------------------------------------------------
## Appraisal -> next-session anxiety (standardized, 95% CI) in each specification A to F.
## Filled points = admissible solutions; open points = inadmissible (wide intervals).
s14_plot_df <- lcmsr_focal
s14_plot_df$appraisal <- ifelse(s14_plot_df$path == "Probability to anxiety", "Probability", "Cost")
s14_plot_df$spec_label <- factor(vapply(SPECS[s14_plot_df$spec], `[[`, character(1), "lab"),
                                 levels = rev(vapply(SPECS, `[[`, character(1), "lab")))
s14_plot_df$admissible <- factor(s14_plot_df$admissible, levels = c("yes", "no"))
s14_plot <- ggplot(s14_plot_df, aes(x = beta, y = spec_label, colour = appraisal)) +
  geom_vline(xintercept = 0, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
  geom_linerange(aes(xmin = ci_lower, xmax = ci_upper),
                 position = position_dodge(width = 0.5)) +
  geom_point(aes(shape = admissible), size = 2.5, fill = "white",
             position = position_dodge(width = 0.5)) +
  scale_colour_manual(values = PAL_SUMMARY[c("Probability", "Cost")], name = "Predictor") +
  scale_shape_manual(values = c(yes = 16, no = 21), name = "Admissible", drop = FALSE) +
  labs(title = "LCM-SR family: appraisal to next-session state anxiety",
       subtitle = "Standardized lagged path with 95% CI, by specification (supplement S4.4)",
       caption = "Specifications that did not converge have no estimate and are not shown.",
       x = "Standardized path (beta)", y = NULL) +
  theme_minimal(base_size = 11)
save_summary(s14_plot, "S14_lcmsr_family_focal_paths.png", width = 9, height = 5)
rm(s14_plot_df, s14_plot)


## =============================================================================
## SECTION 15. Missing-data mechanism and the complete-case sample (supplement S17.1, Table S20)
## =============================================================================
## What it does : (1) Tests whether missingness looks completely at random (MCAR) with the
##                nonparametric test of Jamshidian et al. (2014), per repeated-measure family,
##                over 100 imputations. (2) Writes the complete-case sample: every participant
##                who ever chose the cartoon audience (Sessions 2-4) removed.
## Produces     : csv/mcar_tests.csv (supplement Table S20), csv/no_cartoon_baseline_comparison.csv,
##                csv/no_cartoon_counts.csv, data/pcq_analysis_no_cartoon.csv (input of the
##                complete-case second pass, see the header)
## Needs        : data file only
## Skipped when PCQ_SENSITIVITY is set, so that the second pass never filters the filtered file.

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 15 - missing-data mechanism and the complete-case sample\n")
cat("## MCAR tests (supplement Table S20) and data/pcq_analysis_no_cartoon.csv\n")
cat(strrep("#", 78), "\n", sep = "")


if (nzchar(Sys.getenv("PCQ_SENSITIVITY"))) {
  cat("\nSection 15 skipped: PCQ_SENSITIVITY is set, so this is the complete-case pass.\n")
} else {
## ---- Everything from here to "end Section 15 guard" runs on the first pass only ----

## How to read the tests. The nonparametric test asks whether the observed data are
## homoscedastic across missing-data patterns. The Hawkins test, returned beside it, tests MCAR
## and multivariate normality jointly, so it is expected to reject on these nonnormal scales.
## One run depends on the imputation seed, so each test is repeated over 100 imputations and the
## median p is reported. The test compares observed data only: it cannot detect missingness
## that depends on the unobserved values (MNAR), such as choosing the cartoon audience, which is
## why Part 2 builds the complete-case sample.

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
})
if (!requireNamespace("MissMech", quietly = TRUE))
  stop("install MissMech first: install.packages('MissMech')")

## ---- 15.1 Helper functions for this section -----------------------------------
## Print a heading framed by two rules of "=".
hdr_mm <- function(t) {
  cat("\n", strrep("=", 78), "\n", sep = "")
  cat(t, "\n")
  cat(strrep("=", 78), "\n", sep = "")
}

## ---- 15.2 Read the data file ------------------------------------------------------
data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
raw_mm <- read_csv(data_path, show_col_types = FALSE)
if (!dir.exists("csv")) dir.create("csv")

## ---- 15.3 Part 1: nonparametric MCAR test per measure family -----------------------
hdr_mm("PART 1  Jamshidian and Jalal nonparametric MCAR test, by measure family")

## The repeated-measure families the paper analyzes, each a set of columns tested jointly.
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

## Loop over the families in this order (the imputation seed is fixed at 110 for each test);
## collect the median p, its 2.5-97.5% range over the 100 imputations, and the % rejecting.
s15_rows <- list()
for (nm in names(mcar_families)) {
  s15_cols <- mcar_families[[nm]]
  stopifnot(all(s15_cols %in% names(raw_mm)))
  s15_y <- as.matrix(raw_mm[, s15_cols])
  s15_o <- MissMech::TestMCARNormality(data = s15_y, imputation.number = 100, seed = 110)
  s15_rows[[length(s15_rows) + 1]] <- data.frame(
    family = nm, k_variables = length(s15_cols),
    n_analyzed = nrow(s15_o$analyzed.data), n_patterns = s15_o$g,
    np_p_median = median(s15_o$pnormality),
    np_p_lo = unname(quantile(s15_o$pnormality, .025)),
    np_p_hi = unname(quantile(s15_o$pnormality, .975)),
    np_pct_reject = 100 * mean(s15_o$pnormality < .05),
    hawkins_p_median = median(s15_o$pvalcomb))
}
mcar_tests <- do.call(rbind, s15_rows)
rm(s15_rows, s15_cols, s15_y, s15_o, nm)

print(mcar_tests |>
        mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
write.csv(mcar_tests, "csv/mcar_tests.csv", row.names = FALSE)

## ---- 15.4 Summarise the MCAR tests ---------------------------------------------------
.rej <- mcar_tests$family[mcar_tests$np_p_median < .05]   # families whose median p < .05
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

## ---- 15.5 Part 2: who ever chose the cartoon audience --------------------------------
hdr_mm("PART 2  Complete-case sample for the cartoon-audience sensitivity")

## From Session 2 on, a participant could view a cartoon audience instead of giving a speech,
## and the speech-linked PCQ and BSAM were then not given. A 0 in an audience-choice column
## marks a cartoon session. Sessions 2-4 only, as in Section 1: every participant gave a
## Session 1 speech (all 40 Session 1 zeros have complete PCQ, BSAM and PANAS-PA).
cartoon_cols_mm <- c("audience_choice_p2", "audience_choice_p3",
                     "audience_choice_baseline_p4")
stopifnot(all(cartoon_cols_mm %in% names(raw_mm)))
n_uses_mm <- rowSums(sapply(cartoon_cols_mm, function(col)
  !is.na(raw_mm[[col]]) & raw_mm[[col]] == 0))             # cartoon sessions per participant
keep_mm <- n_uses_mm == 0                                  # never chose the cartoon audience

cat(sprintf("Full sample                      %d\n", nrow(raw_mm)))
cat(sprintf("Ever chose the cartoon audience  %d (%.1f%%)\n",
            sum(!keep_mm), 100 * mean(!keep_mm)))
cat(sprintf("Retained for the sensitivity     %d\n", sum(keep_mm)))
cat("Uses per excluded participant:   ")
cat(paste(names(table(n_uses_mm[!keep_mm])),
          as.integer(table(n_uses_mm[!keep_mm])), sep = " x ", collapse = ", "), "\n")

## ---- 15.6 Are the excluded participants a selected group? --------------------------
## Baseline (Session 1) scores, retained against excluded: Welch t test and pooled-SD d.
base_vars_mm <- c("PCQ-Probability" = "pcq_pre_likelihood_p1_total",
                  "PCQ-Cost"       = "pcq_pre_consequences_p1_total",
                  "State anxiety"  = "bsam_pre_speech_total_p1",
                  "Positive affect" = "panas_pre_total_p1",
                  "BFOES"   = "bfoes_total_p1", "PSAS" = "psas_total_p1",
                  "LSAS-SR" = "lsas_total_p1",  "OASIS" = "oasis_total_p1")
## Loop over the baseline measures; one row of means, SDs, d and p per measure.
s15_rows <- list()
for (nm in names(base_vars_mm)) {
  s15_v <- raw_mm[[base_vars_mm[[nm]]]]
  s15_a <- s15_v[keep_mm]                                  # retained
  s15_b <- s15_v[!keep_mm]                                 # excluded
  s15_a <- s15_a[!is.na(s15_a)]
  s15_b <- s15_b[!is.na(s15_b)]
  s15_tt <- t.test(s15_a, s15_b)
  s15_sp <- sqrt(((length(s15_a) - 1) * var(s15_a) + (length(s15_b) - 1) * var(s15_b)) /
                   (length(s15_a) + length(s15_b) - 2))   # pooled SD
  s15_rows[[length(s15_rows) + 1]] <- data.frame(
    measure = nm, n_retained = length(s15_a), n_excluded = length(s15_b),
    m_retained = mean(s15_a), sd_retained = sd(s15_a),
    m_excluded = mean(s15_b), sd_excluded = sd(s15_b),
    d = (mean(s15_a) - mean(s15_b)) / s15_sp, p = s15_tt$p.value)
}
no_cartoon_baseline <- do.call(rbind, s15_rows)
rm(s15_rows, s15_v, s15_a, s15_b, s15_tt, s15_sp, nm)

cat("\nBaseline comparison, retained versus excluded (Welch t, pooled-SD d):\n")
print(no_cartoon_baseline |>
        mutate(across(where(is.numeric), ~ round(., 3))), row.names = FALSE)
write.csv(no_cartoon_baseline, "csv/no_cartoon_baseline_comparison.csv",
          row.names = FALSE)

## ---- 15.7 Write the complete-case data file and the counts ---------------------------
## Written next to the data file in use, so the second pass can read it from there.
out_mm <- file.path(dirname(data_path), "pcq_analysis_no_cartoon.csv")
write_csv(raw_mm[keep_mm, ], out_mm)
write.csv(data.frame(n_full = nrow(raw_mm), n_excluded = sum(!keep_mm),
                     n_retained = sum(keep_mm)),
          "csv/no_cartoon_counts.csv", row.names = FALSE)
cat(sprintf("\nWrote %s (%d rows).\n", out_mm, sum(keep_mm)))
cat("Wrote csv/mcar_tests.csv, csv/no_cartoon_counts.csv and",
    "csv/no_cartoon_baseline_comparison.csv\n")
cat("\nTo produce the sensitivity comparison, see the recipe in this file's header.\n")

## ---- 15.8 Summary graph ----------------------------------------------------------
## Median p of the nonparametric MCAR test per family, with its range over the 100
## imputations (2.5th-97.5th percentile). Points right of the dashed line (p = .05) do not
## reject MCAR.
s15_plot_df <- mcar_tests
s15_plot_df$family <- factor(s15_plot_df$family, levels = rev(mcar_tests$family))
s15_plot_df$construct <- ifelse(grepl("^PCQ-Probability", mcar_tests$family), "Probability",
                         ifelse(grepl("^PCQ-Cost", mcar_tests$family), "Cost",
                         ifelse(grepl("^State anxiety", mcar_tests$family), "State anxiety",
                         ifelse(grepl("^Positive affect", mcar_tests$family), "Positive affect",
                                "Neutral"))))
s15_plot <- ggplot(s15_plot_df, aes(x = np_p_median, y = family, colour = construct)) +
  geom_vline(xintercept = .05, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
  geom_linerange(aes(xmin = np_p_lo, xmax = np_p_hi)) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = PAL_SUMMARY, guide = "none") +
  scale_x_continuous(limits = c(0, 1), breaks = c(0, .05, .25, .5, .75, 1)) +
  labs(title = "Missing-data mechanism: nonparametric MCAR test by measure family",
       subtitle = sprintf(paste0("Median p over 100 imputations with 2.5-97.5%% range\n",
                                 "Complete-case sample: %d of %d participants retained"),
                          sum(keep_mm), nrow(raw_mm)),
       x = "p value (Jamshidian-Jalal test; dashed line at .05)", y = NULL) +
  theme_minimal(base_size = 11)
save_summary(s15_plot, "S15_mcar_tests.png", width = 9, height = 5)
rm(s15_plot_df, s15_plot)


}  ## end Section 15 guard


## =============================================================================
## SECTION 16. Results checklist (every value quoted in the Results)
## =============================================================================
## What it does : Recomputes every value the Results section quotes from the saved fits and
##                CSVs of this run and prints it beside the sentence it belongs to. Aim 1
##                values are printed by Section 1 and the single-appraisal values by Section 18.
## Produces     : console output only (plus the summary graph)
## Needs        : cfa_pcq_dimensionality.rds (Section 2), sem_h2_primary_v43.rds (Section 5),
##                h2_nested_build.rds (Section 6), csv/v43_table1c_decomposition.csv (Section 13),
##                sem_latent_riclpm_fit.rds (Section 3), sem_h2_unique_variance_check.rds
##                (Section 8), v43_additions.rds (Section 14), analytic_sample and
##                COND_SUMMARY (Section 9), table_S10_h3 (Section 11), csv/mcar_tests.csv and
##                csv/no_cartoon_counts.csv (Section 15). A missing input is skipped with a note.

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 16 - RESULTS CHECKLIST\n")
cat("## every value quoted in the Results, recomputed beside its claim\n")
cat(strrep("#", 78), "\n", sep = "")

cat("\n\n", strrep("=", 78), "\n", sep = "")
cat("RESULTS CHECKLIST - recomputed values for each claim in the Results\n")
cat(strrep("=", 78), "\n", sep = "")

suppressPackageStartupMessages(library(lavaan))

## ---- 16.1 Helper functions for this section -----------------------------------
## Print one checklist entry: where it is in the paper, the claim, and the recomputed value.
say <- function(where, claim, value)
  cat(sprintf("\n[%s]\n  %s\n  -> %s\n", where, claim, value))

## A path of the four-construct model, as "beta = x, p = y". In: the table of lagged paths
## `a` (standardized solution, one row per label) and a label such as "k_BL".
s16_path <- function(a, lab) {
  i <- match(lab, a$label)
  sprintf("beta = %.3f, p = %.3f", a$est.std[i], a$pvalue[i])
}

## A labelled path of a fitted model, as "beta = x, p = y" ("n/a" if the label is absent).
s16_pick <- function(fit, lab) {
  s <- standardizedSolution(fit)
  i <- match(lab, s$label)
  if (is.na(i)) "n/a" else sprintf("beta = %.3f, p = %.3f", s$est.std[i], s$pvalue[i])
}

## ---- 16.2 PCQ dimensionality at nine occasions (Section 2) -------------------------
if (file.exists("cfa_pcq_dimensionality.rds")) {
  CF <- readRDS("cfa_pcq_dimensionality.rds")
  C <- CF$mlr$fit                                          # one row per occasion, MLR
  W <- CF$wlsmv$fit                                        # one row per occasion, WLSMV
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

## ---- 16.3 Aim 2 primary: three-construct model, lagged paths pooled (Section 5) ----
if (file.exists("sem_h2_primary_v43.rds")) {
  P <- readRDS("sem_h2_primary_v43.rds")
  NM16 <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")
  ## model fit
  fm <- fitMeasures(P$fit_pooled, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
  say("Aim 2, para 1", "fit of the reported model (lagged paths equal across transitions)",
      sprintf("chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f",
              fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["tli"]],
              fm[["rmsea"]], fm[["srmr"]]))
  ## initial-condition and pooling tests, and AIC/BIC per specification
  it <- P$ic_tests
  say("Aim 2, para 1; supplement S11", "initial-condition and pooling tests",
      paste(sprintf("%s: chi2(%d) = %.2f, p = %.4f", it$test, it$df, it$chisq, it$p),
            collapse = "\n     "))
  im <- P$ic_models
  say("Aim 2, para 1; supplement S11, Table S13", "AIC and BIC by specification",
      paste(sprintf("%s: AIC %.2f, BIC %.2f%s", im$model, im$aic, im$bic,
                    ifelse(im$admissible, "", " (INADMISSIBLE)")), collapse = "\n     "))
  ## lagged paths held equal on the standardized scale instead
  if (!is.null(P$std_eq))
    say("Supplement S11", "lagged paths held equal on the standardized scale instead",
        paste(sprintf("%s: chi2(%s) = %.2f, AIC %.2f, admissible %s", P$std_eq$solution,
                      P$std_eq$df, P$std_eq$chisq, P$std_eq$aic, P$std_eq$admissible),
              collapse = "\n     "))
  ## indirect path cost -> probability -> anxiety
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
  ## random intercept with its own Session 1 within-person component
  ic <- P$ic_cov[P$ic_cov$model == "A, pooled (reported)", ]
  say("Aim 2, para 1; Figure 2 note",
      "random intercept with its own Session 1 within-person component (standardized)",
      paste(sprintf("%s r = %.3f (p = %.4f)", ic$random_intercept, ic$r, ic$p), collapse = "; "))
  ## same-session associations, range over the four sessions per pair of constructs
  a <- P$blockA
  say("Aim 2, para 1; Figure 2", "same-session associations, range across sessions",
      paste(vapply(split(a, paste(a$construct_1, "-", a$construct_2)), function(z)
        sprintf("%s: %.3f to %.3f (largest p = %.4f)",
                paste(z$construct_1[1], "-", z$construct_2[1]), min(z$r), max(z$r), max(z$p)),
        character(1)), collapse = "\n     "))
  ## pooled lagged paths: standardized (kp) beside unstandardized (pu), matched on label
  kp <- P$pooled
  pu <- parameterEstimates(P$fit_pooled)
  pu <- pu[match(kp$label, pu$label), ]
  say("Aim 2, para 2; Figure 2",
      "pooled lagged paths: beta standardized at t1->t2 (p); unstandardized b [95% CI] (p)",
      paste(sprintf("%s -> %s: beta = %.3f (p = %.4f); b = %.2f [%.2f, %.2f] (p = %.4f)",
                    NM16[substr(kp$label, 7, 7)], NM16[substr(kp$label, 6, 6)], kp$est.std,
                    kp$pvalue, pu$est, pu$ci.lower, pu$ci.upper, pu$pvalue),
            collapse = "\n     "))
  ## Wald tests and random-intercept variances
  w <- P$wald_pooled
  say("Aim 2, para 2", "Wald tests on the reported model",
      paste(sprintf("%s: chi2(%d) = %.2f, p = %.4f", w$test, w$df, w$chisq, w$p),
            collapse = "\n     "))
  say("Figure 2", "random-intercept variances (unstandardized)",
      paste(sprintf("%s %.3f (p = %.4f)", NM16[substr(P$ri_var$lhs, 3, 3)], P$ri_var$est,
                    P$ri_var$pvalue), collapse = "; "))
  ## appraisal -> next-session anxiety in the transition-specific model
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

## ---- 16.4 Aim 2, second part: nested multilevel models (Section 6) -------------------
if (file.exists("h2_nested_build.rds")) {
  NB <- readRDS("h2_nested_build.rds")
  say("Aim 2, selected multilevel model (supplement S10)", "nested model comparison",
      paste(sprintf("%s AIC %.1f BIC %.1f", NB$comparison$step,
                    NB$comparison$AIC, NB$comparison$BIC), collapse = "; "))
  t <- NB$best_table
  say("Aim 2, selected multilevel model (supplement S10)", "selected model coefficients",
      paste(sprintf("%s b = %.3f (p = %.4f)", t$term, t$b, t$p), collapse = "; "))
} else cat("\n  (h2_nested_build.rds not found - run Section 6)\n")

## ---- 16.5 Main-text Table 1: within- and between-person components (Section 13) ------
## The standardized coefficients of the hybrid model are main-text Table 1.
if (file.exists("csv/v43_table1c_decomposition.csv")) {
  DC <- read.csv("csv/v43_table1c_decomposition.csv", stringsAsFactors = FALSE)
  DC$predictor <- trimws(gsub("\\s+", " ", DC$predictor))  # collapse repeated spaces
  for (cmp in c("between", "within")) {
    z <- DC[DC$component == cmp, ]
    say("Aim 2, Table 1", sprintf("%s-person standardized coefficients", cmp),
        paste(sprintf("%s beta = %.3f (p = %.4f)", z$predictor, z$beta, z$p),
              collapse = "; "))
  }
} else cat("\n  (csv/v43_table1c_decomposition.csv not found - run Section 13)\n")

## ---- 16.6 Aim 2 companion: four-construct model with positive affect (Section 3) -----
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

  ## lagged paths, first occurrence of each label
  ss <- standardizedSolution(f)
  a <- ss[grepl("^k_", ss$label) & ss$op == "~", ]
  a <- a[!duplicated(a$label), ]
  s16_where <- "Aim 2, para 2 (four-construct companion; Figure S2)"
  say(s16_where, "probability -> next-session state anxiety", s16_path(a, "k_BL"))
  say(s16_where, "probability -> next-session positive affect", s16_path(a, "k_PL"))
  say(s16_where, "state anxiety -> next-session probability", s16_path(a, "k_LB"))
  say(s16_where, "positive affect -> next-session probability", s16_path(a, "k_LP"))
  say(s16_where, "cost -> next-session state anxiety", s16_path(a, "k_BC"))
  say(s16_where, "cost -> next-session positive affect", s16_path(a, "k_PC"))
  say(s16_where, "probability <-> cost reciprocal coupling",
      paste(s16_path(a, "k_CL"), "|", s16_path(a, "k_LC")))
  ## Wald tests of THIS four-construct model. The Wald chi2(1) the Results quote for
  ## probability vs anxiety comes from the three-construct model (16.3).
  w <- lavTestWald(f, constraints = "k_BL == k_LB")
  say("Aim 2, companion model", "asymmetry, probability <-> anxiety (four constructs)",
      sprintf("Wald chi2(%d) = %.2f, p = %.3f", w$df, w$stat, w$p.value))
  wpred <- lavTestWald(f, constraints = "k_BL == k_BP")
  say("Aim 2, para 2",
      "probability vs positive affect predicting next-session anxiety",
      sprintf("Wald chi2(%d) = %.2f, p = %.4f", wpred$df, wpred$stat, wpred$p.value))
} else cat("\n  (sem_latent_riclpm_fit.rds not found - run Section 3)\n")

## ---- 16.7 Aim 2 drop-one test (Section 8) ---------------------------------------------
if (file.exists("sem_h2_unique_variance_check.rds")) {
  u <- readRDS("sem_h2_unique_variance_check.rds")
  say("Aim 2, supplement S4.2", "cost -> next-session anxiety, probability REMOVED",
      s16_pick(u$cost_only, "k_BC"))
  say("Aim 2, supplement S4.2", "probability -> next-session anxiety, cost REMOVED",
      s16_pick(u$lik_only, "k_BL"))
  say("Aim 2, supplement S4.2", "probability -> next-session anxiety, both present",
      s16_pick(u$both, "k_BL"))
} else cat("\n  (sem_h2_unique_variance_check.rds not found - run Section 8)\n")

## ---- 16.8 Function of time, LCM-SR family, between-person component (Section 14) ----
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

## ---- 16.9 Analytic sample and condition sensitivity (Sections 9 and 11) ---------------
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

## ---- 16.10 Missing-data mechanism and complete-case sample (Section 15) -----------------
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

## ---- 16.11 Summary graph ----------------------------------------------------------
## The headline Aim 2 estimates the checklist prints: the reported model's lagged paths
## (left; standardized, Session 1 -> 2) and main-text Table 1 (right; beta = b / SD of
## next-session anxiety, CI rescaled the same way). Points with 95% CIs, coloured by predictor.
if (file.exists("sem_h2_primary_v43.rds") && file.exists("csv/v43_table1c_decomposition.csv")) {
  s16_lab <- c(L = "Probability", C = "Cost", B = "State anxiety")
  s16_paths <- data.frame(
    panel = "Four-occasion panel model: lagged paths",
    term = paste(s16_lab[substr(kp$label, 7, 7)], "to", s16_lab[substr(kp$label, 6, 6)]),
    predictor = unname(s16_lab[substr(kp$label, 7, 7)]),
    beta = kp$est.std, lo = kp$ci.lower, hi = kp$ci.upper)
  s16_tab1 <- data.frame(
    panel = "Table 1: next-session anxiety",
    term = paste0(sub("^PCQ-", "", DC$predictor), " (", DC$component, ")"),
    predictor = ifelse(grepl("Probability", DC$predictor), "Probability", "Cost"),
    beta = DC$beta, lo = DC$ci_low * DC$beta / DC$b, hi = DC$ci_high * DC$beta / DC$b)
  s16_plot_df <- rbind(s16_paths, s16_tab1)
  s16_plot_df$term <- factor(s16_plot_df$term, levels = rev(unique(s16_plot_df$term)))
  s16_plot <- ggplot(s16_plot_df, aes(x = beta, y = term, colour = predictor)) +
    geom_vline(xintercept = 0, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
    geom_linerange(aes(xmin = lo, xmax = hi)) +
    geom_point(size = 2.2) +
    facet_wrap(~ panel, scales = "free_y") +
    scale_colour_manual(values = PAL_SUMMARY, name = "Predictor") +
    labs(title = "Results checklist: headline Aim 2 estimates",
         subtitle = "Standardized estimates with 95% CI",
         x = "Standardized estimate (beta)", y = NULL) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom")
  save_summary(s16_plot, "S16_results_checklist_aim2.png", width = 10, height = 5.5)
  rm(s16_lab, s16_paths, s16_tab1, s16_plot_df, s16_plot)
}


## =============================================================================
## SECTION 17. Complete-case comparison (supplement S17.2, Table S21)
## =============================================================================
## What it does : Puts the key estimates of this run beside the same estimates from the
##                second pass on the complete-case sample (Section 15), Aim by Aim.
## Produces     : csv/no_cartoon_comparison.csv (supplement Table S21). Skipped, with a
##                printed note, until the second pass exists (commands in the header).
## Needs        : csv/ of this run (Sections 1, 3, 5, 13) and csv/ of the second pass in
##                sens_no_cartoon/ (folders can be set with PCQ_FULL_DIR and PCQ_SENS_DIR)

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 17 - complete-case sensitivity comparison\n")
cat("## supplement S17, Table S21 - needs the sensitivity pass to exist\n")
cat(strrep("#", 78), "\n", sep = "")

## ---- 17.1 Helper functions for this section -----------------------------------
## Read csv/<f> from run folder `dir`, accepting the older file and column names
## ("window" for interval, "Consequences" for cost) of a second pass made earlier.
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
## Format a number with nd decimals.
fm <- function(x, nd = 3) formatC(as.numeric(x), format = "f", digits = nd)
## Significance stars from an exact p value ("" when there is no p value).
star <- function(p) {
  p <- suppressWarnings(as.numeric(p))
  out <- ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", "")))
  out[is.na(out)] <- ""
  out
}
## Format an exact p value: "<0.001" below .001, else nd decimals ("" when missing).
fp <- function(x, nd = 3) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "", ifelse(x < .001, "<0.001", formatC(x, format = "f", digits = nd)))
}
## Append one row (full-sample estimate and p beside complete-case estimate and p) to `rows`.
add <- function(aim, quantity, est_full, p_full, est_sens, p_sens)
  rows[[length(rows) + 1]] <<- data.frame(
    aim = aim, quantity = quantity,
    full = est_full, p_full = fp(p_full), sens = est_sens, p_sens = fp(p_sens),
    sig_full = star(p_full), sig_sens = star(p_sens))
## Row keys used to match the two runs' tables.
key <- function(d) paste(d$subscale, d$interval)
pk <- function(d) paste(d$predictor, d$outcome)
dk <- function(d) paste(trimws(gsub("\\s+", " ", d$predictor)), d$component)
tk <- function(d) paste(d$outcome, d$time, d$mech)

## ---- 17.2 Find the two runs ---------------------------------------------------------
FULL <- Sys.getenv("PCQ_FULL_DIR", ".")
SENS <- Sys.getenv("PCQ_SENS_DIR", "sens_no_cartoon")
## Both runs exist if each has written the Aim 1 interval means (under either file name).
.have_both <- all(vapply(c(FULL, SENS), function(d)
  any(file.exists(file.path(d, "csv",
      c("h1_model2_interval_means.csv", "h1_model2_window_means.csv")))),
  logical(1)))

if (!.have_both) {
  cat("\nSection 17 skipped: no completed sensitivity run found in '", SENS,
      "'.\n", sep = "")
  cat("This is expected on a first pass. Run the three commands in this file's\n")
  cat("header to produce the complete-case pass, then run this file once more and\n")
  cat("Section 17 will write csv/no_cartoon_comparison.csv (supplement Table S21).\n")
} else {
## ---- Everything from here to "end Section 17 guard" runs only when both runs exist ----

rows <- list()                                             # filled by add()

## ---- 17.3 Aim 1, trajectory model: slope per assessment and rate comparison -----------
sa <- rd(FULL, "h1_model1_dimension_slopes.csv")
sb <- rd(SENS, "h1_model1_dimension_slopes.csv")
for (i in seq_len(nrow(sa))) {
  j <- match(sa$dimension[i], sb$dimension)
  add("Aim 1", sprintf("%s, slope per assessment", sa$dimension[i]),
      fm(sa$time_c.trend[i]), sa$p.value[i],
      fm(sb$time_c.trend[j]), sb$p.value[j])
}
ra <- rd(FULL, "h1_model1_rate_comparison.csv")
rb <- rd(SENS, "h1_model1_rate_comparison.csv")
add("Aim 1", "Probability minus Cost, overall rate (preregistered)",
    fm(ra$estimate[1]), ra$p.value[1], fm(rb$estimate[1]), rb$p.value[1])

## ---- 17.4 Aim 1, interval-level model: mean change per interval and contrasts --------
wa <- rd(FULL, "h1_model2_interval_means.csv")
wb <- rd(SENS, "h1_model2_interval_means.csv")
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

## ---- 17.5 Aim 2, reported panel model: pooled cross-lagged paths -------------------
pa <- rd(FULL, "h2_v43_pooled_lagged.csv")
pb <- rd(SENS, "h2_v43_pooled_lagged.csv")
for (i in which(pa$type == "cross-lag")) {
  j <- match(pk(pa)[i], pk(pb))
  add("Aim 2", sprintf("%s to %s, pooled", pa$predictor[i], pa$outcome[i]),
      fm(pa$beta[i]), pa$p[i], fm(pb$beta[j]), pb$p[j])
}

## ---- 17.6 Aim 2, companion model with positive affect: focal paths and Wald tests ----
qa <- rd(FULL, "h2_riclpm_table1_paths.csv")
qb <- rd(SENS, "h2_riclpm_table1_paths.csv")
focal <- c("PCQ-Probability State anxiety", "PCQ-Probability Positive affect",
           "PCQ-Cost State anxiety", "PCQ-Cost Positive affect",
           "Positive affect State anxiety", "Positive affect PCQ-Probability")
for (k in focal) {
  i <- match(k, pk(qa))
  j <- match(k, pk(qb))
  add("Aim 2", sprintf("%s to %s, companion", qa$predictor[i], qa$outcome[i]),
      fm(qa$beta[i]), qa$p[i], fm(qb$beta[j]), qb$p[j])
}
za <- rd(FULL, "h2_riclpm_wald_tests.csv")
zb <- rd(SENS, "h2_riclpm_wald_tests.csv")
for (i in seq_len(nrow(za)))
  add("Aim 2", sprintf("Wald, %s", sub("^four-construct: ", "", za$test[i])),
      sprintf("chi2(%d) = %s", za$df[i], fm(za$chisq[i], 2)), za$p[i],
      sprintf("chi2(%d) = %s", zb$df[i], fm(zb$chisq[i], 2)), zb$p[i])

## ---- 17.7 Aim 2, between- and within-person components (main-text Table 1) ----------
da <- rd(FULL, "v43_table1c_decomposition.csv")
db <- rd(SENS, "v43_table1c_decomposition.csv")
for (i in seq_len(nrow(da))) {
  j <- match(dk(da)[i], dk(db))
  add("Aim 2", sprintf("%s, %s persons",
                       trimws(gsub("\\s+", " ", da$predictor[i])), da$component[i]),
      fm(da$beta[i]), da$p_BH[i], fm(db$beta[j]), db$p_BH[j])
}

## ---- 17.8 Aim 3, the clinical-outcome interactions: BH verdicts and beta changes ------
ta <- rd(FULL, "table2_h3_primary_outcomes.csv")
tb <- rd(SENS, "table2_h3_primary_outcomes.csv")
m <- match(tk(ta), tk(tb))                                 # row of each cell in the second pass
ok <- !is.na(m)
lik <- ok & grepl("^L_", ta$mech)                          # probability interactions
cst <- ok & grepl("^C_", ta$mech)                          # cost interactions
d_abs <- abs(tb$std_beta[m[ok]] - ta$std_beta[ok])
flip <- (ta$p_FDR[ok] < .05) != (tb$p_FDR[m[ok]] < .05)    # BH verdict differs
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

## ---- 17.9 Print and write the comparison table -------------------------------------
out <- do.call(rbind, rows)
cat("\n", strrep("=", 100), "\n", sep = "")
cat("CARTOON-AUDIENCE SENSITIVITY: full sample against complete cases\n")
cat(strrep("=", 100), "\n", sep = "")
print(out[, c("aim", "quantity", "full", "p_full", "sens", "p_sens")], row.names = FALSE)
write.csv(out, "csv/no_cartoon_comparison.csv", row.names = FALSE)
cat("\nWrote csv/no_cartoon_comparison.csv\n")

## ---- 17.10 Summary graph ----------------------------------------------------------
## Every numeric estimate of the table: full sample (x) against complete cases (y). Points on
## the diagonal are unchanged by removing the cartoon-audience participants.
s17_plot_df <- data.frame(aim = out$aim,
                          full = suppressWarnings(as.numeric(out$full)),
                          sens = suppressWarnings(as.numeric(out$sens)))
s17_plot_df <- s17_plot_df[!is.na(s17_plot_df$full) & !is.na(s17_plot_df$sens), ]
s17_plot <- ggplot(s17_plot_df, aes(x = full, y = sens)) +
  geom_abline(slope = 1, intercept = 0, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
  geom_point(colour = PAL_SUMMARY[["Cost"]], size = 2) +
  facet_wrap(~ aim, scales = "free") +
  labs(title = "Complete-case sensitivity: full sample against complete cases",
       subtitle = paste0("Each point is one estimate of supplement Table S21 (Aim 1 in PCQ points, ",
                         "Aim 2 standardized); dashed line = no change"),
       x = "Full-sample estimate", y = "Complete-case estimate") +
  theme_minimal(base_size = 11)
save_summary(s17_plot, "S17_complete_case_comparison.png", width = 10, height = 4.5)
rm(s17_plot_df, s17_plot)


}  ## end Section 17 guard


## =============================================================================
## SECTION 18. Each appraisal entered alone (supplement S18, Table S22)
## =============================================================================
## What it does : Every main model enters probability and cost together (they correlate about
##                .5), so each coefficient is that appraisal's UNIQUE association. This section
##                refits three model families with each appraisal alone, to show how much of
##                each association is unique and how much is shared with the other appraisal:
##                (1) the reported panel model (main-text Figure 2), (2) the hybrid model of
##                next-session anxiety (main-text Table 1), (3) the clinical-outcome models
##                (main-text Table 2).
## Produces     : csv/s18_single_appraisal_riclpm.csv, csv/s18_single_appraisal_hybrid.csv,
##                csv/s18_single_appraisal_clinical.csv (supplement Table S22)
## Needs        : the data file (rebuilt here exactly as Sections 1, 5 and 13 build it), and
##                ri_t1() from the setup. The joint refits are checked against
##                csv/h2_v43_pooled_lagged.csv, csv/v43_table1c_decomposition.csv and
##                csv/table2_h3_primary_outcomes.csv when they exist.
## Samples: Parts 2 and 3 fit the single-appraisal models on exactly the rows of the joint model
## (entered alone, an appraisal would otherwise gain rows), so comparisons are like for like.
## Part 1 uses FIML over all participants, as Section 5 does. In a single-appraisal model the
## Benjamini-Hochberg family is that model's focal terms.

cat("\n\n", strrep("#", 78), "\n", sep = "")
cat("## SECTION 18 - single-appraisal models\n")
cat("## supplement S18, Table S22\n")
cat(strrep("#", 78), "\n", sep = "")

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lme4)
  library(lmerTest)
  library(broom.mixed)
  library(lavaan)
})
options(width = 130)
if (!dir.exists("csv")) dir.create("csv")

## ---- 18.1 Read the data file and set the lmer optimizer ----------------------------
s18_raw <- readr::read_csv(Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv"),
                           show_col_types = FALSE)
S18_CTL <- lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))

## ---- 18.2 Helper functions for this section -----------------------------------

## Print a heading framed by two rules of "=".
s18_hdr <- function(txt) {
  cat("\n\n", strrep("=", 78), "\n", sep = "")
  cat(txt, "\n")
  cat(strrep("=", 78), "\n", sep = "")
}
## Format p values ("<.001" below .001) and estimates (3 decimals); "" when missing.
s18_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "<.001", sprintf("%.3f", p)))
s18_b <- function(b) ifelse(is.na(b), "", sprintf("%.3f", b))

## Reproduction check. Compares the joint model refitted here (`new`) with the CSV its source
## section wrote earlier in this run, matching rows on `key`; stops if any of `cols` differs
## by more than `tol`. Skipped (with a note) if the CSV is not there.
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

## -- Helpers for Part 1 (panel model) --

## Label stem of the lagged path from x to y at transition t (Section 5's labels).
s18_lab <- function(y, x, t) if (y == x && t %in% c(1, 2)) "AR12" else paste0("T", t)

## Section 5's pooled model syntax for any set of constructs V. With V = c("B", "L", "C") it
## returns Section 5's syn_pooled character for character. fix_ri: constructs whose random-
## intercept variance (and covariances) are fixed to zero, the remedy Sections 3 and 7 use.
s18_syntax <- function(V, fix_ri = character(0)) {
  s <- c()
  for (v in V) {
    for (t in 1:4) {
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3",
                        v, t, v, t, v, v, t, v, v, t),
                sprintf("%s%d_1 ~ i%s1*1", v, t, v),
                sprintf("%s%d_2 ~ i%s2*1", v, t, v),
                sprintf("%s%d_3 ~ i%s3*1", v, t, v))
    }
    for (p in 1:3) {
      for (q in combn(1:4, 2, simplify = FALSE)) {
        s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", v, q[1], p, v, q[2], p))
      }
    }
    s <- c(s, sprintf("F%s1 ~ 0*1", v))
    for (t in 2:4) s <- c(s, sprintf("F%s%d ~ 1", v, t))
    s <- c(s, paste0("RI", v, " =~ ", paste(sprintf("1*F%s%d", v, 1:4), collapse = " + ")))
    for (t in 1:4) {
      s <- c(s, sprintf("w%s%d =~ 1*F%s%d", v, t, v, t),
                sprintf("F%s%d ~~ 0*F%s%d", v, t, v, t))
    }
  }
  for (v in fix_ri) s <- c(s, sprintf("RI%s ~~ 0*RI%s", v, v))
  for (q in combn(V, 2, simplify = FALSE)) {
    s <- c(s, sprintf("RI%s ~~ %sRI%s", q[1], if (any(q %in% fix_ri)) "0*" else "", q[2]))
  }
  for (a in V) {
    for (b in V) s <- c(s, ri_t1(a, b, fix_ri))
  }
  for (t in 2:4) {
    for (y in V) {
      tm <- vapply(V, function(x)
        sprintf("k%s_%s%s*w%s%d", s18_lab(y, x, t - 1), y, x, x, t - 1), character(1))
      s <- c(s, paste0("w", y, t, " ~ ", paste(tm, collapse = " + ")))
    }
    for (q in combn(V, 2, simplify = FALSE)) {
      s <- c(s, sprintf("w%s%d ~~ w%s%d", q[1], t, q[2], t))
    }
  }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
  ## pooled, as in Section 5: every lagged path equal across the three transitions
  gsub("k(T[123]|AR12)_", "kALL_", paste(s, collapse = "\n"))
}

## Fit one pooled RI-CLPM on constructs V, print its fit, and return what the supplement
## reports: admissibility, fit, lagged paths (standardized, first occurrence of each pooled label
## = Session 1 -> 2, p unadjusted, as in Figure 2), same-session r, random-intercept variances.
s18_riclpm_one <- function(V, model, fix_ri = character(0)) {
  warn <- character(0)
  fit <- withCallingHandlers(
    sem(s18_syntax(V, fix_ri), data = s18_pd, missing = "fiml", estimator = "ML"),
    warning = function(w) {
      warn <<- c(warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  S <- lavInspect(fit, "cov.lv")
  S <- (S + t(S)) / 2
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

## Fit a pooled RI-CLPM; if inadmissible, fix the random intercept whose variance is least
## determined (largest p) to zero, refit, and report the LRT for that constraint (the rule
## Section 3 applies). Returns the s18_riclpm_one() list of the model kept.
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

## -- Helpers for Part 2 (hybrid model) --

## Column of the data file for session s, e.g. s18_gcol("bsam_pre_speech_total_p%d", 2).
s18_gcol <- function(stem, s) s18_raw[[sprintf(stem, s)]]

## The reported hybrid model of next-session anxiety for a set of focal appraisal terms: each
## split into a participant mean (_btw) and a deviation from it (_wth), lagged anxiety left
## undecomposed, beta = b / SD(outcome), BH across the focal terms. Prints sample sizes and the
## autoregressive control; returns the coefficient table, n and the control's row.
s18_hybrid <- function(focal, model) {
  dh <- s18_dn |>
    group_by(pid) |>
    mutate(across(all_of(focal), list(btw = ~ mean(.), wth = ~ . - mean(.)),
                  .names = "{.col}_{.fn}")) |>
    ungroup()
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
  ## the sample this model would have if it required only its own variables (reported only)
  own <- s18_trans |>
    mutate(across(all_of(S18_ZC), ~ as.numeric(scale(.)))) |>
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

## -- Helpers for Part 3 (clinical-outcome models) --

## Parse a column as numbers, treating "", "NA" and "NaN" as missing (as Section 1 does).
s18_pn <- function(x) readr::parse_number(as.character(x), na = c("", "NA", "NaN"))

## PCQ total score from data r: when w = "pre"/"post", subscale k, session s.
s18_pcq <- function(r, w, k, s) r[[sprintf("pcq_%s_%s_p%d_total", w, k, s)]]

## The analysis frame of fit_h3 for outcome o at occasions tps: long outcome x occasion, joined
## to the person means, rows missing the outcome or any of the four joint predictors dropped.
s18_h3_frame <- function(o, tps) {
  d <- tibble(participant_id = s18_raw$participant_id)
  for (tp in tps) d[[tp]] <- s18_pn(s18_raw[[sprintf("%s_total_p%s", o, substring(tp, 2))]])
  d <- d |>
    pivot_longer(-participant_id, names_to = "time_f", values_to = "y") |>
    filter(!is.na(y)) |>
    inner_join(s18_pm, by = "participant_id") |>
    drop_na(y, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean)
  d$time_f <- relevel(factor(d$time_f, levels = tps), ref = "t1")
  d
}

## fit_h3's random-effects rule: a random slope for time unless that fit is singular (or fails),
## then a random intercept. Returns the random-effects term as text.
s18_h3_re <- function(d, preds) {
  fixed <- paste0("y ~ time_f * (", paste(preds, collapse = " + "), ")")
  fit_rs <- tryCatch(suppressMessages(suppressWarnings(
    lmer(as.formula(paste0(fixed, " + (time_f | participant_id)")), data = d,
         REML = FALSE, control = S18_CTL))), error = function(e) NULL)
  if (!is.null(fit_rs) && !lme4::isSingular(fit_rs, tol = 1e-4))
    "(time_f | participant_id)" else "(1 | participant_id)"
}

## fit_h3 with the appraisal set `preds` and random effects `re`. Returns the time x appraisal
## interactions with BH p (p_FDR) and std_beta = b x SD(person-level predictor) / SD(outcome).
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

## For reporting only: the sample appraisal k ("L" or "C") would have on its own variables for
## outcome o, and what the random-slope rule (applied to the joint frame d) gives for it.
s18_own_sample <- function(o, k, d) {
  dk <- tibble(participant_id = s18_raw$participant_id)
  for (tp in S18_H3[[o]]) dk[[tp]] <- s18_pn(s18_raw[[sprintf("%s_total_p%s", o, substring(tp, 2))]])
  dk <- dk |>
    pivot_longer(-participant_id, values_to = "y") |>
    filter(!is.na(y)) |>
    inner_join(s18_pm, by = "participant_id") |>
    drop_na(y, all_of(S18_PRED[[k]]))
  sprintf("%d rows/%d participants, random-slope rule gives %s", nrow(dk),
          n_distinct(dk$participant_id), s18_h3_re(d, S18_PRED[[k]]))
}

## -- Helpers for the compact comparison --

## The lagged path x -> y of a fitted s18_riclpm() result.
s18_get <- function(a, x, y) a$paths[a$paths$predictor == S18_NM[x] & a$paths$outcome == S18_NM[y], ]
## One row "path | joint beta (p) | alone beta (p)" for path x -> y; k = the alone model ("L"/"C").
s18_row <- function(lab, x, y, k) {
  j <- s18_get(s18_rc$joint, x, y)
  s <- s18_get(s18_rc[[k]], x, y)
  f <- function(z) sprintf("%s (p %s)", s18_b(z$beta), s18_p(z$p))
  data.frame(path = lab, joint = f(j), alone = f(s))
}
## Range of the same-session anxiety-appraisal r over sessions in model a, appraisal x.
s18_rng <- function(a, x) {
  z <- a$same[a$same$construct_1 == S18_NM["B"] & a$same$construct_2 == S18_NM[x], ]
  sprintf("%.2f to %.2f", min(z$r), max(z$r))
}

## ---- 18.3 Part 1: measurement layer of the panel model, built as in Section 5 ----------
s18_hdr("PART 1  Primary panel model (pooled RI-CLPM), each appraisal entered alone")

S18_STEM <- c(L = "pcq_pre_likelihood_%d_p%d", C = "pcq_pre_consequences_%d_p%d",
              B = "bsam_pre_speech_%d_p%d")               # item columns: item, session
S18_NI <- c(L = 7, C = 7, B = 6)                           # items per scale
S18_NM <- c(L = "PCQ-Probability", C = "PCQ-Cost", B = "State anxiety")

## Three parcels per construct, assigned from the Session 1 one-factor loadings (items ranked
## by loading and dealt 1-2-3-3-2-1). A construct's parcels depend only on its own items, so
## they are the same whichever constructs a model contains.
s18_pmap <- list()
for (v in c("B", "L", "C")) {
  s18_cols <- sprintf(S18_STEM[v], seq_len(S18_NI[v]), 1)
  s18_f <- cfa(paste0("f =~ ", paste(s18_cols, collapse = " + ")), data = s18_raw,
               missing = "fiml", std.lv = TRUE)
  s18_ld <- standardizedSolution(s18_f)
  s18_ld <- s18_ld[s18_ld$op == "=~", ]
  s18_pmap[[v]] <- split(seq_len(S18_NI[v])[order(s18_ld$est.std, decreasing = TRUE)],
                         rep_len(c(1, 2, 3, 3, 2, 1), S18_NI[v]))
}
## Parcel scores (mean of the parcel's items) for every construct, session and parcel ...
s18_pd <- tibble(pid = s18_raw$participant_id)
for (v in c("B", "L", "C")) {
  for (t in 1:4) {
    for (p in 1:3) {
      s18_pd[[sprintf("%s%d_%d", v, t, p)]] <-
        rowMeans(s18_raw[, sprintf(S18_STEM[v], s18_pmap[[v]][[as.character(p)]], t)], na.rm = FALSE)
    }
  }
}
## ... each divided by the Session 1 SD of the construct's parcel mean (baseline-SD units).
for (v in c("B", "L", "C")) {
  s18_bsd <- sd(rowMeans(s18_pd[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
  for (t in 1:4) {
    for (p in 1:3) {
      s18_pd[[sprintf("%s%d_%d", v, t, p)]] <- s18_pd[[sprintf("%s%d_%d", v, t, p)]] / s18_bsd
    }
  }
}
rm(s18_pmap, s18_cols, s18_f, s18_ld, s18_bsd, v, t, p)

## ---- 18.4 Part 1: fit the joint model and each appraisal alone -------------------
s18_rc <- list(joint = s18_riclpm(c("B", "L", "C"), "JOINT (Section 5 pooled model)"),
               L     = s18_riclpm(c("B", "L"),      "PROBABILITY ALONE"),
               C     = s18_riclpm(c("B", "C"),      "COST ALONE"))
cat("\nJoint model:\n")
s18_check("h2_v43_pooled_lagged.csv", s18_rc$joint$paths, c("predictor", "outcome"),
          c("beta", "se", "ci_lower", "ci_upper", "p"))

## One table for the CSV: per model, its fit, then its lagged paths and same-session r.
s18_out_list <- list()
for (k in names(s18_rc)) {
  s18_a <- s18_rc[[k]]
  s18_info <- data.frame(model = c(joint = "joint", L = "probability alone", C = "cost alone")[[k]],
                         constructs = paste(S18_NM[s18_a$V], collapse = " + "),
                         ri_fixed_to_zero = if (length(s18_a$fix_ri)) S18_NM[s18_a$fix_ri] else "none",
                         admissible = s18_a$admissible, min_eigenvalue = s18_a$min_ev, n = s18_a$n,
                         chisq = s18_a$fm[["chisq"]], df = s18_a$fm[["df"]], cfi = s18_a$fm[["cfi"]],
                         tli = s18_a$fm[["tli"]], rmsea = s18_a$fm[["rmsea"]], srmr = s18_a$fm[["srmr"]])
  s18_out_list[[length(s18_out_list) + 1]] <- bind_rows(
    cbind(s18_info, row_type = "lagged path (pooled)", session = NA_integer_, s18_a$paths),
    cbind(s18_info, row_type = "same-session within-person r",
          data.frame(session = s18_a$same$session, predictor = s18_a$same$construct_1,
                     outcome = s18_a$same$construct_2, type = "covariance",
                     beta = s18_a$same$r, se = s18_a$same$se, ci_lower = s18_a$same$ci_lower,
                     ci_upper = s18_a$same$ci_upper, p = s18_a$same$p)))
}
s18_riclpm_out <- bind_rows(s18_out_list)
rm(s18_out_list, s18_a, s18_info, k)
write.csv(s18_riclpm_out, "csv/s18_single_appraisal_riclpm.csv", row.names = FALSE)

## ---- 18.5 Part 2: transition data for the hybrid model, built as in Section 13 -------
s18_hdr("PART 2  Hybrid model of next-session anxiety (main-text Table 1), each appraisal alone")

## One row per transition (Session s -> s + 1, s = 1-3): entry levels, post-speech levels,
## next pre-speech levels; in_ = in-session change, ax_ = across-session change. Anxiety is the
## BSAM item mean x 6 (the scale total).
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
## Every predictor z-scored over the transition file; rows missing the outcome or any of the
## joint model's predictors dropped. All three hybrid models use these rows.
S18_ZC <- c("entry_B", "in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C")
s18_dn <- s18_trans |>
  mutate(across(all_of(S18_ZC), ~ as.numeric(scale(.)))) |>
  drop_na(y, all_of(S18_ZC))
S18_LAB <- c(in_L = "PCQ-Probability, in-session change",
             in_C = "PCQ-Cost, in-session change",
             ax_L = "PCQ-Probability, across-session change",
             ax_C = "PCQ-Cost, across-session change",
             entry_L = "PCQ-Probability, pre-speech level",
             entry_C = "PCQ-Cost, pre-speech level")

## ---- 18.6 Part 2: fit the joint hybrid model and each appraisal alone ------------------
s18_hy <- list(joint = s18_hybrid(c("in_L", "in_C", "ax_L", "ax_C", "entry_L", "entry_C"),
                                  "JOINT (Section 13 PART 4)"),
               L     = s18_hybrid(c("in_L", "ax_L", "entry_L"), "PROBABILITY ALONE"),
               C     = s18_hybrid(c("in_C", "ax_C", "entry_C"), "COST ALONE"))
cat("\nJoint model:\n")
s18_check("v43_table1c_decomposition.csv", s18_hy$joint$table, c("predictor", "component"),
          c("b", "se", "ci_low", "ci_high", "beta", "p", "p_BH"))

## One table for the CSV: per model, the focal terms then the autoregressive control.
s18_out_list <- list()
for (k in names(s18_hy)) {
  s18_out_list[[length(s18_out_list) + 1]] <- cbind(
    model = c(joint = "joint", L = "probability alone", C = "cost alone")[[k]],
    n_transitions = s18_hy[[k]]$n, n_participants = s18_hy[[k]]$n_pid,
    bind_rows(s18_hy[[k]]$table, s18_hy[[k]]$ar))
}
s18_hybrid_out <- bind_rows(s18_out_list)
rm(s18_out_list, k)
write.csv(s18_hybrid_out, "csv/s18_single_appraisal_hybrid.csv", row.names = FALSE)

## ---- 18.7 Part 3: person-level appraisal change, built as in Section 1 ---------------
s18_hdr("PART 3  Clinical-outcome models (main-text Table 2), each appraisal alone")

## Per participant: in-session change (post - pre, Sessions 1-4) and across-session change
## (next pre - post, Sessions 1-3) of each appraisal, then each averaged over sessions.
s18_r <- s18_raw |>
  mutate(across(matches("^(pcq_|bfoes_|psas_|lsas_|oasis_)"), s18_pn))
s18_x <- tibble(participant_id = s18_r$participant_id)
for (s in 1:4) {
  s18_x[[paste0("L_in_", s)]] <-
    s18_pcq(s18_r, "post", "likelihood", s) - s18_pcq(s18_r, "pre", "likelihood", s)
  s18_x[[paste0("C_in_", s)]] <-
    s18_pcq(s18_r, "post", "consequences", s) - s18_pcq(s18_r, "pre", "consequences", s)
}
for (s in 1:3) {
  s18_x[[paste0("L_ax_", s)]] <-
    s18_pcq(s18_r, "pre", "likelihood", s + 1) - s18_pcq(s18_r, "post", "likelihood", s)
  s18_x[[paste0("C_ax_", s)]] <-
    s18_pcq(s18_r, "pre", "consequences", s + 1) - s18_pcq(s18_r, "post", "consequences", s)
}
s18_pm <- s18_x |>
  rowwise() |>
  mutate(L_in_mean = mean(c(L_in_1, L_in_2, L_in_3, L_in_4), na.rm = TRUE),
         C_in_mean = mean(c(C_in_1, C_in_2, C_in_3, C_in_4), na.rm = TRUE),
         L_ax_mean = mean(c(L_ax_1, L_ax_2, L_ax_3),         na.rm = TRUE),
         C_ax_mean = mean(c(C_ax_1, C_ax_2, C_ax_3),         na.rm = TRUE)) |>
  ungroup() |>
  select(participant_id, L_in_mean, C_in_mean, L_ax_mean, C_ax_mean) |>
  mutate(across(c(L_in_mean, C_in_mean, L_ax_mean, C_ax_mean),
                ~ ifelse(is.nan(.), NA_real_, .)))        # no session observed -> NA
rm(s18_r, s18_x, s)

## SD of each person-level predictor over participants (pred_sd_person of Section 1).
S18_PSD <- vapply(c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean"),
                  function(v) sd(s18_pm[[v]], na.rm = TRUE), numeric(1))
## Outcomes and their occasions; the predictor sets of the three models.
S18_H3 <- list(bfoes = c("t1", "t4", "t5", "t6", "t7"),
               psas  = c("t1", "t4", "t5", "t6", "t7"),
               lsas  = c("t1", "t4", "t5", "t7"),
               oasis = c("t1", "t4", "t5", "t7"))
S18_PRED <- list(joint = c("L_in_mean", "C_in_mean", "L_ax_mean", "C_ax_mean"),
                 L = c("L_in_mean", "L_ax_mean"), C = c("C_in_mean", "C_ax_mean"))

## ---- 18.8 Part 3: fit the joint model and each appraisal alone, per outcome ----------
## Loop over the four outcomes. The joint model takes its random effects from fit_h3's rule;
## the single-appraisal models get the joint model's structure, so only the fixed part differs.
s18_cl_list <- list()
for (o in names(S18_H3)) {
  s18_d <- s18_h3_frame(o, S18_H3[[o]])
  s18_j <- s18_h3(o, s18_d, S18_PRED$joint, "joint", re = s18_h3_re(s18_d, S18_PRED$joint))
  s18_own <- c(L = s18_own_sample(o, "L", s18_d), C = s18_own_sample(o, "C", s18_d))
  cat(sprintf("  %-6s %d rows, %d participants; random effects %s (the joint model's, used for all three)\n",
              o, nrow(s18_d), n_distinct(s18_d$participant_id), s18_j$random_effects[1]))
  cat(sprintf("         probability alone on its own variables: %s\n", s18_own[["L"]]))
  cat(sprintf("         cost alone on its own variables:        %s\n", s18_own[["C"]]))
  s18_cl_list[[length(s18_cl_list) + 1]] <- bind_rows(
    s18_j,
    s18_h3(o, s18_d, S18_PRED$L, "probability alone", re = s18_j$random_effects[1]),
    s18_h3(o, s18_d, S18_PRED$C, "cost alone",        re = s18_j$random_effects[1]))
}
s18_cl <- bind_rows(s18_cl_list) |>
  mutate(appraisal = ifelse(grepl("^L_", mech), "probability", "cost"),
         interval = ifelse(grepl("_in_", mech), "in-session", "across-session")) |>
  arrange(match(model, c("joint", "probability alone", "cost alone")), outcome, time, mech)
rm(s18_cl_list, s18_d, s18_j, s18_own, o)
cat("\nJoint models:\n")
s18_check("table2_h3_primary_outcomes.csv",
          s18_cl[s18_cl$model == "joint", ], c("outcome", "time", "mech"),
          c("estimate", "std.error", "conf.low", "conf.high", "p.value", "p_FDR", "std_beta"))
write.csv(s18_cl, "csv/s18_single_appraisal_clinical.csv", row.names = FALSE)

## ---- 18.9 Compact comparison: each appraisal entered jointly and alone ---------------
s18_hdr("Section 18 summary  Each appraisal's association, entered jointly and alone")

## Panel model: lagged paths and same-session r, joint beside alone; then fit of each model.
cat("\n--- Panel model, pooled lagged paths (standardized; p unadjusted) ---\n")
s18_panel_cmp <- rbind(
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
             joint = s18_rng(s18_rc$joint, "C"), alone = s18_rng(s18_rc$C, "C")))
print(s18_panel_cmp, row.names = FALSE, right = FALSE)
for (k in names(s18_rc)) {
  with(s18_rc[[k]], cat(sprintf(
    "  %-34s chi2(%d) = %.2f, CFI = %.3f, RMSEA = %.3f, SRMR = %.3f, admissible %s%s\n",
    model, fm[["df"]], fm[["chisq"]], fm[["cfi"]], fm[["rmsea"]], fm[["srmr"]], admissible,
    if (length(fix_ri)) paste0(" (", S18_NM[fix_ri], " RI fixed to zero)") else "")))
}

## Hybrid model: each focal term joint beside alone, and their ratio (joint / alone).
cat("\n--- Hybrid model of next-session anxiety (standardized beta, unadjusted p) ---\n")
s18_hj <- s18_hy$joint$table
s18_ha <- bind_rows(s18_hy$L$table, s18_hy$C$table)
s18_m  <- match(paste(s18_hj$predictor, s18_hj$component), paste(s18_ha$predictor, s18_ha$component))
s18_hybrid_cmp <- data.frame(
  predictor = sub("^PCQ-", "", s18_hj$predictor), component = s18_hj$component,
  joint = sprintf("%s (p %s)", s18_b(s18_hj$beta), s18_p(s18_hj$p)),
  alone = sprintf("%s (p %s)", s18_b(s18_ha$beta[s18_m]), s18_p(s18_ha$p[s18_m])),
  ratio = sprintf("%.2f", s18_hj$beta / s18_ha$beta[s18_m]))
print(s18_hybrid_cmp, row.names = FALSE, right = FALSE)
cat(sprintf("  %d transitions, %d participants in all three models. ratio = joint / alone.\n",
            s18_hy$joint$n, s18_hy$joint$n_pid))

## Clinical outcomes: per outcome and appraisal, the range of standardized interactions and how
## many reach p < .05 and survive BH, joint beside alone; then totals.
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
s18_tot <- s18_cs |>
  group_by(appraisal, model) |>
  summarise(k = sum(k), n_p05 = sum(n_p05), n_BH05 = sum(n_BH05), .groups = "drop") |>
  arrange(desc(appraisal), desc(model))
for (i in seq_len(nrow(s18_tot))) {
  cat(sprintf("  %-11s %-5s  %2d of %d interactions p < .05, %2d survive BH within outcome\n",
              s18_tot$appraisal[i], s18_tot$model[i], s18_tot$n_p05[i], s18_tot$k[i],
              s18_tot$n_BH05[i]))
}

cat("\nWrote csv/s18_single_appraisal_riclpm.csv, csv/s18_single_appraisal_hybrid.csv,\n")
cat("csv/s18_single_appraisal_clinical.csv\n")

## ---- 18.10 Summary graph ----------------------------------------------------------
## Every standardized estimate with the appraisal entered jointly (x) and alone (y), for the
## three model families. Points above the diagonal (in absolute size) are larger alone: that
## part of the association is shared with the other appraisal.
## Panel model: paths that involve the appraisal (anxiety's autoregression left out).
s18_pj <- s18_rc$joint$paths
s18_panel_df <- NULL
for (k in c("L", "C")) {
  s18_pa <- s18_rc[[k]]$paths
  s18_pa <- s18_pa[s18_pa$predictor == S18_NM[k] | s18_pa$outcome == S18_NM[k], ]
  s18_mm <- match(paste(s18_pa$predictor, s18_pa$outcome), paste(s18_pj$predictor, s18_pj$outcome))
  s18_panel_df <- rbind(s18_panel_df, data.frame(
    family = "Four-occasion panel model: lagged paths",
    appraisal = ifelse(k == "L", "Probability", "Cost"),
    joint = s18_pj$beta[s18_mm], alone = s18_pa$beta))
}
s18_hyb_df <- data.frame(
  family = "Hybrid model (Table 1)",
  appraisal = ifelse(grepl("Probability", s18_hj$predictor), "Probability", "Cost"),
  joint = s18_hj$beta, alone = s18_ha$beta[s18_m])
s18_cj <- s18_cl[s18_cl$model == "joint", ]
s18_ca <- s18_cl[s18_cl$model != "joint", ]
s18_mm <- match(paste(s18_cj$outcome, s18_cj$time, s18_cj$mech),
                paste(s18_ca$outcome, s18_ca$time, s18_ca$mech))
s18_cli_df <- data.frame(
  family = "Clinical outcomes (Table 2)",
  appraisal = ifelse(s18_cj$appraisal == "probability", "Probability", "Cost"),
  joint = s18_cj$std_beta, alone = s18_ca$std_beta[s18_mm])
s18_plot_df <- rbind(s18_panel_df, s18_hyb_df, s18_cli_df)
s18_plot_df$family <- factor(s18_plot_df$family, levels = unique(s18_plot_df$family))
s18_plot <- ggplot(s18_plot_df, aes(x = joint, y = alone, colour = appraisal)) +
  geom_abline(slope = 1, intercept = 0, colour = PAL_SUMMARY[["Neutral"]], linetype = "dashed") +
  geom_hline(yintercept = 0, colour = "grey85") +
  geom_vline(xintercept = 0, colour = "grey85") +
  geom_point(size = 2, alpha = 0.8) +
  facet_wrap(~ family, scales = "free") +
  scale_colour_manual(values = PAL_SUMMARY[c("Probability", "Cost")], name = "Appraisal") +
  labs(title = "Each appraisal entered jointly and alone",
       subtitle = "Standardized estimates; dashed line = same estimate in both models",
       x = "Joint model (probability and cost together)", y = "Appraisal entered alone") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
save_summary(s18_plot, "S18_single_appraisal_joint_vs_alone.png", width = 10, height = 4.5)
rm(s18_pj, s18_panel_df, s18_pa, s18_mm, s18_hyb_df, s18_cj, s18_ca, s18_cli_df,
   s18_plot_df, s18_plot, k)


## =============================================================================
## END OF SCRIPT: closing note, total run time, session info
## =============================================================================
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
