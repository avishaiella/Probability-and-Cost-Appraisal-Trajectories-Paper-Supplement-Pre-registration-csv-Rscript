# Changing Expectations: Probability and Cost Appraisals of Negative Evaluation During Online Public Speaking Exposure

Data, analysis code, preregistration and supplementary materials for the
manuscript of the same name (under review). Blinded copies are provided for
anonymous peer review.

**Reviewers:** to get all files at once, click **ZIP** at the top left of this
page (next to "Search files"). This downloads the whole folder; unzip it and
open the documents or run the scripts from there.

## Contents

| File | What it is |
|---|---|
| `PCQ_manuscript_JCCP_v43_BLINDED.docx` | Main manuscript, blinded for review. |
| `PCQ_Supplement_JCCP_v43_BLINDED.docx` | Supplementary materials: Sections S1–S19, Tables S1–S26, Figures S1–S2. |
| `osf_prereg.docx` | The preregistration, AsPredicted template, transcribed verbatim from the OSF record. Registered before data collection, with one amendment adding the 6-month follow-up. |
| `R/PCQ_v43_lag_specific_model.R` | Eight-assessment panel model reported in the main text, with the Session 1 to 2 lagged paths estimated separately: Figure 2, the Table 3 panel rows and supplement Section S19 (Tables S24–S26), including the positive affect model. |
| `R/PCQ_v43_direct_path_model.R` | The candidate structures compared with lagged paths equal across transitions (supplement Table S23). The other two panel-model scripts repeat its data preparation and model builder, so each script runs on its own. |
| `R/PCQ_v43_four_construct_check.R` | Tests adding pre-speech positive affect as a fourth construct and checks the cost path to positive affect in the equal-paths model (supplement Section S19). |
| `csv/v43_*.csv`, `figures/figure2_lag_specific_riclpm.png`, `sessionInfo_v43_lag_specific.txt` | Output of `PCQ_v43_lag_specific_model.R`, as reported. |
| `figures/summary/` | One summary graph per script section (file names start with the section number), written when the scripts run. |
| `R/PCQ_v43_reproduction.R` | All other reported analyses, tables and figures, including the four-occasion panel model retained as a sensitivity analysis. |
| `data/pcq_analysis_public.csv` | Analysis dataset: 352 participants, item-level responses, no identifying information. |
| `data/data_corrections_v43.csv` | Every cell of the analysis dataset that was corrected from an earlier version of the data file, with the original and corrected values and the reason. |

## Reading and running the code line by line

The scripts are written so that they can be read and run one line at a time.
Open a script in RStudio, set the working directory to this folder (Session >
Set Working Directory), and press Ctrl+Enter (Cmd+Enter on a Mac) to run each
line in turn, or run the whole file.

- Each script is divided into numbered sections. Every section opens with a
  banner stating what it does, what it produces (with the table or figure of
  the paper it belongs to) and what it needs from earlier sections.
- Within a section, numbered steps are preceded by a short comment saying what
  the step does and, where it is not obvious, why.
- There is one statement per line. Helper functions are used only for steps
  that repeat, are defined at the top of the section that uses them, and are
  described there.
- Every section ends with a summary graph of what the section found. It is shown
  in the Plots pane and saved to `figures/summary/`.
- Run the sections of a script in order: later sections use objects and saved
  model files that earlier sections create.

## Reproducing the results

Requires R (developed under 4.6.0) and the packages the script checks for in its
preflight block: `lme4`, `lmerTest`, `lavaan`, `emmeans`, `broom.mixed`, `car`,
`dplyr`, `tidyr`, `purrr`, `tibble`, `readr`, `readxl`, `ggplot2`, `MissMech`,
and `MASS` (installed with R).

```
Rscript R/PCQ_v43_direct_path_model.R
Rscript R/PCQ_v43_four_construct_check.R
Rscript R/PCQ_v43_lag_specific_model.R
Rscript R/PCQ_v43_reproduction.R
```

All four scripts are in `R/`. Run them from this folder, the one that holds `R/` and `data/`; their outputs are written here. `PCQ_v43_direct_path_model.R` needs `lavaan` and `ggplot2`, uses up to the number of cores in `PCQ_CORES`, caches its fits in `v43_direct_path_fits/`, and writes `csv/v43_direct_path_*.csv`, `figures/figure2_direct_path_riclpm.png` and `sessionInfo_v43_direct_path.txt`.

`PCQ_v43_four_construct_check.R` runs after the direct-path script: it repeats that script's data preparation and model builder, uses its saved selected model (`v43_direct_path_fits/A.rds`) for start values, and writes `csv/v43_four_construct_specs.csv` and `csv/v43_cost_positive_affect_checks.csv`.

`PCQ_v43_lag_specific_model.R` needs `lavaan` and `ggplot2` and runs on its own: its Section 0 repeats the data preparation, parcels and model builder of `PCQ_v43_direct_path_model.R`. It fits its models in three stages, caches them in `v43_fits/`, uses up to `PCQ_CORES` cores (default 8; about 25 minutes with 8), and writes `csv/v43_*.csv`, `figures/figure2_lag_specific_riclpm.png` and `sessionInfo_v43_lag_specific.txt`.

`PCQ_v43_reproduction.R` reads `data/pcq_analysis_public.csv` (override the
location with the `PCQ_DATA_PATH` environment variable), checks the data
(every scale total within its possible range and consistent with its items; no
state measure at a session where the cartoon-audience alternative was chosen),
takes roughly fifteen minutes, and writes its tables to `csv/`, its figures to
`figures/`, fitted model objects to `*.rds`, and a session record to
`sessionInfo_v43_reproduction.txt`. Section 16 of the output is a checklist that recomputes
values quoted in the Results and the supplement, each beside its source.

The complete-case sensitivity of supplement Section S17 is a second pass of the
same script over the filtered file the first pass writes:

```
Rscript R/PCQ_v43_reproduction.R
mkdir -p sens_no_cartoon/data
cp R/PCQ_v43_reproduction.R sens_no_cartoon/
cp data/pcq_analysis_no_cartoon.csv sens_no_cartoon/data/
cd sens_no_cartoon && PCQ_SENSITIVITY=1 PCQ_DATA_PATH=data/pcq_analysis_no_cartoon.csv Rscript PCQ_v43_reproduction.R && cd ..
Rscript R/PCQ_v43_reproduction.R
```

The third call writes `csv/no_cartoon_comparison.csv`, which is supplement
Table S21. Nothing is re-implemented for the sensitivity analysis: it is the
same code over a smaller sample.

## Numerical precision

The latent panel models are fitted iteratively and stop once the fit can no
longer be improved within the optimizer's tolerance. Rerunning the scripts,
on another computer or on the same one at a different time, can therefore
change estimates, standard errors and test statistics beyond the third
decimal. The values reported in the paper do not change at the precision
reported. Models reported as not admissible can differ more, because they
have no well-defined solution; one of them, in Section 12 of
`PCQ_v43_reproduction.R`, may fail to converge at all, in which case the
script says so and continues.

## The reported panel model

The main-text panel model (Figure 2) uses all eight pre- and post-speech
assessments of state anxiety, probability and cost. Each pre-speech level
predicts the next pre-speech level directly, and in-session change (post minus
pre) adds to that prediction. Each construct has a random intercept that covaries
with its own Session 1 within-person component (Andersen, 2022) and a person-specific
in-session factor. The lagged paths from Session 1 to Session 2 are estimated
separately, because Session 1 alone included psychoeducation, preceded the imagery
manipulation and used one audience for everyone; the Session 2 to 3 and 3 to 4
paths are held equal. The structure was selected from 14 candidates with equal
paths (admissibility, likelihood-ratio tests, information criteria, use of all
assessments); in the standard test of time-invariance, equal paths across all transitions
fit worse than paths free at every transition, and the Session 2 to 3 and 3 to 4
paths could be held equal (likelihood-ratio tests; AIC agreed), although BIC
favored equal paths. Because selection followed
inspection of the data, it is a model-based respecification. Supplement Section S19 reports each
candidate, the transition-specific versions and the paths into anxiety across
specifications.

The secondary panel model replaces state anxiety with positive affect, because models
with all four constructs were not admissible apart from one restricted variant
(supplement Section S19).

The earlier four-occasion pre-speech model is retained as a sensitivity analysis.
It is fitted by Section 5 of `PCQ_v43_reproduction.R` and reported in supplement
Sections S11 and S12. The switch `FREE_RI_T1_OWN` near the top of that script
controls its initial condition. Its figure,
`figures/figure_riclpm_freed_anx_all.png`, is no longer main-text Figure 2.

## How the script is organized

The header of `PCQ_v43_reproduction.R` explains how to run it and the conventions it uses, and lists all 18 sections and names the part of the paper each one
produces. In outline: Section 1 covers the Aim 1 trajectory models and the Aim 3
clinical-outcome models (Figure 1, Table 2); Sections 2 to 8 the measurement
work and the Aim 2 four-occasion panel and multilevel models (Table 1,
supplement Figure S2);
Section 9 the condition sensitivity analyses reported in supplement Section S6;
Sections 10 to 15 the remaining supplementary analyses; Section 16 the results checklist;
Section 17 the complete-case comparison; and Section 18 the single-appraisal models of supplement Section S18 (Table S22), which refit the panel, next-session-anxiety and clinical-outcome models with each appraisal entered alone. Section 12 (why the reciprocal
multilevel models were dropped) is retained but no longer reported in the paper.

## Data corrections

Three errors in an earlier version of the data file were corrected (all listed cell by cell in
`data/data_corrections_v43.csv`):

1. Participant 328's 6-month BFOES (total and subscales), LSAS-SR and OASIS
   were stored as 0, the value an unanswered questionnaire takes when its items
   are summed (the BFOES cannot score below 16). They are now missing, as in
   the parent trial's data file.
2. PANAS-PA totals had been kept at the 21 Session 2 and 3 cartoon-audience
   choices although their item responses, and the BSAM and PCQ of the same
   sessions, were missing. They are now missing too.
3. The BFOES total and its inter-valent subscale omitted scored item 20. The
   total is now the 16-item score (16–80) described in the Method and used by
   the parent trial.

## Notes on the data

PCQ subscale totals are stored on the 7–35 scale. State anxiety (BSAM) and
positive affect (PANAS-PA) are stored as mean item scores and are multiplied by
6 and 5 respectively inside the script, so coefficients are reported on the raw
total scales used in the manuscript. Column stems use `likelihood` for the
probability subscale and `consequences` for the cost subscale. The column
`final_condition` keeps the trial's working labels: `Exposure Only` is exposure
only, `Self-Talk` is exposure with self-imagery, and `Imagined Supportive Other`
is exposure with other-imagery.

## License

Code and documentation are released under the MIT License (`LICENSE`).
