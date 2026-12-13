## =============================================================================
## PCQ v43: the lag-specific eight-assessment RI-CLPM reported in the main text
## (Figure 2, Table 3 panel rows) and supplement Section S19 (Tables S24-S26;
## Table S23, the structures compared with equal paths, comes from PCQ_v43_direct_path_model.R).
##
## Run from the project folder, the one that holds R/ and data/pcq_analysis_public.csv:
##     Rscript R/PCQ_v43_lag_specific_model.R
## or open it in RStudio, set the working directory to the project folder and run it line by line.
## The script is self-contained: Section 0 repeats the data preparation and model builder of
## PCQ_v43_direct_path_model.R (Sections 1-2) without that script's fits.
## Requires lavaan and ggplot2; uses up to PCQ_CORES cores (default 8); about 25 minutes with 8 cores.
## Writes csv/v43_*.csv, figures/figure2_lag_specific_riclpm.png, v43_fits/*.rds (fitted models,
## reused if present), sessionInfo_v43_lag_specific.txt and summary graphs in figures/summary/.
##
## Selected model. For each construct x (anxiety B, probability L, cost C) and
## session t = 1..4:
##     pre(t)  = RI + w(t)
##     post(t) = RI + P + w(t) + d(t)        d(t) = in-session change (post - pre)
##     d(t)    ~ a * w(t)                    (all three constructs, same session)
##     w(t+1)  ~ k * w(t) + kd * d(t)        (all three constructs)
## The Session 1 -> 2 lagged paths are estimated separately (labels kF_ for the
## pre-speech level and kG_ for in-session change); the Session 2 -> 3 and
## 3 -> 4 paths are held equal (kL_, kD_). Each random intercept covaries with
## its own Session 1 deviation. Session 1 differs by design: it was the first
## exposure, and every participant faced the same three-person audience.
## Positive affect model: every construct has an in-session (gain) random intercept.
##
## Reporting convention. The model is fitted with d(t) = post - pre, so a decline
## during the speech is negative. Every reported path FROM in-session change, and
## every correlation between in-session change and a level, is reported for the
## in-session REDUCTION, pre - post (= -d): the sign of the estimate is flipped,
## and its SE and p are unchanged. A negative path then means that a larger
## reduction predicts a lower next-session score. Fit, Wald tests and total paths
## (kF + kG*a, in which both factors flip) are unaffected.
## =============================================================================

## ---- Setup: packages, options, output folders --------------------------------
suppressPackageStartupMessages({
  library(lavaan)
  library(parallel)
  library(ggplot2)
})

## Number of cores for parallel fitting (override with the PCQ_CORES environment variable)
CORES <- as.integer(Sys.getenv("PCQ_CORES", "8"))
## Analysis data file (override with the PCQ_DATA_PATH environment variable)
data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")

## Output folders
for (folder in c("csv", "figures", "v43_fits")) dir.create(folder, showWarnings = FALSE)
rm(folder)

## Wide console, so the tables below print on one line
options(width = 200)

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


## =============================================================================
## SECTION 0. Setup: data, parcels and model builder
## =============================================================================
## What it does : identical to Sections 1-2 of PCQ_v43_direct_path_model.R (parcels at the eight
##                assessments in Session 1 SD units; the lavaan syntax builder build(), the fitting
##                function and the admissibility check). Builders this script does not use are left out.
## Produces     : data frame d; functions meas(), build(), fit_dp(), admissible(); prints the sample size.
## Needs        : data file only.

## ---- 0.1 Constants ------------------------------------------------------------------
## Optimizer limits used for every model
CTL <- list(iter.max = 30000, eval.max = 60000)

## Assessment numbers 1..8: pre-speech assessments are 1, 3, 5, 7 and post-speech 2, 4, 6, 8
PRE <- c(1, 3, 5, 7)
POST <- c(2, 4, 6, 8)

## Number of items per construct (B anxiety, L probability, C cost, A positive affect), and the item
## column names in the data file (first %d = item number, second %d = session)
NITEMS <- c(B = 6, L = 7, C = 7, A = 5)
STEM <- list(pre  = c(B = "bsam_pre_speech_%d_p%d",
                      L = "pcq_pre_likelihood_%d_p%d",
                      C = "pcq_pre_consequences_%d_p%d",
                      A = "panas_pre_speech_%d_p%d"),
             post = c(B = "bsam_post_speech_%d_p%d",
                      L = "pcq_post_likelihood_%d_p%d",
                      C = "pcq_post_consequences_%d_p%d",
                      A = "panas_post_speech_%d_p%d"))

## ---- 0.2 Read the data ----------------------------------------------------------
raw <- read.csv(data_path, check.names = FALSE)

## ---- 0.3 Assign items to parcels ------------------------------------------------
## One-factor CFA of each construct's Session 1 pre-speech items; items are ranked by standardized
## loading and dealt to parcels in the order 1, 2, 3, 3, 2, 1, so the parcels are balanced.
parcel_items <- list()
for (v in names(NITEMS)) {
  item_cols <- sprintf(STEM$pre[v], seq_len(NITEMS[v]), 1)
  item_cfa <- cfa(paste0("f =~ ", paste(item_cols, collapse = " + ")),
                  data = raw, missing = "fiml", std.lv = TRUE)
  item_loadings <- standardizedSolution(item_cfa)
  item_loadings <- item_loadings[item_loadings$op == "=~", ]
  item_rank <- seq_len(NITEMS[v])[order(item_loadings$est.std, decreasing = TRUE)]
  parcel_items[[v]] <- split(item_rank, rep_len(c(1, 2, 3, 3, 2, 1), NITEMS[v]))
}
rm(item_cols, item_cfa, item_loadings, item_rank)

## ---- 0.4 Parcel scores at the eight assessments --------------------------------
## Column <construct><assessment>_<parcel>, e.g. B3_2 = anxiety, Session 2 pre-speech, parcel 2.
## Assessment k = 2(t - 1) + 1 is the pre-speech and k + 1 the post-speech assessment of session t.
## A parcel is the mean of its items (missing if any item is missing).
d <- data.frame(pid = raw$participant_id, arm = raw$final_condition)
for (v in names(NITEMS)) {
  for (t in 1:4) {
    for (ph in c("pre", "post")) {
      k <- 2 * (t - 1) + (ph == "post") + 1
      for (p in 1:3) {
        item_names <- sprintf(STEM[[ph]][v], parcel_items[[v]][[as.character(p)]], t)
        d[[sprintf("%s%d_%d", v, k, p)]] <- rowMeans(raw[, item_names, drop = FALSE], na.rm = FALSE)
      }
    }
  }
}
rm(t, ph, k, p, item_names)

## ---- 0.5 Scale each construct by its Session 1 pre-speech SD --------------------
## The SD is of the person's mean of the three Session 1 pre-speech parcels.
for (v in names(NITEMS)) {
  sd_session1 <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
  for (k in 1:8) {
    for (p in 1:3) {
      col <- sprintf("%s%d_%d", v, k, p)
      d[[col]] <- d[[col]] / sd_session1
    }
  }
}
rm(v, k, p, col, sd_session1)

## ---- 0.6 Condition dummies and the cartoon-audience flag ------------------------
d$armS <- as.numeric(d$arm == "Self-Talk")                  # exposure with self-imagery
d$armO <- as.numeric(d$arm == "Imagined Supportive Other")  # exposure with other-imagery
## cartoon = TRUE if the participant chose the cartoon alternative (coded 0) at any audience choice
audience_cols <- c("audience_choice_p2", "audience_choice_p3", "audience_choice_baseline_p4")
d$cartoon <- rowSums(sapply(audience_cols, function(cl) !is.na(raw[[cl]]) & raw[[cl]] == 0)) > 0
rm(audience_cols)

## ---- 0.7 Sample size and observed probability assessments ----------------------
cat(sprintf("N = %d; probability assessments observed: %d of 8 occasions, %d at the 4 pre-speech occasions\n",
            nrow(d),
            sum(!is.na(d[, grep("^L[1-8]_1$", names(d))])),
            sum(!is.na(d[, grep("^L[1357]_1$", names(d))]))))

## ---- 0.8 Model builder functions --------------------------------------------------

## meas(): measurement part for one construct x over the eight assessments.
## In : construct code. Out: character vector of lavaan statements (occasion factors F with equal
## loadings across occasions, equal parcel intercepts, and one method factor M per parcel).
meas <- function(x) {
  s <- c()
  for (k in 1:8) {
    s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", x, k, x, k, x, x, k, x, x, k))
    for (p in 1:3) s <- c(s, sprintf("%s%d_%d ~ i%s%d*1", x, k, p, x, p))
  }
  for (p in 1:3) {
    s <- c(s,
           paste0("M", x, p, " =~ ", paste(sprintf("1*%s%d_%d", x, 1:8, p), collapse = " + ")),
           sprintf("M%s%d ~~ M%s%d", x, p, x, p))
  }
  s
}

## build(): lavaan syntax of the eight-assessment RI-CLPM with lagged paths equal across transitions.
## Out: one character string.
## In : V        constructs (outcome first)
##      Pset     constructs with a person in-session factor P
##      ic       "own": each random intercept covaries with its own Session 1 deviation w1; "none": not
##      cross0   TRUE: covariances of person factors of different type AND different construct fixed at 0
##      slopes   constructs with a linear slope across sessions (LCM-SR)
##      restrict TRUE: kL = kD (alternating model)
##      noD      TRUE: no path from in-session change to the next session
##      byT      TRUE: every lagged path free at each transition
##      ft       function(kind, y, x) that is TRUE for lagged paths free by transition
##      lagA     TRUE: adds the previous across-session change as a predictor of anxiety
##      armcov   "RI": condition predicts the random intercepts; "RIw": also w2-w4
##      same     TRUE: adds the appraisal rated at the outcome assessment (the structure of the Table 1 predictors)
build <- function(V = c("B", "L", "C"), Pset = V, ic = "own", cross0 = TRUE, slopes = character(0),
                  restrict = FALSE, noD = FALSE, byT = FALSE, ft = NULL, lagA = FALSE,
                  armcov = "none", same = FALSE) {
  s <- c()
  ## per construct: measurement, random intercept RI, optional P and slope S, deviations w and changes d
  for (x in V) {
    s <- c(s, meas(x))
    s <- c(s, sprintf("F%s1 ~ 0*1", x), sprintf("F%s%d ~ 1", x, 2:8))   # occasion means, first fixed at 0
    s <- c(s, sprintf("F%s%d ~~ 0*F%s%d", x, 1:8, x, 1:8))              # occasion variance carried by RI, P, w, d
    s <- c(s, paste0("RI", x, " =~ ", paste(sprintf("1*F%s%d", x, 1:8), collapse = " + ")))
    s <- c(s, sprintf("RI%s ~~ RI%s", x, x))
    if (x %in% Pset) {
      s <- c(s, paste0("P", x, " =~ ", paste(sprintf("%d*F%s%d", rep(0:1, 4), x, 1:8), collapse = " + ")))
      s <- c(s, sprintf("P%s ~~ P%s", x, x))
    }
    if (x %in% slopes) {
      s <- c(s, paste0("S", x, " =~ ", paste(sprintf("%d*F%s%d", rep(0:3, each = 2), x, 1:8), collapse = " + ")))
      s <- c(s, sprintf("S%s ~~ S%s", x, x))
    }
    for (t in 1:4) {
      s <- c(s, sprintf("w%s%d =~ 1*F%s%d + 1*F%s%d", x, t, x, PRE[t], x, POST[t]))
      s <- c(s, sprintf("d%s%d =~ 1*F%s%d", x, t, x, POST[t]))
    }
    s <- c(s, sprintf("w%s1 ~~ w%s1", x, x))
    s <- c(s, sprintf("w%s%d ~~ uw%s*w%s%d", x, 2:4, x, x, 2:4))   # equal residual variances, Sessions 2-4
    s <- c(s, sprintf("d%s%d ~~ ud%s*d%s%d", x, 1:4, x, x, 1:4))
    if (ic == "own") s <- c(s, sprintf("RI%s ~~ w%s1", x, x))
  }
  ## covariances among the person factors (RI, P, S)
  G <- rbind(data.frame(n = paste0("RI", V), tp = "RI", cn = V),
             if (length(Pset)) data.frame(n = paste0("P", Pset), tp = "P", cn = Pset),
             if (length(slopes)) data.frame(n = paste0("S", slopes), tp = "S", cn = slopes))
  for (i in seq_len(nrow(G) - 1)) {
    for (j in (i + 1):nrow(G)) {
      z <- cross0 && G$tp[i] != G$tp[j] && G$cn[i] != G$cn[j]
      s <- c(s, sprintf("%s ~~ %s%s", G$n[i], if (z) "0*" else "", G$n[j]))
    }
  }
  ## in-session change on the same session's pre-speech deviations (paths a)
  for (t in 1:4) {
    for (y in V) {
      s <- c(s, paste0("d", y, t, " ~ ", paste(sprintf("a_%s%s*w%s%d", y, V, V, t), collapse = " + ")))
    }
  }
  ## lagged paths into the next pre-speech deviation: from the previous deviation (kL) and in-session change (kD)
  for (t in 2:4) {
    for (y in V) {
      ## sf(): label suffix "_t" for paths free at this transition, "" for paths equal across transitions
      sf <- function(kind, x) if (byT || (!is.null(ft) && ft(kind, y, x))) paste0("_", t) else ""
      rl <- sprintf("kL_%s%s%s*w%s%d", y, V, vapply(V, function(x) sf("kL", x), ""), V, t - 1)
      if (lagA && y == "B") {
        rl <- if (t == 2) sprintf("k1_%s%s*w%s1", y, V, V) else sprintf("cL_%s%s*w%s%d", y, V, V, t - 1)
      }
      if (noD) {
        rd <- sprintf("0*d%s%d", V, t - 1)
      } else {
        rd <- sprintf("%s_%s%s%s*d%s%d", if (restrict) "kL" else "kD", y, V,
                      vapply(V, function(x) sf("kD", x), ""), V, t - 1)
      }
      if (lagA && y == "B" && t > 2) {
        rd <- c(rd, sprintf("h_%s%s*w%s%d", y, V, V, t - 2), sprintf("h_%s%s*d%s%d", y, V, V, t - 2))
      }
      if (same && y == "B") rd <- c(rd, sprintf("sm_B%s*w%s%d", c("L", "C"), c("L", "C"), t))
      s <- c(s, paste0("w", y, t, " ~ ", paste(c(rl, rd), collapse = " + ")))
    }
  }
  ## same-assessment covariances between constructs
  for (q in combn(V, 2, simplify = FALSE)) {
    s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
    for (t in 1:4) s <- c(s, sprintf("d%s%d ~~ rd%s%s*d%s%d", q[1], t, q[1], q[2], q[2], t))
    for (t in 2:4) {
      if (!(same && q[1] == "B")) s <- c(s, sprintf("w%s%d ~~ rw%s%s*w%s%d", q[1], t, q[1], q[2], q[2], t))
    }
  }
  ## condition as a predictor (dummies armS and armO)
  if (armcov != "none") {
    for (x in V) {
      s <- c(s, sprintf("RI%s ~ armS + armO", x))
      if (armcov == "RIw") s <- c(s, sprintf("w%s%d ~ armS + armO", x, 2:4))
    }
  }
  ## defined parameters: total paths tot_yx and the differences between them
  if (!byT && is.null(ft) && !lagA) {
    K <- if (restrict) "kL" else "kD"
    o <- V[1]
    for (y in V) {
      for (x in V) {
        if (noD) {
          s <- c(s, sprintf("tot_%s%s := kL_%s%s", y, x, y, x))
        } else {
          s <- c(s, sprintf("tot_%s%s := kL_%s%s + %s", y, x, y, x,
                            paste(sprintf("%s_%s%s*a_%s%s", K, y, V, V, x), collapse = " + ")))
        }
      }
    }
    if (all(c("L", "C") %in% V)) {
      s <- c(s,
             sprintf("dT := tot_%sL - tot_%sC", o, o),     # probability vs cost, into the outcome
             sprintf("dLO := tot_%sL - tot_L%s", o, o),    # probability -> outcome vs outcome -> probability
             sprintf("dCO := tot_%sC - tot_C%s", o, o),    # cost -> outcome vs outcome -> cost
             "dLC := tot_LC - tot_CL")
    }
  }
  if (same) for (x in c("L", "C")) s <- c(s, sprintf("T1in_%s := kD_B%s + sm_B%s", x, x, x))
  paste(unique(s), collapse = "\n")
}

## fit_dp(): fit a syntax with full-information ML for missing data.
## In : syntax, data, estimator ("ML" or "MLR"), start values ("default" or a fitted model). Out: lavaan fit.
fit_dp <- function(syn, data, est = "ML", start = "default") {
  suppressWarnings(sem(syn, data = data, missing = "fiml", estimator = est,
                       auto.cov.lv.x = FALSE, auto.cov.y = FALSE, control = CTL, start = start))
}

## admissible(): check a fit for convergence and an admissible latent covariance matrix.
## In : lavaan fit. Out: "admissible", "did not converge", or the problems found.
admissible <- function(f) {
  if (!lavInspect(f, "converged")) return("did not converge")
  psi <- lavInspect(f, "est")$psi
  psi <- (psi + t(psi)) / 2
  keep <- diag(psi) > 1e-8 & !grepl("^F", rownames(psi)) & !grepl("^arm", rownames(psi))
  Sx <- psi[keep, keep]
  neg <- rownames(psi)[diag(psi) < -1e-6 & !grepl("^F", rownames(psi))]
  ev <- min(eigen(Sx, only.values = TRUE)$values)
  R <- suppressWarnings(cov2cor(Sx))
  big <- any(abs(R[row(R) != col(R)]) > 1.0001)
  w <- c(if (length(neg)) paste("negative variance:", paste(neg, collapse = ", ")),
         if (ev < -1e-6) "latent covariance matrix not positive definite",
         if (big) "correlation beyond 1")
  if (length(w)) paste(w, collapse = "; ") else "admissible"
}

## ---- 0.9 Summary graph ------------------------------------------------------------
## Mean score (mean of the three parcels) at each assessment; filled = pre-speech, open = post-speech.
## Scores are in Session 1 pre-speech SD units, so compare the shape of each line, not the levels.
s00_df <- expand.grid(k = 1:8, construct = names(NITEMS), stringsAsFactors = FALSE)
s00_df$mean <- mapply(function(v, k) mean(rowMeans(d[, sprintf("%s%d_%d", v, k, 1:3)], na.rm = TRUE), na.rm = TRUE),
                      s00_df$construct, s00_df$k)
s00_df$phase <- ifelse(s00_df$k %% 2 == 1, "Pre-speech", "Post-speech")
s00_df$construct <- factor(c(B = "State anxiety", L = "Probability", C = "Cost", A = "Positive affect")[s00_df$construct],
                           levels = c("State anxiety", "Probability", "Cost", "Positive affect"))
s00_plot <- ggplot(s00_df, aes(x = k, y = mean, colour = construct)) +
  geom_line() +
  geom_point(aes(shape = phase), size = 2.5) +
  facet_wrap(~ construct, scales = "free_y") +
  scale_colour_manual(values = PAL_SUMMARY, guide = "none") +
  scale_shape_manual(values = c(`Pre-speech` = 16, `Post-speech` = 1), breaks = c("Pre-speech", "Post-speech")) +
  scale_x_continuous(breaks = c(1.5, 3.5, 5.5, 7.5), labels = paste("Session", 1:4)) +
  labs(title = "Mean scores at the eight assessments", x = NULL,
       y = "Mean (Session 1 pre-speech SD units)", shape = NULL) +
  theme_minimal()
save_summary(s00_plot, "lag_specific_S00_data.png")
rm(s00_df, s00_plot)


## =============================================================================
## SECTION 1. Model syntax and fits
## =============================================================================
## What it does : writes the selected lag-specific model and its alternatives, and fits them in three
##                stages (later stages start from earlier estimates); fits are saved and reused.
## Produces     : v43_fits/<name>.rds; the selected fit M and the equal-paths fit E.
## Needs        : d and build() (Section 0).

## ---- 1.1 Helper functions for this section ----------------------------------------
## combn(): as utils::combn, but returns an empty list when there are fewer than m elements, so that
## build() also works for a one-construct model (anx_only).
combn <- function(x, m, ...) if (length(x) < m) list() else utils::combn(x, m, ...)

## Constructs of the main model, and their names in the output tables
V <- c("B", "L", "C")
NM <- c(B = "anxiety", L = "probability", C = "cost", A = "positive affect")

## nodefs(): drop the defined parameters (lines with ":=") from a syntax. In/out: syntax string.
nodefs <- function(s) paste(grep(":=", strsplit(s, "\n")[[1]], value = TRUE, invert = TRUE), collapse = "\n")

## first_free(): free the Session 1 -> 2 lagged paths (kL_ -> kF_ for the level, kD_ -> kG_ for
## in-session change) in the regressions of the Session 2 deviations. In/out: syntax string.
first_free <- function(s) {
  L <- strsplit(s, "\n")[[1]]
  i <- grepl("^w[ABLC]2 ~ ", L)
  L[i] <- gsub("kD_", "kG_", gsub("kL_", "kF_", L[i]))
  paste(L, collapse = "\n")
}

## first_defs(): add the Session 1 -> 2 total paths first_yx = kF_yx + sum over z of kG_yz * a_zx.
## In : syntax string, constructs. Out: syntax string.
first_defs <- function(s, VV) {
  for (y in VV) {
    for (x in VV) {
      s <- paste0(s, "\n", sprintf("first_%s%s := kF_%s%s + %s", y, x, y, x,
                                   paste(sprintf("kG_%s%s*a_%s%s", y, VV, VV, x), collapse = " + ")))
    }
  }
  s
}

## first_into_B(): free only the Session 1 -> 2 paths into anxiety from the given predictors.
## In : syntax string, predictor codes. Out: syntax string.
first_into_B <- function(s, xs) {
  L <- strsplit(s, "\n")[[1]]
  i <- grepl("^wB2 ~ ", L)
  for (x in xs) {
    L[i] <- gsub(sprintf("kL_B%s\\*", x), sprintf("kF_B%s*", x), gsub(sprintf("kD_B%s\\*", x), sprintf("kG_B%s*", x), L[i]))
  }
  paste(L, collapse = "\n")
}

## last_into_B(): additionally free the Session 3 -> 4 paths into anxiety from the given predictors
## (kH_ level, kJ_ in-session change). In : syntax string, predictor codes. Out: syntax string.
last_into_B <- function(s, xs) {
  L <- strsplit(s, "\n")[[1]]
  i <- grepl("^wB4 ~ ", L)
  for (x in xs) {
    L[i] <- gsub(sprintf("kL_B%s\\*", x), sprintf("kH_B%s*", x), gsub(sprintf("kD_B%s\\*", x), sprintf("kJ_B%s*", x), L[i]))
  }
  paste(L, collapse = "\n")
}

## fp(): file of a saved fit. In: model name(s). Out: path(s) v43_fits/<name>.rds.
fp <- function(n) file.path("v43_fits", paste0(n, ".rds"))
## g(): read a saved fit. In: model name. Out: lavaan fit.
g <- function(n) readRDS(fp(n))

## fit_all(): fit (with ML, data d) every syntax in the named list J that has no saved fit yet, in
## parallel, and save each fit. In: list of syntaxes; start(name) gives the start values. Out: none.
fit_all <- function(J, start = function(n) "default") {
  invisible(mclapply(names(J)[!file.exists(fp(names(J)))], function(n) {
    f <- try(fit_dp(J[[n]], d, "ML", start(n)), silent = TRUE)
    if (!inherits(f, "try-error")) saveRDS(f, fp(n)) else message(n, " failed: ", f)
    NULL
  }, mc.cores = CORES, mc.preschedule = FALSE))
}

## ---- 1.2 Syntax of the selected model -------------------------------------------------
## Equal-paths model with the Session 1 -> 2 paths freed and their total paths defined.
## Run `cat(LAG)` to see the full lavaan syntax of the selected model.
LAG <- first_defs(first_free(build()), V)
PAV <- c("A", "L", "C")    # constructs of the positive-affect model

## ---- 1.3 Syntax of variants that need extra editing --------------------------------------
## Random intercepts covary with every construct's Session 1 deviation, not only their own
ri_w1_all <- apply(expand.grid(V, V), 1, function(r) sprintf("RI%s ~~ w%s1", r[1], r[2]))
syn_first_cross <- nodefs(first_free(paste0(build(ic = "none"), "\n", paste(ri_w1_all, collapse = "\n"))))
rm(ri_w1_all)

## Anxiety measured at the four pre-speech assessments only (no post-speech anxiety, so no anxiety
## in-session change): delete every statement or term that involves post-speech anxiety.
nopb_post <- paste(c(2, 4, 6, 8), collapse = "|")
nopb_lines <- strsplit(nodefs(first_free(build())), "\n")[[1]]
## post-speech occasion factors and parcel intercepts
nopb_lines <- nopb_lines[!grepl(sprintf("^(FB(%s) |B(%s)_[0-9] ~)", nopb_post, nopb_post), nopb_lines)]
nopb_lines <- gsub(" \\+ k[DG]_[BLC]B\\*dB[0-9]", "", nopb_lines)                  # paths from anxiety change
nopb_lines <- nopb_lines[!grepl("PB", nopb_lines) & !grepl("dB[0-9]", nopb_lines)]  # anxiety P and d statements
nopb_lines <- gsub(sprintf(" \\+ 1\\*B(%s)_[0-9]", nopb_post), "", nopb_lines)      # post-speech parcels in method factors
nopb_lines <- gsub(sprintf(" \\+ 1\\*FB(%s)", nopb_post), "", nopb_lines)           # post-speech occasions in RI and w
syn_no_post_B <- paste(nopb_lines, collapse = "\n")
stopifnot(!grepl("FB2|FB4|FB6|FB8|B2_|B4_|B6_|B8_|dB|PB", syn_no_post_B))
rm(nopb_post, nopb_lines)

## Anxiety's in-session change kept, but its paths to the next pre-speech levels fixed at 0
syn_zero_dB <- gsub("k[DG]_[BLC]B\\*(dB[0-9])", "0*\\1", nodefs(first_free(build())))

## ---- 1.4 Stage 1: fit with default start values ------------------------------------------
J1 <- list(
  lag          = LAG,
  equal        = build(),                                  # all lagged paths equal across transitions
  byT          = build(byT = TRUE),                        # every transition free
  first_none   = nodefs(first_free(build(ic = "none"))),   # conventional initial condition
  first_cross  = syn_first_cross,
  noPostB      = syn_no_post_B,
  prob_only    = nodefs(first_free(build(V = c("B", "L")))),
  cost_only    = nodefs(first_free(build(V = c("B", "C")))),
  anx_only     = nodefs(first_free(build(V = "B"))),
  PA_equal     = build(V = PAV, Pset = c("A", "L")))       # with all three in-session factors, equal paths are inadmissible
fit_all(J1)
M <- g("lag")

## ---- 1.5 Stage 2: start from the lag-specific or equal-paths estimates ----------------------
## byT_Pfix fixes the probability-cost in-session factor covariance at its value in the selected model.
pe0 <- parameterEstimates(M)
vPLC <- pe0$est[pe0$op == "~~" & pe0$lhs == "PL" & pe0$rhs == "PC"]
J2 <- list(
  first_into_B_LC  = first_into_B(build(), c("L", "C")),
  first_into_B_all = first_into_B(build(), c("B", "L", "C")),
  last_into_B_LC   = nodefs(last_into_B(first_free(build()), c("L", "C"))),
  last_into_B_all  = nodefs(last_into_B(first_free(build()), c("B", "L", "C"))),
  byT_Pfix         = sub("\nPL ~~ PC\n", sprintf("\nPL ~~ %.6f*PC\n", vPLC), build(byT = TRUE), fixed = TRUE),
  zeroDB           = syn_zero_dB,
  PA_lag_AL        = nodefs(first_free(build(V = PAV, Pset = c("A", "L")))),     # as PA_equal, Session 1 -> 2 free
  ## selected positive-affect model: every construct has an in-session factor
  PA_lag           = first_defs(first_free(build(V = PAV, Pset = PAV)), PAV))
stopifnot(grepl("PL ~~ 0.0", J2$byT_Pfix))
fit_all(J2, function(n) {
  if (n %in% c("first_into_B_LC", "first_into_B_all")) g("equal") else if (n %in% c("PA_lag", "PA_lag_AL")) g("PA_equal") else M
})

## ---- 1.6 Stage 3: robustness of the selected model (start from its estimates) --------------
## Each entry: s = syntax, e = estimator, d = data.
##   lag_MLR    robust (Huber-White) standard errors
##   lag_armRI  condition on the random intercepts
##   lag_nocart without the cartoon-alternative participants
##   equal_MLR  equal paths, robust SEs (for the scaled difference test)
J3 <- list(lag_MLR    = list(s = LAG, e = "MLR", d = d),
           lag_armRI  = list(s = first_defs(first_free(build(armcov = "RI")), V), e = "ML", d = d),
           lag_nocart = list(s = LAG, e = "ML", d = d[!d$cartoon, ]),
           equal_MLR  = list(s = build(), e = "MLR", d = d))
invisible(mclapply(names(J3)[!file.exists(fp(names(J3)))], function(n) {
  j <- J3[[n]]
  f <- try(fit_dp(j$s, j$d, j$e,
                  if (n == "lag_armRI") "default" else if (n == "equal_MLR") g("equal") else M),
           silent = TRUE)
  if (!inherits(f, "try-error")) saveRDS(f, fp(n)) else message(n, " failed: ", f)
  NULL
}, mc.cores = CORES, mc.preschedule = FALSE))
E <- g("equal")

## ---- 1.7 Summary graph ------------------------------------------------------------
## Free parameters of every model fitted in the three stages; open triangles mark fits that did not converge.
s01_stage <- c(setNames(rep("Stage 1", length(J1)), names(J1)),
               setNames(rep("Stage 2", length(J2)), names(J2)),
               setNames(rep("Stage 3", length(J3)), names(J3)))
s01_ids <- names(s01_stage)[file.exists(fp(names(s01_stage)))]
s01_info <- lapply(s01_ids, function(n) {
  f <- g(n)
  c(npar = as.numeric(lavInspect(f, "npar")), converged = as.numeric(lavInspect(f, "converged")))
})
s01_df <- data.frame(id = factor(s01_ids, levels = rev(s01_ids)),
                     stage = s01_stage[s01_ids],
                     npar = vapply(s01_info, function(x) x[["npar"]], 0),
                     status = ifelse(vapply(s01_info, function(x) x[["converged"]], 0) == 1, "Converged", "Did not converge"))
s01_plot <- ggplot(s01_df, aes(x = npar, y = id, shape = status)) +
  geom_point(size = 2.5, colour = PAL_SUMMARY[["Neutral"]]) +
  facet_grid(stage ~ ., scales = "free_y", space = "free_y") +
  scale_shape_manual(values = c(Converged = 16, `Did not converge` = 2), drop = FALSE) +
  labs(title = "Models fitted in Section 1", x = "Number of free parameters", y = "Model", shape = NULL) +
  theme_minimal()
save_summary(s01_plot, "lag_specific_S01_fits.png", height = 6)
rm(s01_stage, s01_ids, s01_info, s01_df, s01_plot)


## =============================================================================
## SECTION 2. Table S25: transition-specific versions and nested tests
## =============================================================================
## What it does : fit indices of the selected model and its transition-specific variants; likelihood-
##                ratio tests; Satorra-Bentler scaled test of the selected model against equal paths.
## Produces     : csv/v43_model_comparison.csv (Table S25), csv/v43_nested_tests.csv,
##                csv/v43_scaled_difference_test.csv.
## Needs        : saved fits (Section 1).

## ---- 2.1 Helper functions for this section ----------------------------------------
## fitrow(): one row of Table S25. In: model name and description. Out: one-row data frame of fit
## indices (bic2 = sample-size adjusted BIC) and admissibility.
fitrow <- function(id, lab) {
  f <- g(id)
  m <- fitMeasures(f, c("npar", "chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic", "bic2"))
  data.frame(id = id, model = lab, as.list(unclass(m)), admissible = admissible(f), check.names = FALSE)
}

## lrt(): likelihood-ratio test of two nested models. In: names of the free and the restricted model.
## Out: one-row data frame (chi-square difference, df difference, p).
lrt <- function(a, b) {
  x <- lavTestLRT(g(a), g(b))
  data.frame(free = a, restricted = b, dchisq = x$`Chisq diff`[2], ddf = x$`Df diff`[2], p = x$`Pr(>Chisq)`[2])
}

## ---- 2.2 Table S25 ----------------------------------------------------------------
rows <- list(
  c("lag", "Selected: Session 1 to 2 paths free, later transitions equal"),
  c("equal", "All lagged paths equal across transitions"),
  c("first_into_B_LC", "Equal paths; Session 1 to 2 paths from probability and cost to anxiety free"),
  c("first_into_B_all", "Equal paths; all Session 1 to 2 paths into anxiety free"),
  c("last_into_B_LC", "Selected plus Session 3 to 4 paths from probability and cost to anxiety free"),
  c("last_into_B_all", "Selected plus all Session 3 to 4 paths into anxiety free"),
  c("byT", "Every transition free"),
  c("byT_Pfix", "Every transition free; probability-cost in-session factor covariance fixed"),
  c("first_none", "Selected, conventional initial condition (random intercepts uncorrelated with Session 1)"),
  c("first_cross", "Selected, random intercepts covary with all Session 1 deviations"),
  c("zeroDB", "Selected, anxiety in-session change paths to next session fixed at 0"),
  c("noPostB", "Selected, anxiety at pre-speech assessments only (different data; fit not comparable)"))
## fitMeasures refits each model's baseline model, so the rows are computed in parallel
T23 <- do.call(rbind, mclapply(rows, function(r) fitrow(r[1], r[2]), mc.cores = CORES))
write.csv(T23, "csv/v43_model_comparison.csv", row.names = FALSE)
print(T23[, -2], digits = 5, row.names = FALSE)

## ---- 2.3 Likelihood-ratio tests of nested models -----------------------------------
LR <- do.call(rbind, list(lrt("lag", "equal"),
                          lrt("byT_Pfix", "equal"),
                          lrt("first_into_B_LC", "equal"),
                          lrt("first_into_B_all", "equal"),
                          lrt("last_into_B_LC", "lag"),
                          lrt("last_into_B_all", "lag"),
                          lrt("byT_Pfix", "lag"),
                          lrt("byT", "lag"),
                          lrt("lag", "zeroDB"),
                          lrt("PA_lag_AL", "PA_equal"),
                          lrt("PA_lag", "PA_lag_AL")))
write.csv(LR, "csv/v43_nested_tests.csv", row.names = FALSE)
print(LR, digits = 4, row.names = FALSE)

## ---- 2.4 Satorra-Bentler scaled difference test: selected model vs equal paths (robust SEs) ----
SB <- lavTestLRT(g("lag_MLR"), g("equal_MLR"), method = "satorra.bentler.2001")
write.csv(data.frame(free = "lag_MLR", restricted = "equal_MLR",
                     dchisq_scaled = SB[2, "Chisq diff"], ddf = SB[2, "Df diff"], p = SB[2, "Pr(>Chisq)"]),
          "csv/v43_scaled_difference_test.csv", row.names = FALSE)
print(SB)

## ---- 2.5 Summary graph ------------------------------------------------------------
## BIC of each variant minus BIC of the selected model (negative = preferred by BIC). The model with
## anxiety at pre-speech assessments only uses different data and is left out.
s02_df <- T23[T23$id != "noPostB", c("id", "bic")]
s02_df$dbic <- s02_df$bic - s02_df$bic[s02_df$id == "lag"]
s02_df$id <- factor(s02_df$id, levels = rev(s02_df$id))
s02_plot <- ggplot(s02_df, aes(x = dbic, y = id)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_col(fill = PAL_SUMMARY[["Neutral"]], width = .6) +
  labs(title = "Transition-specific variants compared with the selected model (Table S25)",
       x = "BIC difference from the selected model (lag)", y = NULL,
       caption = "Each model code is described in step 2.2 and in csv/v43_model_comparison.csv") +
  theme_minimal()
save_summary(s02_plot, "lag_specific_S02_model_comparison.png")
rm(s02_df, s02_plot)


## =============================================================================
## SECTION 3. Table S24: direct lagged paths of the selected model, by transition
## =============================================================================
## What it does : every lagged path of the selected model (reductions sign-flipped, see header) and the
##                total paths (Session 1 -> 2 and later transitions).
## Produces     : csv/v43_selected_paths.csv (Table S24), csv/v43_selected_total_paths.csv.
## Needs        : M (Section 1).

## ---- 3.1 Helper functions for this section ----------------------------------------
## paths(): every lagged path w(t) -> w(t+1) and d(t) -> w(t+1) among constructs VV of fit f, with
## paths from in-session change reported for the reduction (sign flipped).
## In : fit, constructs, model name. Out: data frame, one row per path and transition.
paths <- function(f, VV = V, model = "") {
  z <- standardizedSolution(f)
  pe <- parameterEstimates(f)
  out <- list()
  for (t in 1:3) for (y in VV) for (x in VV) for (k in c("w", "d")) {
    i <- which(z$op == "~" & z$lhs == paste0("w", y, t + 1) & z$rhs == paste0(k, x, t))
    if (!length(i)) next
    j <- which(pe$op == "~" & pe$lhs == paste0("w", y, t + 1) & pe$rhs == paste0(k, x, t))
    sg <- if (k == "d") -1 else 1   # reductions
    out[[length(out) + 1]] <- data.frame(
      model = model, transition = sprintf("%d to %d", t, t + 1), to = NM[y], from = NM[x],
      predictor = if (k == "w") "pre-speech level" else "in-session reduction",
      label = pe$label[j], b = sg * pe$est[j], se = pe$se[j],
      beta = sg * z$est.std[i], se_beta = z$se[i], p = z$pvalue[i])
  }
  do.call(rbind, out)
}

## tot(): total paths of fit f, Session 1 -> 2 (first_yx) and later transitions (tot_yx).
## In : fit, constructs. Out: data frame, one row per transition, outcome and predictor.
tot <- function(f, VV = V) {
  pe <- parameterEstimates(f)
  z <- standardizedSolution(f)
  do.call(rbind, lapply(c("first", "tot"), function(w) do.call(rbind, lapply(VV, function(y) do.call(rbind, lapply(VV, function(x) {
    l <- paste0(w, "_", y, x)
    data.frame(transition = if (w == "first") "1 to 2" else "later", to = NM[y], from = NM[x],
               b = pe$est[pe$op == ":=" & pe$lhs == l], se = pe$se[pe$op == ":=" & pe$lhs == l],
               beta = z$est.std[z$op == ":=" & z$lhs == l], p = pe$pvalue[pe$op == ":=" & pe$lhs == l])
  }))))))
}

## ---- 3.2 Lagged paths (Table S24); the paths into anxiety are printed --------------------
P <- paths(M, model = "lag")
write.csv(P, "csv/v43_selected_paths.csv", row.names = FALSE)
print(P[P$to == "anxiety", -1], digits = 3, row.names = FALSE)

## ---- 3.3 Total paths ------------------------------------------------------------------
TT <- tot(M)
write.csv(TT, "csv/v43_selected_total_paths.csv", row.names = FALSE)
print(TT, digits = 3, row.names = FALSE)

## ---- 3.4 Summary graph ------------------------------------------------------------
## Standardized lagged paths into next-session anxiety with 95% CIs, by transition (Session 2 -> 3 and
## 3 -> 4 are equal by design); reductions are sign-flipped as in the tables.
s03_lab <- c(anxiety = "State anxiety", probability = "Probability", cost = "Cost")
s03_df <- P[P$to == "anxiety", c("transition", "from", "predictor", "beta", "se_beta")]
s03_df$from <- factor(s03_lab[s03_df$from], levels = s03_lab)
s03_df$predictor <- paste("From", s03_df$predictor)
s03_plot <- ggplot(s03_df, aes(x = transition, y = beta, colour = from)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_pointrange(aes(ymin = beta - 1.96 * se_beta, ymax = beta + 1.96 * se_beta),
                  position = position_dodge(width = .5)) +
  facet_wrap(~ predictor) +
  scale_colour_manual(values = PAL_SUMMARY) +
  labs(title = "Lagged paths into next-session state anxiety, selected model (Table S24)",
       x = "Transition (session to session)", y = "Standardized path (95% CI)", colour = "From") +
  theme_minimal()
save_summary(s03_plot, "lag_specific_S03_selected_paths.png")
rm(s03_lab, s03_df, s03_plot)


## =============================================================================
## SECTION 4. Does each path change after Session 1? (Wald tests, selected model)
## =============================================================================
## What it does : tests whether each Session 1 -> 2 path equals its later-transition value
##                (level, in-session change, and both jointly).
## Produces     : csv/v43_first_vs_later_wald.csv.
## Needs        : M (Section 1).

## ---- 4.1 Helper functions for this section ----------------------------------------
## wald_rows(): Wald tests kF == kL (level), kG == kD (change) and both jointly, for the path x -> y.
## In : construct codes y (to) and x (from). Out: data frame with three rows.
wald_rows <- function(y, x) {
  cc <- c(level = sprintf("kF_%s%s == kL_%s%s", y, x, y, x), change = sprintf("kG_%s%s == kD_%s%s", y, x, y, x))
  cc <- c(cc, joint = paste(cc, collapse = "\n"))
  do.call(rbind, lapply(names(cc), function(n) {
    w <- lavTestWald(M, cc[[n]])
    data.frame(to = NM[y], from = NM[x], test = n, chisq = w$stat, df = w$df, p = w$p.value)
  }))
}

## ---- 4.2 Wald tests for all nine paths; the paths into anxiety are printed -------------
W <- do.call(rbind, lapply(V, function(y) do.call(rbind, lapply(V, function(x) wald_rows(y, x)))))
write.csv(W, "csv/v43_first_vs_later_wald.csv", row.names = FALSE)
print(W[W$to == "anxiety", ], digits = 3, row.names = FALSE)

## ---- 4.3 Summary graph ------------------------------------------------------------
## p values of the Wald tests on a -log10 scale (higher = stronger evidence that the Session 1 -> 2
## path differs from later transitions); dashed line at p = .05.
s04_lab <- c(anxiety = "State anxiety", probability = "Probability", cost = "Cost")
s04_df <- W
s04_df$from <- factor(s04_lab[s04_df$from], levels = s04_lab)
s04_df$to <- factor(paste("To", tolower(s04_lab[s04_df$to])), levels = paste("To", tolower(s04_lab)))
s04_plot <- ggplot(s04_df, aes(x = from, y = -log10(p), fill = test)) +
  geom_col(position = position_dodge(width = .8), width = .75) +
  geom_hline(yintercept = -log10(.05), linetype = "dashed", colour = "grey40") +
  facet_wrap(~ to) +
  scale_fill_manual(values = c(level = "#BDBDBD", change = "#7F7F7F", joint = "#3F3F3F")) +
  labs(title = "Session 1 -> 2 paths vs later transitions (Wald tests)",
       x = "From", y = "-log10(p)", fill = "Test") +
  theme_minimal()
save_summary(s04_plot, "lag_specific_S04_first_vs_later.png")
rm(s04_lab, s04_df, s04_plot)


## =============================================================================
## SECTION 5. Appraisals vs anxiety's own carry-over and habituation
## =============================================================================
## What it does : standardized differences between the appraisal paths into anxiety and anxiety's own
##                paths (level carry-over and in-session reduction), with delta-method SEs.
## Produces     : csv/v43_appraisal_vs_anxiety.csv.
## Needs        : M (Section 1).

## ---- 5.1 Standardized estimates and their covariance matrix -----------------------------
z <- standardizedSolution(M)
VS <- lavInspect(M, "vcov.std.all")
pt <- parTable(M)
fr <- pt[pt$free > 0, ]
fr <- fr[order(fr$free), ]
stopifnot(nrow(fr) == ncol(VS))
colnames(VS) <- rownames(VS) <- paste0(fr$lhs, fr$op, fr$rhs)

## ---- 5.2 Helper functions for this section ----------------------------------------
## contrast(): weighted sum of standardized paths into outcome l, estimates on the reported scale
## (reductions for d). In: outcome l, predictors r, weights w, number na of anxiety terms (the last na of
## r), description. Out: one-row data frame (appraisal part, anxiety part, difference, SE, z, p).
contrast <- function(l, r, w, na, what) {
  sg <- ifelse(grepl("^d", r), -1, 1)
  e <- sg * sapply(r, function(x) z$est.std[z$op == "~" & z$lhs == l & z$rhs == x])
  k <- match(paste0(l, "~", r), colnames(VS))
  dlt <- sum(w * e)
  wd <- w * sg
  se <- sqrt(drop(t(wd) %*% VS[k, k] %*% wd))
  ia <- seq_len(length(r)) > length(r) - na
  data.frame(outcome = l, comparison = what, appraisal = sum((w * e)[!ia]), anxiety = -sum((w * e)[ia]),
             difference = dlt, se = se, z = dlt / se, p = 2 * pnorm(-abs(dlt / se)))
}

## cf(): one appraisal path minus anxiety's own path, transition t -> t+1.
## In : transition t, appraisal prefix a, anxiety prefix b ("wL", "dB", ...), description. Out: one-row data frame.
cf <- function(t, a, b, lab) {
  contrast(paste0("wB", t + 1), paste0(c(a, b), t), c(1, -1), 1, sprintf("%d to %d: %s", t, t + 1, lab))
}

## ---- 5.3 The contrasts, for each transition ----------------------------------------------
D <- do.call(rbind, c(
  lapply(1:3, function(t) cf(t, "wL", "wB", "probability level vs anxiety level")),
  lapply(1:3, function(t) cf(t, "wC", "wB", "cost level vs anxiety level")),
  lapply(1:3, function(t) cf(t, "dL", "dB", "probability reduction vs anxiety reduction")),
  lapply(1:3, function(t) cf(t, "dC", "dB", "cost reduction vs anxiety reduction")),
  ## each path signed in its expected direction (levels +, reductions -): appraisals' four against anxiety's two
  lapply(1:3, function(t) contrast(paste0("wB", t + 1), paste0(c("wL", "dL", "wC", "dC", "wB", "dB"), t),
                                   c(1, -1, 1, -1, -1, 1), 2,
                                   sprintf("%d to %d: all four appraisal paths vs anxiety's two (signed in the expected direction)", t, t + 1)))))
write.csv(D, "csv/v43_appraisal_vs_anxiety.csv", row.names = FALSE)
print(D, digits = 3, row.names = FALSE)

## ---- 5.4 Summary graph ------------------------------------------------------------
## Each contrast (appraisal minus anxiety's own path, standardized) with its 95% CI, by transition.
s05_df <- D
s05_df$transition <- sub(":.*$", "", s05_df$comparison)
s05_df$what <- sub("^[0-9] to [0-9]: ", "", s05_df$comparison)
s05_df$what <- sub(" \\(signed in the expected direction\\)", "", s05_df$what)
s05_df$what <- factor(s05_df$what, levels = rev(unique(s05_df$what)))
s05_plot <- ggplot(s05_df, aes(x = difference, y = what, colour = transition)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_pointrange(aes(xmin = difference - 1.96 * se, xmax = difference + 1.96 * se),
                  position = position_dodge(width = .6)) +
  scale_colour_manual(values = c(`1 to 2` = "#3F3F3F", `2 to 3` = "#7F7F7F", `3 to 4` = "#BDBDBD")) +
  labs(title = "Appraisal paths vs anxiety's own paths into next-session anxiety",
       x = "Standardized difference (95% CI)", y = NULL, colour = "Transition") +
  theme_minimal()
save_summary(s05_plot, "lag_specific_S05_appraisal_vs_anxiety.png", width = 10)
rm(s05_df, s05_plot)


## =============================================================================
## SECTION 6. Table S26: paths into anxiety across specifications
## =============================================================================
## What it does : the lagged paths into anxiety in every variant and robustness model.
## Produces     : csv/v43_robustness_paths_into_anxiety.csv (Table S26); prints a wide version.
## Needs        : saved fits (Section 1).

## ---- 6.1 Helper functions for this section ----------------------------------------
## anxiety_paths_of(): the lagged paths into anxiety of one saved model, with its admissibility.
## In : model name. Out: data frame (rows of paths() with to = anxiety).
anxiety_paths_of <- function(n) {
  f <- g(n)
  VV <- intersect(V, sub("^RI", "", grep("^RI", lavNames(f, "lv"), value = TRUE)))   # constructs in this model
  p <- paths(f, VV, n)
  p <- p[p$to == "anxiety", ]
  p$admissible <- admissible(f)
  p
}

## ---- 6.2 Table S26 ------------------------------------------------------------------
RB <- do.call(rbind, lapply(c("lag", "lag_MLR", "lag_armRI", "lag_nocart", "equal",
                              "first_into_B_LC", "first_into_B_all", "last_into_B_LC", "last_into_B_all",
                              "byT", "byT_Pfix", "first_none", "first_cross", "zeroDB", "noPostB",
                              "prob_only", "cost_only", "anx_only"),
                            anxiety_paths_of))
write.csv(RB, "csv/v43_robustness_paths_into_anxiety.csv", row.names = FALSE)

## ---- 6.3 Wide version: one row per model and path, one column pair per transition ----------
wide <- reshape(RB[, c("model", "transition", "from", "predictor", "beta", "p")],
                idvar = c("model", "from", "predictor"), timevar = "transition", direction = "wide")
print(wide, digits = 2, row.names = FALSE)

## ---- 6.4 Summary graph ------------------------------------------------------------
## Standardized paths into next-session anxiety in every specification (filled = p < .05), by
## transition (columns) and predictor type (rows).
s06_lab <- c(anxiety = "State anxiety", probability = "Probability", cost = "Cost")
s06_df <- RB[, c("model", "transition", "from", "predictor", "beta", "p")]
s06_df$from <- factor(s06_lab[s06_df$from], levels = s06_lab)
s06_df$model <- factor(s06_df$model, levels = rev(unique(s06_df$model)))
s06_df$sig <- ifelse(s06_df$p < .05, "p < .05", "p >= .05")
s06_plot <- ggplot(s06_df, aes(x = beta, y = model, colour = from, shape = sig)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 2) +
  facet_grid(predictor ~ transition) +
  scale_colour_manual(values = PAL_SUMMARY) +
  scale_shape_manual(values = c(`p < .05` = 16, `p >= .05` = 1), na.translate = FALSE) +
  labs(title = "Paths into next-session state anxiety across specifications (Table S26)",
       x = "Standardized path", y = NULL, colour = "From", shape = NULL,
       caption = "Model codes are described in steps 1.6 and 2.2; prob_only and cost_only drop the other appraisal, anx_only drops both") +
  theme_minimal()
save_summary(s06_plot, "lag_specific_S06_robustness.png", width = 11, height = 9)
rm(s06_lab, s06_df, s06_plot)


## =============================================================================
## SECTION 7. Correlations and predictor overlap
## =============================================================================
## What it does : between- and within-person correlations of the selected model (reductions sign-flipped)
##                and the probability-cost correlation at each session.
## Produces     : csv/v43_correlations.csv, csv/v43_probability_cost_overlap.csv.
## Needs        : M (Section 1), z (Section 5).

## ---- 7.1 Correlations of random intercepts, deviations and changes ------------------------
C <- z[z$op == "~~" & z$lhs != z$rhs & (grepl("^RI", z$lhs) | grepl("^[wd][BLC][1-4]$", z$lhs)) & !grepl("^[FMP]", z$rhs),
       c("lhs", "rhs", "est.std", "se", "pvalue")]
fl <- xor(grepl("^d[BLC][1-4]$", C$lhs), grepl("^d[BLC][1-4]$", C$rhs))   # change with a level: flip for reductions
C$est.std[fl] <- -C$est.std[fl]
C$lhs <- sub("^d", "red", C$lhs)
C$rhs <- sub("^d", "red", C$rhs)
write.csv(C, "csv/v43_correlations.csv", row.names = FALSE)

## ---- 7.2 Probability-cost overlap: correlation of levels and of reductions, Sessions 1-3 ----
R <- cov2cor(lavInspect(M, "cov.lv"))
OV <- data.frame(session = 1:3,
                 r_level = sapply(1:3, function(t) R[paste0("wL", t), paste0("wC", t)]),
                 r_reduction = sapply(1:3, function(t) R[paste0("dL", t), paste0("dC", t)]))
write.csv(OV, "csv/v43_probability_cost_overlap.csv", row.names = FALSE)
print(OV, digits = 3, row.names = FALSE)

## ---- 7.3 Summary graph ------------------------------------------------------------
## Model-implied correlation between probability and cost at each session: pre-speech levels and
## in-session reductions.
s07_df <- rbind(data.frame(session = paste("Session", OV$session), what = "Pre-speech level", r = OV$r_level),
                data.frame(session = paste("Session", OV$session), what = "In-session reduction", r = OV$r_reduction))
s07_plot <- ggplot(s07_df, aes(x = session, y = r, fill = what)) +
  geom_col(position = position_dodge(width = .7), width = .65) +
  geom_hline(yintercept = 0, colour = "grey60") +
  scale_fill_manual(values = c(`Pre-speech level` = "#7F7F7F", `In-session reduction` = "#BDBDBD")) +
  coord_cartesian(ylim = c(min(0, s07_df$r), 1)) +
  labs(title = "Overlap of probability and cost (correlation)", x = NULL, y = "Correlation", fill = NULL) +
  theme_minimal()
save_summary(s07_plot, "lag_specific_S07_probability_cost_overlap.png")
rm(s07_df, s07_plot)


## =============================================================================
## SECTION 8. Secondary model: positive affect in place of anxiety
## =============================================================================
## What it does : lagged and total paths of the lag-specific positive-affect model (every construct
##                with an in-session factor), its fit, and Wald tests of Session 1 -> 2 vs later paths.
## Produces     : csv/v43_positive_affect_paths.csv, csv/v43_positive_affect_total_paths.csv,
##                csv/v43_positive_affect_wald.csv.
## Needs        : saved fits (Section 1), M.

## ---- 8.1 Lagged paths; the paths into positive affect are printed ------------------------
PA <- g("PA_lag")
PP <- paths(PA, PAV, "PA_lag")
write.csv(PP, "csv/v43_positive_affect_paths.csv", row.names = FALSE)
print(PP[PP$to == "positive affect", -1], digits = 3, row.names = FALSE)

## ---- 8.2 Total paths --------------------------------------------------------------------
PT <- tot(PA, PAV)
write.csv(PT, "csv/v43_positive_affect_total_paths.csv", row.names = FALSE)

## ---- 8.3 Admissibility and fit of the positive-affect models -----------------------------
cat("PA_lag:", admissible(PA), "\n")
print(round(fitMeasures(PA, c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic", "bic2")), 3))
print(round(fitMeasures(g("PA_equal"), c("chisq", "df", "aic", "bic", "bic2")), 3))

## ---- 8.4 Wald tests: Session 1 -> 2 paths from probability and cost vs later (level and change jointly) ----
PW <- do.call(rbind, lapply(c("L", "C"), function(x) {
  cc <- c(sprintf("kF_A%s == kL_A%s", x, x), sprintf("kG_A%s == kD_A%s", x, x))
  w <- lavTestWald(PA, paste(cc, collapse = "\n"))
  data.frame(to = "positive affect", from = NM[x], chisq = w$stat, df = w$df, p = w$p.value)
}))
write.csv(PW, "csv/v43_positive_affect_wald.csv", row.names = FALSE)
print(PW, digits = 3, row.names = FALSE)

## ---- 8.5 Fit of the selected (anxiety) model, for comparison --------------------------------
print(round(fitMeasures(M, c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic", "bic2")), 3))

## ---- 8.6 Summary graph ------------------------------------------------------------
## Standardized lagged paths into next-session positive affect with 95% CIs, by transition;
## reductions are sign-flipped as in the tables.
s08_lab <- c(`positive affect` = "Positive affect", probability = "Probability", cost = "Cost")
s08_df <- PP[PP$to == "positive affect", c("transition", "from", "predictor", "beta", "se_beta")]
s08_df$from <- factor(s08_lab[s08_df$from], levels = s08_lab)
s08_df$predictor <- paste("From", s08_df$predictor)
s08_plot <- ggplot(s08_df, aes(x = transition, y = beta, colour = from)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_pointrange(aes(ymin = beta - 1.96 * se_beta, ymax = beta + 1.96 * se_beta),
                  position = position_dodge(width = .5)) +
  facet_wrap(~ predictor) +
  scale_colour_manual(values = PAL_SUMMARY) +
  labs(title = "Lagged paths into next-session positive affect (secondary model)",
       x = "Transition (session to session)", y = "Standardized path (95% CI)", colour = "From") +
  theme_minimal()
save_summary(s08_plot, "lag_specific_S08_positive_affect.png")
rm(s08_lab, s08_df, s08_plot)


## =============================================================================
## SECTION 9. Figure 2 (notes are in the manuscript)
## =============================================================================
## What it does : between-person correlations, then draws main-text Figure 2 of the selected model.
## Produces     : csv/v43_between_person_correlations.csv; figures/figure2_lag_specific_riclpm.png;
##                sessionInfo_v43_lag_specific.txt.
## Needs        : M (Section 1).

## ---- 9.1 Between-person correlations drawn in Figure 2 ------------------------------------
## Random intercepts of the pre-speech level (RI) and of the in-session change (P, the person's typical
## post - pre; reported as reduction, so RI-P correlations are sign-flipped). RI-P covariances of
## different constructs are fixed at zero (cross0 = TRUE), hence se > 0 drops them.
zz <- standardizedSolution(M)
GI <- zz[zz$op == "~~" & zz$lhs != zz$rhs & grepl("^(RI|P)[BLC]$", zz$lhs) & grepl("^(RI|P)[BLC]$", zz$rhs) & zz$se > 0,
         c("lhs", "rhs", "est.std", "se", "pvalue")]
flipGI <- xor(grepl("^P", GI$lhs), grepl("^P", GI$rhs))
GI$r_reduction <- ifelse(flipGI, -1, 1) * GI$est.std
write.csv(GI, "csv/v43_between_person_correlations.csv", row.names = FALSE)
print(GI, digits = 3, row.names = FALSE)

## ---- 9.2 Figure constants ---------------------------------------------------------------
## Units are inches (asp = 1). Left: between-person part (in-session change random intercepts at
## x = fig_xQ, level random intercepts at fig_xR); right: the four sessions (pre-speech ovals at fig_xs,
## reduction ovals fig_dx to their right).
fig_SH <- 2.0                              # width of the in-session change random-intercept column
fig_z <- standardizedSolution(M)
fig_INK <- "#111111"                       # significant paths and outlines
fig_GR <- "#b0b0b0"                        # non-significant paths
fig_GT <- "#7a7a7a"                        # grey text
fig_th <- seq(0, 2 * pi, length.out = 120)
fig_Wd <- 13.2 + fig_SH
fig_y0 <- .55
fig_y1 <- 6.35
fig_xR <- 1.25 + fig_SH                    # level random intercepts: x, half-width, half-height
fig_aR <- .8
fig_bR <- .42
fig_xQ <- .55                              # in-session change random intercepts
fig_aQ <- .8
fig_bQ <- .42
fig_K <- c("L", "B", "C")
fig_NMc <- c(L = "Probability", B = "Anxiety", C = "Cost")
fig_yr <- c(L = 4.45, B = 2.95, C = 1.45)  # height of each construct row
fig_xs <- c(3.75, 6.45, 9.15, 11.85) + fig_SH
fig_aP <- .64                              # pre-speech ovals
fig_bP <- .29
fig_dx <- 1.17                             # distance from pre-speech oval to reduction oval
fig_aD <- .24                              # reduction ovals
fig_bD <- .2
fig_up <- c(L = 1, B = -1, C = -1)         # autoregressive arcs above (probability) or below the row

## ---- 9.3 Drawing helpers ------------------------------------------------------------------
## fig_g2(): standardized estimate and p. kind "w"/"d": path from construct x at session t to w(y, t+1)
## ("d" sign-flipped to the reduction); kind "cor": correlation of latent variables y and x. Out: c(est, p).
fig_g2 <- function(kind, t, y, x) {
  r <- if (kind == "cor") {
    fig_z[fig_z$op == "~~" & ((fig_z$lhs == y & fig_z$rhs == x) | (fig_z$lhs == x & fig_z$rhs == y)), ]
  } else {
    fig_z[fig_z$op == "~" & fig_z$lhs == paste0("w", y, t + 1) & fig_z$rhs == paste0(kind, x, t), ]
  }
  c((if (kind == "d") -1 else 1) * r$est.std[1], r$pvalue[1])
}
## fig_st(): significance stars. fig_fm(): label such as ".25**" or "−.10" (typographic minus, no leading zero).
fig_st <- function(p) if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
fig_fm <- function(b, p) paste0(ifelse(round(b, 2) < 0, "−", ""), sub("^0", "", sprintf("%.2f", abs(b))), fig_st(p))
## fig_hd(): filled arrowhead at p1 pointing away from p0.
fig_hd <- function(p0, p1, col, s = .12) {
  u <- (p1 - p0) / sqrt(sum((p1 - p0)^2))
  n <- c(-u[2], u[1])
  polygon(c(p1[1], p1[1] - s * u[1] + .38 * s * n[1], p1[1] - s * u[1] - .38 * s * n[1]),
          c(p1[2], p1[2] - s * u[2] + .38 * s * n[2], p1[2] - s * u[2] - .38 * s * n[2]),
          col = col, border = NA)
}
## fig_arr(): straight arrow p0 -> p1; both = TRUE for a two-headed arrow (a correlation).
fig_arr <- function(p0, p1, col, lwd, both = FALSE) {
  u <- (p1 - p0) / sqrt(sum((p1 - p0)^2))
  a <- p0 + both * .09 * u
  b <- p1 - .09 * u
  segments(a[1], a[2], b[1], b[2], col = col, lwd = lwd)
  fig_hd(p0, p1, col)
  if (both) fig_hd(p1, p0, col)
}
## fig_bez(): curved arrow (quadratic Bezier p0 -> control cc -> p1). Out: the 60 points of the curve.
fig_bez <- function(p0, cc, p1, col, lwd, both = FALSE) {
  t <- seq(0, 1, length.out = 60)
  Q <- cbind((1 - t)^2 * p0[1] + 2 * t * (1 - t) * cc[1] + t^2 * p1[1],
             (1 - t)^2 * p0[2] + 2 * t * (1 - t) * cc[2] + t^2 * p1[2])
  lines(Q[(if (both) 4 else 1):57, ], col = col, lwd = lwd)
  fig_hd(Q[55, ], p1, col)
  if (both) fig_hd(Q[6, ], p0, col)
  Q
}
## fig_eedge(): point on the ellipse (centre c0, half-axes a, b) in the direction of q.
fig_eedge <- function(c0, a, b, q) {
  dd <- q - c0
  c0 + dd / sqrt((dd[1] / a)^2 + (dd[2] / b)^2)
}
## fig_lab(): queue a coefficient label at point p (drawn at the end, over the lines).
fig_LB <- list()
fig_lab <- function(p, e, cex = .80) {
  fig_LB[[length(fig_LB) + 1]] <<- list(p = p, s = fig_fm(e[1], e[2]), sg = e[2] < .05, cex = cex)
}
## fig_lw(), fig_cl(): line width and colour of a path, by its estimate and significance.
fig_lw <- function(e) if (e[2] < .05) 1.2 + 2.6 * abs(e[1]) else 1.1
fig_cl <- function(e) if (e[2] < .05) fig_INK else fig_GR

## ---- 9.4 Open the figure file and draw the headings --------------------------------------
png("figures/figure2_lag_specific_riclpm.png", width = fig_Wd + 1.0, height = fig_y1 - fig_y0,
    units = "in", res = 300, pointsize = 19)
par(mar = c(0, 0, 0, 0), family = "Helvetica")
plot.new()
plot.window(c(-1.0, fig_Wd), c(fig_y0, fig_y1), xaxs = "i", yaxs = "i", asp = 1)
text(1.25 + fig_SH / 2, 6.12, "Between person", font = 2, cex = .95)
text(7.8 + fig_SH, 6.12, "Within person", font = 2, cex = .95)
segments(2.27 + fig_SH, .7, 2.27 + fig_SH, 6.25, col = "#cccccc")
text(fig_xQ, 5.40, "in-session reduction", cex = .66, col = fig_GT)
text(fig_xR, 5.40, "level", cex = .66, col = fig_GT)
for (fig_s in 1:4) text(fig_xs[fig_s] + if (fig_s < 4) fig_dx / 2 else 0, 5.72, paste("Session", fig_s), font = 2, cex = .88)
for (fig_s in 1:4) text(fig_xs[fig_s], 5.40, "pre-speech", cex = .66, col = fig_GT)
for (fig_s in 1:3) text(fig_xs[fig_s] + fig_dx, 5.40, "reduction (Δ)", cex = .66, col = fig_GT)

## ---- 9.5 Within person: lagged paths for each transition -----------------------------------
## Each construct's own level (arc) and reduction (straight arrow) paths, then the paths from
## probability and cost into anxiety.
for (fig_t in 1:3) {
  fig_a <- fig_xs[fig_t]
  fig_n <- fig_xs[fig_t + 1]
  for (fig_k in fig_K) {
    fig_y <- fig_yr[[fig_k]]
    fig_u <- fig_up[[fig_k]]
    fig_e <- fig_g2("w", fig_t, fig_k, fig_k)
    fig_Q <- fig_bez(c(fig_a + .2, fig_y + fig_u * fig_bP * .95), c((fig_a + fig_n) / 2, fig_y + fig_u * (fig_bP + .55)),
                     c(fig_n - .2, fig_y + fig_u * fig_bP * .95), fig_cl(fig_e), fig_lw(fig_e))
    fig_lab(fig_Q[30, ], fig_e)
    fig_e <- fig_g2("d", fig_t, fig_k, fig_k)
    fig_arr(c(fig_a + fig_dx + fig_aD, fig_y), c(fig_n - fig_aP, fig_y), fig_cl(fig_e), fig_lw(fig_e))
    fig_lab(c((fig_a + fig_dx + fig_aD + fig_n - fig_aP) / 2, fig_y + .16), fig_e)
  }
  for (fig_x in c("L", "C")) {
    fig_v <- if (fig_x == "L") -1 else 1
    fig_yB <- fig_yr[["B"]]
    fig_e <- fig_g2("w", fig_t, "B", fig_x)
    fig_p0 <- fig_eedge(c(fig_a, fig_yr[[fig_x]]), fig_aP, fig_bP, c(fig_a + .9, fig_yr[[fig_x]] + fig_v))
    fig_p1 <- fig_eedge(c(fig_n, fig_yB), fig_aP, fig_bP, c(fig_n - 1.2, fig_yB - fig_v))
    fig_arr(fig_p0, fig_p1, fig_cl(fig_e), fig_lw(fig_e))
    fig_lab(fig_p0 + .30 * (fig_p1 - fig_p0), fig_e)
    fig_e <- fig_g2("d", fig_t, "B", fig_x)
    fig_p0 <- fig_eedge(c(fig_a + fig_dx, fig_yr[[fig_x]]), fig_aD, fig_bD, c(fig_a + fig_dx + .3, fig_yr[[fig_x]] + fig_v))
    fig_p1 <- fig_eedge(c(fig_n, fig_yB), fig_aP, fig_bP, c(fig_n - .3, fig_yB - fig_v))
    fig_arr(fig_p0, fig_p1, fig_cl(fig_e), fig_lw(fig_e))
    fig_lab(fig_p0 + .55 * (fig_p1 - fig_p0), fig_e)
  }
}

## ---- 9.6 Between person: correlations among the random intercepts ---------------------------
## Level random intercepts: neighbours (straight) and probability-cost (arc)
for (fig_q in list(c("L", "B"), c("B", "C"))) {
  fig_e <- fig_g2("cor", 0, paste0("RI", fig_q[1]), paste0("RI", fig_q[2]))
  fig_arr(c(fig_xR, fig_yr[[fig_q[1]]] - fig_bR), c(fig_xR, fig_yr[[fig_q[2]]] + fig_bR), fig_cl(fig_e), 1.1, TRUE)
  fig_lab(c(fig_xR, mean(fig_yr[fig_q])), fig_e)
}
fig_e <- fig_g2("cor", 0, "RIL", "RIC")
fig_Q <- fig_bez(c(fig_xR - fig_aR * .78, fig_yr[["L"]] - fig_bR * .62), c(fig_xR - 1.35, fig_yr[["B"]]),
                 c(fig_xR - fig_aR * .78, fig_yr[["C"]] + fig_bR * .62), fig_cl(fig_e), 1.1, TRUE)
fig_lab(fig_Q[19, ], fig_e)
## Each level random intercept with its own Session 1 deviation
for (fig_k in fig_K) {
  fig_e <- fig_g2("cor", 0, paste0("RI", fig_k), paste0("w", fig_k, 1))
  fig_arr(c(fig_xR + fig_aR, fig_yr[[fig_k]]), c(fig_xs[1] - fig_aP, fig_yr[[fig_k]]), fig_cl(fig_e), fig_lw(fig_e), TRUE)
  fig_lab(c((fig_xR + fig_aR + fig_xs[1] - fig_aP) / 2, fig_yr[[fig_k]] + .17), fig_e)
}
## In-session change random intercepts: neighbours (straight) and probability-cost (arc)
for (fig_q in list(c("L", "B"), c("B", "C"))) {
  fig_e <- fig_g2("cor", 0, paste0("P", fig_q[1]), paste0("P", fig_q[2]))
  fig_arr(c(fig_xQ, fig_yr[[fig_q[1]]] - fig_bQ), c(fig_xQ, fig_yr[[fig_q[2]]] + fig_bQ), fig_cl(fig_e), 1.1, TRUE)
  fig_lab(c(fig_xQ, mean(fig_yr[fig_q])), fig_e)
}
fig_e <- fig_g2("cor", 0, "PL", "PC")
fig_Q <- fig_bez(c(fig_xQ - fig_aQ * .78, fig_yr[["L"]] - fig_bQ * .62), c(-1.25, fig_yr[["B"]]),
                 c(fig_xQ - fig_aQ * .78, fig_yr[["C"]] + fig_bQ * .62), fig_cl(fig_e), 1.1, TRUE)
fig_lab(fig_Q[30, ] + c(.05, 0), fig_e)
## Level with in-session change random intercept of the same construct (sign-flipped to the reduction)
for (fig_k in fig_K) {
  fig_e <- fig_g2("cor", 0, paste0("RI", fig_k), paste0("P", fig_k))
  fig_e[1] <- -fig_e[1]
  fig_arr(c(fig_xQ + fig_aQ, fig_yr[[fig_k]] - .12), c(fig_xR - fig_aR, fig_yr[[fig_k]] - .12), fig_cl(fig_e), fig_lw(fig_e), TRUE)
  fig_lab(c((fig_xQ + fig_aQ + fig_xR - fig_aR) / 2 + .05, fig_yr[[fig_k]] + if (fig_k == "B") -.36 else .06), fig_e)
}

## ---- 9.7 Labels (on white boxes), then the ovals on top -----------------------------------------
for (fig_l in fig_LB) {
  fig_f <- if (fig_l$sg) 2 else 1
  fig_w <- strwidth(fig_l$s, cex = fig_l$cex, font = fig_f)
  fig_h <- strheight("0", cex = fig_l$cex)
  rect(fig_l$p[1] - fig_w / 2 - .03, fig_l$p[2] - fig_h / 2 - .04, fig_l$p[1] + fig_w / 2 + .03, fig_l$p[2] + fig_h / 2 + .04,
       col = "white", border = NA)
  text(fig_l$p[1], fig_l$p[2], fig_l$s, cex = fig_l$cex, font = fig_f, col = if (fig_l$sg) fig_INK else fig_GT)
}
## in-session change random intercepts
for (fig_k in fig_K) {
  fig_y <- fig_yr[[fig_k]]
  polygon(fig_xQ + fig_aQ * cos(fig_th), fig_y + fig_bQ * sin(fig_th), col = "white", border = fig_INK, lwd = 1.3)
  text(fig_xQ, fig_y + .12, fig_NMc[fig_k], font = 2, cex = .78)
  text(fig_xQ, fig_y - .15, "Δ random intercept", cex = .62)
}
## level random intercepts, pre-speech ovals and reduction ovals
for (fig_k in fig_K) {
  fig_y <- fig_yr[[fig_k]]
  polygon(fig_xR + fig_aR * cos(fig_th), fig_y + fig_bR * sin(fig_th), col = "white", border = fig_INK, lwd = 1.3)
  text(fig_xR, fig_y + .12, fig_NMc[fig_k], font = 2, cex = .78)
  text(fig_xR, fig_y - .15, "random intercept", cex = .66)
  for (fig_s in 1:4) {
    polygon(fig_xs[fig_s] + fig_aP * cos(fig_th), fig_y + fig_bP * sin(fig_th), col = "white", border = fig_INK, lwd = 1.3)
    text(fig_xs[fig_s], fig_y, fig_NMc[fig_k], cex = .76)
    if (fig_s < 4) {
      polygon(fig_xs[fig_s] + fig_dx + fig_aD * cos(fig_th), fig_y + fig_bD * sin(fig_th), col = "white", border = fig_INK, lwd = 1.3)
      text(fig_xs[fig_s] + fig_dx, fig_y, "Δ", cex = .86)
    }
  }
}
invisible(dev.off())
rm(list = ls(pattern = "^fig_"))

## ---- 9.8 Summary graph ------------------------------------------------------------
## Between-person correlations drawn in Figure 2 with 95% CIs (RI = level random intercept,
## P = in-session reduction random intercept; correlations with P are on the reduction scale).
s09_code <- c(B = "anxiety", L = "probability", C = "cost")
s09_name <- function(v) paste(ifelse(grepl("^RI", v), "level", "reduction"), s09_code[sub("^(RI|P)", "", v)])
s09_df <- GI
s09_df$pair <- paste(s09_name(s09_df$lhs), "-", s09_name(s09_df$rhs))
s09_df$pair <- factor(s09_df$pair, levels = rev(s09_df$pair))
s09_plot <- ggplot(s09_df, aes(x = r_reduction, y = pair)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_pointrange(aes(xmin = r_reduction - 1.96 * se, xmax = r_reduction + 1.96 * se),
                  colour = PAL_SUMMARY[["Neutral"]]) +
  labs(title = "Between-person correlations of the random intercepts (Figure 2, left)",
       x = "Standardized correlation (95% CI)", y = NULL) +
  theme_minimal()
save_summary(s09_plot, "lag_specific_S09_between_person.png")
rm(s09_code, s09_name, s09_df, s09_plot)

## ---- 9.9 Session information ----------------------------------------------------------
writeLines(capture.output(sessionInfo()), "sessionInfo_v43_lag_specific.txt")
