## =============================================================================
## PCQ v43: can positive affect be added to the eight-assessment panel model as a
## fourth construct? (supplement Section S19, "Positive affect").
##
## State anxiety, probability and cost use all eight assessments, as in the main
## model. Positive affect enters at the four pre-speech assessments only. Eight
## variants differ in which constructs have a person-specific in-session factor,
## in the Session 1 initial condition of positive affect, and in whether
## pre-speech positive affect predicts in-session change.
##
## Run AFTER PCQ_v43_direct_path_model.R, from the project folder (the one that holds R/ and data/):
##     Rscript R/PCQ_v43_four_construct_check.R
## or open it in RStudio, set the working directory to the project folder and run it line by line.
## Dependency: the selected direct-path fit v43_direct_path_fits/A.rds (written by
## PCQ_v43_direct_path_model.R) supplies the start values of the four-construct models.
## Otherwise self-contained: Section 0 repeats the data preparation and model builder of
## PCQ_v43_direct_path_model.R (Sections 1-2).
## Requires lavaan and ggplot2; uses up to PCQ_CORES cores (default 8).
## Writes csv/v43_four_construct_specs.csv and, for the checks on the cost path to positive affect,
## csv/v43_cost_positive_affect_checks.csv; fits go to v43_direct_path_fits/H_*.rds and K_*.rds
## (reused if present); summary graphs to figures/summary/.
## =============================================================================

## ---- Setup: dependency check, packages, options, output folders --------------------
if (!file.exists("v43_direct_path_fits/A.rds")) {
  stop("Run PCQ_v43_direct_path_model.R first: its selected model supplies the start values.")
}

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
for (folder in c("csv", "figures", "v43_direct_path_fits")) dir.create(folder, showWarnings = FALSE)
rm(folder)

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
##                assessments in Session 1 SD units; the lavaan syntax builders, the fitting function
##                and the admissibility check). Builders this script does not use are left out.
##                Unlike that script, this one does not print the sample size.
## Produces     : data frame d; functions meas(), build(), fit_dp(), admissible(), build_M4().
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

## ---- 0.7 Model builder functions --------------------------------------------------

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

## build(): lavaan syntax of the eight-assessment RI-CLPM. Out: one character string.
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

## build_M4(): the four-occasion RI-CLPM (pre-speech assessments only, 36 parcels, correlated parcel
## residuals across occasions). In : constructs (outcome first). Out: one character string (lavaan syntax).
build_M4 <- function(V = c("B", "L", "C")) {
  k <- PRE
  s <- c()
  for (x in V) {
    for (o in 1:4) {
      kk <- k[o]
      s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", x, o, x, kk, x, x, kk, x, x, kk))
      s <- c(s, sprintf("%s%d_%d ~ i%s%d*1", x, kk, 1:3, x, 1:3))
      s <- c(s, sprintf("F%s%d ~~ 0*F%s%d", x, o, x, o))
      s <- c(s, sprintf("w%s%d =~ 1*F%s%d", x, o, x, o))
    }
    s <- c(s, sprintf("F%s1 ~ 0*1", x), sprintf("F%s%d ~ 1", x, 2:4))
    s <- c(s, paste0("RI", x, " =~ ", paste(sprintf("1*F%s%d", x, 1:4), collapse = " + ")))
    s <- c(s, sprintf("RI%s ~~ RI%s", x, x), sprintf("RI%s ~~ w%s1", x, x), sprintf("w%s%d ~~ w%s%d", x, 1:4, x, 1:4))
    for (p in 1:3) {
      for (q in combn(k, 2, simplify = FALSE)) s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", x, q[1], p, x, q[2], p))
    }
  }
  for (q in combn(V, 2, simplify = FALSE)) {
    s <- c(s, sprintf("RI%s ~~ RI%s", q[1], q[2]), sprintf("w%s%d ~~ w%s%d", q[1], 1:4, q[2], 1:4))
  }
  for (t in 2:4) {
    for (y in V) s <- c(s, paste0("w", y, t, " ~ ", paste(sprintf("k_%s%s*w%s%d", y, V, V, t - 1), collapse = " + ")))
  }
  paste(c(s, "dT := k_BL - k_BC"), collapse = "\n")
}

## ---- 0.8 Summary graph ------------------------------------------------------------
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
save_summary(s00_plot, "four_construct_S00_data.png")
rm(s00_df, s00_plot)


## =============================================================================
## SECTION 1. Positive affect as a fourth construct: eight specifications
## =============================================================================
## What it does : fits the three-construct model plus positive affect (pre-speech assessments only)
##                under eight specifications, starting from the selected direct-path estimates.
## Produces     : v43_direct_path_fits/H_*.rds; csv/v43_four_construct_specs.csv.
## Needs        : d and the builders (Section 0); v43_direct_path_fits/A.rds.

## ---- 1.1 Helper functions for this section ----------------------------------------
## build4(): syntax of the four-construct model: build() for anxiety, probability and cost, plus
## positive affect A measured at the four pre-speech assessments (occasion factors FA1, FA3, FA5, FA7).
## In : Pset  constructs (of B, L, C) with a person in-session factor
##      icA   TRUE: positive affect's random intercept covaries with its Session 1 deviation
##      aA    TRUE: pre-speech positive affect predicts the in-session changes (paths a_yA); FALSE: fixed at 0
## Out: one character string (lavaan syntax), with total paths tot_yA, tot_Ax, tot_AA and dALC = tot_AL - tot_AC.
build4 <- function(Pset = c("B", "L", "C"), icA = TRUE, aA = TRUE) {
  V3 <- c("B", "L", "C")
  s0 <- build(V = V3, Pset = Pset)
  ks <- PRE
  s <- c()
  ## measurement of positive affect at the pre-speech assessments
  for (k in ks) {
    s <- c(s, sprintf("FA%d =~ 1*A%d_1 + lA2*A%d_2 + lA3*A%d_3", k, k, k, k))
    s <- c(s, sprintf("A%d_%d ~ iA%d*1", k, 1:3, 1:3))
    s <- c(s, sprintf("FA%d ~~ 0*FA%d", k, k))
  }
  for (p in 1:3) {
    s <- c(s, paste0("MA", p, " =~ ", paste(sprintf("1*A%d_%d", ks, p), collapse = " + ")), sprintf("MA%d ~~ MA%d", p, p))
  }
  ## occasion means, random intercept and within-person deviations of positive affect
  s <- c(s, "FA1 ~ 0*1", sprintf("FA%d ~ 1", ks[-1]))
  s <- c(s, paste0("RIA =~ ", paste(sprintf("1*FA%d", ks), collapse = " + ")), "RIA ~~ RIA")
  s <- c(s, sprintf("wA%d =~ 1*FA%d", 1:4, ks), "wA1 ~~ wA1", sprintf("wA%d ~~ uwA*wA%d", 2:4, 2:4))
  if (icA) s <- c(s, "RIA ~~ wA1")
  ## covariances with the other constructs (none with their in-session factors)
  for (x in V3) {
    s <- c(s, sprintf("RIA ~~ RI%s", x), sprintf("wA1 ~~ w%s1", x), sprintf("wA%d ~~ rwA%s*w%s%d", 2:4, x, x, 2:4))
  }
  for (x in Pset) s <- c(s, sprintf("RIA ~~ 0*P%s", x))
  ## positive affect to same-session in-session change of each construct
  for (t in 1:4) {
    for (y in V3) s <- c(s, if (aA) sprintf("d%s%d ~ a_%sA*wA%d", y, t, y, t) else sprintf("d%s%d ~ 0*wA%d", y, t, t))
  }
  ## lagged paths: positive affect to the other constructs, and all constructs to positive affect
  for (t in 2:4) {
    for (y in V3) s <- c(s, sprintf("w%s%d ~ kL_%sA*wA%d", y, t, y, t - 1))
    s <- c(s, paste0("wA", t, " ~ ", paste(c(sprintf("kL_AA*wA%d", t - 1),
                                             sprintf("kL_A%s*w%s%d", V3, V3, t - 1),
                                             sprintf("kD_A%s*d%s%d", V3, V3, t - 1)), collapse = " + ")))
  }
  ## total paths
  viaA <- function(y) if (aA) paste0(" + ", paste(sprintf("kD_%s%s*a_%sA", y, V3, V3), collapse = " + ")) else ""
  for (y in V3) s <- c(s, sprintf("tot_%sA := kL_%sA%s", y, y, viaA(y)))
  for (x in V3) {
    s <- c(s, sprintf("tot_A%s := kL_A%s + %s", x, x, paste(sprintf("kD_A%s*a_%s%s", V3, V3, x), collapse = " + ")))
  }
  s <- c(s, sprintf("tot_AA := kL_AA%s", viaA("A")), "dALC := tot_AL - tot_AC")
  paste(c(s0, s), collapse = "\n")
}

## fp(): file of a saved fit. In: model id(s). Out: path(s) v43_direct_path_fits/<id>.rds.
fp <- function(i) file.path("v43_direct_path_fits", paste0(i, ".rds"))

## spec_row(): one row of csv/v43_four_construct_specs.csv. In: specification id.
## Out: one-row data frame (specification, admissibility, BIC, fit, standardized total paths and p).
spec_row <- function(i) {
  f <- readRDS(fp(i))
  z <- standardizedSolution(f)
  pe <- parameterEstimates(f)
  o <- data.frame(id = i, in_session_factors = SPEC$P[SPEC$id == i], pa_initial_condition = SPEC$ic[SPEC$id == i],
                  pa_to_in_session = SPEC$a[SPEC$id == i], admissible = admissible(f), bic = BIC(f))
  fm <- fitMeasures(f, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
  for (m in names(fm)) o[[m]] <- as.numeric(fm[m])
  for (n in names(P)) {
    w <- z[z$op == ":=" & z$lhs == P[[n]], ]
    o[[paste0("beta_", n)]] <- w$est.std
    o[[paste0("p_", n)]] <- w$pvalue
  }
  o$p_pa_prob_vs_cost <- pe$pvalue[pe$op == ":=" & pe$lhs == "dALC"]
  o
}

## ---- 1.2 The eight specifications ----------------------------------------------------
## P: constructs with an in-session factor (BLC all three, BL not cost); ic: positive affect's initial
## condition (own / none); a: positive affect predicts in-session change (free / zero).
SPEC <- expand.grid(P = c("BLC", "BL"), ic = c("own", "none"), a = c("free", "zero"), stringsAsFactors = FALSE)
SPEC$id <- with(SPEC, paste("H", P, ic, a, sep = "_"))
## Run `cat(build4())` to see the full lavaan syntax of the first specification (H_BLC_own_free).

## ---- 1.3 Fit the specifications not yet saved, in parallel ------------------------------
## Start from the selected direct-path estimates; if that fails or does not converge, refit from
## default start values. A failed fit is reported on stderr and not saved.
A0 <- readRDS("v43_direct_path_fits/A.rds")
invisible(mclapply(SPEC$id[!file.exists(fp(SPEC$id))], function(i) {
  r <- SPEC[SPEC$id == i, ]
  syn <- build4(strsplit(r$P, "")[[1]], r$ic == "own", r$a == "free")
  f <- try(fit_dp(syn, d, "ML", A0), silent = TRUE)
  if (inherits(f, "try-error") || !lavInspect(f, "converged")) f <- try(fit_dp(syn, d, "ML", "default"), silent = TRUE)
  if (!inherits(f, "try-error")) saveRDS(f, fp(i)) else message(i, " failed")
  NULL
}, mc.cores = CORES, mc.preschedule = FALSE))

## ---- 1.4 Results table ------------------------------------------------------------------
## Total paths reported (column suffix = defined parameter)
P <- c(anx_from_prob = "tot_BL", anx_from_cost = "tot_BC", anx_from_pa = "tot_BA",
       pa_from_prob = "tot_AL", pa_from_cost = "tot_AC", pa_from_anx = "tot_AB",
       prob_from_pa = "tot_LA", cost_from_pa = "tot_CA")
R <- do.call(rbind, lapply(SPEC$id, spec_row))
write.csv(R, "csv/v43_four_construct_specs.csv", row.names = FALSE)
print(R[, c("id", "admissible", "chisq", "df", "cfi",
            "beta_anx_from_prob", "beta_anx_from_cost", "beta_pa_from_prob", "beta_pa_from_cost")],
      digits = 3, row.names = FALSE)

## ---- 1.5 Summary graph ------------------------------------------------------------
## Standardized total paths from probability and cost to next-session anxiety and positive affect in
## each specification (filled = admissible solution, open = not admissible).
s01_df <- rbind(
  data.frame(id = R$id, outcome = "To state anxiety", from = "Probability", beta = R$beta_anx_from_prob, adm = R$admissible),
  data.frame(id = R$id, outcome = "To state anxiety", from = "Cost", beta = R$beta_anx_from_cost, adm = R$admissible),
  data.frame(id = R$id, outcome = "To positive affect", from = "Probability", beta = R$beta_pa_from_prob, adm = R$admissible),
  data.frame(id = R$id, outcome = "To positive affect", from = "Cost", beta = R$beta_pa_from_cost, adm = R$admissible))
s01_df$id <- factor(s01_df$id, levels = rev(R$id))
s01_df$outcome <- factor(s01_df$outcome, levels = c("To state anxiety", "To positive affect"))
s01_df$adm <- ifelse(s01_df$adm == "admissible", "Admissible", "Not admissible")
s01_plot <- ggplot(s01_df, aes(x = beta, y = id, colour = from, shape = adm)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 2.5) +
  facet_wrap(~ outcome) +
  scale_colour_manual(values = PAL_SUMMARY) +
  scale_shape_manual(values = c(Admissible = 16, `Not admissible` = 1)) +
  labs(title = "Four-construct model: total paths in eight specifications",
       x = "Standardized total path", y = "Specification", colour = "From", shape = NULL,
       caption = paste("Codes: H_<in-session factors>_<initial condition>_<positive affect to in-session change>",
                       "BLC = anxiety, probability and cost; BL = without cost (see the step before SPEC)",
                       sep = "\n")) +
  theme_minimal()
save_summary(s01_plot, "four_construct_S01_specifications.png")
rm(s01_df, s01_plot)


## =============================================================================
## SECTION 2. Checks on the cost path to positive affect (Section S19)
## =============================================================================
## What it does : the cost and probability paths to positive affect in simpler models (each appraisal
##                alone, four or eight assessments), with robust SEs, by transition, and leaving out
##                each condition in turn.
## Produces     : v43_direct_path_fits/K_*.rds; csv/v43_cost_positive_affect_checks.csv.
## Needs        : d and the builders (Section 0).

## ---- 2.1 Helper functions for this section ----------------------------------------
## m4(): four-occasion model without its anxiety-specific defined parameter dT.
## In : constructs. Out: syntax string.
m4 <- function(V) sub("\ndT := k_BL - k_BC$", "", build_M4(V))

## fk(): file of a saved check fit. In: check name(s). Out: path(s) v43_direct_path_fits/K_<name>.rds.
fk <- function(n) file.path("v43_direct_path_fits", paste0("K_", n, ".rds"))

## tp(): standardized total path from construct x to positive affect (or, in four-occasion models, the
## direct path wx1 -> wA2). In: fit, predictor code. Out: c(beta, p), NA if absent.
tp <- function(f, x) {
  z <- standardizedSolution(f)
  r <- z[z$op == ":=" & z$lhs == paste0("tot_A", x), ]
  if (!nrow(r)) r <- z[z$op == "~" & z$lhs == "wA2" & z$rhs == paste0("w", x, "1"), ]
  if (nrow(r)) c(r$est.std[1], r$pvalue[1]) else c(NA, NA)
}

## check_row(): one row of the checks table. In: check name. Out: one-row data frame.
check_row <- function(n) {
  f <- readRDS(fk(n))
  ok <- lavInspect(f, "converged")
  a <- if (ok) tp(f, "C") else c(NA, NA)
  b <- if (ok) tp(f, "L") else c(NA, NA)
  data.frame(check = n, status = if (ok) admissible(f) else "did not converge", scale = "standardized",
             cost = a[1], p_cost = a[2], probability = b[1], p_probability = b[2])
}

## ---- 2.2 Syntax of the checks -------------------------------------------------------------
## The positive-affect model of the direct-path script (in-session factors for positive affect and probability)
PAs <- build(V = c("A", "L", "C"), Pset = c("A", "L"))
## The same with the paths into positive affect from probability and cost free at each transition,
## and the total cost path defined for each transition. Run `cat(tr)` to see the full lavaan syntax.
tr <- build(V = c("A", "L", "C"), Pset = c("A", "L"), ft = function(k, y, x) y == "A" && x %in% c("L", "C"))
for (t in 2:4) tr <- paste0(tr, "\n", sprintf("tot_AC_%d := kL_AC_%d + kD_AA*a_AC + kD_AL_%d*a_LC + kD_AC_%d*a_CC", t, t, t, t))

## Each entry: s = syntax; e = estimator (default ML); dat = data (default d)
K <- list(cost_alone_four = list(s = m4(c("A", "C"))),
          prob_alone_four = list(s = m4(c("A", "L"))),
          cost_alone_eight = list(s = build(V = c("A", "C"))),
          cost_alone_eight_PAfactor = list(s = build(V = c("A", "C"), Pset = "A")),
          prob_alone_eight = list(s = build(V = c("A", "L"))),
          prob_alone_eight_PAfactor = list(s = build(V = c("A", "L"), Pset = "A")),
          robust_se = list(s = PAs, e = "MLR"),
          by_transition = list(s = tr),
          without_exposure_only = list(s = PAs, dat = d[d$arm != "Exposure Only", ]),
          without_self_imagery = list(s = PAs, dat = d[d$arm != "Self-Talk", ]),
          without_other_imagery = list(s = PAs, dat = d[d$arm != "Imagined Supportive Other", ]))

## ---- 2.3 Fit the checks not yet saved, in parallel -------------------------------------------
invisible(mclapply(names(K)[!file.exists(fk(names(K)))], function(n) {
  j <- K[[n]]
  f <- try(fit_dp(j$s, if (is.null(j$dat)) d else j$dat, if (is.null(j$e)) "ML" else j$e), silent = TRUE)
  if (!inherits(f, "try-error")) saveRDS(f, fk(n)) else message(n, " failed")
  NULL
}, mc.cores = CORES, mc.preschedule = FALSE))

## ---- 2.4 Results table: standardized paths, then the unstandardized cost path by transition ----
C <- do.call(rbind, lapply(setdiff(names(K), "by_transition"), check_row))
pe <- parameterEstimates(readRDS(fk("by_transition")))
pe <- pe[pe$op == ":=" & grepl("^tot_AC_", pe$lhs), ]
C <- rbind(C, data.frame(check = paste0("cost_path_transition_", pe$lhs), status = admissible(readRDS(fk("by_transition"))),
                         scale = "unstandardized", cost = pe$est, p_cost = pe$pvalue, probability = NA, p_probability = NA))
write.csv(C, "csv/v43_cost_positive_affect_checks.csv", row.names = FALSE)
print(C, digits = 3, row.names = FALSE)

## ---- 2.5 Summary graph ------------------------------------------------------------
## Standardized paths from cost and probability to next-session positive affect in each check
## (filled = p < .05); the unstandardized by-transition rows are left out.
s02_std <- C[C$scale == "standardized", ]
s02_df <- rbind(data.frame(check = s02_std$check, from = "Cost", beta = s02_std$cost, p = s02_std$p_cost),
                data.frame(check = s02_std$check, from = "Probability", beta = s02_std$probability, p = s02_std$p_probability))
s02_df <- s02_df[!is.na(s02_df$beta) & !is.na(s02_df$p), ]
s02_df$check <- factor(s02_df$check, levels = rev(s02_std$check))
s02_df$sig <- ifelse(s02_df$p < .05, "p < .05", "p >= .05")
s02_plot <- ggplot(s02_df, aes(x = beta, y = check, colour = from, shape = sig)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 2.5) +
  scale_colour_manual(values = PAL_SUMMARY) +
  scale_shape_manual(values = c(`p < .05` = 16, `p >= .05` = 1)) +
  labs(title = "Paths to next-session positive affect: checks",
       x = "Standardized path", y = NULL, colour = "From", shape = NULL) +
  theme_minimal()
save_summary(s02_plot, "four_construct_S02_cost_checks.png")
rm(s02_std, s02_df, s02_plot)
