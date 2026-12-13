## =============================================================================
## PCQ v43: the eight-assessment direct-path RI-CLPM
## (supplement Section S19, Tables S23 and S24).
##
## Run from the project folder, the one that holds R/ and data/pcq_analysis_public.csv:
##     Rscript R/PCQ_v43_direct_path_model.R
## or open it in RStudio, set the working directory to the project folder and run it line by line.
## Requires lavaan and ggplot2; uses up to PCQ_CORES cores (default 8); about 20 minutes.
## Writes csv/v43_direct_path_*.csv, figures/figure2_direct_path_riclpm.png,
## v43_direct_path_fits/*.rds (fitted models, reused if present) and summary graphs in figures/summary/.
## The main-text Figure 2 (lag-specific model) comes from PCQ_v43_lag_specific_model.R;
## all other analyses are in PCQ_v43_reproduction.R.
##
## The model, for each construct x and session t (t = 1..4):
##     pre(t)  = RI + w(t)
##     post(t) = RI + P + w(t) + d(t)        d(t) = in-session change
##     d(t)    ~ a  * w(t)
##     w(t+1)  ~ kL * w(t) + kD * d(t)       pre-speech level carries forward directly
## RI is the person's stable level and P their typical in-session change. The
## total path from pre-speech level to the next pre-speech score is
##     tot_yx = kL_yx + sum over z of kD_yz * a_zx.
## Fixing kL = kD gives the alternating model, in which pre-speech level reaches
## the next session only through the post-speech score.
##
## Construct codes used throughout: B = state anxiety, L = probability, C = cost,
## A = positive affect.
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
for (folder in c("csv", "figures", "v43_direct_path_fits")) dir.create(folder, showWarnings = FALSE)
rm(folder)

## Optimizer limits used for every model
CTL <- list(iter.max = 30000, eval.max = 60000)

## Assessment numbers 1..8: pre-speech assessments are 1, 3, 5, 7 and post-speech 2, 4, 6, 8
PRE <- c(1, 3, 5, 7)
POST <- c(2, 4, 6, 8)

## Number of items per construct, and the item column names in the data file
## (first %d = item number, second %d = session)
NITEMS <- c(B = 6, L = 7, C = 7, A = 5)
STEM <- list(pre  = c(B = "bsam_pre_speech_%d_p%d",
                      L = "pcq_pre_likelihood_%d_p%d",
                      C = "pcq_pre_consequences_%d_p%d",
                      A = "panas_pre_speech_%d_p%d"),
             post = c(B = "bsam_post_speech_%d_p%d",
                      L = "pcq_post_likelihood_%d_p%d",
                      C = "pcq_post_consequences_%d_p%d",
                      A = "panas_post_speech_%d_p%d"))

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
## SECTION 1. Data: parcels and scaling
## =============================================================================
## What it does : builds three parcels per construct at each of the eight assessments and puts
##                every construct in Session 1 pre-speech SD units.
## Produces     : data frame d (one row per participant); prints the sample size.
## Needs        : data file only.

## ---- 1.1 Read the data ----------------------------------------------------------
raw <- read.csv(data_path, check.names = FALSE)

## ---- 1.2 Assign items to parcels ------------------------------------------------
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

## ---- 1.3 Parcel scores at the eight assessments --------------------------------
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

## ---- 1.4 Scale each construct by its Session 1 pre-speech SD --------------------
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

## ---- 1.5 Condition dummies and the cartoon-audience flag ------------------------
d$armS <- as.numeric(d$arm == "Self-Talk")                  # exposure with self-imagery
d$armO <- as.numeric(d$arm == "Imagined Supportive Other")  # exposure with other-imagery
## cartoon = TRUE if the participant chose the cartoon alternative (coded 0) at any audience choice
audience_cols <- c("audience_choice_p2", "audience_choice_p3", "audience_choice_baseline_p4")
d$cartoon <- rowSums(sapply(audience_cols, function(cl) !is.na(raw[[cl]]) & raw[[cl]] == 0)) > 0
rm(audience_cols)

## ---- 1.6 Sample size and observed probability assessments ----------------------
cat(sprintf("N = %d; probability assessments observed: %d of 8 occasions, %d at the 4 pre-speech occasions\n",
            nrow(d),
            sum(!is.na(d[, grep("^L[1-8]_1$", names(d))])),
            sum(!is.na(d[, grep("^L[1357]_1$", names(d))]))))

## ---- 1.7 Summary graph ------------------------------------------------------------
## Mean score (mean of the three parcels) at each assessment; filled = pre-speech, open = post-speech.
## Scores are in Session 1 pre-speech SD units, so compare the shape of each line, not the levels.
s01_df <- expand.grid(k = 1:8, construct = names(NITEMS), stringsAsFactors = FALSE)
s01_df$mean <- mapply(function(v, k) mean(rowMeans(d[, sprintf("%s%d_%d", v, k, 1:3)], na.rm = TRUE), na.rm = TRUE),
                      s01_df$construct, s01_df$k)
s01_df$phase <- ifelse(s01_df$k %% 2 == 1, "Pre-speech", "Post-speech")
s01_df$construct <- factor(c(B = "State anxiety", L = "Probability", C = "Cost", A = "Positive affect")[s01_df$construct],
                           levels = c("State anxiety", "Probability", "Cost", "Positive affect"))
s01_plot <- ggplot(s01_df, aes(x = k, y = mean, colour = construct)) +
  geom_line() +
  geom_point(aes(shape = phase), size = 2.5) +
  facet_wrap(~ construct, scales = "free_y") +
  scale_colour_manual(values = PAL_SUMMARY, guide = "none") +
  scale_shape_manual(values = c(`Pre-speech` = 16, `Post-speech` = 1), breaks = c("Pre-speech", "Post-speech")) +
  scale_x_continuous(breaks = c(1.5, 3.5, 5.5, 7.5), labels = paste("Session", 1:4)) +
  labs(title = "Mean scores at the eight assessments", x = NULL,
       y = "Mean (Session 1 pre-speech SD units)", shape = NULL) +
  theme_minimal()
save_summary(s01_plot, "direct_path_S01_data.png")
rm(s01_df, s01_plot)


## =============================================================================
## SECTION 2. Model builder
## =============================================================================
## What it does : functions that write the lavaan syntax of every model compared in Table S23,
##                plus the fitting function and the admissibility check.
## Produces     : functions meas(), build(), fit_dp(), admissible(), build_M4(); syntax objects
##                syntax_selected (the selected model) and syntax_cc (change-score model).
## Needs        : PRE, POST, CTL from the setup.

## ---- 2.1 Helper functions for this section ----------------------------------------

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
## residuals across occasions). Used once here and twice in PCQ_v43_four_construct_check.R.
## In : constructs (outcome first). Out: one character string (lavaan syntax).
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

## ---- 2.2 Syntax of the selected model -----------------------------------------------
## Run `cat(syntax_selected)` to see the full lavaan syntax of the selected model.
syntax_selected <- build()

## ---- 2.3 Syntax of the RI-CLPM on adjacent change scores ----------------------------
## D(k) = F(k) - F(k-1) for k = 2..8. Even k are in-session changes and odd k across-session changes;
## P is the person's typical alternation and S a person slope on the across-session changes.
## Each change is regressed on the previous one (ia_ = in-session to across, ai_ = across to in-session).
## Run `cat(syntax_cc)` to see the full lavaan syntax.
cc_V <- c("B", "L", "C")
cc_EV <- c(2, 4, 6, 8)   # in-session changes
cc_OD <- c(3, 5, 7)      # across-session changes
cc_s <- c()
cc_G <- paste0("F", cc_V, 1)   # exogenous factors: Session 1 pre-speech levels, then P and S per construct
for (x in cc_V) {
  cc_s <- c(cc_s, meas(x))
  cc_s <- c(cc_s, sprintf("F%s1 ~ 0*1", x), sprintf("F%s1 ~~ F%s1", x, x))
  cc_s <- c(cc_s, sprintf("F%s%d ~ 1*F%s%d", x, 2:8, x, 1:7), sprintf("F%s%d ~~ 0*F%s%d", x, 2:8, x, 2:8))
  cc_s <- c(cc_s, sprintf("F%s%d ~ 0*1", x, 2:8))
  cc_s <- c(cc_s, sprintf("D%s%d =~ 1*F%s%d", x, 2:8, x, 2:8), sprintf("D%s%d ~ 1", x, 2:8))
  cc_s <- c(cc_s, sprintf("D%s%d ~~ 0*D%s%d", x, 2:8, x, 2:8), sprintf("d%s%d =~ 1*D%s%d", x, 2:8, x, 2:8))
  cc_s <- c(cc_s, paste0("P", x, " =~ ", paste(sprintf("%s*D%s%d", ifelse(2:8 %% 2 == 0, "1", "-1"), x, 2:8), collapse = " + ")))
  cc_s <- c(cc_s, paste0("S", x, " =~ ", paste(sprintf("1*D%s%d", x, cc_OD), collapse = " + ")))
  cc_s <- c(cc_s, sprintf("d%s2 ~~ d%s2", x, x))
  cc_s <- c(cc_s, sprintf("d%s%d ~~ uin%s*d%s%d", x, cc_EV[-1], x, x, cc_EV[-1]))
  cc_s <- c(cc_s, sprintf("d%s%d ~~ uac%s*d%s%d", x, cc_OD, x, x, cc_OD))
  cc_s <- c(cc_s, sprintf("F%s1 ~~ d%s2", x, x))
  cc_G <- c(cc_G, paste0(c("P", "S"), x))
}
## variances of P and S, then covariances among all exogenous factors (S with non-S fixed at 0)
cc_PS <- setdiff(cc_G, paste0("F", cc_V, 1))
cc_s <- c(cc_s, sprintf("%s ~~ %s", cc_PS, cc_PS))
cc_isS <- grepl("^S[BLC]$", cc_G)
for (i in seq_along(cc_G)[-length(cc_G)]) {
  for (j in (i + 1):length(cc_G)) {
    cc_s <- c(cc_s, sprintf("%s ~~ %s%s", cc_G[i], if (xor(cc_isS[i], cc_isS[j])) "0*" else "", cc_G[j]))
  }
}
## each change on the previous change of every construct
for (k in 3:8) {
  cc_lab <- if (k %% 2 == 1) "ia" else "ai"
  for (y in cc_V) {
    cc_s <- c(cc_s, paste0("d", y, k, " ~ ", paste(sprintf("%s_%s%s*d%s%d", cc_lab, y, cc_V, cc_V, k - 1), collapse = " + ")))
  }
}
## same-change covariances between constructs (rin_ in-session, rac_ across-session)
for (q in combn(cc_V, 2, simplify = FALSE)) {
  cc_s <- c(cc_s, sprintf("d%s2 ~~ d%s2", q[1], q[2]))
  for (k in 3:8) {
    cc_s <- c(cc_s, sprintf("d%s%d ~~ %s%s%s*d%s%d", q[1], k, if (k %% 2 == 0) "rin" else "rac", q[1], q[2], q[2], k))
  }
}
syntax_cc <- paste(cc_s, collapse = "\n")
rm(cc_V, cc_EV, cc_OD, cc_s, cc_G, cc_PS, cc_isS, cc_lab, x, y, i, j, k, q)

## ---- 2.4 Summary graph ------------------------------------------------------------
## Number of lavaan statements of each type in four of the generated models (selected, with slopes,
## change-score and four-occasion), a quick check that the builder produced what was intended.
s02_syntax <- list(`Selected (direct path)` = syntax_selected,
                   `Linear slopes on all three (LCM-SR)` = build(slopes = c("B", "L", "C")),
                   `Change-score RI-CLPM` = syntax_cc,
                   `Four pre-speech occasions` = build_M4())
s02_df <- do.call(rbind, lapply(names(s02_syntax), function(m) {
  st <- strsplit(s02_syntax[[m]], "\n")[[1]]
  type <- ifelse(grepl(":=", st), "Defined parameter",
          ifelse(grepl("=~", st), "Factor definition",
          ifelse(grepl("~~", st), "Variance / covariance",
          ifelse(grepl("~ ([A-Za-z0-9_.]+\\*)?1$", st), "Mean / intercept", "Regression"))))
  data.frame(model = m, type = type)
}))
s02_df$model <- factor(s02_df$model, levels = names(s02_syntax))
s02_plot <- ggplot(s02_df, aes(x = type)) +
  geom_bar(fill = PAL_SUMMARY[["Neutral"]]) +
  facet_wrap(~ model) +
  coord_flip() +
  labs(title = "Generated lavaan syntax, by statement type", x = NULL, y = "Number of statements") +
  theme_minimal()
save_summary(s02_plot, "direct_path_S02_model_builder.png")
rm(s02_syntax, s02_df, s02_plot)


## =============================================================================
## SECTION 3. Fit every model
## =============================================================================
## What it does : fits the selected model and every alternative, in parallel; each fit is saved and
##                reused on later runs (delete v43_direct_path_fits/ to refit).
## Produces     : v43_direct_path_fits/<id>.rds; the selected fit A.
## Needs        : d (Section 1), the builders (Section 2).

## ---- 3.1 Helper functions for this section ----------------------------------------
## fn(): file of a saved fit. In: model id(s). Out: path(s) v43_direct_path_fits/<id>.rds.
fn <- function(id) file.path("v43_direct_path_fits", paste0(id, ".rds"))
## g(): read a saved fit. In: model id. Out: lavaan fit.
g <- function(id) readRDS(fn(id))

## ---- 3.2 The selected model (its estimates are start values for two alternatives) ---
if (!file.exists(fn("A"))) saveRDS(fit_dp(syntax_selected, d), fn("A"))
A <- readRDS(fn("A"))

## ---- 3.3 List of alternative models ----------------------------------------------
## Each entry: s = syntax; e = estimator (default ML); dat = data (default d);
## st = TRUE to start from the selected model's estimates.
V4 <- c("B", "L", "C", "A")
J <- list(
  A_MLR   = list(s = syntax_selected, e = "MLR"),                     # robust standard errors
  restr   = list(s = build(restrict = TRUE)),                         # alternating model
  S_BL_r  = list(s = build(slopes = c("B", "L"), restrict = TRUE)),
  noD     = list(s = build(noD = TRUE)),
  ic0     = list(s = build(ic = "none")),                             # conventional initial condition
  xfree   = list(s = build(cross0 = FALSE)),
  noP     = list(s = build(Pset = character(0))),
  S_all   = list(s = build(slopes = c("B", "L", "C"))),
  S_B     = list(s = build(slopes = "B")),
  S_BL    = list(s = build(slopes = c("B", "L"))),
  lag     = list(s = build(lagA = TRUE)),
  byT     = list(s = build(byT = TRUE)),
  frFoc   = list(s = build(ft = function(k, y, x) y == "B" && x %in% c("L", "C")), st = TRUE),
  cc      = list(s = syntax_cc),
  M4      = list(s = build_M4()),
  armRI   = list(s = build(armcov = "RI")),
  armRIw  = list(s = build(armcov = "RIw")),
  nocart  = list(s = syntax_selected, dat = d[!d$cartoon, ]),         # without cartoon-alternative participants
  prob    = list(s = build(V = c("B", "L"))),
  cost    = list(s = build(V = c("B", "C"))),
  prob2   = list(s = build(V = c("B", "L"), Pset = "B")),
  cost2   = list(s = build(V = c("B", "C"), Pset = "B")),
  PA      = list(s = build(V = c("A", "L", "C"), Pset = c("A", "L"))),   # positive affect in place of anxiety
  PA_arm  = list(s = build(V = c("A", "L", "C"), Pset = c("A", "L"), armcov = "RI")),
  PA_nc   = list(s = build(V = c("A", "L", "C"), Pset = c("A", "L")), dat = d[!d$cartoon, ]),
  A4      = list(s = build(V = V4), st = TRUE),                       # all four constructs
  same    = list(s = build(same = TRUE))
)

## Every positive-affect variant tried: which constructs have an in-session factor, and the initial condition
PS <- list(all = c("A", "L", "C"), A = "A", AL = c("A", "L"), AC = c("A", "C"), none = character(0))
for (ps in names(PS)) {
  for (ic in c("own", "none")) {
    J[[paste0("PAg_", ps, "_", ic)]] <- list(s = build(V = c("A", "L", "C"), Pset = PS[[ps]], ic = ic))
  }
}

## ---- 3.4 Fit the models not yet saved, in parallel -----------------------------------
## A failed fit is reported on stderr and not saved.
todo <- names(J)[!file.exists(fn(names(J)))]
invisible(mclapply(todo, function(n) {
  j <- J[[n]]
  f <- try(fit_dp(j$s,
                  if (is.null(j$dat)) d else j$dat,
                  if (is.null(j$e)) "ML" else j$e,
                  if (isTRUE(j$st)) A else "default"),
           silent = TRUE)
  if (!inherits(f, "try-error")) saveRDS(f, fn(n)) else message(n, " failed: ", f)
  NULL
}, mc.cores = CORES, mc.preschedule = FALSE))

## ---- 3.5 Summary graph ------------------------------------------------------------
## Free parameters of every fitted model; open triangles mark fits that did not converge.
s03_ids <- c("A", names(J))
s03_ids <- s03_ids[file.exists(fn(s03_ids))]
s03_info <- lapply(s03_ids, function(id) {
  f <- g(id)
  c(npar = as.numeric(lavInspect(f, "npar")), converged = as.numeric(lavInspect(f, "converged")))
})
s03_df <- data.frame(id = factor(s03_ids, levels = rev(s03_ids)),
                     npar = vapply(s03_info, function(x) x[["npar"]], 0),
                     status = ifelse(vapply(s03_info, function(x) x[["converged"]], 0) == 1, "Converged", "Did not converge"))
s03_plot <- ggplot(s03_df, aes(x = npar, y = id, shape = status)) +
  geom_point(size = 2.5, colour = PAL_SUMMARY[["Neutral"]]) +
  scale_shape_manual(values = c(Converged = 16, `Did not converge` = 2), drop = FALSE) +
  labs(title = "Models fitted in Section 3", x = "Number of free parameters", y = "Model id", shape = NULL) +
  theme_minimal()
save_summary(s03_plot, "direct_path_S03_fits.png", height = 7)
rm(s03_ids, s03_info, s03_df, s03_plot)


## =============================================================================
## SECTION 4. Table S23: model comparison
## =============================================================================
## What it does : fit indices and the total paths from probability and cost to next-session anxiety
##                for each structure; likelihood-ratio tests of nested models.
## Produces     : csv/v43_direct_path_model_comparison.csv (Table S23), csv/v43_direct_path_nested_tests.csv.
## Needs        : saved fits (Section 3).

## ---- 4.1 Helper functions for this section ----------------------------------------
## std(): standardized estimate and p of a defined parameter. In: fit, label. Out: c(beta, p), NA if absent.
std <- function(f, l) {
  z <- standardizedSolution(f)
  r <- z[z$op == ":=" & z$lhs == l, ]
  if (nrow(r)) c(r$est.std, r$pvalue) else c(NA, NA)
}

## comparison_row(): one row of Table S23. In: model id and description. Out: one-row data frame.
## For the four-occasion model (M4) the paths are its direct lagged paths wL1 -> wB2 and wC1 -> wB2.
comparison_row <- function(id, label) {
  f <- g(id)
  m <- fitMeasures(f, c("npar", "chisq", "df", "cfi", "rmsea", "srmr", "aic", "bic"))
  if (id == "M4") {
    z <- standardizedSolution(f)
    q <- function(x) unlist(z[z$lhs == "wB2" & z$op == "~" & z$rhs == x, c("est.std", "pvalue")])
    bl <- q("wL1")
    bc <- q("wC1")
  } else {
    bl <- std(f, "tot_BL")
    bc <- std(f, "tot_BC")
  }
  data.frame(id = id, model = label, npar = m[[1]], chisq = m[[2]], df = m[[3]], cfi = m[[4]],
             rmsea = m[[5]], srmr = m[[6]], aic = m[[7]], bic = m[[8]],
             beta_prob = bl[[1]], p_prob = bl[[2]], beta_cost = bc[[1]], p_cost = bc[[2]],
             admissible = admissible(f))
}

## lrt(): likelihood-ratio test of two nested models. In: ids of the free and the restricted model.
## Out: one-row data frame (chi-square difference, df difference, p).
lrt <- function(a, b) {
  x <- lavTestLRT(g(a), g(b))
  data.frame(free = a, restricted = b, dchisq = x$`Chisq diff`[2], ddf = x$`Df diff`[2], p = x$`Pr(>Chisq)`[2])
}

## ---- 4.2 Table S23 ----------------------------------------------------------------
rows <- list(
  c("A", "Selected: direct path, in-session change, person in-session factor"),
  c("restr", "Pre-speech level carried only through post-speech (alternating)"),
  c("S_BL_r", "Alternating with slopes on anxiety and probability (LCM-SR)"),
  c("noD", "No path from in-session change"),
  c("ic0", "Conventional initial condition"),
  c("xfree", "All person-factor covariances free"),
  c("noP", "No person in-session factor"),
  c("S_all", "Linear slopes on all three constructs (LCM-SR)"),
  c("S_B", "Linear slope on anxiety"),
  c("S_BL", "Linear slopes on anxiety and probability (LCM-SR)"),
  c("lag", "Adds previous across-session change"),
  c("byT", "Lagged paths free at each transition"),
  c("cc", "RI-CLPM on adjacent change scores"),
  c("M4", "Four pre-speech occasions (former primary model)"))
tab <- do.call(rbind, lapply(rows, function(r) comparison_row(r[1], r[2])))
write.csv(tab, "csv/v43_direct_path_model_comparison.csv", row.names = FALSE)
print(tab[, -2], digits = 4, row.names = FALSE)

## ---- 4.3 Likelihood-ratio tests of nested models -----------------------------------
L <- do.call(rbind, list(lrt("A", "restr"),
                         lrt("S_BL", "S_BL_r"),
                         lrt("A", "noD"),
                         lrt("A", "ic0"),
                         lrt("byT", "A"),
                         lrt("frFoc", "A"),
                         lrt("lag", "A"),
                         lrt("armRIw", "armRI")))
write.csv(L, "csv/v43_direct_path_nested_tests.csv", row.names = FALSE)
print(L, digits = 4, row.names = FALSE)

## ---- 4.4 Summary graph ------------------------------------------------------------
## Standardized total paths from probability and cost to next-session anxiety in each structure
## (filled = p < .05). Models without these defined paths are left out.
s04_df <- rbind(data.frame(model = tab$model, path = "Probability", beta = tab$beta_prob, p = tab$p_prob),
                data.frame(model = tab$model, path = "Cost", beta = tab$beta_cost, p = tab$p_cost))
s04_df <- s04_df[!is.na(s04_df$beta) & !is.na(s04_df$p), ]
s04_df$model <- factor(s04_df$model, levels = rev(tab$model))
s04_df$sig <- ifelse(s04_df$p < .05, "p < .05", "p >= .05")
s04_plot <- ggplot(s04_df, aes(x = beta, y = model, colour = path, shape = sig)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 2.5) +
  scale_colour_manual(values = PAL_SUMMARY) +
  scale_shape_manual(values = c(`p < .05` = 16, `p >= .05` = 1)) +
  labs(title = "Paths to next-session state anxiety across model structures (Table S23)",
       x = "Standardized total path (beta)", y = NULL, colour = "From", shape = NULL) +
  theme_minimal()
save_summary(s04_plot, "direct_path_S04_model_comparison.png", width = 10)
rm(s04_df, s04_plot)


## =============================================================================
## SECTION 5. Table S24: paths of the selected model
## =============================================================================
## What it does : total, level and in-session-change paths between the three constructs; tests of
##                differences between total paths; same-session correlations; detectable effect size.
## Produces     : csv/v43_direct_path_selected_paths.csv (Table S24), csv/v43_direct_path_path_contrasts.csv,
##                csv/v43_direct_path_same_session_correlations.csv.
## Needs        : the selected fit A (Section 3).

## ---- 5.1 Estimates of the selected model -------------------------------------------
z <- standardizedSolution(A)
pe <- parameterEstimates(A)
nm <- c(B = "Anxiety", L = "Probability", C = "Cost")

## ---- 5.2 Helper functions for this section ----------------------------------------
## selected_path_row(): paths from construct x to the next pre-speech score of construct y, first
## transition (equal across transitions). Uses z and pe of the selected model.
## In : construct codes y (to) and x (from). Out: one-row data frame (total path, unstandardized and
## standardized; standardized level path w -> w; standardized in-session change path d -> w).
selected_path_row <- function(y, x) {
  r <- function(rhs) z[z$lhs == paste0("w", y, "2") & z$op == "~" & z$rhs == rhs, ]
  a <- r(paste0("w", x, "1"))
  b <- r(paste0("d", x, "1"))
  t <- z[z$op == ":=" & z$lhs == paste0("tot_", y, x), ]
  u <- function(l) pe[pe$lhs == l & pe$op == ":=" | (pe$label == l & pe$op == "~"), ][1, ]
  data.frame(to = nm[y], from = nm[x],
             b_total = u(paste0("tot_", y, x))$est,
             se_total = u(paste0("tot_", y, x))$se,
             p_b_total = u(paste0("tot_", y, x))$pvalue,
             beta_total = t$est.std, se_beta_total = t$se, p_total = t$pvalue,
             beta_level = a$est.std, p_level = a$pvalue,
             beta_insession = b$est.std, p_insession = b$pvalue)
}

## ---- 5.3 Table S24: the nine paths ------------------------------------------------
P <- do.call(rbind, lapply(names(nm), function(y) do.call(rbind, lapply(names(nm), function(x) selected_path_row(y, x)))))
write.csv(P, "csv/v43_direct_path_selected_paths.csv", row.names = FALSE)
print(P, digits = 3, row.names = FALSE)

## ---- 5.4 Differences between total paths (Wald = (est / se)^2) -------------------------
dd <- pe[pe$op == ":=" & pe$lhs %in% c("dT", "dLO", "dCO", "dLC"), c("lhs", "est", "se", "pvalue")]
dd$wald <- (dd$est / dd$se)^2
write.csv(dd, "csv/v43_direct_path_path_contrasts.csv", row.names = FALSE)
print(dd, digits = 4, row.names = FALSE)

## ---- 5.5 Same-session correlations (Sessions 1 and 2) -----------------------------------
wc <- z[z$op == "~~" & grepl("^[wd][BLC][12]$", z$lhs) & grepl("^[wd][BLC][12]$", z$rhs) & z$lhs != z$rhs,
        c("lhs", "rhs", "est.std", "pvalue")]
write.csv(wc, "csv/v43_direct_path_same_session_correlations.csv", row.names = FALSE)
print(wc, digits = 3, row.names = FALSE)

## ---- 5.6 Smallest detectable standardized path (80% power, two-sided .05) -----------
cat("Detectable beta (2.8 x median SE of the nine total paths):", round(2.8 * median(P$se_beta_total), 3), "\n")

## ---- 5.7 Summary graph ------------------------------------------------------------
## The nine standardized total paths of the selected model with 95% CIs, by outcome.
s05_lab <- c(Anxiety = "State anxiety", Probability = "Probability", Cost = "Cost")
s05_df <- data.frame(to = paste("To next-session", tolower(s05_lab[P$to])),
                     from = factor(s05_lab[P$from], levels = s05_lab),
                     beta = P$beta_total,
                     lo = P$beta_total - 1.96 * P$se_beta_total,
                     hi = P$beta_total + 1.96 * P$se_beta_total)
s05_df$to <- factor(s05_df$to, levels = unique(s05_df$to))
s05_plot <- ggplot(s05_df, aes(x = from, y = beta, colour = from)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_pointrange(aes(ymin = lo, ymax = hi)) +
  facet_wrap(~ to) +
  scale_colour_manual(values = PAL_SUMMARY, guide = "none") +
  labs(title = "Total paths of the selected direct-path model (Table S24)",
       x = "From (pre-speech level)", y = "Standardized total path (95% CI)") +
  theme_minimal()
save_summary(s05_plot, "direct_path_S05_selected_paths.png")
rm(s05_lab, s05_df, s05_plot)


## =============================================================================
## SECTION 6. Sensitivity analyses
## =============================================================================
## What it does : total paths under robust SEs, condition as covariate, without cartoon-alternative
##                participants, with slopes; two-construct and positive-affect models; Table 1 timing;
##                positive-affect specifications; the paths of the frFoc model.
## Produces     : csv/v43_direct_path_sensitivity.csv, _other_models.csv, _table1_timing.csv,
##                _positive_affect_specs.csv.
## Needs        : saved fits (Section 3).

## ---- 6.1 Helper functions for this section ----------------------------------------
## sensitivity_row(): the six cross-construct total paths and the probability-vs-cost difference test.
## In : model id. Out: one-row data frame (b_ = standardized path, p_ = its p; diff_p; admissibility).
sensitivity_row <- function(id) {
  f <- g(id)
  z <- standardizedSolution(f)
  pp <- parameterEstimates(f)
  o <- c("BL", "BC", "LB", "CB", "LC", "CL")
  x <- sapply(o, function(k) z$est.std[z$op == ":=" & z$lhs == paste0("tot_", k)])
  y <- sapply(o, function(k) z$pvalue[z$op == ":=" & z$lhs == paste0("tot_", k)])
  data.frame(id = id, t(setNames(c(x, y), c(paste0("b_", o), paste0("p_", o)))),
             diff_p = pp$pvalue[pp$lhs == "dT"], adm = admissible(f))
}

## one(): one standardized total path of one model. In: model id, outcome y, predictor x.
## Out: one-row data frame.
one <- function(id, y, x) {
  f <- g(id)
  z <- standardizedSolution(f)
  r <- z[z$op == ":=" & z$lhs == paste0("tot_", y, x), ]
  data.frame(id = id, path = paste0(x, "->", y), beta = r$est.std, p = r$pvalue, adm = admissible(f))
}

## positive_affect_spec_row(): total paths from probability and cost to positive affect, BIC and admissibility.
## In : model id. Out: one-row data frame.
positive_affect_spec_row <- function(id) {
  f <- g(id)
  z <- standardizedSolution(f)
  k <- function(l) z[z$op == ":=" & z$lhs == l, ]
  data.frame(id = id, beta_prob = k("tot_AL")$est.std, p_prob = k("tot_AL")$pvalue,
             beta_cost = k("tot_AC")$est.std, p_cost = k("tot_AC")$pvalue,
             bic = fitMeasures(f, "bic"), adm = admissible(f))
}

## ---- 6.2 Sensitivity of the selected model's total paths --------------------------------
S <- do.call(rbind, lapply(c("A", "A_MLR", "armRI", "armRIw", "nocart", "S_B", "S_BL"), sensitivity_row))
write.csv(S, "csv/v43_direct_path_sensitivity.csv", row.names = FALSE)
print(S, digits = 3, row.names = FALSE)

## ---- 6.3 Other models: two constructs, positive affect, all four constructs -------------
O <- rbind(one("prob", "B", "L"), one("cost", "B", "C"),
           one("prob2", "B", "L"), one("cost2", "B", "C"),
           one("PA", "A", "L"), one("PA", "A", "C"), one("PA", "L", "A"), one("PA", "C", "A"),
           one("PA_arm", "A", "L"), one("PA_arm", "A", "C"),
           one("PA_nc", "A", "L"), one("PA_nc", "A", "C"),
           one("A4", "B", "L"), one("A4", "B", "C"))
write.csv(O, "csv/v43_direct_path_other_models.csv", row.names = FALSE)
print(O, digits = 3, row.names = FALSE)

## ---- 6.4 Table 1 timing: appraisal at the previous vs the same assessment -------------
sm <- parameterEstimates(g("same"))
T1 <- sm[(sm$lhs %in% c("T1in_L", "T1in_C") & sm$op == ":=") |
           (sm$label %in% c("kD_BL", "kD_BC", "sm_BL", "sm_BC") & sm$lhs == "wB2"),
         c("lhs", "rhs", "label", "est", "se", "pvalue")]
write.csv(T1, "csv/v43_direct_path_table1_timing.csv", row.names = FALSE)
print(T1, digits = 3, row.names = FALSE)

## ---- 6.5 Positive-affect specifications ------------------------------------------------
PG <- do.call(rbind, lapply(grep("^PAg_", names(J), value = TRUE), positive_affect_spec_row))
write.csv(PG, "csv/v43_direct_path_positive_affect_specs.csv", row.names = FALSE)
print(PG, digits = 3, row.names = FALSE)

## ---- 6.6 Positive-affect model: probability vs cost difference and fit -----------------
pa <- parameterEstimates(g("PA"))
print(pa[pa$op == ":=" & pa$lhs %in% c("dT"), c("lhs", "est", "se", "pvalue")], digits = 3)
print(round(fitMeasures(g("PA"), c("chisq", "df", "cfi", "tli", "rmsea", "srmr")), 3))

## ---- 6.7 Fit of the selected model -------------------------------------------------------
print(round(fitMeasures(A, c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic")), 3))

## ---- 6.8 Paths from probability and cost to anxiety, free by transition (frFoc) -----------
ff <- parameterEstimates(g("frFoc"))
print(ff[grepl("^k[LD]_B[LC]_", ff$label) & ff$op == "~" & !duplicated(ff$label), c("label", "est", "se", "pvalue")],
      digits = 3, row.names = FALSE)

## ---- 6.9 Summary graph ------------------------------------------------------------
## Standardized total paths from probability and cost to next-session anxiety under each sensitivity
## analysis (filled = p < .05); A is the selected model.
s06_df <- rbind(data.frame(id = S$id, path = "Probability", beta = S$b_BL, p = S$p_BL),
                data.frame(id = S$id, path = "Cost", beta = S$b_BC, p = S$p_BC))
s06_df$id <- factor(s06_df$id, levels = rev(S$id))
s06_df$sig <- ifelse(s06_df$p < .05, "p < .05", "p >= .05")
s06_plot <- ggplot(s06_df, aes(x = beta, y = id, colour = path, shape = sig)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(size = 2.5) +
  scale_colour_manual(values = PAL_SUMMARY) +
  scale_shape_manual(values = c(`p < .05` = 16, `p >= .05` = 1)) +
  labs(title = "Paths to next-session state anxiety: sensitivity analyses",
       x = "Standardized total path (beta)", y = "Model id", colour = "From", shape = NULL) +
  theme_minimal()
save_summary(s06_plot, "direct_path_S06_sensitivity.png")
rm(s06_df, s06_plot)


## =============================================================================
## SECTION 7. Figure of the direct-path model
## =============================================================================
## What it does : draws the model structure (panel A) and the standardized lagged paths with the
##                same-assessment correlations (B: from pre-speech level; C: from in-session change).
## Produces     : figures/figure2_direct_path_riclpm.png; sessionInfo_v43_direct_path.txt.
## Needs        : A (Section 3), P (Section 5).

## ---- 7.1 Open the figure file and set up the drawing area ---------------------------
## Units are inches (asp = 1), origin bottom left.
fig_FH <- 3.40
png("figures/figure2_direct_path_riclpm.png", width = 6.5, height = fig_FH, units = "in", res = 320)
par(mar = c(0, 0, 0, 0), family = "Helvetica")
plot.new()
plot.window(xlim = c(0, 6.5), ylim = c(0, fig_FH), xaxs = "i", yaxs = "i", asp = 1)
fig_INK <- "#111111"                     # significant paths and outlines
fig_GR <- "#a8a8a8"                      # non-significant paths
fig_th <- seq(0, 2 * pi, length.out = 120)
fig_z <- standardizedSolution(A)
fig_up <- fig_FH - 3.30
fig_aO <- .37                            # half-width of the construct ovals
fig_bO <- .135                           # half-height of the construct ovals

## ---- 7.2 Drawing helpers --------------------------------------------------------------
## fig_head(): filled arrowhead at (x1, y1), pointing away from (x0, y0); s = head length.
fig_head <- function(x0, y0, x1, y1, col, s = .075) {
  u <- c(x1 - x0, y1 - y0)
  u <- u / sqrt(sum(u^2))
  n <- c(-u[2], u[1])
  polygon(c(x1, x1 - s * u[1] + .42 * s * n[1], x1 - s * u[1] - .42 * s * n[1]),
          c(y1, y1 - s * u[2] + .42 * s * n[2], y1 - s * u[2] - .42 * s * n[2]),
          col = col, border = NA)
}
## fig_arrow(): straight one-headed arrow from (x0, y0) to (x1, y1).
fig_arrow <- function(x0, y0, x1, y1, col = fig_INK, lwd = 1.3) {
  u <- c(x1 - x0, y1 - y0)
  u <- u / sqrt(sum(u^2))
  segments(x0, y0, x1 - .05 * u[1], y1 - .05 * u[2], col = col, lwd = lwd)
  fig_head(x0, y0, x1, y1, col)
}
## fig_dbl(): straight two-headed arrow (a correlation).
fig_dbl <- function(x0, y0, x1, y1, col = fig_INK, lwd = .9) {
  u <- c(x1 - x0, y1 - y0)
  u <- u / sqrt(sum(u^2))
  segments(x0 + .04 * u[1], y0 + .04 * u[2], x1 - .04 * u[1], y1 - .04 * u[2], col = col, lwd = lwd)
  fig_head(x0, y0, x1, y1, col, .06)
  fig_head(x1, y1, x0, y0, col, .06)
}
## fig_arc(): curved two-headed arrow (quadratic Bezier p0 -> control cc -> p1).
## Out: the point on the curve where its label goes.
fig_arc <- function(p0, cc, p1, col = fig_INK, lwd = .9) {
  t <- seq(0, 1, length.out = 60)
  x <- (1 - t)^2 * p0[1] + 2 * t * (1 - t) * cc[1] + t^2 * p1[1]
  y <- (1 - t)^2 * p0[2] + 2 * t * (1 - t) * cc[2] + t^2 * p1[2]
  lines(x[4:57], y[4:57], col = col, lwd = lwd)
  fig_head(x[55], y[55], p1[1], p1[2], col, .06)
  fig_head(x[6], y[6], p0[1], p0[2], col, .06)
  c(x[17], y[17])
}
## fig_oval(): white ellipse centred at (x, y) with label t.
fig_oval <- function(x, y, t, a = fig_aO, b = fig_bO) {
  polygon(x + a * cos(fig_th), y + b * sin(fig_th), col = "white", border = fig_INK, lwd = 1.2)
  text(x, y, t, cex = .58)
}
## fig_edge(): point on the ellipse centred at (x, y) in the direction of (tx, ty).
fig_edge <- function(x, y, tx, ty, a = fig_aO, b = fig_bO) {
  dx <- tx - x
  dy <- ty - y
  k <- 1 / sqrt((dx / a)^2 + (dy / b)^2)
  c(x + k * dx, y + k * dy)
}
## fig_star(): significance stars for a p value.
fig_star <- function(p) if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
## fig_lab(): coefficient label, e.g. ".25**" or "−.10" (typographic minus, no leading zero).
fig_lab <- function(b, p) paste0(ifelse(round(b, 2) < 0, "−", ""), sub("^0", "", sprintf("%.2f", abs(b))), fig_star(p))
## fig_tag(): label on a white box; bold and black if significant (sg), grey otherwise.
fig_tag <- function(x, y, s, sg, cex = .57) {
  f <- if (sg) 2 else 1
  w <- strwidth(s, cex = cex, font = f)
  h <- strheight("0", cex = cex, font = f)
  rect(x - w / 2 - .015, y - h / 2 - .017, x + w / 2 + .015, y + h / 2 + .017, col = "white", border = NA)
  text(x, y, s, cex = cex, col = if (sg) fig_INK else "#8a8a8a", font = f)
}
## fig_cr(): standardized correlation of two latent variables. Out: c(r, p).
fig_cr <- function(a, b) {
  r <- fig_z[fig_z$op == "~~" & ((fig_z$lhs == a & fig_z$rhs == b) | (fig_z$lhs == b & fig_z$rhs == a)), ]
  c(r$est.std[1], r$pvalue[1])
}

## ---- 7.3 Panel A: model structure across the eight assessments -------------------------
text(0.02, 3.21 + fig_up, "A. Model structure, for each construct", adj = c(0, .5), font = 2, cex = .72)
fig_yb <- 2.71 + fig_up                  # height of the pre/post boxes
fig_xp <- c(.42, 2.03, 3.64, 5.25)       # x of each session's pre-speech box
fig_dx <- .66                            # pre-to-post distance
fig_bw <- .25
fig_bh <- .115
fig_yd <- 2.31 + fig_up                  # height of the in-session change ovals
for (fig_s in 1:4) {
  text(fig_xp[fig_s] + fig_dx / 2, 3.03 + fig_up, paste("Session", fig_s), cex = .6, col = "#333333")
  ## pre- and post-speech boxes
  for (fig_o in 0:1) {
    fig_x <- fig_xp[fig_s] + fig_o * fig_dx
    rect(fig_x - fig_bw, fig_yb - fig_bh, fig_x + fig_bw, fig_yb + fig_bh, col = "white", border = fig_INK, lwd = 1.1)
    text(fig_x, fig_yb, c("Pre", "Post")[fig_o + 1], cex = .6)
  }
  ## in-session change oval, with its links to the pre (arrow) and post (line) boxes
  fig_xd <- fig_xp[fig_s] + fig_dx / 2
  polygon(fig_xd + .135 * cos(fig_th), fig_yd + .10 * sin(fig_th), col = "white", border = fig_INK, lwd = 1)
  text(fig_xd, fig_yd, "Δ", cex = .62)
  segments(fig_xp[fig_s] + fig_dx, fig_yb - fig_bh, fig_xd + .06, fig_yd + .09, col = fig_GR, lwd = 1)
  fig_arrow(fig_xp[fig_s] + .03, fig_yb - fig_bh, fig_xd - .07, fig_yd + .085, col = fig_GR, lwd = 1)
  ## to the next session: change -> next pre-speech, and the upper arc (pre-speech level carried directly)
  if (fig_s < 4) {
    fig_arrow(fig_xd + .135, fig_yd + .005, fig_xp[fig_s + 1] - .05, fig_yb - fig_bh - .005, col = fig_INK, lwd = 1.3)
    fig_tt <- seq(0, pi, length.out = 50)
    fig_cx <- (fig_xp[fig_s] + fig_xp[fig_s + 1]) / 2
    fig_rx <- (fig_xp[fig_s + 1] - fig_xp[fig_s]) / 2 - .05
    lines(fig_cx - fig_rx * cos(fig_tt), fig_yb + fig_bh + .03 + .105 * sin(fig_tt), col = fig_INK, lwd = 1.5)
    fig_head(fig_cx + fig_rx, fig_yb + fig_bh + .075, fig_cx + fig_rx, fig_yb + fig_bh + .004, fig_INK, .07)
  }
}
text(1.225, 2.125 + fig_up, "Δ = in-session change", cex = .56, col = "#333333")
text(3.6, 2.125 + fig_up, "Upper arcs: pre-speech level carried directly to the next session", cex = .56, col = "#333333")

## ---- 7.4 Panels B and C: lagged paths and same-assessment correlations ---------------
fig_V <- c("Anxiety", "Probability", "Cost")
fig_K <- c("B", "L", "C")
fig_yy <- c(1.43, .86, .29)              # heights of the three construct rows

## fig_panel(): draw panel B or C from the table P.
## In : x of the left and right columns, P's columns holding beta and p, panel title, left column
##      heading, prefix of the left-column variables ("w" level or "d" in-session change). Out: none.
fig_panel <- function(xl, xr, bcol, pcol, ttl, hl, lv) {
  text(xl - .56, 1.93, ttl, adj = c(0, .5), font = 2, cex = .72)
  text(xl, 1.71, hl, cex = .56, col = "#333333")
  text(xr, 1.71, "Next pre-speech", cex = .56, col = "#333333")
  ## lagged paths, non-significant first so significant arrows are drawn on top; labels collected in tg
  ord <- order(P[[pcol]] < .05)
  tg <- list()
  for (i in ord) {
    y0 <- fig_yy[match(P$from[i], fig_V)]
    y1 <- fig_yy[match(P$to[i], fig_V)]
    a <- fig_edge(xl, y0, xr, y1)
    b <- fig_edge(xr, y1, xl, y0)
    sg <- P[[pcol]][i] < .05
    fig_arrow(a[1], a[2], b[1], b[2], col = if (sg) fig_INK else fig_GR,
              lwd = if (sg) .8 + 2.8 * abs(P[[bcol]][i]) else .75)
    f <- if (y0 == y1) .5 else if (abs(y0 - y1) > .9) .13 else .30
    tg[[length(tg) + 1]] <- list(a[1] + f * (b[1] - a[1]), a[2] + f * (b[2] - a[2]),
                                 fig_lab(P[[bcol]][i], P[[pcol]][i]), sg)
  }
  ## same-assessment correlations in each column: neighbours with straight arrows, anxiety-cost with an arc
  for (cl in list(list(x = xl, s = -1, f = function(k) paste0(lv, k, "1")),
                  list(x = xr, s = 1, f = function(k) paste0("w", k, "2")))) {
    for (j in 1:2) {
      e <- fig_cr(cl$f(fig_K[j]), cl$f(fig_K[j + 1]))
      fig_dbl(cl$x, fig_yy[j] - fig_bO, cl$x, fig_yy[j + 1] + fig_bO, if (e[2] < .05) fig_INK else fig_GR)
      tg[[length(tg) + 1]] <- list(cl$x, (fig_yy[j] + fig_yy[j + 1]) / 2, fig_lab(e[1], e[2]), e[2] < .05)
    }
    e <- fig_cr(cl$f("B"), cl$f("C"))
    p0 <- fig_edge(cl$x, fig_yy[1], cl$x + cl$s * .55, fig_yy[2])
    p1 <- fig_edge(cl$x, fig_yy[3], cl$x + cl$s * .55, fig_yy[2])
    m <- fig_arc(p0, c(cl$x + cl$s * .80, fig_yy[2]), p1, if (e[2] < .05) fig_INK else fig_GR)
    tg[[length(tg) + 1]] <- list(m[1], m[2], fig_lab(e[1], e[2]), e[2] < .05)
  }
  ## labels over the lines, then the construct ovals on top
  for (l in tg) fig_tag(l[[1]], l[[2]], l[[3]], l[[4]])
  for (k in 1:3) {
    fig_oval(xl, fig_yy[k], fig_V[k])
    fig_oval(xr, fig_yy[k], fig_V[k])
  }
}

fig_panel(.60, 2.62, "beta_total", "p_total", "B. Pre-speech level to next session", "Pre-speech, t", "w")
fig_panel(3.87, 5.89, "beta_insession", "p_insession", "C. In-session change to next session", "In-session change, t", "d")

## ---- 7.5 Divider lines and close the file ------------------------------------------
segments(3.25, .08, 3.25, 2.03, col = "#c9c9c9", lwd = .8)
segments(.02, 2.06, 6.48, 2.06, col = "#c9c9c9", lwd = .8)
invisible(dev.off())
rm(list = ls(pattern = "^fig_"))

## ---- 7.6 Summary graph ------------------------------------------------------------
## The standardized paths drawn in panels B and C: rows = outcome at the next pre-speech assessment,
## columns = predictor at the previous session (* p < .05); darker = larger |beta|.
s07_lab <- c(Anxiety = "State anxiety", Probability = "Probability", Cost = "Cost")
s07_df <- rbind(data.frame(panel = "B. From pre-speech level (total path)", from = P$from, to = P$to,
                           beta = P$beta_total, p = P$p_total),
                data.frame(panel = "C. From in-session change", from = P$from, to = P$to,
                           beta = P$beta_insession, p = P$p_insession))
s07_df$from <- factor(s07_lab[s07_df$from], levels = s07_lab)
s07_df$to <- factor(s07_lab[s07_df$to], levels = rev(s07_lab))
s07_df$label <- paste0(sprintf("%.2f", s07_df$beta), ifelse(s07_df$p < .05, "*", ""))
s07_plot <- ggplot(s07_df, aes(x = from, y = to, fill = beta)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = label), size = 4) +
  facet_wrap(~ panel) +
  scale_fill_gradient2(low = PAL_SUMMARY[["Neutral"]], mid = "white", high = PAL_SUMMARY[["Neutral"]],
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Standardized lagged paths drawn in the direct-path figure",
       x = "From (previous session)", y = "To (next pre-speech)", fill = "beta") +
  theme_minimal()
save_summary(s07_plot, "direct_path_S07_figure_paths.png")
rm(s07_lab, s07_df, s07_plot)

## ---- 7.7 Session information ----------------------------------------------------------
writeLines(capture.output(sessionInfo()), "sessionInfo_v43_direct_path.txt")
