## =============================================================================
## PCQ v43: the lag-specific eight-assessment RI-CLPM reported in the main text
## (Figure 2, Table 3 panel rows) and supplement Section S19 (Tables S24-S26;
## Table S23, the structures compared with equal paths, comes from PCQ_v43_direct_path_model.R).
##
## Run from the project folder, the one that holds R/ (all four scripts) and
## data/pcq_analysis_public.csv:
##     Rscript R/PCQ_v43_lag_specific_model.R
## This script reuses sections 1 and 2 of PCQ_v43_direct_path_model.R (data,
## parcels and the model builder) without running that script's fits.
## Requires lavaan; uses up to PCQ_CORES cores (default 8); about 25 minutes with 8 cores.
## Stage 3 adds robust standard errors, condition on the random intercepts and
## the sample without the cartoon-alternative participants.
## Positive affect model: every construct has an in-session (gain) random intercept.
## Writes csv/v43_*.csv, figures/figure2_lag_specific_riclpm.png, v43_fits/*.rds
## and sessionInfo_v43_lag_specific.txt.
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
##
## Reporting convention. The model is fitted with d(t) = post - pre, so a decline
## during the speech is negative. Every reported path FROM in-session change, and
## every correlation between in-session change and a level, is reported for the
## in-session REDUCTION, pre - post (= -d): the sign of the estimate is flipped,
## and its SE and p are unchanged. A negative path then means that a larger
## reduction predicts a lower next-session score. Fit, Wald tests and total paths
## (kF + kG*a, in which both factors flip) are unaffected.
## =============================================================================
suppressPackageStartupMessages({library(lavaan); library(parallel)})
ex <- parse(if (file.exists("R/PCQ_v43_direct_path_model.R")) "R/PCQ_v43_direct_path_model.R" else "PCQ_v43_direct_path_model.R")
stop_at <- which(vapply(ex, function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name("fn")), TRUE))[1]
for (i in seq_len(stop_at - 1)) eval(ex[[i]], envir = globalenv())          # sections 1-2 of the direct-path script
dir.create("v43_fits", showWarnings = FALSE); options(width = 200)
combn <- function(x, m, ...) if (length(x) < m) list() else utils::combn(x, m, ...)   # allows a one-construct model
V <- c("B", "L", "C"); NM <- c(B = "anxiety", L = "probability", C = "cost", A = "positive affect")

## ---- 1. Model syntax ------------------------------------------------------------
nodefs <- function(s) paste(grep(":=", strsplit(s, "\n")[[1]], value = TRUE, invert = TRUE), collapse = "\n")
first_free <- function(s) { L <- strsplit(s, "\n")[[1]]; i <- grepl("^w[ABLC]2 ~ ", L)
  L[i] <- gsub("kD_", "kG_", gsub("kL_", "kF_", L[i])); paste(L, collapse = "\n") }
first_defs <- function(s, VV) { for (y in VV) for (x in VV)
  s <- paste0(s, "\n", sprintf("first_%s%s := kF_%s%s + %s", y, x, y, x, paste(sprintf("kG_%s%s*a_%s%s", y, VV, VV, x), collapse = " + "))); s }
## free only the Session 1 -> 2 paths into anxiety from the given predictors
first_into_B <- function(s, xs) { L <- strsplit(s, "\n")[[1]]; i <- grepl("^wB2 ~ ", L)
  for (x in xs) L[i] <- gsub(sprintf("kL_B%s\\*", x), sprintf("kF_B%s*", x), gsub(sprintf("kD_B%s\\*", x), sprintf("kG_B%s*", x), L[i])); paste(L, collapse = "\n") }
## additionally free the Session 3 -> 4 paths into anxiety (kH_ level, kJ_ in-session change)
last_into_B <- function(s, xs) { L <- strsplit(s, "\n")[[1]]; i <- grepl("^wB4 ~ ", L)
  for (x in xs) L[i] <- gsub(sprintf("kL_B%s\\*", x), sprintf("kH_B%s*", x), gsub(sprintf("kD_B%s\\*", x), sprintf("kJ_B%s*", x), L[i])); paste(L, collapse = "\n") }
all_cross <- function(s) paste0(s, "\n", paste(apply(expand.grid(V, V), 1, function(r) sprintf("RI%s ~~ w%s1", r[1], r[2])), collapse = "\n"))
## anxiety's in-session change kept, but its paths to the next pre-speech levels fixed at 0
zero_dB <- function(s) gsub("k[DG]_[BLC]B\\*(dB[0-9])", "0*\\1", s)
## anxiety measured at the four pre-speech assessments only (no post-speech anxiety, so no anxiety in-session change)
no_post_B <- function(s) { po <- paste(c(2, 4, 6, 8), collapse = "|"); L <- strsplit(s, "\n")[[1]]
  L <- L[!grepl(sprintf("^(FB(%s) |B(%s)_[0-9] ~)", po, po), L)]
  L <- gsub(" \\+ k[DG]_[BLC]B\\*dB[0-9]", "", L); L <- L[!grepl("PB", L) & !grepl("dB[0-9]", L)]
  L <- gsub(sprintf(" \\+ 1\\*B(%s)_[0-9]", po), "", L); L <- gsub(sprintf(" \\+ 1\\*FB(%s)", po), "", L)
  out <- paste(L, collapse = "\n"); stopifnot(!grepl("FB2|FB4|FB6|FB8|B2_|B4_|B6_|B8_|dB|PB", out)); out }

LAG <- first_defs(first_free(build()), V)
PAV <- c("A", "L", "C")
J1 <- list(                                    # stage 1: default start values
  lag          = LAG,
  equal        = build(),
  byT          = build(byT = TRUE),
  first_none   = nodefs(first_free(build(ic = "none"))),
  first_cross  = nodefs(first_free(all_cross(build(ic = "none")))),
  noPostB      = no_post_B(nodefs(first_free(build()))),
  prob_only    = nodefs(first_free(build(V = c("B", "L")))),
  cost_only    = nodefs(first_free(build(V = c("B", "C")))),
  anx_only     = nodefs(first_free(build(V = "B"))),
  PA_equal     = build(V = PAV, Pset = c("A", "L")))   # with all three in-session factors, equal paths are inadmissible
fp <- function(n) file.path("v43_fits", paste0(n, ".rds"))
fit_all <- function(J, start = function(n) "default") invisible(mclapply(names(J)[!file.exists(fp(names(J)))], function(n) {
  f <- try(fit_dp(J[[n]], d, "ML", start(n)), silent = TRUE); if (!inherits(f, "try-error")) saveRDS(f, fp(n)) else message(n, " failed: ", f); NULL },
  mc.cores = CORES, mc.preschedule = FALSE))
fit_all(J1); g <- function(n) readRDS(fp(n)); M <- g("lag")
pe0 <- parameterEstimates(M); vPLC <- pe0$est[pe0$op == "~~" & pe0$lhs == "PL" & pe0$rhs == "PC"]
J2 <- list(                                    # stage 2: start from the lag-specific or equal-paths estimates
  first_into_B_LC  = first_into_B(build(), c("L", "C")),
  first_into_B_all = first_into_B(build(), c("B", "L", "C")),
  last_into_B_LC   = nodefs(last_into_B(first_free(build()), c("L", "C"))),
  last_into_B_all  = nodefs(last_into_B(first_free(build()), c("B", "L", "C"))),
  byT_Pfix         = sub("\nPL ~~ PC\n", sprintf("\nPL ~~ %.6f*PC\n", vPLC), build(byT = TRUE), fixed = TRUE),
  zeroDB           = zero_dB(nodefs(first_free(build()))),
  PA_lag_AL        = nodefs(first_free(build(V = PAV, Pset = c("A", "L")))),       # as PA_equal, Session 1 -> 2 free
  PA_lag           = first_defs(first_free(build(V = PAV, Pset = PAV)), PAV))     # selected: every construct has an in-session factor
stopifnot(grepl("PL ~~ 0.0", J2$byT_Pfix))
fit_all(J2, function(n) if (n %in% c("first_into_B_LC", "first_into_B_all")) g("equal") else if (n %in% c("PA_lag", "PA_lag_AL")) g("PA_equal") else M)
## stage 3: robustness of the selected model (start from its estimates)
J3 <- list(lag_MLR = list(s = LAG, e = "MLR", d = d),                                  # robust (Huber-White) standard errors
           lag_armRI = list(s = first_defs(first_free(build(armcov = "RI")), V), e = "ML", d = d),   # condition on the random intercepts
           lag_nocart = list(s = LAG, e = "ML", d = d[!d$cartoon, ]),                    # without the cartoon-alternative participants
           equal_MLR = list(s = build(), e = "MLR", d = d))                                    # equal paths, robust SEs (for the scaled difference test)
invisible(mclapply(names(J3)[!file.exists(fp(names(J3)))], function(n) { j <- J3[[n]]
  f <- try(fit_dp(j$s, j$d, j$e, if (n == "lag_armRI") "default" else if (n == "equal_MLR") g("equal") else M), silent = TRUE); if (!inherits(f, "try-error")) saveRDS(f, fp(n)) else message(n, " failed: ", f); NULL },
  mc.cores = CORES, mc.preschedule = FALSE))
E <- g("equal")

## ---- 2. Table S25: transition-specific versions and nested tests ------------------------------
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
fitrow <- function(id, lab) { f <- g(id); m <- fitMeasures(f, c("npar", "chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic", "bic2"))
  data.frame(id = id, model = lab, as.list(unclass(m)), admissible = admissible(f), check.names = FALSE) }
T23 <- do.call(rbind, mclapply(rows, function(r) fitrow(r[1], r[2]), mc.cores = CORES))   # fitMeasures refits each baseline model; names(T23)[names(T23) == "bic2"] <- "sabic"
write.csv(T23, "csv/v43_model_comparison.csv", row.names = FALSE); print(T23[, -2], digits = 5, row.names = FALSE)
lrt <- function(a, b) { x <- lavTestLRT(g(a), g(b)); data.frame(free = a, restricted = b, dchisq = x$`Chisq diff`[2], ddf = x$`Df diff`[2], p = x$`Pr(>Chisq)`[2]) }
LR <- do.call(rbind, list(lrt("lag", "equal"), lrt("byT_Pfix", "equal"), lrt("first_into_B_LC", "equal"), lrt("first_into_B_all", "equal"), lrt("last_into_B_LC", "lag"),
  lrt("last_into_B_all", "lag"), lrt("byT_Pfix", "lag"), lrt("byT", "lag"), lrt("lag", "zeroDB"), lrt("PA_lag_AL", "PA_equal"), lrt("PA_lag", "PA_lag_AL")))
write.csv(LR, "csv/v43_nested_tests.csv", row.names = FALSE); print(LR, digits = 4, row.names = FALSE)
## Satorra-Bentler scaled difference test of the selected model against equal paths (robust standard errors)
SB <- lavTestLRT(g("lag_MLR"), g("equal_MLR"), method = "satorra.bentler.2001")
write.csv(data.frame(free = "lag_MLR", restricted = "equal_MLR", dchisq_scaled = SB[2, "Chisq diff"], ddf = SB[2, "Df diff"], p = SB[2, "Pr(>Chisq)"]), "csv/v43_scaled_difference_test.csv", row.names = FALSE); print(SB)

## ---- 3. Table S24: direct lagged paths of the selected model, by transition -------
paths <- function(f, VV = V, model = "") { z <- standardizedSolution(f); pe <- parameterEstimates(f); out <- list()
  for (t in 1:3) for (y in VV) for (x in VV) for (k in c("w", "d")) {
    i <- which(z$op == "~" & z$lhs == paste0("w", y, t + 1) & z$rhs == paste0(k, x, t)); if (!length(i)) next
    j <- which(pe$op == "~" & pe$lhs == paste0("w", y, t + 1) & pe$rhs == paste0(k, x, t)); sg <- if (k == "d") -1 else 1   # reductions
    out[[length(out) + 1]] <- data.frame(model = model, transition = sprintf("%d to %d", t, t + 1), to = NM[y], from = NM[x],
      predictor = if (k == "w") "pre-speech level" else "in-session reduction", label = pe$label[j], b = sg * pe$est[j], se = pe$se[j],
      beta = sg * z$est.std[i], se_beta = z$se[i], p = z$pvalue[i]) }
  do.call(rbind, out) }
P <- paths(M, model = "lag"); write.csv(P, "csv/v43_selected_paths.csv", row.names = FALSE)
print(P[P$to == "anxiety", -1], digits = 3, row.names = FALSE)
tot <- function(f, VV = V) { pe <- parameterEstimates(f); z <- standardizedSolution(f)
  do.call(rbind, lapply(c("first", "tot"), function(w) do.call(rbind, lapply(VV, function(y) do.call(rbind, lapply(VV, function(x) { l <- paste0(w, "_", y, x)
    data.frame(transition = if (w == "first") "1 to 2" else "later", to = NM[y], from = NM[x], b = pe$est[pe$op == ":=" & pe$lhs == l], se = pe$se[pe$op == ":=" & pe$lhs == l],
               beta = z$est.std[z$op == ":=" & z$lhs == l], p = pe$pvalue[pe$op == ":=" & pe$lhs == l]) })))))) }
TT <- tot(M); write.csv(TT, "csv/v43_selected_total_paths.csv", row.names = FALSE); print(TT, digits = 3, row.names = FALSE)

## ---- 4. Does each path change after Session 1? (Wald tests, selected model) -----------
W <- do.call(rbind, lapply(V, function(y) do.call(rbind, lapply(V, function(x) {
  cc <- c(level = sprintf("kF_%s%s == kL_%s%s", y, x, y, x), change = sprintf("kG_%s%s == kD_%s%s", y, x, y, x))
  cc <- c(cc, joint = paste(cc, collapse = "\n"))
  do.call(rbind, lapply(names(cc), function(n) { w <- lavTestWald(M, cc[[n]]); data.frame(to = NM[y], from = NM[x], test = n, chisq = w$stat, df = w$df, p = w$p.value) })) }))))
write.csv(W, "csv/v43_first_vs_later_wald.csv", row.names = FALSE); print(W[W$to == "anxiety", ], digits = 3, row.names = FALSE)

## ---- 5. Appraisals vs anxiety's own carry-over and habituation (standardized differences)
z <- standardizedSolution(M); VS <- lavInspect(M, "vcov.std.all"); pt <- parTable(M); fr <- pt[pt$free > 0, ]; fr <- fr[order(fr$free), ]
stopifnot(nrow(fr) == ncol(VS)); colnames(VS) <- rownames(VS) <- paste0(fr$lhs, fr$op, fr$rhs)
## estimates are on the reported scale (reductions for d); w are weights, and the anxiety terms are the last na
contrast <- function(l, r, w, na, what) { sg <- ifelse(grepl("^d", r), -1, 1)
  e <- sg * sapply(r, function(x) z$est.std[z$op == "~" & z$lhs == l & z$rhs == x]); k <- match(paste0(l, "~", r), colnames(VS))
  dlt <- sum(w * e); wd <- w * sg; se <- sqrt(drop(t(wd) %*% VS[k, k] %*% wd)); ia <- seq_len(length(r)) > length(r) - na
  data.frame(outcome = l, comparison = what, appraisal = sum((w * e)[!ia]), anxiety = -sum((w * e)[ia]), difference = dlt, se = se, z = dlt / se, p = 2 * pnorm(-abs(dlt / se))) }
cf <- function(t, a, b, lab) contrast(paste0("wB", t + 1), paste0(c(a, b), t), c(1, -1), 1, sprintf("%d to %d: %s", t, t + 1, lab))
D <- do.call(rbind, c(
  lapply(1:3, function(t) cf(t, "wL", "wB", "probability level vs anxiety level")),
  lapply(1:3, function(t) cf(t, "wC", "wB", "cost level vs anxiety level")),
  lapply(1:3, function(t) cf(t, "dL", "dB", "probability reduction vs anxiety reduction")),
  lapply(1:3, function(t) cf(t, "dC", "dB", "cost reduction vs anxiety reduction")),
  ## each path signed in its expected direction (levels +, reductions -): appraisals' four against anxiety's two
  lapply(1:3, function(t) contrast(paste0("wB", t + 1), paste0(c("wL", "dL", "wC", "dC", "wB", "dB"), t), c(1, -1, 1, -1, -1, 1), 2,
    sprintf("%d to %d: all four appraisal paths vs anxiety's two (signed in the expected direction)", t, t + 1)))))
write.csv(D, "csv/v43_appraisal_vs_anxiety.csv", row.names = FALSE); print(D, digits = 3, row.names = FALSE)

## ---- 6. Table S26: paths into anxiety across specifications --------------------------
RB <- do.call(rbind, lapply(c("lag", "lag_MLR", "lag_armRI", "lag_nocart", "equal", "first_into_B_LC", "first_into_B_all", "last_into_B_LC", "last_into_B_all", "byT", "byT_Pfix",
  "first_none", "first_cross", "zeroDB", "noPostB", "prob_only", "cost_only", "anx_only"), function(n) {
  f <- g(n); VV <- intersect(V, sub("^RI", "", grep("^RI", lavNames(f, "lv"), value = TRUE))); p <- paths(f, VV, n); p <- p[p$to == "anxiety", ]; p$admissible <- admissible(f); p }))
write.csv(RB, "csv/v43_robustness_paths_into_anxiety.csv", row.names = FALSE)
wide <- reshape(RB[, c("model", "transition", "from", "predictor", "beta", "p")], idvar = c("model", "from", "predictor"), timevar = "transition", direction = "wide")
print(wide, digits = 2, row.names = FALSE)

## ---- 7. Correlations, predictor overlap ------------------------------------------------
C <- z[z$op == "~~" & z$lhs != z$rhs & (grepl("^RI", z$lhs) | grepl("^[wd][BLC][1-4]$", z$lhs)) & !grepl("^[FMP]", z$rhs), c("lhs", "rhs", "est.std", "se", "pvalue")]
fl <- xor(grepl("^d[BLC][1-4]$", C$lhs), grepl("^d[BLC][1-4]$", C$rhs)); C$est.std[fl] <- -C$est.std[fl]   # reductions
C$lhs <- sub("^d", "red", C$lhs); C$rhs <- sub("^d", "red", C$rhs)
write.csv(C, "csv/v43_correlations.csv", row.names = FALSE)
R <- cov2cor(lavInspect(M, "cov.lv")); OV <- data.frame(session = 1:3, r_level = sapply(1:3, function(t) R[paste0("wL", t), paste0("wC", t)]),
  r_reduction = sapply(1:3, function(t) R[paste0("dL", t), paste0("dC", t)]))
write.csv(OV, "csv/v43_probability_cost_overlap.csv", row.names = FALSE); print(OV, digits = 3, row.names = FALSE)

## ---- 8. Secondary model: positive affect in place of anxiety -----------------------------
PA <- g("PA_lag"); PP <- paths(PA, PAV, "PA_lag"); write.csv(PP, "csv/v43_positive_affect_paths.csv", row.names = FALSE)
print(PP[PP$to == "positive affect", -1], digits = 3, row.names = FALSE)
PT <- tot(PA, PAV); write.csv(PT, "csv/v43_positive_affect_total_paths.csv", row.names = FALSE)
cat("PA_lag:", admissible(PA), "\n"); print(round(fitMeasures(PA, c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic", "bic2")), 3))
print(round(fitMeasures(g("PA_equal"), c("chisq", "df", "aic", "bic", "bic2")), 3))
PW <- do.call(rbind, lapply(c("L", "C"), function(x) { cc <- c(sprintf("kF_A%s == kL_A%s", x, x), sprintf("kG_A%s == kD_A%s", x, x))
  w <- lavTestWald(PA, paste(cc, collapse = "\n")); data.frame(to = "positive affect", from = NM[x], chisq = w$stat, df = w$df, p = w$p.value) }))
write.csv(PW, "csv/v43_positive_affect_wald.csv", row.names = FALSE); print(PW, digits = 3, row.names = FALSE)
print(round(fitMeasures(M, c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic", "bic2")), 3))

## ---- 9. Figure 2 (notes are in the manuscript) ------------------------------------------
## Between-person correlations drawn in Figure 2: random intercepts of the pre-speech level (RI) and of the
## in-session change (P, person's typical post - pre; reported as reduction, so RI-P correlations are sign-flipped).
## RI-P covariances of different constructs are fixed at zero (cross0 = TRUE).
zz <- standardizedSolution(M); GI <- zz[zz$op == "~~" & zz$lhs != zz$rhs & grepl("^(RI|P)[BLC]$", zz$lhs) & grepl("^(RI|P)[BLC]$", zz$rhs) & zz$se > 0, c("lhs", "rhs", "est.std", "se", "pvalue")]
flipGI <- xor(grepl("^P", GI$lhs), grepl("^P", GI$rhs)); GI$r_reduction <- ifelse(flipGI, -1, 1) * GI$est.std
write.csv(GI, "csv/v43_between_person_correlations.csv", row.names = FALSE); print(GI, digits = 3, row.names = FALSE)
draw_fig2 <- function(f, file, SH = 2.0) {   # SH: width of the added gain random-intercept column
  z <- standardizedSolution(f)
  g2 <- function(kind, t, y, x) { r <- if (kind == "cor") z[z$op == "~~" & ((z$lhs == y & z$rhs == x) | (z$lhs == x & z$rhs == y)), ]
    else z[z$op == "~" & z$lhs == paste0("w", y, t + 1) & z$rhs == paste0(kind, x, t), ]; c((if (kind == "d") -1 else 1) * r$est.std[1], r$pvalue[1]) }   # reductions
  st <- function(p) if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
  fm <- function(b, p) paste0(ifelse(round(b, 2) < 0, "−", ""), sub("^0", "", sprintf("%.2f", abs(b))), st(p))
  INK <- "#111111"; GR <- "#b0b0b0"; GT <- "#7a7a7a"; th <- seq(0, 2 * pi, length.out = 120)
  hd <- function(p0, p1, col, s = .12) { u <- (p1 - p0) / sqrt(sum((p1 - p0)^2)); n <- c(-u[2], u[1])
    polygon(c(p1[1], p1[1] - s * u[1] + .38 * s * n[1], p1[1] - s * u[1] - .38 * s * n[1]), c(p1[2], p1[2] - s * u[2] + .38 * s * n[2], p1[2] - s * u[2] - .38 * s * n[2]), col = col, border = NA) }
  arr <- function(p0, p1, col, lwd, both = FALSE) { u <- (p1 - p0) / sqrt(sum((p1 - p0)^2)); a <- p0 + both * .09 * u; b <- p1 - .09 * u
    segments(a[1], a[2], b[1], b[2], col = col, lwd = lwd); hd(p0, p1, col); if (both) hd(p1, p0, col) }
  bez <- function(p0, cc, p1, col, lwd, both = FALSE) { t <- seq(0, 1, length.out = 60); Q <- cbind((1 - t)^2 * p0[1] + 2 * t * (1 - t) * cc[1] + t^2 * p1[1], (1 - t)^2 * p0[2] + 2 * t * (1 - t) * cc[2] + t^2 * p1[2])
    lines(Q[(if (both) 4 else 1):57, ], col = col, lwd = lwd); hd(Q[55, ], p1, col); if (both) hd(Q[6, ], p0, col); Q }
  eedge <- function(c0, a, b, q) { dd <- q - c0; c0 + dd / sqrt((dd[1] / a)^2 + (dd[2] / b)^2) }
  LB <- list(); lab <- function(p, e, cex = .80) LB[[length(LB) + 1]] <<- list(p = p, s = fm(e[1], e[2]), sg = e[2] < .05, cex = cex)
  Wd <- 13.2 + SH; y0 <- .55; y1 <- 6.35
  png(file, width = Wd + 1.0, height = y1 - y0, units = "in", res = 300, pointsize = 19); on.exit(dev.off())
  par(mar = c(0, 0, 0, 0), family = "Helvetica"); plot.new(); plot.window(c(-1.0, Wd), c(y0, y1), xaxs = "i", yaxs = "i", asp = 1)
  xR <- 1.25 + SH; aR <- .8; bR <- .42; xQ <- .55; aQ <- .8; bQ <- .42
  K <- c("L", "B", "C"); NMc <- c(L = "Probability", B = "Anxiety", C = "Cost"); yr <- c(L = 4.45, B = 2.95, C = 1.45)
  xs <- c(3.75, 6.45, 9.15, 11.85) + SH; aP <- .64; bP <- .29; dx <- 1.17; aD <- .24; bD <- .2; up <- c(L = 1, B = -1, C = -1)
  lw <- function(e) if (e[2] < .05) 1.2 + 2.6 * abs(e[1]) else 1.1; cl <- function(e) if (e[2] < .05) INK else GR
  text(1.25 + SH / 2, 6.12, "Between person", font = 2, cex = .95); text(7.8 + SH, 6.12, "Within person", font = 2, cex = .95); segments(2.27 + SH, .7, 2.27 + SH, 6.25, col = "#cccccc"); text(xQ, 5.40, "in-session reduction", cex = .66, col = GT); text(xR, 5.40, "level", cex = .66, col = GT)
  for (s in 1:4) text(xs[s] + if (s < 4) dx / 2 else 0, 5.72, paste("Session", s), font = 2, cex = .88)
  for (s in 1:4) text(xs[s], 5.40, "pre-speech", cex = .66, col = GT)
  for (s in 1:3) text(xs[s] + dx, 5.40, "reduction (Δ)", cex = .66, col = GT)
  for (t in 1:3) { a <- xs[t]; n <- xs[t + 1]
    for (k in K) { y <- yr[[k]]; u <- up[[k]]
      e <- g2("w", t, k, k); Q <- bez(c(a + .2, y + u * bP * .95), c((a + n) / 2, y + u * (bP + .55)), c(n - .2, y + u * bP * .95), cl(e), lw(e)); lab(Q[30, ], e)
      e <- g2("d", t, k, k); arr(c(a + dx + aD, y), c(n - aP, y), cl(e), lw(e)); lab(c((a + dx + aD + n - aP) / 2, y + .16), e) }
    for (x in c("L", "C")) { v <- if (x == "L") -1 else 1; yB <- yr[["B"]]
      e <- g2("w", t, "B", x); p0 <- eedge(c(a, yr[[x]]), aP, bP, c(a + .9, yr[[x]] + v)); p1 <- eedge(c(n, yB), aP, bP, c(n - 1.2, yB - v)); arr(p0, p1, cl(e), lw(e)); lab(p0 + .30 * (p1 - p0), e)
      e <- g2("d", t, "B", x); p0 <- eedge(c(a + dx, yr[[x]]), aD, bD, c(a + dx + .3, yr[[x]] + v)); p1 <- eedge(c(n, yB), aP, bP, c(n - .3, yB - v)); arr(p0, p1, cl(e), lw(e)); lab(p0 + .55 * (p1 - p0), e) } }
  
  for (q in list(c("L", "B"), c("B", "C"))) { e <- g2("cor", 0, paste0("RI", q[1]), paste0("RI", q[2])); arr(c(xR, yr[[q[1]]] - bR), c(xR, yr[[q[2]]] + bR), cl(e), 1.1, TRUE); lab(c(xR, mean(yr[q])), e) }
  e <- g2("cor", 0, "RIL", "RIC"); Q <- bez(c(xR - aR * .78, yr[["L"]] - bR * .62), c(xR - 1.35, yr[["B"]]), c(xR - aR * .78, yr[["C"]] + bR * .62), cl(e), 1.1, TRUE); lab(Q[19, ], e)
  for (k in K) { e <- g2("cor", 0, paste0("RI", k), paste0("w", k, 1)); arr(c(xR + aR, yr[[k]]), c(xs[1] - aP, yr[[k]]), cl(e), lw(e), TRUE); lab(c((xR + aR + xs[1] - aP) / 2, yr[[k]] + .17), e) }
  for (q in list(c("L", "B"), c("B", "C"))) { e <- g2("cor", 0, paste0("P", q[1]), paste0("P", q[2])); arr(c(xQ, yr[[q[1]]] - bQ), c(xQ, yr[[q[2]]] + bQ), cl(e), 1.1, TRUE); lab(c(xQ, mean(yr[q])), e) }
  e <- g2("cor", 0, "PL", "PC"); Q <- bez(c(xQ - aQ * .78, yr[["L"]] - bQ * .62), c(-1.25, yr[["B"]]), c(xQ - aQ * .78, yr[["C"]] + bQ * .62), cl(e), 1.1, TRUE); lab(Q[30, ] + c(.05, 0), e)
  for (k in K) { e <- g2("cor", 0, paste0("RI", k), paste0("P", k)); e[1] <- -e[1]; arr(c(xQ + aQ, yr[[k]] - .12), c(xR - aR, yr[[k]] - .12), cl(e), lw(e), TRUE); lab(c((xQ + aQ + xR - aR) / 2 + .05, yr[[k]] + if (k == "B") -.36 else .06), e) }
  for (l in LB) { f <- if (l$sg) 2 else 1; w <- strwidth(l$s, cex = l$cex, font = f); h <- strheight("0", cex = l$cex)
    rect(l$p[1] - w / 2 - .03, l$p[2] - h / 2 - .04, l$p[1] + w / 2 + .03, l$p[2] + h / 2 + .04, col = "white", border = NA); text(l$p[1], l$p[2], l$s, cex = l$cex, font = f, col = if (l$sg) INK else GT) }
  for (k in K) { y <- yr[[k]]; polygon(xQ + aQ * cos(th), y + bQ * sin(th), col = "white", border = INK, lwd = 1.3)
    text(xQ, y + .12, NMc[k], font = 2, cex = .78); text(xQ, y - .15, "Δ random intercept", cex = .62) }
  for (k in K) { y <- yr[[k]]; polygon(xR + aR * cos(th), y + bR * sin(th), col = "white", border = INK, lwd = 1.3)
    text(xR, y + .12, NMc[k], font = 2, cex = .78); text(xR, y - .15, "random intercept", cex = .66)
    for (s in 1:4) { polygon(xs[s] + aP * cos(th), y + bP * sin(th), col = "white", border = INK, lwd = 1.3); text(xs[s], y, NMc[k], cex = .76)
      if (s < 4) { polygon(xs[s] + dx + aD * cos(th), y + bD * sin(th), col = "white", border = INK, lwd = 1.3); text(xs[s] + dx, y, "Δ", cex = .86) } } }
}
draw_fig2(M, "figures/figure2_lag_specific_riclpm.png")
writeLines(capture.output(sessionInfo()), "sessionInfo_v43_lag_specific.txt")
