## =============================================================================
## PCQ v43: the eight-assessment direct-path RI-CLPM (main-text Figure 2,
## supplement Section S19, Tables S23 and S24).
##
## Run from the project folder, the one that holds R/ and data/pcq_analysis_public.csv:
##     Rscript R/PCQ_v43_direct_path_model.R
## Requires lavaan and uses up to PCQ_CORES cores (default 8); about 20 minutes.
## Writes csv/v43_direct_path_*.csv, figures/figure2_direct_path_riclpm.png and v43_direct_path_fits/*.rds.
## All other analyses are in PCQ_v43_reproduction.R.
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
## =============================================================================
suppressPackageStartupMessages({library(lavaan); library(parallel)})
CORES <- as.integer(Sys.getenv("PCQ_CORES", "8"))
data_path <- Sys.getenv("PCQ_DATA_PATH", "data/pcq_analysis_public.csv")
for (p in c("csv", "figures", "v43_direct_path_fits")) dir.create(p, showWarnings = FALSE)
CTL <- list(iter.max = 30000, eval.max = 60000)
PRE <- c(1, 3, 5, 7); POST <- c(2, 4, 6, 8)
NITEMS <- c(B = 6, L = 7, C = 7, A = 5)     # B anxiety, L probability, C cost, A positive affect
STEM <- list(pre  = c(B = "bsam_pre_speech_%d_p%d",  L = "pcq_pre_likelihood_%d_p%d",
                      C = "pcq_pre_consequences_%d_p%d",  A = "panas_pre_speech_%d_p%d"),
             post = c(B = "bsam_post_speech_%d_p%d", L = "pcq_post_likelihood_%d_p%d",
                      C = "pcq_post_consequences_%d_p%d", A = "panas_post_speech_%d_p%d"))

## ---- 1. Data: same parcels and scaling as the four-occasion model ------------
make_data <- function(raw) {
  VV <- names(NITEMS)
  pmap <- lapply(VV, function(v) {
    cols <- sprintf(STEM$pre[v], seq_len(NITEMS[v]), 1)
    f <- cfa(paste0("f =~ ", paste(cols, collapse = " + ")), data = raw, missing = "fiml", std.lv = TRUE)
    ld <- standardizedSolution(f); ld <- ld[ld$op == "=~", ]
    split(seq_len(NITEMS[v])[order(ld$est.std, decreasing = TRUE)], rep_len(c(1, 2, 3, 3, 2, 1), NITEMS[v]))
  }); names(pmap) <- VV
  d <- data.frame(pid = raw$participant_id, arm = raw$final_condition)
  for (v in VV) for (t in 1:4) for (ph in c("pre", "post")) { k <- 2 * (t - 1) + (ph == "post") + 1
    for (p in 1:3) d[[sprintf("%s%d_%d", v, k, p)]] <- rowMeans(raw[, sprintf(STEM[[ph]][v], pmap[[v]][[as.character(p)]], t), drop = FALSE], na.rm = FALSE) }
  for (v in VV) { b <- sd(rowMeans(d[, sprintf("%s1_%d", v, 1:3)], na.rm = TRUE), na.rm = TRUE)
    for (k in 1:8) for (p in 1:3) d[[sprintf("%s%d_%d", v, k, p)]] <- d[[sprintf("%s%d_%d", v, k, p)]] / b }
  d$armS <- as.numeric(d$arm == "Self-Talk")                  # exposure with self-imagery
  d$armO <- as.numeric(d$arm == "Imagined Supportive Other")  # exposure with other-imagery
  d$cartoon <- rowSums(sapply(c("audience_choice_p2", "audience_choice_p3", "audience_choice_baseline_p4"),
                              function(cl) !is.na(raw[[cl]]) & raw[[cl]] == 0)) > 0
  d
}
raw <- read.csv(data_path, check.names = FALSE); d <- make_data(raw)
cat(sprintf("N = %d; probability assessments observed: %d of 8 occasions, %d at the 4 pre-speech occasions\n", nrow(d),
            sum(!is.na(d[, grep("^L[1-8]_1$", names(d))])), sum(!is.na(d[, grep("^L[1357]_1$", names(d))]))))

## ---- 2. Model builder --------------------------------------------------------
meas <- function(x) {
  s <- c()
  for (k in 1:8) { s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", x, k, x, k, x, x, k, x, x, k))
    for (p in 1:3) s <- c(s, sprintf("%s%d_%d ~ i%s%d*1", x, k, p, x, p)) }
  for (p in 1:3) s <- c(s, paste0("M", x, p, " =~ ", paste(sprintf("1*%s%d_%d", x, 1:8, p), collapse = " + ")), sprintf("M%s%d ~~ M%s%d", x, p, x, p))
  s
}
## V constructs (outcome first); Pset constructs with a person in-session factor; ic "own" frees
## RI ~~ own w1; cross0 fixes person-factor covariances of different type AND construct to zero;
## slopes constructs with a linear slope; restrict kL = kD; noD no in-session path; byT all lagged paths
## free by transition; ft function(kind, y, x) freeing selected paths by transition; lagA adds the
## previous across-session change as a predictor of anxiety; armcov condition on RI ("RI") and w2-w4 ("RIw");
## same adds the appraisal rated at the outcome assessment, the structure of the Table 1 predictors.
build <- function(V = c("B", "L", "C"), Pset = V, ic = "own", cross0 = TRUE, slopes = character(0), restrict = FALSE,
                  noD = FALSE, byT = FALSE, ft = NULL, lagA = FALSE, armcov = "none", same = FALSE) {
  s <- c()
  for (x in V) {
    s <- c(s, meas(x), sprintf("F%s1 ~ 0*1", x), sprintf("F%s%d ~ 1", x, 2:8), sprintf("F%s%d ~~ 0*F%s%d", x, 1:8, x, 1:8))
    s <- c(s, paste0("RI", x, " =~ ", paste(sprintf("1*F%s%d", x, 1:8), collapse = " + ")), sprintf("RI%s ~~ RI%s", x, x))
    if (x %in% Pset) s <- c(s, paste0("P", x, " =~ ", paste(sprintf("%d*F%s%d", rep(0:1, 4), x, 1:8), collapse = " + ")), sprintf("P%s ~~ P%s", x, x))
    if (x %in% slopes) s <- c(s, paste0("S", x, " =~ ", paste(sprintf("%d*F%s%d", rep(0:3, each = 2), x, 1:8), collapse = " + ")), sprintf("S%s ~~ S%s", x, x))
    for (t in 1:4) s <- c(s, sprintf("w%s%d =~ 1*F%s%d + 1*F%s%d", x, t, x, PRE[t], x, POST[t]), sprintf("d%s%d =~ 1*F%s%d", x, t, x, POST[t]))
    s <- c(s, sprintf("w%s1 ~~ w%s1", x, x), sprintf("w%s%d ~~ uw%s*w%s%d", x, 2:4, x, x, 2:4), sprintf("d%s%d ~~ ud%s*d%s%d", x, 1:4, x, x, 1:4))
    if (ic == "own") s <- c(s, sprintf("RI%s ~~ w%s1", x, x))
  }
  G <- rbind(data.frame(n = paste0("RI", V), tp = "RI", cn = V), if (length(Pset)) data.frame(n = paste0("P", Pset), tp = "P", cn = Pset),
             if (length(slopes)) data.frame(n = paste0("S", slopes), tp = "S", cn = slopes))
  for (i in seq_len(nrow(G) - 1)) for (j in (i + 1):nrow(G)) {
    z <- cross0 && G$tp[i] != G$tp[j] && G$cn[i] != G$cn[j]
    s <- c(s, sprintf("%s ~~ %s%s", G$n[i], if (z) "0*" else "", G$n[j]))
  }
  for (t in 1:4) for (y in V) s <- c(s, paste0("d", y, t, " ~ ", paste(sprintf("a_%s%s*w%s%d", y, V, V, t), collapse = " + ")))
  for (t in 2:4) for (y in V) {
    sf <- function(kind, x) if (byT || (!is.null(ft) && ft(kind, y, x))) paste0("_", t) else ""
    rl <- sprintf("kL_%s%s%s*w%s%d", y, V, vapply(V, function(x) sf("kL", x), ""), V, t - 1)
    if (lagA && y == "B") rl <- if (t == 2) sprintf("k1_%s%s*w%s1", y, V, V) else sprintf("cL_%s%s*w%s%d", y, V, V, t - 1)
    rd <- if (noD) sprintf("0*d%s%d", V, t - 1) else sprintf("%s_%s%s%s*d%s%d", if (restrict) "kL" else "kD", y, V, vapply(V, function(x) sf("kD", x), ""), V, t - 1)
    if (lagA && y == "B" && t > 2) rd <- c(rd, sprintf("h_%s%s*w%s%d", y, V, V, t - 2), sprintf("h_%s%s*d%s%d", y, V, V, t - 2))
    if (same && y == "B") rd <- c(rd, sprintf("sm_B%s*w%s%d", c("L", "C"), c("L", "C"), t))
    s <- c(s, paste0("w", y, t, " ~ ", paste(c(rl, rd), collapse = " + ")))
  }
  for (q in combn(V, 2, simplify = FALSE)) {
    s <- c(s, sprintf("w%s1 ~~ w%s1", q[1], q[2]))
    for (t in 1:4) s <- c(s, sprintf("d%s%d ~~ rd%s%s*d%s%d", q[1], t, q[1], q[2], q[2], t))
    for (t in 2:4) if (!(same && q[1] == "B")) s <- c(s, sprintf("w%s%d ~~ rw%s%s*w%s%d", q[1], t, q[1], q[2], q[2], t))
  }
  if (armcov != "none") for (x in V) { s <- c(s, sprintf("RI%s ~ armS + armO", x))
    if (armcov == "RIw") s <- c(s, sprintf("w%s%d ~ armS + armO", x, 2:4)) }
  if (!byT && is.null(ft) && !lagA) { K <- if (restrict) "kL" else "kD"; o <- V[1]
    for (y in V) for (x in V) s <- c(s, if (noD) sprintf("tot_%s%s := kL_%s%s", y, x, y, x) else
      sprintf("tot_%s%s := kL_%s%s + %s", y, x, y, x, paste(sprintf("%s_%s%s*a_%s%s", K, y, V, V, x), collapse = " + ")))
    if (all(c("L", "C") %in% V)) s <- c(s, sprintf("dT := tot_%sL - tot_%sC", o, o), sprintf("dLO := tot_%sL - tot_L%s", o, o),
                                        sprintf("dCO := tot_%sC - tot_C%s", o, o), "dLC := tot_LC - tot_CL")
  }
  if (same) for (x in c("L", "C")) s <- c(s, sprintf("T1in_%s := kD_B%s + sm_B%s", x, x, x))
  paste(unique(s), collapse = "\n")
}
fit_dp <- function(syn, data, est = "ML", start = "default") suppressWarnings(sem(syn, data = data, missing = "fiml", estimator = est,
  auto.cov.lv.x = FALSE, auto.cov.y = FALSE, control = CTL, start = start))
admissible <- function(f) {
  if (!lavInspect(f, "converged")) return("did not converge")
  psi <- lavInspect(f, "est")$psi; psi <- (psi + t(psi)) / 2
  keep <- diag(psi) > 1e-8 & !grepl("^F", rownames(psi)) & !grepl("^arm", rownames(psi)); Sx <- psi[keep, keep]
  neg <- rownames(psi)[diag(psi) < -1e-6 & !grepl("^F", rownames(psi))]
  ev <- min(eigen(Sx, only.values = TRUE)$values); R <- suppressWarnings(cov2cor(Sx)); big <- any(abs(R[row(R) != col(R)]) > 1.0001)
  w <- c(if (length(neg)) paste("negative variance:", paste(neg, collapse = ", ")), if (ev < -1e-6) "latent covariance matrix not positive definite", if (big) "correlation beyond 1")
  if (length(w)) paste(w, collapse = "; ") else "admissible"
}

## The four-occasion RI-CLPM (former primary model): pre-speech occasions only, 36 parcels
build_M4 <- function(V = c("B", "L", "C")) { k <- PRE; s <- c()
  for (x in V) { for (o in 1:4) { kk <- k[o]
    s <- c(s, sprintf("F%s%d =~ 1*%s%d_1 + l%s2*%s%d_2 + l%s3*%s%d_3", x, o, x, kk, x, x, kk, x, x, kk), sprintf("%s%d_%d ~ i%s%d*1", x, kk, 1:3, x, 1:3), sprintf("F%s%d ~~ 0*F%s%d", x, o, x, o), sprintf("w%s%d =~ 1*F%s%d", x, o, x, o)) }
    s <- c(s, sprintf("F%s1 ~ 0*1", x), sprintf("F%s%d ~ 1", x, 2:4), paste0("RI", x, " =~ ", paste(sprintf("1*F%s%d", x, 1:4), collapse = " + ")), sprintf("RI%s ~~ RI%s", x, x), sprintf("RI%s ~~ w%s1", x, x), sprintf("w%s%d ~~ w%s%d", x, 1:4, x, 1:4))
    for (p in 1:3) for (q in combn(k, 2, simplify = FALSE)) s <- c(s, sprintf("%s%d_%d ~~ %s%d_%d", x, q[1], p, x, q[2], p)) }
  for (q in combn(V, 2, simplify = FALSE)) s <- c(s, sprintf("RI%s ~~ RI%s", q[1], q[2]), sprintf("w%s%d ~~ w%s%d", q[1], 1:4, q[2], 1:4))
  for (t in 2:4) for (y in V) s <- c(s, paste0("w", y, t, " ~ ", paste(sprintf("k_%s%s*w%s%d", y, V, V, t - 1), collapse = " + ")))
  paste(c(s, "dT := k_BL - k_BC"), collapse = "\n") }

## An RI-CLPM on the adjacent change scores themselves
build_cc <- function(V = c("B", "L", "C")) { EV <- c(2, 4, 6, 8); OD <- c(3, 5, 7); s <- c(); G <- paste0("F", V, 1)
  for (x in V) {
    s <- c(s, meas(x), sprintf("F%s1 ~ 0*1", x), sprintf("F%s1 ~~ F%s1", x, x), sprintf("F%s%d ~ 1*F%s%d", x, 2:8, x, 1:7), sprintf("F%s%d ~~ 0*F%s%d", x, 2:8, x, 2:8), sprintf("F%s%d ~ 0*1", x, 2:8),
           sprintf("D%s%d =~ 1*F%s%d", x, 2:8, x, 2:8), sprintf("D%s%d ~ 1", x, 2:8), sprintf("D%s%d ~~ 0*D%s%d", x, 2:8, x, 2:8), sprintf("d%s%d =~ 1*D%s%d", x, 2:8, x, 2:8),
           paste0("P", x, " =~ ", paste(sprintf("%s*D%s%d", ifelse(2:8 %% 2 == 0, "1", "-1"), x, 2:8), collapse = " + ")), paste0("S", x, " =~ ", paste(sprintf("1*D%s%d", x, OD), collapse = " + ")),
           sprintf("d%s2 ~~ d%s2", x, x), sprintf("d%s%d ~~ uin%s*d%s%d", x, EV[-1], x, x, EV[-1]), sprintf("d%s%d ~~ uac%s*d%s%d", x, OD, x, x, OD), sprintf("F%s1 ~~ d%s2", x, x))
    G <- c(G, paste0(c("P", "S"), x)) }
  s <- c(s, sprintf("%s ~~ %s", setdiff(G, paste0("F", V, 1)), setdiff(G, paste0("F", V, 1))))
  isS <- grepl("^S[BLC]$", G)
  for (i in seq_along(G)[-length(G)]) for (j in (i + 1):length(G)) s <- c(s, sprintf("%s ~~ %s%s", G[i], if (xor(isS[i], isS[j])) "0*" else "", G[j]))
  for (k in 3:8) { lab <- if (k %% 2 == 1) "ia" else "ai"; for (y in V) s <- c(s, paste0("d", y, k, " ~ ", paste(sprintf("%s_%s%s*d%s%d", lab, y, V, V, k - 1), collapse = " + "))) }
  for (q in combn(V, 2, simplify = FALSE)) { s <- c(s, sprintf("d%s2 ~~ d%s2", q[1], q[2]))
    for (k in 3:8) s <- c(s, sprintf("d%s%d ~~ %s%s%s*d%s%d", q[1], k, if (k %% 2 == 0) "rin" else "rac", q[1], q[2], q[2], k)) }
  paste(s, collapse = "\n") }

## ---- 3. Fit every model -------------------------------------------------------
fn <- function(id) file.path("v43_direct_path_fits", paste0(id, ".rds"))
if (!file.exists(fn("A"))) saveRDS(fit_dp(build(), d), fn("A"))
A <- readRDS(fn("A"))
V4 <- c("B", "L", "C", "A")
J <- list(
  A_MLR   = list(s = build(), e = "MLR"),
  restr   = list(s = build(restrict = TRUE)),
  S_BL_r  = list(s = build(slopes = c("B", "L"), restrict = TRUE)),
  noD     = list(s = build(noD = TRUE)),
  ic0     = list(s = build(ic = "none")),
  xfree   = list(s = build(cross0 = FALSE)),
  noP     = list(s = build(Pset = character(0))),
  S_all   = list(s = build(slopes = c("B", "L", "C"))),
  S_B     = list(s = build(slopes = "B")),
  S_BL    = list(s = build(slopes = c("B", "L"))),
  lag     = list(s = build(lagA = TRUE)),
  byT     = list(s = build(byT = TRUE)),
  frFoc   = list(s = build(ft = function(k, y, x) y == "B" && x %in% c("L", "C")), st = TRUE),
  cc      = list(s = build_cc()),
  M4      = list(s = build_M4()),
  armRI   = list(s = build(armcov = "RI")),
  armRIw  = list(s = build(armcov = "RIw")),
  nocart  = list(s = build(), dat = d[!d$cartoon, ]),
  prob    = list(s = build(V = c("B", "L"))),
  cost    = list(s = build(V = c("B", "C"))),
  prob2   = list(s = build(V = c("B", "L"), Pset = "B")),
  cost2   = list(s = build(V = c("B", "C"), Pset = "B")),
  PA      = list(s = build(V = c("A", "L", "C"), Pset = c("A", "L"))),
  PA_arm  = list(s = build(V = c("A", "L", "C"), Pset = c("A", "L"), armcov = "RI")),
  PA_nc   = list(s = build(V = c("A", "L", "C"), Pset = c("A", "L")), dat = d[!d$cartoon, ]),
  A4      = list(s = build(V = V4), st = TRUE),
  same    = list(s = build(same = TRUE))
)
## Every positive-affect variant tried: which constructs have an in-session factor, and the initial condition
PS <- list(all = c("A", "L", "C"), A = "A", AL = c("A", "L"), AC = c("A", "C"), none = character(0))
for (ps in names(PS)) for (ic in c("own", "none")) J[[paste0("PAg_", ps, "_", ic)]] <- list(s = build(V = c("A", "L", "C"), Pset = PS[[ps]], ic = ic))
todo <- names(J)[!file.exists(fn(names(J)))]
invisible(mclapply(todo, function(n) { j <- J[[n]]; f <- try(fit_dp(j$s, if (is.null(j$dat)) d else j$dat, if (is.null(j$e)) "ML" else j$e,
  if (isTRUE(j$st)) A else "default"), silent = TRUE); if (!inherits(f, "try-error")) saveRDS(f, fn(n)) else message(n, " failed: ", f); NULL },
  mc.cores = CORES, mc.preschedule = FALSE))
g <- function(id) readRDS(fn(id))

## ---- 4. Table S23: model comparison ------------------------------------------
std <- function(f, l) { z <- standardizedSolution(f); r <- z[z$op == ":=" & z$lhs == l, ]; if (nrow(r)) c(r$est.std, r$pvalue) else c(NA, NA) }
rows <- list(c("A", "Selected: direct path, in-session change, person in-session factor"),
  c("restr", "Pre-speech level carried only through post-speech (alternating)"), c("S_BL_r", "Alternating with slopes on anxiety and probability (LCM-SR)"),
  c("noD", "No path from in-session change"), c("ic0", "Conventional initial condition"), c("xfree", "All person-factor covariances free"),
  c("noP", "No person in-session factor"), c("S_all", "Linear slopes on all three constructs (LCM-SR)"), c("S_B", "Linear slope on anxiety"),
  c("S_BL", "Linear slopes on anxiety and probability (LCM-SR)"), c("lag", "Adds previous across-session change"), c("byT", "Lagged paths free at each transition"),
  c("cc", "RI-CLPM on adjacent change scores"), c("M4", "Four pre-speech occasions (former primary model)"))
tab <- do.call(rbind, lapply(rows, function(r) { f <- g(r[1]); m <- fitMeasures(f, c("npar", "chisq", "df", "cfi", "rmsea", "srmr", "aic", "bic"))
  if (r[1] == "M4") { z <- standardizedSolution(f); q <- function(x) unlist(z[z$lhs == "wB2" & z$op == "~" & z$rhs == x, c("est.std", "pvalue")]); bl <- q("wL1"); bc <- q("wC1") } else { bl <- std(f, "tot_BL"); bc <- std(f, "tot_BC") }
  data.frame(id = r[1], model = r[2], npar = m[[1]], chisq = m[[2]], df = m[[3]], cfi = m[[4]], rmsea = m[[5]], srmr = m[[6]], aic = m[[7]], bic = m[[8]],
             beta_prob = bl[[1]], p_prob = bl[[2]], beta_cost = bc[[1]], p_cost = bc[[2]], admissible = admissible(f)) }))
write.csv(tab, "csv/v43_direct_path_model_comparison.csv", row.names = FALSE); print(tab[, -2], digits = 4, row.names = FALSE)
lrt <- function(a, b) { x <- lavTestLRT(g(a), g(b)); data.frame(free = a, restricted = b, dchisq = x$`Chisq diff`[2], ddf = x$`Df diff`[2], p = x$`Pr(>Chisq)`[2]) }
L <- do.call(rbind, list(lrt("A", "restr"), lrt("S_BL", "S_BL_r"), lrt("A", "noD"), lrt("A", "ic0"), lrt("byT", "A"), lrt("frFoc", "A"), lrt("lag", "A"), lrt("armRIw", "armRI")))
write.csv(L, "csv/v43_direct_path_nested_tests.csv", row.names = FALSE); print(L, digits = 4, row.names = FALSE)

## ---- 5. Table S24: paths of the selected model -------------------------------
z <- standardizedSolution(A); pe <- parameterEstimates(A); nm <- c(B = "Anxiety", L = "Probability", C = "Cost")
P <- do.call(rbind, lapply(names(nm), function(y) do.call(rbind, lapply(names(nm), function(x) {
  r <- function(rhs) z[z$lhs == paste0("w", y, "2") & z$op == "~" & z$rhs == rhs, ]; a <- r(paste0("w", x, "1")); b <- r(paste0("d", x, "1")); t <- z[z$op == ":=" & z$lhs == paste0("tot_", y, x), ]
  u <- function(l) pe[pe$lhs == l & pe$op == ":=" | (pe$label == l & pe$op == "~"), ][1, ]
  data.frame(to = nm[y], from = nm[x], b_total = u(paste0("tot_", y, x))$est, se_total = u(paste0("tot_", y, x))$se, p_b_total = u(paste0("tot_", y, x))$pvalue,
             beta_total = t$est.std, se_beta_total = t$se, p_total = t$pvalue, beta_level = a$est.std, p_level = a$pvalue, beta_insession = b$est.std, p_insession = b$pvalue) }))))
write.csv(P, "csv/v43_direct_path_selected_paths.csv", row.names = FALSE); print(P, digits = 3, row.names = FALSE)
dd <- pe[pe$op == ":=" & pe$lhs %in% c("dT", "dLO", "dCO", "dLC"), c("lhs", "est", "se", "pvalue")]; dd$wald <- (dd$est / dd$se)^2
write.csv(dd, "csv/v43_direct_path_path_contrasts.csv", row.names = FALSE); print(dd, digits = 4, row.names = FALSE)
wc <- z[z$op == "~~" & grepl("^[wd][BLC][12]$", z$lhs) & grepl("^[wd][BLC][12]$", z$rhs) & z$lhs != z$rhs, c("lhs", "rhs", "est.std", "pvalue")]
write.csv(wc, "csv/v43_direct_path_same_session_correlations.csv", row.names = FALSE); print(wc, digits = 3, row.names = FALSE)
cat("Detectable beta (2.8 x median SE of the nine total paths):", round(2.8 * median(P$se_beta_total), 3), "\n")

## ---- 6. Sensitivity -----------------------------------------------------------
S <- do.call(rbind, lapply(c("A", "A_MLR", "armRI", "armRIw", "nocart", "S_B", "S_BL"), function(id) { f <- g(id); z <- standardizedSolution(f); pp <- parameterEstimates(f)
  o <- c("BL", "BC", "LB", "CB", "LC", "CL"); x <- sapply(o, function(k) z$est.std[z$op == ":=" & z$lhs == paste0("tot_", k)]); y <- sapply(o, function(k) z$pvalue[z$op == ":=" & z$lhs == paste0("tot_", k)])
  data.frame(id = id, t(setNames(c(x, y), c(paste0("b_", o), paste0("p_", o)))), diff_p = pp$pvalue[pp$lhs == "dT"], adm = admissible(f)) }))
write.csv(S, "csv/v43_direct_path_sensitivity.csv", row.names = FALSE); print(S, digits = 3, row.names = FALSE)
one <- function(id, y, x) { f <- g(id); z <- standardizedSolution(f); r <- z[z$op == ":=" & z$lhs == paste0("tot_", y, x), ]; data.frame(id = id, path = paste0(x, "->", y), beta = r$est.std, p = r$pvalue, adm = admissible(f)) }
O <- rbind(one("prob", "B", "L"), one("cost", "B", "C"), one("prob2", "B", "L"), one("cost2", "B", "C"), one("PA", "A", "L"), one("PA", "A", "C"), one("PA", "L", "A"), one("PA", "C", "A"), one("PA_arm", "A", "L"), one("PA_arm", "A", "C"), one("PA_nc", "A", "L"), one("PA_nc", "A", "C"), one("A4", "B", "L"), one("A4", "B", "C"))
write.csv(O, "csv/v43_direct_path_other_models.csv", row.names = FALSE); print(O, digits = 3, row.names = FALSE)
sm <- parameterEstimates(g("same")); T1 <- sm[(sm$lhs %in% c("T1in_L", "T1in_C") & sm$op == ":=") | (sm$label %in% c("kD_BL", "kD_BC", "sm_BL", "sm_BC") & sm$lhs == "wB2"), c("lhs", "rhs", "label", "est", "se", "pvalue")]
write.csv(T1, "csv/v43_direct_path_table1_timing.csv", row.names = FALSE); print(T1, digits = 3, row.names = FALSE)
PG <- do.call(rbind, lapply(grep("^PAg_", names(J), value = TRUE), function(id) { f <- g(id); z <- standardizedSolution(f); k <- function(l) z[z$op == ":=" & z$lhs == l, ]
  data.frame(id = id, beta_prob = k("tot_AL")$est.std, p_prob = k("tot_AL")$pvalue, beta_cost = k("tot_AC")$est.std, p_cost = k("tot_AC")$pvalue, bic = fitMeasures(f, "bic"), adm = admissible(f)) }))
write.csv(PG, "csv/v43_direct_path_positive_affect_specs.csv", row.names = FALSE); print(PG, digits = 3, row.names = FALSE)
pa <- parameterEstimates(g("PA")); print(pa[pa$op == ":=" & pa$lhs %in% c("dT"), c("lhs", "est", "se", "pvalue")], digits = 3)
print(round(fitMeasures(g("PA"), c("chisq", "df", "cfi", "tli", "rmsea", "srmr")), 3))
print(round(fitMeasures(A, c("chisq", "df", "cfi", "tli", "rmsea", "srmr", "aic", "bic")), 3))
ff <- parameterEstimates(g("frFoc")); print(ff[grepl("^k[LD]_B[LC]_", ff$label) & ff$op == "~" & !duplicated(ff$label), c("label", "est", "se", "pvalue")], digits = 3, row.names = FALSE)

## ---- 7. Main-text Figure 2 ------------------------------------------------------
## A: model structure. B and C: lagged paths (standardized, first transition) with the same-assessment
## correlations of each column: pre-speech or in-session change at Session 1, and residual at the next pre-speech.
draw_fig2 <- function(A, P, file) {
  FH <- 3.40
  png(file, width = 6.5, height = FH, units = "in", res = 320); on.exit(dev.off())
  par(mar = c(0, 0, 0, 0), family = "Helvetica"); plot.new(); plot.window(xlim = c(0, 6.5), ylim = c(0, FH), xaxs = "i", yaxs = "i", asp = 1)
  INK <- "#111111"; GR <- "#a8a8a8"; th <- seq(0, 2 * pi, length.out = 120); z <- standardizedSolution(A); up <- FH - 3.30
  head <- function(x0, y0, x1, y1, col, s = .075) { u <- c(x1 - x0, y1 - y0); u <- u / sqrt(sum(u^2)); n <- c(-u[2], u[1])
    polygon(c(x1, x1 - s * u[1] + .42 * s * n[1], x1 - s * u[1] - .42 * s * n[1]), c(y1, y1 - s * u[2] + .42 * s * n[2], y1 - s * u[2] - .42 * s * n[2]), col = col, border = NA) }
  arrow <- function(x0, y0, x1, y1, col = INK, lwd = 1.3) { u <- c(x1 - x0, y1 - y0); u <- u / sqrt(sum(u^2)); segments(x0, y0, x1 - .05 * u[1], y1 - .05 * u[2], col = col, lwd = lwd); head(x0, y0, x1, y1, col) }
  dbl <- function(x0, y0, x1, y1, col = INK, lwd = .9) { u <- c(x1 - x0, y1 - y0); u <- u / sqrt(sum(u^2)); segments(x0 + .04 * u[1], y0 + .04 * u[2], x1 - .04 * u[1], y1 - .04 * u[2], col = col, lwd = lwd); head(x0, y0, x1, y1, col, .06); head(x1, y1, x0, y0, col, .06) }
  arc <- function(p0, cc, p1, col = INK, lwd = .9) { t <- seq(0, 1, length.out = 60); x <- (1 - t)^2 * p0[1] + 2 * t * (1 - t) * cc[1] + t^2 * p1[1]; y <- (1 - t)^2 * p0[2] + 2 * t * (1 - t) * cc[2] + t^2 * p1[2]
    lines(x[4:57], y[4:57], col = col, lwd = lwd); head(x[55], y[55], p1[1], p1[2], col, .06); head(x[6], y[6], p0[1], p0[2], col, .06); c(x[17], y[17]) }
  aO <- .37; bO <- .135
  oval <- function(x, y, t, a = aO, b = bO) { polygon(x + a * cos(th), y + b * sin(th), col = "white", border = INK, lwd = 1.2); text(x, y, t, cex = .58) }
  edge <- function(x, y, tx, ty, a = aO, b = bO) { dx <- tx - x; dy <- ty - y; k <- 1 / sqrt((dx / a)^2 + (dy / b)^2); c(x + k * dx, y + k * dy) }
  star <- function(p) if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
  lab <- function(b, p) paste0(ifelse(round(b, 2) < 0, "−", ""), sub("^0", "", sprintf("%.2f", abs(b))), star(p))
  tag <- function(x, y, s, sg, cex = .57) { f <- if (sg) 2 else 1; w <- strwidth(s, cex = cex, font = f); h <- strheight("0", cex = cex, font = f)
    rect(x - w / 2 - .015, y - h / 2 - .017, x + w / 2 + .015, y + h / 2 + .017, col = "white", border = NA); text(x, y, s, cex = cex, col = if (sg) INK else "#8a8a8a", font = f) }
  cr <- function(a, b) { r <- z[z$op == "~~" & ((z$lhs == a & z$rhs == b) | (z$lhs == b & z$rhs == a)), ]; c(r$est.std[1], r$pvalue[1]) }
  ## A: structure across the eight assessments
  text(0.02, 3.21 + up, "A. Model structure, for each construct", adj = c(0, .5), font = 2, cex = .72)
  yb <- 2.71 + up; xp <- c(.42, 2.03, 3.64, 5.25); dx <- .66; bw <- .25; bh <- .115; yd <- 2.31 + up
  for (s in 1:4) { text(xp[s] + dx / 2, 3.03 + up, paste("Session", s), cex = .6, col = "#333333")
    for (o in 0:1) { x <- xp[s] + o * dx; rect(x - bw, yb - bh, x + bw, yb + bh, col = "white", border = INK, lwd = 1.1); text(x, yb, c("Pre", "Post")[o + 1], cex = .6) }
    xd <- xp[s] + dx / 2; polygon(xd + .135 * cos(th), yd + .10 * sin(th), col = "white", border = INK, lwd = 1); text(xd, yd, "Δ", cex = .62)
    segments(xp[s] + dx, yb - bh, xd + .06, yd + .09, col = GR, lwd = 1); arrow(xp[s] + .03, yb - bh, xd - .07, yd + .085, col = GR, lwd = 1)
    if (s < 4) { arrow(xd + .135, yd + .005, xp[s + 1] - .05, yb - bh - .005, col = INK, lwd = 1.3)
      tt <- seq(0, pi, length.out = 50); cx <- (xp[s] + xp[s + 1]) / 2; rx <- (xp[s + 1] - xp[s]) / 2 - .05; lines(cx - rx * cos(tt), yb + bh + .03 + .105 * sin(tt), col = INK, lwd = 1.5); head(cx + rx, yb + bh + .075, cx + rx, yb + bh + .004, INK, .07) } }
  text(1.225, 2.125 + up, "Δ = in-session change", cex = .56, col = "#333333"); text(3.6, 2.125 + up, "Upper arcs: pre-speech level carried directly to the next session", cex = .56, col = "#333333")
  ## B and C: lagged paths and same-assessment correlations
  V <- c("Anxiety", "Probability", "Cost"); K <- c("B", "L", "C"); yy <- c(1.43, .86, .29)
  panel <- function(xl, xr, bcol, pcol, ttl, hl, lv) {
    text(xl - .56, 1.93, ttl, adj = c(0, .5), font = 2, cex = .72); text(xl, 1.71, hl, cex = .56, col = "#333333"); text(xr, 1.71, "Next pre-speech", cex = .56, col = "#333333")
    ord <- order(P[[pcol]] < .05); tg <- list()
    for (i in ord) { y0 <- yy[match(P$from[i], V)]; y1 <- yy[match(P$to[i], V)]; a <- edge(xl, y0, xr, y1); b <- edge(xr, y1, xl, y0); sg <- P[[pcol]][i] < .05
      arrow(a[1], a[2], b[1], b[2], col = if (sg) INK else GR, lwd = if (sg) .8 + 2.8 * abs(P[[bcol]][i]) else .75)
      f <- if (y0 == y1) .5 else if (abs(y0 - y1) > .9) .13 else .30
      tg[[length(tg) + 1]] <- list(a[1] + f * (b[1] - a[1]), a[2] + f * (b[2] - a[2]), lab(P[[bcol]][i], P[[pcol]][i]), sg) }
    for (cl in list(list(x = xl, s = -1, f = function(k) paste0(lv, k, "1")), list(x = xr, s = 1, f = function(k) paste0("w", k, "2")))) {
      for (j in 1:2) { e <- cr(cl$f(K[j]), cl$f(K[j + 1])); dbl(cl$x, yy[j] - bO, cl$x, yy[j + 1] + bO, if (e[2] < .05) INK else GR); tg[[length(tg) + 1]] <- list(cl$x, (yy[j] + yy[j + 1]) / 2, lab(e[1], e[2]), e[2] < .05) }
      e <- cr(cl$f("B"), cl$f("C")); p0 <- edge(cl$x, yy[1], cl$x + cl$s * .55, yy[2]); p1 <- edge(cl$x, yy[3], cl$x + cl$s * .55, yy[2])
      m <- arc(p0, c(cl$x + cl$s * .80, yy[2]), p1, if (e[2] < .05) INK else GR); tg[[length(tg) + 1]] <- list(m[1], m[2], lab(e[1], e[2]), e[2] < .05) }
    for (l in tg) tag(l[[1]], l[[2]], l[[3]], l[[4]])
    for (k in 1:3) { oval(xl, yy[k], V[k]); oval(xr, yy[k], V[k]) } }
  panel(.60, 2.62, "beta_total", "p_total", "B. Pre-speech level to next session", "Pre-speech, t", "w")
  panel(3.87, 5.89, "beta_insession", "p_insession", "C. In-session change to next session", "In-session change, t", "d")
  segments(3.25, .08, 3.25, 2.03, col = "#c9c9c9", lwd = .8); segments(.02, 2.06, 6.48, 2.06, col = "#c9c9c9", lwd = .8)
}
draw_fig2(A, P, "figures/figure2_direct_path_riclpm.png")
writeLines(capture.output(sessionInfo()), "sessionInfo_v43_direct_path.txt")
