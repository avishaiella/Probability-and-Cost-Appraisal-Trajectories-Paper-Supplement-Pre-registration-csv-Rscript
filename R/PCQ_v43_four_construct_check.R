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
## Run after PCQ_v43_direct_path_model.R, from the project folder (the one that
## holds R/ and data/):
##     Rscript R/PCQ_v43_four_construct_check.R
## Uses up to PCQ_CORES cores (default 8). Writes csv/v43_four_construct_specs.csv and,
## for the checks on the cost path to positive affect, csv/v43_cost_positive_affect_checks.csv.
## =============================================================================
if (!file.exists("v43_direct_path_fits/A.rds")) stop("Run PCQ_v43_direct_path_model.R first: its selected model supplies the start values.")
ex <- parse(if (file.exists("R/PCQ_v43_direct_path_model.R")) "R/PCQ_v43_direct_path_model.R" else "PCQ_v43_direct_path_model.R")
stop_at <- which(vapply(ex, function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name("fn")), TRUE))[1]
invisible(capture.output(for (i in seq_len(stop_at - 1)) eval(ex[[i]], envir = globalenv())))

build4 <- function(Pset = c("B", "L", "C"), icA = TRUE, aA = TRUE) {
  V3 <- c("B", "L", "C"); s0 <- build(V = V3, Pset = Pset); ks <- PRE; s <- c()
  for (k in ks) s <- c(s, sprintf("FA%d =~ 1*A%d_1 + lA2*A%d_2 + lA3*A%d_3", k, k, k, k), sprintf("A%d_%d ~ iA%d*1", k, 1:3, 1:3), sprintf("FA%d ~~ 0*FA%d", k, k))
  for (p in 1:3) s <- c(s, paste0("MA", p, " =~ ", paste(sprintf("1*A%d_%d", ks, p), collapse = " + ")), sprintf("MA%d ~~ MA%d", p, p))
  s <- c(s, "FA1 ~ 0*1", sprintf("FA%d ~ 1", ks[-1]), paste0("RIA =~ ", paste(sprintf("1*FA%d", ks), collapse = " + ")), "RIA ~~ RIA")
  s <- c(s, sprintf("wA%d =~ 1*FA%d", 1:4, ks), "wA1 ~~ wA1", sprintf("wA%d ~~ uwA*wA%d", 2:4, 2:4))
  if (icA) s <- c(s, "RIA ~~ wA1")
  for (x in V3) s <- c(s, sprintf("RIA ~~ RI%s", x), sprintf("wA1 ~~ w%s1", x), sprintf("wA%d ~~ rwA%s*w%s%d", 2:4, x, x, 2:4))
  for (x in Pset) s <- c(s, sprintf("RIA ~~ 0*P%s", x))
  for (t in 1:4) for (y in V3) s <- c(s, if (aA) sprintf("d%s%d ~ a_%sA*wA%d", y, t, y, t) else sprintf("d%s%d ~ 0*wA%d", y, t, t))
  for (t in 2:4) { for (y in V3) s <- c(s, sprintf("w%s%d ~ kL_%sA*wA%d", y, t, y, t - 1))
    s <- c(s, paste0("wA", t, " ~ ", paste(c(sprintf("kL_AA*wA%d", t - 1), sprintf("kL_A%s*w%s%d", V3, V3, t - 1), sprintf("kD_A%s*d%s%d", V3, V3, t - 1)), collapse = " + "))) }
  viaA <- function(y) if (aA) paste0(" + ", paste(sprintf("kD_%s%s*a_%sA", y, V3, V3), collapse = " + ")) else ""
  for (y in V3) s <- c(s, sprintf("tot_%sA := kL_%sA%s", y, y, viaA(y)))
  for (x in V3) s <- c(s, sprintf("tot_A%s := kL_A%s + %s", x, x, paste(sprintf("kD_A%s*a_%s%s", V3, V3, x), collapse = " + ")))
  s <- c(s, sprintf("tot_AA := kL_AA%s", viaA("A")), "dALC := tot_AL - tot_AC")
  paste(c(s0, s), collapse = "\n")
}

SPEC <- expand.grid(P = c("BLC", "BL"), ic = c("own", "none"), a = c("free", "zero"), stringsAsFactors = FALSE)
SPEC$id <- with(SPEC, paste("H", P, ic, a, sep = "_"))
A0 <- readRDS("v43_direct_path_fits/A.rds"); fp <- function(i) file.path("v43_direct_path_fits", paste0(i, ".rds"))
invisible(mclapply(SPEC$id[!file.exists(fp(SPEC$id))], function(i) { r <- SPEC[SPEC$id == i, ]
  syn <- build4(strsplit(r$P, "")[[1]], r$ic == "own", r$a == "free"); f <- try(fit_dp(syn, d, "ML", A0), silent = TRUE)
  if (inherits(f, "try-error") || !lavInspect(f, "converged")) f <- try(fit_dp(syn, d, "ML", "default"), silent = TRUE)
  if (!inherits(f, "try-error")) saveRDS(f, fp(i)) else message(i, " failed"); NULL }, mc.cores = CORES, mc.preschedule = FALSE))

P <- c(anx_from_prob = "tot_BL", anx_from_cost = "tot_BC", anx_from_pa = "tot_BA", pa_from_prob = "tot_AL", pa_from_cost = "tot_AC", pa_from_anx = "tot_AB", prob_from_pa = "tot_LA", cost_from_pa = "tot_CA")
R <- do.call(rbind, lapply(SPEC$id, function(i) { f <- readRDS(fp(i)); z <- standardizedSolution(f); pe <- parameterEstimates(f)
  o <- data.frame(id = i, in_session_factors = SPEC$P[SPEC$id == i], pa_initial_condition = SPEC$ic[SPEC$id == i], pa_to_in_session = SPEC$a[SPEC$id == i], admissible = admissible(f), bic = BIC(f))
  fm <- fitMeasures(f, c("chisq", "df", "cfi", "tli", "rmsea", "srmr")); for (m in names(fm)) o[[m]] <- as.numeric(fm[m])
  for (n in names(P)) { w <- z[z$op == ":=" & z$lhs == P[[n]], ]; o[[paste0("beta_", n)]] <- w$est.std; o[[paste0("p_", n)]] <- w$pvalue }
  o$p_pa_prob_vs_cost <- pe$pvalue[pe$op == ":=" & pe$lhs == "dALC"]; o }))
write.csv(R, "csv/v43_four_construct_specs.csv", row.names = FALSE)
print(R[, c("id", "admissible", "chisq", "df", "cfi", "beta_anx_from_prob", "beta_anx_from_cost", "beta_pa_from_prob", "beta_pa_from_cost")], digits = 3, row.names = FALSE)

## ---- Checks on the cost path to positive affect (Section S19) -----------------
m4 <- function(V) sub("\ndT := k_BL - k_BC$", "", build_M4(V))
PAs <- build(V = c("A", "L", "C"), Pset = c("A", "L"))
tr <- build(V = c("A", "L", "C"), Pset = c("A", "L"), ft = function(k, y, x) y == "A" && x %in% c("L", "C"))
for (t in 2:4) tr <- paste0(tr, "\n", sprintf("tot_AC_%d := kL_AC_%d + kD_AA*a_AC + kD_AL_%d*a_LC + kD_AC_%d*a_CC", t, t, t, t))
K <- list(cost_alone_four = list(s = m4(c("A", "C"))), prob_alone_four = list(s = m4(c("A", "L"))),
          cost_alone_eight = list(s = build(V = c("A", "C"))), cost_alone_eight_PAfactor = list(s = build(V = c("A", "C"), Pset = "A")),
          prob_alone_eight = list(s = build(V = c("A", "L"))), prob_alone_eight_PAfactor = list(s = build(V = c("A", "L"), Pset = "A")),
          robust_se = list(s = PAs, e = "MLR"), by_transition = list(s = tr),
          without_exposure_only = list(s = PAs, dat = d[d$arm != "Exposure Only", ]),
          without_self_imagery = list(s = PAs, dat = d[d$arm != "Self-Talk", ]),
          without_other_imagery = list(s = PAs, dat = d[d$arm != "Imagined Supportive Other", ]))
fk <- function(n) file.path("v43_direct_path_fits", paste0("K_", n, ".rds"))
invisible(mclapply(names(K)[!file.exists(fk(names(K)))], function(n) { j <- K[[n]]
  f <- try(fit_dp(j$s, if (is.null(j$dat)) d else j$dat, if (is.null(j$e)) "ML" else j$e), silent = TRUE)
  if (!inherits(f, "try-error")) saveRDS(f, fk(n)) else message(n, " failed"); NULL }, mc.cores = CORES, mc.preschedule = FALSE))
tp <- function(f, x) { z <- standardizedSolution(f); r <- z[z$op == ":=" & z$lhs == paste0("tot_A", x), ]
  if (!nrow(r)) r <- z[z$op == "~" & z$lhs == "wA2" & z$rhs == paste0("w", x, "1"), ]; if (nrow(r)) c(r$est.std[1], r$pvalue[1]) else c(NA, NA) }
C <- do.call(rbind, lapply(setdiff(names(K), "by_transition"), function(n) { f <- readRDS(fk(n)); ok <- lavInspect(f, "converged")
  a <- if (ok) tp(f, "C") else c(NA, NA); b <- if (ok) tp(f, "L") else c(NA, NA)
  data.frame(check = n, status = if (ok) admissible(f) else "did not converge", scale = "standardized", cost = a[1], p_cost = a[2], probability = b[1], p_probability = b[2]) }))
pe <- parameterEstimates(readRDS(fk("by_transition"))); pe <- pe[pe$op == ":=" & grepl("^tot_AC_", pe$lhs), ]
C <- rbind(C, data.frame(check = paste0("cost_path_transition_", pe$lhs), status = admissible(readRDS(fk("by_transition"))), scale = "unstandardized", cost = pe$est, p_cost = pe$pvalue, probability = NA, p_probability = NA))
write.csv(C, "csv/v43_cost_positive_affect_checks.csv", row.names = FALSE)
print(C, digits = 3, row.names = FALSE)
