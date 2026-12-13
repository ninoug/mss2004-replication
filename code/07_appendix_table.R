# =============================================================================
# 07_appendix_table.R
# Collects the results that are reported in the text but not in Tables 1-2
# (placebo test, weak-IV diagnostics, sensitivity, Ciccone reduced form)
# into one table for Appendix A (Table A1).
# =============================================================================

W <- readRDS("output/weak_iv_results.rds")
C <- readRDS("output/ciccone_results.rds")
E <- readRDS("output/exclusion_results.rds")

pl <- E$placebo
rows <- rbind(
  c("\\multicolumn{3}{l}{\\textit{Panel A: Placebo (first stage incl.\\ future rainfall growth)}} \\\\[-1.2ex] & &", "", ""),
  c("Rainfall growth, $t+1$", paste0(fmt(pl$b[3], 4), " (", fmt(pl$se[3]), ")"), fmt(pl$p[3])),
  c("\\multicolumn{3}{l}{\\textit{Panel B: Weak-instrument diagnostics (benchmark)}} \\\\[-1.2ex] & &", "", ""),
  c("First-stage $F$: growth$_t$ / growth$_{t-1}$", paste(fmt(W$F_x1["F"],2), "/", fmt(W$F_x2["F"],2)), ""),
  c("Sanderson--Windmeijer $F$: growth$_t$ / growth$_{t-1}$", paste(fmt(W$SW[1],2), "/", fmt(W$SW[2],2)), ""),
  c("Anderson--Rubin test, $H_0\\!: \\gamma_0=\\gamma_1=0$", paste0("$F$ = ", fmt(W$AR["F"],2)), fmt(W$AR["p"])),
  c("\\multicolumn{3}{l}{\\textit{Panel C: Sensitivity to a direct effect $\\delta$ of $\\Delta R_{i,t-1}$}} \\\\[-1.2ex] & &", "", ""),
  c("$\\delta$ at which 95\\% CI of $\\gamma_1$ includes 0", fmt(E$crit, 3), ""),
  c("$\\delta$ at which $\\hat\\gamma_1 = 0$", fmt(E$crit0, 3), ""),
  c("\\multicolumn{3}{l}{\\textit{Panel D: Reduced form in log rainfall levels (Ciccone)}} \\\\[-1.2ex] & &", "", ""),
  c("$\\log R_t$",     paste0(fmt(C$rfL$b[1]), " (", fmt(C$rfL$se[1]), ")"), fmt(C$rfL$p[1])),
  c("$\\log R_{t-1}$", paste0(fmt(C$rfL$b[2]), " (", fmt(C$rfL$se[2]), ")"), fmt(C$rfL$p[2])),
  c("$\\log R_{t-2}$", paste0(fmt(C$rfL$b[3]), " (", fmt(C$rfL$se[3]), ")"), fmt(C$rfL$p[3])),
  c("Test $\\beta_1+\\beta_2=0$", paste0(fmt(C$sum_test["est"]), " (", fmt(C$sum_test["se"]), ")"), fmt(C$sum_test["p"])),
  c("Hansen $J$ (IV with levels)", fmt(C$J, 2), fmt(C$J_p))
)
lines <- c("\\begin{tabular}{lcc}", "\\toprule",
           " & Estimate (SE) / statistic & $p$-value \\\\", "\\midrule")
for (i in seq_len(nrow(rows))) {
  if (grepl("multicolumn", rows[i, 1])) {
    lines <- c(lines, sub(" \\\\\\\\\\[-1.2ex\\] & &$", " \\\\\\\\", rows[i, 1]))
  } else {
    lines <- c(lines, paste0(paste(rows[i, ], collapse = " & "), " \\\\"))
  }
}
lines <- c(lines, "\\bottomrule", "\\end{tabular}")
writeLines(lines, "output/tables/tab_appendix_A1.tex")
