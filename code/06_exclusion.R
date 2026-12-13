# =============================================================================
# 06_exclusion.R
# The exclusion restriction cannot be tested directly. Two pieces of evidence:
#   (a) Placebo ("false experiment", Table 2 col. 4): future rainfall growth
#       must not predict growth today.
#   (b) Sensitivity: how strongly would rainfall have to affect conflict
#       DIRECTLY (not through growth) to change the result?
#       If true model is  conflict = gamma*growth + delta*dR_{t-1} + e,
#       then plim(gamma_IV) = gamma + delta / pi  (pi = first stage).
#       We subtract an assumed delta * dR_{t-1} from the outcome and re-estimate
#       (Conley, Hansen & Rossi 2012, "plausibly exogenous", point-mass version).
# =============================================================================

Z <- c("GPCP_g", "GPCP_g_l"); X <- c("gdp_g", "gdp_g_l")
ff <- function(lhs, rhs) as.formula(paste(lhs, "~", paste(rhs, collapse = "+"), "+", FE_TR))

# (a) Placebo
m_pl <- lm(ff("gdp_g", c(Z, "GPCP_g_fl")), data = d)
pl   <- coefs(m_pl, c(Z, "GPCP_g_fl"))
cat("\n=== Placebo: future rainfall growth in the first stage ===\n"); print(pl, digits = 3)

# (b) Sensitivity to a direct effect of lagged rainfall growth on conflict
deltas <- round(seq(-0.15, 0.05, by = 0.005), 3)
sens <- t(sapply(deltas, function(dl) {
  d$.y <- d$any_prio - dl * d$GPCP_g_l
  m <- AER::ivreg(as.formula(paste(".y ~", paste(X, collapse = "+"), "+", FE_TR, "|",
                                   paste(Z, collapse = "+"), "+", FE_TR)), data = d)
  r <- coefs(m, X)
  c(delta = dl, b = r$b[2], lo = r$b[2] - 1.96 * r$se[2], hi = r$b[2] + 1.96 * r$se[2])
}))
sens <- as.data.frame(sens)
cat("\n=== Sensitivity of gamma_{t-1} to a direct rainfall effect delta ===\n")
print(round(sens[sens$delta %in% c(-0.12, -0.1, -0.05, -0.03, -0.02, -0.01, 0, 0.02, 0.05), ], 3))

# delta < 0 means: more rain lowers conflict DIRECTLY (e.g. fighting is harder
# in the rainy season). This is the threat that would inflate the IV estimate.
# Closest-to-zero negative delta at which the 95% CI of gamma_{t-1} includes 0:
crit <- max(sens$delta[sens$hi >= 0 & sens$delta <= 0])
# delta at which the point estimate itself becomes 0
crit0 <- sens$delta[which.min(abs(sens$b))]
cat(sprintf("95%% CI of gamma_{t-1} includes 0 once delta <= %.3f\n", crit))
cat(sprintf("Point estimate is ~0 at delta = %.3f (= reduced-form coefficient)\n", crit0))

write.csv(sens, "output/tables/tab_exclusion_sensitivity.csv", row.names = FALSE)

pdf("output/figures/fig_exclusion_sensitivity.pdf", width = 7, height = 4.2)
par(mar = c(5, 5, 2, 1))
plot(sens$delta, sens$b, type = "l", lwd = 2, ylim = range(c(sens$lo, sens$hi)),
     xlab = expression("Assumed direct effect of rainfall growth"[t-1]*" on conflict ("*delta*")"),
     ylab = expression("IV estimate of "*gamma[t-1]))
polygon(c(sens$delta, rev(sens$delta)), c(sens$lo, rev(sens$hi)),
        col = adjustcolor("grey60", .35), border = NA)
lines(sens$delta, sens$b, lwd = 2)
abline(h = 0, lty = 2); abline(v = 0, lty = 3, col = "grey40")
dev.off()

saveRDS(list(placebo = pl, sens = sens, crit = crit, crit0 = crit0),
        "output/exclusion_results.rds")
