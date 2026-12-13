# =============================================================================
# 05_ciccone.R
# Ciccone (2011) critique: rainfall is mean-reverting, so rainfall GROWTH
#   dR_{t-1} ~ log R_{t-1} - log R_{t-2}
# mixes a shock in t-1 with the level in t-2. Re-estimate with log LEVELS.
#   (a) reduced form: conflict on log R_t, log R_{t-1}, log R_{t-2}
#       + test b_{t-1} + b_{t-2} = 0 (if not rejected, growth form is fine;
#         Miguel & Satyanath 2011)
#   (b) first stage with levels + F
#   (c) IV-2SLS and LIML with levels as instruments (overidentified: 3 IV, 2 endog)
#   (d) extension table + coefficient plot
# =============================================================================

X   <- c("gdp_g", "gdp_g_l")
ZL  <- c("lR", "lR_l", "lR_l2")                  # log rainfall levels t, t-1, t-2
ff  <- function(lhs, rhs) as.formula(paste(lhs, "~", paste(rhs, collapse = "+"), "+", FE_TR))
fiv <- function(lhs, z) as.formula(paste(lhs, "~", paste(X, collapse = "+"), "+", FE_TR,
                                         "|", paste(z, collapse = "+"), "+", FE_TR))

# (a) Reduced form in levels
m_rfL <- lm(ff("any_prio", ZL), data = d)
rfL   <- coefs(m_rfL, ZL)
sum_test <- lincom(m_rfL, c("lR_l", "lR_l2"), c(1, 1))

# (b) First stage with levels
m_fsL <- lm(ff("gdp_g", ZL), data = d)
F_fsL <- waldF(m_fsL, ZL)
SW_L  <- sw_F(X, ZL)

# (c) IV with levels
m_ivL  <- AER::ivreg(fiv("any_prio", ZL), data = d)
ivL    <- coefs(m_ivL, X)
liL    <- liml("any_prio", X, ZL)
AR_L   <- waldF(m_rfL, ZL)

# Over-identification (Hansen J, cluster-robust): regress 2SLS residual on Z
uL <- resid(m_ivL)
d$.u <- uL
m_j  <- lm(ff(".u", ZL), data = d)
J    <- waldF(m_j, ZL)["F"] * length(ZL)     # chi2 form
J_p  <- pchisq(J, df = length(ZL) - length(X), lower.tail = FALSE)
d$.u <- NULL

cat("\n=== Ciccone: reduced form with log rainfall levels ===\n"); print(rfL, digits = 3)
cat(sprintf("Test b(t-1) + b(t-2) = 0: sum = %.3f (SE %.3f), p = %.3f\n",
            sum_test["est"], sum_test["se"], sum_test["p"]))
cat(sprintf("First-stage F with levels (clustered): %.2f\n", F_fsL["F"]))
cat("\n=== IV-2SLS with levels as instruments ===\n"); print(ivL, digits = 3)
cat("\n=== LIML with levels ===\n"); print(liL, digits = 3)
cat(sprintf("Hansen J = %.2f, p = %.3f\n", J, J_p))

# ---- (d) Extension table: benchmark vs. Ciccone specification ---------------
B  <- readRDS("output/benchmark_results.rds")
W  <- readRDS("output/weak_iv_results.rds")
c2 <- function(r, i) paste0(fmt(r$b[i]), stars(r$p[i]))
s2 <- function(r, i) paste0("(", fmt(r$se[i]), ")")

rows <- rbind(
  c("Growth$_t$",      c2(B$iv,1), c2(W$liml,1), c2(ivL,1), c2(liL,1)),
  c("",                s2(B$iv,1), s2(W$liml,1), s2(ivL,1), s2(liL,1)),
  c("Growth$_{t-1}$",  c2(B$iv,2), c2(W$liml,2), c2(ivL,2), c2(liL,2)),
  c("",                s2(B$iv,2), s2(W$liml,2), s2(ivL,2), s2(liL,2)),
  c("Instruments", "$\\Delta R_t,\\Delta R_{t-1}$", "$\\Delta R_t,\\Delta R_{t-1}$",
    "$\\log R_{t},\\log R_{t-1},\\log R_{t-2}$", "$\\log R_{t},\\log R_{t-1},\\log R_{t-2}$"),
  c("First-stage F (growth$_t$)", fmt(W$F_x1["F"],2), fmt(W$F_x1["F"],2),
    fmt(F_fsL["F"],2), fmt(F_fsL["F"],2)),
  c("SW F (growth$_t$ / growth$_{t-1}$)",
    paste(fmt(W$SW[1],2), "/", fmt(W$SW[2],2)), paste(fmt(W$SW[1],2), "/", fmt(W$SW[2],2)),
    paste(fmt(SW_L[1],2), "/", fmt(SW_L[2],2)), paste(fmt(SW_L[1],2), "/", fmt(SW_L[2],2))),
  c("Anderson-Rubin p-value", fmt(W$AR["p"]), fmt(W$AR["p"]), fmt(AR_L["p"]), fmt(AR_L["p"])),
  c("Hansen J p-value", "--", "--", fmt(J_p), fmt(J_p)),
  c("Observations", "743", "743", "743", "743")
)
write_tex(rows, c("(1) 2SLS", "(2) LIML", "(3) 2SLS", "(4) LIML"),
          "output/tables/tab_extension_ciccone.tex")

rows_rf <- rbind(
  c("$\\log R_t$",     paste0(fmt(rfL$b[1]), stars(rfL$p[1])), paste0("(", fmt(rfL$se[1]), ")")),
  c("$\\log R_{t-1}$", paste0(fmt(rfL$b[2]), stars(rfL$p[2])), paste0("(", fmt(rfL$se[2]), ")")),
  c("$\\log R_{t-2}$", paste0(fmt(rfL$b[3]), stars(rfL$p[3])), paste0("(", fmt(rfL$se[3]), ")")),
  c("Test $b_{t-1}+b_{t-2}=0$ (p-value)", fmt(sum_test["p"]), "")
)
write_tex(rows_rf, c("Coefficient", "SE"), "output/tables/tab_ciccone_reducedform.tex")

# ---- Coefficient plot: growth_{t-1} across specifications --------------------
est <- data.frame(
  spec = c("OLS", "2SLS growth IV\n(benchmark)", "2SLS levels IV\n(Ciccone)", "LIML levels IV"),
  b  = c(B$ols$b[2], B$iv$b[2], ivL$b[2], liL$b[2]),
  se = c(B$ols$se[2], B$iv$se[2], ivL$se[2], liL$se[2]))
pdf("output/figures/fig_coefplot_growth_lag.pdf", width = 7, height = 4.2)
par(mar = c(5, 11, 2, 1))
k <- nrow(est):1
plot(est$b, k, xlim = range(c(est$b - 1.96 * est$se, est$b + 1.96 * est$se, 0)),
     yaxt = "n", pch = 19, ylab = "", xlab = "Effect of GDP growth (t-1) on conflict (>= 25 deaths)")
segments(est$b - 1.96 * est$se, k, est$b + 1.96 * est$se, k, lwd = 2)
axis(2, at = k, labels = est$spec, las = 1, cex.axis = .85)
abline(v = 0, lty = 2, col = "grey40")
dev.off()

saveRDS(list(rfL = rfL, sum_test = sum_test, F_fsL = F_fsL, SW_L = SW_L,
             ivL = ivL, liL = liL, AR_L = AR_L, J = J, J_p = J_p),
        "output/ciccone_results.rds")

# ---- Compact version for the report (LIML col. 2 dropped: identical to 2SLS) --
rows_s <- rbind(
  c("Growth$_t$",     c2(B$iv,1), c2(ivL,1), c2(liL,1)),
  c("",               s2(B$iv,1), s2(ivL,1), s2(liL,1)),
  c("Growth$_{t-1}$", c2(B$iv,2), c2(ivL,2), c2(liL,2)),
  c("",               s2(B$iv,2), s2(ivL,2), s2(liL,2)),
  c("First-stage $F$ (growth$_t$)", fmt(W$F_x1["F"],2), fmt(F_fsL["F"],2), fmt(F_fsL["F"],2)),
  c("SW $F$ (growth$_t$ / growth$_{t-1}$)", paste(fmt(W$SW[1],2), "/", fmt(W$SW[2],2)),
    paste(fmt(SW_L[1],2), "/", fmt(SW_L[2],2)), paste(fmt(SW_L[1],2), "/", fmt(SW_L[2],2))),
  c("Anderson--Rubin $p$-value", fmt(W$AR["p"]), fmt(AR_L["p"]), fmt(AR_L["p"]))
)
write_tex(rows_s, c("(1) 2SLS, growth", "(2) 2SLS, levels", "(3) LIML, levels"),
          "output/tables/tab_extension_ciccone_short.tex")
