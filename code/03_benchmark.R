# =============================================================================
# 03_benchmark.R
# Replicates the core of the paper (all with country FE + country trends,
# SEs clustered by country):
#   Table 2 col. 3 : first stage      gdp_g  on rainfall growth t, t-1
#   Table 3        : reduced form     any_prio / war_prio on rainfall growth
#   Table 4 col. 4 : OLS              any_prio on growth t, t-1
#   Table 4 col. 6 : IV-2SLS (BENCHMARK)   any_prio
#   Table 4 col. 7 : IV-2SLS          war_prio (>= 1000 deaths)
# =============================================================================

Z  <- c("GPCP_g", "GPCP_g_l")     # instruments: rainfall growth t, t-1
X  <- c("gdp_g", "gdp_g_l")       # endogenous: GDP growth t, t-1

f <- function(lhs, rhs) as.formula(paste(lhs, "~", paste(rhs, collapse = "+"), "+", FE_TR))
fiv <- function(lhs) as.formula(paste(lhs, "~", paste(X, collapse = "+"), "+", FE_TR,
                                      "|", paste(Z, collapse = "+"), "+", FE_TR))

m_fs   <- lm(f("gdp_g", Z), data = d)          # Table 2, col 3
m_rf   <- lm(f("any_prio", Z), data = d)       # Table 3, col 1
m_rf_w <- lm(f("war_prio", Z), data = d)       # Table 3, col 2
m_ols  <- lm(f("any_prio", X), data = d)       # Table 4, col 4
m_iv   <- AER::ivreg(fiv("any_prio"), data = d)  # Table 4, col 6  (benchmark)
m_iv_w <- AER::ivreg(fiv("war_prio"), data = d)  # Table 4, col 7

fs  <- coefs(m_fs, Z);  F_fs <- waldF(m_fs, Z)
rf  <- coefs(m_rf, Z);  rfw <- coefs(m_rf_w, Z)
ols <- coefs(m_ols, X); iv  <- coefs(m_iv, X); ivw <- coefs(m_iv_w, X)

cat("\n=== First stage (Table 2, col 3) ===\n");  print(fs, digits = 3)
cat(sprintf("First-stage F (clustered): %.2f   [paper: 4.5]\n", F_fs["F"]))
cat("\n=== Reduced form (Table 3) ===\n"); print(rf, digits = 3); print(rfw, digits = 3)
cat("\n=== OLS (Table 4, col 4) ===\n");   print(ols, digits = 3)
cat("\n=== IV-2SLS benchmark (Table 4, col 6) ===   [paper: -1.13 (1.40), -2.55 (1.10)]\n")
print(iv, digits = 3)
cat("\n=== IV-2SLS war_prio (Table 4, col 7) ===\n"); print(ivw, digits = 3)

# IV = reduced form / first stage (intuition check for the lag)
cat(sprintf("\nIntuition check: RF(t-1)/FS(t) = %.3f / %.3f = %.2f\n",
            rf$b[2], fs$b[1], rf$b[2] / fs$b[1]))

# ---- LaTeX table: main replication ------------------------------------------
cell <- function(r, i) c(paste0(fmt(r$b[i]), stars(r$p[i])), paste0("(", fmt(r$se[i]), ")"))
rows <- rbind(
  c("Growth$_t$",     cell(ols, 1)[1], cell(iv, 1)[1], cell(ivw, 1)[1]),
  c("",               cell(ols, 1)[2], cell(iv, 1)[2], cell(ivw, 1)[2]),
  c("Growth$_{t-1}$", cell(ols, 2)[1], cell(iv, 2)[1], cell(ivw, 2)[1]),
  c("",               cell(ols, 2)[2], cell(iv, 2)[2], cell(ivw, 2)[2]),
  c("Country FE \\& trends", "Yes", "Yes", "Yes"),
  c("Observations", nobs(m_ols), nobs(m_iv), nobs(m_iv_w))
)
write_tex(rows, c("OLS ($\\geq$25 deaths)", "IV-2SLS ($\\geq$25)", "IV-2SLS ($\\geq$1000)"),
          "output/tables/tab_main_replication.tex")

# Save objects for later scripts
saveRDS(list(fs = fs, F_fs = F_fs, rf = rf, rfw = rfw, ols = ols, iv = iv, ivw = ivw),
        "output/benchmark_results.rds")
