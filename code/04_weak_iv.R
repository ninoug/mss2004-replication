# =============================================================================
# 04_weak_iv.R
# Weak-instrument diagnostics for the benchmark (Table 4, col. 6).
#   1. First-stage F for each endogenous variable (clustered)
#   2. Sanderson-Windmeijer conditional F (clustered) -- correct with 2 endog.
#   3. Cragg-Donald min. eigenvalue F (homoskedastic) vs. Stock-Yogo values
#   4. Anderson-Rubin test (robust to weak instruments): H0: gamma0 = gamma1 = 0
#   5. LIML: in this exactly identified model LIML == 2SLS (shown, not assumed)
# =============================================================================

Z <- c("GPCP_g", "GPCP_g_l"); X <- c("gdp_g", "gdp_g_l")
ff <- function(lhs, rhs) as.formula(paste(lhs, "~", paste(rhs, collapse = "+"), "+", FE_TR))

# 1. First-stage F for each endogenous variable
F_x1 <- waldF(lm(ff("gdp_g",   Z), data = d), Z)
F_x2 <- waldF(lm(ff("gdp_g_l", Z), data = d), Z)

# 2. Sanderson-Windmeijer conditional F
SW <- sw_F(X, Z)

# 3. Cragg-Donald (homoskedastic)
CD <- cragg_donald(X, Z)
# Stock-Yogo critical values, K1 = 2 endogenous, L = 2 instruments (2SLS size):
#   10% maximal size: 7.03 ; 15%: 4.58 ; 20%: 3.95 ; 25%: 3.63

# 4. Anderson-Rubin test: regress outcome on instruments (+FE, trends) and test
#    that the instruments are jointly zero. Valid whatever the first-stage strength.
AR   <- waldF(lm(ff("any_prio", Z), data = d), Z)
AR_w <- waldF(lm(ff("war_prio", Z), data = d), Z)

# 5. LIML
li <- liml("any_prio", X, Z)

res <- data.frame(
  statistic = c("First-stage F, growth_t (clustered)",
                "First-stage F, growth_t-1 (clustered)",
                "Sanderson-Windmeijer F, growth_t",
                "Sanderson-Windmeijer F, growth_t-1",
                "Cragg-Donald min. eigenvalue F (homosk.)",
                "Stock-Yogo crit. value, 10% max. size",
                "Anderson-Rubin F (any_prio), H0: gamma0=gamma1=0",
                "Anderson-Rubin p-value (any_prio)",
                "Anderson-Rubin F (war_prio)",
                "Anderson-Rubin p-value (war_prio)",
                "LIML kappa (1 = identical to 2SLS)",
                "LIML coef growth_t-1 (SE)"),
  value = c(fmt(F_x1["F"], 2), fmt(F_x2["F"], 2), fmt(SW[1], 2), fmt(SW[2], 2),
            fmt(CD, 2), "7.03", fmt(AR["F"], 2), fmt(AR["p"], 3),
            fmt(AR_w["F"], 2), fmt(AR_w["p"], 3), fmt(li$kappa[1], 4),
            paste0(fmt(li$b[2]), " (", fmt(li$se[2]), ")"))
)
cat("\n=== Weak-instrument diagnostics ===\n"); print(res, right = FALSE)

write_tex(as.matrix(res), c("Value"), "output/tables/tab_weak_iv.tex")
write.csv(res, "output/tables/tab_weak_iv.csv", row.names = FALSE)
saveRDS(list(F_x1 = F_x1, F_x2 = F_x2, SW = SW, CD = CD, AR = AR, AR_w = AR_w, liml = li),
        "output/weak_iv_results.rds")
