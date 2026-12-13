# =============================================================================
# 02_helpers.R
# Small helper functions used in all later scripts.
# =============================================================================

# Cluster-robust variance by country, with Stata-style small-sample correction
#   G/(G-1) * (N-1)/(N-K)   (this is what Stata's "robust cluster()" does)
vc <- function(m) sandwich::vcovCL(m, cluster = ~ ccode, type = "HC1")

# Coefficient, clustered SE, p-value for selected variables
coefs <- function(m, vars) {
  V  <- vc(m)
  b  <- coef(m)[vars]
  se <- sqrt(diag(V)[vars])
  G  <- length(unique(d$ccode))
  p  <- 2 * pt(abs(b / se), df = G - 1, lower.tail = FALSE)   # t(G-1) as in Stata
  data.frame(var = vars, b = b, se = se, p = p, row.names = NULL)
}

# Cluster-robust Wald F-test that a set of coefficients is jointly zero
#   F = (R b)' (R V R')^-1 (R b) / q
waldF <- function(m, vars) {
  V <- vc(m); b <- coef(m)[vars]; Vs <- V[vars, vars, drop = FALSE]
  q <- length(vars); G <- length(unique(d$ccode))
  F <- as.numeric(t(b) %*% solve(Vs) %*% b) / q
  c(F = F, p = pf(F, q, G - 1, lower.tail = FALSE))
}

# Wald test of a linear combination  sum(w_k * b_k) = 0  (e.g. b_{t-1} + b_{t-2} = 0)
lincom <- function(m, vars, w) {
  V <- vc(m)[vars, vars]; b <- coef(m)[vars]
  est <- sum(w * b); se <- sqrt(as.numeric(t(w) %*% V %*% w))
  G <- length(unique(d$ccode))
  c(est = est, se = se, p = 2 * pt(abs(est / se), G - 1, lower.tail = FALSE))
}

# Significance stars
stars <- function(p) ifelse(p < .01, "***", ifelse(p < .05, "**", ifelse(p < .1, "*", "")))

# Partial out (FWL) the fixed effects and trends from a set of variables
partial_out <- function(vars) {
  W <- model.matrix(as.formula(paste("~", FE_TR)), data = d)
  sapply(vars, function(v) resid(lm.fit(W, d[[v]])))
}

# -----------------------------------------------------------------------------
# LIML (k-class) with cluster-robust SEs, after partialling out FE + trends.
#   kappa = smallest eigenvalue of (Y' M_Z Y)^-1 (Y' M_W Y),  Y = [y, X]
#   (M_W: residual maker of FE+trends; M_Z: residual maker of FE+trends+instruments)
#   b     = [X'(I - kappa M_Z) X]^-1 X'(I - kappa M_Z) y
# (kappa = 1 gives 2SLS; in an exactly identified model LIML = 2SLS.)
# -----------------------------------------------------------------------------
liml <- function(y, X, Z) {
  yy <- partial_out(y); XX <- partial_out(X); ZZ <- partial_out(Z)
  n  <- nrow(XX)
  Y  <- cbind(yy, XX)
  Pz <- ZZ %*% solve(crossprod(ZZ)) %*% t(ZZ)
  Mz <- diag(n) - Pz
  # smallest root of det(Y'M_W Y - kappa * Y'M_Z Y) = 0   (always >= 1)
  kappa <- min(Re(eigen(solve(t(Y) %*% Mz %*% Y) %*% crossprod(Y))$values))
  A  <- t(XX) %*% (diag(n) - kappa * Mz)          # n x k "instrument" matrix
  b  <- solve(A %*% XX, A %*% yy)
  u  <- as.numeric(yy - XX %*% b)
  # cluster-robust sandwich with Stata-style correction
  Ainv <- solve(A %*% XX)
  cl <- d$ccode; G <- length(unique(cl))
  K  <- ncol(model.matrix(as.formula(paste("~", FE_TR)), data = d)) + ncol(XX)
  meat <- Reduce(`+`, lapply(split(seq_len(n), cl), function(i) {
    s <- A[, i, drop = FALSE] %*% u[i]; s %*% t(s) }))
  V <- (G / (G - 1)) * ((n - 1) / (n - K)) * Ainv %*% meat %*% t(Ainv)
  se <- sqrt(diag(V))
  data.frame(var = X, b = as.numeric(b), se = se,
             p = 2 * pt(abs(as.numeric(b) / se), G - 1, lower.tail = FALSE),
             kappa = kappa, row.names = NULL)
}

# -----------------------------------------------------------------------------
# Cragg-Donald minimum-eigenvalue F (assumes homoskedastic errors).
# Compared with Stock-Yogo critical values. Reported for reference only.
# -----------------------------------------------------------------------------
cragg_donald <- function(X, Z) {
  XX <- partial_out(X); ZZ <- partial_out(Z)
  n <- nrow(XX); L <- ncol(ZZ)
  KW <- ncol(model.matrix(as.formula(paste("~", FE_TR)), data = d))
  Pz <- ZZ %*% solve(crossprod(ZZ)) %*% t(ZZ)
  Svv <- t(XX) %*% (diag(n) - Pz) %*% XX / (n - KW - L)
  e <- eigen(Svv); Sm12 <- e$vectors %*% diag(1 / sqrt(e$values)) %*% t(e$vectors)
  min(eigen(Sm12 %*% t(XX) %*% Pz %*% XX %*% Sm12)$values) / L
}

# -----------------------------------------------------------------------------
# Sanderson-Windmeijer (2016) conditional first-stage F for each endogenous
# variable, cluster-robust. For x_j: regress x_j on the other endogenous
# variable(s) by IV, take the residual, regress it on Z (+ FE, trends) and
# test Z = 0, with numerator df = L - (K1 - 1).
# -----------------------------------------------------------------------------
sw_F <- function(X, Z) {
  out <- c()
  for (j in X) {
    others <- setdiff(X, j)
    f_iv <- as.formula(paste(j, "~", paste(others, collapse = "+"), "+", FE_TR,
                             "|", paste(Z, collapse = "+"), "+", FE_TR))
    m_iv <- AER::ivreg(f_iv, data = d)
    d$.e <<- as.numeric(d[[j]] - model.matrix(m_iv)[, others, drop = FALSE] %*%
                          coef(m_iv)[others])
    m_fs <- lm(as.formula(paste(".e ~", paste(Z, collapse = "+"), "+", FE_TR)), data = d)
    V <- vc(m_fs)[Z, Z]; b <- coef(m_fs)[Z]
    q <- length(Z) - length(others)
    out[j] <- as.numeric(t(b) %*% solve(V) %*% b) / q
  }
  d$.e <<- NULL
  out
}

# Minimal LaTeX table writer (booktabs). `rows` is a character matrix.
write_tex <- function(rows, header, file, caption_note = NULL) {
  lines <- c(paste0("\\begin{tabular}{l", strrep("c", length(header)), "}"),
             "\\toprule",
             paste0(" & ", paste(header, collapse = " & "), " \\\\"),
             "\\midrule",
             apply(rows, 1, function(r) paste0(paste(r, collapse = " & "), " \\\\")),
             "\\bottomrule", "\\end{tabular}")
  writeLines(lines, file)
}
fmt <- function(x, k = 3) formatC(x, format = "f", digits = k)
