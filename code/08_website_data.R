# =============================================================================
# 08_website_data.R
# Builds all numbers shown on the Problem Set 4 website and writes them to
# website/data.js (a plain JavaScript file, so the page also works offline).
#
#   panel     : country-year data for the rainfall/conflict grid and the scatter
#   loo       : estimates for the full sample and with each country left out,
#               for two conflict definitions and three specifications
#   sens      : sensitivity of the IV estimate to a direct rainfall effect delta
#
# Run from the project root (00_master.R does this), or on its own:
#   setwd("<project root>"); source("code/08_website_data.R")
# =============================================================================

if (!exists("d")) source("code/01_data_prep.R")
suppressPackageStartupMessages({ library(AER); library(sandwich) })

dir.create("website", showWarnings = FALSE)

# --- helpers that work on any subset of the data -----------------------------
fe <- "factor(ccode) + factor(ccode):t"

est <- function(m, vars, dat) {
  V  <- sandwich::vcovCL(m, cluster = dat$ccode, type = "HC1")
  b  <- coef(m)[vars]; se <- sqrt(diag(V)[vars]); G <- length(unique(dat$ccode))
  p  <- 2 * pt(abs(b / se), G - 1, lower.tail = FALSE)
  lapply(seq_along(vars), function(k) list(b = unname(b[k]), se = unname(se[k]), p = unname(p[k])))
}
waldF <- function(m, vars, dat) {
  V <- sandwich::vcovCL(m, cluster = dat$ccode, type = "HC1")[vars, vars]
  b <- coef(m)[vars]; G <- length(unique(dat$ccode))
  F <- as.numeric(t(b) %*% solve(V) %*% b) / length(vars)
  c(F = F, p = pf(F, length(vars), G - 1, lower.tail = FALSE))
}
fml   <- function(y, x) as.formula(paste(y, "~", paste(x, collapse = "+"), "+", fe))
fmliv <- function(y, z) as.formula(paste(y, "~ gdp_g + gdp_g_l +", fe, "|",
                                         paste(z, collapse = "+"), "+", fe))

ZG <- c("GPCP_g", "GPCP_g_l")       # rainfall growth (paper)
ZL <- c("lR", "lR_l", "lR_l2")      # log rainfall levels (Ciccone)
X  <- c("gdp_g", "gdp_g_l")

run_all <- function(dat) {
  out <- list()
  for (y in c("any_prio", "war_prio")) {
    ols  <- lm(fml(y, X), data = dat)
    ivg  <- AER::ivreg(fmliv(y, ZG), data = dat)
    ivl  <- AER::ivreg(fmliv(y, ZL), data = dat)
    arg  <- waldF(lm(fml(y, ZG), data = dat), ZG, dat)
    arl  <- waldF(lm(fml(y, ZL), data = dat), ZL, dat)
    out[[y]] <- list(
      ols = list(coef = est(ols, X, dat)),
      ivg = list(coef = est(ivg, X, dat),
                 F = unname(waldF(lm(fml("gdp_g", ZG), data = dat), ZG, dat)["F"]),
                 ar = unname(arg["p"])),
      ivl = list(coef = est(ivl, X, dat),
                 F = unname(waldF(lm(fml("gdp_g", ZL), data = dat), ZL, dat)["F"]),
                 ar = unname(arl["p"]))
    )
  }
  out$n <- nrow(dat); out$countries <- length(unique(dat$ccode))
  out
}

# --- 1. Full sample and leave-one-country-out --------------------------------
countries <- unique(d[, c("ccode", "country_name")])
countries <- countries[order(countries$country_name), ]

cat("Website data: estimating full sample and", nrow(countries), "leave-one-out samples...\n")
loo <- list(all = run_all(d))
for (k in seq_len(nrow(countries))) {
  cc  <- countries$ccode[k]
  sub <- d[d$ccode != cc, ]
  loo[[as.character(cc)]] <- run_all(sub)
}

# --- 2. Panel for the grid and the scatter -----------------------------------
W <- model.matrix(~ factor(ccode) + factor(ccode):t, data = d)
d$rain_res <- resid(lm.fit(W, d$GPCP_g))
d$gdp_res  <- resid(lm.fit(W, d$gdp_g))
slope <- coef(lm(gdp_res ~ rain_res, data = d))[2]

panel <- data.frame(
  c = d$ccode, n = d$country_name, y = d$year,
  r = round(d$GPCP_g, 4), mm = round(d$GPCP, 0),
  g = round(d$gdp_g, 4), a = d$any_prio, w = d$war_prio,
  rr = round(d$rain_res, 4), gr = round(d$gdp_res, 4)
)

# --- 3. Sensitivity to a direct rainfall effect -------------------------------
deltas <- round(seq(-0.15, 0.05, by = 0.0025), 4)
sens <- lapply(deltas, function(dl) {
  d$.y <- d$any_prio - dl * d$GPCP_g_l
  m <- AER::ivreg(fmliv(".y", ZG), data = d)
  e <- est(m, X, d)[[2]]
  list(d = dl, b = e$b, lo = e$b - 1.96 * e$se, hi = e$b + 1.96 * e$se)
})
d$.y <- NULL

# --- 4. Write data.js ---------------------------------------------------------
js_num <- function(x) ifelse(is.na(x), "null", formatC(x, digits = 6, format = "g"))
to_js <- function(x) {
  if (is.null(x)) return("null")
  if (is.data.frame(x)) {
    rows <- apply(x, 1, function(r) {
      paste0("{", paste(sprintf('"%s":%s', names(x),
        vapply(seq_along(r), function(j) {
          v <- x[[j]][1]
          if (is.character(v)) sprintf('"%s"', trimws(r[[j]])) else js_num(as.numeric(r[[j]]))
        }, character(1))), collapse = ","), "}")
    })
    return(paste0("[", paste(rows, collapse = ",\n"), "]"))
  }
  if (is.list(x)) {
    if (is.null(names(x))) return(paste0("[", paste(vapply(x, to_js, ""), collapse = ","), "]"))
    return(paste0("{", paste(sprintf('"%s":%s', names(x), vapply(x, to_js, "")), collapse = ","), "}"))
  }
  if (is.character(x)) return(if (length(x) == 1) sprintf('"%s"', x) else paste0("[", paste(sprintf('"%s"', x), collapse = ","), "]"))
  if (length(x) == 1) return(js_num(x))
  paste0("[", paste(js_num(x), collapse = ","), "]")
}

out <- c(
  "// Generated by code/08_website_data.R - do not edit by hand.",
  paste0("window.MSS = {"),
  paste0('"slope":', js_num(slope), ","),
  paste0('"countries":', to_js(data.frame(c = countries$ccode, n = countries$country_name,
                                         stringsAsFactors = FALSE)), ","),
  paste0('"panel":', to_js(panel), ","),
  paste0('"loo":', to_js(loo), ","),
  paste0('"sens":', to_js(sens)),
  "};"
)
writeLines(out, "website/data.js")
cat("Website data written to website/data.js\n")
