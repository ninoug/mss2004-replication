# =============================================================================
# 01_data_prep.R
# Loads the authors' replication data and builds the variables we need.
# Raw data are never modified; everything is created in memory.
# =============================================================================

d <- haven::read_dta("data/raw/mss_repdata.dta")
d <- as.data.frame(haven::zap_labels(d))

# Country identifier as factor (for country fixed effects)
d$cc <- factor(d$ccode)

# Linear time trend as in the authors' do-file: year - 1978 (1981 -> 3)
d$t <- d$year - 1978

# Log rainfall levels (Ciccone 2011): GPCP = mm per year, t, t-1, t-2
d$lR    <- log(d$GPCP)
d$lR_l  <- log(d$GPCP_l)
d$lR_l2 <- log(d$GPCP_l2)

# Sample check: paper uses 743 country-years, 41 countries, 1981-1999
stopifnot(nrow(d) == 743, nlevels(d$cc) == 41,
          min(d$year) == 1981, max(d$year) == 1999)

# Fixed effects + country-specific time trends, as one formula piece
FE_TR <- "cc + cc:t"

cat(sprintf("Data loaded: %d obs, %d countries, %d-%d\n",
            nrow(d), nlevels(d$cc), min(d$year), max(d$year)))
