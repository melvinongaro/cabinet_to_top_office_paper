# =============================================================================
# From Cabinet to Top Office: Ministerial Portfolios and Leadership Accession
# across Political Regimes
#
# Replication code: every number, table and figure of the article.
# Author: Melvin Ongaro, University of Geneva
#
# The data analysis was assisted by a large language model (Claude, Anthropic);
# the author is responsible for all analytical decisions and results.
#
# DATA
#   WhoGov, version 4.0 (Nyrup & Bramwell 2020):
#   https://www.sv.uio.no/isv/english/research/projects/getgov/whogov-4.0/
#   Place the two files in the data/ folder of the repository, under their
#   original names (data/README.md says where to download them):
#     WhoGov_within_V4.0.xlsx          individual level, one row per member-year
#     WhoGov_crosssectional_V4.0.xlsx  country-year level
#   (the variants WhoGov_within_V4_0.xlsx and WhoGov_crosssectional_V4_0.xlsx
#   are also accepted)
#
# HOW TO RUN
#   From the repository root (the folder that holds code/, data/ and output/),
#   in a UTF-8 locale:
#     LANG=C.UTF-8 Rscript code/whogov_portfolio_analysis.R
#   The script takes a few minutes. It installs missing packages (data.table,
#   readxl, sandwich, ggplot2, patchwork, ragg, systemfonts) and stops with an
#   error if any of the internal checks of Section 14 fails.
#
# OUTPUTS (folder output/; figures only as PNG, tables only as CSV)
#   output/figures/     Figure_1.png ... Figure_4.png, Figure_A1.png, Figure_A2.png
#   output/tables/      Table_1.csv, Table_2.csv, Table_A1.csv ... Table_A4.csv,
#                       as printed in the article (estimates, 95% intervals, stars)
#   output/supporting/  unrounded values behind every table and figure, audits of
#                       the data and the sample, robustness results, checks
#   output/output_index.csv   what each file is and where the article uses it
#   output/session_info.txt   R and package versions of the run
#   The CSV files are UTF-8 (minus sign, multiplication sign, chi-squared).
#
# DESIGN
#   Unit       one row per (person, portfolio category), first observed year in
#              that portfolio (t0)
#   Population full-rank portfolio holders: minister == 1, or core == 1 and
#              classified "Minister (Full Rank)" or "Deputy Prime Minister"
#              (keeps e.g. the UK Chancellor of the Exchequer); not the leader
#              at t0 and never observed as leader before t0
#   Cohorts    entry years 1966-2010: 1966 is the first year covered for most
#              countries (49 of the 177 enter later); the United States rows of
#              the three years before are kept for the career histories (first
#              year seen, prior ministerial years) but no person-portfolio
#              entered before 1966 is analysed
#   Outcome    first observed leader == 1 in years t0+1 ... t0+15
#   Regime     system_category at t0 (democracy vs autocracy)
#   Exclusions rows whose follow-up window overlaps a collective presidency
#              rotating on a fixed calendar (CHE all years, BIH from 1997,
#              YUG 1980-1991); rows without full country coverage of the window
#   Models     logit, portfolio group x democracy + controls + 5-year entry
#              cohorts (the single year 2010 is merged into 2005-09),
#              country-clustered SEs, standardized predictions (delta method);
#              contrasts in percentage points and as risk ratios
#
# SECTIONS
#   0. Setup
#   1. Load data
#   2. Audit of the raw files
#   3. Build the person-portfolio datasets
#   4. Analysis helpers
#   5. Audit of the analytic sample                          (Table A1)
#   6. Descriptive rates                                     (Figure 1, Figure A1)
#   7. Main logit models and hypothesis tests (H1-H3)        (Tables 2, A2; Figure 2)
#   8. Robustness checks (horizon, sample, reference group, openings, age and
#      its companion row, weights, fixed effects, first/later portfolios,
#      person-level model); women x Defence; optional interval and
#      leave-one-country-out checks                          (Figure 4, Table A3)
#   9. Regime subtypes                                       (Figure 3, Table A4)
#  10. Secondary analysis: last portfolio before first accession  (Figure A2)
#  11. Additional numbers cited in the article               (Table 1, data issues)
#  12. Figures (black and white, PNG)
#  13. Tables (CSV)
#  14. Output catalogue and checks (all must be TRUE)
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------
# Figure labels contain non-ASCII characters (minus sign, multiplication sign):
# run in a UTF-8 locale, e.g.  LANG=C.UTF-8 Rscript code/whogov_portfolio_analysis.R
if (!isTRUE(l10n_info()$`UTF-8`)) warning("Non-UTF-8 locale: labels with non-ASCII characters may be garbled.")
required <- c("data.table", "readxl", "sandwich", "ggplot2",
              "patchwork",                      # four-panel robustness figure
              "ragg", "systemfonts")            # PNG device; font lookup
missing  <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")

library(data.table)
library(readxl)
library(sandwich)
library(ggplot2)

DATA_DIR <- "data"   # relative to the working directory, i.e. the repository root

# Looks for each file name in data/ first, then in the working directory itself.
first_existing <- function(...) { nm <- c(...); f <- c(file.path(DATA_DIR, nm), nm); f <- f[file.exists(f)]
  if (length(f) == 0) stop("WhoGov file not found in ", file.path(getwd(), DATA_DIR), " (looked for: ",
                           paste(nm, collapse = ", "), "). Run the script from the repository root; ",
                           "see the DATA section at the top of this script and data/README.md.")
  f[1] }
FILE_WITHIN <- first_existing("WhoGov_within_V4.0.xlsx", "WhoGov_within_V4_0.xlsx")
FILE_CROSS  <- first_existing("WhoGov_crosssectional_V4.0.xlsx", "WhoGov_crosssectional_V4_0.xlsx")

OUT     <- "output"
OUT_TAB <- file.path(OUT, "tables")       # Table_1.csv ... Table_A4.csv
OUT_FIG <- file.path(OUT, "figures")      # Figure_1.png ... Figure_A2.png
OUT_SUP <- file.path(OUT, "supporting")   # unrounded values, audits, robustness, checks
for (p in c(OUT_TAB, OUT_FIG, OUT_SUP)) dir.create(p, recursive = TRUE, showWarnings = FALSE)

# two-column CSV (item, value) of a named, possibly nested, list
write_kv <- function(x, file) {
  u <- unlist(x)
  fwrite(data.table(item = names(u), value = unname(as.character(u))), file)
}

# Optional checks that are not reported in the article (slow); switch to TRUE to run them
RUN_SIMCHECK    <- FALSE   # simulation of the coefficients for three intervals
RUN_LOO         <- FALSE   # leave-one-country-out, Defence ratio of ratios
SIM_DRAWS       <- 2000
set.seed(20261204)

REF    <- "Other medium-prestige"
GROUPS <- c("Finance", "Defense", "Foreign affairs", "Interior", REF,
            "Low-prestige", 'Unclassified ("Other")')
HIGH   <- c("Finance, Budget & Treasury"            = "Finance",
            "Defense, Military & National Security" = "Defense",
            "Foreign Relations"                     = "Foreign affairs",
            "Government, Interior & Home Affairs"   = "Interior")
DEM <- c("Parliamentary democracy", "Presidential democracy", "Mixed democratic")
AUT <- c("Civilian dictatorship", "Military dictatorship", "Royal dictatorship")

# Country-years in which the de facto leader is the chair of a collective
# presidency rotating on a fixed calendar (institutional definition, checked in
# Section 2 against the annual leader changes visible in WhoGov):
#   Switzerland: President of the Confederation, one-year rotation (all years)
#   Bosnia-Herzegovina: chair of the tripartite Presidency, rotating (from 1997)
#   Yugoslavia: President of the Presidency, one-year rotation (1980-1991)
ROTATING <- data.table(country_isocode = c("CHE", "BIH", "YUG"),
                       from = c(1900, 1997, 1980), to = c(2100, 2100, 1991))
FIRST_COHORT <- 1966   # first entry year analysed (first year covered for most countries; 49 of the 177 enter later)
SUB5 <- c("Parliamentary democracy", "Mixed democratic", "Presidential democracy",
          "Civilian dictatorship", "Military dictatorship")   # subtype model


# -----------------------------------------------------------------------------
# 1. Load data
# -----------------------------------------------------------------------------
# Everything is read as text (death years mix numbers and strings such as
# "A (2022)") and converted afterwards. Whitespace is kept as in the file;
# only names are trimmed, when building the person key.
w <- as.data.table(read_excel(FILE_WITHIN, col_types = "text", trim_ws = FALSE))
c_raw <- as.data.table(read_excel(FILE_CROSS, col_types = "text", trim_ws = FALSE))

num_w <- c("year", "birthyear", "core", "minister", "leader")
w[, (num_w) := lapply(.SD, as.numeric), .SDcols = num_w]
c_raw[, year := as.numeric(year)]
c_raw[, n_minister := as.numeric(n_minister)]

LAST_YEAR <- max(w$year)   # 2025


# -----------------------------------------------------------------------------
# 2. Audit of the raw files
# -----------------------------------------------------------------------------
cat("within:", nrow(w), "rows; cross:", nrow(c_raw), "rows\n")
cat("years:", min(w$year), "-", max(w$year), "; countries:", uniqueN(w$country_isocode), "\n")
print(c_raw[, .N, by = system_category][order(-N)])

# each portfolio category carries a single prestige level
pres_map <- unique(rbindlist(lapply(1:4, function(k)
  w[!is.na(get(paste0("portfolio_", k))),
    .(portfolio = get(paste0("portfolio_", k)), prestige = get(paste0("prestige_", k)))])))
print(pres_map[, .(levels = paste(sort(unique(na.omit(prestige))), collapse = "/")), by = portfolio][order(portfolio)])

# one leader per country-year (one exception)
print(table(w[leader == 1, .N, by = .(country_isocode, year)]$N))

# person key: country + standardized name. Rows without a name (3,873, of which
# 2,336 full-rank ministers and 1 leader) cannot be followed over time and are
# left out of every person-level step.
w[, pid := fifelse(is.na(name), NA_character_, paste0(country_isocode, "|", trimws(name)))]
cat("rows without a name:", sum(is.na(w$pid)), "\n")

# homonyms: same country and name with different birth years
cat("names with more than one birth year:",
    sum(w[!is.na(birthyear), uniqueN(birthyear), by = pid]$V1 > 1), "\n")

# countries with coverage gaps, and countries that end before 2025
cov <- w[, .(first = min(year), last = max(year), n = uniqueN(year)), by = .(country_isocode, country_name)]
cov[, gaps := last - first + 1 - n]
print(cov[gaps > 0 | last < LAST_YEAR])

# minister flag vs classification
print(table(w$leader, w$minister, dnn = c("leader", "minister")))
print(w[classification == "Minister (Full Rank)" & minister == 0 & core == 1, .N, by = position][order(-N)][1:15])

# check of the rotating-presidency rule: share of observed years with a
# change of leader, by country. The three rotating systems should stand out.
rot_check <- w[leader == 1 & !is.na(name)][order(country_isocode, year)][
  , .(name = name[1]), by = .(country_isocode, year)]
rot_check[, change := name != shift(name), by = country_isocode]
rot_check <- rot_check[!is.na(change)]
rot_check[, in_rule := FALSE]
for (i in seq_len(nrow(ROTATING)))
  rot_check[country_isocode == ROTATING$country_isocode[i] &
            year >= ROTATING$from[i] & year <= ROTATING$to[i], in_rule := TRUE]
rot_summary <- rot_check[, .(years = .N, share_years_with_change = mean(change)),
                         by = .(country_isocode, in_rule)][order(-share_years_with_change)]
print(rot_summary[1:12])


# -----------------------------------------------------------------------------
# 3. Build the person-portfolio datasets
# -----------------------------------------------------------------------------
# regime per country-year
c_raw[, dem := fifelse(system_category %in% DEM, 1,
               fifelse(system_category %in% AUT, 0, NA_real_))]
cy <- c_raw[, .(country_isocode, year, dem, system_category, n_minister)]

# person-level attributes
wp <- w[!is.na(pid)]   # rows with a person key
first_leader  <- wp[leader == 1, .(first_leader = min(year)), by = pid]
first_seen    <- wp[, .(first_seen = min(year)), by = pid]
country_first <- w[, .(country_first = min(year)), by = country_isocode]
covered_cy    <- unique(paste(w$country_isocode, w$year))

mode_first <- function(x) {          # most frequent value, ties broken alphabetically
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  tb <- table(x)
  names(tb)[which(tb == max(tb))][1]
}
gender_p <- wp[, .(gender = mode_first(gender)), by = pid]
birth_p  <- wp[, .(birthyear = suppressWarnings(max(birthyear, na.rm = TRUE))), by = pid]
birth_p[!is.finite(birthyear), birthyear := NA_real_]
# death year: a 4-digit number; "A (2022)" means alive at that date
wp[, deadyear_num := fifelse(grepl("^[0-9]{4}$", deadyear), as.numeric(deadyear), NA_real_)]
death_p <- wp[, .(deadyear = suppressWarnings(max(deadyear_num, na.rm = TRUE))), by = pid]
death_p[!is.finite(deadyear), deadyear := NA_real_]

# ministerial spells, long by portfolio slot, strictly before first leadership
make_long <- function(mask) {
  m <- w[mask & leader == 0 & !is.na(pid)]
  out <- rbindlist(lapply(1:4, function(k) {
    tmp <- m[!is.na(get(paste0("portfolio_", k))),
             .(pid, country_isocode, year,
               portfolio = get(paste0("portfolio_", k)),
               prestige  = get(paste0("prestige_", k)))]
    tmp[, slot := k]
    tmp
  }))
  out <- merge(out, first_leader, by = "pid", all.x = TRUE, sort = FALSE)
  out[is.na(first_leader) | year < first_leader]
}

FLAG_MASK <- w$minister == 1 & !is.na(w$minister)
# population rule: adds core full-rank ministers and deputy PMs
# flagged minister == 0 (e.g. UK Chancellor of the Exchequer)
RULE_MASK <- FLAG_MASK | (w$core == 1 & !is.na(w$core) &
                         w$classification %in% c("Minister (Full Rank)", "Deputy Prime Minister"))
long     <- make_long(FLAG_MASK)
long_rule <- make_long(RULE_MASK)

build <- function(df, mask = FLAG_MASK) {
  pp <- df[, .(t0 = min(year), prestige = na.omit(prestige)[1]),
           by = .(pid, country_isocode, portfolio)]
  pp <- merge(pp, first_leader,  by = "pid", all.x = TRUE)
  pp <- merge(pp, first_seen,    by = "pid", all.x = TRUE)
  pp <- merge(pp, country_first, by = "country_isocode", all.x = TRUE)
  pp <- merge(pp, gender_p, by = "pid", all.x = TRUE)
  pp <- merge(pp, birth_p,  by = "pid", all.x = TRUE)
  pp <- merge(pp, death_p,  by = "pid", all.x = TRUE)

  # years observed in the population (full-rank minister) before t0
  myears <- unique(w[mask & !is.na(pid), .(pid, my = year)])
  py <- merge(pp[, .(pid, portfolio, t0)], myears, by = "pid", allow.cartesian = TRUE)
  py <- py[, .(prior_min_years = sum(my < t0)), by = .(pid, portfolio)]
  pp <- merge(pp, py, by = c("pid", "portfolio"), all.x = TRUE)
  pp[is.na(prior_min_years), prior_min_years := 0]

  # distinct portfolio categories held before t0
  firsts <- df[, .(pt0 = min(year)), by = .(pid, op = portfolio)]
  np <- merge(pp[, .(pid, portfolio, t0)], firsts, by = "pid", allow.cartesian = TRUE)
  np <- np[pt0 < t0, .(prior_portfolios = uniqueN(op)), by = .(pid, portfolio)]
  pp <- merge(pp, np, by = c("pid", "portfolio"), all.x = TRUE)
  pp[is.na(prior_portfolios), prior_portfolios := 0]

  # regime and cabinet size at entry
  pp <- merge(pp, setnames(copy(cy), "year", "t0"), by = c("country_isocode", "t0"), all.x = TRUE)

  # outcome, eligibility, follow-up coverage and deaths for 5/10/15 years
  for (h in c(5, 10, 15)) {
    pp[, paste0("y", h) := as.integer(!is.na(first_leader) & first_leader > t0 & first_leader <= t0 + h)]
    pp[, paste0("eligible", h) := t0 <= LAST_YEAR - h]
    ok <- rep(TRUE, nrow(pp))
    for (j in 1:h) ok <- ok & (paste(pp$country_isocode, pp$t0 + j) %in% covered_cy)
    pp[, paste0("fullcov", h) := ok]
    pp[, paste0("died", h) := !is.na(deadyear) & deadyear <= t0 + h & get(paste0("y", h)) == 0]
  }
  pp[, left_censored := first_seen == country_first]
  pp[, female := fifelse(gender == "Female", 1, fifelse(gender == "Male", 0, NA_real_))]
  pp[, age := t0 - birthyear]
  pp[, cohort5 := (t0 %/% 5) * 5]
  pp[]
}

add_groups <- function(pp) {
  pp[, group := unname(HIGH[portfolio])]
  pp[is.na(group) & prestige %in% "Medium", group := REF]
  pp[is.na(group) & prestige %in% "Low",    group := "Low-prestige"]
  pp[is.na(group), group := 'Unclassified ("Other")']
  pp[, tier := fifelse(is.na(prestige), "Unclassified", prestige)]
  # H1 groups: high-prestige vs. other medium-prestige (reference) vs. rest
  pp[, h1grp := fifelse(tier == "High", "High",
                fifelse(group == REF, "Medium", "Low/Unclassified"))]
  pp[]
}

pp_flag  <- add_groups(build(long))                     # minister flag only (minister == 1)
pp_rule   <- add_groups(build(long_rule, RULE_MASK))       # population rule
cat("person-portfolio rows:", nrow(pp_flag), "; persons:", uniqueN(pp_flag$pid), "\n")

# main population = the rule-based population
POP_MASK <- RULE_MASK
long_pop  <- long_rule
pp_pop    <- pp_rule
# first portfolio(s) of each career (t0 equal to the person's earliest t0)
pp_pop[, first_t0 := min(t0), by = pid]
pp_pop_first <- pp_pop[t0 == first_t0]
pp_pop_later <- pp_pop[t0 > first_t0]                   # portfolios entered later in the career

# leadership changes by country-year (succession opportunities)
# (a leader-year without a name counts as a change before and after it)
lead_cy <- w[leader == 1][order(country_isocode, year)][, .(pid = na.omit(pid)[1]), by = .(country_isocode, year)]
lead_cy[, change := is.na(pid) | is.na(shift(pid)) | pid != shift(pid), by = country_isocode]
lead_cy[, change := change & seq_len(.N) > 1, by = country_isocode]

# leaders: portfolio(s) held in the last ministerial year before first accession
lp <- merge(long, first_leader, by = c("pid", "first_leader"))
lp[, last_min_year := max(year), by = pid]
lp <- unique(lp[year == last_min_year], by = c("pid", "portfolio"))

leaders <- copy(first_leader)
leaders[, country_isocode := sub("\\|.*$", "", pid)]
leaders <- merge(leaders, setnames(copy(cy), "year", "first_leader"),
                 by = c("country_isocode", "first_leader"), all.x = TRUE)
leaders[, had_minister_spell := pid %in% unique(long$pid)]
leaders <- merge(leaders, first_seen, by = "pid", all.x = TRUE)
leaders <- merge(leaders, country_first, by = "country_isocode", all.x = TRUE)


# -----------------------------------------------------------------------------
# 4. Analysis helpers
# -----------------------------------------------------------------------------
CTRL <- "female + prior_min_years + prior_portfolios + cab10 + factor(cohort5)"
main_formula <- function(extra = "") as.formula(paste("y ~ group * dem +", CTRL, extra))
h1_formula   <- function(extra = "") as.formula(paste("y ~ high * dem +", CTRL, extra))
h1p_formula  <- function(extra = "") as.formula(paste("y ~ high + dem +", CTRL, extra))
# H1 against other medium-prestige portfolios (reference = "Medium")
h1m_formula  <- function(extra = "") as.formula(paste("y ~ h1grp * dem +", CTRL, extra))
h1mp_formula <- function(extra = "") as.formula(paste("y ~ h1grp + dem +", CTRL, extra))
# portfolio group x regime subtype
sub_formula   <- function(extra = "") as.formula(paste("y ~ group * sub +", CTRL, extra))

# TRUE when the follow-up window (t0+1 ... t0+h) overlaps a rotating-
# presidency spell of the same country
overlaps_rotating <- function(iso, t0, h) {
  out <- rep(FALSE, length(iso))
  for (i in seq_len(nrow(ROTATING)))
    out <- out | (iso == ROTATING$country_isocode[i] &
                  t0 + 1 <= ROTATING$to[i] & t0 + h >= ROTATING$from[i])
  out
}

sample_pp <- function(pp, h = 15, exclude_lc = FALSE,
                      drop_rotating = TRUE) {
  # entry years FIRST_COHORT ... LAST_YEAR - h (follow-up window observable)
  d <- copy(pp[get(paste0("eligible", h)) & t0 >= FIRST_COHORT & !is.na(dem)])
  d <- d[get(paste0("fullcov", h))]
  if (drop_rotating) d <- d[!overlaps_rotating(country_isocode, t0, h)]
  if (exclude_lc) d <- d[left_censored == FALSE]
  d[, y := get(paste0("y", h))]
  # five-year entry-cohort indicators: 1965-69 (entries from 1966, four years),
  # 1970-74, ..., 2005-09. Only the single year 2010 would form a sixth bin; it
  # is merged into 2005-09 (upper = 2005). No other bin is merged.
  upper <- ((LAST_YEAR - h + 1) %/% 5) * 5 - 5
  d[, cohort5 := pmin(cohort5, upper)]
  d[, cab10 := n_minister / 10]
  d[, high := as.integer(tier == "High")]
  d[, dem := as.integer(dem)]
  d[, country := country_isocode]
  d <- d[!is.na(female) & !is.na(cab10)]
  d[, group := relevel(factor(group, levels = GROUPS), ref = REF)]
  d[, h1grp := relevel(factor(h1grp, levels = c("Medium", "High", "Low/Unclassified")), ref = "Medium")]
  d[, sub := factor(system_category, levels = c(SUB5, "Royal dictatorship"))]
  d[]
}

# proportion with 95% CI clustered by country
cluster_mean_ci <- function(df) {
  p <- mean(df$y)
  if (sum(df$y) == 0 || uniqueN(df$country) < 2) return(c(p, NA, NA))
  fit <- lm(y ~ 1, data = df)
  se  <- sqrt(vcovCL(fit, cluster = df$country, type = "HC1")[1, 1])
  c(p, max(0, p - 1.96 * se), p + 1.96 * se)
}

rate_table <- function(d, by) {
  out <- d[, {
    ci <- cluster_mean_ci(.SD)
    .(n = .N, persons = uniqueN(pid), events = sum(y), rate = ci[1], lo = ci[2], hi = ci[3])
  }, by = by, .SDcols = c("y", "country", "pid")]
  setorderv(out, by)
  out[]
}

# logit with country-clustered covariance (G/(G-1) * (N-1)/(N-K) correction)
# optional weights (person 1/k or equal-country weights). With weights,
# glm() warns about non-integer successes; the point estimates are the
# weighted pseudo-likelihood estimates and the clustered sandwich is valid.
fit_logit <- function(formula, d, wts = NULL) {
  if (is.null(wts)) {
    fit <- glm(formula, data = d, family = binomial(),
               control = glm.control(epsilon = 1e-10, maxit = 200))
  } else {
    d <- copy(d); d[, .w := wts]
    fit <- suppressWarnings(glm(formula, data = d, weights = .w, family = binomial(),
                                control = glm.control(epsilon = 1e-10, maxit = 200)))
    fit$wt <- wts
  }
  fit$vc <- vcovCL(fit, cluster = d$country, type = "HC1")
  fit
}

# coefficients that are estimable (aliased terms, e.g. a covariate that is
# constant in a subsample, come back as NA and have no row in the vcov)
coefs_ok <- function(fit) { b <- coef(fit); b[!is.na(b)] }

# average predicted probability with variables fixed as in `settings`,
# and its gradient with respect to the coefficients
standardized <- function(fit, d, settings) {
  nd <- copy(d)
  for (k in names(settings)) {
    v <- settings[[k]]
    if (is.factor(d[[k]])) v <- factor(v, levels = levels(d[[k]]))
    nd[, (k) := v]
  }
  X <- model.matrix(delete.response(terms(fit)), nd, xlev = fit$xlevels)
  b <- coefs_ok(fit)                       # skip aliased (NA) coefficients
  X <- X[, names(b), drop = FALSE]
  p <- as.vector(plogis(X %*% b))
  # weighted average over the standardization population if the model is weighted
  if (!is.null(fit$wt) && length(fit$wt) == nrow(d)) {
    wv <- fit$wt / sum(fit$wt)
    return(list(p = sum(wv * p), grad = colSums(wv * p * (1 - p) * X)))
  }
  list(p = mean(p), grad = colMeans(p * (1 - p) * X))
}

# sum(plus) - sum(minus) of standardized probabilities, delta-method CI
contrast <- function(fit, d, plus, minus = list()) {
  est <- 0; g <- rep(0, length(coefs_ok(fit)))
  for (s in plus)  { r <- standardized(fit, d, s); est <- est + r$p; g <- g + r$grad }
  for (s in minus) { r <- standardized(fit, d, s); est <- est - r$p; g <- g - r$grad }
  se <- sqrt(as.numeric(t(g) %*% fit$vc %*% g))
  data.table(est = est, se = se, lo = est - 1.96 * se, hi = est + 1.96 * se,
             p = 2 * (1 - pnorm(abs(est / se))))
}

# risk ratio (or ratio of ratios), delta method on the log scale
ratio <- function(fit, d, num, den, num2 = NULL, den2 = NULL) {
  a <- standardized(fit, d, num); b <- standardized(fit, d, den)
  lr <- log(a$p) - log(b$p); g <- a$grad / a$p - b$grad / b$p
  if (!is.null(num2)) {
    q1 <- standardized(fit, d, num2); q0 <- standardized(fit, d, den2)
    lr <- lr - (log(q1$p) - log(q0$p)); g <- g - (q1$grad / q1$p - q0$grad / q0$p)
  }
  se <- sqrt(as.numeric(t(g) %*% fit$vc %*% g))
  data.table(est = exp(lr), lo = exp(lr - 1.96 * se), hi = exp(lr + 1.96 * se),
             p = 2 * (1 - pnorm(abs(lr / se))))
}

# portfolio minus reference by regime, and the difference-in-differences
gaps <- function(fit, d, groups = c("Finance", "Defense", "Foreign affairs", "Interior")) {
  rbindlist(lapply(groups, function(g) {
    rbind(
      cbind(group = g, regime = "Autocracy",
            contrast(fit, d, list(list(group = g, dem = 0)), list(list(group = REF, dem = 0)))),
      cbind(group = g, regime = "Democracy",
            contrast(fit, d, list(list(group = g, dem = 1)), list(list(group = REF, dem = 1)))),
      cbind(group = g, regime = "Dem minus Aut (DiD)",
            contrast(fit, d, list(list(group = g, dem = 1), list(group = REF, dem = 0)),
                             list(list(group = REF, dem = 1), list(group = g, dem = 0)))))
  }))
}

clustered_table <- function(fit) {
  b <- coefs_ok(fit); se <- sqrt(diag(fit$vc))
  data.table(term = names(b), coef = b, se = se, p = 2 * (1 - pnorm(abs(b / se))))
}

regime_label <- function(x) ifelse(x == 1, "Democracy", "Autocracy")


# -----------------------------------------------------------------------------
# 4b. Additional helpers
# -----------------------------------------------------------------------------
G4 <- c("Finance", "Defense", "Foreign affairs", "Interior")

# risk ratios by regime and ratio of ratios, for each portfolio
ratios_tbl <- function(fit, d, groups = G4) {
  rbindlist(lapply(groups, function(g) rbind(
    cbind(group = g, regime = "Autocracy",
          ratio(fit, d, list(group = g, dem = 0), list(group = REF, dem = 0))),
    cbind(group = g, regime = "Democracy",
          ratio(fit, d, list(group = g, dem = 1), list(group = REF, dem = 1))),
    cbind(group = g, regime = "Dem / Aut (ratio of ratios)",
          ratio(fit, d, list(group = g, dem = 1), list(group = REF, dem = 1),
                        list(group = g, dem = 0), list(group = REF, dem = 0))))))
}

# H1 (high vs. other medium-prestige) on both scales, from the h1grp model
h1_tables <- function(fit, fitp, d) {
  hi <- function(dm) list(h1grp = "High", dem = dm)
  me <- function(dm) list(h1grp = "Medium", dem = dm)
  pp <- rbind(
    cbind(regime = "Autocracy", contrast(fit, d, list(hi(0)), list(me(0)))),
    cbind(regime = "Democracy", contrast(fit, d, list(hi(1)), list(me(1)))),
    cbind(regime = "Dem minus Aut (DiD)", contrast(fit, d, list(hi(1), me(0)), list(me(1), hi(0)))),
    cbind(regime = "Pooled (no interaction)",
          contrast(fitp, d, list(list(h1grp = "High")), list(list(h1grp = "Medium")))),
    rbindlist(lapply(0:1, function(dm) rbindlist(lapply(c("High", "Medium"), function(hv)
      cbind(regime = paste0("level ", hv, " ", ifelse(dm == 1, "Dem", "Aut")),
            contrast(fit, d, list(list(h1grp = hv, dem = dm))))))))
  )
  rr <- rbind(
    cbind(regime = "Autocracy", ratio(fit, d, hi(0), me(0))),
    cbind(regime = "Democracy", ratio(fit, d, hi(1), me(1))),
    cbind(regime = "Dem / Aut (ratio of ratios)", ratio(fit, d, hi(1), me(1), hi(0), me(0))),
    cbind(regime = "Pooled (no interaction)",
          ratio(fitp, d, list(h1grp = "High"), list(h1grp = "Medium"))))
  list(pp = pp, rr = rr)
}

# log ratio and gap with gradients (for joint Wald tests)
lr_grad <- function(fit, d, num, den) {
  a <- standardized(fit, d, num); b <- standardized(fit, d, den)
  list(est = log(a$p) - log(b$p), g = a$grad / a$p - b$grad / b$p)
}
gap_grad <- function(fit, d, num, den) {
  a <- standardized(fit, d, num); b <- standardized(fit, d, den)
  list(est = a$p - b$p, g = a$grad - b$grad)
}
# Wald test that a set of estimates (with gradients) are all equal
wald_equal <- function(items, V) {
  est <- sapply(items, `[[`, "est"); G <- t(sapply(items, `[[`, "g"))
  S <- G %*% V %*% t(G)
  C <- cbind(-1, diag(length(est) - 1))
  W <- as.numeric(t(C %*% est) %*% solve(C %*% S %*% t(C)) %*% (C %*% est))
  data.table(chi2 = W, df = length(est) - 1, p = 1 - pchisq(W, length(est) - 1))
}


# -----------------------------------------------------------------------------
# 5. Audit of the analytic sample
# -----------------------------------------------------------------------------
d    <- sample_pp(pp_pop)                            # main specification
per_pid <- d[, .N, by = pid]

# sample flow for the main specification
flow_step <- function(x, label) data.table(step = label, rows = nrow(x), persons = uniqueN(x$pid),
                                           countries = uniqueN(x$country_isocode),
                                           accession_rows = sum(x$y15, na.rm = TRUE),
                                           future_leaders = uniqueN(x[y15 == 1]$pid))
pyrs <- w[POP_MASK & leader == 0 & !is.na(pid)]
pyrs <- merge(pyrs[, .(pid, year)], first_leader, by = "pid", all.x = TRUE)
f0 <- pp_pop
f1 <- f0[eligible15 == TRUE & t0 >= FIRST_COHORT]
f2 <- f1[!is.na(dem)]
f3 <- f2[fullcov15 == TRUE]
f4 <- f3[!overlaps_rotating(country_isocode, t0, 15)]
f5 <- f4[!is.na(female) & !is.na(n_minister)]
flow <- rbind(
  data.table(step = "WhoGov individual rows (all positions, all years)", rows = nrow(w),
             persons = NA, countries = uniqueN(w$country_isocode), accession_rows = NA, future_leaders = NA),
  data.table(step = "  of which rows without a name (cannot be followed)", rows = sum(is.na(w$pid)),
             persons = NA, countries = NA, accession_rows = NA, future_leaders = NA),
  data.table(step = "Person-years in population, not leader that year", rows = nrow(pyrs),
             persons = uniqueN(pyrs$pid), countries = NA, accession_rows = NA, future_leaders = NA),
  data.table(step = "  of which at or after the person's first leadership (dropped)",
             rows = pyrs[!is.na(first_leader) & year >= first_leader, .N],
             persons = NA, countries = NA, accession_rows = NA, future_leaders = NA),
  flow_step(f0, "Person-portfolio rows (all entry years)"),
  flow_step(f1, paste0("Entry year ", FIRST_COHORT, "–", LAST_YEAR - 15, " (15-year window observable)")),
  flow_step(f2, "Regime known at entry"),
  flow_step(f3, "Country covered every year of the window"),
  flow_step(f4, "Window does not overlap a rotating collective presidency"),
  flow_step(f5, "Gender and cabinet size known (analytic sample)"))
fwrite(flow, file.path(OUT_SUP, "audit_sample_flow.csv"))
stopifnot(nrow(f5) == nrow(d), sum(f5$y15) == sum(d$y))

audit <- list(
  main_specification                     = "full-rank portfolio holders (flag or core classification), rotating presidencies excluded",
  entry_years_considered                 = paste0(FIRST_COHORT, "-", LAST_YEAR),
  entry_cohorts                          = paste0(min(d$t0), "-", max(d$t0)),
  analytic_rows                          = nrow(d),
  analytic_persons                       = uniqueN(d$pid),
  analytic_countries                     = uniqueN(d$country),
  accession_rows                         = sum(d$y),
  future_leaders                         = uniqueN(d[y == 1]$pid),
  share_rows_democracy                   = mean(d$dem),
  share_left_censored_rows               = mean(d$left_censored),
  share_died_without_accession           = mean(d$died15),
  share_female                           = mean(d$female),
  share_age_missing                      = mean(is.na(d$age)),
  mean_portfolios_per_person             = mean(per_pid$N),
  share_persons_multi_portfolio          = mean(per_pid$N > 1),
  regime_category_counts                 = as.list(table(d$system_category))
)
write_kv(audit, file.path(OUT_SUP, "audit_summary.csv"))
fwrite(per_pid[, .(n_persons = .N), by = .(portfolios = N)][order(portfolios)],
       file.path(OUT_SUP, "audit_portfolios_per_person.csv"))
fwrite(dcast(d[, .(rows = .N, persons = uniqueN(pid), accessions = sum(y)), by = .(group, dem)],
             group ~ dem, value.var = c("rows", "persons", "accessions")),
       file.path(OUT_SUP, "audit_counts_group_regime.csv"))

# what the population rule adds to the minister flag, by group and regime
add_cmp <- merge(sample_pp(pp_flag)[, .(rows_minister_only = .N, acc_minister_only = sum(y)), by = .(group, dem)],
                 d[, .(rows_main = .N, acc_main = sum(y)), by = .(group, dem)], by = c("group", "dem"))
add_cmp[, `:=`(rows_added = rows_main - rows_minister_only, acc_added = acc_main - acc_minister_only)]
fwrite(add_cmp[order(dem, group)], file.path(OUT_SUP, "audit_population_rule_additions.csv"))
added_positions <- w[RULE_MASK & !FLAG_MASK & !is.na(pid) & leader == 0 & !is.na(portfolio_1),
                     .N, by = .(classification, position)][order(-N)]
fwrite(added_positions, file.path(OUT_SUP, "audit_population_rule_positions.csv"))
fwrite(rot_summary, file.path(OUT_SUP, "audit_rotating_rule_check.csv"))


# -----------------------------------------------------------------------------
# 6. Descriptive rates
# -----------------------------------------------------------------------------
d[, group_chr := as.character(group)]
desc <- rate_table(d, c("group_chr", "dem"))
setnames(desc, "group_chr", "group")
desc[, regime := regime_label(dem)]
fwrite(desc, file.path(OUT_SUP, "desc_group_regime.csv"))
fwrite(rate_table(d, c("tier", "dem")), file.path(OUT_SUP, "desc_tier_regime.csv"))
desc_all <- rate_table(d, c("portfolio", "dem"))
desc_all <- merge(desc_all, unique(d[, .(portfolio, prestige = tier)], by = "portfolio"), by = "portfolio")
fwrite(desc_all, file.path(OUT_SUP, "desc_all_portfolios.csv"))
fwrite(rate_table(d[, all := "all"], c("all", "dem")), file.path(OUT_SUP, "desc_overall.csv"))


# -----------------------------------------------------------------------------
# 7. Main logit models: hierarchy (H1) and regime heterogeneity
# -----------------------------------------------------------------------------
r_main <- fit_logit(main_formula(), d)
coefs  <- clustered_table(r_main)
fwrite(coefs[!grepl("^factor\\(cohort5\\)", term)], file.path(OUT_SUP, "logit_main_coefs.csv"))
# Exponentiated portfolio x democracy coefficients (ratios of odds ratios),
# cited in Section 4.6 next to the ratios of risk ratios
fwrite(coefs[grepl("^group.*:dem$", term), .(term, coef, ratio_of_odds_ratios = exp(coef))],
       file.path(OUT_SUP, "odds_ratios_interactions.csv"))

pred <- rbindlist(lapply(GROUPS, function(g) rbindlist(lapply(0:1, function(dm)
  cbind(group = g, regime = regime_label(dm), contrast(r_main, d, list(list(group = g, dem = dm))))))))
fwrite(pred, file.path(OUT_SUP, "pred_main.csv"))

gap_main <- gaps(r_main, d)
fwrite(gap_main, file.path(OUT_SUP, "gaps_main.csv"))
rr <- ratios_tbl(r_main, d)
fwrite(rr, file.path(OUT_SUP, "ratios_main.csv"))

# H1 against other medium-prestige portfolios, both scales
r_h1m  <- fit_logit(h1m_formula(), d)
r_h1mp <- fit_logit(h1mp_formula(), d)
h1m <- h1_tables(r_h1m, r_h1mp, d)
fwrite(h1m$pp, file.path(OUT_SUP, "h1_vs_medium_pp.csv"))
fwrite(h1m$rr, file.path(OUT_SUP, "h1_vs_medium_ratios.csv"))

# H1 with all other portfolios as the reference (high vs. all other)
r_h1  <- fit_logit(h1_formula(), d)
r_h1p <- fit_logit(h1p_formula(), d)
h1_all <- rbind(
  cbind(regime = "Autocracy", contrast(r_h1, d, list(list(high = 1, dem = 0)), list(list(high = 0, dem = 0)))),
  cbind(regime = "Democracy", contrast(r_h1, d, list(list(high = 1, dem = 1)), list(list(high = 0, dem = 1)))),
  cbind(regime = "Dem minus Aut (DiD)",
        contrast(r_h1, d, list(list(high = 1, dem = 1), list(high = 0, dem = 0)),
                          list(list(high = 0, dem = 1), list(high = 1, dem = 0)))),
  cbind(regime = "Pooled (no interaction)", contrast(r_h1p, d, list(list(high = 1)), list(list(high = 0)))))
fwrite(h1_all, file.path(OUT_SUP, "h1_vs_all_other.csv"))


model_info <- list(main_n = nobs(r_main), main_events = sum(d$y), main_clusters = uniqueN(d$country),
                   main_pseudo_r2 = 1 - r_main$deviance / r_main$null.deviance)


# -----------------------------------------------------------------------------
# 8. Robustness checks
# -----------------------------------------------------------------------------
lc_years <- lead_cy[change == TRUE, .(years = list(year)), by = country_isocode]
lc_list  <- setNames(lc_years$years, lc_years$country_isocode)
succession_changes <- function(df, h) {
  mapply(function(iso, t) { yy <- lc_list[[iso]]; if (is.null(yy)) 0L else sum(yy > t & yy <= t + h) },
         df$country_isocode, df$t0, USE.NAMES = FALSE)
}

summarize_spec <- function(label, fit, dd, fit_h1p, interpretable = TRUE, note = "") {
  gp  <- gaps(fit, dd, groups = G4)
  rt  <- ratios_tbl(fit, dd, groups = G4)
  out <- list(spec = label, n = nobs(fit), events = sum(dd$y), clusters = uniqueN(dd$country),
              interpretable = interpretable, note = note)
  for (i in seq_len(nrow(gp))) {
    k <- paste0(gp$group[i], "|", gp$regime[i])
    out[[k]] <- gp$est[i]; out[[paste0(k, "|lo")]] <- gp$lo[i]
    out[[paste0(k, "|hi")]] <- gp$hi[i]; out[[paste0(k, "|p")]] <- gp$p[i]
  }
  for (i in seq_len(nrow(rt))) {
    k <- paste0(rt$group[i], "|RR ", rt$regime[i])
    out[[k]] <- rt$est[i]; out[[paste0(k, "|lo")]] <- rt$lo[i]
    out[[paste0(k, "|hi")]] <- rt$hi[i]; out[[paste0(k, "|p")]] <- rt$p[i]
  }
  ch <- contrast(fit_h1p, dd, list(list(h1grp = "High")), list(list(h1grp = "Medium")))
  out[["High vs medium|pooled"]] <- ch$est; out[["High vs medium|pooled|lo"]] <- ch$lo
  out[["High vs medium|pooled|hi"]] <- ch$hi; out[["High vs medium|pooled|p"]] <- ch$p
  as.data.table(out, check.names = FALSE)
}

# Same columns as summarize_spec(), for specifications whose comparison is not
# "portfolio group vs. REF": num(g, dm) and den(g, dm) return the standardized
# probability and its gradient (the list given by standardized()) for the
# portfolio and for its comparison in regime dm. No pooled H1 contrast.
spec_row <- function(label, fit, dd, num, den, interpretable = TRUE, note = "", groups = G4) {
  V <- fit$vc
  lin <- function(e, g) { se <- sqrt(as.numeric(t(g) %*% V %*% g))
    c(e, e - 1.96 * se, e + 1.96 * se, 2 * (1 - pnorm(abs(e / se)))) }
  lg  <- function(l, g) { se <- sqrt(as.numeric(t(g) %*% V %*% g))
    c(exp(l), exp(l - 1.96 * se), exp(l + 1.96 * se), 2 * (1 - pnorm(abs(l / se)))) }
  out <- list(spec = label, n = nobs(fit), events = sum(dd$y), clusters = uniqueN(dd$country),
              interpretable = interpretable, note = note)
  put <- function(k, v) { out[[k]] <<- v[1]; out[[paste0(k, "|lo")]] <<- v[2]
    out[[paste0(k, "|hi")]] <<- v[3]; out[[paste0(k, "|p")]] <<- v[4] }
  for (g in groups) {
    a1 <- num(g, 0); a0 <- den(g, 0); b1 <- num(g, 1); b0 <- den(g, 1)
    put(paste0(g, "|Autocracy"), lin(a1$p - a0$p, a1$grad - a0$grad))
    put(paste0(g, "|Democracy"), lin(b1$p - b0$p, b1$grad - b0$grad))
    put(paste0(g, "|Dem minus Aut (DiD)"), lin((b1$p - b0$p) - (a1$p - a0$p), (b1$grad - b0$grad) - (a1$grad - a0$grad)))
    la <- log(a1$p) - log(a0$p); ga <- a1$grad / a1$p - a0$grad / a0$p
    lb <- log(b1$p) - log(b0$p); gb <- b1$grad / b1$p - b0$grad / b0$p
    put(paste0(g, "|RR Autocracy"), lg(la, ga))
    put(paste0(g, "|RR Democracy"), lg(lb, gb))
    put(paste0(g, "|RR Dem / Aut (ratio of ratios)"), lg(lb - la, gb - ga))
  }
  as.data.table(out, check.names = FALSE)
}

MAIN_LABEL <- "Main: 15 years"
rob <- list()

# Standardized probability of the comparison group in each regime, with a
# delta-method interval (same formula as contrast()), stored next to each row
# of robustness.csv. `den(dm)` returns the list given by standardized().
REFLVL <- list()
ref_level <- function(fit, dd, den = function(dm) standardized(fit, dd, list(group = REF, dem = dm))) {
  out <- list()
  for (dm in 0:1) {
    r <- den(dm); se <- sqrt(as.numeric(t(r$grad) %*% fit$vc %*% r$grad))
    k <- paste0("Reference|", regime_label(dm), "|level")
    out[[k]] <- r$p; out[[paste0(k, "|lo")]] <- r$p - 1.96 * se; out[[paste0(k, "|hi")]] <- r$p + 1.96 * se
  }
  as.data.table(out, check.names = FALSE)
}
aliased_note <- function(fit) { a <- names(coef(fit))[is.na(coef(fit))]
  if (length(a)) paste("aliased (constant in this sample):", paste(a, collapse = ", ")) else "" }

# --- horizon, sample rules and population -----------------------------------
specs <- list(
  list(MAIN_LABEL,                                         list(pp = pp_pop, h = 15)),
  list("10-year horizon",                                  list(pp = pp_pop, h = 10)),
  list("5-year horizon",                                   list(pp = pp_pop, h = 5)),
  list("Excl. persons present in first covered year",      list(pp = pp_pop, h = 15, exclude_lc = TRUE)),
  list("First portfolio of the career only",               list(pp = pp_pop_first, h = 15)),
  list("Later portfolios of the career only",              list(pp = pp_pop_later, h = 15)),
  list("Rotating presidencies included",                   list(pp = pp_pop, h = 15, drop_rotating = FALSE))
)
for (s in specs) {
  dd <- do.call(sample_pp, s[[2]])
  fit_s <- fit_logit(main_formula(), dd)
  rob[[s[[1]]]] <- summarize_spec(s[[1]], fit_s, dd, fit_logit(h1mp_formula(), dd), note = aliased_note(fit_s))
  REFLVL[[s[[1]]]] <- ref_level(fit_s, dd)
  cat("done", s[[1]], "\n")
}

d_base <- sample_pp(pp_pop)                         # main sample, as in Section 7

# --- reference group --------------------------------------------------------
# (i) all other portfolios (medium, low and unclassified) as one reference
dd <- copy(d_base)
dd[, group := relevel(factor(fifelse(group %in% G4, as.character(group), "All other"), levels = c(G4, "All other")), ref = "All other")]
r_refall <- fit_logit(main_formula(), dd)
REFALL_LABEL <- "Reference: all other portfolios"
rob[[REFALL_LABEL]] <- spec_row(REFALL_LABEL, r_refall, dd,
  num = function(g, dm) standardized(r_refall, dd, list(group = g, dem = dm)),
  den = function(g, dm) standardized(r_refall, dd, list(group = "All other", dem = dm)))
REFLVL[[REFALL_LABEL]] <- ref_level(r_refall, dd, function(dm) standardized(r_refall, dd, list(group = "All other", dem = dm)))

# (ii) median other medium-prestige category as the reference. Each category of
# the pooled reference group gets its own term and interaction with regime; the
# reference is the median of their standardized probabilities in each regime
# (mean of the two middle categories when their number is even). The interval
# treats the identity of the median category as fixed.
dd <- copy(d_base)
MEDCATS <- sort(unique(dd[group == REF]$portfolio))
big <- dd[group == REF, .N, by = portfolio][order(-N)]$portfolio[1]
dd[, group := relevel(factor(fifelse(group == REF, portfolio, as.character(group))), ref = big)]
r_refmed <- fit_logit(main_formula(), dd)
cat_pred <- lapply(0:1, function(dm) lapply(MEDCATS, function(cc) standardized(r_refmed, dd, list(group = cc, dem = dm))))
med_ref <- lapply(1:2, function(i) {
  p <- sapply(cat_pred[[i]], `[[`, "p"); o <- order(p); k <- length(p)
  idx <- if (k %% 2 == 1) o[(k + 1) / 2] else o[k / 2 + 0:1]
  list(p = mean(p[idx]), grad = Reduce(`+`, lapply(cat_pred[[i]][idx], `[[`, "grad")) / length(idx), cats = MEDCATS[idx])
})
REFMED_LABEL <- "Reference: median other medium-prestige category"
rob[[REFMED_LABEL]] <- spec_row(REFMED_LABEL, r_refmed, dd,
  num = function(g, dm) standardized(r_refmed, dd, list(group = g, dem = dm)),
  den = function(g, dm) med_ref[[dm + 1]][c("p", "grad")],
  note = paste0("median category: autocracy = ", paste(med_ref[[1]]$cats, collapse = " / "),
                "; democracy = ", paste(med_ref[[2]]$cats, collapse = " / ")))
REFLVL[[REFMED_LABEL]] <- ref_level(r_refmed, dd, function(dm) med_ref[[dm + 1]][c("p", "grad")])
# the categories behind the pooled reference group: raw rate and standardized
# probability by regime, next to the pooled reference
raw_ref <- d_base[group == REF, .(holders = .N, accessions = sum(y), raw_rate = mean(y)), by = dem]
ref_cats <- rbindlist(lapply(0:1, function(dm) data.table(
  portfolio = MEDCATS, regime = regime_label(dm),
  holders = sapply(MEDCATS, function(cc) d_base[portfolio == cc & dem == dm, .N]),
  accessions = sapply(MEDCATS, function(cc) d_base[portfolio == cc & dem == dm, sum(y)]),
  standardized_probability = sapply(cat_pred[[dm + 1]], `[[`, "p"),
  pooled_reference_raw_rate = raw_ref[dem == dm]$raw_rate,
  pooled_reference_standardized = pred[group == REF & regime == regime_label(dm)]$est,
  median_category_standardized = med_ref[[dm + 1]]$p)))
ref_cats[, raw_rate := accessions / holders]
ref_cats[, above_pooled_raw := raw_rate > pooled_reference_raw_rate]
fwrite(ref_cats[order(regime, -raw_rate)], file.path(OUT_SUP, "reference_group_categories.csv"))

# --- succession openings ----------------------------------------------------
# Control for the number of openings at the top: leadership turnover before
# entry, i.e. changes of leader in the ten years up to and including t0
# (year-to-year transitions t0-10 -> t0-9 ... t0-1 -> t0), with the number of
# those transitions observed in WhoGov as a second term, because entries in a
# country's first covered years have a shorter history. Nothing observed after
# t0 enters the model. The counts of leadership changes inside the 15-year
# window (own accession not counted) are only described, in
# succession_opportunities.csv (Section 5.1 of the article).
own_acc <- lead_cy[change == TRUE & !is.na(pid), .(pid, first_leader = year, own_change = 1L)]
lead_obs <- lead_cy[, .(obs_years = list(year[-1])), by = country_isocode]   # years with an observed transition
obs_list <- setNames(lead_obs$obs_years, lead_obs$country_isocode)
prior_counts <- function(df, k = 10) {
  ch <- mapply(function(iso, t) { yy <- lc_list[[iso]]; if (is.null(yy)) 0L else sum(yy > t - k & yy <= t) },
               df$country_isocode, df$t0, USE.NAMES = FALSE)
  ob <- mapply(function(iso, t) { yy <- obs_list[[iso]]; if (is.null(yy)) 0L else sum(yy > t - k & yy <= t) },
               df$country_isocode, df$t0, USE.NAMES = FALSE)
  list(changes = ch, observed = ob)
}
dd <- copy(d_base)
dd[, nchanges_window := succession_changes(dd, 15)]
dd <- merge(dd, own_acc, by = c("pid", "first_leader"), all.x = TRUE, sort = FALSE)
dd[is.na(own_change) | y == 0, own_change := 0L]
dd[, nchanges_other := nchanges_window - own_change]
pc <- prior_counts(dd); dd[, `:=`(prior_changes = pc$changes, prior_obs_years = pc$observed)]
OPEN1_LABEL <- "+ leadership turnover in 10 years before entry"
r_prior <- fit_logit(main_formula("+ prior_changes + prior_obs_years"), dd)
rob[[OPEN1_LABEL]] <- summarize_spec(OPEN1_LABEL, r_prior, dd,
  fit_logit(h1mp_formula("+ prior_changes + prior_obs_years"), dd),
  note = "changes of leader in t0-9 ... t0, with the number of observed transitions")
REFLVL[[OPEN1_LABEL]] <- ref_level(r_prior, dd)
d_open <- dd
fwrite(rbind(
  dd[, .(measure = "changes in window (all)", mean = mean(nchanges_window), median = as.numeric(median(nchanges_window)),
         share_zero = mean(nchanges_window == 0)), by = .(dem = regime_label(dem))],
  dd[, .(measure = "changes in window, own accession not counted", mean = mean(nchanges_other),
         median = as.numeric(median(nchanges_other)), share_zero = mean(nchanges_other == 0)), by = .(dem = regime_label(dem))],
  dd[, .(measure = "changes in 10 years before entry", mean = mean(prior_changes),
         median = as.numeric(median(prior_changes)), share_zero = mean(prior_changes == 0)), by = .(dem = regime_label(dem))],
  dd[, .(measure = "observed transitions in 10 years before entry", mean = mean(prior_obs_years),
         median = as.numeric(median(prior_obs_years)), share_zero = mean(prior_obs_years == 0)), by = .(dem = regime_label(dem))]
)[order(measure, dem)], file.path(OUT_SUP, "succession_opportunities.csv"))
open_coef <- clustered_table(r_prior)[term %in% c("prior_changes", "prior_obs_years")]
fwrite(open_coef, file.path(OUT_SUP, "openings_prior_turnover_coefs.csv"))

# --- age at entry -----------------------------------------------------------
# Birth year is missing for many rows and almost never for future leaders, so a
# model on all rows with a known age selects on the outcome. The sensitivity
# check keeps only countries where birth year is known for at least AGE_COVER
# of the rows, where that selection is negligible, and adds age and age squared.
AGE_COVER <- 0.90
age_c <- d_base[, .(known = mean(!is.na(age)), rows = .N), by = country]
d_age <- d_base[country %in% age_c[known >= AGE_COVER]$country & !is.na(age) & age >= 18 & age <= 95]
AGE_LABEL <- "Age + age² (countries with ≥ 90% of birth years)"
r_age <- fit_logit(main_formula("+ age + I(age^2)"), d_age)
rob[[AGE_LABEL]] <- summarize_spec(AGE_LABEL, r_age, d_age, fit_logit(h1mp_formula("+ age + I(age^2)"), d_age),
  note = paste("covered subsample;", aliased_note(r_age)))
REFLVL[[AGE_LABEL]] <- ref_level(r_age, d_age)
# Companion row: the same covered subsample without the age terms, so that
# the age row can be read as "age added" rather than "sample changed"
AGE0_LABEL <- "Same 56 countries, no age"
r_age0 <- fit_logit(main_formula(), d_age)
rob[[AGE0_LABEL]] <- summarize_spec(AGE0_LABEL, r_age0, d_age, fit_logit(h1mp_formula(), d_age),
  note = paste("covered subsample of the age row, no age terms;", aliased_note(r_age0)))
REFLVL[[AGE0_LABEL]] <- ref_level(r_age0, d_age)
age_cov <- list(age_cover_threshold = AGE_COVER, age_countries = uniqueN(d_age$country),
                age_countries_by_regime = as.list(d_age[, uniqueN(country), by = dem][order(dem), setNames(V1, regime_label(dem))]),
                age_rows = nrow(d_age), age_rows_by_regime = as.list(d_age[, .N, by = dem][order(dem), setNames(N, regime_label(dem))]),
                age_events = sum(d_age$y),
                age_events_by_regime = as.list(d_age[, sum(y), by = dem][order(dem), setNames(V1, regime_label(dem))]),
                age_share_of_main_rows = nrow(d_age) / nrow(d_base),
                age_known_share_in_kept_countries = d_base[country %in% age_c[known >= AGE_COVER]$country, mean(!is.na(age))])

# --- controls and weights ---------------------------------------------------
dd <- copy(d_base)
r_noc <- fit_logit(y ~ group * dem, dd)
rob[["No controls"]] <- summarize_spec("No controls",
  r_noc, dd, fit_logit(y ~ h1grp + dem, dd))
REFLVL[["No controls"]] <- ref_level(r_noc, dd)

# person weights 1/k and equal country weights
dd <- copy(d_base); dd[, k := .N, by = pid]
r_pw <- fit_logit(main_formula(), dd, wts = 1 / dd$k)
rob[["Person weights (1/k portfolios)"]] <- summarize_spec("Person weights (1/k portfolios)",
  r_pw, dd, fit_logit(h1mp_formula(), dd, wts = 1 / dd$k),
  note = "weighted pseudo-likelihood; standardized predictions weighted")
REFLVL[["Person weights (1/k portfolios)"]] <- ref_level(r_pw, dd)
dd <- copy(d_base); dd[, nc := .N, by = country]
r_cw <- fit_logit(main_formula(), dd, wts = 1 / dd$nc)
rob[["Equal country weights"]] <- summarize_spec("Equal country weights",
  r_cw, dd, fit_logit(h1mp_formula(), dd, wts = 1 / dd$nc),
  note = "weighted pseudo-likelihood; standardized predictions weighted")
REFLVL[["Equal country weights"]] <- ref_level(r_cw, dd)

# country fixed effects: logit with country dummies; countries without any
# accession are perfectly predicted and dropped before estimation
dd  <- copy(d_base)
keep_c <- dd[, .(acc = sum(y)), by = country][acc > 0]$country
ddf <- dd[country %in% keep_c]
fe_note <- sprintf("glm logit with country dummies; %d of %d countries dropped (no accession), %d rows dropped",
                   uniqueN(dd$country) - length(keep_c), uniqueN(dd$country), nrow(dd) - nrow(ddf))
r_fe <- fit_logit(main_formula("+ factor(country)"), ddf)
rob[["Country fixed effects"]] <- summarize_spec("Country fixed effects", r_fe, ddf,
  fit_logit(h1mp_formula("+ factor(country)"), ddf), note = fe_note)
REFLVL[["Country fixed effects"]] <- ref_level(r_fe, ddf)
fe_diag <- list(note = fe_note, max_abs_coef = max(abs(coef(r_fe)), na.rm = TRUE),
                countries_dropped = uniqueN(dd$country) - length(keep_c), rows_dropped = nrow(dd) - nrow(ddf),
                countries_total = uniqueN(dd$country),
                reference_level_autocracy_main = REFLVL[[MAIN_LABEL]][["Reference|Autocracy|level"]],
                reference_level_autocracy_fe = REFLVL[["Country fixed effects"]][["Reference|Autocracy|level"]],
                reference_level_democracy_main = REFLVL[[MAIN_LABEL]][["Reference|Democracy|level"]],
                reference_level_democracy_fe = REFLVL[["Country fixed effects"]][["Reference|Democracy|level"]],
                n_na_coef = sum(is.na(coef(r_fe))), converged = r_fe$converged,
                countries_kept = length(keep_c),
                countries_kept_by_regime = as.list(ddf[, uniqueN(country), by = dem][, setNames(V1, regime_label(dem))]),
                countries_with_both_regimes = ddf[, uniqueN(dem), by = country][V1 == 2, .N])
write_kv(fe_diag, file.path(OUT_SUP, "fixed_effects_diagnostics.csv"))

# --- person-level model -----------------------------------------------------
# Person-portfolio groups overlap (one person, several rows). Here each person
# has one row, dated to the first portfolio of the career, with one indicator
# per portfolio group for having entered it by the end of the 15-year window
# (and before any accession, as in the main design). A person with no indicator
# set held other medium-prestige portfolios only. The contrast for a portfolio
# compares everyone as holder with everyone as non-holder, other holdings as
# observed. Portfolios entered after the first one are observed only for people
# who were not yet leader, so the indicators depend on the follow-up and this is
# a different design that measures the overlap, not an adjustment of the main
# estimate. People whose first-portfolio row fails a sample rule are dropped;
# person_level_audit.csv reconciles the counts with the main sample.
dp <- unique(sample_pp(pp_pop_first), by = "pid")
hold <- merge(pp_pop[pid %in% dp$pid, .(pid, hgroup = group, ht0 = t0)], dp[, .(pid, ft0 = t0)], by = "pid")[ht0 <= ft0 + 15]
EVER <- c("Finance" = "ever_finance", "Defense" = "ever_defence", "Foreign affairs" = "ever_foreign",
          "Interior" = "ever_interior", "Low-prestige" = "ever_low", 'Unclassified ("Other")' = "ever_unclassified")
for (g in names(EVER)) dp[, (EVER[[g]]) := as.integer(pid %in% hold[hgroup == g]$pid)]
r_person <- fit_logit(as.formula(paste("y ~ (", paste(EVER, collapse = " + "),
                                       ") * dem + female + prior_min_years + cab10 + factor(cohort5)")), dp)
PERSON_LABEL <- "Person-level model (one row per person)"
rob[[PERSON_LABEL]] <- spec_row(PERSON_LABEL, r_person, dp,
  num = function(g, dm) standardized(r_person, dp, setNames(list(1, dm), c(EVER[[g]], "dem"))),
  den = function(g, dm) standardized(r_person, dp, setNames(list(0, dm), c(EVER[[g]], "dem"))),
  interpretable = FALSE,   # different design, indicators depend on the follow-up
  note = "contrast: ever held the portfolio vs. not, other holdings as observed")
fwrite(dp[, c(list(persons = .N, accessions = sum(y)), lapply(.SD, sum)), by = .(regime = regime_label(dem)),
          .SDcols = unname(EVER)][order(regime)], file.path(OUT_SUP, "person_level_counts.csv"))
# where the main sample's future leaders go in the person-level design
main_fl   <- unique(d_base[y == 1]$pid)
pl_drop   <- setdiff(unique(d_base$pid), dp$pid)            # first-portfolio row fails a sample rule
pl_late   <- intersect(main_fl, dp[y == 0]$pid)             # accede > 15 years after the first portfolio
pl_fl_drp <- intersect(main_fl, pl_drop)
person_audit <- data.table(
  item = c("main sample: people", "main sample: future leaders (accession rows)",
           "person-level model: people (rows)", "person-level model: accessions",
           "people of the main sample dropped (first-portfolio row fails a sample rule)",
           "future leaders dropped (first-portfolio row fails a sample rule)",
           "future leaders kept who accede more than 15 years after their first portfolio",
           "future leaders counted as accessions in both designs"),
  value = c(uniqueN(d_base$pid), length(main_fl), nrow(dp), sum(dp$y), length(pl_drop),
            length(pl_fl_drp), length(pl_late), length(intersect(main_fl, dp[y == 1]$pid))))
fwrite(person_audit, file.path(OUT_SUP, "person_level_audit.csv"))

# --- first versus later portfolios of the career ----------------------------
# One model on the main sample in which the portfolio x regime terms also
# interact with career stage (later = the portfolio was entered after the
# person's first portfolio). Defence risk ratio in autocracies at each stage
# and the ratio of the two (first / later), delta method.
d_stage <- copy(d_base); d_stage[, later := as.integer(t0 > first_t0)]
r_stage <- fit_logit(as.formula(paste("y ~ group * dem * later +", CTRL)), d_stage)
DA <- function(g, st) list(group = g, dem = 0, later = st)
stage_tbl <- rbind(
  cbind(quantity = "Defence risk ratio, autocracy, first portfolio", ratio(r_stage, d_stage, DA("Defense", 0), DA(REF, 0))),
  cbind(quantity = "Defence risk ratio, autocracy, later portfolios", ratio(r_stage, d_stage, DA("Defense", 1), DA(REF, 1))),
  cbind(quantity = "Ratio of ratios (first / later)",
        ratio(r_stage, d_stage, DA("Defense", 0), DA(REF, 0), DA("Defense", 1), DA(REF, 1))))
stage_tbl[, `:=`(n = nobs(r_stage), events = sum(d_stage$y), converged = r_stage$converged,
                 defence_aut_holders_first = d_stage[group == "Defense" & dem == 0 & later == 0, .N],
                 defence_aut_accessions_first = d_stage[group == "Defense" & dem == 0 & later == 0, sum(y)],
                 defence_aut_holders_later = d_stage[group == "Defense" & dem == 0 & later == 1, .N],
                 defence_aut_accessions_later = d_stage[group == "Defense" & dem == 0 & later == 1, sum(y)])]
fwrite(stage_tbl, file.path(OUT_SUP, "stage_defence_autocracy.csv"))

ROB_ALL <- c(MAIN_LABEL, "10-year horizon", "5-year horizon", "Excl. persons present in first covered year",
             "First portfolio of the career only", "Later portfolios of the career only",
             "Rotating presidencies included", REFALL_LABEL, REFMED_LABEL, OPEN1_LABEL, AGE_LABEL, AGE0_LABEL,
             "No controls", "Person weights (1/k portfolios)", "Equal country weights", "Country fixed effects",
             PERSON_LABEL)
# status of each row. figure4 = main specification and the alternatives plotted
# in Figure 4; companion = plotted under the age row; stage = first and later
# portfolios (one result, discussed in Section 6); design = person-level model
# (a different design, Table A3; Sections 4.7 and 5.3). `interpretable` is TRUE
# for the rows plotted in Figure 4.
STATUS <- c(setNames(rep("figure4", 13), c(MAIN_LABEL, "10-year horizon", "5-year horizon",
              "Excl. persons present in first covered year", "Rotating presidencies included",
              REFALL_LABEL, REFMED_LABEL, OPEN1_LABEL, AGE_LABEL, "No controls",
              "Person weights (1/k portfolios)", "Equal country weights", "Country fixed effects")),
            setNames("companion", AGE0_LABEL),
            setNames(rep("stage", 2), c("First portfolio of the career only", "Later portfolios of the career only")),
            setNames("design", PERSON_LABEL))
stopifnot(setequal(names(STATUS), ROB_ALL))
ROB_ORDER <- ROB_ALL[ROB_ALL %in% names(rob)]
stopifnot(setequal(ROB_ORDER, names(rob)), setequal(ROB_ORDER, ROB_ALL))
rob <- rbindlist(lapply(ROB_ORDER, function(k) {
  x <- rob[[k]]; x[, status := STATUS[[k]]]
  if (!is.null(REFLVL[[k]])) x <- cbind(x, REFLVL[[k]])
  x }), fill = TRUE)
rob[, interpretable := status %in% c("figure4", "companion")]
setcolorder(rob, c("spec", "status"))
fwrite(rob, file.path(OUT_SUP, "robustness.csv"))

# summary of Figure 4: the rows with interpretable == TRUE, without the main
# specification (alternatives and the companion of the age row), and the same
# without the companion; ranges cited in Sections 4.7 and 5.5
rng <- function(x, col) c(min = min(x[[col]]), max = max(x[[col]]))
summ <- function(alt, lab) {
  Q <- list(
    c("Defence ratio of ratios", "Defense|RR Dem / Aut (ratio of ratios)", 1),
    c("Defence ratio of ratios, upper bound", "Defense|RR Dem / Aut (ratio of ratios)|hi", 1),
    c("Finance ratio of ratios", "Finance|RR Dem / Aut (ratio of ratios)", 1),
    c("Finance ratio of ratios, lower bound", "Finance|RR Dem / Aut (ratio of ratios)|lo", 1),
    c("Defence DiD (pp)", "Defense|Dem minus Aut (DiD)", 100),
    c("Defence DiD upper bound (pp)", "Defense|Dem minus Aut (DiD)|hi", 100),
    c("Finance DiD (pp)", "Finance|Dem minus Aut (DiD)", 100),
    c("Finance DiD lower bound (pp)", "Finance|Dem minus Aut (DiD)|lo", 100))
  data.table(set = lab, quantity = vapply(Q, `[`, "", 1),
             min = vapply(Q, function(q) as.numeric(q[3]) * rng(alt, q[2])[1], 0),
             max = vapply(Q, function(q) as.numeric(q[3]) * rng(alt, q[2])[2], 0))
}
alt  <- rob[interpretable == TRUE & spec != MAIN_LABEL]
alt0 <- alt[spec != AGE0_LABEL]
rob_summary <- rbind(summ(alt,  sprintf("Figure 4 alternatives (%d rows, companion included)", nrow(alt))),
                     summ(alt0, sprintf("Figure 4 alternatives (%d rows, companion excluded)", nrow(alt0))))
r5s <- rob[interpretable == TRUE]
h1p <- r5s[!is.na(`High vs medium|pooled`)]
rob_summary <- rbind(rob_summary,
  data.table(set = sprintf("Figure 4 rows with a pooled H1 term (%d of %d)", nrow(h1p), nrow(r5s)),
             quantity = c("High vs medium pooled (pp)", "High vs medium pooled, largest p"),
             min = c(100 * min(h1p$`High vs medium|pooled`), min(h1p$`High vs medium|pooled|p`)),
             max = c(100 * max(h1p$`High vs medium|pooled`), max(h1p$`High vs medium|pooled|p`))))
fwrite(rob_summary, file.path(OUT_SUP, "robustness_summary.csv"))
# row-by-row flags for the sentences of Section 5.5
fwrite(r5s[, .(spec, status, n, events,
               finance_pp_excludes_zero = `Finance|Dem minus Aut (DiD)|lo` > 0 | `Finance|Dem minus Aut (DiD)|hi` < 0,
               finance_pp_p = `Finance|Dem minus Aut (DiD)|p`,
               defence_pp_excludes_zero = `Defense|Dem minus Aut (DiD)|lo` > 0 | `Defense|Dem minus Aut (DiD)|hi` < 0,
               finance_rr_interval_contains_1 = `Finance|RR Dem / Aut (ratio of ratios)|lo` <= 1 & `Finance|RR Dem / Aut (ratio of ratios)|hi` >= 1,
               defence_rr_interval_below_1 = `Defense|RR Dem / Aut (ratio of ratios)|hi` < 1,
               has_pooled_h1 = !is.na(`High vs medium|pooled`))],
       file.path(OUT_SUP, "robustness_flags.csv"))

# Women x Defence: count the cell before estimating anything
wd <- d_base[group == "Defense", .(holders = .N, accessions = sum(y)),
             by = .(regime = regime_label(dem), gender = fifelse(female == 1, "Women", "Men"))][order(gender, regime)]
fwrite(wd, file.path(OUT_SUP, "women_defence_cell.csv"))
wd_acc <- wd[gender == "Women", sum(accessions)]
write_kv(list(women_defence_holders = wd[gender == "Women", sum(holders)], women_defence_accessions = wd_acc,
              threshold = 10, estimated = wd_acc >= 10,
              decision = if (wd_acc >= 10) "estimate interaction" else "fewer than 10 accessions: no model estimated"),
         file.path(OUT_SUP, "women_defence_cell_decision.csv"))

# --- leave-one-country-out (optional, not reported in the article) -----------
# Defence ratio of ratios re-estimated without each country that has at least
# one autocratic Defence accession. The 15 countries with the most such
# accessions (ties broken by country code) are flagged in column top15: only
# three countries have two, so that list is mostly a tie-break.
if (RUN_LOO) {
  loo_c <- d_base[group == "Defense" & dem == 0, .(acc = sum(y)), by = country][acc > 0][order(-acc, country)]
  loo_c[, top15 := seq_len(.N) <= 15]
  loo <- rbindlist(lapply(seq_len(nrow(loo_c)), function(i) {
    cc <- loo_c$country[i]; dl <- d_base[country != cc]
    fl <- fit_logit(main_formula(), dl)
    rx <- ratio(fl, dl, list(group = "Defense", dem = 1), list(group = REF, dem = 1),
                list(group = "Defense", dem = 0), list(group = REF, dem = 0))
    cat("loo", cc, "\n")
    cbind(country_dropped = cc, defence_aut_accessions = loo_c$acc[i], top15 = loo_c$top15[i], n = nobs(fl), events = sum(dl$y),
          converged = fl$converged, rx)
  }))
  fwrite(loo, file.path(OUT_SUP, "loo_defence_ratio_of_ratios.csv"))
}


# -----------------------------------------------------------------------------
# 9. Regime subtypes
# -----------------------------------------------------------------------------
d <- sample_pp(pp_pop)
d[, group_chr := as.character(group)]
sub_raw <- rate_table(d[group_chr %in% c(G4, REF)], c("system_category", "group_chr"))
setnames(sub_raw, "group_chr", "group")
fwrite(sub_raw, file.path(OUT_SUP, "subtypes_raw_rates.csv"))

ds <- d[sub %in% SUB5]; ds[, sub := droplevels(sub)]
r_sub <- fit_logit(sub_formula(), ds)
sub_ct <- rbindlist(lapply(G4, function(g) rbindlist(lapply(SUB5, function(s) {
  ga <- contrast(r_sub, ds, list(list(group = g, sub = s)), list(list(group = REF, sub = s)))
  ra <- ratio(r_sub, ds, list(group = g, sub = s), list(group = REF, sub = s))
  data.table(group = g, subtype = s,
             gap = ga$est, gap_lo = ga$lo, gap_hi = ga$hi, gap_p = ga$p,
             rr = ra$est, rr_lo = ra$lo, rr_hi = ra$hi, rr_p = ra$p,
             events_portfolio = ds[group == g & sub == s, sum(y)], holders_portfolio = ds[group == g & sub == s, .N],
             ref_events = ds[group == REF & sub == s, sum(y)], ref_holders = ds[group == REF & sub == s, .N])
}))))
fwrite(sub_ct, file.path(OUT_SUP, "subtypes_model_contrasts.csv"))

DEM3 <- SUB5[1:3]
sub_tests <- rbindlist(lapply(G4, function(g) {
  lr <- function(ss) lapply(ss, function(s) lr_grad(r_sub, ds, list(group = g, sub = s), list(group = REF, sub = s)))
  gp <- function(ss) lapply(ss, function(s) gap_grad(r_sub, ds, list(group = g, sub = s), list(group = REF, sub = s)))
  rbind(cbind(group = g, test = "ratio equal across 5 subtypes",          wald_equal(lr(SUB5), r_sub$vc)),
        cbind(group = g, test = "ratio equal across 3 democratic subtypes", wald_equal(lr(DEM3), r_sub$vc)),
        cbind(group = g, test = "ratio: parliamentary = presidential",   wald_equal(lr(SUB5[c(1, 3)]), r_sub$vc)),
        cbind(group = g, test = "pp gap equal across 5 subtypes",         wald_equal(gp(SUB5), r_sub$vc)),
        cbind(group = g, test = "pp gap equal across 3 democratic subtypes", wald_equal(gp(DEM3), r_sub$vc)),
        cbind(group = g, test = "pp gap: parliamentary = presidential",  wald_equal(gp(SUB5[c(1, 3)]), r_sub$vc)))
}))
# post-hoc family of tests: Holm and Bonferroni adjustments across all of them
sub_tests[, `:=`(p_holm = p.adjust(p, "holm"), p_bonferroni = p.adjust(p, "bonferroni"))]
fwrite(sub_tests, file.path(OUT_SUP, "subtypes_wald_tests.csv"))

model_info$subtype_model <- list(n = nobs(r_sub), events = sum(ds$y), clusters = uniqueN(ds$country),
                                 royal_rows_excluded = d[sub == "Royal dictatorship", .N],
                                 royal_events_excluded = d[sub == "Royal dictatorship", sum(y)])

# --- interval check by simulation of the coefficients (optional, not reported) --
# Draws the coefficients from a normal distribution centred on the estimates,
# with the same country-clustered covariance matrix, recomputes the
# standardized probabilities for each draw and takes the 2.5th and 97.5th
# percentiles of the resulting ratio. This checks the delta-method (linear)
# approximation on the log scale, not the covariance estimator itself.
# The delta-method code above is not changed.
if (RUN_SIMCHECK) {
  design_X <- function(fit, d, settings) {          # same construction as standardized()
    nd <- copy(d)
    for (k in names(settings)) { v <- settings[[k]]; if (is.factor(d[[k]])) v <- factor(v, levels = levels(d[[k]])); nd[, (k) := v] }
    X <- model.matrix(delete.response(terms(fit)), nd, xlev = fit$xlevels)
    X[, names(coefs_ok(fit)), drop = FALSE]
  }
  sim_levels <- function(fit, d, settings_list, draws = SIM_DRAWS, chunk = 200) {
    b <- coefs_ok(fit); V <- fit$vc[names(b), names(b)]
    Bd <- MASS::mvrnorm(draws, b, V)
    Xs <- lapply(settings_list, function(s) design_X(fit, d, s))
    out <- matrix(NA_real_, draws, length(Xs))
    for (st in seq(1, draws, by = chunk)) {
      idx <- st:min(draws, st + chunk - 1)
      for (j in seq_along(Xs)) out[idx, j] <- colMeans(plogis(Xs[[j]] %*% t(Bd[idx, , drop = FALSE])))
    }
    colnames(out) <- names(settings_list); out
  }
  S <- function(g, dm) list(group = g, dem = dm)
  lv <- sim_levels(r_main, d_base, list(FD = S("Finance", 1), FA = S("Finance", 0), DD = S("Defense", 1),
                                        DA = S("Defense", 0), RD = S(REF, 1), RA = S(REF, 0)))
  rr_fin <- (lv[, "FD"] / lv[, "RD"]) / (lv[, "FA"] / lv[, "RA"])
  rr_def <- (lv[, "DD"] / lv[, "RD"]) / (lv[, "DA"] / lv[, "RA"])
  PS <- function(g) list(group = g, sub = "Parliamentary democracy")
  lp_sub <- sim_levels(r_sub, ds, list(DP = PS("Defense"), RP = PS(REF)))
  rr_par <- lp_sub[, "DP"] / lp_sub[, "RP"]
  dm_tab <- rr[group %in% c("Finance", "Defense") & grepl("ratio of ratios", regime)]
  dpar <- sub_ct[group == "Defense" & subtype == "Parliamentary democracy"]
  simcheck <- data.table(
    quantity = c("Finance ratio of ratios (dem./aut.)", "Defence ratio of ratios (dem./aut.)",
                 "Defence risk ratio, parliamentary democracies (6/418 cell)"),
    estimate = c(dm_tab[group == "Finance"]$est, dm_tab[group == "Defense"]$est, dpar$rr),
    delta_lo = c(dm_tab[group == "Finance"]$lo, dm_tab[group == "Defense"]$lo, dpar$rr_lo),
    delta_hi = c(dm_tab[group == "Finance"]$hi, dm_tab[group == "Defense"]$hi, dpar$rr_hi),
    sim_median = c(median(rr_fin), median(rr_def), median(rr_par)),
    sim_lo = c(quantile(rr_fin, .025), quantile(rr_def, .025), quantile(rr_par, .025)),
    sim_hi = c(quantile(rr_fin, .975), quantile(rr_def, .975), quantile(rr_par, .975)),
    draws = SIM_DRAWS)
  # "agree" = both bounds within 10 percent of the delta-method bounds
  simcheck[, max_rel_diff := pmax(abs(sim_lo / delta_lo - 1), abs(sim_hi / delta_hi - 1))]
  simcheck[, agree_10pct := max_rel_diff < .10]
  fwrite(simcheck, file.path(OUT_SUP, "simcheck_intervals.csv"))
}


# -----------------------------------------------------------------------------
# 10. Secondary analysis: last portfolio held before first accession
# -----------------------------------------------------------------------------
lp <- merge(long_pop, first_leader, by = c("pid", "first_leader"))
lp[, last_min_year := max(year), by = pid]
lp <- unique(lp[year == last_min_year], by = c("pid", "portfolio"))
leaders[, had_minister_spell := pid %in% unique(long_pop$pid)]

lp[, group := unname(HIGH[portfolio])]
lp[is.na(group) & prestige %in% "Medium", group := REF]
lp[is.na(group) & prestige %in% "Low",    group := "Low-prestige"]
lp[is.na(group), group := 'Unclassified ("Other")']
lp2 <- merge(lp, leaders[, .(pid, dem, system_category)], by = "pid", all.x = TRUE)

ldr <- leaders[first_leader > country_first & !is.na(dem)]
# rotating-presidency accessions are not selection events: excluded
ldr[, rotating := overlaps_rotating(country_isocode, first_leader - 1, 1)]
fwrite(ldr[, .(leaders = .N, rotating_excluded = sum(rotating),
               with_minister_spell = mean(had_minister_spell[!rotating])), by = .(dem = regime_label(dem))][order(dem)],
       file.path(OUT_SUP, "leaders_prior_minister.csv"))
ldr <- ldr[rotating == FALSE]

lp2 <- lp2[pid %in% ldr$pid]
tot <- lp2[, .(tot = uniqueN(pid)), by = dem]
last <- lp2[, .(n_leaders = uniqueN(pid)), by = .(dem, group)]
last <- merge(last, tot, by = "dem")
last[, share_of_leaders := n_leaders / tot][, tot := NULL]
last[, regime := regime_label(dem)]
setorder(last, dem, group)
fwrite(last[, .(dem, group, share_of_leaders, n_leaders, regime)],
       file.path(OUT_SUP, "last_portfolio_before_leadership.csv"))

write_kv(c(model_info, age_cov), file.path(OUT_SUP, "model_info.csv"))


# -----------------------------------------------------------------------------
# 11. Additional numbers cited in the article
# -----------------------------------------------------------------------------
d <- sample_pp(pp_pop)

desc_stats <- function(x) data.table(
  rows = nrow(x), persons = uniqueN(x$pid), countries = uniqueN(x$country), accessions = sum(x$y),
  rate_pct = 100 * mean(x$y), female_pct = 100 * mean(x$female), high_pct = 100 * mean(x$tier == "High"),
  prior_years = mean(x$prior_min_years), prior_portfolios = mean(x$prior_portfolios),
  cabinet = mean(x$n_minister), age_known_pct = 100 * mean(!is.na(x$age)),
  left_censored_pct = 100 * mean(x$left_censored), died_pct = 100 * mean(x$died15),
  median_entry_year = median(x$t0))
mk_table1 <- function(x) rbind(cbind(sample = "Autocracy", desc_stats(x[dem == 0])),
                              cbind(sample = "Democracy", desc_stats(x[dem == 1])),
                              cbind(sample = "All",       desc_stats(x)))
table1 <- mk_table1(d)
fwrite(table1, file.path(OUT_SUP, "table1_descriptives.csv"))

# accessions by regime at entry and at accession, by portfolio group
acc <- merge(d[y == 1], c_raw[, .(country_isocode, first_leader = year, dem_acc = dem)],
             by = c("country_isocode", "first_leader"), all.x = TRUE)
trans <- acc[, .(accession_rows = .N, persons = uniqueN(pid)),
             by = .(group, regime_entry = regime_label(dem), regime_accession = regime_label(dem_acc))]
fwrite(trans[order(group, regime_entry, regime_accession)], file.path(OUT_SUP, "audit_transitions_by_portfolio.csv"))
cat("share of accessions under a different regime:", mean(acc$dem != acc$dem_acc, na.rm = TRUE), "\n")


# simultaneous holdings of two or more high-prestige portfolios: person-years by
# combination, and persons who held both portfolios of a pair in the same year
# (a person-year with three portfolios counts for each of its three pairs)
hp <- long_pop[portfolio %in% names(HIGH), .(nhp = uniqueN(portfolio),
              set = list(sort(unique(HIGH[portfolio])))), by = .(pid, year)]
hp[, combo := vapply(set, paste, "", collapse = " + ")]
hp_persons_multi <- uniqueN(hp[nhp > 1]$pid)
hp_pairs <- rbindlist(lapply(combn(sort(unique(HIGH)), 2, simplify = FALSE), function(pr)
  data.table(unit = "persons", combination = paste(pr, collapse = " + "),
             count = uniqueN(hp[vapply(set, function(s) all(pr %in% s), logical(1))]$pid))))
fwrite(rbind(hp[, .(unit = "person-years", count = .N), by = .(combination = fifelse(nhp == 1, "single", combo))][order(-count)],
             data.table(unit = "persons", combination = "two or more at once (any combination)", count = hp_persons_multi),
             hp_pairs[order(-count)]),
       file.path(OUT_SUP, "audit_simultaneous_high_prestige.csv"))

# countries whose WhoGov coverage starts after the first cohort (1966)
cov_first <- w[, .(country_name = country_name[which.min(year)], first_year = min(year)), by = country_isocode]
fwrite(cov_first[first_year > FIRST_COHORT][order(first_year, country_isocode)],
       file.path(OUT_SUP, "audit_countries_entering_after_1966.csv"))

# covariate overlap between regimes (support of the standardization)
ov <- rbind(
  d[, .(variable = "entry year", q10 = quantile(t0, .1), q50 = quantile(t0, .5), q90 = quantile(t0, .9)), by = .(regime = regime_label(dem))],
  d[, .(variable = "full-rank ministers in cabinet", q10 = quantile(n_minister, .1), q50 = quantile(n_minister, .5),
        q90 = quantile(n_minister, .9)), by = .(regime = regime_label(dem))],
  d[, .(variable = "prior ministerial years", q10 = quantile(prior_min_years, .1), q50 = quantile(prior_min_years, .5),
        q90 = quantile(prior_min_years, .9)), by = .(regime = regime_label(dem))])
fwrite(ov, file.path(OUT_SUP, "audit_covariate_overlap.csv"))
fwrite(dcast(d[, .N, by = .(cohort5, regime = regime_label(dem))], cohort5 ~ regime, value.var = "N"),
       file.path(OUT_SUP, "audit_cohort_by_regime.csv"))

# birth-year availability by regime and outcome
fwrite(d[, .(rows = .N, birth_year_known_pct = 100 * mean(!is.na(age))), by = .(regime = regime_label(dem), accession = y)],
       file.path(OUT_SUP, "audit_birthyear_by_outcome.csv"))

# countries contributing most future leaders
fl_by_country <- unique(d[y == 1], by = "pid")[, .N, by = country_isocode][order(-N)]
fwrite(fl_by_country, file.path(OUT_SUP, "audit_future_leaders_by_country.csv"))

# the two careers used in the introduction, as WhoGov records them
fwrite(w[(country_isocode == "DEU" & name %in% "Helmut Schmidt" & year %in% 1969:1975) |
         (country_isocode == "IDN" & name %in% "Suharto" & year %in% 1965:1968),
         .(country_isocode, year, name, position, minister, leader, portfolio_1, portfolio_2)][order(name, year)],
       file.path(OUT_SUP, "audit_intro_cases.csv"))

# UK leaders whose Treasury years are flagged minister == 0 (kept by the population rule)
print(w[country_isocode == "GBR" & grepl("Callaghan|John Major|Gordon Brown", name),
        .(year, name, position, minister, leader, portfolio_1)][order(name, year)])




# -----------------------------------------------------------------------------
# 12. Figures (black and white, PNG)
# -----------------------------------------------------------------------------
# Layout after Nyrup, Yamagishi & Bramwell (2024, APSR 118(2)): white background,
# no grid, axis lines on the left and bottom only, sans-serif type, no title in
# the image (titles and notes sit in the captions), legend at the bottom.
# Ink is black. Grey is used only for reference and guide lines. Regime is never
# coded by colour: democracy = filled circle and solid line, autocracy = hollow
# triangle and dashed line, in every figure.
FONT_CANDIDATES <- c("TeX Gyre Heros", "Helvetica", "Arial", "Liberation Sans", "DejaVu Sans")
FONT_OK <- FONT_CANDIDATES[FONT_CANDIDATES %in% systemfonts::system_fonts()$family]
STYLE <- list(
  font      = if (length(FONT_OK)) FONT_OK[1] else "sans",
  ink       = "black",
  paper     = "white",
  guide     = "grey60",   # reference lines and guide lines only
  base_size = 9,
  pt_size   = 1.7,      # point diameter (mm, ggplot units)
  ci_lwd    = 0.5,      # interval bar width (mm)
  ref_lwd   = 0.4,
  label_size = 2.5,     # in-panel text (mm)
  width     = 6.5,      # inches: text width of a US-letter page with 1-inch margins
  dpi       = 600
)
REGIME_LEVELS <- c("Autocracy", "Democracy")            # dodge order
REGIME_BREAKS <- c("Democracy", "Autocracy")            # legend order
SHAPES <- c(Democracy = 21, Autocracy = 24)             # circle, triangle (both take a fill)
FILLS  <- c(Democracy = STYLE$ink, Autocracy = STYLE$paper)   # filled vs hollow
LTYS   <- c(Democracy = "solid", Autocracy = "32")            # solid vs dashed
regime_scales <- function() list(
  scale_shape_manual(values = SHAPES, breaks = REGIME_BREAKS),
  scale_fill_manual(values = FILLS, breaks = REGIME_BREAKS),
  scale_linetype_manual(values = LTYS, breaks = REGIME_BREAKS))
LABEL <- c("Finance" = "Finance", "Defense" = "Defence", "Foreign affairs" = "Foreign affairs",
           "Interior" = "Interior", "Other medium-prestige" = "Other medium-prestige",
           "Low-prestige" = "Low-prestige", 'Unclassified ("Other")' = 'Unclassified ("Other")')

theme_bw_paper <- function(base_size = STYLE$base_size) {
  theme_classic(base_size = base_size, base_family = STYLE$font) +
    theme(text = element_text(colour = STYLE$ink),
          axis.line = element_line(colour = STYLE$ink, linewidth = 0.35),
          axis.ticks = element_line(colour = STYLE$ink, linewidth = 0.35),
          axis.ticks.length = unit(2.5, "pt"),
          axis.text = element_text(colour = STYLE$ink, size = rel(0.95)),
          axis.title = element_text(colour = STYLE$ink, size = rel(1)),
          axis.title.x = element_text(margin = margin(t = 5)),
          panel.grid = element_blank(),
          strip.background = element_blank(),
          strip.text = element_text(colour = STYLE$ink, size = rel(1), margin = margin(b = 4)),
          legend.position = "bottom", legend.title = element_blank(),
          legend.key.width = unit(26, "pt"), legend.margin = margin(t = -2),
          plot.title = element_blank(), plot.caption = element_blank(),
          plot.background = element_rect(fill = STYLE$paper, colour = NA),
          plot.margin = margin(6, 10, 4, 4))
}
ref_line <- function(x) geom_vline(xintercept = x, linetype = "dashed", colour = STYLE$guide,
                                   linewidth = STYLE$ref_lwd)
pointrange_bw <- function(...) geom_pointrange(..., colour = STYLE$ink, linewidth = STYLE$ci_lwd,
                                               size = STYLE$pt_size / 4, fatten = 4, stroke = 0.45)

save_fig <- function(p, name, height, width = STYLE$width) {   # 600-dpi PNG
  ggsave(file.path(OUT_FIG, paste0(name, ".png")), p, width = width, height = height, dpi = STYLE$dpi,
         device = ragg::agg_png)
  invisible(p)
}
FIGDATA <- list()   # the exact data each figure plots, for the checks in Section 14

# Figure 1: raw 15-year accession rate by group and regime
f1 <- copy(desc)
f1[, label := factor(LABEL[group], levels = rev(LABEL[GROUPS]))]
f1[, regime := factor(regime, levels = REGIME_LEVELS)]
FIGDATA$fig1 <- f1[, .(group, regime = as.character(regime), est = rate, lo, hi, events, n)]
fig1 <- ggplot(f1, aes(x = rate * 100, y = label, shape = regime, fill = regime, linetype = regime)) +
  pointrange_bw(aes(xmin = lo * 100, xmax = hi * 100), position = position_dodge(width = 0.6)) +
  geom_hline(yintercept = 3.5, colour = STYLE$guide, linewidth = 0.3) +
  geom_text(aes(x = 11.9, group = regime, label = paste0(events, "/", format(n, big.mark = ",", trim = TRUE))),
            position = position_dodge(width = 0.6), hjust = 1, size = STYLE$label_size,
            colour = STYLE$ink, family = STYLE$font, show.legend = FALSE) +
  regime_scales() +
  scale_x_continuous(limits = c(0, 12), breaks = seq(0, 10, 2), expand = expansion(mult = c(0, 0.01))) +
  labs(x = "Share of portfolio holders who became de facto leader within 15 years (%)", y = NULL) +
  theme_bw_paper()
save_fig(fig1, "Figure_1", 3.9)

# Figure 2: adjusted gaps vs other medium-prestige portfolios
f2g <- copy(gap_main)[regime != "Dem minus Aut (DiD)"]
f2g[, label := factor(LABEL[group], levels = rev(LABEL[G4]))]
f2g[, regime := factor(regime, levels = REGIME_LEVELS)]
FIGDATA$fig2 <- f2g[, .(group, regime = as.character(regime), est, lo, hi)]
fig2 <- ggplot(f2g, aes(x = est * 100, y = label, shape = regime, fill = regime, linetype = regime)) +
  ref_line(0) +
  pointrange_bw(aes(xmin = lo * 100, xmax = hi * 100), position = position_dodge(width = 0.5)) +
  geom_label(aes(group = regime, label = sprintf("%+.1f", round(est * 100, 1) + 0)),
             position = position_dodge(width = 0.5), vjust = -0.55, size = STYLE$label_size,
             colour = STYLE$ink, family = STYLE$font, fill = STYLE$paper, label.size = 0,
             label.padding = unit(1, "pt"), show.legend = FALSE) +
  regime_scales() +
  labs(x = "Adjusted gap vs. other medium-prestige portfolios (percentage points)", y = NULL) +
  theme_bw_paper()
save_fig(fig2, "Figure_2", 3.1)

# Figure 3: portfolio risk ratios by regime subtype
SUBLAB <- c("Parliamentary democracy" = "Parliamentary", "Mixed democratic" = "Mixed",
            "Presidential democracy" = "Presidential", "Civilian dictatorship" = "Civilian dict.",
            "Military dictatorship" = "Military dict.")
f3s <- copy(sub_ct)
f3s[, label := factor(LABEL[group], levels = LABEL[G4])]
f3s[, subtype_l := factor(SUBLAB[subtype], levels = rev(SUBLAB))]
f3s[, regime := factor(fifelse(subtype %in% DEM3, "Democracy", "Autocracy"), levels = REGIME_LEVELS)]
FIGDATA$fig3 <- f3s[, .(group, subtype, est = rr, lo = rr_lo, hi = rr_hi, events = events_portfolio,
                        n = holders_portfolio)]
fig3 <- ggplot(f3s, aes(x = rr, y = subtype_l, shape = regime, fill = regime, linetype = regime)) +
  ref_line(1) +
  pointrange_bw(aes(xmin = rr_lo, xmax = rr_hi)) +
  geom_text(aes(x = rr_hi, label = paste0(events_portfolio, "/", holders_portfolio)), hjust = -0.15,
            size = STYLE$label_size * 0.92, colour = STYLE$ink, family = STYLE$font, show.legend = FALSE) +
  facet_wrap(~label, nrow = 1) +
  scale_x_log10(expand = expansion(mult = c(0.05, 0.38)),
                labels = function(x) format(x, drop0trailing = TRUE, trim = TRUE)) +
  regime_scales() +
  labs(x = "Risk ratio vs. other medium-prestige portfolios (log scale)", y = NULL) +
  theme_bw_paper() + theme(panel.spacing.x = unit(10, "pt"))
save_fig(fig3, "Figure_3", 2.9)

# Figure 4: regime contrasts across specifications, four panels (percentage
# points on top, ratios of risk ratios below). One series per panel, in black;
# the main specification is circled.
# The rows with interpretable == TRUE (main specification, the alternatives
# and the companion of the age row)
r4 <- rob[interpretable == TRUE]
ORDER_SPECS <- r4$spec
rob_panel <- function(cols, panels, scale) {
  x <- rbindlist(lapply(1:2, function(i) r4[, .(spec, panel = panels[i], est = scale * get(cols[i]),
        lo = scale * get(paste0(cols[i], "|lo")), hi = scale * get(paste0(cols[i], "|hi")))]))
  x[, spec := factor(spec, levels = rev(ORDER_SPECS))]
  x[, panel := factor(panel, levels = panels)]
  x[, main := spec == MAIN_LABEL]
  x[]
}
f4p <- rob_panel(c("Finance|Dem minus Aut (DiD)", "Defense|Dem minus Aut (DiD)"),
                 c("Finance:\ndem. gap − aut. gap (pp)", "Defence:\ndem. gap − aut. gap (pp)"), 100)
f4r <- rob_panel(c("Finance|RR Dem / Aut (ratio of ratios)", "Defense|RR Dem / Aut (ratio of ratios)"),
                 c("Finance:\nratio of risk ratios (dem./aut.)", "Defence:\nratio of risk ratios (dem./aut.)"), 1)
FIGDATA$fig4_pp <- f4p[, .(spec = as.character(spec), panel = as.character(panel), est, lo, hi)]
FIGDATA$fig4_rr <- f4r[, .(spec = as.character(spec), panel = as.character(panel), est, lo, hi)]
rob_plot <- function(x, ref, xlab) {
  ggplot(x, aes(x = est, y = spec)) +
    ref_line(ref) +
    geom_pointrange(aes(xmin = lo, xmax = hi), colour = STYLE$ink, linewidth = STYLE$ci_lwd,
                    size = STYLE$pt_size / 4, fatten = 4) +
    geom_point(data = x[main == TRUE], shape = 21, size = 3.4, stroke = 0.6, colour = STYLE$ink, fill = NA) +
    facet_wrap(~panel, scales = "free_x") +
    labs(x = xlab, y = NULL) +
    theme_bw_paper() + theme(panel.spacing.x = unit(14, "pt"), axis.text.y = element_text(size = rel(0.8)))
}
p4p <- rob_plot(f4p, 0, "Percentage points")
p4r <- rob_plot(f4r, 1, "Ratio of risk ratios (log scale;\n1 = same risk ratio in both regimes)") +
  scale_x_log10(labels = function(x) format(x, drop0trailing = TRUE, trim = TRUE))
fig4 <- patchwork::wrap_plots(p4p, p4r, ncol = 1) & theme(plot.margin = margin(4, 10, 6, 4))
save_fig(fig4, "Figure_4", 5.2)

# Figure A1: every WhoGov portfolio category
a <- copy(desc_all)
aw <- dcast(a, portfolio ~ dem, value.var = c("rate", "n"))
aw[is.na(rate_0), rate_0 := 0][is.na(rate_1), rate_1 := 0]
ord <- aw[order(rate_0 + rate_1)]$portfolio
a[, portfolio := factor(portfolio, levels = ord)]
a[, regime := factor(regime_label(dem), levels = REGIME_BREAKS)]
setorder(a, regime)                                     # hollow triangles drawn over filled circles
aw[, portfolio := factor(portfolio, levels = ord)]
FIGDATA$figA1 <- a[, .(portfolio = as.character(portfolio), regime = as.character(regime), est = rate, n)]
# pooled reference rate of each regime (other medium-prestige portfolios together)
ref_rate <- desc[group == REF, .(regime = factor(regime, levels = REGIME_BREAKS), rate)]
figA1 <- ggplot() +
  geom_vline(data = ref_rate, aes(xintercept = rate * 100, linetype = regime), colour = STYLE$guide,
             linewidth = STYLE$ref_lwd, show.legend = FALSE) +
  geom_segment(data = aw, aes(x = rate_0 * 100, xend = rate_1 * 100, y = portfolio, yend = portfolio),
               colour = STYLE$guide, linewidth = 0.3) +
  geom_point(data = a, aes(x = rate * 100, y = portfolio, shape = regime, fill = regime,
                           size = pmin(pmax(n, 20), 3000)), colour = STYLE$ink, stroke = 0.45) +
  regime_scales() +
  scale_size_area(max_size = 4.2, guide = "none") +
  # plotmath draws the "proportional to" sign, absent from the font
  labs(x = quote("15-year accession rate (%), symbol area" %prop% "number of holders"), y = NULL) +
  guides(shape = guide_legend(override.aes = list(size = 2.6))) +
  theme_bw_paper() + theme(axis.text.y = element_text(size = rel(0.82)))
save_fig(figA1, "Figure_A1", 7.4)

# Figure A2: last portfolio before first accession (bars: black = democracy,
# white with dashed outline = autocracy)
l4 <- copy(last)
l4 <- merge(CJ(regime = c("Democracy", "Autocracy"), group = GROUPS), l4[, .(regime, group, share_of_leaders, n_leaders)],
            by = c("regime", "group"), all.x = TRUE)
l4[is.na(share_of_leaders), `:=`(share_of_leaders = 0, n_leaders = 0)]
l4[, label := factor(LABEL[group], levels = rev(LABEL[GROUPS]))]
l4[, regime := factor(regime, levels = REGIME_LEVELS)]
FIGDATA$figA2 <- l4[, .(group, regime = as.character(regime), est = share_of_leaders, n = n_leaders)]
figA2 <- ggplot(l4, aes(x = share_of_leaders * 100, y = label, fill = regime, linetype = regime)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7, colour = STYLE$ink, linewidth = 0.35) +
  geom_text(aes(label = sprintf("%.0f%% (%d)", share_of_leaders * 100, n_leaders)),
            position = position_dodge(width = 0.75), hjust = -0.1, size = STYLE$label_size,
            colour = STYLE$ink, family = STYLE$font, show.legend = FALSE) +
  scale_fill_manual(values = FILLS, breaks = REGIME_BREAKS) +
  scale_linetype_manual(values = LTYS, breaks = REGIME_BREAKS) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(x = "Share of new leaders holding this portfolio in their last ministerial year (%)", y = NULL) +
  theme_bw_paper()
save_fig(figA2, "Figure_A2", 3.6)


# -----------------------------------------------------------------------------
# 13. Tables (CSV)
# -----------------------------------------------------------------------------
# Each table is written as it is printed in the article: one CSV per table in
# output/tables/, whose cells are the formatted strings of the article
# (estimate [95% confidence interval], significance stars). Section 14 checks
# every cell against the unrounded values in output/supporting/.
MINUS <- "−"
num <- function(x, k) { s <- formatC(round(x, k) + 0, format = "f", digits = k, big.mark = ","); gsub("^-", MINUS, s) }
ci  <- function(e, l, h, k) paste0(num(e, k), " [", num(l, k), ", ", num(h, k), "]")
stars <- function(p) fifelse(p < .001, "***", fifelse(p < .01, "**", fifelse(p < .05, "*", "")))
pfmt <- function(p) fifelse(p < .001, "< .001", sub("^0", "", formatC(p, format = "f", digits = 3)))

TLABEL <- c(Finance = "Finance", Defense = "Defence", "Foreign affairs" = "Foreign Affairs", Interior = "Interior")   # portfolio labels in the tables
TABLES <- list()
write_table <- function(df, label) {
  TABLES[[label]] <<- df
  fwrite(df, file.path(OUT_TAB, paste0("Table_", label, ".csv")))
  invisible(df)
}

# Table 1: descriptive statistics by regime at entry (values from `table1`)
t1 <- copy(table1)
T1 <- data.table(
  Statistic = c("Person-portfolio rows", "People", "Countries", "Accession rows", "15-year accession rate (%)",
          "Women (%)", "High-prestige portfolio (%)", "Prior observed ministerial years (mean)",
          "Prior portfolio categories (mean)", "Full-rank ministers in cabinet at entry (mean)",
          "Birth year known (%)", "Already in cabinet in first covered year (%)",
          "Died within 15 years without accession (%)", "Median entry year"))
for (s in c("Autocracy", "Democracy", "All")) {
  r <- t1[sample == s]
  T1[[s]] <- c(num(r$rows, 0), num(r$persons, 0), num(r$countries, 0), num(r$accessions, 0), num(r$rate_pct, 2),
               num(r$female_pct, 1), num(r$high_pct, 1), num(r$prior_years, 2), num(r$prior_portfolios, 2),
               num(r$cabinet, 1), num(r$age_known_pct, 1), num(r$left_censored_pct, 1), num(r$died_pct, 1),
               as.character(r$median_entry_year))
}
write_table(T1, "1")

# Table 2 and Table A3 share one layout: gaps in percentage points and risk
# ratios, by regime, with the regime contrast on both scales
row_gr <- function(lab, gA, gD, gX, rA, rD, rX) data.table(
  Portfolio = lab,
  `Gap, autocracy (pp)` = ci(100 * gA$est, 100 * gA$lo, 100 * gA$hi, 1),
  `Gap, democracy (pp)` = ci(100 * gD$est, 100 * gD$lo, 100 * gD$hi, 1),
  `Democracy − autocracy (pp)` = paste0(ci(100 * gX$est, 100 * gX$lo, 100 * gX$hi, 1), stars(gX$p)),
  `Ratio, autocracy` = ci(rA$est, rA$lo, rA$hi, 1),
  `Ratio, democracy` = ci(rD$est, rD$lo, rD$hi, 1),
  `Ratio of ratios (dem./aut.)` = paste0(ci(rX$est, rX$lo, rX$hi, 2), stars(rX$p)))

# Table 2: adjusted gaps and risk ratios vs other medium-prestige portfolios
g <- copy(gap_main); r <- copy(rr)
T2 <- rbindlist(lapply(G4, function(gr) row_gr(TLABEL[[gr]],
  g[group == gr & regime == "Autocracy"], g[group == gr & regime == "Democracy"], g[group == gr & regime == "Dem minus Aut (DiD)"],
  r[group == gr & regime == "Autocracy"], r[group == gr & regime == "Democracy"], r[group == gr & regime == "Dem / Aut (ratio of ratios)"])))
hpp <- h1m$pp; hrr <- h1m$rr
T2 <- rbind(T2, row_gr("Any high-prestige portfolio",
  hpp[regime == "Autocracy"], hpp[regime == "Democracy"], hpp[regime == "Dem minus Aut (DiD)"],
  hrr[regime == "Autocracy"], hrr[regime == "Democracy"], hrr[regime == "Dem / Aut (ratio of ratios)"]))
write_table(T2, "2")

# Table A1: sample flow
TA1 <- copy(flow)
TA1 <- TA1[, lapply(.SD, function(v) if (is.numeric(v)) fifelse(is.na(v), "", num(v, 0)) else v)]
setnames(TA1, c("Step", "Rows", "People", "Countries", "Accession rows", "Future leaders"))
write_table(TA1, "A1")

# Table A2: main logit coefficients
TERM <- c("(Intercept)" = "Intercept", "groupFinance" = "Finance", "groupDefense" = "Defence",
          "groupForeign affairs" = "Foreign Affairs", "groupInterior" = "Interior", "groupLow-prestige" = "Low-prestige",
          'groupUnclassified ("Other")' = 'Unclassified ("Other")', "dem" = "Democracy",
          "groupFinance:dem" = "Finance × Democracy", "groupDefense:dem" = "Defence × Democracy",
          "groupForeign affairs:dem" = "Foreign Affairs × Democracy", "groupInterior:dem" = "Interior × Democracy",
          "groupLow-prestige:dem" = "Low-prestige × Democracy", 'groupUnclassified ("Other"):dem' = "Unclassified × Democracy",
          "female" = "Female", "prior_min_years" = "Prior ministerial years", "prior_portfolios" = "Prior portfolio categories",
          "cab10" = "Cabinet size (per 10 full-rank ministers)")
cf <- coefs[!grepl("^factor\\(cohort5\\)", term)]
cf[, ord := match(term, names(TERM))]; setorder(cf, ord)
TA2 <- cf[, .(Term = TERM[term], Coefficient = num(coef, 2), `Clustered SE` = num(se, 2), p = pfmt(p))]
write_table(TA2, "A2")

# Table A3: person-level model (one row per person), from the person-level row
# of robustness.csv
pl <- rob[spec == PERSON_LABEL]
pick <- function(key) list(est = pl[[key]], lo = pl[[paste0(key, "|lo")]], hi = pl[[paste0(key, "|hi")]], p = pl[[paste0(key, "|p")]])
TA3 <- rbindlist(lapply(G4, function(gr) row_gr(TLABEL[[gr]],
  pick(paste0(gr, "|Autocracy")), pick(paste0(gr, "|Democracy")), pick(paste0(gr, "|Dem minus Aut (DiD)")),
  pick(paste0(gr, "|RR Autocracy")), pick(paste0(gr, "|RR Democracy")), pick(paste0(gr, "|RR Dem / Aut (ratio of ratios)")))))
write_table(TA3, "A3")

# Table A4: Wald tests of equal gaps across regime subtypes (all 24 tests)
st <- copy(sub_tests)
TEST_SCALE <- function(x) fifelse(grepl("^ratio", x), "Risk ratio", "Percentage points")
TEST_SET <- function(x) fifelse(grepl("5 subtypes", x), "All five subtypes",
                         fifelse(grepl("3 democratic", x), "Three democratic subtypes", "Parliamentary vs. presidential"))
TA4 <- st[, .(Portfolio = TLABEL[group], Scale = TEST_SCALE(test), `Subtypes compared` = TEST_SET(test),
              `χ²` = num(chi2, 2), df = as.character(df), p = pfmt(p), `Holm p` = pfmt(p_holm),
              `Bonferroni p` = pfmt(p_bonferroni))]
TA4[, Portfolio := fifelse(duplicated(Portfolio), "", Portfolio)]
write_table(TA4, "A4")


# -----------------------------------------------------------------------------
# 14. Output catalogue and checks
# -----------------------------------------------------------------------------
# Catalogue of the outputs: file, label and title in the article
FIG_INFO <- data.table(
  file  = c("Figure_1", "Figure_2", "Figure_3", "Figure_4", "Figure_A1", "Figure_A2"),
  label = c("Figure 1", "Figure 2", "Figure 3", "Figure 4", "Figure A1", "Figure A2"),
  title = c("Fifteen-Year Accession Rates by Portfolio Group and Regime at Entry",
            "Adjusted Gap between Each High-Prestige Portfolio and Other Medium-Prestige Portfolios",
            "Portfolio Risk Ratios by Regime Subtype",
            "Regime Contrasts for Finance and Defence across Specifications",
            "Fifteen-Year Accession Rate for Every WhoGov Portfolio Category",
            "Portfolio Held in the Last Ministerial Year before First Accession"))
TABLE_INFO <- data.table(
  file  = c("Table_1", "Table_2", "Table_A1", "Table_A2", "Table_A3", "Table_A4"),
  label = c("Table 1", "Table 2", "Table A1", "Table A2", "Table A3", "Table A4"),
  title = c("Descriptive Statistics by Regime at Entry",
            "Adjusted Gaps and Risk Ratios Relative to Other Medium-Prestige Portfolios",
            "From WhoGov Rows to the Analytic Sample",
            "Logistic Regression of Accession within Fifteen Years (Log-Odds)",
            "Person-Level Model: Gaps and Risk Ratios for Holders of Each High-Prestige Portfolio",
            "Wald Tests of Equal Portfolio Gaps across Regime Subtypes"))

# Supporting files (output/supporting/): what each holds and where the article uses it
SUPPORT_DOC <- c(
  "audit_summary.csv" = "Size of the analytic sample and shares quoted in Section 4.5 (item, value)",
  "audit_sample_flow.csv" = "Unformatted values of Table A1",
  "audit_portfolios_per_person.csv" = "Number of persons by number of portfolio categories held (Section 4.2)",
  "audit_counts_group_regime.csv" = "Rows, persons and accessions by portfolio group and regime",
  "audit_population_rule_additions.csv" = "Rows added by the population rule relative to the minister flag, by group and regime",
  "audit_population_rule_positions.csv" = "Positions added by the population rule (e.g. UK Chancellor of the Exchequer)",
  "audit_rotating_rule_check.csv" = "Share of years with a leader change in rotating-presidency country-years versus the rest",
  "audit_transitions_by_portfolio.csv" = "Accessions by regime at entry and regime at accession, by portfolio group (Section 5.3)",
  "audit_simultaneous_high_prestige.csv" = "Person-years and persons holding two or more high-prestige portfolios at once (Section 4.2)",
  "audit_countries_entering_after_1966.csv" = "Countries whose WhoGov coverage starts after 1966 (Section 4.1)",
  "audit_covariate_overlap.csv" = "Quantiles of entry year, cabinet size and prior years by regime (support of the standardization)",
  "audit_cohort_by_regime.csv" = "Rows by five-year entry cohort and regime",
  "audit_birthyear_by_outcome.csv" = "Share of rows with a known birth year, by regime and outcome",
  "audit_future_leaders_by_country.csv" = "Future leaders in the analytic sample, by country",
  "audit_intro_cases.csv" = "WhoGov rows of the two careers used in the introduction",
  "desc_group_regime.csv" = "Accession rates and 95% intervals by portfolio group and regime (Figure 1)",
  "desc_tier_regime.csv" = "Accession rates by prestige tier and regime",
  "desc_all_portfolios.csv" = "Accession rates for every WhoGov portfolio category and regime (Figure A1)",
  "desc_overall.csv" = "Overall accession rate by regime",
  "table1_descriptives.csv" = "Unrounded values of Table 1",
  "logit_main_coefs.csv" = "Coefficients and clustered standard errors of the main model (Table A2)",
  "odds_ratios_interactions.csv" = "Ratios of odds ratios: exponentiated portfolio x democracy coefficients (Section 4.6)",
  "pred_main.csv" = "Standardized predicted probabilities by portfolio group and regime",
  "gaps_main.csv" = "Adjusted gaps in percentage points with intervals (Table 2, Figure 2)",
  "ratios_main.csv" = "Risk ratios and ratios of risk ratios with intervals (Table 2)",
  "h1_vs_medium_pp.csv" = "High-prestige versus other medium-prestige portfolios, percentage points (Table 2, last row)",
  "h1_vs_medium_ratios.csv" = "High-prestige versus other medium-prestige portfolios, risk ratios (Table 2, last row)",
  "h1_vs_all_other.csv" = "High-prestige versus all other portfolios (Section 5.5)",
  "robustness.csv" = "Every specification run, with its status; interpretable == TRUE for the rows plotted in Figure 4; the person-level row gives Table A3",
  "robustness_summary.csv" = "Ranges across the specifications of Figure 4 cited in Sections 4.7 and 5.5",
  "robustness_flags.csv" = "Row-by-row flags behind the sentences of Section 5.5",
  "reference_group_categories.csv" = "Categories of the other medium-prestige group: raw and standardized rates (Section 5.5, reference-group specifications)",
  "succession_opportunities.csv" = "Leadership changes before and after entry (Sections 5.1 and 6)",
  "openings_prior_turnover_coefs.csv" = "Coefficients of the leadership-turnover control (Section 5.5)",
  "fixed_effects_diagnostics.csv" = "Country fixed effects: countries and rows dropped, reference levels (Section 5.5)",
  "person_level_counts.csv" = "Holders and accessions by regime in the person-level model (Table A3)",
  "person_level_audit.csv" = "Reconciliation of the person-level model with the main sample (Sections 4.7 and 5.3)",
  "stage_defence_autocracy.csv" = "Defence risk ratio in autocracies, first versus later portfolios (Section 6)",
  "women_defence_cell.csv" = "Holders and accessions of Defence portfolios by gender and regime (Section 5.2)",
  "women_defence_cell_decision.csv" = "Decision rule for a women x Defence interaction (Section 5.2)",
  "subtypes_raw_rates.csv" = "Raw accession rates by regime subtype and portfolio group",
  "subtypes_model_contrasts.csv" = "Gaps, risk ratios and counts by subtype (Figure 3, Section 5.4)",
  "subtypes_wald_tests.csv" = "Wald tests across subtypes with Holm and Bonferroni p-values (Table A4)",
  "leaders_prior_minister.csv" = "New leaders with a ministerial spell before accession, by regime (Section 5.3)",
  "last_portfolio_before_leadership.csv" = "Share of new leaders by portfolio held in their last ministerial year (Figure A2)",
  "model_info.csv" = "Sample sizes of the main, subtype and age models (item, value)",
  "simcheck_intervals.csv" = "Optional (RUN_SIMCHECK): intervals by simulation of the coefficients; not in the article",
  "loo_defence_ratio_of_ratios.csv" = "Optional (RUN_LOO): leave-one-country-out, Defence ratio of ratios; not in the article",
  "checks.csv" = "Result of every check of Section 14 (all must be TRUE)")

# (a) the generic contrast helper reproduces the main estimates
# (b) every value a figure plots equals the analysis file it comes from
# (c) table cells are the source values, rounded only
# (d) internal consistency of the robustness variants and secondary analyses
# (e) the numbers the paper cites most often
# (f) figures are black and white
CHECKS <- data.table(check = character(0), ok = logical(0))
add <- function(label, ok) CHECKS <<- rbind(CHECKS, data.table(check = label, ok = isTRUE(ok)))
out_csv <- function(f) { x <- fread(file.path(OUT_SUP, f)); if ("group" %in% names(x)) x[, group := gsub('"', "", group)]; x }
for (k in names(FIGDATA)) if ("group" %in% names(FIGDATA[[k]])) FIGDATA[[k]][, group := gsub('"', "", group)]
near <- function(a, b) length(a) == length(b) && isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-10))
rob_f <- fread(file.path(OUT_SUP, "robustness.csv"))

chk <- spec_row("check", r_main, d_base,
                num = function(g, dm) standardized(r_main, d_base, list(group = g, dem = dm)),
                den = function(g, dm) standardized(r_main, d_base, list(group = REF, dem = dm)))
shared <- setdiff(intersect(names(chk), names(rob)), c("spec", "interpretable", "note"))
add("(a) spec_row() reproduces every main-specification contrast of summarize_spec()",
    all(vapply(shared, function(k) near(chk[[k]], rob[spec == MAIN_LABEL][[k]]), logical(1))))

dg <- out_csv("desc_group_regime.csv"); x <- merge(FIGDATA$fig1, dg, by = c("group", "regime"))
add("(b) Figure 1: 14 points, rates/CIs/counts = desc_group_regime.csv",
    nrow(x) == 14 && near(x$est, x$rate) && near(x$lo.x, x$lo.y) && near(x$hi.x, x$hi.y) &&
      all(x$events.x == x$events.y) && all(x$n.x == x$n.y))
av <- out_csv("desc_all_portfolios.csv")
add("(b) Figure A1: one point per portfolio x regime row of desc_all_portfolios.csv",
    nrow(FIGDATA$figA1) == nrow(av) && near(sort(FIGDATA$figA1$est), sort(av$rate)))
add("(b) Figure A1: pooled reference lines = other medium-prestige rates of Figure 1",
    near(ref_rate[order(regime)]$rate, dg[group == REF][match(c("Democracy", "Autocracy"), regime)]$rate))
gm <- out_csv("gaps_main.csv"); x <- merge(FIGDATA$fig2, gm, by = c("group", "regime"))
add("(b) Figure 2: 8 gaps and CIs = gaps_main.csv",
    nrow(x) == 8 && near(x$est.x, x$est.y) && near(x$lo.x, x$lo.y) && near(x$hi.x, x$hi.y))
sc <- out_csv("subtypes_model_contrasts.csv"); x <- merge(FIGDATA$fig3, sc, by = c("group", "subtype"))
add("(b) Figure 3: 20 risk ratios and CIs = subtypes_model_contrasts.csv",
    nrow(x) == 20 && near(x$est, x$rr) && near(x$lo, x$rr_lo) && near(x$hi, x$rr_hi))
f4p <- FIGDATA$fig4_pp; f4r <- FIGDATA$fig4_rr
# robustness.csv holds every specification run with a status; `interpretable`
# is TRUE for the rows plotted in Figure 4. Expected counts are computed from the
# specification table, not typed in.
n_status <- rob_f[, .N, by = status]
ST_N <- function(x) { v <- n_status[status == x]$N; if (length(v)) v else 0L }
EXP_STATUS <- table(factor(STATUS[ROB_ORDER], levels = unique(STATUS)))
add("(b) robustness.csv: one row per specification run, expected count in each status, no row without a status",
    nrow(rob_f) == length(ROB_ORDER) && !anyNA(rob_f$status) && all(rob_f$status != "") &&
      all(vapply(names(EXP_STATUS), function(s) ST_N(s) == EXP_STATUS[[s]], logical(1))))
FIG5_SPECS <- ROB_ORDER[STATUS[ROB_ORDER] %in% c("figure4", "companion")]
add("(b) interpretable is TRUE exactly for the specifications plotted in Figure 4 (main, alternatives, companion)",
    setequal(rob_f[interpretable == TRUE]$spec, FIG5_SPECS))
rob_f4 <- rob_f[interpretable == TRUE]
add(sprintf("(b) Figure 4: %d rows (interpretable == TRUE), in the order of robustness.csv; main first, companion right after the age row",
            length(FIG5_SPECS)),
    identical(unique(f4p$spec), rob_f4$spec) && identical(rob_f4$spec, FIG5_SPECS) && nrow(rob_f4) == length(FIG5_SPECS) &&
      rob_f4$spec[1] == MAIN_LABEL && which(rob_f4$spec == AGE0_LABEL) == which(rob_f4$spec == AGE_LABEL) + 1)
add("(b) Figure 4: pp contrasts and CIs = robustness.csv (interpretable rows)",
    near(f4p[grepl("^Finance", panel)]$est, 100 * rob_f4$`Finance|Dem minus Aut (DiD)`) &&
      near(f4p[grepl("^Finance", panel)]$lo, 100 * rob_f4$`Finance|Dem minus Aut (DiD)|lo`) &&
      near(f4p[grepl("^Defence", panel)]$est, 100 * rob_f4$`Defense|Dem minus Aut (DiD)`) &&
      near(f4p[grepl("^Defence", panel)]$hi, 100 * rob_f4$`Defense|Dem minus Aut (DiD)|hi`))
add("(b) Figure 4: ratios of risk ratios and CIs = robustness.csv (interpretable rows)",
    near(f4r[grepl("^Finance", panel)]$est, rob_f4$`Finance|RR Dem / Aut (ratio of ratios)`) &&
      near(f4r[grepl("^Finance", panel)]$hi, rob_f4$`Finance|RR Dem / Aut (ratio of ratios)|hi`) &&
      near(f4r[grepl("^Defence", panel)]$est, rob_f4$`Defense|RR Dem / Aut (ratio of ratios)`) &&
      near(f4r[grepl("^Defence", panel)]$lo, rob_f4$`Defense|RR Dem / Aut (ratio of ratios)|lo`))
add("(b) reference levels: main-row values = standardized predictions of pred_main.csv",
    near(rob_f[spec == MAIN_LABEL]$`Reference|Autocracy|level`, pred[group == REF & regime == "Autocracy"]$est) &&
      near(rob_f[spec == MAIN_LABEL]$`Reference|Democracy|level`, pred[group == REF & regime == "Democracy"]$est))
lv <- out_csv("last_portfolio_before_leadership.csv"); x <- merge(FIGDATA$figA2[n > 0], lv, by = c("group", "regime"))
add("(b) Figure A2: shares and counts = last_portfolio_before_leadership.csv",
    nrow(x) == nrow(lv) && near(x$est, x$share_of_leaders) && all(x$n == x$n_leaders))

back <- function(s) as.numeric(gsub(",", "", gsub(MINUS, "-", s)))
first_num <- function(s) back(sub(" \\[.*", "", s))
t1v <- out_csv("table1_descriptives.csv")
add("(c) Table 1: every cell = table1_descriptives.csv rounded",
    all(vapply(c("Autocracy", "Democracy", "All"), function(s) {
      r <- t1v[sample == s]; v <- back(TABLES[["1"]][[s]])
      all(v == c(r$rows, r$persons, r$countries, r$accessions, round(r$rate_pct, 2), round(r$female_pct, 1),
                 round(r$high_pct, 1), round(r$prior_years, 2), round(r$prior_portfolios, 2), round(r$cabinet, 1),
                 round(r$age_known_pct, 1), round(r$left_censored_pct, 1), round(r$died_pct, 1), r$median_entry_year))
    }, logical(1))))
rm_f <- out_csv("ratios_main.csv")
add("(c) Table 2: point estimates of rows 1-4 = gaps_main.csv and ratios_main.csv rounded",
    all(first_num(TABLES[["2"]]$`Gap, autocracy (pp)`[1:4]) == round(100 * gm[regime == "Autocracy"][match(G4, group)]$est, 1) + 0) &&
      all(first_num(TABLES[["2"]]$`Democracy − autocracy (pp)`[1:4]) == round(100 * gm[grepl("DiD", regime)][match(G4, group)]$est, 1) + 0) &&
      all(first_num(TABLES[["2"]]$`Ratio of ratios (dem./aut.)`[1:4]) == round(rm_f[grepl("ratio of ratios", regime)][match(G4, group)]$est, 2)))
add("(c) Table 2: last row = h1_vs_medium_pp.csv and h1_vs_medium_ratios.csv rounded",
    first_num(TABLES[["2"]]$`Gap, autocracy (pp)`[5]) == round(100 * out_csv("h1_vs_medium_pp.csv")[regime == "Autocracy"]$est, 1) &&
      first_num(TABLES[["2"]]$`Ratio of ratios (dem./aut.)`[5]) == round(out_csv("h1_vs_medium_ratios.csv")[grepl("ratio of ratios", regime)]$est, 2))
add("(c) Table 2: significance stars follow the p-values of the regime contrasts",
    identical(sub(".*\\]", "", TABLES[["2"]]$`Democracy − autocracy (pp)`[1:4]), stars(gm[grepl("DiD", regime)][match(G4, group)]$p)))
fl <- out_csv("audit_sample_flow.csv")
add("(c) Table A1: rows and accession rows = audit_sample_flow.csv",
    all(back(TABLES[["A1"]]$Rows) == fl$rows) && all(back(TABLES[["A1"]]$`Accession rows`[5:10]) == fl$accession_rows[5:10]))
lc <- out_csv("logit_main_coefs.csv"); lc[, term := gsub('"+', '"', term)]   # fread keeps doubled quotes
add("(c) Table A2: 18 coefficients = logit_main_coefs.csv rounded",
    nrow(TABLES[["A2"]]) == 18 && all(back(TABLES[["A2"]]$Coefficient) == round(lc$coef[match(names(TERM), lc$term)], 2) + 0))
wt <- out_csv("subtypes_wald_tests.csv")
add("(c) Table A4: 24 tests; chi2 and Holm p = subtypes_wald_tests.csv",
    nrow(TABLES[["A4"]]) == 24 && all(back(TABLES[["A4"]]$`χ²`) == round(wt$chi2, 2)) && identical(TABLES[["A4"]]$`Holm p`, pfmt(wt$p_holm)))

plv <- function(suffix) unname(unlist(pl[, paste0(G4, suffix), with = FALSE]))
add("(c) Table A3: person-level estimates = robustness.csv (person-level row) rounded",
    nrow(TABLES[["A3"]]) == 4 &&
      all(first_num(TABLES[["A3"]]$`Gap, autocracy (pp)`) == round(100 * plv("|Autocracy"), 1) + 0) &&
      all(first_num(TABLES[["A3"]]$`Democracy − autocracy (pp)`) == round(100 * plv("|Dem minus Aut (DiD)"), 1) + 0) &&
      all(first_num(TABLES[["A3"]]$`Ratio of ratios (dem./aut.)`) == round(plv("|RR Dem / Aut (ratio of ratios)"), 2)))
add("(c) Table A3: significance stars follow the p-values of the regime contrast in pp",
    identical(sub(".*\\]", "", TABLES[["A3"]]$`Democracy − autocracy (pp)`), stars(plv("|Dem minus Aut (DiD)|p"))))

R <- function(lab) rob_f[spec == lab]
add("(d) first and later portfolios partition the main sample",
    R("First portfolio of the career only")$n + R("Later portfolios of the career only")$n == model_info$main_n &&
      R("First portfolio of the career only")$events + R("Later portfolios of the career only")$events == model_info$main_events)
add("(d) reference variants: full main sample; both models converged",
    R(REFALL_LABEL)$n == model_info$main_n && R(REFMED_LABEL)$n == model_info$main_n &&
      R(REFMED_LABEL)$events == model_info$main_events && r_refall$converged && r_refmed$converged)
add("(d) median reference = median of the category predictions in each regime",
    all(vapply(1:2, function(i) near(med_ref[[i]]$p, median(sapply(cat_pred[[i]], `[[`, "p"))), logical(1))) &&
      nrow(ref_cats) == 2 * length(MEDCATS) && sum(ref_cats$holders) == d_base[group == REF, .N] &&
      sum(ref_cats$accessions) == d_base[group == REF, sum(y)])
add("(d) openings: the own accession is removed from the window count of every accession row",
    sum(d_open$own_change) == model_info$main_events &&
      all(d_open[y == 0, nchanges_other == nchanges_window]) && all(d_open$nchanges_other >= 0))
add("(d) openings (b): full main sample; turnover counts only transitions up to t0",
    R(OPEN1_LABEL)$n == model_info$main_n && all(d_open$prior_changes <= d_open$prior_obs_years) &&
      all(d_open$prior_obs_years <= 10) && r_prior$converged)
add("(d) cohorts: no analysed row enters before 1966; flow step = main sample before later rules",
    min(d_base$t0) == FIRST_COHORT && fl$rows[6] == nrow(pp_pop[eligible15 == TRUE & t0 >= FIRST_COHORT]) &&
      all(sample_pp(pp_pop, h = 5)$t0 >= FIRST_COHORT))
add("(d) person-level audit: future leaders = accessions + dropped + late accessions",
    person_audit[item == "main sample: future leaders (accession rows)"]$value ==
      sum(dp$y) + length(pl_fl_drp) + length(pl_late) && length(intersect(pl_fl_drp, pl_late)) == 0)
add("(d) stage model: full main sample, converged, stage cells add up",
    nobs(r_stage) == model_info$main_n && r_stage$converged && nrow(stage_tbl) == 3 &&
      d_stage[later == 0, .N] == R("First portfolio of the career only")$n)
add("(d) age: every country kept has birth year for at least 90% of its rows; no missing age in the model",
    all(age_c[country %in% d_age$country]$known >= AGE_COVER) && !anyNA(d_age$age) && R(AGE_LABEL)$n == nrow(d_age))
add("(d) person-level model: one row per person, converged, indicators match the holdings",
    !anyDuplicated(dp$pid) && nobs(r_person) == nrow(dp) && r_person$converged &&
      sum(dp$ever_defence) == uniqueN(hold[hgroup == "Defense"]$pid) &&
      R(PERSON_LABEL)$n == uniqueN(sample_pp(pp_pop_first)$pid))
add("(d) companion row: same rows and accessions as the age row",
    R(AGE0_LABEL)$n == R(AGE_LABEL)$n && R(AGE0_LABEL)$events == R(AGE_LABEL)$events && r_age0$converged)
add("(d) fixed effects: 36 countries and 11,096 rows dropped; reference level in autocracy higher than in the main model",
    fe_diag$countries_dropped == 36 && fe_diag$rows_dropped == 11096 &&
      fe_diag$reference_level_autocracy_fe > fe_diag$reference_level_autocracy_main)
add("(d) subtype contrasts: 20 rows; portfolio and reference counts = subtype model data",
    nrow(sc) == 20 && all(sc$ref_holders > 0) && all(vapply(seq_len(nrow(sc)), function(i)
      sc$events_portfolio[i] == ds[group == sc$group[i] & sub == sc$subtype[i], sum(y)] &&
      sc$ref_holders[i] == ds[group == REF & sub == sc$subtype[i], .N], logical(1))))
if (RUN_LOO) add("(d) leave-one-country-out: one refit per country with an autocratic Defence accession, all converged",
                 nrow(loo) == d_base[group == "Defense" & dem == 0 & y == 1, uniqueN(country)] && sum(loo$top15) == 15 &&
                   all(loo$converged) && all(loo$n < model_info$main_n))
add("(d) women x Defence: cell counts add up to all Defence holders; decision follows the 10-accession rule",
    sum(wd$holders) == d_base[group == "Defense", .N] && sum(wd$accessions) == d_base[group == "Defense", sum(y)] &&
      (wd_acc >= 10) == as.logical(fread(file.path(OUT_SUP, "women_defence_cell_decision.csv"))[item == "estimated"]$value))
add("(d) Holm adjustment over the 24 subtype tests",
    nrow(sub_tests) == 24 && isTRUE(all.equal(sub_tests$p_holm, p.adjust(sub_tests$p, "holm"))))
add("(d) fixed effects: 135 of 171 countries kept, 62 with both regimes",
    fe_diag$countries_kept == 135 && fe_diag$countries_with_both_regimes == 62 && uniqueN(d_base$country) == 171)

rrm <- rr[grepl("ratio of ratios", regime)]
add("(e) N = 62,755; 844 accessions; 419 future leaders; 33,768 people; 171 countries",
    nrow(d_base) == 62755 && sum(d_base$y) == 844 && uniqueN(d_base[y == 1]$pid) == 419 &&
      uniqueN(d_base$pid) == 33768 && uniqueN(d_base$country) == 171)
add("(e) 177 countries in WhoGov; 49 of them enter after 1966",
    uniqueN(w$country_isocode) == 177 && nrow(cov_first[first_year > FIRST_COHORT]) == 49)
add("(e) 349 persons held two or more high-prestige portfolios at once, 236 of them Defence and Interior",
    hp_persons_multi == 349 && hp_pairs[combination == "Defense + Interior"]$count == 236)
add("(e) person-level model: 33,740 people, 363 accessions; 55 late accessions, 1 future leader dropped",
    nrow(dp) == 33740 && sum(dp$y) == 363 && length(pl_late) == 55 && length(pl_fl_drp) == 1)
add("(e) H2 ratio of ratios 1.29 [0.71, 2.35], p = .41; H3 ratio of ratios 0.16 [0.09, 0.29]",
    identical(sprintf("%.2f [%.2f, %.2f]", rrm[group == "Finance"]$est, rrm[group == "Finance"]$lo, rrm[group == "Finance"]$hi),
              "1.29 [0.71, 2.35]") && sprintf("%.2f", rrm[group == "Finance"]$p) == "0.41" &&
      identical(sprintf("%.2f [%.2f, %.2f]", rrm[group == "Defense"]$est, rrm[group == "Defense"]$lo, rrm[group == "Defense"]$hi),
                "0.16 [0.09, 0.29]"))
PARL <- d_base[system_category == "Parliamentary democracy"]
add("(e) parliamentary democracies: Defence 6/418, below the reference group's 207/8,343",
    PARL[group == "Defense", sum(y)] == 6 && PARL[group == "Defense", .N] == 418 &&
      PARL[group == REF, sum(y)] == 207 && PARL[group == REF, .N] == 8343)
add("(e) subtype contrasts: parliamentary Defence row = 6/418 against 207/8,343",
    sc[subtype == "Parliamentary democracy" & group == "Defense", events_portfolio == 6 & holders_portfolio == 418 &
         ref_events == 207 & ref_holders == 8343])

grey_ok <- function(z) { m <- col2rgb(z); all(m[1, ] == m[2, ] & m[2, ] == m[3, ]) }
add("(f) every colour used in the figures is black, white or grey",
    grey_ok(c(STYLE$ink, STYLE$paper, STYLE$guide, FILLS)))
add("(f) regime coded by shape, fill and line type: filled circle/solid vs hollow triangle/dashed",
    SHAPES[["Democracy"]] == 21 && SHAPES[["Autocracy"]] == 24 && FILLS[["Democracy"]] == STYLE$ink &&
      FILLS[["Autocracy"]] == STYLE$paper && LTYS[["Democracy"]] == "solid" && LTYS[["Autocracy"]] != "solid")
add("(f) six figures written as PNG, named as in the article",
    all(file.exists(file.path(OUT_FIG, paste0(FIG_INFO$file, ".png")))))
add("(f) six tables written as CSV, named as in the article; one table object per file",
    all(file.exists(file.path(OUT_TAB, paste0(TABLE_INFO$file, ".csv")))) && length(TABLES) == nrow(TABLE_INFO))
add("(f) the output folder holds only PNG figures and CSV tables (and session_info.txt, written last)",
    all(tools::file_ext(setdiff(list.files(OUT, recursive = TRUE), "session_info.txt")) %in% c("png", "csv")))
add("(f) every supporting file is documented in SUPPORT_DOC",
    all(list.files(OUT_SUP) %in% names(SUPPORT_DOC)))


fwrite(CHECKS, file.path(OUT_SUP, "checks.csv"))
print(CHECKS[ok == FALSE])
cat(sum(CHECKS$ok), "of", nrow(CHECKS), "checks passed\n")
stopifnot(all(CHECKS$ok))

# index of the outputs
fwrite(rbind(
  FIG_INFO[,   .(file = file.path("figures", paste0(file, ".png")), label, description = title)],
  TABLE_INFO[, .(file = file.path("tables",  paste0(file, ".csv")), label, description = title)],
  data.table(file = file.path("supporting", names(SUPPORT_DOC)), label = "supporting",
             description = unname(SUPPORT_DOC))[file.exists(file.path(OUT, file))]),
  file.path(OUT, "output_index.csv"))
writeLines(capture.output(sessionInfo()), file.path(OUT, "session_info.txt"))
cat("ALL DONE\n")
