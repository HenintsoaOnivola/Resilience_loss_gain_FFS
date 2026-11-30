###############################################################################
# Resilience loss and gain in frontier food systems
# Computing resilience over time - Figure 2 of resilience_framework.pdf
#
#   A. time series of all indicators of a resilience capacity / category
#   B. time-series statistics (variance, lag-1 autocorrelation, skewness) in
#      rolling windows of 5 years (win_years), on standardised data
#   C. changes of the statistics between consecutive windows (deltas)
#   D. distribution of the deltas of all indicators of a category (and of a
#      capacity) at each time stamp
#   E. shift of the distributions towards zero  -> resilience gain
#      shift away from zero                     -> resilience loss
#
# Countries: Mali (MLI), Mozambique (MOZ), Solomon Islands (SLB), 2000-2025
# Input   : indicators listed in data_table_indicators_2000-2025.docx (file / column /
#           row of each indicator), read from the processed tables in
#           "Data Collected 2000-2025"
#
# Exceptions in this run
#   - Urbanization level (5-year time step, 2000, 2005, ..., 2025): rolling windows of
#     6 years holding two consecutive observations, overlapping by one observation
#     (2000-2005, 2005-2010, ...). Only the variance can be computed from 2 points;
#     autocorrelation and skewness are left out for this indicator.
#   - Conflict intensity: months without conflict data are set to 0 from the start of
#     ACLED coverage of each country (zero_fill_start): 2000 for Mali and Mozambique,
#     2021 for Solomon Islands (ACLED coverage of the Solomon Islands starts in 2021).
#     Months before the start of coverage are left missing.
# Output  : ./outputs (tables), ./figures (png), ./outputs/resilience_findings.md
###############################################################################

library(data.table)
library(readxl)
library(officer)
library(ggplot2)
library(ggridges)
library(patchwork)

invisible(tryCatch(setwd(dirname(rstudioapi::getSourceEditorContext()$path)), error = function(e) NULL))
# project folder = first folder above the script that contains "Data Collected 2000-2025"
data_folder <- "Data Collected 2000-2025"
proj_dir <- normalizePath(".")
while (!dir.exists(file.path(proj_dir, data_folder)) && dirname(proj_dir) != proj_dir) proj_dir <- dirname(proj_dir)
if (!dir.exists(file.path(proj_dir, data_folder))) stop("'", data_folder, "' folder not found above ", getwd())
dc      <- file.path(proj_dir, data_folder)
out_dir <- "outputs"; fig_dir <- "figures"
dir.create(out_dir, showWarnings = FALSE); dir.create(fig_dir, showWarnings = FALSE)

###############################################################################
# 0. Parameters
###############################################################################
isos        <- c("MLI", "MOZ", "SLB")
country_lab <- c(MLI = "Mali", MOZ = "Mozambique", SLB = "Solomon Islands")
iso_of      <- c(Mali = "MLI", Mozambique = "MOZ", `Solomon Islands` = "SLB")
year_min    <- 2000
year_max    <- 2025
win_years   <- 5        # rolling window length (years)
min_cover   <- 0.8      # share of expected observations needed in a window
detrend     <- TRUE     # remove a linear trend inside each window before the stats ...
min_pts_detrend <- 5   # ... only when the window has at least this many points (with fewer
                        # points the residuals of a line have an almost fixed shape)
# indicators with a 5-year time step (exception): windows of two consecutive observations
step5_columns   <- c("urbanization_level")
deseason    <- TRUE     # remove the mean seasonal cycle of sub-annual series
trend_cut   <- 0.4      # |Kendall tau| above which a shift of the distribution is called

###############################################################################
# 1. Categories and resilience capacities
#    category names = 'Category' column of data_table_completed_v2.docx
#    capacities     = 'Type of resilience capacity affected' in Table 1
###############################################################################
cat_map <- fread(text = "
dimension|category|capacity
External drivers|Climate and environmental hazards|Absorptive;Adaptive;Transformative
External drivers|Risk and vulnerability to climate and environmental hazards|Adaptive
External drivers|Conflict intensity exposure|Absorptive
External drivers|Demographic change|Adaptive;Transformative
External drivers|Market dependence and trade exposure|Transformative
External drivers|Governance and institutional quality|Adaptive;Transformative
Food supply chain|Agricultural production|Absorptive
Food supply chain|Fisheries and aquaculture|Absorptive
Food supply chain|Livelihood diversification|Adaptive
Food supply chain|Transport and market connectivity|Adaptive
Food supply chain|Food imports|Transformative
Food environment|Food availability|Absorptive
Food environment|Market structure|Transformative
Food environment|Food prices|Absorptive
Food environment|Food affordability|Adaptive
Food environment|Food safety and quality|Transformative
Consumer behavior|Food preferences and norms|Transformative
Consumer behavior|Nutrition knowledge and practices|Adaptive
Consumer behavior|Coping strategies, including purchasing power|Absorptive
Consumer behavior|Dietary patterns|Absorptive;Adaptive
Food system outcomes|Food security status|Absorptive
Food system outcomes|Nutrition outcomes|Adaptive
Food system outcomes|Livelihoods and income (economic outcomes)|Adaptive
Food system outcomes|Environmental outcomes|Transformative
Food system outcomes|Health outcomes|Transformative", sep = "|")
cap_long <- cat_map[, .(capacity = trimws(unlist(strsplit(capacity, ";")))), by = .(dimension, category)]

###############################################################################
# 2. Indicator selection and extraction from data_table_indicators.docx
#    Every row of the table = one indicator. The script reads, for each row:
#      File   : path in "Data Collected" (+ sheet name for Excel files)
#      Column : column(s) holding the values (several columns separated by ";")
#      Row    : row filter, e.g. "indicator = GOV_WGI_CC.EST" ("all"/blank = all rows)
#    Rows with status "Dropped" or without file/column are skipped.
#    Output: one long table (country, unit, indicator, category, t, freq, value)
###############################################################################

## 2.1 read the table (merged Dimension / Category cells are filled downwards)
tab_file <- file.path(proj_dir, "data_table_indicators_2000-2025.docx")
cells <- as.data.table(docx_summary(read_docx(tab_file)))[content_type == "table cell"]
tab <- dcast(cells[, .(row_id, cell_id, text)], row_id ~ cell_id, value.var = "text")
hdr <- unlist(tab[row_id == 1, -1])
tab <- tab[row_id > 1]
setnames(tab, c("row_id", hdr))
std <- c(Dimension = "dimension", Category = "category", Indicator = "indicator", Column = "column",
         Row = "row_filter", Status = "status")
setnames(tab, names(std), std, skip_absent = TRUE)
setnames(tab, grep("^File", names(tab), value = TRUE), "file")
# keep only the columns used here (others, e.g. the "Coverage 2000-2025" column, are ignored)
tab <- tab[, intersect(c("row_id", "dimension", "category", "indicator", "file", "column", "row_filter", "status"),
                       names(tab)), with = FALSE]
if (!"status" %in% names(tab)) tab[, status := ""]          # the 2000-2025 table has no Status column
for (v in c("dimension", "category", "indicator", "file", "column", "row_filter", "status"))
  tab[, (v) := trimws(fifelse(is.na(get(v)), "", get(v)))]
fill_down <- function(x) { for (i in seq_along(x)[-1]) if (x[i] == "") x[i] <- x[i - 1]; x }
tab[, dimension := fill_down(dimension)]
tab[, category := fill_down(category)]
tab[, category := gsub("\\s+", " ", category)]
tab[, table_row := .I]

## 2.2 one line per (indicator, column); skip dropped or empty rows
sel <- tab[!grepl("^Dropped", status, ignore.case = TRUE) & !file %in% c("", "—", "-") & column != ""]
sel <- sel[, .(column = trimws(unlist(strsplit(column, ";")))), by = .(table_row, dimension, category, indicator, file, row_filter, status)]
sel <- sel[column != ""]
sel[, n_col := .N, by = table_row]
sel[n_col > 1, indicator := paste0(indicator, " [", column, "]")]
sel[, sheet := fifelse(grepl('\\(sheet "', file), sub('.*\\(sheet "([^"]+)"\\).*', "\\1", file), NA_character_)]
sel[, path := trimws(sub('\\s*\\(sheet "[^"]+"\\)', "", file))]
unknown <- setdiff(unique(sel$category), cat_map$category)
if (length(unknown)) warning("Categories not in the capacity map (section 1): ", paste(unknown, collapse = "; "))

## 2.3 generic extraction
# how duplicated observations (same country / unit / time) are combined, by column.
# IDP_number: rows mix national, admin1 and admin2 reports -> the maximum is the national total.
agg_rule  <- c(IDP_number = "max", normalized_fatality = "sum")      # default: mean
# event-based monthly series: months missing from the file mean "no event" -> 0
zero_fill <- c("normalized_fatality")
# first year of ACLED coverage per country: zeros are only filled from this year on
zero_fill_start <- c(MLI = 2000, MOZ = 2000, SLB = 2021)

country_cols <- c("iso3", "country_iso3", "country", "Area", "country_name", "unit_id")
# column names in the table are matched exactly, then ignoring case, then allowing one
# typing error (e.g. "nurned_area_pct" -> "burned_area_pct"); corrections are logged
match_column <- function(col, cols) {
  if (col %in% cols) return(col)
  hit <- cols[tolower(cols) == tolower(col)]
  if (length(hit) == 1) return(hit)
  hit <- agrep(col, cols, max.distance = 1, ignore.case = TRUE, value = TRUE)
  hit <- hit[abs(nchar(hit) - nchar(col)) <= 1]
  if (length(hit) == 1) hit else NA_character_
}
year_cols    <- c("year", "Year", "date")
file_cache <- list()
read_source <- function(path, sheet) {
  key <- paste(path, sheet)
  if (is.null(file_cache[[key]])) {
    f <- file.path(dc, path)
    file_cache[[key]] <<- if (grepl("\\.xlsx?$", f)) as.data.table(read_excel(f, sheet = if (is.na(sheet)) 1 else sheet))
                          else fread(f, header = TRUE)
  }
  copy(file_cache[[key]])
}
apply_filter <- function(d, flt) {
  if (flt == "" || tolower(flt) == "all") return(d)
  for (cond in trimws(unlist(strsplit(flt, ";|&")))) {
    cv <- trimws(strsplit(cond, "=")[[1]])
    d <- d[as.character(get(cv[1])) == cv[2]]
  }
  d
}
extract_one <- function(s) {
  if (!file.exists(file.path(dc, s$path))) return(list(msg = "file not found"))
  d <- read_source(s$path, s$sheet)
  col <- match_column(s$column, names(d))
  if (is.na(col)) return(list(msg = "column not found"))
  note <- if (col != s$column) paste0("ok (column '", s$column, "' read as '", col, "')") else "ok"
  s <- copy(s)[, column := col]
  d <- tryCatch(apply_filter(d, s$row_filter), error = function(e) NULL)
  if (is.null(d)) return(list(msg = "row filter column not found"))
  cc <- intersect(country_cols, names(d))[1]; yc <- intersect(year_cols, names(d))[1]
  if (is.na(cc) || is.na(yc)) return(list(msg = "no country or year column"))
  ctry <- as.character(d[[cc]]); ctry <- fifelse(ctry %in% isos, ctry, unname(iso_of[ctry]))
  yr <- as.numeric(d[[yc]])
  freq <- if ("quarter" %in% names(d)) 4 else if ("month" %in% names(d)) 12 else 1
  t <- if (freq == 4) yr + (d$quarter - 1) / 4 else if (freq == 12) yr + (d$month - 1) / 12 else yr
  unit <- if ("admin2" %in% names(d)) as.character(d$admin2) else if ("pgid" %in% names(d)) paste0("cell_", d$pgid) else
          if (all(c("lat", "lon") %in% names(d))) paste0("cell_", d$lat, "_", d$lon) else "national"
  out <- data.table(country = ctry, unit = unit, t = round(t, 4), value = suppressWarnings(as.numeric(d[[s$column]])))
  out <- out[!is.na(country) & !is.na(t) & !is.na(value) & is.finite(value)]
  rule <- if (s$column %in% names(agg_rule)) agg_rule[[s$column]] else "mean"
  out <- out[, .(value = switch(rule, max = max(value), sum = sum(value), mean(value))), by = .(country, unit, t)]
  if (s$column %in% zero_fill && freq > 1 && nrow(out)) {
    # every month from the start of coverage to year_max without a record = no conflict = 0
    grid <- out[, CJ(unit = unique(unit), t = round(seq(max(year_min, zero_fill_start[[country[1]]]), year_max + 1 - 1 / freq, by = 1 / freq), 4)), by = country]
    out <- merge(grid, out, by = c("country", "unit", "t"), all.x = TRUE)
    out[is.na(value), value := 0]
  }
  out[, `:=`(indicator = s$indicator, category = s$category, freq = freq,
             step5 = s$column %in% step5_columns)]
  list(msg = note, data = out)
}
series <- list(); selection_log <- list()
for (i in seq_len(nrow(sel))) {
  s <- sel[i]
  res <- extract_one(s)
  n_in <- if (!is.null(res$data)) nrow(res$data[t >= year_min & t < year_max + 1]) else 0L
  selection_log[[i]] <- s[, .(table_row, dimension, category, indicator, file, column, row_filter,
                              extraction = res$msg, n_obs_2000_2025 = n_in)]
  if (!is.null(res$data)) series[[length(series) + 1]] <- res$data
}
selection_log <- rbindlist(selection_log)
fwrite(selection_log, file.path(out_dir, "indicator_selection_log.csv"))
if (any(!startsWith(selection_log$extraction, "ok")))
  warning("Some indicators could not be extracted - see outputs/indicator_selection_log.csv")

dat <- rbindlist(series)
dat <- dat[country %in% isos & t >= year_min & t < year_max + 1]
dat <- merge(dat, cat_map[, .(category, dimension)], by = "category")
dat[, series_id := paste(country, category, indicator, unit, sep = " | ")]
dat <- dat[, .(value = mean(value)), by = .(series_id, country, dimension, category, indicator, unit, t, freq, step5)]
setorder(dat, series_id, t)

###############################################################################
# 3. Standardisation (step A)
#    sub-annual series: mean seasonal cycle removed first
#    every series: z-score over 2000-2025 (zero-variance series are dropped)
###############################################################################
if (deseason) {
  dat[freq > 1, season := round((t %% 1) * freq)]
  dat[freq > 1, value := value - mean(value), by = .(series_id, season)]
  dat[, season := NULL]
}
dat[, `:=`(mu = mean(value), sdv = sd(value), n_obs = .N), by = series_id]
dat <- dat[!is.na(sdv) & sdv > 0]
dat[, z := (value - mu) / sdv]

###############################################################################
# 4. Rolling-window statistics (step B)
#    windows: [y, y + 5) for y = 2000 ... 2021, labelled by their last year (2004 ... 2025)
#    5-year-step indicators (urbanization): windows of two consecutive observations
#    (2000-2005, 2005-2010, ..., 2020-2025), labelled by their last year; variance only
###############################################################################
skewness <- function(x) { x <- x[!is.na(x)]; n <- length(x); s <- sqrt(mean((x - mean(x))^2))
  if (n < 3 || s < 1e-10) NA_real_ else mean((x - mean(x))^3) / s^3 }
ac1 <- function(x) { if (sum(!is.na(x)) < 4) return(NA_real_)
  a <- x[-length(x)]; b <- x[-1]; ok <- !is.na(a) & !is.na(b)
  if (sum(ok) < 3 || sd(a[ok]) < 1e-10 || sd(b[ok]) < 1e-10) NA_real_ else cor(a[ok], b[ok]) }

win_starts <- year_min:(year_max - win_years + 1)
win_stats <- rbindlist(lapply(win_starts, function(y0) {
  w <- dat[t >= y0 & t < y0 + win_years]
  w[, {
    expected <- win_years * freq[1]
    if (.N < min_cover * expected) NULL else {
      # regular grid so that lag-1 pairs are consecutive observations
      g <- seq(y0, y0 + win_years - 1 / freq[1], by = 1 / freq[1])
      x <- z[match(round(g * freq[1]), round(t * freq[1]))]
      if (detrend && sum(!is.na(x)) >= min_pts_detrend) { ok <- !is.na(x); x[ok] <- residuals(lm(x[ok] ~ g[ok])) }
      .(variance = var(x, na.rm = TRUE), autocorrelation = ac1(x), skewness = skewness(x),
        n_window = sum(!is.na(x)))
    }
  }, by = .(series_id, country, dimension, category, indicator, unit, freq)][, `:=`(win_start = y0, time = y0 + win_years - 1)]
}))
# 5-year-step series (exception): pairs of consecutive observations, overlapping by one
win_stats_step5 <- if (any(dat$step5)) dat[step5 == TRUE, {
  o <- order(t); tt <- t[o]; zz <- z[o]
  if (length(tt) < 2) NULL else .(win_start = tt[-length(tt)], time = tt[-1],
    variance = mapply(function(a, b) var(c(a, b)), zz[-length(zz)], zz[-1]),
    autocorrelation = NA_real_, skewness = NA_real_, n_window = 2L)
}, by = .(series_id, country, dimension, category, indicator, unit, freq)] else NULL
win_stats <- rbind(win_stats[!series_id %in% dat[step5 == TRUE, series_id]],   # regular windows
                   win_stats_step5, use.names = TRUE, fill = TRUE)
win_long <- melt(win_stats, measure.vars = c("variance", "autocorrelation", "skewness"),
                 variable.name = "statistic", value.name = "stat", variable.factor = FALSE)

###############################################################################
# 5. Deltas between consecutive windows (step C)
#    delta at time t = stat(window ending t) - stat(window ending t-1)
#    (5-year-step indicators: stat(window ending t) - stat(window ending t-5))
###############################################################################
setorder(win_long, series_id, statistic, time)
win_long[, step := fifelse(series_id %in% dat[step5 == TRUE, series_id], 5, 1)]
win_long[, `:=`(delta = stat - shift(stat), prev_time = shift(time)), by = .(series_id, statistic)]
win_long[prev_time != time - step, delta := NA]     # only consecutive windows
deltas <- win_long[!is.na(delta)][, c("step", "prev_time") := NULL]
deltas[, n_series_cat := uniqueN(series_id), by = .(country, category)]
deltas_cap <- merge(deltas, cap_long[, .(category, capacity)], by = "category", allow.cartesian = TRUE)

###############################################################################
# 6. Distributions of the deltas through time (step D) and shift (step E)
#    Category level: all deltas of all indicators/units of the category.
#    Capacity level: all deltas of the categories of the capacity; each category
#    weighted equally (weight 1 / number of series of the category) so that
#    gridded or admin2 categories do not dominate.
###############################################################################
wquant <- function(x, w, p) { o <- order(x); x <- x[o]; w <- w[o] / sum(w); x[which(cumsum(w) >= p)[1]] }
summarise_dist <- function(d, by) {
  d[, .(n_deltas = .N, n_series = uniqueN(series_id),
        median_delta = wquant(delta, 1 / n_series_cat, 0.5),
        median_abs_delta = wquant(abs(delta), 1 / n_series_cat, 0.5),
        q25_abs_delta = wquant(abs(delta), 1 / n_series_cat, 0.25),
        q75_abs_delta = wquant(abs(delta), 1 / n_series_cat, 0.75),
        share_positive = sum((delta > 0) / n_series_cat) / sum(1 / n_series_cat)), by = by]
}
dist_cat <- summarise_dist(deltas, c("country", "dimension", "category", "statistic", "time"))
dist_cap <- summarise_dist(deltas_cap, c("country", "capacity", "statistic", "time"))

# shift of the distribution through time: Kendall tau between time and the median |delta|
# tau > 0 : deltas move away from zero -> resilience loss
# tau < 0 : deltas move towards zero  -> resilience gain
classify <- function(d, by) {
  d[, {
    ok <- !is.na(median_abs_delta)
    kt <- if (sum(ok) >= 4) suppressWarnings(cor.test(time[ok], median_abs_delta[ok], method = "kendall", exact = TRUE)) else NULL
    tau <- if (is.null(kt)) NA_real_ else unname(kt$estimate)
    .(n_time = sum(ok), kendall_tau = tau, p_value = if (is.null(kt)) NA_real_ else kt$p.value,
      first_median_abs = median_abs_delta[ok][1], last_median_abs = tail(median_abs_delta[ok], 1),
      signal = fifelse(is.na(tau), "insufficient data",
                       fifelse(tau >= trend_cut, "resilience loss",
                               fifelse(tau <= -trend_cut, "resilience gain", "no clear shift"))))
  }, by = by]
}
trend_cat <- classify(dist_cat, c("country", "dimension", "category", "statistic"))
trend_cap <- classify(dist_cap, c("country", "capacity", "statistic"))

# robustness: same signal computed only from series that have a delta at every time
# stamp (a balanced panel), so that indicators entering late (OSM from 2008, IPC/CH and
# DTM from 2014, ...) do not change the make-up of the distributions over time
n_stamps <- deltas[, .(n_t = uniqueN(time)), by = .(series_id, statistic)]
full_n   <- deltas[, .(n_t_max = uniqueN(time)), by = statistic]
n_stamps <- merge(n_stamps, full_n, by = "statistic")
balanced_ids <- n_stamps[n_t == n_t_max | (series_id %in% dat[step5 == TRUE, series_id] & n_t >= 4), .(series_id, statistic)]
deltas_bal <- merge(deltas, balanced_ids, by = c("series_id", "statistic"))
deltas_bal[, n_series_cat := uniqueN(series_id), by = .(country, category)]
deltas_bal_cap <- merge(deltas_bal, cap_long[, .(category, capacity)], by = "category", allow.cartesian = TRUE)
trend_cap_bal <- classify(summarise_dist(deltas_bal_cap, c("country", "capacity", "statistic", "time")),
                          c("country", "capacity", "statistic"))

# overall signal per capacity: majority vote of the three statistics
overall_cap <- trend_cap[, .(loss = sum(signal == "resilience loss"), gain = sum(signal == "resilience gain"),
                             mean_tau = mean(kendall_tau, na.rm = TRUE)), by = .(country, capacity)]
overall_cap[, overall := fifelse(loss >= 2, "resilience loss", fifelse(gain >= 2, "resilience gain",
                         fifelse(mean_tau >= trend_cut / 2, "tendency to loss",
                         fifelse(mean_tau <= -trend_cut / 2, "tendency to gain", "mixed / stable"))))]

## save tables
inventory <- dat[, .(n_obs = .N, first = min(t), last = max(t), freq = freq[1]),
                 by = .(country, dimension, category, indicator, unit)]
inventory_ind <- inventory[, .(n_units = .N, freq = freq[1], first = min(first), last = max(last)),
                           by = .(country, dimension, category, indicator)]
used <- unique(win_stats[, .(country, category, indicator, unit)])[, .(n_units_with_stats = .N), by = .(country, category, indicator)]
inventory_ind <- merge(inventory_ind, used, by = c("country", "category", "indicator"), all.x = TRUE)
inventory_ind[is.na(n_units_with_stats), n_units_with_stats := 0L]
fwrite(inventory_ind, file.path(out_dir, "indicator_inventory.csv"))
fwrite(win_stats, file.path(out_dir, "rolling_window_statistics.csv"))
fwrite(deltas[, .(country, dimension, category, indicator, unit, statistic, time, stat, delta)],
       file.path(out_dir, "deltas_by_series.csv"))
fwrite(dist_cat, file.path(out_dir, "delta_distributions_by_category.csv"))
fwrite(dist_cap, file.path(out_dir, "delta_distributions_by_capacity.csv"))
fwrite(trend_cat, file.path(out_dir, "resilience_signal_by_category.csv"))
fwrite(trend_cap, file.path(out_dir, "resilience_signal_by_capacity.csv"))
fwrite(overall_cap, file.path(out_dir, "resilience_signal_overall.csv"))
fwrite(trend_cap_bal, file.path(out_dir, "resilience_signal_by_capacity_balanced_series.csv"))

###############################################################################
# 7. Figures
###############################################################################
stat_lab <- c(variance = "Delta variance", autocorrelation = "Delta autocorrelation (lag-1)",
              skewness = "Delta skewness")
cap_cols <- c(Absorptive = "#2a78b5", Adaptive = "#e08a1e", Transformative = "#3d9a5f")
sig_cols <- c(`resilience loss` = "#c0392b", `no clear shift` = "#d9d9d9", `resilience gain` = "#2c7fb8",
              `insufficient data` = "#ffffff")
# with many time stamps, label every 5th year on the y axis
y_breaks <- function(x) x[as.integer(x) %% 5 == 0]
theme_set(theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(),
                                                strip.text = element_text(face = "bold")))
clip <- function(x, p = 0.01) { q <- quantile(x, c(p, 1 - p), na.rm = TRUE); pmin(pmax(x, q[1]), q[2]) }

# 7.1 Ridgelines of the delta distributions by capacity (Fig. 2 D-E), one per country
for (iso in isos) {
  d <- deltas_cap[country == iso]
  d[, delta_c := clip(delta), by = statistic]
  d[, statistic := factor(statistic, names(stat_lab), stat_lab)]
  p <- ggplot(d, aes(x = delta_c, y = factor(time), fill = capacity, weight = 1 / n_series_cat)) +
    geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey40") +
    geom_density_ridges(scale = 1.6, alpha = 0.75, colour = "white", linewidth = 0.2,
                        rel_min_height = 0.005, stat = "density", aes(height = after_stat(density)), trim = TRUE) +
    facet_grid(capacity ~ statistic, scales = "free_x") +
    scale_fill_manual(values = cap_cols, guide = "none") + scale_y_discrete(breaks = y_breaks) +
    labs(x = paste0("Delta (change of the statistic between consecutive ", win_years, "-year windows, standardised data)"),
         y = "Time stamp (end of window)",
         title = paste0(country_lab[iso], ": distribution of the deltas by resilience capacity"),
         subtitle = "Each category weighted equally. Distributions moving towards 0 = resilience gain; away from 0 = resilience loss")
  suppressWarnings(ggsave(file.path(fig_dir, paste0("fig1_delta_distributions_capacity_", iso, ".png")), p, width = 11, height = 8, dpi = 200, bg = "white"))
}

# 7.2 Ridgelines by category, one figure per country and capacity
for (iso in isos) for (cp in names(cap_cols)) {
  cats <- cap_long[capacity == cp, category]
  d <- deltas[country == iso & category %in% cats]
  if (!nrow(d)) next
  d[, delta_c := clip(delta), by = statistic]
  d[, statistic := factor(statistic, names(stat_lab), stat_lab)]
  d[, category_lab := factor(sapply(category, function(s) paste(strwrap(s, 26), collapse = "\n")))]
  dense <- d[n_series_cat > 15]; sparse <- d[n_series_cat <= 15]
  p <- ggplot(mapping = aes(x = delta_c, y = factor(time))) +
    geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey40") +
    geom_density_ridges(data = dense, fill = cap_cols[[cp]], alpha = 0.75, colour = "white", linewidth = 0.2,
                        scale = 1.5, rel_min_height = 0.005, stat = "density",
                        aes(height = after_stat(density)), trim = TRUE) +
    geom_point(data = sparse, shape = 21, size = 1.8, fill = cap_cols[[cp]], colour = "grey20", stroke = 0.25, alpha = 0.85) +
    facet_grid(category_lab ~ statistic, scales = "free_x", drop = FALSE) + scale_y_discrete(breaks = y_breaks) +
    labs(x = "Delta (standardised data)", y = "Time stamp (end of window)",
         title = paste0(country_lab[iso], " - ", cp, " capacity: deltas by category"),
         caption = "Density ridges for categories with more than 15 series (admin2 units / grid cells); points = individual deltas for categories with 15 series or fewer.") +
    theme(strip.text.y = element_text(angle = 0, hjust = 0, size = 8))
  suppressWarnings(ggsave(file.path(fig_dir, paste0("fig2_delta_distributions_", tolower(cp), "_", iso, ".png")), p,
         width = 11, height = 1.4 + 1.6 * length(unique(d$category)), dpi = 180, bg = "white", limitsize = FALSE))
}

# 7.3 Evolution of the median |delta| (distance of the distribution from zero)
d <- copy(dist_cap)
d[, statistic := factor(statistic, names(stat_lab), stat_lab)]
d[, country := country_lab[country]]
p <- ggplot(d, aes(time, median_abs_delta, colour = capacity)) +
  geom_ribbon(aes(ymin = q25_abs_delta, ymax = q75_abs_delta, fill = capacity), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.4) +
  facet_grid(statistic ~ country, scales = "free_y") +
  scale_colour_manual(values = cap_cols) + scale_fill_manual(values = cap_cols) +
  labs(x = "Time stamp (end of window)", y = "Median |Delta| (band: interquartile range)", colour = NULL, fill = NULL,
       title = "Distance of the delta distributions from zero, by resilience capacity",
       subtitle = "Rising = distributions moving away from zero (resilience loss); falling = towards zero (resilience gain)") +
  theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "fig3_median_abs_delta_capacity.png"), p, width = 11, height = 7.5, dpi = 200, bg = "white")

# 7.4 Signal heatmap: category x statistic x country
d <- merge(trend_cat, cat_map[, .(category)], by = "category")
d[, category := factor(category, rev(cat_map$category))]
d[, statistic := factor(statistic, names(stat_lab), c("Var.", "AC-1", "Skew."))]
d[, country := country_lab[country]]
p <- ggplot(d, aes(statistic, category, fill = kendall_tau)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  geom_text(aes(label = ifelse(is.na(kendall_tau), "", sprintf("%.2f", kendall_tau))), size = 2.6) +
  facet_grid(dimension ~ country, scales = "free_y", space = "free_y") +
  scale_fill_gradient2(low = "#2c7fb8", mid = "#f7f7f7", high = "#c0392b", midpoint = 0, limits = c(-1, 1),
                       na.value = "grey90", name = "Kendall tau of\nmedian |Delta| vs time") +
  labs(x = NULL, y = NULL, title = "Shift of the delta distributions through time, by category",
       subtitle = "Red: moving away from zero (resilience loss) - Blue: moving towards zero (resilience gain) - Grey: not enough data") +
  theme(strip.text.y = element_text(angle = 0, hjust = 0), panel.grid = element_blank())
ggsave(file.path(fig_dir, "fig4_signal_heatmap_category.png"), p, width = 11, height = 10, dpi = 200, bg = "white")

###############################################################################
# 8. Written summary of the findings
###############################################################################
fmt <- function(x) sprintf("%+.2f", x)
# smallest |tau| with an exact two-sided p < 0.05 for n time stamps
crit_tau <- function(n) { x <- 1:n; y <- 1:n; best <- NA_real_
  repeat { p <- suppressWarnings(cor.test(x, y, method = "kendall", exact = TRUE)$p.value)
           if (p < 0.05) best <- cor(x, y, method = "kendall") else break
           i <- which(diff(y) > 0)[1]; if (is.na(i)) break; y[c(i, i + 1)] <- y[c(i + 1, i)] }
  best }
lines <- c("# Resilience loss and gain - summary of the delta analysis", "",
           sprintf("Windows of %d years (%d-%d to %d-%d); deltas between consecutive windows, time stamps %d-%d.",
                   win_years, year_min, year_min + win_years - 1, year_max - win_years + 1, year_max,
                   year_min + win_years, year_max),
           sprintf("Data standardised (z-scores per series%s%s). Signal: Kendall tau of the median |delta| over time (|tau| >= %.1f).",
                   if (deseason) ", seasonal cycle removed" else "", if (detrend) paste0(", linear detrending in windows with at least ", min_pts_detrend, " points") else "", trend_cut),
           "")
for (iso in isos) {
  lines <- c(lines, paste0("## ", country_lab[iso]), "")
  oc <- overall_cap[country == iso]
  for (cp in names(cap_cols)) {
    r <- oc[capacity == cp]; tc <- trend_cap[country == iso & capacity == cp]
    tp <- function(st) sprintf("%s (p=%.2f)", fmt(tc[statistic == st, kendall_tau]), tc[statistic == st, p_value])
    tb <- trend_cap_bal[country == iso & capacity == cp]
    tbp <- function(st) fmt(tb[statistic == st, kendall_tau])
    lines <- c(lines, sprintf("- **%s capacity**: %s - tau variance %s, autocorrelation %s, skewness %s. Series present throughout only: variance %s, autocorrelation %s, skewness %s.", cp,
                              r$overall, tp("variance"), tp("autocorrelation"), tp("skewness"),
                              tbp("variance"), tbp("autocorrelation"), tbp("skewness")))
  }
  tcc <- trend_cat[country == iso & !is.na(kendall_tau), .(tau = mean(kendall_tau), n_loss = sum(signal == "resilience loss"),
                                                           n_gain = sum(signal == "resilience gain")), by = category]
  lo <- tcc[n_loss >= 2][order(-tau)]; ga <- tcc[n_gain >= 2][order(tau)]
  lines <- c(lines, "",
             paste0("  Categories with loss signals in at least 2 of 3 statistics: ",
                    if (nrow(lo)) paste(lo$category, collapse = "; ") else "none"),
             paste0("  Categories with gain signals in at least 2 of 3 statistics: ",
                    if (nrow(ga)) paste(ga$category, collapse = "; ") else "none"), "")
}
nod <- inventory_ind[n_units_with_stats == 0, .(indicators = paste(unique(indicator), collapse = ", ")), by = country]
lines <- c(lines, "## Caveat",
           sprintf("With %d years of data there are %d overlapping windows and %d time stamps of deltas: a Kendall tau must reach about %.2f (p < 0.05) to be statistically clear. Signals are indicative, not conclusive.",
                   year_max - year_min + 1, length(win_starts), length(win_starts) - 1, crit_tau(length(win_starts) - 1)),
           "Exceptions: urbanization level (5-year time step) uses windows of two consecutive observations (2000-2005, 2005-2010, ...), so only its variance is analysed and its deltas exist at 2010, 2015, 2020 and 2025; conflict intensity months without records are set to 0 from the start of ACLED coverage (2000 for MLI and MOZ, 2021 for SLB).",
           "Windows overlap by 4 of 5 years, so consecutive deltas are not independent: Kendall p-values are optimistic. The |tau| >= 0.4 rule is kept as the signal criterion.",
           "Robustness: several indicators only start after 2005 (OpenStreetMap 2008, IPC/CH and DTM 2014, floods 2015 ...), which changes which series make up the distributions over time. The 'series present throughout' taus (resilience_signal_by_capacity_balanced_series.csv) use only series with a delta at every time stamp; signals that hold there are not caused by series entering late.",
           if (win_years < 4) paste0("With ", win_years, "-year windows an annual series has ", win_years, " points per window: lag-1 autocorrelation cannot be estimated (fewer than 3 pairs), so the autocorrelation results only come from the quarterly and monthly series (climate hazards, climate risk, conflict, IDPs). Skewness of ", win_years, " points is bounded (|skewness| <= 0.71) and very noisy.") else "", "")
lines <- c(lines, paste0("## Indicators without enough observations for a ", win_years, "-year window"),
           paste0("- ", country_lab[nod$country], ": ", nod$indicators))
writeLines(lines, file.path(out_dir, "resilience_findings.md"))
message("Done: ", uniqueN(dat$series_id), " standardised series, ", nrow(deltas), " deltas.")
