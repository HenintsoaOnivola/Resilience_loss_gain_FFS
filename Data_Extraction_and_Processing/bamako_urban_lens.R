# Urban and peri-urban lens for Mali: resilience signals from the admin2 series of
# Bamako (urban) and Kati (peri-urban) only, using the deltas computed by
# Compute_resilience.R (same weighting and signal rule as the national analysis).
suppressMessages(library(data.table))
out_dir <- "outputs"
d <- fread(file.path(out_dir, if (file.exists(file.path(out_dir, "deltas_by_series.csv"))) "deltas_by_series.csv" else "deltas_by_series.csv.gz"))
d <- d[country == "MLI" & unit %in% c("Bamako", "Kati")]
cap <- fread(text = "category|capacity
Climate and environmental hazards|Absorptive;Adaptive;Transformative
Conflict intensity exposure|Absorptive
Demographic change|Adaptive;Transformative
Agricultural production|Absorptive
Transport and market connectivity|Adaptive
Food availability|Absorptive
Market structure|Transformative
Food prices|Absorptive
Food security status|Absorptive", sep = "|")[, .(capacity = unlist(strsplit(capacity, ";"))), by = category]
d[, series_id := paste(category, indicator, unit)]
d[, n_cat := uniqueN(series_id), by = .(category)]
d <- merge(d, cap, by = "category", allow.cartesian = TRUE)
wq <- function(v, w) { o <- order(v); v <- v[o]; w <- w[o] / sum(w); v[which(cumsum(w) >= 0.5)[1]] }
m <- d[, .(median_abs_delta = wq(abs(delta), 1 / n_cat), n_series = uniqueN(series_id)),
       by = .(capacity, statistic, time)]
res <- m[, {
  k <- cor.test(time, median_abs_delta, method = "kendall", exact = FALSE)
  .(kendall_tau = round(unname(k$estimate), 2), p_value = round(k$p.value, 3),
    n_time = .N, n_series = max(n_series))
}, by = .(capacity, statistic)]
res[, signal := fifelse(kendall_tau >= 0.4, "loss", fifelse(kendall_tau <= -0.4, "gain", "no clear shift"))]
setorder(res, capacity, statistic)
print(res)
fwrite(res, file.path(out_dir, "resilience_signal_bamako_kati_urban_lens.csv"))
