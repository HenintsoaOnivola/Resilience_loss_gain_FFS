# Figure: evolution of the variance deltas by resilience capacity, 2005-2025,
# for Mali (national), Bamako-Kati (urban lens), Mozambique and Solomon Islands.
# Line = weighted median |delta| (categories weighted equally); dashed = linear trend.
suppressMessages({library(data.table); library(ggplot2)})
out_dir <- "outputs"; fig_dir <- "figures"
nat <- fread(file.path(out_dir, "delta_distributions_by_capacity.csv"))[statistic == "variance"]
lab <- c(MLI = "Mali (UPU, national)", MOZ = "Mozambique (FCA)", SLB = "Solomon Islands (IS)")
nat[, panel := lab[country]]
# Bamako-Kati: same weighting as bamako_urban_lens.R
d <- fread(file.path(out_dir, if (file.exists(file.path(out_dir, "deltas_by_series.csv"))) "deltas_by_series.csv" else "deltas_by_series.csv.gz"))
d <- d[country == "MLI" & unit %in% c("Bamako", "Kati") & statistic == "variance"]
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
d[, n_cat := uniqueN(series_id), by = category]
d <- merge(d, cap, by = "category", allow.cartesian = TRUE)
wq <- function(v, w, p) { o <- order(v); v <- v[o]; w <- w[o] / sum(w); v[which(cumsum(w) >= p)[1]] }
bk <- d[, .(median_abs_delta = wq(abs(delta), 1 / n_cat, 0.5), q25_abs_delta = wq(abs(delta), 1 / n_cat, 0.25),
            q75_abs_delta = wq(abs(delta), 1 / n_cat, 0.75)), by = .(capacity, time)]
bk[, panel := "Bamako–Kati (UPU, urban lens)"]
p_dat <- rbind(nat[, .(panel, capacity, time, median_abs_delta, q25_abs_delta, q75_abs_delta)], bk)
p_dat[, panel := factor(panel, c("Mozambique (FCA)", "Mali (UPU, national)", "Bamako–Kati (UPU, urban lens)", "Solomon Islands (IS)"))]
tau <- p_dat[, .(tau = cor(time, median_abs_delta, method = "kendall")), by = .(panel, capacity)]
tau[, lbl := sprintf("%s: τ = %+.2f", capacity, tau)]
tl <- tau[, .(lbl = paste(lbl, collapse = "\n")), by = panel]
cols <- c(Absorptive = "#C0392B", Adaptive = "#2471A3", Transformative = "#7D8C3A")
p <- ggplot(p_dat, aes(time, median_abs_delta, colour = capacity, fill = capacity)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.2) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", linewidth = 0.5, formula = y ~ x) +
  geom_text(data = tl, aes(x = 2005, y = Inf, label = lbl), inherit.aes = FALSE, hjust = 0, vjust = 1.1, size = 3, family = "DejaVu Sans", lineheight = 0.95) +
  facet_wrap(~ panel, ncol = 2, scales = "free_y") +
  scale_colour_manual(values = cols) + scale_fill_manual(values = cols) +
  scale_x_continuous(breaks = seq(2005, 2025, 5)) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.45))) +
  labs(x = "End year of the later 5-year window", y = "Median |delta| of variance (categories weighted equally)",
       colour = "Capacity", fill = "Capacity") +
  theme_minimal(base_size = 11, base_family = "DejaVu Sans") + theme(legend.position = "bottom", panel.grid.minor = element_blank(),
                                        strip.text = element_text(face = "bold"))
ggsave(file.path(fig_dir, "fig5_variance_delta_trends_by_capacity.png"), p, width = 10, height = 7.5, dpi = 200, bg = "white")
print(tau)
