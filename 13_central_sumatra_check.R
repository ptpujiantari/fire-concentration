# Which half of the year burned most in central Sumatra (Riau area) each year?
# Compares the study's counts with the February and June fire events in Gaveau et al. (2014).
# Box: 0-2.5 N, 100-103.5 E, on the 50 km grid (EPSG:6933), Indonesia only.
kx <- 96486.28; ky <- 127730            # metres per degree near the equator
for (f in c("grid50_monthly_counts_2012_2018.csv", "grid50_monthly_counts.csv")) {
  d <- read.csv(f)
  lon <- (d$x50 + 0.5) * 50000 / kx; lat <- (d$y50 + 0.5) * 50000 / ky
  d <- d[d$country == "Indonesia" & lon > 100 & lon < 103.5 & lat > 0 & lat < 2.5, ]
  m <- xtabs(hotspots ~ year + factor(month, 1:12), d)
  share <- sapply(1:12, function(s) rowSums(m[, (s + 0:2 - 1) %% 12 + 1])) / rowSums(m) * 100
  print(cbind(m, total = rowSums(m), best_start = max.col(share), best_share = round(apply(share, 1, max))))
}
