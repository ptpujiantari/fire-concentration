# Added for the plain-language Results: the usual three fire months of each country, a worked example of
# calendar loss in central Sumatra, corrected p values for the country rainfall tests, loss and hotspot totals by year,
# and how far the best window moved. Base R only.
source("07_grid_analysis.R")
mon <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
name <- function(s) paste(mon[s], mon[(s + 1) %% 12 + 1], sep = "-")
wins <- sapply(1:12, function(s) (s + 0:2 - 1) %% 12 + 1)
cat("\n== PERIOD", yrs[1], "-", yrs[ny], "\n")
# country totals: three months with the most hotspots when all years are averaged, and the peak month in each year
sh <- t(sapply(countries, function(cn) { d <- raw[raw$country == cn, ]; m <- unclass(xtabs(hotspots ~ factor(year, yrs) + factor(month, 1:12), d)); p <- colMeans(m / rowSums(m)); w <- colSums(matrix(p[wins], 3))
  yb <- apply(m, 1, function(x) which.max(colSums(matrix(x[wins], 3)))); c(window = name(which.max(w)), share = round(100 * max(w), 1), peak = mon[which.max(p)], yearly = paste(name(yb), collapse = " "), mean_total = round(mean(rowSums(m))), total = paste(rowSums(m), collapse = " ")) }))
print(sh, quote = FALSE)
g <- cells(); m <- metrics(g)
cat("\nMost common fixed window of the 100 km units, % of unit-years\n")
for (cn in countries) { x <- sort(table(name(m$k[g$country == cn, ])), decreasing = TRUE); cat(cn, paste(names(x)[1:min(3, length(x))], round(100 * x[1:min(3, length(x))] / sum(x))), sep = "; "); cat("\n") }
cat("\nHolm correction of the nine country rainfall tests\n")
s <- read.csv(paste0("summary_grid_countries", tag, ".csv")); print(data.frame(country = s$country, p = signif(s$mm_gained_minus_lost.p, 2), holm = signif(p.adjust(s$mm_gained_minus_lost.p, "holm"), 2)))
cat("\nMove of the best window from the fixed window, months, % of unit-years\n"); dd <- abs((m$b - m$k + 5) %% 12 - 5); print(round(100 * prop.table(table(dd)), 1))
print(round(100 * prop.table(table(factor(g$country[row(dd)], countries), pmin(dd, 3)), 1), 0))
cat("Mean loss when moved", mean(m$L[dd > 0]), "\n")
# worked example
d <- raw[raw$country == "Indonesia", ]; lon <- (d$x50 + .5) * 50000 / 96486.28; lat <- (d$y50 + .5) * 50000 / 127730; d <- d[lon > 100 & lon < 103.5 & lat > 0 & lat < 2.5, ]
e <- unclass(xtabs(hotspots ~ factor(year, yrs) + factor(month, 1:12), d)); P <- 100 * e / rowSums(e); W <- sapply(1:12, function(s) rowSums(P[, wins[, s]]))
k <- sapply(1:ny, function(t) which.max(colMeans(W[-t, ]))); b <- max.col(W)
cat("\nCentral Sumatra example\n"); print(data.frame(year = yrs, fixed = name(k), share_fixed = round(W[cbind(1:ny, k)], 1), best = name(b), share_best = round(W[cbind(1:ny, b)], 1), loss = round(W[cbind(1:ny, b)] - W[cbind(1:ny, k)], 1), total = rowSums(e)))
