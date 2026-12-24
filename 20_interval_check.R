# Uncertainty of calendar loss when places and years are both resampled, done in two ways.
# (A) The calculated losses are resampled: 200 km blocks within each country, and years. Calendars stay as they were. This is version (7) of script 16.
# (B) The years are resampled, the same years for every country, and every calendar is chosen again. All copies of the tested year are left out of its own calendar,
#     so no calendar is tested on a year that helped to build it. Base R only. PERIOD=early repeats it for 2012-2018.
source("07_grid_analysis.R"); options(width = 150, digits = 3); set.seed(1); nsim <- 2000
g <- cells(); m <- metrics(g); L <- m$L; nc <- length(g$id); W <- 100 * win(g$A)
xy <- do.call(rbind, lapply(strsplit(g$id, "|", fixed = TRUE), function(s) as.integer(s[2:3])))
block <- paste(g$country, floor(xy[, 1] / 2), floor(xy[, 2] / 2)); rows <- lapply(countries, function(v) { i <- which(g$country == v); split(i, block[i]) })
draw_cells <- function(sp) unlist(sp[sample(length(sp), replace = TRUE)])

A <- sapply(rows, function(sp) replicate(nsim, mean(L[draw_cells(sp), sample(ny, replace = TRUE)])))

one <- function() {
  repeat { y <- sample(ny, replace = TRUE); if (length(unique(y)) > 1) break }
  times <- tabulate(y, ny); total <- 0; for (t in 1:ny) total <- total + times[t] * W[, t, ]
  loss <- 0
  for (t in which(times > 0)) { k <- max.col(total - times[t] * W[, t, ], "first"); loss <- loss + times[t] * (W[cbind(1:nc, t, m$b[, t])] - W[cbind(1:nc, t, k)]) }
  sapply(rows, function(sp) mean(loss[draw_cells(sp)])) / ny
}
B <- t(replicate(nsim, one())); colnames(A) <- colnames(B) <- countries
ci <- function(X) t(apply(X, 2, quantile, c(.025, .975)))
o <- cbind(loss = tapply(rowMeans(L), factor(g$country, countries), mean), ci(A), ci(B)); colnames(o)[2:5] <- c("A_low", "A_high", "B_low", "B_high"); print(o)
cat("Difference between countries in version B, 95% interval\n")
for (hi in c("Malaysia", "Indonesia")) for (lo in c("Laos", "Myanmar")) cat(hi, "minus", lo, quantile(B[, hi] - B[, lo], c(.025, .975)), "\n")
write.csv(data.frame(country = countries, o, row.names = NULL), paste0("loss_intervals", tag, ".csv"), row.names = FALSE)
