# Figure of monthly fire patterns in four example cells, 2019-2025. Run 05 first. Base R only.
# Laos, Vietnam and Malaysia: the cell whose three-month share and calendar loss are closest to the country's means. Central Sumatra (0-2.5 N, 100-103.5 E): the cell with the most hotspots.
if (!l10n_info()$`UTF-8`) Sys.setlocale("LC_CTYPE", "C.UTF-8")
source("07_grid_analysis.R"); font <- "Inter"; ink <- "#191919"; soft <- "#666666"; blue <- "#257de0"   # change the font to "Helvetica" if Inter is not installed
g <- cells(); m <- metrics(g); x <- m$cell; P <- 100 * g$A / c(rowSums(g$A, dims = 2)); xy <- do.call(rbind, lapply(strsplit(g$id, "|", fixed = TRUE), function(s) as.integer(s[2:3]))) + .5; lon <- xy[, 1] * 1e5 / 96486.28; lat <- xy[, 2] * 1e5 / 127730
near <- function(v) { i <- which(x$country == v); i[which.min(((x$S3[i] - mean(x$S3[i])) / sd(x$S3[i]))^2 + ((x$loss[i] - mean(x$loss[i])) / sd(x$loss[i]))^2)] }
su <- which(g$country == "Indonesia" & lon > 100 & lon < 103.5 & lat > 0 & lat < 2.5); pick <- c(near("Laos"), near("Vietnam"), su[which.max(rowSums(g$A)[su])], near("Malaysia"))
lab <- c("(a) Laos", "(b) Vietnam", "(c) Central Sumatra, Indonesia", "(d) Malaysia"); print(data.frame(g$id[pick], lon = lon[pick], lat = lat[pick], S3 = x$S3[pick], loss = x$loss[pick], hotspots = rowSums(g$A)[pick])); print(round(m$L[pick, ], 1)); print(m$b[pick, ])
png("figS1_monthly_patterns.png", 8, 6.2, units = "in", res = 200, type = "cairo", family = font); par(mfrow = c(2, 2), mar = c(2.6, 3.6, 2.4, .8), oma = c(2, 0, 0, 0), col.axis = soft, fg = soft, col.lab = ink, mgp = c(2.3, .6, 0))
for (j in 1:4) { p <- P[pick[j], , ]; a <- colMeans(p); k <- which.max(sapply(1:12, function(s) sum(a[(s - 1 + 0:2) %% 12 + 1]))); plot(NA, xlim = c(.6, 12.4), ylim = c(0, 80), axes = FALSE, xlab = "", ylab = "Share of the year's hotspots (%)")
  for (q in (k - 1 + 0:2) %% 12 + 1) rect(q - .5, 0, q + .5, 80, col = "#e3effd", border = NA)
  axis(1, 1:12, c("J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D"), tick = FALSE, line = -.6); axis(2, seq(0, 80, 20), tick = FALSE, las = 1, line = -.4); for (t in 1:ny) lines(1:12, p[t, ], col = "#9a9a9a", lwd = 1); lines(1:12, a, col = blue, lwd = 3)
  mtext(lab[j], 3, .9, adj = 0, col = ink, font = 2, cex = .85); mtext(sprintf("Calendar loss %.1f percentage points", x$loss[pick[j]]), 3, -.1, adj = 0, col = soft, cex = .7) }
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE); plot.new(); legend("bottom", c("One year", "Average of 2019–2025", "Best three months on average"), col = c("#9a9a9a", blue, "#cfe2fa"), lwd = c(1, 3, 9), horiz = TRUE, bty = "n", text.col = ink, cex = .9); invisible(dev.off())
