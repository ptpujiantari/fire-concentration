# Study area map (Figure S1). study_area_borders.csv is Natural Earth 1:50m (public domain). Base R only; no other script is needed first.
if (!l10n_info()$`UTF-8`) Sys.setlocale("LC_CTYPE", "C.UTF-8")   # so that degree signs draw correctly
font <- "Inter"   # change to "Helvetica" if Inter is not installed
ink <- "#191919"; soft <- "#666666"; mainland <- c("Laos", "Myanmar", "Cambodia", "Thailand", "Vietnam"); maritime <- c("Indonesia", "Malaysia", "Philippines", "Timor-Leste")
fill <- c(mainland = "#b5d3f8", maritime = "#fbc9ad", small = "#8a8a8a", other = "#f2f2f2")

# equal-area projection EPSG:6933 in km, as in the other scripts
proj <- function(lon, lat) { e2 <- 0.00669437999014; e <- sqrt(e2); k <- cos(pi / 6) / sqrt(1 - e2 * .25); s <- sin(lat * pi / 180)
  q <- (1 - e2) * (s / (1 - e2 * s^2) - log((1 - e * s) / (1 + e * s)) / (2 * e)); cbind(6378.137 * k * lon * pi / 180, 6378.137 * q / (2 * k)) }

b <- read.csv("study_area_borders.csv"); p <- proj(b$lon, pmin(pmax(b$lat, -60), 60)); lim <- proj(c(91.5, 141.5), c(-11.5, 28.8))
group <- ifelse(b$country %in% mainland, "mainland", ifelse(b$country %in% maritime, "maritime", ifelse(b$country == "other", "other", "small")))
png("figS1_study_area.png", 8, 6.4, units = "in", res = 200, type = "cairo", family = font)
par(mar = c(2.2, 2.6, .5, .5), col.axis = soft, fg = soft)
plot(NA, xlim = lim[, 1], ylim = lim[, 2], asp = 1, axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
rows <- split(seq_len(nrow(b)), b$part); rows <- rows[order(sapply(rows, function(i) group[i[1]] != "other"))]   # neighbors first
for (i in rows) polygon(p[i, 1], p[i, 2], col = fill[group[i[1]]], border = "#8a8a8a", lwd = .6)
abline(h = 0, col = "#9a9a9a", lty = 3)   # equator
box <- proj(c(100, 103.5), c(0, 2.5)); rect(box[1, 1], box[1, 2], box[2, 1], box[2, 2], border = ink, lwd = 1.6)   # central Sumatra in scripts 13 and 18

put <- function(lon, lat, label, ...) { q <- proj(lon, lat); text(q[, 1], q[, 2], label, col = ink, ...) }
for (a in list(list(96, 21, "Myanmar"), list(101.2, 15.6, "Thailand"), list(103.2, 19.6, "Laos"), list(104.9, 12.7, "Cambodia"), list(109.7, 14.2, "Vietnam", 0),
  list(126.4, 13.2, "Philippines", 0), list(113.4, -5.3, "Indonesia"), list(107.4, 3.2, "Malaysia"), list(128, -9.7, "Timor-Leste", 0)))
  put(a[[1]], a[[2]], a[[3]], font = 2, cex = .8, adj = if (length(a) > 3) a[[4]] else .5)
place <- function(lon, lat, label, adj = .5) put(lon, lat, label, font = 3, cex = .74, adj = adj)
place(97.2, -2.6, "Sumatra"); place(97.4, 1, "Central\nSumatra", 1); place(103.9, 6, "Peninsular\nMalaysia", 0); place(113.6, -1.3, "Kalimantan"); place(114, 2.7, "Malaysian\nBorneo")
place(113.8, -10.6, "Nusa Tenggara and Bali"); place(114.9, 6.3, "Brunei", 1); place(104.9, .5, "Singapore", 0)
line <- function(x1, y1, x2, y2) { q <- proj(c(x1, x2), c(y1, y2)); segments(q[1, 1], q[1, 2], q[2, 1], q[2, 2], col = soft, lwd = .8) }
line(97.6, 1, 100, 1.2); line(104.8, .7, 103.9, 1.3); line(115, 5.9, 114.7, 4.7)
lo <- seq(95, 140, 15); la <- seq(-10, 25, 10)
axis(1, proj(lo, 0)[, 1], paste0(lo, "°E"), tick = FALSE, line = -.8); axis(2, proj(0, la)[, 2], ifelse(la < 0, paste0(-la, "°S"), ifelse(la > 0, paste0(la, "°N"), "0°")), tick = FALSE, las = 1, line = -.8)
legend("topright", c("Mainland group", "Maritime group", "Counted but not analyzed", "Outside the study area"), fill = fill, border = "#8a8a8a", bty = "n", text.col = ink, cex = .85, inset = c(.01, .04)); invisible(dev.off())
