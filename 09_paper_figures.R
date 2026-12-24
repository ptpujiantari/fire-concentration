# Figures for the grid analysis. Run 05-07 for both periods first. borders.csv is Natural Earth 1:50m (public domain).
if (!l10n_info()$`UTF-8`) Sys.setlocale("LC_CTYPE", "C.UTF-8")   # so that degree signs and dashes draw correctly
source("05_grid_counts.R"); font <- "Inter"   # change to "Helvetica" if Inter is not installed
ink <- "#191919"; soft <- "#666666"; blue <- "#257de0"; orange <- "#f47230"; mainland <- c("Laos", "Myanmar", "Cambodia", "Thailand", "Vietnam")
dev <- function(f, h) { png(f, 8, h, units = "in", res = 200, type = "cairo", family = font); par(col.axis = soft, fg = soft, col.lab = ink) }
g <- read.csv("grid100_cells.csv"); xy <- do.call(rbind, lapply(strsplit(g$id, "|", fixed = TRUE), function(s) as.integer(s[2:3]))) * 100
b <- read.csv("borders.csv"); p <- xy6933(b$lon, pmin(pmax(b$lat, -60), 60)) / 1000; lim <- xy6933(c(91.5, 141.5), c(-11.5, 28.8)) / 1000
brk <- c(-1, 1, 3, 6, 10, 15, 100); pal <- c("#e3effd", "#b5d3f8", "#84b9f3", "#4a95e8", "#1f66bd", "#0e3d7e")
dev("paper_fig1_calendar_loss_map.png", 6.4); par(mar = c(2.2, 2.6, .5, .5))
plot(NA, xlim = lim[, 1], ylim = lim[, 2], asp = 1, axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
rect(xy[, 1], xy[, 2], xy[, 1] + 100, xy[, 2] + 100, col = pal[cut(g$loss, brk, right = FALSE)], border = "white", lwd = .4)
for (s in split(seq_len(nrow(p)), b$part)) polygon(p[s, 1], p[s, 2], border = "#8a8a8a", lwd = .6)
lo <- seq(95, 140, 15); la <- seq(-10, 25, 10); axis(1, xy6933(lo, 0)[, 1] / 1000, paste0(lo, "°E"), tick = FALSE, line = -.8); axis(2, xy6933(0, la)[, 2] / 1000, ifelse(la < 0, paste0(-la, "°S"), ifelse(la > 0, paste0(la, "°N"), "0°")), tick = FALSE, las = 1, line = -.8)
lb <- function(x, y, t, ...) { q <- xy6933(x, y) / 1000; text(q[, 1], q[, 2], t, col = ink, cex = .8, font = 3, ...) }   # places named in the text
lb(94.6, -1.2, "Sumatra"); lb(104.4, 5.2, "Peninsular\nMalaysia", adj = 0); lb(119.3, 2.7, "Borneo", adj = 0); lb(111.6, -10.3, "Nusa Tenggara")
legend("topright", c("under 1", "1–3", "3–6", "6–10", "10–15", "15 or more"), fill = pal, border = NA, bty = "n", title = "Extra hotspots missed\n(percentage points)", text.col = ink, cex = .85, inset = c(.01, .06)); invisible(dev.off())
a <- read.csv("summary_grid_countries.csv"); e <- read.csv("summary_grid_countries_2012_2018.csv"); o <- order(a$loss); a <- a[o, ]; e <- e[o, ]; col <- ifelse(a$country %in% mainland, blue, orange); y <- 1:9
pair <- function(f, u, v, lab, xlim, ci = FALSE, ns = NULL) { dev(f, 4.6); par(mar = c(4, 7, 2.2, 1)); plot(NA, xlim = xlim, ylim = c(.4, 9.6), axes = FALSE, xlab = lab, ylab = ""); at <- pretty(xlim, 5); abline(v = at, col = "#e6e6e6"); if (min(xlim) < 0) abline(v = 0, col = soft)
  axis(1, at, tick = FALSE); axis(2, y, a$country, tick = FALSE, las = 1, col.axis = ink); if (ci) { segments(a$lo200, y + .16, a$hi200, col = col, lwd = 2); segments(e$lo200, y - .16, e$hi200, col = col, lwd = 1) }
  points(u, y + .16, pch = 21, bg = col, col = col, cex = 1.4); points(v, y - .16, pch = 21, bg = "white", col = col, cex = 1.3, lwd = 1.6)
  if (!is.null(ns)) { text(u[ns[[1]]], y[ns[[1]]] + .16, "ns", pos = 2, col = soft, cex = .75); text(v[ns[[2]]], y[ns[[2]]] - .16, "ns", pos = 2, col = soft, cex = .75) }
  legend("top", c("Mainland", "Maritime", "2019–2025", "2012–2018"), pch = c(15, 15, 16, 21), col = c(blue, orange, soft, soft), horiz = TRUE, bty = "n", text.col = ink, inset = c(0, -.13), xpd = TRUE, cex = .9); invisible(dev.off()) }
pair("paper_fig2_calendar_loss_by_country.png", a$loss, e$loss, "Extra share of hotspots missed by a fixed three-month calendar (percentage points)", c(0, 16), TRUE)
pair("paper_fig3_rainfall_link.png", a$mm_gained_minus_lost.value, e$mm_gained_minus_lost.value, "Rainfall difference: months the season moved into, minus months it left (mm)", c(-180, 20), ns = lapply(list(a, e), function(z) which(p.adjust(z$mm_gained_minus_lost.p, "holm") >= .05)))
