# Checks added after a critical review of the draft. Needs the outputs of scripts 05 and 06. Base R only, no machine learning.
# (1) How much calendar loss would appear if the season never moved? (2) Weighting by hotspots. (3) One calendar for a whole country.
# (4) Rainfall test without weights, and with earlier rain only. (5) Season center where it is poorly defined. (6) Split calendars. (7) Loss with years resampled too.
# PERIOD=early repeats everything for 2012-2018.
source("07_grid_analysis.R"); options(width = 190, digits = 3); set.seed(1)
g <- cells(); m <- metrics(g); cn <- factor(g$country, countries); N <- rowSums(g$A, dims = 2); nc <- length(g$id); L <- m$L
by <- function(v) c(tapply(v, cn, mean), all = mean(v)); far_from <- function(b, k) abs((b - k + 6) %% 12 - 6)
P <- g$A / c(N); pbar <- apply(P, c(1, 3), mean)                                      # average monthly share of each cell, the same in every simulated year

cat("\n(1) Stable season, hotspots drawn one by one (multinomial), yearly totals kept\n"); nsim <- 1000; block <- 50; sim <- mv <- jp <- matrix(0, nc, nsim)
for (b in seq_len(nsim / block)) { A <- array(0, c(nc * block, ny, 12)); for (i in 1:nc) for (t in 1:ny) A[(0:(block - 1)) * nc + i, t, ] <- t(rmultinom(block, N[i, t], pbar[i, ]))
  s <- metrics(list(A = A, id = rep(g$id, block), country = rep(g$country, block))); j <- (b - 1) * block + 1:block; d <- far_from(s$b, s$k)
  sim[, j] <- rowMeans(s$L); mv[, j] <- rowMeans(d > 0); jp[, j] <- rowMeans(d >= 3) }
S <- rowsum(sim, g$country)[countries, ] / c(table(cn)); S <- rbind(S, all = colMeans(sim)); o <- by(rowMeans(L)); D <- far_from(m$b, m$k)
print(cbind(observed = o, stable = rowMeans(S), excess = o - rowMeans(S), stable_max = apply(S, 1, max), moved = 100 * by(rowMeans(D > 0)), moved_stable = 100 * by(rowMeans(mv)), jump = 100 * by(rowMeans(D >= 3)), jump_stable = 100 * by(rowMeans(jp))))
cat("Cells with loss above the 95th percentile of their own simulations (%)\n"); print(100 * by(rowMeans(L) > apply(sim, 1, quantile, .95)))

cat("\n(2, 3) Loss: average cell, weighted by hotspots, weighted within each year, and one calendar for the whole country\n")
hw <- function(L, N) c(sapply(countries, function(v) { i <- g$country == v; sum(L[i, ] * N[i, ]) / sum(N[i, ]) }), all = sum(L * N) / sum(N))
hy <- function(L, N) c(sapply(countries, function(v) { i <- g$country == v; mean(colSums(L[i, ] * N[i, ]) / colSums(N[i, ])) }), all = mean(colSums(L * N) / colSums(N)))
nat <- metrics(list(A = { x <- array(0, c(9, ny, 12)); for (i in 1:9) x[i, , ] <- colSums(g$A[g$country == countries[i], , , drop = FALSE]); x }, id = countries, country = countries))
W <- 100 * win(g$A); atk <- function(k) sapply(1:ny, function(t) W[cbind(1:nc, t, k[, t])]); natk <- nat$k[as.integer(cn), ]; best <- atk(m$b)
print(cbind(cell_mean = o, hotspot_weighted = hw(L, N), weighted_yearly_mean = hy(L, N), national_calendar_national_loss = c(rowMeans(nat$L), NA), national_calendar_cell_loss = by(rowMeans(best - atk(natk)))))

cat("\n(4) Rain in months gained and given up, each minus its own normal (mm). One case = one cell in one year with a different best window\n")
inwin <- function(s) { x <- matrix(0, length(s), 12); for (i in 0:2) x[cbind(seq_along(s), (s - 1 + i) %% 12 + 1)] <- 1; x }
rain_rows <- function(R) { R <- anom(R); do.call(rbind, lapply(1:ny, function(t) { d <- inwin(m$b[, t]) - inwin(m$k[, t]); a <- rowSums(R[, t, ] * (d > 0)) / rowSums(d > 0); b <- rowSums(R[, t, ] * (d < 0)) / rowSums(d < 0); data.frame(country = g$country, L = L[, t], year = yrs[t], gained = a, given = b)[rowSums(d > 0) > 0 & L[, t] > 0, ] })) }
show <- function(x) with(x, { d <- gained - given; big <- L < quantile(L, .95); c(cases = length(d), pct_negative = 100 * mean(d < 0), pct_gained_dry = 100 * mean(gained < 0), weighted = sum(d * L) / sum(L), mean = mean(d), median = median(d), gained = mean(gained), given = mean(given), gained_w = sum(gained * L) / sum(L), given_w = sum(given * L) / sum(L), weighted_no_top5pct = sum((d * L)[big]) / sum(L[big])) })
x <- rain_rows(rain_cube(g, 1)); print(rbind(all = show(x), t(sapply(countries, function(v) show(x[x$country == v, ])))))
# permutation tests with every case counted equally, and with rain from the months BEFORE each fire month only
test <- function(R, unit) { R <- anom(R); M <- matrix(0, ny, ny); n <- 0; for (t in 1:ny) { d <- inwin(m$b[, t]) - inwin(m$k[, t]); mvd <- rowSums(d > 0) > 0 & L[, t] > 0; w <- mvd * if (unit) 1 else L[, t]; n <- n + sum(w)
    for (u in 1:ny) M[t, u] <- sum((w * (rowSums(R[, u, ] * (d > 0)) / pmax(rowSums(d > 0), 1) - rowSums(R[, u, ] * (d < 0)) / pmax(rowSums(d < 0), 1)))) }; year_test(M / n) }
R0 <- rain_cube(g, 0); R1 <- rain_cube(g, 1); R2 <- rain_cube(g, 2); print(rbind(two_months_weighted = test(R1, FALSE), two_months_equal = test(R1, TRUE), month_before_weighted = test(R1 - R0, FALSE), month_before_equal = test(R1 - R0, TRUE), two_months_before_weighted = test(R2 - R0, FALSE), two_months_before_equal = test(R2 - R0, TRUE)))
fa <- anom(P); r <- sapply(list(R1, R1 - R0), function(R) { a <- anom(R); rowSums(fa * a) / sqrt(rowSums(fa^2) * rowSums(a^2)) }); cat("mean r and mean r squared: two months; month before only\n"); print(rbind(r = colMeans(r), r2 = colMeans(r^2)))
for (v in c("D", "N")) { gg <- cells(dn = v); mm <- metrics(gg); cat(if (v == "D") "day only" else "night only", length(gg$id), "cells; loss, then rain test\n"); print(by_country(mm)[, "loss"]); print(rain_tests(gg, mm, 1)) }

cat("\n(5) Season center: cells whose yearly concentration index falls below 0.3 at least once are dropped\n"); z <- apply(g$A * rep(exp(1i * theta), each = nc * ny), 1:2, sum) / N; low <- apply(Mod(z), 1, min)
q <- function(i) tapply(m$cell$shift[i], cn[i], median); print(cbind(all = q(rep(TRUE, nc)), min_C_over_0.1 = q(low > .1), min_C_over_0.3 = q(low > .3), pct_cells_under_0.1 = 100 * tapply(low < .1, cn, mean), pct_cells_under_0.3 = 100 * tapply(low < .3, cn, mean), loss_if_over_0.3 = tapply(rowMeans(L)[low > .3], cn[low > .3], mean)))
cat("Spearman correlations between cells\n"); print(cor(data.frame(share3 = m$cell$S3, shift = m$cell$shift, loss = m$cell$loss, hotspots = rowMeans(N)), method = "spearman")); cat("ties: cases with a different best window but zero loss", sum(D > 0 & L < 1e-9), "of", length(L), "\n")

cat("\n(6) Share of hotspots covered (%) by calendars chosen from the other years\n")
combos <- function(k) t(combn(12, k)); two2 <- { a <- expand.grid(a = 1:12, b = 1:12); a <- a[a$a < a$b & far_from(a$a, a$b) >= 2, ]; cbind(a$a, a$a %% 12 + 1, a$b, a$b %% 12 + 1) }; run <- function(k) t(sapply(1:12, function(s) (s - 1 + 0:(k - 1)) %% 12 + 1))
designs <- list(three_in_a_row = run(3), any_three = combos(3), four_in_a_row = run(4), two_pairs = two2, any_four = combos(4))
cover <- sapply(designs, function(M) { V <- matrix(0, 12, nrow(M)); V[cbind(c(M), rep(seq_len(nrow(M)), ncol(M)))] <- 1; tot <- apply(P, c(1, 3), sum); rowMeans(sapply(1:ny, function(t) { k <- max.col((tot - P[, t, ]) %*% V, "first"); 100 * rowSums(P[, t, ] * t(V)[k, ]) })) })
res <- apply(cover, 2, by); isl <- g$country == "Indonesia"; print(cbind(res, gain_split3 = res[, 2] - res[, 1], gain_split4 = res[, 4] - res[, 3]))
xy <- do.call(rbind, lapply(strsplit(g$id, "|", fixed = TRUE), function(s) as.integer(s[2:3]))); lon <- (xy[, 1] + .5) * 1e5 / 96486.28; sm <- isl & lon < 106; cat("Indonesia west of 106 E (mostly Sumatra),", sum(sm), "cells\n"); print(colMeans(cover[sm, ]))

cat("\n(7) Loss, 95% interval with 200 km blocks and years both resampled\n"); b <- paste(g$country, floor(xy[, 1] / 2), floor(xy[, 2] / 2)); ci <- sapply(countries, function(v) { i <- which(g$country == v); sp <- split(i, b[i]); quantile(replicate(2000, mean(L[unlist(sp[sample(length(sp), replace = TRUE)]), sample(ny, replace = TRUE)])), c(.025, .975)) })
print(cbind(loss = o[1:9], t(ci), blocks = sapply(countries, function(v) length(unique(b[g$country == v])))))
