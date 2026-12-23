# Main analysis for the paper, on 100 km equal-area cells: concentration, timing, calendar loss, and the link with rainfall.
# Uses the outputs of scripts 05 and 06. Base R only, no machine learning. A few minutes at most.
# PERIOD=early repeats it for 2012-2018 (Suomi NPP). FIRST_YEAR=2013 leaves out 2012, whose first 19 days are missing.
early <- Sys.getenv("PERIOD") == "early"; tag <- if (early) "_2012_2018" else ""; yrs <- if (early) as.integer(Sys.getenv("FIRST_YEAR", "2012")):2018 else 2019:2025; ny <- length(yrs)
mainland <- c("Laos", "Myanmar", "Cambodia", "Thailand", "Vietnam"); countries <- c(mainland, "Indonesia", "Malaysia", "Philippines", "Timor-Leste")
theta <- 2 * pi * ((1:12) - 0.5) / 12
raw <- read.csv(paste0("grid50_monthly_counts", tag, ".csv")); raw <- raw[raw$year %in% yrs, ]
# cells x years x months. Each cell belongs to one country; a cell needs min_n hotspots in every year.
cells <- function(km = 100, dn = c("D", "N"), shift = 0, min_n = 20) { f <- km / 50; d <- raw[raw$daynight %in% dn, ]
  d$id <- paste(d$country, floor((d$x50 + shift / 50) / f), floor((d$y50 + shift / 50) / f), sep = "|"); id <- sort(unique(d$id))
  A <- array(0, c(length(id), ny, 12)); s <- rowsum(d$hotspots, paste(match(d$id, id), d$year - yrs[1] + 1, d$month)); A[do.call(rbind, lapply(strsplit(rownames(s), " "), as.integer))] <- s
  ok <- apply(rowSums(A, dims = 2), 1, min) >= min_n; list(A = A[ok, , , drop = FALSE], id = id[ok], country = sub("\\|.*", "", id[ok]), kept = tapply(rowSums(A) * ok, sub("\\|.*", "", id), sum) / tapply(rowSums(A), sub("\\|.*", "", id), sum)) }
win <- function(A, w = 3) { P <- A / c(rowSums(A, dims = 2)); W <- P; for (i in seq_len(w - 1)) W <- W + P[, , (0:11 + i) %% 12 + 1, drop = FALSE]; W }  # share in w months starting at m
top <- function(X) apply(X, 1:2, which.max)
circsd <- function(z) { u <- z / Mod(z); sqrt(-2 * log(pmin(Mod(rowMeans(u)), 1))) * 6 / pi }
metrics <- function(g, w = 3) { W <- 100 * win(g$A, w); n <- dim(W)[2]; tot <- apply(W, c(1, 3), sum); LO <- W; for (t in 1:n) LO[, t, ] <- tot - W[, t, ]
  b <- top(W); k <- top(LO); at <- function(j) matrix(W[cbind(c(row(j)), c(col(j)), c(j))], nrow(j))            # k = best window in the other years
  z <- apply(g$A * rep(exp(1i * theta), each = prod(dim(g$A)[1:2])), 1:2, sum) / rowSums(g$A, dims = 2); L <- at(b) - at(k); N <- rowSums(g$A, dims = 2)
  list(cell = data.frame(country = g$country, S3 = rowMeans(at(b)), C = rowMeans(Mod(z)), shift = circsd(z), loss = rowMeans(L), covered = rowMeans(at(k)), cv = apply(N, 1, sd) / rowMeans(N)), L = L, b = b, k = k) }
by_country <- function(m) { x <- m$cell; o <- sapply(c("S3", "C", "shift", "loss", "covered", "cv"), function(v) tapply(x[[v]], factor(x$country, countries), if (v == "shift") median else mean)); cbind(cells = c(table(factor(x$country, countries))), o) }
perm <- function(v, g = rownames(as.matrix(v)) %in% mainland, ranks = FALSE) { if (ranks) v <- rank(v); k <- combn(length(v), sum(g)); s <- colSums(matrix(v[k], nrow(k))); s <- s / sum(g) - (sum(v) - s) / sum(!g); mean(abs(s) >= abs(mean(v[g]) - mean(v[!g])) - 1e-9) }
boot <- function(g, m, km, n = 2000) { set.seed(1); xy <- do.call(rbind, lapply(strsplit(g$id, "|", fixed = TRUE), function(s) as.integer(s[2:3]))); b <- paste(floor(xy[, 1] * 100 / km), floor(xy[, 2] * 100 / km))
  t(sapply(countries, function(cn) { i <- g$country == cn; s <- split(m$cell$loss[i], b[i]); S <- sapply(s, sum); N <- lengths(s); j <- matrix(sample(length(s), n * length(s), TRUE), n); quantile(rowSums(matrix(S[j], n)) / rowSums(matrix(N[j], n)), c(.025, .975)) })) }
# every possible order of the years (5040 for seven years)
orders <- function(v) if (length(v) == 1) matrix(v) else do.call(rbind, lapply(seq_along(v), function(i) cbind(v[i], orders(v[-i])))); ord <- orders(1:ny)
year_test <- function(M) { s <- rowSums(sapply(1:ny, function(t) M[cbind(t, ord[, t])])); c(value = sum(diag(M)), p = mean(abs(s) >= abs(sum(diag(M))) - 1e-9)) }
rain_cube <- function(g, lag) { r <- read.csv(paste0("grid100_monthly_rain", tag, ".csv")); ym <- sort(unique(r$ym)); R <- matrix(r$rain_mm, ncol = length(ym)); rn <- r$cell[seq_len(nrow(R))]
  j <- match(sub("^[^|]*\\|", "", gsub("\\|(-?[0-9]+)$", "_\\1", g$id)), rn); stopifnot(!anyNA(j)); R <- R[j, ]; s <- 0; for (l in 0:lag) s <- s + R[, match(paste0(yrs[1], "-01"), ym) + seq_len(12 * ny) - 1 - l]          # rain in the month and the `lag` months before it
  aperm(array(s, c(length(j), 12, ny)), c(1, 3, 2)) }
anom <- function(X) { m <- colMeans(aperm(X, c(2, 1, 3))); X - aperm(array(m, dim(X)[c(1, 3, 2)]), c(1, 3, 2)) }                                                             # minus the cell's usual value for that month
rain_tests <- function(g, m, lag = 1, sel = rep(TRUE, length(g$id))) { R <- anom(rain_cube(g, lag)); F <- anom(g$A / c(rowSums(g$A, dims = 2))); ws <- which(sel)
  nr <- sqrt(rowSums(R^2) * rowSums(F^2)); M1 <- M2 <- matrix(0, ny, ny); num <- 0; W <- 0
  inwin <- function(s) { x <- matrix(0, length(s), 12); for (i in 0:2) x[cbind(seq_along(s), (s - 1 + i) %% 12 + 1)] <- 1; x }
  for (t in 1:ny) { d <- inwin(m$b[, t]) - inwin(m$k[, t]); g1 <- d > 0; g0 <- d < 0; mv <- rowSums(g1) > 0; w <- m$L[, t] * mv * sel; W <- W + sum(w)
    for (u in 1:ny) { M1[t, u] <- sum((rowSums(F[, t, ] * R[, u, ]) / nr)[ws]) / length(ws)
      M2[t, u] <- sum(w * ifelse(mv, rowSums(R[, u, ] * g1) / pmax(rowSums(g1), 1) - rowSums(R[, u, ] * g0) / pmax(rowSums(g0), 1), 0)) } }
  c(r_share_rain = year_test(M1), mm_gained_minus_lost = year_test(M2 / W)) }

if (sys.nframe() == 0) { options(width = 180, digits = 3)
  g <- cells(); m <- metrics(g); o <- by_country(m); cat("Cells", length(g$id), "\nShare of hotspots kept (%)\n"); print(round(100 * g$kept[countries], 1)); print(o)
  p <- sapply(c("S3", "shift", "loss", "cv"), function(v) perm(o[, v])); cat("\nMainland against maritime, exact permutation, 9 countries\n"); print(rbind(p = p, holm = p.adjust(p, "holm"), p_ranks = sapply(c("S3", "shift", "loss", "cv"), function(v) perm(o[, v], ranks = TRUE))))
  cat("Mean loss, mainland and maritime", mean(o[1:5, "loss"]), mean(o[6:9, "loss"]), "\n")
  ci <- cbind(boot(g, m, 200), boot(g, m, 400)); colnames(ci) <- c("lo200", "hi200", "lo400", "hi400"); cat("\nLoss, 95% spatial block bootstrap, 200 and 400 km blocks\n"); print(cbind(loss = o[, "loss"], ci))
  cat("\nLoss under other choices\n"); alt <- list(base = m, km50 = metrics(cells(50)), km200 = metrics(cells(200)), shifted = metrics(cells(shift = 50)), day = metrics(cells(dn = "D")), min10 = metrics(cells(min_n = 10)), min50 = metrics(cells(min_n = 50)), w2 = metrics(g, 2), w4 = metrics(g, 4))
  a <- sapply(alt, function(x) by_country(x)[, "loss"]); print(rbind(a, p_loss = apply(a, 2, perm), p_shift = sapply(alt, function(x) perm(by_country(x)[, "shift"])), rho_with_base = apply(a, 2, cor, a[, 1], method = "spearman")))
  cat("\nRainfall: r = mean within-cell correlation of monthly fire share and rain anomalies; mm = rain anomaly in months the season moved into, minus months it left\n")
  for (l in 0:3) { cat("rain summed over", l + 1, "months\n"); print(rbind(all = rain_tests(g, m, l), mainland = rain_tests(g, m, l, g$country %in% mainland), maritime = rain_tests(g, m, l, !g$country %in% mainland))) }
  cat("by country, 2 months\n"); rc <- t(sapply(countries, function(cn) rain_tests(g, m, 1, g$country == cn))); print(rc)
  write.csv(data.frame(country = countries, o, ci, rc, row.names = NULL), paste0("summary_grid_countries", tag, ".csv"), row.names = FALSE); write.csv(data.frame(id = g$id, m$cell), paste0("grid100_cells", tag, ".csv"), row.names = FALSE) }
