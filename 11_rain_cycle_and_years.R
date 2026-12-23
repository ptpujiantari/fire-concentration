# Three follow-up checks. (1) Fire-rain correlation with the normal seasonal cycle left in, next to the main version with it removed.
# (2) Calendar loss year by year, and again with each year left out. PERIOD=early repeats both for 2012-2018.
source("07_grid_analysis.R"); options(width = 180); g <- cells(); m <- metrics(g); cn <- factor(g$country, countries)
flat <- function(X) matrix(X, dim(X)[1]); rowcor <- function(a, b) { a <- a - rowMeans(a); b <- b - rowMeans(b); rowSums(a * b) / sqrt(rowSums(a^2) * rowSums(b^2)) }
S <- g$A / c(rowSums(g$A, dims = 2)); r <- sapply(0:1, function(l) { R <- rain_cube(g, l)
  ct <- function(X, f) rowsum(flat(X), g$country)[countries, ] / if (f) c(table(cn)) else 1                      # country total hotspots, country mean rain
  c1 <- rowcor(flat(S), flat(R)); c2 <- rowcor(flat(anom(S)), flat(anom(R)))
  list(cbind(cell_raw = c(tapply(c1, cn, mean), all = mean(c1)), cell_anom = c(tapply(c2, cn, mean), all = mean(c2)), country_raw_r2 = c(rowcor(ct(g$A, FALSE), ct(R, TRUE))^2, NA), country_raw_log_r2 = c(rowcor(log10(ct(g$A, FALSE) + 1), ct(R, TRUE))^2, NA))) })
names(r) <- c("same month", "month and month before"); print(lapply(r, round, 2))
y <- rbind(apply(m$L, 2, function(v) tapply(v, cn, mean)), all = colMeans(m$L)); colnames(y) <- yrs; cat("\nLoss by year\n"); print(round(y, 1))
d <- sapply(1:ny, function(t) { x <- metrics(list(A = g$A[, -t, ], id = g$id, country = g$country)); l <- by_country(x)[, "loss"]; c(l, all = mean(x$cell$loss), rho = cor(l, by_country(m)[, "loss"], method = "spearman"), group_p = perm(l)) }); colnames(d) <- paste0("no", yrs)
cat("\nLoss with one year left out\n"); print(round(d, 2)); cat("\nLargest year's share of each country's total loss (%)\n"); print(round(100 * apply(y, 1, max) / rowSums(y)))
write.csv(data.frame(country = rownames(y), y, check.names = FALSE), paste0("loss_by_year", tag, ".csv"), row.names = FALSE)
# (3) Two fire seasons a year: does the best window jump between the first and second half of the year in the same cell?
half <- (m$b %% 12 + 1) <= 6; two <- rowSums(half) > 0 & rowSums(!half) > 0                              # half of the year holding the window's middle month
far <- { h <- m$b - m$k; h <- abs((h + 6) %% 12 - 6); h >= 3 }                                                 # best window shares no month with the fixed window
cat("\nCells whose best window falls in both halves of the year, share of unit-years with a jump of 3+ months, and share of total loss from those jumps (%)\n")
f <- function(s) c(n = sum(s), both = 100 * mean(two[s]), jump = 100 * mean(far[s, ]), loss_from_jumps = 100 * sum(m$L[s, ][far[s, ]]) / sum(m$L[s, ]))
print(round(rbind(t(sapply(countries, function(v) f(g$country == v))), all = f(rep(TRUE, length(two))))))
