# Stricter version of the stable-season test in script 16. Hotspots from one fire are not separate events, so they are drawn as groups.
# A group is all hotspots in the same box (5 km, or 25 km as a very cautious version) and the same quarter of a month. Uses the raw files from script 01/05. Base R only, no machine learning.
# Each simulated year keeps its real number of groups. Groups are drawn from all years, each year having the same weight, so the season never moves.
source("05_grid_counts.R"); if (!exists("xy6933")) stop("run in the firms folder")
box <- as.numeric(Sys.getenv("BOX_KM", "5")) * 1000; nsim <- as.integer(Sys.getenv("NSIM", "1000"))
gr <- expand.grid(country = names(files), year = years, stringsAsFactors = FALSE)
one <- function(i) { p <- file.path(raw_dir, sprintf("%s_%d_%s.csv", sat, gr$year[i], files[[gr$country[i]]])); h <- names(read.csv(p, nrows = 1)); cc <- rep("NULL", length(h)); names(cc) <- h
  cc[c("latitude", "longitude")] <- "numeric"; cc[c("acq_date", "confidence", "type")] <- "character"; d <- read.csv(p, colClasses = unname(cc)); d <- d[d$type == "0" & d$confidence != "l", ]
  z <- xy6933(d$longitude, d$latitude); cell <- paste(gr$country[i], floor(z[, 1] / 1e5), floor(z[, 2] / 1e5), sep = "|"); mo <- as.integer(substr(d$acq_date, 6, 7)); q <- pmin((as.integer(substr(d$acq_date, 9, 10)) - 1) %/% 8, 3)
  k <- table(paste(cell, mo, q, floor(z[, 1] / box), floor(z[, 2] / box), sep = ";")); s <- strsplit(names(k), ";", fixed = TRUE)
  data.frame(cell = vapply(s, `[`, "", 1), year = gr$year[i], month = as.integer(vapply(s, `[`, "", 2)), n = as.integer(k)) }
u <- do.call(rbind, lapply(seq_len(nrow(gr)), one)); src <- years
source("07_grid_analysis.R"); options(width = 170, digits = 3); set.seed(1); g <- cells(); m <- metrics(g); cn <- factor(g$country, countries); nc <- length(g$id)
u <- u[u$cell %in% g$id, ]; stopifnot(sum(u$n) == sum(g$A)); u$ci <- match(u$cell, g$id); u$t <- u$year - yrs[1] + 1; u <- u[order(u$ci, u$t), ]
grp <- (u$ci - 1) * ny + u$t; cnt <- tabulate(grp, nc * ny); start <- cumsum(c(0, cnt))[seq_along(cnt)]; cat("Groups per cell and year: median", median(cnt), "; hotspots per group: mean", mean(u$n), "\n")
dest <- rep(seq_along(cnt), cnt); base <- (dest - 1) %/% ny * ny; sim <- mv <- jp <- matrix(0, nc, nsim); fd <- function(b, k) abs((b - k + 6) %% 12 - 6)
for (s in 1:nsim) { from <- base + sample(ny, length(dest), TRUE); pick <- start[from] + ceiling(runif(length(dest)) * cnt[from]); idx <- dest + nc * ny * (u$month[pick] - 1)
  x <- numeric(nc * ny * 12); r <- rowsum(u$n[pick], idx); x[as.integer(rownames(r))] <- r; A <- aperm(array(x, c(ny, nc, 12)), c(2, 1, 3)); k <- metrics(list(A = A, id = g$id, country = g$country)); d <- fd(k$b, k$k); sim[, s] <- rowMeans(k$L); mv[, s] <- rowMeans(d > 0); jp[, s] <- rowMeans(d >= 3) }
by <- function(v) c(tapply(v, cn, mean), all = mean(v)); S <- rbind(rowsum(sim, g$country)[countries, ] / c(table(cn)), all = colMeans(sim)); o <- by(rowMeans(m$L)); D <- fd(m$b, m$k)
res <- cbind(observed = o, stable = rowMeans(S), stable_max = apply(S, 1, max), difference = o - rowMeans(S), p = (rowSums(S >= o) + 1) / (nsim + 1), jump = 100 * by(rowMeans(D >= 3)), jump_stable = 100 * by(rowMeans(jp)), moved = 100 * by(rowMeans(D > 0)), moved_stable = 100 * by(rowMeans(mv))); print(res)
e <- res[1:9, "difference"]; cat("Difference, mainland and maritime means", mean(e[1:5]), mean(e[6:9]), "p", perm(e), "; rank correlation with observed", cor(e, o[1:9], method = "spearman"), "\n")
# Neighboring cells are simulated separately, so the p values treat them as independent. As a check, the difference (observed minus stable) is also given with a 95% interval from resampling 200 km blocks.
ex <- rowMeans(m$L) - rowMeans(sim); xy <- do.call(rbind, lapply(strsplit(g$id, "|", fixed = TRUE), function(z) as.integer(z[2:3]))); b <- paste(g$country, floor(xy[, 1] / 2), floor(xy[, 2] / 2))
ci <- function(i) { sp <- split(ex[i], b[i]); S <- sapply(sp, sum); N <- lengths(sp); j <- matrix(sample(length(sp), 2000 * length(sp), TRUE), 2000); quantile(rowSums(matrix(S[j], 2000)) / rowSums(matrix(N[j], 2000)), c(.025, .975)) }
res <- cbind(res, t(sapply(rownames(res), function(v) ci(if (v == "all") rep(TRUE, nc) else g$country == v)))); colnames(res)[ncol(res) - 1:0] <- c("difference_low", "difference_high"); print(res[, c("difference", "difference_low", "difference_high")])
write.csv(data.frame(country = rownames(res), res), paste0("stable_season_test_", box / 1000, "km", tag, ".csv"), row.names = FALSE)
