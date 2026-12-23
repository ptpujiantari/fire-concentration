# Does the mainland/maritime comparison depend on where Malaysia is placed? PERIOD=early repeats it for 2012-2018.
# p values are uncorrected exact permutation values, except the holm column of the yearly-total measure (four measures, as in 07).
source("07_grid_analysis.R")
g <- cells(); m <- metrics(g); o <- by_country(m); ct <- m$cell
# Longitude column of the cell id: below 107 is Peninsular Malaysia, above it is Borneo
x <- as.integer(sapply(strsplit(g$id, "|", fixed = TRUE), `[`, 2)); my <- g$country == "Malaysia"; pen <- my & x < 107
cat("Malaysia cells:", sum(my), "of which peninsular:", sum(pen), "\n")
vars <- c("S3", "shift", "loss", "cv"); main <- rownames(o) %in% mainland; k <- rownames(o) == "Malaysia"
unit <- function(i) sapply(vars, function(v) if (v == "shift") median(ct[[v]][i]) else mean(ct[[v]][i]))
s <- rbind(o[!k, vars], Peninsular = unit(pen), Borneo = unit(my & !pen)); print(tail(s, 2))
show <- function(name, v, gr) { p <- apply(v, 2, perm, g = gr); print(rbind(mainland = colMeans(v[gr, ]), maritime = colMeans(v[!gr, ]), p = p, holm = p.adjust(p, "holm")), digits = 3) }
for (n in 1:4) { cat("\n", c("Malaysia maritime (paper)", "Malaysia mainland", "Malaysia left out", "Malaysia split in two")[n], "\n")
  switch(n, show("", o[, vars], main), show("", o[, vars], main | k), show("", o[!k, vars], main[!k]), show("", s, rownames(s) %in% c(mainland, "Peninsular"))) }
cat("\nRainfall result with Malaysia counted as mainland: mainland, then maritime\n"); a <- g$country %in% c(mainland, "Malaysia"); print(rain_tests(g, m, 1, a)); print(rain_tests(g, m, 1, !a))
