# Repeats the calendar loss with years that run from July to June, so that a December-to-February season is not split. Six fire years, 2019/20 to 2024/25.
source("07_grid_analysis.R"); g <- cells(); a <- by_country(metrics(g))[, "loss"]
x <- aperm(g$A, c(1, 3, 2)); x <- array(x, c(dim(x)[1], 84))[, 7:78]; F <- aperm(array(x, c(nrow(x), 12, 6)), c(1, 3, 2)); ok <- apply(rowSums(F, dims = 2), 1, min) >= 20
b <- by_country(metrics(list(A = F[ok, , ], id = g$id[ok], country = g$country[ok]))); print(cbind(calendar_year = a, fire_year = b[, "loss"], cells = b[, "cells"]), digits = 3)
cat("rank correlation", cor(a, b[, "loss"], method = "spearman"), " group p", perm(b[, "loss"]), "\n")
