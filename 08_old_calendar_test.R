# Practical test: set each cell's three-month calendar from 2012-2018 (Suomi NPP), then use it in 2019-2025 (NOAA-20). Needs both periods from 05.
Sys.unsetenv("PERIOD"); source("07_grid_analysis.R"); late <- cells(); raw <- read.csv("grid50_monthly_counts_2012_2018.csv"); yrs <- 2012:2018; old <- cells()
id <- intersect(late$id, old$id); sub <- function(g) { i <- match(id, g$id); list(A = g$A[i, , ], id = id, country = g$country[i]) }; late <- sub(late); old <- sub(old)
W <- 100 * win(late$A); k <- apply(apply(win(old$A), c(1, 3), mean), 1, which.max); best <- apply(W, 1:2, max); fixed <- sapply(1:7, function(t) W[cbind(seq_along(k), t, k)])
own <- metrics(late)$cell; r <- data.frame(country = countries, cells = c(table(factor(late$country, countries))), loss_old_calendar = c(tapply(rowMeans(best - fixed), factor(late$country, countries), mean)),
  covered_old_calendar = c(tapply(rowMeans(fixed), factor(late$country, countries), mean)), loss_same_period = c(tapply(own$loss, factor(own$country, countries), mean)), row.names = NULL)
print(r, digits = 3); write.csv(r, "summary_old_calendar.csv", row.names = FALSE)
