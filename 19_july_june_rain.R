# Repeats the rainfall test with years that run from July to June (six fire years), so that a December-to-February season is not split.
# Script 10 does the same for calendar loss. Run with Sys.setenv(PERIOD = "early") first for 2012-2018.
source("07_grid_analysis.R")
first <- yrs[1]
raw$year <- ifelse(raw$month >= 7, raw$year, raw$year - 1)
raw <- raw[raw$year >= first & raw$year < max(yrs), ]
raw$month <- (raw$month - 7) %% 12 + 1            # July is month 1
yrs <- yrs[1:6]; ny <- 6L; ord <- orders(1:6)
g <- cells(); m <- metrics(g)

# rainfall summed over `lag` + 1 months, arranged as cell x fire year x month
rain_cube <- function(g, lag) {
  q <- read.csv(paste0("grid100_monthly_rain", tag, ".csv")); ym <- sort(unique(q$ym))
  R <- matrix(q$rain_mm, ncol = length(ym)); cell <- q$cell[seq_len(nrow(R))]
  R <- R[match(sub("^[^|]*\\|", "", gsub("\\|(-?[0-9]+)$", "_\\1", g$id)), cell), ]
  start <- match(paste0(first, "-07"), ym); total <- 0
  for (l in 0:lag) total <- total + R[, start + seq_len(72) - 1 - l]
  aperm(array(total, c(nrow(R), 12, 6)), c(1, 3, 2))
}
moved <- abs((m$b - m$k + 6) %% 12 - 6)
cat("grid cells", length(g$id), "\n"); print(rain_tests(g, m, 1), digits = 3)
cat("jumps (%)", 100 * mean(moved >= 3), " share of loss (%)", 100 * sum(m$L[moved >= 3]) / sum(m$L), "\n")
