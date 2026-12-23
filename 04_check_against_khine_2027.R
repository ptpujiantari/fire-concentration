# Compares the study's NOAA-20 counts with the February-May Suomi NPP counts in Table 1 of
# Khine et al. 2027 (doi:10.1016/j.atmosenv.2026.122532). They keep every confidence level, so this does too.
d <- read.csv("firms_noaa20_monthly_by_class.csv")
years <- 2019:2025
khine <- list(
  Thailand = c(187688, 168504, 86733, 35516, 157198, 125504, 80432),
  Myanmar  = c(357917, 377644, 319400, 212353, 391654, 322696, 285515),
  Laos     = c(162359, 169847, 118728, 109820, 248074, 168915, 114032),
  Cambodia = c(95916, 124128, 118906, 58025, 88467, 98406, 62424),
  Vietnam  = c(53729, 53563, 38989, 22358, 42937, 44738, 27322))
total <- function(x, months) sapply(years, function(y) sum(x$hotspots[x$year == y & x$month %in% months]))
print(do.call(rbind, lapply(names(khine), function(n) {
  a <- d[d$country == n, ]; main <- a[a$type == 0 & a$confidence != "l", ]
  ours <- total(a, 2:5); ratio <- ours / khine[[n]]
  data.frame(country = n, r = round(cor(ours, khine[[n]]), 3), ratio_min = round(min(ratio), 2), ratio_max = round(max(ratio), 2),
             feb_may_share_main = round(100 * mean(total(main, 2:5) / total(main, 1:12))))
})))
