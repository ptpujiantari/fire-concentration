# Compares the study's Suomi NPP counts for 2012-2017 with the monthly shares in Table 2 of Li et al. (2019), VIIRS columns.
# Li et al. used all active fires; this study keeps vegetation fires with nominal or high confidence, so small differences are expected.
d <- read.csv("grid50_monthly_counts_2012_2018.csv"); d <- d[d$year <= 2017, ]
li <- data.frame(country = c("Myanmar","Laos","Thailand","Cambodia","Vietnam","Philippines","Indonesia","Malaysia"), first = c(2,2,2,2,2,2,8,8), li = c(92.86,90.15,81.88,67.82,70.29,73.09,68.27,23.52), li_peak = c(3,4,3,2,3,4,9,3))
m <- tapply(d$hotspots, list(d$country, factor(d$month, 1:12)), sum, default = 0)[li$country, ]
li$ours <- sapply(1:8, function(i) 100 * sum(m[i, li$first[i] + 0:2]) / sum(m[i, ])); li$peak <- max.col(m); li$difference <- li$ours - li$li; print(li, digits = 3)
