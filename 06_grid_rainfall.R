# Monthly rainfall (mm) for each 100 km cell, from one year before the fire data, from the NOAA CMORPH climate data record:
# satellite-observed rainfall, 0.25 degree, daily, adjusted to rain gauges (Xie et al. 2017, doi:10.1175/JHM-D-16-0168.1). Needs the ncdf4 package.
source("05_grid_counts.R"); library(ncdf4)
rain_dir <- Sys.getenv("CMORPH_RAW", "cmorph_raw"); dir.create(rain_dir, showWarnings = FALSE)
days <- seq(as.Date(paste0(years[1] - 1, "-01-01")), as.Date(paste0(max(years), "-12-31")), 1); f <- file.path(rain_dir, format(days, "%Y%m%d.nc"))
for (i in which(!file.exists(f))) download.file(sprintf("https://noaa-cdr-precip-cmorph-pds.s3.amazonaws.com/data/daily/0.25deg/%s/CMORPH_V1.0_ADJ_0.25deg-DLY_00Z_%s.nc", format(days[i], "%Y/%m"), format(days[i], "%Y%m%d")), f[i], mode = "wb", quiet = TRUE)
nc <- nc_open(f[1]); lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat"); nc_close(nc)
ix <- which(lon > 90 & lon < 143); iy <- which(lat > -13 & lat < 30); p <- expand.grid(lon = lon[ix], lat = lat[iy])
cell <- apply(floor(xy6933(p$lon, p$lat) / 1e5), 1, paste, collapse = "_")
g <- read.csv(paste0("grid50_monthly_counts", tag, ".csv")); want <- unique(paste(floor(g$x50 / 2), floor(g$y50 / 2), sep = "_")); keep <- cell %in% want
one <- function(p) { nc <- nc_open(p); on.exit(nc_close(nc)); v <- c(ncvar_get(nc, "cmorph", c(min(ix), min(iy), 1), c(length(ix), length(iy), 1)))[keep]; v[v < 0] <- NA; tapply(v, cell[keep], mean, na.rm = TRUE) }
r <- do.call(cbind, lapply(f, one)); storage.mode(r) <- "double"
ym <- format(days, "%Y-%m"); s <- t(rowsum(t(ifelse(is.finite(r), r, 0)), ym)); k <- t(rowsum(t(is.finite(r) + 0), ym)); len <- c(table(ym))
s <- sweep(s / k, 2, len, "*"); cat("Cells wanted", length(want), "with rain", nrow(s), "; missing cell-days", sum(!is.finite(r)), "\n")
write.csv(data.frame(cell = rep(rownames(s), ncol(s)), ym = rep(colnames(s), each = nrow(s)), rain_mm = round(c(s), 1)), paste0("grid100_monthly_rain", tag, ".csv"), row.names = FALSE)
