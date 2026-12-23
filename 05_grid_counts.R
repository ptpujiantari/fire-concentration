# Counts vegetation fires (type 0, nominal + high confidence) in equal-area 50 km cells, by country, month and day/night.
# Uses the raw files that 01_count_hotspots.R downloads, and fetches any that are missing. Base R only.
# PERIOD=early repeats the count for Suomi NPP, 2012-2018 (its record starts on 20 January 2012); the default is NOAA-20, 2019-2025.
early <- Sys.getenv("PERIOD") == "early"; years <- if (early) 2012:2018 else 2019:2025; sat <- if (early) "viirs-snpp" else "viirs-jpss1"; tag <- if (early) "_2012_2018" else ""
raw_dir <- Sys.getenv("FIRMS_RAW", "firms_raw"); options(timeout = 1800)
files <- c(Cambodia = "Cambodia", Indonesia = "Indonesia", Laos = "Lao_PDR", Malaysia = "Malaysia", Myanmar = "Myanmar", Philippines = "Philippines", Thailand = "Thailand", `Timor-Leste` = "Timor-Leste", Vietnam = "Vietnam")
# EPSG:6933 (cylindrical equal area, WGS84, standard parallel 30 degrees), metres
xy6933 <- function(lon, lat) { a <- 6378137; e2 <- 0.0066943799901413165; e <- sqrt(e2); k <- cos(pi / 6) / sqrt(1 - e2 / 4); s <- sin(lat * pi / 180)
  q <- (1 - e2) * (s / (1 - e2 * s^2) - log((1 - e * s) / (1 + e * s)) / (2 * e)); cbind(a * k * lon * pi / 180, a * q / (2 * k)) }
if (sys.nframe() == 0) { dir.create(raw_dir, showWarnings = FALSE)
  g <- expand.grid(country = names(files), year = years, stringsAsFactors = FALSE)
  one <- function(i) { p <- file.path(raw_dir, sprintf("%s_%d_%s.csv", sat, g$year[i], files[[g$country[i]]]))
    cat(g$country[i], g$year[i], "\n")
    if (!file.exists(p)) { part <- paste0(p, ".part")   # renamed only when complete, so a broken download is fetched again
      download.file(sprintf("https://firms.modaps.eosdis.nasa.gov/data/country/%s/%d/%s", sat, g$year[i], basename(p)), part, mode = "wb", quiet = TRUE); file.rename(part, p) }
    h <- names(read.csv(p, nrows = 1)); cc <- rep("NULL", length(h)); names(cc) <- h
    cc[c("latitude", "longitude")] <- "numeric"; cc[c("acq_date", "confidence", "daynight", "type")] <- "character"
    d <- read.csv(p, colClasses = unname(cc)); d <- d[d$type == "0" & d$confidence != "l", ]
    z <- floor(xy6933(d$longitude, d$latitude) / 50000)
    k <- table(paste(z[, 1], z[, 2], as.integer(substr(d$acq_date, 6, 7)), d$daynight)); v <- do.call(rbind, strsplit(names(k), " "))
    data.frame(country = g$country[i], x50 = as.integer(v[, 1]), y50 = as.integer(v[, 2]), year = g$year[i], month = as.integer(v[, 3]), daynight = v[, 4], hotspots = as.integer(k)) }
  r <- lapply(seq_len(nrow(g)), one); r <- do.call(rbind, r)
  write.csv(r[do.call(order, r[1:6]), ], paste0("grid50_monthly_counts", tag, ".csv"), row.names = FALSE); cat(nrow(r), "rows,", sum(r$hotspots), "hotspots\n")
}
