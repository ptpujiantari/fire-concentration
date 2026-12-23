# Counts NASA FIRMS NOAA-20 VIIRS 375 m hotspots by region, month and day, 2019-2025. Base R only.
# Downloads the 77 country-year files (about 610 MB) into raw_dir if they are not there yet.
raw_dir <- Sys.getenv("FIRMS_RAW", "firms_raw"); dir.create(raw_dir, showWarnings = FALSE); options(timeout = 1800)
years <- 2019:2025
countries <- c("Brunei_Darussalam","Cambodia","Indonesia","Lao_PDR","Malaysia","Myanmar","Philippines","Singapore","Thailand","Timor-Leste","Vietnam")
label <- c(Brunei_Darussalam = "Brunei", Lao_PDR = "Laos")

# Islands from coordinates. The file already limits points to one country.
indo <- function(x, y) {
  r <- rep(NA_character_, length(x)); set <- function(k, v) { i <- is.na(r) & k; r[i] <<- v }
  set(x >= 114.43 & x < 125.5 & y < -7.9, "Nusa Tenggara & Bali")
  set(x >= 105.0 & x < 117 & y < -5.97 | x >= 105.95 & x < 117 & y < -5.5, "Java")
  set(x < 108.45, "Sumatra")
  set(x < 118.6 | x < 119.2 & y > 0, "Kalimantan")
  set(x < 124.2 | x < 127.2 & y > 0.2 & x < 125.6 | x < 127.2 & y > 2.8, "Sulawesi")
  set(x > 129.2 & y > -2.4 | x > 131.8 & y > -4.8 | x > 135.2, "Papua")
  set(TRUE, "Maluku"); r }
region_of <- function(country, x, y) if (country == "Indonesia") indo(x, y) else
  if (country == "Malaysia") ifelse(x < 106, "Peninsular Malaysia", "Sabah & Sarawak") else rep(country, length(x))

one <- function(country, year) {
  f <- sprintf("viirs-jpss1_%d_%s.csv", year, country); p <- file.path(raw_dir, f)
  cat(country, year, "\n")
  if (!file.exists(p)) { part <- paste0(p, ".part")   # renamed only when complete, so a broken download is fetched again
    download.file(sprintf("https://firms.modaps.eosdis.nasa.gov/data/country/viirs-jpss1/%d/%s", year, f), part, mode = "wb", quiet = TRUE); file.rename(part, p) }
  h <- names(read.csv(p, nrows = 1)); cc <- rep("NULL", length(h)); names(cc) <- h
  cc[c("latitude","longitude")] <- "numeric"; cc[c("acq_date","confidence","version","daynight","type")] <- "character"
  d <- read.csv(p, colClasses = unname(cc))
  nm <- if (country %in% names(label)) label[[country]] else country
  d$country <- nm; d$region <- region_of(nm, d$longitude, d$latitude); d$n <- 1L
  stopifnot(all(substr(d$acq_date, 1, 4) == year))
  d$month <- as.integer(substr(d$acq_date, 6, 7)); d$year <- year
  list(m = aggregate(n ~ country + region + year + month + type + confidence + daynight + version, d, sum),
       d = aggregate(n ~ country + region + acq_date, d[d$type == "0" & d$confidence != "l", ], sum))
}
g <- expand.grid(country = countries, year = years, stringsAsFactors = FALSE)
g <- g[order(-(g$country %in% c("Myanmar", "Indonesia", "Thailand"))), ]
res <- lapply(seq_len(nrow(g)), function(i) one(g$country[i], g$year[i]))
m <- do.call(rbind, lapply(res, `[[`, "m")); d <- do.call(rbind, lapply(res, `[[`, "d"))
names(m)[names(m) == "n"] <- names(d)[names(d) == "n"] <- "hotspots"
write.csv(m[do.call(order, m[1:7]), ], "firms_noaa20_monthly_by_class.csv", row.names = FALSE)
write.csv(d[do.call(order, d[1:3]), ], "firms_noaa20_daily.csv", row.names = FALSE)
