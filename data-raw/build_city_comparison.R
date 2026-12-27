# Works out the street network figures of the four cities shown under Next to other cities, and saves them in data/city_comparison.csv.
# Run from the project root:  Rscript data-raw/build_city_comparison.R
# It downloads each city's streets from OpenStreetMap once, with the same functions the app uses, so the figures are measured the same way as any map. A city
# that is already in the file is kept, so a run that was cut short can simply be started again. Add --all to measure every city afresh.

if (!file.exists("app.R")) stop("Run this script from the project root, the folder that holds app.R.")
fresh <- "--all" %in% commandArgs(trailingOnly = TRUE)
suppressMessages({ library(sf); library(dplyr) })
env <- new.env(parent = globalenv())
suppressMessages(sys.source("app.R", envir = env))

cities <- data.frame(
  city = c("Calcutta", "Dublin", "Lawrence, Kansas", "Bloomington, Indiana"),
  lon = c(88.34778, -6.250442, -95.25786, -86.54022),       # the points a search in the app finds, so a map and its comparison agree
  lat = c(22.53356, 53.36013, 38.95992, 39.1658))
radius_m <- 5000L
out <- file.path("data", "city_comparison.csv")

measure <- function(lon, lat) {
  crs <- env$utm_epsg(lon, lat)
  roads <- env$fetch_roads(lon, lat, radius_m, crs, NULL, detail = "all")
  lines <- env$prep_lines(roads, lon, lat, radius_m, crs)
  if (is.null(lines)) stop("no streets came back")
  clip <- st_buffer(env$center_of(lon, lat, crs), radius_m * 0.988)        # the same edge the app uses
  net <- env$network_stats(lines, env$segments_of(lines), clip, as.numeric(st_area(clip)) / 1e6, radius_m * 0.03)
  if (is.null(net)) stop("the streets could not be measured (", nrow(lines), " pieces, and the app measures up to ", env$max_net_lines, ")")
  net
}

done <- if (!fresh) env$read_comparison(out)
for (i in seq_len(nrow(cities))) {
  if (cities$city[i] %in% done$city) { cat(cities$city[i], "is already saved.\n"); next }
  cat("Measuring", cities$city[i], "...\n")
  net <- tryCatch(measure(cities$lon[i], cities$lat[i]), error = function(e) { cat("  not measured:", conditionMessage(e), "\n"); NULL })
  if (is.null(net)) next
  row <- data.frame(city = cities$city[i], junctions_per_km2 = round(net$int_per_km2, 2), dead_end_share = round(net$dead_share, 4),
                    one_way_share = round(net$oneway_share, 4), order = round(net$order, 4), radius_km = radius_m / 1000, taken = format(Sys.Date()))
  done <- rbind(done, row)
  utils::write.csv(done[order(match(done$city, cities$city)), ], out, row.names = FALSE)
  print(row, row.names = FALSE)
}
left <- setdiff(cities$city, done$city)
if (length(left) == 0) cat("\nAll four cities are in", out, "\n") else cat("\nStill to measure:", paste(left, collapse = "; "), "\nRun the script again in a few minutes.\n")
