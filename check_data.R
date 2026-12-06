# check_data.R - checks that the data services behind the extra map types still answer in the form the app expects.
# Run from the folder that holds app.R:   Rscript check_data.R
# It loads the app's own download code and asks each service once, for a small area: the Census Bureau's TIGERweb (Population and Housing),
# FEMA's flood map service (Flood zones), the Census Bureau's LODES files (Commuting), and OpenStreetMap through Overpass (Transit, Parking, Food access).
# Downloads go to a temporary folder, so nothing in the app's saved data changes. Takes about a minute, mostly for the West Virginia jobs files.
options(width = 220)
suppressPackageStartupMessages({ library(sf) })
Sys.setenv(STREET_MAPS_DATA = file.path(tempdir(), "check_data"))
app <- new.env(); suppressMessages(sys.source("app.R", envir = app))

lon <- -79.9559; lat <- 39.6295                               # Morgantown, West Virginia: on a river, with a bus system
bb <- c(xmin = lon - 0.01, ymin = lat - 0.008, xmax = lon + 0.01, ymax = lat + 0.008)
crs <- app$utm_epsg(lon, lat)

`%||%` <- function(a, b) if (is.null(a)) b else a
check <- function(name, maps, f) {
  t0 <- Sys.time()
  r <- tryCatch(f(), error = function(e) list(ok = FALSE, note = substr(gsub("\\s+", " ", conditionMessage(e)), 1, 70)))
  data.frame(service = name, maps = maps, result = if (isTRUE(r$ok)) "ok" else "FAIL", seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1),
             note = r$note %||% "", stringsAsFactors = FALSE)
}

rows <- list(
  check("Census TIGERweb", "Population, Housing", function() {
    x <- app$census_fetch(bb)
    ok <- !is.null(x) && nrow(x) > 0 && all(c("GEOID", "POP100", "HU100") %in% names(x))
    list(ok = ok, note = if (ok) paste(nrow(x), "block groups") else "no block groups, or the fields changed")
  }),
  check("FEMA flood zones", "Flood zones", function() {
    x <- app$flood_fetch(bb, 1000)
    ok <- !is.null(x) && nrow(x) > 0 && "FLD_ZONE" %in% names(x)
    list(ok = ok, note = if (ok) paste0(nrow(x), " zones: ", paste(sort(unique(x$FLD_ZONE)), collapse = " ")) else "no zones, or the fields changed")
  }),
  check("Census LODES", "Commuting", function() {
    yr <- app$lodes_year("wv")
    if (is.na(yr)) return(list(ok = FALSE, note = "no West Virginia file found for 2015 to 2023"))
    f <- app$lodes_get(app$lodes_url("wv", "wac", yr)); on.exit(unlink(f))
    x <- app$lodes_read(f, "w_geocode")
    list(ok = nrow(x) > 1000, note = sprintf("%d, %s block groups with jobs", yr, format(nrow(x), big.mark = ",")))
  }),
  check("Overpass transit", "Transit, Transit access", function() {
    x <- app$fetch_roads(lon, lat, 1500, crs, detail = "transit")
    n_r <- if (is.null(x$routes)) 0 else nrow(x$routes); n_s <- if (is.null(x$stops)) 0 else nrow(x$stops)
    list(ok = n_r + n_s > 0, note = sprintf("%d routes, %d stops", n_r, n_s))
  }),
  check("Overpass places", "Parking, Food access", function() {
    x <- app$load_places(lon, lat, 1500, crs)
    n_lots <- if (is.null(x$lots)) 0 else length(x$lots)
    list(ok = x$n_food + n_lots > 0, note = sprintf("%d food places, %d parking lots", x$n_food, n_lots))
  })
)
out <- do.call(rbind, rows)
print(out, row.names = FALSE)
cat("\n")
if (all(out$result == "ok")) cat("Every service answered in the expected form.\n") else
  cat("A FAIL row means that map type will show its 'did not answer' or 'nothing to show' message. Run this again in a few minutes;",
      "if the same row keeps failing while your connection works, the service may have changed its address or fields.\n")
