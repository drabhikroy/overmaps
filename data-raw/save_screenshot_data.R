# Collects the real streets that the README screenshots show, so the pictures can be made on another computer.
# Run from the project root:  Rscript data-raw/save_screenshot_data.R
# Streets already downloaded by the app are used as they are, and the rest are downloaded once. Everything goes to tests/shots/data, which Git ignores.
# A run that was cut short can simply be started again.

if (!file.exists("app.R")) stop("Run this script from the project root, the folder that holds app.R.")
suppressMessages({ library(sf); library(dplyr) })
env <- new.env(parent = globalenv())
suppressMessages(sys.source("app.R", envir = env))
out <- file.path("tests", "shots", "data"); dir.create(out, recursive = TRUE, showWarnings = FALSE)

places <- list(
  list(q = "Morgantown, West Virginia", layers = c("all", "nature", "paths", "lights")),
  list(q = "Dublin, Ireland", layers = "all"),
  list(q = "Lawrence, Kansas", layers = "all"),
  list(q = "Kolkata, West Bengal, India", layers = "all"),
  list(q = "Bloomington, Indiana", layers = "all"))
missing <- character(0)
for (p in places) {
  slug <- gsub("[^a-z]+", "_", tolower(p$q)); f <- file.path(out, paste0("place_", slug, ".rds"))
  hit <- if (file.exists(f)) readRDS(f) else tryCatch(env$geocode(p$q), error = function(e) { cat(p$q, "was not found:", conditionMessage(e), "\n"); NULL })
  if (is.null(hit)) { missing <- c(missing, p$q); next }
  hit <- hit[1, ]; saveRDS(hit, f)
  # the same center and starting radius the app gives the place, so its own first map can be made from these streets
  at <- env$center_places(hit)[1, ]; lon <- at$lon; lat <- at$lat
  r <- as.integer(round(1000 * env$radius_plan(env$enclosing_radius_m(hit$boundary[[1]], lon, lat))$value))
  for (d in p$layers) {
    g <- file.path(out, paste0(slug, "_", d, ".rds")); if (file.exists(g)) { cat(p$q, d, "is already saved.\n"); next }
    cat("Getting", p$q, d, "...\n")
    x <- tryCatch(env$fetch_roads(lon, lat, r, env$utm_epsg(lon, lat), NULL, detail = d), error = function(e) { cat("  not saved:", conditionMessage(e), "\n"); NULL })
    if (is.null(x)) { missing <- c(missing, paste(p$q, d)); next }
    saveRDS(list(q = p$q, lon = lon, lat = lat, radius_m = r, detail = d, data = x, taken = Sys.time()), g)
  }
}
if (length(missing) == 0) cat("\nEverything is in", out, "\n") else cat("\nStill missing:", paste(missing, collapse = "; "), "\nRun the script again in a few minutes.\n")
