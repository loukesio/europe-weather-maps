# run.R: snow, rain and sun maps of Europe, the numbers in data/history.csv, and the maps for the web page
#
#   Rscript run.R                 newest day available (what the daily GitHub Action runs)
#   Rscript run.R 2026-12-01      posters of an older day, in maps/days/
#   Rscript run.R backfill 30     only fill in what is missing for the last 30 days: numbers and web maps
source("R/data.R"); source("R/maps.R")
args <- commandArgs(trailingOnly = TRUE)
for (d in c(RAW, "maps", "web/days")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
countries <- get_countries()
HIST <- "data/history.csv"
KEEP <- 30                                              # days of maps on the web page
hist <- if (file.exists(HIST)) read.csv(HIST) else NULL

web_files <- function(date) file.path("web/days", date, paste0(names(THEMES), ".webp"))
one_day <- function(date, countries) {
  get_ecmwf(date)
  l <- list(snow = read_snow(date), rain = read_rain(date), sun = read_sun(date))
  tab <- summarise_day(date, countries, l$snow, l$rain, l$sun)
  dir.create(file.path("web/days", date), recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(l)) save_web_map(names(l)[i], date, l[[i]], countries, web_files(date)[i])
  list(layers = l, table = tab)
}
add_history <- function(new) {
  h <- rbind(hist[!hist$date %in% new$date, ], new)
  h <- h[order(h$date, h$country != "Europe", h$country), ]
  write.csv(h, HIST, row.names = FALSE, quote = FALSE); h
}
# Keep the newest days and list them for the page
index_web <- function() {
  days <- sort(list.files("web/days"), decreasing = TRUE)
  ok <- vapply(days, \(d) all(file.exists(web_files(d))), NA)
  unlink(file.path("web/days", setdiff(days, head(days[ok], KEEP))), recursive = TRUE)
  days <- rev(head(days[ok], KEEP))
  writeLines(sprintf('{"days": [%s]}', paste0(sprintf('{"date": "%s", "sun_max": %.1f}', days, sun_limit(as.Date(days))),
                                              collapse = ", ")), "web/days.json")
}

if (length(args) && args[1] == "backfill") {
  days <- as.character(Sys.Date() - seq(as.integer(args[2]), 2))
  days <- days[!(days %in% hist$date & vapply(days, \(d) all(file.exists(web_files(d))), NA))]
  if (length(days)) {
    cl <- parallel::makeCluster(min(4, length(days)))
    parallel::clusterExport(cl, c("web_files", "one_day"))
    new <- parallel::parLapplyLB(cl, days, \(d) tryCatch({
      source("R/data.R"); source("R/maps.R"); d <- as.Date(d)
      ims_archive(d); one_day(d, get_countries())$table
    }, error = \(e) paste0(d, ": ", conditionMessage(e))))
    parallel::stopCluster(cl)
    bad <- vapply(new, is.character, NA)
    if (any(bad)) message("Not filled in:\n", paste(new[bad], collapse = "\n"))
    if (any(!bad)) add_history(do.call(rbind, new[!bad]))
  }
  index_web(); message("Filled in: ", length(days), " days asked"); quit(status = 0)
}

date <- if (length(args)) as.Date(args[1]) else ims_latest()
if (length(args)) ims_archive(date)
if (date < Sys.Date() - 5 && !length(args)) stop("The newest snow file is from ", date, ": the source has stopped updating")
if (date >= as.Date(format(Sys.time(), tz = "UTC"))) {
  message("The day ", date, " is not over yet. Run again tomorrow morning."); quit(status = 0)
}
x <- one_day(date, countries)
hist <- add_history(x$table)
week <- hist[hist$country == "Europe" & hist$date == as.character(date - 7), ]
out <- if (length(args)) file.path("maps", "days", date) else "maps"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
for (t in names(THEMES)) save_map(draw_map(t, date, x$layers[[t]], countries, x$table, week), file.path(out, paste0(t, ".png")))
if (!length(args)) writeLines(as.character(date), "maps/date.txt")
index_web()
print(x$table[1:6, ]); message("Done: ", date)
