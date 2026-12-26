# run.R: draw today's snow, rain and sun maps of Europe and add the numbers to data/history.csv
#
#   Rscript run.R                 newest day available (what the daily GitHub Action runs)
#   Rscript run.R 2026-12-01      maps of an older day
#   Rscript run.R backfill 30     only fill in missing days of the last 30 in the history, no maps
source("R/data.R")
args <- commandArgs(trailingOnly = TRUE)
dir.create(RAW, recursive = TRUE, showWarnings = FALSE); dir.create("maps", showWarnings = FALSE)
countries <- get_countries()
HIST <- "data/history.csv"
hist <- if (file.exists(HIST)) read.csv(HIST) else NULL

one_day <- function(date) {
  get_ecmwf(date)
  l <- list(snow = read_snow(date), rain = read_rain(date), sun = read_sun(date))
  list(layers = l, table = summarise_day(date, countries, l$snow, l$rain, l$sun))
}
add_history <- function(new) {
  h <- rbind(hist[!hist$date %in% new$date, ], new)
  h <- h[order(h$date, h$country != "Europe", h$country), ]
  write.csv(h, HIST, row.names = FALSE, quote = FALSE); h
}

if (length(args) && args[1] == "backfill") {
  days <- Sys.Date() - seq(as.integer(args[2]), 2)
  days <- days[!as.character(days) %in% hist$date]
  cl <- parallel::makeCluster(4)
  new <- parallel::parLapplyLB(cl, as.character(days), \(d) tryCatch({
    source("R/data.R"); d <- as.Date(d); countries <- get_countries()
    ims_archive(d); get_ecmwf(d)
    summarise_day(d, countries, read_snow(d), read_rain(d), read_sun(d))
  }, error = \(e) paste0(d, ": ", conditionMessage(e))))
  parallel::stopCluster(cl)
  bad <- vapply(new, is.character, NA); if (any(bad)) message("Not filled in:\n", paste(new[bad], collapse = "\n"))
  new <- new[!bad]
  if (!length(new)) { message("Nothing to add"); quit(status = 0) }
  add_history(do.call(rbind, new)); quit(status = 0)
}

date <- if (length(args)) as.Date(args[1]) else ims_latest()
if (length(args)) ims_archive(date)
if (date < Sys.Date() - 5 && !length(args)) stop("The newest snow file is from ", date, ": the source has stopped updating")
if (date >= as.Date(format(Sys.time(), tz = "UTC"))) {
  message("The day ", date, " is not over yet. Run again tomorrow morning."); quit(status = 0)
}
x <- one_day(date)
hist <- add_history(x$table)
source("R/maps.R")
week <- hist[hist$country == "Europe" & hist$date == as.character(date - 7), ]
out <- if (length(args)) file.path("maps", "days", date) else "maps"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
for (t in names(THEMES)) save_map(draw_map(t, date, x$layers[[t]], countries, x$table, week), file.path(out, paste0(t, ".png")))
if (!length(args)) writeLines(as.character(date), "maps/date.txt")
print(x$table[1:6, ]); message("Done: ", date)
