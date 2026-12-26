# maps.R: the three maps. One family look: night paper, one light source per theme, Oswald title with the finding,
# every counted country ranked underneath.
suppressPackageStartupMessages({ library(ggplot2); library(ggtext); library(patchwork) })

# Fonts travel with the repository, so the maps look the same on every computer
systemfonts::register_font("Map Title", plain = "fonts/Oswald-Bold.ttf", bold = "fonts/Oswald-Bold.ttf")
systemfonts::register_font("Map Text", plain = "fonts/FiraSans-Regular.ttf", bold = "fonts/FiraSans-Bold.ttf")
systemfonts::register_font("Map Cond", plain = "fonts/FiraSansCondensed-Regular.ttf",
                           bold = "fonts/FiraSansCondensed-Bold.ttf")

PAL <- list(night = "#0E1116", land = "#262C35", other = "#191E25", line = "#0E1116",
            ink = "#ECE8E1", soft = "#A9ACB3", mute = "#6E737C")

THEMES <- list(
  snow = list(tag = "SNOW", accent = "#FFFFFF", var = "snow_pct", unit = "%", digits = 0,
              strip = "Share of each country under snow, %",
              source = "U.S. National Ice Center, IMS daily snow analysis, 4 km"),
  rain = list(tag = "RAIN", accent = "#5AA9FF", var = "rain_mm", unit = " mm", digits = 1,
              strip = "Average rain per country, mm (= litres per m²)",
              cols = c("#17406F", "#2470BF", "#5AA9FF", "#A9D6FF", "#F2FAFF"), breaks = c(1, 5, 10, 20, 40),
              source = "ECMWF open data (CC BY 4.0), weather model on a 25 km grid, not measurements; snowfall not included"),
  sun  = list(tag = "SUN", accent = "#FFC53D", var = "sun_kwh", unit = " kWh", digits = 1,
              strip = "Average solar energy per country, kWh per m²",
              cols = c("#262C35", "#5B2A3C", "#A83A32", "#EC7A1C", "#FFC53D", "#FFF6CF"),
              source = "ECMWF open data (CC BY 4.0), weather model on a 25 km grid, not measurements")
)

# Top of the sun scale: about what a clear day brings in southern Europe (35 N) on that date. It moves slowly with the
# season, so neighbouring days share nearly the same colours. 75% of the solar energy above the atmosphere.
sun_limit <- function(date, lat = 35 * pi / 180) {
  n <- as.integer(format(date, "%j"))
  dec <- 0.409 * sin(2 * pi * n / 365 - 1.39); ws <- acos(-tan(lat) * tan(dec))
  toa <- 24 / pi * 1.361 * (1 + 0.033 * cos(2 * pi * n / 365)) *
    (ws * sin(lat) * sin(dec) + cos(lat) * cos(dec) * sin(ws))
  round(0.75 * toa, 1)
}

nice_date <- function(d) paste(as.integer(format(d, "%d")), month.name[as.integer(format(d, "%m"))], format(d, "%Y"))
with_the <- function(x) ifelse(x %in% c("UK", "Netherlands"), paste("the", x), x)
sentence <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
num <- function(x, d) formatC(x, format = "f", digits = d)

# Always two balanced lines, so the map keeps its place from day to day
two_lines <- function(x) {
  plain <- gsub("<[^>]+>", "", x); words <- strsplit(plain, " ")[[1]]
  ends <- cumsum(nchar(words) + 1) - 1
  cut <- max(which(ends <= max(86, ceiling(nchar(plain) / 2) + 3)))
  if (cut == length(words)) return(paste0(x, "<br>&nbsp;"))
  head <- paste(words[seq_len(cut)], collapse = " "); rest <- paste(words[-seq_len(cut)], collapse = " ")
  paste0(substr(x, 1, nchar(x) - nchar(rest) - 1), "<br>", rest)
}

# Title and subtitle are computed from the day's numbers. `week` = the Europe row seven days earlier, if known.
wording <- function(theme, date, day, week) {
  eu <- day[day$country == "Europe", ]; ct <- day[day$country != "Europe", ]
  versus <- function(v, unit = "%") {
    if (!nrow(week)) return("")
    a <- round(eu[[v]]); b <- round(week[[v]])
    if (a == b) " A week earlier it was the same." else sprintf(" A week earlier it was %d%s.", b, unit)
  }
  top <- ct[which.max(ct[[THEMES[[theme]]$var]]), ]
  when <- sprintf("<b style='color:%s'>%s.</b> ", PAL$ink, nice_date(date))
  switch(theme,
    snow = list(
      title = if (eu$snow_pct < 1) "Almost no snow in Europe" else sprintf("Snow covers %d%% of Europe", round(eu$snow_pct)),
      sub = paste0(when, "White is land under snow.", versus("snow_pct"),
                   if (top$snow_pct >= 1) sprintf(" The snowiest country is %s, with %d%% of its land covered.",
                                                  with_the(top$country), round(top$snow_pct)))),
    rain = list(
      title = if (eu$rain_pct < 1) "A dry day in Europe" else sprintf("Rain fell on %d%% of Europe", round(eu$rain_pct)),
      sub = paste0(when, "At least 1 mm, by the ECMWF weather model.", versus("rain_pct"),
                   sprintf(" The wettest country was %s, with %s mm on average.", with_the(top$country), num(top$rain_mm, 1)))),
    sun = list(
      title = sprintf("%s got the most sun", sentence(with_the(top$country))),
      sub = paste0(when, "Solar energy reaching the ground, by the ECMWF weather model. ",
                   sprintf("%s received %s kWh per m², the European average was %s.",
                           sentence(with_the(top$country)), num(top$sun_kwh, 1), num(eu$sun_kwh, 1)))))
}

fill_scale <- function(theme, date) {
  th <- THEMES[[theme]]
  key <- guide_colourbar(theme = theme(legend.key.width = unit(5.2, "cm"), legend.key.height = unit(0.22, "cm"),
                                       legend.ticks = element_blank()))
  switch(theme,
    snow = scale_fill_gradient(low = "white", high = "white", na.value = "transparent", guide = "none"),
    rain = scale_fill_stepsn(colours = th$cols, breaks = th$breaks[-1], limits = c(1, 80), transform = "log10",
                             oob = scales::squish, na.value = "transparent", name = "mm of rain, from 1 mm",
                             guide = guide_coloursteps(theme = theme(legend.key.width = unit(5.2, "cm"),
                                                                     legend.key.height = unit(0.22, "cm")))),
    sun = scale_fill_gradientn(colours = th$cols, limits = c(0, sun_limit(date)), oob = scales::squish,
                               na.value = "transparent", name = "kWh per m²", guide = key))
}

# The raster as a data frame: counted countries only, nothing where there is no snow or less than 1 mm of rain
map_cells <- function(theme, layer, use) {
  r <- terra::mask(layer, terra::vect(use)); names(r) <- "v"
  if (theme == "snow") r <- terra::subst(r, 0, NA)
  if (theme == "rain") r <- terra::ifel(r < 1, NA, r)
  terra::as.data.frame(r, xy = TRUE, na.rm = FALSE)
}
map_layers <- function(theme, date, layer, countries) {
  use <- countries[countries$counted, ]; rest <- countries[!countries$counted, ]
  list(geom_sf(data = rest, fill = PAL$other, colour = NA),
       geom_sf(data = use, fill = PAL$land, colour = NA),
       geom_raster(data = map_cells(theme, layer, use), aes(x, y, fill = v)),
       geom_sf(data = use, fill = NA, colour = if (theme == "snow") "#8B95A3" else PAL$line, linewidth = 0.22),
       fill_scale(theme, date),
       coord_sf(crs = CRS_EU, xlim = c(WINDOW[1], WINDOW[2]), ylim = c(WINDOW[3], WINDOW[4]), expand = FALSE, datum = NA),
       theme_void(base_family = "Map Text"))
}

# The bare map for the web page: one pixel per 4 km cell, no text
save_web_map <- function(theme, date, layer, countries, file) {
  p <- ggplot() + map_layers(theme, date, layer, countries) +
    theme(legend.position = "none", plot.background = element_rect(fill = PAL$night, colour = NA))
  ggsave(file, p, width = 1300, height = 1038, units = "px", dpi = 200, device = ragg::agg_webp, lossy = TRUE, quality = 85,
         bg = PAL$night)
}

draw_map <- function(theme, date, layer, countries, day, week) {
  th <- THEMES[[theme]]; txt <- wording(theme, date, day, week)
  fill <- fill_scale(theme, date)

  map <- ggplot() + map_layers(theme, date, layer, countries) +
    theme(legend.position = "inside", legend.position.inside = c(0.01, 0.76), legend.justification = c(0, 1),
          legend.direction = "horizontal", legend.title.position = "top",
          legend.title = element_text(size = 9, colour = PAL$soft),
          legend.text = element_text(size = 8.5, colour = PAL$soft))

  # every country, ranked
  b <- day[day$country != "Europe", ]; b$v <- b[[th$var]]
  b <- b[order(-b$v, b$country), ]; b$rank <- seq_len(nrow(b)); top <- max(b$v, 0.1)
  b$lab <- ifelse(b$v > 0 & round(b$v, th$digits) == 0, paste0("<", num(10^-th$digits, th$digits)), num(b$v, th$digits))
  bars <- ggplot(b, aes(rank, v)) +
    geom_col(aes(fill = v), width = 0.72, show.legend = FALSE) +
    geom_text(aes(label = lab), vjust = -0.5, size = 2.35, family = "Map Cond", colour = PAL$soft) +
    geom_text(aes(y = -0.05 * top, label = country), angle = 90, hjust = 1, vjust = 0.5, size = 2.9,
              family = "Map Cond", colour = PAL$ink) +
    fill + guides(fill = "none") +
    scale_x_continuous(expand = expansion(add = 0.3)) +
    scale_y_continuous(limits = c(-1.35 * top, 1.18 * top), expand = c(0, 0)) +
    labs(subtitle = th$strip) + theme_void(base_family = "Map Text") +
    theme(plot.subtitle = element_text(size = 9.5, colour = PAL$soft, margin = margin(6, 0, 2, 0)))
  if (theme == "rain")                                       # averages below 1 mm keep the darkest blue
    bars <- bars + aes(fill = pmax(v, 1))

  map / bars + plot_layout(heights = c(6.4, 1.95)) +
    plot_annotation(
      tag_levels = NULL,
      title = sprintf("<span style='font-family:\"Map Cond\";font-size:11pt;color:%s'>EUROPE, DAY BY DAY &nbsp;·&nbsp; <b style='color:%s'>%s</b></span><br>%s",
                      PAL$soft, th$accent, th$tag, txt$title),
      subtitle = two_lines(txt$sub),
      caption = paste0("<b>Data</b> ", th$source, ". Borders: Natural Earth. Russia, Turkey and states under ",
                       "2,000 km² are not counted. &nbsp;·&nbsp; <b>Map</b> Loukas Theodosiou · #rstats ggplot2"),
      theme = theme(
        plot.background = element_rect(fill = PAL$night, colour = NA), plot.margin = margin(24, 32, 18, 32),
        plot.title = element_markdown(family = "Map Title", size = 32, colour = PAL$ink, lineheight = 1.25,
                                      margin = margin(0, 0, 6, 0)),
        plot.subtitle = element_markdown(family = "Map Text", size = 12, colour = PAL$soft, lineheight = 1.3,
                                         margin = margin(0, 0, 8, 0)),
        plot.caption = element_textbox_simple(family = "Map Text", size = 7.8, colour = PAL$mute, lineheight = 1.3,
                                              margin = margin(8, 0, 0, 0)))) &
    theme(panel.background = element_blank())
}
save_map <- function(p, file, dpi = 200)
  ggsave(file, p, width = 8, height = 10, dpi = dpi, bg = PAL$night, device = ragg::agg_png)
