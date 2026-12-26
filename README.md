# Snow, rain and sun over Europe, day by day

[![Daily maps](https://github.com/loukesio/europe-weather-maps/actions/workflows/daily.yml/badge.svg)](https://github.com/loukesio/europe-weather-maps/actions/workflows/daily.yml)

### 👉 [Open the web page](https://loukesio.github.io/europe-weather-maps/)

Three maps of Europe, redrawn every morning by a GitHub Action. On the page you can slide through the last 30 days, see
every country ranked, and compare a country with Europe. Below are the posters of the last complete day.

<table>
<tr>
<td width="33%"><a href="https://raw.githubusercontent.com/loukesio/europe-weather-maps/maps/snow.png"><img src="https://raw.githubusercontent.com/loukesio/europe-weather-maps/maps/snow.png" alt="Map of Europe with snow-covered land in white, and the share of each country under snow"></a></td>
<td width="33%"><a href="https://raw.githubusercontent.com/loukesio/europe-weather-maps/maps/rain.png"><img src="https://raw.githubusercontent.com/loukesio/europe-weather-maps/maps/rain.png" alt="Map of Europe with the day's rain in shades of blue, and the average rain per country"></a></td>
<td width="33%"><a href="https://raw.githubusercontent.com/loukesio/europe-weather-maps/maps/sun.png"><img src="https://raw.githubusercontent.com/loukesio/europe-weather-maps/maps/sun.png" alt="Map of Europe with the solar energy that reached the ground, from dark to bright yellow, and the average per country"></a></td>
</tr>
</table>

## What the maps show

| Map | Shows | Source |
|---|---|---|
| Snow | Land under snow, 4 km cells | [U.S. National Ice Center, IMS](https://doi.org/10.7265/N52R3PMC): analysts combine satellites and ground stations |
| Rain | Rain in 24 hours, in mm, without snowfall. "Rain fell" means at least 1 mm | [ECMWF open data](https://www.ecmwf.int/en/forecasts/datasets/open-data), CC BY 4.0 |
| Sun | Solar energy that reached the ground, in kWh per m² | ECMWF open data, CC BY 4.0 |

- **Rain and sun come from a weather model, not from measurements.** They add up the first six hours of the day's four model runs, on a 25 km grid. A single town can differ a lot, above all for rain.
- **"Europe"** is every European country of at least 2,000 km², plus Cyprus. Russia and Turkey are not counted, because most of their land is outside the map. Borders are the internationally recognised ones (Natural Earth, adapted for Crimea and Cyprus).
- Percentages are shares of land, on an equal-area grid: a square kilometre in Norway counts as much as one in Greece. Lakes are left out of the snow share.
- The top of the sun scale is a clear day in southern Europe at that time of year. It moves slowly with the season, so
  neighbouring days can be compared by colour, but summer and winter only by the numbers.

## The numbers

[`data/history.csv`](data/history.csv) has one row per day and country, from 26 November 2026: `snow_pct`, `rain_pct` (share with at least 1 mm), `rain_mm` and `sun_kwh`.

## Run it yourself

```bash
pip install -r requirements.txt     # reads the ECMWF files
Rscript run.R                       # newest day, maps/
Rscript run.R 2026-12-15            # an older day, maps/days/2026-12-15/
Rscript run.R backfill 30           # only fill in missing days: numbers and web maps
sh build_site.sh                    # the web page, in _site/
```

R packages: terra, sf, exactextractr, httr2, dplyr, ggplot2, ggtext, patchwork, ragg, systemfonts, scales. rnaturalearth is needed only to rebuild `data/countries.gpkg`.

The fonts in `fonts/` are Oswald and Fira Sans, under the SIL Open Font License.

Made by Loukas Theodosiou in R / ggplot2.
