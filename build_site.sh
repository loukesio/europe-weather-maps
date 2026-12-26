#!/bin/sh
# Put the web page together in _site/: page + maps of the last days + posters of the newest day + numbers.
# Look at it locally with:  sh build_site.sh && python3 -m http.server -d _site
set -e
rm -rf _site && cp -r site _site
cp -r web/days web/days.json _site/
mkdir _site/latest && cp maps/snow.png maps/rain.png maps/sun.png _site/latest/
cp data/history.csv _site/
