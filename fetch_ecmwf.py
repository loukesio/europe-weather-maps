"""Rain, snowfall and sunlight for one UTC day, from ECMWF open data (CC BY 4.0).

Usage: python fetch_ecmwf.py 2026-12-25 data/raw
Adds up the first 6 hours of the day's four model runs (00, 06, 12, 18 UTC), on a 0.25 degree grid. Every hour
thus comes from a forecast at most 6 hours old, closer to what happened than one 24-hour forecast.
Only the fields needed are downloaded (about 4 MB). They are packed with CCSDS, which the GDAL inside R
often cannot read (it returns zeros), so ecCodes, ECMWF's own library, decodes them here.
Output: ecmwf_<date>_{tp,sf,ssrd}.asc for the European window.
"""
import json, sys, time, urllib.error, urllib.request
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import eccodes as ec
import numpy as np

BASE = "https://storage.googleapis.com/ecmwf-open-data"
W, E, S, N, RES = -40.0, 75.0, 25.0, 80.0, 0.25          # window, degrees
UNITS = {"tp": 1000.0, "sf": 1000.0, "ssrd": 1 / 3.6e6}   # m -> mm, m -> mm, J/m2 -> kWh/m2
LIMIT = {"tp": 1000, "sf": 1000, "ssrd": 12}              # plausible daily maxima


def get(url, rng=None, tries=4):
    req = urllib.request.Request(url, headers={"Range": f"bytes={rng[0]}-{rng[1]}"} if rng else {})
    for i in range(tries):
        try:
            with urllib.request.urlopen(req, timeout=60) as r:
                return r.read()
        except Exception as e:
            if i == tries - 1 or getattr(e, "code", None) == 404:
                raise
            time.sleep(5 * (i + 1))


def index(d, run):
    """The run's list of fields. The 06 and 18 UTC runs were called 'scda' in the past, now all are 'oper'."""
    for stream in ("oper", "scda"):
        stem = f"{BASE}/{d}/{run}z/ifs/0p25/{stream}/{d}{run}0000-6h-{stream}-fc"
        try:
            return stem, [json.loads(l) for l in get(stem + ".index").decode().splitlines() if l.strip()]
        except urllib.error.HTTPError as e:
            if e.code != 404:
                raise
    sys.exit(f"The {run} UTC run of {d} is not available")


def download(d, run):
    stem, idx = index(d, run)
    msgs = {}
    for par in UNITS:
        rec = [r for r in idx if r["param"] == par and r["levtype"] == "sfc"]
        if len(rec) != 1:
            sys.exit(f"{par}, run {run}: expected one field, found {len(rec)}")
        a, n = rec[0]["_offset"], rec[0]["_length"]
        msgs[par] = get(stem + ".grib2", (a, a + n - 1))
    return msgs


def field(msg, run, par):
    h = ec.codes_new_from_message(msg)
    ni, nj = ec.codes_get(h, "Ni"), ec.codes_get(h, "Nj")
    lon0, lat0 = (ec.codes_get(h, f"{k}OfFirstGridPointInDegrees") for k in ("longitude", "latitude"))
    if ec.codes_get(h, "startStep") != 0 or ec.codes_get(h, "endStep") != 6:
        sys.exit(f"{par}, run {run}: not a 0 to 6 h total")
    v = ec.codes_get_values(h).reshape(nj, ni) * UNITS[par]
    ec.codes_release(h)
    if v.max() <= 0:
        sys.exit(f"{par}, run {run}: only zeros, stopping")
    lon = (lon0 + RES * np.arange(ni) + 180) % 360 - 180
    lat = lat0 - RES * np.arange(nj)
    order = np.argsort(lon)
    cols = order[(lon[order] >= W) & (lon[order] <= E)]
    return np.maximum(v[(lat >= S) & (lat <= N)][:, cols], 0)


def main(day, out):
    d = day.replace("-", "")
    runs = ("00", "06", "12", "18")
    with ThreadPoolExecutor(4) as pool:
        msgs = dict(zip(runs, pool.map(lambda r: download(d, r), runs)))
    total = {}
    for par in UNITS:
        z = total[par] = sum(field(msgs[run][par], run, par) for run in runs)
        if z.max() > LIMIT[par]:
            sys.exit(f"{par}: maximum {z.max():.3f} is not plausible, stopping")
    for par, z in total.items():                         # written only when all three are complete
        head = (f"ncols {z.shape[1]}\nnrows {z.shape[0]}\nxllcorner {W - RES / 2}\nyllcorner {S - RES / 2}\n"
                f"cellsize {RES}\nNODATA_value -9999")
        np.savetxt(Path(out) / f"ecmwf_{day}_{par}.asc", z, fmt="%.4f", header=head, comments="")


if __name__ == "__main__":
    main(*sys.argv[1:3])
