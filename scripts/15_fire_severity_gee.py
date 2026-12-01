#!/usr/bin/env python3
# -----------------------------------------------------------------------
# 15_fire_severity_gee.py — burn severity (dNBR, RdNBR, RBR) from
# Sentinel-2 and Landsat via Google Earth Engine.
#
# For each confirmed fire: counts every pixel inside the perimeter into a
# histogram (the full-fire severity distribution), and extracts the mean
# value at each of the project's sampling sites (for per-site severity),
# from whichever of Sentinel-2 / Landsat actually has usable imagery for
# that fire's era. Historical fires (pre-2015) and quail_2012 therefore
# only ever produce Landsat rows -- Sentinel-2 did not exist yet.
#
# Follows the DSE Disturbance Toolbox methodology (fire severity tool):
#   - NBR = (NIR - SWIR2) / (NIR + SWIR2); Sentinel-2 uses B8A (narrow NIR)
#     and B12, both 20 m. Landsat (needed for pre-2015 fires, which DSE
#     doesn't cover) uses its NIR band and SWIR2 (B7), 30 m.
#   - dNBR  = NBR_pre - NBR_post
#   - RdNBR = dNBR / max(sqrt(|NBR_pre|), 0.001)
#   - RBR   = dNBR / (NBR_pre + 1.001)   (Parks et al. 2014)
#   - pre and post images are each the per-pixel MEDIAN of every scene in
#     the window (robust to leftover cloud, haze and noise)
#   - no unburned-area (offset) correction
# One addition to DSE: clouds and cloud shadows are masked first (Sentinel-2
# SCL, Landsat QA_PIXEL), so the median is taken over clear observations.
#
# Pre-fire scenes: 30-16 days before the fire date. Post-fire scenes: 5-40
# days after. Keeping both close to the fire keeps them in the same season,
# so dNBR isn't inflated by pre-fire green-up (a year-long pre window let
# each pixel come from any month). The 5-day post buffer guards against
# catching the fire still smoldering, since the only date we have per fire
# is a single recorded date, not a confirmed out/containment date. A fire
# with no usable scene in either window is skipped (and reported).
#
# Setup (first time only):
#   python3 -m venv .venv
#   source .venv/bin/activate
#   pip install -r requirements.txt
#
# Run:
#   source .venv/bin/activate
#   python scripts/15_fire_severity_gee.py                  # all 22 fires
#   python scripts/15_fire_severity_gee.py --fire cahuila_2017   # one fire, for testing
#
# Reads:
#   output/fire_boundaries_confirmed_shp/fire_boundaries_confirmed.shp
#   output/recent/recent_sites_coordinates.csv
#   output/historical/historical_sites_coordinates.csv
#
# Writes:
#   output/fire_severity/fire_severity_histogram.csv (EVERY pixel inside the
#       perimeter, counted into bins of width HIST_BIN for dNBR and RBR)
#   output/fire_severity/site_severity.csv          (per-site means)
# -----------------------------------------------------------------------

import argparse
import json
from datetime import date, datetime, timedelta, timezone
from pathlib import Path

import ee
import geopandas as gpd
import pandas as pd

ROOT = Path(__file__).resolve().parent.parent
PERIMETERS_PATH = ROOT / "output" / "fire_boundaries_confirmed_shp" / "fire_boundaries_confirmed.shp"
RECENT_SITES_PATH = ROOT / "output" / "recent" / "recent_sites_coordinates.csv"
HISTORICAL_SITES_PATH = ROOT / "output" / "historical" / "historical_sites_coordinates.csv"
OUT_DIR = ROOT / "output" / "fire_severity"

EE_CREDENTIALS_PATH = Path.home() / ".config" / "earthengine" / "credentials"

# Scene-selection windows, as day offsets from the fire date.
PRE_WINDOW = (-30, -16)
POST_WINDOW = (5, 40)

# Full-fire histogram: every pixel in the perimeter, counted server-side
# (too many pixels to download one by one for large fires)
HIST_MIN, HIST_MAX, HIST_BIN = -1.0, 2.0, 0.005

S2_START = date(2015, 6, 23)  # first usable Sentinel-2 SR data


# ---- Earth Engine setup ----

def init_ee():
    with open(EE_CREDENTIALS_PATH) as f:
        project = json.load(f)["project"]
    ee.Initialize(project=project)


# ---- band prep: cloud-mask, scale to reflectance, rename to common NIR/SWIR2 ----

def _mask_s2(image):
    scl = image.select("SCL")
    # 3 = cloud shadow, 8/9 = cloud medium/high probability, 10 = cirrus
    mask = scl.neq(3).And(scl.neq(8)).And(scl.neq(9)).And(scl.neq(10))
    return image.updateMask(mask)


def _mask_landsat(image):
    qa = image.select("QA_PIXEL")
    # Collection 2 QA_PIXEL bits: 1 dilated cloud, 2 cirrus, 3 cloud, 4 cloud shadow
    mask = (qa.bitwiseAnd(1 << 1).eq(0)
            .And(qa.bitwiseAnd(1 << 2).eq(0))
            .And(qa.bitwiseAnd(1 << 3).eq(0))
            .And(qa.bitwiseAnd(1 << 4).eq(0)))
    return image.updateMask(mask)


def _prep_s2(image):
    masked = _mask_s2(image)
    out = masked.select(["B8A", "B12"]).divide(10000).rename(["NIR", "SWIR2"])
    return (out
            .set("CLOUD_PCT", image.get("CLOUDY_PIXEL_PERCENTAGE"))
            .set("SENSOR", "Sentinel-2")
            .set("SATELLITE", "Sentinel-2")
            .set("system:time_start", image.get("system:time_start")))


def _prep_landsat(nir_band):
    # returns a per-image prep function closed over which raw band is "NIR"
    # (SR_B5 for OLI/L8-L9, SR_B4 for TM/ETM+/L4-L5-L7) -- SWIR2 is SR_B7 for all.
    def prep(image):
        masked = _mask_landsat(image)
        out = (masked.select([nir_band, "SR_B7"])
               .multiply(0.0000275).add(-0.2)
               .rename(["NIR", "SWIR2"]))
        return (out
                .set("CLOUD_PCT", image.get("CLOUD_COVER"))
                .set("SENSOR", "Landsat")
                .set("SATELLITE", image.get("SPACECRAFT_ID"))
                .set("system:time_start", image.get("system:time_start")))
    return prep


def s2_collection(geom, start, end):
    if end < S2_START:
        return None
    start = max(start, S2_START)
    return (ee.ImageCollection("COPERNICUS/S2_SR_HARMONIZED")
            .filterBounds(geom)
            .filterDate(start.isoformat(), end.isoformat())
            .map(_prep_s2))


def landsat_collection(geom, start, end):
    oli = (ee.ImageCollection("LANDSAT/LC09/C02/T1_L2")
           .merge(ee.ImageCollection("LANDSAT/LC08/C02/T1_L2")))
    tm = (ee.ImageCollection("LANDSAT/LE07/C02/T1_L2")
          .merge(ee.ImageCollection("LANDSAT/LT05/C02/T1_L2"))
          .merge(ee.ImageCollection("LANDSAT/LT04/C02/T1_L2")))
    col = (oli.filterBounds(geom).filterDate(start.isoformat(), end.isoformat()).map(_prep_landsat("SR_B5"))
           .merge(tm.filterBounds(geom).filterDate(start.isoformat(), end.isoformat()).map(_prep_landsat("SR_B4"))))
    return col


SENSORS = {
    "Sentinel-2": {"collection_fn": s2_collection, "scale": 20},
    "Landsat": {"collection_fn": landsat_collection, "scale": 30},
}


# ---- scene selection ----

def _window(center, start_offset, end_offset):
    d0 = center + timedelta(days=start_offset)
    d1 = center + timedelta(days=end_offset)
    return (d0, d1) if d0 <= d1 else (d1, d0)


def _ms_to_date_str(ms):
    return datetime.fromtimestamp(ms / 1000, tz=timezone.utc).date().isoformat()


def build_composite(collection):
    """Returns (median_image, [date_str, ...], n_scenes), or (None, [], 0) if
    the collection is empty. Each pixel is the median of its clear (unmasked)
    observations across every scene in the window."""
    if collection is None:
        return None, [], 0
    n = collection.size().getInfo()
    if n == 0:
        return None, [], 0
    times = collection.aggregate_array("system:time_start").getInfo()
    dates = sorted({_ms_to_date_str(t) for t in times})
    return collection.median(), dates, n


def select_pre_post(geom, fire_date, collection_fn):
    pre_start, pre_end = _window(fire_date, *PRE_WINDOW)
    pre_img, pre_dates, pre_n = build_composite(collection_fn(geom, pre_start, pre_end))
    if pre_img is None:
        return None

    post_start, post_end = _window(fire_date, *POST_WINDOW)
    post_img, post_dates, post_n = build_composite(collection_fn(geom, post_start, post_end))
    if post_img is None:
        return None

    return {
        "pre_img": pre_img, "pre_dates": pre_dates, "pre_n": pre_n,
        "post_img": post_img, "post_dates": post_dates, "post_n": post_n,
    }


# ---- severity computation ----

def severity_stack(pre_img, post_img):
    nbr_pre = pre_img.normalizedDifference(["NIR", "SWIR2"]).rename("nbr_pre")
    nbr_post = post_img.normalizedDifference(["NIR", "SWIR2"]).rename("nbr_post")
    dnbr = nbr_pre.subtract(nbr_post).rename("dnbr")
    rdnbr = dnbr.divide(nbr_pre.abs().sqrt().max(0.001)).rename("rdnbr")
    rbr = dnbr.divide(nbr_pre.add(1.001)).rename("rbr")
    return nbr_pre.addBands([nbr_post, dnbr, rdnbr, rbr])


# ---- per-fire processing ----

def process_fire(fire_label, fire_name, fire_year, fire_date, geom, sites_for_fire):
    site_rows = []
    hist_rows = []

    for sensor_name, cfg in SENSORS.items():
        selection = select_pre_post(geom, fire_date, cfg["collection_fn"])
        if selection is None:
            print(f"  [{sensor_name}] no usable pre/post imagery for {fire_label} -- skipped")
            continue

        pre_dates = ";".join(selection["pre_dates"])
        post_dates = ";".join(selection["post_dates"])
        print(f"  [{sensor_name}] pre={pre_dates} ({selection['pre_n']} scene(s)) "
              f"post={post_dates} ({selection['post_n']} scene(s))")

        stack = severity_stack(selection["pre_img"], selection["post_img"])
        scale = cfg["scale"]

        # full-fire histogram: every pixel inside the perimeter (whole
        # pixels whose centre falls inside), binned; values outside
        # HIST_MIN..HIST_MAX are dropped
        n_bins = int(round((HIST_MAX - HIST_MIN) / HIST_BIN))
        hist = stack.select(["dnbr", "rbr"]).reduceRegion(
            reducer=ee.Reducer.fixedHistogram(HIST_MIN, HIST_MAX, n_bins).unweighted(),
            geometry=geom, scale=scale, maxPixels=1e10, tileScale=4,
        ).getInfo()
        for metric in ["dnbr", "rbr"]:
            for bin_min, count in (hist.get(metric) or []):
                if count > 0:
                    hist_rows.append({
                        "fire_label": fire_label, "sensor": sensor_name, "metric": metric,
                        "bin_min": round(bin_min, 6), "bin_mid": round(bin_min + HIST_BIN / 2, 6),
                        "n_pixels": int(count),
                    })

        # per-site means, batched into one reduceRegions call
        if sites_for_fire:
            site_features = [
                ee.Feature(
                    ee.Geometry.Rectangle([s["min_lon"], s["min_lat"], s["max_lon"], s["max_lat"]]),
                    {"site_id": s["site_id"]},
                )
                for s in sites_for_fire
            ]
            reduced = stack.reduceRegions(
                collection=ee.FeatureCollection(site_features),
                reducer=ee.Reducer.mean(), scale=scale,
            ).getInfo()
            for feat in reduced["features"]:
                props = feat["properties"]
                site_rows.append({
                    "site_id": props.get("site_id"), "fire_label": fire_label,
                    "sensor": sensor_name,
                    "pre_dates": pre_dates, "pre_n_scenes": selection["pre_n"],
                    "post_dates": post_dates, "post_n_scenes": selection["post_n"],
                    "nbr_pre": props.get("nbr_pre"), "nbr_post": props.get("nbr_post"),
                    "dnbr": props.get("dnbr"), "rdnbr": props.get("rdnbr"),
                "rbr": props.get("rbr"),
                })

    return site_rows, hist_rows


def fire_geometry(row):
    return ee.Geometry(json.loads(gpd.GeoSeries([row.geometry]).to_json())["features"][0]["geometry"])


def reconstruct_fire_label(fire_name, fire_year):
    return f"{fire_name.strip().lower().replace(' ', '_')}_{int(fire_year)}"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--fire", help="only process this fire_label (for testing), e.g. cahuila_2017")
    args = parser.parse_args()

    init_ee()

    perimeters = gpd.read_file(PERIMETERS_PATH)
    sites = pd.concat(
        [pd.read_csv(RECENT_SITES_PATH), pd.read_csv(HISTORICAL_SITES_PATH)],
        ignore_index=True,
    )

    OUT_DIR.mkdir(parents=True, exist_ok=True)

    all_site_rows = []
    all_hist_rows = []

    for _, fire in perimeters.iterrows():
        fire_label = reconstruct_fire_label(fire["fire_name"], fire["year"])
        if args.fire and fire_label != args.fire:
            continue

        fire_date = pd.to_datetime(fire["fire_date"]).date()
        sites_for_fire = sites[sites["fire_label"] == fire_label].to_dict("records")
        if not sites_for_fire:
            print(f"WARNING: no sites matched fire_label '{fire_label}' "
                  f"(from shapefile fire_name='{fire['fire_name']}', year={fire['year']}) -- check the join")

        print(f"{fire_label} (fire_date={fire_date}, {len(sites_for_fire)} sites)")
        geom = fire_geometry(fire)

        site_rows, hist_rows = process_fire(
            fire_label, fire["fire_name"], int(fire["year"]), fire_date, geom, sites_for_fire,
        )
        all_site_rows.extend(site_rows)
        all_hist_rows.extend(hist_rows)

    pd.DataFrame(all_site_rows).to_csv(OUT_DIR / "site_severity.csv", index=False)
    pd.DataFrame(all_hist_rows).to_csv(OUT_DIR / "fire_severity_histogram.csv", index=False)
    print(f"\nWrote {len(all_site_rows)} site rows and {len(all_hist_rows)} histogram rows to {OUT_DIR}")


if __name__ == "__main__":
    main()
