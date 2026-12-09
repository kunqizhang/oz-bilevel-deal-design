"""
Count 2027 Opportunity Zone (OZ 2.0) tracts within half a mile of a passenger rail stop
(rail transit, commuter rail or intercity rail).

Used for one sentence in the Introduction of "Can Opportunity Zones help pay for transit?".

Data (all public, downloaded at run time):
  * Treasury, "2027 QOZ Designations" (Oct. 30, 2026):
    https://home.treasury.gov/system/files/131/OZ2-Designations-2027-Data-Transparency-10302026.xlsx
  * BTS National Transit Map (NTM) Stops, NTAD (feed download date Sept. 23, 2026):
    https://services.arcgis.com/xOi1kZaI0eWDREZv/arcgis/rest/services/NTAD_National_Transit_Map_Stops/FeatureServer/0
  * Census TIGERweb, 2020 census tracts as used in ACS 2025 (Connecticut planning regions):
    https://tigerweb.geo.census.gov/arcgis/rest/services/TIGERweb/Tracts_Blocks/MapServer/7

Definitions:
  * Passenger rail stops: NTM stops whose service type includes "Rail" (commuter and intercity rail),
    "Subway, Metro", or "Tram, Streetcar, Light rail", excluding station entrances
    (location_type 2) and generic nodes (location_type 3).
  * A tract is "within half a mile" of a stop if any part of the tract lies within
    0.5 statute miles of the stop (TIGERweb spatial query with a 0.5-mile distance).

Result when run on Dec. 6, 2026: 1,153 of 6,576 designated tracts (1,123 of 3,982
non-rural tracts; 30 rural tracts), in 38 states and territories including DC.

Requires: pandas, openpyxl, requests.  Usage: python oz_station_overlay.py
"""
import io
import json

import pandas as pd
import requests

OZ_URL = ("https://home.treasury.gov/system/files/131/"
          "OZ2-Designations-2027-Data-Transparency-10302026.xlsx")
NTM_URL = ("https://services.arcgis.com/xOi1kZaI0eWDREZv/arcgis/rest/services/"
           "NTAD_National_Transit_Map_Stops/FeatureServer/0/query")
TRACT_URL = ("https://tigerweb.geo.census.gov/arcgis/rest/services/TIGERweb/"
             "Tracts_Blocks/MapServer/7/query")
WHERE = ("(stop_type_text LIKE '%Rail%' OR stop_type_text LIKE '%Subway%' "
         "OR stop_type_text LIKE '%Tram, Streetcar%') "
         "AND (location_type IS NULL OR location_type NOT IN ('2','3'))")


def designated_tracts():
    r = requests.get(OZ_URL, timeout=60)
    r.raise_for_status()
    df = pd.read_excel(io.BytesIO(r.content), sheet_name="oz2_designations", dtype=str)
    df.columns = ["geoid", "qozid", "state", "county", "rural"]
    return df


def rail_stops():
    rows, offset = [], 0
    while True:
        p = dict(where=WHERE, outFields="stop_lat,stop_lon", returnGeometry="false",
                 resultOffset=offset, resultRecordCount=2000, f="json")
        j = requests.get(NTM_URL, params=p, timeout=120).json()
        feats = j["features"]
        rows += [f["attributes"] for f in feats]
        if len(feats) < 2000 and not j.get("exceededTransferLimit"):
            break
        offset += len(feats)
    pts = {(round(float(a["stop_lon"]), 5), round(float(a["stop_lat"]), 5)) for a in rows
           if a["stop_lon"] not in (None, "") and a["stop_lat"] not in (None, "")}
    return sorted(p for p in pts if p[0] != 0)


def tracts_near(points, batch=100):
    near = set()
    for i in range(0, len(points), batch):
        geom = {"points": [list(p) for p in points[i:i + batch]],
                "spatialReference": {"wkid": 4326}}
        data = dict(geometry=json.dumps(geom), geometryType="esriGeometryMultipoint",
                    inSR="4326", spatialRel="esriSpatialRelIntersects", distance="0.5",
                    units="esriSRUnit_StatuteMile", outFields="GEOID",
                    returnGeometry="false", f="json")
        j = requests.post(TRACT_URL, data=data, timeout=180).json()
        if j.get("exceededTransferLimit"):
            raise RuntimeError("Transfer limit exceeded; use a smaller batch.")
        near |= {f["attributes"]["GEOID"] for f in j["features"]}
    return near


if __name__ == "__main__":
    oz = designated_tracts()
    pts = rail_stops()
    near = tracts_near(pts)
    oz["near_rail"] = oz["geoid"].isin(near)
    hit = oz[oz["near_rail"]]
    print(f"Unique rail stop locations: {len(pts)}")
    print(f"Designated tracts: {len(oz)}; within 0.5 mile of a rail stop: {len(hit)} "
          f"({len(hit) / len(oz):.1%})")
    nr = oz[oz["rural"] == "Non-Rural"]
    print(f"Non-rural: {nr['near_rail'].sum()} of {len(nr)}; "
          f"rural: {(hit['rural'] == 'Rural').sum()}")
    print(f"States and territories with at least one: {hit['state'].nunique()}")
    hit[["geoid", "state", "county", "rural"]].to_csv("out/oz2_tracts_near_rail.csv", index=False)
