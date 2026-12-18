"""We count the daytime population in overlapping project buffers once per pathway and trial.

We use the ISO-NE geographic diagram (2020), DOE EIS-0463, EA-2155 and the ISO-NE
and NYISO intertie diagrams to locate hypothetical projects and corridors.
We measure distances in km and hold the LandScan USA 2021 population grid fixed.
"""
import json
import os
import zlib
from pathlib import Path

import numpy as np
import pandas as pd
from PIL import Image, ImageDraw, TiffImagePlugin

from Impacts import require

STEP = .5
# 1. We define project sizes in MW and limits on the buffer radius in km.
PROJ_SIZE = {
    "Imports QC": 1200,
    "Imports NYISO": 1200,
    "Offshore Wind": 1000,
    "Solar": 100,
}
PROJECTS = {
    "Solar": ("Solar", 1.5, 16),
    "Offshore": ("Offshore Wind", 16, 44),
    "Quebec": ("Imports QC", 5, 27),
    "NewYork": ("Imports NYISO", 5, 27),
}
ROUTES = {
    "Quebec": {
        "Pittsburg to Deerfield": [(-71.50,45.01), (-71.52,44.43), (-71.72,44.07),
                                    (-71.66,43.45), (-71.25,43.14)],
        "Beattie to Lewiston": [(-70.72,45.52), (-69.98,45.34), (-69.88,44.79), (-70.22,44.10)],
    },
}
# 2. We use two polygons for offshore sites south of New England and in the Gulf of Maine.
SEA = [[(-71.40,40.88), (-70.12,40.88), (-70.12,41.08), (-71.40,41.08)],
       [(-70.30,42.84), (-69.85,43.30), (-68.55,43.62), (-68.55,43.82),
        (-69.99,43.50), (-70.40,42.98)]]
EXCLUSIVE = [k+" only" for k in PROJECTS] + ["Multiple types"]


def project(lon, lat):
    """We project coordinates in km using a Lambert azimuthal equal-area projection centered on 44° N, 71° W."""
    dl, p, p0 = np.radians(np.asarray(lon)+71), np.radians(lat), np.radians(44.)
    k = 6371.0088*np.sqrt(2/(1 + np.sin(p0)*np.sin(p) + np.cos(p0)*np.cos(p)*np.cos(dl)))
    x = k*np.cos(p)*np.sin(dl)
    y = k*(np.cos(p0)*np.sin(p) - np.sin(p0)*np.cos(p)*np.cos(dl))
    return np.column_stack((x,y))


# 3. We define New England land and offshore regions.
def masks(root):
    src = root / "4 External Data/U.S. Census Geo Data/New_England_county_boundaries.json"
    t = json.loads(src.read_text(encoding="utf-8"))
    arc = [np.cumsum(x,axis=0)*t["transform"]["scale"] + t["transform"]["translate"]
           for x in t["arcs"]]
    land = Image.new("L", (2000,2000))
    sea = Image.new("L", land.size)

    def fill(img, ll, value):
        ij = np.rint((project(*np.asarray(ll).T)+500)/STEP).astype(int)
        ImageDraw.Draw(img).polygon([tuple(i) for i in ij], fill=value)

    counties = t["objects"]["counties"]["geometries"]
    require({g["properties"]["state"] for g in counties} == {"09","23","25","33","44","50"},
            "Check New England county coverage")
    for g in counties:
        polygons = [g["arcs"]] if g["type"] == "Polygon" else g["arcs"]
        for polygon in polygons:
            for i, ring in enumerate(polygon):
                ll = np.concatenate([arc[j] if j >= 0 else arc[~j][::-1] for j in ring])
                fill(land, ll, int(i == 0))
    for polygon in SEA:
        fill(sea, polygon, 1)
    land = np.asarray(land, dtype=bool)
    return land, np.asarray(sea, dtype=bool) & ~land


# 4. We read LandScan daytime population counts.
RASTER = "landscan-usa-2021-conus-day.tif"


def population_file(root, explicit=None):
    """We locate the LandScan USA 2021 daytime population file for the contiguous United States."""
    path = explicit or os.environ.get("PHASED_LANDSCAN")
    if path:
        path = Path(path).expanduser()
        require(path.is_file() and path.name == RASTER, f"Expected the original {RASTER} at {path}")
        return path
    for base in (root, root.parent / "Computer Code"):
        folder = base / "4 External Data/ORNL LandScan"
        for src in (folder / "landscan-usa-2021-day" / RASTER, folder / RASTER):
            if src.is_file():
                return src
    raise ValueError(
        f"Figure 7c requires LandScan USA 2021 daytime counts. Supply --landscan {RASTER} "
        f"or place it in {root / '4 External Data/ORNL LandScan/landscan-usa-2021-day'}. "
        "The run stopped without replacing any Figure 7 results."
    )


def population_tiles(src, bounds, conus=True):
    """We read tiles that intersect the study area and return populated cell centers in WGS84 coordinates."""
    # 5. We reverse horizontal differencing when the file uses it to compress values within rows.
    # 6. We decode one tile at a time to limit memory use.
    with src.open("rb") as stream:
        header = stream.read(8)
        require(header[:4] == b"II*\x00", "Expected the original little-endian ORNL TIFF")
        tags = TiffImagePlugin.ImageFileDirectory_v2(ifh=header)
        stream.seek(tags.next)
        tags.load(stream)
        require(tags.get(277, 1) == 1 and tags.get(262) == 1 and tags.get(259) in (8, 32946)
                and tags.get(317, 1) in (1, 2), "Use the original single-band population counts")
        geo = tags[34735]
        keys = {geo[i]: geo[i+3] for i in range(4, len(geo), 4)}
        require(keys.get(2048) == 4326 and keys.get(1025) == 1, "Expected WGS84 pixel areas")
        dx, dy = tags[33550][:2]
        ix, iy, _, west, north, _ = tags[33922]
        width, height = tags[256], tags[257]
        require(ix == iy == 0 and abs(dx-1/1200) < 1e-10 and abs(dy-1/1200) < 1e-10,
                "Expected ORNL 3 arc-second grid")
        if conus:
            # 7. We check the grid dimensions and bounds against conus_day_metadata.xml.
            extent = [west, north - height*dy, west + width*dx, north]
            require((width, height) == (69900, 30300)
                    and np.allclose(extent, [-125, 24.25, -66.75, 49.5], rtol=0, atol=dx/2),
                    f"Unexpected CONUS raster extent {extent} or dimensions {width} x {height}")
        kind, bits = tags.get(339, (1,))[0], tags[258][0]
        require(kind in (1, 2) and bits in (8, 16, 32), "Expected integer population counts")
        dtype = np.dtype(("<u" if kind == 1 else "<i") + str(bits//8))
        missing = int(tags[42113])
        tw, th = tags[322], tags[323]
        require(0 < tw <= 2048 and 0 < th <= 2048, "Invalid ORNL tile size")
        offsets, sizes = tags[324], tags[325]
        across = (width+tw-1)//tw
        require(len(offsets) == len(sizes) == across*((height+th-1)//th), "Incomplete tile index")
        x0, y0, x1, y1 = bounds
        for j in range(max(0, int((north-y1)/dy)//th), min((height-1)//th, int((north-y0)/dy)//th)+1):
            for i in range(max(0, int((x0-west)/dx)//tw), min(across-1, int((x1-west)/dx)//tw)+1):
                pos = j*across+i
                if offsets[pos] == sizes[pos] == 0:
                    continue
                nbytes = tw*th*dtype.itemsize
                require(0 < sizes[pos] <= 2*nbytes, "Bad compressed tile length")
                stream.seek(offsets[pos])
                decoder = zlib.decompressobj()
                raw = decoder.decompress(stream.read(sizes[pos]), nbytes+1)
                require(decoder.eof and len(raw) == nbytes, "Incomplete population tile")
                data = np.frombuffer(raw, dtype=dtype).reshape(th, tw)
                if tags.get(317, 1) == 2:
                    data = np.cumsum(data, axis=1, dtype=dtype)
                data = data[:min(th, height-j*th), :min(tw, width-i*tw)]
                require(((data >= 0) | (data == missing)).all(), "Negative population in raster")
                yy, xx = np.nonzero((data > 0) & (data != missing))
                lon, lat = west+(i*tw+xx+.5)*dx, north-(j*th+yy+.5)*dy
                keep = (lon >= x0) & (lon <= x1) & (lat >= y0) & (lat <= y1)
                yield lon[keep], lat[keep], data[yy[keep], xx[keep]]


def daytime_population(src, land):
    """We sum daytime counts in each 500 m land cell on the project grid."""
    weights = np.zeros(land.shape, np.float64)
    for lon, lat, counts in population_tiles(src, (-74.1, 40.7, -66.75, 47.7)):
        cols, rows = np.rint((project(lon, lat)+500)/STEP).astype(int).T
        ok = (cols >= 0) & (cols < land.shape[1]) & (rows >= 0) & (rows < land.shape[0])
        np.add.at(weights, (rows[ok], cols[ok]), counts[ok])
    weights[~land] = 0
    require(10_000_000 < weights.sum() < 20_000_000, "Check daytime raster coverage in New England")
    iy, ix = np.nonzero(weights)
    return np.column_stack((ix, iy))*STEP-500, weights[iy, ix]


# 8. We define transmission corridors and buffer distances.
def corridor(rng, name):
    # 9. We fix the endpoints of each route and move interior points up to 10 km to either side.
    if name == "NewYork":
        key = "Western Massachusetts"
        vertices = [(-73.35,42.56),(-73.10,42.53),(-72.85,42.52),(-72.57,42.54)]
    else:
        key = rng.choice(list(ROUTES[name]))
        vertices = list(ROUTES[name][key])
    line = project(*np.asarray(vertices).T)
    width = 10.0
    v = line[-1] - line[0]
    length = np.linalg.norm(v)
    normal = np.array([-v[1], v[0]]) / length
    line[1:-1] += rng.uniform(-width, width, (len(line)-2,1))*normal
    return key, line


def segment_hit(points, a, b, radius):
    v = b-a
    u = ((points[:,0]-a[0])*v[0] + (points[:,1]-a[1])*v[1]) / np.dot(v,v)
    u = np.clip(u, 0, 1)
    return (points[:,0]-a[0]-u*v[0])**2 + (points[:,1]-a[1]-u*v[1])**2 <= radius**2


# 10. We count people near one or more projects.
def simulate(root, delta, audit, trials, raster=None):
    raster = population_file(root, raster)
    land, sea = masks(root)
    points, pop = daytime_population(raster, land)
    return _simulate_sites(delta, audit, trials, land, sea, points, pop)


def _simulate_sites(delta, audit, trials, land, sea, points, pop):
    """We count people near projects in each pathway and count each location once in the total."""
    order = np.argsort(points[:,0])
    points, pop = points[order], pop[order]
    px, py = points[:,0].copy(), points[:,1].copy()
    grids = {k:np.argwhere(m)[:,::-1]*STEP-500 for k,m in [("Solar",land), ("Offshore",sea)]}
    # 11. We round each increase in capacity up to whole projects, allowing for floating-point noise.
    counts = pd.DataFrame(index=delta.index)
    for name, (tech, _, _) in PROJECTS.items():
        counts[name] = np.ceil(delta[tech] / PROJ_SIZE[tech] - 1e-9).astype(int)
    print("Population represented", int(pop.sum()), flush=True)
    print(counts.to_string(), flush=True)
    # 12. We track which populated cells fall within a buffer at each project count used by a pathway.
    needed = {k:set(counts[k]) for k in PROJECTS}
    plans = list(counts.itertuples(name=None))
    rng = np.random.default_rng(20261214)
    records, lines = [], []
    # 13. We use the same ordered list of sites and buffer radii across pathways in each trial.
    for trial in trials:
        if trial % 250 == 0:
            print(f"Spatial trial {trial:,} of {len(trials):,}", flush=True)
        hit, contacts = {}, {}
        for tech, (_, low, high) in PROJECTS.items():
            n = max(needed[tech])
            radii = rng.uniform(low, high, n)
            if tech in grids:
                grid = grids[tech]
                centers = grid[rng.integers(len(grid), size=n)]
                left = np.searchsorted(px, centers[:,0]-radii)
                right = np.searchsorted(px, centers[:,0]+radii, side="right")
            union = np.zeros(len(pop), bool)
            gross = 0.
            hit[tech,0], contacts[tech,0] = union.copy(), gross
            for i, r in enumerate(radii):
                if tech in grids:
                    sl = slice(left[i], right[i])
                    x, y = centers[i]
                    inside = (px[sl]-x)**2 + (py[sl]-y)**2 <= r*r
                else:
                    key, line = corridor(rng, tech)
                    sl = slice(px.searchsorted(line[:,0].min()-r),
                               px.searchsorted(line[:,0].max()+r, side="right"))
                    inside = np.zeros(len(px[sl]), bool)
                    for a, b in zip(line, line[1:]):
                        inside |= segment_hit(points[sl], a, b, r)
                    if audit:
                        lines.append((trial, tech, i+1, key, r, json.dumps(line.tolist())))
                union[sl] |= inside
                gross += pop[sl][inside].sum()
                if i+1 in needed[tech]:
                    hit[tech,i+1], contacts[tech,i+1] = union.copy(), gross
        for path, *nums in plans:
            keys = list(zip(PROJECTS, nums))
            flags = [hit[k] for k in keys]
            times = np.sum(flags, axis=0, dtype=np.uint8)
            exclusive = [pop[f & (times==1)].sum() for f in flags] + [pop[times>1].sum()]
            unique = pop[times>0].sum()
            repeated = sum(contacts[k] for k in keys)
            require(abs(sum(exclusive)-unique) < 1e-5 and unique <= min(pop.sum(),repeated)+1e-5,
                    "Invalid overlap accounting")
            records.append([trial,path,*exclusive,unique,repeated])
    data = pd.DataFrame(records, columns=["Simulation","Pathway",*EXCLUSIVE,"Unique","Contacts"])
    data = data.set_index(["Simulation","Pathway"]).sort_index()
    require(len(data) == len(trials)*len(delta) and data.index.is_unique, "Incomplete spatial trials")
    u = data.Unique.unstack()
    require((u[["A","C1"]]==0).all().all(), "Unexpected proximity without projects")
    require(u[["C2","C3","D"]].le(u.B1, axis=0).all().all(), "Check paired project lists")
    if audit:
        cols = ["Simulation","Source","Project","Route","Radius_km","Vertices_LAEA_km"]
        pd.DataFrame(lines, columns=cols).to_csv(audit/"corridors.csv.gz", index=False, compression={"method":"gzip","mtime":0})
        counts.to_csv(audit/"project_counts.csv")
    data.attrs["population"] = int(pop.sum())
    return data
