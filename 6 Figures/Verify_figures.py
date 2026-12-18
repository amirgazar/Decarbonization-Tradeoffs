"""We check the figure files and their data, then record file hashes in a manifest."""
from pathlib import Path
import argparse
import csv
import gzip
import hashlib
import json
import shutil
from xml.etree import ElementTree as ET

from Figure_paths import ROOT, TITLES, data_path, folder, svg_path

RUN = "dispatch_0001_1000_05"


def sha(p):
    h=hashlib.sha256()
    with p.open('rb') as f:
        for block in iter(lambda:f.read(1024*1024),b''):
            h.update(block)
    return h.hexdigest()


def check_svg(number):
    path = svg_path(number)
    expected = {path}
    if number == "4":
        path = folder(number) / "Figure 4.svg"
        legend = folder(number) / "Figure 4 Legend.svg"
        ET.parse(legend)
        expected = {path, legend}
    if set(path.parent.glob("*.svg")) != expected:
        raise ValueError(f"Unexpected artwork for Figure {number}")
    others = {".pdf", ".png", ".jpg", ".jpeg", ".eps", ".tiff", ".tif"}
    # 1. We check that each figure folder contains only vector artwork.
    if any(p.suffix.lower() in others
           for p in path.parent.iterdir()):
        raise ValueError(f"Extra artwork for Figure {number}")
    root = ET.parse(path).getroot()
    if root.tag != "{http://www.w3.org/2000/svg}svg" or not root.get("viewBox"):
        raise ValueError(f"Invalid SVG for Figure {number}")
    tags = {el.tag.split("}")[-1] for el in root.iter()}
    if "image" in tags or not tags.intersection({"path", "rect", "polygon"}):
        raise ValueError(f"Expected vector drawing elements for Figure {number}")
    ids = {el.get("id") for el in root.iter() if el.get("id")}
    for el in root.iter():
        ref = el.get("{http://www.w3.org/1999/xlink}href", el.get("href"))
        if ref and (not ref.startswith("#") or ref[1:] not in ids):
            raise ValueError(f"Unresolved link {ref} in {path.name}")
    table = svg_path(number).with_suffix(".csv")
    if not table.is_file() or table.stat().st_size == 0:
        raise ValueError(f"Missing data for {path.name}")


def check_tables(results):
    final = results/'Final'
    run = json.loads((final/'run.json').read_text())
    costs = json.loads((results/'Costs/Run.json').read_text())
    if (run['run'],run['first'],run['last'],costs['simulations'],costs['dispatch']) != (RUN,1,1000,1000,RUN):
        raise ValueError('Expected the complete simulation set')
    key=sha(final/'Final_checksums.txt')
    if costs['dispatch_manifest_sha256']!=key:
        raise ValueError('Costs and dispatch do not match')
    # 2. We copy the new gas plant locations by county and compress the county damage draws for Figure 6.
    src=results/'Emissions'
    locations='New_gas_reference_counties.csv'
    shutil.copyfile(src/locations,data_path(locations))
    draws='County_damage_draws.csv'
    with (src/draws).open('rb') as a, data_path(draws+'.gz').open('wb') as b:
        with gzip.GzipFile(fileobj=b,mode='wb',mtime=0,compresslevel=4) as dest:
            shutil.copyfileobj(a,dest)
    if sha(folder("6") / "New_England_county_boundaries.json") != sha(
            ROOT.parent / "4 External Data/U.S. Census Geo Data/New_England_county_boundaries.json"):
        raise ValueError("The county geometry differs from the map source")
    chart_sizes={'4':336,'5':9,'6':50,'7':28,
                 'S1':2,'S2':208,'S3':104,'S4':9,'S5':8000}
    sizes={'Figure'+k+'.csv':v for k,v in chart_sizes.items()}
    sizes.update({'Figure5_draws.csv':9000,'Figure5_paired_differences.csv':1000,
                  'Figure7_trials.csv.gz':8000,'FigureS4_costs.csv':9000,
                  'Figure4_annual_checks.csv':676,
                  'Figure7_components.csv':105,'New_gas_reference_counties.csv':18,
                  'FigureS3_Roadmap.csv':6,'FigureS5_means.csv':8,
                  'County_damage_draws.csv.gz':200000})
    for name,n in sizes.items():
        opener=gzip.open if name.endswith('.gz') else open
        with opener(data_path(name),'rt',encoding='utf-8-sig',newline='') as f:
            count=sum(1 for _ in csv.reader(f))-1
            if count!=n:
                raise ValueError(f'{name} contains {count} records, expected {n}')
    # 3. We use relative paths so the manifest remains valid when the project folder moves.
    for number in TITLES:
        check_svg(number)
    hashes = {str(p.relative_to(ROOT)):sha(p) for number in TITLES
              for p in sorted(folder(number).iterdir()) if p.suffix in ('.json','.csv','.gz','.svg')}
    manifest={'run':RUN,'years':[2025,2050],'simulations':1000,'pathways':8,'hours_per_pathway_per_simulation':227904,
              'dispatch_manifest_sha256':key,'cost_manifest_sha256':sha(results/'Costs/Run.json'),
              'figure_records':sizes,'sha256':hashes}
    (ROOT/'Figure_manifest.json').write_text(json.dumps(manifest,indent=2)+'\n')

if __name__=='__main__':
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--results',type=Path,required=True)
    args=parser.parse_args()
    check_tables(args.results.resolve())
    print('Verified four manuscript figures and five SI figures.')
