"""1. We use the figure number and title to locate each SVG and its data files."""
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parent
TITLES = {
    "4": "Battery operation during peak demand",
    "5": "Total costs and paired differences",
    "6": "Air pollution damages by source county",
    "7": "Ecological impacts",
    "S1": "Canadian hydropower accounting",
    "S2": "Annual supply and battery discharge",
    "S3": "High Electrification benchmark",
    "S4": "Contributions to total cost variance",
    "S5": "Surplus and unmet demand",
}
SOURCES = {
    "New_gas_reference_counties.csv": "6",
    "County_damage_draws.csv.gz": "6",
}


def folder(number, root=ROOT):
    path = Path(root) / f"Figure {number} - {TITLES[number]}"
    path.mkdir(parents=True, exist_ok=True)
    return path


def svg_path(number, root=ROOT):
    return folder(number, root) / f"Figure{number}.svg"


def data_path(name, root=ROOT):
    match = re.match(r"Figure(S?\d+)[_.]", name)
    number = match[1] if match else SOURCES[name]
    return folder(number, root) / name
