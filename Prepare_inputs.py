"""We restore and verify the large New England inputs from Zenodo."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
from tempfile import TemporaryDirectory
from urllib.request import Request, urlopen
from zipfile import ZipFile

ROOT = Path(__file__).resolve().parent
CATALOGUE = "https://amirgazar.github.io/us-powerplants-phased/json/zenodo-public.json"
CHUNK = 1024 * 1024


# 1. We identify the exact archive using its filename, size and SHA-256 digest.
def digest(path):
    h = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(CHUNK), b""):
            h.update(chunk)
    return h.hexdigest()


def record_number(info):
    if info.get("zenodo_record"):
        return str(int(info["zenodo_record"]))
    with urlopen(Request(CATALOGUE, headers={"Accept": "application/json"}), timeout=45) as response:
        rows = json.load(response)["records"]
    for row in rows:
        if row.get("public_access_verified") is not True:
            continue
        for f in row.get("files", []):
            if (f["filename"], f["bytes"], f.get("sha256")) == (info["archive"], info["size"], info["sha256"]):
                return str(int(row["record_url"].rstrip("/").split("/")[-1]))
    raise SystemExit("This input archive is not in the public catalogue. Supply the matching ZIP with --archive.")


def download(info, target):
    record = record_number(info)
    url = f"https://zenodo.org/records/{record}/files/{info['archive']}?download=1"
    print(f"Downloading {info['archive']} from Zenodo record {record}", flush=True)
    request = Request(url, headers={"User-Agent": "PHASED/1.0 (+https://github.com/amirgazar/Decarbonization-Tradeoffs)"})
    with urlopen(request, timeout=180) as source, target.open("xb") as output:
        for block in iter(lambda: source.read(CHUNK), b""):
            output.write(block)
            if output.tell() > info["size"]:
                raise ValueError("Download exceeds the expected archive size.")


# 2. We keep user changes and restore only missing inputs.
def prepare(archive=None, verify=False):
    info = json.loads((ROOT / "Input_archive.json").read_text(encoding="utf-8"))
    files = info["files"]
    missing = []
    for name, item in files.items():
        path = ROOT / name
        if ROOT not in path.resolve().parents:
            raise ValueError(f"Unexpected input path: {name}")
        if not path.is_file():
            missing.append(name)
        elif verify and (path.stat().st_size != item["size"] or digest(path) != item["sha256"]):
            raise ValueError(f"Input differs from the New England study: {name}")
    if missing:
        with TemporaryDirectory(dir=ROOT) as work:
            source = Path(archive).expanduser() if archive else ROOT / info["archive"]
            if not archive and not source.exists():
                source = Path(work) / info["archive"]
                download(info, source)
            if source.stat().st_size != info["size"] or digest(source) != info["sha256"]:
                raise ValueError(f"Incorrect or incomplete archive: {source}")
            with ZipFile(source) as z:
                if sorted(z.namelist()) != sorted(files):
                    raise ValueError("Archive inventory does not match Input_archive.json.")
                for name in missing:
                    if z.getinfo(name).file_size != files[name]["size"]:
                        raise ValueError(f"Unexpected input size: {name}")
                    tmp = Path(work) / "input.tmp"
                    with z.open(name) as src, tmp.open("xb") as dst:
                        shutil.copyfileobj(src, dst, CHUNK)
                    if digest(tmp) != files[name]["sha256"]:
                        raise ValueError(f"Input checksum failed: {name}")
                    path = ROOT / name
                    path.parent.mkdir(parents=True, exist_ok=True)
                    if path.exists() or path.is_symlink():
                        raise FileExistsError(path)
                    tmp.replace(path)
        print(f"Restored and verified {len(missing)} files.")
    if verify:
        print(f"All {len(files)} study input checksums match.")


# 3. We accept a local copy of the archive for offline runs.
if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--archive", default=os.environ.get("PHASED_INPUT_ARCHIVE"), help="Path to PHASED_inputs.zip")
    parser.add_argument("--verify", action="store_true", help="Check existing files against the study manifest")
    args = parser.parse_args()
    prepare(args.archive, args.verify)
