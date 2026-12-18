"""1. We extract the selected units from the project's 2013-2023 EPA CAMPD annual Parquet files."""
import csv, hashlib, sys, datetime, os
from pathlib import Path
from concurrent.futures import ProcessPoolExecutor
from tempfile import TemporaryDirectory
HERE = Path(__file__).resolve().parent
BASE = HERE.parents[4]/"4 External Data"/"U.S. EPA CAMPD"
UNITS = {"CT":{"56189_4","56189_5","56189_7"},
         "VT":{"3734_A","3734_B","3754_CT1","3754_CT2","51026_1"},
         "CA":{"54238_BIOMS1"}}
COLS = ["Facility.ID","Unit.ID","Date","Hour","Gross.Load..MW.","Operating.Time","Heat.Input..mmBtu."]
def target_rows(path, wanted):
    plants = set(int(x.split("_")[0]) for x in wanted)
    try:
        import pyarrow.parquet as pq
    except ImportError:
        import campd_reader as local
        for f,meta in local._groups(path):
            ids=local.col(f,meta[COLS[0]])
            pos=[i for i,x in enumerate(ids) if x in plants]
            if not pos:continue
            names=local.col(f,meta[COLS[1]])
            idx=[k for k in pos if f"{ids[k]}_{names[k]}" in wanted]
            if not idx:continue
            output=[[f"{ids[k]}_{names[k]}" for k in idx]]
            for col in COLS[2:]:
                a=local.col(f,meta[col])
                output.append([a[k] for k in idx])
            yield from zip(*output)
        return
    data=pq.read_table(path,columns=COLS,filters=[("Facility.ID","in",list(plants))])
    for fid,uid,*fields in zip(*(data[k].to_pylist() for k in COLS)):
        name=f"{fid}_{uid}"
        if name in wanted:yield [name]+fields
def extract(job):
    st, yr, folder=job
    path=BASE/st/"Yearly"/f"Hourly_Emissions_{st}_{yr}.parquet"
    out=folder/f"{st}_{yr}.csv"
    seen=set()
    with out.open("w",newline="") as f:
        rows=csv.writer(f,lineterminator="\n")
        for unit,stamp,hour,mw,op,hi in target_rows(path,UNITS[st]):
            day=datetime.date.fromisoformat(stamp)
            if day.year!=yr or not 0<=hour<24 or (unit,day,hour) in seen:
                raise ValueError((unit,day,hour))
            seen.add((unit,day,hour))
            rows.writerow([unit,stamp,hour+1,mw,op,hi])
    print(st,yr,len(seen),flush=True)
    return out,(path.name,hashlib.sha256(path.read_bytes()).hexdigest(),len(seen))
def main(dest):
    audit_path = dest.parent / "Source_checksums.csv"
    if dest.exists() or audit_path.exists():
        raise FileExistsError("Use a new folder for the extracted data and rebuild outputs")
    with TemporaryDirectory() as tmp:
        jobs=[(st,yr,Path(tmp)) for yr in range(2013,2024) for st in UNITS]
        with ProcessPoolExecutor(max_workers=min(3,os.cpu_count() or 1)) as pool:
            parts=list(pool.map(extract,jobs))
        with dest.open("xb") as out, audit_path.open("x",newline="") as audit:
            rows=csv.writer(audit,lineterminator="\n")
            rows.writerow(["File","SHA256","Selected_hours"])
            out.write(b"Source_ID,Date,Hour,Gross_MW,Op_hours,Heat_MMBtu\n")
            for p,record in parts:
                out.write(p.read_bytes())
                rows.writerow(record)
if __name__=="__main__":main(Path(sys.argv[1]))
