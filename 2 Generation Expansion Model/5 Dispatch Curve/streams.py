"""We generate one reproducible SHAKE256 stream per simulation and share it across pathways."""
import hashlib
N = 227904 * 124
# We retain the original stream prefix byte for byte to reproduce the published draws.
DOMAIN = bytes.fromhex('5048415345442d52322f76332f66726573682f736565642d32303236313231342f76312f')
# 1. We accept bytes 0 through 197 so each percentile from 1 to 99 has two equally likely values.
TRANSLATE = bytes(1 + x % 99 for x in range(256))
REJECT = bytes(range(198,256))
def seed(s):
    if type(s) is not int or not 1 <= s <= 1000:
        raise ValueError('Simulation ID must be in 1..1000')
    return DOMAIN + ('%04d' % s).encode('ascii')

# 2. We use a separate counter for each block to avoid cycling through earlier draws.
def chunks(s, n=N):
    key = seed(s)
    i=0
    while n>0:
        raw=hashlib.shake_256(key+b'/'+i.to_bytes(8,'big')).digest(1048576)
        block=raw.translate(TRANSLATE,REJECT)[:n]
        yield block
        n-=len(block)
        i+=1
def signature(s):
    h=hashlib.sha256()
    for b in chunks(s):h.update(b)
    return h.hexdigest()

def finish(out):
    """We verify the paired annual results before marking a full run complete."""
    import csv, json, calendar, struct
    from pathlib import Path
    root = Path(__file__).resolve().parent
    cfg = json.loads((root/"run.json").read_text())
    cfg.update(first=1, last=1000)
    paths = ("A","B1","B2","B3","C1","C2","C3","D")
    pairs = [(str(i),p) for i in range(1,1001) for p in paths]
    def read(path):
        with path.open(newline="") as f:
            yield from csv.DictReader(f)
    def write(name, fields, rows):
        with (out/name).open("x",newline="") as f:
            w = csv.writer(f)
            w.writerow(fields)
            w.writerows(rows)
    streams = {r["Simulation"]:r["SHA256"] for r in read(root/"streams.csv")}
    actual = [(r["Simulation"],r["Pathway"],r["Stream"]) for r in read(out/"paired_streams.csv")]
    if actual != [(s,p,streams[s]) for s,p in pairs]:
        raise ValueError("Incomplete or unpaired dispatch")
    weather = {}
    rows = read(out/"Yearly_Results.csv")
    for s,p in pairs:
        years = []
        for y in range(2025,2051):
            row = next(rows)
            if (row["Simulation"],row["Pathway"],int(row["Year"])) != (s,p,y):
                raise ValueError("Unexpected annual dispatch order")
            years.append(row["WeatherYear"])
        digest = hashlib.sha256(b"".join(struct.pack("<h",int(y)) * (8784 if calendar.isleap(int(y)) else 8760) for y in years)).hexdigest()
        if weather.setdefault(s,digest) != digest:
            raise ValueError("Inconsistent weather across pathways")
    if next(rows,None) is not None:
        raise ValueError("Extra annual dispatch rows")
    write("stream_map.csv",["Simulation","Seed","SHA256","Positions"],
          ((i,seed(i).decode(),streams[str(i)],N) for i in range(1,1001)))
    checks = {str(i):hashlib.sha256((out/f"draw_{i:04d}.csv").read_bytes()).hexdigest() for i in range(1,1001)}
    write("draw_audit.csv",["Simulation","Pathway","Stream","Weather","Index"],
          ((s,p,streams[s],weather[s],checks[s]) for s,p in pairs))
    for i in range(1,1001):
        (out/f"draw_{i:04d}.csv").unlink()
    write("task_map.csv",["Task","Simulation","Pathway"],((i,s,p) for i,(s,p) in enumerate(pairs)))
    write("worker_map.csv",["Worker","Simulation"],(("local",i) for i in range(1,1001)))
    (out/"run.json").write_text(json.dumps(cfg,indent=2)+"\n")
    (out/"SUMMARY_COMPLETE.txt").write_text("Local dispatch, 1000 paired simulations, 2025-2050.\n")
    with (out/"Final_checksums.txt").open("x") as manifest:
        for path in sorted(out.iterdir()):
            if path.name == "Final_checksums.txt": continue
            h = hashlib.sha256()
            with path.open("rb") as f:
                for block in iter(lambda:f.read(1048576),b""): h.update(block)
            print(h.hexdigest(),path.name,sep="  ",file=manifest)
