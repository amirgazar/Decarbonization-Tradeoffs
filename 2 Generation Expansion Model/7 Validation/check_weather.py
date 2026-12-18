"""1. We check the archived weather fixture and sample later streams through simulation 1000."""
import calendar, csv, hashlib, subprocess, sys, tempfile
from pathlib import Path
root=Path(__file__).resolve().parent
sys.path.insert(0,str(root/'../5 Dispatch Curve'))
from streams import chunks
with (root/'../5 Dispatch Curve/streams.csv').open() as f:
    streams=list(csv.DictReader(f))
with tempfile.TemporaryDirectory() as tmp:
    d=Path(tmp)
    with (d/'expected.csv').open('w',newline='') as f:
        out=csv.writer(f)
        out.writerow(['Simulation','Year','WeatherYear','AcceptedHour','IndexValue','Hours'])
        for sim in [*range(1,11), 11, 500, 999, 1000]:
            raw=b''.join(chunks(sim))
            assert len(raw)==28_260_096 and hashlib.sha256(raw).hexdigest()==streams[sim-1]['SHA256']
            candidates=raw[::124]
            (d/('%d.bin'%sim)).write_bytes(candidates)
            start=0
            for y in range(2025,2051):
                leap=calendar.isleap(y)
                pool=[s for s in range(2000,2024) if calendar.isleap(s)==leap]
                options=pool*(99//len(pool))
                hours=8784 if leap else 8760
                i,v=next((i,v) for i,v in enumerate(candidates[start:start+hours],1) if v<=len(options))
                out.writerow([sim,y,options[v-1],i,v,hours])
                start+=hours
            assert start==len(candidates)
    subprocess.run(['Rscript','--vanilla','check_weather.R',tmp],check=True,cwd=root)
