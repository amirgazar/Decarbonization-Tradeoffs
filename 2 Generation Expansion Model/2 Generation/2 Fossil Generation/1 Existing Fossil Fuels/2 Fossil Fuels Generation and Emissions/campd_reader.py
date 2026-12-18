"""1. We read the supplied flat CAMPD Parquet files when PyArrow is unavailable.
We restrict this reader to their Snappy V1 layout.
"""
from pathlib import Path
import struct,io
def uint(f,n):return int.from_bytes(f.read(n),'little')
def v(f):
 n=0
 for i in range(12):
  b=f.read(1)[0];n|=(b&127)<<(7*i)
  if b<128:return n
def z(f):
 x=v(f);return (x>>1)^-(x&1)
def read(f,t=12):
 if t in (1,2):return t==1
 if t==3:return uint(f,1)
 if t in (4,5,6):return z(f)
 if t==7:return f.read(8)
 if t==8:return f.read(v(f))
 if t in (9,10):
  b=f.read(1)[0];n=b>>4
  if n==15:n=v(f)
  return [read(f,b&15) for _ in range(n)]
 if t==12:
  d={};i=0
  while True:
   b=f.read(1)[0]
   if not b:return d
   i=i+(b>>4) if b>=16 else z(f)
   d[i]=read(f,b&15)
 raise Exception(t)
def snappy(d):
 f=io.BytesIO(d);l=v(f);out=bytearray()
 while len(out)<l:
  b=f.read(1)[0];t=b&3;n=b>>2
  if t==0:
   if n>=60:n=uint(f,n-59)
   out.extend(f.read(n+1));continue
  if t==1:n=4+(n&7);a=uint(f,1)+((b&224)<<3)
  else:a=uint(f,2 if t==2 else 4);n+=1
  assert 0<a<=len(out)
  start=len(out)-a
  if n<=a:out.extend(out[start:start+n])
  else:out.extend((out[start:]*(n//a+1))[:n])
 assert len(out)==l
 return io.BytesIO(out)
def rle(f,w,n):
 out=[];mask=(1<<w)-1
 while len(out)<n:
  h=v(f)
  if h&1:
   for j in range(h>>1):
    b=uint(f,w)
    for i in range(8):
     out.append(b&mask);b>>=w
  else:out.extend([uint(f,(w+7)//8)]*(h>>1))
 return out[:n]
def vals(f,t,n):
 if t==6:return [f.read(uint(f,4)).decode() for _ in range(n)]
 if t==0:return [bool(x >> j & 1) for x in f.read((n+7)//8) for j in range(8)][:n]
 fmt={1:'i',2:'q',5:'d',4:'f'}[t]
 return list(struct.unpack('<'+str(n)+fmt,f.read(n*struct.calcsize(fmt))))
def col(f,meta):
 assert meta[4] in (0,1)
 t=meta[1];f.seek(meta.get(11,meta[9]));out=[]
 while len(out)<meta[5]:
  h=read(f);raw=f.read(h[3]);p=snappy(raw) if meta[4]==1 else io.BytesIO(raw)
  if h[1]==2:D=vals(p,t,h[7][1]);continue
  assert h[1]==0
  n=h[5][1];e=h[5][2]
  defs=rle(io.BytesIO(p.read(uint(p,4))),1,n);m=sum(defs)
  if not m:out.extend([None]*n);continue
  if e==0:a=vals(p,t,m)
  else:
   assert e in (2,8)
   a=[D[i] for i in rle(p,uint(p,1),m)]
  it=iter(a);out.extend(next(it) if b else None for b in defs)
 assert len(out)==meta[5]
 return out
def _groups(path):
 d=Path(path).read_bytes();assert d[:4]==d[-4:]==b"PAR1";n=int.from_bytes(d[-8:-4],'little');f=io.BytesIO(d);f.seek(-n-8,2);m=read(f)
 for row in m[4]:
  cs={c[3][3][0].decode():c[3] for c in row[1]}
  yield f,cs
def columns(path):
 return list(next(_groups(path))[1])
def rows(path,columns=('Facility.ID','Unit.ID','Gross.Load..MW.','Operating.Time','Heat.Input..mmBtu.')):
 for f,cs in _groups(path):
  yield from zip(*(col(f,cs[k]) for k in columns))
