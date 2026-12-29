import sys,json,zipfile,io,re
import sys, io, os, re, json, zipfile, tempfile, urllib.request
from lxml import etree
from pyproj import Transformer
from shapely.geometry import Polygon

HOTE, DOSSIER = 'https://s3.eu-central-1.amazonaws.com/download.data.public.lu/', 'resources/base-de-donnees-nationale-des-batiments-3d-2023/'
B, G, A = '{http://www.opengis.net/citygml/building/2.0}', '{http://www.opengis.net/gml}', '{http://www.opengis.net/citygml/appearance/2.0}'


class Distant(io.RawIOBase):
    """A file on a server, read by pieces: the archive of a town weighs up to 1 GB, we need a few MB of it."""
    def __init__(self, u): self.u, self.p = u, 0; self.n = int(urllib.request.urlopen(urllib.request.Request(u, method='HEAD'), timeout=60).headers['Content-Length'])
    def readable(self): return True
    def seekable(self): return True
    def tell(self): return self.p
    def seek(self, o, w=0): self.p = o + (0, self.p, self.n)[w]; return self.p
    def readinto(self, b):
        if self.p >= self.n: return 0
        d = urllib.request.urlopen(urllib.request.Request(self.u, headers={'Range': f'bytes={self.p}-{min(self.p + len(b), self.n) - 1}'}), timeout=120).read(); b[:len(d)] = d; self.p += len(d); return len(d)



from lxml import etree; from pyproj import Transformer
R=json.load(open('lux.json')); cle=DOSSIER+'20260325-131430/act2023v2-bati3d-luxembourg.zip'
Z=zipfile.ZipFile(io.BufferedReader(Distant(HOTE+cle),16<<20)); I=[i for i in Z.infolist() if i.filename.endswith('.gml')]; print([(i.filename,i.file_size,i.compress_size) for i in I],flush=True)
E0,N0=Transformer.from_crs(4326,2169,always_xy=True).transform(*R['centre']); X=max(abs(c[0]) for c in [[-640,0],[640,0]]); out=[];n=0
def ann(e): v=[float(c) for c in e.text.split()]; return [[round(v[i+1]-E0,2),round(v[i+2],2),round(N0-v[i],2)] for i in range(0,len(v)-3,3)]
for i in I:
  with Z.open(i) as f:
    for _,e in etree.iterparse(f,tag=[B+'Building','{http://www.opengis.net/citygml/appearance/2.0}ParameterizedTexture'],huge_tree=True):
        if e.tag==B+'Building':
            n+=1; p=e.find('.//'+G+'posList')
            if p is not None:
                q=ann(p)[0]
                if abs(q[0])<760 and abs(q[2])<580:
                    F=[]
                    for k in ('RoofSurface','WallSurface','GroundSurface'):
                        for s in e.iter(B+k):
                            for p in s.iter(G+'Polygon'): F.append([k[0],ann(p.find(G+'exterior/'+G+'LinearRing/'+G+'posList')),[ann(h) for h in p.findall(G+'interior/'+G+'LinearRing/'+G+'posList')]])
                    out.append(F)
            if n%4000==0: print(n,len(out),flush=True)
        e.clear()
        while e.getprevious() is not None: del e.getparent()[0]
json.dump(out,open('lux3d.json','w'),separators=(',',':')); print('fini',n,len(out),sum(len(F) for F in out))
