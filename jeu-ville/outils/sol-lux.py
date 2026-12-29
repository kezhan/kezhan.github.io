import os,json; os.environ.update(GDAL_DISABLE_READDIR_ON_OPEN='EMPTY_DIR',VSI_CACHE='TRUE',GDAL_NUM_THREADS='4',GDAL_HTTP_MULTIPLEX='YES')
import numpy as np,rasterio; from rasterio.windows import from_bounds; from pyproj import Transformer
from concurrent.futures import ThreadPoolExecutor
E,N=Transformer.from_crs(4326,2169,always_xy=True).transform(*json.load(open('lux.json'))['centre'])
u='/vsicurl/https://s3.eu-central-1.amazonaws.com/download.data.public.lu/resources/lidar-2019-modele-numerique-du-terrain/20200310-102030/MNT_ACT2019_50cm_flotage_20m_forest_10m_sites.tif'
with rasterio.open(u) as d: print(d.shape,d.block_shapes[0],d.overviews(1),d.nodata,flush=True)
W,H=700,520
def bande(k):
    a=-H+k*2*H/8; b=a+2*H/8
    with rasterio.open(u) as d: return d.read(1,window=from_bounds(E-W,N-b,E+W,N-a,d.transform),out_shape=(int((b-a)/2),W))
with ThreadPoolExecutor(8) as t: A=np.vstack(list(t.map(bande,range(8))))
np.save('lux-mnt.npy',A); print(A.shape,A.min(),A.max())
