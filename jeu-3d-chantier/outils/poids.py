"""Où passent les octets ? python3 outils/poids.py : poids de chaque modèle, pièce par pièce."""
import glob, json, os, struct
for f in sorted(glob.glob(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'modeles', '*.glb'))):
    b = open(f, 'rb').read(); n = struct.unpack_from('<I', b, 12)[0]; j = json.loads(b[20:20 + n]); print(os.path.basename(f), len(b) // 1024, 'ko, json', n // 1024)
    L = []
    for m in j['meshes']:
        p = m['primitives'][0]; v = j['accessors'][p['attributes']['POSITION']]['count']; i = j['accessors'][p['indices']]['count']; L.append(((v * 16 + i * 2) / 1024, m['name'], v, i // 3))
    for k, nom, v, t in sorted(L, reverse=True)[:22]: print('   %6.1f ko %-14s %6d sommets %6d triangles' % (k, nom, v, t))
