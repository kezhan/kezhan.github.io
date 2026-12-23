#!/usr/bin/env python3
"""Allège les modèles du musée, sans Blender : réécrit modeles/*.glb avec des nombres plus courts.

    python3 outils/alleger.py                 # tous les modèles de ../modeles (ne touche pas un fichier déjà allégé)
    python3 outils/alleger.py chemin/x.glb    # un seul

Ce que ça change (extension glTF KHR_mesh_quantization, lue telle quelle par le GLTFLoader de lib/) :
  positions   3 x 32 bits flottants -> 3 x 16 bits entiers normalisés (pas : la taille de la pièce / 65 534, < 1 mm sauf
              pour le paysage) ; le centre et la demi-taille de chaque pièce sont rangés dans `extras.q` de la
              primitive, et jeu.js (fonction `deplie`) remet des mètres au chargement
  normales    3 x 32 bits -> 3 x 8 bits normalisés
  couleurs    4 x 16 bits -> 4 x 8 bits normalisés
  poids d'os  4 x 32 bits -> 4 x 8 bits normalisés (somme exacte 255)
  place dans l'image de peau  2 x 32 bits -> 2 x 16 bits normalisés ; l'image elle-même (JPEG) n'est pas touchée
Les index, les articulations et les animations ne changent pas. À relancer après outils/dinos.py ou outils/decor.py.
"""
import json, struct, sys, glob, os
import numpy as np

CT = {5120: np.int8, 5121: np.uint8, 5122: np.int16, 5123: np.uint16, 5125: np.uint32, 5126: np.float32}
NB = {'SCALAR': 1, 'VEC2': 2, 'VEC3': 3, 'VEC4': 4, 'MAT4': 16}


def lis(chemin):
    d = open(chemin, 'rb').read()
    assert d[:4] == b'glTF'
    lj = struct.unpack('<I', d[12:16])[0]
    j = json.loads(d[20:20 + lj])
    lb = struct.unpack('<I', d[20 + lj:24 + lj])[0]
    return j, d[28 + lj:28 + lj + lb]


def donnees(j, bin_, i):
    a = j['accessors'][i]; v = j['bufferViews'][a['bufferView']]
    t = np.dtype(CT[a['componentType']]); n = NB[a['type']]
    debut = v.get('byteOffset', 0) + a.get('byteOffset', 0); pas = v.get('byteStride', 0) or t.itemsize * n
    brut = np.frombuffer(bin_, np.uint8, offset=debut, count=(a['count'] - 1) * pas + t.itemsize * n)
    if pas == t.itemsize * n:
        x = brut.view(t).reshape(a['count'], n)
    else:
        x = np.stack([brut[k * pas:k * pas + t.itemsize * n].view(t) for k in range(a['count'])])
    x = x.astype(np.float64) if a.get('normalized') or t == np.float32 else x.copy()
    if a.get('normalized'):
        x = x / {5121: 255., 5123: 65535., 5120: 127., 5122: 32767.}[a['componentType']]
    return x


def allege(chemin):
    j, bin_ = lis(chemin)
    if 'KHR_mesh_quantization' in j.get('extensionsUsed', []):
        print('  déjà allégé :', os.path.basename(chemin)); return
    avant = os.path.getsize(chemin)
    role = {}
    for m in j['meshes']:
        for p in m['primitives']:
            for k, i in p['attributes'].items():
                assert role.get(i, k) == k; role[i] = k
            if 'indices' in p: role[p['indices']] = 'INDEX'
            pos = donnees(j, bin_, p['attributes']['POSITION'])
            lo, hi = pos.min(0), pos.max(0)
            c, h = (lo + hi) / 2, np.maximum((hi - lo) / 2, 1e-6)
            p['extras'] = dict(p.get('extras', {}), q=[round(float(x), 6) for x in list(c) + list(h)])
            role[('q', p['attributes']['POSITION'])] = (c, h)
    vues, morceaux, taille = [], [], 0

    def range_(octets, cible=None, pas=None):
        nonlocal taille
        while taille % 4: morceaux.append(b'\0'); taille += 1
        v = {'buffer': 0, 'byteOffset': taille, 'byteLength': len(octets)}
        if cible: v['target'] = cible
        if pas: v['byteStride'] = pas
        vues.append(v); morceaux.append(octets); taille += len(octets)
        return len(vues) - 1

    for i, a in enumerate(j['accessors']):
        r = role.get(i); x = donnees(j, bin_, i)
        a.pop('byteOffset', None)
        if r == 'POSITION':
            c, h = role[('q', i)]
            q = np.clip(np.round((x - c) / h * 32767), -32767, 32767).astype(np.int16)
            b = np.zeros((len(q), 4), np.int16); b[:, :3] = q
            a.update(componentType=5122, normalized=True, bufferView=range_(b.tobytes(), 34962, 8),
                     min=[int(v) for v in q.min(0)], max=[int(v) for v in q.max(0)])
        elif r == 'NORMAL':
            n = x / np.maximum(np.linalg.norm(x, axis=1, keepdims=True), 1e-9)
            b = np.zeros((len(n), 4), np.int8); b[:, :3] = np.round(n * 127)
            a.update(componentType=5120, normalized=True, bufferView=range_(b.tobytes(), 34962, 4)); a.pop('min', None); a.pop('max', None)
        elif r == 'COLOR_0':
            if x.shape[1] == 3: x = np.hstack([x, np.ones((len(x), 1))])
            a.update(componentType=5121, normalized=True, type='VEC4', bufferView=range_(np.round(np.clip(x, 0, 1) * 255).astype(np.uint8).tobytes(), 34962))
        elif r == 'WEIGHTS_0':
            w = x / np.maximum(x.sum(1, keepdims=True), 1e-9)
            q = np.floor(w * 255).astype(np.int32)
            for k in range(len(q)):                       # la somme doit faire exactement 255
                reste = 255 - q[k].sum()
                ordre = np.argsort(-(w[k] * 255 - q[k]))
                for t in range(reste): q[k, ordre[t % 4]] += 1
            a.update(componentType=5121, normalized=True, bufferView=range_(q.astype(np.uint8).tobytes(), 34962))
        elif r == 'TEXCOORD_0' and x.min() >= 0 and x.max() <= 1:
            a.update(componentType=5123, normalized=True, bufferView=range_(np.round(x * 65535).astype(np.uint16).tobytes(), 34962)); a.pop('min', None); a.pop('max', None)
        else:
            t = CT[a['componentType']]
            a['bufferView'] = range_(x.astype(t).tobytes(), 34963 if r == 'INDEX' else 34962 if r else None)
    for im in j.get('images', []):                    # les images de peau (JPEG) sont recopiées telles quelles
        if 'bufferView' in im:
            v = j['bufferViews'][im['bufferView']]
            im['bufferView'] = range_(bytes(bin_[v.get('byteOffset', 0):v.get('byteOffset', 0) + v['byteLength']]))
    j['bufferViews'] = vues
    while taille % 4: morceaux.append(b'\0'); taille += 1
    j['buffers'] = [{'byteLength': taille}]
    for cle in ('extensionsUsed', 'extensionsRequired'):
        j[cle] = sorted(set(j.get(cle, []) + ['KHR_mesh_quantization']))
    js = json.dumps(j, separators=(',', ':'), ensure_ascii=False).encode()
    js += b' ' * (-len(js) % 4)
    corps = b''.join(morceaux)
    with open(chemin, 'wb') as f:
        f.write(b'glTF' + struct.pack('<II', 2, 12 + 8 + len(js) + 8 + len(corps)))
        f.write(struct.pack('<I', len(js)) + b'JSON' + js)
        f.write(struct.pack('<I', len(corps)) + b'BIN\0' + corps)
    print('  %-18s %7d -> %7d octets (%d %%)' % (os.path.basename(chemin), avant, os.path.getsize(chemin), round(100 * os.path.getsize(chemin) / avant)))


if __name__ == '__main__':
    ici = os.path.dirname(os.path.abspath(__file__))
    for f in (sys.argv[1:] or sorted(glob.glob(os.path.join(ici, '..', 'modeles', '*.glb')))):
        allege(f)
