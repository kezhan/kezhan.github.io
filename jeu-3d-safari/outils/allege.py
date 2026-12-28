# Allège les fichiers .glb sortis de Blender, sans rien changer à l'image : les couleurs et les poids de peau passent de
# nombres à virgule (4 octets) à des octets, les normales aussi (extension KHR_mesh_quantization, que three.js sait lire).
#   python3 outils/allege.py            -> tous les fichiers de ../modeles
import sys, os, json, struct, glob
import numpy as np

ICI = os.path.dirname(os.path.abspath(__file__))
TYPES = {5120: np.int8, 5121: np.uint8, 5122: np.int16, 5123: np.uint16, 5125: np.uint32, 5126: np.float32}
NB = {'SCALAR': 1, 'VEC2': 2, 'VEC3': 3, 'VEC4': 4, 'MAT4': 16}


def allege(f):
    d = open(f, 'rb').read()
    lj = struct.unpack_from('<I', d, 12)[0]
    J = json.loads(d[20:20 + lj]); B = d[20 + lj + 8:]
    def lit(i):
        a = J['accessors'][i]; v = J['bufferViews'][a['bufferView']]
        t = np.dtype(TYPES[a['componentType']]); n = NB[a['type']]
        o = v.get('byteOffset', 0) + a.get('byteOffset', 0)
        pas = v.get('byteStride', t.itemsize * n)
        brut = np.frombuffer(B, np.uint8, pas * (a['count'] - 1) + t.itemsize * n, o)
        if pas != t.itemsize * n:
            brut = np.stack([brut[k * pas:k * pas + t.itemsize * n] for k in range(a['count'])]).ravel()
        x = np.frombuffer(brut.tobytes(), t).reshape(a['count'], n).astype(np.float64)
        if a.get('normalized'): x = x / np.iinfo(t).max
        return x
    role = {}
    for m in J['meshes']:
        for p in m['primitives']:
            for k, i in p['attributes'].items(): role[i] = k
    vues, morceaux, pos = [], [], 0
    for i, a in enumerate(J['accessors']):
        r = role.get(i); x = None; pas = None
        if r == 'COLOR_0':
            x = np.clip(np.round(lit(i) * 255), 0, 255).astype(np.uint8)
            if x.shape[1] < 4: x = np.hstack([x, np.full((len(x), 1), 255, np.uint8)])      # la quatrième valeur dit la matière (1 pelage, 0 truffe et ongles) : voir betes.js
            a.update(componentType=5121, normalized=True, type='VEC4')
        elif r == 'NORMAL':
            x = np.clip(np.round(lit(i) * 127), -127, 127).astype(np.int8); x = np.hstack([x, np.zeros((len(x), 1), np.int8)])
            a.update(componentType=5120, normalized=True); pas = 4
        elif r == 'WEIGHTS_0':
            w = lit(i); w = w / np.maximum(w.sum(1, keepdims=True), 1e-9)
            x = np.floor(w * 255).astype(np.int64)
            for k in range(len(x)):                       # la somme doit faire exactement 255
                x[k, int(np.argmax(w[k]))] += 255 - x[k].sum()
            x = x.astype(np.uint8); a.update(componentType=5121, normalized=True)
        elif r in ('POSITION', 'TEXCOORD_0') and a['componentType'] == 5126:      # toujours des nombres à virgule, mais arrondis (un huit-millième de l'animal) : ils se compressent bien mieux
            x = lit(i); pas_ = 2.0 ** np.ceil(np.log2(np.abs(x).max() / 8192)) if r == 'POSITION' else 1 / 256; x = (np.round(x / pas_) * pas_).astype(np.float32)
            if r == 'POSITION': garde = dict(min=[float(v) for v in x.min(0)], max=[float(v) for v in x.max(0)])
        if x is None:                                    # tel quel
            v = J['bufferViews'][a['bufferView']]
            t = np.dtype(TYPES[a['componentType']]); n = NB[a['type']]
            o = v.get('byteOffset', 0) + a.get('byteOffset', 0)
            brut = B[o:o + t.itemsize * n * a['count']]
            nv = {k: v[k] for k in ('target',) if k in v}
        else:
            brut = x.tobytes(); nv = {'target': 34962}
            if pas: nv['byteStride'] = pas
            a.pop('min', None); a.pop('max', None)
            if r == 'POSITION': a.update(garde)
        a.pop('byteOffset', None)
        nv.update(buffer=0, byteOffset=pos, byteLength=len(brut))
        a['bufferView'] = len(vues); vues.append(nv)
        brut += b'\0' * (-len(brut) % 4); morceaux.append(brut); pos += len(brut)
    J['bufferViews'] = vues
    J['buffers'] = [{'byteLength': pos}]
    for cle in ('extensionsUsed', 'extensionsRequired'):
        J[cle] = sorted(set(J.get(cle, [])) | {'KHR_mesh_quantization'})
    js = json.dumps(J, separators=(',', ':')).encode(); js += b' ' * (-len(js) % 4)
    bn = b''.join(morceaux)
    with open(f, 'wb') as s:
        s.write(struct.pack('<4sII', b'glTF', 2, 28 + len(js) + len(bn)))
        s.write(struct.pack('<I4s', len(js), b'JSON') + js)
        s.write(struct.pack('<I4s', len(bn), b'BIN\0') + bn)
    return len(d), 28 + len(js) + len(bn)


if __name__ == '__main__':
    fs = sys.argv[1:] or sorted(glob.glob(os.path.join(ICI, '..', 'modeles', '*.glb')))
    tot = 0
    for f in fs:
        if b'KHR_mesh_quantization' in open(f, 'rb').read(4000): tot += os.path.getsize(f); continue
        a, b = allege(f); tot += b
        print(f"{os.path.basename(f):18s} {a // 1024:5d} Ko -> {b // 1024:5d} Ko")
    print(f"total {tot // 1024} Ko")
