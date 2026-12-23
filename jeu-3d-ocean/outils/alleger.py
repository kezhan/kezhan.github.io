"""Allège les modèles GLB de « La grande plongée » sans rien changer à l'image (Python seul, pas de Blender).

Blender écrit tout en nombres à virgule de 32 bits. Ici on range plus serré ce qui n'a pas besoin de tant :
  - les normales en octets signés (extension KHR_mesh_quantization, lue d'office par three.js) ;
  - les couleurs par sommet en entiers de 16 bits ;
  - les poids des os en octets (leur somme fait toujours 255).
Les positions, les triangles, les os et les animations ne sont pas touchés. Le fichier perd environ un tiers de son poids.

    python3 outils/alleger.py                 # réécrit sur place ../modeles/*.glb (ne fait rien si c'est déjà fait)
    python3 outils/alleger.py a.glb b.glb     # seulement ces fichiers

À relancer après outils/modeles.py (qui refabrique les modèles dans Blender).
"""
import glob
import json
import os
import struct
import sys

TAILLE = {5120: 1, 5121: 1, 5122: 2, 5123: 2, 5125: 4, 5126: 4}
LETTRE = {5120: 'b', 5121: 'B', 5122: 'h', 5123: 'H', 5125: 'I', 5126: 'f'}
NOMBRE = {'SCALAR': 1, 'VEC2': 2, 'VEC3': 3, 'VEC4': 4, 'MAT4': 16}


def lire(chemin):
    d = open(chemin, 'rb').read()
    assert d[:4] == b'glTF', chemin + " n'est pas un GLB"
    n = struct.unpack('<I', d[12:16])[0]
    j = json.loads(d[20:20 + n])
    debut = 20 + n
    m = struct.unpack('<I', d[debut:debut + 4])[0]
    return j, d[debut + 8:debut + 8 + m]


def valeurs(j, bin_, i):
    """Les éléments d'un accesseur, en liste de tuples."""
    a = j['accessors'][i]
    v = j['bufferViews'][a['bufferView']]
    n, t = NOMBRE[a['type']], a['componentType']
    pas = v.get('byteStride') or n * TAILLE[t]
    base = v.get('byteOffset', 0) + a.get('byteOffset', 0)
    f = '<' + str(n) + LETTRE[t]
    return [struct.unpack_from(f, bin_, base + k * pas) for k in range(a['count'])]


def poids_en_octets(p):
    """Quatre poids dont la somme vaut 1 -> quatre octets dont la somme vaut 255 (les restes vont aux plus gros)."""
    s = sum(p) or 1.0
    exact = [x / s * 255 for x in p]
    bas = [int(x) for x in exact]
    for k in sorted(range(4), key=lambda k: exact[k] - bas[k], reverse=True)[:255 - sum(bas)]:
        bas[k] += 1
    return tuple(bas)


def alleger(chemin):
    j, bin_ = lire(chemin)
    avant = os.path.getsize(chemin)
    roles = {}
    for m in j.get('meshes', []):
        for p in m['primitives']:
            assert 'targets' not in p, 'formes clés non prévues'
            for nom, i in p['attributes'].items():
                roles[i] = nom
    if any(nom == 'NORMAL' and j['accessors'][i]['componentType'] != 5126 for i, nom in roles.items()):
        return avant, avant   # déjà allégé
    vues, morceaux, fin = [], [], 0
    for i, a in enumerate(j['accessors']):
        vieux = j['bufferViews'][a['bufferView']]
        vals, role = valeurs(j, bin_, i), roles.get(i)
        vue = {'buffer': 0}
        if 'target' in vieux:
            vue['target'] = vieux['target']
        if role == 'NORMAL' and a['componentType'] == 5126:
            brut = b''.join(struct.pack('<3bx', *[max(-127, min(127, round(c * 127))) for c in v]) for v in vals)
            a.update(componentType=5120, normalized=True); vue['byteStride'] = 4
            a.pop('min', None); a.pop('max', None)
        elif role == 'COLOR_0' and a['componentType'] == 5126:
            n = NOMBRE[a['type']]
            brut = b''.join(struct.pack('<%dH' % n, *[max(0, min(65535, round(c * 65535))) for c in v]) + b'\0' * (8 - 2 * n) for v in vals)
            a.update(componentType=5123, normalized=True)
            if n != 4:
                vue['byteStride'] = 8
            a.pop('min', None); a.pop('max', None)
        elif role == 'WEIGHTS_0' and a['componentType'] == 5126:
            brut = b''.join(struct.pack('<4B', *poids_en_octets(v)) for v in vals)
            a.update(componentType=5121, normalized=True)
            a.pop('min', None); a.pop('max', None)
        else:
            n, t = NOMBRE[a['type']], a['componentType']
            brut = b''.join(struct.pack('<' + str(n) + LETTRE[t], *v) for v in vals)
            if role and (n * TAILLE[t]) % 4:
                raise SystemExit(chemin + ' : attribut ' + role + ' mal aligné')
        a.pop('byteOffset', None)
        fin += (-fin) % 4
        vue['byteOffset'], vue['byteLength'] = fin, len(brut)
        morceaux.append((fin, brut)); fin += len(brut)
        a['bufferView'] = len(vues); vues.append(vue)
    assert not j.get('images') and not j.get('textures'), 'textures non prévues'
    donnees = bytearray(fin + (-fin) % 4)
    for o, brut in morceaux:
        donnees[o:o + len(brut)] = brut
    j['bufferViews'] = vues
    j['buffers'] = [{'byteLength': len(donnees)}]
    for cle in ('extensionsUsed', 'extensionsRequired'):
        j[cle] = sorted(set(j.get(cle, []) + ['KHR_mesh_quantization']))
    texte = json.dumps(j, separators=(',', ':'), ensure_ascii=False).encode('utf-8')
    texte += b' ' * ((-len(texte)) % 4)
    total = 12 + 8 + len(texte) + 8 + len(donnees)
    with open(chemin, 'wb') as f:
        f.write(struct.pack('<4sII', b'glTF', 2, total))
        f.write(struct.pack('<I4s', len(texte), b'JSON')); f.write(texte)
        f.write(struct.pack('<I4s', len(donnees), b'BIN\0')); f.write(donnees)
    return avant, total


if __name__ == '__main__':
    ici = os.path.dirname(os.path.abspath(__file__))
    fichiers = sys.argv[1:] or sorted(glob.glob(os.path.join(ici, '..', 'modeles', '*.glb')))
    A = B = 0
    for f in fichiers:
        a, b = alleger(f)
        A += a; B += b
        print('%-16s %7d -> %7d octets%s' % (os.path.basename(f), a, b, '   (déjà allégé)' if a == b else ''))
    print('%-16s %7d -> %7d octets' % ('total', A, B))
