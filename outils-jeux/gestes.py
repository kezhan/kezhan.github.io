"""python3 -I outils-jeux/gestes.py DOSSIER_KAYKIT_ANIMATIONS SORTIE.glb Geste… : ne garde que les gestes utiles des bibliothèques KayKit (Kay Lousberg, CC0), dans un seul petit fichier."""
import sys, json, struct, glob
def lire(f): b = open(f, 'rb').read(); n = struct.unpack('<I', b[12:16])[0]; return json.loads(b[20:20 + n]), b[28 + n:]
o, B, noms = None, b'', {}
for f in sorted(glob.glob(sys.argv[1] + '/rig-medium-*.glb')):
    j, b = lire(f)
    if o is None: o = {'asset': {'version': '2.0', 'generator': 'gestes.py, KayKit CC0'}, 'scene': j.get('scene', 0), 'scenes': j['scenes'], 'nodes': [{k: v for k, v in n.items() if k not in ('mesh', 'skin')} for n in j['nodes']], 'accessors': [], 'bufferViews': [], 'animations': []}; noms = {n['name']: i for i, n in enumerate(j['nodes'])}
    for a in j['animations']:
        if a['name'] not in sys.argv[3:]: continue
        vu = {}
        def copie(i):
            global B
            if i in vu: return vu[i]
            c = dict(j['accessors'][i]); v = j['bufferViews'][c['bufferView']]; t = {5126: 4, 5123: 2, 5122: 2, 5121: 1, 5120: 1}[c['componentType']] * {'SCALAR': 1, 'VEC3': 3, 'VEC4': 4}[c['type']]; assert not v.get('byteStride') or v['byteStride'] == t
            d = v.get('byteOffset', 0) + c.get('byteOffset', 0); c.pop('byteOffset', 0); B += b'\0' * (-len(B) % 4); o['bufferViews'].append({'buffer': 0, 'byteOffset': len(B), 'byteLength': t * c['count']}); B += b[d:d + t * c['count']]; c['bufferView'] = len(o['bufferViews']) - 1; o['accessors'].append(c); vu[i] = len(o['accessors']) - 1; return vu[i]
        o['animations'].append({'name': a['name'], 'samplers': [dict(s, input=copie(s['input']), output=copie(s['output'])) for s in a['samplers']], 'channels': [{'sampler': c['sampler'], 'target': {'node': noms[j['nodes'][c['target']['node']]['name']], 'path': c['target']['path']}} for c in a['channels']]})
B += b'\0' * (-len(B) % 4); o['buffers'] = [{'byteLength': len(B)}]; J = json.dumps(o, separators=(',', ':')).encode(); J += b' ' * (-len(J) % 4)
open(sys.argv[2], 'wb').write(struct.pack('<4sII', b'glTF', 2, 28 + len(J) + len(B)) + struct.pack('<I4s', len(J), b'JSON') + J + struct.pack('<I4s', len(B), b'BIN\0') + B); print([a['name'] for a in o['animations']], 28 + len(J) + len(B))
