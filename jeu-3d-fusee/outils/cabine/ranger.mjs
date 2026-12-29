// Range triangles et sommets pour la carte graphique et pour la compression (cabine.py l'appelle). MESHOPT : le dossier de meshoptimizer.
import fs from 'fs'; import path from 'path';
const { MeshoptEncoder: E } = await import('file://' + path.resolve(process.env.MESHOPT, 'index.js')); await E.ready;
const b = fs.readFileSync(process.argv[2]), i = new Uint32Array(b.buffer.slice(b.byteOffset, b.byteOffset + b.length)), [ordre] = E.reorderMesh(i, true, true);
fs.writeFileSync(process.argv[4], Buffer.concat([Buffer.from(i.buffer), Buffer.from(ordre.buffer)]));
