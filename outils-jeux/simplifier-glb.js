// Enlève des triangles qui ne se voient pas dans des modèles .glb déjà compacts (positions 16 bits, normales et couleurs 8 bits),
// en gardant contours, relief et couleurs. Outil d'atelier : les jeux n'en dépendent pas.
//   npm i meshoptimizer   (dans un dossier hors du dépôt)
//   MESHOPT=/chemin/node_modules/meshoptimizer node outils-jeux/simplifier-glb.js --erreur=0.002 --garde=0.35 joueurs/modeles/*.glb
// erreur : écart permis, en part de la taille de la pièce ; garde : part des triangles à garder au moins. --essai n'écrit rien.
'use strict';
var fs = require('fs'), path = require('path'), args = process.argv.slice(2), fichiers = args.filter(function (a) { return a.slice(0, 2) !== '--'; });
function option(n, d) { var a = args.filter(function (x) { return x.indexOf('--' + n + '=') === 0; })[0]; return a ? +a.slice(n.length + 3) : d; }
var ERREUR = option('erreur', 0.002), GARDE = option('garde', 0.35), POIDS_N = option('relief', 0.5), POIDS_C = option('couleur', 1);
var NB = { SCALAR: 1, VEC2: 2, VEC3: 3, VEC4: 4 }, TAB = { 5120: Int8Array, 5121: Uint8Array, 5122: Int16Array, 5123: Uint16Array, 5125: Uint32Array, 5126: Float32Array };

function lire(b) { var n = b.readUInt32LE(12), j = JSON.parse(b.toString('utf8', 20, 20 + n)), p = 20 + n; return { j: j, bin: b.subarray(p + 8, p + 8 + b.readUInt32LE(p)) }; }
function valeurs(g, i) {
  var a = g.j.accessors[i], v = g.j.bufferViews[a.bufferView], T = TAB[a.componentType], n = NB[a.type], pas = v.byteStride || n * T.BYTES_PER_ELEMENT, d = (v.byteOffset || 0) + (a.byteOffset || 0), r = new T(a.count * n);
  for (var k = 0; k < a.count; k++) { var o = g.bin.buffer.slice(g.bin.byteOffset + d + k * pas, g.bin.byteOffset + d + k * pas + n * T.BYTES_PER_ELEMENT); r.set(new T(o), k * n); }
  return r;
}
function simplifier(S, g) {
  var j = g.j, morceaux = [], place = 0, vues = [], neufs = [], avant = 0, apres = 0;
  function poser(t, type, compo, modele, cible) {
    var n = NB[type], o = t.BYTES_PER_ELEMENT * n, pas = cible === 34963 ? o : Math.ceil(o / 4) * 4, c = t.length / n, b = Buffer.alloc(Math.ceil(c * pas / 4) * 4), s = Buffer.from(t.buffer, t.byteOffset, t.byteLength);
    for (var k = 0; k < c; k++) s.copy(b, k * pas, k * o, (k + 1) * o);
    var v = { buffer: 0, byteOffset: place, byteLength: b.length, target: cible }; if (cible !== 34963) v.byteStride = pas; vues.push(v); morceaux.push(b); place += b.length;
    var a = { bufferView: vues.length - 1, componentType: compo, count: c, type: type }; if (modele.normalized) a.normalized = true;
    if (modele.min) { a.min = []; a.max = []; for (var q = 0; q < n; q++) { var lo = Infinity, hi = -Infinity; for (k = q; k < t.length; k += n) { if (t[k] < lo) lo = t[k]; if (t[k] > hi) hi = t[k]; } a.min.push(lo); a.max.push(hi); } }
    neufs.push(a); return neufs.length - 1;
  }
  j.meshes.forEach(function (m) {
    m.primitives.forEach(function (p) {
      if (p.targets || p.indices === undefined || (p.mode !== undefined && p.mode !== 4)) throw new Error('maillage non prévu');
      var A = p.attributes, noms = Object.keys(A), V = {}, idx = Uint32Array.from(valeurs(g, p.indices)), nb = j.accessors[A.POSITION].count, k, q; noms.forEach(function (n) { V[n] = valeurs(g, A[n]); });
      var pos = Float32Array.from(V.POSITION), at = new Float32Array(nb * 6), nn = V.NORMAL, cc = V.COLOR_0, nc = cc ? NB[j.accessors[A.COLOR_0].type] : 0;
      for (k = 0; k < nb; k++) for (q = 0; q < 3; q++) { at[k * 6 + q] = nn ? nn[k * 3 + q] / 127 : 0; at[k * 6 + 3 + q] = cc ? Math.pow(cc[k * nc + q] / 255, 1 / 2.2) : 0; }
      var but = Math.ceil(idx.length / 3 * GARDE) * 3, r = S.simplifyWithAttributes(idx, pos, 3, at, 6, [POIDS_N, POIDS_N, POIDS_N, POIDS_C, POIDS_C, POIDS_C], null, but, ERREUR)[0];
      if (r.length > idx.length * 0.95) r = idx; avant += idx.length / 3; apres += r.length / 3;
      var neuf = new Map(), ordre = [], out = new Uint32Array(r.length); for (k = 0; k < r.length; k++) { if (!neuf.has(r[k])) { neuf.set(r[k], ordre.length); ordre.push(r[k]); } out[k] = neuf.get(r[k]); }
      noms.forEach(function (n) { var a = j.accessors[A[n]], c = NB[a.type], t = new V[n].constructor(ordre.length * c); ordre.forEach(function (s, i) { for (var q = 0; q < c; q++) t[i * c + q] = V[n][s * c + q]; }); A[n] = poser(t, a.type, a.componentType, a, 34962); });
      p.indices = ordre.length < 65536 ? poser(Uint16Array.from(out), 'SCALAR', 5123, {}, 34963) : poser(out, 'SCALAR', 5125, {}, 34963);
    });
  });
  j.accessors = neufs; j.bufferViews = vues; j.buffers = [{ byteLength: place }];
  var t = Buffer.from(JSON.stringify(j)), J = Buffer.concat([t, Buffer.alloc((4 - t.length % 4) % 4, 32)]), e = Buffer.alloc(20), f = Buffer.alloc(8);
  e.write('glTF', 0, 'latin1'); e.writeUInt32LE(2, 4); e.writeUInt32LE(28 + J.length + place, 8); e.writeUInt32LE(J.length, 12); e.write('JSON', 16, 'latin1'); f.writeUInt32LE(place, 0); f.write('BIN\0', 4, 'latin1');
  return { b: Buffer.concat([e, J, f].concat(morceaux)), avant: avant, apres: apres };
}
(async function () {
  var S = (await import('file://' + path.resolve(process.env.MESHOPT || 'node_modules/meshoptimizer', 'index.js'))).MeshoptSimplifier; await S.ready;
  fichiers.forEach(function (f) {
    var b = fs.readFileSync(f), g = lire(b); if ((g.j.images || []).length || (g.j.animations || []).length || (g.j.skins || []).length) { console.log(f + ' : laissé tel quel (textures ou animations)'); return; }
    var r = simplifier(S, g); console.log(f + ' : ' + Math.round(b.length / 1024) + ' → ' + Math.round(r.b.length / 1024) + ' ko, ' + r.avant + ' → ' + r.apres + ' triangles'); if (args.indexOf('--essai') < 0 && r.b.length < b.length) fs.writeFileSync(f, r.b);
  });
})();
