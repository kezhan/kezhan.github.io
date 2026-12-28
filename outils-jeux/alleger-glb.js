// Allège des modèles .glb sans toucher à la forme : couleurs de sommets 16 bits → 8 bits, normales flottantes → 8 bits,
// index 32 bits → 16 bits quand ils y tiennent, nombres du JSON arrondis. Positions, textures, noms et arbre : inchangés.
//   node outils-jeux/alleger-glb.js jeu-3d-chateau/modeles/chateau.glb …            réécrit les fichiers qui y gagnent
//   node outils-jeux/alleger-glb.js --essai jeu-3d-*/modeles/*.glb                 dit seulement ce qu'on gagnerait
// Un fichier déjà allégé ne change plus. À refaire après chaque export de Blender, puis lancer partager-glb.js.
'use strict';
var fs = require('fs'), args = process.argv.slice(2), essai = args.indexOf('--essai') >= 0;
var OCTETS = { 5120: 1, 5121: 1, 5122: 2, 5123: 2, 5125: 4, 5126: 4 }, NB = { SCALAR: 1, VEC2: 2, VEC3: 3, VEC4: 4, MAT2: 4, MAT3: 9, MAT4: 16 };
var LIRE = { 5120: 'readInt8', 5121: 'readUInt8', 5122: 'readInt16LE', 5123: 'readUInt16LE', 5125: 'readUInt32LE', 5126: 'readFloatLE' };

function lire(b) {
  if (b.toString('latin1', 0, 4) !== 'glTF') throw new Error('pas un .glb');
  var n = b.readUInt32LE(12), j = JSON.parse(b.toString('utf8', 20, 20 + n)), p = 20 + n;
  return { j: j, bin: p < b.length ? b.subarray(p + 8, p + 8 + b.readUInt32LE(p)) : Buffer.alloc(0) };
}
function alleger(b) {
  var g = lire(b), j = g.j, usage = {}, vues = j.bufferViews || [], quantifie = false;
  if (j.buffers.length !== 1 || (j.extensionsRequired || []).some(function (x) { return !/KHR_mesh_quantization|KHR_texture_transform/.test(x); })) return null;
  function marque(i, k) { if (i !== undefined) usage[i] = usage[i] && usage[i] !== k ? 'autre' : k; }
  (j.meshes || []).forEach(function (m) {
    m.primitives.forEach(function (p) {
      Object.keys(p.attributes).forEach(function (k) { marque(p.attributes[k], k); }); marque(p.indices, 'INDEX');
      (p.targets || []).forEach(function (t) { Object.keys(t).forEach(function (k) { marque(t[k], 'autre'); }); });
    });
  });
  // chaque accesseur est recopié dans sa propre plage, au plus petit format qui ne change rien à l'œil
  var morceaux = [], place = 0, neuves = [];
  function poser(d, v) { var reste = (4 - place % 4) % 4; if (reste) { morceaux.push(Buffer.alloc(reste)); place += reste; } v.buffer = 0; v.byteOffset = place; v.byteLength = d.length; morceaux.push(d); place += d.length; neuves.push(v); return neuves.length - 1; }
  (j.accessors || []).forEach(function (a, i) {
    if (a.bufferView === undefined || a.sparse) { if (a.sparse) throw new Error('accesseur creux'); return; }
    var v = vues[a.bufferView], n = NB[a.type], o = OCTETS[a.componentType], pas = v.byteStride || n * o, d0 = (v.byteOffset || 0) + (a.byteOffset || 0), u = usage[i], vers = a.componentType, max = 0, c, k;
    function val(e, q) { return g.bin[LIRE[a.componentType]](d0 + e * pas + q * o); }
    if (u === 'COLOR_0' && a.componentType === 5123 && a.normalized) vers = 5121;
    if (u === 'NORMAL' && a.componentType === 5126) { vers = 5120; quantifie = true; }
    if (u === 'INDEX' && a.componentType === 5125) { for (c = 0; c < a.count; c++) max = Math.max(max, val(c, 0)); if (max < 65535) vers = 5123; }
    var oN = OCTETS[vers], pasN = u && u !== 'INDEX' ? Math.ceil(n * oN / 4) * 4 : n * oN, d = Buffer.alloc(pasN * a.count);
    for (c = 0; c < a.count; c++) {
      if (vers === a.componentType) { g.bin.copy(d, c * pasN, d0 + c * pas, d0 + c * pas + n * o); continue; }
      for (k = 0; k < n; k++) {
        if (u === 'COLOR_0') d.writeUInt8(Math.round(val(c, k) / 257), c * pasN + k);
        else if (u === 'NORMAL') d.writeInt8(Math.max(-127, Math.min(127, Math.round(val(c, k) * 127))), c * pasN + k);
        else d.writeUInt16LE(val(c, k), c * pasN + k * 2);
      }
    }
    if (vers !== a.componentType) { a.componentType = vers; if (u !== 'INDEX') { a.normalized = true; delete a.min; delete a.max; } }
    var nv = {}; if (u && u !== 'INDEX') { nv.byteStride = pasN; nv.target = 34962; } else if (u === 'INDEX') nv.target = 34963;
    delete a.byteOffset; a.bufferView = poser(d, nv);
  });
  (j.images || []).forEach(function (m) { if (m.bufferView !== undefined) { var v = vues[m.bufferView]; m.bufferView = poser(Buffer.from(g.bin.subarray(v.byteOffset || 0, (v.byteOffset || 0) + v.byteLength)), {}); } });
  j.bufferViews = neuves; j.buffers[0].byteLength = place;
  if (quantifie) ['extensionsUsed', 'extensionsRequired'].forEach(function (k) { j[k] = j[k] || []; if (j[k].indexOf('KHR_mesh_quantization') < 0) j[k].push('KHR_mesh_quantization'); });
  // les bornes des accesseurs restent exactes ; le reste est arrondi à sept chiffres, la précision d'un flottant
  var t = JSON.stringify(j, function (k, v) { return typeof v === 'number' && !Number.isInteger(v) && !(this === j.accessors) ? +v.toPrecision(7) : v; });
  var tj = Buffer.from(t, 'utf8'); tj = Buffer.concat([tj, Buffer.alloc((4 - tj.length % 4) % 4, 32)]);
  var bin = Buffer.concat(morceaux); bin = Buffer.concat([bin, Buffer.alloc((4 - bin.length % 4) % 4)]);
  var h = Buffer.alloc(20); h.write('glTF', 0, 'latin1'); h.writeUInt32LE(2, 4); h.writeUInt32LE(28 + tj.length + bin.length, 8); h.writeUInt32LE(tj.length, 12); h.write('JSON', 16, 'latin1');
  var hb = Buffer.alloc(8); hb.writeUInt32LE(bin.length, 0); hb.write('BIN\0', 4, 'latin1');
  return Buffer.concat([h, tj, hb, bin]);
}
var avant = 0, apres = 0;
args.filter(function (a) { return a[0] !== '-'; }).forEach(function (f) {
  var b = fs.readFileSync(f), r; try { r = alleger(b); } catch (e) { console.log(f + ' : laissé (' + e.message + ')'); return; }
  if (!r || r.length > b.length * .97) { avant += b.length; apres += b.length; return; }
  avant += b.length; apres += r.length; console.log(f + ' : ' + Math.round(b.length / 1024) + ' → ' + Math.round(r.length / 1024) + ' ko'); if (!essai) fs.writeFileSync(f, r);
});
console.log('en tout : ' + Math.round(avant / 1024) + ' → ' + Math.round(apres / 1024) + ' ko' + (essai ? ' (essai, rien n’est écrit)' : ''));
