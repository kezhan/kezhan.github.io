// Prépare les modèles 3D tels que le jeu les télécharge : coupés en parties (« entree » d'abord, « suite » pendant que l'enfant
// joue) et compressés, sans rien changer aux formes, aux couleurs ni aux noms.
//   node outils-jeux/partager-glb.js jeu-3d-egypte jeu-3d-chateau      écrit modeles/NOM.PARTIE.glb.gz et la copie de chargeur.js
//   node outils-jeux/partager-glb.js --verifier                        contrôle tous les jeux qui ont un modeles/partage.json ou un chargeur.js (code 1 si l'un n'est pas à jour) ; tous.js le lance aussi
// Les .glb restent la source : ce sont eux que Blender écrit et que les contrôles lisent. À refaire après chaque export et après
// alleger-glb.js. Le partage s'écrit dans modeles/partage.json : { "entree": { "decor": ["palmier", "sphinx"], "vivants": "tout" }, "suite": "reste" }
// (les noms sont ceux des objets à la racine du modèle ; « reste » prend tout ce qui n'a pas été nommé avant).
'use strict';
var fs = require('fs'), path = require('path'), zlib = require('zlib'), RACINE = path.join(__dirname, '..'), args = process.argv.slice(2), controle = args.indexOf('--verifier') >= 0;
var jeux = args.filter(function (a) { return a[0] !== '-'; }).map(function (a) { return a.replace(/\/$/, ''); });
if (!jeux.length) jeux = fs.readdirSync(RACINE).filter(function (d) { return fs.existsSync(path.join(RACINE, d, 'modeles/partage.json')) || fs.existsSync(path.join(RACINE, d, 'chargeur.js')); });

function lire(b) {
  if (b.toString('latin1', 0, 4) !== 'glTF') throw new Error('pas un .glb');
  var n = b.readUInt32LE(12), j = JSON.parse(b.toString('utf8', 20, 20 + n)), p = 20 + n; return { j: j, bin: b.subarray(p + 8, p + 8 + b.readUInt32LE(p)) };
}
// un .glb qui ne contient que les objets nommés, octets des formes recopiés tels quels
function extraire(b, noms) {
  var g = lire(b), j = g.j, scene = j.scenes[j.scene || 0]; if (['skins', 'animations', 'images', 'textures', 'cameras'].some(function (k) { return (j[k] || []).length; })) throw new Error('textures, os ou animations : à laisser entier');
  var T = { nodes: [], meshes: [], accessors: [], bufferViews: [], materials: [] }, vu = { nodes: {}, meshes: {}, accessors: {}, bufferViews: {}, materials: {} }, morceaux = [], place = 0;
  function prendre(k, i, f) { if (vu[k][i] === undefined) { vu[k][i] = T[k].length; var o = JSON.parse(JSON.stringify(j[k][i])); T[k].push(o); f && f(o); } return vu[k][i]; }
  function vue(o) { var d = g.bin.subarray(o.byteOffset || 0, (o.byteOffset || 0) + o.byteLength), reste = (4 - d.length % 4) % 4; o.byteOffset = place; morceaux.push(d, Buffer.alloc(reste)); place += d.length + reste; }
  function acces(i) { return prendre('accessors', i, function (a) { if (a.sparse) throw new Error('accesseur creux'); if (a.bufferView !== undefined) a.bufferView = prendre('bufferViews', a.bufferView, vue); }); }
  function maille(m) { m.primitives.forEach(function (p) { Object.keys(p.attributes).forEach(function (k) { p.attributes[k] = acces(p.attributes[k]); }); if (p.indices !== undefined) p.indices = acces(p.indices); if (p.material !== undefined) p.material = prendre('materials', p.material); (p.targets || []).forEach(function (t) { Object.keys(t).forEach(function (k) { t[k] = acces(t[k]); }); }); }); }
  function noeud(i) { return prendre('nodes', i, function (n) { if (n.mesh !== undefined) n.mesh = prendre('meshes', n.mesh, maille); if (n.children) n.children = n.children.map(noeud); }); }
  var racines = scene.nodes.filter(function (i) { return noms.indexOf(j.nodes[i].name) >= 0; }).map(noeud), r = {};
  Object.keys(j).forEach(function (k) { if (k === 'scenes') r.scenes = [Object.assign({}, scene, { nodes: racines })]; else if (k === 'scene') r.scene = 0; else if (k === 'buffers') r.buffers = [{ byteLength: place }]; else if (T[k]) { if (T[k].length) r[k] = T[k]; } else r[k] = j[k]; });
  var t = Buffer.from(JSON.stringify(r)), J = Buffer.concat([t, Buffer.alloc((4 - t.length % 4) % 4, 32)]), e = Buffer.alloc(20), f = Buffer.alloc(8);
  e.write('glTF', 0, 'latin1'); e.writeUInt32LE(2, 4); e.writeUInt32LE(28 + J.length + place, 8); e.writeUInt32LE(J.length, 12); e.write('JSON', 16, 'latin1'); f.writeUInt32LE(place, 0); f.write('BIN\0', 4, 'latin1');
  return Buffer.concat([e, J, f].concat(morceaux));
}
var mauvais = 0;
jeux.forEach(function (jeu) {
  var d = path.join(RACINE, jeu, 'modeles'), sans = !fs.existsSync(path.join(d, 'partage.json')), partage = sans ? {} : JSON.parse(fs.readFileSync(path.join(d, 'partage.json'), 'utf8')), sources = {}, libres = {}, voulus = {}, bilan = {};
  function faute(t) { mauvais++; console.log('  ✗ ' + jeu + ' : ' + t); }
  if (!sans) fs.readdirSync(d).filter(function (f) { return /\.glb$/.test(f); }).forEach(function (f) { var n = f.slice(0, -4), b = fs.readFileSync(path.join(d, f)), j = lire(b).j; sources[n] = b; libres[n] = j.scenes[j.scene || 0].nodes.map(function (i) { return j.nodes[i].name; }); if (new Set(libres[n]).size !== libres[n].length) libres[n].double = true; });
  Object.keys(partage).forEach(function (partie) {
    var p = partage[partie]; if (p === 'reste') { p = {}; Object.keys(libres).forEach(function (n) { if (libres[n].length) p[n] = 'tout'; }); }
    Object.keys(p).forEach(function (n) {
      if (!sources[n]) { faute('modèle inconnu ' + n); return; }
      var noms = p[n] === 'tout' ? libres[n] : p[n], entier = noms.length === lire(sources[n]).j.scenes[0].nodes.length;
      noms.forEach(function (x) { if (libres[n].indexOf(x) < 0) faute(n + ' : « ' + x + ' » absent ou déjà pris'); }); if (!entier && libres[n].double) faute(n + ' : deux objets du même nom, à laisser entier');
      libres[n] = libres[n].filter(function (x) { return noms.indexOf(x) < 0; }); if (!noms.length) return;
      var b = entier ? sources[n] : extraire(sources[n], noms), f = n + '.' + partie + '.glb.gz'; voulus[f] = b; bilan[partie] = bilan[partie] || [0, 0]; bilan[partie][0] += b.length;
      if (!controle) fs.writeFileSync(path.join(d, f), zlib.gzipSync(b, { level: 9 }));
      if (!fs.existsSync(path.join(d, f))) { faute(f + ' manque'); return; } var z = fs.readFileSync(path.join(d, f)); bilan[partie][1] += z.length; if (!zlib.gunzipSync(z).equals(b)) faute(f + ' n’est pas à jour');
    });
  });
  Object.keys(libres).forEach(function (n) { if (libres[n].length) faute(n + ' : oubliés, ' + libres[n].join(', ')); });
  if (!sans) fs.readdirSync(d).filter(function (f) { return /\.glb\.gz$/.test(f) && !voulus[f]; }).forEach(function (f) { if (controle) faute(f + ' est de trop'); else fs.unlinkSync(path.join(d, f)); });
  var c = fs.readFileSync(path.join(__dirname, 'chargeur-3d.js')), cc = path.join(RACINE, jeu, 'chargeur.js'); if (!controle) fs.writeFileSync(cc, c); else if (!fs.existsSync(cc) || !fs.readFileSync(cc).equals(c)) faute('chargeur.js diffère de outils-jeux/chargeur-3d.js');
  console.log(jeu + ' : ' + Object.keys(bilan).map(function (p) { return p + ' ' + Math.round(bilan[p][0] / 1024) + ' → ' + Math.round(bilan[p][1] / 1024) + ' ko'; }).join(', '));
});
process.exit(mauvais ? 1 : 0);
