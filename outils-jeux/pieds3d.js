// Les pieds glissent-ils ? Fait marcher chaque animal du safari et des dinosaures image par image (sans attendre), suit le centre du dessous de chaque pied, et compare sa vitesse au sol à celle du corps.
//   node outils-jeux/pieds3d.js [jeu-3d-safari|jeu-3d-dinos] [--racine=dossier d'une ancienne version]
// La pire des pattes compte.
// En marchant, un pied est posé plus de la moitié du temps : on regarde donc sa vitesse dans la moitié la plus calme de ses images. 0 % : il reste où il est posé ; 100 % : il file à la vitesse de marche de l'animal. Au-delà de 25 %, c'est un échec.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright');
const RACINE = path.resolve((process.argv.find(a => a.startsWith('--racine=')) || '--racine=' + path.join(__dirname, '..')).slice(9)), voulu = process.argv.slice(2).find(a => !a.startsWith('--'));
const T = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json' };
const srv = http.createServer((d, r) => { let f = path.join(RACINE, decodeURIComponent(d.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
const mesure = async jeu => {
  const safari = jeu === 'jeu-3d-safari', { THREE } = safari ? __safari.Monde : __jeu, V3 = THREE.Vector3, R = [];
  /** les points du dessous de chaque pied : les plus bas du modèle, rangés par os (au safari, sur le modèle au repos : une girafe photographiée la patte pliée aurait le dessous du pied au genou) */
  const pieds = (peau, garde) => { const g = peau.geometry, p = g.attributes.position, si = g.attributes.skinIndex, sw = g.attributes.skinWeight, L = {}, v = new V3(); for (let i = 0; i < p.count; i++) { let j = 0; for (let q = 1; q < 4; q++) if (sw.getComponent(i, q) > sw.getComponent(i, j)) j = q; const n = peau.skeleton.bones[si.getComponent(i, j)].name; if (!garde.test(n)) continue; if (safari) v.fromBufferAttribute(p, i); else peau.getVertexPosition(i, v); v.applyMatrix4(peau.matrixWorld); (L[n] = L[n] || []).push([i, v.y]); } const o = {}; for (const n in L) if (!(n.startsWith('bas') && L['pied' + n.slice(3)])) { const Y = L[n].map(x => x[1]), y0 = Math.min(...Y), e = (Math.max(...Y) - y0) * .12; o[n] = L[n].filter(x => x[1] < y0 + e).map(x => x[0]); } return o; };
  const suis = (nom, peau, racine, garde, pas, vitesse, nominale, images = 160) => {
    racine.updateMatrixWorld(true); peau.skeleton.update(); const P = pieds(peau, garde), S = {}, V_ = [], v = new V3();
    for (let k = 0; k < images; k++) { pas(1 / 40); V_.push(vitesse()); racine.updateMatrixWorld(true); peau.skeleton.update(); for (const n in P) { const m = new V3(); for (const i of P[n]) { peau.getVertexPosition(i, v); m.add(v.applyMatrix4(peau.matrixWorld)); } m.multiplyScalar(1 / P[n].length); (S[n] = S[n] || []).push(m); } }
    let pire = 0, leve = 0; const allure = nominale || V_.reduce((a, b) => a + b, 0) / V_.length; for (const n in S) { const gl = [], L = S[n], y0 = Math.min(...L.map(m => m.y)), y1 = Math.max(...L.map(m => m.y)); leve = Math.max(leve, y1 - y0); for (let k = 1; k < L.length; k++) gl.push(Math.hypot(L[k].x - L[k - 1].x, L[k].z - L[k - 1].z) * 40 / allure); gl.sort((a, b) => a - b); pire = Math.max(pire, gl[gl.length >> 1] || 0); }
    R.push({ nom, pieds: Object.keys(S).length, glisse: Object.keys(S).length ? Math.round(pire * 100) : null, leve: +leve.toFixed(2), cm: Math.round(pire * allure * 100) });
  };
  if (safari) for (const b of Object.values(__safari.M.betes)) {
    if (!b.def.tour || !b.os.haut_arG || !b.peau) continue; const loin = new V3(0, 1, 0); b.allure = 1; b.phi = 0; let x0 = b.g.position.clone(), d = 1; const pas = dt => { b.veut = 1; b.chrono = 9; b.fige = 0; x0.copy(b.g.position); b.anime(dt, 0, loin); d = Math.hypot(b.g.position.x - x0.x, b.g.position.z - x0.z) / dt; }; pas(.01); const cycle = (b.duree || 1) * 40; for (let i = 0; i < cycle; i++) pas(1 / 40);      // un premier pas pour se mettre en route : l'animal vient d'être posé là
    suis(b.id, b.peau, b.g, /^(bas|pied)_/, pas, () => d, b.def.vit, Math.round(cycle * Math.max(1, Math.round(160 / cycle))));      // des pas entiers : sur un pas et demi, un grand animal passerait plus de temps le pied en l'air que posé
  } else for (const [id, a] of Object.entries(__jeu.A)) {
    const d = (await import('/jeu-3d-dinos/donnees.js')).ANIMAUX[id]; if (!a.act || !a.act.marche || d.vol) continue; let peau; a.racine.traverse(o => { if (o.isSkinnedMesh) peau = peau || o; }); const c = .6, base = a.racine.position.clone(), chez = a.racine.parent, dim = a.racine.scale.clone(); __jeu.scene.add(a.racine); a.racine.scale.setScalar(1); a.racine.rotation.set(0, 0, 0); a.mix.stopAllAction(); a.act.marche.reset().setEffectiveWeight(1).setEffectiveTimeScale(c).play(); a.mix.update(.01);
    let V = 4 * Math.sin(d.pas) * d.jambe / (a.act.marche.getClip().duration / c); if (__jeu.marche) V = __jeu.marche(a, d, c, s => new THREE.Matrix4().makeTranslation(V * s, 0, 0).multiply(a.racine.matrixWorld));
    suis(id, peau, a.racine, /trex|plateosaure/.test(id) ? /^(bas|pied)_ar/ : /^(bas|pied)_/, dt => { a.mix.update(dt); a.racine.position.x += V * dt; if (a.avance) a.avance(dt); }, () => V); a.racine.position.copy(base); a.racine.scale.copy(dim); chez.add(a.racine); a.avance = null; if (!R[R.length - 1].pieds) R[R.length - 1].os = peau.skeleton.bones.map(b => b.name).join(' ');
  }
  return R;
};
srv.listen(0, async () => {
  let ko = 0; const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  await Promise.all(['jeu-3d-safari', 'jeu-3d-dinos'].filter(j => !voulu || j === voulu).map(async jeu => {
    const p = await nav.newPage({ viewport: { width: 400, height: 300 } }); await p.goto(`http://127.0.0.1:${srv.address().port}/${jeu}/?age=${jeu === 'jeu-3d-safari' ? '7&m=1' : '4&m=2'}&vite=1&q=3`);
    await p.waitForFunction(() => window.__safari ? __safari.M.complet && __safari.etat.ecran === 'jeu' : window.__jeu && __jeu.pret, null, { timeout: 60000 }); await p.waitForTimeout(500);
    const R = await p.evaluate(mesure, jeu); if (!R.length) { ko++; console.log('ÉCHEC ' + jeu + ' : aucun animal suivi'); }
    for (const r of R) { const mal = r.glisse === null || r.glisse > 25; if (mal) ko++; console.log(`${mal ? 'ÉCHEC' : 'ok   '} ${jeu} ${r.nom.padEnd(14)} ${r.pieds} pieds, glisse de ${r.glisse} % (${r.cm} cm/s), levé de ${r.leve} m${r.os ? ' ' + r.os : ''}`); }
  }));
  await nav.close(); srv.close(); process.exit(ko ? 1 : 0);
});
