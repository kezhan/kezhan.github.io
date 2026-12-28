// Photographie chaque animal du safari de tout près, dans le vrai jeu (sa lumière, ses matières) : trois quarts, profil, face, tête, arrière, puis trois instants de sa marche. Une planche par animal.
//   node jeu-3d-safari/outils/pres.js dossier [--animaux=ours,renard] [--racine=dossier d'une ancienne version] [--q=0] [--taille=420x320] [--calme] [--tete]
//   --tete : huit vues de la tête seule (trois quarts, profil, face, dessus, dessous, derrière, et deux de plus loin)
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright');
const op = (n, d) => { const a = process.argv.find(x => x.startsWith('--' + n + '=')); return a ? a.slice(n.length + 3) : d; }, RACINE = path.resolve(op('racine', path.join(__dirname, '../..'))), dossier = process.argv[2], [L, H] = op('taille', '420x320').split('x').map(Number);
if (!dossier || dossier.startsWith('--')) { console.log('Dans quel dossier ?'); process.exit(1); } fs.mkdirSync(dossier, { recursive: true });
const T = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json' };
const srv = http.createServer((d, r) => { let f = path.join(RACINE, decodeURIComponent(d.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
/** Une planche : la boucle du jeu est arrêtée, on fait avancer l'animal à la main et on déplace l'appareil autour de lui. */
const planche = async ([id, L, H, gros]) => {
  const S = __safari.Monde, M = __safari.M, { THREE } = S, V3 = THREE.Vector3, b = M.betes[id], attend = ms => new Promise(r => setTimeout(r, ms));
  S.marche(true); S.zoomSur(null); if (M.lieuIci !== b.def.milieu) S.allerA(b.def.milieu, true); const tot = performance.now(); do await attend(120); while ((M.enRoute || M.lieuIci !== b.def.milieu) && performance.now() - tot < 9000); await attend(250); S.marche(false);
  for (const c of Object.values(M.betes)) c.g.visible = c === b;
  const loin = new V3(), va = d => { b.fige = d ? 0 : 1; b.veut = d; b.chrono = 9; b.anime(1 / 30, performance.now() / 1e3 % 3, loin); }, cam = new THREE.PerspectiveCamera(30, L / H, .05, 400), k = document.createElement('canvas'), x = k.getContext('2d'); k.width = L * 4; k.height = H * 2;
  const arbres = []; M.scene.traverse(o => { if (o.isInstancedMesh && o.visible && o.name !== 'oeil' && o.name !== 'cils' && !(b.def.perche && o.name === 'perchoir')) { arbres.push(o); o.visible = false; } }); for (const o of b.g.parent.children) if (o !== b.g && o.visible && !b.def.perche && o.name !== 'sol') { arbres.push(o); o.visible = false; } M.jeep.visible = false;      // rien devant lui
  const r = M.rendu, toile = r.domElement, pose = (i, az, ht, zoom, tete) => {
    b.g.updateMatrixWorld(true); const c = new V3(), t = b.os.tete && b.os.tete.o.getWorldPosition(new V3()); let R = Math.max(b.haut * .62, b.long * .56 * H / L * (Math.abs(Math.sin(az)) * .7 + .3)) / Math.tan(Math.PI / 12) * zoom; { const bx = new THREE.Box3().setFromObject(b.peau, true); bx.getCenter(c); } if (tete && t) { const f = new V3(1, 0, 0).applyQuaternion(b.os.tete.o.getWorldQuaternion(new THREE.Quaternion()).multiply(b.os.tete.o.quaternion.clone().set(0, 0, 0, 1))); c.copy(t); f.set(Math.cos(b.cap), 0, -Math.sin(b.cap)); c.addScaledVector(f, b.long * .09); R *= .42; }
    if (gros && t) { const o = b.peau, p = o.geometry.attributes.position, si = o.geometry.attributes.skinIndex, sw = o.geometry.attributes.skinWeight, it = o.skeleton.bones.indexOf(b.os.tete.o), bx = new THREE.Box3(), v = new V3(); for (let j = 0; j < p.count; j++) { let m = 0; for (let q = 1; q < 4; q++) if (sw.getComponent(j, q) > sw.getComponent(j, m)) m = q; if (si.getComponent(j, m) === it) bx.expandByPoint(o.getVertexPosition(j, v).applyMatrix4(o.matrixWorld)); } bx.getCenter(c); R = bx.getSize(v).length() * .5 / Math.tan(Math.PI / 12) * zoom; }
    const a = b.cap - az; cam.position.set(c.x + Math.cos(a) * Math.cos(ht) * R, c.y + Math.sin(ht) * R, c.z - Math.sin(a) * Math.cos(ht) * R); if (!gros) cam.position.y = Math.max(cam.position.y, S.hauteur(cam.position.x, cam.position.z) + .15); cam.lookAt(c); cam.updateMatrixWorld(true);
    if (b.vif && b.vif.vu) { b.vif.vu(1); b.vif.paupiere(0); b.vif.regard(0, 0); }      // le jeu juge la distance avec son propre appareil : ici, on est tout près
    r.setPixelRatio(1); r.setSize(L, H, false); r.shadowMap.needsUpdate = true; M.scene.traverse(o => { if (o.isDirectionalLight) o.shadow.needsUpdate = true; }); r.render(M.scene, cam); x.drawImage(toile, i % 4 * L, (i >> 2) * H, L, H);
  };
  for (let i = 0; i < 45; i++) va(0);
  if (gros) { b.regard = 0; [[.75, .14, 1], [Math.PI / 2, .03, 1], [.02, .06, 1], [.5, 1.1, 1], [.7, -.35, 1], [2.5, .3, 1], [.4, .1, 1.7], [1.2, .25, 2.2]].forEach((q, i) => pose(i, ...q)); for (const o of arbres) o.visible = true; M.jeep.visible = true; return k.toDataURL('image/jpeg', .9); }
  pose(0, .75, .14, 1); pose(1, Math.PI / 2, .06, 1); pose(2, .06, .08, 1); pose(3, .8, .1, 1, true); pose(4, 2.5, .22, 1);
  for (let i = 0; i < 40; i++) va(1); for (const i of [5, 6, 7]) { const n = Math.max(1, Math.round((b.duree || 1) * 30 / 3)); for (let j = 0; j < n; j++) va(1); pose(i, Math.PI / 2, .06, 1); }
  for (const o of arbres) o.visible = true; M.jeep.visible = true; return k.toDataURL('image/jpeg', .9);
};
srv.listen(0, async () => {
  let ko = 0; const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await nav.newPage({ viewport: { width: L, height: H }, reducedMotion: process.argv.includes('--calme') ? 'reduce' : 'no-preference' });
  p.on('pageerror', e => { ko++; console.log('ÉCHEC ' + e.message); }); p.on('console', m => { if (m.type() === 'error' && /THREE|shader|WebGL/i.test(m.text())) { ko++; console.log('ÉCHEC ' + m.text().slice(0, 1500)); } });
  await p.goto(`http://127.0.0.1:${srv.address().port}/jeu-3d-safari/?age=7&m=1&vite=1&q=${op('q', '0')}`); await p.waitForFunction(() => window.__safari && __safari.M.complet && __safari.etat.ecran === 'jeu', null, { timeout: 60000 });
  const tous = await p.evaluate(() => Object.keys(__safari.M.betes)), voulus = op('animaux', tous.join()).split(',');
  for (const id of voulus) { if (!tous.includes(id)) { ko++; console.log('ÉCHEC animal inconnu ' + id); continue; } const u = await p.evaluate(planche, [id, L, H, process.argv.includes('--tete')]); fs.writeFileSync(path.join(dossier, id + '.jpg'), Buffer.from(u.split(',')[1], 'base64')); }
  console.log(voulus.length + ' planche(s) dans ' + dossier); await nav.close(); srv.close(); process.exit(ko ? 1 : 0);
});
