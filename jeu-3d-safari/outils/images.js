// node jeu-3d-safari/outils/images.js : photographie les animaux du jeu, tels qu'on les y voit (rayures, poils, regard), pour « La piste du ranger » (images/*.webp).
'use strict';
const { chromium } = require('playwright'), fs = require('fs'), path = require('path'), http = require('http'), R = path.join(__dirname, '..'), SITE = path.join(R, '..');
const T = { js: 'text/javascript', html: 'text/html', css: 'text/css', webp: 'image/webp' }, L = 'elephant elephanteau lion zebre girafe jaguar caiman capucin ours phoque renard dromadaire fennec vipere'.split(' ');
const s = http.createServer((q, r) => { let f = path.join(SITE, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': T[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); }).listen(0, async () => {
  const n = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), p = await n.newPage({ viewport: { width: 400, height: 300 } }); p.on('pageerror', e => console.log(e.message));
  await p.goto('http://127.0.0.1:' + s.address().port + '/jeu-3d-safari/?age=7&m=1&vite=1&q=0'); await p.waitForFunction(() => window.__safari && __safari.M.complet && __safari.etat.ecran === 'jeu', null, { timeout: 90000 });
  for (const m of L) {
    const u = await p.evaluate(m => {
      const S = __safari.Monde, M = __safari.M, { THREE } = S, b = M.betes[m], P = 1200; S.marche(false);
      const r = window.__r || (window.__r = new THREE.WebGLRenderer({ antialias: true, alpha: true, preserveDrawingBuffer: true })); r.setPixelRatio(1); r.setSize(P, P); r.setClearAlpha(0); r.toneMapping = M.rendu.toneMapping; r.toneMappingExposure = M.rendu.toneMappingExposure; r.outputColorSpace = M.rendu.outputColorSpace;
      const sc = new THREE.Scene(), l = new THREE.DirectionalLight(0xffffff, 2.2); sc.add(new THREE.HemisphereLight(0xffffff, 0xb0a080, 1.9), l, l.target);
      sc.add(b.g); b.g.visible = true; b.g.position.set(0, 0, 0); b.g.rotation.set(0, 0, 0); b.g.scale.setScalar(1); if (b.armY !== undefined) b.arm.position.y = b.armY; for (const n of b.noms) b.os[n].o.quaternion.copy(b.os[n].repos); b.vif.vu(1); b.vif.paupiere(0); b.vif.regard(0, 0); if (b.vif.poils) Object.assign(b.vif.poils.material, { blendSrcAlpha: THREE.OneFactor, blendDstAlpha: THREE.OneFactor });      // le fond est transparent : les poils qui dépassent doivent s'y inscrire
      b.g.traverse(o => { if (o.isMesh && !o.isSkinnedMesh && o.parent === b.g && o !== b.peau) o.visible = false; }); sc.updateMatrixWorld(true);
      const c = new THREE.Box3().setFromObject(b.peau), t = c.getSize(new THREE.Vector3()), q0 = c.getCenter(new THREE.Vector3()), k = Math.max(t.x, t.y, t.z) * .68, cam = new THREE.OrthographicCamera(-k, k, k, -k, .1, 60); cam.position.copy(q0).add(new THREE.Vector3(.35, .12, 1).multiplyScalar(14)); cam.lookAt(q0); l.position.copy(q0).add(new THREE.Vector3(-3, 5, 4)); l.target.position.copy(q0); r.render(sc, cam); r.render(sc, cam);
      const w = document.createElement('canvas'); w.width = w.height = P; const x = w.getContext('2d'); x.drawImage(r.domElement, 0, 0); const d = x.getImageData(0, 0, P, P).data; let a = P, e = P, f = 0, h = 0; for (let i = 0; i < d.length; i += 4) if (d[i + 3] > 20) { const X = i / 4 % P, Y = i / 4 / P | 0; a = Math.min(a, X); f = Math.max(f, X); e = Math.min(e, Y); h = Math.max(h, Y); }
      const z = 420 / Math.max(f - a, h - e), q = document.createElement('canvas'); q.width = (f - a) * z; q.height = (h - e) * z; const y = q.getContext('2d'); y.imageSmoothingQuality = 'high'; y.drawImage(w, a, e, f - a, h - e, 0, 0, q.width, q.height); return [q.toDataURL('image/webp', .84), t.x, t.y, t.z];
    }, m); fs.writeFileSync(path.join(R, 'images', m + '.webp'), Buffer.from(u[0].split(',')[1], 'base64')); console.log(m, u.slice(1).map(x => x.toFixed(2)).join(' '));
  }
  await n.close(); s.close();
});
