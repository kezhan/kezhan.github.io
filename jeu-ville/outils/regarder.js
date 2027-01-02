// node jeu-ville/outils/regarder.js ID DIR "x,z,cap,mode,heure" … : pictures of chosen places of a city, to LOOK at them (ticket GR73). It measures nothing.
//   cap in degrees (0 looks towards +z, 90 towards +x) ; heure 0 to 24 (13 by default, 22 is night) ;
//   mode: p3 on foot seen from behind (default), p1 through the child's eyes, a3 in the car seen from behind, a1 at the wheel, hN from N metres back and above (h60 the roofs, h260 the whole district, h900 the far ground).
//   --tour x,z : the same place eight times (p3 to the four sides, a3, p3 at night, h60, h260). --taille 900x600.
// The car is put on the lane nearest to x,z. Pictures: DIR/ID-NN-mode.jpg, in the order given. Needs the site served: python3 -m http.server 8123.
const { chromium } = require('playwright'); const A = process.argv.slice(2), opt = (k, d) => A.includes(k) ? A[A.indexOf(k) + 1] : d, [LW, LH] = opt('--taille', '900x600').split('x').map(Number);
const libres = A.filter((a, i) => !/^--/.test(a) && !(i && /^--(tour|taille)$/.test(A[i - 1]))), id = libres[0], DIR = libres[1], vues = libres.slice(2).map(s => s.split(','));
A.forEach((a, i) => { if (a === '--tour') { const [x, z] = A[i + 1].split(','); for (const c of [0, 90, 180, 270]) vues.push([x, z, c, 'p3', 13]); vues.push([x, z, 0, 'a3', 13], [x, z, 0, 'p3', 22], [x, z, 0, 'h60', 13], [x, z, 0, 'h260', 13]); } });
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await b.newPage({ viewport: { width: LW, height: LH }, deviceScaleFactor: 1 });
  p.on('pageerror', e => console.log('✗ erreur : ' + e.message));
  await p.goto((process.env.SITE || 'http://localhost:8123') + '/jeu-ville/'); await p.waitForSelector('#villes button[data-ville="' + id + '"]', { state: 'visible', timeout: 60000 });
  await p.click('#villes button[data-ville="' + id + '"]'); await p.waitForFunction(v => window.VILLE && VILLE.etat.ecran === 'rue' && VILLE.etat.ville === v && document.getElementById('voile').classList.contains('parti'), id, { timeout: 120000 }); await p.waitForTimeout(2500);
  const cacher = on => p.evaluate(on => { [...document.body.children].forEach(e => { if (e.tagName !== 'CANVAS' && !e.querySelector('canvas')) e.style.visibility = on ? 'hidden' : ''; }); }, on);
  let n = 0; for (const [x, z, cap = 0, mode = 'p3', h = 13] of vues) {
    const r = await p.evaluate(({ x, z, cap, mode, h }) => { const film = k => { for (let i = 0; i < k; i++) VILLE.film(.05); }, S = VILLE.terrain, a = cap * Math.PI / 180; VILLE.fermer(); if (VILLE.etat.enAuto) document.getElementById('auto').click(); VILLE.nuit(h); VILLE.recul(mode[0] === 'h' ? +mode.slice(1) : 6.2);
      if (mode[0] === 'a') { const q = VILLE.code.voiePres(x, z); if (!q) return 'no lane near'; VILLE.vue(0); VILLE.poser(q[0], q[1], q[2]); film(2); document.getElementById('auto').click(); film(6); if (!VILLE.etat.enAuto) return 'no car here'; VILLE.vue(mode === 'a1' ? 2 : 0); VILLE.regard(Math.PI - VILLE.etat.cap, -.16); film(30); }
      else { VILLE.vue(mode === 'p1' ? 2 : 0); VILLE.poser(x, z, a); VILLE.regard(Math.PI - a, mode === 'p1' ? -.06 : -.16); film(30); }
      const e = VILLE.etat, o = VILLE.oeil(); return 'at ' + [e.x, e.y, e.z].map(v => v.toFixed(1)) + ' ground ' + S.terre(e.x, e.z).toFixed(1) + ' square ' + S.case_(e.x, e.z) + ' eye ' + [o.x, o.y, o.z].map(v => v.toFixed(1)); }, { x: +x, z: +z, cap: +cap, mode, h: +h });
    const f = id + '-' + String(n++).padStart(2, '0') + '-' + mode + (+h === 13 ? '' : '-' + h + 'h') + '.jpg'; await cacher(true); await p.waitForTimeout(500); await p.screenshot({ path: DIR + '/' + f, type: 'jpeg', quality: 82 }); await cacher(false); console.log(f + ' (' + [x, z, cap] + ') ' + r);
  }
  await b.close();
})();
