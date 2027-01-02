// node jeu-ville/outils/promenade-grund.js : Luxembourg, a child walks from the upper town down to the Grund and back (ticket GR73). Needs the site served: python3 -m http.server 8123 (SITE=… for another copy, to compare two maps).
// a child's walk: by touch (VILLE.allerA, the way the game finds) along legs, then by stick (the forward key held) against the sides of the streets. Tells the worst step, where one is stuck, where one ends.
const { chromium } = require('playwright');
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await b.newPage({ viewport: { width: 760, height: 520 } }); p.on('pageerror', e => console.log('✗ ' + e.message));
  await p.goto((process.env.SITE || 'http://localhost:8123') + '/jeu-ville/?essai'); await p.waitForSelector('#villes button[data-ville="luxembourg"]', { state: 'visible', timeout: 60000 }); await p.click('#villes button[data-ville="luxembourg"]');
  await p.waitForFunction(() => window.VILLE && VILLE.etat.ecran === 'rue' && VILLE.etat.ville === 'luxembourg' && document.getElementById('voile').classList.contains('parti'), null, { timeout: 120000 }); await p.waitForTimeout(2000);
  const legs = [['upper town -> before the bridge', [281.5, 16], [277.5, 83]], ['-> under the bridge, to where the lane leaves', [277.5, 83], [280.5, 108]], ['-> the Grund', [280.5, 108], [336, 230]], ['the Grund -> back up, under the bridge', [336, 230], [277.5, 83]], ['-> upper town', [277.5, 83], [281.5, 16]],
    ['the lane: from the street to its end', [280.5, 108], [279.5, 191]], ['the lane: back', [279.5, 191], [280.5, 108]], ['the Corniche: bridge to the south', [290, 84], [265, 200]], ['the Corniche: back', [265, 200], [290, 84]]];
  let mal = 0;
  for (const [nom, a, z] of legs) {
    const r = await p.evaluate(([a, z]) => { const E = () => VILLE.etat, S = VILLE.terrain; VILLE.fermer(); VILLE.poser(a[0], a[1], 0); VILLE.avance(.2); let pire = 0, ou = null, bloque = 0, t = 0, long = 0, x0 = E().x, z0 = E().z, y0 = E().y, paroi = 0;
      for (let i = 0; i < 2400; i++) { if (i % 20 === 0) VILLE.allerA(z[0], z[1]); VILLE.avance(.1); t += .1; const e = E(), d = Math.hypot(e.x - x0, e.z - z0), dy = Math.abs(e.y - y0); long += d; if (dy > pire && dy > .6 * Math.max(d, .3)) { pire = dy; ou = [e.x.toFixed(1), e.z.toFixed(1)]; } if (S.raide(e.x, e.z) && Math.abs(e.y - S.terre(e.x, e.z)) < .3) paroi += d; bloque = d < .02 ? bloque + .1 : 0; x0 = e.x; z0 = e.z; y0 = e.y; if (Math.hypot(e.x - z[0], e.z - z[1]) < 1.5 || bloque > 4) break; }
      const e = E(); return { reste: +Math.hypot(e.x - z[0], e.z - z[1]).toFixed(1), long: Math.round(long), t: Math.round(t), pire: +pire.toFixed(2), ou, paroi: +paroi.toFixed(1), y: +e.y.toFixed(1) }; }, [a, z]);
    const bon = r.reste < 1.6 && r.pire < .8 && r.paroi < 1; if (!bon) mal++; console.log((bon ? '  ✓ ' : '  ✗ ') + nom + ' : ' + r.long + ' m walked in ' + r.t + ' s, ends ' + r.reste + ' m from the goal at ' + r.y + ' m ; worst step ' + r.pire + ' m' + (r.ou ? ' at ' + r.ou : '') + ' ; ' + r.paroi + ' m walked on a rock face');
  }
  // by stick: from the middle of the street, straight at each side for 4 s
  const cotes = [['lane, towards the bank of the Corniche', 274.6, 160, 270], ['lane, towards the drop', 274.6, 160, 90], ['lane near its north end, towards the bank', 271, 120, 270], ['Corniche, towards the drop', 265.3, 165, 90], ['Corniche north, towards the drop', 261.4, 118, 90], ['Corniche north, towards the hill', 261.4, 118, 270],
    ['Rue Large under the bridge, west', 277.3, 90, 270], ['Rue Large under the bridge, east', 277.3, 90, 90], ['street to the Grund, towards the rock', 288, 141, 270], ['Corniche on its bridge end, towards Rue Large', 289.5, 87, 270]];
  for (const [nom, x, z, cap] of cotes) {
    const r = await p.evaluate(([x, z, cap]) => { const E = () => VILLE.etat, a = cap * Math.PI / 180; VILLE.fermer(); VILLE.vue(0); VILLE.poser(x, z, a); VILLE.regard(Math.PI - a, -.16); VILLE.avance(.3); const y0 = E().y, x0 = E().x, z0 = E().z; let haut = 0, bas = 0;
      window.dispatchEvent(new KeyboardEvent('keydown', { code: 'ArrowUp', key: 'ArrowUp', bubbles: true })); for (let i = 0; i < 40; i++) { VILLE.avance(.1); haut = Math.max(haut, E().y - y0); bas = Math.min(bas, E().y - y0); } window.dispatchEvent(new KeyboardEvent('keyup', { code: 'ArrowUp', key: 'ArrowUp', bubbles: true })); VILLE.avance(.1);
      const e = E(); return { d: +Math.hypot(e.x - x0, e.z - z0).toFixed(1), dx: +(e.x - x0).toFixed(1), haut: +haut.toFixed(1), bas: +bas.toFixed(1) }; }, [x, z, cap]);
    const bon = r.haut < 1 && r.bas > -1; if (!bon) mal++; console.log((bon ? '  ✓ ' : '  ✗ ') + 'stick, ' + nom + ' : ' + r.d + ' m (' + r.dx + ' m east), up ' + r.haut + ' m, down ' + (-r.bas) + ' m');
  }
  console.log(mal ? mal + ' trouble(s)' : 'No trouble on the walk.'); await b.close();
})();
