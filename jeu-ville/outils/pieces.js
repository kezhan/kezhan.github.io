#!/usr/bin/env node
/* The rooms of the places (lieux3d.js): in every kind of place of a city, the child walks from the way in to each picture, to the guide and back to the door,
 * as a finger on the screen would send them, and must arrive: no piece of furniture may trap them or hide a standing spot.
 *   python3 -m http.server 8123   (at the root)
 *   node jeu-ville/outils/pieces.js [--url http://localhost:8123/jeu-ville/] [--ville paris] [--genres theatre,ecole] [--captures folder] [--taille 1180x820] */
const { chromium } = require('playwright'), arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : process.argv[i + 1]; };
(async () => { const [w, h] = arg('taille', '1180x820').split('x').map(Number), veut = arg('genres', '').split(',').filter(Boolean), capt = arg('captures', ''), b = await chromium.launch(), c = await b.newContext({ viewport: { width: w, height: h }, hasTouch: true }), q = await c.newPage(); let soucis = 0; q.on('pageerror', e => { soucis++; console.log('✗ erreur de page :', e.message); });
  await q.goto(arg('url', 'http://localhost:8123/jeu-ville/') + '?ville=' + arg('ville', 'paris') + '&essai'); await q.waitForSelector('#accueil:not([hidden])', { timeout: 45000 }); await q.evaluate(() => { const i = document.getElementById('age'); i.value = 6; i.oninput({ target: i }); });
  await q.click('#villes .gros:not(.pale)'); await q.waitForFunction(() => VILLE.etat.ecran === 'rue' && VILLE.boutiques.length, null, { timeout: 30000 }); await q.waitForTimeout(1000);
  const l = await q.evaluate(() => { const v = {}; VILLE.boutiques.filter(x => /^l\d/.test(x.id)).forEach(x => { v[x.g] = v[x.g] || x.id; }); return v; });
  for (const K in l) { if (veut.length && !veut.includes(K)) continue; await q.evaluate(id => { VILLE.fermer(); if (VILLE.dedans) VILLE.sortir(); return VILLE.entrer(id); }, l[K]); await q.waitForFunction(id => VILLE.etat.ecran === 'salle' && VILLE.dedans.id === id, l[K]); await q.waitForTimeout(capt ? 1300 : 300);
    if (capt) { await q.evaluate(() => { const d = document.getElementById('dit'); if (d) d.hidden = true; }); await q.screenshot({ path: capt + '/' + K + '.png' }); }
    const r = await q.evaluate(() => { const d = VILLE.dedans, g = d.guide, buts = [...d.cadres.map((c, i) => ['image ' + (i + 1), c.x + c.nx * 2, c.z + c.nz * 2]), ['guide', g.x, g.z + 2.1], ['porte', 0, -.9]], rate = [], va = (n, x, z) => { VILLE.fermer(); VILLE.allerA(x, z); VILLE.avance(9); VILLE.fermer(); const e = VILLE.etat; if (Math.hypot(e.x - x, e.z - z) > (d.milieu ? 1.3 : .5)) rate.push(n + ' (reste à ' + Math.hypot(e.x - x, e.z - z).toFixed(1) + ' m)'); };
      for (const [n, x, z] of buts) { VILLE.poser(0, d.milieu ? -1.5 : -4.4, Math.PI);      // a room with one big thing in the middle (milieux.js): from the door
  va('entrée → ' + n, x, z); } for (const [n, x, z] of buts) va('à la suite → ' + n, x, z); return { rate, n: buts.length }; });
    if (r.rate.length) { soucis++; console.log('✗ ' + K + ' : ' + r.rate.join(' ; ')); } else console.log('✓ ' + K + ' : ' + r.n + ' endroits atteints, depuis l’entrée puis à la suite'); }
  await b.close(); console.log(soucis ? soucis + ' souci(s).' : 'Aucun souci.'); process.exit(soucis ? 1 : 0); })();
