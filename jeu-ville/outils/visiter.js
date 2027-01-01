// node jeu-ville/outils/visiter.js ID [--captures DIR] : a robot walks a city that came later (villes/ID.js) and says what is wrong.
// The start is free ; every door to a game, every panel and the portal can be reached on foot from the start ; nobody stands in a wall ;
// the ground under the feet has no hole (no step of more than 4 m between two neighbours on foot) ; a car can be taken and moves ; the three views draw.
// Needs the site served: python3 -m http.server 8123 (from the root of the repository).
const { chromium } = require('playwright'); const A = process.argv.slice(2), id = A.find(a => a[0] !== '-') || 'defense', CAPT = A.includes('--captures') ? A[A.indexOf('--captures') + 1] : '';
(async () => {
  const b = await chromium.launch({ args: ['--use-gl=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), p = await b.newPage({ viewport: { width: 1180, height: 820 } }), soucis = [], ok = (v, t) => { if (!v) soucis.push(t); console.log((v ? '  ✓ ' : '  ✗ ') + t); };
  p.on('pageerror', e => soucis.push('erreur : ' + e.message + ' ' + String(e.stack).split('\n').slice(1, 3).join(' ').slice(0, 260))); p.on('console', m => { if (m.type() === 'error' && !/favicon|404/.test(m.text())) soucis.push('console : ' + m.text().slice(0, 200)); });
  await p.goto((process.env.SITE || 'http://localhost:8123') + '/jeu-ville/?essai'); await p.waitForSelector('#villes button[data-ville="' + id + '"]', { state: 'visible', timeout: 60000 }); ok(true, 'la ville est sur la carte du choix');
  await p.click('#villes button[data-ville="' + id + '"]'); await p.waitForFunction(v => window.VILLE && VILLE.etat.ecran === 'rue' && VILLE.etat.ville === v && document.getElementById('voile').classList.contains('parti'), id, { timeout: 120000 }); await p.waitForTimeout(2000);
  if (CAPT) await p.screenshot({ path: CAPT + '/' + id + '-depart.png' });
  // the level of the river, read in the head of the city: no street may lie under it (it would be seen flooded from above)
  const brut = require('zlib').gunzipSync(require('fs').readFileSync(__dirname + '/../villes/' + id + '.bin.gz')), niveau = JSON.parse(brut.subarray(4, 4 + brut.readUInt32LE(0)).toString()).niveau;
  const r = await p.evaluate(niveau => {
    const S = VILLE.terrain, E = VILLE.etat, [dx, dz] = VILLE.depart, v = VILLE.S ? null : null, W = 1200, cle = (x, z) => (x + W) * 4096 + (z + W), vu = new Map(), file = [[Math.round(dx), Math.round(dz)]]; vu.set(cle(...file[0]), 1); let trous = 0, pire = 0;
    const haut = (x, z) => S.haut(x, z);
    // on foot, by the game's own rule (passe), at the height where one really is: on the bridge, or in the valley under it
    const Y0 = haut(...file[0]), niv = new Set([cle(...file[0]) + '|' + Math.round(Y0 / 3)]); file[0].push(Y0); vu.set(cle(...file[0]), Y0);
    for (let i = 0; i < file.length && i < 2e6; i++) { const [x, z, y] = file[i]; for (const [a, c] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) { const X = x + a, Z = z + c; if (Math.abs(X) > W - 2 || Math.abs(Z) > W - 2 || !S.passe(x, z, y, X, Z)) continue; const y2 = S.haut(X, Z, y), n = cle(X, Z) + '|' + Math.round(y2 / 3); if (Math.abs(y2 - y) > 4) { trous++; pire = Math.max(pire, Math.abs(y2 - y)); } if (niv.has(n)) continue; niv.add(n); vu.set(cle(X, Z), Math.min(y2, vu.has(cle(X, Z)) ? vu.get(cle(X, Z)) : 1e9)); file.push([X, Z, y2]); } }
    let noyes = 0; if (niveau != null) for (const y of vu.values()) if (y < niveau - .5) noyes++;
    const pres = (x, z, r) => { for (let a = -r; a <= r; a++) for (let c = -r; c <= r; c++) if (vu.has(cle(Math.round(x) + a, Math.round(z) + c))) return true; return false; };
    const gens = VILLE.acteurs().filter(q => /^p/.test(q.id) && isFinite(q.x));
    return { noyes, depart: S.ouvert(dx, dz), cases: vu.size, trous, pire: Math.round(pire * 10) / 10, portes: E.portes.map(q => [q.id, pres(q.x, q.z, 4)]), portail: E.portail ? pres(E.portail.x, E.portail.z, 5) : null, panneaux: (VILLE.rue.panneaux || []).map(q => [q.id, pres(q.x, q.z, 3)]), boutiques: VILLE.boutiques.length, boutiquesLoin: VILLE.boutiques.filter(q => !pres(q.x, q.z, 6)).length, gens: gens.length, gensMur: gens.filter(q => !S.ouvert(q.x, q.z)).length, credit: document.querySelector('#credit p').textContent, rue: document.querySelector('#rueNom, .rueNom') ? 1 : 0 };
  }, niveau == null ? null : niveau);
  ok(r.depart, 'le départ est libre'); ok(r.cases > 5000, r.cases + ' mètres carrés où marcher depuis le départ'); ok(r.trous === 0, 'pas de marche de plus de 4 m sous les pieds (' + r.trous + ', la pire ' + r.pire + ' m)');
  ok(r.noyes === 0, 'aucune rue sous l’eau (' + r.noyes + ' mètres carrés sous le niveau ' + niveau + ')'); ok(r.portes.length > 0 && r.portes.every(q => q[1]), r.portes.length + ' portes de jeux, toutes rejointes à pied' + (r.portes.every(q => q[1]) ? '' : ' sauf ' + r.portes.filter(q => !q[1]).map(q => q[0]).join(', ')));
  const etapes = await p.evaluate(() => { const S = VILLE.terrain, P = [[VILLE.depart[0], VILLE.depart[1]], ...((VILLE.mission && VILLE.mission.points) || [])]; return P.slice(1).map((q, i) => { const l = S.route(P[i], q, 900000); return [Math.round(Math.hypot(q[0] - P[i][0], q[1] - P[i][1])), l ? Math.round(S.longueur(l)) : 1e6]; }); });      // a mission that says « walk straight on » must not meet a closed bridge (seen in Beijing: 1134 m for 139)
  if (etapes.length) ok(etapes.every(([d, l]) => l < 2 * d + 30), 'les étapes de la mission se marchent presque tout droit (droit/à pied : ' + etapes.map(e => e.join('/')).join(', ') + ')');
  ok(r.portail !== false, 'le portail se rejoint à pied'); ok(r.panneaux.every(q => q[1]), r.panneaux.length + ' panneaux d’histoire, tous rejoints' + (r.panneaux.every(q => q[1]) ? '' : ' sauf ' + r.panneaux.filter(q => !q[1]).map(q => q[0]).join(', ')));
  ok(r.boutiques > 0 && r.boutiquesLoin === 0, r.boutiques + ' boutiques, ' + r.boutiquesLoin + ' hors d’atteinte'); ok(r.gensMur === 0, r.gens + ' passants, ' + r.gensMur + ' dans un mur'); console.log('   crédit : ' + r.credit);
  // the mission of the city, when it has one: nothing to answer before the plates are read, a question after
  const mi = await p.evaluate(async () => { const q = VILLE.rue.panneaux.find(q => q.p.faut); if (!q) return null; const att = () => new Promise(f => setTimeout(f, 300)), choix = () => document.getElementById('choix').children.length; VILLE.fermer(); VILLE.rue.lire(q); await att(); const avant = choix(), chemin = [...document.getElementById('suite').children].some(b => /chemin|way/i.test(b.textContent));
    for (const k of q.p.faut) { const w = VILLE.rue.panneaux.find(w => w.id === k); if (!w) return { manque: k }; VILLE.fermer(); VILLE.rue.lire(w); await att(); [...document.getElementById('choix').children].find(b => b.textContent === w.p.c[w.p.ok]).click(); await att(); } VILLE.fermer(); VILLE.rue.lire(q); await att(); const apres = choix(); VILLE.fermer(); return { avant, apres, chemin }; });
  if (mi) ok(!mi.manque && mi.avant === 0 && mi.apres >= 2 && mi.chemin, 'la mission : rien à répondre avant d’avoir lu les plaques, le chemin est proposé, la question vient après (' + JSON.stringify(mi) + ')');
  // the three views
  for (const v of [0, 1, 2]) { await p.evaluate(v => { VILLE.vue(v); }, v); await p.waitForTimeout(700); const t = await p.evaluate(() => VILLE.etat.info.triangles); ok(t > 1000, 'vue ' + v + ' : ' + t + ' triangles dessinés'); if (CAPT) await p.screenshot({ path: CAPT + '/' + id + '-vue' + v + '.png' }); }
  await p.evaluate(() => VILLE.vue(2));
  // a car
  const a = await p.evaluate(async () => { const [x, z, c] = VILLE.rueLarge(); VILLE.poser(x, z, c); return [x, z]; }); await p.waitForTimeout(400);
  const bouton = await p.$('#auto:not([hidden]), #voiture:not([hidden])'); if (bouton) { await bouton.click().catch(() => {}); await p.waitForTimeout(1500); }
  const enAuto = await p.evaluate(() => VILLE.etat.enAuto); ok(!!enAuto, 'on monte en voiture dans une rue large');
  if (enAuto) { await p.keyboard.down('ArrowUp'); await p.waitForTimeout(3500); await p.keyboard.up('ArrowUp'); const e = await p.evaluate(() => [VILLE.etat.x, VILLE.etat.z]); ok(Math.hypot(e[0] - a[0], e[1] - a[1]) > 3, 'la voiture avance (' + Math.round(Math.hypot(e[0] - a[0], e[1] - a[1])) + ' m)'); if (CAPT) await p.screenshot({ path: CAPT + '/' + id + '-auto.png' }); }
  await b.close(); console.log(soucis.length ? soucis.length + ' souci(s) :\n' + soucis.join('\n') : 'Aucun souci à ' + id + '.'); process.exit(soucis.length ? 1 : 0);
})();
