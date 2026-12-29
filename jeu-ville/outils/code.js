#!/usr/bin/env node
/* The highway code of the open city, without a browser: prices and deposits, the careful driver's notebook, every lesson in both cities, driven well (won), badly (stopped, for the right reason), and the ride of the little ones.
 *   node jeu-ville/outils/code.js        a few seconds. Exit code 1 if anything is wrong. */
'use strict';
const fs = require('fs'), path = require('path'), zlib = require('zlib'), D = path.join(__dirname, '..'); let n = 0, soucis = 0;
const ok = (v, t) => { n++; if (!v) { soucis++; console.log('  ! ' + t); } return v; };
(async () => {
  const C = await import('file://' + path.join(D, 'code.js')), T = await import('file://' + path.join(D, 'lecons.js')), { lire, Sol } = await import('file://' + path.join(D, 'sol.js')), IDS = ['arret', 'feu', 'zebre', 'stop', 'cedez', 'droite', 'trente', 'sens', 'velo', 'distance'];
  // ---- money
  const payantes = Object.keys(C.VEHICULES).filter(k => C.VEHICULES[k].prix);
  payantes.forEach(k => { const v = C.VEHICULES[k]; for (let p = 0; p <= 12; p++) { const t = C.tarif(k, p, false); ok(t.ok === (p >= v.prix + v.gage) && (!t.ok || t.pendant >= 0) && (t.ok ? !t.manque : p + t.manque === v.prix + v.gage), k + ' à ' + p + ' points'); } ok(C.tarif(k, 0, true).ok && !C.tarif(k, 0, true).prix && !C.tarif(k, 0, true).gage, k + ' : la première n’est pas gratuite'); ok(!C.tarif(k, null, false).ok && !C.tarif(k, null, true).ok, k + ' sans joueur'); ok(v.gage > C.GARDE - 1, k + ' : on garderait plus que la caution'); });
  ok([null, 0, 9].every(p => C.tarif('ecole', p, false).ok && !C.tarif('ecole', p, false).prix && !C.tarif('ecole', p, false).gage), 'la voiture-école doit rester gratuite');
  { const c = C.carnet(); ok(c.garde(5) === 0, 'rien à garder sans faute'); for (let i = 0; i < 8; i++) c.faute('feu'); ok(c.garde(5) === 3 && c.garde(2) === 2, 'on garde trop'); c.roule(C.RATTRAPE - 1); ok(c.fautes.length === 8, 'rattrapé trop tôt'); c.roule(1); ok(c.fautes.length === 7, 'pas rattrapé'); ok(c.reussi('feu') && !c.fautes.length && c.garde(5) === 0, 'une leçon réussie efface'); ok(C.carnet(['stop']).garde(5) === 1, 'le carnet repris oublie'); }
  ok(Math.abs(C.freinage(50, 7) / C.freinage(25, 7) - 4) < 1e-9, 'deux fois plus vite, quatre fois plus long');
  // ---- the words
  IDS.forEach(i => ok(T.LECONS.some(l => l.id === i), 'pas de texte pour ' + i)); ok(T.LECONS.length === IDS.length, 'une leçon en trop'); Object.keys(C.VEHICULES).forEach(k => ok(T.VOITURES[k], 'pas de nom pour ' + k));
  { const vus = new Set(); T.QUESTIONS_CODE.forEach(q => { ok(!vus.has(q.i), 'deux fois ' + q.i); vus.add(q.i); ok(q.ok.length && q.ok.length < q.c.length && q.ok.every(k => k < q.c.length) && q.r && q.src, 'question ' + q.i); }); ['fr', 'lu'].forEach(p => { const s = T.serie(p, {}, 5); ok(s.length === 5 && new Set(s.map(q => q.i)).size === 5 && s.every(q => !q.pays || q.pays === p), 'série ' + p); }); ok(T.QUESTIONS_CODE.filter(q => q.pays === 'fr').length >= 3 && T.QUESTIONS_CODE.filter(q => q.pays === 'lu').length >= 3, 'France et Luxembourg'); }
  // ---- a driver who stays in the lane. soin: careful or not
  const conduire = (id, L, pays, soin, V = 'petite') => {
    const c = C.VEHICULES[V], sc = C.scene(id, L, pays, c.L), m = { s: 2, d: 0, v: 0, cl: '' }, dits = new Set(); let t = 0;
    for (; t < 180; t += .05) {
      const reste = L.ligne - m.s - c.L; let but = soin === 'vite' ? 13.5 : 8.5, li = null; if (soin === true) {
        if (id === 'feu' && sc.feu !== 'vert') li = reste; if (id === 'stop' && !(sc.arrete && sc.autre.passe)) li = reste; if ((id === 'cedez' || id === 'droite') && !sc.autre.passe) li = reste; if (id === 'zebre' && (sc.pieton.la || !sc.pieton.part)) li = reste; if (id === 'trente' && reste < 25) but = 7.5; if (id === 'sens' && reste < 32) m.cl = L.cl;
        if (id === 'distance') but = Math.min(8.5, Math.max(0, ((sc.ecartM || 9) - 3) / 2.1)); if (id === 'velo') { const g = sc.velo.s - m.s; m.d += C.borne((g < 26 && g > -9 ? -1.5 : 0) - m.d, -.08, .08); if (g < 26) but = 8; } } else if (soin === 'patient') { but = Math.min(8, Math.max(0, (sc.velo.s - m.s - 7) / 1.2)); }
      if (li !== null) but = Math.min(but, li > .7 ? Math.sqrt(2 * 2.4 * Math.max(0, li - .6)) : 0);
      m.v += C.borne(but - m.v, -c.f * .05, c.a * .05); m.s += m.v * .05; if (soin === 'interdit' && m.s > L.ligne + 6) m.interdit = (m.interdit || 0) + m.v * .05; const r = sc.pas(.05, m); if (r.dit) { dits.add(r.dit); ok(T.DITS[r.dit], 'pas de texte pour « ' + r.dit + ' »'); } if (r.faute) { ok(T.FAUTES[r.faute], 'pas de texte pour la faute ' + r.faute); return { faute: r.faute, dits, t }; } if (r.gagne) return { gagne: true, dits, t };
    } return { rien: true, t };
  };
  for (const id of ['luxembourg', 'paris']) {
    const b = zlib.gunzipSync(fs.readFileSync(D + '/villes/' + id + '.bin.gz')), v = lire(b.buffer.slice(b.byteOffset, b.byteOffset + b.length)), S = Sol(v), R = C.reseau(v, JSON.parse(fs.readFileSync(D + '/villes/' + id + '-code.json'))), s = C.sites(R, S), pays = id === 'paris' ? 'fr' : 'lu', dit = t => id + ' : ' + t;
    for (const k of IDS) {
      const L = s[k]; if (!ok(L, dit('pas de lieu pour ' + k))) continue; ok(L.fin > L.ligne && L.fin <= L.voie.L && L.ligne >= 20, dit(k + ' : lieu mal fait')); let mur = 0; for (let m = 0; m < L.fin; m += 2) { const a = L.voie.a(m); if (!S.passe(a[0], a[1], undefined, a[0], a[1], .95)) mur++; } ok(!mur, dit(k + ' : un mur sur la voie'));
      if (k === 'arret') continue; for (const V of ['petite', 'camionnette', 'velo', 'electrique']) { const r = conduire(k, L, pays, true, V); ok(r.gagne, dit(k + ' bien conduit en ' + V + ' : ' + (r.faute || 'sans fin'))); ok(r.t < 100, dit(k + ' : trop long')); }
      const r = conduire(k, L, pays, 'vite'), F = { sens: 'clignotant' }; ok(r.faute === (F[k] || k), dit(k + ' mal conduit : ' + (r.faute || 'gagné')));
    }
    ok(conduire('velo', s.velo, pays, 'patient').gagne, dit('rester derrière le vélo doit suffire')); ok(conduire('sens', s.sens, pays, 'interdit').faute === 'sens', dit('le sens interdit ne dit rien')); ok(!R.permis(...(() => { const a = s.sens.interdit.a(6), q = R.proche(a[0], a[1]), c = q.r.li.a(q.s)[2]; return [q.r.i, Math.cos(c - a[2]) > 0 ? 1 : -1]; })()), dit('le sens interdit n’en est pas un, en vrai'));
    if (pays === 'lu') { const juste = d => { const o = C.scene('velo', s.velo, 'lu', 1.9), f = C.scene('velo', s.velo, 'fr', 1.9), m = { s: 34, d, v: 8, cl: '' }; return [o.pas(.01, m).faute, f.pas(.01, m).faute]; }; const [l, f] = juste(-.85); ok(l === 'velo' && !f, 'à 1,15 m : bien en France, trop près au Luxembourg'); }
    // braking, twice
    { const f = [0, 1].map(k => { const o = C.essaiFrein(s.arret, k), m = { s: 2, v: 0, frein: false }; let r = {}; for (let t = 0; t < 60 && !r.fini; t += .02) { m.frein = !!o.ballon && t - o.ballonT > .7; m.v = m.frein ? Math.max(0, m.v - 7 * .02) : Math.min(o.but, m.v + 3 * .02); m.s += m.v * .02; r = o.pas(.02, m); if (r.ballon) o.ballonT = t; } return r.fini; }); ok(f[0] && f[1] && Math.abs(f[1].long / f[0].long - 4) < .4, dit('freinage : ' + JSON.stringify(f))); }
    // stations and ways
    const st = C.stations(R, S); ok(st.length >= 4, dit(st.length + ' stations')); st.forEach(q => { ok(S.case_(q.x, q.z) === 1 && S.case_(q.voie[0], q.voie[1]) === 2, dit('station mal posée')); st.forEach(w => { if (w === q) return; const i = C.itineraire(R, q.voie, w.voie); ok(i && i.L > 40, dit('pas de chemin de ' + q.nom + ' à ' + w.nom)); }); });
    // the ride of the little ones: a good watcher, a silent one, one who says anything
    for (const q of st) { const B = C.balade(R, S, [q.x, q.z], () => .7); if (!ok(B && B.faits.length >= 3 && B.faits.some(f => f.quoi === 'feu') && B.faits.some(f => f.quoi === 'pieton'), dit('pas de balade'))) continue; for (const sorte of ['bon', 'muet', 'faux']) { const o = C.copilote(B); let t = 0, rappels = 0, mal = 0; for (; t < 400 && !o.fini; t += .05) { const r = o.pas(.05); if (r.rappel) rappels++; const f = B.faits[o.k]; if (f && !o.vu && o.s > f.s - 1) mal++; if (o.demande && sorte !== 'muet') { if (sorte === 'faux') ok(o.dis(o.demande === 'vert' ? 'rouge' : 'vert') === false, 'faux'); ok(o.dis(o.demande) === true, 'bon'); } } ok(!mal, dit('la voiture passe sans son copilote')); if (sorte === 'muet') ok(!o.fini && rappels > 5, dit('elle doit attendre et le redire')); else ok(o.fini && t < 260 && o.bravo >= B.faits.length, dit('balade sans fin (' + sorte + ', ' + Math.round(t) + ' s)')); } }
    console.log(id + ' : ' + Object.keys(s).length + ' leçons, ' + st.length + ' stations');
  }
  console.log(n + ' vérifications, ' + soucis + ' souci(s).'); process.exit(soucis ? 1 : 0);
})();
