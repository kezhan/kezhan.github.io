#!/usr/bin/env node
// node outils/ecouter.js : fabrique les sons du jeu hors ligne (OfflineAudioContext, dans Chromium) et les mesure, sans haut-parleur.
// Aucun son muet, aucun qui sature, tous les timbres à peu près aussi forts, la bonne hauteur (autocorrélation), le doux bien plus doux que le fort.
'use strict';
var path = require('path'), chromium = require('playwright').chromium;
(async function () {
  var nav = await chromium.launch(), page = await nav.newPage(), echecs = 0, n = 0;
  await page.addScriptTag({ path: path.join(__dirname, '..', 'donnees.js') }); await page.addScriptTag({ path: path.join(__dirname, '..', 'sons.js') });
  var r = await page.evaluate(async function () {
    var M = Melodies, S = Sons, SR = 44100, res = [];
    async function rendu(duree, f) { var c = new OfflineAudioContext(1, Math.ceil(SR * duree), SR), t = S.table(c); f(c, t.entree); return (await c.startRendering()).getChannelData(0); }
    function mesure(d, a, b) { var p = 0, s = 0, i, m = 0; a = Math.floor((a || 0) * SR); b = Math.min(d.length, Math.floor((b || d.length / SR) * SR)); for (i = a; i < b; i++) { p = Math.max(p, Math.abs(d[i])); s += d[i] * d[i]; m += d[i]; } return { crete: p, eff: Math.sqrt(s / (b - a)), continu: Math.abs(m / (b - a)), nan: !isFinite(s) }; }
    function hauteur(d, f) {        // la période la plus ressemblante autour de la note attendue (à un ton près), en cents d'écart
      var a = Math.floor(0.12 * SR), N = 4096, mieux = -2, q = 0, per = SR / f, k, i, x, e1, e2, v = [];
      for (k = Math.floor(per * 0.88); k <= Math.ceil(per * 1.13); k++) { x = e1 = e2 = 0; for (i = 0; i < N; i++) { x += d[a + i] * d[a + i + k]; e1 += d[a + i] * d[a + i]; e2 += d[a + i + k] * d[a + i + k]; } x /= Math.sqrt(e1 * e2) || 1; v[k] = x; if (x > mieux) { mieux = x; q = k; } }
      var g = v[q - 1], h = v[q + 1], fin = g !== undefined && h !== undefined ? q + 0.5 * (g - h) / (g - 2 * mieux + h) : q; return { cents: 1200 * Math.log2(SR / fin / f), r: mieux };
    }
    for (var tb of M.TIMBRES) for (var m of [48, 60, 72, 84]) { var d = await rendu(1.2, function (c, o) { S.note(c, o, tb, m, 0.01, 0.6, 0.8); }), h = hauteur(d, S.freq(m)); res.push(Object.assign({ quoi: tb + ' ' + m, sorte: 'note', cents: h.cents, r: h.r }, mesure(d, 0, 0.6))); }
    for (var e of Object.keys(S.EFFETS)) res.push(Object.assign({ quoi: 'effet ' + e, sorte: 'effet' }, mesure(await rendu(1.5, function (c, o) { S.EFFETS[e](c, o, 0.01); }))));
    function air(c, o, a, bpm, tb, vol) { var t = 0.02; a.forEach(function (x) { if (x.m !== null) S.note(c, o, tb, x.m, t, x.d * 60 / bpm, vol * 0.8); t += x.d * 60 / bpm; }); }
    function sous(c, o, nom, dur, bpm) { for (var t = 0; t < dur; t += 4) M.ACCOMP[nom].pas.forEach(function (p) { p[0].forEach(function (z) { S.note(c, o, 'guitare', z, 0.02 + (t + p[1]) * 60 / bpm, p[2] * 60 / bpm, 0.55); }); }); }
    var R = M.RITOURNELLE; res.push(Object.assign({ quoi: 'la ritournelle et sa basse', sorte: 'air' }, mesure(await rendu(22, function (c, o) { air(c, o, R.notes, R.bpm, 'boite', 1); var t = 0.02; R.basse.forEach(function (x) { S.note(c, o, 'boite', x.m, t, x.d * 60 / R.bpm, 0.55); t += x.d * 60 / R.bpm; }); }))));
    // le pire cas de l'atelier : le plus vite, toutes les notes, chaque timbre avec chaque accompagnement
    var plein = M.air('do+ la sol mi ré do do+ la'); for (tb of M.TIMBRES) for (var ac of Object.keys(M.ACCOMP)) res.push(Object.assign({ quoi: 'atelier ' + tb + ' + ' + ac, sorte: 'air' }, mesure(await rendu(3, function (c, o) { air(c, o, plein, 220, tb, 1); sous(c, o, ac, 8, 220); }))));
    var p = M.air('sol mi sol mi la sol mi:2'), force = []; for (tb of ['boite', 'accordeon', 'xylo']) { var fo = mesure(await rendu(4, function (c, o) { air(c, o, p, 132, tb, M.FORT); })), dx = mesure(await rendu(4, function (c, o) { air(c, o, p, 132, tb, M.DOUX); })); force.push({ quoi: 'fort et doux, ' + tb, db: 20 * Math.log10(fo.eff / dx.eff), doux: dx.eff }); }
    return { res: res, force: force };
  });
  function ok(v, t) { n++; if (!v) { echecs++; console.log('  ✗ ' + t); } }
  var ref = r.res.filter(function (x) { return x.sorte === 'note'; }).map(function (x) { return x.eff; }).sort(function (a, b) { return a - b; }); ref = ref[Math.floor(ref.length / 2)];
  r.res.forEach(function (x) {
    console.log(x.quoi.padEnd(34) + ' crête ' + x.crete.toFixed(2) + '   efficace ' + x.eff.toFixed(3) + (x.sorte === 'note' ? '   justesse ' + x.cents.toFixed(0) + ' cents' : ''));
    ok(!x.nan && x.crete < 0.95, x.quoi + ' : sature (' + x.crete.toFixed(2) + ')'); ok(x.crete > 0.03 && x.eff > (x.sorte === 'effet' ? 0.001 : 0.012), x.quoi + ' : presque muet'); ok(x.continu < 0.01, x.quoi + ' : composante continue');
    if (x.sorte === 'note') { ok(Math.abs(x.cents) < 15 && x.r > 0.8, x.quoi + ' : sonne faux (' + x.cents.toFixed(1) + ' cents, r ' + x.r.toFixed(2) + ')'); ok(Math.abs(20 * Math.log10(x.eff / ref)) < 9, x.quoi + ' : trop fort ou trop faible par rapport aux autres'); }
  });
  r.force.forEach(function (x) { console.log(x.quoi.padEnd(34) + ' écart ' + x.db.toFixed(1) + ' dB'); ok(x.db > 11, x.quoi + ' : écart trop faible'); ok(x.doux > 0.004, x.quoi + ' : le doux est inaudible'); });
  await nav.close(); console.log(echecs ? echecs + ' problème(s)' : 'Tous les sons sont bons : ' + n + ' contrôles'); process.exit(echecs ? 1 : 0);
})();
