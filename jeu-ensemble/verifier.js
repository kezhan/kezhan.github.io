// node jeu-ensemble/verifier.js : refait les comptes des morceaux (mesures pleines, notes de l'accord, canon, cycle), met le moteur à l'épreuve avec des joueurs inventés (juste, lent, qui s'arrête, qui se trompe, qui tapote), et relit les textes. Code 1 si quelque chose cloche.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), E = require('./morceaux.js'), Moteur = require('./moteur.js'), CH = require('../jeu-instruments/chansons.js');
let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('  ✗ ' + t); } }, pres = (a, b, e) => Math.abs(a - b) <= (e || 1e-6), pc = m => ((m % 12) + 12) % 12;

/* ---------- 1. les morceaux ---------- */
ok(E.L.length === 12, 'douze morceaux : ' + E.L.length); ok(new Set(E.L.map(m => m.pays)).size >= 7, 'au moins sept pays');
let forts = 0, dedans = 0;
E.L.forEach(m => {
  ok(m.parties.length === 4, m.id + ' : quatre parties'); ok(m.titre && m.pays && m.source && m.dit.length === 2 && fs.existsSync(path.join(R, m.source)), m.id + ' : fiche et source');
  ok(pres((m.duree - m.levee) / m.mesure % 1, 0) || pres((m.duree - m.levee + (m.id === 'jasmin' ? 0 : 0)) / m.mesure % 1, 1) || pres((m.duree) / m.mesure % 1, 0), m.id + ' : mesures entières');
  const c = CH.find(x => x.id === m.id); if (c) ok(JSON.stringify(c.notes) === JSON.stringify(m.air.map(x => [x.b, x.d, x.m])), m.id + ' : l’air est celui de la source');
  m.parties.forEach(p => {
    const ou = m.id + ', ' + p.id, tri = l => l.every((x, i) => !i || x.b >= l[i - 1].b);
    ok(p.notes.length > 3 && tri(p.notes), ou + ' : notes rangées');
    [['ordinateur', p.notes], ['facile', p.facile.notes], ['vrai', p.vrai.notes]].forEach(([q, l]) => { l.forEach((x, i) => { ok(x.b >= 0 && x.d > 0 && x.b + x.d <= m.duree + 1e-6, ou + ' ' + q + ' : dans le morceau, ' + x.b); if (i && !x.coup) ok(l[i - 1].b + l[i - 1].d <= x.b + 1e-6, ou + ' ' + q + ' : deux notes à la fois, ' + x.b); if (i) ok(x.b > l[i - 1].b, ou + ' ' + q + ' : même instant'); ok(x.coup || (x.m >= 36 && x.m <= 84), ou + ' : hauteur ' + x.m); }); });
    [p.facile, p.vrai].forEach((f, i) => { ok(f.touches.length >= 1 && f.touches.length <= 7, ou + ' : de une à sept touches'); f.notes.forEach(x => { const t = f.touches[x.k]; ok(t, ou + ' : touche ' + x.k); if (i && t && !x.coup && !x.acc) ok(t.nom === E.nom(x.m), ou + ' : la touche dit la note'); if (i && t && x.acc) ok(t.nom === E.nom(x.r), ou + ' : la touche dit l’accord'); }); });
    ok(p.facile.touches.length <= 2, ou + ' : deux touches au plus pour un petit'); ok(p.facile.notes.length <= p.vrai.notes.length, ou + ' : le facile a moins de notes');
    if (p.facile.aide.length) ok(p.facile.notes.length + p.facile.aide.length === p.notes.length, ou + ' : l’aide complète l’air');
  });
  if (m.rythme || m.canon) return;
  // les accords remplissent tout, sauf la levée et la pause de la fin ; basse et accompagnement prennent leurs notes dans l'accord
  let t = m.levee; m.accords.forEach(a => { ok(pres(a[0], t), m.id + ' : trou entre deux accords à ' + t); t = a[0] + a[1]; ok(a[3].includes(pc(a[2])), m.id + ' : la fondamentale est dans l’accord'); }); ok(m.duree - t < m.mesure, m.id + ' : accords jusqu’au bout, ' + t);
  const acc = x => m.accords.find(a => a[0] <= x.b + 1e-6 && x.b < a[0] + a[1] - 1e-6), [air, basse, rythme, gui] = m.parties;
  basse.notes.concat(basse.facile.notes).forEach(x => { const a = acc(x); ok(a && a[3].includes(pc(x.m)), m.id + ' : basse hors de l’accord à ' + x.b); ok(x.m >= 40 && x.m < 52, m.id + ' : basse grave ' + x.m); ok(a && x.b + x.d <= a[0] + a[1] + 1e-6, m.id + ' : la basse déborde l’accord'); });
  ok(pres(basse.notes.reduce((s, x) => s + x.d, 0), m.accords.reduce((s, a) => s + a[1], 0)), m.id + ' : la basse remplit les mesures');
  gui.notes.concat(gui.facile.notes).forEach(x => { const a = acc(x); ok(a && x.acc.every(h => a[3].map(pc).includes(pc(h))) && x.acc.length === a[3].length, m.id + ' : accord juste à ' + x.b); ok(x.acc[0] >= 55 && x.acc[x.acc.length - 1] <= 66, m.id + ' : accord au milieu'); });
  // chaque mesure a son premier temps
  for (let b = m.levee; b < m.duree - 1e-6; b += m.mesure) ok(rythme.notes.some(x => pres(x.b, b) && x.coup === 'boum') && rythme.facile.notes.some(x => pres(x.b, b)), m.id + ' : boum au premier temps ' + b);
  // l'air sur les premiers temps d'accord : le plus souvent une note de l'accord
  m.accords.forEach(a => { const x = air.notes.find(q => q.b <= a[0] + 1e-6 && a[0] < q.b + q.d - 1e-6); if (x) { forts++; if (a[3].map(pc).includes(pc(x.m))) dedans++; } });
});
ok(dedans / forts > 0.82, 'l’air tombe dans l’accord : ' + dedans + ' sur ' + forts); console.log('  l’air est dans l’accord au changement ' + dedans + ' fois sur ' + forts);
(function canon() {
  const m = E.un('canon'), v = m.parties.map(p => p.notes); v.forEach((l, i) => l.forEach((x, j) => ok(pres(x.b - 8 * i, v[0][j].b) && pc(x.m) === pc(v[0][j].m), 'canon : la voix ' + (i + 1) + ' répète la première')));
  // sur chaque temps, les voix qui sonnent ensemble : ni seconde ni triton sur le premier et le troisième temps
  let durs = 0; for (let b = 0; b < m.duree; b += 2) { const s = [...new Set(v.map(l => l.find(x => x.b <= b + 1e-6 && b < x.b + x.d - 1e-6)).filter(Boolean).map(x => pc(x.m)))]; if (s.some(a => ![0, 4, 7].includes(a))) durs++; } ok(durs === 0, 'canon : ' + durs + ' temps forts hors de do mi sol');
})();
(function cycle() {
  const m = E.un('agbadza'), l = id => m.parties.find(p => p.id === id).notes.filter(x => x.b < 6).map(x => x.b * 2).join(); ok(l('cloche') === '0,2,4,5,7,9,11' && l('mains') === '0,3,6,9' && l('kagan') === '1,2,4,5,7,8,10,11', 'agbadza : le cycle de douze');
  ok(m.parties.find(p => p.id === 'hochet').notes.slice(0, 11).map(x => x.coup).join(' ') === 'pa pa ti pa pa ti pa ti pa ti pa', 'agbadza : le hochet comme dans la source');
  const G = E.GONG; ok(G.gong.join() === '16' && G.kenong.every(x => x % 4 === 0) && G.kempul.join() === '6,10,14' && G.ketuk.every(x => x % 2 === 1), 'le cycle du gong : T W T N / T P T N / T P T N / T P T G');
  E.BASSES.forEach(b => ok(b.l.length === 8, 'basse ' + b.id));
})();

/* ---------- 2. le moteur ---------- */
// un orchestre d'essai : siege(s) = { p: partie, niveau, quand: (note, i) => retard en secondes ou null pour « jamais », touche } ; tics irréguliers, comme une vraie page
function essai(m, S, o) {
  o = o || {}; const M = new Moteur({ parties: m.parties.map(p => p.notes), sieges: S.map(s => { const f = m.parties[s.p][s.niveau || 'vrai']; return { partie: s.p, notes: f.notes, aide: f.aide }; }), tempo: m.tempo, debut: -m.mesure, fin: m.duree });
  let t = 10, k = 0, g = 7; const ev = [], al = () => (g = g * 16807 % 2147483647) / 2147483647, prevu = S.map(() => null); M.partir(t);
  while (!M.fini && t < 10 + (o.max || 400)) {
    M.tic(t).forEach(e => ev.push(Object.assign({ dit: t }, e)));
    S.forEach((s, i) => { const x = M.attend(i); if (!x) return; if (!prevu[i] || prevu[i].n !== x) { const d = s.quand(x, M.sieges[i].i); prevu[i] = { n: x, d, t: null }; } const q = prevu[i]; if (q.d === null) return; if (q.t === null && M.place(t) >= x.b + Math.min(0, q.d * M.v)) q.t = t + Math.max(0, q.d); if (q.t !== null && t >= q.t) { const r = M.toucher(i, s.touche ? s.touche(x) : x.k, t); if (r.ok) ev.push({ quoi: 'joue', p: s.p, n: x, t, main: true }); else if (r.faux) q.t = t + 0.25; } });
    if (o.chaque) o.chaque(M, t); t += 0.012 + al() * (k++ % 40 ? 0.02 : 0.085);
  }
  return { M, ev, duree: t - 10, joues: ev.filter(e => e.quoi === 'joue') };
}
E.L.forEach(m => {
  const seul = essai(m, []), s = m.tempo / 60; ok(seul.M.fini, m.id + ' : l’ordinateur finit seul');
  const total = m.parties.reduce((a, p) => a + p.notes.length, 0); ok(seul.joues.length === total, m.id + ' : toutes les notes, une fois (' + seul.joues.length + '/' + total + ')');
  const pire = Math.max(...seul.joues.map(e => Math.abs(e.t - (10 + (e.n.b + m.mesure) / s)))); ok(pire < 0.0006, m.id + ' : dérive ' + (pire * 1000).toFixed(3) + ' ms'); ok(seul.joues.every(e => e.t >= e.dit - 1e-9), m.id + ' : jamais programmé dans le passé');
  ok(seul.ev.filter(e => e.quoi === 'fin').length === total, m.id + ' : chaque note finit'); ok(!seul.M.vraiment(), m.id + ' : l’ordinateur seul ne vaut rien');
  ['facile', 'vrai'].forEach(niveau => m.parties.forEach((p, i) => {
    const h = essai(m, [{ p: i, niveau, quand: () => 0 }]), nb = m.parties.reduce((a, q, j) => a + (j === i ? q[niveau].notes.length + (q[niveau].aide || []).length : q.notes.length), 0);
    ok(h.M.fini && h.joues.length === nb && h.M.vraiment(), m.id + ', ' + p.id + ' ' + niveau + ' : un enfant juste finit (' + h.joues.length + '/' + nb + ')');
    ok(Math.abs(h.M.vitesse / m.tempo - 1) < 0.08, m.id + ', ' + p.id + ' ' + niveau + ' : le tempo tient, ' + h.M.vitesse.toFixed(0) + ' pour ' + m.tempo);
  }));
});
const F = E.un('frere_jacques');
(function attendre() {
  // l'enfant lent : 0,6 s de retard à chaque note
  let pireAvance = 0; const lent = essai(F, [{ p: 0, quand: () => 0.6 }], { chaque: (M, t) => { const x = M.attend(0); if (x) pireAvance = Math.max(pireAvance, (M.p - x.b) / M.v); } });
  ok(lent.M.fini && lent.M.vraiment(), 'l’enfant lent finit'); ok(pireAvance < 0.42, 'la musique ne s’enfuit pas : ' + pireAvance.toFixed(2) + ' s'); ok(lent.M.vitesse < F.tempo * 0.92, 'la musique ralentit : ' + lent.M.vitesse.toFixed(0));
  // il s'arrête quinze secondes au milieu
  let trous = []; const stop = essai(F, [{ p: 0, quand: (x, i) => i === 12 ? 15 : 0 }]); stop.joues.forEach((e, i) => { if (i) trous.push(e.t - stop.joues[i - 1].t); }); ok(stop.M.fini && Math.max(...trous) > 13, 'il s’arrête : la musique attend'); ok(stop.M.vitesse > F.tempo * 0.85, 'puis repart à sa vitesse, ' + stop.M.vitesse.toFixed(0));
  const apres = stop.joues.filter(e => e.n.b >= F.parties[0].vrai.notes[12].b && !e.main); ok(apres.length > 10, 'les autres reprennent après lui');
  // il ne joue plus jamais : rien ne file, puis l'ordinateur prend la place
  const parti = essai(F, [{ p: 0, quand: (x, i) => i < 5 ? 0 : null }], { max: 60, chaque: (M, t) => { if (t > 40 && !M.sieges[0].seul) M.seul(0, true); } }); ok(parti.M.fini && parti.duree > 30, 'il s’en va : l’ordinateur finit'); ok(!parti.M.vraiment(), 'et cela ne compte pas');
  const jamais = essai(F, [{ p: 0, quand: () => null }], { max: 30 }); ok(!jamais.M.fini && jamais.M.p < 1.2, 'personne ne joue : on reste au début, ' + jamais.M.p.toFixed(2));
  // il se trompe de touche : trois fois de suite, puis tout va ; la musique n'est pas coupée
  const faux = essai(F, [{ p: 0, quand: () => 0, touche: x => (x.k + 1) % 6 }]); ok(faux.M.fini && !faux.M.vraiment(), 'il se trompe toujours : on finit quand même, sans points');
  const parfois = essai(F, [{ p: 0, quand: () => 0, touche: (() => { let i = 0; return x => i++ % 6 === 5 ? (x.k + 1) % 6 : x.k; })() }]); ok(parfois.M.fini && parfois.M.vraiment(), 'une erreur par-ci par-là : le morceau est joué');
  // il va vite : la musique suit un peu, sans s'emballer
  const vite = essai(F, [{ p: 0, quand: () => -0.15 }]); ok(vite.M.fini && vite.M.vitesse <= F.tempo * 1.26, 'en avance : ' + vite.M.vitesse.toFixed(0));
  // il tapote sans arrêt
  const M = new Moteur({ parties: F.parties.map(p => p.notes), sieges: [{ partie: 0, notes: F.parties[0].facile.notes, aide: F.parties[0].facile.aide }], tempo: 100, debut: -4, fin: 32 }); let t = 0; M.partir(0); while (!M.fini && t < 60) { M.tic(t); M.toucher(0, 0, t); t += 0.07; } ok(M.fini && t > 12 && !M.vraiment(), 'tapoter partout ne vaut rien, en ' + t.toFixed(0) + ' s');
  // deux, puis quatre joueurs, le plus lent mène
  const deux = essai(F, [{ p: 0, quand: () => 0.05 }, { p: 1, niveau: 'facile', quand: () => 0.4 }]); ok(deux.M.fini && deux.M.vraiment(), 'à deux, avec un petit en retard');
  const quatre = essai(E.un('canon'), [0, 1, 2, 3].map(p => ({ p, niveau: p % 2 ? 'facile' : 'vrai', quand: (x, i) => (i * 7 + p * 3) % 5 * 0.06 }))); ok(quatre.M.fini && quatre.M.vraiment(), 'à quatre, en canon');
  ok(quatre.joues.every((e, i, l) => !l.slice(0, i).some(q => q.p === e.p && q.n === e.n)), 'aucune note jouée deux fois');
})();
(function chef() {
  function bat(ecart, nb) { const l = []; for (let b = -4; b < 32; b++) l.push({ b, d: 1 }); const M = new Moteur({ parties: F.parties.map(p => p.notes), sieges: [{ partie: -1, notes: l, chef: true }], tempo: 100, debut: -4, fin: 32, min: 0.4, max: 2 }); let t = 0, p = 1, i = 0; M.partir(0); const ev = []; while (!M.fini && t < 90) { M.tic(t).forEach(e => ev.push(e)); if (i < nb && t >= p) { M.toucher(0, null, t); p += typeof ecart === 'function' ? ecart(i) : ecart; i++; } t += 0.016; } return { M, t, ev }; }
  const l = bat(0.9, 99), r = bat(0.45, 99); ok(l.M.fini && l.M.vitesse < 74, 'le chef bat lentement : ' + l.M.vitesse.toFixed(0)); ok(r.M.fini && r.M.vitesse > 120, 'le chef bat vite : ' + r.M.vitesse.toFixed(0)); ok(r.t < l.t * 0.62, 'et cela s’entend');
  const h = bat(0.6, 99); { let av = 0; const m = bat(i => { const e = ((i * 7919) % 13 - 6) / 6 * 0.09, d = 0.6 + e - av; av = e; return d; }, 99); ok(m.M.fini && Math.abs(m.M.vitesse / h.M.vitesse - 1) < 0.15, 'sa main tremble de 90 ms : le tempo tient, ' + m.M.vitesse.toFixed(0) + ' pour ' + h.M.vitesse.toFixed(0)); }
  for (const [a, b] of [[0.56, 0.38], [0.6, 0.33], [0.4, 0.8], [0.5, 0.42]]) { const x = bat(i => i < 10 ? a : b, 20), y = x.M.vitesse; ok(Math.abs(y * b / 60 - 1) < 0.12, 'le chef passe d’un coup de ' + a + ' à ' + b + ' s : ' + y.toFixed(0) + ' pour ' + (60 / b).toFixed(0)); }
  const s = bat(0.6, 12); ok(!s.M.fini && s.M.p < 9.2, 'le chef s’arrête : l’orchestre aussi, à ' + s.M.p.toFixed(1)); const c = bat(i => i < 16 ? 0.6 : 0.6 + (i - 16) * 0.05, 99); ok(c.M.fini && c.M.vitesse < 70, 'il ralentit peu à peu : ' + c.M.vitesse.toFixed(0));
})();

/* ---------- 3. les textes, et ce qui sort ---------- */
if (fs.existsSync(path.join(__dirname, 'textes.js'))) {
  const T = require('./textes.js'), mots = JSON.stringify(T); let nb = 0;
  (function lire(x, ou) { if (typeof x === 'string') { nb++; ok(!/undefined|NaN|null|\bouai|\s{2}| ,| \.(?!\.)|'/.test(x), ou + ' : ' + x.slice(0, 60)); ok(x.length < 330, ou + ' : trop long, ' + x.length); ok(!/\b(nul|raté|faux !|perdu)\b/i.test(x), ou + ' : un reproche ? ' + x.slice(0, 60)); ok(!/[«][^»]*$/.test(x), ou + ' : guillemet ouvert'); } else if (Array.isArray(x)) x.forEach((y, i) => lire(y, ou + '.' + i)); else if (x && typeof x === 'object') Object.keys(x).forEach(k => { if (!/^(va|id|c)$/.test(k)) lire(x[k], ou + '.' + k); }); })({ textes: T.textes, labos: T.LABOS, histoires: T.HISTOIRES, instruments: T.INSTRUMENTS, monde: { titre: T.MONDE.titre, dit: T.MONDE.dit, voyage: T.MONDE.voyage, lieux: T.MONDE.lieux.map(({ inst, son, ...x }) => ({ ...x, montre: 0, lieu: 0, morceau: 0, gens: x.gens.map(({ inst, son, motif, ...g }) => g) })) } }, ''); console.log('  ' + nb + ' phrases relues');
  { const w = { Dessins: {} }; new Function('window', fs.readFileSync(path.join(R, 'jeu-ensemble/dessins-histoires.js'), 'utf8'))(w); (T.HISTOIRES || []).forEach(h => { const s = w.Dessins.histoire(h.id); ok(s.length > 1500 && !/undefined|NaN/.test(s), h.id + ' : son image'); ok(/class="q"/.test(s) && /class="a/.test(s), h.id + ' : une image pour la question, une pour la réponse'); }); }
  (T.HISTOIRES || []).forEach(h => { ok(h.q && h.choix.length === 3 && h.dit.length === 2 && h.dit[0].length <= 170, h.id + ' : histoire entière, ' + h.dit[0].length); ok(h.essai && h.essai.length === 2, h.id + ' : un essai à la maison'); ok(!h.va || fs.existsSync(path.join(R, h.va[0].replace('../', '').replace(/#.*/, '').replace(/\/$/, '/index.html'))), h.id + ' : lien ' + h.va); if (h.va && h.va[0].includes('#')) { const f = h.va[0].split('#'), src = fs.readdirSync(path.join(R, f[0].replace('../', ''))).filter(x => /\.js$/.test(x)).map(x => fs.readFileSync(path.join(R, f[0].replace('../', ''), x), 'utf8')).join(''); ok(src.includes("'" + f[1] + "'") || src.includes(f[1] + ':'), h.id + ' : ' + h.va[0]); } });
  // le voyage des instruments : chaque endroit est entier, chaque instrument se dessine, sonne et dit son secret
  const dess = fs.readFileSync(path.join(__dirname, 'dessins.js'), 'utf8') + fs.readFileSync(path.join(__dirname, 'dessins-monde.js'), 'utf8'), sons = fs.readFileSync(path.join(__dirname, 'son.js'), 'utf8'), dessine = i => new RegExp('\\bI\\.' + i + ' = |\\n    ' + i + ': function \\(e\\)').test(dess);
  ok(T.MONDE.lieux.length === 5 && new Set(T.MONDE.lieux.map(x => x.id)).size === 5, 'cinq endroits');
  T.MONDE.lieux.forEach(x => { ok(x.q && x.choix.length === 3 && new Set(x.choix).size === 3 && x.dit.length === 2 && x.dit[0].length <= 90 && x.essai.length === 2, x.id + ' : question, trois choix, réponse, essai'); ok(Math.abs(x.ou[0]) <= 180 && x.ou[1] > -56 && x.ou[1] < 75, x.id + ' : sur la carte'); ok(!x.va || x.va === 'gong' || E.un(x.va), x.id + ' : on joue ' + x.va); ok(!x.lieu || new RegExp('\\b' + x.lieu + ': \\{ (marge: [\\d.]+, )?fond').test(dess), x.id + ' : son décor'); ok(x.gens.length >= 4 && x.gens.length <= 5, x.id + ' : quatre ou cinq musiciens');
    x.gens.forEach(g => { ok(dessine(g.inst), g.inst + ' : dessiné'); ok(g.motif ? g.motif.length && g.motif.every(n => n.coup || n.m) : E.un(x.morceau).parties[g.partie], x.id + ', ' + g.inst + ' : il a quelque chose à jouer'); ok(g.secret.length === 2 && g.secret[0].length <= 60 && g.fiche.length >= 1 && g.fiche.length <= 3 && g.fiche.every(f => f.length === 2 && f[0].length <= 20), g.inst + ' : son secret et sa fiche'); }); });
  E.L.forEach(m => [m, ...(m.orchestres || []).map((o, k) => E.avec(m, k))].forEach(q => q.parties.forEach((p, i) => { ok(dessine(p.inst) && new RegExp('\\b' + p.inst + ': [\\d.]+').test(sons), m.id + ' : ' + p.inst + ' se dessine et sonne'); ok(p.notes === m.parties[i].notes, m.id + ' : changer d’instrument ne change pas les notes'); })));
  const src = fs.readFileSync(path.join(R, 'outils-jeux/sources.md'), 'utf8'), sec = src.split(/^## /m).find(s => /`jeu-ensemble`/.test(s.split('\n')[0])) || ''; ok(sec.length > 1500, 'la section des sources'); (T.HISTOIRES || []).forEach(h => ok(sec.includes('`' + h.id + '`'), 'source de l’histoire ' + h.id)); T.MONDE.lieux.forEach(x => ok(sec.includes('`pays-' + x.id + '`'), 'source du voyage ' + x.id)); E.L.forEach(m => ok(sec.includes('`' + m.id + '`'), 'source du morceau ' + m.id));
}
const code = fs.readdirSync(__dirname).filter(f => /\.(js|html|css)$/.test(f) && f !== 'verifier.js').map(f => fs.readFileSync(path.join(__dirname, f), 'utf8').replace(/\/\*[\s\S]*?\*\//g, '').replace(/^\s*\/\/.*$/gm, '')).join('\n');
ok(!/https?:\/\/(?!www\.w3\.org)/.test(code), 'rien ne vient d’ailleurs'); ok(!/MediaRecorder|fetch\(|XMLHttp|sendBeacon|WebSocket|RTCPeer/.test(code), 'rien n’est enregistré ni envoyé');
console.log((ko ? '✗ ' : '✓ ') + 'Jouer ensemble : ' + n + ' contrôles, ' + ko + ' défaut(s)'); process.exit(ko ? 1 : 0);
