// node jeu-regards/verifier.js : les douze regards et les six airs joués sans écran (la solution, puis le doigt au hasard), les textes, les vraies œuvres, le tableau libre, les sources. Quelques secondes.
'use strict';
const fs = require('fs'), path = require('path'), P = require('./pomme.js'), G = require('./regards.js'), R = require('./airs.js'), N = require('./donnees.js'), V = require('./vraies.js'), T = require('./tableau.js'), C = require('./camille.js'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), bon = t => typeof t === 'string' && t.length > 0 && !/NaN|undefined|null|Infinity|\[object/.test(t), phrase = (t, x, max) => ok(bon(t) && !/'|  /.test(t) && t.length <= max, x + ' : ' + (t && t.length) + ' « ' + t + ' »');
const TOUS = N.L.concat(N.M), racine = f => path.join(__dirname, '..', f);

/* ---------- les fiches ---------- */
ok(N.L.length === 12 && N.M.length === 6 && new Set(TOUS.map(q => q.id)).size === 18, 'douze regards et six airs'); ok(Object.keys(G.MODELES).sort().join() === N.L.map(q => q.id).sort().join() && Object.keys(R.MODELES).join() === N.M.map(q => q.id).join(), 'à chaque fiche son geste');
['Argentine', 'Australie', 'Égypte', 'Chine', 'Iran', 'Japon', 'Gabon', 'Italie', 'France'].forEach(p => ok(N.L.some(q => q.ou === p), 'le monde entier : ' + p)); ok(N.L.filter(q => /Italie|France|Pays-Bas/.test(q.ou)).length <= 6, 'pas seulement l’Europe');
const musee = require('../jeu-musee/oeuvres.js');
TOUS.forEach(q => {
  phrase(q.nom, q.id, 26); phrase(q.court, q.id, 17); phrase(q.dit, q.id, 105); phrase(q.bravo, q.id, 105); phrase(q.avant, q.id, 50); phrase(q.apres, q.id, 52); phrase(q.pourquoi, q.id, 340); ok(/^#[0-9a-f]{6}$/.test(q.ton) && q.niv >= 3 && q.niv <= 10, q.id + ' : couleur et niveau');
  if (N.L.includes(q)) { phrase(q.ou, q.id, 12); phrase(q.quand, q.id, 30); ok(q.vraies && q.vraies.length, q.id + ' : une vraie œuvre'); ok(bon(N.PROCHES[q.id]) && N.PROCHES[q.id].split(' ').every(k => N.un(k) && k !== q.id), q.id + ' : regards trop proches'); }
  (q.vraies || []).forEach(id => ok(V[id], q.id + ' : image ' + id)); const l = q.lien; ok(l && fs.existsSync(racine(/\.html$/.test(l[0]) ? l[0] : l[0] + '/index.html')), q.id + ' : lien ' + l[0]); phrase(l[2], q.id, 42); if (l[1]) ok(l[0] === 'jeu-musee' && musee.un(l[1]), q.id + ' : l’œuvre ' + l[1] + ' au musée');
  ok(fs.existsSync(path.join(__dirname, 'vignettes', q.id + '.webp')) && fs.statSync(path.join(__dirname, 'vignettes', q.id + '.webp')).size < 60e3, q.id + ' : vignette');
});
ok(fs.readdirSync(path.join(__dirname, 'vignettes')).length === 18, 'une vignette par cadre'); ok(/Picasso/.test(N.un('plusieurs').pourquoi) && /protégés/.test(N.un('plusieurs').pourquoi), 'les œuvres encore protégées sont dites');

/* ---------- une toile sans écran : elle vérifie seulement que tout nombre est un nombre ---------- */
let traits = 0;
function crayon() { const v = {}, nul = () => {}; return new Proxy(v, { get(o, k) { if (k in o) return o[k]; if (/^create(Linear|Radial|Conic)Gradient$/.test(k)) return (...a) => { ok(a.every(Number.isFinite), k + ' ' + a); return { addColorStop: (p, c) => ok(p >= 0 && p <= 1 && bon(c), 'dégradé ' + p + ' ' + c) }; }; if (k === 'createPattern') return () => ({ setTransform: nul }); if (k === 'createImageData') return (l, h) => ({ data: new Uint8ClampedArray(l * h * 4), width: l, height: h }); if (k === 'getImageData') return (x, y, l, h) => ({ data: new Uint8ClampedArray(l * h * 4), width: l, height: h }); if (k === 'measureText') return () => ({ width: 10 }); if (k === 'canvas') return { width: 720, height: 600 }; if (typeof k === 'symbol') return undefined; return (...a) => { traits++; if (a.some(x => typeof x === 'number' && !Number.isFinite(x))) ok(false, 'dessin : ' + k + ' ' + a); }; }, set(o, k, w) { if (typeof w === 'number' && !Number.isFinite(w) || typeof w === 'string' && !bon(w)) ok(false, 'dessin : ' + k + ' = ' + w); o[k] = w; return true; } }); }
const toile = (l, h) => { const c = crayon(); return { width: l, height: h, getContext: () => c }; };
function monde(g, x) {
  let h = 0; const A = { toile, alea: P.alea(g), bruit: b => ok(/^(goutte|papier|souffle|tampon|non|juste)$/.test(b), x + ' : bruit ' + b), dire: (t, u, a) => { phrase(t, x, 118); ok(/^(content|cherche|oh|bravo)$/.test(u), x + ' : humeur ' + u); ok(a === undefined || a >= 0 && a < 40, x + ' : attente ' + a); A.dits++; }, dits: 0,
    joue: l => { ok(l.length > 0 && l.every(q => Number.isFinite(q.t) && q.t >= -0.2 && (q.b ? /^(tambour|clave|balai)$/.test(q.b) : q.m >= 30 && q.m <= 100 && q.d > 0 && q.v > 0 && q.v <= 1 && /^(boite|flute|xylo|guitare|accordeon)$/.test(q.s))), x + ' : notes'); return l.reduce((m, q) => Math.max(m, q.t + (q.d || 0.1)), 0); }, temps: () => 0.5, horloge: () => h += 0.4 }; return A;
}
function etat(q, m, x) {
  const c = crayon(), t = traits; m.peins(c); ok(traits > t, x + ' : rien de peint'); const z = m.zones ? m.zones() : [], b = m.boutons(); ok(m.avance >= 0 && m.avance <= 1, x + ' : avance ' + m.avance); b.forEach(k => phrase(k.nom, x, 26)); ok(new Set(z.concat(b).map(k => k.id)).size === z.length + b.length, x + ' : deux touches du même nom');
  z.forEach((k, i) => { ok(k.nom && k.l >= 56 && k.h >= 56 && k.x - k.l / 2 >= 0 && k.x + k.l / 2 <= 360 && k.y - k.h / 2 >= 0 && k.y + k.h / 2 <= 300, x + ' : zone ' + k.id); z.slice(i + 1).forEach(j => ok(Math.abs(k.x - j.x) >= (k.l + j.l) / 2 - 1 || Math.abs(k.y - j.y) >= (k.h + j.h) / 2 - 1, x + ' : ' + k.id + ' recouvre ' + j.id)); }); return z.concat(b).map(k => k.id);
}
const gestes = {}, faire = (m, g, ms) => { m.debut(...g[0]); for (let k = 0; k < (ms || 0); k += 50) if (!m.fini && m.tic) m.tic(50); g.slice(1).forEach(p => { if (!m.fini) m.bouge(...p); }); m.lache(); };
for (const [M, L] of [[G.MODELES, N.L], [R.MODELES, N.M]]) L.forEach(q => {
  for (let g = 1; g <= 5; g++) {
    const A = monde(g, q.id), m = M[q.id](A), x = q.id + ' ' + g, H = P.alea(g * 7); let k = 0; ok(!m.fini && m.avance === 0, x + ' : commencé avant de jouer'); etat(q, m, x);
    // d'abord des gestes au hasard : ni panne ni blocage. Le premier essai suit la solution tout droit.
    if (g > 1) for (let i = 0; i < 6 * g && !m.fini; i++) { const l = etat(q, m, x + ' hasard'); if (l.length && H() < 0.6) m.touche(l[Math.floor(H() * l.length)]); else faire(m, [0, 1, 2, 3].map(() => [H() * 360, H() * 300]), H() * 600); } if (m.touche) m.touche('rien');
    while (!m.fini && k++ < 200) { const s = m.suite(), l = etat(q, m, x + ' suite ' + k); if (s.g) { ok(s.g.length && s.g.every(p => p.every(Number.isFinite) && p[0] >= -5 && p[0] <= 365 && p[1] >= -5 && p[1] <= 305), x + ' : geste hors de la toile ' + JSON.stringify(s.g[0])); faire(m, s.g, s.ms); } else { ok(l.includes(s.b || s.z), x + ' : la suite se voit ' + JSON.stringify(s)); m.touche(s.b || s.z); } }
    ok(m.fini && m.avance === 1, x + ' : impossible à finir'); etat(q, m, x + ' fin'); ok(m.apres === undefined || m.apres > 0 && m.apres < 30, x + ' : attente'); if (g === 1) { gestes[q.id] = k; ok(k <= 14, x + ' : un regard reste court'); }
  }
  const m = M[q.id](monde(9, q.id)); m.finir(); ok(m.fini && m.avance === 1, q.id + ' : finir'); etat(q, m, q.id + ' fini');
});

/* ---------- la musique compte juste ---------- */
ok(R.AIR.length === 14 && R.DUR.reduce((a, b) => a + b) === 16, 'l’air : quatorze notes, seize temps'); ok([0, 0, 4, 4, 5, 5, 4].every((d, i) => R.AIR[i] === d) && R.midi(4) - R.midi(0) === 7, 'do do sol sol la la sol');
Object.keys(R.ACC).forEach(k => ok(new Set(R.ACC[k].n.map(x => x % 12)).size === 3 && R.ACC[k].n.every(x => R.ACC[k].d.some(d => R.midi(d) % 12 === x % 12)), 'accord de ' + k)); Object.keys(R.HABITS).forEach(k => { const l = R.HABITS[k].fait(); phrase(R.HABITS[k].dit, k, 100); ok(l.filter(q => !q.b && q.i !== undefined).length === 14, k + ' : l’air entier s’entend'); });

/* ---------- la pomme et le tableau libre : tous les choix ---------- */
ok(T.bon(T.DEPART) && !T.bon(null) && !T.bon({ vue: 'x' }), 'le tableau de départ'); T.CHOIX.forEach(c => { phrase(c.nom, 'choix', 14); c.l.forEach(o => { phrase(o[1], 'choix', 14); phrase(o[2], 'choix', 62); const t = T.rendre({ toile, alea: P.alea(3) }, Object.assign({}, T.DEPART, { [c.id]: o[0] })); ok(t.width === 720 && t.height === 600, 'tableau ' + o[0]); }); }); ok(T.CHOIX.reduce((a, c) => a * c.l.length, 1) > 300, 'plus de trois cents tableaux');
['content', 'cherche', 'oh', 'bravo'].forEach(h => ok(bon(C.svg(h, '#a8432a')) && C.svg(h, '#a8432a') !== C.svg(h, '#2f6fb0'), 'Camille change de couleur'));

/* ---------- les vraies œuvres : l'image, l'auteur, une licence libre, la page d'origine, et une chose à trouver ---------- */
const IMG = path.join(__dirname, 'vraies'), MUSEE = require('../jeu-musee/vraies.js'), taille = f => { const b = fs.readFileSync(f), t = b.toString('latin1', 12, 16); ok(b.toString('latin1', 0, 4) === 'RIFF' && b.toString('latin1', 8, 12) === 'WEBP', f + ' : pas une image webp'); return t === 'VP8 ' ? [b.readUInt16LE(26) & 0x3fff, b.readUInt16LE(28) & 0x3fff] : t === 'VP8L' ? [1 + (b.readUInt32LE(21) & 0x3fff), 1 + (b.readUInt32LE(21) >> 14 & 0x3fff)] : [1 + b.readUIntLE(24, 3), 1 + b.readUIntLE(27, 3)]; };
const montrees = new Set(TOUS.flatMap(q => q.vraies || []).concat(N.Q.map(q => q[0])));
Object.keys(V).forEach(id => {
  const v = V[id], f = path.join(__dirname, V.adresse(id)), c = v.cherche; ok(montrees.has(id), id + ' : une image que personne ne montre'); ok(/^(domaine public|CC0|CC BY(-SA)? \d\.\d)$/.test(v.lic), id + ' : licence ' + v.lic); ok(v.par && v.par.length > 1 && !/@|https?:/.test(v.par), id + ' : auteur'); ok(/^https:\/\/commons\.wikimedia\.org\/wiki\/File:\S+$/.test(v.page), id + ' : page d’origine'); phrase(v.quoi, id, 80); phrase(v.dit, id, 100);
  ok(fs.existsSync(f), id + ' : image absente'); const t = taille(f); ok(t[0] === v.t[0] && t[1] === v.t[1] && Math.max(...t) >= 390 && t[0] <= 960 && t[1] <= 1100, id + ' : taille ' + t); ok(fs.statSync(f).size < 420e3, id + ' : image trop lourde'); if (v.musee) ok(MUSEE[id] && MUSEE[id].page === v.page && MUSEE[id].lic === v.lic && !fs.existsSync(path.join(IMG, id + '.webp')), id + ' : la même qu’au musée, sans copie');
  phrase(c.q, id, 72); phrase(c.aide, id, 80); phrase(c.oui, id, 125); ok(c.ou.length && c.ou.every(q => q[2] >= 15 && q[0] - q[2] >= -10 && q[0] + q[2] <= t[0] + 10 && q[1] - q[2] >= -10 && q[1] + q[2] <= t[1] + 10), id + ' : endroit à trouver');
});
ok(fs.readdirSync(IMG).every(f => V[f.replace(/\.webp$/, '')] && !V[f.replace(/\.webp$/, '')].musee), 'une image que personne ne montre');
N.Q.forEach(q => { ok(V[q[0]] && N.L.some(y => y.id === q[1]), 'quel regard : ' + q[0]); phrase(q[2], q[0], 80); ok(N.L.filter(y => y.id !== q[1] && !N.PROCHES[q[1]].split(' ').includes(y.id)).length >= 4, q[0] + ' : assez d’autres réponses'); }); ok(new Set(N.Q.map(q => q[1])).size >= 8, 'huit regards différents à reconnaître');

/* ---------- les sources, et rien qui sort ---------- */
const src = lu('../outils-jeux/sources.md').split(/^## /m).find(t => /^L’atelier des mille regards/.test(t)) || ''; ok(/extraits? de recherche/.test(src), 'sources : dire ce qui a été lu'); TOUS.map(q => q.id).concat(Object.keys(V)).forEach(id => ok(src.includes('`' + id + '`'), 'sources : ' + id));
fs.readdirSync(__dirname).filter(f => /\.(js|html|css)$/.test(f) && f !== 'verifier.js').forEach(f => { const t = lu(f); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|getUserMedia|<form|https?:\/\//.test(f === 'vraies.js' ? t.replace(/page: 'https:\/\/commons\.wikimedia\.org\/wiki\/File:[^']+'/g, '') : t), f + ' : rien ne sort'); if (f !== 'donnees.js') ok(!/\b\d+ ans\b/.test(t), f + ' : pas d’âge'); }); ok(/pagehide/.test(lu('son.js')) && /visibilitychange/.test(lu('son.js')) && /J\.difficulte/.test(lu('jeu.js')), 'tout s’arrête quand on part ; le niveau vient du joueur');
console.log(n + ' contrôles, ' + ko + ' échec' + (ko > 1 ? 's' : '') + ' ; gestes : ' + JSON.stringify(gestes)); process.exit(ko ? 1 : 0);
