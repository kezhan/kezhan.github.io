// node jeu-musee/verifier.js : les soixante œuvres, les dix gestes joués sans écran, les fils et leurs sources. Quelques secondes.
'use strict';
const fs = require('fs'), path = require('path'), M = require('./oeuvres.js'), D = require('./dessins.js'), G = require('./gestes.js'), R = Object.assign({}, ...['regler', 'chercher', 'tracer', 'batir', 'recits'].map(f => require('./salles-' + f + '.js'))); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), bon = t => typeof t === 'string' && !/NaN|undefined|null|Infinity|\[object/.test(t), phrase = (t, x, max) => ok(bon(t) && /[.!?…»]$/.test(t) && t.length <= max && !/'|  |\bans et \d/.test(t), x + ' : phrase (' + (t || '').length + ') « ' + t + ' »');

/* ---------- la collection ---------- */
const L = M.L, arts = Object.keys(M.ARTS); ok(L.length === 60 && new Set(L.map(x => x.id)).size === 60 && new Set(L.map(x => x.titre)).size === 60, 'soixante œuvres différentes'); ok(L.every((x, i) => !i || x.an >= L[i - 1].an), 'dans l’ordre du temps'); ok(Object.keys(R).length === 60, 'une salle par œuvre');
arts.forEach(a => ok(L.filter(x => x.art === a).length >= 4, a + ' : au moins quatre œuvres')); M.EPOQUES.forEach(e => ok(L.some(x => M.epoque(x) === e), e[1] + ' : une salle vide')); ok(Object.keys(G).filter(g => g !== 'main').every(g => L.filter(x => x.geste === g).length >= 3), 'chaque geste sert plusieurs fois');
const EUROPE = /France|Angleterre|Royaume-Uni|Italie|Espagne|Grèce|Belgique|Pays-Bas|Autriche|Allemagne|Russie|Écosse|Rome|Flandre|Danemark|Suisse|Europe/, loin = L.filter(x => !EUROPE.test(x.pays)); ok(loin.length >= 28, 'le monde entier : ' + loin.length + ' œuvres hors d’Europe'); console.log(loin.length + ' œuvres sur 60 viennent d’ailleurs que d’Europe ; ' + arts.map(a => a + ' ' + L.filter(x => x.art === a).length).join(', ') + '.');
L.forEach(x => {
  ok(M.ARTS[x.art] && G[x.geste] && R[x.id] && x.titre.length <= 44 && x.quand && x.qui && x.pays && x.niv >= 3 && x.niv <= 12, x.id + ' : fiche entière'); phrase(x.quoi, x.id, 175); phrase(x.pour, x.id, 190); phrase(x.voir, x.id, 130); const o = R[x.id] || {}; phrase(o.dit, x.id, 150); phrase(o.bravo, x.id, 170); if (o.aide) phrase(o.aide, x.id, 110);
  if (x.jeu) ok(fs.existsSync(path.join(__dirname, '..', x.jeu[0], 'index.html')) && x.jeu[1].length <= 44, x.id + ' : lien ' + x.jeu);
});
ok(!/sacr|prie[rz]? |prière/i.test(L.map(x => R[x.id].dit + R[x.id].aide).join(' ')), 'aucun geste ne joue avec le sacré');

/* ---------- chaque salle : pas gagnée d'avance, gagnable, avec ou sans erreurs, au doigt et au clavier ---------- */
function salle(x, graine, fort) {
  const e = { gagne: 0, dits: [], fautes: 0, notes: 0 }, A = { alea: D.alea(graine), fort, dire: t => { e.dits.push(t); }, bruit: b => ok(/^(trouve|non|pose|prend|tombe|gratte|cran)$/.test(b), x.id + ' : bruit ' + b), note: f => { e.notes++; ok(f > 0, x.id + ' : note'); }, glisse: () => { e.notes++; }, taire() {}, change() {}, erreur: v => { if (v) e.fautes++; }, apres: (ms, f) => f(), apresVoix: f => { e.voix = f; }, gagne: () => { e.gagne++; } }, m = G[x.geste](R[x.id], A);
  if (m.debut) m.debut(); if (e.voix) { const f = e.voix; e.voix = null; f(); } return { e, m, A };
}
const joue = (s, l) => { s.m.bas(...l[0]); l.slice(1).forEach(q => s.m.bouge(...q)); s.m.haut(...l[l.length - 1]); if (s.m.repos) s.m.repos(); if (s.e.voix) { const f = s.e.voix; s.e.voix = null; f(); } };
const pas = {};
L.forEach(x => {
  for (const [graine, fort] of [[1, false], [2, false], [3, true], [4, true]]) {
    const s = salle(x, graine, fort), a = s.m.svg(); ok(bon(a) && a.length > 800, x.id + ' : dessin de départ'); if (s.m.repos) s.m.repos(); ok(!s.e.gagne, x.id + ' : gagnée d’avance');
    // un enfant qui touche n'importe où ne casse rien
    const r = D.alea(graine + 9); for (let i = 0; i < 40 && !s.e.gagne; i++) joue(s, [[r() * 360, r() * 300], [r() * 360, r() * 300]]); ok(bon(s.m.svg()), x.id + ' : dessin après des touchers au hasard'); s.e.dits.forEach(t => phrase(t, x.id + ' (aide)', 190));
    let k = 0; const t = salle(x, graine, fort); while (!t.e.gagne && k++ < 150) { const l = t.m.solution(); ok(l && l.every(q => q[0] >= -2 && q[0] <= 362 && q[1] >= -2 && q[1] <= 302), x.id + ' : la solution sort du cadre ' + JSON.stringify(l)); if (!l) break; joue(t, l); if (k % 3 === 0) ok(bon(t.m.svg()), x.id + ' : dessin en route'); }
    ok(t.e.gagne === 1, x.id + ' : impossible à finir'); ok(!t.e.fautes, x.id + ' : la bonne solution compte des fautes'); if (graine === 1) (pas[x.geste] = pas[x.geste] || []).push(k); const z = t.m.svg(); ok(bon(z) && !/class="pouls"/.test(z), x.id + ' : dessin fini'); for (let i = 0; i < 6; i++) joue(t, [[180, 150], [r() * 360, r() * 300]]); ok(t.e.gagne === 1, x.id + ' : on ne gagne qu’une fois'); ok(t.m.svg() === z, x.id + ' : l’œuvre finie ne bouge plus');
    while (!s.e.gagne && k++ < 400) { const l = s.m.solution(); if (!l) break; joue(s, l); } ok(s.e.gagne === 1, x.id + ' : après des erreurs, on peut toujours finir');
  }
  if (/regler|tracer|tourner/.test(x.geste)) { const s = salle(x, 5, false), but = R[x.id].but; for (let i = 0; i < 400 && !s.e.gagne; i++) { if (but) { const v = s.m.valeur(), sens = R[x.id].axe === 'xy' ? 1 : R[x.id].sens || 1, d = j => Math.abs(but[j] - v[j]) > 0.02 ? Math.sign(but[j] - v[j]) * sens : 0; R[x.id].axe === 'xy' ? s.m.fleche(d(0), d(1)) : R[x.id].axe === 'y' ? s.m.fleche(0, d(0)) : s.m.fleche(d(0), 0); if (!d(0) && (but.length < 2 || !d(1))) s.m.repos(); } else { s.m.fleche(1, 0); if (s.m.repos) s.m.repos(); } } ok(s.e.gagne === 1, x.id + ' : au clavier'); }
});
console.log('Gestes pour finir une salle : ' + Object.keys(pas).map(g => g + ' ' + pas[g].slice().sort((a, b) => a - b)[pas[g].length >> 1]).join(', ') + '.');

/* ---------- qui a inspiré qui ---------- */
ok(M.FILS.length === 12, 'douze fils'); M.FILS.forEach(f => { const a = M.un(f[0]), b = M.un(f[1]), t = f[0] + ' → ' + f[1]; ok(a && b && a.an <= b.an + 5, t + ' : l’idée va du passé vers l’avenir'); ok(f[4].length === 2 && f[4].every(i => M.un(i) && i !== f[0] && i !== f[1]), t + ' : deux autres propositions'); ok(!f[4].some(i => M.FILS.some(g => g[0] === f[0] && g[1] === i)), t + ' : une autre réponse serait juste aussi'); phrase(f[3], t, 210); ok(f[2] || /peut-être|pensent?\b|a donné des idées|combien|on pense/i.test(f[3]), t + ' : le doute est dit'); });

/* ---------- les vraies œuvres : l'image, sa vignette, l'auteur, une licence libre, la page d'origine ---------- */
const V = require('./vraies.js'), IMG = path.join(__dirname, 'vraies'), taille = f => { const b = fs.readFileSync(path.join(IMG, f)), t = b.toString('latin1', 12, 16); ok(b.toString('latin1', 0, 4) === 'RIFF' && b.toString('latin1', 8, 12) === 'WEBP', f + ' : pas une image webp'); return t === 'VP8 ' ? [b.readUInt16LE(26) & 0x3fff, b.readUInt16LE(28) & 0x3fff] : t === 'VP8L' ? [1 + (b.readUInt32LE(21) & 0x3fff), 1 + (b.readUInt32LE(21) >> 14 & 0x3fff)] : [1 + b.readUIntLE(24, 3), 1 + b.readUIntLE(27, 3)]; };
// une seule œuvre garde notre dessin, et la fiche dit pourquoi : le film Kirikou est protégé, et la photo libre de son auteur le montre trop petit
ok(L.filter(x => !V[x.id]).map(x => x.id).join() === 'kirikou', 'sans vraie image : ' + L.filter(x => !V[x.id]).map(x => x.id).join(', '));
Object.keys(V).forEach(id => {
  const v = V[id]; ok(M.un(id), id + ' : image sans œuvre'); ok(/^(domaine public|CC0|CC BY(-SA)? \d\.\d)$/.test(v.lic), id + ' : licence ' + v.lic); ok(v.par && v.par.length > 1 && !/@|https?:/.test(v.par), id + ' : auteur'); ok(/^https:\/\/commons\.wikimedia\.org\/wiki\/File:\S+$/.test(v.page), id + ' : page d’origine'); ok(v.quoi.length > 4 && v.quoi.length < 80, id + ' : ce que l’on voit'); phrase(v.dit, id + ' (vraie)', 120);
  const t = taille(id + '.webp'), p = taille(id + '-p.webp'); ok(t[0] === v.t[0] && t[1] === v.t[1] && Math.max(...t) >= 390 && t[0] <= 960 && t[1] <= 1100, id + ' : taille ' + t); ok(p[0] === 360 && p[1] === 300, id + ' : vignette ' + p); ok(fs.statSync(path.join(IMG, id + '.webp')).size < 420e3 && fs.statSync(path.join(IMG, id + '-p.webp')).size < 60e3, id + ' : image trop lourde');
});
ok(fs.readdirSync(IMG).every(f => V[f.replace(/(-p)?\.webp$/, '')]), 'une image que personne ne montre'); ok(Object.keys(V).filter(id => /protég/.test(V[id].dit)).length >= 1, 'les œuvres encore protégées sont dites');

/* ---------- les sources, et rien qui sort ---------- */
const src = fs.readFileSync(path.join(__dirname, '../outils-jeux/sources.md'), 'utf8'), part = (src.split('\n## ').filter(t => /^Le musée du monde/.test(t))[0] || ''); L.forEach(x => ok(part.includes('`' + x.id + '`'), x.id + ' : pas de source dans sources.md'));
fs.readdirSync(__dirname).filter(f => /\.(js|html|css)$/.test(f) && f !== 'verifier.js').forEach(f => { const t = lu(f), nu = t.replace(/\/\*[\s\S]*?\*\/|\/\/ .*/g, ''); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|getUserMedia|https?:\/\//.test(f === 'vraies.js' ? t.replace(/page: 'https:\/\/commons\.wikimedia\.org\/wiki\/File:[^']+'/g, '') : t), f + ' : rien ne sort'); if (f !== 'oeuvres.js') ok(!/\bâge\b|\d ans\b/.test(nu.replace(/mille cinq cents ans|deux cents ans|trois mille ans/g, '')), f + ' : pas d’âge'); }); ok(/pagehide/.test(lu('voix.js')) && /visibilitychange/.test(lu('voix.js')), 'tout s’arrête quand on part');
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
