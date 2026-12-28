// node jeu-recits/verifier.js : les moments joués sans écran, les extraits, les pieds et les rimes comptés, les textes, les images, les liens, les sources. Quelques secondes.
'use strict';
const fs = require('fs'), path = require('path'); global.window = global; const D = global.Dessins = require('../jeu-musee/dessins.js'); let n = 0, ko = 0; const vus = new Set();
const Q = require('./recits.js'), M = require('./moments.js'), T = require('./textes.js'), B = require('./derriere.js'), V = require('./vraies.js'); Q.L.forEach(r => require('./scenes/' + r.id + '.js'));
const ok = (v, t) => { n++; const q = t.replace(/ \d+\.\d+| fin/, ''); if (!v && (ko++, !vus.has(q)) && vus.add(q).size < 50) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), bon = t => typeof t === 'string' && t.length > 0 && !/NaN|undefined|null|Infinity|\[object/.test(t);
const phrase = (t, x, max) => ok(bon(t) && !/'|"| {2}/.test(t) && t.length <= max, x + ' : ' + (t && t.length) + ' « ' + t + ' »'), deuxL = (t, x, a, b) => { ok(Array.isArray(t) && t.length === 2 && t[1].length > t[0].length, x + ' : deux longueurs'); phrase(t[0], x, a); phrase(t[1], x, b); };
const JEUX = {}; new Function('window', lu('../ile-des-jeux/jeux.js'))(JEUX); const dossiers = JEUX.ILE_DES_JEUX.jeux.map(j => j.dossier), src = lu('../outils-jeux/sources.md').split(/^## /m).find(t => /\(`jeu-recits`\)/.test(t.split('\n')[0])) || '';
ok(dossiers.includes('jeu-recits'), 'le jeu est sur l’île'); ok(Q.L.length >= 7 && new Set(Q.L.map(r => r.id)).size === Q.L.length, 'sept récits au moins, chacun son id'); ok(new Set(Q.L.map(r => r.ou)).size >= 5, 'des pays différents');

/* ---------- les moments : la bonne suite, puis le hasard, puis des touches qui n'existent pas ---------- */
function etat(x, m) {
  const s = m.svg(); ok(bon(s) && s.length > 800, x + ' : dessin'); ok((s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, x + ' : groupes fermés'); const ids = (s.match(/ id="\w+"/g) || []); ok(new Set(ids).size === ids.length, x + ' : deux fois le même id'); (s.match(/url\(#(\w+)\)/g) || []).forEach(u => ok(s.includes('id="' + u.slice(5, -1) + '"'), x + ' : couleur absente ' + u));
  const z = m.zones(), b = m.boutons(), c = m.curseur(); ok(m.fini ? !z.length && !b.length && !c : z.length + b.length + (c ? 1 : 0) > 0, x + ' : rien à toucher'); ok(new Set(z.concat(b).map(k => k.id)).size === z.length + b.length, x + ' : deux touches du même nom'); if (c) { ok(c.min <= c.v && c.v <= c.max, x + ' : curseur'); phrase(c.nom + ' : ' + c.dit, x, 46); }
  z.forEach(k => { phrase(k.nom, x, 40); ok(k.l >= 56 && k.h >= 44 && k.x - k.l / 2 >= -1 && k.x + k.l / 2 <= 361 && k.y - k.h / 2 >= -1 && k.y + k.h / 2 <= 302, x + ' : zone ' + k.id + ' ' + [k.x, k.y, k.l, k.h]); }); z.forEach((k, i) => z.slice(i + 1).forEach(j => { const l = (k.l + j.l) / 2 - Math.abs(k.x - j.x), h = (k.h + j.h) / 2 - Math.abs(k.y - j.y); ok(l <= 2 || h <= 2, x + ' : ' + k.id + ' recouvre ' + j.id + ' ' + l + 'x' + h); })); b.forEach(k => phrase(k.nom, x, 40)); ok(b.length <= 6, x + ' : trop de boutons'); return z.concat(b).map(k => k.id);
}
const touches = {};
Q.L.forEach(r => {
  ok(/^[a-z]+$/.test(r.id) && r.niv >= 3 && r.niv <= 10, r.id + ' : id et niveau'); phrase(r.nom, r.id, 32); ok(r.moments.length >= 3 && r.moments.length <= 6, r.id + ' : trois à six moments'); ok(r.moments.some(q => q.sorte === 'choix') && r.moments.some(q => q.sorte === 'geste') && r.moments.some(q => q.sorte === 'coeur'), r.id + ' : on choisit, on agit, on se demande ce qu’il ressent'); ok(r.raconte.length === 3, r.id + ' : trois phrases à raconter'); r.raconte.forEach(t => phrase(t, r.id + ' raconte', 175));
  touches[r.id] = 0;
  r.moments.forEach((q, i) => {
    const x = r.id + '.' + q.id; deuxL(q.dit, x, 125, 178);
    if (q.sorte === 'choix') { ok(q.o.length >= 2 && q.o.length <= 4 && q.o[q.juste], x + ' : les choix'); q.o.forEach(o => { phrase(o[0], x, 40); phrase(o[1], x, 130); }); deuxL(q.livre, x, 140, 200); }
    if (q.sorte === 'coeur') { ok(q.o.filter(o => o[1]).length >= 2 && q.o.some(o => !o[1]), x + ' : plusieurs réponses justes, et une à écarter'); ok(q.preuves.filter(o => o[1]).length >= 1 && q.preuves.some(o => !o[1]), x + ' : les preuves'); q.o.concat(q.preuves).forEach(o => phrase(o[2], x, 135)); }
    for (let g = 1; g <= 40; g++) {
      const A = D.alea(g), m = M.cree(r, i, D.alea(g + 70), g % 4 > 1); let k = 0;
      while (!m.fini && k++ < 400) {
        const l = etat(x + ' ' + g + '.' + k, m), c = m.curseur(); let e; if (g === 1) { ok(m.touche('chat') === null, x + ' : une touche inconnue'); const s = m.suite(); ok(typeof s === 'object' ? !!c : l.includes(s), x + ' : la suite se voit ' + JSON.stringify(s)); }
        if (g % 2) e = M.avance(m); else if (c) { const v = Math.floor(A() * 101); m.regle(v, false); ok(!m.fini, x + ' : on ne juge pas avant de lâcher'); e = m.regle(A() < 0.3 ? m.suite().v : v, true); } else e = m.touche(l[Math.floor(A() * l.length)]);
        if (g % 2) ok(e && e.bruit !== 'non' || /pierre/.test(x), x + ' : la suite avance'); if (e) { phrase(e.bulle, x + ' bulle', 215); ok(/^(goutte|papier|non|juste)$/.test(e.bruit), x + ' : bruit ' + e.bruit); if (m.fini) ok(e.bruit === 'juste', x + ' : la fin sonne juste'); }
      }
      ok(m.fini, x + ' : impossible à finir, partie ' + g); if (m.fini) { etat(x + ' fin', m); ok(m.touche('chat') === null && m.regle(1, true) === null, x + ' : fini, plus rien ne bouge'); } if (g === 1) touches[r.id] += k;
    }
  });
  ok(touches[r.id] >= 9, r.id + ' : assez de gestes pour ses points, ' + touches[r.id]);
});

/* ---------- le vrai texte ---------- */
const son = m => m.toLowerCase().replace(/[^a-zà-ÿ]/g, '').replace(/es?$/, '');
Q.L.forEach(r => {
  const t = T[r.id], x = r.id + ' texte'; ok(!!t, x); phrase(t.titre, x, 60); phrase(t.par, x, 60); t.lignes.forEach(l => phrase(l, x, 175)); ok(t.court >= 1 && t.court <= t.lignes.length && t.lignes.slice(0, t.court).join(' ').length <= 620, x + ' : court'); ok(t.lignes.join(' ').length <= 1000, x + ' : un court extrait, ' + t.lignes.join(' ').length);
  const tout = t.lignes.join(' '); Object.keys(t.mots).forEach(m => { ok(new RegExp('(^|[^A-Za-zÀ-ÿ])' + m + '([^A-Za-zÀ-ÿ]|$)').test(tout), x + ' : le mot « ' + m + ' » n’y est pas'); phrase(t.mots[m], x, 110); }); ok(Object.keys(t.mots).length >= 2, x + ' : des mots expliqués');
  if (t.notre) { ok(/nous|notre/i.test(t.notre) && !t.source && t.relu === undefined, x + ' : notre récit est annoncé'); } else { ok(typeof t.relu === 'boolean' && /1[5-9]\d\d/.test(t.source), x + ' : une citation dit son édition, et si elle a été relue'); const s = src.split('\n').find(l => l.includes('`' + r.id + '`') && /[Ee]xtrait/.test(l)) || ''; ok(t.relu ? /relu sur|comparé/.test(s) : /à relire/.test(s), 'sources.md : dire si l’extrait de ' + r.id + ' est relu ou à relire'); }
  const d = t.dire; phrase(d.conseil, x, 175); ok(d.voix.length >= 6 && d.voix.length % 2 === 0 && d.voix.every((v, i) => v[0] === d.voix[i % 2][0]) && d.voix[0][0] !== d.voix[1][0], x + ' : deux voix qui se répondent'); d.voix.forEach(v => { phrase(v[0], x, 20); phrase(v[1], x, 90); if (/^«.*»$/.test(v[1])) ok(true, x); });
  ok(!!t.vers === !!d.vers, x + ' : les vers se comptent'); if (d.vers) {
    d.vers.forEach(v => { const c = T.pieds(v), net = T.nu(v).replace(/^.*? : « | »$/g, ''); ok([8, 10, 12].includes(c), x + ' : ' + c + ' pieds « ' + v + ' »'); ok(t.lignes.includes(T.nu(v)), x + ' : ce vers n’est pas dans l’extrait « ' + T.nu(v) + ' »'); ok(net.length > 5, x); T.coupe(v).filter(s => s.dit).forEach(s => ok(/[aeiouyàâéèêëîïôûùœ]/i.test(s.t), x + ' : une syllabe sans voyelle « ' + s.t + ' »')); });
    const [a, b, faux] = d.rime, fin = w => son(w).slice(-3), bouts = t.lignes.map(l => son(l.split(/\s+/).filter(w => /[a-zà-ÿ]/i.test(w)).pop() || '')); ok(fin(a) === fin(b) && faux.every(w => fin(w) !== fin(a)), x + ' : la rime ' + a + ' ' + b); ok(bouts.includes(son(a)) && bouts.includes(son(b)), x + ' : la rime est au bout de deux vers'); phrase(d.rime[3], x, 100);
  }
});
if (T.corbeau) ok(T.corbeau.dire.vers.map(T.pieds).join() === '10,8,10,8', 'La Fontaine mêle dix et huit pieds'); if (T.cyrano) ok(T.cyrano.dire.vers.every(v => T.pieds(v) === 12), 'Rostand : des alexandrins');

/* ---------- derrière, les images, les liens ---------- */
Q.L.forEach(r => { const l = B[r.id], x = r.id + ' derrière'; ok(l && l.length === 3, x); l.forEach(q => { phrase(q[0], x, 45); ok(q[2].length > q[1].length, x + ' : deux longueurs'); phrase(q[1], x, 200); phrase(q[2], x, 330); if (q[3]) ok(q[3] === 'debat' && /discut|preuve|prouve|pas sûr|version|peut-être/i.test(q[1] + q[2]), x + ' : un débat est dit comme tel'); }); ok(l.some(q => q[3]) || r.id === 'cosette', x + ' : ce qui se discute'); ok(src.includes('`' + r.id + '`'), 'sources.md : ' + r.id); deuxL(Q.RESUME[r.id], x, 260, 300);
  const j = Q.JEUX[r.id]; ok(j && dossiers.includes(j[0].split('/')[0]), x + ' : le jeu ' + (j && j[0])); phrase(j[2], x, 80); ok(Q.voisins(r.id).length >= 2 && Q.voisins(r.id).some(k => Q.un(k[0])), x + ' : relié à un autre récit'); });
const ailleurs = { 'jeu-riviere': '../jeu-riviere/escales.js', 'jeu-mythes': '../jeu-mythes/recits.js', 'jeu-musee': '../jeu-musee/oeuvres.js' }; Object.values(Q.JEUX).forEach(j => { const [d, h] = j[0].split('/#'), s = d === 'jeu-musee' ? fs.readdirSync(path.join(__dirname, '../jeu-musee')).filter(f => /\.js$/.test(f)).map(f => lu('../jeu-musee/' + f)).join('') : lu(ailleurs[d]); ok(new RegExp("['\\s{.]" + h + "['\\s:=]").test(s), 'adresse perdue : ' + j[0]); });
Q.LIENS.forEach(k => { phrase(k[2], 'lien ' + k[0], 150); ok(Q.un(k[0]) && (Q.un(k[1]) || /^[a-z]:/.test(k[1])), 'lien ' + k); if (/^j:/.test(k[1])) ok(dossiers.includes(k[1].slice(2)), 'lien ' + k[1]); }); ok(new Set(Q.LIENS.map(k => [k[0], k[1]].sort().join())).size === Q.LIENS.length, 'un lien en double');
{ const vu = new Set([Q.L[0].id]); vu.forEach(i => Q.voisins(i).forEach(k => { if (Q.un(k[0])) vu.add(k[0]); })); ok(vu.size === Q.L.length, 'tous les récits se rejoignent'); }
Object.keys(V).forEach(i => { const v = V[i], f = path.join(__dirname, v.ou); ok(Q.un(i) && v.quoi && v.par && /^(domaine public|CC0|CC BY(-SA)? \d\.\d)$/.test(v.lic) && /^https:\/\/commons\.wikimedia\.org\/wiki\/File:/.test(v.page), i + ' : image signée'); ok(fs.existsSync(f) && fs.statSync(f).size < 200000, i + ' : le fichier'); ok(v.t[0] >= 280 && v.t[1] > 0, i + ' : la taille'); });
if (fs.existsSync(path.join(__dirname, 'vraies'))) fs.readdirSync(path.join(__dirname, 'vraies')).forEach(f => ok(Object.values(V).some(v => v.ou === 'vraies/' + f), 'image non signée : ' + f));

/* ---------- la page ---------- */
const code = ['jeu.js', 'moments.js', 'recits.js', 'textes.js', 'derriere.js', 'voix.js'].map(lu).join('\n'); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|getUserMedia|https?:\/\/|<form/.test(code), 'rien ne sort de l’appareil'); ok(/J\.difficulte/.test(lu('jeu.js')) && !/\b\d+ ans\b/.test(lu('jeu.js') + lu('index.html')), 'pas d’âge affiché'); Q.L.forEach(r => ok(lu('index.html').includes('scenes/' + r.id + '.js'), 'la page charge ' + r.id)); ok(/pagehide/.test(lu('voix.js')), 'la voix s’arrête en partant');
const aRelire = Q.L.filter(r => T[r.id].relu === false).map(r => r.id); console.log(n + ' contrôles, ' + ko + ' échec' + (ko > 1 ? 's' : '') + ' ; touchers : ' + JSON.stringify(touches) + (aRelire.length ? ' ; extraits encore à relire sur le livre : ' + aRelire.join(', ') : '')); process.exit(ko ? 1 : 0);
