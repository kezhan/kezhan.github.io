/* node univers/verifier-cartes.js : « Les grandes cartes » tiennent debout. Peu de branches, peu de mots, de vraies images, des liens qui ouvrent bien l'expérience, des étoiles du vrai réseau, des ponts entre deux matières.
 * --sans-source : la liste des réponses sans adresse, celles que sources.md doit dire « de mémoire ».
 * Une réponse qui se calcule est recalculée, une évidence est marquée comme telle : univers/outils/cartes-evidences.js. */
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), rate = []; let n = 0;
const ok = (v, t) => { n++; if (!v) rate.push(t); }, court = (t, max, ou) => ok(t && t.length <= max, ou + ' : ' + (t ? t.length + ' signes, ' + max + ' au plus : ' + t : 'vide'));
const G = require('./grandes-cartes-liste.js'), C = require('./outils/charger.js')(), etoiles = C.X.etoiles || C.X;
global.window = global; const SG = require('./signes.js'); require('./temps/dessins.js');
const src = fs.readFileSync(path.join(__dirname, 'grandes-cartes-images.js'), 'utf8');
// une vraie œuvre a son auteur, sa licence et sa page, les mêmes que dans le jeu d'où elle vient
const CREDITS = (new Function('window', src + '; return window.IMAGES_CARTES;'))({}).credits, MUSEE = require('../jeu-musee/vraies.js'), FILMS = require('../jeu-films/images.js'), OEUVRES = require('../jeu-grandes-oeuvres/oeuvres.js');
function credit(k, ou) {
  const c = CREDITS[k.replace(/-p$/, '')], v = k.slice(2).replace(/-p$/, ''), o = { e: MUSEE[v], v: FILMS[v], o: (OEUVRES.un(v) || {}).credit }[k[0]]; if (!c) return ok(0, ou + ' : œuvre sans crédit ' + k);
  ok(c.length === 3 && /domaine public|CC/.test(c[1]) && /^https:/.test(c[2]), ou + ' : crédit incomplet ' + k); if (k[0] !== 'x') ok(o && o.par === c[0] && o.lic === c[1] && o.page === c[2], ou + ' : crédit différent de celui du jeu ' + k);
}
function image(k, ou) {
  const s = k.slice(0, 2), v = k.slice(2), dossier = { 'c:': 'cartes/images', 'f:': 'jeu-frise/images', 'a:': 'jeux/apercus', 'e:': 'jeu-musee/vraies', 'o:': 'jeu-grandes-oeuvres/vraies', 'v:': 'jeu-films/vraies', 'y:': 'jeu-films/affiches', 'q:': 'jeu-grandes-musiques/vignettes', 'r:': 'jeu-recits/vignettes', 'i:': 'jeu-instruments/tenues', 'x:': 'jeu-scene/vraies' }[s];
  if (/[eovx]:/.test(s)) credit(k, ou);
  if (dossier) ok(fs.existsSync(path.join(R, dossier, v + (s === 'a:' ? '.jpg' : '.webp'))), ou + ' : image absente ' + k);
  else if (s === 's:' || s === 'n:') ok(SG.de(s === 's:' ? v : k), ou + ' : signe absent ' + k);
  else if (s === 'm:') ok(new RegExp('\\b' + v + ': (function|monde)').test(src), ou + ' : dessin absent ' + k);
  else if (s === 't:') ok(fs.existsSync(path.join(__dirname, 'temps', v + '.webp')) || global.DESSINS_TEMPS && DESSINS_TEMPS(v), ou + ' : dessin du temps absent ' + k);
  else ok(s === 'g:', ou + ' : image inconnue ' + k);      // les pays du globe se contrôlent dans la page : univers/outils/cartes.js
}
const ids = new Set(), neuf = i => { ok(!ids.has(i), 'nom en double ' + i); ids.add(i); }, sans = [], E = require('./outils/cartes-evidences.js'), vus = new Set(); let evid = 0;
const phrases = t => t.split(/[.!?…]+/).filter(x => x.trim()).length;
ok(G.cartes.length === 8, 'huit cartes'); ok(G.ponts.length >= 27, 'douze nouveaux ponts au moins');
for (const c of G.cartes) {
  neuf(c.id); court(c.dit, 100, c.id); court(c.plus[1], 200, c.id + ', le pourquoi'); c.coeurs.forEach(x => { image(x[1], c.id); court(x[0], 14, c.id); });
  c.coeurs.forEach((x, k) => { const l = c.branches.filter(b => b.coeur === 2 || (b.coeur || 0) === k).length; ok(l >= 3 && l <= 5, c.id + ', ' + x[0] + ' : ' + l + ' branches, il en faut trois à cinq'); });
  for (const b of c.branches) {
    neuf(b.id); court(b.nom, 14, b.id); court(b.dit, 90, b.id); image(b.img, b.id); ok(b.idees.length >= 3 && b.idees.length <= 5, b.id + ' : ' + b.idees.length + ' idées');
    for (const i of b.idees) {
      neuf(i.id); court(i.nom, 16, i.id); court(i.dit, 90, i.id); image(i.img, i.id); ok(i.pq.length >= 2 && i.pq.length <= 3, i.id + ' : deux ou trois « pourquoi »');
      const [f, h] = i.lien.split('#'), p = path.join(__dirname, f, /\.html$/.test(f) ? '' : 'index.html'); ok(fs.existsSync(p), i.id + ' : lien mort ' + i.lien);
      if (h && fs.existsSync(p)) { const d = path.dirname(p), t = fs.readdirSync(d).filter(x => /\.js$/.test(x) && x !== 'verifier.js').map(x => fs.readFileSync(path.join(d, x), 'utf8')).join('\n'); ok(new RegExp("(id: ?['\"]" + h + "['\"])|(\\b" + h + "['\"]?: ?[\\[{])|(\\[['\"]" + h + "['\"],)|(\\(['\"]" + h + "['\"],)").test(t), i.id + ' : rien ne s’appelle « ' + h + ' » dans ' + f); }
      const e = G.etoile(i); ok(etoiles[e], i.id + ' : étoile absente du réseau ' + e);
      i.pq.forEach((q, k) => {
        const ou = i.id + ' ' + (k + 1); court(q.q, 70, ou); court(q.r, 100, ou); ok(phrases(q.r) <= 4, ou + ' : trop de phrases'); if (q.non) { court(q.non, 100, ou); ok(q.non !== q.r, ou + ' : deux fois la même réponse'); if (q.r.length > 40) ok(q.r.length < 2 * q.non.length, ou + ' : la bonne réponse se devine à sa longueur'); }
        if (q.src) ok(/^https:\/\//.test(q.src), ou + ' : source sans https'); else if (E.CALCULS[ou]) { vus.add(ou); let m; try { m = E.CALCULS[ou](); } catch (e) { m = null; ok(0, ou + ' : calcul faux, ' + e.message); } if (m) for (const x of m) ok(q.r.includes(x), ou + ' : le calcul donne « ' + x + ' », la réponse dit : ' + q.r); } else if (E.EVIDENCES[ou]) { vus.add(ou); evid++; ok(q.r.includes(E.EVIDENCES[ou][0]), ou + ' : la réponse a changé, est-ce encore une évidence ?'); } else sans.push(ou + ' | ' + q.r); for (const t of [q.q, q.r, q.non]) ok(!/—|–/.test(t) && !/'/.test(t), ou + ' : ponctuation');
      });
      ok(i.pq[0].non, i.id + ' : la première question se touche');
    }
  }
}
// un dessin par sens : une maison pour ce qui va ensemble, une frise datée pour ce qui est venu avant, un escalier seulement là où c'est vrai
require('./maison-scenes.js'); require('./maison-scenes-2.js'); const SC = global.SCENES_MAISON;
for (const c of G.cartes) {
  ok(['maison', 'frise', 'monde'].includes(c.forme), c.id + ' : forme inconnue ' + c.forme); ok(/^(La (maison|frise|carte)|Physique et chimie : deux maisons)/.test(c.titre), c.id + ' : le titre dit ce que c’est'); if (c.forme !== 'monde') { ok(c.dit.includes(c.forme), c.id + ' : la phrase dit comment lire le dessin'); c.branches.forEach(b => ok(SC.a(b.id) && !/undefined|NaN/.test(SC.de(b.id)), b.id + ' : scène absente ou abîmée')); }
  if (c.forme === 'maison') { ok(c.toits.length === c.coeurs.length, c.id + ' : un toit par maison'); ok(/où tu veux/.test(c.dit), c.id + ' : dire qu’on commence où l’on veut'); ok(c.perdus.length >= 2, c.id + ' : des objets à ranger'); c.perdus.forEach(o => { ok(G.branche[o.ou], c.id + ' : ' + o.id + ' va nulle part'); ok(SC.objet(o.id), o.id + ' : sans dessin'); court(o.dit, 70, o.id); }); }
  if (c.forme === 'frise') { c.branches.slice(1).forEach(b => ok(b.date, b.id + ' : sans date')); c.branches.flatMap(b => b.idees).forEach((i, k, l) => { ok(i.date, i.id + ' : sans date'); }); const an = t => { const m = /Il y a (?:plus de )?([\d ]+) ans/.exec(t); return m ? 2026 - +m[1].replace(/ /g, '') : +/\d+/.exec(t)[0]; }; let avant = -1e9; c.branches.forEach((b, j) => { const l = b.idees.slice().sort((x, y) => G.rang(x) - G.rang(y)).map(i => an(i.date)), fin = c.branches[j + 1] ? an(c.branches[j + 1].date) : 2100; l.forEach(x => { ok(x >= avant, b.id + ' : dates en désordre'); avant = x; ok(x <= fin && (!b.date || x >= an(b.date)), b.id + ' : ' + x + ' hors de son époque'); }); }); }
}
for (const k of Object.keys(G.escalier)) { const e = G.escalier[k]; ok(G.branche[e.branche], k + ' : l’escalier est dans une pièce'); court(e.dit, 100, k); e.marches.forEach(m => { court(m[3], 80, k); ok(SC.de('marche.' + m[0]), m[0] + ' : marche sans dessin'); }); }
ok(G.ponts.length % 3 === 0, 'trois ponts par planche'); G.ponts.forEach((p, k) => {
  const a = G.idee[p.a], b = G.idee[p.b]; ok(a && b, 'pont vers rien ' + p.id); if (!a || !b) return; ok(a.carte !== b.carte, p.id + ' : les deux idées sont de la même matière'); court(p.q, 75, p.id); court(p.r, 45, p.id); court(p.non, 45, p.id); court(p.dit, 130, p.id);
  const l = G.ponts.slice(k - k % 3, k - k % 3 + 3); ok(new Set(l.flatMap(x => [x.a, x.b])).size === 6, p.id + ' : la même idée deux fois sur la planche');
});
for (const k of [...Object.keys(E.CALCULS), ...Object.keys(E.EVIDENCES)]) ok(vus.has(k), k + ' : dans cartes-evidences.js, mais la réponse n’existe plus ou a une adresse');
if (process.argv.includes('--sans-source')) sans.forEach(x => console.log(x));
rate.forEach(r => console.log('RATÉ ' + r)); console.log(G.cartes.length + ' cartes, ' + Object.keys(G.branche).length + ' branches, ' + Object.keys(G.idee).length + ' idées, ' + G.ponts.length + ' ponts ; ' + (vus.size - evid) + ' réponses recalculées, ' + evid + ' évidences, ' + sans.length + ' réponses sans adresse ; ' + n + ' contrôles, ' + rate.length + ' ratés'); process.exit(rate.length ? 1 : 0);
