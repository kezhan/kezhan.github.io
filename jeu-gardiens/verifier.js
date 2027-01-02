/* Contrôle des missions des « Gardiens de la planète » : node jeu-gardiens/verifier.js
 * Les bonnes réponses sont réécrites ici, à part, d'après les consignes de tri françaises : une erreur dans missions.js se voit. */
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm');
const lire = f => fs.readFileSync(path.join(__dirname, f), 'utf8');
const boite = { window: {} }; vm.runInNewContext(lire('missions.js'), boite); vm.runInNewContext(lire('grands.js'), boite); vm.runInNewContext(lire('annees.js'), boite);
const M = boite.window.MISSIONS, dessins = lire('dessins.js') + lire('gestes.js'), jeu = lire('jeu.js');
let n = 0, faux = 0;
const ok = (vrai, quoi) => { n++; if (!vrai) { faux++; console.log('  FAUX ' + quoi); } };

const TRI = {
  verre: ['bouteilleVerre', 'bocal'], jaune: ['journal', 'carton', 'bouteillePlastique', 'conserve', 'brique', 'canette'],
  compost: ['banane', 'trognon'], reste: ['brosse', 'eponge', 'assiette'], collecte: ['pile', 'ampoule', 'medicaments', 'tshirt']
};
const AUTRES = {
  recycle: { bouteilleVerre: 'bouteille', bouteillePlastique: 'pull', canette: 'velo', journal: 'cahier', banane: 'terreau', conserve: 'cle' },
  sources: { soleil: 'oui', vent: 'oui', eau: 'oui', charbon: 'non', gaz: 'non', uranium: 'non' },
  mare: { sacDechets: 'oui', roseaux: 'oui', bidon: 'non', poissonRouge: 'non', pain: 'non', cisaille: 'non' }
};
// du plus rapide au plus lent, ou du départ à l'arrivée
const ORDRES = [['trognon', 'journal', 'chewing', 'conserve', 'sacPlastique', 'bouteillePlastique', 'bouteilleVerre'], ['riviere', 'usineEau', 'chateauEau', 'robinet'], ['maison', 'egouts', 'station', 'riviere'], ['algue', 'tetard', 'perche', 'heron'], ['heron', 'ampoule', 'pelle', 'cahier', 'bien']];
const suit = (cartes, ordre) => { const r = cartes.map(c => ordre.indexOf(c)); return r.every((v, i) => v >= 0 && (!i || v > r[i - 1])); };

['4', '7', '9'].forEach(age => M[age].forEach(m => m.etapes.forEach((e, k) => {
  const ou = age + ' ans, ' + m.id + ' ' + (k + 1);
  if (age === '4') {
    ok(/[Tt]ouche|[Gg]lisse|[Pp]romène|[Ff]ais monter/.test(e.consigne), ou + ' : à 4 ans, la consigne parlée doit dire quoi faire du doigt');
    ok(e.consigne.length <= 110, ou + ' : consigne trop longue à écouter (' + e.consigne.length + ')');
    ok(m.retiens, ou + ' : pas de phrase à retenir');
  } else ok(m.savoir, ou + ' : pas de « Le sais-tu ? »');
  if (e.type === 'classer') {
    ok(new Set(e.objets.map(o => o.d)).size === e.objets.length, ou + ' : un objet en double');
    e.bacs.forEach(b => {
      ok(e.objets.some(o => o.bac === b.id), ou + ' : aucun objet pour ' + b.nom);
      if (age === '4') ok(b.dans, ou + ' : le bac ' + b.nom + ' n’a pas de nom à dire');
      else if (e.bacs.length > 2) ok(b.regle, ou + ' : le bac ' + b.nom + ' n’explique pas ce qu’il prend');
    });
    e.objets.forEach(o => {
      const bon = AUTRES[m.id] ? AUTRES[m.id][o.d] : Object.keys(TRI).find(b => TRI[b].indexOf(o.d) >= 0);
      ok(o.bac === bon, ou + ' : ' + o.nom + ' va dans « ' + o.bac + ' », attendu « ' + bon + ' »');
      ok(o.aide && o.aide.length > 25, ou + ' : ' + o.nom + ' n’a pas d’explication');
      ok(dessins.indexOf('O.' + o.d + ' ') >= 0 || new RegExp('\\b' + o.d + ':').test(dessins), ou + ' : dessin absent pour ' + o.d);
    });
  }
  if (e.type === 'ordonner') { ok(ORDRES.some(r => suit(e.cartes.map(c => c.d), r)), ou + ' : ordre faux'); ok(e.aide, ou + ' : pas d’aide'); }
  if (e.type === 'quiz') e.questions.forEach(q => { ok(q.choix.some(c => c.ok), ou + ' : pas de bonne réponse, ' + q.q); q.choix.forEach(c => ok(c.msg && c.msg.length > 25, ou + ' : réponse sans explication, ' + c.nom)); });
  if (e.type === 'plage') ok(e.objets.every(o => !o.animal || o.dire), ou + ' : un animal sans explication');
  if (e.type === 'mix') {   // toutes les installations possibles : au moins une donne assez de courant sans charbon, et il faut l'astuce quand elle est proposée
    const faisable = besoin => { for (let s = 0; s <= 4; s++) for (let v = 0; s + v <= 4; v++) for (let b = 0; b <= 2 && s + v + b <= 4; b++) if ((e.jour ? 2 * s : 0) + (e.vent ? 2 * v : 0) + 2 * b >= besoin) return true; return false; };
    ok(faisable(e.eco ? 4 : 6), ou + ' : pas de solution sans fumée'); if (e.eco) ok(!faisable(6), ou + ' : l’astuce ne sert à rien');
  }
})));
// La série difficile : tous les calculs refaits à part, à partir des nombres du tirage.
const som2 = v => v.reduce((a, b) => a + b, 0), som = v => v.reduce((a, b) => a + b, 0);
const CALCUL = {
  kwh: n => n.p / 1000 * n.t, veille: n => n.p * n.j * 0.024, lampes: n => (50 - 10) / 1000 * n.n * n.t * n.j,
  douche: n => n.a * n.t - n.b * n.t, fuite: n => 7 * (24 * n.d), cubes: n => n.c / 1000 * n.n * n.j,
  total: n => som(n.v), moyenne: n => som(n.v) / 5, objectif: n => som(n.v) * (1 - n.p / 100),
  gapAn: n => n.kb * 0.2 - n.ka * 0.2, annees: n => (n.pa - n.pb) / (n.kb * 0.2 - n.ka * 0.2), dixAns: n => (n.pb + 10 * n.kb * 0.2) - (n.pa + 10 * n.ka * 0.2),
  autoKg: n => 0.2 * n.d, partage: n => 200 / n.n * n.d, semaineBus: n => (0.2 - 0.1) * 2 * n.d * 5,
  aire: n => n.a * n.b, part: n => n.a * n.b * n.p / 100, plants: n => n.a * n.b * n.p / 100 / n.e, baisse: n => 100 - 100 * n.b / n.a
};
/* Les six étapes : chaque mission une fois, et la ville entière à chaque étape. Les huit missions d'avant, dans chaque série, gardent leur id : les parties enregistrées restent justes. */
const AVANT = { 4: 'tri1 maison1 plage1 arbres1 tri2 maison2 plage2 jardin', 7: 'tri recycle temps sources mix eau mare trajets', 9: 'kwh litres semaine budget frigos co2 terrain enquete' };
ok(M.ETAPES.length === 6, 'six étapes'); M.ETAPES.forEach((x, e) => { ok(x.serie === ['4', '4', '7', '7', '9', '9'][e], 'étape ' + e + ' : série ' + x.serie); ok(x.missions.every(Boolean) && x.missions.length >= 5 && x.missions.length <= 6, 'étape ' + e + ' : ' + x.missions.length + ' missions'); ok([].concat(...x.missions.map(m => m.villes)).sort().join() === M.ORDRE.slice().sort().join(), 'étape ' + e + ' : la ville ne reverdit pas en entier, une fois chaque morceau'); });
Object.keys(AVANT).forEach(s => { const ids = M[s].map(m => m.id), places = [].concat(...M.ETAPES.filter(x => x.serie === s).map(x => x.missions.map(m => m.id))); ok(new Set(ids).size === ids.length && ids.slice().sort().join() === places.sort().join(), 'série ' + s + ' : chaque mission dans une étape et une seule'); ok(ids.slice(0, 8).join(' ') === AVANT[s], 'série ' + s + ' : une mission d’avant a changé de nom ou de place'); });
M.ETAPES[0].missions.forEach(m => { if (/fleurs|abris/.test(m.id)) ok(m.etapes.length === 1 && m.etapes[0].consigne.length <= 45, m.id + ' : à l’étoile, une seule phrase courte'); });
/* Les missions du doigt, règles réécrites à part */
const R = M.regles, trouve = (s, id) => M[s].find(m => m.id === id).etapes, perm = l => l.length < 2 ? [l] : [].concat(...l.map((x, i) => perm(l.filter((y, j) => j !== i)).map(p => [x].concat(p))));
const DUOS = { abris: { oiseau: 'nid', herisson: 'feuilles', poisson: 'eau', abeille: 'ruche' }, reparer: { aiguille: 'doudou', pompe: 'velo', adhesif: 'livre', tournevis: 'camion' }, hotel: { osmie: 'tiges', coccinelle: 'feuilles', cloporte: 'bois', perceOreille: 'paille' } };
Object.keys(DUOS).forEach(id => { const e = trouve(id === 'hotel' ? 7 : 4, id)[0]; ok(e.objets.every(o => DUOS[id][o.d] === o.va) && new Set(e.objets.map(o => o.va)).size === e.places.length, id + ' : chaque chose à sa place'); e.places.concat(e.objets).forEach(o => [o.d, o.apres].filter(Boolean).forEach(d => ok(new RegExp('O\\.' + d + ' =').test(dessins), id + ' : dessin absent, ' + d))); ok(e.objets.every(o => o.dire && o.dire.length > 25), id + ' : une chose sans explication'); });
{ const s = trouve(4, 'papillons')[0]; ok(s.sortes.length === 3 && s.max === 6, 'papillons : trois couleurs, six au plus'); }
{ let bons = 0; for (let m = 0; m < 64; m++) { const p = []; let mal = ''; for (let k = 0; k < 6 && !mal; k++) { const c = m >> k & 1 ? 'vert' : 'brun'; mal = R.compost(p, c); p.push(c); } if (!mal) { bons++; ok(p.join() === 'brun,vert,brun,vert,brun,vert', 'compost : ' + p); } else ok(trouve(7, 'compost')[0][mal], 'compost : pas d’explication pour ' + mal); } ok(bons === 1, 'compost : ' + bons + ' façons'); }
perm(['gravier', 'sable', 'coton']).forEach(p => { const r = R.filtre(p), bon = p.join() === 'gravier,sable,coton'; ok(!r === bon && (bon || trouve(7, 'filtre')[0][r]), 'filtre : ' + p + ' → ' + r); }); ok(R.filtre(['gravier', null, 'coton']) === 'vide', 'filtre : une couche manque');
trouve(9, 'panneau').forEach((e, k) => { const m = R.meilleur(e.soleils), moy = e.soleils.map(s => s * Math.PI / 180), vrai = Math.atan2(som2(moy.map(Math.sin)), som2(moy.map(Math.cos))) * 180 / Math.PI; ok(Math.abs(m.angle - vrai) <= 1, 'panneau ' + k + ' : meilleur angle ' + m.angle + ', attendu ' + vrai.toFixed(1)); ok(R.panneau(e.soleils, m.angle) && !R.panneau(e.soleils, m.angle + 15) && !R.panneau(e.soleils, m.angle - 15), 'panneau ' + k + ' : la bonne zone'); if (e.fixe) ok(e.soleils.every(s => !R.panneau(e.soleils, s)) , 'panneau ' + k + ' : suivre un seul Soleil ne suffit pas'); });
trouve(9, 'reserve').forEach(e => e.besoins.forEach(b => { const x = b / (e.rend[0] / e.rend[1]); ok(Math.abs(R.reserve(e.rend, b) - x) < 1e-9 && Math.abs(x - Math.round(x)) < 1e-9 && x <= 12, e.quoi + ' : ' + b + ' blocs demandent ' + x); ok(Math.floor((Math.round(x) - 1) * e.rend[0] / e.rend[1] + 1e-9) < b, e.quoi + ' : un bloc de moins suffirait'); }));
const vus = {};
M[9].forEach(m => { ok(new RegExp('\\b' + m.icone + '\\b').test(dessins), m.id + ' : icône absente'); m.etapes.forEach((e, k) => {
  const ou = m.id + ' ' + (k + 1);
  if (e.type === 'calcul') for (let t = 0; t < 400; t++) M.fabriquer(e).forEach(q => {
    const v = CALCUL[q.k](q.n), txt = [q.q, q.astuce, q.detail].join(' '), sans = s => s.replace(/\u00a0/g, '');
    (vus[q.k] = vus[q.k] || new Set()).add(q.r);
    ok(Math.abs(v - q.r) < 1e-6, ou + ' ' + q.k + ' : ' + q.r + ' au lieu de ' + v);
    ok(Number.isInteger(q.r) && q.r > 0 && q.r < 1e6, ou + ' ' + q.k + ' : réponse à taper impossible, ' + q.r);
    ok(q.detail.replace(/\u00a0(?=\d)/g, '').split(/[^\d]+/).includes(String(q.r)), ou + ' ' + q.k + ' : l’explication ne donne pas ' + q.r);
    ok(!/undefined|NaN|\d\.\d/.test(txt + JSON.stringify(q.doc)), ou + ' ' + q.k + ' : texte cassé, ' + txt);
    // chaque égalité écrite dans l'explication est vraie
    (sans(q.detail).match(/[\d,]+(?: [+−×÷] [\d,]+)+ = [\d,]+/g) || []).forEach(x => { const [g, d] = x.split(' = '); const val = Function('return ' + g.replace(/,/g, '.').replace(/−/g, '-').replace(/×/g, '*').replace(/÷/g, '/'))(); ok(Math.abs(val - +d.replace(',', '.')) < 1e-6, ou + ' ' + q.k + ' : égalité fausse, ' + x); });
    if (q.doc.t === 'barres') ok(q.doc.v.every(x => x > 0), ou + ' : barre vide');
  });
  if (e.type === 'budget') {
    const l = []; for (let i = 1; i < 1 << e.cartes.length; i++) { const c = e.cartes.filter((x, j) => i >> j & 1), cout = som(c.map(x => x.cout)); if (cout <= e.budget) l.push(som(c.map(x => x.gain))); }
    const best = Math.max(...l), but = e.mieux ? best : e.but, bons = l.filter(g => g >= but).length;
    ok(best === M.meilleurs(e.cartes, e.budget).gain, ou + ' : meilleur choix mal calculé');
    ok(bons >= 1 && bons <= l.length / 4, ou + ' : ' + bons + ' bons choix sur ' + l.length); if (e.mieux) ok(bons === 1, ou + ' : plusieurs meilleurs choix');
  }
}); });
Object.keys(CALCUL).forEach(k => ok(vus[k] && vus[k].size >= 3, k + ' : trop peu de tirages différents'));
ok(!/\d ans\b/.test(lire('index.html').replace(/<button type="button" class="age"[\s\S]*?<\/button>/g, '')), 'index.html : un âge est écrit');

// du code avalé par un commentaire de fin de ligne : l'indice restait allumé sur la mauvaise poubelle
jeu.split('\n').forEach((l, i) => ok(!/\s\/\/ .*\);\s*$/.test(l), 'jeu.js ligne ' + (i + 1) + ' : une instruction est cachée dans un commentaire'));
console.log(faux ? faux + ' erreur(s) sur ' + n + ' contrôles' : 'Tout est bon : ' + n + ' contrôles');
process.exit(faux ? 1 : 0);
