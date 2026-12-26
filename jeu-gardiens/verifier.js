/* Contrôle des missions des « Gardiens de la planète » : node jeu-gardiens/verifier.js
 * Les bonnes réponses sont réécrites ici, à part, d'après les consignes de tri françaises : une erreur dans missions.js se voit. */
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm');
const lire = f => fs.readFileSync(path.join(__dirname, f), 'utf8');
const boite = { window: {} }; vm.runInNewContext(lire('missions.js'), boite); vm.runInNewContext(lire('grands.js'), boite);
const M = boite.window.MISSIONS, dessins = lire('dessins.js'), jeu = lire('jeu.js');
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
    ok(/[Tt]ouche/.test(e.consigne), ou + ' : à 4 ans, la consigne parlée doit dire quoi toucher');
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
const som = v => v.reduce((a, b) => a + b, 0);
const CALCUL = {
  kwh: n => n.p / 1000 * n.t, veille: n => n.p * n.j * 0.024, lampes: n => (50 - 10) / 1000 * n.n * n.t * n.j,
  douche: n => n.a * n.t - n.b * n.t, fuite: n => 7 * (24 * n.d), cubes: n => n.c / 1000 * n.n * n.j,
  total: n => som(n.v), moyenne: n => som(n.v) / 5, objectif: n => som(n.v) * (1 - n.p / 100),
  gapAn: n => n.kb * 0.2 - n.ka * 0.2, annees: n => (n.pa - n.pb) / (n.kb * 0.2 - n.ka * 0.2), dixAns: n => (n.pb + 10 * n.kb * 0.2) - (n.pa + 10 * n.ka * 0.2),
  autoKg: n => 0.2 * n.d, partage: n => 200 / n.n * n.d, semaineBus: n => (0.2 - 0.1) * 2 * n.d * 5,
  aire: n => n.a * n.b, part: n => n.a * n.b * n.p / 100, plants: n => n.a * n.b * n.p / 100 / n.e, baisse: n => 100 - 100 * n.b / n.a
};
ok(M[9].length === 8 && new Set(M[9].map(m => m.ville)).size === 8 && M[9].every(m => M.ORDRE.includes(m.ville)), 'série difficile : huit missions, une par morceau de ville');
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
