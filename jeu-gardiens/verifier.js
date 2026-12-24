/* Contrôle des missions des « Gardiens de la planète » : node jeu-gardiens/verifier.js
 * Les bonnes réponses sont réécrites ici, à part, d'après les consignes de tri françaises : une erreur dans missions.js se voit. */
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm');
const lire = f => fs.readFileSync(path.join(__dirname, f), 'utf8');
const boite = { window: {} }; vm.runInNewContext(lire('missions.js'), boite);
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
const ORDRES = [['trognon', 'journal', 'chewing', 'conserve', 'sacPlastique', 'bouteillePlastique', 'bouteilleVerre'], ['riviere', 'usineEau', 'chateauEau', 'robinet'], ['maison', 'egouts', 'station', 'riviere'], ['algue', 'tetard', 'perche', 'heron']];
const suit = (cartes, ordre) => { const r = cartes.map(c => ordre.indexOf(c)); return r.every((v, i) => v >= 0 && (!i || v > r[i - 1])); };

['4', '7'].forEach(age => M[age].forEach(m => m.etapes.forEach((e, k) => {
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
// du code avalé par un commentaire de fin de ligne : l'indice restait allumé sur la mauvaise poubelle
jeu.split('\n').forEach((l, i) => ok(!/\s\/\/ .*\);\s*$/.test(l), 'jeu.js ligne ' + (i + 1) + ' : une instruction est cachée dans un commentaire'));
console.log(faux ? faux + ' erreur(s) sur ' + n + ' contrôles' : 'Tout est bon : ' + n + ' contrôles');
process.exit(faux ? 1 : 0);
