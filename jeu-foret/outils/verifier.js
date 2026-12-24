// Contrôle des enquêtes, sans navigateur : node outils/verifier.js
// Chaque enquête doit avoir une bonne réponse et une seule, des mauvaises réponses qui ont chacune leur explication,
// un dessin pour tout ce qu'elle montre, et des phrases bien ponctuées. Les faits eux-mêmes (qui hiberne, qui mange quoi)
// ont été relus à la main ; ce script vérifie qu'ils ne se contredisent pas d'une enquête à l'autre.
// Le jeu entier, joué dans un vrai navigateur : node outils/jouer.js
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm');
const F = require('../donnees.js'), bac = { window: {} };
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '..', 'dessins.js'), 'utf8'), bac);
const L = bac.window.Dessins.listes, A = F.ANIMAUX, O = F.OBJETS;
let erreurs = 0, total = 0;
const dire = (ok, quoi, detail) => { total++; if (!ok) erreurs++; console.log((ok ? '  ok   ' : '  FAUX ') + quoi + (!ok && detail ? ' : ' + detail : '')); };
const a = id => !!A[id] && L.animaux.includes(id), objet = id => (!!O[id] && L.objets.includes(id)) || a(id), abri = id => !!O[id] && L.abris.includes(id);

// la ponctuation française : apostrophe courbe, espace avant ? ! : ; et point final
const textes = [];
(function ramasser(x, ou) {
  if (typeof x === 'string') { if (/[ ’éèêàç]/.test(x)) textes.push([ou, x]); }
  else if (x && typeof x === 'object') Object.keys(x).forEach(k => ramasser(x[k], ou + '.' + k));
})(F, 'Foret');
const mal = textes.filter(([, t]) => /'/.test(t) || /[^ ][?!;]/.test(t) || /[^ \d]:/.test(t) || / [,.]/.test(t) || /  /.test(t));
dire(!mal.length, textes.length + ' phrases : apostrophes courbes, espace avant ? ! : ;', mal.map(m => m.join(' → ')).join(' | '));
const phrases = textes.filter(([ou]) => /bravo|faits|aide|piste|conseil|pourquoi|autres|question$/.test(ou)).filter(([, t]) => !/[.!?]$/.test(t));
dire(!phrases.length, 'chaque phrase dite finit par un point, un ! ou un ?', phrases.map(m => m.join(' → ')).join(' | '));

['4', '7'].forEach(age => {
  const qs = F.ENQUETES[age];
  console.log('\n' + age + ' ans : ' + qs.length + ' enquêtes');
  dire(new Set(qs.map(q => q.id)).size === qs.length, 'chaque enquête a son propre nom (la progression gardée en dépend)');
  dire(F.SAISONS.every(s => qs.some(q => q.saison === s.id)) && qs.every(q => F.SAISONS.some(s => s.id === q.saison)), 'les quatre saisons ont des enquêtes');
  let saisonsEnOrdre = true; qs.forEach((q, i) => { if (i && F.SAISONS.findIndex(s => s.id === q.saison) < F.SAISONS.findIndex(s => s.id === qs[i - 1].saison)) saisonsEnOrdre = false; });
  dire(saisonsEnOrdre, 'les enquêtes suivent l’ordre des saisons');
  qs.forEach(q => {
    let pb = '';
    const faux = (cond, quoi) => { if (cond && !pb) pb = quoi; };
    faux(!a(q.animal), 'animal sans dessin : ' + q.animal);
    faux(!A[q.animal] || !(A[q.animal].faits || []).length, 'pas de notes de carnet pour ' + q.animal);
    faux(!q.bravo, 'pas de phrase de fin');
    if (age === '4') {
      const dessin = q.genre === 'abri' ? abri : objet, autres = Object.keys(q.autres || {});
      faux(!['abri', 'repas'].includes(q.genre), 'genre inconnu');
      faux(!dessin(q.bon), 'bonne réponse sans dessin : ' + q.bon);
      faux(autres.length < 2, 'il faut au moins deux mauvaises réponses');
      faux(autres.includes(q.bon), 'la bonne réponse est aussi dans les mauvaises');
      autres.forEach(o => { faux(!dessin(o), 'mauvaise réponse sans dessin : ' + o); faux(!q.autres[o] || q.autres[o].length < 12, 'mauvaise réponse sans explication : ' + o); });
      faux(!/ \?$/.test(q.question), 'la question ne finit pas par « ? »');
    } else if (q.type === 'empreintes' || q.type === 'indices') {
      const autres = Object.keys(q.pourquoi || {});
      faux(autres.length < 2, 'il faut au moins deux faux suspects');
      faux(autres.includes(q.animal), 'le coupable est aussi dans les faux suspects');
      autres.forEach(o => { faux(!a(o), 'faux suspect sans dessin : ' + o); faux(q.pourquoi[o].length < 12, 'faux suspect sans explication : ' + o); });
      faux(q.indices.length !== 3, 'il faut trois indices');
      if (q.type === 'empreintes') { faux(!L.empreintes.includes(q.animal), 'pas de dessin d’empreinte'); faux(!['boue', 'neige'].includes(q.sol), 'sol inconnu'); faux(A[q.animal].empreinte !== q.animal, 'empreinte du carnet différente'); }
      else q.indices.forEach(i => faux(!(i.txt && (i.empreinte ? L.empreintes.includes(i.empreinte) : L.objets.includes(i.dessin))), 'indice sans dessin : ' + (i.dessin || i.empreinte)));
    } else if (q.type === 'chaine') {
      faux(q.maillons.length !== 3 || new Set(q.maillons).size !== 3, 'il faut trois maillons différents');
      faux(!q.maillons.every(objet), 'maillon sans dessin');
      faux(!(O[q.maillons[0]] && O[q.maillons[0]].plante), 'la chaîne ne commence pas par une plante');
      faux(!a(q.maillons[1]) && !O[q.maillons[1]], 'deuxième maillon inconnu'); faux(q.maillons[2] !== q.animal, 'le dernier maillon n’est pas l’animal de l’enquête');
      faux(q.maillons.slice(1).some(m => O[m] && O[m].plante), 'une plante au milieu de la chaîne');
    } else if (q.type === 'tri') {
      const ids = q.bacs.map(b => b.id);
      faux(new Set(ids).size !== ids.length, 'cases en double');
      faux(new Set(q.cartes.map(c => c.a)).size !== q.cartes.length, 'animal en double');
      q.cartes.forEach(c => { faux(!a(c.a), 'carte sans dessin : ' + c.a); faux(!ids.includes(c.bac), 'case inconnue : ' + c.bac); faux(!c.aide, 'carte sans explication : ' + c.a); faux(!c.piste || /hibern|migr|envol|afrique|dort |s’endort|tout froid/i.test(c.piste), 'première aide absente, ou qui donne la réponse : ' + c.a); });
      ids.forEach(id => faux(q.cartes.filter(c => c.bac === id).length < 2, 'la case ' + id + ' reçoit moins de deux animaux'));
      faux(!q.cartes.some(c => c.a === q.animal), 'l’animal de l’enquête n’est pas dans les cartes');
    } else faux(true, 'type inconnu : ' + q.type);
    dire(!pb, q.saison + ' · ' + q.id + (q.type ? ' [' + q.type + ']' : ' [' + q.genre + ']'), pb);
  });
});

// les faits ne se contredisent pas d'une enquête à l'autre
console.log('\nCohérence');
const tris = F.ENQUETES['7'].filter(q => q.type === 'tri'), dit = {};
tris.forEach(q => q.cartes.forEach(c => { (dit[c.a] = dit[c.a] || []).push(c.bac); }));
const contre = Object.keys(dit).filter(x => (dit[x].includes('vrai') && (dit[x].includes('reste') || dit[x].includes('migre') || dit[x].includes('repos'))) || (dit[x].includes('hiberne') && dit[x].includes('repos')) || (dit[x].includes('migre') && dit[x].length > 1 && !dit[x].every(b => b === 'migre')));
dire(!contre.length, 'hiver : aucun animal classé de deux façons contraires', contre.join(', '));
const mange = {};   // qui mange quoi, d'après les chaînes et les repas des 4 ans
F.ENQUETES['7'].filter(q => q.type === 'chaine').forEach(q => { mange[q.maillons[1]] = (mange[q.maillons[1]] || []).concat(q.maillons[0]); mange[q.maillons[2]] = (mange[q.maillons[2]] || []).concat(q.maillons[1]); });
const repasFaux = F.ENQUETES['4'].filter(q => q.genre === 'repas' && Object.keys(q.autres).some(o => (mange[q.animal] || []).includes(o)));
dire(!repasFaux.length, '4 ans : aucun « mauvais repas » n’est mangé par le même animal dans une chaîne des 7 ans', repasFaux.map(q => q.id).join(', '));
dire(Object.keys(A).every(x => L.animaux.includes(x)) && Object.keys(O).every(x => L.objets.includes(x) || L.abris.includes(x) || L.animaux.includes(x)), 'chaque animal et chaque objet nommé a son dessin');

console.log('\n' + (total - erreurs) + ' / ' + total + ' contrôles réussis' + (erreurs ? ' : ' + erreurs + ' à corriger' : ''));
process.exit(erreurs ? 1 : 0);
