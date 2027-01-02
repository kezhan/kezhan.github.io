// Contrôle des enquêtes, sans navigateur : node outils/verifier.js
// Chaque enquête doit avoir une bonne réponse et une seule, des mauvaises réponses qui ont chacune leur explication,
// un dessin pour tout ce qu'elle montre, et des phrases bien ponctuées. Les faits eux-mêmes (qui hiberne, qui mange quoi)
// ont été relus à la main ; ce script vérifie qu'ils ne se contredisent pas d'une enquête à l'autre.
// Le jeu entier, joué dans un vrai navigateur : node outils/jouer.js
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm');
const F = require('../annees.js'), GESTES = require('../gestes.js'), bac = { window: {} };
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
  qs.forEach(q => {
    let pb = '';
    const faux = (cond, quoi) => { if (cond && !pb) pb = quoi; };
    faux(!a(q.animal), 'animal sans dessin : ' + q.animal);
    faux(!A[q.animal] || !(A[q.animal].faits || []).length, 'pas de notes de carnet pour ' + q.animal);
    faux(!q.bravo, 'pas de phrase de fin');
    if (q.type === 'geste') faux(!GESTES.gestes.includes(q.geste), 'geste inconnu : ' + q.geste);
    else if (age === '4') {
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

// les six étapes : chaque enquête est dans une étape et une seule, les saisons se suivent, et chaque étape a une enquête où l'on agit
console.log('\nLes six étapes');
const rang = q => F.SAISONS.findIndex(s => s.id === q.saison), rangees = [];
F.ETAPES.forEach((e, k) => {
  const l = e.enquetes; l.forEach(q => q && rangees.push(e.serie + q.id));
  dire(l.every(Boolean) && l.length >= 5 && l.every((q, i) => !i || rang(q) >= rang(l[i - 1])) && F.SAISONS.every(s => l.some(q => q.saison === s.id)), 'étape ' + (k || '★') + ' : ' + l.length + ' enquêtes, les quatre saisons, dans l’ordre');
  dire(l.filter(q => q.type === 'geste').length === 1 && F.SAISONS.some(s => s.id === e.conseil), 'étape ' + (k || '★') + ' : une enquête où l’on agit, un conseil');
});
const toutes = ['4', '7', '9'].flatMap(s => F.ENQUETES[s].map(q => s + q.id));
dire(rangees.length === toutes.length && new Set(rangees).size === toutes.length && toutes.length === 34, '34 enquêtes, chacune dans une seule étape', toutes.filter(x => !rangees.includes(x)).join(', '));
const ANCIENNES = '4mesange 4grenouille 4lapin 4renard 4pic 4ecureuil 4herisson 4chouette 4chevreuil 4blaireau 7cerf 7chaine-mesange 7blaireau 7sanglier 7chaine-renard 7ecureuil 7hiver-arrive 7chaine-chouette 7lapin 7vrai-sommeil 9cle-arbres 9reseau-printemps 9cernes-ete 9mesure-ete 9reseau-automne 9cle-animaux 9cernes-hiver 9mesure-hiver'.split(' ');
dire(ANCIENNES.every(x => toutes.includes(x)), 'les 28 enquêtes d’avant gardent leur nom : les anciennes parties restent valables');
const PATTES = { fourmi: 6, carabe: 6, araignee: 8, cloporte: 14, ver: 0, escargot: 0 };
Object.keys(GESTES.BETES).forEach(b => { const B = GESTES.BETES[b], d = B.n ? (B.s().match(/^<path d="([^"]+)"/)[1].match(/M/g) || []).length : 0; dire(B.n === PATTES[b] && d === B.n, B.nom + ' : ' + B.n + ' pattes annoncées, autant dessinées', d + ' dessinées'); });
dire(GESTES.CAS.every(c => { let n = 0; while (n < c[0] || 2 * n < c[1]) n++; return n === c[2]; }), 'pelotes : le plus petit nombre de mulots est juste');
dire(GESTES.OMBRES.every(o => o[0] === parseFloat(o[1].replace(',', '.')) && Math.abs(o[3] * o[0] - o[2]) < 1e-9), 'ombres : hauteur × ombre du bâton = ombre de l’arbre');
dire(GESTES.PISTES.every(p => GESTES.TRACES[p.a] && L.empreintes.includes(p.a)) && Object.keys(GESTES.TRACES).every(x => L.empreintes.includes(x)), 'chaque piste a ses empreintes');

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


/* ---------- la série difficile (grands.js) : 400 tirages par enquête, chaque réponse recalculée ici, sans se servir des calculs du jeu ---------- */
{
  const G = require('../grands.js'), nb = t => parseFloat(String(t).replace(/\u00a0/g, ' ').replace(',', '.')), pbs = {}, note = (ok, q, t) => { if (!ok) (pbs[q] = pbs[q] || new Set()).add(t); };
  // ce que l'on sait de chaque arbre et de chaque animal, écrit à part : la clé doit mener au bon nom
  const SAIT = { pin: 'aiguilles deux', epicea: 'aiguilles', marronnier: 'folioles main', frene: 'folioles', erable: 'lobes pointes', chene: 'lobes', chataignier: 'dents longue', bouleau: 'dents', hetre: '', chauvesouris: 'poils ailes', herisson: 'poils', chouette: 'plumes yeux os', pic: 'plumes os', grenouille: 'os', chenille: 'pattes', ver: '' };
  const atteints = new Set(), manges = { printemps: 'feuilleChene>chenille>mesange>chouette gland>mulot>chouette mulot>renard herbe>lapin>renard', automne: 'feuilleChene>ver>sanglier ver>herisson>blaireau ver>blaireau gland>mulot>renard mulot>chouette gland>sanglier' };
  const plantes = ['feuilleChene', 'gland', 'herbe'], egal = (a, b) => a.slice().sort().join() === b.slice().sort().join();
  for (const q of G.ENQUETES) for (let t = 0; t < 400; t++) {
    const E = G.fabriquer(q), i = q.id; note(E.length >= 4 && E.length <= 14, i, 'nombre d’étapes ' + E.length);
    E.forEach((e, k) => {
      const texte = [e.q, e.aide, e.dit, e.ok].join(' '); note(!/undefined|NaN|null|\d\.\d|  /.test(texte) && e.aide && e.dit && (e.ok || e.vite), i, 'texte : ' + texte); note(e.q.length < 125, i, 'question longue : ' + e.q);
      if (e.r === 'choix') { note(new Set(e.choix).size === e.choix.length && e.choix.filter(c => c === e.bon).length === 1 && e.choix.length >= 2 && e.choix.length <= 4, i, 'choix ' + e.choix + ' / ' + e.bon); note(e.choix.every(c => !(nb(c) <= 0)), i, 'choix impossible ' + e.choix); }
      const v = e.v, n = (e.q.match(/\d+(,\d+)?/g) || []).map(nb), b = nb(e.bon);
      if (v.cle) {
        const K = v.cle === 'feuille' ? G.ARBRES : G.BETES, cle = Object.keys(K.question).find(x => K.question[x] === e.q); note(e.bon === (SAIT[v.x].split(' ').includes(cle) ? 'Oui' : 'Non'), i, v.x + ' ' + cle + ' : ' + e.bon);
        const suite = K.suite[cle][e.bon === 'Oui' ? 0 : 1]; if (suite[0] === '=') { note(suite === '=' + v.x && !e.vite, i, v.x + ' arrive à ' + suite); atteints.add(v.x); } else note(E[k + 1].q === K.question[suite], i, 'suite de ' + cle);
      } else if (v.reseau) {
        const fl = []; manges[v.reseau].split(' ').forEach(c => c.split('>').forEach((x, j, l) => { if (j && !fl.some(f => f[0] === l[j - 1] && f[1] === x)) fl.push([l[j - 1], x]); })); const R = G.RESEAUX[v.reseau]; note(egal(fl.map(String), R.fleches.map(String)), i, 'flèches');
        const qui = x => fl.filter(f => f[0] === x).map(f => f[1]), quoi = x => fl.filter(f => f[1] === x).map(f => f[0]), tous = Object.keys(R.places), nommes = tous.filter(x => e.q.includes(G.NOMS[x].replace(/^(le|la) /, '')));
        const chemins = x => quoi(x).length ? quoi(x).reduce((s, y) => s + chemins(y), 0) : 1, long = x => 1 + Math.max(0, ...quoi(x).map(long)); let juste;
        if (/producteurs/.test(e.q)) juste = tous.filter(x => !quoi(x).length); else if (/omnivore/.test(e.q)) juste = tous.filter(x => quoi(x).some(y => plantes.includes(y)) && quoi(x).some(y => !plantes.includes(y)));
        else if (/tout ce que mange/.test(e.q)) juste = quoi(nommes[0]); else if (/ceux qui mangent des vers/.test(e.q)) juste = qui('ver'); else if (/plus rien/.test(e.q)) juste = qui(v.sans).filter(x => quoi(x).every(y => y === v.sans)); else if (/au moins une partie/.test(e.q)) juste = qui(v.sans);
        if (juste) note(juste.length && egal(juste, e.bon), i, e.q + ' ' + e.bon + ' / ' + juste); else note(b === (/plus longue/.test(e.q) ? Math.max(...tous.map(long)) : chemins(nommes[0])), i, e.q + ' ' + e.bon);
        const px = 320; tous.forEach(x => tous.forEach(y => { if (x < y) note(Math.hypot(R.places[x][0] - R.places[y][0], R.places[x][1] - R.places[y][1]) * px / 100 > 56, i, x + ' et ' + y + ' se touchent'); }));
        fl.forEach(f => tous.forEach(x => { if (f.includes(x)) return; const [a, c] = f.map(z => R.places[z]), p = R.places[x], u = Math.max(0, Math.min(1, ((p[0] - a[0]) * (c[0] - a[0]) + (p[1] - a[1]) * (c[1] - a[1])) / ((c[0] - a[0]) ** 2 + (c[1] - a[1]) ** 2))); note(Math.hypot(a[0] + u * (c[0] - a[0]) - p[0], a[1] + u * (c[1] - a[1]) - p[1]) > 9, i, 'la flèche ' + f + ' passe sur ' + x); }));
      } else if (v.cernes) {
        const L = v.cernes.larg, m = Object.fromEntries(v.cernes.marques || []), secs = L.filter(x => x < 0.6); note(L.every(x => x < 0.6 || x >= 0.9), i, 'cerne ni mince ni large'); note(L.length <= 13, i, 'trop de cernes');
        let j; if (/années a-t-il vécu/.test(e.q)) j = L.length; else if (/cerne A \?/.test(e.q) && /quelle année/.test(e.q)) j = 2025 - m.A; else if (/très sèches/.test(e.q)) j = secs.length; else if (/incendie/.test(e.q)) { j = 2025 - v.cernes.feu; note(L[v.cernes.feu] > 0.6, i, 'incendie dans un cerne mince'); } else if (/âge avait/.test(e.q)) j = L.length - m.B; else if (/séparent/.test(e.q)) j = m.B - m.A; else if (/diamètre/.test(e.q)) j = n[0] * n[1] * 2 / 10;
        if (/très sèche \?/.test(e.q)) { const p = Object.keys(m).sort((x, y) => L[m[x]] - L[m[y]]); note(e.bon === p[0] && L[m[p[1]]] > 0.8, i, 'année sèche'); } else note(b === j, i, e.q + ' ' + e.bon + ' / ' + j);
        Object.values(m).forEach((x, z, l) => l.forEach((y, w) => { if (z < w) note(Math.abs(x - y) > 1, i, 'repères trop proches'); }));
      } else if (v.regle) {
        const r = v.regle, borne = { chevreuil: [4, 5], sanglier: [5, 7], cerf: [7, 9] }; note(r.de + r.long <= 13, i, 'la trace sort de la règle'); if (/longueur/.test(e.q)) note(b === r.long, i, 'longueur'); else { const l = Object.keys(borne).filter(x => r.long > borne[x][0] - 0.01 && r.long < borne[x][1] + 0.01); note(l.length === 1 && l[0] === r.animal && e.bon.toLowerCase().startsWith(r.animal), i, 'animal ' + l + ' ' + e.bon); }
      } else if (v.pas) note(Math.abs(b * 100 - n[0] * n[1]) < 1e-9, i, 'pas'); else if (v.bond) note(b * n[0] === n[1], i, 'bonds'); else if (v.piste) note(b === n[0] * (/heure et demie/.test(e.q) ? 1.5 : 0.5), i, 'vitesse');
      else if (v.croise) note(e.bon.toLowerCase() === 'le ' + v.croise[1] && v.croise[0] !== v.croise[1], i, 'croisement'); else if (v.neige) note(e.bon.startsWith({ nettes: 'Après', moitie: 'Pendant', pleines: 'Avant' }[v.neige.etat]) && e.q.includes({ nettes: 'bien nettes', moitie: 'à moitié', pleines: 'presque effacées' }[v.neige.etat]), i, 'neige'); else note(false, i, 'dessin inconnu');
      const svg = v.reseau ? '' : G.dessiner(v, global.window ? window.Dessins : { objet: () => '', empreinteBrute: () => '' }); note(!/undefined|NaN/.test(svg), i, 'dessin');
    });
  }
  G.ENQUETES.forEach(q => dire(!pbs[q.id], 'série difficile, ' + q.id + ' : 400 tirages justes', pbs[q.id] ? [...pbs[q.id]].slice(0, 4).join(' | ') : ''));
  dire(Object.keys(SAIT).every(x => atteints.has(x)), 'chaque arbre et chaque animal des clés est proposé et atteint', Object.keys(SAIT).filter(x => !atteints.has(x)).join(', '));
  dire(F.SAISONS.every(s => G.ENQUETES.filter(q => q.saison === s.id).length === 2) && new Set(G.ENQUETES.map(q => q.id)).size === 8 && new Set(G.ENQUETES.map(q => q.animal)).size === 8 && G.ENQUETES.every(q => A[q.animal] && q.bravo), 'huit enquêtes difficiles, deux par saison, un animal chacune');
}

console.log('\n' + (total - erreurs) + ' / ' + total + ' contrôles réussis' + (erreurs ? ' : ' + erreurs + ' à corriger' : ''));
process.exit(erreurs ? 1 : 0);
