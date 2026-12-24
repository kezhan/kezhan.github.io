// node jeu-marche-noel/verifier.js : tire 3 000 parties par âge et recompte chaque commande. À 4 ans, tout ce que le client demande est
// dans les caisses et tient dans le panier, et la voix dit le bon compte. À 7 ans, le total et la monnaie tombent juste, et le client
// donne toujours assez. Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var source = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8').replace(/\r/g, '');
var n = 0, soucis = [];
function verif(ok, t) { n++; if (!ok && soucis.length < 40 && soucis.indexOf(t) < 0) soucis.push(t); }
function morceau(debut, fin) { var a = source.indexOf(debut), b = source.indexOf(fin, a); if (a < 0 || b < 0) { console.log('  ECHEC index.html a changé : je ne trouve plus « ' + (a < 0 ? debut : fin) + ' »'); process.exit(1); } return source.slice(a, b); }

// On prend dans la page les objets, les prix, les commandes et la phrase du client, sans l'écran. Le hasard est toujours le même.
var graine = 20241; function alea() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }
var Maths = {}; Object.getOwnPropertyNames(Math).forEach(function (k) { Maths[k] = Math[k]; }); Maths.random = alea;
var J = vm.runInNewContext(morceau('const alea =', '/* ================= dessins') + morceau('const S = {', 'function sou(') + morceau('const FEMININ', "addEventListener('pagehide'") + 'let etat;' +
  morceau('const NIV4', '/* ================= affichage') + ';({ S, NOM, NOMS, PRIX, OBJ4, OBJ7, NIV4, NIV7, SECOURS7, commande4, commande7, decoupe, phrase, mettre: e => { etat = e; } })', { Math: Maths });
var tours = { 4: +(/age === 4 \? (\d+) : (\d+);/.exec(source) || [])[1], 7: +(/age === 4 \? (\d+) : (\d+);/.exec(source) || [])[2] };
var panier = +(/etat\.panier\.length >= (\d+)/.exec(source) || [])[1], plateau = +(/etat\.rendu\.length >= (\d+)/.exec(source) || [])[1], tiroirs = JSON.parse((/elSources\.innerHTML = (\[[\d, ]+\])\.map\(v/.exec(source) || [])[1] || '[]');
verif(tours[4] > 0 && tours[7] > 0 && panier > 0 && plateau > 0 && tiroirs.length > 0, 'je ne trouve plus le nombre de clients, les places ou le tiroir-caisse');
function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }

/* les objets : un dessin, un nom et un prix chacun, tous différents */
var ids = Object.keys(J.PRIX); verif(new Set(Object.values(J.PRIX)).size === ids.length, 'deux objets ont le même prix');
verif(Object.keys(J.S).sort().join() === ids.slice().sort().join(), 'un objet sans prix, ou un prix sans dessin');
ids.forEach(function (id) { verif(Number.isInteger(J.PRIX[id]) && J.PRIX[id] >= 1 && J.PRIX[id] <= 20, id + ' : prix ' + J.PRIX[id]); verif(typeof J.NOM[id] === 'string' && J.NOM[id].trim().length > 2, id + ' : pas de nom'); });
var FEM = { pomme: 'une', boule: 'une', etoile: 'une', bougie: 'une', cloche: 'une' };   // écrit ici à part : un ou une
J.OBJ4.forEach(function (id) { verif(!!J.S[id], id + ' : pas de dessin'); verif(typeof J.NOMS[id] === 'string' && /[sx]( |$)/.test(J.NOMS[id]) && J.NOMS[id] !== J.NOM[id], id + ' : pas de pluriel'); });

for (var p = 0; p < 3000; p++) {
  /* 4 ans */
  var etat = { age: 4, dernier: 0 }; J.mettre(etat); var avant = 0;
  for (var t = 0; t < tours[4]; t++) {
    var c = etat.cmd = J.commande4(t), ou = '4 ans, client ' + (t + 1), niv = J.NIV4[Math.min(t, J.NIV4.length - 1)], tot = somme(c.lignes.map(function (l) { return l.n; })), bornes = niv.duo || niv.n;
    verif(c.lignes.length === (niv.duo ? 2 : 1) && c.lignes.every(function (l) { return Number.isInteger(l.n) && l.n >= 1 && J.OBJ4.indexOf(l.id) >= 0; }), ou + ' : commande mal formée');
    verif(new Set(c.lignes.map(function (l) { return l.id; })).size === c.lignes.length, ou + ' : deux fois le même objet');
    verif(tot >= bornes[0] && tot <= bornes[1] && tot <= panier, ou + ' : ' + tot + ' objets, hors des bornes ou du panier');
    verif(new Set(c.caisses).size === c.caisses.length && c.lignes.every(function (l) { return c.caisses.indexOf(l.id) >= 0; }), ou + ' : un objet demandé n’est dans aucune caisse');
    verif(t < 1 || c.caisses.length > 1, ou + ' : une seule caisse, rien à choisir'); verif(c.voulu.length === tot && c.lignes.every(function (l) { return c.voulu.filter(function (x) { return x === l.id; }).length === l.n; }), ou + ' : le panier attendu n’est pas la commande');
    if (!niv.duo) { verif(tot !== avant, ou + ' : le même nombre que le client d’avant'); avant = tot; }
    var dit = 'Je voudrais ' + c.lignes.map(function (l) { return l.n > 1 ? l.n + ' ' + J.NOMS[l.id] : (FEM[l.id] || 'un') + ' ' + J.NOM[l.id]; }).join(' et ') + ', s’il te plaît\u00a0!'; verif(J.phrase() === dit, ou + ' : la voix dit « ' + J.phrase() + ' » au lieu de « ' + dit + ' »');
  }
  /* 7 ans */
  etat = { age: 7, dernier: 0 }; J.mettre(etat); avant = 0;
  for (t = 0; t < tours[7]; t++) {
    var d = etat.cmd = J.commande7(t), la = '7 ans, client ' + (t + 1), n7 = J.NIV7[Math.min(t, J.NIV7.length - 1)], vrai = somme(d.unites.map(function (id) { return J.PRIX[id]; })), rendre = d.P - vrai;
    verif(d.total === vrai, la + ' : total ' + d.total + ' au lieu de ' + vrai); verif(vrai >= n7.t[0] && vrai <= n7.t[1] && vrai < 100, la + ' : total ' + vrai + ' hors des bornes');
    verif(d.unites.length >= 2 && d.unites.length <= 4, la + ' : ' + d.unites.length + ' objets'); verif(vrai !== avant, la + ' : le même total que le client d’avant'); avant = vrai;
    verif(rendre > 0, la + ' : le client donne ' + d.P + ' € pour ' + vrai + ' €'); verif(somme(d.paye) === d.P && d.paye.every(function (v) { return [5, 10, 20, 50].indexOf(v) >= 0; }), la + ' : les billets donnés ne font pas ' + d.P + ' €');
    var piece = J.decoupe(rendre); verif(somme(piece) === rendre && piece.length <= plateau && piece.every(function (v) { return tiroirs.indexOf(v) >= 0; }), la + ' : on ne peut pas rendre ' + rendre + ' €');
  }
}
// les commandes de secours, prises quand le hasard ne trouve pas
J.SECOURS7.forEach(function (u, i) { var s = somme(u.map(function (id) { return J.PRIX[id]; })), b = J.NIV7[i].t; verif(s >= b[0] && s <= b[1] && u.length >= J.NIV7[i].u[0] && u.length <= J.NIV7[i].u[1], 'commande de secours ' + (i + 1) + ' : ' + s + ' € ne convient pas'); });
verif(J.SECOURS7.length === J.NIV7.length && J.NIV7.length === tours[7] && J.NIV4.length === tours[4], 'un niveau par client');

// les phrases dites
var phrases = []; source.split('\n').forEach(function (l) { if (!/parler\(|consigne|textContent/.test(l)) return; (l.match(/'(?:[^'\\]|\\.)*'/g) || []).forEach(function (s) { s = s.slice(1, -1).replace(/\\u00a0/g, '\u00a0'); if (/[a-zà-ÿ’] [a-zà-ÿ]+ ?[a-zà-ÿ]/i.test(s) && !/[<>={}[\]]/.test(s)) phrases.push(s); }); });
verif(phrases.length >= 5, 'je ne trouve plus les phrases du jeu');
phrases.forEach(function (t) { verif(!/ {2}|\b(?:undefined|null|NaN)\b|�| [!?;:»]|[^\s\u00a0][!?;»]/.test(t), 'signe étrange dans « ' + t + ' »'); });

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, 6 000 parties, ' + phrases.length + ' phrases.');
process.exit(soucis.length ? 1 : 0);
