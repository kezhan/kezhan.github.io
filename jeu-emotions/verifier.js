// node jeu-emotions/verifier.js : joue sur le papier toutes les missions des deux âges. La bonne réponse est là, une seule fois ;
// chaque erreur a son explication ; chaque visage et chaque objet demandés sont dessinés ; les textes sont pleins et bien écrits.
// Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var f = { window: {} }; f.window.window = f.window;
['decors.js', 'persos.js', 'missions.js'].forEach(function (n) { vm.runInNewContext(fs.readFileSync(path.join(__dirname, n), 'utf8'), f); });
var P = f.window.Persos, O = f.window.Decors.O, D = f.window.Missions, MOTS = D.MOTS;
var DE_BASE = ['joie', 'tristesse', 'colere', 'peur', 'surprise', 'degout'];   // les six visages connus à 4 ans
var n = 0, soucis = [];
function verif(ok, texte) { n++; if (!ok) soucis.push(texte); }
function uniques(t) { return new Set(t).size === t.length; }
function texte(t, ou) {
  if (typeof t !== 'string' || !t.trim()) { verif(false, ou + ' : texte vide'); return; }
  verif(t === t.trim() && !/ {2}|\b(?:undefined|null|NaN)\b|\[object|�|[<>{}\\]|'|\.\.\./.test(t), ou + ' : signe étrange dans « ' + t + ' »');
  verif(!/[^\s ][!?;»]|«\S/.test(t.replace(/[!?][!?»]/g, '!')), ou + ' : espace oubliée dans « ' + t + ' »');
}
function phrase(t, ou) { texte(t, ou); verif(/[.!?»…]$/.test(t || ''), ou + ' : pas de point final dans « ' + t + ' »'); }
function perso(q, ou) { verif(!!P.QUI[q], ou + ' : habitant inconnu ' + q); }
function visage(e, ou) { verif(!!P.EMO[e], ou + ' : visage non dessiné ' + e); }
function objet(o, ou) { verif(!!O[o], ou + ' : objet non dessiné ' + o); }

/* la bonne émotion est proposée, une fois ; les autres sont de vraies autres émotions */
function emotions(choix, cibles, ou, min) {
  verif(choix.length >= (min || 3), ou + ' : trop peu de réponses');
  verif(uniques(choix), ou + ' : deux fois la même réponse');
  choix.concat(cibles).forEach(function (e) { verif(!!MOTS[e], ou + ' : émotion sans mot ' + e); visage(e, ou); });
  return choix.filter(function (e) { return cibles.indexOf(e) >= 0; }).length;
}
/* des phrases à choisir : le bon compte de bonnes, une explication à chaque fausse (et à chaque bonne, si elle est montrée) */
function idees(l, attendu, bonnesDites, ou) {
  verif(l.filter(function (x) { return x.ok; }).length === attendu, ou + ' : ' + attendu + ' bonne(s) idée(s) attendue(s)');
  verif(l.some(function (x) { return !x.ok; }), ou + ' : aucune fausse idée');
  verif(uniques(l.map(function (x) { return x.t; })), ou + ' : deux fois la même idée');
  l.forEach(function (x) { texte(x.t, ou); if (!x.ok || bonnesDites) phrase(x.pq, ou + ', « ' + x.t + ' »'); });
}

Object.keys(MOTS).forEach(function (e) {
  var m = MOTS[e]; visage(e, 'mots'); texte(m.m, 'mots ' + e); texte(m.f, 'mots ' + e); phrase(m.def, 'mots ' + e); texte(m.signe.replace('{il}', 'il'), 'signe ' + e);
  if (DE_BASE.indexOf(e) >= 0) { texte(m.visage, 'visage ' + e); ['s', 'y', 'b'].forEach(function (k) { texte(D.PARTS[e][k], 'morceau ' + e); }); }
});
verif(uniques(Object.keys(MOTS).map(function (e) { return MOTS[e].m; })), 'deux émotions portent le même mot');
Object.keys(D.NIVEAUX).forEach(function (e) {
  var v = D.NIVEAUX[e]; texte(v.nom, 'thermomètre ' + e); verif(v.mots.length === 3 && uniques(v.mots.map(String)), 'thermomètre ' + e + ' : trois forces différentes');
  v.mots.forEach(function (p) { verif(p.length === 2, 'thermomètre ' + e + ' : masculin et féminin'); p.forEach(function (t) { texte(t, 'thermomètre ' + e); }); });
  [e + '1', e, e + '3'].forEach(function (x) { visage(x, 'thermomètre ' + e); });
});

var JEUX = {
  qui: function (m, ou) { verif(emotions([m.cible].concat(m.autres), [m.cible], ou) === 1, ou + ' : bonne réponse pas unique'); },
  fabrique: function (m, ou, d) {
    perso(m.qui, ou); verif(d.choix.indexOf(m.cible) >= 0, ou + ' : visage impossible à fabriquer'); emotions(d.choix, [m.cible], ou);
    ['s', 'y', 'b'].forEach(function (k) { verif(uniques(d.choix.map(function (e) { return JSON.stringify(P.EMO[e][k]); })), ou + ' : deux morceaux identiques'); });
  },
  scene: function (m, ou) {
    perso(m.qui, ou); objet(m.objet, ou); phrase(m.dit, ou); phrase(m.indice, ou); phrase(m.apres, ou);
    verif(emotions(m.choix, [m.cible], ou) === 1, ou + ' : bonne réponse pas unique');
    m.choix.forEach(function (e) { verif(DE_BASE.indexOf(e) >= 0, ou + ' : ' + e + ' trop difficile à 4 ans'); });
    var nom = P.QUI[m.qui].nom; verif((m.dit + m.apres).indexOf(nom) >= 0, ou + ' : le texte ne parle pas de ' + nom);
  },
  pareil: function (m, ou) { JEUX.qui(m, ou); },
  mot: function (m, ou) { perso(m.qui, ou); verif(emotions([m.emo].concat(m.autres), [m.emo], ou) === 1, ou + ' : bonne réponse pas unique'); },
  situation: function (m, ou) {
    perso(m.qui, ou); objet(m.objet, ou); phrase(m.texte, ou); phrase(m.indice, ou);
    verif(emotions(m.choix, [m.cible], ou) === 1, ou + ' : bonne réponse pas unique');
    verif(m.texte.indexOf(P.QUI[m.qui].nom) >= 0, ou + ' : le texte ne parle pas du bon habitant');
  },
  besoin: function (m, ou) { JEUX.situation(m, ou); idees(m.besoins, 1, true, ou); },
  phrase: function (m, ou) { JEUX.situation(m, ou); idees(m.causes, 1, false, ou); },
  thermo: function (m, ou) {
    perso(m.qui, ou); verif(!!D.NIVEAUX[m.emo], ou + ' : pas de thermomètre pour ' + m.emo);
    if (m.type === 'ordre') return;
    verif(m.type === 'niveau', ou + ' : tour inconnu ' + m.type); objet(m.objet, ou); phrase(m.texte, ou); phrase(m.pq, ou); phrase(m.autre, ou);
    verif(m.ok.length >= 1 && m.ok.length < 3 && uniques(m.ok) && m.ok.every(function (x) { return x >= 1 && x <= 3; }), ou + ' : forces acceptées impossibles');
  },
  idees: function (m, ou) {
    verif(m.quis.length === m.emos.length, ou + ' : un visage par habitant'); m.quis.forEach(function (q) { perso(q, ou); }); m.emos.forEach(function (e) { visage(e, ou); });
    objet(m.objet, ou); phrase(m.texte, ou); phrase(m.question, ou); idees(m.idees, m.n, true, ou); nombreDit(m.question, m.n, ou);
  },
  deux: function (m, ou) {
    perso(m.qui, ou); objet(m.objet, ou); phrase(m.texte, ou); phrase(m.apres, ou);
    verif(m.cibles.length === 2 && uniques(m.cibles) && emotions(m.choix, m.cibles, ou, 4) === 2, ou + ' : les deux émotions doivent être proposées');
  },
  cour: function (m, ou) {
    m.quis.forEach(function (q) { perso(q, ou); }); objet(m.objet, ou); phrase(m.texte, ou); phrase(m.fin, ou);
    m.etapes.forEach(function (e, i) {
      var la = ou + ', question ' + (i + 1); phrase(e.q, la);
      if (e.idees) { nombreDit(e.q, e.n, la); verif(e.idees.filter(function (x) { return x.ok; }).length >= e.n, la + ' : pas assez de bonnes idées'); idees(e.idees, e.idees.filter(function (x) { return x.ok; }).length, true, la); return; }
      verif(!!m.quis[e.de], la + ' : de qui parle-t-on ?'); phrase(e.indice, la); if (e.bravo) phrase(e.bravo, la);
      verif(e.q.indexOf(P.QUI[m.quis[e.de]].nom) >= 0, la + ' : la question nomme quelqu’un d’autre');
      var b = emotions(e.choix, e.cible, la); verif(b === 1 || (b > 1 && !!e.bravo), la + ' : ' + b + ' bonnes réponses sans le dire');
      verif(b < e.choix.length, la + ' : tout est juste');
    });
  }
};
function nombreDit(t, k, ou) { var mot = [, 'une', 'deux', 'trois', 'quatre'][k]; verif(new RegExp('Trouve ' + mot + ' ').test(t), ou + ' : la question n’annonce pas ' + k + ' idées'); }

var clesDites = {};
[4, 7].forEach(function (age) {
  var M = D.M[age];
  verif(M.length === 10 && uniques(M.map(function (d) { return d.id; })) && uniques(M.map(function (d) { return d.titre; })), age + ' ans : dix missions différentes');
  verif(D.CHEMINS[age].length === 2, age + ' ans : deux chemins'); D.CHEMINS[age].forEach(function (t) { texte(t, 'chemin'); });
  M.forEach(function (d) {
    var ou = age + ' ans, « ' + d.titre + ' »';
    texte(d.titre, ou); phrase(d.savoir, ou); perso(d.icone[0], ou); visage(d.icone[1], ou);
    if (d.jeu === 'respire') {
      perso(d.qui, ou); phrase(d.dit, ou); phrase(d.fin, ou); d.etats.forEach(function (e) { visage(e, ou); });
      verif(d.n >= 3 && d.etats.length === d.n + 1, ou + ' : un visage avant, puis un par respiration');
      if (d.thermo) verif(!!D.NIVEAUX[d.thermo], ou + ' : thermomètre inconnu');
      return;
    }
    clesDites[d.jeu] = 1;
    if (!JEUX[d.jeu]) { verif(false, ou + ' : jeu inconnu ' + d.jeu); return; }
    verif(d.manches.length >= 2 || d.jeu === 'cour', ou + ' : trop courte');
    d.manches.forEach(function (m, i) { JEUX[d.jeu](m, ou + ', tour ' + (i + 1), d); });
  });
});
Object.keys(JEUX).forEach(function (k) { if (k !== 'qui') verif(clesDites[k], 'le jeu « ' + k + ' » n’est contrôlé nulle part'); });

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + (D.M[4].length + D.M[7].length) + ' missions.');
process.exit(soucis.length ? 1 : 0);
