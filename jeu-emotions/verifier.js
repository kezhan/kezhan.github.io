// node jeu-emotions/verifier.js : joue sur le papier toutes les missions des deux âges. La bonne réponse est là, une seule fois ;
// chaque erreur a son explication ; chaque visage et chaque objet demandés sont dessinés ; les textes sont pleins et bien écrits.
// Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var f = { window: {} }; f.window.window = f.window;
['decors.js', 'persos.js', 'missions.js', 'grands.js', 'histoires.js', 'deux/enfants.js', 'deux/lieux.js', 'deux/histoires.js'].forEach(function (n) { vm.runInNewContext(fs.readFileSync(path.join(__dirname, n), 'utf8'), f); });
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

/* les petites histoires : tout est dessiné, trois choix, et au moins deux qui aident ; rien n'y est noté */
var HI = f.window.Histoires;
[4, 7, 9].forEach(function (a) {
  HI.sentir[a].forEach(function (e) { visage(e, 'histoires'); texte(HI.noms[e], 'histoires ' + e); });
  verif(HI[a].length === 4 && uniques(HI[a].map(function (H) { return H.id; })), 'histoires ' + a + ' : quatre différentes');
  HI[a].forEach(function (H) {
    var ou = 'histoire ' + H.id, page = function (p, x) { phrase(p[x], ou); verif(p.g.length > 0 && p.g.length < 4, ou + ' : habitants'); p.g.forEach(function (g) { if (g[0] !== 'moi') { perso(g[0], ou); visage(g[1], ou); } }); if (p.o) objet(p.o, ou); };
    texte(H.titre, ou); perso(H.icone[0], ou); visage(H.icone[1], ou); H.debut.concat(H.fin).forEach(function (p) { page(p, 't'); }); phrase(H.parler, ou);
    if (H.ressent.qui !== 'moi') { perso(H.ressent.qui, ou); phrase(H.ressent.dit, ou); }
    phrase(H.agir.q, ou); verif(H.agir.c.length === 3 && uniques(H.agir.c.map(function (c) { return c.t; })), ou + ' : trois choix');
    H.agir.c.forEach(function (c) { texte(c.t, ou); objet(c.i, ou); page(c, 'dit'); verif(!('ok' in c), ou + ' : un choix ne se note pas'); });
  });
});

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

/* la série la plus difficile : des questions qui s'enchaînent */
JEUX.suite = function (m, ou, d) {
  m.quis.forEach(function (q) { perso(q, ou); verif(m.texte.indexOf(P.QUI[q].nom) >= 0 || d.id === 'echelle' || m.besoins && m.quis.length === 2, ou + ' : l’histoire ne nomme pas ' + q); }); (m.emos || []).forEach(function (e) { visage(e, ou); }); objet(m.objet, ou); phrase(m.texte, ou);
  if (m.fin) phrase(m.fin, ou); verif(m.etapes.length === 1 || !!m.fin, ou + ' : pas de fin'); if (m.besoins) { verif(m.besoins.length === 2 && m.quis.length === 2, ou + ' : deux besoins'); m.besoins.forEach(function (t) { texte(t, ou); }); } if (m.message) verif(m.message.length === 4 && m.etapes.length === 4, ou + ' : quatre morceaux');
  verif(uniques(m.etapes.map(function (e) { return e.q; })), ou + ' : deux fois la même question');
  m.etapes.forEach(function (e, i) {
    var la = ou + ', question ' + (i + 1); phrase(e.q.replace('{nom}', 'Tom'), la); verif([e.mots, e.idees, e.tri, e.ordre, e.accord].filter(Boolean).length === 1, la + ' : une seule façon de répondre');
    if (e.mots) {
      phrase(e.indice, la); verif(!!m.quis[e.de], la + ' : de qui ?'); verif(uniques(e.mots) && e.mots.length > e.cible.length, la + ' : choix'); verif(e.cible.every(function (c) { return e.mots.indexOf(c) >= 0; }), la + ' : réponse absente');
      e.mots.forEach(function (x) { verif(!!(MOTS[x] || D.NUANCES[x]), la + ' : mot inconnu ' + x); }); if (e.cible.length > 1) verif(/deux/.test(e.q), la + ' : dire qu’il y en a deux'); verif(e.q.indexOf(P.QUI[m.quis[e.de]].nom) >= 0 || /\{nom\}/.test(e.q) || /^Et (si|s’il)/.test(e.q), la + ' : la question ne dit pas de qui on parle');
    } else if (e.idees) { if (e.n) verif(new RegExp('Trouve ' + [, 'une', 'deux'][e.n] + ' ').test(e.q), la + ' : nombre pas annoncé'); idees(e.idees, e.n || 1, true, la); verif(e.idees.length >= 3, la + ' : trop peu d’idées'); }
    else if (e.tri) { verif(e.tri.length === 2 && (e.bon === 0 || e.bon === 1), la + ' : deux choix'); phrase(e.pq, la); verif(e.bon === 1 === /supposition/.test(e.pq), la + ' : l’explication dit le contraire'); }
    else if (e.ordre) { verif(e.ordre.length >= 3 && uniques(e.ordre), la + ' : ordre'); e.ordre.forEach(function (t) { texte(t, la); }); phrase(e.apres, la); if (d.id === 'echelle') { var bas = -1; e.ordre.forEach(function (t) { var o = e.apres.toLowerCase().indexOf(t, bas + 1); verif(o > bas, la + ' : l’ordre dit après n’est pas le bon'); bas = o; }); } }
    else {
      verif(e.accord.length === 4 && uniques(e.accord.map(function (s) { return s.t; })), la + ' : quatre solutions'); verif(e.accord.filter(function (s) { return s.s[0] && s.s[1]; }).length === 1, la + ' : un seul accord'); e.accord.forEach(function (s) { texte(s.t, la); phrase(s.pq, la); verif(!!s.ok === (s.s[0] === 1 && s.s[1] === 1) && s.s.length === 2, la + ' : accord mal compté'); });
      // avec des nombres, on recalcule : minutes de jeu, heure de retour
      if (/au moins/.test(m.besoins[0])) e.accord.forEach(function (s) { var t = s.t.match(/\d+/g).map(Number), v = m.besoins.map(function (b) { return +/\d+/.exec(b)[0]; }); if (/puis jouer/.test(s.t)) t = [t[1] / 2, t[1] / 2]; else verif(t[0] + t[1] === 60, la + ' : une heure'); verif(t[0] >= v[0] === !!s.s[0] && t[1] >= v[1] === !!s.s[1], la + ' : minutes, ' + s.t); });
      if (/avant 16 h/.test(m.besoins[1])) e.accord.forEach(function (s) { verif(+/à (\d+) h$/.exec(s.t)[1] < 16 === !!s.s[1], la + ' : heure, ' + s.t); });
    }
  });
};
Object.keys(D.NUANCES).forEach(function (e) { var m = D.NUANCES[e]; visage(m.v, 'nuance ' + e); texte(m.m, 'nuance ' + e); texte(m.f, 'nuance ' + e); phrase(m.def, 'nuance ' + e); verif(!MOTS[e], 'nuance déjà connue ' + e); });
D.M[9].forEach(function (d) { verif(d.tire <= d.manches.length && d.tire >= 3, d.titre + ' : tirage'); var bons = [0, 0]; if (d.id === 'faits') { d.manches.forEach(function (m) { m.etapes.forEach(function (e) { bons[e.bon]++; }); }); verif(bons[0] === bons[1], 'faits : autant de faits que de suppositions'); } });

var clesDites = {};
[4, 7, 9].forEach(function (age) {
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

/* les deux côtés : chaque histoire a ses deux côtés complets ; tout ce qui est nommé est dessiné, dans le cadre ; rien n'y est noté */
var DC = f.window.DeuxCotes, EN = f.window.Enfants, LI = f.window.Lieux;
verif(DC.length >= 6 && DC.length <= 8 && uniques(DC.map(function (h) { return h.id; })) && uniques(DC.map(function (h) { return h.titre; })), 'deux côtés : de six à huit histoires différentes');
verif(DC.filter(function (h) { return h.tout; }).length === 4, 'deux côtés : quatre histoires toutes simples');
DC.forEach(function (h) {
  var ou = 'deux côtés, ' + h.id, qa = h.a.qui, qb = h.b.qui;
  function scene(s, la, avec) {
    var v = s.v || [0, 960]; verif(v[0] >= -200 && v[0] + v[1] <= 1000 && v[1] >= 400, la + ' : cadre ' + v); verif(s.g.length > 0 && s.g.length < 5, la + ' : personnages');
    s.g.forEach(function (g) {
      var o = g[3] || {}; verif(!!EN.QUI[g[0]], la + ' : inconnu ' + g[0]); visage(g[2], la); verif(g[1] - 40 >= v[0] && g[1] + 40 <= v[0] + v[1], la + ' : ' + g[0] + ' sort du cadre'); if (o.pose) verif(!!EN.BRAS[o.pose], la + ' : geste ' + o.pose); if (o.tient) objet(o.tient, la);
      verif(Object.keys(o).every(function (k) { return /^(pose|t|tient|taille|y|z|assis|court|pull|pans)$/.test(k); }), la + ' : réglage inconnu ' + Object.keys(o));
    });
    (s.o || []).concat(s.d || []).forEach(function (x) { objet(x[0], la); }); (s.m || []).forEach(function (m) { verif(!!LI.MEUBLES[m[0]], la + ' : meuble ' + m[0]); });
    if (s.dit) { verif(s.g.some(function (g) { return g[0] === s.dit[0]; }), la + ' : qui parle ?'); s.dit.slice(1).forEach(function (t) { verif(t.length <= 15, la + ' : bulle trop longue « ' + t + ' »'); }); }
    (avec || []).forEach(function (q) { verif(s.g.some(function (g) { return g[0] === q; }), la + ' : on ne voit pas ' + q); });
  }
  function choix(l, la) {
    verif(l.length === 3 && uniques(l.map(function (c) { return c.t; })), la + ' : trois choix'); l.forEach(function (c) { texte(c.t, la); verif(c.t.length <= 42, la + ' : choix trop long « ' + c.t + ' »'); objet(c.i, la); verif(!('ok' in c) && !('bon' in c), la + ' : un choix ne se note pas'); });
  }
  function essais(l, la) { choix(l, la); l.forEach(function (c) { phrase(c.dit, la); verif(c.dit.length <= 130, la + ' : effet trop long « ' + c.dit + ' »'); scene(c.s, la + ', ' + c.t); }); verif(uniques(l.map(function (c) { return JSON.stringify(c.s.g); })), la + ' : deux effets avec les mêmes visages'); }
  texte(h.titre, ou); verif(!!LI.FOND[h.lieu], ou + ' : lieu'); (h.meubles || []).forEach(function (m) { verif(!!LI.MEUBLES[m[0]], ou + ' : meuble'); }); scene(h.couv, ou); verif(qa !== qb, ou + ' : deux personnages');
  ['a', 'b'].forEach(function (c) {
    var q = h[c].qui, l = h[c].pas, la = ou + ', côté ' + c; verif(!!EN.QUI[q], la + ' : qui ?');
    verif(l.filter(function (x) { return x.essaie; }).length >= 1 && l.length >= 4, la + ' : on n’y agit pas assez'); verif(/^(?:Tu es|Cette fois, tu es) /.test(l[0].t), la + ' : dire d’abord qui l’on est');
    l.forEach(function (x, i) {
      var ici = la + ', étape ' + (i + 1); scene(x.s, ici, [q]);
      if (x.regarde) { phrase(x.regarde, ici); verif(x.c.length === 3, ici + ' : trois endroits'); x.c.forEach(function (p) { texte(p.n, ici); phrase(p.t, ici); verif(p.t.length <= 115, ici + ' : trop long'); var v = x.s.v; verif(p.x > v[0] + 25 && p.x < v[0] + v[1] - 25 && p.y < 470 && p.y > 480 - v[1] * .75 + 25, ici + ' : loupe hors du cadre, ' + p.n); }); }
      else if (x.essaie) { phrase(x.essaie, ici); essais(x.c, ici); }
      else { verif(/[.!?»…:]$/.test(x.t), ici + ' : pas de point final'); texte(x.t, ici); phrase(x.p, ici); objet(x.i, ici); verif(x.t.length <= 125 && x.p.length <= 75, ici + ' : trop long pour un petit écran'); }
    });
    phrase(h[c].devine.q, la); choix(h[c].devine.c, la + ', deviner'); phrase(h[c].devine.vrai, la); verif(h[c].devine.vrai.indexOf(EN.QUI[c === 'a' ? qb : qa].nom) >= 0, la + ' : la vérité doit parler de l’autre');
  });
  verif(h.ensemble.length === 3, ou + ' : trois moments ensemble');
  h.ensemble.forEach(function (x, i) { var la = ou + ', ensemble ' + (i + 1); scene(x.s, la, [qa, qb]); texte(x.t, la); [x.a, x.b].forEach(function (p) { phrase(p[0], la); objet(p[1], la); }); verif(x.a[0] !== x.b[0], la + ' : deux pensées pareilles'); });
  phrase(h.suite.q, ou); scene(h.suite.s, ou); essais(h.suite.c, ou + ', la suite'); phrase(h.fin.t, ou); scene(h.fin.s, ou + ', la fin', [qa, qb]); phrase(h.vrai.t, ou); objet(h.vrai.i, ou); if (h.vrai.plus) phrase(h.vrai.plus, ou);
});

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + (D.M[4].length + D.M[7].length + D.M[9].length) + ' missions, ' + DC.length + ' histoires des deux côtés.');
process.exit(soucis.length ? 1 : 0);
