// node verifier.js : relit toutes les missions. Chaque manche doit avoir une bonne réponse, une seule, des dessins qui existent,
// et aucune « mauvaise » réponse qui serait vraie d'après les tables de faits ci-dessous, écrites une seconde fois,
// indépendamment des missions. Sort avec le code 1 au moindre souci.
'use strict';
var D = require('./dessins.js'), V = require('./vues.js'), M = require('./missions.js');
var soucis = 0, vues = 0;
function veut(ok, ou, quoi) { if (!ok) { soucis++; console.log('  ECHEC ' + ou + ' : ' + quoi); } return ok; }
function distincts(l) { return l.every(function (x, i) { return l.indexOf(x) === i; }); }
function nu(v) { return String(v).replace('vue:', ''); }
function existe(v) { return /^vue:/.test(v) ? V.existe(nu(v)) : D.existe(v); }

/* ───────── les faits ───────── */
// tailles en micromètres : [au moins, au plus] pour un individu ordinaire
var TAILLE = { arbre: [4e6, 4e7], maison: [5e6, 1.2e7], elephant: [2.2e6, 4e6], chat: [4e5, 6e5], ballon: [2e5, 2.5e5], pomme: [6e4, 9e4], feuille: [4e4, 1.5e5], fraise: [2e4, 4e4], coccinelle: [5000, 9000], fourmi: [3000, 9000],
  daphnie: [1000, 3000], cyclope: [500, 2500], hydre: [2000, 10000], amibe: [200, 700], rotifere: [100, 500], vorticelle: [100, 400], sel: [100, 500], paramecie: [100, 300], closterie: [100, 500], diatomee: [20, 200], cellules: [20, 100], euglene: [35, 60], pollen: [15, 60], levure: [3, 10], chloroplastes: [3, 8], yaourt: [0.7, 5], spirogyre: [10, 100] };
// du plus grand au plus petit : chaque chose est contenue dans la précédente
var DEDANS = { feuille: ['arbre'], nervures: ['feuille'], cellules: ['feuille', 'nervures'], chloroplastes: ['cellules'], goutte: ['mareloin'], paramecie: ['goutte'], euglene: ['goutte'] };
var OEIL_MIN = 1000, LOUPE_MIN = 90;   // l'œil suffit dès 1 mm ; la loupe montre les détails jusque vers 0,1 mm
var FAMILLE = { levure: 'champignon', painmoisi: 'champignon', moisissure: 'champignon', daphnie: 'animal', hydre: 'animal', rotifere: 'animal', tardigrade: 'animal', diatomee: 'algue', spirogyre: 'algue', closterie: 'algue' };
var MM = { 'mm': 1000, 'cm': 10000, 'm': 1e6 };
var GRAD = [1e6, 1e5, 1e4, 1e3, 1e2, 10, 1];
// la seule réponse vraie de chaque question écrite, et ce que chaque vue montre
var VRAI = {
  'Pourquoi l’échantillon doit-il': 'Pour que la lumière le traverse', 'Pourquoi pose-t-on la lamelle': 'Pour ne pas enfermer de bulles d’air', 'À quoi sert la goutte d’eau': 'À la garder à plat et humide', 'On passe de × 10 à × 40': 'Elle est plus petite',
  'Qu’est-ce qu’une cellule': 'La plus petite brique du vivant', 'Voici des cellules d’oignon': 'Elles sont à l’abri de la lumière', 'Qu’est-ce qui rend les feuilles vertes': 'Les chloroplastes', 'Qui transforme le lait': 'Des bactéries', 'Pourquoi la pâte à pain gonfle': 'La levure y fait des bulles de gaz',
  'La levure de boulanger': 'Un champignon minuscule', 'Où la pâte à pain lève': 'Dans un endroit tiède', 'Est-ce que toutes les bactéries': 'Non, beaucoup sont utiles', 'La moisissure du pain': 'Un champignon', 'Comment la moisissure arrive': 'Ses spores volent dans l’air', 'Ta tranche de pain': 'Je ne la mange pas',
  'Quel aliment fait-on exprès': 'Le roquefort', 'La pénicilline est fabriquée': 'À arrêter des bactéries', 'Où le pain moisit-il': 'Dans un endroit humide et tiède', 'Comment obtenir des cristaux de sel': 'On laisse l’eau s’évaporer', 'Un cristal peut grandir': 'Non, il n’est pas vivant'
};
var MONTRE = { 'Où vois-tu des cellules de feuille': 'cellules', 'Laquelle de ces vues montre un yaourt': 'yaourt', 'Laquelle de ces vues montre la levure': 'levure', 'Laquelle de ces vues montre une moisissure': 'moisissure', 'Quelle est la vraie forme des grains de sel': 'sel', 'Laquelle de ces vues montre du sel': 'sel', 'Un seul de ces cristaux de neige': /^flocon6/ };
var CALCUL = [   // question, puis le résultat recalculé
  [/L’oculaire grossit (\d+) fois et l’objectif (\d+) fois/, function (a, b) { return a * b + ' fois'; }], [/Dans 1 mm, combien/, function () { return String(Math.round(1e-3 / 1e-6)); }], [/Dans 1 mètre, combien/, function () { return String(Math.round(1 / 1e-3)); }],
  [/^(\d+) paramécies de 0,(\d) mm/, function (n, d) { return n * d / 10 + ' mm'; }], [/^(\d+) cellules de (\d+) millièmes/, function (n, d) { return n * d / 1000 + ' mm'; }], [/^Une bactérie mesure (\d+) millièmes/, function (d) { return String(1000 / d); }],
  [/petit cube. Combien a-t-il de faces/, function () { return '6'; }], [/Combien de branches a un cristal/, function () { return '6'; }]
];
function longueur(s) { var m = /([\d,]+) (mm|cm|m)$/.exec(s); return m ? parseFloat(m[1].replace(',', '.')) * MM[m[2]] : null; }

/* ───────── les manches ───────── */
var REGLES = {
  choix: function (t, ou) {
    var n = t.mots ? Math.min(4, t.faux.length + 1) : t.n || 3, tous = [t.bon].concat(t.faux), cle, k;
    veut(t.faux.length >= n - 1, ou, 'pas assez de mauvaises réponses'); veut(distincts(tous), ou, 'deux réponses identiques : ' + tous.join(' / '));
    if (t.sujet) veut(existe(t.sujet), ou, 'dessin inconnu : ' + t.sujet);
    if (!t.mots) { tous.forEach(function (x) { veut(existe(x), ou, 'dessin inconnu : ' + x); if (!t.muet) veut(!!M.NOMS[nu(x)], ou, 'nom inconnu : ' + x); }); }
    // une réponse vraie, et une seule
    var dit = t.texte.split(' ').join(' ');
    if (/tout près/.test(t.texte)) { var o = nu(t.bon) === 'nervures' ? 'feuille' : nu(t.bon), s = nu(t.sujet) === 'nervures' ? 'feuille' : nu(t.sujet); veut(o === s, ou, 'le gros plan ne va pas avec l’objet'); veut(t.faux.every(function (f) { return (nu(f) === 'nervures' ? 'feuille' : nu(f)) !== s; }), ou, 'une autre carte montre le même objet'); return 'gros plan'; }
    for (k = 0; k < CALCUL.length; k++) if ((cle = CALCUL[k][0].exec(dit))) { var r = CALCUL[k][1].apply(null, cle.slice(1).map(Number)); veut(t.bon === r, ou, 'le calcul donne ' + r + ' et non ' + t.bon); var lb = longueur(t.bon); veut(t.faux.every(function (f) { return f !== r && (lb === null || Math.abs(longueur(f) - lb) > 1e-6); }), ou, 'une mauvaise réponse vaut la bonne'); return 'calcul'; }
    for (cle in MONTRE) if (dit.indexOf(cle) === 0) { var ok = function (x) { return MONTRE[cle] instanceof RegExp ? MONTRE[cle].test(nu(x)) : nu(x) === MONTRE[cle]; }; veut(ok(t.bon), ou, 'la bonne vue ne montre pas ce qui est demandé'); veut(!t.faux.some(ok), ou, 'une autre vue le montre aussi'); return 'vue'; }
    for (cle in VRAI) if (dit.indexOf(cle) === 0) { veut(t.bon === VRAI[cle], ou, 'réponse inattendue : ' + t.bon); veut(t.faux.indexOf(VRAI[cle]) < 0, ou, 'la vraie réponse est parmi les fausses'); return 'fait'; }
    veut(false, ou, 'question sans fait dans le vérificateur : « ' + t.texte + ' »');
  },
  tri: function (t, ou, m) {
    veut(existe(t.id), ou, 'dessin inconnu : ' + t.id); veut(m.bacs.filter(function (b) { return b.id === t.bon; }).length === 1, ou, 'bac inconnu : ' + t.bon); veut(!!t.mot, ou, 'sans nom');
    if (m.id === 'familles') { veut(FAMILLE[nu(t.id)] === t.bon, ou, nu(t.id) + ' n’est pas : ' + t.bon); return; }
    var p = /\(([\d,]+) (mm|cm)\)/.exec(t.mot), l = p ? longueur(p[1] + ' ' + p[2]) : TAILLE[nu(t.id)][0], bac = l >= OEIL_MIN ? 'oeil' : l >= LOUPE_MIN && m.id === 'instrument' ? 'loupe' : 'microscope'; veut(bac === t.bon, ou, t.mot + ' : ' + l + ' µm, plutôt « ' + bac + ' »');
    if (p && !/yeux|griffes|piquants/.test(t.mot)) { var T = TAILLE[nu(t.id)]; veut(l >= T[0] && l <= T[1], ou, 'taille annoncée fausse : ' + p[0]); }
    if (m.id === 'yeux' && t.bon === 'microscope') veut(TAILLE[nu(t.id)][1] <= 200, ou, 'peut-être visible à l’œil');
  },
  ordre: function (t, ou) {
    veut(t.suite.length >= 3 && distincts(t.suite), ou, 'suite trop courte ou doublon'); t.suite.forEach(function (x) { veut(existe(x), ou, 'dessin inconnu : ' + x); veut(!!(t.legendes && t.legendes[x]) || !!M.NOMS[nu(x)], ou, 'sans nom : ' + x); });
    for (var i = 1; i < t.suite.length; i++) { var a = nu(t.suite[i - 1]), b = nu(t.suite[i]);
      if (/plonge/.test(t.texte)) veut(DEDANS[b] && DEDANS[b].indexOf(a) >= 0, ou, b + ' n’est pas dans ' + a);
      else { veut(M.TAILLES[a] * 2 <= M.TAILLES[b], ou, a + ' et ' + b + ' : tailles trop proches'); veut(TAILLE[a][1] <= TAILLE[b][0] || a === 'yaourt' && b === 'levure', ou, a + ' peut être plus grand que ' + b); } }
    if (t.legendes) t.suite.forEach(function (x) { var s = t.legendes[x], n = parseFloat(/: ([\d,]+)/.exec(s)[1].replace(',', '.')), l = /millièmes/.test(s) ? n : n * MM[/(mm|cm)$/.exec(s)[1]]; veut(Math.abs(l - M.TAILLES[nu(x)]) < 1e-6 * l + 1e-9, ou, 'légende fausse : ' + s); });
  },
  loupe: function (t, ou) { veut(D.existe(t.cible) && t.autres.every(D.existe), ou, 'dessin inconnu'); veut(t.autres.indexOf(t.cible) < 0 && distincts(t.autres), ou, 'la bête cherchée est en double'); },
  plongee: function (t, ou) {
    veut(t.a < t.de, ou, 'on ne plonge pas'); if (t.bon) { veut(distincts([t.bon].concat(t.faux)), ou, 'doublon'); var d = V.PEUPLE.filter(function (p) { return p[0] === 'daphnie' && p[1] < 0; }); veut(d.length === 1 && Math.abs(longueur(t.bon) - d[0][3]) < 1, ou, 'la daphnie de gauche ne mesure pas ' + t.bon); t.faux.forEach(function (f) { var q = longueur(f) / d[0][3]; veut(q > 2.5 || q < 0.4, ou, 'réponse trop proche : ' + f); }); return; }
    var C = { feuille: ['nervure', 'cellule', 'chloroplaste'], mare: ['goutte', 'bacterie'].concat(V.PEUPLE.map(function (p) { return p[0]; })) }; veut(C[t.monde].indexOf(t.cible) >= 0, ou, 'cible absente de ce monde : ' + t.cible);
    var P = V.PEUPLE.filter(function (p) { return p[0] === t.cible && Math.hypot(p[1], p[2]) + p[5] < t.a * 0.42; }); if (V.betes.indexOf(t.cible) >= 0) { veut(P.length > 0, ou, 'aucune cible dans la vue d’arrivée'); veut(P.some(function (p) { return p[3] / t.a > 0.1; }), ou, 'cible trop petite à l’arrivée'); }
  },
  suivre: function (t, ou) { veut(V.betes.indexOf(t.qui) >= 0, ou, 'habitant inconnu'); },
  nettete: function (t, ou) { veut(V.existe(t.vue), ou, 'vue inconnue'); },
  vivier: function (t, ou) {
    var q = M.CHAMPS[t.champ].qui; veut(!!q[t.cible] && t.autres.every(function (a) { return !!q[a]; }), ou, 'habitant absent du champ'); veut(t.autres.indexOf(t.cible) < 0 && distincts(t.autres) && t.autres.length >= 2, ou, 'cible en double ou trop seule');
    [t.cible].concat(t.autres).forEach(function (a) { veut(q[a] >= TAILLE[a][0] && q[a] <= TAILLE[a][1], ou, a + ' : ' + q[a] + ' µm n’est pas une taille ordinaire'); });
  },
  microscope: function (t, ou) { veut(['oignon', 'elodee', 'mare'].indexOf(t.prep) >= 0, ou, 'préparation inconnue'); },
  lame: function (t, ou) {
    var o = t.ordre; veut(distincts(o.concat([t.leurre])) && o.every(D.existe) && D.existe(t.leurre), ou, 'outil en double ou inconnu'); veut(o[0] === 'lame' && /^eau/.test(o[1]) && o[o.length - 2] === 'lamelle' && o[o.length - 1] === 'platine', ou, 'ordre des gestes');
    veut(t.prep === 'mare' ? o.length === 4 && o[1] === 'eaumare' : o.length === 5 && o[2] === { oignon: 'peau', elodee: 'bout' }[t.prep], ou, 'échantillon');
  },
  planche: function (t, ou) { veut(['noyau', 'paroi', 'chloroplaste', 'vacuole'].indexOf(t.cible) >= 0, ou, 'partie inconnue'); },
  echelle: function (t, ou) {
    veut(existe(t.id), ou, 'dessin inconnu'); var T = TAILLE[nu(t.id)]; veut(t.taille >= T[0] && t.taille <= T[1], ou, 'taille fausse'); veut(t.taille === M.TAILLES[nu(t.id)], ou, 'taille différente ailleurs');
    veut(GRAD.filter(function (g, i) { return i && t.taille < GRAD[i - 1] && t.taille > g; }).length === 1, ou, 'pile sur une graduation');
    var m = /mesure ([\d,]+) (millièmes|mm|cm)/.exec(t.texte), l = m && parseFloat(m[1].replace(',', '.')) * (m[2] === 'millièmes' ? 1 : MM[m[2]]); veut(m && Math.abs(l - t.taille) < 1e-6 * l, ou, 'la phrase ne dit pas la bonne taille');
    var g = GRAD.filter(function (x) { return x > t.taille; }).pop(), NOM = { 1e6: '1 m', 1e5: '10 cm', 1e4: '1 cm', 1e3: '1 mm', 1e2: '0,1 mm', 10: '0,01 mm', 1: '0,001 mm' }; veut(t.fait.indexOf('moins que ' + NOM[g]) > 0 && t.fait.indexOf('plus que ' + NOM[g / 10]) > 0, ou, 'l’explication ne cite pas les bonnes graduations');
  }
};
[4, 7].forEach(function (age) {
  veut(M[age].length >= 8, age + ' ans', 'moins de 8 missions'); veut(distincts(M[age].map(function (m) { return m.id; })), age + ' ans', 'deux missions de même nom');
  M[age].forEach(function (m) {
    var ou0 = age + ' ans, ' + m.id; veut(existe(m.icone), ou0, 'icône inconnue'); veut(/[.!]$/.test(m.bilan), ou0, 'bilan sans point'); (m.bacs || []).forEach(function (b) { veut(existe(b.icone), ou0, 'icône de bac inconnue'); });
    for (var tour = 0; tour < 40; tour++) {
      var l = m.manches(); veut(l.length >= m.but, ou0, 'moins de manches que d’étoiles');
      l.forEach(function (s, i) {
        var t = s.gen ? s.gen() : s, ou = ou0 + ' n° ' + (i + 1); vues++; veut(!!t.texte && t.texte.length > 5, ou, 'sans consigne'); veut(!!t.fait && /[.!]$/.test(t.fait), ou, 'explication absente ou sans point');
        veut(!/'|  | ,|\.\.\.|undefined/.test(t.texte + t.fait + m.bilan), ou, 'typographie : ' + t.texte + ' / ' + t.fait); veut(age === 7 || t.fait.length < 90, ou, 'explication trop longue pour 4 ans');
        REGLES[t.type](t, ou, m);
      });
    }
  });
});
console.log(vues + ' manches relues, ' + (soucis ? soucis + ' souci(s)' : 'une seule bonne réponse partout.')); process.exit(soucis ? 1 : 0);
