// node verifier.js : relit toutes les missions. Chaque manche doit avoir une bonne réponse, une seule, des dessins qui existent,
// et aucune « mauvaise » réponse qui serait vraie d'après les tables de faits ci-dessous, écrites une seconde fois,
// indépendamment des missions. Sort avec le code 1 au moindre souci.
'use strict';
var D = require('./dessins.js'), V = require('./vues-grands.js'), M = require('./grands.js');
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
  [/L’oculaire grossit (\d+) fois et l’objectif (\d+) fois/, function (a, b) { return a * b + ' fois'; }], [/Dans 1 mm, combien/, function () { return String(Math.round(1e-3 / 1e-6)); }], [/Dans 1 mètre, combien .* (centi|milli)mètres/, function (u) { return u === 'centi' ? '100' : '1000'; }],
  [/^(\d+) paramécies de 0,(\d) mm/, function (n, d) { return n * d / 10 + ' mm'; }], [/^(\d+) cellules de (\d+) millièmes/, function (n, d) { return n * d / 1000 + ' mm'; }], [/^Une bactérie mesure (\d+) millièmes/, function (d) { return String(1000 / d); }],
  [/^Dans 1 cm, combien .* millimètres/, function () { return String(Math.round(1e-2 / 1e-3)); }], [/^La coccinelle mesure (\d+) mm et la fourmi (\d+) mm/, function (a, b) { return a - b + ' mm'; }], [/^(\d+) daphnies de (\d+) mm/, function (n, d) { return n * d + ' mm'; }],
  [/^(\d+) paramécies bout à bout font 1 mm.* faire (\d+) mm/, function (n, k) { return String(n * k); }], [/il tient (\d+) paramécies ou (\d+) levures/, function (a, b) { return b > a ? 'La levure' : 'La paramécie'; }],
  [/petit cube. Combien a-t-il de faces/, function () { return '6'; }], [/Combien de branches a un cristal/, function () { return '6'; }]
];
function dans(s) { var m = /(\d+) dans 1 mm/.exec(s); return m ? 1000 / m[1] : null; }   // « 20 dans 1 mm » : 50 µm chacun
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
    for (k = 0; k < CALCUL.length; k++) if ((cle = CALCUL[k][0].exec(dit))) { var r = CALCUL[k][1].apply(null, cle.slice(1).map(function (x) { return isNaN(x) ? x : +x; })); veut(t.bon === r, ou, 'le calcul donne ' + r + ' et non ' + t.bon); var lb = longueur(t.bon); veut(t.faux.every(function (f) { return f !== r && (lb === null || Math.abs(longueur(f) - lb) > 1e-6); }), ou, 'une mauvaise réponse vaut la bonne'); return 'calcul'; }
    for (cle in MONTRE) if (dit.indexOf(cle) === 0) { var ok = function (x) { return MONTRE[cle] instanceof RegExp ? MONTRE[cle].test(nu(x)) : nu(x) === MONTRE[cle]; }; veut(ok(t.bon), ou, 'la bonne vue ne montre pas ce qui est demandé'); veut(!t.faux.some(ok), ou, 'une autre vue le montre aussi'); return 'vue'; }
    for (cle in VRAI) if (dit.indexOf(cle) === 0) { veut(t.bon === VRAI[cle], ou, 'réponse inattendue : ' + t.bon); veut(t.faux.indexOf(VRAI[cle]) < 0, ou, 'la vraie réponse est parmi les fausses'); return 'fait'; }
    veut(false, ou, 'question sans fait dans le vérificateur : « ' + t.texte + ' »');
  },
  tri: function (t, ou, m) {
    veut(existe(t.id), ou, 'dessin inconnu : ' + t.id); veut(m.bacs.filter(function (b) { return b.id === t.bon; }).length === 1, ou, 'bac inconnu : ' + t.bon); veut(!!t.mot, ou, 'sans nom');
    if (m.id === 'familles') { veut(FAMILLE[nu(t.id)] === t.bon, ou, nu(t.id) + ' n’est pas : ' + t.bon); return; }
    var p = /\(([\d,]+) (mm|cm)\)/.exec(t.mot), l = p ? longueur(p[1] + ' ' + p[2]) : dans(t.mot) || TAILLE[nu(t.id)][0], bac = l >= OEIL_MIN ? 'oeil' : l >= LOUPE_MIN && m.id === 'instrument' ? 'loupe' : 'microscope'; veut(bac === t.bon, ou, t.mot + ' : ' + l + ' µm, plutôt « ' + bac + ' »');
    if ((p || dans(t.mot)) && !/yeux|griffes|piquants/.test(t.mot)) { var T = TAILLE[nu(t.id)]; veut(l >= T[0] && l <= T[1], ou, 'taille annoncée fausse : ' + t.mot); }
    if (m.id === 'yeux' && t.bon === 'microscope') veut(TAILLE[nu(t.id)][1] <= 200, ou, 'peut-être visible à l’œil');
  },
  ordre: function (t, ou) {
    veut(t.suite.length >= 3 && distincts(t.suite), ou, 'suite trop courte ou doublon'); t.suite.forEach(function (x) { veut(existe(x), ou, 'dessin inconnu : ' + x); veut(!!(t.legendes && t.legendes[x]) || !!M.NOMS[nu(x)], ou, 'sans nom : ' + x); });
    for (var i = 1; i < t.suite.length; i++) { var a = nu(t.suite[i - 1]), b = nu(t.suite[i]);
      if (/plonge/.test(t.texte)) veut(DEDANS[b] && DEDANS[b].indexOf(a) >= 0, ou, b + ' n’est pas dans ' + a);
      else { veut(M.TAILLES[a] * 2 <= M.TAILLES[b], ou, a + ' et ' + b + ' : tailles trop proches'); veut(TAILLE[a][1] <= TAILLE[b][0] || a === 'yaourt' && b === 'levure', ou, a + ' peut être plus grand que ' + b); } }
    if (t.legendes) t.suite.forEach(function (x) { var s = t.legendes[x]; if (dans(s)) { veut(dans(s) === M.TAILLES[nu(x)], ou, 'légende fausse : ' + s); return; } var n = parseFloat(/: ([\d,]+)/.exec(s)[1].replace(',', '.')), l = /millièmes/.test(s) ? n : n * MM[/(mm|cm)$/.exec(s)[1]]; veut(Math.abs(l - M.TAILLES[nu(x)]) < 1e-6 * l + 1e-9, ou, 'légende fausse : ' + s); });
  },
  loupe: function (t, ou) { veut(D.existe(t.cible) && t.autres.every(D.existe), ou, 'dessin inconnu'); veut(t.autres.indexOf(t.cible) < 0 && distincts(t.autres), ou, 'la bête cherchée est en double'); },
  plongee: function (t, ou) {
    veut(t.a < t.de, ou, 'on ne plonge pas'); if (t.bon) { veut(distincts([t.bon].concat(t.faux)), ou, 'doublon'); var d = V.PEUPLE.filter(function (p) { return p[0] === 'daphnie' && p[1] < 0; }); var e = /^entre (\d+) et (\d+) mm$/.exec(t.bon); veut(d.length === 1 && e && d[0][3] > e[1] * 1000 && d[0][3] < e[2] * 1000, ou, 'la daphnie de gauche ne mesure pas ' + t.bon); t.faux.forEach(function (f) { var q = longueur(f) / d[0][3]; veut(q > 2.5 || q < 0.4, ou, 'réponse trop proche : ' + f); }); return; }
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
    veut([1e7].concat(GRAD).filter(function (g, i, GRAD) { return i && t.taille < GRAD[i - 1] && t.taille > g; }).length === 1, ou, 'pile sur une graduation');
    if (t.entiers) {   // de 10 m à 1 mm en nombres entiers, puis « combien dans 1 mm »
      var n = /^(\d+) .* tiennent .* dans 1 mm\./.exec(t.texte), e = /mesure (\d+) (mm|cm|m)\./.exec(t.texte), lu = n ? 1000 / n[1] : e && e[1] * MM[e[2]], sup = [1e7].concat(GRAD).filter(function (x) { return x > t.taille; }).pop(), DIT = { 1e7: '10 m', 1e6: '1 m', 1e5: '10 cm', 1e4: '1 cm', 1e3: '1 mm' };
      veut(!n === !t.rang && (!n || +n[1] === t.rang), ou, 'le dessin n’en montre pas autant que la phrase'); veut(lu && Math.abs(lu - t.taille) <= 0.12 * t.taille && (n || lu === t.taille), ou, 'la phrase ne dit pas la bonne taille'); veut(n ? t.taille < 1000 && t.fait.indexOf('dans 1 mm') > 0 : t.fait.indexOf('moins que ' + DIT[sup]) > 0 && t.fait.indexOf('plus que ' + DIT[sup / 10]) > 0, ou, 'l’explication ne cite pas les bonnes graduations'); return;
    }
    var m = /mesure ([\d,]+) (millièmes|mm|cm)/.exec(t.texte), l = m && parseFloat(m[1].replace(',', '.')) * (m[2] === 'millièmes' ? 1 : MM[m[2]]); veut(m && Math.abs(l - t.taille) < 1e-6 * l, ou, 'la phrase ne dit pas la bonne taille');
    var g = GRAD.filter(function (x) { return x > t.taille; }).pop(), NOM = { 1e6: '1 m', 1e5: '10 cm', 1e4: '1 cm', 1e3: '1 mm', 1e2: '0,1 mm', 10: '0,01 mm', 1: '0,001 mm' }; veut(t.fait.indexOf('moins que ' + NOM[g]) > 0 && t.fait.indexOf('plus que ' + NOM[g / 10]) > 0, ou, 'l’explication ne cite pas les bonnes graduations');
  }
};
/* ───────── la troisième série : chaque réponse écrite une seconde fois, chaque calcul refait ───────── */
var VRAI9 = { 'Que transportent': 'L’oxygène', 'Que fait ce globule': 'Il avale des bactéries', 'Tu t’es égratigné': 'Les plaquettes', 'Pourquoi le sang': 'À cause de l’hémoglobine', 'Un globule rouge vit': 'Le corps le remplace', 'Le plus long neurone': 'Environ 1 mètre', 'Comment appelle-t-on des cellules': 'Un tissu', 'De quoi est fait un organe': 'De tissus, faits de cellules',
  'Pourquoi la cellule copie': 'Pour que chaque cellule ait un lot complet', 'Ton corps grandit': 'Elles deviennent plus nombreuses', 'Quand tu te coupes': 'Des cellules se divisent et comblent la coupure', 'Que manque-t-il': 'Un noyau', 'Un virus peut-il': 'Non, il lui faut une cellule', 'Un rhume est': 'Non, il n’agit que sur les bactéries', 'À quoi sert un vaccin': 'À entraîner les défenses du corps', 'Pourquoi se laver': 'Le savon décolle la graisse et les microbes',
  'Où se trouve l’ADN': 'Surtout dans le noyau', 'Déroulé, l’ADN': 'Environ 2 mètres', 'D’où vient l’ADN': 'Une moitié de chacun de ses deux parents de naissance', 'Avec la lumière': 'Du sucre et de l’oxygène', 'Dans quelle partie': 'Dans les chloroplastes', 'Il fait très chaud': 'Elle les ferme pour garder son eau', 'Une salade': 'L’eau entre dans les vacuoles et les gonfle', 'Les racines sont': 'Non, il n’y a pas de lumière', 'La nuit, sans': 'Elle respire, comme nous',
  '« La levure travaille': 'Seulement la température', 'Un pot de pâte': 'À comparer : c’est le témoin', 'Pot tiède': 'La levure travaille mieux au tiède', 'Sur la lame, tu vois': 'Une bulle d’air', 'Pourquoi ajoute-t-on': 'Pour mieux voir le noyau',
  'Laquelle de ces vues montre du sang': 'vue:sang', 'Laquelle de ces cellules transmet': 'vue:neurone', 'Lesquelles se raccourcissent': 'vue:muscle', 'Par où une feuille': 'vue:stomate', 'On a trouvé un échantillon': 'vue:bacterie' };
var CALCUL9 = [
  [/^La vue mesure (\d+) µm de large. (\d+) cellules/, function (l, n) { return l / n + ' µm'; }], [/grossie (\d+) fois, .* mesure (\d+) mm/, function (g, mm) { return mm * 1000 / g + ' µm'; }], [/^Convertis (\d+),(\d+) mm/, function () { return null; }],
  [/^À × (\d+), la vue mesure (\d+) µm de large. On passe à × (\d+)/, function (a, l, b) { return l * a / b + ' µm'; }], [/^Oculaire × (\d+) et objectif × (\d+)/, function (a, b) { return a * b + ' fois'; }], [/globule rouge mesure (\d+) µm.* pour faire (\d+) mm/, function (a, b) { return String(b * 1000 / a); }],
  [/après (\d+) divisions/, function (n) { var x = 1; while (n--) x += x; return String(x); }], [/toutes les (\d+) minutes. Au départ, il y en a (\d+). Combien après (\d+) heure/, function (m, n, k) { for (var t = 0; t < k * 60; t += m) n *= 2; return String(n); }], [/on compte (\d+) % de lettres A/, function (p) { return p + ' %'; }] ];
function choix9(t, ou) {
  var tous = [t.bon].concat(t.faux), k, c, r; veut(distincts(tous) && t.faux.length >= 1, ou, 'réponses en double : ' + tous.join(' / ')); if (t.sujet) veut(existe(t.sujet), ou, 'dessin inconnu : ' + t.sujet);
  if (!t.mots) veut(tous.every(existe) && tous.length === 4, ou, 'vue inconnue');
  if ((c = /en face de ([ATCG]+) \?$/.exec(t.texte))) { var P = ['AT', 'TA', 'CG', 'GC'], juste = function (x) { return x.length === c[1].length && x.split('').every(function (y, i) { return P.indexOf(c[1][i] + y) >= 0; }); }; veut(juste(t.bon) && !t.faux.some(juste) && t.faux.length === 3, ou, 'brin d’ADN'); return; }
  for (k = 0; k < CALCUL9.length; k++) if ((c = CALCUL9[k][0].exec(t.texte))) { r = k === 2 ? Math.round(parseFloat(c[1] + '.' + c[2]) * 1000) + ' µm' : CALCUL9[k][1].apply(null, c.slice(1).map(Number)); veut(t.bon === r && t.faux.indexOf(r) < 0 && t.faux.length === 3, ou, 'le calcul donne ' + r + ', on lit ' + tous.join(' / ')); veut(tous.every(function (x) { return !/,|NaN/.test(x) || t.faux.indexOf(x) >= 0; }), ou, 'nombre bizarre'); return; }
  for (c in VRAI9) if (t.texte.indexOf(c) === 0) { veut(t.bon === VRAI9[c], ou, 'réponse inattendue : ' + t.bon); return; }
  veut(false, ou, 'question inconnue du vérificateur : ' + t.texte);
}
var PLANTES = ['oignon', 'elodee', 'cellules', 'stomate'], ANIMAUX = ['joue', 'sang', 'neurone', 'muscle'], NM = { nm: 1, 'µm': 1e3, mm: 1e6 };
function regle9(t, ou, m) {
  if (t.type === 'choix') return choix9(t, ou);
  if (t.type === 'tri' && m.id === 'deuxmondes') { veut((t.bon === 'plante' ? PLANTES : ANIMAUX).indexOf(nu(t.id)) >= 0 && existe(t.id), ou, nu(t.id) + ' : ' + t.bon); return; }
  if (t.type === 'tri') { var p = /\(([\d,]+) (µm|mm)/.exec(t.mot), l = parseFloat(p[1].replace(',', '.')) * NM[p[2]]; veut(t.bon === (l > 1e5 ? 'oeil' : l > 200 ? 'optique' : 'electronique') && existe(t.id), ou, t.mot + ' : ' + t.bon); return; }
  veut(t.type === 'ordre' && t.suite.length >= 3 && distincts(t.suite) && t.suite.every(existe), ou, 'suite');
  if (/divise/.test(t.texte)) { veut(t.suite.join() === 'vue:mitose1,vue:mitose2,vue:mitose3,vue:mitose4', ou, 'ordre de la division'); return; }
  var v = t.suite.map(function (x) { var q = / : (\d+) (nm|µm|mm)$/.exec(t.legendes[x]); return q ? q[1] * NM[q[2]] : NaN; }); veut(v.every(function (x, i) { return !i || x > v[i - 1]; }), ou, 'tailles : ' + v.join(' '));
}
[4, 7, 9].forEach(function (age) {
  veut(M[age].length >= 8, 'série ' + age, 'moins de 8 missions'); veut(distincts(M[age].map(function (m) { return m.id; })), 'série ' + age, 'deux missions de même nom');
  M[age].forEach(function (m) {
    var ou0 = 'série ' + age + ', ' + m.id; veut(existe(m.icone), ou0, 'icône inconnue'); veut(/[.!]$/.test(m.bilan), ou0, 'bilan sans point'); (m.bacs || []).forEach(function (b) { veut(existe(b.icone), ou0, 'icône de bac inconnue'); });
    for (var tour = 0; tour < 40; tour++) {
      var l = m.manches(); veut(l.length >= m.but, ou0, 'moins de manches que d’étoiles');
      l.forEach(function (s, i) {
        var t = s.gen ? s.gen() : s, ou = ou0 + ' n° ' + (i + 1); vues++; veut(!!t.texte && t.texte.length > 5, ou, 'sans consigne'); veut(!!t.fait && /[.!]$/.test(t.fait), ou, 'explication absente ou sans point');
        veut(!/'|  | ,|\.\.\.|undefined/.test(t.texte + t.fait + m.bilan), ou, 'typographie : ' + t.texte + ' / ' + t.fait); veut(age > 4 || t.fait.length < 90, ou, 'explication trop longue pour 4 ans');
        if (age < 9) veut(!/\d,\d/.test(JSON.stringify(t)) && !/dixièmes? de/.test(t.texte + t.fait + m.bilan), ou, 'un nombre à virgule avant la troisième série : ' + t.texte);
        if (age === 9 && m.id !== 'echelle' && m.id !== 'calculs') regle9(t, ou, m); else REGLES[t.type](t, ou, m);
      });
    }
  });
});
console.log(vues + ' manches relues, ' + (soucis ? soucis + ' souci(s)' : 'une seule bonne réponse partout.')); process.exit(soucis ? 1 : 0);
