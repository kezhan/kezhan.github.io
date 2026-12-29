// Les étapes « grands » (CM1, CM2, 6e) : onze étapes où l'on raisonne sur la carte. Lu par jeu.js et par verifier.js, qui refait chaque réponse.
// Mêmes questions que dans missions.js, avec en plus :
//   - suite : plusieurs cibles à toucher dans l'ordre (bon vaut alors la première) ;
//   - figure : un tableau, des barres ou une coupe, montrés dans le panneau (dessinés par jeu.js) ;
//   - regle : [ville, ville], un trait tracé sur la carte entre deux villes ; fixe : les réponses gardent leur ordre ;
//   - etapes, preuve : de quoi refaire le calcul dans verifier.js.
(function (racine) {
  'use strict';
  var M = typeof module !== 'undefined' && module.exports ? require('./missions.js') : racine.MISSIONS, R = M.REPERES;
  var REG = Object.keys(M.AIDE_REGION).map(function (r) { return 'region:' + r; }), MAS = ['alpes', 'pyrenees', 'central', 'vosges', 'jura'].map(function (r) { return 'massif:' + r; });
  function V(t) { return t.map(function (v) { return 'ville:' + v; }); }
  function nv(v) { return M.nomVille(v).replace('Orleans', 'Orléans'); }
  function copie(o, p) { Object.keys(p || {}).forEach(function (k) { o[k] = p[k]; }); return o; }
  function mots(id, t, liste, bon, aide, plus) {      // une question à réponses écrites : bon est l'une d'elles, mot pour mot
    if (liste.indexOf(bon) < 0) throw new Error('grands ' + id + ' : la bonne réponse manque');
    return copie({ id: id, t: t, choix: liste.map(function (m, i) { return { id: 'r' + i, mot: m }; }), bon: 'r' + liste.indexOf(bon), aide: aide }, plus);
  }
  function carte(id, t, cibles, bon, aide, plus) { return copie({ id: id, t: t, cibles: cibles, bon: bon, aide: aide }, plus); }
  function suite(id, t, cibles, ordre, aide, plus) { return copie({ id: id, t: t, cibles: cibles, bon: ordre[0], suite: ordre, aide: aide }, plus); }

  // ---------- 1. les chefs-lieux ----------
  var CHEF = { hdf: 'lille', ges: 'strasbourg', bfc: 'dijon', bre: 'rennes', nor: 'rouen', idf: 'paris', cvl: 'orleans', pdl: 'nantes', naq: 'bordeaux', occ: 'toulouse', ara: 'lyon', paca: 'marseille', cor: 'ajaccio' };
  var DU = { hdf: 'des Hauts-de-France', ges: 'du Grand Est', bfc: 'de la Bourgogne-Franche-Comté', bre: 'de la Bretagne', nor: 'de la Normandie', idf: 'de l’Île-de-France', cvl: 'du Centre-Val de Loire', pdl: 'des Pays de la Loire',
    naq: 'de la Nouvelle-Aquitaine', occ: 'de l’Occitanie', ara: 'de l’Auvergne-Rhône-Alpes', paca: 'de la Provence-Alpes-Côte d’Azur', cor: 'de la Corse' };
  // des villes assez loin les unes des autres pour un doigt sur un téléphone
  var LOIN = { paris: ['lille', 'rennes', 'strasbourg', 'lyon', 'bordeaux', 'toulouse'], rouen: ['lille', 'orleans', 'strasbourg', 'lyon', 'bordeaux', 'rennes'], orleans: ['lille', 'rouen', 'strasbourg', 'nantes', 'lyon', 'toulouse'] };
  var CHEFS = Object.keys(CHEF), PARTOUT = ['lille', 'strasbourg', 'dijon', 'rennes', 'rouen', 'bordeaux', 'toulouse', 'lyon', 'marseille', 'ajaccio'];
  function avec(v) { return LOIN[v] || PARTOUT.filter(function (x) { return x !== v && !(v === 'nantes' && x === 'rennes'); }); }
  function region(v) { return CHEFS.filter(function (r) { return CHEF[r] === v; })[0]; }
  var INFOS = {}; CHEFS.forEach(function (r) { INFOS['ville:' + CHEF[r]] = nv(CHEF[r]) + ' est le chef-lieu ' + DU[r] + '.'; INFOS['region:' + r] = 'Le chef-lieu ' + DU[r] + ' est ' + nv(CHEF[r]) + '.'; });
  function intrus(v, reg, chefs) {
    return mots('x-' + v, 'Une seule de ces grandes villes n’est pas le chef-lieu d’une région. Laquelle ?', [v].concat(chefs).map(nv), nv(v), nv(v) + ' est une grande ville ' + DU[reg] + ', mais le chef-lieu de cette région est ' + nv(CHEF[reg]) + '.', { lot: 'x', intrus: v });
  }

  // ---------- 2. les huit directions ----------
  var DIAG = ['nord-ouest', 'nord-est', 'sud-ouest', 'sud-est'], ANGLE = { nord: 0, 'nord-est': 45, est: 90, 'sud-est': 135, sud: 180, 'sud-ouest': 225, ouest: 270, 'nord-ouest': 315 };
  var VERS = { nord: 'le nord', 'nord-est': 'le nord-est', est: 'l’est', 'sud-est': 'le sud-est', sud: 'le sud', 'sud-ouest': 'le sud-ouest', ouest: 'l’ouest', 'nord-ouest': 'le nord-ouest' };
  var COIN = { 'nord-est': 'en haut et à droite', 'sud-est': 'en bas et à droite', 'sud-ouest': 'en bas et à gauche', 'nord-ouest': 'en haut et à gauche' };
  function direction(a, b, cap) { return mots(a + '-' + b, 'Le ballon est à ' + nv(a) + '. Pour aller à ' + nv(b) + ', il vole vers…', DIAG, cap, nv(b) + ' est ' + COIN[cap] + ' de ' + nv(a) + ' : c’est ' + VERS[cap] + '.', { lot: 'd', depart: a, arrivee: b, vol: 1, fixe: 1, regle: [a, b] }); }
  function retour(a, b, cap, inverse) { return mots('r-' + a + '-' + b, 'De ' + nv(a) + ' à ' + nv(b) + ', le ballon a volé vers ' + VERS[cap] + '. Pour rentrer par le même chemin, il vole vers…', DIAG, inverse, 'Au retour, on va dans le sens contraire : le contraire du ' + cap + ' est le ' + inverse + '.', { lot: 'r', depart: b, arrivee: a, vol: 1, fixe: 1, regle: [a, b] }); }
  function arrive(a, cap, b, autres) { return carte('a-' + a, 'Le ballon part de ' + nv(a) + ' et vole vers ' + VERS[cap] + '. Dans quelle ville arrive-t-il ?', V([b].concat(autres)), 'ville:' + b, 'Vers ' + VERS[cap] + ', c’est ' + COIN[cap] + ' : en partant de ' + nv(a) + ', on arrive à ' + nv(b) + '.', { lot: 'a', depart: a, cap: cap, seules: 1, vol: 1, nomme: 1 }); }
  function deux(a, c1, b, c2, c, autres) {
    return suite('e-' + a, 'Le ballon part de ' + nv(a) + '. Il vole vers ' + VERS[c1] + ' jusqu’à une ville, puis vers ' + VERS[c2] + ' jusqu’à une autre. Touche ces deux villes, dans l’ordre.', V([b, c].concat(autres)), V([b, c]),
      'De ' + nv(a) + ' vers ' + VERS[c1] + ', on arrive à ' + nv(b) + '. De là, vers ' + VERS[c2] + ', on arrive à ' + nv(c) + '.', { lot: 'e', rang: 1, depart: a, seules: 1, vol: 1, nomme: 1, etapes: [[a, c1, b], [b, c2, c]] });
  }

  // ---------- 3. l'échelle ----------
  var KM = ['200 km', '400 km', '600 km', '800 km'];
  function mesure(a, b, km) { return mots('m-' + a + '-' + b, 'Sers-toi de l’échelle. En ligne droite, de ' + nv(a) + ' à ' + nv(b) + ', il y a environ…', KM, km + ' km', 'Le trait bleu de l’échelle vaut 200 km. Entre ' + nv(a) + ' et ' + nv(b) + ', on peut le poser ' + ({ 200: 'une', 400: 'deux', 600: 'trois', 800: 'quatre' })[km] + ' fois : environ ' + km + ' km.', { lot: 'm' + km, fixe: 1, regle: [a, b], seules: 1, depart: a, voisine: b }); }
  function proches(a, trois) { return suite('p-' + a, 'Touche ces trois villes, de la plus proche à la plus éloignée de ' + nv(a) + '.', V(trois), V(trois), 'De la plus proche à la plus éloignée de ' + nv(a) + ' : ' + trois.map(nv).join(', ') + '. Compare les distances avec l’échelle.', { lot: 'p', depart: a, seules: 1, nomme: 1, distances: a }); }

  // ---------- 4. les cours d'eau ----------
  var EAUX = ['seine', 'loire', 'garonne', 'rhone', 'rhin', 'marne', 'saone', 'allier', 'dordogne', 'durance', 'tarn'], EAU = EAUX.map(function (f) { return 'fleuve:' + f; }), CE = { eaux: 1, fleuves: EAUX, noms: { fleuves: 1 } };
  var NOM_EAU = { seine: 'la Seine', loire: 'la Loire', garonne: 'la Garonne', rhone: 'le Rhône', rhin: 'le Rhin', marne: 'la Marne', saone: 'la Saône', allier: 'l’Allier', dordogne: 'la Dordogne', durance: 'la Durance', tarn: 'le Tarn' };
  var AIDE_EAU = {
    rhin: 'Le Rhin vient des Alpes suisses. Il sépare la France de l’Allemagne, puis se jette dans la mer du Nord, aux Pays-Bas.', marne: 'La Marne coule vers l’ouest et rejoint la Seine juste avant Paris.',
    saone: 'La Saône coule vers le sud et rejoint le Rhône à Lyon.', allier: 'L’Allier coule vers le nord, à travers le Massif central, et rejoint la Loire près de Nevers.',
    dordogne: 'La Dordogne coule vers l’ouest et rejoint la Garonne après Bordeaux : ensemble, elles forment l’estuaire de la Gironde.', durance: 'La Durance descend des Alpes et rejoint le Rhône près d’Avignon.', tarn: 'Le Tarn descend du Massif central et rejoint la Garonne après Toulouse.'
  };
  Object.keys(M.AIDE_FLEUVE).forEach(function (f) { AIDE_EAU[f] = M.AIDE_FLEUVE[f]; });
  var MERS = ['la Manche', 'la mer du Nord', 'l’océan Atlantique', 'la mer Méditerranée'];
  function goutte(ville, a, f, mer) { return suite('g-' + ville[0], 'Une goutte de pluie tombe ' + ville[1] + ' et rejoint ' + NOM_EAU[a] + '. Touche les deux cours d’eau qui la portent jusqu’à la mer, dans l’ordre.', EAU, ['fleuve:' + a, 'fleuve:' + f], AIDE_EAU[a] + ' Puis ' + NOM_EAU[f] + ' va jusqu’à ' + mer + '.', { lot: 'g', rang: 1, nomme: 1 }); }
  function bouteille(f, villes, autres) { return suite('b-' + f, 'Une bouteille flotte sur ' + NOM_EAU[f] + ', de la source vers la mer. Touche les deux villes où elle passe, dans l’ordre.', V(villes.concat(autres)), V(villes), 'L’eau coule de l’amont, la source, vers l’aval, la mer : sur ' + NOM_EAU[f] + ', ' + nv(villes[0]) + ' est en amont de ' + nv(villes[1]) + '.', { lot: 'b', seules: 1, nomme: 1, surFleuve: f, calques: CE }); }

  // ---------- 5. le relief ----------
  var SOMMETS = { type: 'barres', titre: 'Le plus haut sommet de cinq massifs, en mètres', unite: 'm', lignes: [['mont Blanc', 4800], ['Vignemale', 3300], ['puy de Sancy', 1900], ['crêt de la Neige', 1700], ['Grand Ballon', 1400]] };
  var COUPE = { type: 'coupe', titre: 'La France coupée d’ouest en est, de l’océan à l’Italie' };
  function froid(bas, haut, t0, t1, choix) { return mots('t-' + haut, 'En montagne, il fait environ 6 °C de moins quand on monte de 1 000 m. Il fait ' + t0 + ' °C à ' + bas + ' m. Combien fait-il à ' + haut + ' m ?', choix, t1 + ' °C', 'On monte de ' + (haut - bas) + ' m, soit ' + (haut - bas) / 1000 + ' fois 1 000 m. On perd donc ' + (haut - bas) / 1000 * 6 + ' °C : ' + t0 + ' − ' + (haut - bas) / 1000 * 6 + ' = ' + t1 + '.', { lot: 'froid', fixe: 1, froid: [bas, haut, t0, t1] }); }

  // ---------- 6. les régions mystère ----------
  function enigme(r, t, aide) { return carte('n-' + r, t + ' Quelle région suis-je ?', REG, 'region:' + r, aide, { lot: 'n', nomme: 1 }); }
  function survol(a, b, regs) { return suite('s-' + a + '-' + b, 'Le ballon va tout droit de ' + nv(a) + ' à ' + nv(b) + '. Touche les ' + ({ 3: 'trois', 4: 'quatre' })[regs.length] + ' régions qu’il survole, dans l’ordre.', REG, regs.map(function (r) { return 'region:' + r; }),
    'Trace un trait dans ta tête de ' + nv(a) + ' à ' + nv(b) + '. On survole ' + regs.map(function (r) { return M.NOM_REGION[r]; }).join(', puis ') + '.', { lot: 's', rang: 1, nomme: 1, calques: { regions: 1, villes: [a, b], noms: { villes: 1 }, garde: { villes: 1 } }, survol: [a, b], depart: a }); }

  // ---------- 7. les climats ----------  (normales 1991-2020 arrondies : voir SOURCES.md)
  var METEO = { type: 'tableau', titre: 'Le temps moyen dans quatre villes', tete: ['', 'janvier', 'juillet', 'pluie en juillet', 'pluie par an'], lignes: [['Brest', '7 °C', '17 °C', '70 mm', '1 200 mm'], ['Strasbourg', '3 °C', '21 °C', '70 mm', '600 mm'], ['Nice', '10 °C', '24 °C', '10 mm', '800 mm'], ['Chamonix', '−2 °C', '17 °C', '120 mm', '1 300 mm']] };
  var CLIMATS = ['océanique', 'continental', 'méditerranéen', 'montagnard'], AIDE_CLIMAT = {
    oceanique: 'Climat océanique : près de l’océan, les hivers sont doux, les étés frais, et il pleut toute l’année.', continental: 'Climat continental : loin de l’océan, les hivers sont froids et les étés chauds.',
    med: 'Climat méditerranéen : les hivers sont doux, les étés chauds et très secs.', mont: 'Climat montagnard : plus on monte, plus il fait froid ; l’hiver est long et neigeux.' };
  function met(id, t, liste, bon, aide, plus) { return mots(id, t, liste, bon, aide, copie({ figure: METEO }, plus)); }
  function climatVille(v, autres, t, aide) { return carte('c-' + v, t, V([v].concat(autres)), 'ville:' + v, aide, { lot: 'carte', seules: 1, nomme: 1, calques: { massifs: 1 } }); }

  // ---------- 8. comparer les régions ----------  (Insee, population 2022 ; valeurs arrondies : voir SOURCES.md)
  var PEUPLE = { type: 'tableau', titre: 'Quatre régions comparées', tete: ['', 'habitants', 'superficie'], lignes: [['Île-de-France', '12 millions', '12 000 km²'], ['Nouvelle-Aquitaine', '6 millions', '84 000 km²'], ['Bretagne', '3,4 millions', '27 000 km²'], ['Corse', '350 000', '8 700 km²']] };
  var PEUPLES = PEUPLE.lignes.map(function (l) { return l[0]; });
  function peu(id, t, liste, bon, aide, plus) { return mots(id, t, liste, bon, aide, copie({ figure: PEUPLE }, plus)); }

  // ---------- 9. les coordonnées ----------
  // « 4° O » n'a pas de mot à traduire : la lettre de l'ouest se choisit ici
  var OUEST = typeof window !== 'undefined' && window.Langues && Langues.active && Langues.langue === 'en' ? 'W' : 'O';
  function place(c) { return c[0] + '° N, ' + Math.abs(c[1]) + '° ' + (c[1] < 0 ? OUEST : 'E'); }
  var AIDE_COOR = 'La latitude se lit sur les lignes couchées, la longitude sur les lignes debout.';
  function trouve(v, c, autres) { return carte('l-' + v, 'Quelle ville est à peu près à ' + place(c) + ' ?', V([v].concat(autres)), 'ville:' + v, AIDE_COOR + ' Cherche ' + c[0] + '° de latitude nord, puis ' + Math.abs(c[1]) + '° de longitude ' + (c[1] < 0 ? 'ouest' : 'est') + ' : c’est ' + nv(v) + '.', { lot: 'l', seules: 1, nomme: 1, coor: c }); }
  function lire(v, c, faux) { return mots('i-' + v, 'Lis la position de ' + nv(v) + ' : quelles sont ses coordonnées ?', [c].concat(faux).map(place), place(c), AIDE_COOR + ' ' + nv(v) + ' est à ' + place(c) + ', environ.', { lot: 'i', seules: 1, depart: v, coor: c, faux: faux }); }

  // ---------- 10. l'outre-mer ----------
  var OM = M[7][9].questions[0].choix, H = { guadeloupe: -5, martinique: -5, guyane: -4, reunion: 3, mayotte: 2 };
  function hres(l) { return l.map(function (h) { return h + ' h'; }); }
  function heure(k, ou, h, choix) { var d = H[k]; return mots('h-' + k, 'En hiver, ' + ou + ', il est ' + Math.abs(d) + ' h de ' + (d > 0 ? 'plus' : 'moins') + ' qu’à Paris. Quand il est ' + h + ' h à Paris, quelle heure est-il là-bas ?', hres(choix), (h + d) + ' h', h + (d > 0 ? ' + ' : ' − ') + Math.abs(d) + ' = ' + (h + d) + '. ' + (d > 0 ? 'La Terre tourne vers l’est : à l’est, le soleil se lève plus tôt et l’heure est en avance.' : 'La Terre tourne vers l’est : à l’ouest, le soleil se lève plus tard et l’heure est en retard.'), { lot: 'h', fixe: 1, heure: [k, h] }); }
  function avion(k, vers, h, vol, bon, choix) { return mots('v-' + k, 'En hiver, un avion quitte Paris à ' + h + ' h. Il vole ' + vol + ' h jusqu’' + vers + ', où il est ' + Math.abs(H[k]) + ' h de ' + (H[k] > 0 ? 'plus' : 'moins') + ' qu’à Paris. Quelle heure est-il là-bas à l’arrivée ?', hres(choix), bon + ' h', 'À l’arrivée, il est ' + (h + vol) % 24 + ' h à Paris' + (h + vol >= 24 ? ', le lendemain' : '') + '. Là-bas, il est ' + Math.abs(H[k]) + ' h de ' + (H[k] > 0 ? 'plus' : 'moins') + ' : ' + bon + ' h.', { lot: 'v', rang: 1, fixe: 1, avion: [k, h, vol, bon] }); }

  var m9 = [
    { id: 'c1', titre: 'Les chefs-lieux', icone: 'regions', observe: 1, melange: 1, infos: INFOS, calques: { regions: 1, villes: PARTOUT.concat('nantes', 'orleans', 'paris'), noms: { villes: 1 } }, tire: { v: 4, r: 3, x: 1 },
      intro: 'Chaque région a son chef-lieu : c’est la ville où travaille le préfet de région. Retiens bien les treize, leurs noms vont disparaître !',
      retiens: 'Le chef-lieu d’une région n’est pas toujours la ville la plus connue : pour l’Auvergne-Rhône-Alpes, c’est Lyon ; pour la Normandie, c’est Rouen.',
      questions: CHEFS.map(function (r) { var v = CHEF[r]; return carte('v-' + r, 'Touche le chef-lieu ' + DU[r] + '.', V([v].concat(avec(v))), 'ville:' + v, INFOS['ville:' + v], { lot: 'v', seules: 1, nomme: 1 }); })
        .concat(CHEFS.filter(function (r) { return r !== 'cor' && r !== 'idf'; }).map(function (r) { return carte('r-' + r, nv(CHEF[r]) + ' est le chef-lieu de quelle région ?', REG, 'region:' + r, INFOS['ville:' + CHEF[r]], { lot: 'r', nomme: 1, calques: { regions: 1, noms: { regions: 1 } } }); }))
        .concat([intrus('nice', 'paca', ['lyon', 'rennes', 'lille']), intrus('brest', 'bre', ['nantes', 'dijon', 'toulouse']), intrus('montpellier', 'occ', ['strasbourg', 'rouen', 'bordeaux']), intrus('clermont', 'ara', ['orleans', 'marseille', 'lille'])]) },
    { id: 'c2', titre: 'Les huit directions', icone: 'rose', melange: 1, calques: { villes: ['paris', 'lille', 'brest', 'strasbourg', 'lyon', 'marseille', 'nice', 'toulouse', 'bordeaux', 'clermont', 'dijon'], rose: 1, noms: { villes: 1 }, garde: { villes: 1 } }, tire: { d: 3, r: 1, a: 2, e: 2 },
      intro: 'Entre le nord et l’est, il y a le nord-est. Avec le sud-est, le sud-ouest et le nord-ouest, cela fait huit directions.', retiens: 'Il y a huit directions. Pour revenir, on prend la direction contraire : l’aller vers le nord-est, le retour vers le sud-ouest.',
      questions: [direction('toulouse', 'strasbourg', 'nord-est'), direction('clermont', 'strasbourg', 'nord-est'), direction('strasbourg', 'clermont', 'sud-ouest'), direction('lyon', 'toulouse', 'sud-ouest'), direction('brest', 'toulouse', 'sud-est'), direction('paris', 'dijon', 'sud-est'), direction('nice', 'lyon', 'nord-ouest'), direction('toulouse', 'brest', 'nord-ouest'),
        retour('clermont', 'strasbourg', 'nord-est', 'sud-ouest'), retour('brest', 'toulouse', 'sud-est', 'nord-ouest'), retour('strasbourg', 'toulouse', 'sud-ouest', 'nord-est'), retour('nice', 'lyon', 'nord-ouest', 'sud-est'),
        arrive('lyon', 'nord-ouest', 'orleans', ['bordeaux', 'strasbourg', 'marseille']), arrive('clermont', 'nord-est', 'strasbourg', ['paris', 'nice', 'bordeaux']), arrive('brest', 'sud-est', 'toulouse', ['strasbourg', 'lille', 'dijon']), arrive('lille', 'sud-ouest', 'nantes', ['strasbourg', 'marseille', 'nice']), arrive('nice', 'nord-ouest', 'lyon', ['toulouse', 'ajaccio', 'strasbourg']),
        deux('nantes', 'est', 'dijon', 'sud', 'marseille', ['lille', 'toulouse']), deux('strasbourg', 'ouest', 'brest', 'sud-est', 'toulouse', ['lille', 'dijon']), deux('toulouse', 'nord', 'paris', 'est', 'strasbourg', ['lyon', 'brest']), deux('marseille', 'nord-ouest', 'rennes', 'est', 'strasbourg', ['toulouse', 'lille'])] },
    { id: 'c3', titre: 'L’échelle de la carte', icone: 'fleches', melange: 1, calques: { echelle: 1, villes: [], garde: { villes: 1 }, noms: { villes: 1 } }, tire: { m200: 1, m400: 1, m600: 1, m800: 1, calcul: 3, p: 1 },
      intro: 'L’échelle, en bas de la carte, montre combien mesurent 200 km. Compare-la avec le trait entre les deux villes.', retiens: 'L’échelle dit combien de kilomètres du vrai pays valent un petit bout de la carte. Elle sert à mesurer toutes les distances.',
      questions: [mesure('paris', 'lille', 200), mesure('toulouse', 'bordeaux', 200), mesure('paris', 'lyon', 400), mesure('strasbourg', 'lyon', 400), mesure('paris', 'toulouse', 600), mesure('marseille', 'strasbourg', 600), mesure('lille', 'toulouse', 800), mesure('nantes', 'nice', 800),
        mots('cm1', 'Sur une carte, 1 cm représente 50 km. Deux villes y sont à 6 cm l’une de l’autre. Quelle est la vraie distance ?', ['56 km', '110 km', '300 km', '600 km'], '300 km', 'Chaque centimètre vaut 50 km : 6 fois 50 km, cela fait 300 km.', { lot: 'calcul', fixe: 1 }),
        mots('cm2', 'Deux villes sont à 400 km l’une de l’autre. Sur une carte où 1 cm représente 100 km, combien de centimètres les séparent ?', ['4 cm', '40 cm', '300 cm', '500 cm'], '4 cm', 'On cherche combien de fois 100 km il y a dans 400 km : 4 fois, donc 4 cm.', { lot: 'calcul', fixe: 1 }),
        mots('train', 'De Paris à Lyon, il y a environ 400 km en ligne droite. Un train qui irait tout droit à 200 km par heure mettrait…', ['1 heure', '2 heures', '4 heures', '8 heures'], '2 heures', 'En 1 heure, il fait 200 km ; en 2 heures, 2 fois 200 km, soit 400 km.', { lot: 'calcul', fixe: 1 }),
        mots('ballon', 'Le ballon avance de 50 km par heure. Pour faire les 200 km de Paris à Lille, il met…', ['2 heures', '4 heures', '5 heures', '10 heures'], '4 heures', 'En 1 heure, il fait 50 km. 200 km, c’est 4 fois 50 km : il met 4 heures.', { lot: 'calcul', fixe: 1 }),
        mots('route', 'De Paris à Marseille : environ 660 km en ligne droite, 780 km par l’autoroute. Combien de kilomètres en plus par la route ?', ['20 km', '120 km', '220 km', '1 440 km'], '120 km', '780 − 660 = 120. La route fait des détours : elle est plus longue que la ligne droite.', { lot: 'calcul', fixe: 1 }),
        mots('grande', 'Sur la carte A, 1 cm représente 1 km. Sur la carte B, 1 cm représente 100 km. Laquelle montre les rues d’un village ?', ['la carte A', 'la carte B', 'les deux', 'aucune des deux'], 'la carte A', 'Sur la carte A, 1 km prend 1 cm : on voit les détails. Sur la carte B, tout le village tiendrait dans un minuscule point.', { lot: 'calcul', fixe: 1 }),
        proches('paris', ['lille', 'lyon', 'toulouse']), proches('marseille', ['nice', 'bordeaux', 'lille']), proches('strasbourg', ['dijon', 'paris', 'brest'])] },
    { id: 'c4', titre: 'Fleuves et affluents', icone: 'goutte', observe: 1, melange: 1, calques: CE, tire: { t: 3, a: 2, g: 2, b: 1 },
      intro: 'Un fleuve va jusqu’à la mer. Un affluent, lui, se jette dans un autre cours d’eau. Touche chaque trait bleu pour suivre son chemin.', retiens: 'Un affluent se jette dans un autre cours d’eau : la Marne dans la Seine, l’Allier dans la Loire, la Saône dans le Rhône.',
      questions: ['rhin', 'marne', 'saone', 'allier', 'dordogne', 'durance', 'tarn'].map(function (f) { return carte('t-' + f, 'Touche ' + NOM_EAU[f] + '.', EAU, 'fleuve:' + f, AIDE_EAU[f], { lot: 't', nomme: 1 }); }).concat([
        ['marne', 'seine'], ['saone', 'rhone'], ['allier', 'loire'], ['durance', 'rhone'], ['tarn', 'garonne']].map(function (c) { return mots('a-' + c[0], 'Dans quel fleuve se jette ' + NOM_EAU[c[0]] + ' ?', ['la Seine', 'la Loire', 'la Garonne', 'le Rhône'], NOM_EAU[c[1]], AIDE_EAU[c[0]], { lot: 'a', affluent: c }); }), [
        mots('rhin-mer', 'Dans quelle mer se jette le Rhin ?', MERS, 'la mer du Nord', AIDE_EAU.rhin),
        goutte(['clermont', 'à Clermont-Ferrand'], 'allier', 'loire', 'l’océan Atlantique'), goutte(['dijon', 'près de Dijon'], 'saone', 'rhone', 'la mer Méditerranée'), goutte(['alpes', 'dans les Alpes du Sud'], 'durance', 'rhone', 'la mer Méditerranée'), goutte(['champagne', 'en Champagne'], 'marne', 'seine', 'la Manche'),
        bouteille('seine', ['paris', 'rouen'], ['strasbourg', 'nantes', 'lyon']), bouteille('loire', ['orleans', 'nantes'], ['lille', 'bordeaux', 'strasbourg']), bouteille('garonne', ['toulouse', 'bordeaux'], ['marseille', 'nantes', 'lyon'])]) },
    { id: 'c5', titre: 'Plus haut, plus froid', icone: 'blanc', melange: 1, sansCarte: 1, tire: { froid: 1, mot: 2, carte: 2 },
      intro: 'L’altitude, c’est la hauteur au-dessus du niveau de la mer. Lis bien les dessins avant de répondre.', retiens: 'L’altitude est la hauteur au-dessus de la mer. Quand on monte de 1 000 m, il fait environ 6 °C de moins.',
      questions: [
        mots('ecart', 'De combien de mètres le mont Blanc dépasse-t-il le Vignemale ?', ['500 m', '1 500 m', '2 500 m', '8 100 m'], '1 500 m', '4 800 − 3 300 = 1 500. Le Vignemale est le plus haut sommet des Pyrénées françaises.', { figure: SOMMETS, fixe: 1, ecart: ['mont Blanc', 'Vignemale'] }),
        mots('moitie', 'Quel sommet est à peu près deux fois moins haut que le Vignemale ?', ['mont Blanc', 'puy de Sancy', 'crêt de la Neige', 'Grand Ballon'], 'crêt de la Neige', 'La moitié de 3 300, c’est 1 650. Le plus proche est le crêt de la Neige, dans le Jura : environ 1 700 m.', { figure: SOMMETS, fixe: 1, moitie: 'Vignemale' }),
        mots('coupe-b', 'Sur cette coupe, quel massif est en B ?', ['le Massif central', 'les Pyrénées', 'les Vosges', 'le Jura'], 'le Massif central', 'En partant de l’océan, on traverse la plaine autour de Bordeaux (A), puis le Massif central (B), la vallée du Rhône (C) et les Alpes (D).', { figure: COUPE }),
        mots('coupe-c', 'Entre B et D, il y a un creux, en C. Quel fleuve y coule ?', ['la Seine', 'la Loire', 'la Garonne', 'le Rhône'], 'le Rhône', 'Entre le Massif central (B) et les Alpes (D), le Rhône coule dans une longue vallée, du nord vers le sud.', { figure: COUPE }),
        froid(1000, 3000, 20, 8, ['2 °C', '8 °C', '14 °C', '32 °C']), froid(500, 1500, 15, 9, ['5 °C', '9 °C', '13 °C', '21 °C']), froid(1000, 4000, 18, 0, ['0 °C', '6 °C', '12 °C', '36 °C']),
        mots('marche', 'Des randonneurs partent de 1 000 m et montent jusqu’à un refuge à 2 800 m. Ils montent de 300 m par heure. Ils marchent pendant…', ['3 heures', '6 heures', '9 heures', '18 heures'], '6 heures', 'Il faut monter de 2 800 − 1 000 = 1 800 m. 1 800, c’est 6 fois 300 : ils marchent 6 heures.', { fixe: 1 }),
        mots('plateau', 'C’est une grande étendue plate, mais en hauteur, et les rivières y creusent des vallées profondes. C’est…', ['une plaine', 'un plateau', 'une vallée', 'un sommet'], 'un plateau', 'Une plaine est plate et basse, et ses rivières coulent presque à sa hauteur. Un plateau est plat aussi, mais plus haut, coupé par des vallées profondes.', { lot: 'mot' }),
        mots('plaine', 'C’est une grande étendue plate et basse, où l’on fait pousser beaucoup de blé, comme autour de Paris. C’est…', ['une plaine', 'une vallée', 'un massif', 'un sommet'], 'une plaine', 'Une plaine est une grande étendue plate et basse. Un massif, au contraire, est un ensemble de montagnes.', { lot: 'mot' }),
        mots('vallee', 'C’est le creux allongé où coule une rivière, entre deux hauteurs. C’est…', ['une plaine', 'un plateau', 'une vallée', 'un massif'], 'une vallée', 'Une vallée est creusée par une rivière ou un glacier. On y trouve souvent des routes et des villages.', { lot: 'mot' }),
        carte('vignemale', 'Le Vignemale mesure environ 3 300 m. Il est à la frontière de la France et de l’Espagne. Touche son massif.', MAS, 'massif:pyrenees', M.AIDE_MASSIF.pyrenees, { lot: 'carte', nomme: 1, calques: { massifs: 1, noms: { massifs: 1 } } }),
        suite('hauts', 'Touche les deux massifs les plus hauts de France, du plus haut au moins haut.', MAS, ['massif:alpes', 'massif:pyrenees'], 'Les Alpes montent à environ 4 800 m, au mont Blanc. Les Pyrénées montent à environ 3 300 m en France, au Vignemale.', { lot: 'carte', nomme: 1, calques: { massifs: 1, noms: { massifs: 1 } } }),
        suite('suisse', 'Du nord au sud, touche les trois massifs qui longent l’est de la France.', MAS, ['massif:vosges', 'massif:jura', 'massif:alpes'], 'À l’est, du nord au sud : les Vosges, puis le Jura, puis les Alpes.', { lot: 'carte', nomme: 1, calques: { massifs: 1, noms: { massifs: 1 } } })] },
    { id: 'c6', titre: 'La région mystère', icone: 'regions', calques: { regions: 1, noms: { regions: 1 } }, tire: { n: 5, s: 2 },
      intro: 'Lis les indices, élimine les régions qui ne vont pas : il n’en reste qu’une.', retiens: 'Pour trouver une région, on croise les indices : les mers, les pays voisins, les fleuves et les montagnes.',
      questions: [
        enigme('ges', 'Je suis la seule région de métropole qui touche quatre pays.', 'Le Grand Est touche la Belgique, le Luxembourg, l’Allemagne et la Suisse.'),
        enigme('bre', 'La Manche est au nord de chez moi, l’océan Atlantique au sud. Je ne touche aucun pays.', 'La Bretagne est une pointe entre la Manche et l’océan Atlantique.'),
        enigme('cvl', 'Je ne touche ni la mer, ni un autre pays, et la Loire me traverse.', 'Seules l’Île-de-France et le Centre-Val de Loire ne touchent ni la mer ni un pays voisin. La Loire passe dans le Centre-Val de Loire.'),
        enigme('idf', 'Je ne touche ni la mer, ni un autre pays. C’est chez moi que la Marne rejoint la Seine.', 'Seules l’Île-de-France et le Centre-Val de Loire ne touchent ni la mer ni un pays voisin. La Marne rejoint la Seine en Île-de-France, juste avant Paris.'),
        enigme('occ', 'Je touche à la fois l’Espagne et la mer Méditerranée.', 'L’Occitanie va des Pyrénées, à la frontière de l’Espagne, jusqu’à la Méditerranée.'),
        enigme('naq', 'Je touche à la fois l’Espagne et l’océan Atlantique.', 'La Nouvelle-Aquitaine longe l’océan jusqu’à la frontière de l’Espagne.'),
        enigme('paca', 'Je touche à la fois l’Italie et la mer Méditerranée.', 'La Provence-Alpes-Côte d’Azur touche l’Italie à l’est et la Méditerranée au sud.'),
        enigme('ara', 'Je touche l’Italie et la Suisse, mais pas la mer.', 'L’Auvergne-Rhône-Alpes touche la Suisse et l’Italie par les Alpes. Elle n’a pas de côte.'),
        enigme('bfc', 'Je ne touche qu’un seul pays, la Suisse, et la Seine prend sa source chez moi.', 'La Seine naît en Bourgogne ; le Jura, en Franche-Comté, touche la Suisse.'),
        enigme('hdf', 'Je ne touche qu’un seul pays, la Belgique, et j’ai une côte sur la mer du Nord.', 'Les Hauts-de-France touchent la Belgique. Dunkerque est au bord de la mer du Nord.'),
        enigme('nor', 'La Seine se jette dans la Manche chez moi.', 'La Seine traverse Rouen puis se jette dans la Manche, près du Havre : c’est la Normandie.'),
        enigme('pdl', 'La Loire se jette dans l’océan chez moi.', 'Après Nantes, la Loire rejoint l’océan Atlantique, dans les Pays de la Loire.'),
        survol('bordeaux', 'lille', ['naq', 'cvl', 'idf', 'hdf']), survol('toulouse', 'paris', ['occ', 'naq', 'cvl', 'idf']), survol('nantes', 'dijon', ['pdl', 'cvl', 'bfc']), survol('strasbourg', 'lyon', ['ges', 'bfc', 'ara']), survol('nice', 'bordeaux', ['paca', 'occ', 'naq']), survol('rennes', 'dijon', ['bre', 'pdl', 'cvl', 'bfc'])] },
    { id: 'c7', titre: 'Les climats', icone: 'goutte', melange: 1, sansCarte: 1, tire: { devine: 2, carte: 2 },
      intro: 'Le climat, c’est le temps qu’il fait d’habitude, année après année. La pluie se mesure en millimètres. Compare les villes du tableau.', retiens: 'Près de l’océan, l’hiver est doux et il pleut souvent. Loin de l’océan, l’hiver est froid et l’été chaud. Près de la Méditerranée, l’été est chaud et sec.',
      questions: [
        met('sec', 'Dans quelle ville le mois de juillet est-il le plus sec ?', ['Brest', 'Strasbourg', 'Nice', 'Chamonix'], 'Nice', 'Regarde la colonne « pluie en juillet » : 10 mm à Nice, bien moins qu’ailleurs. ' + AIDE_CLIMAT.med),
        met('double', 'Quelle ville reçoit en un an à peu près deux fois plus de pluie que Strasbourg ?', ['Brest', 'Nice', 'Strasbourg aussi', 'aucune'], 'Brest', 'À Strasbourg, 600 mm par an ; à Brest, 1 200 mm : c’est 2 fois 600.'),
        met('ecart', 'Où y a-t-il le moins de différence de température entre janvier et juillet ?', ['Brest', 'Strasbourg', 'Nice', 'Chamonix'], 'Brest', 'À Brest : 17 − 7 = 10 °C d’écart. À Nice, 14 ; à Strasbourg, 18 ; à Chamonix, 19. L’océan garde la chaleur et adoucit le climat.'),
        met('pourquoi', 'Brest et Strasbourg sont à la même hauteur sur la carte. Pourquoi l’hiver est-il plus froid à Strasbourg ?', ['Elle est loin de l’océan', 'Elle est plus au nord', 'Il y pleut plus', 'Elle est plus grande'], 'Elle est loin de l’océan', AIDE_CLIMAT.continental + ' L’océan, lui, adoucit les hivers de Brest.'),
        mots('d-ocean', 'Hiver doux, été frais, et de la pluie toute l’année. Quel est ce climat ?', CLIMATS, 'océanique', AIDE_CLIMAT.oceanique, { lot: 'devine' }), mots('d-cont', 'Hiver froid, été chaud, loin de l’océan. Quel est ce climat ?', CLIMATS, 'continental', AIDE_CLIMAT.continental, { lot: 'devine' }),
        mots('d-med', 'Hiver doux, été chaud et très sec. Quel est ce climat ?', CLIMATS, 'méditerranéen', AIDE_CLIMAT.med, { lot: 'devine' }), mots('d-mont', 'Hiver long et neigeux, et il fait plus froid quand on monte. Quel est ce climat ?', CLIMATS, 'montagnard', AIDE_CLIMAT.mont, { lot: 'devine' }),
        climatVille('marseille', ['brest', 'strasbourg', 'lille'], 'Touche la ville où pousse l’olivier, qui aime les étés chauds et secs.', AIDE_CLIMAT.med + ' Marseille est au bord de la Méditerranée.'), climatVille('strasbourg', ['brest', 'bordeaux', 'nice'], 'Touche la ville la plus éloignée des mers et de l’océan.', AIDE_CLIMAT.continental + ' Strasbourg est tout à l’est.'),
        climatVille('brest', ['strasbourg', 'marseille', 'clermont'], 'En janvier, le vent d’ouest apporte des nuages de l’océan. Touche la ville qu’ils atteignent en premier.', 'Les nuages arrivent par l’ouest, et Brest est tout à l’ouest. ' + AIDE_CLIMAT.oceanique)] },
    { id: 'c8', titre: 'Comparer les régions', icone: 'ville', melange: 1, sansCarte: 1, tire: { calc: 3 },
      intro: 'Une grande région n’est pas toujours la plus peuplée. Pour comparer, on compte les habitants par kilomètre carré : c’est la densité.', retiens: 'La densité, c’est le nombre d’habitants par kilomètre carré. L’Île-de-France est petite, mais c’est la région la plus peuplée et la plus dense.',
      questions: [
        peu('peuplee', 'Quelle région a le plus d’habitants ?', PEUPLES, 'Île-de-France', 'L’Île-de-France a environ 12 millions d’habitants : autour de Paris, les villes se touchent.'),
        peu('grande', 'Quelle région est la plus vaste ?', PEUPLES, 'Nouvelle-Aquitaine', 'Regarde la colonne « superficie » : 84 000 km² pour la Nouvelle-Aquitaine. C’est la plus vaste région de métropole.'),
        peu('serres', 'Dans quelle région les habitants sont-ils le plus serrés ?', PEUPLES, 'Île-de-France', 'L’Île-de-France a beaucoup d’habitants sur peu de place : environ 1 000 par kilomètre carré.'),
        peu('espace', 'Dans quelle région y a-t-il le moins d’habitants par kilomètre carré ?', PEUPLES, 'Corse', 'En Corse, 350 000 habitants sur 8 700 km² : environ 40 par kilomètre carré. En Nouvelle-Aquitaine, il y en a environ 70.'),
        peu('double', 'L’Île-de-France a … d’habitants que la Nouvelle-Aquitaine.', ['deux fois plus', 'deux fois moins', 'autant', 'sept fois plus'], 'deux fois plus', '12 millions, c’est 2 fois 6 millions. Pourtant, l’Île-de-France est 7 fois plus petite !', { lot: 'calc' }),
        peu('sept', 'La Nouvelle-Aquitaine est … que l’Île-de-France.', ['2 fois plus vaste', '7 fois plus vaste', '7 fois plus petite', '72 fois plus vaste'], '7 fois plus vaste', '12 000 × 7 = 84 000 : la superficie de la Nouvelle-Aquitaine vaut 7 fois celle de l’Île-de-France.', { lot: 'calc' }),
        mots('densite', 'Une île a 20 000 habitants et une superficie de 100 km². Combien cela fait-il d’habitants par kilomètre carré ?', ['20', '200', '2 000', '20 100'], '200', 'On partage les 20 000 habitants entre les 100 km² : 20 000 ÷ 100 = 200.', { lot: 'calc', fixe: 1 }),
        mots('compare', 'La vallée A a 500 habitants sur 10 km². La vallée B a 600 habitants sur 30 km². Où les habitants sont-ils le plus serrés ?', ['dans la vallée A', 'dans la vallée B', 'pareil dans les deux', 'on ne peut pas savoir'], 'dans la vallée A', 'A : 500 ÷ 10 = 50 habitants par km². B : 600 ÷ 30 = 20. La vallée B a plus d’habitants, mais bien plus de place.', { lot: 'calc', fixe: 1 }),
        mots('hivers', 'Pourquoi y a-t-il peu d’habitants dans les hautes montagnes ?', ['Il y fait froid et le sol est en pente', 'Il y a trop de routes', 'La mer est trop près', 'Il n’y a pas d’eau'], 'Il y fait froid et le sol est en pente', 'En haute montagne, le froid et la pente rendent difficiles les cultures, les routes et les maisons. On habite surtout dans les vallées.')] },
    { id: 'c9', titre: 'Latitude et longitude', icone: 'rose', melange: 1, calques: { grille: 1, villes: [], noms: { villes: 1 } }, tire: { l: 3, i: 2, s: 2 },
      intro: 'Les lignes couchées donnent la latitude, les lignes debout la longitude. La ligne 0° debout est le méridien de Greenwich : à gauche, c’est l’ouest (O) ; à droite, l’est (E).', retiens: 'La latitude dit si l’on est au nord ou au sud de l’équateur ; la longitude, si l’on est à l’est ou à l’ouest du méridien de Greenwich.',
      questions: [trouve('paris', [49, 2], ['strasbourg', 'brest', 'bordeaux', 'lyon']), trouve('lyon', [46, 5], ['bordeaux', 'paris', 'nice', 'strasbourg']), trouve('strasbourg', [49, 8], ['paris', 'brest', 'nice', 'lyon']), trouve('nantes', [47, -2], ['lyon', 'toulouse', 'lille', 'strasbourg']), trouve('nice', [44, 7], ['toulouse', 'strasbourg', 'lyon', 'bordeaux']), trouve('lille', [51, 3], ['brest', 'strasbourg', 'lyon', 'toulouse']), trouve('bordeaux', [45, -1], ['nice', 'nantes', 'lyon', 'lille']),
        lire('marseille', [43, 5], [[43, -5], [47, 5], [49, 3]]), lire('lyon', [46, 5], [[46, -5], [50, 5], [43, 1]]), lire('nantes', [47, -2], [[47, 2], [43, -2], [50, 5]]), lire('lille', [51, 3], [[51, -3], [46, 3], [43, 7]]), lire('strasbourg', [49, 8], [[49, -8], [45, 8], [49, 2]]),
        mots('sud', 'Quatre villes, sans carte : A est à 51° N, B à 43° N, C à 46° N, D à 48° N. Laquelle est la plus au sud ?', ['A', 'B', 'C', 'D'], 'B', 'Dans l’hémisphère nord, plus le nombre est petit, plus on est près de l’équateur, donc au sud : 43° est la plus petite latitude.', { lot: 's', fixe: 1 }),
        mots('ouest', 'Une ville est à 48° N et 4° O. Que veut dire « O » ?', ['à l’ouest de Greenwich', 'à l’ouest de Paris', 'dans l’océan', 'au-dessous de l’équateur'], 'à l’ouest de Greenwich', 'La longitude se compte à partir du méridien de Greenwich, la ligne 0°. O veut dire : à l’ouest de cette ligne.', { lot: 's' }),
        mots('equateur', 'Quelle est la latitude de l’équateur ?', ['0°', '45° N', '90° N', '180°'], '0°', 'L’équateur est la ligne 0° : on compte les latitudes à partir de lui, jusqu’à 90° aux pôles.', { lot: 's', fixe: 1 }),
        mots('milieu', 'La France de métropole va d’environ 41° N, au sud de la Corse, à 51° N, tout au nord. Quelle latitude passe au milieu ?', ['41° N', '46° N', '51° N', '92° N'], '46° N', 'De 41 à 51, il y a 10. La moitié de 10 est 5 : 41 + 5 = 46.', { lot: 's', fixe: 1 })] },
    { id: 'c10', titre: 'Quelle heure là-bas ?', icone: 'palmier', monde: 1, melange: 1, calques: { equateur: 1 }, tire: { h: 2, v: 1, c: 2, o: 2 },
      intro: 'La Terre tourne : il ne fait pas jour partout en même temps. La ligne rouge est l’équateur.', retiens: 'À l’est, l’heure est en avance ; à l’ouest, elle est en retard. Au sud de l’équateur, l’été commence en décembre.',
      questions: [heure('guadeloupe', 'en Guadeloupe', 12, [5, 7, 12, 17]), heure('guyane', 'en Guyane', 14, [4, 10, 14, 18]), heure('reunion', 'à La Réunion', 17, [14, 17, 20, 23]), heure('mayotte', 'à Mayotte', 8, [6, 8, 10, 12]),
        avion('reunion', 'à La Réunion', 20, 11, 10, [4, 7, 10, 23]), avion('guadeloupe', 'en Guadeloupe', 11, 9, 15, [2, 15, 20, 23]), avion('guyane', 'en Guyane', 10, 9, 15, [6, 15, 19, 23]),
        copie({ id: 'k-reunion', t: 'Quelle terre est à 21° au sud de l’équateur et à 55° de longitude est ?', choix: OM, bon: 'reunion', aide: 'Au sud et à l’est : on cherche dans l’océan Indien. La Réunion est plus au sud que Mayotte.' }, { lot: 'c', coor: [-21, 55] }),
        copie({ id: 'k-guyane', t: 'Quelle terre est à 4° au nord de l’équateur et à 53° de longitude ouest ?', choix: OM, bon: 'guyane', aide: 'À 4°, on est presque sur l’équateur. À l’ouest, c’est la Guyane, en Amérique du Sud.' }, { lot: 'c', coor: [4, -53] }),
        copie({ id: 'k-mayotte', t: 'Quelle terre est à 13° au sud de l’équateur et à 45° de longitude est ?', choix: OM, bon: 'mayotte', aide: 'Au sud et à l’est, dans l’océan Indien : Mayotte est entre l’Afrique et Madagascar, plus au nord que La Réunion.' }, { lot: 'c', coor: [-13, 45] }),
        mots('ete', 'En janvier, c’est l’hiver à Paris. Où est-ce l’été ?', ['à La Réunion', 'à Lille', 'en Corse', 'nulle part'], 'à La Réunion', 'La Réunion est au sud de l’équateur : les saisons y sont inversées. En janvier, c’est l’été.', { lot: 'o' }),
        mots('bresil', 'Quelle terre française touche le Brésil ?', ['la Guyane', 'la Martinique', 'Mayotte', 'La Réunion'], 'la Guyane', 'La Guyane est en Amérique du Sud, entre le Suriname et le Brésil. Les trois autres sont des îles.', { lot: 'o' }),
        copie(suite('soleil', 'Le soleil se lève d’abord à l’est. Touche La Réunion, Mayotte et la Guyane, dans l’ordre où elles voient le soleil.', null, ['reunion', 'mayotte', 'guyane'], 'La plus à l’est est La Réunion, puis vient Mayotte. La Guyane est loin à l’ouest, de l’autre côté de l’Atlantique.'), { choix: OM, lot: 'o', soleil: 1 })] },
    { id: 'c11', titre: 'Le défi des explorateurs', icone: 'coupe', melange: 1, intro: 'Dernière étape : un peu de tout, en plus difficile. Prends ton temps !', tire: { c1: 1, c2: 1, c3: 2, c4: 1, c5: 1, c6: 2, c7: 1, c8: 1, c9: 1, c10: 1 }, questions: [] }
  ];
  // le défi reprend les questions des autres étapes, chacune avec sa carte ou son dessin
  m9.slice(0, 10).forEach(function (src) {
    src.questions.forEach(function (q) { var c = copie({}, q); c.id = src.id + '-' + q.id; c.lot = src.id; c.rang = 0; if (!c.calques) { if (src.sansCarte) c.sans = 1; else c.calques = src.calques; } c.monde = src.monde; m9[10].questions.push(c); });
  });
  M.soigner(m9); M.soigner(INFOS); M.soigner(AIDE_EAU);
  M[9] = m9; M.CHEF = CHEF; M.AIDE_EAU = AIDE_EAU; M.HEURES = H; M.ANGLE = ANGLE;
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})(this);
