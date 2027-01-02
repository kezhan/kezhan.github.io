// L'atelier des mesures : les établis, leurs défis et les règles. Aucun dessin ici, aucun écran : ce fichier se lit
// aussi bien dans le navigateur (window.Mesures) que dans node (verifier.js), qui rejoue chaque défi.
//   Mesures.ACT[age]              la liste des établis (6 à 4 ans, 9 à 7 ans)
//   Mesures.defis(age, id, g)     les 5 défis d'un établi, tirés avec la graine g (même graine, mêmes défis)
//   Mesures.juge(d, e)            { ok, aide } : l'état e répond-il au défi d ?
//   Mesures.resoudre(d)           un état gagnant, atteignable avec les instruments du défi (ou null)
(function (racine) {
  'use strict';
  var M = {}, NB = '\u00a0';

  /* ───────── hasard reproductible ───────── */
  function alea(g) {
    var a = (g * 2654435761 + 12345) >>> 0;
    return function () { a = (a + 0x6D2B79F5) | 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  }
  function ent(r, a, b) { return a + Math.floor(r() * (b - a + 1)); }
  function pris(r, t) { return t[Math.floor(r() * t.length)]; }
  function melange(r, t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(r() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function somme(t) { return t.reduce(function (s, x) { return s + x; }, 0); }

  /* ───────── écrire les nombres et les unités ───────── */
  function nombre(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u202f'); }       // 1 250 : espace fine insécable
  function q(n, u) { return nombre(n) + NB + u; }
  function mcm(cm) { var m = Math.floor(cm / 100), c = cm % 100; return m ? q(m, 'm') + (c ? NB + q(c, 'cm') : '') : q(c, 'cm'); }
  function cmmm(mm) { var c = Math.floor(mm / 10), r = mm % 10; return c ? q(c, 'cm') + (r ? NB + q(r, 'mm') : '') : q(r, 'mm'); }
  function kgg(g) { var k = Math.floor(g / 1000), r = g % 1000; return k ? q(k, 'kg') + (r ? NB + q(r, 'g') : '') : q(r, 'g'); }
  // the decilitre and the centilitre are not used in British schools: on the English page they become millilitres
  M.EN = !!(racine.Joueurs && racine.Joueurs.langue && racine.Joueurs.langue() === 'en');
  function dl(n) { return M.EN ? q(n * 100, 'ml') : q(n, 'dL'); }
  M.nombre = nombre; M.q = q; M.mcm = mcm; M.cmmm = cmmm; M.kgg = kgg;

  /* ───────── les établis ───────── */
  M.ACT = {
    4: [
      { id: 'tailles', nom: 'Grand ou petit\u00a0?', dit: 'Grand ou petit' },
      { id: 'cubes', nom: 'Combien de cubes\u00a0?', dit: 'Combien de cubes' },
      { id: 'circuit', nom: 'Le circuit de billes', dit: 'Le circuit de billes' },
      { id: 'balance', nom: 'Lourd ou léger\u00a0?', dit: 'Lourd ou léger' },
      { id: 'bocaux', nom: 'Plein ou vide\u00a0?', dit: 'Plein ou vide' },
      { id: 'durees', nom: 'Longtemps ou pas longtemps\u00a0?', dit: 'Longtemps ou pas longtemps' }
    ],
    7: [
      { id: 'regle', nom: 'La règle graduée', dit: 'La règle graduée' },
      { id: 'tracer', nom: 'Tracer un trait', dit: 'Tracer un trait' },
      { id: 'metre', nom: 'Le mètre ruban', dit: 'Le mètre ruban' },
      { id: 'masses', nom: 'La balance et ses masses', dit: 'La balance et ses masses' },
      { id: 'verres', nom: 'Verser et transvaser', dit: 'Verser et transvaser' },
      { id: 'outils', nom: 'Le bon outil, la bonne unité', dit: 'Le bon outil, la bonne unité' },
      { id: 'convertir', nom: 'Comparer et convertir', dit: 'Comparer et convertir' },
      { id: 'problemes', nom: 'Les problèmes de l’atelier', dit: 'Les problèmes de l’atelier' },
      { id: 'plan', nom: 'Le grand projet', dit: 'Le grand projet' }
    ]
  };

  // les grands établis : neuf ans et plus, seulement avec un joueur, après les neuf de 7 ans
  M.GRANDS_ACT = [
    { id: 'virgule', nom: 'Les mesures à virgule' }, { id: 'heures', nom: 'Les heures et les minutes' }, { id: 'contour', nom: 'Le tour des planches' },
    { id: 'surface', nom: 'La surface à peindre' }, { id: 'doses', nom: 'Les bonnes doses' }, { id: 'echelle', nom: 'L’échelle du plan' },
    { id: 'volume', nom: 'Remplir la caisse' }, { id: 'angles', nom: 'Le rapporteur' }, { id: 'chantier', nom: 'Le grand chantier' }
  ];
  M.GRANDS_ACT.forEach(function (a) { a.dit = a.nom; });
  // l'âge où chaque établi se joue d'habitude : Joueurs.avance s'en sert pour le départ d'un joueur
  M.DES = { 4: [3.2, 3.8, 4.2, 4.5, 4.8, 5.2], 7: [6.1, 6.3, 6.6, 6.9, 7.2, 7.4, 7.7, 8, 8.2, 8.6, 8.9, 9.3, 9.7, 10.2, 10.6, 11.1, 11.4, 11.7] };

  /* ───────── ce que l'on mesure ───────── */
  // les choses à comparer (4 ans) : le nom, son genre, pour accorder « le plus long » ou « la plus longue »
  M.SORTES = {
    crayon: { un: 'le crayon', les: 'les crayons', f: false },
    planche: { un: 'la planche', les: 'les planches', f: true },
    echelle: { un: 'l’échelle', les: 'les échelles', f: true },
    pinceau: { un: 'le pinceau', les: 'les pinceaux', f: false },
    vis: { un: 'la vis', les: 'les vis', f: true }
  };
  // les choses que l'on pèse ; m : la masse en billes (4 ans) ; g : la fourchette en grammes (7 ans)
  M.CHOSES = {
    plume: { un: 'la plume', m: 1 }, ballon: { un: 'le ballon', m: 1 }, cle: { un: 'la clé', m: 2, g: [210, 290] },
    pomme: { un: 'la pomme', m: 3, g: [150, 250] }, ourson: { un: 'l’ourson', m: 4, g: [300, 450] }, pot: { un: 'le pot de peinture', m: 5, g: [1050, 1450] },
    marteau: { un: 'le marteau', m: 6, g: [350, 650] }, boule: { un: 'la boule de fer', m: 7, g: [660, 780] }, rabot: { un: 'le rabot', m: 6, g: [1100, 1400] }
  };
  // les petites choses que l'on mesure à la règle
  M.PETITS = { vis: { un: 'la vis', de: 'de la vis' }, clou: { un: 'le clou', de: 'du clou' }, crayon: { un: 'le crayon', de: 'du crayon' }, cheville: { un: 'la cheville en bois', de: 'de la cheville' }, pinceau: { un: 'le pinceau', de: 'du pinceau' } };
  // les grandes, au mètre ruban
  M.GRANDS = { planche: { un: 'la planche', de: 'de la planche' }, etabli: { un: 'l’établi', de: 'de l’établi' }, echelle: { un: 'l’échelle', de: 'de l’échelle' }, etagere: { un: 'l’étagère', de: 'de l’étagère' }, banc: { un: 'le banc', de: 'du banc' } };
  // ce qui dure un instant, ce qui dure longtemps
  M.COURTS = [{ nom: 'bougie', dit: 'souffler une bougie' }, { nom: 'ampoule', dit: 'allumer la lumière' }, { nom: 'bulle', dit: 'éclater une bulle de savon' }, { nom: 'porte', dit: 'ouvrir la porte' }, { nom: 'clin', dit: 'cligner des yeux' }];
  M.LONGS = [{ nom: 'nuit', dit: 'dormir toute la nuit' }, { nom: 'fleur', dit: 'regarder une fleur pousser' }, { nom: 'maison', dit: 'construire une maison' }, { nom: 'gateau', dit: 'faire cuire un gâteau' }];
  M.INSTRUMENTS = { regle: 'la règle', ruban: 'le mètre ruban', balance: 'la balance', verre: 'le verre gradué', chrono: 'le chronomètre' };
  M.UNITES = { mm: 'millimètre', cm: 'centimètre', m: 'mètre', km: 'kilomètre', g: 'gramme', kg: 'kilogramme', L: 'litre', dL: 'décilitre', cL: 'centilitre', ml: 'millilitre', s: 'seconde', min: 'minute', h: 'heure', t: 'tonne', '°': 'degré' };
  // les unités de deux mots, et ce que l'on compte
  M.UNITES2 = { 'cm²': 'centimètres carrés', 'm²': 'mètres carrés' };
  M.unites = function (u) { return M.UNITES2[u] || (M.UNITES[u] ? M.UNITES[u] + 's' : u); };
  // ce que mesure chaque instrument, chaque unité ; et les unités, de la plus petite à la plus grande
  M.SERT = { regle: 'une longueur', ruban: 'une longueur', balance: 'une masse', verre: 'une contenance', chrono: 'une durée' };
  M.MESURE = { mm: 'une longueur', cm: 'une longueur', m: 'une longueur', km: 'une longueur', g: 'une masse', kg: 'une masse', L: 'une contenance', dL: 'une contenance', cL: 'une contenance', ml: 'une contenance', s: 'une durée', min: 'une durée', h: 'une durée' };
  M.ORDRE = ['mm', 'cm', 'm', 'km', 'g', 'kg', 'ml', 'cL', 'dL', 'L', 's', 'min', 'h'];
  function leLa(u) { return ({ s: 'La ', min: 'La ', h: 'L’' }[u] || 'Le ') + M.UNITES[u]; }
  M.QUESTIONS = [
    { quoi: 'la longueur d’un clou', picto: 'clou', instrument: 'regle', unite: 'cm', unites: ['cm', 'm', 'kg'] },
    { quoi: 'la longueur d’une fourmi', picto: 'fourmi', instrument: 'regle', unite: 'mm', unites: ['mm', 'm', 'km'] },
    { quoi: 'la longueur d’un crayon', picto: 'crayon', instrument: 'regle', unite: 'cm', unites: ['cm', 'km', 'L'] },
    { quoi: 'la largeur de l’atelier', picto: 'atelier', instrument: 'ruban', unite: 'm', unites: ['m', 'mm', 'g'] },
    { quoi: 'la hauteur de la porte', picto: 'porte', instrument: 'ruban', unite: 'm', unites: ['m', 'km', 'L'] },
    { quoi: 'la masse d’une vis', picto: 'vis', instrument: 'balance', unite: 'g', unites: ['g', 'kg', 'cm'] },
    { quoi: 'la masse d’un gros sac de sable', picto: 'sac', instrument: 'balance', unite: 'kg', unites: ['kg', 'g', 'L'] },
    { quoi: 'la masse d’une pomme', picto: 'pomme', instrument: 'balance', unite: 'g', unites: ['g', 'm', 'kg'] },
    { quoi: 'la contenance d’un seau', picto: 'seau', instrument: 'verre', unite: 'L', unites: ['L', 'cL', 'm'] },
    { quoi: 'la contenance d’une cuillère', picto: 'cuillere', instrument: 'verre', unite: 'cL', unites: ['cL', 'L', 'kg'] },
    { quoi: 'la contenance d’un arrosoir', picto: 'arrosoir', instrument: 'verre', unite: 'L', unites: ['L', 'cL', 'g'] },
    { quoi: 'le temps pour planter un clou', picto: 'marteau', instrument: 'chrono', unite: 's', unites: ['s', 'h', 'cm'] },
    { quoi: 'le temps de séchage de la peinture', picto: 'peinture', instrument: 'chrono', unite: 'h', unites: ['h', 's', 'm'] },
    { quoi: 'le temps pour se brosser les dents', picto: 'brosse', instrument: 'chrono', unite: 'min', unites: ['min', 'h', 'g'] }
  ];
  M.PLANS = {
    nichoir: { un: 'le nichoir', a: 'le toit', b: 'le perchoir', fin: 'Le nichoir est prêt\u00a0: un oiseau s’y installe déjà\u00a0!' },
    bateau: { un: 'le petit voilier', a: 'la coque', b: 'le mât', fin: 'Le voilier est prêt à prendre le large\u00a0!' },
    fusee: { un: 'la fusée en bois', a: 'le corps', b: 'l’aileron', fin: 'La fusée est prête pour le décollage\u00a0!' }
  };
  M.MASSES = [1000, 500, 200, 100, 100, 50, 20, 10, 10];

  /* ───────── 4 ans ───────── */
  function tailles(r, n) { return melange(r, [28, 40, 52, 64, 76, 88, 100]).slice(0, n); }
  function touche(r, sorte, sens, n, mot, decale) {
    var t = tailles(r, n), S = M.SORTES[sorte], grand = mot === 'long' || mot === 'grand', rep = t.indexOf(grand ? Math.max.apply(null, t) : Math.min.apply(null, t));
    var adj = { long: ['long', 'longue'], court: ['court', 'courte'], grand: ['grand', 'grande'], petit: ['petit', 'petite'] }[mot][S.f ? 1 : 0];
    return { type: 'touche', sorte: sorte, sens: sens, q: mot, rep: rep, decale: !!decale, cherche: (S.f ? 'la plus ' : 'le plus ') + adj, dit: 'Touche ' + S.un + (S.f ? ' la plus ' : ' le plus ') + adj + '.',
      objets: t.map(function (x) { return { t: x, dec: decale ? ent(r, 0, 100 - x) : 0 }; }) };
  }
  function ranger(r, sorte, n, ordre) {
    var S = M.SORTES[sorte], t = tailles(r, n), tri = t.slice().sort(function (a, b) { return a - b; });
    while (n > 1 && String(t) === String(ordre === 'croissant' ? tri : tri.slice().reverse())) t = melange(r, t);      // jamais déjà rangé
    return { type: 'ranger', sorte: sorte, ordre: ordre, objets: t.map(function (x) { return { t: x }; }),
      dit: 'Range ' + S.les + (ordre === 'croissant' ? (S.f ? ' de la plus petite à la plus grande.' : ' du plus petit au plus grand.') : (S.f ? ' de la plus grande à la plus petite.' : ' du plus grand au plus petit.')) };
  }
  var GEN = { 4: {}, 7: {} };
  GEN[4].tailles = function (r) {
    return [touche(r, 'crayon', 'h', 2, 'long'), touche(r, 'planche', 'h', 3, 'court', true), ranger(r, 'crayon', 3, 'croissant'),
      touche(r, 'echelle', 'v', 4, pris(r, ['grand', 'petit'])), ranger(r, 'echelle', 4, pris(r, ['croissant', 'decroissant']))];
  };
  GEN[4].cubes = function (r) {
    var objets = melange(r, ['crayon', 'vis', 'pinceau', 'planche', 'crayon']), ns = [ent(r, 2, 3), ent(r, 3, 4), ent(r, 5, 6), ent(r, 6, 7), ent(r, 8, 9)];
    if (ns[1] === ns[0]) ns[1]++; if (ns[3] === ns[2]) ns[3]++;
    return ns.map(function (n, i) {
      return { type: 'cubes', objet: objets[i], n: n, max: 10, dit: 'Combien de cubes mesure ' + M.SORTES[objets[i]].un + '\u00a0? Pose les cubes, puis touche le bon nombre.' };
    });
  };
  GEN[4].circuit = function (r) {
    return [2, 3, 3, 4, 4].map(function (n, i) {
      var t = melange(r, [30, 42, 54, 66, 78, 90]).slice(0, n), rep = ent(r, 0, n - 1);
      return { type: 'circuit', planches: t, trou: t[rep], rep: rep, dit: i ? 'Quelle planche a juste la bonne longueur\u00a0? Fais-la glisser dans le trou.' : 'Il manque un morceau au circuit de billes\u00a0! Fais glisser la planche qui a juste la bonne longueur.' };
    });
  };
  GEN[4].balance = function (r) {
    function lourd(a, b, mot) {
      var o = melange(r, [a, b]), ma = M.CHOSES[o[0]].m, mb = M.CHOSES[o[1]].m;
      return { type: 'lourd', objets: o, q: mot, rep: (ma > mb) === (mot === 'lourd') ? 0 : 1, dit: 'Pose les deux objets sur la balance. Lequel est le plus ' + (mot === 'lourd' ? 'lourd' : 'léger') + '\u00a0?' };
    }
    function billes(nom) { return { type: 'billes', objet: nom, n: M.CHOSES[nom].m, max: 8, dit: 'Combien de billes pèse ' + M.CHOSES[nom].un + '\u00a0? Ajoute des billes pour faire l’équilibre.' }; }
    return [lourd('marteau', pris(r, ['plume', 'cle']), 'lourd'), lourd(pris(r, ['pomme', 'cle']), pris(r, ['boule', 'pot']), 'leger'),
      lourd('ballon', pris(r, ['boule', 'cle', 'pomme']), 'lourd'), billes(pris(r, ['cle', 'pomme'])), billes(pris(r, ['ourson', 'pot', 'marteau']))];
  };
  GEN[4].bocaux = function (r) {
    function remplir(cible, depart, tol, dit) { return { type: 'remplir', cible: cible, depart: depart, tol: tol, dit: dit, voix: dit + (depart < cible ? ' Garde le doigt sur le robinet.' : ' Garde le doigt sur le bouton du milieu.') + ' Quand c’est prêt, touche la coche.' }; }
    var mot = pris(r, ['plein', 'vide', 'moitie']), niveaux = melange(r, [0, 0.5, 1]), quart = pris(r, [0.25, 0.75]);
    return [remplir(1, 0, 0.08, 'Ouvre le robinet et remplis le bocal en entier\u00a0: il doit être plein.'),
      { type: 'bocaux', niveaux: niveaux, q: mot, rep: niveaux.indexOf({ plein: 1, vide: 0, moitie: 0.5 }[mot]), dit: 'Touche le bocal ' + { plein: 'plein', vide: 'vide', moitie: 'à moitié plein' }[mot] + '.' },
      remplir(0.5, 0, 0.09, 'Remplis le bocal à moitié\u00a0: arrête-toi au milieu.'),
      remplir(0, pris(r, [0.6, 1]), 0.05, 'Vide le bocal\u00a0: il ne doit plus rien rester.'),
      remplir(quart, quart < 0.5 ? 1 : 0, 0.08, 'Regarde le petit bocal. Mets autant d’eau dans le grand.')];
  };
  GEN[4].durees = function (r) {
    var c = melange(r, M.COURTS), l = melange(r, M.LONGS);
    function vie(i, mot) {
      var paire = melange(r, [c[i], l[i]]);
      return { type: 'vie', choses: paire, q: mot, rep: paire.indexOf(mot === 'long' ? l[i] : c[i]),
        dit: 'Qu’est-ce qui dure le ' + (mot === 'long' ? 'plus' : 'moins') + ' longtemps\u00a0: ' + paire[0].dit + ', ou ' + paire[1].dit + '\u00a0?' };
    }
    function sabliers(n, mot) {
      var d = melange(r, [2, 4, 6]).slice(0, n);
      return { type: 'sabliers', durees: d, q: mot, rep: d.indexOf(mot === 'long' ? Math.max.apply(null, d) : Math.min.apply(null, d)),
        dit: 'Retourne les sabliers et regarde bien. Lequel coule le ' + (mot === 'long' ? 'plus' : 'moins') + ' longtemps\u00a0?' };
    }
    return [sabliers(2, 'long'), vie(0, 'long'), vie(1, 'court'), sabliers(3, 'court'), vie(2, pris(r, ['long', 'court']))];
  };

  /* ───────── 7 ans ───────── */
  function champs(u, v) { return u.map(function (x, i) { return { u: x, v: v[i] }; }); }
  function sansDizaine(r, a, b) { var n; do { n = ent(r, a, b); } while (n % 10 === 0); return n; }
  GEN[7].regle = function (r) {
    var o = melange(r, Object.keys(M.PETITS)), a = ent(r, 3, 5), b = ent(r, 6, 9), c = sansDizaine(r, 23, 58), d = sansDizaine(r, 31, 68), deb = ent(r, 2, 3), e = ent(r, 3, 6);
    function un(i, mm, regle, u, v, dit) { return { type: 'regle', objet: o[i], mm: mm, regle: regle, champs: champs(u, v), dit: dit }; }
    return [
      un(0, a * 10, { cm: 10, debut: 0 }, ['cm'], [a], 'Fais glisser la règle sous ' + M.PETITS[o[0]].un + '. Place bien le zéro au bout, puis lis la longueur.'),
      un(1, b * 10, { cm: 10, debut: 0 }, ['cm'], [b], 'Mesure ' + M.PETITS[o[1]].un + ' en centimètres. Le zéro, pas le bord de la règle\u00a0!'),
      un(4, e * 10, { cm: 10, debut: deb }, ['cm'], [e], 'Oh\u00a0! La règle est cassée\u00a0: elle commence à ' + deb + '. Mesure quand même ' + M.PETITS[o[4]].un + '.'),
      un(2, c, { cm: 7, debut: 0 }, ['mm'], [c], 'Défi\u00a0! Mesure ' + M.PETITS[o[2]].un + ' en millimètres. Chaque petit trait compte 1' + NB + 'mm.'),
      un(3, d, { cm: 7, debut: 0 }, ['cm', 'mm'], [Math.floor(d / 10), d % 10], 'Défi\u00a0! Mesure ' + M.PETITS[o[3]].un + '\u00a0: combien de centimètres, et combien de millimètres en plus\u00a0?')
    ];
  };
  GEN[7].tracer = function (r) {
    var a = ent(r, 3, 5), b = ent(r, 6, 9), c = ent(r, 2, 8) * 10 + 5, e = sansDizaine(r, 31, 68), f = pris(r, [1, 2, 10]);
    function un(mm, cm, texte, defi) { return { type: 'tracer', mm: mm, regle: { cm: cm, debut: 0 }, but: 'un trait de ' + texte, dit: (defi ? 'Défi\u00a0! ' : '') + 'Trace un trait de ' + texte + '. Pose le zéro de la règle sur le point, puis tire le crayon.' }; }
    return [un(a * 10, 10, q(a, 'cm')), un(b * 10, 10, q(b, 'cm')), un(f * 10, 10, q(f, 'cm')), un(c, 10, cmmm(c), true), un(e, 7, cmmm(e), true)];
  };
  GEN[7].metre = function (r) {
    var o = melange(r, Object.keys(M.GRANDS)), cms = [ent(r, 12, 19) * 5, ent(r, 105, 145), ent(r, 24, 38) * 5, ent(r, 151, 239), ent(r, 201, 245)];
    function estimations(cm) {                 // trois ordres de grandeur : dix fois trop petit, le bon, dix fois trop grand
      var rond = Math.round(cm / 10) * 10;
      return melange(r, [{ t: 'environ ' + q(Math.round(cm / 10), 'cm'), ok: false }, { t: 'environ ' + mcm(rond), ok: true }, { t: 'environ ' + q(Math.round(cm / 10), 'm'), ok: false }]);
    }
    return cms.map(function (cm, i) {
      var deux = i === 2 || i === 4, G = M.GRANDS[o[i]], est = estimations(cm);
      return { type: 'metre', objet: o[i], cm: cm, choix: est.map(function (x) { return x.t; }), estime: est.findIndex(function (x) { return x.ok; }),
        champs: deux ? champs(['m', 'cm'], [Math.floor(cm / 100), cm % 100]) : champs(['cm'], [cm]),
        dit: 'D’abord, estime\u00a0: quelle est la longueur ' + G.de + '\u00a0? Bricole mesure 1' + NB + 'm.',
        dit2: 'Tire le mètre ruban jusqu’au bout ' + G.de + ', puis lis la mesure' + (deux ? ' en mètres et centimètres.' : cm > 100 ? ' en centimètres.' : '.') };
    });
  };
  function peser(r, nom, g, masses, deux) {
    return { type: 'peser', objet: nom, g: g, masses: masses, champs: deux ? champs(['kg', 'g'], [Math.floor(g / 1000), g % 1000]) : champs(['g'], [g]),
      dit: 'Pose des masses sur l’autre plateau pour équilibrer la balance. Combien pèse ' + M.CHOSES[nom].un + (deux ? ', en kilogrammes et grammes\u00a0?' : g >= 1000 ? ', en grammes\u00a0?' : '\u00a0?') };
  }
  function entre(r, nom, pas) { var f = M.CHOSES[nom].g; return ent(r, Math.ceil(f[0] / pas), Math.floor(f[1] / pas)) * pas; }
  GEN[7].masses = function (r) {
    var n1 = pris(r, ['pomme', 'ourson']), n2 = pris(r, ['marteau', 'boule', 'cle']), g2 = entre(r, n2, 10), g4, cible = pris(r, [250, 350, 550, 650, 700, 750, 800, 850]);
    if (g2 % 50 === 0) g2 += 10 * ent(r, 1, 4);
    do { g4 = entre(r, 'rabot', 10); } while (g4 % 50 === 0);
    return [peser(r, n1, entre(r, n1, 50), [500, 200, 100, 100, 50]), peser(r, n2, g2, [500, 200, 100, 100, 50, 20, 10, 10]),
      peser(r, 'pot', entre(r, 'pot', 50), [1000, 500, 200, 100, 100, 50], true), peser(r, 'rabot', g4, M.MASSES, true),
      { type: 'doser', g: cible, masses: [500, 200, 100, 50], pas: 10, max: 1200, dit: 'Il faut ' + q(cible, 'g') + ' de clous. Pose les bonnes masses, puis ajoute des clous jusqu’à l’équilibre.' }];
  };
  GEN[7].verres = function (r) {
    var a = ent(r, 3, 9), b = pris(r, [15, 25, 35, 45]), pot = M.EN ? 'L' : 'dL';
    function tr(p, i) { p = pris(r, p); return { type: 'transvaser', pots: [p[0], p[1]], cible: p[2], u: pot, coups: [2, 4, 6][i],
      dit: 'Deux pots sans graduations\u00a0: ' + q(p[0], pot) + ' et ' + q(p[1], pot) + '. Remplis, vide et transvase pour obtenir exactement ' + q(p[2], pot) + ' dans un pot.' }; }
    var v1 = M.EN ? { type: 'verser', cap: 1000, pas: 100, chiffres: 100, u: 'ml', cible: a * 100 } : { type: 'verser', cap: 10, pas: 1, chiffres: 1, u: 'dL', cible: a };
    var v2 = M.EN ? { type: 'verser', cap: 500, pas: 50, chiffres: 100, u: 'ml', cible: b * 10 } : { type: 'verser', cap: 50, pas: 5, chiffres: 10, u: 'cL', cible: b };
    v1.dit = 'Ouvre le robinet et verse exactement ' + q(v1.cible, v1.u) + ' d’eau dans le grand verre gradué.';
    v2.dit = 'Verse exactement ' + q(v2.cible, v2.u) + '. Un trait vaut ' + q(v2.pas, v2.u) + '\u00a0: vise entre deux nombres.';
    return [
      v1,
      tr([[3, 2, 1], [5, 3, 2], [5, 2, 3], [4, 3, 1]], 0),
      v2,
      tr([[4, 3, 2], [5, 2, 1], [5, 4, 3], [5, 3, 1]], 1), tr([[5, 3, 4], [7, 5, 4]], 2)
    ];
  };
  GEN[7].outils = function (r) {
    var parOutil = {};
    melange(r, M.QUESTIONS).forEach(function (x) { if (!parOutil[x.instrument]) parOutil[x.instrument] = x; });
    return melange(r, Object.keys(parOutil)).map(function (k) {
      var x = parOutil[k];
      function ml(u) { return M.EN && u === 'cL' ? 'ml' : u; }
      return { type: 'outil', quoi: x.quoi, picto: x.picto, instrument: x.instrument, unite: ml(x.unite), unites: melange(r, x.unites).map(ml),
        dit: 'Pour mesurer ' + x.quoi + ', quel instrument choisis-tu\u00a0?', dit2: 'Et avec quelle unité\u00a0?' };
    });
  };
  function compare(ta, va, tb, vb, pareil) {
    return { type: 'compare', voix: 'Compare ' + ta + ' et ' + tb + '. Quel signe va entre les deux\u00a0?', a: { t: ta, v: va }, b: { t: tb, v: vb }, rep: va < vb ? '<' : va > vb ? '>' : '=', pareil: pareil,
      dit: 'Compare\u00a0: quel signe va entre les deux étiquettes\u00a0?' };
  }
  GEN[7].convertir = function (r) {
    var a = ent(r, 2, 9), m = ent(r, 1, 2), c = ent(r, 1, 9) * 5, autre = m * 100 + c + pris(r, [-15, -5, 0, 0, 5, 10]), l = ent(r, 2, 5);
    function conv(texte, u, v, aide, methode) { return { type: 'conv', texte: texte, champs: champs([u], [v]), memo: aide, methode: methode, voix: 'Complète l’égalité. ' + texte + '\u00a0?', dit: 'Complète l’égalité. ' + aide + '.' }; }
    function fois(k, une) { return 'C’est ' + k + ' fois ' + une + '. Compte de ' + une.replace(/\D+$/, '') + ' en ' + une.replace(/\D+$/, '') + '.'; }
    var d5 = pris(r, [0, 1, 2]), dc = l * 10 + pris(r, [-5, 0, 5]);
    var pese = pris(r, [600, 800, 900, 1000, 1000, 1100]), petit = ent(r, 2, 3);
    // CE1 : mètres et centimètres, kilogramme et grammes, sans dépasser mille ; le reste est un défi, posé en dernier
    var l5 = [
      conv(q(a, 'm') + ' = … cm', 'cm', a * 100, '1' + NB + 'm = 100' + NB + 'cm', fois(a, q(100, 'cm'))),
      compare(q(1, 'kg'), 1000, q(pese, 'g'), pese, 'g'),
      compare(mcm(m * 100 + c), m * 100 + c, q(autre, 'cm'), autre, 'cm'),
      conv(mcm(m * 100 + c + 5) + ' = … cm', 'cm', m * 100 + c + 5, '1' + NB + 'm = 100' + NB + 'cm', 'Change d’abord ' + q(m, 'm') + ' en centimètres, puis ajoute les ' + q(c + 5, 'cm') + '.'),
      d5 === 0 ? conv(q(petit, 'kg') + ' = … g', 'g', petit * 1000, '1' + NB + 'kg = ' + q(1000, 'g'), fois(petit, q(1000, 'g')))
        : d5 === 1 ? (M.EN ? conv(q(l, 'L') + ' = … ml', 'ml', l * 1000, '1' + NB + 'L = ' + q(1000, 'ml'), fois(l, q(1000, 'ml'))) : conv(q(l, 'L') + ' = … dL', 'dL', l * 10, '1' + NB + 'L = 10' + NB + 'dL', fois(l, q(10, 'dL'))))
          : M.EN ? compare(q(dc * 100, 'ml'), dc * 100, q(l, 'L'), l * 1000, 'ml') : compare(q(dc, 'dL'), dc, q(l, 'L'), l * 10, 'dL')
    ];
    l5[4].dit = 'Défi\u00a0! ' + l5[4].dit;
    return l5;
  };
  var PROBLEMES = [
    function (r) { var c = ent(r, 3, 17) * 5; return { texte: 'Une planche mesure 1' + NB + 'm. Bricole scie un morceau de ' + q(c, 'cm') + '. Combien de centimètres reste-t-il\u00a0?', u: 'cm', v: 100 - c, calcul: '1' + NB + 'm = 100' + NB + 'cm, et 100 − ' + c + ' = ' + (100 - c), picto: 'regle', indice: 'Change d’abord 1' + NB + 'm en centimètres, puis enlève le morceau scié.' }; },
    function (r) { var n = ent(r, 2, 4), p = pris(r, [200, 250]); return { texte: 'Un sac de clous pèse ' + q(p, 'g') + '. Combien pèsent ' + n + ' sacs\u00a0?', u: 'g', v: n * p, calcul: Array(n).fill(p).join(' + ') + ' = ' + nombre(n * p) + (n * p === 1000 ? ', c’est 1' + NB + 'kg' : ''), picto: 'balance', indice: 'Chaque sac pèse ' + q(p, 'g') + '. Ajoute la masse de tous les sacs.' }; },
    function (r) { var a = ent(r, 2, 4), b = ent(r, 1, 3); return { texte: 'Un seau contient 10' + NB + 'L d’eau. Bricole en verse ' + q(a, 'L') + ', puis encore ' + q(b, 'L') + '. Combien de litres reste-t-il\u00a0?', u: 'L', v: 10 - a - b, calcul: '10 − ' + a + ' − ' + b + ' = ' + (10 - a - b), picto: 'verre', indice: 'L’eau versée n’est plus dans le seau\u00a0: enlève-la, une fois, puis encore une fois.' }; },
    function (r) { var d = ent(r, 2, 4), t = ent(r, 8, 11); return { texte: 'La peinture sèche en ' + d + ' heures. Bricole finit de peindre à ' + q(t, 'h') + '. À quelle heure la peinture est-elle sèche\u00a0?', u: 'h', v: t + d, calcul: t + ' + ' + d + ' = ' + (t + d), picto: 'chrono', indice: 'Pars de ' + q(t, 'h') + ', et avance d’une heure à la fois, le temps que la peinture sèche.' }; },
    function (r) { var a = ent(r, 5, 11) * 5, b = ent(r, 4, 9) * 5; return { texte: 'Bricole colle bout à bout une baguette de ' + q(a, 'cm') + ' et une baguette de ' + q(b, 'cm') + '. Quelle longueur obtient-il\u00a0?', u: 'cm', v: a + b, calcul: a + ' + ' + b + ' = ' + (a + b) + (a + b === 100 ? ', c’est 1' + NB + 'm' : ''), picto: 'regle', indice: 'Bout à bout, les deux longueurs s’ajoutent.' }; },
    function (r) { var l = pris(r, [40, 60, 80, 100]); return { texte: 'Bricole scie une baguette de ' + mcm(l) + ' en 2 morceaux de même longueur. Combien de centimètres mesure chaque morceau\u00a0?', u: 'cm', v: l / 2, calcul: l / 2 + ' + ' + l / 2 + ' = ' + l, picto: 'regle', indice: 'Partage en deux' + (l === 100 ? ' les 100' + NB + 'cm de la baguette' : ' la longueur de la baguette') + '\u00a0: les deux moitiés sont pareilles.' }; },
    function (r) { var a = ent(r, 10, 16) * 50, b = ent(r, 2, 5) * 50; return { texte: 'Le maillet pèse ' + q(a, 'g') + ' et le tournevis ' + q(b, 'g') + '. Combien de grammes le maillet pèse-t-il de plus\u00a0?', u: 'g', v: a - b, calcul: a + ' − ' + b + ' = ' + (a - b), picto: 'balance', indice: 'Cherche la différence\u00a0: de ' + q(b, 'g') + ' pour aller à ' + q(a, 'g') + ', combien faut-il ajouter\u00a0?' }; },
    function (r) { var v = pris(r, [2, 5]); return { texte: 'Une bouteille contient 1' + NB + 'L de vernis. Combien de petits pots de ' + dl(v) + ' peut-on remplir\u00a0?', u: 'pots', v: 10 / v, calcul: M.EN ? '1' + NB + 'L = ' + q(1000, 'ml') + ', et ' + Array(10 / v).fill(v * 100).join(' + ') + ' = ' + nombre(1000) : '1' + NB + 'L = 10' + NB + 'dL, et ' + Array(10 / v).fill(v).join(' + ') + ' = 10', picto: 'verre', indice: 'Change 1' + NB + 'L en ' + (M.EN ? 'millilitres' : 'décilitres') + ', puis compte de ' + (M.EN ? v * 100 : v) + ' en ' + (M.EN ? v * 100 : v) + '.' }; }
  ];
  var RANG = [5, 6, 2, 3, 1, 4, 7, 8];                    // la difficulté de chaque énoncé : une étape et de petits nombres d'abord, les décilitres en dernier
  M.RANG = RANG; M.NB_PROBLEMES = PROBLEMES.length;
  GEN[7].problemes = function (r) {
    // cinq énoncés au hasard, posés du plus simple au plus difficile
    return melange(r, PROBLEMES).slice(0, 5).sort(function (a, b) { return RANG[PROBLEMES.indexOf(a)] - RANG[PROBLEMES.indexOf(b)]; }).map(function (f) {
      var p = f(r);
      return { type: 'probleme', texte: p.texte, champs: champs([p.u], [p.v]), calcul: p.calcul, picto: p.picto, dit: 'Lis bien le problème, calcule, puis écris ta réponse.', voix: p.texte, indice: p.indice };
    });
  };
  GEN[7].plan = function (r) {
    var objet = pris(r, Object.keys(M.PLANS)), P = M.PLANS[objet], a = ent(r, 5, 9) * 10, b = pris(r, [0, 1]) ? ent(r, 2, 6) * 10 + 5 : sansDizaine(r, 23, 67);
    var g = pris(r, [250, 350, 550, 650, 700, 750]), eau = ent(r, 2, 8), fois = M.EN ? 100 : 1;
    var plan = { objet: objet, cotes: { a: cmmm(a), b: cmmm(b), clous: q(g, 'g'), peinture: dl(eau) } };
    function etape(d, vise) { d.plan = { objet: objet, cotes: plan.cotes, vise: vise }; return d; }
    return [
      etape({ type: 'couper', mm: a, regle: { cm: 10, debut: 0 }, piece: P.a, dit: 'On fabrique ' + P.un + '\u00a0! Lis le plan\u00a0: quelle longueur pour ' + P.a + '\u00a0? Mesure, place la scie, et coupe.' }, 'a'),
      etape({ type: 'couper', mm: b, regle: { cm: 7, debut: 0 }, piece: P.b, dit: 'Maintenant ' + P.b + '. Lis sa longueur sur le plan, et scie au millimètre près.' }, 'b'),
      etape({ type: 'doser', g: g, masses: [500, 200, 100, 50], pas: 10, max: 1200, dit: 'Combien de clous faut-il\u00a0? Lis le plan, pose les masses, puis ajoute des clous jusqu’à l’équilibre.' }, 'clous'),
      etape({ type: 'verser', cap: 10 * fois, pas: fois, chiffres: fois, u: M.EN ? 'ml' : 'dL', cible: eau * fois, peinture: true, dit: 'Et la peinture\u00a0? Lis le plan et verse la bonne quantité dans le verre gradué.' }, 'peinture'),
      etape({ type: 'montage', objet: objet, dit: 'Tout est mesuré\u00a0! Appuie sur le marteau pour assembler ' + P.un + '.' }, '')
    ];
  };

  /* ───────── les grands établis (9 à 12 ans) ───────── */
  // dec : 245 centièmes → « 2,45 » ; 250 → « 2,5 » ; 200 → « 2 »
  function dec(x, base) { var e = Math.floor(x / base), f = String(base + x % base).slice(1).replace(/0+$/, ''); return nombre(e) + (f ? ',' + f : ''); }
  M.dec = dec;
  function pb(texte, u, v, calcul, indice, image) {
    var d = { type: 'probleme', texte: texte, champs: champs([].concat(u), [].concat(v)), calcul: calcul, indice: indice, dit: image && image.dit || 'Lis bien le problème, calcule, puis écris ta réponse.' };
    if (typeof image === 'string') d.picto = image; else d.figure = image;
    d.voix = texte; return d;
  }
  function hm(min) { return Math.floor(min / 60) ? q(Math.floor(min / 60), 'h') + (min % 60 ? NB + q(min % 60, 'min') : '') : q(min, 'min'); }
  function montre(min) { return Math.floor(min / 60) + NB + 'h' + (min % 60 ? NB + ('0' + min % 60).slice(-2) : ''); }      // l'heure qu'il est : « 9 h 05 » ; hm, lui, écrit une durée : « 1 h 5 min »
  function fig(genre, o, dit) { o.genre = genre; o.dit = dit || 'Regarde bien le dessin, calcule, puis écris ta réponse.'; return o; }
  function pas(r, p, a, b) { return p * ent(r, Math.ceil(a / p), Math.floor(b / p)); }
  function conversion(r, g, u, base, p, a, b) {      // 2,45 m = … cm
    var x; do { x = pas(r, p, a, b); } while (x % base === 0);
    var une = '1' + NB + g + ' = ' + q(base, u), reste = x % base, t = dec(x, base) + NB + g + ' = … ' + u;
    return { type: 'conv', texte: t, champs: champs([u], [x]), memo: une, voix: 'Complète l’égalité. ' + t + NB + '?', dit: 'Complète l’égalité. ' + une + '.',
      methode: q(Math.floor(x / base), g) + ', c’est ' + q(x - reste, u) + '. Et ' + dec(reste, base) + NB + g + ', c’est ' + q(reste, u) + '.' };
  }
  function face(r, g, u, base, p, a, b) {            // 2,5 kg et 2 050 g : même nombre de chiffres ne veut pas dire même mesure
    var x, y; do { x = pas(r, p, a, b); } while (x % base === 0); y = x + pris(r, [0, -p, p, -p / 2, p / 2]);
    var c = melange(r, [{ t: dec(x, base) + NB + g, v: x }, { t: q(y, u), v: y }]), d = compare(c[0].t, c[0].v, c[1].t, c[1].v, u);
    d.memo = '1' + NB + g + ' = ' + q(base, u); return d;
  }
  GEN[7].virgule = function (r) {
    return [conversion(r, 'm', 'cm', 100, 5, 115, 495), conversion(r, 'cm', 'mm', 10, 1, 21, 98), face(r, 'kg', 'g', 1000, 100, 1100, 4900), M.EN ? conversion(r, 'L', 'ml', 1000, 50, 1050, 3950) : conversion(r, 'L', 'cL', 100, 5, 105, 395),
      pris(r, [0, 1]) ? conversion(r, 'km', 'm', 1000, 50, 1050, 6950) : conversion(r, 't', 'kg', 1000, 100, 1100, 9900)];
  };
  GEN[7].heures = function (r) {
    var a = pas(r, 5, 545, 640), d = pas(r, 5, 35, 55), b = pas(r, 5, 500, 560), e = pas(r, 5, 70, 160), n = ent(r, 3, 5), k = pris(r, [25, 35, 40, 45]), c = pas(r, 5, 70, 190), f = pas(r, 5, 840, 990), t = pas(r, 5, 65, 135);
    if (a % 60 + d < 60) a += 60 - a % 60 - 10;
    if (b % 60 === 0) b += 25; if ((b + e) % 60 >= b % 60) e += 60 - (e % 60) - 5; while ((b + e) % 60 >= b % 60 || e % 60 === 0) e -= 5;
    if (n * k % 60 === 0) k = 35; if (c % 60 === 0) c += 5; if (f % 60 >= t % 60) f -= f % 60 - 5; if (t % 60 === 0) t += 25; if ((f - t) % 60 === 0) f += 5;
    return [
      pb('Bricole commence à scier à ' + montre(a) + '. Il scie pendant ' + q(d, 'min') + '. À quelle heure a-t-il fini\u00a0?', ['h', 'min'], [Math.floor((a + d) / 60), (a + d) % 60], montre(a) + ' + ' + q(d, 'min') + ' = ' + montre(a + d), 'Va d’abord jusqu’à l’heure juste\u00a0: il faut ' + q(60 - a % 60, 'min') + '. Puis ajoute le reste.', 'chrono'),
      pb('Un film sur les castors dure ' + q(c, 'min') + '. Combien cela fait-il d’heures et de minutes\u00a0?', ['h', 'min'], [Math.floor(c / 60), c % 60], q(c, 'min') + ' = ' + hm(c), 'Une heure, c’est ' + q(60, 'min') + '. Enlève des paquets de 60.', 'chrono'),
      pb('L’atelier ouvre à ' + montre(b) + ' et ferme à ' + montre(b + e) + '. Combien de temps reste-t-il ouvert\u00a0?', ['h', 'min'], [Math.floor(e / 60), e % 60], 'de ' + montre(b) + ' à ' + montre(b + e) + ', il y a ' + hm(e), 'De ' + montre(b) + ' à ' + montre(b + 60 - b % 60) + ', il y a ' + q(60 - b % 60, 'min') + '. Continue jusqu’à ' + montre(b + e) + '.', 'porte'),
      pb('Bricole passe ' + n + ' couches de vernis. Chaque couche sèche en ' + q(k, 'min') + '. Combien de temps de séchage en tout\u00a0?', ['h', 'min'], [Math.floor(n * k / 60), n * k % 60], n + ' × ' + k + ' = ' + n * k + ', et ' + q(n * k, 'min') + ' = ' + hm(n * k), 'Compte d’abord toutes les minutes\u00a0: ' + n + ' fois ' + k + '. Puis enlève des paquets de 60.', 'peinture'),
      pb('Le gâteau sort du four à ' + montre(f) + '. Il a cuit pendant ' + hm(t) + '. À quelle heure Bricole l’a-t-il mis au four\u00a0?', ['h', 'min'], [Math.floor((f - t) / 60), (f - t) % 60], montre(f) + ' − ' + hm(t) + ' = ' + montre(f - t), 'Recule\u00a0: enlève d’abord ' + q(Math.floor(t / 60), 'h') + ', puis ' + q(t % 60, 'min') + '.', 'gateau')
    ];
  };
  function deuxCotes(r, a, b, c, d) { var x = ent(r, a, b), y; do { y = ent(r, c, d); } while (y >= x); return [x, y]; }
  function equerre(r) { var L = ent(r, 8, 12), H = ent(r, 6, 9), c = ent(r, 3, L - 3), d = ent(r, 2, H - 2); return { L: L, H: H, c: c, d: d }; }
  GEN[7].contour = function (r) {
    var a = deuxCotes(r, 7, 14, 3, 9), k = ent(r, 4, 15), m = deuxCotes(r, 8, 16, 4, 12), e = equerre(r), j = deuxCotes(r, 6, 12, 4, 8);
    return [
      pb('Quel est le périmètre de cette planche\u00a0? C’est la longueur de son tour.', 'cm', 2 * (a[0] + a[1]), a[0] + ' + ' + a[1] + ' + ' + a[0] + ' + ' + a[1] + ' = ' + 2 * (a[0] + a[1]), 'Fais le tour avec le doigt\u00a0: il y a quatre côtés, deux longueurs et deux largeurs.', fig('rect', { a: a[0], b: a[1], u: 'cm' })),
      pb('Ce carreau est un carré. Quel est son périmètre\u00a0?', 'cm', 4 * k, '4 × ' + k + ' = ' + 4 * k, 'Les quatre côtés du carré ont la même longueur.', fig('rect', { a: k, b: k, carre: true, u: 'cm' })),
      pb('Le périmètre de cette planche est de ' + q(2 * (m[0] + m[1]), 'cm') + '. Combien mesure le côté marqué «\u00a0?\u00a0»\u00a0?', 'cm', m[1], 'la moitié du tour, c’est ' + (m[0] + m[1]) + ', et ' + (m[0] + m[1]) + ' − ' + m[0] + ' = ' + m[1], 'Une longueur et une largeur font la moitié du tour.', fig('rect', { a: m[0], b: m[1], u: 'cm', cache: 'b' })),
      pb('Quel est le périmètre de cette pièce de bois\u00a0? Deux côtés ne sont pas écrits\u00a0: trouve-les.', 'cm', 2 * (e.L + e.H), e.L + ' + ' + e.H + ' + ' + (e.L - e.c) + ' + ' + e.d + ' + ' + e.c + ' + ' + (e.H - e.d) + ' = ' + 2 * (e.L + e.H), 'En haut, il manque ' + e.L + ' − ' + e.c + '. À droite, il manque ' + e.H + ' − ' + e.d + '.', fig('equerre', { L: e.L, H: e.H, c: e.c, d: e.d, u: 'cm' })),
      pb('Bricole pose une barrière autour de ce jardin. Il laisse un passage de 2' + NB + 'm pour le portail. Combien de mètres de barrière faut-il\u00a0?', 'm', 2 * (j[0] + j[1]) - 2, 'le tour mesure ' + 2 * (j[0] + j[1]) + ', et ' + 2 * (j[0] + j[1]) + ' − 2 = ' + (2 * (j[0] + j[1]) - 2), 'Calcule le tour complet, puis enlève le passage.', fig('rect', { a: j[0], b: j[1], u: 'm', herbe: true }))
    ];
  };
  GEN[7].surface = function (r) {
    var a = deuxCotes(r, 5, 9, 3, 7), k = ent(r, 5, 12), m = deuxCotes(r, 6, 12, 3, 9), e = equerre(r), s = deuxCotes(r, 3, 6, 2, 4);
    return [
      pb('Quelle est l’aire de ce panneau\u00a0? Chaque carreau mesure 1' + NB + 'm².', 'm²', a[0] * a[1], a[0] + ' × ' + a[1] + ' = ' + a[0] * a[1], 'Compte les carreaux d’une rangée, puis le nombre de rangées, et multiplie.', fig('rect', { a: a[0], b: a[1], u: 'm', carreaux: true })),
      pb('Ce panneau est un carré. Quelle est son aire\u00a0?', 'm²', k * k, k + ' × ' + k + ' = ' + k * k, 'L’aire, c’est la surface\u00a0: multiplie le côté par lui-même.', fig('rect', { a: k, b: k, carre: true, u: 'm' })),
      pb('L’aire de ce panneau est de ' + q(m[0] * m[1], 'm²') + '. Combien mesure le côté marqué «\u00a0?\u00a0»\u00a0?', 'm', m[1], m[0] + ' × ' + m[1] + ' = ' + m[0] * m[1], 'Par combien faut-il multiplier ' + m[0] + ' pour trouver ' + m[0] * m[1] + '\u00a0?', fig('rect', { a: m[0], b: m[1], u: 'm', cache: 'b' })),
      pb('Quelle est l’aire de ce plancher\u00a0?', 'm²', e.L * e.H - e.c * e.d, e.L + ' × ' + e.H + ' = ' + e.L * e.H + ', le coin mesure ' + e.c + ' × ' + e.d + ' = ' + e.c * e.d + ', et ' + e.L * e.H + ' − ' + e.c * e.d + ' = ' + (e.L * e.H - e.c * e.d), 'Imagine le grand rectangle complet, puis enlève le coin qui manque.', fig('equerre', { L: e.L, H: e.H, c: e.c, d: e.d, u: 'm' })),
      pb('Bricole couvre ce sol avec des dalles carrées de 50' + NB + 'cm de côté. Combien de dalles faut-il\u00a0?', 'dalles', 4 * s[0] * s[1], 2 * s[0] + ' × ' + 2 * s[1] + ' = ' + 4 * s[0] * s[1], 'Dans 1' + NB + 'm, on met 2 dalles. Combien le long de chaque côté\u00a0?', fig('rect', { a: s[0], b: s[1], u: 'm' }))
    ];
  };
  GEN[7].doses = function (r) {
    var p = ent(r, 5, 9), l = ent(r, 3, 8), n = ent(r, 2, 4), g = ent(r, 3, 9) * 50, n2 = ent(r, 5, 8), a = ent(r, 2, 4), d = pris(r, [8, 12, 15]), t = ent(r, 5, 9), eau = ent(r, 3, 5), tot = pris(r, [2, 3, 7, 8]), k1 = pris(r, [4, 6]), k2 = pris(r, [10, 14]), k = ent(r, 2, 7);
    if (n2 === n) n2++;
    return [
      pb('Avec 1' + NB + 'L de peinture, Bricole couvre ' + q(p, 'm²') + '. Combien de litres faut-il pour ' + q(p * l, 'm²') + '\u00a0?', 'L', l, l + ' × ' + p + ' = ' + p * l, 'Cherche combien de fois ' + p + ' il y a dans ' + p * l + '.', 'peinture'),
      pb(n + ' boîtes de vis pèsent ' + q(n * g, 'g') + '. Combien pèsent ' + n2 + ' boîtes\u00a0?', 'g', n2 * g, 'une boîte pèse ' + g + ', et ' + n2 + ' × ' + g + ' = ' + nombre(n2 * g), 'Cherche d’abord combien pèse une seule boîte.', 'vis'),
      pb('Le robinet donne ' + q(d, 'L') + ' par minute. Combien de minutes faut-il pour remplir une cuve de ' + q(d * t, 'L') + '\u00a0?', 'min', t, t + ' × ' + d + ' = ' + d * t, 'Cherche combien de fois ' + d + ' il y a dans ' + d * t + '.', 'seau'),
      pb('Pour la colle, il faut 1 dose de poudre et ' + eau + ' doses d’eau. Bricole veut ' + q((eau + 1) * tot * (M.EN ? 100 : 1), M.EN ? 'ml' : 'dL') + ' de colle en tout. Combien de ' + (M.EN ? 'millilitres' : 'décilitres') + ' de poudre met-il\u00a0?', M.EN ? 'ml' : 'dL', tot * (M.EN ? 100 : 1), 'un mélange fait ' + (eau + 1) + ' doses, et ' + (eau + 1) + ' × ' + tot * (M.EN ? 100 : 1) + ' = ' + nombre((eau + 1) * tot * (M.EN ? 100 : 1)), 'Une dose de poudre et ' + eau + ' doses d’eau, cela fait ' + (eau + 1) + ' doses.', 'verre'),
      pb('En ' + q(k1, 'min') + ', la scie coupe ' + k1 / 2 * k + ' planches. Combien en coupe-t-elle en ' + q(k2, 'min') + '\u00a0?', 'planches', k2 / 2 * k, 'en ' + q(2, 'min') + ', elle en coupe ' + k + ', et ' + k2 / 2 + ' × ' + k + ' = ' + k2 / 2 * k, 'Cherche d’abord combien elle en coupe en ' + q(2, 'min') + '.', 'chrono')
    ];
  };
  GEN[7].echelle = function (r) {
    var e = pris(r, [20, 50]), a = ent(r, 3, 8), f = pris(r, [25, 50, 200]), b = ent(r, 3, 8), c = ent(r, 3, 9), v = pris(r, [4, 5, 10]), n = pris(r, [10, 20, 25]), t = ent(r, 4, 12), k = pris(r, [2, 3, 5]), z = ent(r, 5, 12);
    return [
      pb('Sur ce plan, 1' + NB + 'cm représente ' + q(e, 'cm') + '. Une barrière mesure ' + q(a, 'cm') + ' sur le plan. Combien de centimètres mesure-t-elle en vrai\u00a0?', 'cm', a * e, a + ' × ' + e + ' = ' + a * e, 'Chaque centimètre du plan vaut ' + q(e, 'cm') + ' en vrai.', 'atelier'),
      pb('Sur ce plan, 1' + NB + 'cm représente ' + q(f, 'cm') + '. Un mur mesure ' + q(b * f, 'cm') + ' en vrai. Combien de centimètres mesure-t-il sur le plan\u00a0?', 'cm', b, b + ' × ' + f + ' = ' + nombre(b * f), 'Cherche combien de fois ' + f + ' il y a dans ' + nombre(b * f) + '.', 'atelier'),
      pb('Une allée de ' + q(c * v, 'm') + ' est dessinée par un trait de ' + q(c, 'cm') + '. Combien de mètres représente 1' + NB + 'cm du plan\u00a0?', 'm', v, c + ' × ' + v + ' = ' + c * v, 'Partage ' + c * v + ' en ' + c + ' parts égales.', 'atelier'),
      pb('Ce plan est à l’échelle 1/' + n + '\u00a0: tout est ' + n + ' fois plus grand en vrai. Une étagère mesure ' + q(t, 'cm') + ' sur le plan. Combien de centimètres mesure-t-elle en vrai\u00a0?', 'cm', t * n, t + ' × ' + n + ' = ' + t * n, 'Multiplie la longueur du plan par ' + n + '.', 'atelier'),
      pb('Sur la carte, ' + q(k, 'cm') + ' représentent ' + q(1, 'km') + '. L’atelier et la forêt sont à ' + q(k * z, 'cm') + ' l’un de l’autre sur la carte. Combien de kilomètres les séparent\u00a0?', 'km', z, z + ' × ' + k + ' = ' + k * z, 'Cherche combien de fois ' + k + ' il y a dans ' + k * z + '.', 'atelier')
    ];
  };
  GEN[7].volume = function (r) {
    function boite(a, b, c) { return [ent(r, 3, a), ent(r, 2, b), ent(r, 2, c)]; }
    var a = boite(4, 3, 3), b = boite(5, 4, 4), h, c = [ent(r, 3, 5), ent(r, 2, 4), ent(r, 3, 5)], x = pris(r, [[40, 20], [50, 20], [50, 30], [40, 30], [60, 50]]), y = pris(r, [20, 30, 40]), f = ent(r, 3, 6), g = ent(r, 2, 4), k = ent(r, 3, 8);
    while (String(b) === String(a)) b = boite(5, 4, 4);
    h = ent(r, 1, c[2] - 1);
    function v(t) { return t[0] * t[1] * t[2]; }
    function trois(t) { return t[0] + ' × ' + t[1] + ' × ' + t[2] + ' = ' + v(t); }
    return [
      pb('Combien de petits cubes y a-t-il dans ce bloc plein\u00a0?', 'cubes', v(a), trois(a), 'Compte les cubes d’un étage, puis multiplie par le nombre d’étages.', fig('cubes', { l: a[0], p: a[1], h: a[2] })),
      pb('Combien de petits cubes y a-t-il dans ce bloc plein\u00a0?', 'cubes', v(b), trois(b), 'Compte les cubes d’un étage, puis multiplie par le nombre d’étages.', fig('cubes', { l: b[0], p: b[1], h: b[2] })),
      pb('Cette caisse a une longueur de ' + c[0] + ' cubes, une largeur de ' + c[1] + ' cubes et une hauteur de ' + c[2] + ' cubes. Bricole a déjà rangé ' + h + (h > 1 ? ' étages pleins' : ' étage plein') + '. Combien de cubes manque-t-il\u00a0?', 'cubes', c[0] * c[1] * (c[2] - h), 'un étage a ' + c[0] + ' × ' + c[1] + ' = ' + c[0] * c[1] + ', et ' + (c[2] - h) + ' × ' + c[0] * c[1] + ' = ' + c[0] * c[1] * (c[2] - h), 'Combien de cubes dans un étage\u00a0? Combien d’étages restent vides\u00a0?', fig('cubes', { l: c[0], p: c[1], h: h, vide: c[2] })),
      pb('Une cuve mesure ' + q(x[0], 'cm') + ' de long, ' + q(x[1], 'cm') + ' de large et ' + q(y, 'cm') + ' de haut. Combien de litres contient-elle\u00a0? Un cube de 10' + NB + 'cm de côté contient 1' + NB + 'L.', 'L', x[0] * x[1] * y / 1000, x[0] / 10 + ' × ' + x[1] / 10 + ' × ' + y / 10 + ' = ' + x[0] * x[1] * y / 1000, 'Compte en cubes de 10' + NB + 'cm\u00a0: ' + x[0] / 10 + ' en longueur, ' + x[1] / 10 + ' en largeur et ' + y / 10 + ' en hauteur.', 'seau'),
      pb('Un bloc contient ' + f * g * k + ' cubes. Il a ' + f + ' cubes en longueur et ' + g + ' cubes en largeur. Combien d’étages a-t-il\u00a0?', 'étages', k, 'un étage a ' + f + ' × ' + g + ' = ' + f * g + ', et ' + k + ' × ' + f * g + ' = ' + f * g * k, 'Cherche d’abord combien de cubes il y a dans un étage.', fig('cubes', { l: f, p: g, h: 1 }))
    ];
  };
  GEN[7].angles = function (r) {
    var a = 10 * ent(r, 2, 8), b = 10 * ent(r, 10, 16), c = 10 * ent(r, 3, 15) + 5, d = 5 * ent(r, 4, 14), e = 10 * ent(r, 3, 8), f = 10 * ent(r, 3, 9);
    if (e === f) f += 10; if (e + f === 90) f += 10;
    function lit(x, t) { return pb(t, '°', x, 'le trait rouge passe sur ' + x, 'Pars du zéro, à droite, et suis les nombres jusqu’au trait rouge.' + (x % 10 ? ' Un petit trait vaut 5 degrés.' : ''), fig('rapporteur', { a: x }, 'Lis l’angle sur le rapporteur, puis écris ta réponse.')); }
    return [lit(a, 'Combien de degrés mesure cet angle\u00a0? Lis le nombre sous le trait rouge.'), lit(b, 'Cet angle est plus ouvert qu’un angle droit. Combien de degrés mesure-t-il\u00a0?'), lit(c, 'Le trait rouge passe entre deux nombres. Combien de degrés mesure cet angle\u00a0?'),
      pb('Un angle droit mesure 90 degrés. Bricole le coupe en deux morceaux. Combien de degrés mesure l’angle marqué «\u00a0?\u00a0»\u00a0?', '°', 90 - d, '90 − ' + d + ' = ' + (90 - d), 'Les deux morceaux ensemble font 90 degrés.', fig('coin', { a: d })),
      pb('Dans un triangle, les trois angles font ensemble 180 degrés. Combien de degrés mesure l’angle marqué «\u00a0?\u00a0»\u00a0?', '°', 180 - e - f, e + ' + ' + f + ' = ' + (e + f) + ', et 180 − ' + (e + f) + ' = ' + (180 - e - f), 'Ajoute les deux angles écrits, puis complète jusqu’à 180.', fig('triangle', { a: e, b: f }))];
  };
  GEN[7].chantier = function (r) {
    var m = [ent(r, 5, 9), pris(r, [2, 4])], c = pris(r, [2, 5]), t = pris(r, [40, 60, 80]), h = ent(r, 1, 3), n = ent(r, 12, 40), k = pris(r, [15, 25, 35]), camion = 1000, p = ent(r, 3, 6), l = pris(r, [120, 150, 180]), reste, dal = [ent(r, 3, 6), ent(r, 2, 5)], prix = ent(r, 6, 15), v = pris(r, [200, 250]), nb = ent(r, 3, 6);
    m[0] = c === 5 ? pris(r, [5, 10]) : m[0]; n = Math.min(n, Math.floor(900 / k)); reste = 1000 - nb * v; if (reste <= 0) { nb = 3; reste = 1000 - nb * v; }
    return [
      pb('Bricole peint un mur de ' + q(m[0], 'm') + ' sur ' + q(m[1], 'm') + ', en ' + 2 + ' couches. Avec 1' + NB + 'L, il couvre ' + q(c, 'm²') + '. Combien de litres lui faut-il\u00a0?', 'L', 2 * m[0] * m[1] / c, 'une couche fait ' + m[0] + ' × ' + m[1] + ' = ' + m[0] * m[1] + ', deux couches ' + 2 * m[0] * m[1] + ', et ' + 2 * m[0] * m[1] + ' ÷ ' + c + ' = ' + 2 * m[0] * m[1] / c, 'Cherche l’aire du mur, double-la pour les deux couches, puis partage.', 'peinture'),
      pb('Le camion roule à ' + q(t, 'km') + ' par heure. Combien de kilomètres fait-il en ' + q(h, 'h') + NB + q(30, 'min') + '\u00a0?', 'km', t * h + t / 2, 'en ' + q(h, 'h') + ', ' + t * h + ', en une demi-heure, ' + t / 2 + ', et ' + t * h + ' + ' + t / 2 + ' = ' + (t * h + t / 2), 'Une demi-heure, c’est la moitié du chemin d’une heure.', 'chrono'),
      pb('Le camion porte au maximum 1' + NB + 't. Bricole y a mis ' + n + ' sacs de ' + q(k, 'kg') + '. Combien de kilogrammes peut-il encore charger\u00a0?', 'kg', 1000 - n * k, n + ' × ' + k + ' = ' + n * k + ', et ' + nombre(1000) + ' − ' + n * k + ' = ' + (1000 - n * k), '1' + NB + 't = ' + q(1000, 'kg') + '. Calcule la masse des sacs, puis enlève-la.', 'sac'),
      pb('Un terrain rectangulaire mesure ' + q(dal[0] * 10, 'm') + ' sur ' + q(dal[1] * 10, 'm') + '. Bricole plante un piquet tous les ' + q(p > 4 ? 10 : 5, 'm') + ' sur tout le tour. Combien de piquets lui faut-il\u00a0?', 'piquets', 20 * (dal[0] + dal[1]) / (p > 4 ? 10 : 5), 'le tour mesure ' + 20 * (dal[0] + dal[1]) + ', et ' + 20 * (dal[0] + dal[1]) + ' ÷ ' + (p > 4 ? 10 : 5) + ' = ' + 20 * (dal[0] + dal[1]) / (p > 4 ? 10 : 5), 'Calcule d’abord la longueur du tour. Puis partage-la.', 'marteau'),
      pb('Dans un bidon de 1' + NB + 'm de haut, l’huile monte de ' + q(10, 'cm') + ' quand on verse ' + q(prix, 'L') + '. Le niveau est à ' + q(nb * 10, 'cm') + '. Combien de litres faut-il encore pour le remplir\u00a0?', 'L', (10 - nb) * prix, 'il reste ' + q(100 - nb * 10, 'cm') + ', et ' + (10 - nb) + ' × ' + prix + ' = ' + (10 - nb) * prix, 'Combien de centimètres restent vides\u00a0? Combien de fois ' + q(10, 'cm') + '\u00a0?', 'seau')
    ];
  };

  /* ───────── à trois ans (cran sous 4) : trois défis, deux choix, de petits nombres ───────── */
  var PETIT = {
    tailles: function (r) { return [touche(r, 'crayon', 'h', 2, 'long'), touche(r, 'echelle', 'v', 2, 'grand'), touche(r, 'crayon', 'h', 2, 'court')]; },
    cubes: function (r) { return melange(r, ['crayon', 'vis', 'pinceau']).map(function (o, i) { return { type: 'cubes', objet: o, n: i + 2, max: 5, dit: 'Combien de cubes mesure ' + M.SORTES[o].un + '\u00a0? Pose les cubes, puis touche le bon nombre.' }; }); },
    circuit: function (r) { return GEN[4].circuit(r).slice(0, 3).map(function (d) { var x = d.trou, y = x < 60 ? x + 30 : x - 30; d.planches = melange(r, [x, y]); d.rep = d.planches.indexOf(x); return d; }); },
    bocaux: function (r) { var t = GEN[4].bocaux(r).slice(0, 3); t[1].niveaux = melange(r, [0, 1]); t[1].q = pris(r, ['plein', 'vide']); t[1].rep = t[1].niveaux.indexOf(t[1].q === 'plein' ? 1 : 0); t[1].dit = 'Touche le bocal ' + t[1].q + '.'; return t; },
    durees: function (r) { return GEN[4].durees(r).slice(0, 3); },
    balance: function (r) { return GEN[4].balance(r).slice(0, 3); }
  };

  // what annees.js needs to build the benches of each school year
  M.interne = { alea: alea, ent: ent, pris: pris, melange: melange, somme: somme, champs: champs, pb: pb, fig: fig, sansDizaine: sansDizaine, montre: montre, hm: hm, deuxCotes: deuxCotes, GEN: GEN, PETIT: PETIT, NB: NB };
  M.JUGES = {}; M.SOLUTIONS = {};

  // cran : la difficulté du joueur (Joueurs.difficulte), rien sans joueur
  M.defis = function (age, id, graine, cran) {
    var petit = +age === 4 && cran > 0 && cran < 4, d = (petit && PETIT[id] ? PETIT : GEN[age])[id](alea((graine || 0) + id.length * 977 + age));
    d.forEach(function (x, i) { x.k = i; x.act = id; x.age = age; });
    return d;
  };

  /* ───────── transvasements : les gestes permis ───────── */
  // e : [contenu du pot 0, contenu du pot 1] ; un coup : ['r', i] remplir, ['v', i] vider, ['t', i] verser le pot i dans l'autre
  M.coup = function (d, e, c) {
    var s = e.slice(), i = c[1], j = 1 - i, x;
    if (c[0] === 'r') s[i] = d.pots[i]; else if (c[0] === 'v') s[i] = 0; else { x = Math.min(s[i], d.pots[j] - s[j]); s[i] -= x; s[j] += x; }
    return s;
  };
  M.COUPS = [['r', 0], ['r', 1], ['v', 0], ['v', 1], ['t', 0], ['t', 1]];
  M.chemin = function (d) {                                // le plus court chemin (parcours en largeur)
    var file = [{ e: [0, 0], c: [] }], vus = { '0,0': 1 }, t = 0;
    while (t < file.length) {
      var x = file[t++];
      if (x.e.indexOf(d.cible) >= 0) return x.c;
      M.COUPS.forEach(function (c) { var s = M.coup(d, x.e, c), k = s.join(','); if (!vus[k]) { vus[k] = 1; file.push({ e: s, c: x.c.concat([c]) }); } });
    }
    return null;
  };
  // les masses à poser pour faire g grammes (les plus grosses d'abord ; sinon toutes les combinaisons)
  M.choisirMasses = function (masses, g) {
    var n = masses.length, k, i, s, t;
    for (k = 1; k < (1 << n); k++) { s = 0; t = []; for (i = 0; i < n; i++) if (k & (1 << i)) { s += masses[i]; t.push(i); } if (s === g) return t; }
    return null;
  };

  /* ───────── le juge ───────── */
  function pareil(a, b) { return a.length === b.length && a.every(function (x, i) { return x === b[i]; }); }
  function saisie(d, e) { return pareil(e.rep || [], d.champs.map(function (c) { return c.v; })); }
  M.juge = function (d, e) {
    var ok = false, aide = '', t, s;
    if (M.JUGES[d.type]) return M.JUGES[d.type](d, e);
    switch (d.type) {
      case 'touche': case 'bocaux': case 'vie': case 'sabliers': case 'lourd': case 'circuit': case 'compare':
        ok = e.choix === d.rep;
        if (!ok) {
          if (d.type === 'circuit') aide = d.planches[e.choix] < d.trou ? 'Trop courte\u00a0: elle tombe dans le trou\u00a0! Essaie une planche plus longue.' : 'Trop longue\u00a0: elle ne rentre pas. Essaie une planche plus courte.';
          else if (d.type === 'lourd') aide = 'Regarde la balance\u00a0: le plateau du plus lourd descend, celui du plus léger remonte.';
          else if (d.type === 'compare') aide = 'Mets les deux mesures dans la même unité, en ' + M.unites(d.pareil) + '.' + (d.memo ? ' ' + d.memo + '.' : '');
          else if (d.type === 'sabliers') aide = 'Retourne encore les sabliers, et regarde lequel s’arrête en ' + (d.q === 'long' ? 'dernier.' : 'premier.');
          else if (d.type === 'touche') aide = (d.decale ? 'Attention, elles ne commencent pas au même endroit. ' : '') + 'Regarde ' + M.SORTES[d.sorte].les + ' ' + (d.sens === 'v' ? 'de bas en haut' : 'd’un bout à l’autre') + ', et cherche ' + d.cherche + '.';
          else if (d.type === 'bocaux') aide = { plein: 'Plein\u00a0: l’eau monte jusqu’en haut.', vide: 'Vide\u00a0: il n’y a plus une goutte d’eau.', moitie: 'À moitié plein\u00a0: l’eau s’arrête au milieu.' }[d.q];
          else aide = 'Imagine\u00a0: est-ce fini en un instant, ou faut-il attendre longtemps\u00a0?';
        }
        break;
      case 'ranger':
        t = e.places.map(function (i) { return i < 0 ? -1 : d.objets[i].t; });
        ok = t.indexOf(-1) < 0 && t.every(function (x, i) { return !i || (d.ordre === 'croissant' ? t[i - 1] < x : t[i - 1] > x); });
        if (!ok) aide = d.ordre === 'croissant' ? 'On commence par ' + (M.SORTES[d.sorte].f ? 'la plus petite' : 'le plus petit') + ', et ça grandit comme un escalier qui monte.' : 'On commence par ' + (M.SORTES[d.sorte].f ? 'la plus grande' : 'le plus grand') + ', et ça diminue comme un escalier qui descend.';
        break;
      case 'cubes': ok = e.choix === d.n; if (!ok) aide = 'Pose les cubes bien collés, d’un bout à l’autre, puis compte-les.'; break;
      case 'billes': ok = e.n === d.n; break;
      case 'remplir':
        ok = Math.abs(e.niv - d.cible) <= d.tol + 1e-9;
        if (!ok) aide = e.niv > d.cible ? 'Il y a trop d’eau. Pour en enlever, garde le doigt sur le bouton du milieu.' : 'Il n’y a pas assez d’eau. Garde le doigt sur le robinet.';
        break;
      case 'regle': case 'conv': case 'probleme': case 'metre':
        ok = saisie(d, e);
        if (!ok) {
          if (d.type === 'regle') aide = d.regle.debut ? 'La règle commence à ' + d.regle.debut + '\u00a0: compte les centimètres entre les deux bouts.' : d.champs[0].u === 'mm' ? 'Place le zéro au bout, puis compte\u00a0: 1' + NB + 'cm vaut 10' + NB + 'mm.' : 'Vérifie que le zéro est bien au bout, puis lis le nombre à l’autre bout.';
          else if (d.type === 'conv') aide = d.methode;
          else if (d.type === 'metre') aide = d.champs.length > 1 ? 'Lis le nombre dans la loupe\u00a0: 100' + NB + 'cm font 1' + NB + 'm, le reste ce sont les centimètres.' : 'Amène le ruban au bout, puis lis le nombre sous le trait rouge de la loupe.';
          else aide = d.indice;
        }
        break;
      case 'peser':
        s = somme(e.droite.map(function (i) { return d.masses[i]; }));
        ok = s === d.g && saisie(d, e);
        if (!ok) aide = s !== d.g ? 'La balance n’est pas encore en équilibre.' : d.g >= 1000 ? 'Additionne les masses du plateau. Souviens-toi\u00a0: 1' + NB + 'kg = ' + q(1000, 'g') + '.' : 'Additionne toutes les masses posées sur le plateau.';
        break;
      case 'doser':
        s = somme(e.droite.map(function (i) { return d.masses[i]; }));
        ok = s === d.g && e.g === d.g;
        if (!ok) aide = s !== d.g ? (d.plan ? 'Les masses du plateau doivent faire la quantité écrite sur le plan. Vérifie-les.' : 'Les masses du plateau doivent faire ' + q(d.g, 'g') + '. Vérifie-les.') : e.g < d.g ? 'Pas assez de clous\u00a0: ajoutes-en.' : 'Trop de clous\u00a0: retires-en.';
        break;
      case 'tracer': case 'couper':
        ok = e.mm === d.mm;
        if (!ok) aide = (d.but ? 'Il faut ' + d.but + '. ' : 'Relis la longueur sur le plan. ') + (e.mm > d.mm ? 'C’est trop long' : 'C’est trop court') + '\u00a0: vérifie que le zéro est bien au départ.';
        break;
      case 'verser':
        ok = Math.abs(e.niv - d.cible) <= d.pas / 8 + 1e-9;
        if (!ok) aide = (d.plan ? 'Relis la quantité sur le plan. ' : 'Il faut ' + q(d.cible, d.u) + '. ') + (e.niv > d.cible ? 'Il y en a trop\u00a0: ouvre la bonde pour en enlever un peu.' : 'Il n’y en a pas assez\u00a0: ouvre encore le robinet.');
        break;
      case 'transvaser': ok = e.pots.indexOf(d.cible) >= 0; break;
      case 'outil':
        ok = e.instrument === d.instrument && (e.unite == null || e.unite === d.unite) && e.unite != null;
        if (e.instrument !== d.instrument) aide = M.SERT[e.instrument] === M.SERT[d.instrument] ? (d.instrument === 'ruban' ? 'La règle mesure bien une longueur, mais elle est trop petite pour cela. Cherche plus long.' : 'Le mètre ruban mesure bien une longueur, mais il est fait pour les grandes choses. Cherche plus petit.') : (e.instrument ? M.INSTRUMENTS[e.instrument].charAt(0).toUpperCase() + M.INSTRUMENTS[e.instrument].slice(1) + ' mesure ' + M.SERT[e.instrument] + '. ' : '') + 'Toi, tu cherches ' + d.quoi + '.';
        else if (e.unite != null && e.unite !== d.unite) aide = M.MESURE[e.unite] !== M.MESURE[d.unite] ? leLa(e.unite) + ' sert à mesurer ' + M.MESURE[e.unite] + '. Toi, tu cherches ' + d.quoi + '.' : leLa(e.unite) + ', c’est ' + (M.ORDRE.indexOf(e.unite) > M.ORDRE.indexOf(d.unite) ? 'beaucoup trop grand' : 'bien trop petit') + ' pour cela.';
        break;
      case 'montage': ok = !!e.fait; break;
    }
    return { ok: ok, aide: aide };
  };

  // un état gagnant, construit seulement avec ce que le défi fournit
  M.resoudre = function (d) {
    var t, c, e;
    if (M.SOLUTIONS[d.type]) return M.SOLUTIONS[d.type](d);
    switch (d.type) {
      case 'touche': case 'bocaux': case 'vie': case 'sabliers': case 'lourd': case 'circuit': case 'compare': return { choix: d.rep };
      case 'ranger':
        t = d.objets.map(function (o, i) { return i; }).sort(function (a, b) { return (d.objets[a].t - d.objets[b].t) * (d.ordre === 'croissant' ? 1 : -1); });
        return { places: t };
      case 'cubes': return { choix: d.n, poses: d.n };
      case 'billes': return d.n <= d.max ? { n: d.n } : null;
      case 'remplir': return { niv: d.cible };
      case 'regle': case 'conv': case 'probleme': case 'metre': return { rep: d.champs.map(function (x) { return x.v; }) };
      case 'peser': t = M.choisirMasses(d.masses, d.g); return t && { droite: t, rep: d.champs.map(function (x) { return x.v; }) };
      case 'doser': t = M.choisirMasses(d.masses, d.g); return t && d.g % d.pas === 0 && d.g <= d.max ? { droite: t, g: d.g } : null;
      case 'tracer': case 'couper': return d.mm <= d.regle.cm * 10 ? { mm: d.mm } : null;
      case 'verser': return d.cible <= d.cap ? { niv: d.cible } : null;
      case 'transvaser':
        c = M.chemin(d); if (!c) return null;
        e = [0, 0]; c.forEach(function (x) { e = M.coup(d, e, x); });
        return { pots: e, coups: c };
      case 'outil': return { instrument: d.instrument, unite: d.unite };
      case 'montage': return { fait: true };
    }
    return null;
  };

  racine.Mesures = M;
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})(typeof window !== 'undefined' ? window : globalThis);
