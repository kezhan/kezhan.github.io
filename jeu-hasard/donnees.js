// La fête foraine du hasard : les activités, les défis et les règles. Aucun dessin ici, aucun écran :
// ce fichier se charge aussi dans node (verifier.js), qui rejoue tous les défis et vérifie chaque solution.
//   Hasard.ACT[age]               les activités, dans l'ordre
//   Hasard.defis(age, id, graine) cinq défis, toujours les mêmes pour une même graine
//   Hasard.init(d)                l'état de départ d'un défi
//   Hasard.juge(d, S)             { ok, aide, mot } : l'état S répond-il au défi d ?
//   Hasard.resoudre(d)            un état gagnant ; Hasard.faux(d) : des états voisins qui doivent être refusés
//   Hasard.tirer(exp, hasard)     un tirage d'une expérience (sac, roue, dés) ; Hasard.bilan(d, C) : la phrase qui compare
// Règle d'or : une question de hasard se corrige sur le raisonnement (ce qu'il y a dans le sac, sur la roue),
// jamais sur le résultat d'un tirage. Les expériences viennent après, pour voir, et ne donnent ni tort ni raison.
(function (racine) {
  'use strict';

  /* ───────── hasard rejouable (pour fabriquer les défis) ───────── */
  function alea(g) {
    var a = ((g >>> 0) + 0x9e3779b9) | 0;
    return function () { a = (a + 0x6D2B79F5) | 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  }
  function pris(r, t) { return t[Math.floor(r() * t.length)]; }
  function entre(r, a, b) { return a + Math.floor(r() * (b - a + 1)); }
  function melange(r, t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(r() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function cap(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function compte(t, v) { var k = 0; for (var i = 0; i < t.length; i++) if (t[i] === v) k++; return k; }
  function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }
  function zeros(k, v) { var t = []; for (var i = 0; i < k; i++) t.push(v === undefined ? 0 : v); return t; }
  function distincts(t) { var vus = {}, s = []; t.forEach(function (x) { if (!vus[x]) { vus[x] = 1; s.push(x); } }); return s; }
  function plusGrand(t) { var m = Math.max.apply(null, t); return compte(t, m) === 1 ? t.indexOf(m) : -1; }
  function plusPetit(t) { var m = Math.min.apply(null, t); return compte(t, m) === 1 ? t.indexOf(m) : -1; }
  function s(k) { return k > 1 ? 's' : ''; }

  /* ───────── les mots ───────── */
  var NOMBRES = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze', 'douze'];
  var COUL = {
    rouge: { m: 'rouge', f: 'rouge', le: 'le rouge' }, bleu: { m: 'bleu', f: 'bleue', le: 'le bleu' }, jaune: { m: 'jaune', f: 'jaune', le: 'le jaune' },
    vert: { m: 'vert', f: 'verte', le: 'le vert' }, violet: { m: 'violet', f: 'violette', le: 'le violet' }
  };
  var LOTS = {
    balle: { un: 'une balle', des: 'balles', de: 'de balles' }, cube: { un: 'un cube', des: 'cubes', de: 'de cubes' },
    etoile: { un: 'une étoile', des: 'étoiles', de: 'd’étoiles' }, coeur: { un: 'un cœur', des: 'cœurs', de: 'de cœurs' }
  };
  var OBJETS = {
    ballon: { des: 'ballons', de: 'de ballons' }, pomme: { des: 'pommes d’amour', de: 'de pommes d’amour' },
    sucette: { des: 'sucettes', de: 'de sucettes' }, peluche: { des: 'peluches', de: 'de peluches' }
  };
  var CATS = {
    carrousel: { nom: 'le carrousel', court: 'Carrousel' }, granderoue: { nom: 'la grande roue', court: 'Grande roue' },
    autos: { nom: 'les autos tamponneuses', court: 'Autos' }, train: { nom: 'le petit train', court: 'Petit train' },
    barbe: { nom: 'la barbe à papa', court: 'Barbe à papa' }, pomme: { nom: 'la pomme d’amour', court: 'Pomme d’amour' },
    glace: { nom: 'la glace', court: 'Glace' }, crepe: { nom: 'la crêpe', court: 'Crêpe' },
    peluche: { nom: 'la peluche', court: 'Peluche' }, ballon: { nom: 'le ballon', court: 'Ballon' },
    sucette: { nom: 'la sucette', court: 'Sucette' }, canard: { nom: 'le canard', court: 'Canard' }
  };
  var THEMES = [
    { q: 'Quel manège préfères-tu ?', titre: 'Le manège préféré', cats: ['carrousel', 'granderoue', 'autos', 'train'] },
    { q: 'Quelle gourmandise préfères-tu ?', titre: 'La gourmandise préférée', cats: ['barbe', 'pomme', 'glace', 'crepe'] },
    { q: 'Quel lot voudrais-tu gagner ?', titre: 'Le lot préféré', cats: ['peluche', 'ballon', 'sucette', 'canard'] }
  ];
  var ENFANTS = { lila: { nom: 'Lila', f: 1 }, tom: { nom: 'Tom', f: 0 }, nour: { nom: 'Nour', f: 1 }, sacha: { nom: 'Sacha', f: 0 } };
  var ITEMS = {
    cornet: 'un cornet', pot: 'un pot', fraise: 'fraise', vanille: 'vanille', chocolat: 'chocolat', pistache: 'pistache', citron: 'citron',
    hautdeforme: 'le haut-de-forme', pointu: 'le chapeau pointu', melon: 'le chapeau melon',
    'noeud-rouge': 'le nœud rouge', 'noeud-bleu': 'le nœud bleu', 'noeud-jaune': 'le nœud jaune'
  };
  var MOTS4 = { certain: 'certain', probable: 'probable', peu: 'peu probable', impossible: 'impossible' };

  // *mot* : un mot important, en gras à l'écran. Les espaces avant ? ! : ; deviennent insécables.
  function html(t) {
    return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/\*([^*]+)\*/g, '<b>$1</b>');
  }
  function voix(t) { return String(t).replace(/\*/g, '').replace(/−/g, ' moins ').replace(/(\d) ×/g, '$1 fois').replace(/(\d) ÷/g, '$1 divisé par').replace(/(\d+)\/(\d+)/g, '$1 sur $2').replace(/ \+ /g, ' plus ').replace(/ = /g, ' égale ').replace(/\u00a0/g, ' ').replace(/(^|[^\d,])1 (?=(part|boule|face|façon|fois|victoire|voix)(?![a-zà-ÿ]))/g, '$1une '); }

  /* ───────── le raisonnement : ce que contient un sac, une roue ───────── */
  function classe3(t, c) { var k = compte(t, c); return k === t.length ? 'sur' : k === 0 ? 'impossible' : 'peutetre'; }
  function classe4(t, c) { var k = compte(t, c), n = t.length; return !n ? 'vide' : k === n ? 'certain' : k === 0 ? 'impossible' : 2 * k > n ? 'probable' : 2 * k < n ? 'peu' : 'moitie'; }
  function compare(a, ta, b, tb) { var x = a * tb - b * ta; return x > 0 ? 'A' : x < 0 ? 'B' : 'pareil'; }   // a sur ta contre b sur tb, sans arrondi
  function facons(sm) { var k = 0; for (var a = 1; a <= 6; a++) for (var b = 1; b <= 6; b++) if (a + b === sm) k++; return k; }

  /* ───────── de petits outils pour fabriquer les défis ───────── */
  function nombres(r, bon, pieges, k) {
    var vus = {}, t = [bon], e = 1; vus[bon] = 1; k = k || 4;
    (pieges || []).forEach(function (v) { if (t.length < k && v >= 0 && !vus[v] && v === Math.floor(v)) { vus[v] = 1; t.push(v); } });
    function plus(v) { if (t.length < k && v >= 0 && !vus[v]) { vus[v] = 1; t.push(v); } }
    while (t.length < k) { plus(bon + e); plus(bon - e); e++; }
    t.sort(function (a, b) { return a - b; });
    return { options: t.map(function (v) { return { t: String(v), v: v }; }), bon: t.indexOf(bon) };
  }
  function differents(r, k, min, max, pas) {              // k nombres tous différents entre min et max
    var t = [], v; for (v = min; v <= max; v += pas || 1) t.push(v);
    return melange(r, t).slice(0, k);
  }
  function qcm(o) { o.type = 'qcm'; return o; }
  function urne(issues, noms, lots) { return { mode: 'urne', issues: issues, cats: noms, lots: lots }; }
  function catsCouleurs(t) { return distincts(t).map(function (c) { return { cle: c, nom: COUL[c].m, coul: c }; }); }

  /* ═════════ 4 ans ═════════ */

  // ── trier les lots : par couleur, par forme, par taille ──
  function gTri(r, niv) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), fs = melange(r, ['balle', 'cube', 'etoile', 'coeur']);
    var crit = ['couleur', 'couleur', 'forme', 'taille', 'forme'][niv], nb = [6, 7, 7, 8, 9][niv], k = [2, 3, 2, 2, 3][niv], i, objets = [], ordre = [];
    var boites = crit === 'couleur' ? cs.slice(0, k) : crit === 'forme' ? fs.slice(0, k) : ['grand', 'petit'];
    for (i = 0; i < nb; i++) ordre.push(i % k);
    ordre = melange(r, ordre);
    for (i = 0; i < nb; i++) {
      var o = { f: fs[0], c: cs[0], t: 'moyen' };
      if (crit === 'couleur') { o.c = boites[ordre[i]]; if (niv > 0) o.f = pris(r, fs.slice(0, 3)); }
      else if (crit === 'forme') { o.f = boites[ordre[i]]; o.c = pris(r, cs); if (niv === 4) o.t = pris(r, ['grand', 'petit']); }
      else { o.t = boites[ordre[i]]; o.c = pris(r, cs.slice(0, 3)); }
      objets.push(o);
    }
    return { type: 'tri', critere: crit, boites: boites, objets: objets,
      dit: crit === 'couleur' ? 'Range les lots par *couleur* : glisse chaque lot dans la boîte de sa couleur.' :
        crit === 'forme' ? 'Range les lots par *forme* : glisse chaque lot dans la boîte qui lui ressemble.' :
        'Range les lots par *taille* : les grands d’un côté, les petits de l’autre.' };
  }
  function boiteDe(d, i) { var o = d.objets[i]; return d.boites.indexOf(d.critere === 'couleur' ? o.c : d.critere === 'forme' ? o.f : o.t); }
  function aideTri(d, i) {
    var o = d.objets[i];
    return d.critere === 'couleur' ? 'Ce lot est ' + COUL[o.c].m + ' : cherche la boîte ' + COUL[o.c].f + '.' :
      d.critere === 'forme' ? 'C’est ' + LOTS[o.f].un + ' : cherche la boîte des ' + LOTS[o.f].des + '.' :
      'Ce lot est ' + o.t + ' : il va avec les ' + o.t + 's.';
  }

  // ── le plus, le moins, autant ──
  function gGroupes(r, niv) {
    var objet = pris(r, ['ballon', 'pomme', 'sucette', 'peluche']), O = OBJETS[objet], q = ['plus', 'moins', 'plus', 'autant', 'moins'][niv], g, modele = null, bon, m;
    if (niv === 0) g = melange(r, [entre(r, 1, 3), entre(r, 5, 7)]);
    else if (niv === 1) g = melange(r, [entre(r, 2, 3), entre(r, 5, 7)]);
    else if (niv === 2) g = melange(r, [entre(r, 1, 2), entre(r, 4, 5), entre(r, 7, 8)]);
    else if (niv === 3) { m = entre(r, 3, 5); modele = m; g = melange(r, [m, m - entre(r, 1, 2), m + entre(r, 1, 2)]); }
    else { m = entre(r, 3, 5); g = melange(r, [m, m + 1, m + 2]); }
    bon = q === 'plus' ? plusGrand(g) : q === 'moins' ? plusPetit(g) : g.indexOf(modele);
    return qcm({ scene: { sorte: 'groupes', objet: objet, groupes: g, modele: modele, serre: g.map(function () { return r() < 0.5; }) },
      options: g.map(function (v, i) { return { t: 'Le plateau ' + (i + 1) + ' : ' + v + ' ' + O.des, v: v, z: 1 }; }), bon: bon, raison: { kind: q, modele: modele },
      dit: q === 'plus' ? 'Où y a-t-il *le plus* ' + O.de + ' ? Touche le bon plateau.' : q === 'moins' ? 'Où y a-t-il *le moins* ' + O.de + ' ? Touche le bon plateau.' :
        'Regarde les ' + O.des + ' de Pompon. Quel plateau en a *autant* ? Ni plus, ni moins.',
      mot: q === 'autant' ? cap(NOMBRES[modele]) + ' ici, ' + NOMBRES[modele] + ' pour Pompon : c’est autant !' : cap(NOMBRES[g[bon]]) + ' ' + O.des + ' : c’est le ' + q + ' !',
      aide: 'Compte les ' + O.des + ' de chaque plateau, un par un.' + (q === 'autant' ? '' : ' Où y en a-t-il le ' + q + ' ?') });
  }

  // ── la pêche aux canards : pêcher, puis compter ce qu'on a pêché ──
  function gPeche(r, niv) {
    var cs = melange(r, ['jaune', 'rouge', 'bleu', 'vert']), t = [], cible = null, k, a, b, c;
    if (niv === 0) t = zeros(3, cs[0]);
    else if (niv === 1) { k = entre(r, 4, 5); t = zeros(k, cs[0]); t[0] = cs[1]; }
    else if (niv === 2) { a = entre(r, 2, 3); t = zeros(a, cs[0]).concat(zeros(5 - a, cs[1])); cible = cs[0]; }
    else if (niv === 3) { a = entre(r, 3, 4); t = zeros(a, cs[0]).concat(zeros(6 - a, cs[1])); cible = cs[0]; }
    else { a = entre(r, 4, 5); b = entre(r, 1, 6 - a); c = 7 - a - b; t = zeros(a, cs[0]).concat(zeros(b, cs[1]), zeros(c, cs[2])); cible = cs[0]; }
    return { type: 'peche', canards: melange(r, t), cible: cible,
      dit: cible ? 'Pêche seulement les canards *' + COUL[cible].m + 's*. Touche-les un par un.' : 'Pêche *tous* les canards ! Touche-les un par un.',
      dit2: 'Combien de canards as-tu pêchés ? Compte-les dans le panier.' };
  }
  function aPecher(d) { var t = []; d.canards.forEach(function (c, i) { if (!d.cible || c === d.cible) t.push(i); }); return t; }

  // ── une tour par sorte : le premier diagramme en barres, avec de vrais objets ──
  function gTours(r, niv) {
    var sortes = melange(r, [{ f: 'balle', c: 'rouge' }, { f: 'etoile', c: 'jaune' }, { f: 'cube', c: 'bleu' }, { f: 'coeur', c: 'vert' }]).slice(0, niv < 2 ? 2 : 3);
    var nb = niv === 0 ? [entre(r, 1, 2), entre(r, 4, 5)] : niv === 1 ? [entre(r, 2, 3), 5] : niv === 2 ? [1, 2, 4] : niv === 3 ? [1, 3, 4] : [2, 3, 4];   // jamais plus de neuf lots à poser
    var q = ['plus', 'moins', 'plus', 'moins', 'plus'][niv], objets = [], bon, L;
    nb = melange(r, nb);
    nb.forEach(function (v, i) { for (var j = 0; j < v; j++) objets.push(i); });
    bon = q === 'plus' ? plusGrand(nb) : plusPetit(nb); L = LOTS[sortes[bon].f];
    return { type: 'tours', sortes: sortes, nb: nb, objets: melange(r, objets), q: q, bon: bon,
      dit: 'Construis une tour pour chaque sorte de lot : glisse chaque lot sur sa tour.',
      dit2: q === 'plus' ? 'Quelle tour est *la plus haute* ? De quoi y a-t-il le plus ? Touche-la.' : 'Quelle tour est *la plus petite* ? De quoi y a-t-il le moins ? Touche-la.',
      mot: 'Il y a le ' + q + ' ' + L.de + ' : ' + NOMBRES[nb[bon]] + ' !',
      aide: q === 'plus' ? 'Cherche la tour qui monte le plus haut.' : 'Cherche la tour qui monte le moins haut.' };
  }
  function aideTours(d, i) { var st = d.sortes[d.objets[i]]; return 'C’est ' + LOTS[st.f].un + ' : pose-' + (/^une/.test(LOTS[st.f].un) ? 'la' : 'le') + ' sur la tour des ' + LOTS[st.f].des + '.'; }

  // ── sûr, impossible, peut-être ──
  var OPT3 = [{ t: 'C’est sûr', v: 'sur', ic: 'oui' }, { t: 'Impossible', v: 'impossible', ic: 'non' }, { t: 'Peut-être', v: 'peutetre', ic: 'peut' }];
  function gEvt3(r, niv) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), c = cs[0], C = COUL[c], b, n, k;
    var verite = ['sur', 'impossible', 'peutetre', pris(r, ['sur', 'impossible']), 'peutetre'][niv];
    if (verite === 'sur') b = zeros(niv > 2 ? 6 : 4, c);
    else if (verite === 'impossible') { n = niv > 2 ? 6 : 4; b = zeros(n, cs[1]); if (niv > 2) { b[0] = cs[2]; b[1] = cs[2]; } }
    else if (niv === 2) { k = entre(r, 2, 3); b = zeros(k, c).concat(zeros(5 - k, cs[1])); }
    else { k = pris(r, [1, 5]); b = zeros(k, c).concat(zeros(6 - k, cs[1])); if (k === 1) b[5] = cs[2]; }
    b = melange(r, b);
    return qcm({ scene: { sorte: 'sac', boules: b }, options: OPT3, bon: ['sur', 'impossible', 'peutetre'].indexOf(verite), raison: { kind: 'evt3', issues: b, c: c },
      dit: 'Sans regarder, peut-on tirer une boule *' + C.f + '* de ce sac ? C’est sûr, c’est impossible, ou peut-être ?',
      mot: verite === 'sur' ? 'Toutes les boules sont ' + C.f + 's : on en tire une à tous les coups !' :
        verite === 'impossible' ? 'Il n’y a aucune boule ' + C.f + ' dans le sac : impossible d’en tirer une !' :
        'Il y a des boules ' + C.f + 's, mais aussi d’autres couleurs. Peut-être : on ne peut pas le savoir à l’avance.',
      aide: verite === 'sur' ? 'Regarde bien toutes les boules du sac. De quelle couleur sont-elles ?' :
        verite === 'impossible' ? 'Cherche une boule ' + C.f + ' dans le sac. Y en a-t-il une ?' :
        'Il y a des boules ' + C.f + 's, et aussi d’autres couleurs. Alors, est-ce sûr ?',
      exp: urne(b, catsCouleurs(b.concat([c])), [1, 5]), invite: 'Essayons ! Touche le sac pour tirer une boule.' });
  }

  // ── la roue de la chance : quelle couleur tombe le plus souvent ? ──
  function gRoue(r, niv) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), p, kind = ['plus', 'plus', 'plus', 'moins', 'jamais'][niv], opts, bonne, C;
    if (niv === 0) p = zeros(3, cs[0]).concat([cs[1]]);
    else if (niv === 1) p = melange(r, zeros(4, cs[0]).concat(zeros(2, cs[1])));
    else if (niv === 2) p = melange(r, zeros(4, cs[0]).concat([cs[1], cs[2]]));
    else if (niv === 3) p = melange(r, r() < 0.5 ? zeros(5, cs[1]).concat([cs[0]]) : zeros(5, cs[1]).concat(zeros(3, cs[0])));
    else p = melange(r, zeros(3, cs[1]).concat(zeros(3, cs[2])));
    opts = melange(r, niv === 4 ? [cs[0], cs[1], cs[2]] : distincts(p));
    bonne = cs[0]; C = COUL[bonne];
    return qcm({ scene: { sorte: 'roue', parts: p }, options: opts.map(function (c) { return { t: cap(COUL[c].le), v: c, coul: c }; }), bon: opts.indexOf(bonne),
      raison: { kind: 'roue-' + kind, issues: p },
      dit: kind === 'plus' ? 'On lance la roue. Sur quelle couleur tombe-t-elle *le plus souvent* ?' : kind === 'moins' ? 'On lance la roue. Sur quelle couleur tombe-t-elle *le moins souvent* ?' :
        'On lance la roue. Sur quelle couleur ne peut-elle *jamais* tomber ?',
      mot: kind === 'plus' ? cap(C.le) + ' prend le plus de place sur la roue : ' + compte(p, bonne) + ' parts sur ' + p.length + '.' :
        kind === 'moins' ? cap(C.le) + ' prend le moins de place : ' + compte(p, bonne) + ' part' + s(compte(p, bonne)) + ' sur ' + p.length + '.' :
        'Il n’y a pas de ' + C.m + ' sur la roue : elle ne peut pas tomber dessus !',
      aide: kind === 'plus' ? 'Regarde quelle couleur prend le plus de place sur la roue.' : kind === 'moins' ? 'Regarde quelle couleur prend le moins de place sur la roue.' :
        'Cherche chaque couleur sur la roue. Laquelle n’y est pas ?',
      exp: urne(p, catsCouleurs(niv === 4 ? p.concat([bonne]) : p), [1, 10]), invite: 'Essayons ! Lance la roue.' });
  }

  // ── la guirlande : deviner la suite ──
  function gSuite(r, niv) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), f = pris(r, ['fanion', 'lampion']), A = f + '-' + cs[0], B = f + '-' + cs[1], Cc = f + '-' + cs[2], D = f + '-' + cs[3], unite, total, trous, motif = [], i, options;
    if (niv === 4) { A = 'lampion-' + cs[0]; B = 'fanion-' + cs[1]; Cc = 'fanion-' + cs[0]; D = 'lampion-' + cs[1]; }
    unite = [[A, B], [A, B], [A, A, B], [A, B, Cc], [A, B, B]][niv];
    total = [7, 8, 9, 8, 9][niv];
    trous = [[6], [6, 7], [7, 8], [6, 7], [3, 8]][niv];
    for (i = 0; i < total; i++) motif.push(unite[i % unite.length]);
    options = melange(r, niv < 3 ? [A, B, Cc] : niv === 3 ? [A, B, Cc] : [A, B, Cc, D]);
    return { type: 'suite', motif: motif, trous: trous, options: options, unite: unite,
      dit: trous.length === 1 ? 'Regarde bien la guirlande. Qu’est-ce qui vient *après* ? Touche-le.' : 'Il manque *deux* morceaux à la guirlande. Touche ce qui va dans le premier trou, puis dans le deuxième.',
      mot: 'La guirlande est complète !' };
  }
  function nomItem(k) { var p = k.split('-'); return p[0] + ' ' + COUL[p[1]].m; }
  function aideSuite(d) { var u = d.unite.map(nomItem); return 'Écoute la guirlande : ' + u.concat(u).join(', ') + '… et ça recommence.'; }

  /* ═════════ 7 ans ═════════ */

  // ── le sondage : interroger, et tracer un bâton par réponse ──
  function gSondage(r, niv) {
    var th = THEMES[(niv + Math.floor(r() * 3)) % 3], k = niv < 2 ? 3 : 4, n = [6, 8, 9, 10, 12][niv], cats = melange(r, th.cats).slice(0, k), nb, rep = [], i, essai = 0, g;
    do { nb = zeros(k, 1); for (i = k; i < n; i++) nb[Math.floor(r() * k)]++; essai++; } while ((plusGrand(nb) < 0 || Math.max.apply(null, nb) > 9) && essai < 200);
    nb.forEach(function (v, c) { for (var j = 0; j < v; j++) rep.push(c); });
    g = plusGrand(nb);
    return { type: 'batons', cats: cats, reponses: melange(r, rep), question: th.q,
      dit: 'Sondage : « ' + th.q + ' » Touche chaque enfant pour connaître sa réponse, et trace *un bâton* par réponse.',
      mot: g >= 0 ? cap(CATS[cats[g]].nom) + ' gagne avec ' + nb[g] + ' voix.' : 'Tout est bien compté.' };
  }

  // ── construire un diagramme en barres ou un pictogramme ──
  function gGraphe(r, style, niv) {
    var th = pris(r, THEMES), k = niv === 0 ? 3 : 4, cats = melange(r, th.cats).slice(0, k), unite = style === 'picto' && niv > 0 ? 2 : 1, nb;
    nb = unite === 2 ? differents(r, k, 2, 12, 2) : differents(r, k, 1, 6);
    return { type: 'graphe', style: style, unite: unite, cats: cats, nb: nb, max: 6, titre: th.titre,
      dit: style === 'barres' ? 'Voici le tableau du sondage. Construis le diagramme : monte chaque *barre* à la bonne hauteur.' :
        unite === 1 ? 'Construis le pictogramme : *un dessin* vaut un enfant.' : 'Attention : ici, *un dessin vaut 2 enfants* ! Construis le pictogramme.',
      mot: style === 'barres' ? 'Chaque barre monte jusqu’à son nombre.' : unite === 2 ? 'Chaque dessin compte pour 2 enfants.' : 'Un dessin pour chaque enfant.' };
  }
  function aideGraphe(d, S) {
    for (var i = 0; i < d.nb.length; i++) if (S.h[i] * d.unite !== d.nb[i]) {
      var C = CATS[d.cats[i]];
      if (d.style === 'barres') return 'Regarde ' + C.nom + ' : ' + d.nb[i] + ' bâton' + s(d.nb[i]) + ', donc la barre monte jusqu’à ' + d.nb[i] + '.';
      if (d.unite === 2 && S.h[i] === d.nb[i]) return 'Un dessin vaut 2 enfants : pour ' + d.nb[i] + ' enfants, il faut moins de dessins.';
      return 'Regarde ' + C.nom + ' : il faut des dessins pour ' + d.nb[i] + ' enfant' + s(d.nb[i]) + (d.unite === 2 ? ', et un dessin en vaut 2.' : '.');
    }
    return '';
  }

  // ── lire un diagramme en barres ou un pictogramme ──
  function gLire(r, style, kind, unite, demi) {
    var th = pris(r, THEMES), cats = melange(r, th.cats), k = 4, nb, i, j, o, bon, dit, mot, aide, v, ordre;
    if (style === 'barres') nb = differents(r, k, 1, 9);
    else if (demi) { do { nb = differents(r, k, 1, 11); } while (nb.every(function (x) { return x % 2 === 0; })); }
    else nb = differents(r, k, 2, 12, unite);
    ordre = nb.map(function (x, q) { return q; }).sort(function (a, b) { return nb[b] - nb[a]; });
    if (kind === 'combien') {
      i = demi ? nb.findIndex(function (x) { return x % 2 === 1; }) : Math.floor(r() * k); v = nb[i];
      o = nombres(r, v, unite === 2 ? [Math.ceil(v / 2), v + 1, v - 1, Math.floor(v / 2)] : [v + 1, v - 1, v + 2]);
      dit = 'Combien d’enfants ont choisi *' + CATS[cats[i]].nom + '* ?';
      mot = unite === 1 ? 'La barre monte jusqu’à ' + v + '.' : v === 1 ? 'Un demi-dessin, c’est 1 enfant.' : v % 2 ? Math.floor(v / 2) + ' dessin' + s(Math.floor(v / 2)) + ' et un demi : ' + (v - 1) + ' + 1 = ' + v + ' enfants.' : (v / 2) + ' dessin' + s(v / 2) + ', et chaque dessin vaut 2 : ' + v + ' enfants.';
      aide = style === 'barres' ? 'Cherche la barre ' + de(CATS[cats[i]].nom) + ', et suis le haut de la barre jusqu’aux nombres, sur le côté.' : 'Cherche la ligne ' + de(CATS[cats[i]].nom) + '. ' + (demi ? 'Un dessin vaut 2 enfants, et un demi-dessin vaut 1 enfant.' : 'N’oublie pas : un dessin vaut 2 enfants.');
    } else if (kind === 'diff') {
      i = ordre[0]; j = ordre[entre(r, 1, 3)]; v = nb[i] - nb[j];
      o = nombres(r, v, [nb[i], nb[j], v + 1, v - 1]);
      dit = 'Combien d’enfants *de plus* pour ' + CATS[cats[i]].nom + ' que pour ' + CATS[cats[j]].nom + ' ?';
      mot = nb[i] + ' − ' + nb[j] + ' = ' + v + '.';
      aide = 'Lis le nombre ' + de(CATS[cats[i]].nom) + ' et le nombre ' + de(CATS[cats[j]].nom) + ', puis cherche l’écart entre les deux.' + (unite === 2 ? ' Un dessin vaut 2 enfants.' : '');
    } else if (kind === 'total') {
      v = somme(nb); o = nombres(r, v, [v - 1, v + 2, v - Math.min.apply(null, nb), v + 1]);
      dit = 'Combien d’enfants ont répondu *en tout* ?';
      mot = nb.join(' + ') + ' = ' + v + '.';
      aide = style === 'barres' ? 'Lis chaque barre, puis additionne tout.' : 'Un dessin vaut 2 enfants. Compte les enfants de chaque ligne, puis additionne tout.';
    } else {
      bon = kind === 'plus' ? ordre[0] : ordre[k - 1];
      o = { options: cats.map(function (c, q) { return { t: CATS[c].court, v: nb[q], cat: c }; }), bon: bon };
      dit = kind === 'plus' ? 'Quel est le choix *préféré* des enfants ?' : 'Quel choix a eu *le moins* de voix ?';
      mot = cap(CATS[cats[bon]].nom) + ' : ' + nb[bon] + ' voix.';
      aide = style === 'barres' ? (kind === 'plus' ? 'Cherche la barre la plus haute.' : 'Cherche la barre la plus basse.') : (kind === 'plus' ? 'Cherche la ligne la plus longue.' : 'Cherche la ligne la plus courte.');
    }
    return qcm({ scene: { sorte: style, cats: cats, nb: nb, unite: unite, titre: th.titre }, options: o.options, bon: o.bon,
      raison: { kind: 'lire-' + kind, i: i, j: j }, dit: dit, mot: mot, aide: aide });
  }

  // ── le tableau à double entrée ──
  function gTable(r, niv) {
    var kids = melange(r, ['lila', 'tom', 'nour', 'sacha']).slice(0, niv < 1 ? 3 : 4), cols = melange(r, ['carrousel', 'granderoue', 'autos', 'train']).slice(0, 3);
    var val, kind = ['case', 'case', 'maxC', 'totalL', 'totalC'][niv], l = Math.floor(r() * kids.length), c = Math.floor(r() * 3), essai = 0, o, dit, mot, aide, v, E = ENFANTS[kids[l]], M = CATS[cols[c]], col;
    do {
      val = kids.map(function () { return [entre(r, 0, 5), entre(r, 0, 5), entre(r, 0, 5)]; });
      col = val.map(function (x) { return x[c]; }); essai++;
    } while ((plusGrand(col) < 0 || distincts(val[l]).length < 3 || distincts(col).length < kids.length - 1) && essai < 300);
    if (kind === 'case') {
      o = { options: [], bon: l * 3 + c };
      val.forEach(function (ligne, a) { ligne.forEach(function (x, b) { o.options.push({ t: ENFANTS[kids[a]].nom + ', ' + CATS[cols[b]].court + ' : ' + x, v: a + '-' + b, z: 1 }); }); });
      dit = 'Combien de tours ' + de(M.nom) + ' ' + E.nom + ' a-t-' + (E.f ? 'elle' : 'il') + ' faits ? Touche *la bonne case*.';
      mot = 'Ligne ' + E.nom + ', colonne ' + M.court.toLowerCase() + ' : ' + val[l][c] + ' tour' + s(val[l][c]) + '.';
      aide = 'Suis la ligne de ' + E.nom + ' avec ton doigt, jusqu’à la colonne ' + de(M.nom) + '.';
    } else if (kind === 'maxC') {
      l = plusGrand(col); E = ENFANTS[kids[l]];
      o = { options: kids.map(function (kd, a) { return { t: ENFANTS[kd].nom, v: col[a], enfant: kd }; }), bon: l };
      dit = 'Qui a fait *le plus* de tours ' + de(M.nom) + ' ?';
      mot = E.nom + ' : ' + col[l] + ' tours ' + de(M.nom) + '.';
      aide = 'Regarde seulement la colonne ' + de(M.nom) + ', de haut en bas.';
    } else if (kind === 'totalL') {
      v = somme(val[l]); o = nombres(r, v, [v + 1, v - 1, Math.max.apply(null, val[l])]);
      dit = 'Combien de tours de manège ' + E.nom + ' a-t-' + (E.f ? 'elle' : 'il') + ' faits *en tout* ?';
      mot = val[l].join(' + ') + ' = ' + v + '.';
      aide = 'Additionne tous les nombres de la ligne de ' + E.nom + '.';
    } else {
      v = somme(col); o = nombres(r, v, [v + 1, v - 1, Math.max.apply(null, col)]);
      dit = 'Combien de tours ' + de(M.nom) + ' les enfants ont-ils faits *en tout* ?';
      mot = col.join(' + ') + ' = ' + v + '.';
      aide = 'Additionne tous les nombres de la colonne ' + de(M.nom) + '.';
    }
    return qcm({ scene: { sorte: 'table', lignes: kids, cols: cols, val: val },
      options: o.options, bon: o.bon, raison: { kind: 'table-' + kind, l: l, c: c }, dit: dit, mot: mot, aide: aide });
  }
  function de(nom) { return nom.indexOf('le ') === 0 ? 'du ' + nom.slice(3) : nom.indexOf('les ') === 0 ? 'des ' + nom.slice(4) : 'de ' + nom; }

  // ── certain, probable, peu probable, impossible ──
  var OPT4 = [{ t: 'Certain', v: 'certain' }, { t: 'Probable', v: 'probable' }, { t: 'Peu probable', v: 'peu' }, { t: 'Impossible', v: 'impossible' }];
  function gEvt4(r, verite, sorte) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), c = cs[0], C = COUL[c], n = pris(r, [6, 8]), k, b, roue = sorte === 'roue', quoi = roue ? 'part' : 'boule';
    k = verite === 'certain' ? n : verite === 'impossible' ? 0 : verite === 'probable' ? n - entre(r, 1, 2) : entre(r, 1, 2);
    b = zeros(k, c).concat(zeros(n - k, cs[1]));
    if (n - k >= 3) b[n - 1] = cs[2];
    b = melange(r, b);
    return qcm({ scene: { sorte: sorte, boules: b, parts: b }, options: OPT4, bon: ['certain', 'probable', 'peu', 'impossible'].indexOf(verite), raison: { kind: 'evt4', issues: b, c: c },
      dit: roue ? 'On lance la roue. Tomber sur *' + C.le + '*, c’est…' : 'On tire une boule sans regarder. Tirer une boule *' + C.f + '*, c’est…',
      mot: verite === 'certain' ? (roue ? 'Toute la roue est ' + C.f + ' : c’est certain.' : 'Toutes les boules sont ' + C.f + 's : c’est certain.') :
        verite === 'impossible' ? (roue ? 'Aucune part ' + C.f + ' sur la roue : c’est impossible.' : 'Aucune boule ' + C.f + ' dans le sac : c’est impossible.') :
        verite === 'probable' ? k + ' ' + quoi + 's ' + C.f + 's sur ' + n + ', plus de la moitié : c’est probable.' :
        'Seulement ' + k + ' ' + quoi + s(k) + ' ' + C.f + s(k) + ' sur ' + n + ', moins de la moitié : c’est peu probable.',
      aide: 'Compte les ' + quoi + 's ' + C.f + 's, puis toutes les ' + quoi + 's. Est-ce plus ou moins de la moitié ?',
      exp: urne(b, catsCouleurs(b.concat([c])), [1, 20]), invite: roue ? 'Vérifions : lance la roue.' : 'Vérifions : tire des boules.' });
  }
  function gFabrique(r, but) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), n = but === 'probable' ? 8 : 6;
    return { type: 'fabrique', taille: n, couleurs: cs.slice(0, but === 'probable' ? 3 : 2), c: cs[0], but: but,
      dit: 'À toi de préparer le sac ! Mets-y ' + n + ' boules pour que tirer une boule ' + COUL[cs[0]].f + ' soit *' + MOTS4[but] + '*.' };
  }
  function jugeFabrique(d, S) {
    var cl = classe4(S.b, d.c), k = compte(S.b, d.c), C = COUL[d.c];
    if (d.k && S.b.length === d.taille) return k === d.k ? { ok: true, mot: k + ' boule' + s(k) + ' ' + C.f + s(k) + ' sur ' + d.taille + ', c’est ' + 100 * k / d.taille + ' %.' } : { ok: false, aide: k + ' boule' + s(k) + ' ' + C.f + s(k) + ' sur ' + d.taille + ', c’est ' + 100 * k / d.taille + ' %. Il faut ' + 100 * d.k / d.taille + ' %.' };
    if (S.b.length !== d.taille) return { ok: false, aide: 'Il faut ' + d.taille + ' boules dans le sac. Il y en a ' + S.b.length + '.' };
    if (cl === d.but) return { ok: true, mot: cl === 'certain' ? 'Que des boules ' + C.f + 's : c’est certain.' : cl === 'impossible' ? 'Aucune boule ' + C.f + ' : c’est impossible.' :
      k + ' boule' + s(k) + ' ' + C.f + s(k) + ' sur ' + d.taille + ', ' + (cl === 'probable' ? 'plus' : 'moins') + ' de la moitié : c’est ' + MOTS4[cl] + '.' };
    if (cl === 'moitie') return { ok: false, aide: 'Autant de boules ' + C.f + 's que d’autres : une chance sur deux, ni probable, ni peu probable. Change une boule.' };
    return { ok: false, aide: 'Avec ce sac, tirer une boule ' + C.f + ' est ' + MOTS4[cl] + '. Il faut que ce soit ' + MOTS4[d.but] + '.' };
  }

  // ── comparer deux roues ou deux sacs ──
  function gDuel(r, niv) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), c = cs[0], C = COUL[c], sorte = ['roue', 'sac', 'roue', 'sac', pris(r, ['sac', 'roue'])][niv], p, A, B, v, x, quoi = sorte === 'roue' ? 'part' : 'boule', un = sorte === 'roue' ? 'la roue' : 'le sac', idee;
    if (niv === 0) { x = pris(r, [6, 8]); p = [[x - entre(r, 1, 2), x], [entre(r, 1, 2), x]]; idee = 'Autant de parts sur les deux roues, mais plus de ' + C.m + ' d’un côté.'; }
    else if (niv === 1) { x = entre(r, 2, 3); p = [[x, x + 1], [x, pris(r, [8, 9])]]; idee = 'Autant de boules ' + C.f + 's des deux côtés, mais d’un côté elles sont perdues parmi beaucoup d’autres.'; }
    else if (niv === 2) { p = pris(r, [[[1, 2], [2, 4]], [[2, 4], [4, 8]], [[1, 2], [3, 6]], [[1, 3], [2, 6]]]); idee = p[0][0] * 2 === p[0][1] ? 'La moitié de ' + C.m + ' sur chaque roue : les chances sont les mêmes.' : 'Un tiers de ' + C.m + ' sur chaque roue : les chances sont les mêmes.'; }
    else if (niv === 3) { p = pris(r, [[[2, 3], [4, 10]], [[3, 4], [5, 10]], [[2, 3], [3, 8]], [[3, 4], [4, 9]]]); idee = 'Attention au piège : un sac a plus de boules ' + C.f + 's, mais il a aussi beaucoup plus d’autres boules !'; }
    else { p = pris(r, [[[3, 4], [5, 10]], [[3, 6], [5, 10]], [[2, 6], [3, 6]], [[1, 4], [2, 8]], [[3, 4], [4, 8]]]); idee = 'On compare la place ' + (sorte === 'roue' ? 'du ' + C.m : 'des boules ' + C.f + 's') + ' dans chaque ' + (sorte === 'roue' ? 'roue' : 'sac') + ', pas seulement leur nombre.'; }
    if (r() < 0.5) p = [p[1], p[0]];
    function fait(q) { var t = zeros(q[0], c).concat(zeros(q[1] - q[0], cs[1])); return sorte === 'roue' && niv !== 2 ? melange(r, t) : sorte === 'roue' ? alterne(t, c) : melange(r, t); }
    A = fait(p[0]); B = fait(p[1]); v = compare(p[0][0], p[0][1], p[1][0], p[1][1]);
    return qcm({ scene: { sorte: 'duel', quoi: sorte, A: A, B: B, c: c },
      options: [{ t: cap(un) + ' A', v: 'A', z: 1 }, { t: cap(un) + ' B', v: 'B', z: 1 }, { t: 'Autant de chances', v: 'pareil', ic: 'egal' }], bon: ['A', 'B', 'pareil'].indexOf(v),
      raison: { kind: 'duel', A: A, B: B, c: c },
      dit: 'Tu gagnes si ' + (sorte === 'roue' ? 'la roue tombe sur *' + C.le + '*. Quelle roue' : 'tu tires une boule *' + C.f + '*. Quel sac') + ' te donne le plus de chances ?',
      mot: 'A : ' + p[0][0] + ' ' + quoi + s(p[0][0]) + ' ' + C.f + s(p[0][0]) + ' sur ' + p[0][1] + '. B : ' + p[1][0] + ' sur ' + p[1][1] + '. ' + idee,
      aide: sorte === 'roue' ? 'Compare la place que prend ' + C.le + ' sur chaque roue.' : 'Ne compte pas seulement les boules ' + C.f + 's : regarde aussi combien il y a de boules en tout.',
      exp: { mode: 'duel', A: A.map(function (z) { return z === c; }), B: B.map(function (z) { return z === c; }), cats: [{ cle: 'A', nom: 'A', coul: c }, { cle: 'B', nom: 'B', coul: c }], lots: [20, 200] },
      invite: 'Vérifions : ' + (sorte === 'roue' ? 'lance les deux roues' : 'tire dans les deux sacs') + ' un grand nombre de fois.' });
  }
  function alterne(t, c) {                                 // sur une roue « moitié » ou « tiers », le rouge revient régulièrement
    var k = compte(t, c), pas = t.length / k, autre = t.filter(function (z) { return z !== c; })[0], sres = [];
    for (var i = 0; i < t.length; i++) sres.push(i % pas === 0 ? c : autre);
    return sres;
  }

  // ── les dés ──
  function gDes(r, niv) {
    var a, b, x, o, n;
    if (niv === 0) {
      a = entre(r, 1, 3); b = entre(r, 4, 6);
      return qcm({ scene: { sorte: 'de' }, options: [{ t: 'Le ' + a, v: a }, { t: 'Le ' + b, v: b }, { t: 'Autant de chances', v: 'egal', ic: 'egal' }], bon: 2, raison: { kind: 'de-egal' },
        dit: 'On lance un dé. Quel nombre a *le plus de chances* de sortir ?',
        mot: 'Les six faces du dé sont pareilles : chaque nombre a la même chance.',
        aide: 'Un dé a six faces toutes pareilles. Y en a-t-il une qui tombe plus facilement ?',
        exp: urne([1, 2, 3, 4, 5, 6], [1, 2, 3, 4, 5, 6].map(function (v) { return { cle: v, nom: String(v) }; }), [60, 600]), invite: 'Vérifions : lance le dé un grand nombre de fois.' });
    }
    if (niv === 1) {
      x = pris(r, [1, 13]); o = melange(r, [x, entre(r, 3, 6), entre(r, 8, 12)]).sort(function (p, q) { return p - q; });
      return qcm({ scene: { sorte: 'des' }, options: o.map(function (v) { return { t: String(v), v: v }; }), bon: o.indexOf(x), raison: { kind: 'somme-impossible' },
        dit: 'On lance deux dés et on additionne les points. Quelle somme est *impossible* ?',
        mot: x === 1 ? 'La plus petite somme, c’est 1 + 1 = 2. Faire 1 est impossible !' : 'La plus grande somme, c’est 6 + 6 = 12. Faire 13 est impossible !',
        aide: 'Cherche la plus petite somme possible avec deux dés, et la plus grande. Quelle somme est trop petite, ou trop grande ?' });
    }
    if (niv === 2 || niv === 3) {
      x = niv === 2 ? 7 : pris(r, [3, 4, 10, 11]); n = facons(x);
      return { type: 'grille', somme: x,
        dit: 'Un dé rouge et un dé bleu. Touche *toutes* les cases où la somme des deux dés fait *' + x + '*.',
        mot: n + ' façons de faire ' + x + (x === 7 ? ' : c’est la somme qui en a le plus !' : '. Regarde : le dé rouge et le dé bleu peuvent échanger leurs points.') };
    }
    x = pris(r, [[2, 7, 12], [3, 7, 11], [4, 7, 10], [2, 7, 11]]);
    return qcm({ scene: { sorte: 'des' }, options: x.map(function (v) { return { t: String(v), v: v }; }), bon: 1, raison: { kind: 'somme-plus' },
      dit: 'On lance deux dés et on additionne. Quelle somme sort *le plus souvent* ?',
      mot: 'Il y a ' + facons(7) + ' façons de faire 7, mais seulement ' + une(facons(x[0])) + ' de faire ' + x[0] + ' et ' + une(facons(x[2])) + ' de faire ' + x[2] + '.',
      aide: 'Pense à toutes les façons de faire chaque somme avec deux dés. Laquelle en a le plus ?',
      exp: { mode: 'des', cats: [2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12].map(function (v) { return { cle: v, nom: String(v) }; }), lots: [100, 1000] }, invite: 'Vérifions : lance les deux dés un grand nombre de fois.' });
  }
  function une(k) { return k === 1 ? 'une' : k; }          // une façon : « une de faire 12 »
  function casesDe(sm) { var t = []; for (var a = 1; a <= 6; a++) for (var b = 1; b <= 6; b++) if (a + b === sm) t.push(a + '-' + b); return t; }

  // ── toutes les combinaisons, avec un arbre ──
  var PARFUMS = ['fraise', 'vanille', 'chocolat', 'pistache', 'citron'];
  function gArbre(r, niv) {
    var theme = ['glace', 'tenue', 'boules', 'tenue', 'glace'][niv], A, B, p = melange(r, PARFUMS), ch = melange(r, ['hautdeforme', 'pointu', 'melon']), nd = melange(r, ['noeud-rouge', 'noeud-bleu', 'noeud-jaune']), n, dit;
    if (niv === 0) { A = ['cornet', 'pot']; B = p.slice(0, 2); }
    else if (niv === 1) { A = ch.slice(0, 2); B = nd; }
    else if (niv === 2) { A = p.slice(0, 2); B = p.slice(2, 5); }
    else if (niv === 3) { A = ch; B = nd; }
    else { A = ['cornet', 'pot']; B = p.slice(0, 4); }
    n = A.length * B.length;
    if (niv < 3) {
      dit = theme === 'glace' ? 'Fabrique *toutes* les glaces différentes : un contenant et un parfum, sans jamais refaire la même.' :
        theme === 'tenue' ? 'Habille Pompon de *toutes* les façons : un chapeau et un nœud papillon, sans jamais refaire la même tenue.' :
        'Des glaces à deux boules : une boule en bas, une boule en haut. Fabrique *toutes* les glaces différentes.';
      return { type: 'arbre', theme: theme, A: A, B: B, dit: dit,
        mot: A.length + ' fois ' + B.length + ' : ' + n + ' ' + (theme === 'tenue' ? 'tenues' : 'glaces') + ' différentes, et l’arbre n’en oublie aucune.' };
    }
    var o = nombres(r, n, [A.length + B.length, n - 1, n + 1, n + 2]);
    return qcm({ scene: { sorte: 'arbre', theme: theme, A: A, B: B }, options: o.options, bon: o.bon, raison: { kind: 'arbre', a: A.length, b: B.length },
      dit: theme === 'tenue' ? 'Pompon a ' + A.length + ' chapeaux et ' + B.length + ' nœuds papillon. Combien de *tenues différentes* peut-il porter ?' :
        'Il y a ' + A.length + ' contenants et ' + B.length + ' parfums. Combien de *glaces différentes* peut-on faire ?',
      mot: A.length + ' ' + (theme === 'tenue' ? 'chapeaux' : 'contenants') + ', et pour chacun ' + B.length + ' ' + (theme === 'tenue' ? 'nœuds' : 'parfums') + ' : ' + A.length + ' fois ' + B.length + ', ça fait ' + n + '.',
      aide: 'Regarde l’arbre : compte toutes les branches du bout.' });
  }

  // ── jeu équitable ou pas ──
  function gJuste(r, niv) {
    var cs = melange(r, ['rouge', 'bleu', 'jaune', 'vert']), ca = cs[0], cb = cs[1], p, n, a, b, issues, scene, dit, na, nb, v, mot, fa, fb, sa, sb, i, j;
    if (niv === 3) {
      n = pris(r, [6, 8]); a = n - entre(r, 1, 2);
      p = melange(r, zeros(a, ca).concat(zeros(n - a, cb)));
      return { type: 'repare', parts: p, ca: ca, cb: cb,
        dit: 'Lila gagne sur ' + COUL[ca].le + ', Tom sur ' + COUL[cb].le + '. Ce n’est pas équitable ! Touche des parts pour changer leur couleur et rendre le jeu *équitable*.',
        mot: (n / 2) + ' parts chacun : autant de chances pour Lila et pour Tom.' };
    }
    if (niv === 0 || niv === 1) {
      n = pris(r, [6, 8]); a = niv === 0 ? n / 2 : pris(r, [n / 2 - 1, n / 2 + 1, n / 2 + 2]); b = n - a;
      if (niv === 1 && b > 1 && a !== b - 1 && r() < 0.5) { b = b - 1; }                                   // une part où personne ne gagne
      p = melange(r, zeros(a, ca).concat(zeros(b, cb), zeros(n - a - b, cs[2])));
      issues = p.map(function (z) { return z === ca ? 'A' : z === cb ? 'B' : ''; });
      scene = { sorte: 'juste', quoi: 'roue', parts: p, A: { coul: ca }, B: { coul: cb } };
      dit = 'On lance la roue. Lila gagne sur ' + COUL[ca].le + ', Tom gagne sur ' + COUL[cb].le + '. Ce jeu est-il *équitable* ?' + (niv === 0 ? ' Équitable, ça veut dire : autant de chances pour chacun.' : '');
      na = a; nb = b;
      mot = na === nb ? na + ' parts chacun : autant de chances de gagner. Le jeu est équitable.' : 'Lila a ' + na + ' part' + s(na) + ', Tom en a ' + nb + ' : ' + (na > nb ? 'Lila' : 'Tom') + ' gagne plus souvent.';
    } else if (niv === 2) {
      v = pris(r, [[[2, 4, 6], [1, 3, 5]], [[6], [1]], [[1, 2], [3, 4, 5, 6]], [[1, 2, 3, 4], [5, 6]], [[1, 2, 3], [4, 5, 6]], [[6], [1, 2]]]);
      fa = v[0]; fb = v[1]; na = fa.length; nb = fb.length;
      issues = [1, 2, 3, 4, 5, 6].map(function (z) { return fa.indexOf(z) >= 0 ? 'A' : fb.indexOf(z) >= 0 ? 'B' : ''; });
      scene = { sorte: 'juste', quoi: 'de', A: { faces: fa }, B: { faces: fb } };
      dit = 'On lance un dé. Lila gagne avec ' + liste(fa) + '. Tom gagne avec ' + liste(fb) + '. Ce jeu est-il *équitable* ?';
      mot = na === nb ? na + ' face' + s(na) + ' chacun, et toutes les faces ont la même chance : c’est équitable.' : na + ' face' + s(na) + ' pour Lila, ' + nb + ' pour Tom : ' + (na > nb ? 'Lila' : 'Tom') + ' gagne plus souvent.';
    } else {
      v = pris(r, [[7, 12], [2, 7], [7, 3], [4, 10], [3, 11], [6, 8], [5, 7]]); sa = v[0]; sb = v[1]; issues = [];
      for (i = 1; i <= 6; i++) for (j = 1; j <= 6; j++) issues.push(i + j === sa ? 'A' : i + j === sb ? 'B' : '');
      na = facons(sa); nb = facons(sb);
      scene = { sorte: 'juste', quoi: 'des', A: { somme: sa }, B: { somme: sb } };
      dit = 'On lance deux dés et on additionne. Lila gagne si la somme est ' + sa + ', Tom si la somme est ' + sb + '. Ce jeu est-il *équitable* ?';
      mot = na === nb ? na + ' façons de faire ' + sa + ', et ' + nb + ' façons de faire ' + sb + ' : c’est équitable.' : na + ' façon' + s(na) + ' de faire ' + sa + ', mais ' + une(nb) + ' de faire ' + sb + ' : ' + (na > nb ? 'Lila' : 'Tom') + ' gagne plus souvent.';
    }
    return qcm({ scene: scene, options: [{ t: 'Équitable', v: 'pareil', ic: 'egal' }, { t: 'Lila est avantagée', v: 'A', enfant: 'lila' }, { t: 'Tom est avantagé', v: 'B', enfant: 'tom' }],
      bon: na === nb ? 0 : na > nb ? 1 : 2, raison: { kind: 'juste', issues: issues }, dit: dit, mot: mot,
      aide: niv === 4 ? 'Cherche toutes les façons de faire chaque somme avec deux dés.' : 'Un jeu est équitable si chacun a autant de chances de gagner. Compte les chances de Lila, puis celles de Tom.',
      exp: { mode: 'urne', issues: issues, cats: [{ cle: 'A', nom: 'Lila', enfant: 'lila' }, { cle: 'B', nom: 'Tom', enfant: 'tom' }], lots: [20, 200] }, invite: 'Vérifions : faisons jouer Lila et Tom un grand nombre de fois.' });
  }
  function liste(t) { return t.length === 1 ? 'le ' + t[0] : t.slice(0, -1).join(', ') + ' ou ' + t[t.length - 1]; }

  // ── la moyenne : le partage égal ──
  function gMoyenne(r, niv) {
    var kids = melange(r, ['lila', 'tom', 'nour', 'sacha']), m, t, n, o, noms;
    if (niv === 0) { m = entre(r, 3, 5); n = entre(r, 1, 2); t = [m - n, m + n]; }
    else if (niv === 1) { m = entre(r, 3, 4); t = pris(r, [[m - 2, m, m + 2], [m - 1, m - 1, m + 2]]); }
    else if (niv === 2) { m = entre(r, 4, 5); t = pris(r, [[m - 2, m - 1, m + 3], [m - 3, m + 1, m + 2]]); }
    else if (niv === 3) { m = entre(r, 3, 5); t = pris(r, [[m + 2, m - 2, m + 1, m - 1], [m + 3, m - 1, m - 1, m - 1], [m - 2, m - 2, m + 2, m + 2]]); }
    else { m = entre(r, 4, 6); t = pris(r, [[m - 2, m, m + 2], [m - 3, m + 1, m + 2], [m - 1, m - 1, m + 2]]); }
    t = melange(r, t); kids = kids.slice(0, t.length); noms = kids.map(function (k) { return ENFANTS[k].nom; });
    if (niv < 4) return { type: 'niveler', tours: t, enfants: kids,
      dit: liste2(noms) + ' ont gagné des tickets. Déplace les tickets pour que chacun en ait *autant*.',
      mot: 'Chacun en a ' + m + ' : la *moyenne* est ' + m + '.' };
    o = nombres(r, m, [Math.max.apply(null, t), Math.min.apply(null, t), m + 1, m - 1], 4);
    return qcm({ scene: { sorte: 'tickets', tours: t, enfants: kids }, options: o.options, bon: o.bon, raison: { kind: 'moyenne', t: t },
      dit: liste2(noms) + ' partagent leurs tickets pour en avoir *autant* chacun. Combien chacun en aura-t-il ?',
      mot: t.join(' + ') + ' = ' + somme(t) + ', et ' + somme(t) + ' partagé en ' + t.length + ', ça fait ' + m + '. La moyenne est ' + m + '.',
      aide: 'Imagine que les grandes piles donnent des tickets aux petites, jusqu’à ce qu’elles aient toutes la même hauteur. Combien de tickets dans chaque pile ?' });
  }
  function liste2(t) { return t.slice(0, -1).join(', ') + ' et ' + t[t.length - 1]; }

  /* ───────── les activités ───────── */
  var ACT = {
    4: [
      { id: 'tri', nom: 'Le stand des lots', gen: gTri },
      { id: 'plus', nom: 'Le plus, le moins, autant', gen: gGroupes },
      { id: 'peche', nom: 'La pêche aux canards', gen: gPeche },
      { id: 'tours', nom: 'Une tour par sorte', gen: gTours },
      { id: 'sac', nom: 'Sûr, impossible, peut-être', gen: gEvt3 },
      { id: 'roue', nom: 'La roue de la chance', gen: gRoue },
      { id: 'guirlande', nom: 'La guirlande', gen: gSuite },
      { id: 'parade', nom: 'La grande parade', gen: function (r, k) { return [gTri(r, 4), gPeche(r, 4), gTours(r, 4), gEvt3(r, 4), gRoue(r, 3)][k]; } }
    ],
    7: [
      { id: 'sondage', nom: 'Le sondage', gen: gSondage },
      { id: 'barres', nom: 'Le diagramme en barres', gen: function (r, k) { return k < 2 ? gGraphe(r, 'barres', k) : gLire(r, 'barres', ['combien', 'diff', 'total'][k - 2], 1); } },
      { id: 'picto', nom: 'Le pictogramme', gen: function (r, k) { return k < 2 ? gGraphe(r, 'picto', k) : k === 2 ? gLire(r, 'picto', 'plus', 2) : k === 3 ? gLire(r, 'picto', 'combien', 2, true) : gLire(r, 'picto', pris(r, ['diff', 'total']), 2); } },
      { id: 'double', nom: 'Le tableau à double entrée', gen: gTable },
      // le hasard et la moyenne ne sont pas au programme du CE1 : des défis, posés après les tableaux, les graphiques et les combinaisons
      { id: 'arbre', nom: 'L’arbre des choix', gen: gArbre },
      { id: 'mots', nom: 'Les mots du hasard', gen: function (r, k) { return k === 0 ? gEvt4(r, pris(r, ['certain', 'impossible']), 'sac') : k === 1 ? gEvt4(r, 'probable', 'sac') : k === 2 ? gEvt4(r, 'peu', 'roue') : k === 3 ? gFabrique(r, 'peu') : gFabrique(r, pris(r, ['probable', 'impossible', 'certain'])); } },
      { id: 'comparer', nom: 'Défi : deux roues, deux sacs', gen: gDuel },
      { id: 'des', nom: 'Défi : les dés', gen: gDes },
      { id: 'equitable', nom: 'Défi : équitable ou pas ?', gen: gJuste },
      { id: 'moyenne', nom: 'Défi : le partage égal', gen: gMoyenne }
    ]
  };
  function graineDe(id) { var h = 7; for (var i = 0; i < id.length; i++) h = (h * 31 + id.charCodeAt(i)) | 0; return h; }
  function defis(age, id, graine) {
    var a = ACT[age].filter(function (x) { return x.id === id; })[0], r = alea((graine | 0) * 7919 + graineDe(id) + age), t = [];
    for (var k = 0; k < 5; k++) t.push(a.gen(r, k));
    return t;
  }

  /* ───────── les règles ───────── */
  function init(d) {
    switch (d.type) {
      case 'tri': return { lieu: zeros(d.objets.length, -1), choisi: null };
      case 'peche': return { pris: [], rep: 0, phase: 'peche' };
      case 'tours': return { lieu: zeros(d.objets.length, -1), rep: -1, phase: 'pose', choisi: null };
      case 'suite': return { mis: {} };
      case 'batons': return { nb: zeros(d.cats.length), vu: zeros(d.reponses.length) };
      case 'graphe': return { h: zeros(d.cats.length) };
      case 'qcm': return { rep: -1, phase: 'q' };
      case 'fabrique': return { b: [] };
      case 'grille': return { sel: {} };
      case 'arbre': return { fait: [], a: -1, b: -1 };
      case 'repare': return { parts: d.parts.slice() };
      case 'niveler': return { t: d.tours.slice(), choisi: -1 };
    }
    throw new Error('défi inconnu : ' + d.type);
  }
  function juge(d, S) {
    var i, ok, t, k, v;
    switch (d.type) {
      case 'tri':
        for (i = 0; i < d.objets.length; i++) if (S.lieu[i] !== boiteDe(d, i)) return { ok: false, aide: S.lieu[i] < 0 ? 'Il reste des lots à ranger.' : aideTri(d, i) };
        return { ok: true, mot: 'Tout est bien rangé !' };
      case 'peche':
        t = aPecher(d); ok = S.pris.length === t.length && t.every(function (x) { return S.pris.indexOf(x) >= 0; });
        if (!ok) return { ok: false, aide: 'Il reste des canards à pêcher.' };
        if (S.rep !== t.length) return { ok: false, aide: 'Compte-les un par un, en touchant chaque canard du panier.' };
        return { ok: true, mot: 'Tu as pêché ' + NOMBRES[t.length] + ' canards !' };
      case 'tours':
        for (i = 0; i < d.objets.length; i++) if (S.lieu[i] !== d.objets[i]) return { ok: false, aide: S.lieu[i] < 0 ? 'Il reste des lots à poser.' : aideTours(d, i) };
        return S.rep === d.bon ? { ok: true, mot: d.mot } : { ok: false, aide: d.aide };
      case 'suite':
        for (i = 0; i < d.trous.length; i++) if (S.mis[d.trous[i]] !== d.motif[d.trous[i]]) return { ok: false, aide: aideSuite(d) };
        return { ok: true, mot: d.mot };
      case 'batons':
        for (i = 0; i < d.cats.length; i++) {
          v = compte(d.reponses, i);
          if (S.nb[i] !== v) return { ok: false, rang: i, aide: 'Recompte ' + CATS[d.cats[i]].nom + ' : tu as tracé ' + S.nb[i] + ' bâton' + s(S.nb[i]) + ', ' + (S.nb[i] < v ? 'il en manque.' : 'c’est trop.') };
        }
        return { ok: true, mot: d.mot };
      case 'graphe':
        t = aideGraphe(d, S);
        return t ? { ok: false, aide: t } : { ok: true, mot: d.mot };
      case 'qcm':
        if (S.rep === d.bon) return { ok: true, mot: d.mot };
        t = d.aide; v = d.options[S.rep];
        if (d.raison.kind === 'autant' && v) t = v.v > d.raison.modele ? 'Là, il y en a plus que pour Pompon. Compte bien.' : 'Là, il y en a moins que pour Pompon. Compte bien.';
        return { ok: false, aide: t };
      case 'fabrique': return jugeFabrique(d, S);
      case 'grille':
        t = casesDe(d.somme); k = Object.keys(S.sel).filter(function (x) { return S.sel[x]; });
        for (i = 0; i < k.length; i++) if (t.indexOf(k[i]) < 0) { v = k[i].split('-'); return { ok: false, aide: v[0] + ' + ' + v[1] + ', ça fait ' + (+v[0] + +v[1]) + ', pas ' + d.somme + '. Touche cette case pour l’enlever.' }; }
        if (k.length < t.length) return { ok: false, aide: k.length ? 'C’est juste, mais il en manque : il y a ' + t.length + ' façons en tout. Essaie avec chaque nombre du dé rouge.' : 'Touche les cases où le dé rouge et le dé bleu font ' + d.somme + ' à eux deux.' };
        return { ok: true, mot: d.mot };
      case 'arbre':
        k = d.A.length * d.B.length;
        return distincts(S.fait).length === k ? { ok: true, mot: d.mot } : { ok: false, aide: 'Il en manque encore ' + (k - distincts(S.fait).length) + '. Regarde les branches vides de l’arbre.' };
      case 'repare':
        k = compte(S.parts, d.ca); v = compte(S.parts, d.cb);
        return k === v && k > 0 ? { ok: true, mot: d.mot } : { ok: false, aide: 'Lila a ' + k + ' part' + s(k) + ' et Tom ' + v + '. Il faut autant de parts pour chacun.' };
      case 'niveler':
        ok = S.t.every(function (x) { return x === S.t[0]; });
        return ok ? { ok: true, mot: d.mot } : { ok: false, aide: 'Les piles n’ont pas encore la même hauteur. Prends un ticket à la plus grande pour le donner à la plus petite.' };
    }
    throw new Error('défi inconnu : ' + d.type);
  }
  function resoudre(d) {
    var S = init(d), i, m;
    switch (d.type) {
      case 'tri': S.lieu = d.objets.map(function (o, k) { return boiteDe(d, k); }); break;
      case 'peche': S.pris = aPecher(d); S.rep = S.pris.length; S.phase = 'compte'; break;
      case 'tours': S.lieu = d.objets.slice(); S.rep = d.bon; S.phase = 'q'; break;
      case 'suite': d.trous.forEach(function (t) { S.mis[t] = d.motif[t]; }); break;
      case 'batons': S.nb = d.cats.map(function (c, k) { return compte(d.reponses, k); }); S.vu = zeros(d.reponses.length, 2); break;
      case 'graphe': S.h = d.nb.map(function (v) { return v / d.unite; }); break;
      case 'qcm': S.rep = d.bon; break;
      case 'fabrique':
        m = d.k ? d.k : d.but === 'certain' ? d.taille : d.but === 'impossible' ? 0 : d.but === 'probable' ? d.taille - 2 : 2;
        for (i = 0; i < d.taille; i++) S.b.push(i < m ? d.c : d.couleurs.filter(function (c) { return c !== d.c; })[0]);
        break;
      case 'grille': casesDe(d.somme).forEach(function (k) { S.sel[k] = 1; }); break;
      case 'arbre': d.A.forEach(function (a, x) { d.B.forEach(function (b, y) { S.fait.push(x + '-' + y); }); }); break;
      case 'repare':
        m = (compte(S.parts, d.ca) - compte(S.parts, d.cb)) / 2;
        for (i = 0; i < S.parts.length && m !== 0; i++) { if (m > 0 && S.parts[i] === d.ca) { S.parts[i] = d.cb; m--; } else if (m < 0 && S.parts[i] === d.cb) { S.parts[i] = d.ca; m++; } }
        break;
      case 'niveler': m = somme(d.tours) / d.tours.length; S.t = d.tours.map(function () { return m; }); break;
    }
    return S;
  }
  function faux(d) {
    var t = [], S, i, k;
    function autre() { S = resoudre(d); t.push(S); return S; }
    switch (d.type) {
      case 'tri': for (i = 0; i < d.objets.length; i++) { autre().lieu[i] = (boiteDe(d, i) + 1) % d.boites.length; autre().lieu[i] = -1; } break;
      case 'peche': autre().rep++; autre().rep--; autre().pris.pop(); t.push(init(d)); break;
      case 'tours': for (i = 0; i < d.sortes.length; i++) if (i !== d.bon) autre().rep = i; autre().rep = -1; autre().lieu[0] = (d.objets[0] + 1) % d.sortes.length; break;
      case 'suite': d.trous.forEach(function (tr) { d.options.forEach(function (o) { if (o !== d.motif[tr]) autre().mis[tr] = o; }); delete autre().mis[tr]; }); break;
      case 'batons': for (i = 0; i < d.cats.length; i++) { autre().nb[i]++; autre().nb[i]--; } t.push(init(d)); break;
      case 'graphe': for (i = 0; i < d.cats.length; i++) { autre().h[i]++; autre().h[i]--; if (d.unite === 2) autre().h[i] = d.nb[i]; } t.push(init(d)); break;
      case 'qcm': for (i = -1; i < d.options.length; i++) if (i !== d.bon) autre().rep = i; break;
      case 'fabrique':
        autre().b.pop(); t.push(init(d));
        k = d.couleurs.filter(function (c) { return c !== d.c; })[0];
        if (d.k) { [0, d.k - 1, d.k + 1, d.taille].forEach(function (m) { S = init(d); for (i = 0; i < d.taille; i++) S.b.push(i < m ? d.c : k); t.push(S); }); break; }
        ['certain', 'impossible', 'probable', 'peu', 'moitie'].forEach(function (cl) {
          if (cl === d.but) return;
          var m = cl === 'certain' ? d.taille : cl === 'impossible' ? 0 : cl === 'probable' ? d.taille - 1 : cl === 'peu' ? 1 : d.taille / 2;
          S = init(d); for (i = 0; i < d.taille; i++) S.b.push(i < m ? d.c : k); t.push(S);
        });
        break;
      case 'grille': k = casesDe(d.somme); k.forEach(function (c) { delete autre().sel[c]; }); autre().sel['1-' + (d.somme === 2 ? 2 : 1)] = 1; autre().sel['6-' + (d.somme === 12 ? 5 : 6)] = 1; t.push(init(d)); break;
      case 'arbre': autre().fait.pop(); autre().fait.shift(); S = init(d); for (i = 0; i < d.A.length * d.B.length; i++) S.fait.push('0-0'); t.push(S); t.push(init(d)); break;
      case 'repare': t.push(init(d)); for (i = 0; i < d.parts.length; i++) { S = autre(); S.parts[i] = S.parts[i] === d.ca ? d.cb : d.ca; } break;
      case 'niveler': t.push(init(d)); S = autre(); S.t[0]++; S.t[1]--; break;
    }
    return t;
  }

  /* ───────── les expériences : de vrais tirages, pour voir ───────── */
  // hasard() rend un nombre entre 0 et 1. Rend { cles: [ce qu'il faut compter], vu: ce qu'on montre }.
  function tirer(exp, hasard) {
    var i, a, b;
    if (exp.mode === 'des') { a = 1 + Math.floor(hasard() * 6); b = 1 + Math.floor(hasard() * 6); return { cles: [a + b], vu: [a, b] }; }
    if (exp.mode === 'duel') { a = Math.floor(hasard() * exp.A.length); b = Math.floor(hasard() * exp.B.length); return { cles: (exp.A[a] ? ['A'] : []).concat(exp.B[b] ? ['B'] : []), vu: [a, b] }; }
    i = Math.floor(hasard() * exp.issues.length);
    return { cles: exp.issues[i] === '' ? [] : [exp.issues[i]], vu: [i] };
  }
  // C = { n: nombre de tirages, par: { clé: combien de fois } }. La phrase compare ce qu'on a vu à ce qu'on avait prévu,
  // sans jamais donner tort au raisonnement : le hasard a le droit de faire des surprises.
  function proche(a, b, n) { return Math.abs(a - b) <= Math.max(2, 1.2 * Math.sqrt(n)); }
  function bilan(d, C) {
    var K = d.raison.kind, n = C.n, par = function (k) { return C.par[k] || 0; }, c, k, v, t, m, tete, fois = ' fois sur ' + n;
    if (d.prevu) {                                          // grands.js : ce qu'on attendait, ce qui est sorti
      k = d.prevu.cles.reduce(function (x, y) { return x + par(y); }, 0); m = n * d.prevu.num / d.prevu.den; t = d.prevu.nom + ' : ' + k + fois + '. On en attendait à peu près ' + Math.round(m) + '. ';
      return t + (Math.abs(k - m) <= Math.max(1, 1.2 * Math.sqrt(m * (1 - m / n))) ? 'C’est proche !' : 'Le hasard fait des surprises : plus on recommence, plus on s’approche de la probabilité.');
    }
    if (K === 'evt3' || K === 'evt4') {
      c = d.raison.c; k = par(c); v = K === 'evt3' ? classe3(d.raison.issues, c) : classe4(d.raison.issues, c); t = cap(COUL[c].m) + ' : ' + k + fois + '. ';
      if (v === 'sur' || v === 'certain') return t + 'Toujours, comme prévu !';
      if (v === 'impossible') return t + 'Jamais, comme prévu !';
      if (v === 'peutetre') return t + (n < 2 ? 'Recommence pour voir : ce n’est pas toujours pareil !' : 'On ne peut jamais savoir à l’avance : c’est le hasard !');
      if (n < 10) return t + 'Continue : il faut beaucoup de tirages pour bien voir.';
      if (v === 'probable') return t + (2 * k > n ? 'Souvent, comme prévu.' : 'Le hasard fait des surprises ! Avec encore plus de tirages, ' + COUL[c].le + ' sortira le plus souvent.');
      return t + (2 * k < n ? 'Rarement, comme prévu.' : 'Le hasard fait des surprises ! Avec encore plus de tirages, ' + COUL[c].le + ' sortira rarement.');
    }
    if (K.indexOf('roue-') === 0) {
      c = d.options[d.bon].v; t = cap(d.exp.cats.map(function (x) { return x.nom + ' : ' + par(x.cle); }).join(', ')) + '. ';
      if (K === 'roue-jamais') return t + 'Jamais de ' + COUL[c].m + ', comme prévu !';
      if (n < 10) return t + 'Lance encore la roue, pour bien voir.';
      m = d.exp.cats.map(function (x) { return par(x.cle); });
      tete = K === 'roue-plus' ? plusGrand(m) : plusPetit(m);
      if (tete >= 0 && d.exp.cats[tete].cle === c) return t + (K === 'roue-plus' ? 'Comme prévu, c’est ' + COUL[c].le + ' qui sort le plus.' : 'Comme prévu, c’est ' + COUL[c].le + ' qui sort le moins.');
      return t + 'Surprise du hasard ! Mais avec beaucoup de tours, ' + COUL[c].le + (K === 'roue-plus' ? ' passe devant : il a plus de place.' : ' sort le moins : il a moins de place.');
    }
    if (K === 'duel') {
      v = d.options[d.bon].v; t = 'A : ' + par('A') + fois + '. B : ' + par('B') + fois + '. ';
      if (v === 'pareil') return t + (proche(par('A'), par('B'), n) ? 'C’est proche : les chances sont les mêmes.' : 'Cette fois le hasard a penché d’un côté. Recommence : avec les mêmes chances, ce n’est pas toujours le même qui gagne.');
      return t + ((v === 'A') === (par('A') > par('B')) && par('A') !== par('B') ? 'Comme prévu, ' + v + ' gagne plus souvent.' : 'Le hasard fait des surprises ! Recommence : avec beaucoup de tirages, ' + v + ' passe devant.');
    }
    if (K === 'de-egal') return n + ' lancers : chaque nombre sort à peu près autant. Plus on lance, plus les barres se ressemblent.';
    if (K === 'somme-plus') {
      m = d.exp.cats.map(function (x) { return par(x.cle); }); tete = plusGrand(m);
      return n + ' lancers. Le 7 est sorti ' + par(7) + ' fois. ' + (tete === 5 ? 'Il est en tête, comme prévu : les barres dessinent une montagne.' : 'Lance encore : avec beaucoup de lancers, le 7 passe en tête.');
    }
    if (K === 'juste') {
      v = d.options[d.bon].v; t = 'Lila : ' + par('A') + ' victoire' + s(par('A')) + '. Tom : ' + par('B') + '. ';
      if (v === 'pareil') return t + (proche(par('A'), par('B'), n) ? 'C’est proche : chacun a autant de chances.' : 'Cette fois le hasard a penché d’un côté. Rejoue : avec autant de chances, ce n’est pas toujours le même qui gagne.');
      return t + ((v === 'A') === (par('A') > par('B')) && par('A') !== par('B') ? 'Comme prévu, ' + (v === 'A' ? 'Lila' : 'Tom') + ' gagne plus souvent.' : 'Le hasard fait des surprises ! Rejoue : sur beaucoup de parties, ' + (v === 'A' ? 'Lila' : 'Tom') + ' passe devant.');
    }
    return '';
  }

  var H = {
    outils: { pris: pris, entre: entre, melange: melange, zeros: zeros, qcm: qcm, urne: urne },      // pour grands.js
    ACT: ACT, defis: defis, init: init, juge: juge, resoudre: resoudre, faux: faux, tirer: tirer, bilan: bilan, html: html, voix: voix, alea: alea,
    COUL: COUL, LOTS: LOTS, OBJETS: OBJETS, CATS: CATS, ENFANTS: ENFANTS, ITEMS: ITEMS, NOMBRES: NOMBRES, MOTS4: MOTS4,
    boiteDe: boiteDe, aideTri: aideTri, aPecher: aPecher, aideTours: aideTours, aideSuite: aideSuite, nomItem: nomItem, casesDe: casesDe, facons: facons,
    classe3: classe3, classe4: classe4, compare: compare, compte: compte, somme: somme, distincts: distincts, plusGrand: plusGrand, plusPetit: plusPetit, cap: cap
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = H; else racine.Hasard = H;
})(typeof window !== 'undefined' ? window : this);
