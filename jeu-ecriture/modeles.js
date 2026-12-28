// Mon cahier d'écriture : les gestes, les fiches et les pages. Les lettres elles-mêmes sont dans ../ecriture/cursive.js (à charger avant ; sinon, il se charge tout seul),
// partagées avec le module d'écriture que les autres jeux appellent. Même repère : la ligne est y = 0, un interligne vaut 100.
(function () {
  'use strict';
  // une page qui ne charge que ce fichier (jeu-films) : on fait venir les lettres d'abord, puis on revient, avant le script suivant
  if (!window.Cursive && typeof document !== 'undefined' && document.currentScript && document.readyState === 'loading' && !window.__cursiveDemandee) {
    var moi = document.currentScript.src; window.__cursiveDemandee = true;
    document.write('<script src="' + moi.replace(/jeu-ecriture\/modeles\.js.*$/, 'ecriture/cursive.js') + '"><\/script><script src="' + moi + '"><\/script>'); return;
  }
  var C = window.Cursive, PAS = C.PAS, traits = C.traits, boite = C.boite, decale = C.decale, regulier = C.regulier, mot = C.mot, capitale = C.capitale, capitales = C.capitales,
    CUR = C.CUR, CUR_ACC = C.CUR_ACC, MAJ = C.MAJ, MAJ_ACC = C.MAJ_ACC, CAPS = C.CAPS, CHIFFRES = C.CHIFFRES, SIGNES = C.SIGNES, SANS_ACCENT = C.SANS_ACCENT;
  function suite(n, f) { var s = []; for (var i = 0; i < n; i++) s.push(f(i)); return s; }

  // ====================================================================================================================
  // 4 ANS — les gestes qui préparent l'écriture, sur une bande de 1000 de large et 300 de haut, avec leur décor
  // ====================================================================================================================
  function spirale(cx, cy, r0, r1, tours) {   // du centre vers le dehors, en tournant comme un rond d'écolier
    var s = 'M', i, n = Math.round(tours * 48), a, r;
    for (i = 0; i <= n; i++) { a = -i / n * tours * 2 * Math.PI; r = r0 + (r1 - r0) * i / n; s += (i ? ' L' : '') + (cx + r * Math.cos(a)).toFixed(1) + ' ' + (cy + r * Math.sin(a)).toFixed(1); }
    return s;
  }
  var nuage = function (x, y, k) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + (k || 1) + ')"><path d="M-70 10a30 30 0 0 1 14-56a42 42 0 0 1 78-12a34 34 0 0 1 44 68z" fill="#e8eef7" stroke="#b9c6dc" stroke-width="4"/></g>'; };
  var fleur = function (x, c) { return '<g transform="translate(' + x + ' 0)"><path d="M0 0V-34" stroke="#4d9a5b" stroke-width="5"/><path d="M0 -12c-14 -2 -18 -12 -18 -12c12 -2 18 4 18 12z" fill="#6cbf6a"/><g fill="' + c + '"><circle cx="0" cy="-48" r="9"/><circle cx="12" cy="-38" r="9"/><circle cx="-12" cy="-38" r="9"/><circle cx="7" cy="-26" r="9"/><circle cx="-7" cy="-26" r="9"/></g><circle cx="0" cy="-37" r="7" fill="#f6c85f"/></g>'; };
  var GESTES = {
    pluie: { t: suite(6, function (i) { var x = 110 + i * 156; return 'M' + x + ' -262 L' + x + ' -24'; }).join(';'),
      d: function () { return suite(3, function (i) { return nuage(190 + i * 312, -300, 1.15); }).join('') + suite(6, function (i) { return '<ellipse cx="' + (110 + i * 156) + '" cy="-6" rx="38" ry="9" fill="#cfe3f5"/>'; }).join(''); } },
    herbe: { t: suite(8, function (i) { var x = 80 + i * 120; return 'M' + x + ' -150 L' + x + ' -8'; }).join(';'),
      d: function () { return '<path d="M20 0H980" stroke="#8a6a44" stroke-width="10" stroke-linecap="round"/>' + suite(8, function (i) { return '<path d="M' + (66 + i * 120) + ' -150l14 -26l14 26z" fill="#c98f52"/>'; }).join('') + '<path d="M30 -100H970M30 -50H970" stroke="#e6c79c" stroke-width="12" stroke-linecap="round" opacity=".7"/>'; } },
    rails: { t: suite(3, function (i) { var y = -250 + i * 105; return 'M70 ' + y + ' L930 ' + y; }).join(';'),
      d: function () { return suite(3, function (i) { var y = -250 + i * 105; return '<g transform="translate(34 ' + y + ')"><rect x="-26" y="-22" width="44" height="30" rx="8" fill="' + ['#e2574c', '#f0a024', '#3f8fd6'][i] + '"/><circle cx="-14" cy="12" r="8" fill="#39405c"/><circle cx="8" cy="12" r="8" fill="#39405c"/></g><g transform="translate(962 ' + y + ')"><path d="M-12 -30V16" stroke="#8a6a44" stroke-width="6"/><path d="M-12 -30h30l-8 10l8 10h-30z" fill="#5fb878"/></g>'; }).join(''); } },
    tricot: { t: suite(4, function (i) { var y = -264 + i * 76; return 'M' + (150 + (i % 2) * 40) + ' ' + y + ' L' + (810 + (i % 2) * 40) + ' ' + y; }).join(';'),
      d: function () { return '<rect x="110" y="-300" width="780" height="300" rx="46" fill="#fbe3d6" stroke="#eab59a" stroke-width="5"/><circle cx="60" cy="-60" r="46" fill="#e8776a"/><path d="M24 -80q36 -18 72 0M20 -56q40 -20 80 0" fill="none" stroke="#c9584c" stroke-width="5"/>'; } },
    toboggan: { t: suite(4, function (i) { var x = 60 + i * 235; return 'M' + x + ' -270 L' + (x + 170) + ' -20'; }).join(';'),
      d: function () { return suite(4, function (i) { var x = 60 + i * 235; return '<path d="M' + (x - 8) + ' -270V0M' + (x - 34) + ' -270V0M' + (x - 34) + ' -200h26M' + (x - 34) + ' -130h26M' + (x - 34) + ' -60h26" stroke="#c98f52" stroke-width="7" stroke-linecap="round"/><ellipse cx="' + (x + 190) + '" cy="-4" rx="34" ry="9" fill="#f3dfae"/>'; }).join(''); } },
    montagnes: { t: 'M40 -20 L170 -270 L300 -20 L430 -270 L560 -20 L690 -270 L820 -20 L950 -270',
      d: function () { return suite(4, function (i) { var x = 170 + i * 260; return '<path d="M' + (x - 150) + ' 0L' + x + ' -290L' + (x + 150) + ' 0z" fill="#dfe6f2"/><path d="M' + (x - 36) + ' -220L' + x + ' -290L' + (x + 36) + ' -220l-18 12l-18 -12l-18 12z" fill="#fff"/>'; }).join('') + '<circle cx="905" cy="-292" r="0" fill="none"/>'; } },
    bulles: { t: suite(3, function (i) { return 'E' + (180 + i * 320) + ' -150 120 125 -90 -450'; }).join(';'),
      d: function () { return suite(3, function (i) { var x = 180 + i * 320; return '<ellipse cx="' + x + '" cy="-150" rx="120" ry="125" fill="#e6f4fb"/><path d="M' + (x - 70) + ' -200q10 -40 50 -52" fill="none" stroke="#fff" stroke-width="12" stroke-linecap="round"/>'; }).join(''); } },
    ballons: { t: suite(4, function (i) { return 'E' + (130 + i * 245) + ' -190 88 95 -90 -450'; }).join(';'),
      d: function () { return suite(4, function (i) { var x = 130 + i * 245, c = ['#fbd5d1', '#fde7b8', '#d3ecd6', '#d6e3f8'][i]; return '<ellipse cx="' + x + '" cy="-190" rx="88" ry="95" fill="' + c + '"/><path d="M' + x + ' -95q-16 40 0 60t0 35" fill="none" stroke="#9aa3b8" stroke-width="4"/><path d="M' + (x - 9) + ' -88l9 -8l9 8z" fill="#9aa3b8"/>'; }).join(''); } },
    ponts: { t: 'M40 -20 ' + suite(4, function (i) { var x = 40 + i * 230; return 'C' + x + ' -330 ' + (x + 230) + ' -330 ' + (x + 230) + ' -20'; }).join(' '),
      d: function () { return '<path d="M0 -6q25 -14 50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0t50 0V10H0z" fill="#cfe3f5"/>' + suite(5, function (i) { return '<ellipse cx="' + (40 + i * 230) + '" cy="-12" rx="40" ry="16" fill="#9aa9b5"/><ellipse cx="' + (32 + i * 230) + '" cy="-17" rx="20" ry="6" fill="#b9c5cf"/>'; }).join(''); } },
    sauts: { t: 'M30 -20 ' + suite(6, function (i) { var x = 30 + i * 156; return 'C' + x + ' -200 ' + (x + 156) + ' -200 ' + (x + 156) + ' -20'; }).join(' '),
      d: function () { return suite(7, function (i) { return '<path d="M' + (30 + i * 156) + ' 0c-30 -4 -34 -22 -20 -30c14 8 34 8 40 0c14 8 10 26 -20 30z" fill="#7cc47f"/>'; }).join(''); } },
    vagues: { t: 'M30 -150 ' + suite(3, function (i) { var x = 30 + i * 310; return 'C' + (x + 60) + ' -320 ' + (x + 110) + ' -320 ' + (x + 155) + ' -150 C' + (x + 200) + ' 20 ' + (x + 250) + ' 20 ' + (x + 310) + ' -150'; }).join(' '),
      d: function () { return '<g transform="translate(500 -235)"><path d="M-62 0h124l-22 34h-80z" fill="#e2574c"/><path d="M0 0V-92" stroke="#8a6a44" stroke-width="6"/><path d="M6 -90l52 70H6z" fill="#fff" stroke="#c9d3e6" stroke-width="3"/></g><circle cx="900" cy="-270" r="34" fill="#f9d976"/>'; } },
    vaguelettes: { t: 'M30 -150 ' + suite(5, function (i) { var x = 30 + i * 188; return 'C' + (x + 36) + ' -250 ' + (x + 64) + ' -250 ' + (x + 94) + ' -150 C' + (x + 124) + ' -50 ' + (x + 152) + ' -50 ' + (x + 188) + ' -150'; }).join(' '),
      d: function () { return suite(3, function (i) { var x = 170 + i * 330; return '<g transform="translate(' + x + ' -20)"><path d="M-38 0c10 -30 50 -30 66 -6l22 -16v44l-22 -16c-16 24 -56 24 -66 -6z" fill="' + ['#f0a024', '#e2574c', '#3f8fd6'][i] + '"/><circle cx="-18" cy="-4" r="4" fill="#fff"/></g>'; }).join(''); } },
    boucles: { t: 'M20 -15 ' + suite(5, function (i) { var x = 20 + i * 190; return 'C' + (x + 80) + ' -20 ' + (x + 170) + ' -150 ' + (x + 170) + ' -215 C' + (x + 170) + ' -305 ' + (x + 70) + ' -305 ' + (x + 70) + ' -215 C' + (x + 70) + ' -110 ' + (x + 110) + ' -15 ' + (x + 190) + ' -15'; }).join(' '),
      d: function () { return '<g transform="translate(962 -150)"><path d="M-30 30l44 -64l30 24z" fill="#3f8fd6"/><path d="M-30 30l30 -8l-6 -18z" fill="#2a6cab"/></g>' + nuage(120, -280, 0.7) + nuage(640, -292, 0.6); } },
    laine: { t: 'M20 -10 ' + suite(7, function (i) { var x = 20 + i * 136; return 'C' + (x + 58) + ' -14 ' + (x + 122) + ' -100 ' + (x + 122) + ' -150 C' + (x + 122) + ' -215 ' + (x + 50) + ' -215 ' + (x + 50) + ' -150 C' + (x + 50) + ' -76 ' + (x + 80) + ' -10 ' + (x + 136) + ' -10'; }).join(' '),
      d: function () { return '<circle cx="-4" cy="-40" r="0"/><g transform="translate(940 -250)"><circle r="44" fill="#e8776a"/><path d="M-36 -20q36 -18 72 0M-40 4q40 -20 80 0M-30 26q30 -14 60 0" fill="none" stroke="#c9584c" stroke-width="5"/></g>'; } },
    coupes: { t: 'M40 -280 ' + suite(4, function (i) { var x = 40 + i * 230; return 'C' + x + ' 30 ' + (x + 230) + ' 30 ' + (x + 230) + ' -280'; }).join(' '),
      d: function () { return '<path d="M20 -288H980" stroke="#8a6a44" stroke-width="6" stroke-linecap="round"/>' + suite(4, function (i) { var x = 155 + i * 230; return '<path d="M' + (x - 26) + ' -40l26 46l26 -46z" fill="' + ['#e2574c', '#f0a024', '#5fb878', '#3f8fd6'][i] + '" opacity=".55" transform="translate(0 -30)"/>'; }).join(''); } },
    bols: { t: suite(4, function (i) { var x = 50 + i * 240; return 'M' + x + ' -200 C' + x + ' 20 ' + (x + 180) + ' 20 ' + (x + 180) + ' -200'; }).join(';'),
      d: function () { return suite(4, function (i) { var x = 140 + i * 240; return '<path d="M' + (x - 90) + ' -200h180" stroke="#c9d3e6" stroke-width="8" stroke-linecap="round"/><path d="M' + (x - 20) + ' -232q-14 -22 0 -40M' + (x + 20) + ' -232q-14 -22 0 -40" fill="none" stroke="#d5dceb" stroke-width="6" stroke-linecap="round"/><ellipse cx="' + x + '" cy="-2" rx="50" ry="8" fill="#e6ebf5"/>'; }).join(''); } },
    escargot: { t: spirale(520, -150, 6, 140, 2.75),
      d: function () { return '<path d="M250 0c-30 0 -44 -20 -30 -50l30 -62c10 -22 44 -12 36 14l-14 44h400c40 0 70 20 96 54z" fill="#f3c9a0"/><path d="M262 -108l-22 -52M286 -104l6 -56" stroke="#d9a877" stroke-width="7" stroke-linecap="round"/><circle cx="240" cy="-164" r="9" fill="#39405c"/><circle cx="292" cy="-164" r="9" fill="#39405c"/><circle cx="520" cy="-150" r="150" fill="#fbe9c8"/>'; } },
    tourbillons: { t: spirale(250, -150, 5, 125, 2.25) + ';' + spirale(740, -150, 5, 125, 2.25),
      d: function () { return '<circle cx="250" cy="-150" r="134" fill="#fde2e6"/><circle cx="740" cy="-150" r="134" fill="#dff0e0"/><path d="M250 -16V0M740 -16V0" stroke="#c98f52" stroke-width="12" stroke-linecap="round"/>'; } }
  };

  // ---------- une fiche : ce qu'on écrit sur une ligne du cahier ----------
  function centre(tr) { var b = boite(tr); return { tr: tr.map(function (t) { return decale(t, -b.x0); }), b: b }; }
  function fiche(genre, id, nom, dit, extra) {
    var f = { id: genre + ':' + id, genre: genre, txt: id, nom: nom || id, dit: dit || '' }, c, m, k;
    if (genre === 'geste') {
      f.traits = traits(GESTES[id].t).map(function (p) { return { pts: p, g: 'fil' }; }); f.l = GESTES[id].l || 1000; f.haut = -300; f.bas = 0; f.decor = GESTES[id].d(); f.libre = id !== 'montagnes';
    } else if (genre === 'chiffre' || genre === 'cap') {
      c = centre(genre === 'chiffre' ? traits(CHIFFRES[id]) : capitale(id));
      f.traits = c.tr.map(function (p) { return { pts: p, g: 'fil' }; }); f.l = c.b.x1 - c.b.x0; f.haut = Math.min(-300, c.b.y0); f.bas = Math.max(0, c.b.y1);
    } else if (genre === 'caps') {
      m = capitales(id); f.traits = m.traits; f.lettres = m.lettres; f.l = m.l; f.haut = m.haut; f.bas = m.bas;
    } else {                             // cursive : lettre, majuscule, syllabe, mot, phrase, dictée
      m = mot(id); f.traits = m.traits; f.lettres = m.lettres; f.l = m.l; f.haut = m.haut; f.bas = m.bas;
    }
    for (k in (extra || {})) f[k] = extra[k];
    return f;
  }
  function serie(genre, liste, extra) { return liste.map(function (x) { return typeof x === 'string' ? fiche(genre, x, '', '', extra) : fiche(genre, x[0], x[1], x[2], extra); }); }

  var TROIS = ['pointille', 'cote', 'memoire'], DEUX = ['pointille', 'cote'];
  // Du plus simple au plus difficile ; tout est gardé par identifiant, l'ordre peut changer sans rien perdre.
  // 4 ans : les gestes, les capitales en bâtons, puis les chiffres ; sur les pointillés puis à côté, jamais de mémoire (c'est pour l'école élémentaire).
  // 7 ans : les lettres, les liaisons, les syllabes et les mots en minuscules, puis seulement les majuscules, le prénom, les phrases et la dictée.
  var ETAPES = {
    '4': [
      { id: 'verticaux', titre: 'Les traits debout', sous: 'De haut en bas', phases: ['pointille'], fiches: serie('geste', [['pluie', 'La pluie', 'La pluie tombe du nuage. Trace de haut en bas.'], ['herbe', 'La barrière', 'Plante les piquets de la barrière. De haut en bas.']]) },
      { id: 'horizontaux', titre: 'Les traits couchés', sous: 'De gauche à droite', phases: ['pointille'], fiches: serie('geste', [['rails', 'Les petites voitures', 'Les petites voitures roulent jusqu’au drapeau. Trace de gauche à droite.'], ['tricot', 'Les rayures du pull', 'Dessine les rayures du pull. De gauche à droite.']]) },
      { id: 'obliques', titre: 'Les traits penchés', sous: 'Ça glisse !', phases: ['pointille'], fiches: serie('geste', [['toboggan', 'Les toboggans', 'Glisse sur les toboggans. Pars d’en haut.'], ['montagnes', 'Les montagnes', 'Monte et descends les montagnes, sans lever le doigt.']]) },
      { id: 'ronds', titre: 'Les ronds', sous: 'On tourne vers la gauche', phases: ['pointille'], fiches: serie('geste', [['bulles', 'Les bulles', 'Fais le tour des bulles. Pars d’en haut et tourne vers la gauche.'], ['ballons', 'Les ballons', 'Fais le tour des ballons. Pars d’en haut et tourne vers la gauche.']]) },
      { id: 'ponts', titre: 'Les ponts', sous: 'On saute par-dessus', phases: ['pointille'], fiches: serie('geste', [['ponts', 'Les grands ponts', 'Saute de pierre en pierre par-dessus la rivière.'], ['sauts', 'Les sauts de grenouille', 'Saute comme la grenouille, de nénuphar en nénuphar.']]) },
      { id: 'vagues', titre: 'Les vagues', sous: 'Ça monte et ça descend', phases: ['pointille'], fiches: serie('geste', [['vagues', 'Les grandes vagues', 'Dessine les grandes vagues de la mer.'], ['vaguelettes', 'Les petites vagues', 'Dessine les petites vagues pour les poissons.']]) },
      { id: 'boucles', titre: 'Les boucles', sous: 'Ça monte et ça tourne', phases: ['pointille'], fiches: serie('geste', [['boucles', 'Les loopings', 'L’avion fait des loopings. Monte, tourne, et redescends.'], ['laine', 'Le fil de laine', 'Déroule le fil de laine en faisant des boucles.']]) },
      { id: 'coupes', titre: 'Les coupes', sous: 'On plonge dessous', phases: ['pointille'], fiches: serie('geste', [['coupes', 'La guirlande', 'Accroche la guirlande. Descends, puis remonte.'], ['bols', 'Les bols', 'Dessine les bols. Descends, puis remonte.']]) },
      { id: 'spirales', titre: 'Les spirales', sous: 'Comme l’escargot', phases: ['pointille'], fiches: serie('geste', [['escargot', 'L’escargot', 'Dessine la coquille de l’escargot. Pars du milieu et tourne, tourne.'], ['tourbillons', 'Les sucettes', 'Dessine les sucettes. Pars du milieu et tourne.']]) },
      { id: 'cap1', titre: 'Les lettres droites', sous: 'I L T H E F', phases: DEUX, fiches: serie('cap', ['I', 'L', 'T', 'H', 'E', 'F']) },
      { id: 'cap2', titre: 'Les lettres penchées', sous: 'A V N M', phases: DEUX, fiches: serie('cap', ['A', 'V', 'N', 'M']) },
      { id: 'cap3', titre: 'Les lettres en zigzag', sous: 'W X Y Z K', phases: DEUX, fiches: serie('cap', ['W', 'X', 'Y', 'Z', 'K']) },
      { id: 'cap4', titre: 'Les lettres rondes', sous: 'O C G Q', phases: DEUX, fiches: serie('cap', ['O', 'C', 'G', 'Q']) },
      { id: 'cap5', titre: 'Les lettres à ventre', sous: 'D P B R', phases: DEUX, fiches: serie('cap', ['D', 'P', 'B', 'R']) },
      { id: 'cap6', titre: 'Les lettres qui tournent', sous: 'U J S', phases: DEUX, fiches: serie('cap', ['U', 'J', 'S']) },
      { id: 'chiffres1', titre: 'Les chiffres 0 1 2 3 4', sous: 'Dans le bon sens', phases: DEUX, fiches: serie('chiffre', ['0', '1', '2', '3', '4']) },
      { id: 'chiffres2', titre: 'Les chiffres 5 6 7 8 9', sous: 'Dans le bon sens', phases: DEUX, fiches: serie('chiffre', ['5', '6', '7', '8', '9']) },
      { id: 'prenom', titre: 'Mon prénom', sous: 'En grandes lettres', phases: ['pointille', 'cote'], prenom: true, fiches: [] }
    ],
    '7': [
      { id: 'coupes', titre: 'Les coupes', sous: 'i u t', phases: TROIS, fiches: serie('cur', ['i', 'u', 't']) },
      { id: 'boucles', titre: 'Les boucles', sous: 'e l b h k f', phases: TROIS, fiches: serie('cur', ['e', 'l', 'b', 'h', 'k', 'f']) },
      { id: 'ronds', titre: 'Les ronds', sous: 'c o a d q g', phases: TROIS, fiches: serie('cur', ['c', 'o', 'a', 'd', 'q', 'g']) },
      { id: 'ponts', titre: 'Les ponts', sous: 'm n p', phases: TROIS, fiches: serie('cur', ['n', 'm', 'p']) },
      { id: 'autres1', titre: 'Quatre petites lettres', sous: 'r s v w', phases: TROIS, fiches: serie('cur', ['r', 's', 'v', 'w']) },
      { id: 'autres2', titre: 'Les jambages et le x', sous: 'j y z x', phases: TROIS, fiches: serie('cur', ['j', 'y', 'z', 'x']) },
      { id: 'liaisons1', titre: 'Les liaisons du bas', sous: 'le il un ma ti de', phases: TROIS, fiches: serie('cur', ['le', 'il', 'un', 'ma', 'ti', 'de']) },
      { id: 'liaisons2', titre: 'Les liaisons du haut', sous: 'après o, v, w, b', phases: TROIS, fiches: serie('cur', ['ou', 'on', 'oi', 've', ['vr', '', 'Les lettres v et r, attachées.'], ['br', '', 'Les lettres b et r, attachées.'], ['bl', '', 'Les lettres b et l, attachées.'], 'wa']) },
      { id: 'accents', titre: 'Accents, tréma, cédille', sous: 'é è ê à ù ç î ë', phases: TROIS, fiches: serie('cur', [['é', '', 'La lettre e, accent aigu.'], ['è', '', 'La lettre e, accent grave.'], ['ê', '', 'La lettre e, accent circonflexe.'], ['à', '', 'La lettre a, accent grave.'], ['ù', '', 'La lettre u, accent grave.'], ['ç', '', 'La lettre c, cédille.'], ['î', '', 'La lettre i, accent circonflexe.'], ['ë', '', 'La lettre e, tréma.']]) },
      { id: 'syllabes', titre: 'Les syllabes', sous: 'la mi ro tu che pou', phases: ['pointille', 'cote'], fiches: serie('cur', ['la', 'mi', 'ro', 'tu', 'che', 'pou']) },
      { id: 'mots1', titre: 'Petits mots', sous: 'lune ami papa chat vélo', phases: ['pointille', 'cote'], fiches: serie('cur', ['lune', 'ami', 'papa', 'chat', 'vélo']) },
      { id: 'mots2', titre: 'Mots plus longs', sous: 'école livre maman forêt garçon', phases: ['pointille', 'cote'], fiches: serie('cur', ['école', 'livre', 'maman', 'forêt', 'garçon']) },
      { id: 'maj1', titre: 'Les majuscules (1)', sous: 'L M N A C E', phases: TROIS, fiches: serie('cur', ['L', 'M', 'N', 'A', 'C', 'E']) },
      { id: 'maj2', titre: 'Les majuscules (2)', sous: 'I J P B R S', phases: TROIS, fiches: serie('cur', ['I', 'J', 'P', 'B', 'R', 'S']) },
      { id: 'prenom', titre: 'Mon prénom', sous: 'Avec sa majuscule', phases: ['pointille', 'cote', 'memoire'], prenom: true, fiches: [] },
      { id: 'phrases', titre: 'Les phrases', sous: 'Une majuscule, un point', phases: ['cote'], fiches: serie('cur', ['Le chat dort.', 'Papa lit.', 'Il a un vélo.', 'Marie rame.']) },
      { id: 'dictee', titre: 'La dictée', sous: 'Écoute, puis écris', phases: ['dictee'], fiches: serie('cur', ['ami', 'lune', 'vélo', 'papa', 'école', 'chat']) }
    ]
  };

  // le niveau où chaque page s'apprend d'habitude (pour Joueurs.avance) ; il se lit comme un âge
  var NIVEAUX = {
    '4': [3.5, 3.6, 3.8, 4, 4, 4.2, 4.3, 4.4, 4.5, 4.6, 4.8, 5, 5, 5.2, 5.3, 5.4, 5.6, 5.8],
    '7': [6, 6, 6.2, 6.3, 6.4, 6.5, 6.7, 6.8, 7, 7, 7, 7.2, 7.4, 7.5, 7.6, 7.7, 7.8]
  };

  window.Modeles = { PAS: PAS, ETAPES: ETAPES, NIVEAUX: NIVEAUX, SIGNES: SIGNES, serie: serie, fiche: fiche, mot: mot, capitale: capitale, capitales: capitales, MAJ_ACC: MAJ_ACC, CUR_ACC: CUR_ACC, boite: boite, regulier: regulier, CUR: CUR, MAJ: MAJ, CAPS: CAPS, CHIFFRES: CHIFFRES, GESTES: GESTES, SANS_ACCENT: SANS_ACCENT };
})();
