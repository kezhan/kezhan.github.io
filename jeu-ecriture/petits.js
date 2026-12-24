// Mon cahier d'écriture : les toutes premières pages. Un seul geste à la fois, très grand, sur les pointillés ; tout est dit.
// Leurs réussites sont gardées à part (fait[3]) : les vraies pages d'après attendent, toutes neuves.
(function () {
  'use strict';
  var M = window.Modeles, G = M.GESTES, UN = ['pointille'];
  var sol = '<path d="M10 0H450" stroke="#7cc47f" stroke-width="12" stroke-linecap="round"/>';
  function geste(id, t, d) { G[id] = { t: t, d: function () { return d; }, l: 460 }; }
  geste('pomme1', 'M230 -240 L230 -30', '<path d="M60 -250C40 -320 150 -345 230 -318C310 -345 420 -320 400 -250C330 -228 130 -228 60 -250z" fill="#8ccf8a"/>' + sol + '<path d="M170 -14h120l-14 26h-92z" fill="#d9a35c"/>');
  geste('goutte1', 'M230 -205 L230 -25', '<path d="M130 -222a40 40 0 0 1 20 -72a56 56 0 0 1 104 -10a44 44 0 0 1 66 82z" fill="#e8eef7" stroke="#b9c6dc" stroke-width="4"/><ellipse cx="230" cy="-4" rx="70" ry="13" fill="#cfe3f5"/>');
  geste('auto1', 'M80 -140 L370 -140', '<path d="M10 -112H450" stroke="#c9cfdc" stroke-width="10" stroke-linecap="round"/><g transform="translate(40 -150)"><rect x="-36" y="-26" width="62" height="38" rx="10" fill="#e2574c"/><circle cx="-20" cy="16" r="11" fill="#39405c"/><circle cx="10" cy="16" r="11" fill="#39405c"/></g><path d="M396 -112V-190L446 -230L446 -112z" fill="#f2c75c"/>');
  geste('train1', 'M90 -140 L370 -140', '<path d="M10 -104H450" stroke="#8a6a44" stroke-width="8" stroke-linecap="round" stroke-dasharray="26 14"/><g transform="translate(46 -146)"><rect x="-40" y="-20" width="70" height="34" rx="6" fill="#3f8fd6"/><rect x="-40" y="-46" width="32" height="30" rx="5" fill="#2a6cab"/><circle cx="-24" cy="20" r="12" fill="#39405c"/><circle cx="14" cy="20" r="12" fill="#39405c"/></g><path d="M400 -104V-200" stroke="#8a6a44" stroke-width="8"/><circle cx="400" cy="-214" r="20" fill="#5fb878"/>');
  geste('glisse1', 'M90 -260 L360 -30', sol + '<path d="M78 -262V0M34 -262V0M34 -200h44M34 -135h44M34 -70h44" stroke="#c98f52" stroke-width="9" stroke-linecap="round"/><ellipse cx="392" cy="-6" rx="46" ry="12" fill="#f3dfae"/>');
  geste('luge1', 'M70 -196 L380 -48', '<path d="M0 -226L460 -8V10H0z" fill="#dfe6f2"/><path d="M420 -12v-92" stroke="#8a6a44" stroke-width="10"/><path d="M420 -170l40 70h-80z" fill="#5fb878"/>');
  geste('rond1', 'E230 -150 118 118 -90 -450', '<circle cx="230" cy="-150" r="118" fill="#fde7b8"/><path d="M230 -300v-2M348 -270l14 -14M112 -270l-14 -14M348 -30l14 14M112 -30l-14 14M384 -150h22M76 -150h-22" stroke="#f6c453" stroke-width="12" stroke-linecap="round"/>');
  geste('ballon1', 'E230 -170 110 118 -90 -450', '<ellipse cx="230" cy="-170" rx="110" ry="118" fill="#fbd5d1"/><path d="M230 -50q-16 26 0 36t0 20" fill="none" stroke="#9aa3b8" stroke-width="6"/>');
  geste('saut1', 'M70 -30 C70 -340 390 -340 390 -30', '<ellipse cx="70" cy="-6" rx="60" ry="14" fill="#7cc47f"/><ellipse cx="390" cy="-6" rx="60" ry="14" fill="#7cc47f"/><path d="M140 0q15 -12 30 0t30 0t30 0t30 0t30 0t30 0" fill="none" stroke="#b9d6ee" stroke-width="8"/>');
  geste('arc1', 'E230 -20 208 236 180 360', '<path d="M8 -20a222 250 0 0 1 444 0h-28a194 222 0 0 0 -388 0z" fill="#d6e3f8"/><path d="M80 -20a150 170 0 0 1 300 0h-28a122 142 0 0 0 -244 0z" fill="#fbd5d1"/>');
  geste('vague1', 'M40 -150 C100 -320 170 -320 230 -150 C290 20 360 20 420 -150', '<path d="M0 -12q28 -16 56 0t56 0t56 0t56 0t56 0t56 0t56 0t56 0V10H0z" fill="#cfe3f5"/><circle cx="400" cy="-272" r="30" fill="#f9d976"/>');
  geste('serpent1', 'M50 -110 C110 -300 170 -300 230 -150 C290 0 350 0 410 -190', sol + '<g transform="translate(424 -214)"><circle r="26" fill="#5fb878"/><circle cx="6" cy="-8" r="5" fill="#39405c"/></g>');

  M.ETAPES['3'] = [
    { id: 'tombe', titre: 'Ça tombe !', sous: 'De haut en bas', phases: UN, fiches: M.serie('geste', [['pomme1', 'La pomme', 'La pomme tombe dans le panier. Glisse ton doigt de haut en bas.'], ['goutte1', 'La goutte', 'Plouf ! La goutte tombe du nuage. Descends jusqu’en bas.']]) },
    { id: 'roule', titre: 'Ça roule !', sous: 'Jusqu’au bout de la route', phases: UN, fiches: M.serie('geste', [['auto1', 'La voiture', 'Vroum ! La voiture rentre à la maison. Suis la route.'], ['train1', 'Le train', 'Tchou tchou ! Le train roule jusqu’au feu vert.']]) },
    { id: 'glisse', titre: 'Ça glisse !', sous: 'D’en haut jusqu’en bas', phases: UN, fiches: M.serie('geste', [['glisse1', 'Le toboggan', 'Glisse sur le toboggan. Pars d’en haut.'], ['luge1', 'La luge', 'Descends la pente en luge, jusqu’au sapin.']]) },
    { id: 'saute', titre: 'Hop, on saute !', sous: 'Ça monte et ça descend', phases: UN, fiches: M.serie('geste', [['saut1', 'La grenouille', 'Hop ! La grenouille saute sur l’autre feuille.'], ['arc1', 'L’arc-en-ciel', 'Dessine l’arc-en-ciel. Monte, puis redescends.']]) },
    { id: 'tourne', titre: 'Ça tourne !', sous: 'Le tour du rond', phases: UN, fiches: M.serie('geste', [['rond1', 'Le soleil', 'Fais le tour du soleil. Pars du point vert.'], ['ballon1', 'Le ballon', 'Fais le tour du ballon. Pars du point vert.']]) },
    { id: 'ondule', titre: 'Ça ondule !', sous: 'Une vague, un serpent', phases: UN, fiches: M.serie('geste', [['vague1', 'La vague', 'Dessine la vague. Ça monte, et ça descend.'], ['serpent1', 'Le serpent', 'Ssss ! Dessine le serpent jusqu’à sa tête.']]) }
  ];
  M.NIVEAUX['3'] = [3, 3, 3, 3.2, 3.3, 3.4];
})();
