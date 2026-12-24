// Les défis du royaume, par âge, regroupés en étapes. Les plateaux se lisent de haut en bas :
// majuscules = pièces blanches (K roi, Q dame, R tour, B fou, N cavalier, P pion), minuscules = noires, # rocher, * étoile.
// Types : trouve (reconnaître une pièce parmi des cartes), solo (une ou plusieurs pièces blanches jouent seules : but etoiles / captures / promotion),
// danger (toucher les pièces attaquées), gratuit (prendre la pièce non protégée), echec, sortir, mat, partie.
// node verifier.js rejoue tout avec le moteur.
(function (racine) {
  'use strict';
  var E = typeof require !== 'undefined' && typeof module !== 'undefined' ? require('./moteur.js') : racine.Echecs;

  var NOMS = { K: 'le roi', Q: 'la dame', R: 'la tour', B: 'le fou', N: 'le cavalier', P: 'le pion' };
  // à quoi on reconnaît chaque pièce (dit quand l'enfant en confond deux)
  var ALLURE = {
    K: 'Le roi porte une couronne avec une croix.',
    Q: 'La dame porte une couronne avec des perles.',
    R: 'La tour ressemble à un château.',
    B: 'Le fou a un chapeau pointu.',
    N: 'Le cavalier a une tête de cheval.',
    P: 'Le pion est le plus petit, avec une tête toute ronde.'
  };
  var REGLES = {
    K: 'Le roi avance d’une seule case, dans tous les sens.',
    Q: 'La dame va tout droit ou en diagonale, aussi loin qu’elle veut.',
    R: 'La tour va tout droit : en avant, en arrière ou sur les côtés.',
    B: 'Le fou glisse en diagonale, toujours sur la même couleur.',
    N: 'Le cavalier saute en « L » : deux cases tout droit, puis une sur le côté.',
    P: 'Le pion avance tout droit d’une case, et capture en diagonale.'
  };

  var D = { NOMS: NOMS, REGLES: REGLES, ALLURE: ALLURE };

  D.etapes = {
    4: [
      { nom: 'La tour', piece: 'R', de: 0, a: 3 },
      { nom: 'Le fou', piece: 'B', de: 4, a: 7 },
      { nom: 'Le roi', piece: 'K', de: 8, a: 11 }
    ],
    7: [
      { nom: 'Les pièces', piece: 'N', de: 0, a: 3 },
      { nom: 'Le pion et la prise', piece: 'P', de: 4, a: 7 },
      { nom: 'Danger et échec', piece: 'B', de: 8, a: 10 },
      { nom: 'Échec et mat', piece: 'Q', de: 11, a: 15 },
      { nom: 'La grande partie', piece: 'K', de: 16, a: 16 }
    ]
  };

  // Chaque défi laisse une phrase à retenir (retiens), montrée et lue sur le carton de réussite.
  // plateaux : plusieurs départs possibles, tirés au hasard (et retournés gauche-droite une fois sur deux) : d'une
  // visite à l'autre, l'exercice n'est pas toujours le même. {n} dans un texte = le nombre d'étoiles du plateau.
  D[4] = [
    { type: 'trouve', titre: 'Qui est qui ?', parmi: ['K', 'R', 'B'], fois: 2, choix: 3,
      retiens: 'Le roi porte une couronne avec une croix. La tour ressemble à un château. Le fou a un chapeau pointu.' },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'La tour va tout droit. Touche les étoiles qui bougent, ou les ronds !',
      retiens: 'La tour va tout droit : en avant, en arrière ou sur les côtés.',
      plateaux: [['...*', '....', '....', 'R..*'], ['*..*', '....', '....', 'R...'], ['*...', '....', '....', 'R..*']] },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'Attrape les trois étoiles avec la tour !',
      retiens: 'La tour va aussi loin qu’elle veut, mais toujours tout droit.',
      plateaux: [['*..*', '....', '.*..', 'R...'], ['..*.', '*...', '....', 'R..*'], ['.*.*', '....', '....', 'R.*.']] },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'La tour ne saute pas par-dessus les rochers. Attrape les étoiles !',
      retiens: 'La tour ne saute jamais par-dessus un obstacle.',
      plateaux: [['*.#.*', '..#..', '.....', '..#..', 'R.#.*'], ['*...*', '.....', '##.##', '.....', 'R...*']] },
    { type: 'trouve', titre: 'Qui est qui ?', parmi: ['Q', 'N', 'P'], autres: ['K', 'R', 'B'], fois: 2, choix: 3,
      retiens: 'La dame porte une couronne avec des perles. Le cavalier a une tête de cheval. Le pion est le plus petit.' },
    { type: 'solo', but: 'etoiles', piece: 'B', titre: 'Le fou', dit: 'Le fou glisse en diagonale. Attrape les étoiles !',
      retiens: 'Le fou glisse en diagonale, aussi loin qu’il veut.',
      plateaux: [['...*', '*...', '....', 'B...'], ['.*.*', '....', '....', 'B...'], ['...*', '....', '....', 'B.*.']] },
    { type: 'solo', but: 'etoiles', piece: 'B', titre: 'Le fou', dit: 'Attrape les trois étoiles avec le fou !',
      retiens: 'Le fou reste toujours sur des cases de la même couleur.',
      plateaux: [['*...*', '.....', '.....', '.....', 'B...*'], ['..*..', '.....', '*...*', '.....', 'B....']] },
    { type: 'solo', but: 'etoiles', piece: 'B', titre: 'Le fou', dit: 'Le fou ne saute pas par-dessus les rochers. Attrape les étoiles !',
      retiens: 'Le fou non plus ne saute pas par-dessus un obstacle.',
      plateaux: [['..*..', '.#...', '*...*', '...#.', '..B..'], ['..*..', '.#...', '....*', '.....', '*.B..']] },
    { type: 'solo', but: 'etoiles', piece: 'K', titre: 'Le roi', dit: 'Le roi avance d’une seule case. Attrape les étoiles !',
      retiens: 'Le roi avance d’une seule case, dans tous les sens.',
      plateaux: [['..*.', '....', '.*..', 'K...'], ['...*', '.*..', '....', 'K...'], ['.*..', '....', '..*.', 'K...']] },
    { type: 'solo', but: 'etoiles', piece: 'K', titre: 'Le roi', dit: 'Fais le tour des rochers avec le roi !',
      retiens: 'Le roi est lent : une case à la fois. C’est pour cela qu’il faut bien le protéger.',
      plateaux: [['..#.*', '..#..', '*.#..', '.....', 'K.#*.'], ['*.#.*', '..#..', '..#..', '.....', 'K.#..']] },
    { type: 'trouve', titre: 'Qui est qui ?', parmi: ['K', 'Q', 'R', 'B', 'N', 'P'], fois: 1, choix: 4,
      retiens: 'Il y a six sortes de pièces : le roi, la dame, la tour, le fou, le cavalier et le pion.' },
    { type: 'solo', but: 'etoiles', piece: 'K', titre: 'Tous ensemble', dit: 'La tour, le fou et le roi jouent ensemble. Attrape toutes les étoiles !',
      retiens: 'La tour va tout droit, le fou en diagonale, le roi d’une seule case.',
      plateaux: [['*....*', '......', '..#...', '*.....', '......', 'R.B.K*'], ['*.....', '.....*', '..#...', '......', '*.....', 'R.B.K*']] }
  ];

  D[7] = [
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour et le fou', max: 8,
      texte: 'La tour va tout droit, le fou en diagonale. Ramasse les {n} étoiles en 8 coups au plus.',
      retiens: 'La tour va tout droit, le fou en diagonale. Aucun des deux ne saute par-dessus un obstacle.',
      plateau: ['*...#*', '......', '..#...', '.....*', '*.....', 'R..B.*'] },
    { type: 'solo', but: 'etoiles', piece: 'Q', titre: 'La dame', max: 7,
      texte: 'La dame va tout droit ET en diagonale. Ramasse les {n} étoiles en 7 coups au plus.',
      retiens: 'La dame réunit la tour et le fou : tout droit ou en diagonale, aussi loin qu’elle veut. C’est la pièce la plus forte.',
      plateau: ['*....*', '..#...', '....*.', '.#....', '......', 'Q...*.'] },
    { type: 'solo', but: 'etoiles', piece: 'N', titre: 'Le cavalier', max: 5,
      texte: 'Le cavalier saute en « L » : deux cases tout droit, puis une sur le côté. Ramasse les {n} étoiles en 5 sauts au plus.',
      retiens: 'Le cavalier saute en « L » : deux cases tout droit, puis une sur le côté.',
      plateaux: [['.*...', '...*.', '.....', '..*..', 'N....'], ['...*.', '.*...', '.....', '..*..', 'N....']] },
    { type: 'solo', but: 'etoiles', piece: 'N', titre: 'Le cavalier sauteur', max: 6,
      texte: 'Le cavalier est le seul à sauter par-dessus les obstacles. Ramasse les {n} étoiles en 6 sauts au plus.',
      retiens: 'Le cavalier est la seule pièce qui saute par-dessus les autres. À chaque saut, il change de couleur de case.',
      plateau: ['......', '.....*', '..#*..', '.*#.*.', '......', 'N..#..'] },
    { type: 'solo', but: 'promotion', piece: 'P', titre: 'Le pion',
      texte: 'Le pion avance tout droit, mais il capture en diagonale. Emmène-le tout en haut : il sera promu !',
      retiens: 'Le pion avance tout droit et capture en diagonale. Arrivé au bout du plateau, il est promu : il devient une dame, une tour, un fou ou un cavalier.',
      plateau: ['......', '..nb..', '......', '..pr..', '......', '..P...'] },
    { type: 'solo', but: 'promotion', piece: 'P', titre: 'Le chemin du pion',
      texte: 'Un pion ne recule jamais : choisis bien ton chemin pour arriver tout en haut.',
      retiens: 'Un pion ne recule jamais, et une pièce devant lui le bloque. Dans une vraie partie, il peut avancer de deux cases à son premier coup.',
      plateau: ['...n..', '..r.b.', '......', '.p.p..', '......', '..P...'] },
    { type: 'solo', but: 'captures', piece: 'N', titre: 'La prise', max: 5,
      texte: 'Pour capturer, une pièce prend la place de l’autre. Capture les 3 pions en 5 sauts de cavalier au plus.',
      retiens: 'Pour capturer, une pièce prend la place de la pièce adverse, qui quitte le plateau.',
      plateau: ['...p..', '......', '....p.', '..p...', '......', '.N....'] },
    { type: 'gratuit', piece: 'K', titre: 'Protégée ou pas ?',
      texte: 'Parmi les pièces noires que tu peux capturer, une seule n’est protégée par personne. Capture-la !',
      retiens: 'Avant de capturer, regarde si la pièce est protégée : sinon tu perds la tienne juste après.', manches: [
        { plateaux: [['......', '.p.r..', 'b...p.', '.....n', '......', '...Q..'], ['......', 'n.....', '.p...p', '.bQ.r.', '......', '......'], ['......', '...p..', 'p..r..', '.Qb...', '......', '......']] },
        { plateaux: [['n.....', '......', '....p.', 'R..b..', '......', 'p.....'], ['...rb.', '......', '...n..', 'p..R.p', '......', '......']] }] },
    { type: 'danger', piece: 'K', titre: 'En danger !',
      texte: 'Touche chaque pièce blanche qu’une pièce noire pourrait capturer.',
      retiens: 'Avant chaque coup, demande-toi : quelles pièces l’adversaire peut-il capturer ?', manches: [
        { plateaux: [['......', '.n....', '......', 'R...B.', '......', '..N...'], ['.b..r.', '......', 'P.....', 'N.....', '....B.', 'R.....'], ['..n...', '......', '..QB..', '.r....', '..R...', 'N.....']] },
        { plateaux: [['..r...', '......', '.....b', '..N...', '...B.P', 'R.....'], ['......', '.nP...', '....N.', '..Q..p', '....R.', '......'], ['......', '......', '.Q....', 'bn..BP', '...N..', '......']] },
        { plateaux: [['......', '......', '..p...', '..RQ..', '......', 'N.....'], ['...q..', '......', '...Pp.', '......', '...R..', 'B.N...']] }] },
    { type: 'echec', piece: 'K', titre: 'Échec au roi !',
      texte: 'Mets le roi noir en échec : joue une pièce qui l’attaque.',
      retiens: 'Échec : une pièce attaque le roi adverse. Il doit être sauvé tout de suite.', manches: [
        { plateaux: [['...k..', '......', '......', '......', 'R.....', '..K...'], ['......', '...k.p', '......', '......', '.R....', '.....K']] },
        { plateaux: [['....k.', '......', '......', '.N....', '......', 'K.....'], ['......', '..k...', '.....N', '......', '..K...', '......']] },
        { plateaux: [['k.....', '......', '......', '.....B', '......', 'K.....'], ['.k....', '......', '.....B', '......', '...K..', '......']] }] },
    { type: 'sortir', piece: 'K', titre: 'Sauve ton roi',
      texte: 'Ton roi est en échec ! Il y a trois façons de le sauver : fuir, capturer l’attaquant, ou mettre une pièce entre les deux.',
      retiens: 'Trois façons de parer un échec : fuir avec le roi, capturer l’attaquant, ou faire barrage. Contre un cavalier, pas de barrage possible : il saute.', manches: [
        { plateaux: [['k..r..', '......', '......', '......', '......', '...K..'], ['......', '.k....', '....q.', '.....b', '......', '...K..']] },
        { plateaux: [['.r..k.', '......', '......', 'q....R', '......', 'K.....'], ['.r..bk', '......', '....B.', '......', '..n...', 'K.....']] },
        { plateaux: [['k.....', '......', '......', '..B...', '.....r', 'K....r'], ['...k..', '......', '......', '......', 'N.q...', 'r....K']] }] },
    { type: 'mat', piece: 'R', titre: 'Mat en un coup : le couloir',
      texte: 'Échec et mat : le roi est attaqué et ne peut plus se sauver. Trouve le coup !',
      retiens: 'Échec et mat : le roi est en échec et aucun coup ne peut le sauver. La partie est gagnée. Ici, ses propres pions l’empêchaient de fuir.',
      plateau: ['....k.', '...ppp', '......', '......', '......', 'R...K.'] },
    { type: 'mat', piece: 'Q', titre: 'Mat en un coup : le baiser de la dame',
      texte: 'La dame peut s’approcher tout près du roi noir si ton roi la protège.',
      retiens: 'Une dame protégée peut donner mat tout contre le roi : il n’a pas le droit de la capturer.',
      plateau: ['...k..', '......', '...K..', '.....Q', '......', '......'] },
    { type: 'mat', piece: 'N', titre: 'Mat en un coup : le cavalier',
      texte: 'Le roi noir est enfermé par ses propres pièces. Attention : un seul des deux échecs est un mat !',
      retiens: 'Un échec n’est un mat que si le roi ne peut ni fuir, ni capturer l’attaquant, ni faire barrage. Ce mat du cavalier s’appelle le mat à l’étouffée.',
      plateau: ['....rk', '....pp', '......', '..N...', '......', 'K.....'] },
    { type: 'mat', piece: 'R', titre: 'Mat en un coup : l’escalier',
      texte: 'Deux tours qui travaillent ensemble : l’une garde une rangée, l’autre donne le mat.',
      retiens: 'Deux tours font un escalier : l’une interdit une rangée au roi, l’autre donne le mat sur la suivante.',
      plateau: ['....k...', 'R.......', '........', '........', '........', '.R......', '........', '......K.'] },
    { type: 'mat', piece: 'Q', titre: 'Mat en un coup : le mat du berger',
      texte: 'Une vraie position de début de partie. La dame et le fou visent la même case…',
      retiens: 'Le mat du berger arrive dès le quatrième coup. Au début d’une partie, surveille la case f7 (ou f2 pour les blancs) : seul le roi la protège.',
      fen: 'r1bqkb1r/pppp1ppp/2n2n2/4p2Q/2B1P3/8/PPPP1PPP/RNB1K1NR w KQkq - 4 4' },
    { type: 'partie', piece: 'K', titre: 'La grande partie',
      texte: 'Une vraie partie, avec toutes les règles ! Tu joues les blancs. Gagne ou fais match nul pour finir le royaume.',
      retiens: 'Pour bien commencer une partie : avance un pion du centre, sors tes cavaliers et tes fous, puis mets ton roi à l’abri en roquant.' }
  ];

  // ---- tirer les manches d'une visite : quel plateau, dans quel sens, quelles cartes ----
  function miroir(lignes) { return lignes.map(function (l) { return l.split('').reverse().join(''); }); }
  function melange(t, hasard) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(hasard() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function variantes(src) { return src.plateaux || (src.plateau ? [src.plateau] : []); }
  D.miroir = miroir; D.variantes = variantes;
  // rend la liste des manches à jouer : { plateau } ou { fen } ou { cible, choix }
  D.tirer = function (defi, hasard) {
    hasard = hasard || Math.random;
    if (defi.type === 'partie') return [{ fen: E.DEPART }];
    if (defi.type === 'trouve') {
      var ordre = [], k, essais = 0;
      do {   // chaque pièce « fois » fois, jamais la même deux fois de suite
        ordre = []; for (k = 0; k < defi.fois; k++) ordre = ordre.concat(defi.parmi); ordre = melange(ordre, hasard);
      } while (++essais < 40 && ordre.some(function (c, i) { return i && ordre[i - 1] === c; }));
      return ordre.map(function (cible) { return D.cartes(defi, cible, hasard); });
    }
    return (defi.manches || [defi]).map(function (src) {
      if (src.fen) return { fen: src.fen };
      var v = variantes(src), p = v[Math.floor(hasard() * v.length)];
      return { plateau: hasard() < 0.5 ? miroir(p) : p };
    });
  };
  // une manche de « qui est qui ? » : la pièce cherchée parmi d'autres, dans le désordre
  D.cartes = function (defi, cible, hasard) {
    hasard = hasard || Math.random;
    var reste = defi.parmi.concat(defi.autres || []).filter(function (c) { return c !== cible; });
    return { cible: cible, choix: melange([cible].concat(melange(reste, hasard).slice(0, defi.choix - 1)), hasard) };
  };
  D.depuis = function (defi, m) { return m.fen ? E.depuisFEN(m.fen) : E.creer(m.plateau, { solo: defi.type === 'solo' }); };
  // le texte d'un défi, avec le nombre d'étoiles du plateau
  D.texte = function (defi, s) { return (defi.texte || '').replace('{n}', s ? s.etoiles.length : ''); };

  // ---- le solveur des défis « solo » (les blancs jouent seuls) : le plus court chemin, ou null ----
  function butAtteint(defi, s, reste, coup) {
    if (defi.but === 'etoiles') return !reste.length;
    if (defi.but === 'captures') return !s.sq.some(function (p) { return p && p.c === 'b'; });
    return !!(coup && coup.promo);
  }
  // chercheur() rend une recherche qu'on fait avancer par petites tranches (pour ne jamais geler l'écran) :
  // r.avancer(ms) rend vrai quand c'est fini, r.chemin est alors la liste des coups (ou null). resoudre() fait tout d'un trait.
  function chercheur(defi, s, reste, limite) {
    var file = [{ s: s, reste: reste, coup: null, avant: null }], tete = 0, vus = {}, n = 0, r = { chemin: null, fini: false };
    vus[E.cle(s) + reste.join(',')] = 1;
    r.avancer = function (ms) {
      var fin = ms ? Date.now() + ms : 0;
      while (!r.fini) {
        if (tete >= file.length || n++ >= (limite || 400000)) { r.fini = true; break; }
        var e = file[tete++], m = E.coups(e.s);
        for (var i = 0; i < m.length; i++) {
          if (m[i].promo && m[i].promo !== 'Q') continue;
          var a = m[i].a, s2 = E.jouer(e.s, m[i]), r2 = e.reste.indexOf(a) < 0 ? e.reste : e.reste.filter(function (c) { return c !== a; });
          var f = { s: s2, reste: r2, coup: m[i], avant: e };
          if (butAtteint(defi, s2, r2, m[i])) { r.chemin = []; for (; f.coup; f = f.avant) r.chemin.unshift(f.coup); r.fini = true; return true; }
          var k = E.cle(s2) + r2.join(',');
          if (!vus[k]) { vus[k] = 1; file.push(f); }
        }
        if (fin && !(n & 15) && Date.now() >= fin) break;
      }
      return r.fini;
    };
    return r;
  }
  function resoudre(defi, s, reste, limite) { var r = chercheur(defi, s, reste, limite); r.avancer(0); return r.chemin; }
  // la position d'un défi : manche, variante, retournée ou non (pour verifier.js ; le jeu passe par D.tirer)
  D.position = function (defi, manche, variante, retourne) {
    var src = defi.manches ? defi.manches[manche || 0] : defi;
    if (defi.type === 'partie') return E.depuisFEN(E.DEPART);
    if (src.fen) return E.depuisFEN(src.fen);
    var p = variantes(src)[variante || 0];
    return E.creer(retourne ? miroir(p) : p, { solo: defi.type === 'solo' });
  };
  // les pièces blanches attaquées par les noirs
  D.enDanger = function (s) {
    var r = [];
    s.sq.forEach(function (p, i) { if (p && p.c === 'w' && E.attaquee(s, i, 'b')) r.push(i); });
    return r;
  };
  // juge un coup blanc dans un problème d'un seul coup : { ok, raison, ... }
  D.juger = function (type, s, m) {
    var s2 = E.jouer(s, m);
    if (type === 'gratuit') {
      if (!m.prise) return { ok: false, raison: 'pasprise' };
      var def = E.attaquants(s2, m.a, 'b');
      return def.length ? { ok: false, raison: 'protegee', par: def } : { ok: true };
    }
    if (type === 'echec') return E.enEchec(s2, 'b') ? { ok: true } : { ok: false, raison: 'pasechec' };
    if (type === 'sortir') {
      var att = E.attaquants(s, E.roi(s, 'w'), 'b');
      return { ok: true, comment: m.t === 'K' && !(m.prise && att.indexOf(m.a) >= 0) ? 'fuite' : m.prise ? 'capture' : 'barrage' };
    }
    if (type === 'mat') {
      if (!E.enEchec(s2, 'b')) return { ok: false, raison: 'pasechec' };
      var rep = E.coups(s2);
      return rep.length ? { ok: false, raison: 'pasmat', reponses: rep } : { ok: true };
    }
    return { ok: true };
  };
  D.resoudre = resoudre;
  D.chercheur = chercheur;
  D.butAtteint = butAtteint;

  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Defis = D;
})(this);
