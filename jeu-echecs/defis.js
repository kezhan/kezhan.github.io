// Les défis du royaume, par âge, regroupés en étapes. Les plateaux se lisent de haut en bas :
// majuscules = pièces blanches (K roi, Q dame, R tour, B fou, N cavalier, P pion), minuscules = noires, # rocher, * étoile.
// Types : trouve (reconnaître), solo (une ou plusieurs pièces blanches jouent seules : but etoiles / captures / promotion),
// danger (toucher les pièces attaquées), gratuit (prendre la pièce non protégée), echec, sortir, mat, partie.
// node verifier.js rejoue tout avec le moteur.
(function (racine) {
  'use strict';
  var E = typeof require !== 'undefined' && typeof module !== 'undefined' ? require('./moteur.js') : racine.Echecs;

  var NOMS = { K: 'le roi', Q: 'la dame', R: 'la tour', B: 'le fou', N: 'le cavalier', P: 'le pion' };
  var REGLES = {
    K: 'Le roi avance d’une seule case, dans tous les sens.',
    Q: 'La dame va tout droit ou en diagonale, aussi loin qu’elle veut.',
    R: 'La tour va tout droit : en avant, en arrière ou sur les côtés.',
    B: 'Le fou glisse en diagonale, toujours sur la même couleur.',
    N: 'Le cavalier saute en « L » : deux cases tout droit, puis une sur le côté.',
    P: 'Le pion avance tout droit d’une case, et capture en diagonale.'
  };

  var D = { NOMS: NOMS, REGLES: REGLES };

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

  D[4] = [
    { type: 'trouve', titre: 'Qui est qui ?', manches: [
      { cible: 'K', choix: ['R', 'K', 'B'] }, { cible: 'R', choix: ['B', 'R', 'K'] }, { cible: 'B', choix: ['K', 'B', 'R'] }] },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'La tour va tout droit. Attrape les étoiles !',
      plateau: ['...*', '....', '....', 'R..*'] },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'Attrape les trois étoiles avec la tour !',
      plateau: ['*..*', '....', '.*..', 'R...'] },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'La tour ne saute pas par-dessus les rochers. Attrape les étoiles !',
      plateau: ['*.#.*', '..#..', '.....', '..#..', 'R.#.*'] },
    { type: 'trouve', titre: 'Qui est qui ?', manches: [
      { cible: 'Q', choix: ['Q', 'K', 'P'] }, { cible: 'N', choix: ['R', 'B', 'N'] }, { cible: 'P', choix: ['N', 'P', 'Q'] }] },
    { type: 'solo', but: 'etoiles', piece: 'B', titre: 'Le fou', dit: 'Le fou glisse en diagonale. Attrape les étoiles !',
      plateau: ['...*', '*...', '....', 'B...'] },
    { type: 'solo', but: 'etoiles', piece: 'B', titre: 'Le fou', dit: 'Attrape les trois étoiles avec le fou !',
      plateau: ['*...*', '.....', '.....', '.....', 'B...*'] },
    { type: 'solo', but: 'etoiles', piece: 'B', titre: 'Le fou', dit: 'Le fou ne saute pas par-dessus les rochers. Attrape les étoiles !',
      plateau: ['..*..', '.#...', '*...*', '...#.', '..B..'] },
    { type: 'solo', but: 'etoiles', piece: 'K', titre: 'Le roi', dit: 'Le roi avance d’une seule case. Attrape les étoiles !',
      plateau: ['..*.', '....', '.*..', 'K...'] },
    { type: 'solo', but: 'etoiles', piece: 'K', titre: 'Le roi', dit: 'Fais le tour des rochers avec le roi !',
      plateau: ['..#.*', '..#..', '*.#..', '.....', 'K.#*.'] },
    { type: 'trouve', titre: 'Qui est qui ?', manches: [
      { cible: 'N', choix: ['K', 'Q', 'R', 'B', 'N', 'P'] }, { cible: 'K', choix: ['P', 'N', 'B', 'R', 'Q', 'K'] }, { cible: 'P', choix: ['Q', 'P', 'K', 'N', 'R', 'B'] },
      { cible: 'Q', choix: ['B', 'K', 'N', 'Q', 'P', 'R'] }, { cible: 'B', choix: ['R', 'B', 'Q', 'P', 'K', 'N'] }, { cible: 'R', choix: ['N', 'R', 'P', 'K', 'B', 'Q'] }] },
    { type: 'solo', but: 'etoiles', piece: 'K', titre: 'Tous ensemble', dit: 'La tour, le fou et le roi jouent ensemble. Attrape toutes les étoiles !',
      plateau: ['*....*', '......', '..#...', '*.....', '......', 'R.B.K*'] }
  ];

  D[7] = [
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour et le fou', max: 6,
      texte: 'La tour va tout droit, le fou en diagonale. Ramasse les 5 étoiles en 6 coups au plus.',
      plateau: ['*...#*', '......', '..#...', '.....*', '*.....', 'R..B.*'] },
    { type: 'solo', but: 'etoiles', piece: 'Q', titre: 'La dame', max: 5,
      texte: 'La dame va tout droit ET en diagonale. Ramasse les 5 étoiles en 5 coups.',
      plateau: ['*....*', '..#...', '....*.', '.#....', '......', 'Q...*.'] },
    { type: 'solo', but: 'etoiles', piece: 'N', titre: 'Le cavalier', max: 4,
      texte: 'Le cavalier saute en « L » : deux cases tout droit, puis une sur le côté. Ramasse les 3 étoiles.',
      plateau: ['.*...', '...*.', '.....', '..*..', 'N....'] },
    { type: 'solo', but: 'etoiles', piece: 'N', titre: 'Le cavalier sauteur', max: 6,
      texte: 'Le cavalier est le seul à sauter par-dessus les obstacles. Ramasse les 4 étoiles en 6 sauts au plus.',
      plateau: ['......', '.....*', '..#*..', '.*#.*.', '......', 'N..#..'] },
    { type: 'solo', but: 'promotion', piece: 'P', titre: 'Le pion',
      texte: 'Le pion avance tout droit, mais il capture en diagonale. Emmène-le tout en haut : il sera promu !',
      plateau: ['......', '..nb..', '......', '..pr..', '......', '..P...'] },
    { type: 'solo', but: 'promotion', piece: 'P', titre: 'Le chemin du pion',
      texte: 'Un pion ne recule jamais : choisis bien ton chemin pour arriver tout en haut.',
      plateau: ['...n..', '..r.b.', '......', '.p.p..', '......', '..P...'] },
    { type: 'solo', but: 'captures', piece: 'N', titre: 'La prise', max: 3,
      texte: 'Pour capturer, une pièce prend la place de l’autre. Capture les 3 pions en 3 sauts de cavalier.',
      plateau: ['...p..', '......', '....p.', '..p...', '......', '.N....'] },
    { type: 'gratuit', piece: 'Q', titre: 'Protégée ou pas ?',
      texte: 'Une seule pièce noire n’est protégée par personne. Capture-la !', manches: [
        { plateau: ['......', '.p.r..', 'b...p.', '.....n', '......', '...Q..'] },
        { plateau: ['n.....', '......', '....p.', 'R..b..', '......', 'p.....'] }] },
    { type: 'danger', piece: 'B', titre: 'En danger !',
      texte: 'Touche chaque pièce blanche qu’une pièce noire pourrait capturer.', manches: [
        { plateau: ['......', '.n....', '......', 'R...B.', '......', '..N...'] },
        { plateau: ['..r...', '......', '.....b', '..N...', '...B..', 'R.....'] },
        { plateau: ['......', '......', '..p...', '..RQ..', '......', 'N.....'] }] },
    { type: 'echec', piece: 'R', titre: 'Échec au roi !',
      texte: 'Mets le roi noir en échec : joue une pièce qui l’attaque.', manches: [
        { plateau: ['...k..', '......', '......', '......', 'R.....', '..K...'] },
        { plateau: ['....k.', '......', '......', '.N....', '......', 'K.....'] },
        { plateau: ['k.....', '......', '......', '.....B', '......', 'K.....'] }] },
    { type: 'sortir', piece: 'K', titre: 'Sauve ton roi',
      texte: 'Ton roi est en échec ! Il y a trois façons de le sauver : fuir, capturer l’attaquant, ou mettre une pièce entre les deux.', manches: [
        { plateau: ['k..r..', '......', '......', '......', '......', '...K..'] },
        { plateau: ['.r..k.', '......', '......', 'q....R', '......', 'K.....'] },
        { plateau: ['k.....', '......', '......', '..B...', '.....r', 'K....r'] }] },
    { type: 'mat', piece: 'R', titre: 'Mat en un coup : le couloir',
      texte: 'Échec et mat : le roi est attaqué et ne peut plus se sauver. Trouve le coup !',
      plateau: ['....k.', '...ppp', '......', '......', '......', 'R...K.'] },
    { type: 'mat', piece: 'Q', titre: 'Mat en un coup : le baiser de la dame',
      texte: 'La dame peut s’approcher tout près du roi noir si ton roi la protège.',
      plateau: ['...k..', '......', '...K..', '.....Q', '......', '......'] },
    { type: 'mat', piece: 'N', titre: 'Mat en un coup : le cavalier',
      texte: 'Le roi noir est enfermé par ses propres pièces. Attention : un seul des deux échecs est un mat !',
      plateau: ['....rk', '....pp', '......', '..N...', '......', 'K.....'] },
    { type: 'mat', piece: 'R', titre: 'Mat en un coup : l’escalier',
      texte: 'Deux tours qui travaillent ensemble : l’une garde une rangée, l’autre donne le mat.',
      plateau: ['....k...', 'R.......', '........', '........', '........', '.R......', '........', '......K.'] },
    { type: 'mat', piece: 'Q', titre: 'Mat en un coup : le mat du berger',
      texte: 'Une vraie position de début de partie. La dame et le fou visent la même case…',
      fen: 'r1bqkb1r/pppp1ppp/2n2n2/4p2Q/2B1P3/8/PPPP1PPP/RNB1K1NR w KQkq - 4 4' },
    { type: 'partie', piece: 'K', titre: 'La grande partie',
      texte: 'Une vraie partie ! Tu joues les blancs. Gagne ou fais match nul pour finir le royaume.' }
  ];

  // ---- le solveur des défis « solo » (les blancs jouent seuls) : le plus court chemin, ou null ----
  function butAtteint(defi, s, reste, coup) {
    if (defi.but === 'etoiles') return !reste.length;
    if (defi.but === 'captures') return !s.sq.some(function (p) { return p && p.c === 'b'; });
    return !!(coup && coup.promo);
  }
  function resoudre(defi, s, reste, limite) {
    var file = [{ s: s, reste: reste, chemin: [] }], vus = {}, n = 0;
    vus[E.cle(s) + reste.join(',')] = 1;
    while (file.length && n++ < (limite || 400000)) {
      var e = file.shift(), m = E.coups(e.s);
      for (var i = 0; i < m.length; i++) {
        if (m[i].promo && m[i].promo !== 'Q') continue;
        var s2 = E.jouer(e.s, m[i]), r2 = e.reste.filter(function (c) { return c !== m[i].a; }), chemin = e.chemin.concat([m[i]]);
        if (butAtteint(defi, s2, r2, m[i])) return chemin;
        var k = E.cle(s2) + r2.join(',');
        if (!vus[k]) { vus[k] = 1; file.push({ s: s2, reste: r2, chemin: chemin }); }
      }
    }
    return null;
  }
  D.position = function (defi, manche) {
    var src = defi.manches ? defi.manches[manche || 0] : defi;
    if (defi.type === 'partie') return E.depuisFEN(E.DEPART);
    if (src.fen) return E.depuisFEN(src.fen);
    return E.creer(src.plateau, { solo: defi.type === 'solo' });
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
  D.butAtteint = butAtteint;

  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Defis = D;
})(this);
