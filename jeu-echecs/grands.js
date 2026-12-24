// Les petits défis (3 ans : deux cartes, de tout petits plateaux) et les grands défis (9 à 12 ans : écrire et lire les coups,
// compter les échanges, la fourchette, le clouage, l'échec à la découverte, les finales, le mat en deux coups).
// Même écriture que defis.js. Aucune solution n'est écrite ici : calcul.js la trouve, et verifier.js prouve qu'elle est la seule.
// Types nouveaux : case (toucher une case d'après son nom), coup (jouer un coup écrit), verdict (échec, mat ou pat ?),
// echange (la meilleure prise), piege (un coup, la réponse des noirs, puis la récolte), cloue (toucher la pièce clouée),
// course (le pion arrive-t-il avant le roi ?), finale (jouer contre un roi noir qui se défend au mieux), mat2 (mat en deux coups).
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports;
  var E = node ? require('./moteur.js') : racine.Echecs, C = node ? require('./calcul.js') : racine.Calcul, D = node ? require('./defis.js') : racine.Defis;

  // ---------- 3 ans ----------
  D.etapes[3] = [
    { nom: 'Le roi et la tour', piece: 'K', de: 0, a: 1 },
    { nom: 'Clair ou foncé', piece: 'R', de: 2, a: 3 },
    { nom: 'La petite promenade', piece: 'N', de: 4, a: 5 }
  ];
  D[3] = [
    { type: 'trouve', titre: 'Qui est qui ?', parmi: ['K', 'N'], fois: 2, choix: 2,
      retiens: 'Le roi porte une couronne. Le cavalier a une tête de cheval.' },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'La tour va tout droit. Touche l’étoile !',
      retiens: 'La tour va tout droit, aussi loin qu’elle veut.',
      plateaux: [['...', '...', 'R.*'], ['*..', '...', 'R..'], ['..*', '...', '..R']] },
    { type: 'trouve', titre: 'Clair ou foncé ?', parmi: ['R', 'r'], couleurs: true, fois: 2, choix: 2,
      retiens: 'Les pièces claires, ce sont les blanches. Les pièces foncées, ce sont les noires.' },
    { type: 'solo', but: 'etoiles', piece: 'K', titre: 'Le roi', dit: 'Le roi fait un petit pas. Touche l’étoile !',
      retiens: 'Le roi avance d’une seule case à la fois.',
      plateaux: [['...', '.*.', 'K..'], ['...', '*..', 'K..'], ['...', '...', '.K*']] },
    { type: 'trouve', titre: 'Qui est qui ?', parmi: ['R', 'P'], fois: 2, choix: 2,
      retiens: 'La tour ressemble à un château. Le pion est tout petit, avec une tête toute ronde.' },
    { type: 'solo', but: 'etoiles', piece: 'R', titre: 'La tour', dit: 'Il y a deux étoiles. Attrape-les avec la tour !',
      retiens: 'La tour va tout droit : en avant, en arrière ou sur les côtés.',
      plateaux: [['*.*', '...', 'R..'], ['..*', '...', 'R.*'], ['*..', '...', '*.R']] }
  ];

  // ---------- 9 à 12 ans ----------
  D.etapes[9] = [
    { nom: 'Lire une partie', piece: 'N', de: 0, a: 3 },
    { nom: 'Les pièges', piece: 'Q', de: 4, a: 8 },
    { nom: 'Les finales', piece: 'P', de: 9, a: 11 },
    { nom: 'Le grand maître', piece: 'K', de: 12, a: 13 }
  ];
  var MILIEUX = [
    'r1bqk1nr/pppp1ppp/2n5/2b1p3/2B1P3/5N2/PPPP1PPP/RNBQK2R w KQkq - 4 4',
    'r1bqkb1r/ppp2ppp/2n2n2/3pp3/2PP4/2N2N2/PP2PPPP/R1BQKB1R w KQkq - 0 5',
    'rnbqk2r/ppp1bppp/3p1n2/4p3/2B1P3/3P1N2/PPP2PPP/RNBQK2R w KQkq - 0 5',
    'r2qkbnr/ppp2ppp/2np4/4p3/2B1P1b1/2N2N2/PPPP1PPP/R1BQK2R w KQkq - 0 5',
    'r1bqkbnr/ppp2ppp/2n5/3pp3/3PP3/2N2N2/PPP2PPP/R1BQKB1R w KQkq - 0 5'
  ];
  D[9] = [
    { type: 'case', piece: 'R', titre: 'Le nom des cases', fens: MILIEUX, fois: 4,
      texte: 'Chaque case a un nom : la lettre de sa colonne, puis le nombre de sa rangée. Touche la case {case}.',
      retiens: 'D’abord la lettre de la colonne, de a à h, puis le nombre de la rangée, de 1 à 8. Dans le monde entier, les cases portent le même nom.' },
    { type: 'coup', piece: 'N', titre: 'Lire un coup', fens: MILIEUX, sortes: ['piece', 'prise', 'pion', 'prise'],
      texte: 'On écrit les coups avec l’initiale de la pièce, puis la case d’arrivée. Joue {coup}.',
      retiens: 'R roi, D dame, T tour, F fou, C cavalier, et rien du tout pour un pion. Le signe x veut dire « prend ». Avec ça, tu peux lire toutes les parties des champions.' },
    { type: 'verdict', piece: 'K', titre: 'Échec, mat ou pat ?', tour: 'b',
      texte: 'C’est aux noirs de jouer. Quel est le bon mot ?',
      retiens: 'Mat : le roi est attaqué et rien ne peut le sauver. Pat : le roi n’est pas attaqué, mais aucun coup n’est permis, et la partie est nulle. Quand tu gagnes de loin, attention au pat !',
      manches: [
        { plateaux: [['......', '.....R', '......', '...p.K', '......', 'nQ...k'], ['k.....', '.....p', 'RR....', '.....K', '.r....', '......'], ['....Rk', '.....p', '....Q.', '.....K', '......', '......'], ['......', '..K...', 'kQ....', 'p....P', '......', '......']] },
        { plateaux: [['...K.k', '......', '....Q.', '......', '.....N', '......'], ['......', '..B...', '......', '.K....', '...Q..', '.....k'], ['k.....', '.R....', '..B...', '......', '......', '.K....']] },
        { plateaux: [['......', 'K.k.p.', '.Q.R..', '..p...', '......', '......'], ['......', '......', '......', '......', '.Q...P', '..k..K'], ['...K..', '.k....', '.Q....', 'p.....', '......', '....r.']] },
        { plateaux: [['...Q.k', '.....p', '......', '......', '......', '..NK..'], ['.k..R.', 'p...R.', '......', '......', '...K..', 'n.....'], ['......', '......', '......', '..Q...', '.KR...', '.....k'], ['......', '.p....', '...K.k', '.pN...', '.....Q', '......']] }] },
    { type: 'echange', piece: 'Q', titre: 'La meilleure prise',
      texte: 'Compte les points avant de capturer : ce que tu prends, moins ce que tu perds juste après. Joue la prise qui rapporte le plus.',
      retiens: 'Un pion vaut 1 point, un cavalier ou un fou 3, une tour 5, une dame 9. Prendre une tour avec un cavalier, même s’il est repris, c’est gagner 2 points.',
      manches: [
        { plateaux: [['...b..', '..r.R.', 'p.B...', '...q.k', '.K....', 'Q.....'], ['q.....', 'k.....', '.b.Nrp', 'B.....', '....Q.', '..K...'], ['......', 'b.....', 'p..K..', '.R...B', 'knQ...', '.r....']] },
        { plateaux: [['.....N', '......', '....rB', '.k.KPp', 'nb..R.', '......'], ['.rR..N', '.kn...', '......', 'K.p.B.', '..P...', '.....q'], ['......', '..n...', '......', '....pr', '...RnR', 'K..Nk.']] },
        { plateaux: [['......', '.p..p.', 'rQN..n', '..bk..', '...P..', '...K..'], ['.....R', '....B.', '......', 'p....r', '.Qnq..', '.K..k.'], ['....Nb', '..Q.q.', '.rp...', '......', 'K..k.P', '......']] }] },
    { type: 'piege', motif: 'fourchette', piece: 'N', titre: 'La fourchette du cavalier',
      texte: 'Une fourchette, c’est une seule pièce qui en attaque deux à la fois. Trouve le saut du cavalier !',
      retiens: 'Fourchette : une pièce en attaque deux à la fois. L’adversaire n’en sauve qu’une, tu prends l’autre. Le cavalier y est le champion, surtout avec un échec.',
      manches: [
        { plateaux: [['......', '.r....', '.Br.N.', '...p.k', '......', '.....K'], ['.....K', '....p.', '...pk.', '..PN..', '......', '...r..'], ['K.b...', 'p.....', 'p.....', 'k.NP..', '...q..', '......']] },
        { plateaux: [['......', '.....K', '.q.r.p', '..N...', '...P..', '..k...'], ['......', 'K....N', 'p.....', '.P..pq', '..k...', '...n..'], ['.N....', '......', '....pq', '..kPpP', '......', '..K...']] },
        { plateaux: [['......', '...p..', '...K..', 'q.N..p', 'P..k..', '......'], ['...rB.', 'pKp...', '......', 'k..p..', '.N....', '......'], ['......', '....pN', '..k.B.', '.....p', '...K..', '....nq']] }] },
    { type: 'piege', motif: 'fourchette', piece: 'B', titre: 'Les autres fourchettes',
      texte: 'La dame et le fou font aussi des fourchettes. Attaque deux cibles d’un seul coup, sans te faire prendre.',
      retiens: 'Toutes les pièces peuvent faire une fourchette. Cherche les pièces adverses que personne ne protège : ce sont les meilleures cibles.',
      manches: [
        { plateaux: [['n.....', '....p.', 'k.....', '....Br', '......', 'K...Q.'], ['...Q..', '.k....', '......', '..p.PK', 'r..b..', '......'], ['......', 'r....k', '......', '.n....', '....B.', 'Q..K..']] },
        { plateaux: [['....K.', '.r....', '.p....', '......', '..Bn.P', '.....k'], ['....r.', '......', '......', '..P..K', 'k.....', 'n....B'], ['.kbr..', '......', 'B.....', 'K..p..', '...Q..', '......']] },
        { plateaux: [['......', '.K.p..', '..Q...', 'PP...p', '.k....', 'n..b..'], ['......', '..r...', '....KQ', '......', 'P.k...', '..n...'], ['....QK', '......', 'r.....', '...p.B', '..k...', '..r...']] }] },
    { type: 'cloue', piece: 'B', titre: 'La pièce clouée',
      texte: 'Une pièce noire n’a pas le droit de bouger : si elle partait, son roi serait en échec. Touche-la.',
      retiens: 'Une pièce clouée est coincée devant son roi, sur la ligne d’une tour, d’un fou ou d’une dame. Elle ne peut pas s’enfuir : c’est le moment de l’attaquer.',
      manches: [
        { plateaux: [['..B...', 'qRb.k.', '....p.', '..n...', '.N.K..', '......'], ['.n...K', '.....p', '....N.', '......', '.r....', 'k.nQ.B'], ['......', '..n...', 'b.p...', '.Qp..k', 'K.....', '...R..']] },
        { plateaux: [['......', 'B.p.n.', 'Qr....', 'n.....', '......', 'k...K.'], ['...Kb.', 'k...p.', '.n....', '.p...Q', '...B..', '......'], ['...b..', 'n.N.QK', 'p..r..', '......', '.kB...', '......']] },
        { plateaux: [['.....B', '......', 'K..np.', '......', '.Rr...', 'k..n.R'], ['B....R', '.r....', '..k...', '.npbK.', '......', '......'], ['..Q...', '.K.n..', 'B...k.', '..rpq.', '......', '....N.']] }] },
    { type: 'piege', motif: 'clouage', piece: 'R', titre: 'À toi de clouer',
      texte: 'Trouve le coup qui cloue une grosse pièce noire devant son roi. Elle ne pourra pas t’échapper !',
      retiens: 'Pour clouer, cherche une grosse pièce sur la même ligne ou la même diagonale que son roi, puis place ta tour ou ton fou en face.',
      manches: [
        { plateaux: [['.k....', '.qp...', '.....N', '..p...', 'K.....', '...R..'], ['......', 'b.....', '..p.K.', '..q.B.', 'Pk....', '......'], ['K.....', 'B.q..k', '....p.', '.R....', '......', 'n.....']] },
        { plateaux: [['n.....', '......', '......', '.BK..p', '....q.', '.....k'], ['......', '......', '......', 'p...r.', '.B.KPk', '......'], ['......', '...b.R', '..Npq.', '......', '....k.', '..K...']] },
        { plateaux: [['......', '......', '..p..R', '....P.', 'k..q..', '..b..K'], ['.....K', '...pR.', '...k..', 'B.r...', '......', '......'], ['......', '.R....', 'p.....', '......', '...qk.', '.K....']] }] },
    { type: 'piege', motif: 'decouverte', piece: 'Q', titre: 'L’échec à la découverte',
      texte: 'Une de tes pièces en cache une autre. Déplace-la : l’autre donne échec, et celle qui bouge attaque une grosse pièce !',
      retiens: 'À la découverte, un seul coup fait deux menaces : la pièce cachée donne échec pendant que l’autre attaque. L’adversaire doit d’abord sauver son roi.',
      manches: [
        { plateaux: [['..k...', '......', '..K...', '..R.p.', 'N...r.', '......'], ['.K...R', '.....N', '..p...', 'Pp....', '....qk', '......']] },
        { plateaux: [['......', '......', '..R...', 'ppN...', '.qk...', '.....K'], ['K.....', '....R.', '....B.', '.p....', '......', '....kr']] },
        { plateaux: [['......', '......', 'p..QK.', '.q.N..', '...k..', '......'], ['......', '..p...', 'q.....', '..k...', '.R....', 'BK....']] }] },
    { type: 'course', piece: 'P', titre: 'La course du pion', fois: 4,
      texte: 'Le pion court tout seul vers la dernière rangée. Le roi noir le rattrape-t-il ? {trait}',
      retiens: 'La règle du carré : trace un carré du pion jusqu’à la dernière rangée. Si le roi adverse y est déjà, ou s’il peut y entrer quand c’est son tour, il rattrape le pion.' },
    { type: 'finale', but: 'promo', piece: 'K', titre: 'Le roi ouvre la route',
      texte: 'Un seul coup garde la victoire. Fais avancer ton roi pour repousser l’autre, puis emmène ton pion au bout.',
      retiens: 'En finale, le roi devient une pièce forte. L’opposition : quand les deux rois sont face à face avec une case entre eux, celui qui doit jouer est obligé de céder le passage.',
      manches: [
        { plateaux: [['......', '......', '.kP...', '...K..', '......', '......'], ['......', '.K....', '...k..', '......', '..P...', '......']] },
        { plateaux: [['......', '....k.', '......', '..KP..', '......', '......'], ['..k...', '......', '....K.', '......', '..P...', '......']] },
        { plateaux: [['...k..', '......', '......', '.K....', '...P..', '......'], ['......', '...k..', '......', '....K.', '...P..', '......']] }] },
    { type: 'finale', but: 'mat', piece: 'Q', titre: 'Roi et dame contre roi',
      texte: 'Fais échec et mat en {max} coups au plus. Attention au pat !',
      retiens: 'La dame enferme le roi adverse dans un coin de plus en plus petit, puis ton roi vient l’aider. Avant chaque coup, vérifie qu’il reste une case au roi adverse, sauf si tu fais mat.',
      manches: [
        { plateaux: [['.....k', '......', '......', '......', '..K...', '....Q.'], ['.k....', '...K..', '......', '......', '......', '...Q..'], ['k.....', '....Q.', '......', '......', '..K...', '......']] },
        { plateaux: [['k.....', '......', '......', '......', '.Q....', 'K.....'], ['.....k', '..Q...', '......', '......', '......', '..K...']] }] },
    { type: 'mat2', piece: 'Q', titre: 'Mat en deux coups',
      texte: 'Trouve le coup qui prépare un mat que rien n’arrête. Les noirs répondent, puis tu fais mat.',
      retiens: 'Pour un mat en deux coups, on se demande : si je joue ici, que peuvent répondre les noirs ? Et pour chaque réponse, est-ce que j’ai un mat ? C’est comme ça que réfléchissent les champions.',
      manches: [
        { plateaux: [['.....K', '......', '...p..', 'p...pk', 'Q.R...', '......'], ['...R..', '.....k', '...pp.', 'R.....', '....K.', '......'], ['......', '..p...', '..KQ.n', '.p...k', '......', 'R.....']] },
        { plateaux: [['K.....', '..R.p.', '.k....', '.p....', '.P....', '.r..N.'], ['......', '.K....', '...p..', '..k...', '......', '.QnR..'], ['....k.', '..Kp.p', '.R....', '...R..', '....P.', '..n...']] },
        { plateaux: [['....k.', '.Q..p.', '..p...', '....K.', '......', '....N.'], ['k.....', 'B.....', '..p.Q.', '.pKp..', '......', '......'], ['......', '.p.QKp', '.p....', '......', '......', '..N.k.']] }] },
    { type: 'partie', piece: 'K', titre: 'La partie du tournoi',
      texte: 'Une vraie partie contre l’adversaire de ton choix. Tu joues les blancs. Cherche les fourchettes et les clouages !',
      retiens: 'Avant chaque coup, trois questions : que menace l’adversaire ? Qu’est-ce que je peux capturer ? Est-ce qu’il y a un échec, une fourchette ou un clouage ?' }
  ];

  // l'âge où chaque défi s'apprend d'habitude : ceux d'un an plus jeunes que le joueur sont ouverts d'avance
  D.ages = {
    3: [3, 3, 3.2, 3.4, 3.5, 3.7],
    4: [3.5, 3.6, 4, 4.2, 4.3, 4.5, 4.8, 5, 5, 5.2, 5.4, 5.6],
    7: [5.6, 6, 6, 6.4, 6.4, 6.6, 6.7, 7, 7, 7.2, 7.5, 7.6, 7.8, 8, 8, 8.3, 8.5],
    9: [9, 9, 9.2, 9.5, 10, 10.3, 10.5, 11, 11.2, 11.5, 11.6, 11.8, 12, 12]
  };

  // ---------- écrire un coup, nommer une case ----------
  var INITIALE = { K: 'R', Q: 'D', R: 'T', B: 'F', N: 'C', P: '' };
  function nomCase(s, i) { return 'abcdefgh'.charAt(i % s.w) + (s.h - Math.floor(i / s.w)); }
  function notation(s, m) {
    if (m.roque) return m.roque === 'K' ? 'O-O' : 'O-O-O';
    return (m.t === 'P' ? m.prise ? nomCase(s, m.de).charAt(0) : '' : INITIALE[m.t]) + (m.prise ? 'x' : '') + nomCase(s, m.a) + (m.promo ? '=' + INITIALE[m.promo] : '');
  }
  // les coups qu'on peut écrire sans rien ajouter : une seule pièce de cette sorte peut y aller
  function lisibles(s, sorte) {
    var tous = E.coups(s), n = {};
    tous.forEach(function (m) { var t = notation(s, m); n[t] = (n[t] || 0) + 1; });
    return tous.filter(function (m) {
      return n[notation(s, m)] === 1 && !m.promo && !m.ep && !m.roque && !E.enEchec(E.jouer(s, m), 'b') &&
        (sorte === 'pion' ? m.t === 'P' && !m.prise : sorte === 'prise' ? m.prise : m.t !== 'P' && !m.prise);
    });
  }

  // ---------- la course du pion ----------
  // le carré : au tour des noirs, le roi rattrape le pion s'il peut entrer (en un pas) dans le carré tracé depuis le pion
  function carre(s) {
    var p = s.sq.findIndex(function (q) { return q && q.t === 'P'; }), k = E.roi(s, 'b'), w = s.w, y = Math.floor(p / w) - (s.tour === 'w' ? 1 : 0), x = p % w, kx = k % w, cote = y + 1, g = kx >= x ? x : x - cote + 1;
    return { x: Math.max(0, g), y: 0, l: Math.min(w, g + cote) - Math.max(0, g), h: cote, dedans: Math.max(Math.abs(kx - x) - (cote - 1), Math.floor(k / w) - y) <= 1 };
  }
  function tirerCourse(hasard, veut) {
    for (;;) {
      var y = 2 + Math.floor(hasard() * 4), x = Math.floor(hasard() * 8), tour = hasard() < 0.5 ? 'w' : 'b', kx = Math.floor(hasard() * 8), ky = Math.floor(hasard() * 8);
      if (Math.abs(kx - x) < 2 || kx === x) continue;
      var l = []; for (var j = 0; j < 8; j++) l.push('........');
      l[y] = l[y].slice(0, x) + 'P' + l[y].slice(x + 1); l[ky] = l[ky].slice(0, kx) + 'k' + l[ky].slice(kx + 1);
      var s = E.creer(l, { tour: tour }), c = carre(s), yp = y - (tour === 'w' ? 1 : 0), ecart = Math.max(Math.abs(kx - x) - yp, ky - yp);
      if (ecart < 0 || ecart > 3 || c.dedans === veut || C.passe(s) !== veut) continue;   // ni trop loin, ni déjà bien dedans
      return { plateau: l, tour: tour, passe: veut };
    }
  }

  // ---------- tirer les manches des nouveaux types ----------
  function un(t, hasard) { return t[Math.floor(hasard() * t.length)]; }
  function melange(t, hasard) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(hasard() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  var tirerAvant = D.tirer, depuisAvant = D.depuis, cartesAvant = D.cartes, texteAvant = D.texte;
  D.tirer = function (d, hasard) {
    hasard = hasard || Math.random;
    var r = [], i, fens, s, m, c;
    if (d.type === 'case') {
      var col = melange([0, 1, 2, 3, 4, 5, 6, 7], hasard), rang = melange([0, 1, 2, 3, 4, 5, 6, 7], hasard);
      for (i = 0; i < d.fois; i++) {   // jamais une case de la grande diagonale (a1, b2…) : la confondre ne se verrait pas
        c = rang.findIndex(function (y) { return 7 - y !== col[i]; });
        r.push({ fen: un(d.fens, hasard), cible: rang.splice(c, 1)[0] * 8 + col[i] });
      }
      return r;
    }
    if (d.type === 'coup') {
      fens = melange(d.fens, hasard);
      d.sortes.forEach(function (sorte, k) {
        for (i = 0; i < fens.length; i++) { s = E.depuisFEN(fens[(k + i) % fens.length]); m = lisibles(s, sorte).filter(function (x) { return !r.some(function (y) { return y.coup.t === x.t; }); }); if (m.length) break; }
        if (!m.length) { s = E.depuisFEN(fens[k]); m = lisibles(s, sorte); }
        m = un(m, hasard); r.push({ fen: fens[(k + i) % fens.length], coup: { de: m.de, a: m.a, t: m.t, prise: m.prise }, ecrit: notation(s, m) });
      });
      return r;
    }
    if (d.type === 'course') return melange([true, true, false, false], hasard).map(function (v) { return tirerCourse(hasard, v); });
    r = tirerAvant(d, hasard);
    return d.type === 'verdict' ? melange(r, hasard) : r;
  };
  D.depuis = function (d, m) {
    if (m.fen || !(m.tour || d.tour)) return depuisAvant(d, m);
    return E.creer(m.plateau, { tour: m.tour || d.tour });
  };
  // « clair ou foncé ? » : la même pièce, blanche ou noire
  D.cartes = function (d, cible, hasard) { return cartesAvant(d, cible, hasard); };
  D.nomCarte = function (d, c) { return d.couleurs ? D.NOMS[c.toUpperCase()] + (c === c.toUpperCase() ? ' blanche' : ' noire') : D.NOMS[c]; };
  D.allureCarte = function (d, c) { return d.couleurs ? c === c.toUpperCase() ? 'La blanche est claire.' : 'La noire est foncée.' : D.ALLURE[c]; };
  D.texte = function (d, s, m) {
    var t = texteAvant(d, s); if (!m) return t;
    return t.replace('{case}', s && m.cible != null && d.type === 'case' ? nomCase(s, m.cible) : '').replace('{coup}', m.ecrit || '').replace('{max}', d.type === 'finale' ? D.limite(s) : '')
      .replace('{trait}', s && s.tour === 'w' ? 'C’est aux blancs de jouer.' : 'C’est au roi noir de jouer.');
  };
  // une finale se joue en deux coups de plus que le plus court chemin, pas davantage
  D.limite = function (s) { return Math.ceil(C.distance(s) / 2) + 2; };

  // ---------- le bon coup, et pourquoi un autre ne va pas ----------
  var VERDICTS = [['echec', 'Échec'], ['mat', 'Échec et mat'], ['pat', 'Pat']], COURSES = [[true, 'Il arrive au bout'], [false, 'Il est rattrapé']];
  D.reponses = { verdict: VERDICTS, course: COURSES };
  D.bonneReponse = function (d, s) { return d.type === 'course' ? C.passe(s) : E.statut(s) === 'mat' ? 'mat' : E.statut(s) === 'pat' ? 'pat' : 'echec'; };
  // le bon coup d'un défi où l'on joue ; etape : 0 au premier coup, 1 après la réponse des noirs
  D.bonCoup = function (d, s, m, etape) {
    if (d.type === 'coup') return E.coups(s).filter(function (c) { return c.de === m.coup.de && c.a === m.coup.a; })[0];
    if (d.type === 'echange') return C.meilleurs(s, 0)[0].m;
    if (d.type === 'piege') return C.meilleurs(s, etape ? 0 : 2)[0].m;
    if (d.type === 'mat2') return etape ? C.mats(s)[0] : E.coups(s).filter(function (c) { return !C.evite(s, c); })[0];
    if (d.type === 'finale') return E.coups(s).filter(function (c) { return !c.promo || c.promo === 'Q'; }).map(function (c) { return { c: c, v: C.distance(E.jouer(s, c)) || (E.statut(E.jouer(s, c)) === 'mat' ? 0.5 : 0) }; })
      .filter(function (x) { return x.v; }).sort(function (a, b) { return (b.c.promo ? 1 : 0) - (a.c.promo ? 1 : 0) || a.v - b.v; }).map(function (x) { return x.c; })[0];
    return null;
  };
  D.estBon = function (d, s, c, m, etape) {
    if (d.type === 'mat2') return etape ? E.statut(E.jouer(s, c)) === 'mat' : !C.evite(s, c);
    if (d.type === 'finale') { var s2 = E.jouer(s, c); return E.statut(s2) === 'mat' || C.distance(s2) > 0; }
    return C.pareil(D.bonCoup(d, s, m, etape), c);
  };

  var FEM = { Q: 1, R: 1 };
  function nom(p) { return D.NOMS[p.t]; }
  function noir(p) { return nom(p) + (FEM[p.t] ? ' noire' : ' noir'); }
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function ton(p) { return (FEM[p.t] ? 'ta ' : 'ton ') + nom(p).replace(/^l[ea] /, ''); }
  function liste2(t) { return t.length < 2 ? t.join('') : t.slice(0, -1).join(', ') + ' et ' + t[t.length - 1]; }
  function fortes(s, l) { return l.slice().sort(function (a, b) { return (s.sq[b].t === 'K' ? 99 : C.POINTS[s.sq[b].t]) - (s.sq[a].t === 'K' ? 99 : C.POINTS[s.sq[a].t]); }); }
  function pts(n) { return n + ' point' + (n > 1 ? 's' : ''); }
  // rend { texte, fleches: [[de, a]], anneaux: [i] } : ce que le jeu montre après un mauvais coup
  D.pourquoi = function (d, s, c, m, etape) {
    var s2 = E.jouer(s, c), p = s2.sq[c.a], r, q, v, liste;
    if (d.type === 'coup') {
      var bon = m.coup;
      if (c.t !== bon.t) return { texte: 'Tu as joué ' + notation(s, c) + '. ' + (bon.t === 'P' ? 'Sans grande lettre au début, c’est un pion qui joue.' : 'La lettre ' + INITIALE[bon.t] + ' veut dire ' + D.NOMS[bon.t].replace(/^l[ea] /, '') + '.') };
      return { texte: 'Tu as joué ' + notation(s, c) + '. Cherche la case ' + nomCase(s, bon.a) + ' : la colonne ' + nomCase(s, bon.a).charAt(0) + ', puis la rangée ' + nomCase(s, bon.a).charAt(1) + '.' };
    }
    if (d.type === 'echange') {
      if (!c.prise) return { texte: 'Ce coup ne capture rien. Cherche la prise qui rapporte le plus de points.' };
      v = C.POINTS[s.sq[c.a].t]; q = 'Tu prends ' + nom(s.sq[c.a]) + ' (' + pts(v) + ')';
      if (E.attaquee(s2, c.a, 'b')) {
        r = E.coups(s2).filter(function (x) { return x.a === c.a; })[0];
        if (r) return { texte: q + ', mais ' + ton(p) + ' (' + pts(C.POINTS[p.t]) + ') est repris' + (FEM[p.t] ? 'e' : '') + '. ' + (v > C.POINTS[p.t] ? 'C’est ' + pts(v - C.POINTS[p.t]) + ' de gagné : il y a mieux.' : 'Compte bien !'), fleches: [[r.de, r.a]] };
      }
      r = C.reponse(s2, 0);
      if (r && r.prise) return { texte: q + ', mais ensuite ' + noir(s2.sq[r.de]) + ' capture ' + ton(s2.sq[r.a]) + '.', fleches: [[r.de, r.a]] };
      return { texte: q + '. C’est bien, mais une autre prise rapporte plus.' };
    }
    if (d.type === 'piege') {
      if (etape) return { texte: 'Le piège est refermé : capture la pièce qui n’a pas pu s’échapper. C’est ta meilleure prise.' };
      if (E.statut(s2) === 'pat') return { texte: 'Pat ! Les noirs n’ont plus aucun coup permis : la partie serait nulle.' };
      r = C.reponse(s2, 1);
      if (r.prise && r.a === c.a) return { texte: 'Là, ' + noir(s2.sq[r.de]) + ' capture ' + ton(p) + '. Cherche une case sans danger.', fleches: [[r.de, r.a]] };
      if (r.prise) return { texte: 'Pendant ce temps, ' + noir(s2.sq[r.de]) + ' capture ' + ton(s2.sq[r.a]) + '.', fleches: [[r.de, r.a]] };
      if (d.motif === 'fourchette') {
        liste = C.visees(s2, c.a);
        if (liste.length < 2) return { texte: liste.length ? 'Ici, ' + ton(p) + ' n’attaque qu’une seule cible : elle s’échappe. Cherche la case d’où il y en a deux.' : 'Ici, ' + ton(p) + ' ne menace rien. Cherche la case d’où l’on attaque deux pièces.', fleches: liste.map(function (i) { return [c.a, i]; }) };
        return { texte: 'Il y a bien deux cibles, mais les noirs répondent ainsi et sauvent tout.', fleches: [[r.de, r.a]] };
      }
      if (d.motif === 'clouage') {
        if (!C.clouees(s2, 'b').length) return { texte: 'Aucune pièce noire n’est clouée. Cherche une ligne ou une diagonale où une grosse pièce est devant son roi.' };
        return { texte: 'La pièce est clouée, mais les noirs répondent ainsi et ne perdent presque rien.', fleches: [[r.de, r.a]] };
      }
      if (!E.enEchec(s2, 'b')) return { texte: 'Le roi noir n’est pas en échec. Cherche laquelle de tes pièces en cache une autre qui vise le roi.' };
      liste = E.attaquants(s2, E.roi(s2, 'b'), 'w');
      if (liste.length === 1 && liste[0] === c.a) return { texte: 'C’est la pièce jouée qui donne échec. Cherche plutôt celle qui se pousse pour laisser passer l’autre.', fleches: [[c.a, E.roi(s2, 'b')]] };
      return { texte: 'Bel échec à la découverte ! Mais ' + ton(p) + ' peut choisir une meilleure case : celle d’où l’on attaque une grosse pièce.', fleches: [[liste.filter(function (i) { return i !== c.a; })[0], E.roi(s2, 'b')]] };
    }
    if (d.type === 'mat2') {
      if (etape) {
        if (!E.enEchec(s2, 'b')) return { texte: E.statut(s2) === 'pat' ? 'Pat ! Le roi noir n’est pas attaqué et ne peut plus bouger : la partie serait nulle.' : 'Ce n’est pas un échec. Il y a un mat tout de suite : cherche-le !' };
        r = E.coups(s2)[0]; return { texte: 'C’est un échec, mais les noirs ont encore une réponse.', fleches: [[r.de, r.a]] };
      }
      r = C.evite(s, c);
      if (r.pat) return { texte: 'Pat ! Le roi noir n’est pas attaqué et les noirs n’ont plus aucun coup : la partie serait nulle.' };
      return { texte: 'Les noirs répondent ainsi, et il n’y a plus de mat au coup suivant.', fleches: [[r.de, r.a]] };
    }
    if (d.type === 'finale') {
      if (E.statut(s2) === 'pat') return { texte: 'Pat ! Le roi noir n’est pas attaqué, mais il n’a plus aucune case : la partie serait nulle. Laisse-lui une case, ou fais échec.', anneaux: [E.roi(s2, 'b')] };
      r = E.coups(s2).filter(function (x) { return x.prise; })[0];
      if (r) return { texte: 'Le roi noir capture ' + ton(s2.sq[r.a]) + ' : elle n’est pas protégée.'.replace('elle n’est pas protégée', FEM[s2.sq[r.a].t] ? 'elle n’est pas protégée' : 'il n’est pas protégé'), fleches: [[r.de, r.a]] };
      r = E.coups(s2).filter(function (x) { return !C.distance(E.jouer(s2, x)); });
      // parmi les réponses qui annulent, celle qui met les rois face à face se voit le mieux
      var k = E.roi(s2, 'w'), w = s.w, f = r.filter(function (x) { return Math.abs(x.a - k) === 2 * w || Math.abs(x.a - k) === 2 && Math.floor(x.a / w) === Math.floor(k / w); })[0];
      if (f) return { texte: 'Le roi noir se met face au tien, et c’est à toi de jouer : il a l’opposition, ton pion ne passera plus.', fleches: [[f.de, f.a]] };
      if (!r.length) return { texte: 'Après ce coup, le roi noir arrive à temps devant le pion : la partie serait nulle.' };
      return { texte: 'Le roi noir arrive à temps devant le pion : la partie serait nulle. ' + (c.t === 'P' ? 'N’avance pas le pion trop tôt : ton roi d’abord !' : 'Garde ton roi devant ou à côté du pion.'), fleches: [[r[0].de, r[0].a]] };
    }
    return { texte: '' };
  };
  // ce qui se dit quand le premier coup d'un piège est trouvé
  D.bravoPiege = function (d, s, c) {
    var s2 = E.jouer(s, c), p = s2.sq[c.a], l, x;
    if (d.motif === 'clouage') { x = C.clouees(s2, 'b')[0]; return { texte: 'Oui ! ' + maj(noir(s2.sq[x.i])) + ' est clou' + (FEM[s2.sq[x.i].t] ? 'ée' : 'é') + ' devant son roi.', fleches: [[c.a, x.i]], anneaux: [E.roi(s2, 'b')] }; }
    if (d.motif === 'decouverte') { x = E.attaquants(s2, E.roi(s2, 'b'), 'w')[0]; l = fortes(s2, C.visees(s2, c.a)); return { texte: 'Oui ! ' + maj(ton(s2.sq[x])) + ' donne échec pendant que ' + ton(p) + ' attaque ' + nom(s2.sq[l[0]]) + '.', fleches: [[x, E.roi(s2, 'b')], [c.a, l[0]]] }; }
    l = fortes(s2, C.visees(s2, c.a)); return { texte: 'Fourchette ! ' + maj(ton(p)) + ' attaque ' + liste2(l.map(function (i) { return nom(s2.sq[i]); })) + ' en même temps.', fleches: l.map(function (i) { return [c.a, i]; }) };
  };
  D.pourquoiCase = function (s, i, cible) {
    var ici = nomCase(s, i), bon = nomCase(s, cible);
    if (ici.charAt(0) !== bon.charAt(0)) return 'Ici, c’est ' + ici + '. Cherche d’abord la lettre ' + bon.charAt(0) + ' en bas du plateau, puis monte.';
    return 'Ici, c’est ' + ici + '. La colonne est bonne : cherche maintenant le nombre ' + bon.charAt(1) + ' sur le côté gauche.';
  };
  D.pourquoiCloue = function (s, i) {
    var p = s.sq[i];
    if (!p || p.c !== 'b') return { texte: 'Cherche une pièce noire.' };
    if (p.t === 'K') return { texte: 'C’est le roi noir lui-même. Cherche la pièce coincée juste entre lui et une de tes pièces.' };
    var a = E.attaquants(s, i, 'w')[0];
    return a == null ? { texte: 'Si ' + noir(p) + ' s’en va, son roi ne risque rien. Suis la ligne de ta tour, de ton fou et de ta dame jusqu’au roi noir.' } :
      { texte: maj(noir(p)) + (FEM[p.t] ? ' est attaquée' : ' est attaqué') + ', mais son roi n’est pas derrière : ' + (FEM[p.t] ? 'elle' : 'il') + ' peut partir.', fleches: [[a, i]] };
  };
  D.pourquoiReponse = function (d, s, rep) {
    var bon = D.bonneReponse(d, s), r;
    if (d.type === 'course') return (s.tour === 'w' ? 'Le pion avance d’abord d’une case, puis on trace son carré. ' : 'Regarde le carré tracé depuis le pion. ') + (bon ? 'Le roi noir ne peut pas y entrer à temps.' : 'Le roi noir y est, ou peut y entrer : il arrive à temps.');
    if (rep === 'pat') return 'Au pat, le roi n’est pas attaqué. Ici, une pièce blanche l’attaque.';
    if (bon === 'pat') return 'Regarde bien : aucune pièce blanche n’attaque le roi noir.';
    if (rep === 'mat') { r = E.coups(s)[0]; return 'Le roi est attaqué, mais les noirs ont encore un coup : ' + (r.prise ? 'une prise.' : r.t === 'K' ? 'la fuite.' : 'un barrage.'); }
    return 'C’est plus grave qu’un échec : cherche si les noirs peuvent fuir, capturer ou faire barrage.';
  };
  D.finReponse = function (d, s) {
    var bon = D.bonneReponse(d, s);
    if (d.type === 'course') return bon ? 'Oui ! Le roi noir ne peut pas entrer dans le carré : le pion arrive au bout.' : 'Oui ! Le roi noir est à temps dans le carré : il rattrape le pion.';
    return bon === 'mat' ? 'Oui, échec et mat : le roi est attaqué et rien ne peut le sauver.' : bon === 'pat' ? 'Oui, pat : le roi n’est pas attaqué, mais les noirs n’ont plus aucun coup. Partie nulle.' : 'Oui, un simple échec : les noirs peuvent encore se sauver.';
  };
  // la première aide, quand l'enfant demande un indice
  D.conseil = {
    'case': 'La lettre donne la colonne : elle est écrite en bas. Le nombre donne la rangée : il est écrit à gauche.',
    coup: 'R roi, D dame, T tour, F fou, C cavalier. Sans grande lettre, c’est un pion. Le x veut dire « prend ».',
    verdict: 'Deux questions : une pièce blanche attaque-t-elle le roi noir ? Et les noirs ont-ils encore un coup permis ?',
    echange: 'Pour chaque prise, demande-toi : qui peut reprendre sur cette case ? Puis fais la soustraction.',
    piege: { fourchette: 'Cherche une case d’où ta pièce touche le roi et une autre pièce en même temps.', clouage: 'Regarde ce qui est aligné avec le roi noir : en ligne droite et en diagonale.', decouverte: 'Trouve d’abord la pièce blanche qui viserait le roi noir si le chemin était libre.' },
    cloue: 'Pars du roi noir et suis chaque ligne : quelle pièce noire cache une pièce blanche à longue portée ?',
    course: 'Compte les pas du pion jusqu’en haut, puis trace un carré de cette taille vers le roi noir.',
    finale: { promo: 'Ton roi marche devant le pion. Essaie de te mettre face au roi noir, avec une seule case entre vous.', mat: 'Approche ta dame sans donner échec : elle enlève des cases au roi noir. Puis fais venir ton roi.' },
    mat2: 'Commence par les échecs : combien de réponses laissent-ils aux noirs ?'
  };
  D.motConseil = function (d) { var c = D.conseil[d.type]; return c && typeof c === 'object' ? c[d.motif || d.but] : c || ''; };

  D.notation = notation; D.nomCase = nomCase; D.carre = carre; D.lisibles = lisibles; D.INITIALE = INITIALE;
  if (node) module.exports = D;
})(typeof window !== 'undefined' ? window : this);
