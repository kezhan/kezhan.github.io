// Le troisième royaume (série 9) : coups spéciaux, bonnes prises, fourchettes, clouages, enfilades, découvertes, mats en deux, finales. Complète defis.js.
// Les positions tirées de parties sont dans problemes.js ; tactique.js dit ce qu'un coup rapporte.
(function (racine) {
  'use strict';
  var node = typeof require !== 'undefined' && typeof module !== 'undefined', E = node ? require('./moteur.js') : racine.Echecs, D = node ? require('./defis.js') : racine.Defis, T = node ? require('./tactique.js') : racine.Tactique, P = node ? require('./problemes.js') : racine.Problemes;
  D.etapes[9] = [
    { nom: 'Les coups spéciaux', piece: 'K', de: 0, a: 1 },
    { nom: 'Gagner des pièces', piece: 'N', de: 2, a: 4 },
    { nom: 'Les longues lignes', piece: 'B', de: 5, a: 7 },
    { nom: 'Voir plus loin', piece: 'Q', de: 8, a: 10 },
    { nom: 'Les finales', piece: 'R', de: 11, a: 13 },
    { nom: 'La partie des maîtres', piece: 'K', de: 14, a: 14 }
  ];
  // coup : les seuls bons coups, écrits « départ arrivée ». Une position avec roque n'est jamais retournée.
  D[9] = [
    { type: 'special', piece: 'K', titre: 'Le roque', manches: [
      { texte: 'Mets ton roi à l’abri : fais le petit roque. Le roi avance de deux cases vers la tour, et la tour saute par-dessus lui.', positions: ['r1bqk2r/pppp1ppp/2n2n2/2b1p3/2B1P3/3P1N2/PPP2PPP/RNBQK2R w KQkq - 0 1 e1g1', 'rnbqk2r/ppp1bppp/4pn2/3p4/3P4/5NP1/PPP1PPBP/RNBQK2R w KQkq - 0 1 e1g1'] },
      { texte: 'Cette fois, fais le grand roque : le roi avance de deux cases vers la tour la plus éloignée.', positions: ['r3kbnr/pppqpppp/2n5/3p1b2/3P1B2/2N5/PPPQPPPP/R3KBNR w KQkq - 0 1 e1c1', 'r1bqk2r/ppp1bppp/2np1n2/4p1B1/4P3/2NP4/PPPQ1PPP/R3KBNR w KQkq - 0 1 e1c1'] },
      { texte: 'Une seule sorte de roque est possible ici : regarde quelles cases les pièces noires surveillent. Mets ton roi à l’abri.', positions: ['4kr2/ppp3pp/8/8/8/8/PPP3PP/R3K2R w KQ - 0 1 e1c1', '3rk3/ppp3pp/8/8/8/8/PPP3PP/R3K2R w KQ - 0 1 e1g1', '4k3/ppp3pp/b7/8/8/8/PPP3PP/R3K2R w KQ - 0 1 e1c1'] }],
      retiens: 'Le roque met le roi à l’abri et sort une tour. Il faut que ni le roi ni la tour n’aient bougé, que le chemin soit libre, et que le roi ne traverse aucune case attaquée.' },
    { type: 'special', piece: 'P', titre: 'La prise en passant', manches: [
      { texte: 'Le pion noir en d5 vient d’avancer de deux cases, juste à côté du tien. Prends-le en passant, comme s’il n’avait avancé que d’une case !', positions: ['rnbqkbnr/ppp2ppp/4p3/3pP3/8/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 1 e5d6', '4k3/pp3ppp/8/3pP3/8/8/PP3PPP/4K3 w - d6 0 1 e5d6'] },
      { texte: 'Le pion noir en g5 vient d’avancer de deux cases. Prends-le en passant !', positions: ['4k3/5p1p/8/5Pp1/8/8/6PP/4K3 w - g6 0 1 f5g6', 'r3k2r/pp3p1p/8/5PpP/8/8/PP4P1/R3K2R w - g6 0 1 f5g6 h5g6'] }],
      retiens: 'Quand un pion avance de deux cases et arrive à côté d’un pion adverse, celui-ci peut le prendre en passant, en diagonale. Mais seulement au coup suivant !' },
    { type: 'tactique', theme: 'prise', piece: 'Q', titre: 'La bonne prise', pool: 'prise', fois: 3, texte: 'Plusieurs prises sont possibles, une seule rapporte vraiment. Compte : pion 1, cavalier et fou 3, tour 5, dame 9.',
      retiens: 'Un pion vaut 1 point, un cavalier ou un fou 3, une tour 5, une dame 9. Avant de capturer, compte ce que tu gagnes et ce que l’adversaire reprend.' },
    { type: 'tactique', theme: 'fourchette', piece: 'N', titre: 'La fourchette du cavalier', pool: 'cavalier', fois: 3, texte: 'Trouve la case d’où ton cavalier attaque deux pièces à la fois.',
      retiens: 'Une fourchette attaque deux pièces en même temps : l’adversaire n’en sauve qu’une. Le cavalier en est le champion.' },
    { type: 'tactique', theme: 'fourchette', piece: 'Q', titre: 'D’autres fourchettes', pool: 'fourchette', fois: 3, texte: 'Toutes les pièces savent faire une fourchette. Attaque deux pièces d’un seul coup !',
      retiens: 'La dame, la tour, le fou, le roi et même le pion peuvent faire une fourchette. Un échec qui attaque aussi une autre pièce est souvent le meilleur.' },
    { type: 'tactique', theme: 'clouage', piece: 'B', titre: 'Le clouage', pool: 'clouage', fois: 3, texte: 'Trouve le coup qui cloue une pièce noire : si elle bouge, une pièce plus précieuse est prise derrière elle.',
      retiens: 'Une pièce clouée protège, sans le vouloir, une pièce plus précieuse placée derrière elle. Si c’est le roi, elle n’a même pas le droit de quitter la ligne.' },
    { type: 'tactique', theme: 'enfilade', piece: 'R', titre: 'L’enfilade', pool: 'enfilade', fois: 3, texte: 'Attaque une pièce précieuse : quand elle s’écarte, tu prends celle qui est derrière.',
      retiens: 'L’enfilade est un clouage à l’envers : la pièce la plus précieuse est devant. Elle doit s’écarter, et celle de derrière est prise.' },
    { type: 'tactique', theme: 'decouverte', piece: 'B', titre: 'L’attaque à la découverte', pool: 'decouverte', fois: 3, texte: 'Déplace une pièce qui en cachait une autre : c’est celle de derrière qui attaque !',
      retiens: 'À la découverte : une pièce s’en va et ouvre la ligne d’une autre. Deux menaces d’un seul coup, une pour chaque pièce.' },
    { type: 'mat', piece: 'Q', titre: 'Mat en un coup', pool: 'mat1', fois: 3, texte: 'Il y a plusieurs échecs, mais un seul mat. Vérifie chaque case de fuite du roi noir.',
      retiens: 'Pour vérifier un mat, pose trois questions : le roi peut-il fuir ? Peut-on capturer l’attaquant ? Peut-on faire barrage ?' },
    { type: 'mat2', piece: 'R', titre: 'Mat en deux coups', pool: 'mat2', fois: 2, texte: 'Trouve le premier coup : quoi que répondent les noirs, tu feras mat au coup suivant.',
      retiens: 'Pour un mat en deux, cherche d’abord à enlever ses cases de fuite au roi. Le meilleur premier coup n’est pas toujours un échec.' },
    { type: 'mat2', piece: 'Q', titre: 'Mat en deux : les grands problèmes', pool: 'mat2dur', fois: 2, texte: 'Mat en deux coups. Imagine chaque réponse des noirs avant de jouer.',
      retiens: 'Réfléchir comme un maître : si je joue ici, que répond-il ? Et ensuite, que puis-je faire ?' },
    { type: 'finale', piece: 'R', titre: 'La finale des deux tours', pieces: 'RR', texte: 'Le roi noir est seul. Avec tes deux tours, repousse-le vers le bord, rangée par rangée, puis fais mat.',
      retiens: 'Avec deux tours, c’est l’escalier : l’une garde une rangée, l’autre donne échec sur la suivante. Si le roi s’approche d’une tour, éloigne-la à l’autre bout de la rangée.' },
    { type: 'finale', piece: 'Q', titre: 'La finale de la dame', pieces: 'Q', texte: 'Enferme le roi noir avec ta dame, puis amène ton roi pour l’aider. Attention au pat !',
      retiens: 'La dame enferme le roi au bord, puis ton roi vient l’aider à faire mat. Laisse toujours une case au roi noir tant qu’il n’est pas en échec, sinon c’est pat.' },
    { type: 'finale', piece: 'R', titre: 'La finale de la tour', pieces: 'R', texte: 'Une tour et un roi suffisent pour gagner. Ta tour dessine une boîte autour du roi noir : rends-la de plus en plus petite.',
      retiens: 'La tour ferme la boîte, le roi pousse. Quand les deux rois sont face à face, un échec de la tour fait reculer le roi noir.' },
    { type: 'partie', piece: 'K', titre: 'La partie des maîtres', mini: 2, texte: 'Une vraie partie contre un adversaire sérieux : l’écuyer, le chevalier, ou la grande maîtresse.',
      retiens: 'Avant chaque coup, cherche les échecs, les prises et les menaces : les tiennes, puis celles de l’adversaire.' }
  ];
  var tirerAvant = D.tirer, jugerAvant = D.juger, positionAvant = D.position;
  function k(c) { return c.charCodeAt(0) - 97 + (8 - +c.charAt(1)) * 8; }
  function lire(ligne) { var m = /^(\S+)( w \S+ \S+ \d+ \d+)?((?: [a-h][1-8][a-h][1-8])+)$/.exec(ligne); return { fen: m[1] + (m[2] || ' w - - 0 1'), coups: m[3].trim().split(' ').map(function (c) { return [k(c.slice(0, 2)), k(c.slice(2))]; }) }; }
  function flip(i) { return i - i % 8 + 7 - i % 8; }
  function retourner(m) { return { fen: m.fen.replace(/^\S+/, function (p) { return p.split('/').map(function (r) { return r.split('').reverse().join(''); }).join('/'); }), coups: m.coups.map(function (c) { return [flip(c[0]), flip(c[1])]; }), texte: m.texte }; }
  D.lire = lire; D.retourner = retourner;
  D.tirer = function (d, h) {
    h = h || Math.random; var l, r = [], i, n, m;
    if (d.type === 'finale') return [{ fen: T.finale(d.pieces, h) }];
    if (d.type === 'special') return d.manches.map(function (x) { m = lire(x.positions[Math.floor(h() * x.positions.length)]); m.texte = x.texte; return m; });
    if (!d.pool) return tirerAvant(d, h);
    l = P[d.pool]; n = Math.floor(l.length / d.fois);      // la liste va du plus léger au plus chargé : une position dans chaque tranche
    for (i = 0; i < d.fois; i++) { m = lire(l[i * n + Math.floor(h() * n)]); r.push(h() < 0.5 ? retourner(m) : m); }
    return r;
  };
  D.position = function (d) { return d.type === 'partie' || !d.pool && d.type !== 'finale' && d.type !== 'special' ? positionAvant.apply(D, arguments) : E.depuisFEN(D.tirer(d)[0].fen); };
  // manche : ce que D.tirer a rendu. Pour un mat en deux, manche.temps vaut 1 au second coup.
  D.juger = function (type, s, m, manche) {
    if (type === 'mat2' && manche.temps) type = 'mat';
    if (type !== 'tactique' && type !== 'special' && type !== 'mat2') return jugerAvant(type, s, m);
    if (manche.coups.some(function (c) { return c[0] === m.de && c[1] === m.a; })) return { ok: true };
    return { ok: false, raison: type };
  };
  // les noms, au masculin et au féminin
  D.TON = { K: 'ton roi', Q: 'ta dame', R: 'ta tour', B: 'ton fou', N: 'ton cavalier', P: 'ton pion' };
  if (node) module.exports = D;
})(this);
