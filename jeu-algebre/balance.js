/* Les énigmes de balance : la case vide, la boîte ou x, et deux balances à la fois. Tout ce qui se voit sort de l'état (algebre.js) ; la balance penche selon le poids calculé.
 * Un atelier reçoit l'énigme e et la table Z de jeu.js, et rend { aide, defaire, toucher(zone), etat }. */
(function () {
  'use strict';
  var A = window.Algebre, D = window.Dessins, F = window.Ateliers = {}, AUTRE = { G: 'D', D: 'G' }, NOM = { G: 'gauche', D: 'droite' };
  function pl(n, mot) { return n + ' ' + mot + (Math.abs(n) > 1 ? 's' : ''); }
  function boites(n, l) { return l === 'y' ? n > 1 ? n + ' boîtes bleues' : 'une boîte bleue' : n > 1 ? n + ' boîtes' : 'une boîte'; }
  F.pl = pl;
  // un tas de nombre : dizaines et billes, ou ballons. Il reste toujours de une à dix billes libres, pour pouvoir en enlever une.
  function nombres(n, fixe, un) {
    if (n < 0) return [{ sorte: 'ballon', n: -n }]; if (!n) return []; var d = Math.floor((n - 1) / 10), u = n - 10 * d; if (!d) return [{ sorte: 'bille', n: u, fixe: fixe }];
    if (!un) return [{ sorte: 'dix', n: d, fixe: fixe }, { sorte: 'bille', n: u, fixe: fixe }]; var a = D.tas('dix', d), b = D.tas('bille', u); return [{ sorte: 'bille', svg: '<g transform="translate(' + -b.l / 2 + ' 0)">' + a.svg + '</g><g transform="translate(' + a.l / 2 + ' 0)">' + b.svg + '</g>', l: a.l + b.l + 4, n: n }];
  }
  function zones(l, c, dit, ou) {      // les objets d'un plateau, et la zone du doigt de chaque tas
    return l.map(function (z) { var nom = dit(z); return '<g' + (nom ? ' data-g="' + (ou || '') + c + ' ' + z.sorte + '" data-tire="' + z.sorte + '" role="button" tabindex="0" aria-label="' + nom + '"' : ' data-g="' + (ou || '') + c + ' ' + z.sorte + '"') + '><rect class="zone" x="' + (z.x - z.l / 2 + 0.5).toFixed(1) + '" y="-94" width="' + (z.l - 1).toFixed(1) + '" height="94" rx="10"/>' + z.svg + '</g>'; }).join('');
  }

  /* ---------- la case vide ---------- */
  F['case'] = function (e, Z) {
    var m = 0, trop = 0, aides = 0, som = function (l) { return l.reduce(function (a, b) { return a + b; }, 0); }, Y = 44, C = 116, bal, pd = function (c) { return som(e[c]) + (e.ou === c ? m : 0); };
    function ecrit(c) { var l = e[c].map(String); if (e.ou === c) l.splice(e.rang ? l.length : 0, 0, '[' + (m || '?') + ']'); return l.join(' + '); }
    function phrase() { return ecrit('G') + ' ' + A.signe(pd('G'), pd('D')) + ' ' + ecrit('D'); }
    function boite() { for (var s = D.r(-36, -56, 72, 56, 10, 'rgba(255,255,255,.72)', ' stroke="#8a63e6" stroke-width="3" stroke-dasharray="7 5"'), i = 0; i < m; i++) s += D.bille((i % 4 - 1.5) * 16.6, -11 - Math.floor(i / 4) * 16.6, 8); return s + (m ? '' : D.t(0, -17, '?', 34, '#6b41c4')); }
    function contenu(c) {
      var l = []; e[c].forEach(function (n) { l = l.concat(nombres(n, true)); }); if (e.ou === c) l.splice(e.rang ? l.length : 0, 0, { sorte: 'case', svg: boite(), l: 74, n: m });
      return zones(D.charger(l, 46), c, function (z) { return z.sorte === 'case' ? 'La case : ' + pl(m, 'bille') + '. Toucher pour en enlever une' : ''; });
    }
    function voir(neuf) {
      if (neuf) { Z.scene(D.fond(240, 212) + '<g class="bal">' + D.balance({ y: Y, corde: C, sol: 222, G: '', D: '' }) + '</g>', 360, 240); bal = Z.balance('.bal', Y, C); }
      ['G', 'D'].forEach(function (c) { Z.remplir('.charge-' + c, contenu(c)); }); bal.vers(A.angle(pd('G'), pd('D')), neuf); Z.cahier([{ t: phrase(), grand: 1 }]);
    }
    function bouge(k) {
      if (m + k < 0 || m + k > 12) return; m += k; Z.bruit(k > 0 ? 'pose' : 'enleve'); if (k > 0 && m === e.r + 1) trop++; voir(); var d = pd(e.ou) - pd(AUTRE[e.ou]);
      Z.bientot(d ? 900 : 700, function () {
        if (!d) { Z.bruit('droit'); return Z.gagne({ net: trop < 3 && !aides, dit: 'Oui, elle est droite ! ' + A.lire(phrase()) + '.' }); }
        Z.dire(d > 0 ? 'Oh ! C’est trop lourd dans la case. Touche la case pour enlever une bille.' : 'La case est encore trop légère. Ajoute des billes.', 'doute');
      });
    }
    voir(true); Z.paniers([{ c: e.ou, nom: 'Ajouter une bille', f: function () { bouge(1); } }]);
    return { dit: 'La balance penche ! Mets des billes dans la case pour qu’elle soit droite.', toucher: function (g) { if (/case/.test(g)) { if (m) bouge(-1); else Z.dire('La case est vide. Ajoute des billes avec le bouton.'); } else Z.dire('Ces billes vertes sont collées. C’est la case qu’il faut remplir.'); },
      aide: function () { aides++; var a = Math.max(pd('G'), pd('D')); if (m > e.r) return 'Il y en a trop : enlève des billes de la case, une par une.'; return m === e.r ? 'Regarde : elle est droite !' : 'Compte à partir de ' + (som(e[e.ou]) + m) + ' pour arriver à ' + a + '. Il manque ' + pl(e.r - m, 'bille') + '.'; },
      etat: function () { return { m: m, reste: e.r - m }; } };
  };

  /* ---------- la boîte mystère, puis la lettre x ---------- */
  F.balance = function (e, Z) {
    var b = { G: A.copie(e.G), D: A.copie(e.D) }, boite = !!e.boite, sur = A.copie(b), lignes = [{ t: A.ecrire(b, boite) }], piles = [], gestes = 0, fautes = 0, aides = 0, mini = A.compter(b), verrou = false, ouvert = null, Y = 44, C = 116, bal, quoi = 'n', k = 1, l = boite ? 'boîte' : 'x', tour = 0, seq = 0;
    function poids(c) { return A.poids(b[c], e.X); }
    function contenu(c) {
      var s = b[c], z = []; if (s.x) z.push(ouvert === c ? { sorte: 'x', svg: D.boite('x', 64, true, (function () { for (var t = '', n = Math.abs(e.X), i = 0, q = Math.min(n, 10); i < q; i++) t += e.X > 0 ? D.bille((i % 5 - 2) * 11.5, -30 - Math.floor(i / 5) * 12, 6) : '<ellipse cx="' + (i % 5 - 2) * 11.5 + '" cy="' + (-32 - Math.floor(i / 5) * 13) + '" rx="5.500" ry="7" fill="url(#ballon)"' + D.S2 + '/>'; return t; })(), String(e.X).replace('-', '−')), l: 84, n: 1 } : { sorte: 'x', n: s.x, fixe: boite ? 'boite' : 'x' });
      return zones(D.charger(z.concat(nombres(s.n)), 49), c, function (q) { return { x: boites(q.n) + (boite ? '' : ' x'), dix: pl(q.n, 'poids').replace('poidss', 'poids') + ' de dix', bille: pl(q.n, 'bille'), ballon: pl(q.n, 'ballon') }[q.sorte] + ', à ' + NOM[c] + '. Toucher pour enlever'; });
    }
    function cahier() { var s = A.signe(poids('G'), poids('D')), l = lignes.slice(); if (s !== '=') l.push({ t: A.ecrire(b, boite, s), penche: 1 }); l[l.length - 1] = Object.assign({ grand: 1 }, l[l.length - 1]); Z.cahier(l); }
    function voir(neuf) {
      if (neuf) { Z.scene(D.fond(240, 212) + '<g class="bal">' + D.balance({ y: Y, corde: C, sol: 222, G: '', D: '' }) + '</g>', 360, 240); bal = Z.balance('.bal', Y, C); }
      ['G', 'D'].forEach(function (c) { Z.remplir('.charge-' + c, contenu(c)); }); bal.vers(A.angle(poids('G'), poids('D')), neuf); cahier();
    }
    function garder() { piles.push({ b: A.copie(b), sur: A.copie(sur), lignes: lignes.slice() }); if (piles.length > 60) piles.shift(); }
    function defaire() { var p = piles.pop(); if (!p || verrou) return; seq++; b = p.b; sur = p.sur; lignes = p.lignes; Z.bruit('enleve'); voir(); Z.oublier(); Z.dire(poids('G') === poids('D') ? A.lire(A.ecrire(b, boite)) + '.' : 'On revient un geste en arrière.'); }
    function note() {      // le geste qui mène de la dernière ligne à celle-ci, s'il est le même des deux côtés
      var g = { x: b.G.x - sur.G.x, n: b.G.n - sur.G.n }, d = { x: b.D.x - sur.D.x, n: b.D.n - sur.D.n }; if (g.x !== d.x || g.n !== d.n) return ''; var t = []; if (g.x) t.push((g.x < 0 ? '− ' : '+ ') + (boite ? boites(Math.abs(g.x)) : (Math.abs(g.x) > 1 ? Math.abs(g.x) : '') + 'x')); if (g.n) t.push((g.n < 0 ? '− ' : '+ ') + Math.abs(g.n)); return t.join(' et ');
    }
    function noter(n) { if (n !== lignes[lignes.length - 1].n || !n) gestes++; lignes.push({ t: A.ecrire(b, boite), n: n }); sur = A.copie(b); }
    function suite() {      // après un geste : la ligne s'écrit quand la balance est droite
      var ici = ++seq, dif = poids('G') - poids('D'), bouge = JSON.stringify(b) !== JSON.stringify(sur); if (!dif && bouge) noter(note()); voir(); var fin = !dif && A.trouve(b); if (fin) verrou = true;
      Z.bientot(fin ? 600 : dif ? 900 : 350, function () {
        if (ici !== seq) return; if (fin) return finir(); if (!dif) { Z.bruit('droit'); return Z.dire('Elle est droite. ' + A.lire(A.ecrire(b, boite)) + '.', 'bravo'); }
        Z.dire('Elle penche à ' + (dif > 0 ? 'gauche' : 'droite') + ' : ce côté est plus lourd. Fais pareil de l’autre côté !', 'doute');
      });
    }
    function verif(c) { var x = e.X < 0 ? '(−' + -e.X + ')' : e.X, s = e[c].x ? (e[c].x > 1 ? e[c].x + ' × ' : '') + (e[c].x > 1 ? x : String(e.X).replace('-', '−')) : ''; return s + (e[c].n || !s ? s ? (e[c].n > 0 ? ' + ' : ' − ') + Math.abs(e[c].n) : String(e[c].n).replace('-', '−') : ''); }
    function finir() {
      ouvert = b.G.x ? 'G' : 'D'; voir(); var v = verif('G') + ' = ' + verif('D'), q = String(e.X).replace('-', 'moins ');
      Z.gagne({ net: !fautes && !aides && gestes <= mini + 2, lignes: [{ t: v, ok: 1 }], dit: (boite ? 'La boîte s’ouvre : il y a ' + pl(e.X, 'bille') + ' !' : 'Trouvé : x égale ' + q + '.') + ' On vérifie : ' + A.lire(v) + '. C’est juste !' });
    }
    function toucher(g) {
      if (verrou) return; var p = g.split(' '), c = p[0], s = p[1]; if (s === 'x' && b.G.x + b.D.x === 1) return Z.dire(boite ? 'Garde la boîte : c’est elle qu’on cherche ! Enlève ce qu’il y a autour.' : 'Garde ce x : c’est lui qu’on cherche ! Enlève ce qu’il y a autour.');
      garder(); if (s === 'x') b[c].x--; else b[c].n += s === 'dix' ? -10 : s === 'bille' ? -1 : 1; Z.bruit('enleve'); suite();
    }
    function poser(c) { if (verrou) return; if (b[c].n >= 60) return; garder(); b[c].n++; Z.bruit('pose'); suite(); }
    function operer(sens) {
      if (verrou) return; var q = {}; q[quoi] = sens * k;
      if (quoi === 'x' && sens < 0 && Math.min(b.G.x, b.D.x) < k) return refus('Il n’y a pas ' + (k > 1 ? k + ' x' : 'de x') + ' de chaque côté.');
      if (quoi === 'x' && sens > 0 && Math.max(b.G.x, b.D.x) + k > 6) return refus('Il n’y a plus de place pour d’autres boîtes.');
      if (quoi === 'n' && !e.ballons && sens < 0 && Math.min(b.G.n, b.D.n) < k) return refus('Il n’y a pas ' + pl(k, 'bille') + ' de chaque côté. Choisis un nombre plus petit.');
      if (Math.min(b.G.n, b.D.n) + (quoi === 'n' ? sens * k : 0) < -40 || Math.max(b.G.n, b.D.n) + (quoi === 'n' ? sens * k : 0) > 90) return refus('C’est trop pour ma balance ! Choisis un nombre plus petit.');
      garder(); A.ajouter(b, q); Z.bruit(sens > 0 ? 'pose' : 'enleve'); if (poids('G') !== poids('D')) sur = A.ajouter(sur, q); suite();
    }
    function refus(t) { fautes++; Z.bruit('non'); Z.dire(t, 'doute'); }
    function partager(n) {
      if (verrou) return; if (poids('G') !== poids('D')) return refus('Elle penche. Remets-la droite, puis partage.');
      if (!A.partageable(b, n)) { var r = null; ['G', 'D'].forEach(function (c) { if (!r && b[c].n % n) r = 'Partager ' + pl(Math.abs(b[c].n), b[c].n < 0 ? 'ballon' : 'bille') + ' en ' + n + ' : il en reste ' + Math.abs(b[c].n) % n + '. Ça ne tombe pas juste.'; }); return refus(r && A.indice(b).op !== 'partager' ? r + ' Enlève d’abord ce qui est seul à côté.' : r || 'On ne peut pas partager ' + boites(b.G.x || b.D.x) + ' en ' + n + ' sans la couper.'); }
      if (!b.G.x && !b.D.x) return; garder(); verrou = true; var ici = tour; A.partager(b, n); Z.bruit('part');
      ['G', 'D'].forEach(function (c) { for (var z = [], i = 0, s = b[c]; i < n; i++) { var x = s.x ? D.tas('x', s.x, boite ? 'boite' : 'x') : { svg: '', l: 0 }, q = s.n < 0 ? D.tas('ballon', -s.n) : s.n > 10 ? { svg: D.dix(0, 0, 40, 32, 0, s.n), l: 42 } : D.tas('bille', s.n), L = x.l + q.l; z.push({ sorte: 'part', n: 1, l: Math.max(L, 24) + 12, svg: '<g class="part' + (i ? ' part-va' : '') + '">' + D.r(-L / 2 - 5, -88, L + 10, 88, 9, 'rgba(255,255,255,.5)', ' stroke="#2c9a55" stroke-width="2.500" stroke-dasharray="5 4"') + '<g transform="translate(' + (x.l - L) / 2 + ' 0)">' + x.svg + '</g><g transform="translate(' + (L - q.l) / 2 + ' 0)">' + q.svg + '</g></g>' }); } Z.remplir('.charge-' + c, zones(D.charger(z, 20), c, function () { return ''; })); });
      Z.apres(1000, function () { if (ici !== tour) return; verrou = false; noter('÷ ' + n); sur = A.copie(b); voir(); var fin = A.trouve(b); if (fin) { verrou = true; Z.apres(500, finir); } else Z.dire(n + ' parts pareilles : on en garde une de chaque côté. ' + A.lire(A.ecrire(b, boite)) + '.', 'bravo'); });
    }
    voir(true); if (e.panier) Z.paniers(['G', 'D'].map(function (c) { return { c: c, nom: 'Ajouter une bille à ' + NOM[c], f: function () { poser(c); } }; }));
    if (e.operer) { var rang = [Z.compteur({ nom: 'Combien', v: k, min: 1, max: 30, f: function (v) { k = v; } })]; if (e.lettre) rang.push(Z.choix([['n', 'billes'], ['x', 'x']], quoi, function (v) { quoi = v; })); rang.push(Z.bouton('Enlever des deux côtés', 'un moins', function () { operer(-1); })); if (e.ballons) rang.push(Z.bouton('Ajouter des deux côtés', 'plus', function () { operer(1); })); Z.rang(rang, 'operer'); }
    if (e.partager) Z.rang([Z.mot('Partager en')].concat([2, 3, 4, 5].map(function (n) { return Z.bouton(String(n), 'petit part-' + n, function () { partager(n); }, 'Partager les deux côtés en ' + n); })), 'partager');
    var et = A.lire(A.ecrire(b, boite)) + '. ', D0 = { 'boite-1': 'Combien de billes dans la boîte ? Touche les billes pour les enlever, et garde la balance bien droite.', 'boite-2': et + 'Enlève le même nombre des deux côtés pour libérer la boîte.', 'boite-3': 'Ces boîtes sont toutes pareilles. Partage les deux côtés pour n’en garder qu’une !', 'boite-4': et + 'Des boîtes pareilles, et des billes seules. Libère une boîte !', 'x-1': et + 'La boîte s’appelle maintenant x. Trouve combien elle vaut !', 'x-2': et + 'Il y a des x des deux côtés. Garde x tout seul d’un côté !', 'x-3': et + 'Un ballon tire vers le haut : il enlève une bille. Fais partir les ballons !', 'x-4': et + 'Attention : la boîte peut cacher des ballons, et x être sous zéro !' };
    return { dit: D0[e.id], toucher: toucher, defaire: defaire,
      aide: function () {
        aides++; var i; if (poids('G') !== poids('D')) return 'La balance penche. Enlève ou ajoute la même chose de l’autre côté, ou touche la flèche pour revenir en arrière.'; i = A.indice(b); if (!i) return 'C’est fini, regarde !';
        if (i.op === 'partager') return 'Il y a ' + boites(i.k) + ' pareilles. Partage les deux côtés en ' + i.k + '.'; if (i.quoi === 'x') return 'Il y a des x des deux côtés. Enlève ' + i.k + ' x à gauche, et ' + i.k + ' x à droite.';
        return i.op === 'enlever' ? 'À côté de ' + (boite ? 'la boîte' : 'x') + ', il y a ' + pl(i.k, 'bille') + '. Enlève ' + i.k + ' des deux côtés.' : 'Il y a ' + pl(i.k, 'ballon') + '. Ajoute ' + pl(i.k, 'bille') + ' des deux côtés : chaque bille fait partir un ballon.';
      }, etat: function () { return { b: A.copie(b), droite: poids('G') === poids('D'), lignes: lignes.length, verrou: verrou, pas: verrou ? null : A.indice(b) }; } };
  };

  /* ---------- deux balances ---------- */
  F.systeme = function (e, Z) {
    var s = { A: A.copie(e.A), B: A.copie(e.B) }, mini = A.compterPas(s), gestes = 0, fautes = 0, aides = 0, piles = [], notes = { A: '', B: '' }, bal = {}, verrou = false, H = { A: [22, 100], B: [22, 100] };
    var BL = { x: 'orange', y: 'bleue' };
    function contenu(p, c) { var q = s[p][c], z = []; if (q.x) z.push({ sorte: 'x', n: q.x, fixe: 'x' }); if (q.y) z.push({ sorte: 'y', n: q.y }); return zones(D.charger(z.concat(nombres(q.n, false, true)), 54), c, function (o) { return (o.sorte === 'x' || o.sorte === 'y' ? pl(o.n, 'boîte') + ' ' + o.sorte : pl(o.n, o.sorte)) + ', balance ' + p + ', à ' + NOM[c]; }, p); }
    function voir(neuf) {
      if (neuf) { Z.scene(D.fond(340, 316) + ['A', 'B'].map(function (p, i) { return (i ? D.r(-600, 156, 1560, 10, 2, 'url(#bois)') : '') + '<g transform="translate(0 ' + i * 168 + ')"><g class="bal-' + p + '">' + D.balance({ y: H[p][0], corde: H[p][1], sol: 152, G: '', D: '', nom: p }) + '</g></g>'; }).join(''), 360, 330); ['A', 'B'].forEach(function (p) { bal[p] = Z.balance('.bal-' + p, H[p][0], H[p][1]); }); }
      ['A', 'B'].forEach(function (p) { ['G', 'D'].forEach(function (c) { Z.remplir('.bal-' + p + ' .charge-' + c, contenu(p, c)); }); bal[p].vers(0, neuf); }); Z.cahier(['A', 'B'].map(function (p) { return { t: A.ecrire(s[p]), nom: p, n: notes[p], grand: 1 }; }));
    }
    function garder() { piles.push({ s: A.copie(s), n: Object.assign({}, notes) }); }
    function refus(t) { fautes++; Z.bruit('non'); Z.dire(t, 'doute'); }
    function apres(p, n, bruit) {
      gestes++; notes = { A: '', B: '' }; notes[p] = n; Z.bruit(bruit); voir(); bal[p].secouer();
      if (A.fini(s)) { verrou = true; return Z.bientot(700, function () { var f = function (q) { return ['G', 'D'].map(function (c) { var o = e[q][c], t = []; if (o.x) t.push((o.x > 1 ? o.x + ' × ' : '') + e.X); if (o.y) t.push((o.y > 1 ? o.y + ' × ' : '') + e.Y); if (o.n) t.push(o.n); return t.join(' + '); }).join(' = '); }; Z.gagne({ net: !fautes && !aides && gestes <= mini + 2, lignes: [{ t: f('A'), nom: 'A', ok: 1 }, { t: f('B'), nom: 'B', ok: 1 }], dit: 'Trouvé : x égale ' + e.X + ' et y égale ' + e.Y + '. Je vérifie sur les deux balances : c’est juste !' }); }); }
      var r = A.trouve(s[p]); Z.bientot(300, function () { Z.dire(r ? r.l + ' vaut ' + r.v + ' ! Touche maintenant les boîtes ' + r.l + ' de l’autre balance.' : 'Balance ' + p + ' : ' + A.lire(A.ecrire(s[p])) + '.', 'bravo'); });
    }
    function toucher(g) {
      if (verrou) return; var p = g[0], c = g[1], q = g.split(' ')[1], u;
      if (q === 'x' || q === 'y') {
        u = A.seule(s[p === 'A' ? 'B' : 'A']); if (u && u.l === q) { garder(); A.remplacer(s, p, c, q); return apres(p, q + ' → ' + A.ecrireCote(u.autre), 'pose'); }
        if (s[p].G[q] && s[p].D[q]) { garder(); u = {}; u[q] = -1; A.ajouter(s[p], u); return apres(p, '− ' + q, 'enleve'); }
        if (A.trouve(s[p])) return Z.dire(q + ' vaut ' + A.trouve(s[p]).v + '. Sers-t’en sur l’autre balance : touche une boîte ' + q + '.');
        return Z.dire(e.enleverA ? 'On ne sait pas encore ce que vaut ' + q + '. Essaie d’enlever la balance A de la balance B.' : A.seule(s.A) ? 'La balance A dit ce que vaut ' + A.seule(s.A).l + '. Touche une boîte ' + BL[A.seule(s.A).l] + ' de la balance B.' : 'On ne sait pas encore ce que vaut ' + q + '.');
      }
      var o = s[p][c]; if (!o.x && !o.y) return Z.dire('Ce nombre est déjà tout seul de son côté. Regarde l’autre côté.'); garder(); u = -o.n; A.ajouter(s[p], { n: u }); apres(p, (u < 0 ? '− ' : '+ ') + Math.abs(u), 'enleve');
    }
    function partager(n) {
      if (verrou) return; var p = ['B', 'A'].filter(function (q) { return A.lettres(s[q]).length === 1 && !A.trouve(s[q]) && A.partageable(s[q], n); })[0] || ['B', 'A'].filter(function (q) { return A.partageable(s[q], n); })[0];
      if (!p) return refus('Aucune des deux balances ne se partage en ' + n + ' sans rien couper.'); garder(); A.partager(s[p], n); apres(p, '÷ ' + n, 'part');
    }
    function enleverA() {
      if (verrou) return; var m = A.manque(s), t = A.copie(s); if (m) return refus('Il n’y a pas assez de boîtes ' + BL[m] + 's sur la balance B pour enlever tout ce qui est sur A.'); A.enleverA(t); if (!A.lettres(t.B)) return refus('Il ne resterait plus rien sur la balance B !'); if (t.B.G.n < 0 || t.B.D.n < 0) return refus('Il n’y a pas assez de billes sur B.'); garder(); s = t; apres('B', '− A', 'enleve');
    }
    function fois(k) { if (verrou) return; if (['G', 'D'].some(function (c) { return Math.max(s.A[c].x, s.A[c].y) * k > 6 || Math.abs(s.A[c].n) * k > 90; })) return refus('La balance A serait trop chargée !'); garder(); A.fois(s.A, k); apres('A', '× ' + k, 'pose'); }
    voir(true); var r = []; if (e.fois) r.push(Z.bouton('A × 2', 'fois-2', function () { fois(2); }, 'Doubler la balance A'), Z.bouton('A × 3', 'fois-3', function () { fois(3); }, 'Tripler la balance A')); if (e.enleverA) r.push(Z.bouton('Enlever A de B', 'un enleverA', enleverA)); if (r.length) Z.rang(r, 'balances');
    Z.rang([Z.mot('Partager en')].concat([2, 3, 4, 5].map(function (n) { return Z.bouton(String(n), 'petit part-' + n, function () { partager(n); }, 'Partager une balance en ' + n); })), 'partager');
    return { dit: { 'deux-1': 'Deux balances droites. La balance A dit ce que vaut une boîte bleue. Touche une boîte bleue de B pour l’échanger !', 'deux-2': 'Les deux côtés de A pèsent pareil. Tu peux donc les enlever de B : elle restera droite !', 'deux-3': 'Trouve x et y ! Multiplie A pour avoir autant de boîtes d’une couleur que sur B, puis enlève A de B.' }[e.id], toucher: toucher,
      defaire: function () { var p = piles.pop(); if (!p || verrou) return; s = p.s; notes = p.n; Z.oublier(); Z.bruit('enleve'); voir(); Z.dire('On revient un geste en arrière.'); },
      aide: function () { aides++; var i = A.pas(s); if (!i) return 'C’est fini, regarde !'; if (i.op === 'remplacer') return 'Tu sais ce que vaut ' + i.l + '. Touche une boîte ' + BL[i.l] + ' de la balance ' + i.ou + '.'; if (i.op === 'fois') return 'Multiplie la balance A par ' + i.k + ' : une couleur sera en même nombre sur A et sur B.'; if (i.op === 'enleverA') return 'Enlève la balance A de la balance B : une couleur va disparaître.'; if (i.op === 'partager') return 'Sur la balance ' + i.ou + ', partage en ' + i.k + '.'; return 'Sur la balance ' + i.ou + ', touche ce qui est à côté des boîtes, pour l’enlever des deux côtés.'; },
      etat: function () { return { s: A.copie(s), verrou: verrou, pas: verrou ? null : A.pas(s) }; } };
  };
})();
