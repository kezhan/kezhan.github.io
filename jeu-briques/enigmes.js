/* Les trois questions. Chacune commence par un pari, montre ce que le calcul donne (pieces.js), laisse l'enfant agir, puis envoie à la vraie table.
 * mur : des joints alignés font des tours séparées ; un seul rang décalé, et tout se tient. deux : combien de façons d'accrocher deux briques (3, 8 ou 24 selon le niveau, comptées par pieces.js). pont : la brique à cheval, puis jusqu'où avancer dans le vide.
 * X : tout ce que jeu.js prête (vue, dit, outils, toucher…). X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Enigmes = {}; E.vrai = {
    mur: 'Monte deux petits murs : l’un aux joints alignés, l’autre croisé. Pousse-les du doigt, au même endroit. Puis, dehors, regarde un mur de briques : où sont les joints ?',
    deux: 'Prends deux briques pareilles. Combien de façons trouves-tu sans l’écran ? Dessine-les pour ne pas compter deux fois la même.',
    pont: 'Deux piles, un trou, et une pomme. Garde la main tout près : elle roule ! Et un gros livre, ton pont le porte-t-il ?'
  };
  function P(t, x, z, y, r, c) { return { t: t, x: x, z: z, y: y, r: r, c: c }; }

  /* ---------- le mur ---------- */
  var COUL = ['rouge', 'jaune', 'bleu', 'vert', 'orange', 'ciel'];
  function mur(x, z, n, decale) { var l = []; decale.forEach(function (d, k) { var c = k % 2 ? 'orange' : 'rouge', i; if (!d) for (i = 0; i < n; i++) l.push(P('b24', x + i * 4, z, k * 3, 0, c)); else { l.push(P('b22', x, z, k * 3, 0, c)); for (i = 0; i < n - 1; i++) l.push(P('b24', x + 2 + i * 4, z, k * 3, 0, c)); l.push(P('b22', x + n * 4 - 2, z, k * 3, 0, c)); } }); return l; }
  E.construireMur = mur;
  E.mur = function (X) {
    var K = X.K, v = X.vue, rang = document.getElementById('scene').clientWidth > document.getElementById('scene').clientHeight * 1.25, n = 3, A = mur(0, 0, n, [0, 0, 0, 0]), B = mur(rang ? 14 : 0, rang ? 0 : -7, n, [0, 1, 0, 1]), occupe = false; X.etat.phase = 'pari';
    v.poser(A.concat(B)); v.cote(rang ? 0.25 : 0.5, rang ? 0.32 : 0.55); X.outils(choix(), { a: function () { parier('a'); }, b: function () { parier('b'); } }); X.toucher(function (q) { if (q.i >= 0) parier(q.i < A.length ? 'a' : 'b'); });
    function choix() { return '<button type="button" class="gros clair" data-a="a" aria-label="Le mur aux joints alignés">' + X.D.iso(mur(0, 0, 2, [0, 0, 0])).replace('<svg', '<svg width="96" height="66"') + '</button><button type="button" class="gros clair" data-a="b" aria-label="Le mur aux joints croisés">' + X.D.iso(mur(0, 0, 2, [0, 1, 0])).replace('<svg', '<svg width="96" height="66"') + '</button>'; }
    X.dit(['Je pousse ces deux murs. Lequel va se casser ? Touche-le.', 'Deux murs, presque autant de briques. Je les pousse du doigt : lequel se casse ?', 'Mêmes hauteurs, mêmes longueurs. Un seul va s’ouvrir quand je pousse. Lequel, et pourquoi ?'][X.niv], 'cherche');
    function parier(q) {
      if (occupe) return; occupe = true; X.etat.phase = 'pousse'; X.toucher(null); X.outils('', {}); X.resultat(q === 'a'); X.dit(q === 'a' ? 'On pousse… Regarde !' : 'Tu crois ? On pousse les deux…', 'cherche'); var ia = A.map(function (_, i) { return i; }), ib = B.map(function (_, i) { return i + A.length; }), tours = K.morceaux(A);
      v.secouer(ia.concat(ib), function () { v.teindre(function (i) { if (i >= A.length) return 'vert'; for (var k = 0; k < tours.length; k++) if (tours[k].indexOf(i) >= 0) return COUL[k]; }); X.S.bruit('non'); v.chute(tours, function (ids, g) { return [g - 1, 1.4]; }, function () {
        X.etat.phase = 'vu'; X.outils(X.gros('suite', 'Et moi, je le répare !'), { suite: reparer }); X.dit((q === 'a' ? 'Oui ! ' : 'C’est l’autre ! ') + ['Le mur cassé, c’était trois tours l’une à côté de l’autre. Rien ne les attachait !', 'Aux joints alignés, ce sont ' + tours.length + ' tours côte à côte : rien ne les relie. Croisé, chaque brique en tient deux.', 'Un joint aligné de haut en bas est une coupure. Croisé, le mur ne fait qu’un seul morceau.'][X.niv], q === 'a' ? 'joie' : 'oups');
      }); });
    }
    function reparer() {
      var d = [0, 0, 0, 0], pas = 0; X.etat.phase = 'repare'; occupe = false; dessiner(); X.toucher(function (q) { if (q.i >= 0) decaler(v.liste()[q.i].y / 3); });
      X.dit(['Décale un rang : touche-le. Je pousserai après.', 'Ces quatre rangs sont alignés. Décale-les pour que tout se tienne, puis pousse.', 'Quatre rangs alignés. Quel est le plus petit nombre de rangs à décaler pour n’avoir qu’un seul morceau ?'][X.niv], 'cherche');
      function dessiner() { var l = mur(0, 0, n, d), g = K.morceaux(l); v.poser(l); v.cote(0.4, 0.35); v.teindre(function (i) { for (var k = 0; k < g.length; k++) if (g[k].indexOf(i) >= 0) return COUL[k]; }); X.etat.d = d.slice(); X.etat.morceaux = g.length;
        X.outils('<div class="rangs">' + [3, 2, 1, 0].map(function (k) { return '<button type="button" class="rang" data-a="r' + k + '" aria-pressed="' + !!d[k] + '">' + X.insec('Rang ' + (k + 1)) + X.ic('droite') + '</button>'; }).join('') + '</div><div class="defi">' + X.insec(g.length > 1 ? g.length + ' morceaux, ' + g.length + ' couleurs' : 'Un seul morceau !') + '</div>' + X.gros('pousse', 'Pousser'), { r0: decaler.bind(null, 0), r1: decaler.bind(null, 1), r2: decaler.bind(null, 2), r3: decaler.bind(null, 3), pousse: pousser }); }
      function decaler(k) { if (occupe) return; d[k] = d[k] ? 0 : 1; pas++; X.S.bruit('pose'); dessiner(); }
      function pousser() { if (occupe) return; occupe = true; var l = v.liste().slice(), g = K.morceaux(l), dec = d.reduce(function (a, b) { return a + b; }, 0); v.secouer(l.map(function (_, i) { return i; }), function () {
        if (g.length > 1) { X.resultat(false); X.S.bruit('non'); v.chute(g, function (ids, i) { return [i - 1, 1.4]; }, function () { X.dit('Il s’ouvre encore : ' + g.length + ' morceaux. Décale un rang.', 'oups'); X.apres(1300, function () { occupe = false; dessiner(); }); }); return; }
        if (X.niv === 2 && dec > 1) { occupe = false; X.dit('Il tient ! Mais tu as décalé ' + dec + ' rangs. Un de moins suffirait-il ?', 'cherche'); return; }
        X.resultat(true); X.S.bruit('juste'); X.fini(); X.etat.phase = 'fin'; X.toucher(null); X.outils(X.gros('maison', 'Une maison qui tient') + X.gros('deux', 'Combien de façons de croiser ?', 1) + X.gros('vrai', 'En vrai', 1), { maison: function () { X.modele('maison'); }, deux: function () { X.question('deux'); }, vrai: function () { X.vrai('Deux murs à pousser'); } });
        X.dit(['Il tient ! Une brique à cheval attache ses deux voisines.', 'Il tient ! ' + (dec === 1 ? 'Un seul rang décalé a suffi pour tout attacher. ' : '') + 'Plus il y a de rangs croisés, plus le poids se partage.', 'Un seul rang décalé, et les ' + l.length + ' briques ne font plus qu’un morceau. Les maçons, eux, croisent chaque rang : pourquoi, à ton avis ?'][X.niv], 'joie');
      }); }
    }
  };

  /* ---------- deux briques ---------- */
  var PAIRES = [['b22', 'b22'], ['b24', 'b22'], ['b24', 'b24']]; E.PAIRES = PAIRES;
  E.deux = function (X) {
    var K = X.K, v = X.vue, a = PAIRES[X.niv][0], b = PAIRES[X.niv][1], tout = K.distinctes(a, b), but = X.niv === 2 ? 6 : tout, f = { x: 0, z: 0, r: 0 }, vus = {}, l = [], pareil = 0, bas = P(a, 0, 0, 0, 0, 'rouge'), fini = false; X.etat.phase = 'cherche'; X.etat.f = f; X.etat.vus = vus; X.etat.tout = tout;
    function haut(q) { return P(b, q.x, q.z, 3, q.r, 'jaune'); } var S = K.taille(bas), t = K.taille({ t: b, r: 0 });
    v.poser([bas, haut(f)], [P('b11', -2, -2, 0, 0, 'rouge'), P('b11', S[0] + 1, S[1] + 1, 4, 0, 'rouge')]); v.cote(0.45, 0.75); X.toucher(null);
    function aller(dx, dz, tourne) { if (fini) return; var q = { x: f.x + dx, z: f.z + dz, r: tourne ? 1 - f.r : f.r }, s = K.taille({ t: b, r: q.r }); q.x = Math.max(1 - s[0], Math.min(S[0] - 1, q.x)); q.z = Math.max(1 - s[1], Math.min(S[1] - 1, q.z)); if (q.x === f.x && q.z === f.z && q.r === f.r) { X.S.bruit('non'); X.dit('Plus loin, elle ne tiendrait plus à aucun plot.', 'oups'); return; } f.x = q.x; f.z = q.z; f.r = q.r; X.S.bruit('roule'); v.finir(); v.glisser(1, haut(f)); }
    // les flèches suivent ce que l'on voit, même quand la table a tourné
    function vers(px, pz) { var k = Math.round(v.lacet() / (Math.PI / 2)); for (k = ((k % 4) + 4) % 4; k > 0; k--) { var u = px; px = pz; pz = -u; } aller(px, pz); }
    X.gestes.clavier = function (k) { var d = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[k]; if (d) { vers(d[0], d[1]); return true; } if (k === 'Enter') { garder(); return true; } return false; };
    function outils() {
      var vide = ''; if (but <= 8) for (var i = l.length; i < but; i++) vide += '<i></i>';
      X.outils('<div class="trouvees' + (but > 8 ? ' nombreuses' : '') + '" role="img" aria-label="' + l.length + ' trouvées">' + l.map(function (q) { return X.D.dessus([bas, haut(q)]); }).join('') + vide + '</div><div class="croix4">' + ['haut', 'gauche', 'bas', 'droite'].map(function (n) { return '<button type="button" class="rond" data-a="' + n + '" aria-label="' + ({ haut: 'Pousser au fond', bas: 'Ramener vers moi', gauche: 'À gauche', droite: 'À droite' })[n] + '">' + X.ic(n) + '</button>'; }).join('') + '</div>' + (t[0] === t[1] ? '' : '<button type="button" class="rond" data-a="pivot" aria-label="Tourner la jaune">' + X.ic('tourner') + '</button>') + X.gros('garde', 'Je la garde !') + X.gros('aide', 'Un indice', 1),
        { haut: function () { vers(0, -1); }, bas: function () { vers(0, 1); }, gauche: function () { vers(-1, 0); }, droite: function () { vers(1, 0); }, pivot: function () { aller(0, 0, 1); }, garde: garder, aide: indice });
    }
    outils(); X.dit(['La jaune peut glisser sur la rouge. Trouve ' + tout + ' façons différentes de les accrocher !', 'Combien de façons d’accrocher la petite sur la grande ? Il y en a ' + tout + '. Trouve-les toutes !', 'Deux briques pareilles. Combien de façons de les accrocher : dix ? vingt ? cent ? Trouve-en déjà six, bien différentes.'][X.niv], 'cherche');
    function garder() {
      if (fini) return; var n = K.meme(a, b, f); if (vus[n]) { pareil++; X.S.bruit('non'); X.dit(pareil < 3 ? 'Celle-là, tu l’as déjà ! Tourne la table : c’est la même.' : 'La même, vue d’un autre côté. Fais glisser la jaune d’un seul plot.', 'oups'); return; }
      vus[n] = 1; l.push({ x: f.x, z: f.z, r: f.r }); X.S.bruit('timbre'); X.resultat(true); outils(); if (l.length < but) { X.dit(l.length === but - 1 ? 'Encore une, la dernière !' : 'Nouvelle ! Ça fait ' + l.length + '.', 'joie'); return; }
      fini = true; X.S.bruit('juste'); if (X.niv === 2) return compter(); conclure();
    }
    function indice() { var q = K.facons(a, b).filter(function (g) { return !vus[K.meme(a, b, g)]; })[0]; if (!q || fini) return; f.x = q.x; f.z = q.z; f.r = q.r; v.finir(); v.glisser(1, haut(f)); X.dit('Regarde celle-ci. L’avais-tu déjà ?', 'cherche'); }
    /* les grands comptent sans tout essayer : 7 × 3 en long, 5 × 5 en travers, puis les jumelles */
    function compter() {
      var Q = [['Six ! Et sans les essayer toutes ? Dans le même sens, la jaune a 7 places en long et 3 en large. Combien de façons ?', [10, 21, 28], 21, 'Pour chaque place en long, il y a 3 places en large : 7 fois 3.', 0], ['Vingt et une ! Maintenant en travers : 5 places dans un sens, 5 dans l’autre.', [10, 20, 25], 25, '5 places, et pour chacune encore 5.', 1], ['21 et 25 font 46. Mais en tournant la table, presque toutes ont une jumelle ; seules les 2 parfaitement centrées n’en ont pas. Combien de vraiment différentes ?', [22, 23, 24], 24, '44 ont une jumelle : cela fait 22 paires. Et les 2 centrées comptent chacune pour une.', 1]], k = 0; X.etat.phase = 'compte'; poser();
      function poser() { var q = Q[k], act = {}; X.etat.bon = q[2]; q[1].forEach(function (n) { act['n' + n] = function () { if (n !== q[2]) { X.resultat(false); X.S.bruit('non'); X.dit(q[3] + ' Essaie encore.', 'oups'); return; } X.resultat(true); X.S.bruit('droit'); if (++k < Q.length) poser(); else conclure(); }; }); X.outils(q[1].map(function (n) { return X.gros('n' + n, String(n), 1); }).join(''), act); defiler(q[4]); X.dit(q[0], 'cherche'); }
      function defiler(r) { var L = K.facons(a, b).filter(function (g) { return g.r === r; }), i = 0, ici = k; (function un() { if (ici !== k || X.etat.phase !== 'compte') return; if (i >= L.length) return; v.finir(); v.glisser(1, haut(L[i++]), 0.1); X.apres(230, un); })(); }
    }
    function conclure() {
      X.etat.phase = 'fin'; X.fini(); X.outils(X.gros('six', 'Et avec six briques ?') + X.gros('escalier', 'Un escalier qui tourne', 1) + X.gros('vrai', 'En vrai', 1), { six: six, escalier: function () { X.modele('escalier'); }, vrai: function () { X.vrai('Toutes les façons, sans l’écran'); } });
      X.dit(['Les ' + tout + ' ! Tout empilé, à moitié, ou juste par un coin.', 'Les ' + tout + ', et pas une de plus ! Avec deux grandes, il y en aurait 24.', '24 ! Tu les as comptées sans les essayer toutes. Voilà à quoi sert une multiplication.'][X.niv], 'joie');
    }
    function six() {
      X.etat.phase = 'six'; var bon = [['b24', 0, 0, 0, 0], ['b24', 2, 1, 3, 0], ['b24', -2, 0, 3, 0], ['b24', 3, 1, 6, 1], ['b24', 3, 3, 9, 0], ['b24', 3, 1, 9, 0]]; v.poser(bon.map(function (q, i) { return P(q[0], q[1], q[2], q[3], q[4], COUL[i]); })); v.cote(v.lacet() + 0.6, 0.45);
      X.outils(X.gros('creer', 'J’en invente une') + X.gros('escalier', 'Un escalier qui tourne', 1), { creer: function () { X.creer(); }, escalier: function () { X.modele('escalier'); } });
      X.dit(['Avec six grandes briques, il y a plus de façons que tu ne pourrais en compter dans toute ta vie d’enfant ! En voici une.', 'Avec six grandes briques : 915 103 765 façons ! À une par seconde, jour et nuit, il faudrait 29 ans.', '915 103 765 façons, comptées par ordinateur. Avant, on en annonçait 103 millions : on n’avait compté que les tours de six étages. Vérifier ce qu’on a compté, c’est tout un métier.'][X.niv], 'joie');
    }
  };

  /* ---------- le pont ---------- */
  function travee(x, z, couvre) { var l = []; [0, 3, 6].forEach(function (y) { l.push(P('b22', x, z, y, 0, 'gris'), P('b22', x + 8, z, y, 0, 'gris')); }); l.push(P('b24', x + 1, z, 9, 0, 'bleu'), P('b24', x + 5, z, 9, 0, 'bleu')); if (couvre) l.push(P('b24', x + 3, z, 12, 0, 'jaune')); return l; }
  E.travee = travee; E.POMME = 60 * 24;      // une pomme de 150 g pèse à peu près autant que soixante briques de 2 sur 4 (24 chacune, dans l'unité de pieces.js)
  E.LOIN = [[2, 2], [3, 3], [3, 4]];      // par niveau : combien de briques, et de combien de plots le bout doit dépasser
  E.porte = function (n, o) { return o.map(function (d, i) { return P('b24', d, 0, i * 3, 0, ['gris', 'bleu', 'jaune'][i]); }).slice(0, n); };
  E.pont = function (X) {
    var K = X.K, v = X.vue, large = document.getElementById('scene').clientWidth > document.getElementById('scene').clientHeight * 1.25, dx = large ? 13 : 0, dz = large ? 0 : -8, A = travee(0, 0, false), B = travee(dx, dz, true), occupe = false; X.etat.phase = 'pari';
    v.poser(A.concat(B)); v.cote(large ? 0.2 : 0.45, large ? 0.28 : 0.5); X.toucher(function (q) { if (q.i >= 0) parier(q.i < A.length ? 'a' : 'b'); });
    X.outils('<button type="button" class="gros clair" data-a="a" aria-label="Le pont bleu">' + X.D.iso(travee(0, 0, false)).replace('<svg', '<svg width="104" height="74"') + '</button><button type="button" class="gros clair" data-a="b" aria-label="Le pont bleu et jaune">' + X.D.iso(travee(0, 0, true)).replace('<svg', '<svg width="104" height="74"') + '</button>', { a: function () { parier('a'); }, b: function () { parier('b'); } });
    X.dit(['Quel pont va porter la pomme ? Touche-le.', 'L’un a une brique de plus, au milieu. Lequel porte une pomme ?', 'Une seule brique de différence, posée sur le joint. Change-t-elle quelque chose ? Choisis le pont qui portera la pomme.'][X.niv], 'cherche');
    function parier(q) {
      if (occupe) return; occupe = true; X.etat.phase = 'pomme'; X.toucher(null); X.outils('', {}); X.resultat(q === 'b'); X.dit('On pose la pomme sur le pont bleu…', 'cherche');
      v.pomme(5, 12, 1, function () { var m = K.morceaux(A), t = m.filter(function (g) { var c = g.some(function (i) { return A[i].x < 2; }) ? 4.4 : 5.6; return K.aplomb(A, g, [c, 1, E.POMME]) < 0; }); X.S.bruit('non'); v.pommeTombe();
        v.chute(t.map(function (g) { return g.filter(function (i) { return A[i].y === 9; }); }), function (ids) { return [A[ids[0]].x < 4 ? -0.35 : 0.35, 1]; }, function () {      // chaque moitié bascule : ses plots lâchent, la poutre tombe devant sa pile
        X.apres(700, function () { X.dit('Et maintenant, l’autre…', 'cherche'); v.pomme(dx + 5, 15, dz + 1, function () { X.S.bruit('droit'); X.etat.phase = 'vu'; X.outils(X.gros('suite', 'Et si le trou est plus grand ?'), { suite: loin }); X.dit((q === 'b' ? 'Oui ! ' : 'C’est l’autre qui la porte ! ') + ['La brique jaune attache les deux bleues. Elles s’entraident.', 'La jaune est à cheval sur le joint : la pomme appuie sur les deux côtés à la fois.', 'Sans la jaune, deux moitiés qui basculent chacune de leur côté. Avec elle, une seule poutre, posée sur deux piles.'][X.niv], q === 'b' ? 'joie' : 'oups'); }); });
      }); });
    }
    /* avancer dans le vide sans rien dessous : le poids du dessus retient le bout */
    function loin() {
      var n = E.LOIN[X.niv][0], but = E.LOIN[X.niv][1], o = [0, 0, 0]; X.etat.phase = 'loin'; X.etat.o = o; X.etat.but = but; occupe = false; X.toucher(null); placer(true);
      X.dit(['La brique du haut doit toucher le drapeau, sans tomber. Avance-la !', 'Rien que ' + n + ' briques, et le vide. Fais dépasser le haut jusqu’au drapeau, sans que ça tombe.', 'Trois briques, et un bout qui dépasse de 4 plots. Tout avancer d’un coup ne marche pas : pense au milieu du poids.'][X.niv], 'cherche');
      function placer(neuf) { var l = E.porte(n, o); if (neuf) { v.poser(l, [P('b11', -1, -1, 0, 0, 'gris'), P('b11', 9, 2, n * 3 - 2, 0, 'gris')]); v.drapeau(4 + but - 0.5, n * 3, 1); v.cote(0.12, 0.2); } else for (var i = 1; i < n; i++) if (v.liste()[i].x !== l[i].x) v.glisser(i, l[i], 0.15); outils(); }
      function outils() { var h = ''; for (var i = n - 1; i > 0; i--) h += '<div class="marche"><button type="button" class="rond" data-a="m' + i + '" aria-label="Reculer la brique ' + (i === 1 ? 'bleue' : 'jaune') + '">' + X.ic('gauche') + '</button><span class="lot">' + X.D.piece('b24', i === 1 ? 'bleu' : 'jaune') + '</span><button type="button" class="rond" data-a="p' + i + '" aria-label="Avancer la brique ' + (i === 1 ? 'bleue' : 'jaune') + '">' + X.ic('droite') + '</button></div>'; X.outils(h + X.gros('lache', 'Je lâche !'), { m1: pas.bind(null, 1, -1), p1: pas.bind(null, 1, 1), m2: pas.bind(null, 2, -1), p2: pas.bind(null, 2, 1), lache: lacher }); }
      function pas(i, d) { if (occupe) return; var q = o.slice(); q[i] += d; if (q[i] < 0 || Math.abs(q[i] - q[i - 1]) > 3 || i < n - 1 && Math.abs(q[i + 1] - q[i]) > 3) { X.S.bruit('non'); X.dit('Plus loin, elle ne tiendrait plus à aucun plot.', 'oups'); return; } o[i] = q[i]; v.finir(); placer(); }
      function lacher() {
        if (occupe) return; occupe = true; var l = v.liste().slice(), ids = l.map(function (_, i) { return i; }), a = K.aplomb(l, ids);
        if (a <= 0) { X.resultat(false); X.S.bruit('non'); v.chute([ids], function () { return [1, 0]; }, function () { X.dit(X.niv ? 'Patatras ! Le milieu du poids est passé au-dessus du vide. Laisse plus de briques du côté de la pile.' : 'Patatras ! Trop de poids dans le vide. Recule un peu.', 'oups'); X.apres(1300, function () { occupe = false; placer(true); }); }); return; }
        v.secouer(ids, function () {
          if (o[n - 1] < but) { occupe = false; X.dit('Ça tient ! Mais le haut n’est pas encore au drapeau. Avance encore.', 'cherche'); return; }
          X.resultat(true); X.S.bruit('juste'); X.fini(); X.etat.phase = 'fin'; X.outils(X.gros('pont', 'Un grand pont, comme ça') + X.gros('chateau', 'La porte du château', 1) + X.gros('vrai', 'En vrai', 1), { pont: function () { X.modele('pont'); }, chateau: function () { X.modele('chateau'); }, vrai: function () { X.vrai('Un pont qui porte une pomme'); } });
          X.dit(['Ça tient ! Une autre pile en face, et voilà un pont.', 'Ça tient ! Fais la même chose en face : les deux bouts se rejoignent, et voilà un pont.', 'Ça tient, tout juste ! Deux avancées face à face, et le trou est franchi sans longue brique. Les bâtisseurs l’ont fait en pierre : cela s’appelle un encorbellement.'][X.niv], 'joie');
        });
      }
    }
  };
})(typeof window === 'undefined' ? global : window);
