/* « Jusqu'où une pile peut-elle pencher ? » : l'enfant parie, le jeu calcule (lois-pile.js) et montre pourquoi, l'enfant essaie sur sa table, mesure, compare, et cherche d'où vient l'écart. Puis la même chose avec des briques emboîtées, où la règle change.
 * Pourquoi : on pousse d'abord un seul livre, puis deux ensemble, puis trois ; le fil à plomb part du milieu du poids. C'est aussi la bonne façon de faire en vrai : du haut vers le bas.
 * Longueurs : tout est compté en longueurs d'un livre ; L plots dans la 3D. X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, P = A.P, Q = monde.LoisPile, L = 6, COUL = ['rouge', 'bleu', 'jaune', 'vert'], NOMBRE = ['', 'un', 'deux', 'trois', 'quatre'], FRACTION = ['', 'un demi', 'un quart', 'un sixième', 'un huitième'];
  E.LIVRES = [3, 4, 4];
  // ce que l'on empile : un nom, le pluriel, celui du haut, comment le poser, longueurs possibles en cm [au moins, au plus, au départ, pas]
  var OBJETS = {
    livre: { b: 'Des livres', p: 'livres pareils', un: 'un livre', haut: 'celui du haut', pose: 'Le dos toujours du même côté, pas vers le vide.', cm: [10, 35, 18, 0.5] },
    domino: { b: 'Des dominos', p: 'dominos', un: 'un domino', haut: 'celui du haut', pose: 'Les points vers la table.', cm: [3, 8, 5, 0.1] },
    planche: { b: 'Des planchettes', p: 'planchettes pareilles', un: 'une planchette', haut: 'celle du haut', pose: 'Bien à plat, l’une sur l’autre.', cm: [5, 25, 12, 0.1] },
    couchee: { b: 'Des briques couchées', p: 'briques de 2 sur 4, couchées', un: 'une brique', haut: 'celle du haut', pose: 'Couche-les sur leur long côté lisse, les plots sur le côté : elles ne doivent pas s’accrocher.', cm: [2.5, 8, 3.2, 0.1] }
  };
  function fr(x, d) { return x.toFixed(d === undefined ? 1 : d).replace(/[.]0+$/, '').replace('.', ','); }
  // des bandes à la même échelle : le pari, le calcul, la table. l : [[nom, longueur, couleur]] ; m : le nombre de longueurs montrées
  function bandes(X, l, m, mot) { return '<div class="bandes" role="img" aria-label="' + l.map(function (b) { return b[0] + ' : ' + fr(b[1], 2) + ' ' + mot; }).join(' ; ') + '">' + l.map(function (b) { return '<span>' + X.insec(b[0]) + '</span><i><b style="width:' + Math.max(2, Math.min(100, b[1] / m * 100)).toFixed(1) + '%;background:' + b[2] + '"></b>' + [0.5, 1, 1.5].filter(function (k) { return k < m; }).map(function (k) { return '<u style="left:' + k / m * 100 + '%"' + (k === 1 ? ' class="un"' : '') + '></u>'; }).join('') + '</i>'; }).join('') + '<span></span><em><small style="left:' + 100 / m + '%">1 ' + mot + '</small></em></div>'; }
  // pourquoi il manque quelque chose, ou pourquoi il y en a trop
  var MOINS = [['Je me suis arrêté un peu avant', 'Bien sûr ! À la limite exacte, un souffle fait tout tomber. Un petit manque à chaque étage, et ils s’ajoutent.'], ['Les bords sont ronds', 'Un bord arrondi ne porte rien : l’appui s’arrête un peu avant le bout. Essaie avec des objets aux bords bien droits.'], ['Ils n’ont pas tous le même poids', 'Le plus lourd en haut tire tout vers le vide. Range-les du plus léger, en haut, au plus lourd, en bas : tu iras plus loin.']],
    PLUS = [['Ils n’ont pas tous le même poids', 'Oui, cela suffit ! Des légers en haut et des lourds en bas vont plus loin que des pareils.'], ['Quelque chose appuie derrière', 'Un poids posé en arrière fait contrepoids. C’est ainsi que tient une grue !'], ['J’ai mal mesuré', 'Cela arrive à tous les savants : ils mesurent trois fois. Pars du bord de la table, bien droit.']];

  E.pile = function (X) {
    var v = X.vue, niv = X.niv, N = E.LIVRES[niv], max = Q.total(N), m = X.memo && X.memo.pari ? X.memo : { pari: 0, o: 'livre', cm: 18 }, o = OBJETS[m.o] || OBJETS.livre, cadre = [P('b11', -7, 0, -4, 0, 'gris'), P('b11', 9, 3, N * 2, 0, 'gris')], b = [];
    if (!(m.pari > 0 && m.pari <= 1.5)) m.pari = 0.5; if (!(m.cm >= o.cm[0] && m.cm <= o.cm[1])) m.cm = o.cm[2];
    v.bord({ long: L, z: 4, bandes: 3 }); v.cote(0.16, 0.13);
    // b : de combien chacun dépasse, du bas vers le haut
    function livre(x, i, k) { return P('livre', (x - 1) * L, 0, i * 2, 0, COUL[(k - 1 - i) % 4]); }
    function poser(l) { b = l; X.etat.b = b.slice(); v.poser(b.map(function (x, i) { return livre(x, i, b.length); }), cadre); }
    function glisser(l) { b = l; X.etat.b = b.slice(); v.finir(); b.forEach(function (x, i) { if (Math.abs(v.liste()[i].x - (x - 1) * L) > 1e-9) v.glisser(i, livre(x, i, b.length), 0.16, 0); }); }
    function fanions(l) { ['pari', 'calcul', 'table'].forEach(function (n) { v.fanion(n, null); }); l.forEach(function (f, i) { v.fanion(f[0], f[1] * L, N * 2 + 2 - i * 2.2, 5.56, { pari: '#19a05a', calcul: '#f2a52b', table: '#2f7fd6' }[f[0]]); }); }
    function plomb(k, vite) { var e = Q.etat(b), y = b.length - e.joint; v.aplomb({ x: e.milieu * L, y: e.joint * 2 + y, z: 4.35, e: e.marge < -1e-9 ? 'non' : e.marge < 0.3 / (2 * k) + 1e-9 ? 'juste' : 'ok', vite: vite }); }

    /* la vraie table */
    var d = { cle: 'pile', nom: 'La pile qui penche', quoi: 'Empiler ' + NOMBRE[N] + ' livres pareils au bord d’une table, les pousser vers le vide du haut vers le bas, et mesurer de combien le plus haut dépasse.', garde: 'Des objets légers, et pas de pieds nus dessous !', sans: 'Aucune brique ici : ' + NOMBRE[N] + ' livres pareils, ou des dominos.', scene: function () { fanions([['pari', m.pari], ['calcul', max]]); v.aplomb(null); poser(zeros()); }, mesure: mesurer, pas: [] };
    function zeros() { return Array.from({ length: N }, function () { return 0; }); }
    // les étapes : la pile droite, puis une poussée de plus à chaque fois ; à neuf dixièmes de la limite, comme une main prudente
    function etapes() {
      var l = [{ t: 'Empile ' + NOMBRE[N] + ' ' + o.p + ', bien droit, juste au bord de la table. ' + o.pose, f: function () { v.aplomb(null); poser(zeros()); } }]; for (var k = 1; k <= N; k++) l.push(etape(k));
      l.push({ t: niv ? 'Mesure avec une règle, du bord de la table jusqu’au bout de ' + o.haut + '.' : 'Regarde ' + o.haut + '. De combien dépasse-t-il de la table ?', f: function () { poser(penche(N, 0.9)); fanions([['table', b[N - 1]]]); } }); return l;
    }
    function penche(k, f) { var l = zeros(), s = 0, i; for (i = N - k; i < N; i++) { s += Q.poussee(N - i) * f; l[i] = s; } return l; }
    function etape(k) { return { t: ['', 'Pousse seulement ' + o.haut + ', tout doucement. Arrête-toi juste avant que ça penche.', 'Maintenant, pousse les deux du haut ensemble. Encore juste avant que ça penche.', 'Puis les trois du haut, ensemble.', 'Et enfin les quatre. Garde une main dessous !'][k], f: function () { fanions([]); poser(penche(k - 1, 0.9)); glisser(penche(k, 0.9)); X.S.bruit('roule'); } }; }
    function choisirObjet() {
      X.etat.phase = 'objet'; d.scene(); var act = {}; Object.keys(OBJETS).forEach(function (k) { act[k] = function () { m.o = k; o = OBJETS[k]; m.cm = o.cm[2]; longueur(); }; });
      if (!niv) { d.pas = etapes(); d.prends = 'Prends trois livres pareils, pas trop lourds, et appelle quelqu’un pour regarder !'; garder(); return A.table(X, d); }
      X.outils('<div class="reponses">' + Object.keys(OBJETS).map(function (k) { return X.gros(k, OBJETS[k].b, 1); }).join('') + '</div><p class="sans">Il en faut ' + NOMBRE[N] + ', tous pareils.</p>', act); X.dit('Qu’as-tu à la maison ? Il en faut quatre pareils, et rien ne doit les accrocher.', 'content');
    }
    function garder() { X.garder(X.memo = m); }
    // un nombre que l'on règle : − et +, ou la glissière
    function regler(val, lim, dire) { return '<div class="regler"><button type="button" class="rond" data-a="moins" aria-label="Moins">' + X.ic('moins') + '</button><output id="combien">' + dire(val) + '</output><button type="button" class="rond" data-a="plus" aria-label="Plus">' + X.ic('plus') + '</button><input type="range" id="glisse" aria-label="Longueur" min="' + lim[0] + '" max="' + lim[1] + '" step="' + lim[3] + '" value="' + val + '"></div>'; }
    function brancher(lim, dire, change) { var g = document.getElementById('glisse'); function maj() { var x = +(+g.value).toFixed(2); document.getElementById('combien').textContent = X.insec(dire(x)); change(x); } g.oninput = maj; return function (s) { g.value = Math.max(lim[0], Math.min(lim[1], +g.value + s * lim[3])); maj(); }; }
    function cm(x) { return fr(x) + ' cm'; }
    function longueur() {
      X.etat.phase = 'longueur'; garder(); var f; function promesse(x) { return 'Le calcul dit : au plus ' + cm(Math.floor(x * max * 10 + 1e-6) / 10); }
      X.outils(regler(m.cm, o.cm, cm) + '<p class="sans" id="promesse">' + X.insec(promesse(m.cm)) + '</p>' + X.gros('bon', 'C’est ça !') + X.gros('autre', 'Autre chose', 1), { moins: function () { f(-1); }, plus: function () { f(1); }, autre: choisirObjet, bon: function () { garder(); d.pas = etapes(); d.prends = 'Sors ' + NOMBRE[N] + ' ' + o.p + '. Le calcul promet ' + cm(Math.floor(m.cm * max * 10 + 1e-6) / 10) + ' au plus. Ta table sera-t-elle d’accord ?'; A.table(X, d); } });
      f = brancher(o.cm, cm, function (x) { m.cm = x; document.getElementById('promesse').textContent = X.insec(promesse(x)); }); X.dit('Combien mesure ' + o.un + ', dans le sens où tu vas pousser ? Prends ta règle.', 'cherche');
    }
    /* ce que la table a répondu, puis l'écart */
    function mesurer(finir) {
      X.etat.phase = 'mesure'; v.aplomb(null);
      if (!niv) { var T = [['Un petit bout', 0.2], ['La moitié', 0.5], ['Presque tout', 0.85], ['Tout entier !', 1.05]]; A.choix(X, 'Sur ta table, le livre du haut dépasse de combien ?', T.map(function (t) { return { html: vignette(t[1]), t: t[0], v: t[1] }; }), function (x) { comparer(x, finir); }); return; }
      var lim = [0, +(m.cm * 1.5).toFixed(1), 0, o.cm[3]], val = +(Math.round(m.cm * 0.8 / o.cm[3]) * o.cm[3]).toFixed(1), f; X.etat.val = val; X.outils(regler(val, lim, cm) + X.gros('bon', 'J’ai mesuré'), { moins: function () { f(-1); }, plus: function () { f(1); }, bon: function () { comparer(val / m.cm, finir); } }); f = brancher(lim, cm, function (x) { val = X.etat.val = x; }); X.dit('De combien ' + (o.haut) + ' dépassait-' + (/celle/.test(o.haut) ? 'elle' : 'il') + ' du bord de la table ?', 'cherche');
    }
    function vignette(x) { return '<svg viewBox="0 0 96 54" width="96" height="54" aria-hidden="true"><path d="M0 40h48v14H0z" fill="#b9793f"/>' + [0, x * 0.45, x].map(function (a, i) { return '<rect x="' + (16 + a * 32).toFixed(1) + '" y="' + (31 - i * 9) + '" width="32" height="8" rx="1.500" fill="' + ['#f6bd16', '#1f62c4', '#d8352a'][i] + '"/>'; }).join('') + '</svg>'; }
    function comparer(x, finir) {
      X.etat.phase = 'compare'; X.etat.mesure = x; var manque = max - x, constat = Math.abs(m.pari - x) <= 0.13 ? 1 : Math.abs(m.pari - x) <= 0.35 ? 2 : 3, pres = Math.abs(manque) <= 0.04 * max + 1e-9, plus = manque < 0 && !pres, f = Math.min(1, x / max); v.poser([], cadre); poser(penche(N, f)); fanions([['pari', m.pari], ['calcul', max], ['table', x]]);
      var l = plus ? PLUS : MOINS, vus = [], act = { fin: function () { finir(constat, ['Tu l’avais deviné, le calcul l’a dit, la table l’a montré.', 'Deviné à peu près, et maintenant mesuré !', 'Une surprise ! C’est comme cela que l’on apprend.'][constat - 1]); } };
      d.suites = [['Et avec des briques ?', accroche]]; l.forEach(function (c, i) { act['e' + i] = function () { vus.push(i); montrer(); X.dit(c[1], 'content'); }; }); montrer(); X.S.bruit('timbre');
      function montrer() { X.outils(bandes(X, [['Ton pari', m.pari, '#19a05a'], ['Le calcul', max, '#f2a52b'], ['Ta table', x, '#2f7fd6']], 1.5, o === OBJETS.livre ? 'livre' : 'longueur') + '<div class="reponses">' + l.map(function (c, i) { return vus.indexOf(i) >= 0 || pres && !vus.length && i === 2 ? '' : X.gros('e' + i, c[0], 1); }).join('') + '</div>' + (vus.length || pres ? X.gros('fin', 'J’ai compris !') : ''), act); }
      var ecart = Math.abs(manque) * m.cm; X.dit(pres ? 'Presque exactement le calcul ! Le petit écart qui reste, d’où vient-il, à ton avis ?' : plus ? 'Plus loin que le calcul ! Il parle d’objets tout pareils. Alors, d’où vient l’écart ?' : niv ? 'Il manque ' + cm(ecart) + ', en ' + NOMBRE[N] + ' poussées : ' + cm(ecart / N) + ' à chaque fois. D’où vient l’écart, à ton avis ?' : 'Moins loin que le calcul, et c’est normal ! D’où vient l’écart, à ton avis ?', 'cherche');
    }

    /* ---------- le pari ---------- */
    function parier() {
      X.etat.phase = 'pari'; X.etat.pari = m.pari; poser(zeros()); fanions([['pari', m.pari]]); v.aplomb(null);
      function aller(x) { x = Math.max(0.125, Math.min(1.5, Math.round(x * 8) / 8)); if (x === m.pari) return; m.pari = X.etat.pari = x; X.S.bruit('roule'); v.finir(); fanions([]); v.fanion('pari', x * L, N * 2 + 2, 5.56, '#19a05a'); }
      v.evt.saisir = function (i, x0) { if (i < 0 && x0 < 0.3) return null; if (i < 0) aller(x0 / L); var p = m.pari; return function (dx) { if (dx !== null) aller(p + dx / L); }; };
      X.gestes.clavier = function (k) { if (k !== 'ArrowLeft' && k !== 'ArrowRight') return false; aller(m.pari + (k === 'ArrowLeft' ? -0.125 : 0.125)); return true; };
      X.outils('<div class="marche"><button type="button" class="rond" data-a="moins" aria-label="Drapeau moins loin">' + X.ic('gauche') + '</button><span class="mot">Mon drapeau</span><button type="button" class="rond" data-a="plus" aria-label="Drapeau plus loin">' + X.ic('droite') + '</button></div>' + X.gros('parie', 'Je parie !'), { moins: function () { aller(m.pari - 0.125); }, plus: function () { aller(m.pari + 0.125); }, parie: function () { v.evt.saisir = null; X.gestes.clavier = null; pousser(1); } });
      X.dit(['Trois livres au bord de la table. Je les pousse vers le vide. Jusqu’où ira celui du haut, sans que ça tombe ? Mets ton drapeau !', 'Quatre livres pareils. En les décalant bien, jusqu’où peut aller celui du haut, sans que rien tombe ? Mets ton drapeau.', 'Quatre livres pareils, rien pour les tenir. Jusqu’où celui du haut peut-il dépasser du bord ? Parie avec ton drapeau.'][niv], 'cherche');
    }
    /* ---------- pourquoi : on pousse le tas du dessus, un livre de plus à chaque fois ---------- */
    function pousser(k) {
      var pas = Q.poussee(k) / 4, j = 0, tombe = false, haut = k > 1 ? b.slice() : [], base = haut.slice(); X.etat.phase = 'pousse'; X.etat.tas = k; X.etat.j = 0; fanions([]);
      if (k === 1) poser([0]); else { poser([0].concat(base)); v.finir(); }
      plomb(k, true); v.evt.saisir = function (i) { if (i < 0 || tombe) return null; var j0 = j; return function (dx) { if (dx !== null) mettre(Math.max(0, Math.min(5, j0 + Math.round(dx / L / pas)))); }; };
      X.gestes.clavier = function (t) { if (t !== 'ArrowLeft' && t !== 'ArrowRight') return false; mettre(j + (t === 'ArrowLeft' ? -1 : 1)); return true; }; outils();
      X.dit(k === 1 ? ['D’abord, un seul livre. Pousse-le avec ton doigt, jusqu’au bord de la chute !', 'Commençons par un seul livre. Pousse-le jusqu’au bord de la chute. Le fil pend du milieu de son poids.', 'Un seul livre d’abord. Le fil à plomb part du milieu du poids. Pousse jusqu’à la limite.'][niv] : ['Je glisse un autre livre dessous. Pousse tout le tas, ensemble !', 'Un livre de plus dessous. Pousse tout ensemble, et surveille le fil.', 'Un livre de plus dessous. Le fil montre le milieu du poids de tout le tas. Pousse.'][niv], 'cherche');
      function position() { var x = j * pas; return [x].concat(base.map(function (y) { return y + x; })); }
      function outils() { X.outils('<div class="marche"><button type="button" class="rond" data-a="recule" aria-label="Reculer un peu"' + (j ? '' : ' disabled') + '>' + X.ic('gauche') + '</button><span class="mot">' + (k === 1 ? 'Un livre' : 'Les ' + NOMBRE[k] + ' ensemble') + '</span><button type="button" class="rond" data-a="pousse" aria-label="Pousser un peu">' + X.ic('droite') + '</button></div>' + (j === 4 ? X.gros('suite', k < N ? 'Un livre de plus' : 'Alors, jusqu’où ?') : ''), { recule: function () { mettre(j - 1); }, pousse: function () { mettre(j + 1); }, suite: function () { suite(k); } }); }
      function mettre(q) {
        if (tombe || q < 0 || q === j) return; var avant = j; j = X.etat.j = q; v.finir(); glisser(position()); plomb(k); X.S.bruit(q === 4 ? 'droit' : 'roule');
        if (q > 4) { tombe = X.etat.occupe = true; X.toucher(null); v.basculer(b.map(function (_, i) { return i; }), 0, 0, 1, function () { X.apres(700, function () { tombe = X.etat.occupe = false; j = X.etat.j = 3; poser(position()); plomb(k, true); outils(); }); }); X.S.bruit('non'); X.dit('Patatras ! Le milieu du poids est passé au-dessus du vide.', 'oups'); return; }
        if ((q === 4) !== (avant === 4) || !avant || !q) outils(); if (q === 4) X.dit(limite(k), 'joie');
      }
    }
    function limite(k) {
      if (k === 1) return ['La moitié ! Regarde le fil : il pend juste au bord. Un cheveu de plus, et ça tombe.', 'La moitié, pile ! Tant que le milieu du poids est au-dessus de la table, ça tient.', 'Un demi, exactement : le milieu du poids arrive au-dessus du bord. Un cheveu de plus, et tout bascule.'][niv];
      if (niv === 0) return ['', '', 'Déjà la limite ! Les deux ensemble avancent moins : celui du haut est déjà loin.', 'Encore moins ! Mais regarde celui du haut…'][k];
      if (niv === 1) return ['', '', 'Un quart de livre seulement. Celui du haut pèse déjà au bord : il tire vers le vide.', 'Un sixième. Chaque poussée est plus petite, mais elles s’ajoutent !', 'Un huitième. Et regarde celui du haut…'][k];
      return ['', '', 'Un quart. Un livre pèse au bord, l’autre une demi-longueur en arrière : le milieu des deux est à un quart.', 'Un sixième. Deux livres pèsent au bord, un seul une demi-longueur en arrière : le milieu est au tiers de ce demi.', 'Un huitième. Trois livres pèsent au bord, un seul en arrière : le quart d’un demi.'][k];
    }
    function suite(k) {
      v.evt.saisir = null; X.gestes.clavier = null; if (k >= N) return resultat();
      if (k === 1 && niv === 1) { X.etat.phase = 'question'; A.demander(X, 'Je vais glisser un livre dessous. Les deux ensemble avanceront-ils autant que le premier tout seul ?', [['Autant', 'Le milieu du poids n’est plus au même endroit : celui du haut est déjà avancé.'], ['Moins', ''], ['Plus', 'Celui du haut est déjà au bord de tomber. Il tire vers le vide !']], function () { pousser(2); }); return; }
      if (k === 2 && niv === 2) { A.demander(X, 'Un demi, puis un quart. Un livre de plus dessous : de combien avanceront les trois ensemble ?', [['1/8', 'On croit qu’il faut diviser par deux à chaque fois. Mais cherche où est le milieu du poids : deux livres au bord, un seul en arrière.'], ['1/6', ''], ['1/5', 'Pas tout à fait. Deux livres pèsent au bord, un seul est une demi-longueur en arrière : le milieu est au tiers.']], function () { pousser(3); }); return; }
      pousser(k + 1);
    }
    function resultat() {
      X.fini(); X.resultat(true); X.S.bruit('juste'); X.etat.phase = 'resultat'; garder(); v.aplomb(null); fanions([['pari', m.pari], ['calcul', max]]); var e = m.pari - max, dit = Math.abs(e) <= 0.07 ? 'Ton drapeau était au bon endroit ! ' : e > 0 ? 'Ton drapeau était trop loin. ' : 'Plus loin que ton drapeau ! ';
      X.outils(bandes(X, [['Ton pari', m.pari, '#19a05a'], ['Le calcul', max, '#f2a52b']], 1.5, 'livre') + X.gros('table', 'À moi, sur ma table !') + X.gros('accroche', 'Et avec des briques ?', 1) + (niv === 2 ? X.gros('loin', 'Et pour aller plus loin ?', 1) : ''), { table: choisirObjet, accroche: accroche, loin: function () { X.dit('Pour deux longueurs, il faut ' + Q.combien(2) + ' livres. Pour trois, ' + Q.combien(3) + ' ! Les poussées sont minuscules, mais il n’y a pas de dernière : on peut aller aussi loin que l’on veut.', 'content'); } });
      X.dit(dit + ['Le livre du haut est presque tout entier au-dessus du vide !', 'Un demi, un quart, un sixième, un huitième : un peu plus d’un livre entier. Celui du haut est tout au-dessus du vide !', 'Un demi, plus un quart, plus un sixième, plus un huitième : 25/24. Plus d’une longueur entière !'][niv], 'joie');
    }

    /* ---------- emboîtées : une autre règle ---------- */
    function accroche() {
      var n = E.LIVRES[niv], but = E.BUTS[niv], q = Array.from({ length: n }, function () { return 0; }), essais = 0, occupe = false, C = ['gris', 'bleu', 'jaune', 'rouge'], boite = [P('b11', -7, 0, -7, 0, 'gris'), P('b11', 7, 1, n * 3 + 2, 0, 'gris')], seuil = Q.total(n) * 4; v.evt.saisir = null; X.etat.phase = 'accroche'; v.bord({ long: 4, z: 2, bandes: 4 }); X.etat.q = q;
      function pieces(x0) { return q.map(function (x, i) { return P('b24', x0 + x - 4, 0, i * 3, 0, C[i]); }); } function dresser() { v.poser(pieces(0), boite); v.aplomb(null); v.fanion('but', but, n * 3 + 3, 3.56, '#19a05a'); v.fanion('livres', seuil, n * 3, 3.56, '#8d97a3'); outils(); }
      dresser(); X.dit(['Ces briques s’accrochent ! La pile ne fait plus qu’un seul morceau. Décale-les, puis pousse : le bout doit toucher le drapeau vert.', 'Ici, les plots accrochent. Un seul fil compte : celui du poids de toute la pile. Décale les briques, puis pousse. Dépasse le drapeau gris des livres, jusqu’au vert !', 'Emboîtées, les briques se retiennent : une seule condition reste, pour la pile entière. Mais on ne décale que d’un plot entier. Trouve le record : 5 plots et demi !'][niv], 'cherche');
      function outils() { var h = ''; for (var i = n - 1; i > 0; i--) h += '<div class="marche"><button type="button" class="rond" data-a="m' + i + '" aria-label="Reculer la brique ' + C[i].replace(/^(bleu|gris)$/, '$1e') + '">' + X.ic('gauche') + '</button><span class="lot">' + X.D.piece('b24', C[i]) + '</span><button type="button" class="rond" data-a="p' + i + '" aria-label="Avancer la brique ' + C[i].replace(/^(bleu|gris)$/, '$1e') + '">' + X.ic('droite') + '</button></div>'; var act = { pousse: lancer }; for (i = 1; i < n; i++) { act['m' + i] = decaler.bind(null, i, -1); act['p' + i] = decaler.bind(null, i, 1); } X.outils(h + X.gros('pousse', 'Je pousse tout !'), act); }
      // décaler une brique emmène celles du dessus, comme avec la main
      function decaler(i, s) { if (occupe) return; if (Math.abs(q[i] + s - q[i - 1]) > 3) { X.S.bruit('non'); X.dit('Plus loin, elle ne tiendrait plus à aucun plot.', 'oups'); return; } for (var k = i; k < n; k++) q[k] += s; X.S.bruit('pose'); v.finir(); if (v.liste()[0].x !== -4) dresser(); v.aplomb(null); pieces(0).forEach(function (p, k) { if (v.liste()[k].x !== p.x) v.glisser(k, p, 0.15); }); }
      function lancer() {
        if (occupe) return; occupe = X.etat.occupe = true; essais++; v.finir(); if (v.liste()[0].x !== -4) dresser(); var e = Q.bloc(q), ids = q.map(function (_, i) { return i; }), h = n * 1.5; X.etat.depasse = e.depasse;
        if (!e.tient) { var av = e.milieu > 0; v.aplomb({ x: e.milieu, y: h, z: 2.35, e: 'non', vite: true }); X.S.bruit('non'); X.resultat(false); v.basculer(ids, av ? 0 : -4, 0, av ? 1 : -1, function () { X.apres(900, function () { occupe = X.etat.occupe = false; dresser(); }); }); X.dit(av ? 'Elle bascule avant même que je pousse : trop de poids vers le vide. Fais reculer une brique du bas, pour faire contrepoids.' : 'Elle tombe en arrière ! Trop de poids de ce côté.', 'oups'); return; }
        var a = -e.milieu, l = pieces(a); v.aplomb({ x: e.milieu, y: h, z: 2.35, e: 'ok', vite: true }); l.forEach(function (p, i) { v.glisser(i, p, 0.9, 0); }); X.S.bruit('roule'); v.animer(0.95, function () { /* la pile avance */ }, function () {
          v.aplomb({ x: 0, y: h, z: 2.35, e: 'juste' }); occupe = X.etat.occupe = false; X.S.bruit('droit'); var bout = fr(e.depasse) + ' plots';
          if (e.depasse >= but - 1e-9) { gagne(bout); return; } X.dit(niv ? 'Le bout arrive à ' + bout + '. ' + (e.depasse > seuil ? 'Mieux que les livres ! ' : 'Les livres allaient à ' + fr(seuil) + '. ') + (essais > 2 ? 'Un secret : fais reculer la brique bleue d’un plot, elle fera contrepoids.' : 'Décale autrement, et pousse encore.') : 'Ça tient ! Mais le bout n’est pas au drapeau. ' + (essais > 1 ? 'Avance surtout la brique du haut.' : 'Décale encore.'), 'cherche');
        });
      }
      function gagne(bout) {
        X.marquer('e-accroche'); X.resultat(true); X.S.bruit('juste'); X.etat.phase = 'gagne';
        var d2 = { cle: 'accroche', nom: 'La pile accrochée', lots: [['b24', 'rouge', n]], sans: 'Des livres avec un élastique autour : eux aussi ne font plus qu’un.', quoi: 'Refaire la pile qui penche avec des briques emboîtées, et la comparer avec des livres simplement posés.', prends: 'Prends ' + NOMBRE[n] + ' grandes briques. Refais ta pile, en appuyant fort.', scene: function () { v.finir(); },
          pas: [{ t: 'Accroche les briques comme sur l’écran. Appuie bien !' }, { t: 'Pose-la au bord de la table, et pousse la pile entière, doucement, jusqu’à la limite.' }, { t: 'Compte les plots qui dépassent. Puis regarde : une brique a-t-elle lâché, ou est-ce toute la pile qui penche ?' }], question: 'Sur ta table, le bout dépasse de combien ?',
          choix: [['Comme à l’écran', 1, 'Les plots ont tenu, et le poids a obéi.'], ['Un peu moins', 2, 'Normal : à la limite, tout tremble. Recule d’un cheveu, c’est déjà très bien.'], ['Une brique a lâché', 3, 'Le calcul croyait que les plots tiennent toujours. Les vrais plots s’usent : c’est la table qui a raison !']], suites: [['Une vraie pile de pont', function () { X.question('pont'); }]] };
        X.outils(X.gros('vrai', 'Je le fais en vrai') + X.gros('record', niv === 2 ? 'Encore' : 'Je cherche mieux', 1) + X.gros('pile', 'Revoir les livres', 1), { vrai: function () { X.memo = null; A.table(X, d2); X.garder(null); }, record: function () { X.etat.phase = 'accroche'; dresser(); X.dit('Le record, avec ' + NOMBRE[n] + ' briques : ' + fr(Q.record(n).depasse) + ' plots. Tu le trouves ?', 'cherche'); }, pile: X.refaire });
        X.dit(bout + ' ! ' + ['Accrochées, elles vont plus loin que les livres.', 'Mieux que les livres ! Accrochées, elles se retiennent ; et une brique qui recule fait contrepoids.', 'Le record. Posé, chaque étage doit tenir tout seul ; emboîté, seul le tout compte. La brique qui recule fait contrepoids, comme sur une grue.'][niv], 'joie');
      }
    }
    X.accroche = accroche; X.etat.accroche = accroche;
    if (X.memo && X.memo.pari) { d.reprise = true; d.pas = etapes(); d.prends = 'Sors ' + NOMBRE[N] + ' ' + o.p + '.'; A.table(X, d); d.reprise = false; } else parier();
  };
  E.BUTS = [4, 5, 5.5];      // jusqu'où doit aller la pile accrochée, en plots
  E.pile.court = 'empile quatre livres pareils au bord de la table. Pousse celui du haut, puis les deux du haut, puis les trois, et mesure.'; E.pile.OBJETS = OBJETS; E.pile.CAUSES = MOINS.concat(PLUS);
})(typeof window === 'undefined' ? global : window);
