/* « Devine, puis essaie sur la vraie table » : les essais de joueurs/briques.js, sauf la pile qui penche (pile.js). Chacun suit le même chemin :
 *   deviner ; comprendre à l'écran, avec les mains ; faire en vrai, étape par étape, avec ce que l'on a ; dire ce que l'on a vu, et chercher d'où vient l'écart. Un parent valide (missions.js).
 * X : ce que prête jeu.js. Aide : les morceaux communs, repris par pile.js. Tous les nombres dits ici sont recomptés par verifier.js (Essais.comptes). */
(function (monde) {
  'use strict';
  var E = monde.Essais = {}, A = monde.Aide = {};
  function P(t, x, z, y, r, c) { return { t: t, x: x, z: z, y: y, r: r, c: c }; }
  A.P = P;
  // des réponses à toucher : [{ t, html, v, nom }] ; suite(v, bouton)
  A.choix = function (X, texte, l, suite, humeur) { var act = {}, h = l.map(function (o, i) { act['c' + i] = function (b) { suite(o.v, b); }; return '<button type="button" class="gros clair" data-a="c' + i + '"' + (o.nom ? ' aria-label="' + o.nom + '"' : '') + '>' + (o.html || '') + (o.t ? X.insec(o.t) : '') + '</button>'; }).join(''); X.outils('<div class="reponses">' + h + '</div>', act); X.dit(texte, humeur || 'cherche'); };
  // une question qui a une bonne réponse : une erreur s'explique, puis on recommence. l : [[mot, pourquoi ce n'est pas ça ou '' si c'est juste]]
  A.demander = function (X, texte, l, suite) { var rate = false; X.etat.phase = 'question'; X.etat.bon = l.map(function (o) { return o[1]; }).indexOf(''); A.choix(X, texte, l.map(function (o, i) { return { t: o[0], v: i }; }), function (i, b) { if (l[i][1]) { if (!rate) X.resultat(false); rate = true; X.S.bruit('non'); b.disabled = true; X.dit(l[i][1], 'oups'); return; } if (!rate) X.resultat(true); X.S.bruit('juste'); suite(); }); };
  // des étapes que l'on suit à son rythme : [{ t, f }] ; mot : le dernier bouton
  A.marche = function (X, l, suite, mot, avant) {
    (function pas(k) {
      if (k < 0) return avant(); if (k >= l.length) return suite(); X.etat.phase = 'pas'; X.etat.k = k; if (l[k].f) l[k].f();
      X.outils('<div class="marche">' + (k || avant ? '<button type="button" class="rond" data-a="retour" aria-label="L’étape d’avant">' + X.ic('arriere') + '</button>' : '') + (l.length > 1 ? '<div class="barre" role="img" aria-label="Étape ' + (k + 1) + ' sur ' + l.length + '"><i style="width:' + Math.round((k + 1) / l.length * 100) + '%"></i></div>' : '') + X.gros('suite', k === l.length - 1 ? mot || 'Et maintenant ?' : 'Suivant') + '</div>', { retour: function () { pas(k - 1); }, suite: function () { pas(k + 1); } }); X.dit(l[k].t, l[k].h || 'cherche');
    })(0);
  };
  /* la vraie table. d : { cle, nom, quoi (une phrase pour le parent), prends, lots: [[type, couleur, combien]], garde: la prudence, pas: les étapes, question, choix: [[mot, constat, ce que l'on répond]], suites: [[mot, fonction]] }
   * « mesure » remplace question et choix quand l'essai se mesure (pile.js) */
  A.table = function (X, d) {
    function preparer() {
      X.etat.phase = 'prepare'; X.garder(X.memo = X.memo || { t: 1 }); if (d.scene) d.scene(); var l = []; (d.lots || []).forEach(function (o) { for (var i = 0; i < o[2]; i++) l.push(P(o[0], 0, 0, 0, 0, o[1])); });
      X.outils((l.length ? X.lots(l) : '') + '<p class="sans">' + X.insec((d.lots ? '<b>Sans briques ?</b> ' : '') + (d.sans || X.e.sans)) + '</p>' + (d.garde ? '<p class="sans garde">' + X.insec(d.garde) + '</p>' : '') + X.gros('go', 'C’est prêt') + X.gros('tard', 'Plus tard', 1), { go: function () { A.marche(X, d.pas, raconter, 'J’ai essayé !', preparer); }, tard: X.accueil }); X.dit(d.prends, 'content');
    }
    function raconter() { if (d.mesure) return d.mesure(finir); X.etat.phase = 'constat'; A.choix(X, d.question, d.choix.map(function (c, i) { return { t: c[0], v: i }; }), function (i) { finir(d.choix[i][1], d.choix[i][2]); }); }
    function finir(constat, texte) {
      var ok = X.declarer(d.cle, d.nom, d.quoi, constat); X.etat.phase = 'fin'; X.S.bruit('juste'); var act = {}; X.outils((d.suites || []).map(function (s, i) { act['s' + i] = s[1]; return X.gros('s' + i, s[0], i ? 1 : 0); }).join('') + X.gros('refaire', 'Recommencer', 1) + (d.garde || !d.lots ? '' : '<p class="sans">Range les petites pièces loin des tout-petits.</p>'), Object.assign(act, { refaire: X.refaire })); X.dit(texte + (ok ? ' Montre-le à un parent : il te donnera tes points.' : ''), 'joie');
    }
    if (d.reprise) { X.etat.phase = 'reprise'; if (d.scene) d.scene(); X.outils(X.gros('oui', 'Oui, je raconte !') + X.gros('voir', 'Revoir les étapes', 1) + X.gros('debut', 'Depuis le début', 1), { oui: raconter, voir: preparer, debut: X.refaire }); X.dit('Te revoilà ! Alors, tu l’as essayé sur la vraie table ?', 'content'); } else preparer();
  };
  // le passage de l'écran à la table : ce qui a été compris est gardé, même si l'essai attend demain
  A.versTable = function (X, texte, d, plus) { X.fini(); X.etat.phase = 'compris'; X.S.bruit('juste'); X.outils(X.gros('table', 'À moi, pour de vrai !') + (plus ? X.gros('plus', plus[0], 1) : '') + X.gros('refaire', 'Encore une fois', 1), { table: function () { A.table(X, d); }, plus: plus && plus[1], refaire: X.refaire }); X.dit(texte, 'joie'); };
  A.reprendre = function (X, d) { d.reprise = true; A.table(X, d); d.reprise = false; };

  /* ---------- les nombres : dix briques à droite valent une brique à gauche ---------- */
  var RANGS = [['unités', 'jaune'], ['dizaines', 'bleu'], ['centaines', 'rouge']];
  // n : [unités, dizaines, centaines] ; des piles de cinq, pour voir combien sans compter
  function boulier(n) { var l = [], c, i, large = n.length; for (c = 0; c < large; c++) for (i = 0; i < n[c]; i++) l.push(P('b22', (large - 1 - c) * 8 + Math.floor(i / 5) * 2, 0, (i % 5) * 3, 0, RANGS[c][1])); return l; }
  function eparpille(n) { var l = [], i; for (i = 0; i < n; i++) l.push(P('b22', (i % 5) * 3.1 + (i * 7 % 5) * 0.2, Math.floor(i / 5) * 3.2 + (i * 3 % 4) * 0.25, 0, i % 2, 'jaune')); return l; }
  function tours(n) { var l = [], i, d = Math.floor(n / 10); for (i = 0; i < n; i++) l.push(i < d * 10 ? P('b22', Math.floor(i / 10) * 3, 0, (i % 10) * 3, 0, 'bleu') : P('b22', d * 3 + 1.5, 0, (i - d * 10) * 3, 0, 'jaune')); return l; }
  function somme(n) { return n.reduce(function (a, x) { return a + x; }, 0); }
  E.boulier = function (X) {
    var v = X.vue, petit = X.niv === 0, but = [13, 34, 58][X.niv], plus = [0, 8, 67][X.niv], large = X.niv === 2 ? 3 : 2, n = [0, 0, 0].slice(0, large), cadre = petit ? null : [P('b11', -1, 0, 0, 0, 'jaune'), P('b11', large * 8 - 2, 1, 13, 0, 'jaune')];
    function voir(l, c) { v.poser(l, c); v.cote(0.18, 0.3); }
    var d = { cle: 'boulier', nom: 'Un nombre avec peu de briques', lots: petit ? [['b22', 'jaune', 5], ['b24', 'bleu', 5]] : [['b22', 'jaune', 9], ['b22', 'bleu', 9]], scene: function () { if (petit) voir(tours(24)); else { n = chiffres(but + plus, large); voir(boulier(n), cadre); } },
      quoi: petit ? 'Deviner combien de briques dans une poignée, puis les ranger par tours de dix pour compter.' : 'Montrer des nombres avec deux rangées de briques, une pour les dizaines et une pour les unités, et faire l’échange de dix contre une.',
      prends: petit ? 'Prends une grosse poignée de briques. N’importe lesquelles !' : 'Prends une vingtaine de petites briques et une feuille. Trace un trait au milieu : à gauche les dizaines, à droite les unités.',
      pas: petit ? [{ t: 'Pose ta poignée sur la table. Sans compter, dis un nombre !', f: function () { voir(eparpille(17)); } }, { t: 'Fais des tours de dix briques. Compte bien !', f: function () { voir(tours(17)); } }, { t: 'Dis combien de tours de dix, puis combien il en reste. Voilà ton nombre !', f: function () { voir(tours(24)); } }]
        : [{ t: 'Quelqu’un dit un nombre plus petit que cent. Montre-le avec le moins de briques possible.', f: function () { voir(boulier(chiffres(27, large)), cadre); } }, { t: 'Il en dit un deuxième. Ajoute ses briques, chacune de son côté.', f: function () { voir(boulier(large > 2 ? [12, 6, 0] : [12, 6]), cadre); } }, { t: 'Dix briques à droite ? Échange-les contre une seule à gauche. Puis lis le résultat.', f: function () { voir(boulier(chiffres(72, large)), cadre); } }, { t: 'Vérifie en faisant l’addition sur une feuille.' }],
      question: petit ? 'Alors, ton nombre deviné était…' : 'Tes briques et la feuille disent-elles la même chose ?',
      choix: petit ? [['Trop petit', 2, 'On croit souvent qu’il y en a moins. En tas, elles se cachent !'], ['Presque juste', 1, 'Tu as l’œil ! Essaie avec une poignée deux fois plus grosse.'], ['Trop grand', 2, 'Étalées, elles prennent de la place, et on croit en voir plus.']]
        : [['Oui', 1, 'Voilà comment marche un boulier : la place d’une brique dit ce qu’elle vaut.'], ['Non, un peu moins', 3, 'Un échange a peut-être été oublié : dix à droite, c’est une de plus à gauche.'], ['Non, un peu plus', 3, 'As-tu bien enlevé les dix briques de droite après l’échange ?']],
      suites: [['Le défi suivant : dix paquets', function () { X.essai('rang'); }]] };
    if (X.memo) return A.reprendre(X, d); X.etat.phase = 'devine';
    if (petit) {
      voir(eparpille(13)); A.choix(X, 'Combien de briques ? Dis vite, sans compter !', [10, 13, 20].map(function (k) { return { t: String(k), v: k }; }), function (k) { v.poser(tours(13)); v.cote(0.18, 0.3); X.S.bruit('pose'); A.marche(X, [{ t: (k === 13 ? 'Oui, treize ! ' : 'Pas facile ! ') + 'Regarde, je les range : une tour de dix, et encore trois. Treize !', h: 'joie' }], function () { voir(tours(24)); A.demander(X, 'Et là, combien de briques ? Les tours bleues en ont dix.', [['6', 'Six, c’est le nombre de choses que tu vois. Mais une tour bleue vaut dix !'], ['24', ''], ['42', 'Deux tours de dix : vingt. Et quatre toutes seules.']], function () { A.versTable(X, 'Vingt-quatre ! Dix, vingt, et quatre. On compte bien plus vite par dix.', d); }); }); }); return;
    }
    voir([P('b22', 8, 0, 0, 0, 'bleu')], cadre); A.demander(X, 'À droite, une brique vaut 1. À gauche, elle vaut 10' + (large > 2 ? ', puis 100' : '') + '. Combien de briques faut-il, au moins, pour montrer ' + but + ' ?', [[String(but), 'Avec des briques qui valent toutes 1, oui. Mais ici, une bleue vaut dix à elle seule !'], [String(somme(chiffres(but, 2))), ''], ['10', 'Pas tout à fait. Combien de dizaines dans ' + but + ' ? Et combien d’unités ?']], poser);
    function poser() { X.etat.phase = 'pose'; dessiner(); X.dit(Math.floor(but / 10) + ' dizaines et ' + but % 10 + ' unités. Pose-les !', 'cherche'); }
    function cases(actif) { return '<div class="rangees' + (actif ? '' : ' lues') + '">' + n.map(function (_, i) { var c = n.length - 1 - i; return actif && c > 1 ? '' : '<div class="rangee"><small>' + RANGS[c][0] + '</small><b style="color:' + { jaune: '#8a6200', bleu: '#1f62c4', rouge: '#b3261c' }[RANGS[c][1]] + '">' + n[c] + '</b>' + (actif ? '<button type="button" class="rond" data-a="m' + c + '" aria-label="Enlever une brique des ' + RANGS[c][0] + '">' + X.ic('moins') + '</button><button type="button" class="rond" data-a="p' + c + '" aria-label="Ajouter une brique aux ' + RANGS[c][0] + '">' + X.ic('plus') + '</button>' : '') + '</div>'; }).join('') + '</div>'; }
    function change(c, s) { return function () { n[c] = Math.max(0, Math.min(9, n[c] + s)); dessiner(); if (n[0] + n[1] * 10 === but) { X.S.bruit('juste'); X.resultat(true); ajouter(); } }; }
    function dessiner() { voir(boulier(n), cadre); X.etat.n = n.slice(); X.outils(cases(true), { p0: change(0, 1), p1: change(1, 1), m0: change(0, -1), m1: change(1, -1) }); }
    function ajouter() { X.etat.phase = 'ajoute'; X.outils(cases() + X.gros('plus', 'J’ajoute ' + plus), { plus: function () { n = [n[0] + plus % 10, n[1] + Math.floor(plus / 10), 0].slice(0, large); voir(boulier(n), cadre); echanger(true); } }); X.dit(but + ', avec ' + somme(n) + ' briques seulement ! Et si on ajoute ' + plus + ' ?', 'joie'); }
    function echanger(debut) {
      X.etat.phase = 'echange'; X.etat.n = n.slice(); var c = n[0] > 9 ? 0 : n[1] > 9 ? 1 : -1; if (c < 0) return conclure();
      X.outils(cases() + X.gros('troc', 'Dix contre une'), { troc: function () { n[c] -= 10; n[c + 1]++; voir(boulier(n), cadre); echanger(); } }); X.dit((debut ? '' : 'Et maintenant, ') + n[c] + ' briques dans les ' + RANGS[c][0] + ' : c’est trop. Dix ' + RANGS[c][0] + ', c’est une seule ' + (c ? 'centaine' : 'dizaine') + '. Échange !', 'cherche');
    }
    function conclure() { var s = somme(chiffres(but, 2)) + somme(chiffres(plus, 2)), r = somme(n), t = but + ' et ' + plus + ' font ' + (but + plus) + '. '; A.versTable(X, t + (X.niv === 2 ? 'Tu avais ' + s + ' briques, il en reste ' + r + ' : chaque échange en enlève neuf.' : 'Dix briques sont parties, une seule est arrivée, et c’est le même nombre.'), d); }
  };
  function chiffres(n, large) { return [n % 10, Math.floor(n / 10) % 10, Math.floor(n / 100)].slice(0, large); }

  /* ---------- le calcul : dix paquets, moins un ---------- */
  function paquets(k, t) { var w = t === 'b24' ? 4 : 2, l = [], i; for (i = 0; i < k; i++) l.push(P(t, (i % 5) * (w + 0.5), Math.floor(i / 5) * 2.6, 0, 0, i === 9 ? 'jaune' : 'rouge')); return l; }
  function rectangle(tourne) { return tourne ? [P('b24', 0, 0, 0, 1, 'bleu'), P('b22', 0, 4, 0, 0, 'jaune')] : [P('b24', 0, 0, 0, 0, 'bleu'), P('b22', 4, 0, 0, 0, 'jaune')]; }
  E.rang = function (X) {
    var v = X.vue, petit = X.niv === 0, t = X.niv === 2 ? 'b24' : 'b22', p = X.niv === 2 ? 8 : 4, cadre = petit ? [P('b11', -0.5, -0.5, 0, 0, 'bleu'), P('b11', 5.5, 5.5, 0, 0, 'bleu')] : null; function voir(l) { v.poser(l, cadre); v.cote(petit ? 0 : 0.12, 0.95); }
    var d = { cle: 'rang', nom: petit ? 'Le rectangle qui tourne' : 'Dix paquets, moins un', lots: petit ? [['b24', 'bleu', 1], ['b22', 'jaune', 1]] : [[t, 'rouge', 10]], scene: function () { voir(petit ? rectangle(false) : paquets(10, t)); }, sans: petit ? 'Douze boutons, en deux rangs de six.' : 'Des morceaux de sucre, en rangs de ' + p + '.',
      quoi: petit ? 'Compter les plots d’un rectangle de briques, le tourner, et compter encore.' : 'Avec dix briques pareilles, trouver le nombre de plots quand quelqu’un en cache une, deux ou trois, sans tout compter.',
      prends: petit ? 'Prends une brique de 8 plots et une de 4. Sors-les !' : 'Prends dix briques de ' + p + ' plots, toutes pareilles. Il t’en manque ? Dessine-les sur une feuille.',
      pas: petit ? [{ t: 'Pose-les bout à bout. Compte les plots du doigt : deux rangs de six.', f: function () { voir(rectangle(false)); } }, { t: 'Tourne le tout. Compte encore : six rangs de deux.', f: function () { voir(rectangle(true)); } }, { t: 'Fais un autre rectangle avec d’autres briques, et tourne-le aussi.' }]
        : [{ t: 'Aligne tes dix briques. Combien de plots en tout ? C’est facile : dix fois ' + p + '.', f: function () { voir(paquets(10, t)); } }, { t: 'Quelqu’un cache une, deux ou trois briques sous sa main. Toi, tu ne regardes pas !', f: function () { voir(paquets(8, t)); } }, { t: 'Regarde ce qui reste, et dis combien de plots, sans tout compter. Pars de dix paquets, et enlève.' }, { t: 'Maintenant compte les plots un par un, pour vérifier. Puis échangez les rôles.' }],
      question: petit ? 'Quand le rectangle tourne, le nombre de plots est…' : 'En partant de dix paquets, trouvais-tu le bon nombre ?',
      choix: petit ? [['Pareil', 1, 'Pareil ! Tu connais une multiplication ? Alors tu en connais deux.'], ['Pas pareil', 3, 'Aucun plot n’est parti, pourtant ! Recompte en touchant chaque plot une seule fois.']]
        : [['Presque toujours', 1, 'Tu as pris le chemin court : partir de dix, puis enlever.'], ['Pas toujours', 2, 'On oublie parfois combien de plots il y a dans une brique cachée. Enlève des paquets entiers !'], ['Compter allait plus vite', 3, 'Avec peu de briques, peut-être ! Essaie avec dix-neuf : vingt paquets, moins un.']],
      suites: [['Un rectangle, un carré, une pyramide', function () { X.essai('pyramide'); }]] };
    if (X.memo) return A.reprendre(X, d); X.etat.phase = 'devine';
    if (petit) {
      voir(rectangle(false)); A.marche(X, [{ t: 'Deux rangs de six plots. Regarde bien, je vais le tourner !' }], function () { voir(rectangle(true)); X.S.bruit('roule'); A.demander(X, 'Six rangs de deux, maintenant. Y a-t-il plus de plots qu’avant ?', [['Plus', 'Il est plus haut, mais moins large. Aucune brique n’est arrivée !'], ['Pareil', ''], ['Moins', 'Il est moins large, mais plus haut. Aucune brique n’est partie !']], function () { A.versTable(X, 'Pareil ! Douze plots, dans un sens comme dans l’autre. Tourner ne change rien.', d); }); }, 'Je tourne !'); return;
    }
    voir(paquets(10, t)); A.demander(X, 'Dix briques de ' + p + ' plots. Combien de plots en tout ?', [[String(10 + p), 'Ce sont dix paquets de ' + p + ' : il y en a bien plus que ' + (10 + p) + '.'], [String(10 * p), ''], [String(10 * p + 20), 'Un peu moins ! Dix fois ' + p + ' : écris ' + p + ', puis un zéro.']], function () { v.enlever(9, function () { X.S.bruit('roule'); }); A.demander(X, 'J’enlève une brique : la jaune. Il en reste neuf. Combien de plots ?', [[String(10 * p - 1), 'Un seul plot de moins ? C’est toute une brique qui est partie, avec ses ' + p + ' plots.'], [String(9 * p), ''], [String(8 * p), 'Tu as enlevé deux briques. Il n’en manque qu’une.']], loin); });
    function loin() { var a = X.niv === 2 ? 19 : 9, b = X.niv === 2 ? 8 : 6, z = (a + 1) * b; A.demander(X, 9 * p + ' ! Donc 9 fois ' + p + ', c’est ' + 10 * p + ' moins ' + p + '. Et ' + a + ' fois ' + b + ', sans briques ?', [[String(z - 1), 'Pense aux paquets : ' + (a + 1) + ' fois ' + b + ' font ' + z + ', puis enlève un paquet entier de ' + b + '.'], [String(z + b), 'Il faut enlever un paquet, pas l’ajouter : ' + z + ' moins ' + b + '.'], [String(a * b), '']], function () { A.versTable(X, a + ' fois ' + b + ', c’est ' + z + ' moins ' + b + ' : ' + a * b + '. Tu n’as rien appris par cœur, tu as pris le chemin court.', d); }); }
  };

  /* ---------- l'histoire : la pyramide à degrés ---------- */
  var TEINTES = ['jaune', 'orange', 'rouge', 'marron', 'bleu', 'vert'];
  function pyramide(n) { var l = [], k, i, j, o; for (k = n; k > 0; k--) { o = n - k; for (i = 0; i < k; i++) for (j = 0; j < k; j++) { l.push(P('b22', o + 2 * i, o + 2 * j, o * 3, 0, TEINTES[k - 1])); l[l.length - 1].e = o; } } return l; }
  // un seul étage, vu de dessus, avec ses équerres : 1, puis 3, 5, 7 briques
  function equerres(n) { var l = [], i, j; for (i = 0; i < n; i++) for (j = 0; j < n; j++) l.push(P('b22', 2 * i, 2 * j, 0, 0, TEINTES[Math.max(i, j)])); return l; }
  function carres(n) { return n * (n + 1) * (2 * n + 1) / 6; }
  E.pyramide = function (X) {
    var v = X.vue, petit = X.niv === 0; function voir(l, T) { v.poser(l); v.cote(0.5, T || 0.5); }
    var d = { cle: 'pyramide', nom: 'La pyramide de trois étages', lots: [['b22', 'jaune', 14]], scene: function () { voir(pyramide(3)); }, quoi: 'Prévoir combien de briques il faut pour une pyramide de trois étages, puis la construire et compter.',
      prends: 'Prends quatorze petites briques carrées. Il t’en manque ? Fais deux étages : cinq suffisent.',
      pas: [{ t: 'En bas, un carré : trois rangs de trois. Serre bien les briques.', f: function () { voir(pyramide(3).filter(function (p) { return !p.e; }), 0.8); } }, { t: 'Au-dessus, un carré de deux rangs de deux, bien au milieu. Chaque brique en attache quatre !', f: function () { voir(pyramide(3).filter(function (p) { return p.e < 2; }), 0.7); } }, { t: 'La dernière tout en haut. Soulève doucement la pyramide par le bas : tient-elle en un seul morceau ?', f: function () { voir(pyramide(3)); } }, { t: 'Et pour un étage de plus, dessous, combien de briques ? Dis-le à quelqu’un, sans construire.' }],
      question: 'Combien de briques as-tu posées ?', choix: [['Quatorze, comme prévu', 1, 'Un, quatre, neuf : le calcul l’avait dit avant les mains.'], ['Une autre pyramide', 2, 'Raconte-la ! Combien à chaque étage ? Compte-les avant de les construire, la prochaine fois.'], ['Elle s’est cassée', 3, 'Décale bien l’étage du dessus d’un seul plot : chaque brique doit être à cheval sur quatre autres.']],
      suites: [['Et si la pile penche ?', function () { X.essai('pile'); }]] };
    var PIERRE = 'La première grande pyramide d’Égypte ressemblait à cela : six étages de pierre, à Saqqarah, il y a plus de 4 600 ans.';
    if (X.memo) return A.reprendre(X, d); X.etat.phase = 'devine';
    if (petit) { voir(pyramide(2)); A.demander(X, 'En haut, une brique. Dessous, quatre. Combien pour l’étage encore dessous ?', [['5', 'Regarde : un, puis quatre. Il faut un carré plus grand, avec trois briques de chaque côté.'], ['9', ''], ['12', 'Un peu moins. Trois rangs de trois : compte-les sur tes doigts.']], function () { voir(equerres(3), 1.1); A.marche(X, [{ t: 'Neuf ! Trois rangs de trois.', h: 'joie' }, { t: 'Et hop, les deux autres étages dessus. Quatorze briques en tout.', f: function () { voir(pyramide(3)); } }], function () { A.versTable(X, PIERRE + ' À toi !', d); }); }); return; }
    var n = X.niv === 1 ? 3 : 4, faux = X.niv === 1 ? [['9', 'Neuf, c’est seulement l’étage du bas : trois rangs de trois. Ajoute les autres.'], ['14', ''], ['18', 'Un peu moins : un, plus quatre, plus neuf.']] : [['16', 'Seize, c’est seulement l’étage du bas : quatre rangs de quatre.'], ['30', ''], ['64', 'Ce serait un gros cube de quatre étages pleins. La pyramide rétrécit : 1, 4, 9, 16.']];
    voir(pyramide(1)); A.demander(X, 'Une pyramide de ' + (n === 3 ? 'trois' : 'quatre') + ' étages. En haut, une brique ; dessous, un carré de deux sur deux, et ainsi de suite. Combien de briques en tout ?', faux, function () {
      voir(pyramide(n)); A.marche(X, [{ t: (n === 3 ? 'Un, quatre, neuf : quatorze.' : 'Un, quatre, neuf, seize : trente.') + ' Et chaque brique est à cheval sur quatre autres : tout se tient.', h: 'joie' }, { t: 'Regarde un étage de dessus. Une brique, puis une équerre de 3, une de 5, une de 7. Toujours deux de plus !', f: function () { voir(equerres(4), 1.45); } }], function () {
        var six = X.niv === 2; voir(pyramide(six ? 6 : 4)); A.demander(X, six ? 'Six étages, comme à Saqqarah. Trente briques pour quatre étages : et pour six ?' : 'Un étage de plus, dessous : quatre rangs de quatre. Combien de briques en tout ?', six ? [['36', 'C’est l’étage du bas tout seul : six rangs de six.'], ['66', 'Il en manque un : ajoute le cinquième étage, 25, et le sixième, 36.'], ['91', '']] : [['18', 'Quatorze, plus quatre rangs de quatre : ce n’est pas quatre de plus, c’est seize.'], ['30', ''], ['28', 'Presque ! Quatorze et seize.']], function () { A.versTable(X, (six ? '30, 25 et 36 : 91 briques. ' : 'Quatorze et seize : trente ! ') + PIERRE, d); });
      }, 'Un défi !');
    });
  };

  /* ---------- la musique : plus court, plus aigu ---------- */
  var LONGUEURS = [12, 9, 8, 6, 4, 3], GRAVE = 196;      // en plots ; la note de la corde entière
  function hauteur(n) { return GRAVE * 12 / n; }          // à tension égale, moitié de longueur : deux fois plus de vibrations
  if (monde.document) monde.Cordes = (function () {
    var ctx = null, en = []; return { taire: function () { en.forEach(function (o) { try { o.stop(); } catch (e) { /* déjà finie */ } }); en = []; },
      sonner: function (f, quand) { if (monde.Son.muet || document.hidden) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); var t = ctx.currentTime + (quand || 0); [1, 2, 3, 4].forEach(function (k) { var o = ctx.createOscillator(), g = ctx.createGain(); o.frequency.value = f * k; g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(0.16 / (k * k), t + 0.008); g.gain.exponentialRampToValueAtTime(0.0003, t + 1.3 / Math.sqrt(k)); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + 1.4); en.push(o); }); en = en.slice(-24); } catch (e) { /* sans son */ } } };
  })();
  E.corde = function (X) {
    var v = X.vue, k = 0, vus = {}, B = []; [0, 3].forEach(function (y) { B.push(P('b24', 0, 0, y, 1, 'marron'), P('b24', 14, 0, y, 1, 'marron')); }); [0, 3].forEach(function (z) { for (var i = 0; i < 3; i++) B.push(P('b14', 2 + 4 * i, z, 0, 0, 'orange')); });
    function pont(n) { var x = n === 12 ? 17.5 : 2 + n - 0.5; return [P('b12', x, 1, 0, 1, 'bleu'), P('b12', x, 1, 3, 1, 'jaune')]; }
    function voir(n) { v.poser(B.concat(pont(n))); v.cote(0.22, 0.5); v.tendre({ x0: 2, x: 2 + n, x1: 14, y: 6, z: 2 }); }
    function jouer(n) { v.pincer(); monde.Cordes.sonner(hauteur(n)); }
    var d = { cle: 'corde', nom: 'Une boîte qui chante', lots: [['b12', 'bleu', 1], ['b12', 'jaune', 1]], scene: function () { voir(6); }, quoi: 'Avec un grand : un élastique autour d’une boîte, une brique glissée dessous, et écouter ce qui change quand la corde est plus courte.',
      prends: 'Appelle un grand. Prenez une boîte solide sans couvercle, un ou deux élastiques, et deux petites briques.', garde: 'Avec un grand : un élastique tendu claque. Jamais vers un visage, jamais autour du cou ou des doigts.',
      pas: [{ t: 'Un grand passe l’élastique autour de la boîte, dans la longueur, au-dessus du trou.', f: function () { voir(12); } }, { t: 'Pince-le doucement avec un doigt. Écoute bien, et chante la note.', f: function () { voir(12); jouer(12); } }, { t: 'Empile tes deux briques, et glisse-les sous l’élastique, au milieu. Pince un seul côté.', f: function () { voir(6); jouer(6); } }, { t: 'Approche les briques du bord, et pince le petit bout. La note monte-t-elle, ou descend-elle ?', f: function () { voir(3); jouer(3); } }],
      question: 'Sur ta boîte, plus la corde est courte, plus la note est…', choix: [['Aiguë', 1, 'Comme sur une guitare : le doigt raccourcit la corde, et la note monte.'], ['Grave', 3, 'Étonnant ! L’élastique s’est peut-être détendu en bougeant. Tire-le un peu pareil, et réessaie.'], ['Pareille', 2, 'Les briques touchent-elles bien l’élastique ? Sinon, toute la corde vibre encore. Ajoute une brique dessous.']],
      suites: [['Écouter d’autres instruments', function () { location.href = '../jeu-instruments/'; }]] };
    if (X.memo) return A.reprendre(X, d); X.etat.phase = 'devine'; voir(12);
    A.choix(X, ['Une corde sur une boîte. Je vais la raccourcir. Sa voix sera-t-elle petite comme une souris, ou grosse comme un ours ?', 'Une corde tendue sur une boîte. Si je la raccourcis, la note sera-t-elle plus aiguë ou plus grave ?', 'Une corde tendue sur une boîte. Je la coupe exactement en deux avec un petit pont. Que devient la note ?'][X.niv], X.niv ? [{ t: 'Plus aiguë', v: 1 }, { t: 'Plus grave', v: 0 }] : [{ t: 'Une souris', v: 1 }, { t: 'Un ours', v: 0 }], function (r) { chercher(r); });
    // on glisse le petit pont et on pince ; les plus grands cherchent à l'oreille la moitié, puis les deux tiers
    function chercher(r) {
      var buts = [[], [6], [6, 8]][X.niv], b = 0; X.etat.phase = 'cherche'; X.etat.buts = buts; montrer(); X.dit(['On va bien voir ! Pince la corde, puis raccourcis-la.', 'On écoute ! Pince la corde. Puis raccourcis-la, et cherche la même note, mais plus haute.', 'Écoute. Le modèle joue la corde entière, puis la note à trouver : la même, une octave plus haut. Où poser le pont ?'][X.niv], 'cherche');
      function n() { return LONGUEURS[k]; }
      function aller(s) { return function () { var q = k + s; if (q < 0 || q >= LONGUEURS.length) { X.S.bruit('non'); return; } k = q; voir(n()); jouer(n()); vus[n()] = 1; montrer(); if (!buts.length && Object.keys(vus).length >= 3) conclure(); }; }
      function montrer() { X.etat.n = n(); var act = { court: aller(1), long: aller(-1), pince: function () { jouer(n()); vus[n()] = 1; }, modele: function () { monde.Cordes.sonner(hauteur(12)); monde.Cordes.sonner(hauteur(buts[b]), 0.75); }, voila: function () { if (n() !== buts[b]) { X.resultat(false); X.S.bruit('non'); X.dit(n() > buts[b] ? 'Pas tout à fait : cette note est trop grave. Raccourcis encore.' : 'Pas tout à fait : cette note est trop aiguë. Rallonge un peu.', 'oups'); return; } X.resultat(true); X.S.bruit('juste'); if (++b < buts.length) { X.dit('L’octave ! La moitié pile : la corde vibre deux fois plus vite. Maintenant une autre note, un peu plus grave que celle-là. Écoute le modèle.', 'joie'); montrer(); return; } conclure(); } };
        X.outils('<div class="marche"><button type="button" class="rond" data-a="court" aria-label="Plus courte"' + (k < LONGUEURS.length - 1 ? '' : ' disabled') + '>' + X.ic('gauche') + '</button>' + X.gros('pince', 'Pincer') + '<button type="button" class="rond" data-a="long" aria-label="Plus longue"' + (k ? '' : ' disabled') + '>' + X.ic('droite') + '</button></div><div class="defi">' + X.insec(X.niv ? 'La corde qui chante : ' + n() + ' plots sur 12' : 'Raccourcis, puis écoute') + '</div>' + (buts.length ? X.gros('modele', 'Écouter le modèle', 1) + X.gros('voila', 'C’est là !', 1) : ''), act); }
      function conclure() { X.etat.phase = 'compris'; X.apres(buts.length ? 0 : 900, function () { A.versTable(X, (r ? 'Tu l’avais dit : ' : 'Surprise : ') + ['plus la corde est courte, plus sa voix est petite. Une vraie souris !', 'plus c’est court, plus c’est aigu. Et à la moitié pile, c’est la même note, plus haute : l’octave.', 'à la moitié, l’octave ; aux deux tiers, la quinte. Des fractions que l’on entend ! Les Grecs en parlaient déjà.'][X.niv], d); }); }
    }
  };

  /* ---------- le français : construire avec des mots ---------- */
  var VIVES = ['rouge', 'bleu', 'jaune', 'vert', 'orange', 'blanc'];
  // un petit assemblage au hasard : chaque brique s'accroche à la pile, rien ne bascule, et toutes ont une couleur différente. hasard : une fonction de 0 à 1
  function melange(K, n, types, hasard) {
    for (var essai = 0; essai < 200; essai++) { var l = [P(types[0], 0, 0, 0, 0, VIVES[0])], garde = 0; while (l.length < n && garde++ < 300) { var t = types[l.length % types.length], q = l[Math.floor(hasard() * l.length)], r = Math.floor(hasard() * 2), s = K.taille({ t: t, r: r }), w = K.taille(q), p = P(t, q.x + Math.floor(hasard() * (w[0] + s[0] - 1)) - s[0] + 1, q.z + Math.floor(hasard() * (w[1] + s[1] - 1)) - s[1] + 1, K.haut(q), r, VIVES[l.length]); if (!K.refus(l, p)) l.push(p); } if (l.length === n && K.tient(l)) return l; } return [P('b24', 0, 0, 0, 0, 'rouge'), P('b24', 0, 0, 3, 1, 'bleu')];
  }
  E.dos = function (X) {
    var K = X.K, v = X.vue, n = [3, 4, 6][X.niv], types = X.niv ? ['b24', 'b22'] : ['b24', 'b24', 'b22'], l = melange(K, n, types, Math.random), mots = ['Dis la couleur, puis où : dessus, à côté, au bord.', 'Dis la couleur, le sens (en long ou en travers), puis combien de plots elle recouvre.', 'Choisissez d’abord un mot pour chaque chose : devant, à gauche, en travers, et combien de plots se recouvrent.'][X.niv];
    function voir() { v.poser(l); v.cote(0.5, 0.5); }
    var compte = {}; l.forEach(function (p) { compte[p.t] = (compte[p.t] || 0) + 1; }); X.etat.l = l;
    var d = { cle: 'dos', nom: 'Dos à dos', lots: Object.keys(compte).map(function (t) { return [t, t === 'b24' ? 'rouge' : 'jaune', compte[t]]; }), quoi: 'Dos à dos : l’enfant décrit une construction, l’autre la construit sans la voir. Puis on compare, et on cherche quel mot a manqué.', scene: function () { v.poser([P('b24', 0, 0, 0, 0, 'rouge')]); v.cote(0.5, 0.5); },
      prends: 'Trouve quelqu’un ! Donne-lui ces briques, toutes de couleurs différentes. Puis asseyez-vous dos à dos.',
      pas: [{ t: 'Toi seul regardes l’écran. ' + mots, f: function () { voir(); } }, { t: 'Décris les briques une par une, de bas en haut. L’autre peut poser des questions, mais ne regarde pas !' }, { t: 'Fini ? Montrez les deux constructions. Tournez la table pour bien comparer.' }],
      question: 'Combien de briques sont bien à leur place ?', choix: [['Toutes !', 1, 'Tes mots étaient justes, et l’autre a bien écouté. Changez de place !'], ['Presque toutes', 2, 'Quel mot a manqué ? Souvent, « à côté » ne dit pas de quel côté.'], ['Ce n’est pas du tout ça', 3, 'C’est normal, et c’est drôle ! Avant de commencer, montrez-vous où est devant, et où est la gauche.']],
      suites: [['Un autre modèle', function () { X.refaire(); }]] };
    if (X.memo) return A.reprendre(X, d); X.etat.phase = 'devine'; v.poser([P('b24', 0, 0, 0, 0, 'rouge'), P('b24', 1, 0, 3, 1, 'bleu')]); v.cote(0.5, 0.5);
    A.demander(X, ['Je dis : « Pose la bleue dessus. » Ta copie sera-t-elle forcément pareille ?', 'Je dis : « Pose la brique bleue sur la rouge. » L’autre saura-t-il exactement où ?', 'Deux grandes briques. Je dis seulement : « Accroche la bleue sur la rouge. » Combien de résultats différents ?'][X.niv], X.niv === 2 ? [['2', 'Bien plus ! Elle peut glisser plot par plot, et aussi se mettre en travers.'], ['8', 'Encore plus : pense aussi aux façons en travers.'], ['24', '']] : [['Oui', 'Dessus, oui, mais où ? Au bord, au milieu, en travers…'], ['Non', '']], function () {
      A.versTable(X, ['Non ! Elle peut être au bord, au milieu, en travers. Il faut des mots précis.', 'Non ! Deux grandes briques s’accrochent de 24 façons. Un mot précis en choisit une seule.', '24 façons, et trois briques, 1 560 ! Avec des mots précis, on en choisit une seule.'][X.niv] + ' Joue avec quelqu’un, dos à dos.', d);
    });
  };

  E.boulier.court = 'range une poignée de briques par tours de dix, puis compte.'; E.rang.court = 'aligne dix briques pareilles, enlèves-en une, et trouve le nombre de plots sans tout compter.'; E.pyramide.court = 'construis une pyramide de trois étages avec quatorze petites briques carrées.'; E.corde.court = 'avec un grand, tends un élastique autour d’une boîte, glisse deux briques dessous, et écoute.'; E.dos.court = 'dos à dos, décris une construction à quelqu’un qui la refait sans la voir.';
  E.comptes = { boulier: boulier, chiffres: chiffres, tours: tours, eparpille: eparpille, paquets: paquets, rectangle: rectangle, pyramide: pyramide, equerres: equerres, carres: carres, hauteur: hauteur, LONGUEURS: LONGUEURS, melange: melange };
})(typeof window === 'undefined' ? global : window);
