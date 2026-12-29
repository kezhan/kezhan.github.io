/* « Une brique en morceaux » : les fractions que l'on pose. On devine, on couvre la brique de 8 plots avec des moitiés, des quarts et des huitièmes, on compare ; puis on annonce le reste sur la vraie table.
 * À 5 ans : plus c'est petit, plus il en faut. À 8 ans : un quart est plus grand qu'un huitième, et un quart de quoi ? À 11 ans : la somme qui approche de la brique sans la finir, et pourquoi on cherche des morceaux de la même taille.
 * Les lois : lois-part.js. X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, P = A.P, L = monde.LoisPart, NOMS = [['une moitié', 'moitiés'], ['un quart', 'quarts'], ['un huitième', 'huitièmes']];
  function pose(x) { return P(x.t, x.x, x.z, x.y, x.r, x.c); }
  // une somme dite en mots, « une moitié, un quart et un quart » ; les suites longues se disent « quatre huitièmes »
  function dire(n) { var l = [], C = ['', '', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit']; n.forEach(function (k, i) { if (k) l.push(k === 1 ? NOMS[i][0] : C[k] + ' ' + NOMS[i][1]); }); var t = l.length > 1 ? l.slice(0, -1).join(', ') + ' et ' + l[l.length - 1] : l[0]; return t.charAt(0).toUpperCase() + t.slice(1); }
  function frac(a, b) { return '<span class="frac"><i>' + a + '</i><i>' + b + '</i></span>'; }
  E.part = function (X) {
    var gros = innerHeight > innerWidth ? 1.22 : 1.1, v = X.vue, niv = X.niv, petit = niv === 0, n = [0, 0, 0], cadre = [P('b11', -1, 0, 0, 0, 'rouge'), P('b11', 4, 1, 4, 0, 'rouge')], large = [P('b11', -2, 0, 0, 0, 'rouge'), P('b11', 9, 1, 3, 0, 'rouge')];
    function entier(l, c) { v.poser([P('b24', 0, 0, 0, 0, 'rouge')].concat(l || []), c || cadre); v.cote(0.32, 0.62); v.serrer(c === large ? gros : 1); }
    function couverte(m) { entier(L.ranger(m).map(pose)); }
    function cote(l) { v.poser(l, large); v.cote(0.25, 0.62); v.serrer(gros); }
    // la brique de 6 plots : sa moitié est un rang de trois, son tiers une pièce de deux
    function six(moitie, tiers, un) { var l = [P('b23', 0, 0, 0, 0, 'rouge')], i; if (moitie) for (i = 0; i < 3; i++) l.push(P('b11', i, 0, 3, 0, 'vert')); if (tiers) l.push(P('b12', 0, 1, 3, 0, 'jaune')); if (un) l.push(P('b11', 2, 1, 3, 0, 'bleu')); v.poser(l, cadre); v.cote(0.32, 0.62); }

    /* ---------- la vraie table ---------- */
    var d = { cle: 'part', nom: 'Une brique en morceaux', lots: niv === 2 ? [['b23', 'rouge', 1], ['b12', 'jaune', 3], ['b11', 'vert', 3]] : [['b24', 'rouge', 1], ['b22', 'bleu', 2], ['b12', 'jaune', 4]], scene: function () { if (niv === 2) six(true, true); else couverte([1, 2, 0]); },
      quoi: petit ? 'Couvrir une grande brique avec des plus petites, puis trouver la pièce qui va dans le trou.' : 'Entendre des fractions, annoncer combien de plots resteront vides, puis poser les pièces pour vérifier.',
      sans: niv === 2 ? 'Dessine une tablette de 6 carreaux. Découpe des morceaux de 1, 2 et 3 carreaux.' : 'Dessine une tablette de 8 carreaux. Découpe des morceaux de 4, 2 et 1 carreaux.',
      prends: petit ? 'Prends une brique de 8 plots, et des plus petites pour la couvrir.' : niv === 2 ? 'Prends une brique de 6 plots, des pièces de 2, et des pièces d’un seul plot.' : 'Prends une brique de 8 plots, des pièces de 4, et des pièces de 2.',
      pas: petit ? [{ t: 'Pose la grande brique. Couvre-la avec des petites, sans que rien ne dépasse.', f: function () { couverte([1, 2, 0]); } }, { t: 'Enlève tout. Trouve une autre façon de la couvrir !', f: function () { couverte([0, 4, 0]); } }, { t: 'Ferme les yeux : quelqu’un enlève une pièce. Ouvre-les, et cherche celle qui va dans le trou.', f: function () { couverte([1, 1, 0]); } }]
        : niv === 1 ? [{ t: 'Quelqu’un cache deux ou trois petites pièces dans sa main. Il te dit seulement : une moitié et un quart !', f: function () { entier(); } }, { t: 'Sans rien toucher, annonce : combien de plots vont rester vides ?' }, { t: 'Pose les pièces sur la grande brique, et compte ce qui reste. Puis échangez les rôles.', f: function () { couverte([1, 1, 0]); } }]
          : [{ t: 'La brique entière a 6 plots. Quelqu’un te dit deux fractions : une moitié et un tiers, ou un tiers et un sixième.', f: function () { six(); } }, { t: 'Sans rien toucher, annonce : combien de plots vont rester vides ?' }, { t: 'Pose les pièces, et compte ce qui reste. Puis échangez les rôles.', f: function () { six(true, true); } }],
      question: petit ? 'La pièce qui manquait, tu l’as trouvée…' : 'Le reste que tu avais annoncé était…',
      choix: petit ? [['Du premier coup', 1, 'Tu as regardé la taille du trou avant de choisir. C’est la bonne idée !'], ['En essayant', 2, 'Essayer, ça marche aussi ! La prochaine fois, compte d’abord les plots du trou.'], ['Pas encore', 3, 'Compte les plots vides, puis cherche une pièce qui en a autant.']]
        : [['Juste', 1, 'Tu as changé chaque fraction en plots, et les plots s’ajoutent tout seuls.'], ['Trop grand', 2, 'Une pièce a peut-être été oubliée. Dis chaque fraction en plots, puis ajoute.'], ['Trop petit', 3, 'Une fraction a peut-être été comptée trop grande. Coupe la brique en autant de parts, et prends-en une.']],
      suites: [['Un autre calcul avec des briques', function () { X.essai('rang'); }]] };
    if (X.memo) { return A.reprendre(X, d); }

    /* ---------- deviner ---------- */
    if (niv === 2) { entier([P('b22', 5, 0, 0, 0, 'bleu'), P('b12', 7.5, 0, 0, 1, 'jaune'), P('b11', 9, 0, 0, 0, 'vert')], [P('b11', -1, 0, 0, 0, 'rouge'), P('b11', 9, 1, 3, 0, 'rouge')]);
      A.demander(X, 'Une moitié, un quart et un huitième de brique. Ensemble, couvrent-ils la grande ?', [['Oui, toute', 'Compte en plots : la moitié en a quatre, le quart deux, le huitième un seul.'], ['Presque', ''], ['Moins de la moitié', 'La pièce bleue fait déjà la moitié à elle seule !']], function () { n = [1, 1, 1]; couvrir(0, 'Presque ! Un plot reste vide. '); });
    } else { entier([petit ? P('b22', 6, 0, 0, 0, 'bleu') : P('b12', 6, 0, 0, 1, 'jaune')], large);
      if (petit) A.demander(X, 'La grande brique a 8 plots. La bleue en a 4. Combien de bleues pour couvrir la grande ?', [['2', ''], ['4', 'Quatre, ce sont les plots d’une seule bleue. Pose-la dans ta tête : que reste-t-il ?'], ['8', 'Huit, ce sont les plots de la grande. Une bleue en couvre déjà quatre d’un coup !']], function () { v.poser([P('b24', 0, 0, 0, 0, 'rouge')].concat(L.ranger([2, 0, 0]).map(pose)), cadre); couvrirApres('Deux ! Une bleue, c’est la moitié de la grande.'); });
      else A.demander(X, 'La grande brique a 8 plots. La jaune en a 2. Combien de jaunes pour couvrir la grande ?', [['2', 'Deux jaunes ne couvrent que quatre plots.'], ['4', ''], ['6', 'Six jaunes, cela ferait douze plots : ça déborde !']], function () { couverte([0, 4, 0]); couvrirApres('Quatre ! La jaune est donc un quart de la grande.'); });
    }
    function couvrirApres(t) { A.marche(X, [{ t: t, h: 'joie' }], function () { couvrir(0, ''); }, 'À moi de couvrir !'); }

    /* ---------- couvrir la brique ---------- */
    function couvrir(k, avant) {
      var f = L.DEFIS[niv][k]; X.etat.phase = 'couvre'; X.etat.k = k; dessiner();
      X.dit(avant + (!f.n ? 'Couvre la grande brique, comme tu veux !' : f.tailles ? 'Couvre toute la brique avec quatre pièces, et les trois tailles.' : 'Couvre toute la brique avec ' + ['', '', '', 'trois', 'quatre', 'cinq', 'six'][f.n] + ' pièces, pas une de plus.'), 'cherche');
    }
    function dessiner() {
      couverte(n); X.etat.n = n.slice(); X.outils('<div class="rangees parts">' + L.SORTES.map(function (t, i) { var q = L.FRACTION[t], nom = petit ? 'pièce de ' + L.PLOTS[t] + (L.PLOTS[t] > 1 ? ' plots' : ' plot') : NOMS[i][0].replace(/^une? /, ''); return '<div class="rangee"><small>' + (petit ? X.D.piece(t, L.COULEUR[t]) : frac(q[0], q[1])) + '</small><b style="color:' + ['#1f62c4', '#8a6200', '#1f7a35'][i] + '">' + n[i] + '</b><button type="button" class="rond" data-a="m' + i + '" aria-label="Enlever : ' + nom + '">' + X.ic('moins') + '</button><button type="button" class="rond" data-a="p' + i + '" aria-label="Ajouter : ' + nom + '">' + X.ic('plus') + '</button></div>'; }).join('') + '</div>',
        { p0: change(0, 1), p1: change(1, 1), p2: change(2, 1), m0: change(0, -1), m1: change(1, -1), m2: change(2, -1) });
    }
    function change(i, s) { return function () {
      var f = L.DEFIS[niv][X.etat.k], m = n.slice(), reste = L.ENTIER - L.plots(n), c; m[i] += s; if (m[i] < 0) return;
      if (L.plots(m) > L.ENTIER) { X.S.bruit('non'); X.dit(reste ? 'Ça dépasse ! Il ne reste que ' + reste + (reste > 1 ? ' plots.' : ' plot.') : 'Plus de place ! Enlève d’abord une pièce.', 'oups'); return; }
      n = m; dessiner(); X.S.bruit('pose'); if (L.plots(n) < L.ENTIER) return; if (L.juste(n, f)) return trouve(X.etat.k); c = L.pieces(n);
      X.dit(c === f.n ? 'Quatre pièces, oui ! Mais il faut les trois tailles.' : 'Couverte, mais avec ' + c + ' pièces. ' + (c > f.n ? 'Échange deux petites contre une plus grande.' : 'Échange une grande contre deux plus petites.'), 'cherche'); }; }
    function trouve(k) {
      X.etat.phase = 'trouve'; X.S.bruit('juste'); X.resultat(true); var fin = k === L.DEFIS[niv].length - 1, mot = petit ? (k ? 'Trois pièces ! Une grande et deux petites, et rien ne dépasse.' : 'Couverte ! ' + (L.pieces(n) > 4 ? 'Avec de petites pièces, il en faut beaucoup.' : 'Avec de plus petites pièces, il en faudrait davantage.')) : dire(n) + ' : la brique entière !';
      X.outils('<p class="somme">' + (petit ? '' : somme(n)) + '</p>' + X.gros('suite', fin ? 'Et maintenant ?' : 'Un autre défi'), { suite: function () { n = [0, 0, 0]; if (fin) comparer(); else couvrir(k + 1, ''); } }); X.dit(mot, 'joie');
    }
    function somme(m) { var l = []; L.SORTES.forEach(function (t, i) { for (var j = 0; j < m[i]; j++) l.push(frac(L.FRACTION[t][0], L.FRACTION[t][1])); }); return l.join(' + ') + ' = 1'; }

    /* ---------- comparer ---------- */
    function comparer() {
      if (petit) { cote([P('b22', 0, 0, 0, 0, 'bleu'), P('b12', 5, 0, 0, 1, 'jaune'), P('b12', 6.3, 0, 0, 1, 'jaune')]); return A.demander(X, 'Tu as une bleue. Ton copain a deux jaunes. Qui a le plus de plots ?', [['Moi', 'Ta pièce est plus grande, mais il en a deux ! Compte ses plots.'], ['Mon copain', 'Il a plus de pièces, mais elles sont plus petites. Compte tes plots.'], ['Pareil', '']], fini); }
      if (niv === 1) { cote([P('b12', 1, 0, 0, 1, 'jaune'), P('b11', 5, 0, 0, 0, 'vert')]); return A.demander(X, 'Un quart, ou un huitième : lequel est le plus grand ?', [['Un huitième', 'Huit est plus grand que quatre. Mais couper en huit, c’est faire des parts plus petites !'], ['Un quart', '']], dequoi); }
      couverte([1, 1, 1]); A.demander(X, 'Il manquait un huitième. Si on y met un seizième, que manque-t-il encore ?', [['Plus rien', 'Un seizième, c’est la moitié du trou. L’autre moitié est encore vide.'], ['Un huitième', 'Le trou était d’un huitième, et on vient d’en boucher une partie.'], ['Un seizième', '']], tiers);
    }
    function dequoi() { cote([P('b22', 0, 0, 0, 0, 'rouge'), P('b11', 0, 0, 3, 0, 'jaune'), P('b11', 0, 1, 3, 0, 'jaune'), P('b24', 4, 0, 0, 0, 'rouge'), P('b11', 4, 0, 3, 0, 'jaune'), P('b11', 4, 1, 3, 0, 'jaune')]); A.demander(X, 'La moitié d’une petite brique, ou le quart d’une grande : où y a-t-il le plus de jaune ?', [['La moitié', 'Une moitié, oui, mais d’une petite brique ! Compte les plots jaunes.'], ['Le quart', 'La brique est plus grande, mais on n’en prend qu’un quart. Compte les plots jaunes.'], ['Pareil', '']], fini); }
    // un nouvel entier : 6 plots, pour avoir à la fois des moitiés et des tiers
    function tiers() { X.S.bruit('juste'); entier(); A.marche(X, [{ t: 'Chaque fois, on bouche la moitié du trou. On s’approche de la brique entière, sans jamais la finir !', h: 'joie', f: function () { couverte([1, 1, 1]); } }, { t: 'Et des tiers ? Huit plots ne se partagent pas en trois. Je prends donc une brique de six plots.', f: function () { six(); } }], function () { six(true, false); A.demander(X, 'Sur cette brique de six, je pose une moitié, puis un tiers. Combien de plots couverts en tout ?', [['2', 'Un et un font deux, mais deux quoi ? Compte les plots : la moitié de six, puis le tiers de six.'], ['5', ''], ['6', 'La moitié de six, et le tiers de six : il reste un petit trou.']], function () { six(true, true); fini(); }); }, 'Je devine !'); }
    function fini() { X.S.bruit('juste'); v.humeur && v.humeur('joie', 3); A.versTable(X, ['Pareil ! Deux petites pièces valent une grande. À toi, avec de vraies briques !', 'Pareil ! Un quart, c’est toujours un quart de quelque chose. On essaie avec de vraies briques ?', 'Cinq sur six ! Une moitié et un tiers ne s’ajoutent pas tels quels : on les change en morceaux de la même taille, ici les plots.'][niv], d, ['Pourquoi ce mot, fraction ?', mot]); }
    // l'histoire du mot
    function mot() { X.etat.phase = 'mot'; A.choix(X, 'Une fracture, un vase fragile, une fraction. Quelle idée se cache dans ces trois mots ?', [{ t: 'Casser', v: 1 }, { t: 'Compter', v: 0 }], function (r) { X.etat.phase = 'mot-vu'; X.S.bruit(r ? 'juste' : 'non'); X.outils(X.gros('table', 'À moi, pour de vrai !') + X.gros('refaire', 'Encore une fois', 1), { table: function () { A.table(X, d); }, refaire: X.refaire }); X.dit((r ? 'Oui, casser ! ' : 'C’est casser ! ') + 'Ils viennent d’un même mot latin. Une fraction, c’est un morceau d’une chose que l’on a coupée.', 'joie'); }); }
  };
  E.part.court = 'couvre une brique avec des moitiés, des quarts et des huitièmes, puis annonce combien de plots resteront vides avant de poser les pièces.';
})(typeof window === 'undefined' ? global : window);
