/* « La planche que l'on lève » : quand est-ce que ça glisse ? On devine laquelle part la première, une brique seule ou trois briques empilées ; on lève la planche livre par livre ; on recommence avec un tissu. Puis l'enfant mesure sa planche à lui : ce nombre-là, aucun jeu ne le connaît.
 * À 5 ans : lisse ou qui accroche. À 8 ans : le sable sur la glace. À 11 ans : un nombre pour comparer deux planches.
 * Les lois : lois-pente.js ; la planche et les livres : vue.js. X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, P = A.P, L = monde.LoisPente;
  E.pente = function (X) {
    var v = X.vue, niv = X.niv, n = 1, sol = 'lisse', debout = monde.innerHeight > monde.innerWidth, cadre = [P('b11', -8, -2, 0, 0, 'gris'), P('b11', 8, 2, 18, 0, 'gris')];
    function voir(k, s) { n = k; sol = s; X.etat.n = n; X.etat.sol = s; v.poser([], cadre); v.pente(n, s); v.cote(0.2, 0.44); v.serrer(debout ? 1.05 : 1.1); }

    /* ---------- la vraie table ---------- */
    var d = { cle: 'pente', nom: 'La planche que l’on lève', lots: [['b24', 'rouge', 4]], scene: function () { voir(5, 'lisse'); },
      quoi: 'Lever une planche avec des livres et noter quand une brique glisse, puis trois briques empilées, puis sur un tissu.', sans: 'Une petite boîte, vide puis remplie de pièces, en haut d’un grand livre.',
      prends: niv === 2 ? 'Prends une planche ou un grand livre lisse, des livres pour la lever, quatre briques et une règle.' : 'Prends une planche ou un grand livre lisse, d’autres livres pour la lever, et quatre briques.',
      pas: [{ t: 'Pose une brique seule en haut de la planche. À côté, trois briques empilées.', f: function () { voir(1, 'lisse'); } }, { t: 'Glisse un livre dessous, puis un autre, tout doucement. Qui part, et avec combien de livres ?', f: function () { voir(5, 'lisse'); } }, niv === 2 ? { t: 'Juste quand ça glisse, mesure la hauteur du haut de la planche, puis la longueur au sol. Recommence trois fois.' } : { t: 'Recommence trois fois. Est-ce toujours le même nombre de livres ?' }, { t: 'Couvre la planche d’un torchon. Devine d’abord le nombre de livres, puis essaie !', f: function () { voir(8, 'tissu'); } }],
      question: 'Sur ta planche, qui est partie la première ?', choix: [['Ensemble, ou presque', 1, 'Comme prévu ! Le poids tire plus fort, et il retient plus fort aussi.'], ['La brique seule', 2, 'Ça arrive ! Une poussière, un petit choc… Échange leurs places, et refais trois fois : est-ce toujours elle ?'], ['Les trois briques', 3, 'Ça arrive ! Peut-être qu’elles ont penché, ou que la planche est plus lisse de ce côté. Échange leurs places, et refais.']],
      suites: [['Et un tas de sucre ?', tas], ['Un autre essai', X.accueil]] };
    if (niv === 2) d.mesure = mesurer;
    if (X.memo) { return A.reprendre(X, d); }

    /* ---------- lever la planche ---------- */
    voir(1, 'lisse'); X.etat.phase = 'devine'; X.etat.bon = 2;
    A.choix(X, 'Une brique seule, et trois briques empilées, bien plus lourdes. Je lève la planche. Qui glisse la première ?', [{ t: 'La brique seule', v: 0 }, { t: 'Les trois', v: 1 }, { t: 'Ensemble', v: 2 }], function (r) { X.resultat(r === 2); lever('On va voir ! Ajoute des livres, un par un.', function () {
      X.dit((r === 2 ? 'Bien vu, ensemble ! ' : 'Ensemble ! ') + ['La grosse pile appuie plus fort. Alors elle s’accroche plus fort aussi.', 'La pile est trois fois plus lourde : elle est tirée plus fort, mais elle s’accroche plus fort aussi.', 'Trois fois plus lourde : tirée trois fois plus fort, et retenue trois fois plus fort. Cela s’annule !'][niv], r === 2 ? 'joie' : 'oups'); X.outils(X.gros('suite', 'Et avec un tissu ?'), { suite: tissu }); }); });
    function lever(texte, apres) {
      X.etat.phase = 'leve'; X.outils('<p class="somme">' + X.insec(n + (n > 1 ? ' livres' : ' livre')) + '</p>' + X.gros('livre', 'Un livre de plus'), { livre: function () {
        if (X.etat.occupe) return; X.etat.occupe = true; X.S.bruit('pose'); n++; X.etat.n = n; var part = L.glisse(n, 1, sol); v.lever(n, function () { if (!part) { X.etat.occupe = false; return; } X.S.bruit('roule'); v.devaler(function () { X.etat.occupe = false; X.etat.phase = 'parti'; X.S.bruit('juste'); apres(); }); });
        var s = document.querySelector('#outils .somme'); if (s) s.textContent = X.insec(n + ' livres'); if (part) document.querySelector('#outils [data-a=livre]').disabled = true; else if (n === L.livres(sol) - 2) X.dit('Rien ne bouge… Elles s’accrochent encore. Un livre de plus ?', 'cherche');
      } }); X.dit(texte, 'cherche');
    }
    function tissu() {
      var avant = L.livres('lisse'); voir(L.DEPART.tissu, 'tissu'); X.etat.phase = 'devine2'; X.etat.bon = 1;
      A.choix(X, 'Elles sont parties avec ' + avant + ' livres. Je pose un tissu sur la planche. Combien de livres faut-il, maintenant ?', [{ t: 'Moins', v: 0 }, { t: 'Plus', v: 1 }, { t: 'Pareil', v: 2 }], function (r) { X.resultat(r === 1); lever('Avec ' + n + ' livres, rien ne bouge. Continue !', function () { X.dit((r === 1 ? 'Oui, plus ! ' : 'Il en fallait plus ! ') + 'Il a fallu ' + n + ' livres. Le tissu a des petites bosses, et la brique s’y accroche.', r === 1 ? 'joie' : 'oups'); X.outils(X.gros('suite', 'Et dans la vraie vie ?'), { suite: vie }); }); });
    }

    /* ---------- la vraie vie, puis un nombre ---------- */
    function vie() {
      if (niv === 0) return A.demander(X, 'Sur un toboggan, tu veux aller vite. Tu choisis quoi ?', [['Un pantalon lisse', ''], ['Des genoux nus', 'La peau s’accroche au toboggan. Aïe, ça freine, et ça chauffe !']], fini);
      A.demander(X, 'L’hiver, on jette parfois du sable sur une route gelée. À quoi sert-il ?', [['À faire fondre la glace', 'Ça, c’est le travail du sel. Le sable, lui, ne fond rien du tout.'], ['À accrocher les pneus', ''], ['À la rendre plus jolie', 'Pense à la planche : qu’a fait le tissu ?']], niv === 1 ? fini : nombre);
    }
    function nombre() { voir(5, 'lisse'); A.demander(X, 'Pour comparer deux planches, on divise la hauteur par la longueur au sol. 30 cm sur 100 cm : 0,3. Et 20 cm sur 50 cm ?', [['0,2', 'La hauteur est plus petite, mais le sol est bien plus court. Combien de fois 20 dans 50, ou 20 divisé par 50 ?'], ['0,4', ''], ['2,5', 'Tu as divisé 50 par 20. La hauteur d’abord : 20 divisé par 50.']], fini); }
    function fini() { X.S.bruit('juste'); A.versTable(X, ['Lisse, ça glisse ! Avec un tissu, ça s’accroche. Et chez toi, combien de livres faut-il ?', 'Le sable fait comme le tissu : il accroche. Et ta planche, combien de livres ? Personne ne le sait encore !', '0,4 : cette planche-là est plus raide. Mesure la tienne au moment où ça glisse. Ce nombre, aucun livre ne peut te le dire !'][niv], d, ['Et un tas de sucre ?', tas]); }

    /* ---------- à 11 ans : la mesure sur la vraie table ---------- */
    function mesurer(finir) {
      var m = { h: 20, b: 60 }; X.etat.phase = 'mesure'; dessiner(); X.dit('Juste quand la brique glisse : quelle hauteur en haut de la planche, et quelle longueur au sol ?', 'cherche');
      function bouton(k, s, mot) { return '<button type="button" class="rond" data-a="' + (s < 0 ? 'm' : 'p') + k + '" aria-label="' + mot + '">' + X.ic(s < 0 ? 'moins' : 'plus') + '</button>'; }
      function rangee(k, nom) { return '<div class="rangee"><small>' + nom + '</small><b>' + m[k] + '</b>' + bouton(k, -1, nom + ' : moins') + bouton(k, 1, nom + ' : plus') + '</div>'; }
      function dessiner() { var act = {}; ['h', 'b'].forEach(function (k) { [-1, 1].forEach(function (s) { act[(s < 0 ? 'm' : 'p') + k] = function () { m[k] = Math.max(k === 'h' ? 1 : 10, Math.min(k === 'h' ? 100 : 150, m[k] + s * (k === 'h' ? 1 : 5))); dessiner(); }; }); }); act.bon = resultat; X.etat.nombre = L.nombre(m.h, m.b); X.outils('<div class="rangees mesures">' + rangee('h', 'hauteur, cm') + rangee('b', 'au sol, cm') + '</div><p class="somme">' + X.insec(m.h + ' ÷ ' + m.b + ' = ' + String(X.etat.nombre).replace('.', ',')) + '</p>' + X.gros('bon', 'C’est mesuré'), act); }
      function resultat() { var t = String(L.nombre(m.h, m.b)).replace('.', ','); X.etat.phase = 'compare'; A.choix(X, 'Ta planche : ' + t + '. Et avec trois briques empilées, quel nombre trouves-tu ?', [{ t: 'Presque le même', v: 1 }, { t: 'Un autre', v: 2 }, { t: 'Pas essayé', v: 3 }], function (c) { finir(c, ['', 'Le poids s’est annulé, comme prévu. ' + t + ', c’est le nombre de ta planche avec ces briques.', 'Une poussière, un choc, une règle mal posée ? Refais trois fois chaque mesure, et garde celle du milieu.', 'Essaie ! Si le nombre reste le même, c’est que le poids s’annule vraiment.'][c]); }); }
    }

    /* ---------- le tas : la pente que le sucre choisit tout seul ---------- */
    function tas() {
      v.poser([], cadre); v.tas(); v.cote(0.3, 0.2); X.etat.phase = 'tas'; X.etat.bon = 1; A.choix(X, 'Je verse du sucre, tout doucement, toujours au même endroit. Le tas grandit. Et sa pente ?', [{ t: 'De plus en plus raide', v: 0 }, { t: 'Toujours la même', v: 1 }], function (r) { X.etat.phase = 'tas-vu'; X.S.bruit(r ? 'juste' : 'non'); v.verser(); X.outils(X.gros('table', 'Avec mes briques, d’abord') + X.gros('accueil', 'Un autre essai', 1), { table: function () { A.table(X, d); }, accueil: X.accueil }); X.dit((r ? 'Oui, la même ! ' : 'Toujours la même ! ') + 'Dès que c’est trop raide, les grains glissent, comme tes briques. Le sable et la neige font pareil. Essaie avec du sucre, dans une assiette !', 'joie'); });
    }
  };
  E.pente.court = 'lève une planche avec des livres jusqu’à ce qu’une brique glisse, puis recommence avec trois briques empilées, et avec un tissu.';
})(typeof window === 'undefined' ? global : window);
