/* « Un pont sans colle » : sept pierres taillées en coin sur un cintre de bois. On devine ce qui se passe quand on ôte le bois, le personnage passe dessus, on ôte les blocs des côtés ; puis deux livres en tente, la plus petite voûte, à l'écran et sur la vraie table.
 * Les lois : lois-voute.js ; les pierres et les livres : vue.js. X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, P = A.P, L = monde.LoisVoute;
  E.voute = function (X) {
    var v = X.vue, niv = X.niv, pose = 'couche', cales = false, parti = X.etat, debout = monde.innerHeight > monde.innerWidth;
    var pont = [P('b11', -4, 0, 0, 0, 'gris'), P('b11', 12, 6, 7, 0, 'gris')], large = [P('b11', -4, -1, 0, 0, 'gris'), P('b11', 12, 5, 10, 0, 'gris')];
    v.bord(null); parti.habitant = false; v.habitant().then(function (oui) { parti.habitant = oui; });
    function arc(bois) { v.voute(); v.cintre(bois); v.poser([], pont); v.cote(0.3, 0.26); v.serrer(debout ? 1.05 : 1.15); }
    function livres(p, c) { pose = p; cales = c; X.etat.pose = p; X.etat.cales = c; v.livres(L.ANGLES[p], c); v.poser([], large); v.cote(0.3, 0.3); v.serrer((debout ? 1 : 1.05) * (c ? 1 : 1.25)); }

    /* ---------- la vraie table ---------- */
    var d = { cle: 'voute', nom: 'Un pont sans colle', scene: function () { v.placer('dehors'); livres('couche', true); }, quoi: 'Faire tenir deux livres en tente, les coucher jusqu’à ce qu’ils glissent, puis retenir leurs pieds avec des piles de livres.', sans: 'Pas de livres pareils ? Deux boîtes de céréales vides, bien fermées, vont aussi.', garde: 'Un grand pose les livres lourds. Garde tes doigts loin du dessous quand tu lâches.',
      prends: 'Prends deux livres pareils, légers, avec une couverture dure. Et quelques livres lourds pour les cales.',
      pas: [{ t: 'Sur une table bien lisse, appuie les deux livres l’un contre l’autre, presque droits. Lâche doucement.', f: function () { livres('droit', false); } }, { t: 'Recommence en les couchant un peu plus à chaque fois. À quel moment glissent-ils ?', f: function () { livres('couche', false); } }, { t: 'Pose une pile de livres lourds contre chaque pied. Recouche tes deux livres, et lâche.', f: function () { livres('couche', true); } }],
      question: 'Avec les piles contre les pieds, que font les livres couchés ?', choix: [['Ils tiennent', 1, 'Comme le pont ! Les piles poussent en retour, et plus rien ne peut s’écarter.'], ['Ils glissent encore', 2, 'Tes piles ont reculé ? Il en faut de plus lourdes, ou une main de chaque côté.'], ['Ils tenaient déjà sans', 3, 'Ta table accroche bien ! Essaie sur une table plus lisse, ou couche-les encore plus.']],
      suites: [['Et dehors ?', dehors], ['Refaire le pont', X.refaire]] };
    if (X.memo) { return A.reprendre(X, d); }

    /* ---------- ôter le bois ---------- */
    arc(true); v.placer('dehors'); X.etat.phase = 'devine'; X.etat.bon = 0;
    A.choix(X, ['Un pont en pierres, sans colle. Dessous, du bois le porte. J’enlève le bois : que font les pierres ?', 'Sept pierres, et pas une goutte de colle. Le bois les a portées pendant la construction. Et si on l’enlève ?', 'Sept pierres taillées en coin, sans colle ni clou. On ôte le bois qui les portait. Que se passe-t-il ?'][niv], [{ t: 'Elles restent là', v: 1 }, { t: 'Elles tombent', v: 0 }], function (r) {
      occupe('ote'); X.resultat(!!r); X.S.bruit('roule'); v.cintre(false, function () { libre('tenu'); X.S.bruit(r ? 'juste' : 'non'); X.outils(X.gros('passe', 'Je passe dessus !'), { passe: passer }); X.dit((r ? 'Bien vu ! ' : 'Eh non, elles restent ! ') + ['Chaque pierre veut tomber. Mais elle est coincée entre ses voisines !', 'Chaque pierre est plus large en haut qu’en bas. Pour tomber, elle devrait écarter ses voisines.', 'Chaque pierre est un coin : son poids la serre contre ses voisines, au lieu de la faire tomber.'][niv], r ? 'joie' : 'oups'); });
    });
    function occupe(p) { X.etat.phase = p; X.etat.occupe = true; X.outils('', {}); } function libre(p) { X.etat.occupe = false; X.etat.phase = p; }
    function passer() { occupe('passe'); v.humeur('joie', 4); v.traverser(function () { v.geste('saute'); libre('passe-vu'); X.S.bruit('juste'); X.outils(X.gros('suite', 'Et sans les gros blocs ?'), { suite: blocs }); X.dit(niv ? 'Le pont te porte ! Ton poids passe de pierre en pierre, jusqu’aux gros blocs des deux côtés.' : 'Le pont te porte ! La pierre dorée, tout en haut, s’appelle la clé.', 'joie'); }); }

    /* ---------- ôter les blocs ---------- */
    function blocs() {
      v.placer('dehors', true); X.etat.phase = 'devine2'; X.etat.bon = 1; A.choix(X, 'De chaque côté, un gros bloc touche le pied du pont. On les écarte. Le pont tient-il encore ?', [{ t: 'Il tient', v: 0 }, { t: 'Il s’ouvre', v: 1 }], function (r) {
        occupe('ecroule'); X.resultat(!!r); X.S.bruit('roule'); v.humeur('surprise', 3); v.serrer(debout ? 0.85 : 0.95); v.ecrouler(function () { libre('tombe'); X.S.bruit(r ? 'juste' : 'non'); X.outils(X.gros('suite', 'J’essaie avec des livres'), { suite: tente }); X.dit((r ? 'Bien vu ! ' : 'Patatras ! ') + ['Un pont en arc pousse sur les côtés. Il faut le retenir !', 'L’arc pousse sans arrêt vers les côtés. Les blocs le retenaient.', 'Un arc pousse vers le bas, et aussi vers les côtés. Sans blocs, ses pieds s’écartent, et tout s’ouvre.'][niv], r ? 'joie' : 'oups'); });
      });
    }

    /* ---------- deux livres : chercher ce qui tient ---------- */
    function tente() { livres('couche', false); X.etat.phase = 'livres'; boutons(); X.dit('Deux livres appuyés, c’est la plus petite voûte. Fais tenir les livres couchés ! Que faut-il ajouter ?', 'cherche'); }
    function boutons() {
      function b(a, n, oui) { return '<button type="button" class="gros clair" data-a="' + a + '" aria-pressed="' + oui + '">' + n + '</button>'; } function change(p, c) { return function () { livres(p === null ? pose : p, c === null ? !cales : cales); boutons(); }; }
      X.etat.phase = 'livres'; X.outils('<div class="reponses toits">' + b('couche', 'Couchés', pose === 'couche') + b('droit', 'Presque droits', pose === 'droit') + b('cales', 'Des cales', cales) + '</div>' + X.gros('lache', 'Je lâche !'), { couche: change('couche'), droit: change('droit'), cales: change(null, null), lache: lacher });
    }
    function lacher() {
      var ok = L.tient(L.ANGLES[pose], cales), gagne = ok && pose === 'couche'; occupe('lache'); X.S.bruit(ok ? 'pose' : 'roule'); v.lacher(ok, function () {
        X.etat.occupe = false; X.S.bruit(gagne ? 'juste' : ok ? 'pose' : 'non'); if (gagne) { X.resultat(true); v.humeur('joie', 3); v.geste('danse'); X.etat.phase = 'gagne'; X.outils(X.gros('suite', niv ? 'Et qui pousse le plus ?' : 'Et en vrai ?'), { suite: niv ? pousse : fini }); X.dit('Ils tiennent ! Les cales retiennent les pieds, comme les gros blocs du pont.', 'joie'); return; }
        if (ok) { boutons(); X.dit(cales ? 'Ils tiennent. Mais presque droits, ils n’avaient pas besoin de cales. Et couchés ?' : 'Presque droits, ils tiennent : ils poussent très peu sur les côtés. Et couchés ?', 'content'); return; }
        X.etat.phase = 'glisse'; X.outils(X.gros('encore', 'Je les relève'), { encore: function () { livres(pose, cales); boutons(); } }); X.dit('Les pieds glissent, et la tente s’ouvre. Qu’est-ce qui pourrait les retenir ?', 'oups');
      });
    }
    function pousse() {
      if (niv === 1) A.demander(X, 'Plus on couche les livres, plus leurs pieds poussent sur les côtés…', [['Moins fort', 'Regarde ce qui glisse : les livres couchés, ou les livres presque droits ?'], ['Plus fort', '']], fini);
      else A.demander(X, 'Une tente aussi haute que la moitié de sa largeur : chaque pied pousse de côté comme un demi-livre. Et si la tente est deux fois moins haute ?', [['Comme un quart de livre', 'Plus c’est plat, plus ça pousse. Regarde les livres couchés : ce sont eux qui glissent.'], ['Comme un demi-livre', 'La hauteur compte. Presque droits, ils ne glissaient pas ; couchés, ils glissent.'], ['Comme un livre entier', '']], fini);
    }
    function fini() { livres('couche', true); v.humeur('joie', 3); A.versTable(X, ['Un arc pousse sur les côtés, et on le retient. Tu essaies avec de vrais livres ?', 'Plus un arc est plat, plus il pousse, et plus il faut le retenir. À toi, avec de vrais livres !', 'Deux fois moins haut, deux fois plus de poussée. Un pont très plat demande donc des côtés très solides. On vérifie avec de vrais livres ?'][niv], d); }

    // le monde réel : où sont les arcs ?
    function dehors() {
      arc(false); v.placer('dehors'); X.etat.phase = 'dehors'; A.choix(X, 'As-tu déjà vu un arc en pierres ou en briques, dehors ?', [{ t: 'Sous un pont', v: 0 }, { t: 'Sur une porte', v: 1 }, { t: 'Pas encore', v: 2 }], function (r) { X.etat.phase = 'dehors-vu'; X.outils(X.gros('accueil', 'Un autre essai') + X.gros('refaire', 'Refaire le pont', 1), { accueil: X.accueil, refaire: X.refaire }); X.dit(['La prochaine fois, regarde ses deux bouts. Qu’est-ce qui les empêche de s’écarter ?', 'Compte ses pierres, et cherche la clé, tout en haut. De chaque côté, c’est le mur qui retient.', 'Cherche au-dessus d’une vieille porte, sous un pont, ou dans une église. La clé est tout en haut.'][r], 'content'); });
    }
  };
  E.voute.court = 'appuie deux livres l’un contre l’autre, couche-les jusqu’à ce qu’ils glissent, puis retiens leurs pieds avec des piles de livres.';
})(typeof window === 'undefined' ? global : window);
