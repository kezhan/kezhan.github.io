/* « La maison à moitié » : la symétrie que l'on construit. Le jeu pose la moitié gauche d'une façade couchée sur la table ; l'enfant pose l'autre, brique par brique, en comptant depuis la ligne du milieu. Puis, en vrai, un miroir posé sur la ligne montre toute la maison.
 * À 5 ans : la même chose de chaque côté. À 8 ans : la moitié suffit pour tout savoir. À 11 ans : combien de murs différents, et combien quand le miroir commande ?
 * Les lois : lois-miroir.js. X.etat sert aux robots. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, P = A.P, L = monde.LoisMiroir, RANG = ['du haut', 'du milieu', 'du bas'], NUM = ['première', 'deuxième', 'troisième'];
  E.miroir = function (X) {
    var v = X.vue, niv = X.niv, m = L.MOITIES[niv], n = m[0].length, i = 0, rate = 0, debout = monde.innerHeight > monde.innerWidth, ordre = [], cadre = [P('b11', -2 * n, 0, 0, 0, 'gris'), P('b11', 2 * n, 5, 2, 0, 'gris')];
    // du milieu vers le dehors, et du bas vers le haut, comme on construit une maison
    for (var r = m.length - 1; r >= 0; r--) for (var k = 0; k < n; k++) ordre.push([r, k]);
    function voir(l) { v.ombrePiece(null); v.poser(l, cadre); v.cote(0, 1.02); v.serrer(debout ? 1.18 : 1); }
    function gauche() { return L.moitie(m, -1).concat(L.ligne(m)); }
    function droite(j) { return ordre.slice(0, j).map(function (o) { var p = L.place(o[0], o[1], 1); p.c = m[o[0]][o[1]]; return p; }); }
    function toute() { voir(gauche().concat(droite(ordre.length))); }

    /* ---------- la vraie table ---------- */
    var d = { cle: 'miroir', nom: 'La maison à moitié', lots: [['b22', 'jaune', 6], ['b22', 'orange', 4], ['b22', 'bleu', 2], ['b22', 'rouge', 2]], scene: toute,
      quoi: 'Construire la moitié d’une façade, la compléter avec un miroir, puis construire l’autre moitié et comparer.', sans: 'Peins une demi-maison sur une feuille pliée. Replie, appuie, ouvre !', garde: 'Un grand tient le miroir, il peut casser. Un écran éteint va aussi.',
      prends: 'Prends des briques par deux : deux jaunes, deux rouges, deux bleues… Une plaque les empêche de glisser. Et demande un petit miroir à un grand.',
      pas: [{ t: 'Couche la moitié d’une maison sur la table : une demi-porte, un demi-toit, une fenêtre.', f: function () { voir(gauche()); } }, { t: 'Devine d’abord : que va montrer le miroir ? Puis un grand le pose debout, contre le bord de ta demi-maison.', f: toute }, { t: 'Enlève le miroir. Construis l’autre moitié, sans regarder le reflet.', f: function () { voir(gauche().concat(droite(n + 1))); } }, { t: 'Remets le miroir à la même place. Ta moitié et le reflet sont-ils pareils ?', f: toute }],
      question: 'Ta moitié et celle du miroir étaient…', choix: [['Pareilles', 1, 'Tu as compté depuis le milieu, et tout est tombé juste !'], ['Presque pareilles', 2, 'Une brique a changé de côté ? C’est l’erreur la plus fréquente : on recopie au lieu de retourner.'], ['Pas pareilles', 3, 'Recommence avec un seul rang. Pars toujours de la ligne du milieu.']],
      suites: [['Et dans la vraie vie ?', dehors], ['Un autre essai', X.accueil]] };
    if (X.memo) { return A.reprendre(X, d); }

    /* ---------- deviner ---------- */
    voir(gauche()); A.demander(X, 'Voici la moitié d’une maison, couchée sur la table. La porte rouge touche la ligne grise. De l’autre côté, où va l’autre moitié de la porte ?', [['Tout au bout', 'La maison aurait deux portes, très loin l’une de l’autre ! Regarde la ligne grise.'], ['Contre la ligne', ''], ['En haut', 'Une porte sous le toit ? Elle reste sur le même rang, en bas.']], function () { X.etat.i = 0; demander('Oui ! Les deux moitiés se touchent. À toi de finir la maison. '); });

    /* ---------- construire l'autre moitié ---------- */
    function demander(avant) {
      var o = ordre[i], p = L.place(o[0], o[1], 1); X.etat.phase = 'pose'; X.etat.i = i; X.etat.bon = m[o[0]][o[1]]; voir(gauche().concat(droite(i))); p.c = 'noir'; v.ombrePiece(p, true);
      var couleurs = []; m.forEach(function (l) { l.forEach(function (c) { if (couleurs.indexOf(c) < 0) couleurs.push(c); }); }); couleurs.sort();
      var act = {}; X.outils('<div class="reponses couleurs">' + couleurs.map(function (c) { act['k-' + c] = function () { choisir(c); }; return '<button type="button" class="gros clair" data-a="k-' + c + '" aria-label="' + c + '">' + X.D.piece('b22', c) + '</button>'; }).join('') + '</div>', act); X.dit(avant + (i ? 'Et ici, quelle couleur ?' : 'Quelle couleur, ici ?'), i ? 'content' : 'cherche');
    }
    function choisir(c) {
      var o = ordre[i], bon = m[o[0]][o[1]]; if (c !== bon) { rate++; if (rate === 1) X.resultat(false); X.S.bruit('non'); X.dit(X.etat.aide === i ? 'À gauche, la ' + NUM[o[1]] + ' brique du rang ' + RANG[o[0]] + ' est ' + accord(bon) + '. Ici aussi !' : 'Pars de la ligne grise : c’est la ' + NUM[o[1]] + ' brique du rang ' + RANG[o[0]] + '. Et à gauche, laquelle est la ' + NUM[o[1]] + ' ?', 'oups'); X.etat.aide = i; return; }
      i++; X.S.bruit('pose'); if (i < ordre.length) return demander(''); if (!rate) X.resultat(true); X.etat.phase = 'finie'; toute(); X.S.bruit('juste'); X.outils(X.gros('suite', 'Et maintenant ?'), { suite: combien }); X.dit('Une maison entière ! Chaque brique a sa jumelle, à la même distance de la ligne.', 'joie');
    }
    function accord(c) { return { vert: 'verte', bleu: 'bleue' }[c] || c; }

    /* ---------- la moitié suffit ---------- */
    function combien() {
      var t = n * m.length; if (niv === 0) return A.demander(X, 'Il y a six briques à gauche de la ligne. Combien à droite ?', [['4', 'Chaque brique a sa jumelle. Montre-les du doigt, deux par deux.'], ['6', ''], ['12', 'Douze, c’est la maison entière, les deux moitiés ensemble.']], fini);
      if (niv === 1) return A.demander(X, 'La maison a ' + 2 * t + ' briques. Un ami veut la même. Combien de briques dois-tu lui décrire, au moins ?', [[String(2 * t), 'Ça marche, mais c’est long ! La droite est le miroir de la gauche : il peut la deviner.'], [String(t), ''], ['1', 'Avec une seule brique, il ne saurait pas où mettre la porte.']], fini);
      v.ombrePiece(null); v.poser([0, 1, 2, 3].map(function (j) { return P('b22', j * 2 + (j > 1 ? 1 : 0) - 4, 2, 0, 0, j === 0 || j === 3 ? 'bleu' : 'jaune'); }), cadre); v.cote(0, 1.02);
      A.demander(X, 'Un rang de quatre briques, chacune jaune ou bleue. Combien de rangs différents peut-on faire ?', [['8', 'Quatre fois deux ? À chaque brique, le nombre double : 2, puis 4, puis 8, puis…'], ['16', ''], ['4', 'Il y en a davantage. Avec une brique : 2 rangs. Avec deux : 4. Avec trois : 8. Et avec quatre ?']], function () { A.demander(X, 'Seize ! Et si la droite doit être le miroir de la gauche, combien en reste-t-il ?', [['8', 'Tu as pris la moitié de seize. Mais compte plutôt les briques que tu choisis encore : deux seulement.'], ['4', ''], ['2', 'Il reste deux briques à choisir, chacune jaune ou bleue.']], fini); });
    }
    function fini() { X.S.bruit('juste'); if (niv === 2) toute(); A.versTable(X, ['Six de chaque côté ! À toi : construis une demi-maison, et un vrai miroir fera l’autre moitié.', 'La moitié suffit, le miroir fait le reste. On essaie avec un vrai miroir ?', 'Quatre ! Le miroir décide de la moitié des briques. Savoir qu’une chose est pareille des deux côtés, c’est avoir bien moins à chercher.'][niv], d, ['Un mot à l’envers', envers]); }

    function ambulance() { v.ombrePiece(null); v.poser([P('b22', 0, 0, 0, 0, 'noir'), P('b22', 5, 0, 0, 0, 'noir'), P('b24', 0, 0, 3, 0, 'blanc'), P('b23', 4, 0, 3, 0, 'blanc'), P('p24', 0, 0, 6, 0, 'rouge'), P('p12', 4, 0, 6, 1, 'rouge'), P('b24', 0, 0, 7, 0, 'blanc'), P('b12', 4, 0, 7, 1, 'ciel'), P('b11', 1, 0, 10, 0, 'bleu'), P('b11', 1, 1, 10, 0, 'bleu')]); v.cote(0.5, 0.32); v.serrer(debout ? 0.85 : 0.9); }
    /* ---------- la vraie vie : le mot retourné, puis ce qui a un milieu ---------- */
    function envers() {
      X.etat.phase = 'envers'; X.etat.bon = 1; ambulance(); A.choix(X, 'Sur l’avant de beaucoup d’ambulances, le mot AMBULANCE est écrit à l’envers. Pourquoi ?', [{ t: 'Le peintre s’est trompé', v: 0 }, { t: 'Pour un miroir', v: 1 }], function (r) { X.etat.phase = 'envers-vu'; X.S.bruit(r ? 'juste' : 'non'); var o = document.querySelector('#outils'); X.outils('<p class="envers" translate="no"><span>AMBULANCE</span></p>' + X.gros('retourne', 'Je regarde dans le rétroviseur') + X.gros('table', 'À moi, pour de vrai !', 1), { retourne: function (b) { var x = (o || document).querySelector('.envers'); x.classList.toggle('droit'); b.textContent = X.insec(x.classList.contains('droit') ? 'Je regarde en vrai' : 'Je regarde dans le rétroviseur'); }, table: function () { A.table(X, d); } }); X.dit((r ? 'Oui ! ' : 'Non, c’est fait exprès ! ') + 'La voiture de devant la voit dans son rétroviseur. Le miroir retourne le mot, et le conducteur le lit à l’endroit.', 'joie'); });
    }
    function dehors() {
      toute(); X.etat.phase = 'dehors'; X.etat.bon = 2; A.choix(X, 'Un papillon, un visage, une main. Lequel n’a pas deux moitiés presque pareilles ?', [{ t: 'Le papillon', v: 0 }, { t: 'Le visage', v: 1 }, { t: 'La main', v: 2 }], function (r) { X.etat.phase = 'dehors-vu'; X.S.bruit(r === 2 ? 'juste' : 'non'); X.outils(X.gros('accueil', 'Un autre essai') + X.gros('refaire', 'Refaire la maison', 1), { accueil: X.accueil, refaire: X.refaire }); X.dit((r === 2 ? 'Bien vu, la main ! ' : 'C’est la main ! ') + 'D’un côté le pouce, de l’autre le petit doigt. Mais pose tes deux mains l’une contre l’autre : chacune est le miroir de l’autre.', 'joie'); });
    }
  };
  E.miroir.court = 'construis la moitié d’une maison à plat, devine l’autre moitié, puis pose un miroir sur la ligne du milieu pour vérifier.';
})(typeof window === 'undefined' ? global : window);
