/* Le grand schéma, les données. FAMILLES : [nom, ce qu'on sait faire, l'idée, la définition exacte, x, y]. EXEMPLES : la famille la plus riche de chacun, et ce qui l'arrête là. */
(function () {
  'use strict';
  window.Structures = {
    familles: {
      monoide: ['Juste ajouter', '+', 'On sait assembler, mais pas toujours revenir en arrière. Comme des jetons qu’on empile, sans dette possible.', 'Une loi interne (a + b reste dans l’ensemble), associative, avec un élément neutre : c’est un monoïde.', 300, 48],
      groupe: ['Groupe', '+ −', 'On peut toujours défaire ce qu’on a fait. Chaque geste a son geste contraire.', 'Une seule loi interne, associative, avec un élément neutre, et chaque élément a un opposé. Si l’ordre ne compte pas, le groupe est commutatif.', 300, 172],
      anneau: ['Anneau', '+ − ×', 'Deux opérations vivent ensemble : on ajoute, on enlève et on multiplie. Mais diviser n’est pas toujours possible.', 'Pour +, un groupe commutatif. Pour ×, une loi interne associative, avec un 1. Et × se distribue sur + : a × (b + c) = a × b + a × c.', 150, 300],
      corps: ['Corps', '+ − × ÷', 'Les quatre opérations marchent toujours, sauf diviser par zéro. C’est là qu’on calcule à l’aise.', 'Un anneau commutatif, où 1 est différent de 0, et où tout élément sauf 0 a un inverse.', 150, 428],
      espace: ['Espace vectoriel', 'flèches et nombres', 'Deux sortes d’objets : des flèches, qu’on ajoute entre elles, et des nombres, qui les étirent. Les nombres viennent d’un corps.', 'Un groupe commutatif de vecteurs, et un corps de nombres (les scalaires) qui agit dessus : k·(u + v) = k·u + k·v, (k + l)·u = k·u + l·u, (k × l)·u = k·(l·u), 1·u = u. Étirer est une loi externe : un nombre et une flèche donnent une flèche.', 450, 428]
    },
    fleches: [['monoide', 'groupe', 'on ajoute −'], ['groupe', 'anneau', 'on ajoute ×'], ['anneau', 'corps', 'on ajoute ÷'], ['groupe', 'espace', 'donne les flèches'], ['corps', 'espace', 'donne les nombres']],
    // d'où vient chaque mot : [l'explication, la source]. Pour « anneau », la raison n'est pas établie : on le dit.
    mots: {
      groupe: ['Vers 1830, Évariste Galois rassemble des échanges qui vont ensemble : quand on en fait deux à la suite, on obtient encore un échange du même groupe. Commutatif veut dire « qu’on peut échanger » ; on dit aussi abélien, en l’honneur de Niels Abel.', 'https://en.wikipedia.org/wiki/History_of_group_theory'],
      anneau: ['David Hilbert écrit Zahlring, « anneau de nombres », en 1897. On ne sait pas pourquoi avec certitude. Certains pensent au sens d’association, un cercle qui réunit des nombres. D’autres pensent aux puissances d’un nombre, qui finissent par revenir s’écrire avec les précédentes. L’horloge à 12 heures aide à s’en souvenir, mais le mot ne vient pas d’elle.', 'https://en.wikipedia.org/wiki/Ring_(mathematics)'],
      corps: ['Richard Dedekind choisit Körper, « corps », en 1871. On l’explique souvent par l’idée d’un tout complet : les quatre opérations n’en font jamais sortir. En anglais, on dit field, « champ ».', 'https://ncatlab.org/nlab/show/field'],
      espace: ['Vecteur vient du latin vehere, « transporter » : une flèche transporte un point vers un autre. Espace, parce que ces flèches ont d’abord été celles de l’espace où l’on vit. Giuseppe Peano donne les règles générales en 1888, sous le nom de « systèmes linéaires ».', 'https://mathshistory.st-andrews.ac.uk/HistTopics/Abstract_linear_spaces/']
    },
    // le même u, étiré avec les nombres de K : [identifiant, bouton, ce qu'on atteint, l'explication]
    corpsK: [
      ['R', 'K = ℝ, tous les nombres de la droite', 'Une ligne pleine', 'On étire autant qu’on veut, dans les deux sens. Une flèche donne toute sa ligne ; pour remplir le plan, il en faut deux. Le plan est un ℝ-espace vectoriel de dimension 2.'],
      ['Q', 'K = ℚ, les fractions', 'Une ligne pleine de trous', 'On atteint 1/2 de u, 3/4 de u, et autant de points qu’on veut, aussi serrés qu’on veut. Mais jamais √2 fois u : √2 n’est pas une fraction. Ici, on n’en montre que quelques-uns.'],
      ['C', 'K = ℂ, les nombres complexes', 'Tout le plan', 'Un nombre complexe étire et tourne à la fois : i × u, c’est u après un quart de tour. Une seule flèche suffit donc à atteindre tout le plan. Le même plan est de dimension 2 sur ℝ, et de dimension 1 sur ℂ.'],
      ['F5', 'K = l’horloge à 5 heures', 'Cinq points seulement', 'Ici K = {0, 1, 2, 3, 4}, et le plan n’a que 25 points. Avec u = (1, 2), on trouve (0, 0), (1, 2), (2, 4), (3, 1) et (4, 3) : arrivé au bout, on revient de l’autre côté. Des codes qui corrigent les erreurs utilisent des espaces comme celui-ci.']
    ],
    exemples: [
      ['naturels', 'Compter : 0, 1, 2, 3…', 'monoide', '3 + 5 = 8 reste dedans. Mais pour défaire + 5, il faudrait −5, et il n’y est pas.'],
      ['cube', 'Tourner un Rubik’s Cube', 'groupe', 'Tout mouvement se défait en tournant dans l’autre sens. Mais l’ordre compte : ce groupe n’est pas commutatif, il ne peut donc devenir ni un anneau, ni un espace vectoriel.'],
      ['relatifs', 'Les entiers : −2, −1, 0, 1…', 'anneau', '5 et 3 s’ajoutent, s’enlèvent, se multiplient. Mais 5 ÷ 3 n’est pas un entier.'],
      ['horloge12', 'L’horloge à 12 heures', 'anneau', '10 h + 4 h = 2 h : ça tourne ! Mais 3 × 4 = 12, donc 0 : on ne peut pas diviser par 3.'],
      ['matrices', 'Les tableaux 2 × 2', 'anneau', 'Ils s’ajoutent et se multiplient, mais A × B n’est pas toujours B × A, et certains n’ont pas d’inverse. Cet anneau n’est pas commutatif.'],
      ['fractions', 'Les fractions', 'corps', 'L’inverse de 2/3 est 3/2 : on peut toujours diviser, sauf par zéro.'],
      ['horloge5', 'Une horloge à 5 heures', 'corps', '2 × 3 = 6, donc 1 : diviser par 2, c’est multiplier par 3. Comme 5 est un nombre premier, tous ont un inverse, sauf 0.'],
      ['fleches', 'Les flèches du plan', 'espace', 'On ajoute deux flèches, on étire une flèche avec un nombre. Mais on ne multiplie pas simplement deux flèches entre elles.'],
      ['courbes', 'Les courbes', 'espace', 'Additionner deux courbes, multiplier une hauteur par 2 : une courbe se comporte comme une flèche. Les courbes savent aussi se multiplier entre elles : elles forment en plus un anneau.']
    ]
  };
  // tout ce qu'il faut savoir avant une case, dans l'ordre où on l'apprend
  window.cheminVers = function (id, cases) { var vus = {}, r = []; (function va(i) { if (vus[i]) return; vus[i] = 1; cases[i].avant.forEach(va); r.push(i); })(id); var rang = {}; window.Notions.niveaux.forEach(function (n, k) { rang[n[0]] = k; }); return r.map(function (i, k) { return [rang[cases[i].niv], k, i]; }).sort(function (a, b) { return a[0] - b[0] || a[1] - b[1]; }).map(function (x) { return x[2]; }); };
})();
