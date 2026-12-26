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
