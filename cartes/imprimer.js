// Les planches à imprimer, pour jouer avec de vraies cartes : neuf cartes de 63 x 88 mm (le format des cartes à jouer)
// par feuille A4. La page n'est pas dans le menu des enfants : c'est l'outil du parent (imprimer.html).
(function () {
  'use strict';
  var A = Album, zone = A.un('.planches'), sorte = 'perso';
  // La carte mémo des règles, avec les mots de la carte « Règles du jeu » du fil d'origine (Guide : Duel du savoir).
  var ETAPES = [['Défi Savoir', 'Réponds à une question ou un calcul pour piocher un Pouvoir ou un Outil !'],
    ['Équipe et Active', 'Pose un Outil ou joue un Pouvoir !'],
    ['Attaque', 'Enlève les PV du Personnage adverse pour gagner !']];
  var regles = '<article class="carte regles"><div class="face"><header><b class="nom">Règles du jeu</b><small class="surnom">2 joueurs</small></header><ol class="etapes">' +
    ETAPES.map(function (e) { return '<li><b>' + A.echappe(e[0]) + '</b>' + A.echappe(e[1]) + '</li>'; }).join('') + '</ol><footer><span>Duel du savoir</span></footer></div></article>';
  function montrer() {
    var cartes = (sorte === 'perso' ? A.persos : A.atouts).map(function (c) { return A.carte(c); }), planches = [];
    if (sorte !== 'perso') cartes.push(regles);
    for (var k = 0; k < cartes.length; k += 9) planches.push('<section class="planche">' + cartes.slice(k, k + 9).join('') + '</section>');
    zone.innerHTML = planches.join('');
    A.tous('img', zone).forEach(function (i) { i.loading = 'eager'; });   // l'impression n'attend pas les images hors de l'écran
    A.tous('.sortes button').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.sorte === sorte)); });
    A.un('.compte').textContent = planches.length + ' feuilles A4, à 100 %';
  }
  A.tous('.sortes button').forEach(function (b) { b.addEventListener('click', function () { sorte = b.dataset.sorte; montrer(); }); });
  A.un('.lancer').addEventListener('click', function () { window.print(); });
  A.barre('imprimer.html');
  montrer();
})();
