// Pour les autres jeux du site : poser un paquet de cartes dans l'album d'un enfant (un album par âge, gardé dans le
// navigateur, lu par commun.js). Le jeu charge ce fichier ; s'il manque (jeu ouvert seul, hors du site), il marche sans.
//   <script src="../cartes/paquet.js"></script>
//   var adresse = Paquet.donner('4');              // '4' ou '7' : l'adresse de l'album où l'ouvrir, '' si rien n'est gardé
//   Paquet.donner('7', 'avent-2026-12-22');        // avec une raison : une seule fois pour elle (une porte du calendrier)
(function () {
  'use strict';
  var ici = document.currentScript ? document.currentScript.src.replace(/paquet\.js.*$/, '') : '../cartes/';
  window.Paquet = {
    donner: function (age, raison) {
      age = String(age) === '4' ? '4' : '7';
      try {
        var cle = 'cartes-album-' + age, a = JSON.parse(localStorage.getItem(cle) || '{}');
        if (raison) { a.recus = a.recus || {}; if (a.recus[raison]) return ''; a.recus[raison] = 1; }
        a.paquets = (a.paquets || 0) + 1;
        localStorage.setItem(cle, JSON.stringify(a));
        return ici + 'index.html?age=' + age;
      } catch (e) { return ''; }   // navigation privée stricte : pas d'album, pas de paquet annoncé
    }
  };
})();
