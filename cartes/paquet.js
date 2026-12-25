// Les paquets de cartes : la pièce que les jeux du site chargent pour en poser un dans l'album de l'enfant qui joue.
//   <script src="../joueurs/joueurs.js"></script>  (dans <head> : qui joue, et ses points)
//   <script src="../cartes/paquet.js"></script>
//   var adresse = Paquet.donner('4');              // l'adresse de l'album où ouvrir le paquet, '' si rien n'est gardé
//   Paquet.donner('7', 'avent-2026-12-22');        // avec une raison : une seule fois pour elle (une porte du calendrier)
// S'il manque (jeu ouvert seul, hors du site), le jeu marche sans.
//
// Kezhan, 24/12/2026 : « c'est plutot qui je suis [...] on peut créer un personnage, et à chaque fois, on suit le progres
// de ce personnage ». Le paquet va donc au joueur (Joueurs.courant()), quel que soit l'âge que dit le jeu ; tant que
// personne n'est créé, à l'album de cet âge ('4' ou '7'), que le premier joueur de cet âge reprendra.
// Les joueurs, leurs points et leurs habits sont dans ../joueurs/joueurs.js, et nulle part ailleurs.
(function () {
  'use strict';
  var ici = document.currentScript ? document.currentScript.src.replace(/paquet\.js.*$/, '') : '../cartes/';
  function points(neuf, serie) { if (window.Joueurs && window.Joueurs.mission) window.Joueurs.mission(neuf, serie); }      // une mission est finie : des points pour le joueur, même si le paquet a déjà été donné
  // le paquet du jour revient chaque jour, celui des cubes à chaque ville recommencée : la mission, elle, n'est neuve qu'une fois
  function sansJour(r) { return String(r).replace(/-\d{4}-\d{1,2}-\d{1,2}$/, '').replace(/^(cubes-architecte-\d)-serie-\d+$/, '$1'); }
  function deja(recus, raison) { return Object.keys(recus).some(function (r) { return sansJour(r) === sansJour(raison); }); }
  window.Paquet = {
    donner: function (ans, raison) {
      var t = String(ans) === '4' ? '4' : '7';
      try {
        var j = window.Joueurs && window.Joueurs.courant ? (window.PaquetPour && window.Joueurs.un(window.PaquetPour()) || window.Joueurs.courant()) : null, cle = j ? window.Joueurs.album(j) : 'cartes-album-' + t, a = null;
        try { a = JSON.parse(localStorage.getItem(cle)); } catch (e) { /* album abîmé : on repart d'un album neuf */ }
        if (!a || typeof a !== 'object' || Array.isArray(a)) a = {};
        if (raison) { if (!a.recus || typeof a.recus !== 'object') a.recus = {}; points(!deja(a.recus, raison), t); if (a.recus[raison]) return ''; a.recus[raison] = 1; }
        a.paquets = (a.paquets > 0 ? Math.floor(a.paquets) : 0) + 1;
        localStorage.setItem(cle, JSON.stringify(a));
        return ici + 'index.html' + (j ? '' : '?age=' + t);
      } catch (e) { return ''; }   // navigation privée stricte : pas d'album, pas de paquet annoncé
    }
  };
})();
