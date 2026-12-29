/* Où l'enfant était avant de jouer. Tous les jeux reviennent ici, dans le sommaire (« ← Jeux ») : celui qui était parti de
 * l'île y retourne aussitôt, au lieu du jeu qu'il vient de quitter ; celui qui était parti du sommaire retrouve sa tuile.
 * La note est gardée le temps de l'onglet (sessionStorage « jeux-venu-de »), écrite par l'île (ile.js, liste.js) et par les sommaires.
 * Elle ne sert que si l'on arrive vraiment de ce jeu-là. À charger dans <head>, avant la page. */
(function () {
  'use strict';
  var CLE = 'jeux-venu-de';
  function noter(de, dossier, plus) {
    try { sessionStorage.setItem(CLE, JSON.stringify({de: de, dossier: dossier, liste: !!plus})); } catch (e) { /* sans mémoire : on reste au sommaire */ }
  }
  function venu() {
    var v = null, ref = document.referrer.split(/[?#]/)[0], site = location.href.split(/[?#]/)[0].replace(/jeux\/[^\/]*$/, '');
    try { v = JSON.parse(sessionStorage.getItem(CLE)); } catch (e) { /* note abîmée ou refusée */ }
    return v && typeof v.dossier === 'string' && /^[\w-]+$/.test(v.dossier) && ref.indexOf(site + v.dossier + '/') === 0 ? v : null;
  }
  window.RETOUR = {noter: noter, venu: venu};
  if (!/\/jeux\/[^\/]*$/.test(location.pathname)) return;
  var v = venu();
  if (v && v.de === 'academia') location.replace('../academia/?retour');      // parti à pied d'une île d'Académia, ou de sa carte (academia/js/passages.js)
  if (v && v.de === 'village') location.replace('../ile-des-jeux/village/');      // parti d'une porte du village (ile-des-jeux/village/village.js)
  if (v && v.de === 'ile') location.replace('../ile-des-jeux/' + (v.liste ? '#jeu-' + v.dossier : ''));
})();
