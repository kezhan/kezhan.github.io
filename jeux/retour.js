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
  try {      // parti du grand zoom (jeu-zoom), d'un lieu ou d'une étape : on y revient au même endroit ; lui-même rend ensuite à la ville
    var dz = document.referrer.split(/[?#]/)[0], lz = location.href.split(/[?#]/)[0].replace(/jeux\/[^\/]*$/, '');
    if (sessionStorage.getItem('zoom-retour') && dz.indexOf(lz) === 0 && /^(jeu-(?!zoom\/|ville\/)|cartes\/|joueurs\/)/.test(dz.slice(lz.length))) { location.replace('../jeu-zoom/'); return; }
    sessionStorage.removeItem('zoom-retour');
  } catch (e) { /* mémoire refusée */ }
  try {      // parti d'une maison de la ville ouverte (jeu-ville) : on y retourne, même si le jeu nous a menés ici autrement que par son lien
    var d = document.referrer.split(/[?#]/)[0], la = location.href.split(/[?#]/)[0].replace(/jeux\/[^\/]*$/, '');
    if (sessionStorage.getItem('ville-retour') && d.indexOf(la) === 0 && /^(jeu-(?!ville\/)|(academia|calendriers-avent|cartes|ile-aux-mots|joueurs|partitions)\/)/.test(d.slice(la.length))) { location.replace('../jeu-ville/'); return; }
    sessionStorage.removeItem('ville-retour'); sessionStorage.removeItem('ville-la');      // venu exprès au sommaire : on a quitté la ville
  } catch (e) { /* mémoire refusée */ }
  var v = venu();
  if (v && v.de === 'academia') location.replace('../academia/?retour');      // parti à pied d'une île d'Académia, ou de sa carte (academia/js/passages.js)
  if (v && v.de === 'village') location.replace('../ile-des-jeux/village/');      // parti d'une porte du village (ile-des-jeux/village/village.js)
  if (v && v.de === 'plan') location.replace('../ile-des-jeux/plan/');      // parti d'un lieu du plan de l'île (ile-des-jeux/plan/plan.js), qui rouvre sa fiche
  if (v && v.de === 'ile') location.replace('../ile-des-jeux/' + (v.liste ? '#jeu-' + v.dossier : ''));
})();
