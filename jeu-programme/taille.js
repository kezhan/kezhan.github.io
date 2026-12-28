/* Sur une tablette, la question remplit la page sans jamais défiler : on part de la grande taille (--u, tablette.css) ; tant que ça dépasse, on baisse par petits pas la hauteur des figures (--f), puis tout le reste (--k).
 * Dans une même question on ne fait que baisser : rien ne bouge sous le doigt. Sur un téléphone, rien. */
(function () {
  'use strict';
  var R = document.documentElement, GRAND = window.matchMedia('(min-width: 700px) and (min-height: 650px)'), PAS = [[1, 1], [1, 0.93], [1, 0.86], [1, 0.8], [0.95, 0.8], [0.9, 0.78], [0.85, 0.75], [0.8, 0.72], [0.75, 0.68], [0.7, 0.64], [0.65, 0.6]], n = 0, zone = document.getElementById('jeu');
  function deborde() { return R.scrollHeight > R.clientHeight || R.scrollWidth > R.clientWidth; }
  function mettre() { ['--k', '--f'].forEach(function (x, i) { if (n) R.style.setProperty(x, PAS[n][i]); else R.style.removeProperty(x); }); }
  // une égalité se lit d'un trait : si elle tient sur une ligne en étant un peu moins grosse (pas sous les deux tiers), on la serre ; sinon elle passe à la ligne comme avant
  function uneLigne() {
    zone.querySelectorAll('.t-nombre .vue > .grand').forEach(function (e) {
      if (e.style.whiteSpace) return; var place = e.parentNode.clientWidth, r; e.style.whiteSpace = 'nowrap'; r = place / Math.max(e.scrollWidth, e.offsetWidth);
      if (r < 0.66) e.style.whiteSpace = 'normal'; else if (r < 1) e.style.fontSize = Math.floor(parseFloat(getComputedStyle(e).fontSize) * r * 0.98) + 'px';
    });
  }
  function serrer() { if (!GRAND.matches || zone.hidden) return; uneLigne(); while (n < PAS.length - 1 && deborde()) { n++; mettre(); } }
  function neuve() { n = 0; mettre(); serrer(); }
  new MutationObserver(function () { if (zone.hidden && n) neuve(); else serrer(); }).observe(zone, { childList: true, subtree: true, attributes: true, attributeFilter: ['class', 'hidden'] });
  window.addEventListener('resize', function () { zone.querySelectorAll('.vue > .grand').forEach(function (e) { e.style.whiteSpace = e.style.fontSize = ''; }); neuve(); });
  window.Taille = { neuve: neuve, pas: function () { return PAS[n][0]; } };
})();
