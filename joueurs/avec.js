/* Avec qui se joue chaque jeu : seul, un parent pas loin, ensemble. Tout vient des fiches (avec-liste.js, fait par outils-jeux/pertinence.js) ; ici, seulement l'âge et le signe.
 *   AVEC.pour('jeu-route', 5) → 'ensemble' ; AVEC.etiquette('jeu-route', 5) → le signe et son mot, ou null si le jeu n'a pas de fiche. */
(function () {
  'use strict';
  var L = window.AVEC_LISTE || {}, RANG = ['seul', 'cote', 'ensemble'], MOTS = { seul: 'Seul', cote: 'Un parent pas loin', ensemble: 'Ensemble' };
  function ages(d) { return Object.keys(L[d] || {}).map(Number).sort(function (a, b) { return a - b; }); }
  // l'âge regardé le plus proche, en dessous ; plus jeune que tous : un cran plus prudent
  function pour(d, age) {
    var l = ages(d), x; if (!l.length) return ''; if (age < l[0]) return RANG[Math.min(2, RANG.indexOf(L[d][l[0]]) + 1)];
    l.forEach(function (a) { if (a <= age) x = a; }); return L[d][x];
  }
  // un enfant ; un enfant et un grand un peu plus loin ; un enfant et un grand qui se tiennent la main
  function bonhomme(x, sol, h, plein) { var r = h * 0.21, haut = sol - h; return '<circle cx="' + x + '" cy="' + (haut + r) + '" r="' + r.toFixed(1) + '"' + (plein ? ' fill="currentColor"' : ' fill="none" stroke="currentColor" stroke-width="1.8"') + '/><path d="M' + (x - h * 0.24).toFixed(1) + ' ' + sol + 'v-' + (h * 0.26).toFixed(1) + 'a' + (h * 0.24).toFixed(1) + ' ' + (h * 0.24).toFixed(1) + ' 0 0 1 ' + (h * 0.48).toFixed(1) + ' 0v' + (h * 0.26).toFixed(1) + 'z"' + (plein ? ' fill="currentColor"' : ' fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round"') + '/>'; }
  function signe(n) {
    var d = n === 'seul' ? bonhomme(16, 21, 15, true) : n === 'cote' ? bonhomme(7, 21, 13, true) + bonhomme(25, 21, 18, false) + '<path d="M13 19.500h5" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-dasharray="0.100 3.400"/>' : bonhomme(9, 21, 13, true) + bonhomme(22, 21, 18, true) + '<path d="M11 16.500q3 3 7-1" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round"/>';
    return '<svg viewBox="0 0 32 24" width="32" height="24" aria-hidden="true">' + d + '</svg>';
  }
  function etiquette(d, age) { var n = pour(d, age), e; if (!n) return null; e = document.createElement('span'); e.className = 'avec ' + n; e.innerHTML = signe(n); e.appendChild(document.createTextNode(MOTS[n])); return e; }
  window.AVEC = { pour: pour, ages: ages, signe: signe, etiquette: etiquette, MOTS: MOTS };
})();
