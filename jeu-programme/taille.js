/* Sur une tablette, la question remplit la page sans jamais défiler : on part de la grande taille (--u, tablette.css) ; une question courte grandit encore ; tant que ça dépasse, on baisse par petits pas la hauteur des figures (--f), puis tout le reste (--k).
 * Dans une même question on ne fait que baisser : rien ne bouge sous le doigt. Sur un téléphone, rien ne change de taille ; seul le dessin de la ligne (.embleme) s'en va s'il n'a pas la place, et les casiers, les marches et le signe « reprendre » se font plus bas. */
(function () {
  'use strict';
  var R = document.documentElement, GRAND = window.matchMedia('(min-width: 700px) and (min-height: 650px)'), PAS = [[1.75, 1], [1.6, 1], [1.45, 1], [1.3, 1], [1.15, 1], [1, 1], [1, 0.93], [1, 0.86], [1, 0.8], [0.95, 0.8], [0.9, 0.78], [0.85, 0.75], [0.8, 0.72], [0.75, 0.68], [0.7, 0.64], [0.65, 0.6]], UN = 5, n = UN, zone = document.getElementById('jeu'), scene = document.getElementById('scene');
  function deborde() { return R.scrollHeight > R.clientHeight || R.scrollWidth > R.clientWidth; }
  function mettre() { ['--k', '--f'].forEach(function (x, i) { if (n !== UN) R.style.setProperty(x, PAS[n][i]); else R.style.removeProperty(x); }); }
  // une question courte grandit pour remplir la page, tant que rien ne passe à la ligne ni ne touche les bords, et qu'il reste la place de l'explication
  function rangees() { return [].map.call(scene.querySelectorAll('.choix, .reserve, .places, .motsatoucher, .acolorier, .collees, .accords, .crayons, .grand, .caisse, .etiquettes' + (R.clientWidth > R.clientHeight ? ', .glisse, .phraselue' : '')), function (z) { var h = {}; if (z.matches('.grand, .glisse, .phraselue')) return Math.round(z.offsetHeight / parseFloat(getComputedStyle(z).lineHeight)); [].forEach.call(z.children, function (e) { h[e.offsetTop + e.offsetHeight / 2 | 0] = 1; }); return Object.keys(h).length; }); }
  function pleine() {
    var S = scene.getBoundingClientRect(), h = 1e9, b = -1e9, g = 1e9, d = -1e9;
    [].forEach.call(scene.querySelectorAll('.vue > *, .reponse > *'), function (e) { var r = e.getBoundingClientRect(); if (!r.width || !r.height) return; h = Math.min(h, r.top); b = Math.max(b, r.bottom); [].forEach.call(e.children, function (x) { var y = x.getBoundingClientRect(); if (y.width) { g = Math.min(g, y.left); d = Math.max(d, y.right); } }); });
    return b - h > S.height - Math.max(70, S.height * 0.16) || g < S.left + 8 || d > S.right - 8;
  }
  function serres() { return [].some.call(scene.querySelectorAll('.choix button, .relier button'), function (b) { return b.scrollWidth > b.clientWidth + 1; }); }      // un mot plus large que son bouton
  function grandir() {
    if (scene.matches('.bilan, .petit-pas')) return; var r0 = rangees().join(), haut = scene.querySelector('.touches, .main') ? 3 : 0;
    for (n = haut; n < UN; n++) { mettre(); if (!deborde() && !pleine() && !serres() && rangees().join() === r0) return; } mettre();
  }
  // une égalité se lit d'un trait : si elle tient sur une ligne en étant un peu moins grosse (pas sous la moitié), on la serre ; sinon elle passe à la ligne comme avant
  function uneLigne() {
    zone.querySelectorAll('.t-nombre .vue > .grand').forEach(function (e) {
      if (e.style.whiteSpace) return; var S = getComputedStyle(e.parentNode), place = e.parentNode.clientWidth - parseFloat(S.paddingLeft) - parseFloat(S.paddingRight), g = document.createRange(), r; e.style.whiteSpace = 'nowrap'; g.selectNodeContents(e); r = place / g.getBoundingClientRect().width;      // la place entre les marges de la feuille
      if (r < 0.56) e.style.whiteSpace = 'normal'; else if (r < 1) e.style.fontSize = Math.floor(parseFloat(getComputedStyle(e).fontSize) * r * 0.98) + 'px';
    });
  }
  // un mot plus large que son bouton (« hélicoptère ») : toutes les étiquettes baissent ensemble, pour que la taille ne souffle pas la réponse
  function motsEntiers() {
    scene.querySelectorAll('.choix').forEach(function (z) {
      if (z.dataset.serre) return; var B = [].slice.call(z.querySelectorAll('button')), k = 1;
      B.forEach(function (b) { var g = document.createRange(), l; g.selectNodeContents(b); l = g.getBoundingClientRect().width; if (b.textContent.trim() && l > b.clientWidth - 4) k = Math.min(k, (b.clientWidth - 14) / l); });
      if (k < 1) { z.dataset.serre = 1; B.forEach(function (b) { var e = b.querySelector('.mot') || b; e.style.fontSize = Math.floor(parseFloat(getComputedStyle(e).fontSize) * k * 10) / 10 + 'px'; }); }
    });
  }
  // relier : un mot qui ne se coupe pas (« arrière-grand-père ») reste dans sa carte ; sur un téléphone sa colonne s'élargit d'abord, puis toutes ses cartes baissent ensemble
  function cartesEntieres() {
    scene.querySelectorAll('.relier').forEach(function (z) {
      if (z.dataset.serre) return; z.dataset.serre = 1; var C = [].map.call(z.querySelectorAll(':scope > div'), function (c) { return [].slice.call(c.querySelectorAll('button:not(.img), .leg')); });
      function part(T) { return T.reduce(function (k, e) { var S = getComputedStyle(e), g = document.createRange(), l = e.lastElementChild; g.selectNodeContents(e); if (l && l.matches('.attache')) g.setEndBefore(l); return Math.min(k, (e.clientWidth - parseFloat(S.paddingLeft) - parseFloat(S.paddingRight) + 2) / g.getBoundingClientRect().width); }, 1); }
      if (part(C[1]) < 0.995) z.dataset.large = 1; C.forEach(function (T) { var k = part(T); if (k < 0.995) T.forEach(function (e) { e.style.fontSize = Math.max(12.5, Math.floor(parseFloat(getComputedStyle(e).fontSize) * k * 10) / 10) + 'px'; }); });
    });
  }
  function embleme() { var e = scene.querySelector('.embleme'); if (e && !GRAND.matches && deborde()) e.remove(); }
  function basse() { if (!GRAND.matches && !scene.classList.contains('compacte') && R.scrollHeight > R.clientHeight + 2 && scene.querySelector('.boites, .suivi, .signe, .relier')) scene.classList.add('compacte'); }      // sur un téléphone, une page trop pleine abaisse les casiers et les marches (parlants.css)
  function serrer() { if (zone.hidden) return; embleme(); cartesEntieres(); basse(); if (!GRAND.matches) return; uneLigne(); while (n < PAS.length - 1 && deborde()) { n++; mettre(); } motsEntiers(); }
  function neuve() { n = UN; mettre(); if (GRAND.matches && !zone.hidden) { grandir(); } serrer(); }
  new MutationObserver(function () { if (zone.hidden && n !== UN) neuve(); else serrer(); }).observe(zone, { childList: true, subtree: true, attributes: true, attributeFilter: ['class', 'hidden'] });
  window.addEventListener('resize', function () { zone.querySelectorAll('.vue > .grand').forEach(function (e) { e.style.whiteSpace = e.style.fontSize = ''; }); zone.querySelectorAll('.choix[data-serre]').forEach(function (z) { delete z.dataset.serre; z.querySelectorAll('button, .mot').forEach(function (b) { b.style.fontSize = ''; }); }); zone.querySelectorAll('.relier[data-serre]').forEach(function (z) { delete z.dataset.serre; delete z.dataset.large; z.querySelectorAll('button, .leg').forEach(function (b) { b.style.fontSize = ''; }); }); scene.classList.remove('compacte'); neuve(); });
  window.Taille = { neuve: neuve, pas: function () { return PAS[n][0]; } };
})();
