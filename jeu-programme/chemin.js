/* Le chemin du cahier : les lignes d'une partie se suivent en serpentin, une route passe de l'une à l'autre. La route est dorée là où l'enfant est passé.
 * Rien n'est fermé : chaque médaillon s'ouvre. Chemin.poser(zone) range tout, et recommence quand la largeur change. */
(function () {
  'use strict';
  var zone = null, C = 0;
  function colonnes(l) { return l < 520 ? 3 : l < 700 ? 4 : l < 960 ? 5 : 6; }
  // le milieu du médaillon n° i, dans une toile où une case fait 100 sur 100 ; une case sur deux est un peu plus bas (chemin.css, « .bas1 »)
  function place(i) { var r = Math.floor(i / C), c = i % C; return { r: r, c: r % 2 ? C - 1 - c : c }; }
  function point(q) { return [q.c * 100 + 50, q.r * 100 + 27 + (q.c % 2 ? 9 : 0)]; }
  function route(b) {
    var d = { fait: '', reste: '' };
    b.forEach(function (e, i) { if (!i) return; var A = place(i - 1), a = point(A), z = point(place(i)), m = (a[0] + z[0]) / 2; d[b[i - 1].classList.contains('faite') && (e.classList.contains('faite') || e.classList.contains('ici')) ? 'fait' : 'reste'] += 'M' + a + (a[0] === z[0] ? 'L' + z : 'C' + m + ' ' + a[1] + ' ' + m + ' ' + z[1] + ' ' + z); });
    var R = Math.ceil(b.length / C); return '<svg class="route" viewBox="0 0 ' + C * 100 + ' ' + R * 100 + '" preserveAspectRatio="none" aria-hidden="true"><path class="socle" d="' + d.fait + d.reste + '"/><path class="reste" d="' + d.reste + '"/><path class="fait" d="' + d.fait + '"/></svg>';
  }
  function ranger() {
    zone.style.setProperty('--col', C); [].forEach.call(zone.querySelectorAll('.lignes'), function (l) {
      var b = [].slice.call(l.querySelectorAll('.ligne')), v = l.querySelector('.route'); if (v) v.remove(); l.style.setProperty('--rangs', Math.ceil(b.length / C));
      b.forEach(function (e, i) { var q = place(i); e.style.gridRow = q.r + 1; e.style.gridColumn = q.c + 1; e.classList.toggle('bas1', q.c % 2 === 1); }); l.insertAdjacentHTML('afterbegin', route(b));
    });
  }
  // en unités du cahier (--u) : sur une tablette tout est plus grand, donc moins de colonnes
  function largeur() { return (zone.clientWidth || document.documentElement.clientWidth - 24) / (parseFloat(getComputedStyle(zone).fontSize) / 17 || 1); }
  window.addEventListener('resize', function () { if (!zone || !zone.clientWidth) return; var c = colonnes(largeur()); if (c !== C) { C = c; ranger(); } });
  window.Chemin = { poser: function (z) { zone = z; C = colonnes(largeur()); ranger(); }, colonnes: function () { return C; } };
})();
