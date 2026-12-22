// Essai du mode « En rythme » : trois versions au choix, le temps que Kezhan les joue et en garde une
// (_tickets/en_cours/2026-12-22_piano-en-rythme-des-branches-cloud.md). B, le sapin que la session cloud a mis en ligne,
// est partitions.js et partitions.css, chargée sans choix ; Base et A : partitions_base.*, partitions_a.*.
// Le choix se garde dans le navigateur ; ?rythme=base|a|b le pose par l'adresse.
// Le choix fait, ce fichier et les versions écartées se retirent, et la page reprend son <script src="partitions.js">.
(function () {
  'use strict';
  var NOMS = [['base', 'Base'], ['a', 'A'], ['b', 'B']], CLE = 'partitions-rythme', choix = 'b';
  var v = (document.currentScript.src.match(/[?&]v=([\w.-]+)/) || [])[1] || 'dev';
  var demande = (location.search.match(/[?&]rythme=(base|a|b)(?:&|$)/) || [])[1];
  if (demande) choix = demande;
  try { if (demande) localStorage.setItem(CLE, choix); else choix = localStorage.getItem(CLE) || 'b'; } catch (e) { /* pas de mémoire : B, ou l'adresse */ }
  if (choix !== 'a' && choix !== 'base') choix = 'b';
  var fichier = 'partitions' + (choix === 'b' ? '' : '_' + choix);
  if (choix !== 'b') document.querySelector('link[href^="partitions.css"]').href = fichier + '.css?v=' + v;
  window.Versions = { jeu: function () { document.write('<script src="' + fichier + '.js?v=' + v + '"><\/script>'); } };

  document.addEventListener('DOMContentLoaded', function () {
    var lancer = document.querySelector('.lancer'), groupe = document.createElement('div');
    if (!lancer) return;
    document.head.appendChild(document.createElement('style')).textContent =
      '.versions{display:flex;flex:none;gap:4px;padding:4px;border-radius:14px;background:#fff}' +
      '.versions button{flex:1;min-height:40px;padding:0 6px;border:0;border-radius:10px;background:none;color:inherit;font:inherit;font-size:15px;font-weight:800;white-space:nowrap;cursor:pointer}' +
      '.versions button[aria-pressed="true"]{background:#1d2340;color:#fff}';
    groupe.className = 'versions'; groupe.setAttribute('role', 'group'); groupe.setAttribute('aria-label', 'Version de En rythme');
    NOMS.forEach(function (n) {
      var b = groupe.appendChild(document.createElement('button'));
      b.type = 'button'; b.textContent = '🥁 ' + n[1]; b.setAttribute('aria-pressed', String(n[0] === choix));
      b.addEventListener('click', function () {
        if (n[0] === choix) return;
        try { localStorage.setItem(CLE, n[0]); } catch (e) { /* sans mémoire, l'adresse porte le choix */ }
        location.replace(location.pathname + '?rythme=' + n[0] + location.hash);
      });
    });
    lancer.parentNode.insertBefore(groupe, lancer.nextSibling);
  });
})();
