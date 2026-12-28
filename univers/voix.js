/* La voix des deux pages (l'univers, le temps) : chaque écran se dit, un bouton le redit, un autre coupe le son.
 * Gardé dans « univers-muet ». VOIX.dire(texte, à faire après), VOIX.taire(), VOIX.suite(texte) : ce que redira le bouton, sans le dire tout de suite. */
window.VOIX = (function () {
  'use strict';
  var CLE = 'univers-muet', S = window.speechSynthesis, muet = false, dernier = '', tour = 0, minuteur = 0, $ = function (i) { return document.getElementById(i); };
  try { muet = localStorage.getItem(CLE) === '1'; } catch (e) { /* sans mémoire */ }
  function taire() { tour++; try { S.cancel(); } catch (e) { /* sans voix */ } }
  // fin (facultatif) : appelée quand la phrase est finie ; sans voix, après le temps de la lire
  function dire(t, fin) {
    dernier = t; taire(); clearTimeout(minuteur); var n = ++tour; function apres() { if (n === tour && fin) { var f = fin; fin = null; f(); } }
    if (fin) minuteur = setTimeout(apres, 1200 + String(t).length * (muet ? 45 : 95)); if (muet || document.hidden || !t) return;
    try { var u = new SpeechSynthesisUtterance(t), v = S.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.lang = 'fr-FR'; u.rate = 0.95; if (v[0]) u.voice = v[0]; if (fin) u.onend = function () { setTimeout(apres, 250); }; S.speak(u); } catch (e) { /* sans voix : on lit */ }
  }
  function couper(oui) { muet = oui; if (oui) taire(); try { localStorage.setItem(CLE, oui ? '1' : '0'); } catch (e) { /* sans mémoire */ } etat(); }
  function etat() { $('son').setAttribute('aria-pressed', String(muet)); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }
  $('voix').innerHTML = '<button type="button" id="dis" class="rond" aria-label="Réécouter"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 5h16v11h-8l-5 4v-4H4zM8.5 10.5h.01M12 10.5h.01M15.5 10.5h.01"/></svg></button><button type="button" id="son" class="rond"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9.5h3.5L12 5.5v13l-4.5-4H4z"/><path class="ondes" d="M15.5 9a4 4 0 0 1 0 6M18 6.5a7.6 7.6 0 0 1 0 11"/><path class="croix" d="M16 9.5l5 5M21 9.5l-5 5"/></svg></button>';
  $('dis').onclick = function () { if (muet) couper(false); dire(dernier); }; $('son').onclick = function () { couper(!muet); }; etat();
  addEventListener('pagehide', taire); document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  return { dire: dire, taire: taire, suite: function (t) { dernier = t; } };
})();
