/* Espace des parents : ce que les enfants se demandent, les idées des parents, le texte à copier soi-même, et la dictée à permettre ou non. */
(function () {
  'use strict';
  var C = window.Carnet, J = window.Joueurs, $ = function (i) { return document.getElementById(i); }, tout = false; if (!C || !J || !J.possible) return;
  function creer(t, x, c) { var e = document.createElement(t); if (x) e.textContent = x; if (c) e.className = c; return e; }
  function nomJeu(j) { return window.LiensJeux && LiensJeux.noms[j] || j; }
  function montrer() {
    var z = $('qListe'), l = []; z.textContent = ''; J.liste().forEach(function (j) { C.liste(j.id).forEach(function (q) { l.push({ q: q, n: j.nom }); }); }); l.sort(function (a, b) { return b.q.le - a.q.le; });
    $('qTexte').textContent = l.length ? 'Ce que les enfants se demandent. Une réponse se cherche ensemble, puis l’enfant la note dans son carnet.' : 'Le bouton « ? », à l’entrée des jeux, ouvre le carnet de questions de l’enfant. Ses questions viendront ici.'.replace(/« /, '«\u00a0').replace(/ »/, '\u00a0»');
    (tout ? l : l.slice(0, 6)).forEach(function (x) { var d = creer('div', '', 'notion'), q = x.q; d.appendChild(creer('b', q.t || 'Une question dessinée')); if (q.d.length) { var s = creer('div'); s.style.cssText = 'width:180px;margin:6px 0;background:#fff;border-radius:12px'; s.innerHTML = C.svg(q.d); d.appendChild(s); } d.appendChild(creer('div', x.n + (q.j ? ', ' + nomJeu(q.j) : '') + (q.tr ? '. Trouvé' + (q.ou ? ' ' + C.OU[q.ou] : '') + (q.r ? ' : ' + q.r : '') : ''), 'note')); z.appendChild(d); });
    if (!tout && l.length > 6) { var b = creer('button', 'Voir les ' + l.length + ' questions'); b.type = 'button'; b.onclick = function () { tout = true; montrer(); }; z.appendChild(b); }
    if (window.Citations) { var ph = $('qPhrases').lastElementChild, np = 0; ph.textContent = ''; J.liste().forEach(function (j) { var d = creer('div'); if (!Citations.montrer(d, j.id)) return; np++; ph.appendChild(creer('h4', j.nom)); ph.appendChild(d); }); $('qPhrases').hidden = !np; }
    var u = $('qIdees'), i = C.idees(); u.textContent = ''; i.forEach(function (x, k) { var li = creer('li'), b = creer('button', 'Enlever'); b.type = 'button'; li.appendChild(creer('span', x.t)); b.onclick = function () { C.oterIdee(k); $('qIdee').value = x.t; montrer(); }; li.appendChild(b); u.appendChild(li); });
    $('qCopier').disabled = $('qPartager').disabled = !l.length && !i.length;
    $('dEtat').textContent = C.dictee() ? 'La dictée est permise dans le carnet : selon le navigateur, la voix de l’enfant peut être envoyée à son fabricant pour être écrite.' : 'La dictée est fermée. Si vous la permettez, un micro apparaît dans le carnet, quand le navigateur sait le faire ; la voix de l’enfant peut alors être envoyée au fabricant du navigateur pour être écrite.'; $('dBouton').textContent = C.dictee() ? 'Fermer la dictée' : 'Permettre la dictée';
  }
  function message(t) { $('qCopier').textContent = t; setTimeout(function () { $('qCopier').textContent = 'Copier le tout'; }, 2500); }
  $('qNoter').onclick = function () { if (C.idee($('qIdee').value)) $('qIdee').value = ''; montrer(); };
  $('qCopier').onclick = function () { var t = C.texte(nomJeu); function vieux() { var a = creer('textarea'); a.value = t; document.body.appendChild(a); a.select(); var ok = false; try { ok = document.execCommand('copy'); } catch (e) { /* refusé */ } a.remove(); message(ok ? 'Copié !' : 'Copie refusée'); } if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(t).then(function () { message('Copié !'); }, vieux); else vieux(); };
  $('qPartager').hidden = !navigator.share; $('qPartager').onclick = function () { navigator.share({ text: C.texte(nomJeu) }).catch(function () { /* annulé */ }); };
  $('dBouton').onclick = function () { C.dictee(!C.dictee()); montrer(); }; new MutationObserver(function () { if (!$('espace').hidden) montrer(); }).observe($('espace'), { attributes: true, attributeFilter: ['hidden'] }); montrer();
})();
