/* The plan of the island, playable: touch a place, see its buildings, open a game. The same places and the same road as the drawing the author
 * accepted (creation/idees/ile-plan.svg). The village is the only place built in 3D so far: its card has a door to it. */
(function () {
  'use strict';
  var $ = function (i) { return document.getElementById(i); }, P = window.PLAN, J = window.Joueurs, TITRES = {}, ouvert = null;
  function el(n, c, t) { var e = document.createElement(n); if (c) e.className = c; if (t != null) e.textContent = t; return e; }
  ((window.ILE_DES_JEUX || {}).jeux || []).forEach(function (j) { TITRES[j.dossier] = j.titre; });
  function dire(t) { $('dit').textContent = t; if (window.Son) Son.dire(t); }
  function lien(a, dossier) { var u = '../../' + dossier + '/'; a.href = J && J.adresse ? J.adresse(u) : u; a.addEventListener('click', function () { if (window.RETOUR) RETOUR.noter('plan', dossier); try { sessionStorage.setItem('plan-lieu', ouvert || ''); } catch (e) { /* sans mémoire */ } }); }

  function ouvrir(id, muet) {
    var l = P.lieux.filter(function (x) { return x.id === id; })[0], n = P.lieux.indexOf(l) + 1; if (!l) return fermer(true);
    ouvert = id; document.body.dataset.lieu = id; document.body.style.setProperty('--lieu', l.c);
    $('nom').textContent = ''; $('nom').append(el('i', 'num', String(n)), el('span', null, l.nom)); $('quoi').textContent = l.dit;
    $('entrer').hidden = !l.entrer; if (l.entrer) $('entrer').href = J && J.adresse ? J.adresse(l.entrer) : l.entrer;
    var M = $('maisons'); M.textContent = '';
    l.maisons.forEach(function (m, k) {
      var h = el('h3', null, m[0]), g = el('div', 'jeux'); if (l.ordre) h.prepend(el('i', 'rang', String(k + 1)));
      m[1].forEach(function (j) { var d = 'jeu-' + j, a = el('a', 'jeu'), im = new Image(); im.src = '../../' + P.image(j); im.alt = ''; im.loading = 'lazy'; im.width = 160; im.height = 90; a.append(im, el('span', null, TITRES[d] || d)); lien(a, d); g.append(a); });
      M.append(h, g);
    });
    [].forEach.call(document.querySelectorAll('[data-id]'), function (b) { b.setAttribute('aria-pressed', String(b.dataset.id === id)); });
    $('fiche').hidden = false; $('lieux').hidden = true; $('fiche').scrollTop = 0; $('cote').scrollTop = 0;
    try { history.replaceState(null, '', '#' + id); } catch (e) { /* adresse figée */ }
    if (!muet) dire(l.nom + '. ' + l.dit + (l.entrer ? ' Tu peux entrer dans le village, ou choisir un jeu.' : ' Choisis un jeu.'));
    else $('dit').textContent = l.nom + '. ' + l.dit;
  }
  function fermer(muet) {
    ouvert = null; delete document.body.dataset.lieu; $('fiche').hidden = true; $('lieux').hidden = false;
    [].forEach.call(document.querySelectorAll('[data-id]'), function (b) { b.setAttribute('aria-pressed', 'false'); });
    try { history.replaceState(null, '', location.pathname + location.search); } catch (e) { /* adresse figée */ }
    if (muet !== true) dire('Voici l’île. Une seule route va du port à la montagne. Où veux-tu aller ?');
  }

  P.lieux.forEach(function (l, k) {
    var b = el('button', 'lieu' + (l.cote ? ' ' + l.cote : '')), c = el('button', 'bouton choix');
    b.type = c.type = 'button'; b.dataset.id = c.dataset.id = l.id; b.style.left = (l.x - P.vue[0]) / P.vue[2] * 100 + '%'; b.style.top = (l.y - P.vue[1]) / P.vue[3] * 100 + '%'; b.style.setProperty('--c', l.c); c.style.setProperty('--c', l.c);
    b.append(el('i', 'num', String(k + 1)), el('span', null, l.nom)); c.append(el('i', 'num', String(k + 1)), el('span', null, l.nom));
    b.onclick = c.onclick = function () { if (window.Son) Son.bruit('pas'); if (ouvert === l.id) fermer(); else ouvrir(l.id); };
    $('points').append(b); $('lieux').append(c);
  });
  $('fermer').onclick = function () { fermer(); };
  $('redire').onclick = function () { if (window.Son) Son.dire($('dit').textContent); };
  $('son').onclick = function () { if (!window.Son) return; Son.muet = !Son.muet; $('son').setAttribute('aria-pressed', String(Son.muet)); if (Son.muet) Son.taire(); else Son.dire($('dit').textContent); };
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && ouvert) fermer(); });

  var d = (location.hash || '').slice(1); try { d = d || sessionStorage.getItem('plan-lieu') || ''; sessionStorage.removeItem('plan-lieu'); } catch (e) { /* sans mémoire */ }
  if (d) ouvrir(d, true);
  window.pret = true;
})();
