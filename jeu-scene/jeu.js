/* La scène : l'accueil et ses trois salles, puis vingt et une activités (theatre.js, danse.js, cinema.js). Le cadre commun est dans plateau.js, les phrases dans textes.js, les voisins dans toile.js. */
(function () {
  'use strict';
  var K = window.Plateau, W = window.ToileScene, S = K.S, $ = K.$, el = K.el, place = 0; K.ETOILE = '../univers/#t:'; K.memoire();
  function conseil() { var n = K.niveau(), l = W.L.filter(function (m) { return !K.memo.faits[m.id]; }); if (n === null || n === undefined) n = 4; return l.filter(function (m) { return m.niv <= n; })[0] || l[0] || null; }
  K.accueil = function (de) {
    if (K.ecranIci() === 'accueil' && de === true) return; K.ecran('accueil', 'La scène', 'danse'); K.V.neuve(); K.adresse(''); var n = W.L.filter(function (m) { return K.memo.faits[m.id]; }).length, c = conseil(), A = $('#accueil'), t = !c ? 'Tu as tout joué, tout dansé, tout filmé ! On recommence ?' : n ? 'Te revoilà ! On joue, on danse, ou on filme ?' : 'Trois salles : on joue, on danse, on filme. Choisis !'; A.innerHTML = '';
    var h = el('div', 'bas'), p = el('p', '', n + ' / ' + W.L.length), mot = el('p', '', t); mot.id = 'mot'; p.id = 'compte'; p.setAttribute('role', 'img'); p.setAttribute('aria-label', n + ' sur ' + W.L.length); h.appendChild(mot); h.appendChild(p); A.appendChild(h);
    W.SALLES.forEach(function (s) { var z = el('section', 'salle'), r = el('div', 'rang'); z.style.setProperty('--ton', K.TONS[s[0]]); z.appendChild(el('h2', '', s[1])); W.L.filter(function (m) { return m.salle === s[0]; }).forEach(function (m) { var b = el('button', 'carte' + (c && c.id === m.id ? ' ici' : '') + (K.memo.faits[m.id] ? ' visitee' : '')), q = el('span', 'cadre'), k = el('img'); b.type = 'button'; b.dataset.va = m.id; k.src = 'vignettes/' + m.id + '.webp'; k.alt = ''; k.width = 400; k.height = 300; k.loading = 'lazy'; q.appendChild(k); b.appendChild(q); b.appendChild(el('b', '', m.nom)); b.appendChild(el('small', '', m.quoi)); if (K.memo.faits[m.id]) b.setAttribute('aria-label', m.nom + ', déjà fait'); b.onclick = function () { place = window.scrollY; K.ouvrir(m.id); }; r.appendChild(b); }); z.appendChild(r); A.appendChild(z); });
    window.scrollTo(0, de === true ? place : 0); K.retiens(t); if (de !== 'muet') S.dire(t);
  };
  $('#maison').onclick = function () { K.accueil(true); };
  function route() { var h = location.hash.slice(1).split('/'); if (W.un(h[0])) K.ouvrir(h[0], h[1]); else K.accueil(); }
  window.addEventListener('hashchange', route);
  window.SceneJeu = { ouvrir: K.ouvrir, aller: K.aller, accueil: K.accueil, conseil: conseil, V: K.V, E: function () { return K.E; }, etat: function () { var i = K.id(); return { id: i, acte: K.acte(), ecran: K.ecranIci(), etape: K.etape, faits: Object.keys(K.memo.faits), vus: i ? Object.keys(K.carnet.vus[i]) : [], dernier: K.dernier(), court: K.court() }; },
    vignette: function (id, l, h) { var c = document.createElement('canvas'), g = c.getContext('2d'), V = K.V, a = [V.W, V.h, V.d]; c.width = l * 2; c.height = h * 2; g.scale(2, 2); V.W = l; V.h = h; V.d = 2; K.A[id].vignette(g, l, h); V.W = a[0]; V.h = a[1]; V.d = a[2]; return c.toDataURL('image/webp', 0.82); } };
  route();
})();
