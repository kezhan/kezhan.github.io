/* Les grandes découvertes : l'accueil et ses familles, le carnet de savant, puis quatorze découvertes (ciel.js, matiere.js, vie.js, vivant.js, sol.js) et « La bonne expérience » (bonne.js). Le cadre commun est dans plateau.js et moteur.js, les phrases dans textes.js, les voisins dans toile.js. */
(function () {
  'use strict';
  var K = window.Plateau, W = window.ToileDecouvertes, S = K.S, $ = K.$, el = K.el, place = 0; K.ETOILE = '../univers/#k:'; K.memoire();
  function conseil() { var n = K.niveau(), l = W.L.filter(function (m) { return !K.memo.faits[m.id]; }); if (n === null || n === undefined) n = 5; return l.filter(function (m) { return m.niv <= n; })[0] || l[0] || null; }
  // l'accueil : d'abord la carte de l'ensemble (cinq familles, ou cinq époques), puis les découvertes rangées pareil. L'anneau d'or dit ce que l'on connaît, l'épingle d'où l'on vient.
  var plan = null, COURTS = { ciel: 'Ciel et lumière', force: 'Forces', vie: 'La vie', sol: 'La Terre', carnet: 'À toi !' }, TEMPS = { e1: '#f2bd52', e2: '#8fce6a', e3: '#6fb8dc', e4: '#f08a5c', e5: '#c9b0ee' }, COEUR = '<svg viewBox="0 0 100 100" aria-hidden="true"><rect width="100" height="100" fill="#fff6d9"/><path d="M50 18a24 24 0 0 0-14 43c4 3 5 6 5 10h18c0-4 1-7 5-10a24 24 0 0 0-14-43z" fill="#ffd45c" stroke="#232a3a" stroke-width="5" stroke-linejoin="round"/><path d="M42 80h16M45 88h10M50 70V52l-7-7M50 52l7-7" fill="none" stroke="#232a3a" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  function groupes() {
    if (K.carnet.vue !== 'temps') return W.SALLES.map(function (s) { return { id: s[0], nom: s[1], court: COURTS[s[0]], coul: K.TONS[s[0]], l: W.L.filter(function (m) { return m.salle === s[0]; }) }; });
    return W.EPOQUES.map(function (e) { return { id: e[0], nom: e[1], court: e[1], coul: TEMPS[e[0]], l: W.L.filter(function (m) { return W.QUAND[m.id] && W.QUAND[m.id][1] === e[0]; }).sort(function (a, b) { return W.QUAND[a.id][0] - W.QUAND[b.id][0]; }) }; }).concat([{ id: 'carnet', nom: 'Et maintenant, à toi', coul: K.TONS.carnet, l: W.L.filter(function (m) { return !W.QUAND[m.id]; }) }]);
  }
  function faits(l) { return l.filter(function (m) { return K.memo.faits[m.id]; }).length; }
  function range(A, c) {
    var G = groupes(), temps = K.carnet.vue === 'temps', Z = el('div', 'ensemble'), P = el('div', 'rangees'), vieux = $('#accueil .ensemble'); if (plan) plan.fin(); if (vieux) { A.removeChild($('#accueil .rangees')); A.removeChild(vieux); } A.appendChild(Z); A.appendChild(P);
    G.forEach(function (s) {
      var z = el('section', 'salle'), r = el('div', 'rang'), h = el('h2', '', s.nom); z.id = 's-' + s.id; h.tabIndex = -1; z.style.setProperty('--ton', s.coul); z.appendChild(h);
      s.l.forEach(function (m) { var f = K.memo.faits[m.id], b = el('button', 'carte' + (c && c.id === m.id ? ' ici' : '') + (f ? ' visitee' : '')), q = el('span', 'cadre'), k = el('img'); b.type = 'button'; b.dataset.va = m.id; k.src = K.vignettes() + m.id + '.webp'; k.alt = ''; k.width = 400; k.height = 300; k.loading = 'lazy'; q.appendChild(k); b.appendChild(q); if (temps && W.QUAND[m.id]) b.appendChild(el('small', 'quand', W.QUAND[m.id][2])); b.appendChild(el('b', '', m.nom)); b.appendChild(el('small', '', m.quoi)); if (f) b.setAttribute('aria-label', m.nom + ', déjà fait'); b.onclick = function () { place = window.scrollY; K.ouvrir(m.id); }; r.appendChild(b); }); z.appendChild(r); P.appendChild(z);
    });
    var B = G.filter(function (s) { return s.court; });
    if (!temps) B = ['ciel', 'force', 'carnet', 'sol', 'vie'].map(function (i) { return B.filter(function (s) { return s.id === i; })[0]; });      // sous le toit : la chambre de l'enfant ; en bas : la Terre
    plan = (temps ? window.Frise : window.Maison)(Z, { toits: ['#4a78d6'], centre: true, entre: true, bout: { html: COEUR, nom: 'Toi' },
      branches: B.map(function (s) { var a = s.l.filter(function (m) { return !K.memo.faits[m.id]; })[0] || s.l[0], n = faits(s.l); if (c && s.l.indexOf(c) >= 0) a = c; return { id: s.id, nom: s.court, coul: s.coul, html: '<img src="' + K.vignettes() + a.id + '.webp" alt="">', part: n / s.l.length, ici: !!c && s.l.indexOf(c) >= 0 }; }),
      toucher: function (id) { var s = B.filter(function (q) { return q.id === id; })[0], n = faits(s.l), z = $('#s-' + id); z.scrollIntoView({ block: 'start', behavior: K.calme() ? 'auto' : 'smooth' }); z.firstChild.focus({ preventScroll: true }); K.retiens(s.nom + '. ' + phrase(n, s.l.length)); S.dire(K.dernier()); } });
    B.forEach(function (s) { var n = plan.noeud(s.id), k = faits(s.l), la = s.l.some(function (m) { return m.id === K.carnet.la; }); n.setAttribute('aria-label', s.nom + '. ' + phrase(k, s.l.length) + (la ? ' Tu en viens.' : '')); if (la) n.classList.add('la'); });
  }
  function phrase(n, t) { return !n ? t === 1 ? 'Une chose à trouver.' : t + ' choses à trouver.' : n === t ? 'Tu connais tout ici !' : 'Tu en connais ' + n + ' sur ' + t + '.'; }
  // de : true, on revient où l'on était ; 'carte', on revient à la carte
  K.accueil = function (de) {
    if (K.ecranIci() === 'accueil' && de === true) return; K.ecran('accueil', 'Les grandes découvertes', 'ciel'); K.V.neuve(); K.adresse(''); var n = faits(W.L), c = conseil(), A = $('#accueil'), t = !c ? 'Tu as tout refait ! Ouvre ton carnet : quels paris as-tu changés ?' : de === 'carte' ? 'Voici la carte. L’or, c’est ce que tu connais. Où vas-tu maintenant ?' : n ? 'Te revoilà ! Quelle énigme aujourd’hui ?' : 'Comment a-t-on trouvé ? Choisis une énigme, parie, puis essaie !'; if (plan) { plan.fin(); plan = null; } A.innerHTML = '';
    var h = el('div', 'bas'), p = el('p', '', n + ' / ' + W.L.length), mot = el('p', '', t); mot.id = 'mot'; p.id = 'compte'; p.setAttribute('role', 'img'); p.setAttribute('aria-label', n + ' sur ' + W.L.length); h.appendChild(mot); h.appendChild(p); if (Object.keys(K.carnet.paris).length) { var bc = K.bouton('Mon carnet', 'versCarnet', carnet, 'verscarnet'); h.appendChild(bc); }
    var v = el('div', 'vues'); v.setAttribute('role', 'group'); v.setAttribute('aria-label', 'Ranger la carte'); [['famille', 'Par famille'], ['temps', 'Dans le temps']].forEach(function (q) { var b = K.bouton(q[1], '', function () { K.carnet.vue = q[0]; K.garde(); [].forEach.call(v.children, function (z) { z.setAttribute('aria-pressed', String(z === b)); }); range(A, c); var d = q[0] === 'temps' ? 'Le ruban du temps : du plus ancien au plus récent.' : 'Cinq familles de découvertes.'; mot.textContent = K.insec(d); K.retiens(d); S.dire(d); }); b.dataset.vue = q[0]; b.setAttribute('aria-pressed', String(K.carnet.vue === q[0])); v.appendChild(b); }); h.appendChild(v); A.appendChild(h);
    range(A, c); window.scrollTo(0, de === true ? place : 0); K.retiens(t); if (de !== 'muet') S.dire(t);
  };
  // le carnet de savant : ce que l'on a parié, ce que l'on a mesuré, ce que l'on pense maintenant
  function carnet() {
    K.ecran('carnet', 'Mon carnet de savant', 'carnet'); K.V.neuve(); K.adresse('carnet'); var Z = $('#carnet'), n = 0, ch = 0; Z.innerHTML = ''; window.scrollTo(0, 0); var tete = el('p', '', ''); Z.appendChild(tete);
    W.L.forEach(function (m) { var T = K.T[m.id], p = K.carnet.paris[m.id], a = K.carnet.avis[m.id], q = K.carnet.mesures[m.id] || []; if (!T || !p && !q.length) return; n++; if (p && a && p !== a) ch++; var s = el('section', 'page'), u = el('ul'); s.appendChild(el('h2', '', m.nom)); if (p) s.appendChild(el('p', 'idee', 'Mon pari : ' + T.paris[p][0] + '.')); if (a) s.appendChild(el('p', 'idee', p === a || !p ? 'Après l’expérience : je le pense toujours.' : 'Après l’expérience, j’ai changé d’avis : ' + T.paris[a][0] + '.')); q.forEach(function (l) { var i = el('li'); i.appendChild(el('span', '', l[0])); i.appendChild(el('b', '', l[1])); u.appendChild(i); }); if (q.length) s.appendChild(u); var b = K.bouton(a ? 'Refaire l’expérience' : 'Faire l’expérience', '', function () { K.ouvrir(m.id, 'essai'); }); b.dataset.refaire = m.id; s.appendChild(b); Z.appendChild(s); });
    var t = !n ? 'Ton carnet est encore vide. Choisis une énigme, et parie !' : ch ? 'Tu as changé d’avis ' + ch + ' fois. C’est ce que font les savants !' : 'Tes paris et tes mesures sont gardés ici.'; tete.textContent = K.insec(t); Z.appendChild(K.bouton('Revoir la carte', 'un large', function () { K.accueil('carte'); }, 'autre')); K.retiens(t); S.dire(t);
  }
  K.ouvreCarnet = carnet;
  $('#maison').onclick = function () { K.accueil(true); };
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && K.ecranIci() === 'carnet') K.accueil(true); });
  function route() { var h = location.hash.slice(1).split('/'); if (h[0] === 'carnet') carnet(); else if (W.un(h[0])) K.ouvrir(h[0], h[1]); else K.accueil(); }
  window.addEventListener('hashchange', route);
  window.DecouvertesJeu = { ouvrir: K.ouvrir, aller: K.aller, accueil: K.accueil, carnet: carnet, conseil: conseil, V: K.V, K: K, E: function () { return K.E; }, etat: function () { var i = K.id(), E = K.E || {}; return { id: i, acte: K.acte(), ecran: K.ecranIci(), etape: K.etape, p: E.p, faits: Object.keys(K.memo.faits), vus: i ? Object.keys(K.carnet.vus[i]) : [], buts: Object.keys(E.buts || {}), r: E.r, dernier: K.dernier(), court: K.court() }; },
    vignette: function (id, l, h) { var c = document.createElement('canvas'), g = c.getContext('2d'), V = K.V, a = [V.W, V.h, V.d]; c.width = l * 2; c.height = h * 2; g.scale(2, 2); V.W = l; V.h = h; V.d = 2; K.A[id].vignette(g, l, h); V.W = a[0]; V.h = a[1]; V.d = a[2]; return c.toDataURL('image/webp', 0.84); } };
  route();
})();
