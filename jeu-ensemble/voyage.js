/* « Le voyage des instruments » : la carte du monde, cinq endroits, et dans chacun un petit orchestre qu'on écoute et qu'on questionne. Une question d'abord ; puis chaque musicien joue, et dit son nom, sa matière, son secret ; puis un essai à la maison ; puis on joue.
 * Les textes et les places sur la carte : textes.js (MONDE). Les contours : jeu-tour-du-monde/monde.js (Natural Earth, domaine public), chargés seulement quand on ouvre la carte ; sans eux, les cinq cartes suffisent. */
(function () {
  'use strict';
  var K = window.JeuEnsemble, E = window.Ensemble, S = window.Son, TX = window.TextesEnsemble, W = TX.MONDE, el = K.el, dit = K.dit, contours = null;
  function un(id) { return W.lieux.filter(function (x) { return x.id === id; })[0]; }
  // une surface égale est vraiment égale : la longitude telle quelle, le sinus de la latitude
  function pr(lon, lat) { return [500 + lon * 2.62, 285 - Math.sin(lat * Math.PI / 180) * 270]; }
  function chemins() {
    if (contours !== null) return contours; contours = ''; if (!Array.isArray(window.MONDE)) return ''; var d = '';
    window.MONDE.forEach(function (P) { if (P[0] === 'Antarctique') return; P[2].forEach(function (a) { var av = null; for (var i = 0; i < a.length; i += 2) { var lon = a[i] / 10; if (av !== null) { while (lon - av > 180) lon -= 360; while (lon - av < -180) lon += 360; } av = lon; var z = pr(lon, a[i + 1] / 10); d += (i ? 'L' : 'M') + z[0].toFixed(1) + ' ' + z[1].toFixed(1); } d += 'z'; }); });
    return (contours = '<path d="' + d + '" fill="#f3dfb4" stroke="#c9a56a" stroke-width=".8" stroke-linejoin="round"/>');
  }
  function carteSvg(arcs) {
    var s = '<svg viewBox="30 0 970 515" aria-hidden="true"><rect x="30" width="970" height="515" fill="#8cc9d6"/>' + chemins();
    if (arcs) W.voyages.forEach(function (v) { var a = pr(v.de[0], v.de[1]), b = pr(v.a[0], v.a[1]), mx = (a[0] + b[0]) / 2, my = Math.min(a[1], b[1]) - Math.abs(a[0] - b[0]) * 0.16 - 14; s += '<path class="trajet" d="M' + a + 'Q' + mx + ' ' + my + ' ' + b + '" fill="none" stroke="#b5304a" stroke-width="6" stroke-linecap="round" stroke-dasharray="2 13"/><circle cx="' + a[0] + '" cy="' + a[1] + '" r="8" fill="#b5304a" stroke="#fffaf0" stroke-width="3"/>'; });
    return s + '</svg>';
  }
  K.imageMonde = function () { var s = '<svg viewBox="22 2 76 74" aria-hidden="true"><circle cx="60" cy="39" r="33" fill="#8cc9d6"/><path d="M40 16q12-8 24-6l4 9-10 5-3 9-11 2-9-7zM74 20l14 6 3 14-9 10-9-7-6-12zM46 46l13 2 5 9-8 13-9-6zM76 60l9-2-6 8z" fill="#f3dfb4"/>'; [[48, 23], [82, 34], [55, 53]].forEach(function (p, i) { s += '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="6" fill="' + K.COUL[i] + '" stroke="#fffaf0" stroke-width="2.500"/>'; }); return s + '</svg>'; };

  /* ---------- la carte ---------- */
  function monde() {
    var z = K.ecran('choix', W.titre, 'monde'), c = el('div', 'globe'), dessin = el('div', 'terre'), l = el('div', 'cartes endroits'), arcs = false, pied = el('div', 'rang');
    function dessine() { dessin.innerHTML = carteSvg(arcs); } dessine(); c.appendChild(dessin); z.appendChild(c); z.appendChild(pied); z.appendChild(l);
    W.lieux.forEach(function (x, i) {
      var p = pr(x.ou[0], x.ou[1]), b = el('button', 'point'); b.type = 'button'; b.dataset.lieu = x.id; b.setAttribute('aria-label', x.nom); b.style.cssText = 'left:' + ((p[0] - 30) / 9.7) + '%;top:' + (p[1] / 5.15) + '%;--c:' + W.couleurs[i]; b.appendChild(el('span', '', i + 1)); b.onclick = function () { S.ouvrir(); orchestre(x); }; c.appendChild(b);
      var d = el('div', 'vue'), t = K.toileDans(d), q = K.carte('endroit', d, x.nom, x.ici, function () { S.ouvrir(); orchestre(x); }); q.dataset.lieu = x.id; var n = el('i', 'numero', i + 1); n.style.setProperty('--c', W.couleurs[i]); q.appendChild(n); l.appendChild(q);
      setTimeout(function () { if (!t.isConnected) return; var s = K.scene(t, function (h) { return x.montre.map(function (g, k) { var u = K.calme() ? 0.6 : (h + k * 0.4) % 1.2; return { inst: g, depuis: u, tient: true, duree: 1.2, sens: Math.floor((h + k * 0.4) / 1.2) % 2, coup: 'boum' }; }); }, 0.9); s.lieu(x.lieu); s.taille(x.montre.length); }, 0);
    });
    var v = K.bouton(W.voyage[0], '', function () { arcs = !arcs; v.setAttribute('aria-pressed', arcs); dessine(); dit(arcs ? W.voyage[1] : W.dit); if (arcs) c.scrollIntoView({ block: 'nearest', behavior: K.calme() ? 'auto' : 'smooth' }); }, 'suite'); v.id = 'voyages'; v.setAttribute('aria-pressed', 'false'); pied.appendChild(v);
    dit(W.dit); if (!Array.isArray(window.MONDE)) { var sc = document.createElement('script'); sc.src = '../jeu-tour-du-monde/monde.js'; sc.onload = function () { contours = null; if (c.isConnected) dessine(); }; document.head.appendChild(sc); }
  }

  /* ---------- un endroit et son orchestre ---------- */
  // ce que joue un musicien quand on le touche : le début de sa partie, ou un petit motif
  function phrase(x, i) {
    var q = x.gens[i], m = x.morceau && E.un(x.morceau), n, v = 1.6; if (q.motif) return { v: 1.6, n: q.motif }; n = m.parties[q.partie].notes; v = m.tempo / 60; var fin = Math.max(4, m.rythme ? 6 : 0) + (n[0].b || 0); if (m.id === 'jasmin') fin = 5.9; return { v: v, n: n.filter(function (y) { return y.b < fin; }) };
  }
  function orchestre(x) {
    var z = K.ecran('choix', x.nom, 'pays-' + x.id), haut = el('div', 'salon'), t = K.toileDans(haut), bas = el('div', 'savoirs'), pan = el('div', 'panneau'), rang = el('div', 'rang'), s, etats = x.gens.map(function () { return []; }), actif = -1, repondu = false, P = {};
    z.classList.add('lieu'); z.appendChild(haut); bas.appendChild(pan); bas.appendChild(rang); z.appendChild(bas);
    s = K.scene(t, function () { var h = S.heure(); return x.gens.map(function (q, i) { var l = etats[i], e = null; l.forEach(function (n) { if (n.t <= h) e = n; }); var d = e ? h - e.t : 9; return { inst: q.inst, m: e && e.m, depuis: d, duree: e ? e.d : 1, tient: !!e && d < e.d + 0.03, sens: e ? e.k % 2 : 0, coup: e ? e.coup : 'boum', moi: i === actif ? '#ffcf4d' : 0 }; }); }, 0.6); s.lieu(x.lieu);
    function poser() { K.asseoir(haut, s, x.gens.length); }
    x.gens.forEach(function (q, i) { var b = el('button', 'musicien'); b.type = 'button'; b.dataset.inst = q.inst; b.appendChild(el('span', '', q.nom.replace(/^(La |Le |Les |L’)/, ''))); b.setAttribute('aria-label', q.nom); b.onclick = function () { S.ouvrir(); montre(i); }; haut.appendChild(b); });
    function joue(i) {
      S.silence(); etats.forEach(function (l) { l.length = 0; }); S.horloge(); var p = phrase(x, i), t0 = S.heure() + 0.06, O = S.O(), n0 = p.n[0].b, fin = 0; if (O && !p.n[0].coup) O.prepare(x.gens[i].inst, p.n);
      p.n.forEach(function (n, k) { var h = t0 + (n.b - n0) / p.v, d = n.d / p.v; if (O && !S.fige()) { var w = O.joue(x.gens[i].son || x.gens[i].inst, n, h, 0.9); O.finit(w, h + d * 0.96); } etats[i].push({ t: h, d: d, k: k, coup: n.coup, m: n.m }); fin = h + d; }); return (fin - S.heure()) * 1000;
    }
    function presse() { K.qsa('.musicien', haut).forEach(function (b, k) { b.setAttribute('aria-pressed', k === actif); }); K.qsa('button', rang).forEach(function (b) { if (b.dataset.pan) b.setAttribute('aria-pressed', b.dataset.pan === P.quoi); }); pan.scrollTop = 0; }
    // on entend d'abord l'instrument, puis la voix raconte
    function montre(i) {
      var q = x.gens[i], ms; actif = i; P.quoi = 'inst'; S.taire(); ms = joue(i); pan.innerHTML = ''; pan.appendChild(el('h2', '', q.titre)); pan.appendChild(el('p', 'secret', q.secret[K.court() ? 0 : 1]));
      if (!K.court()) { var dl = el('dl', ''); q.fiche.forEach(function (y) { dl.appendChild(el('dt', '', y[0])); dl.appendChild(el('dd', '', y[1])); }); pan.appendChild(dl); }
      dit(q.titre, true); var texte = q.titre + '. ' + q.secret[K.court() ? 0 : 1]; K.garde(texte); K.plusTard(function () { if (actif === i && P.quoi === 'inst') S.dire(texte); }, Math.min(5200, ms)); presse();
    }
    function question() {
      actif = -1; P.quoi = 'question'; pan.innerHTML = ''; pan.appendChild(el('h2', '', x.q)); var r = el('div', 'reponses'), suite = el('div', 'dessous'), ordre = [0, 1, 2], d = (x.id.length + new Date().getDate()) % 3; ordre = ordre.slice(d).concat(ordre.slice(0, d));
      ordre.forEach(function (n) { var b = K.bouton(x.choix[n], 'reponse', function () { if (suite.firstChild) return; repondu = true; fini(n === 0, b); }); b.dataset.n = n; r.appendChild(b); }); pan.appendChild(r); pan.appendChild(suite);
      function fini(bon, b) { K.qsa('button', r).forEach(function (w) { w.disabled = true; w.classList.toggle('bon', w.dataset.n === '0'); }); if (!bon && b) b.classList.add('autre'); suite.appendChild(el('p', 'dit', K.long(x.dit))); dit((bon ? 'Oui ! ' : 'Surprise ! ') + K.long(x.dit)); K.bulle(bon ? 'Oui !' : 'Surprise !'); suite.scrollIntoView({ block: 'nearest', behavior: K.calme() ? 'auto' : 'smooth' }); }
      dit([x.q, x.q + ' Devine : ' + ordre.map(function (n) { return x.choix[n]; }).join(', ou ') + ' ?']); K.bulle(repondu ? 'Touche un musicien !' : 'Devine, puis touche un musicien !'); presse();
    }
    function maison() { actif = -1; P.quoi = 'maison'; S.silence(); pan.innerHTML = ''; pan.appendChild(el('h2', '', 'À la maison : ' + x.essai[0].charAt(0).toLowerCase() + x.essai[0].slice(1))); pan.appendChild(el('p', '', x.essai[1])); var r = el('div', 'rang'); r.appendChild(K.bouton(TX.textes.fait, '', function () { K.parent(pan, 'labo/ensemble/' + x.id, x.essai[0], x.essai[1]); this.disabled = true; })); pan.appendChild(r); dit(x.essai[1]); K.bulle('Un essai pour de vrai !'); presse(); }
    [['question', '?', 'La question', question], ['maison', '', 'À la maison', maison]].forEach(function (y) { var b = K.bouton(y[2], '', y[3], y[0] === 'maison' ? 'maison' : 'un'); b.dataset.pan = y[0]; b.id = 'pan-' + y[0]; rang.appendChild(b); });
    var go = K.bouton('On joue !', 'fort', function () { S.ouvrir(); S.silence(); if (x.va === 'gong') window.Labos.ouvrir('gong'); else if (x.va) K.places(E.un(x.va)); else K.choisir('jouer'); }, 'joue'); go.id = 'partir'; rang.appendChild(go);
    K.jouer({ taille: poser }); setTimeout(poser, 0); question();
  }
  window.Voyage = { monde: monde, orchestre: function (id) { var x = un(id); if (x) orchestre(x); else monde(); }, ouvrir: function (a) { if (a === 'monde') monde(); else window.Voyage.orchestre(a.slice(5)); } };
})();
