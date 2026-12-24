// J'apprends à dessiner : peindre un dessin de leçon. Les formes tracées par l'enfant sont remplies de gouache, dans le bon ordre
// (ce qui est derrière d'abord), sur un décor. Sert aux leçons, aux vignettes, à la galerie et à l'image enregistrée.
(function () {
  'use strict';
  var T = window.Trait, ENCRE = '#2b2140', PI2 = Math.PI * 2;
  function rgb(h) { return [1, 3, 5].map(function (i) { return parseInt(h.slice(i, i + 2), 16); }); }
  function mele(a, b, t) { var x = rgb(a), y = rgb(b); return '#' + x.map(function (v, i) { return ('0' + Math.round(v + (y[i] - v) * t).toString(16)).slice(-2); }).join(''); }

  /* ───────────── petits aides pour les décors ───────────── */
  var K = {
    ENCRE: ENCRE, mele: mele,
    ciel: function (c, haut, bas, y) { var g = c.createLinearGradient(0, 0, 0, y || 800); g.addColorStop(0, haut); g.addColorStop(1, bas); c.fillStyle = g; c.fillRect(-40, -40, 1080, 880); },
    rond: function (c, x, y, r, f, ry) { c.fillStyle = f; c.beginPath(); c.ellipse(x, y, r, ry || r, 0, 0, PI2); c.fill(); },
    poly: function (c, p, f) { c.fillStyle = f; c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.closePath(); c.fill(); },
    trait: function (c, p, f, l) { c.strokeStyle = f; c.lineWidth = l; c.lineCap = c.lineJoin = 'round'; c.beginPath(); trace(c, p); c.stroke(); },
    boite: function (c, x, y, l, h, r, f) { c.fillStyle = f; c.beginPath(); c.moveTo(x + r, y); c.arcTo(x + l, y, x + l, y + h, r); c.arcTo(x + l, y + h, x, y + h, r); c.arcTo(x, y + h, x, y, r); c.arcTo(x, y, x + l, y, r); c.fill(); },
    nuage: function (c, x, y, s, a) { c.save(); c.globalAlpha *= a || 0.9; c.fillStyle = '#ffffff'; c.beginPath(); [[0, 0, 34], [38, -16, 40], [82, -4, 34], [112, 8, 22], [-30, 10, 22]].forEach(function (q) { c.moveTo(x + q[0] * s + q[2] * s, y + q[1] * s); c.arc(x + q[0] * s, y + q[1] * s, q[2] * s, 0, PI2); }); c.fill(); K.boite(c, x - 52 * s, y + 6 * s, 186 * s, 26 * s, 13 * s, '#ffffff'); c.restore(); },
    colline: function (c, y, amp, ph, f, n) { c.fillStyle = f; c.beginPath(); c.moveTo(-40, 840); for (var x = -40; x <= 1040; x += 20) c.lineTo(x, y + amp * Math.sin(x / 1000 * (n || 1) * PI2 + ph)); c.lineTo(1040, 840); c.fill(); },
    herbe: function (c, x, y, s, f, t) { var b = Math.sin((t || 0) * 1.6 + x) * 4 * s; c.strokeStyle = f; c.lineWidth = 4 * s; c.lineCap = 'round'; c.beginPath(); [[-9, -18], [0, -28], [9, -17]].forEach(function (q) { c.moveTo(x + q[0] * 0.3 * s, y); c.quadraticCurveTo(x + q[0] * 0.5 * s, y + q[1] * 0.6 * s, x + q[0] * s + b, y + q[1] * s); }); c.stroke(); },
    fleur: function (c, x, y, s, f, t) { var b = Math.sin((t || 0) * 1.3 + x) * 3 * s; c.strokeStyle = '#4f9a4a'; c.lineWidth = 4 * s; c.beginPath(); c.moveTo(x, y); c.quadraticCurveTo(x, y - 18 * s, x + b, y - 34 * s); c.stroke(); for (var i = 0; i < 5; i++) K.rond(c, x + b + 9 * s * Math.cos(i * 1.257), y - 34 * s + 9 * s * Math.sin(i * 1.257), 7 * s, f); K.rond(c, x + b, y - 34 * s, 6 * s, '#ffd24d'); },
    sapin: function (c, x, y, s, f) { K.poly(c, [[x - 5 * s, y], [x + 5 * s, y], [x + 5 * s, y - 20 * s], [x - 5 * s, y - 20 * s]], '#8a5a3c'); [0, 1, 2].forEach(function (i) { K.poly(c, [[x - (34 - 8 * i) * s, y - (14 + 26 * i) * s], [x + (34 - 8 * i) * s, y - (14 + 26 * i) * s], [x, y - (62 + 26 * i) * s]], f); }); },
    oeil: function (c, x, y, r, dx, dy) { K.rond(c, x, y, r, '#ffffff'); c.strokeStyle = ENCRE; c.lineWidth = 6; c.beginPath(); c.arc(x, y, r, 0, PI2); c.stroke(); K.rond(c, x + (dx || 0), y + (dy || 0), r * 0.45, ENCRE); K.rond(c, x + (dx || 0) - r * 0.15, y + (dy || 0) - r * 0.17, r * 0.14, '#ffffff'); }
  };
  function trace(c, p) {                 // une ligne douce, qui garde les pointes nettes quand elles sont franches
    if (!p.length) return; c.moveTo(p[0][0], p[0][1]); if (p.length < 3) { for (var k = 1; k < p.length; k++) c.lineTo(p[k][0], p[k][1]); return; }
    for (var i = 1; i < p.length - 1; i++) {
      var a = p[i - 1], b = p[i], d = p[i + 1], u = b[0] - a[0], v = b[1] - a[1], w = d[0] - b[0], z = d[1] - b[1], cos = (u * w + v * z) / ((Math.hypot(u, v) * Math.hypot(w, z)) || 1);
      if (cos < 0.35) c.lineTo(b[0], b[1]); else c.quadraticCurveTo(b[0], b[1], (b[0] + d[0]) / 2, (b[1] + d[1]) / 2);
    }
    c.lineTo(p[p.length - 1][0], p[p.length - 1][1]);
  }

  /* ───────────── les pièces d'un dessin ─────────────
     Une pièce = { e: étape, j: rang du modèle dans l'étape, s: [traits] } ; son allure (def) est relue dans la leçon.
     J.val[étape] garde le point touché ; J.de(nom) rend les points d'une partie déjà dessinée. */
  function carnet(lecon) {
    return { lecon: lecon, pieces: [], de: function (nom) { var r = []; this.pieces.forEach(function (p) { if (p.def.nom === nom) r = r.concat(T.assemble(p.s)); }); return r; }, une: function (e, j) { return this.pieces.filter(function (p) { return p.e === e && p.j === j; })[0]; },
      val: {} };
  }
  function ciblesDe(lecon, e, J) { var c = lecon.etapes[e].cibles; return typeof c === 'function' ? c(J) : c || []; }
  function defDe(lecon, e, j, J) {
    var et = lecon.etapes[e]; if (et.q === 'touche') return { cache: true };
    if (et.q === 'ombre') return et.def(J); return ciblesDe(lecon, e, J)[j] || { cache: true };
  }
  function ajoute(J, e, j, s) { var p = { e: e, j: j, s: s, def: defDe(J.lecon, e, j, J) }; J.pieces.push(p); if (J.lecon.etapes[e].q === 'touche') J.val[e] = s[0][0]; return p; }
  function refaire(lecon, liste) { var J = carnet(lecon); liste.forEach(function (p) { ajoute(J, p.e, p.j, p.s); }); return J; }
  function modele(lecon, jusque) {       // le dessin idéal, fait avec les modèles eux-mêmes
    var J = carnet(lecon);
    lecon.etapes.forEach(function (et, e) {
      if (jusque !== undefined && e >= jusque) return;
      if (et.q === 'touche') ajoute(J, e, 0, [[et.bon(J)]]);
      else if (et.q === 'ombre') ajoute(J, e, 0, et.hachures(J));
      else ciblesDe(lecon, e, J).forEach(function (c, j) { ajoute(J, e, j, [c.pt ? [c.pt] : c.p]); });
    });
    return J;
  }
  function teinte(J, cle, choix) {       // 'A' : la couleur choisie ; 'A-' plus foncée ; 'A+' plus claire ; sinon une couleur fixe
    if (!cle || cle[0] === '#') return cle; var te = J.lecon.teintes || {}, l = te[cle[0]]; if (!l) return '#cccccc';
    var h = l[(choix && choix[cle[0]]) || 0] || l[0]; return cle[1] === '-' ? mele(h, ENCRE, 0.24) : cle[1] === '+' ? mele(h, '#ffffff', 0.5) : h;
  }

  // o = { t: temps (absent : dessin immobile), choix, fini: sans les lignes de construction, decor: false pour le sauter }
  function peindre(c, J, o) {
    o = o || {}; var L = J.lecon, t = o.t || 0, anime = o.t !== undefined;
    c.save(); c.beginPath(); c.rect(0, 0, 1000, 800); c.clip();
    if (o.decor !== false) { c.fillStyle = '#fffdf7'; c.fillRect(0, 0, 1000, 800); if (L.decor) { c.save(); L.decor(c, t, J, o); c.restore(); } }
    J.pieces.map(function (p, i) { return { p: p, i: i, z: p.def.z || 0 }; }).sort(function (a, b) { return a.z - b.z || a.i - b.i; }).forEach(function (x) {
      var p = x.p, d = p.def; if (d.cache || (d.cons && o.fini)) return;
      function mv(s) { return anime && L.bouge ? s.map(function (q) { return L.bouge(q[0], q[1], t, d.nom || '', p, J) || q; }) : s; }
      var traits = p.s.map(function (s) { return d.bas ? [[-30, s[0][0] < s[s.length - 1][0] ? s[0][1] : s[s.length - 1][1]]].concat(s[0][0] < s[s.length - 1][0] ? s : s.slice().reverse(), [[1030, s[0][0] < s[s.length - 1][0] ? s[s.length - 1][1] : s[0][1]]]) : s; }).map(mv);
      c.save();
      if (d.cons) { c.strokeStyle = '#8fa9d6'; c.lineWidth = 5; c.lineCap = c.lineJoin = 'round'; c.globalAlpha = 0.75; traits.forEach(function (s) { c.beginPath(); trace(c, s); c.stroke(); }); c.restore(); return; }
      if (d.pt) { traits.forEach(function (s) { if (s[0]) { var r = d.r || 14; K.rond(c, s[0][0], s[0][1], r, teinte(J, d.encre, o.choix) || ENCRE, anime && L.cligne && d.oeil ? r * L.cligne(t) : r); if (d.eclat !== false && r > 9) K.rond(c, s[0][0] - r * 0.3, s[0][1] - r * 0.35, r * 0.28, 'rgba(255,255,255,.9)'); } }); c.restore(); return; }
      if (d.hach) { var clip = d.clipFixe ? d.clip(J) : mv(d.clip(J)); c.beginPath(); trace(c, clip); c.closePath(); c.clip(); c.globalAlpha = 0.34; c.strokeStyle = teinte(J, d.encre, o.choix); c.lineWidth = d.ep; c.lineCap = c.lineJoin = 'round'; c.beginPath(); traits.forEach(function (s) { trace(c, s); }); c.stroke(); c.restore(); return; }
      var pl = !d.fond ? null : d.poly ? d.poly(J, p) : traits.length > 1 ? T.assemble(traits) : traits[0].slice();
      if (pl && pl.length > 2) {
        if (d.bas) pl = pl.concat([[1030, 840], [-30, 840]]); if (d.poly) pl = mv(pl);
        var f = teinte(J, d.fond, o.choix);
        c.save(); c.globalAlpha = d.alpha || 1; c.beginPath(); trace(c, pl); c.closePath(); c.fillStyle = f; c.fill(); c.clip();
        if (!d.plat) {                   // un peu de volume : un croissant plus sombre en bas à droite, un voile clair en haut à gauche
          var b = T.boite(pl), e = Math.min(22, 0.09 * Math.min(b.l, b.h)); c.beginPath(); c.rect(-200, -200, 1400, 1200); c.save(); c.translate(-e, -e); trace(c, pl); c.closePath(); c.restore(); c.fillStyle = mele(f, ENCRE, 0.55); c.globalAlpha = 0.2; c.fill('evenodd');
          c.beginPath(); c.rect(-200, -200, 1400, 1200); c.save(); c.translate(e * 0.8, e * 0.8); trace(c, pl); c.closePath(); c.restore(); c.fillStyle = '#ffffff'; c.globalAlpha = 0.3; c.fill('evenodd');
        }
        c.restore();
      }
      if (d.encre !== 'non') { c.strokeStyle = teinte(J, d.encre, o.choix) || ENCRE; c.lineWidth = d.ep || L.ep || (L.age === 4 ? 13 : 9); c.lineCap = c.lineJoin = 'round'; traits.forEach(function (s) { c.beginPath(); trace(c, s); c.stroke(); }); }
      if (d.dessus) d.dessus(c, J, p, t, mv, o);
      c.restore();
    });
    if (L.devant) { c.save(); L.devant(c, t, J, o); c.restore(); }
    c.restore();
  }
  window.Peinture = { K: K, trace: trace, carnet: carnet, ajoute: ajoute, refaire: refaire, modele: modele, ciblesDe: ciblesDe, defDe: defDe, peindre: peindre, teinte: teinte, ENCRE: ENCRE };
})();
