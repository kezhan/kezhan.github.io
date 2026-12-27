/* Les enfants du voyage, dessinés à la main dans un canvas : une pose (bassin, buste, mains, pieds), les coudes et les genoux se trouvent seuls.
 * Unités : le mètre, y vers le haut dans les poses. Perso.dessine(g, qui, pose) ; le repère de g est posé au sol, sous l'enfant, 1 unité = 1 mètre, y vers le bas. */
(function (R) {
  'use strict';
  var CUISSE = 0.4, JAMBE = 0.38, BRAS = 0.22, AVANT = 0.21, BUSTE = 0.35, PI = Math.PI;
  function teinte(c, k) { var n = parseInt(c.slice(1), 16), v = [n >> 16, n >> 8 & 255, n & 255].map(function (x) { return Math.round(k < 0 ? x * (1 + k) : x + (255 - x) * k); }); return 'rgb(' + v.join(',') + ')'; }
  var QUI = {
    Hina: { peau: '#f4cba4', cheveux: '#2b2230', coiffe: 'queue', tenue: 'gi', haut: '#f7f8ff', bas: '#eef0fb', ceinture: '#f08a24' },
    Kenji: { peau: '#eebd92', cheveux: '#231d28', coiffe: 'court', tenue: 'gi', haut: '#f7f8ff', bas: '#eef0fb', ceinture: '#3d9a4a' },
    Amina: { peau: '#8d5a3a', cheveux: '#2a1a18', coiffe: 'chignon', tenue: 'gi', haut: '#f7f8ff', bas: '#eef0fb', ceinture: '#e8b400' },
    Yuto: { peau: '#f2c69c', cheveux: '#2b2230', coiffe: 'court', tenue: 'gi', haut: '#5b8fe0', bas: '#5384d2', ceinture: '#f08a24' },
    Bruno: { peau: '#f0bd98', cheveux: '#a5562c', coiffe: 'boucles', tenue: 'gi', haut: '#5b8fe0', bas: '#5384d2', ceinture: '#7a4a2a', large: 1.42 },
    Luana: { peau: '#a8693f', cheveux: '#2a1712', coiffe: 'afro', tenue: 'abada', haut: '#ffcf3f', bas: '#fdfdf6', ceinture: '#3d9a4a' },
    Davi: { peau: '#6f4428', cheveux: '#1f1512', coiffe: 'ras', tenue: 'abada', haut: '#38b48b', bas: '#fdfdf6', ceinture: '#2f6fd0' },
    Sam: { peau: '#f6d0b4', cheveux: '#d9772c', coiffe: 'court', tenue: 'foot', haut: '#e2574c', bas: '#ffffff', chausse: '#e2574c', pieds: '#25283c' },
    Priya: { peau: '#a9714a', cheveux: '#231a20', coiffe: 'tresse', tenue: 'foot', haut: '#ffd23e', bas: '#2c3a6b', chausse: '#ffd23e', pieds: '#25283c', gants: '#ffffff' },
    Tom: { peau: '#f3c7a6', cheveux: '#e6c069', coiffe: 'boucles', tenue: 'foot', haut: '#4a78d8', bas: '#ffffff', chausse: '#4a78d8', pieds: '#25283c' },
    Leila: { peau: '#dba57c', cheveux: '#3a2420', coiffe: 'voile', voile: '#2c4f9e', tenue: 'foot', haut: '#4a78d8', bas: '#ffffff', chausse: '#4a78d8', pieds: '#25283c' },
    Maya: { peau: '#74462b', cheveux: '#20140f', coiffe: 'tresses', tenue: 'basket', haut: '#f47a2a', bas: '#2c3a6b', chausse: '#ffffff', pieds: '#f47a2a' },
    Leo: { peau: '#f0c39e', cheveux: '#4b3022', coiffe: 'court', tenue: 'basket', haut: '#2f9fb0', bas: '#23305c', chausse: '#ffffff', pieds: '#2f9fb0' },
    Aino: { peau: '#fbdcc6', cheveux: '#ecc65c', coiffe: 'chignon', tenue: 'patin', haut: '#8d5bd0', bas: '#8d5bd0', chausse: '#f1c7a9', pieds: '#ffffff' },
    Onni: { peau: '#f8d6bd', cheveux: '#c98d45', coiffe: 'bonnet', bonnet: '#e2574c', tenue: 'survet', haut: '#2f8f9f', bas: '#2a3558', pieds: '#2b2430' },
    Kai: { peau: '#7b4c30', cheveux: '#2a1a14', coiffe: 'bain', bonnet: '#ff7043', tenue: 'maillot', haut: '#2456b8', bas: '#2456b8', pieds: '#7b4c30' },
    Ruby: { peau: '#f8d3bb', cheveux: '#c65a2a', coiffe: 'bain', bonnet: '#ffd23e', tenue: 'maillot1', haut: '#1f9f8a', bas: '#1f9f8a', pieds: '#f8d3bb' },
    Chebet: { peau: '#5f3a22', cheveux: '#1c120e', coiffe: 'tresses', tenue: 'course', haut: '#d8322c', bas: '#1f7a45', pieds: '#ffd23e' },
    Kiptoo: { peau: '#56331e', cheveux: '#1c120e', coiffe: 'ras', tenue: 'course', haut: '#ffcf3f', bas: '#25283c', pieds: '#ff7043' }
  };
  function plus(a, b, k) { return [a[0] + b[0] * (k || 1), a[1] + b[1] * (k || 1)]; }
  function coude(a, b, l1, l2, sens) { var dx = b[0] - a[0], dy = b[1] - a[1], d = Math.max(0.02, Math.hypot(dx, dy)), D = Math.min(d, (l1 + l2) * 0.998), k = (l1 * l1 - l2 * l2 + D * D) / (2 * D), h = Math.sqrt(Math.max(0, l1 * l1 - k * k)) * sens, u = [dx / d, dy / d], b2 = plus(a, u, D); return [[a[0] + u[0] * k - u[1] * h, a[1] + u[1] * k + u[0] * h], b2]; }
  // une goutte : deux ronds de tailles différentes, reliés
  function goutte(g, a, b, r1, r2) { var an = Math.atan2(b[1] - a[1], b[0] - a[0]); g.moveTo(a[0] + r1 * Math.cos(an + PI / 2), a[1] + r1 * Math.sin(an + PI / 2)); g.arc(a[0], a[1], r1, an + PI / 2, an - PI / 2); g.arc(b[0], b[1], r2, an - PI / 2, an + PI / 2); g.closePath(); }
  function membre(g, a, b, c, r, col, ombre) {      // trois points, trois rayons, un liseré sombre, un reflet
    if (ombre) col = teinte(hex(col), -0.16); var h = hex(col); [[0.012, teinte(h, -0.32)], [0, col]].forEach(function (p) { g.fillStyle = p[1]; g.beginPath(); goutte(g, a, b, r[0] + p[0], r[1] + p[0]); g.fill(); g.beginPath(); goutte(g, b, c, r[1] + p[0], r[2] + p[0]); g.fill(); });
    g.strokeStyle = teinte(h, 0.35); g.globalAlpha *= 0.4; g.lineWidth = r[1] * 0.5; g.lineCap = g.lineJoin = 'round'; g.beginPath(); g.moveTo(a[0] - r[0] * 0.35, a[1] - r[0] * 0.2); g.lineTo(b[0] - r[1] * 0.35, b[1] - r[1] * 0.2); g.lineTo(c[0] - r[2] * 0.3, c[1] - r[2] * 0.2); g.stroke(); g.globalAlpha /= 0.4;
  }
  function hex(c) { if (c[0] === '#') return c; return '#' + c.match(/\d+/g).slice(0, 3).map(function (x) { return (+x + 256).toString(16).slice(1); }).join(''); }
  function rond(g, x, y, r, c, ry) { g.fillStyle = c; g.beginPath(); g.ellipse(x, y, r, ry || r, 0, 0, 7); g.fill(); }
  function trait(g, pts, l, c) { g.strokeStyle = c; g.lineWidth = l; g.lineCap = g.lineJoin = 'round'; g.beginPath(); pts.forEach(function (p, i) { if (i) g.lineTo(p[0], p[1]); else g.moveTo(p[0], p[1]); }); g.stroke(); }

  function pied(g, p, an, q, ombre) {
    g.save(); g.translate(p[0], p[1]); g.rotate(an); var nu = /gi|abada|maillot/.test(q.tenue), c = nu ? q.peau : q.pieds; if (ombre) c = teinte(c, -0.16); var b = teinte(hex(c), -0.32);
    [[0.012, b], [0, c]].forEach(function (k) { var e = k[0]; g.fillStyle = k[1]; g.beginPath(); g.moveTo(-0.055 - e, -0.02); g.quadraticCurveTo(-0.07 - e, 0.05 + e, -0.03, 0.05 + e); g.lineTo(0.11, 0.05 + e); g.quadraticCurveTo(0.16 + e, 0.045 + e, 0.14 + e, 0.015 - e); g.quadraticCurveTo(0.09, -0.02 - e, 0.045 + e, -0.04 - e); g.closePath(); g.fill(); });
    if (q.tenue === 'patin') { trait(g, [[-0.05, 0.075], [0.13, 0.075], [0.155, 0.06]], 0.014, '#b9c6d8'); trait(g, [[-0.03, 0.05], [-0.03, 0.075]], 0.012, '#8b98ac'); trait(g, [[0.09, 0.05], [0.09, 0.075]], 0.012, '#8b98ac'); } else if (!nu) trait(g, [[-0.04, 0.052], [0.125, 0.05]], 0.016, '#fff');
    g.restore();
  }
  function main(g, p, q, ombre, poing) { var c = hex(q.gants || q.peau); if (ombre) c = hex(teinte(c, -0.16)); rond(g, p[0], p[1], 0.05 + (q.gants ? 0.016 : 0), teinte(c, -0.3)); rond(g, p[0], p[1], 0.04 + (q.gants ? 0.016 : 0), c); if (!poing) { rond(g, p[0] + 0.02, p[1] - 0.032, 0.02, c); } }

  function cheveuxArriere(g, q, f) {
    var c = q.cheveux; g.fillStyle = c;
    if (q.coiffe === 'queue') { g.beginPath(); g.moveTo(-0.1 - f, -0.1); g.quadraticCurveTo(-0.33 - f, -0.1, -0.27 - f, 0.17); g.quadraticCurveTo(-0.18 - f, 0.09, -0.1 - f, 0.02); g.fill(); rond(g, -0.145 - f * 0.6, -0.075, 0.028, '#e2574c'); }
    if (q.coiffe === 'afro') { [[0, -0.08, 0.215], [-0.15, 0, 0.12], [0.14, -0.02, 0.11], [-0.1, -0.17, 0.12], [0.1, -0.17, 0.12]].forEach(function (b) { rond(g, b[0] - f * 0.5, b[1], b[2], c); }); }
    if (q.coiffe === 'chignon') { rond(g, -0.03 - f, -0.2, 0.078, c); rond(g, -0.05 - f, -0.215, 0.03, teinte(c, 0.2)); }
    if (q.coiffe === 'tresses') { [-0.15, 0.1].forEach(function (x) { for (var i = 0; i < 5; i++) rond(g, x - f - i * 0.012, 0.03 + i * 0.047, 0.034 - i * 0.003, i % 2 ? teinte(c, 0.14) : c); rond(g, x - f - 0.06, 0.262, 0.02, i % 2 ? '#ffd23e' : q.haut); }); }
    if (q.coiffe === 'tresse') { for (var i = 0; i < 7; i++) rond(g, -0.13 - f - i * 0.013, 0.03 + i * 0.045, 0.042 - i * 0.003, i % 2 ? teinte(c, 0.14) : c); }
    if (q.coiffe === 'voile') { g.fillStyle = teinte(q.voile, -0.15); g.beginPath(); g.moveTo(-0.17, -0.05); g.quadraticCurveTo(-0.24 - f, 0.2, -0.1, 0.24); g.lineTo(0.1, 0.24); g.quadraticCurveTo(0.17, 0.12, 0.15, 0); g.fill(); }
  }
  function cheveuxAvant(g, q, f) {
    var c = q.cheveux, r = 0.168; g.fillStyle = c;
    function calotte(bas, frange, col) { g.fillStyle = col || c; g.beginPath(); g.arc(0, 0, r + 0.008, PI - bas, 2 * PI + bas); g.quadraticCurveTo(0.13 + f * 0.6, -frange, 0.02 + f, -frange - 0.02); g.quadraticCurveTo(-0.1 + f, -frange, -(r + 0.008) * Math.cos(bas), (r + 0.008) * Math.sin(bas)); g.fill(); g.strokeStyle = teinte(hex(col || c), 0.35); g.globalAlpha *= 0.55; g.lineWidth = 0.014; g.lineCap = 'round'; g.beginPath(); g.arc(0, 0, r * 0.82, -2.3, -1.5); g.stroke(); g.globalAlpha /= 0.55; }
    if (q.coiffe === 'bain') { calotte(0.02, 0.055, q.bonnet); g.fillStyle = '#23304f'; g.beginPath(); g.roundRect(-0.15, -0.085, 0.31, 0.028, 0.01); g.fill(); [[-0.055 + f, 0.042], [0.055 + f, 0.036]].forEach(function (y) { rond(g, y[0], -0.068, y[1], '#23304f', 0.034); rond(g, y[0], -0.068, y[1] - 0.009, '#7fd6f2', 0.024); }); return; }
    if (q.coiffe === 'bonnet') { calotte(0.02, 0.06, q.bonnet); g.fillStyle = '#fff'; g.beginPath(); g.roundRect(-0.18, -0.085, 0.36, 0.055, 0.027); g.fill(); rond(g, 0, -0.19, 0.045, '#fff'); return; }
    if (q.coiffe === 'voile') { g.strokeStyle = q.voile; g.lineWidth = 0.055; g.beginPath(); g.arc(-0.012, 0.005, r - 0.004, 0.5, 2 * PI - 0.05); g.stroke(); calotte(0.3, 0.1, q.voile); return; }
    if (q.coiffe === 'ras') { calotte(0.08, 0.1); return; }
    if (q.coiffe === 'boucles') { calotte(0.05, 0.085); [-0.15, -0.09, -0.02, 0.05, 0.11, 0.15].forEach(function (x, i) { rond(g, x, -0.09 - Math.sqrt(Math.max(0, 0.024 - x * x)) * 0.6, 0.052, i % 2 ? c : teinte(c, 0.12)); }); return; }
    if (q.coiffe === 'afro') { calotte(0.1, 0.1); return; }
    calotte(q.coiffe === 'court' ? 0.12 : 0.18, 0.07);
    if (q.coiffe === 'court') { g.fillStyle = c; g.beginPath(); g.moveTo(-0.06 + f, -0.15); g.quadraticCurveTo(0.03 + f, -0.03, 0.1 + f, -0.08); g.quadraticCurveTo(0.12, -0.14, 0.02, -0.16); g.fill(); }
  }
  function tete(g, q, o) {      // o : f (décalage du visage, 0 de face, négatif : on voit la nuque), humeur, t (temps, pour cligner)
    var f = o.f === undefined ? 0.035 : o.f, dos = o.dos, peau = q.peau, gr = g.createRadialGradient(-0.05, -0.06, 0.02, 0, 0, 0.2);
    cheveuxArriere(g, q, dos ? 0 : f); gr.addColorStop(0, teinte(peau, 0.18)); gr.addColorStop(0.65, peau); gr.addColorStop(1, teinte(peau, -0.16));
    rond(g, 0, 0, 0.177, teinte(peau, -0.34), 0.172); rond(g, 0, 0, 0.165, gr, 0.16);
    if (dos) { rond(g, 0, -0.005, 0.172, q.bonnet || q.voile || q.cheveux, 0.166); return; }
    if (q.coiffe !== 'voile') { rond(g, -0.155 + f * 0.4, 0.015, 0.032, teinte(peau, -0.12), 0.04); rond(g, -0.152 + f * 0.4, 0.015, 0.018, teinte(peau, -0.25), 0.024); }
    [-0.09, 0.09].forEach(function (x) { g.globalAlpha *= 0.45; rond(g, x + f, 0.055, 0.032, '#ff7d6b', 0.022); g.globalAlpha /= 0.45; });
    var ferme = o.humeur === 'joie' || (o.t !== undefined && (o.t % 3.7) < 0.12);
    [-0.055, 0.058].forEach(function (x) { x += f; if (ferme) { g.strokeStyle = '#2a1a22'; g.lineWidth = 0.013; g.lineCap = 'round'; g.beginPath(); g.arc(x, 0.018, 0.024, PI * 1.12, PI * 1.88); g.stroke(); } else { rond(g, x, 0.004, 0.0245, '#221823', 0.034); rond(g, x + 0.008, -0.01, 0.0095, '#fff'); rond(g, x - 0.007, 0.014, 0.005, 'rgba(255,255,255,.75)'); }
      if (q.coiffe !== 'bain') trait(g, [[x - 0.022, -0.05 - (o.humeur === 'oh' ? 0.014 : 0)], [x + 0.02, -0.053 - (o.humeur === 'oh' ? 0.014 : 0)]], 0.011, teinte(q.cheveux, 0.05)); });
    trait(g, [[f * 1.5 - 0.004, 0.036], [f * 1.5 + 0.007, 0.043]], 0.012, teinte(peau, -0.35)); g.lineCap = 'round';
    if (o.humeur === 'joie') { g.fillStyle = '#7c2430'; g.beginPath(); g.arc(f, 0.068, 0.038, 0, PI); g.fill(); rond(g, f, 0.096, 0.018, '#f48a8a', 0.009); } else if (o.humeur === 'oh') rond(g, f, 0.087, 0.016, '#7c2430', 0.021); else if (o.humeur === 'effort') trait(g, [[f - 0.028, 0.085], [f - 0.01, 0.079], [f + 0.01, 0.086], [f + 0.028, 0.08]], 0.011, '#7c2430'); else { g.strokeStyle = '#7c2430'; g.lineWidth = 0.012; g.beginPath(); g.arc(f, 0.06, 0.034, 0.35, PI - 0.35); g.stroke(); }
    cheveuxAvant(g, q, f);
  }

  var REPOS = { h: [0, 0.82], b: 0, t: 0, pA: [0.07, 0.05], pB: [-0.07, 0.05], aA: 0, aB: 0, mA: [0.16, 0.77], mB: [-0.14, 0.77] };
  /* pose : h bassin, b buste penché (radians, vers l'avant), t tête, pA pB chevilles (A : le côté près de nous), aA aB angle des pieds, mA mB mains, humeur, sens (1 : regarde à droite), f, dos, assis, cA cB sens du coude, gA gB sens du genou */
  function dessine(g, qui, pose) {
    var q = QUI[qui], p = {}, k; for (k in REPOS) p[k] = REPOS[k]; for (k in pose) p[k] = pose[k]; var L = q.large || 1;
    function P(v) { return [v[0], -v[1]]; } g.save(); g.scale(p.sens || 1, 1);
    var dir = [Math.sin(p.b), -Math.cos(p.b)], h = P(p.h), cou = plus(h, dir, BUSTE), ep = plus(h, dir, BUSTE - 0.045), n = [-dir[1], dir[0]], eA = plus(ep, n, 0.03), eB = plus(ep, n, -0.03 - (p.face || 0)), hA = plus(h, n, 0.035), hB = plus(h, n, -0.035);
    if (p.face) { eA = plus(ep, n, p.face); eB = plus(ep, n, -p.face); hA = plus(h, n, p.face * 0.55); hB = plus(h, n, -p.face * 0.55); }
    var gA = coude(hA, P(p.pA), CUISSE, JAMBE, p.gA || -1), gB = coude(hB, P(p.pB), CUISSE, JAMBE, p.gB || -1), cA = coude(eA, P(p.mA), BRAS, AVANT, p.cA || 1), cB = coude(eB, P(p.mB), BRAS, AVANT, p.cB || 1), ample = /gi|abada/.test(q.tenue);
    function jambe(ha, j, an, omb) {
      pied(g, j[1], an, q, omb); var ge = j[0], ch = j[1], mi = [(ge[0] + ch[0]) / 2, (ge[1] + ch[1]) / 2], bas = [ge[0] + (ch[0] - ge[0]) * 0.8, ge[1] + (ch[1] - ge[1]) * 0.8], hc = [ha[0] + (ge[0] - ha[0]) * 0.72, ha[1] + (ge[1] - ha[1]) * 0.72], hm = [ha[0] + (ge[0] - ha[0]) * 0.4, ha[1] + (ge[1] - ha[1]) * 0.4];
      if (ample || q.tenue === 'survet') { membre(g, [bas[0], bas[1]], mi, ch, [0.04, 0.04, 0.035], q.tenue === 'survet' ? q.bas : q.peau, omb); membre(g, ha, ge, bas, ample ? [0.1 * L, 0.085 * L, 0.078 * L] : [0.09, 0.07, 0.058], q.bas, omb); if (ample) trait(g, [[ge[0] - 0.03, ge[1] - 0.02], [ge[0] + 0.03, ge[1] + 0.015]], 0.008, teinte(hex(q.bas), -0.2)); return; }
      membre(g, ha, ge, ch, [0.08, 0.058, 0.042], q.tenue === 'patin' ? q.chausse : q.peau, omb);
      if (q.chausse && q.tenue !== 'patin') { membre(g, q.tenue === 'foot' ? [ge[0] + (ch[0] - ge[0]) * 0.2, ge[1] + (ch[1] - ge[1]) * 0.2] : bas, q.tenue === 'foot' ? mi : bas, ch, [0.052, 0.05, 0.046], q.chausse, omb); }
      if (q.tenue === 'patin') membre(g, bas, bas, ch, [0.052, 0.052, 0.05], q.pieds, omb);
      if (/foot|basket/.test(q.tenue)) membre(g, ha, hm, hc, [0.095, 0.09, 0.088], q.bas, omb); if (/course|^maillot$/.test(q.tenue)) membre(g, ha, ha, hm, [0.092, 0.092, 0.085], q.bas, omb);
    }
    function bras(e, j, omb) {
      var co = j[0], m = j[1], mm = [co[0] + (m[0] - co[0]) * 0.55, co[1] + (m[1] - co[1]) * 0.55], demi = [e[0] + (co[0] - e[0]) * 0.55, e[1] + (co[1] - e[1]) * 0.55];
      membre(g, e, co, m, [0.05, 0.042, 0.034], q.peau, omb);
      if (q.tenue === 'gi') membre(g, e, co, mm, [0.07 * L, 0.066 * L, 0.064 * L], q.haut, omb); else if (/abada|foot/.test(q.tenue)) membre(g, e, e, demi, [0.066, 0.066, 0.06], q.haut, omb); else if (/patin|survet/.test(q.tenue)) membre(g, e, co, m, [0.054, 0.046, 0.038], q.haut, omb);
      main(g, m, q, omb, p.poing);
    }
    var ombre = p.ombre !== 0; if (!p.brasDevant) bras(eB, cB, ombre && !p.face); jambe(hB, gB, p.aB, ombre && !p.face); if (p.siege) p.siege(g, 'arriere'); if (!p.jambeApres) jambe(hA, gA, p.aA, false);
    /* le buste */
    g.save(); g.translate(h[0], h[1]); g.rotate(p.b); var w = (p.face ? 0.13 : 0.112) * L, wb = w * 0.93, c = q.haut, nu = q.tenue === 'maillot' ? q.peau : c, gr = g.createLinearGradient(-w, 0, w, 0); gr.addColorStop(0, teinte(hex(nu), 0.12)); gr.addColorStop(0.6, nu); gr.addColorStop(1, teinte(hex(nu), -0.14));
    function tronc(e) { g.beginPath(); g.moveTo(-wb - e, 0.06 + e); g.quadraticCurveTo(-wb * 0.92 - e, -0.14, -w - e, -BUSTE + 0.06); g.quadraticCurveTo(-w * 0.9, -BUSTE - 0.015 - e, -0.04, -BUSTE - 0.018 - e); g.lineTo(0.04, -BUSTE - 0.018 - e); g.quadraticCurveTo(w * 0.9, -BUSTE - 0.015 - e, w + e, -BUSTE + 0.06); g.quadraticCurveTo(wb * 0.92 + e, -0.14, wb + e, 0.06 + e); g.quadraticCurveTo(0, 0.095 + e, -wb - e, 0.06 + e); g.closePath(); }
    g.fillStyle = teinte(hex(q.peau), -0.18); g.fillRect(-0.045, -BUSTE - 0.07, 0.09, 0.09); tronc(0.012); g.fillStyle = teinte(hex(nu), -0.32); g.fill(); tronc(0); g.fillStyle = gr; g.fill(); g.save(); g.clip();
    var dx = p.face ? 0 : 0.03;
    if (q.tenue === 'gi') { g.fillStyle = q.peau; g.beginPath(); g.moveTo(-0.045 + dx, -BUSTE - 0.03); g.lineTo(0.055 + dx, -BUSTE - 0.03); g.lineTo(0.012 + dx, -0.2); g.fill(); trait(g, [[-0.06 + dx, -BUSTE - 0.03], [0.02 + dx, -0.17], [0.07, 0.0]], 0.028, teinte(hex(c), -0.12)); trait(g, [[0.07 + dx, -BUSTE - 0.03], [0.0 + dx, -0.17], [-0.05, -0.05]], 0.028, teinte(hex(c), -0.06)); }
    if (/gi|abada/.test(q.tenue)) { if (q.tenue === 'abada') { g.fillStyle = q.bas; g.fillRect(-0.2, -0.03, 0.4, 0.2); } g.fillStyle = q.ceinture; g.fillRect(-0.3, -0.055, 0.6, q.tenue === 'gi' ? 0.05 : 0.03); g.fillStyle = teinte(hex(q.ceinture), -0.25); g.fillRect(-0.3, -0.012, 0.6, 0.008); }
    if (/foot|basket|course/.test(q.tenue)) { g.fillStyle = q.bas; g.fillRect(-0.2, 0.02, 0.4, 0.2); g.fillStyle = 'rgba(255,255,255,.85)'; if (q.tenue === 'course') { g.fillRect(-0.2, -0.2, 0.4, 0.035); g.fillStyle = q.bas; g.fillRect(-0.2, -0.165, 0.4, 0.03); } else if (!q.gants) { g.fillRect(-0.075 + dx, -0.24, 0.034, 0.12); g.fillStyle = 'rgba(0,0,0,.12)'; g.fillRect(-0.2, -0.0, 0.4, 0.02); } }
    if (q.tenue === 'survet') { trait(g, [[dx, -BUSTE], [dx, 0.08]], 0.012, 'rgba(255,255,255,.8)'); } if (q.tenue === 'patin') { g.globalAlpha *= 0.85; [[-0.05, -0.25], [0.02, -0.2], [0.07, -0.27], [-0.01, -0.12], [0.06, -0.1], [-0.06, -0.08]].forEach(function (s) { rond(g, s[0], s[1], 0.008, '#fff'); }); g.globalAlpha /= 0.85; } if (q.tenue === 'maillot') { g.fillStyle = q.bas; g.fillRect(-0.2, -0.03, 0.4, 0.2); }
    g.restore(); if (/gi|abada/.test(q.tenue)) { trait(g, [[0.045, -0.035], [0.075 + (p.vent || 0), 0.09]], 0.03, teinte(hex(q.ceinture), -0.1)); trait(g, [[0.045, -0.035], [0.015 + (p.vent || 0), 0.08]], 0.03, q.ceinture); rond(g, 0.045, -0.034, 0.024, teinte(hex(q.ceinture), 0.15)); }
    if (q.tenue === 'patin') { var v = 0.05 + (p.vole || 0) * 0.13; [[0.012, teinte(hex(c), -0.32)], [0, teinte(hex(c), 0.12)]].forEach(function (z) { g.fillStyle = z[1]; g.beginPath(); g.moveTo(-wb - z[0], -0.03); g.quadraticCurveTo(-wb - v, 0.05, -wb - v - 0.05 - z[0], 0.13 - (p.vole || 0) * 0.07 + z[0]); g.quadraticCurveTo(-0.05, 0.2 + z[0], 0, 0.15 + z[0]); g.quadraticCurveTo(0.05, 0.2 + z[0], wb + v + 0.05 + z[0], 0.13 - (p.vole || 0) * 0.07 + z[0]); g.quadraticCurveTo(wb + v, 0.05, wb + z[0], -0.03); g.closePath(); g.fill(); }); }
    g.restore();
    if (p.jambeApres) jambe(hA, gA, p.aA, false);
    if (p.siege) p.siege(g, 'avant'); if (p.brasDevant) bras(eB, cB, false);
    g.save(); var tp = plus(cou, dir, 0.185); g.translate(tp[0], tp[1]); g.rotate(p.b * 0.45 + p.t); tete(g, q, { f: p.f, dos: p.dos, humeur: p.humeur, t: p.temps }); g.restore();
    bras(eA, cA, false); g.restore();
    return { tete: [(p.sens || 1) * tp[0], tp[1]], mA: [(p.sens || 1) * cA[1][0], cA[1][1]], mB: [(p.sens || 1) * cB[1][0], cB[1][1]], ventre: [(p.sens || 1) * (h[0] + dir[0] * 0.1), h[1] + dir[1] * 0.1] };
  }

  /* le fauteuil de basket : roues penchées, main courante, petites roues, repose-pieds. a : l'angle des roues. */
  var ROUE = 0.31;
  function roue(g, a, x, clair) { g.save(); g.translate(x, -ROUE); g.strokeStyle = clair ? '#262b45' : '#171a2c'; g.lineWidth = 0.04; g.beginPath(); g.ellipse(0, 0, ROUE - 0.02, ROUE - 0.02, 0, 0, 7); g.stroke(); g.lineWidth = 0.007; g.strokeStyle = clair ? '#cfd8ea' : '#8b95ad'; for (var i = 0; i < 12; i++) { var b = a + i * PI / 6; g.beginPath(); g.moveTo(0.03 * Math.cos(b + 0.9), 0.03 * Math.sin(b + 0.9)); g.lineTo(0.275 * Math.cos(b), 0.275 * Math.sin(b)); g.stroke(); } if (clair) { g.lineWidth = 0.014; g.strokeStyle = '#eef3ff'; g.beginPath(); g.arc(0, 0, 0.235, 0, 7); g.stroke(); rond(g, 0, 0, 0.04, '#f47a2a'); rond(g, 0, 0, 0.018, '#fff'); rond(g, 0.2 * Math.cos(a), 0.2 * Math.sin(a), 0.022, '#ffd23e'); } g.restore(); }
  function fauteuil(g, qui, p) {      // p : a (angle des roues), main (où en est la poussée, 0 à 1), buste, balle, humeur, sens
    g.save(); g.scale(p.sens || 1, 1); var m = p.main || 0, an = -2.1 + m * 2, q = [0.02 + 0.24 * Math.cos(an), ROUE - 0.24 * Math.sin(an)]; roue(g, p.a, 0.05, false);
    trait(g, [[-0.2, -0.82], [-0.17, -0.42], [0.22, -0.44], [0.4, -0.13], [0.5, -0.12]], 0.035, '#c9462a'); trait(g, [[-0.15, -0.44], [0.34, -0.1]], 0.028, '#a53720'); rond(g, 0.33, -0.05, 0.05, '#1f2338'); rond(g, 0.33, -0.05, 0.02, '#cfd8ea'); rond(g, -0.36, -0.04, 0.035, '#1f2338'); trait(g, [[-0.16, -0.3], [-0.36, -0.05]], 0.022, '#a53720');
    var r = dessine(g, qui, { h: [-0.04, 0.53], b: (p.buste || 0) + 0.12, pA: [0.43, 0.17], pB: [0.4, 0.17], aA: 0, aB: 0, gA: -1, gB: -1, mA: p.mA || q, mB: p.mB || [q[0] + 0.05, q[1] + 0.02], cA: 1, cB: 1, humeur: p.humeur, temps: p.temps, poing: true, siege: function (h, ou) { if (ou === 'arriere') { h.fillStyle = '#2a3050'; h.beginPath(); h.roundRect(-0.2, -0.47, 0.44, 0.05, 0.02); h.fill(); } } });
    roue(g, p.a, 0.02, true); if (!p.mA) { g.save(); main(g, [q[0], -q[1]], QUI[qui], false, true); g.restore(); } g.restore(); return r;
  }
  function ballon(g, x, y, r, a, sorte) {
    g.save(); g.translate(x, y); g.rotate(a || 0); var c = sorte === 'basket' ? '#ec7a2c' : '#ffffff', gr = g.createRadialGradient(-r * 0.35, -r * 0.4, r * 0.1, 0, 0, r * 1.05); gr.addColorStop(0, sorte === 'basket' ? '#ffab62' : '#ffffff'); gr.addColorStop(0.7, c); gr.addColorStop(1, sorte === 'basket' ? '#b9531a' : '#bcc6da'); rond(g, 0, 0, r, gr); g.save(); g.beginPath(); g.arc(0, 0, r, 0, 7); g.clip();
    if (sorte === 'basket') { g.strokeStyle = '#5b2a12'; g.lineWidth = r * 0.09; g.beginPath(); g.moveTo(-r, 0); g.lineTo(r, 0); g.moveTo(0, -r); g.lineTo(0, r); g.stroke(); g.beginPath(); g.arc(-r * 1.25, 0, r * 0.85, 0, 7); g.stroke(); g.beginPath(); g.arc(r * 1.25, 0, r * 0.85, 0, 7); g.stroke(); }
    else { g.fillStyle = '#28304d'; [[0, 0, 0.36], [0.92, 0, 0.34], [-0.92, 0, 0.34], [0.3, 0.88, 0.34], [-0.7, 0.72, 0.3], [0.3, -0.88, 0.34], [-0.7, -0.72, 0.3]].forEach(function (b, j) { g.beginPath(); for (var i = 0; i < 5; i++) { var t = i * 1.2566 + j; g.lineTo(b[0] * r + b[2] * r * Math.cos(t), b[1] * r + b[2] * r * Math.sin(t)); } g.fill(); }); }
    g.restore(); g.restore(); g.strokeStyle = 'rgba(30,34,60,.45)'; g.lineWidth = r * 0.07; g.beginPath(); g.arc(x, y, r, 0, 7); g.stroke();
  }
  function ombre(g, x, y, l, a) { g.fillStyle = 'rgba(20,24,60,' + (a || 0.2) + ')'; g.beginPath(); g.ellipse(x, y, l, l * 0.16, 0, 0, 7); g.fill(); }
  R.Perso = { QUI: QUI, dessine: dessine, fauteuil: fauteuil, ballon: ballon, ombre: ombre, trait: trait, rond: rond, teinte: teinte, tete: tete, ROUE: ROUE };
})(window);
