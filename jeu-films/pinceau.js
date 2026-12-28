/* Le pinceau : ce que les films de sciences dessinent en direct (rien n'est téléchargé, sauf la Terre, voir globe.js).
 *   P.scene(c, o, function () { })   dessine dans les points du film : 1 = un point de « peint »
 *   P.fond(c, o, nom)                tout l'écran : couleurs, lueur, bords sombres, grain du papier
 *   P.pas(u, a, b)                   0 avant a, 1 après b, en douceur entre les deux
 *   P.image(c, nom, x, y, l, h, f)   un dessin gardé en mémoire : f(c) le peint une seule fois par finesse, dans un cadre l × h
 *   P.texte, P.fraction, P.bulle ; P.tarte, P.assiette, P.tete, P.oeuf, P.boite, P.renard, P.soleil, P.etoiles, P.paysage, P.planches…
 *   P.photo(c, id, x, y, l, h)       une vraie image (images.js), rognée pour remplir le cadre ; rend faux tant qu'elle n'est pas arrivée (P.charger(id, fini) la demande)
 * Un dessin ne calcule rien : les nombres et les angles viennent du film, et le vérificateur les refait. */
(function (racine) {
  'use strict';
  var DOC = typeof document !== 'undefined', garde = {}, ordre = [], TAU = Math.PI * 2, POLICE = '"Baloo 2", system-ui, sans-serif';
  function borne(x, a, b) { return Math.max(a, Math.min(b, x)); }
  function pas(u, a, b) { u = borne((u - a) / (b - a), 0, 1); return u * u * (3 - 2 * u); }
  function entre(a, b, u) { return a + (b - a) * u; }
  function alea(n) { var x = Math.sin(n * 127.1 + 11.7) * 43758.5453; return x - Math.floor(x); }
  function toile(l, h) { var k = document.createElement('canvas'); k.width = Math.max(1, Math.ceil(l)); k.height = Math.max(1, Math.ceil(h)); return k; }
  function ranger(cle, k) { garde[cle] = k; ordre.push(cle); if (ordre.length > 90) delete garde[ordre.shift()]; return k; }
  function scene(c, o, f) { var z = o.p(0, 0); c.save(); c.translate(z[0], z[1]); c.scale(o.k, o.k); P.k = o.k * (c.d || 1); f(); c.restore(); }
  function image(c, nom, x, y, l, h, f) {
    if (!DOC) { c.save(); c.translate(x, y); f(c); c.restore(); return; }
    var T = [0.35, 0.5, 0.75, 1, 1.5, 2, 3, 4], e = T[T.length - 1], i; for (i = 0; i < T.length; i++) if (T[i] >= P.k * 0.98) { e = T[i]; break; }
    var cle = nom + '@' + e, k = garde[cle]; if (!k) { k = toile(l * e, h * e); var d = k.getContext('2d'); d.scale(e, e); f(d); ranger(cle, k); } c.drawImage(k, x, y, l, h);
  }
  var vraies = {}; function charger(id, fini) { if (!DOC || !racine.Images || !racine.Images[id]) return null; var i = vraies[id]; if (!i) { i = vraies[id] = new Image(); i.decoding = 'async'; i.src = racine.Images.adresse(id); } if (fini) { if (i.complete && i.naturalWidth) fini(); else i.addEventListener('load', fini); } return i; }
  function photo(c, id, x, y, l, h) { var i = charger(id), z, w, v; if (!i || !i.complete || !i.naturalWidth) return false; z = Math.max(l / i.naturalWidth, h / i.naturalHeight); w = l / z; v = h / z; c.drawImage(i, (i.naturalWidth - w) / 2, (i.naturalHeight - v) / 2, w, v, x, y, l, h); return true; }
  function rond(c, x, y, l, h, r) { r = Math.min(r, l / 2, h / 2); c.beginPath(); c.moveTo(x + r, y); c.arcTo(x + l, y, x + l, y + h, r); c.arcTo(x + l, y + h, x, y + h, r); c.arcTo(x, y + h, x, y, r); c.arcTo(x, y, x + l, y, r); c.closePath(); }
  function disque(c, x, y, r, coul) { c.beginPath(); c.arc(x, y, Math.max(0, r), 0, TAU); if (coul) { c.fillStyle = coul; c.fill(); } }
  function ovale(c, x, y, a, b, coul, t) { c.beginPath(); c.ellipse(x, y, Math.max(0, a), Math.max(0, b), t || 0, 0, TAU); if (coul) { c.fillStyle = coul; c.fill(); } }
  function trait(c, pts, coul, ep, ferme) { c.strokeStyle = coul; c.lineWidth = ep; c.lineCap = c.lineJoin = 'round'; c.beginPath(); pts.forEach(function (p) { c.lineTo(p[0], p[1]); }); if (ferme) c.closePath(); c.stroke(); }
  function radial(c, x, y, r0, r1, l) { var g = c.createRadialGradient(x, y, r0, x, y, r1); l.forEach(function (q) { g.addColorStop(q[0], q[1]); }); return g; }
  function droit(c, x0, y0, x1, y1, l) { var g = c.createLinearGradient(x0, y0, x1, y1); l.forEach(function (q) { g.addColorStop(q[0], q[1]); }); return g; }
  function ombre(c, x, y, a, b, force) { c.save(); c.translate(x, y); c.scale(1, b / a); c.fillStyle = radial(c, 0, 0, 0, a, [[0, 'rgba(24,12,8,' + (force || 0.42) + ')'], [0.55, 'rgba(24,12,8,' + (force || 0.42) * 0.62 + ')'], [1, 'rgba(24,12,8,0)']]); c.beginPath(); c.arc(0, 0, a, 0, TAU); c.fill(); c.restore(); }

  /* ---------- les fonds ---------- */
  var FONDS = {      // haut, bas, lueur [x, y, rayon, couleur] en parts de l'écran, force du grain
    table: ['#7b4526', '#5b2f1b', [0.5, 0.4, 0.75, 'rgba(255,196,120,.42)'], 16], paille: ['#8a6434', '#5f401f', [0.5, 0.35, 0.8, 'rgba(255,226,150,.45)'], 18], espace: ['#0c1130', '#05060f', [0.2, 0.45, 0.9, 'rgba(66,74,170,.38)'], 9],
    salle: ['#2a1a34', '#140c1a', [0.5, 0.3, 0.8, 'rgba(170,110,190,.28)'], 10], atelier: ['#1f4a49', '#0f2527', [0.5, 0.35, 0.85, 'rgba(120,220,190,.28)'], 12], jour: ['#2f7fbe', '#a9d6ea', [0.75, 0.25, 0.7, 'rgba(255,250,225,.35)'], 7], scene: ['#3a2130', '#170c14', [0.5, 0.3, 0.8, 'rgba(232,120,90,.3)'], 10]
  };
  function fond(c, o, nom) {
    var F = FONDS[nom], L = 420, H = Math.round(borne(420 * o.h / o.l, 160, 900)), cle = 'fond ' + nom + H, k = garde[cle]; if (!DOC) { c.fillStyle = droit(c, 0, 0, 0, o.h, [[0, F[0]], [1, F[1]]]); c.fillRect(0, 0, o.l, o.h); return; }
    if (!k) {
      k = toile(L, H); var d = k.getContext('2d'), z = F[2], R = Math.hypot(L, H); d.fillStyle = droit(d, 0, 0, 0, H, [[0, F[0]], [1, F[1]]]); d.fillRect(0, 0, L, H); d.fillStyle = radial(d, L * z[0], H * z[1], 0, R * z[2] * 0.8, [[0, z[3]], [1, z[3].replace(/[\d.]+\)$/, '0)')]]); d.fillRect(0, 0, L, H); d.fillStyle = radial(d, L / 2, H * 0.45, R * 0.25, R * 0.68, [[0, 'rgba(8,4,8,0)'], [1, 'rgba(8,4,8,' + (nom === 'jour' ? 0.12 : 0.5) + ')']]); d.fillRect(0, 0, L, H);
      var i, x = d.getImageData(0, 0, L, H), q = x.data; for (i = 0; i < q.length; i += 4) { var n = (Math.random() - 0.5) * F[3]; q[i] += n; q[i + 1] += n; q[i + 2] += n; } d.putImageData(x, 0, 0); ranger(cle, k);
    } c.drawImage(k, 0, 0, o.l, o.h);
  }
  // tout ce qui ne bouge pas (le fond, le bois) : peint une fois à la taille exacte de l'écran, puis recopié d'un bloc tant que la caméra reste en place
  var pose = { cle: '', k: null, vu: '' };
  function decor(c, o, nom, f) {
    if (!DOC) return f(c);
    var d = c.d || 1, z = o.p(0, 0), cle = [nom, d.toFixed(3), o.l, o.h, o.k.toFixed(4), z[0].toFixed(1), z[1].toFixed(1)].join(' '); if (pose.vu !== cle) { pose.vu = cle; return f(c); }
    if (pose.cle !== cle) { if (!pose.k) pose.k = toile(1, 1); pose.k.width = Math.round(o.l * d); pose.k.height = Math.round(o.h * d); var q = pose.k.getContext('2d'); q.d = d; q.scale(pose.k.width / o.l, pose.k.height / o.h); f(q); pose.cle = cle; } c.drawImage(pose.k, 0, 0, o.l, o.h);
  }
  function planches(c, x, y, l, h, nom, teinte) {      // un plateau de bois : des planches, des veines, un bord éclairé
    image(c, 'planches ' + nom, x - 20, y - 20, l + 40, h + 40, function (d) {
      d.save(); if (DOC) { d.shadowColor = 'rgba(20,8,4,.6)'; d.shadowBlur = 16; d.shadowOffsetY = 8; } rond(d, 20, 20, l, h, 26); d.fillStyle = teinte[0]; d.fill(); d.restore(); d.save(); rond(d, 20, 20, l, h, 26); d.clip(); var n = Math.max(2, Math.round(h / 110)), i, j, p = h / n;
      for (i = 0; i < n; i++) { d.fillStyle = droit(d, 0, 20 + i * p, 0, 20 + i * p + p, [[0, teinte[1]], [0.12, teinte[0]], [1, teinte[2]]]); d.globalAlpha = 0.75 + 0.25 * alea(i + 3); d.fillRect(20, 20 + i * p, l, p); d.globalAlpha = 1; for (j = 0; j < 11; j++) { var yy = 24 + i * p + p * alea(i * 31 + j), a = l * alea(i * 17 + j * 3) * 0.6; d.strokeStyle = teinte[3]; d.globalAlpha = 0.1 + 0.2 * alea(j + i * 7); d.lineWidth = 1 + 2 * alea(j * 5 + i); d.beginPath(); d.moveTo(20 + a, yy); d.bezierCurveTo(20 + a + l * 0.2, yy + 7 * (alea(j) - 0.5), 20 + a + l * 0.35, yy + 9 * (alea(j + 9) - 0.5), 20 + a + l * (0.35 + 0.5 * alea(j + 2)), yy); d.stroke(); } d.globalAlpha = 0.5; d.fillStyle = teinte[3]; d.fillRect(20, 18 + i * p + p, l, 3); d.globalAlpha = 1; } d.restore(); d.strokeStyle = 'rgba(255,236,200,.35)'; d.lineWidth = 3; rond(d, 22, 22, l - 4, h - 4, 24); d.stroke();
    });
  }
  function etoiles(c, o, force) { var i, n = 90; c.save(); for (i = 0; i < n; i++) { var x = alea(i) * o.l, y = alea(i + 200) * o.h, r = 0.5 + 1.5 * alea(i + 400) * alea(i + 500); c.globalAlpha = (force === undefined ? 1 : force) * (0.35 + 0.55 * alea(i + 600)) * (o.fige ? 1 : 0.8 + 0.2 * Math.sin(o.t * (0.6 + 1.6 * alea(i + 700)) + i)); c.fillStyle = i % 7 ? '#fff' : '#ffe2b0'; c.beginPath(); c.arc(x, y, r, 0, TAU); c.fill(); } c.restore(); }

  /* ---------- les mots et les nombres ---------- */
  function texte(c, t, x, y, h, coul, q) { q = q || {}; c.save(); c.font = (q.gras || 800) + ' ' + h + 'px ' + POLICE; c.textAlign = q.a || 'center'; c.textBaseline = 'middle'; if (q.bord) { c.strokeStyle = q.bord; c.lineWidth = h * 0.2; c.lineJoin = 'round'; c.strokeText(t, x, y + h * 0.06); } c.fillStyle = coul; c.fillText(t, x, y + h * 0.06); c.restore(); }
  function fraction(c, a, b, x, y, h, coul, q) { q = q || {}; c.save(); texte(c, String(a), x, y - h * 0.5, h * 0.78, coul, q); var l = h * (0.3 + 0.16 * String(b).length); if (q.bord) trait(c, [[x - l, y], [x + l, y]], q.bord, h * 0.24); trait(c, [[x - l, y], [x + l, y]], q.barre || coul, h * 0.085); texte(c, String(b), x, y + h * 0.5, h * 0.78, q.bas || coul, q); c.restore(); }
  function etiquette(c, t, x, y, h, coul, papier) { c.save(); c.font = '800 ' + h + 'px ' + POLICE; var l = (DOC ? c.measureText(t).width : t.length * h * 0.5) + h * 1.1; c.fillStyle = 'rgba(20,10,8,.28)'; rond(c, x - l / 2, y - h * 0.78 + h * 0.12, l, h * 1.56, h * 0.6); c.fill(); c.fillStyle = papier || '#fff6e0'; rond(c, x - l / 2, y - h * 0.78, l, h * 1.56, h * 0.6); c.fill(); texte(c, t, x, y, h, coul || '#4a2412'); c.restore(); }

  /* ---------- la tarte : un vrai rond, coupé en vrais secteurs ---------- */
  function tarteEntiere(c, x, y, r) {
    image(c, 'tarte', x - r * 1.12, y - r * 1.12, r * 2.24, r * 2.24, function (d) {
      var R = r, i, j, n; d.translate(R * 1.12, R * 1.12); disque(d, 0, 0, R, radial(d, 0, 0, R * 0.6, R, [[0, '#e3a04c'], [0.8, '#d98e3a'], [1, '#a65a20']]));
      n = 40; for (i = 0; i < n; i++) { var a = i / n * TAU, p = R * 0.945; d.save(); d.translate(p * Math.cos(a), p * Math.sin(a)); d.rotate(a); ovale(d, 0, 0, R * 0.052, R * 0.072, droit(d, -R * 0.05, 0, R * 0.05, 0, [[0, '#f6cf83'], [0.55, '#e2a24c'], [1, '#b26a26']])); d.restore(); }
      disque(d, 0, 0, R * 0.885, radial(d, 0, 0, 0, R * 0.885, [[0, '#f6c65b'], [0.85, '#eeae44'], [1, '#c57a28']]));
      [[0.735, 24, 0.215, 0.118], [0.47, 16, 0.2, 0.112], [0.225, 8, 0.165, 0.1]].forEach(function (z, k) { for (j = 0; j < z[1]; j++) { var b = j / z[1] * TAU + k * 0.2, q = R * z[0]; d.save(); d.translate(q * Math.cos(b), q * Math.sin(b)); d.rotate(b + 0.5); d.beginPath(); d.ellipse(0, 0, R * z[2] * 0.78, R * z[3], 0, 0, TAU); d.fillStyle = 'rgba(140,74,16,.35)'; d.fill(); d.beginPath(); d.ellipse(-R * 0.008, -R * 0.012, R * z[2] * 0.76, R * z[3] * 0.94, 0, 0, TAU); d.fillStyle = droit(d, 0, -R * z[3], 0, R * z[3], [[0, '#fff2bd'], [0.55, '#fbdc83'], [1, '#eab04a']]); d.fill(); d.strokeStyle = 'rgba(190,96,34,.75)'; d.lineWidth = R * 0.012; d.beginPath(); d.ellipse(-R * 0.008, -R * 0.012, R * z[2] * 0.76, R * z[3] * 0.94, 0, 3.4, 6); d.stroke(); d.restore(); } });
      disque(d, 0, 0, R * 0.085, '#c43b2c'); disque(d, -R * 0.02, -R * 0.025, R * 0.03, '#ff9d8a'); d.globalAlpha = 0.24; ovale(d, -R * 0.3, -R * 0.42, R * 0.4, R * 0.16, '#fff', -0.6); d.globalAlpha = 1;
    });
  }
  // une part : de l'angle a0 à a1 (en tours, 0 en haut, dans le sens de l'horloge), écartée de e, à l'échelle z
  function part(c, x, y, r, a0, a1, e, q) {
    q = q || {}; var A = a0 * TAU - Math.PI / 2, B = a1 * TAU - Math.PI / 2, m = (A + B) / 2, z = q.z || 1; c.save(); c.translate(x + (e || 0) * Math.cos(m), y + (e || 0) * Math.sin(m)); if (q.tourne) c.rotate(q.tourne); c.scale(z, z);
    function secteur(d) { c.beginPath(); if (a1 - a0 < 0.9999) c.moveTo(0, d); c.arc(0, d, r, A, B); c.closePath(); } if (q.alpha !== undefined) c.globalAlpha = q.alpha;
    if (!q.plat) { secteur(r * 0.075); c.fillStyle = 'rgba(30,14,6,.35)'; c.fill(); secteur(r * 0.045); c.fillStyle = '#9c5a22'; c.fill(); } c.save(); secteur(0); c.clip(); tarteEntiere(c, 0, 0, r); c.restore(); if (a1 - a0 < 0.9999) { c.strokeStyle = 'rgba(255,240,200,.8)'; c.lineWidth = Math.max(1.5, r * 0.012); c.lineJoin = 'round'; c.beginPath(); c.moveTo(r * Math.cos(A), r * Math.sin(A)); c.lineTo(0, 0); c.lineTo(r * Math.cos(B), r * Math.sin(B)); c.stroke(); } if (q.dore) { secteur(0); c.strokeStyle = '#ffd873'; c.lineWidth = r * 0.035 * q.dore; c.stroke(); } c.restore();
  }
  function assiette(c, x, y, r, bord) { image(c, 'assiette' + bord, x - r * 1.2, y - r * 1.2, r * 2.4, r * 2.4, function (d) { var m = r * 1.2; ombre(d, m, m + r * 0.1, r * 1.1, r * 1.08, 0.5); disque(d, m, m, r, radial(d, m - r * 0.3, m - r * 0.3, 0, r * 1.4, [[0, '#fffdf6'], [1, '#e5dccb']])); d.strokeStyle = bord; d.lineWidth = r * 0.07; d.beginPath(); d.arc(m, m, r * 0.9, 0, TAU); d.stroke(); d.strokeStyle = 'rgba(120,96,70,.28)'; d.lineWidth = r * 0.02; d.beginPath(); d.arc(m, m, r * 0.68, 0, TAU); d.stroke(); }); }

  /* ---------- les amis : une tête ronde, chacun ses oreilles ---------- */
  var AMIS = { renard: ['#ee8434', '#fff3e0', '#7a3512'], ours: ['#a9744a', '#ecd2ac', '#5d3a20'], lapin: ['#e9e2dc', '#ffffff', '#a48d8a'], chat: ['#77809b', '#eceff7', '#3c4258'], souris: ['#b7a7b5', '#f5e8ee', '#6d5a6b'], herisson: ['#8a6448', '#f3d9b3', '#4d3222'], grenouille: ['#74b352', '#dcefb8', '#3b6b26'], panda: ['#f7f3ec', '#ffffff', '#33303a'] };
  function tete(c, qui, x, y, r, q) {
    q = q || {}; var A = AMIS[qui], cl = q.clin === undefined ? 0 : q.clin, h = q.joie === undefined ? 0.6 : q.joie; c.save(); c.translate(x, y); if (q.penche) c.rotate(q.penche);
    function deux(f) { [-1, 1].forEach(function (s) { c.save(); c.scale(s, 1); f(); c.restore(); }); }
    if (qui === 'herisson') { c.fillStyle = A[2]; c.beginPath(); for (var i = 0; i <= 26; i++) { var a = Math.PI * (1 + i / 26), p = i % 2 ? 1.34 : 1.06; c.lineTo(r * p * Math.cos(a), r * p * Math.sin(a) + r * 0.12); } c.lineTo(r, r * 0.4); c.lineTo(-r, r * 0.4); c.fill(); }
    deux(function () {
      if (qui === 'renard' || qui === 'chat') { c.fillStyle = A[0]; c.beginPath(); c.moveTo(r * 0.22, -r * 0.86); c.quadraticCurveTo(r * 0.66, -r * 1.62, r * 0.86, -r * 1.46); c.quadraticCurveTo(r * 1.08, -r * 1.02, r * 0.95, -r * 0.3); c.fill(); c.fillStyle = qui === 'renard' ? A[2] : '#f2b9bd'; c.beginPath(); c.moveTo(r * 0.46, -r * 0.92); c.quadraticCurveTo(r * 0.72, -r * 1.36, r * 0.8, -r * 1.28); c.quadraticCurveTo(r * 0.92, -r * 1, r * 0.84, -r * 0.62); c.fill(); }
      if (qui === 'lapin') { ovale(c, r * 0.4, -r * 1.42, r * 0.25, r * 0.74, A[0], 0.16); ovale(c, r * 0.41, -r * 1.38, r * 0.12, r * 0.54, '#f3b6bb', 0.16); }
      if (qui === 'ours' || qui === 'panda' || qui === 'souris') { var g = qui === 'souris' ? 0.56 : 0.36, u = qui === 'souris' ? 0.86 : 0.72; disque(c, r * u, -r * u * 0.95, r * g, qui === 'panda' ? A[2] : A[0]); if (qui !== 'panda') disque(c, r * u, -r * u * 0.92, r * g * 0.58, qui === 'souris' ? '#f3b6bb' : A[1]); }
      if (qui === 'grenouille') { disque(c, r * 0.5, -r * 0.82, r * 0.34, A[0]); }
    });
    ovale(c, 0, 0, r * 1.04, r * 0.96, qui === 'herisson' ? A[1] : radial(c, -r * 0.3, -r * 0.4, r * 0.1, r * 1.6, [[0, A[0]], [0.5, A[0]], [1, A[2]]]));
    if (qui === 'renard') { c.fillStyle = A[1]; deux(function () { c.beginPath(); c.moveTo(0, r * 0.94); c.quadraticCurveTo(r * 0.98, r * 0.8, r * 1.0, r * 0.02); c.quadraticCurveTo(r * 0.62, r * 0.1, 0, r * 0.3); c.fill(); }); } else if (qui === 'panda') deux(function () { ovale(c, r * 0.4, -r * 0.08, r * 0.23, r * 0.3, A[2], 0.45); }); else if (qui !== 'grenouille' && qui !== 'herisson') ovale(c, 0, r * 0.4, r * 0.5, r * 0.4, A[1]); if (qui === 'grenouille') ovale(c, 0, r * 0.45, r * 0.78, r * 0.42, A[1]);
    deux(function () { var ex = qui === 'grenouille' ? 0.5 : 0.4, ey = qui === 'grenouille' ? -0.82 : -0.06; if (qui === 'grenouille') disque(c, r * ex, r * ey, r * 0.24, '#fff'); if (cl > 0.5) { c.strokeStyle = qui === 'panda' ? '#fff' : '#2a1b1a'; c.lineWidth = r * 0.075; c.lineCap = 'round'; c.beginPath(); c.arc(r * ex, r * (ey + 0.05), r * 0.13, Math.PI * 1.1, Math.PI * 1.9); c.stroke(); } else { ovale(c, r * ex, r * ey, r * 0.115, r * 0.145, qui === 'panda' ? '#fff' : '#2a1b1a'); if (qui === 'panda') disque(c, r * ex, r * ey, r * 0.08, '#1c161c'); disque(c, r * ex - r * 0.04, r * (ey - 0.055), r * 0.042, '#fff'); } c.globalAlpha *= 0.42; ovale(c, r * 0.68, r * 0.3, r * 0.17, r * 0.11, '#ff7f73'); });
    if (qui !== 'grenouille') ovale(c, 0, r * 0.2, r * 0.13, r * 0.09, qui === 'lapin' ? '#e58a95' : '#2a1b1a'); c.strokeStyle = '#4a231c'; c.lineWidth = r * 0.06; c.lineCap = 'round'; if (q.oh) ovale(c, 0, r * 0.52, r * 0.12, r * 0.15, '#6d2a24'); else { c.beginPath(); c.moveTo(-r * 0.22, r * (0.46 - 0.1 * h + 0.06)); c.quadraticCurveTo(0, r * (0.46 + 0.22 * h), r * 0.22, r * (0.46 - 0.1 * h + 0.06)); c.stroke(); } c.restore();
  }
  // un renard de profil, tourné vers la droite (sens: 1) ou vers la gauche (-1) ; f, ses pas, en tours
  function renard(c, x, y, h, sens, f) {
    c.save(); c.translate(x, y); c.scale(sens * h / 100, h / 100); var b = Math.abs(Math.sin(f * TAU)) * 2.5, i; ombre(c, 0, 0, 62, 9, 0.4);
    function patte(px, ph, coul) { var a = Math.sin((f + ph) * TAU) * 0.55, l = Math.max(0, Math.cos((f + ph) * TAU)) * 6, kx = px + Math.sin(a) * 18, ky = -31 + Math.cos(a) * 15 - l * 0.4, ex = px + Math.sin(a) * 30, ey = -3 - l; c.strokeStyle = coul; c.lineWidth = 9; c.lineCap = c.lineJoin = 'round'; c.beginPath(); c.moveTo(px, -36 - b); c.lineTo(kx, ky); c.lineTo(ex, ey); c.stroke(); c.strokeStyle = '#4a2413'; c.lineWidth = 8; c.beginPath(); c.moveTo(ex - (ex - kx) * 0.3, ey - (ey - ky) * 0.3); c.lineTo(ex, ey); c.lineTo(ex + 5, ey); c.stroke(); }
    patte(24, 0.5, '#c4642a'); patte(-24, 0.02, '#c4642a'); c.translate(0, -b); c.save(); c.translate(-34, -48); c.rotate(-0.35 + Math.sin(f * TAU) * 0.12); c.fillStyle = droit(c, 0, 0, -66, 0, [[0, '#e8792e'], [0.68, '#f08c3c'], [0.7, '#fff3e0'], [1, '#fff3e0']]); c.beginPath(); c.moveTo(4, -6); c.bezierCurveTo(-24, -34, -56, -26, -68, -4); c.bezierCurveTo(-52, 10, -22, 16, 4, 8); c.fill(); c.restore();
    c.fillStyle = droit(c, 0, -66, 0, -26, [[0, '#f59442'], [0.7, '#e8792e'], [1, '#d3682a']]); c.beginPath(); c.moveTo(-40, -44); c.bezierCurveTo(-40, -66, -14, -62, 4, -62); c.bezierCurveTo(26, -64, 42, -60, 40, -42); c.bezierCurveTo(38, -26, 14, -30, -4, -29); c.bezierCurveTo(-24, -27, -40, -28, -40, -44); c.fill(); c.fillStyle = '#fff3e0'; c.beginPath(); c.moveTo(40, -56); c.quadraticCurveTo(46, -34, 26, -32); c.quadraticCurveTo(30, -46, 28, -56); c.fill();
    c.fillStyle = '#c4642a'; c.beginPath(); c.moveTo(30, -84); c.lineTo(28, -108); c.lineTo(44, -92); c.fill(); c.fillStyle = '#ee8434'; c.beginPath(); c.moveTo(24, -66); c.bezierCurveTo(22, -92, 44, -96, 56, -84); c.quadraticCurveTo(66, -74, 80, -68); c.quadraticCurveTo(76, -58, 58, -56); c.bezierCurveTo(42, -50, 26, -52, 24, -66); c.fill(); c.beginPath(); c.moveTo(34, -84); c.lineTo(38, -112); c.lineTo(54, -88); c.fill(); c.fillStyle = '#7a3512'; c.beginPath(); c.moveTo(39, -90); c.lineTo(41, -104); c.lineTo(49, -90); c.fill(); c.fillStyle = '#fff3e0'; c.beginPath(); c.moveTo(80, -68); c.quadraticCurveTo(76, -58, 58, -56); c.bezierCurveTo(48, -52, 40, -54, 38, -60); c.quadraticCurveTo(58, -58, 80, -68); c.fill(); disque(c, 80, -68, 4.4, '#2a1b1a'); ovale(c, 56, -76, 3.2, 4.2, '#2a1b1a'); disque(c, 57, -77.500, 1.2, '#fff');
    c.translate(0, b); patte(28, 0, '#e8792e'); patte(-20, 0.52, '#e8792e'); c.restore();
  }

  /* ---------- la ferme ---------- */
  function oeuf(c, x, y, r, n, t) { var C = [['#fff7ea', '#e7cfae'], ['#f7dcb9', '#cd9d6c'], ['#fbe8d2', '#dcb68c']][(n || 0) % 3]; c.save(); c.translate(x, y); if (t) c.rotate(t); ovale(c, r * 0.1, r * 0.2, r * 0.86, r * 1.04, 'rgba(40,20,8,.28)'); c.beginPath(); c.moveTo(0, -r * 1.12); c.bezierCurveTo(r * 0.62, -r * 1.12, r * 0.86, -r * 0.2, r * 0.84, r * 0.2); c.bezierCurveTo(r * 0.8, r * 0.78, r * 0.4, r, 0, r); c.bezierCurveTo(-r * 0.4, r, -r * 0.8, r * 0.78, -r * 0.84, r * 0.2); c.bezierCurveTo(-r * 0.86, -r * 0.2, -r * 0.62, -r * 1.12, 0, -r * 1.12); c.fillStyle = radial(c, -r * 0.26, -r * 0.34, r * 0.08, r * 1.5, [[0, '#fffefa'], [0.35, C[0]], [1, C[1]]]); c.fill(); c.restore(); }
  // une boîte de dix, vue de dessus : deux colonnes de cinq creux ; les places sont dans P.creux. ferme : 0 ouverte, 1 fermée
  function creux(i, r) { return [(i % 2 ? 1 : -1) * r * 1.12, (Math.floor(i / 2) - 2) * r * 2.42]; }
  function boite(c, x, y, r, n, ferme, q) {
    var L = r * 5, H = r * 13; q = q || {}; c.save(); c.translate(x, y); if (q.tourne) c.rotate(q.tourne); if (q.z) c.scale(q.z, q.z); ferme = ferme || 0;
    image(c, 'boite' + Math.round(r), -L * 0.6, -H * 0.55, L * 1.2, H * 1.1, function (d) { d.translate(L * 0.6, H * 0.55); if (DOC) { d.save(); d.shadowColor = 'rgba(30,14,4,.55)'; d.shadowBlur = r * 0.6; d.shadowOffsetY = r * 0.3; } d.fillStyle = droit(d, -L / 2, 0, L / 2, 0, [[0, '#8fa5a8'], [0.5, '#a9bcbd'], [1, '#7c9296']]); rond(d, -L / 2, -H / 2, L, H, r * 0.8); d.fill(); if (DOC) d.restore(); for (var i = 0; i < 10; i++) { var p = creux(i, r); disque(d, p[0], p[1], r * 1.06, radial(d, p[0] + r * 0.2, p[1] + r * 0.25, r * 0.1, r * 1.06, [[0, '#5c7074'], [0.8, '#4a5d61'], [1, '#6d8387']])); } d.strokeStyle = 'rgba(255,255,255,.3)'; d.lineWidth = r * 0.1; rond(d, -L / 2 + r * 0.12, -H / 2 + r * 0.12, L - r * 0.24, H - r * 0.24, r * 0.7); d.stroke(); });
    if (ferme < 1) for (var i = 0; i < n; i++) { var p = creux(i, r); oeuf(c, p[0], p[1], r * 0.86, i * 7 + 1); }
    if (ferme > 0) { c.save(); c.translate(-L / 2, 0); c.scale(ferme, 1); image(c, 'couvercle' + Math.round(r), 0, -H / 2, L, H, function (d) { d.fillStyle = droit(d, 0, 0, L, 0, [[0, '#b9cacb'], [0.5, '#d2dfdf'], [1, '#9db1b4']]); rond(d, 0, 0, L, H, r * 0.8); d.fill(); d.strokeStyle = 'rgba(70,96,100,.45)'; d.lineWidth = r * 0.12; rond(d, r * 0.4, r * 0.4, L - r * 0.8, H - r * 0.8, r * 0.5); d.stroke(); disque(d, L / 2, H / 2, r * 1.75, '#fff6e0'); d.strokeStyle = '#d9643a'; d.lineWidth = r * 0.16; d.stroke(); texte(d, '10', L / 2, H / 2, r * 2.1, '#a83c1c'); }); c.restore(); }
    c.restore();
  }

  function poule(c, x, y, h, sens, noire, t) {
    var A = noire ? ['#3d3a46', '#25222c', '#5b5768'] : ['#fffaf0', '#e4d6c0', '#ffffff'], b = Math.max(0, Math.sin((t || 0) * 1.7 + x)) * 5; c.save(); c.translate(x, y); c.scale(sens * h / 100, h / 100); ombre(c, 0, 2, 44, 9, 0.4); trait(c, [[-6, -22], [-8, 0], [0, 0]], '#e0952f', 5); trait(c, [[10, -22], [10, 0], [18, 0]], '#e0952f', 5);
    c.fillStyle = radial(c, -6, -56, 4, 56, [[0, A[2]], [0.5, A[0]], [1, A[1]]]); c.beginPath(); c.moveTo(20, -80); c.bezierCurveTo(16, -62, -6, -58, -22, -62); c.quadraticCurveTo(-40, -76, -50, -78); c.bezierCurveTo(-52, -40, -40, -18, -2, -18); c.bezierCurveTo(30, -18, 40, -40, 36, -78); c.closePath(); c.fill(); c.fillStyle = A[1]; c.globalAlpha = 0.7; c.beginPath(); c.moveTo(12, -48); c.bezierCurveTo(-2, -56, -22, -50, -32, -38); c.bezierCurveTo(-18, -26, 6, -28, 12, -48); c.fill(); c.globalAlpha = 1;
    c.translate(28 + b * 0.5, -82 + b); c.fillStyle = '#d8402f'; [-7, 0, 7].forEach(function (q) { disque(c, q, -13 - (q ? 0 : 3), 5.500); c.fill(); }); disque(c, 0, 0, 14, A[0]); c.fillStyle = '#f0a430'; c.beginPath(); c.moveTo(12, -4); c.lineTo(26, 1); c.lineTo(12, 6); c.fill(); ovale(c, 14, 10, 3.500, 6, '#d8402f'); disque(c, 5, -3, 2.600, noire ? '#fff' : '#2a1b1a'); if (noire) disque(c, 5.500, -3, 1.300, '#1b1118'); c.restore();
  }

  /* ---------- le ciel et la campagne ---------- */
  function soleil(c, x, y, r, t, doux) { c.save(); c.fillStyle = radial(c, x, y, r * 0.7, r * 3.2, [[0, 'rgba(255,214,110,.75)'], [0.35, 'rgba(255,170,70,.28)'], [1, 'rgba(255,150,60,0)']]); c.beginPath(); c.arc(x, y, r * 3.2, 0, TAU); c.fill(); if (!doux) { c.globalAlpha = 0.5; c.fillStyle = '#ffd873'; for (var i = 0; i < 16; i++) { var a = i / 16 * TAU + t * 0.05, l = r * (1.42 + 0.12 * Math.sin(t * 1.4 + i * 2.1)); c.beginPath(); c.moveTo(x + r * 1.12 * Math.cos(a - 0.07), y + r * 1.12 * Math.sin(a - 0.07)); c.lineTo(x + l * Math.cos(a), y + l * Math.sin(a)); c.lineTo(x + r * 1.12 * Math.cos(a + 0.07), y + r * 1.12 * Math.sin(a + 0.07)); c.fill(); } c.globalAlpha = 1; } disque(c, x, y, r, radial(c, x - r * 0.25, y - r * 0.25, r * 0.1, r * 1.1, [[0, '#fffbe2'], [0.6, '#ffe07a'], [1, '#ffb13d']])); c.restore(); }
  function mele(a, b, u) { function n(h) { if (h[0] === 'r') return h.match(/\d+/g).map(Number); return [1, 3, 5].map(function (i) { return parseInt(h.substr(i, 2), 16); }); } var x = n(a), y = n(b); return 'rgb(' + x.map(function (v, i) { return Math.round(v + (y[i] - v) * borne(u, 0, 1)); }).join() + ')'; }
  // le ciel selon la hauteur du Soleil h, de -1 (minuit) à 1 (midi)
  function ciel(h) { var j = pas(h, -0.12, 0.35), n = 1 - pas(h, -0.35, 0.02), s = Math.max(0, 1 - Math.abs(h - 0.02) / 0.3); return { haut: mele(mele('#3a4a86', '#4aa6dc', j), '#070b22', n), bas: mele(mele('#f08a4c', '#cdeaf2', j), '#1c2450', n), jour: j, nuit: n, soir: s }; }
  function paysage(c, x, y, l, h, ha, sx, t, q) {      // un petit pays dans un rectangle : collines, maison, arbres ; ha : la hauteur du Soleil ; sx : sa place, de -1 (est, à gauche) à 1 (ouest)
    q = q || {}; var K = ciel(ha), i, sol = y + h * 0.7, ls = Math.min(l, h * 1.5); c.fillStyle = droit(c, 0, y, 0, sol, [[0, K.haut], [1, K.bas]]); c.fillRect(x, y, l, h);
    if (K.nuit > 0) for (i = 0; i < 34; i++) { c.globalAlpha = K.nuit * (0.4 + 0.6 * alea(i + 60)); disque(c, x + l * alea(i + 5), y + h * 0.6 * alea(i + 35), h * 0.0045 * (0.6 + alea(i + 90)), '#fff'); } c.globalAlpha = 1;
    var py = sol - ha * h * 0.56, px = x + l / 2 + sx * ls * 0.44; if (ha > -0.35) soleil(c, px, py, h * 0.062, t || 0, true);
    function vert(a, b) { return mele(mele(mele(b, a, 0.35 + 0.65 * K.jour), '#0d1430', K.nuit * 0.72), '#f2f7fb', blanc * (q.neige || 0)); } var blanc = 0.82;
    c.fillStyle = vert('#9cc58c', '#6f7f7c'); c.beginPath(); c.moveTo(x, y + h); c.lineTo(x, sol + h * 0.02); c.bezierCurveTo(x + l * 0.2, sol - h * 0.14, x + l * 0.35, sol - h * 0.06, x + l * 0.52, sol + h * 0.01); c.bezierCurveTo(x + l * 0.7, sol - h * 0.13, x + l * 0.85, sol - h * 0.1, x + l, sol); c.lineTo(x + l, y + h); c.fill();
    c.fillStyle = droit(c, 0, sol, 0, y + h, [[0, vert('#7fb655', '#7a7a4c')], [1, vert('#4e8a3a', '#4b5a34')]]); c.beginPath(); c.moveTo(x, y + h); c.lineTo(x, sol + h * 0.1); c.quadraticCurveTo(x + l * 0.5, sol - h * 0.06, x + l, sol + h * 0.12); c.lineTo(x + l, y + h); c.fill();
    blanc = 0; var mx = x + l * 0.5, my = sol + h * 0.12, u = h * 0.0032; c.save(); c.translate(mx, my); c.scale(u, u); [[-88, 8, 1], [84, 14, 0.84]].forEach(function (a, i) { c.fillStyle = vert('#7a4f2c', '#4c3424'); c.fillRect(a[0] - 4 * a[2], a[1] - 30 * a[2], 8 * a[2], 32 * a[2]); disque(c, a[0], a[1] - 48 * a[2], 27 * a[2], mele(vert(i ? '#e08a3a' : '#5da044', '#4c6334'), '#e4eef4', 0.8 * (q.neige || 0))); disque(c, a[0] - 15 * a[2], a[1] - 36 * a[2], 18 * a[2], mele(vert(i ? '#d07a30' : '#4f913b', '#42582e'), '#d3e1ea', 0.8 * (q.neige || 0))); });
    c.fillStyle = vert('#fff1d8', '#caa98a'); c.fillRect(-36, -42, 72, 46); c.fillStyle = vert('#d9543a', '#8f3c33'); c.beginPath(); c.moveTo(-46, -40); c.lineTo(0, -80); c.lineTo(46, -40); c.fill(); c.fillStyle = vert('#8a5a34', '#57382a'); c.fillRect(-9, -20, 18, 24); c.fillStyle = K.nuit > 0.3 || K.soir > 0.5 ? '#ffd873' : vert('#9fd6ea', '#7f8ba0'); [-25, 13].forEach(function (f) { c.fillRect(f, -32, 13, 13); }); if (q.neige) { c.fillStyle = 'rgba(255,255,255,' + 0.95 * q.neige + ')'; c.beginPath(); c.moveTo(-49, -38); c.lineTo(0, -83); c.lineTo(49, -38); c.lineTo(38, -40); c.quadraticCurveTo(0, -66, -38, -40); c.fill(); } c.restore();
    if (q.neige) { c.globalAlpha = q.neige; for (i = 0; i < 40; i++) disque(c, x + l * ((alea(i) + (t || 0) * 0.02 * (0.5 + alea(i + 3))) % 1), y + h * ((alea(i + 50) + (t || 0) * 0.06 * (0.6 + alea(i + 7))) % 1), h * 0.006 * (0.6 + alea(i + 9)), '#fff'); c.globalAlpha = 1; }
  }
  var P = { k: 1, photo: photo, charger: charger, TAU: TAU, borne: borne, pas: pas, entre: entre, alea: alea, scene: scene, image: image, rond: rond, disque: disque, ovale: ovale, trait: trait, radial: radial, droit: droit, ombre: ombre, fond: fond, decor: decor, planches: planches, etoiles: etoiles, texte: texte, fraction: fraction, etiquette: etiquette, tarte: tarteEntiere, part: part, assiette: assiette, tete: tete, renard: renard, oeuf: oeuf, creux: creux, boite: boite, poule: poule, soleil: soleil, ciel: ciel, paysage: paysage, mele: mele, AMIS: AMIS };
  if (typeof module !== 'undefined') module.exports = P; else racine.Pinceau = P;
})(typeof window === 'undefined' ? this : window);
