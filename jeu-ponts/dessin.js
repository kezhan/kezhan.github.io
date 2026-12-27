// Les bâtisseurs de ponts : tout ce qui se dessine (canvas 2D). Un univers de papier découpé au bord d'une rivière :
// des aplats francs, une ombre douce sous chaque feuille de papier, du bois, du corail et du jaune de chantier.
(function () {
  'use strict';
  var P = window.Physique, TAU = Math.PI * 2;
  var C = {
    encre: '#2b2540', ciel1: '#bfe9e4', ciel2: '#fff3d8', soleil: '#ffd166', nuage: '#ffffff',
    col1: '#bfe3c2', col2: '#8fd0a8', col3: '#58b58e', herbe: '#7cc86b', herbeF: '#55a85a',
    terre: '#e6a465', terre2: '#d48a4e', terre3: '#b96f3f', roche: '#8d8aa3', roche2: '#6f6c88',
    eau1: '#49bcd0', eau2: '#2e9dbd', eau3: '#1f7fa6', ecume: '#e9fbff',
    bois: '#d39a58', bois2: '#b07a3c', bois3: '#7d5126', corail: '#ff6b5a', jaune: '#ffc93c', menthe: '#3fbf9f', violet: '#8b7bd8'
  };
  var D = { C: C };

  function rr(c, x, y, w, h, r) {
    r = Math.min(r, w / 2, h / 2); c.beginPath(); c.moveTo(x + r, y); c.lineTo(x + w - r, y); c.quadraticCurveTo(x + w, y, x + w, y + r);
    c.lineTo(x + w, y + h - r); c.quadraticCurveTo(x + w, y + h, x + w - r, y + h); c.lineTo(x + r, y + h); c.quadraticCurveTo(x, y + h, x, y + h - r);
    c.lineTo(x, y + r); c.quadraticCurveTo(x, y, x + r, y); c.closePath();
  }
  D.rr = rr;
  function ell(c, x, y, rx, ry, rot) { c.beginPath(); c.ellipse(x, y, rx, ry, rot || 0, 0, TAU); }
  function ombre(c, on) { c.shadowColor = on ? 'rgba(43,37,64,.28)' : 'transparent'; c.shadowBlur = on ? 10 : 0; c.shadowOffsetY = on ? 4 : 0; }
  function alea(g) { var s = Math.sin(g * 127.1) * 43758.5453; return s - Math.floor(s); }
  D.alea = alea;
  // couleur d'effort : du vert au jaune puis au rouge
  D.couleurEffort = function (e) {
    e = Math.max(0, Math.min(1, e));
    var h = e < 0.5 ? 135 - e * 2 * 85 : 50 - (e - 0.5) * 2 * 48;
    return 'hsl(' + h.toFixed(0) + ',' + (72 + e * 18).toFixed(0) + '%,' + (52 - e * 4).toFixed(0) + '%)';
  };

  // ---------- le décor fixe (ciel, soleil, collines, falaises), dessiné une fois par chantier ----------
  D.fond = function (c, V, sc) {
    var g = c.createLinearGradient(0, V.haut, 0, P.EAU); g.addColorStop(0, C.ciel1); g.addColorStop(1, C.ciel2);
    c.fillStyle = g; c.fillRect(V.gauche, V.haut, V.droite - V.gauche, P.H - V.haut);
    // soleil de papier
    var sx = Math.min(960, V.droite - 90), sy = V.droite < 1000 ? 150 : 120, i, x;
    c.save(); c.translate(sx, sy); c.fillStyle = 'rgba(255,209,102,.28)';
    for (i = 0; i < 12; i++) { c.rotate(TAU / 12); c.beginPath(); c.moveTo(-13, -62); c.lineTo(0, -104); c.lineTo(13, -62); c.fill(); }
    c.restore(); ombre(c, true); c.fillStyle = C.soleil; ell(c, sx, sy, 54, 54); c.fill(); ombre(c, false);
    c.fillStyle = '#ffe29a'; ell(c, sx - 10, sy - 12, 34, 30); c.fill();
    // trois rangs de collines
    function colline(base, amp, per, dec, coul) {
      ombre(c, true); c.fillStyle = coul; c.beginPath(); c.moveTo(V.gauche - 20, P.H);
      for (x = V.gauche - 20; x <= V.droite + 20; x += 20) c.lineTo(x, base - amp * (0.5 + 0.5 * Math.sin(x / per + dec)) - amp * 0.35 * Math.sin(x / (per * 0.37) + dec * 2));
      c.lineTo(V.droite + 20, P.H); c.fill(); ombre(c, false);
    }
    colline(330, 90, 210, 0.6, C.col1); colline(372, 70, 150, 2.4, C.col2);
    // sapins lointains
    for (i = 0; i < 26; i++) { x = V.gauche + (i + alea(i)) * (V.droite - V.gauche) / 26; D.sapin(c, x, 372 - 30 * (0.5 + 0.5 * Math.sin(x / 150 + 2.4)) + 16, 0.38 + alea(i + 9) * 0.25, '#6fc09a'); }
    colline(420, 46, 120, 4.1, C.col3);
    if (sc.gorge) D.gorge(c, sc.gorge[0], sc.gorge[1]);
    D.falaise(c, V, sc.xG, -1); D.falaise(c, V, sc.xD, 1);
    (sc.arbres || []).forEach(function (a) { if (a.sapin) D.sapin(c, a.x, P.SOL + 2, a.k, C.herbeF, true); else D.arbre(c, a.x, P.SOL + 2, a.k, a.coul); });
    if (sc.maison) D.maison(c, sc.maison, P.SOL);
  };
  D.gorge = function (c, xG, xD) {      // la paroi du fond, dans l'ombre
    var g = c.createLinearGradient(0, P.SOL, 0, P.EAU); g.addColorStop(0, '#c98f63'); g.addColorStop(1, '#8a6a6e');
    c.fillStyle = g; c.fillRect(xG - 30, P.SOL + 4, xD - xG + 60, P.H - P.SOL);
    c.fillStyle = 'rgba(43,37,64,.10)';
    for (var i = 0; i < 4; i++) { c.beginPath(); c.moveTo(xG - 30, P.SOL + 30 + i * 40); for (var x = xG - 30; x <= xD + 30; x += 30) c.lineTo(x, P.SOL + 30 + i * 40 + 7 * Math.sin(x / 50 + i * 1.7)); c.lineTo(xD + 30, P.SOL + 52 + i * 40); c.lineTo(xG - 30, P.SOL + 48 + i * 40); c.fill(); }
  };
  D.sapin = function (c, x, y, k, coul, tronc) {
    c.save(); c.translate(x, y); c.scale(k, k);
    if (tronc) { c.fillStyle = C.bois3; c.fillRect(-5, -16, 10, 18); ombre(c, true); }
    c.fillStyle = coul;
    for (var i = 0; i < 3; i++) { c.beginPath(); c.moveTo(-30 + i * 6, -14 - i * 26); c.lineTo(0, -62 - i * 26); c.lineTo(30 - i * 6, -14 - i * 26); c.closePath(); c.fill(); }
    ombre(c, false); c.restore();
  };
  D.arbre = function (c, x, y, k, coul) {
    c.save(); c.translate(x, y); c.scale(k, k); c.fillStyle = C.bois3; rr(c, -6, -50, 12, 52, 4); c.fill();
    ombre(c, true); c.fillStyle = coul || '#4fae7a'; ell(c, 0, -78, 40, 38); c.fill(); ombre(c, false);
    c.fillStyle = 'rgba(255,255,255,.18)'; ell(c, -10, -90, 20, 16); c.fill();
    c.fillStyle = C.corail; [[-16, -70], [12, -92], [18, -64]].forEach(function (p) { ell(c, p[0], p[1], 4, 4); c.fill(); });
    c.restore();
  };
  D.maison = function (c, x, y) {
    c.save(); c.translate(x, y); ombre(c, true);
    c.fillStyle = '#fff3d8'; rr(c, -36, -52, 72, 54, 6); c.fill();
    c.fillStyle = C.corail; c.beginPath(); c.moveTo(-48, -48); c.lineTo(0, -92); c.lineTo(48, -48); c.closePath(); c.fill(); ombre(c, false);
    c.fillStyle = C.bois2; rr(c, -11, -30, 22, 32, 10); c.fill(); c.fillStyle = C.jaune; ell(c, 5, -13, 2.4, 2.4); c.fill();
    c.fillStyle = '#9adbe6'; ell(c, 22, -30, 8, 8); c.fill(); ell(c, -23, -30, 8, 8); c.fill();
    c.fillStyle = '#fff'; rr(c, 20, -106, 10, 24, 2); c.fill();
    c.restore();
  };
  D.paroi = function (bord, cote, y) { return bord - cote * (3 + 5 * Math.sin(y / 23 + bord)) - cote * (y - P.SOL) * 0.05; };
  D.falaise = function (c, V, bord, cote) {
    var loin = cote < 0 ? V.gauche - 40 : V.droite + 40, i, y;
    ombre(c, true); c.fillStyle = C.terre; c.beginPath(); c.moveTo(loin, P.SOL + 6); c.lineTo(bord, P.SOL + 6);
    for (y = P.SOL + 6; y <= P.H; y += 26) c.lineTo(D.paroi(bord, cote, y), y);
    c.lineTo(bord - cote * 18, P.H + 20); c.lineTo(loin, P.H + 20); c.closePath(); c.fill(); ombre(c, false);
    c.save(); c.clip();
    c.fillStyle = C.terre2; for (i = 0; i < Math.max(3, (P.H - P.SOL) / 78); i++) { y = P.SOL + 62 + i * 78; c.beginPath(); c.moveTo(loin, y);
      for (var x = Math.min(loin, bord); x <= Math.max(loin, bord) + 40; x += 40) c.lineTo(x, y + 10 * Math.sin(x / 70 + i * 2)); c.lineTo(Math.max(loin, bord) + 40, y + 34); c.lineTo(Math.min(loin, bord), y + 30); c.closePath(); c.fill(); c.fillStyle = i ? C.terre3 : C.terre2; }
    c.fillStyle = 'rgba(255,255,255,.25)';
    for (i = 0; i < 9 * Math.max(1, (P.H - P.SOL) / 320); i++) { ell(c, bord + cote * (40 + alea(i + bord) * 320), P.SOL + 40 + alea(i * 3 + bord) * Math.max(250, P.H - P.SOL - 70), 9 + alea(i) * 8, 5, 0.2); c.fill(); }
    if (P.H > 860) D.enfouis(c, bord, cote);
    c.restore();
    // le chapeau d'herbe, festonné
    ombre(c, true); c.fillStyle = C.herbe; c.beginPath(); c.moveTo(loin, P.SOL); c.lineTo(bord - cote * 3, P.SOL);
    c.quadraticCurveTo(bord - cote * 9, P.SOL + 10, bord - cote * 2, P.SOL + 20);
    var n = Math.ceil(Math.abs(loin - bord) / 34);
    for (i = 0; i < n; i++) { var xa = bord + cote * i * 34, xb = bord + cote * (i + 1) * 34; c.quadraticCurveTo((xa + xb) / 2, P.SOL + 34, xb, P.SOL + 18); }
    c.lineTo(loin, P.SOL); c.closePath(); c.fill(); ombre(c, false);
    c.fillStyle = C.herbeF; for (i = 0; i < 14; i++) { var hx = bord + cote * (16 + i * 53 + alea(i + bord) * 20); c.beginPath(); c.moveTo(hx - 5, P.SOL + 1); c.lineTo(hx - 2, P.SOL - 9); c.lineTo(hx, P.SOL + 1); c.lineTo(hx + 3, P.SOL - 12); c.lineTo(hx + 6, P.SOL + 1); c.fill(); }
    [C.corail, '#fff', C.jaune, C.violet].forEach(function (f, k) { var fx = bord + cote * (70 + k * 97 + alea(k + bord * 2) * 40); c.fillStyle = f; ell(c, fx, P.SOL - 4, 4.5, 4.5); c.fill(); c.fillStyle = C.jaune === f ? '#fff' : C.jaune; ell(c, fx, P.SOL - 4, 1.8, 1.8); c.fill(); });
  };
  // ce que la terre cache, quand on voit profond : un coquillage d'autrefois, des cristaux, un os
  D.enfouis = function (c, bord, cote) {
    var h = P.H - P.SOL, i, a, x = bord + cote * 92;
    c.strokeStyle = '#ffe9d0'; c.lineCap = 'round'; c.lineWidth = 7; c.beginPath(); for (i = 0; i <= 40; i++) { a = i / 40 * TAU * 2.2; c.lineTo(x + Math.cos(a) * (3 + i * 0.75), P.SOL + h * (cote < 0 ? 0.42 : 0.66) + Math.sin(a) * (3 + i * 0.75)); } c.stroke();
    var y = P.SOL + h * (cote < 0 ? 0.68 : 0.42); [[-22, 40, '#8b7bd8'], [0, 62, '#b3a6f0'], [22, 34, '#6fc9e0']].forEach(function (k) { c.fillStyle = k[2]; c.beginPath(); c.moveTo(x + k[0] - 11, y); c.lineTo(x + k[0] - 9, y - k[1] * 0.7); c.lineTo(x + k[0], y - k[1]); c.lineTo(x + k[0] + 9, y - k[1] * 0.7); c.lineTo(x + k[0] + 11, y); c.closePath(); c.fill(); });
    y = P.SOL + h * 0.84; c.lineWidth = 11; c.beginPath(); c.moveTo(x - 24, y + 8); c.lineTo(x + 24, y - 8); c.stroke(); c.fillStyle = '#ffe9d0'; [[-26, 0], [-20, 15], [20, -15], [26, 0]].forEach(function (q) { ell(c, x + q[0], y + q[1], 9, 9); c.fill(); });
  };
  D.rocher = function (c, x, haut, l) {      // un rocher qui sort de l'eau, sommet plat à la hauteur « haut »
    ombre(c, true); c.fillStyle = C.roche; c.beginPath(); c.moveTo(x - l / 2, haut + 4); c.quadraticCurveTo(x - l / 2, haut, x - l / 2 + 8, haut);
    c.lineTo(x + l / 2 - 8, haut); c.quadraticCurveTo(x + l / 2, haut, x + l / 2 + 2, haut + 6);
    c.lineTo(x + l / 2 + 26, P.H); c.lineTo(x - l / 2 - 26, P.H); c.closePath(); c.fill(); ombre(c, false);
    c.fillStyle = C.roche2; c.beginPath(); c.moveTo(x + l * 0.1, haut + 14); c.lineTo(x + l / 2 + 4, haut + 24); c.lineTo(x + l / 2 + 26, P.H); c.lineTo(x + l * 0.22, P.H); c.closePath(); c.fill();
    c.fillStyle = 'rgba(255,255,255,.22)'; rr(c, x - l / 2 + 10, haut + 5, l * 0.42, 6, 3); c.fill();
  };

  // ---------- ce qui bouge dans le décor ----------
  D.nuages = function (c, V, t) {
    c.fillStyle = C.nuage;
    for (var i = 0; i < 5; i++) {
      var larg = V.droite - V.gauche + 300, x = V.gauche - 150 + ((i * 290 + t * (7 + i * 2)) % larg + larg) % larg, y = 70 + (i * 53) % 120 + (V.haut < -60 ? -40 * (i % 2) : 0), k = 0.7 + (i % 3) * 0.2;
      c.globalAlpha = 0.9; rr(c, x - 60 * k, y - 4 * k, 120 * k, 26 * k, 13 * k); c.fill(); ell(c, x - 18 * k, y - 6 * k, 26 * k, 22 * k); c.fill(); ell(c, x + 20 * k, y - 2 * k, 20 * k, 16 * k); c.fill();
    }
    c.globalAlpha = 1;
  };
  D.eau = function (c, V, t) {
    var g = c.createLinearGradient(0, P.EAU, 0, P.H); g.addColorStop(0, C.eau1); g.addColorStop(1, C.eau3);
    c.fillStyle = g; c.beginPath(); c.moveTo(V.gauche, P.H);
    for (var x = V.gauche; x <= V.droite + 16; x += 16) c.lineTo(x, P.EAU + 3 * Math.sin(x / 46 + t * 1.6));
    c.lineTo(V.droite + 16, P.H); c.fill();
  };
  // écran debout : ce qui vit au fond de la rivière, sous l'établi (algues, poissons, bulles, une étoile de mer)
  D.profondeurs = function (c, xG, xD, haut, t) {
    var bas = P.H, l = xD - xG, i, x, y, k;
    c.fillStyle = 'rgba(20,70,110,.28)'; c.beginPath(); c.moveTo(xG - 60, bas + 10); for (x = xG - 60; x <= xD + 60; x += 20) c.lineTo(x, bas - 34 - 16 * Math.sin(x / 70 + 1)); c.lineTo(xD + 60, bas + 10); c.fill();
    c.lineCap = 'round'; for (i = 0; i < 7; i++) { x = xG + l * (0.06 + i * 0.147); k = 50 + alea(i + 3) * 70; c.strokeStyle = i % 2 ? '#3f9f86' : '#59b98c'; c.lineWidth = 9; c.beginPath(); c.moveTo(x, bas); c.quadraticCurveTo(x + 16 * Math.sin(t * 1.1 + i), bas - k * 0.5, x + 26 * Math.sin(t * 0.9 + i), bas - k); c.stroke(); }
    var place = bas - 90 - haut; if (place < 60) return;
    for (i = 0; i < 5; i++) {
      var v = (i % 2 ? -1 : 1) * (18 + i * 5), tour = l + 160, dx = ((i * 0.37 * tour + t * v) % tour + tour) % tour; x = xG - 80 + dx; y = haut + place * (0.08 + i * 0.21) + 8 * Math.sin(t * 1.4 + i * 2); k = 0.9 + (i % 3) * 0.28;
      c.save(); c.translate(x, y); c.scale(v > 0 ? k : -k, k); c.fillStyle = [C.jaune, C.corail, '#ffe9d0', C.menthe, '#ff9f5a'][i];
      c.beginPath(); c.moveTo(-16, 0); c.lineTo(-34, -13 + 3 * Math.sin(t * 7 + i)); c.lineTo(-34, 13 + 3 * Math.sin(t * 7 + i)); c.fill(); ell(c, 0, 0, 22, 13); c.fill(); c.fillStyle = 'rgba(255,255,255,.35)'; ell(c, -3, -4, 11, 4); c.fill(); c.fillStyle = '#fff'; ell(c, 11, -3, 4.6, 4.6); c.fill(); c.fillStyle = C.encre; ell(c, 12, -3, 2.4, 2.4); c.fill(); c.restore();
    }
    c.strokeStyle = 'rgba(233,251,255,.6)'; c.lineWidth = 2.5; for (i = 0; i < 9; i++) { y = bas - ((i * 0.13 + t * 0.05) % 1) * (bas - haut); ell(c, xG + l * alea(i + 20) + 6 * Math.sin(t + i), y, 4 + i % 3 * 2, 4 + i % 3 * 2); c.stroke(); }
  };
  D.vagues = function (c, V, t) {            // par-dessus ce qui trempe
    for (var i = 0; i < 4; i++) {
      var y = P.EAU + 14 + i * 40; c.fillStyle = i % 2 ? 'rgba(46,157,189,.5)' : 'rgba(73,188,208,.45)'; c.beginPath(); c.moveTo(V.gauche, P.H);
      for (var x = V.gauche; x <= V.droite + 16; x += 16) c.lineTo(x, y + 5 * Math.sin(x / (52 + i * 9) + t * (1.1 + i * 0.3) + i * 2));
      c.lineTo(V.droite + 16, P.H); c.fill();
    }
    c.strokeStyle = 'rgba(233,251,255,.75)'; c.lineWidth = 3; c.lineCap = 'round';
    for (i = 0; i < 12; i++) { var ex = V.gauche + ((i * 173 + t * 22) % (V.droite - V.gauche + 80)), ey = P.EAU + 22 + (i * 47) % 130; c.beginPath(); c.moveTo(ex, ey); c.quadraticCurveTo(ex + 14, ey - 5, ex + 28, ey); c.stroke(); }
  };

  // ---------- animaux ----------
  var ESP = {
    souris: { corps: '#b8b2cc', ventre: '#e9e5f3', fonce: '#8f88a8', taille: 0.62 },
    lapin: { corps: '#fbe3d0', ventre: '#ffffff', fonce: '#e3b99d', taille: 0.8 },
    renard: { corps: '#f28c3d', ventre: '#fff1df', fonce: '#c9682a', taille: 0.95 },
    ours: { corps: '#a87650', ventre: '#d9b28e', fonce: '#7f5637', taille: 1.3 },
    grenouille: { corps: '#74c44e', ventre: '#d8f0a8', fonce: '#4e9c36', taille: 0.8 }
  };
  D.ESP = ESP;
  function yeux(c, x, y, humeur, r) {
    r = r || 3.2;
    if (humeur === 'rire') { c.strokeStyle = C.encre; c.lineWidth = 2.4; c.lineCap = 'round'; c.beginPath(); c.arc(x, y + 1.5, r + 0.6, Math.PI * 1.15, Math.PI * 1.85); c.stroke(); }
    else if (humeur === 'peur') { c.fillStyle = '#fff'; ell(c, x, y, r + 2.6, r + 2.6); c.fill(); c.fillStyle = C.encre; ell(c, x + 1, y, 1.9, 1.9); c.fill(); }
    else { c.fillStyle = C.encre; ell(c, x, y, r, r); c.fill(); c.fillStyle = '#fff'; ell(c, x + 1, y - 1.1, 1.1, 1.1); c.fill(); }
  }
  function bouche(c, x, y, humeur) {
    c.strokeStyle = C.encre; c.fillStyle = '#b8323a'; c.lineWidth = 1.8; c.lineCap = 'round';
    if (humeur === 'rire') { c.beginPath(); c.moveTo(x - 5, y); c.quadraticCurveTo(x, y + 9, x + 5, y); c.closePath(); c.fill(); }
    else if (humeur === 'peur') { ell(c, x, y + 2, 2.6, 3.4); c.fill(); }
    else { c.beginPath(); c.moveTo(x - 4, y); c.quadraticCurveTo(x, y + 4, x + 4, y); c.stroke(); }
  }
  // tête seule, centrée sur (0,0), rayon 15, tournée vers la droite
  D.tete = function (c, type, humeur) {
    var e = ESP[type];
    if (type === 'grenouille') {
      c.fillStyle = e.corps; ell(c, 0, 2, 18, 13); c.fill(); ell(c, -6, -10, 7, 7); c.fill(); ell(c, 8, -10, 7, 7); c.fill();
      c.fillStyle = '#fff'; ell(c, -6, -10, 4.6, 4.6); c.fill(); ell(c, 8, -10, 4.6, 4.6); c.fill();
      if (humeur === 'rire') { yeux(c, -6, -10, 'rire', 2.4); yeux(c, 8, -10, 'rire', 2.4); } else { c.fillStyle = C.encre; ell(c, -5, -10, 2.2, humeur === 'peur' ? 1.2 : 2.2); c.fill(); ell(c, 9, -10, 2.2, humeur === 'peur' ? 1.2 : 2.2); c.fill(); }
      c.strokeStyle = e.fonce; c.lineWidth = 2; c.beginPath(); c.moveTo(-10, 5); c.quadraticCurveTo(2, humeur === 'peur' ? 4 : 13, 14, 4); c.stroke();
      c.fillStyle = 'rgba(255,120,130,.5)'; ell(c, -10, 3, 3.5, 2.5); c.fill(); return;
    }
    // oreilles
    c.fillStyle = e.corps;
    if (type === 'souris') { ell(c, -8, -13, 10, 10); c.fill(); ell(c, 7, -15, 9, 9); c.fill(); c.fillStyle = '#f5b8c4'; ell(c, -8, -13, 6, 6); c.fill(); ell(c, 7, -15, 5.4, 5.4); c.fill(); }
    else if (type === 'lapin') { ell(c, -6, -26, 5.5, 16, -0.22); c.fill(); ell(c, 5, -27, 5.5, 16, 0.1); c.fill(); c.fillStyle = '#f5b8c4'; ell(c, -6, -26, 2.6, 11, -0.22); c.fill(); ell(c, 5, -27, 2.6, 11, 0.1); c.fill(); }
    else if (type === 'renard') { c.beginPath(); c.moveTo(-14, -6); c.lineTo(-10, -27); c.lineTo(0, -12); c.fill(); c.beginPath(); c.moveTo(0, -12); c.lineTo(9, -28); c.lineTo(13, -7); c.fill(); c.fillStyle = C.encre; c.beginPath(); c.moveTo(-11.5, -20); c.lineTo(-10, -27); c.lineTo(-6, -21); c.fill(); c.beginPath(); c.moveTo(6, -22); c.lineTo(9, -28); c.lineTo(10.5, -21); c.fill(); }
    else { ell(c, -10, -12, 6.5, 6.5); c.fill(); ell(c, 9, -13, 6.5, 6.5); c.fill(); c.fillStyle = e.ventre; ell(c, -10, -12, 3.2, 3.2); c.fill(); ell(c, 9, -13, 3.2, 3.2); c.fill(); }
    c.fillStyle = e.corps; ell(c, 0, 0, 15, 14.5); c.fill();
    c.fillStyle = e.ventre; ell(c, 8, 5, 9, 7); c.fill();
    c.fillStyle = type === 'lapin' || type === 'souris' ? '#ee8fa0' : C.encre; ell(c, 14.5, 2.5, 2.8, 2.3); c.fill();
    yeux(c, 5, -3.5, humeur); bouche(c, 9, 7, humeur);
    c.fillStyle = 'rgba(255,120,130,.45)'; ell(c, -1, 4, 3.6, 2.6); c.fill();
  };
  // animal entier ; (x, y) = là où il pose les pattes. o : { dir, pas (phase de marche), humeur, assis, angle, casque }
  D.animal = function (c, type, x, y, k, o) {
    o = o || {}; var e = ESP[type], pas = o.pas || 0, i;
    c.save(); c.translate(x, y); if (o.angle) c.rotate(o.angle); k *= e.taille; c.scale(k * (o.dir || 1), k);
    if (!o.sansOmbre) { c.fillStyle = 'rgba(43,37,64,.16)'; ell(c, 0, 1, 26, 4); c.fill(); }
    if (type === 'grenouille') {
      var saute = o.enLair ? 1 : 0;
      c.strokeStyle = e.fonce; c.lineWidth = 7; c.lineCap = 'round'; c.lineJoin = 'round';
      c.beginPath(); c.moveTo(-10, -12); c.lineTo(-24 - saute * 10, -4 + saute * 8); c.lineTo(-10 - saute * 22, -1 + saute * 12); c.stroke();
      c.beginPath(); c.moveTo(12, -10); c.lineTo(17 + saute * 6, -1 - saute * 2); c.stroke();
      c.fillStyle = e.corps; ell(c, 0, -15, 22, 14, -0.12); c.fill(); c.fillStyle = e.ventre; ell(c, 4, -10, 13, 7, -0.1); c.fill();
      c.translate(14, -28); D.tete(c, type, o.humeur); c.restore(); return;
    }
    // queue
    c.lineCap = 'round';
    if (type === 'souris') { c.strokeStyle = '#f5b8c4'; c.lineWidth = 3; c.beginPath(); c.moveTo(-22, -22); c.quadraticCurveTo(-44, -30 + Math.sin(pas) * 4, -40, -48); c.stroke(); }
    else if (type === 'lapin') { c.fillStyle = '#fff'; ell(c, -25, -27, 7, 7); c.fill(); }
    else if (type === 'renard') { c.fillStyle = e.corps; ell(c, -34, -34 + Math.sin(pas) * 2, 17, 9, -0.6); c.fill(); c.fillStyle = '#fff'; ell(c, -43, -41 + Math.sin(pas) * 2, 7, 6, -0.6); c.fill(); }
    else { c.fillStyle = e.fonce; ell(c, -25, -28, 5, 5); c.fill(); }
    // pattes
    c.strokeStyle = e.fonce; c.lineWidth = 8;
    var px = [-15, -6, 8, 17];
    for (i = 0; i < 4; i++) { var bal = o.assis ? 0 : Math.sin(pas + (i % 2 ? Math.PI : 0) + (i > 1 ? 0.6 : 0)) * 6; c.beginPath(); c.moveTo(px[i], -14); c.lineTo(px[i] + bal, o.assis ? -3 : -3 - Math.max(0, Math.cos(pas + (i % 2 ? Math.PI : 0))) * 3); c.stroke(); }
    c.fillStyle = e.corps; ell(c, 0, -24 + (o.assis ? 4 : Math.sin(pas * 2) * 1.2), 25, 17); c.fill();
    c.fillStyle = e.ventre; ell(c, 3, -19 + (o.assis ? 4 : 0), 15, 9); c.fill();
    c.translate(21, -43 + (o.assis ? 3 : Math.sin(pas * 2 + 1) * 1.5)); D.tete(c, type, o.humeur);
    if (o.casque) D.casque(c);
    c.restore();
  };
  D.casque = function (c) { c.fillStyle = C.jaune; c.beginPath(); c.arc(0, -8, 14, Math.PI, 0); c.fill(); rr(c, -17, -10, 38, 5, 2.5); c.fill(); c.fillStyle = '#fff'; rr(c, -3, -22, 6, 12, 2); c.fill(); };
  // dans l'eau, avec une bouée : on rit
  D.nageur = function (c, type, x, t, k) {
    var y = P.EAU + 2 + Math.sin(t * 4) * 4; k = (k || 1) * (0.75 + ESP[type].taille * 0.3);
    c.save(); c.translate(x, y); c.rotate(Math.sin(t * 3) * 0.12); c.scale(k, k);
    c.save(); c.translate(0, -16); D.tete(c, type, 'rire'); c.restore();
    c.lineWidth = 12; c.strokeStyle = '#fff'; c.beginPath(); c.ellipse(0, 2, 24, 9, 0, 0, Math.PI); c.stroke();
    c.strokeStyle = C.corail; c.setLineDash([12, 13]); c.beginPath(); c.ellipse(0, 2, 24, 9, 0, 0, Math.PI); c.stroke(); c.setLineDash([]);
    c.restore();
  };

  // ---------- véhicules ----------
  function roue(c, x, y, r, tour) {
    c.fillStyle = C.encre; ell(c, x, y, r, r); c.fill(); c.fillStyle = '#f4efe6'; ell(c, x, y, r * 0.5, r * 0.5); c.fill();
    c.strokeStyle = C.encre; c.lineWidth = 1.6; for (var i = 0; i < 3; i++) { var a = tour + i * TAU / 6; c.beginPath(); c.moveTo(x - Math.cos(a) * r * 0.5, y - Math.sin(a) * r * 0.5); c.lineTo(x + Math.cos(a) * r * 0.5, y + Math.sin(a) * r * 0.5); c.stroke(); }
  }
  // (x, y) = milieu entre les roues, au niveau de la route
  D.vehicule = function (c, def, x, y, angle, humeur) {
    var e = def.emp / 2, tour = x / 12, i;
    c.save(); c.translate(x, y); c.rotate(angle || 0);
    if (def.sauteur) { c.restore(); return; }
    if (def.nom === 'trottinette') {
      c.save(); c.translate(-2, -9); c.scale(0.9, 0.9); D.animal(c, def.animal, 0, 0, 1, { humeur: humeur, assis: true, sansOmbre: true }); c.restore();
      c.strokeStyle = C.corail; c.lineWidth = 5; c.lineCap = 'round'; c.beginPath(); c.moveTo(-e, -8); c.lineTo(e - 3, -8); c.lineTo(e + 4, -44); c.stroke(); c.beginPath(); c.moveTo(e - 4, -44); c.lineTo(e + 10, -44); c.stroke();
      roue(c, -e, -7, 7, tour); roue(c, e, -7, 7, tour);
    } else if (def.nom === 'voiture') {
      ombre(c, true); c.fillStyle = C.corail; rr(c, -e - 20, -34, def.emp + 40, 24, 10); c.fill(); ombre(c, false);
      c.fillStyle = C.corail; rr(c, -24, -56, 48, 30, 14); c.fill(); c.fillStyle = '#c9f0f5'; rr(c, -18, -51, 36, 20, 9); c.fill();
      c.save(); c.translate(-2, -38); c.scale(0.78, 0.78); D.tete(c, def.animal, humeur); c.restore();
      c.fillStyle = C.corail; rr(c, -24, -34, 48, 8, 0); c.fill(); c.fillStyle = C.jaune; ell(c, e + 17, -24, 3.5, 4.5); c.fill();
      roue(c, -e, -11, 11, tour); roue(c, e, -11, 11, tour);
    } else if (def.nom === 'camionnette') {
      ombre(c, true); c.fillStyle = C.jaune; rr(c, -e - 22, -62, def.emp + 26, 50, 9); c.fill(); rr(c, e - 6, -42, 30, 30, 8); c.fill(); ombre(c, false);
      c.fillStyle = '#c9f0f5'; rr(c, e - 22, -56, 26, 24, 7); c.fill();
      c.save(); c.translate(e - 10, -40); c.scale(0.72, 0.72); D.tete(c, def.animal, humeur); c.restore();
      c.fillStyle = C.jaune; rr(c, e - 24, -32, 30, 8, 0); c.fill(); c.fillStyle = C.encre; rr(c, -e - 12, -48, 44, 5, 2.5); c.fill(); rr(c, -e - 12, -38, 30, 5, 2.5); c.fill();
      roue(c, -e, -12, 12, tour); roue(c, e, -12, 12, tour);
    } else {
      var ch = def.charge || 0;
      ombre(c, true); c.fillStyle = '#5b6ee1'; rr(c, e - 22, -70, 44, 58, 9); c.fill();
      c.fillStyle = '#8d8aa3'; rr(c, -e - 26, -30, def.emp + 6, 16, 4); c.fill(); ombre(c, false);
      for (i = 0; i < 3 + Math.min(ch, 9); i++) { var cx = -e - 22 + (i % 3) * 25, cy = -54 - Math.floor(i / 3) * 24; c.fillStyle = i % 2 ? C.bois : C.bois2; rr(c, cx, cy, 23, 23, 3); c.fill(); c.strokeStyle = C.bois3; c.lineWidth = 2; c.beginPath(); c.moveTo(cx + 4, cy + 4); c.lineTo(cx + 19, cy + 19); c.moveTo(cx + 19, cy + 4); c.lineTo(cx + 4, cy + 19); c.stroke(); }
      c.fillStyle = '#c9f0f5'; rr(c, e - 14, -63, 32, 26, 7); c.fill();
      c.save(); c.translate(e, -45); c.scale(0.78, 0.78); D.tete(c, def.animal, humeur); c.restore();
      c.fillStyle = '#5b6ee1'; rr(c, e - 16, -37, 38, 9, 0); c.fill(); c.fillStyle = C.jaune; ell(c, e + 20, -22, 3.5, 5); c.fill();
      roue(c, -e, -13, 13, tour); roue(c, 0, -13, 13, tour); roue(c, e, -13, 13, tour);
    }
    c.restore();
  };

  // ---------- pièces de construction ----------
  // un câble : fin et brillant ; détendu (mou > 0), il pend entre ses deux attaches
  D.cable = function (c, x1, y1, x2, y2, o) {
    var coul = o.fantome ? '#ffe08a' : o.effort !== undefined && !o.mou ? D.couleurEffort(o.effort) : '#cfd8ea', mx = (x1 + x2) / 2, my = (y1 + y2) / 2 + (o.mou || 0);
    c.lineCap = 'round';
    [[o.fantome ? 'rgba(43,37,64,.7)' : C.encre, 9], [coul, 5]].forEach(function (t) { c.strokeStyle = t[0]; c.lineWidth = t[1]; c.beginPath(); c.moveTo(x1, y1); c.quadraticCurveTo(mx, my, x2, y2); c.stroke(); });
    if (!o.fantome) { c.strokeStyle = 'rgba(43,37,64,.45)'; c.lineWidth = 5; c.lineCap = 'butt'; c.setLineDash([2, 8]); c.beginPath(); c.moveTo(x1, y1); c.quadraticCurveTo(mx, my, x2, y2); c.stroke(); c.setLineDash([]); }
  };
  // le mât qui porte les câbles, du haut jusqu'à la berge ou au fond de l'eau
  D.mat = function (c, x, haut, bas) {
    c.fillStyle = C.encre; rr(c, x - 13, haut - 20, 26, bas - haut + 20, 9); c.fill();
    c.fillStyle = '#8f8aa8'; rr(c, x - 9, haut - 16, 18, bas - haut + 14, 6); c.fill();
    c.fillStyle = 'rgba(255,255,255,.35)'; c.fillRect(x - 5, haut - 10, 4, bas - haut + 4);
  };
  D.poutre = function (c, x1, y1, x2, y2, o) {
    o = o || {}; if (o.cable) return D.cable(c, x1, y1, x2, y2, o); var coul = o.effort !== undefined ? D.couleurEffort(o.effort) : (o.fixe ? C.bois2 : C.bois);
    c.lineCap = 'round';
    if (o.route) {
      c.strokeStyle = C.bois3; c.lineWidth = 17; c.beginPath(); c.moveTo(x1, y1 + 3); c.lineTo(x2, y2 + 3); c.stroke();
      c.strokeStyle = o.effort !== undefined ? coul : '#5d5873'; c.lineWidth = 11; c.beginPath(); c.moveTo(x1, y1 + 1); c.lineTo(x2, y2 + 1); c.stroke();
      c.strokeStyle = 'rgba(255,255,255,.75)'; c.lineWidth = 2; c.setLineDash([9, 11]); c.beginPath(); c.moveTo(x1, y1 + 1); c.lineTo(x2, y2 + 1); c.stroke(); c.setLineDash([]);
    } else {
      c.strokeStyle = o.fantome ? 'rgba(43,37,64,.7)' : C.bois3; c.lineWidth = 15; c.beginPath(); c.moveTo(x1, y1); c.lineTo(x2, y2); c.stroke();
      c.strokeStyle = o.fantome ? '#ffe08a' : coul; c.lineWidth = 10; c.beginPath(); c.moveTo(x1, y1); c.lineTo(x2, y2); c.stroke();
      if (!o.fantome) { c.strokeStyle = 'rgba(255,255,255,.3)'; c.lineWidth = 2.5; c.beginPath(); c.moveTo(x1 + (x2 - x1) * 0.12, y1 + (y2 - y1) * 0.12 - 2.5); c.lineTo(x1 + (x2 - x1) * 0.88, y1 + (y2 - y1) * 0.88 - 2.5); c.stroke(); }
    }
    if (o.effort > 0.8) {      // la poutre qui force se fendille
      var n = Math.ceil((o.effort - 0.8) * 20); c.strokeStyle = C.encre; c.lineWidth = 1.6;
      for (var i = 1; i <= n; i++) { var u = i / (n + 1), mx = x1 + (x2 - x1) * u, my = y1 + (y2 - y1) * u, a = Math.atan2(y2 - y1, x2 - x1) + 1.2; c.beginPath(); c.moveTo(mx - Math.cos(a) * 5, my - Math.sin(a) * 5); c.lineTo(mx + Math.cos(a + 0.7) * 2, my); c.lineTo(mx + Math.cos(a) * 5, my + Math.sin(a) * 5); c.stroke(); }
    }
  };
  D.boulon = function (c, x, y, ancre, vif) {
    if (ancre) { c.fillStyle = C.encre; rr(c, x - 13, y - 13, 26, 26, 7); c.fill(); c.fillStyle = C.jaune; ell(c, x, y, 7.5, 7.5); c.fill(); c.fillStyle = C.encre; ell(c, x, y, 2.6, 2.6); c.fill(); }
    else { c.fillStyle = C.encre; ell(c, x, y, 8.5, 8.5); c.fill(); c.fillStyle = vif ? C.jaune : '#f4efe6'; ell(c, x, y, 4.6, 4.6); c.fill(); }
  };
  D.planche = function (c, x, y, l, angle, ep) {      // (x, y) = coin haut gauche
    ep = ep || 16; c.save(); c.translate(x, y); c.rotate(angle || 0);
    ombre(c, true); c.fillStyle = C.bois; rr(c, 0, 0, l, ep, 5); c.fill(); ombre(c, false);
    c.fillStyle = C.bois2; rr(c, 0, ep - 5, l, 5, 2.5); c.fill();
    c.strokeStyle = 'rgba(125,81,38,.45)'; c.lineWidth = 1.6; for (var i = 46; i < l - 10; i += 52) { c.beginPath(); c.moveTo(i, 2); c.lineTo(i, ep - 2); c.stroke(); }
    c.fillStyle = C.bois3; ell(c, 9, ep / 2 - 1, 2.4, 2.4); c.fill(); ell(c, l - 9, ep / 2 - 1, 2.4, 2.4); c.fill();
    c.restore();
  };
  var TEINTES = [C.corail, C.jaune, C.menthe, C.violet, '#ff9f6b', '#5fb7e8', '#f08fb5', '#9bd36a'];
  D.bloc = function (c, x, y, l, h, i, angle) {      // (x, y) = milieu du dessous
    c.save(); c.translate(x, y); c.rotate(angle || 0);
    ombre(c, true); c.fillStyle = TEINTES[i % TEINTES.length]; rr(c, -l / 2, -h, l, h, 9); c.fill(); ombre(c, false);
    c.fillStyle = 'rgba(43,37,64,.14)'; rr(c, -l / 2, -9, l, 9, 5); c.fill();
    c.fillStyle = 'rgba(255,255,255,.35)'; rr(c, -l / 2 + 7, -h + 6, l - 14, 7, 3.5); c.fill();
    c.fillStyle = 'rgba(255,255,255,.55)'; ell(c, 0, -h / 2 + 2, Math.min(9, l / 5), Math.min(9, l / 5)); c.fill();
    c.restore();
  };
  var TEINTES_POIDS = ['#5fb7e8', C.jaune, C.corail, C.violet];
  D.poids = function (c, x, y, p, k, texte) {      // (x, y) = l'anneau du haut
    k = k || 1; var l = (30 + p * 7) * k, h = (30 + p * 5) * k;
    c.save(); c.translate(x, y);
    c.strokeStyle = C.encre; c.lineWidth = 3.5; ell(c, 0, 6, 6, 6); c.stroke();
    ombre(c, true); c.fillStyle = texte ? '#cbb8ff' : TEINTES_POIDS[(p - 1) % 4]; c.beginPath(); c.moveTo(-l * 0.36, 11); c.lineTo(l * 0.36, 11); c.lineTo(l / 2, 11 + h); c.lineTo(-l / 2, 11 + h); c.closePath(); c.fill(); ombre(c, false);
    c.fillStyle = 'rgba(43,37,64,.16)'; c.fillRect(-l / 2, 11 + h - 7, l, 7);
    c.fillStyle = C.encre; c.font = '800 ' + Math.round(h * 0.62) + 'px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(texte || p, 0, 13 + h / 2);
    c.restore();
  };
  D.hauteurPoids = function (p) { return 41 + p * 5; };
  D.barge = function (c, x, y, l, h, t) {      // l'établi flottant où attendent les pièces
    y += Math.sin(t * 1.4) * 2;
    ombre(c, true); c.fillStyle = C.bois2; rr(c, x, y, l, h, 16); c.fill(); ombre(c, false);
    c.fillStyle = '#fff3d8'; rr(c, x + 7, y + 7, l - 14, h - 22, 10); c.fill();
    c.strokeStyle = 'rgba(125,81,38,.12)'; c.lineWidth = 2; for (var i = x + 70; i < x + l - 20; i += 74) { c.beginPath(); c.moveTo(i, y + 9); c.lineTo(i, y + h - 17); c.stroke(); }
    c.fillStyle = C.jaune; rr(c, x + 14, y + h - 12, l - 28, 7, 3.5); c.fill();
    c.fillStyle = C.encre; for (i = x + 26; i < x + l - 30; i += 26) { c.beginPath(); c.moveTo(i, y + h - 12); c.lineTo(i + 9, y + h - 12); c.lineTo(i + 2, y + h - 5); c.lineTo(i - 7, y + h - 5); c.fill(); }
    return y;
  };
  D.arcEnCiel = function (c, cx, cy, r, part) {
    var coul = [C.corail, '#ff9f6b', C.jaune, '#7cc86b', '#5fb7e8', C.violet];
    c.lineCap = 'round'; c.globalAlpha = 0.85;
    for (var i = 0; i < coul.length; i++) { c.strokeStyle = coul[i]; c.lineWidth = 11; c.beginPath(); c.arc(cx, cy, r - i * 10, Math.PI, Math.PI + Math.PI * Math.min(1, part)); c.stroke(); }
    c.globalAlpha = 1;
  };
  D.etoile = function (c, x, y, r, rot, coul) {
    c.save(); c.translate(x, y); c.rotate(rot || 0); c.fillStyle = coul || C.jaune; c.beginPath();
    for (var i = 0; i < 10; i++) { var a = i * TAU / 10 - Math.PI / 2, rr2 = i % 2 ? r * 0.46 : r; c.lineTo(Math.cos(a) * rr2, Math.sin(a) * rr2); }
    c.closePath(); c.fill(); c.restore();
  };
  D.main = function (c, x, y, k) {      // la main qui montre quoi faire
    c.save(); c.translate(x, y); c.scale(k || 1, k || 1); c.rotate(-0.35);
    c.fillStyle = '#fff'; c.strokeStyle = C.encre; c.lineWidth = 3; c.lineJoin = 'round';
    c.beginPath(); c.moveTo(-6, 0); c.lineTo(-6, -30); c.quadraticCurveTo(0, -38, 6, -30); c.lineTo(6, -12); c.quadraticCurveTo(26, -12, 26, 4); c.lineTo(24, 26); c.quadraticCurveTo(8, 36, -10, 26); c.lineTo(-20, 8); c.quadraticCurveTo(-16, 0, -6, 6); c.closePath(); c.fill(); c.stroke();
    c.restore();
  };
  window.Dessin = D;
})();
