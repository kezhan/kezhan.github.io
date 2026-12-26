// J'apprends à dessiner : la série difficile (9). Perspective, ellipses, reflets, proportions, ombres. Huit leçons au même format que lecons.js,
// avec moins de pointillés et plus de repères : l'enfant construit d'abord, puis dessine.
(function () {
  'use strict';
  var T = window.Trait, P = window.Peinture, LE = window.Lecons, K = P.K, E = T.E, G = T.G, C = T.C, sin = Math.sin, cos = Math.cos, PI = Math.PI, neuf = [];
  function L(a, b, c, d) { return G([[a, b], [c, d]]); }
  function rot(x, y, cx, cy, a) { var u = x - cx, v = y - cy; return [cx + u * cos(a) - v * sin(a), cy + u * sin(a) + v * cos(a)]; }
  function dep(t) { return Math.min(1, t / 0.8); }
  function cligne(t) { var u = (t + 1.4) % 3.2; return u < 0.16 ? Math.max(0.1, Math.abs(u - 0.08) / 0.08) : 1; }
  function ferme(p) { p.ferme = true; return p; }
  function suite(l) { return l.reduce(function (r, p) { return r.concat(r.length ? C(p).slice(1) : C(p)); }, []); }
  function arcE(cx, cy, rx, ry, a, b) { var r = [], i, u; for (i = 0; i <= 60; i++) { u = (a + (b - a) * i / 60) * PI / 180; r.push([cx + rx * cos(u), cy + ry * sin(u)]); } return T.reech(r, 8); }
  function pente(a, b, x) { return a[1] + (b[1] - a[1]) * (x - a[0]) / (b[0] - a[0]); }
  function carte(c, x, y, l, h, f) { K.boite(c, x - l / 2, y - h / 2 + 6, l, h, 20, 'rgba(43,33,64,.25)'); K.boite(c, x - l / 2 - 5, y - h / 2 - 5, l + 10, h + 10, 24, K.ENCRE); K.boite(c, x - l / 2, y - h / 2, l, h, 20, f || '#fffdf7'); }
  function cercle(c, x, y, r, a) { c.strokeStyle = '#f2603c'; c.lineWidth = 12; c.beginPath(); c.arc(x, y, r, -PI / 2, -PI / 2 + 6.29 * a); c.stroke(); }
  // une ombre à foncer, à partir de son contour : les lignes à suivre, les points à couvrir
  function bandes(p, ep) { var b = T.boite(p), r = [], y, x, g, d; for (y = b.y + ep * 0.4; y < b.Y - 4; y += ep * 0.8) { g = d = null; for (x = b.x; x <= b.X; x += 4) if (T.dedans([x, y], p)) { if (g === null) g = x; d = x; } if (g !== null && d - g > 6) r.push([[g + 3, y], [d - 3, y]]); } return r; }
  function ombre(o, clip, clair) {
    o.q = 'ombre'; o.def = function () { return { hach: true, clip: clip, ep: o.ep, encre: '#2a2050', nom: o.nom || 'ombre', z: o.z }; };
    o.hachures = function (J) { return bandes(clip(J), o.ep); }; o.sombre = function (J) { return bandes(clip(J), o.ep).reduce(function (r, s) { return r.concat(T.reech(s, 26)); }, []); };
    o.clair = clair || function () { return [[-900, -900]]; }; return o;
  }
  function semis(x0, x1, y0, y1) { var r = [], x, y; for (x = x0; x <= x1; x += 20) for (y = y0; y <= y1; y += 20) r.push([x, y]); return r; }
  // un bras, une patte : un trait épais avec son contour
  function membre(p, nom, coul, ep, z) { return { p: p, nom: nom, encre: '#2b2140', ep: ep + 14, z: z, dessus: function (c, J, q, t, mv, o) { q.s.map(mv).forEach(function (s) { c.strokeStyle = P.teinte(J, coul, o.choix); c.lineWidth = ep; c.lineCap = c.lineJoin = 'round'; c.beginPath(); P.trace(c, s); c.stroke(); }); } }; }
  // trois petites cartes : laquelle est juste ? (courbes en creux, droites, en bosse)
  function choix(o, place, bon, refus) {
    o.q = 'touche'; o.avant = function (c) { place.forEach(function (q) { carte(c, q[0], q[1], 180, 130); K.trait(c, q[2] ? arcE(q[0], q[1] - q[2] / 3, 62, q[2] * 0.7, 180, 0) : [[q[0] - 62, q[1]], [q[0] + 62, q[1]]], K.ENCRE, 10); }); };
    o.bon = function () { return place[bon].slice(0, 2); };
    o.juge = function (x, y) { for (var i = 0; i < 3; i++) if (Math.abs(x - place[i][0]) < 95 && Math.abs(y - place[i][1]) < 70) return i === bon || refus[i]; return 'Touche une des trois cartes.'; };
    o.montre = function (c, J, a) { cercle(c, place[bon][0], place[bon][1], 88, a); }; return o;
  }

  /* ───── 1. la maison vue par l'angle : deux points de fuite ───── */
  function milieu() { var g = [230, pente([430, 230], [60, 430], 230)], h = [230, pente([430, 620], [60, 430], 230)], u = (620 - 230) / ((620 - 230) + (h[1] - g[1])); return 430 - 200 * u; }   // où se croisent les diagonales du mur de gauche
  var FG = [60, 430], FD = [940, 430], H0 = [430, 230], B0 = [430, 620], PIG = [milieu(), 105], FAI = [576, pente(PIG, FD, 576)], HG = [230, pente(H0, FG, 230)], BG = [230, pente(B0, FG, 230)], HD = [700, pente(H0, FD, 700)], BD = [700, pente(B0, FD, 700)];
  function mur(F, x, f) { var a = pente(H0, F, x), b = pente(B0, F, x); return [x, a + (b - a) * f]; }
  function trou(F, x0, x1, f0, f1) { return G([mur(F, x0, f0), mur(F, x1, f0), mur(F, x1, f1), mur(F, x0, f1)], true); }
  neuf.push({
    id: 'angle', titre: 'La maison d’angle', nom: 'ta maison', intro: 'Une maison vue par son coin : tout se construit !',
    savoir: 'Vue par un angle, une maison a deux points de fuite. Tous les deux sont sur la ligne d’horizon.', anime: 'Le soir tombe, on allume !',
    teintes: { A: ['#f2d9a8', '#f0b9a0', '#cfe0ea', '#d8cdec'], B: ['#c9573f', '#5d6f9c', '#7a9a55', '#8a5a3c'] },
    decor: function (c, t) { var s = 0.5 - 0.5 * cos(Math.min(t, 12) * 0.5); K.ciel(c, K.mele('#a9dcf6', '#2f3568', s), K.mele('#f4fbff', '#e59a78', s), 430); K.nuage(c, 720 + 20 * sin(t * 0.3), 110, 0.9, 0.85 - 0.5 * s); c.fillStyle = K.mele('#a8d394', '#4f7a62', s); c.fillRect(-40, 430, 1080, 400); K.poly(c, [[-40, 800], [-40, 690], [430, 640], [1040, 720], [1040, 830]], K.mele('#dccfb4', '#7c7690', s)); },
    devant: function (c, t, J, o) { if (!o.fini || !t) return; var s = Math.max(0, sin(Math.min(t, 6.28) * 0.5 - 0.6)); c.globalAlpha = s; [[FG, 270, 350, 0.36, 0.62], [FD, 610, 670, 0.3, 0.6]].forEach(function (q) { K.poly(c, trou(q[0], q[1] + 7, q[2] - 7, q[3] + 0.02, q[4] - 0.02), '#ffe27a'); }); },
    bouge: function (x, y, t) { return [x, y + (y < 420 ? 2.5 * sin(t * 3) * dep(t) : 0)]; },
    etapes: [
      { dit: 'La ligne d’horizon, à la hauteur de tes yeux : un trait bien droit, d’un bord à l’autre.', cibles: [{ p: L(40, 430, 960, 430), nom: 'hor', cons: true, z: 9 }] },
      { dit: 'Le coin de la maison, tout près de nous : un trait vertical qui traverse l’horizon.', cibles: [{ p: L(430, 230, 430, 620), nom: 'coin', z: 6 }] },
      { q: 'touche', dit: 'Le mur de droite est commencé. Prolonge ses deux bords dans ta tête : où se rejoignent-ils ?', bon: function () { return FD; }, juge: function (x, y) { return Math.hypot(x - FD[0], y - FD[1]) < 75 ? true : Math.abs(y - 430) > 70 ? 'Le point de fuite est sur la ligne d’horizon.' : 'Suis les deux bords plus loin, jusqu’à ce qu’ils se touchent.'; },
        avant: function (c) { [H0, B0].forEach(function (q) { K.trait(c, [q, [640, pente(q, FD, 640)]], '#f2603c', 7); }); }, montre: function (c, J, a) { [H0, B0].forEach(function (q) { var x = 430 + 510 * a; K.trait(c, [q, [x, pente(q, FD, x)]], '#f2603c', 7); }); }, fait: 'Oui, c’est le point de fuite. Il y en a un autre à gauche !' },
      { dit: 'Du haut et du bas du coin, trace quatre lignes légères : deux vers la gauche, deux vers la droite.', aide: 'Chaque ligne va tout droit jusqu’à un point de fuite, au bout de l’horizon.', cibles: [[H0, FG], [B0, FG], [H0, FD], [B0, FD]].map(function (q, i) { return { p: L(q[0][0], q[0][1], q[1][0], q[1][1]), nom: 'f' + i, cons: true, z: 9 }; }) },
      { dit: 'Les deux murs, maintenant. Reste entre les lignes, et finis par un trait vertical.', guide: 'reperes', aide: 'Pars du haut du coin, suis la ligne, descends, puis reviens au bas du coin.', cibles: [{ p: G([H0, HG, BG, B0]), nom: 'mg', fond: 'A+', z: 1 }, { p: G([H0, HD, BD, B0]), nom: 'md', fond: 'A', z: 1 }] },
      { dit: 'Où est le vrai milieu du mur de gauche ? Trace ses deux diagonales : il est au croisement.', cibles: [{ p: L(430, 230, 230, BG[1]), nom: 'd1', cons: true, z: 9 }, { p: L(430, 620, 230, HG[1]), nom: 'd2', cons: true, z: 9 }], fait: 'La moitié la plus proche paraît plus large que l’autre.' },
      { dit: 'Le pignon : sa pointe est juste au-dessus du croisement. Puis le toit, qui file vers la droite.', guide: 'reperes', aide: 'Le haut du toit se dirige, lui aussi, vers le point de fuite de droite.', cibles: [{ p: G([HG, PIG, H0]), nom: 'pig', fond: 'A+', z: 1 }, { p: G([PIG, FAI, HD]), nom: 'toit', fond: 'B', poly: function () { return G([PIG, FAI, HD, H0], true); }, z: 0 }] },
      { dit: 'Une fenêtre à gauche. À droite, une porte et une fenêtre. Leurs bords fuient comme les murs !', guide: 'reperes', cibles: [{ p: trou(FG, 270, 350, 0.36, 0.62), nom: 'fen', fond: '#8fc7e6', z: 3 }, { p: trou(FD, 490, 565, 0.5, 1), nom: 'porte', fond: 'B', z: 3 }, { p: trou(FD, 610, 670, 0.3, 0.6), nom: 'fen', fond: '#8fc7e6', z: 3 }] },
      ombre({ dit: 'Le soleil vient de la gauche. Fonce le mur qui ne le voit pas.', aide: 'Va et viens sur le mur de droite, sans toucher celui de gauche.', trop: 'Ce mur-là est au soleil.', fait: 'Un côté clair, un côté sombre : la maison a du volume.', suite: ['Continue, tout le mur de droite.', 'Encore un peu, jusqu’aux bords.'], ep: 44, z: 5 }, function () { return G([H0, HD, BD, B0], true); }, function () { return semis(240, 420, 350, 500); })
    ]
  });

  /* ───── 2. la tasse : un cercle vu de biais est une ellipse ───── */
  var CG = C([[290, 270], [298, 400], [322, 540], [360, 640]]), CD = CG.map(function (q) { return [960 - q[0], q[1]]; }), FOND = arcE(480, 640, 120, 47, 180, 0);
  function flancDroit(J) { var d = J.de('cd'); if (d.length < 3) d = CD; if (d[0][1] > d[d.length - 1][1]) d = d.slice().reverse(); return d.concat(d.map(function (q) { return [q[0] - 72, q[1] + 6]; }).reverse()); }
  neuf.push({
    id: 'tasse', titre: 'La tasse', nom: 'ta tasse', intro: 'Un rond qui penche devient une ellipse.',
    savoir: 'Vu de biais, un cercle devient une ellipse. Plus il est loin sous nos yeux, plus son ellipse s’ouvre.', anime: 'Bien chaud !',
    teintes: { A: ['#ef6f5a', '#4d9be6', '#4cae72', '#f2b632'], B: ['#6b4226', '#a8763f', '#c9563f'] },
    decor: function (c, t) { K.ciel(c, '#fbe6cf', '#fff6e8'); K.boite(c, -20, 420, 1040, 420, 0, '#c99566'); K.boite(c, -20, 420, 1040, 14, 0, '#e0b285'); [520, 640, 760].forEach(function (y) { K.trait(c, [[-10, y], [1010, y + 6]], '#b98455', 4); }); K.boite(c, 60, 60, 190, 230, 12, '#fffdf7'); K.boite(c, 76, 76, 158, 198, 6, '#bfe3f2'); K.rond(c, 190, 120, 22, '#ffd75e'); K.poly(c, [[76, 274], [140, 180], [234, 274]], '#8fc48a'); },
    bouge: function (x, y, t, n) { if (n === 'vap') return [x + 16 * sin(t * 2.2 + y * 0.03) * dep(t), y - 12 * (0.5 - 0.5 * cos(t * 1.6))]; return [x, y]; },
    etapes: [
      { dit: 'L’axe de la tasse : un trait vertical, tout léger. Les deux côtés seront pareils.', cibles: [{ p: L(480, 170, 480, 730), nom: 'axe', cons: true, z: 9 }] },
      { dit: 'Le bord est un cercle, mais nous le voyons de biais : dessine une ellipse, large et basse.', aide: 'Tourne sans faire de pointe, même tout à gauche et tout à droite.', cibles: [{ p: E(480, 270, 190, 60), nom: 'bord', fond: 'A+', z: 4 }] },
      { dit: 'Les deux côtés : ils partent des bouts de l’ellipse et se rapprochent vers le bas.', guide: 'reperes', aide: 'Les deux côtés sont à la même distance de l’axe.', cibles: [{ p: CG, nom: 'cg', z: 2 }, { p: CD, nom: 'cd', z: 2 }] },
      choix({ dit: 'Le fond de la tasse est rond lui aussi. Quelle ligne le termine, vue d’ici ?', fait: 'Oui : c’est l’avant d’une ellipse, il s’arrondit vers le bas.' }, [[880, 170, 0], [880, 340, -60], [880, 510, 60]], 2, ['Une ligne droite ferait une tasse toute plate.', 'Celle-ci s’arrondit vers le haut. Regarde l’avant du bord de la tasse : il descend.']),
      { dit: 'Trace-le : un arrondi un peu plus creusé que le bord du haut.', guide: 'reperes', cibles: [{ p: FOND, nom: 'fond', fond: 'A', z: 1, poly: function (J, p) { return T.assemble([J.de('cg'), T.assemble(p.s), J.de('cd')]); } }] },
      { dit: 'Le café, à l’intérieur : une ellipse plus petite, un peu plus bas.', cibles: [{ p: E(480, 277, 150, 48), nom: 'cafe', fond: 'B', plat: true, ep: 6, z: 5 }] },
      { dit: 'L’anse : une grande courbe, puis une petite à l’intérieur.', cibles: [{ p: C([[664, 330], [760, 318], [812, 390], [780, 490], [630, 550]]), nom: 'anse', z: 0 }, { p: C([[660, 382], [725, 372], [752, 408], [726, 462], [642, 492]]), nom: 'anse2', fond: 'A', z: -1, poly: function (J, p) { return T.assemble([J.de('anse').length ? J.de('anse') : [[660, 330]], T.assemble(p.s)]); } }] },
      { dit: 'La soucoupe : une très grande ellipse. Le bout qui passe derrière la tasse, on ne le voit pas.', guide: 'reperes', aide: 'Pars de derrière la tasse à gauche, fais le tour par devant, et reviens derrière.', cibles: [{ p: arcE(480, 658, 300, 116, 250, -70), nom: 'souc', fond: 'A+', z: -2 }] },
      ombre({ dit: 'La lumière vient de la gauche. Fonce le côté droit de la tasse.', aide: 'Fonce une bande tout le long du bord droit.', trop: 'Ici, la tasse est en pleine lumière.', fait: 'L’ombre suit l’arrondi : la tasse devient ronde.', suite: ['Continue, tout le long du bord.', 'Encore un peu.'], ep: 36, z: 3 }, flancDroit, function () { return semis(320, 460, 350, 600); })
    ]
  });
  neuf[1].devant = function (c, t, J, o) { if (!o.fini) return; for (var i = 0; i < 3; i++) K.trait(c, [0, 1, 2, 3, 4, 5, 6].map(function (j) { return [420 + i * 60 + 14 * sin(j * 1.1 + t * 2 + i), 215 - j * 22 - 8 * sin(t * 1.6 + i)]; }), 'rgba(255,255,255,.8)', 11); };

  /* ───── 3. le lac : le reflet ───── */
  var EAU = 430;
  function reflet(p) { var r = p.map(function (q) { return [q[0], 2 * EAU - q[1]]; }); r.ferme = p.ferme; return r; }
  function refl(J, n, secours) { var p = J.de(n); if (p.length < 3) return reflet(secours); var r = reflet(p); r.ferme = !!secours.ferme; if (r.ferme) r[r.length - 1] = r[0].slice(); return r; }
  var MONT = G([[60, 430], [240, 210], [330, 300], [480, 130], [660, 430]]), PIN = G([[780, 425], [780, 385], [700, 385], [768, 300], [728, 300], [805, 180], [882, 300], [842, 300], [910, 385], [830, 385], [830, 425]]), LUNE = E(690, 122, 45, 45);
  neuf.push({
    id: 'lac', titre: 'Le lac', nom: 'ton lac', intro: 'L’eau calme est un miroir couché.',
    savoir: 'Dans une eau calme, le reflet descend aussi bas que l’objet monte, juste en dessous de lui.', anime: 'Le vent se lève sur l’eau.',
    teintes: { A: ['#7f96c9', '#a98bc4', '#c98a7a', '#6fa8a0'], B: ['#3f8a5c', '#2f6f7c', '#7c8f3a'] },
    decor: function (c, t) { K.ciel(c, '#39407c', '#f3a98a', 430); [[80, 70], [180, 130], [330, 60], [560, 90], [860, 60], [940, 150]].forEach(function (q, i) { K.rond(c, q[0], q[1], 3 + 1.5 * sin(t * 2 + i), '#fff3c4'); }); var g = c.createLinearGradient(0, 430, 0, 800); g.addColorStop(0, '#d99a94'); g.addColorStop(1, '#343b74'); c.fillStyle = g; c.fillRect(-40, 430, 1080, 410); },
    devant: function (c, t, J, o) { if (o.fini) [480, 540, 610, 690, 760].forEach(function (y, i) { var x = 120 + (i * 233) % 640 + 30 * sin(t * 0.9 + i); K.trait(c, [[x, y], [x + 90 + 12 * i, y]], 'rgba(255,255,255,.35)', 5); }); },
    bouge: function (x, y, t, n) { return n[0] === 'r' && n !== 'rive' ? [x + 5 * sin(y * 0.045 + t * 3) * dep(t) * Math.min(1, (y - 430) / 60), y] : [x, y]; },
    etapes: [
      { dit: 'Le bord de l’eau : un trait droit, d’un côté à l’autre. Ce sera notre miroir.', cibles: [{ p: L(40, EAU, 960, EAU), nom: 'rive', encre: '#5a4a63', ep: 7, z: 4 }] },
      { dit: 'La montagne, avec ses deux sommets.', cibles: [{ p: MONT, nom: 'mont', fond: 'A', z: 1 }] },
      { dit: 'Son reflet : la même, la tête en bas ! Aussi loin sous l’eau que la montagne est haute.', guide: 'reperes', aide: 'Le grand sommet est en haut à droite : son reflet est tout en bas, juste dessous.', cibles: function (J) { return [{ p: refl(J, 'mont', MONT), nom: 'rmont', fond: 'A-', alpha: 0.62, encre: '#4b4a86', plat: true, ep: 6, z: 0 }]; } },
      { dit: 'Un grand sapin sur la rive : trois étages de branches, bien pointus.', aide: 'Monte par la gauche, en zigzag, jusqu’à la pointe, puis redescends par la droite.', cibles: [{ p: PIN, nom: 'pin', fond: 'B', z: 3 }] },
      { q: 'touche', dit: 'Avant de le refléter : où sera le reflet de la pointe du sapin ? Touche l’eau.', bon: function (J) { var b = T.boite(J.de('pin').length ? J.de('pin') : PIN); return [b.cx, 2 * EAU - b.y]; },
        juge: function (x, y, J) { var b = T.boite(J.de('pin').length ? J.de('pin') : PIN), f = 2 * EAU - b.y; return Math.hypot(x - b.cx, y - f) < 58 ? true : Math.abs(x - b.cx) > 58 ? 'Le reflet est juste en dessous, pas sur le côté.' : y < f ? 'Plus bas : autant sous l’eau que le sapin est haut au-dessus.' : 'Pas si bas : compare avec la hauteur du sapin.'; },
        montre: function (c, J, a) { var b = T.boite(J.de('pin').length ? J.de('pin') : PIN), d = EAU - b.y; K.trait(c, [[b.cx, EAU], [b.cx, EAU - d * a]], '#ffe14d', 8); K.trait(c, [[b.cx, EAU], [b.cx, EAU + d * a]], '#f2603c', 8); }, fait: 'Oui ! La même distance au-dessus et au-dessous.' },
      { dit: 'Dessine tout le reflet du sapin.', guide: 'reperes', aide: 'Les branches qui pointaient vers le bas pointent maintenant vers le haut.', cibles: function (J) { return [{ p: refl(J, 'pin', PIN), nom: 'rpin', fond: 'B-', alpha: 0.7, encre: '#2b3f5c', plat: true, ep: 6, z: 2 }]; } },
      { dit: 'La lune, dans le ciel. Et son reflet, tout en bas.', guide: 'reperes', aide: 'Le reflet de la lune est juste sous elle, à la même distance du bord de l’eau.', cibles: [{ p: LUNE, nom: 'lune', fond: '#fff1b8', encre: '#d9b85a', z: 0 }, { p: ferme(reflet(LUNE)), nom: 'rlune', fond: '#ffe9a0', alpha: 0.8, encre: '#c9a86a', ep: 6, z: 0 }] },
      { dit: 'Une petite île au milieu du lac. Elle est basse, donc son reflet est court.', guide: 'reperes', cibles: [{ p: suite([[[330, 560], [400, 520], [470, 530], [560, 560]]]), nom: 'ile', fond: '#8a7a4c', z: 6 }, { p: suite([[[330, 572], [400, 612], [470, 602], [560, 572]]]), nom: 'rile', fond: '#5c5a52', alpha: 0.7, encre: '#3a3f66', plat: true, ep: 6, z: 5 }] }
    ]
  });

  /* ───── 4. le portrait : les mesures du visage ───── */
  function oeilA(x) { return ferme(suite([[[x - 42, 402], [x, 374], [x + 42, 402]], [[x + 42, 402], [x, 422], [x - 42, 402]]])); }
  neuf.push({
    id: 'portrait', titre: 'Le portrait', nom: 'ton portrait', intro: 'Un visage se mesure avant de se dessiner.',
    savoir: 'Les yeux sont au milieu de la tête. Le nez finit à mi-chemin entre les yeux et le menton. Entre les deux yeux, il y a la place d’un œil.', anime: 'Bonjour !',
    teintes: { A: ['#4a2f22', '#c9813c', '#e8c25a', '#2b2b3a'], B: ['#f3cba4', '#d99e6c', '#8d5a3b', '#ffe0c8'], C: ['#4d9be6', '#e2574c', '#4cae72'] },
    decor: function (c, t) { K.ciel(c, '#cfe6df', '#f6efdc'); for (var i = 0; i < 9; i++) K.rond(c, 90 + (i * 211) % 860, 90 + (i * 157) % 620, 34 + 8 * sin(t + i), ['#bcdccf', '#f3dfb8', '#e9d0d4'][i % 3]); },
    bouge: function (x, y, t) { return rot(x, y, 500, 770, 0.035 * sin(t * 1.4) * dep(t)); }, cligne: cligne,
    etapes: [
      { dit: 'La tête : un grand ovale, plus haut que large.', cibles: [{ p: E(500, 400, 210, 280), nom: 'tete', fond: 'B', z: 2 }] },
      { q: 'touche', dit: 'À quelle hauteur sont les yeux ? Touche la tête à cette hauteur.', bon: function () { return [500, 400]; }, juge: function (x, y) { return Math.abs(x - 500) > 215 ? 'Touche l’ovale de la tête.' : y < 355 ? 'Plus bas ! Au-dessus des yeux, il y a tout le front et les cheveux.' : y > 445 ? 'Plus haut ! Il faut garder la place du nez et de la bouche.' : true; },
        montre: function (c, J, a) { K.trait(c, [[500, 400], [500, 400 - 280 * a]], '#ffe14d', 9); K.trait(c, [[500, 400], [500, 400 + 280 * a]], '#f2603c', 9); }, fait: 'Oui, exactement au milieu !' },
      { dit: 'Trois lignes légères : l’axe du visage, la ligne des yeux au milieu, et le bas du nez, à mi-chemin du menton.', cibles: [{ p: L(500, 125, 500, 675), nom: 'a', cons: true, z: 9 }, { p: L(295, 400, 705, 400), nom: 'b', cons: true, z: 9 }, { p: L(340, 540, 660, 540), nom: 'c', cons: true, z: 9 }] },
      { dit: 'Les yeux : deux amandes sur la ligne. Entre elles, laisse la largeur d’un œil.', cibles: [{ p: oeilA(416), nom: 'oeil', fond: '#fffdf7', z: 3 }, { p: oeilA(584), nom: 'oeil', fond: '#fffdf7', z: 3 }] },
      { dit: 'Deux points pour les yeux, et deux sourcils qui s’arrondissent au-dessus.', guide: 'reperes', cibles: [{ pt: [416, 398], r: 20, nom: 'oeil', oeil: true, z: 4 }, { pt: [584, 398], r: 20, nom: 'oeil', oeil: true, z: 4 }, { p: C([[362, 345], [410, 322], [466, 340]]), nom: 'sour', encre: 'A', ep: 15, z: 4 }, { p: C([[534, 340], [590, 322], [638, 345]]), nom: 'sour', encre: 'A', ep: 15, z: 4 }] },
      { dit: 'Le nez descend jusqu’à sa ligne. La bouche est juste en dessous, pas trop près du menton.', guide: 'reperes', cibles: [{ p: C([[482, 430], [470, 490], [452, 528], [500, 546], [548, 528]]), nom: 'nez', ep: 8, z: 4 }, { p: ferme(suite([[[425, 598], [470, 584], [500, 592], [530, 584], [575, 598]], [[575, 598], [540, 628], [500, 634], [460, 628], [425, 598]]])), nom: 'bouche', fond: '#d9605c', z: 4 }] },
      { dit: 'Les oreilles vont de la ligne des yeux au bas du nez.', cibles: [{ p: C([[298, 392], [262, 385], [250, 440], [270, 510], [306, 535]]), nom: 'or', fond: 'B', z: 1 }, { p: C([[702, 392], [738, 385], [750, 440], [730, 510], [694, 535]]), nom: 'or', fond: 'B', z: 1 }] },
      { dit: 'Le cou et les épaules : descends tout droit, puis pars vers le côté.', guide: 'reperes', cibles: [{ p: C([[430, 640], [428, 700], [370, 735], [240, 780]]), nom: 'cou', z: 0 }, { p: C([[570, 640], [572, 700], [630, 735], [760, 780]]), nom: 'cou2', fond: 'C', z: -1, poly: function (J, p) { return T.assemble([J.de('cou').length ? J.de('cou') : [[430, 640]], T.assemble(p.s)]); } }] },
      { dit: 'Pour finir, les cheveux : ils dépassent un peu de l’ovale, et la frange tombe sur le front.', aide: 'Monte autour du crâne, redescends, puis reviens par la frange.', cibles: [{ p: ferme(suite([[[284, 400], [262, 250], [345, 115], [500, 78], [655, 115], [738, 250], [716, 400]], [[716, 400], [690, 300], [620, 225]], [[620, 225], [520, 268], [400, 262]], [[400, 262], [320, 300], [284, 400]]])), nom: 'chev', fond: 'A', z: 5 }] }
    ]
  });

  /* ───── 5. la grimpeuse ou le grimpeur : un corps en action, vu de dos ───── */
  var BRG = G([[448, 278], [335, 262], [300, 130]]), JAG = G([[405, 450], [275, 480], [290, 630]]), JAD = G([[455, 455], [572, 565], [520, 705]]), BRD = G([[520, 284], [628, 335], [690, 215]]), TIENT = [[300, 130], [290, 630], [520, 705], [690, 215]];
  function prise(c, x, y, f, a) { c.save(); c.translate(x, y); c.rotate(a || 0); K.rond(c, 0, 5, 38, 'rgba(43,33,64,.25)', 25); K.rond(c, 0, 0, 38, f, 25); K.rond(c, -10, -8, 10, 'rgba(255,255,255,.4)', 6); K.rond(c, 4, 2, 5, 'rgba(43,33,64,.5)'); c.restore(); }
  neuf.push({
    id: 'grimpe', titre: 'L’escalade', nom: 'ton personnage', intro: 'Quelqu’un qui grimpe, vu de dos.',
    savoir: 'Le coude est à peu près au milieu du bras, et le genou au milieu de la jambe. Si l’un des deux bras est plus long que l’autre, cela se voit tout de suite.', anime: 'Une prise, puis une autre…',
    teintes: { A: ['#ef5b4c', '#4d7fd6', '#ffb52e', '#4cae72'], B: ['#3f4a78', '#6b5a4a', '#2f7d74'], C: ['#f3cba4', '#d99e6c', '#8d5a3b'] },
    decor: function (c) { K.ciel(c, '#d9cbb8', '#c4b29c'); K.poly(c, [[-40, -40], [380, -40], [250, 420], [-40, 560]], '#cdbda8'); K.poly(c, [[700, -40], [1040, -40], [1040, 840], [820, 840], [900, 380]], '#b8a58e'); [[120, 200, '#8e63d6'], [150, 520, '#f08ab5'], [860, 640, '#8e63d6'], [640, 90, '#9ad14b'], [80, 720, '#49b6e8'], [300, 105, '#ffc83d'], [285, 668, '#49b6e8'], [522, 742, '#ffc83d']].forEach(function (q, i) { prise(c, q[0], q[1], q[2], i); }); prise(c, 690, 190, '#f2603c', 0.3); prise(c, 880, 110, '#f2603c', -0.2); prise(c, 850, 440, '#f2603c', 0.6); },
    bouge: function (x, y, t) { var m = 1e9; TIENT.forEach(function (q) { m = Math.min(m, Math.hypot(x - q[0], y - q[1])); }); var k = Math.min(1, m / 170) * dep(t); return [x + 15 * k * sin(t * 1.7), y - 20 * k * (0.5 - 0.5 * cos(t * 2.3))]; },
    etapes: [
      { dit: 'D’abord la ligne d’action : une seule courbe, de la tête au pied qui pousse. Et l’ovale de la tête.', cibles: [{ p: C([[478, 235], [462, 340], [432, 450], [505, 580], [520, 705]]), nom: 'act', cons: true, z: 9 }, { p: E(478, 185, 44, 54), nom: 'tc', cons: true, z: 9 }] },
      { dit: 'Le bras gauche et les deux jambes, en bâtons. Le coude et les genoux sont pliés, au milieu.', aide: 'Va de l’épaule au coude, puis à la main. De la hanche au genou, puis au pied.', cibles: [{ p: BRG, nom: 'b1', cons: true, z: 9 }, { p: JAG, nom: 'j1', cons: true, z: 9 }, { p: JAD, nom: 'j2', cons: true, z: 9 }] },
      { q: 'touche', dit: 'Trois prises rouges à droite. Laquelle la main droite peut-elle attraper ? Compare avec l’autre bras.', bon: function () { return [690, 190]; }, juge: function (x, y) { return Math.hypot(x - 690, y - 195) < 62 ? true : Math.hypot(x - 880, y - 110) < 70 || Math.hypot(x - 850, y - 440) < 70 ? 'Trop loin : ce bras serait bien plus long que l’autre.' : 'Touche une des trois prises rouges.'; },
        montre: function (c, J, a) { c.strokeStyle = '#ffe14d'; c.lineWidth = 9; c.beginPath(); c.arc(520, 284, 250, -1.4, -1.4 + 2.2 * a); c.stroke(); }, fait: 'Oui : ses deux bras ont la même longueur.' },
      { dit: 'Le bras droit : de l’épaule au coude, puis à la prise. Aussi long que l’autre !', guide: 'reperes', cibles: [{ p: BRD, nom: 'b2', cons: true, z: 9 }] },
      { dit: 'Habille ton personnage. Le dos : large aux épaules, plus étroit à la taille.', cibles: [{ p: ferme(suite([[[440, 250], [480, 262], [530, 262]], [[530, 262], [520, 350], [482, 462]], [[482, 462], [430, 470], [382, 455]], [[382, 455], [410, 350], [440, 250]]])), nom: 'dos', fond: 'A', z: 4 }] },
      { dit: 'Les jambes : repasse sur les bâtons, le pantalon se met tout seul.', cibles: [membre(JAG, 'j1', 'B', 46, 2), membre(JAD, 'j2', 'B', 46, 2)] },
      { dit: 'Les deux bras, de l’épaule jusqu’à la prise.', cibles: [membre(BRG, 'b1', 'C', 30, 3), membre(BRD, 'b2', 'C', 30, 3)] },
      { dit: 'Les cheveux : l’ovale de la tête, vu de dos. Puis la corde, qui monte depuis la ceinture.', guide: 'reperes', cibles: [{ p: E(478, 185, 46, 56), nom: 'chev', fond: '#5a3b2a', z: 5 }, { p: C([[435, 445], [570, 300], [590, 160], [560, 40]]), nom: 'corde', encre: '#f6f0d8', ep: 11, z: 6 }] },
      { dit: 'Les deux mains et les deux pieds : quatre points, bien posés sur les prises.', cibles: [{ pt: [300, 128], r: 21, nom: 'm', encre: 'C', z: 7 }, { pt: [690, 213], r: 21, nom: 'm', encre: 'C', z: 7 }, { pt: [290, 632], r: 25, nom: 'm', encre: '#e8632e', z: 7 }, { pt: [520, 707], r: 25, nom: 'm', encre: '#e8632e', z: 7 }] }
    ]
  });

  /* ───── 6. le château : des volumes au-dessus de l'œil, une seule lumière ───── */
  function tour(x0, x1, y, b) { var m = (x0 + x1) / 2; return suite([[[x0, b], [x0, y]], arcE(m, y, m - x0, 28, 180, 360), [[x1, y], [x1, b]]]); }
  function cone(x0, x1, y, s) { var m = (x0 + x1) / 2; return ferme(suite([[[x0 - 32, y + 14], [m, s]], [[m, s], [x1 + 32, y + 14]], arcE(m, y + 14, m - x0 + 32, 32, 360, 180)])); }
  function versant(x0, x1, y, s, b) { var m = (x0 + x1) / 2, l = (x1 - x0) * 0.34; return function () { return G([[m, s + 14], [x1 + 30, y + 13], [x1, y + 6], [x1, b], [x1 - l, b], [x1 - l, y - 4], [m + 26, y - 14]], true); }; }
  neuf.push({
    id: 'chateau', titre: 'Le château', nom: 'ton château', intro: 'Des cylindres, des cônes, et une seule lumière.',
    savoir: 'Plus haut que nos yeux, un cercle s’arrondit vers le haut. Plus bas, il s’arrondit vers le bas. Et toutes les ombres sont du même côté, à l’opposé de la lumière.', anime: 'Les drapeaux se lèvent !',
    teintes: { A: ['#4d7fd6', '#c9573f', '#7d5bd0', '#3f8f77'], B: ['#e6d6bb', '#d5d8e2', '#eac9ae'] },
    decor: function (c, t) { K.ciel(c, '#9fd6f5', '#fdf3da', 660); K.rond(c, 95, 95, 54, '#ffd75e'); K.nuage(c, 520 + 16 * sin(t * 0.4), 90, 0.7); K.colline(c, 610, 24, 0.6, '#b8d9a0'); K.colline(c, 660, 6, 1, '#93c47d'); K.poly(c, [[500, 660], [562, 660], [700, 840], [380, 840]], '#e0cba4'); },
    devant: function (c, t, J, o) { if (!o.fini) return; [[360, 112], [710, 62]].forEach(function (q, i) { K.trait(c, [q, [q[0], q[1] - 52]], K.ENCRE, 7); var r = [[q[0], q[1] - 52]], j, w = 5 * sin(t * 6 + i) * dep(t); for (j = 0; j <= 4; j++) r.push([q[0] + 62 * j / 4, q[1] - 40 + (j % 2 ? w : -w) * j / 3]); r.push([q[0], q[1] - 24]); K.poly(c, r, '#ffc83d'); }); },
    bouge: function (x, y, t) { return [x, 660 + (y - 660) * (1 + 0.012 * sin(t * 3) * dep(t))]; },
    etapes: [
      { dit: 'La première tour est un cylindre. Monte tout droit, fais un arrondi vers le haut, et redescends.', cibles: [{ p: tour(260, 460, 340, 660), nom: 't1', fond: 'B', z: 2 }] },
      choix({ dit: 'Des pierres font le tour, plus haut que nos yeux. Quelle ligne dessine leur rang ?', fait: 'Oui ! En dessous de nos yeux, ce serait l’inverse, comme pour une tasse.' }, [[820, 230, 60], [820, 400, 0], [820, 570, -60]], 2, ['Cette ligne-là, c’est pour un rang plus bas que nos yeux.', 'Une ligne droite ferait un mur plat, pas une tour ronde.']),
      { dit: 'Trace deux rangs de pierres. Celui du haut, plus loin de nos yeux, est plus arrondi.', guide: 'reperes', cibles: [{ p: arcE(360, 437, 98, 21, 180, 360), nom: 'rang', encre: 'B-', ep: 7, z: 3 }, { p: arcE(360, 555, 98, 10, 180, 360), nom: 'rang', encre: 'B-', ep: 7, z: 3 }] },
      { dit: 'Le toit est un cône : une pointe, juste au-dessus du milieu de la tour.', cibles: [{ p: cone(260, 460, 340, 110), nom: 'c1', fond: 'A', z: 4 }] },
      { dit: 'Une deuxième tour, plus haute et plus large.', guide: 'reperes', aide: 'La même forme que la première, un peu plus grande.', cibles: [{ p: tour(595, 825, 300, 660), nom: 't2', fond: 'B', z: 2 }] },
      { dit: 'Et son toit.', guide: 'reperes', cibles: [{ p: cone(595, 825, 300, 60), nom: 'c2', fond: 'A', z: 4 }] },
      { dit: 'Le mur entre les deux tours, puis la porte, arrondie en haut.', cibles: [{ p: L(462, 470, 594, 470), nom: 'mur', fond: 'B', poly: function () { return G([[455, 470], [600, 470], [600, 660], [455, 660]], true); }, z: 1 }, { p: ferme(suite([[[495, 658], [495, 585]], arcE(530, 585, 35, 38, 180, 360), [[565, 585], [565, 658]], [[565, 658], [495, 658]]])), nom: 'porte', fond: '#7a4c33', z: 2 }] },
      ombre({ dit: 'Le soleil est à gauche. Fonce le côté droit de la première tour, du toit jusqu’en bas.', aide: 'Reste sur le bord droit de la tour de gauche.', trop: 'Ce côté-là regarde le soleil.', suite: ['Continue, jusqu’en bas de la tour.', 'Encore un peu, le toit aussi.'], ep: 34, z: 6 }, versant(260, 460, 340, 110, 660), function () { return semis(262, 352, 360, 650); }),
      ombre({ dit: 'Et sur la grande tour ? La lumière n’a pas bougé.', aide: 'Même lumière, donc même côté : le bord droit.', trop: 'Le soleil éclaire ce côté-là.', fait: 'Toutes les ombres sont du même côté : tout tient ensemble.', suite: ['Continue, tout le long.', 'Encore un peu, le toit aussi.'], ep: 38, nom: 'ombre2', z: 6 }, versant(595, 825, 300, 60, 660), function () { return semis(600, 700, 320, 650); })
    ]
  });

  /* ───── 7. la main ───── */
  function doigt(x0, x1, y, b0, b1, d) { var m = (x0 + x1) / 2 + d; return suite([[[x0, b0], [x0 + d * 0.5, (b0 + y) / 2], [x0 + d, y + 32]], arcE(m, y + 32, (x1 - x0) / 2, 32, 180, 360), [[x1 + d, y + 32], [x1 + d * 0.5, (b1 + y) / 2], [x1, b1]]]); }
  var PAUME = [[368, 430], [440, 410], [502, 405], [564, 415], [632, 445], [640, 560], [606, 690], [600, 772], [402, 772], [396, 690], [352, 600]];
  neuf.push({
    id: 'main', titre: 'La main', nom: 'ta main', intro: 'Pose ta main à côté de l’écran, et regarde-la bien.',
    savoir: 'Le majeur est presque aussi long que la paume. Le bout des doigts dessine un arc, et le pouce part de plus bas que les autres.', anime: 'Coucou !',
    teintes: { A: ['#f3cba4', '#d99e6c', '#8d5a3b', '#ffe0c8'], B: ['#ef5b4c', '#4d9be6', '#ffc83d', '#8e63d6'] },
    decor: function (c, t) { K.ciel(c, '#bfe3ef', '#eef8ee'); for (var i = 0; i < 12; i++) { var a = i * PI / 6 + t * 0.12; K.poly(c, [[500, 470], [500 + 900 * cos(a), 470 + 900 * sin(a)], [500 + 900 * cos(a + 0.26), 470 + 900 * sin(a + 0.26)]], 'rgba(255,255,255,.3)'); } },
    bouge: function (x, y, t) { return rot(x, y, 500, 800, 0.16 * sin(t * 4) * dep(t) * (0.6 + 0.4 * sin(t * 0.8))); },
    etapes: [
      { dit: 'La paume : une forme presque carrée, un peu plus étroite vers le poignet.', cibles: [{ p: G([[368, 425], [632, 425], [606, 690], [396, 690]], true), nom: 'c1', cons: true, z: 9 }] },
      { q: 'touche', dit: 'Le majeur est presque aussi long que la paume. Jusqu’où monte-t-il ? Touche sa pointe.', bon: function () { return [505, 178]; }, juge: function (x, y) { return Math.abs(x - 505) > 90 ? 'Le majeur est au milieu de la main.' : y > 232 ? 'Plus haut ! Mesure la paume avec tes doigts, puis reporte cette longueur.' : y < 122 ? 'Un peu moins haut : pas plus long que la paume.' : true; },
        montre: function (c, J, a) { K.trait(c, [[470, 425], [470, 425 + 260 * a]], '#ffe14d', 9); K.trait(c, [[505, 420], [505, 420 - 240 * a]], '#f2603c', 9); }, fait: 'Bien mesuré !' },
      { dit: 'L’arc des doigts : une courbe légère, qui passe par cette pointe et descend de chaque côté.', cibles: [{ p: C([[330, 300], [410, 205], [505, 175], [600, 215], [680, 320]]), nom: 'c2', cons: true, z: 9 }] },
      { dit: 'Le majeur, puis l’auriculaire, le petit doigt. Chacun touche l’arc et s’arrondit au bout.', cibles: [{ p: doigt(442, 502, 178, 412, 408, 6), nom: 'd3', fond: 'A', plat: true, z: 3 }, { p: doigt(566, 618, 272, 425, 445, 34), nom: 'd5', fond: 'A', plat: true, z: 3 }] },
      { dit: 'Entre les deux et à côté : l’annulaire et l’index.', guide: 'reperes', aide: 'Monte, tourne sur l’arc, et redescends à côté du doigt voisin.', cibles: [{ p: doigt(504, 562, 208, 408, 420, 20), nom: 'd4', fond: 'A', plat: true, z: 2 }, { p: doigt(378, 440, 214, 425, 412, -14), nom: 'd2', fond: 'A', plat: true, z: 2 }] },
      { dit: 'Le pouce part de plus bas, sur le côté. Il s’écarte des autres.', cibles: [{ p: suite([[[368, 640], [300, 560], [222, 452]], [[222, 452], [212, 422], [232, 400], [262, 404]], [[262, 404], [318, 462], [372, 490]]]), nom: 'd1', fond: 'A', plat: true, z: 1 }] },
      { dit: 'Le bord de la main et le poignet : un trait de chaque côté.', guide: 'reperes', cibles: [{ p: C([[366, 634], [396, 690], [402, 768]]), nom: 'pg', z: 5 }, { p: C([[620, 446], [638, 560], [606, 690], [600, 768]]), nom: 'pd', fond: 'A', plat: true, z: 4, poly: function () { return PAUME; } }] },
      { dit: 'Les lignes de ta paume : regarde ta main, et dessine ces trois courbes.', guide: 'reperes', cibles: [{ p: C([[425, 472], [450, 560], [425, 670]]), nom: 'pli', encre: 'A-', ep: 7, z: 6 }, { p: C([[430, 465], [510, 520], [606, 560]]), nom: 'pli', encre: 'A-', ep: 7, z: 6 }, { p: C([[470, 455], [540, 480], [612, 485]]), nom: 'pli', encre: 'A-', ep: 7, z: 6 }] },
      { dit: 'Un bracelet au poignet : deux courbes, comme sur un cylindre.', guide: 'reperes', cibles: [{ p: C([[402, 706], [500, 722], [604, 706]]), nom: 'br', z: 7 }, { p: C([[402, 742], [500, 758], [602, 742]]), nom: 'br2', fond: 'B', z: 6, poly: function (J, p) { return T.assemble([J.de('br').length ? J.de('br') : [[402, 706]], T.assemble(p.s)]); } }] }
    ]
  });

  /* ───── 8. le cheval ───── */
  neuf.push({
    id: 'cheval', titre: 'Le cheval', nom: 'ton cheval', intro: 'Le plus difficile de tous. Tu es prêt ? On construit !',
    savoir: 'Sans la tête et l’encolure, un cheval vu de côté tient à peu près dans un carré : il est presque aussi long que haut.', anime: 'Le voilà qui trotte sur place !',
    teintes: { A: ['#a8683c', '#d9b98a', '#6b6f8f', '#e8e2d6'], B: ['#3a2a2a', '#f3e3b8', '#8a4a2c'] },
    decor: function (c, t) { K.ciel(c, '#a9dcf6', '#fbf6dc', 640); K.nuage(c, 90 + 14 * sin(t * 0.4), 110, 0.8); K.colline(c, 560, 30, 0.4, '#c3dfa6'); K.colline(c, 655, 6, 1, '#93c47d'); [60, 175, 860, 960].forEach(function (x) { K.boite(c, x, 560, 20, 130, 6, '#b98455'); }); [[-20, 200], [850, 1040]].forEach(function (q) { K.boite(c, q[0], 590, q[1] - q[0], 16, 6, '#d2a273'); K.boite(c, q[0], 635, q[1] - q[0], 16, 6, '#d2a273'); }); K.rond(c, 490, 712, 260, 'rgba(43,33,64,.16)', 20); },
    bouge: function (x, y, t, n) { var h = 9 * Math.abs(sin(t * 4)) * dep(t), a = /^p[12]$/.test(n) ? 1 : -1; if (n[0] === 'p') { var f = Math.max(0, (y - 440) / 260); return [x + 26 * f * sin(t * 4) * a * dep(t), y - h * (1 - f) - 22 * f * Math.max(0, sin(t * 4 + 1.2) * a) * dep(t)]; } if (n === 'queue') return [x + 26 * Math.max(0, (y - 290) / 300) * sin(t * 2.6) * dep(t), y - h]; if (n === 'tete' || n === 'crin' || n === 'oeil') { var q = rot(x, y, 640, 330, 0.045 * sin(t * 4 + 0.6) * dep(t)); return [q[0], q[1] - h]; } return [x, y - h]; }, cligne: cligne,
    etapes: [
      { dit: 'Un grand carré léger : le corps et les pattes tiendront dedans.', cibles: [{ p: G([[275, 255], [715, 255], [715, 700], [275, 700]], true), nom: 'k', cons: true, z: 9 }] },
      { dit: 'En haut du carré, deux ovales : la croupe à gauche, le poitrail à droite.', cibles: [{ p: E(375, 360, 95, 100), nom: 'o1', cons: true, z: 9 }, { p: E(612, 365, 95, 108), nom: 'o2', cons: true, z: 9 }] },
      { dit: 'Le corps fait le tour des deux ovales. Le dos se creuse un peu entre les deux.', cibles: [{ p: C([[280, 350], [310, 280], [380, 256], [500, 284], [610, 254], [695, 315], [706, 400], [630, 470], [500, 462], [385, 462], [300, 430]], true), nom: 'corps', fond: 'A', z: 2 }] },
      { dit: 'L’encolure monte, large en bas et fine en haut, puis la tête descend en biais.', aide: 'Pars du dos, monte jusqu’à la nuque, descends jusqu’au museau, puis reviens sous la gorge.', cibles: [{ p: suite([[[575, 268], [650, 185], [728, 108]], [[728, 108], [790, 128], [842, 200], [885, 262]], [[885, 262], [876, 300], [836, 302]], [[836, 302], [790, 262], [750, 245]], [[750, 245], [728, 310], [704, 385]]]), nom: 'tete', fond: 'A', z: 3 }] },
      { dit: 'Les deux pattes les plus proches de nous. Celle de derrière fait un coude vers l’arrière.', aide: 'Patte arrière : descends vers la gauche, puis reviens, et finis tout droit jusqu’au sol.', cibles: [membre(C([[345, 430], [300, 530], [332, 600], [322, 690]]), 'p1', 'A', 34, 1), membre(C([[655, 440], [662, 560], [655, 620], [658, 690]]), 'p2', 'A', 34, 1)] },
      { dit: 'Les deux pattes de l’autre côté : pareilles, un peu décalées, plus sombres.', guide: 'reperes', cibles: [membre(C([[425, 440], [388, 530], [418, 600], [408, 682]]), 'p3', 'A-', 30, 0), membre(C([[585, 450], [580, 560], [576, 620], [578, 682]]), 'p4', 'A-', 30, 0)] },
      { dit: 'L’oreille pointue, l’œil sur le côté de la tête, et le naseau tout au bout.', cibles: [{ p: G([[722, 118], [728, 52], [768, 118]]), nom: 'tete', fond: 'A', z: 4 }, { pt: [792, 178], r: 13, nom: 'oeil', oeil: true, z: 5 }, { pt: [862, 268], r: 9, nom: 'oeil', z: 5 }] },
      { dit: 'La crinière, le long de l’encolure. Et la grande queue, qui retombe.', guide: 'reperes', cibles: [{ p: ferme(suite([[[728, 100], [640, 150], [560, 258]], [[560, 258], [612, 285], [640, 262]], [[640, 262], [690, 215], [728, 100]]])), nom: 'crin', fond: 'B', z: 4 }, { p: ferme(suite([[[292, 300], [215, 330], [192, 470], [222, 600]], [[222, 600], [258, 500], [262, 410], [292, 300]]])), nom: 'queue', fond: 'B', z: 1 }] },
      ombre({ dit: 'La lumière vient d’en haut. Fonce le dessous du ventre.', aide: 'Va et viens tout en bas du corps, entre les pattes.', trop: 'Le dos, lui, est en pleine lumière.', fait: 'Le ventre s’arrondit. Quel beau travail !', suite: ['Continue, d’une patte à l’autre.', 'Encore un peu.'], ep: 34, z: 3 }, function () { return C([[310, 405], [500, 412], [690, 400], [630, 468], [500, 460], [385, 460]], true); }, function () { return semis(300, 700, 270, 370); })
    ]
  });

  neuf.forEach(function (l) { l.age = 9; }); LE[9] = neuf;
})();
