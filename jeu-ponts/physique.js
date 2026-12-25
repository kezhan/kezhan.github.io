// Les bâtisseurs de ponts : la physique, sans dessin ni page. Le même fichier sert au jeu (window.Physique)
// et au script verifier.js (node), pour que les chantiers soient jugés par le code qui tourne chez l'enfant.
//  - treillis : des nœuds pesants reliés par des poutres élastiques (XPBD à petits pas). Chaque poutre connaît
//    l'effort qui la traverse ; au-delà de sa résistance elle casse. Un carré sans diagonale se couche tout seul.
//  - pile de blocs : une pile tient si, à chaque étage, le centre de gravité de ce qui est au-dessus tombe sur l'appui.
//  - balance : un bras sur un pivot, moment = poids × distance.
(function (racine) {
  'use strict';
  var P = {};
  P.L = 1200; P.H = 700;      // le monde, en unités de dessin
  P.SOL = 380;                // hauteur des berges et du tablier
  P.EAU = 545;                // surface de la rivière
  P.G = 1400;                 // pesanteur
  P.RESISTANCE = 21;          // effort qu'une poutre supporte, en « masses »
  P.RAIDEUR = 90;             // masses par unité d'allongement
  P.RHO = 0.006;              // masse d'une poutre par unité de longueur
  P.VITESSE = 150;
  P.FLECHE = 46;              // au-delà, le tablier est trop creusé pour rouler
  P.SOUS_PAS = 16;

  P.VEHICULES = {
    trottinette: { masse: 3, emp: 34, animal: 'souris' },
    voiture: { masse: 6, emp: 56, animal: 'lapin' },
    camionnette: { masse: 9, emp: 70, animal: 'renard' },
    camion: { masse: 13, emp: 92, animal: 'ours' },
    grenouille: { masse: 7, emp: 0, animal: 'grenouille', sauteur: true }
  };
  P.vehicule = function (v) {
    if (typeof v !== 'string') return v;
    var d = P.VEHICULES[v], o = { nom: v }; for (var k in d) o[k] = d[k]; return o;
  };
  // chantier libre : après le camion, des camions de plus en plus chargés
  P.vehiculeLibre = function (i) {
    var noms = ['trottinette', 'voiture', 'camionnette', 'camion'];
    if (i < 4) return P.vehicule(noms[i]);
    return { nom: 'camion', masse: 13 + 3 * (i - 3), emp: 92, animal: 'ours', charge: i - 3 };
  };

  // ---------- géométrie d'un chantier de poutres ----------
  P.geometrie = function (niv) {
    var pas = niv.pas || 100, larg = niv.portee * pas, x0 = 600 - larg / 2, ret = niv.retrait || 0;
    return {
      pas: pas, x0: x0, xG: x0 - ret, xD: x0 + larg + ret,
      x: function (c) { return x0 + c * pas; }, y: function (r) { return P.SOL + r * pas; }
    };
  };
  P.cle = function (c, r) { return c + ',' + r; };
  P.estAncre = function (niv, c, r) {
    for (var i = 0; i < niv.ancres.length; i++) if (niv.ancres[i][0] === c && niv.ancres[i][1] === r) return true;
    return false;
  };
  // les points où l'enfant peut accrocher une poutre
  P.points = function (niv) {
    var pts = [], c, r;
    for (r = niv.rangs[0]; r <= niv.rangs[1]; r++) for (c = 0; c <= niv.portee; c++) {
      var ancre = P.estAncre(niv, c, r);
      if (r > 0 && !ancre && (c === 0 || c === niv.portee) && !niv.retrait) continue;   // dans la falaise
      if (r > 0 && !ancre && P.SOL + r * (niv.pas || 100) > P.EAU - 30) continue;       // sous l'eau
      pts.push({ c: c, r: r, ancre: ancre });
    }
    return pts;
  };
  P.poutreValide = function (niv, p) {
    var dc = Math.abs(p[0] - p[2]), dr = Math.abs(p[1] - p[3]);
    if (dc > 1 || dr > 1 || dc + dr === 0) return false;
    var pts = P.points(niv), a = false, b = false;
    pts.forEach(function (q) { if (q.c === p[0] && q.r === p[1]) a = true; if (q.c === p[2] && q.r === p[3]) b = true; });
    return a && b;
  };
  P.memePoutre = function (p, q) {
    return (p[0] === q[0] && p[1] === q[1] && p[2] === q[2] && p[3] === q[3]) ||
           (p[0] === q[2] && p[1] === q[3] && p[2] === q[0] && p[3] === q[1]);
  };

  // le prix d'une poutre, en pièces : 10 le long d'un carreau, 14 en diagonale (c'est le rapport de leurs longueurs)
  P.prix = function (p) { return p[0] !== p[2] && p[1] !== p[3] ? 14 : 10; };
  P.cout = function (l) { return l.reduce(function (s, p) { return s + P.prix(p); }, 0); };
  // ce qui est posé tient-il dans ce que le chantier donne ? (poutres, câbles, pièces)
  P.permis = function (niv, l) {
    var cables = l.filter(function (p) { return p[4]; }).length;
    return l.length - cables <= niv.budget && cables <= (niv.cables || 0) && (!niv.pieces || P.cout(l) <= niv.pieces);
  };

  // ---------- treillis ----------
  P.creerTreillis = function (noeuds, poutres, monde) {
    var T = { n: [], b: [], t: 0, evenements: [] };
    noeuds.forEach(function (d) {
      T.n.push({ x: d.x, y: d.y, x0: d.x, y0: d.y, px: d.x, py: d.y, vx: 0, vy: 0, fx: 0, fy: 0, fixe: !!d.fixe, m: 0.25 });
    });
    poutres.forEach(function (d) {
      var a = T.n[d.a], b = T.n[d.b], L = Math.hypot(b.x - a.x, b.y - a.y);
      a.m += L * P.RHO / 2; b.m += L * P.RHO / 2;
      T.b.push({ a: d.a, b: d.b, L: L, route: !!d.route, fixe: !!d.fixe, cable: !!d.cable, casse: false, f: 0, pointe: 0, effort: 0, effortMax: 0, ref: d.ref });
    });
    var alpha = 1 / (P.RAIDEUR * P.G);
    T.sousPas = function (h) {
      var i, n, b, a, c, dx, dy, d, wa, wb, ws, lam, nx, ny, f, g = P.G * Math.min(1, T.t / 0.5), at = alpha / (h * h);
      for (i = 0; i < T.n.length; i++) {
        n = T.n[i]; if (n.fixe) continue;
        n.vx += n.fx / n.m * h; n.vy += (g + n.fy / n.m) * h;
        if (n.y > P.EAU) { n.vy -= g * 1.5 * h; n.vx *= 1 - 5 * h; n.vy *= 1 - 5 * h; }
        n.px = n.x; n.py = n.y; n.x += n.vx * h; n.y += n.vy * h;
      }
      for (i = 0; i < T.b.length; i++) {
        b = T.b[i]; if (b.casse) continue;
        a = T.n[b.a]; c = T.n[b.b]; dx = c.x - a.x; dy = c.y - a.y; d = Math.hypot(dx, dy) || 1e-6;
        if (b.cable && d < b.L) { b.f *= 0.97; b.effort = Math.abs(b.f) / P.RESISTANCE; continue; }      // un câble mou ne pousse pas
        wa = a.fixe ? 0 : 1 / a.m; wb = c.fixe ? 0 : 1 / c.m; ws = wa + wb;
        lam = -(d - b.L) / (ws + at); nx = dx / d; ny = dy / d;
        a.x -= wa * lam * nx; a.y -= wa * lam * ny; c.x += wb * lam * nx; c.y += wb * lam * ny;
        f = ws ? -lam / (h * h) / P.G : (d - b.L) * P.RAIDEUR;      // > 0 : la poutre est tirée
        b.f += (f - b.f) * 0.03; b.effort = Math.abs(b.f) / P.RESISTANCE;
        if (b.effort > b.effortMax) { b.effortMax = b.effort; b.pointe = b.f; }      // pointe > 0 : tirée au plus fort de l'essai
        if (b.effort > 1) { b.casse = true; T.evenements.push({ type: 'casse', poutre: i, x: (a.x + c.x) / 2, y: (a.y + c.y) / 2 }); }
      }
      for (i = 0; i < T.n.length; i++) {
        n = T.n[i]; if (n.fixe) continue;
        if (monde) {     // les falaises sont pleines
          if (n.x < monde.xG && n.y > P.SOL) { if (n.y - P.SOL < monde.xG - n.x) n.y = P.SOL; else n.x = monde.xG; }
          if (n.x > monde.xD && n.y > P.SOL) { if (n.y - P.SOL < n.x - monde.xD) n.y = P.SOL; else n.x = monde.xD; }
        }
        n.vx = (n.x - n.px) / h * (1 - 1.2 * h); n.vy = (n.y - n.py) / h * (1 - 1.2 * h);
        n.fx = 0; n.fy = 0;
      }
      for (i = 0; i < T.b.length; i++) {      // les poutres amortissent les vibrations le long de leur axe
        b = T.b[i]; if (b.casse) continue;
        a = T.n[b.a]; c = T.n[b.b]; dx = c.x - a.x; dy = c.y - a.y; d = Math.hypot(dx, dy) || 1e-6; if (b.cable && d < b.L) continue; nx = dx / d; ny = dy / d;
        wa = a.fixe ? 0 : 1 / a.m; wb = c.fixe ? 0 : 1 / c.m; ws = wa + wb; if (!ws) continue;
        f = ((c.vx - a.vx) * nx + (c.vy - a.vy) * ny) * 0.06 / ws;
        a.vx += wa * f * nx; a.vy += wa * f * ny; c.vx -= wb * f * nx; c.vy -= wb * f * ny;
      }
      T.t += h;
    };
    return T;
  };

  // ---------- un essai : le treillis du chantier + ce qui roule dessus ----------
  P.creerEssai = function (niv, ajoutees, vehicules) {
    var g = P.geometrie(niv), index = {}, noeuds = [], poutres = [];
    function noeud(c, r) {
      var k = P.cle(c, r);
      if (index[k] === undefined) { index[k] = noeuds.length; noeuds.push({ x: g.x(c), y: g.y(r), fixe: P.estAncre(niv, c, r) }); }
      return index[k];
    }
    (niv.fixes || []).forEach(function (p) { poutres.push({ a: noeud(p[0], p[1]), b: noeud(p[2], p[3]), route: p[1] === 0 && p[3] === 0, fixe: true, ref: p }); });
    (ajoutees || []).forEach(function (p) { poutres.push({ a: noeud(p[0], p[1]), b: noeud(p[2], p[3]), route: false, cable: !!p[4], ref: p }); });
    var T = P.creerTreillis(noeuds, poutres, g);
    var E = { T: T, g: g, niv: niv, etat: 'pose', t: 0, i: 0, cause: '', evenements: T.evenements, effortMax: 0 };
    E.mobiles = (vehicules || niv.vehicules).map(function (v) {
      v = P.vehicule(v);
      return { def: v, x: g.xG - 130 - 125 * (arguments[1] || 0), y: P.SOL, angle: 0, etat: 'attend', vx: 0, vy: 0, rot: 0, tChute: 0, saut: 0, tPose: 0 };
    });
    function appui(x) {
      if (x <= g.xG || x >= g.xD) return { y: P.SOL, sol: true };
      for (var i = 0; i < T.b.length; i++) {
        var b = T.b[i]; if (!b.route || b.casse) continue;
        var a = T.n[b.a], c = T.n[b.b], x1 = Math.min(a.x, c.x), x2 = Math.max(a.x, c.x);
        if (x >= x1 && x <= x2 && x2 - x1 > 1) { var t = (x - a.x) / (c.x - a.x); return { y: a.y + (c.y - a.y) * t, a: a, c: c, t: t, b: b }; }
      }
      return null;
    }
    function charger(s, poids, pousse) {
      if (!s || s.sol) return;
      s.a.fy += poids * (1 - s.t); s.c.fy += poids * s.t;
      if (pousse) { s.a.fx += pousse * (1 - s.t); s.c.fx += pousse * s.t; }
    }
    function tomber(m, cause) {
      m.etat = 'chute'; m.vx = P.VITESSE * 0.6; m.vy = 0; m.rot = 1.6; E.cause = E.cause || cause;
      T.evenements.push({ type: 'chute', x: m.x, y: m.y });
    }
    function rouler(m, h) {
      var d = m.def, e = d.emp / 2, s1, s2, W = d.masse * P.G;
      m.x += P.VITESSE * h;
      s1 = appui(m.x - e); s2 = appui(m.x + e);
      if (!s1 || !s2) return tomber(m, T.evenements.some(function (ev) { return ev.type === 'casse'; }) ? 'casse' : 'trou');
      if (Math.max(s1.y, s2.y) > P.SOL + P.FLECHE) return tomber(m, T.evenements.some(function (ev) { return ev.type === 'casse'; }) ? 'casse' : 'plie');
      charger(s1, W / 2); charger(s2, W / 2);
      m.y = (s1.y + s2.y) / 2; m.angle = Math.atan2(s2.y - s1.y, d.emp);
      if (m.x - e > g.xD + 50) m.etat = 'arrive';
    }
    // la grenouille : un bond depuis la berge, de petits pas sur le cadre, un bond vers l'autre berge
    function sauter(m, h) {
      var d = m.def, W = d.masse * P.G, xa = g.x0 + 28, xb = g.x0 + niv.portee * g.pas - 28, s;
      function bond(x1, x2, haut) {
        m.saut += h / 0.5; var u = Math.min(1, m.saut);
        m.x = x1 + (x2 - x1) * u; m.y = P.SOL - haut * 4 * u * (1 - u);
        if (u >= 1) { m.saut = 0; return true; } return false;
      }
      if (m.phase === undefined) m.phase = 0;
      if (m.phase === 0) { m.x += P.VITESSE * h; if (m.x >= g.xG - 12) { m.phase = 1; m.x1 = m.x; } }
      else if (m.phase === 1) { if (bond(m.x1, xa, 54)) { m.phase = 2; m.tPose = 0; T.evenements.push({ type: 'pose', x: m.x, y: P.SOL }); } }
      else if (m.phase === 2) {
        m.tPose += h; m.x += 80 * h; s = appui(m.x);
        if (!s) return tomber(m, 'casse');
        if (s.y > P.SOL + 26 || Math.abs(s.a.x - s.a.x0) > 26) return tomber(m, T.evenements.some(function (ev) { return ev.type === 'casse'; }) ? 'casse' : 'plie');
        charger(s, W * (m.tPose < 0.12 ? 2.2 : 1), W * 0.3);
        m.y = s.y - Math.abs(Math.sin(m.tPose * 9)) * 7;
        if (m.x >= xb) { m.phase = 3; m.x1 = m.x; }
      }
      else if (m.phase === 3) { if (bond(m.x1, g.xD + 14, 54)) m.phase = 4; }
      else { m.x += P.VITESSE * h; m.y = P.SOL; if (m.x > g.xD + 70) m.etat = 'arrive'; }
    }
    E.pas = function (dt) {
      var h = dt / P.SOUS_PAS, k, m, i, b;
      for (k = 0; k < P.SOUS_PAS; k++) {
        E.t += h;
        if (E.etat === 'pose' && E.t > 1.1) { E.etat = 'roule'; if (E.mobiles[0]) E.mobiles[0].etat = 'roule'; }
        m = E.mobiles[E.i];
        if (m && m.etat === 'roule') { if (m.def.sauteur) sauter(m, h); else rouler(m, h); }
        if (m && m.etat === 'arrive' && E.etat === 'roule') {
          if (E.i + 1 < E.mobiles.length) { E.i++; E.mobiles[E.i].etat = 'roule'; T.evenements.push({ type: 'passe', i: E.i - 1 }); }
          else { E.etat = 'reussi'; T.evenements.push({ type: 'passe', i: E.i }); }
        }
        if (m && m.etat === 'chute') {
          m.vy += P.G * h; m.x += m.vx * h; m.y += m.vy * h; m.angle += m.rot * h; m.tChute += h;
          if (m.y > P.EAU && !m.plouf) { m.plouf = true; T.evenements.push({ type: 'plouf', x: m.x, y: P.EAU, gros: m.def.masse }); }
          if (m.y > P.EAU + 10) { m.vy *= 1 - 9 * h; m.vx *= 1 - 5 * h; m.rot *= 1 - 5 * h; m.vy -= P.G * 1.25 * h; }
          if (m.tChute > 1.5 && E.etat !== 'rate') E.etat = 'rate';
        }
        T.sousPas(h);
      }
      for (i = 0; i < T.b.length; i++) { b = T.b[i]; if (b.effortMax > E.effortMax) E.effortMax = b.effortMax; }
    };
    E.fini = function () { return E.etat === 'reussi' || E.etat === 'rate'; };
    return E;
  };
  // joue un essai jusqu'au bout, sans rien dessiner
  P.simuler = function (niv, poutres, vehicules) {
    var E = P.creerEssai(niv, poutres, vehicules), n = 0;
    while (!E.fini() && n++ < 60 * 90) E.pas(1 / 60);
    var maxi = 0, ou = null;
    E.T.b.forEach(function (b) { if (b.effortMax > maxi) { maxi = b.effortMax; ou = b.ref; } });
    return { reussi: E.etat === 'reussi', essai: E, cause: E.cause, duree: E.t, effortMax: maxi, ou: ou, passes: E.etat === 'reussi' ? E.mobiles.length : E.i };
  };

  // la poutre sur laquelle interroger après la traversée : parmi celles que l'enfant a posées (pas les câbles, trop faciles)
  P.poutreDemandee = function (E, sens) {
    var l = E.T.b.filter(function (b) { return !b.fixe && !b.cable; }).sort(function (a, b) { return b.effortMax - a.effortMax; });
    return l.filter(function (b) { return b.effortMax > 0.08 && b.pointe > 0 === (sens === 'tire'); })[0] || l[0] || null;
  };

  // ---------- la planche (4 ans) ----------
  // La planche est posée sur la berge gauche avec un recouvrement fixe. Trop courte, elle bascule dans l'eau ;
  // trop longue, elle bute sur le rocher de l'autre berge et reste de travers.
  P.APPUI = 26;
  P.jugerPlanche = function (niv, longueur) {
    var bout = longueur - P.APPUI;                 // de combien elle dépasse du bord gauche
    if (bout < niv.portee + 16) return 'courte';
    if (bout > niv.portee + niv.rocher) return 'longue';
    return 'bonne';
  };

  // ---------- la pile de blocs (4 ans) ----------
  // base {x, l} ; blocs du bas vers le haut {x, l, h} (x = centre) ; charge {poids, x} posée tout en haut.
  // Renvoie null si tout tient, sinon { etage, cote, pivot } : l'étage qui bascule, de quel côté, autour de quel point.
  P.DENSITE = 1;
  P.jugerPile = function (base, blocs, charge) {
    for (var i = 0; i < blocs.length; i++) {
      var dessous = i ? blocs[i - 1] : base, b = blocs[i];
      var g = Math.max(b.x - b.l / 2, dessous.x - dessous.l / 2), d = Math.min(b.x + b.l / 2, dessous.x + dessous.l / 2);
      var m = 0, mx = 0;
      for (var j = i; j < blocs.length; j++) { var mm = blocs[j].l * blocs[j].h * P.DENSITE; m += mm; mx += mm * blocs[j].x; }
      if (charge) { m += charge.poids; mx += charge.poids * charge.x; }
      var cg = mx / m;
      if (d <= g) return { etage: i, cote: b.x < dessous.x ? -1 : 1, pivot: b.x < dessous.x ? dessous.x - dessous.l / 2 : dessous.x + dessous.l / 2 };
      if (cg < g - 0.01) return { etage: i, cote: -1, pivot: g };
      if (cg > d + 0.01) return { etage: i, cote: 1, pivot: d };
    }
    return null;
  };
  // l'animal qui traverse pèse d'abord sur le bord gauche du bloc du haut, puis sur le bord droit
  P.POIDS_TRAVERSEE = 24000;
  P.jugerTraversee = function (base, blocs) {
    var haut = blocs[blocs.length - 1]; if (!haut) return { etage: 0, cote: -1, pivot: base.x };
    return P.jugerPile(base, blocs, { poids: P.POIDS_TRAVERSEE, x: haut.x - haut.l / 2 + 8 }) ||
           P.jugerPile(base, blocs, { poids: P.POIDS_TRAVERSEE, x: haut.x + haut.l / 2 - 8 });
  };
  P.hauteurPile = function (blocs) { return blocs.reduce(function (s, b) { return s + b.h; }, 0); };

  // ---------- la balance ----------
  // charges {d, p} : distance au pivot (négative à gauche) et poids. L'angle est positif quand la droite descend.
  P.moment = function (charges) { return charges.reduce(function (s, c) { return s + c.d * c.p; }, 0); };
  P.creerBalance = function (angleMax, angle) {
    var B = { angle: angle || 0, vitesse: 0, max: angleMax || 0.3, choc: false };
    B.pas = function (dt, charges, bloque) {
      B.choc = false; if (bloque) { B.vitesse = 0; return; }
      var n = 8, h = dt / n, M = P.moment(charges), I = 6 + charges.reduce(function (s, c) { return s + c.p * c.d * c.d; }, 0);
      for (var k = 0; k < n; k++) {
        var acc = (M * Math.cos(B.angle) * 14 - 22 * B.angle) / I - 2.6 * B.vitesse;
        B.vitesse += acc * h; B.angle += B.vitesse * h;
        if (Math.abs(B.angle) > B.max) { B.angle = B.max * (B.angle > 0 ? 1 : -1); if (Math.abs(B.vitesse) > 0.25) B.choc = true; B.vitesse *= -0.28; }
      }
    };
    B.calme = function () { return Math.abs(B.vitesse) < 0.02; };
    return B;
  };
  P.equilibre = function (charges) { return Math.abs(P.moment(charges)) < 1e-9; };

  if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Physique = P;
})(this);
