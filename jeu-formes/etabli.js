// L'atelier des formes : l'établi, c'est-à-dire le moteur de manipulation. On y glisse des pièces (doigt, souris ou
// clavier), on les tourne d'un toucher, on les retourne, et elles s'aimantent. Trois façons de jouer :
//   « poser »   : chaque pièce a une case à sa forme (les petits) ;
//   « couvrir » : les pièces doivent recouvrir exactement une silhouette (tangram, pavages) ;
//   « libre »   : rien à réussir, on compose ce qu'on veut.
(function () {
  'use strict';
  var G = window.FORMES_GEO, DS = window.FORMES_DESSIN, K = window.FORMES_DONNEES.couleurs, NS = 'http://www.w3.org/2000/svg';
  var TEINTES = ['rouge', 'bleu', 'jaune', 'vert', 'violet', 'orange', 'rose', 'turquoise'];
  var NOMS = { rond: 'le rond', carre: 'le carré', rect: 'le rectangle', tri: 'le triangle', demi: 'le demi-rond', equerre: 'le triangle', ovale: 'l’ovale' };
  function cree(tag, attrs, parent) { var e = document.createElementNS(NS, tag), k; for (k in attrs) e.setAttribute(k, attrs[k]); if (parent) parent.appendChild(e); return e; }
  function mod(v, m) { return ((v % m) + m) % m; }

  function creer(racine, conf) {
    var E = { pieces: [], cases: [], fini: false, conf: conf }, son = conf.son || {}, pas = conf.pas || 90;
    var svg = cree('svg', { 'class': 'etabli ' + conf.mode + ' ' + (conf.style || conf.jeu || ''), role: 'group', 'aria-label': 'L’établi : glisse les pièces, touche-les pour les tourner' });
    var gFond = cree('g', { 'class': 'fond' }, svg), gDecor = cree('g', { 'class': 'decor' }, svg), gPieces = cree('g', { 'class': 'pieces' }, svg), gFant = cree('g', { 'class': 'fantomes' }, svg);
    var zw, zh, angle = 0, decal = [0, 0], cible = null, cibleW = null, vue = { x: 0, y: 0, w: 10, h: 10 }, actif = null, choisie = null, anims = [];
    racine.appendChild(svg);

    // ---------- la zone ----------
    function rot(pts, a) { return G.transformer(pts, a, false, 0, 0, [0, 0]); }
    function versMonde(e) { var p = rot([[e.x, e.y]], angle)[0]; return { x: p[0] - decal[0], y: p[1] - decal[1], r: mod(e.r + angle, 360), m: !!e.m }; }
    function versReseau(e) { var p = rot([[e.x + decal[0], e.y + decal[1]]], -angle)[0]; return { x: p[0], y: p[1], r: mod(e.r - angle, 360), m: !!e.m }; }
    function pointMonde(p) { var q = rot([p], angle)[0]; return [q[0] - decal[0], q[1] - decal[1]]; }
    if (conf.mode === 'couvrir') {
      var polys = conf.c ? conf.c.map(function (p) { return p.map(function (q) { return [q[0] - q[1], q[0] + q[1]]; }); }) :
        conf.r ? conf.r : G.casesDe(conf.zone).map(function (c) { return [[c[0], c[1]], [c[0] + 1, c[1]], [c[0] + 1, c[1] + 1], [c[0], c[1] + 1]]; });
      var b = G.boite([].concat.apply([], polys));
      polys = polys.map(function (p) { return p.map(function (q) { return [q[0] - b.x0 + 1, q[1] - b.y0 + 1]; }); });
      if (conf.c) angle = -45;
      cible = G.pixeliser(polys);
      b = G.boite(rot([].concat.apply([], polys), angle)); decal = [b.x0, b.y0]; zw = b.w; zh = b.h;
      cibleW = cible.map(function (id) { return G.sens(G.triangle(id).map(pointMonde)); });
      E.cible = cible; E.versMonde = versMonde; E.versReseau = versReseau;
    } else { zw = (conf.zone || conf.feuille)[0]; zh = (conf.zone || conf.feuille)[1]; }
    E.zone = [zw, zh];

    // ---------- les pièces ----------
    function ajouter(p) {
      p.id = E.pieces.length; p.m = !!p.m; p.vx = p.x = 0; p.vy = p.y = 0; p.vr = p.r;
      p.el = cree('g', { 'class': 'piece', tabindex: '0', role: 'button', 'aria-label': p.nom + ' : flèches pour déplacer, R pour tourner' + (conf.retourne ? ', F pour retourner' : '') + ', Entrée pour poser' }, gPieces);
      cree('path', { 'class': 'touche', d: p.d }, p.el);
      cree('path', { 'class': 'corps', d: p.d, fill: p.coul, stroke: DS.fonce(p.coul, 0.66) }, p.el);
      p.el.__piece = p; E.pieces.push(p);
    }
    function hasard(n) { return Math.floor(Math.random() * n); }
    var solDepart = null;
    if (conf.mode === 'couvrir' && (conf.range || conf.aide)) solDepart = G.resoudre(cible, conf.pieces, 1).sol;
    if (conf.pieces) {
      var prises = {};
      conf.pieces.forEach(function (t, i) {
        var P = G.PIECES[t], r = hasard(360 / pas) * pas, m = false, s = null, k;
        if (conf.range && solDepart) { for (k = 0; k < solDepart.length; k++) if (solDepart[k].type === t && !prises[k]) { prises[k] = 1; s = versMonde(solDepart[k]); break; } if (s) { r = s.r; m = s.m; } }
        ajouter({ type: t, nom: P.nom, aire: P.aire, r: r, m: m, coul: K[TEINTES[i % TEINTES.length]], d: DS.polygone(P.pts.map(function (q) { return [q[0] - P.centre[0], q[1] - P.centre[1]]; })) });
      });
    }
    (conf.cases || conf.formes || []).forEach(function (c, i) {
      if (conf.cases) E.cases.push({ c: c, i: i, x: c.x, y: c.y, r: c.r || 0, prise: null });
      ajouter({ c: c, cas: i, nom: NOMS[c.f], r: mod((c.r || 0) + (c.t || 0), 360), coul: K[c.k], d: DS.trace(c) });
    });
    function boitePiece(p) {
      if (p.type) return G.boite(G.sommets(p.type, { x: 0, y: 0, r: p.r, m: p.m }));
      var t = G.tailleForme(p.c), q = mod(p.r, 180) === 90; return { w: q ? t[1] : t[0], h: q ? t[0] : t[1], x0: -(q ? t[1] : t[0]) / 2, y0: -(q ? t[0] : t[1]) / 2 };
    }

    // ---------- le décor fixe ----------
    function chemin(boucles) { return boucles.map(function (l) { return DS.polygone(l); }).join(''); }
    function dessinerFond() {
      gFond.innerHTML = '';
      cree('rect', { 'class': 'planche', x: -0.6, y: -0.6, width: zw + 1.2, height: zh + 1.2, rx: 0.5 }, gFond);
      if (conf.mode === 'couvrir') {
        var bord = G.contour(cible.map(G.triangle)).map(function (l) { return l.map(pointMonde); });
        cree('path', { 'class': 'ombre', d: chemin(bord), 'fill-rule': 'evenodd' }, gFond);
        if (conf.jeu === 'pavage') G.casesDe(conf.zone).forEach(function (c) { cree('rect', { 'class': 'carreau', x: c[0], y: c[1], width: 1, height: 1 }, gFond); });
        if (conf.aide && solDepart) solDepart.forEach(function (s) { cree('path', { 'class': 'guide', d: DS.polygone(G.sommets(s.type, versMonde(s))) }, gFond); });
      }
      E.cases.forEach(function (k) { k.el = cree('path', { 'class': 'trou', d: DS.trace(k.c), transform: 'translate(' + k.x + ' ' + k.y + ') rotate(' + k.r + ')' }, gFond); });
    }

    // ---------- la mise en page : la zone et le bac à pièces, côte à côte ou l'un sous l'autre ----------
    function ranger(boites, large) {
      var g = 0.45, x = 0, y = 0, haut = 0, rang = [], pos = [], fin = 0;
      function fermer() { var w = x - g; rang.forEach(function (q) { q.x += (large - w) / 2; }); if (w > fin) fin = w; rang = []; }
      boites.forEach(function (b) {
        if (x > 0 && x + b.w > large + 1e-6) { fermer(); x = 0; y += haut + g; haut = 0; }
        var q = { x: x + b.w / 2, y: y, h: b.h }; rang.push(q); pos.push(q); x += b.w + g; if (b.h > haut) haut = b.h;
        q.rang = y;
      });
      fermer();
      // chaque pièce est centrée dans la hauteur de son rang
      var hauteurs = {}; pos.forEach(function (q) { hauteurs[q.rang] = Math.max(hauteurs[q.rang] || 0, q.h); });
      pos.forEach(function (q) { q.y = q.rang + hauteurs[q.rang] / 2; });
      return { pos: pos, h: y + haut, w: fin };
    }
    function disposer(tout) {
      var cw = racine.clientWidth || 600, ch = racine.clientHeight || 400, marge = 0.9, Z = zw + 1.2, Zh = zh + 1.2;
      var bouge = E.pieces.filter(function (p) { return !p.fixe && (tout || p.x < -0.6 || p.y < -0.6 || p.x > zw + 0.6 || p.y > zh + 0.6); });
      var boites = bouge.map(boitePiece), min = 0, best = null, tw, t, W, H, s, mode;
      boites.forEach(function (b) { if (b.w > min) min = b.w; });
      ['cote', 'dessous'].forEach(function (md) {
        for (tw = Math.max(min, 2.5); tw <= 22; tw += 0.5) {
          t = ranger(boites, tw);
          W = md === 'cote' ? Z + t.w + 3 * marge : Math.max(Z, t.w) + 2 * marge; H = md === 'cote' ? Math.max(Zh, t.h) + 2 * marge : Zh + t.h + 3 * marge;
          s = Math.min(cw / W, ch / H);
          if (!best || s > best.s + 1e-9) best = { s: s, t: t, W: W, H: H, mode: md, tw: tw };
        }
      });
      if (!boites.length) { W = Z + 2 * marge; H = Zh + 2 * marge; best = { s: Math.min(cw / W, ch / H), t: { pos: [], h: 0, w: 0 }, W: W, H: H, mode: 'cote', tw: 0 }; }
      var VW = cw / best.s, VH = ch / best.s, px = (VW - best.W) / 2, py = (VH - best.H) / 2, zx, zy, bx, by;
      mode = best.mode;
      if (mode === 'cote') { zx = px + marge + 0.6; zy = py + (best.H - zh) / 2; bx = px + 2 * marge + Z + (best.t.w - best.tw) / 2; by = py + (best.H - best.t.h) / 2; }
      else { zx = px + (best.W - zw) / 2; zy = py + marge + 0.6; bx = px + (best.W - best.tw) / 2; by = py + 2 * marge + Zh; }
      if (!boites.length) { zx = (VW - zw) / 2; zy = (VH - zh) / 2; }
      vue = { x: -zx, y: -zy, w: VW, h: VH, s: best.s };
      svg.setAttribute('viewBox', DS.n(vue.x) + ' ' + DS.n(vue.y) + ' ' + DS.n(VW) + ' ' + DS.n(VH));
      bouge.forEach(function (p, i) {
        var q = best.t.pos[i], bo = boites[i];
        p.maison = { x: bx - zx + q.x - (bo.x0 + bo.w / 2), y: by - zy + q.y - (bo.y0 + bo.h / 2) };
        p.x = p.vx = p.maison.x; p.y = p.vy = p.maison.y; montrer(p);
      });
      E.vue = vue;
    }

    // ---------- montrer et animer ----------
    function montrer(p) { p.el.setAttribute('transform', 'translate(' + DS.n(p.vx) + ' ' + DS.n(p.vy) + ') rotate(' + DS.n(p.vr) + ')' + (p.m ? ' scale(-1 1)' : '')); }
    function glisser(p, fin) {
      var x0 = p.vx, y0 = p.vy, r0 = p.vr, dr = mod(p.r - p.vr + 180, 360) - 180, t0 = null, duree = 170;
      if (conf.calme) { p.vx = p.x; p.vy = p.y; p.vr = p.r; montrer(p); if (fin) fin(); return; }
      p.anim = (p.anim || 0) + 1; var moi = p.anim;
      function pas1(t) {
        if (p.anim !== moi || E.mort) return;
        if (t0 === null) t0 = t; var k = Math.min(1, (t - t0) / duree), e = 1 - (1 - k) * (1 - k);
        p.vx = x0 + (p.x - x0) * e; p.vy = y0 + (p.y - y0) * e; p.vr = r0 + dr * e;
        if (k >= 1) { p.vr = p.r; } montrer(p);
        if (k < 1) anims.push(requestAnimationFrame(pas1)); else if (fin) fin();
      }
      anims.push(requestAnimationFrame(pas1));
    }
    function choisir(p) {
      if (choisie && choisie !== p) choisie.el.classList.remove('choisie');
      choisie = p; if (p) { p.el.classList.add('choisie'); gPieces.appendChild(p.el); empiler(); }
      if (conf.surChoix) conf.surChoix(p);
    }
    // les pièces déjà casées restent dessous, dans l'ordre du dessin (la porte par-dessus le mur)
    function empiler() {
      var fixes = E.pieces.filter(function (p) { return p.fixe; }).sort(function (a, b) { return b.cas - a.cas; });
      fixes.forEach(function (p) { gPieces.insertBefore(p.el, gPieces.firstChild); });
    }
    function secouer(p) { p.el.classList.remove('secoue'); void p.el.getBoundingClientRect(); p.el.classList.add('secoue'); }

    // ---------- couvrir : aimantation sur le quadrillage et contrôle du recouvrement ----------
    function mor(p, e) { return G.morceaux(p.type, e || p); }
    function bienPosee(p, e) {
      var m = mor(p, e), i, q;
      if (G.aireCommune(m, cibleW) < p.aire - 0.03) return false;
      for (i = 0; i < E.pieces.length; i++) { q = E.pieces[i]; if (q !== p && G.aireCommune(m, mor(q)) > 0.03) return false; }
      return true;
    }
    function aimanter(p) {
      if (p.x < -1.3 || p.y < -1.3 || p.x > zw + 1.3 || p.y > zh + 1.3) return;
      var l = versReseau(p); if (mod(l.r, 90) !== 0) return;
      var ref = G.sommets(p.type, l)[0], bx = Math.round(ref[0]), by = Math.round(ref[1]), best = null, i, j, dx, dy, d, e;
      // parmi les nœuds voisins, on préfère celui où la pièce rentre sans dépasser ni chevaucher
      for (j = -1; j <= 1; j++) for (i = -1; i <= 1; i++) {
        dx = bx + i - ref[0]; dy = by + j - ref[1]; d = Math.sqrt(dx * dx + dy * dy); if (d > 1.3) continue;
        e = versMonde({ x: l.x + dx, y: l.y + dy, r: l.r, m: l.m });
        if ((!best || d < best.d) && bienPosee(p, e)) best = { d: d, e: e };
      }
      if (!best) best = { e: versMonde({ x: l.x + bx - ref[0], y: l.y + by - ref[1], r: l.r, m: l.m }) };
      p.x = best.e.x; p.y = best.e.y;
    }
    function toutCouvert() { return E.pieces.every(function (p) { return bienPosee(p); }); }
    // un indice : la place d'une pièce, calculée à partir de ce qui est déjà bien posé
    E.indice = function () {
      gFant.innerHTML = '';
      if (conf.mode === 'poser') {
        var libre = E.pieces.filter(function (p) { return !p.fixe; })[0]; if (!libre) return null;
        var k = E.cases.filter(function (c) { return !c.prise && G.signature(c.c) === G.signature(libre.c); })[0];
        k.el.classList.remove('clignote'); void k.el.getBoundingClientRect(); k.el.classList.add('clignote'); secouer(libre);
        return { piece: libre };
      }
      if (conf.mode !== 'couvrir') return null;
      var bonnes = [], reste = [], pris = {}, types, r, gene = false, s, p, e;
      E.pieces.forEach(function (q) {
        var l = versReseau(q), pts = G.sommets(q.type, l);
        if (mod(l.r, 90) === 0 && G.entiers(pts) && bienPosee(q)) { bonnes.push(q); G.pixeliser(G.morceaux(q.type, l).map(G.arrondir)).forEach(function (id) { pris[id] = 1; }); } else reste.push(q);
      });
      if (!reste.length) return null;
      types = reste.map(function (q) { return q.type; });
      r = G.resoudre(cible.filter(function (id) { return !pris[id]; }), types, 1);
      if (!r.sol) {      // ce qui est posé empêche de finir : on montre une place de la solution complète qui n'est pas encore prise
        gene = true; r = G.resoudre(cible, conf.pieces, 1);
        r.sol = r.sol.filter(function (t) { return !bonnes.some(function (q) { var l = versReseau(q); return q.type === t.type && Math.abs(l.x - t.x) + Math.abs(l.y - t.y) < 0.01 && l.r === t.r && l.m === t.m; }); });
      }
      s = r.sol.slice().sort(function (a, b) { return G.PIECES[b.type].aire - G.PIECES[a.type].aire; })[0];
      p = reste.filter(function (q) { return q.type === s.type; })[0] || E.pieces.filter(function (q) { return q.type === s.type; })[0];
      e = versMonde(s);
      cree('path', { 'class': 'fantome', d: DS.polygone(G.sommets(s.type, e)), fill: p.coul, stroke: DS.fonce(p.coul, 0.6) }, gFant);
      secouer(p);
      return { piece: p, place: e, gene: gene };
    };

    // ---------- poser : chaque pièce cherche une case à sa forme ----------
    function seuil(c) { var t = G.tailleForme(c); return 0.9 + 0.3 * Math.min(t[0], t[1]); }
    function caser(p, enTournant) {
      var meme = null, autre = null;
      E.cases.forEach(function (k) {
        if (k.prise) return;
        var d = Math.sqrt((p.x - k.x) * (p.x - k.x) + (p.y - k.y) * (p.y - k.y)); if (d > seuil(k.c)) return;
        if (G.signature(k.c) === G.signature(p.c)) { if (!meme || d < meme.d) meme = { k: k, d: d }; } else if (!autre || d < autre.d) autre = { k: k, d: d };
      });
      if (meme) {
        var sym = G.symetrie(p.c.f);
        if (sym === 0 || mod(p.r - meme.k.r, sym) === 0) {
          meme.k.prise = p; p.fixe = true; p.x = meme.k.x; p.y = meme.k.y; if (sym === 0) p.r = p.vr = meme.k.r;
          p.el.classList.add('posee'); p.el.classList.remove('choisie'); p.el.setAttribute('tabindex', '-1'); meme.k.el.classList.add('pleine'); empiler();
          if (son.pose) son.pose(E.cases.filter(function (k) { return k.prise; }).length);
          return 'posee';
        }
        secouer(p); if (conf.surGeste) conf.surGeste('tourne', p); return 'tourne';
      }
      if (autre && !enTournant) { p.x = p.maison.x; p.y = p.maison.y; if (conf.surGeste) conf.surGeste('forme', p, autre.k.c); return 'forme'; }
      return '';
    }

    // ---------- après chaque geste ----------
    function apresGeste(p, enTournant) {
      if (conf.mode === 'couvrir') { aimanter(p); glisser(p); if (toutCouvert()) reussir(); else if (son.pose && !enTournant) son.pose(0); }
      else if (conf.mode === 'poser') { caser(p, enTournant); glisser(p); if (E.cases.every(function (k) { return k.prise; })) reussir(); }
      else glisser(p);
      if (conf.surChange) conf.surChange();
    }
    function reussir() {
      if (E.fini) return; E.fini = true; gFant.innerHTML = ''; svg.classList.add('fini'); if (choisie) choisie.el.classList.remove('choisie');
      if (conf.dessin) { gDecor.innerHTML = DS.decor(conf.dessin); gDecor.classList.add('apparait'); svg.appendChild(gDecor); }
      if (conf.surReussite) conf.surReussite();
    }
    function tourner(p) { if (p.fixe || E.fini) return; p.r = mod(p.r + pas, 360); if (son.tourne) son.tourne(); apresGeste(p, true); }
    function retourner(p) { if (p.fixe || E.fini || !conf.retourne) return; p.m = !p.m; p.r = mod(-p.r, 360); p.vr = p.r; if (son.tourne) son.tourne(); apresGeste(p, true); }
    E.tourner = function () { if (choisie) tourner(choisie); return !!choisie; };
    E.retourner = function () { if (choisie) retourner(choisie); return !!choisie; };
    E.melanger = function () { E.pieces.forEach(function (p) { p.fixe = false; p.r = p.vr = hasard(360 / pas) * pas; p.m = false; }); disposer(true); };

    // ---------- le doigt, la souris ----------
    function borner(p) {
      p.x = Math.max(vue.x + 0.4, Math.min(vue.x + vue.w - 0.4, p.x)); p.y = Math.max(vue.y + 0.4, Math.min(vue.y + vue.h - 0.4, p.y));
    }
    svg.addEventListener('pointerdown', function (ev) {
      var g = ev.target.closest ? ev.target.closest('.piece') : null, p = g && g.__piece;
      if (!p || p.fixe || E.fini || actif || (ev.pointerType === 'mouse' && ev.button !== 0)) return;
      ev.preventDefault();
      try { svg.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
      actif = { id: ev.pointerId, p: p, cx: ev.clientX, cy: ev.clientY, px: p.x, py: p.y, bouge: false };
      p.anim = (p.anim || 0) + 1; p.vx = p.x; p.vy = p.y; p.vr = p.r; montrer(p);
      choisir(p);
    });
    svg.addEventListener('pointermove', function (ev) {
      if (!actif || ev.pointerId !== actif.id) return;
      var k = vue.w / (svg.clientWidth || 1), dx = (ev.clientX - actif.cx) * k, dy = (ev.clientY - actif.cy) * k, p = actif.p;
      if (!actif.bouge) { if (Math.abs(ev.clientX - actif.cx) + Math.abs(ev.clientY - actif.cy) < 8) return; actif.bouge = true; p.el.classList.add('prise'); if (son.prend) son.prend(); }
      p.x = actif.px + dx; p.y = actif.py + dy; borner(p); p.vx = p.x; p.vy = p.y; montrer(p);
    });
    function fin(ev) {
      if (!actif || ev.pointerId !== actif.id) return;
      var p = actif.p, bouge = actif.bouge; actif = null; p.el.classList.remove('prise');
      try { svg.releasePointerCapture(ev.pointerId); } catch (e) { /* rien */ }
      if (ev.type === 'pointercancel') { glisser(p); return; }
      if (bouge) apresGeste(p, false); else tourner(p);
    }
    svg.addEventListener('pointerup', fin); svg.addEventListener('pointercancel', fin);
    // ---------- le clavier ----------
    svg.addEventListener('keydown', function (ev) {
      var g = ev.target.closest ? ev.target.closest('.piece') : null, p = g && g.__piece, d = ev.shiftKey ? 1 : 0.25, t = ev.key;
      if (!p || p.fixe || E.fini) return;
      if (t === 'ArrowLeft') p.x -= d; else if (t === 'ArrowRight') p.x += d; else if (t === 'ArrowUp') p.y -= d; else if (t === 'ArrowDown') p.y += d;
      else if (t === 'r' || t === 'R' || t === ' ') { ev.preventDefault(); choisir(p); tourner(p); p.el.focus(); return; }
      else if (t === 'f' || t === 'F') { choisir(p); retourner(p); p.el.focus(); return; }
      else if (t === 'Enter') { ev.preventDefault(); choisir(p); apresGeste(p, false); if (!p.fixe) p.el.focus(); return; }
      else return;
      ev.preventDefault(); if (choisie !== p) { choisir(p); p.el.focus(); } borner(p); p.vx = p.x; p.vy = p.y; montrer(p);
    });
    svg.addEventListener('focusin', function (ev) { var g = ev.target.closest ? ev.target.closest('.piece') : null; if (g && g.__piece && !g.__piece.fixe && choisie !== g.__piece && !actif) { choisie && choisie.el.classList.remove('choisie'); choisie = g.__piece; g.classList.add('choisie'); if (conf.surChoix) conf.surChoix(choisie); } });

    E.redimension = function () { disposer(false); };
    E.detruire = function () { E.mort = true; anims.forEach(cancelAnimationFrame); if (svg.parentNode) svg.parentNode.removeChild(svg); };
    // pour les essais : où est un point de l'établi sur l'écran
    E.ecran = function (x, y) { var r = svg.getBoundingClientRect(); return { x: r.left + (x - vue.x) * r.width / vue.w, y: r.top + (y - vue.y) * r.height / vue.h }; };
    E.svg = svg;

    dessinerFond(); disposer(true);
    return E;
  }

  window.FORMES_ETABLI = { creer: creer, courant: null };
})();
