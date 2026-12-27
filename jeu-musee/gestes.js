/* Les dix gestes du musée. Chaque geste est un petit moteur sans écran : il reçoit la salle (o, dans salles-*.js) et ce qu'il peut demander au jeu (A), et répond aux doigts.
 * svg() le dessin (360 × 300) ; bas, bouge, haut : le doigt, en unités du dessin ; repos() : le doigt s'est posé ; outils() : des boutons ; fleche(dx, dy) : le clavier ;
 * solution() : le prochain bon geste, [[x, y], …], pour l'aide, le robot et le vérificateur. A : dire, bruit, note, apres, erreur, gagne, fort (série difficile), presse. */
(function (racine) {
  'use strict';
  var D = typeof module !== 'undefined' ? require('./dessins.js') : racine.Dessins, G = {}, p = D.p, c = D.c, r = D.r, OR = '#ffcf3f';
  function pres(a, b, x, y) { return Math.hypot(a - x, b - y); }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function main(x, y, h) { return D.en(x, y, 1, c(0, 0, 19, 'rgba(255,255,255,.35)', '#fff', 3, 'class="pouls"') + c(0, 0, 12, OR, D.ENCRE, 2.5) + (h === 2 ? p('M-6 0H6M0 -6V6', '', D.ENCRE, 2.6) : h === 1 ? p('M0 -7V7M-4 -4L0 -8L4 -4M-4 4L0 8L4 4', '', D.ENCRE, 2.4) : h === 3 ? '' : p('M-7 0H7M-4 -4L-8 0L-4 4M4 -4L8 0L4 4', '', D.ENCRE, 2.4)), 0); }
  G.main = main;

  /* 1. Régler : faire glisser jusqu'à ce que ce soit juste. o : axe ('x', 'y', 'xy'), depart, but, tol, scene(t), poignee(t) */
  G.regler = function (o, A) {
    var t = o.depart.slice(), prise = null, rates = 0, fini = false, tol = o.tol * (A.fort ? 0.75 : 1), deux = o.axe === 'xy', touche = false;
    function juste() { return o.but.every(function (b, i) { return Math.abs(t[i] - b) <= tol; }); }
    return {
      svg: function () { var q = o.poignee(t); return o.scene(t, fini) + (fini ? '' : main(q[0], q[1], deux ? 2 : o.axe === 'y' ? 1 : 0)); },
      bas: function (x, y) { prise = [x, y, t.slice()]; },
      bouge: function (x, y) { if (!prise || fini) return; touche = true; var k = o.course || 260, dx = (x - prise[0]) / k, dy = (y - prise[1]) / k; if (deux) t = [borne(prise[2][0] + dx, 0, 1), borne(prise[2][1] + dy, 0, 1)]; else t = [borne(prise[2][0] + (o.axe === 'y' ? dy : dx) * (o.sens || 1), 0, 1)]; },
      haut: function () { prise = null; },
      repos: function () { if (fini || !touche || prise) return; if (juste()) { fini = true; A.gagne(); } else if (++rates % 2 === 0) A.dire(o.aide); },
      fleche: function (dx, dy) { if (fini) return; touche = true; t = deux ? [borne(t[0] + dx * 0.03, 0, 1), borne(t[1] + dy * 0.03, 0, 1)] : [borne(t[0] + (o.axe === 'y' ? dy || dx : dx || -dy) * (o.sens || 1) * 0.03, 0, 1)]; },
      solution: function () { var q = o.poignee(t), k = o.course || 260, a = q.slice(), b = o.axe === 'y' ? [q[0], q[1] + (o.but[0] - t[0]) * k * (o.sens || 1)] : [q[0] + (o.but[0] - t[0]) * k * (deux ? 1 : o.sens || 1), deux ? q[1] + (o.but[1] - t[1]) * k : q[1]]; return [a, b]; },
      valeur: function () { return t; }
    };
  };

  /* 2. Chercher : trouver un détail. o : l (largeur), scene(vu), buts [{ x, y, r, dit, oui }], nuit (on n'y voit qu'autour de la lampe) */
  G.chercher = function (o, A) {
    var L = o.l || 360, vu = o.debut || 0, k = 0, rates = 0, prise = null, fini = false, lampe = [180, 236], buts = o.buts;
    function va(v) { vu = borne(v, 0, L - 360); }
    function essai(x, y) {
      var b = buts[k], X = x + vu, d = pres(X, y, b.x, b.y); if (o.nuit) lampe = [x, y];
      if (d <= Math.max(26, b.r + 5)) { A.bruit('trouve'); k++; rates = 0; if (k === buts.length) { fini = true; A.gagne(b.oui); } else A.dire(b.oui + ' ' + buts[k].dit); return; }
      rates++; A.erreur(rates > 2); A.bruit('non'); A.dire(rates > 2 ? 'Regarde, ça brille ! ' + b.dit : d < 70 ? 'Tu brûles ! C’est tout près.' : d < 140 ? 'C’est tiède. Cherche encore.' : 'C’est froid. Cherche plus loin.');
    }
    return {
      svg: function () {
        if (fini && o.vue) vu = o.vue; var t = D.g('translate(' + D.n(-vu) + ' 0)', o.scene(k) + buts.map(function (b, i) { return fini ? '' : i < k ? c(b.x, b.y, b.r + 3, 'none', OR, 4) : i === k && rates > 2 ? c(b.x, b.y, b.r + 6, 'rgba(255,207,63,.25)', OR, 4, 'class="pouls"') : ''; }).join(''));
        if (o.nuit && !fini) t += '<defs><radialGradient id="mlampe" gradientUnits="userSpaceOnUse" cx="' + D.n(lampe[0]) + '" cy="' + D.n(lampe[1]) + '" r="' + (A.fort ? 66 : 82) + '"><stop offset="0" stop-color="#ffb648" stop-opacity=".1"/><stop offset=".6" stop-color="#5a2a08" stop-opacity=".4"/><stop offset="1" stop-color="#0d0705" stop-opacity=".9"/></radialGradient></defs>' + r(0, 0, 360, 300, 0, 'url(#mlampe)');
        if (L > 360 && !fini) t += r(90, 288, 180, 6, 3, 'rgba(43,35,64,.3)') + r(90 + 180 * vu / L, 288, 180 * 360 / L, 6, 3, OR);
        return t;
      },
      bas: function (x, y) { prise = [x, y, vu, false]; if (o.nuit) lampe = [x, y]; },
      bouge: function (x, y) { if (!prise || fini) return; if (pres(x, y, prise[0], prise[1]) > 8) prise[3] = true; if (o.nuit) lampe = [x, y]; else if (L > 360 && prise[3]) va(prise[2] - (x - prise[0])); },
      haut: function (x, y) { var q = prise; prise = null; if (q && !q[3] && !fini) essai(x, y); },
      outils: function () { return L > 360 ? [{ nom: '← Dérouler', f: function () { va(vu - 150); } }, { nom: 'Dérouler →', f: function () { va(vu + 150); } }] : []; },
      solution: function () { var b = buts[k], X = b.x - vu; if (X < 30) return [[150, 40], [Math.min(330, 150 + 180 - X), 40]]; if (X > 330) return [[210, 40], [Math.max(30, 210 - (X - 180)), 40]]; return [[X, b.y]]; },
      valeur: function () { return [k, vu]; }
    };
  };

  /* 3. Tracer : suivre une ligne du doigt, et l'œuvre se peint derrière. o : traits [[points]], fond(k, q), encre(k), fin(), son(q) */
  G.tracer = function (o, A) {
    var T = o.traits.map(function (l) { return D.souple(l, 6); }), k = 0, i = 0, tient = false, fini = false, loin = 0, dit = 0, rayon = A.fort ? 22 : 29;
    function avance(x, y) {
      var t = T[k], j = i, m = 0; while (j < t.length - 1 && m++ < 40 && pres(t[j + 1][0], t[j + 1][1], x, y) < rayon) j++;
      if (j > i) { i = j; loin = 0; if (o.son) o.son((k + i / (t.length - 1)) / T.length, A); } else if (pres(t[i][0], t[i][1], x, y) > 55 && ++loin === 12 && dit++ < 3) A.dire('Reviens au point doré, et suis la ligne.');
      if (i >= t.length - 1) { k++; i = 0; tient = false; A.bruit('trouve'); if (k === T.length) { fini = true; A.gagne(); } else if (o.entre) A.dire(o.entre); }
    }
    return {
      svg: function () {
        if (fini) return o.fin(); var t = o.fond(k, i / (T[k].length - 1)), j, q = T[k][i], z;
        for (j = 0; j < k; j++) t += o.encre(j, D.ligne(T[j]), 1);
        t += p(D.ligne(T[k]), '', 'rgba(255,255,255,.55)', 9) + p(D.ligne(T[k]), '', o.guide || '#3a3358', 2.5, 'stroke-dasharray="2 9"'); if (i) t += o.encre(k, D.ligne(T[k].slice(0, i + 1)), i / (T[k].length - 1));
        z = T[k][Math.min(T[k].length - 1, i + 5)]; return t + c(T[k][T[k].length - 1][0], T[k][T[k].length - 1][1], 7, '#fff', D.ENCRE, 2) + D.en(q[0], q[1], 1, c(0, 0, 20, 'rgba(255,207,63,.35)', '#fff', 3, 'class="pouls"') + c(0, 0, 12, OR, D.ENCRE, 2.5) + p('M-4 -5L4 0L-4 5', '', D.ENCRE, 3), Math.atan2(z[1] - q[1], z[0] - q[0]) * 57.3);
      },
      bas: function (x, y) { if (!fini) { tient = pres(T[k][i][0], T[k][i][1], x, y) < 40; if (tient) avance(x, y); } },
      bouge: function (x, y) { if (tient && !fini) avance(x, y); }, haut: function () { tient = false; if (o.tait) o.tait(A); },
      fleche: function () { if (!fini) { var q = T[k][Math.min(T[k].length - 1, i + 3)]; avance(q[0], q[1]); } },
      solution: function () { return T[k].slice(i).filter(function (_, j, l) { return j % 3 === 0 || j === l.length - 1; }); }, valeur: function () { return [k, i]; }
    };
  };

  /* 4. Bâtir : chaque morceau tient s'il a de quoi s'appuyer. o : fond(n), pieces [{ x, y, t (même type = échangeables), sur: [indices], d(), e (échelle au plateau) }], tombe */
  G.batir = function (o, A) {
    var P = o.pieces, posee = P.map(function () { return false; }), prise = null, choix = -1, fini = false, rates = 0, chute = null, file = D.melange(P.map(function (_, i) { return i; }), A.alea);
    function type(i) { return P[i].t === undefined ? 'p' + i : P[i].t; }
    function tenue(i) { return (P[i].sur || []).every(function (j) { return posee[j]; }); }
    // quatre morceaux au plus sur le plateau, un par sorte ; il y en a toujours un qui peut se poser
    function plateau() {
      var v = {}, l = file.filter(function (i) { return !posee[i]; }), q = [], bon = l.filter(tenue)[0]; l.forEach(function (i) { if (!v[type(i)]) { v[type(i)] = 1; q.push(i); } }); var s = q.slice(0, 4);
      if (bon !== undefined && !s.some(function (i) { return type(i) === type(bon) || tenue(i); })) s[3] = bon; return s;
    }
    function lieu(j, n) { return [180 + (j - (n - 1) / 2) * 84, 266]; }
    function cible(i, x, y) { var m = null, d = 46; P.forEach(function (q, j) { if (!posee[j] && type(j) === type(i)) { var e = pres(q.x, q.y, x, y) + (tenue(j) ? 0 : 20); if (e < d) { d = e; m = j; } } }); return m; }
    function pose(i, x, y) {
      var j = cible(i, x, y); if (j === null) return false;
      if (!tenue(j)) { rates++; A.erreur(rates > 1); A.bruit('tombe'); chute = [i, x, y]; A.apres(420, function () { chute = null; A.change(); }); A.dire(o.tombe || 'Ça tombe ! Il faut d’abord poser ce qui est en dessous.'); return true; }
      posee[j] = true; choix = -1; A.bruit('pose'); if (posee.every(Boolean)) { fini = true; A.gagne(); } else if (P[j].dit) A.dire(P[j].dit); return true;
    }
    return {
      svg: function () {
        var n = posee.filter(Boolean).length, t = o.fond(n, fini), pl = plateau();
        if (!fini) P.forEach(function (q, j) { if (!posee[j]) t += D.en(q.x, q.y, 1, '<g class="fantome' + (choix >= 0 && type(choix) === type(j) ? ' vise' : '') + '">' + q.d() + '</g>', q.a); });
        P.forEach(function (q, j) { if (posee[j]) t += D.en(q.x, q.y, 1, q.d(), q.a); }); if (o.devant) t += o.devant(n, fini); if (fini) return t;
        t += r(4, 236, 352, 60, 16, 'rgba(255,250,240,.94)', D.ENCRE, 2.5);
        pl.forEach(function (i, j) { var q = lieu(j, pl.length); t += r(q[0] - 38, 240, 76, 52, 12, i === choix ? OR : '#f0e3c8'); if (!(prise && prise.i === i && prise.va)) t += D.en(q[0], q[1], P[i].e || 1, P[i].d(), P[i].a); });
        if (prise && prise.va) t += D.en(prise.x, prise.y, 1, P[prise.i].d(), P[prise.i].a); if (chute) t += '<g class="chute">' + D.en(chute[1], chute[2], 1, P[chute[0]].d(), P[chute[0]].a) + '</g>'; return t;
      },
      bas: function (x, y) { if (fini) return; var pl = plateau(); prise = null; if (y > 232) pl.forEach(function (i, j) { if (Math.abs(lieu(j, pl.length)[0] - x) < 42) prise = { i: i, x: x, y: y, x0: x, y0: y, va: false }; }); else if (choix >= 0) pose(choix, x, y); },
      bouge: function (x, y) { if (!prise) return; if (pres(x, y, prise.x0, prise.y0) > 6) prise.va = true; prise.x = x; prise.y = y - 14; },
      haut: function () { var q = prise; prise = null; if (!q || fini) return; if (!q.va) { choix = q.i; A.bruit('prend'); return; } choix = -1; if (!pose(q.i, q.x, q.y)) A.bruit('non'); },
      solution: function () { var pl = plateau(), j, i, m; for (i = 0; i < pl.length; i++) for (j = 0; j < P.length; j++) if (!posee[j] && tenue(j) && type(j) === type(pl[i])) { m = lieu(i, pl.length); return [m, [P[j].x, P[j].y + 14]]; } return null; },
      valeur: function () { return posee.filter(Boolean).length; }
    };
  };

  /* 5. Paver : quel morceau continue le motif ? o : fond(fini), cases [{ x, y, v, a, trou }], tuiles [svg], devant */
  G.paver = function (o, A) {
    var trous = o.cases.filter(function (q) { return q.trou === 1 || q.trou === 2 && A.fort; }), k = 0, fini = false, rates = 0, faux = -1, ordre = D.melange(o.tuiles.map(function (_, i) { return i; }), A.alea);
    function lieu(j) { var n = ordre.length; return [180 + (j - (n - 1) / 2) * (n > 4 ? 66 : 80), 264]; }
    return {
      svg: function () {
        var t = o.fond(fini); o.cases.forEach(function (q) { var i = trous.indexOf(q); if (i < 0 || i < k || fini) t += D.en(q.x, q.y, q.e || 1, o.tuiles[q.v](), q.a); });
        t += o.devant ? o.devant(fini) : ''; if (fini) return t; trous.forEach(function (q, i) { if (i >= k) t += D.en(q.x, q.y, 1, r(-o.t / 2, -o.t / 2, o.t, o.t, 8, 'rgba(255,255,255,.88)', i === k ? '#e0452c' : D.ENCRE, i === k ? 4 : 1.5, i === k ? 'class="pouls"' : '') + '<text x="0" y="' + D.n(o.t * 0.24) + '" text-anchor="middle" font-size="' + D.n(o.t * 0.68) + '" fill="' + D.ENCRE + '">?</text>'); });
        t += r(4, 232, 352, 64, 16, 'rgba(255,250,240,.94)', D.ENCRE, 2.5); ordre.forEach(function (v, j) { var q = lieu(j); t += r(q[0] - 30, 235, 60, 58, 12, v === faux ? '#ffc9bd' : '#f0e3c8') + D.en(q[0], q[1], Math.min(1, 50 / o.t), o.tuiles[v](), trous[k].a); }); return t;
      },
      bas: function (x, y) {
        if (fini || y < 228) return; ordre.forEach(function (v, j) {
          if (Math.abs(lieu(j)[0] - x) > 32 || fini) return; if (v === trous[k].v) { faux = -1; rates = 0; k++; A.bruit('pose'); if (k === trous.length) { fini = true; A.gagne(); } else A.dire(k === 1 ? 'Oui ! Et le suivant ?' : 'C’est bien ça. Encore un.'); } else { faux = v; rates++; A.erreur(rates > 1); A.bruit('non'); A.dire(rates > 1 ? o.aide : 'Pas celui-là. Regarde ses voisins.'); }
        });
      }, bouge: function () {}, haut: function () {},
      solution: function () { return [lieu(ordre.indexOf(trous[k].v))]; }, faux: function () { return lieu(ordre.indexOf(ordre.filter(function (v) { return v !== trous[k].v; })[0])); }, valeur: function () { return k; }
    };
  };

  /* 6. Rejouer : écouter un motif, puis le refaire. o : pads [{ x, y, l, h, f, d(allumé) }], phrases [[[pad, durée], …]], fond(allumé) */
  G.rejouer = function (o, A) {
    var k = 0, i = 0, allume = -1, ecoute = 0, rates = 0, fini = false, tour = 0, phrases = A.fort || o.phrases.length < 3 ? o.phrases : o.phrases.slice(0, 2);
    function sonne(n, d) { var q = o.pads[n]; allume = n; A.note(q.f, d, o.timbre, q); }
    function joue() { var moi = ++tour, l = phrases[k], j = 0; i = 0; ecoute = 1; A.change(); (function suite() { if (moi !== tour || fini) return; if (j >= l.length) { allume = -1; ecoute = 0; A.change(); return; } var q = l[j++]; sonne(q[0], q[1]); A.change(); A.apres(Math.max(60, q[1] * 760), function () { if (moi === tour) { allume = -1; A.change(); } }); A.apres(q[1] * 1000, suite); })(); }
    return {
      debut: function () { ecoute = 1; A.apresVoix(function () { if (ecoute && !tour) joue(); }); },
      svg: function () {
        var l = phrases[k] || [], t = o.fond(allume, fini), aide = rates > 1 && !ecoute && l[i] ? l[i][0] : -1; o.pads.forEach(function (q, j) { t += D.en(q.x, q.y, 1, q.d(allume === j, fini) + (aide === j ? r(-q.l / 2 - 3, -q.h / 2 - 3, q.l + 6, q.h + 6, 12, 'none', OR, 5, 'class="pouls"') : '')); });
        if (!fini) t += D.g('translate(180 ' + (o.points || 18) + ')', r(-l.length * 8 - 10, -11, l.length * 16 + 20, 22, 11, 'rgba(255,255,255,.85)') + l.map(function (q, j) { return c((j - (l.length - 1) / 2) * 16, 0, q[1] > 0.6 ? 6.5 : 4.5, j < i ? '#2c9a55' : '#c9c2d6'); }).join('')); return t;
      },
      bas: function (x, y) {
        if (fini) return; var n = -1, d = 1e9; o.pads.forEach(function (q, j) { if (Math.abs(q.x - x) <= q.l / 2 + 4 && Math.abs(q.y - y) <= q.h / 2 + 4) { var e = pres(q.x, q.y, x, y); if (e < d) { d = e; n = j; } } }); if (n < 0) return;
        if (ecoute) { tour++; ecoute = 0; i = 0; } var l = phrases[k], moi = ++tour;
        if (l[i][0] === n) { sonne(n, 0.45); i++; A.apres(260, function () { if (moi === tour) { allume = -1; A.change(); } }); if (i === l.length) { k++; i = 0; rates = 0; if (k === phrases.length) { k--; fini = true; A.gagne(); } else { ecoute = 1; A.apres(700, function () { A.dire('Bravo ! Écoute la suite.'); A.apresVoix(function () { if (ecoute) joue(); }); }); } } }
        else { allume = -1; rates++; A.erreur(rates > 1); A.bruit('non'); i = 0; ecoute = 1; A.dire(rates > 1 ? 'Écoute encore : la bonne touche va briller.' : 'Presque ! Écoute encore.'); A.apresVoix(function () { if (ecoute && moi === tour) joue(); }); }
      }, bouge: function () {}, haut: function () {},
      outils: function () { return fini ? [] : [{ nom: 'Écouter encore', f: function () { A.taire(); joue(); } }]; },
      solution: function () { var q = o.pads[phrases[k][i][0]]; return [[q.x, q.y + (q.h > 90 ? q.h * 0.3 : 0)]]; }, faux: function () { var q = o.pads[(phrases[k][i][0] + 1) % o.pads.length]; return [q.x, q.y + (q.h > 90 ? q.h * 0.3 : 0)]; }, valeur: function () { return [k, i, ecoute]; }
    };
  };

  /* 7. Poser : tourner les membres pour prendre la pose de l'ombre. o : fond(), corps(a), os [{ x, y, de (indice), l, but, dep, d() }] */
  G.poser = function (o, A) {
    var a = o.os.map(function (q) { return q.dep; }), ok = a.map(function () { return false; }), prise = -1, fini = false, rates = 0, tol = A.fort ? 11 : 17;
    function bout(i, l) { var q = o.os[i], b = q.de === undefined ? [q.x, q.y] : bout(q.de, l), z = l[i] * Math.PI / 180; return [b[0] + Math.cos(z) * q.l, b[1] + Math.sin(z) * q.l]; }
    function base(i, l) { var q = o.os[i]; return q.de === undefined ? [q.x, q.y] : bout(q.de, l); }
    function ecart(i) { return Math.abs(((a[i] - o.os[i].but + 540) % 360) - 180); }
    function corps(l) { var t = '', t2 = ''; o.os.forEach(function (q, i) { var b = base(i, l), x = D.en(b[0], b[1], 1, q.d(), l[i]); if (q.arriere) t += x; else t2 += x; }); return t + o.corps(l) + t2; }
    var buts = o.os.map(function (q) { return q.but; });
    return {
      svg: function () { if (fini) return o.fond(true) + corps(buts); return o.fond(false) + '<g class="ombre">' + corps(buts) + '</g>' + corps(a) + o.os.map(function (q, i) { var b = bout(i, a), z = bout(i, buts); return ok[i] ? c(b[0], b[1], 11, '#2c9a55', '#fff', 3) + p('M' + (b[0] - 5) + ' ' + b[1] + 'l4 4l6 -8', '', '#fff', 3) : p('M' + D.n(b[0]) + ' ' + D.n(b[1]) + 'L' + D.n(z[0]) + ' ' + D.n(z[1]), '', OR, 2.5, 'stroke-dasharray="3 6"') + main(b[0], b[1], 3); }).join(''); },
      bas: function (x, y) { if (fini) return; var d = 42; prise = -1; a.forEach(function (_, i) { var b = bout(i, a), e = pres(b[0], b[1], x, y) + (ok[i] ? 12 : 0); if (e < d) { d = e; prise = i; } }); },
      bouge: function (x, y) { if (prise < 0) return; var b = base(prise, a); a[prise] = Math.atan2(y - b[1], x - b[0]) * 180 / Math.PI; ok[prise] = false; },
      haut: function () { var i = prise; prise = -1; if (i < 0 || fini) return; if (ecart(i) <= tol) { a[i] = o.os[i].but; ok[i] = true; A.bruit('pose'); if (ok.every(Boolean)) { fini = true; A.gagne(); } } else if (++rates % 3 === 0) A.dire(o.aide || 'Tire le point doré jusqu’au bout du trait.'); },
      solution: function () { var i = ok.indexOf(false), b = bout(i, a), m = base(i, a), l = [], j, z, s = ((o.os[i].but - a[i] + 540) % 360) - 180; l.push(b); for (j = 1; j <= 5; j++) { z = (a[i] + s * j / 5) * Math.PI / 180; l.push([m[0] + Math.cos(z) * o.os[i].l, m[1] + Math.sin(z) * o.os[i].l]); } return l; }, valeur: function () { return ok.filter(Boolean).length; }
    };
  };

  /* 8. Gratter : enlever ce qui cache. o : dessous(fini), dessus(), zone(x, y), rayon, haut (il faut commencer par le haut) */
  G.gratter = function (o, A) {
    var T = 24, cel = [], coups = [], fini = false, tient = false, dernier = null, dit = 0, R = o.rayon || 27, i, j;
    for (j = 0; j < 12; j++) for (i = 0; i < 15; i++) { var x0 = i * T + 12, y0 = j * T + 12; if (o.zone(x0, y0)) cel.push({ x: x0, y: y0, o: false }); }
    function limite() { if (!o.haut) return 400; var y, l; for (y = 12; y < 300; y += T) { l = cel.filter(function (q) { return q.y === y; }); if (l.length && l.filter(function (q) { return q.o; }).length < l.length * 0.6) return y + 34; } return 400; }
    function gratte(x, y) {
      if (y > limite()) { if (dit++ % 14 === 0) { A.dire('Commence par le haut : sinon, la pierre tomberait sur ce qui est fini.'); A.bruit('non'); } return; }
      if (dernier && pres(dernier[0], dernier[1], x, y) < 9) return; dernier = [x, y]; coups.push([D.n(x), D.n(y)]); cel.forEach(function (q) { if (pres(q.x, q.y, x, y) < R) q.o = true; }); if (coups.length % 4 === 0) A.bruit('gratte');
      if (cel.filter(function (q) { return q.o; }).length >= cel.length * 0.9) { fini = true; A.gagne(); }
    }
    return {
      svg: function () { if (fini) return o.dessous(true); return o.dessous(false) + '<defs><mask id="mgratte" maskUnits="userSpaceOnUse" x="0" y="0" width="360" height="300">' + r(0, 0, 360, 300, 0, '#fff') + (coups.length ? p(coups.map(function (q) { return 'M' + q[0] + ' ' + q[1] + 'h.1'; }).join(''), '', '#000', R * 2) : '') + '</mask></defs><g mask="url(#mgratte)">' + o.dessus() + '</g>' + (dernier && tient ? D.en(dernier[0], dernier[1], 1, o.outil ? o.outil() : '') : ''); },
      bas: function (x, y) { if (fini) return; tient = true; dernier = null; gratte(x, y); }, bouge: function (x, y) { if (tient && !fini) { if (dernier && pres(dernier[0], dernier[1], x, y) > 22) gratte((dernier[0] + x) / 2, (dernier[1] + y) / 2); if (!fini) gratte(x, y); } }, haut: function () { tient = false; },
      solution: function () { var l = cel.filter(function (q) { return !q.o; }), y = l[0].y; return l.filter(function (q) { return q.y === y; }).map(function (q) { return [q.x, q.y]; }); }, valeur: function () { return cel.filter(function (q) { return q.o; }).length; }
    };
  };

  /* 9. Tourner : une manivelle. o : scene(tours, fini), cx, cy, fin (tours à faire), arret(tours) : gagner en s'arrêtant sur la bonne image, passe(tours) : une phrase au passage */
  G.tourner = function (o, A) {
    var t = 0, prise = null, fini = false, tour = 0, R = 38, max = 0, rates = 0;
    function plus(d) { if (fini) return; t = Math.max(0, t + d); if (Math.floor(t * 8) !== tour) { tour = Math.floor(t * 8); A.bruit('cran'); } if (Math.floor(t) > max) { max = Math.floor(t); if (o.passe && o.passe(max)) A.dire(o.passe(max)); } if (!o.arret && t >= o.fin) { t = o.fin; fini = true; A.gagne(); } }
    return {
      svg: function () { var a = t * 2 * Math.PI - Math.PI / 2; return o.scene(t, fini) + (fini ? '' : D.en(o.cx, o.cy, 1, c(0, 0, 50, 'rgba(255,250,240,.92)', D.ENCRE, 2.5) + p('M-20 -28A34 34 0 0 1 24 -24l2 -9M24 -24l-9 1', '', '#c9b48a', 3) + p('M0 0L' + D.n(Math.cos(a) * 32) + ' ' + D.n(Math.sin(a) * 32), '', '#7a6a58', 9) + c(0, 0, 8, '#7a6a58') + c(Math.cos(a) * 32, Math.sin(a) * 32, 15, OR, D.ENCRE, 2.5, prise ? '' : 'class="pouls"'))); },
      bas: function (x, y) { if (!fini && pres(x, y, o.cx, o.cy) < 74) prise = Math.atan2(y - o.cy, x - o.cx); },
      bouge: function (x, y) { if (prise === null || fini || pres(x, y, o.cx, o.cy) < 6) return; var b = Math.atan2(y - o.cy, x - o.cx), d = b - prise; if (d > Math.PI) d -= 2 * Math.PI; if (d < -Math.PI) d += 2 * Math.PI; prise = b; plus(d / 2 / Math.PI); }, haut: function () { prise = null; },
      repos: function () { if (fini || !o.arret || prise !== null || t < 1) return; if (o.arret(t)) { fini = true; A.gagne(); } else if (++rates % 2 === 0) { A.dire(o.aide); A.erreur(rates > 3); } },
      fleche: function (dx, dy) { plus((dx || -dy) / 16); },
      solution: function () { var l = [], k, but = o.arret ? 0 : Math.min(o.fin, t + 0.9), a = t * 2 * Math.PI - Math.PI / 2; if (o.arret) { but = Math.max(1, t); while (!(o.arret(but) && o.arret(but + 0.02) && o.arret(but - 0.02))) but += 0.01; } for (k = 0; k <= 16; k++) { var b = a + (but - t) * 2 * Math.PI * k / 16; l.push([o.cx + Math.cos(b) * R, o.cy + Math.sin(b) * R]); } if (!o.arret && but === o.fin) l.push([o.cx + Math.cos(b + 0.3) * R, o.cy + Math.sin(b + 0.3) * R]); return l; }, valeur: function () { return t; }
    };
  };

  /* 10. Ordonner : quatre images, dans l'ordre de l'histoire. o : images [{ d(), dit }] (170 × 136) */
  G.ordonner = function (o, A) {
    var ordre, k = 0, rates = 0, faux = -1, fini = false; do ordre = D.melange([0, 1, 2, 3], A.alea); while (ordre.every(function (v, i) { return v === i; }));
    function lieu(j) { return [7 + (j % 2) * 176, 7 + Math.floor(j / 2) * 145]; }
    return {
      svg: function () {
        var place = fini ? [0, 1, 2, 3] : ordre; return r(0, 0, 360, 300, 0, o.table || '#8a5a3a') + place.map(function (v, j) { var q = lieu(j), b = v < k; return D.g('translate(' + q[0] + ' ' + q[1] + ')', '<svg x="0" y="0" width="170" height="140" viewBox="0 0 170 140">' + o.images[v].d() + '</svg>' + r(0, 0, 170, 140, 10, 'none', b ? OR : v === faux ? '#e0452c' : '#fff6e2', 5) + (b ? c(22, 22, 15, OR, D.ENCRE, 2.5) + '<text x="22" y="29" text-anchor="middle" font-size="20" fill="' + D.ENCRE + '">' + (v + 1) + '</text>' : rates > 2 && v === k ? r(-1, -1, 172, 142, 10, 'none', OR, 6, 'class="pouls"') : '')); }).join('');
      },
      bas: function (x, y) {
        if (fini) return; ordre.forEach(function (v, j) {
          var q = lieu(j); if (fini || x < q[0] || x > q[0] + 170 || y < q[1] || y > q[1] + 140) return; if (v < k) { A.dire(o.images[v].dit); return; }
          if (v === k) { k++; rates = 0; faux = -1; A.bruit('pose'); if (k === 4) { fini = true; A.gagne(o.images[3].dit); } else A.dire(o.images[v].dit + (k === 1 ? ' Et après ?' : '')); } else { faux = v; rates++; A.erreur(rates > 1); A.bruit('non'); A.dire(rates > 2 ? 'Regarde l’image qui brille.' : rates > 1 ? o.aide : 'Pas encore. Il se passe autre chose avant.'); }
        });
      }, bouge: function () {}, haut: function () {},
      solution: function () { var q = lieu(ordre.indexOf(k)); return [[q[0] + 85, q[1] + 70]]; }, faux: function () { var q = lieu(ordre.indexOf(k < 3 ? 3 : 0)); return [q[0] + 85, q[1] + 70]; }, valeur: function () { return k; }
    };
  };
  if (typeof module !== 'undefined') module.exports = G; else racine.Gestes = G;
})(this);
