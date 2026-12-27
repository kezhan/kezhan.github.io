/* L'atelier du robot : la vue du tapis. Le trait du doigt, le robot qui roule au vrai rythme, ce que voient ses capteurs, et les deux chemins comparés. */
window.Vue = (function () {
  'use strict';
  var S = window.Sim, D = window.Dessins, $ = function (s) { return document.querySelector(s); }, V = { vitesse: 1 }, m = null, r = null, opt = {}, doigt = [], course = null, tire = null, vrai = [], VITE = /[?&]presse/.test(location.search);
  function f(n) { return Math.round(n * 100) / 100; }
  V.montrer = function (tapis, robot, o) { V.arreter(); m = tapis; r = robot; opt = o || {}; vrai = []; $('#scene').innerHTML = D.tapis(m, r, opt); placer(new S.Etat(r, m)); V.effacerDoigt(); cadran(null); };
  V.robot = function (robot) { r = robot; var g = doigt.slice(); V.montrer(m, r, opt); if (g.length) { doigt = g; dessinerDoigt(); } };
  V.doigt = function () { return doigt; }; V.effacerDoigt = function () { doigt = []; dessinerDoigt(); }; V.roule = function () { return !!course; }; V.chemin = function () { return vrai; };
  function dessinerDoigt() { var p = $('#t-doigt'), b = $('#t-bout'), z = doigt[doigt.length - 1]; if (!p) return; p.setAttribute('d', D.chemin(doigt)); b.innerHTML = z && doigt.length > 1 ? '<circle cx="' + f(z[0]) + '" cy="' + f(z[1]) + '" r="2.600" fill="#7a4fd6" stroke="#fff" stroke-width=".8"/>' : ''; }
  V.poserDoigt = function (l) { doigt = l; dessinerDoigt(); };

  /* ---------- le doigt ---------- */
  function point(ev) { var s = $('#scene svg'), q = s.createSVGPoint(); q.x = ev.clientX; q.y = ev.clientY; q = q.matrixTransform(s.getScreenCTM().inverse()); return [Math.max(0, Math.min(m.l, q.x)), Math.max(0, Math.min(m.h, q.y))]; }
  function loin(a, b) { return Math.hypot(a[0] - b[0], a[1] - b[1]); }
  function depart() { return [m.depart[0], m.depart[1]]; }
  $('#scene').addEventListener('pointerdown', function (ev) {
    if (!m || course || V.ferme) return; var p = point(ev), z = doigt[doigt.length - 1]; ev.preventDefault(); try { $('#scene').setPointerCapture(ev.pointerId); } catch (e) { /* vieux navigateur */ }
    tire = { id: ev.pointerId, n: doigt.length }; if (!z || loin(p, depart()) < S.rayon(r) + 2) { doigt = [depart()]; if (loin(p, depart()) > S.rayon(r) + 2) doigt.push(p); } else doigt.push(p); dessinerDoigt();
  });
  $('#scene').addEventListener('pointermove', function (ev) { if (!tire || ev.pointerId !== tire.id) return; var p = point(ev); if (loin(p, doigt[doigt.length - 1]) > 1.2 && (doigt.length > 1 || loin(p, depart()) > 3)) { doigt.push(p); dessinerDoigt(); } });
  ['pointerup', 'pointercancel'].forEach(function (n) { $('#scene').addEventListener(n, function (ev) { if (!tire || ev.pointerId !== tire.id) return; tire = null; if (V.trace) V.trace(S.longueur(doigt)); }); });
  $('#scene').addEventListener('keydown', function (ev) { var k = { ArrowRight: [1, 0], ArrowLeft: [-1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key], z; if (!k || !m || course || V.ferme) return; ev.preventDefault(); if (!doigt.length) doigt = [depart()]; z = doigt[doigt.length - 1]; doigt.push([Math.max(0, Math.min(m.l, z[0] + 4 * k[0])), Math.max(0, Math.min(m.h, z[1] + 4 * k[1]))]); dessinerDoigt(); if (V.trace) V.trace(S.longueur(doigt)); });
  /* un doigt montre le geste, sans dire le chemin */
  V.inviter = function () { var d = m.depart, a = d[2] * Math.PI / 180, x = d[0], y = d[1]; $('#dessus').innerHTML = '<g class="invite" style="--dx:' + f(16 * Math.cos(a)) + 'px;--dy:' + f(16 * Math.sin(a)) + 'px"><circle cx="' + f(x) + '" cy="' + f(y) + '" r="4.500" fill="#7a4fd6" opacity=".35"/><path transform="translate(' + f(x - 2) + ' ' + f(y) + ') scale(.42)" d="M5 1a3 3 0 0 1 6 0v12l9 2.500a4 4 0 0 1 3 4.500l-1.500 10H8L0 19a2.600 2.600 0 0 1 4 -3.200l1 1z" fill="#ffd9bd" stroke="#2d2a45" stroke-width="1.800" stroke-linejoin="round"/></g>'; };
  V.guide = function (l) { $('#t-aide').setAttribute('d', l ? D.chemin(l) : ''); };

  /* ---------- le robot roule ---------- */
  function placer(e) {
    var c = 2 * r.d * Math.PI; $('#rivet').setAttribute('transform', 'translate(' + f(e.x) + ' ' + f(e.y) + ') rotate(' + f(e.a) + ')'); $('.pneu-g').setAttribute('stroke-dashoffset', f(-e.g * c / 2 % 1.25)); $('.pneu-d').setAttribute('stroke-dashoffset', f(-e.d * c / 2 % 1.25));
    var a = e.a * Math.PI / 180, n = S.nez(r), x = e.x + n * Math.cos(a), y = e.y + n * Math.sin(a); if (r.distance) { var d = e.distance(), k = d * 0.07 + 0.8; $('#echo').setAttribute('d', 'M' + f(x) + ' ' + f(y) + 'L' + f(x + d * Math.cos(a) - k * Math.sin(a)) + ' ' + f(y + d * Math.sin(a) + k * Math.cos(a)) + 'L' + f(x + d * Math.cos(a) + k * Math.sin(a)) + ' ' + f(y + d * Math.sin(a) - k * Math.cos(a)) + 'Z'); } else $('#echo').setAttribute('d', '');
    var o = $('.oeil'); if (o) o.setAttribute('fill', D.TEINTES[e.couleur()]); var v = $('.parechocs.vif'); if (v) v.setAttribute('stroke', e.touche ? '#e8464f' : '#ff8f5a'); e.pris.forEach(function (p, i) { var g = $('.astre-' + i); if (g) g.classList.toggle('prise', p); });
  }
  function cadran(e) {
    var z = $('#cadran'), t = function (v) { return (Math.round(v * 10) / 10).toFixed(1).replace('.', ',').replace('-', '−'); }; z.hidden = !e || opt.pas; if (z.hidden) return;
    z.innerHTML = '<span>roue gauche <b>' + t(e.g) + '</b></span><span>roue droite <b>' + t(e.d) + '</b></span>' + (r.distance ? '<span>mur <b>' + Math.round(e.distance()) + ' cm</b></span>' : '') + (r.couleur ? '<span>sol <b>' + e.couleur() + '</b></span>' : '') + (r.contact ? '<span>contact <b>' + (e.touche ? 'oui' : 'non') + '</b></span>' : '');
  }
  /* roule jusqu'au bout ; allume(bloc, sous) à chaque ordre, fini(bilan) à l'arrivée */
  V.lancer = function (prog, allume, fini) {
    V.arreter(); $('#dessus').innerHTML = ''; var e = new S.Etat(r, m), ici = null, g = S.derouler(e, prog, function (b, s) { ici = [b, s]; }), reste = 0, avant = 0, k = 0, c = { e: e }; vrai = [[e.x, e.y]]; course = c; placer(e);
    function pas(n) { while (n-- > 0) { if (g.next().done) return true; if (++k % 5 === 0) vrai.push([e.x, e.y]); } return false; }
    function bout() { course = null; vrai.push([e.x, e.y]); placer(e); $('#t-vrai').setAttribute('d', D.chemin(vrai)); cadran(e); if (ici) allume(ici[0], ici[1]); var fin = S.bilan(e, vrai, ici && ici[0]); if (e.fin === 'choc') choc(e); fini(fin); }
    if (VITE) { while (!pas(5000)) { /* tout d'un coup */ } setTimeout(function () { if (course === c) bout(); }, 5); return; }
    (function image(t) {
      if (course !== c) return; var dt = Math.min(0.05, (t - avant) / 1000 || 0); avant = t; reste += dt * V.vitesse / S.DT; var n = Math.floor(reste); reste -= n; if (pas(n)) return bout();
      placer(e); $('#t-vrai').setAttribute('d', D.chemin(vrai)); if (k % 3 < 2) cadran(e); if (ici) allume(ici[0], ici[1]); requestAnimationFrame(image);
    })(0);
  };
  function choc(e) { var a = e.a * Math.PI / 180, R = S.rayon(r), x = e.x + R * Math.cos(a), y = e.y + R * Math.sin(a); $('#dessus').innerHTML = '<g class="boum" style="transform-origin:' + f(x) + 'px ' + f(y) + 'px"><path d="' + D.etoile(x, y, 6) + '" fill="#ffd257" stroke="#e8464f" stroke-width="1.200" stroke-linejoin="round"/></g>'; }
  V.arreter = function () { course = null; };
  V.loupe = function (p) { if (p) $('#dessus').innerHTML += '<g class="loupe" style="transform-origin:' + f(p[0]) + 'px ' + f(p[1]) + 'px"><circle cx="' + f(p[0]) + '" cy="' + f(p[1]) + '" r="6" fill="none" stroke="#e8464f" stroke-width="1.300"/></g>'; };
  V.aDepart = function () { if (m) { placer(new S.Etat(r, m)); $('#dessus').innerHTML = ''; cadran(null); } };
  return V;
})();
