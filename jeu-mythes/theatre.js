/* La scène du théâtre et ses gestes. Chaque geste se fait en touchant ou en tirant, jamais avec un chronomètre, et rien ne se perd :
 *   toucher : plusieurs choses à toucher, dans l'ordre qu'on veut ;   poser : tirer chaque chose à sa place (la toucher suffit) ;
 *   effort : un même objet touché ou tiré plusieurs fois ;            fil : mener quelqu'un le long d'un chemin.
 * pas() dit toujours le prochain geste juste : la petite main le montre quand l'enfant hésite, et le robot s'en sert. */
window.Theatre = (function () {
  'use strict';
  var D = window.Pantins, S = window.Son, VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var zone = document.getElementById('scene'), svg = null, pos = {}, geste = null, tour = 0, prise = null, veille = 0, bavard = function () {}, bravo = function () {}, fini = false, action = 0;
  var T = { gestes: 0 };
  function q(s) { return svg.querySelector(s); }
  function el(nom) { return q('[data-o="' + nom + '"]'); }
  function trans(p) { return 'translate(' + D.n(p.x) + 'px,' + D.n(p.y) + 'px) rotate(' + (p.r || 0) + 'deg) scale(' + (p.sx || p.s) + ',' + (p.sy || p.s) + ')'; }
  /* un objet de la scène ; o.dit : son nom, il devient touchable, avec une zone d'au moins 50 unités */
  T.o = function (nom, x, y, dessin, o) {
    o = o || {}; var p = pos[nom] = { x: x, y: y, s: o.s || 1, r: o.r || 0 }, z = o.zone || [-28, -28, 56, 56];
    return '<g class="o' + (o.cl ? ' ' + o.cl : '') + '" data-o="' + nom + '" style="transform:' + trans(p) + (o.cache ? ';opacity:0' : '') + '"' + (o.dit ? ' role="button" tabindex="0" aria-label="' + o.dit + '"' : '') + '>' + (o.dit ? '<rect class="zone" x="' + z[0] + '" y="' + z[1] + '" width="' + z[2] + '" height="' + z[3] + '" fill="transparent"/>' : '') + '<g class="d">' + dessin + '</g></g>';
  };
  T.monter = function (s, nom) { zone.innerHTML = '<svg viewBox="0 0 400 360" role="group" aria-label="' + nom + '">' + s + '<g id="main" aria-hidden="true"><path d="M-6 30C-16 22 -22 12 -18 8 -14 5 -10 9 -7 13L-7 -10C-7 -17 2 -17 2 -10L2 4C4 0 9 1 9 5 12 2 16 4 16 8 20 6 23 9 22 13L20 28C19 34 14 38 6 38 0 38 -4 34 -6 30Z" fill="#fff" stroke="#241a14" stroke-width="2.500" stroke-linejoin="round"/></g></svg>'; svg = zone.firstChild; };
  T.vider = function () { pos = {}; geste = null; tour++; fini = false; prise = null; clearTimeout(veille); zone.innerHTML = ''; svg = null; };
  T.el = el; T.pos = function (n) { return pos[n]; };
  T.mets = function (nom, dessin) { var e = el(nom); if (e) e.querySelector('.d').innerHTML = dessin; };
  T.va = function (nom, v, ms, douceur) { var e = el(nom), p = pos[nom]; if (!e) return; Object.assign(p, v); e.style.transition = VITE || CALME && ms > 700 || !ms ? 'none' : 'transform ' + ms + 'ms ' + (douceur || 'cubic-bezier(.4,.1,.3,1)') + ', opacity 400ms'; e.style.transform = trans(p); };
  T.montre = function (nom, oui) { var e = typeof nom === 'string' ? el(nom) || q(nom) : nom; if (e) { e.style.transition = VITE ? 'none' : (e.style.transition && e.style.transition !== 'none' ? e.style.transition + ',' : '') + 'opacity 500ms'; e.style.opacity = oui === false ? 0 : oui === true || oui === undefined ? 1 : oui; } };
  T.touchable = function (nom, oui) { var e = el(nom); if (!e) return; if (oui) { e.setAttribute('role', 'button'); e.setAttribute('tabindex', '0'); e.style.pointerEvents = ''; } else { e.removeAttribute('role'); e.removeAttribute('tabindex'); e.style.pointerEvents = 'none'; } };
  T.devant = function (nom) { var e = el(nom); if (e) svg.insertBefore(e, q('#main')); };
  T.apres = function (ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 12) : ms); };
  T.dit = function (t) { bavard(t); };
  T.bruit = function (n) { S.bruit(n); };
  T.secoue = function (nom) { var e = el(nom); if (!e || CALME) return; e = e.querySelector('.d'); e.classList.remove('secoue'); void e.getBoundingClientRect(); e.classList.add('secoue'); };
  T.dans = function (s) { return q(s); };
  T.fini = function (ms) { if (fini) return; fini = true; geste = null; cacheMain(); clearTimeout(veille); [].forEach.call(svg.querySelectorAll('.o[role]'), function (e) { T.touchable(e.dataset.o, false); }); T.apres(ms === undefined ? 700 : ms, bravo); };
  T.ecoute = function (dire, gagner) { bavard = dire; bravo = gagner; };
  T.etat = function () { return { fini: fini, pas: geste && !fini ? geste.pas() : null, gestes: T.gestes }; };
  T.VITE = VITE; T.CALME = CALME;

  /* ---------- une courbe douce qui passe par des points ---------- */
  T.courbe = function (l) {
    var r = [], i, k; for (i = 0; i < l.length - 1; i++) { var a = l[Math.max(0, i - 1)], b = l[i], c = l[i + 1], d = l[Math.min(l.length - 1, i + 2)], m = Math.max(4, Math.round(Math.hypot(c[0] - b[0], c[1] - b[1]) / 4)); for (k = 0; k < m; k++) { var t = k / m, u = t * t, v = u * t; r.push([0, 1].map(function (j) { return 0.5 * (2 * b[j] + (c[j] - a[j]) * t + (2 * a[j] - 5 * b[j] + 4 * c[j] - d[j]) * u + (3 * b[j] - a[j] - 3 * c[j] + d[j]) * v); })); } }
    r.push(l[l.length - 1].slice()); return r;
  };
  T.trace = function (l) { return l.map(function (p, i) { return (i ? 'L' : 'M') + D.n(p[0]) + ' ' + D.n(p[1]); }).join(''); };

  /* ---------- les gestes ---------- */
  function commence(g) { geste = g; veiller(3200); }
  T.toucher = function (o) {
    var faits = {}, k = 0; commence({
      touche: function (nom) { if (o.verrou && o.verrou() || o.liste.indexOf(nom) < 0 || faits[nom]) return false; if (o.refuse && o.refuse(nom)) return true; faits[nom] = 1; k++; if (o.une !== false) T.touchable(nom, false); T.bruit(o.bruit || 'pose'); o.fait(nom, k); if (k >= (o.combien || o.liste.length) && o.fin) { geste = null; o.fin(); } return true; },
      pas: function () { if (o.verrou && o.verrou()) return null; var n = (o.bons || o.liste).filter(function (x) { return !faits[x]; })[0]; return n ? { o: n } : null; } });
  };
  T.poser = function (o) {      // o.places : { objet: { x, y, s, r } } ; o.memes : des objets qui se valent prennent la première place libre
    var faits = {}, k = 0, libres = o.memes ? o.memes.slice() : null; function place(nom) { return libres ? libres[0] : o.places[nom]; }
    var noms = o.memes ? o.liste : Object.keys(o.places);
    function met(nom) { var p = place(nom); if (libres) libres.shift(); faits[nom] = 1; k++; T.touchable(nom, false); T.va(nom, p, 420); T.bruit('pose'); if (o.fait) o.fait(nom, k, p); if (k >= noms.length) { geste = null; T.apres(450, o.fin); } }
    commence({ prend: function (nom) { return noms.indexOf(nom) >= 0 && !faits[nom]; }, touche: function (nom) { if (noms.indexOf(nom) < 0 || faits[nom]) return false; met(nom); return true; },
      lache: function (nom, pt, d) { var p = place(nom); if (Math.hypot(pt.x - p.x, pt.y - p.y - (o.leve || 0)) < (o.rayon || 78)) met(nom); else { T.va(nom, d, 350); T.bruit('non'); T.dit(o.rate || 'Presque ! Regarde où montre la main.'); veiller(300); } },
      pas: function () { var n = noms.filter(function (x) { return !faits[x]; })[0]; if (!n) return null; var p = place(n); return { o: n, vers: [p.x, p.y + (o.leve || 0)] }; } });
  };
  T.effort = function (o) {      // chaque toucher, ou chaque petit bout de chemin tiré, compte pour un
    var k = 0, bloque = 0; function un() { if (k >= o.n || Date.now() < bloque) return; k++; bloque = VITE ? 0 : Date.now() + (o.repos || 130); T.bruit(o.bruit || 'pose'); o.fait(k, k / o.n); if (k >= o.n) { geste = null; o.fin(); } }
    commence({ touche: function (nom) { if (nom !== o.o) return false; un(); return true; }, tire: function (nom, l) { if (nom === o.o) { var m = Math.floor(l / 42); if (m > (this.m || 0)) { this.m = m; un(); } else if (!m) this.m = 0; } }, debut: function () { this.m = 0; }, pas: function () { return { o: o.o }; } });
  };
  T.fil = function (o) {      // o.o suit la courbe o.pts ; toucher devant lui le fait avancer d'un cinquième
    var P = o.pts, i = 0, but = 0, court = false, max = o.pas || 12, L = P.length - 1;
    function met(j) { if (geste !== g) return; i = Math.min(L, j); T.va(o.o, { x: P[i][0], y: P[i][1] }, 0); if (o.fait) o.fait(i / L, i, P[i]); if (i >= L) { geste = null; o.fin(); } }
    function marche() { if (geste !== g || i >= but) { court = false; return; } met(Math.min(but, i + (VITE ? 400 : 2))); requestAnimationFrame(marche); }
    var g = { touche: function () { but = Math.min(L, Math.max(i, but) + Math.ceil(L / 5)); T.bruit('pas'); if (!court) { court = true; marche(); } return true; }, partout: true,
      mene: function (pt) { var m = 1e9, j = i, k; for (k = i; k <= Math.min(L, i + Math.max(max, Math.ceil(L / 4))); k++) { var d = Math.hypot(P[k][0] - pt.x, P[k][1] + (o.dy || 0) - pt.y); if (d < m) { m = d; j = k; } } if (m < 95 && j > i) met(Math.min(j, i + (o.lent || max))); if (o.lent && m > 40 && o.vite) o.vite(); },
      pas: function () { var j = Math.min(L, i + Math.ceil(L / 5)); return { o: o.o, vers: [P[j][0], P[j][1] + (o.dy || 0)], fil: true }; } };
    commence(g); T.va(o.o, { x: P[0][0], y: P[0][1] }, 0); if (o.fait) o.fait(0, 0, P[0]);
  };
  T.libre = function (g) { commence(g); };

  /* ---------- la petite main ---------- */
  function cacheMain() { var m = svg && q('#main'); if (m) { m.style.transition = 'opacity 150ms'; m.style.opacity = 0; } action++; }
  function veiller(ms) { clearTimeout(veille); if (VITE && !T.mainVoulue) return; var ici = tour; veille = setTimeout(function () { if (ici === tour) T.guider(); }, ms); }
  T.guider = function () {
    var p = geste && !fini && geste.pas(), m = svg && q('#main'); if (!m) return; if (!p) return veiller(1200);
    var a = p.de || (pos[p.o] && centre(p.o)) || p.vers, b = p.vers || a, ici = ++action; if (!a) return; m.style.transition = 'none'; m.style.opacity = 1; m.style.transform = 'translate(' + a[0] + 'px,' + (a[1] + 6) + 'px)'; void m.getBoundingClientRect();
    if (p.o && el(p.o)) { el(p.o).classList.add('brille'); setTimeout(function () { var e = svg && el(p.o); if (e) e.classList.remove('brille'); }, 1800); }
    if (!CALME) { m.style.transition = 'transform 1.100s ease-in-out, opacity .300s'; m.style.transform = 'translate(' + b[0] + 'px,' + (b[1] + (p.vers ? 6 : -4)) + 'px)'; }
    setTimeout(function () { if (ici === action && svg && q('#main')) { q('#main').style.opacity = 0; veiller(4200); } }, 1700);
  };
  function centre(nom) { var r = (el(nom).querySelector('.zone') || el(nom)).getBoundingClientRect(), p = ici(r.left + r.width / 2, r.top + r.height / 2); return [p.x, p.y]; }

  /* ---------- le doigt, la souris, le clavier ---------- */
  function ici(x, y) { var m = svg.getScreenCTM(); return { x: (x - m.e) / m.a, y: (y - m.f) / m.d }; }
  T.ecran = function (x, y) { var m = svg.getScreenCTM(); return { x: x * m.a + m.e, y: y * m.d + m.f }; };
  function nomDe(ev) { var e = ev.target.closest && ev.target.closest('.o[role]'); return e ? e.dataset.o : ''; }
  zone.addEventListener('pointerdown', function (ev) {
    if (!svg || !geste || prise) return; cacheMain(); var n = nomDe(ev), p = ici(ev.clientX, ev.clientY); prise = { id: ev.pointerId, nom: n, x: ev.clientX, y: ev.clientY, d: pos[n] && { x: pos[n].x, y: pos[n].y }, p: p, long: 0, dx: ev.clientX, dy: ev.clientY, prend: geste.prend && geste.prend(n), tire: false }; if (geste.debut) geste.debut(p); try { zone.setPointerCapture(ev.pointerId); } catch (e) { /* pointeur fabriqué */ } if (prise.prend) T.devant(n); ev.preventDefault();
  });
  zone.addEventListener('pointermove', function (ev) {
    var r = prise; if (!r || ev.pointerId !== r.id || !geste) return; r.long += Math.hypot(ev.clientX - r.dx, ev.clientY - r.dy); r.dx = ev.clientX; r.dy = ev.clientY; if (!r.tire && Math.hypot(ev.clientX - r.x, ev.clientY - r.y) < 9) return; r.tire = true;
    var p = ici(ev.clientX, ev.clientY); if (r.prend) T.va(r.nom, { x: r.d.x + p.x - r.p.x, y: r.d.y + p.y - r.p.y }, 0); else if (geste.mene) geste.mene(p); else if (geste.tire) geste.tire(r.nom, r.long);
  });
  function leve(ev) {
    var r = prise; if (!r || ev.pointerId !== r.id) return; prise = null; if (!geste) return; T.gestes++; veiller(5200); var p = ici(ev.clientX, ev.clientY);
    if (ev.type === 'pointercancel') { if (r.prend) T.va(r.nom, r.d, 250); return; }
    if (!r.tire) { if (r.nom || geste.partout) geste.touche(r.nom, p); } else if (r.prend && geste.lache) geste.lache(r.nom, pos[r.nom], r.d);
  }
  zone.addEventListener('pointerup', leve); zone.addEventListener('pointercancel', leve);
  zone.addEventListener('keydown', function (ev) { if (!geste) return; var n = nomDe(ev); if ((ev.key === 'Enter' || ev.key === ' ') && n) { ev.preventDefault(); cacheMain(); T.gestes++; geste.touche(n, null); veiller(5200); } else if (/^Arrow/.test(ev.key) && geste.fleche) { ev.preventDefault(); geste.fleche(ev.key.slice(5)); } });
  T.reste = function () { veiller(5200); };
  return T;
})();
