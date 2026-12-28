// Le microscope magique : les scènes où l'on agit vraiment (plonger, suivre, régler, préparer, mesurer).
// Une scène reçoit (hôte, manche, jeu) et rend { detruire, etat }. « jeu » donne : age, verrou(), reussi(el), erreur(el, texte),
// aide(texte) (un mot d'explication qui ne compte pas comme une faute), consigne(texte), calme(), son.
// Une seule règle pour la fluidité : une image n'est redessinée que si quelque chose a bougé, et jamais onglet caché.
(function (racine) {
  'use strict';
  var V = racine.Vues, D = racine.Dessins, M = racine.Missions, PI2 = Math.PI * 2;
  function el(cl, html, balise) { var e = document.createElement(balise || 'div'); if (cl) e.className = cl; if (html) e.innerHTML = html; return e; }
  function borne(x, a, b) { return x < a ? a : x > b ? b : x; }
  function virgule(x) { return String(x).replace('.', ','); }
  function rond2(x) { var p = Math.pow(10, Math.floor(Math.log(x) / Math.LN10)); return Math.round(x / p) * p; }
  function mesure(um) {   // une longueur en clair ; les nombres à virgule sont pour la troisième série
    var x; if (um >= 1e6) x = rond2(um) / 1e6 + ' m'; else if (um >= 1e4) x = Math.round(rond2(um) / 1e4) + ' cm'; else if (um >= 1000) x = Math.round(rond2(um) / 1000) + ' mm'; else if (document.body.dataset.serie !== '9') x = rond2(um) + ' millièmes de mm'; else x = +(rond2(um) / 1000).toPrecision(1) + ' mm'; return virgule(x);
  }

  /* ───────────── l'oculaire : un canvas rond, bordé de laiton ───────────── */
  var champs = [], repos = false;
  function Champ(hote, peindre) {
    var boite = el('champ'), oc = el('oculaire'), cv = document.createElement('canvas'), c = cv.getContext('2d'), s = { R: 0, css: 0, t: 0, actif: false, mort: false, tour: 0, avant: 0, dpr: 1 };
    oc.appendChild(cv); oc.appendChild(el('bague')); boite.appendChild(oc); hote.appendChild(boite);
    function image(now) {
      s.tour = 0; if (s.mort || !s.R) return; var dt = s.avant ? borne((now - s.avant) / 1000, 0, 0.05) : 0.016; s.avant = now; s.t += dt;
      c.setTransform(1, 0, 0, 1, 0, 0); c.clearRect(0, 0, cv.width, cv.height); c.translate(s.R, s.R); c.save(); c.beginPath(); c.arc(0, 0, s.R, 0, PI2); c.clip(); peindre(c, s.R, s.t, dt); c.restore();
      if (s.actif && !document.hidden && !repos) demande(); else s.avant = 0;
    }
    function demande() { if (!s.tour && !s.mort) s.tour = requestAnimationFrame(image); }
    function mesurer() {
      var w = boite.clientWidth, h = boite.clientHeight, k = Math.floor(Math.min(w, h)); if (k < 20 || k === s.css) return;
      s.css = k; s.dpr = Math.min(window.devicePixelRatio || 1, 2, 1000 / k); oc.style.width = oc.style.height = k + 'px'; cv.width = cv.height = Math.round(k * s.dpr); s.R = cv.width / 2; if (s.taille) s.taille(); if (s.pret) { if (s.tour) cancelAnimationFrame(s.tour); image(performance.now()); } else demande();   // après un changement de taille : redessiné tout de suite, sans éclair vide
    }
    var ro = window.ResizeObserver ? new ResizeObserver(mesurer) : null; if (ro) ro.observe(boite); else window.addEventListener('resize', mesurer);
    s.oc = oc; s.cv = cv; s.redessine = demande; s.mesurer = mesurer;
    s.anime = function (oui) { s.actif = oui; if (oui) demande(); };
    s.lieu = function (e) { var b = oc.getBoundingClientRect(); return [(e.clientX - b.left - b.width / 2) * s.dpr, (e.clientY - b.top - b.height / 2) * s.dpr]; };   // en pixels du canvas, depuis le centre
    s.detruire = function () { s.mort = true; if (s.tour) cancelAnimationFrame(s.tour); if (ro) ro.disconnect(); else window.removeEventListener('resize', mesurer); champs.splice(champs.indexOf(s), 1); };
    champs.push(s); mesurer(); s.pret = true; return s;
  }
  function reveiller() { champs.forEach(function (s) { if (s.actif) { s.avant = 0; s.redessine(); } }); }
  document.addEventListener('visibilitychange', function () { if (!document.hidden) reveiller(); });
  function mettreAuRepos(oui) { var avant = repos; repos = oui; if (avant && !oui) reveiller(); }

  function anneau(c, x, y, r, dpr, col) { c.beginPath(); c.arc(x, y, r, 0, PI2); c.strokeStyle = '#0d2b36'; c.lineWidth = 8 * dpr; c.stroke(); c.strokeStyle = col || '#ffd23f'; c.lineWidth = 4.5 * dpr; c.stroke(); }
  function regle(c, R, champ, dpr, fixe) {   // la barre d'échelle, en bas de l'oculaire ; « fixe » : une longueur choisie, dessinée plus haut
    var um = fixe || 1, k = [1, 2, 5], i = 0; if (!fixe) while ((um = k[i % 3] * Math.pow(10, Math.floor(i / 3))) < champ * 0.2) i++;
    var L = um / champ * 2 * R, y = R * (fixe ? 0.5 : 0.8), t = mesure(um), f = Math.max(12 * dpr, R * 0.058); c.font = '800 ' + f + 'px "Baloo 2", sans-serif'; c.textAlign = 'center';
    var w = Math.max(L, c.measureText(t).width) + 18 * dpr; c.fillStyle = 'rgba(13,43,54,.82)'; c.beginPath(); c.roundRect(-w / 2, y - f * 1.35, w, f * 1.95, 8 * dpr); c.fill(); c.fillStyle = '#fff'; c.fillText(t, 0, y - f * 0.25); c.fillRect(-L / 2, y + f * 0.12, L, 3 * dpr); c.fillRect(-L / 2, y - f * 0.08, 2.5 * dpr, f * 0.45); c.fillRect(L / 2 - 2.5 * dpr, y - f * 0.08, 2.5 * dpr, f * 0.45);
  }
  // un bouton qui agit tant qu'on le tient, et aussi d'un simple toucher ou au clavier
  function tenir(b, debut, fin, coup) {
    var id = null; function lacher(e) { if (id === null || (e && e.pointerId !== undefined && e.pointerId !== id)) return; id = null; b.classList.remove('tenu'); fin(); }
    b.addEventListener('pointerdown', function (e) { if (id !== null || e.button > 0 || b.disabled) return; id = e.pointerId; try { b.setPointerCapture(id); } catch (x) { /* rien */ } b.classList.add('tenu'); debut(); });
    ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (n) { b.addEventListener(n, lacher); }); b.addEventListener('contextmenu', function (e) { e.preventDefault(); });
    b.addEventListener('click', function (e) { if (e.detail === 0 && !b.disabled) coup(); });
    var perdu = function () { lacher(); }; window.addEventListener('blur', perdu); return function () { window.removeEventListener('blur', perdu); };
  }

  /* ───────────── plonger ───────────── */
  var DIT = { nervure: 'une nervure', cellule: 'une cellule', chloroplaste: 'un grain vert', noyau: 'le noyau', goutte: 'une goutte', grenouille: 'une grenouille', nenuphar: 'une feuille de nénuphar', bacterie: 'une bactérie' };
  function nomDe(t) { return DIT[t] || M.NOMS[t] || ''; }
  function distance(p, q) {   // d'un point à une zone (disque ou segment épais), 0 dedans
    if (q.x2 === undefined) return Math.max(0, Math.hypot(p[0] - q.x, p[1] - q.y) - q.r);
    var dx = q.x2 - q.x, dy = q.y2 - q.y, u = borne(((p[0] - q.x) * dx + (p[1] - q.y) * dy) / (dx * dx + dy * dy || 1), 0, 1); return Math.max(0, Math.hypot(p[0] - q.x - u * dx, p[1] - q.y - u * dy) - q.r);
  }
  var AIDE = {
    nervure: 'Les nervures sont les lignes claires.', chloroplaste: 'Les grains verts sont rangés au bord de la cellule.', cellule: 'Une cellule est une petite case fermée.', goutte: 'Cherche une petite boule brillante, au milieu de la vue.',
    paramecie: 'La paramécie a une forme de semelle, avec des cils tout autour.', diatomee: 'La diatomée a la forme d’un petit bateau doré.', bacterie: 'Les bactéries sont les tout petits bâtonnets violets.'
  };
  function plongee(hote, t, jeu) {
    var libre = !!t.libre, monde = t.monde, champ = t.de, v = 0, tient = 0, arrive = false, marque = null, touches = [], but = t.a, coupe = [], reste = 0;
    hote.className = 'instrument plongee' + (libre ? ' libre' : '');
    var s = Champ(hote, function (c, R, tt, dt) {
      if (!jeu.calme()) {
        var vise = tient || (reste > 0 ? 1 : 0); if (reste > 0) reste -= dt; v += (vise * 1.25 - v) * Math.min(1, dt * 7); if (Math.abs(v) < 0.004) v = 0; if (v) avancer(v * dt);
      }
      touches = []; V.monde(c, monde, champ, R, jeu.calme() ? 0 : tt, touches); regle(c, R, champ, s.dpr);
      if (marque) { var m = marque.t ? touches.filter(function (q) { return q.type === marque.t; }).sort(function (a, b) { return Math.hypot(a.x - marque.x, a.y - marque.y) - Math.hypot(b.x - marque.x, b.y - marque.y); })[0] : null; if (m) { var mx = m.x2 === undefined ? m.x : marque.x, my = m.x2 === undefined ? m.y : marque.y; if (m.type === 'nervure') { mx = marque.x; my = marque.y; } anneau(c, mx, my, borne(m.r * 1.25, 16 * s.dpr, R * 0.6), s.dpr); } }
    });
    (function prepare() { var fini = false, n = setTimeout(function () { if (!fini && (s.R ? (libre || monde === 'feuille') && V.preparer(s.R) : true)) prepare(); }, 160); coupe.push(function () { fini = true; clearTimeout(n); }); })();   // les étages lourds de la feuille, peints d'avance, un par un
    function avancer(d) {
      champ = borne(champ * Math.exp(-d), libre ? 40 : but, libre ? t.max : t.de); if (panneau) maj();
      if (!libre && !arrive && champ <= but * 1.001) { arrive = true; v = tient = reste = 0; plus.disabled = true; plus.classList.add('fini'); if (questions) { questions.hidden = false; plus.hidden = true; montrees = performance.now(); } oc.classList.add('cherche'); jeu.son.arrive(); }
    }
    function pas(sens) { if (jeu.calme()) { avancer(sens * 0.9); s.redessine(); } else if (sens > 0) reste = Math.max(reste, 0) + 0.45; }
    var oc = s.oc, panneau = el('panneau'), larg = el('largeur', '<span>Largeur de la vue</span><b></b>', 'p'), plus = el('gros plonger', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 3v15M5 12l7 7 7-7"/></svg><span>Plonger</span>', 'button'), questions = null, montrees = 0;
    plus.type = 'button'; if (jeu.age > 4 || libre) panneau.appendChild(larg); panneau.appendChild(plus);
    coupe.push(tenir(plus, function () { if (jeu.calme()) { pas(1); return; } tient = 1; reste = 0.3; }, function () { tient = 0; }, function () { pas(1); }));
    if (libre) {
      var moins = el('gros clair remonter', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 21V6M5 12l7-7 7 7"/></svg><span>Remonter</span>', 'button'); moins.type = 'button'; panneau.appendChild(moins);
      coupe.push(tenir(moins, function () { if (jeu.calme()) { pas(-1); return; } tient = -1; }, function () { tient = 0; reste = 0; }, function () { champ = Math.min(t.max, champ * 2); maj(); s.redessine(); }));
      var autre = el('gros clair', '<span></span>', 'button'); autre.type = 'button'; autre.id = 'autreMonde'; panneau.appendChild(autre);
      autre.addEventListener('click', function () { monde = monde === 'mare' ? 'feuille' : 'mare'; t.max = monde === 'mare' ? 1200000 : 300000; champ = t.max; v = reste = 0; jeu.son.clic(); maj(); s.redessine(); });
    }
    if (t.bon) { questions = el('reponses'); questions.hidden = true; questions.innerHTML = M.melange([t.bon].concat(t.faux)).map(function (r) { return '<button type="button" class="carte" data-v="' + r + '"><span>' + r.replace(/ (mm|cm)/g, '\u00a0$1') + '</span></button>'; }).join(''); panneau.appendChild(questions);
      questions.addEventListener('click', function (e) { var b = e.target.closest('.carte'); if (!b || b.disabled || jeu.verrou() || performance.now() - montrees < 400) return; /* les réponses surgissent sous le doigt qui plongeait : cet appui-là ne compte pas */ if (b.dataset.v === t.bon) { b.classList.add('bon'); jeu.reussi(b); } else { b.disabled = true; b.classList.add('non'); jeu.erreur(b, t.fait); } }); }
    hote.appendChild(panneau);
    var dite = '';
    function maj() { var b = larg.querySelector('b'); b.textContent = mesure(champ); if (libre) { autre.querySelector('span').textContent = monde === 'mare' ? 'Voir la feuille' : 'Voir la mare'; var l = M.LIBRE[monde].filter(function (x) { return champ > x[0]; })[0]; if (l && l[1] !== dite) { dite = l[1]; jeu.consigne(dite); } } }
    maj();
    oc.addEventListener('wheel', function (e) { e.preventDefault(); if (jeu.verrou() || arrive) return; var d = -e.deltaY * 0.0022; if (d > 0 || libre) { avancer(borne(d, -0.4, 0.4)); s.redessine(); } }, { passive: false });
    if (libre) {   // pincer pour zoomer
      var doigts = {}, ecart = 0; function deux() { var k = Object.keys(doigts); return k.length === 2 ? Math.hypot(doigts[k[0]][0] - doigts[k[1]][0], doigts[k[0]][1] - doigts[k[1]][1]) : 0; }
      oc.addEventListener('pointerdown', function (e) { doigts[e.pointerId] = [e.clientX, e.clientY]; ecart = deux(); });
      oc.addEventListener('pointermove', function (e) { if (!doigts[e.pointerId]) return; doigts[e.pointerId] = [e.clientX, e.clientY]; var d = deux(); if (d && ecart) { avancer(Math.log(d / ecart) * 1.4); s.redessine(); } ecart = d; });
      ['pointerup', 'pointercancel', 'pointerleave'].forEach(function (n) { oc.addEventListener(n, function (e) { delete doigts[e.pointerId]; ecart = 0; }); });
    } else oc.addEventListener('pointerdown', function (e) {
      if (jeu.verrou() || e.button > 0) return;
      if (!arrive) { jeu.aide(jeu.age === 4 ? 'Appuie sur le bouton jaune pour plonger.' : 'Continue d’abord à plonger : garde le doigt sur le bouton jaune.'); return; }
      if (!t.cible) return;
      var p = s.lieu(e), tol = 26 * s.dpr, z = touches.map(function (q) { return [distance(p, q), q]; }).sort(function (a, b) { return a[0] - b[0]; }), bon = z.filter(function (a) { return a[1].type === t.cible; })[0], autre = z.filter(function (a) { return a[1].type !== t.cible && a[1].type !== 'cellule' && a[1].type !== 'nenuphar'; })[0];
      // on touche la cible si elle est assez près, et si rien d'autre n'est franchement plus près
      if (bon && bon[0] <= tol && !(autre && autre[0] < bon[0] - 10 * s.dpr)) { marque = { t: t.cible, x: p[0], y: p[1] }; oc.classList.remove('cherche'); s.redessine(); jeu.reussi(oc); }
      else jeu.erreur(oc, (autre && autre[0] < tol && nomDe(autre[1].type) ? 'Ça, c’est ' + nomDe(autre[1].type) + '. ' : '') + (AIDE[t.cible] || ''));
    });
    s.anime(!jeu.calme());
    return { detruire: function () { coupe.forEach(function (f) { f(); }); s.detruire(); }, etat: function () {
      var b = oc.getBoundingClientRect(), R = b.width / 2, q = touches.filter(function (z) { return z.type === t.cible && Math.hypot(z.x, z.y) < s.R * 0.8; }).sort(function (a, b) { return Math.hypot(a.x, a.y) - Math.hypot(b.x, b.y); })[0];
      var vide = null, i, x, y, T = touches.filter(function (z) { return z.type === t.cible; });   // un endroit loin de toute bonne réponse, pour se tromper exprès
      for (i = 0; i < 400 && !vide && t.cible; i++) { x = Math.cos(i * 2.4) * Math.sqrt(i / 400) * s.R * 0.85; y = Math.sin(i * 2.4) * Math.sqrt(i / 400) * s.R * 0.85; if (T.every(function (z) { return distance([x, y], z) > 34 * s.dpr; })) vide = [b.left + R + x / s.dpr, b.top + R + y / s.dpr]; }
      return { arrive: arrive, champ: champ, monde: monde, vide: vide, cible: q && [b.left + R + q.x / s.dpr, b.top + R + q.y / s.dpr] };
    } };
  }

  /* ───────────── suivre un habitant du bout du doigt ───────────── */
  function suivre(hote, t, jeu) {
    hote.className = 'instrument seul'; var qui = t.qui, L = { paramecie: 0.76, daphnie: 0.72, rotifere: 0.72, euglene: 0.66 }[qui], phase = Math.random() * 6, a = phase, pos = [0, 0], cap = 0, jauge = 0, fini = false, traces = [], doigt = null, pres = false, saut = 0;
    function lieu(u) { return [0.52 * Math.sin(u) + 0.1 * Math.sin(2.3 * u), 0.5 * Math.sin(0.73 * u + 1.2)]; }
    var s = Champ(hote, function (c, R, tt, dt) {
      var vit = 0.42 * t.allure * (jeu.calme() ? 0.45 : 1); if (qui === 'daphnie') { saut = (tt % 1.1) / 1.1; vit *= saut < 0.45 ? 2.1 * Math.sin(saut / 0.45 * Math.PI) : 0.05; }
      if (!fini) a += vit * dt; pos = lieu(a); var q = lieu(a + 0.05), vers = Math.atan2(q[1] - pos[1], q[0] - pos[0]), d = ((vers - cap + Math.PI * 3) % PI2) - Math.PI; cap += d * Math.min(1, dt * 5);
      pres = !!doigt && Math.hypot(doigt[0] - pos[0] * R, doigt[1] - pos[1] * R) < Math.max(R * 0.36, 62 * s.dpr);
      if (pres && !fini) { jauge += dt / 5.5; traces.push([pos[0], pos[1], 1]); }
      V.fondClair(c2(c, R)); c.restore(); c.save(); c.scale(R, R); V.poussieres(c, 30); c.restore();
      traces = traces.filter(function (p) { p[2] -= dt * 0.7; return p[2] > 0; }); c.fillStyle = '#ffd23f'; traces.forEach(function (p, i) { if (i % 5) return; c.globalAlpha = p[2] * 0.8; c.beginPath(); c.arc(p[0] * R, p[1] * R, R * 0.028 * p[2], 0, PI2); c.fill(); }); c.globalAlpha = 1;
      if (doigt && !fini) { c.beginPath(); c.arc(pos[0] * R, pos[1] * R, R * L * 0.62, 0, PI2); c.fillStyle = pres ? 'rgba(255,210,63,.35)' : 'rgba(255,255,255,.4)'; c.fill(); }
      V.bete(c, qui, pos[0] * R, pos[1] * R, L * R, cap, jeu.calme() ? 0 : tt);
      c.lineCap = 'round'; c.beginPath(); c.arc(0, 0, R * 0.955, 0, PI2); c.strokeStyle = 'rgba(13,43,54,.25)'; c.lineWidth = R * 0.05; c.stroke(); if (jauge > 0.005) { c.beginPath(); c.arc(0, 0, R * 0.955, -Math.PI / 2, -Math.PI / 2 + PI2 * Math.min(1, jauge)); c.strokeStyle = '#ffb21e'; c.stroke(); }
      if (jauge >= 1 && !fini) { fini = true; doigt = null; jeu.reussi(s.oc); }
      if (fini && !traces.length) s.anime(!jeu.calme());
    });
    function c2(c, R) { c.save(); c.scale(R, R); return c; }
    var id = null, oc = s.oc;
    oc.addEventListener('pointerdown', function (e) { if (fini) return; id = e.pointerId; doigt = s.lieu(e); try { oc.setPointerCapture(id); } catch (x) { /* rien */ } var p = [pos[0] * s.R, pos[1] * s.R]; if (Math.hypot(doigt[0] - p[0], doigt[1] - p[1]) < Math.max(s.R * 0.36, 62 * s.dpr)) { jauge += 0.03; jeu.son.clic(); } });   // tapoter la bête compte aussi un peu
    oc.addEventListener('pointermove', function (e) { if (fini) return; if (e.pointerId === id || (id === null && e.pointerType === 'mouse')) doigt = s.lieu(e); });
    ['pointerup', 'pointercancel'].forEach(function (n) { oc.addEventListener(n, function (e) { if (e.pointerId === id) { id = null; if (e.pointerType !== 'mouse') doigt = null; } }); });
    oc.addEventListener('pointerleave', function (e) { if (e.pointerType === 'mouse' && id === null) doigt = null; });
    s.anime(true);
    return { detruire: s.detruire, etat: function () { var b = oc.getBoundingClientRect(); return { cible: [b.left + b.width / 2 + pos[0] * b.width / 2, b.top + b.height / 2 + pos[1] * b.height / 2], jauge: jauge }; } };
  }

  /* ───────────── la molette et la mise au point ───────────── */
  function molette(nom, pasPx, tourne, cl) {   // une grosse molette striée, à faire glisser, avec deux boutons ; tourne(d) reçoit le déplacement
    var b = el('molette ' + (cl || ''), '<button type="button" class="cran" data-s="-1" aria-label="' + nom + ' : tourner à gauche"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M15 5l-7 7 7 7"/></svg></button><div class="roue" role="group" aria-label="' + nom + '"><i></i><span>' + nom + '</span></div><button type="button" class="cran" data-s="1" aria-label="' + nom + ' : tourner à droite"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5l7 7-7 7"/></svg></button>');
    var roue = b.querySelector('.roue'), stries = roue.querySelector('i'), id = null, x0 = 0, x = 0, coupe = [];
    function bouge(px) { if (tourne(px * pasPx) === false) return; x += px; stries.style.transform = 'translate3d(' + (((x % 24) + 24) % 24 - 24) + 'px,0,0)'; }
    roue.addEventListener('pointerdown', function (e) { if (id !== null || e.button > 0) return; id = e.pointerId; x0 = e.clientX; try { roue.setPointerCapture(id); } catch (y) { /* rien */ } });
    roue.addEventListener('pointermove', function (e) { if (e.pointerId !== id) return; var d = e.clientX - x0; x0 = e.clientX; if (d) bouge(d); });
    ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (n) { roue.addEventListener(n, function (e) { if (e.pointerId === id) id = null; }); });
    Array.prototype.forEach.call(b.querySelectorAll('.cran'), function (c) {
      var se = +c.dataset.s, tour = 0, avant = 0; function va(t) { bouge(se * Math.min(40, t - avant) * 0.11); avant = t; tour = requestAnimationFrame(va); }
      coupe.push(tenir(c, function () { bouge(se * 7); avant = performance.now(); cancelAnimationFrame(tour); tour = requestAnimationFrame(va); }, function () { cancelAnimationFrame(tour); }, function () { bouge(se * 10); }));
      coupe.push(function () { cancelAnimationFrame(tour); });
    });
    return { el: b, detruire: function () { coupe.forEach(function (f) { f(); }); } };
  }
  function Flou(hote, peindre) {   // l'oculaire et son image, plus ou moins floue : flou va de 0 à 1
    var L = null, flou = 1, s = Champ(hote, function (c, R) {
      if (!L) prepare(); var x = Math.min(0.999, Math.pow(borne(flou, 0, 1), 0.8)) * (L.length - 1), i = Math.floor(x), f = x - i; c.imageSmoothingEnabled = true;
      c.drawImage(L[i], -R, -R, 2 * R, 2 * R); if (f > 0.01) { c.globalAlpha = f; c.drawImage(L[i + 1], -R, -R, 2 * R, 2 * R); c.globalAlpha = 1; }
    });
    function prepare() { var k = document.createElement('canvas'); k.width = k.height = Math.round(2 * s.R); var c = k.getContext('2d'); c.translate(s.R, s.R); peindre(c, s.R); L = V.flous(k); }
    s.taille = function () { L = null; }; s.change = function () { L = null; s.redessine(); }; s.regle = function (f) { if (f !== flou) { flou = f; s.redessine(); } }; return s;
  }
  function nettete(hote, t, jeu) {
    hote.className = 'instrument molettes'; var net = (Math.random() - 0.5) * 0.5, z = net + (Math.random() < 0.5 ? -1 : 1) * (0.62 + Math.random() * 0.25), fini = false, attente = 0;
    var s = Flou(hote, function (c, R) { V.peindre(c, t.vue, R, 1); });
    function maj() { s.regle(Math.min(1, Math.max(0, Math.abs(z - net) - 0.015) * 1.5)); }
    function tourne(d) {
      if (fini || jeu.verrou()) return false; z = borne(z + d, -1.2, 1.2); maj(); clearTimeout(attente);
      if (Math.abs(z - net) < 0.06) attente = setTimeout(function () { if (fini || jeu.verrou()) return; fini = true; z = net; maj(); s.oc.classList.add('net'); jeu.reussi(s.oc); }, 420);
    }
    var p = el('panneau'), m = molette('Molette', 0.0021, tourne, 'grande'); p.appendChild(m.el); hote.appendChild(p); s.regle(0.99); maj();
    return { detruire: function () { clearTimeout(attente); m.detruire(); s.detruire(); }, etat: function () { return { ecart: (net - z) / 0.0021 }; } };
  }

  /* ───────────── régler le microscope ───────────── */
  function objet(id, pret) { var i = new Image(); i.onload = pret; i.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent('<svg xmlns="http://www.w3.org/2000/svg" width="600" height="600" viewBox="0 0 100 100">' + D.brut(id) + '</svg>'); return i; }   // un dessin SVG, prêt pour le canvas
  function microscope(hote, t, jeu) {
    hote.className = 'instrument reglage'; var OB = { 4: 4500, 10: 1800, 40: 450 }, ob = 0, z = 0, voulu = 4, ms = [], fini = false, casse = false, dessin = objet('microscope', function () { s.change(); });
    var s = Flou(hote, function (c, R) { if (!ob) { c.fillStyle = '#12333d'; c.fillRect(-R, -R, 2 * R, 2 * R); c.save(); c.scale(R, R); V.poussieres(c, 30, 'rgba(255,255,255,.18)'); c.restore(); if (dessin.complete) c.drawImage(dessin, -0.55 * R, -0.55 * R, 1.1 * R, 1.1 * R); return; } V.lame(c, t.prep, OB[ob], R); regle(c, R, OB[ob], s.dpr); });
    function maj() { s.regle(ob ? Math.min(1, Math.max(0, Math.abs(z) - 0.012) * 1.6) : 0); }
    var p = el('panneau'), ligne = el('objectifs', '<b>Objectif</b>' + [4, 10, 40].map(function (o) { return '<button type="button" class="objectif" data-o="' + o + '" aria-pressed="false">× ' + o + '</button>'; }).join('')), val = el('gros', 'C’est net !', 'button'), gx = el('grossit', '', 'p'); val.type = 'button'; val.id = 'net'; val.disabled = true;
    function tourne(k) { return function (d) {
      if (fini || jeu.verrou() || !ob) return false;
      if (k === 'grosse' && ob === 40) { if (!casse) { casse = true; jeu.erreur(m1.el, 'À × 40, l’objectif touche presque la lamelle : la grosse vis pourrait la casser. Prends la petite vis.'); } return false; }
      z = borne(z + d, -1.2, 1.2); maj(); }; }
    var m1 = molette('Grosse vis', 0.0042, tourne('grosse'), 'forte'), m2 = molette('Petite vis', 0.0011, tourne('petite'), 'fine'); ms = [m1, m2];
    [ligne, m1.el, m2.el, val, gx].forEach(function (x) { p.appendChild(x); }); hote.appendChild(p); maj();
    ligne.addEventListener('click', function (e) {
      var b = e.target.closest('.objectif'); if (!b || fini || jeu.verrou()) return; var o = +b.dataset.o; if (o === ob) return;
      if (o !== voulu) { if (!ob) jeu.erreur(b, 'On commence toujours par × 4 : il montre la plus grande zone, et l’échantillon se trouve vite.'); else if (voulu === ob) jeu.aide('Avant de changer d’objectif, rends l’image nette et touche « C’est net ! ».'); else jeu.erreur(b, 'On grossit petit à petit : après × ' + ob + ', prends × ' + voulu + '.'); return; }
      ob = o; z = (Math.random() < 0.5 ? -1 : 1) * (o === 4 ? 0.7 : o === 10 ? 0.4 : 0.24); jeu.son.pose(); val.disabled = false;
      Array.prototype.forEach.call(ligne.querySelectorAll('.objectif'), function (x) { x.setAttribute('aria-pressed', String(x === b)); x.classList.toggle('mis', x === b); }); gx.textContent = '10 × ' + o + ' = ' + 10 * o + ' fois'; s.change(); maj();
      jeu.consigne(o === 4 ? 'Tourne la grosse vis, puis la petite vis, jusqu’à voir net.' : o === 10 ? 'On voit plus gros, mais un peu flou. Refais la mise au point.' : 'Voici × 40. Quelle vis tournes-tu pour voir net ?');
    });
    val.addEventListener('click', function () {
      if (fini || jeu.verrou() || !ob || voulu !== ob) return;
      if (Math.abs(z) > 0.05) { jeu.erreur(val, 'Pas encore : les bords sont flous. Tourne la petite vis tout doucement' + (Math.abs(z) > 0.25 && ob !== 40 ? ', après la grosse vis.' : '.')); return; }
      z = 0; maj(); s.oc.classList.remove('net'); void s.oc.offsetWidth; s.oc.classList.add('net');
      if (ob === 40) { fini = true; val.disabled = true; jeu.reussi(s.oc); return; }
      voulu = ob === 4 ? 10 : 40; val.disabled = true; jeu.son.bon(); jeu.consigne('Net ! Maintenant, passe à l’objectif × ' + voulu + '.');
    });
    return { detruire: function () { ms.forEach(function (m) { m.detruire(); }); s.detruire(); }, etat: function () { return { ob: ob, voulu: voulu, ecart: { grosse: -z / 0.0042, petite: -z / 0.0011 }, z: z }; } };
  }

  /* ───────────── la goutte et ses habitants ───────────── */
  function vivier(hote, t, jeu) {
    hote.className = 'instrument goutte' + (jeu.age === 4 ? ' modele' : ''); var F = M.CHAMPS[t.champ], qui = [t.cible].concat(M.melange(t.autres).slice(0, jeu.age === 4 ? 2 : 4)), trouve = null, faux = {}, marques = [];
    qui = M.melange(qui); var filament = qui.indexOf('spirogyre') >= 0, nageurs = qui.filter(function (x) { return x !== 'spirogyre'; }), a0 = Math.random() * PI2, B = nageurs.map(function (id, i) { var r = nageurs.length === 2 ? 0.42 : 0.5; return { id: id, a: a0 + i * PI2 / nageurs.length, r: r, l: F.qui[id] / F.champ * 2, cap: Math.random() * PI2, x: 0, y: 0 }; });
    if (t.champ === 'moyen' && nageurs.length === 4) B.forEach(function (b) { b.r = 0.54; });
    var s = Champ(hote, function (c, R, tt) {
      if (jeu.calme()) tt = 1; c.save(); c.scale(R, R); V.fondClair(c); V.poussieres(c, 40); c.restore();
      if (filament) { var w = F.qui.spirogyre / F.champ * 2 * R; c.save(); c.rotate(a0); c.translate(0, 0); c.scale(w, w); V.spirogyre(c, -R / w, R / w); c.restore(); }
      B.forEach(function (b, i) { b.x = Math.cos(b.a) * b.r + 0.05 * Math.sin(tt * 0.6 + i * 2); b.y = Math.sin(b.a) * b.r + 0.05 * Math.cos(tt * 0.5 + i); var A = b.id === 'closterie' || b.id === 'diatomee' || b.id === 'hydre' ? b.a + 1.57 : b.cap + 0.25 * Math.sin(tt * 0.45 + i); if (b.id === 'hydre') A = b.a + Math.PI; V.bete(c, b.id, b.x * R, b.y * R, b.l * R, A, tt); });
      marques.forEach(function (id) { var b = B.filter(function (x) { return x.id === id; })[0]; if (b) anneau(c, b.x * R, b.y * R, Math.max(b.l * 0.62 * R, 22 * s.dpr), s.dpr, id === t.cible ? '#ffd23f' : '#ff8a5c'); });
      regle(c, R, F.champ, s.dpr);
    });
    if (filament) { a0 = nageurs.length ? B[0].a + Math.PI / nageurs.length : a0; }   // le filament passe entre les nageurs
    if (jeu.age === 4) hote.appendChild(modele('vue:' + t.cible, M.NOMS[t.cible]));
    s.oc.addEventListener('pointerdown', function (e) {
      if (jeu.verrou() || trouve || e.button > 0) return; var p = s.lieu(e), R = s.R, l = B.map(function (b) { return [Math.max(0, Math.hypot(p[0] - b.x * R, p[1] - b.y * R) - b.l * 0.42 * R), b.id]; });
      if (filament) l.push([Math.max(0, Math.abs(-Math.sin(a0) * p[0] + Math.cos(a0) * p[1]) - F.qui.spirogyre / F.champ * R), 'spirogyre']);
      l.sort(function (a, b) { return a[0] - b[0]; }); if (!l.length || l[0][0] > 34 * s.dpr) { jeu.aide('Ici, il n’y a que de l’eau. Touche un habitant.'); return; }
      var id = l[0][1]; if (id === t.cible) { trouve = id; marques = [id]; s.redessine(); jeu.reussi(s.oc); } else { if (!faux[id]) { faux[id] = 1; } marques = [id]; s.redessine(); jeu.erreur(s.oc, 'Ça, c’est ' + M.NOMS[id] + '. ' + M.HABITANTS4[id] + (jeu.age === 4 ? ' Cherche ' + M.NOMS[t.cible] + '.' : ' Relis bien l’indice.')); }
    });
    s.anime(!jeu.calme());
    return { detruire: s.detruire, etat: function () { var b = s.oc.getBoundingClientRect(), k = {}; B.forEach(function (x) { k[x.id] = [b.left + b.width / 2 * (1 + x.x), b.top + b.height / 2 * (1 + x.y)]; }); if (filament) k.spirogyre = [b.left + b.width / 2 * (1 + 0.8 * Math.cos(a0)), b.top + b.height / 2 * (1 + 0.8 * Math.sin(a0))]; return { ou: k, bon: t.cible }; } };
  }
  function modele(id, nom) { var m = el('modele-carte', image(id) + '<b>' + nom.charAt(0).toUpperCase() + nom.slice(1) + '</b>'); peindreVues(m); return m; }

  /* ───────────── les parties de la cellule ───────────── */
  var PARTIES = { noyau: 'le noyau, la boule violette', chloroplaste: 'un chloroplaste, un grain vert', vacuole: 'la vacuole, la grande poche d’eau bleue', paroi: 'la paroi, le mur vert autour de la cellule', cytoplasme: 'le cytoplasme, une gelée qui remplit la cellule', dehors: 'la cellule voisine' };
  function planche(hote, t, jeu) {
    hote.className = 'instrument seul'; var z = [], marque = null, s = Champ(hote, function (c, R) {
      z = []; c.save(); c.scale(R, R); V.planche(c, 0, z, R); c.restore();
      if (marque === 'paroi') { c.beginPath(); c.roundRect(-0.76 * R, -0.68 * R, 1.52 * R, 1.36 * R, 0.2 * R); c.strokeStyle = '#ffd23f'; c.lineWidth = 0.05 * R; c.stroke(); } else if (marque) z.filter(function (q) { return q.type === marque; }).forEach(function (q) { if (q.type === 'vacuole') { c.beginPath(); c.ellipse(q.x, q.y, 0.52 * R, 0.47 * R, 0, 0, PI2); c.strokeStyle = '#ffd23f'; c.lineWidth = 6 * s.dpr; c.stroke(); } else anneau(c, q.x, q.y, q.r * 1.25, s.dpr); });
    });
    function quoi(p) {
      var R = s.R, i, q, meilleur = null, d; for (i = 0; i < z.length; i++) { q = z[i]; if (q.type === 'noyau' || q.type === 'chloroplaste') { d = Math.hypot(p[0] - q.x, p[1] - q.y) - q.r; if (d < 6 * s.dpr && (!meilleur || d < meilleur[0])) meilleur = [d, q.type]; } }
      if (meilleur) return meilleur[1]; var bx = 0.76 * R - Math.abs(p[0]), by = 0.68 * R - Math.abs(p[1]), b = Math.min(bx, by), tol = Math.max(0.08 * R, 14 * s.dpr); if (b > -tol && b < tol) return 'paroi'; if (b < 0) return 'dehors'; return Math.abs(p[0]) < 0.45 * R && Math.abs(p[1]) < 0.4 * R ? 'vacuole' : 'cytoplasme';
    }
    s.oc.addEventListener('pointerdown', function (e) { if (jeu.verrou() || e.button > 0) return; var k = quoi(s.lieu(e)); if (k === t.cible) { marque = k; s.redessine(); jeu.reussi(s.oc); } else jeu.erreur(s.oc, 'Ici, c’est ' + PARTIES[k] + '. Cherche ' + PARTIES[t.cible] + '.'); });
    return { detruire: s.detruire, etat: function () { var b = s.oc.getBoundingClientRect(), r = b.width / 2, P = { noyau: [0.47, -0.36], chloroplaste: [-0.5, -0.5], vacuole: [0, 0], paroi: [-0.76, 0.02] }, o = {}; Object.keys(P).forEach(function (k) { o[k] = [b.left + r * (1 + P[k][0]), b.top + r * (1 + P[k][1])]; }); return { ou: o, bon: t.cible }; } };
  }

  /* ───────────── préparer la lame ───────────── */
  var OUTILS = { lame: 'La lame de verre', eau: 'La goutte d’eau', eaumare: 'La goutte de mare', peau: 'La peau d’oignon', bout: 'La feuille d’élodée', lamelle: 'La lamelle', platine: 'Le microscope', oignon: 'L’oignon entier' };
  function etalage(prep, n, ordre) {   // l'établi, vu de trois quarts : ce qui est déjà posé
    var P = D.p, N = D.n, L = D.l, mis = ordre.slice(0, n), h = '<svg class="d" viewBox="0 0 320 170" aria-hidden="true"><path d="M52 44H268L316 148H4Z" fill="#2f8797" stroke="#04161c" stroke-width="3" stroke-linejoin="round"/><path d="M4 148H316V164H4Z" fill="#1c5866" stroke="#04161c" stroke-width="3" stroke-linejoin="round"/><path d="M66 52H254" stroke="#58b2c0" stroke-width="3" stroke-linecap="round"/>', eau = prep === 'mare' ? '#a9cf96' : '#8fd8f2';
    function a(id) { return mis.indexOf(id) >= 0; }
    if (a('lame')) h += '<g class="pose">' + P('M40 112L230 72L292 92L102 138Z', '#d9f3fb') + N('M58 113L222 79L238 84L76 119Z', '#fff', ' opacity=".7"') + P('M40 112V119L102 146L292 100V92L102 138Z', '#8fc6d9') + '</g>'; else h += '<path d="M40 112L230 72L292 92L102 138Z" fill="none" stroke="#7fc3cf" stroke-width="3" stroke-dasharray="7 8"/>';
    if (a('eau') || a('eaumare')) h += '<g class="pose"><ellipse cx="166" cy="105" rx="42" ry="15" fill="' + eau + '" stroke="#0d2b36" stroke-width="3"/><ellipse cx="153" cy="100" rx="13" ry="3.500" fill="#fff" opacity=".9"/></g>';
    if (a('peau')) h += '<g class="pose">' + P('M136 104C150 94 182 93 196 101C190 112 158 118 142 112Z', '#fdeec4') + L('M146 105C160 100 176 99 188 102M150 109C162 105 174 104 184 106', 1.600, '#c99a4a') + '</g>';
    if (a('bout')) h += '<g class="pose">' + P('M132 110C146 94 178 92 202 98C188 112 158 120 132 110Z', '#5fb63c') + L('M138 109C158 105 178 101 196 99', 2, '#cdeb93') + '</g>';
    if (a('lamelle')) h += '<g class="pose">' + P('M118 104L186 88L216 100L148 118Z', '#e9fbff', ' fill-opacity=".55"') + L('M130 104L180 92', 3, '#fff') + '</g>';
    return h + '</svg>';
  }
  function lame(hote, t, jeu) {
    hote.className = 'instrument atelier'; var n = 0, s = null, etabli = el('etabli'), plateau = el('outils'), l = M.melange(t.ordre.concat([t.leurre]));
    plateau.innerHTML = l.map(function (o) { return '<button type="button" class="outil" data-v="' + o + '">' + D.svg(o) + '<span>' + OUTILS[o] + '</span></button>'; }).join(''); hote.appendChild(etabli); hote.appendChild(plateau); etabli.innerHTML = etalage(t.prep, 0, t.ordre);
    var ATTEND = { lame: 'Il faut d’abord la lame de verre : tout se pose dessus.', eau: 'Il faut d’abord une goutte d’eau sur la lame : l’échantillon s’y étalera à plat.', eaumare: 'Il faut d’abord poser la goutte de mare sur la lame.', peau: 'Il manque l’échantillon : pose la peau d’oignon dans la goutte.', bout: 'Il manque l’échantillon : pose la feuille d’élodée dans la goutte.', lamelle: 'Il faut d’abord la lamelle : elle aplatit l’échantillon et protège l’objectif.', platine: 'Tout est recouvert : la lame peut aller sous le microscope.' };
    plateau.addEventListener('click', function (e) {
      var b = e.target.closest('.outil'); if (!b || b.disabled || jeu.verrou()) return; var o = b.dataset.v, v = t.ordre[n];
      if (o !== v) { jeu.erreur(b, o === 'oignon' ? 'Un oignon entier est trop épais : la lumière ne passerait pas. ' + (t.prep === 'oignon' ? 'Il faut une peau très mince.' : 'Et ce n’est pas l’échantillon demandé.') : o === 'eau' && t.leurre === 'eau' ? 'Pas besoin d’eau en plus : la goutte de mare en est déjà faite.' : ATTEND[v]); return; }
      n++; b.disabled = true; b.classList.add('mis');
      if (n < t.ordre.length) { jeu.son.pose(); etabli.innerHTML = etalage(t.prep, n, t.ordre); var g = etabli.querySelectorAll('.pose'); if (g.length) g[g.length - 1].classList.add('neuf'); return; }
      etabli.innerHTML = ''; etabli.classList.add('vu'); s = Champ(etabli, function (c, R) { V.lame(c, t.prep, t.prep === 'mare' ? 1500 : 700, R); }); jeu.reussi(etabli);
    });
    return { detruire: function () { if (s) s.detruire(); }, etat: function () { return { prochain: t.ordre[n], leurre: t.leurre }; } };
  }

  /* ───────────── l'échelle des tailles ───────────── */
  var GRAD = ['1 m', '10 cm', '1 cm', '1 mm', '0,1 mm', '0,01 mm', '0,001 mm'];
  function marche(um) { return Math.floor(6 - Math.log(um) / Math.LN10 + 1e-9); }   // 0 : entre 1 m et 10 cm … 5 : entre 0,01 et 0,001 mm
  var ENTIERS = ['10 m', '1 m', '10 cm', '1 cm', '1 mm', 'plus petit'];
  function echelle(hote, t, jeu) {   // t.entiers : une marche de plus en haut, et une seule sous le millimètre
    var G = t.entiers ? ENTIERS : GRAD, haut = t.entiers ? 7 : 6, bas = G.length - 2;
    hote.className = 'instrument regle'; var bon = Math.min(bas, marche(t.taille) + haut - 6), choix = -1, champ = Math.pow(10, haut), cible = champ, img = null, vue = /^vue:/.test(t.id) ? t.id.slice(4) : '';
    if (vue && V.betes.indexOf(vue) < 0) { img = document.createElement('canvas'); img.width = img.height = 400; var k = img.getContext('2d'); k.translate(200, 200); solo(k, vue, 190); }
    else if (!vue) img = objet(t.id, function () { s.redessine(); });
    var s = Champ(hote, function (c, R, tt, dt) {
      var d = Math.log(cible / champ); if (Math.abs(d) < 0.01 || jeu.calme()) champ = cible; else champ *= Math.exp(borne(d, -1, 1) * Math.min(1, dt * 6) + 0); if (champ === cible) s.anime(false);
      c.fillStyle = '#f7fcf5'; c.fillRect(-R, -R, 2 * R, 2 * R); var p = Math.pow(10, Math.floor(Math.log(champ) / Math.LN10 + 1e-6)), g, x, u;   // papier quadrillé : les petits carreaux deviennent grands
      [[p / 10, 1 - Math.log(champ / p) / Math.LN10], [p, 1]].forEach(function (q) { g = q[0] / champ * 2 * R; if (g < 3) return; c.beginPath(); for (x = 0; x < R; x += g) { c.moveTo(x, -R); c.lineTo(x, R); c.moveTo(-x, -R); c.lineTo(-x, R); c.moveTo(-R, x); c.lineTo(R, x); c.moveTo(-R, -x); c.lineTo(R, -x); } c.strokeStyle = 'rgba(47,127,140,' + 0.35 * q[1] + ')'; c.lineWidth = s.dpr; c.stroke(); });
      u = t.taille / champ * 2 * R; if (u < 2.5 * s.dpr) { c.fillStyle = '#0d2b36'; c.beginPath(); c.arc(0, 0, 1.6 * s.dpr, 0, PI2); c.fill(); c.setLineDash([5 * s.dpr, 5 * s.dpr]); c.beginPath(); c.arc(0, 0, 17 * s.dpr, 0, PI2); c.strokeStyle = '#e0603f'; c.lineWidth = 2.5 * s.dpr; c.stroke(); c.setLineDash([]); }
      else if (u < R * 40) for (var n = t.rang || 1, i = 0; i < n; i++) { x = (i - (n - 1) / 2) * u; if (img) { if (img.complete !== false) c.drawImage(img, x - u / 2, -u / 2, u, u); } else V.bete(c, vue, x, 0, u, 0, 0); }   // t.rang : côte à côte, ils font 1 mm
      regle(c, R, champ, s.dpr, t.entiers && champ < 1900 ? 1000 : 0);
    });
    var p = el('panneau'), ech = el('echelle', '<div class="marches" role="group" aria-label="L’échelle, du plus grand au plus petit">' + G.slice(1).map(function (_, i) { return '<button type="button" class="marche" data-v="' + i + '" aria-pressed="false" aria-label="' + (t.entiers && i === bas ? 'Plus petit que ' + G[i] : 'Entre ' + G[i + 1] + ' et ' + G[i]) + '"><b>' + G[i] + '</b><i></i><b>' + G[i + 1] + '</b></button>'; }).join('') + '</div>'), val = el('gros', 'Vérifier', 'button'); val.type = 'button'; val.id = 'verifier'; val.disabled = true;
    p.appendChild(ech); p.appendChild(val); hote.appendChild(p); var B = Array.prototype.slice.call(ech.querySelectorAll('.marche')), id = null;
    function pose(i) { if (i === choix || jeu.verrou() || B[i].disabled) return; choix = i; B.forEach(function (b, k) { b.classList.toggle('mis', k === i); b.setAttribute('aria-pressed', String(k === i)); }); cible = t.entiers && i === bas ? 1250 : Math.pow(10, haut - i); val.disabled = false; jeu.son.clic(); s.anime(true); }
    ech.addEventListener('pointerdown', function (e) { var b = e.target.closest('.marche'); if (id !== null || e.button > 0) return; id = e.pointerId; if (b) pose(+b.dataset.v); try { ech.setPointerCapture(id); } catch (x) { /* rien */ } });
    ech.addEventListener('pointermove', function (e) { if (e.pointerId !== id) return; var u = document.elementFromPoint(e.clientX, e.clientY), b = u && u.closest && u.closest('.marche'); if (b && ech.contains(b)) pose(+b.dataset.v); });
    ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (n) { ech.addEventListener(n, function (e) { if (e.pointerId === id) id = null; }); });
    ech.addEventListener('click', function (e) { var b = e.target.closest('.marche'); if (b && e.detail === 0) pose(+b.dataset.v); });
    val.addEventListener('click', function () {
      if (choix < 0 || jeu.verrou()) return; if (choix === bon) { B[bon].classList.add('bon'); val.disabled = true; jeu.reussi(B[bon]); return; }
      var b = B[choix], trop = choix < bon; b.classList.remove('mis'); b.classList.add('non'); b.disabled = true; choix = -1; val.disabled = true; jeu.erreur(b, (trop ? 'Regarde la vue : il y paraît tout petit. Descends l’échelle. ' : 'Regarde la vue : il déborde. Remonte l’échelle. ') + t.fait);
    });
    return { detruire: s.detruire, etat: function () { return { bon: bon }; } };
  }
  function solo(k, vue, r) {   // un seul objet, sans fond, pour l'échelle
    var N = document.createElement('canvas'); N.width = N.height = 400; var c = N.getContext('2d'); c.translate(200, 200);
    if (vue === 'yaourt') { k.lineCap = 'round'; k.beginPath(); k.moveTo(-r * 0.72, 0); k.lineTo(r * 0.72, 0); k.strokeStyle = '#4a3d8f'; k.lineWidth = r * 0.56; k.stroke(); k.strokeStyle = '#8d7bd0'; k.lineWidth = r * 0.44; k.stroke(); k.beginPath(); k.moveTo(-r * 0.6, -r * 0.09); k.lineTo(r * 0.4, -r * 0.09); k.strokeStyle = 'rgba(255,255,255,.5)'; k.lineWidth = r * 0.1; k.stroke(); return; }
    // on découpe l'objet dans sa vue de près : [centre x, centre y, rayon, forme]
    var Z = { sel: [-0.02, 0, 0.37], pollen: [-0.05, 0.02, 0.62], levure: [-0.08, 0.1, 0.31], cellules: null }[vue];
    if (vue === 'cellules') { k.save(); k.scale(r / 0.78, r / 0.78); k.beginPath(); k.roundRect(-0.76, -0.68, 1.52, 1.36, 0.2); k.clip(); V.planche(k); k.restore(); return; }
    var G = r / Z[2]; k.save(); k.beginPath(); if (vue === 'sel') { for (var i = 0; i < 6; i++) k.lineTo(Math.sin(i * PI2 / 6 + 0.05) * r, -Math.cos(i * PI2 / 6 + 0.05) * r); } else if (vue === 'levure') k.ellipse(0, 0, r, r * 0.8, -0.3, 0, PI2); else { for (i = 0; i < 36; i++) { var q = i % 2 ? r * 0.8 : r, w = i * PI2 / 36; k.lineTo(Math.cos(w) * q, Math.sin(w) * q); } } k.closePath(); k.clip(); k.translate(-Z[0] * G, -Z[1] * G); V.peindre(k, vue, G, 0); k.restore();
  }

  /* ───────────── la loupe promenée dans le jardin ───────────── */
  function loupe(hote, t, jeu) {
    hote.className = 'instrument jardin'; var Z = 3.4, betes = [t.cible].concat(M.melange(t.autres).slice(0, 3)), places = M.melange(D.PLACES), pose = betes.map(function (id, i) { return { id: id, x: places[i][0], y: places[i][1], l: places[i][2] }; });
    var dessin = '<svg class="d" viewBox="0 0 1000 620" preserveAspectRatio="none" aria-hidden="true">' + D.jardin() + pose.map(function (b) { return '<g transform="translate(' + (b.x - b.l / 2) + ' ' + (b.y - b.l / 2) + ') scale(' + b.l / 100 + ')">' + D.brut(b.id) + '</g>'; }).join('') + '</svg>';
    var zone = el('zone'), cadre = el('cadre', dessin), len = el('lentille', '<div class="verre"><div class="gros-jardin">' + dessin + '</div></div><i class="manche"></i>'), W = 0, H = 0, r = 0, pos = [500, 120], id = null, minut = 0, fini = false, dit = '';
    cadre.appendChild(len); zone.appendChild(cadre); hote.appendChild(zone); hote.appendChild(modele(t.cible, M.NOMS[t.cible])); var gj = len.querySelector('.gros-jardin'), verre = len.querySelector('.verre');
    function place() { var x = pos[0] / 1000 * W, y = pos[1] / 620 * H; len.style.transform = 'translate3d(' + (x - r) + 'px,' + (y - r) + 'px,0)'; gj.style.transform = 'translate3d(' + (r - 5 - x * Z) + 'px,' + (r - 5 - y * Z) + 'px,0)'; }
    function mesurer() { var w = zone.clientWidth, h = zone.clientHeight, k = Math.min(w / 1000, h / 620); if (k < 0.05 || Math.abs(k * 1000 - W) < 1) return; W = k * 1000; H = k * 620; r = borne(Math.min(W, H) * 0.24, 46, 118); cadre.style.width = W + 'px'; cadre.style.height = H + 'px'; len.style.width = len.style.height = 2 * r + 'px'; gj.style.width = W * Z + 'px'; gj.style.height = H * Z + 'px'; place(); }
    var ro = window.ResizeObserver ? new ResizeObserver(mesurer) : null; if (ro) ro.observe(zone); else window.addEventListener('resize', mesurer); mesurer();
    function va(e) {
      if (fini || jeu.verrou()) return; var b = cadre.getBoundingClientRect(), y = e.clientY - b.top, dec = e.pointerType === 'touch' && id !== null && bouge ? Math.min(r * 0.75, Math.max(0, (H - y) * 0.6)) : 0;   // au doigt, la loupe se tient un peu au-dessus
      pos = [borne((e.clientX - b.left) / W * 1000, 0, 1000), borne((y - dec) / H * 620, 0, 620)]; place(); clearTimeout(minut); minut = setTimeout(regarde, 380);
    }
    function regarde() {   // la loupe s'est arrêtée : qu'y a-t-il au milieu ?
      if (fini || jeu.verrou()) return; var l = pose.map(function (b) { return [Math.hypot((b.x - pos[0]) * W / 1000, (b.y - pos[1]) * H / 620) * Z, b]; }).sort(function (a, b) { return a[0] - b[0]; })[0]; if (l[0] > r * 0.95) return;
      if (l[1].id === t.cible) { fini = true; pos = [l[1].x, l[1].y]; len.classList.add('trouve'); place(); jeu.reussi(len); } else if (dit !== l[1].id) { dit = l[1].id; jeu.aide('Ça, c’est ' + M.NOMS[l[1].id] + '. Cherche ' + M.NOMS[t.cible] + '.'); }
    }
    var x0 = 0, y0 = 0, bouge = false;
    zone.addEventListener('pointerdown', function (e) { if (e.button > 0) return; id = e.pointerId; x0 = e.clientX; y0 = e.clientY; bouge = false; try { zone.setPointerCapture(id); } catch (x) { /* rien */ } va(e); });
    zone.addEventListener('pointermove', function (e) { if (id !== null ? e.pointerId !== id : e.pointerType !== 'mouse') return; if (Math.hypot(e.clientX - x0, e.clientY - y0) > 14) bouge = true; va(e); });
    ['pointerup', 'pointercancel'].forEach(function (n) { zone.addEventListener(n, function (e) { if (e.pointerId === id) id = null; }); });
    return { detruire: function () { clearTimeout(minut); if (ro) ro.disconnect(); else window.removeEventListener('resize', mesurer); }, etat: function () { var b = cadre.getBoundingClientRect(), o = {}; pose.forEach(function (x) { o[x.id] = [b.left + x.x / 1000 * W, b.top + x.y / 620 * H]; }); return { ou: o, bon: t.cible }; } };
  }

  /* ───────────── images des cartes ───────────── */
  function image(id, cl) { return /^vue:/.test(id) ? '<canvas class="d vue ' + (cl || '') + '" data-vue="' + id.slice(4) + '" width="10" height="10" aria-hidden="true"></canvas>' : D.svg(id, cl); }
  function peindreVues(r) { Array.prototype.forEach.call(r.querySelectorAll('canvas[data-vue]'), function (k) { if (k.dataset.fait) return; k.dataset.fait = 1; var n = k.classList.contains('range') ? 96 : 300; k.width = k.height = n; var c = k.getContext('2d'); c.beginPath(); c.arc(n / 2, n / 2, n / 2, 0, PI2); c.clip(); c.translate(n / 2, n / 2); V.peindre(c, k.dataset.vue, n / 2, 1); }); }
  function existe(id) { return /^vue:/.test(id) ? V.existe(id.slice(4)) : D.existe(id); }

  /* ───────────── l'accueil : la plongée qui se joue toute seule, puis s'arrête ───────────── */
  function accueil(hote, calme) {
    var E = [['feuille', 300000, 62], ['mare', 1200000, 170]], n = calme() ? 0 : -1, k = calme() ? 0.93 : 0, duree = 13, attend = 0;
    if (n < 0) n = 0;
    var s = Champ(hote, function (c, R, t, dt) {
      if (s.actif) { if (k < 1) k = Math.min(1, k + dt / duree); else { attend += dt; if (attend > 2.2) { attend = 0; if (n < E.length - 1) { n++; k = 0; } else s.anime(false); } } }
      var u = k * k * (3 - 2 * k), e = E[n]; V.monde(c, e[0], e[1] * Math.pow(e[2] / e[1], u), R, t);
      if (attend > 1.7 && n < E.length - 1 || k < 0.03 && n) { c.globalAlpha = attend > 1.7 ? Math.min(1, (attend - 1.7) * 2) : Math.max(0, 1 - k / 0.03); c.fillStyle = '#0a2f3a'; c.fillRect(-R, -R, 2 * R, 2 * R); c.globalAlpha = 1; }
      regle(c, R, e[1] * Math.pow(e[2] / e[1], u), s.dpr);
    });
    s.oc.addEventListener('click', function () { if (calme()) { k = k > 0.9 ? 0 : Math.min(1, k + 0.19); if (!k) n = (n + 1) % 2; s.redessine(); return; } n = (n + 1) % 2; k = 0; attend = 0; s.anime(true); });
    if (!calme()) s.anime(true); return s;
  }

  racine.Scenes = { plongee: plongee, suivre: suivre, nettete: nettete, microscope: microscope, vivier: vivier, planche: planche, lame: lame, echelle: echelle, loupe: loupe, accueil: accueil, image: image, peindreVues: peindreVues, existe: existe, repos: mettreAuRepos };
})(window);
