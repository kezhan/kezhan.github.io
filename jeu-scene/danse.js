/* La salle de danse. Chaque danse : écouter (la roue des temps, et compter), frapper (taper au bon moment), danser (quatre pas à faire avec son corps, puis toute la danse). Puis « Quelle danse ? » et « Ma danse ».
 * Les pas et les rythmes sont dans danses.js, le lion dans lion.js, les lieux dans decors.js, la musique dans son.js. */
(function () {
  'use strict';
  var K = window.Plateau, D = window.Danses, C = window.Corps, S = K.S, V = K.V, A = K.A, T = K.T, PI = Math.PI;
  var LIEU = { valse: 'bal', samba: 'bahia', flamenco: 'andalou', sabar: 'fete', lion: 'nouvelan', kathak: 'cour' }, CADRE = { valse: [1.7, 2.05], samba: [2.5, 2.1], flamenco: [1.35, 2.05], sabar: [2.35, 2.25], lion: [2.9, 2.35], kathak: [1.5, 2.05] };
  function cam(d, o) { o = o || {}; var q = CADRE[d.id]; return K.cam({ l: q[0], h: q[1], z: 5.4, y: 1.15, cx: o.cx, sol: 0.9, tour: o.tour, W: o.W }); }
  function dessine(g, d, k, t, o) { o = o || {}; var c = o.cam || cam(d, o); if (!o.nu) K.decor(g, LIEU[d.id], o.fond || cam(d, { cx: o.cx, W: o.W })); if (K.calme()) t = Math.floor(t / 2 + 0.001) * 2; var r = d.pas[k].f(t); if (r.lion) { g.save(); if (o.tour) { g.translate(c.L, 0); g.scale(-1, 1); } window.Lion(g, c, r.lion); g.restore(); } else C.groupe(g, c, r); }
  function tour(d) { return d.par * Math.max(1, Math.round(12 / d.par)); }

  /* ---------- la roue des temps ---------- */
  function roue(g, d, X, Y, r, t, o) {
    o = o || {}; var i, n = d.par, u = ((t % n) + n) % n, ph = u - Math.floor(u); g.save(); g.fillStyle = 'rgba(24,17,36,.84)'; g.beginPath(); g.arc(X, Y, r * 1.2, 0, 7); g.fill(); g.strokeStyle = 'rgba(255,255,255,.28)'; g.lineWidth = 2; g.beginPath(); g.arc(X, Y, r, 0, 7); g.stroke();
    for (i = 0; i < n; i++) { var a = -PI / 2 + i / n * 2 * PI, x = X + Math.cos(a) * r, y = Y + Math.sin(a) * r, fort = o.montre && d.taper.indexOf(i) >= 0, vide = o.montre && d.vide && d.vide.indexOf(i) >= 0, la = o.vif && Math.floor(u) === i, k = la ? 1 - ph : 0, R0 = Math.min(r * 0.2, (fort ? 0.62 : 0.3) * r * PI / n + (fort ? 5 : 2)); if (o.pulse && la && d.taper.indexOf(i) >= 0) R0 *= 1 + 0.5 * k; g.beginPath(); g.arc(x, y, R0 * (1 + 0.35 * k), 0, 7); if (vide) { g.strokeStyle = '#fbf3e4'; g.lineWidth = 2.5; g.stroke(); } else { g.fillStyle = fort ? (la ? '#fff3cf' : '#f0b94e') : la ? '#ffffff' : 'rgba(255,255,255,.55)'; g.fill(); } if (o.marques && o.marques[i] > 0) { g.strokeStyle = 'rgba(140,240,170,' + Math.min(1, o.marques[i]) + ')'; g.lineWidth = 4; g.beginPath(); g.arc(x, y, R0 + 5, 0, 7); g.stroke(); } }
    if (o.vif) { var b = -PI / 2 + u / n * 2 * PI; g.strokeStyle = '#8fd0ff'; g.lineWidth = 4; g.lineCap = 'round'; g.beginPath(); g.moveTo(X + Math.cos(b) * r * 0.38, Y + Math.sin(b) * r * 0.38); g.lineTo(X + Math.cos(b) * r * 0.78, Y + Math.sin(b) * r * 0.78); g.stroke(); }
    var m = o.montre && o.vif ? d.mots[Math.floor(u)] : ''; if (m) { g.fillStyle = '#fbf3e4'; g.font = '800 ' + Math.max(15, Math.round(r * (m.length > 5 ? 0.21 : 0.3))) + 'px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(m, X, Y + 2); } g.restore();
  }
  // la roue à droite, la danse à gauche ; sur une toile plus haute que large, la roue en haut
  // la roue au-dessus des danseurs, ou à côté : là où ils sont les plus grands
  function place(d) { var q = CADRE[d.id], r = Math.min(V.W * 0.3, V.h * 0.155), r2 = Math.min(V.W * 0.21, V.h * 0.36), w = V.W - r2 * 2.4 - 14, haut = Math.min(V.W / q[0], (V.h * 0.92 - r * 2.4 - 14) / (q[1] * 0.95)), cote = Math.min(w / q[0], V.h / q[1]); return haut > cote ? { X: V.W / 2, Y: r * 1.2 + 10, r: r, e: haut, cx: 0.5, sol: 0.92 } : { X: V.W - r2 * 1.2 - 10, Y: V.h / 2, r: r2, e: cote, cx: (w / 2 + 6) / V.W, sol: 0.9 }; }
  function avecRoue(d, k, o) { return function (g) { var p = place(d), t = S.vif() ? S.temps() : o.fige || 0, c = K.cam({ l: V.W / p.e, h: V.h / p.e, z: 5.4, y: 1.15, sol: p.sol, cx: p.cx }); dessine(g, d, typeof k === 'function' ? k(t) : k, t, { cam: c, fond: c }); o.vif = S.vif(); roue(g, d, p.X, p.Y, p.r, t, o); }; }
  function tempo(d, f) { var lent = false, b = K.bouton('Plus lent', '', function () { lent = !lent; b.setAttribute('aria-pressed', lent); b.textContent = K.insec(lent ? 'Vitesse normale' : 'Plus lent'); f(lent ? d.lent : 1); }, 'lent'); b.setAttribute('aria-pressed', false); return b; }
  function musique(d, v) { S.auDepart = function () { K.aller(K.acte()); }; S.boucle(d, { vite: v || 1 }); }

  D.L.forEach(function (d) {
    var t = T[d.id], E = A[d.id] = { actes: [['ecouter', 'Écouter'], ['frapper', 'Frapper'], ['danser', 'Danser']] };
    E.vignette = function (g) { dessine(g, d, { valse: 2, samba: 2, flamenco: 0, sabar: 2, lion: 1, kathak: 2 }[d.id], { valse: 0.2, samba: 5, flamenco: 3, sabar: 4.2, lion: 0.5, kathak: 5.3 }[d.id]); };
    E.ecouter = function () {
      var o = { fige: 0, montre: false, pulse: true }, joue = false; V.peint = avecRoue(d, function (t) { return Math.floor(t / tour(d)) % 4; }, o); V.anime = function () { return S.vif(); }; K.dit(K.court() ? 'Écoute ' + bas(d) + '. Ton corps a envie de bouger ?' : 'Écoute ' + bas(d) + ' et suis l’aiguille : le rythme tourne en rond, et il revient toujours.');
      function go() { S.taire(); S.preparer(d); musique(d); if (!joue) { joue = true; K.etape = 'question'; K.dit(t.question[0], true); question(); } }
      function question() { var l = t.question[1].map(function (n) { var b = K.bouton(String(n), '', function () { if (n === t.question[2]) { o.montre = true; K.fini(t.question[3], [tempo(d, function (v) { musique(d, v); })]); } else { S.bruit('non', 0.3); o.montre = true; K.dit('Écoute encore : les gros points s’allument quand ça tape.', true); } }); b.dataset.n = n; return b; }); K.outils(l.concat(tempo(d, function (v) { musique(d, v); })), 'trois'); document.getElementById('lent').classList.add('large'); }
      K.etape = 'avant'; K.outils([K.bouton('Écouter', 'un large', go, 'go')]); K.viser('go'); V.ok = function () { if (!joue) go(); };
    };
    E.frapper = function () {
      var min = 9, i; for (i = 0; i < d.taper.length; i++) { var e = (d.taper[(i + 1) % d.taper.length] - d.taper[i] + d.par) % d.par || d.par; min = Math.min(min, e); }
      var o = { montre: true, marques: {} }, v = 1, bons = 0, ronde = {}, cycle = 0, trop = 0, rates = 0, fini = false, B; K.E = { bons: function () { return bons; }, taper: d.taper, par: d.par };
      V.peint = avecRoue(d, 0, o); V.anime = function () { return S.vif(); }; var P0 = V.peint; V.peint = function (g) { var k; for (k in o.marques) o.marques[k] = Math.max(0, o.marques[k] - 0.03); if (S.vif()) compte(); P0(g); };
      K.dit(K.court() ? 'Frappe quand l’aiguille touche un gros point !' : 'Frappe chaque fois que l’aiguille passe sur un gros point : sur le bouton, dans tes mains, ou avec la barre d’espace.'); K.etape = 'avant';
      function tol() { return Math.min(0.17, 0.46 * min * S.pas()) / S.pas(); }
      // un tour se termine un peu après son dernier coup
      function compte() { var c = Math.floor((S.temps() - tol()) / d.par); if (c > cycle && !fini) { var n = Object.keys(ronde).length, assez = d.taper.length - (d.taper.length > 2 ? 1 : 0), dernier = cycle; cycle = c; ronde = {}; if (n >= assez && trop <= 2) { bons++; K.E.tour = bons; point(); if (bons >= 3) return reussi(); } else if (dernier > 0) { rates++; if (rates === 4) K.dit('Va doucement : appuie sur « Plus lent », ou compte tout haut.', true); } trop = 0; } }
      function point() { var q = document.querySelector('#outils .pas'); if (q) q.replaceWith(K.compteur(bons, 3, 'Tours réussis')); }
      function reussi() { fini = true; K.fini(d.taper.length > 1 ? ['Trois tours sans te perdre : tu tiens le rythme !', 'Trois tours sans te perdre ! Essaie maintenant sans regarder la roue, les yeux fermés.'] : ['Oui ! Tu tombes juste sur UN.', 'Oui ! Tu tombes juste sur UN. Essaie maintenant avec les pieds : le reste du corps suivra.'], [frappe(), tempo(d, change)]); }
      function coup() { if (!S.vif()) return; B.classList.add('coup'); K.plusTard(function () { B.classList.remove('coup'); }, 90); S.bruit('mains', 0.35); var t = S.temps(), m = null; d.taper.forEach(function (q) { var c = Math.round((t - q) / d.par), e = Math.abs(t - q - c * d.par); if (c >= 0 && e <= tol() && (!m || e < m.e)) m = { e: e, q: q, c: c }; }); if (m) { o.marques[m.q] = 1.4; if (m.c === cycle || m.c === cycle + 1) ronde[m.q] = 1; } else trop++; K.E.dernier = m ? m.q : -1; }
      function change(x) { v = x; bons = fini ? bons : 0; cycle = 0; ronde = {}; trop = 0; musique(d, v); if (!fini) point(); }
      function frappe() { B = K.bouton('Frappe !', 'frappe', null, 'frappe'); B.addEventListener('pointerdown', function (ev) { if (ev.button > 0) return; ev.preventDefault(); coup(); }); return B; }
      function go() { S.taire(); S.preparer(d); K.etape = 'frappe'; K.outils([frappe(), K.compteur(0, 3, 'Tours réussis'), tempo(d, change)]); B.focus({ preventScroll: true }); musique(d, v); }
      V.bas = function () { if (K.etape === 'avant') go(); else if (B) coup(); }; V.touche = function (ev) { if (ev.key !== ' ' && ev.key !== 'Enter') return false; var a = document.activeElement; if (!S.vif() || (a && a.tagName === 'BUTTON' && a !== B)) return false; if (!ev.repeat) coup(); return true; };
      K.outils([K.bouton('C’est parti', 'un large', go, 'go')]); K.viser('go');
    };
    E.danser = function () {
      var n = -1, vus = {}, dos = false, t0 = 0, tout = false, debut = 0; K.E = { pas: function () { return n; } };
      V.anime = function () { return S.vif(); }; V.peint = function (g) { var x = S.vif() ? S.temps() : 0, k = Math.max(0, n); if (tout) { var i = Math.floor(x / tour(d)); if (i > 3 && !debut) { debut = 1; K.fini(['Tu connais les quatre pas ! Danse-les avec quelqu’un.', 'Tu connais les quatre pas. Danse-les maintenant avec quelqu’un, sans regarder l’écran.'], [K.bouton('Encore', '', E.danser, 'encore')]); } k = i % 4; } dessine(g, d, k, x, { tour: dos ? PI : 0 }); if (tout) K.etiquette(g, t.pas[k][0], V.W / 2, 22, '#ffe2a0', 17); }; void t0;
      function pas(i) { n = i; tout = false; K.etape = 'pas'; if (!S.vif()) { S.preparer(d); } musique(d, d.par < 8 ? d.lent : (1 + d.lent) / 2); K.dit(t.pas[i][1]); outils(); K.viser('fait'); }
      function outils() { var l = t.pas.map(function (p, i) { var b = K.bouton(String(i + 1), vus[i] ? 'fait' : '', function () { pas(i); }); b.setAttribute('aria-label', 'Pas ' + (i + 1) + ' : ' + p[0]); b.setAttribute('aria-pressed', i === n); b.dataset.pas = i; return b; }), entier = [0, 1, 2, 3].every(function (i) { return vus[i]; }); l.push(entier ? K.bouton('Toute la danse', 'un large', tous, 'tous') : K.bouton('Je l’ai fait !', 'un large', function () { vus[n] = 1; S.bruit('pose', 0.3); var s = [0, 1, 2, 3].filter(function (i) { return !vus[i]; })[0]; if (s === undefined) { K.dit('Et maintenant, les quatre pas à la suite !'); outils(); K.viser('tous'); } else pas(s); }, 'fait')); var b = K.bouton(dos ? 'De face' : 'De dos', 'large', function () { dos = !dos; b.textContent = dos ? 'De face' : 'De dos'; }, 'dos'); if (d.id !== 'lion') l.push(b); K.outils(l, 'quatre petits'); }
      function tous() { tout = true; debut = 0; K.etape = 'tout'; S.taire(); K.dit('Lève-toi : on les danse tous les quatre !'); K.outils([]); musique(d); }
      K.dit(K.court() ? 'Lève-toi ! On apprend quatre pas.' : 'Fais-toi de la place, et lève-toi : quatre pas à apprendre avec ton corps, pas avec tes yeux.'); K.etape = 'avant'; K.outils([K.bouton('Je suis debout', 'un large', function () { pas(0); }, 'go')]); K.viser('go');
    };
  });
  function bas(d) { return { valse: 'la valse', samba: 'le samba de roda', flamenco: 'le flamenco', sabar: 'le sabar', lion: 'la danse du lion', kathak: 'le kathak' }[d.id]; }

  /* ---------- reconnaître à l'oreille ---------- */
  function rideau(g, cote) { K.decor(g, 'theatre', K.cam({ l: 3, h: 2.2, z: 5 })); void cote; }
  A.devine = { actes: [['faire', 'Écouter']], vignette: function (g, w, h) { rideau(g); ombre(g, D.un('flamenco'), 3); K.etiquette(g, '?', w * 0.82, h * 0.3, '#f0b94e', 40); } };
  // une ombre sur le rideau : la même danse, toute noire
  function ombre(g, d, t) { var c = document.createElement('canvas'), q = V.d; c.width = V.W * q; c.height = V.h * q; var z = c.getContext('2d'); z.scale(q, q); dessine(z, d, 0, t, { nu: true, cam: cam(d) }); z.globalCompositeOperation = 'source-in'; z.fillStyle = '#120a24'; z.fillRect(0, 0, V.W, V.h); var p = g.createRadialGradient(V.W / 2, V.h * 0.5, 0, V.W / 2, V.h * 0.5, Math.min(V.W, V.h) * 0.62); p.addColorStop(0, 'rgba(255,226,160,.9)'); p.addColorStop(0.75, 'rgba(255,214,140,.7)'); p.addColorStop(1, 'rgba(255,214,140,0)'); g.fillStyle = p; g.fillRect(0, 0, V.W, V.h); g.globalAlpha = 0.86; g.drawImage(c, 0, 0, V.W, V.h); g.globalAlpha = 1; }
  A.devine.faire = function () {
    var t = T.devine, l = K.melange(D.L).slice(0, 5), i = 0, vu = false, fini = false; K.E = { bon: function () { return l[i] && l[i].id; } };
    V.anime = function () { return S.vif(); }; V.peint = function (g) { if (fini) { dessine(g, l[Math.min(i, l.length - 1)], 0, S.temps()); return; } rideau(g); if (vu && l[i]) ombre(g, l[i], S.temps()); if (S.vif()) { var d = l[i]; roue(g, d, Math.min(V.h * 0.15, 52) + 8, V.h - Math.min(V.h * 0.15, 52) - 8, Math.min(V.h * 0.12, 42), S.temps(), { montre: true, vif: true }); } };
    function joue() { fini = false; vu = S.muet; S.preparer(l[i]); musique(l[i]); K.etape = 'question'; var bon = l[i], o = K.melange([bon].concat(K.melange(D.L.filter(function (x) { return x !== bon; })).slice(0, 2))); K.dit(vu ? t.indice : t.avant, true); K.outils(o.map(function (d) { var b = K.bouton(window.ToileScene.un(d.id).nom, 'large', function () { juge(d, b); }); b.dataset.danse = d.id; return b; }).concat(K.compteur(i, l.length, 'Danses trouvées')), 'un1'); }
    function juge(d, b) { if (d !== l[i]) { S.bruit('non', 0.3); b.disabled = true; vu = true; K.dit(t.indice, true); return; } fini = true; K.etape = 'trouve'; S.bruit('oui', 0.3); K.dit(t.oreille[d.id], true); if (i === l.length - 1) { K.fini(t.fin); return; } K.outils([K.bouton('Une autre danse', 'un large', function () { i++; joue(); }, 'suite'), K.compteur(i + 1, l.length, 'Danses trouvées')]); K.viser('suite'); }
    K.dit(t.avant); K.etape = 'avant'; K.outils([K.bouton('Écouter', 'un large', joue, 'go')]); K.viser('go');
  };

  /* ---------- composer ---------- */
  A.compose = { actes: [['faire', 'Composer']], vignette: function (g, w, h) { var i, l = ['valse', 'sabar', 'flamenco', 'lion']; for (i = 0; i < 4; i++) { g.save(); g.beginPath(); g.rect((i % 2) * w / 2 + 2, (i / 2 | 0) * h / 2 + 2, w / 2 - 4, h / 2 - 4); g.clip(); g.translate((i % 2) * w / 2, (i / 2 | 0) * h / 2); V.W = w / 2; V.h = h / 2; A[l[i]].vignette(g); g.restore(); } V.W = w; V.h = h; } };
  A.compose.faire = function () {
    var t = T.compose, m = K.carnet.danse, d = m ? D.un(m.id) : null, cases = m ? m.pas.slice() : [-1, -1, -1, -1], ou = 0, joue = false, voir = 0; K.E = { cases: function () { return cases; } };
    V.anime = function () { return S.vif(); }; V.peint = function (g) { if (!d) { K.decor(g, 'theatre', K.cam({ l: 3, h: 2.2, z: 5 })); return; } var x = S.vif() ? S.temps() : 0, k = voir; if (joue) { var i = Math.floor(x / tour(d)); if (i > 3) { bout(); i = 3; } k = cases[Math.min(3, i)]; dessine(g, d, k, x); bande(g, i); } else dessine(g, d, k, x); };
    function bande(g, i) { for (var k = 0; k < 4; k++) { g.fillStyle = k === i ? '#f0b94e' : k < i ? 'rgba(240,185,78,.55)' : 'rgba(255,255,255,.4)'; g.beginPath(); g.arc(V.W / 2 + (k - 1.5) * 26, 20, k === i ? 9 : 6, 0, 7); g.fill(); } }
    function choisir() { d = null; S.stop(); K.etape = 'danse'; K.dit(t.avant); K.outils(D.L.map(function (q) { var b = K.bouton(window.ToileScene.un(q.id).nom, '', function () { d = q; cases = [-1, -1, -1, -1]; ou = 0; voir = 0; musique(d); S.preparer(d); ranger(); }); b.dataset.danse = q.id; return b; }), 'deux'); V.sale = true; }
    function nom(k) { return T[d.id].pas[k][0]; }
    function ranger() { joue = false; K.etape = 'range'; if (!S.vif()) musique(d); K.dit('Touche les pas dans l’ordre que tu veux.', true); outils(); }
    function outils() { var plein = cases.every(function (c) { return c >= 0; }), l = cases.map(function (c, i) { var b = K.bouton(c < 0 ? '…' : nom(c), 'case', function () { ou = i; if (c >= 0) voir = c; outils(); }); b.setAttribute('aria-label', 'Case ' + (i + 1) + (c < 0 ? ', vide' : ' : ' + nom(c))); b.setAttribute('aria-pressed', i === ou && !plein); b.dataset.case = i; return b; }); [0, 1, 2, 3].forEach(function (k) { var b = K.bouton(nom(k), 'pose', function () { cases[ou] = k; voir = k; S.bruit('pose', 0.25); var v = [1, 2, 3, 4].map(function (e) { return (ou + e) % 4; }).filter(function (i) { return cases[i] < 0; })[0]; ou = v === undefined ? (ou + 1) % 4 : v; outils(); }); b.dataset.pas = k; l.push(b); }); if (plein) l.push(K.bouton('Lever le rideau', 'un large', lever, 'lever')); else l.push(K.bouton('Une autre danse', 'large', choisir, 'change')); K.outils(l, 'quatre serre'); if (plein) K.viser('lever'); }
    function lever() { joue = true; K.etape = 'joue'; K.dit('Mesdames et messieurs… ta danse !'); K.outils([]); musique(d); }
    function forme() { var v = {}, n = 0; var s = cases.map(function (c) { if (v[c] === undefined) v[c] = 'abcd'[n++]; return v[c]; }).join(''); return t.formes[s] || t.formes.autre; }
    function bout() { if (!joue) return; joue = false; voir = cases[0]; K.carnet.danse = { id: d.id, pas: cases.slice() }; K.garde(); K.fini(forme() + ' ' + K.long(t.fin), [K.bouton('Revoir', '', lever, 'revoir'), K.bouton('Changer l’ordre', '', ranger, 'ranger'), K.bouton('Une autre danse', '', choisir, 'change')]); musique(d); }
    if (d) { voir = cases[0]; K.dit('Voici la danse que tu avais faite. Tu la changes, ou tu la lances ?'); K.etape = 'range'; outils(); } else choisir();
  };
})();
