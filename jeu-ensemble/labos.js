/* « Comprendre en jouant » : sept petits essais où l'oreille trouve avant les mots. Enlever une partie, changer la basse, lancer un canon, répondre à une question, s'accorder sur le même la, fermer un cercle au gong, se passer de chef.
 * Les sons partent à l'heure d'AudioContext, un dixième de seconde d'avance ; le gong passe par moteur.js : le cercle attend l'enfant. */
(function () {
  'use strict';
  var K = window.JeuEnsemble, E = window.Ensemble, S = window.Son, D = window.Dessins, TX = window.TextesEnsemble, el = K.el, C = K.COUL, dit = K.dit;
  /* ---------- les images des cartes ---------- */
  var NOTE = function (x, y, c) { return '<g fill="' + c + '"><ellipse cx="' + x + '" cy="' + y + '" rx="7.500" ry="5.600" transform="rotate(-18 ' + x + ' ' + y + ')"/><path d="M' + (x + 5) + ' ' + (y - 2) + 'v-24h3v24z"/></g>'; };
  var rond = ''; for (var a = 1; a <= 16; a++) { var r = a / 16 * Math.PI * 2; rond += '<circle cx="' + (60 + 30 * Math.sin(r)).toFixed(1) + '" cy="' + (39 - 30 * Math.cos(r)).toFixed(1) + '" r="' + (a === 16 ? 6.5 : a % 4 ? 2.2 : 3.8) + '" fill="' + (a === 16 ? '#e0a21b' : '#7a3b4d') + '"/>'; }
  var IM = {
    enleve: NOTE(22, 48, C[0]) + '<g fill="none" stroke="#a78c97" stroke-width="2.500" stroke-dasharray="4 4"><ellipse cx="50" cy="42" rx="8" ry="6"/><path d="M57 40V16"/></g>' + NOTE(76, 52, C[2]) + NOTE(98, 44, C[3]),
    basse: NOTE(30, 26, C[0]) + NOTE(56, 24, C[0]) + NOTE(82, 26, C[0]).replace(/v-24/, 'v-20') + '<path d="M12 62q12-16 24 0t24 0 24 0 24 0" fill="none" stroke="' + C[1] + '" stroke-width="7" stroke-linecap="round"/>',
    canon: [0, 1, 2, 3].map(function (i) { return '<rect x="' + (10 + i * 15) + '" y="' + (10 + i * 15) + '" width="54" height="10" rx="5" fill="' + C[i] + '"/>'; }).join(''),
    reponse: '<path d="M10 12h48a7 7 0 0 1 7 7v14a7 7 0 0 1-7 7H28L16 50V40h-6a4 4 0 0 1-4-4V16a4 4 0 0 1 4-4z" fill="' + C[0] + '"/><path d="M64 30h42a7 7 0 0 1 7 7v14a7 7 0 0 1-7 7h-2v11L92 58H64a7 7 0 0 1-7-7V37a7 7 0 0 1 7-7z" fill="' + C[1] + '" stroke="#fffaf0" stroke-width="3"/><g transform="translate(2 2)">' + NOTE(30, 32, '#fff').replace('v-24', 'v-14') + '</g>' + NOTE(84, 51, '#fff').replace('v-24', 'v-14'),
    la: '<g fill="none" stroke-width="5" stroke-linecap="round"><path d="M8 26q8-22 16 0t16 0 16 0 16 0 16 0 16 0" stroke="' + C[2] + '"/><path d="M8 54q8-22 16 0t16 0 16 0 16 0 16 0 16 0" stroke="' + C[1] + '"/></g>',
    gong: rond, depart: '<g stroke-linecap="round" stroke-width="7" fill="none"><path d="M20 66V40M44 66V26M76 66V34M100 66V18" stroke="#c9b2bb"/></g>' + [[20, 40], [44, 26], [76, 34], [100, 18]].map(function (p, i) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="9" fill="' + C[i] + '"/>'; }).join('')
  };
  function image(i) { return '<svg viewBox="0 0 120 78" aria-hidden="true">' + IM[i] + '</svg>'; }

  /* ---------- l'atelier commun : une scène, des voix qui tournent, et un rang de boutons ---------- */
  function atelier(i, gens) {
    var q = TX.LABOS[i], z = K.ecran('concert', q.nom, 'labo-' + i), b = el('div', 'bande grand'), bas = el('div', 'commandes'), A = { z: z, bande: b, bas: bas, voies: [], etat: 'depart', t0: 0, q: q, gens: gens, fini: false }, s, toile, vus = [], etats = gens.map(function () { return { depuis: -9 }; }); z.className = 'labo l-' + i; z.appendChild(b); z.appendChild(bas); toile = K.toileDans(b); s = K.scene(toile, null); if (gens.length) s.taille(gens.length);
    A.musiciens = function (f) { gens.forEach(function (g, k) { var w = el('button', 'musicien'); w.type = 'button'; w.dataset.p = k; w.setAttribute('aria-label', g.nom); w.appendChild(el('span', '', g.nom.replace(/^(La|Le|Les) /, ''))); w.onclick = function () { S.ouvrir(); f(k, w); }; b.appendChild(w); }); poser(); };
    function poser() { if (!gens.length) return; s.taille(gens.length); K.qsa('.musicien', b).forEach(function (w, k) { var x = s.boites()[k], bas = Math.max.apply(null, s.boites().map(function (y) { return y.y + y.h; })); w.classList.toggle('derriere', x.y + x.h < bas - 20); w.style.cssText = 'left:' + x.x + 'px;top:' + Math.max(0, x.y) + 'px;width:' + x.l + 'px;height:' + x.h + 'px'; }); }
    // une voie : { inst, notes, tour (longueur en noires, 0 : une fois), t0 (heure du départ), v (noires par seconde), muet, p (musicien) }
    A.voie = function (v) { v.i = 0; v.n = 0; v.h = []; A.voies.push(v); return v; };
    A.tais = function (v, oui) { v.muet = oui; if (oui) v.h.forEach(coupe); if (oui) v.h = []; if (oui && v.p !== undefined) { etats[v.p].depuis = -9; vus = vus.filter(function (e) { return e.p !== v.p; }); } };
    function coupe(h) { (h.liste || [h]).forEach(function (x) { try { var t = S.heure(); x.g.gain.cancelScheduledValues(t); x.g.gain.setTargetAtTime(0, t, 0.03); } catch (e) { /* déjà finie */ } }); }
    A.vide = function () { A.voies.forEach(function (v) { A.tais(v, true); }); A.voies = []; vus = []; };
    A.pompe = function (t) {
      if (A.etat !== 'joue') return; var P = S.O(); if (A.avant) A.avant(t);
      A.voies.forEach(function (v) { for (;;) { var n = v.notes[v.i], h; if (!n) { if (!v.tour) return; v.i = 0; v.n++; if (v.sur) v.sur(v.n); continue; } h = v.t0 + (v.n * v.tour + n.b) / v.v; if (h > t + 0.12) return; v.i++; if (v.muet || h < t - 0.3) continue; if (P && !S.fige()) { var x = P.joue(v.inst, n, h, (v.f || 0.85) * (S.parle() ? 0.6 : 1)); P.finit(x, h + n.d / v.v * 0.96); v.h.push(x); if (v.h.length > 5) v.h.shift(); } vus.push({ p: v.p, t: h, n: n, d: n.d / v.v }); } });
    };
    A.vu = function (p, t, n, d, moi) { vus.push({ p: p, t: t, n: n, d: d, moi: moi }); };
    A.image = function (t) {
      vus = vus.filter(function (e) { if (e.t > t) return true; if (e.p === undefined) return false; var x = etats[e.p]; x.depuis = e.t; x.duree = e.d; x.sens = x.sens ? 0 : 1; x.coup = e.n.coup; x.c = e.n.m ? E.COULEURS[E.nom(e.n.m)] : null; return false; });
      if (gens.length) s.dessine({ musiciens: gens.map(function (g, k) { var x = etats[k] || (etats[k] = { depuis: -9 }), u = t - x.depuis; return { inst: g.inst, habit: g.habit, depuis: A.cache ? 9 : u, tient: !A.cache && u < x.duree, duree: x.duree || 1, sens: x.sens || 0, coup: x.coup, dort: !A.cache && !!g.dort, moi: g.moi || 0, couleur: A.cache ? null : x.c }; }), temps: A.temps ? A.temps(t) : t * 1.6, t: t }); if (A.dessus) A.dessus(t);
    };
    A.taille = poser; A.arrete = function () { A.etat = 'fini'; A.voies = []; if (A.stop) A.stop(); };
    A.pause = function () { if (A.etat !== 'joue') return; A.etat = 'pause'; A.p0 = S.heure(); if (A.stop) A.stop(); z.classList.add('en-pause'); dit(TX.textes.pause, true); };
    z.onpointerdown = function () { if (A.etat !== 'pause') return; S.ouvrir(); var d = S.heure() - A.p0; A.voies.forEach(function (v) { v.t0 += d; }); if (A.M) { A.M.h += d; A.M.trace.push([A.M.h, A.M.p]); } A.etat = 'joue'; z.classList.remove('en-pause'); if (A.revient) A.revient(d); };
    A.partir = function (f) { var vu = performance.now(); K.jouer(A); (function attendre() { if (A.etat !== 'depart') return; if (!S.pret() && performance.now() - vu < 1500) { setTimeout(attendre, 50); return; } S.horloge(); A.etat = 'joue'; f(S.heure() + 0.15); })(); };
    A.fin = function (attente) { if (A.fini) return; A.fini = true; K.reussi(i); K.plusTard(function () { if (A.etat === 'fini') return; A.vide(); A.arrete(); var l = Object.keys(TX.LABOS), n = l[(l.indexOf(i) + 1) % l.length]; K.feuille('Tu as trouvé !', q.fin, [K.bouton('Encore', 'fort', function () { S.ouvrir(); ouvrir(i); }, 'encore'), K.bouton(TX.LABOS[n].nom, '', function () { S.ouvrir(); ouvrir(n); }, 'suite'), K.bouton('Un morceau', '', function () { K.choisir('jouer'); }, 'joue')]); }, attente === undefined ? 1500 : attente); };
    A.bouton = function (t, cl, f, ic) { var w = K.bouton(t, cl, function () { S.ouvrir(); f(w); }, ic); bas.appendChild(w); return w; };
    dit(q.debut); return A;
  }
  function deMorceau(m) { return m.parties.map(function (p) { return { inst: p.inst, nom: p.nom }; }); }
  function tourne(m) { return m.duree - (m.levee < 0 ? 0 : 0); }
  function lancer(A, m, t0, tempo) { m.parties.forEach(function (p, k) { A.voie({ inst: p.inst, notes: p.notes, tour: tourne(m), t0: t0 - Math.min(0, m.levee) / (tempo / 60), v: tempo / 60, p: k }); }); }

  var L = {};
  /* ---------- qui manque ? ---------- */
  L.enleve = function (A) {
    var m = E.un('au_clair_de_la_lune'), essais = {}, devine = false, cache = -1, trouves = 0, der = -1, bt; A.musiciens(function (k) { if (devine) reponds(k); else bascule(k); });
    function bascule(k) { var v = A.voies[k]; if (!v) return; A.tais(v, !v.muet); A.gens[k].dort = v.muet; essais[k] = 1; if (Object.keys(essais).length > 1 && !bt) bt = A.bouton('Devine qui se tait', 'fort', commence, 'suite'); }
    function commence() { bt.remove(); devine = A.cache = true; A.gens.forEach(function (g) { g.dort = false; }); A.z.classList.add('mystere'); nouveau(); dit(A.q.devine); }
    function nouveau() { var i; do { i = Math.floor(Math.random() * 4); } while (i === der); cache = der = i; A.secret = i; A.voies.forEach(function (v, k) { A.tais(v, k === i); }); }
    function reponds(k) { if (A.fini || cache < 0) return; if (k !== cache) { dit(A.q.non); return; } trouves++; A.tais(A.voies[k], false); A.cache = false; cache = -1; dit(A.q.oui); if (trouves > 1) A.fin(4200); else K.plusTard(function () { A.cache = true; nouveau(); dit(A.q.devine); }, 5200); }
    A.partir(function (t) { lancer(A, m, t, m.tempo); });
  };
  /* ---------- la basse change tout ---------- */
  L.basse = function (A) {
    var m = E.un('ah_vous_dirai_je_maman'), air = m.parties[0].notes.filter(function (n) { return n.b < 16; }), ry = [0, 4, 8, 12].reduce(function (l, b) { return l.concat([{ b: b, d: 1, coup: 'boum' }, { b: b + 2, d: 1, coup: 'tchac' }]); }, []), eu = {}, la, w = [], q = false, v = m.tempo / 60;
    function choisir(k) { if (A.fini) return; if (q) { w.forEach(function (x, j) { x.classList.toggle('choisi', j === k); }); A.fin(500); return; } A.vide(); var t = S.heure() + 0.12, n = 0; w.forEach(function (x, j) { x.setAttribute('aria-pressed', j === k); });
      A.voie({ inst: 'violon', notes: air, tour: 16, t0: t, v: v, p: 2, sur: function (x) { n = x; if (x === 1) { eu[k] = 1; w[k].classList.add('eu'); if (Object.keys(eu).length === 3 && !q) { q = true; dit(A.q.q); } } } }); A.voie({ inst: 'contrebasse', notes: E.BASSES[k].l.map(function (x, j) { return { b: j * 2, d: 2, m: x }; }), tour: 16, t0: t, v: v, p: 0, f: 1.15 }); A.voie({ inst: 'timbales', notes: ry, tour: 16, t0: t, v: v, p: 1, f: 0.5 }); la = k; void n; }
    E.BASSES.forEach(function (b, k) { var x = A.bouton(A.q.l[b.id][0], 'trois', function () { choisir(k); }), s = el('small', '', A.q.l[b.id][1]); x.appendChild(s); x.setAttribute('aria-pressed', 'false'); w.push(x); }); A.partir(function () { /* il choisit */ }); void la;
  };
  /* ---------- le canon ---------- */
  L.canon = function (A) {
    var m = E.un('frere_jacques'), v = 100 / 60, air = m.parties[0].notes, t0 = 0, p = [], H = [0, -12, 12, 0], barres = el('canvas', 'barres'); barres.setAttribute('aria-hidden', 'true'); A.bas.appendChild(barres);
    A.gens.forEach(function (g) { g.dort = true; }); A.musiciens(function (k) { if (A.fini || A.etat !== 'joue') return; var t = S.heure(); if (p[k]) { A.tais(p[k], true); A.voies = A.voies.filter(function (x) { return x !== p[k]; }); p[k] = null; A.gens[k].dort = true; return; } var pris = p.filter(Boolean).length, d; if (!pris) { t0 = t + 0.12; d = t0; } else { d = t0 + Math.ceil((t + 0.1 - t0) * v / 8) * 8 / v; while (p.some(function (x) { return x && Math.round((d - x.t0) * v) % 32 === 0; })) d += 8 / v; dit(A.q.attend); } p[k] = A.voie({ inst: A.gens[k].inst, notes: air.map(function (n) { return { b: n.b, d: n.d, m: n.m + H[k] }; }), tour: 32, t0: d, v: v, p: k, f: [0.8, 1.1, 0.8, 1][k] }); A.gens[k].dort = false; });
    A.temps = function (t) { return t0 ? (t - t0) * v : 0; };
    A.dessus = function (t) { var c = barres, W = c.clientWidth, Y = c.clientHeight, g = c.getContext('2d'), d = Math.min(2, devicePixelRatio || 1), h = Y / 4, s; if (!W) return; if (c.width !== Math.round(W * d) || c.height !== Math.round(Y * d)) { c.width = Math.round(W * d); c.height = Math.round(Y * d); } g.setTransform(d, 0, 0, d, 0, 0); g.clearRect(0, 0, W, Y); s = W / 24; var ici = W * 0.25;
      p.forEach(function (x, k) { if (!x) return; var o = (t - x.t0) * v; for (var u = 0; u < 2; u++) air.forEach(function (n) { var b = n.b + u * 32 + Math.max(0, Math.floor(o / 32)) * 32 - o, y = ici + b * s; if (y > W || y + n.d * s < 0) return; g.globalAlpha = b + n.d < 0 ? 0.35 : 1; g.fillStyle = ['#ff8f7a', '#7fd6ef', '#f5cb62', '#86dcae'][Math.floor(n.b / 8)]; g.beginPath(); g.roundRect(y, k * h + 3 + (1 - (n.m - 55) / 14) * h * 0.35, Math.max(3, n.d * s - 2), h * 0.4, 4); g.fill(); }); }); g.globalAlpha = 1; g.fillStyle = '#fff6dd'; g.fillRect(ici - 1, 0, 2, Y);
      if (p.filter(function (x) { return x && t > x.t0 + 8 / v; }).length === 4) A.fin(3000); };
    A.partir(function () { /* il choisit */ });
  };
  /* ---------- question, réponse ---------- */
  L.reponse = function (A) {
    var CINQ = [60, 62, 64, 67, 69], QS = [[67, 69, 67, 64], [64, 64, 67, 69], [72, 69, 67, 67], [60, 64, 62, 67], [64, 62, 64, 60]], RY = [[0, 0.5, 1, 2], [0, 1, 1.5, 2], [0, 0.5, 1, 2], [0, 1, 1.5, 2], [0, 1, 2, 3]], v = 96 / 60, tour = 0, phase = '', touche = 0, fin = 0, t0 = 0, doigts = {}, w = el('div', 'touches'); A.bas.appendChild(w);
    CINQ.forEach(function (n, k) { var b = el('button', 'touche', E.nom(n)), der = 0; b.type = 'button'; b.style.setProperty('--n', E.COULEURS[E.nom(n)]); b.addEventListener('pointerdown', function (e) { e.preventDefault(); der = performance.now(); joue(k); }); b.addEventListener('click', function () { if (performance.now() - der > 700) joue(k); }); w.appendChild(b); });
    function joue(k) { S.ouvrir(); if (A.etat !== 'joue') return; var P = S.O(), t = S.heure(), n = { m: CINQ[k] + 12, b: 0, d: 1 }; if (P && !S.fige()) { if (doigts.h) P.finit(doigts.h, t); doigts.h = P.joue('flute', n, t, 1); P.finit(doigts.h, t + 0.55); } A.vu(3, t, n, 0.5); if (phase === 'reponds') { touche++; fin = Math.max(fin, t + 1.1); } }
    A.touche = function (e) { var k = ['KeyA', 'KeyS', 'KeyD', 'KeyF', 'KeyG'].indexOf(e.code); if (k < 0) k = ['Digit1', 'Digit2', 'Digit3', 'Digit4', 'Digit5'].indexOf(e.code); if (k < 0 || e.repeat) return false; joue(k); return true; };
    function mesure(t) { return t0 + Math.ceil((t + 0.05 - t0) * v / 4) * 4 / v; }
    function demande(t) { phase = 'demande'; A.z.classList.remove('parle'); dit(A.q.ecoute, true); var q = QS[tour], r = RY[tour]; A.voie({ inst: 'violon', notes: q.map(function (m, k) { return { b: r[k], d: (r[k + 1] || 4) - r[k] - 0.05, m: m }; }), tour: 0, t0: t, v: v, p: 0 }); fin = t + 4 / v; }
    A.avant = function (t) { if (phase === 'demande' && t >= fin) { phase = 'reponds'; touche = 0; fin = t + 3.6 / v; A.z.classList.add('parle'); dit(A.q.parle, tour > 0); } else if (phase === 'reponds' && touche && t >= fin) { tour++; if (tour >= QS.length) { phase = 'fin'; A.fin(700); } else demande(mesure(t)); } };
    A.partir(function (t) { t0 = t; A.voie({ inst: 'timbales', notes: [{ b: 0, d: 1, coup: 'boum' }, { b: 1, d: 1, coup: 'tchac' }, { b: 2, d: 1, coup: 'boum' }, { b: 3, d: 1, coup: 'tchac' }], tour: 4, t0: t, v: v, p: 2, f: 0.55 }); A.voie({ inst: 'contrebasse', notes: [{ b: 0, d: 2, m: 48 }, { b: 2, d: 2, m: 43 }], tour: 4, t0: t, v: v, p: 1, f: 0.8 }); demande(t + 4 / v); });
  };
  /* ---------- le même la ---------- */
  L.la = function (A) {
    var DEP = [['du violon', 427], ['de la flûte', 449], ['de la guitare', 434]], n = 0, f = DEP[0][1], jus = 0, ph = 0, avant = 0, sons = null, ok = false, w = el('input', 'glisse'), nom = el('b', 'qui'), c = A.bande.querySelector('canvas');
    w.type = 'range'; w.min = 415; w.max = 465; w.step = 0.5; w.setAttribute('aria-label', 'La hauteur du son'); A.bas.appendChild(nom); A.bas.appendChild(w); A.cible = function () { return 440; };
    function tour() { ok = false; jus = 0; f = DEP[n][1]; w.value = f; w.disabled = false; nom.textContent = K.insec('Le la ' + DEP[n][0]); }
    w.addEventListener('input', function () { f = +w.value; if (sons) sons.o.frequency.setTargetAtTime(f, S.heure(), 0.02); });
    function sonner(t) { var x = S.contexte(), P = S.O(); if (!x || !P || S.fige()) return; var g = x.createGain(), p = x.createBiquadFilter(), l = [440, f].map(function (h) { var o = x.createOscillator(); o.type = 'triangle'; o.frequency.value = h; o.connect(p); o.start(t); return o; }); p.type = 'lowpass'; p.frequency.value = 2200; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(0.16, t + 0.15); p.connect(g); g.connect(P.maitre); sons = { o: l[1], h: { s: l, g: g, r: 0.1 } }; P.vives.push(sons.h); }
    A.stop = function () { if (sons && S.O()) S.O().finit(sons.h, S.heure()); sons = null; }; A.revient = function () { if (!ok) sonner(S.heure()); };
    A.dessus = function (t) {
      var W = c.clientWidth, H = c.clientHeight, d = Math.min(2, devicePixelRatio || 1), g = c.getContext('2d'), e = Math.abs(f - 440), x, y, k; if (!W) return; if (c.width !== Math.round(W * d) || c.height !== Math.round(H * d)) { c.width = Math.round(W * d); c.height = Math.round(H * d); } if (A.etat === 'joue') ph += (t - avant) * e * (K.calme() ? 0.4 : 1); avant = t; g.setTransform(d, 0, 0, d, 0, 0); g.clearRect(0, 0, W, H);
      var am = Math.min(H * 0.085, 34), lignes = [[H * 0.18, 440, '#f5cb62', 'Le hautbois'], [H * 0.42, f, '#7fd6ef', 'L’autre'], [H * 0.72, 0, '#ff9d86', 'Les deux ensemble']]; g.lineCap = 'round'; g.lineJoin = 'round';
      lignes.forEach(function (l, i) { g.strokeStyle = l[2]; g.lineWidth = i === 2 ? 5 : 4; g.beginPath(); for (x = 0; x <= W; x += 3) { k = x / W; var u = k * 26, dec = (f - 440) * k * 0.24 * 6.283 / 1.5 + ph * 6.283; y = i === 0 ? Math.sin(u * 6.283 / 2) * am : i === 1 ? Math.sin(u * 6.283 / 2 + dec) * am : (Math.sin(u * 6.283 / 2) + Math.sin(u * 6.283 / 2 + dec)) * am * 0.85; if (x) g.lineTo(x, l[0] + y); else g.moveTo(x, l[0] + y); } g.stroke(); g.fillStyle = l[2]; g.lineWidth = 7; g.strokeStyle = '#34111e'; g.font = '800 ' + (W < 500 ? 15 : 18) + 'px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'left'; g.strokeText(l[3], 12, l[0] - am * (i === 2 ? 1.75 : 1) - 5); g.fillText(l[3], 12, l[0] - am * (i === 2 ? 1.75 : 1) - 5); });
      g.textAlign = 'right'; g.fillStyle = '#fff6dd'; g.fillText(K.insec(e < 0.01 ? 'Plus rien ne tremble' : e > 12 ? 'Ça tremble très vite' : 'Ça tremble ' + (e < 1.6 ? 'à peine' : e < 5 ? 'doucement' : 'vite')), W - 12, H - 10);
      if (A.etat === 'joue' && !ok) { jus = e <= 0.5 ? jus + 1 : 0; if (jus > 20) { ok = true; f = 440; w.value = 440; w.disabled = true; if (sons) { sons.o.frequency.setTargetAtTime(440, S.heure(), 0.02); } dit(A.q.juste, n > 0); n++; K.plusTard(function () { A.stop(); if (n >= DEP.length) A.fin(100); else { tour(); sonner(S.heure() + 0.15); dit(A.q.debut, true); } }, 1900); } } };
    tour(); A.partir(function (t) { avant = t; sonner(t); });
  };
  /* ---------- le gong ---------- */
  L.gong = function (A) {
    var G = E.GONG, TOURS = 4, A2 = 62.4, A3 = 64.8, AIR = [0, A2, 0, A3, 0, A2, 0, 60, 0, A2, 0, A3, 0, 67.2, 0, A2], P = [[], [], [], []], sg = [], k, u, eclats = [], c = A.bande.querySelector('canvas'), b = el('button', 'gong'), der = 0; b.type = 'button'; b.setAttribute('aria-label', 'Le grand gong'); A.bande.appendChild(b); A.cache = false;
    // les cinq musiciens : saron, kenong, kempul, ketuk, et le grand gong, que l'enfant frappe. L'air a cinq notes à égale distance, à la manière d'un slendro
    var GENS = ['saron', 'kenong', 'kempul', 'ketuk', 'gongageng'], RANG = [0, 1, 3, 2, 4], salle = K.toileDans(A.bas), coups = GENS.map(function () { return []; }), sc = K.scene(salle, function () { var t = S.heure(); return RANG.map(function (i) { var e = null, l = coups[i]; while (l.length > 1 && l[1].t <= t) l.shift(); if (l[0] && l[0].t <= t) e = l[0]; return { inst: GENS[i], depuis: e ? t - e.t : 9, m: e && e.m, coup: 'boum', moi: i === 4 ? '#ffcf4d' : 0 }; }); }, 0.6); sc.lieu('java'); sc.taille(5); salle.className = 'gamelan'; salle.addEventListener('pointerdown', function (e) { var q = sc.boites()[4], r = salle.getBoundingClientRect(), x = e.clientX - r.left, y = e.clientY - r.top; if (x > q.x - 10 && x < q.x + q.l * 1.5 && y > q.y && y < q.y + q.h + 10) { e.preventDefault(); frappe(); } });
    for (u = 0; u < TOURS; u++) { [['kenong', 1], ['kempul', 2], ['ketuk', 3]].forEach(function (x) { G[x[0]].forEach(function (t) { P[x[1]].push({ b: u * 16 + t, d: 1, coup: x[0] }); }); }); for (k = 1; k <= 16; k++) if (AIR[k - 1]) P[0].push({ b: u * 16 + k, d: 2, m: AIR[k - 1] }); sg.push({ b: u * 16 + 16, d: 1, coup: 'gong' }); }
    var FO = { kenong: 0.42, kempul: 0.45, ketuk: 0.4 };
    function frappe() { S.ouvrir(); if (A.etat !== 'joue' || !A.M) return; var t = S.heure(), r = A.M.toucher(0, null, t), O = S.O(); if (O && !S.fige()) O.joue('gong', { coup: 'gong' }, t, r.ok ? 1 : 0.4); eclats.push({ t: t, x: 16, gros: r.ok }); coups[4].push({ t: t }); }
    b.addEventListener('pointerdown', function (e) { e.preventDefault(); der = performance.now(); frappe(); }); b.addEventListener('click', function () { if (performance.now() - der > 700) frappe(); }); A.touche = function (e) { if (e.repeat || e.code !== 'Space' && e.code !== 'KeyA') return false; frappe(); return true; };
    var pompe0 = A.pompe; A.pompe = function (t) { pompe0(t); if (A.etat !== 'joue' || !A.M) return; var O = S.O(); A.M.tic(t).forEach(function (e) { if (e.quoi !== 'joue') return; if (O && !S.fige()) O.joue(e.n.m ? 'lames' : 'gong', e.n, e.t, e.n.m ? 0.7 : FO[e.n.coup]); eclats.push({ t: e.t, x: (e.n.b - 1) % 16 + 1, i: e.p }); coups[e.p].push({ t: e.t, m: e.n.m }); }); if (A.M.fini) A.fin(2200); };
    function geo() { var W = c.clientWidth, H = c.clientHeight, g = Math.min(H * 0.15, W * 0.13, 78), r = Math.min((H - g * 1.1 - 22) / 2, W / 2 - 34); return { W: W, H: H, r: r, g: g, x: W / 2, y: (H - g - 2 * r) / 2 + g + r }; }
    A.dessus = function (t) {
      var o = geo(), d = Math.min(2, devicePixelRatio || 1), g = c.getContext('2d'), i, a, x, y, p = A.M ? Math.max(0, A.M.h === null ? 0 : A.M.place(t)) : 0; if (!o.W) return; if (c.width !== Math.round(o.W * d) || c.height !== Math.round(o.H * d)) { c.width = Math.round(o.W * d); c.height = Math.round(o.H * d); } g.setTransform(d, 0, 0, d, 0, 0); g.clearRect(0, 0, o.W, o.H); eclats = eclats.filter(function (e) { return t - e.t < 1.2; });
      b.style.cssText = 'left:' + (o.x - o.g - 8) + 'px;top:' + Math.max(0, o.y - o.r - o.g - 8) + 'px;width:' + (o.g * 2 + 16) + 'px;height:' + (o.g * 2 + 16) + 'px'; g.strokeStyle = 'rgba(255,235,190,.35)'; g.lineWidth = 5; g.beginPath(); g.arc(o.x, o.y, o.r, 0, 7); g.stroke();
      a = (p % 16) / 16 * 6.283; g.strokeStyle = 'rgba(255,214,110,.5)'; g.lineWidth = 9; g.lineCap = 'round'; g.beginPath(); g.arc(o.x, o.y, o.r, a - 1.571 - Math.min(a, 0.9), a - 1.571); g.stroke();
      for (i = 1; i < 16; i++) { a = i / 16 * 6.283; x = o.x + o.r * Math.sin(a); y = o.y - o.r * Math.cos(a); var ke = i % 4 === 0, kp = i === 6 || i === 10 || i === 14, v = eclats.filter(function (e) { return e.x === i && e.t <= t; }).pop(), z = v ? Math.max(0, 1 - (t - v.t) / 0.5) : 0, r = Math.min(o.r * 0.13, ke ? 20 : kp ? 18 : i % 2 ? 11 : 6) * (1 + z * 0.35); if (z) { g.fillStyle = 'rgba(255,236,170,' + z * 0.55 + ')'; g.beginPath(); g.arc(x, y, r + 9, 0, 7); g.fill(); } if (ke) D.pot(g, x, y + r * 0.7, r, r * 1.2); else if (kp) D.gong(g, x, y, r); else if (i % 2) D.pot(g, x, y + r * 0.4, r, r * 0.8); else { g.fillStyle = '#c98d5e'; g.beginPath(); g.arc(x, y, r, 0, 7); g.fill(); } }
      var f = eclats.filter(function (e) { return e.x === 16 && e.gros !== undefined; }).pop(), w = f ? (t - f.t) / 1.2 : 0; if (f && f.gros) { g.strokeStyle = 'rgba(255,226,140,' + (1 - w) + ')'; g.lineWidth = 6; g.beginPath(); g.arc(o.x, o.y - o.r, o.g + w * o.r * 0.9, 0, 7); g.stroke(); } D.gong(g, o.x, o.y - o.r, o.g, w); a = (p % 16) / 16 * 6.283; if (A.M && A.M.attente > 0 || p % 16 > 15 || p % 16 < 0.4 && p > 1) { g.strokeStyle = '#fff6dd'; g.lineWidth = 5; g.beginPath(); g.arc(o.x, o.y - o.r, o.g + 5, 0, 7); g.stroke(); }
      x = o.x + o.r * Math.sin(a); y = o.y - o.r * Math.cos(a); g.fillStyle = 'rgba(255,246,221,.4)'; g.beginPath(); g.arc(x, y, 17, 0, 7); g.fill(); g.fillStyle = '#fff6dd'; g.beginPath(); g.arc(x, y, 9, 0, 7); g.fill(); g.textAlign = 'center'; g.fillStyle = '#ffe9b8'; g.font = '800 ' + Math.max(28, o.r * 0.42) + 'px "Baloo 2", system-ui, sans-serif'; if (p >= 0.95 && !A.fini) g.fillText(String(Math.floor((p - 0.95) % 16) + 1), o.x, o.y + o.r * 0.16);
    };
    A.partir(function (t) { A.M = new window.Moteur({ parties: P, sieges: [{ partie: -1, notes: sg, aide: [] }], tempo: 116, debut: 0, fin: TOURS * 16 + 1.2, min: 0.5, max: 1.15 }); A.M.partir(t); });
  };
  /* ---------- pourquoi un chef ? ---------- */
  L.depart = function (A) {
    var m = E.un('au_clair_de_la_lune'), eu = {}, w = []; A.gens.forEach(function (g) { g.nom = ''; });
    function ensemble(k) { if (A.fini) return; A.vide(); eu[k] = 1; w.forEach(function (x, j) { x.setAttribute('aria-pressed', j === k); }); var t = S.heure() + 0.2, v = m.tempo / 60; A.temps = function (h) { return Math.max(0, (h - t) * v); }; A.gens.length = 4; if (k === 0) A.gens.push({ inst: 'chef', nom: 'Le chef' }); A.taille(); if (k === 2) A.voie({ inst: 'cloche', notes: [0, 1.5, 2, 3].map(function (b) { return { b: b, d: 0.5, coup: 'cloche' }; }), tour: 4, t0: t, v: v, f: 0.6 }); lancer(A, m, t + 4 / v, m.tempo); if (k !== 2) A.voie({ inst: 'cloche', notes: k ? [] : [0, 1, 2, 3].map(function (b) { return { b: b, d: 0.2, coup: 'tic' }; }), tour: 0, t0: t, v: v, f: 0.7 }); dit(A.q.choix[k][1]); if (Object.keys(eu).length === 3) A.fin(9000); }
    A.partir(function (t) { m.parties.forEach(function (p, k) { A.voie({ inst: p.inst, notes: p.notes, tour: m.duree, t0: t + [0, 0.35, 0.8, 0.15][k], v: m.tempo / 60 * [1, 0.86, 1.17, 0.93][k], p: k }); }); K.plusTard(function () { A.q.choix.forEach(function (x, k) { var b = A.bouton(x[0], '', function () { ensemble(k); }, ['un', 'casque', 'encore'][k]); b.setAttribute('aria-pressed', 'false'); w.push(b); }); dit(A.q.q); A.taille(); }, 7000); });
  };

  function ouvrir(i) {
    var m = E.un('au_clair_de_la_lune'), G = { enleve: deMorceau(m), depart: deMorceau(m), basse: [{ inst: 'contrebasse', nom: 'La basse' }, { inst: 'timbales', nom: 'Le rythme' }, { inst: 'violon', nom: 'L’air' }], canon: [{ inst: 'violon', nom: 'Le premier' }, { inst: 'contrebasse', nom: 'Le deuxième' }, { inst: 'flute', nom: 'Le troisième' }, { inst: 'guitare', nom: 'Le quatrième' }], reponse: [{ inst: 'violon', nom: 'La question' }, { inst: 'contrebasse', nom: 'La basse' }, { inst: 'timbales', nom: 'Le rythme' }, { inst: 'flute', nom: 'Toi', moi: C[1] }], la: [], gong: [] };
    L[i](atelier(i, G[i]));
  }
  window.Labos = { image: image, ouvrir: ouvrir };
})();
