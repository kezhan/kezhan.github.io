/* Le son de la scène. Tout est fabriqué ici : tambours, cordes, bruits de cinéma sont calculés, et la page le dit. Rien n'est téléchargé, rien n'est enregistré.
 * Fabrique(nom, note, durée) rend les échantillons ; elle marche aussi sans navigateur, pour verifier.js.
 * Son.boucle(danse, { vite, sourd }) joue une danse en rond, avec une horloge à part : son coupé, les temps avancent quand même et le dessin les montre. Son.temps() : le temps en cours, avec ses fractions, depuis le début. */
(function (R) {
  'use strict';
  var N = typeof module === 'object' && module.exports, SR = 32000, TAU = Math.PI * 2, sin = Math.sin, exp = Math.exp, F = {};
  function hz(m) { return 440 * Math.pow(2, (m - 69) / 12); }
  function hasard(x) { return function () { x = (Math.imul(x, 1103515245) + 12345) & 2147483647; return x / 1073741824 - 1; }; }
  function vide(s) { return new Float32Array(SR * s | 0); }
  function fini(d, v) { var i, m = 0, n = d.length, q = Math.min(n, SR * 0.03 | 0), a = Math.min(n, SR * 0.001 | 0); for (i = 0; i < n; i++) m = Math.max(m, Math.abs(d[i])); for (i = 0; i < n; i++) d[i] = d[i] / (m || 1) * (v || 1) * (i < a ? i / a : 1) * (n - i < q ? (n - i) / q : 1); return d; }
  // des sons purs qui s'éteignent : [rapport, force, durée]
  function purs(d, f, l, de) { de = (de || 0) * SR | 0; l.forEach(function (p) { if (f * p[0] > SR * 0.45) return; var w = TAU * f * p[0] / SR, c = 2 * Math.cos(w), a = 0, b = sin(w), k = exp(-6.9 / (p[2] * SR)), e = p[1], i, x; for (i = de; i < d.length; i++) { d[i] += a * e; e *= k; x = c * b - a; a = b; b = x; } }); return d; }
  // du souffle : force, durée, douceur (près de 0 : grave ; près de 1 : clair), à partir de quand
  function souffle(d, fo, du, doux, de, g) { var r = hasard(g || 77), y = 0, i, a = (de || 0) * SR | 0, n = Math.min(d.length - a, SR * du | 0); for (i = 0; i < n; i++) { y += doux * (r() - y); d[a + i] += y * fo * Math.pow(1 - i / n, 2); } return d; }
  function clair(d, k) { var p = 0, y = 0, i; for (i = 0; i < d.length; i++) { var x = d[i]; y += k * (x - y); d[i] = x - y; p = x; } return d; }
  // une peau de tambour : la note descend un peu juste après le coup
  function peau(d, f, plus, vite, du, fo, de) { var a = 0, i, k = (de || 0) * SR | 0; for (i = k; i < d.length; i++) { var t = (i - k) / SR; a += TAU * (f + plus * exp(-t * vite)) / SR; d[i] += sin(a) * exp(-t * 5 / du) * fo; } return d; }
  function corde(f, du, cl, place) { var per = SR / f, M = Math.floor(per - 0.5), fr = per - 0.5 - M, d = vide(du), l = new Float32Array(M + 1), r = hasard(4321), y = 0, s = 0, i, p = 0, pr = 0, perte = Math.pow(0.001, 1 / (f * du * 0.85)); for (i = 0; i <= M; i++) { y += cl * (r() - y); l[i] = y; } var g = l.slice(), z = Math.max(1, Math.round(M * place)); for (i = 0; i <= M; i++) { l[i] -= g[(i + z) % (M + 1)]; s += l[i] / (M + 1); } for (i = 0; i <= M; i++) l[i] -= s; for (i = 0; i < d.length; i++) { var q = (p + 1) % (M + 1), a = l[p], x = a * (1 - fr) + pr * fr; d[i] = a; pr = a; l[p] = perte * 0.5 * (x + l[q] * (1 - fr) + a * fr); p = q; } return d; }
  // une corde frottée : des harmoniques, un petit tremblement qui arrive après un instant
  function archet(m, du, h, vib) { var f = hz(m), d = vide(du + 0.14), i, k, a = 0; for (i = 0; i < d.length; i++) { var t = i / SR, e = Math.min(1, t / 0.05) * (t > du ? exp(-(t - du) * 26) : 1), v = vib * Math.min(1, t / 0.35) * sin(TAU * 5.3 * t); a += TAU * f * (1 + v) / SR; var x = 0; for (k = 0; k < h.length; k++) if (f * (k + 1) < SR * 0.45) x += h[k] * sin(a * (k + 1)); d[i] = x * e; } return d; }

  /* ---------- les instruments ---------- */
  F.basse = function (m) { return purs(vide(0.8), hz(m), [[1, 1, 0.7], [2, 0.6, 0.45], [3, 0.35, 0.3], [4, 0.18, 0.2]]); };
  F.corde = function (m, d) { return archet(m, Math.max(0.1, (d || 0.35) * 0.32), [1, 0.6, 0.4, 0.26, 0.17, 0.1], 0); };
  F.violon = function (m, d) { return archet(m, Math.max(0.12, (d || 1) * 0.4), [1, 0.62, 0.46, 0.33, 0.25, 0.18, 0.12, 0.08], 0.0045); };
  F.luth = function (m) { return souffle(corde(hz(m), 1.1, 0.6, 0.14), 0.1, 0.01, 0.6); }; F.guitare = function (m) { return corde(hz(m), 1.9, 0.42, 0.24); };
  F.bourdon = function (m) { var f = hz(m), d = vide(3.4), k, i; for (k = 1; k <= 12; k++) for (i = 0; i < d.length; i++) { var t = i / SR; d[i] += sin(TAU * f * k * t) * Math.pow(k, -0.8) * (1 - exp(-t / (0.03 + k * 0.025))) * exp(-t / 1.1); } return d; };
  F.pandeiro = function () { return clair(souffle(purs(vide(0.16), 5200, [[1, 0.4, 0.12], [1.34, 0.35, 0.1], [1.71, 0.3, 0.08]]), 1.4, 0.13, 0.95), 0.4); };
  F.surdo = function () { return souffle(peau(vide(0.75), 62, 26, 26, 0.55, 1), 0.16, 0.02, 0.2); };
  F.mains = function () { var d = vide(0.15), r = hasard(9), i, y = 0, z = 0; for (i = 0; i < d.length; i++) { var t = i / SR, e = (t < 0.011 ? 0.7 : 1) * exp(-(t % 0.011) * (t < 0.022 ? 260 : 60)) * exp(-t * 26); y += 0.42 * (r() - y); z += 0.08 * (y - z); d[i] = (y - z) * e; } return d; };
  F.talon = function () { return souffle(purs(peau(vide(0.2), 120, 80, 60, 0.12, 1), 410, [[1, 0.4, 0.05], [2.3, 0.3, 0.04]]), 0.7, 0.018, 0.5); };
  F.baguette = function () { return souffle(purs(vide(0.26), 620, [[1, 1, 0.16], [1.6, 0.6, 0.1], [2.4, 0.45, 0.07], [3.3, 0.3, 0.05]]), 1, 0.02, 0.8); };
  F.grave = function () { return souffle(peau(vide(0.5), 96, 44, 32, 0.34, 1), 0.3, 0.015, 0.3); }; F.main = function () { return souffle(peau(vide(0.24), 230, 60, 40, 0.15, 1), 0.4, 0.02, 0.4); }; F.aigu = function () { return souffle(purs(vide(0.26), 395, [[1, 1, 0.18], [1.59, 0.6, 0.1], [2.14, 0.4, 0.08]]), 0.5, 0.02, 0.5); };
  F.tambourlion = function () { return souffle(peau(peau(vide(0.8), 78, 46, 30, 0.6, 1), 142, 30, 30, 0.3, 0.45), 0.5, 0.025, 0.3); }; F.bois = function () { return souffle(purs(vide(0.1), 980, [[1, 1, 0.06], [1.8, 0.5, 0.04], [2.7, 0.3, 0.03]]), 0.5, 0.01, 0.9); };
  F.cymbales = function () { return clair(souffle(purs(vide(1), 2310, [[1, 0.2, 0.8], [1.47, 0.2, 0.7], [2.09, 0.2, 0.6], [2.56, 0.2, 0.5]]), 1.2, 0.8, 0.98), 0.35); };
  F.gong = function () { var d = purs(vide(2.4), 118, [[1, 1, 2.2], [1.52, 0.7, 1.9], [2.03, 0.6, 1.7], [2.61, 0.5, 1.4], [3.17, 0.4, 1.1], [4.3, 0.3, 0.8], [5.9, 0.2, 0.6]]), i; for (i = 0; i < d.length; i++) d[i] *= 0.35 + 0.65 * Math.min(1, i / SR / 0.12); return d; };
  function tin(d, f, du) { return purs(d, f, [[1, 0.25, du], [2, 1, du], [3, 0.5, du * 0.7], [4, 0.3, du * 0.5], [5, 0.15, du * 0.4]]); }
  F['tabla-ta'] = function () { return souffle(tin(vide(0.4), 294, 0.22), 0.6, 0.012, 0.8); }; F['tabla-tin'] = function () { return souffle(tin(vide(0.6), 294, 0.5), 0.2, 0.01, 0.6); };
  F['tabla-dha'] = function () { return peau(F['tabla-ta'](), 92, 30, 9, 0.4, 1.5); }; F['tabla-dhin'] = function () { return peau(F['tabla-tin'](), 88, 34, 8, 0.5, 1.5); };
  F.grelots = function () { var d = vide(0.3), r = hasard(12), i; for (i = 0; i < 9; i++) purs(d, 3900 + 900 * r(), [[1, 0.5, 0.1], [1.7, 0.3, 0.07]], 0.02 + i * 0.013); return d; };
  // un fer sous la chaussure, sur du bois ; un petit piano ; le mridangam, tambour à deux peaux, et les petites cymbales du maître de danse
  F.fer = function () { return souffle(purs(peau(vide(0.13), 210, 90, 70, 0.05, 0.6), 1870, [[1, 0.6, 0.035], [1.63, 0.5, 0.03], [2.41, 0.35, 0.022]]), 0.9, 0.012, 0.9); };
  F.piano = function (m) { var f = hz(m); return souffle(purs(vide(1.1), f, [[1, 1, 1], [2.002, 0.5, 0.7], [3.006, 0.28, 0.5], [4.012, 0.16, 0.35], [5.02, 0.09, 0.25], [6.03, 0.05, 0.2]]), 0.12, 0.012, 0.5); };
  F['mridangam-ta'] = function () { return souffle(tin(vide(0.34), 262, 0.16), 0.7, 0.012, 0.8); }; F['mridangam-tham'] = function () { return peau(souffle(tin(vide(0.55), 262, 0.3), 0.4, 0.012, 0.6), 74, 26, 12, 0.42, 1.7); };
  F.talam = function () { return purs(vide(0.7), 2480, [[1, 1, 0.6], [1.007, 0.8, 0.5], [2.71, 0.35, 0.25]]); };
  /* ---------- les petits bruits du jeu ---------- */
  F.toc = function () { return F.bois(); }; F.pose = function () { return purs(vide(0.3), 262, [[1, 1, 0.25], [2, 0.3, 0.12]]); }; F.oui = function () { var d = vide(0.9); [523, 659, 784].forEach(function (f, i) { purs(d, f, [[1, 1, 0.5], [2, 0.35, 0.3], [3, 0.12, 0.2]], i * 0.09); }); return d; }; F.non = function () { return purs(vide(0.35), 185, [[1, 1, 0.25], [2, 0.2, 0.12]]); };
  F.troiscoups = function () { var d = vide(2.6); [0, 0.65, 1.3].forEach(function (t) { souffle(peau(d, 85, 60, 40, 0.3, 1, t), 0.5, 0.03, 0.3, t); }); return d; };
  /* ---------- les bruits du cinéma : comme un bruiteur, avec autre chose que la vraie chose ---------- */
  F.cheval = function () { var d = vide(2.4), t; for (t = 0; t < 4; t++) [0, 0.13, 0.3].forEach(function (x, i) { purs(d, i === 1 ? 620 : 520, [[1, 1, 0.07], [2.1, 0.5, 0.04], [3.4, 0.2, 0.03]], t * 0.58 + x); souffle(d, 0.35, 0.012, 0.5, t * 0.58 + x); }); return d; };
  F.feu = function () { var d = vide(3), r = hasard(21), i, y = 0; for (i = 0; i < d.length; i++) { y += 0.05 * (r() - y); d[i] = y * 0.5; } for (i = 0; i < 90; i++) souffle(d, 0.3 + 0.9 * Math.pow(Math.abs(r()), 3), 0.006 + 0.012 * Math.abs(r()), 0.8, Math.abs(r()) * 2.9, 100 + i); return d; };
  F.neige = function () { var d = vide(2.6), t, k, r = hasard(8); for (t = 0; t < 4; t++) for (k = 0; k < 34; k++) souffle(d, 0.6 * sin(k / 34 * Math.PI), 0.012, 0.32 + 0.2 * r(), t * 0.62 + k * 0.0085, 300 + k); return d; };
  F.tonnerre = function () { var d = vide(3.2), r = hasard(4), y = 0, z = 0, i; for (i = 0; i < d.length; i++) { var t = i / SR; y += 0.035 * (r() - y); z += 0.2 * (y - z); d[i] = z * (Math.min(1, t * 30) * exp(-t * 1.3)) * (0.6 + 0.4 * sin(TAU * 7 * t + 3 * sin(t * 11))); } return d; };
  F.pluie = function () { var d = vide(3), r = hasard(31), i, y = 0, z = 0; for (i = 0; i < d.length; i++) { y += 0.6 * (r() - y); z += 0.1 * (y - z); d[i] = (y - z) * 0.35; } for (i = 0; i < 70; i++) purs(d, 1500 + 1100 * r(), [[1, 0.12, 0.03]], Math.abs(r()) * 2.9); return d; };
  F.vent = function () { var d = vide(4), r = hasard(17), a = 0, b = 0, i; for (i = 0; i < d.length; i++) { var t = i / SR, f = 380 + 230 * sin(TAU * t / 4 - 1) + 90 * sin(TAU * t * 0.75), w = TAU * f / SR, x = r() * 0.12; a += w * (x - b - 0.09 * a); b += w * a; d[i] = a * (0.55 + 0.45 * sin(TAU * t / 4 - 1)); } return d; };
  F.grince = function () { var d = vide(1.9), i, p = 0; for (i = 0; i < d.length; i++) { var t = i / SR, f = 46 + 34 * t + 16 * sin(t * 5); p += f / SR; if (p >= 1) { p -= 1; purs(d, 900 + 330 * sin(t * 2.4), [[1, 0.7, 0.012], [1.9, 0.4, 0.008]], t); } } return d; };
  F.oiseaux = function () { var d = vide(3.4); [[0.1, 3100], [0.32, 3500], [0.5, 3100], [1.3, 2600], [1.46, 2900], [1.62, 2600], [1.78, 2900], [2.5, 3400], [2.7, 3800]].forEach(function (q) { var a = 0, i, n = SR * 0.13 | 0, k = q[0] * SR | 0; for (i = 0; i < n; i++) { var u = i / n; a += TAU * (q[1] + 700 * sin(u * Math.PI) * (u - 0.2)) / SR; d[k + i] += sin(a) * sin(u * Math.PI) * 0.6; } }); return d; };
  F.fete = function () { var d = vide(3), l = [67, 67, 69, 67, 72, 71], t = [0, 0.25, 0.5, 1, 1.5, 2]; l.forEach(function (m, i) { purs(d, hz(m + 12), [[1, 1, 0.6], [3, 0.2, 0.2], [4, 0.1, 0.15]], t[i]); }); for (var i = 0; i < 16; i++) souffle(d, 0.35, 0.03, 0.5, 2.1 + i * 0.05, 40 + i); return d; };
  F.suspense = function () { var d = vide(4), i, k; for (i = 0; i < d.length; i++) { var t = i / SR, v = Math.min(1, t / 0.6) * Math.min(1, (4 - t) / 0.8), x = 0; [55, 58.3, 82.4, 87.3].forEach(function (f, j) { for (k = 1; k < 5; k++) x += sin(TAU * f * k * t + j) / k; }); d[i] = x * v * (0.65 + 0.35 * sin(TAU * 6 * t)); } return d; };
  F.douce = function () { var d = vide(3.6); [[60, 0], [64, 0.3], [67, 0.6], [72, 0.9], [71, 1.5], [67, 1.8], [64, 2.1], [60, 2.4]].forEach(function (q) { purs(d, hz(q[0]), [[1, 1, 1.4], [2, 0.3, 0.8], [3, 0.12, 0.5]], q[1]); }); return d; };
  F.wouf = function () { var d = vide(0.7); [0, 0.3].forEach(function (t) { var a = 0, i, k = t * SR | 0, n = SR * 0.2 | 0; for (i = 0; i < n; i++) { var u = i / n; a += TAU * (330 - 190 * u + 120 * sin(u * 3)) / SR; d[k + i] += (sin(a) + 0.7 * sin(2 * a) + 0.5 * sin(3 * a) + 0.3 * sin(5 * a)) * sin(Math.pow(u, 0.5) * Math.PI); } souffle(d, 0.6, 0.12, 0.35, t); }); return d; };
  F.projecteur = function () { var d = vide(2), t; for (t = 0; t < 32; t++) { souffle(d, 0.5, 0.012, 0.6, t / 16, 60 + t % 3); souffle(d, 0.25, 0.01, 0.9, t / 16 + 0.028, 70); } return d; };

  function fabrique(nom, m, d) { if (!F[nom]) throw new Error('son inconnu : ' + nom); return fini(F[nom](m || 60, d)); }
  var S = { NOMS: Object.keys(F), fabrique: fabrique, SR: SR, muet: false }; if (N) { module.exports = S; return; }

  /* ---------- la sortie ---------- */
  var ctx = null, sortie = null, tampons = {}, tour = null, minuteur = 0, libres = [], VITE = +(/[?&]vite=(\d+)/.exec(location.search) || [0, 1])[1] || 1, fr = null;
  function pret() { if (document.hidden || S.muet || VITE > 1) return false; try { if (!ctx) { ctx = new (window.AudioContext || window.webkitAudioContext)(); var l = ctx.createDynamicsCompressor(); l.threshold.value = -12; l.ratio.value = 10; l.attack.value = 0.004; l.release.value = 0.2; sortie = ctx.createGain(); sortie.gain.value = 0.62; sortie.connect(l); l.connect(ctx.destination); } if (ctx.state === 'suspended') ctx.resume(); return true; } catch (e) { ctx = null; return false; } }
  function tampon(nom, m, d) { var k = nom + '/' + (m || 0) + '/' + (nom === 'corde' || nom === 'violon' ? d : 0); if (!tampons[k]) { var x = fabrique(nom, m, d), b = ctx.createBuffer(1, x.length, SR); b.getChannelData(0).set(x); tampons[k] = b; } return tampons[k]; }
  function pose(nom, force, m, d, quand, ou) { var s = ctx.createBufferSource(), g = ctx.createGain(); s.buffer = tampon(nom, m, d); g.gain.value = force; s.connect(g); g.connect(ou || sortie); s.start(quand || 0); return s; }
  // un bruit seul ; rien ne sort sans un geste avant
  S.bruit = function (nom, force) { if (!pret()) return; try { var s = pose(nom, force === undefined ? 0.5 : force); libres.push(s); s.onended = function () { libres = libres.filter(function (x) { return x !== s; }); }; } catch (e) { /* sans son */ } };
  S.silence = function () { libres.forEach(function (s) { try { s.stop(); } catch (e) { /* déjà fini */ } }); libres = []; };
  S.duree = function (nom) { return fabrique(nom).length / SR; };
  function ici() { return performance.now() / 1000 * VITE; }
  S.ici = ici; S.vitesse = VITE;

  /* ---------- une danse qui tourne ---------- */
  S.boucle = function (danse, o) { S.stop(); o = o || {}; tour = { d: danse, pas: danse.duree / (o.vite || 1), t0: ici() + 0.15, n: 0, o: o, l: [] }; brancher(); avance(); minuteur = setInterval(avance, 40); };
  function brancher() { if (tour && !tour.g && pret()) { tour.g = ctx.createGain(); tour.g.connect(sortie); tour.dec = ctx.currentTime - ici(); } }
  function avance() {
    var j = tour; if (!j) return; var n = ici(), sonne = j.g && !S.muet && !j.o.sourd; if (sonne) { var r = ctx.currentTime - n; if (Math.abs(r - j.dec) > 0.05) j.dec = r; }
    while (j.t0 + j.n * j.pas < n + 0.22) { var q = j.t0 + j.n * j.pas; if (sonne && q > n - 0.05) j.d.joue(j.n % j.d.par, Math.floor(j.n / j.d.par)).forEach(function (x) { try { j.l.push(pose(x[0], x[1] * 0.8, x[2], (x[3] || 0) , Math.max(ctx.currentTime, q + (x[4] || 0) * j.pas + j.dec), j.g)); } catch (e) { /* sans son */ } }); j.n++; if (j.l.length > 90) j.l.splice(0, 40); }
  }
  // l'oreille entend un peu après l'horloge ; le dessin attend le son
  function retard() { return ctx && tour && tour.g && !S.muet ? Math.min(0.2, ctx.outputLatency || ctx.baseLatency || 0) : 0; }
  S.temps = function () { return tour ? Math.max(0, (ici() - retard() * VITE - tour.t0) / tour.pas) : 0; }; S.vif = function () { return !!tour; }; S.pas = function () { return tour ? tour.pas : 1; };
  S.vite = function (v) { if (!tour) return; var t = Math.floor(S.temps() / tour.d.par) * tour.d.par, o = tour.o, d = tour.d; o.vite = v; S.boucle(d, o); void t; };
  S.stop = function () { clearInterval(minuteur); var j = tour; tour = null; if (j && j.g) { j.g.gain.setTargetAtTime(0, ctx.currentTime, 0.02); setTimeout(function () { j.l.forEach(function (s) { try { s.stop(); } catch (e) { /* déjà fini */ } }); j.g.disconnect(); }, 160); } };
  // les notes se calculent avant, par petits morceaux, pour ne rien bloquer
  S.preparer = function (d) { if (!pret()) return; var l = [], t, i; for (t = 0; t < 16; t++) for (i = 0; i < d.par; i++) l = l.concat(d.joue(i, t)); (function suite() { var a = performance.now(); while (l.length && performance.now() - a < 8) { var x = l.shift(); tampon(x[0], x[2], x[3] || 0); } if (l.length) setTimeout(suite, 12); })(); };

  /* ---------- la voix ---------- */
  function choisir() { try { var l = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); }); fr = l.filter(function (v) { return /fr[-_]FR/i.test(v.lang); })[0] || l[0] || null; } catch (e) { /* sans voix */ } }
  choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  S.taire = function () { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } };
  // comment : { v : vitesse, h : hauteur, f : force }, pour jouer une intention ; suite : ajouter sans couper
  S.dire = function (t, o, suite) { if (!suite) S.taire(); if (S.muet || document.hidden || !window.SpeechSynthesisUtterance || !t) return; try { var u = new SpeechSynthesisUtterance(t); o = o || {}; u.lang = 'fr-FR'; if (fr) u.voice = fr; u.rate = o.v || 0.95; u.pitch = o.h || 1; u.volume = o.f || 1; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } };
  S.couper = function (m) { S.muet = m; if (m) { S.taire(); S.silence(); if (tour && tour.g) { tour.g.disconnect(); tour.g = null; } try { if (ctx) ctx.suspend(); } catch (e) { /* rien */ } } else { pret(); brancher(); } };
  function partir() { S.taire(); S.silence(); var v = !!tour; S.stop(); if (v && S.auDepart) S.auDepart(); }
  window.addEventListener('pagehide', partir); document.addEventListener('visibilitychange', function () { if (document.hidden) partir(); });
  R.Son = S;
})(typeof window !== 'undefined' ? window : this);
