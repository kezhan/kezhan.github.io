/* La planche : un dessin de dessins*.js posé dans la page, avec ses curseurs, ses boutons et ses poignées. Sert à la carte des idées (jeu.js) et aux grands schémas (schemas.js).
 * La page fournit #dessin, #dit, #consigne et #curseurs. Planche.poser(nom, état, outils) ; Planche.bouge(état, phrase) est appelée à chaque changement ; Planche.arreter() fige le dessin et fait taire la voix ; Planche.dire(texte) lit à voix haute. */
(function () {
  'use strict';
  var $ = function (s) { return document.querySelector(s); }, CALME = window.matchMedia('(prefers-reduced-motion: reduce)'), S = $('#dessin'), A = null, mouvements = {}, image = 0, prise = null, OU = [];
  function el(t, x, c) { var e = document.createElement(t); if (x !== undefined) e.textContent = x; if (c) e.className = c; return e; }
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
  // une ligne d'un programme officiel : mot pour mot, dans sa langue ; une page traduite ne la touche pas, et n'a pas besoin de l'aide en français
  function mot(t, lang, x, c) { var e = el(t, undefined, c); e.lang = lang; e.textContent = x; return e; }      // la langue d'abord, le texte ensuite : sinon il serait traduit
  function citer(o, q) {
    o.appendChild(mot('span', q[2] ? 'en' : 'fr', '« ' + q[0].replace(/^- /, '').replace(/\.$/, '') + ' »')); o.appendChild(el('span', '. ' + q[1] + '.'));
    if (q[2]) o.appendChild(mot('span', 'fr', ' En français : ' + q[2] + '.', 'enfrancais'));
  }
  function dire(t) { if (!window.speechSynthesis || document.hidden) return; try { taire(); var d = t.replace(/ − /g, ' moins ').replace(/−(\d)/g, 'moins $1').replace(/\+/g, ' plus ').replace(/×/g, ' fois ').replace(/=/g, ' égale ').replace(/(\d)\/(\d)/g, '$1 sur $2').replace(/λ/g, 'lambda ').replace(/μ/g, 'mu '), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(t, d) : d), v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); })[0]; u.lang = 'fr-FR'; u.rate = 0.95; if (v) u.voice = v; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ } }
  var attendu = false;
  function arreter() { cancelAnimationFrame(image); image = 0; attendu = false; mouvements = {}; prise = null; silence(); }
  function silence() { taire(); if (window.SonNotions) window.SonNotions.taire(); }      // la voix et les notes
  function peindre() { var s = $('#dessin'), f = document.activeElement && s.contains(document.activeElement) && document.activeElement.dataset.g; s.innerHTML = A.vue(A.e); $('#dit').textContent = A.dit(A.e).replace(/(\d) (?=\d|[°%]|(m\/s|km|cm|J|W|A|V)(?![a-zé]))/g, '$1\u00a0').replace(/ ([?!:;»])/g, '\u00a0$1'); if (f) { var g = s.querySelector('[data-g="' + f + '"]'); if (g) g.focus(); } document.querySelectorAll('#curseurs input').forEach(function (i) { if (+i.value !== A.e[i.dataset.k]) i.value = A.e[i.dataset.k]; }); ranger(); if (window.Planche && window.Planche.bouge) window.Planche.bouge(A.e, A.dit(A.e)); }
  // un curseur ou un bouton peut n'arriver qu'au bon moment : sa dernière case est alors une question posée à l'état
  function ranger() { var a = document.activeElement, perdu = false; OU.forEach(function (o) { var non = !o[1](A.e); if (non && o[0].contains(a)) perdu = true; o[0].hidden = non; }); if (perdu) { var l = document.querySelector('#curseurs .boutons button:not([hidden])'); if (l) l.focus({ preventScroll: true }); } }
  function aller(k, but, ms, droit) { mouvements[k] = { de: A.e[k], a: but, t: performance.now(), ms: ms || 700, droit: droit }; if (!image) image = requestAnimationFrame(avancer); }
  function avancer(t) { image = 0; Object.keys(mouvements).forEach(function (k) { var m = mouvements[k], u = Math.max(0, Math.min(1, (t - m.t) / (CALME.matches ? 1 : m.ms))); A.e[k] = u === 1 ? m.a : m.de + (m.a - m.de) * (m.droit ? u : u * u * (3 - 2 * u)); if (u === 1) delete mouvements[k]; }); if (Object.keys(mouvements).length) image = requestAnimationFrame(avancer); peindre(); if (!image) resultat(); }
  // un bouton du dessin a tout fini : la page peut dire ce qui est écrit dessous (Planche.fini)
  function resultat() { if (attendu && window.Planche.fini) window.Planche.fini(A.parle ? A.parle(A.e) : $('#dit').textContent, !!A.parle); attendu = false; }      // parle : le dessin répond à voix haute, même quand on touche une carte
  // etat : par où l'on commence ; outils : [curseurs, boutons] à garder, dans cet ordre (une balade ne montre que ce qui sert à sa question)
  function poser(nom, etat, outils) {
    arreter(); A = window.DessinsNotions[nom](); Object.keys(etat || {}).forEach(function (k) { A.e[k] = Array.isArray(etat[k]) ? etat[k].slice() : etat[k]; }); function garde(l, i) { return outils ? outils[i].map(function (k) { return l[k]; }) : l; } var z = $('#curseurs'), b = el('div', undefined, 'boutons'); z.innerHTML = ''; OU = [];
    garde(A.curseurs, 0).forEach(function (q) { var l = el('label'), i = el('input'); l.appendChild(el('span', q[1])); i.type = 'range'; i.min = q[2]; i.max = q[3]; i.step = q[4]; i.value = A.e[q[0]]; i.dataset.k = q[0]; i.oninput = function () { delete mouvements[q[0]]; A.e[q[0]] = +i.value; if (A.e.t) A.e.t = nom === 'anneau' ? A.e.t : 0; peindre(); }; l.appendChild(i); z.appendChild(l); if (q[5]) OU.push([l, q[5]]); });
    garde(A.boutons, 1).forEach(function (q) { var x = el('button', q[0], 'btn clair'); x.type = 'button'; x.onclick = function () { attendu = true; q[1](A.e, aller); if (!image) { peindre(); resultat(); } }; b.appendChild(x); if (q[2]) OU.push([x, q[2]]); }); if (b.children.length) z.appendChild(b);
    $('#consigne').textContent = (A.aideTirer || '').replace(/ ([?!:;»])/g, '\u00a0$1'); peindre();
  }
  function ou(ev) { var r = S.getBoundingClientRect(), k = Math.min(r.width / 600, r.height / 340); return [(ev.clientX - r.left - (r.width - 600 * k) / 2) / k, (ev.clientY - r.top - (r.height - 340 * k) / 2) / k]; }
  S.addEventListener('pointerdown', function (ev) { if (!A) return; var g = ev.target.closest('[data-g]'); if (!g || !A.tirer) return; prise = g.dataset.g; try { S.setPointerCapture(ev.pointerId); } catch (e) { /* vieux navigateur */ } ev.preventDefault(); });
  S.addEventListener('pointermove', function (ev) { if (!prise) return; var p = ou(ev); A.tirer(A.e, prise, p[0], p[1]); peindre(); }); ['pointerup', 'pointercancel'].forEach(function (t) { S.addEventListener(t, function () { prise = null; }); });
  S.addEventListener('click', function (ev) { var g = ev.target.closest('[data-g]'); if (g && A.toucher) { attendu = !!A.parle; A.toucher(A.e, g.dataset.g, aller); peindre(); if (!image) resultat(); } });
  S.addEventListener('keydown', function (ev) { var g = ev.target.closest && ev.target.closest('[data-g]'); if (!g) return; if (A.toucher && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); attendu = !!A.parle; A.toucher(A.e, g.dataset.g, aller); peindre(); if (!image) resultat(); return; } var d = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1] }[ev.key]; if (!d || !A.tirer) return; ev.preventDefault(); var k = g.dataset.g; if (A.clavier) A.clavier(A.e, k, d[0], d[1]); else A.tirer(A.e, k, 300 + (A.e[k + 'x'] + d[0]) * 34, 187 - (A.e[k + 'y'] + d[1]) * 34); peindre(); });
  window.addEventListener('pagehide', silence); document.addEventListener('visibilitychange', function () { if (document.hidden) silence(); });
  window.Planche = { citer: citer, mot: mot, poser: poser, arreter: arreter, dire: dire, taire: silence, etat: function () { return A && A.e; } };
})();
