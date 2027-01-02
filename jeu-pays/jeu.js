/* « Drapeaux jumeaux » : l'accueil (la carte des familles de drapeaux, puis neuf énigmes), puis un voyage à la fois. Un voyage a sept pas : le drapeau, les deux pays, les capitales, le temps, l'hymne, la famille, et le tableau (compare.js).
 * La carte (V.carte, familles.js) est un voyage comme les autres : son pas 0 montre le monde entier, puis un pas par famille.
 * Les voyages sont dans paires.js, les gestes dans gestes.js, les dessins dans dessins.js, les cartes dans terres.js et monde.js.
 * Gardé sur l'appareil : pays-v1 { faits: { 'nl-lu-0': 1 } } (un pas mené au bout ; joueurs.js en fait des points) ; pays-v1-journal { muet, paris }.
 * Tout est ouvert : on entre dans n'importe quel voyage, à n'importe quel pas. Le niveau (Joueurs.difficulte), jamais affiché, choisit les mots et le nombre d'étapes : 0 on montre, 1 on lit un peu, 2 on cherche les raisons. */
(function () {
  'use strict';
  var D = window.Dessins, G = window.Gestes, V = window.Voyages, S = window.Son, J = window.Joueurs, CLE = 'pays-v1', JOURNAL = 'pays-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function insec(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3})/g, '$1\u202f'); }
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits, jl = lire(JOURNAL), paris = jl.paris && typeof jl.paris === 'object' ? jl.paris : {}; S.muet = jl.muet === true;
  V.toutes().forEach(function (x) { for (var i = 0; i < x.pas.length; i++) if (lu && lu[x.id + '-' + i] === 1) memo.faits[x.id + '-' + i] = 1; });
  function journal() { ecrire(JOURNAL, { muet: S.muet, paris: paris }); }
  function tranche() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n === null || n === undefined ? 1 : n < 6.5 ? 0 : n < 9.5 ? 1 : 2; }
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'monde');      // the common style: letters, sizes and inks follow the age
  document.body.insertAdjacentHTML('afterbegin', D.defs());

  /* ---------- Zita parle ---------- */
  var humeur = '', dernier = '';
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.zita(h); } }
  function dit(t, h, plus) { t = insec(t); plus = plus ? insec(plus) : ''; $('#bulle').textContent = t; if (plus) { var b = document.createElement('b'); b.textContent = ' ' + plus; $('#bulle').appendChild(b); } dernier = t + ' ' + plus; visage(h || 'content'); S.dire(dernier + voixChoix()); }
  function ecrit(b) { return [].map.call(b.childNodes, function (n) { return n.nodeType === 3 ? n.textContent : n.nodeType !== 1 || /^svg$/i.test(n.nodeName) ? '' : ecrit(n); }).join(''); }      // le nom du bouton, sans les lettres dessinées dans son icône (« zzz », « kg »)
  function voixChoix() { var l = qsa('#outils .gros:not(.suite):not(:disabled)').map(function (b) { return ecrit(b); }), s = $('#outils .suite'); return l.length > 1 ? ' Au choix : ' + l.join(' ; ou : ') + '.' : s ? ' ' + s.textContent : ''; }
  $('#redire').onclick = function () { S.dire(dernier + voixChoix()); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.reglerMuet(!S.muet); journal(); boutonSon(); };

  /* ---------- l'accueil ---------- */
  function debut(x) { return x === V.carte ? 1 : 0; }
  function faits(x) { return x.pas.map(function (_, i) { return i; }).slice(debut(x)).filter(function (i) { return memo.faits[x.id + '-' + i]; }).length; }
  function points(x) { var n = x.pas.length - debut(x); return '<span class="timbres" role="img" aria-label="' + faits(x) + ' sur ' + n + '">' + x.pas.map(function (_, i) { return i < debut(x) ? '' : '<i' + (memo.faits[x.id + '-' + i] ? ' class="fait"' : '') + '></i>'; }).join('') + '</span>'; }
  function fini(x) { for (var i = debut(x); i < x.pas.length; i++) if (!memo.faits[x.id + '-' + i]) return false; return true; }
  function conseil() { var l = V.toutes(); return l.filter(function (x) { return !fini(x) && Object.keys(memo.faits).some(function (k) { return k.indexOf(x.id + '-') === 0; }); })[0] || l.filter(function (x) { return !fini(x); })[0] || null; }
  function accueil() {
    quitter(); document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#stand').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'Drapeaux jumeaux'; $('#pas').innerHTML = ''; if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    var ici = conseil(), K = V.carte, l = window.innerWidth > 900 ? 560 : 340, h = Math.round(l / 1.72); $('#accueil').innerHTML = '<button type="button" class="planete' + (K === ici ? ' ici' : '') + '" data-va="' + K.id + '"><svg viewBox="0 0 ' + l + ' ' + h + '" aria-hidden="true">' + V.monde(l, h) + '</svg><span class="dire"><b>' + insec(K.titre) + '</b><span class="rang" aria-hidden="true">' + K.familles.map(function (f) { return '<i style="background:' + f.f + '">' + D.vignette(f.k) + '</i>'; }).join('') + '</span>' + points(K) + '</span></button><div class="enigmes">' + V.liste.map(function (x) {
      return '<button type="button" class="enigme' + (x === ici ? ' ici' : '') + '" data-va="' + x.id + '"><span class="duo">' + D.vignette(x.a) + D.vignette(x.b) + '</span><b>' + insec(x.titre) + '</b>' + points(x) + '</button>';
    }).join('') + '</div>'; qsa('[data-va]').forEach(function (b) { b.onclick = function () { var x = V.un(b.dataset.va), i = 0; if (x !== K) while (i < x.pas.length - 1 && memo.faits[x.id + '-' + i]) i++; ouvrir(x.id, fini(x) ? 0 : i); }; });
    scrollTo(0, 0); dit(ici && !Object.keys(memo.faits).length ? 'Des drapeaux se ressemblent… Est-ce un hasard ? Regarde la carte du monde, ou choisis deux jumeaux, et viens voir ce qu’il y a derrière.' : ici ? 'Te revoilà ! On continue le voyage ?' : 'Tu as fait tous les voyages ! Refais celui que tu veux.');
  }
  $('#maison').onclick = accueil;

  /* ---------- un voyage ---------- */
  var x = null, niv = 1, ch = 0, k = 0, etapes = [], q = null, e = null, g = null, tour = 0, verrou = false, occupe = false, main = null, tire = null, passe = false;
  function quitter() { tour++; S.taire(); x = q = e = null; main = null; tire = null; occupe = verrou = false; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 15) : ms); }
  function mots(v) { if (typeof v === 'function') v = v({ paris: paris[x.id], niv: niv, faites: faits(x) }); return Array.isArray(v) ? v[Math.min(niv, v.length - 1)] : v; }
  // les mots d'une étape, choisis une fois pour le niveau ; les fonctions qui dessinent restent telles quelles
  var DESSINE = { scene: 1, poignee: 1, vers: 1, outil: 1 };
  function preparer(o) { if (!o || typeof o !== 'object') return o; if (Array.isArray(o)) return o.map(preparer); var r = {}, c; for (c in o) r[c] = DESSINE[c] ? o[c] : /^(dit|oui|non|mot|indice|encore|trouve|suite|q|qSerre|ouiSerre|indiceSerre|pose|question)$/.test(c) && (typeof o[c] === 'function' || Array.isArray(o[c]) && typeof o[c][0] === 'string' && c !== 'non') ? mots(o[c]) : preparer(o[c]); return r; }
  function ouvrir(id, pas) {
    var y = V.un(id); if (!y) return accueil(); quitter(); x = y; niv = tranche(); document.body.className = 'cahier e-stand n' + niv + (x === V.carte ? ' e-carte' : ''); document.body.dataset.ecran = id;
    $('#accueil').hidden = true; $('#accueil').innerHTML = '';      /* vidé : un drapeau caché garderait ses découpes, et l'Union Jack perdrait ses diagonales rouges */ $('#stand').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.titre); entrerPas(pas || 0);
  }
  function entrerPas(i) { tour++; S.taire(); ch = i; k = 0; etapes = x.pas[i].etapes.filter(function (z) { return (z.min || 0) <= niv && niv <= (z.max === undefined ? 9 : z.max); }); history.replaceState(null, '', '#' + x.id + '/' + (i + 1)); entrer(); scrollTo(0, 0); }
  function entrer() {
    q = preparer(etapes[k]); g = G[q.type]; e = {}; q.fait = Z.fait; main = null; tire = null; verrou = occupe = passe = false; g.init(q, e, niv); barre(); tout(); dit(q.dit, 'cherche', g.dit ? g.dit(q, e) : ''); $('#scene').dataset.type = q.type;
  }
  function barre() {
    var z = $('#pas'); z.innerHTML = x.pas.map(function (p, i) { return '<button type="button" data-pas="' + i + '" class="' + (i === ch ? 'ici' : '') + (memo.faits[x.id + '-' + i] ? ' fait' : '') + '"' + (i === ch ? ' aria-current="step"' : '') + ' aria-label="' + insec(p.nom) + '">' + (x.icone ? x.icone(i) : D.pas(i)) + '</button>'; }).join('');
    qsa('button', z).forEach(function (b) { b.onclick = function () { entrerPas(+b.dataset.pas); }; });
  }
  function taille() { var b = $('#scene').getBoundingClientRect(), w = Math.max(200, Math.round(b.width)), h = Math.max(150, Math.round(b.height)); return { w: w, h: h, large: w > h * 1.12, niv: niv }; }
  var T = taille.bind(null), dim = null;
  function scene() {
    if (!q) return; dim = T(); var z = $('#scene'), a = document.activeElement, f = a && z.contains(a) && a.closest ? a.closest('[data-g],[data-p],[data-z],[data-t]') : null, s = f && ['g', 'p', 'z', 't'].filter(function (c) { return f.dataset[c]; }).map(function (c) { return '[data-' + c + '="' + f.dataset[c] + '"]'; })[0];
    z.innerHTML = '<svg viewBox="0 0 ' + dim.w + ' ' + dim.h + '" role="group" aria-label="' + insec(x.titre) + '">' + g.dessin(q, e, dim) + '</svg>'; viser(); if (s && (s = z.querySelector(s))) s.focus({ preventScroll: true });
  }
  function viser() { $('#scene').classList.toggle('vise', !!main); qsa('#scene [data-p]').forEach(function (o) { o.classList.toggle('pris', o.dataset.p === main); }); qsa('#scene [data-z]').forEach(function (o) { o.setAttribute('tabindex', main ? 0 : -1); }); }
  function outils() {
    var z = $('#outils'); z.innerHTML = ''; z.className = '';
    if (passe) { var b = document.createElement('button'), der = k === etapes.length - 1; b.type = 'button'; b.className = 'gros suite'; b.textContent = insec(q.suite || 'La suite'); b.insertAdjacentHTML('beforeend', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h13M12.500 6l6 6l-6 6"/></svg>'); b.onclick = suite; z.appendChild(b); if (der) z.classList.add('fin'); if (der && x.pas[ch].va && V.un(x.pas[ch].va)) { var y = V.un(x.pas[ch].va), v = document.createElement('button'); v.type = 'button'; v.className = 'gros aller'; v.innerHTML = '<span class="duo">' + D.vignette(y.a) + D.vignette(y.b) + '</span><span>' + insec(x.pas[ch].mot || 'Leur voyage') + '</span>'; v.onclick = function () { if (passe) ouvrir(y.id, 0); }; z.appendChild(v); } return; }
    var l = g.boutons ? g.boutons(q, e) : []; if (!l.length) return; z.className = 'question' + (l.some(function (o) { return o.ico; }) ? ' images' : l.some(function (o) { return o.mot.length > 22; }) ? ' longues' : '');
    l.forEach(function (o) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros' + (o.pari ? ' pari' : '') + (o.off && o.pari === undefined ? ' faux' : '') + (o.bon ? ' bon' : ''); b.dataset.b = o.i; b.disabled = !!o.off; if (o.ico) b.innerHTML = '<svg viewBox="-34 -34 68 68" aria-hidden="true">' + D.I[o.ico]() + '</svg>'; b.appendChild(document.createElement('span')).textContent = insec(o.mot); b.onclick = function () { if (verrou || occupe || passe) return; g.presse(q, e, o.i, Z); if (!occupe) tout(); }; z.appendChild(b); });
  }
  function tout() { outils(); scene(); }
  var Z = {
    va: function (i) { entrerPas(i); }, fait: function (i) { return !!memo.faits[x.id + '-' + i]; },
    dit: function (t, plus) { outils(); dit(t, 'cherche', plus); }, bruit: function (n) { S.bruit(n); }, garder: function (cle, i) { if (cle) { paris[x.id] = i; journal(); } },
    resultat: function (juste, premier) { if (premier && J && J.resultat) try { J.resultat(!!juste); } catch (z) { /* sans joueur */ } },
    musique: function (f, avance, fin) { var ici = tour; if (!f) return S.musique(null); S.musique('sons/' + f, function (u) { if (ici !== tour) return; if (avance(u)) { Z.dit(q.question || q.oui); } scene(); }, function (r) { if (ici !== tour) return; fin(r); if (!passe) tout(); }); },
    fini: function (t) { if (passe) return; passe = true; outils(); dit(t, 'bravo'); if (k === etapes.length - 1) { var c = x.id + '-' + ch; if (!memo.faits[c]) { memo.faits[c] = 1; ecrire(CLE, memo); } S.bruit('timbre'); barre(); var b = $('#pas [data-pas="' + ch + '"]'); if (b) b.classList.add('tampon'); } },
    anime: function (ms, f, bout) { occupe = true; main = null; $('#outils').classList.add('occupe'); var ici = tour, t0 = 0, d = VITE ? 60 : CALME ? 1 : ms; requestAnimationFrame(function image(t) { if (ici !== tour) return; t0 = t0 || t; var u = Math.min(1, (t - t0) / d); f(u); scene(); if (u < 1) return requestAnimationFrame(image); occupe = false; bout(); tout(); }); }
  };
  function suite() { if (!passe) return; if (k < etapes.length - 1) { k++; tour++; S.taire(); return entrer(); } if (x === V.carte) return entrerPas(0); if (ch < x.pas.length - 1) return entrerPas(ch + 1); var i = V.liste.indexOf(x), y = V.liste[(i + 1) % V.liste.length]; ouvrir(y.id, 0); }

  /* ---------- la main : glisser, ou toucher puis toucher, ou le clavier ---------- */
  function point(ev) { var b = $('#scene').getBoundingClientRect(); return [(ev.clientX - b.left) * dim.w / b.width, (ev.clientY - b.top) * dim.h / b.height]; }
  function sous(X, Y) { var m = null, d = 1e9; qsa('#scene [data-z]').forEach(function (o) { var b = o.getBoundingClientRect(), dx = Math.max(b.left - X, 0, X - b.right), dy = Math.max(b.top - Y, 0, Y - b.bottom), c = Math.hypot(X - (b.left + b.width / 2), Y - (b.top + b.height / 2)); if (dx < 14 && dy < 14 && c < d) { d = c; m = o; } }); return m; }
  function poser(P, zn) { main = null; if (verrou || occupe || passe) return; g.lacher(q, e, P, zn, Z); if (!occupe) tout(); }
  var zs = $('#scene');
  zs.addEventListener('pointerdown', function (ev) {
    if (!q || occupe || ev.button > 0) return; var o = ev.target.closest('[data-t],[data-p]'), d = point(ev); if (!o) return; if (passe && !o.dataset.t) return;
    if (passe && q.type !== 'superposer') return; ev.preventDefault(); try { zs.setPointerCapture(ev.pointerId); } catch (z) { /* rien */ }
    tire = { id: ev.pointerId, o: o, t: o.dataset.t, p: o.dataset.p, x: d[0], y: d[1], cx: ev.clientX, cy: ev.clientY, bouge: false };
  });
  zs.addEventListener('pointermove', function (ev) {
    if (!tire || ev.pointerId !== tire.id) return; var d = point(ev); if (!tire.bouge && Math.hypot(d[0] - tire.x, d[1] - tire.y) < 7) return; tire.bouge = true;
    if (tire.t) { g.tire(q, e, tire.t, d[0], d[1], dim, Z, false); if (!occupe) scene(); return; }
    if (!tire.o.isConnected) return; tire.o.classList.add('vole'); tire.o.setAttribute('transform', 'translate(' + (+tire.o.dataset.x + d[0] - tire.x) + ' ' + (+tire.o.dataset.y + d[1] - tire.y) + ')'); $('#scene').classList.add('vise'); var s = sous(ev.clientX, ev.clientY); qsa('#scene [data-z]').forEach(function (o) { o.classList.toggle('sur', o === s); });
  });
  function lacher(ev) {
    if (!tire || ev.pointerId !== tire.id) return; var a = tire, s; tire = null; if (a.t) { if (a.bouge) { var d = point(ev); g.tire(q, e, a.t, d[0], d[1], dim, Z, true); } if (!occupe) tout(); return; }
    if (ev.type === 'pointercancel') return scene(); if (!a.bouge) { main = main === a.p ? null : a.p; viser(); if (main) S.bruit('pose'); return; } s = sous(ev.clientX, ev.clientY); if (s) poser(a.p, s.dataset.z); else { main = null; scene(); }
  }
  zs.addEventListener('pointerup', lacher); zs.addEventListener('pointercancel', lacher);
  zs.addEventListener('click', function (ev) {
    if (!q || occupe) return; if (main && !passe) { var s = ev.target.closest('[data-p]') ? null : sous(ev.clientX, ev.clientY); if (s) return poser(main, s.dataset.z); }
    var o = ev.target.closest('[data-g]'); if (o && (!passe || q.type === 'hymne')) { g.touche(q, e, o.dataset.g, Z); if (!occupe) tout(); }
  });
  zs.addEventListener('keydown', function (ev) {
    if (!q || occupe) return; var o = ev.target.closest('[data-g],[data-p],[data-z],[data-t]'); if (!o) return; var h = ev.key, f = { ArrowRight: 1, ArrowUp: 1, ArrowLeft: -1, ArrowDown: -1 }[h];
    if (o.dataset.t) { if (!f) return; ev.preventDefault(); if (q.type === 'temps') f = -f; g.pas(q, e, o.dataset.t, f, Z); if (!occupe) tout(); return; } if (h !== 'Enter' && h !== ' ') return; ev.preventDefault(); if (passe && q.type !== 'hymne') return;
    if (o.dataset.g) { g.touche(q, e, o.dataset.g, Z); if (!occupe) tout(); } else if (o.dataset.p) { main = main === o.dataset.p ? null : o.dataset.p; viser(); } else if (main) poser(main, o.dataset.z);
  });
  var attente = 0; function mesurer() { clearTimeout(attente); attente = setTimeout(function () { if (q && !tire && !occupe) { var t = T(); if (!dim || t.w !== dim.w || t.h !== dim.h) scene(); } }, 60); } window.addEventListener('resize', mesurer); if (window.ResizeObserver) new ResizeObserver(mesurer).observe(zs);

  window.Pays = { ouvrir: ouvrir, accueil: accueil, etat: function () { return { id: x && x.id, ch: ch, k: k, n: etapes.length, type: q && q.type, passe: passe, occupe: occupe, main: main, e: e, faits: memo.faits, niv: niv }; }, coup: function () { return q && !passe ? g.coup(q, e, dim) : null; }, travers: function () { return q && !passe && g.travers ? g.travers(q, e, dim) : null; }, but: function (nom, v) { return q.poignee ? q.poignee(dim, v).slice(0, 2) : nom === 'combien' ? [34 + v * (dim.w - 68), dim.h - 24] : null; } };
  var m = /^#([a-z-]+)(?:\/(\d))?$/.exec(location.hash); if (m && V.un(m[1])) ouvrir(m[1], Math.min(V.un(m[1]).pas.length - 1, Math.max(0, (+m[2] || 1) - 1))); else accueil();
})();
