/* Le labo des sons : l'accueil et la table d'expérience. Les fiches sont dans experiences.js, les calculs dans physique.js, les sons dans son.js, les dessins dans dessins.js.
 * Gardé sur l'appareil : sons-v1 { faits: { expérience: 1 } } (joueurs.js en fait des points) ; sons-v1-journal { muet }.
 * Tout est ouvert, rien n'est à finir avant. Ce que dit Écho est toujours écrit dans sa bulle : la bulle et la voix sont le même texte. */
(function () {
  'use strict';
  var P = window.Physique, D = window.Dessins, S = window.Son, X = window.Experiences, CLE = 'sons-v1', JOURNAL = 'sons-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits; X.liste.forEach(function (x) { if (lu && lu[x.id] === 1) memo.faits[x.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  function insec(t) { return t.replace(/ ([?!:;»×])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})/g, '$1\u202f$2'); }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and paper follow the age

  /* ---------- Écho parle ---------- */
  var dernier = '', humeur = '';
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.echo(h); } }
  function dit(t, h) { dernier = t; $('#bulle').textContent = insec(t); visage(h || 'content'); S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) { S.taire(); S.silence(); } else S.ouvrir(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- l'accueil ---------- */
  function accueil() {
    quitter(); var fait = Object.keys(memo.faits).length, suite = X.liste.filter(function (x) { return !memo.faits[x.id]; })[0]; document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#labo').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'Le labo des sons'; $('#points').innerHTML = '';
    if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    $('#accueil').innerHTML = X.ST.map(function (nom, i) { return '<div class="partie" style="--ton:' + D.TONS[i] + '"><h2><i>' + (i + 1) + '</i>' + nom + '</h2><div class="cartes">' + X.liste.filter(function (x) { return x.st === i; }).map(function (x) { return '<button type="button" class="carte' + (x === suite ? ' ici' : '') + (memo.faits[x.id] ? ' faite' : '') + '" data-va="' + x.id + '">' + D.icone(x.id) + '<b>' + insec(x.titre) + '</b>' + (memo.faits[x.id] ? '<span class="etoile" role="img" aria-label="Réussie"></span>' : '') + '</button>'; }).join('') + '</div></div>'; }).join('');
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; }); scrollTo(0, 0);
    dit(!suite ? 'Tu as fait toutes les expériences ! Choisis celle que tu veux refaire.' : fait ? 'Te revoilà ! La carte qui brille est la suivante, mais tu peux choisir celle que tu veux.' : 'Bonjour, je suis Écho ! Avec moi, tu vas toucher les sons et les voir. Choisis une carte : celle qui brille est la plus simple.');
  }
  $('#maison').onclick = accueil;

  /* ---------- une expérience ---------- */
  var x = null, e = null, k = 0, tour = 0, verrou = false, autre = false, stable = 0, dernierSon = 0, reste = 0, prise = null, fige = false;
  function quitter() { tour++; clearTimeout(stable); clearTimeout(reste); S.taire(); S.silence(); x = null; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  function temps() { return performance.now() / 1000; }
  var Z = {
    S: S, dire: function (t) { dit(t, 'ecoute'); }, vibrer: function (propre) { autre = propre === false; if (!autre) e.t0 = temps(); },
    sonner: function () { autre = false; e.t = temps(); if (!e.tenu || !S.sonne()) e.t0 = e.t; e.tenu = true; x.son(e, S); }, gagnant: function () { return !!etape() && !!etape().si && !!etape().si(e); },
    monter: function (cents) { S.suite(cents.concat(1200).map(function (c, i) { return [P.sonCorde(P.note(c)), i * 0.3]; }), 0.9); Z.vibrer(); }
  };
  function etape() { return x && x.etapes[k]; }
  function ouvrir(id) {
    var y = X.liste.filter(function (q) { return q.id === id; })[0]; if (!y) return accueil(); quitter(); x = y; e = x.init(); k = 0; verrou = false; document.body.className = 'cahier e-labo'; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', D.TONS[x.st]);
    $('#accueil').hidden = true; $('#labo').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.titre); history.replaceState(null, '', '#' + id); if (etape().debut) etape().debut(e); tout(); scrollTo(0, 0); dit(etape().dit, etape().choix ? 'ecoute' : 'content');
  }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, x.etapes.length) + ' sur ' + x.etapes.length); z.innerHTML = x.etapes.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function scene() {
    var z = $('#scene'), a = document.activeElement, f = a && z.contains(a) && a.dataset.g; z.innerHTML = '<svg viewBox="0 0 360 220" role="group" aria-label="' + x.titre + '">' + x.scene(e) + '</svg>'; if (f) { f = z.querySelector('[data-g="' + f + '"]'); if (f) f.focus({ preventScroll: true }); }
  }
  function mesure() { $('#lire').textContent = insec(x.lire(e)); $('#lire').hidden = !$('#lire').textContent; $('#onde').setAttribute('aria-label', 'L’onde du son : ' + (x.lire(e) || 'aucun son')); }
  function outils() {
    var z = $('#outils'), c = etape() && etape().choix; z.innerHTML = ''; z.className = c ? 'question' : '';
    if (c) { var o = c.map(function (_, i) { return i; }); if (!etape().fixe) for (var i = o.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), w = o[i]; o[i] = o[j]; o[j] = w; } o.forEach(function (n) { var b = bouton(c[n], 'reponse', function () { repondre(n, b); }); b.dataset.n = n; z.appendChild(b); }); return; }
    var rang = document.createElement('div'); rang.className = 'rang';
    (x.outils ? x.outils(e) : []).forEach(function (q) {
      if (q.k) {
        var l = document.createElement('label'); l.className = 'curseur'; l.innerHTML = '<span>' + q.nom + '</span><small>' + q.bouts[0] + '</small><input type="range" data-k="' + q.k + '" min="' + q.min + '" max="' + q.max + '" step="' + q.pas + '"><small>' + q.bouts[1] + '</small>'; var r = l.querySelector('input'); r.value = e[q.k]; r.setAttribute('aria-label', q.nom);
        r.oninput = function () { if (verrou) return; e[q.k] = +r.value; scene(); mesure(); fige = false; if (x.sonne) sonnerVite(); plusTard(); };
        r.onchange = function () { if (!verrou && !x.sonne && x.lacher !== false && /^(cm|crans)$/.test(q.k)) { Z.sonner(); plusTard(); } }; z.appendChild(l);
      } else { var b = bouton(q.nom, q.cl || '', function () { if (verrou) return; q.f(e, Z); agir(); }); if (q.gris) b.disabled = true; rang.appendChild(b); }
    }); if (rang.firstChild) z.appendChild(rang);
  }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + cl; b.textContent = insec(t); b.onclick = f; return b; }
  function sonnerVite() { clearTimeout(reste); var n = performance.now(), d = 70 - (n - dernierSon); if (d <= 0) { dernierSon = n; Z.sonner(); mesure(); } else reste = setTimeout(sonnerVite, d); }
  function tout() { scene(); outils(); mesure(); points(); }
  function plusTard() { clearTimeout(stable); var ici = tour; stable = setTimeout(function () { if (ici === tour) verifier(); }, VITE ? 90 : 550); }      // on attend que le doigt se pose : passer sur la bonne réponse ne suffit pas
  function agir() { if (!x) return; scene(); outils(); mesure(); if (x.stable) plusTard(); else verifier(); }
  function verifier() { if (verrou || !etape() || !etape().si || !etape().si(e)) return; suivre(); }
  function repondre(n, b) {
    if (verrou) return; var q = etape(); if (n === (q.fixe ? q.bon : 0)) { b.classList.add('bon'); qsa('#outils .gros').forEach(function (y) { y.disabled = true; }); suivre(); return; }
    b.classList.add('faux'); b.disabled = true; dit(q.non, 'ecoute');
  }
  function suivre() {
    var oui = etape().oui || 'Oui !'; verrou = true; k++; points(); visage('bravo');
    if (k < x.etapes.length) { if (etape().choix || etape().debut) apres(750, function () { avancer(oui); }); else avancer(oui); return; }
    memo.faits[x.id] = 1; garder(CLE, memo); dit(oui, 'bravo'); apres(Math.max(1600, 900 + oui.length * 75), fin);
  }
  function avancer(oui) { verrou = false; if (etape().debut) etape().debut(e); if (etape().choix || etape().debut) tout(); dit(oui + ' ' + etape().dit, etape().choix ? 'ecoute' : 'bravo'); }
  function fin() {
    var i = X.liste.indexOf(x), suite = X.liste[i + 1], F = $('#feuille'), y = x; F.hidden = false;
    F.innerHTML = '<div class="carton"><div class="haut">' + D.echo('bravo') + '<h2>Tu as trouvé !</h2></div><p class="idee">' + insec(x.idee) + '</p><p class="loin" hidden>' + insec(x.loin) + '</p><div class="rang" id="fbs"></div><div class="liens">' + x.liens.map(function (l) { return '<a href="' + l[0] + '">' + l[1] + '</a>'; }).join('') + '</div></div>';
    var z = $('#fbs'), a = bouton(suite ? 'Continuer' : 'Le labo', 'un', function () { if (suite) ouvrir(suite.id); else accueil(); }), b = bouton('Plus loin', '', function () { $('.loin').hidden = false; b.hidden = true; dernier = y.loin; S.dire(y.loin); }), c = bouton('Encore', '', function () { ouvrir(y.id); }), r = bouton('Réécouter', '', function () { S.dire(dernier); }); a.id = 'suite'; b.id = 'plusloin'; c.id = 'encore'; [a, b, c, r].forEach(function (q) { z.appendChild(q); }); a.focus({ preventScroll: true });
    var t = 'Tu as trouvé ! ' + x.idee + ' Touche Continuer' + (suite ? '.' : ', ou choisis une autre carte.'); dernier = t; S.suite([[P.sonCorde(P.note(0)), 0], [P.sonCorde(P.note(400)), 0.13], [P.sonCorde(P.note(700)), 0.26], [P.sonCorde(P.note(1200)), 0.39]], 0.6); S.dire(t);
  }

  /* ---------- les gestes dans le dessin ---------- */
  var zone = $('#scene'); function ou(ev) { var s = zone.firstChild.getBoundingClientRect(), q = Math.min(s.width / 360, s.height / 220); return [(ev.clientX - s.left - (s.width - 360 * q) / 2) / q, (ev.clientY - s.top - (s.height - 220 * q) / 2) / q]; }
  zone.addEventListener('pointerdown', function (ev) { var g = ev.target.closest('[data-g]'); if (!g || !x || verrou) return; if (x.tirer && x.tirer[g.dataset.g]) { prise = { g: g.dataset.g, x: ev.clientX, y: ev.clientY, va: false }; ev.preventDefault(); } });
  window.addEventListener('pointermove', function (ev) { if (!prise || !x) return; if (!prise.va && Math.hypot(ev.clientX - prise.x, ev.clientY - prise.y) < 8) return; prise.va = true; var p = ou(ev); x.tirer[prise.g](e, p[0], p[1]); scene(); mesure(); var r = $('#outils input'); if (r) r.value = e[r.dataset.k]; });
  window.addEventListener('pointerup', function () { var p = prise; prise = null; if (p && p.va && x) { fige = true; setTimeout(function () { fige = false; }, 60); Z.sonner(); agir(); } }); window.addEventListener('pointercancel', function () { prise = null; });
  function toucher(g) { if (!x || verrou || !x.toucher || !x.toucher[g.dataset.g]) return; x.toucher[g.dataset.g](e, Z); agir(); }
  zone.addEventListener('click', function (ev) { if (fige) return; var g = ev.target.closest('[data-g]'); if (g) toucher(g); });
  zone.addEventListener('keydown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); toucher(g); } });

  /* ---------- l'onde, dessinée avec les mêmes nombres que le son ---------- */
  var toile = $('#onde'), c2 = toile.getContext('2d');
  function tracer(q, l, h, phase) {
    var m = h / 2, a = m * 0.84 * (q.force === undefined ? 1 : q.force), i, t, y, pas = 1.5, pic = 0, val = q.f || function (t) { return P.valeur(q.p, t); }; c2.strokeStyle = q.c; c2.lineWidth = q.fantome ? 2.5 : 3.5; c2.setLineDash(q.fantome ? [7, 7] : []); c2.lineJoin = 'round'; c2.beginPath();
    if (q.env) { for (i = 0; i <= l; i += pas) { t = x.fenetre * i / l + phase; y = a * q.env(t) * Math.sin(i * 0.9); c2[i ? 'lineTo' : 'moveTo'](i, m - y); } c2.lineWidth = 1.4; c2.globalAlpha = 0.6; c2.stroke(); c2.globalAlpha = 1; c2.lineWidth = 3.5; [1, -1].forEach(function (s) { c2.beginPath(); for (i = 0; i <= l; i += pas) c2[i ? 'lineTo' : 'moveTo'](i, m - s * a * q.env(x.fenetre * i / l + phase)); c2.stroke(); }); return; }
    if (q.p) { var T = 1 / q.p[0][0]; for (i = 0; i < 120; i++) pic = Math.max(pic, Math.abs(val(T * i / 120))); } else pic = 1.1; for (i = 0; i <= l; i += pas) { y = a * val(x.fenetre * i / l + phase) / (pic || 1); c2[i ? 'lineTo' : 'moveTo'](i, m - y); } c2.stroke();
  }
  function onde(t) {
    var l = toile.clientWidth, h = toile.clientHeight, d = Math.min(2, window.devicePixelRatio || 1), i; if (!l) return; if (toile.width !== Math.round(l * d) || toile.height !== Math.round(h * d)) { toile.width = Math.round(l * d); toile.height = Math.round(h * d); } c2.setTransform(d, 0, 0, d, 0, 0); c2.clearRect(0, 0, l, h);
    c2.setLineDash([]); c2.strokeStyle = 'rgba(142,255,216,.13)'; c2.lineWidth = 1; c2.beginPath(); for (i = 1; i < 12; i++) { c2.moveTo(l * i / 12, 0); c2.lineTo(l * i / 12, h); } c2.moveTo(0, h / 2); c2.lineTo(l, h / 2); c2.stroke();
    var vit = S.sonne() && !autre, phase = vit && !CALME ? (t - (e.t0 || t)) * x.fenetre * (x.fenetre >= 0.6 ? 1 / x.fenetre * 0.5 : 0.3) : 0; c2.globalAlpha = 1; x.couches(e).forEach(function (q) { tracer(q, l, h, phase); });
  }
  function image() {
    requestAnimationFrame(image); if (!x || document.hidden) return; var t = temps(); e.son = S.sonne() && !autre; if (!e.son) e.tenu = false; onde(t); if (x.bouge && !(CALME && x.id !== 'douze')) { var s = zone.firstChild; if (s) x.bouge(s, e, t); }
  }
  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!x || x.id !== i)) ouvrir(i); }); window.Labo = { ouvrir: ouvrir, accueil: accueil, etat: function () { return { id: x && x.id, k: k, n: x && x.etapes.length, e: e, verrou: verrou, faits: memo.faits, fin: !$('#feuille').hidden }; }, S: S };
  if (X.liste.some(function (q) { return q.id === location.hash.slice(1); })) ouvrir(location.hash.slice(1)); else accueil(); image();
})();
