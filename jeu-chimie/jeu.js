/* Le labo de la matière : le grand zoom (zoom.js) et la table d'expérience. Les fiches sont dans experiences.js, les calculs dans monde.js, les dessins dans dessins.js.
 * Gardé sur l'appareil : chimie-v1 { faits: { expérience: 1 } } (joueurs.js en fait des points) ; chimie-v1-journal { muet }.
 * Tout est ouvert, rien n'est à finir avant. La bulle de Fiole et la voix sont le même texte. */
(function () {
  'use strict';
  var D = window.Dessins, V = window.Voix, X = window.Experiences, M = window.Monde, Q = window.Zoom, E = Q.ETAGES, CLE = 'chimie-v1', JOURNAL = 'chimie-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); }, NOM = 'Le labo de la matière';
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits; X.liste.forEach(function (x) { if (lu && lu[x.id] === 1) memo.faits[x.id] = 1; }); V.muet = lire(JOURNAL).muet === true;
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})/g, '$1\u202f$2'); }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and paper follow the age

  /* ---------- Fiole parle ---------- */
  var dernier = '', humeur = '';
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.fiole(h); } }
  function dit(t, h, c) { dernier = t + (c ? ' ' + c.map(function (q, i) { return (i && i === c.length - 1 ? 'Ou bien : ' : '') + q + '.'; }).join(' ') : ''); $('#bulle').textContent = insec(t); visage(h || 'content'); V.dire(dernier); }      // les réponses proposées sont lues aussi, dans l'ordre de l'écran
  $('#redire').onclick = function () { V.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', V.muet); $('#son').setAttribute('aria-label', V.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { V.muet = !V.muet; if (V.muet) V.taire(); garder(JOURNAL, { muet: V.muet }); boutonSon(); };
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + cl; b.textContent = insec(t); b.onclick = f; return b; }

  /* ---------- le grand zoom ---------- */
  var zone = $('#zoom'), zoom = new Q.Zoom(zone), etage = -1, vol = 0, glisse = null, doigts = {}, tourZoom = 0;
  function suivante() { return X.liste.filter(function (x) { return !memo.faits[x.id]; })[0]; }
  function rangEtage(id) { return E.map(function (q) { return q.id; }).indexOf(id); }
  zoom.change = function (z, w) {
    var i = Math.round(z), g = Q.regle(w); $('#niveau').value = z; $('#regle b').textContent = insec(g.dit); $('#regle i').style.width = (g.part * petit).toFixed(1) + 'px'; var lieu = z > 2.15 && z < 2.8 ? 'De la glace, encore de la glace…' : z > 5.12 && z < 5.86 ? 'Le nuage, et presque rien d’autre…' : ''; $('#noyau').hidden = !lieu; $('#noyau').textContent = lieu;
    $('#avant').disabled = z < 0.02; $('#apres').disabled = z > E.length - 1.02; if (i !== etage) { etage = i; $('#nom').innerHTML = '<b>' + insec(E[i].nom) + '</b><span>' + insec(E[i].mot) + '</span>'; $('#niveau').setAttribute('aria-valuetext', E[i].nom + ', ' + E[i].mot); cartes(); }
  };
  var petit = 300; function cadrer() { if (document.body.className !== 'e-zoom') return; petit = zoom.cadre(); zoom.poser(zoom.z()); }
  window.addEventListener('resize', cadrer);
  function cartes() {
    var n = suivante(), z = $('#cartes'); z.innerHTML = '';
    X.liste.filter(function (x) { return x.etage === E[etage].id; }).forEach(function (x) { var b = document.createElement('button'), f = memo.faits[x.id]; b.type = 'button'; b.className = 'carte' + (x === n ? ' ici' : '') + (f ? ' faite' : ''); b.dataset.va = x.id; b.innerHTML = D.icone(x.id) + '<b>' + insec(x.titre) + '</b>' + (f ? '<span class="etoile" role="img" aria-label="Réussie"></span>' : ''); b.onclick = function () { ouvrir(x.id); }; z.appendChild(b); });
  }
  function voler(but, fin, ms) {
    var ici = ++tourZoom, de = zoom.z(), t0 = 0; but = Math.max(0, Math.min(E.length - 1, but)); ms = ms || Math.min(4200, 650 + Math.abs(but - de) * 650); cancelAnimationFrame(vol);
    if (VITE || CALME) { zoom.poser(but); if (fin) fin(); return; }
    function pas(t) { if (ici !== tourZoom) return; t0 = t0 || t; var f = Math.min(1, (t - t0) / ms), g = f < 0.5 ? 2 * f * f : 1 - 2 * (1 - f) * (1 - f); zoom.poser(de + (but - de) * g); if (f < 1) vol = requestAnimationFrame(pas); else if (fin) fin(); } vol = requestAnimationFrame(pas);
  }
  function arriver(i) { voler(i, function () { dit(E[i].dit); }); }
  function poserEtage(sens) { var z = zoom.z(), i = sens > 0 ? Math.ceil(z - 0.12) : sens < 0 ? Math.floor(z + 0.12) : Math.round(z); arriver(Math.max(0, Math.min(E.length - 1, i))); }
  $('#avant').onclick = function () { arriver(Math.max(0, Math.ceil(zoom.z() - 0.02) - 1)); }; $('#apres').onclick = function () { arriver(Math.min(E.length - 1, Math.floor(zoom.z() + 0.02) + 1)); };
  $('#niveau').oninput = function () { tourZoom++; zoom.poser(+this.value); }; $('#niveau').onchange = function () { poserEtage(0); };
  $('#niveau').addEventListener('keydown', function (ev) { var s = { ArrowRight: 1, ArrowUp: 1, PageUp: 1, ArrowLeft: -1, ArrowDown: -1, PageDown: -1 }[ev.key]; if (s) { ev.preventDefault(); $(s > 0 ? '#apres' : '#avant').click(); } });
  function ecartDoigts() { var l = Object.keys(doigts).map(function (k) { return doigts[k]; }); return l.length > 1 ? Math.hypot(l[0].x - l[1].x, l[0].y - l[1].y) : 0; }
  zone.addEventListener('pointerdown', function (ev) { if (ev.button) return; doigts[ev.pointerId] = { x: ev.clientX, y: ev.clientY }; tourZoom++; V.taire(); try { zone.setPointerCapture(ev.pointerId); } catch (e) { /* doigt déjà levé */ } glisse = { y: ev.clientY, z: zoom.z(), bouge: glisse ? true : false, sens: 0, pince: ecartDoigts() }; });
  zone.addEventListener('pointermove', function (ev) {
    if (!glisse || !doigts[ev.pointerId]) return; doigts[ev.pointerId] = { x: ev.clientX, y: ev.clientY }; var d = ecartDoigts(), nz, z = zoom.z();
    if (d && glisse.pince) nz = glisse.z + Math.log(d / glisse.pince) * 0.9; else { if (!glisse.bouge && Math.abs(ev.clientY - glisse.y) < 8) return; nz = glisse.z + (glisse.y - ev.clientY) / Math.max(150, zone.clientHeight * 0.55); } glisse.bouge = true; if (Math.abs(nz - z) > 0.004) glisse.sens = nz > z ? 1 : -1; zoom.poser(nz);
  });
  function lever(ev) { if (!doigts[ev.pointerId]) return; delete doigts[ev.pointerId]; var q = glisse; if (!q) return; if (Object.keys(doigts).length) { var k = Object.keys(doigts)[0]; glisse = { y: doigts[k].y, z: zoom.z(), bouge: true, sens: q.sens, pince: 0 }; return; } glisse = null; if (q.bouge) poserEtage(q.sens); else if (ev.type === 'pointerup') $('#apres').click(); }
  zone.addEventListener('pointerup', lever); zone.addEventListener('pointercancel', lever);
  var roue = 0; zone.addEventListener('wheel', function (ev) { ev.preventDefault(); tourZoom++; var s = ev.deltaY < 0 ? 1 : -1; zoom.poser(zoom.z() + s * Math.min(0.16, Math.abs(ev.deltaY) / 700)); clearTimeout(roue); roue = setTimeout(function () { if (!x) poserEtage(s); }, 260); }, { passive: false });

  function accueil(ou) {
    quitter(); var n = suivante(), fait = Object.keys(memo.faits).length, vers = typeof ou === 'string' ? rangEtage(ou) : n ? rangEtage(n.etage) : 0; document.body.className = 'cahier e-zoom'; document.body.dataset.ecran = 'accueil'; $('#labo').hidden = true; $('#voyage').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = NOM; $('#points').innerHTML = '';
    if (location.hash) history.replaceState(null, '', location.pathname + location.search); etage = -1; petit = zoom.cadre(); zoom.poser(vers); scrollTo(0, 0);
    dit(!n ? 'Tu as fait toutes les expériences ! Promène-toi dans le grand zoom, et refais celle que tu veux.' : fait ? 'Te revoilà ! Tire l’image vers le haut pour entrer dans la matière, ou choisis une expérience.' : 'Bonjour, je suis Fiole ! Tire l’image vers le haut : on entre dans le verre, jusqu’aux atomes. Ou touche la carte qui brille !');
  }
  $('#maison').onclick = function () { accueil(x ? x.etage : ''); };

  /* ---------- une expérience ---------- */
  var x = null, e = null, k = 0, tour = 0, verrou = false, stable = 0, prise = null, fige = false, graine = 0, table = $('#scene');
  function quitter() { verrou = false; tour++; tourZoom++; clearTimeout(stable); V.taire(); x = null; prise = null; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  var Z = { dire: function (t) { dit(t, 'ecoute'); }, clic: function () { V.clic(); } };
  function etape() { return x && x.etapes[k]; }
  function texte(v) { return X.texte(v, e); }
  var rangs = {}; function ordre(i) { var q = x.etapes[i]; if (!q || !q.choix) return null; if (!rangs[i]) { rangs[i] = q.choix.map(function (_, n) { return n; }); if (!q.libre) rangs[i] = M.melanger(rangs[i], Math.random); } return rangs[i]; }
  function lues(i) { var o = ordre(i); return o && o.map(function (n) { return x.etapes[i].choix[n]; }); }
  function ouvrir(id) {
    var y = X.liste.filter(function (q) { return q.id === id; })[0]; if (!y) return accueil(); quitter(); x = y; graine = VITE ? 7 : Math.floor(Math.random() * 1e9); e = x.init(M.alea(graine)); k = 0; rangs = {}; verrou = false; document.body.className = 'cahier e-labo'; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', D.TONS[rangEtage(x.etage)]);
    $('#voyage').hidden = true; $('#labo').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.titre); history.replaceState(null, '', '#' + id); if (etape().debut) etape().debut(e); tout(); scrollTo(0, 0); dit(texte(etape().dit), etape().choix ? 'ecoute' : 'content', lues(0));
  }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, x.etapes.length) + ' sur ' + x.etapes.length); z.innerHTML = x.etapes.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function scene() { var a = document.activeElement, f = a && table.contains(a) && a.dataset.g; table.innerHTML = '<svg viewBox="0 0 360 300" role="group" aria-label="' + x.titre + '">' + x.scene(e) + '</svg>'; if (f) { f = table.querySelector('[data-g="' + f + '"]'); if (f) f.focus({ preventScroll: true }); } if (x.tirer) qsa('[data-g]', table).forEach(function (q) { if (x.tirer.test(q.dataset.g)) q.style.touchAction = 'none'; }); if (x.bouge) x.bouge(table.firstChild, e, 0); }
  function mesure() { var t = x.lire ? x.lire(e) : ''; $('#lire').textContent = insec(t); $('#lire').hidden = !t; }
  function outils() {
    var z = $('#outils'), q = etape(), c = q && q.choix, a = document.activeElement, tenu = a && z.contains(a) && a.dataset.b; z.innerHTML = ''; z.className = c ? 'question' : '';
    if (c) { ordre(k).forEach(function (n) { var b = bouton(c[n], 'reponse', function () { repondre(n, b); }); b.dataset.n = n; z.appendChild(b); }); return; }
    var rang = document.createElement('div'); rang.className = 'rang';
    (x.outils ? x.outils(e) : []).forEach(function (q) {
      if (q.k) { var l = document.createElement('label'); l.className = 'curseur'; l.innerHTML = '<span>' + insec(q.nom) + '</span><small>' + q.bouts[0] + '</small><input type="range" data-k="' + q.k + '" min="' + q.min + '" max="' + q.max + '" step="' + q.pas + '"><small>' + q.bouts[1] + '</small>'; var r = l.querySelector('input'); r.value = e[q.k]; r.setAttribute('aria-label', q.nom); r.oninput = function () { if (verrou) return; e[q.k] = +r.value; scene(); mesure(); plusTard(); }; z.appendChild(l); }
      else if (q.compte) rang.appendChild(compteur(q));
      else { var b = bouton(q.nom, q.cl || '', function () { if (verrou) return; q.f(e, Z); agir(); }); b.dataset.b = q.nom; if (q.dit) b.setAttribute('aria-label', q.dit); if (q.gris) b.disabled = true; rang.appendChild(b); }
    }); if (rang.firstChild) z.appendChild(rang); if (tenu) { a = qsa('[data-b]', z).filter(function (b) { return b.dataset.b === tenu && !b.disabled; })[0]; if (a) a.focus({ preventScroll: true }); }
  }
  function compteur(q) { var d = document.createElement('div'); d.className = 'compteur ' + (q.cl || ''); d.innerHTML = '<span><b>' + e[q.compte] + '</b><small>' + q.nom.replace(/(\d)/g, '<sub>$1</sub>') + '</small></span>'; [-1, 1].forEach(function (s) { var b = bouton(s < 0 ? '−' : '+', '', function () { if (verrou) return; e[q.compte] = Math.max(q.min, Math.min(q.max, e[q.compte] + s)); V.clic(); agir(); }); b.dataset.b = q.compte + (s < 0 ? '-' : '+'); b.setAttribute('aria-label', (s < 0 ? 'Enlever : ' : 'Ajouter : ') + (q.dit || q.nom)); b.disabled = e[q.compte] === (s < 0 ? q.min : q.max); if (s < 0) d.insertBefore(b, d.firstChild); else d.appendChild(b); }); return d; }
  function tout() { scene(); outils(); mesure(); points(); }
  function plusTard() { clearTimeout(stable); var ici = tour; stable = setTimeout(function () { if (ici === tour) verifier(); }, VITE ? 60 : 550); }      // on attend que le doigt se pose : passer sur la bonne place ne suffit pas
  function agir() { if (!x) return; scene(); outils(); mesure(); if (x.stable) plusTard(); else verifier(); }
  function verifier() { if (verrou || !etape() || !etape().si || !etape().si(e)) return; suivre(); }
  function repondre(n, b) {
    if (verrou) return; var q = etape(); if (q.libre || n === 0) { b.classList.add('bon'); qsa('#outils .gros').forEach(function (y) { y.disabled = true; }); suivre(n); return; }
    b.classList.add('faux'); b.disabled = true; dit(q.non, 'ecoute');
  }
  function suivre(n) {
    var q = etape(), oui = q.libre ? q.oui[n] : texte(q.oui); verrou = true; if (q.fait) { q.fait(e, n); scene(); } k++; points(); visage('bravo');
    if (k < x.etapes.length) { var p = etape(); dit((oui ? oui + ' ' : '') + texte(p.dit), p.choix ? 'ecoute' : 'bravo', lues(k)); if (p.choix || p.debut || q.choix) apres(900, function () { verrou = false; if (p.debut) p.debut(e); tout(); }); else verrou = false; return; }      // la suite est dite tout de suite ; l'image change un instant après, pour laisser voir ce qu'on vient de réussir
    memo.faits[x.id] = 1; garder(CLE, memo); dit(oui, 'bravo'); apres(Math.max(1700, 1000 + oui.length * 75), fin);
  }
  function fin() {
    var suite = X.liste[X.liste.indexOf(x) + 1], F = $('#feuille'), y = x; F.hidden = false;
    F.innerHTML = '<div class="carton"><div class="haut">' + D.fiole('bravo') + '<h2>Tu as trouvé !</h2></div><p class="idee">' + insec(x.idee) + '</p><p class="loin" hidden>' + insec(x.loin) + '</p><div class="rang" id="fbs"></div><div class="liens">' + x.liens.map(function (l) { return '<a href="' + l[0] + '">' + insec(l[1]) + '</a>'; }).join('') + '</div></div>';
    var z = $('#fbs'), a = bouton(suite ? 'Continuer' : 'Le grand zoom', 'un', function () { if (suite) voyager(suite); else accueil('objet'); }), b = bouton('Plus loin', '', function () { $('.loin').hidden = false; b.hidden = true; dernier = y.loin; V.dire(y.loin); }), c = bouton('Encore', '', function () { ouvrir(y.id); }), r = bouton('Réécouter', '', function () { V.dire(dernier); }); a.id = 'suite'; b.id = 'plusloin'; c.id = 'encore'; [a, b, c, r].forEach(function (q) { z.appendChild(q); }); a.focus({ preventScroll: true });
    dernier = 'Tu as trouvé ! ' + x.idee + ' Touche ' + (suite ? 'Continuer.' : 'Le grand zoom, pour te promener.'); V.bravo(); V.dire(dernier);
  }
  // d'une expérience à l'autre, on traverse le zoom : l'enfant voit où il va
  function voyager(y) { if (x.etage === y.etage || VITE || CALME) { ouvrir(y.id); return; } var de = x.etage; accueil(de); var but = rangEtage(y.etage), ici = tour; dit(but > rangEtage(de) ? 'On entre dans plus petit… ' + E[but].nom + ' !' : 'On remonte vers plus grand… ' + E[but].nom + ' !', 'bravo'); voler(but, function () { apres(500, function () { if (ici === tour) ouvrir(y.id); }); }); }

  /* ---------- les gestes dans le dessin ---------- */
  function ou(ev) { var s = table.firstChild.getBoundingClientRect(), q = Math.min(s.width / 360, s.height / 300); return [(ev.clientX - s.left - (s.width - 360 * q) / 2) / q, (ev.clientY - s.top - (s.height - 300 * q) / 2) / q]; }
  table.addEventListener('pointerdown', function (ev) { var g = ev.target.closest('[data-g]'); if (!g || !x || verrou || !x.tirer || !x.tirer.test(g.dataset.g) || etape().choix) return; var p = ou(ev); prise = { id: g.dataset.g, g: g, x: p[0], y: p[1], va: false, n: ev.pointerId }; e.tient = g.dataset.g; ev.preventDefault(); });
  window.addEventListener('pointermove', function (ev) { if (!prise || !x || ev.pointerId !== prise.n) return; var p = ou(ev), a = p[0] - prise.x, b = p[1] - prise.y; if (!prise.va && Math.hypot(a, b) < 9) return; if (!prise.va) { prise.va = true; prise.g.parentNode.appendChild(prise.g); } prise.g.setAttribute('transform', 'translate(' + a.toFixed(1) + ' ' + b.toFixed(1) + ')'); });
  window.addEventListener('pointerup', function (ev) { var p = prise; if (p && ev.pointerId !== p.n) return; prise = null; if (e) e.tient = ''; if (!p || !p.va || !x) return; fige = true; setTimeout(function () { fige = false; }, 60); var q = ou(ev); x.poser(e, p.id, q[0], q[1], Z); agir(); });
  window.addEventListener('pointercancel', function () { if (e) e.tient = ''; if (prise && prise.va && x) scene(); prise = null; });
  function toucher(g) { if (!x || verrou || !x.toucher || (etape() && etape().choix)) return; x.toucher(e, g.dataset.g, Z); agir(); }
  table.addEventListener('click', function (ev) { if (fige) return; var g = ev.target.closest('[data-g]'); if (g) toucher(g); });
  table.addEventListener('keydown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); toucher(g); } });

  var avant = 0, vu = 0; function image(t) { requestAnimationFrame(image); if (!x || !x.bouge || document.hidden || t - avant < 30) return; avant = t; x.bouge(table.firstChild, e, 1, scene); if (++vu % 5) return; if (x.lire && !prise) mesure(); if (etape() && etape().seul && !prise) verifier(); }      // une étape « seul » peut être gagnée par la simulation, sans toucher
  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!x || x.id !== i)) ouvrir(i); });
  window.Labo = { ouvrir: ouvrir, accueil: accueil, zoom: zoom, voler: voler, etat: function () { return { id: x && x.id, k: k, n: x && x.etapes.length, e: e, verrou: verrou, faits: memo.faits, fin: !$('#feuille').hidden, z: zoom.z(), etage: E[etage] && E[etage].id }; } };
  if (X.liste.some(function (q) { return q.id === location.hash.slice(1); })) ouvrir(location.hash.slice(1)); else accueil(); requestAnimationFrame(image);
})();
