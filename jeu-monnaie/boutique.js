/* « La petite boutique » : l'autre côté du comptoir. Les règles et les textes sont dans boutique-regles.js, les dessins dans boutique-dessins.js.
 * D'abord l'ensemble (ce qui entre, ce qui sort, ce qui reste), puis six étapes ; la dernière refait l'ensemble. Puis « Le marché » (marche.js) : trois étapes avec plusieurs vendeurs. Tout est ouvert.
 * Gardé sur l'appareil : jeu-monnaie-boutique { fait: { 1: { 'b-jour': true } } }, ce qui est réussi, niveau par niveau (une étape réussie compte aussi pour les niveaux plus faciles : aucun point pour une chose déjà maîtrisée) ;
 * jeu-monnaie-journal { muet, niv, cran, vus }, les réglages et les histoires lues, sans points. Parier ne donne ni tort ni point. */
(function () {
  'use strict';
  var B = window.Boutique, D = window.Dessins, I = window.DessinsBoutique, J = window.Joueurs, CLE = 'jeu-monnaie-boutique', JOURNAL = 'jeu-monnaie-journal';
  function $(i) { return document.getElementById(i); }
  function $$(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  function lire(c) { try { var v = JSON.parse(localStorage.getItem(c)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function ecrire(c, v) { try { localStorage.setItem(c, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');

  /* ---------- la mémoire et le niveau ---------- */
  var lu = lire(CLE).fait || {}, jl = lire(JOURNAL), fait = {}, vus = {}, muet = 'muet' in jl ? jl.muet === true : lire('jeu-monnaie').son === false;
  [1, 2, 3].forEach(function (n) { fait[n] = {}; B.ETAPES.forEach(function (e) { if (lu[n] && lu[n]['b-' + e.id] === true) fait[n]['b-' + e.id] = true; }); });
  B.HISTOIRES.forEach(function (h) { if (jl.vus && jl.vus[h.id] === 1) vus[h.id] = 1; });
  var cran = (function () { try { var c = J && J.actif() ? +J.difficulte() : 0; return c > 0 ? c : 0; } catch (e) { return 0; } })();
  // le niveau choisi à la main reste, tant que l'enfant n'a pas beaucoup grandi
  var niv = jl.niv >= 1 && jl.niv <= 3 && Math.abs((+jl.cran || 0) - cran) < 1.5 ? Math.floor(jl.niv) : !cran ? 1 : cran < 6.5 ? 1 : cran < 9.5 ? 2 : 3;
  function journal() { ecrire(JOURNAL, { muet: muet, niv: niv, cran: cran, vus: vus }); }

  /* ---------- la voix et les sons ---------- */
  function typo(t) { return String(t).replace(/ ([!?:;»%€])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function parle(t) {
    return String(t).replace(/<[^>]+>/g, ' ').replace(/[\u00a0\u202f]/g, ' ').replace(/−(\d)/g, 'moins $1').replace(/(\d+),(\d\d) €/g, function (m, e, c) { return (+e ? e + (+e > 1 ? ' euros ' : ' euro ') + +c : +c + ' centimes'); })
      .replace(/(\d+) €/g, function (m, e) { return e + (+e > 1 ? ' euros' : ' euro'); }).replace(/€/g, 'euro').replace(/(\d+) %/g, '$1 pour cent').replace(/%/g, 'pour cent').replace(/ − /g, ' moins ').replace(/ × /g, ' fois ').replace(/ = /g, ' égale ').replace(/ \+ /g, ' plus ').replace(/\b1 (?=pièce)/g, 'une ').replace(/…/g, '.');
  }
  var dernier = '';
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
  function dire(t) { taire(); if (muet || !t) return; try { var u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(t, parle(t)) : parle(t)), v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.lang = 'fr-FR'; u.rate = 0.95; if (v[0]) u.voice = v[0]; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ } }
  function dit(t, suite) { dernier = t + (suite ? ' ' + suite : ''); $('dit').textContent = typo(t); dire(dernier); }
  var ac = null;
  function note(f, q, d, vol, forme) {
    if (muet) return; try { if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)(); if (ac.state === 'suspended') ac.resume(); var t = ac.currentTime + (q || 0), o = ac.createOscillator(), g = ac.createGain(); o.type = forme || 'sine'; o.frequency.value = f; g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.1, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + d); o.connect(g); g.connect(ac.destination); o.start(t); o.stop(t + d + 0.03); } catch (e) { /* pas de son */ }
  }
  var son = { clic: function () { note(620, 0, 0.07, 0.07, 'triangle'); }, piece: function () { note(1760, 0, 0.2, 0.1); note(2640, 0.02, 0.28, 0.05); }, pose: function () { note(300, 0, 0.1, 0.12, 'triangle'); }, verse: function () { [500, 600, 720].forEach(function (f, i) { note(f, i * 0.07, 0.12, 0.05); }); },
    oups: function () { note(392, 0, 0.18, 0.1, 'triangle'); note(330, 0.16, 0.26, 0.1, 'triangle'); }, bien: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.28, 0.12, 'triangle'); }); } };
  function majSon() { $('son').setAttribute('aria-pressed', String(muet)); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }
  $('son').onclick = function () { muet = !muet; if (muet) taire(); journal(); majSon(); };
  $('redire').onclick = function () { if (muet) { muet = false; journal(); majSon(); } dire(dernier); };

  /* ---------- petits outils ---------- */
  function el(b, c, h) { var e = document.createElement(b); if (c) e.className = c; if (h != null) e.innerHTML = h; return e; }
  function bouton(c, h, f, nom) { var b = el('button', c, h); b.type = 'button'; if (nom) b.setAttribute('aria-label', nom); b.addEventListener('click', function () { if (Date.now() < gele) return; f.call(b, b); }); return b; }
  function met(p) { for (var i = 1; i < arguments.length; i++) if (arguments[i]) p.appendChild(arguments[i]); return p; }
  function vider() { $('outils').innerHTML = ''; return $('outils'); }
  var gele = 0, minutes = [];      // gele : un double toucher ne répond pas à l'écran suivant
  function plusTard(f, ms) { var id = setTimeout(function () { minutes.splice(minutes.indexOf(id), 1); f(); }, CALME.matches ? Math.min(ms, 350) : ms); minutes.push(id); return id; }
  function arreter() { minutes.forEach(clearTimeout); minutes = []; taire(); }
  function secoue(e) { if (!e) return; e.classList.remove('secoue'); void e.offsetWidth; e.classList.add('secoue'); }
  function s1(n, mot) { return n + ' ' + mot + (n > 1 ? 's' : ''); }
  function note1(juste) { if (J && J.actif && J.actif() && J.resultat) J.resultat(juste); }
  // une chose que l'on glisse (n'importe où sur la cible) ou que l'on touche, au choix de l'enfant
  function glisser(b, cible, f) {
    var d = null, apres = 0;
    b.classList.add('prise');
    b.addEventListener('pointerdown', function (e) { if (b.disabled) return; d = { x: e.clientX, y: e.clientY, f: null }; try { b.setPointerCapture(e.pointerId); } catch (x) { /* vieux navigateur */ } });
    b.addEventListener('pointermove', function (e) {
      if (!d) return; var dx = e.clientX - d.x, dy = e.clientY - d.y;
      if (!d.f && dx * dx + dy * dy > 100) { var r = b.getBoundingClientRect(); d.f = b.cloneNode(true); d.f.removeAttribute('id'); d.f.classList.add('fantome'); d.f.style.cssText = 'left:' + r.left + 'px;top:' + r.top + 'px;width:' + r.width + 'px;height:' + r.height + 'px'; document.body.appendChild(d.f); b.classList.add('partie'); }
      if (d.f) d.f.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.08)';
    });
    function fin(e) {
      if (!d) return; var x = d; d = null; b.classList.remove('partie'); if (!x.f) return; x.f.remove(); apres = Date.now() + 350; if (e.type === 'pointercancel') return;
      var c = document.elementFromPoint(e.clientX, e.clientY), z = c && c.closest(cible); if (z) f(z, true); else son.pose();
    }
    b.addEventListener('pointerup', fin); b.addEventListener('pointercancel', fin);
    b.addEventListener('click', function (e) { if (Date.now() < apres || Date.now() < gele) { e.stopImmediatePropagation(); return; } f(null, false); });
    return b;
  }
  function voler(html, de, vers) {
    if (CALME.matches || !de || !vers || !de.width) return; var a = vers.getBoundingClientRect(), v = el('div', 'vol', html); v.style.cssText = 'left:' + (de.left + de.width / 2 - 20) + 'px;top:' + (de.top + de.height / 2 - 20) + 'px'; document.body.appendChild(v);
    if (!v.animate) { v.remove(); return; } var dx = a.left + a.width / 2 - de.left - de.width / 2, dy = a.top + a.height / 2 - de.top - de.height / 2, an = v.animate([{ transform: 'none' }, { transform: 'translate(' + dx * 0.5 + 'px,' + (dy * 0.5 - 40) + 'px)' }, { transform: 'translate(' + dx + 'px,' + dy + 'px) scale(.7)' }], { duration: 420, easing: 'ease-in-out' }); an.onfinish = an.oncancel = function () { v.remove(); };
  }

  /* ---------- les écrans ---------- */
  var x = null, S = null;      // x : l'étape en cours ; S : ce que montre le stand
  function ecran(e, titre) { arreter(); gele = Date.now() + 320; document.body.dataset.ecran = e; document.body.dataset.niv = niv; $('titre').textContent = typo(titre || ''); $('maison').hidden = e === 'accueil'; $('retour').hidden = e !== 'accueil'; $('outils').innerHTML = ''; $('scene').className = ''; $('scene').innerHTML = ''; $('cote').scrollTop = 0; }
  var ENSEMBLE = [['entre', 'Entre', 'Ce qui entre : les pièces des clients.'], ['sort', 'Sort', 'Ce qui sort : les citrons, le sucre, les gobelets. Il faut les payer.'], ['reste', 'Reste', 'Ce qui reste, quand tout est payé. On dit : le bénéfice.']];
  // l'image de l'ensemble, partout la même : trois ronds et deux signes ; j : les nombres d'une vraie journée
  function ensemble(j, toucher) {
    var d = el('div', 'ensemble');
    ENSEMBLE.forEach(function (q, i) {
      var h = '<span class="rond2 ' + q[0] + '">' + I.ico(q[0]) + '</span><b>' + (j ? typo(B.eu(j[q[0]])) : q[1]) + '</b>' + (j ? '<small>' + q[1] + '</small>' : ''), b;
      if (toucher) b = bouton('part', h, function () { son.clic(); $$('.part', d).forEach(function (p) { p.classList.toggle('vue', p === b); }); dit(q[2]); }, q[1]); else b = el('div', 'part', h);
      met(d, i ? el('i', 'signe', i === 1 ? '−' : '=') : null, b);
    });
    return d;
  }
  function accueil() {
    quitterAccueil(); x = null; ecran('accueil', 'La petite boutique'); if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    var p = $('page'), a = el('div'); a.id = 'accueil'; if ($('accueil')) $('accueil').remove();
    var suite = B.ETAPES.filter(function (e) { return !fait[niv]['b-' + e.id]; })[0], t = el('div', 'tuiles'), m = el('div', 'tuiles'), n = el('div', 'niveaux');
    B.ETAPES.forEach(function (e, i) { var ok = fait[niv]['b-' + e.id], b = bouton('tuile' + (ok ? ' faite' : '') + (suite === e ? ' ici' : ''), '<span class="no">' + (ok ? D.coche : i + 1) + '</span>' + I.ico(e.id) + '<b>' + typo(e.nom) + '</b>', function () { son.clic(); ouvrir(e.id); }, e.nom + (ok ? ', réussie' : '')); b.dataset.id = e.id; (e.groupe ? m : t).appendChild(b); });
    ['Facile', 'Moyen', 'Difficile'].forEach(function (m, i) { var b = bouton('niveau', new Array(i + 2).join(I.citron) + '<span>' + m + '</span>', function () { niv = i + 1; journal(); son.clic(); accueil(); }, m); b.setAttribute('aria-pressed', String(niv === i + 1)); b.dataset.niv = i + 1; n.appendChild(b); });
    var lues = B.HISTOIRES.filter(function (h) { return vus[h.id]; }).length, plus = el('div', 'plus');
    met(plus, bouton('large', I.ico('salaireQ') + '<span><b>Petites histoires</b><small>' + lues + ' sur ' + B.HISTOIRES.length + '</small></span>', function () { son.clic(); histoires(); }), bouton('large', I.ico('sucre') + '<span><b>En vrai, à la maison</b><small>Une vraie limonade</small></span>', function () { son.clic(); vrai(); }), bouton('large', I.ico('panier') + '<span><b>En vrai, au marché</b><small>Trois stands à comparer</small></span>', function () { son.clic(); vraiMarche(); }));
    met(a, met(el('div', 'vue'), ensemble(null, true), $('dit')), n, t, met(el('div', 'groupe'), el('h2', 'groupe-nom', typo('Le marché : qui décide du prix ?')), m), plus); p.insertBefore(a, p.firstChild);
    dit('Il entre des pièces, il en sort. Que reste-t-il ?', suite ? 'Touche l’image entourée : ' + suite.nom : 'Tout est réussi ! Choisis une image pour rejouer.');
  }
  function quitterAccueil() { var a = $('accueil'); if (a) { $('cote').insertBefore($('dit'), $('outils')); a.remove(); } }
  function ouvrir(id) {
    var e = B.ETAPES.filter(function (q) { return q.id === id; })[0]; if (!e) return accueil(); quitterAccueil(); ecran('jeu', e.nom); x = { id: id, e: e, fautes: 0, ph: '' }; if (location.hash !== '#' + id) history.replaceState(null, '', '#' + id);
    ({ jour: jour, prix: essais, citrons: essais, malin: malin, but: but, carte: carte, troc: MARCHE.troc, voisin: MARCHE.voisin, rares: MARCHE.rares })[id]();
  }

  /* ---------- le stand ---------- */
  var cadre = null;      // le haut et le bas de ce qu'il faut voir, si ce n'est pas le stand seul
  function planter(o) { cadre = null; S = { stock: 0, plein: 0, prix: '' }; Object.keys(o || {}).forEach(function (k) { S[k] = o[k]; }); S.vendeur = I.vendeur(); $('scene').className = 'rue'; $('scene').innerHTML = I.scene(S); cadrer(); }
  // un écran plus haut que le stand : un tiers de la place en plus va au sol, le reste au ciel
  function cadrer() { var v = $('bqScene'), r = $('scene').getBoundingClientRect(); if (!v || !r.width) return; var c = cadre || [0, 290], H = c[1] - c[0], h = Math.max(H, 380 * r.height / r.width), w = Math.max(380, H * r.width / r.height), bas = Math.min(80, (h - H) * 0.4); v.setAttribute('viewBox', ((380 - w) / 2).toFixed(1) + ' ' + (c[1] + bas - h).toFixed(1) + ' ' + w.toFixed(1) + ' ' + h.toFixed(1)); }
  if (window.ResizeObserver) new ResizeObserver(cadrer).observe($('scene')); else addEventListener('resize', cadrer);
  function maj() { var s = document.querySelector('#bqScene .stand'); if (s) s.outerHTML = I.stand(S); }
  function gens(h) { var g = $('bqGens'); if (g) g.innerHTML = h || ''; }
  function heure(h) { $('scene').classList.toggle('soir', h === 'soir'); }
  function marcel() { gens('<g class="client la"><g class="corps">' + I.pose(D.marchand(), 256, 158, 108, 108) + '</g></g><path d="M262 250H348L342 282H268Z" fill="#e2b06a" stroke="#2b2140" stroke-width="3"/>' + [0, 1, 2, 3, 4].map(function (i) { return '<g transform="translate(' + (274 + i * 15) + ' 247)">' + I.citron.replace('<svg ', '<svg x="-10" y="-10" width="20" height="20" ') + '</g>'; }).join('') + I.bulle(B.eu(B.NIVEAUX[niv].citron) + ' le citron')); }
  // un client arrive, puis f() ; il repart avec partir()
  function arrive(i, f, vite) {
    gens('<g class="client' + (vite ? ' vite' : '') + '"><g class="corps">' + I.pose(I.client(i), 260, 148, 84, 122) + '</g></g><g id="bqBulle"></g>'); var c = document.querySelector('.client'); void c.getBoundingClientRect(); c.classList.add('la'); plusTard(f, vite ? 260 : 620);
  }
  function bulle(t, ton) { var b = $('bqBulle'); if (b) b.innerHTML = t ? I.bulle(t, ton) : ''; }
  function partir(f, vite) { var c = document.querySelector('.client'); bulle(''); if (c) { c.classList.remove('la'); c.classList.add('parti'); } plusTard(f, vite ? 200 : 520); }
  function bandeau(l) { return el('div', 'bandeau', l.map(function (q) { return '<span class="' + q[0] + '"><small>' + q[1] + '</small><b>' + typo(q[2]) + '</b></span>'; }).join('')); }

  /* ---------- 1. une journée entière ---------- */
  function jour() { x.ph = 'achat'; x.citrons = 0; planter({}); heure(); marcel(); acheter(); }
  function acheter() {
    var N = B.NIVEAUX[niv], o = vider(), l = el('div', 'rangee'), k = el('p', 'compteur'), ok, moins;
    function voir() { k.innerHTML = '<span class="pt sort">' + typo(s1(x.citrons, 'citron') + (N.frais ? ' + sucre et gobelets' : '')) + '</span><b>' + typo(B.eu(x.citrons ? B.sort(niv, x.citrons) : 0)) + '</b>'; S.stock = S.plein = x.citrons; maj(); ok.disabled = x.citrons < 2; moins.disabled = !x.citrons; }
    function prendre(n) { return function (z, g) { var c = l.querySelector('[data-n="' + n + '"]'); if (x.citrons + n > N.max) { secoue(c); dit('Hier, ' + N.limites.length + ' clients sont passés. ' + N.max + ' citrons suffisent.'); return; } x.citrons += n; son.pose(); if (!g) voler(I.citron, c.getBoundingClientRect(), document.querySelector('.cagette2')); voir(); }; }
    [1].concat(N.lot ? [N.lot] : []).forEach(function (n) { var b = el('button', 'piece', (n === 1 ? I.citron : '<span class="filet">' + new Array(n + 1).join(I.citron) + '</span>') + '<b>' + typo(B.eu(n * N.citron)) + '</b>'); b.type = 'button'; b.dataset.n = n; b.setAttribute('aria-label', s1(n, 'citron') + ', ' + B.eu(n * N.citron)); glisser(b, '#scene', prendre(n)); l.appendChild(b); });
    moins = bouton('b moins', '−', function () { if (x.citrons) { x.citrons--; son.clic(); voir(); } }, 'Rendre un citron'); l.appendChild(moins);
    ok = bouton('b fort', 'C’est bon', function () { son.clic(); fixer(); }); ok.id = 'ok'; met(o, l, met(el('div', 'ligne'), k, ok)); voir();
    dit('Achète tes citrons. Un citron, un verre. Hier, ' + N.limites.length + ' clients sont passés.');
  }
  function etiquettes(liste, dejas, f, texte) { var l = el('div', 'prix'); liste.forEach(function (p) { var b = bouton('b etiq', '<b>' + typo(texte ? texte(p) : B.eu(p)) + '</b>', function () { $$('.etiq', l).forEach(function (q) { q.setAttribute('aria-pressed', String(q === b)); }); son.clic(); f(p); }); b.dataset.p = p; b.setAttribute('aria-pressed', 'false'); b.disabled = dejas.indexOf(p) >= 0; l.appendChild(b); }); return l; }
  function fixer() {
    x.ph = 'prix'; gens(''); var o = vider(), ok = bouton('b fort', 'J’ouvre !', function () { son.clic(); vendre(); }); ok.id = 'ok'; ok.disabled = true;
    met(o, etiquettes(B.NIVEAUX[niv].prix, x.essaye || [], function (p) { x.prix = p; S.prix = B.eu(p); maj(); ok.disabled = false; }), ok);
    dit('Et ton prix ? Combien pour un verre ?');
  }
  function vendre() {
    x.ph = 'vente'; x.j = B.journee(niv, x.citrons, x.prix); x.i = 0; x.v = 0; x.caisse = 0; vider(); S.stock = S.plein = x.citrons; maj(); dit('C’est ouvert ! Voilà quelqu’un.'); plusTard(suivant, 700);
  }
  function compteurs() { return bandeau([['sort', 'Sort', B.eu(x.j.sort)], ['entre', 'Entre', B.eu(x.caisse)]]); }
  function suivant() {
    if (x.i >= x.j.clients.length) { gens(''); return soir(); }
    var i = x.i++, r = x.j.clients[i], main = x.v < B.NIVEAUX[niv].main && !(r !== 'achete' && (x.nons || 0) + (x.vide || 0) > 1), vite = !main;      // après deux refus, les autres passent vite
     met(vider(), compteurs());
    arrive(i, function () {
      if (r === 'cher') { bulle('Trop cher !', 'non'); if (main) dit(['Trop cher pour lui. Il a le droit de dire non.', 'Encore un qui repart.', 'Lui aussi trouve cela trop cher.'][Math.min(3, x.nons = (x.nons || 0) + 1) - 1]); plusTard(function () { partir(suivant, vite); }, vite ? 320 : 1500); return; }
      if (r === 'vide') { bulle('Plus rien ?', 'non'); if (!x.vide) { x.vide = 1; dit('Plus de limonade ! Il repart sans rien.'); } plusTard(function () { partir(suivant, vite); }, vite ? 320 : 1100); return; }
      bulle('Un verre !'); if (main) return servir();
      if (!x.dite) { x.dite = 1; dit('Tu sais faire. La suite va plus vite !'); } S.stock--; maj(); x.caisse += x.prix; x.v++; son.piece(); met(vider(), compteurs()); plusTard(function () { partir(suivant, true); }, 280);
    }, vite);
  }
  function servir() {
    x.ph = 'servir'; var b = el('button', 'piece grande', I.verre + '<b>Sers-le</b>'); b.type = 'button'; b.id = 'verre'; glisser(b, '#scene', function (z, g) { if (b.disabled) return; b.disabled = true; son.verse(); if (!g) voler(I.verre, b.getBoundingClientRect(), document.querySelector('.client')); S.stock--; maj(); bulle('Merci !', 'oui'); plusTard(payer, 450); });
    met(vider(), compteurs(), b); if (!x.v) dit('Un client ! Donne-lui son verre.'); else dit('Un verre, s’il te plaît !');
  }
  function sous(c, billets) { var l = [], r = c; [1000, 500, 200, 100, 50, 20, 10, 5, 2, 1].forEach(function (v) { if (v >= 500 && !billets && c < 500) return; while (r >= v) { l.push(v); r -= v; } }); return l; }
  function payer() {
    var d = B.paiement(niv, x.prix, x.v), o = vider(); x.donne = d; x.ph = 'payer'; bulle('');
    if (d === x.prix) {
      var b = el('button', 'piece grande', '<span class="sous">' + sous(d, true).map(function (v) { return D.sou(v); }).join('') + '</span><b>' + typo(B.eu(d)) + '</b>'); b.type = 'button'; b.id = 'argent';
      glisser(b, '#scene', function (z, g) { if (b.disabled) return; b.disabled = true; if (!g) voler(D.sou(100), b.getBoundingClientRect(), $('bqBoite')); encaisser(); }); met(o, compteurs(), b); dit('Il donne ' + B.eu(d) + '. C’est le prix juste ! Range l’argent.'); return;
    }
    x.ph = 'rendre'; x.rendu = []; x.rates = 0; rendre(); dit('Le verre coûte ' + B.eu(x.prix) + '. Il donne ' + B.eu(d) + '. Rends-lui la monnaie.');
  }
  function rendre() {
    var N = B.NIVEAUX[niv], o = vider(), du = x.donne - x.prix, tot = x.rendu.reduce(function (a, b) { return a + b; }, 0), h = el('div', 'echange', '<span class="cote-prix"><small>Le verre</small><b>' + typo(B.eu(x.prix)) + '</b></span><span class="cote-donne"><small>Il donne</small>' + D.sou(x.donne) + '</span>'), p = el('div', 'plateau2'), t = el('div', 'tiroir'), ok;
    x.rendu.forEach(function (v, i) { p.appendChild(bouton('sou2', D.sou(v), function () { x.rendu.splice(i, 1); son.clic(); rendre(); }, 'Reprendre ' + B.eu(v))); }); if (!x.rendu.length) p.innerHTML = '<em>' + typo('Pose ici ce que tu rends') + '</em>';
    if (x.aide) p.insertAdjacentHTML('beforeend', '<i class="total2">' + typo(B.eu(tot)) + '</i>');
    N.pieces.filter(function (v) { return v <= du; }).forEach(function (v) { var b = el('button', 'sou2', D.sou(v)); b.type = 'button'; b.dataset.v = v; b.setAttribute('aria-label', B.eu(v)); glisser(b, '.plateau2', function () { if (x.rendu.length >= 9) { secoue(p); return; } x.rendu.push(v); son.piece(); rendre(); }); t.appendChild(b); });
    ok = bouton('b fort', 'Voilà !', function () {
      if (!x.rendu.length) { secoue(p); return; }
      if (tot === du) { if (!x.rates) note1(true); son.bien(); bulle('Merci !', 'oui'); x.aide = 0; vider(); dit(B.eu(x.prix) + ' et ' + B.eu(du) + ', cela fait bien ' + B.eu(x.donne) + '.'); plusTard(encaisser, 1500); return; }
      if (!x.rates) note1(false); x.rates++; x.fautes++; x.aide = 1; son.oups(); rendre(); secoue(document.querySelector('.plateau2'));
      dit(B.eu(x.prix) + ' et ' + B.eu(tot) + ', cela fait ' + B.eu(x.prix + tot) + '. Il a donné ' + B.eu(x.donne) + ' : ' + (tot < du ? 'ajoute encore.' : 'c’est trop, reprends-en.'));
    }); ok.id = 'ok'; met(o, h, p, met(el('div', 'ligne'), t, ok));
  }
  function encaisser() { son.piece(); x.caisse += x.prix; x.v++; met(vider(), compteurs()); plusTard(function () { partir(suivant); }, 350); }

  /* ---------- le soir : compter ---------- */
  function soir() {
    heure('soir'); var j = x.j, o; x.ph = 'soir';
    if (!j.verres) {
      x.essaye = (x.essaye || []).concat(x.prix); o = vider(); met(o, bandeau([['entre', 'Entre', B.eu(0)], ['sort', 'Sort', B.eu(j.sort)], ['manque', 'Il manque', B.eu(j.sort)]]), bouton('b fort', 'Demain, un autre prix', function () { son.clic(); x.nons = x.vide = x.dite = 0; heure(); S.stock = S.plein = x.citrons; S.prix = ''; maj(); fixer(); })); dit('Personne n’a acheté. ' + B.eu(x.prix) + ', c’était trop cher pour tout le monde.', 'Demain, essaie un autre prix.'); return;
    }
    if (niv === 1) return compter1();
    demander({ q: s1(j.verres, 'verre') + ' à ' + B.eu(x.prix) + '. Combien est-il entré ?', r: j.entre, aide: niv === 3 && x.prix % 100 ? 'Coupe le prix : d’abord les euros, puis les centimes.' : 'C’est ' + j.verres + ' fois ' + B.eu(x.prix) + '.', haut: bandeau([['', 'Verres', String(j.verres)], ['', 'Prix', B.eu(x.prix)]]) }, function () {
      var pres = B.rond(j.entre) - B.rond(j.sort); if (niv === 3 && j.reste > 0) return demander({ q: 'Entre ' + B.eu(j.entre) + ', sort ' + B.eu(j.sort) + '. À peu près, il reste combien ?', r: pres, choix: B.melange([pres, pres + 1000, pres + 500]), aide: 'Arrondis : ' + B.rond(j.entre) / 100 + ' − ' + B.rond(j.sort) / 100 + '.', haut: bilan() }, reste);
      reste();
    });
  }
  function bilan() { return bandeau([['entre', 'Entre', B.eu(x.j.entre)], ['sort', 'Sort', B.eu(x.j.sort)]]); }
  function reste() {
    var j = x.j, m = j.reste < 0; if (!j.reste) { met(vider(), bilan()); dit('Il entre autant qu’il sort : il ne reste rien.'); return suiteJour(); }
    demander({ q: m ? 'Il sort plus qu’il n’entre. Combien manque-t-il ?' : 'Et maintenant, juste : combien reste-t-il ?', r: Math.abs(j.reste), aide: 'Pars de ' + B.eu(Math.min(j.entre, j.sort)) + ', et monte jusqu’à ' + B.eu(Math.max(j.entre, j.sort)) + '.', haut: bilan() }, function () { garder(); });
  }
  function suiteJour() { $('outils').appendChild(bouton('b fort', 'Continuer', function () { son.clic(); garder(); })); }
  // le plus jeune paie avec de vraies pièces : il rend à sa bourse le prix des citrons, puis il compte ce qui reste
  function compter1() {
    var n = x.j.entre / 100, doit = x.j.sort / 100, paye = 0, o = vider(), t = el('div', 'tas'), b = el('div', 'bourse2', I.ico('citrons') + '<b></b>'), i; x.ph = 'compter';
    function voir() { b.lastChild.innerHTML = typo(paye + ' sur ' + doit + ' €'); }
    function fin() {
      if (n < doit) { dit('Toutes les pièces sont parties, et il manque encore ' + B.eu((doit - n) * 100) + '.'); return suiteJour(); }
      if (n === doit) { dit('Les citrons sont payés, et il ne reste rien.'); return suiteJour(); }
      plusTard(function () { dit('Les citrons sont payés ! Combien de pièces reste-t-il ?'); var l = nombres(10, function (v, q) { if (v === n - doit) { note1(!x.f1); q.classList.add('juste'); son.bien(); plusTard(garder, 900); } else { if (!x.f1) note1(false); x.f1 = 1; x.fautes++; son.oups(); secoue(q); $$('.tas .sou2').forEach(function (p, k) { p.dataset.rang = k + 1; }); dit('Comptons : ' + suites(n - doit) + '.'); } }); b.remove(); o.appendChild(l); }, 400);
    }
    for (i = 0; i < n; i++) (function () { var p = el('button', 'sou2', D.sou(100)); p.type = 'button'; p.setAttribute('aria-label', 'Une pièce de 1 euro'); glisser(p, '.bourse2', function () { if (paye >= doit) return; paye++; son.piece(); p.remove(); voir(); if (paye >= doit || paye >= n) fin(); }); t.appendChild(p); })();
    b.setAttribute('aria-label', 'Payer les citrons'); voir(); met(o, t, b); dit('Tes pièces du jour ! Il faut d’abord payer les citrons : donne ' + s1(doit, 'pièce') + '.');
  }
  function suites(n) { var l = [], i; for (i = 1; i <= n; i++) l.push(i); return l.join(', '); }
  function nombres(max, f) { var l = el('div', 'bande2'), i; for (i = 1; i <= max; i++) (function (i) { var b = bouton('b num2', String(i), function () { f(i, b); }); b.dataset.n = i; l.appendChild(b); })(i); return l; }

  /* ---------- une question à calculer : le pavé, ou trois réponses ---------- */
  function demander(q, f) {
    var o = vider(), s = '', faute = 0, aff, zone; x.ph = 'question'; x.q = q;
    function essai(v, e) {
      if (v === q.r) { note1(!faute); x.q = null; x.ph = 'juste'; son.bien(); if (e) e.classList.add('juste'); $$('button', o).forEach(function (b) { b.disabled = true; }); plusTard(f, 700); return; }
      if (!faute) note1(false); faute++; x.fautes++; son.oups(); secoue(e || aff); if (e) e.disabled = true; dit((v > q.r ? 'C’est trop. ' : 'Pas assez. ') + q.aide); s = ''; if (aff) montrer();
    }
    function montrer() { aff.firstChild.textContent = s || '?'; }
    function taper(k) {
      if (k === 'x') s = s.slice(0, -1); else if (k === 'ok') { if (!s) { secoue(aff); return; } var m = s.split(','); return essai(100 * +m[0] + (m[1] ? +(m[1] + '0').slice(0, 2) : 0)); }
      else if (k === ',') { if (s.indexOf(',') < 0) s = (s || '0') + ','; } else if (s.indexOf(',') >= 0 ? s.length - s.indexOf(',') < 3 : s.length < 3) s = (s === '0' ? '' : s) + k; son.clic(); montrer();
    }
    if (q.haut) o.appendChild(q.haut);
    if (q.choix) { zone = el('div', 'choix3'); q.choix.forEach(function (v) { var b = bouton('b', typo(B.eu(v)), function () { essai(v, b); }); b.dataset.r = v; zone.appendChild(b); }); o.appendChild(zone); }
    else if (q.bande) o.appendChild(nombres(q.bande, function (v, b) { essai(v * 100, b); }));
    else { aff = el('div', 'ecran2', '<b>?</b><span>€</span>'); zone = el('div', 'pave' + (niv === 3 ? ' virgule' : '')); '123456789'.split('').concat(niv === 3 ? ['x', '0', ',', 'ok'] : ['x', '0', 'ok']).forEach(function (k) { var b = bouton('b' + (k === 'ok' ? ' fort' : ''), k === 'x' ? '⌫' : k === 'ok' ? D.coche : k, function () { taper(k); }, k === 'x' ? 'Effacer' : k === 'ok' ? 'Valider' : k === ',' ? 'Virgule' : k); b.dataset.k = k; zone.appendChild(b); }); met(o, aff, zone); }
    dit(q.q); return o;
  }
  document.addEventListener('keydown', function (e) { if (!x || !x.q || e.ctrlKey || e.metaKey || e.altKey) return; var k = /^\d$/.test(e.key) ? e.key : e.key === ',' || e.key === '.' ? ',' : e.key === 'Backspace' ? 'x' : e.key === 'Enter' && document.activeElement.tagName !== 'BUTTON' ? 'ok' : '', b = k && document.querySelector('.pave [data-k="' + k + '"]'); if (b) b.click(); });

  /* ---------- garder une part ---------- */
  function garder() {
    var r = x.j.reste, o = vider(), g = 0, ok, z; x.ph = 'garder'; if (r <= 0) return finJour(r < 0 ? 'Il manque ' + B.eu(-r) + '. Demain, change une chose.' : 'Aujourd’hui, rien à garder. Demain, change une chose.');
    function clore() { son.piece(); finJour(B.eu(g) + ' dans la tirelire' + (r - g ? ', ' + B.eu(r - g) + ' pour demain.' : '.')); }
    ok = bouton('b fort', 'C’est mon choix', function () { son.clic(); clore(); }); ok.id = 'ok';
    if (niv === 1) {
      var t = el('div', 'tas'), i; z = el('div', 'bourse2', I.ico('tirelire') + '<b>0 €</b>'); for (i = 0; i < r / 100; i++) (function () { var p = el('button', 'sou2', D.sou(100)); p.type = 'button'; p.setAttribute('aria-label', 'Mettre une pièce dans la tirelire'); glisser(p, '.bourse2', function () { g += 100; p.remove(); son.piece(); z.lastChild.innerHTML = typo(B.eu(g)); }); t.appendChild(p); })();
      met(o, t, met(el('div', 'ligne'), z, ok)); dit('Il reste ' + B.eu(r) + ' ! Combien en gardes-tu dans ta tirelire ?', 'C’est toi qui choisis.');
    } else if (niv === 2) {
      z = el('div', 'reglette'); var m = el('b', '', ''), voir = function () { m.innerHTML = typo(B.eu(g)) + '<small>' + typo('et ' + B.eu(r - g) + ' pour demain') + '</small>'; };
      met(z, bouton('b', '−', function () { g = Math.max(0, g - 100); son.clic(); voir(); }, 'Moins'), m, bouton('b', '+', function () { g = Math.min(r, g + 100); son.piece(); voir(); }, 'Plus')); voir(); met(o, z, ok); dit('Il reste ' + B.eu(r) + '. Combien dans la tirelire ? Le reste paiera les citrons de demain.', 'C’est toi qui choisis.');
    } else {
      z = el('div', 'choix3'); [10, 20, 50].forEach(function (t) { var b = bouton('b', t + '\u00a0%', function () { son.clic(); g = r * t / 100; demander({ q: t + ' % de ' + B.eu(r) + ', c’est combien ?', r: g, aide: t === 50 ? '50 %, c’est la moitié.' : '10 %, c’est un dixième : ' + B.eu(r / 10) + '.' + (t === 20 ? ' 20 %, deux fois plus.' : '') }, clore); }); b.dataset.t = t; z.appendChild(b); }); o.appendChild(z); dit('Il reste ' + B.eu(r) + '. Quelle part gardes-tu ?', 'C’est toi qui choisis.');
    }
  }
  function finJour(t) { finir(t, x.j); }

  /* ---------- 2 et 3. les journées comparées : une seule chose change ---------- */
  function essais() { x.essais = []; x.prixDit = x.id === 'prix'; planter({}); choisir(); }
  function options() { var N = B.NIVEAUX[niv]; return x.prixDit ? N.prix : niv === 1 ? [2, 3, 4, 5, 6] : niv === 2 ? [2, 4, 6, 8, 10] : [4, 8, 12, 16, 20]; }
  function valeur(j) { return x.prixDit ? j.prix : j.citrons; }
  function choisir() {
    var N = B.NIVEAUX[niv], deja = x.essais.map(valeur), n = x.essais.length, o, ok, v = null; x.ph = 'choisir'; if (!$('bqScene')) planter({}); heure(); gens(''); S.stock = S.plein = x.prixDit ? N.citronsSur : 0; S.prix = x.prixDit ? '' : B.eu(N.prixSur); maj(); o = vider();
    ok = bouton('b fort', n ? 'Je parie' : 'J’ouvre !', function () { son.clic(); if (n) parier(v); else courir(v); }); ok.id = 'ok'; ok.disabled = true;
    met(o, etiquettes(options(), deja, function (p) { v = p; if (x.prixDit) S.prix = B.eu(p); else S.stock = S.plein = p; maj(); ok.disabled = false; }, x.prixDit ? null : function (c) { return String(c); }), ok);
    if (!n) dit(x.prixDit ? 'Tu as ' + N.citronsSur + ' citrons. Choisis un prix, et regarde qui achète.' : 'Le verre coûte ' + B.eu(N.prixSur) + '. Combien de citrons achètes-tu ?');
    else dit(n === 1 ? 'Jour 2 : mêmes clients, même temps. Change seulement ' + (x.prixDit ? 'le prix.' : 'les citrons.') : 'Jour ' + (n + 1) + ' : essaie quelque chose de bien différent.');
  }
  function parier(v) {
    x.ph = 'pari'; var h = x.essais[x.essais.length - 1], o = vider(), l = el('div', 'choix3'); [['plus', 1], ['pareil', 0], ['moins', -1]].forEach(function (q) { var b = bouton('b', q[0].charAt(0).toUpperCase() + q[0].slice(1), function () { son.clic(); x.pari = q[1]; courir(v); }); b.dataset.pari = q[1]; l.appendChild(b); }); o.appendChild(l);
    dit((h.reste < 0 ? 'Hier, il manquait ' + B.eu(-h.reste) : 'Hier, il restait ' + B.eu(h.reste)) + '. Aujourd’hui, ce sera plus, pareil ou moins ?');
  }
  function courir(v) {
    var N = B.NIVEAUX[niv], j = B.journee(niv, x.prixDit ? N.citronsSur : v, x.prixDit ? v : N.prixSur), i = 0, c = 0, pas = niv === 3 ? 0.55 : 1; x.ph = 'courir'; x.j = j; S.stock = S.plein = j.citrons; S.prix = B.eu(j.prix); maj(); dit('C’est ouvert ! Regarde bien.');
    function voir() { met(vider(), bandeau([['sort', 'Sort', B.eu(j.sort)], ['entre', 'Entre', B.eu(c)]]), i < j.clients.length ? bouton('b', 'Voir le soir', function () { arreter(); c = j.entre; i = j.clients.length; S.stock = j.perdus; maj(); fini(); }) : null); }
    function un() { if (i >= j.clients.length) return fini(); var r = j.clients[i]; arrive(i, function () { i++; if (r === 'achete') { bulle('Un verre !', 'oui'); S.stock--; maj(); c += j.prix; son.piece(); } else { bulle(r === 'cher' ? 'Trop cher !' : 'Plus rien ?', 'non'); note(300, 0, 0.1, 0.05); } voir(); plusTard(function () { partir(un, true); }, 420 * pas); }, true); }
    function fini() { gens(''); x.essais.push(j); tableau(); } voir(); plusTard(un, 600);
  }
  function colonnes(l, max, f) {
    var d = el('div', 'jours');
    l.forEach(function (j, i) {
      var m = j.reste < 0, haut = Math.max(j.entre, j.sort), h = function (v) { return (100 * v / max).toFixed(1) + '%'; }, b = f ? bouton('colj', '', function () { f(j, b); }) : el('div', 'colj');
      b.innerHTML = '<b class="nomj">' + typo(x.prixDit ? B.eu(j.prix) : String(j.citrons)) + (x.prixDit ? '' : I.citron) + '</b><span class="fut"><span class="barre2" style="height:' + h(haut) + '"><i class="' + (m ? 'trou' : 'or') + '" style="height:' + (haut ? 100 * Math.abs(j.reste) / haut : 0).toFixed(1) + '%"></i><i class="corail"></i></span></span><b class="restej ' + (m ? 'non' : '') + '">' + typo(B.eu(j.reste)) + '</b><small>' + typo(s1(j.verres, 'verre')) + '</small>';
      b.dataset.i = i; b.setAttribute('aria-label', 'Jour ' + (i + 1) + ' : ' + (x.prixDit ? B.eu(j.prix) : s1(j.citrons, 'citron')) + ', ' + (m ? 'il manque ' : 'il reste ') + B.eu(Math.abs(j.reste))); d.appendChild(b);
    }); return d;
  }
  function tableau() {
    x.ph = 'tableau'; arreter(); var l = x.essais, n = l.length, j = l[n - 1], a = l[n - 2], o = vider(), t, d, trouve = n >= 3, max = Math.max.apply(null, l.map(function (q) { return Math.max(q.entre, q.sort); }));
    $('scene').className = 'tableau'; $('scene').innerHTML = ''; $('scene').appendChild(colonnes(l, max, trouve ? function (q, b) {
      var top = Math.max.apply(null, l.map(function (y) { return y.reste; })); if (x.ph === 'gagne') return; if (q.reste !== top) { if (!x.f2) note1(false); x.f2 = 1; x.fautes++; son.oups(); secoue(b); dit('Regarde la part jaune : c’est ce qui reste. Laquelle est la plus grande ?'); return; }
      note1(!x.f2); x.ph = 'gagne'; b.classList.add('juste'); son.bien(); var N = B.NIVEAUX[niv], mieux = options().some(function (v) { return B.journee(niv, x.prixDit ? N.citronsSur : v, x.prixDit ? v : N.prixSur).reste > top; }); plusTard(function () { finir(mieux ? 'C’est le meilleur de tes essais. Il y a encore mieux à trouver !' : 'Tu as trouvé le meilleur !', q); }, 900);
    } : null));
    $('scene').insertAdjacentHTML('beforeend', '<p class="legende"><span class="or">Reste</span><span class="corail">Sort</span>' + (l.some(function (q) { return q.reste < 0; }) ? '<span class="trou">Il manque</span>' : '') + '</p>');
    if (!a) t = (j.reste < 0 ? 'Il manque ' + B.eu(-j.reste) + '.' : j.reste ? 'Il reste ' + B.eu(j.reste) + '.' : 'Il ne reste rien.') + ' ' + raison(j);
    else { d = j.reste > a.reste ? 1 : j.reste < a.reste ? -1 : 0; t = (x.pari === d ? 'Bien vu ! ' : 'Surprise ! ') + (d > 0 ? 'C’est mieux qu’hier. ' : d < 0 ? 'C’est moins bien qu’hier. ' : 'C’est pareil qu’hier. ') + raison(j); }
    if (trouve) t += ' Touche le jour qui laisse le plus.'; dit(t);
    if (n < options().length) { var b = bouton('b' + (trouve ? '' : ' fort'), trouve ? 'Encore un essai' : 'Essayer autre chose', function () { son.clic(); if (x.ph !== 'gagne') choisir(); }); b.id = 'encore'; o.appendChild(b); }
  }
  function raison(j) {
    var N = B.NIVEAUX[niv].limites.length;
    if (!j.verres) return 'Personne n’a voulu payer ' + B.eu(j.prix) + '.';
    if (j.sans) return s1(j.sans, 'client') + (j.sans > 1 ? ' sont repartis' : ' est reparti') + ' sans rien : plus de citrons.';
    if (j.perdus && !x.prixDit) return s1(j.perdus, 'citron') + (j.perdus > 1 ? ' n’ont servi' : ' n’a servi') + ' à rien.';
    if (!j.chers) return 'Tout le monde a acheté, mais à ' + B.eu(j.prix) + ' seulement.';
    return s1(j.verres, 'client') + ' sur ' + N + (j.verres > 1 ? ' ont' : ' a') + ' acheté.';
  }

  /* ---------- 4. calculer malin ---------- */
  function malin() { x.k = 0; poserMalin(); }
  function dessinMalin(q, ouvert) {
    var h = '', i, n; $('scene').className = 'papier';
    if (q.t === 'fois') { n = q.n === 9 && ouvert ? 10 : q.n; for (i = 0; i < n; i++) h += '<span class="vp' + (i >= q.n ? ' ote' : '') + (ouvert && q.p === 200 && i % 2 ? '' : '') + '">' + I.verre + (n <= 10 ? '<b>' + typo(B.eu(q.p)) + '</b>' : '') + '</span>'; h = '<div class="verres2 n' + (n > 10 ? 'g' : 'p') + '">' + h + '</div>' + (n > 10 ? '<p class="fois2">' + q.n + ' × ' + typo(B.eu(q.p)) + '</p>' : ''); }
    else if (q.t === 'double') { for (i = 0; i < q.n; i++) h += '<span>' + D.sou(100) + '</span>'; h = '<div class="deux2"><div>' + h + '</div><div>' + h + '</div></div>'; }
    else if (q.t === 'part') { n = q.taux === 25 ? 4 : 10; for (i = 0; i < n; i++) h += '<i class="' + (i < (q.taux === 20 ? 2 : 1) ? 'or' : '') + '"></i>'; h = '<p class="fois2">' + typo(B.eu(q.x)) + '</p><div class="parts2">' + h + '</div>'; }
    else { n = 100 * q.s / q.e; h = '<div class="barres2"><p><small>' + (q.t === 'rendre' ? 'Il donne' : 'Entre') + '</small><i class="vert" style="width:100%">' + typo(B.eu(q.e)) + '</i></p><p><small>' + (q.t === 'rendre' ? 'Le verre' : 'Sort') + '</small><i class="corail" style="width:' + n.toFixed(1) + '%">' + typo(B.eu(q.s)) + '</i><i class="or" style="width:' + (100 - n).toFixed(1) + '%">' + (ouvert ? typo(B.eu(q.r)) : '?') + '</i></p></div>'; }
    $('scene').innerHTML = '<div class="pose2">' + h + '</div>';
  }
  function poserMalin() {
    var q = B.malin(niv, x.k); x.m = q; dessinMalin(q);
    var o = demander({ q: q.q, r: q.r, choix: q.choix, bande: niv === 1 ? 10 : 0, aide: q.ruse[0] }, function () { trouve(); });
    o.insertBefore(bouton('b pouce', 'Un coup de pouce', function (b) { son.clic(); b.replaceWith(el('p', 'ruse', typo(q.ruse.join(' ')))); dire(q.ruse.join(' ')); }), o.firstChild);
    function trouve() {
      dessinMalin(q, true); var o = vider(), fin = x.k === B.MALIN[niv].length - 1; x.ph = 'malin-oui'; met(o, el('p', 'ruse', '<small>Le chemin court</small>' + typo(q.ruse.join(' '))));
      function suite() { o.appendChild(bouton('b fort', fin ? 'Terminer' : 'Encore un', function () { son.clic(); if (fin) finir('Quatre calculs, quatre chemins courts.'); else { x.k++; poserMalin(); } })); }
      if (q.deux) { var l = el('div', 'choix2'); q.deux.forEach(function (t) { l.appendChild(bouton('b', typo(t), function () { son.clic(); l.remove(); dit(t === q.deux[0] ? 'Moins de calculs, donc moins d’erreurs.' : 'Cela marche aussi. C’est plus long, alors vérifie bien.'); suite(); })); }); o.appendChild(l); dit('Oui, ' + B.eu(q.r) + ' ! Deux façons marchent. Laquelle préfères-tu ?', q.ruse.join(' ')); }
      else { suite(); dit('Oui, ' + B.eu(q.r) + ' !', q.ruse.join(' ')); }
    }
  }

  /* ---------- 5. mettre de côté ---------- */
  function bocal(g) { var b = B.BUTS[niv], p = Math.min(1, g / b.but), y = 92 - 62 * p; $('scene').className = 'ciel2'; $('scene').innerHTML = '<svg class="bocal" viewBox="0 0 150 104" aria-hidden="true"><defs><clipPath id="bqBocal"><path d="M27 28H73Q83 36 83 48V82Q83 92 73 92H27Q17 92 17 82V48Q17 36 27 28Z"/></clipPath></defs><path d="M27 28H73Q83 36 83 48V82Q83 92 73 92H27Q17 92 17 82V48Q17 36 27 28Z" fill="#e9f7ff"/><g clip-path="url(#bqBocal)"><rect x="10" y="' + y.toFixed(1) + '" width="80" height="' + (92 - y + 4).toFixed(1) + '" fill="#ffd447"/><path d="M10 ' + y.toFixed(1) + 'H90" stroke="#e3a116" stroke-width="3"/>' + (p > 0.15 ? '<g fill="none" stroke="#e3a116" stroke-width="1.500">' + [0, 1, 2, 3, 4, 5, 6, 7, 8].filter(function (i) { return 86 - Math.floor(i / 3) * 18 > y + 8; }).map(function (i) { return '<circle cx="' + (30 + (i % 3) * 20) + '" cy="' + (83 - Math.floor(i / 3) * 18) + '" r="7"/>'; }).join('') + '</g>' : '') + '</g><path d="M27 28H73Q83 36 83 48V82Q83 92 73 92H27Q17 92 17 82V48Q17 36 27 28Z" fill="none" stroke="#2b2140" stroke-width="3"/><rect x="25" y="16" width="50" height="12" rx="5" fill="#d99a4e" stroke="#2b2140" stroke-width="3"/><text x="120" y="37" text-anchor="middle" font-size="15">' + typo(B.eu(b.but)) + '</text><text x="50" y="' + (p > 0.45 ? 66 : 62) + '" text-anchor="middle" font-size="17">' + typo(B.eu(g)) + '</text><svg x="100" y="46" width="40" height="40" viewBox="0 0 100 100"><path d="M50 26V94" stroke="#a9682d" stroke-width="7" stroke-linecap="round"/><path d="M6 50Q10 10 50 10Q90 10 94 50Q83 40 72 50Q61 40 50 50Q39 40 28 50Q17 40 6 50Z" fill="#f0553f" stroke="#2b2140" stroke-width="4"/></svg></svg>'; }
  function but() {
    var b = B.BUTS[niv], o; bocal(0); x.ph = 'part'; o = vider();
    var l = el('div', 'prix'); (b.taux || b.parts).forEach(function (v) { var q = bouton('b etiq', '<b>' + (b.taux ? v + '\u00a0%' : typo(B.eu(v))) + '</b>', function () { son.clic(); if (!b.taux) return parierJours(v); x.taux = v; demander({ q: 'Chaque soir il reste ' + B.eu(b.reste) + '. ' + v + ' %, c’est combien ?', r: b.reste * v / 100, aide: v === 50 ? '50 %, c’est la moitié.' : v === 25 ? '25 %, c’est la moitié de la moitié.' : '10 %, c’est un dixième : ' + B.eu(b.reste / 10) + '.' }, function () { parierJours(b.reste * v / 100); }); }); q.dataset.p = v; l.appendChild(q); }); o.appendChild(l);
    dit('Chaque soir, il reste ' + B.eu(b.reste) + '. Tu voudrais ' + b.nom + ', à ' + B.eu(b.but) + '. Combien gardes-tu par jour ?');
  }
  function parierJours(part) {
    var b = B.BUTS[niv], n = 1, o = vider(), z = el('div', 'reglette'), m = el('b', ''); x.ph = 'jours'; x.part = part; function voir() { m.innerHTML = s1(n, 'jour'); }
    met(z, bouton('b', '−', function () { n = Math.max(1, n - 1); son.clic(); voir(); }, 'Un jour de moins'), m, bouton('b', '+', function () { n = Math.min(30, n + 1); son.clic(); voir(); }, 'Un jour de plus')); voir(); var ok = bouton('b fort', 'Je parie', function () { son.clic(); filer(n); }); ok.id = 'ok'; met(o, z, ok);
    dit(B.eu(part) + ' par jour, et ' + (part === b.reste ? 'rien' : B.eu(b.reste - part)) + ' pour le reste. Dans combien de jours auras-tu ' + B.eu(b.but) + ' ?');
  }
  function filer(pari) {
    var b = B.BUTS[niv], n = B.jours(b.but, x.part), k = 0, g = 0, o = vider(), c = el('p', 'compteur'); x.ph = 'filer'; o.appendChild(c); dit('Les jours passent.');
    (function un() { if (g >= b.but) return plusTard(arrivee, 500); plusTard(function () { k++; g += x.part; bocal(g); son.piece(); c.innerHTML = '<b>Jour ' + k + '</b><span>' + typo(B.eu(g)) + '</span>'; un(); }, n > 8 ? 260 : 520); })();
    function arrivee() {
      var o = vider(), l = el('div', 'choix2'); x.ph = 'pluie'; o.appendChild(el('p', 'ruse', typo((pari === n ? 'Pile ! ' : 'Tu avais dit ' + s1(pari, 'jour') + '. ') + 'Il fallait ' + s1(n, 'jour') + '. ' + (b.but % x.part ? 'Au jour ' + (n - 1) + ', il manquait un peu.' : B.eu(b.but) + ', c’est ' + n + ' fois ' + B.eu(x.part) + '.'))));
      B.melange([['Il paie les citrons de demain', 1], ['Il ne sert à rien', 0]]).forEach(function (q) { var w = bouton('b', typo(q[0]), function () { if (!q[1]) { if (!x.f3) note1(false); x.f3 = 1; son.oups(); secoue(w); w.disabled = true; dit('Sans client, rien n’entre. Il faut pourtant racheter des citrons.'); return; } note1(!x.f3); w.classList.add('juste'); son.bien(); plusTard(function () { finir('Garder un peu, c’est aussi pouvoir attendre le soleil.'); }, 800); }); w.dataset.bon = q[1]; l.appendChild(w); }); o.appendChild(l);
      dit('Et s’il pleut, sans aucun client ? À quoi sert le bocal ?', '');
    }
  }

  /* ---------- 6. refaire la carte ---------- */
  function carte() { x.ph = 'signes'; x.poses = {}; x.file = B.melange(['entre', 'sort', 'reste']); etaler(true); une(); }
  function etaler(vide) {
    $('scene').className = 'carte2'; $('scene').innerHTML = ''; var d = el('div', 'ensemble grand');
    ENSEMBLE.forEach(function (q, i) { var la = !vide || x.poses[q[0]], b = bouton('part boite2', '<span class="rond2 ' + (la ? q[0] : 'vide') + '">' + (la ? I.ico(q[0]) : '?') + '</span><b>' + (la ? q[1] : '&nbsp;') + '</b><span class="range2">' + (vide ? '' : (x.range[q[0]] || []).map(I.ico).join('')) + '</span>', function () { poser(q[0]); }, la ? q[1] : 'Case ' + (i + 1)); b.dataset.z = q[0]; met(d, i ? el('i', 'signe', i === 1 ? '−' : '=') : null, b); }); $('scene').appendChild(d);
  }
  function une() {
    var o = vider(), c, p; x.f4 = 0;
    if (x.ph === 'signes') { if (!x.file.length) { x.ph = 'cartes'; x.range = {}; x.file = B.melange(B.CARTES[niv]); etaler(); return une(); } c = x.file[0]; p = [ENSEMBLE.filter(function (q) { return q[0] === c; })[0][1], c]; }
    else { if (!x.file.length) return finir('Tu as refait la carte tout seul !'); c = x.file[0]; p = c; }
    var b = el('button', 'piece grande', I.ico(p[1]) + '<b>' + typo(p[0]) + '</b>'); b.type = 'button'; b.id = 'acarte'; glisser(b, '.boite2', function (z) { if (z) poser(z.dataset.z); else dit('Touche la case où elle va.'); }); o.appendChild(b);
    dit(x.ph === 'signes' ? (x.file.length === 3 ? 'La carte est vide ! À toi. ' : '') + 'Où va « ' + p[0] + ' » ?' : p[0] + ' : cela entre, cela sort, ou cela reste ?');
  }
  function poser(z) {
    if (!x.file || !x.file.length) return; var c = x.file[0], bon = x.ph === 'signes' ? c : { e: 'entre', s: 'sort', r: 'reste' }[c[2]], b = document.querySelector('.boite2[data-z="' + z + '"]');
    if (z !== bon) { if (!x.f4) note1(false); x.f4 = 1; x.fautes++; son.oups(); secoue(b); dit(x.ph === 'signes' ? 'On part de ce qui entre. On enlève ce qui sort. Que trouve-t-on à la fin ?' : bon === 'entre' ? 'Les clients paient pour cela. Les pièces arrivent.' : bon === 'sort' ? 'Pour l’avoir, tu as payé. Les pièces partent.' : 'C’est là le soir, quand tout est payé.'); return; }
    if (!x.f4) note1(true); son.bien(); x.file.shift(); if (x.ph === 'signes') { x.poses[z] = 1; etaler(true); } else { (x.range[z] = x.range[z] || []).push(c[1]); etaler(); } une();
  }

  /* ---------- 7, 8 et 9. le marché : marche.js, avec les outils d'ici ---------- */
  var MARCHE = window.EcransMarche({ $: $, $$: $$, el: el, bouton: bouton, met: met, vider: vider, plusTard: plusTard, arreter: arreter, secoue: secoue, voler: voler, note1: note1, dit: dit, typo: typo, son: son, s1: s1, bandeau: bandeau, etiquettes: etiquettes, finir: finir,
    x: function () { return x; }, niv: function () { return niv; }, cadrer: function (c) { cadre = c; cadrer(); }, attendre: function () { gele = Date.now() + 320; } });

  /* ---------- la fin d'une étape : l'ensemble revient, ce qu'on retient, une histoire ---------- */
  function finir(t, j) {
    var e = x.e, n, neuve = !fait[niv]['b-' + e.id], h = B.HISTOIRES.filter(function (q) { return q.id === e.histoire; })[0], i = B.ETAPES.indexOf(e), suite = B.ETAPES[i + 1], adresse = '', o, l;
    if (neuve) { for (n = 1; n <= niv; n++) fait[n]['b-' + e.id] = true; ecrire(CLE, { fait: fait }); try { if (window.Paquet) adresse = window.Paquet.donner(niv === 1 ? '4' : '7', 'boutique-' + niv + '-' + e.id) || ''; } catch (er) { adresse = ''; } }
    arreter(); gele = Date.now() + 450; x.ph = 'fin'; x.neuve = neuve; document.body.dataset.ecran = 'fin'; $('scene').className = 'fin2'; $('scene').innerHTML = ''; $('scene').appendChild(e.groupe ? MARCHE.ensemble() : ensemble(j)); $('scene').insertAdjacentHTML('beforeend', '<div class="fete2" aria-hidden="true">' + I.ico('citrons') + I.vendeur() + I.ico('verre') + '</div>'); if (!CALME.matches) for (n = 0; n < 9; n++) { l = el('i', 'pluie2', D.sou(n % 3 ? 100 : 200)); l.style.cssText = 'left:' + (4 + n * 11) + '%;animation-delay:' + (n * 0.13).toFixed(2) + 's'; $('scene').appendChild(l); }
    o = vider(); met(o, el('p', 'retiens', typo(e.retiens))); if (adresse) { l = el('a', 'b lien paquet', 'Ouvrir mon paquet de cartes'); l.href = adresse; o.appendChild(l); }
    if (e.id === 'carte') { o.appendChild(liens()); } if (e.id === 'rares') { o.appendChild(liensMarche()); } var p = el('div', 'choix2'); met(p, bouton('b fort', 'Une petite histoire', function () { son.clic(); histoire(h.id, suite); }), suite ? bouton('b', 'La suite', function () { son.clic(); ouvrir(suite.id); }) : bouton('b', 'La boutique', function () { son.clic(); accueil(); })); o.appendChild(p); son.bien();
    dit(t, e.retiens + (adresse ? ' Tu gagnes un paquet de cartes.' : ''));
  }
  function lien(href, t) { var a = el('a', 'b lien', typo(t)); a.href = href; return a; }
  function liens() { return met(el('div', 'liens'), lien('../jeu-tables/malin.html', 'D’autres ruses de calcul'), lien('../jeu-village/#budget', 'Et le budget d’un village ?'), niv > 1 ? lien('../univers/grandes-cartes.html#geo.mali', 'De l’or contre du sel') : null); }
  function liensMarche() { return met(el('div', 'liens'), lien('../jeu-frise/#or', 'Et si l’or n’était plus rare ? « Trop d’or ! »'), bouton('b lien', 'En vrai, au marché', function () { son.clic(); vraiMarche(); })); }

  /* ---------- les petites histoires ---------- */
  var IMG = { pieces: 'pieces1' };
  function image(h, su) { var n = IMG[h.id] || h.id; return I.ico(n + (su || h.id === 'etiquette' ? '' : 'Q')); }
  function histoires() {
    quitterAccueil(); x = null; ecran('histoires', 'Petites histoires'); if (location.hash !== '#histoires') history.replaceState(null, '', '#histoires'); var l = el('div', 'tuiles petites'); B.HISTOIRES.forEach(function (h) { var b = bouton('tuile' + (vus[h.id] ? ' faite' : ''), (vus[h.id] ? '<span class="no">' + D.coche + '</span>' : '') + image(h, vus[h.id]) + '<b>' + typo(h.nom) + '</b>', function () { son.clic(); histoire(h.id); }, h.nom + (vus[h.id] ? ', déjà lue' : '')); b.dataset.id = h.id; l.appendChild(b); }); $('outils').appendChild(l); dit('Chaque mot a une histoire. Laquelle ouvres-tu ?');
  }
  function histoire(id, suite) {
    var h = B.HISTOIRES.filter(function (q) { return q.id === id; })[0]; if (!h) return histoires(); quitterAccueil(); ecran('histoire', h.nom); x = { id: 'histoire', h: h, ph: 'question', fautes: 0 }; $('scene').className = 'histoire2'; $('scene').innerHTML = image(h, 0);
    var o = $('outils'), l = el('div', 'choix1'); B.melange(h.choix.map(function (t, i) { return [t, i]; })).forEach(function (q) { var b = bouton('b', typo(q[0]), function () { son.clic(); repondre(q[1] === h.bon, q[0]); }); b.dataset.bon = q[1] === h.bon ? 1 : 0; l.appendChild(b); }); o.appendChild(l); dit(h.q, h.choix.join(', ou ') + ' ?');
    function repondre(ok) {
      x.ph = 'reponse'; vus[id] = 1; journal(); $('scene').innerHTML = image(h, 1); $('scene').insertAdjacentHTML('beforeend', '<span class="date2">' + typo(h.date) + '</span>' + (h.legende ? '<span class="legende2">Légende</span>' : '')); var o = vider(), i = B.HISTOIRES.indexOf(h), pas = B.HISTOIRES.filter(function (q) { return !vus[q.id]; })[0], p = el('div', 'choix2'); gele = Date.now() + 400;
      met(o, el('p', 'plus2', typo(h.plus))); if (niv > 1) { var a = lien(h.src, 'La source'); a.target = '_blank'; a.rel = 'noopener'; a.classList.add('source2'); o.appendChild(a); }
      if (id === 'salaire' && niv > 1) o.appendChild(lien('../univers/grandes-cartes.html#geo.mali', 'De l’or contre du sel, au Mali'));
      met(p, suite ? bouton('b fort', 'La suite', function () { son.clic(); ouvrir(suite.id); }) : pas ? bouton('b fort', 'Une autre', function () { son.clic(); histoire(pas.id); }) : null, bouton('b', suite ? 'La boutique' : 'Toutes', function () { son.clic(); if (suite) accueil(); else histoires(); })); o.appendChild(p); if (ok) son.bien(); dit((ok ? 'Oui ! ' : 'Pas tout à fait. ') + h.rep, h.plus); void i;
    }
  }

  /* ---------- en vrai, à la maison ---------- */
  function vrai() {
    quitterAccueil(); x = null; ecran('vrai', 'En vrai, à la maison'); if (location.hash !== '#maison') history.replaceState(null, '', '#maison'); $('scene').className = 'histoire2'; $('scene').innerHTML = I.ico('citron') + I.ico('sucre') + I.ico('verre');
    met($('outils'), el('ol', 'recette', ['Avec un grand, presse 2 citrons. Ajoute 1 litre d’eau et un peu de sucre.', niv === 1 ? 'Sers la famille. Combien de verres as-tu remplis ?' : 'Cherche ce que les citrons et le sucre ont coûté. Écris-le.', niv === 1 ? 'Compte les citrons : combien de verres pour un citron ?' : niv === 2 ? 'Partage ce prix par le nombre de verres. Un verre revient à combien ?' : 'Calcule le prix d’un verre, puis ajoute 20 %. Quel prix écrirais-tu ?'].map(function (t) { return '<li>' + typo(t) + '</li>'; }).join('')), liens(), bouton('b fort', 'La boutique', function () { son.clic(); accueil(); }));
    dit('Fais une vraie limonade pour ta famille. À faire avec un grand.', $$('.recette li').map(function (q) { return q.textContent; }).join(' '));
  }

  function vraiMarche() {
    quitterAccueil(); x = null; ecran('vrai', 'En vrai, au marché'); if (location.hash !== '#marche') history.replaceState(null, '', '#marche'); $('scene').className = 'histoire2'; $('scene').innerHTML = I.ico('voisin') + I.ico('panier') + I.ico('leprix');
    met($('outils'), el('ol', 'recette', (niv === 1 ? ['Avec un grand, choisis un fruit. Cherche le même à deux stands.', 'Devine d’abord : où est-il le moins cher ? Puis lisez les étiquettes.', 'Pourquoi acheter ici plutôt que là ? Le prix, le goût, le sourire ?'] :
      ['Avec un grand, choisis un fruit vendu au kilo. Devine son prix, puis lis-le à trois stands, et note-le.', niv === 2 ? 'Le même prix partout ? Si non, cherche ce qui change : la taille, le pays, la saison.' : 'Compare le plus cher et le moins cher. Combien d’écart pour un kilo ? Cherche pourquoi : la taille, le pays, la saison.', 'Demande à un vendeur : « Ce prix change-t-il dans l’année ? Quand, et pourquoi ? »']).map(function (t) { return '<li>' + typo(t) + '</li>'; }).join('')), met(el('div', 'liens'), lien('../jeu-frise/#or', 'L’histoire de « Trop d’or ! »')), bouton('b fort', 'La boutique', function () { son.clic(); accueil(); }));
    dit('Va voir comment sont les prix en vrai. À faire avec un grand.', $$('.recette li').map(function (q) { return q.textContent; }).join(' '));
  }

  /* ---------- départ ---------- */
  $('maison').onclick = function () { son.clic(); if (x && x.id === 'histoire') histoires(); else accueil(); };
  addEventListener('pagehide', taire); document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  function route() { var h = location.hash.slice(1); if (h === 'histoires') histoires(); else if (h === 'maison') vrai(); else if (h === 'marche') vraiMarche(); else if (B.HISTOIRES.some(function (q) { return 'h-' + q.id === h; })) histoire(h.slice(2)); else if (B.ETAPES.some(function (q) { return q.id === h; })) ouvrir(h); else accueil(); }
  addEventListener('hashchange', route); majSon(); route();
  window.PageBoutique = { etat: function () { return { x: x, S: S, niv: niv, fait: fait, vus: vus, ecran: document.body.dataset.ecran }; }, ouvrir: ouvrir, histoire: histoire, accueil: accueil, parle: parle };
})();
