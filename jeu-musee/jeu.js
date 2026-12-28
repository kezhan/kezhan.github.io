/* Le musée du monde : la frise à faire glisser, la salle où une œuvre se découvre par un geste, et « Qui a inspiré qui ? ».
 * Les œuvres sont dans oeuvres.js, les dix gestes dans gestes.js, les soixante salles dans salles-*.js, les dessins dans dessins.js, la voix dans voix.js.
 * Gardé sur l'appareil : musee-v1 { faits: { œuvre: 1, fils: 1 } } (joueurs.js en fait des points) ; musee-v1-journal { muet, vues, fils } : « Je l'ai vue en vrai » et les fils trouvés, sans points.
 * Tout est ouvert. L'œuvre qui brille suit le niveau (Joueurs.difficulte), jamais affiché. La bulle et la voix sont le même texte. */
(function () {
  'use strict';
  var M = window.Musee, D = window.Dessins, G = window.Gestes, R = window.Salles, V = window.Vraies || {}, S = window.Son, J = window.Joueurs, CLE = 'musee-v1', JOURNAL = 'musee-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches, graine = /[?&]graine=(\d+)/.exec(location.search);
  var alea = graine ? D.alea(+graine[1]) : Math.random, $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits, carnet = { muet: false, vues: {}, fils: {} }, lj = lire(JOURNAL);
  M.L.forEach(function (x) { if (lu && lu[x.id] === 1) memo.faits[x.id] = 1; if (lj.vues && lj.vues[x.id] === 1) carnet.vues[x.id] = 1; }); if (lu && lu.fils === 1) memo.faits.fils = 1; M.FILS.forEach(function (f) { var k = f[0] + '-' + f[1]; if (lj.fils && lj.fils[k] === 1) carnet.fils[k] = 1; }); S.muet = carnet.muet = lj.muet === true;
  function insec(t) { return t.replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (\d{3})/g, '$1\u202f$2'); }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(t); b.onclick = f; return b; }
  function trouvees() { return M.L.filter(function (x) { return memo.faits[x.id]; }).length; }

  /* ---------- Safran parle ---------- */
  var dernier = '', humeur = '';
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.safran(h); } }
  function dit(t, h) { dernier = t; $('#bulle').textContent = insec(t); visage(h || 'content'); S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier, true); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = carnet.muet = !S.muet; if (S.muet) S.couper(); garder(JOURNAL, carnet); boutonSon(); };

  /* ---------- les petites images : l'œuvre finie, jouée d'avance par la solution ; en gris tant qu'elle n'est pas découverte ---------- */
  var images = {}, tour = 0, dessins = 0;
  // chaque dessin a ses propres noms de dégradés : le navigateur garde parfois l'ancien quand deux portent le même
  function propre(s) { var n = '_' + (++dessins); return s.replace(/ id="(\w+)"/g, ' id="$1' + n + '"').replace(/url\(#(\w+)\)/g, 'url(#$1' + n + ')'); }
  function image(id, finie) {
    var k = id + (finie ? 1 : 0); if (images[k]) return images[k]; var fin = false, n = 0, rien = function () {}, e = G[M.un(id).geste](R[id], { alea: D.alea(3), fort: false, dire: rien, bruit: rien, note: rien, glisse: rien, taire: rien, erreur: rien, change: rien, apres: function (ms, f) { f(); }, apresVoix: rien, gagne: function () { fin = true; } }), s;
    if (finie || !/^(gratter|ordonner)$/.test(M.un(id).geste)) while (!fin && n++ < 200) { s = e.solution(); if (!s) break; e.bas(s[0][0], s[0][1]); s.slice(1).forEach(function (q) { e.bouge(q[0], q[1]); }); s = s[s.length - 1]; e.haut(s[0], s[1]); if (e.repos) e.repos(); }
    return (images[k] = '<svg viewBox="0 0 360 300" aria-hidden="true">' + propre(e.svg()) + '</svg>');
  }
  var guetteur = window.IntersectionObserver ? new IntersectionObserver(function (l) { l.forEach(function (q) { if (q.isIntersecting) { guetteur.unobserve(q.target); peindre(q.target); } }); }, { rootMargin: '120px 260px' }) : null;
  // le mur montre les vraies œuvres (vraies.js) : en gris d'abord, en couleurs une fois découvertes ; notre dessin sert à jouer
  function vraie(id) { var v = V[id]; return v ? '<img src="vraies/' + id + '-p.webp" alt="" decoding="async" draggable="false">' : ''; }
  function peindre(z) { if (z.isConnected && !z.firstChild) z.innerHTML = vraie(z.dataset.image) || image(z.dataset.image, !!memo.faits[z.dataset.image]); }
  function accrocher(z) { qsa('[data-image]', z).forEach(function (q) { if (guetteur) guetteur.observe(q); else peindre(q); }); }
  function cadre(x, plus) { var f = memo.faits[x.id]; return '<button type="button" class="cadre' + (f ? ' faite' : '') + (plus || '') + '" data-va="' + x.id + '" data-art="' + x.art + '" style="--art:' + M.ARTS[x.art][1] + '"><span class="toile" data-image="' + x.id + '"></span><i class="pastille">' + D.picto(x.art) + '</i><b>' + insec(COURT[x.id] || x.titre) + '</b>' + (carnet.vues[x.id] ? '<span class="vue" role="img" aria-label="Vue en vrai">' + OEIL + '</span>' : '') + '</button>'; }
  var COURT = { prelude: 'Un prélude de Bach', seurat: 'Un dimanche à la Grande Jatte', qingming: 'Le jour de Qingming', olmeque: 'Les têtes olmèques', gizeh: 'La pyramide de Gizeh', kahlo: 'Frida Kahlo', ahmed: 'Le prince Ahmed', train: 'Un train en gare', petitenuit: 'Petite musique de nuit', wayang: 'Le théâtre wayang', ndebele: 'Les maisons ndébélées', vague: 'La Grande Vague' };      // sous le cadre, la place est petite
  var PORTE = '<svg viewBox="0 0 120 150" aria-hidden="true">' + D.p('M8 150V62C8 -10 112 -10 112 62V150Z', '#e9b73a', '#a87a1c', 3) + D.p('M18 150V64C18 6 102 6 102 64V150Z', '#bfe6f7') + D.c(76, 48, 11, '#fff3b0') + D.p('M18 92Q40 74 62 90T102 84V150H18Z', '#7fbf6a') + D.p('M60 88C48 98 80 108 58 120C44 130 62 140 44 150H92C98 136 76 130 82 118C90 104 60 98 66 88Z', '#4aa3d8') + '</svg>';
  var OEIL = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M2.500 12C6 6.500 18 6.500 21.500 12 18 17.500 6 17.500 2.500 12z"/><circle cx="12" cy="12" r="3"/></svg>';

  /* ---------- le musée : une longue frise, de la plus vieille œuvre à la plus jeune ---------- */
  var art = '', place = null;
  function conseil() {
    var n = null, l = M.L.filter(function (x) { return !memo.faits[x.id]; }); try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } if (n === null || n === undefined) n = 4;
    return l.filter(function (x) { return x.niv >= n - 1; }).sort(function (a, b) { return a.niv - b.niv || a.an - b.an; })[0] || l.slice().sort(function (a, b) { return b.niv - a.niv || a.an - b.an; })[0] || null;
  }
  function ecran(nom) { quitter(); $('#voisines').innerHTML = ''; document.body.className = 'e-' + nom; document.body.dataset.ecran = nom; $('#accueil').hidden = nom !== 'accueil'; $('#stand').hidden = nom !== 'stand'; $('#fils').hidden = nom !== 'fils'; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; if (nom !== 'accueil') $('#accueil').innerHTML = ''; if (nom !== 'fils') $('#fils').innerHTML = ''; if (nom !== 'stand') $('#scene').innerHTML = ''; scrollTo(0, 0); }
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } }
  function accueil() {
    ecran('accueil'); adresse(''); var n = trouvees(), ici = conseil(); $('#titre').textContent = 'Le musée du monde';
    $('#accueil').innerHTML = '<div id="arts" role="group" aria-label="Les arts"><button type="button" class="art" data-art="" style="--art:#3a3358"><b>Tout</b></button>' + Object.keys(M.ARTS).map(function (a) { return '<button type="button" class="art" data-art="' + a + '" style="--art:' + M.ARTS[a][1] + '">' + D.picto(a) + '<b>' + M.ARTS[a][0] + '</b></button>'; }).join('') + '</div>'
      + '<div id="frise" tabindex="0" role="group" aria-label="La frise des œuvres">' + M.EPOQUES.map(function (e, i) { return '<section class="salle" data-e="' + e[0] + '" style="--mur:' + e[3] + ';--clair:' + e[4] + '"><h2><span>' + e[1] + '</span></h2><div class="mur">' + M.L.filter(function (x) { return M.epoque(x) === e; }).map(function (x) { return cadre(x, x === ici ? ' ici' : ''); }).join('') + '</div></section>'; }).join('') + '<section class="salle porte" style="--mur:#3a5a8c;--clair:#9cc8e8"><h2><span>Et après ?</span></h2><a href="../univers/temps.html">' + PORTE + '<b>La rivière du temps</b></a></section></div>'
      + '<nav id="temps" aria-label="Les époques">' + M.EPOQUES.map(function (e) { return '<button type="button" data-e="' + e[0] + '" style="--mur:' + e[3] + '"><span>' + e[1] + '</span></button>'; }).join('') + '</nav>'
      + '<div class="bas"><p id="compte" role="img" aria-label="' + n + ' œuvres découvertes sur ' + M.L.length + '"><span style="width:' + 100 * n / M.L.length + '%"></span><b>' + n + ' / ' + M.L.length + '</b></p><button type="button" class="gros un" id="versfils">Qui a inspiré qui ?</button></div>';
    var F = $('#frise'); accrocher(F); qsa('.cadre', F).forEach(function (b) { b.onclick = function () { if (!glisse.a) ouvrir(b.dataset.va); }; }); qsa('.art').forEach(function (b) { b.onclick = function () { filtrer(b.dataset.art, true); }; }); $('#versfils').onclick = function () { fils(); };
    qsa('#temps button').forEach(function (b, i) { b.onclick = function () { var s = qsa('.salle', F).filter(function (q) { return q.dataset.e === b.dataset.e; })[0]; aller(s.offsetLeft); dit(M.EPOQUES[i][1] + '.'); }; }); F.addEventListener('scroll', ou); filtrer(art);
    tailler(); var c = $('.cadre.ici'); if (place !== null) F.scrollLeft = place; else if (c) F.scrollLeft = c.offsetLeft - (F.clientWidth - c.offsetWidth) / 2; ou();
    dit(n === M.L.length ? 'Tout le musée est en couleurs ! Tu peux refaire l’œuvre que tu veux.' : n ? 'Te revoilà ! Fais glisser le musée. L’œuvre qui brille est pour toi, mais choisis celle que tu veux.' : 'Bonjour, je suis Safran ! Mes œuvres ont perdu leurs couleurs. Touche celle qui brille, ou fais glisser le musée.');
  }
  // les cadres prennent toute la place du mur : une rangée sur un petit écran, deux sur un grand
  function tailler() { var F = $('#frise'); if (!F) return; var h = F.clientHeight, r = h < 380 ? 1 : 2, grand = innerWidth >= 900 && innerHeight >= 600, l = ((h - (h < 220 ? 54 : 66)) / r - (grand ? 58 : 50)) * 1.2; F.style.setProperty('--l', Math.round(Math.max(96, Math.min(innerWidth < 620 ? 210 : 270, l))) + 'px'); F.style.setProperty('--r', r); }
  window.addEventListener('resize', tailler);
  function aller(x) { var F = $('#frise'); try { F.scrollTo({ left: x, behavior: CALME || VITE ? 'auto' : 'smooth' }); } catch (e) { F.scrollLeft = x; } }
  function ou() { var F = $('#frise'); if (!F) return; place = F.scrollLeft; var l = qsa('.salle:not(.porte)', F), k = l[0], x = F.scrollLeft + Math.min(F.clientWidth * 0.4, 140); l.forEach(function (s) { if (s.offsetWidth && s.offsetLeft <= x) k = s; }); if (F.scrollLeft + F.clientWidth >= F.scrollWidth - 4) k = l.filter(function (s) { return s.offsetWidth; }).pop() || k; qsa('#temps button').forEach(function (b) { b.setAttribute('aria-current', b.dataset.e === k.dataset.e); }); }
  function filtrer(a, parle) {
    art = a; qsa('.art').forEach(function (b) { b.setAttribute('aria-pressed', b.dataset.art === a); }); qsa('.cadre').forEach(function (b) { b.hidden = !!a && b.dataset.art !== a; }); qsa('.salle:not(.porte)').forEach(function (s) { var vide = !qsa('.cadre:not([hidden])', s).length; s.hidden = vide; $('#temps [data-e="' + s.dataset.e + '"]').disabled = vide; });
    if (parle) { $('#frise').scrollLeft = 0; ou(); var l = M.L.filter(function (x) { return !a || x.art === a; }), n = l.filter(function (x) { return memo.faits[x.id]; }).length; dit(a ? M.ARTS[a][0] + ' : ' + l.length + ' œuvres' + (n ? ', et tu en as découvert ' + n + '.' : ' à découvrir.') : 'Voici tout le musée.'); }
  }
  // à la souris, la frise se tire aussi ; au doigt, elle glisse toute seule
  var glisse = { a: false }; document.addEventListener('pointerdown', function (ev) { var F = ev.target.closest && ev.target.closest('#frise'); glisse = { a: false }; if (F && ev.pointerType === 'mouse') glisse = { a: false, x: ev.clientX, s: F.scrollLeft, F: F }; });
  window.addEventListener('pointermove', function (ev) { if (!glisse.F) return; if (Math.abs(ev.clientX - glisse.x) > 6) glisse.a = true; if (glisse.a) glisse.F.scrollLeft = glisse.s - (ev.clientX - glisse.x); }); window.addEventListener('pointerup', function () { glisse.F = null; });
  $('#maison').onclick = function () { accueil(); };

  /* ---------- une salle : le geste ---------- */
  var x = null, m = null, fautes = 0, fini = false, prise = false, repos = 0, curseur = null, tenu = false, dessine = false;
  function quitter() { tour++; clearTimeout(repos); S.taire(); x = m = curseur = null; prise = tenu = fini = false; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  function note(juste) { if (J && J.resultat) try { J.resultat(juste); } catch (e) { /* sans joueur */ } }
  function outil(o) {
    var ici = tour; return { alea: alea, fort: fort(), dire: function (t) { dit(t, 'cherche'); }, bruit: S.bruit, note: S.note, glisse: S.glisse, taire: S.taire, apres: apres, change: scene, apresVoix: function (f) { if (VITE) apres(20, f); else S.apresVoix(function () { if (ici === tour) f(); }); },
      erreur: function (vraie) { if (vraie && !fautes) { fautes = 1; note(false); } }, gagne: function (oui) { gagner((oui ? oui + ' ' : '') + o.bravo); } };
  }
  function fort() { try { return J && J.difficulte && J.difficulte() >= x.niv + 3; } catch (e) { return false; } }
  function ouvrir(id) {
    var y = M.un(id); if (!y) return accueil(); ecran('stand'); x = y; fautes = 0; adresse(id); $('#titre').textContent = insec(x.titre); document.body.style.setProperty('--ton', M.ARTS[x.art][1]); $('#scene').setAttribute('aria-label', x.titre + '. Flèches pour bouger, Entrée pour toucher.');
    m = G[x.geste](R[id], outil(R[id])); peinture(); outils(); voisines(); dit(R[id].dit, 'cherche'); if (m.debut) m.debut();
  }
  // téléphone debout : sous l'œuvre, le mur continue, avec celle d'avant et celle d'après (style.css les cache ailleurs)
  function voisines() {
    var i = M.L.indexOf(x), z = $('#voisines'); z.innerHTML = [i ? i - 1 : 2, i < M.L.length - 1 ? i + 1 : i - 2].sort(function (a, b) { return a - b; }).map(function (k) { return cadre(M.L[k]); }).join('');
    qsa('.cadre', z).forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; }); accrocher(z);
  }
  function scene() { if (dessine || !m) return; dessine = true; var f = function () { dessine = false; peinture(); }; if (VITE) f(); else requestAnimationFrame(f); }
  function peinture() { if (!m) return; $('#scene').innerHTML = '<svg viewBox="0 0 360 300" aria-hidden="true">' + propre(m.svg()) + (curseur && !fini ? D.g('translate(' + D.n(curseur[0]) + ' ' + D.n(curseur[1]) + ')', D.c(0, 0, 13, 'none', '#fff', 6) + D.c(0, 0, 13, tenu ? 'rgba(255,207,63,.6)' : 'none', '#1f5fae', 3)) : '') + '</svg>'; }
  function outils() { var z = $('#outils'); z.innerHTML = ''; if (!m || !m.outils) return; m.outils().forEach(function (q) { z.appendChild(bouton(q.nom, '', function () { if (fini) return; q.f(); scene(); })); }); }
  function gagner(texte) {
    fini = true; if (!fautes) note(true); curseur = null; prise = false; S.glisse(0); if (!memo.faits[x.id]) { memo.faits[x.id] = 1; garder(CLE, memo); } S.bruit('juste'); outils(); scene(); dit(texte, 'bravo'); $('#scene').classList.add('fete'); $('#outils').innerHTML = ''; $('#outils').appendChild(bouton('Découvrir l’œuvre', 'un', fiche)); 
    var ici = tour; if (VITE) return; S.apresVoix(function () { if (ici === tour) setTimeout(function () { if (ici === tour && $('#feuille').hidden) fiche(); }, S.muet ? 2600 : 500); });
  }
  var zone = $('#scene');
  function point(ev) { var s = zone.firstChild.getBoundingClientRect(), q = Math.min(s.width / 360, s.height / 300); return [(ev.clientX - s.left - (s.width - 360 * q) / 2) / q, (ev.clientY - s.top - (s.height - 300 * q) / 2) / q]; }
  function poser() { clearTimeout(repos); if (!m || !m.repos) return; var ici = tour; repos = setTimeout(function () { if (ici === tour && m && !prise && !fini) { m.repos(); scene(); } }, VITE ? 40 : 550); }      // passer sur la bonne place ne suffit pas : on attend que le doigt s'arrête
  zone.addEventListener('pointerdown', function (ev) { if (!m || fini || ev.button > 0 || prise) return; ev.preventDefault(); curseur = null; prise = ev.pointerId === undefined ? true : ev.pointerId + 1; var p = point(ev); try { zone.setPointerCapture(ev.pointerId); } catch (e) { /* vieux navigateur */ } m.bas(p[0], p[1]); scene(); });
  zone.addEventListener('pointermove', function (ev) { if (!m || !prise || fini || prise !== ev.pointerId + 1) return; var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : [], i, p; if (!l.length) l = [ev]; for (i = 0; i < l.length && m && !fini; i++) { p = point(l[i]); m.bouge(p[0], p[1]); } scene(); });
  function lache(ev) { if (!prise || prise !== ev.pointerId + 1) return; prise = false; if (!m) return; var p = point(ev); if (!fini) m.haut(p[0], p[1]); scene(); poser(); } zone.addEventListener('pointerup', lache); zone.addEventListener('pointercancel', lache);
  // au clavier : les flèches règlent, tracent ou tournent ; ailleurs elles mènent un rond bleu, Entrée touche (ou prend, puis lâche)
  zone.addEventListener('keydown', function (ev) {
    var d = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key], va = ev.key === 'Enter' || ev.key === ' '; if (!m || fini || !d && !va) return; ev.preventDefault();
    if (m.fleche) { m.fleche(d ? d[0] : 1, d ? d[1] : 0); scene(); poser(); return; } if (!curseur) { curseur = [180, 150]; scene(); if (d) return; } var direct = /^(chercher|paver|rejouer|ordonner)$/.test(x.geste);
    if (d) { var a = curseur; curseur = [Math.max(4, Math.min(356, a[0] + d[0] * 12)), Math.max(4, Math.min(296, a[1] + d[1] * 12))]; if (direct && R[x.id].nuit) { m.bas(a[0], a[1]); m.bouge(curseur[0], curseur[1]); m.haut(curseur[0], curseur[1]); } else if (tenu) m.bouge(curseur[0], curseur[1]); }
    else if (direct) { m.bas(curseur[0], curseur[1]); if (m && !fini) m.haut(curseur[0], curseur[1]); } else if (tenu) { tenu = false; m.haut(curseur[0], curseur[1]); } else { tenu = true; m.bas(curseur[0], curseur[1]); } scene();
  });

  /* ---------- la fiche : la vraie œuvre, ce que c'est, pourquoi elle compte ---------- */
  function credit(v) { return '<small class="credit">' + insec(v.quoi) + '. ' + insec(v.par) + ', <a href="' + v.page + '" target="_blank" rel="noopener">' + v.lic + '</a></small>'; }
  function tableau(y) { var v = V[y.id]; return v ? '<button type="button" id="voirgrand" class="vraie" aria-label="Voir en grand : ' + v.quoi.replace(/"/g, '') + '"><img src="vraies/' + y.id + '.webp" alt="' + v.quoi.replace(/"/g, '') + '" width="' + v.t[0] + '" height="' + v.t[1] + '"><i aria-hidden="true">' + LOUPE + '</i></button>' : '<span class="toile">' + image(y.id, true) + '</span>'; }
  function grand(y) {
    var v = V[y.id], z = document.createElement('div'), av = document.activeElement; z.id = 'grand'; z.setAttribute('role', 'dialog'); z.setAttribute('aria-modal', 'true'); z.setAttribute('aria-label', v.quoi);
    z.innerHTML = '<div class="toute"><img src="vraies/' + y.id + '.webp" alt="' + v.quoi.replace(/"/g, '') + '"></div>' + credit(v); // trois questions pour regarder, sans bonne ni mauvaise réponse (Housen et Yenawine, « Visual Thinking Strategies » ; joueurs/pedagogies.html)
    var Q = ['Que se passe-t-il dans cette image ?', 'Qu’est-ce que tu vois qui te fait dire ça ?', 'Que peux-tu trouver d’autre ?'], k = 0, lue = dernier, w = document.createElement('p'), bas = document.createElement('div'), n = bouton('Et puis ?', 'puis', function () { k = (k + 1) % 3; question(); }); w.className = 'regarde'; w.setAttribute('aria-live', 'polite'); bas.className = 'basgrand'; z.insertBefore(w, z.lastChild);
    function question() { w.textContent = insec(Q[k]); dernier = Q[k]; S.dire(Q[k]); } bas.appendChild(n); z.appendChild(bas);
    var b = bouton('Fermer', 'un', fermer); b.id = 'fermegrand'; bas.appendChild(b); $('#feuille').appendChild(z); b.focus({ preventScroll: true });
    function fermer() { S.taire(); dernier = lue; z.remove(); if (av && av.isConnected) av.focus({ preventScroll: true }); } z.onclick = function (ev) { if (ev.target === z || ev.target.closest('.toute')) fermer(); }; z.onkeydown = function (ev) { if (ev.key === 'Escape') fermer(); else if (ev.key === 'Tab') { ev.preventDefault(); (document.activeElement === b ? n : b).focus(); } }; question();
  }
  var LOUPE = '<svg viewBox="0 0 24 24"><circle cx="10.500" cy="10.500" r="6.500"/><path d="M15.500 15.500L21 21M10.500 7.500v6M7.500 10.500h6"/></svg>';
  function suivante(y) { var i = M.L.indexOf(y), l = M.L.slice(i + 1).concat(M.L.slice(0, i)).filter(function (q) { return !memo.faits[q.id]; }), c = conseil(); return !l.length ? null : art ? l.filter(function (q) { return q.art === art; })[0] || c : c && c !== y ? c : l[0]; }
  function fiche() {
    if (!x || !$('#feuille').hidden) return; var y = x, s = suivante(y), fil = M.FILS.filter(function (f) { return f[0] === y.id || f[1] === y.id; })[0], F = $('#feuille'), n = trouvees(), v = !!carnet.vues[y.id];
    F.innerHTML = '<div class="carton' + (V[y.id] ? ' avecvraie' : '') + '" style="--art:' + M.ARTS[y.art][1] + '"><div class="haut">' + tableau(y) + '<div><h2>' + insec(y.titre) + '</h2><p class="qui">' + insec(y.quand + ' · ' + y.qui + ' · ' + y.pays) + '</p></div></div><p class="quoi">' + insec(y.quoi) + '</p><p class="pour">' + insec(y.pour) + '</p><p class="voir">' + OEIL + '<span>' + insec(y.voir) + '</span></p>' + (V[y.id] ? credit(V[y.id]) : '<small class="credit">Notre dessin : cette œuvre est encore protégée, on ne peut pas la copier ici.</small>') + '<div class="rang" id="fbs"></div><div class="liens"></div></div>';
    if (V[y.id]) $('#voirgrand').onclick = function () { grand(y); }; $('#scene').innerHTML = ''; F.hidden = false; var z = $('#fbs'), a = bouton(s ? 'Une autre œuvre' : 'Le musée', 'un', function () { if (s) ouvrir(s.id); else accueil(); }), b = bouton('Je l’ai vue en vrai', 'vrai', function () { v = !v; if (v) carnet.vues[y.id] = 1; else delete carnet.vues[y.id]; garder(JOURNAL, carnet); b.setAttribute('aria-pressed', v); S.dire(v ? 'Quelle chance ! C’est noté dans ta collection.' : 'D’accord, c’est effacé.'); }), r = bouton('Réécouter', '', function () { S.dire(dernier); }), mu = bouton('Le musée', '', function () { accueil(); });
    b.setAttribute('aria-pressed', v); a.id = 'suite'; b.id = 'vrai'; b.insertAdjacentHTML('afterbegin', OEIL); (s ? [a, b, r, mu] : [a, b, r]).forEach(function (q) { z.appendChild(q); });
    var l = $('.liens'), e = bouton('La refaire', 'lien', function () { ouvrir(y.id); }); l.appendChild(e); if (fil) l.appendChild(bouton('Suis le fil : qui a inspiré qui ?', 'lien fil', function () { fils(fil); })); if (y.jeu) l.insertAdjacentHTML('beforeend', '<a href="../' + y.jeu[0] + '/">' + insec(y.jeu[1]) + '</a>'); a.focus({ preventScroll: true });
    dernier = (V[y.id] ? V[y.id].dit + ' ' : '') + y.titre + '. ' + y.quand + ', ' + y.pays + '. ' + y.quoi + ' ' + y.pour + ' Où la trouver ? ' + y.voir + (n === M.L.length ? ' Tout le musée est en couleurs !' : ' Et maintenant, touche : ' + (s ? 'Une autre œuvre.' : 'Le musée.')); S.dire(dernier);
  }

  /* ---------- qui a inspiré qui ? ---------- */
  function cle(f) { return f[0] + '-' + f[1]; } function vignette(id, cl) { var y = M.un(id); return '<span class="toile ' + (cl || '') + '" style="--art:' + M.ARTS[y.art][1] + '">' + (vraie(id) || image(id, true)) + '</span>'; }
  function nbFils() { return Object.keys(carnet.fils).length; } function prochain() { return M.FILS.filter(function (f) { return !carnet.fils[cle(f)]; })[0]; }
  function fils(f) {
    ecran('fils'); $('#titre').textContent = insec('Qui a inspiré qui ?'); if (f) return manche(f); adresse('fils'); var p = prochain(), n = nbFils();
    $('#fils').innerHTML = '<div class="toileau">' + M.FILS.map(function (q, i) { var ok = carnet.fils[cle(q)], a = M.un(q[0]), b = M.un(q[1]); return '<button type="button" class="paire' + (ok ? ' nouee' : '') + (q === p ? ' ici' : '') + '" data-f="' + i + '" aria-label="' + a.titre + (ok ? ' et ' + b.titre : '') + '">' + vignette(q[0]) + '<i class="fil' + (q[2] ? '' : ' peut') + '"></i>' + (ok ? vignette(q[1]) : '<span class="toile vide">?</span>') + '</button>'; }).join('') + '</div>';
    qsa('.paire').forEach(function (b) { b.onclick = function () { var q = M.FILS[+b.dataset.f]; if (carnet.fils[cle(q)]) { place2(b); dit(q[3], 'bravo'); } else fils(q); }; });
    dit(!p ? 'Tous les fils sont noués ! Touche une paire pour réécouter son histoire.' : n ? 'Encore ' + (12 - n) + (12 - n > 1 ? ' fils' : ' fil') + ' à nouer. Touche la paire qui brille, ou celle que tu veux.' : 'Les artistes se donnent des idées, même à des siècles de distance ! Touche une œuvre, et trouve à qui elle a donné une idée.');
  }
  function place2(b) { qsa('.paire').forEach(function (q) { q.classList.toggle('lue', q === b); }); }
  function manche(f) {
    var de = M.un(f[0]), vers = M.un(f[1]), l = D.melange([f[1]].concat(f[4]), alea), rate = 0, pris = false; document.body.dataset.ecran = 'manche';
    $('#fils').innerHTML = '<div class="manche"><div class="source">' + vignette(f[0], 'grande') + '<b>' + insec(de.titre) + '</b></div><svg id="brin" aria-hidden="true"><path d=""/></svg><div class="choix">' + l.map(function (id) { return '<button type="button" class="cadre faite" data-id="' + id + '">' + vignette(id) + '<b>' + insec(COURT[id] || M.un(id).titre) + '</b></button>'; }).join('') + '</div><div class="rang" id="noue"></div></div>';
    dit((f[2] ? 'Cette œuvre a donné une idée à quelqu’un. À l’artiste de quelle autre : ' : 'Cette œuvre a peut-être donné une idée à quelqu’un. À l’artiste de quelle autre : ') + l.map(function (id, i) { return (i === 2 ? 'ou ' : '') + M.un(id).titre; }).join(', ') + ' ?', 'cherche');
    qsa('.choix .cadre').forEach(function (b) {
      b.onclick = function () {
        if (pris) return; if (b.dataset.id !== f[1]) { b.disabled = true; b.classList.add('faux'); S.bruit('non'); if (!rate++) note(false); dit(rate > 1 ? 'Il n’en reste qu’une !' : M.un(b.dataset.id).an < de.an - 100 ? 'Pas celle-là : elle est plus vieille ! L’idée voyage du passé vers l’avenir.' : 'Pas celle-là. Pense aux histoires, aux gestes, aux images qui se ressemblent.', 'cherche'); return; }
        pris = true; if (!rate) note(true); b.classList.add('bon'); carnet.fils[cle(f)] = 1; garder(JOURNAL, carnet); var tout = !prochain(); if (tout && !memo.faits.fils) { memo.faits.fils = 1; garder(CLE, memo); } S.bruit('juste'); brin(b);
        dit('Oui, ' + vers.titre + ' ! ' + f[3], 'bravo'); var z = $('#noue'), s = bouton(tout ? 'Voir tous les fils' : 'Un autre fil', 'un', function () { fils(prochain()); }); s.id = 'autrefil'; z.appendChild(s); z.appendChild(bouton('Tous les fils', '', function () { fils(); })); if (tout) z.lastChild.remove(); s.focus({ preventScroll: true });
      };
    });
  }
  function brin(b) { var s = $('#brin'), Z = $('.manche').getBoundingClientRect(), T = $('.source .toile').getBoundingClientRect(), q = $('.source').getBoundingClientRect(), r = b.querySelector('.toile').getBoundingClientRect(), couche = q.right < r.left, x1 = q.left + q.width / 2, y1 = couche ? T.top : q.bottom, x2 = r.left + r.width / 2, y2 = r.top; x1 -= Z.left; x2 -= Z.left; y1 -= Z.top; y2 -= Z.top; s.firstChild.setAttribute('d', couche ? 'M' + x1 + ' ' + y1 + 'C' + (x1 + 40) + ' ' + (y1 - 26) + ' ' + (x2 - 40) + ' ' + (y2 - 34) + ' ' + x2 + ' ' + y2 : 'M' + x1 + ' ' + y1 + 'C' + x1 + ' ' + (y1 + 60) + ' ' + x2 + ' ' + (y2 - 60) + ' ' + x2 + ' ' + y2); }

  function route() { var h = location.hash.slice(1); if (h === 'fils') fils(); else if (M.un(h)) ouvrir(h); else accueil(); }
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (h && (!x || x.id !== h)) route(); });
  window.MuseeJeu = { ouvrir: ouvrir, accueil: accueil, fils: fils, conseil: conseil, image: image, etat: function () { return { id: x && x.id, fini: fini, faits: memo.faits, carnet: carnet, fiche: !$('#feuille').hidden, valeur: m && m.valeur(), solution: m && !fini ? m.solution() : null, faux: m && !fini && m.faux ? m.faux() : null, conseil: (conseil() || {}).id }; } };
  route();
})();
