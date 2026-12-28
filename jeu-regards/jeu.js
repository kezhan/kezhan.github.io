/* L'atelier des mille regards : le mur des cadres, l'étape où l'enfant refait un regard de ses doigts, la fiche avec la vraie œuvre, « Quel regard ? » et « Mon tableau ».
 * Les textes sont dans donnees.js, les gestes dans regards.js et airs.js, les vraies œuvres dans vraies.js, le tableau libre dans tableau.js, la voix et les sons dans son.js.
 * Gardé sur l'appareil : regards-v1 { faits: { regard: 1, quel: 1, tableau: 1 } } (joueurs.js en fait des points) ; regards-v1-journal { muet } ; regards-v1-tableaux, les choix des tableaux gardés. Rien ne part ailleurs.
 * Tout est ouvert. Le cadre où attend Camille suit le niveau (Joueurs.difficulte), jamais affiché. */
(function () {
  'use strict';
  var N = window.Donnees, G = window.Regards, R = window.Airs, T = window.Tableau, V = window.Vraies, C = window.Camille, S = window.Son, J = window.Joueurs, TOUS = N.L.concat(N.M), CLE = 'regards-v1', JOURNAL = 'regards-v1-journal', TABLEAUX = 'regards-v1-tableaux', graine = /[?&]graine=(\d+)/.exec(location.search);
  var alea = graine ? window.Pomme.alea(+graine[1]) : Math.random, $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function brut(k) { try { return JSON.parse(localStorage.getItem(k)); } catch (e) { return null; } } function lire(k) { var v = brut(k); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); return true; } catch (e) { return false; } }
  var memo = { faits: {} }, lu = lire(CLE).faits, carnet = { muet: lire(JOURNAL).muet === true }, gardes = brut(TABLEAUX);
  TOUS.map(function (x) { return x.id; }).concat('quel', 'tableau').forEach(function (k) { if (lu && lu[k] === 1) memo.faits[k] = 1; }); S.muet = carnet.muet; gardes = (Array.isArray(gardes) ? gardes : []).filter(T.bon).slice(0, 24);
  function insec(t) { return t.replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function el(b, cl, t) { var x = document.createElement(b); if (cl) x.className = cl; if (t) x.textContent = insec(t); return x; }
  function bouton(t, cl, f) { var b = el('button', 'gros ' + (cl || ''), t); b.type = 'button'; b.onclick = f; return b; }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function nb() { return TOUS.filter(function (x) { return memo.faits[x.id]; }).length; } function fait(k) { if (memo.faits[k]) return; memo.faits[k] = 1; garder(CLE, memo); }
  function minus(t) { return t.charAt(0).toLowerCase() + t.slice(1); }

  /* ---------- Camille parle ---------- */
  var dernier = '', peau = '', TON = '#4f9a5a';
  function dit(t, h, apres, avant) { $('#bulle').textContent = insec(t); var p = (h || 'content') + TON; if (p !== peau) { peau = p; $('#ami').innerHTML = C.svg(h || 'content', TON); } parler((avant ? avant + ' ' : '') + t, apres); }
  function parler(t, apres) { dernier = t; S.dire(t, apres); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = carnet.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, carnet); boutonSon(); };
  function toile(l, h) { var t = document.createElement('canvas'); t.width = l; t.height = h; return t; }
  function vignette(id) { return '<img src="vignettes/' + id + '.webp" alt="" width="360" height="300" loading="lazy" decoding="async" draggable="false">'; }
  var COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.500l4.500 4.500L19 7.500"/></svg>', LOUPE = '<svg viewBox="0 0 24 24"><circle cx="10.500" cy="10.500" r="6.500"/><path d="M15.500 15.500L21 21M10.500 7.500v6M7.500 10.500h6"/></svg>', NOTE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 18V5.500l10-2V16" /><circle cx="6.500" cy="18" r="2.600"/><circle cx="16.500" cy="16" r="2.600"/></svg>';

  function ecran(nom, titre, ton) { clearTimeout(suiveur); $('#voisins').innerHTML = ''; S.taire(); x = m = null; appui = null; fermer(); document.body.className = 'e-' + nom; document.body.dataset.ecran = nom; ['accueil', 'etape', 'quel', 'montableau'].forEach(function (k) { $('#' + k).hidden = k !== nom; if (k !== nom && k !== 'etape') $('#' + k).innerHTML = ''; }); $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre').textContent = insec(titre); TON = ton || '#4f9a5a'; document.body.style.setProperty('--ton', TON); window.scrollTo(0, 0); }
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } }
  function fermer() { var F = $('#feuille'); F.hidden = true; F.innerHTML = ''; }

  /* ---------- le mur ---------- */
  var place = null, x = null, m = null, suiveur = 0;
  function conseil() { var n = null, l = TOUS.filter(function (q) { return !memo.faits[q.id]; }); try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } if (n === null || n === undefined) n = 4; return l.filter(function (q) { return q.niv >= n - 3; })[0] || l.sort(function (a, b) { return b.niv - a.niv; })[0] || null; }
  function unCadre(q, attend) { var b = el('button', 'cadre' + (memo.faits[q.id] ? ' fait' : '') + (attend ? ' ici' : '')); b.type = 'button'; b.dataset.va = q.id; b.style.setProperty('--ton', q.ton); b.innerHTML = '<span class="bois">' + vignette(q.id) + '</span>' + (memo.faits[q.id] ? '<i class="ok">' + COCHE + '</i>' : '') + (attend ? '<i class="camille">' + C.svg('bravo', q.ton) + '</i>' : ''); var e = el('span', 'etiquette'); e.appendChild(el('b', '', q.court)); if (q.ou) e.appendChild(el('small', '', q.ou)); b.appendChild(e); b.onclick = function () { ouvrir(q.id); }; return b; }
  function accueil() {
    ecran('accueil', 'L’atelier des mille regards'); adresse(''); var n = nb(), ici = conseil(), A = $('#accueil'), M = el('div'); M.id = 'mur'; A.appendChild(M);
    [['La même pomme', N.L, 'arts'], ['Le même petit air', N.M, 'airs']].forEach(function (s) {
      var h = el('h2', 'salle', s[0]), g = el('div', 'cadres ' + s[2]); M.appendChild(h); M.appendChild(g);
      s[1].forEach(function (q) { g.appendChild(unCadre(q, q === ici)); });
    });
    var B = el('div', 'bas'), t = el('p'); t.id = 'compte'; t.setAttribute('role', 'img'); t.setAttribute('aria-label', n + ' cadres sur ' + TOUS.length); t.innerHTML = '<span style="width:' + 100 * n / TOUS.length + '%"></span><b>' + n + ' / ' + TOUS.length + '</b>'; B.appendChild(t); var a = bouton('Quel regard ?', '', function () { quel(); }), b = bouton('Mon tableau', 'un', function () { monTableau(); }); a.id = 'vers-quel'; b.id = 'vers-tableau'; B.appendChild(a); B.appendChild(b); A.appendChild(B);
    var c = $('.cadre.ici'); if (place !== null) M.scrollTop = place; else if (c && c.offsetTop + c.offsetHeight > M.clientHeight) M.scrollTop = c.offsetTop - M.clientHeight * 0.35; M.addEventListener('scroll', function () { place = M.scrollTop; });
    dit(n === TOUS.length ? 'Tu as tous les regards ! Mélange-les : touche « Mon tableau ».' : n ? 'Te revoilà ! Je t’attends près d’un cadre, mais va où tu veux.' : 'Je suis Camille ! Mes deux yeux ne voient jamais pareil. Une pomme, c’est toujours une pomme ? Touche un cadre !');
  }
  $('#maison').onclick = function () { accueil(); };

  /* ---------- une étape : la toile, le doigt, et le regard qui se fait ---------- */
  var K = $('#toile'), ctx = K.getContext('2d'), appui = null, curseur = null, sale = false, clavier = false;
  var A = { toile: toile, alea: function () { return alea(); }, bruit: function (n) { S.bruit(n); }, dire: function (t, h, apres) { dit(t, h, apres); }, joue: function (l, g) { return S.joue(l, g); }, temps: function () { return S.temps(); }, horloge: function () { return S.horloge(); } };
  function ouvrir(id) {
    var q = N.un(id); if (!q) return accueil(); var air = N.M.indexOf(q) >= 0; ecran('etape', q.nom, q.ton); x = q; adresse(id); curseur = null; clavier = false; m = (air ? R : G).MODELES[id](A); m.vu = false; K.setAttribute('aria-label', q.nom + '. Au clavier : les flèches déplacent le doigt, Entrée appuie ou relâche.'); K.classList.toggle('parzones', m.zones ? true : !m.suite || !!(m.suite() || {}).b);
    voisins(q, air ? N.M : N.L); peindre(); touches(); dit(q.dit + (air && S.muet ? ' Remets le son pour l’entendre !' : ''), 'cherche');
  }
  // téléphone debout : sous la toile, le mur continue, avec le cadre d'avant et celui d'après (style.css les cache ailleurs)
  function voisins(q, mur) { var i = mur.indexOf(q), z = $('#voisins'); z.innerHTML = ''; [i ? i - 1 : 2, i < mur.length - 1 ? i + 1 : i - 2].sort(function (a, b) { return a - b; }).forEach(function (k) { z.appendChild(unCadre(mur[k], false)); }); }
  function peindre() { sale = false; if (!m) return; ctx.setTransform(2, 0, 0, 2, 0, 0); ctx.clearRect(0, 0, 360, 300); ctx.save(); m.peins(ctx); ctx.restore(); if (clavier && curseur && !m.fini) { ctx.beginPath(); ctx.arc(curseur[0], curseur[1], appui ? 9 : 14, 0, 7); ctx.lineWidth = 7; ctx.strokeStyle = '#fff'; ctx.stroke(); ctx.lineWidth = 3; ctx.strokeStyle = '#1f5fae'; ctx.stroke(); } }
  function salir() { sale = true; }
  // le même battement pour tout : le doigt qui reste appuyé, et l'image qui bouge toute seule
  var avant = 0; (function tourne(t) { var d = Math.min(60, t - avant || 16); avant = t; if (m && !document.hidden) { if (appui && m.tic && !m.fini) { m.tic(d); salir(); apresGeste(); } if (m && (sale || m.anime)) peindre(); } window.requestAnimationFrame(tourne); })(0);
  function ici(ev) { var r = K.getBoundingClientRect(); return [(ev.clientX - r.left) / r.width * 360, (ev.clientY - r.top) / r.height * 300]; }
  K.addEventListener('pointerdown', function (ev) { if (!m || appui || ev.button > 0) return; ev.preventDefault(); clavier = false; if (m.fini) return; try { K.setPointerCapture(ev.pointerId); } catch (e) { /* robot */ } var p = ici(ev); appui = { id: ev.pointerId }; m.debut(p[0], p[1]); salir(); apresGeste(); });
  K.addEventListener('pointermove', function (ev) { if (!m || !appui || appui.id !== ev.pointerId) return; var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : []; (l.length ? l : [ev]).forEach(function (e) { if (m.fini) return; var p = ici(e); m.bouge(Math.max(0, Math.min(360, p[0])), Math.max(0, Math.min(300, p[1]))); }); salir(); apresGeste(); });
  function leve(ev) { if (!appui || appui.id !== ev.pointerId) return; appui = null; if (!m) return; m.lache(); salir(); apresGeste(); } K.addEventListener('pointerup', leve); K.addEventListener('pointercancel', leve); K.addEventListener('lostpointercapture', leve);
  K.addEventListener('keydown', function (ev) {
    var d = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key], va = ev.key === 'Enter' || ev.key === ' '; if (!m || m.fini || !d && !va) return; ev.preventDefault(); clavier = true; if (!curseur) curseur = [180, 150]; if (va && ev.repeat) return;
    if (d) { curseur = [Math.max(4, Math.min(356, curseur[0] + d[0] * 9)), Math.max(4, Math.min(296, curseur[1] + d[1] * 9))]; if (appui) m.bouge(curseur[0], curseur[1]); } else if (appui) { appui = null; m.lache(); } else { appui = { id: 'clavier' }; m.debut(curseur[0], curseur[1]); } salir(); apresGeste();
  });
  K.addEventListener('blur', function () { if (appui && appui.id === 'clavier') { appui = null; if (m) m.lache(); } });
  function apresGeste() { if (!m) return; if (m.fini && !m.vu) finir(); else if (!m.vu) touches(); }
  function toucher(id) { if (!m || m.fini && !m.encore) return; m.touche(id); peindre(); apresGeste(); if (m && m.vu && m.encore) touches(true); }
  // les boutons et les zones ne sont refaits que s'ils ont changé : sinon un doigt déjà posé tomberait dans le vide
  var signe = '';
  function touches(force) {
    if (m.vu && !force) return; var Z = m.zones ? m.zones() : [], B = m.boutons(), s = x.id + JSON.stringify([Z, B, m.vu]); if (s === signe && !force) return; signe = s; var z = $('#zones'), o = $('#outils'), f = document.activeElement, garde = f && f.dataset && f.dataset.z, dedans = f && f.closest && f.closest('#zones, #outils'); z.innerHTML = ''; o.innerHTML = '';
    Z.forEach(function (q) { var b = el('button'); b.type = 'button'; b.dataset.z = q.id; b.setAttribute('aria-label', insec(q.nom)); b.style.cssText = 'left:' + (q.x - q.l / 2) / 3.6 + '%;top:' + (q.y - q.h / 2) / 3 + '%;width:' + q.l / 3.6 + '%;height:' + q.h / 3 + '%'; b.onclick = function () { toucher(q.id); }; z.appendChild(b); });
    B.forEach(function (q) { var b = bouton(q.nom, 'choix' + (q.vu ? ' vu' : ''), function () { toucher(q.id); }); b.dataset.z = q.id; if (q.ton) b.style.setProperty('--bord', q.ton); if (q.choisi !== undefined) b.setAttribute('aria-pressed', !!q.choisi); o.appendChild(b); }); if (m.vu) suites(o);
    if (dedans) { var c = garde && qsa('[data-z]').filter(function (b) { return b.dataset.z === garde; })[0] || $('#zones button, #outils button'); if (c) c.focus({ preventScroll: true }); else K.focus({ preventScroll: true }); }
  }
  function suites(o) { var q = x, b = bouton(q.vraies ? 'Et la vraie ?' : 'Et pourquoi ?', 'un', function () { fiche(q); }), c = bouton('Encore une fois', '', function () { ouvrir(q.id); }); b.id = 'vers-fiche'; c.id = 'encore'; o.appendChild(b); o.appendChild(c); return b; }
  function finir() { m.vu = true; appui = null; fait(x.id); peindre(); try { x.toi = K.toDataURL('image/jpeg', 0.85); } catch (e) { x.toi = ''; } signe = ''; touches(true); $('#vers-fiche').focus({ preventScroll: true }); if (!m.apres) S.bruit('juste'); dit(x.bravo, 'bravo', m.apres ? m.apres + 0.2 : 0.35); }

  /* ---------- la fiche : la vraie œuvre d'abord, puis ce qui change, et pourquoi ---------- */
  function lien(page, t) { var a = el('a', '', t); a.href = page; a.target = '_blank'; a.rel = 'noopener'; return a; }
  function credit(v) { var s = el('small', 'credit', v.quoi + '. ' + v.par + ', '); s.appendChild(lien(v.page, v.lic)); return s; }
  function vraie(id) { var v = V[id], b = el('button', 'vraie'), i = el('img'); b.type = 'button'; b.dataset.vraie = id; b.setAttribute('aria-label', 'Voir en grand : ' + v.quoi); i.src = V.adresse(id); i.alt = v.quoi; i.width = v.t[0]; i.height = v.t[1]; b.appendChild(i); b.insertAdjacentHTML('beforeend', '<i aria-hidden="true">' + LOUPE + '</i>'); b.onclick = function () { grand(id); }; return b; }
  var PENSE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 4c5 0 8.500 2.900 8.500 6.700S17 17.400 12 17.400c-.9 0-1.700-.1-2.500-.3L5 20l.9-4.300C4.300 14.500 3.500 12.700 3.500 10.700 3.500 6.900 7 4 12 4z"/></svg>', OEIL = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M2.500 12S6 5.500 12 5.500 21.500 12 21.500 12 18 18.500 12 18.500 2.500 12 2.500 12z"/><circle cx="12" cy="12" r="3"/></svg>';
  function fiche(q) {
    if (!$('#feuille').hidden) return; S.taire(); var i = TOUS.indexOf(q), s = TOUS.slice(i + 1).concat(TOUS.slice(0, i)).filter(function (y) { return !memo.faits[y.id]; })[0] || null, F = $('#feuille'), B = el('div', 'carton'), t = [q.nom + '.'], h = el('div', 'haut'), e = el('div'); B.style.setProperty('--ton', q.ton);
    e.appendChild(el('h2', '', q.nom)); if (q.ou) { e.appendChild(el('p', 'quand', q.ou + '. ' + q.quand)); t.push(q.ou + '. ' + q.quand + '.'); } h.appendChild(e); if (q.toi) { var f = el('figure', 'toi'), g = el('img'); g.src = q.toi; g.alt = ''; f.appendChild(g); f.appendChild(el('figcaption', '', 'La tienne')); h.appendChild(f); } var r = el('button', 'rond parle'); r.type = 'button'; r.setAttribute('aria-label', 'Réécouter la fiche'); r.innerHTML = $('#redire').innerHTML; r.onclick = function () { S.dire(dernier); }; h.appendChild(r); B.appendChild(h);
    if (q.vraies) { var z = el('div', 'murreel n' + q.vraies.length); q.vraies.forEach(function (id) { z.appendChild(vraie(id)); t.push(V[id].dit); }); B.appendChild(z); q.vraies.forEach(function (id) { var j = bouton(V[id].cherche.q, 'chercher', function () { grand(id); }); j.insertAdjacentHTML('afterbegin', LOUPE); B.appendChild(j); }); }
    [['pense', PENSE, 'On pourrait croire', q.avant], ['voit', OEIL, 'Ici, on découvre', q.apres]].forEach(function (k) { var p = el('p', k[0]); p.innerHTML = k[1]; var u = el('span'); u.appendChild(el('small', '', k[2])); u.appendChild(el('span', '', k[3])); p.appendChild(u); B.appendChild(p); t.push(k[2] + ' : ' + minus(k[3])); }); B.appendChild(el('p', 'idee', q.pourquoi)); t.push(q.pourquoi);
    var rep = q.ou ? 'Aucune façon de voir n’est meilleure que les autres. Elles vivent souvent en même temps, et les artistes se les prêtent.' : 'Aucune musique n’est meilleure que les autres : chacune a sa façon de faire danser les notes.'; B.appendChild(el('p', 'repere', rep)); t.push(rep); if (q.vraies) q.vraies.forEach(function (id) { B.appendChild(credit(V[id])); });
    var o = el('div', 'rang'), u = bouton(s ? 'Un autre regard' : 'Mon tableau', 'un', function () { if (s) ouvrir(s.id); else monTableau(); }); u.id = 'suite'; o.appendChild(u); o.appendChild(bouton('Le mur', '', function () { accueil(); })); var l = el('a', 'gros ailleurs', q.lien[2]); l.href = '../' + q.lien[0] + (/\.html$/.test(q.lien[0]) ? '' : '/') + (q.lien[1] ? '#' + q.lien[1] : ''); o.appendChild(l); if (q.id) { l = el('a', 'gros ailleurs', 'À quoi ça ressemble ?'); l.href = '../univers/#r:' + q.id; o.appendChild(l); } B.appendChild(o); F.innerHTML = ''; F.appendChild(B); F.hidden = false; u.focus({ preventScroll: true }); B.scrollTop = 0; t.push('Et maintenant, touche : ' + u.textContent.trim() + '.'); parler(t.join(' ').replace(/\u00a0/g, ' '));
  }

  /* ---------- la vraie œuvre en grand, et une chose à y trouver ---------- */
  function grand(id) {
    var v = V[id], c = v.cherche, z = el('div'), av = document.activeElement, rate = 0, trouve = false; z.id = 'grand'; z.dataset.id = id; z.setAttribute('role', 'dialog'); z.setAttribute('aria-modal', 'true'); z.setAttribute('aria-label', v.quoi); var p = el('p', 'question', c.q); p.setAttribute('aria-live', 'polite'); z.appendChild(p);
    var d = el('div', 'toute'), i = el('img'); i.src = V.adresse(id); i.alt = v.quoi; d.appendChild(i); d.insertAdjacentHTML('beforeend', '<svg id="calque" viewBox="0 0 ' + v.t[0] + ' ' + v.t[1] + '" aria-hidden="true"></svg>'); z.appendChild(d); z.appendChild(credit(v)); var o = el('div', 'rang'), a = bouton('Montre-moi', '', function () { montrer(true); }), b = bouton('Fermer', 'un', ferme); a.id = 'montre'; b.id = 'fermegrand'; o.appendChild(a); o.appendChild(b); z.appendChild(o); $('#feuille').hidden ? document.body.appendChild(z) : $('#feuille').appendChild(z); b.focus({ preventScroll: true });
    var L = $('#calque'), E = Math.max(v.t[0], v.t[1]) / 100; function mot(t) { p.textContent = insec(t); S.dire(t); } mot(c.q);
    function cercle(q, cl) { return '<circle class="' + cl + '" cx="' + q[0] + '" cy="' + q[1] + '" r="' + q[2] + '" stroke-width="' + E * 1.1 + '"/>'; }
    function montrer(aide) { trouve = true; a.disabled = true; L.innerHTML = (c.lignes || []).map(function (l) { return '<path class="fil" d="M' + l[0] + ' ' + l[1] + 'L' + c.ou[0][0] + ' ' + c.ou[0][1] + '" stroke-width="' + E * 0.6 + '"/>'; }).join('') + c.ou.map(function (q) { return cercle(q, 'anneau'); }).join(''); if (!aide) S.bruit('juste'); mot((aide ? 'C’est ici ! ' : 'Oui ! ') + c.oui); }
    d.onclick = function (ev) { if (trouve || !L.getScreenCTM) return; var k = L.getScreenCTM().inverse(), x = ev.clientX * k.a + k.e, y = ev.clientY * k.d + k.f; if (x < 0 || y < 0 || x > v.t[0] || y > v.t[1]) return; var marge = 22 * k.a; if (c.ou.some(function (q) { return Math.hypot(x - q[0], y - q[1]) <= q[2] + marge; })) return montrer(false); rate++; S.bruit('non'); L.innerHTML = '<circle class="rate" cx="' + x + '" cy="' + y + '" r="' + E * 2.4 + '"/>'; mot(rate > 1 ? 'Pas ici. ' + c.aide : 'Pas ici… ' + c.q); };
    function ferme() { S.taire(); z.remove(); if (av && av.isConnected) av.focus({ preventScroll: true }); }
    z.onkeydown = function (ev) { if (ev.key === 'Escape') { ev.stopPropagation(); ferme(); } else if (ev.key === 'Tab') { ev.preventDefault(); (document.activeElement === b && !a.disabled ? a : b).focus(); } };
  }
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && !$('#grand') && !$('#feuille').hidden) accueil(); });

  /* ---------- quel regard ? huit vraies œuvres, trois façons de voir ---------- */
  function quel() {
    ecran('quel', 'Quel regard ?'); adresse('quel'); var vus = {}, l = melange(N.Q).filter(function (q) { if (vus[q[1]]) return false; vus[q[1]] = 1; return true; }).slice(0, 8), n = 0; manche();
    function manche() {
      var q = l[n], v = V[q[0]], bon = N.un(q[1]), autres = melange(N.L.filter(function (y) { return y !== bon && !(N.PROCHES[bon.id] || '').split(' ').some(function (k) { return k === y.id; }); })).slice(0, 2), rate = false, pris = false, Z = $('#quel'); Z.innerHTML = ''; var i = el('div', 'expo'); i.appendChild(vraie(q[0])); i.appendChild(credit(v)); Z.appendChild(i); var d = el('div', 'reponses'), c = el('div', 'trois'), r = el('div', 'rang'); d.appendChild(c); d.appendChild(r); Z.appendChild(d);
      var tous = melange([bon].concat(autres)); tous.forEach(function (y) { var b = el('button', 'carte'); b.type = 'button'; b.dataset.id = y.id; b.innerHTML = '<span class="carre">' + vignette(y.id) + '</span>'; b.appendChild(el('b', '', y.court)); b.onclick = function () {
        if (pris) return; if (y !== bon) { b.disabled = true; S.bruit('non'); if (!rate) { rate = true; note(false); } dit('Regarde encore. ' + y.court + ', c’était : ' + minus(y.apres), 'cherche'); return; }
        pris = true; b.classList.add('bon'); S.bruit('juste'); if (!rate) note(true); n++; if (n === l.length) fait('quel'); dit('Oui ! ' + q[2] + (n === l.length ? ' Et voilà, huit regards reconnus !' : ''), 'bravo', 0.4); var s = bouton(n === l.length ? 'Le mur' : 'Une autre œuvre', 'un', function () { if (n === l.length) accueil(); else manche(); }); s.id = 'autre'; r.appendChild(s); s.focus({ preventScroll: true }); }; c.appendChild(b); });
      dit((n + 1) + ' sur ' + l.length + '. Quel regard reconnais-tu : ' + tous.map(function (y, k) { return (k === 2 ? 'ou ' : '') + minus(y.court); }).join(', ').replace(', ou ', ' ou ') + ' ?', 'cherche');
    }
  }
  function note(juste) { if (J && J.resultat) try { J.resultat(juste); } catch (e) { /* sans joueur */ } }

  /* ---------- mon tableau : tous les regards se mélangent ---------- */
  var mien = null;
  function copie(o) { var r = {}; T.CHOIX.forEach(function (c) { r[c.id] = o[c.id]; }); return r; }
  function monTableau() {
    ecran('montableau', 'Mon tableau', '#b0455a'); adresse('tableau'); mien = mien || copie(T.DEPART); var Z = $('#montableau'); Z.innerHTML = '<div class="chevalet"><canvas id="libre" width="720" height="600" role="img" aria-label="Ton tableau"></canvas></div><div class="reglages"></div><div class="rang agir"></div><div class="gardes"></div>'; var c = $('#libre').getContext('2d');
    function voir() { c.drawImage(T.rendre({ toile: toile, alea: window.Pomme.alea(7) }, mien), 0, 0); qsa('.option').forEach(function (b) { b.setAttribute('aria-pressed', mien[b.dataset.c] === b.dataset.v); }); }
    T.CHOIX.forEach(function (k) { var g = el('div', 'reglage'); g.setAttribute('role', 'group'); g.setAttribute('aria-label', insec(k.nom)); g.appendChild(el('b', '', k.nom)); var r = el('div'); k.l.forEach(function (o) { var b = bouton(o[1], 'option', function () { mien[k.id] = o[0]; voir(); S.bruit('goutte'); dit(o[2], 'content', 0.2); }); b.dataset.c = k.id; b.dataset.v = o[0]; r.appendChild(b); }); g.appendChild(r); $('.reglages').appendChild(g); });
    var a = bouton('Garder', 'un', function () { gardes = gardes.filter(function (g) { return JSON.stringify(g) !== JSON.stringify(mien); }); gardes.unshift(copie(mien)); gardes = gardes.slice(0, 24); var ok = garder(TABLEAUX, gardes); fait('tableau'); montrer(); S.bruit('juste'); dit(ok ? 'C’est accroché ! Change une seule chose, et regarde : ce n’est plus la même pomme.' : 'Cet appareil ne veut rien garder. Montre vite ton tableau à quelqu’un !', 'bravo', 0.4); }), h = bouton('Surprise !', '', function () { var av = JSON.stringify(mien); do T.CHOIX.forEach(function (k) { mien[k.id] = k.l[Math.floor(alea() * k.l.length)][0]; }); while (JSON.stringify(mien) === av); voir(); S.bruit('papier'); dit('Plus de trois cents tableaux avec une seule pomme ! Celui-ci te plaît ?', 'oh', 0.2); }); a.id = 'garder'; h.id = 'surprise'; $('.agir').appendChild(a); $('.agir').appendChild(h);
    function montrer() {
      clearTimeout(suiveur); var Y = $('.gardes'); Y.innerHTML = ''; if (!gardes.length) return; Y.appendChild(el('h2', '', gardes.length > 1 ? 'Mes tableaux' : 'Mon premier tableau')); var g = el('div', 'cadres'), l = []; Y.appendChild(g);
      gardes.forEach(function (o, i) { var d = el('div', 'garde'), b = el('button', 'bois'), k = toile(360, 300), s = bouton('Enlever', 'petit', function () { if (s.dataset.sur) { gardes.splice(gardes.indexOf(o), 1); garder(TABLEAUX, gardes); montrer(); dit('Le tableau est décroché.'); } else { s.dataset.sur = 1; s.textContent = insec('Vraiment ?'); dit('Veux-tu vraiment décrocher ce tableau ? Si oui, touche encore.', 'cherche'); } }); b.type = 'button'; b.setAttribute('aria-label', 'Reprendre le tableau ' + (i + 1)); b.appendChild(k); b.onclick = function () { mien = copie(o); voir(); window.scrollTo(0, 0); $('#montableau').scrollTop = 0; dit('Le revoilà ! Change ce que tu veux.'); }; d.appendChild(b); d.appendChild(s); g.appendChild(d); l.push([o, k]); });
      (function un() { var q = l.shift(); if (!q || !q[1].isConnected) return; q[1].getContext('2d').drawImage(T.rendre({ toile: toile, alea: window.Pomme.alea(7) }, q[0]), 0, 0, 360, 300); suiveur = setTimeout(un, 20); })();
    }
    voir(); montrer(); dit('Ta pomme, ton regard ! Mélange tout : il n’y a pas de mauvaise réponse.', 'content');
  }

  function route() { var h = location.hash.slice(1); if (h === 'quel') quel(); else if (h === 'tableau') monTableau(); else if (N.un(h)) ouvrir(h); else accueil(); }
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (h && (!x || x.id !== h)) route(); });
  window.RegardsJeu = { ouvrir: ouvrir, accueil: accueil, quel: quel, tableau: monTableau, conseil: conseil, etat: function () { return { id: x && x.id, fini: !!(m && m.fini), avance: m ? m.avance : 0, suite: m && !m.fini ? m.suite() : null, faits: Object.keys(memo.faits), gardes: gardes.slice(), mien: mien, fiche: !$('#feuille').hidden, grand: $('#grand') ? $('#grand').dataset.id : null, dernier: dernier }; } };
  route();
})();
