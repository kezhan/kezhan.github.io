/* Jouer ensemble : l'accueil, le choix du morceau et des places, le concert (de un à quatre joueurs), le chef d'orchestre, et l'instrument vrai. La musique est dans moteur.js, les parties dans morceaux.js, les sons dans son.js, « Comprendre » dans labos.js.
 * Gardé sur l'appareil : ensemble-v1 { faits: { morceau, chef, vrai ou labo : 1 } } (joueurs.js en fait des points ; seulement ce qui est vraiment joué : Moteur.vraiment) ; ensemble-v1-journal { muet, cote }.
 * Chaque toucher est un vrai pointerdown : quatre personnes touchent en même temps. L'heure est celle du son. Quand l'enfant n'a pas joué, la musique l'attend ; après neuf secondes, un bouton propose « Joue pour moi ». */
(function () {
  'use strict';
  var E = window.Ensemble, S = window.Son, D = window.Dessins, TX = window.TextesEnsemble, T = TX.textes, J = window.Joueurs, MI = window.Missions, O = window.Ecoute, CLE = 'ensemble-v1', JOURNAL = 'ensemble-v1-journal', K = {};
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); }, VITE = /[?&]vite/.test(location.search) ? 12 : 1;
  var calme = false; try { var mq = matchMedia('(prefers-reduced-motion: reduce)'); calme = mq.matches; mq.addEventListener('change', function () { calme = mq.matches; }); } catch (e) { /* vieux navigateur */ }
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var FAITS = E.L.map(function (m) { return m.id; }).concat(['chef', 'vrai'], Object.keys(TX.LABOS)), memo = { faits: {} }, lu = lire(CLE).faits, journal = lire(JOURNAL); FAITS.forEach(function (i) { if (lu && lu[i] === 1) memo.faits[i] = 1; }); S.muet = journal.muet === true; var cote = journal.cote === true;
  function noter() { garder(JOURNAL, { muet: S.muet, cote: cote }); }
  function reussi(i) { if (memo.faits[i]) return; memo.faits[i] = 1; garder(CLE, memo); }
  function court() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n === null || n === undefined || n <= 6; }
  function long(t) { return Array.isArray(t) ? t[court() ? 0 : 1] : t; }
  function insec(t) { return String(t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function el(b, cl, t) { var x = document.createElement(b); if (cl) x.className = cl; if (t !== undefined) x.textContent = insec(t); return x; }
  function bouton(t, cl, f, icone) { var b = el('button', 'gros ' + (cl || '')); b.type = 'button'; if (icone) b.innerHTML = D.icone(icone); if (t) b.appendChild(el('span', '', t)); b.onclick = f; return b; }
  var dernier = ''; function dit(t, tait) { t = long(t); $('#bulle').textContent = insec(t); dernier = t; if (!tait) S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.couper(!S.muet); noter(); boutonSon(); };

  /* ---------- les écrans ---------- */
  var tour = 0, X = null, scenes = [], minuteurs = [];      // X : ce qui se joue (un concert ou un labo), avec X.image(t) et X.fin()
  function plusTard(f, ms) { var ici = tour; minuteurs.push(setTimeout(function () { if (ici === tour) f(); }, ms / VITE)); }
  function quitter() { tour++; minuteurs.splice(0).forEach(clearTimeout); if (X && X.arrete) X.arrete(); X = null; O.fermer(); S.taire(); S.silence(); scenes = []; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function ecran(id, titre, hash) {
    quitter(); document.body.className = 'e-' + id; document.body.dataset.ecran = hash || id; ['accueil', 'choix', 'concert'].forEach(function (x) { $('#' + x).hidden = x !== id; $('#' + x).className = ''; $('#' + x).innerHTML = ''; }); $('#maison').hidden = id === 'accueil'; $('#retour').hidden = id !== 'accueil'; $('#titre').textContent = insec(titre || 'Jouer ensemble');
    try { history.replaceState(null, '', hash ? '#' + hash : location.pathname + location.search); } catch (e) { /* fichier local */ } scrollTo(0, 0); return $('#' + id);
  }
  $('#maison').onclick = accueil;
  function toileDans(z, cl) { var c = el('canvas', cl); c.setAttribute('aria-hidden', 'true'); z.appendChild(c); return c; }
  function scene(c, gens, vie) { var s = D.scene(c, { calme: function () { return calme; } }); scenes.push({ s: s, gens: gens, vie: vie, c: c }); if (window.ResizeObserver) { var vu = ''; new ResizeObserver(function () { var x = c.clientWidth + '/' + c.clientHeight; if (x === vu || !c.isConnected || !c.clientWidth) return; vu = x; s.taille(); if (X && X.taille) X.taille(); }).observe(c); } return s; }
  // la boucle d'images : une seule pour toute la page ; la musique, elle, a sa propre minuterie et l'heure du son
  var avant = 0; function boucle(ms) { requestAnimationFrame(boucle); if (ms - avant < 30 || document.hidden) return; avant = ms; var t = S.heure(); try { if (X && X.image) X.image(t); scenes.forEach(function (q) { if (q.vie !== undefined && q.c.getClientRects().length) q.s.dessine({ musiciens: q.gens(ms / 1000), temps: calme ? 0 : ms / 1000 * q.vie, t: ms / 1000 }); }); } catch (e) { setTimeout(function () { throw e; }); } }
  requestAnimationFrame(boucle); setInterval(function () { if (X && X.pompe) X.pompe(S.heure()); }, 25);
  addEventListener('resize', function () { scenes.forEach(function (q) { q.s.taille(); }); if (X && X.taille) X.taille(); });
  S.auDepart = function () { if (X && X.pause) X.pause(); O.fermer(); };
  // des musiciens qui jouent pour rire, sans son
  function orchestreVivant(parties) { return function (t) { return parties.map(function (p, i) { var per = [0.5, 1, 0.5, 1][i], q = (t + i * 0.13) / per, n = Math.floor(q); return { inst: p, depuis: calme ? 0.3 : (q - n) * per, tient: true, duree: per, sens: n % 2, coup: n % 2 ? 'tchac' : 'boum' }; }); }; }

  /* ---------- l'accueil ---------- */
  function carte(cl, image, nom, sous, f, fait) { var b = el('button', 'carte ' + cl); b.type = 'button'; if (typeof image === 'string') b.innerHTML = image; else if (image) b.appendChild(image); b.appendChild(el('b', '', nom)); if (sous) b.appendChild(el('small', '', sous)); if (fait) { var e = el('i', 'etoile'); e.setAttribute('aria-label', 'déjà fait'); b.appendChild(e); } b.onclick = f; return b; }
  function porte(id, gens) { var d = el('div', 'vue'), c = toileDans(d), b = carte('entree p-' + id, d, T.portes[id][0], T.portes[id][1], function () { S.ouvrir(); choisir(id); }, id !== 'jouer' && memo.faits[id]); b.id = 'porte-' + id; setTimeout(function () { if (c.isConnected) scene(c, gens, 1.6); }, 0); return b; }
  function accueil() {
    var z = ecran('accueil', 'Jouer ensemble'), p = el('div', 'entrees'), l = el('div', 'cartes labos'), h = el('div', 'cartes histoires');
    p.appendChild(porte('jouer', orchestreVivant(['violon', 'contrebasse', 'timbales', 'guitare']))); p.appendChild(porte('chef', function (t) { return [{ inst: 'chef', depuis: 0.2 }]; })); p.appendChild(porte('vrai', orchestreVivant(['flute']))); p.appendChild(carte('entree p-monde', K.imageMonde(), T.portes.monde[0], T.portes.monde[1], function () { S.ouvrir(); window.Voyage.ouvrir('monde'); })); p.lastChild.id = 'porte-monde';
    z.appendChild(p); z.appendChild(el('h2', '', 'Comprendre en jouant')); Object.keys(TX.LABOS).forEach(function (i) { var q = TX.LABOS[i], b = carte('labo', window.Labos.image(i), q.nom, q.but, function () { S.ouvrir(); window.Labos.ouvrir(i); }, memo.faits[i]); b.id = 'labo-' + i; l.appendChild(b); }); z.appendChild(l);
    z.appendChild(el('h2', '', 'Les petites histoires, et un essai à la maison')); TX.HISTOIRES.forEach(function (x) { var b = carte('histoire', D.histoire(x.id), x.q, '', function () { histoire(x); }); b.id = 'histoire-' + x.id; h.appendChild(b); }); z.appendChild(h); dit(T.accueil, !accueil.vu); accueil.vu = true;
  }

  /* ---------- une petite histoire : deviner, savoir, essayer ---------- */
  function histoire(x) {
    var z = ecran('choix', 'Petite histoire', 'histoire-' + x.id), f = el('div', 'recit'), ordre = [0, 1, 2], i, j, w, r = el('div', 'reponses'), dessous = el('div', 'dessous'); for (i = 2; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); w = ordre[i]; ordre[i] = ordre[j]; ordre[j] = w; }
    var im = el('div', 'scene-h'); im.innerHTML = D.histoire(x.id); f.appendChild(im); f.appendChild(el('h2', '', x.q)); ordre.forEach(function (n) { var b = bouton(x.choix[n], 'reponse', function () { if (dessous.firstChild) return; qsa('button', r).forEach(function (q) { q.disabled = true; q.classList.toggle('bon', q.dataset.n === '0'); }); if (n) b.classList.add('autre'); suite(n === 0); }); b.dataset.n = n; r.appendChild(b); }); f.appendChild(r); f.appendChild(dessous); z.appendChild(f); $('#bulle').textContent = ''; dit([x.q, x.q + ' Devine : ' + ordre.map(function (n) { return x.choix[n]; }).join(', ou ') + ' ?']); $('#bulle').textContent = insec('Devine !');
    function suite(bon) {
      f.classList.add('su'); if (calme) f.classList.add('calme');
      var t = (bon ? 'Oui ! ' : 'La surprise : ') + long(x.dit); dessous.appendChild(el('p', 'dit', long(x.dit))); $('#bulle').textContent = insec(bon ? 'Oui !' : 'Surprise !'); dernier = t + ' À la maison : ' + x.essai[1]; S.dire(t);
      var e = el('div', 'maison'); e.appendChild(el('h3', '', 'À la maison : ' + x.essai[0].charAt(0).toLowerCase() + x.essai[0].slice(1))); e.appendChild(el('p', '', x.essai[1])); var b = el('div', 'rang'); b.appendChild(bouton('Écouter l’essai', '', function () { S.dire(x.essai[1]); }, 'joue')); if (x.joue) b.appendChild(bouton('Jouez avec l’orchestre', 'fort', function () { S.ouvrir(); concert({ mode: 'cuisine', m: E.un('frere_jacques'), sieges: [], muets: [2] }); }, 'suite'));
      b.appendChild(bouton(T.fait, '', function () { parent(e, 'labo/ensemble/' + x.id, x.essai[0], x.essai[1]); this.disabled = true; })); e.appendChild(b); dessous.appendChild(e); var a = el('a', 'gros', x.va[1]); a.href = x.va[0]; dessous.appendChild(a); im.scrollIntoView({ block: 'nearest', behavior: calme ? 'auto' : 'smooth' });
    }
  }
  // sans micro, le jeu n'a rien entendu : un parent dit oui dans son espace
  function parent(z, id, nom, quoi) { var j = null, p = el('p', 'mot'); try { j = J && J.actif && J.actif(); } catch (e) { /* sans joueur */ } z.appendChild(p); var t = !j || !MI ? T.montre : MI.essayer(j.id, id, nom, quoi, 0) ? T.demande : T.deja; p.textContent = insec(t); dernier = t; S.dire(t); }

  /* ---------- choisir : le morceau, puis les places ---------- */
  function petit() { return Math.min(innerWidth, innerHeight) < 600; }
  function choisir(mode) {
    var z = ecran('choix', T.portes[mode][0], mode), g = el('div', 'cartes airs'); E.L.forEach(function (m) { if (mode === 'vrai' && (m.rythme || m.canon)) return; var b = carte('air n' + m.niv, D.air(m.id), m.titre, m.pays, function () { S.ouvrir(); if (mode === 'chef') concert({ mode: 'chef', m: m, sieges: [] }); else if (mode === 'vrai') reglerVrai(m); else places(m); }, mode === 'jouer' && memo.faits[m.id]); b.dataset.air = m.id; g.appendChild(b); }); z.appendChild(g); dit(T.choisir[mode]);
  }
  function gensDe(m) { return m.parties.map(function (p) { return p.inst; }); }
  // un bouton par musicien, posé sur lui ; ceux du fond portent leur nom en haut
  function asseoir(haut, s, n) { if (!s.taille(n)) return; qsa('.musicien', haut).forEach(function (b, i) { var q = s.boites()[i], bas = Math.max.apply(null, s.boites().map(function (x) { return x.y + x.h; })); b.classList.toggle('derriere', q.y + q.h < bas - 20); b.style.cssText = 'left:' + q.x + 'px;top:' + Math.max(0, q.y) + 'px;width:' + q.l + 'px;height:' + q.h + 'px'; }); }
  function places(m, k) {
    if (k !== undefined) m = E.avec(m, k); var z = ecran('choix', m.titre, 'jouer-' + m.id), max = petit() ? 2 : 4, pris = [{ p: 0, niveau: court() ? 'facile' : 'vrai' }], haut = el('div', 'salon'), c = toileDans(haut), l = el('div', 'sieges'), bas = el('div', 'rang'), COUL = ['#e23b3b', '#1f9fc4', '#e0a21b', '#2f9e6e'], s, joues = {};
    z.classList.add('places'); z.appendChild(haut); z.appendChild(l); z.appendChild(bas); K.COUL = COUL;
    s = scene(c, function (t) { return m.parties.map(function (p, i) { var q = joues[i] > t - 1 || pris.some(function (x) { return x.p === i; }), d = joues[i] === undefined ? 9 : t - joues[i]; return { inst: p.inst, depuis: q ? d : 9, tient: q && d < 1, duree: 0.8, sens: Math.floor(t) % 2, moi: q ? COUL[i] : 0, coup: 'boum' }; }); }, 0.8); s.lieu(m.lieu);
    function poser() { asseoir(haut, s, 4); }
    m.parties.forEach(function (p, i) { var b = el('button', 'musicien'); b.type = 'button'; b.dataset.p = i; b.appendChild(el('span', '', p.nom.replace(/^(La|Le|Les) (petit )?/, ''))); b.setAttribute('aria-label', p.nom); b.onclick = function () { var k = pris.findIndex(function (x) { return x.p === i; }); if (k >= 0) { if (pris.length > 1) pris.splice(k, 1); } else { if (pris.length >= max) pris.shift(); pris.push({ p: i, niveau: court() ? 'facile' : 'vrai' }); entendre(i); S.dire(nomme(p)); } rendre(); }; haut.appendChild(b); });
    // bas : face à face ; le même air avec d'autres instruments, qu'on entend tout de suite ; et on joue
    function nomme(p) { var x = TX.INSTRUMENTS[p.inst]; return x ? p.nom + ' : ' + x : p.nom; }
    function entendre(i) { joues[i] = performance.now() / 1000; var n = m.parties[i].notes[0]; S.un(m.parties[i].inst, n, 0.6, 0.8); }
    function rendre() {
      pris.sort(function (a, b) { return a.p - b.p; }); qsa('.musicien', haut).forEach(function (b, i) { b.setAttribute('aria-pressed', pris.some(function (x) { return x.p === i; })); }); l.innerHTML = '';
      pris.forEach(function (x) { var p = m.parties[x.p], r = el('div', 'siege'), n = el('b', '', p.nom), ins = TX.INSTRUMENTS[p.inst]; if (ins) n.appendChild(el('small', '', ins)); r.style.setProperty('--c', COUL[x.p]); r.appendChild(n); var u = el('div', 'deux'); ['facile', 'vrai'].forEach(function (k) { var nb = p[k].touches.length, b = bouton(k === 'facile' ? (nb > 1 ? 'Deux touches' : T.un) : nb < 2 ? 'Tout le rythme' : nb + ' touches', '', function () { x.niveau = k; rendre(); S.dire(b.textContent); }, k === 'facile' ? 'un' : 'tous'); b.setAttribute('aria-pressed', x.niveau === k); b.dataset.niveau = k; u.appendChild(b); }); r.appendChild(u); l.appendChild(r); });
      bas.innerHTML = ''; if (pris.length > 1 && !(petit() && innerWidth > innerHeight)) { var f = bouton(cote ? T.cote : T.face, '', function () { cote = !cote; noter(); rendre(); S.dire(cote ? T.cote : T.face); }, cote ? 'cote' : 'tourne'); f.id = 'face'; bas.appendChild(f); } if (m.orchestres) { var k2 = ((m.choix || 0) + 1) % m.orchestres.length, au = bouton(m.orchestres[k2].q, '', function () { S.ouvrir(); places(m, k2); debut(E.avec(m, k2)); }, 'encore'); au.id = 'orchestre'; bas.appendChild(au); } var go = bouton(T.partir, 'fort', function () { S.ouvrir(); concert({ mode: 'jouer', m: m, sieges: pris }); }, 'joue'); go.id = 'partir'; bas.appendChild(go);
    }
    rendre(); setTimeout(poser, 0); X = { taille: poser }; dit(max === 2 ? T.placesTel : T.places);
  }

  function debut(m) { S.horloge(); var O2 = S.O(), t = S.heure() + 0.1; if (!O2 || S.fige()) return; S.taire(); O2.prepare(m.parties[0].inst, m.parties[0].notes); m.parties[0].notes.forEach(function (n) { if (n.b >= (m.id === 'jasmin' ? 5.9 : 6)) return; O2.finit(O2.joue(m.parties[0].inst, n, t + n.b * 60 / m.tempo, 0.9), t + (n.b + n.d * 0.96) * 60 / m.tempo); }); }

  /* ---------- le concert ---------- */
  var RANGS = [['KeyA', 'KeyS', 'KeyD', 'KeyF', 'KeyG', 'KeyH', 'KeyJ'], ['Digit1', 'Digit2', 'Digit3', 'Digit4', 'Digit5', 'Digit6', 'Digit7'], ['KeyQ', 'KeyW', 'KeyE', 'KeyR', 'KeyT', 'KeyY', 'KeyU'], ['KeyZ', 'KeyX', 'KeyC', 'KeyV', 'KeyB', 'KeyN', 'KeyM']], LETTRES = ['QSDFGHJ', '1234567', 'AZERTYU', 'WXCVBN?'];
  function concert(o) {
    var m = o.m, titre = o.mode === 'chef' ? 'Chef : ' + m.titre : m.titre, z = ecran('concert', titre, o.mode + '-' + m.id), bande = el('div', 'bande'), toile, s, A = { o: o, etat: 'depart', M: null }, h = new Map(), vus = [], etats = m.parties.map(function () { return { depuis: -9, sens: 0 }; }), n = o.sieges.length, muets = {}, force = 1, zones = [], base = o.mode === 'vrai' ? m.tempo * 0.7 : court() && n ? m.tempo * 0.85 : m.tempo, dite = 0, portee = null, dernierTic = -9; (o.muets || []).forEach(function (i) { muets[i] = 1; });
    var compte = Math.max(m.mesure, m.temps * 2) * (m.mesure < 4 && m.temps === 1 ? 2 : 1), debut = -compte, chef = o.mode === 'chef', battues = [], b; if (chef) for (b = -4; m.levee + b * m.temps < m.duree - 0.01; b++) battues.push({ b: m.levee + b * m.temps, d: m.temps });
    if (chef) debut = battues[0].b; z.className = o.mode + ' n' + n + (cote ? ' cote' : ' face'); z.appendChild(bande); toile = toileDans(bande); s = scene(toile, null); s.lieu(m.lieu); s.taille(4); A.bande = bande;
    o.sieges.forEach(function (q, i) {
      var p = m.parties[q.p], f = p[q.niveau], d = el('div', 'zone z' + i), c = toileDans(d, 'piste'), t = el('div', 'touches'); d.style.setProperty('--c', K.COUL ? K.COUL[q.p] : '#e23b3b'); d.dataset.s = i; if (o.mode === 'vrai') { d.classList.add('papier'); portee = window.Portee(c, f.notes, { fa: p.id === 'basse', ton: m.ton, mesure: m.mesure, levee: m.levee, fin: m.duree }); }
      (o.mode === 'vrai' ? [{ c: '#d8242a' }] : f.touches).forEach(function (x, k) { var w = el('button', 'touche' + (x.un ? ' un' : '')); w.type = 'button'; w.dataset.k = k; w.style.setProperty('--n', x.c); w.appendChild(el('span', '', o.mode === 'vrai' ? 'J’ai joué' : x.nom || p.nom.replace(/^(La|Le|Les) /, ''))); w.setAttribute('aria-label', p.nom + (x.nom ? ', ' + x.nom : '')); var der = 0; w.addEventListener('pointerdown', function (e) { e.preventDefault(); der = performance.now(); try { w.releasePointerCapture(e.pointerId); } catch (y) { /* souris */ } toucher(i, o.mode === 'vrai' ? null : k); }); w.addEventListener('click', function () { if (performance.now() - der > 700) toucher(i, o.mode === 'vrai' ? null : k); }); t.appendChild(w); });
      d.appendChild(t); var chip = bouton(T.continuer, 'chip', function () { var u = A.M.sieges[i]; A.M.seul(i, !u.seul); chip.hidden = !u.seul; chip.firstChild.textContent = insec(u.seul ? T.reprendre : T.continuer); d.classList.toggle('seul', u.seul); }); chip.hidden = true; d.appendChild(chip); z.appendChild(d); zones.push({ z: d, c: c, t: t, chip: chip, f: f, q: q, eclat: [], ici: -1, w: qsa('.touche', t) });
    });
    if (n > 1) z.insertBefore(bande, z.children[1 + Math.floor((n + 1) / 2)] || null); if (n > 1 && innerWidth < innerHeight || n > 2) { z.classList.add('milieu'); if (n === 2) z.insertBefore(bande, zones[1].z); else z.insertBefore(bande, zones[2].z); } else z.insertBefore(bande, z.firstChild);
    if (chef) pupitre(); if (o.mode === 'cuisine') bande.classList.add('grand'); s.taille(4);

    /* le départ : quand le son est prêt */
    var O2 = S.O(); m.parties.forEach(function (p) { if (O2) O2.prepare(p.inst, p.notes); });
    var M = A.M = new window.Moteur({ parties: m.parties.map(function (p) { return p.notes; }), sieges: chef ? [{ partie: -1, notes: battues, chef: true }] : o.sieges.map(function (q) { var f = m.parties[q.p][q.niveau]; return { partie: q.p, notes: f.notes, aide: f.aide }; }), tempo: base, debut: debut, fin: m.duree, min: chef ? 0.4 : 0.45, max: chef ? 2 : 1.2 });
    dit(chef ? T.chef : o.mode === 'vrai' ? (o.micro ? T.vraiMicro : T.vrai) : n ? T.depart : ['Prenez vos casseroles !', 'Prenez vos casseroles : l’orchestre joue l’air, et la cuisine fait le rythme !']);
    var ici = tour, vu = performance.now(); (function attendre() { if (ici !== tour) return; var passe = (performance.now() - vu) * VITE; if (passe < 1100 || S.parle() && passe < 6500 || !S.pret() && passe < 7500) return setTimeout(attendre, 60); S.horloge(); A.etat = 'joue'; M.partir(S.heure() + 0.15); if (o.micro) ecouter(); })();
    A.pause = function () { h.clear(); if (A.etat === 'joue') { A.etat = 'pause'; dit(T.pause, true); z.classList.add('en-pause'); } }; A.arrete = function () { A.etat = 'fini'; h.clear(); };
    function reprendre() { if (A.etat !== 'pause') return; A.etat = 'joue'; z.classList.remove('en-pause'); S.ouvrir(); M.h = S.heure(); M.trace.push([M.h, M.p]); $('#bulle').textContent = ''; }
    z.onpointerdown = function () { reprendre(); };

    A.pompe = function (t) {
      if (A.etat !== 'joue') return; var P = S.O();
      M.tic(t).forEach(function (e) {
        if (e.quoi === 'fin') { var x = h.get(e.n); if (x && P) P.finit(x, e.t); h.delete(e.n); return; } var g = muets[e.p] ? 0 : force * (n && o.mode !== 'vrai' ? 0.72 : 0.9) * (S.parle() ? 0.7 : 1); if (o.micro && !o.casque && !m.parties[e.p].notes[0].coup) g = 0; if (g && P && !S.fige()) h.set(e.n, P.joue(m.parties[e.p].inst, e.n, e.t, g)); if (!muets[e.p]) vus.push(e);
      });
      // les tics du départ, sur l'heure du son
      if (!chef) for (var q = Math.max(dernierTic, debut - m.temps); q + m.temps < Math.min(m.levee, M.p) + 0.001; ) { q += m.temps; if (q >= m.levee - 0.001 || q < debut - 0.001) { if (q >= m.levee - 0.001) break; continue; } dernierTic = q; if (P && !S.fige()) P.joue('tic', { coup: q === debut ? 'ticfort' : 'tic' }, Math.max(t, heureDe(q, t)), 0.8); A.tic = Math.round((m.levee - q) / m.temps); }
      veiller(t); if (M.fini && A.etat === 'joue') { A.etat = 'fini'; plusTard(finir, 900); }
    };
    function heureDe(b, t) { var l = M.trace, i; for (i = l.length - 1; i > 0; i--) if (l[i - 1][1] <= b && b <= l[i][1]) return l[i - 1][0] + (l[i][0] - l[i - 1][0]) * (b - l[i - 1][1]) / (l[i][1] - l[i - 1][1] || 1); return t; }
    function force1(i) { return m.parties[o.sieges[i].p]; }
    function toucher(i, k, tard) {
      if (A.etat === 'pause') { reprendre(); } if (A.etat !== 'joue') { return; } var t = S.heure(), P = S.O(), p = force1(i), Z = zones[i], x = Z.f.touches[k === null ? 0 : k], r = M.toucher(i, k, t - (tard || S.retard())), fige = !P || S.fige(); if (M.sieges[i].seul) { Z.chip.click(); return; }
      if (r.ok) { if (!fige && o.mode !== 'vrai') { h.set(r.n, P.joue(p.inst, r.n, t, 1.12)); } else if (!fige && !o.micro) h.set(r.n, P.joue(p.inst, r.n, t, 0.3)); vus.push({ quoi: 'joue', p: o.sieges[i].p, n: r.n, t: t, moi: true }); Z.eclat.push({ k: r.n.k === undefined ? 0 : k === null ? 0 : k, t: t, bon: true }); Z.chip.hidden = true; dite = Math.min(dite, 1); }
      else if (!r.repos || x.m || x.coup) { Z.eclat.push({ k: k || 0, t: t }); if (!fige && o.mode !== 'vrai') { var y = x.coup || p.notes[0].coup ? { coup: x.coup || x.nom } : r.n && r.tot ? r.n : { m: x.m || (r.n && r.n.m) || 60 }; if (!y.coup && !y.m && !y.acc) y = { m: 60 }; P.finit(P.joue(p.inst, y, t, 0.32), t + 0.14); } }
    }
    A.toucher = toucher; A.zones = zones;
    // celui qu'on attend : sa touche s'allume, puis on le lui dit, puis on lui propose de jouer à sa place
    function veiller(t) { zones.forEach(function (Z, i) { var a = M.attend(i), tard = a && M.p > a.b + 0.12 && M.attente > 0 ? M.attente : 0, k = a && (tard > 0.5 || o.mode === 'vrai' && M.p > a.b - 0.3) ? o.mode === 'vrai' ? 0 : a.k || 0 : -1; if (k !== Z.ici) { Z.ici = k; Z.w.forEach(function (w, j) { w.classList.toggle('ici', j === k); }); } Z.z.classList.toggle('attendu', tard > 0.5); if (tard * VITE > 5 && dite < 2 && dite !== i + 10 && !o.micro) { dite = 2; dit(o.mode === 'vrai' ? T.vrai : n > 1 ? T.aToiPartie(m.parties[o.sieges[i].p].nom.toLowerCase()) : T.aToi); } if (tard * VITE > 9 && Z.chip.hidden) Z.chip.hidden = false; }); if (chef && M.attente * VITE > 1.6 && M.p > 0.5 && !A.stop) { A.stop = true; dit(T.chefStop); } else if (chef && M.attente === 0 && M.p > 1) A.stop = false; }

    A.image = function (t) {
      if (A.etat !== 'pause') vus = vus.filter(function (e) { if (e.t > t) return true; var q = etats[e.p]; q.depuis = e.t; q.sens = q.sens ? 0 : 1; q.fin = e.n.b + e.n.d; q.coup = e.n.coup; q.duree = e.n.d / M.v; q.main = e.moi; q.couleur = e.n.m && !e.n.acc ? E.COULEURS[E.nom(e.n.m)] : null; return false; });
      var place = M.h === null ? debut : M.place(t), joue = A.etat === 'joue' || A.etat === 'fini'; s.dessine({ musiciens: m.parties.map(function (p, i) { var q = etats[i], k = o.sieges.findIndex(function (x) { return x.p === i; }); return { inst: p.inst, depuis: t - q.depuis, tient: joue && q.depuis > 0 && place < q.fin + 0.05, duree: q.duree, sens: q.sens, coup: q.coup, dort: !!muets[i] || A.etat === 'pause', moi: k >= 0 && K.COUL ? K.COUL[i] : 0, couleur: q.couleur }; }), temps: (place - m.levee) / m.temps, t: t });
      zones.forEach(function (Z, i) { if (portee) { var pr = M.attend(i); portee.dessine(Math.max(pr ? Math.min(place, pr.b) : place, debut), pr); return; } piste(Z, i, place, t); }); if (A.tic && M.p < m.levee && !chef) { var c = $('#compte'); if (!c) { c = el('div', ''); c.id = 'compte'; bande.appendChild(c); } if (c.textContent !== String(A.tic)) c.textContent = A.tic; } else if ($('#compte')) $('#compte').remove(); if (A.trace) A.trace(t);
    };
    function piste(Z, i, place, t) {
      var c = Z.c, g = c.getContext('2d'), L = c.clientWidth, H = c.clientHeight, d = Math.min(2, devicePixelRatio || 1), nb = Z.f.touches.length, l = L / nb, a = M.attend(i), u = Math.max(H / 4.2, 34), y, bas = H - 10; if (!L) return; if (c.width !== Math.round(L * d) || c.height !== Math.round(H * d)) { c.width = Math.round(L * d); c.height = Math.round(H * d); } g.setTransform(d, 0, 0, d, 0, 0); g.clearRect(0, 0, L, H); if (m.tempo > 120) u *= 0.8;
      for (var k = 0; k < nb; k++) { g.fillStyle = k % 2 ? 'rgba(255,255,255,.05)' : 'rgba(255,255,255,.11)'; g.fillRect(k * l, 0, l, H); } Z.eclat = Z.eclat.filter(function (e) { var v = (t - e.t) / 0.45; if (v >= 1 || v < 0) return v < 0; var q = Z.f.touches[e.k] || Z.f.touches[0]; g.globalAlpha = (1 - v) * (e.bon ? 0.75 : 0.22); g.fillStyle = e.bon ? q.c : '#fff'; g.fillRect(e.k * l, H * v * 0.6, l, H); g.globalAlpha = 1; return true; });
      g.strokeStyle = 'rgba(255,250,235,.7)'; g.lineWidth = 3; g.beginPath(); g.moveTo(0, bas); g.lineTo(L, bas); g.stroke(); var premier = M.sieges[i].i;
      for (k = premier; k < Z.f.notes.length; k++) { var n1 = Z.f.notes[k], q = Z.f.touches[n1.k], hh = Math.max(14, Math.min(n1.d, 2.5) * u - 5), ll = Math.min(l - 6, 190), x = n1.k * l + (l - ll) / 2; y = bas - (n1.b - Math.min(place, a ? a.b : place)) * u; if (y < -hh) break; if (y - hh > H) continue; g.fillStyle = q.c; g.beginPath(); g.roundRect(x, y - hh, ll, hh, Math.min(12, hh / 2)); g.fill(); g.fillStyle = 'rgba(255,255,255,.35)'; g.beginPath(); g.roundRect(x + 5, y - hh + 4, ll - 10, 4, 2); g.fill(); if (k === premier) { g.strokeStyle = '#fff'; g.lineWidth = 3; g.beginPath(); g.roundRect(x, y - hh, ll, hh, Math.min(12, hh / 2)); g.stroke(); } if (q.nom && hh > 19 && ll > 30 && !q.un) { g.fillStyle = '#fff'; g.font = '800 15px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; g.fillText(q.nom, x + ll / 2, y - 6); } }
    }

    /* le clavier : à chaque joueur sa rangée ; seul, la barre d'espace aussi */
    A.touche = function (e) { if (e.repeat || e.ctrlKey || e.metaKey || e.altKey) return false; if (chef) { if (e.code === 'Space') { battre(1); return true; } if (e.code === 'ArrowUp' || e.code === 'ArrowDown') { force = Math.max(0.35, Math.min(1.5, force + (e.code === 'ArrowUp' ? 0.2 : -0.2))); return true; } return false; }
      for (var i = 0; i < n; i++) { var k = RANGS[i].indexOf(e.code); if (n === 1 && (e.code === 'Space' || e.code === 'ArrowDown') && (zones[0].w.length === 1 || M.attend(0))) k = zones[0].w.length === 1 ? 0 : (M.attend(0).k || 0); if (k >= 0 && k < zones[i].w.length) { montrerLettres(); toucher(i, k); return true; } } return false; };
    function montrerLettres() { if (z.classList.contains('clavier')) return; z.classList.add('clavier'); zones.forEach(function (Z, i) { Z.w.forEach(function (w, k) { w.appendChild(el('kbd', '', LETTRES[i][k])); }); }); }

    /* le chef : la main qui descend donne le temps ; l'ampleur donne la force */
    function battre(f, quand) { if (A.etat === 'pause') reprendre(); if (A.etat !== 'joue') return; var t = S.heure() - (quand ? Math.max(0, Math.min(0.4, (performance.now() - quand) / 1000)) : 0), r;   /* l’heure du geste, pas celle où la page l’a lu */
      if (f !== undefined && f !== null) force += (f - force) * 0.5; r = M.toucher(0, null, t); if (r.ok) { A.coups = (A.coups || 0) + 1; A.flash = t; if (A.coups === 5) dit(T.chefVa, true); if (r.n.b < m.levee - 0.01 && S.O() && !S.fige()) S.O().joue('tic', { coup: 'tic' }, t, 0.7); } }
    function pupitre() {
      var zone = el('button', 'pupitre'), pts = [], haut = 0, extr = 0, sens = 0, monte = false, bas0 = 0, doigt = null, r = el('div', 'pupitres'); zone.type = 'button'; zone.setAttribute('aria-label', 'Bats la mesure ici'); bande.classList.add('grand'); bande.appendChild(zone); z.appendChild(r); var c = toileDans(zone, 'lueur');
      m.parties.forEach(function (p, i) { var b = bouton(p.nom.replace(/^(La|Le|Les) /, ''), '', function () { muets[i] = muets[i] ? 0 : 1; b.setAttribute('aria-pressed', !muets[i]); if (muets[i] && S.O()) h.forEach(function (x, k) { if (p.notes.indexOf(k) >= 0) S.O().finit(x, S.heure()); }); S.taire(); }); b.setAttribute('aria-pressed', 'true'); b.style.setProperty('--c', K.COUL[i]); r.appendChild(b); });
      zone.addEventListener('pointerdown', function (e) { if (doigt !== null) return; e.preventDefault(); doigt = e.pointerId; try { zone.setPointerCapture(doigt); } catch (y) { /* rien */ } extr = haut = bas0 = e.clientY; sens = 0; monte = false; pts.push([e.offsetX, e.offsetY, performance.now()]); battre(null, e.timeStamp); });
      zone.addEventListener('pointermove', function (e) { if (e.pointerId !== doigt) return; (e.getCoalescedEvents && e.getCoalescedEvents().length ? e.getCoalescedEvents() : [e]).forEach(function (q) { var y = q.clientY; pts.push([e.offsetX, e.offsetY, performance.now()]); if (sens >= 0 && y > extr) { extr = y; if (extr - haut > 16) sens = 1; } else if (sens <= 0 && y < extr) { extr = y; if (bas0 - extr > 16) { sens = -1; monte = true; } } if (sens === 1 && extr - y > 7) { if (monte) battre(Math.max(0.35, Math.min(1.5, 0.3 + (extr - haut) / Math.max(200, zone.clientHeight) * 2.2)), q.timeStamp); bas0 = extr; sens = -1; extr = y; monte = true; } else if (sens === -1 && y - extr > 7) { haut = extr; sens = 1; extr = y; } else if (sens === 0) { if (y < extr) extr = y; } }); });
      ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (x) { zone.addEventListener(x, function (e) { if (e.pointerId === doigt) doigt = null; }); }); zone.addEventListener('keydown', function (e) { if (e.code === 'Space' || e.code === 'Enter') e.preventDefault(); if (e.code === 'Enter' && !e.repeat) battre(1); });
      A.trace = function (t) { var L = zone.clientWidth, H = zone.clientHeight, g = c.getContext('2d'), d = Math.min(2, devicePixelRatio || 1), now = performance.now(), i; if (c.width !== L * d || c.height !== H * d) { c.width = L * d; c.height = H * d; } g.setTransform(d, 0, 0, d, 0, 0); g.clearRect(0, 0, L, H); pts = pts.filter(function (q) { return now - q[2] < 420; }); g.lineCap = 'round'; for (i = 1; i < pts.length; i++) { if (pts[i][2] - pts[i - 1][2] > 90) continue; var v = 1 - (now - pts[i][2]) / 420; g.strokeStyle = 'rgba(255,226,140,' + v + ')'; g.lineWidth = 3 + 9 * v; g.beginPath(); g.moveTo(pts[i - 1][0], pts[i - 1][1]); g.lineTo(pts[i][0], pts[i][1]); g.stroke(); } if (A.flash && t - A.flash < 0.3 && pts.length) { var q = pts[pts.length - 1], w = (t - A.flash) / 0.3; g.strokeStyle = 'rgba(255,240,190,' + (1 - w) + ')'; g.lineWidth = 5; g.beginPath(); g.arc(q[0], q[1], 14 + 50 * w, 0, 7); g.stroke(); }
        var a = M.attend(0); if (A.etat === 'joue' && a) { var reste = m.levee - a.b; g.fillStyle = 'rgba(43,16,30,.72)'; g.font = '800 17px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; var tx = reste > 0 ? 'Encore ' + Math.round(reste / m.temps) + ' coup' + (reste / m.temps > 1.5 ? 's' : '') : Math.round(M.vitesse / m.temps) + ' battements par minute', lg = g.measureText(tx).width + 26; g.beginPath(); g.roundRect(L / 2 - lg / 2, H - 38, lg, 30, 15); g.fill(); g.fillStyle = '#ffe9b8'; g.fillText(tx, L / 2, H - 17); } };
    }

    /* le micro : la note attendue, à l'octave près ; une note répétée doit être rejouée, ou avoir assez duré */
    function ecouter() { var der = { m: null, t: 0, f: 0, lache: true }, ap = m.parties[o.sieges[0].p]; O.ouvrir(function (r, ms) { if (A.etat !== 'joue') return; if (r.etat === 'perdu') { o.micro = false; dit(T.microNon); return; } if (r.etat !== 'note') { der.lache = true; return; } var a = M.attend(0); if (!a) return; var d = Math.abs(((r.m - a.m) % 12 + 18) % 12 - 6), neuf = der.lache || der.m === null || Math.abs(((der.m - a.m) % 12 + 18) % 12 - 6) > 0.6 || r.force > der.f * 1.6 || S.heure() - der.t > der.d; if (d < 0.6 && neuf && !M.tropTot(0, S.heure() - 0.18)) { var av = M.sieges[0].i; toucher(0, null, 0.18); if (M.sieges[0].i > av) { der = { m: a.m, t: S.heure(), f: r.force, d: a.d / M.v * 0.9, lache: false }; } } der.f = Math.max(der.f * 0.97, r.force * 0.8); }, true).catch(function () { o.micro = false; o.casque = true; dit(T.microNon); }); void ap; }

    function finir() {
      var vrai = M.vraiment(), P = S.O(), t; if (P && !S.fige()) P.bravo(S.heure() + 0.05); if (chef && vrai) reussi('chef'); if (o.mode === 'jouer' && vrai) reussi(m.id); if (o.mode === 'vrai' && o.micro && vrai) reussi('vrai'); t = chef ? T.chefFin : o.mode === 'vrai' ? T.vraiFin : !n ? ['Quel concert dans la cuisine !', 'Quel concert dans la cuisine ! Merci aux casseroles.'] : !vrai ? T.finOrdi : n > 1 ? T.fin : T.finSeul;
      var l = [bouton('Encore', 'fort', function () { S.ouvrir(); concert(o); }, 'encore')]; if (o.mode === 'jouer') l.push(bouton(n > 1 ? 'Échangez vos places' : 'Une autre place', '', function () { places(m); }, 'tourne')); if (o.mode !== 'cuisine') l.push(bouton('Un autre morceau', '', function () { choisir(o.mode); }, 'suite'));
      feuille(chef ? 'Bravo, chef !' : n === 1 ? 'C’était ton concert !' : 'C’était votre concert !', t, l, o.mode === 'vrai' && !o.micro ? function (z2) { z2.appendChild(bouton(T.parent, '', function () { this.disabled = true; parent(z2, 'labo/ensemble/' + m.id.replace(/_/g, '-'), m.titre, 'Jouer « ' + m.titre + ' » sur son instrument avec l’orchestre'); }, 'maison')); } : null, m.dit);
    }
    X = A; return A;
  }
  function feuille(titre, t, boutons, plus, savoir) {
    var f = $('#feuille'), c = el('div', 'carton'), r = el('div', 'rang'); f.innerHTML = ''; c.appendChild(el('h2', '', titre)); c.appendChild(el('p', '', long(t))); if (savoir) c.appendChild(el('p', 'savoir', long(savoir))); boutons.forEach(function (b) { r.appendChild(b); }); c.appendChild(r); if (plus) { var z = el('div', 'rang'); c.appendChild(z); plus(z); } f.appendChild(c); f.hidden = false; f.setAttribute('aria-label', titre); dernier = long(t) + (savoir ? ' ' + long(savoir) : ''); $('#bulle').textContent = ''; plusTard(function () { S.dire(dernier); }, 1100); try { boutons[0].focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }

  /* ---------- avec un vrai instrument ---------- */
  function reglerVrai(m) {
    var z = ecran('choix', m.titre, 'vrai-' + m.id), q = { p: 0, micro: false, casque: false }, a = el('div', 'reglages'), c, p; z.classList.add('regler'); K.COUL = K.COUL || ['#e23b3b', '#1f9fc4', '#e0a21b', '#2f9e6e']; var pap = el('div', 'papier apercu'); c = toileDans(pap); z.appendChild(pap); z.appendChild(a);
    function ligne(l) { var r = el('div', 'deux'); l.forEach(function (x) { var b = bouton(x[0], '', function () { x[2](); rendre(); S.dire(x[4] ? long(x[4]) : x[0]); if (x[4]) dit(x[4], true); }, x[3]); b.setAttribute('aria-pressed', x[1]); r.appendChild(b); }); a.appendChild(r); }
    function rendre() { a.innerHTML = ''; ligne([['La mélodie', q.p === 0, function () { q.p = 0; }, ''], ['La basse', q.p === 1, function () { q.p = 1; }, '']]); ligne([[T.sansMicro, !q.micro, function () { q.micro = false; }, 'un'], [T.micro, q.micro, function () { q.micro = true; }, 'micro', q.casque ? T.avecCasque : T.pasCasque]]); if (q.micro) ligne([[T.sansCasque, !q.casque, function () { q.casque = false; }, '', T.pasCasque], [T.casque, q.casque, function () { q.casque = true; }, 'casque', T.avecCasque]]); var g = bouton(T.partir, 'fort', function () { S.ouvrir(); concert({ mode: 'vrai', m: m, sieges: [{ p: q.p, niveau: 'vrai', }], micro: q.micro, casque: q.casque, seule: true }); }, 'joue'); g.id = 'partir'; a.appendChild(g); p = window.Portee(c, m.parties[q.p].vrai.notes, { fa: q.p === 1, ton: m.ton, mesure: m.mesure, levee: m.levee, fin: m.duree }); X = { image: function () { p.dessine(0, m.parties[q.p].vrai.notes[0]); } }; }
    rendre(); dit(['Que joues-tu ?', 'Quelle partie joues-tu ? Et veux-tu que je t’écoute, ou touches-tu l’écran ?']);
  }

  document.addEventListener('keydown', function (e) { if (e.code === 'Escape' && !$('#maison').hidden) { accueil(); return; } if (!$('#feuille').hidden) return; if (X && X.touche && X.touche(e)) e.preventDefault(); });
  addEventListener('contextmenu', function (e) { if (document.body.classList.contains('e-concert')) e.preventDefault(); });

  K.dit = dit; K.el = el; K.bouton = bouton; K.ecran = ecran; K.plusTard = plusTard; K.toileDans = toileDans; K.scene = scene; K.long = long; K.court = court; K.reussi = reussi; K.feuille = feuille; K.accueil = accueil; K.calme = function () { return calme; }; K.insec = insec; K.qsa = qsa; K.jouer = function (x) { X = x; }; K.COUL = ['#e23b3b', '#1f9fc4', '#e0a21b', '#2f9e6e'];
  K.etat = function () { return { ecran: document.body.dataset.ecran, etat: X && X.etat, X: X, place: X && X.M ? X.M.p : null, faits: Object.keys(memo.faits), court: court(), muet: S.muet }; }; K.choisir = choisir; K.places = places; K.concert = concert; K.histoire = histoire; K.reglerVrai = reglerVrai; K.carte = carte; K.asseoir = asseoir; K.parent = parent; K.bulle = function (t) { $('#bulle').textContent = insec(t); }; K.garde = function (t) { dernier = t; }; window.JeuEnsemble = K;
  addEventListener('DOMContentLoaded', function () {
    var a = location.hash.slice(1), h = /^histoire-(.+)/.exec(a), l = /^labo-(.+)/.exec(a), j = /^(jouer|vrai)-(.+)/.exec(a), x; accueil.vu = true;
    if (a === 'monde' || /^pays-/.test(a)) window.Voyage.ouvrir(a); else if (h && (x = TX.HISTOIRES.filter(function (q) { return q.id === h[1]; })[0])) histoire(x); else if (l && TX.LABOS[l[1]]) window.Labos.ouvrir(l[1]); else if (j && E.un(j[2])) (j[1] === 'jouer' ? places : reglerVrai)(E.un(j[2])); else if (T.portes[a]) choisir(a); else accueil();
  });
})();
