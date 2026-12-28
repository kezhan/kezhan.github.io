/* LE MOTEUR DE FILM. Un film est une donnée : une liste de scènes. Une voix raconte, l'image bouge, et le film attend l'enfant. Rien à télécharger d'autre que les images.
 *
 * ÉCRIRE UN FILM (voir films/vague.js, le plus simple) :
 *   Films.vague = {
 *     titre, question (l'affiche), ton (#couleur), musique: { gamme, tempo, base, timbre: 'corde'|'flute'|'boite' }, image: 'vague' (une clé d'images.js),
 *     masque: { plans, flux } (voir toile.js), maison: [titre, texte] (l'essai à faire en vrai), lien: [dossier, texte], signe: l'id du geste « ecrire »,
 *     scenes: [ {
 *       id, chap: 'un chapitre commence ici' (facultatif),
 *       dit: [ 'une phrase', ['la même, courte', 'la même, plus riche'] ],      le même nombre de phrases aux deux niveaux ; courtes (moins de 200 signes)
 *       vue: [x0, y0, x1, y1],                                                 ce que l'on voit en entier, en points de l'image
 *       effets: { tourb, pousse, lampe, relief… },                             tout ce que sait faire toile.js
 *       dessin: function (c, o) { },                                           un dessin par-dessus : o.p(x, y) la place à l'écran, o.k l'échelle, o.u l'horloge, o.t le temps, o.m la mémoire
 *       geste: { type, dit, aide, oui, … },                                    ce que l'enfant fait ici (voir gestes.js) ; id: la clé où sa réponse est gardée dans m
 *       si: function (m) { return m.choix === 1; }                             la scène n'a lieu que si… : c'est ainsi que l'on choisit la suite
 *     } ] }
 * UN FILM DESSINÉ, sans image (la salle des sciences, voir films/moitie.js) : à la place d'« image », peint: [largeur, hauteur] et quoi: 'ce que l'on voit' ; « dessin » peint alors tout l'écran (voir pinceau.js), et la caméra est libre.
 *   sons: { 2.5: 'corde:220' } dans une scène : un bruit quand l'horloge passe là.   salle: 'savoirs' : la salle de l'accueil.   idee: [dossier, texte] : la notion du livre, à côté du jeu (lien).
 *   vues: ['pleinelune'] : de vraies images dans un film dessiné (des clés d'images.js), posées par P.photo ; elles sont créditées à la fin.   vrai: 'la petite histoire vraie' et essai: [adresse, texte], l'expérience de la maison : la page de fin les montre.
 * L'HORLOGE D'UNE SCÈNE, u, compte en phrases : 0 au début de la première, 1.5 au milieu de la deuxième ; avec n phrases, le geste va de n à n+1 (il avance avec le doigt), et sa réponse de n+1 à n+2.
 * Une vue ou un effet est donc : une valeur ; ou des étapes { 0: valeur, 1.5: valeur, 3: valeur }, reliées en douceur ; ou une fonction (u, m, t). Rien à régler quand un texte change de longueur.
 * Une phrase peut aussi être une fonction (m) : la voix se souvient de ce que l'enfant a fait. m : la mémoire du film (les gestes y rangent leur réponse).
 * Le film avance sans voix (chaque phrase a sa durée), et sans mouvement si l'appareil le demande : une image fixe par phrase.
 *
 *   var f = Film(zone, film, { images, court, calme, soustitres, reprise: { s, m }, niveau, fin(bilan), garde(reprise), note(juste) }) ; f.jouer(), f.pause(), f.aller(secondes), f.fermer(), f.etat() */
(function (racine) {
  'use strict';
  function borne(x, a, b) { return Math.max(a, Math.min(b, x)); }
  function doux(u) { return u * u * (3 - 2 * u); }
  function estEtapes(v) { return v && typeof v === 'object' && !Array.isArray(v) && Object.keys(v).length > 0 && Object.keys(v).every(function (k) { return isFinite(k); }); }
  function entre(a, b, u) { if (typeof a === 'number') return a + (b - a) * u; if (!a || !b) return u < 0.5 ? a : b; if (a.length !== b.length) return u < 0.5 ? a : b; return a.map(function (x, i) { return entre(x, b[i], u); }); }
  function valeur(v, u, m, t) {
    if (typeof v === 'function') return v(u, m, t); if (!estEtapes(v)) return v; var k = Object.keys(v).map(Number).sort(function (a, b) { return a - b; }), i; if (u <= k[0]) return valeur(v[k[0]], u, m, t); if (u >= k[k.length - 1]) return valeur(v[k[k.length - 1]], u, m, t);
    for (i = 1; k[i] < u; i++); return entre(valeur(v[k[i - 1]], u, m, t), valeur(v[k[i]], u, m, t), doux((u - k[i - 1]) / (k[i] - k[i - 1])));
  }
  function insec(t) { return t.replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3}\b)/g, '$1\u00a0'); }
  function texte(p, court, m) { if (Array.isArray(p)) p = p[court ? 0 : 1]; return typeof p === 'function' ? p(m || {}) : p; }
  function duree(t) { return 0.75 + t.length / 14.2 + (t.match(/[.!?…]/g) || []).length * 0.22; }      // mesurée sur des voix françaises à vitesse 0,95
  // la liste des moments d'un film, dans l'ordre : c'est elle que suit la ligne de temps
  function moments(film, court, m) {
    var l = [], t = 0; film.scenes.forEach(function (s, i) {
      if (s.si && !s.si(m)) return; function met(o) { o.s = s; o.i = i; o.t = t; o.n = s.dit.length; l.push(o); t += o.d; } s.dit.forEach(function (p, k) { var x = texte(p, court, m); met({ genre: 'dit', k: k, x: x, d: duree(x) }); });
      if (s.geste) { var q = texte(s.geste.dit, court, m); met({ genre: 'geste', k: s.dit.length, x: q, d: duree(q) }); if (s.geste.oui) { var o = texte(s.geste.oui, court, m); met({ genre: 'oui', k: s.dit.length + 1, x: o, d: duree(o) }); } }
    }); l.duree = t; return l;
  }
  var ICONES = {
    jouer: '<path d="M8 5l12 7-12 7z" fill="currentColor"/>', pause: '<path d="M8 5v14M16 5v14" stroke-width="4"/>', recule: '<path d="M4.500 12a7.500 7.500 0 1 0 2.600-5.700"/><path d="M7.500 2.500v4.200h4.200"/><path d="M9 10.200v5M12.500 10.200h2.500v5h-2.500z" stroke-width="1.700"/>', st: '<rect x="3" y="5.500" width="18" height="13" rx="3"/><path d="M6.500 14.500h6M15 14.500h2.500M6.500 11h3M12 11h5.500"/>',
    calme: '<path d="M4 15.500c0-4.500 3.300-7.500 7.300-7.500s6.700 3 6.700 7.500zM18 13c1.200-2 3-2 3.500-.7.400 1.300-.8 3.200-3.500 3.200M7 15.500v2.500M15 15.500v2.500M11 8v7.500"/>', musique: '<path d="M9 18V6l10-2v12"/><circle cx="6.500" cy="18" r="2.500"/><circle cx="16.500" cy="16" r="2.500"/>', main: '<path d="M8.500 13V5.500a1.500 1.500 0 0 1 3 0V11l5.500 1.200c1.500.4 2 1.400 1.800 2.800l-.8 5.500H10L5.500 15c-.8-1.300 1-2.600 2-1.500z"/>'
  };
  function svg(n) { return '<svg viewBox="0 0 24 24" aria-hidden="true">' + ICONES[n] + '</svg>'; }

  function Film(zone, film, o) {
    var S = racine.Son, m = o.reprise && o.reprise.m || {}, L, pos = -1, dans = 0, marche = false, G = null, gInfo = null, progres = 0, attente = 0, T0 = 0, mort = false, fig = !!o.calme, lent = !!o.lent, court = !!o.court, imageIci = null, parti = -1, voixFinie = false, bilan = { faits: {}, seuls: {}, justes: 0, notes: 0 }, dernierDit = '', fondu = 0, sale = true, mesures = [];
    m.fait = m.fait || {}; if (o.reprise && o.reprise.b) bilan = o.reprise.b;
    zone.innerHTML = '<div class="scene"><canvas class="toile" aria-hidden="true"></canvas><canvas class="calque" role="img"></canvas></div><div class="bas"><p class="soustitre" aria-live="polite"></p><div class="panneau"></div><div class="aide" hidden></div><div class="commandes"><button type="button" class="c grand" data-c="jouer" aria-label="Lecture"></button><button type="button" class="c" data-c="recule" aria-label="Reculer de dix secondes">' + svg('recule') + '</button><div class="temps" role="slider" tabindex="0" aria-label="Le film" aria-valuemin="0"><i class="rail"><u></u></i></div><button type="button" class="c" data-c="st" aria-label="Sous-titres">' + svg('st') + '</button><button type="button" class="c" data-c="calme" aria-label="Voix lente">' + svg('calme') + '</button><button type="button" class="c" data-c="musique" aria-label="Musique">' + svg('musique') + '</button></div></div>';
    function $(q) { return zone.querySelector(q); } var scene = $('.scene'), calque = $('.calque'), cc = calque.getContext('2d'), stEl = $('.soustitre'), pan = $('.panneau'), aideEl = $('.aide'), bas = $('.bas'), temps = $('.temps'), rail = $('.rail u'), toile = racine.Toile($('.toile'), o.sansGL || !!film.peint), finesse = 0, L0 = 0, H0 = 0;
    function refaire() { var c = L && L[pos]; L = moments(film, court, m); if (c) for (var i = 0; i < L.length; i++) if (L[i].s === c.s && L[i].genre === c.genre && L[i].k === c.k) { pos = i; break; } chapitres(); }
    function chapitres() { [].slice.call(temps.querySelectorAll('b')).forEach(function (b) { b.remove(); }); L.forEach(function (x) { if (x.s.chap && x.genre === 'dit' && x.k === 0 || x.genre === 'geste') { var b = document.createElement('b'); b.className = x.genre === 'geste' ? 'g' + (m.fait[x.s.id] ? ' ok' : '') : 'ch'; b.style.left = 100 * x.t / L.duree + '%'; if (x.genre !== 'geste') b.title = x.s.chap; temps.appendChild(b); } }); }
    function mesurer() {
      var r = scene.getBoundingClientRect(); if (!r.width) return; L0 = r.width; H0 = r.height; var d = Math.min(2, racine.devicePixelRatio || 1); if (!finesse) finesse = Math.min(d, Math.sqrt(1.5e6 / (L0 * H0))); if (film.peint) d = finesse; var dessous = Math.max(0, r.bottom - bas.getBoundingClientRect().top); toile.taille(L0, H0, o.haut || 0, Math.min(dessous, H0 * 0.62), finesse);
      var w = Math.round(L0 * d), h = Math.round(H0 * d); if (calque.width !== w || calque.height !== h) { calque.width = w; calque.height = h; } cc.d = w / L0; sale = true; if (G && G.revoir) G.revoir();
    }
    function montrerImage(id, fin) { if (film.peint) { if (imageIci !== 'peint') { imageIci = 'peint'; toile.dim = film.peint; toile.canvas.style.display = 'none'; fondu = 1; sale = true; } return fin && fin(); } if (imageIci === id) return fin && fin(); imageIci = id; var v = o.images[id], i = v.el; if (!i) { i = v.el = new Image(); i.decoding = 'async'; i.src = racine.Images.adresse(id); } function va() { if (mort || imageIci !== id) return; toile.image(i, id === film.image ? film.masque : (film.masques || {})[id], v.t); fondu = 1; sale = true; if (fin) fin(); } if (i.complete && i.naturalWidth) va(); else { i.addEventListener('load', va); i.addEventListener('error', function () { if (fin) fin(); }); } }

    /* ---------- les moments ---------- */
    var mainMise = null, reste = null;      // reste : la suite d'un geste réussi pendant que l'on a mis en pause
    function horloge() { if (mainMise) return mainMise.u; var c = L[pos]; if (c.genre === 'geste') return c.n + progres; return c.k + borne(dans / c.d, 0, 1); }
    function ecrit(t) { stEl.textContent = insec(t); stEl.hidden = !(o.soustitres !== false || !entendu()) && !G; }
    function entendu() { return !S.muet && !!racine.speechSynthesis; }
    function dire(t) { dernierDit = t; voixFinie = false; parti = pos; if (!S.dire(t, { calme: lent, fin: function () { voixFinie = true; } })) voixFinie = false; }
    function entrer(k, ou) {
      if (mort) return; fermerGeste(); if (k >= L.length) return finir(); var avant = L[pos], c = L[k]; pos = k; dans = ou || 0; progres = m.fait[c.s.id] ? 1 : 0; montrerImage(c.s.image || film.image); if (c.genre === 'geste') { if (m.fait[c.s.id] && !m.fait[c.s.id].refaire) return entrer(k + 1); ouvrirGeste(c); }
      else { ecrit(c.x); if (marche) dire(c.x); else parti = -1; } if (!avant || avant.s !== c.s || c.genre === 'geste') { if (o.garde) o.garde({ s: c.s.id, m: propre(m), b: bilan }); zone.dataset.scene = c.s.id; calque.setAttribute('aria-label', film.peint ? film.quoi : o.images[imageIci].quoi); } mesurer();
    }
    function propre(x) { return JSON.parse(JSON.stringify(x)); }
    function suivant() { entrer(pos + 1); }
    function jouer() { if (mort || marche) return; if (pos >= L.length) pos = 0; marche = true; zone.classList.remove('arret'); boutons(); S.musique(film.musique); if (reste) { var f = reste; reste = null; if (G) return f(); } var c = L[pos]; if (!G) { dans = 0; ecrit(c.x); dire(c.x); } else dire(gInfo.x); }
    function pause() { if (!marche) return; marche = false; zone.classList.add('arret'); boutons(); S.taire(); S.musique(null); }
    function aller(t) { t = borne(t, 0, L.duree - 0.01); for (var i = L.length - 1; i > 0 && L[i].t > t; i--); if (L[i].genre !== 'geste' && t - L[i].t > L[i].d * 0.5 && i + 1 < L.length && L[i + 1].genre !== 'geste' && t > ici()) i++; entrer(i); if (!marche) sale = true; }
    function ici() { var c = L[pos]; return c ? c.t + Math.min(c.d, dans) : L.duree; }
    function finir() { if (mort) return; marche = false; boutons(); S.taire(); var tous = film.scenes.filter(function (s) { return s.geste; }), v = tous.filter(function (s) { return bilan.seuls[s.id] && !/^(avis|choisir)$/.test(s.geste.type); }).length; bilan.verifies = v; bilan.gestes = tous.length; pos = L.length - 1; if (o.fin) o.fin(bilan, m); }

    /* ---------- le geste ---------- */
    var A = {
      m: m, mort: false, ecran: function (x, y) { return toile.ecran(x, y); }, point: function (x, y) { return toile.point(x, y); }, k: function () { return toile.k; }, large: function () { return L0; }, milieu: function () { var h = bas.getBoundingClientRect().top - scene.getBoundingClientRect().top; return [L0 / 2, borne((h + (o.haut || 0)) / 2, 60, H0 - 60)]; },
      bruit: function (n) { S.bruit(n); }, calme: function () { return fig; }, petit: function () { return court; }, niveau: function () { return o.niveau || 7; }, attente: function () { return attente; }, avance: function (v) { progres = borne(v, 0, 1); sale = true; }, note: function (j) { bilan.notes++; if (j) bilan.justes++; if (o.note) o.note(j); },
      dire: function (t) { ecrit(t); dire(t); }, aide: function (n) { if (n <= 1 || n % 3 === 0) { attente = Math.max(attente, 8); ditAide(); } }, fini: function (seul, rep) { termine(seul, rep); }
    };
    function ditAide() { if (!G || G.aidee > performance.now() - 5000) return; G.aidee = performance.now(); if (gInfo.s.geste.aide) A.dire(texte(gInfo.s.geste.aide, court, m)); }
    function ouvrirGeste(c) {
      var g = c.s.geste; if (!g.id) g.id = c.s.id; gInfo = c; progres = 0; attente = 0; A.mort = false; zone.classList.add('attend'); zone.dataset.geste = g.type; pan.innerHTML = ''; aideEl.hidden = true; G = racine.Gestes.creer(g, A); if (g.depart && !m.lampe) m.lampe = g.depart.slice(0, 2);
      if (G.choix) { var r = document.createElement('div'); r.className = 'choix n' + G.choix.length; G.choix.forEach(function (q) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros'; b.textContent = insec(q[0]); b.onclick = function () { b.classList.add('pris'); q[1](); }; r.appendChild(b); }); pan.appendChild(r); }
      if (G.montrer) { var a = document.createElement('button'); a.type = 'button'; a.className = 'montre'; a.innerHTML = svg('main') + '<span>Montre-moi</span>'; a.onclick = function () { if (!G) return; a.disabled = true; S.bruit('clic'); G.montrer(); }; aideEl.innerHTML = ''; aideEl.appendChild(a); aideEl.hidden = false; }
      ecrit(c.x); stEl.hidden = false; if (marche) dire(c.x); mesurer(); if (G.panneau) { G.panneau(pan); mesurer(); }
      if (G.choix && !marche) sale = true;
    }
    function termine(seul, rep) {
      if (!gInfo || m.fait[gInfo.s.id]) return; var c = gInfo; m.fait[c.s.id] = { seul: !!seul }; bilan.faits[c.s.id] = 1; if (seul) bilan.seuls[c.s.id] = 1; progres = 1; if (/^(tracer|tirer|glisser|frotter|eclairer|bouger|melanger|tourner|ranger)$/.test(c.s.geste.type)) S.bruit('juste'); A.fige = true; var garde = G; if (!marche) { marche = true; zone.classList.remove('arret'); boutons(); S.musique(film.musique); }
      setTimeout(function va() { if (mort || G !== garde) return; if (!marche) { reste = va; return; } refaire(); var k = pos + 1; if (rep) { A.mort = true; var r = { genre: 'oui', s: c.s, i: c.i, k: c.n + 1, n: c.n, x: texte(rep, court, m), t: L[pos].t + L[pos].d, rep: true }; r.d = duree(r.x); if (L[k] && L[k].s === c.s && L[k].genre === 'oui') L[k].x = r.x, L[k].d = r.d; else L.splice(k, 0, r); var t = 0; L.forEach(function (x) { x.t = t; t += x.d; }); L.duree = t; chapitres(); } entrer(k); }, fig ? 150 : 480);
    }
    function fermerGeste() { reste = null; if (!G) return; A.mort = true; if (G.fermer) G.fermer(); G = null; gInfo = null; pan.innerHTML = ''; aideEl.hidden = true; zone.classList.remove('attend'); delete zone.dataset.geste; }
    function lieu(ev) { var r = calque.getBoundingClientRect(); return [ev.clientX - r.left, ev.clientY - r.top]; } var doigt = null;
    calque.addEventListener('pointerdown', function (ev) { if (ev.button > 0) return; if (!G || !G.debut) { if (!G) { if (marche) pause(); else jouer(); } return; } if (doigt !== null || m.fait[gInfo.s.id]) return; ev.preventDefault(); doigt = ev.pointerId; try { calque.setPointerCapture(ev.pointerId); } catch (e) { /* robot */ } G.debut(lieu(ev)); sale = true; });
    calque.addEventListener('pointermove', function (ev) { if (doigt !== ev.pointerId || !G || !G.bouge || m.fait[gInfo.s.id]) return; var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : []; (l.length ? l : [ev]).forEach(function (e) { if (G && !m.fait[gInfo.s.id]) G.bouge(lieu(e)); }); sale = true; });
    function leve(ev) { if (doigt !== ev.pointerId) return; doigt = null; if (G && G.lache) G.lache(); sale = true; } ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (n) { calque.addEventListener(n, leve); });

    /* ---------- les commandes ---------- */
    function boutons() { var b = $('[data-c=jouer]'); b.innerHTML = svg(marche ? 'pause' : 'jouer'); b.setAttribute('aria-label', marche ? 'Pause' : 'Lecture'); $('[data-c=st]').setAttribute('aria-pressed', o.soustitres !== false); $('[data-c=calme]').setAttribute('aria-pressed', lent); $('[data-c=musique]').setAttribute('aria-pressed', !S.sansMusique); }
    var FAIT = { jouer: function () { if (marche) pause(); else jouer(); }, recule: function () { S.bruit('clic'); aller(ici() - 10); }, st: function () { o.soustitres = o.soustitres === false; regle(); if (L[pos]) ecrit(stEl.textContent); mesurer(); }, calme: function () { lent = !lent; regle(); if (marche && L[pos]) dire(G ? gInfo.x : (dans = 0, L[pos].x)); }, musique: function () { S.sansMusique = !S.sansMusique; S.regler(); regle(); } };
    function regle() { boutons(); if (o.reglage) o.reglage({ st: o.soustitres !== false, lent: lent, musique: !S.sansMusique }); } [].slice.call(zone.querySelectorAll('[data-c]')).forEach(function (b) { b.onclick = function () { FAIT[b.dataset.c](); }; });
    function auDoigt(ev) { var r = temps.getBoundingClientRect(); return borne((ev.clientX - r.left - 8) / (r.width - 16), 0, 1) * L.duree; } var tire = false, cible = 0;
    temps.addEventListener('pointerdown', function (ev) { tire = true; try { temps.setPointerCapture(ev.pointerId); } catch (e) { /* robot */ } cible = auDoigt(ev); ligne(); }); temps.addEventListener('pointermove', function (ev) { if (tire) { cible = auDoigt(ev); ligne(); } }); temps.addEventListener('pointerup', function () { if (tire) { tire = false; aller(cible); } }); temps.addEventListener('pointercancel', function () { tire = false; });
    temps.addEventListener('keydown', function (ev) { var d = { ArrowLeft: -10, ArrowRight: 10 }[ev.key]; if (d) { ev.preventDefault(); aller(ici() + d); } });
    function clavier(ev) { if (ev.key === ' ' && !/^(BUTTON|A)$/.test((ev.target || {}).tagName)) { ev.preventDefault(); FAIT.jouer(); } } document.addEventListener('keydown', clavier);
    function mmss(t) { t = Math.round(t); return Math.floor(t / 60) + ' min ' + ('0' + t % 60).slice(-2); }
    function ligne() { var t = tire ? cible : ici(); rail.style.width = 100 * t / L.duree + '%'; temps.setAttribute('aria-valuemax', Math.round(L.duree)); temps.setAttribute('aria-valuenow', Math.round(t)); temps.setAttribute('aria-valuetext', mmss(t) + ' sur ' + mmss(L.duree)); }

    /* ---------- le battement ---------- */
    var avant = 0, dessine = 0;
    function battre(h) {
      if (mort) return; racine.requestAnimationFrame(battre); var brut = h - avant, dt = Math.min(0.1, brut / 1000 || 0); avant = h; if (document.hidden) return; var c = L[pos], fige = fig; if (!c) return; if (marche) T0 += dt;
      if (G) attente += dt; else if (marche && parti === pos) {
        dans += dt * (lent ? 0.82 : 1); var voix = S.parle();
        if (voixFinie && dans > Math.min(1.1, c.d * 0.5)) suivant(); else if (dans >= c.d && !voix) suivant(); else if (dans > c.d * 2.2 + 4) suivant();
      }
      c = L[pos]; if (!c) return; if (fige && !sale && fondu <= 0 && !G) return; if (h - dessine < 14 && !sale) return; if (!fige && brut < 200 && marche) juger(brut);
      var debut = performance.now(); dessine = h; sale = false; peindre(c, fige); ligne(); mesures.push(performance.now() - debut); if (mesures.length > 240) mesures.shift();
    }
    // une vieille tablette : si l'image saccade, on la peint un peu moins fine, jamais moins fluide
    var lentes = 0, vues = 0; function juger(d) { vues++; if (d > 27) lentes++; if (vues < 45) return; if (lentes > 22 && finesse > 0.55) { finesse *= 0.8; mesurer(); } vues = lentes = 0; }
    function peindre(c, fige) {
      var u = horloge(), t = fige ? 0 : T0, s = c.s, e = {}, k; if (fige && c.genre !== 'geste') u = Math.min(c.k + 0.85, c.k + 1); e.vue = valeur(s.vue || [0, 0].concat(film.peint || o.images[imageIci].t), u, m, t); if (s.sons) sonner(s, u); for (k in s.effets || {}) e[k] = valeur(s.effets[k], u, m, t);
      if (fige) { e.tourb = e.souffle = null; e.braise = 0; } else if (e.relief && !e.biais) e.biais = Math.sin(t * 0.33) * 0.9; if (fondu > 0) { fondu = Math.max(0, fondu - 0.05); e.noir = Math.max(e.noir || 0, fondu); if (fige) fondu = 0; }
      if (film.peint) toile.cadrer(e.vue, 1); else toile.peindre(e, t); cc.setTransform(cc.d, 0, 0, cc.d, 0, 0); cc.clearRect(0, 0, L0, H0); if (s.dessin) { cc.save(); s.dessin(cc, { p: toile.ecran, k: toile.k, u: u, t: t, m: m, l: L0, h: H0, haut: toile.haut, bas: H0 - toile.bas, fige: fige, Gestes: racine.Gestes }); cc.restore(); } if (film.peint && e.noir > 0) { cc.fillStyle = 'rgba(6,4,8,' + e.noir + ')'; cc.fillRect(0, 0, L0, H0); } if (G && G.dessine && !m.fait[s.id]) { cc.save(); G.dessine(cc, fige ? 0.2 : performance.now() / 1000); cc.restore(); }
    }
    var sonne = { s: null, u: 0 }; function sonner(s, u) { if (sonne.s !== s.id || u < sonne.u) sonne = { s: s.id, u: Math.floor(u) }; for (var k in s.sons) if (+k > sonne.u && +k <= u && marche) S.bruit(s.sons[k]); sonne.u = u; }
    function visible() { if (document.hidden && marche) pause(); } document.addEventListener('visibilitychange', visible); racine.addEventListener('resize', mesurer);
    if (film.vues && racine.Pinceau) film.vues.forEach(function (id) { racine.Pinceau.charger(id, function () { sale = true; }); }); L = moments(film, court, m); chapitres(); boutons(); var k0 = 0; if (o.reprise) L.some(function (x, i) { if (x.s.id === o.reprise.s) { k0 = i; return true; } }); entrer(k0); marche = false; racine.requestAnimationFrame(battre);
    return { jouer: jouer, pause: pause, aller: aller, redire: function () { if (dernierDit) S.dire(dernierDit, { calme: lent, fin: function () { voixFinie = true; } }); }, muet: function () { S.regler(); if (L[pos]) ecrit(stEl.textContent); if (!S.muet && marche) dire(G ? gInfo.x : L[pos].x); }, mesurer: mesurer, fermer: function () { mort = true; A.mort = true; fermerGeste(); S.taire(); S.musique(null); document.removeEventListener('keydown', clavier); document.removeEventListener('visibilitychange', visible); racine.removeEventListener('resize', mesurer); },
      voir: function (id, u, mem) { for (var x in mem || {}) m[x] = mem[x]; refaire(); mainMise = { u: u }; L.some(function (y, i) { if (y.s.id === id) { fermerGeste(); pos = i; return true; } }); montrerImage(L[pos].s.image || film.image); ecrit(L[pos].s.dit[Math.min(L[pos].s.dit.length - 1, Math.floor(u))] ? texte(L[pos].s.dit[Math.min(L[pos].s.dit.length - 1, Math.floor(u))], court, m) : ''); mesurer(); fondu = 0; },      // une image choisie, pour outils/planche.js
      suite: function () { return G && !m.fait[gInfo.s.id] ? G.suite() : null; }, etat: function () { var c = L[pos]; return { scene: c && c.s.id, genre: c && c.genre, geste: G && gInfo.s.geste.type, t: ici(), duree: L.duree, marche: marche, m: m, bilan: bilan, finesse: finesse, gl: !!toile.gl, peindre: mesures.slice() }; } };
  }
  Film.valeur = valeur; Film.moments = moments; Film.duree = duree; Film.texte = texte; Film.insec = insec; if (typeof module !== 'undefined') module.exports = Film; else { racine.Film = Film; racine.Films = racine.Films || {}; }
})(typeof window === 'undefined' ? this : window);
