// Le chemin de l'école — le jeu : écrans, son et voix, progression, et la boîte à outils des missions (missions.js).
// Une mission est une suite d'étapes écrites avec async/await ; quitter la mission annule toutes ses attentes.
var Jeu = (function () {
'use strict';
var $ = function (id) { return document.getElementById(id); };
var corps = document.body, CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
var I = Dessins.IMG, MISSIONS = null, age = '4', courante = -1, gen = 0, ANNULE = { annule: true }, rythme = 1;   // rythme : le temps accéléré, pour les essais (outils/jouer.js)

/* ───── la mémoire ───── */
var memo = { 4: {}, 7: {}, 9: {}, muet: false };
var lu = null; try { lu = JSON.parse(localStorage.getItem('route-progres') || 'null'); } catch (e) { /* pas de mémoire, ou mémoire abîmée : on joue quand même */ }
// on ne garde d'une sauvegarde que ce qui a un sens : pour chaque mission connue, 1, 2 ou 3 étoiles
function relire(missions) {
  var bon = { 4: {}, 7: {}, 9: {}, muet: !!(lu && typeof lu === 'object' && lu.muet === true) };
  ['4', '7', '9'].forEach(function (a) {
    var o = lu && typeof lu === 'object' ? lu[a] : null; if (!o || typeof o !== 'object' || Array.isArray(o)) return;
    missions[a].forEach(function (m) { var v = Object.prototype.hasOwnProperty.call(o, m.id) ? o[m.id] : 0; if (typeof v === 'number' && v >= 1) bon[a][m.id] = Math.min(3, Math.floor(v)); });
  });
  memo = bon;
  if (lu !== null && JSON.stringify(lu) !== JSON.stringify(bon)) garder();      // une sauvegarde abîmée est réparée tout de suite
}
function garder() { try { localStorage.setItem('route-progres', JSON.stringify(memo)); } catch (e) { /* rien */ } }

/* ───── le niveau suit l'enfant (joueurs.js) ; NIVEAUX : le cran où chaque mission devient facile ───── */
var JR = window.Joueurs, NIVEAUX = { 4: [3, 3.4, 3.8, 4.2, 4.5, 4.8, 5.2, 5.6], 7: [6, 6.3, 6.6, 6.9, 7.1, 7.4, 7.7, 8, 8.3, 8.6], 9: [8.8, 9, 9.3, 9.6, 10, 10.5, 11, 11.6, 12.3] }, avances = {};
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
function cran() { return joueur() ? JR.difficulte() : 0; }
function nbFaits(a) { return Object.keys(memo[a]).length; }
function finie(a) { return nbFaits(a) >= MISSIONS[a].length; }
function serieDe(porte) { return porte === '7' && joueur() && (cran() >= 8.8 || finie('7') || cran() >= 8.2 && nbFaits('9') > 0) ? '9' : porte; }
function dAvance(a) {
  if (!joueur()) return 0;
  var porte = a === '4' ? '4' : '7';
  if (document.documentElement.getAttribute('data-palier') === porte) avances[porte] = JR.avance(porte === '4' ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
  return Math.max(0, Math.min(MISSIONS[a].length - 1, (avances[porte] || 0) - (a === '9' ? MISSIONS[7].length : 0)));
}

/* ───── le son ───── */
var ctx = null, voix = null, bruit = null;
function audio() {
  if (memo.muet) return null;
  if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
  if (ctx && ctx.state === 'suspended') ctx.resume();
  return ctx;
}
function ton(f, quand, duree, type, vol, vers) {
  var c = audio(); if (!c) return;
  var t = c.currentTime + (quand || 0), o = c.createOscillator(), g = c.createGain();
  o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
  g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol || .2, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + duree);
  o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + duree + .05);
}
function souffle(quand, duree, vol, f, q) {
  var c = audio(); if (!c) return;
  if (!bruit) { bruit = c.createBuffer(1, c.sampleRate, c.sampleRate); var d = bruit.getChannelData(0); for (var i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; }
  var t = c.currentTime + (quand || 0), s = c.createBufferSource(), fi = c.createBiquadFilter(), g = c.createGain();
  s.buffer = bruit; s.loop = true; fi.type = 'bandpass'; fi.frequency.value = f || 900; fi.Q.value = q || .8;
  g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + .03); g.gain.exponentialRampToValueAtTime(.0001, t + duree);
  s.connect(fi); fi.connect(g); g.connect(c.destination); s.start(t); s.stop(t + duree + .05);
}
function moteur(quand, duree, f0, f1, vol, coupe) {
  var c = audio(); if (!c) return;
  var t = c.currentTime + quand, o = c.createOscillator(), o2 = c.createOscillator(), fi = c.createBiquadFilter(), g = c.createGain();
  o.type = 'sawtooth'; o2.type = 'square'; o.frequency.setValueAtTime(f0, t); o.frequency.linearRampToValueAtTime(f1, t + duree * .7); o.frequency.linearRampToValueAtTime(f1 * .8, t + duree);
  o2.frequency.setValueAtTime(f0 / 2, t); o2.frequency.linearRampToValueAtTime(f1 / 2, t + duree * .7);
  fi.type = 'lowpass'; fi.frequency.value = coupe || 500;
  g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + .08); g.gain.setValueAtTime(vol, t + duree * .75); g.gain.exponentialRampToValueAtTime(.0001, t + duree);
  o.connect(fi); o2.connect(fi); fi.connect(g); g.connect(c.destination); o.start(t); o2.start(t); o.stop(t + duree + .05); o2.stop(t + duree + .05);
}
var sons = {
  clic: function () { ton(520, 0, .08, 'triangle', .12); },
  pose: function () { ton(392, 0, .1, 'triangle', .16); ton(587, .08, .16, 'triangle', .16); },
  oui: function () { [523, 659, 784, 1047].forEach(function (f, i) { ton(f, i * .085, .3, 'triangle', .18); }); },
  doux: function () { ton(330, 0, .16, 'sine', .14); ton(262, .14, .26, 'sine', .14); },
  stop: function () { ton(880, 0, .12, 'triangle', .18); ton(880, .16, .12, 'triangle', .18); ton(660, .32, .3, 'triangle', .16); },
  regard: function (k) { ton([440, 554, 659][k] || 440, 0, .2, 'triangle', .16); },
  pas: function () { souffle(0, .05, .05, 300, 2); },
  fanfare: function () { [[392, 0], [523, .14], [659, .28], [784, .42], [659, .62], [784, .76], [1047, .92]].forEach(function (n) { ton(n[0], n[1], n[0] > 1000 ? .7 : .22, 'triangle', .2); ton(n[0] / 2, n[1], .2, 'sine', .1); }); },
  clicCeinture: function () { souffle(0, .04, .3, 2400, 3); ton(1400, .01, .05, 'square', .08); ton(180, .03, .1, 'sine', .2); },
  tonalite: function (k) { ton([697, 770, 852, 941][k % 4], 0, .12, 'sine', .1); ton([1209, 1336, 1477][k % 3], 0, .12, 'sine', .1); },
  sonnerie: function () { for (var k = 0; k < 2; k++) { ton(440, k * .9, .5, 'sine', .12); ton(480, k * .9, .5, 'sine', .1); } },
  // les bruits des véhicules
  voiture: function () { moteur(0, 1.1, 70, 130, .2, 520); souffle(0, 1.1, .05, 500); [1.25, 1.6].forEach(function (q) { ton(415, q, .22, 'square', .07); ton(523, q, .22, 'square', .07); }); },
  bus: function () { moteur(0, 1.3, 46, 72, .3, 300); souffle(0, 1.3, .06, 220); souffle(1.45, .7, .22, 3600, .6); souffle(1.5, .5, .1, 6000, .8); },
  velo: function () { for (var r = 0; r < 2; r++) for (var k = 0; k < 7; k++) { ton(2350, r * .55 + k * .045, .09, 'sine', .11); ton(3150, r * .55 + k * .045, .07, 'sine', .06); } },
  pompiers: function () { for (var k = 0; k < 6; k++) { ton(k % 2 ? 488 : 435, k * .55, .53, 'sawtooth', .07); ton(k % 2 ? 488 : 435, k * .55, .53, 'square', .04); } },
  moto: function () { moteur(0, .5, 90, 240, .22, 1400); moteur(.5, .5, 120, 300, .22, 1600); moteur(1, .9, 150, 380, .22, 1800); },
  benne: function () { moteur(0, 2, 50, 56, .16, 260); for (var k = 0; k < 5; k++) ton(1040, .1 + k * .4, .2, 'square', .07); }
};
function choisirVoix() {
  if (!window.speechSynthesis) return;
  var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
  voix = v.filter(function (x) { return x.localService && /fr[-_]FR/i.test(x.lang); })[0] || v.filter(function (x) { return x.localService; })[0] || v[0] || null;
}
function parler(txt) {
  if (memo.muet || !window.speechSynthesis || !txt) return;
  try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(String(txt).replace(/<[^>]+>/g, ' ').replace(/\s+/g, ' '));
    u.lang = 'fr-FR'; u.rate = .92; u.pitch = 1.06; if (voix) u.voice = voix; speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : les images suffisent */ }
}
function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }

/* ───── la boucle : le temps du quartier et les petites animations des missions ───── */
// juste après l'apparition d'une question, d'une aide ou du bravo, on ignore les touchers un court instant :
// le second toucher d'un double toucher ne répond pas à la question suivante ni ne referme l'aide sans qu'on l'ait vue
var pret = 0;
function armer() { pret = performance.now() + 380 / rythme; }
function tropTot() { return performance.now() < pret; }
var suivis = [], t0 = 0, lent = 0, images = 0, suite = 0, dpr = 1, tourne = false, tour = 0;
function avancer(dt) {
  Monde.pas(dt);
  for (var i = suivis.length - 1; i >= 0; i--) { var s = suivis[i]; if (Monde.etat.fige && !s.toujours) continue; if (s.f(dt) === true) { suivis.splice(i, 1); if (s.fin) s.fin(); } }
}
function boucle(t) {
  if (document.hidden) { tourne = false; return; }          // onglet caché : la boucle s'arrête, elle repart au retour
  var dt = Math.min(.05, (t - t0) / 1000) || 0; t0 = t;
  for (var k = 0; k < rythme; k++) avancer(dt);
  // quand le quartier n'est qu'un décor (accueil, liste, bravo, scène de papier par-dessus), une image sur deux suffit
  var decor = (corps.dataset.ecran !== 'jeu' || !$('scene').hidden) && !Monde.enMouvement();
  if (!decor || (++tour & 1)) Monde.dessiner();
  placerCibles();
  images++; if (dt > .024) lent++;
  // deux fenêtres lentes de suite (un chargement ne compte pas) : on dessine moins fin pour rester fluide
  if (images >= 90) { suite = lent > 45 ? suite + 1 : 0; if (suite >= 2 && dpr > 1) { suite = 0; dpr = Math.max(1, dpr - .5); Monde.taille(window.innerWidth, window.innerHeight, dpr); } images = 0; lent = 0; }
  requestAnimationFrame(boucle);
}
function repartir() { if (tourne || document.hidden) return; tourne = true; t0 = performance.now(); requestAnimationFrame(boucle); }
function mesurer() {
  dpr = Math.min(2, window.devicePixelRatio || 1);
  Monde.taille(window.innerWidth, window.innerHeight, dpr);
  corps.classList.toggle('petit', window.innerHeight < 560 || window.innerWidth < 560);
  corps.classList.toggle('haut', window.innerHeight > window.innerWidth);
  if (cadreCourant) cadrer(cadreCourant, 0);
}
var cadreCourant = null;
function marges() {
  var petit = corps.classList.contains('petit'), haut = corps.classList.contains('haut');
  return { haut: (petit ? 52 : 68) + (haut ? (petit ? 50 : 64) : 0), bas: petit ? 78 : age === '4' ? 150 : 118 };
}
function cadrer(r, duree) { cadreCourant = r; var m = marges(); m.zmax = r.zmax || 2.8; Monde.cadrer(r, m, duree); }

/* ───── les cibles posées dans le quartier ───── */
var cibles = [];
function placerCibles() {
  for (var i = 0; i < cibles.length; i++) { var c = cibles[i], p = Monde.versEcran(c.x, c.y), d = Math.max(c.min || 64, (c.r || 30) * 2 * Monde.cam.z);
    if (c.voisin) d = Math.max(44, Math.min(d, c.voisin * Monde.cam.z - 3));       // deux cibles voisines ne se recouvrent jamais
    var tr = 'translate(' + (p.x - d / 2).toFixed(1) + 'px,' + (p.y - d / 2).toFixed(1) + 'px)'; if (c.tr !== tr) { c.tr = tr; c.el.style.transform = tr; }
    if (c.d !== d) { c.d = d; c.el.style.width = c.el.style.height = d.toFixed(0) + 'px'; } }
}
function viderCibles() { cibles.length = 0; $('cibles').textContent = ''; }

/* ───── les écrans ───── */
function ecran(nom) {
  corps.dataset.ecran = nom;
  $('accueil').hidden = nom !== 'accueil'; $('carte').hidden = nom !== 'carte'; $('bravo').hidden = nom !== 'bravo';
  $('maison').hidden = nom === 'accueil' || nom === 'carte'; $('num').hidden = nom !== 'jeu';
  $('redire').hidden = nom !== 'jeu' && !(nom === 'carte' && age === '4') || !window.speechSynthesis;
  if (nom !== 'jeu') { $('consigne').hidden = true; $('hud').hidden = true; }
}
function nettoyer() {
  gen++; var l = annuls; annuls = []; l.forEach(function (f) { f(); });
  suivis.length = 0; viderCibles(); taire();
  $('actions').textContent = ''; $('scene').hidden = true; $('scene').textContent = ''; $('scene').className = ''; $('hud').hidden = true; $('hud').textContent = ''; $('voile').hidden = true; $('regG').hidden = $('regD').hidden = true;
  $('fete').textContent = '';
  Monde.acteurs.length = 0; Monde.calques.length = 0; Monde.dessus.length = 0; Monde.corps.length = 0; Monde.lueurs.length = 0;
  Monde.etat.fige = false; Monde.etat.nuitCible = 0; Monde.densite(1);
  Monde.carrefours.forEach(function (c) { c.reserve = false; });
  Monde.zebras.forEach(function (z) { z.joueur = false; z.att = 0; });
  Monde.pietons.forEach(function (p) { if (p.etat === 'attend' && p.lien.z && !p.lien.z.feu) p.lien.z.att++; });
  for (var i = Monde.vehs.length - 1; i >= 0; i--) { Monde.vehs[i].halte = false; if (Monde.vehs[i].script) Monde.retirer(Monde.vehs[i]); }
}
function versAccueil(d) { nettoyer(); ecran('accueil'); cadrer({ x: 560, y: 520, w: 1000, h: 640 }, d == null ? 1.2 : d); }
var ditCarte = '';
function versCarte() {
  nettoyer(); ecran('carte'); cadrer({ x: 380, y: 300, w: 1500, h: 900 }, 1);
  var loin = dAvance(age); corps.dataset.age = corps.dataset.serie = age;
  $('plusFacile').hidden = age === '4'; $('plusDifficile').hidden = age === '9' || age === '7' && !(finie('7') || nbFaits('9') > 0 || cran() >= 8.8);
  $('carteTitre').textContent = age === '4' ? 'Les missions de Noa' : 'Les missions du quartier';
  var ol = $('missions'), fait = memo[age], reste = MISSIONS[age].map(function (m, i) { return i; }).filter(function (i) { return !fait[MISSIONS[age][i].id]; }), ici = reste.filter(function (i) { return i >= loin; })[0]; if (ici === undefined) ici = reste[0]; ol.textContent = '';
  MISSIONS[age].forEach(function (m, i) {
    var li = document.createElement('li'), b = document.createElement('button'), n = fait[m.id] || 0;
    b.type = 'button'; b.className = 'mission' + (n ? ' faite' : '') + (i === ici ? ' ici' : ''); b.dataset.i = i;
    b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + m.titre + (n ? ', réussie' : ''));
    b.innerHTML = '<span class="no">' + (i + 1) + '</span>' + m.img + '<b>' + m.titre + '</b><span class="et">' + [0, 1, 2].map(function (k) { return '<i class="' + (k < n ? 'on' : '') + '">' + I.etoile + '</i>'; }).join('') + '</span>';
    b.addEventListener('click', function () { sons.clic(); lancer(i); });
    li.appendChild(b); ol.appendChild(li); 
  });
  if (age === '4') parler(ditCarte = !reste.length ? 'Bravo ! Tu as réussi toutes les missions. Tu peux rejouer celle que tu veux.' : 'Touche la mission qui bouge.');
}

/* ───── la boîte à outils d'une mission ───── */
var annuls = [];
function promesse(f) { var g = gen; return new Promise(function (res, rej) { annuls.push(function () { rej(ANNULE); }); f(function (v) { if (g === gen) res(v); }); }); }
function bouton(o, grand) {
  var b = document.createElement('button'); b.type = 'button'; b.className = 'act' + (o.classe ? ' ' + o.classe : '') + (o.img && !o.texte ? ' seul' : '');
  b.innerHTML = (o.img ? '<span class="pic">' + o.img + '</span>' : '') + (o.texte ? '<span class="mot">' + o.texte + '</span>' : '');
  if (o.label || o.texte) b.setAttribute('aria-label', o.label || o.texte); if (o.id) b.dataset.id = o.id; return b;
}
function contexte(m, i) {
  var M = {
    age: age, quatre: age === '4', fautes: 0, mission: m,
    suivre: function (f, toujours) { return promesse(function (res) { suivis.push({ f: f, fin: res, toujours: toujours }); }); },
    attendre: function (s) { var t = 0; return M.suivre(function (dt) { t += dt; return t >= s; }, true); },
    jusqua: function (cond) { return M.suivre(function () { return !!cond(); }); },
    // la consigne : écrite, et lue à voix haute à 4 ans
    dire: function (txt, opts) {
      opts = opts || {}; M.consigne = txt;
      $('consigne').hidden = false; $('texte').innerHTML = txt; $('bulle').innerHTML = Dessins.agente(); corps.style.setProperty('--cons', $('consigne').offsetHeight + 'px');
      if (!CALME.matches) { $('consigne').classList.remove('neuf'); void $('consigne').offsetWidth; $('consigne').classList.add('neuf'); }
      if (M.quatre || opts.voix) parler(txt);
    },
    cadre: function (r, duree) { cadrer(r, duree == null ? 1 : duree); return M.jusquaCamera(); },
    jusquaCamera: function () { return M.suivre(function () { return !Monde.enMouvement(); }, true); },
    // des cibles à toucher dans le quartier ; on recommence tant que ce n'est pas la bonne
    cibles: function (liste) {
      return promesse(function (res) {
        viderCibles(); var retour = null;
        liste.forEach(function (c, k) {
          var b = document.createElement('button'); b.type = 'button'; b.className = 'cible' + (c.classe ? ' ' + c.classe : ''); b.setAttribute('aria-label', c.nom || 'Endroit ' + (k + 1)); b.innerHTML = '<i></i>' + (c.lettre ? '<b>' + c.lettre + '</b>' : '');
          b.addEventListener('click', function () {
            if (b.disabled || tropTot()) return;
            if (c.ok) { sons.pose(); viderCibles(); if (retour) cadrer(retour, .7); res(c); return; }
            b.disabled = true; b.classList.add('non'); M.erreur(c.non).then(function () { b.disabled = false; }, function () {});
          });
          $('cibles').appendChild(b); cibles.push({ x: c.x, y: c.y, r: c.r, min: M.quatre ? 84 : 60, el: b });
        });
        // des cibles trop proches pour l'écran (téléphone) : on s'approche jusqu'à ce qu'elles soient bien séparées
        var besoin = 0, x0 = 1e9, y0 = 1e9, x1 = -1e9, y1 = -1e9, avant = cadreCourant;
        cibles.forEach(function (a) {
          x0 = Math.min(x0, a.x); x1 = Math.max(x1, a.x); y0 = Math.min(y0, a.y); y1 = Math.max(y1, a.y);
          cibles.forEach(function (b) { if (a === b) return; var e = Math.hypot(a.x - b.x, a.y - b.y); a.voisin = Math.min(a.voisin || 1e9, e); besoin = Math.max(besoin, (M.quatre ? 70 : 50) / e); });
        });
        if (besoin > Monde.cam.z + .01 && avant) { cadrer({ x: x0 - 10, y: y0 - 10, w: x1 - x0 + 20, h: y1 - y0 + 20, zmax: Math.min(besoin, 3.4) }, .7); retour = avant; }
        placerCibles(); armer();
      });
    },
    // des boutons de réponse ; on recommence tant que ce n'est pas la bonne
    choix: function (liste, opts) {
      opts = opts || {};
      return promesse(function (res) {
        var a = $('actions'); a.textContent = ''; a.className = opts.classe || '';
        liste.forEach(function (c) {
          var b = bouton(c); a.appendChild(b);
          b.addEventListener('click', function () {
            if (a.dataset.gele || tropTot()) return;
            if (c.ok || opts.libre) { sons.pose(); a.textContent = ''; a.className = ''; res(c); return; }
            a.dataset.gele = '1'; b.classList.add('non'); M.erreur(c.non).then(function () { delete a.dataset.gele; b.classList.remove('non'); if (opts.apres) opts.apres(); }, function () {});
          });
        });
        var sc = $('scene'); if (!sc.hidden) sc.style.setProperty('--act', (a.offsetHeight + 12) + 'px');
        armer();
      });
    },
    bouton: function (o) { return M.choix([o], { libre: true }); },
    retirerBoutons: function () { $('actions').textContent = ''; },
    // l'agente arrête le temps et explique le danger : jamais d'accident à l'écran
    erreur: function (txt) {
      M.fautes++; var avant = Monde.etat.fige; Monde.etat.fige = true; sons.stop();
      return dialogue('stop', M.quatre ? 'Stop !' : 'Stop ! Le temps s’arrête.', txt, M.quatre ? I.encore : '', M.quatre ? '' : 'Je réessaie').then(function () { Monde.etat.fige = avant; armer(); if (M.consigne && M.quatre) parler(M.consigne); });
    },
    info: function (txt, titre) { sons.pose(); return dialogue('', titre || 'Bien vu !', txt, M.quatre ? I.suite : '', M.quatre ? '' : 'Continuer'); },
    hud: function (html, classe) { var h = $('hud'); h.hidden = !html; h.innerHTML = html || ''; h.className = classe || ''; return h; },
    scene: function (html, classe) { var s = $('scene'); s.hidden = false; s.className = classe || ''; s.style.removeProperty('--act'); s.innerHTML = html; armer(); return s; },
    finScene: function () { $('scene').hidden = true; $('scene').textContent = ''; },
    // attendre un clic sur un élément [data-k] de la scène
    clicScene: function (filtre) {
      return promesse(function (res) {
        var s = $('scene'), f = function (e) { var el = e.target.closest('[data-k]'); if (!el || !s.contains(el) || el.disabled || el.classList.contains('pris') || el.classList.contains('attente') || tropTot()) return; if (filtre && !filtre(el)) return; s.removeEventListener('click', f); res(el); };
        s.addEventListener('click', f); annuls.push(function () { s.removeEventListener('click', f); });
      });
    },
    // marcher : l'acteur suit des points
    marche: function (a, points, vit) {
      var k = 0; vit = vit || 36; a.bouge = true;
      return M.suivre(function (dt) {
        var p = points[k], dx = p[0] - a.x, dy = p[1] - a.y, d = Math.hypot(dx, dy), pas = vit * dt;
        a.ph = (a.ph || 0) + dt * 10;
        if (d <= pas) { a.x = p[0]; a.y = p[1]; k++; if (k >= points.length) { a.bouge = false; return true; } }
        else { a.x += dx / d * pas; a.y += dy / d * pas; a.dx = dx / d; a.dy = dy / d; }
      });
    },
    // le geste : regarder à gauche, à droite, puis encore à gauche
    regarder: function (noa, route) {
      var ordre = ['G', 'D', 'G'], k = 0, cone = null;
      var h = M.hud('<span class="pas-regard">' + ordre.map(function (d) { return '<i>' + (d === 'G' ? I.fleG : I.fleD) + '</i>'; }).join('') + '</span>', 'regards');
      $('regG').hidden = $('regD').hidden = false; $('regG').innerHTML = I.yeux + I.fleG; $('regD').innerHTML = I.yeux + I.fleD;
      $('regG').classList.add('appel'); $('regD').classList.remove('appel');
      var calque = function (g) {
        if (!cone) return; var s = cone.d === 'G' ? -1 : 1, x = noa.x, y = noa.y - 20 * noa.ech, ry = route;
        var gr = g.createLinearGradient(x, 0, x + s * 300, 0); gr.addColorStop(0, 'rgba(255,226,110,.75)'); gr.addColorStop(1, 'rgba(255,226,110,0)');
        g.fillStyle = gr; g.beginPath(); g.moveTo(x, y); g.lineTo(x + s * 300, ry - 46); g.lineTo(x + s * 300, ry + 46); g.fill();
        cone.vus.forEach(function (v) { g.strokeStyle = '#ffd23f'; g.lineWidth = 4; g.beginPath(); g.ellipse(v.x, v.y, v.L * .72, 22, 0, 0, Math.PI * 2); g.stroke(); });
      };
      Monde.dessus.push(calque);
      return promesse(function (res) {
        var x0 = null, fini = false;
        function vers(d) {
          if (fini || tropTot()) return;
          if (d !== ordre[k]) { sons.doux(); M.fautes++; armer(); var mot = ordre[k] === 'G' ? (k ? 'encore à gauche' : 'd’abord à gauche') : 'maintenant à droite'; var t = 'Regarde ' + mot + ' !' + (k === 0 ? ' Les voitures les plus proches arrivent de la gauche.' : ''); $('texte').innerHTML = t; if (M.quatre) parler(t); secoue($('consigne')); return; }
          var vus = Monde.vehs.filter(function (v) { var c = Math.cos(v.a); return Math.abs(v.y - route) < 40 && (d === 'G' ? c > .7 && v.x < noa.x && noa.x - v.x < 330 : c < -.7 && v.x > noa.x && v.x - noa.x < 330); });
          cone = { d: d, vus: vus }; noa.tete = d === 'G' ? -1 : 1; noa.dx = 0; noa.dy = 1; sons.regard(k);
          h.querySelectorAll('i')[k].classList.add('fait'); k++;
          var cote = d === 'G' ? 'À gauche' : 'À droite', quoi = vus.length ? (vus.length > 1 ? 'des véhicules arrivent' : (vus[0].genre === 'velo' ? 'un vélo arrive' : vus[0].genre === 'bus' ? 'un bus arrive' : 'une voiture arrive')) : 'rien n’arrive';
          $('texte').innerHTML = cote + ' : ' + quoi + '.'; if (M.quatre) parler(cote + ', ' + quoi + '.');
          $('regG').classList.toggle('appel', ordre[k] === 'G'); $('regD').classList.toggle('appel', ordre[k] === 'D');
          if (k >= 3) { fini = true; setTimeout(function () { if (gen !== g0) return; cone = null; noa.tete = 0; noa.dy = -1; $('regG').hidden = $('regD').hidden = true; M.hud(''); var q = Monde.dessus.indexOf(calque); if (q >= 0) Monde.dessus.splice(q, 1); enlever(); res(); }, 900); }
        }
        var g0 = gen, cg = function () { vers('G'); }, cd = function () { vers('D'); }, v = $('vie');
        var bas = function (e) { x0 = e.clientX; }, haut = function (e) { if (x0 == null) return; var dx = e.clientX - x0; x0 = null; if (Math.abs(dx) > 36) vers(dx < 0 ? 'G' : 'D'); };
        var touche = function (e) { if (e.key === 'ArrowLeft') vers('G'); else if (e.key === 'ArrowRight') vers('D'); };
        function enlever() { $('regG').removeEventListener('click', cg); $('regD').removeEventListener('click', cd); v.removeEventListener('pointerdown', bas); v.removeEventListener('pointerup', haut); window.removeEventListener('keydown', touche); }
        armer(); $('regG').addEventListener('click', cg); $('regD').addEventListener('click', cd); v.addEventListener('pointerdown', bas); v.addEventListener('pointerup', haut); window.addEventListener('keydown', touche);
        annuls.push(enlever);
      });
    },
    sons: sons, parler: parler, I: I
  };
  return M;
}
function secoue(el) { if (CALME.matches) return; el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); }
function dialogue(humeur, titre, txt, pic, mot) {
  return promesse(function (res) {
    $('agentDessin').innerHTML = Dessins.agente(humeur); $('agentTitre').textContent = titre; $('agentTexte').innerHTML = txt || '';
    $('agent').className = humeur === 'stop' ? 'stop' : 'info';
    var b = $('agentOk'); b.querySelector('.pic').innerHTML = pic || ''; b.querySelector('.mot').textContent = mot || ''; b.setAttribute('aria-label', mot || 'Continuer');
    $('voile').hidden = false; if (age === '4') parler(txt + ' Puis touche le bouton vert.');
    armer();
    b.onclick = function () { if (tropTot()) return; $('voile').hidden = true; armer(); sons.clic(); res(); };
    setTimeout(function () { try { b.focus({ preventScroll: true }); } catch (e) { /* rien */ } }, 50);
  });
}

/* ───── lancer une mission, la réussir ───── */
function lancer(i) {
  nettoyer(); courante = i; var m = MISSIONS[age][i], M = contexte(m, i), g = gen;
  ecran('jeu'); $('num').textContent = (i + 1) + ' / ' + MISSIONS[age].length;
  audio();
  m.jouer(M).then(function () { if (g === gen) reussite(M); }, function (e) { if (e !== ANNULE) { console.error(e); throw e; } });
}
// les étoiles : aucune erreur = 3 ; quelques-unes = 2 puis 1 ; au-delà de la tolérance de la mission, elle est à refaire
// (taper au hasard ne suffit pas : chaque erreur ouvre une explication et coûte une étoile)
function etoilesPour(m, fautes) { var tol = m.tol || (age === '4' ? 3 : 2); return fautes === 0 ? 3 : fautes <= Math.ceil(tol / 2) ? 2 : fautes <= tol ? 1 : 0; }
function reussite(M) {
  var m = M.mission, n = etoilesPour(m, M.fautes), adr = '', deja = memo[age][m.id] || 0;
  viderCibles(); $('actions').textContent = ''; $('scene').hidden = true; $('hud').hidden = true; $('consigne').hidden = true; $('regG').hidden = $('regD').hidden = true;
  if (n && !deja) { try { if (joueur()) JR.resultat(n >= 2); } catch (e) { /* sans joueur */ } }      // avant garder() : la sauvegarde ferait compter la réussite deux fois
  if (n > deja) { memo[age][m.id] = n; garder(); }
  // un paquet de cartes par étape réussie, une seule fois (la raison le garantit) ; sans cartes/paquet.js, le jeu continue
  if (n) try { if (window.Paquet && typeof window.Paquet.donner === 'function') adr = window.Paquet.donner(age === '4' ? '4' : '7', 'route-' + age + '-' + m.id) || ''; } catch (e) { adr = ''; }
  ecran('bravo'); corps.dataset.ecran = 'bravo'; $('bravo').dataset.etoiles = n;
  $('etoiles').innerHTML = [0, 1, 2].map(function (k) { return '<i class="' + (k < n ? 'on' : '') + '">' + I.etoile + '</i>'; }).join('');
  var titre = n ? (m.bravo || 'Bravo !') : 'Presque !', conseil = n === 3 ? '' : n ? 'Sans aucune erreur, tu gagnes les trois étoiles.' : M.quatre ? 'On rejoue la mission pour gagner les étoiles.' : 'Il y a eu trop d’erreurs cette fois. Relis la règle, puis rejoue la mission pour gagner tes étoiles.';
  $('bravoTitre').textContent = titre; $('bravoTexte').innerHTML = (m.regle || '') + (conseil ? '<small>' + conseil + '</small>' : '');
  var p = $('paquet'); p.hidden = !adr; if (adr) { p.href = adr; p.innerHTML = I.paquet + '<span>Tu as gagné un paquet de cartes !<b>Ouvrir mon paquet</b></span>'; }
  var dernier = courante >= MISSIONS[age].length - 1, ferme = !n && !deja;       // mission jamais réussie : on ne passe pas à la suivante
  $('refaire').querySelector('.pic').innerHTML = I.encore; $('suivant').querySelector('.pic').innerHTML = I.suite; $('suivant').querySelector('.mot').textContent = dernier ? 'Les missions' : 'Suivant';
  $('suivant').hidden = ferme; $('refaire').classList.toggle('grand', ferme); $('refaire').querySelector('.mot').textContent = ferme ? 'Rejouer' : 'Refaire';
  $('suivant').setAttribute('aria-label', dernier ? 'Voir toutes les missions' : 'Mission suivante');
  armer();
  if (n) sons.fanfare(); else sons.doux();
  if (M.quatre) setTimeout(function () { if (corps.dataset.ecran === 'bravo') parler(titre + ' ' + (n ? '' : conseil + ' ') + (m.regle || '') + (ferme ? ' Touche le gros bouton pour rejouer.' : ' Touche la flèche pour continuer.')); }, 900);
  if (n) feter();
}
function feter() {
  if (CALME.matches) return; var f = $('fete'), cs = ['#e2533b', '#f5b93a', '#3d8fd1', '#2fae54', '#fff'];
  f.textContent = ''; for (var k = 0; k < 36; k++) { var i = document.createElement('i'); i.style.left = (Math.random() * 100) + '%'; i.style.background = cs[k % 5]; i.style.animationDelay = (Math.random() * .6) + 's'; i.style.animationDuration = (1.6 + Math.random() * 1.2) + 's'; if (k % 3 === 0) i.style.borderRadius = '50%'; f.appendChild(i); }
  setTimeout(function () { f.textContent = ''; }, 3400);
}

function demarrer(missions) {
  MISSIONS = missions; relire(missions);
  Monde.etat.calme = CALME.matches; if (CALME.addEventListener) CALME.addEventListener('change', function () { Monde.etat.calme = CALME.matches; });
  Monde.init($('fond'), $('vie'), $('nuit')); mesurer();
  window.addEventListener('resize', mesurer); window.addEventListener('orientationchange', function () { setTimeout(mesurer, 200); });
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { Monde.recuire(); });
  $('dessin4').innerHTML = I.main; $('dessin7').innerHTML = I.plan;
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { age = serieDe(b.dataset.age); audio(); sons.clic(); versCarte(); }); });
  $('plusFacile').addEventListener('click', function () { sons.clic(); age = age === '9' ? '7' : '4'; versCarte(); });
  $('plusDifficile').addEventListener('click', function () { sons.clic(); age = age === '4' ? '7' : '9'; versCarte(); });
  $('changer').addEventListener('click', function () { sons.clic(); versAccueil(); });
  $('maison').addEventListener('click', function () { sons.clic(); versCarte(); });
  $('refaire').addEventListener('click', function () { if (tropTot()) return; sons.clic(); lancer(courante); });
  $('suivant').addEventListener('click', function () { if (tropTot()) return; sons.clic(); if (courante >= MISSIONS[age].length - 1) versCarte(); else lancer(courante + 1); });
  $('redire').addEventListener('click', function () { var t = corps.dataset.ecran === 'carte' ? ditCarte : $('texte').textContent; if (t) { var m = memo.muet; memo.muet = false; parler(t); memo.muet = m; } });
  var son = $('son'); function majSon() { son.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); son.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  son.addEventListener('click', function () { memo.muet = !memo.muet; garder(); majSon(); if (memo.muet) taire(); else { audio(); sons.clic(); } }); majSon();
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', taire);
  // onglet caché ou tablette en veille : plus de voix, plus de son, plus de dessin ; tout repart au retour
  document.addEventListener('visibilitychange', function () {
    if (document.hidden) { taire(); try { if (ctx && ctx.state === 'running') ctx.suspend(); } catch (e) { /* rien */ } }
    else { try { if (ctx && !memo.muet && ctx.state === 'suspended') ctx.resume(); } catch (e) { /* rien */ } repartir(); }
  });
  window.addEventListener('pageshow', repartir);
  window.addEventListener('unhandledrejection', function (e) { if (e.reason === ANNULE) e.preventDefault(); });
  versAccueil(0);
  repartir();
}
return { demarrer: demarrer, sons: sons, lancer: lancer, memo: function () { return memo; }, choisirAge: function (a) { age = a; versCarte(); }, rythme: function (n) { rythme = Math.max(1, Math.round(n) || 1); } };
})();
