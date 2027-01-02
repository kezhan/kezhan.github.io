// L'école des lettres : le jeu. Les modèles sont dans lettres.js ; ici on trace, on juge avec douceur, on range dans le cahier.
(function () {
  'use strict';
  var L = window.Lettres, PAS = L.PAS;
  function $(id) { return document.getElementById(id); }
  var CLE = 'ecole-des-lettres', CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var FEUTRES = ['#e2463f', '#f08a24', '#2f9e6e', '#2b7fd9', '#8a4fd0', '#d9488f'], PLUME = '#27348b';

  // ---------- ce qu'on garde (dans ce navigateur seulement) ----------
  // une case par série de pages : 3 et 4 la maternelle, 7 le CP, 9 les énigmes ; e et e2 le cours anglais, gardé aussi quand il n'est pas chargé
  var SERIES = ['3', '4', '7', '9', 'e', 'e2'], etat = { son: true, prenom: '', cahier: {}, pages: {} }; SERIES.forEach(function (a) { etat.cahier[a] = {}; etat.pages[a] = {}; });
  try { var lu = JSON.parse(localStorage.getItem(CLE) || 'null'); if (lu && typeof lu === 'object' && lu.cahier) {      // un cahier abîmé ou d'une version plus ancienne est repris morceau par morceau
      ['cahier', 'pages'].forEach(function (k) { SERIES.forEach(function (a) { var v = lu[k] && lu[k][a]; if (v && typeof v === 'object' && !Array.isArray(v)) etat[k][a] = v; }); });
      etat.son = lu.son !== false; if (lu.livre === 'fr') etat.livre = 'fr';      // page en anglais, mais l'enfant a choisi les lettres en français
      etat.prenom = typeof lu.prenom === 'string' ? lu.prenom.slice(0, 12) : '';
      SERIES.forEach(function (a) { var c = etat.cahier[a]; Object.keys(c).forEach(function (k) { var o = c[k]; if (!o || !Array.isArray(o.t) || !o.t.every(Array.isArray)) delete c[k]; }); });   // une trace illisible est oubliée, les autres restent
    } } catch (e) { }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { } }
  function jour() { var d = new Date(); return d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2); }

  // ---------- sons ----------
  var ctx = null, sortie = null, frotte = null;
  function audio() {
    if (ctx && ctx.state === 'suspended') ctx.resume();
    if (ctx || !etat.son) return;
    var A = window.AudioContext || window.webkitAudioContext; if (!A) return;
    try {
      ctx = new A(); sortie = ctx.createGain(); sortie.gain.value = 0.5; sortie.connect(ctx.destination);
      var n = ctx.sampleRate, tampon = ctx.createBuffer(1, n, n), d = tampon.getChannelData(0), i; for (i = 0; i < n; i++) d[i] = Math.random() * 2 - 1;
      var src = ctx.createBufferSource(), f = ctx.createBiquadFilter(); src.buffer = tampon; src.loop = true; f.type = 'bandpass'; f.frequency.value = 2600; f.Q.value = 0.6;
      frotte = ctx.createGain(); frotte.gain.value = 0; src.connect(f); f.connect(frotte); frotte.connect(sortie); src.start();
    } catch (e) { ctx = null; }
  }
  function note(f, quand, duree, vol, type) {
    if (!ctx || !etat.son) return;
    var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    o.type = type || 'sine'; o.frequency.value = f; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol || 0.25, t + 0.02); g.gain.exponentialRampToValueAtTime(0.001, t + duree);
    o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05);
  }
  function crayon(v) { if (frotte && ctx) frotte.gain.setTargetAtTime(etat.son ? Math.min(0.16, v) : 0, ctx.currentTime, 0.04); }
  var SON = {
    trait: function (i) { note([523, 587, 659, 784, 880, 988][i % 6], 0, 0.35, 0.22, 'triangle'); },
    suite: function () { note(660, 0, 0.18, 0.12, 'triangle'); },
    oups: function () { note(300, 0, 0.25, 0.14, 'sine'); note(250, 0.12, 0.3, 0.12, 'sine'); },
    bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.1, 0.5, 0.22, 'triangle'); }); },
    tampon: function () { note(90, 0, 0.3, 0.6, 'sine'); note(60, 0.02, 0.35, 0.5, 'triangle'); },
    fete: function () { [523, 659, 784, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, 0.5 + i * 0.13, 0.6, 0.2, 'triangle'); }); },
    clic: function () { note(700, 0, 0.1, 0.1, 'triangle'); }
  };
  // Ce que le cours anglais dit ou montre est déjà en anglais : c'est noté ici, l'élément reçoit lang="en" (joueurs/langues.js n'y touche pas) et une voix anglaise le lit.
  var anglais = {};
  function enAnglais(t) { anglais[t] = 1; return t; }
  function selon(fr, en) { return ANG && marche ? enAnglais(en) : fr; }
  function lg(t) { return anglais[t] ? ' lang="en"' : ''; }
  function met(el, t, vu) { if (anglais[t]) el.setAttribute('lang', 'en'); else el.removeAttribute('lang'); el.textContent = vu === undefined ? t : vu; }
  function dis(txt) {
    if (!etat.son || !txt || !window.speechSynthesis) return;
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(txt); u.lang = anglais[txt] ? 'en-GB' : 'fr-FR'; u.rate = 0.9; speechSynthesis.speak(u); } catch (e) { }
  }
  function tais() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { } }
  window.addEventListener('pagehide', tais);
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { tais(); crayon(0); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  function majSon() { $('son').setAttribute('aria-pressed', etat.son ? 'false' : 'true'); $('son').setAttribute('aria-label', etat.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { etat.son = !etat.son; garde(); majSon(); if (etat.son) { audio(); SON.clic(); } else { crayon(0); if (window.speechSynthesis) speechSynthesis.cancel(); } });
  majSon();

  // ---------- petits dessins ----------
  function ligne(t, dec) { return t.map(function (p) { return p.x.toFixed(1) + ' ' + p.y.toFixed(1); }).join('L'); }
  function mini(f, traces, couleur, cls, haut, bas) {      // une vignette : le modèle en pâle, ou ce que l'enfant a écrit
    var m = 22, s = '<svg class="mini ' + (cls || '') + '" viewBox="' + (-m) + ' ' + ((haut === undefined ? f.haut : haut) - m) + ' ' + (f.l + 2 * m) + ' ' + ((bas === undefined ? f.bas : bas) - (haut === undefined ? f.haut : haut) + 2 * m) + '" aria-hidden="true">';
    if (traces) {
      traces.forEach(function (t, i) {
        var d = 'M'; for (var k = 0; k < t.length; k += 2) d += (k ? 'L' : '') + t[k] + ' ' + t[k + 1];
        if (t.length <= 2) d += 'l0.1 0';
        s += '<path class="e" pathLength="1" style="animation-delay:' + (i * 0.25) + 's" stroke="' + couleur + '" stroke-width="' + (f.genre === 'cur' ? 10 : 15) + '" d="' + d + '"/>';
      });
    } else f.traits.forEach(function (t) { s += t.length < 2 ? '<circle class="m" cx="' + t[0].x + '" cy="' + t[0].y + '" r="9"/>' : '<path class="m" d="M' + ligne(t) + '"/>'; });
    return s + '</svg>';
  }
  var COCCI = '<g class="saute"><ellipse cx="-1" cy="3" rx="16" ry="13" fill="rgba(60,30,5,.18)"/><path d="M19 -4l6 -5M19 4l6 5" stroke="#2a1a1a" stroke-width="2" stroke-linecap="round" fill="none"/>' +
    '<circle cx="15" cy="0" r="8" fill="#2a1a1a"/><ellipse cx="0" cy="0" rx="16" ry="13.500" fill="#e2362f" stroke="#8a1a14" stroke-width="1.5"/><path d="M-16 0H14" stroke="#8a1a14" stroke-width="1.6"/>' +
    '<circle cx="-6" cy="-6.500" r="3.200" fill="#2a1a1a"/><circle cx="-6" cy="6.500" r="3.200" fill="#2a1a1a"/><circle cx="4" cy="-7" r="2.600" fill="#2a1a1a"/><circle cx="4" cy="7" r="2.600" fill="#2a1a1a"/>' +
    '<circle cx="18" cy="-3.500" r="2" fill="#fff"/><circle cx="18" cy="3.500" r="2" fill="#fff"/></g>';

  // ---------- le bon départ : selon le niveau du joueur (../joueurs/joueurs.js) ; sans joueur, les deux séries de toujours ----------
  var JR = window.Joueurs;
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and inks follow the age
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  // Six étapes, une par année d'école (annees.js, et english.js quand on apprend les lettres de l'anglais). Avec un joueur, son niveau (Joueurs.difficulte(), qui se lit
  // comme un âge) dit par laquelle commencer ; sans joueur, les deux portes ouvrent la maternelle et le CP. Toutes les étapes restent ouvertes.
  var ANG = !!L.EN && etat.livre !== 'fr', COURS = ANG ? L.EN : L, MARCHES = COURS.MARCHES, marche = 0, voulue = -1;
  function petit() { return !marche; }
  function grand() { return marche > 2; }      // les grands se débrouillent : ni démonstration d'avance, ni flèches avant une erreur
  function parle() { var j = joueur(); return petit() || !!j && +j.age < 6; }      // un petit qui a un haut niveau ne sait pas forcément lire : tout lui est dit
  function faite(p) { return !!etat.pages[p.s][p.id]; }
  function finie(m) { return MARCHES[m].every(function (p) { return p.prenom || p.s === '3' || faite(p); }); }      // le prénom se tape avec un grand ; les toutes premières pages sont pour les plus petits
  function marche0(porte) {
    var c = cran(), m; if (porte === 4 && (!c && !finie(0) || c > 0 && (c < 5 || c < 6 && !finie(0)))) return 0;
    m = c >= 10.5 ? 5 : c >= 9 ? 4 : c >= 8 ? 3 : c >= 7 ? 2 : 1; while (m < 5 && finie(m)) m++; return m;
  }
  function debutDe() { return joueur() && marche < 2 && JR.avance ? JR.avance(COURS.DES[marche]) : 0; }      // combien de pages de cette étape sont déjà faciles pour ce joueur
  if (ANG) L.EN.NOMS.forEach(function (t) { if (t) enAnglais(t); });
  if (ANG) ['e', 'e2'].forEach(function (s) { L.PAGES[s].forEach(function (p) { enAnglais(p.titre); enAnglais(p.sous); p.fiches.forEach(function (f) { var q = f.q; enAnglais(f.nom); if (q) { [q.texte, q.dit, q.oui].concat(q.choix).forEach(enAnglais); Object.keys(q.non).forEach(function (k) { enAnglais(q.non[k]); }); } }); }); });
  function rendCompte(juste) { try { if (JR && JR.resultat && joueur()) JR.resultat(juste); } catch (e) { } }

  // ---------- écrans ----------
  var age = null, page = null, rang = 0, F = null, libre = false, ecrits = [];
  function ecran(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'pages', 'ecrire', 'fin', 'cahier', 'prenom'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('maison').hidden = nom === 'accueil'; tais(); $('reecouter').hidden = nom !== 'pages' || !parle() || !window.speechSynthesis;
    document.body.classList.remove('bravo', 'enigme'); stopDemo(); crayon(0); clearTimeout(minuterie);
    if (nom !== 'ecrire') window.scrollTo(0, 0);
  }
  $('maison').addEventListener('click', function () {
    var e = document.body.dataset.ecran; SON.clic();
    if (e === 'pages') { accueil(); dis('Suis Mimi la coccinelle : elle connaît le chemin de chaque lettre.'); } else if (e === 'ecrire' && libre) cahier(); else lesPages();
  });
  function craie(t, sous) { $('craie').innerHTML = (anglais[t] ? '<span lang="en">' + t + '</span>' : t) + (sous ? '<small' + lg(sous) + '>' + sous + '</small>' : ''); }

  function accueil() { ecran('accueil'); craie('L’école des lettres'); }
  (function titre() {
    var mots = (window.Langues && Langues.active ? Langues.t('des lettres') : 'des lettres').split(' '), s = '';      // le titre s'écrit en attaché dans la langue choisie : un ou deux mots
    var a = L.recentre(L.mot(mots[0])), b = mots[1] ? L.mot(mots[1]) : [], wa = L.boite(a).x1 + 70;
    b = b.map(function (t) { return t.map(function (p) { return { x: p.x + wa, y: p.y }; }); });
    var tous = a.concat(b), bo = L.boite(tous);
    tous.forEach(function (t) { s += t.length < 2 ? '<circle cx="' + t[0].x + '" cy="' + t[0].y + '" r="8"/>' : '<path pathLength="1" class="' + (t.length < 30 ? 'ap' : '') + '" d="M' + ligne(t) + '"/>'; });
    $('titre').setAttribute('viewBox', '-10 -15 ' + (bo.x1 + 20) + ' 340'); $('titre').innerHTML = s;
    $('titre').style.width = ((bo.x1 + 20) / 340 * 1.5) + 'em';
  })();
  [].forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { audio(); SON.clic(); var k = +b.dataset.age; marche = voulue >= 0 && (voulue ? 7 : 4) === k && !finie(voulue) ? voulue : marche0(k); lesPages(); }); });      // l'étape choisie tout à l'heure, sinon celle du joueur

  function fichesPrenom() { return etat.prenom.split('').filter(function (c) { return L.capitale(c); }).map(function (c) { return L.fiche('cap', c); }); }
  var CHOISIR = 'Choisis ta page : touche un dessin.';
  $('reecouter').addEventListener('click', function () { audio(); dis(aToi()); });
  var suivante = -1;
  function aToi() { var p = MARCHES[marche][suivante]; return p ? selon(CHOISIR + ' La page qui brille est pour toi : ' + p.titre, 'Choose your page: tap a picture. The glowing page is for you: ' + p.titre) : CHOISIR; }
  function nomMarche(m) { return m ? 'Étape ' + m : 'Première marche'; }
  function lesPages() {
    var dejaLa = document.body.dataset.ecran === 'pages', pages = MARCHES[marche]; age = pages[0].s;
    ecran('pages'); craie(petit() ? 'Choisis ta page' : 'Choisis ta page d’écriture', '');
    met($('nomMarche'), COURS.NOMS[marche] || L.NOMS[marche]);
    $('marches').innerHTML = MARCHES.map(function (x, m) { var f = finie(m); return '<button type="button" class="marche' + (f ? ' faite' : '') + (m === marche ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + (m === marche) + '" aria-label="' + nomMarche(m) + (f ? ', réussie' : '') + '">' + (m || '★') + '</button>'; }).join('');
    // la première page pas encore finie, à partir du niveau de l'enfant ; les pages d'avant restent là, pour qui veut
    var s = '', debut = debutDe(), libres = pages.map(function (p, i) { return i; }).filter(function (i) { return !faite(pages[i]); }), plus = libres.filter(function (i) { return i >= debut && (joueur() || pages[i].s !== '3'); });
    suivante = plus.length ? plus[0] : libres.length ? libres[0] : -1;
    if (!dejaLa) dis(parle() ? aToi() : 'Choisis ta page.');
    pages.forEach(function (p, i) {
      var f = p.vue ? L.fiche('cur', p.vue) : p.prenom ? (etat.prenom ? L.fiche('cap', etat.prenom[0]) : L.fiche('cap', 'A')) : p.fiches[p.id === 'ronds' && p.s === '4' ? 2 : 0];
      s += '<button type="button" class="fiche' + (i === suivante ? ' atoi' : '') + '" data-i="' + i + '" style="animation-delay:' + (i * 0.04) + 's">' + mini(f) + '<b' + lg(p.titre) + '>' + p.titre + '</b>' + (p.prenom && etat.prenom ? '<span translate="no">' + etat.prenom : '<span' + lg(p.sous) + '>' + p.sous) + '</span>' +
        (faite(p) ? '<i class="fait" aria-label="Page déjà écrite">✓</i>' : i === suivante ? '<em>à toi !</em>' : '') + '</button>';
    });
    $('fiches').innerHTML = s;
    var bt = $('fiches').querySelector('.atoi'), rb = bt && bt.getBoundingClientRect(); if (bt && rb.bottom > innerHeight) window.scrollTo(0, Math.max(0, rb.top + window.scrollY - innerHeight * 0.4));      // la page « à toi » se voit tout de suite
    var n = combien(); $('nbCahier').textContent = n ? '(' + n + ')' : '';
  }
  function choisirMarche(m) { audio(); SON.clic(); marche = voulue = m; if (document.body.dataset.ecran === 'pages') document.body.dataset.ecran = ''; lesPages(); }
  $('marches').addEventListener('click', function (e) { var b = e.target.closest('.marche'); if (b) { choisirMarche(+b.dataset.m); $('marches').querySelector('.ici').focus({ preventScroll: true }); } });
  $('plusHaut').addEventListener('click', function () { choisirMarche(Math.min(5, marche + 1)); });
  if (L.EN) {                            // la page est en anglais : on peut apprendre les lettres et les mots de l'anglais, ou ceux du français
    $('cours').hidden = false; $('cours').textContent = ANG ? 'Écrire en français' : 'Écrire en anglais';
    $('cours').addEventListener('click', function () { if (ANG) etat.livre = 'fr'; else delete etat.livre; garde(); location.reload(); });
  }
  function fichesDe(p) { return p.prenom ? fichesPrenom() : p.fiches; }
  function combien() { var n = 0; MARCHES[marche].forEach(function (p) { var vus = {}; fichesDe(p).forEach(function (f) { if (etat.cahier[p.s][f.id] && !vus[f.id]) { vus[f.id] = 1; n++; } }); }); return n; }      // les modèles déjà écrits dans cette étape
  $('fiches').addEventListener('click', function (e) {
    var b = e.target.closest('.fiche'); if (!b) return;
    audio(); SON.clic(); var p = MARCHES[marche][+b.dataset.i]; age = p.s;
    if (p.prenom) ecranPrenom(p); else ouvre(p);
  });
  $('versCahier').addEventListener('click', function () { SON.clic(); cahier(); });

  // ---------- prénom ----------
  var saisie = '';
  function ecranPrenom(p) {
    page = p; saisie = etat.prenom; ecran('prenom'); craie('Mon prénom');
    if (!$('clavier').firstChild) {
      var s = ''; 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'.split('').forEach(function (c) { s += '<button type="button" class="touche" data-c="' + c + '">' + c + '</button>'; });
      'ÉÈÊËÀÇÎÏÔÙ-'.split('').forEach(function (c) { s += '<button type="button" class="touche acc" data-c="' + c + '">' + c + '</button>'; });
      $('clavier').innerHTML = s + '<button type="button" class="touche eff" data-c="eff" aria-label="Effacer une lettre">Effacer</button>';
    }
    majPrenom(); dis('Comment t’appelles-tu ? Touche les lettres de ton prénom. Un grand peut t’aider.');
  }
  function majPrenom() { $('prenomLu').textContent = saisie; $('prenomOk').disabled = !saisie.replace(/-/g, ''); }
  $('clavier').addEventListener('click', function (e) {
    var b = e.target.closest('.touche'); if (!b) return; SON.clic();
    if (b.dataset.c === 'eff') saisie = saisie.slice(0, -1); else if (saisie.length < 12) saisie += b.dataset.c;
    majPrenom();
  });
  $('prenomOk').addEventListener('click', function () { etat.prenom = saisie; garde(); SON.clic(); ouvre(page); });

  // ---------- une page d'écriture ----------
  function ouvre(p) {
    page = p; libre = false; rang = 0; ecrits = [];
    page.liste = p.prenom ? fichesPrenom() : p.tirage ? tirage(p) : p.fiches;
    ecran('ecrire'); perles(); fiche(page.liste[0]);
  }
  function tirage(p) {                   // les pages de mots changent d'une fois à l'autre : d'abord les mots pas encore écrits
    var c = etat.cahier[age], m = p.fiches.map(function (f) { return { f: f, k: (c[f.id] ? 1 : 0) + Math.random() }; });
    m.sort(function (a, b) { return a.k - b.k; });
    return m.slice(0, p.tirage).map(function (o) { return o.f; }).sort(function (a, b) { return p.fiches.indexOf(a) - p.fiches.indexOf(b); });
  }
  function perles() {
    var s = ''; if (!libre) page.liste.forEach(function (f, i) { s += '<i class="' + (i < rang ? 'ok' : i === rang ? 'ici' : '') + '"></i>'; });
    $('perles').innerHTML = s;
  }

  var G = {}, T = null, minuterie = 0;
  var feuille = $('feuille'), toile = $('encre'), c2 = toile.getContext('2d'), modele = $('modele');
  function px(p) { return { x: G.ox + p.x * G.ech, y: G.oy + p.y * G.ech }; }
  function chemin(t, a, b) { var s = ''; for (var i = a || 0; i <= (b === undefined ? t.length - 1 : b); i++) { var q = px(t[i]); s += (s ? 'L' : 'M') + q.x.toFixed(1) + ' ' + q.y.toFixed(1); } return s; }

  function sansLever() { return marche > 1 ? 'Écris sans lever le crayon' : 'Sans lever le crayon, points et barres à la fin'; }
  function etiquette(f) { return f.genre === 'geste' || f.nom.length < 3 ? '' : f.nom.length > 6 ? 'long tres' : 'long'; }
  function parole(f) {
    if (f.genre === 'geste') return f.quoi;
    if (f.genre === 'chiffre') return 'Le chiffre ' + f.nom;
    if (f.genre === 'cap') return f.nom === '-' ? 'Le trait d’union' : 'La lettre ' + f.nom;
    if (f.nom.length === 1) return selon('La lettre ' + f.nom, 'The letter ' + f.nom);
    return /^liaisons|^joins/.test(page.id) ? selon(f.nom.split('').join(', ') + ' : ' + f.nom, 'The letters ' + f.nom.split('').join(', ')) : f.nom;
  }
  function fiche(f, encore) {            // encore : on recommence le même tracé ; la question, s'il y en avait une, est déjà résolue
    F = f; clearTimeout(minuterie); document.body.classList.remove('bravo');
    var question = !!f.q && !encore && !(libre && etat.cahier[age][f.id]);
    T = { question: question, faux: encore ? T.faux : 0, rates: encore ? T.rates + T.fautes : 0, ti: 0, prog: 0, essais: 0, fautes: 0, somme: 0, nb: 0, encres: [], fondus: [], fini: false, couleur: petit() ? FEUTRES[(rang + (libre ? 2 : 0)) % FEUTRES.length] : PLUME };
    met($('nom'), f.genre === 'geste' || question ? '♪' : f.nom); $('redire').className = question ? '' : etiquette(f);
    document.body.classList.toggle('enigme', question);
    [].forEach.call($('etoiles').children, function (i) { i.className = ''; });
    $('suivant').disabled = true; $('conseil').hidden = true; $('eclats').innerHTML = '';
    craie(libre ? 'Je m’entraîne' : page.titre, question ? (petit() ? 'Touche le bon dessin' : 'Trouve, puis écris') : f.quoi || (f.genre === 'cur' && f.nom.length > 1 ? sansLever() : ''));
    mesure(); dessine(); perles();
    if (question) return pose1(f);
    trace1(f, encore);
  }
  function trace1(f, encore) {
    var x = parole(f), q = f.q && !encore && !petit(), d = parle() && !rang;
    dis(selon((q ? 'Écris : ' : '') + x + (d ? '. Suis la coccinelle avec ton doigt, en partant du point vert.' : ''), (q ? 'Write: ' : '') + x + (d ? '. Follow the ladybird with your finger, starting from the green dot.' : '')));   // la consigne une fois par page : à 4 ans on ne lit pas
    if (!CALME && !grand()) minuterie = setTimeout(function () { demo(0, F.traits.length - 1); }, 350);
  }
  // ---------- la question d'avant le tracé : on touche la bonne réponse, puis on l'écrit ----------
  function insec(t) { return t.replace(/« /g, '«\u00a0').replace(/ ([»?!:;]|[a-zç](?=[,. ]))/g, '\u00a0$1'); }      // ni guillemet ni lettre seule en début de ligne
  function lisible(c) { return c.length < 3 ? c.split('').join(' ') : c; }
  function enonce() { var q = F.q; var l = T.ordre.map(lisible).join(', '); return q.images || !parle() ? q.dit : selon(q.dit + ' ' + l + ' ?', q.dit + ' ' + l + '?'); }
  function pose1(f) {
    var q = f.q, o = q.choix.slice(), i, k, t; for (i = o.length - 1; i > 0; i--) { k = Math.floor(Math.random() * (i + 1)); t = o[i]; o[i] = o[k]; o[k] = t; }
    T.ordre = o; $('question').className = q.images ? 'images' : ''; met($('qTxt'), q.texte, insec(q.texte)); $('qVa').hidden = true;
    $('qChoix').innerHTML = o.map(function (c, i) { return '<button type="button" class="tuile"' + lg(c) + ' data-c="' + i + '" aria-label="' + (q.images ? 'Dessin ' + (i + 1) : c) + '">' + (q.images ? mini(L.fiche(q.images, c)) : c) + '</button>'; }).join('');
    dis(enonce());
  }
  $('qChoix').addEventListener('click', function (e) {
    var b = e.target.closest('.tuile'); if (!b || !T.question || T.trouve) return; audio();
    var q = F.q, c = T.ordre[+b.dataset.c];
    if (c !== q.bon) { T.faux++; b.disabled = true; b.classList.add('non'); SON.oups(); conseil(q.non[c]); return; }
    T.trouve = true; conseil(''); b.classList.add('oui'); [].forEach.call($('qChoix').children, function (x) { x.disabled = true; }); SON.suite();
    $('question').classList.add('trouve'); met($('qTxt'), q.oui, insec(q.oui)); dis(q.oui);
    if (petit()) minuterie = setTimeout(ecrisLe, 2600); else $('qVa').hidden = false;
  });
  function ecrisLe() { clearTimeout(minuterie); if (!T.question || !T.trouve) return; T.question = false; document.body.classList.remove('enigme'); met($('nom'), F.genre === 'geste' ? '♪' : F.nom); $('redire').className = etiquette(F); craie(libre ? 'Je m’entraîne' : page.titre, F.quoi || (F.genre === 'cur' && F.nom.length > 1 ? sansLever() : '')); trace1(F); }
  $('qVa').addEventListener('click', function () { SON.clic(); ecrisLe(); });

  function mesure() {
    var r = feuille.getBoundingClientRect(), d = window.devicePixelRatio || 1, hU = F.bas - F.haut;
    G.W = r.width; G.H = r.height; G.m = G.W < 560 ? 54 : G.W < 900 ? 72 : 92;
    G.ech = Math.min((G.W - G.m - (G.W < 560 ? 36 : 80)) / Math.max(F.l, 70), (G.H - 30) / hU, F.genre === 'cur' ? 2.3 : 9);
    G.ox = G.m + (G.W - G.m - F.l * G.ech) / 2; G.oy = (G.H - hU * G.ech) / 2 - F.haut * G.ech;
    G.trait = Math.max(4, Math.min(petit() ? 13 : 7.500, G.ech * (F.genre === 'cur' ? 9 : 15)));
    G.tol = (age === '3' ? 46 : age === '4' ? 40 : 27) * Math.min(1, Math.max(0.72, G.W / 900));
    toile.width = Math.round(G.W * d); toile.height = Math.round(G.H * d); c2.setTransform(d, 0, 0, d, 0, 0);
    $('marge').style.width = G.m + 'px';
    modele.setAttribute('viewBox', '0 0 ' + G.W + ' ' + G.H);
  }
  function tolU() { return G.tol * (1 + 0.25 * Math.min(T.essais, 2)) / G.ech; }

  function dessine() {                   // lignes du cahier, modèle pâle, guides
    var s = '', e = G.ech, k, y, x;
    if (F.genre === 'cur') {
      for (k = Math.ceil(-G.oy / (100 * e)); (y = G.oy + k * 100 * e) < G.H; k++) s += '<line class="' + (((k % 4) + 4) % 4 === 3 ? 'base' : 'fine') + '" x1="0" x2="' + G.W + '" y1="' + y + '" y2="' + y + '"/>';
      for (x = G.m + 400 * e * 0.25; x < G.W; x += 400 * e / 2) s += '<line class="vert" x1="' + x + '" x2="' + x + '" y1="0" y2="' + G.H + '"/>';
    } else {
      [0, 300].forEach(function (v) { y = G.oy + v * e; s += '<line class="rail" x1="' + G.m + '" x2="' + G.W + '" y1="' + y + '" y2="' + y + '"/>'; });
      y = G.oy + 150 * e; s += '<line class="mi" x1="' + G.m + '" x2="' + G.W + '" y1="' + y + '" y2="' + y + '"/>';
    }
    s += '<line class="lm" x1="' + G.m + '" x2="' + G.m + '" y1="0" y2="' + G.H + '"/>';
    var gros = Math.max(G.trait * 2.6, Math.min(G.tol * 1.1, 34));
    if (marche > 1) gros = Math.min(gros, Math.max(G.trait * 1.8, 36 * G.ech));      // un long mot sur un téléphone : le chemin reste assez fin pour qu'on lise les lettres
    F.traits.forEach(function (t, i) {
      if (t.length < 2) { var q = px(t[0]); s += '<circle class="f" data-i="' + i + '" cx="' + q.x + '" cy="' + q.y + '" r="' + gros * 0.5 + '"/>'; }
      else s += '<path class="f" data-i="' + i + '" stroke-width="' + gros + '" d="' + chemin(t) + '"/>';
    });
    s += '<path id="route" stroke-width="' + gros + '"/><path id="avance" pathLength="1" stroke-width="' + gros + '"/><path id="cours" stroke-width="' + Math.max(3, gros * 0.16) + '"/><g id="fleches"></g>' +
      '<path id="demo" pathLength="1" stroke="' + T.couleur + '" stroke-width="' + G.trait + '"/><g id="nums"></g><g id="cocci">' + COCCI + '</g>';
    modele.innerHTML = s; guides(); encre();
  }
  function angle(t, i) { var a = t[Math.max(0, i - 2)], b = t[Math.min(t.length - 1, i + 2)]; return Math.atan2(b.y - a.y, b.x - a.x) * 180 / Math.PI; }
  function pose(t, i) {                  // la coccinelle sur le trait t, au point i
    var c = $('cocci'); if (!c) return; var q = px(t[Math.min(t.length - 1, Math.max(0, Math.round(i)))]), k = Math.max(0.8, Math.min(1.35, G.tol / 30));
    c.setAttribute('transform', 'translate(' + q.x.toFixed(1) + ' ' + q.y.toFixed(1) + ') rotate(' + (t.length > 1 ? angle(t, Math.round(i)).toFixed(0) : -90) + ') scale(' + k + ')');
  }
  function guides() {                    // met à jour ce qui dépend du trait en cours
    var t = F.traits[T.ti], s = '', i, q;
    [].forEach.call(modele.querySelectorAll('.f'), function (el) { el.classList.toggle('fait', +el.dataset.i < T.ti || T.fini); });
    if (!t || T.fini) { ['route', 'avance', 'cours'].forEach(function (id) { $(id).setAttribute('d', ''); }); $('fleches').innerHTML = ''; $('nums').innerHTML = ''; return; }
    var d = t.length > 1 ? chemin(t) : ''; $('route').setAttribute('d', d); $('cours').setAttribute('d', d); $('avance').setAttribute('d', d);
    $('avance').style.strokeDashoffset = t.length > 1 ? 1 - T.prog / (t.length - 1) : 1;
    var pasF = Math.max(9, Math.round(74 / (PAS * G.ech)));
    for (i = Math.max(T.prog + 5, Math.round(pasF * 0.6)); i < t.length - 3; i += pasF) { q = px(t[i]); s += '<path class="fl" d="M-6 -7L4 0L-6 7" transform="translate(' + q.x.toFixed(1) + ' ' + q.y.toFixed(1) + ') rotate(' + angle(t, i).toFixed(0) + ')"/>'; }
    var seul = grand() && !T.fautes; if (seul) s = '';      // les grands se débrouillent : flèches et numéros ne viennent qu'après une erreur
    $('fleches').innerHTML = s; s = '';
    var plusieurs = F.traits.length > 1;
    for (i = seul ? T.ti : F.traits.length - 1; i >= T.ti; i--) {
      q = px(i === T.ti ? t[T.prog] : F.traits[i][0]); var r = i === T.ti ? 15 : 12;
      s += '<g class="num' + (i === T.ti ? ' ici' : '') + '"><circle cx="' + q.x.toFixed(1) + '" cy="' + q.y.toFixed(1) + '" r="' + r + '"/>' + (plusieurs ? '<text x="' + q.x.toFixed(1) + '" y="' + (q.y + 6).toFixed(1) + '">' + (i + 1) + '</text>' : '') + '</g>';
    }
    $('nums').innerHTML = s; pose(t, T.prog);
  }

  // l'encre de l'enfant
  function trace(pts, couleur, alpha) {
    if (!pts.length) return; var i, a, b;
    c2.globalAlpha = alpha; c2.strokeStyle = c2.fillStyle = couleur; c2.lineWidth = G.trait; c2.lineCap = c2.lineJoin = 'round';
    a = px(pts[0]);
    if (pts.length < 3) { b = px(pts[pts.length - 1]); c2.beginPath(); c2.moveTo(a.x, a.y); c2.lineTo(b.x + 0.01, b.y); c2.stroke(); return; }
    c2.beginPath(); c2.moveTo(a.x, a.y);
    for (i = 1; i < pts.length - 1; i++) { a = px(pts[i]); b = px(pts[i + 1]); c2.quadraticCurveTo(a.x, a.y, (a.x + b.x) / 2, (a.y + b.y) / 2); }
    b = px(pts[pts.length - 1]); c2.lineTo(b.x, b.y); c2.stroke();
  }
  function suite(pts, depuis) {          // prolonge le trait en cours, du point « depuis » jusqu'au dernier (même courbe que trace)
    var n = pts.length, i, a, b, c; if (n < 2 || depuis >= n) return;
    c2.globalAlpha = 1; c2.strokeStyle = T.couleur; c2.lineWidth = G.trait; c2.lineCap = c2.lineJoin = 'round'; c2.beginPath();
    for (i = Math.max(1, depuis - 1); i < n - 1; i++) {
      a = px(pts[i - 1]); b = px(pts[i]); c = px(pts[i + 1]);
      if (i === 1) c2.moveTo(a.x, a.y); else c2.moveTo((a.x + b.x) / 2, (a.y + b.y) / 2);
      c2.quadraticCurveTo(b.x, b.y, (b.x + c.x) / 2, (b.y + c.y) / 2);
    }
    a = px(pts[n - 2]); b = px(pts[n - 1]); c2.moveTo(n === 2 ? a.x : (a.x + b.x) / 2, n === 2 ? a.y : (a.y + b.y) / 2); c2.lineTo(b.x, b.y);   // jusque sous le doigt
    c2.stroke();
  }
  function encre() {
    c2.clearRect(0, 0, G.W, G.H);
    T.encres.forEach(function (e) { trace(e, T.couleur, 1); });
    T.fondus.forEach(function (e) { trace(e.pts, '#9a93a8', e.a); });
    if (course) trace(course.pts, T.couleur, 1);
    c2.globalAlpha = 1;
  }
  function fond() {                      // l'encre ratée s'efface doucement
    T.fondus.forEach(function (e) { e.a -= CALME ? 1 : 0.045; }); T.fondus = T.fondus.filter(function (e) { return e.a > 0; });
    encre(); if (T.fondus.length) requestAnimationFrame(fond);
  }

  // la démonstration : la coccinelle marche sur le trait
  var jeton = 0;
  function stopDemo() { jeton++; var d = $('demo'); if (d) { d.setAttribute('d', ''); } }
  function demo(a, b, depuis) {
    stopDemo(); var moi = jeton, d = $('demo'), ti = a, i = depuis || 0, dernier = 0, vit = (petit() ? 210 : 290) / (PAS * G.ech) / 1000, attente = 0;
    if (!d) return;
    function debut() { var t = F.traits[ti]; d.setAttribute('d', t.length > 1 ? chemin(t, depuis && ti === a ? depuis : 0) : ''); d.style.strokeDashoffset = 1; d.style.opacity = ''; pose(t, i); }
    function pas(h) {
      if (moi !== jeton) return;
      var dt = Math.min(50, h - (dernier || h)); dernier = h; var t = F.traits[ti], d0 = depuis && ti === a ? depuis : 0;
      if (attente > 0) { attente -= dt; if (attente <= 0) { ti++; i = 0; if (ti > b) { fin(); return; } debut(); } requestAnimationFrame(pas); return; }
      i += dt * vit; if (i >= t.length - 1) { i = t.length - 1; attente = t.length > 1 ? 220 : 380; }
      pose(t, i); d.style.strokeDashoffset = t.length > 1 ? 1 - (i - d0) / Math.max(1, t.length - 1 - d0) : 1;
      requestAnimationFrame(pas);
    }
    function fin() { d.setAttribute('d', ''); if (!T.fini) pose(F.traits[T.ti], T.prog); }
    debut(); requestAnimationFrame(pas);
  }
  $('montre').addEventListener('click', function () { if (T.fini || T.question) return; audio(); SON.clic(); conseil(''); demo(T.ti, T.ti, T.prog); });
  $('efface').addEventListener('click', function () { audio(); SON.clic(); if (T.fini) { rang--; ecrits.pop(); } fiche(F, !T.question); });      // recommencer pendant le bravo ne fait pas sauter le modèle suivant
  $('redire').addEventListener('click', function () { audio(); var x = parole(F), d = parle(); dis(T.question ? (T.trouve ? F.q.oui : enonce()) : selon(x + (d ? '. Suis la coccinelle avec ton doigt.' : ''), x + (d ? '. Follow the ladybird with your finger.' : ''))); });
  function conseil(t) { var c = $('conseil'); c.hidden = !t; if (t) { met(c, t); c.style.animation = 'none'; void c.offsetWidth; c.style.animation = ''; dis(t); } }   // dit aussi : à 4 ans on ne lit pas encore

  // ---------- tracer et juger ----------
  var course = null;
  function ici(ev) { var r = toile.getBoundingClientRect(); return { x: (ev.clientX - r.left - G.ox) / G.ech, y: (ev.clientY - r.top - G.oy) / G.ech }; }
  function dist(a, b) { return Math.hypot(a.x - b.x, a.y - b.y); }
  function suit(M, prog, p, tol) {       // avance le long du modèle : le point le plus proche un peu plus loin, jamais en arrière
    var av = Math.ceil(2.2 * tol / PAS), ar = Math.ceil(tol / PAS), fin = Math.min(M.length - 1, prog + av), j, d, mieux = -1, dm = 1e9, pres = dist(p, M[prog]);
    for (j = prog + 1; j <= fin; j++) { d = dist(p, M[j]); if (d < dm - 0.01) { dm = d; mieux = j; } }
    var np = (mieux > 0 && dm <= tol && dm < pres) ? mieux : prog, ecart = Math.min(pres, dm);
    for (j = Math.max(0, prog - ar); j < prog; j++) ecart = Math.min(ecart, dist(p, M[j]));
    return { prog: np, ecart: ecart };
  }
  function point(p) {
    var c = course, M = F.traits[T.ti], tol = tolU(), der = c.pts[c.pts.length - 1], n = Math.max(1, Math.ceil(dist(der, p) / (tol / 3))), k, q, r;
    for (k = 1; k <= n; k++) {
      q = { x: der.x + (p.x - der.x) * k / n, y: der.y + (p.y - der.y) * k / n };
      if (M.length > 1 && !c.complet) {
        r = suit(M, T.prog, q, tol); T.prog = r.prog;
        if (r.ecart <= tol) { c.dessus++; c.somme += r.ecart / tol; } else c.dehors++;
        if (T.prog >= M.length - 1 - Math.ceil(0.8 * tol / PAS)) c.complet = true;
        r = suit(c.inverse, c.progInv, q, tol); c.progInv = r.prog;
      }
    }
    c.long += dist(der, p) * G.ech; c.pts.push(p);
  }
  toile.addEventListener('pointerdown', function (ev) {
    if (course || T.fini || T.question || (ev.pointerType === 'mouse' && ev.button !== 0)) return;
    ev.preventDefault(); audio(); stopDemo(); clearTimeout(minuterie); conseil('');
    try { toile.setPointerCapture(ev.pointerId); } catch (e) { }
    var p = ici(ev), M = F.traits[T.ti];
    course = { id: ev.pointerId, pts: [p], prog0: T.prog, dessus: 0, dehors: 0, somme: 0, long: 0, complet: false, depart: dist(p, M[T.prog]) <= 1.7 * tolU(), inverse: M.slice().reverse(), progInv: 0, t: ev.timeStamp };
    encre();
  });
  toile.addEventListener('pointermove', function (ev) {
    if (!course || ev.pointerId !== course.id) return;
    ev.preventDefault();
    var liste = ev.getCoalescedEvents ? ev.getCoalescedEvents() : [], i, avant = course.long; if (!liste.length) liste = [ev];
    var n0 = course.pts.length;
    for (i = 0; i < liste.length; i++) point(ici(liste[i]));
    var dt = Math.max(1, ev.timeStamp - course.t); course.t = ev.timeStamp; crayon((course.long - avant) / dt * 0.12);
    suite(course.pts, n0);               // on n'ajoute que le bout de trait nouveau : tout redessiner à chaque geste du doigt faisait traîner l'encre
    var M = F.traits[T.ti];
    if (M.length > 1 && T.prog !== course.vu) { course.vu = T.prog; $('avance').style.strokeDashoffset = 1 - T.prog / (M.length - 1); pose(M, Math.min(M.length - 1, T.prog + Math.round(1.2 * tolU() / PAS))); }
  });
  function leve(ev) {
    if (!course || ev.pointerId !== course.id) return;
    var c = course, M = F.traits[T.ti], tol = tolU(), n = M.length, raison = '', total = c.dessus + c.dehors, taux = total ? c.dehors / total : 0, maxDehors = petit() ? 0.42 : 0.32, i;
    course = null; crayon(0);
    if (n < 2) {                         // un point à poser
      var cx = 0, cy = 0; c.pts.forEach(function (p) { cx += p.x; cy += p.y; }); cx /= c.pts.length; cy /= c.pts.length;
      if (dist({ x: cx, y: cy }, M[0]) <= 1.8 * tol && c.long <= 3 * G.tol) return reussi(c, [{ x: cx, y: cy }]);
      raison = 'point';
    } else {
      if (c.long < 6 && !c.complet) { T.prog = c.prog0; encre(); guides(); return; }
      var gagne = (T.prog - c.prog0) * PAS;
      if (c.complet && c.depart && taux <= maxDehors) return reussi(c, c.pts);
      if (!c.depart) {
        for (i = T.ti + 1; i < F.traits.length && !raison; i++) if (dist(c.pts[0], F.traits[i][0]) <= 1.5 * tol) raison = 'ordre';
        if (!raison && c.prog0 === 0 && dist(c.pts[0], M[n - 1]) <= 1.7 * tol) raison = 'sens';
        if (!raison) raison = 'depart';
      } else if (c.prog0 === 0 && gagne < 0.25 * n * PAS && c.progInv > 0.4 * n) raison = 'sens';
      else if (taux > maxDehors) raison = 'chemin';
      else if (gagne >= 1.2 * tol) {      // un bon morceau : on garde l'encre et on continue d'où l'on est
        T.encres.push(c.pts); T.somme += c.somme; T.nb += c.dessus; SON.suite(); encre(); guides(); conseil('Continue, repars de la coccinelle !'); return;
      } else raison = 'chemin';
    }
    // raté, sans drame : l'encre pâlit, la coccinelle remontre le trait
    T.prog = c.prog0; T.essais++; T.fautes++; T.fondus.push({ pts: c.pts, a: 0.9 }); fond(); guides(); SON.oups();
    conseil({ point: 'Pose juste un petit point ici.', ordre: 'Pas encore celui-là : d’abord ce trait.', sens: 'Dans l’autre sens ! Regarde la coccinelle.', depart: 'Pars du point vert, avec la coccinelle.', chemin: 'Presque ! Suis bien le chemin.' }[raison]);
    T.raison = raison;
    if (!CALME) demo(T.ti, T.ti, T.prog);
  }
  toile.addEventListener('pointerup', leve); toile.addEventListener('pointercancel', leve); toile.addEventListener('lostpointercapture', leve);
  toile.addEventListener('contextmenu', function (e) { e.preventDefault(); });
  feuille.addEventListener('touchmove', function (e) { e.preventDefault(); }, { passive: false });

  function reussi(c, pts) {
    T.encres.push(pts); T.somme += c.somme; T.nb += c.dessus; T.ti++; T.prog = 0; T.essais = 0; T.raison = 'ok';
    if (T.ti >= F.traits.length) return ficheFinie();
    SON.trait(T.ti - 1); encre(); guides();
  }
  function simplifie(pts, eps) {         // Douglas-Peucker, pour ranger peu de points dans le cahier ; un rond finit où il commence : on mesure alors depuis ce point, sinon il n'en resterait qu'un point
    if (pts.length < 3) return pts;
    var garde = [], pile = [[0, pts.length - 1]], a, b, i, d, dm, im, s; garde[0] = garde[pts.length - 1] = true;
    while ((s = pile.pop())) {
      a = pts[s[0]]; b = pts[s[1]]; dm = 0; im = -1; var l = dist(a, b) || 1;
      for (i = s[0] + 1; i < s[1]; i++) { d = l < 6 ? dist(a, pts[i]) : Math.abs((b.x - a.x) * (a.y - pts[i].y) - (a.x - pts[i].x) * (b.y - a.y)) / l; if (d > dm) { dm = d; im = i; } }
      if (dm > eps) { garde[im] = true; pile.push([s[0], im], [im, s[1]]); }
    }
    return pts.filter(function (p, k) { return garde[k]; });
  }
  function ficheFinie() {
    T.fini = true; stopDemo();
    var moy = T.nb ? T.somme / T.nb : 0.5, et = moy < 0.33 && T.fautes < 3 ? 3 : moy < 0.55 || T.fautes < 2 ? 2 : 1;
    var traces = T.encres.map(function (e) { var o = []; simplifie(e, 1.5).forEach(function (p) { o.push(Math.round(p.x), Math.round(p.y)); }); return o; });
    var note = { t: traces, e: et, c: T.couleur }, vieux = etat.cahier[age][F.id];
    if (!vieux) rendCompte(F.q ? !T.faux && (!petit() || T.rates + T.fautes < 3) : T.rates + T.fautes < 2);      // une fois par modèle nouveau, avant d'écrire dans le cahier ; un seul geste raté est pardonné
    if (!vieux || et >= vieux.e) { etat.cahier[age][F.id] = note; garde(); }
    ecrits.push({ f: F, n: note });
    document.body.classList.add('bravo'); encre(); guides(); conseil(''); SON.bravo();
    [].forEach.call($('etoiles').children, function (i, k) { i.className = k < et ? 'ok' : ''; });
    var s = '', tous = [].concat.apply([], T.encres), k, q;
    for (k = 0; k < 14 && tous.length; k++) { q = px(tous[Math.floor(Math.random() * tous.length)]); s += '<i style="left:' + q.x + 'px;top:' + q.y + 'px;animation-delay:' + (k * 0.05) + 's"></i>'; }
    $('eclats').innerHTML = s;
    var der = T.encres[T.encres.length - 1]; if (der && der.length) { var c = $('cocci'), z = px(der[der.length - 1]); c.setAttribute('transform', 'translate(' + z.x + ' ' + (z.y - 26) + ') rotate(-90) scale(1.1)'); }
    rang++; perles(); $('suivant').disabled = false;
    minuterie = setTimeout(suivant, CALME ? 2600 : 2300);
  }
  function suivant() {
    clearTimeout(minuterie);
    if (libre) return cahier();
    if (rang >= page.liste.length) return finPage();
    fiche(page.liste[rang]);
  }
  $('suivant').addEventListener('click', function () { SON.clic(); suivant(); });

  // ---------- la fin de la page ----------
  function finPage() {
    ecran('fin'); craie('Bravo !', page.titre);
    etat.pages[age][page.id] = jour(); garde();
    var d = new Date(), fin = $('fin');
    $('date').textContent = d.toLocaleDateString('fr-FR', { weekday: 'long', day: 'numeric', month: 'long' }).replace(/^./, function (c) { return c.toUpperCase(); });
    met($('finTitre'), page.prenom ? 'C’est moi, ' + etat.prenom + ' !' : page.titre);
    $('plusHaut').hidden = marche > 4 || !finie(marche);      // toutes les pages de l'étape sont faites : on propose celle d'au-dessus
    var s = '', retard = 0.5, haut = 1e9, bas = -1e9, total = 0;
    var nt = 0; ecrits.forEach(function (o) { haut = Math.min(haut, o.f.haut); bas = Math.max(bas, o.f.bas); total += o.n.e; nt += o.n.t.length + 1; });
    var kk = Math.min(1, 3.6 / (nt * 0.25));
    ecrits.forEach(function (o) { s += mini(o.f, o.n.t, o.n.c, '', haut, bas).replace(/animation-delay:([\d.]+)s/g, function (m, v) { return 'animation-delay:' + (retard + (+v) * kk).toFixed(2) + 's'; }); retard += (0.25 * o.n.t.length + 0.25) * kk; });
    $('lignes').innerHTML = s; s = '';
    for (var k = 0; k < total; k++) s += '<i style="animation-delay:' + (retard + 0.8 + k * 0.06).toFixed(2) + 's"></i>';
    $('points').innerHTML = s + '<b>' + total + (total > 1 ? ' étoiles' : ' étoile') + '</b>';
    $('mimi').innerHTML = '<svg viewBox="-30 -22 60 44">' + COCCI + '</svg>';
    fin.classList.remove('frappe', 'suiteVue');
    var adresse = '';
    try { if (window.Paquet) adresse = window.Paquet.donner(petit() ? '4' : '7', 'lettres-' + age + '-' + page.id + '-' + jour()) || ''; } catch (e) { }
    $('cadeau').hidden = !adresse; $('range').hidden = !!adresse; if (adresse) $('cadeau').href = adresse;
    ajuste();
    dis('Bravo ! Ta page est finie. Tu as gagné ' + total + (total > 1 ? ' étoiles.' : ' étoile.') + (adresse ? ' Et voici un paquet de cartes pour toi !' : '') + (parle() ? ' Touche le gros bouton pour une autre page.' : ''));
    var t = CALME ? 300 : Math.min(5200, retard * 1000 + 300);
    minuterie = setTimeout(function () {
      fin.classList.add('frappe'); SON.tampon(); SON.fete(); confettis();
      minuterie = setTimeout(function () { fin.classList.add('suiteVue'); }, 500);
    }, t);
  }
  function ajuste() {                    // la copie rapetisse jusqu'à ce que les boutons tiennent à l'écran, sans faire défiler
    var fin = $('fin'), h = Math.min(200, Math.max(96, innerHeight * 0.25));
    fin.style.setProperty('--hl', h + 'px');
    function bas() { return fin.querySelector('.suite').getBoundingClientRect().bottom + window.scrollY + 14; }
    while (h > 64 && bas() > innerHeight) { h *= 0.93; fin.style.setProperty('--hl', h + 'px'); }
    if (bas() > innerHeight) fin.style.setProperty('--hl', Math.min(110, Math.max(84, innerHeight * 0.2)) + 'px');   // petit écran : on fera défiler, mais on lit ce qu'on a écrit
  }
  function confettis() {
    if (CALME) return; var s = '', i, cs = FEUTRES.concat(['#f6c85f', '#27348b']);
    for (i = 0; i < 46; i++) s += '<i style="left:' + (Math.random() * 100) + '%;background:' + cs[i % cs.length] + ';animation-duration:' + (2.2 + Math.random() * 2.4) + 's;animation-delay:' + (Math.random() * 0.8) + 's;transform:rotate(' + (Math.random() * 360) + 'deg)"></i>';
    $('confettis').innerHTML = s; setTimeout(function () { $('confettis').innerHTML = ''; }, 6000);
  }
  $('pageSuivante').addEventListener('click', function () { SON.clic(); lesPages(); });
  $('finCahier').addEventListener('click', function () { SON.clic(); cahier(); });

  // ---------- le cahier ----------
  function cahier() {
    ecran('cahier'); var n = combien(), s = '';
    craie('Mon cahier', n ? n + (n > 1 ? ' belles traces' : ' belle trace') : '');
    if (!n) s += '<p class="vide-cahier">Ton cahier attend ta première page. Touche une case pour t’entraîner !</p>';
    MARCHES[marche].forEach(function (p, pi) {
      var c = etat.cahier[p.s];
      var liste = p.prenom ? (etat.prenom ? (page && page.prenom && page.liste) || fichesPrenom() : []) : p.fiches; if (!liste.length) return;
      s += '<div class="feuillet"><h3' + lg(p.titre) + '>' + p.titre + '</h3><div class="cases">';
      liste.forEach(function (f, fi) {
        var o = c[f.id], cache = f.q && !o, nom = cache ? 'Question ' + (fi + 1) : f.nom || f.quoi; if (anglais[nom] && o) nom = enAnglais(nom + ', already written');      // une énigme pas encore résolue ne montre pas sa réponse
        s += '<button type="button" class="case' + (o ? ' ecrit' : '') + '" data-p="' + pi + '" data-f="' + fi + '"' + lg(nom) + ' aria-label="' + nom + (o && !anglais[nom] ? ', déjà écrit' : '') + '">' + (o ? mini(f, o.t, o.c) : cache ? '<b class="mystere">?</b>' : mini(f)) +
          (o ? '<span class="et">' + '★★★'.slice(0, o.e) + '</span>' : '') + '</button>';
      });
      s += '</div></div>';
    });
    $('feuillets').innerHTML = s;
    [].forEach.call($('feuillets').querySelectorAll('.e'), function (el) { el.style.animation = 'none'; el.style.strokeDashoffset = 0; });
  }
  $('feuillets').addEventListener('click', function (e) {
    var b = e.target.closest('.case'); if (!b) return; audio(); SON.clic();
    var p = MARCHES[marche][+b.dataset.p]; page = p; age = p.s; page.liste = p.prenom ? fichesPrenom() : p.fiches;
    libre = true; rang = 0; ecrits = []; ecran('ecrire'); fiche(page.liste[+b.dataset.f]);
  });

  var redim = 0;
  window.addEventListener('resize', function () { clearTimeout(redim); redim = setTimeout(function () { if (document.body.dataset.ecran === 'ecrire' && F) { course = null; stopDemo(); mesure(); dessine(); } else if (document.body.dataset.ecran === 'fin') ajuste(); }, 120); });

  // pour les essais automatiques : les points du trait attendu, en pixels de la page
  window.EcoleLettres = { pages: function () { return MARCHES[marche]; }, garde: function () { return JSON.parse(JSON.stringify(etat)); }, trait: function () { if (!F || T.fini || T.question) return null; var r = toile.getBoundingClientRect(); return F.traits[T.ti].slice(T.prog).map(function (p) { var q = px(p); return { x: q.x + r.left, y: q.y + r.top }; }); },
    etat: function () { return { fiche: F && F.id, ti: T && T.ti, prog: T && T.prog, fini: T && T.fini, raison: T && T.raison, rang: rang, age: age, marche: marche, anglais: ANG, page: page && page.id, question: T && T.question, trouve: T && T.trouve, q: F && F.q, ordre: T && T.ordre, nom: F && F.nom, fautes: T && T.fautes, atoi: suivante, ecran: document.body.dataset.ecran, traits: F && F.traits.length, total: page && page.liste ? page.liste.length : 0 }; } };

  accueil();
})();
