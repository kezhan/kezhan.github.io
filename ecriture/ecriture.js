/* « Vas-y, écris ! » : une case d'écriture à la main, que n'importe quel jeu appelle en une ligne. L'enfant écrit au doigt ou au stylet,
 * le module regarde son tracé et donne un seul conseil, montré sur l'encre. Rien n'est envoyé, rien n'est bloquant, aucune dépendance.
 *
 *   <script src="../ecriture/ecriture.js" defer></script>            le reste (modèles, juge, styles) ne se charge qu'à la première demande
 *
 * 1. TOUT DE SUITE (une étape d'un film, d'une histoire) :
 *      Ecriture.demande({ mot: 'der Hund', langue: 'de', sens: 'le chien' }).then(function (r) { … la suite … });
 *    La promesse est toujours tenue, jamais refusée : même si l'enfant touche « Plus tard » ou si un fichier manque.
 *      r = { bien: true|false,      le mot est juste (une erreur ou un doute donnent false, jamais d'exception)
 *            passe: true|false,     l'enfant a choisi « Plus tard », ou la case n'a pas pu s'ouvrir (r.indisponible)
 *            etoiles: 0 à 3, essais: n, conseil: 'code du dernier conseil' ou '', traits: [[x, y, épaisseur, …], …] son encre }
 *
 * 2. DE TEMPS EN TEMPS (la fin d'une mission) : un bouton que l'enfant touche s'il en a envie ; le jeu ne s'arrête pas.
 *      Ecriture.invite(document.getElementById('fin'), { langue: 'es', mots: [{ mot: 'la luna', sens: 'la lune', image: '<svg…>' }, …] });
 *    Il choisit un mot pas encore bien écrit, à la taille de l'enfant, et ne se montre qu'une fois sur deux. Rend le bouton, ou null.
 *    invite(lieu, null) enlève seulement l'ancien bouton.
 *
 * Ce qu'on peut donner : mot (un mot, ou une petite phrase : elle est coupée en lignes) ; langue 'fr' 'de' 'lb' 'en' 'es' 'zh' (chinois : les
 *   caractères de jeu-chinois, trait par trait) ; sens (en français) ; image (du SVG, ou l'adresse d'une image) ; pinyin ;
 *   petit: true (tout est dit, le modèle est sur la page ; sinon, le niveau du joueur décide) ; cache: true (dictée : le modèle ne se voit pas) ;
 *   style 'lie' ou 'script' ; plume 'feutre' 'plume' 'pointue' 'large' 'pinceau' ; couleur ; audio: l'adresse d'un vrai enregistrement du mot ;
 *   libre: true (calligraphie : on n'exige rien, l'enfant choisit son encre, sa page est gardée ; decor: { id, svg } un cadre de 400 sur 400) ;
 *   dans: un élément de la page (sinon, tout l'écran) ; sansPoints: true ; exercice: true (s'entrainer sur une lettre : rien n'est gardé ni payé).
 *
 * 3. RÉPONDRE À UNE QUESTION (une dictée, un nombre à trouver) : le mot attendu n'est jamais montré ni dit, et le module dit ce qu'il a lu (lire.js).
 *      Ecriture.demande({ mot: 'chat', question: { bons: ['chat'], consigne: 'Écoute, et écris le mot.', voix: 'Écris le mot : chat.', autre: 'Au clavier' } })
 *      r = { sens: 'juste' | 'faux', lu, forme: null ou { code, texte, ch }, traits, … }, ou { passe: true, clavier: vrai s'il préfère le clavier }. Illisible n'est jamais faux :
 *      la case redemande, puis propose l'autre façon de répondre. Rien n'est gardé ni payé ici : le jeu appelle Ecriture.garde(r) quand la réponse est validée.
 * Le son suit le bouton « Couper le son » du jeu. La voix parle la langue du mot si l'appareil la connaît, sinon elle se tait.
 *
 * Ce qu'il sait et ne sait pas : il COMPARE le tracé au mot demandé, il ne lit pas. Quand il hésite, il redemande sans compter faux ; après deux
 * hésitations ou trois essais, l'enfant continue. Mesures : node ecriture/verifier.js (tracés fabriqués, aucune vraie main).
 * Gardé sur l'appareil, par joueur : cahier-ecriture-mots (les mots bien écrits), cahier-ecriture-pages (l'encre de ses belles pages),
 *   cahier-ecriture-lettres (ce qui tient, ce qui revient, lettre par lettre), cahier-ecriture-avis (les douze dernières corrections, pour les parents).
 *
 * LE MAÎTRE (maitre.js, correction.js, travail.js), pour tous les jeux, sans rien changer à l'appel : après un mot accepté, le modèle se pose sur l'encre de
 * l'enfant, à sa taille ; ce qui le suit s'illumine ; UNE chose à corriger est montrée à l'endroit exact, avec une flèche, et dite après ce qui est réussi.
 * « Refaire ici » : le geste au ralenti sur sa lettre, il la refait seule, l'avant et l'après côte à côte. « Tout voir » : les autres. Calligraphie
 * (libre) : seulement s'il touche « Regarde avec moi » ; le modèle montre alors ses pleins et ses déliés, avec la plume choisie. En chinois (langue: 'zh', libre: true),
 * l'enfant écrit tout le caractère sans être arrêté ; pinceau.js retrouve ses traits et regarde l'ordre, le sens, la place, l'équilibre et l'épaisseur. Réponse à une question : r.forme, après la réponse ; demande({ mot: r.forme.ch, exercice: true })
 * ouvre alors sur son encre. Jamais d'effet sur juste ou faux, sur les étoiles ni sur les points. Au moindre doute, il ne dit que ce qui est réussi. */
(function () {
  'use strict';
  if (window.Ecriture) return;
  var ICI = (document.currentScript && document.currentScript.src || '').replace(/[^\/]*$/, ''), V = '?v=7';
  var CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var DOSSIER = (/(?:^|\/)(jeu-[\w-]+)\//.exec(location.pathname) || [])[1] || '';
  var NOMS = { fr: 'français', de: 'allemand', lb: 'luxembourgeois', en: 'anglais', es: 'espagnol', zh: 'chinois' };
  var VOIX = { fr: 'fr-FR', de: 'de-DE', lb: 'lb-LU', en: 'en-GB', es: 'es-ES', zh: 'zh-CN' };
  var css = document.createElement('link'); css.rel = 'stylesheet'; css.href = ICI + 'ecriture.css' + V; (document.head || document.documentElement).appendChild(css);

  // ---------- charger le reste, une seule fois, dans l'ordre ----------
  var charges = {};
  function script(url) {
    return charges[url] || (charges[url] = new Promise(function (ok, non) { var s = document.createElement('script'); s.src = url; s.onload = ok; s.onerror = function () { delete charges[url]; s.remove(); non(new Error(url)); }; document.head.appendChild(s); }));
  }
  function suite(l) { return l.reduce(function (p, x) { return p.then(function () { return x[0]() ? 0 : script(ICI + x[1]); }); }, Promise.resolve()); }
  function charge(langue, mot, question) {
    var l = [[function () { return window.Encre; }, 'encre.js' + V], [function () { return window.Cursive; }, 'cursive.js'], [function () { return window.Regard; }, 'regard.js'], [function () { return window.LettresEcrites; }, 'lettres.js' + V], [function () { return window.Juge; }, 'juge.js' + V], [function () { return window.Correction; }, 'correction.js' + V], [function () { return window.Maitre; }, 'maitre.js' + V]];
    if (question) l.push([function () { return window.Lecture; }, 'lire.js' + V]); if (langue !== 'zh') return suite(l);
    function tout() { return window.HANZI && (mot || '').split('').every(function (c) { return HANZI[c]; }); }
    return suite([l[0], l[1], l[3], l[5], l[6], [function () { return window.TraitsChinois && TraitsChinois.contour; }, 'chinois.js' + V], [function () { return window.Maitre.pinceau; }, 'pinceau.js' + V], [function () { return window.HANZI; }, '../jeu-chinois/donnees/caracteres.js'], [function () { return tout() || !/永/.test(mot); }, '../jeu-chinois/donnees/caracteres-pinceau.js'], [tout, '../jeu-chinois/donnees/caracteres-grands.js']])
      .then(function () { if (!tout()) throw new Error('caractère inconnu'); });
  }

  // ---------- le joueur, ce qu'on garde ----------
  function J() { try { return window.Joueurs && Joueurs.actif && Joueurs.actif() || null; } catch (e) { return null; } }
  function niveau() { try { return J() ? Joueurs.difficulte() : null; } catch (e) { return null; } }
  function lire(cle, sinon) { try { var x = JSON.parse(localStorage.getItem(cle)); return x && typeof x === 'object' ? x : sinon; } catch (e) { return sinon; } }
  // par Joueurs.ecrire : le jeu qui nous appelle ne doit pas prendre un mot écrit pour une de ses missions
  function ecrire(cle, v) { try { if (window.Joueurs && Joueurs.possible && Joueurs.ecrire) return Joueurs.ecrire(cle, v); localStorage.setItem(cle, JSON.stringify(v)); return true; } catch (e) { return false; } }
  var MOTS = 'cahier-ecriture-mots', PAGES = 'cahier-ecriture-pages', GARDEES = 60;
  function mots() { var m = lire(MOTS, {}); return Array.isArray(m) ? {} : m; }
  function pages() { var p = lire(PAGES, []); return Array.isArray(p) ? p.filter(function (x) { return x && typeof x.m === 'string' && Array.isArray(x.tr) && x.tr.length && x.tr.every(function (t) { return Array.isArray(t) && t.length >= 3 && t.every(isFinite); }); }) : []; }
  function jour(t) { var d = new Date(t || Date.now()); return d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2); }
  function range(page) {      // la première et la dernière fois de chaque mot : c'est là que l'on voit ses progrès
    var l = pages(), memes = l.filter(function (x) { return x.m === page.m && x.l === page.l && x.g === page.g; });
    if (memes.length > 1) l.splice(l.indexOf(memes[memes.length - 1]), 1);
    l.push(page); while (l.length > GARDEES) l.splice(1, 1);
    while (!ecrire(PAGES, l) && l.length > 4) l.splice(0, Math.ceil(l.length / 4));
  }
  function retient(o, r) {
    var m = mots(), k = o.langue + '|' + o.mot, a = Array.isArray(m[k]) ? m[k] : null, neuf = !a, j = J(), gagne = 0;
    m[k] = [a ? (a[0] | 0) + 1 : 1, Math.max(a ? a[1] | 0 : 0, r.etoiles), a ? a[2] : jour(), jour()]; ecrire(MOTS, m);
    if (neuf && j && DOSSIER && !o.sansPoints && Joueurs.recompenser) try {      // un mot nouveau bien écrit vaut un vrai effort ; le même mot ne paie qu'une fois, et dix mots par jour au plus
      var auj = new Date().toDateString(), n = Joueurs.compte(j.id).lignes.filter(function (l) { return l.q === 'jeu' && /^Écrit à la main/.test(l.m || '') && new Date(l.t).toDateString() === auj; }).length;
      if (n < 10) { var x = Joueurs.recompenser(j.id, DOSSIER, 'main:' + k, 'Écrit à la main : ' + o.mot, o.mot.length > 12 ? 3 : 2); gagne = x ? x.p : 0; }
    } catch (e) { /* les points ne gênent jamais l'écriture */ }
    return gagne;
  }

  // ---------- le maître : ce qu'il retient de chaque lettre, et ce que les parents ont corrigé (maitre.js, correction.js) ----------
  var LETTRES = 'cahier-ecriture-lettres', AVIS = 'cahier-ecriture-avis', derniere = null;
  function lettres() { var m = lire(LETTRES, {}); return Array.isArray(m) ? {} : m; }
  function avis() { var a = lire(AVIS, {}); return { vus: Array.isArray(a.vus) ? a.vus : [], tus: a.tus && typeof a.tus === 'object' && !Array.isArray(a.tus) ? a.tus : {} }; }
  function trie(R) { var t = avis().tus; if (R && R.defauts) R.defauts = R.defauts.filter(function (d) { return !t[d.code + '|' + d.ch]; }); return R; }      // « le maître s'est trompé » : il n'en reparle plus
  // par lettre : [combien de fois vue, les huit dernières fois : '' si elle tenait bien, sinon ce qui n'allait pas]
  function noteLettres(R, langue) {
    var m = lettres(), vu = {}; R.lettres.forEach(function (x) { if (!x.ch || !/\p{L}/u.test(x.ch)) return; var d = R.defauts.filter(function (y) { return y.rang === x.rang; })[0], c = d ? d.code : ''; vu[x.ch] = vu[x.ch] || c; });
    Object.keys(vu).forEach(function (ch) { var a = Array.isArray(m[ch]) && Array.isArray(m[ch][1]) ? m[ch] : [0, []]; m[ch] = [(a[0] | 0) + 1, a[1].concat([vu[ch]]).slice(-8)]; }); void langue; ecrire(LETTRES, m);
  }
  function plat(l) { return window.Correction.court(l, 9); }
  function noteAvis(R, o, tr, langue) {      // pour les parents : l'encre, le modèle et l'endroit, douze au plus, dans l'appareil seulement
    var d = R.defauts[0]; if (!d || !d.trace || !d.trace.length) return; var a = avis(), zh = langue === 'zh', l = R.lettres.filter(function (x) { return x.rang === d.rang; });
    a.vus.push({ d: jour(), m: o, l: langue, c: d.code, ch: d.ch, t: d.texte, tr: tr.map(function (t) { return window.Correction.court(t, zh ? 30 : 9); }), mo: (zh ? R.lettres : l).reduce(function (s, x) { return s.concat(x.modele.map(function (t) { return window.Correction.court(t, zh ? 40 : 12); })); }, []), ma: plat(d.trace), de: d.de && [Math.round(d.de.x), Math.round(d.de.y)], ve: d.vers && [Math.round(d.vers.x), Math.round(d.vers.y)] }); a.vus = a.vus.slice(-12); ecrire(AVIS, a);
  }
  // le calcul se fait à côté de la page (travail.js) dès que le doigt se lève ; sans cela, sur place, par petits bouts
  var aide = null, aideMorte = false, attendu = null, enCours = null, numero = 0;
  function travailleur() {
    if (aide || aideMorte || !window.Worker || !/^https?:/.test(location.protocol)) return aide; try { aide = new Worker(ICI + 'travail.js' + V); aide.onerror = function (e) { if (e && e.preventDefault) e.preventDefault(); aideMorte = true; aide = null; var c = enCours; enCours = null; attendu = null; if (c) c.fini(null); }; aide.onmessage = function (e) { var c = enCours; enCours = null; if (c && c.id === e.data.id) c.fini(e.data.rate ? null : e.data); if (attendu) { c = attendu; attendu = null; lance(c); } }; } catch (e) { aideMorte = true; aide = null; } return aide;
  }
  function lance(c) { enCours = c; aide.postMessage({ id: c.id, traits: c.traits, txt: c.txt, langue: c.langue, plume: c.plume }); }
  function promesse(txt) { var c = { txt: txt, fait: false, r: null, f: null, mort: false, suite: function (f) { if (c.fait) f(c.r); else c.f = f; }, fini: function (r) { if (c.fait) return; c.fait = true; c.r = r; if (c.f) c.f(r); } }; return c; }
  // sans Worker (vieil appareil, page ouverte sans serveur) : le même calcul ici, quinze millisecondes à la fois, et jamais pendant que l'enfant écrit
  function parBouts(txt, f, occupe) {
    var c = promesse(txt), b = window.Juge.doucement(f); (function tour() { var r; if (c.mort) return; if (occupe()) { setTimeout(tour, 60); return; } try { r = b(15); } catch (e) { r = { r: null }; } if (r) c.fini(r.r); else setTimeout(tour, 0); })(); return c;
  }
  function demandeCalcul(traits, txt, langue, plume) {      // rend { fait, r, suite(f) } ; un nouveau tracé remplace celui qui attendait
    if (!travailleur()) return null; var c = promesse(txt); c.id = ++numero; c.traits = traits; c.langue = langue; c.plume = plume; if (enCours) { if (attendu) attendu.fini(null); attendu = c; } else lance(c); return c;
  }

  // ---------- le son et la voix ----------
  var synth = window.speechSynthesis, sonIci = true, ctxA = null, parle = 0, disque = null;
  function boutonSon() { return [].filter.call(document.querySelectorAll('button[aria-label$=" le son"]'), function (b) { return !b.closest('.ecr'); })[0]; }
  function son() { var b = boutonSon(); return b ? !/^Remettre/.test(b.getAttribute('aria-label')) : sonIci; }
  function changeSon() { var b = boutonSon(); if (b) b.click(); sonIci = b ? son() : !sonIci; if (!son()) tais(); return son(); }
  function tais() { parle++; try { if (disque) disque.pause(); if (synth) synth.cancel(); } catch (e) { } }
  function voix(lg) { var l = [], v = VOIX[lg]; try { l = synth.getVoices() || []; } catch (e) { } l = l.filter(function (x) { return String(x.lang || '').toLowerCase().replace('_', '-').indexOf(lg) === 0 && !/hk|tw/i.test(x.lang); }); return l.filter(function (x) { return x.lang.replace('_', '-') === v; })[0] || l[0] || null; }
  function saitDire(lg) { if (!synth || !window.SpeechSynthesisUtterance) return false; if (lg === 'fr' && window.Langues && Langues.active) return true; var n = 0; try { n = (synth.getVoices() || []).length; } catch (e) { } return !n || !!voix(lg); }      // on ne fait pas lire de l'allemand par une voix française
  function dis(l) {      // l : [[texte, langue, enregistrement], …] ; l'un après l'autre
    tais(); if (!son() || document.hidden) return; var moi = parle, i = 0;
    (function suivant() {
      if (moi !== parle || i >= l.length) return; var x = l[i++], passe = false, garde; function apres() { if (passe) return; passe = true; clearTimeout(garde); suivant(); }
      if (x[2]) { try { disque = disque || new Audio(); disque.src = x[2]; disque.onended = apres; disque.onerror = function () { x = [x[0], x[1]]; i--; l[i] = x; apres(); }; garde = setTimeout(apres, 12000); var p = disque.play(); if (p) p.catch(apres); } catch (e) { apres(); } return; }
      if (!x[0] || !saitDire(x[1])) return suivant();
      try { var u = new SpeechSynthesisUtterance(x[0]), v = voix(x[1]); u.lang = VOIX[x[1]]; if (v) u.voice = v; u.rate = x[1] === 'fr' ? 0.92 : 0.8; u.onend = u.onerror = apres; garde = setTimeout(apres, 2500 + x[0].length * 130); synth.speak(u); } catch (e) { apres(); }
    })();
  }
  function audio() { try { var A = window.AudioContext || window.webkitAudioContext; ctxA = ctxA || (A && new A()); if (ctxA && ctxA.state === 'suspended') ctxA.resume(); } catch (e) { } }
  function note(f, t, d, v) { if (!ctxA || !son()) return; try { var o = ctxA.createOscillator(), g = ctxA.createGain(), a = ctxA.currentTime + t; o.type = 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(0.0001, a); g.gain.exponentialRampToValueAtTime(v, a + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, a + d); o.connect(g); g.connect(ctxA.destination); o.start(a); o.stop(a + d + 0.05); } catch (e) { } }
  function fete() { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.45, 0.14); }); }
  function doux() { note(392, 0, 0.2, 0.08); note(349, 0.12, 0.25, 0.07); }

  // ---------- petits dessins ----------
  var P = {
    fermer: '<path d="M6 6l12 12M18 6L6 18"/>', retour: '<path d="M14 5l-7 7 7 7"/>', clavier: '<path d="M3 6h18v12H3zM7 10h.01M11 10h.01M15 10h.01M18 10h.01M8 14h8"/>', cartes: '<path d="M4 7h9v13H4zM8 7V4h12v13h-7"/>', son: '<path class="plein" d="M4 9v6h4l5 4V5L8 9z"/><path class="ondes" d="M16 8.5a5 5 0 0 1 0 7M18.5 6a8.5 8.5 0 0 1 0 12"/><path class="croix" d="M16 9l6 6M22 9l-6 6"/>',
    ecoute: '<path d="M4 5h16v11h-8l-5 4v-4H4z"/><path d="M8.5 10.5h.01M12 10.5h.01M15.5 10.5h.01" stroke-width="3"/>', montre: '<path d="M2 12s4-7 10-7 10 7 10 7-4 7-10 7S2 12 2 12z"/><circle class="plein" cx="12" cy="12" r="3"/>',
    annule: '<path d="M9 7L4 12l5 5M4 12h10a5 5 0 0 1 0 10h-2"/>', efface: '<path d="M8 19h11M5 15l8.5-9.5a2 2 0 0 1 3 0l2.500 2.500a2 2 0 0 1 0 3L12 19H8z"/>', ok: '<path d="M4 13l5 5L20 6"/>', crayon: '<path d="M4 20l1-5L16 4l4 4L9 19zM14 6l4 4"/>', ensemble: '<path d="M4 19c5 0 4-13 8-13s2 13 7 13" opacity=".45" stroke-width="5"/><path d="M4 19c5 0 4-13 8-13s2 13 7 13"/>', loupe: '<circle cx="10.5" cy="10.5" r="6"/><path d="M15 15l5 5"/>', suite: '<path d="M5 12h14M13 6l6 6-6 6"/>', refaire: '<path d="M20 12a8 8 0 1 1-2.500-5.800M20 3v5h-5"/>'
  };
  function ico(n) { return '<svg viewBox="0 0 24 24" aria-hidden="true">' + P[n] + '</svg>'; }
  function d(pts) { return 'M' + pts.map(function (p) { return p.x.toFixed(1) + ' ' + p.y.toFixed(1); }).join('L') + (pts.length < 2 ? 'l.1 0' : ''); }
  function ech(t) { return String(t == null ? '' : t).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }); }
  function image(x) { return !x ? '' : /^\s*</.test(x) ? x : '<img alt="" src="' + ech(x) + '">'; }
  function modele(txt, style, cls) {
    var m = window.LettresEcrites.pose(txt, style), h = Math.min(m.haut, -130) - 20, b = Math.max(m.bas, 12) + 20, l = m.l + 40;
    return '<svg class="' + (cls || '') + '" viewBox="-20 ' + h.toFixed(0) + ' ' + l.toFixed(0) + ' ' + (b - h).toFixed(0) + '" style="aspect-ratio:' + l.toFixed(0) + '/' + (b - h).toFixed(0) + '" role="img" aria-label="' + ech(txt) + '"><path class="lg" d="M-20 0H' + l + 'M-20 -100H' + l + '"/>' + m.traits.map(function (t) { return '<path pathLength="1" d="' + d(t.pts) + '"/>'; }).join('') + '</svg>';
  }

  // ---------- ce qu'on dit : une phrase courte pour les petits, un peu plus pour ceux qui lisent ----------
  var COURT = { petit: 'Écris plus grand !', grand: 'Un peu plus petit !', doute: 'Écris-le encore, tout doucement.', sens: 'Dans l’autre sens !', forme: 'Regarde bien, et refais-le.', manque: 'Il manque une lettre.', autre: 'Regarde cette lettre, et refais-la.', lettre: 'Refais cette lettre.',
    marque: 'Regarde bien, tout en haut.', trop: 'Il y a un trait en trop.', ouvert: 'Ferme bien le rond.', haut: 'Plus haut, celle-là !', bas: 'Moins haut, celle-là !', ligne: 'Pose-la sur la ligne.', jambe: 'Descends plus bas.', espace: 'Laisse un petit blanc.', loin: 'Plus près !', taille: 'Toutes de la même taille.', pente: 'Bien droites, tes lettres.', ordre: 'Regarde par où commencer.' };
  var ENCRES = [['#1f2f9c', 'bleue'], ['#1c1a1a', 'noire'], ['#c0392b', 'rouge'], ['#1f7a4e', 'verte'], ['#7b3fa0', 'violette'], ['#b9820f', 'dorée']];
  var PLUMIER = [['large', 'Plume large'], ['pointue', 'Plume pointue'], ['pinceau', 'Pinceau'], ['feutre', 'Feutre']];
  var BRAVO = ['C’est bien écrit !', 'Bravo, on lit très bien !', 'Quelle belle écriture !'];

  // les points gagnés juste avant d'ouvrir la case : on les montre après, le temps de les lire
  function montreBulle() { var m = document.getElementById('joueurs-mot'); if (!m || !m.hidden) return; m.hidden = false; setTimeout(function () { m.hidden = true; }, 2600); }

  // ---------- la case d'écriture ----------
  var ouverte = null;
  function demande(o) {
    o = Object.assign({}, typeof o === 'string' ? { mot: o } : o); o.mot = String(o.mot || '').normalize('NFC').replace(/\s+/g, ' ').trim(); o.langue = NOMS[o.langue] ? o.langue : 'fr';
    if (!o.mot || ouverte) return Promise.resolve({ bien: false, passe: true, indisponible: true, etoiles: 0, essais: 0, conseil: '', traits: [] });
    ouverte = {}; tais(); audio();
    return new Promise(function (fini) {
      var rendu = false; function rend(r) { if (rendu) return; rendu = true; ouverte = null; fini(r); }
      charge(o.langue, o.mot, o.question).then(function () { ouvre(o, rend); }).catch(function () { rend({ bien: false, passe: true, indisponible: true, etoiles: 0, essais: 0, conseil: '', traits: [] }); });
    });
  }

  function ouvre(o, rend) {
    var zh = o.langue === 'zh', L = window.LettresEcrites, E = window.Encre, n = niveau(), petit = o.petit !== undefined ? !!o.petit : n !== null && n < 6, bavard = n === null || n >= 7;
    var question = o.question || null; if (question) o.cache = true;
    var reglages = lire('cahier-ecriture', {}), gauche = reglages.main === 'g', dedans = o.dans, avantFocus = document.activeElement, geles = [];
    var style = o.style || (o.langue === 'de' || o.langue === 'en' ? 'script' : 'lie'), plume = o.plume || (zh ? 'pinceau' : petit ? 'feutre' : 'plume'), couleur = o.couleur || '#1f2f9c';
    if (!zh && style !== 'script' && !L.sait(o.mot, style)) style = o.style = 'script';      // un signe sans forme attachée (&)
    var B = document.createElement('div'); B.className = 'ecr' + (dedans ? '' : ' ecr-plein') + (petit ? ' ecr-petit' : '') + (zh ? ' ecr-zh' : '') + (question ? ' ecr-question' : ''); B.dataset.main = gauche ? 'g' : 'd';
    if (!dedans) { B.setAttribute('role', 'dialog'); B.setAttribute('aria-modal', 'true'); B.setAttribute('aria-label', 'Vas-y, écris !'); }
    function bouton(cls, ic, txt, aria) { return '<button type="button" class="ecr-b ' + cls + '"' + (aria ? ' aria-label="' + aria + '"' : '') + '>' + ico(ic) + (txt ? '<span>' + txt + '</span>' : '') + '</button>'; }
    B.innerHTML = '<div class="ecr-haut">' + (question ? bouton('ecr-tard', 'retour', 'La question', 'Revenir à la question') : bouton('ecr-tard', 'fermer', 'Plus tard')) + '<div class="ecr-quoi">' + (o.image ? '<span class="ecr-image">' + image(o.image) + '</span>' : '') + '<span class="ecr-modele"></span><span class="ecr-sens"></span></div>' + bouton('ecr-ecoute', 'ecoute', '', 'Réécouter') + bouton('ecr-son', 'son', '', 'Couper le son') + '</div>'
      + '<div class="ecr-page"><canvas class="ecr-fond" aria-hidden="true"></canvas><div class="ecr-decor" aria-hidden="true"></div><canvas class="ecr-encre" role="img" aria-label="La ligne où écrire, au doigt ou au stylet"></canvas><svg class="ecr-dessus" aria-hidden="true"></svg></div>'
      + '<div class="ecr-conseil" role="status"><span class="ecr-lettre" aria-hidden="true"></span><p></p></div>'
      + (o.libre ? '<div class="ecr-palette" role="group" aria-label="La couleur de l’encre">' + ENCRES.map(function (c) { return '<button type="button" class="ecr-couleur" data-c="' + c[0] + '" aria-label="Encre ' + c[1] + '" style="--c:' + c[0] + '"></button>'; }).join('') + '</div>' : '')
      + '<div class="ecr-outils">' + (question ? bouton('ecr-clavier', /clavier/.test(question.autre || 'clavier') ? 'clavier' : 'cartes', ech(question.autre || 'Au clavier')) : bouton('ecr-montre', 'montre', 'Montre-moi')) + (zh && !o.libre ? '' : bouton('ecr-annule', 'annule', 'Un trait en moins')) + bouton('ecr-efface', 'efface', 'Effacer') + (zh || o.style || o.libre || question ? '' : '<button type="button" class="ecr-b ecr-style"><b></b><span></span></button>') + (o.libre && !zh ? bouton('ecr-plume', 'crayon', 'x') : '') + (o.libre ? bouton('ecr-avec', 'ensemble', 'Regarde avec moi') : '') + bouton('ecr-place', 'crayon', 'Refaire ici') + bouton('ecr-voir', 'loupe', 'Tout voir') + bouton('ecr-ok ecr-fort', 'ok', 'C’est écrit !') + bouton('ecr-suite ecr-fort', 'suite', 'Continuer') + '</div>';
    var $ = function (c) { return B.querySelector('.ecr-' + c); }, page = $('page'), fond = $('fond'), toile = $('encre'), dessus = $('dessus'), c2 = toile.getContext('2d', { desynchronized: true }) || toile.getContext('2d'), cf = fond.getContext('2d'), G = { k: 1, ox: 0, oy: 0, w: 0, h: 0, gros: 5 };
    var lignes = [], li = 0, traits = [], tout = [], course = null, essais = 0, doutes = 0, ratees = 0, verdict = null, guide = (petit || o.libre) && !o.cache, demo = 0, fini = false, dernierStylet = -1e9, dernierCode = '', R = null, choix = 0, tousVus = false, at = null, vers = 0, calcul = null, prevu = 0, zhFaits = [], etoiles = 3, faux = 0, bien = true, dit = [], minute = 0, lisible = true, regardLibre = null, avantTout = null, bulle = document.getElementById('joueurs-mot');      // regardLibre : ce que le maître a vu d'une page libre, montré seulement s'il le demande ; avantTout : le caractère d'avant, quand il le refait en entier
    var ci = 0, H = null, reponse = null, ti = 0, malT = 0, nTraces = 0;      // le chinois : caractère, géométrie, trait attendu, erreurs sur ce trait
    bulle = !!bulle && !bulle.hidden; document.documentElement.classList.add('ecr-ecrit');      // le petit mot des points attend que la page soit finie : il ne se pose jamais sur l'encre
    (dedans || document.body).appendChild(B);
    if (!dedans) { [].forEach.call(document.body.children, function (x) { if (x !== B && !x.inert && !/^(SCRIPT|STYLE|LINK)$/.test(x.tagName) && x.id !== 'joueurs-mot') { x.inert = true; geles.push(x); } }); document.documentElement.classList.add('ecr-ouverte'); }

    // les lignes : une phrase se coupe là où elle ne tient plus
    function coupe() {
      if (zh) return o.mot.split(''); if (question) return [o.mot];
      var place = Math.max(560, (page.clientWidth - 24) / (petit ? 0.42 : 0.3) - 60), l = [], m = o.mot.split(' ');
      m.forEach(function (x) { var y = l.length ? l[l.length - 1] + ' ' + x : x; if (l.length && L.pose(y, style).l * 1.12 <= place) l[l.length - 1] = y; else l.push(x); }); return l;
    }
    function mesure() {
      var w = page.clientWidth, h = page.clientHeight, r = Math.min(3, window.devicePixelRatio || 1); if (!w || !h) return; G.w = w; G.h = h;
      [toile, fond].forEach(function (c) { c.width = Math.round(w * r); c.height = Math.round(h * r); c.getContext('2d').setTransform(r, 0, 0, r, 0, 0); }); dessus.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
      if (at && !zh) {      // l'atelier : à gauche sa lettre d'avant, à droite la place pour la refaire
        var bl = at.boite, lp = L.pose(at.mot, at.style), ph = at.style === 'lie' && /[bdfhklt]/i.test(L.base(at.mot[0]) + (at.mot[1] ? L.base(at.mot[1]) : '')) ? 320 : 235, pb = /[gjpqyzf]/i.test(at.mot) && at.style === 'lie' ? 215 : /[gjpqy]/i.test(at.mot) ? 125 : 60, y0 = Math.min(-ph, bl.y0 - 25), y1 = Math.max(pb, bl.y1 + 25), lg = Math.max(bl.x1 - bl.x0, lp.l * 1.15, 120) + 50;
        G.k = Math.max(0.2, Math.min((w / 2 - 14) / lg, (h - 34) / (y1 - y0), 1.7)); G.oy = Math.round(24 + (h - 24 - (y1 - y0) * G.k) / 2 - y0 * G.k); G.ox = Math.round(w * 0.75 - lp.l * G.k / 2); G.og = Math.round(w * 0.25 - (bl.x0 + bl.x1) / 2 * G.k); G.gros = Math.max(3.2, Math.min(12, at.gros * G.k)); return;
      }
      if (zh) { var c = Math.min(w, h) - 16; G.k = c / 1024; G.ox = (w - c) / 2; G.oy = (h - c) / 2; G.c = c; G.gros = Math.max(5, c * 0.022); return; }
      if (o.decor) {      // la lettrine : une seule grande lettre, au milieu de son cadre
        var q = Math.min(w, h) - 10, u = L.pose(lignes[li], style), hu = u.bas - u.haut; G.dec = q; G.k = Math.min(q * 0.52 / hu, q * 0.56 / u.l); G.ox = w / 2 - u.l * G.k / 2; G.oy = h / 2 - (u.haut + u.bas) / 2 * G.k; G.gros = q * 0.021;
        var z = $('decor'); z.style.cssText = 'left:' + (w - q) / 2 + 'px;top:' + (h - q) / 2 + 'px;width:' + q + 'px;height:' + q + 'px'; if (!z.firstChild) z.innerHTML = '<svg viewBox="0 0 400 400">' + o.decor.svg + '</svg>'; return;
      }
      var m = L.pose(lignes[li], style), haut = style === 'lie' ? 330 : 240, bas = style === 'lie' ? 225 : 130;
      G.k = Math.max(0.2, Math.min((w - 24) / (m.l * (question ? 1.4 : 1.16) + (question ? 260 : 90)), (h - 12) / (haut + bas), o.libre ? 1.2 : petit ? 1 : 0.8)); G.oy = Math.round((h - (haut + bas) * G.k) / 2 + haut * G.k);
      G.ox = Math.max(14, Math.min(w * 0.08, (w - m.l * G.k) / 2)); if (guide || o.libre) G.ox = Math.max(14, (w - m.l * G.k) / 2); G.gros = Math.max(3.2, Math.min(9, 9.5 * G.k)) * (o.libre ? 1.25 : 1);
    }
    function reglure() {      // les lignes du pays : grands carreaux en français, lignes d'écolier ailleurs, carré en croix pour le chinois
      var w = G.w, h = G.h, y, k = G.k, j; cf.clearRect(0, 0, w, h); cf.lineCap = 'butt';
      function l(x0, y0, x1, y1, c, e, t) { cf.strokeStyle = c; cf.lineWidth = e; cf.setLineDash(t || []); cf.beginPath(); cf.moveTo(x0, y0); cf.lineTo(x1, y1); cf.stroke(); }
      if (zh) { var a = G.ox, b = G.oy, c = G.c; l(a, b + c / 2, a + c, b + c / 2, '#eab3a2', 1.5, [7, 7]); l(a + c / 2, b, a + c / 2, b + c, '#eab3a2', 1.5, [7, 7]); l(a, b, a + c, b + c, '#f3d3c6', 1.2, [5, 9]); l(a + c, b, a, b + c, '#f3d3c6', 1.2, [5, 9]); cf.setLineDash([]); cf.strokeStyle = '#cf5a43'; cf.lineWidth = 3; cf.strokeRect(a, b, c, c); if (o.libre && !at && !R && !verdict && !o.cache && H) { cf.save(); cf.translate(a, b + 900 * k); cf.scale(k, -k); cf.fillStyle = '#e4e0d6'; H.traits.forEach(function (t) { cf.fill(new Path2D(t)); }); cf.restore(); } return; }      /* le modèle pâle, sous l'encre */
      if (o.decor && !at) { modelePale(); return; }
      if (at) { cf.fillStyle = 'rgba(207,230,218,.35)'; cf.fillRect(0, 0, w / 2, h); }
      if ((at ? at.style : style) === 'lie') {
        for (y = G.oy - Math.ceil(G.oy / (100 * k)) * 100 * k, j = Math.round((y - G.oy) / (100 * k)); y < h; y += 100 * k, j++) l(0, y, w, y, j % 4 === 0 ? '#7f8ce0' : '#ccd3f6', j % 4 === 0 ? 1.8 : 1);
        for (y = G.ox - 14 + 400 * k; y < w; y += 400 * k) l(y, 0, y, h, '#dfe3fa', 1);
      } else { l(0, G.oy - 200 * k, w, G.oy - 200 * k, '#ccd3f6', 1.2); l(0, G.oy + 100 * k, w, G.oy + 100 * k, '#ccd3f6', 1.2); }
      if (!o.libre) { cf.fillStyle = 'rgba(246,196,83,.16)'; cf.fillRect(0, G.oy - 100 * k, w, 100 * k); }
      l(0, G.oy - 100 * k, w, G.oy - 100 * k, '#aab4ee', 1.4, style === 'lie' ? [] : [8, 7]); l(0, G.oy, w, G.oy, '#5f6fd6', 2.4);
      if (at) { l(w / 2, 10, w / 2, h - 10, '#9aa6dc', 2, [3, 9]); cf.setLineDash([]); at.encre.forEach(function (t) { E.trait(cf, t, { plume: plume, couleur: couleur, gros: G.gros, k: G.k, ox: G.og, oy: G.oy }); }); cf.fillStyle = '#4a5174'; cf.font = '700 15px "Baloo 2", Nunito, system-ui, sans-serif'; cf.textAlign = 'center'; cf.fillText('Avant', w / 4, 19); cf.fillText(verdict ? 'Maintenant' : 'À toi, ici', w * 0.75, 19); if (!petit || verdict) return; cf.lineCap = cf.lineJoin = 'round'; cf.strokeStyle = 'rgba(60,72,130,.16)'; cf.lineWidth = Math.max(5, 15 * G.k); trace(cf, L.pose(at.mot, at.style).traits.map(function (t) { return t.pts; })); return; }
      if (guide && !o.cache && !(R && verdict)) modelePale();      /* le modèle posé par le maître remplace le modèle pâle */
    }
    function modelePale() {
      var l = L.pose(lignes[li], style).traits.map(function (t) { return t.pts; }), c = cf; c.setLineDash([]);
      if (o.libre) {      // tracé avec la plume choisie : on voit d'avance où viennent les pleins et les déliés
        if (o.decor) { c = $('fond').getContext('2d'); c.clearRect(0, 0, G.w, G.h); dessus.querySelectorAll('.ecr-pale').forEach(function (x) { x.remove(); }); dessus.insertAdjacentHTML('afterbegin', l.map(function (t) { return '<path class="ecr-pale" d="' + d(t.map(function (p) { return { x: G.ox + p.x * G.k, y: G.oy + p.y * G.k }; })) + '" stroke-width="' + G.gros * 2.4 + '"/>'; }).join('')); return; }
        l.forEach(function (t) { E.trait(c, E.profil(t, plume, G.k), { plume: plume, couleur: '#d9dcf0', gros: G.gros, k: G.k, ox: G.ox, oy: G.oy }); }); return;
      }
      c.lineCap = c.lineJoin = 'round'; c.strokeStyle = 'rgba(60,72,130,.2)'; c.lineWidth = Math.max(5, 15 * G.k); trace(c, l);
    }
    function trace(c, l) { l.forEach(function (t) { c.beginPath(); t.forEach(function (p, i) { var x = G.ox + p.x * G.k, y = G.oy + p.y * G.k; if (i) c.lineTo(x, y); else c.moveTo(x, y); }); if (t.length < 2) c.lineTo(G.ox + t[0].x * G.k + 0.1, G.oy + t[0].y * G.k); c.stroke(); }); }
    function encre() { c2.clearRect(0, 0, G.w, G.h); traits.forEach(function (t) { E.trait(c2, t, { plume: plume, couleur: couleur, gros: G.gros, k: G.k, ox: G.ox, oy: G.oy }); }); }
    function redessine() { mesure(); if (zh) geometrie(); reglure(); encre(); marques(); if (zh) indice(); }
    function marques() { [].forEach.call(dessus.querySelectorAll(':not(.ecr-pale)'), function (x) { x.remove(); }); if (at && !zh) { montreAtelier(); return; } if (R && R.sait) { montreMaitre(false); return; } if (verdict && verdict.conseil && verdict.conseil.boite && !zh) entoure(verdict.conseil); }

    // ---------- « Regarde avec moi » : le modèle posé sur l'encre, l'endroit, la flèche ----------
    function defaut() { return R && R.defauts[choix] || null; }
    function montreMaitre(anime) {
      var l = tousVus ? R.defauts.slice(0, 5) : defaut() ? [defaut()] : [], V = { k: G.k, ox: G.ox, oy: G.oy, w: G.w, h: G.h, gros: G.gros }; dessus.insertAdjacentHTML('beforeend', '<g class="ecr-maitre">' + window.Correction.pose(R, V, { defauts: l, choisi: tousVus ? choix : 0, numeros: tousVus && l.length > 1, anime: anime && !CALME, plume: o.libre && !zh ? plume : '' }) + '</g>');
    }
    function phraseMaitre() {      // ce qui est réussi d'abord, puis une seule chose, au bon endroit
      var x = defaut(), b = R.bien[0]; if (tousVus) return x ? (petit ? x.court : x.texte) : ''; if (!R.sait) return petit ? R.court : R.phrase; if (petit) return x ? (b ? b.court : 'On te lit bien !') + ' ' + x.court : R.court; return R.phrase;
    }
    function dire1(t) { return t.replace(/«|»/g, ''); }
    // calculé à côté pendant qu'il lève le doigt ; sinon, ici
    function prepare() { vers++; if (calcul) calcul.mort = true; calcul = null; clearTimeout(prevu); if (zh || !traits.length || at && at.zh) return; var v = vers; prevu = setTimeout(function () { if (fini || v !== vers || !traits.length || calcul) return; calcule(at ? at.mot : question ? (question.bons || [o.mot])[0] : lignes[li]); }, 90); }
    function calcule(txt) { calcul = demandeCalcul(o.libre ? traits.slice() : traits.map(pts), txt, o.langue, o.libre ? plume : '') || ici1(txt); calcul.vers = vers; return calcul; }
    function ici1(txt) { var t = traits.slice(), pl = plume; return parBouts(txt, function () { return surPlace(t, txt, pl); }, function () { return !!course; }); }
    function surPlace(t, txt, pl) { var p = t.map(pts), v = window.Juge.mot(p, txt, { langue: o.langue, detail: true }); return { v: v, R: o.libre ? window.Maitre.calligraphie(t, txt, { plume: pl, langue: o.langue, verdict: v }) : window.Maitre.regarde(p, txt, { langue: o.langue, verdict: v }) }; }
    function obtiens(txt, f) {      // f({ v, R }) dès que c'est prêt ; si le calcul d'à côté tarde trop, on le refait ici, par petits bouts : l'écran répond toujours
      var c = calcul && calcul.vers === vers && calcul.txt === txt ? calcul : calcule(txt), rendu = false, seul = false;
      function donne(r) { if (rendu || fini) return; if (!r && !seul) { seul = true; ici1(txt).suite(donne); return; } rendu = true; f(r || { v: { avis: 'doute', conseil: null, etoiles: 0 }, R: null }); }
      c.suite(donne); setTimeout(function () { if (!rendu && !seul && aide) donne(null); }, 2500);
    }

    // le conseil se montre sur l'encre : un trait de crayon rouge autour de l'endroit, et une flèche s'il faut monter ou descendre
    function entoure(c) {
      var b = c.boite, x0 = G.ox + b.x0 * G.k - 9, x1 = G.ox + b.x1 * G.k + 9, y0 = G.oy + b.y0 * G.k - 9, y1 = G.oy + b.y1 * G.k + 9; x0 = Math.max(4, x0); x1 = Math.min(G.w - 4, x1); y0 = Math.max(4, y0); y1 = Math.min(G.h - 4, y1); if (x1 - x0 < 26) { x0 -= 13; x1 += 13; } if (y1 - y0 < 26) { y0 -= 13; y1 += 13; }
      var cx = (x0 + x1) / 2, cy = (y0 + y1) / 2, rx = (x1 - x0) / 2 * 1.12, ry = (y1 - y0) / 2 * 1.08, s = '', i, a; for (i = 0; i <= 40; i++) { a = -2 + i / 40 * 6.75; s += (i ? 'L' : 'M') + (cx + rx * (1 + 0.004 * i) * Math.cos(a)).toFixed(1) + ' ' + (cy + ry * (1 + 0.003 * i) * Math.sin(a)).toFixed(1); }
      var f = { haut: -1, jambe: 1, bas: 1 }[c.code], h = '<path class="ecr-rond' + (verdict.avis === 'presque' ? ' ecr-tendre' : '') + '" pathLength="1" d="' + s + '"/>';
      if (f) { var fx = Math.min(G.w - 14, cx + rx + 12), ya = cy - f * 16, yb = cy + f * 20; h += '<path class="ecr-fleche" d="M' + fx + ' ' + ya + 'V' + yb + 'm-8 ' + (-f * 9) + 'l8 ' + (f * 9) + 'l8 ' + (-f * 9) + '"/>'; } dessus.insertAdjacentHTML('beforeend', h);
    }

    // ---------- ce qui change à l'écran ----------
    function boutons() {
      var v = verdict, ok = v && (v.avis === 'bien' || v.avis === 'presque'), peut = ok || ratees >= 3 || doutes >= 2;
      if ($('ok')) { $('ok').hidden = !!ok || zh && !o.libre; $('ok').disabled = !traits.length || !!v; } $('suite').hidden = question ? true : zh && !o.libre ? !v : !peut; $('suite').classList.toggle('ecr-clair', !ok); if ($('annule')) { $('annule').disabled = !traits.length; $('annule').hidden = !!ok; }
      $('efface').disabled = !traits.length; $('efface').querySelector('span').textContent = ok ? 'Le refaire' : 'Effacer'; if ($('montre')) $('montre').hidden = !!ok; if ($('clavier')) $('clavier').classList.toggle('ecr-fort', doutes >= 2); if ($('plume')) { $('plume').hidden = !!ok; $('plume').querySelector('span').textContent = PLUMIER.filter(function (p) { return p[0] === plume; }).concat([PLUMIER[3]])[0][1]; } [].forEach.call(B.querySelectorAll('.ecr-couleur'), function (x) { x.setAttribute('aria-pressed', String(x.dataset.c === couleur)); });
      if ($('style')) { $('style').hidden = !!ok; $('style').querySelector('b').textContent = style === 'script' ? 'abc' : 'ab'; $('style').querySelector('b').className = style === 'script' ? 'ecr-scr' : 'ecr-att'; $('style').querySelector('span').textContent = style === 'script' ? 'En script' : 'En attaché'; $('style').setAttribute('aria-label', style === 'script' ? 'Écrire en attaché' : 'Écrire en script'); }
      var x = ok && defaut(), refait = x && x.trace && x.trace.length && (x.tout && zh && o.libre || x.rang >= 0) && (zh || !!R.lettres.filter(function (y) { return y.rang === x.rang; })[0]); if ($('avec')) $('avec').hidden = !ok || !!R || !!at; $('place').hidden = !refait || !!at; $('place').querySelector('span').textContent = x && x.rang < 0 ? 'Le refaire en entier' : x && x.tout ? 'Refaire dans l’ordre' : 'Refaire ici'; if (refait && x.tout && !at) $('efface').hidden = true; else $('efface').hidden = false; $('voir').hidden = !ok || !R || R.defauts.length < 2 || !!at; $('voir').querySelector('span').textContent = tousVus ? 'Le suivant' : 'Tout voir';
      if (at) { if ($('ok')) { $('ok').hidden = !!verdict || zh; $('ok').disabled = !traits.length; } $('suite').hidden = false; $('suite').classList.toggle('ecr-clair', !verdict); if ($('style')) $('style').hidden = true; if ($('plume')) $('plume').hidden = true; if ($('montre')) $('montre').hidden = false; if ($('annule')) { $('annule').hidden = !!verdict; } $('efface').querySelector('span').textContent = verdict ? 'Encore' : 'Effacer'; }
      B.classList.toggle('ecr-bravo', !!ok);
    }
    function haut() {
      $('sens').innerHTML = (o.pinyin ? '<i lang="zh-Latn">' + ech(o.pinyin) + '</i> ' : '') + ech(question ? question.consigne : o.cache ? 'Écoute, puis écris le mot' : o.sens || '') + (lignes.length > 1 && !zh ? ' <em>ligne ' + (li + 1) + ' sur ' + lignes.length + '</em>' : ''); $('sens').hidden = !$('sens').textContent.trim();
      if (at && !zh) { $('sens').innerHTML = 'Refais juste ici'; $('sens').hidden = false; $('modele').innerHTML = modele(at.mot, at.style); $('modele').hidden = false; return; } $('modele').innerHTML = zh ? lignes.map(function (c, i) { return '<b lang="zh" class="' + (i === ci ? 'ici' : '') + '">' + c + '</b>'; }).join('') : o.cache ? '' : modele(lignes[li], style); $('modele').hidden = !$('modele').innerHTML;
    }
    function conseil(txt, ch, cls) {
      var c = $('conseil'), pal = $('palette'); if (pal) { pal.hidden = !!txt; c.hidden = !txt; } c.className = 'ecr-conseil' + (txt ? '' : ' ecr-attend') + (cls ? ' ' + cls : ''); c.querySelector('p').textContent = txt || (question ? 'Écris ta réponse sur la grosse ligne.' : petit ? 'À toi !' : zh ? 'Écris dans le carré, au doigt ou au stylet.' : 'Écris sur la grosse ligne, au doigt ou au stylet.');      // toujours là : la page ne bouge jamais sous la main
      $('lettre').className = 'ecr-lettre'; $('lettre').innerHTML = txt && ch && !zh && L.connu(ch) && ch !== ' ' ? modele(ch, style, 'ecr-vif') : ''; $('lettre').hidden = !$('lettre').innerHTML;
    }
    function motDit() { return question ? [question.voix || question.consigne, 'fr'] : lignes.length > 1 && !zh || !o.audio ? [lignes.length > 1 && !zh && verdict ? lignes[li] : o.mot, o.langue] : [o.mot, o.langue, o.audio]; }
    function direTout(l) { dit = l; dis(l); }
    function majSon() { var s = son(); $('son').setAttribute('aria-label', s ? 'Couper le son' : 'Remettre le son'); $('son').setAttribute('aria-pressed', String(!s)); $('ecoute').hidden = !s || !synth; }

    // ---------- le geste montré ----------
    function stop() { if (demo) cancelAnimationFrame(demo); demo = 0; clearTimeout(minute); var x = dessus.querySelector('.ecr-demo'); if (x) x.remove(); B.classList.remove('ecr-montre-en-cours'); }
    // le geste au ralenti. En calligraphie, l'encre pousse sous la plume : le bec large garde son angle, le bec pointu s'ouvre quand on appuie, le pinceau se tient droit et s'écrase
    function montre() {
      stop(); var ox = at && !zh ? G.og : G.ox, beau = o.libre || zh, V = { k: G.k, ox: ox, oy: G.oy }, rg = at ? at.d.rang : 0, l = at ? at.geste : zh ? (o.libre ? H.med : [H.med[Math.min(ti, H.n - 1)]]).map(function (m) { return m.map(function (p) { return { x: p[0], y: p[1] }; }); }) : L.pose(lignes[li], style).traits.map(function (t) { return t.pts; }), g = document.createElementNS('http://www.w3.org/2000/svg', 'g'), tot = 0, h = '', outil = zh ? 'pinceau' : beau ? plume : '';
      var S = l.map(function (t, i) {      // chaque trait : sa longueur, et ce qu'il y a sous la plume à chaque endroit
        var x = { s: 0, m: [] }, r; if (beau && !zh) { r = E.ruban(E.profil(t, plume, G.k), plume, G.gros, V); x.m = r; h += '<path class="ecr-pousse" d=""/>'; }
        else {
          var c = zh ? at ? at.R.lettres[rg].contour : H.traits[o.libre ? i : Math.min(ti, H.n - 1)] : '', z = zh && at && at.R.echelle || { k: 1, x: 0, y: 0 }, P = t.map(function (p) { return { x: ox + p.x * G.k, y: G.oy + p.y * G.k }; }), w = c && window.TraitsChinois.largeurs(window.TraitsChinois.contour(c), t.map(function (p) { return [(p.x - z.x) / z.k, (p.y - z.y) / z.k]; }), 24), s = 0;
          if (c) { h += '<clipPath id="ecr-c' + i + '">' + window.Correction.contour(c, z, V) + '</clipPath><g clip-path="url(#ecr-c' + i + ')">'; P = window.TraitsChinois.reech(P.map(function (p) { return [p.x, p.y]; }), 24).map(function (p) { return { x: p[0], y: p[1] }; }); }
          h += '<path class="ecr-tire" pathLength="1" stroke-dasharray="1.01 2" stroke-dashoffset="1.01" stroke-width="' + Math.max(5, (c ? 190 * z.k : zh ? 30 : 13) * G.k) + '" d="' + d(P) + '"/>' + (c ? '</g>' : ''); P.forEach(function (p, j) { if (j) s += Math.hypot(p.x - P[j - 1].x, p.y - P[j - 1].y); x.m.push({ x: p.x, y: p.y, s: s, w: w ? w[j] * z.k * G.k : 0 }); });
        } x.s = Math.max(60 * G.k, x.m[x.m.length - 1].s) / G.k; tot += x.s; return x;
      });
      g.setAttribute('class', 'ecr-demo' + (beau ? ' ecr-belle' : '')); g.innerHTML = h + '<g class="ecr-outil">' + (outil ? '' : '<circle r="' + Math.max(9, G.gros * 1.7) + '"/>') + '</g>'; dessus.appendChild(g); var ps = g.querySelectorAll('.ecr-pousse, .ecr-tire'), tool = g.querySelector('.ecr-outil'), vus = S.map(function () { return 0; }), cumul = S.map(function () { return ''; }), t0 = 0;
      function la(x, f) { var but = f * x.m[x.m.length - 1].s, i = 0; while (i < x.m.length - 1 && x.m[i].s < but) i++; return i; }
      function avance(k, f) { var x = S[k]; if (ps[k].classList.contains('ecr-tire')) { ps[k].setAttribute('stroke-dashoffset', 1.01 * (1 - f)); return; } var n = f >= 1 ? x.m.length : la(x, f) + 1; if (n <= vus[k]) return; while (vus[k] < n) cumul[k] += x.m[vus[k]++].d; ps[k].setAttribute('d', cumul[k]); }
      function plumeEn(m) { tool.setAttribute('transform', 'translate(' + m.x.toFixed(1) + ' ' + m.y.toFixed(1) + ')'); if (outil) tool.innerHTML = dessinePlume(outil, m); }
      B.classList.add('ecr-montre-en-cours');
      if (CALME) {      // rien ne bouge : tout le geste, et la plume posée là où le trait est le plus gros
        var gm = null; S.forEach(function (x, k) { avance(k, 1); x.m.forEach(function (m) { if (!gm || m.w > gm.w) gm = m; }); }); if (outil && gm) plumeEn(gm); else tool.remove(); clearTimeout(minute); minute = setTimeout(stop, outil ? 5000 : 3500); return;
      }
      var v = at ? Math.max(zh ? 0.4 : beau ? 0.13 : 0.16, tot / 3600) : zh ? Math.max(0.42, tot / (o.libre ? 8000 : 1500)) : Math.max(beau ? 0.3 : 0.42, tot / 9000), trou = zh && o.libre ? 170 : 90;      /* dans l'atelier : au ralenti */
      demo = requestAnimationFrame(function pas(t) {
        t0 = t0 || t; var a = (t - t0) * v, i; for (i = 0; i < l.length; i++) { var f = Math.max(0, Math.min(1, a / S[i].s)); if (zh) f = f < 0.24 ? f * f * 2.1 : 0.121 + (f - 0.24) * 0.879 / 0.76;      /* le pinceau se pose, puis part */ avance(i, f); if (a < S[i].s + trou) { plumeEn(S[i].m[la(S[i], f)]); break; } a -= S[i].s + trou; }
        if (i < l.length) demo = requestAnimationFrame(pas); else { demo = 0; tool.remove(); clearTimeout(minute); minute = setTimeout(stop, at ? 1600 : 900); }
      });
    }
    // la plume, posée sur le point m : ce qu'elle écrase (sa largeur, w) et combien on appuie (g)
    function dessinePlume(quoi, m) {
      var z = Math.max(0.62, Math.min(1.05, G.h / 420)), w = m.w, u = 0.643 * z, v = 0.766 * z; function n(x) { return x.toFixed(1); } function pt(a, b) { return n(a * u - b * v) + ' ' + n(a * v + b * u); }      // a : le long du manche (vers la main, en bas à droite), b : en travers
      if (quoi === 'pinceau') { var q = Math.max(7, w * 0.62), y = -44 * z; return '<ellipse class="ecr-empreinte" rx="' + n(Math.max(5, w / 2)) + '" ry="' + n(Math.max(4, w / 2 * 0.8)) + '"/><path class="ecr-poils" d="M0 ' + n(w * 0.3) + 'C' + n(-q) + ' ' + n(w * 0.1 - 2) + ' ' + n(-11 * z) + ' ' + n(y * 0.6) + ' ' + n(-7 * z) + ' ' + n(y) + 'H' + n(7 * z) + 'C' + n(11 * z) + ' ' + n(y * 0.6) + ' ' + n(q) + ' ' + n(w * 0.1 - 2) + ' 0 ' + n(w * 0.3) + 'Z"/><path class="ecr-manche" d="M' + n(-6 * z) + ' ' + n(y) + 'H' + n(6 * z) + 'V' + n(y - 74 * z) + 'H' + n(-6 * z) + 'Z"/>'; }
      if (quoi === 'large') { var l = Math.max(9, G.gros * 1.25) / z; return '<path class="ecr-metal" d="M' + pt(0, -l) + 'L' + pt(0, l) + 'L' + pt(24, 8) + 'L' + pt(24, -8) + 'Z"/><path class="ecr-manche" d="M' + pt(24, -6) + 'L' + pt(24, 6) + 'L' + pt(96, 5) + 'L' + pt(96, -5) + 'Z"/><path class="ecr-tranche" d="M' + pt(0, -l) + 'L' + pt(0, l) + '"/>'; }
      if (quoi === 'feutre') return '<circle r="' + n(Math.max(9, G.gros * 1.7)) + '"/>';
      var o1 = 1 + 4.5 * (m.g || 0), ap = Math.max(0, Math.min(1, m.g || 0)); return '<circle class="ecr-appui" r="' + n(7 + 15 * ap) + '"/><path class="ecr-metal" d="M' + pt(0, -o1) + 'L' + pt(16, -8) + 'L' + pt(34, -6) + 'L' + pt(34, 6) + 'L' + pt(16, 8) + 'L' + pt(0, o1) + 'L' + pt(18, 0.6) + 'L' + pt(18, -0.6) + 'Z"/><path class="ecr-manche" d="M' + pt(34, -5) + 'L' + pt(34, 5) + 'L' + pt(100, 4) + 'L' + pt(100, -4) + 'Z"/>'
        + '<g class="ecr-jauge" transform="translate(' + n(-34 * z) + ' ' + n(-22 * z) + ')"><rect width="10" height="' + n(44 * z) + '" rx="5"/><rect class="ecr-poids" y="' + n(44 * z * (1 - ap)) + '" width="10" height="' + n(44 * z * ap) + '" rx="' + n(Math.min(5, 22 * z * ap)) + '"/></g>';
    }

    // ---------- la main ----------
    function ici(ev, r) { return { x: ev.clientX - r.left, y: ev.clientY - r.top }; }
    function pression(ev) { return ev.pointerType === 'pen' && ev.pressure > 0 && ev.pressure !== 0.5 ? ev.pressure : 0; }
    function pose(ev) {
      if (fini || ev.pointerType === 'mouse' && ev.button !== 0 || B.classList.contains('ecr-lit')) return; if (verdict && (verdict.avis === 'bien' || verdict.avis === 'presque')) { if (tousVus && !at) touche1(ev); return; } if (zh && !o.libre && !at && ti >= H.n) return; if (ev.pointerType === 'pen') dernierStylet = ev.timeStamp;
      // la paume : un doigt posé pendant ou juste après le stylet, ou un contact très large, n'écrit pas
      if (ev.pointerType === 'touch' && (ev.timeStamp - dernierStylet < 1500 || ev.width > 64 || ev.height > 64)) return;
      if (course) { if (ev.pointerType === 'pen' && course.type === 'touch' || ev.pointerType === 'touch' && course.type === 'touch' && course.long < 14 && ev.timeStamp - course.t0 > 180) { course = null; encre(); } else return; }
      ev.preventDefault(); audio(); tais(); stop();
      if (verdict) { var garde = verdict.garde; verdict = null; R = null; marques(); if (!garde) traits = []; encre(); if (zh && o.libre) reglure(); conseil(''); }
      var r = toile.getBoundingClientRect(), p = ici(ev, r); try { toile.setPointerCapture(ev.pointerId); } catch (e) { }
      course = { id: ev.pointerId, type: ev.pointerType, r: r, x: p.x, y: p.y, t: ev.timeStamp, t0: ev.timeStamp, long: 0, s: { mx: p.x, my: p.y, e: plume === 'pinceau' ? 0.5 : 1 }, p: [(p.x - G.ox) / G.k, (p.y - G.oy) / G.k, plume === 'pinceau' ? 0.5 : 1] };
      c2.fillStyle = c2.strokeStyle = couleur; E.point(c2, plume, p.x, p.y, G.gros);
    }
    function suis(ev) {
      if (!course || ev.pointerId !== course.id) return; ev.preventDefault(); var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : [], i, c = course; if (!l.length) l = [ev]; c2.fillStyle = c2.strokeStyle = couleur;
      for (i = 0; i < l.length; i++) {
        var p = ici(l[i], c.r), dx = p.x - c.x, dy = p.y - c.y, q = Math.hypot(dx, dy); if (q < 0.8) continue; c.long += q;
        var e = E.epaisseur(plume, c.s.e, dx, dy, q, l[i].timeStamp - c.t, pression(l[i]), c.long); E.bout(c2, plume, c.s, c.x, c.y, p.x, p.y, e, G.gros); c.t = l[i].timeStamp; c.x = p.x; c.y = p.y; c.p.push((p.x - G.ox) / G.k, (p.y - G.oy) / G.k, e);
      }
    }
    function leve(ev) {
      if (!course || ev.pointerId !== course.id) return; var c = course; course = null; if (ev.type === 'pointercancel') { encre(); return; }
      c2.fillStyle = c2.strokeStyle = couleur; E.fin(c2, plume, c.s, c.x, c.y, G.gros); traits.push(c.p); if (zh && at) refaitChinois(); else if (zh && !o.libre) traitChinois(); prepare(); boutons();
    }
    toile.addEventListener('pointerdown', pose); toile.addEventListener('pointermove', suis); toile.addEventListener('pointerup', leve); toile.addEventListener('pointercancel', leve); toile.addEventListener('contextmenu', function (e) { e.preventDefault(); }); page.addEventListener('touchmove', function (e) { e.preventDefault(); }, { passive: false });
    function pts(t) { var r = [], i; for (i = 0; i < t.length; i += 3) r.push({ x: t[i], y: t[i + 1] }); return r; }

    // ---------- le regard sur le mot ----------
    function regarde() {
      if (!traits.length || verdict) return; if (at) { regardeAtelier(); return; } if (question) { lisReponse(); return; } 
      if (o.libre && zh) { try { regardLibre = window.Maitre.pinceau(traits, H, { gros: G.gros / G.k }); } catch (e) { regardLibre = null; } if (!regardLibre || !regardLibre.juste) lisible = false; nTraces += H.n; reussi({ avis: 'bien', conseil: null, etoiles: 3 }); if (avantTout) avecMoi(); return; }
      if (o.libre) { B.classList.add('ecr-lit'); $('ok').disabled = true; obtiens(lignes[li], function (z) { B.classList.remove('ecr-lit'); if (z.v.avis !== 'bien' && z.v.avis !== 'presque') lisible = false; regardLibre = z.R; reussi({ avis: 'bien', conseil: null, etoiles: 3 }); }); return; }
      B.classList.add('ecr-lit'); $('ok').disabled = true;
      obtiens(lignes[li], function (z) {
        B.classList.remove('ecr-lit'); var v = z.v; R = null;
        if (v.avis === 'rien') { conseil(petit ? 'Écris sur la ligne !' : v.conseil.texte); direTout([['Écris le mot sur la ligne.', 'fr']]); traits = []; encre(); boutons(); return; }
        essais++; dernierCode = v.conseil ? v.conseil.code : ''; if (v.avis === 'bien' || v.avis === 'presque') return reussi(v, z.R);
        verdict = v; var c = v.conseil || { code: 'doute', texte: 'Je n’arrive pas bien à lire. Tu me le réécris, plus lentement ?' }, t = petit ? COURT[c.code] || c.texte : c.texte;
        // il ne manque qu'un petit trait : on garde l'encre, l'enfant l'ajoute
        v.garde = c.code === 'marque' && /^Il (manque|faut)/.test(c.texte); if (v.garde && petit) t = 'Il manque un petit trait, ici.';
        if (v.avis === 'doute') { doutes++; if (doutes >= 2) t = petit ? 'J’ai du mal à lire. On continue ?' : 'J’ai du mal à lire, je peux me tromper. Réécris-le, ou continue.'; } else { ratees++; faux++; if (ratees === 2 && !guide && !o.cache) { guide = true; } if (ratees >= 3) t += petit ? '' : ' Ou bien continue : tu l’écriras une autre fois.'; }
        // le juge a refusé : si le maître voit l'endroit exact dans la même lettre, c'est lui qui le montre
        var dm = z.R && z.R.sait && trie(z.R) && v.avis === 'refaire' && !v.garde && v.conseil && z.R.defauts.filter(function (d) { return (d.code === 'sens' || d.rang === v.conseil.rang) && d.trace.length; })[0]; if (dm && ratees < 3) { R = z.R; if (!o.exercice) noteLettres(R, o.langue); if (!o.exercice) noteAvis(Object.assign({}, R, { defauts: [dm] }), lignes[li], traits.map(pts), o.langue); R.defauts = [dm]; choix = 0; tousVus = false; t = petit ? dm.court : (R.bien[0] ? R.bien[0].texte + ' ' : '') + dm.texte; c = { code: dm.code, ch: dm.ch }; }
        // une lettre à l'envers brouille la lecture : si le maître ne la retrouve pas au même endroit, on ne montre pas une lettre au hasard
        if (v.avis === 'refaire' && c.code === 'sens' && !dm && z.R && z.R.sait) { t = petit ? COURT.doute : 'Je ne le lis pas encore bien. Regarde le modèle, et réécris-le doucement.'; c = { code: 'doute', ch: '' }; v.conseil = Object.assign({}, v.conseil, { boite: null }); }
        if (guide) { mesureGuide(); } doux(); conseil(t, c.ch); marques(); boutons(); direTout([[t.replace(/«|»/g, ''), 'fr']]);
        if (!CALME && c.code !== 'doute') $('conseil').classList.add('ecr-saute');
      });
    }
    function mesureGuide() { reglure(); }
    // la réponse à une question : juste ou faux, c'est le jeu qui le dit ; illisible, on redemande, puis on propose l'autre façon de répondre
    function lisReponse() {
      B.classList.add('ecr-lit'); $('ok').disabled = true;
      var t0 = traits, p0 = traits.map(pts); if (calcul && !aide && !calcul.fait) calcul.mort = true;      /* sans calcul à côté : la lecture d'abord */ parBouts('', function () { return window.Lecture.lis(p0, question.bons || [o.mot]); }, function () { return !!course; }).suite(function (v) {
        if (fini) return; v = v || { sens: 'illisible', lu: '', forme: null };
        if (v.sens === 'juste' || v.sens === 'faux') { essais++; reponse = v; tout = t0; if (v.sens === 'faux') { B.classList.remove('ecr-lit'); ferme(false); return; } if (calcul && calcul.mort) calcul = null; obtiens(v.lu, function (z) { B.classList.remove('ecr-lit'); formeApres(v, z); ferme(false); }); return; } B.classList.remove('ecr-lit');
        if (v.sens !== 'rien') { essais++; doutes++; } var t = v.sens === 'rien' ? 'Écris plus grand, sur la grosse ligne.' : doutes < 2 ? 'Je n’arrive pas bien à lire. Écris-le encore, doucement.' : 'J’ai du mal à lire. Ce n’est pas grave : réécris, ou réponds autrement.';
        verdict = { avis: 'doute', etoiles: 0, conseil: { code: 'doute', texte: t, ch: '', boite: v.boite || null } }; doux(); conseil(t); marques(); boutons(); dis([[t, 'fr']]);
      });
    }
    // la réponse est juste, et le reste : le maître regarde seulement la forme, pour après ; le jeu en fait ce qu'il veut, comme avant (r.forme)
    function formeApres(v, c) {
      try {
        var m = trie(c.R); derniere = null; if (!m || !m.sait) return; noteLettres(m, 'fr'); noteAvis(m, v.lu, traits.map(pts), 'fr'); var d = m.defauts.filter(function (x) { return x.ch && x.trace.length; })[0];
        if (v.forme && v.forme.ch) d = m.defauts.filter(function (x) { return x.ch === v.forme.ch && x.trace.length; })[0] || null; else if (!v.forme && d) v.forme = { code: d.code, texte: d.texte, ch: d.ch, maitre: true };
        if (d) derniere = { t: Date.now(), ch: d.ch, d: d, R: m, encre: traits, plume: plume, gros: G.gros / G.k };
      } catch (e) { /* la forme ne gêne jamais la réponse */ }
    }
    function reussi(v, m) {
      verdict = v; choix = 0; tousVus = false; R = m && m.sait ? trie(m) : null; if (!v.conseil) v.conseil = null; etoiles = Math.min(etoiles, v.etoiles - (faux ? 1 : 0)); if (etoiles < 1) etoiles = 1; stop(); marques(); if (R) { if (guide) reglure(); if (!o.exercice) noteLettres(R, o.langue); if (!o.exercice) noteAvis(R, lignes[li], traits.map(pts), o.langue); dessus.querySelectorAll('.ecr-maitre').forEach(function (x) { x.remove(); }); montreMaitre(true); }
      if (zh) indice(); var b = o.libre ? zh ? 'Quel beau caractère !' : 'Quelle belle page !' : BRAVO[(essais + o.mot.length) % 3], t = v.conseil && !o.libre ? (petit ? 'Bravo ! ' + (COURT[v.conseil.code] || '') : v.conseil.texte.replace(/^C’est (bien écrit|juste) ! /, '')) : '';
      if (R && !o.libre) {      // le maître a regardé : c'est lui qui parle ; le juge ne garde que ce qui se voit (un sens, un ordre, un accent)
        if (!R.defauts.length && t && /^(marque|espace|sens|ordre|trop)$/.test(v.conseil.code)) t = (R.bien[0] ? (petit ? R.bien[0].court : R.bien[0].texte) + ' ' : '') + (petit ? COURT[v.conseil.code] || '' : v.conseil.texte.replace(/^C’est (bien écrit|juste) ! /, '')); else t = R.defauts.length || R.bien.length ? phraseMaitre() : '';
        if (t && !R.defauts.length && bavard && essais === 1) t += ' Du premier coup !'; conseil(t || b, R.defauts.length ? defaut().ch : '', 'ecr-or'); boutons(); fete(); lustre(); direTout([[dire1(t || b), 'fr'], motDit()]); try { $('suite').focus({ preventScroll: true }); } catch (e) { } return;
      }
      conseil(petit ? t || b : t ? 'On lit bien ! ' + t : b + (bavard && !o.libre && essais === 1 ? ' Du premier coup.' : ''), v.conseil && v.conseil.ch, 'ecr-or'); boutons(); fete(); lustre();
      direTout([[t ? (petit ? t : 'On lit bien ! ' + t) : b, 'fr'], motDit()]); try { $('suite').focus({ preventScroll: true }); } catch (e) { }
    }
    function voirSuivant() {
      if (!R) return; if (!tousVus) tousVus = true; else choix = (choix + 1) % Math.min(5, R.defauts.length); redis(); }
    function redis() { marques(); var t = phraseMaitre(); conseil(t, defaut() && defaut().ch, 'ecr-or'); boutons(); direTout([[dire1(t), 'fr']]); }
    function touche1(ev) {      // toucher un repère le choisit
      var r = toile.getBoundingClientRect(), p = ici(ev, r), m = 48, k = -1; R.defauts.slice(0, 5).forEach(function (d, i) { d.trace.forEach(function (q) { var e = Math.hypot(G.ox + q.x * G.k - p.x, G.oy + q.y * G.k - p.y); if (e < m) { m = e; k = i; } }); }); if (k >= 0 && k !== choix) { choix = k; redis(); }
    }
    // la calligraphie : une aide, seulement s'il la demande
    function avecMoi() {
      if (!verdict || R || at) return; var a = avantTout, mieux; avantTout = null; R = trie(regardLibre || { sait: false, defauts: [], bien: [], lettres: [], suit: [], phrase: 'Je regarde, et je trouve ça beau.', court: 'C’est beau !' });
      if (zh && R.sait) traits = R.rangs.filter(function (i) { return i >= 0; }).map(function (i) { return traits[i]; });      // rangés comme dans le modèle : « refaire ici » retrouve le bon trait
      choix = 0; tousVus = false; dessus.querySelectorAll('.ecr-maitre').forEach(function (x) { x.remove(); }); if (R.sait) { if (!o.decor) reglure(); noteAvis(R, lignes[zh ? ci : li], traits.map(pts), o.langue); if (zh) indice(); montreMaitre(true); } var t = phraseMaitre(); if (a && R.sait) { mieux = !R.defauts.some(function (x) { return x.code === a.d.code; }); t = mieux ? ENTIER[a.d.code] || 'C’est mieux qu’avant !' : t; } conseil(t, '', 'ecr-or'); if (a && R.sait) duo(a.tr, traits); if (mieux) fete(); boutons(); direTout([[dire1(t), 'fr']]); try { $('suite').focus({ preventScroll: true }); } catch (e) { }
    }
    var ENTIER = { zpetit: 'Bien plus grand qu’avant !', zcentre: 'Au milieu, maintenant !', zpenche: 'Plus droit qu’avant !', zetroit: 'Bien mieux ouvert qu’avant !', zfin: 'De beaux traits, bien plus gros !', zrang: 'Dans le bon ordre, maintenant !' };
    function duo(avant, apres) { function w(l) { return { l: 'zh', tr: l.map(function (q) { return window.Correction.court(pts(q), 20); }) }; } $('lettre').innerHTML = window.Correction.vignette(w(avant), 'avant') + '<b aria-hidden="true">→</b>' + window.Correction.vignette(w(apres), 'maintenant'); $('lettre').className = 'ecr-lettre ecr-duo'; $('lettre').hidden = false; }
    // un caractère trop petit, penché, dans le désordre : c'est lui tout entier qu'on refait ; l'avant et l'après viennent ensuite
    function refaitTout() { var d = defaut(), t = d.code === 'zrang' ? 'Regarde l’ordre des traits, puis réécris-le.' : 'Regarde le modèle, puis réécris-le en entier.', a = { d: d, tr: traits.slice() }; stop(); verdict = null; R = null; regardLibre = null; traits = []; tousVus = false; vers++; avantTout = a; redessine(); conseil(t, '', 'ecr-note'); boutons(); direTout([[t, 'fr']]); montre(); }

    // ---------- l'atelier : refaire juste cet endroit, sa lettre d'avant à côté ----------
    function grosseur(l, tr) { return l.map(function (t) { var r = []; t.forEach(function (p) { var m = 1e9, e = 1; tr.forEach(function (q) { for (var i = 0; i < q.length; i += 3) { var x = (q[i] - p.x) * (q[i] - p.x) + (q[i + 1] - p.y) * (q[i + 1] - p.y); if (x < m) { m = x; e = q[i + 2]; } } }); r.push(p.x, p.y, e); }); return r; }); }
    function atelier(d, seul) {
      if (!d || !R || at) return; var avant = { d: d, R: R, traits: traits, verdict: verdict, seul: !!seul, style: style };
      if (zh) { avant.zh = true; avant.geste = [R.lettres[d.rang].modele[0]]; avant.modele = R.lettres[d.rang].modele[0]; }
      else {
        var deux = /^(loin|serre|liaison)$/.test(d.code), l = R.lettres.filter(function (x) { return x.rang === d.rang || deux && x.rang === d.rang - 1; }), e = [], g = []; if (!l.length) return; l.forEach(function (x) { e = e.concat(x.encre, x.marques || []); g = g.concat(deux ? x.modele : x.geste); }); if (deux && l.length < 2) deux = false;
        avant.mot = l.map(function (x) { return x.ch; }).join(''); avant.style = l[0].style; avant.encre = grosseur(e.filter(function (t) { return t.length; }), traits); avant.geste = g; avant.boite = window.Correction.boite([].concat.apply([], e.concat(g))); avant.gros = G.gros / G.k; avant.deux = deux;
      }
      stop(); at = avant; at.essais = 0; verdict = null; tousVus = false; if (zh) traits = sansLui(); else traits = []; vers++; haut(); redessine(); debutAtelier();
    }
    function sansLui() { return at.d.code === 'zmanque' ? at.traits.slice() : at.traits.filter(function (_, i) { return i !== at.d.rang; }); }
    function debutAtelier() { var t = petit ? 'Regarde le geste, puis fais-le à côté.' : zh ? 'Regarde ce trait, puis refais-le, lui seul.' : at.deux ? 'Regarde le geste, puis refais ces deux lettres à droite.' : 'Regarde le geste sur ta lettre, puis refais-la à droite.'; if (zh && petit) t = 'Regarde, puis refais ce trait.'; if (zh && at.d.code === 'zmanque') t = 'Regarde le trait qui manque, puis ajoute-le.'; conseil(t, '', 'ecr-note'); boutons(); direTout([[t, 'fr']]); montre(); }
    function montreAtelier() {
      var V = { k: G.k, ox: G.og, oy: G.oy, w: G.w, h: G.h, gros: G.gros }, l = at.R.lettres.filter(function (x) { return x.rang === at.d.rang || at.deux && x.rang === at.d.rang - 1; }), h = window.Correction.pose({ lettres: l.map(function (x) { return { modele: at.deux ? x.modele : x.geste }; }), suit: [], taille: at.R.taille }, V, { defauts: [at.d], anime: false, plume: o.libre ? plume : '', legende: false });
      if (at.apres && at.apres.sait) h += window.Correction.pose(at.apres, { k: G.k, ox: G.ox, oy: G.oy, w: G.w, h: G.h, gros: G.gros }, { defauts: [], anime: !CALME, plume: o.libre ? plume : '', legende: false }); dessus.insertAdjacentHTML('beforeend', '<g class="ecr-maitre">' + h + '</g>');
    }
    function regardeAtelier() {
      B.classList.add('ecr-lit'); $('ok').disabled = true;
      obtiens(at.mot, function (z) {
        if (!at) return; B.classList.remove('ecr-lit'); var v = z.v, r = z.R, d = at.d, oui = v.avis === 'bien' || v.avis === 'presque', t; if (r) { r.verdict = v; trie(r); }
        if (!oui) { verdict = { avis: 'refaire', conseil: null, etoiles: 0 }; at.apres = null; t = petit ? 'Regarde encore, et recommence.' : 'Regarde encore le geste, tout doucement, et recommence.'; doux(); }
        else { var c = window.Maitre.compare(d, at.R, r), encore = r && r.defauts.some(function (x) { return x.code === d.code; }); at.apres = r; verdict = { avis: 'bien', conseil: null, etoiles: 3 }; at.essais++; t = c.mieux ? c.texte : encore ? (petit ? 'Tu y es presque. Regarde encore le geste.' : 'Tu y es presque : regarde encore le geste, à gauche.') : petit ? 'Bien écrit !' : at.deux ? 'Ces deux lettres sont bien écrites.' : 'Cette lettre est bien écrite.'; at.mieux = c.mieux; if (c.mieux || !encore) fete(); else doux(); }
        reglure(); marques(); conseil(t, '', oui ? 'ecr-or' : 'ecr-note'); boutons(); direTout([[t, 'fr']]);
      });
    }
    function refaitChinois() {
      var d = at.d, i = d.rang, u = traits.pop(), z = at.R.echelle || { k: 1, x: 0, y: 0 }, U = pts(u).map(function (p) { return [(p.x - z.x) / z.k, (p.y - z.y) / z.k]; }), v = window.TraitsChinois.verdict(U, H, i, petit ? '4' : '7', 24), t; if (v === 'tape') { encre(); return; }      /* le modèle est posé à la taille de l'enfant : on compare dans la même taille */
      if (v !== 'ok') { setTimeout(function () { if (!course) encre(); }, 260); t = CHINOIS[v === 'ordre' || v === 'deja' ? 'forme' : v]; conseil(t); direTout([[t, 'fr']]); doux(); montre(); return; }
      var neuf = traits.slice(0, i).concat([u], traits.slice(i)), r = trie(o.libre ? window.Maitre.pinceau(neuf, H, { gros: G.gros / G.k }) : window.Maitre.chinois(neuf.map(pts), H)), mieux = r.sait && !r.defauts.some(function (x) { return x.code === d.code && x.rang === i; });
      traits = neuf; verdict = { avis: 'bien', conseil: null, etoiles: 3 }; at.fait = true; at.mieux = mieux; at.essais++; encre(); R = r; choix = 0; marques(); t = mieux ? { zcourt: 'Plus long qu’avant !', zlong: 'La bonne longueur, maintenant !', zserre: 'Il y a plus d’air qu’avant !', zcrochet: 'Le petit crochet est là !', zplace: 'À sa place, maintenant !', zsens: 'Dans le bon sens, maintenant !', zmanque: 'Le voilà, ton trait !', zattaque: 'Un plus beau départ qu’avant !', zcorps: 'Plus plein qu’avant !', zpointe: 'Il finit en pointe, maintenant !' }[d.code] || 'C’est mieux qu’avant !' : 'Tu y es presque. Regarde encore ce trait.'; conseil(t, '', 'ecr-or'); if (mieux) fete(); else doux();
      duo(at.traits, neuf); boutons(); direTout([[t, 'fr']]);
    }
    function encoreAtelier() { stop(); if (zh) { traits = sansLui(); at.fait = false; } else traits = []; R = zh ? null : at.R; at.apres = null; verdict = null; vers++; haut(); redessine(); debutAtelier(); }
    function sorsAtelier() { stop(); var a = at; at = null; if (a.seul) { traits = a.traits; tout = []; verdict = { avis: 'bien', conseil: null, etoiles: 3 }; bien = a.essais > 0; etoiles = 3; return; } traits = a.traits; verdict = a.verdict; R = a.R; vers++; }

    function lustre() {      // l'encre juste brille : des étincelles le long du mot, dessinées une seule fois
      if (CALME) return; var g = '', i, t, k; for (i = 0; i < 16; i++) { t = traits[Math.floor(Math.random() * traits.length)]; k = 3 * Math.floor(Math.random() * t.length / 3); g += '<path class="ecr-etincelle" style="animation-delay:' + (i * 45) + 'ms" transform="translate(' + (G.ox + t[k] * G.k).toFixed(0) + ' ' + (G.oy + t[k + 1] * G.k - 6).toFixed(0) + ')" d="M0-9L2.200-2.200 9 0 2.200 2.200 0 9-2.200 2.200-9 0-2.200-2.200z"/>'; }
      dessus.insertAdjacentHTML('beforeend', g);
    }

    // ---------- le chinois : un trait après l'autre ----------
    function geometrie() { var h = window.HANZI[lignes[ci]]; H = { n: h.medians.length, traits: h.strokes, med: h.medians.map(function (m) { return m.map(function (p) { return [p[0], 900 - p[1]]; }); }) }; G.oy2 = G.oy; }
    function indice() {      // le trait attendu, pâle, quand l'enfant est petit ou qu'il s'est trompé deux fois
      var s = ''; if (o.libre) { reglure(); return; } if (guide || malT >= 2 && ti < H.n) (guide ? H.traits : [H.traits[ti]]).forEach(function (t, i) { if (guide && i < ti) return; s += '<path class="ecr-ombre' + (!guide || i === ti ? ' ici' : '') + '" d="' + t + '"/>'; });
      var g = dessus.querySelector('.ecr-guide'); if (g) g.remove(); if (s) dessus.insertAdjacentHTML('afterbegin', '<g class="ecr-guide" transform="translate(' + G.ox + ' ' + (G.oy + 900 * G.k) + ') scale(' + G.k + ' ' + (-G.k) + ')">' + s + '</g>');
    }
    var CHINOIS = { sens: 'Dans l’autre sens !', ordre: 'Pas encore celui-là : un autre trait vient avant.', deja: 'Ce trait est déjà fait. Regarde le suivant.', forme: 'Presque ! Regarde ce trait, et refais-le.' };
    function traitChinois() {
      var t = traits[traits.length - 1], U = pts(t).map(function (p) { return [p.x, p.y]; }), v = window.TraitsChinois.verdict(U, H, ti, petit ? '4' : '7', 24); if (v === 'tape') { traits.pop(); encre(); return; }
      if (v !== 'ok') { traits.pop(); setTimeout(function () { if (!course) encre(); }, 260); malT++; faux++; dernierCode = v; indice(); conseil(CHINOIS[v]); direTout([[CHINOIS[v], 'fr']]); doux(); if (malT >= 2) montre(); return; }
      malT = 0; ti++; conseil(''); note(520 + 40 * ti, 0, 0.12, 0.05); indice(); if (ti < H.n) return;
      try { zhFaits[ci] = { traits: traits.slice(), R: trie(window.Maitre.chinois(traits.map(pts), H)) }; } catch (e) { zhFaits[ci] = null; }
      nTraces += H.n; tout = tout.concat(traits.map(function (q) { return deplace(q, ci * 1080); })); essais++;
      if (ci < lignes.length - 1) { conseil('Bravo ! Au suivant.', '', 'ecr-or'); direTout([['Bravo ! Au suivant.', 'fr']]); setTimeout(function () { if (fini) return; ci++; ti = 0; traits = []; haut(); redessine(); boutons(); conseil(''); }, 900); return; }
      verdict = { avis: 'bien', etoiles: faux ? 2 : 3, conseil: null }; etoiles = faux > 2 ? 1 : faux ? 2 : 3; finChinois();
    }
    function finChinois() {      // tout le mot est écrit : le maître revient sur le caractère qui en a le plus besoin, s'il y en a un
      var m = -1, p = 0, t = 'Bravo ! Tous les traits, dans l’ordre.'; zhFaits.forEach(function (x, i) { if (x && x.R && x.R.defauts.length && x.R.defauts[0].poids > p) { p = x.R.defauts[0].poids; m = i; } }); if (m < 0) m = ci; if (zhFaits[m] && zhFaits[m].R && zhFaits[m].R.sait) {
        R = zhFaits[m].R; choix = 0; tousVus = false; if (m !== ci) { ci = m; traits = zhFaits[m].traits.slice(); haut(); mesure(); geometrie(); ti = H.n; reglure(); encre(); indice(); } if (!o.exercice) noteAvis(R, lignes[ci], traits.map(pts), 'zh'); marques(); dessus.querySelectorAll('.ecr-maitre').forEach(function (x) { x.remove(); }); montreMaitre(true); if (R.defauts.length || R.bien[0] && R.bien[0].code !== 'zordre') t = (petit ? 'Bravo ! ' : 'Tous les traits, dans l’ordre. ') + (R.defauts.length ? (petit ? defaut().court : (R.bien[0] && R.bien[0].code !== 'zordre' ? R.bien[0].texte + ' ' : '') + defaut().texte) : petit ? R.bien[0].court : R.bien[0].texte);
      }
      conseil(t, '', 'ecr-or'); boutons(); fete(); lustre(); direTout([[t, 'fr'], motDit()]);
    }
    function deplace(t, dx) { var r = t.slice(), i; for (i = 0; i < r.length; i += 3) r[i] += dx; return r; }

    // ---------- finir ----------
    function continuer() {
      if (at) { sorsAtelier(); marques(); if (tousVus) return; }
      var ok = verdict && (verdict.avis === 'bien' || verdict.avis === 'presque'); if (!ok) bien = false;
      if (zh && o.libre) { tout = tout.concat(traits.map(function (q) { return deplace(q, ci * 1080); })); if (ci < lignes.length - 1) { ci++; traits = []; verdict = null; R = null; regardLibre = null; avantTout = null; vers++; conseil(''); haut(); redessine(); boutons(); direTout([[lignes[ci], 'zh']]); return; } }
      if (!zh) { var y = 620 * li; tout = tout.concat(traits.map(function (t) { var r = t.slice(), i; for (i = 1; i < r.length; i += 3) r[i] += y; return r; })); }
      if (!zh && li < lignes.length - 1) { li++; traits = []; verdict = null; R = null; regardLibre = null; vers++; ratees = doutes = 0; guide = (petit || o.libre) && !o.cache; conseil(''); haut(); redessine(); boutons(); direTout([[lignes[li], o.langue]]); return; }
      ferme(false);
    }
    function ferme(passe) {
      if (fini) return; fini = true; stop(); clearTimeout(minute); tais(); course = null; var r = { bien: !passe && bien, passe: !!passe, etoiles: !passe && bien ? etoiles : 0, essais: essais, conseil: dernierCode, traits: tout, style: style, lignes: lignes.length, points: 0 };
      if (question) { r.bien = false; r.etoiles = 0; r.passe = !reponse; r.clavier = passe === 'clavier'; r.mot = o.mot; r.langue = o.langue; r.plume = plume; r.ep = Math.round(100 * G.gros / G.k) / 100; if (reponse) { r.sens = reponse.sens; r.lu = reponse.lu; r.forme = reponse.forme; } } else if (r.bien && !o.exercice) { if (lisible) r.points = retient(o, r); range({ m: o.mot, l: o.langue, d: jour(), e: r.etoiles, p: plume, c: couleur, s: zh ? 'zh' : style, n: lignes.length, g: o.genre || '', c0: o.decor ? [o.decor.id, Math.round(((G.w - G.dec) / 2 - G.ox) / G.k), Math.round(((G.h - G.dec) / 2 - G.oy) / G.k), Math.round(G.dec / G.k)] : undefined, ep: Math.round(100 * G.gros / G.k) / 100, tr: tout.map(E.leger) }); }
      document.removeEventListener('visibilitychange', cache); window.removeEventListener('pagehide', tais); if (veille) veille.disconnect(); B.remove(); document.documentElement.classList.remove('ecr-ecrit'); if (calcul) calcul.mort = true; if (bulle) montreBulle(); geles.forEach(function (x) { x.inert = false; }); if (!dedans) document.documentElement.classList.remove('ecr-ouverte');
      try { if (!dedans && avantFocus && avantFocus.focus) avantFocus.focus({ preventScroll: true }); } catch (e) { } rend(r);
    }
    function cache() { if (document.hidden) { tais(); stop(); } }
    document.addEventListener('visibilitychange', cache); window.addEventListener('pagehide', tais);
    function clic(c, f) { var b = $(c); if (b) b.addEventListener('click', function (e) { e.stopPropagation(); audio(); f(); }); }
    function plusTard() { if (at) { var s0 = at.seul && !at.essais; if (s0) { ferme(true); return; } if (zh || li >= lignes.length - 1) { continuer(); return; } sorsAtelier(); } ferme(true); }
    clic('tard', plusTard); clic('avec', avecMoi); clic('voir', voirSuivant); clic('place', function () { if (defaut() && defaut().tout) refaitTout(); else atelier(defaut()); }); clic('clavier', function () { ferme('clavier'); }); clic('ok', regarde); clic('suite', continuer); clic('montre', function () { if (at) { montre(); return; } if (o.cache) { o.cache = false; haut(); redessine(); } if (verdict) { verdict = null; R = null; vers++; traits = []; encre(); marques(); conseil(''); boutons(); if (zh) indice(); } montre(); });
    clic('ecoute', function () { dis(dit.length ? dit : [motDit()]); }); clic('son', function () { changeSon(); majSon(); });
    clic('annule', function () { if (!traits.length) return; stop(); traits.pop(); verdict = null; if (!at) R = null; marques(); prepare(); conseil(''); encre(); boutons(); });
    clic('efface', function () { if (at) { encoreAtelier(); return; } stop(); R = null; regardLibre = null; if (verdict) avantTout = null; prepare(); vers++; zhFaits = []; if (verdict && (verdict.avis === 'bien' || verdict.avis === 'presque')) { ratees = doutes = 0; if (zh && !o.libre) { ci = 0; tout = []; } } verdict = null; traits = []; ti = 0; malT = 0; lisible = true; marques(); conseil(''); haut(); if (zh) redessine(); encre(); boutons(); });
    clic('plume', function () { var i = PLUMIER.map(function (p) { return p[0]; }).indexOf(plume); plume = PLUMIER[(i + 1) % PLUMIER.length][0]; reglure(); encre(); boutons(); prepare(); });
    [].forEach.call(B.querySelectorAll('.ecr-couleur'), function (b) { b.addEventListener('click', function () { couleur = b.dataset.c; encre(); boutons(); }); });
    clic('style', function () { R = null; vers++; style = style === 'script' ? 'lie' : 'script'; stop(); verdict = null; traits = []; conseil(''); haut(); redessine(); boutons(); });
    // à la fenêtre : un bouton qui se désactive rend le focus à la page, et les touches iraient au jeu caché dessous
    function touche(e) { if (fini) { window.removeEventListener('keydown', touche, true); return; } if (dedans) return; if (e.key === 'Escape') { e.stopPropagation(); e.preventDefault(); plusTard(); } else if (!B.contains(e.target)) e.stopPropagation(); }
    window.addEventListener('keydown', touche, true); B.addEventListener('keydown', function (e) { e.stopPropagation(); });
    ['pointerdown', 'pointerup', 'pointermove', 'touchstart', 'touchend', 'mousedown', 'mouseup'].forEach(function (x) { B.addEventListener(x, function (e) { e.stopPropagation(); }); });      // le jeu, dessous, ne sent rien
    // « refais cette lettre » juste après une réponse (r.forme) : on ouvre sur l'encre qu'il vient d'écrire, pas sur une page vide
    var reprise = o.exercice && !zh && derniere && derniere.ch === o.mot && Date.now() - derniere.t < 6e5 ? derniere : null; if (o.exercice) derniere = null;
    function commence() { lignes = coupe(); if (zh) { guide = petit; } haut(); conseil(''); mesure(); if (reprise) { plume = reprise.plume; R = reprise.R; traits = reprise.encre; G.gros = reprise.gros * G.k; atelier(reprise.d, true); reprise = null; } else { redessine(); boutons(); } majSon(); if (!zh) travailleur(); }
    var veille = window.ResizeObserver ? new ResizeObserver(function () { if (page.clientWidth !== G.w || page.clientHeight !== G.h) { var d = !!dessus.querySelector('.ecr-demo'); stop(); course = null; redessine(); if (d) montre(); } }) : null;
    function pret() { commence(); if (veille) veille.observe(page); if (!dedans) try { $('tard').focus({ preventScroll: true }); } catch (e) { } }
    if (css.sheet) pret(); else { var une = false, go = function () { if (!une) { une = true; pret(); } }; css.addEventListener('load', go); css.addEventListener('error', go); setTimeout(go, 1500); }
    if (!at) direTout(question ? [motDit()] : [[o.libre ? 'À toi, avec ta plus belle écriture !' : o.cache ? 'Écoute, puis écris.' : 'Vas-y, écris !', 'fr'], motDit()].concat(petit && o.sens && o.langue !== 'fr' ? [[o.sens, 'fr']] : []));
    ouverte = { etat: function () { return { G: G, ligne: at && !zh ? at.mot : lignes[zh ? ci : li], R: R, at: at, choix: choix, tousVus: tousVus, li: zh ? ci : li, n: lignes.length, style: at && !zh ? at.style : style, petit: petit, traits: traits, verdict: verdict, ti: ti, H: H, guide: guide, essais: essais }; }, plume: function (p, c) { plume = p || plume; couleur = c || couleur; encre(); }, ferme: function () { ferme(true); } };
  }

  // ---------- l'invitation, de temps en temps ----------
  function court(m) { return m.replace(/[^\p{L}]/gu, '').length; }
  function invite(lieu, o) {
    if (!lieu) return null; var vieux = lieu.querySelector('.ecr-invite'), n = 0, k = 'ecriture-tour:' + DOSSIER; if (vieux) vieux.remove(); if (!o) return null;
    try { n = +sessionStorage.getItem(k) || 0; sessionStorage.setItem(k, n + 1); } catch (e) { } if (!o.toujours && n % 2) return null;
    var niv = niveau(), petit = o.petit !== undefined ? !!o.petit : niv !== null && niv < 6, max = petit ? 5 : niv !== null && niv < 8 ? 9 : 14, su = mots();
    var l = (o.mots || [o]).map(function (x) { return Object.assign({ langue: o.langue || 'fr', petit: petit }, x); }).filter(function (x) { return x.mot && court(x.mot) >= (x.langue === 'zh' ? 1 : 2) && court(x.mot) <= max && !(su[x.langue + '|' + x.mot] && su[x.langue + '|' + x.mot][1] >= 2) && (x.langue === 'zh' || /^[\p{Script=Latin}0-9 '’!?¿¡.,-]+$/u.test(x.mot)); });
    if (!l.length) return null; var q = l[Math.floor(Math.random() * Math.min(4, l.length))], b = document.createElement('button'); b.type = 'button'; b.className = 'ecr-invite';
    b.innerHTML = ico('crayon') + '<span><b>Vas-y, écris !</b><i lang="' + q.langue + '">' + ech(q.mot) + '</i></span>'; charge(q.langue, q.mot).catch(function () { b.remove(); });
    if (o.avant && o.avant.parentNode) o.avant.parentNode.insertBefore(b, o.avant); else lieu.appendChild(b);
    b.addEventListener('click', function (e) {
      e.stopPropagation(); clearInterval(w); demande(q).then(function (r) { if (r.bien) { b.classList.add('ecr-fait'); b.disabled = true; b.innerHTML = ico('ok') + '<span><b>Bien écrit !</b><i lang="' + q.langue + '">' + ech(q.mot) + '</i></span>'; } if (o.suite) o.suite(r); });
    });
    // pour ceux qui ne lisent pas : dit une fois, quand le jeu a fini de parler
    var calme = 0, fin = Date.now() + 25000, w = petit && synth ? setInterval(function () {
      if (Date.now() > fin || !b.isConnected || !b.offsetParent || ouverte || document.hidden || !son()) { clearInterval(w); return; } calme = synth.speaking || synth.pending ? 0 : calme + 1; if (calme < 7) return; clearInterval(w); dis([['Tu veux l’écrire ? Touche le crayon.', 'fr']]);
    }, 300) : 0;
    return b;
  }

  // une réponse validée par le jeu : si le mot est bien formé, il compte comme les autres mots écrits à la main (une seule fois, dix par jour)
  function garde(r) {
    if (!r || r.sens !== 'juste' || !r.lu || !r.traits || !r.traits.length) return 0; var f = r.forme && !r.forme.maitre ? r.forme : null, e = !f ? 3 : 2;      /* ce que le maître ajoute ne change ni les étoiles ni les points */ if (f && /^(sens|ouvert|petit|miroir)$/.test(f.code)) return 0;
    range({ m: r.lu, l: r.langue, d: jour(), e: e, p: r.plume, c: '#1f2f9c', s: r.style, n: 1, g: '', ep: r.ep, tr: r.traits.map(window.Encre.leger) }); return retient({ langue: r.langue, mot: r.lu }, { etoiles: e });
  }
  window.Ecriture = { lettres: lettres, avis: avis, garde: garde, demande: demande, invite: invite, charge: charge, mots: mots, pages: pages, range: range, ote: function (l) { ecrire(PAGES, pages().filter(function (p) { return !l.some(function (q) { return JSON.stringify(q) === JSON.stringify(p); }); })); }, dis: dis, tais: tais, son: son, changeSon: changeSon, saitDire: saitDire, modele: modele, ouverte: function () { return ouverte && ouverte.etat ? ouverte : null; }, NOMS: NOMS };
})();
