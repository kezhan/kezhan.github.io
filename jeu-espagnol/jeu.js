// ¡Hola! La fiesta des mots : le jeu. L'espagnol est dans donnees.js, les dessins dans dessins.js ; ici la place du village, les voix, les activités.
(function () {
  'use strict';
  var G = window.FiestaDessins, E = window.FiestaDatos, GR = window.FiestaGrandes, M = E.MOTS, TH = E.THEMES, K = G.encre, HP = G.HP, ETOILE = G.ETOILE;
  function $(id) { return document.getElementById(id); }
  E.ETAPES['9'] = GR.ETAPES;
  var CLE = 'fiesta-des-mots-espagnol', CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var zone = $('zone');

  // ---------- ce qu'on garde (dans ce navigateur seulement) ----------
  // Une sauvegarde abîmée ne doit rien casser : on ne reprend que ce qui a un sens.
  function entier(x, min, max) { x = Math.round(Number(x)); return x >= min ? Math.min(max, x) : min; }
  function relis(lu) {
    var e = { son: true, fait: { '3': {}, '4': {}, '7': {}, '9': {} }, mots: { '4': {}, '7': {} }, niveau: 0 };      // niveau : combien de stands « 9 » se sont ouverts d'avance
    if (!lu || typeof lu !== 'object') return e;
    e.son = lu.son !== false; e.niveau = entier(lu.niveau, 0, 9);
    ['3', '4', '7', '9'].forEach(function (a) {
      var f = lu.fait && lu.fait[a], m = lu.mots && lu.mots[a];
      if (f && typeof f === 'object') E.ETAPES[a].forEach(function (l) { var n = entier(f[l.id], 0, 3); if (n > 0) e.fait[a][l.id] = n; });
      if (e.mots[a] && m && typeof m === 'object') Object.keys(M).forEach(function (id) { var x = Object.prototype.hasOwnProperty.call(m, id) ? m[id] : null; if (x && typeof x === 'object') e.mots[a][id] = { e: entier(x.e, 0, 6), v: entier(x.v, 0, 9999) }; });
    });
    return e;
  }
  var etat = relis(null);
  try { etat = relis(JSON.parse(localStorage.getItem(CLE) || 'null')); } catch (e) { }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { } }
  function jour() { var d = new Date(); return d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2); }
  function alea(n) { return Math.floor(Math.random() * n); }
  function melange(t) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = alea(i + 1); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function unParmi(t) { return t[alea(t.length)]; }
  function echappe(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }

  // ---------- sons (Web Audio) ----------
  var ctx = null, sortie = null;
  function audio() {
    if (!etat.son) return;
    if (ctx) { if (ctx.state === 'suspended') try { ctx.resume(); } catch (e) { } return; }
    var C = window.AudioContext || window.webkitAudioContext; if (!C) return;
    try { ctx = new C(); sortie = ctx.createGain(); sortie.gain.value = 0.45; sortie.connect(ctx.destination); } catch (e) { ctx = null; }
  }
  function note(f, quand, duree, vol, type, vers) {
    if (!ctx || !etat.son || !f) return;
    try {
      var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
      g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol || 0.25, t + 0.02); g.gain.exponentialRampToValueAtTime(0.001, t + duree);
      o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { }
  }
  var SON = {
    clic: function () { note(700, 0, 0.1, 0.1, 'triangle'); },
    carte: function () { note(520, 0, 0.12, 0.14, 'triangle', 780); },
    pose: function (i) { note([523, 587, 659, 698, 784, 880, 988, 1047, 1175, 1319][i % 10], 0, 0.3, 0.2, 'triangle'); },
    bon: function () { note(659, 0, 0.25, 0.22, 'triangle'); note(988, 0.12, 0.4, 0.22, 'triangle'); },
    oups: function () { note(330, 0, 0.22, 0.13, 'sine', 262); },
    vole: function () { note(600, 0, 0.5, 0.06, 'sine', 900); note(900, 0.25, 0.5, 0.05, 'sine', 700); },
    pan: function () { note(180, 0, 0.18, 0.3, 'square', 60); [1319, 1568, 1760, 2093].forEach(function (f, i) { note(f, 0.08 + i * 0.05, 0.25, 0.1, 'triangle'); }); },
    air: function (notes) { notes.forEach(function (f, i) { note(f, i * 0.24, 0.3, 0.13, 'triangle'); }); },
    fete: function () { [523, 659, 784, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.13, 0.6, 0.2, 'triangle'); }); }
  };

  // ---------- une autre langue que le français (joueurs/textes/) : une phrase où l'espagnol est cité se traduit entière, l'espagnol entre {accolades}, puis se remet en gras ----------
  function autre() { return !!(window.Langues && Langues.active); }
  function traduit(t) { return autre() ? Langues.t(String(t)) : String(t); }
  function tr(h) {
    if (!autre() || !/«|<b lang="es">/.test(h)) return h;
    var k = String(h).replace(/«\u00a0<b lang="es">([^<]*)<\/b>\u00a0»|<b lang="es">([^<]*)<\/b>/g, function (x, a, b) { return '{' + (a || b) + '}'; }); if (!Langues.sait(k)) return h;
    return '<span translate="no">' + Langues.t(k).replace(/\{([^{}]+)\}/g, '“<b lang="es">$1</b>”') + '</span>';
  }
  function special(quoi, t) { return autre() ? '<span translate="no">' + Langues.t(quoi + ' : ' + t) + '</span>' : t; }      // un mot qui se traduit autrement ici : le piège d'un faux ami, une durée
  function sonne(t) { return autre() ? String(t).replace(/[^\s,.!?¡¿…]+/g, function (x) { return Langues.t('son : ' + x); }) : t; }      // la prononciation, mot par mot
  function langueDite() { var f = window.LANGUES && LANGUES.langues[Langues.langue]; return f && f.voix || 'aucune'; }      // la voix des consignes, dans la langue choisie ; aucune pour une langue que l'appareil dit mal

  // ---------- voix : l'espagnol avec une voix espagnole, les consignes avec une voix française ----------
  var synth = null, voixEs = null, voixFr = null, nbVoix = 0, voixSures = false;
  try { synth = (window.speechSynthesis && window.SpeechSynthesisUtterance) ? window.speechSynthesis : null; } catch (e) { }
  function codeLangue(l) { return String(l || '').replace(/_/g, '-'); }          // certains Android écrivent « es_ES »
  function choisirVoix() {
    var v = []; try { v = (synth && synth.getVoices()) || []; } catch (e) { }
    function trouve(regs) { var i, j; for (i = 0; i < regs.length; i++) for (j = 0; j < v.length; j++) if (regs[i].test(codeLangue(v[j].lang))) return v[j]; return null; }
    nbVoix = v.length; voixEs = trouve([/^es-ES/i, /^es-(MX|US|419)/i, /^es/i]); voixFr = autre() ? trouve([new RegExp('^' + langueDite(), 'i'), new RegExp('^' + Langues.langue, 'i')]) : trouve([/^fr-FR/i, /^fr/i]);
    if (nbVoix) voixSures = true;
    majVoix();
  }
  function audible() { return etat.son && !!voixEs; }       // l'enfant entend-il vraiment l'espagnol ? sinon on écrit le mot et sa prononciation
  function majVoix() {
    var avant = document.body.classList.contains('sans-voix'), sans = !audible();
    document.body.classList.toggle('sans-voix', sans);
    var ecrit = 'chaque mot s’affiche avec sa prononciation, pour qu’un grand le lise. Le «\u00a0ç\u00a0» se dit la langue entre les dents, le «\u00a0rh\u00a0» au fond de la gorge.';
    $('voix').textContent = !etat.son ? 'Le son est coupé\u00a0: ' + ecrit
      : voixEs && voixFr ? 'Rien ne quitte cet appareil\u00a0: les progrès restent ici.'
      : voixEs ? 'Pas de voix française sur cet appareil\u00a0: Luz dit les mots espagnols, et un grand lit les consignes.'
      : !voixSures ? 'Rien ne quitte cet appareil\u00a0: les progrès restent ici.'          // les voix arrivent parfois un instant après la page
      : nbVoix ? 'Pas de voix espagnole sur cet appareil\u00a0: ' + ecrit : 'Pas de voix sur cet appareil\u00a0: ' + ecrit;
    $('voix').classList.toggle('alerte', !etat.son || (voixSures && !(voixEs && voixFr)));
    if (avant !== sans && document.body.dataset.ecran === 'jeu' && S && S.tours[S.k] && !S.passe) tour();      // la voix arrive ou s'en va en plein stand : on réaffiche la question
  }
  function ES(t) { return { t: t, l: 'es' }; }
  function FR(t) { return { t: t, l: 'fr' }; }
  var parleFin = 0;
  function parle(oui) { document.body.classList.toggle('parle', !!oui); }
  function surligne(e) { [].forEach.call(document.querySelectorAll('.entendu'), function (x) { x.classList.remove('entendu'); }); if (e) e.classList.add('entendu'); }
  function dis(parts) {
    surligne(null);
    if (!synth || !etat.son || document.hidden || !parts || !parts.length) return;
    try {
      synth.cancel();
      var reste = 0;
      parts.forEach(function (q) {
        if (!q || !q.t) return;
        var es = q.l === 'es', voix = es ? voixEs : voixFr;
        if (!voix && (es || nbVoix > 0 || autre() && langueDite() === 'aucune')) return;            // pas de voix espagnole connue : le silence (le mot est écrit), jamais une voix française qui lit de l'espagnol
        var u = new SpeechSynthesisUtterance(es || q.deja ? q.t : traduit(q.t));
        u.lang = voix ? codeLangue(voix.lang) : (es ? 'es-ES' : autre() ? langueDite() : 'fr-FR'); if (voix) u.voice = voix; u.rate = es ? 0.8 : 0.95; u.pitch = 1.15;
        reste++; if (q.e) u.onstart = function () { surligne(q.e); };
        u.onend = u.onerror = function () { if (q.e) surligne(null); reste--; if (reste <= 0) parle(false); };
        synth.speak(u);
      });
      if (reste) { parle(true); clearTimeout(parleFin); parleFin = setTimeout(function () { parle(false); }, 9000); }
    } catch (e) { }
  }
  function majSon() { $('son').setAttribute('aria-pressed', etat.son ? 'false' : 'true'); $('son').setAttribute('aria-label', etat.son ? 'Couper le son' : 'Remettre le son'); majVoix(); }
  $('son').addEventListener('click', function () { etat.son = !etat.son; garde(); majSon(); if (etat.son) { audio(); SON.clic(); } else if (synth) try { synth.cancel(); parle(false); } catch (e) { } });

  // ---------- le joueur, quand il y en a un : son niveau choisit la série et le stand où Luz se pose ----------
  // age : la façon de jouer, '4' (on ne lit pas) ou '7' ; lot : la série de stands, '3' et '4' (façon '4'), '7' et '9' (façon '7').
  var JR = window.Joueurs, lot = null;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function entame(l) { return Object.keys(etat.fait[l]).length > 0; }
  function fini(l) { return E.ETAPES[l].every(function (s) { return etat.fait[l][s.id]; }); }
  function grands() { return !!joueur() && (cran() >= 8.8 || fini('7') || cran() >= 8 && entame('9')); }
  function petits() { return !!joueur() && cran() < 4; }
  function lotDe(porte) { return porte === '4' ? (petits() && !fini('3') ? '3' : '4') : grands() ? '9' : '7'; }
  function prendLot(l) { lot = l; age = l === '3' || l === '4' ? '4' : '7'; document.body.dataset.age = age; document.body.dataset.lot = lot; dernier = -1; }
  var NIVEAUX = { '4': [3.4, 3.8, 4, 4.3, 4.6, 4.8, 5, 5.3], '7': [5.6, 6, 6.2, 6.5, 6.8, 7, 7.3, 7.6, 7.9, 8.2], '9': GR.AGES };      // le niveau où chaque stand s'apprend d'habitude
  function avance() {                 // les stands du début ouverts d'avance
    if (!joueur() || !NIVEAUX[lot]) return 0;
    if (lot !== '9') return Math.min(etapes().length - 1, JR.avance(NIVEAUX[lot]));
    // Joueurs.avance garde une seule mémoire par série facile ou difficile : elle confondrait « 7 » et « 9 ». Même règle ici, avec sa propre mémoire.
    function compte(d) { var n = 0; while (n < 9 && NIVEAUX['9'][n] <= d - 1) n++; return n; }
    var n = Math.max(compte(cran()), Math.min(etat.niveau, compte(cran() + 1.5))); if (n > etat.niveau) { etat.niveau = n; garde(); } return n;
  }
  function aVoix() { var j = age === '7' && joueur(); return !!j && +j.age < 6; }      // un bon niveau, mais trop jeune pour lire : tout se dit

  // ---------- lire l'écran à voix haute : l'espagnol avec la voix espagnole, le français avec la voix française ----------
  var FRANCAIS = {};
  function francais(t) {
    if (!FRANCAIS.pret) { FRANCAIS.pret = 1; Object.keys(M).forEach(function (id) { FRANCAIS[M[id].fr] = 1; }); E.FALSOS.forEach(function (q) { FRANCAIS[q.vrai] = FRANCAIS[q.piege] = 1; }); ['o', 'a', 's', 'es', 'ces', 'z', 'gn', 'n', 'ar', 'er', 'ir', 'montagne', 'le fromage me plaît'].forEach(function (x) { FRANCAIS[x] = 1; }); }
    return Object.prototype.hasOwnProperty.call(FRANCAIS, t);
  }
  function lisible(el, carteEl) {      // les morceaux à dire d'un bout d'écran, dans l'ordre
    var l = [];
    function pousse(t, langue) { t = t.replace(/[«»“”]/g, ' ').replace(/\s+/g, ' ').trim(); if (!/[a-zà-ÿ0-9]/i.test(t)) return; var d = l[l.length - 1]; if (d && d.l === langue && !carteEl) d.t += (langue === 'es' && /[a-zà-ÿ]$/i.test(d.t) ? ', ' : ' ') + t; else l.push({ t: t, l: langue, e: carteEl, deja: autre() }); }
    (function va(n, es, glose, deja) {
      if (n.nodeType === 3) {
        if (autre()) { pousse(es || deja || !/[a-zà-ÿ]/i.test(n.data) ? n.data : traduit(n.data.trim()), es ? 'es' : 'fr'); return; }
        if (es || glose) { pousse(n.data, es ? 'es' : 'fr'); return; }
        n.data.split(/(«[^»]*»)/).forEach(function (x) { var q = /^«\s*([^»]*?)\s*»$/.exec(x); pousse(q ? q[1] : x, q && !francais(q[1].replace(/\u00a0/g, ' ')) ? 'es' : 'fr'); }); return;
      }
      if (n.nodeType !== 1 || /^svg$/i.test(n.tagName) || n.classList.contains('pron')) return;
      if (n.classList.contains('trou')) { pousse2(es); return; }
      var x = n.getAttribute('lang') === 'es' || es && n.tagName !== 'SMALL';
      [].forEach.call(n.childNodes, function (c) { va(c, x, glose || n.classList.contains('gloss'), deja || n.getAttribute('translate') === 'no'); });
    })(el, false, false, !!(el.closest && el.closest('[translate=no]')));
    function pousse2(es) { var d = l[l.length - 1]; if (d && d.l === (es ? 'es' : 'fr')) d.t += '…'; else l.push({ t: '…', l: es ? 'es' : 'fr' }); }
    return l.filter(function (x) { return x.t !== '…'; });
  }
  // toute la question : la consigne, ce qu'il faut lire ou écouter, puis chaque réponse, qui s'éclaire quand on la dit
  function lisTout(R) {
    var l = [FR(autre() ? $('consigne').textContent : $('consigne').textContent.replace(/[«»]/g, ''))], s = zone.querySelector('.stim');
    if (R.t === 'choix' || R.t === 'ordre') {
      if (R.oye) l.push(ES(R.oye)); else if (R.dire && !R.lireStim) l = l.concat(R.dire()); else if (s) l = l.concat(lisible(s));
      [].forEach.call(zone.querySelectorAll(R.t === 'choix' ? '.grille .carte:not([disabled])' : '.tuiles:not(.lettres) .tuile:not(.prise)'), function (c) { l = l.concat(lisible(c, c)); });
    } else if (R.t === 'fiche') l = l.concat(lisible(zone.querySelector('.corps')));
    else if (R.dire) l = l.concat(R.dire());
    dis(l);
  }

  // ---------- répétition espacée : un mot raté pèse plus lourd, un mot su s'allège ----------
  var age = null, S = null;
  function fiche(id) { var f = etat.mots[age][id]; if (!f) f = etat.mots[age][id] = { e: 0, v: 0 }; return f; }
  function su(id) { if (!M[id]) return; var f = fiche(id); f.v++; if (f.e > 0) f.e--; }
  function rate(id) { if (!M[id]) return; var f = fiche(id); f.v++; f.e = Math.min(6, f.e + 2); }
  function poids(id) { var f = etat.mots[age][id]; return f ? 1 + 2 * f.e + (f.v ? 0 : 1) : 2; }
  function tire(pool, n) {
    var p = pool.slice(), out = [], tot, w, r, i;
    while (out.length < n && p.length) {
      tot = 0; w = p.map(function (id) { var x = poids(id); tot += x; return x; }); r = Math.random() * tot;
      for (i = 0; i < p.length - 1; i++) { r -= w[i]; if (r <= 0) break; }
      out.push(p.splice(i, 1)[0]);
    }
    return out;
  }
  function autres(id, n, parmi) {
    var l = melange(parmi.filter(function (x) { return x !== id; })).slice(0, n);
    if (l.length < n) l = l.concat(melange(TH[M[id].theme].filter(function (x) { return x !== id && l.indexOf(x) < 0 && parmi.indexOf(x) < 0; })).slice(0, n - l.length));
    return l;
  }
  function etapes() { return E.ETAPES[lot]; }
  function anciens(i) {            // les mots des stands précédents qui ont été ratés
    var l = [], k; for (k = 0; k < i; k++) E.MOTS_ETAPE[lot][etapes()[k].id].forEach(function (id) { var f = etat.mots[age][id]; if (f && f.e > 0 && M[id].img && l.indexOf(id) < 0) l.push(id); });
    return l;
  }

  // ---------- petits morceaux d'écran ----------
  function maj(t) { return E.maj(t); }
  function titre(t, sous) { $('titre').innerHTML = t + (sous ? '<small>' + sous + '</small>' : ''); }
  function consigne(t) { $('consigne').textContent = t; }
  function aide(h) { var a = $('aide'); a.innerHTML = h || ''; a.hidden = !h; if (h && !CALME) { a.classList.remove('pop'); void a.offsetWidth; a.classList.add('pop'); } if (document.body.dataset.ecran === 'jeu') ajuste(); }
  function img(id, cls) { var m = M[id]; return m ? G.dessin(m.img, m.teinte, cls) : G.dessin(id, null, cls); }
  function es(t, cls) { return '<span class="es ' + (cls || '') + '" lang="es">' + t + '</span>'; }
  function pron(t) { return autre() ? '<span class="pron" translate="no">“' + sonne(t) + '”</span>' : '<span class="pron">«\u00a0' + t + '\u00a0»</span>'; }
  function fr(t) { return '<span class="fr">' + tr(t) + '</span>'; }
  function motHtml(id, o) {           // le mot espagnol ; sans voix espagnole, sa prononciation « à la française »
    o = o || {}; var m = M[id], h = '';
    if (o.img && m.img) h += img(id);
    if (!o.cache) h += es(E.conArt(id));
    if (!audible()) h += pron(E.pronArt(id));
    if (o.fr) h += fr(m.fr);
    return h;
  }
  function phraseHtml(t, f, p) { return es(t, 'phrase') + (p && !audible() ? pron(p) : '') + (f ? fr(f) : ''); }
  function grande(id, teinte) { return teinte ? G.dessin(id, teinte, 'grande') : img(id, 'grande'); }
  function bouton(k, h, label) { return '<button type="button" class="carte" data-k="' + k + '"' + (label ? ' aria-label="' + echappe(label) + '"' : '') + '>' + h + '</button>'; }
  function hautParleur() { return '<button type="button" class="hp" aria-label="Réécouter">' + HP + '</button>'; }
  function oui() { return unParmi(E.BRAVOS); }
  function pt(t) { return /[.!?…]$/.test(t) ? t : t + '.'; }
  function etiquette(t) { return '<span lang="es">' + t + '</span>'; }

  var verrou = 0;
  function verrouille(ms) { verrou = Date.now() + ms; }
  function tropTot() { return Date.now() < verrou; }
  var minuteries = [];
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function arrete() { minuteries.forEach(clearTimeout); minuteries = []; if (synth) try { synth.cancel(); } catch (e) { } parle(false); }

  function eclats(el, teintes) {               // des étoiles (ou des confettis de couleur) qui jaillissent de la bonne réponse
    if (CALME || !el) return;
    var b = el.getBoundingClientRect(), i, s, n = teintes ? 12 : 7;
    for (i = 0; i < n; i++) {
      s = document.createElement('i'); s.className = 'eclat' + (teintes ? ' papier' : ''); if (teintes) s.style.background = teintes[i % teintes.length]; else s.innerHTML = ETOILE;
      s.style.left = (b.left + b.width / 2) + 'px'; s.style.top = (b.top + b.height / 2) + 'px';
      s.style.setProperty('--dx', Math.round(Math.cos(i * 0.9) * (60 + alea(60))) + 'px'); s.style.setProperty('--dy', Math.round(Math.sin(i * 0.9) * (60 + alea(60)) - 30) + 'px');
      document.body.appendChild(s); (function (x) { setTimeout(function () { if (x.parentNode) x.parentNode.removeChild(x); }, 900); })(s);
    }
  }

  // la taille des cartes-images : la plus grande qui tient dans la zone, quel que soit l'écran
  function ajuste() {
    var g = zone.querySelector('.grille.img, .grille.memo, .rang'); if (!g) return;
    var n = g.children.length, W = g.clientWidth, H = g.clientHeight, trou = W < 500 ? 8 : 14, mieux = 0, cols = 1, c, l, t, ratio = g.classList.contains('texte') ? 0.5 : 1;
    for (c = g.classList.contains('deux') ? n : 1; c <= n; c++) { l = Math.ceil(n / c); t = Math.min((W - trou * (c - 1)) / c, (H - trou * (l - 1)) / l / ratio); if (t > mieux + 0.5) { mieux = t; cols = c; } }
    g.style.setProperty('--t', Math.max(48, Math.min(ratio < 1 ? 230 : 300, Math.floor(mieux))) + 'px'); g.style.setProperty('--c', cols); g.style.setProperty('--trou', trou + 'px');
  }

  // ---------- écrans ----------
  function ecran(nom) {
    arrete(); actif = null; redire = null; verrouille(400);          // un double toucher ne doit pas agir sur l'écran qui arrive
    document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'fin'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('reecouter').hidden = nom !== 'carte' || age !== '4' && !aVoix() || !window.speechSynthesis;
    $('maison').hidden = nom === 'accueil'; $('maison').setAttribute('aria-label', nom === 'carte' ? joueur() ? 'Retour à l’accueil' : 'Changer d’âge' : 'Revenir à la place de la fête');
    window.scrollTo(0, 0);
  }
  $('maison').addEventListener('click', function () { audio(); SON.clic(); if (document.body.dataset.ecran === 'carte') recule('carte', accueil); else recule('jeu', carte); });

  // le bouton retour du navigateur : d'un stand à la place, de la place au choix de l'âge, et ensuite seulement on quitte le jeu.
  var recul = false;
  function etape() { try { return history.state && history.state.fiesta ? history.state : null; } catch (e) { return null; } }
  function pousse(nom) { try { history.pushState({ fiesta: nom, age: age, lot: lot }, ''); } catch (e) { } }
  function recule(depuis, sinon) {
    if (recul) return;
    var st = etape();
    if (st && st.fiesta === depuis) { try { recul = true; history.back(); setTimeout(function () { recul = false; }, 800); return; } catch (e) { recul = false; } }
    sinon();
  }
  function reprend(st) { var l = st.lot || st.age, d = dernier, avant = lot; prendLot(joueur() && E.ETAPES[l] ? l : st.age === '4' ? '4' : '7'); if (avant === lot) dernier = d; carte(); }
  window.addEventListener('popstate', function () {
    var st = etape(); recul = false;
    if (!st) accueil(); else if (st.fiesta === 'jeu') { try { history.back(); } catch (e) { reprend(st); } } else reprend(st);
  });

  function fanions() {
    var large = window.innerWidth, n = Math.max(7, Math.round(large / 62));
    ['fanionsAccueil', 'fanionsCarte', 'fanionsFin'].forEach(function (id, k) { $(id).innerHTML = G.guirlande(1000, n, 26, k * 3) + G.guirlande(1000, Math.max(5, n - 3), 40, k * 3 + 4); });
  }
  function accueil() { ecran('accueil'); titre('¡Hola! La fiesta des mots'); }
  $('luzAccueil').innerHTML = G.luz(); $('luzCarte').innerHTML = G.luz(); $('luz').innerHTML = G.luz();
  $('vig4').innerHTML = G.dessin('burro') + '<i class="hp">' + HP + '</i>';
  $('vig7').innerHTML = '<i class="l">ñ</i><i class="l">¿</i><i class="l">¡</i>' + G.dessin('pina');
  [].forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { audio(); SON.clic(); if (document.body.dataset.ecran !== 'accueil' || tropTot()) return; prendLot(lotDe(b.dataset.age)); pousse('carte'); carte(); }); });

  // ---------- la place du village : un stand par leçon, un lampion s'allume à chaque stand réussi ----------
  var dernier = -1, enVol = false;
  function front() { var l = etapes(), i; for (i = avance(); i < l.length; i++) if (!etat.fait[lot][l[i].id]) return i; return l.length; }      // le premier stand à faire, à partir de ceux qui conviennent au joueur
  function prochain() { var l = etapes(), i = front(); if (i < l.length) return i; for (i = 0; i < l.length; i++) if (!etat.fait[lot][l[i].id]) return i; return l.length; }
  function poseLuz(i, vite) {
    var st = $('place').querySelector('.stand[data-i="' + Math.max(0, Math.min(etapes().length - 1, i)) + '"]'), l = $('luzCarte'); if (!st) return;
    var b = st.getBoundingClientRect(), c = $('carte').getBoundingClientRect();
    if (vite) l.classList.add('vite'); else l.classList.remove('vite');
    var lw = Math.round(Math.min(b.width, b.height) * 0.42), pu = st.querySelector('.puesto'), d = pu ? pu.getBoundingClientRect() : b;   // à droite du stand : le numéro reste lisible
    l.style.transform = 'translate(' + Math.round(Math.min(c.width - lw - 2, d.right - c.left - lw * 0.8)) + 'px,' + Math.round(b.top - c.top - b.height * 0.04) + 'px)';
    l.style.width = lw + 'px';
    if (vite) { void l.offsetWidth; l.classList.remove('vite'); }
  }
  function dessinePlace() {
    var np = prochain(), l = etapes(), h = '';
    l.forEach(function (s, k) {
      var fait = etat.fait[lot][s.id] || 0, cls = fait ? 'fait' : 'ouvert', e, et = '';
      if (fait && age === '7') { for (e = 0; e < 3; e++) et += '<i class="' + (e < fait ? 'ok' : '') + '">' + ETOILE + '</i>'; }
      h += '<button type="button" class="stand ' + cls + (k === np ? ' ici' : '') + '" data-i="' + k + '" aria-label="Stand ' + (k + 1) + ', ' + echappe(s.nom) + '\u00a0: ' + echappe(s.sujet) + (cls === 'ferme' ? ' (pas encore ouvert)' : fait ? ' (déjà réussi)' : '') + '">' +
        '<span class="dessin">' + G.puesto(s.f, s.icone, !!fait, s.icone === 'farol' ? '#ffd23f' : null) + '<span class="num">' + (cls === 'ferme' ? '<svg viewBox="-12 -12 24 24" aria-hidden="true"><rect x="-7" y="-2" width="14" height="11" rx="2.500"/><path d="M-4-2v-4a4 4 0 0 1 8 0v4" fill="none" stroke-width="2.500"/></svg>' : (k + 1)) + '</span>' + (et ? '<span class="score">' + et + '</span>' : '') + '</span>' +
        '<span class="nom">' + s.nom + '</span></button>';
    });
    $('place').innerHTML = h; $('place').dataset.n = l.length;
    poseLuz(dernier >= 0 ? dernier : np, true);
  }
  function messageCarte(t) { var p = $('motCarte'); p.textContent = t; p.hidden = !t; clearTimeout(messageCarte.t); if (t) messageCarte.t = setTimeout(function () { p.hidden = true; }, 3200); }
  var ditCarte = '';
  $('reecouter').addEventListener('click', function () { audio(); dis([FR(ditCarte)]); });
  function carte() {
    ecran('carte'); enVol = false; messageCarte('');
    var np = prochain(), l = etapes();
    titre(np >= l.length ? 'Toute la fête est allumée\u00a0!' : 'Où va Luz\u00a0?', '');
    var b = $('autre'), va = { '9': '7', '7': grands() ? '9' : '', '4': joueur() && (petits() || entame('3')) ? '3' : '', '3': '4' }[lot];      // un bouton discret mène à la série voisine
    b.hidden = !va; b.dataset.lot = va; b.textContent = { '3': 'Petits stands', '4': 'Autres stands', '7': 'Premiers stands', '9': 'Grands stands' }[va] || ''; document.body.classList.toggle('avec-autre', !!va);
    dessinePlace();
    if (np < l.length && dernier !== np) plusTard(function () { poseLuz(np); dernier = np; if (!CALME) SON.vole(); }, 500);
    if (age === '4' || aVoix()) plusTard(function () { dis([FR(ditCarte = np >= l.length ? 'Tous les lampions sont allumés\u00a0! Touche un stand pour y retourner.' : 'Touche le stand où Luz s’est posée.')]); }, 300);
  }
  $('autre').addEventListener('click', function () {
    if (tropTot() || enVol) return; audio(); SON.clic(); prendLot(this.dataset.lot); try { history.replaceState({ fiesta: 'carte', age: age, lot: lot }, ''); } catch (e) { } carte();
  });
  function choisitStand(el) {
    if (enVol || !el || tropTot()) return;
    var i = +el.dataset.i, np = prochain(), l = etapes(); audio();
    if (el.classList.contains('ferme')) {
      SON.oups(); el.classList.remove('refus'); void el.offsetWidth; el.classList.add('refus');
      messageCarte('Pas encore\u00a0! D’abord\u00a0: ' + l[np].nom + '.'); if (age === '4' || aVoix()) dis([FR('Pas encore\u00a0! Va d’abord au stand où Luz s’est posée.')]);
      return;
    }
    SON.clic(); enVol = true; arrete(); el.classList.add('choisi');
    var loin = dernier !== i; poseLuz(i); dernier = i; if (loin && !CALME) SON.vole();
    plusTard(function () { pousse('jeu'); demarre(i); }, loin && !CALME ? 950 : 250);
  }
  $('place').addEventListener('click', function (e) { choisitStand(e.target.closest('.stand')); });

  // ---------- les activités ----------
  var actif = null, redire = null, touche = null;
  function fou() { if (S) S.fous++; }                    // un toucher « dans le vide » : trop tôt, ou sur une carte déjà jouée
  zone.addEventListener('click', function (e) {
    var b = e.target.closest('button'); if (!b || b.disabled) return; audio();
    if (b.classList.contains('hp')) { if (b.dataset.dit) dis([ES(b.dataset.dit)]); else if (redire) redire(); return; }
    if (tropTot()) { fou(); return; }
    if (actif) actif(b);
  });
  $('redire').addEventListener('click', function () { audio(); SON.clic(); if (redire) redire(); });
  function perles() {
    var h = '', i; for (i = 0; i < S.tours.length; i++) h += '<i class="' + (i < S.k ? 'ok' : i === S.k ? 'ici' : '') + '"></i>';
    $('perles').innerHTML = h; $('perles').className = S.tours.length > 16 ? 'serre' : '';
  }
  function rattrape(R) {              // le mot raté revient une fois de plus avant la fin du stand
    if (!R.refaire || S.rattrapes >= 2) return;
    var r = R.refaire(); if (!r) return; r.encore = true;
    var fin = S.tours.length; if (S.tours[fin - 1].t === 'memoire') fin--;
    S.tours.splice(fin, 0, r); S.rattrapes++; perles();
  }
  // le moteur des joueurs suit l'enfant question par question : vrai du premier coup, ou non. Un stand déjà réussi, ou un mot qu'on revoit, ne compte pas ;
  // et des réponses justes à des questions bien trop faciles ne font plus monter.
  function compte(R) {
    if (!S.neuf || !joueur() || R.libre || R.encore || R.compte) return; R.compte = true;
    if (!R.fautes && cran() >= ({ '3': 5, '4': 8 }[lot] || 99)) return;
    JR.resultat(!R.fautes);
  }
  function reussi(R, el, pause) {
    compte(R);
    SON.bon(); eclats(el); S.passe = true;
    if (!R.libre) { S.notes++; if (!R.fautes) S.justes++; }
    if (R.retiens) S.retiens = R.retiens;
    if (R.mot) { if (!R.fautes) su(R.mot); garde(); }
    if (R.apres) aide(R.apres());
    if (R.apresDire) dis(R.apresDire());
    if (R.attend && aVoix()) dis(lisible($('aide')));
    if (R.attend) {                  // il y a quelque chose à lire : c'est l'enfant qui passe à la suite
      zone.classList.add('reponse'); zone.insertAdjacentHTML('beforeend', '<button type="button" class="gros pret" id="lasuite">La suite</button>');
      actif = function (b) { if (b.id === 'lasuite') { actif = null; SON.clic(); suivant(); } }; return;
    }
    plusTard(suivant, pause || (age === '4' ? 2100 : 2400));
  }
  // une erreur : on montre ce qui a été touché et son nom, puis ce qu'on cherche ; Luz le redit
  function fautif(R, pris) {
    SON.oups(); R.fautes++; S.err++; verrouille(700);
    if (R.fautes === 1 && R.mot) { rate(R.mot); garde(); rattrape(R); }
    var h = '', suite = R.secoursDire ? R.secoursDire() : R.dire ? R.dire() : [];
    if (pris && pris.mot) { pris.es = pris.es || E.conArt(pris.mot); h = '<span class="pris">' + fr('Tu as touché\u00a0:') + (pris.img ? (pris.teinte ? G.dessin(M[pris.mot].img, pris.teinte) : img(pris.mot)) : '') + es(pris.es) + (audible() ? '' : pron(pris.pron || E.pronArt(pris.mot))) + fr(pris.fr || M[pris.mot].fr) + '</span>'; }
    else if (pris && pris.texte) h = '<span class="pris">' + fr(pris.texte) + '</span>';
    var cherche = R.secours ? R.secours() : ''; if (cherche) h += '<span class="cherche">' + (h && !R.grand ? fr('On cherche\u00a0:') : '') + cherche + '</span>';
    if (h) aide(h);
    if (pris && pris.mot && age === '4') suite = [FR('Ça, c’est'), ES(pris.es + '.'), FR('Écoute encore.')].concat(R.dire ? R.dire() : []);
    if (aVoix()) suite = lisible($('aide')).concat(suite);
    dis(suite);
  }

  // découvrir : on touche chaque image (ou chaque mot), Luz dit son nom
  function jDecouvre(R) {
    var texte = age === '4' ? 'Touche chaque image pour l’écouter.' : R.sansImage ? 'Touche chaque mot pour l’écouter.' : 'Touche les images pour écouter leur nom en espagnol.', vus = {}, n = 0, parti = false;
    consigne(texte);
    zone.innerHTML = '<div class="grille img decouvre' + (R.sansImage ? ' texte' : '') + '">' + R.mots.map(function (id) {
      var m = M[id];
      return '<button type="button" class="carte" data-id="' + id + '" aria-label="' + echappe(m.fr) + '">' + (R.sansImage ? '<b lang="es">' + m.es + '</b><small>' + m.fr + '</small>' : img(id) + (age === '7' ? '<b lang="es">' + E.conArt(id) + '</b>' : '')) + '</button>';
    }).join('') + '</div>' + (age === '7' ? '<button type="button" class="gros" id="parti">C’est parti\u00a0!</button>' : '');
    ajuste();
    redire = function () { dis([FR(texte)]); };
    dis(S.k === 0 ? [ES('¡Hola!')].concat(age === '4' ? [FR((S.lieu.dit || '') + ' ' + texte)] : []) : age === '4' ? [FR(texte)] : []);
    actif = function (b) {
      if (b.id === 'parti') {
        if (parti) return;
        if (n < R.mots.length && !etat.fait[lot][S.lieu.id]) {       // première visite : chaque mot s'écoute une fois
          SON.oups(); aide(fr(R.sansImage ? 'Touche d’abord chaque mot pour l’écouter.' : 'Touche d’abord chaque image pour écouter son nom.'));
          [].forEach.call(zone.querySelectorAll('.carte:not(.vu)'), function (c) { c.classList.add('indice'); });
          return;
        }
        parti = true; S.passe = true; SON.clic(); suivant(); return;
      }
      var id = b.dataset.id; if (!id || parti) return;
      SON.carte(); b.classList.remove('saute', 'indice'); void b.offsetWidth; b.classList.add('vu'); b.classList.add('saute');
      aide(motHtml(id, { fr: 1 })); dis([ES(E.conArt(id))]);
      if (!vus[id]) { vus[id] = 1; n++; }
      if (n === R.mots.length) { if (age === '4') { parti = true; S.passe = true; plusTard(function () { eclats(b); SON.bon(); }, 900); plusTard(suivant, 2200); } else $('parti').classList.add('pret'); }
    };
  }

  // choisir : une question (entendue, lue ou montrée) et plusieurs réponses, en images ou en mots
  function jChoix(R) {
    var fini = false;
    consigne(typeof R.consigne === 'function' ? R.consigne() : R.consigne);
    var stim = typeof R.stim === 'function' ? R.stim() : R.stim;
    zone.innerHTML = (stim ? '<div class="stim">' + stim + '</div>' : '') + '<div class="grille ' + (R.img ? 'img' : 'etiq') + (R.long ? ' long' : '') + (R.cls ? ' ' + R.cls : '') + '">' + R.opts.map(function (o) { return bouton(o.k, o.h, o.label); }).join('') + '</div>';
    ajuste();
    function annonce(premier) {
      var l = R.dire ? R.dire() : [];
      if (premier && R.fr4 && age === '4' && !S.dit[R.fr4]) { S.dit[R.fr4] = 1; l = [FR(R.fr4)].concat(l); }
      dis(l);
      if (R.ecrit && !audible()) aide(R.ecrit());
    }
    $('redire').hidden = !R.dire; redire = function () { annonce(false); };
    annonce(true);
    actif = function (b) {
      var k = b.dataset.k; if (k === undefined) return;
      if (fini) { if (k !== R.bon) fou(); return; }
      if (R.libre || k === R.bon) {
        fini = true; R.choisi = k; b.classList.add('oui'); [].forEach.call(zone.querySelectorAll('.carte'), function (c) { c.classList.remove('indice'); if (c !== b) c.classList.add('pale'); });
        reussi(R, b);
      } else {
        b.classList.add('non'); b.disabled = true; fautif(R, R.opts.filter(function (o) { return o.k === k; })[0]);
        if (age === '4' || R.fautes >= 2) { var j = zone.querySelector('.carte[data-k="' + R.bon + '"]'); if (j) j.classList.add('indice'); }
      }
    };
  }

  // remettre en ordre : les lettres d'un mot, les mots d'une phrase ou les répliques d'un dialogue
  function jOrdre(R) {
    var fini = false, pos = 0, ici = 0, tuiles = [], essais = 0;
    R.pieces.concat(R.extras || []).forEach(function (t, i) { tuiles.push({ t: t, i: i }); }); tuiles = melange(tuiles);
    while (essais++ < 8 && tuiles.slice(0, R.pieces.length).map(function (x) { return x.t; }).join('|') === R.pieces.join('|')) tuiles = melange(tuiles);
    consigne(R.consigne);
    zone.innerHTML = '<div class="stim">' + R.stim + '</div><div class="cases ' + R.genre + '" aria-label="Ta réponse">' + R.pieces.map(function () { return '<span class="case"></span>'; }).join('') + '</div>' +
      '<div class="tuiles ' + R.genre + '">' + tuiles.map(function (x) { return '<button type="button" class="tuile" data-t="' + echappe(x.t) + '" lang="es">' + x.t + '</button>'; }).join('') + '</div>';
    var cases = zone.querySelectorAll('.case');
    $('redire').hidden = !(R.dire || R.secoursDire); redire = function () { dis(R.dire ? R.dire() : R.secoursDire()); };
    if (R.dire) dis(R.dire());
    actif = function (b) {
      if (fini || !b.classList.contains('tuile')) return;
      if (b.dataset.t === R.pieces[pos]) {
        b.classList.add('prise'); b.disabled = true; cases[pos].innerHTML = '<span lang="es">' + R.pieces[pos] + '</span>' + (R.sous ? '<small>' + R.sous[pos] + '</small>' : ''); cases[pos].classList.add('pleine'); SON.pose(pos); pos++; ici = 0;
        if (R.genre === 'repliques') dis([ES(R.pieces[pos - 1])]);
        [].forEach.call(zone.querySelectorAll('.tuile'), function (t) { t.classList.remove('indice'); });
        if (pos === R.pieces.length) { fini = true; cases[0].parentNode.classList.add('oui'); [].forEach.call(zone.querySelectorAll('.tuile:not(.prise)'), function (t) { t.classList.add('pale'); t.disabled = true; }); zone.querySelector('.tuiles').classList.add('vide'); reussi(R, cases[0].parentNode, R.genre === 'repliques' ? 3600 : 2700); }
      } else {
        b.classList.remove('tremble'); void b.offsetWidth; b.classList.add('tremble'); ici++;
        var quoi = R.genre === 'lettres' ? 'La bonne lettre brille.' : R.genre === 'mots' ? 'Le bon mot brille.' : 'La bonne réplique brille.';
        fautif(R, { texte: R.pq && R.pq[b.dataset.t] ? '«\u00a0<b lang="es">' + b.dataset.t + '</b>\u00a0» ne sert pas ici. ' + R.pq[b.dataset.t] : R.genre === 'repliques' ? (pos ? 'Ce n’est pas la réplique suivante. ' : 'Ce n’est pas la première réplique. ') + (ici >= 2 ? quoi : 'Qui parle d’abord\u00a0? Qui répond\u00a0?')
          : (pos ? 'Après «\u00a0<b lang="es">' + R.pieces[pos - 1] + '</b>\u00a0», ce' : 'Ce') + ' n’est pas «\u00a0<b lang="es">' + b.dataset.t + '</b>\u00a0». ' + (ici >= 2 ? quoi : audible() && (R.dire || R.secoursDire) ? 'Écoute encore.' : 'Cherche encore.') });
        if (ici >= 2) { var j = [].filter.call(zone.querySelectorAll('.tuile:not(.prise)'), function (t) { return t.dataset.t === R.pieces[pos]; })[0]; if (j) j.classList.add('indice'); }
      }
    };
    touche = function (c) { var t = [].filter.call(zone.querySelectorAll('.tuiles.lettres .tuile:not(.prise)'), function (x) { return x.dataset.t === c.toLowerCase() || x.dataset.t === c; })[0]; if (t) actif(t); };
  }

  // mémoire : une carte montre l'image, l'autre dit le mot
  function jMemoire(R) {
    var jeu = [], ouvertes = [], trouves = 0, bloque = false, texte = 'Retourne deux cartes\u00a0: trouve l’image et le mot qui va avec.';
    R.mots.forEach(function (id) { jeu.push({ id: id, g: 'img' }, { id: id, g: 'son' }); }); jeu = R.cartes = melange(jeu);
    consigne(age === '4' ? 'Trouve l’image et son mot.' : texte);
    zone.innerHTML = '<div class="grille memo">' + jeu.map(function (q, j) { return '<button type="button" class="carte memo" data-j="' + j + '" aria-label="Carte ' + (j + 1) + '"><span class="dos">' + G.dessin('farol', ['#e8423c', '#3f8fe0', '#3fae5a', '#ff8a1f'][j % 4]) + '</span><span class="face"></span></button>'; }).join('') + '</div>';
    ajuste();
    $('redire').hidden = false; redire = function () { dis([FR(texte)]); };
    if (age === '4') dis([FR(texte)]);
    actif = function (b) {
      if (!b.classList.contains('memo') || b.classList.contains('ouverte')) return;
      if (bloque) { fou(); return; }
      var q = jeu[+b.dataset.j];
      b.querySelector('.face').innerHTML = q.g === 'img' ? img(q.id) : (audible() ? '<i class="hp">' + HP + '</i>' : es(E.conArt(q.id)) + pron(E.pronArt(q.id)));
      b.classList.add('ouverte'); SON.carte(); dis([ES(E.conArt(q.id))]); ouvertes.push(b);
      if (ouvertes.length < 2) return;
      var a = jeu[+ouvertes[0].dataset.j], paire = ouvertes;
      ouvertes = [];
      if (a.id === q.id) {
        paire.forEach(function (x) { x.classList.add('paire'); }); trouves++; su(q.id); garde(); aide(motHtml(q.id, { img: 1, fr: 1 }));
        plusTard(function () { SON.bon(); eclats(b); }, 350);
        if (trouves === R.mots.length) { S.passe = true; plusTard(suivant, 2300); }
      } else { bloque = true; plusTard(function () { paire.forEach(function (x) { x.classList.remove('ouverte'); }); bloque = false; }, 1500); }
    };
  }

  // la piñata : Luz dit une couleur, on touche la piñata de cette couleur, elle éclate
  function jPinata(R) {
    var file = R.file = melange(R.couleurs), k = 0, ici = 0, attend = false;
    function texte() { return audible() ? 'Écoute Luz, et touche la piñata de la bonne couleur.' : 'Lis la couleur, et touche la bonne piñata.'; }
    consigne(texte());
    zone.innerHTML = '<div class="corde" aria-hidden="true"></div><div class="rang pinatas">' + melange(R.couleurs).map(function (id, j) {
      return '<button type="button" class="pin" data-k="' + id + '" aria-label="Piñata ' + echappe(M[id].fr) + '" style="--d:' + (j % 3) + '">' + G.pinata(M[id].hex) + '</button>';
    }).join('') + '</div>';
    ajuste();
    function annonce(premier) {
      var id = file[k], l = [ES('¡' + maj(M[id].es) + '!')];
      if (premier && age === '4' && !S.dit.pinata) { S.dit.pinata = 1; l = [FR('Écoute la couleur, et touche la bonne piñata.')].concat(l); }
      R.bon = id; dis(l);
      if (!audible()) aide(motHtml(id));
    }
    $('redire').hidden = false; redire = function () { annonce(false); };
    annonce(true);
    actif = function (b) {
      var id = b.dataset.k, bon = file[k]; if (!id || !b.classList.contains('pin')) return;
      if (attend) { fou(); return; }
      if (id === bon) {
        b.classList.add('eclate'); b.disabled = true; SON.pan(); eclats(b, [M[id].hex, '#ffd23f', '#fff', M[id].hex]);
        [].forEach.call(zone.querySelectorAll('.pin'), function (x) { x.classList.remove('indice'); });
        if (!ici) su(id); garde(); aide(motHtml(id, { fr: 1 })); k++; ici = 0;
        if (k === file.length) { dis([ES(oui())]); reussi(R, null, 2000); }
        else { attend = true; plusTard(function () { attend = false; annonce(false); }, 1500); }
      } else {
        b.classList.remove('tremble'); void b.offsetWidth; b.classList.add('tremble');
        if (!ici) rate(bon); ici++;
        SON.oups(); R.fautes++; S.err++; verrouille(700); garde();
        aide('<span class="pris">' + fr('Tu as touché\u00a0:') + es(M[id].es) + (audible() ? '' : pron(M[id].pron)) + fr(M[id].fr) + '</span><span class="cherche">' + fr('On cherche\u00a0:') + motHtml(bon) + (ici >= 2 ? fr(M[bon].fr) : '') + '</span>');
        dis(age === '4' ? [FR('Ça, c’est'), ES(M[id].es + '.'), FR('Écoute encore.'), ES(M[bon].es)] : [ES(M[bon].es)]);
        if (age === '4' || ici >= 2) { var j = zone.querySelector('.pin[data-k="' + bon + '"]'); if (j) j.classList.add('indice'); }
      }
    };
  }

  // le panier : on y range ce que Luz demande (tous les fruits d'une sorte à 4 ans, le bon nombre à 7 ans)
  function jPanier(R) {
    var fruits = [], dedans = 0, fini = false, tous = R.mode === 'tous', m = M[R.mot], demande = E.pide(R.mot, R.n, tous), j;
    for (j = 0; j < R.total; j++) fruits.push(R.mot);
    R.autres.forEach(function (o) { for (j = 0; j < o.n; j++) fruits.push(o.id); });
    fruits = melange(fruits);
    function texte() { return tous ? 'Mets dans le panier ce que Luz demande.' : audible() ? 'Écoute la commande, remplis le panier, puis touche le panier.' : 'Lis la commande, remplis le panier, puis touche le panier.'; }
    consigne(texte());
    zone.innerHTML = '<div class="stim">' + (tous && audible() ? '' : '<p class="replique petit" lang="es">' + demande + '</p>') + '</div>' +
      '<div class="etal">' + fruits.map(function (id, i) { return '<button type="button" class="fruit" data-id="' + id + '" data-i="' + i + '" aria-label="' + echappe(M[id].fr) + '" aria-pressed="false">' + img(id) + '</button>'; }).join('') + '</div>' +
      '<button type="button" class="panier' + (tous ? ' seul' : '') + '" id="panier" aria-label="Le panier">' + G.dessin('cesta') + '<span class="dans"></span><b class="compte">0</b></button>';
    function annonce(premier) {
      var l = [ES(demande)];
      if (premier && age === '4' && !S.dit.panier) { S.dit.panier = 1; l = [FR('Écoute ce que Luz demande, et touche tous les fruits qu’elle veut.')].concat(l); }
      dis(l);
      if (!audible() && tous) aide(es(demande, 'phrase') + pron(m.pron) + fr(m.fr));
    }
    function majPanier() {
      var h = '', i; for (i = 0; i < dedans; i++) h += img(R.mot);
      zone.querySelector('.dans').innerHTML = h; zone.querySelector('.compte').textContent = dedans; $('panier').classList.toggle('plein', dedans > 0);
    }
    function gagne(el) {
      fini = true; R.bon = String(R.n); $('panier').classList.add('oui'); [].forEach.call(zone.querySelectorAll('.fruit:not(.dedans)'), function (x) { x.classList.add('pale'); x.disabled = true; });
      reussi(R, el || $('panier'), 2900);
    }
    R.dire = function () { return [ES(demande)]; }; R.secours = function () { return es(demande, 'phrase') + fr(m.fr); };
    $('redire').hidden = false; redire = function () { annonce(false); };
    annonce(true);
    actif = function (b) {
      if (fini) return;
      if (b.id === 'panier') {
        if (tous) { SON.clic(); aide(fr('Touche les fruits\u00a0: ils sautent dans le panier.')); return; }
        if (dedans === R.n) { gagne(); return; }
        fautif(R, { texte: (dedans ? 'Il y a ' + dedans + ' dans le panier. ' : 'Le panier est vide. ') + 'Luz en veut <b lang="es">' + M['n' + R.n].es + '</b>' + (R.fautes >= 1 ? ' (' + R.n + ')' : '') + '. ' + (dedans > R.n ? 'Touche un fruit du panier pour l’enlever.' : 'Ajoute des fruits.') });
        return;
      }
      var id = b.dataset.id; if (!id) return;
      if (b.classList.contains('dedans')) {
        if (tous) return;
        b.classList.remove('dedans'); b.setAttribute('aria-pressed', 'false'); dedans--; SON.carte(); majPanier(); return;
      }
      if (id !== R.mot) {
        b.classList.remove('tremble'); void b.offsetWidth; b.classList.add('tremble');
        fautif(R, { mot: id, img: true }); return;
      }
      b.classList.add('dedans'); b.setAttribute('aria-pressed', 'true'); SON.pose(dedans); dedans++; majPanier();
      if (tous) { b.disabled = true; if (dedans === R.total) gagne(b); }
    };
  }

  // répéter après Luz : elle dit le mot, puis c'est à l'enfant
  function jRepete(R) {
    var fini = false, pret = false, t = R.es, texte = 'Écoute Luz, puis répète tout haut.';
    consigne(audible() ? texte : 'Lis le mot tout haut avec un grand.');
    zone.innerHTML = '<div class="stim">' + grande(R.img) + '<p class="gloss">' + es(t) + (audible() ? '' : pron(R.pron)) + fr(R.fr) + '</p></div>' +
      '<button type="button" class="gros atoi" id="atoi" disabled><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 9c2 6 12 6 14 0M5 9c2-3 12-3 14 0" fill="none"/><path d="M9 13.500c1 2 5 2 6 0" fill="none"/></svg><span>Écoute…</span></button>';
    function annonce(premier) {
      var l = [ES(t)];
      if (premier && age === '4' && !S.dit.repete) { S.dit.repete = 1; l = [FR('Écoute bien, puis répète comme Luz.')].concat(l).concat([FR('À toi\u00a0!')]); }
      dis(l);
    }
    $('redire').hidden = false; redire = function () { annonce(false); };
    annonce(true);
    plusTard(function () { pret = true; var b = $('atoi'); if (!b) return; b.disabled = false; b.classList.add('pret'); b.querySelector('span').textContent = 'À toi\u00a0! Puis touche ici'; }, audible() ? 1700 : 600);
    actif = function (b) {
      if (b.id !== 'atoi' || fini || !pret) return;
      fini = true; S.passe = true; b.classList.remove('pret'); b.classList.add('fait'); b.querySelector('span').textContent = oui(); b.querySelector('span').lang = 'es';
      SON.bon(); eclats(b); if (R.mot) { su(R.mot); garde(); }
      dis([ES(b.querySelector('span').textContent + ' ' + t)]);
      plusTard(suivant, 2300);
    };
  }

  // la comptine à gestes : ligne après ligne, puis en entier
  function jComptine(R) {
    var C = E.COMPTINE, k = 0, entier = false, fini = false;
    consigne(age === '4' ? 'Fais les gestes avec Luz.' : 'Lis, écoute et fais les gestes.');
    zone.innerHTML = '<div class="comptine"><div class="geste" id="geste"></div><div class="vers"><p class="ligne" id="ligne" lang="es"></p><p class="pron" id="lignePron" hidden></p><p class="fr" id="ligneFr"></p><p class="mouv" id="mouv"></p></div></div>' +
      '<div class="pas" id="pas" aria-hidden="true">' + C.map(function () { return '<i></i>'; }).join('') + '</div>' +
      '<div class="choix"><button type="button" class="gros clair" id="encore">' + HP + '<span>Encore</span></button><button type="button" class="gros" id="suite">La suite</button></div>';
    function montre(muet) {
      var l = C[k];
      $('geste').innerHTML = G.dessin(l.img); $('ligne').textContent = l.es; $('ligneFr').textContent = l.fr; $('mouv').textContent = l.geste;
      if (autre()) $('lignePron').setAttribute('translate', 'no'); $('lignePron').textContent = autre() ? '“' + sonne(l.pron) + '”' : '«\u00a0' + l.pron + '\u00a0»'; $('lignePron').hidden = audible();
      [].forEach.call($('pas').children, function (x, i) { x.className = i < k ? 'ok' : i === k ? 'ici' : ''; });
      if (!CALME) { $('geste').classList.remove('saute'); void $('geste').offsetWidth; $('geste').classList.add('saute'); }
      SON.air(l.notes);
      if (!muet) dis([ES(l.es)].concat(age === '4' && !entier ? [FR(l.geste)] : []));
    }
    function tout() {
      entier = true; k = 0; $('suite').disabled = true; $('encore').disabled = true; consigne('Toute la comptine\u00a0! Fais les gestes.');
      zone.querySelector('.comptine').classList.add('entier');
      (function pasApas() {
        montre(false);
        plusTard(function () {
          if (k < C.length - 1) { k++; pasApas(); return; }
          $('suite').disabled = false; $('encore').disabled = false; $('suite').textContent = '¡Bravo!'; $('suite').lang = 'es'; $('suite').classList.add('pret'); fini = true; S.passe = true; eclats($('geste')); SON.bon();
        }, audible() ? 3300 : 2400);
      })();
    }
    $('redire').hidden = true;
    montre(true); dis((age === '4' && !S.dit.comptine ? [FR('Voici une comptine. Écoute, et fais les gestes avec tes mains.')] : []).concat([ES(C[0].es)]).concat(age === '4' ? [FR(C[0].geste)] : [])); S.dit.comptine = 1;
    actif = function (b) {
      if (b.id === 'encore') { if (fini) { fini = false; $('suite').classList.remove('pret'); tout(); } else montre(false); return; }
      if (b.id !== 'suite') return;
      SON.clic();
      if (fini) { suivant(); return; }
      if (k < C.length - 1) { k++; montre(false); if (k === C.length - 1) $('suite').textContent = 'Tout en entier\u00a0!'; }
      else tout();
    };
  }

  // la dictée : un clavier à l'écran, avec la ñ, les accents et les signes à l'envers
  function jDictee(R) {
    var saisi = '', fini = false, but = R.es, max = but.length + 3, rangs = E.TECLAS;
    function texte() { return audible() ? 'Écoute, et écris le mot en espagnol.' : 'Écris en espagnol le mot qui veut dire\u00a0: ' + R.fr + '.'; }
    consigne(texte());
    zone.innerHTML = '<div class="stim dict">' + (R.img ? grande(R.img) : '') + '<p class="gloss">' + (audible() ? hautParleur() : '') + '<span>' + R.fr + '</span>' + (audible() ? '' : pron(R.pron)) + '</p></div>' +
      '<div class="ecrit" id="ecrit" aria-label="Ce que tu écris" aria-live="polite"></div>' +
      '<div class="clavier">' + rangs.map(function (l, i) { return '<div class="rangee r' + i + '">' + l.split(' ').map(function (c) { return '<button type="button" class="t" data-c="' + c + '" lang="es">' + c + '</button>'; }).join('') +
        (i === 2 ? '<button type="button" class="t large" data-c="efface" aria-label="Effacer une lettre"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 6h11v12H9l-6-6zM12 9.500l5 5M17 9.500l-5 5" fill="none"/></svg></button>' : '') +
        (i === 3 ? '<button type="button" class="t large" data-c=" " aria-label="Espace">espace</button><button type="button" class="t large ok" data-c="ok">OK</button>' : '') + '</div>'; }).join('') + '</div>';
    function montre(faux) {
      var h = '', i; for (i = 0; i < Math.max(but.length, saisi.length); i++) h += '<span class="l' + (i < saisi.length ? ' pleine' : '') + (faux && i < saisi.length && saisi.charAt(i).toLowerCase() !== but.charAt(i).toLowerCase() ? ' faux' : '') + (but.charAt(i) === ' ' && i >= saisi.length ? ' blanc' : '') + '">' + (saisi.charAt(i) === ' ' ? '\u00a0' : saisi.charAt(i)) + '</span>';
      $('ecrit').innerHTML = h; $('ecrit').classList.toggle('long', but.length > 9);
    }
    function sansAccent(t) { return t.toLowerCase().replace(/[áéíóúüñ]/g, function (c) { return { 'á': 'a', 'é': 'e', 'í': 'i', 'ó': 'o', 'ú': 'u', 'ü': 'u', 'ñ': 'n' }[c]; }); }
    function valide() {
      if (saisi.toLowerCase() === but.toLowerCase()) {
        fini = true; saisi = but; montre(); $('ecrit').classList.add('oui'); zone.querySelector('.clavier').classList.add('pale'); reussi(R, $('ecrit'), 2600); return;
      }
      montre(true);
      var quoi = !saisi ? 'Écris d’abord le mot avec les touches.' : sansAccent(saisi) === sansAccent(but) ? 'Presque\u00a0! Regarde bien les accents et la ñ.' : saisi.length !== but.length ? 'Le mot a ' + but.length + ' lettres. Les cases rouges sont à changer.' : 'Les cases rouges sont à changer.';
      if (!saisi) { SON.oups(); aide(fr(quoi)); return; }
      fautif(R, { texte: quoi });
      if (R.fautes >= 2) aide('<span class="pris">' + fr(quoi) + '</span><span class="cherche">' + fr('Recopie\u00a0:') + es(but) + '</span>');
    }
    function frappe(c) {
      if (fini) return;
      if (c === 'ok') { valide(); return; }
      if (c === 'efface') { saisi = saisi.slice(0, -1); SON.carte(); montre(); return; }
      if (saisi.length >= max) { SON.oups(); return; }
      saisi += (but.charAt(saisi.length) === c.toUpperCase() && c !== c.toUpperCase()) ? c.toUpperCase() : c; SON.pose(saisi.length); montre();
    }
    montre();
    $('redire').hidden = !audible(); redire = function () { dis([ES(but)]); };
    R.dire = function () { return [ES(but)]; }; dis([ES(but)]);
    actif = function (b) { if (b.dataset.c !== undefined) frappe(b.dataset.c); };
    var accent = false;              // un clavier d'ordinateur : l'apostrophe (ou la touche morte de l'accent) puis la voyelle donne « á », le tilde puis n donne « ñ »
    touche = function (c, e) {
      if (c === 'Dead' || c === '\'' || c === '´' || c === '~' || c === '`') { accent = true; if (e) e.preventDefault(); return; }
      if (accent && c.length === 1) { accent = false; c = { a: 'á', e: 'é', i: 'í', o: 'ó', u: 'ú', n: 'ñ' }[c.toLowerCase()] || c; }
      if ((c === 'Enter' || c === ' ') && document.activeElement && document.activeElement.tagName === 'BUTTON') return;      // la touche Entrée appuie déjà sur le bouton choisi
      if (c === 'Backspace') frappe('efface'); else if (c === 'Enter') frappe('ok'); else if (c.length === 1 && /[a-zñáéíóúü¿¡?! ]/i.test(c)) frappe(c.toLowerCase()); else return;
      if (e) e.preventDefault();
    };
  }

  // une fiche : une règle ou une découverte, avec des exemples à écouter
  function jFiche(R) {
    var f = E.FICHAS[R.fiche] || GR.FICHAS[R.fiche], parti = false;
    consigne('Lis la leçon avec Luz, et touche les exemples pour les écouter.');
    zone.innerHTML = '<div class="fiche">' + (f.img ? G.dessin(f.img, f.img === 'farol' ? '#ff8a1f' : null) : '<div class="signes" aria-hidden="true">' + (f.signe ? f.signe : R.fiche === 'signos' ? '¿ ¡' : R.fiche === 'acentos' ? 'á é í ó ú' : 'ser · tener') + '</div>') +
      '<div class="corps"><h3>' + f.titre + '</h3><p>' + tr(f.texte.replace(/« /g, '«\u00a0').replace(/ »/g, '\u00a0»')) + '</p><div class="exemples">' + f.ex.map(function (x) { var e = autre() ? x.split(' = ') : [x]; return '<button type="button" class="hp ex" data-dit="' + echappe(e[0].replace(/[→=]/g, ',')) + '">' + HP + '<span lang="es">' + e[0] + '</span>' + (e[1] ? '<span>= ' + e[1] + '</span>' : '') + '</button>'; }).join('') + '</div></div></div>' +
      '<button type="button" class="gros pret" id="compris">J’ai compris\u00a0!</button>';
    $('redire').hidden = true;
    actif = function (b) { if (b.id !== 'compris' || parti) return; parti = true; S.passe = true; SON.clic(); suivant(); };
  }
  var JEUX = { decouvre: jDecouvre, choix: jChoix, ordre: jOrdre, memoire: jMemoire, pinata: jPinata, panier: jPanier, repete: jRepete, comptine: jComptine, dictee: jDictee, fiche: jFiche };
  document.addEventListener('keydown', function (e) {       // au clavier : taper les lettres du mot
    if (document.body.dataset.ecran !== 'jeu' || !touche || e.ctrlKey || e.metaKey || e.altKey) return;
    if (tropTot()) return;
    audio(); touche(e.key, e);
  });

  // ---------- la fabrique des tours ----------
  var F = {};
  // écouter, toucher la bonne image
  F.touche = function (id, parmi, n) {
    return { t: 'choix', img: true, mot: id, bon: id, opts: melange([id].concat(autres(id, n - 1, parmi))).map(function (x) { return { k: x, h: img(x), label: M[x].fr, mot: x, img: true }; }),
      consigne: function () { return audible() ? 'Écoute, et touche la bonne image.' : 'Lis le mot, et touche la bonne image.'; }, fr4: 'Écoute bien, et touche la bonne image.', dire: function () { return [ES(E.conArt(id))]; }, ecrit: function () { return motHtml(id); },
      secours: function () { return motHtml(id); }, secoursDire: function () { return [FR('Écoute encore.'), ES(E.conArt(id))]; }, apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [ES(oui() + ' ' + pt(maj(E.conArt(id))))]; },
      refaire: function () { return F.touche(id, parmi, n); } };
  };
  F.lire = function (id, pool) {
    return { t: 'choix', mot: id, bon: id, stim: grande(id), opts: melange([id].concat(autres(id, 3, pool))).map(function (x) { return { k: x, h: etiquette(E.conArt(x)), mot: x }; }), consigne: 'Regarde l’image, et touche son nom.', long: M[id].theme === 'tiempo',
      secours: function () { return motHtml(id, { cache: 1, fr: 1 }); }, secoursDire: function () { return [ES(E.conArt(id))]; }, apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [ES(oui() + ' ' + pt(maj(E.conArt(id))))]; },
      refaire: function () { return F.lire(id, pool); } };
  };
  F.ecoute = function (id, pool) {
    var texte = !M[id].img;
    return { t: 'choix', mot: id, bon: id, stim: function () { return audible() ? hautParleur() : texte ? '<p class="replique">' + M[id].fr + '</p>' : grande(id); }, long: M[id].theme === 'tiempo',
      opts: melange([id].concat(autres(id, 3, pool))).map(function (x) { return { k: x, h: etiquette(E.conArt(x)), mot: x }; }),
      consigne: function () { return audible() ? 'Écoute, et touche le mot que tu entends.' : texte ? 'Touche le mot espagnol.' : 'Regarde, et touche le bon mot.'; }, dire: function () { return [ES(E.conArt(id))]; },
      secours: function () { return motHtml(id, { img: 1, cache: 1, fr: 1 }); }, apres: function () { return motHtml(id, { img: 1, fr: 1 }); }, apresDire: function () { return [ES(oui())]; },
      refaire: function () { return F.ecoute(id, pool); } };
  };
  F.ecris = function (id) {           // les lettres du mot, à remettre dans l'ordre
    var m = M[id];
    return { t: 'ordre', genre: 'lettres', mot: id, pieces: m.es.split(''), stim: (m.img ? grande(id) : '') + '<p class="gloss">' + m.fr + '</p>', consigne: 'Écris le mot\u00a0: touche les lettres dans l’ordre.',
      dire: function () { return [ES(m.es)]; }, apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [ES(oui() + ' ' + maj(E.conArt(id)) + '.')]; }, refaire: function () { return F.ecris(id); } };
  };
  function ecrivable(max) { return function (x) { return /^[a-zñáéíóú]+$/.test(M[x].es) && M[x].es.length >= 3 && M[x].es.length <= max; }; }
  F.frase = function (q, entend, extras, image) {
    return { t: 'ordre', genre: 'mots', mot: null, pieces: q[0].split(' '), extras: extras || null, stim: (image ? grande(image) : '') + '<p class="gloss">«\u00a0' + q[1] + '\u00a0»</p>', consigne: 'Fais la phrase\u00a0: touche les mots dans l’ordre.',
      dire: entend ? function () { return [ES(q[0])]; } : null, secoursDire: function () { return [ES(q[0])]; }, apres: function () { return phraseHtml(q[0], q[1]); }, apresDire: function () { return [ES(oui() + ' ' + q[0])]; },
      retiens: '<b lang="es">' + q[0] + '</b> «\u00a0' + q[1] + '\u00a0»' };
  };
  F.dialogo = function (nom) {
    var d = E.DIALOGOS[nom] || GR.DIALOGOS[nom.slice(2)];
    return { t: 'ordre', genre: 'repliques', mot: null, pieces: d.l.map(function (x) { return x[0]; }), sous: d.l.map(function (x) { return x[1]; }), stim: '<p class="gloss">' + d.titre + '</p>', consigne: 'Remets le dialogue dans l’ordre\u00a0: qui parle d’abord\u00a0?',
      apres: function () { return fr('Le dialogue est dans l’ordre. Lis-le à deux voix\u00a0!'); }, apresDire: function () { return [ES(oui())]; }, retiens: '<b lang="es">' + d.l[0][0] + ' — ' + d.l[1][0] + '</b>' };
  };
  F.signos = function (q) {           // la phrase bien ponctuée, parmi deux fautes
    var t = q[0], ouvre = t.charAt(0), ferme = t.slice(-1), nu = t.slice(1, -1), o = [{ k: 'a', h: etiquette(t) }, { k: 'b', h: etiquette(nu + ferme), texte: 'Il manque le signe à l’envers au début\u00a0: <b lang="es">' + ouvre + '</b>' }, { k: 'c', h: etiquette(ferme + nu + ouvre), texte: 'Les deux signes sont inversés\u00a0: celui qui a la tête en bas se met au début.' }];
    return { t: 'choix', long: true, mot: null, bon: 'a', stim: '<p class="gloss">«\u00a0' + q[1] + '\u00a0»</p>', consigne: 'Quelle phrase est bien écrite\u00a0?', opts: melange(o), dire: function () { return [ES(t)]; },
      secours: function () { return fr('Le signe à l’envers ouvre la phrase, le signe à l’endroit la ferme.'); }, apres: function () { return phraseHtml(t, q[1]); }, apresDire: function () { return [ES(t)]; }, retiens: '<b lang="es">' + t + '</b> «\u00a0' + q[1] + '\u00a0»' };
  };
  var NOMS_COULEUR = ['globo', 'flor', 'sombrero', 'camiseta'];
  F.acuerdo = function (k) {          // l'article, le nom et la couleur vont ensemble
    var nom = NOMS_COULEUR[k % 4], c = unParmi(['rojo', 'amarillo', 'morado', 'blanco', 'negro'].filter(function (x) { return x !== F.acuerdo.avant; })), m = M[nom], C = M[c], autreArt = m.g === 'm' ? 'la' : 'el', autreC = m.g === 'm' ? C.f : C.es, bon = E.acuerdo(nom, c);
    F.acuerdo.avant = c;
    function faute(t, quoi) { return { k: t, h: etiquette(t), texte: quoi }; }
    var genre = '«\u00a0<b lang="es">' + m.es + '</b>\u00a0» est ' + (m.g === 'm' ? 'masculin' : 'féminin') + '\u00a0: ';
    return { t: 'choix', mot: nom, bon: bon, stim: G.dessin(m.img, C.hex, 'grande') + '<p class="gloss">' + m.fr + ' ' + (m.fr.indexOf('la ') === 0 && C.fr === 'blanc' ? 'blanche' : m.fr.indexOf('la ') === 0 && C.fr === 'violet' ? 'violette' : m.fr.indexOf('la ') === 0 && C.fr === 'noir' ? 'noire' : C.fr) + '</p>', consigne: 'Touche l’étiquette où tout s’accorde.',
      opts: melange([{ k: bon, h: etiquette(bon) }, faute(E.el(m) + ' ' + m.es + ' ' + autreC, genre + 'la couleur s’écrit «\u00a0<b lang="es">' + E.couleur(c, nom) + '</b>\u00a0».'), faute(autreArt + ' ' + m.es + ' ' + E.couleur(c, nom), genre + 'on dit «\u00a0<b lang="es">' + E.el(m) + ' ' + m.es + '</b>\u00a0».'), faute(autreArt + ' ' + m.es + ' ' + autreC, genre + 'on dit «\u00a0<b lang="es">' + E.el(m) + ' ' + m.es + '</b>\u00a0».')]),
      secours: function () { return fr(m.g === 'm' ? 'Masculin\u00a0: «\u00a0el\u00a0», et la couleur en «\u00a0o\u00a0».' : 'Féminin\u00a0: «\u00a0la\u00a0», et la couleur en «\u00a0a\u00a0».'); }, secoursDire: function () { return [ES(bon)]; },
      apres: function () { return phraseHtml(E.fraseColor(nom, c), ''); }, apresDire: function () { return [ES(oui() + ' ' + E.fraseColor(nom, c))]; }, retiens: '<b lang="es">' + bon + '</b>' };
  };
  F.articulo = function (id, k) {     // el ou la, un ou una
    var m = M[id], indef = k % 2 === 1, bon = indef ? E.un(m) : E.el(m), autre = indef ? (m.g === 'm' ? 'una' : 'un') : (m.g === 'm' ? 'la' : 'el');
    return { t: 'choix', mot: id, bon: bon, cls: 'deux', stim: grande(id) + '<p class="replique petit" lang="es"><i class="trou"></i> ' + m.es + '</p>', consigne: indef ? '«\u00a0un\u00a0» ou «\u00a0una\u00a0»\u00a0? Touche le bon petit mot.' : '«\u00a0el\u00a0» ou «\u00a0la\u00a0»\u00a0? Touche le bon petit mot.',
      opts: melange([{ k: bon, h: etiquette(bon) }, { k: autre, h: etiquette(autre), texte: '«\u00a0<b lang="es">' + m.es + '</b>\u00a0» est ' + (m.g === 'm' ? 'masculin' : 'féminin') + '\u00a0: on dit «\u00a0<b lang="es">' + bon + ' ' + m.es + '</b>\u00a0».' }]),
      secoursDire: function () { return [ES(bon + ' ' + m.es)]; }, apres: function () { return es(bon + ' ' + m.es) + fr(m.fr); }, apresDire: function () { return [ES(oui() + ' ' + maj(bon) + ' ' + m.es + '.')]; }, refaire: function () { return F.articulo(id, k); } };
  };
  F.plural = function (id) {
    var m = M[id], n = 2 + alea(3), bon = m.pl, faux = [m.es + (/[aeiouáéó]$/.test(m.es) ? 'es' : 's'), m.es].filter(function (x) { return x !== bon; }), h = '<div class="groupe">', j;
    for (j = 0; j < n; j++) h += img(id);
    return { t: 'choix', mot: id, bon: bon, stim: h + '</div><p class="replique petit" lang="es">un' + (m.g === 'f' ? 'a' : '') + ' ' + m.es + ' → ' + M['n' + n].es + ' <i class="trou"></i></p>', consigne: 'Il y en a plusieurs\u00a0: touche le bon pluriel.',
      opts: melange([{ k: bon, h: etiquette(bon) }].concat(faux.map(function (x) { return { k: x, h: etiquette(x), texte: /[aeiouáéó]$/.test(m.es) ? '«\u00a0' + m.es + '\u00a0» finit par une voyelle\u00a0: on ajoute seulement «\u00a0s\u00a0».' : /z$/.test(m.es) ? 'Le «\u00a0z\u00a0» de la fin devient «\u00a0ces\u00a0».' : '«\u00a0' + m.es + '\u00a0» finit par une consonne\u00a0: on ajoute «\u00a0es\u00a0».' }; }))),
      secoursDire: function () { return [ES(E.varios(id, n))]; }, apres: function () { return es(E.varios(id, n)) + fr(n + ' × ' + m.fr); }, apresDire: function () { return [ES(oui() + ' ' + maj(E.varios(id, n)) + '.')]; }, refaire: function () { return F.plural(id); } };
  };
  F.conj = function (q) {             // ser et tener : la bonne forme dans le trou
    var v = E.VERBOS[q[0]], bon = v.f[q[1]], frase = q[2] + ' ' + bon + ' ' + q[3], qui = ['yo', 'tú', 'él / ella'];
    return { t: 'choix', mot: null, bon: bon, cls: 'trois', stim: '<p class="replique petit" lang="es">' + q[2] + ' <i class="trou"></i> ' + q[3] + '</p><p class="gloss">«\u00a0' + q[4] + '\u00a0»</p>', consigne: 'Touche le mot qui manque.',
      opts: melange(v.f.map(function (f, i) { return { k: f, h: etiquette(f), texte: '«\u00a0<b lang="es">' + f + '</b>\u00a0» va avec «\u00a0<b lang="es">' + qui[i] + '</b>\u00a0».' }; })),
      secours: function () { return es(v.f.map(function (f, i) { return qui[i].split(' ')[0] + ' ' + f; }).join(', '), 'phrase'); }, secoursDire: function () { return [ES(frase)]; }, apres: function () { return phraseHtml(frase, q[4]); }, apresDire: function () { return [ES(oui() + ' ' + frase)]; }, retiens: '<b lang="es">' + frase + '</b> «\u00a0' + q[4] + '\u00a0»' };
  };
  function voisins(n, max) { return melange([n - 1, n + 1, n - 10, n + 10, n + 2, n - 2].filter(function (x) { return x >= 1 && x <= max; })).slice(0, 3); }
  function etoilesN(n) { var h = '<div class="groupe etoiles n' + (n > 10 ? 'g' : 'p') + '">', j; for (j = 0; j < n; j++) h += ETOILE; return h + '</div>'; }
  F.numero = function (id, k, max) {
    var n = M[id].n, genre = k % 3, autresN = voisins(n, max), base;
    base = { t: 'choix', mot: id, bon: String(n), apres: function () { return '<span class="chiffre">' + n + '</span>' + motHtml(id, { fr: 1 }); }, apresDire: function () { return [ES(oui() + ' ' + maj(M[id].es) + '.')]; },
      secoursDire: function () { return [ES(M[id].es)]; }, refaire: function () { return F.numero(id, k, max); },
      secours: function () { return (audible() ? '' : pron(M[id].pron)) + fr(M[id].fr); } };
    if (genre === 1) {           // entendre le nombre, toucher les chiffres
      base.stim = function () { return audible() ? hautParleur() : '<p class="replique" lang="es">' + M[id].es + '</p>'; };
      base.consigne = function () { return audible() ? 'Écoute, et touche le bon nombre.' : 'Lis, et touche le bon nombre.'; }; base.dire = function () { return [ES(M[id].es)]; };
      base.opts = melange([n].concat(autresN)).map(function (x) { return { k: String(x), h: '<span class="chiffre">' + x + '</span>', mot: 'n' + x, es: x + ' = ' + M['n' + x].es }; });
    } else {                     // voir le nombre (en chiffres ou en étoiles à compter), toucher le mot
      base.stim = genre === 2 && n <= 12 ? etoilesN(n) : '<p class="grosNombre">' + n + '</p>';
      base.consigne = genre === 2 && n <= 12 ? 'Compte les étoiles, et touche le bon mot.' : 'Lis le nombre, et touche le bon mot.';
      base.opts = melange([n].concat(autresN)).map(function (x) { return { k: String(x), h: etiquette(M['n' + x].es), mot: 'n' + x, es: M['n' + x].es + ' = ' + x }; });
    }
    return base;
  };
  // me gusta / no me gusta : on entend (ou on lit) la phrase, on touche la bonne frimousse
  F.gusta = function (id, non, lit) {
    var t = E.gusta(id, non), trad = (non ? 'Je n’aime pas ' : 'J’aime ') + M[id].fr + '.';
    return { t: 'choix', img: true, cls: 'deux', mot: null, bon: non ? 'nomegusta' : 'megusta', stim: function () { return grande(id) + (lit || !audible() ? '<p class="replique petit" lang="es">' + t + '</p>' : ''); },
      opts: ['megusta', 'nomegusta'].map(function (x) { return { k: x, h: img(x), label: M[x].fr, texte: '«\u00a0<b lang="es">' + M[x].es + '</b>\u00a0» veut dire\u00a0: ' + M[x].fr + '.' }; }),
      consigne: function () { return lit || !audible() ? 'Lis la phrase\u00a0: Luz aime, ou n’aime pas\u00a0?' : 'Écoute\u00a0: Luz aime, ou n’aime pas\u00a0?'; }, fr4: 'Écoute Luz. Si elle aime, touche le cœur. Si elle n’aime pas, touche la croix.', dire: function () { return [ES(t)]; },
      ecrit: function () { return pron((non ? 'no ' : '') + 'mé GOUSS-ta' + (E.pluriel(M[id]) ? 'nn' : '') + ' ' + E.pronArt(id)); },
      secours: function () { return phraseHtml(t, lit ? '' : trad); }, apres: function () { return phraseHtml(t, trad); }, apresDire: function () { return [ES(oui())]; }, retiens: '<b lang="es">' + t + '</b> «\u00a0' + trad + '\u00a0»' };
  };
  F.tegusta = function (id) {         // et toi ? les deux réponses sont bonnes, Luz dit la phrase qui va avec
    var R = { t: 'choix', img: true, cls: 'deux', libre: true, mot: null, bon: 'megusta', stim: function () { return grande(id) + (audible() && age === '4' ? '' : '<p class="replique petit" lang="es">' + E.teGusta(id) + '</p>'); },
      opts: ['megusta', 'nomegusta'].map(function (x) { return { k: x, h: img(x), label: M[x].fr }; }), consigne: 'Et toi\u00a0? Tu aimes, ou tu n’aimes pas\u00a0?', fr4: 'Et toi, tu aimes\u00a0? Touche le cœur ou la croix, comme tu veux.', dire: function () { return [ES(E.teGusta(id))]; },
      ecrit: function () { return fr('Et toi, tu aimes ' + M[id].fr + '\u00a0?'); },
      apres: function () { var t = R.choisi === 'megusta' ? E.siGusta(id) : E.noGusta(id); return phraseHtml(t, R.choisi === 'megusta' ? 'Oui, j’aime ' + M[id].fr + '.' : 'Non, je n’aime pas ' + M[id].fr + '.'); },
      apresDire: function () { return [ES(R.choisi === 'megusta' ? E.siGusta(id) : E.noGusta(id))]; } };
    return R;
  };
  F.panier = function (id, pool, mode) {
    var n = mode === 'tous' ? 2 + alea(3) : 2 + alea(4), total = mode === 'tous' ? n : n + 1 + alea(2), o = melange(pool.filter(function (x) { return x !== id && M[x].pl; })).slice(0, 2);
    return { t: 'panier', mot: id, n: n, total: total, mode: mode, autres: [{ id: o[0], n: 2 }, { id: o[1], n: mode === 'tous' ? 1 : 2 }],
      apres: function () { return phraseHtml(E.cestaFin(id, n), n + ' × ' + M[id].fr + '. Merci !'); }, apresDire: function () { return [ES(E.cestaFin(id, n))]; }, retiens: mode === 'tous' ? '' : '<b lang="es">' + E.pide(id, n) + '</b>',
      refaire: null };
  };
  F.precio = function (id) {          // combien ça coûte ? on entend (ou on lit) le prix, on touche la bonne étiquette
    var n = 2 + alea(9), q = E.cuesta(id), r = E.precio(id, n);
    return { t: 'choix', mot: 'n' + n, bon: String(n), cls: 'trois', stim: function () { return grande(id) + '<p class="replique petit" lang="es">' + q + (audible() ? '' : '<br>— ' + r) + '</p>'; }, consigne: function () { return audible() ? 'Écoute le prix, et touche la bonne étiquette.' : 'Lis le prix, et touche la bonne étiquette.'; },
      opts: melange([n].concat(voisins(n, 10).slice(0, 2))).map(function (x) { return { k: String(x), h: '<span class="chiffre">' + x + '\u00a0€</span>', mot: 'n' + x, es: x + ' = ' + M['n' + x].es }; }), dire: function () { return [ES(q), ES(r)]; },
      secours: function () { return es(r, 'phrase') + fr(M['n' + n].fr + ' euros'); }, apres: function () { return phraseHtml(q + ' — ' + r, 'Combien coûte' + (E.pluriel(M[id]) ? 'nt les raisins' : ' ' + M[id].fr) + '\u00a0? ' + n + ' euros.'); }, apresDire: function () { return [ES(oui())]; }, retiens: '<b lang="es">' + q + ' — ' + r + '</b>' };
  };
  F.enie = function (q) {             // n ou ñ ?
    var m = M[q[3]], autre = q[1] === 'ñ' ? 'n' : 'ñ';
    return { t: 'choix', mot: q[3], bon: q[1], cls: 'deux', stim: (m.img ? grande(q[3]) : '') + '<p class="replique petit" lang="es">' + q[0] + '<i class="trou court"></i>' + q[2] + '</p><p class="gloss">' + m.fr + '</p>', consigne: '«\u00a0n\u00a0» ou «\u00a0ñ\u00a0»\u00a0? Écoute bien le mot.',
      opts: [{ k: 'n', h: etiquette('n') }, { k: 'ñ', h: etiquette('ñ') }].map(function (o) { if (o.k === autre) o.texte = q[1] === 'ñ' ? 'On entend «\u00a0gn\u00a0»\u00a0: c’est la ñ.' : 'On entend «\u00a0n\u00a0», pas «\u00a0gn\u00a0»\u00a0: c’est un n tout simple.'; return o; }),
      dire: function () { return [ES(m.es)]; }, ecrit: function () { return pron(m.pron); }, apres: function () { return es(m.es) + fr(m.fr); }, apresDire: function () { return [ES(oui() + ' ' + maj(m.es) + '.')]; }, refaire: function () { return F.enie(q); } };
  };
  F.dictee = function (id) {
    var m = M[id];
    return { t: 'dictee', mot: id, es: m.es, fr: m.fr, pron: m.pron, img: m.img ? id : '', apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [ES(oui() + ' ' + maj(m.es) + '.')]; }, refaire: function () { return F.dictee(id); } };
  };
  F.gemelo = function (id) {          // un mot jamais vu : on le devine, on touche son image
    return { t: 'choix', img: true, mot: id, bon: id, stim: '<p class="replique" lang="es">' + E.conArt(id) + '</p>', opts: melange([id].concat(autres(id, 3, E.GEMELOS))).map(function (x) { return { k: x, h: img(x), label: M[x].fr, mot: x, img: true }; }),
      consigne: 'Tu n’as jamais appris ce mot… mais tu peux le deviner\u00a0! Touche son image.', dire: function () { return [ES(E.conArt(id))]; }, secours: function () { return (audible() ? '' : pron(E.pronArt(id))) + fr('Ça ressemble à quel mot français\u00a0?'); },
      apres: function () { return motHtml(id, { fr: 1 }); }, apresDire: function () { return [ES(oui() + ' ' + maj(E.conArt(id)) + '.')]; } };
  };
  F.falso = function (q) {
    return { t: 'choix', mot: null, bon: 'v', cls: 'deux', stim: (q.img ? grande(q.img) : '') + '<p class="replique" lang="es">' + q.es + '</p>' + (audible() ? '' : pron(q.pron)), consigne: 'Attention, faux ami\u00a0! Que veut dire ce mot\u00a0?',
      opts: melange([{ k: 'v', h: q.vrai }, { k: 'p', h: special('piège', q.piege), texte: 'C’est le piège\u00a0! «\u00a0<b lang="es">' + q.es + '</b>\u00a0» ne veut pas dire «\u00a0' + q.piege + '\u00a0».' }]), dire: function () { return [ES(q.es)]; },
      apres: function () { return es(q.es) + fr('= ' + q.vrai + '. ' + q.note); }, apresDire: function () { return [ES(oui())]; }, retiens: '<b lang="es">' + q.es + '</b> = ' + q.vrai + ' (et pas «\u00a0' + q.piege + '\u00a0»)' };
  };
  F.cultura = function (q) {
    return { t: 'choix', long: true, mot: null, bon: 'a', stim: (q.img ? G.dessin(q.img, q.img === 'farol' ? '#ff8a1f' : q.img === 'flor' ? '#ff8a1f' : null, 'grande moyenne') : '') + '<p class="question">' + q.q + '</p>', consigne: 'Le sais-tu\u00a0? Touche la bonne réponse.',
      opts: melange([{ k: 'a', h: q.bon }].concat(q.x.map(function (x, j) { return { k: 'bc'.charAt(j), h: x, texte: 'Ce n’est pas ça. Relis bien la question.' }; }))),
      apres: function () { return '<span class="fr"><b>' + q.bon + '.</b> ' + tr(q.dit) + '</span>'; }, retiens: tr(q.dit), attend: true };
  };
  F.pais = function (p, k) {          // un drapeau et le nom du pays en espagnol
    var faux = melange(E.PAISES.filter(function (x) { return x !== p; })).slice(0, 2), base = { t: 'choix', mot: null, bon: p[0], dire: function () { return [ES(p[1])]; }, apres: function () { return G.dessin(p[0]) + es(p[1]) + (audible() ? '' : pron(p[3])) + fr(p[2]); }, apresDire: function () { return [ES(oui() + ' ' + p[1] + '.')]; } };
    if (k % 2) { base.stim = G.dessin(p[0], null, 'grande moyenne') + '<p class="gloss">' + p[2] + '</p>'; base.consigne = 'Comment s’écrit ce pays en espagnol\u00a0?'; base.cls = 'trois'; base.opts = melange([p].concat(faux)).map(function (x) { return { k: x[0], h: etiquette(x[1]), texte: '«\u00a0<b lang="es">' + x[1] + '</b>\u00a0», c’est ' + x[2] + '.' }; }); }
    else { base.img = true; base.stim = '<p class="replique" lang="es">' + p[1] + '</p>'; base.consigne = 'Touche le drapeau de ce pays.'; base.opts = melange([p].concat(faux)).map(function (x) { return { k: x[0], h: G.dessin(x[0]), label: x[2], texte: 'Ça, c’est le drapeau de «\u00a0<b lang="es">' + x[1] + '</b>\u00a0»\u00a0: ' + x[2] + '.' }; }); base.secours = function () { return fr(p[2]); }; }
    return base;
  };
  F.serie = function (theme, k) {     // la suite des jours ou des mois
    var l = TH[theme], i = alea(l.length), a = l[i], b = l[(i + 1) % l.length], c = l[(i + 2) % l.length], faux = melange(l.filter(function (x) { return x !== a && x !== b && x !== c; })).slice(0, 2), jours = theme === 'dias';
    return { t: 'choix', mot: c, bon: c, cls: 'trois', stim: '<p class="replique petit" lang="es">' + M[a].es + ' → ' + M[b].es + ' → <i class="trou"></i></p>', consigne: jours ? 'Quel jour vient ensuite\u00a0?' : 'Quel mois vient ensuite\u00a0?',
      opts: melange([c].concat(faux)).map(function (x) { return { k: x, h: etiquette(M[x].es), texte: '«\u00a0<b lang="es">' + M[x].es + '</b>\u00a0», c’est ' + M[x].fr + '.' }; }), dire: function () { return [ES(M[a].es + ', ' + M[b].es + '…')]; },
      secours: function () { return fr(M[a].fr + ', ' + M[b].fr + ', …'); }, apres: function () { return es(M[a].es + ', ' + M[b].es + ', ' + M[c].es, 'phrase') + fr(M[a].fr + ', ' + M[b].fr + ', ' + M[c].fr); }, apresDire: function () { return [ES(M[a].es + ', ' + M[b].es + ', ' + M[c].es + '.')]; } };
  };
  F.traduce = function (id, pool) {   // le mot espagnol, sa traduction parmi trois
    return { t: 'choix', mot: id, bon: id, cls: 'trois', stim: '<p class="replique" lang="es">' + M[id].es + '</p>' + (audible() ? '' : pron(M[id].pron)), consigne: 'Que veut dire ce mot\u00a0?', dire: function () { return [ES(M[id].es)]; },
      opts: melange([id].concat(autres(id, 2, pool))).map(function (x) { return { k: x, h: M[x].fr, texte: '«\u00a0' + M[x].fr + '\u00a0» se dit «\u00a0<b lang="es">' + M[x].es + '</b>\u00a0».' }; }), apres: function () { return es(M[id].es) + fr(M[id].fr); }, apresDire: function () { return [ES(oui())]; }, refaire: function () { return F.traduce(id, pool); } };
  };
  F.repete = function (id) { var m = M[id]; return { t: 'repete', mot: id, es: E.conArt(id), pron: E.pronArt(id), fr: m.fr, img: id }; };

  // une horloge à aiguilles
  function reloj(h, m, cls) {
    var s = '', i, a, H = (h % 12 + m / 60) * 30, N = m * 6; function bout(deg, r) { a = deg * Math.PI / 180; return (50 + r * Math.sin(a)).toFixed(1) + ' ' + (50 - r * Math.cos(a)).toFixed(1); }
    for (i = 0; i < 12; i++) s += '<path d="M' + bout(i * 30, 44) + 'L' + bout(i * 30, i % 3 ? 41 : 38) + '" stroke-width="' + (i % 3 ? 1.6 : 2.6) + '"/>';
    for (i = 1; i <= 12; i++) { a = i * Math.PI / 6; s += '<text x="' + (50 + 31.5 * Math.sin(a)).toFixed(1) + '" y="' + (50 - 31.5 * Math.cos(a) + 3.7).toFixed(1) + '" text-anchor="middle" font-size="10.500" font-weight="800" fill="' + K + '" stroke="none">' + i + '</text>'; }
    return '<svg class="img reloj ' + (cls || '') + '" viewBox="0 0 100 100" aria-hidden="true"><g fill="none" stroke="' + K + '" stroke-linecap="round"><circle cx="50" cy="50" r="46" fill="#fffaf0" stroke-width="4"/>' + s + '<path d="M50 50L' + bout(H, 21) + '" stroke="#e8423c" stroke-width="6"/><path d="M50 50L' + bout(N, 35) + '" stroke="#2c3f94" stroke-width="3.500"/><circle cx="50" cy="50" r="3" fill="' + K + '"/></g></svg>';
  }
  // les questions des grands stands, écrites dans grands.js
  F.grande = function (q) {
    if (q.t === 'fiche') return { t: 'fiche', fiche: q.fiche };
    if (q.t === 'frase') { var r = F.frase(q.q, false, q.extras); r.pq = q.pq; r.dire = null; return r; }
    if (q.t === 'dialogo') return F.dialogo('g_' + q.nom);
    if (q.t === 'dicta') return { t: 'dictee', mot: null, es: q.es, fr: q.fr, pron: q.pron, img: '', apres: function () { return es(q.es) + fr(q.fr); }, apresDire: function () { return [ES(oui() + ' ' + maj(q.es) + '.')]; }, retiens: '<b lang="es">' + q.es + '</b> = ' + q.fr };
    var entend = q.oye || q.oculto && q.texto, col = q.l === 'hora' ? '' : { 2: 'deux', 3: 'trois', 4: 'quatre' }[q.cols] || '';
    function trou(t) { return t.replace('___', '<i class="trou"></i>'); }
    return { t: 'choix', grand: q, mot: null, bon: q.bon, img: q.l === 'hora', long: q.long, cls: 'grands ' + (q.long ? '' : col), attend: true, oye: entend && audible() ? entend : '', lireStim: true,
      consigne: function () { return entend && !audible() && q.lis || q.c; },
      stim: function () {
        return entend && audible() ? hautParleur() : (q.hora ? reloj(q.hora[0], q.hora[1], 'grande') : '') + (q.gros ? '<p class="grosNombre">' + q.gros + '</p>' : '') +
          (q.texto ? '<p class="texto" lang="es">' + q.texto + '</p>' : q.es || entend ? '<p class="replique petit" lang="es">' + trou(q.es || entend) + '</p>' : '') + (q.fr && !q.cache ? '<p class="gloss">«\u00a0' + q.fr + '\u00a0»</p>' : '');
      },
      opts: q.opts.map(function (o) { var h = o.l === 'hora' && o.h.split(':'); return { k: o.h, h: h ? reloj(+h[0], +h[1]) : o.l === 'es' ? etiquette(o.h) : q.de ? special('durée', o.h) : o.h, label: h ? 'Horloge' : '', texte: o.pq }; }),
      dire: entend ? function () { return [ES(entend)]; } : null, secours: function () { return q.cache ? fr(q.fr) : this.fautes < 2 ? '' : (entend && audible() && !q.oculto ? es(entend, 'phrase') : '') + (q.trad && !q.suite && !q.calcul ? fr(q.trad) : ''); },
      apres: function () { return '<span class="bilan">' + (q.dit ? es(q.dit, 'phrase') : '') + (q.trad ? fr(q.trad) : '') + (q.regle ? '<span class="regle">' + fr(q.regle) + '</span>' : '') + '</span>'; }, apresDire: function () { return [ES(oui() + ' ' + (q.dit || ''))]; } };
  };

  // ---------- le programme de chaque stand ----------
  var C4 = { puerta: { n: 4, choix: 3, tours: 5, paires: 3 }, pinata: { n: 5, choix: 3, tours: 4, paires: 3 }, loteria: { n: 5, choix: 3, tours: 6, paires: 3 }, animales: { n: 5, choix: 3, tours: 6, paires: 3 },
    familia: { n: 5, choix: 3, tours: 6, paires: 4 }, frutas: { n: 5, choix: 4, tours: 5, paires: 4 }, gusto: { n: 5, choix: 3, tours: 0, paires: 3 }, escenario: { n: 4, choix: 4, tours: 3, paires: 4 } };
  function prepare(i) {
    if (lot === '9') return { tours: GR.prepara(etapes()[i].id).map(F.grande), mots: [], encore: '' };      // des phrases neuves à chaque fois
    var lieu = etapes()[i], id = lieu.id, pool = E.MOTS_ETAPE[lot][id].slice(), T = [], ms, c, file, cur = 0, k, vieux, encore = '';
    function vus(l) { return l.every(function (x) { var f = etat.mots[age][x]; return f && f.v; }); }
    function mot(filtre) { var a, x, reste; for (a = 0; a < file.length; a++) { x = file[(cur + a) % file.length]; if (!filtre || filtre(x)) { cur = cur + a + 1; return x; } } reste = melange(pool).filter(filtre); return reste[0] || null; }
    function fois(n, f) { for (var q = 0; q < n; q++) { var r = f(q); if (r) T.push(r); } }
    function phrases(nom, n, entend) { melange(E.FRASES[nom]).slice(0, n).forEach(function (q) { T.push(F.frase(q, entend)); }); }
    if (lot === '3') {                    // trois mots, puis deux images à chaque question
      file = melange(pool).concat(melange(pool)); if (file[2] === file[3]) file.reverse();
      T.push({ t: 'decouvre', mots: id === 'cuenta' ? pool : melange(pool) }); file.slice(0, 5).forEach(function (x) { T.push(F.touche(x, pool, 2)); }); T.push(F.repete(file[5]));
      return { tours: T, mots: pool, encore: '' };
    }
    if (age === '4') {
      c = C4[id];
      if (id === 'loteria') pool = vus(pool.slice(0, 5)) ? pool : pool.slice(0, 5);          // d'abord de 1 à 5, puis jusqu'à 10
      ms = tire(pool, c.n); if (id === 'loteria') ms.sort(function (a, b) { return M[a].n - M[b].n; });
      file = melange(ms);
      if (id === 'escenario') T.push({ t: 'comptine' });
      else if (id === 'gusto') T.push({ t: 'decouvre', mots: ['megusta', 'nomegusta'] });
      else T.push({ t: 'decouvre', mots: ms });
      for (k = 0; k < c.tours; k++) { if (k && k % file.length === 0) { vieux = file[file.length - 1]; do file = melange(ms); while (file[0] === vieux && ms.length > 1); } T.push(F.touche(file[k % file.length], ms, k < 2 ? Math.max(2, c.choix - 1) : c.choix)); }
      if (id === 'pinata') T.push({ t: 'pinata', couleurs: ms });
      if (id === 'frutas') fois(2, function () { return F.panier(mot(function (x) { return M[x].pl; }), pool, 'tous'); });
      if (id === 'gusto') { melange([0, 0, 0, 1, 1, 1]).forEach(function (non) { T.push(F.gusta(mot(), non)); }); fois(2, function () { return F.tegusta(mot()); }); T.push(F.panier(mot(function (x) { return M[x].pl; }), pool, 'tous')); }
      if (id === 'escenario') T.push({ t: 'pinata', couleurs: tire(E.MOTS_ETAPE['4'].pinata, 5) });
      if (i >= 3 && id !== 'escenario') tire(anciens(i), 2).forEach(function (x) { T.splice(2 + alea(Math.max(1, c.tours - 1)), 0, F.touche(x, E.MOTS_ETAPE[lot][etapes().filter(function (s) { return E.MOTS_ETAPE[lot][s.id].indexOf(x) >= 0; })[0].id], c.choix)); });
      tire(ms, id === 'gusto' ? 1 : 2).forEach(function (x) { T.push(F.repete(x)); });
      T.push({ t: 'memoire', mots: tire(ms, c.paires) });
      return { tours: T, mots: ms, encore: '' };
    }
    // ----- 7 ans -----
    if (id === 'loteria') {               // de 1 à 10, puis de 11 à 20, ensuite un mélange ; on n'interroge que les nombres qu'on vient de montrer
      ms = !vus(pool.slice(0, 10)) ? pool.slice(0, 10) : !vus(pool.slice(10)) ? pool.slice(10) : tire(pool, 10).sort(function (a, b) { return M[a].n - M[b].n; });
      if (ms[9] === 'n10') encore = 'Rejoue pour découvrir les nombres de 11 à 20\u00a0!';
    } else if (id === 'escenario') ms = pool.slice();
    else ms = tire(pool, Math.min(8, pool.length));
    file = melange(ms);
    var decouvre = { t: 'decouvre', mots: ms }, max = id === 'loteria' ? (ms[0] === 'n1' && ms[9] === 'n10' ? 10 : 20) : 0;
    if (id === 'puerta') {
      T.push(decouvre); fois(3, function () { return F.lire(mot(), ms); }); fois(2, function () { return F.ecoute(mot(), ms); });
      T.push({ t: 'fiche', fiche: 'signos' }); melange(E.SIGNOS.slice(0, 4)).slice(0, 2).forEach(function (q) { T.push(F.signos(q)); });
      fois(2, function () { var x = mot(ecrivable(8)); return x && F.ecris(x); }); phrases('puerta', 2, true); T.push(F.dialogo('nombre'));
    } else if (id === 'pinata') {
      T.push(decouvre); fois(2, function () { return F.lire(mot(), ms); }); fois(2, function () { return F.ecoute(mot(), ms); });
      T.push({ t: 'pinata', couleurs: tire(ms.filter(function (x) { return x !== 'blanco'; }), 6) });
      T.push({ t: 'fiche', fiche: 'acuerdo' }); k = alea(4); fois(3, function (q) { return F.acuerdo(k + q); });
      fois(2, function () { var x = mot(ecrivable(8)); return x && F.ecris(x); }); fois(1, function () { var x = mot(ecrivable(8)); return x && F.dictee(x); });
    } else if (id === 'loteria') {
      T.push(decouvre); fois(7, function (q) { return F.numero(mot(), q, max); }); fois(2, function () { var x = mot(ecrivable(7)); return x && F.ecris(x); });
      phrases('loteria', 2, true); T.push(F.dialogo('edad'));
    } else if (id === 'animales') {
      T.push(decouvre); fois(2, function () { return F.lire(mot(), ms); }); fois(2, function () { return F.ecoute(mot(), ms); });
      T.push({ t: 'fiche', fiche: 'articulos' }); fois(3, function (q) { return F.articulo(mot(), q); }); T.push(F.articulo('mano', 0));
      T.push({ t: 'fiche', fiche: 'plural' }); fois(2, function () { return F.plural(mot()); }); T.push(F.plural(unParmi(['pez', 'raton', 'flor'])));
      fois(2, function (q) { var x = mot(); return F.frase([E.fraseAnimal(x, q), (q % 2 ? 'J’ai ' : 'C’est ') + M[x].fr.replace(/^(le |l’)/, 'un ').replace(/^la /, 'une ') + '.'], true, [M[x].g === 'm' ? 'una' : 'un'], x); });
      fois(2, function () { var x = mot(ecrivable(7)); return x && F.ecris(x); }); fois(1, function () { var x = mot(ecrivable(8)); return x && F.dictee(x); });
    } else if (id === 'familia') {
      T.push(decouvre); fois(2, function () { return F.lire(mot(), ms); }); fois(2, function () { return F.ecoute(mot(), ms); });
      T.push({ t: 'fiche', fiche: 'verbos' }); melange(E.CONJ.filter(function (q) { return q[0] === 'ser'; })).slice(0, 2).concat(melange(E.CONJ.filter(function (q) { return q[0] === 'tener'; })).slice(0, 3)).forEach(function (q) { T.push(F.conj(q)); });
      phrases('familia', 3, false); fois(2, function () { var x = mot(ecrivable(8)); return x && F.ecris(x); });
    } else if (id === 'calendario') {
      T.push(decouvre); fois(2, function () { return F.lire(mot(), ms); }); fois(2, function () { var x = mot(); return F.touche(x, ms, 4); });
      T.push({ t: 'decouvre', mots: TH.dias, sansImage: true }); fois(2, function (q) { return F.serie('dias', q); }); fois(2, function () { return F.traduce(unParmi(TH.dias.filter(function (x) { return x !== prepare.avant; })), TH.dias); });
      T.push({ t: 'decouvre', mots: TH.meses, sansImage: true }); fois(2, function (q) { return F.serie('meses', q); }); fois(1, function () { return F.traduce(unParmi(TH.meses), TH.meses); });
      fois(1, function () { return F.ecris(unParmi(TH.dias.filter(function (x) { return /^[a-z]+$/.test(M[x].es); }))); });
      phrases('calendario', 2, true); T.push(F.dialogo('tiempo'));
    } else if (id === 'mercado') {
      T.push(decouvre); fois(2, function () { return F.lire(mot(), ms); }); fois(2, function () { return F.ecoute(mot(), ms); });
      T.push({ t: 'fiche', fiche: 'mercado' }); fois(2, function () { return F.panier(unParmi(TH.frutas.filter(function (x) { return M[x].pl && x !== prepare.fruit; })), TH.frutas, 'compte'); });
      fois(2, function () { return F.precio(mot()); }); fois(2, function (q) { return F.gusta(mot(), q, true); });
      phrases('mercado', 2, true); T.push(F.dialogo('mercado')); fois(1, function () { var x = mot(ecrivable(8)); return x && F.dictee(x); });
    } else if (id === 'letras') {
      T.push({ t: 'fiche', fiche: 'enie' }); T.push(decouvre); melange(E.ENIES.filter(function (q) { return q[1] === 'ñ'; })).slice(0, 2).concat(melange(E.ENIES.filter(function (q) { return q[1] === 'n'; })).slice(0, 2)).forEach(function (q) { T.push(F.enie(q)); });
      T.push({ t: 'fiche', fiche: 'acentos' });
      vieux = tire(['nino', 'pina', 'arana', 'mama', 'limon', 'pajaro', 'adios', 'platano', 'raton', 'sandia', 'bebe', 'leon', 'espana', 'manana', 'si', 'gracias'], 5); vieux.forEach(function (x) { T.push(F.dictee(x)); });
      melange(E.SIGNOS.slice(4)).slice(0, 2).forEach(function (q) { T.push(F.signos(q)); });
    } else if (id === 'gemelos') {
      T.push({ t: 'fiche', fiche: 'gemelos' }); melange(E.GEMELOS).slice(0, 4).forEach(function (x) { T.push(F.gemelo(x)); });
      T.push({ t: 'fiche', fiche: 'falsos' }); melange(E.FALSOS).slice(0, 4).forEach(function (q) { T.push(F.falso(q)); });
      tire(['guitarra', 'tigre', 'elefante', 'musica', 'leon'], 2).forEach(function (x) { T.push(F.dictee(x)); });
      ms = E.GEMELOS.slice(0, 5);
    } else {                              // la grande scène : le monde espagnol, la comptine, un dernier dialogue
      T.push({ t: 'fiche', fiche: 'paises' }); melange(E.PAISES).slice(0, 2).forEach(function (p, q) { T.push(F.pais(p, q)); });
      T.push({ t: 'fiche', fiche: 'fiestas' }); melange(E.CULTURA).slice(0, 5).forEach(function (q) { T.push(F.cultura(q)); });
      T.push({ t: 'comptine' }); T.push(F.dialogo('fiesta')); T.push(F.dictee(unParmi(['hola', 'adios', 'gracias', 'espana'])));
    }
    if (i >= 2) { vieux = tire(anciens(i), 2); vieux.forEach(function (x) { T.splice(2 + alea(4), 0, F.ecoute(x, TH[M[x].theme])); }); }
    return { tours: T, mots: ms, encore: encore };
  }

  // ---------- un stand ----------
  function demarre(i) {
    var lieu = etapes()[i], p = prepare(i);
    S = { i: i, lieu: lieu, tours: p.tours, mots: p.mots, encore: p.encore, k: 0, err: 0, rattrapes: 0, dit: {}, notes: 0, justes: 0, fous: 0, retiens: '', passe: false, neuf: !etat.fait[lot][lieu.id] };
    ecran('jeu'); document.body.dataset.lieu = lieu.id;
    $('jeu').style.setProperty('--stand', lieu.f);
    $('decor').innerHTML = G.puesto(lieu.f, lieu.icone, !!etat.fait[lot][lieu.id], lieu.icone === 'farol' ? '#ffd23f' : null);
    titre(maj(lieu.nom), lieu.sujet); tour();
  }
  function tour() {
    var R = S.tours[S.k]; R.fautes = 0; actif = null; redire = null; touche = null; S.passe = false; arrete(); verrouille(450);       // un toucher parti avant la question ne compte pas
    aide(''); $('redire').hidden = false; perles();
    zone.className = 'j-' + R.t; JEUX[R.t](R);
    if (lot === '9' || aVoix()) { $('redire').hidden = false; redire = function () { lisTout(R); }; if (aVoix()) lisTout(R); }      // ici, le haut-parleur lit toute la question
    if (!CALME) { zone.classList.remove('arrive'); void zone.offsetWidth; zone.classList.add('arrive'); }
  }
  function suivant() { if (!S) return; S.k++; if (S.k >= S.tours.length) fin(); else tour(); }

  // Le stand est gagné quand trois réponses sur cinq au moins sont justes du premier coup, sans taper partout :
  // un enfant qui devine ou qui tape au hasard le rejoue (les mots ratés reviennent plus souvent).
  function fin() {
    var id = S.lieu.id, l = etapes(), valide = !S.notes || (S.justes / S.notes >= 0.6 && S.fous <= S.tours.length), etoiles = !valide ? 0 : age === '4' ? 3 : (S.err <= 1 ? 3 : S.err <= 4 ? 2 : 1), adresse = '', np, h = '', i;
    if (valide) {
      etat.fait[lot][id] = Math.max(etat.fait[lot][id] || 0, etoiles); garde();
      try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(age, 'espagnol-' + lot + '-' + id + '-' + jour()) || ''; } catch (e) { adresse = ''; }
    }
    np = prochain(); dernier = S.i;
    if (lot === '9') S.retiens = '<b lang="es">' + GR.FICHAS['g_' + id].ex.slice(0, 2).join(' · ') + '</b>';
    ecran('fin'); titre(valide ? '¡Bravo!' : 'Presque\u00a0!', maj(S.lieu.nom));
    $('fin').classList.toggle('presque', !valide);
    $('finSur').textContent = valide ? '¡Muy bien!' : '¡Otra vez!';
    $('finTitre').textContent = !valide ? 'Encore un essai pour bien retenir les mots.' : np >= l.length ? 'Tous les lampions de la fête sont allumés\u00a0!' : 'Un lampion de plus s’allume\u00a0: ' + S.lieu.nom + '\u00a0!';
    for (i = 0; i < 3; i++) h += '<i class="' + (i < etoiles ? 'ok' : '') + '" style="animation-delay:' + (0.3 + i * 0.25) + 's">' + ETOILE + '</i>';
    $('finEtoiles').innerHTML = h; $('finEtoiles').hidden = !valide;
    $('finMot').textContent = !valide ? (S.fous > S.tours.length ? 'Prends ton temps\u00a0: écoute bien Luz avant de toucher. ' : '') + (age === '4' ? 'Touche tes images pour les réécouter, puis rejoue.' : lot === '9' ? 'Relis la leçon du début, puis rejoue\u00a0: les phrases changent à chaque fois.' : 'Touche les mots pour les réécouter, puis rejoue.')
      : age === '4' ? 'Touche tes images pour les réécouter.'
      : (etoiles === 3 ? 'Presque sans faute\u00a0: trois étoiles\u00a0!' : etoiles === 2 ? 'Deux étoiles. Rejoue pour en gagner trois\u00a0!' : lot === '9' ? 'Une étoile. Rejoue\u00a0: les phrases changent à chaque fois\u00a0!' : 'Une étoile. Les mots difficiles reviendront\u00a0: rejoue pour les apprendre\u00a0!') + (lot === '9' ? '' : ' Touche un mot pour le réécouter.') + (S.encore ? ' ' + S.encore : '');
    $('finPhrase').innerHTML = valide && age === '7' && S.retiens ? '<span>À retenir\u00a0:</span> ' + S.retiens : ''; $('finPhrase').hidden = !$('finPhrase').innerHTML;
    $('finMots').innerHTML = S.mots.map(function (m) { return '<button type="button" class="vignette" data-id="' + m + '" aria-label="' + echappe(M[m].fr) + '">' + img(m) + '<b lang="es">' + M[m].es + '</b>' + (audible() ? '' : '<small' + (autre() ? ' translate="no"' : '') + '>' + sonne(M[m].pron) + '</small>') + '</button>'; }).join('');
    $('cadeau').hidden = !adresse; if (adresse) $('cadeau').href = adresse;
    $('continuer').textContent = !valide ? 'Revenir à la place' : np >= l.length ? 'Revoir la place' : 'Continuer la fête';
    $('continuer').className = valide ? 'gros' : 'gros clair'; $('rejouer').className = valide ? 'gros clair' : 'gros';
    h = ''; if (valide && !CALME) for (i = 0; i < 28; i++) h += '<i style="left:' + (2 + alea(96)) + '%;background:' + ['#e8423c', '#ffd23f', '#3f8fe0', '#3fae5a', '#ff7fb6', '#8a4fd0'][i % 6] + ';animation-delay:' + (alea(16) / 10) + 's;animation-duration:' + (2.6 + alea(16) / 10) + 's"></i>';
    $('confettis').innerHTML = h;
    if (valide) { SON.fete(); dis([ES('¡Muy bien! ¡Adiós!')].concat(age === '4' || aVoix() ? [FR('Bravo\u00a0! Un lampion de plus s’allume. Touche le gros bouton pour continuer la fête.')] : [])); }
    else { SON.carte(); dis([ES('¡Otra vez!')].concat(age === '4' ? [FR('Presque\u00a0! Réécoute les mots, puis rejoue.')] : aVoix() ? [FR('Presque\u00a0! ' + $('finMot').textContent)] : [])); }
    // « Vas-y, écris ! » : de temps en temps, un bouton que l’enfant touche s’il en a envie (../ecriture/ecriture.js)
    if (window.Ecriture) Ecriture.invite($('continuer').parentNode, valide && { langue: 'es', petit: age === '4', mots: S.mots.filter(function (m) { return M[m]; }).map(function (m) { return { mot: E.conArt(m), sens: M[m].fr, image: img(m) }; }) });
  }
  $('finMots').addEventListener('click', function (e) { var b = e.target.closest('.vignette'); if (!b) return; audio(); SON.carte(); dis([ES(E.conArt(b.dataset.id))]); [].forEach.call($('finMots').children, function (x) { x.classList.toggle('lu', x === b); }); });
  $('continuer').addEventListener('click', function () { if (tropTot()) return; audio(); SON.clic(); recule('jeu', carte); });
  $('rejouer').addEventListener('click', function () { if (tropTot()) return; audio(); SON.clic(); demarre(S.i); });

  // ---------- départ ----------
  var attente = null;
  window.addEventListener('resize', function () { clearTimeout(attente); attente = setTimeout(function () { var e = document.body.dataset.ecran; fanions(); if (e === 'jeu') ajuste(); else if (e === 'carte' && !enVol) poseLuz(dernier >= 0 ? dernier : prochain(), true); }, 120); });
  if (window.ResizeObserver) new ResizeObserver(function () { if (document.body.dataset.ecran === 'jeu') ajuste(); }).observe(zone);   // la bulle grandit quand l'aide s'affiche : les cartes se resserrent
  window.addEventListener('pagehide', function () { if (synth) try { synth.cancel(); } catch (e) { } });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (synth) try { synth.cancel(); } catch (e) { } if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  if (synth) { choisirVoix(); try { if (synth.addEventListener) synth.addEventListener('voiceschanged', choisirVoix); else synth.onvoiceschanged = choisirVoix; } catch (e) { } }
  setTimeout(function () { voixSures = true; majVoix(); }, synth ? 1500 : 0);          // toujours aucune voix : on le dit
  window.Fiesta = { tour: function () { return S && S.tours[S.k]; }, etat: function () { return etat; }, stand: function () { return S; }, lot: function () { return lot; }, reloj: reloj };
  fanions(); majSon(); accueil();
  var st0 = etape();                 // page rechargée en cours de fête
  if (st0) { reprend(st0); if (st0.fiesta === 'jeu') try { history.back(); } catch (e) { } }
})();
