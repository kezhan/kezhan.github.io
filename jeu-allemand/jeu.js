// Guten Tag ! Le petit train de la forêt : le jeu (la carte, les voix, les activités, le doigt). Les mots et les questions sont dans donnees.js, les dessins dans dessins.js.
(function () {
  'use strict';
  var A = window.Allemand, D = window.Dessins, M = A.MOTS;
  function $(id) { return document.getElementById(id); }
  var CLE = 'petit-train-allemand', CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches), PRESSE = /[?&]presse\b/.test(location.search);
  var act = $('act');

  // ═════════ le joueur : son niveau choisit la série (3 : petites gares, 4, 7, 9 : grandes gares) et la gare de départ ; sans joueur, tout reste comme avant ═════════
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function petit() { return age < 7; }                                             // séries 3 et 4 : on ne lit pas, tout est dit
  function lecteur() { var j = joueur(); return !petit() && !(j && +j.age < 6); }     // un très jeune joueur peut avoir un niveau élevé sans savoir lire
  function finie(a) { return A.GARES[a].every(function (g) { return etat.fait[a][g.id]; }); }
  function entamee(a) { return Object.keys(etat.fait[a]).length > 0; }
  function grands() { return !!joueur() && (cran() >= 8.8 || entamee(9) || finie(7)); }
  function petits() { return !!joueur() && (cran() < 4 || entamee(3)); }
  function serie(porte) { return porte === 4 && petits() && cran() < 4 && !finie(3) ? 3 : porte === 7 && grands() ? 9 : porte; }
  function davance() { return joueur() ? Math.max(0, Math.min(8, JR.avance(A.ECHELLE) - 9 * A.SERIES.indexOf(age))) : 0; }

  // ═════════ ce qu'on garde (dans ce navigateur seulement) ; une sauvegarde abîmée ne doit rien casser ═════════
  function entier(x, min, max) { x = Math.round(Number(x)); return x >= min ? Math.min(max, x) : min; }
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : null; }
  function possede(o, k) { return Object.prototype.hasOwnProperty.call(o, k); }
  function relis(lu) {
    var e = { son: true, fait: { 3: {}, 4: {}, 7: {}, 9: {} }, mots: { 3: {}, 4: {}, 7: {}, 9: {} } }; if (!objet(lu)) return e;
    e.son = lu.son !== false;
    A.SERIES.forEach(function (a) {
      var f = objet(objet(lu.fait) && lu.fait[a]), m = objet(objet(lu.mots) && lu.mots[a]), k;
      if (f) for (k = 0; k < 9; k++) { var id = A.GARES[a][k].id, n = possede(f, id) ? entier(f[id], 0, 3) : 0; if (!n) { if (joueur()) continue; break; } e.fait[a][id] = n; }      // une gare ne s'ouvre qu'après la précédente, sauf pour un joueur dont le niveau en ouvre d'avance
      if (m) Object.keys(m).forEach(function (id) { var x = objet(m[id]); if (x && (possede(M, id) || possede(A.CARTES, id))) e.mots[a][id] = { e: entier(x.e, 0, 6), v: entier(x.v, 0, 9999) }; });
    });
    return e;
  }
  var etat = relis(null); try { etat = relis(JSON.parse(localStorage.getItem(CLE) || 'null')); } catch (e) { }
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { } }

  // ═════════ sons (WebAudio) ═════════
  var ctx = null, sortie = null;
  function audio() {
    if (!etat.son) return; if (ctx) { if (ctx.state === 'suspended') try { var pr = ctx.resume(); if (pr && pr.catch) pr.catch(function () { }); } catch (e) { } return; }
    var C = window.AudioContext || window.webkitAudioContext; if (!C) return; try { ctx = new C(); sortie = ctx.createGain(); sortie.gain.value = 0.42; sortie.connect(ctx.destination); } catch (e) { ctx = null; }
  }
  function note(f, quand, duree, vol, type, vers) {
    if (!ctx || !etat.son) return;
    try { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0); o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree); g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol || 0.2, t + 0.02); g.gain.exponentialRampToValueAtTime(0.001, t + duree); o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05); } catch (e) { }
  }
  var SON = {
    clic: function () { note(620, 0, 0.09, 0.1, 'triangle'); }, pose: function () { note(196, 0, 0.12, 0.25, 'triangle', 130); note(784, 0.03, 0.18, 0.1, 'sine'); }, caisse: function () { note(260, 0, 0.1, 0.18, 'square', 180); note(660, 0.08, 0.2, 0.14, 'triangle', 990); },
    bon: function () { note(587, 0, 0.22, 0.2, 'triangle'); note(740, 0.1, 0.22, 0.2, 'triangle'); note(880, 0.2, 0.4, 0.2, 'triangle'); }, oups: function () { note(294, 0, 0.2, 0.12, 'sine', 247); }, cloche: function () { [1568, 2093, 2637].forEach(function (f, i) { note(f, 0, 0.9 - i * 0.2, 0.12 / (i + 1), 'sine'); }); },
    sifflet: function () { [622, 740, 932].forEach(function (f) { note(f, 0, 0.32, 0.08, 'triangle'); note(f, 0.4, 0.75, 0.09, 'triangle'); }); }, roule: function (s) { for (var i = 0; i < s * 5; i++) note(i % 2 ? 105 : 140, i * 0.2, 0.09, 0.16, 'square', 70); },
    fete: function () { [523, 659, 784, 1047, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.14, 0.5, 0.18, 'triangle'); }); }
  };

  // ═════════ une autre langue que le français : une phrase où l'allemand est entre {accolades} se traduit entière, puis se découpe (joueurs/textes/) ═════════
  function autre() { return !!(window.Langues && Langues.active); }
  function traduit(t) { return autre() ? Langues.t(String(t)) : String(t); }
  function sonne(t) { return autre() ? String(t).split(/([\s,.!?…]+|-ount-)/).map(function (x) { return x === '-ount-' ? '-' + traduit('ount') + '-' : /[A-Za-zÀ-ÿ]/.test(x) ? traduit(x) : x; }).join('') : t; }      // la prononciation, mot par mot
  function fini(h) { return autre() ? '<span translate="no">' + h + '</span>' : h; }      // déjà traduit : on n'y touche plus

  // ═════════ les voix : l'allemand par une voix allemande, le français par une voix française, jamais mélangées ═════════
  var synth = null, voixDe = null, voixFr = null, nbVoix = 0, retenues = [];
  try { synth = window.speechSynthesis && window.SpeechSynthesisUtterance ? window.speechSynthesis : null; } catch (e) { }
  function code(l) { return String(l || '').replace(/_/g, '-'); }
  function choisirVoix() {
    var v = []; try { v = (synth && synth.getVoices()) || []; } catch (e) { }
    function trouve(regs) { for (var i = 0; i < regs.length; i++) for (var j = 0; j < v.length; j++) if (regs[i].test(code(v[j].lang))) return v[j]; return null; }
    var avant = audible(); nbVoix = v.length; voixDe = trouve([/^de-DE/i, /^de/i]); voixFr = autre() ? trouve([new RegExp('^' + langueDite(), 'i'), new RegExp('^' + Langues.langue, 'i')]) : trouve([/^fr-FR/i, /^fr/i]); majVoix(); if (avant !== audible()) redessine();
  }
  function langueDite() { var f = window.LANGUES && LANGUES.langues[Langues.langue]; return f && f.voix || 'aucune'; }      // la voix des consignes, dans la langue choisie ; aucune pour une langue que l'appareil dit mal
  function audible() { return etat.son && !!voixDe; }        // l'enfant entend-il vraiment l'allemand ? sinon on écrit la prononciation
  function majVoix() {
    var t = !etat.son ? 'Le son est coupé : chaque mot s’affiche avec sa prononciation, à lire par un grand. « çh » est un souffle doux, « kh » gratte la gorge.' : voixDe && voixFr ? 'Les progrès restent sur cet appareil.'
      : voixDe ? 'Pas de voix française sur cet appareil : un grand lit les consignes.' : 'Pas de voix allemande sur cet appareil : la prononciation est écrite sous chaque mot, à lire par un grand. « çh » est un souffle doux, « kh » gratte la gorge.';
    $('voix').textContent = typo(t); $('voix').classList.toggle('alerte', !etat.son || !(voixDe && voixFr));
  }
  // un texte français avec de l'allemand entre {accolades} → des morceaux, chacun pour sa voix
  function morceaux(t) {
    t = traduit(t); var out = [], phrase = [], tampon = '', de = false, i, c;
    function fin() { if (tampon.trim()) phrase.push({ l: de ? 'de' : 'fr', t: tampon.trim() }); tampon = ''; }
    function clore() { fin(); if (phrase.length && !(phrase.some(function (x) { return x.l === 'de'; }) && !voixDe)) out = out.concat(phrase); phrase = []; }     // pas de voix allemande : on ne lit pas une phrase à trous
    for (i = 0; i < t.length; i++) { c = t.charAt(i); if (c === '{') { fin(); de = true; } else if (c === '}') { fin(); de = false; if (/^\s*$/.test(t.slice(i + 1, i + 2)) && /[.!?]$/.test(t.charAt(i - 1))) clore(); } else { tampon += c; if (!de && /[.!?]/.test(c) && /^(\s|$)/.test(t.slice(i + 1, i + 2) || ' ')) clore(); } }
    clore(); return out.filter(function (x) { return /[a-zà-ÿß0-9]/i.test(x.t); });
  }
  function DE(t, lent) { return { l: 'de', t: t, lent: lent }; }
  function dis(parts) {
    if (!synth || !etat.son || !parts || !parts.length) return;
    try {
      if (synth.speaking || synth.pending) synth.cancel(); retenues = [];
      parts.forEach(function (q) {
        var de = q.l === 'de', voix = de ? voixDe : voixFr; if (!q.t || (!voix && (de || nbVoix || autre() && langueDite() === 'aucune'))) return;     // pas de voix allemande connue : le silence (le mot est écrit), jamais une voix française qui lit de l'allemand
        var u = new SpeechSynthesisUtterance(q.t.replace(/[«»]/g, ' ').replace(/…/g, ', ')); u.lang = voix ? code(voix.lang) : de ? 'de-DE' : autre() ? langueDite() : 'fr-FR'; if (voix) u.voice = voix; u.rate = de ? (q.lent ? 0.6 : 0.82) : 0.98; u.pitch = 1.05; retenues.push(u); synth.speak(u);
      });
    } catch (e) { }
  }
  function tais() { if (synth) try { synth.cancel(); } catch (e) { } }

  // ═════════ textes ═════════
  function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function esc(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
  function allemand(t) { var m = /^(der|die|das) (.+)$/.exec(t), s = m ? '<span class="art-' + m[1] + '">' + m[1] + '</span> ' + esc(m[2]) : /^(der|die|das)$/.test(t) ? '<span class="art-' + t + '">' + t + '</span>' : esc(t); return '<span class="de" lang="de">' + s + '</span>'; }
  function riche(t) { return fini(typo(traduit(t)).split(/(\{[^}]*\})/).map(function (x) { return x.charAt(0) === '{' ? allemand(x.slice(1, -1).replace(/\u00a0/g, ' ')) : esc(x); }).join('')); }
  function pron(t) { return '<span class="pron"' + (autre() ? ' translate="no">“' : '>«\u00a0') + sonne(t).replace(/\S+/g, function (x) { return x.length > 14 ? x : x.replace(/-/g, '\u2011'); }) + (autre() ? '”' : '\u00a0»') + '</span>'; }
  function motHtml(id, avecFr) { return allemand(A.complet(id)) + (audible() ? '' : pron(A.completPr(id))) + (avecFr ? '<small>' + typo(M[id].fr) + '</small>' : ''); }
  var HP = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.500a5 5 0 0 1 0 7M18.500 6a8.500 8.500 0 0 1 0 12" fill="none"/></svg>';
  var SUIV = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h13M12 5l7 7-7 7"/></svg>', OK = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 13l5 5L20 6"/></svg>';
  function etoile(oui) { return '<svg viewBox="0 0 40 40" class="' + (oui ? '' : 'non') + '" aria-hidden="true"><path d="M20 3l5.200 10.800 11.800 1.600-8.600 8.300 2.100 11.700L20 29.800 9.500 35.400l2.100-11.700L3 15.400l11.800-1.600z"/></svg>'; }

  // ═════════ temps et mouvement ═════════
  var jeton = 0;
  function plus(fn, ms) { var j = jeton; setTimeout(function () { if (j === jeton) fn(); }, PRESSE ? Math.min(ms, 40) : ms); }
  document.addEventListener('visibilitychange', function () { document.body.classList.toggle('pause', document.hidden); if (document.hidden) { tais(); lache(); if (ctx && ctx.state === 'running') try { ctx.suspend(); } catch (e) { } } else if (ctx) audio(); });

  // ═════════ la mémoire des mots : un mot manqué pèse plus lourd, un mot su s'allège ═════════
  var age = 4;
  function fiche(id) { var m = etat.mots[age]; return m[id] || (m[id] = { e: 0, v: 0 }); }
  function su(id) { if (!M[id] && !A.CARTES[id]) return; var f = fiche(id); f.v++; if (f.e) f.e--; }
  function rate(id) { if (!M[id] && !A.CARTES[id]) return; var f = fiche(id); f.v++; f.e = Math.min(6, f.e + 2); }
  function poids(id) { var f = etat.mots[age][id]; return f ? 1 + 2 * f.e + (f.v ? 0 : 1) : 2; }
  function toutDe(a, i) { var g = A.GARES[a][i]; return A.montres(g.fixe ? g.fixe[0].concat(g.fixe[1]) : Array.isArray(g.pool) ? g.pool : A.THEMES[g.pool]); }
  function vus(i) { var l = Object.keys(etat.mots[age]), k; for (k = 0; k < i; k++) if (!joueur() || etat.fait[age][A.GARES[age][k].id]) toutDe(age, k).forEach(function (x) { if (l.indexOf(x) < 0) l.push(x); }); return l; }

  // ═════════ les écrans ═════════
  var ECRANS = ['accueil', 'carte', 'jeu', 'arrivee', 'livre'], ecran = 'accueil', avantLivre = 'carte';
  function montre(e) {
    jeton++; lache(); ecran = e; ECRANS.forEach(function (x) { $(x).hidden = x !== e; }); document.body.dataset.ecran = e; $('maison').hidden = e === 'accueil'; $('retour').hidden = e !== 'accueil'; $('dico').hidden = e !== 'carte'; $('reecouter').hidden = e !== 'carte' || lecteur() || !synth; $('etapes').innerHTML = ''; $('titre').innerHTML = '';
  }
  function titre(t, sous) { $('titre').innerHTML = typo(t) + (sous ? '<small>' + typo(sous) + '</small>' : ''); }
  function vb(cx, w, h, s, frac) { return [cx - w / 2 / s, D.voie(cx) - h * frac / s, w / s, h / s].map(function (x) { return x.toFixed(1); }).join(' '); }
  function passagers() { var l = []; A.GARES[age].forEach(function (g, i) { if (etat.fait[age][g.id]) l.push(i); }); return l; }
  var TEINTES = ['#2f7fc6', '#e2a32a', '#8a6aa8'];
  function wagons() { var p = passagers(); return [0, 1, 2].map(function (k) { return D.wagon(TEINTES[k], [0, 1, 2].map(function (j) { return p.indexOf(3 * k + j) >= 0 ? 3 * k + j : null; })); }); }

  function accueil() {
    montre('accueil'); tais(); var b = $('accueil'), w = b.clientWidth, h = b.clientHeight, s = Math.max(0.42, Math.min(1.05, h / 720)), cx = 1190, x0 = cx - w / 2 / s - 40, x1 = cx + w / 2 / s + 40, y = D.voie(cx);
    if (accueil.w !== w || accueil.h !== h) {
      $('vitrine').innerHTML = '<svg viewBox="' + vb(cx, w, h, s, Math.min(0.6, Math.max(0.3, (document.querySelector('.ages').offsetTop - 9) / h))) + '"><g transform="translate(' + x0 + ' 0)">' + D.lointain(x1 - x0) + '</g>' + D.nuage(cx - 330, y - 330, 1.6, '#fff') + D.nuage(cx + 210, y - 300, 1.2, '#fff') + D.paysage(x0, x1) + '<g class="arrive"><g transform="translate(' + (cx + 150) + ' ' + y + ')">' + D.machine() + '</g>' + [0, 1].map(function (k) { return '<g transform="translate(' + (cx + 20 - k * 118) + ' ' + y + ')">' + D.wagon(TEINTES[k], k ? [3, 4, 5] : [0, 1, 6]) + '</g>'; }).join('') + '</g></svg>'; accueil.w = w; accueil.h = h;
    }
  }
  $('age4').querySelector('.img').innerHTML = '<svg viewBox="0 0 220 110" aria-hidden="true"><g transform="translate(6 8) scale(.92)">' + D.dessin('fuchs') + '</g><g transform="translate(116 14) scale(.86)">' + D.dessin('apfel') + '</g></svg>';
  $('age7').querySelector('.img').innerHTML = '<svg viewBox="0 0 220 110" aria-hidden="true">' + [['der', '#2464ad'], ['die', '#c4302a'], ['das', '#2c7a3a']].map(function (x, i) { return '<g transform="translate(' + (4 + i * 73) + ' 34)"><rect width="66" height="42" rx="9" fill="' + x[1] + '"/><text x="33" y="30" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="28" fill="#fff">' + x[0] + '</text><circle cx="16" cy="46" r="10" fill="#33302f"/><circle cx="50" cy="46" r="10" fill="#33302f"/><circle cx="16" cy="46" r="5" fill="#f2b63c"/><circle cx="50" cy="46" r="5" fill="#f2b63c"/></g>'; }).join('') + '</svg>';
  [4, 7].forEach(function (a) { $('age' + a).addEventListener('click', function () { age = serie(a); audio(); SON.sifflet(); carte(); dis([DE('Guten Tag!')].concat(morceaux(petit() ? choisir() : 'Choisis une gare, et en voiture !'))); }); });
  $('autreSerie').addEventListener('click', function () { age = { 3: 4, 4: 3, 7: 9, 9: 7 }[age]; audio(); SON.sifflet(); tais(); carte(); dis(morceaux(choisir())); });

  // ----- la carte : un grand paysage qui défile, le train suit la voie -----
  var ech = 1, trainX = 0, enRoute = false;
  function ouverte() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function courante() { var d = davance(), k, i; for (k = 0; k < 9; k++) { i = (d + k) % 9; if (!etat.fait[age][A.GARES[age][i].id]) return i; } return 8; }      // la première à faire, à partir de celles qui conviennent
  function arret(i) { return (i + 0.5) * D.PAS + 90; }
  function placeTrain(x) {
    trainX = x; [0, -130, -248, -366].forEach(function (d, k) { var g = $('v' + k); if (!g) return; var xx = x + d, y = D.voie(xx), a = Math.atan2(D.voie(xx + 20) - D.voie(xx - 20), 40) * 180 / Math.PI; g.setAttribute('transform', 'translate(' + xx.toFixed(1) + ' ' + (y - 1).toFixed(1) + ') rotate(' + a.toFixed(2) + ')'); });
  }
  var CHOISIR = 'Touche une gare, et en voiture !';
  function choisir() { return joueur() ? CHOISIR + ' Le train t’attend ici : ' + A.GARES[age][courante()].nom + '.' : CHOISIR; }
  $('reecouter').addEventListener('click', function () { audio(); dis(morceaux(choisir())); });
  function carte(depuis) {
    montre('carte'); enRoute = false; titre('Où va le train ?', ''); $('mot').hidden = true;
    var autre = $('autreSerie'); autre.hidden = !(age === 9 || age === 7 && grands() || age === 3 || age === 4 && petits()); autre.textContent = { 3: 'Gares suivantes', 4: 'Petites gares', 7: 'Grandes gares', 9: 'Premières gares' }[age];
    var m = $('monde'), w = m.clientWidth, h = m.clientHeight, i, ici = courante(), yh; ech = Math.max(0.43, Math.min(h / 760, w / (D.PAS * 2.1))); yh = h / ech; var haut = 560 - 0.6 * yh, large = Math.round(D.LARG * ech);
    var cle = [w, h].join(); if (carte.cle !== cle) {
      carte.cle = cle; carte.sol = '<svg width="' + large + '" height="' + h + '" viewBox="0 ' + haut + ' ' + D.LARG + ' ' + yh + '" aria-hidden="true">' + [[200, 60, 1.6], [900, 24, 1.3], [1500, 80, 1.7], [2150, 30, 1.4], [3260, 50, 1.6]].map(function (n) { return D.nuage(n[0], haut + n[1] + 20, n[2], '#fff'); }).join('') + D.paysage(0, D.LARG) + '</svg>';
      $('fond').innerHTML = '<svg width="' + Math.round(large * 0.5 + w) + '" height="' + h + '" viewBox="0 ' + haut + ' ' + (large * 0.5 + w) / ech + ' ' + yh + '">' + D.lointain((large * 0.5 + w) / ech) + '</svg>';
    }
    var W = wagons(), s = carte.sol + '<svg id="train" width="' + large + '" height="' + h + '" viewBox="0 ' + haut + ' ' + D.LARG + ' ' + yh + '" aria-hidden="true">' + W.map(function (x, k) { return '<g id="v' + (k + 1) + '">' + x + '</g>'; }).join('') + '<g id="v0">' + D.machine() + '</g></svg>';
    A.GARES[age].forEach(function (g, k) {
      var f = etat.fait[age][g.id], o = ouverte(k), x = (k + 0.5) * D.PAS * ech, y = (D.voie((k + 0.5) * D.PAS) - haut) * ech + 34; y = Math.min(y, h - (h < 330 ? 116 : 96));
      s += '<button type="button" class="gare' + (f ? ' fait' : '') + (o ? '' : ' fermee') + (k === ici ? ' ici' : '') + '" data-gare="' + k + '" style="left:' + x.toFixed(0) + 'px;top:' + y.toFixed(0) + 'px"' + (o ? '' : ' aria-disabled="true"') + '><i>' + (o ? k + 1 : '<svg viewBox="0 0 24 24"><rect x="4" y="11" width="16" height="10" rx="2"/><path d="M8 11V8a4 4 0 0 1 8 0v3" fill="none" stroke-width="3"/></svg>') + '</i><b>' + typo(g.nom) + '</b><small>' + typo(g.sujet) + '</small>' + (f && !petit() ? '<span class="etoiles">' + [1, 2, 3].map(function (n) { return etoile(n <= f); }).join('') + '</span>' : '') + '</button>';
    });
    $('piste').style.width = large + 'px'; $('piste').innerHTML = s;
    placeTrain(arret(depuis != null ? depuis : ici)); centre(trainX, true); fleches();
    if (depuis != null && depuis !== ici) plus(function () { roule(ici, function () { appelle(ici); }); }, 500); else appelle(ici);
  }
  function appelle(i) { var g = $('piste').querySelector('[data-gare="' + i + '"]'); if (g && !etat.fait[age][A.GARES[age][i].id]) g.classList.add('appel'); }
  function centre(x, net) { var m = $('monde'), v = (x - 60) * ech - m.clientWidth / 2; if (net || CALME) m.scrollLeft = v; else try { m.scrollTo({ left: v, behavior: 'smooth' }); } catch (e) { m.scrollLeft = v; } }
  function fleches() { var m = $('monde'); $('gauche').disabled = m.scrollLeft < 8; $('droite').disabled = m.scrollLeft > m.scrollWidth - m.clientWidth - 8; $('fond').style.transform = 'translateX(' + (-m.scrollLeft * 0.5).toFixed(1) + 'px)'; }
  $('monde').addEventListener('scroll', fleches, { passive: true });
  $('gauche').addEventListener('click', function () { SON.clic(); glisse(-1); }); $('droite').addEventListener('click', function () { SON.clic(); glisse(1); });
  function glisse(k) { var m = $('monde'), v = m.scrollLeft + k * Math.max(D.PAS * ech, m.clientWidth * 0.7); if (CALME) m.scrollLeft = v; else try { m.scrollTo({ left: v, behavior: 'smooth' }); } catch (e) { m.scrollLeft = v; } }
  function roule(i, fin) {
    var a = trainX, b = arret(i), t0 = null, dist = Math.abs(b - a), T = PRESSE ? 30 : Math.min(3200, 900 + dist * 1.5), j = jeton; if (CALME || dist < 5) { placeTrain(b); centre(b, true); fin(); return; }
    enRoute = true; SON.sifflet(); SON.roule(T / 1000); var roues = $('train').querySelectorAll('.roue');
    function pas(t) { if (j !== jeton) return; if (t0 === null) t0 = t; var k = Math.min(1, (t - t0) / T), e = k < 0.5 ? 2 * k * k : 1 - Math.pow(-2 * k + 2, 2) / 2, x = a + (b - a) * e, r; placeTrain(x); for (r = 0; r < roues.length; r++) roues[r].style.transform = 'rotate(' + ((x - a) * 4).toFixed(0) + 'deg)'; $('monde').scrollLeft = (x - 60) * ech - $('monde').clientWidth / 2; if (k < 1) requestAnimationFrame(pas); else { enRoute = false; fin(); } }
    requestAnimationFrame(pas);
  }
  $('piste').addEventListener('click', function (e) {
    var b = e.target.closest('[data-gare]'); if (!b || enRoute) return; var i = +b.dataset.gare; audio();
    if (!ouverte(i)) { SON.oups(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); var g = A.GARES[age][courante()]; $('mot').textContent = typo('D’abord, va à la gare ' + (courante() + 1) + ' : ' + g.nom + '.'); $('mot').hidden = false; dis(morceaux('Cette gare est encore fermée. Va d’abord à la gare numéro ' + (courante() + 1) + '.')); centre(arret(courante())); appelle(courante()); return; }
    SON.clic(); b.classList.remove('appel'); roule(i, function () { entre(i); });
  });

  // ═════════ entrer dans une gare : deux découvertes, et des questions ═════════
  var S = null;
  function entre(i) {
    var g = A.GARES[age][i], V = vus(i), L = A.appoint(age, i, V), etapes = [], avant = null;
    L.forEach(function (cartes, p) { var lot = A.montres(cartes); lot.forEach(function (x) { if (V.indexOf(x) < 0) V.push(x); }); etapes.push({ cartes: cartes }); var c = { age: age, lot: lot.slice(), avant: avant, vus: V.slice(), poids: poids, audible: audible() }; A.fabrique(g, p, A.QUESTIONS[age][p], c).forEach(function (q) { etapes.push({ q: q, c: { age: age, lot: lot, avant: null, vus: V, poids: poids } }); }); avant = lot; });
    S = { i: i, gare: g, etapes: etapes, k: -1, fautes: 0, dits: {}, repris: 0, n: 0, neuve: !etat.fait[age][g.id] }; montre('jeu'); titre(g.nom, g.sujet); decor();
    $('habitant').innerHTML = D.habitant(i); $('habitant').classList.remove('coucou'); void $('habitant').offsetWidth; $('habitant').classList.add('coucou'); suivant();
  }
  function decor() {
    var b = $('jeu'), w = b.clientWidth, h = b.clientHeight, z = $('zone'), cote = z.offsetLeft > 60, s = Math.max(0.7, Math.min(1.25, w / 900)), cx = (S.i + 0.5) * D.PAS + (cote ? w * 0.32 / s : 0), f = cote ? 0.8 : (z.offsetTop + 26 * s) / h, x0 = cx - w / 2 / s - 30, x1 = cx + w / 2 / s + 30;
    x0 = Math.max(-200, x0); $('decor').innerHTML = '<svg viewBox="' + vb(cx, w, h, s, f) + '"><g transform="translate(' + x0 + ' ' + (D.voie(cx) - 600) + ')">' + D.lointain(x1 - x0) + '</g>' + D.paysage(x0, Math.min(x1, D.LARG + 400)) + '</svg>';
  }
  function perles() { $('etapes').innerHTML = S.etapes.map(function (e, k) { return '<i class="' + (k < S.k ? 'fait' : k === S.k ? 'ici' : '') + '"></i>'; }).join(''); }
  function suivant() {
    jeton++; lache(); S.k++; S.verrou = false; S.pause = Date.now() + (PRESSE ? 0 : 350); $('panneau').hidden = true; if (S.k >= S.etapes.length) return arrivee(); perles(); var e = S.etapes[S.k];
    if (e.cartes) return decouverte(e.cartes); S.q = e.q; S.r = { faux: [], fait: [], n: 0, pas: 0, fautes: 0, charge: [], panier: {} }; S.dec = null;
    consigne(S.q.consigne); if (S.q.type === 'pantin') bullePantin(); if (S.q.type === 'dialogue') avanceDialogue(true); bulle(); dessine();
    var cle = age === 9 ? S.q.consigne : S.q.type, p = S.dits[cle] && lecteur() ? [] : morceaux(S.q.consigne); S.dits[cle] = 1; dis(p.concat(parle(), age === 9 || !petit() && !lecteur() ? enonce(!lecteur()) : [], petit() || lecteur() ? [] : reponses()));
  }
  function consigne(t) { $('quoi').textContent = typo(t); }
  $('muri').innerHTML = D.svg(D.muri());
  $('muri').addEventListener('click', function () { audio(); if (S) dis(morceaux(S.dec ? S.dec.dit : S.q.consigne).concat(S.dec ? [] : parle(), S.dec || petit() ? [] : enonce(true), S.dec || lecteur() ? [] : reponses())); });
  // les lignes à lire, dites aussi : la question en français, l'allemand par la voix allemande (jamais le trou)
  function enonce(tout) { var q = S.q; return (q.type === 'dialogue' ? [] : q.lignes || []).reduce(function (l, x) { if (x[0] === 'q') return l.concat(morceaux(x[1])); return x[0] === 'h' && !/___/.test(x[1]) || tout ? l.concat([DE(x[1].replace('___', '…'))]) : l; }, []).concat(tout && q.modele ? morceaux(q.modele) : []); }
  function reponses() { var q = S.q; return !q.opts || q.type === 'nbecoute' || q.bulle && q.bulle.cache && q.opts[0].de ? [] : q.opts.reduce(function (l, o) { return l.concat(o.de ? [DE(o.de)] : o.fr ? morceaux(o.fr + ' .') : []); }, []); }      // pour qui ne lit pas encore

  // ----- la bulle de l'habitant : seulement de l'allemand -----
  var DITS = { trier: 'Der, die, das?', mein: 'Mein? Meine?', etiquettes: 'Was ist das?', majuscule: 'Oh nein!', pluriel: 'Wie viele?', sonlit: 'Hör gut zu!', repondre: 'Hm …', dialogue: 'Sehr gut!', trou: 'Hm …', tri: 'Er, sie, es?', faute: 'Oh nein!' };
  function indice(q) { return !!q.suite && !(q.bulle && q.bulle.libre); }        // la réponse complète : on ne la dit que si l'enfant touche le haut-parleur
  function parle() { var q = S.q, b = q.bulle; return b && !indice(q) ? [DE(b.de)] : []; }
  function bulle() {
    var b = $('bulle'), q = S.q, u = q && !S.dec ? q.bulle : null, h = ''; $('scene').classList.toggle('seule', !u);
    if (S.dec) h = '<div class="txt">' + allemand(S.gare.de) + '</div>';
    else if (!u) h = q.type === 'interro' ? '<div class="txt">' + allemand(M[q.reponse].de) + (audible() ? '' : pron(M[q.reponse].pr)) + '</div>' : q.type === 'fenetre' ? '<div class="txt">' + allemand('Wie ist das Wetter?') + '</div>' : '<div class="txt">' + allemand(DITS[q.type] || '?') + '</div>';
    else {
      var cache = u.cache && !S.r.montre; h = '<button type="button" class="hp" aria-label="Écouter l’allemand">' + HP + '</button>';
      if (petit() && !audible() && u.img && q.type !== 'situation') h += '<span class="img">' + D.mot(u.img) + '</span>';
      h += '<div class="txt">' + (indice(q) && cache ? '<span class="aide">Un indice ?</span>' : cache ? (audible() ? '<span class="de">♪ …</span>' : u.pr ? pron(u.pr) : '<span class="long">' + allemand(u.de) + '</span>') : (u.pr ? '' : '<span class="long">') + allemand(u.de) + (audible() || !u.pr ? '' : pron(u.pr)) + (u.pr ? '' : '</span>')) + '</div>';
    }
    b.innerHTML = h; ajuste(b.querySelector('.txt'), b);
  }
  $('bulle').addEventListener('click', function () { if (!S || S.dec) return; audio(); var q = S.q, u = q.bulle; if (!u) { if (q.type === 'interro') dis([DE(M[q.reponse].de)]); return; } if (!audible() && indice(q)) { S.r.montre = true; $('bulle').querySelector('.txt').innerHTML = u.pr ? pron(u.pr) : allemand(q.suite[0] + ' …'); ajuste($('bulle').querySelector('.txt'), $('bulle')); } S.lent = !S.lent; dis([DE(u.de, S.lent)]); });

  // ----- le panneau : l'aide après une erreur, l'explication après une réussite -----
  function panneau(t, img, bravo, bouton) {
    var p = $('panneau'); p.className = (bravo ? 'bravo ' : '') + 'pop'; p.style.fontSize = ''; p.innerHTML = (img ? '<span class="img">' + img + '</span>' : '') + '<p>' + riche(t) + '</p>' + (bouton ? '<button type="button" class="suite" data-suite>Suite' + SUIV + '</button>' : '<button type="button" class="hp p" aria-label="Réécouter l’aide">' + HP + '</button>'); p.hidden = false; S.dit = t; ajuste(p.querySelector('p'), p); dis(morceaux(t));
  }
  $('panneau').addEventListener('click', function (e) { if (!S) return; audio(); if (e.target.closest('[data-suite]')) { if (S.passe) { S.passe = false; SON.clic(); suivant(); } return; } if (e.target.closest('.hp')) { dis(morceaux(S.dit)); return; } if (!S.passe) $('panneau').hidden = true; });
  // réduit le texte jusqu'à ce qu'il tienne dans sa boîte
  function ajuste(el, boite) { if (!el) return; var f = parseFloat(getComputedStyle(boite).fontSize), k = 0, h = boite.clientHeight; boite.style.fontSize = ''; el.style.zoom = ''; var ech1 = 1; function trop() { return el.scrollWidth > el.clientWidth + 1 || deborde(el) || boite.scrollHeight > boite.clientHeight + 2 || boite.scrollWidth > boite.clientWidth + 2; }
    if (boite.id === 'bulle') { var max = $('scene').clientHeight * (getComputedStyle($('scene')).flexDirection === 'column-reverse' ? 0.66 : 1); trop = function () { return boite.offsetHeight > max || el.scrollWidth > el.clientWidth + 1; }; var d = el.querySelectorAll('.de, .pron'); while (trop() && k++ < 14) { ech1 *= 0.94; Array.prototype.forEach.call(d, function (x) { x.style.fontSize = ''; x.style.fontSize = Math.max(13, parseFloat(getComputedStyle(x).fontSize) * ech1) + 'px'; }); } return; }
    while (trop() && k++ < 16 && f > 12) { f *= 0.95; boite.style.fontSize = f + 'px'; } }
  // un débordement réel : la police a de longues jambes, on lui laisse un tiers de ligne
  function deborde(x) { return x.scrollHeight > x.clientHeight + parseFloat(getComputedStyle(x).fontSize) * 0.34; }
  var ZOOM = !!(window.CSS && CSS.supports && CSS.supports('zoom', '0.9'));
  function serre(x) {       // une boîte pleine d'images et de texte : tout rapetisse ensemble, la boîte garde sa taille
    var s = x.style, k = ['left', 'top', 'width', 'height'], v = k.map(function (p) { return parseFloat(s[p]) || 0; }), z = 1; if (!ZOOM) return;
    while ((x.scrollWidth > x.clientWidth + 1 || deborde(x)) && z > 0.6) { z -= 0.04; x.classList.add('serre'); s.zoom = z; s.setProperty('--z', z); k.forEach(function (p, i) { s[p] = v[i] / z + 'px'; }); }
  }
  function tient(racine) {
    Array.prototype.forEach.call(racine.querySelectorAll('.fit'), function (x) {
      if (x.matches('.pose.fiche, .pose.tas, .pose.lignes, .pose.rame')) serre(x);
      var o = x.parentNode.closest('.opt.txt'), f = parseFloat(getComputedStyle(x).fontSize), k = 0; while ((x.scrollWidth > x.clientWidth + 1 || deborde(x) || (o && x.offsetHeight > o.clientHeight - 4)) && k++ < 18 && f > 11) { f *= 0.94; x.style.fontSize = f + 'px'; }
    });
  }

  // ═════════ découvrir les mots ═════════
  function decouverte(cartes) {
    S.q = null; S.dec = { cartes: cartes, n: 0, ouvertes: {}, lus: {}, dit: petit() ? 'Ouvre les caisses, et écoute !' : 'Découvre les mots de la gare !' }; consigne(S.dec.dit); bulle(); if (petit()) cartes.forEach(function (id) { if (etat.mots[age][id] && etat.mots[age][id].v) S.dec.ouvertes[id] = 1; }); dessine(); dis([DE(S.gare.de)].concat(morceaux(S.dec.dit))); if (!petit()) presente(0, true);
  }
  function connu(id) { A.carte(id).montre.forEach(function (x) { fiche(x); }); garde(); }
  function ditCarte(id) { var c = A.carte(id); if (c.genre === 'regle') return morceaux(c.texte); if (c.genre === 'tableau') return c.lignes.reduce(function (l, x) { return l.concat([DE(x[0])], lecteur() ? [] : morceaux(x[1] + ' .')); }, []).concat(lecteur() ? [] : morceaux(c.texte)); if (c.genre === 'nombres') return c.dit.map(function (x) { return DE(x); }); if (c.genre === 'liste') return c.liste.map(function (x) { return DE(M[x].de); }); if (c.genre === 'son') return morceaux(A.SONS[c.son].dit).concat([DE(A.complet(A.SONS[c.son].ex))], A.SONS[c.son].ex2 ? [DE(A.complet(A.SONS[c.son].ex2))] : []); if (c.genre === 'compose') { var s = A.COMPOSE[c.mot]; return [DE(A.complet(s[0])), DE(A.complet(s[1])), DE(A.complet(c.mot))]; } return [DE(A.complet(id))]; }
  function presente(n, muet) { S.dec.n = n; connu(S.dec.cartes[n]); if (!muet) { dessine(); dis(ditCarte(S.dec.cartes[n])); } else setTimeout(function (d) { if (S && S.dec === d && d.n === 0) dis(ditCarte(d.cartes[0])); }, PRESSE ? 10 : 2600, S.dec); }
  function caisse() { return '<svg viewBox="0 0 100 100" preserveAspectRatio="none"><rect width="100" height="100" fill="#c98f55"/><path d="M0 0H100V12H0zM0 88H100V100H0zM0 0H10V100H0zM90 0H100V100H90z" fill="#a9733f"/><path d="M10 37H90M10 63H90" stroke="#a9733f" stroke-width="2"/></svg>'; }
  function dessineDecouverte(w, h) {
    var d = S.dec, bas = 66, H = h - bas, s = '';
    if (petit()) {
      var g = grille(d.cartes.length, w, H - 8, 14, audible() ? 0.96 : 0.84, 290), reste = d.cartes.some(function (id) { return !d.ouvertes[id]; });
      d.cartes.forEach(function (id, k) { var c = g[k], o = d.ouvertes[id] ; s += '<button type="button" class="pose caisse' + (o ? ' ouverte' : '') + '" data-a="' + id + '" ' + st(c.x, c.y, c.w, c.h) + ' aria-label="' + (o ? esc(typo(M[id].fr)) : 'Une caisse à ouvrir') + '">' + (o ? D.mot(id) + '<div class="nom fit">' + motHtml(id) + '</div>' : caisse() + '<span class="pose" style="left:50%;top:50%;transform:translate(-50%,-50%);width:' + Math.round(c.h * 0.42) + 'px">' + D.svg('<circle cx="50" cy="50" r="46" fill="#fff6e3"/><path d="M50 82C18 60 20 30 38 28Q48 27 50 40Q52 27 62 28C80 30 82 60 50 82z" fill="#c8452f"/><path d="M50 66c-10-7-8-14-1-9V46M50 57c8-5 10 3 1 9" fill="none" stroke="#f2b63c" stroke-width="4" stroke-linecap="round"/>') + '</span>') + '</button>'; });
      if (!reste) s += '<div class="pose haut" ' + st(0, h - bas + 4, w, bas - 6) + '><button type="button" class="suite" data-a="+fin">En voiture !' + SUIV + '</button></div>';
    } else {
      var id2 = d.cartes[d.n], c2 = A.carte(id2), der = d.n === d.cartes.length - 1;
      s += '<div class="pose fiche fit' + (c2.genre === 'mot' ? '' : ' col') + '" ' + st(0, 0, w, H - 6) + '>' + ficheHtml(id2, c2, w, H) + '</div><div class="pose haut" style="left:0;top:' + (h - bas + 4) + 'px;width:' + w + 'px;height:' + (bas - 6) + 'px;justify-content:space-between"><button type="button" class="suite clair" data-a="+avant"' + (d.n ? '' : ' style="visibility:hidden"') + ' aria-label="Carte d’avant"><svg viewBox="0 0 24 24"><path d="M19 12H6M12 5l-7 7 7 7"/></svg></button><span class="pointsf">' + d.cartes.map(function (x, k) { return '<i class="' + (k === d.n ? 'ici' : '') + '"></i>'; }).join('') + '</span><button type="button" class="suite" data-a="' + (der ? '+fin' : '+apres') + '">' + (der ? 'Je joue !' : 'Suite') + SUIV + '</button></div>';
    }
    act.innerHTML = s; tient(act);
  }
  function im(id, t, carton) { return D.mot(id, carton ? 'carton' : '').replace('<svg', '<svg width="' + t + '" height="' + t + '"'); }
  function ficheHtml(id, c, w, h) {
    var hp = '<button type="button" class="hp p" data-a="+dire" aria-label="Écouter">' + HP + '</button>', t, m, s;
    if (c.genre === 'mot') { m = M[id]; t = Math.round(Math.min(w * 0.42, h * (w > h ? 0.8 : 0.44), 270)); return im(id, t) + '<div class="txt"><div class="grandmot">' + allemand(A.complet(id)) + '</div>' + (audible() ? '' : pron(A.completPr(id))) + '<div class="fr">' + typo(m.fr) + '</div>' + (m.pl ? '<div class="regle">Plusieurs : ' + allemand('die ' + m.pl) + '</div>' : '') + '<div class="haut" style="margin-top:6px">' + hp + '</div></div>'; }
    if (c.genre === 'regle') return '<h3>' + typo(c.titre) + '</h3>' + (id === 'r_genre' ? '<div class="haut">' + ['der', 'die', 'das'].map(function (a) { return '<span class="bac ' + a + '" style="position:relative;padding:2px 20px 13px;margin-bottom:12px">' + a + '</span>'; }).join('') + '</div>' : id === 'r_majuscule' ? '<div class="haut">' + im('eule', Math.min(110, h * 0.3)) + '</div>' : id === 'r_mein' ? '<div class="haut">' + im('vater', Math.min(100, h * 0.3)) + im('mutter', Math.min(100, h * 0.3)) + '</div>' : '') + '<p class="regle">' + riche(c.texte) + '</p>' + hp;
    if (c.genre === 'tableau') return '<div class="haut"><h3>' + typo(c.titre) + '</h3>' + hp + '</div><div class="liste rep tableau">' + c.lignes.map(function (x, k) { return '<button type="button" data-a="~' + k + '">' + allemand(x[0]) + '<small>' + typo(x[1]) + '</small></button>'; }).join('') + '</div>' + (c.texte ? '<p class="regle">' + riche(c.texte) + '</p>' : '');
    if (c.genre === 'nombres') return '<div class="haut"><h3>' + typo(c.titre) + '</h3>' + hp + '</div>' + (c.texte ? '<p class="regle">' + riche(c.texte) + '</p>' : '') + '<div class="liste">' + c.nb.map(function (n) { return '<button type="button" data-a="=n' + n + '"><b>' + n + '</b> ' + allemand(A.nombre(n)) + (audible() ? '' : '<small>' + A.nombrePr(n) + '</small>') + '</button>'; }).join('') + '</div>';
    if (c.genre === 'liste') return '<h3>' + typo(c.titre) + '</h3><div class="liste rep">' + c.liste.map(function (x) { return '<button type="button" data-a="=' + x + '">' + allemand(M[x].de) + (audible() ? '' : ' <small' + (autre() ? ' translate="no">“' : '>«\u00a0') + sonne(M[x].pr).replace(/-/g, '\u2011') + (autre() ? '”' : '\u00a0»') + '</small>') + '<small>' + typo(M[x].fr) + '</small></button>'; }).join('') + '</div>' + (c.texte ? '<p class="regle">' + riche(c.texte) + '</p>' : '');
    if (c.genre === 'son') { s = A.SONS[c.son]; t = Math.round(Math.min(110, h * 0.28)); return '<div class="haut"><span class="sonbig" lang="de">' + s.gr + '</span>' + hp + '</div><p class="regle">' + riche(s.dit) + '</p><div class="eq">' + [s.ex, s.ex2].filter(Boolean).map(function (x) { return '<div>' + im(x, t) + motHtml(x, true) + '</div>'; }).join('') + '</div>'; }
    s = A.COMPOSE[c.mot]; t = Math.round(Math.min(130, w * 0.24, h * 0.34)); return '<div class="eq"><div>' + im(s[0], t) + allemand(A.complet(s[0])) + '<br><small>' + typo(M[s[0]].fr) + '</small></div><b>+</b><div>' + im(s[1], t) + allemand(A.complet(s[1])) + '<br><small>' + typo(M[s[1]].fr) + '</small></div></div><div class="haut">' + im(c.mot, Math.round(t * 1.05)) + '<div><div class="grandmot">' + allemand(A.complet(c.mot)) + '</div>' + (audible() ? '' : pron(A.completPr(c.mot))) + '<div class="fr">' + typo(M[c.mot].fr) + '</div></div>' + hp + '</div>';
  }
  function faitDecouverte(a) {
    var d = S.dec, id; audio();
    if (a.charAt(0) === '=') { SON.clic(); dis([DE(A.complet(a.slice(1)))]); return; }
    if (a.charAt(0) === '~') { SON.clic(); dis([DE(A.carte(d.cartes[d.n]).lignes[+a.slice(1)][0])]); return; }
    if (a === '+dire') { dis(ditCarte(d.cartes[d.n])); return; } if (a === '+avant') { SON.clic(); if (d.n) presente(d.n - 1); return; } if (a === '+apres') { if (Date.now() - (d.t || 0) < (PRESSE ? 0 : 250)) return; d.t = Date.now(); SON.clic(); presente(d.n + 1); return; }
    if (a === '+fin') { d.cartes.forEach(connu); SON.cloche(); S.dec = null; suivant(); return; }
    id = a; if (!d.ouvertes[id]) { d.ouvertes[id] = 1; SON.caisse(); connu(id); dessine(); var b = act.querySelector('[data-a="' + id + '"]'); if (b) b.classList.add('pop'); } dis([DE(A.complet(id))]);
  }

  // ═════════ dessiner les activités ═════════
  function st(x, y, w, h) { return 'style="left:' + x.toFixed(1) + 'px;top:' + y.toFixed(1) + 'px;width:' + w.toFixed(1) + 'px;height:' + h.toFixed(1) + 'px"'; }
  function grille(n, w, h, gap, ratio, max, dx, dy) {        // n cases, les plus grandes possibles, centrées dans w × h
    var m = null, c, l, cw, ch, t, out = [], i; for (c = 1; c <= n; c++) { l = Math.ceil(n / c); cw = (w - gap * (c - 1)) / c; ch = (h - gap * (l - 1)) / l; t = Math.min(cw, ch * ratio, max || 9999); if (!m || t > m.t + 0.5) m = { c: c, l: l, t: t }; }
    var W = m.t, H = m.t / ratio, haut = (h - m.l * H - (m.l - 1) * gap) / 2; for (i = 0; i < n; i++) { var li = Math.floor(i / m.c), nb = li === m.l - 1 ? n - li * m.c : m.c, x0 = (w - nb * W - (nb - 1) * gap) / 2; out.push({ x: (dx || 0) + x0 + (i - li * m.c) * (W + gap), y: (dy || 0) + haut + li * (H + gap), w: W, h: H }); } return out;
  }
  function cases(n, w, h, gap, maxW, maxH, dx, dy) {         // des boutons de texte : larges et pas trop hauts
    var m = null, c, l, cw, ch, v, i, out = []; for (c = 1; c <= n; c++) { l = Math.ceil(n / c); cw = Math.min(maxW, (w - gap * (c - 1)) / c); ch = Math.min(maxH, (h - gap * (l - 1)) / l); v = Math.min(1, cw / (maxW * 0.86)) * 2 + Math.min(1, ch / 60) - c * 0.01; if (ch < 44) v -= 3; if (!m || v > m.v) m = { c: c, l: l, w: cw, h: ch, v: v }; }
    var haut = (h - m.l * m.h - (m.l - 1) * gap) / 2; for (i = 0; i < n; i++) { var li = Math.floor(i / m.c), nb = li === m.l - 1 ? n - li * m.c : m.c; out.push({ x: (dx || 0) + (w - nb * m.w - (nb - 1) * gap) / 2 + (i - li * m.c) * (m.w + gap), y: (dy || 0) + haut + li * (m.h + gap), w: m.w, h: m.h }); } return out;
  }
  function cls(id) { var r = S.r, faux = r.faux.indexOf(id) >= 0; return (faux ? ' faux' : '') + (r.gagne === id ? ' juste' : '') + (r.faux.length >= 2 && !faux && !r.gagne && S.q.bonne === id ? ' indice' : ''); }
  function nomDe(id) { var t = /^h(\d+)_(\d+)$/.exec(id); return t ? 'Horloge : ' + t[1] + ' h ' + (+t[2] || '') : M[id] ? esc(typo(audible() || autre() ? M[id].fr : A.complet(id))) : String(id); }
  function img(t) { return ' width="' + Math.max(10, t).toFixed(0) + '" height="' + Math.max(10, t).toFixed(0) + '"'; }
  function vignette(id, c, extra, libre) { return '<button type="button" class="pose opt' + cls(id) + (libre || '') + '" ' + extra + ' ' + st(c.x, c.y, c.w, c.h) + (S.r.faux.indexOf(id) >= 0 ? ' disabled' : '') + ' aria-label="' + nomDe(id) + '">' + D.mot(id).replace('<svg', '<svg' + img(Math.min(c.w, c.h) * 0.86)) + '</button>'; }
  function plateau(x, y, w, h, dedans, teinte, attr) { return '<div class="pose quai" ' + (attr || '') + ' ' + st(x, y, w, h) + '><svg width="' + w + '" height="' + h + '" viewBox="0 0 ' + (w / h * 110).toFixed(1) + ' 110" aria-hidden="true">' + D.plateau(teinte || TEINTES[S.i % 3], +(w / h * 110 - 14).toFixed(1)) + '</svg>' + (dedans || '') + '</div>'; }

  var R = {};
  R.charger = function (q, w, h) {
    var hw = Math.max(92, Math.min(150, h * 0.34)), ww = Math.min(w, hw * 3.6), H = h - hw - 6, s = '';
    grille(q.opts.length, w, H, 14, 1, 230).forEach(function (c, i) { var id = q.opts[i].id; if (S.r.gagne !== id) s += vignette(id, c, 'data-g="' + id + '"'); });
    act.innerHTML = s + plateau((w - ww) / 2, h - hw, ww, hw, S.r.gagne ? '<span class="pose" ' + st(ww / 2 - hw * 0.42, -hw * 0.16, hw * 0.8, hw * 0.8) + '>' + D.mot(S.r.gagne) + '</span>' : '', null, 'data-c="wagon"');
  };
  R.images = function (q, w, h) { var s = ''; grille(q.opts.length, w, h, 14, 1, 330).forEach(function (c, i) { s += vignette(q.opts[i].id, c, 'data-a="' + q.opts[i].id + '"'); }); act.innerHTML = s; };
  R.cache = function (q, w, h) {
    var s = ''; grille(q.opts.length, w, h * 0.9, 18, 1, 260, 0, h * 0.05).forEach(function (c, i) {
      var id = q.opts[i].id, dy = (i % 2 ? 1 : -1) * Math.min(8, h * 0.03), sorti = S.r.gagne === id, t = Math.min(c.w, c.h) * 0.9; s += '<button type="button" class="pose opt libre' + cls(id) + '" data-a="' + id + '" ' + st(c.x, c.y + dy, c.w, c.h) + (S.r.faux.indexOf(id) >= 0 ? ' disabled' : '') + ' aria-label="Quelqu’un se cache"><span class="pose" style="left:' + (c.w - t) / 2 + 'px;top:' + (sorti ? 0 : c.h * 0.03) + 'px;width:' + t + 'px">' + D.mot(id) + '</span>' + (sorti ? '' : '<span class="pose" style="left:0;bottom:0;width:' + c.w + 'px">' + D.svg(D.cachette(S.gare.id, i), '0 58 100 42') + '</span>') + '</button>';
    }); act.innerHTML = s;
  };
  R.repondre = function (q, w, h) {
    var cote = w > h * 1.15, tw = cote ? Math.min(h, w * 0.4) : Math.min(w, h * (h < 420 ? 0.36 : 0.42)), s = '<div class="pose" ' + st(cote ? 0 : (w - tw) / 2, cote ? (h - tw) / 2 : 0, tw, tw) + '>' + D.mot(q.scene).replace('<svg', '<svg' + img(tw)) + '</div>', x = cote ? tw + 14 : 0, y = cote ? 0 : tw + 10, bh = 62, W = w - x, H = h - y - bh - 8;
    cases(q.opts.length, W, H, 12, Math.max(330, Math.min(460, w * 0.6)), Math.max(96, Math.min(120, h * 0.15)), x, y).forEach(function (c, i) { var id = q.opts[i].id; s += '<button type="button" class="pose opt txt' + cls(id) + (S.r.choix === id ? ' choisi' : '') + '" data-a="' + id + '" ' + st(c.x, c.y, c.w, c.h) + (S.r.faux.indexOf(id) >= 0 ? ' disabled' : '') + '><span class="haut" style="gap:10px"><span class="hp" style="width:42px;height:42px">' + HP + '</span><span class="fit">' + motHtml(id) + '</span></span></button>'; });
    s += '<div class="pose haut" ' + st(x, h - bh, W, bh) + '><button type="button" class="suite" data-a="+ok"' + (S.r.choix && !S.r.gagne ? '' : ' style="visibility:hidden"') + '>C’est ça !' + OK + '</button></div>'; act.innerHTML = s; tient(act);
  };
  R.peindre = function (q, w, h) {
    var hw = h * 0.44, col = S.r.gagne ? M[S.r.gagne].hex : '#dcbf94', s = '<div class="pose haut" data-c="wagon" ' + st(0, 0, w, hw) + '><svg width="' + Math.min(w, hw * 1.7).toFixed(0) + '" height="' + hw.toFixed(0) + '" viewBox="-66 -92 132 94" aria-hidden="true">' + D.wagon(col, [S.i, null, null]) + '</svg></div>';
    grille(q.opts.length, w, h - hw - 8, 12, 1, 210, 0, hw + 8).forEach(function (c, i) { var id = q.opts[i].id, t = Math.min(c.w, c.h) * 0.92; s += '<button type="button" class="pose opt' + cls(id) + '" data-g="' + id + '" ' + st(c.x, c.y, c.w, c.h) + (S.r.faux.indexOf(id) >= 0 ? ' disabled' : '') + ' aria-label="' + nomDe(id) + '">' + D.svg(D.pot(M[id].hex)).replace('<svg', '<svg' + img(t)) + '</button>'; }); act.innerHTML = s;
  };
  R.tunnel = function (q, w, h) {
    var r = S.r, phase = r.phase || 0, hw = phase < 2 ? Math.min(h - 70, w * 0.5) : h * 0.42, ech1 = Math.min(w / 460, hw / 170), s, reste = q.montre;
    s = '<svg class="pose" style="left:0;top:0" width="' + w + '" height="' + hw.toFixed(0) + '" viewBox="' + (-w / ech1 / 2).toFixed(0) + ' -160 ' + (w / ech1).toFixed(0) + ' 175" aria-hidden="true"><path d="M-2000 2H2000" stroke="#5c6b78" stroke-width="5"/><g class="convoi">' + '<g transform="translate(150 0)">' + D.machine() + '</g><g transform="translate(-160 -92)">' + D.plateau('#c8452f', 240) + '</g>' + reste.map(function (id, i) { var x = -146 + i * 74; return phase === 2 && id === q.bonne ? (r.gagne ? '' : '<circle cx="' + (x + 32) + '" cy="-60" r="28" fill="#fff6e3" stroke="#c8452f" stroke-width="4" stroke-dasharray="8 7"/><text x="' + (x + 32) + '" y="-46" text-anchor="middle" font-size="42" font-weight="800" font-family="\'Baloo 2\',system-ui,sans-serif" fill="#c8452f">?</text>') || (r.gagne ? '<svg x="' + x + '" y="-94" width="66" height="66" viewBox="0 0 100 100">' + D.dessin(id) + '</svg>' : '') : '<svg x="' + x + '" y="-94" width="66" height="66" viewBox="0 0 100 100">' + D.dessin(id) + '</svg>'; }).join('') + '</g>' + (phase === 1 ? '<g class="mont"><path d="M-300 6V-70Q-280 -168 0 -168T300 -70V6z" fill="#6e8a5e"/><path d="M-300 6V-70Q-280 -168 0 -168L-20 -120Q-190 -110 -210 6z" fill="#7f9c6c"/></g>' : '') + '</svg>';
    if (!phase) s += '<div class="pose haut" ' + st(0, h - 62, w, 60) + '><button type="button" class="suite" data-a="+route">En route !' + SUIV + '</button></div>';
    if (phase === 2) grille(q.opts.length, w, h - hw - 8, 12, 1, 230, 0, hw + 8).forEach(function (c, i) { s += vignette(q.opts[i].id, c, 'data-a="' + q.opts[i].id + '"'); }); act.innerHTML = s;
  };
  R.compter = function (q, w, h) {
    var hw = Math.max(96, Math.min(170, h * 0.36)), lc = Math.min(100, w * 0.24), ww = Math.min(w - lc - 10, hw * 4.2), x0 = (w - ww - lc - 10) / 2, s = '', ch = S.r.charge, dedans = '', n = ch.length, par = Math.max(1, Math.ceil(n / (n > 5 ? 2 : 1))), t = Math.min((ww - 34) / Math.max(par, 5), hw * (n > 5 ? 0.33 : 0.56)); if (n > 5) t = Math.min((ww - 34) / par, hw * 0.33);
    grille(q.total, w, h - hw - 8, 10, 1, 150).forEach(function (c, i) { if (ch.indexOf(i) < 0) s += '<button type="button" class="pose jeton" data-g="' + i + '" ' + st(c.x, c.y, c.w, c.h) + ' aria-label="Charger">' + D.mot(q.objet).replace('<svg', '<svg style="margin:auto;pointer-events:none"' + img(c.w * 0.88)) + '</button>'; });
    ch.forEach(function (x, i) { var li = Math.floor(i / par), c = i % par, nb = li ? n - par : Math.min(par, n); dedans += '<span class="pose" ' + st((ww - nb * t) / 2 + c * t, hw * 0.58 - (n > 5 ? (li ? 1 : 2) : 1) * t, t, t) + '>' + D.mot(q.objet) + '</span>'; });
    act.innerHTML = s + plateau(x0, h - hw, ww, hw, dedans, null, 'data-c="wagon" data-a="+retire" role="button" tabindex="0" aria-label="En enlever un"') + '<button type="button" class="pose cloche" data-a="+cloche" ' + st(x0 + ww + 10, h - Math.max(hw, lc) + (Math.max(hw, lc) - lc) / 2, lc, lc) + ' aria-label="Tirer la cloche">' + D.svg(D.cloche()) + '</button>';
  };
  R.pantin = function (q, w, h) {
    var cote = w > h * 1.05, ph = cote ? h : h * 0.6, pw = ph * 220 / 260, zx = cote ? Math.max(pw + 12, w * 0.42) : 0, zy = cote ? 0 : ph + 6, x = cote ? (zx - 12 - pw) / 2 : (w - pw) / 2, reste = q.pieces.filter(function (p) { return S.r.fait.indexOf(p) < 0; }), base = A.PIECES.filter(function (p) { return q.pieces.indexOf(p) < 0; }).concat(S.r.fait);
    var s = '<div class="pose quai" data-c="pantin" ' + st(x, 0, pw, ph) + '>' + D.svg(D.pantin(base), '0 0 220 260').replace('<svg', '<svg width="' + pw + '" height="' + ph + '"') + '</div>'; grille(Math.max(1, reste.length), w - zx, h - zy, 12, 1, 190, zx, zy).forEach(function (c, i) { if (reste[i]) s += vignette(reste[i], c, 'data-g="' + reste[i] + '"', S.r.fautes >= 2 && S.r.derF === S.r.pas && reste[i] === q.ordre[S.r.pas] ? ' indice' : ''); }); act.innerHTML = s;
  };
  function texteTuile(q, t) { return q.type === 'ordre' ? null : q.type === 'semaine' ? M[t].de : q.type === 'composer' ? M[t].de : t; }
  R.suite = function (q, w, h) {
    var r = S.r, img4 = q.type === 'ordre', haut = '', hh = 0, cote = q.type === 'composer' && w > h * 1.2;
    if (q.type === 'composer') { hh = cote ? h : h * 0.3; haut = '<div class="pose haut" ' + (cote ? st(0, 0, w * 0.3, h) + ' ' : st(0, 0, w, hh)) + '><div class="haut" style="' + (cote ? 'flex-direction:column;gap:8px' : '') + '">' + im(q.image, Math.round(cote ? Math.min(w * 0.26, h * 0.5) : hh * 0.94), 1) + '<span class="modele">' + typo(q.modele) + '</span></div></div>'; }
    else if (q.modele) { hh = Math.min(76, h * 0.2); haut = '<div class="pose haut" ' + st(0, 0, w, hh) + '><span class="modele fit" style="max-width:100%">' + typo(q.modele) + '</span></div>'; } else if (q.grand) { hh = Math.min(100, h * 0.22); haut = '<div class="pose haut" ' + st(0, 0, w, hh) + '><span class="modele" style="font-size:' + (hh * 0.62).toFixed(0) + 'px;font-weight:800;line-height:1;color:#c8452f">' + q.grand + '</span></div>'; }
    var X = cote ? w * 0.32 : 0, W = w - X, Y = cote ? 0 : hh, H = h - Y, hr = H * (img4 ? 0.42 : 0.46), n = q.suite.length, tw = img4 ? Math.min((W - (n - 1) * 8 - 10) / n - 6, hr - 30, 120) : 0, loco = W > 560 && !img4 ? '<svg width="96" height="68" viewBox="-6 6 108 74" aria-hidden="true">' + D.loco() + '</svg>' : '', s;
    var places = q.suite.map(function (t, i) { var ok = i < r.pas; return '<span class="place' + (ok ? ' plein' : i === r.pas ? ' ici' : '') + '" lang="de"' + (img4 ? ' style="width:' + (tw + 6) + 'px;height:' + (tw + 6) + 'px;min-width:0;min-height:0;padding:2px;margin:0 3px 17px"' : '') + '>' + (ok ? (img4 ? D.mot(t).replace('<svg', '<svg style="width:' + tw + 'px;height:' + tw + 'px;margin:0"') : (q.type === 'composer' ? D.mot(t) : '') + esc(i && q.type === 'composer' && r.gagne ? M[t].de.toLowerCase() : texteTuile(q, t))) : '&nbsp;') + '</span>'; }).join('');
    s = haut + '<div class="pose rame fit quai' + (q.colle || (q.type === 'composer' && r.gagne) ? ' colle' : '') + '" data-c="rame" ' + st(X, Y, W, hr) + '>' + loco + places + '</div>';
    if (img4) grille(q.tuiles.length, W, H - hr - 6, 10, 1, 150, X, Y + hr + 6).forEach(function (c, i) { var t = q.tuiles[i]; if (r.fait.indexOf(i) < 0) s += '<button type="button" class="pose opt" data-g="' + i + '" ' + st(c.x, c.y, c.w, c.h) + ' aria-label="' + nomDe(t) + '">' + D.mot(t).replace('<svg', '<svg' + img(c.w * 0.92)) + '</button>'; });
    else s += '<div class="pose tas fit" ' + st(X, Y + hr + 4, W, H - hr - 4) + '>' + q.tuiles.map(function (t, i) { return '<button type="button" class="tuile' + (r.fait.indexOf(i) >= 0 ? ' mise' : '') + (S.r.derF === r.pas && r.fautes >= 2 && t === q.suite[r.pas] && r.fait.indexOf(i) < 0 ? ' indice' : '') + '" data-g="' + i + '" lang="de">' + (q.type === 'composer' ? D.mot(t) : '') + esc(texteTuile(q, t)) + '</button>'; }).join('') + '</div>';
    act.innerHTML = s; tient(act);
  };
  R.texte = function (q, w, h) {
    var haut = '', part = 0.42, cote = w > h * 1.25, court = q.opts.every(function (o) { return o.nb || String(o.de || o.fr).length < 14; }), t;
    function top(W, H) {
      if (q.type === 'sontrou') { t = Math.min(H * (cote ? 0.55 : 0.8), W * 0.4, 210); return '<div class="haut" style="' + (cote ? 'flex-direction:column;gap:6px' : '') + '">' + im(q.mot, Math.round(t), 1) + '<span class="grandmot" lang="de">' + esc(q.debut) + '<span class="trou">' + (S.r.gagne ? (q.debut === '' && S.r.gagne !== 'ss' ? A.maj(A.SONS[S.r.gagne].gr) : A.SONS[S.r.gagne].gr) : '&nbsp;') + '</span>' + esc(q.fin) + '</span></div>'; }
      if (q.type === 'sonlit') { t = Math.min(H * 0.5, W * 0.36, 130); return '<div class="haut"><span class="sonbig" lang="de">' + q.grand + '</span><div style="font-size:24px">' + im(q.exemple, Math.round(t), 1) + allemand(A.complet(q.exemple)) + '</div></div>'; }
      if (q.horloge) { t = Math.min(H, W, 300); return im(q.horloge, Math.round(t)); }
      if (q.lignes) return '<div class="lignes grandes fit">' + q.lignes.map(function (x) { return '<p class="' + (x[0] || 'n') + '">' + (x[0] === 'q' ? typo(x[1]) : '<span class="de" lang="de">' + esc(x[1]).replace('___', '<span class="trou">' + (S.r.gagne ? esc(q.bon) : '&nbsp;') + '</span>') + '</span>') + '</p>'; }).join('') + (q.fr ? '<p class="trad">' + typo(q.fr) + '</p>' : '') + '</div>';
      if (q.type === 'fenetre') { t = Math.min(H, W, 330); return '<div class="fenetre" style="width:' + t + 'px;height:' + t + 'px">' + D.mot(q.temps) + '</div>'; }
      if (q.type === 'pluriel') { var gp = grille(q.compte[0], W, H, 8, 1, 150); return '<div style="position:relative;width:100%;height:100%">' + gp.map(function (c) { return '<span class="pose" ' + st(c.x, c.y, c.w, c.h) + '>' + im(q.compte[1], Math.round(c.w), 1) + '</span>'; }).join('') + '</div>'; }
      if (q.type === 'interro') return '<div class="lignes fit" style="width:100%;max-height:100%"><p class="e" style="font-size:1.25em;font-weight:800" lang="de"><span class="trou" style="min-width:2.600em;text-align:center">' + (S.r.gagne ? A.maj(M[q.bonne].de) : '&nbsp;') + '</span>' + esc(q.reste) + '</p><p>' + allemand(M[q.reponse].de) + '</p></div>'; return '';
    }
    var avec = /^(sontrou|sonlit|fenetre|pluriel|interro)$/.test(q.type) || q.horloge || q.lignes && (q.lignes.length || q.fr), s = '', X = 0, Y = 0; if (avec) { if (cote) { X = w * 0.42; s = '<div class="pose haut" ' + st(0, 0, X - 12, h) + '>' + top(X - 12, h) + '</div>'; } else { Y = h * part; s = '<div class="pose haut" ' + st(0, 0, w, Y - 8) + '>' + top(w, Y - 8) + '</div>'; } }
    var nb = q.opts[0].nb, G = nb ? grille(q.opts.length, w - X, h - Y, 16, 1.5, 250, X, Y) : cases(q.opts.length, w - X, h - Y, 14, court ? Math.max(260, Math.min(340, w * 0.45)) : Math.max(460, Math.min(620, w * 0.8)), Math.max(104, Math.min(150, h * 0.19)), X, Y);
    G.forEach(function (c, i) { var o = q.opts[i]; s += '<button type="button" class="pose opt txt fit' + (nb ? ' nb' : '') + cls(o.id) + '" data-a="' + o.id + '" ' + st(c.x, c.y, c.w, c.h) + (S.r.faux.indexOf(o.id) >= 0 ? ' disabled' : '') + '><span' + (age === 9 && !court ? ' class="serree"' : '') + '>' + (nb ? o.nb + (o.euro ? ' €' : '') : o.de ? allemand(o.de) : typo(o.fr)) + '</span></button>'; });
    act.innerHTML = s; tient(act);
  };
  R.trier = function (q, w, h) {
    var r = S.r, n = q.bacs.length, gap = 12, cw = Math.min(250, (w - gap * (n - 1)) / n), hb = Math.max(104, h * 0.46), x0 = (w - n * cw - (n - 1) * gap) / 2, o = q.objets[r.pas], hc = h - hb - 20, s = '', lc = Math.min(w, Math.max(230, hc * 1.9));
    if (o) s += '<button type="button" class="pose opt" style="left:' + (w - lc) / 2 + 'px;top:0;width:' + lc + 'px;height:' + hc + 'px;flex-direction:row;gap:12px;padding:6px 12px" data-g="' + o.id + '">' + D.mot(o.id).replace('<svg', '<svg' + img(Math.min(hc * 0.86, lc * 0.42))) + '<span class="fit" style="min-width:0;font-size:' + Math.min(34, lc / 9).toFixed(0) + 'px" lang="de">' + (q.article ? allemand(A.complet(o.id)) : esc(M[o.id].de)) + (audible() ? '' : pron(M[o.id].pr)) + '</span></button>';
    q.bacs.forEach(function (b, i) { s += '<button type="button" class="pose bac ' + b + (r.fautes >= 2 && r.derF === r.pas && o && o.bac === b ? ' indice' : '') + '" data-c="' + b + '" data-a="' + b + '" lang="de" ' + st(x0 + i * (cw + gap), h - hb - 14, cw, hb) + '>' + b + '<span class="dedans">' + q.objets.slice(0, r.pas).filter(function (x) { return x.bac === b; }).map(function (x) { return '<span>' + esc(M[x.id].de) + '</span>'; }).join('') + '</span></button>'; }); act.innerHTML = s; tient(act);
  };
  R.etiquettes = function (q, w, h) {
    var r = S.r, cote = w > h * 1.3, L = q.objets.filter(function (x) { return r.fait.indexOf(x) < 0; }), wl = cote ? w * 0.36 : w, hl = cote ? h : Math.min(h * 0.34, 140), s = '', gw = cote ? w - wl - 12 : w, gh = cote ? h : h - hl - 8; if (!r.sel || L.indexOf(r.sel) < 0) r.sel = L[0];
    grille(q.cibles.length, gw, gh, 12, 0.86, 220).forEach(function (c, i) { var id = q.cibles[i], ok = r.fait.indexOf(id) >= 0; s += '<button type="button" class="pose cible' + (ok ? ' fait' : '') + (r.fautes >= 2 && r.derF === r.sel && id === r.sel ? ' indice' : '') + '" data-c="' + id + '" data-a="' + id + '" ' + st(c.x, c.y, c.w, c.h) + '>' + D.mot(id).replace('<svg', '<svg' + img(Math.min(c.w - 8, c.h - 48))) + '<em class="fit">' + (ok ? allemand(A.complet(id)) : '&nbsp;') + '</em></button>'; });
    cases(q.objets.length, wl, hl, 10, cote ? 300 : Math.min(260, (w - 10) / 2), 70, cote ? w - wl : 0, cote ? 0 : h - hl).forEach(function (c, i) { var id = q.objets[i]; if (r.fait.indexOf(id) < 0) s += '<button type="button" class="pose opt txt fit' + (r.sel === id ? ' choisie' : '') + '" data-g="' + id + '" ' + st(c.x, c.y, c.w, c.h) + '><span>' + allemand(A.complet(id)) + (audible() ? '' : pron(M[id].pr)) + '</span></button>'; }); act.innerHTML = s; tient(act);
  };
  R.majuscule = function (q, w, h) { var r = S.r, bas = q.fr ? 40 : 0; act.innerHTML = (bas ? '<div class="pose haut" ' + st(0, h - bas, w, bas) + '><span class="trad">' + typo(q.fr) + '</span></div>' : '') + '<div class="pose tas fit" ' + st(0, 0, w, h - bas) + '>' + q.tokens.map(function (t, i) { var ok = r.gagne === i; return '<button type="button" class="tuile' + (ok ? ' juste' : '') + (r.faux.indexOf(i) >= 0 ? ' faux' : '') + (r.faux.length >= 2 && !ok && i === q.bonne && r.gagne == null ? ' indice' : '') + '" data-a="' + i + '" lang="de" style="font-size:' + (w > 560 ? 36 : 26) + 'px;min-height:' + (w > 560 ? 78 : 58) + 'px' + (ok ? ';background:#d9f0c9' : '') + '"' + (r.faux.indexOf(i) >= 0 ? ' disabled' : '') + '>' + (ok && q.corrige ? '<span style="color:#2c7a3a">' + esc(q.corrige) + '</span>' : ok ? '<span><span style="color:#c8452f;font-size:1.300em">' + M[q.mots[0]].de.charAt(0) + '</span>' + esc(t.slice(1)) + '</span>' : esc(t)) + '</button>'; }).join('') + '</div>'; tient(act); };
  R.panier = function (q, w, h) {
    var r = S.r, cote = w > h * 1.2, n = q.rayon.length, bw = cote ? w * 0.44 : w, bh = cote ? h : h * 0.46, bx = cote ? w - bw : 0, by = cote ? 0 : h - bh, lc = Math.min(92, bw * 0.26), s = '';
    grille(n, cote ? w - bw - 12 : w, cote ? h : h - bh - 10, 10, 1, 170).forEach(function (c, i) { var id = q.rayon[i]; s += '<button type="button" class="pose opt" data-g="' + id + '" ' + st(c.x, c.y, c.w, c.h) + ' aria-label="Mettre dans le panier">' + D.mot(id).replace('<svg', '<svg' + img(c.w * 0.86)) + '</button>'; });
    var L = q.rayon.filter(function (x) { return r.panier[x]; }), pw = bw - lc - 10, d = ''; if (cote && bh > pw * 0.95) { by = (bh - pw * 0.95) / 2; bh = pw * 0.95; } grille(Math.max(1, L.length), pw - 24, bh - 34, 8, 1.3, 170, 12, 12).forEach(function (c, i) { if (L[i]) d += '<button type="button" class="pose jeton haut" style="left:' + c.x + 'px;top:' + c.y + 'px;width:' + c.w + 'px;height:' + c.h + 'px;gap:4px;font-size:' + (c.h * 0.42).toFixed(0) + 'px" data-a="-' + L[i] + '" aria-label="En enlever un">' + r.panier[L[i]] + D.mot(L[i]).replace('<svg', '<svg' + img(c.h * 0.7)) + '</button>'; });
    s += '<div class="pose quai" data-c="panier" ' + st(bx, by, pw, bh) + '><svg class="pose" style="left:0;top:0" width="' + pw + '" height="' + bh + '" viewBox="0 0 100 100" preserveAspectRatio="none"><path d="M0 6H100L93 94Q92 100 86 100H14Q8 100 7 94z" fill="#b57b45"/><path d="M3 30H97M5 54H95M7 78H93M25 6V100M50 6V100M75 6V100" stroke="#9c6636" stroke-width="1.500"/><rect width="100" height="10" rx="2" fill="#8a5a35"/></svg>' + d + '</div><button type="button" class="pose cloche" data-a="+cloche" ' + st(bx + pw + 10, by + (bh - lc) / 2, lc, lc) + ' aria-label="Tirer la cloche">' + D.svg(D.cloche()) + '</button>'; act.innerHTML = s;
  };
  R.dialogue = function (q, w, h) {
    var r = S.r, cote = w > h * 1.2, L = q.lignes, k = r.ligne, wl = cote ? w * 0.52 : w, hl = cote ? h : h * 0.5, s = '<div class="pose lignes fit" ' + st(0, 0, wl, hl) + '>' + L.map(function (x, i) { var fait = x.qui === 'h' || i < k || r.fini; return '<p class="' + (x.qui === 'e' ? 'e ' : '') + (fait ? '' : 'vide ') + (i > k + 1 ? 'apres' : '') + '">' + (fait ? (i > k + 1 ? '…' : allemand(M[x.id].de)) : i === k ? '?' : '…') + '</p>'; }).join('') + '</div>';
    if (!r.fini) { var o = L[k].opts; cases(o.length, cote ? w - wl - 14 : w, cote ? h : h - hl - 10, 12, Math.max(430, Math.min(600, w * 0.8)), Math.max(88, Math.min(120, h * 0.14)), cote ? wl + 14 : 0, cote ? 0 : hl + 10).forEach(function (c, i) { var id = o[i].id, faux = r.faux.indexOf(id) >= 0; s += '<button type="button" class="pose opt txt fit' + (faux ? ' faux' : '') + (r.faux.length >= 2 && id === L[k].id ? ' indice' : '') + '" data-a="' + id + '" ' + st(c.x, c.y, c.w, c.h) + (faux ? ' disabled' : '') + '><span>' + allemand(M[id].de) + '</span></button>'; }); } act.innerHTML = s; tient(act);
  };
  var COEUR = { charger: 'charger', cache: 'cache', situation: 'images', meteo: 'images', repondre: 'repondre', peindre: 'peindre', tunnel: 'tunnel', compter: 'compter', pantin: 'pantin', ordre: 'suite', phrase: 'suite', nbassembler: 'suite', semaine: 'suite', composer: 'suite', trier: 'trier', mein: 'trier', etiquettes: 'etiquettes', majuscule: 'majuscule', panier: 'panier', dialogue: 'dialogue', rang: 'suite', tri: 'trier', heure: 'images', faute: 'majuscule' };
  function coeur(q) { return COEUR[q.type] || 'texte'; }
  function dessine() { if (ecran !== 'jeu' || !S) return; lache(); var w = act.clientWidth, h = act.clientHeight; if (S.dec) dessineDecouverte(w, h); else if (S.q) R[coeur(S.q)](S.q, w, h); }

  // ═════════ répondre ═════════
  function erreur(x, etape, ids, el) {
    S.r.fautes++; S.fautes++; S.r.derF = etape; S.pause = Date.now() + (PRESSE ? 60 : 400); SON.oups(); if (el) { el.classList.remove('secoue'); void el.offsetWidth; el.classList.add('secoue'); }
    (ids || []).forEach(rate); S.r.rates = (S.r.rates || []).concat(ids || []); garde(); if (S.q.type === 'lis' && !S.r.montre) { S.r.montre = true; bulle(); } var t = A.aide(S.q, x, etape == null ? x : etapeMot(etape)), im1 = M[x] && !/^(ordre|semaine|phrase|nbassembler|majuscule|panier|compter)$/.test(S.q.type) ? D.dessin(x) ? D.mot(x) : '' : ''; panneau(t, im1);
  }
  function etapeMot(k) { var q = S.q; return q.type === 'ordre' ? q.suite[k] : q.type === 'pantin' ? q.ordre[k] : k; }
  function reussi(el, gros) {
    var q = S.q, r = S.r; S.verrou = true; r.fini = true; SON.bon(); q.mots.forEach(function (id) { if ((r.rates || []).indexOf(id) < 0) su(id); }); garde();
    if (S.neuve && joueur() && !(!r.fautes && petit() && cran() >= 8)) JR.resultat(!r.fautes);      // une fois par question d'une gare jamais réussie ; une série bien trop facile ne prouve rien
    if (r.fautes && q.encore && S.repris < 2) { S.repris++; S.etapes.push({ q: q.encore(), c: S.etapes[S.k].c }); perles(); }
    else if (r.fautes && S.repris < 2 && S.n < 40) { S.repris++; S.n++; var c = S.etapes[S.k].c, rr = (r.rates || q.mots).filter(function (x) { return M[x] || A.CARTES[x]; }), q2 = null; if (rr.length) try { var lot = q.type === 'sontrou' || q.type === 'sonlit' || !/^(charger|cache|situation|repondre|peindre|sens|ecoute|meteo|fenetre)$/.test(q.type) ? c.lot : rr; q2 = A.question(q.type, { age: age, lot: lot, avant: null, vus: c.vus, poids: poids }); } catch (e) { } if (q2) S.etapes.push({ q: q2, c: c }); perles(); }
    $('habitant').classList.remove('coucou'); void $('habitant').offsetWidth; $('habitant').classList.add('coucou');
    if (q.apres && !petit()) { S.passe = true; panneau(q.apres, '', true, true); return; }
    if (q.bravo) { $('panneau').hidden = true; $('bulle').innerHTML = '<div class="txt">' + allemand(q.bravo) + '</div>'; ajuste($('bulle').querySelector('.txt'), $('bulle')); dis([DE(q.bravo)]); } else $('panneau').hidden = true;
    plus(suivant, Math.min(3400, 1500 + (q.bravo || '').length * 60) + (gros || 0));
  }
  function memeId(a) { var o = S.q.opts && S.q.opts.filter(function (x) { return String(x.id) === String(a); })[0]; return o ? o.id : a; }

  // un élément posé quelque part : par le doigt (cible connue) ou d'un simple toucher (cible nulle)
  function pose(id, cible, el, depart) {
    if (!S || !S.q || S.verrou || Date.now() < S.pause) return; var q = S.q, r = S.r, c = coeur(q); audio();
    if (c === 'charger' || c === 'peindre') { if (r.faux.indexOf(id) >= 0) return; if (id !== q.bonne) { r.faux.push(id); dessine(); erreur(id, null, [q.bonne], act.querySelector('[data-g="' + id + '"]')); return; } vole(el, act.querySelector('[data-c]'), depart, function () { r.gagne = id; SON.pose(); dessine(); reussi(); }); return; }
    if (c === 'compter') { var n = +id; if (r.charge.indexOf(n) >= 0) return; $('panneau').hidden = true; r.charge.push(n); SON.pose(); dis([DE(A.nombre(r.charge.length))]); vole(el, act.querySelector('[data-c]'), depart, dessine, true); return; }
    if (c === 'pantin') { var veut = q.ordre[r.pas]; if (r.fait.indexOf(id) >= 0) return; if (id !== veut) { dessine(); erreur(id, r.pas, [veut], act.querySelector('[data-g="' + id + '"]')); dessine(); return; } vole(el, act.querySelector('[data-c]'), depart, function () { r.fait.push(id); r.pas++; SON.pose(); $('panneau').hidden = true; dessine(); if (r.pas >= q.ordre.length) return reussi(); SON.bon(); bullePantin(); bulle(); dis(parle()); }); return; }
    if (c === 'suite') { var k = +id, t = q.tuiles[k], bon = q.suite[r.pas]; if (r.fait.indexOf(k) >= 0) return; if (t !== bon) { erreur(t, r.pas, q.type === 'ordre' || q.type === 'semaine' ? [bon] : q.mots, el); var s = r.pas; if (r.fautes >= 2) { var b = act.querySelectorAll('[data-g]'); Array.prototype.forEach.call(b, function (x) { if (q.tuiles[+x.dataset.g] === bon && r.fait.indexOf(+x.dataset.g) < 0) x.classList.add('indice'); }); } return; }
      vole(el, act.querySelector('.place.ici'), depart, function () { r.fait.push(k); r.pas++; SON.pose(); $('panneau').hidden = true; if (r.pas >= q.suite.length) { r.gagne = 1; dessine(); reussi(); return; } dessine(); if (q.type !== 'phrase' && q.type !== 'rang') dis([DE(M[t] ? M[t].de : t)]); }); return; }
    if (c === 'trier') { if (cible) range(cible, el, depart); else { SON.clic(); dis([DE(M[id].de)]); } return; }
    if (c === 'etiquettes') { r.sel = id; if (cible) colle(cible, el, depart); else { SON.clic(); dis([DE(A.complet(id))]); dessine(); } return; }
    if (c === 'panier') { if ((r.panier[id] || 0) >= 9) return; $('panneau').hidden = true; r.panier[id] = (r.panier[id] || 0) + 1; SON.pose(); dis([DE(A.nombre(r.panier[id]))]); dessine(); }
  }
  function range(b, el, depart) { var q = S.q, r = S.r, o = q.objets[r.pas]; if (!o) return; if (o.bac !== b) { r.derF = r.pas; erreur(o.id, r.pas, [o.id], act.querySelector('[data-g]')); if (r.fautes >= 2) dessine(); return; } vole(el || act.querySelector('[data-g]'), act.querySelector('[data-c="' + b + '"]'), depart, function () { r.pas++; SON.pose(); $('panneau').hidden = true; dessine(); dis([DE(q.type === 'mein' ? b + ' ' + M[o.id].de : A.complet(o.id))]); if (r.pas >= q.objets.length) { q.bravo = ''; S.verrou = true; plus(function () { reussi(null, 200); }, 700); } }); }
  function colle(c, el, depart) { var q = S.q, r = S.r, id = r.sel; if (r.fait.indexOf(c) >= 0) return; if (c !== id) { erreur(id, id, [id], act.querySelector('[data-c="' + c + '"]')); $('panneau').querySelectorAll('.img').forEach(function (x) { x.remove(); }); if (r.fautes >= 2) { var g = act.querySelector('[data-c="' + id + '"]'); if (g) g.classList.add('indice'); } return; } vole(el || act.querySelector('[data-g="' + id + '"]'), act.querySelector('[data-c="' + c + '"]'), depart, function () { r.fait.push(id); r.sel = null; SON.pose(); $('panneau').hidden = true; dessine(); dis([DE(A.complet(id))]); if (r.fait.length >= q.objets.length) { S.verrou = true; plus(function () { reussi(null, 200); }, 700); } }); }
  function touche(a, el) {
    if (!S) return; if (S.dec) { if (Date.now() >= S.pause) faitDecouverte(a); return; } if (!S.q || S.verrou || Date.now() < S.pause) return; var q = S.q, r = S.r, c = coeur(q); audio();
    if (a === '+route') { r.phase = 1; dessine(); S.verrou = true; SON.sifflet(); SON.roule(1.6); plus(function () { r.phase = 2; S.verrou = false; dessine(); dis(parle()); }, CALME ? 700 : 1900); return; }
    if (a === '+retire') { if (r.charge.length) { r.charge.pop(); SON.clic(); $('panneau').hidden = true; dessine(); } return; }
    if (a.charAt(0) === '-' && c === 'panier') { var id2 = a.slice(1); if (r.panier[id2]) r.panier[id2]--; SON.clic(); $('panneau').hidden = true; dessine(); return; }
    if (a === '+cloche') { var b = act.querySelector('.cloche'); b.classList.remove('ding'); void b.offsetWidth; b.classList.add('ding'); SON.cloche(); if (c === 'compter') { if (!r.charge.length) { dis(parle()); return; } if (r.charge.length !== q.n) erreur(r.charge.length, null, q.mots); else reussi(); } else { var ok = q.rayon.every(function (x) { return (r.panier[x] || 0) === (q.commande[x] || 0); }); if (ok) reussi(); else if (q.rayon.some(function (x) { return r.panier[x]; })) erreur(r.panier, null, Object.keys(q.commande)); else dis(parle()); } return; }
    if (c === 'trier') return range(a); if (c === 'etiquettes') return colle(a);
    if (c === 'repondre') { if (a !== '+ok') { r.choix = a; $('panneau').hidden = true; SON.clic(); dis([DE(M[a].de)]); dessine(); return; } a = r.choix; if (!a) return; if (a !== q.bonne) r.choix = null; }
    if (c === 'dialogue') { var L = q.lignes[r.ligne]; if (a !== L.id) { r.faux.push(a); dessine(); erreur(a, null, [L.id], act.querySelector('[data-a="' + a + '"]')); return; } SON.pose(); r.faux = []; S.pause = Date.now() + (PRESSE ? 0 : 400); $('panneau').hidden = true; avanceDialogue(); bulle(); var dit = [DE(M[a].de)], suiv = r.fini ? q.lignes[r.apresL] : null; if (suiv && suiv.qui === 'h') dit.push(DE(M[suiv.id].de)); dessine(); if (r.fini) { S.verrou = true; dis(dit); plus(function () { reussi(null, 500); }, 1500); } else dis(dit.concat(parle())); return; }
    var id = memeId(a); if (c === 'majuscule') id = +a; if (r.faux.indexOf(id) >= 0) return;
    if (id !== q.bonne) { r.faux.push(id); dessine(); erreur(id, null, q.type === 'nblire' || q.type === 'nbecoute' || q.type === 'prix' ? q.mots : q.type === 'interro' || q.type === 'question' || q.type === 'reponse' ? [q.bonne] : [q.mots[0]], act.querySelector('[data-a="' + a + '"]')); return; }
    r.gagne = id; if (q.type === 'interro') r.gagne = q.bonne; if (q.bulle && q.bulle.cache) { r.montre = true; bulle(); } dessine(); reussi();
  }
  function bullePantin() { var id = S.q.ordre[S.r.pas]; S.q.bulle = A.demande(id); }
  function avanceDialogue(debut) { var q = S.q, r = S.r, L = q.lignes, k = debut ? 0 : r.ligne + 1; while (k < L.length && L[k].qui === 'h') k++; if (!debut) r.apresL = r.ligne + 1; if (k >= L.length) { r.fini = true; q.bulle = null; return; } r.ligne = k; var h = L[k - 1]; q.bulle = h && h.qui === 'h' ? { de: M[h.id].de, pr: M[h.id].pr } : L[k + 1] && L[k + 1].qui === 'h' ? { de: M[L[k + 1].id].de, pr: M[L[k + 1].id].pr } : null; }

  // ----- le vol d'une pièce jusqu'à sa place -----
  function vole(el, cible, depart, fin, libre) {
    var a = depart || (el && el.getBoundingClientRect()), b = cible && cible.getBoundingClientRect(), j = jeton; if (CALME || PRESSE || !el || !a || !b || !a.width) { if (!PRESSE && !libre && S) S.pause = Date.now() + 300; fin(); return; }
    var f = el.cloneNode(true), s = Math.min(1, Math.min(b.width, b.height) * 0.8 / Math.max(a.width, a.height)); f.className += ' vole'; f.removeAttribute('data-g'); f.disabled = true; f.style.cssText += ';left:' + a.left + 'px;top:' + a.top + 'px;width:' + a.width + 'px;height:' + a.height + 'px;transform:none;transition:transform .32s cubic-bezier(.4,0,.3,1)'; document.body.appendChild(f); el.style.visibility = 'hidden'; if (!libre) S.verrou = true; else fin();
    void f.offsetWidth; f.style.transform = 'translate(' + (b.left + b.width / 2 - a.left - a.width / 2) + 'px,' + (b.top + b.height / 2 - a.top - a.height / 2) + 'px) scale(' + s + ')'; setTimeout(function () { f.remove(); if (j === jeton && !libre && S) { S.verrou = false; fin(); } }, 330);
  }

  // ═════════ le doigt : un seul à la fois, un tremblement reste un toucher ═════════
  var tire = null;
  function lache() { if (!tire) return; var t = tire; tire = null; t.el.classList.remove('tire'); t.el.style.transform = ''; vise(null); try { t.el.releasePointerCapture(t.id); } catch (e) { } }
  function vise(c) { Array.prototype.forEach.call(act.querySelectorAll('.vise'), function (x) { if (x !== c) x.classList.remove('vise'); }); if (c) c.classList.add('vise'); }
  function sous(x, y, el) { var m = null, d = 1e9, e = el.getBoundingClientRect(), cx = e.left + e.width / 2, cy = e.top + e.height / 2; Array.prototype.forEach.call(act.querySelectorAll('[data-c]'), function (c) { var r = c.getBoundingClientRect(), g = 26; function dedans(px, py) { return px > r.left - g && px < r.right + g && py > r.top - g && py < r.bottom + g; } if (dedans(x, y) || dedans(cx, cy)) { var k = Math.hypot(x - r.left - r.width / 2, y - r.top - r.height / 2); if (k < d) { d = k; m = c; } } }); return m; }
  act.addEventListener('pointerdown', function (e) { if (tire || e.button > 0 || !S || S.verrou) return; var el = e.target.closest('[data-g]'); if (!el || el.disabled) return; tire = { id: e.pointerId, el: el, x: e.clientX, y: e.clientY, bouge: false, loin: 0 }; try { el.setPointerCapture(e.pointerId); } catch (x) { } });
  act.addEventListener('pointermove', function (e) { if (!tire || e.pointerId !== tire.id) return; var dx = e.clientX - tire.x, dy = e.clientY - tire.y, d = Math.hypot(dx, dy); tire.loin = Math.max(tire.loin, d); if (!tire.bouge && d < 12) return; tire.bouge = true; tire.el.classList.add('tire'); tire.el.style.transform = 'translate(' + dx + 'px,' + dy + 'px)'; vise(sous(e.clientX, e.clientY, tire.el)); });
  act.addEventListener('pointerup', function (e) {
    if (!tire || e.pointerId !== tire.id) return; var t = tire, d = Math.hypot(e.clientX - t.x, e.clientY - t.y), c = t.bouge ? sous(e.clientX, e.clientY, t.el) : null, r = t.bouge ? t.el.getBoundingClientRect() : null; lache();
    if (!t.bouge || (d < 28 && t.loin < 60)) pose(t.el.dataset.g, null, t.el); else if (c) pose(t.el.dataset.g, c.dataset.c, t.el, r);
  });
  act.addEventListener('pointercancel', function (e) { if (tire && e.pointerId === tire.id) lache(); }); window.addEventListener('blur', lache);
  act.addEventListener('click', function (e) { var g = e.target.closest('[data-g]'); if (g) { if (e.detail === 0 && !g.disabled) pose(g.dataset.g, null, g); return; } var a = e.target.closest('[data-a]'); if (a && !a.disabled) touche(a.dataset.a, a); });
  act.addEventListener('keydown', function (e) { if ((e.key === 'Enter' || e.key === ' ') && e.target.dataset && e.target.dataset.a === '+retire') { e.preventDefault(); touche('+retire'); } });
  document.addEventListener('contextmenu', function (e) { if (ecran === 'jeu') e.preventDefault(); });

  // Le navigateur avale parfois un toucher (doigt qui tremble de quelques pixels, toucher juste après un glisser) : si aucun clic n'arrive, on le fait nous-mêmes.
  var appui = null;
  document.addEventListener('pointerdown', function (e) { if (appui && appui.id !== e.pointerId && !e.isPrimary) return; var b = e.button > 0 ? null : e.target.closest('button, a, [data-a]'); appui = b && !b.closest('[data-g]') ? { id: e.pointerId, el: b, x: e.clientX, y: e.clientY } : null; }, true);
  document.addEventListener('pointerup', function (e) { var t = appui; if (!t || t.id !== e.pointerId) return; if (Math.hypot(e.clientX - t.x, e.clientY - t.y) > 28) { appui = null; return; } setTimeout(function () { if (appui !== t) return; appui = null; if (t.el.isConnected && !t.el.disabled) t.el.click(); }, 60); }, true);
  document.addEventListener('pointercancel', function (e) { if (appui && appui.id === e.pointerId) appui = null; }, true);
  document.addEventListener('click', function () { appui = null; }, true);

  // ═════════ l'arrivée ═════════
  function arrivee() {
    var i = S.i, g = S.gare, neuf = !etat.fait[age][g.id], f = S.fautes, n = petit() || f <= 1 ? 3 : f <= 5 ? 2 : 1, adresse = '', nom = D.HABITANTS[i].nom; etat.fait[age][g.id] = Math.max(etat.fait[age][g.id] || 0, n); garde();
    if (neuf) try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(petit() ? '4' : '7', 'allemand-' + age + '-' + g.id) || ''; } catch (e) { }
    var tout = passagers().length === 9; S = null; montre('arrivee'); titre(g.nom); SON.fete(); var k = Math.floor(i / 3), W = wagons()[k];
    $('arrivee').innerHTML = '<h2>' + typo(tout ? 'Le train est complet !' : nom + ' monte dans le train !') + '<small>' + typo(tout ? 'Tu as visité les neuf gares. Bravo, chef de gare !' : 'Encore ' + (9 - passagers().length) + ' passager' + (passagers().length < 8 ? 's' : '') + ' à aller chercher.') + '</small></h2>' + (!petit() ? '<div class="etoiles haut" style="gap:4px">' + [1, 2, 3].map(function (x) { return etoile(x <= n); }).join('') + '</div>' : '') + '<div class="quai2"><svg viewBox="-150 -118 300 126" aria-hidden="true"><path d="M-700 3H700" stroke="#7a4a29" stroke-width="7" stroke-dasharray="6 12"/><path d="M-700 1H700" stroke="#5c6b78" stroke-width="4"/><g transform="translate(-72 0)">' + W + '</g><g transform="translate(58 0)">' + D.machine() + '</g></svg></div><div class="boutons">' + (adresse ? '<a class="suite" style="background:var(--brique);box-shadow:0 4px 0 #8f2c1c" href="' + esc(adresse) + '">Ouvrir mon paquet de cartes</a>' : '') + '<button type="button" class="suite" data-v="route">Continuer le voyage' + SUIV + '</button><button type="button" class="suite clair" data-v="encore">Rejouer</button></div>';
    if (!CALME) { var c = ['#c8452f', '#f2b63c', '#2f7fc6', '#3f9b4f', '#f29ab8'], h = '', x; for (x = 0; x < 26; x++) h += '<i class="conf" style="left:' + (x * 3.9 + 1) + '%;background:' + c[x % 5] + ';animation-delay:' + (x * 37 % 11) / 10 + 's"></i>'; $('arrivee').insertAdjacentHTML('beforeend', h); plus(function () { Array.prototype.forEach.call(document.querySelectorAll('.conf'), function (y) { y.remove(); }); }, 4200); }
    dis([DE('Danke! Tschüss!')].concat(morceaux(tout ? 'Bravo ! Le train est complet !' : 'Bravo ! ' + nom + ' monte dans le train !') + (lecteur() ? '' : ' Touche la flèche pour continuer le voyage.'))); arrivee.i = i;
    // « Vas-y, écris ! » : de temps en temps, un bouton que l’enfant touche s’il en a envie (../ecriture/ecriture.js)
    if (window.Ecriture) Ecriture.invite($('arrivee').querySelector('.boutons'), { langue: 'de', petit: petit(), mots: toutDe(age, i).filter(function (id) { return M[id]; }).map(function (id) { return { mot: (M[id].art ? M[id].art + ' ' : '') + M[id].de, sens: M[id].fr, image: M[id].nom ? D.mot(id) : '' }; }) });
  }
  $('arrivee').addEventListener('click', function (e) { var b = e.target.closest('[data-v]'); if (!b) return; audio(); SON.clic(); tais(); if (b.dataset.v === 'encore') entre(arrivee.i); else { carte(arrivee.i); if (!lecteur()) dis(morceaux(choisir())); } });

  // ═════════ le petit dictionnaire ═════════
  var ONGLETS = [['salut', 'Bonjour'], ['foret', 'La forêt'], ['ferme', 'La ferme'], ['couleurs', 'Les couleurs'], ['nombres', 'Les nombres'], ['fruits', 'Les fruits'], ['corps', 'Le corps'], ['famille', 'La famille'], ['presente', 'Se présenter'], ['achats', 'Au marché'], ['jours', 'Les jours'], ['meteo', 'La météo'], ['composes', 'Mots-wagons'], ['choses', 'Les choses'], ['questions', 'Les questions']], onglet = null;
  function mots(t) { var th = t === 'choses' ? ['fete', 'sons', 'morceaux'] : t === 'jours' ? ['jours', 'quand'] : t === 'questions' ? ['interro', 'questions'] : [t]; return th.reduce(function (l, x) { return l.concat(A.THEMES[x]); }, []).filter(function (id) { return etat.mots[age][id]; }); }
  // aux grandes gares, le dictionnaire est un aide-mémoire : les règles et les tableaux déjà découverts
  function memoire(t) {
    var dispo = A.GARES[9].map(function (g, k) { return { k: String(k), g: g, l: toutDe(9, k).filter(function (id) { return etat.mots[9][id]; }) }; }).filter(function (x) { return x.l.length; }), a; if (ecran !== 'livre') montre('livre'); titre('Mon aide-mémoire');
    a = dispo.filter(function (x) { return x.k === (t || onglet); })[0] || dispo[0]; onglet = a && a.k;
    $('livre').innerHTML = a ? '<div class="onglets">' + dispo.map(function (x) { return '<button type="button" data-o="' + x.k + '" aria-pressed="' + (x === a) + '">' + typo(x.g.sujet) + '</button>'; }).join('') + '</div><div class="pages regles">' + a.l.map(function (id) { var c = A.carte(id); return '<button type="button" data-r="' + id + '"><b>' + typo(c.titre) + '</b>' + (c.lignes || []).map(function (x) { return '<span class="rl">' + allemand(x[0]) + ' <small>' + typo(x[1]) + '</small></span>'; }).join('') + (c.texte ? '<span class="rt">' + riche(c.texte) + '</span>' : '') + '</button>'; }).join('') + '</div>' : '<div class="pages"><p class="vide">' + typo('Ton aide-mémoire est encore vide. Va à une gare : les règles découvertes viendront se ranger ici !') + '</p></div>';
    var on = $('livre').querySelector('[aria-pressed="true"]'); if (on) try { on.scrollIntoView({ inline: 'center', block: 'nearest' }); } catch (e) { }
  }
  function livre(t) {
    if (age === 9) return memoire(t);
    var dispo = ONGLETS.filter(function (o) { return mots(o[0]).length; }); if (ecran !== 'livre') montre('livre'); var tot = Object.keys(etat.mots[age]).filter(function (x) { return M[x]; }).length; titre('Mon dictionnaire', tot + ' mot' + (tot > 1 ? 's' : '')); onglet = t || (dispo.some(function (o) { return o[0] === onglet; }) ? onglet : dispo[0] && dispo[0][0]);
    $('livre').innerHTML = dispo.length ? '<div class="onglets">' + dispo.map(function (o) { return '<button type="button" data-o="' + o[0] + '" aria-pressed="' + (o[0] === onglet) + '">' + typo(o[1]) + '</button>'; }).join('') + '</div><div class="pages">' + mots(onglet).map(function (id) { var m = M[id], d = D.dessin(id); return '<button type="button" data-m="' + id + '">' + (d ? D.mot(id) : m.n ? '<span class="nbt">' + m.n + '</span>' : '') + '<div>' + allemand(A.complet(id)) + pron(m.pr) + '<small>' + typo(m.fr) + '</small>' + (m.pl && !petit() && m.th !== 'jours' ? '<small>pluriel : ' + allemand('die ' + m.pl) + '</small>' : '') + '</div></button>'; }).join('') + '</div>' : '<div class="pages"><p class="vide">' + typo('Ton dictionnaire est encore vide. Va à la première gare : les mots découverts viendront se ranger ici !') + '</p></div>';
    var on = $('livre').querySelector('[aria-pressed="true"]'); if (on) try { on.scrollIntoView({ inline: 'center', block: 'nearest' }); } catch (e) { }
  }
  $('livre').addEventListener('click', function (e) { var o = e.target.closest('[data-o]'), m = e.target.closest('[data-m]'), r = e.target.closest('[data-r]'); audio(); if (r) { SON.clic(); dis(ditCarte(r.dataset.r)); return; } if (o) { SON.clic(); livre(o.dataset.o); } else if (m) { SON.clic(); dis([DE(A.complet(m.dataset.m))]); } });
  $('dico').addEventListener('click', function () { audio(); SON.clic(); tais(); livre(); });

  // ═════════ la barre ═════════
  $('maison').addEventListener('click', function () { SON.clic(); tais(); if (ecran === 'jeu') { var i = S ? S.i : null; S = null; carte(); if (i != null) { placeTrain(arret(i)); centre(trainX, true); } } else if (ecran === 'livre' || ecran === 'arrivee') carte(); else accueil(); if (ecran === 'carte' && !lecteur()) dis(morceaux(choisir())); });
  function majSon() { $('son').setAttribute('aria-pressed', etat.son ? 'false' : 'true'); $('son').setAttribute('aria-label', etat.son ? 'Couper le son' : 'Remettre le son'); majVoix(); }
  $('son').addEventListener('click', function () { etat.son = !etat.son; garde(); majSon(); if (etat.son) { audio(); SON.clic(); } else tais(); redessine(); });
  function redessine() { if (ecran === 'jeu' && S) { bulle(); dessine(); } else if (ecran === 'livre') livre(onglet); }
  var tr = 0; function taille() { clearTimeout(tr); tr = setTimeout(function () { if (ecran === 'accueil') accueil(); else if (ecran === 'carte') { if (enRoute) { jeton++; enRoute = false; } var x = trainX; carte(); placeTrain(x || arret(courante())); centre(trainX, true); } else if (ecran === 'jeu' && S) { decor(); bulle(); dessine(); var p = $('panneau'); if (!p.hidden) ajuste(p.querySelector('p'), p); } }, 120); }
  window.addEventListener('resize', taille); window.addEventListener('orientationchange', taille);
  window.addEventListener('pagehide', tais);
  window.addEventListener('pageshow', function (e) { if (e.persisted) { tais(); document.body.classList.remove('pause'); } });

  if (synth) { try { synth.addEventListener('voiceschanged', choisirVoix); } catch (e) { try { synth.onvoiceschanged = choisirVoix; } catch (x) { } } setTimeout(choisirVoix, 300); setTimeout(choisirVoix, 1500); }
  majSon(); accueil(); choisirVoix(); if (document.fonts && document.fonts.ready) document.fonts.ready.then(redessine);
  window.TrainAllemand = { etat: function () { return etat; }, partie: function () { return S; }, ecran: function () { return ecran; }, serie: function () { return age; }, entre: function (a, i) { age = a; entre(i); }, audible: audible };       // pour outils/jouer.js
})();
