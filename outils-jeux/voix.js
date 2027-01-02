// Contrôle commun de la voix : à 4 ans on ne lit pas. Même modèle que tous.js (dont il reprend les outils), dans Chromium piloté par Playwright.
//   node outils-jeux/voix.js                         tous les jeux
//   node outils-jeux/voix.js jeu-calcul jeu-train    seulement ceux-là
//   node outils-jeux/voix.js jeu-dessin/papier.html  un deuxième écran d'un jeu
//   options : --captures=DOSSIER   --json=FICHIER   --part=1/3   --touches=10 (6 en 3D)   --vitesse=1 (temps réel)   --ensemble=1 (un seul jeu à la fois)   --journal (tout ce qui est dit, toucher par toucher)
// Au plus trois jeux à la fois. Code de sortie 1 s'il reste un signalement sûr (✗).
//
// speechSynthesis est remplacé par une fausse voix : elle note chaque phrase, son heure, sa durée estimée et les coupures.
// Chaque jeu est ouvert à 4 ans et joué par des touchers variés (donc bons et mauvais), comme un enfant qui écoute avant de toucher.
// ✗ écran nouveau avec une consigne écrite et aucune phrase dite ; phrase coupée par une autre moins de 700 ms après son début, sans toucher ;
//   voix qui continue après le départ ou une fois le son coupé ; aucun moyen de réécouter, ou un bouton qui ne redit rien ;
//   réponse du jeu affichée mais non dite ; emoji, « undefined » ou balise dans le texte dit.
// · à vérifier dans le code : message sans aucun mot dit, bouton de suite non annoncé, phrase coupée plus tard, signe mal lu, cible petite.
// Hors 3D, le temps de la page passe trois fois plus vite (minuteries, horloges, animations et voix ensemble) : les durées notées restent celles de l'enfant.
// Un jeu sans bouton « 4 ans » (Académia, les cartes, les deuxièmes écrans) est rouvert avec un joueur de 4 ans, créé comme sur la page des joueurs ;
// s'il faut plusieurs gestes pour y entrer (tous.js, ENTREES), ils sont faits dans l'ordre et chaque écran traversé est écouté.
// Le navigateur refuse la voix avant le premier toucher : ce qui se tente avant n'est ni compté ni reproché.
'use strict';
var fs = require('fs'), path = require('path'), C = require('./tous.js'), option = C.option;
var RACINE = path.join(__dirname, '..'), args = process.argv.slice(2);
var CAPTURES = option('captures'), JSON_SORTIE = option('json'), JOURNAL = args.indexOf('--journal') >= 0, TOUCHES = +option('touches'), A_LA_FOIS = Math.min(3, +option('ensemble') || 3);

/* ---------- le temps accéléré ---------- */
function presser(v) {
  if (v === 1) return; var st = window.setTimeout, si = window.setInterval, raf = window.requestAnimationFrame, pn = performance.now.bind(performance), dn = Date.now, d0 = dn();
  window.setTimeout = function (f, d) { var a = [].slice.call(arguments, 2); return st.apply(window, [f, (d || 0) / v].concat(a)); };
  window.setInterval = function (f, d) { var a = [].slice.call(arguments, 2); return si.apply(window, [f, (d || 0) / v].concat(a)); };
  performance.now = function () { return pn() * v; }; Date.now = function () { return Math.round(d0 + (dn() - d0) * v); };
  var ts = Object.getOwnPropertyDescriptor(Event.prototype, 'timeStamp').get; Object.defineProperty(Event.prototype, 'timeStamp', { configurable: true, get: function () { return ts.call(this) * v; } });   // comparé à performance.now par les gardes anti double toucher
  window.requestAnimationFrame = function (f) { return raf.call(window, function (t) { f(t * v); }); };
}

/* ---------- la fausse voix ---------- */
function fausseVoix() {
  // après un lien du même site, Chromium garde la permission donnée par le toucher de la page d'avant (vérifié) : la page nouvelle peut parler d'elle-même
  var venu = false; try { venu = sessionStorage.__touche === '1'; addEventListener('pointerdown', function () { try { sessionStorage.__touche = '1'; } catch (e) {} }, true); } catch (e) {}
  function refusee() { return navigator.userActivation && !navigator.userActivation.hasBeenActive && !venu; }
  var V = window.__voix = { page: Math.random(),  dit: [], coupes: [], avant: 0, toucher: -1e9 }, file = [], cours = null, ecouteurs = {};
  addEventListener('pointerdown', function (e) { var b = e.target.closest && e.target.closest('button'); V.toucher = b && window.__ecoute && __ecoute.estRedire(b) ? Infinity : performance.now(); }, true);
  function duree(u) { return 250 + u.text.length * 70 / (u.rate || 1); }     // environ quatorze lettres par seconde
  function evt(u, type, erreur) { var e = new Event(type); e.utterance = u; e.charIndex = 0; e.elapsedTime = 0; if (erreur) e.error = erreur; try { u.dispatchEvent(e); if (typeof u['on' + type] === 'function') u['on' + type](e); } catch (x) { setTimeout(function () { throw x; }); } }
  function suivante() {
    if (cours || !file.length) return; var u = file.shift(), c = cours = { u: u, n: { texte: u.text, lang: u.lang || '', debut: performance.now(), duree: duree(u) } };
    V.dit.push(c.n); setTimeout(function () { if (cours === c) evt(u, 'start'); });
    c.fin = setTimeout(function () { if (cours !== c) return; c.n.fini = true; cours = null; evt(u, 'end'); suivante(); }, c.n.duree);
  }
  class Phrase extends EventTarget { constructor(t) { super(); this.text = t === undefined ? '' : String(t); this.lang = ''; this.rate = 1; this.pitch = 1; this.volume = 1; this.voice = null; } }
  var voix = [['fr-FR', 'Amélie'], ['en-GB', 'Kate'], ['en-US', 'Sam'], ['es-ES', 'Mónica'], ['de-DE', 'Anna'], ['zh-CN', 'Tingting']].map(function (v, i) { return { lang: v[0], name: v[1], voiceURI: v[1], localService: true, default: !i }; });
  var synthese = {
    getVoices: function () { return voix; }, onvoiceschanged: null, paused: false,
    get speaking() { return !!cours; }, get pending() { return file.length > 0; },
    pause: function () {}, resume: function () {},
    addEventListener: function (t, f) { (ecouteurs[t] = ecouteurs[t] || []).push(f); }, removeEventListener: function () {},
    speak: function (u) {
      if (refusee()) { V.avant++; setTimeout(function () { evt(u, 'error', 'not-allowed'); }); return; }
      if (!u.text.trim() || u.volume === 0) { setTimeout(function () { evt(u, 'end'); }); return; }   // les amorces muettes de certains navigateurs
      if (V.coupee && performance.now() - V.coupee.quand < 400) { V.coupee.n.par = u.text; V.coupee = null; }
      file.push(u); suivante();
    },
    cancel: function () {
      var c = cours, reste = file; file = []; cours = null;
      if (c) { clearTimeout(c.fin); var t = performance.now(); c.n.coupe = t - c.n.debut; c.n.seul = V.toucher < c.n.debut; V.coupee = { n: c.n, quand: t }; setTimeout(function () { evt(c.u, 'error', 'interrupted'); }); }
      reste.forEach(function (u) { V.dit.push({ texte: u.text, debut: performance.now(), duree: duree(u), coupe: 0, jamais: true, seul: V.toucher < performance.now() - 1000 }); setTimeout(function () { evt(u, 'error', 'canceled'); }); });
    }
  };
  // une phrase enregistrée (élément audio qui dit son texte dans data-texte) passe par la même fausse voix : notée, minutée, coupée comme les autres
  var jouer = HTMLMediaElement.prototype.play, pauser = HTMLMediaElement.prototype.pause;
  HTMLMediaElement.prototype.play = function () {
    var a = this, t = a.dataset.texte; if (!t || a.muted) return jouer.call(a);
    if (refusee()) { V.avant++; return Promise.reject(new DOMException('', 'NotAllowedError')); }
    if (a.__phrase && cours && cours.u === a.__phrase) synthese.cancel();
    var u = a.__phrase = new Phrase(t); u.lang = document.documentElement.lang; u.rate = a.playbackRate; u.onend = function () { if (a.__phrase === u) a.dispatchEvent(new Event('ended')); }; file.push(u); suivante(); return Promise.resolve();
  };
  HTMLMediaElement.prototype.pause = function () { var u = this.__phrase; this.__phrase = null; if (u && cours && cours.u === u) parler.cancel.call(synthese); else if (u) file = file.filter(function (x) { return x !== u; }); return pauser.call(this); };
  var parler = { cancel: synthese.cancel };
  Object.defineProperty(window, 'speechSynthesis', { value: synthese, configurable: true });
  window.SpeechSynthesisUtterance = Phrase;
}

/* ---------- ce qu'on regarde dans la page ---------- */
function regards() {
  var T = window.__tous, R = window.__ecoute = {};
  function sr(e) { var s = getComputedStyle(e); return s.clip !== 'auto' || /inset\((50|100)%/.test(s.clipPath); }
  function dedans(e) { var r = e.getBoundingClientRect(); return r.bottom > 0 && r.top < innerHeight && r.right > 0 && r.left < innerWidth; }
  function mots(t) { return (t.match(/[A-Za-zÀ-ÿœŒ]{2,}/g) || []).length; }
  R.textes = function () {       // les phrases écrites hors des boutons, avec « direct » pour ce que le jeu répond (aria-live)
    var l = [];
    document.querySelectorAll('body *').forEach(function (e) {
      if (/SCRIPT|STYLE|OPTION|NOSCRIPT/.test(e.tagName) || !e.firstChild || ![].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.data.trim(); })) return;
      if (e.closest('svg, button, a, label, summary, nav, header, footer, [role="button"], [aria-hidden="true"], [class*="parent"], [id*="parent"]') || !T.vu(e) || !dedans(e) || sr(e)) return;
      var t = e.innerText.trim().replace(/\s+/g, ' '), v = e.closest('[aria-live]:not([aria-live="off"]), [role="status"], [role="alert"]');
      if (mots(t) >= (v ? 3 : 4)) l.push({ t: t.slice(0, 160), direct: !!v });
    });
    return l;
  };
  function boutons() { return [].filter.call(document.querySelectorAll('button, [role="button"], [role="switch"]'), function (e) { return T.vu(e) && !e.disabled; }); }
  function dit(e) { return [e.id, e.getAttribute('aria-label'), e.title, e.textContent].join(' '); }
  function cible(e) { if (!e) return null; var p = T.atteint(e), r = e.getBoundingClientRect(); return p && { x: p[0], y: p[1], nom: T.nom(e), l: r.width, h: r.height }; }
  R.estRedire = function (e) { return /r[ée][ée]cout|redire|redis|r[ée]p[èée]te|relire|r[ée]entendre|[ée]couter? (la )?(consigne|question|encore|mission|phrase|aide)|^\s*(ecoute|ecouter|écouter|écoute|haut-?parleur)\b|lire (la consigne|à voix haute)/i.test(dit(e)); };
  R.redire = function () { return cible(boutons().filter(function (e) { return R.estRedire(e) && T.atteint(e); })[0]); };
  var exclu = T.exclu; T.exclu = function (e) { return exclu(e) || R.estRedire(e) || R.estSon(e) || /r[ée]glage|\bparents?\b/i.test(dit(e)); };   // ces boutons ont leur propre épreuve ; les réglages sont pour les grands
  R.estSon = function (e) { return !/essai/i.test(e.id) && /\bson\b|voix|muet/i.test([e.id, e.getAttribute('aria-label'), e.title].join(' ').replace(/([a-z])([A-Z])/g, '$1 $2').replace(/[-_]/g, ' ')) && !/r[ée][ée]cout|redire|[ée]coute/i.test(dit(e)); };
  R.son = function () { return cible(boutons().filter(function (e) { return R.estSon(e) && T.atteint(e); })[0]); };
  R.suite = function () { return boutons().filter(function (e) { return /continuer|suivante?\b|la suite|^\s*suite\b/i.test(dit(e)) && !/pr[ée]c[ée]dent/i.test(dit(e)) && !e.closest('nav, header') && T.atteint(e); }).map(T.nom)[0] || ''; };
  R.ecran = function () { return (document.body.dataset.ecran || '') + '|' + [].filter.call(document.querySelectorAll('section, dialog, main, .ecran, [role="dialog"]'), T.vu).map(function (e) { return e.id || e.className; }).join(','); };
  R.etat = function () { return { textes: R.textes(), suite: R.suite(), ecran: R.ecran(), redire: R.redire(), dit: __voix.dit.length, parle: speechSynthesis.speaking }; };
}
function plat(t) { return t.toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, '').replace(/œ/g, 'oe').match(/[a-z]{3,}/g) || []; }
function partage(ecrit, dit) { var d = plat(dit), e = plat(ecrit); return e.length ? e.filter(function (m) { return d.indexOf(m) >= 0; }).length / e.length : 1; }

/* ---------- un jeu ---------- */
async function controler(nav, base, jeu) {
  var graves = {}, doutes = {}, journal = [];
  function note(ou, liste, quoi) { (liste[quoi] = liste[quoi] || []).indexOf(ou) < 0 && liste[quoi].push(ou); }
  var src = C.source(jeu), adresse = C.adresse(base, jeu);
  var en3d = /WebGLRenderer|three(\.|-)/.test(src);
  var touches = TOUCHES || (en3d ? 6 : 10), vite = +option('vitesse') || (en3d ? 1 : 3), pause = function (ms) { return C.pause(ms / vite); };
  var ctx = await nav.newContext({ viewport: { width: 390, height: 844 }, deviceScaleFactor: 1, hasTouch: true, isMobile: true });
  await ctx.route(function (u) { return u.origin !== base; }, function (r) {
    if (/fonts\.googleapis\.com/.test(r.request().url())) return r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + base + '/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' });
    if (/^(data|blob):/.test(r.request().url())) return r.continue(); r.abort();
  });
  async function ouvrir() {
    var p = await ctx.newPage(); p.setDefaultTimeout(20000);
    p.on('pageerror', function (e) { note('page', graves, 'exception : ' + String(e.message || e).split('\n')[0]); });
    p.on('dialog', function (d) { d.dismiss().catch(function () {}); });
    if (vite > 1) { var cdp = await ctx.newCDPSession(p); await cdp.send('Animation.enable'); await cdp.send('Animation.setPlaybackRate', { playbackRate: vite }); await p.addInitScript(presser, vite); }
    await p.addInitScript(C.outilsPage); await p.addInitScript(fausseVoix); await p.addInitScript(regards);
    await p.goto(adresse, { waitUntil: 'load', timeout: 45000 });
    if (!sansAge) await p.waitForFunction(function () { return __tous.age(4); }, null, { timeout: en3d ? 45000 : 4000, polling: 150 }).catch(function () {});
    await pause(en3d ? 600 : 350); return p;
  }
  async function toucher(p, c) { await p.touchscreen.tap(c.x, c.y); }
  async function silence(p, mini, maxi) {    // l'enfant écoute : on attend que la voix se taise
    var d = Date.now(); await pause(mini);
    while ((Date.now() - d) * vite < maxi) { if (!await p.evaluate(function () { return speechSynthesis.speaking; })) { await pause(250); if (!await p.evaluate(function () { return speechSynthesis.speaking; })) return; } await pause(120); }
  }
  async function choisir(p) {
    var h = (await p.evaluateHandle(function () { return __tous.age(4); })).asElement(); if (!h) return false;
    await h.evaluate(function (x) { x.scrollIntoView({ block: 'nearest' }); }); var pt = await h.evaluate(function (x) { return __tous.atteint(x); }); if (!pt) return false;
    await p.touchscreen.tap(pt[0], pt[1]); return true;
  }
  async function attendreVoix(p) {           // faire parler le jeu, pour voir s'il sait se taire
    if (await p.evaluate(function () { return speechSynthesis.speaking; })) return true;
    var r = await p.evaluate(function () { return __ecoute.redire(); }); if (r) { await toucher(p, r); await pause(200); }
    return p.evaluate(function () { return speechSynthesis.speaking; });
  }
  function relever(l, ou) {
    l.forEach(function (n) {
      var t = n.texte.replace(/\s+/g, ' '), court = '« ' + t.slice(0, 70) + ' »', m;
      if ((m = t.match(/(?![©®™↔↕])\p{Extended_Pictographic}|undefined|\bNaN\b|\bnull\b|\[object|<\/?[a-z]+[^>]*>/u))) note(ou, graves, 'texte dit mal lisible (' + m[0] + ') : ' + court);
      else if ((m = t.match(/[→←↑↓↔★☆♥✓✔✗✘×÷=_•*|#~<>−☐]|\s\/\s/))) note(ou, doutes, 'signe peut-être mal lu (' + m[0].trim() + ') : ' + court);
      if (n.par !== undefined && n.seul && n.par !== n.texte) {
        if (n.coupe < 40) return; else if (n.coupe < 700) note(ou, graves, 'phrase coupée après ' + Math.round(n.coupe) + ' ms : ' + court + ' par « ' + n.par.slice(0, 50) + ' »');
        else if (n.duree - n.coupe > 1200) note(ou, doutes, 'phrase coupée à ' + Math.round(n.coupe / n.duree * 100) + ' % : ' + court + ' par « ' + n.par.slice(0, 50) + ' »');
      }
    });
  }

  // sans bouton d'âge : un joueur de 4 ans, puis le jeu de nouveau
  async function joueurDe4() {
    var fait = await p.evaluate(function () { return !!(window.Joueurs && Joueurs.possible && Joueurs.creer({ nom: 'Essai', perso: 'renard', couleur: Joueurs.COULEURS[0], age: 4 })); }).catch(function () { return false; });
    if (fait) { await p.close(); sansAge = true; p = await ouvrir(); } return fait;
  }
  var chemin = C.ENTREES[jeu] || [], sansAge = chemin.length > 0, p = await ouvrir(), sansRedire = [], vuRedire = false, vus = {}, redireTente = 0;
  try {
    if (chemin.length || !await p.evaluate(function () { return !!__tous.age(4); })) await joueurDe4();
    var av = await p.evaluate(function () { return __ecoute.etat(); });
    av.textes.forEach(function (t) { vus[t.t] = 1; }); var ditVu = av.dit;      // ce qui était dit au dernier relevé des textes : une phrase partie juste après compte, même si le toucher suivant la coupe
    for (var i = 0; i <= touches + chemin.length; i++) {
      var nom, ou, c = null, avantPage = await p.evaluate(function () { return [__voix.dit.length, __voix.page, document.documentElement.lang]; }), n0 = Math.min(avantPage[0], ditVu);
      if (!i) { nom = '4 ans'; if (!sansAge && !await choisir(p)) { note('entrée', doutes, 'pas de bouton « 4 ans » à l’entrée'); } }
      else { c = i <= chemin.length ? await (await p.waitForFunction(C.viser, chemin[i - 1], { timeout: 60000, polling: 200 })).jsonValue() : await p.evaluate(function () { return __tous.suivant(); }); if (!c) c = { x: 60 + i * 97 % 270, y: 260 + i * 131 % 420, nom: 'au milieu de l’image' }; nom = c.nom; await toucher(p, c); }
      ou = i + ' ' + nom; await silence(p, i ? 1100 : 1500, 9000);
      if (!i && sansAge) {      // l'écran d'arrivée : rien n'a encore été touché, le navigateur refuse la voix ; on note seulement ce qui est écrit, une fois tout arrivé
        await p.waitForFunction(function () { return [].some.call(document.querySelectorAll('button'), function (b) { return __tous.vu(b) && !b.disabled && __tous.atteint(b); }); }, null, { timeout: en3d ? 45000 : 4000, polling: 150 }).catch(function () {});
        av = await p.evaluate(function () { return __ecoute.etat(); }); av.textes.forEach(function (t) { vus[t.t] = 1; }); ditVu = av.dit; continue;
      }
      if (p.url().indexOf(adresse) !== 0) { note(ou, doutes, 'le toucher fait quitter le jeu'); break; }
      var autrePage = await p.evaluate(function () { return [__voix.page, document.documentElement.lang]; });
      if (autrePage[0] !== avantPage[1]) n0 = 0;      // un autre écran, dans une autre page
      if (autrePage[0] !== avantPage[1] && autrePage[1] !== avantPage[2]) {      // l'enfant a changé de langue : la page se recharge, rien n'y a encore été touché, le navigateur refuse la voix. Comme à l'arrivée, on note seulement ce qui est écrit
        av = await p.evaluate(function () { return __ecoute.etat(); }); av.textes.forEach(function (t) { vus[t.t] = 1; }); ditVu = av.dit; continue;
      }
      var e = await p.evaluate(function () { return __ecoute.etat(); });
      var nouveaux = e.textes.filter(function (t) { return !vus[t.t]; }), change = e.ecran !== av.ecran;
      if (nouveaux.length && e.dit === n0) { await silence(p, 1700, 9000); e = await p.evaluate(function () { return __ecoute.etat(); }); nouveaux = nouveaux.filter(function (t) { return e.textes.some(function (x) { return x.t === t.t; }); }); }
      if (e.suite && !av.suite) { await silence(p, 2000, 9000); e = await p.evaluate(function () { return __ecoute.etat(); }); }
      var l = await p.evaluate(function (n) { return __voix.dit.slice(n); }, n0), dit = l.map(function (x) { return x.texte; }).join(' ');
      if (JOURNAL) journal.push('    ' + ou + '  [' + e.ecran + ']' + l.map(function (x) { return '\n        dit : ' + x.texte + (x.coupe !== undefined ? ' (coupé à ' + Math.round(x.coupe) + ' ms' + (x.seul ? '' : ', toucher') + ')' : ''); }).join('') + nouveaux.map(function (t) { return '\n        écrit' + (t.direct ? ' (réponse)' : '') + ' : ' + t.t; }).join('') + (e.redire ? '' : '\n        pas de réécoute'));
      if (nouveaux.length && !l.length && !e.parle) {
        var d = nouveaux.filter(function (t) { return t.direct; })[0];
        if (change || !i) note(ou, graves, 'écran nouveau, rien de dit : « ' + nouveaux[0].t.slice(0, 90) + ' »');
        else if (d) note(ou, graves, 'réponse affichée, rien de dit : « ' + d.t.slice(0, 90) + ' »');
        else note(ou, doutes, 'texte nouveau, rien de dit : « ' + nouveaux[0].t.slice(0, 90) + ' »');
      } else nouveaux.forEach(function (t) { if ((t.direct || t.t.length > 30) && partage(t.t, dit) < .2) note(ou, doutes, 'écrit, mais autre chose est dit : « ' + t.t.slice(0, 70) + ' » / « ' + dit.slice(0, 60) + ' »'); });
      if (e.suite && !av.suite && !/touch|appui|clique|fl[èe]che|continu|suivant|bouton/i.test(dit)) note(ou, doutes, 'bouton de suite non annoncé : ' + e.suite);
      if (e.redire) {
        vuRedire = true; if (e.redire.l < 43.5 || e.redire.h < 43.5) note(ou, doutes, 'bouton pour réécouter de ' + Math.round(e.redire.l) + '×' + Math.round(e.redire.h) + ' : ' + e.redire.nom);
        if (!redireTente && l.length && i) { redireTente = 1; var nb = e.dit; await toucher(p, e.redire); await pause(500); if (await p.evaluate(function () { return __voix.dit.length; }) === nb) note(ou, graves, 'le bouton pour réécouter ne dit rien : ' + e.redire.nom); await silence(p, 100, 9000); }
      } else if (nouveaux.length || l.length) sansRedire.push(ou);
      if (CAPTURES && (change || i % 5 === 0)) await p.screenshot({ path: path.join(CAPTURES, C.nomFichier(jeu) + '-v' + i + '.jpg'), type: 'jpeg', quality: 60 }).catch(function () {});
      e.textes.forEach(function (t) { vus[t.t] = 1; }); ditVu = e.dit; av = await p.evaluate(function () { return __ecoute.etat(); });
    }
    if (!vuRedire) note('partout', graves, 'aucun moyen visible de réécouter'); else if (sansRedire.length) note(sansRedire.slice(0, 3).join(' ; '), doutes, 'pas de réécoute sur certains écrans');
    relever(await p.evaluate(function () { return __voix.dit; }), 'dit');

    // le retour vers les jeux : on part pendant que la voix parle
    var parti = await attendreVoix(p);
    if (parti) {
      await p.evaluate(function () {   // comme un vrai départ : la page se cache, puis s'en va
        Object.defineProperty(document, 'hidden', { value: true, configurable: true }); Object.defineProperty(document, 'visibilityState', { value: 'hidden', configurable: true });
        document.dispatchEvent(new Event('visibilitychange', { bubbles: true })); dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true })); }); await pause(150);
      if (await p.evaluate(function () { return speechSynthesis.speaking; })) note('départ', graves, 'la voix continue après le départ');
    } else note('départ', doutes, 'épreuve du départ non faite : rien ne parle');
    async function rouvrir() { await p.close(); p = await ouvrir(); if (!sansAge) await choisir(p); await pause(en3d ? 1500 : 700); for (var k = 0; k < 2 && !await attendreVoix(p); k++) { var c = await p.evaluate(function () { return __tous.suivant(); }); if (c) await toucher(p, c); await pause(900); } }
    await rouvrir();
    // le retour dans le jeu : la phrase en cours ne doit pas suivre l'enfant sur l'autre écran
    if (await attendreVoix(p)) {
      var m = await p.evaluate(function () { var b = [].filter.call(document.querySelectorAll('button, [role="button"]'), function (e) { return __tous.vu(e) && !e.disabled && /maison|retour|accueil|quitter/i.test([e.id, e.getAttribute('aria-label'), e.textContent].join(' ')) && __tous.atteint(e); })[0]; if (!b) return null; var q = __tous.atteint(b); return { x: q[0], y: q[1], nom: __tous.nom(b), ecran: __ecoute.ecran(), n: __voix.dit.length }; });
      if (m) { await toucher(p, m); await pause(500); if (await p.evaluate(function (m) { var d = __voix.dit[m.n - 1]; return __ecoute.ecran() !== m.ecran && d && !d.fini && d.coupe === undefined && speechSynthesis.speaking && __voix.dit.length === m.n; }, m)) note('retour', graves, 'la phrase continue après ' + m.nom); }
    }
    // le son coupé pendant une phrase, puis quelques touchers en silence
    await rouvrir();
    var s = await p.evaluate(function () { return __ecoute.son(); });
    if (!s) note('son', doutes, 'coupe-son non trouvé');
    else {
      var parlait = await attendreVoix(p); s = await p.evaluate(function () { return __ecoute.son(); });
      if (s) {
        await toucher(p, s); await pause(250); var n1 = await p.evaluate(function () { return [speechSynthesis.speaking, __voix.dit.length]; });
        if (n1[0]) note('son', graves, 'la voix continue après la coupure du son (' + s.nom + ')'); else if (!parlait) note('son', doutes, 'épreuve du coupe-son non faite : rien ne parle');
        if (!n1[0]) { for (var k = 0; k < 4; k++) { c = await p.evaluate(function () { return __tous.suivant(); }); if (c && !/\bson\b|voix|muet/i.test(c.nom)) await toucher(p, c); await pause(700); } var apres = await p.evaluate(function (n) { return __voix.dit.slice(n).map(function (x) { return x.texte; }); }, n1[1]); if (apres.length) note('son', doutes, 'dit alors que le son est coupé : « ' + apres[0].slice(0, 60) + ' »'); }
      }
    }
  } finally { await ctx.close().catch(function () {}); }
  return { jeu: jeu, graves: graves, doutes: doutes, journal: journal };
}

if (require.main !== module) { module.exports = { presser: presser, fausseVoix: fausseVoix, regards: regards, partage: partage }; return; }   // robot.js s'en sert
(async function () {
  var liste = args.filter(function (x) { return x[0] !== '-'; }).map(function (x) { return x.replace(/\/$/, ''); }); if (!liste.length) liste = C.dossiers();
  var part = option('part').split('/').map(Number); if (part[1]) liste = liste.filter(function (_, i) { return i % part[1] === part[0] - 1; });
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port, pw = require('playwright'), file = liste.slice(), res = [];
  async function ouvrier() {
    var nav = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
    while (file.length) {
      var j = file.shift(), d = Date.now(), r;
      try { r = await controler(nav, base, j); } catch (e) { r = { jeu: j, graves: {}, doutes: {}, journal: [] }; r.graves['essai impossible : ' + String(e.message).split('\n')[0]] = ['partout']; }
      res.push(r); var g = Object.keys(r.graves), q = Object.keys(r.doutes);
      console.log((g.length ? '✗ ' : q.length ? '· ' : '✓ ') + j + ' (' + Math.round((Date.now() - d) / 1000) + ' s)' + (r.journal.length ? '\n' + r.journal.join('\n') : '') +
        g.map(function (t) { return '\n    ✗ ' + t + '  [' + r.graves[t].join(', ') + ']'; }).join('') + q.map(function (t) { return '\n    · ' + t + '  [' + r.doutes[t].join(', ') + ']'; }).join(''));
      if (JSON_SORTIE) fs.writeFileSync(JSON_SORTIE, JSON.stringify(res, null, 1));
    }
    await nav.close();
  }
  await Promise.all(Array.from({ length: Math.min(A_LA_FOIS, file.length) }, ouvrier)); s.close();
  var n = res.filter(function (r) { return Object.keys(r.graves).length; }).length;
  console.log('\n' + res.length + ' jeux écoutés, ' + n + ' avec un défaut sûr.'); process.exit(n ? 1 : 0);
})();
