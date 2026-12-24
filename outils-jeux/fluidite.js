// Vitesse et fluidité de tous les jeux sur une vieille tablette et un réseau lent, dans Chromium piloté par Playwright.
//   node outils-jeux/fluidite.js                          les 85 jeux : les temps l'un après l'autre, puis les comptes
//   node outils-jeux/fluidite.js jeu-calcul jeu-train     seulement ceux-là
//   options : --json=FICHIER (écrit au fur et à mesure ; un jeu déjà dedans est refait)   --age=4|7   --part=1/3
//             --partie=temps|comptes (une seule des deux moitiés)
//             --avant=FICHIER (compare à un ancien --json)   --classement=FICHIER (relit un --json, ne mesure rien)
// Les temps : un seul jeu à la fois, car la charge fausse les mesures. N'en lancez pas deux en parallèle.
// Les comptes (mémoire, écouteurs, onglet caché, toiles identiques) ne dépendent pas de la vitesse : réseau et processeur
// libres, trois jeux à la fois, une fois les temps finis.
//
// Réseau de 1,6 Mbit/s et 150 ms, processeur ralenti 4 fois, tablette de 1024×768 en densité 2, cache vide, sans service worker
// (ses téléchargements échapperaient au réseau ralenti).
// Les textes partent compressés (gzip), comme chez l'hébergeur. Les polices de Google sont imitées par un second serveur
// (fausse adresse, 450 ms de plus à la première demande pour la connexion) : l'essai ne dépend pas d'Internet.
// La machine n'a pas de carte graphique : en 3D les dessins sont comptés mais pas exécutés ; on juge donc le script, le
// poids, le nombre de dessins et de triangles, jamais les images par seconde.
//
// Mesures : poids reçu avant le premier écran utilisable puis en tout ; premier signe à l'écran ; premier écran utilisable
// (bouton d'âge touchable ET scripts prêts) ; réaction au toucher (jusqu'à la fin du traitement, et jusqu'à l'image) ;
// longues tâches ; travail du fil principal au repos et en jeu (ms par seconde ; 1000 = saturé) ; toiles redessinées à
// l'identique ; mémoire, éléments et écouteurs après dix allers-retours ; ce qui tourne encore quand l'onglet est caché.
'use strict';
var http = require('http'), https = require('https'), fs = require('fs'), os = require('os'), path = require('path'), zlib = require('zlib');
var RACINE = path.join(__dirname, '..'), args = process.argv.slice(2);
function option(n) { var a = args.filter(function (x) { return x.indexOf('--' + n + '=') === 0; })[0]; return a ? a.slice(n.length + 3) : ''; }
var DEBIT = 1.6e6 / 8, LATENCE = 150, FREIN = 4, CONNEXION = 450, ALLERS = 10, A_LA_FOIS = 3;
var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'application/javascript; charset=utf-8', '.mjs': 'application/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.json': 'application/json', '.jpg': 'image/jpeg', '.png': 'image/png', '.webp': 'image/webp', '.svg': 'image/svg+xml', '.woff2': 'font/woff2', '.wasm': 'application/wasm', '.glb': 'model/gltf-binary', '.mp3': 'audio/mpeg', '.ogg': 'audio/ogg', '.m4a': 'audio/mp4' };
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
function dossiers() {
  var window = {}; new Function('window', fs.readFileSync(path.join(RACINE, 'ile-des-jeux/jeux.js'), 'utf8'))(window);
  return window.ILE_DES_JEUX.jeux.map(function (j) { return j.dossier; }).filter(function (d, i, l) { return l.indexOf(d) === i; });
}

/* ---------- les serveurs ---------- */
function serveurJeux() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]), f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      if (/\/$/.test(p)) f = path.join(f, 'index.html');
      fs.readFile(f, function (e, d) {
        if (e) { r.writeHead(404); r.end('absent'); return; }
        var t = TYPES[path.extname(f)] || 'application/octet-stream', h = { 'Content-Type': t, 'Cache-Control': 'max-age=600' };
        if (/^text|javascript|json|svg/.test(t)) { d = zlib.gzipSync(d); h['Content-Encoding'] = 'gzip'; }
        h['Content-Length'] = d.length; r.writeHead(200, h); r.end(d);
      });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}
function serveurPolices() {
  var t = fs.mkdtempSync(path.join(os.tmpdir(), 'fluidite-'));
  require('child_process').execFileSync('openssl', ['req', '-x509', '-newkey', 'rsa:2048', '-nodes', '-days', '2', '-subj', '/CN=polices', '-keyout', t + '/k', '-out', t + '/c'], { stdio: 'ignore' });
  var o = { key: fs.readFileSync(t + '/k'), cert: fs.readFileSync(t + '/c') }; fs.rmSync(t, { recursive: true });
  var police = fs.readFileSync(path.join(RACINE, 'jeu-3d-ocean/moteur/baloo2-latin.woff2'));
  return new Promise(function (res) {
    var s = https.createServer(o, function (q, r) {
      var css = /^\/css/.test(q.url);
      setTimeout(function () {
        r.writeHead(200, { 'Content-Type': css ? 'text/css' : 'font/woff2', 'Access-Control-Allow-Origin': '*' });
        r.end(css ? '@font-face{font-family:"Baloo 2";font-weight:400 800;font-display:swap;src:url(https://fonts.gstatic.com/b.woff2) format("woff2")}' : police);
      }, css ? CONNEXION : 0);
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

/* ---------- ce qui s'exécute dans la page ---------- */
function outilsPage(en3d) {
  var T = window.__flu = { minuteries: 0, images: 0, tempsImages: 0, pireImage: 0, dessins2d: 0, dessins3d: 0, triangles: 0, sons: 0, paroles: 0, tampons: 0, textures: 0, contextes: [], longues: [], gestes: [], cache: false, enAttente: [] };
  var raf = window.requestAnimationFrame.bind(window), caf = window.cancelAnimationFrame.bind(window), n = 0, vifs = {};
  function pas(id, f) {
    vifs[id] = raf(function (t) {
      if (T.cache) { T.enAttente.push([id, f]); return; }        // un onglet caché ne reçoit plus d'image
      delete vifs[id]; T.images++; var a = performance.now();
      try { f(t); } finally { var d = performance.now() - a; T.tempsImages += d; if (d > T.pireImage) T.pireImage = d; }
    });
  }
  window.requestAnimationFrame = function (f) { var id = ++n; pas(id, f); return id; };
  window.cancelAnimationFrame = function (id) { if (vifs[id] !== undefined) caf(vifs[id]); delete vifs[id]; T.enAttente = T.enAttente.filter(function (x) { return x[0] !== id; }); };
  ['setTimeout', 'setInterval'].forEach(function (k) {
    var o = window[k]; window[k] = function (f) {
      if (typeof f !== 'function') return o.apply(window, arguments);
      var a = [].slice.call(arguments); a[0] = function () { T.minuteries++; return f.apply(this, arguments); }; return o.apply(window, a);
    };
  });
  Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return T.cache; } });
  Object.defineProperty(document, 'visibilityState', { configurable: true, get: function () { return T.cache ? 'hidden' : 'visible'; } });
  T.cacher = function (oui) {
    T.cache = oui; document.dispatchEvent(new Event('visibilitychange', { bubbles: true }));
    if (!oui) { var l = T.enAttente; T.enAttente = []; l.forEach(function (x) { pas(x[0], x[1]); }); }
  };
  function compter(proto, noms, f) { if (proto) noms.forEach(function (k) { var o = proto[k]; if (typeof o === 'function') proto[k] = function () { return f.call(this, o, arguments, k); }; }); }
  compter(window.CanvasRenderingContext2D && CanvasRenderingContext2D.prototype, ['fill', 'stroke', 'fillRect', 'clearRect', 'strokeRect', 'drawImage', 'fillText', 'strokeText', 'putImageData'], function (o, a) { T.dessins2d++; return o.apply(this, a); });
  [window.WebGLRenderingContext, window.WebGL2RenderingContext].forEach(function (G) {
    if (!G) return; var p = G.prototype;
    compter(p, ['drawElements', 'drawArrays', 'drawElementsInstanced', 'drawArraysInstanced'], function (o, a, k) {
      var nb = (/Elements/.test(k) ? a[1] : a[2]) * (/Instanced/.test(k) ? a[a.length - 1] : 1); T.dessins3d++; if (a[0] === 4) T.triangles += nb / 3;   // compté, pas dessiné
    });
    compter(p, ['createBuffer'], function (o, a) { T.tampons++; return o.apply(this, a); }); compter(p, ['deleteBuffer'], function (o, a) { if (a[0]) T.tampons--; return o.apply(this, a); });
    compter(p, ['createTexture'], function (o, a) { T.textures++; return o.apply(this, a); }); compter(p, ['deleteTexture'], function (o, a) { if (a[0]) T.textures--; return o.apply(this, a); });
  });
  ['AudioContext', 'webkitAudioContext'].forEach(function (k) {
    var A = window[k]; if (!A) return;
    window[k] = function (o) { var c = new A(o); T.contextes.push(c); return c; }; window[k].prototype = A.prototype;
  });
  compter(window.AudioScheduledSourceNode && AudioScheduledSourceNode.prototype, ['start'], function (o, a) { T.sons++; return o.apply(this, a); });
  compter(window.AudioBufferSourceNode && AudioBufferSourceNode.prototype, ['start'], function (o, a) { T.sons++; return o.apply(this, a); });
  compter(window.HTMLMediaElement && HTMLMediaElement.prototype, ['play'], function (o, a) { T.sons++; return o.apply(this, a); });
  T.parle = false; compter(window.SpeechSynthesis && SpeechSynthesis.prototype, ['speak'], function (o, a) { T.paroles++; T.parle = true; return o.apply(this, a); });
  compter(window.SpeechSynthesis && SpeechSynthesis.prototype, ['cancel'], function (o, a) { T.parle = false; return o.apply(this, a); });
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { T.longues.push([Math.round(e.startTime), Math.round(e.duration)]); }); }).observe({ type: 'longtask', buffered: true }); } catch (e) {}
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { if (e.interactionId) T.gestes.push([e.name, Math.round(e.processingEnd - e.startTime), e.duration]); }); }).observe({ type: 'event', durationThreshold: 16, buffered: true }); } catch (e) {}

  /* trouver et toucher (d'après outils-jeux/tous.js) */
  T.vu = function (e) {
    if (!e.getClientRects().length || e.closest('[hidden]')) return false;
    if (e.checkVisibility && !e.checkVisibility({ opacityProperty: true, visibilityProperty: true })) return false;
    var r = e.getBoundingClientRect(); return r.width > 1 && r.height > 1;
  };
  T.nom = function (e) { var t = (e.getAttribute('aria-label') || e.textContent || '').trim().replace(/\s+/g, ' ').slice(0, 30); return (e.id ? '#' + e.id : e.tagName.toLowerCase()) + ' « ' + t + ' »'; };
  T.atteint = function (e) {
    var r = e.getBoundingClientRect(), f = [.5, .25, .75];
    for (var i = 0; i < 3; i++) for (var j = 0; j < 3; j++) { var x = r.left + r.width * f[i], y = r.top + r.height * f[j], c = x > 0 && y > 0 && x < innerWidth && y < innerHeight && document.elementFromPoint(x, y); if (c && (c === e || e.contains(c))) return [x, y]; }
    return null;
  };
  T.age = function (a) {
    var l = [].filter.call(document.querySelectorAll('button, a[href], [role="button"], label, input'), T.vu);
    return l.filter(function (e) { return e.dataset.age === String(a); })[0] ||
      l.filter(function (e) { return new RegExp('(^|\\D)' + a + '\\s*ans').test((e.innerText || e.textContent) + ' ' + (e.getAttribute('aria-label') || '')); })[0] || null;
  };
  var BTN = 'button, [role="button"], [data-mission], [data-id]';
  T.maison = function (tout) {        // ce qui ramène à la carte ou à l'accueil, sans quitter le jeu
    var l = [].filter.call(document.querySelectorAll('button, [role="button"]'), function (e) {
      return T.vu(e) && !e.disabled && !(tout ? /jeux\b/i : /âge|\bage\b|jeux\b/i).test((e.getAttribute('aria-label') || '') + e.textContent) && (/maison|retour|accueil|quitter|menu|versplan|verscarte|home/i.test(e.id) || /^(retour|revenir|retourner|accueil|menu|quitter|les missions|la carte|toutes les missions)/i.test((e.getAttribute('aria-label') || e.textContent).trim().replace(/^[←\s]+/, ''))) && T.atteint(e);
    });
    if (!l[0]) return null; var p = T.atteint(l[0]); return { x: p[0], y: p[1], nom: T.nom(l[0]) };
  };
  T.exclu = function (e) { return e.tagName === 'A' || /maison/.test(e.id) || /retour|accueil|quitter|fermer|effacer tout|recommencer tout|changer d|imprimer|plein écran|micro\b/i.test([e.id, e.getAttribute('aria-label'), e.textContent].join(' ')) || /son$/.test(e.id); };
  T.deja = {};
  T.suivant = function () {
    var m = null, note = -1e9;
    [].filter.call(document.querySelectorAll(BTN), function (e) { return T.vu(e) && !e.disabled && !T.exclu(e); }).forEach(function (e, i) {
      var p = T.atteint(e); if (!p) return; var k = T.nom(e) + '|' + Math.round(p[0] / 40) + ',' + Math.round(p[1] / 40);
      var v = -i * .01 - 10 * (T.deja[k] || 0) + (/^(c’est parti|c'est parti|jouer|commencer|en route|on y va|allons|partir|démarrer|continuer|suite|compris)/i.test(e.textContent.trim()) ? 5 : 0) + (e.closest('nav, header, #barre') ? -4 : 0) + (/écouter|réécouter|indice|aide|agrandir|réduire|\bson\b/i.test(e.getAttribute('aria-label') || e.textContent) ? -9 : 0) +
        (/\b(ici|prochain|prochaine|suivant|suivante|courant|actuel)\b/.test(e.getAttribute('class') || '') ? 3 : 0) +
        (e.getAttribute('aria-disabled') === 'true' || /\b(ferme|fermee?|verrou\w*|bloque\w*|cadenas)\b/.test(e.getAttribute('class') || '') || /pas encore|ferm[ée]|verrouill/i.test(e.getAttribute('aria-label') || '') ? -20 : 0);
      if (v > note) { note = v; m = { k: k, x: p[0], y: p[1], nom: T.nom(e), cle: T.cle(e) }; }
    });
    if (m) T.deja[m.k] = (T.deja[m.k] || 0) + 1; return m;
  };
  T.cle = function (e) { return (e.id || String(e.className && e.className.baseVal === undefined ? e.className : '').split(/\s+/)[0]) + '/' + [].filter.call(e.parentElement.parentElement.children, function (x) { return x.contains(e); }).map(function (x) { return [].indexOf.call(x.parentElement.children, x); }) + '/' + [].indexOf.call(e.parentElement.children, e); };
  T.parNom = function (nom, cle) {      // le même bouton qu'à l'aller : par son nom, sinon par sa place (le nom change avec les étoiles)
    var t = [].filter.call(document.querySelectorAll(BTN), T.vu), l = t.filter(function (e) { return T.nom(e) === nom; }); if (!l[0]) l = t.filter(function (e) { return T.cle(e) === cle; }); var p = l[0] && (l[0].scrollIntoView({ block: 'nearest' }), T.atteint(l[0])); return p ? { x: p[0], y: p[1], nom: nom } : null;
  };
  T.toiles = function () { return [].filter.call(document.querySelectorAll('canvas'), T.vu).map(function (c) { try { return c.getContext('2d') ? c.toDataURL() : ''; } catch (e) { return ''; } }); };
}

/* ---------- un jeu, un âge ---------- */
async function mesurer(nav, base, jeu, age, en3d, temps) {
  var m = { jeu: jeu, age: age }, ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, deviceScaleFactor: 2, hasTouch: true, isMobile: true, ignoreHTTPSErrors: true, serviceWorkers: 'block' });
  try {
    var p = await ctx.newPage(); p.setDefaultTimeout(60000);
    var c = await ctx.newCDPSession(p), poids = 0, noms = {}, fichiers = [], utile = false;
    m.erreurs = []; p.on('pageerror', function (e) { m.erreurs.push(String(e.message).split('\n')[0]); }); p.on('dialog', function (d) { d.accept().catch(function () {}); });
    await c.send('Network.enable'); await c.send('Performance.enable');
    if (temps) await c.send('Network.emulateNetworkConditions', { offline: false, latency: LATENCE, downloadThroughput: DEBIT, uploadThroughput: DEBIT / 2 });
    if (temps) await c.send('Emulation.setCPUThrottlingRate', { rate: FREIN });
    c.on('Network.requestWillBeSent', function (e) { noms[e.requestId] = e.request.url; });
    c.on('Network.loadingFinished', function (e) { poids += e.encodedDataLength; fichiers.push({ f: String(noms[e.requestId]).replace(base, '').replace('/' + jeu + '/', ''), ko: Math.round(e.encodedDataLength / 1024), avant: !utile }); });
    await p.addInitScript(outilsPage, en3d);
    await p.goto(base + '/' + jeu + '/', { waitUntil: 'domcontentloaded', timeout: 120000 });
    m.utilisable = await p.waitForFunction(function () { var e = __flu.age(4) || __flu.age(7); return e && __flu.atteint(e) ? performance.now() : 0; }, null, { polling: 100, timeout: 90000 }).then(function (h) { return h.jsonValue(); }, function () { return 0; });
    utile = true; m.poidsAvant = poids;
    await p.waitForLoadState('load', { timeout: 90000 }).catch(function () {}); await pause(1500);
    Object.assign(m, await p.evaluate(function () {
      var n = performance.getEntriesByType('navigation')[0], f = performance.getEntriesByName('first-contentful-paint')[0];
      return { premierSigne: f ? Math.round(f.startTime) : 0, prets: Math.round(n.domContentLoadedEventEnd), longuesDepart: __flu.longues.slice() };
    }));
    m.utilisable = Math.round(Math.max(m.utilisable, m.prets));

    async function metrics() { var o = {}; (await c.send('Performance.getMetrics')).metrics.forEach(function (x) { o[x.name] = x.value; }); return o; }
    async function travail(ms, f) {
      var a = await metrics(), t = await p.evaluate(function () { var T = __flu; T.pireImage = 0; T.debutLongues = T.longues.length; return [T.images, T.tempsImages, T.dessins2d, T.dessins3d, T.triangles, T.minuteries]; }), d = Date.now();
      await (f ? f() : pause(ms));
      var b = await metrics(), u = await p.evaluate(function () { var T = __flu; return [T.images, T.tempsImages, T.dessins2d, T.dessins3d, T.triangles, T.minuteries, T.pireImage, T.longues.slice(T.debutLongues)]; }), s = (Date.now() - d) / 1000, im = u[0] - t[0];
      return { filMsParS: Math.round((b.TaskDuration - a.TaskDuration) * 1000 / s), scriptMsParS: Math.round((b.ScriptDuration - a.ScriptDuration) * 1000 / s), miseEnPageMsParS: Math.round((b.LayoutDuration - a.LayoutDuration + b.RecalcStyleDuration - a.RecalcStyleDuration) * 1000 / s),
        stylesParS: Math.round((b.RecalcStyleCount - a.RecalcStyleCount) / s), imagesParS: Math.round(im / s), msParImage: im ? +((u[1] - t[1]) / im).toFixed(1) : 0, pireImage: Math.round(u[6]), dessins2dParImage: im ? Math.round((u[2] - t[2]) / im) : 0, dessins2dParS: Math.round((u[2] - t[2]) / s),
        dessins3dParImage: im ? Math.round((u[3] - t[3]) / im) : 0, trianglesParImage: im ? Math.round((u[4] - t[4]) / im) : 0, minuteriesParS: +((u[5] - t[5]) / s).toFixed(1), longues: u[7] };
    }
    async function identiques() {     // des dessins, mais toujours la même toile ?
      var a = await p.evaluate(function () { return [__flu.toiles(), __flu.dessins2d]; }); if (!a[0].filter(Boolean).length) return false;
      for (var i = 0; i < 3; i++) { await pause(700); var b = await p.evaluate(function () { return __flu.toiles(); }); if (b.join() !== a[0].join()) return false; }
      return (await p.evaluate(function () { return __flu.dessins2d; })) - a[1] > 20;
    }
    async function toucher(q, ms) { await p.touchscreen.tap(q.x, q.y); await pause(ms || 500); }
    var tout = false; async function maison() { return p.evaluate(function (t) { return __flu.maison(t); }, tout); }

    if (temps) m.accueil = await travail(2000); else { m.dessinsAccueil = await travail(1000); m.accueilIdentique = await identiques(); }
    async function choisir() { return p.evaluate(function (a) { var e = __flu.age(a); if (!e) return null; e.scrollIntoView({ block: 'nearest' }); var q = __flu.atteint(e); return q && { x: q[0], y: q[1], nom: __flu.nom(e) }; }, age); }
    var b = await choisir(); if (!b) { m.sansAge = true; b = await p.evaluate(function () { return __flu.suivant(); }); }
    await p.evaluate(function () { __flu.gestes = []; __flu.debut = __flu.longues.length; });
    if (b) await toucher(b, temps ? 1500 : 900);
    var entree = b || {}, h = null, chemin = b ? [b] : [];
    m.jeuEn = await travail(0, async function () {
      for (var i = 0; i < (temps || h ? 7 : 12); i++) { var q = await p.evaluate(function () { return __flu.suivant(); }); if (!q) { await pause(400); continue; } if (!h) { entree = q; chemin.push(q); } await toucher(q, 600); if (!h) h = await maison(); }
      if (!h && !temps && (h = await p.evaluate(function () { return __flu.maison(true); }))) entree = b, tout = true;      // le seul retour mène au choix de l'âge
    });
    if (temps) var g = await p.evaluate(function () { return { gestes: __flu.gestes, longues: __flu.longues.slice(__flu.debut) }; });
    if (temps) m.reaction = Math.max.apply(null, [0].concat(g.gestes.map(function (x) { return x[1]; }))); if (temps) m.reactionImage = Math.max.apply(null, [0].concat(g.gestes.map(function (x) { return x[2]; })));
    if (temps) m.longueMaxJeu = Math.max.apply(null, [0].concat(g.longues.map(function (x) { return x[1]; }))); m.url = p.url().replace(base, '');
    if (temps) { await pause(1200); m.repos = await travail(2000); m.poidsTotal = poids; m.fichiers = fichiers; return m; }
    m.dessinsRepos = await travail(1000); m.reposIdentique = await identiques();

    // l'onglet caché : une seconde et demie pour se taire, puis quatre secondes d'écoute
    m.cache = await p.evaluate(async function () {
      var T = __flu, w = function (ms) { return new Promise(function (r) { var c = new MessageChannel(), t = performance.now(); c.port1.onmessage = function () { if (performance.now() - t > ms) { c.port1.close(); r(); } else c.port2.postMessage(0); }; c.port2.postMessage(0); }); };
      var avant = T.images; T.cacher(true); await w(1500); var a = [T.minuteries, T.sons, T.paroles]; await w(4000);
      var r = { minuteries: T.minuteries - a[0], sons: T.sons - a[1], paroles: T.paroles - a[2], voixNonCoupee: T.parle, sonOuvert: T.contextes.some(function (c) { return c.state === 'running'; }), imagesDemandees: T.enAttente.length }; T.cacher(false); return r;
    });
    await pause(600);

    // dix allers-retours dans le même écran
    async function bilan() { for (var i = 0; i < 2; i++) await c.send('HeapProfiler.collectGarbage'); var x = await metrics(), t = await p.evaluate(function () { return [__flu.tampons, __flu.textures, document.getElementsByTagName('*').length]; }); return { ko: Math.round(x.JSHeapUsedSize / 1024), noeuds: x.Nodes, ecouteurs: x.JSEventListeners, tampons: t[0], textures: t[1], elements: t[2] }; }
    async function attendre(f, arg) { for (var i = 0; i < 14; i++) { var q = await p.evaluate(f, arg); if (q) return q; await pause(80); } return null; }
    async function tour() {
      var q = await maison(); if (!q) return false; await toucher(q, 250); var cherche = function (n) { return __flu.parNom(n[0], n[1]); }, cle = [entree.nom, entree.cle];
      for (var i = 0; i < 3; i++) {
        var e = await attendre(cherche, cle);
        if (e) { await toucher(e, 250); if (await attendre(function () { return __flu.maison(); }) || (tout && await maison())) return true; continue; }
        var r = await maison() || await choisir(); if (!r) return false; await toucher(r, 300);      // « Quitter ? », un écran de plus, ou de retour au choix de l'âge
      }
      return false;
    }
    var ok = true, faits = 0; for (var i = 0; i < 2 && ok; i++) ok = await tour();
    if (ok) {
      var b0 = await bilan(); for (i = 0; i < ALLERS && ok; i++) { ok = await tour(); if (ok) faits++; }
      var b1 = await bilan(); m.memoire = { allers: faits, avant: b0, apres: b1, entree: entree.nom }; 
    } else { m.memoire = null; m.bloque = chemin.map(function (x) { return x.nom; }).join(' > ') + ' | ' + await p.evaluate(function () { return (document.body.dataset.ecran || '') + ' ' + [].filter.call(document.querySelectorAll('button'), __flu.vu).map(__flu.nom).slice(0, 6).join(' ; '); }); }
  } catch (e) { m.echec = String(e.message).split('\n')[0]; } finally { await ctx.close().catch(function () {}); }
  return m;
}

/* ---------- lecture ---------- */
function defauts(m) {
  var d = [], x = m.memoire;
  if (m.echec) d.push('mesure interrompue : ' + m.echec);
  if (m.erreurs && m.erreurs.length) d.push('erreur : ' + m.erreurs[0]);
  if (m.accueilIdentique) d.push('accueil : toile redessinée à l’identique (' + m.dessinsAccueil.dessins2dParS + ' dessins/s)');
  if (m.reposIdentique) d.push('repos : toile redessinée à l’identique (' + m.dessinsRepos.dessins2dParS + ' dessins/s)');
  if (m.reaction > 200) d.push('réaction ' + m.reaction + ' ms');
  if (m.cache && m.cache.minuteries > 5) d.push('caché : ' + m.cache.minuteries + ' minuteries en 4 s');
  if (m.cache && m.cache.sons) d.push('caché : ' + m.cache.sons + ' sons lancés'); if (m.cache && m.cache.paroles) d.push('caché : la voix parle'); else if (m.cache && m.cache.voixNonCoupee) d.push('caché : la voix n’est pas coupée');
  if (m.cache && m.cache.sonOuvert) d.push('caché : le son reste ouvert');
  if (x && x.allers > 4) {
    if (x.apres.ecouteurs - x.avant.ecouteurs > x.allers) d.push('écouteurs +' + (x.apres.ecouteurs - x.avant.ecouteurs) + ' en ' + x.allers + ' allers-retours');
    if (x.apres.noeuds - x.avant.noeuds > 60 * x.allers) d.push('nœuds +' + (x.apres.noeuds - x.avant.noeuds)); if (x.apres.ko - x.avant.ko > 1500) d.push('mémoire +' + (x.apres.ko - x.avant.ko) + ' ko');
    if (x.apres.tampons - x.avant.tampons > 2 * x.allers) d.push('tampons 3D +' + (x.apres.tampons - x.avant.tampons)); if (x.apres.textures - x.avant.textures > x.allers) d.push('textures +' + (x.apres.textures - x.avant.textures));
  }
  return d;
}
function somme(l) { return (l || []).reduce(function (s, x) { return s + x[1]; }, 0); }
function note(m) {     // une note de gêne : secondes d'attente, réaction, travail au repos et en jeu, défauts
  return m.echec ? 99 : (m.utilisable || 0) / 1000 + (m.premierSigne || 0) / 1000 + (m.reaction || 0) / 100 + ((m.accueil || {}).filMsParS || 0) / 200 + ((m.repos || {}).filMsParS || 0) / 100 + (m.longueMaxJeu || 0) / 200 + defauts(m).length;
}
function ligne(m) {
  function k(o) { return Math.round((o || 0) / 1024); }
  var a = m.accueil, r = m.repos, j = m.jeuEn || {}, x = m.memoire;
  return (m.jeu + ' ' + m.age).padEnd(24) + (r ? ' note ' + note(m).toFixed(1).padStart(5) + ' | ' + k(m.poidsAvant) + '→' + k(m.poidsTotal) + ' ko | signe ' + m.premierSigne + ' utilisable ' + m.utilisable + ' ms | longues ' + somme(m.longuesDepart) + ' ms | réaction ' + m.reaction + '/' + m.reactionImage +
    ' | fil accueil ' + a.filMsParS + ' repos ' + r.filMsParS + ' jeu ' + j.filMsParS + ' ms/s | image ' + a.msParImage + '/' + r.msParImage + ' ms' + (r.dessins3dParImage ? ' | 3D ' + r.dessins3dParImage + ' dessins ' + Math.round(r.trianglesParImage / 1000) + ' k tri' : '') : '') +
    (m.cache ? ' | mém ' + (x ? (x.apres.ko - x.avant.ko) + ' ko, éc ' + (x.apres.ecouteurs - x.avant.ecouteurs) + ', nœuds ' + (x.apres.noeuds - x.avant.noeuds) + ' (' + x.allers + ')' : '? ' + (m.bloque || '')) : '') + defauts(m).map(function (t) { return '\n      ! ' + t; }).join('');
}

process.on('SIGTERM', function () { process.exit(143); });      // arrêté : ne pas continuer à côté d'une autre mesure
(async function () {
  if (option('classement')) { JSON.parse(fs.readFileSync(option('classement'))).sort(function (a, b) { return note(b) - note(a); }).forEach(function (m) { console.log(ligne(m)); }); return; }
  var liste = args.filter(function (x) { return x[0] !== '-'; }).map(function (x) { return x.replace(/\/$/, ''); }), sortie = option('json'), res = [], ancien = {}, faits = {};
  if (!liste.length) liste = dossiers();
  var part = option('part').split('/').map(Number); if (part[1]) liste = liste.filter(function (_, i) { return i % part[1] === part[0] - 1; });
  if (sortie && fs.existsSync(sortie)) res = JSON.parse(fs.readFileSync(sortie)).filter(function (m) { return liste.indexOf(m.jeu) < 0 || (faits[m.jeu + m.age] = m, false); });
  if (option('avant')) JSON.parse(fs.readFileSync(option('avant'))).forEach(function (m) { ancien[m.jeu + m.age] = m; });
  var s = await serveurJeux(), sp = await serveurPolices(), base = 'http://127.0.0.1:' + s.address().port, f = '127.0.0.1:' + sp.address().port;
  var pw = require('playwright'), mauvais = 0;
  var ages = option('age') ? [+option('age')] : [4, 7], par = option('partie'), taches = [];
  liste.forEach(function (j) {
    var en3d = /WebGLRenderer|three(\.|-)/.test(fs.readdirSync(path.join(RACINE, j)).filter(function (x) { return /\.(js|html)$/.test(x); }).map(function (x) { return fs.readFileSync(path.join(RACINE, j, x), 'utf8'); }).join(''));
    ages.forEach(function (a) { taches.push({ jeu: j, age: a, en3d: en3d }); });
  });
  async function lancer(t, temps) {
    var debut = Date.now();
    var nav = await pw.chromium.launch({ args: ['--no-proxy-server', '--host-resolver-rules=MAP fonts.googleapis.com ' + f + ',MAP fonts.gstatic.com ' + f, '--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }), m;
    try { m = await mesurer(nav, base, t.jeu, t.age, t.en3d, temps); } catch (e) { m = { jeu: t.jeu, age: t.age, echec: String(e.message).split('\n')[0] }; } finally { await nav.close().catch(function () {}); }
    var k = t.jeu + t.age, o = faits[k] || {}; faits[k] = temps ? Object.assign(o, m) : Object.assign({}, m, o, { erreurs: (o.erreurs || []).concat(m.erreurs || []) }, m.echec ? { echec: m.echec } : {});
    if (sortie) fs.writeFileSync(sortie, JSON.stringify(res.concat(Object.keys(faits).map(function (x) { return faits[x]; })), null, 1));
    if (temps && par !== 'temps') process.stderr.write('.'); if (temps ? par === 'temps' : true) { if (ancien[k]) console.log('avant ' + ligne(ancien[k])); console.log(ligne(faits[k]) + '  [' + Math.round((Date.now() - debut) / 1000) + ' s]'); if (defauts(faits[k]).length) mauvais++; }
  }
  if (par !== 'comptes') for (var i = 0; i < taches.length; i++) await lancer(taches[i], true);
  if (par !== 'temps') { var file = taches.slice(); await Promise.all(Array.from({ length: A_LA_FOIS }, async function () { while (file.length) await lancer(file.shift(), false); })); }
  s.close(); sp.close(); console.log('\n' + liste.length + ' jeux mesurés, ' + mauvais + ' mesures avec un défaut signalé.'); process.exit(0);
})();
