// Contrôle commun de tous les jeux (la liste vient de ile-des-jeux/jeux.js), dans Chromium piloté par Playwright.
//   node outils-jeux/tous.js                         tous les jeux
//   node outils-jeux/tous.js jeu-calcul jeu-train    seulement ceux-là
//   options : --captures=DOSSIER (une image par écran)   --json=FICHIER   --part=1/3 (un tiers de la liste)   --taille=390x844
// Au plus trois jeux à la fois. Code de sortie 1 s'il reste un signalement grave (✗).
//
// Pour chaque jeu, à chaque taille : la page se charge sans erreur ni fichier manquant ; le retour vers ../jeux/ se voit ;
// on choisit chaque âge, on entre dans la première activité et on touche quelques éléments ; rien ne déborde en largeur ;
// les cibles font au moins 44 px ; aucun texte n'est coupé ; un jeu sonore a son coupe-son. Puis deux épreuves :
// localStorage abîmé, et localStorage refusé avec le mouvement réduit.
// Avant les jeux : les modèles 3D compressés sont-ils à jour (partager-glb.js --verifier) ? Sinon ✗ : l'enfant verrait l'ancien modèle.
// ✗ = grave (erreur, blocage, débordement) ; · = à regarder sur la capture : un signalement automatique n'est pas une preuve.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var RACINE = path.join(__dirname, '..');
var args = process.argv.slice(2);
function option(n) { var a = args.filter(function (x) { return x.indexOf('--' + n + '=') === 0; })[0]; return a ? a.slice(n.length + 3) : ''; }
var CAPTURES = option('captures'), JSON_SORTIE = option('json');
var TAILLES = option('taille') ? [option('taille').split('x').map(Number)] : [[390, 844], [1024, 768]];
var A_LA_FOIS = 3, MAX_TOUCHES = 6;
var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'application/javascript; charset=utf-8', '.mjs': 'application/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.json': 'application/json', '.webmanifest': 'application/manifest+json', '.jpg': 'image/jpeg', '.png': 'image/png', '.webp': 'image/webp', '.svg': 'image/svg+xml', '.woff2': 'font/woff2', '.wasm': 'application/wasm', '.glb': 'model/gltf-binary', '.mp3': 'audio/mpeg', '.ogg': 'audio/ogg', '.m4a': 'audio/mp4' };
// La police du site est servie depuis le dépôt (jeu-3d-ocean/moteur) : l’essai ne dépend pas du réseau et mesure les vraies largeurs.

function dossiers() {
  var window = {}; new Function('window', fs.readFileSync(path.join(RACINE, 'ile-des-jeux/jeux.js'), 'utf8'))(window);
  return window.ILE_DES_JEUX.jeux.map(function (j) { return j.dossier; }).filter(function (d, i, l) { return l.indexOf(d) === i; });
}
function serveur() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]), f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      if (/\/$/.test(p)) f = path.join(f, 'index.html');
      fs.readFile(f, function (e, d) {
        if (e) { r.writeHead(404); r.end('absent'); return; }
        r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d);
      });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}
// un jeu est un dossier (« jeu-route »), ou un deuxième écran de ce jeu (« jeu-route/panneaux.html »)
function adresse(base, jeu) { return base + '/' + jeu + (/\.html$/.test(jeu) ? '' : '/'); }
function nomFichier(jeu) { return jeu.replace(/\.html$/, '').replace(/\//g, '-'); }
// certains jeux n'ont pas de bouton « 4 ans » : l'âge est celui du joueur choisi sur le site, et l'on entre par quelques gestes précis.
// Chaque geste est un bouton que l'enfant touche, dans l'ordre ; les contrôles l'attendent, le touchent, et regardent l'écran qui suit.
var ENTREES = {
  academia: ['#accueil #btnNouveau', '#heros button:nth-child(2)', '#btnCreer', '#starters .starter', '#starters .starter button']
};
// dans la page : le milieu du premier élément visible et actif qui répond à ce choix
function viser(q) { var e = [].filter.call(document.querySelectorAll(q), function (x) { return __tous.vu(x) && !x.disabled; })[0]; if (!e) return null; e.scrollIntoView({ block: 'nearest' }); var p = __tous.atteint(e); return p && { x: p[0], y: p[1], nom: __tous.nom(e) }; }
function source(jeu) {           // le code d'un jeu, pour savoir s'il est en 3D : tout le dossier, ou la page et ses propres scripts
  var lire = function (f) { return fs.readFileSync(f, 'utf8'); };
  if (/\.html$/.test(jeu)) {
    var page = path.join(RACINE, jeu), t = lire(page);
    return t + (t.match(/<script[^>]*\ssrc="[^"]+"/g) || []).map(function (x) { return path.join(path.dirname(page), x.match(/src="([^"?]+)/)[1]); }).filter(function (f) { return !/^joueurs/.test(path.relative(RACINE, f)) && fs.existsSync(f); }).map(lire).join('');
  }
  return ['', 'js'].map(function (d) {
    d = path.join(RACINE, jeu, d); if (!fs.existsSync(d)) return '';
    return fs.readdirSync(d).filter(function (f) { return /\.(js|html)$/.test(f) && f !== 'verifier.js'; }).map(function (f) { return lire(path.join(d, f)); }).join('');
  }).join('');
}
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

/* ---------- ce qui s'exécute dans la page ---------- */
function outilsPage() {
  var T = window.__tous = {};
  T.vu = function (e) {
    if (!e.getClientRects().length || e.closest('[hidden]')) return false;
    if (e.checkVisibility && !e.checkVisibility({ opacityProperty: true, visibilityProperty: true })) return false;
    var r = e.getBoundingClientRect(); return r.width > 1 && r.height > 1;
  };
  T.nom = function (e) {
    var c = e.className && e.className.baseVal === undefined ? String(e.className).trim().split(/\s+/)[0] : '';
    var t = (e.getAttribute('aria-label') || e.textContent || '').trim().replace(/\s+/g, ' ').slice(0, 30);
    return (e.id ? '#' + e.id : c ? '.' + c : e.tagName.toLowerCase()) + (t ? ' « ' + t + ' »' : '');
  };
  T.touche = function (e, x, y) { var c = document.elementFromPoint(x, y); return !!c && (e === c || e.contains(c) || (c.tagName === 'LABEL' && c.control === e)); };
  T.atteint = function (e) {      // au moins un point du bouton répond au doigt
    var r = e.getBoundingClientRect(), f = [.5, .25, .75];
    for (var i = 0; i < 3; i++) for (var j = 0; j < 3; j++) { var x = r.left + r.width * f[i], y = r.top + r.height * f[j]; if (x > 0 && y > 0 && x < innerWidth && y < innerHeight && T.touche(e, x, y)) return [x, y]; }
    return null;
  };
  var CIBLES = 'button, a[href], input, select, textarea, summary, [role="button"], [role="slider"]';
  T.examiner = function () {
    var W = document.documentElement.clientWidth, r = { graves: [], doutes: [] };
    var sc = document.scrollingElement; if (sc.scrollWidth > innerWidth + 1) r.graves.push('la page déborde en largeur (' + sc.scrollWidth + ' > ' + innerWidth + ')');
    function defile(e) { for (var p = e.parentElement; p && p !== document.documentElement; p = p.parentElement) if (p.scrollWidth > p.clientWidth + 2 && /auto|scroll/.test(getComputedStyle(p).overflowX)) return true; return false; }
    document.querySelectorAll(CIBLES).forEach(function (e) {
      if (!T.vu(e) || e.disabled) return;
      if (e.tagName === 'A' && getComputedStyle(e).display === 'inline' && e.closest('p, li')) return;   // un lien au fil d'une phrase
      var b = e.getBoundingClientRect(), x = b.left + b.width / 2, y = b.top + b.height / 2;
      if ((b.left < -2 || b.right > W + 2) && b.right > 0 && b.left < W && !defile(e)) r.doutes.push('sort de l’écran : ' + T.nom(e));
      if (e.matches('input') && e.labels && e.labels.length) return;
      if (b.width >= 43.5 && b.height >= 43.5) return;
      if (y < 0 || y > innerHeight || !T.atteint(e)) return;
      // une zone de toucher agrandie (::after) compte : on sonde à 21 px du centre
      if ((b.width >= 43.5 || (T.touche(e, x - 21, y) && T.touche(e, x + 21, y))) && (b.height >= 43.5 || (T.touche(e, x, y - 21) && T.touche(e, x, y + 21)))) return;
      r.doutes.push('cible de ' + Math.round(b.width) + '×' + Math.round(b.height) + ' : ' + T.nom(e));
    });
    document.querySelectorAll('body *').forEach(function (e) {
      if (e.closest('svg') || !e.firstChild || ![].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.data.trim(); }) || /SCRIPT|STYLE|OPTION/.test(e.tagName) || !T.vu(e)) return;
      var s = getComputedStyle(e), t = '« ' + e.textContent.trim().replace(/\s+/g, ' ').slice(0, 40) + ' »';
      if (s.clip !== 'auto' || s.clipPath !== 'none') return;
      var g = document.createRange(); g.selectNodeContents(e); var q = g.getBoundingClientRect(); if (!q.width) return;
      var marge = Math.max(6, parseFloat(s.fontSize) * .45);   // la boîte d'une ligne dépasse les lettres de Baloo 2, en haut comme en bas
      for (var p = e; p && p !== document.body; p = p.parentElement) {
        var c = getComputedStyle(p), b = p.getBoundingClientRect(), coupeX = /hidden|clip/.test(c.overflowX), coupeY = /hidden|clip/.test(c.overflowY);
        if (b.width < 3) return;
        if ((coupeX && (q.right > b.right + 3 || q.left < b.left - 3)) || (coupeY && (q.bottom > b.bottom + marge || q.top < b.top - marge))) { r.doutes.push('texte coupé : ' + t); return; }
        if (/auto|scroll/.test(c.overflowX + c.overflowY)) return;
      }
      if (q.right > W + 2 || q.left < -2) r.doutes.push('texte hors de l’écran : ' + t);
    });
    return r;
  };
  T.retour = function () {       // vers le sommaire ; depuis un deuxième écran (page.html), le retour à son propre jeu compte aussi
    var ici = location.pathname, d = ici.replace(/[^\/]*$/, ''), page = /\.html$/.test(ici) && !/\/index\.html$/.test(ici);
    return [].some.call(document.querySelectorAll('a[href]'), function (a) { return (/\/jeux\/(index\.html|noel\.html)?([?#].*)?$/.test(a.href) || page && a.pathname.indexOf(d) === 0 && a.pathname !== ici) && T.vu(a) && a.getBoundingClientRect().top < innerHeight; });
  };
  T.coupeSon = function () {
    return [].some.call(document.querySelectorAll('button, [role="button"], [role="switch"], input'), function (e) {
      return T.vu(e) && /\bson\b|voix|musique|muet|bruit/i.test([e.id, e.getAttribute('aria-label'), e.title, e.textContent, e.className].join(' ').replace(/([a-z])([A-Z])/g, '$1 $2').replace(/[-_]/g, ' ')); });
  };
  T.age = function (a) {         // le bouton de cet âge : data-age, sinon son texte
    var l = [].filter.call(document.querySelectorAll('button, a[href], [role="button"], label, input'), T.vu);
    return l.filter(function (e) { return e.dataset.age === String(a); })[0] ||
      l.filter(function (e) { return new RegExp('(^|\\D)' + a + '\\s*ans').test((e.innerText || e.textContent) + ' ' + (e.getAttribute('aria-label') || '')) || [].some.call(e.querySelectorAll('b, span, strong'), function (x) { return x.textContent.trim().indexOf(a + ' ans') === 0; }); })[0] || null;
  };
  T.exclu = function (e) { return e.tagName === 'A' || /maison/.test(e.id) || /retour|accueil|quitter|fermer|effacer tout|recommencer tout|changer d|imprimer|plein écran|micro\b/i.test([e.id, e.getAttribute('aria-label'), e.textContent].join(' ')) || e.id === 'son'; };
  T.deja = {};   // par nom et par place : bien des jeux redessinent leurs boutons à chaque toucher
  T.suivant = function () {      // le prochain élément à toucher : d'abord ce qui fait entrer, sinon le moins touché
    var l = [].filter.call(document.querySelectorAll('button, [role="button"], [data-mission], [data-id]'), function (e) { return T.vu(e) && !e.disabled && !T.exclu(e); });
    var m = null, note = -1e9;
    l.forEach(function (e, i) {
      var p = T.atteint(e); if (!p) return;
      var n = -i * .01 - 10 * (T.deja[T.nom(e) + '|' + Math.round(p[0] / 40) + ',' + Math.round(p[1] / 40)] || 0) + (/^(c’est parti|c'est parti|jouer|commencer|en route|on y va|allons|partir|démarrer|continuer|suite|compris|ranger dans)/i.test(e.textContent.trim()) ? 5 : 0) + (e.closest('nav, header, #barre') ? -4 : 0) +
        (/\b(ici|prochain|prochaine|suivant|suivante|courant|actuel)\b/.test(e.getAttribute('class') || '') ? 3 : 0) +
        (e.getAttribute('aria-disabled') === 'true' || /\b(ferme|fermee?|verrou\w*|bloque\w*|cadenas)\b/.test(e.getAttribute('class') || '') || /pas encore|ferm[ée]|verrouill/i.test(e.getAttribute('aria-label') || '') ? -20 : 0);   // un lieu fermé ne fait pas entrer
      if (n > note) { note = n; m = { k: T.nom(e) + '|' + Math.round(p[0] / 40) + ',' + Math.round(p[1] / 40), e: e, x: p[0], y: p[1] }; }
    });
    if (!m) return null; T.deja[m.k] = (T.deja[m.k] || 0) + 1; return { x: m.x, y: m.y, nom: T.nom(m.e) };
  };
  T.signature = function () { return document.body.innerText.length + '|' + (document.body.dataset.ecran || '') + '|' + [].filter.call(document.querySelectorAll('button, section, dialog'), T.vu).length; };
}

/* ---------- un jeu ---------- */
async function controler(nav, base, jeu) {
  var graves = {}, doutes = {}, src = '';
  function note(ou, liste, quoi) { (liste[quoi] = liste[quoi] || []).indexOf(ou) < 0 && liste[quoi].push(ou); }
  if (/\.html$/.test(jeu)) src = source(jeu); else fs.readdirSync(path.join(RACINE, jeu)).forEach(function (f) { if (/\.(js|html)$/.test(f) && f !== 'verifier.js') src += fs.readFileSync(path.join(RACINE, jeu, f), 'utf8'); });
  var sonore = /AudioContext|speechSynthesis|new Audio\b/.test(src), en3d = /WebGLRenderer|three(\.|-)/.test(src);

  async function ouvrir(ou, w, h, avant, arg, calme) {
    var ctx = await nav.newContext({ viewport: { width: w, height: h }, deviceScaleFactor: 1, hasTouch: true, isMobile: true, reducedMotion: calme ? 'reduce' : 'no-preference' });
    await ctx.route(function (u) { return u.origin !== base; }, function (r) {
      var u = r.request().url();
      if (/fonts\.googleapis\.com/.test(u)) return r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + base + '/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' });
      if (!/^(data|blob):/.test(u)) { note(ou, doutes, 'appelle un autre site : ' + new URL(u).host); return r.abort(); }
      r.continue();
    });
    var p = await ctx.newPage(); p.setDefaultTimeout(20000);
    p.on('pageerror', function (e) { note(ou, graves, 'exception : ' + String(e.message || e).split('\n')[0]); });
    p.on('console', function (m) { if (m.type() === 'error' && !/net::ERR_FAILED|status of 404/.test(m.text())) note(ou, graves, 'console : ' + m.text().slice(0, 160)); });
    p.on('response', function (r) { if (r.status() >= 400 && r.request().method() !== 'HEAD') note(ou, graves, 'fichier manquant : ' + r.url().replace(base, '')); });
    p.on('dialog', function (d) { note(ou, doutes, 'boîte de dialogue du navigateur : ' + d.message().slice(0, 60)); d.dismiss().catch(function () {}); });
    await p.addInitScript(outilsPage);
    if (avant) await p.addInitScript(avant, arg);
    await p.goto(adresse(base, jeu), { waitUntil: 'load', timeout: 45000 });
    // prêt : l'entrée d'âge se voit (la 3D charge ses modèles), sinon on laisse un instant
    await p.waitForFunction(function () { return __tous.age(4) || __tous.age(7); }, null, { timeout: en3d ? 45000 : 4000, polling: 150 }).catch(function () {});
    await pause(en3d ? 600 : 350); return p;
  }
  async function image(p, nom) { if (CAPTURES) await p.screenshot({ path: path.join(CAPTURES, jeu + '-' + nom + '.jpg'), type: 'jpeg', quality: 60, timeout: 40000 }).catch(function () {}); }
  async function examiner(p, ou) {
    var r = await p.evaluate(function () { return __tous.examiner(); });
    r.graves.forEach(function (t) { note(ou, graves, t); }); r.doutes.forEach(function (t) { note(ou, doutes, t); });
  }
  async function choisir(p, age, ou) {
    await p.waitForFunction(function (a) { return __tous.age(a); }, age, { timeout: 2500, polling: 100 }).catch(function () {});   // les boutons arrivent parfois l'un après l'autre
    var h = await p.evaluateHandle(function (a) { return __tous.age(a); }, age), e = h.asElement(); if (!e) return false;
    await e.evaluate(function (x) { x.scrollIntoView({ block: 'nearest' }); });   // (scrollIntoViewIfNeeded attendrait vingt secondes un bouton qui se balance)
    var pt = await e.evaluate(function (x) { return __tous.atteint(x); });
    for (var essai = 0; !pt && essai < 4; essai++) {      // une fenêtre d'accueil est devant (le paquet de départ des cartes, à ouvrir puis à ranger) : on la passe comme un enfant, puis on réessaie
      var devant = await p.evaluate(function () { return __tous.suivant(); });
      if (devant) await p.touchscreen.tap(devant.x, devant.y); await pause(1500);
      e = (await p.evaluateHandle(function (a) { return __tous.age(a); }, age)).asElement() || e; pt = await e.evaluate(function (x) { return x.isConnected ? __tous.atteint(x) : null; });
    }
    if (!pt) { note(ou, graves, 'le bouton « ' + age + ' ans » est recouvert ou hors de portée'); return false; }
    await p.touchscreen.tap(pt[0], pt[1]); await pause(en3d ? 1500 : 800); return true;
  }
  async function jouer(p, ou, n) {
    var avant = await p.evaluate(function () { return __tous.signature(); }), bouge = false, touches = [];
    for (var i = 0; i < n; i++) {
      var c = await p.evaluate(function () { return __tous.suivant(); }); if (!c) { await pause(500); continue; }
      touches.push(c.nom); await p.touchscreen.tap(c.x, c.y); await pause(en3d ? 700 : 450);
      if (p.url().indexOf(adresse(base, jeu)) !== 0) { note(ou, doutes, 'le toucher fait quitter le jeu : ' + c.nom); return; }
      if (i === 1) await examiner(p, ou);
      if (await p.evaluate(function () { return __tous.signature(); }) !== avant) bouge = true;
    }
    if (!bouge) note(ou, doutes, 'rien ne semble bouger après ' + n + ' touchers (' + touches.join(', ').slice(0, 120) + ')');
  }
  async function essai(ou, f) { var p; try { p = await f(function (x) { p = x; return x; }); } catch (e) { note(ou, graves, 'essai interrompu : ' + String(e.message).split('\n')[0]); } finally { if (p) await p.context().close().catch(function () {}); } }

  var cles = [], sansAge = false, sonVu = false;
  for (var t = 0; t < TAILLES.length; t++) {
    var w = TAILLES[t][0], h = TAILLES[t][1];
    for (var a = 0; a < 2; a++) {
      var age = [4, 7][a], ou = w + ' ' + age + ' ans'; if (a && sansAge) continue;
      await essai(ou, async function (garder) {
        var p = garder(await ouvrir(ou, w, h));
        if (!a) {
          await image(p, w + '-0'); await examiner(p, w + ' entrée');
          if (!await p.evaluate(function () { return __tous.retour(); })) note(w + ' entrée', graves, 'pas de retour visible' + (/\.html$/.test(jeu) ? '' : ' vers ../jeux/'));
        }
        if (await p.evaluate(function () { return __tous.coupeSon(); })) sonVu = true;
        if (!await choisir(p, age, ou)) { sansAge = true; note(w + ' entrée', doutes, 'pas de bouton « ' + age + ' ans » à l’entrée'); }
        await image(p, w + '-' + age + '-1'); await examiner(p, ou);
        await jouer(p, ou, MAX_TOUCHES);
        if (await p.evaluate(function () { return __tous.coupeSon(); })) sonVu = true;
        await examiner(p, ou); await image(p, w + '-' + age + '-2');
        (await p.evaluate(function () { return Object.keys(localStorage); })).forEach(function (k) { if (cles.indexOf(k) < 0) cles.push(k); });
        return p;
      });
    }
  }
  if (sonore && !sonVu) note('partout', doutes, 'du son, mais pas de coupe-son repéré');

  // mémoire abîmée : chaque clé du jeu reçoit une valeur absurde (texte cassé, puis JSON valable mais d'une autre forme)
  var ABIMES = en3d ? ['{cassé', '{"4":7,"7":null,"age":"x"}'] : ['{cassé', 'null', '[]', '{"4":7,"7":null,"age":"x"}'];
  if (cles.length) for (var i = 0; i < ABIMES.length; i++) await essai('mémoire abîmée ' + ABIMES[i], async function (garder) {
    var ou = 'mémoire abîmée ' + ABIMES[i];
    var p = garder(await ouvrir(ou, 390, 844, function (o) { try { o.cles.forEach(function (k) { localStorage.setItem(k, o.v); }); } catch (e) {} }, { cles: cles, v: ABIMES[i] }));
    if (!await choisir(p, i % 2 ? 7 : 4, ou) && !sansAge) note(ou, graves, 'on ne peut plus choisir son âge'); await jouer(p, ou, 2); return p;
  });
  await essai('mémoire refusée', async function (garder) {
    var p = garder(await ouvrir('mémoire refusée', 390, 844, function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('refusé', 'SecurityError'); } }); }, null, true));
    if (!await choisir(p, 7, 'mémoire refusée') && !sansAge) note('mémoire refusée', graves, 'on ne peut plus choisir son âge'); await jouer(p, 'mémoire refusée', 3); await examiner(p, 'mouvement réduit'); return p;
  });
  return { jeu: jeu, graves: graves, doutes: doutes, sonore: sonore, cles: cles };
}

if (require.main !== module) { module.exports = { option: option, dossiers: dossiers, serveur: serveur, pause: pause, adresse: adresse, nomFichier: nomFichier, source: source, ENTREES: ENTREES, viser: viser, outilsPage: outilsPage }; return; }   // voix.js s'en sert
(async function () {
  var tous = dossiers(), liste = args.filter(function (x) { return x[0] !== '-'; }).map(function (x) { return x.replace(/\/$/, ''); });
  if (!liste.length) liste = tous;
  var part = option('part').split('/').map(Number); if (part[1]) liste = liste.filter(function (_, i) { return i % part[1] === part[0] - 1; });
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  // un .glb changé sans relancer partager-glb.js ne se verrait pas à l'écran : on le dit d'abord, quels que soient les jeux demandés
  var modeles = require('child_process').spawnSync(process.execPath, [path.join(__dirname, 'partager-glb.js'), '--verifier'], { encoding: 'utf8' });
  if (modeles.status) console.log('✗ modèles 3D compressés pas à jour (node outils-jeux/partager-glb.js <jeu>)\n' + ((modeles.stdout || '').split('\n').filter(function (l) { return /✗/.test(l); }).join('\n') || modeles.stderr));
  else console.log('✓ modèles 3D compressés à jour');
  var s = await serveur(), base = 'http://127.0.0.1:' + s.address().port, pw = require('playwright'), file = liste.slice(), res = [];
  async function ouvrier() {
    var nav = await pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
    while (file.length) {
      var j = file.shift(), d = Date.now(), r;
      try { r = await controler(nav, base, j); } catch (e) { r = { jeu: j, graves: {}, doutes: {} }; r.graves['essai impossible : ' + String(e.message).split('\n')[0]] = ['partout']; }
      res.push(r); var g = Object.keys(r.graves), q = Object.keys(r.doutes);
      console.log((g.length ? '✗ ' : q.length ? '· ' : '✓ ') + j + ' (' + Math.round((Date.now() - d) / 1000) + ' s)' +
        g.map(function (t) { return '\n    ✗ ' + t + '  [' + r.graves[t].join(', ') + ']'; }).join('') + q.map(function (t) { return '\n    · ' + t + '  [' + r.doutes[t].join(', ') + ']'; }).join(''));
      if (JSON_SORTIE) fs.writeFileSync(JSON_SORTIE, JSON.stringify(res, null, 1));
    }
    await nav.close();
  }
  await Promise.all(Array.from({ length: Math.min(A_LA_FOIS, file.length) }, ouvrier)); s.close();
  var n = res.filter(function (r) { return Object.keys(r.graves).length; }).length;
  console.log('\n' + res.length + ' jeux contrôlés, ' + n + ' avec un signalement grave' + (modeles.status ? ', et des modèles 3D pas à jour.' : '.')); process.exit(n || modeles.status ? 1 : 0);
})();
