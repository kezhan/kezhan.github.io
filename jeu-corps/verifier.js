// Vérifie « Mon corps, quelle machine ! » en y jouant pour de vrai, dans Chromium piloté par Playwright.
//   node jeu-corps/verifier.js                  (code de sortie 0 si tout est bon ; compter dix minutes)
//   node jeu-corps/verifier.js --captures DOSSIER   (garde en plus une image de chaque écran, à cinq tailles)
// Ce qui est joué : les trente-cinq missions des six étapes jusqu'au bravo, avec la souris, en passant par les vrais boutons ; les erreurs
// d'un enfant (mauvaise place, intrus, coups répétés partout, mauvais rythme) ; le retour à la carte et le rechargement en pleine
// mission ; un navigateur sans mémoire, sans voix, sans le fichier des cartes ; la mise en page à cinq tailles d'écran.
// Rien à installer : il faut seulement que « require('playwright') » marche.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var RACINE = path.join(__dirname, '..'), JEU = '/jeu-corps/';
var CAPTURES = process.argv.indexOf('--captures') > 0 ? process.argv[process.argv.indexOf('--captures') + 1] : '';
var PART = (process.argv.join(' ').match(/--part=(\w+)/) || [])[1] || '', SEULE = (process.argv.join(' ').match(/--taille=(\w+)/) || [])[1] || '';   // en parallèle : --part=missions, --part=reste, --part=pages --taille=844x390 (sans rien : tout)
var DEBOUT = process.argv.indexOf('--debout') > 0;      // les missions jouées sur un téléphone tenu debout
var TAILLES = [DEBOUT ? [412, 800] : [1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];
var ok = true, nbOk = 0;
function dit(bon, txt) { if (bon) nbOk++; else ok = false; console.log((bon ? '  ✓ ' : '  ✗ ') + txt); }

function serveur() {
  var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'application/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml' };
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (/\/$/.test(p)) p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

// Ce qui cloche dans la mise en page de l'écran affiché : petites cibles, éléments hors de l'écran, page qui déborde en largeur.
function examiner() {
  var W = innerWidth, H = innerHeight, soucis = [];
  function visible(e) { var s = getComputedStyle(e), r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none' && +s.opacity > 0.05 && !e.closest('[hidden]'); }
  function nom(e) { return (e.id ? '#' + e.id : e.className && e.className.baseVal === undefined ? '.' + String(e.className).split(' ')[0] : e.tagName.toLowerCase()) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 24) + ' »'; }
  [].forEach.call(document.querySelectorAll('button, a[href], [role="button"], [role="slider"]'), function (e) {
    if (!visible(e) || e.disabled) return; var r = e.getBoundingClientRect();
    if (r.width < 43.5 || r.height < 43.5) soucis.push('cible trop petite (' + Math.round(r.width) + '×' + Math.round(r.height) + ') : ' + nom(e));
    if (r.left < -1 || r.right > W + 1) soucis.push('hors de l’écran en largeur : ' + nom(e));
  });
  if (document.documentElement.scrollWidth > W + 1) soucis.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + W + ')');
  [].forEach.call(document.querySelectorAll('p, b, span, h1, h2, h3, small'), function (e) {
    if (e.classList.contains('sr') || !visible(e) || !e.textContent.trim() || e.children.length) return; var r = e.getBoundingClientRect();
    if (r.left < -1 || r.right > W + 1) soucis.push('texte coupé : ' + nom(e));
    if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).overflow !== 'visible') soucis.push('texte rogné : ' + nom(e));
  });
  return soucis;
}

(async function () {
  var playwright = require('playwright'), srv = await serveur(), URL = 'http://127.0.0.1:' + srv.address().port + JEU;
  var nav = await playwright.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] }), erreurs = [];
  async function ouvrir(taille, options) {
    options = options || {};
    var ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: true });
    var p = await ctx.newPage();
    p.on('pageerror', function (e) { erreurs.push(e.message); });
    p.on('console', function (m) { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load resource/.test(m.text())) erreurs.push(m.text()); });
    await p.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });   // la police vient d'ailleurs : on teste avec celle de secours
    if (options.sansCartes) await p.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
    if (options.avant) await p.addInitScript(options.avant);
    await p.addInitScript(function () {   // on note tout ce que le jeu dit à voix haute
      window.__dit = [];
      if (window.speechSynthesis) { try { window.speechSynthesis.speak = function (u) { window.__dit.push(u.text); }; } catch (e) { } }
    });
    var clic = p.click.bind(p); p.click = function (sel, o) { return clic(sel, Object.assign({ force: true }, o)); };   // des boutons palpitent sans fin : on n'attend pas qu'ils se figent
    await p.goto(URL); return p;
  }
  function etat(p) { return p.evaluate(function () { return window.JeuCorps.etat(); }); }
  function sonde(p) { return p.evaluate(function () { return window.JeuCorps.sonde(); }); }
  function ecran(p, x, y) { return p.evaluate(function (a) { return window.JeuCorps.ecran(a[0], a[1]); }, [x, y]); }
  async function attendre(p, f, ms) { var t = Date.now(); while (Date.now() - t < (ms || 8000)) { if (await f()) return true; await p.waitForTimeout(50); } return false; }
  async function glisser(p, a, b) {   // d'un point de la scène à un autre, comme un doigt
    var A = await ecran(p, a[0], a[1]), B = await ecran(p, b[0], b[1]);
    await p.mouse.move(A[0], A[1]); await p.mouse.down();
    for (var k = 1; k <= 6; k++) await p.mouse.move(A[0] + (B[0] - A[0]) * k / 6, A[1] + (B[1] - A[1]) * k / 6);
    await p.mouse.up();
  }
  async function toucher(p, x, y) { var A = await ecran(p, x, y); await p.mouse.click(A[0], A[1]); }
  async function capture(p, nom) { if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); var v = p.viewportSize(); await p.screenshot({ path: path.join(CAPTURES, 'corps-' + v.width + 'x' + v.height + '-' + nom + '.png') }); } }

  // joue la mission ouverte jusqu'au bravo ; « enfant » : commence par se tromper comme un enfant
  async function jouer(p, enfant) {
    await attendre(p, function () { return sonde(p); }, 12000); var s = await sonde(p), notes = [], t0 = Date.now(), i, k;
    if (!s) return { fini: false, notes: ['pas de mission'] };
    if (s.type === 'glisse') {
      if (enfant) {
        var pc = s.pieces.filter(function (x) { return x.t && x.libre; })[0], faux = s.cibles.filter(function (c) { return c.t !== pc.t; })[0];
        if (faux) { await glisser(p, [pc.x, pc.y], [faux.x, faux.y]); await p.waitForTimeout(700); var s1 = await sonde(p); notes.push(s1.pieces[pc.i].placee ? 'ERREUR ACCEPTÉE' : 'mauvaise place refusée : « ' + (await etat(p)).texte + ' »'); }
        var intrus = s.pieces.filter(function (x) { return !x.t; })[0], cb = s.cibles[0];
        if (intrus) { await glisser(p, [intrus.x, intrus.y], [cb.x, cb.y]); await p.waitForTimeout(700); var s2 = await sonde(p); notes.push(s2.pieces[intrus.i].ecartee && !s2.pieces[intrus.i].placee ? 'intrus écarté : « ' + (await etat(p)).texte + ' »' : 'INTRUS ACCEPTÉ'); }
        await glisser(p, [pc.x, pc.y], [pc.x + 30, pc.y + 200]); await p.waitForTimeout(500);   // lâché n'importe où : la pièce revient
      }
      for (k = 0; k < 40; k++) {
        if ((await etat(p)).bravo) break;
        s = await sonde(p); if (!s || s.bloque) { await p.waitForTimeout(150); continue; }
        var piece = s.pieces.filter(function (x) { return x.t && !x.placee && x.libre && s.cibles.some(function (c) { return c.t === x.t && c.libre; }); })[0];
        if (!piece) { await p.waitForTimeout(150); continue; }
        var cible = s.cibles.filter(function (c) { return c.t === piece.t && c.libre; })[0];
        if (k % 3 === 2) { await toucher(p, piece.x, piece.y); await p.waitForTimeout(80); await toucher(p, cible.x, cible.y); }   // une fois sur trois : toucher la pièce puis sa place
        else await glisser(p, [piece.x, piece.y], [cible.x, cible.y]);
        await p.waitForTimeout(120);
      }
    } else if (s.type === 'touche') {
      if (enfant) {   // des coups partout, très vite
        for (i = 0; i < 40; i++) { var z = s.zones[(i * 7) % s.zones.length]; await toucher(p, z.x, z.y); await p.waitForTimeout(70); }
        var s3 = await sonde(p); notes.push('quarante coups au hasard en rafale : ' + (s.reste - s3.reste) + ' étape(s) passée(s) sur ' + s.reste + ', ' + (s3.reste > s.reste ? 'et le jeu en redemande' : ''));
        s.hasard = s.reste - s3.reste + (s3.reste > s.reste ? 0 : 0); notes.reste0 = s.reste; notes.reste1 = s3.reste;
      }
      while (Date.now() - t0 < 90000) {
        if ((await etat(p)).bravo) break;
        s = await sonde(p); if (!s || s.bloque || !s.z) { await p.waitForTimeout(150); continue; }
        var zz = s.zones.filter(function (x) { return x.z === s.z; })[0];
        if (zz.vu === false) { var vp = p.viewportSize(), dx = Math.min(vp.width, 700) * .16; await p.mouse.move(vp.width / 2, vp.height * .6); await p.mouse.down(); await p.mouse.move(vp.width / 2 + dx, vp.height * .6, { steps: 4 }); await p.waitForTimeout(100); await p.mouse.move(vp.width / 2 + dx, vp.height * .6); await p.mouse.up(); await p.waitForTimeout(450); continue; }   // en volume : on le fait tourner
        await toucher(p, zz.x, zz.y); await p.waitForTimeout(150);
      }
    } else if (s.type === 'frotte') {
      if (enfant && s.autres.length) {
        var A0 = await ecran(p, s.autres[0][0], s.autres[0][1]); await p.mouse.move(A0[0], A0[1]); await p.mouse.down();
        for (i = 0; i < 30; i++) await p.mouse.move(A0[0] + (i % 2 ? 18 : -18), A0[1] + (i % 3) * 6);
        await p.mouse.up(); var s4 = await sonde(p); notes.push(s4.prog === 0 && s4.z === s.z ? 'frotter au mauvais endroit ne nettoie rien : « ' + (await etat(p)).texte + ' »' : 'MAUVAIS ENDROIT ACCEPTÉ');
      }
      for (k = 0; k < 30; k++) {
        if ((await etat(p)).bravo) break;
        s = await sonde(p); if (!s || s.bloque || !s.z) { await p.waitForTimeout(150); continue; }
        var C = await ecran(p, s.centres[0][0], s.centres[0][1]), sc = Math.abs((await ecran(p, 100, 0))[0] - (await ecran(p, 0, 0))[0]) / 100;
        await p.mouse.move(C[0], C[1]); await p.mouse.down();
        for (i = 0; i < 34; i++) await p.mouse.move(C[0] + (i % 2 ? 20 : -20) * sc, C[1] + ((i % 4) - 1.5) * 5 * sc);
        await p.mouse.up(); await p.waitForTimeout(150);
      }
    } else if (s.type === 'trajet') {
      for (k = 0; k < 60; k++) {
        if ((await etat(p)).bravo) break;
        s = await sonde(p); if (!s) break;
        if (s.etat === 'croque') { if (enfant && !notes.length) { await toucher(p, 800, 400); notes.push('toucher ailleurs que la bouche ne mâche pas'); } await toucher(p, s.bouche[0], s.bouche[1]); await p.waitForTimeout(120); continue; }
        if (s.etat !== 'glisse' || !s.pts.length) { await p.waitForTimeout(200); continue; }
        if (enfant && s.seg === 3 && !notes.saute) {   // le doigt saute tout droit à la fin de l'intestin : la bouchée ne doit pas se téléporter
          var fin = s.pts[s.pts.length - 1]; await glisser(p, s.pts[0], fin); var s5 = await sonde(p);
          notes.push(s5.seg === 3 && s5.etat === 'glisse' ? 'sauter tout droit au bout de l’intestin ne marche pas : il faut suivre le tube' : 'RACCOURCI ACCEPTÉ'); notes.saute = true; continue;
        }
        var P0 = await ecran(p, s.pts[0][0], s.pts[0][1]); await p.mouse.move(P0[0], P0[1]); await p.mouse.down();
        for (i = 1; i < s.pts.length; i++) { var Q = await ecran(p, s.pts[i][0], s.pts[i][1]); await p.mouse.move(Q[0], Q[1]); }
        await p.mouse.up(); await p.waitForTimeout(150);
      }
    } else if (s.type === 'coeur') {
      var X = await ecran(p, s.x, s.y);
      if (enfant) {   // marteler le cœur pendant que l'enfant dort
        for (i = 0; i < 25; i++) { await p.mouse.click(X[0], X[1]); await p.waitForTimeout(60); }
        var s6 = await sonde(p); notes.push(s6.manche === 0 && s6.bons === 0 ? 'marteler le cœur de l’enfant qui dort ne marche pas : « ' + (await etat(p)).texte + ' »' : 'MARTELAGE ACCEPTÉ'); await p.waitForTimeout(2700);
      }
      for (k = 0; k < 90; k++) {
        if ((await etat(p)).bravo) break;
        s = await sonde(p); if (!s || s.bloque) { await p.waitForTimeout(200); continue; }
        await p.mouse.click(X[0], X[1]); await p.waitForTimeout(Math.round(60000 / s.tempo) - 25);
      }
    } else if (s.type === 'calcul') {
      var ecrire = async function (n) { for (var c of String(n).split('').concat('ok')) await toucher(p, s.touches[c][0], s.touches[c][1]); };
      if (enfant) { await ecrire(s.rep + 1); await p.waitForTimeout(200); notes.push((await sonde(p)).reste === s.reste ? 'réponse fausse refusée : « ' + (await etat(p)).texte + ' »' : 'ERREUR ACCEPTÉE'); }
      for (k = 0; k < 60; k++) { if ((await etat(p)).bravo) break; s = await sonde(p); if (!s || s.bloque) { await p.waitForTimeout(200); continue; } await ecrire(s.rep); await p.waitForTimeout(100); }
    } else if (s.type === 'pantin') {
      if (enfant) { await glisser(p, s.de, s.faux); await p.waitForTimeout(200); notes.push((await sonde(p)).reste === s.reste && (await etat(p)).texte ? 'mauvaise pose refusée : « ' + (await etat(p)).texte + ' »' : 'POSE FAUSSE ACCEPTÉE'); }
      for (k = 0; k < 90; k++) { if ((await etat(p)).bravo) break; s = await sonde(p); if (!s || s.bloque || !s.j) { await p.waitForTimeout(200); continue; } await glisser(p, s.de, s.a); await p.waitForTimeout(100); }
    } else if (s.type === 'toise') {
      if (enfant) { await glisser(p, s.de, s.faux); await p.waitForTimeout(200); notes.push((await sonde(p)).reste === s.reste ? 'planche trop haute refusée : « ' + (await etat(p)).texte + ' »' : 'MESURE FAUSSE ACCEPTÉE'); }
      for (k = 0; k < 90; k++) { if ((await etat(p)).bravo) break; s = await sonde(p); if (!s || s.bloque) { await p.waitForTimeout(200); continue; } if (s.bon) await toucher(p, s.bon[0], s.bon[1]); else await glisser(p, s.de, s.a); await p.waitForTimeout(100); }
    } else if (s.type === 'poumons') {
      var B = await ecran(p, s.x, s.y);
      if (enfant) {   // petits coups rapides alors qu'il faut respirer lentement
        for (i = 0; i < 12; i++) { await p.mouse.move(B[0], B[1]); await p.mouse.down(); await p.waitForTimeout(90); await p.mouse.up(); await p.waitForTimeout(90); }
        var s7 = await sonde(p); notes.push(s7.manche === 0 && s7.bons === 0 ? 'respirer trop vite quand l’enfant dort ne marche pas : « ' + (await etat(p)).texte + ' »' : 'SOUFFLE RAPIDE ACCEPTÉ');
      }
      for (k = 0; k < 40; k++) {
        if ((await etat(p)).bravo) break;
        s = await sonde(p); if (!s || s.bloque) { await p.waitForTimeout(200); continue; }
        await p.mouse.move(B[0], B[1]); await p.mouse.down(); await p.waitForTimeout(s.lent ? 1250 : 220); await p.mouse.up(); await p.waitForTimeout(s.lent ? 700 : 240);
      }
    }
    var fini = await attendre(p, async function () { return (await etat(p)).bravo; }, 9000);
    return { fini: fini, notes: notes, type: s && s.type, ms: Date.now() - t0 };
  }

  /* ---------- 1. toutes les missions, étape par étape, comme un enfant : d'abord des erreurs, puis la bonne réponse ---------- */
  var p = await ouvrir(TAILLES[0]), titres = {};
  // les problèmes de la série difficile, recalculés d'une autre façon à partir du texte affiché
  var faux = await p.evaluate(function () {
    function nb(t) { return (t.match(/\d+/g) || []).map(Number); }
    var R = { pouls: function (n) { return n[1] * 60 / n[0]; }, souffle: function (n) { return n[0] * n[1] * .5; }, debit: function (n) { return n[0] * n[1] / 1000; }, heure: function (n, q) { return n[0] * (/deux heures/.test(q) ? 120 : 60); }, eau: function (n) { return n[1] * .6; },
      sucre: function (n) { return n[0] / n[1] * (n[2] || 1); }, oeil: function (n) { return n[0] * n[1] * 60; }, cheveux: function (n) { return (n[2] - n[1]) / n[0]; },
      sommeil: function (n, q) { var h = q.match(/\d+ h( \d+)?/g).map(function (x) { var y = nb(x); return y[0] * 60 + (y[1] || 0); }); return 1440 - h[0] + h[1]; } }, l = [], t, i, x, v;
    for (t in JeuCorps.PB) for (i = 0; i < 300; i++) { x = JeuCorps.PB[t](); v = R[t](nb(x.q), x.q);
      if (Math.abs(v - x.rep) > 1e-9 || x.rep % 1 || x.rep < 1 || !x.unite || x.aides.length !== 2 || x.donnees.length < 2 || x.expl.replace(/\s/g, '').indexOf(String(x.rep)) < 0 || /undefined|NaN/.test(JSON.stringify(x))) { l.push(t + ' : ' + x.q + ' → ' + x.rep + ' au lieu de ' + v); break; } }
    return l;
  });
  dit(!faux.length, 'neuf sortes de problèmes tirés 300 fois chacun : réponses recalculées, entières, reprises dans l’explication' + (faux.length ? ' → ' + faux.join(' ; ') : ''));
  var plan = await p.evaluate(function () { var vus = {}, n = 0, l = JeuCorps.ETAPES.map(function (e) { return e[1].map(function (x) { var k = x.join('-'); if (!vus[k]) n++; vus[k] = 1; return x; }); }); return { l: l, n: n, total: [4, 7, 9].reduce(function (s, a) { return s + JeuCorps.missions(a).length; }, 0) }; });
  dit(plan.l.length === 6 && plan.n === plan.total && plan.l.reduce(function (s, x) { return s + x.length; }, 0) === plan.total, 'six étapes ; chacune des ' + plan.total + ' missions est dans une étape, et une seule');
  if (!PART || PART === 'missions') { for (var pas = 0; pas < 6; pas++) { var L = plan.l[pas], age = 'e' + pas;
    console.log('Étape ' + (pas || '★'));
    await p.goto(URL); await p.click('.age[data-age="4"]'); await p.click('.marche[data-m="' + pas + '"]');
    titres[age] = await p.evaluate(function () { return [].map.call(document.querySelectorAll('.mission .nom'), function (e) { return e.textContent; }); });
    await p.click('.mission[data-i="0"]');
    for (var i = 0; i < L.length; i++) {
      await attendre(p, async function () { var e = await etat(p); return e.ecran === 'jeu' && e.mission === i && !e.bravo; });
      var consigne = (await etat(p)).texte, r = await jouer(p, true);
      var fait = await p.evaluate(function (a) { var m = JSON.parse(localStorage.getItem('jeu-corps')); return m.fait[a.age].indexOf(a.i) >= 0; }, { age: L[i][0], i: L[i][1] });
      var rate = r.notes.filter(function (n) { return /^[A-ZÉ ]+$/.test(n); });
      dit(r.fini && fait && !rate.length && !!consigne, (i + 1) + '. ' + titres[age][i] + ' (' + r.type + ', ' + Math.round(r.ms / 1000) + ' s)' + (r.notes.length ? ' — ' + r.notes.join(' ; ') : '') + (consigne ? '' : ' — PAS DE CONSIGNE'));
      if (r.type === 'touche' && r.notes.reste0 !== undefined) dit(r.notes.reste1 >= r.notes.reste0 - 2, '   taper partout au hasard ne fait pas gagner : au plus deux étapes passées, et elles sont redemandées');
      if (i === 0) { await p.waitForTimeout(1100); var parle = await p.evaluate(function () { return window.__dit.length; }); dit(parle >= 3, '   consignes, aides et félicitations sont dites à voix haute (' + parle + ' phrases)'); }
      await p.click('#suite');
      if (i === L.length - 1) {
        var cad = await attendre(p, async function () { return (await etat(p)).cadeau; }, 15000);
        var lien = await p.evaluate(function () { var a = document.getElementById('ouvrir'); return a.hidden ? '' : a.getAttribute('href'); });
        dit(cad && /cartes\/index\.html\?age=/.test(lien), '   étape finie : un paquet de cartes est offert (Paquet.donner), lien ' + lien.replace(/^.*\/cartes/, '../cartes'));
        await p.click('#continuer');
      }
    }
    await attendre(p, async function () { return (await etat(p)).ecran === 'carte'; });
    var faites = await p.evaluate(function () { return document.querySelectorAll('.mission.faite').length; });
    dit(faites === L.length, 'la carte montre ' + faites + ' missions réussies sur ' + L.length);
  }
  // un paquet par étape, une seule fois : rejouer une mission n'en redonne pas
  await p.click('.mission[data-i="4"]'); await jouer(p); await p.click('#suite'); await p.waitForTimeout(400);
  dit(!(await etat(p)).cadeau, 'rejouer une étape déjà finie ne redonne pas de paquet'); }
  if (!PART || PART === 'reste') {

  /* ---------- 2. d'une partie à l'autre, ça change ---------- */
  console.log('Variété');
  async function photo(a, i) { await p.evaluate(function (x) { window.JeuCorps.lancer(x[0], x[1]); }, [a, i]); await attendre(p, function () { return sonde(p); }, 12000); var s = await sonde(p); return JSON.stringify(s.pieces ? s.pieces.map(function (x) { return [x.t, x.x, x.y]; }) : s.z) + (await p.evaluate(function () { return document.getElementById('scene').innerHTML.length; })); }
  var memes = [];
  for (var c of [[4, 0], [4, 1], [4, 4], [4, 5], [7, 0], [7, 2], [7, 7], [7, 8]]) {
    var vues = {}; for (var n = 0; n < 5; n++) vues[await photo(c[0], c[1])] = 1;
    if (Object.keys(vues).length < 2) memes.push(c.join('-'));
  }
  dit(!memes.length, 'huit missions ouvertes cinq fois chacune : jamais cinq fois la même disposition' + (memes.length ? ' → identiques : ' + memes.join(', ') : ''));
  var aliments = {}; for (n = 0; n < 8; n++) { await p.evaluate(function () { window.JeuCorps.lancer(7, 7); }); (await p.evaluate(function () { return [].map.call(document.querySelectorAll('.piece .nomp'), function (e) { return e.textContent; }).sort().join(','); })).split(',').forEach(function (x) { aliments[x] = 1; }); }
  dit(Object.keys(aliments).length > 8, 'les familles d’aliments ne proposent pas toujours les mêmes aliments (' + Object.keys(aliments).length + ' vus en huit parties)');

  /* ---------- 3. quitter, recharger ---------- */
  console.log('Quitter et revenir');
  if (PART) { await p.evaluate(function () { var t = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12]; localStorage.setItem('jeu-corps', JSON.stringify({ fait: { 4: t, 7: t, 9: t }, muet: false })); }); await p.reload(); await p.click('.age[data-age="4"]'); }   // lancé seul : les missions jouées par l'autre partie
  await p.evaluate(function () { window.JeuCorps.lancer(4, 1); }); var s0 = await sonde(p), pc0 = s0.pieces[0], cb0 = s0.cibles.filter(function (c) { return c.t === pc0.t; })[0];
  await glisser(p, [pc0.x, pc0.y], [cb0.x, cb0.y]);
  var A = await ecran(p, s0.pieces[1].x, s0.pieces[1].y); await p.mouse.move(A[0], A[1]); await p.mouse.down(); await p.mouse.move(A[0] + 40, A[1] + 40);
  await p.keyboard.press('Escape'); await p.mouse.up();   // retour à la carte, une pièce encore dans la main
  dit((await etat(p)).ecran === 'carte', 'retour à la carte en pleine mission, une pièce à la main : pas de blocage');
  await p.click('.marche[data-m="0"]'); await p.click('.mission[data-i="1"]'); var r2 = await jouer(p); dit(r2.fini, 'la mission quittée se rejoue en entier');
  await p.click('#versCarte'); await p.click('.mission[data-i="7"]'); await p.waitForTimeout(300);
  var mem = await p.evaluate(function () { return localStorage.getItem('jeu-corps'); });
  await p.reload(); await p.click('.age[data-age="7"]');
  var apres = await p.evaluate(function () { return { mem: localStorage.getItem('jeu-corps'), faites: document.querySelectorAll('.mission.faite').length }; });
  dit(apres.mem === mem && apres.faites === plan.l[2].length, 'rechargement en pleine mission : les ' + apres.faites + ' missions réussies sont toujours là');
  await p.context().close();

  /* ---------- 4. navigateurs difficiles ---------- */
  console.log('Navigateurs difficiles');
  async function partie(options, nom, verif) {
    var q = await ouvrir(TAILLES[1], options); await q.click('.age[data-age="4"]'); var bon = true;
    var n = plan.l[1].length; await q.click('.marche[data-m="1"]'); for (var i = 0; i < n; i++) { if (i === 0) await q.click('.mission[data-i="0"]'); await attendre(q, async function () { var e = await etat(q); return e.mission === i && !e.bravo; }); bon = (await jouer(q)).fini && bon; if (i < n - 1) await q.click('#suite'); }
    await q.click('#suite'); await attendre(q, async function () { return (await etat(q)).cadeau; }, 15000);
    var plus = verif ? await verif(q) : true; dit(bon && plus, nom); await q.context().close();
  }
  await partie({ avant: function () { Storage.prototype.setItem = function () { throw new Error('plein'); }; } }, 'mémoire pleine (setItem refuse) : une étape entière se joue, sans paquet promis à tort', function (q) { return q.evaluate(function () { return document.getElementById('ouvrir').hidden && /Étape terminée/.test(document.getElementById('cadeauTitre').textContent); }); });
  await partie({ avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }, 'mémoire interdite (localStorage lève une erreur) : une étape entière se joue');
  await partie({ avant: function () { try { localStorage.setItem('jeu-corps', '{"fait":{"4":"oui","7":null},"muet":0}'); } catch (e) { } } }, 'mémoire abîmée : le jeu la répare et se joue');
  await partie({ avant: function () { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.SpeechSynthesisUtterance = undefined; } catch (e) { } } }, 'sans voix (speechSynthesis absent) : une étape entière se joue');
  await partie({ sansCartes: true }, 'sans ../cartes/paquet.js : « Étape terminée ! », aucun paquet annoncé', function (q) { return q.evaluate(function () { return document.getElementById('ouvrir').hidden && /Étape terminée/.test(document.getElementById('cadeauTitre').textContent); }); });
  var q2 = await ouvrir(TAILLES[1], { avant: function () { try { if (!localStorage.getItem('jeu-corps')) localStorage.setItem('jeu-corps', JSON.stringify({ fait: { 4: [0, 1, 2], 7: [5] }, muet: true })); } catch (e) { } } });
  await q2.click('.age[data-age="4"]');
  var anc = await q2.evaluate(function () { return { n: document.querySelectorAll('.mission.faite').length, muet: document.getElementById('son').getAttribute('aria-pressed'), proch: document.querySelector('.mission.prochaine').dataset.i }; });
  dit(anc.n === 3 && anc.muet === 'true' && anc.proch === '3', 'la progression déjà enregistrée est reprise telle quelle (3 missions faites, son coupé, la suivante mise en avant)');
  await q2.context().close();

  }
  /* ---------- 5. la mise en page, à cinq tailles ---------- */
  if (PART && PART !== 'pages') TAILLES = []; else console.log('Mise en page'); if (SEULE) TAILLES = TAILLES.filter(function (t) { return t.join('x') === SEULE; });
  function cibles() {   // dans la scène : taille à l'écran de ce qu'on doit toucher ou attraper
    var petits = [], vus = {};
    [].forEach.call(document.querySelectorAll('#scene .piece .prise, #scene #bouton, #scene #coeur .prise')   /* les zones à toucher acceptent un doigt à 26 px de leur centre : vérifié à part */, function (e) {
      var r = e.getBoundingClientRect(), m = Math.min(r.width, r.height), nom = (e.closest('[data-z]') || e.closest('[data-t]') || e).getAttribute('data-z') || (e.closest('[data-t]') || e).getAttribute('data-t') || e.id || 'cible';
      if (m < 43.5 && !vus[nom]) { vus[nom] = 1; petits.push(nom + ' ' + Math.round(r.width) + '×' + Math.round(r.height)); }
      if (r.right < 0 || r.left > innerWidth || r.bottom > innerHeight + 1) petits.push(nom + ' hors de l’écran');
    });
    return petits;
  }
  for (var t of TAILLES) {
    var r3 = await ouvrir(t), soucis = [], tel = Math.min(t[0], t[1]) < 500;
    async function voir(nom, scene) {
      await r3.waitForTimeout(350); await r3.waitForFunction(function () { return !document.querySelector('#consigne').getAnimations().length; }, null, { timeout: 6000 }).catch(function () {}); (await r3.evaluate(examiner)).forEach(function (s) { soucis.push(nom + ' : ' + s); });
      if (scene && !(tel && t[0] < t[1])) (await r3.evaluate(cibles))   /* téléphone tenu debout : le jeu demande de tourner l'écran, la scène y est trop petite de toute façon */
       .forEach(function (s) { soucis.push(nom + ' : cible de la scène trop petite : ' + s); });
      await capture(r3, nom);
    }
    await voir('accueil'); await r3.click('.age[data-age="4"]'); await voir('carte-4');
    for (var m4 of [0, 1, 2, 3, 4, 5, 9, 10, 11, 12]) { await r3.evaluate(function (i) { window.JeuCorps.lancer(4, i); }, m4); await voir('4-' + (m4 + 1), true);
      if (m4 === 2 && t[0] === 844) {   // le nez fait 30 px sur un téléphone : un doigt posé juste à côté doit quand même le toucher
        await attendre(r3, function () { return sonde(r3); }, 12000); await r3.waitForTimeout(700); var zn = (await sonde(r3)).zones.filter(function (z) { return z.z === 'nez'; })[0], pn = await ecran(r3, zn.x, zn.y);
        await r3.mouse.click(pn[0] + 18, pn[1]); await r3.waitForTimeout(150);
        var bn = await r3.evaluate(function () { var b = document.querySelector('#scene .bulle'); return b ? b.textContent : ''; });
        dit(/nez/.test(bn), 'téléphone couché : un doigt posé 18 px à côté du nez touche bien le nez (« ' + bn + ' »)');
      }
    }
    await jouer(r3); await voir('bravo');
    await r3.goto(URL); await r3.click('.age[data-age="7"]'); for (var mc = 0; mc < 6; mc++) { await r3.click('.marche[data-m="' + mc + '"]'); await voir('carte-etape-' + mc); }
    for (var m7 of [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]) { await r3.evaluate(function (i) { window.JeuCorps.lancer(7, i); }, m7); await voir('7-' + (m7 + 1), true); }
    for (var m9 = 0; m9 < 10; m9++) { await r3.evaluate(function (i) { window.JeuCorps.lancer(9, i); }, m9); await voir('9-' + (m9 + 1), true); }
    var dedans = await r3.evaluate(function () { var s = document.getElementById('scene').getBoundingClientRect(); return s.width > 300 && s.top >= 0 && s.bottom <= innerHeight + 1 && s.left >= -1 && s.right <= innerWidth + 1; });
    if (!dedans) soucis.push('la scène sort de l’écran');
    dit(!soucis.length, t[0] + ' × ' + t[1] + ' : tous les écrans sans cible trop petite ni débordement' + (soucis.length ? '\n      ' + soucis.join('\n      ') : ''));
    await r3.context().close();
  }

  dit(!erreurs.length, 'aucune erreur JavaScript pendant toute la partie' + (erreurs.length ? ' → ' + erreurs.slice(0, 5).join(' | ') : ''));
  await nav.close(); srv.close();
  console.log(ok ? '\nTout est bon (' + nbOk + ' vérifications).' : '\nÀ corriger.');
  process.exit(ok ? 0 : 1);
})().catch(function (e) { console.error(e); process.exit(2); });
