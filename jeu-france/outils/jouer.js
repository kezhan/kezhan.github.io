// Joue réellement tout le jeu dans Chromium avec Playwright, AU TOUCHER : chaque étape des deux âges jusqu'au tampon, avec une
// erreur volontaire par étape, à cinq tailles d'écran, puis les cas limites. Sort en erreur à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8813 &
//   JEU_URL=http://localhost:8813/jeu-france/ node jeu-france/outils/jouer.js [dossier des captures]
//   SEULEMENT=limites node …      ne joue que les parties dont le nom contient ce mot (tailles, repli, police, limites, hasard, repos…)
//   PARALLELE=3 node …            nombre de parties jouées en même temps (3 par défaut)
//   TAILLE=360x640 SEULEMENT=tailles node …   une seule taille d'écran, au choix
// Ce qui est contrôlé :
//   - cinq tailles (1180x820, 820x1180, 1024x768, 844x390, 390x844), toutes les étapes des deux âges, au doigt (hasTouch, tap) ;
//   - à chaque écran : rien ne déborde, rien hors de l'écran, pas de texte coupé, boutons d'au moins 44 px, panneau sans défilement,
//     étiquettes de la carte dans le cadre, cibles de la carte visibles, dans l'écran, et à 44 px au moins l'une de l'autre
//     (32 px sur les deux tailles de téléphone, où la carte ne fait que 350 px de large) ;
//   - une erreur déclenche une aide qui explique (et nomme ce qu'on a touché), sans compter comme une réussite ;
//   - aucune erreur ni avertissement dans la console, aucune requête ratée (hors police Google) ;
//   - progression et paquets de cartes gardés, un seul paquet par étape, rien de redonné en rejouant ;
//   - le repli sans cqw / cqh / aspect-ratio (feuille de style servie sans ces unités) aux cinq tailles ;
//   - la police de repli (Google Fonts bloqué) ;
//   - cas limites : double toucher, deux doigts, pincement, sauvegarde abîmée, localStorage interdit, rechargement et retour
//     arrière en cours de partie, mouvement réduit, son coupé ou remis, pas de voix, cartes/paquet.js manquant ;
//   - le hasard : ordre et contenu des étapes changent d'une partie à l'autre ;
//   - au repos, aucune animation ne tourne.
'use strict';
var chromium = require('playwright').chromium, path = require('path'), fs = require('fs');
var URL = process.env.JEU_URL || 'http://localhost:8813/jeu-france/', DOSSIER = process.argv[2] || '', SEULEMENT = process.env.SEULEMENT || '', PARALLELE = +process.env.PARALLELE || 3;
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var MIN_DOIGT = 44;
var soucis = [];
function souci(t) { soucis.push(t); console.log('  !! ' + t); }
function ok(t) { console.log('  ok  ' + t); }
function nomTaille(t) { return t[0] + 'x' + t[1]; }
async function capture(p, nom) { if (DOSSIER) await p.screenshot({ path: path.join(DOSSIER, nom + '.png') }); }

// ---------- ouvrir une page ----------
// o : { taille, memoire (objet ou texte pour localStorage ; undefined = son coupé, rien de fait), init (fonction jouée avant la page),
//       sansPolice, sansPaquet, sansCq, calme, ecoute (false = on ne relève pas la console) }
async function ouvrir(nav, o) {
  var t = o.taille || TAILLES[0];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await ctx.newPage(), nom = o.nom || nomTaille(t);
  p.on('console', function (m) { if (m.type() === 'error' || m.type() === 'warning') { if (/Failed to load resource/.test(m.text()) && (o.sansPolice || o.sansPaquet)) return; souci(nom + ' : console ' + m.type() + ' : ' + m.text()); } });
  p.on('pageerror', function (err) { souci(nom + ' : erreur de page : ' + err.message); });
  p.on('requestfailed', function (r) { if (/fonts\.g/.test(r.url())) return; if (o.sansPaquet && /paquet\.js/.test(r.url())) return; souci(nom + ' : requête ratée : ' + r.url()); });
  var memoire = o.memoire === undefined ? { son: false, 4: {}, 7: {}, paquets: {} } : o.memoire;
  if (memoire !== null) await p.addInitScript(function (m) { try { if (localStorage.getItem('france-progres') === null) localStorage.setItem('france-progres', typeof m === 'string' ? m : JSON.stringify(m)); } catch (e) { /* rien */ } }, memoire);
  if (o.init) await p.addInitScript(o.init);
  if (o.sansPolice) await p.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (o.sansPaquet) await p.route('**/cartes/paquet.js', function (r) { r.abort(); });
  if (o.sansCq) {
    // un navigateur d'avant les container queries : la feuille de style arrive sans cqw / cqh / container-type / aspect-ratio, et CSS.supports le dit
    await p.route('**/jeu-france/style.css', async function (r) {
      var rep = await r.fetch(), css = await rep.text();
      css = css.replace(/(\d)cq([wh])/g, '$1zz$2').replace(/container-type/g, '-x-container-type').replace(/(^|[^-\w])aspect-ratio\s*:/g, '$1-x-aspect-ratio:').replace(/@supports not \(-x-aspect-ratio: 1\)/g, '@supports (display: block)');
      await r.fulfill({ response: rep, body: css });
    });
    await p.addInitScript(function () { var vrai = CSS.supports.bind(CSS); CSS.supports = function (a, b) { var t = String(a) + ' ' + String(b || ''); return /cq[wh]|aspect-ratio|container/.test(t) ? false : vrai.apply(null, arguments); }; });
  }
  await p.goto(URL); await p.waitForTimeout(700);
  return { ctx: ctx, p: p, nom: nom };
}

async function etat(p) { return p.evaluate(function () { return window.JeuFrance.etat(); }); }
async function taper(p, sel) { try { await p.locator(sel).tap({ timeout: 8000 }); } catch (err) { throw new Error('impossible de toucher ' + sel + ' (' + String(err.message).split('\n')[0] + ')'); } }
async function attendre(p, phases, max) { var t = Date.now(); for (;;) { var e = await etat(p); if (phases.indexOf(e.phase) > -1) return e; if (Date.now() - t > (max || 15000)) return e; await p.waitForTimeout(80); } }

// où toucher pour désigner « id » : sur la carte ou sur un bouton ; contrôle au passage que la cible est touchable
async function viser(p, e, id, ou) {
  if (e.carte) {
    var q = await p.evaluate(function (i) { return window.JeuFrance.viser(i); }, id), vp = p.viewportSize();
    if (!q || q.x < 0 || q.y < 0 || q.x > vp.width || q.y > vp.height) { souci(ou + ' : cible hors écran : ' + id); return null; }
    var dessus = await p.evaluate(function (c) { var el = document.elementFromPoint(c.x, c.y); return !!(el && el.closest('#carte')); }, q);
    if (!dessus) souci(ou + ' : cible cachée par autre chose : ' + id);
    return q;
  }
  var b = await p.locator('#choix [data-id="' + id + '"]').boundingBox();
  if (!b) { souci(ou + ' : bouton introuvable : ' + id); return null; }
  return { x: b.x + b.width / 2, y: b.y + b.height / 2 };
}
async function toucher(p, e, id, ou) { var q = await viser(p, e, id, ou); if (q) await p.touchscreen.tap(q.x, q.y); }

// ---------- contrôles d'un écran ----------
async function verifierEcran(p, ou) {
  var r = await p.evaluate(function (MIN) {
    var d = document.documentElement, W = window.innerWidth, H = window.innerHeight, o = { large: d.scrollWidth - W, haut: d.scrollHeight - H, dehors: [], coupes: [], petits: [], noms: [], proches: [], zoom: window.visualViewport ? window.visualViewport.scale : 1 };
    function vu(e) { return !e.hidden && e.getClientRects().length && getComputedStyle(e).visibility !== 'hidden'; }
    function nom(e) { return (e.id || e.dataset.id || e.className || e.tagName) + ''; }
    // rien hors de l'écran
    Array.prototype.forEach.call(document.querySelectorAll('#barre > *, #panneau > *, #choix button, .cadre, .carton, .carton *, #carnet, #carnet button, .titre, .age, .tampon'), function (e) {
      if (!vu(e)) return; var b = e.getBoundingClientRect();
      var dansDefilant = e.closest('#carnet, .carton') && e !== e.closest('#carnet, .carton');
      if (b.right > W + 1 || b.left < -1 || (!dansDefilant && (b.bottom > H + 1 || b.top < -1))) o.dehors.push(nom(e) + ' ' + Math.round(b.left) + ',' + Math.round(b.top) + '..' + Math.round(b.right) + ',' + Math.round(b.bottom));
    });
    // rien ne sort du panneau, et il ne défile pas
    var pn = document.getElementById('panneau');
    if (vu(pn)) {
      var pan = pn.getBoundingClientRect();
      Array.prototype.forEach.call(document.querySelectorAll('#choix button, #vignette, #aide, #consigne, #intro, #pret, #suite'), function (e) {
        if (!vu(e)) return; var b = e.getBoundingClientRect();
        if (b.right > pan.right + 1 || b.left < pan.left - 1 || b.bottom > pan.bottom + 1 || b.top < pan.top - 1) o.dehors.push(nom(e) + ' sort du panneau');
      });
      o.panneau = pn.scrollHeight - pn.clientHeight;
    } else o.panneau = 0;
    ['carnet', 'bravo'].forEach(function (id) { var e = document.getElementById(id); if (vu(e) && e.scrollHeight - e.clientHeight > 2) o.dehors.push('#' + id + ' doit défiler de ' + (e.scrollHeight - e.clientHeight) + ' px'); });
    // pas de texte coupé
    Array.prototype.forEach.call(document.querySelectorAll('button, a, p, h1, h2, b, #choix button, .ruban'), function (e) {
      if (!vu(e) || e.closest('svg') || e.closest('#confettis')) return;
      if (e.scrollWidth > e.clientWidth + 1 && getComputedStyle(e).display !== 'inline') o.coupes.push(nom(e) + ' (' + e.scrollWidth + ' > ' + e.clientWidth + ')');
    });
    // les boutons : assez grands pour un doigt
    Array.prototype.forEach.call(document.querySelectorAll('#barre button, #barre a, .age, .tampon:not(:disabled), #changer, #choix button, #pret, #suite, .carton button, .carton a'), function (e) {
      if (!vu(e)) return; var b = e.getBoundingClientRect();
      if (b.width < MIN - 0.5 || b.height < MIN - 0.5) o.petits.push(nom(e) + ' ' + Math.round(b.width) + 'x' + Math.round(b.height));
    });
    // la carte : assez grande, ses étiquettes dans le cadre
    var cadre = document.getElementById('cadre'), enJeu = document.body.dataset.ecran === 'jeu' && document.body.dataset.mode !== 'sans' && vu(cadre);
    o.carte = 999;
    if (enJeu) {
      var c = cadre.getBoundingClientRect(), boite = document.getElementById('carteBoite').getBoundingClientRect(); o.carte = Math.round(Math.min(c.width, c.height));
      if (document.body.dataset.mode === 'monde') o.carte = Math.round(Math.min(c.width, c.height * 1.3));   // la carte du monde est deux fois plus large que haute
      o.ratio = c.width / c.height; o.voulu = parseFloat(cadre.style.getPropertyValue('--ratio')) || 1.096;
      if (c.right > boite.right + 1 || c.bottom > boite.bottom + 1 || c.left < boite.left - 1 || c.top < boite.top - 1) o.dehors.push('la carte sort de sa boîte');
      o.vide = Math.round(Math.min(boite.width - c.width, boite.height - c.height));
      Array.prototype.forEach.call(document.querySelectorAll('#carte text'), function (t) {
        if (getComputedStyle(t).display === 'none') return; var b = t.getBoundingClientRect(); if (!b.width) return;
        if (b.left < c.left + 2 || b.right > c.right - 2 || b.top < c.top + 2 || b.bottom > c.bottom - 2) o.noms.push(t.textContent + ' sort du cadre');
      });
    }
    var v = document.getElementById('vitrine'); if (vu(v)) { var cv = v.parentNode.getBoundingClientRect(); o.carte = Math.round(Math.min(cv.width, cv.height)); o.ratio = cv.width / cv.height; o.voulu = 1.096; }
    // les cibles ponctuelles de la question : à 44 px au moins l'une de l'autre
    var e = window.JeuFrance.etat();
    if (enJeu && e.carte && (e.phase === 'quiz')) {
      var pts = e.cibles.filter(function (id) { return /^(ville|lieu|bouche):/.test(id); }).map(function (id) { var q = window.JeuFrance.viser(id); return { id: id, x: q.x, y: q.y }; });
      // sur tablette : 44 px ; sur un téléphone (carte de 350 px de large), la géographie ne laisse pas mieux que 32 px entre deux trésors voisins
      var ecart = Math.min(W, H) >= 700 ? MIN : 32;
      pts.forEach(function (a, i) { pts.slice(i + 1).forEach(function (b) { var dist = Math.hypot(a.x - b.x, a.y - b.y); if (dist < ecart) o.proches.push(a.id + ' et ' + b.id + ' à ' + Math.round(dist) + ' px'); }); });
    }
    return o;
  }, MIN_DOIGT);
  if (r.large > 0) souci(ou + ' : débordement horizontal de ' + r.large + ' px');
  if (r.haut > 0) souci(ou + ' : débordement vertical de ' + r.haut + ' px');
  if (r.zoom !== 1) souci(ou + ' : la page est zoomée (' + r.zoom + ')');
  if (r.dehors.length) souci(ou + ' : hors écran : ' + r.dehors.join(' ; '));
  if (r.coupes.length) souci(ou + ' : texte coupé : ' + r.coupes.join(' ; '));
  if (r.petits.length) souci(ou + ' : trop petit pour un doigt : ' + r.petits.join(' ; '));
  if (r.noms.length) souci(ou + ' : étiquettes : ' + r.noms.join(' ; '));
  if (r.proches.length) souci(ou + ' : cibles trop proches : ' + r.proches.join(' ; '));
  if (r.carte < 250) souci(ou + ' : la carte ne fait plus que ' + r.carte + ' px');
  if (r.ratio && Math.abs(r.ratio - r.voulu) > 0.03) souci(ou + ' : la carte est déformée (' + r.ratio.toFixed(3) + ' au lieu de ' + r.voulu + ')');
  if (r.vide !== undefined && r.vide > 3) souci(ou + ' : la carte ne remplit pas sa boîte (reste ' + r.vide + ' px)');
  if (r.panneau > 2) souci(ou + ' : le panneau doit défiler de ' + r.panneau + ' px');
  return r;
}

// ---------- jouer une étape jusqu'au tampon ----------
// o : { erreur (true par défaut : une faute volontaire à la deuxième question), captures (préfixe ou ''), verifier (true par défaut) }
async function jouerEtape(p, age, i, nom, o) {
  o = o || {};
  var erreur = o.erreur !== false, verifier = o.verifier !== false, cap = DOSSIER && o.captures ? o.captures + '-' + age + 'ans-etape' + (i + 1 < 10 ? '0' : '') + (i + 1) : '';
  await taper(p, '.tampon[data-i="' + i + '"]');
  await p.waitForTimeout(450);
  var e = await etat(p), ou = nom + ' ' + age + ' ans étape ' + (i + 1), erreurFaite = false, tours = 0, vues = {}, prise = false, derniere = '';
  if (verifier) await verifierEcran(p, ou + ' (début)');
  if (cap && e.phase === 'observe') await capture(p, cap + '-observer');
  while (tours++ < 500) {
    e = await etat(p);
    if (e.phase === 'fin') break;
    if (e.phase === 'observe') { await taper(p, '#pret'); await p.waitForTimeout(400); continue; }
    if (e.phase === 'lu') { await taper(p, '#suite'); await p.waitForTimeout(400); continue; }
    if (e.phase === 'demo' || e.phase === 'anim') { await p.waitForTimeout(150); continue; }
    if (e.phase === 'quiz') {
      // une question vient d'arriver : le jeu ignore les touchers pendant un court instant (double toucher), on attend comme un enfant
      if (derniere !== e.question + '/' + e.reste) { derniere = e.question + '/' + e.reste; await p.waitForTimeout(380); }
      if (!vues[e.question]) { vues[e.question] = 1; if (verifier) await verifierEcran(p, ou + ' question ' + e.question); }
      if (cap && !prise) { prise = true; await capture(p, cap + '-question'); }
      // une erreur volontaire, à la deuxième question : l'aide doit expliquer et l'étoile ne doit pas être gagnée
      if (erreur && !erreurFaite && Object.keys(vues).length === 2) {
        erreurFaite = true;
        var faux = e.cibles.filter(function (c) { return c !== e.bon; })[0], avant = e.reussies;
        await toucher(p, e, faux, ou); await p.waitForTimeout(450);
        var e2 = await etat(p), aide = await p.evaluate(function () { var a = document.getElementById('aide'); return { vue: !a.hidden && a.className === 'aide', texte: a.textContent }; });
        if (e2.phase !== 'aide' || !aide.vue) souci(ou + ' : pas d’aide après une erreur (' + e.question + ')');
        else if (aide.texte.length < 30 || /essaie encore/i.test(aide.texte)) souci(ou + ' : l’aide n’explique rien (' + e.question + ') : « ' + aide.texte + ' »');
        if (e2.reussies !== avant) souci(ou + ' : une erreur a compté comme une réussite');
        var montre = await p.evaluate(function () { return document.querySelectorAll('#carte .aide, #choix .aide, #dessus .halo, #carte .halo').length; });
        if (!montre) souci(ou + ' : après l’erreur, rien ne montre la bonne réponse (' + e.question + ')');
        if (cap) await capture(p, cap + '-aide');
        if (verifier) await verifierEcran(p, ou + ' aide ' + e.question);
        await toucher(p, e2, e2.bon, ou); await p.waitForTimeout(200);
        var e3 = await etat(p);
        if (e3.reussies !== avant) souci(ou + ' : réussir après l’aide a compté comme une réussite du premier coup');
        continue;
      }
      await toucher(p, e, e.bon, ou); await p.waitForTimeout(200);
      if (verifier && Object.keys(vues).length === 1) { await p.waitForTimeout(250); await verifierEcran(p, ou + ' bonne réponse ' + e.question); if (cap) await capture(p, cap + '-juste'); }
      continue;
    }
    if (e.phase === 'aide') { await toucher(p, e, e.bon, ou); await p.waitForTimeout(200); continue; }
    await p.waitForTimeout(150);
  }
  e = await etat(p);
  if (e.phase !== 'fin') { souci(ou + ' : étape non terminée (' + JSON.stringify(e) + ')'); return false; }
  if (erreur && !erreurFaite) souci(ou + ' : aucune erreur volontaire n’a pu être faite');
  await p.waitForTimeout(900);
  if (verifier) await verifierEcran(p, ou + ' bravo');
  if (cap) await capture(p, cap + '-bravo');
  ok(ou + ' (' + tours + ' tours)');
  return true;
}
async function auCarnet(p) { await taper(p, '#bravoCarnet'); await p.waitForTimeout(450); }

// ---------- 1. tout le jeu à une taille ----------
async function toutJouer(nav, taille, o) {
  o = o || {};
  var nom = (o.prefixe || '') + nomTaille(taille), s = await ouvrir(nav, { taille: taille, nom: nom, sansPolice: o.sansPolice, sansCq: o.sansCq }), p = s.p;
  if (o.sansPolice) { var police = await p.evaluate(function () { return Array.prototype.some.call(Array.from(document.fonts), function (f) { return /Baloo/.test(f.family) && f.status === 'loaded'; }); }); if (police) souci(nom + ' : la police Baloo 2 est là alors qu’elle devait manquer'); }
  await verifierEcran(p, nom + ' accueil'); await capture(p, nom + '-accueil');
  for (var a = 0; a < 2; a++) {
    var age = a ? '7' : '4';
    await taper(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(450);
    var n = await p.locator('.tampon').count(), fermees = await p.locator('.tampon:disabled').count();
    if (fermees) souci(nom + ' ' + age + ' ans : au départ, ' + fermees + ' étapes fermées sur ' + n);
    await verifierEcran(p, nom + ' carnet ' + age); await capture(p, nom + '-' + age + 'ans-carnet-debut');
    for (var i = 0; i < n; i++) { if (!(await jouerEtape(p, age, i, nom, { captures: nom }))) { await p.goto(URL); await p.waitForTimeout(500); await taper(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(450); continue; } await auCarnet(p); }
    await verifierEcran(p, nom + ' carnet ' + age + ' (fin)'); await capture(p, nom + '-' + age + 'ans-carnet-fin');
    var faites = await p.locator('.tampon.fait').count();
    if (faites !== n) souci(nom + ' ' + age + ' ans : ' + faites + ' tampons sur ' + n);
    var memo = await p.evaluate(function (ag) { var m = JSON.parse(localStorage.getItem('france-progres')), al = JSON.parse(localStorage.getItem('cartes-album-' + ag) || '{}'); return { faites: Object.keys(m[ag]).length, paquets: al.paquets || 0 }; }, age);
    if (memo.faites !== n) souci(nom + ' ' + age + ' ans : progression gardée ' + memo.faites + '/' + n);
    if (memo.paquets !== n) souci(nom + ' ' + age + ' ans : ' + memo.paquets + ' paquets donnés pour ' + n + ' étapes');
    // rejouer une étape déjà gagnée ne redonne pas de paquet
    await jouerEtape(p, age, 0, nom + ' (rejouée)', { erreur: false, verifier: false }); await auCarnet(p);
    var apres = await p.evaluate(function (ag) { return (JSON.parse(localStorage.getItem('cartes-album-' + ag) || '{}')).paquets || 0; }, age);
    if (apres !== n) souci(nom + ' ' + age + ' ans : rejouer a redonné un paquet (' + apres + ')');
    await p.reload(); await p.waitForTimeout(600);
    await taper(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(450);
    if (await p.locator('.tampon.fait').count() !== n) souci(nom + ' ' + age + ' ans : progression perdue après rechargement');
    await taper(p, '#changer'); await p.waitForTimeout(450);
  }
  await s.ctx.close();
}

// ---------- 2. le repli sans cqw / cqh / aspect-ratio : la carte doit avoir la même taille qu'avec ----------
var TOUT_OUVERT = { son: false, 4: { a1: 1, a2: 1, a3: 1, a4: 1, a5: 1, a6: 1, a7: 1, a8: 1 }, 7: { b1: 1, b2: 1, b3: 1, b4: 1, b5: 1, b6: 1, b7: 1, b8: 1, b9: 1, b10: 1, b11: 1 }, paquets: {} };
async function repli(nav, taille) {
  var nom = 'repli-sans-cq-' + nomTaille(taille), tailles = {};
  for (var k = 0; k < 2; k++) {
    var s = await ouvrir(nav, { taille: taille, nom: nom + (k ? '' : ' (témoin)'), sansCq: !!k, memoire: TOUT_OUVERT }), p = s.p, mesures = [];
    if (k) {
      var etatCss = await p.evaluate(function () { return { cq: CSS.supports('width', '1cqw'), classe: document.documentElement.className, largeur: getComputedStyle(document.querySelector('.cadre')).width }; });
      if (etatCss.cq || !/sans-cq/.test(etatCss.classe)) souci(nom + ' : l’absence de cqw n’est pas simulée (' + JSON.stringify(etatCss) + ')');
    }
    async function mesurer(quoi, sel) {
      var r = await verifierEcran(p, nom + (k ? ' ' : ' (témoin) ') + quoi);
      var b = await p.evaluate(function (q) { var c = document.querySelector(q).getBoundingClientRect(); return [Math.round(c.width), Math.round(c.height)]; }, sel);
      mesures.push(quoi + ' ' + b.join('x')); tailles[quoi] = tailles[quoi] || []; tailles[quoi][k] = b;
      if (k) await capture(p, nom + '-' + quoi);
      return r;
    }
    await mesurer('accueil', '#accueil .cadre');
    await taper(p, '.age[data-age="7"]'); await p.waitForTimeout(450);
    await verifierEcran(p, nom + ' carnet'); if (k) await capture(p, nom + '-carnet');
    await taper(p, '.tampon[data-i="1"]'); await p.waitForTimeout(500);
    await mesurer('observer-villes', '#cadre');
    await taper(p, '#pret'); await p.waitForTimeout(450);
    await mesurer('question-villes', '#cadre');
    var e = await etat(p); await toucher(p, e, e.cibles.filter(function (c) { return c !== e.bon; })[0], nom); await p.waitForTimeout(450);
    await mesurer('aide-villes', '#cadre');
    await taper(p, '#versCarnet'); await p.waitForTimeout(450);
    await taper(p, '.tampon[data-i="9"]'); await p.waitForTimeout(500);
    await mesurer('outre-mer', '#cadre');
    await taper(p, '#versCarnet'); await p.waitForTimeout(450);
    // et une étape entière, jusqu'au carton
    await jouerEtape(p, '7', 5, nom + (k ? '' : ' (témoin)'), { captures: k ? nom : '' });
    await s.ctx.close();
    if (k) ok(nom + ' : ' + mesures.join(', '));
  }
  Object.keys(tailles).forEach(function (q) { var a = tailles[q][0], b = tailles[q][1]; if (Math.abs(a[0] - b[0]) > 2 || Math.abs(a[1] - b[1]) > 2) souci(nom + ' : ' + q + ' : la carte fait ' + b.join('x') + ' sans cqw, ' + a.join('x') + ' avec'); });
}

// ---------- 3. cas limites ----------
async function doubleToucher(nav) {
  var nom = 'double toucher', s = await ouvrir(nav, { nom: nom, memoire: TOUT_OUVERT }), p = s.p;
  async function deuxFois(x, y) { await p.touchscreen.tap(x, y); await p.touchscreen.tap(x, y); }
  async function centre(sel) { var b = await p.locator(sel).boundingBox(); return [b.x + b.width / 2, b.y + b.height / 2]; }
  // sur un âge : on arrive au carnet, aucune étape ne s'ouvre
  var c = await centre('.age[data-age="7"]'); await deuxFois(c[0], c[1]); await p.waitForTimeout(500);
  var e = await etat(p); if (e.phase !== 'carnet') souci(nom + ' sur « 7 ans » : on n’est pas au carnet (' + e.phase + ')'); else ok(nom + ' sur un âge : on reste au carnet');
  // sur chaque tampon : l'étape s'ouvre, et le deuxième toucher ne répond à rien
  for (var i = 0; i < 11; i++) {
    c = await centre('.tampon[data-i="' + i + '"]'); await deuxFois(c[0], c[1]); await p.waitForTimeout(600);
    e = await etat(p);
    var aide = await p.evaluate(function () { var a = document.getElementById('aide'); return !a.hidden && (a.className === 'aide' || a.className === 'bien'); });
    if ((e.phase !== 'observe' && e.phase !== 'quiz') || e.reussies || aide) souci(nom + ' sur le tampon ' + (i + 1) + ' : le deuxième toucher a répondu (' + e.phase + ', ' + e.reussies + ' réussie)');
    if (e.phase === 'observe') {       // « C'est parti ! » touché deux fois : la première question n'est pas répondue
      c = await centre('#pret'); await deuxFois(c[0], c[1]); await p.waitForTimeout(500); e = await etat(p);
      aide = await p.evaluate(function () { var a = document.getElementById('aide'); return !a.hidden && (a.className === 'aide' || a.className === 'bien'); });
      if (e.phase !== 'quiz' || e.reussies || aide) souci(nom + ' sur « C’est parti ! », étape ' + (i + 1) + ' : une réponse est partie (' + e.phase + ')');
    }
    await taper(p, '#versCarnet'); await p.waitForTimeout(450);
  }
  ok(nom + ' sur les 11 tampons et sur « C’est parti ! » : aucune réponse involontaire');
  // sur une bonne réponse : comptée une seule fois ; sur « Suivant » : une seule question passe
  await taper(p, '.tampon[data-i="1"]'); await p.waitForTimeout(450); await taper(p, '#pret'); await p.waitForTimeout(450);
  e = await etat(p); var q = await viser(p, e, e.bon, nom); await deuxFois(q.x, q.y); await p.waitForTimeout(400);
  var e2 = await attendre(p, ['lu']);
  if (e2.reussies !== 1 || e2.question !== e.question) souci(nom + ' sur la bonne réponse : ' + JSON.stringify(e2));
  c = await centre('#suite'); await deuxFois(c[0], c[1]); await p.waitForTimeout(500);
  var e3 = await etat(p);
  if (e3.phase !== 'quiz' || e3.reussies !== 1 || e3.reste !== e2.reste - 1) souci(nom + ' sur « Suivant » : ' + JSON.stringify(e3)); else ok(nom + ' sur une bonne réponse puis sur « Suivant » : une seule question passe');
  // sur une mauvaise réponse : une seule aide, pas de réussite
  q = await viser(p, e3, e3.cibles.filter(function (x) { return x !== e3.bon; })[0], nom); await deuxFois(q.x, q.y); await p.waitForTimeout(500);
  var e4 = await etat(p); if (e4.phase !== 'aide' || e4.reussies !== 1) souci(nom + ' sur une mauvaise réponse : ' + JSON.stringify(e4)); else ok(nom + ' sur une mauvaise réponse : l’aide, rien de plus');
  // sur « étape suivante » du carton : l'étape suivante s'ouvre, sans réponse
  await taper(p, '#versCarnet'); await p.waitForTimeout(450);
  await jouerEtape(p, '7', 0, nom, { erreur: false, verifier: false });
  c = await centre('#bravoSuite'); await deuxFois(c[0], c[1]); await p.waitForTimeout(600);
  e = await etat(p); if (e.etape !== 'b2' || e.phase !== 'observe') souci(nom + ' sur « Étape suivante » : ' + JSON.stringify(e)); else ok(nom + ' sur « Étape suivante » : l’étape 2 s’ouvre, intacte');
  // à 4 ans, sur les images
  await taper(p, '#versCarnet'); await p.waitForTimeout(450); await taper(p, '#changer'); await p.waitForTimeout(450); await taper(p, '.age[data-age="4"]'); await p.waitForTimeout(450);
  for (i = 0; i < 8; i++) {
    c = await centre('.tampon[data-i="' + i + '"]'); await deuxFois(c[0], c[1]); await p.waitForTimeout(700);
    e = await etat(p); aide = await p.evaluate(function () { var a = document.getElementById('aide'); return !a.hidden; });
    if ((e.phase !== 'quiz' && e.phase !== 'demo') || e.reussies || aide) souci(nom + ' sur le tampon ' + (i + 1) + ' (4 ans) : le deuxième toucher a répondu (' + e.phase + ')');
    await taper(p, '#versCarnet'); await p.waitForTimeout(450);
  }
  ok(nom + ' sur les 8 tampons des 4 ans : aucune réponse involontaire');
  await s.ctx.close();
}

async function deuxDoigts(nav) {
  var nom = 'deux doigts', s = await ouvrir(nav, { nom: nom, memoire: TOUT_OUVERT }), p = s.p, cdp = await s.ctx.newCDPSession(p);
  await taper(p, '.age[data-age="7"]'); await p.waitForTimeout(450); await taper(p, '.tampon[data-i="1"]'); await p.waitForTimeout(450); await taper(p, '#pret'); await p.waitForTimeout(500);
  var e = await etat(p), a = await viser(p, e, e.bon, nom), b = await viser(p, e, e.cibles.filter(function (x) { return x !== e.bon; })[0], nom);
  // deux doigts posés en même temps, sur la bonne et sur une mauvaise réponse
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 0 }, { x: b.x, y: b.y, id: 1 }] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await p.waitForTimeout(500);
  var e2 = await etat(p);
  if (e2.reussies > 1) souci(nom + ' : deux réponses comptées'); else ok(nom + ' en même temps sur deux villes : ' + (e2.phase === 'quiz' ? 'aucune réponse' : 'une seule réponse (' + e2.phase + ')') + ', rien de cassé');
  // pincement sur la carte : la page ne doit pas zoomer
  await taper(p, '#versCarnet'); await p.waitForTimeout(450); await taper(p, '.tampon[data-i="3"]'); await p.waitForTimeout(450); await taper(p, '#pret'); await p.waitForTimeout(500);
  var c = await p.locator('#cadre').boundingBox(), cx = c.x + c.width / 2, cy = c.y + c.height / 2;
  for (var sens = 0; sens < 2; sens++) {
    var d0 = sens ? 160 : 30, d1 = sens ? 30 : 160;
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: cx - d0, y: cy, id: 0 }, { x: cx + d0, y: cy, id: 1 }] });
    for (var k = 1; k <= 8; k++) { var d = d0 + (d1 - d0) * k / 8; await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: cx - d, y: cy, id: 0 }, { x: cx + d, y: cy, id: 1 }] }); await p.waitForTimeout(20); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await p.waitForTimeout(300);
  }
  var z = await p.evaluate(function () { return { zoom: window.visualViewport ? window.visualViewport.scale : 1, x: window.scrollX, y: window.scrollY, large: document.documentElement.scrollWidth - window.innerWidth }; });
  e2 = await etat(p);
  if (z.zoom !== 1 || z.x || z.y || z.large > 0) souci(nom + ' : le pincement a zoomé ou déplacé la page ' + JSON.stringify(z)); else ok(nom + ' : pincement et écartement sur la carte, la page ne bouge pas (zoom ' + z.zoom + ')');
  if (e2.reussies) souci(nom + ' : le pincement a compté comme une réponse');
  await verifierEcran(p, nom + ' après le pincement');
  // la partie continue normalement
  await taper(p, '#versCarnet'); await p.waitForTimeout(450);
  await jouerEtape(p, '7', 3, nom + ' puis', { verifier: false });
  await s.ctx.close();
}

async function sauvegardes(nav) {
  var MAUVAISES = ['{', 'null', '[]', '"abc"', '12', 'true', '{"4":"x","7":5}', '{"4":[],"7":null,"son":"oui"}', '{"4":{"a1":"oui","zz":{"x":1},"__proto__":1},"7":{"b1":1,"b2":0},"son":0,"paquets":7}', '{"son":false}', '{"4":{"a1":1},"7":{"b1":1,"b2":1}', ''];
  for (var i = 0; i < MAUVAISES.length; i++) {
    var nom = 'sauvegarde abîmée ' + JSON.stringify(MAUVAISES[i]), s = await ouvrir(nav, { nom: nom, memoire: MAUVAISES[i] }), p = s.p;
    await p.evaluate(function () { var s = document.getElementById('son'); if (s.getAttribute('aria-pressed') !== 'true') s.click(); });   // on coupe le son pour aller vite
    await p.waitForTimeout(400);
    for (var a = 0; a < 2; a++) {
      var age = a ? '7' : '4';
      await taper(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(450);
      var n = await p.locator('.tampon').count(), ouvertes = await p.locator('.tampon:not(:disabled)').count();
      if (!ouvertes) souci(nom + ' : aucune étape ouverte à ' + age + ' ans');
      if (!(await jouerEtape(p, age, 0, nom, { erreur: false, verifier: false }))) break;
      await auCarnet(p);
      var m = await p.evaluate(function () { try { return JSON.parse(localStorage.getItem('france-progres')); } catch (e) { return 'illisible'; } });
      var sain = m && typeof m === 'object' && !Array.isArray(m) && typeof m.son === 'boolean' && m[4] && m[7] && typeof m[4] === 'object' && typeof m[7] === 'object' && m[age][a ? 'b1' : 'a1'] === 1 &&
        Object.keys(m[4]).concat(Object.keys(m[7])).every(function (k) { return /^[ab]\d+$/.test(k); }) && Object.keys(m[4]).length <= 8 && Object.keys(m[7]).length <= 11;
      if (!sain) souci(nom + ' : après une étape, la sauvegarde n’est pas saine : ' + JSON.stringify(m));
      if (await p.locator('.tampon.fait').count() < 1 || n < 8) souci(nom + ' : carnet incohérent à ' + age + ' ans');
      await taper(p, '#changer'); await p.waitForTimeout(450);
    }
    await s.ctx.close();
  }
  ok(MAUVAISES.length + ' sauvegardes abîmées : le jeu démarre, une étape se gagne à chaque âge, la sauvegarde est réparée');
}

async function sansStockage(nav) {
  var FACONS = [
    ['localStorage qui lève une exception à la lecture de la propriété', function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); }],
    ['getItem et setItem qui lèvent une exception', function () { Storage.prototype.getItem = function () { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; }],
    ['setItem seul qui lève une exception (stockage plein)', function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; }]
  ];
  for (var i = 0; i < FACONS.length; i++) {
    var nom = FACONS[i][0], s = await ouvrir(nav, { nom: nom, memoire: null, init: FACONS[i][1] }), p = s.p;
    await p.evaluate(function () { var s = document.getElementById('son'); if (s.getAttribute('aria-pressed') !== 'true') s.click(); });
    await taper(p, '.age[data-age="4"]'); await p.waitForTimeout(450);
    await jouerEtape(p, '4', 0, nom, { verifier: false });
    if (await p.locator('#paquet:not([hidden])').count()) souci(nom + ' : un paquet est annoncé alors que rien ne peut être gardé');
    await taper(p, '#bravoSuite'); await p.waitForTimeout(600);
    var e = await etat(p); if (e.etape !== 'a2') souci(nom + ' : l’étape suivante ne s’ouvre pas'); else ok(nom + ' : on joue quand même, l’étape suivante s’ouvre, aucun paquet annoncé');
    await s.ctx.close();
  }
}

async function rechargement(nav) {
  var nom = 'rechargement et retour arrière', s = await ouvrir(nav, { nom: nom }), p = s.p;
  await taper(p, '.age[data-age="7"]'); await p.waitForTimeout(450);
  await jouerEtape(p, '7', 0, nom, { erreur: false, verifier: false }); await taper(p, '#bravoSuite'); await p.waitForTimeout(500);
  await taper(p, '#pret'); await p.waitForTimeout(450);
  var e = await etat(p); await toucher(p, e, e.bon, nom); await p.waitForTimeout(300);        // au milieu de l'étape 2…
  await p.reload(); await p.waitForTimeout(700);                                                  // … on recharge
  e = await etat(p); if (e.phase !== 'accueil') souci(nom + ' : après rechargement, phase ' + e.phase);
  await verifierEcran(p, nom + ' accueil après rechargement');
  await taper(p, '.age[data-age="7"]'); await p.waitForTimeout(450);
  var faites = await p.locator('.tampon.fait').count(), ouvertes = await p.locator('.tampon:not(:disabled)').count();
  if (faites !== 1 || ouvertes !== await p.locator('.tampon').count()) souci(nom + ' : après rechargement en cours d’étape, ' + faites + ' tampon(s), ' + ouvertes + ' étape(s) ouverte(s)'); else ok('rechargement au milieu de l’étape 2 : retour à l’accueil, le tampon 1 est gardé, l’étape 2 est à refaire');
  // retour arrière du navigateur au milieu d'une étape, puis « suivant » : le jeu repart proprement
  await taper(p, '.tampon[data-i="1"]'); await p.waitForTimeout(450); await taper(p, '#pret'); await p.waitForTimeout(450);
  await p.goto('about:blank'); await p.goBack(); await p.waitForTimeout(800);
  e = await etat(p).catch(function () { return null; });
  if (!e) souci(nom + ' : après retour arrière, le jeu ne répond plus');
  else {
    if (e.phase === 'accueil') { await taper(p, '.age[data-age="7"]'); await p.waitForTimeout(450); }
    else if (e.phase !== 'carnet') { await taper(p, '#versCarnet'); await p.waitForTimeout(450); }
    if (await p.locator('.tampon.fait').count() !== 1) souci(nom + ' : tampon perdu après un aller-retour');
    await jouerEtape(p, '7', 1, nom, { verifier: false });
    ok('aller ailleurs puis revenir en arrière en cours d’étape : le jeu repart, l’étape se rejoue jusqu’au bout');
  }
  // le lien de retour mène bien à ../jeux/
  var lien = await p.evaluate(function () { return document.getElementById('retour').getAttribute('href'); });
  if (lien !== '../jeux/') souci(nom + ' : le lien de retour est ' + lien);
  await s.ctx.close();
}

async function sonEtVoix(nav) {
  // 1. son remis : les sons et la voix ne cassent rien (Chromium sans tête n'a pas de voix : c'est le cas « synthèse présente, aucune voix »)
  var nom = 'son allumé, aucune voix installée', s = await ouvrir(nav, { nom: nom, memoire: { son: true, 4: {}, 7: {}, paquets: {} } }), p = s.p;
  var voix = await p.evaluate(function () { return { synthese: !!window.speechSynthesis, voix: window.speechSynthesis ? window.speechSynthesis.getVoices().length : -1 }; });
  await taper(p, '.age[data-age="4"]'); await p.waitForTimeout(450);
  await jouerEtape(p, '4', 0, nom + ' ' + JSON.stringify(voix)); await auCarnet(p);
  await jouerEtape(p, '4', 1, nom); await taper(p, '#bravoSuite'); await p.waitForTimeout(600);
  // couper puis remettre le son en pleine étape
  await taper(p, '#son'); await p.waitForTimeout(400);
  var coupe = await p.evaluate(function () { return document.getElementById('son').getAttribute('aria-pressed') + '/' + JSON.parse(localStorage.getItem('france-progres')).son; });
  if (coupe !== 'true/false') souci(nom + ' : le bouton du son ne coupe pas (' + coupe + ')');
  await taper(p, '#son'); await p.waitForTimeout(400);
  coupe = await p.evaluate(function () { return document.getElementById('son').getAttribute('aria-pressed') + '/' + JSON.parse(localStorage.getItem('france-progres')).son; });
  if (coupe !== 'false/true') souci(nom + ' : le bouton du son ne remet pas le son (' + coupe + ')'); else ok('bouton du son : coupe, remet, et le choix est gardé');
  await taper(p, '#redire'); await p.waitForTimeout(300);
  await s.ctx.close();
  // 2. pas de synthèse vocale du tout, à 4 ans : le jeu se joue, la consigne reste écrite et illustrée, le bouton « écouter » disparaît
  var CAS = [
    ['speechSynthesis absent', function () { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); try { delete window.SpeechSynthesisUtterance; } catch (e) { /* rien */ } window.SpeechSynthesisUtterance = undefined; }],
    ['speechSynthesis qui lève des exceptions', function () { Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { throw new Error('pas de voix'); }, speak: function () { throw new Error('muet'); }, cancel: function () { throw new Error('muet'); } }, configurable: true }); }],
    ['AudioContext absent', function () { window.AudioContext = undefined; window.webkitAudioContext = undefined; }]
  ];
  for (var i = 0; i < CAS.length; i++) {
    nom = CAS[i][0] + ' (4 ans, son allumé)'; s = await ouvrir(nav, { nom: nom, memoire: { son: true, 4: { a1: 1, a2: 1, a3: 1, a4: 1, a5: 1, a6: 1, a7: 1 }, 7: {}, paquets: {} }, init: CAS[i][1] }); p = s.p;
    await taper(p, '.age[data-age="4"]'); await p.waitForTimeout(450);
    for (var k = 0; k < 8; k++) {
      await taper(p, '.tampon[data-i="' + k + '"]'); await p.waitForTimeout(500);
      var e = await attendre(p, ['quiz']);
      var vu = await p.evaluate(function () { var c = document.getElementById('consigne'), v = document.getElementById('vignette'), ch = document.getElementById('choix'), r = document.getElementById('redire'); return { consigne: c.textContent.length, image: (!v.hidden && !!v.querySelector('svg')) || (!ch.hidden && !!ch.querySelector('svg')) || document.body.dataset.mode === 'carte', redire: !r.hidden }; });
      if (vu.consigne < 5 || !vu.image) souci(nom + ' étape ' + (k + 1) + ' : sans voix, il ne reste ni consigne écrite ni image (' + JSON.stringify(vu) + ')');
      if (i === 0 && vu.redire) souci(nom + ' : le bouton « écouter » est proposé alors qu’il n’y a pas de voix');
      if (e.phase !== 'quiz') souci(nom + ' étape ' + (k + 1) + ' : la première question n’arrive pas (' + e.phase + ')');
      await taper(p, '#versCarnet'); await p.waitForTimeout(450);
    }
    await jouerEtape(p, '4', 2, nom, { verifier: false }); await auCarnet(p);
    await jouerEtape(p, '4', 5, nom, { verifier: false }); await auCarnet(p);
    await jouerEtape(p, '4', 7, nom, { verifier: false });
    await s.ctx.close();
  }
}

async function sansPaquet(nav) {
  var nom = 'sans cartes/paquet.js', s = await ouvrir(nav, { nom: nom, sansPaquet: true }), p = s.p;
  var present = await p.evaluate(function () { return typeof window.Paquet; }); if (present !== 'undefined') souci(nom + ' : Paquet est là alors que le fichier est bloqué');
  await taper(p, '.age[data-age="4"]'); await p.waitForTimeout(450);
  await jouerEtape(p, '4', 0, nom);
  if (await p.locator('#paquet:not([hidden])').count()) souci(nom + ' : un paquet est annoncé');
  await capture(p, 'sans-paquet-1180x820-bravo');
  await taper(p, '#bravoSuite'); await p.waitForTimeout(600);
  var e = await etat(p); if (e.etape !== 'a2') souci(nom + ' : l’étape suivante ne s’ouvre pas'); else ok(nom + ' : l’étape se gagne, aucun paquet annoncé, la suite s’ouvre');
  await s.ctx.close();
  // avec le fichier : le lien du paquet mène à l'album des cartes du bon âge
  s = await ouvrir(nav, { nom: 'avec paquet.js' }); p = s.p;
  await taper(p, '.age[data-age="7"]'); await p.waitForTimeout(450);
  await jouerEtape(p, '7', 0, 'avec paquet.js', { erreur: false, verifier: false });
  var lien = await p.evaluate(function () { var a = document.getElementById('paquet'); return a.hidden ? '' : a.getAttribute('href'); });
  if (!/\/cartes\/index\.html\?age=7$/.test(lien)) souci('avec paquet.js : le lien du paquet est « ' + lien + ' »'); else ok('avec paquet.js : un paquet est donné (raison france-b1), le lien mène à ' + lien.replace(/^.*\/cartes/, '…/cartes'));
  var recu = await p.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-7')).recus['france-b1']; }); if (recu !== 1) souci('avec paquet.js : la raison france-b1 n’est pas notée');
  await s.ctx.close();
}

// ---------- 4. mouvement réduit, et rien ne tourne au repos ----------
async function repos(nav, calme) {
  var nom = calme ? 'mouvement réduit' : 'repos', s = await ouvrir(nav, { nom: nom, calme: calme, memoire: TOUT_OUVERT }), p = s.p;
  async function rien(ou) {
    await p.waitForTimeout(4300);
    var n = await p.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).map(function (a) { return a.animationName || a.transitionProperty || '?'; }); });
    if (n.length) souci(nom + ' ' + ou + ' : ' + n.length + ' animation(s) tournent encore après 4 s sans rien toucher (' + n.join(', ') + ')'); else ok(nom + ' ' + ou + ' : au repos, rien ne tourne');
  }
  await rien('accueil');
  await taper(p, '.age[data-age="7"]'); await rien('carnet');
  await taper(p, '.tampon[data-i="5"]'); await rien('question');
  var e0 = await etat(p); await toucher(p, e0, e0.cibles.filter(function (c) { return c !== e0.bon; })[0], nom); await rien('aide affichée');
  await taper(p, '#versCarnet'); await p.waitForTimeout(450);
  await jouerEtape(p, '7', 5, nom, { captures: calme ? 'mouvement-reduit-1180x820' : '' }); await rien('carton de fin d’étape'); await auCarnet(p);
  if (calme) {
    var t0 = Date.now(); await jouerEtape(p, '7', 0, nom, { erreur: false, verifier: false }); await auCarnet(p);
    await taper(p, '#changer'); await p.waitForTimeout(450); await taper(p, '.age[data-age="4"]'); await p.waitForTimeout(450);
    await jouerEtape(p, '4', 5, nom); await auCarnet(p);                      // le petit bateau arrive tout de suite à la mer
    await jouerEtape(p, '4', 7, nom); await auCarnet(p);                      // le ballon aussi
    ok(nom + ' : ballon et bateau arrivent sans animation, les étapes se gagnent (' + Math.round((Date.now() - t0) / 1000) + ' s)');
  }
  await s.ctx.close();
}

// ---------- 5. le hasard : d'une partie à l'autre, l'ordre et le contenu changent ----------
async function hasard(nav) {
  var nom = 'hasard', s = await ouvrir(nav, { nom: nom, memoire: TOUT_OUVERT }), p = s.p, FOIS = 6;
  for (var a = 0; a < 2; a++) {
    var age = a ? '7' : '4';
    await taper(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(450);
    var n = await p.locator('.tampon').count();
    for (var i = 0; i < n; i++) {
      var ordres = {}, contenus = {}, reponses = {};
      for (var k = 0; k < FOIS; k++) {
        await taper(p, '.tampon[data-i="' + i + '"]'); await p.waitForTimeout(420);
        var e = await etat(p);
        if (e.phase === 'observe') { await taper(p, '#pret'); await p.waitForTimeout(420); }
        e = await attendre(p, ['quiz'], 8000);
        var boutons = await p.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('#choix button'), function (b) { return b.dataset.id; }).join(','); });
        ordres[e.ordre.join(',')] = 1; contenus[e.ordre.slice().sort().join(',')] = 1; reponses[(e.carte ? e.cibles.slice().sort().join(',') : boutons)] = 1;
        await taper(p, '#versCarnet'); await p.waitForTimeout(420);
      }
      var no = Object.keys(ordres).length, nc = Object.keys(contenus).length, nr = Object.keys(reponses).length;
      // a3 garde exprès son ordre (de plus en plus de villes) : ce sont les villes posées autour de Paris qui changent
      if (no < 2 && nr < 2) souci(nom + ' ' + age + ' ans étape ' + (i + 1) + ' : ' + FOIS + ' parties toutes identiques');
      else ok(nom + ' ' + age + ' ans étape ' + (i + 1) + ' : en ' + FOIS + ' parties, ' + no + ' ordres, ' + nc + ' jeux de questions, ' + nr + ' premières séries de réponses');
    }
    await taper(p, '#changer'); await p.waitForTimeout(450);
  }
  await s.ctx.close();
}

// ---------- 6. l'outre-mer : on peut répondre en touchant la bulle sur la carte du monde ----------
async function bulles(nav, taille) {
  var nom = 'bulles du monde ' + nomTaille(taille), s = await ouvrir(nav, { nom: nom, taille: taille, memoire: TOUT_OUVERT }), p = s.p;
  await taper(p, '.age[data-age="7"]'); await p.waitForTimeout(450); await taper(p, '.tampon[data-i="9"]'); await p.waitForTimeout(500);
  function lesBulles() { return p.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('#carte .om'), function (g) { var b = g.querySelector('.bulle').getBoundingClientRect(); return { id: g.dataset.id.slice(3), x: b.left + b.width / 2, y: b.top + b.height / 2, l: b.width }; }); }); }
  await p.waitForTimeout(600);                     // la carte finit d'arriver
  var pts = await lesBulles();
  if (pts.length !== 5) { souci(nom + ' : ' + pts.length + ' bulles'); await s.ctx.close(); return; }
  await p.touchscreen.tap(pts[0].x, pts[0].y); await p.waitForTimeout(450);
  var info = await p.evaluate(function () { var a = document.getElementById('aide'); return a.textContent; });
  if (info.length < 40) souci(nom + ' : toucher une bulle en observant n’explique rien');
  await taper(p, '#pret'); await attendre(p, ['quiz']); await p.waitForTimeout(500);
  pts = await lesBulles();
  var e = await etat(p), faux = pts.filter(function (x) { return x.id !== e.bon; })[0], bon = pts.filter(function (x) { return x.id === e.bon; })[0];
  await p.touchscreen.tap(faux.x, faux.y); await p.waitForTimeout(600);
  var e2 = await etat(p); if (e2.phase !== 'aide') souci(nom + ' : toucher une mauvaise bulle ne déclenche pas l’aide');
  await capture(p, nomTaille(taille) + '-7ans-etape10-aide-par-la-bulle');
  bon = (await lesBulles()).filter(function (x) { return x.id === e.bon; })[0];   // l'aide a fait grandir le panneau : la carte a bougé
  await p.touchscreen.tap(bon.x, bon.y); await p.waitForTimeout(600);
  e2 = await attendre(p, ['lu', 'quiz']); if (e2.phase !== 'lu') souci(nom + ' : toucher la bonne bulle ne répond pas (' + e2.phase + ')'); else ok(nom + ' : on répond aussi en touchant les bulles de la carte (bulles de ' + Math.round(pts[0].l) + ' px)');
  await s.ctx.close();
}

// ---------- tout lancer ----------
(async function () {
  if (DOSSIER) fs.mkdirSync(DOSSIER, { recursive: true });
  var nav = await chromium.launch(), parties = [];
  (process.env.TAILLE ? [process.env.TAILLE.split('x').map(Number)] : TAILLES).forEach(function (t) { parties.push(['tailles ' + nomTaille(t), function () { return toutJouer(nav, t); }]); });
  [TAILLES[0], TAILLES[4]].forEach(function (t) { parties.push(['police de repli ' + nomTaille(t), function () { return toutJouer(nav, t, { sansPolice: true, prefixe: 'police-de-repli-' }); }]); });
  TAILLES.forEach(function (t) { parties.push(['repli sans cq ' + nomTaille(t), function () { return repli(nav, t); }]); });
  parties.push(['limites double toucher', function () { return doubleToucher(nav); }]);
  parties.push(['limites deux doigts', function () { return deuxDoigts(nav); }]);
  parties.push(['limites sauvegardes', function () { return sauvegardes(nav); }]);
  parties.push(['limites stockage interdit', function () { return sansStockage(nav); }]);
  parties.push(['limites rechargement', function () { return rechargement(nav); }]);
  parties.push(['limites son et voix', function () { return sonEtVoix(nav); }]);
  parties.push(['limites sans paquet', function () { return sansPaquet(nav); }]);
  parties.push(['limites bulles', function () { return bulles(nav, TAILLES[0]); }]);
  parties.push(['limites bulles portrait', function () { return bulles(nav, TAILLES[1]); }]);
  parties.push(['repos', function () { return repos(nav, false); }]);
  parties.push(['repos mouvement réduit', function () { return repos(nav, true); }]);
  parties.push(['hasard', function () { return hasard(nav); }]);
  parties = parties.filter(function (x) { return !SEULEMENT || SEULEMENT.split(',').some(function (m) { return x[0].indexOf(m) > -1; }); });
  var suivant = 0, jouees = 0;
  async function ouvrier() {
    while (suivant < parties.length) {
      var x = parties[suivant++];
      console.log('\n=== ' + x[0] + ' ===');
      try { await x[1](); } catch (err) { souci(x[0] + ' : le script s’est arrêté : ' + (err && err.message ? err.message.split('\n')[0] : err)); }
      jouees++;
    }
  }
  var ouvriers = []; for (var k = 0; k < Math.min(PARALLELE, parties.length); k++) ouvriers.push(ouvrier());
  await Promise.all(ouvriers);
  await nav.close();
  console.log('\n' + jouees + ' parties jouées. ' + (soucis.length ? soucis.length + ' souci(s) :\n' + soucis.map(function (x) { return ' - ' + x; }).join('\n') : 'Tout est joué, aucun souci.'));
  process.exit(soucis.length ? 1 : 0);
})();
