// Joue réellement tout « Le cirque des mots » dans Chromium (Playwright), au toucher, et sort en erreur à la moindre anomalie.
//   (depuis la racine du site)  python3 -m http.server 8812 &
//   node jeu-grammaire/outils/jouer.js [dossier des captures]
//   JEU_URL=http://localhost:8812/jeu-grammaire/ node jeu-grammaire/outils/jouer.js
//   TAILLES=1180x820,390x844 node …   (pour ne jouer qu'à certaines tailles)      SANS_REVUE=1   (sans la revue de tous les exercices)
// Ce qui est fait, à 1180x820, 820x1180, 1024x768, 844x390 et 390x844, avec la police de repli (Google Fonts bloqué), puis de nouveau
// avec la police du web si elle est joignable :
//   1. chaque numéro des six étapes joué jusqu'au carton de fin, avec une erreur volontaire (l'aide doit expliquer, l'étoile ne doit
//      pas être gagnée) ; à chaque écran : rien ne déborde ni ne sort de l'écran, pas de texte coupé, cibles d'au moins 44 px,
//      aucune réponse cachée par autre chose, Capucine ne recouvre ni la question ni les réponses ; progression, étoiles, paquets ;
//   2. la revue : chaque exercice de base (un échantillon des longues listes) affiché, puis son aide, mêmes contrôles ;
// TAILLES=aucune : les cas particuliers seuls.   ETAPES=0,3 : seulement ces étapes (0 : ★).   En anglais : node outils-jeux/langues.js jouer jeu-grammaire/outils/jouer.js   SANS_CAS=1 : sans les cas particuliers.
//   3. à 1180x820 : numéro raté (« Presque ! »), double toucher (âge, affiche, réponse, boutons de fin), deux doigts à la fois,
//      sauvegarde abîmée, localStorage interdit, rechargement et retour arrière en cours de partie, mouvement réduit, son coupé,
//      pas de voix (speechSynthesis absent, sans voix, ou qui lève une erreur), voix présente (la consigne est dite à 4 ans),
//      paquet.js manquant, variété des tirages d'une partie à l'autre.
// Les minuteries du jeu sont avancées par l'horloge de Playwright : une partie complète se joue en quelques secondes.
'use strict';
var chromium = require('playwright').chromium, path = require('path'), fs = require('fs');
var URL = process.env.JEU_URL || 'http://localhost:8812/jeu-grammaire/', DOSSIER = process.argv[2] || '';
var TAILLES = (process.env.TAILLES === 'aucune' ? '' : process.env.TAILLES || '1180x820,820x1180,1024x768,844x390,390x844').split(',').filter(Boolean).map(function (t) { var a = t.split('x'); return { nom: t, w: +a[0], h: +a[1] }; });
var CLE = 'cirque-mots', mains = require('./gestes-robot.js'), ETAPES = (process.env.ETAPES || '0,1,2,3,4,5').split(',').map(Number);
var soucis = [], notes = [];
function souci(t) { if (soucis.indexOf(t) < 0) { soucis.push(t); console.log('  !! ' + t); } }
function capture(p, nom) { if (!DOSSIER) return Promise.resolve(); return p.screenshot({ path: path.join(DOSSIER, nom + '.png') }); }

/* ───────────── une page prête ───────────── */
// o : { police: 'repli' | 'web', memoire: chaîne à mettre dans localStorage (ou undefined), avant: fonction lancée avant le jeu, sansPaquet, calme }
async function ouvrir(nav, taille, o) {
  o = o || {};
  var ctx = await nav.newContext({ viewport: { width: taille.w, height: taille.h }, hasTouch: true, deviceScaleFactor: 1, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await ctx.newPage();
  p.ou = taille.nom + (o.nom ? ' ' + o.nom : '');
  // (« Failed to load resource » est suivi autrement : requêtes ratées et réponses en erreur ci-dessous)
  p.on('console', function (m) { if ((m.type() === 'error' || m.type() === 'warning') && !/Failed to load resource/.test(m.text())) souci(p.ou + ' : console ' + m.type() + ' : ' + m.text()); });
  p.on('response', function (r) { if (r.status() >= 400 && !/favicon/.test(r.url())) souci(p.ou + ' : réponse ' + r.status() + ' pour ' + r.url()); });
  p.on('pageerror', function (e) { souci(p.ou + ' : erreur de page : ' + e.message); });
  p.on('requestfailed', function (r) { if (!/fonts\.g/.test(r.url()) && !(o.sansPaquet && /paquet\.js/.test(r.url()))) souci(p.ou + ' : requête ratée : ' + r.url()); });
  if (o.police !== 'web') await ctx.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });
  if (o.sansPaquet) await ctx.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (o.memoire !== undefined) await p.addInitScript(function (a) { try { if (!sessionStorage.getItem('__pose')) { localStorage.setItem(a[0], a[1]); sessionStorage.setItem('__pose', '1'); } } catch (e) { /* interdit */ } }, [CLE, o.memoire]);
  if (o.avant) await p.addInitScript(o.avant);
  await p.clock.install();
  await p.goto(URL);
  await p.clock.runFor(400);
  if (o.police === 'web') { try { await p.evaluate(function () { return document.fonts.ready; }); } catch (e) { /* tant pis */ } await p.waitForTimeout(300); }
  return p;
}
function etat(p) { return p.evaluate(function () { var e = window.__cirque.etat, q = e.q || {}; return { ecran: e.ecran, age: e.age, marche: e.marche, id: e.mission && e.mission.id, im: e.im, k: e.k, verrou: e.verrou, premiers: e.premiers, erreurs: e.erreurs, n: e.resultats.length, bonne: q.bonne, nb: q.options ? q.options.length : 0, type: q.item ? q.item.k : '', aide: q.aide, img: q.support && q.support.img, bravo: !document.getElementById('bravo').hidden }; }); }
async function avancer(p, ms) { await p.clock.runFor(ms); }
async function toucher(p, sel) {
  var el = p.locator(sel).first();
  await el.evaluate(function (e) { e.scrollIntoView({ block: 'nearest' }); }).catch(function () {});      // (sur téléphone, le programme et le carton de fin défilent)
  var b = await el.boundingBox();
  if (!b) { souci(p.ou + ' : rien à toucher (' + sel + ')'); return false; }
  await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
  return true;
}

/* ───────────── le contrôle d'un écran ───────────── */
async function controler(p, ou) {
  var r = await p.evaluate(function () {
    // les animations d'entrée (toutes finies) sont menées à leur terme : on contrôle l'écran posé
    document.getAnimations().forEach(function (a) { try { a.finish(); } catch (x) { /* animation sans fin */ } });
    var L = window.innerWidth, H = window.innerHeight, o = [], ecran = document.body.dataset.ecran, tablette = L >= 768 && H >= 700;
    function vu(e) { if (!e || e.hidden || !e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && s.display !== 'none'; }
    function nom(e) { return (e.id ? '#' + e.id : '') + (e.className && typeof e.className === 'string' ? '.' + e.className.split(' ').join('.') : '') + (e.dataset && e.dataset.i !== undefined ? '[' + e.dataset.i + ']' : '') || e.tagName; }
    function tous(s) { return Array.prototype.filter.call(document.querySelectorAll(s), vu); }
    var d = document.documentElement;
    if (d.scrollWidth > L + 1) o.push('la page déborde en largeur de ' + (d.scrollWidth - L) + ' px');
    if (d.scrollHeight > H + 1) o.push('la page déborde en hauteur de ' + (d.scrollHeight - H) + ' px');
    var bravo = vu(document.getElementById('bravo'));
    // 1. tout ce qui compte est entièrement à l'écran (sauf dans une zone qui défile, permise seulement sur téléphone)
    var defile = { accueil: document.getElementById('accueil'), programme: document.getElementById('affichage'), bravo: document.getElementById('bravo') }[bravo ? 'bravo' : ecran];
    var defilant = defile && (defile.scrollHeight > defile.clientHeight + 2 || defile.scrollWidth > defile.clientWidth + 2);
    if (defilant && (tablette || defile.scrollWidth > defile.clientWidth + 2)) o.push('il faut faire défiler ' + nom(defile) + ' (' + (defile.scrollHeight - defile.clientHeight) + ' px)');
    tous('#barre > *, .bulle, #support, #reponses, #reponses button, .carton, .carton button, #paquet, .age, .titre, #heros, .affiche, #changer, #continuer, .capucine').forEach(function (e) {
      if (bravo && !e.closest('#bravo') && !e.closest('#barre')) return;
      var b = e.getBoundingClientRect();
      if (b.left < -1 || b.right > L + 1) o.push(nom(e) + ' sort de l’écran en largeur (' + Math.round(b.left) + '…' + Math.round(b.right) + ')');
      if (!(defilant && defile.contains(e)) && (b.top < -1 || b.bottom > H + 1)) o.push(nom(e) + ' sort de l’écran en hauteur (' + Math.round(b.top) + '…' + Math.round(b.bottom) + ')');
    });
    // 2. cibles tactiles d'au moins 44 px
    tous('button, a').forEach(function (e) {
      if (bravo && !e.closest('#bravo') && !e.closest('#barre')) return;
      var b = e.getBoundingClientRect(); if (b.width < 44 || b.height < 44) o.push('cible trop petite : ' + nom(e) + ' ' + Math.round(b.width) + '×' + Math.round(b.height));
    });
    // 3. texte coupé : une boîte qui rogne ce qui dépasse (overflow autre que visible) ne doit rien avoir à rogner
    tous('#support, .affiche, #reponses, .carton, .bulle, .option, .tuile, .age, #retenir, #paquet, #piste, #programme, #numero, .loge, #affiches, #progres').forEach(function (e) {
      var st = getComputedStyle(e); if (st.overflowX === 'visible' && st.overflowY === 'visible') return;
      if (e === defile) return;
      if (e.scrollWidth > e.clientWidth + 2) o.push('contenu rogné en largeur dans ' + nom(e) + ' (' + e.scrollWidth + ' pour ' + e.clientWidth + ') : ' + e.textContent.trim().slice(0, 40));
      if (e.scrollHeight > e.clientHeight + 2) o.push('contenu rogné en hauteur dans ' + nom(e) + ' (' + e.scrollHeight + ' pour ' + e.clientHeight + ') : ' + e.textContent.trim().slice(0, 40));
    });
    // … et un texte ne sort pas de la boîte qui le porte
    function texteDans(sel, parentSel) {
      tous(sel).forEach(function (e) {
        var P = e.closest(parentSel); if (!P) return; var pb = P.getBoundingClientRect(), r = document.createRange(); r.selectNodeContents(e);
        // (en hauteur, la boîte de ligne d'une police haute comme Baloo 2 dépasse l'encre des lettres : on tolère un tiers de corps)
        var tol = 3 + parseFloat(getComputedStyle(e).fontSize) * 0.34;
        Array.prototype.forEach.call(r.getClientRects(), function (b) { if (b.width && (b.left < pb.left - 1 || b.right > pb.right + 1 || b.top < pb.top - tol || b.bottom > pb.bottom + tol)) o.push('le texte « ' + e.textContent.trim().slice(0, 30) + ' » sort de ' + nom(P)); });
      });
    }
    texteDans('.geste .carte span:not(.lot), .geste .mot-seg', 'button'); texteDans('.etiquette', '.etiquette'); texteDans('.roue b', '.roue'); texteDans('.boite .nom b, .boite .nom small', '.boite'); texteDans('.jeton', '.boite'); texteDans('.marche', '.marche'); texteDans('#titreProgramme', '.tete');
    texteDans('#consigne, #aide, #continuer span, #bulleProgramme', '.bulle'); texteDans('.option', '.option'); texteDans('.tuile', '.tuile'); texteDans('.affiche .nom, .affiche .sous', '.affiche'); texteDans('.age span, .age b, .age i', '.age');
    texteDans('#bravoTitre, #bravoTexte, #retenir, .boutons button, #paquet', '.carton'); texteDans('.boutons button', 'button'); texteDans('#retour, #changer', 'a, button'); texteDans('h1, .histoire, .sur', '#accueil');
    function dans(sel, parent) {
      var P = document.querySelector(parent); if (!vu(P)) return; var pb = P.getBoundingClientRect();
      tous(sel).forEach(function (e) { var b = e.getBoundingClientRect(); if (b.left < pb.left - 1 || b.right > pb.right + 1 || b.top < pb.top - 1 || b.bottom > pb.bottom + 1) o.push(nom(e) + ' dépasse de ' + parent + ' : ' + e.textContent.trim().slice(0, 40)); });
    }
    if (ecran === 'piste' && !bravo) {
      dans('.phrase, .mot, .medaillon, #support .image, .trou, .phrase mark, .phrase small', '#support'); dans('.tuile, .ponct, .bande, .case', '#reponses'); dans('#support, #reponses', '#numero'); dans('.bulle, .capucine', '#piste');
      dans('.option > *', '#reponses'); dans('.geste button, .geste .texte, .geste .ecrit, .geste .medaillon, .geste .rail, .geste .vide, .geste .modele, .geste .jeton', '.geste');
      var ge = document.querySelector('.geste'); if (ge && (ge.scrollHeight > ge.clientHeight + 2 || ge.scrollWidth > ge.clientWidth + 2)) o.push('la feuille déborde : ' + ge.scrollWidth + '×' + ge.scrollHeight + ' pour ' + ge.clientWidth + '×' + ge.clientHeight);
      tous('.option').forEach(function (e) { var b = e.getBoundingClientRect(); Array.prototype.forEach.call(e.children, function (c) { var cb = c.getBoundingClientRect(); if (cb.width && (cb.left < b.left - 1 || cb.right > b.right + 1 || cb.top < b.top - 1 || cb.bottom > b.bottom + 1)) o.push('le contenu dépasse de la réponse ' + nom(e) + ' : ' + e.textContent.trim().slice(0, 30)); }); });
      // 4. chaque réponse se voit et se touche (rien par-dessus), Capucine et sa bulle ne recouvrent rien
      var boutons = tous('#reponses button');
      if (boutons.length < 2 && !document.querySelector('.geste')) o.push('moins de deux réponses');
      boutons.forEach(function (e) {
        var b = e.getBoundingClientRect(), c = document.elementFromPoint(b.left + b.width / 2, b.top + b.height / 2);
        if (c && c.closest('#joueurs-serie')) return;      // le mot de bienvenue du jour : il part tout seul
        if (!c || !e.contains(c)) o.push('réponse cachée : ' + nom(e) + ' sous ' + (c ? nom(c) : 'rien'));
      });
      function croise(a, b) { return a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2; }
      var gene = tous('#capucine, #bulle, #barre > *'), zones = tous('#support, #reponses button, #reponses');
      gene.forEach(function (g) { var gb = g.getBoundingClientRect(); zones.forEach(function (z) { if (croise(gb, z.getBoundingClientRect())) o.push(nom(g) + ' recouvre ' + nom(z)); }); });
      var bu = document.getElementById('bulle').getBoundingClientRect(), barre = document.getElementById('barre').getBoundingClientRect();
      if (bu.top < barre.bottom - 1) o.push('la bulle monte sous la barre du haut');
      // 5. rien de minuscule sur tablette
      if (tablette) {
        var fc = parseFloat(getComputedStyle(document.getElementById('consigne')).fontSize); if (fc < 22) o.push('consigne trop petite sur tablette : ' + fc + ' px');
        var a = document.getElementById('aide'); if (vu(a) && parseFloat(getComputedStyle(a).fontSize) < 17) o.push('aide trop petite sur tablette : ' + getComputedStyle(a).fontSize);
        tous('.option, .tuile, .phrase, .mot').forEach(function (e) { var f = parseFloat(getComputedStyle(e).fontSize); if (f < 22) o.push('texte trop petit sur tablette dans ' + nom(e) + ' : ' + f + ' px'); });
        tous('.geste .carte span, .geste .texte, .geste .mot-seg, .geste .roue b, .geste .etiquette, .geste .boite .nom b').forEach(function (e) { var f = parseFloat(getComputedStyle(e).fontSize); if (f < 15) o.push('texte trop petit sur tablette dans ' + nom(e.closest('button') || e) + ' : ' + f + ' px'); });
        tous('.option .img, .medaillon, #support .image').forEach(function (e) { var b = e.getBoundingClientRect(); if (Math.min(b.width, b.height) < 56) o.push('image minuscule sur tablette : ' + nom(e) + ' ' + Math.round(b.width) + '×' + Math.round(b.height)); });
      }
      tous('.option .img, .medaillon .img, #support .image .img').forEach(function (e) { var b = e.getBoundingClientRect(); if (Math.min(b.width, b.height) < 30) o.push('image illisible : ' + Math.round(b.width) + '×' + Math.round(b.height)); });
    }
    return o;
  });
  r.forEach(function (x) { souci(p.ou + ' ' + ou + ' : ' + x); });
}

/* ───────────── jouer un numéro ───────────── */
// erreurs : numéros des questions (à partir de 1) où l'on se trompe d'abord. Rend l'état final.
async function jouerNumero(p, etape, im, erreurs, cap) {
  var nom = 'étape ' + etape + ', numéro ' + (im + 1), vues = 0, e, garde = 0, types = {}, pause = function (ms) { return avancer(p, ms); };
  await avancer(p, 400);
  if (!await toucher(p, '.affiche[data-i="' + im + '"]')) return null;
  await avancer(p, 400);
  e = await etat(p);
  if (e.ecran !== 'piste' || e.im !== im) { souci(p.ou + ' ' + nom + ' : le numéro ne s’ouvre pas'); return null; }
  while (garde++ < 30) {
    e = await etat(p);
    if (e.bravo) break;
    vues++; types[e.type] = 1; var premiere = cap && !cap.vus[e.type + e.id];
    if (premiere) { cap.vus[e.type + e.id] = 1; await p.waitForTimeout(380); await capture(p, cap.prefixe + '-' + (im + 1) + '-' + e.type); }
    await controler(p, nom + ' question ' + vues + ' (' + e.type + ')');
    if (erreurs.indexOf(vues) >= 0) {
      await mains.rater(p, pause, toucher); await avancer(p, 60);
      var apres = await p.evaluate(function () { var a = document.getElementById('aide'); return { aide: a.hidden ? '' : a.textContent, classe: a.className, marque: !!document.querySelector('#reponses .faux, #reponses .non') }; });
      var e2 = await etat(p);
      if (apres.aide.replace(/Le truc de Capucine|Capucine’s tip/, '').length < 18 || !/truc/.test(apres.classe)) souci(p.ou + ' ' + nom + ' : pas d’aide qui explique après une erreur (' + e.type + ') : « ' + apres.aide + ' »');
      if (!apres.marque) souci(p.ou + ' ' + nom + ' : la mauvaise réponse n’est pas marquée (' + e.type + ')');
      if (e2.premiers !== e.premiers || e2.n !== e.n || e2.erreurs !== e.erreurs + 1) souci(p.ou + ' ' + nom + ' : une erreur est mal comptée (' + e.type + ')');
      if (premiere) { await p.waitForTimeout(420); await capture(p, cap.prefixe + '-' + (im + 1) + '-' + e.type + '-aide'); }
      await controler(p, nom + ' aide (' + e.type + ')');
      await mains.rater(p, pause, toucher); await avancer(p, 60);          // se tromper encore sur la même question ne compte pas deux fois
      if ((await etat(p)).erreurs !== e.erreurs + 1) souci(p.ou + ' ' + nom + ' : la même erreur compte deux fois (' + e.type + ')');
      await mains.reussir(p, pause, toucher); await avancer(p, 100);
      var e3 = await etat(p);
      if (e3.premiers !== e.premiers || e3.n !== e.n + 1) souci(p.ou + ' ' + nom + ' : réussir après l’aide compte comme une réussite du premier coup (' + e.type + ')');
      await avancer(p, 3000);
      if ((await etat(p)).k !== e.k && !(await etat(p)).bravo) souci(p.ou + ' ' + nom + ' : après une erreur, le jeu n’attend pas « Continuer »');
      await controler(p, nom + ' continuer (' + e.type + ')');
      await toucher(p, '#continuer'); await avancer(p, 400);
    } else {
      await mains.reussir(p, pause, toucher); await avancer(p, 80);
      var e4 = await etat(p);
      if (e4.premiers !== e.premiers + 1) souci(p.ou + ' ' + nom + ' : la bonne réponse n’est pas comptée (' + e.type + ')');
      if (premiere) { await p.waitForTimeout(450); await capture(p, cap.prefixe + '-' + (im + 1) + '-' + e.type + '-juste'); }
      await controler(p, nom + ' bonne réponse (' + e.type + ')');
      await avancer(p, 2600);
    }
  }
  e = await etat(p);
  if (!e.bravo) { souci(p.ou + ' ' + nom + ' : le numéro ne se termine pas'); return null; }
  await avancer(p, 700); await p.waitForTimeout(cap ? 600 : 60);
  await controler(p, nom + ' carton de fin');
  e.vues = vues; e.types = Object.keys(types);
  return e;
}
function carton(p) { return p.evaluate(function () { var q = document.getElementById('paquet'); return { titre: document.getElementById('bravoTitre').textContent, texte: document.getElementById('bravoTexte').textContent, retenir: document.getElementById('retenir').textContent, etoiles: document.querySelectorAll('#bravoEtoiles .pleine').length, paquet: q.hidden ? '' : q.getAttribute('href'), suivant: !document.getElementById('suivant').hidden, rejouer: document.getElementById('rejouer').textContent, classe: document.getElementById('bravo').className }; }); }

/* ───────────── 1. tout le jeu à une taille ───────────── */
async function toutJouer(nav, taille, police, ETAPES) {
  var p = await ouvrir(nav, taille, { police: police, nom: police === 'web' ? 'police du web' : '', memoire: JSON.stringify({ son: taille.w === 1180, faits: { 4: {}, 7: {} } }) });
  var cap = DOSSIER && police !== 'web';
  if (police === 'web') {
    var chargee = await p.evaluate(function () { return document.fonts.check('800 20px "Baloo 2"') && Array.from(document.fonts).some(function (f) { return /Baloo/.test(f.family) && f.status === 'loaded'; }); });
    if (!chargee) { notes.push(taille.nom + ' : police du web injoignable, passe sautée'); await p.context().close(); return; }
  }
  await p.waitForTimeout(cap ? 500 : 0);
  await controler(p, 'accueil (à l’arrivée)');
  await p.waitForTimeout(police === 'web' || !cap ? 0 : 9800);                      // l'accueil posé, animations finies
  if (cap) { await capture(p, taille.nom + '-accueil'); await controler(p, 'accueil (posé)'); var anims = await p.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).length; }); if (anims) souci(p.ou + ' : ' + anims + ' animations tournent encore sur l’accueil posé'); }
  var joues = 0;
  for (var a = 0; a < ETAPES.length; a++) {
    var et = ETAPES[a], age = et ? 7 : 4, ou = 'étape ' + et;
    if (!a) { await avancer(p, 400); await toucher(p, '.age[data-age="' + age + '"]'); await avancer(p, 400); }
    await toucher(p, '.marche[data-m="' + et + '"]'); await avancer(p, 400);
    var M = await p.evaluate(function (x) { return window.__cirque.marches[x].map(function (m) { var r = m.regle || window.Cirque.REGLES[x ? 7 : 4]; return { serie: m.serie, id: m.id, total: r.total, objectif: r.objectif, court: !!r.court }; }); }, et);
    var n = await p.locator('.affiche').count(), fermees = await p.locator('.affiche:disabled').count();
    if (n !== M.length || (await etat(p)).marche !== et) souci(p.ou + ' ' + ou + ' : ' + n + ' numéros au lieu de ' + M.length);
    if (await p.locator('.marche').count() !== 6 || await p.locator('.marche:disabled').count()) souci(p.ou + ' : les six étapes ne sont pas toutes ouvertes');
    if (fermees) souci(p.ou + ' ' + ou + ' : au départ, ' + fermees + ' numéros fermés sur ' + n);
    await controler(p, 'programme ' + ou + ' (début)');
    if (cap) { await p.waitForTimeout(200); await capture(p, taille.nom + '-' + et + '-programme-debut'); }
    var c = cap ? { prefixe: taille.nom + '-' + et, vus: {}, aides: {}, justes: {} } : null;
    for (var i = 0; i < n; i++) {
      var regle = M[i], fin = await jouerNumero(p, et, i, [2], c);
      if (!fin) return p.context().close();
      var k = await carton(p); joues++;
      // une erreur, et toutes les autres justes : le numéro s'arrête dès qu'il est gagné (court), ou va jusqu'au bout
      if (fin.vues !== (regle.court ? regle.objectif + 1 : regle.total)) souci(p.ou + ' ' + ou + ' numéro ' + (i + 1) + ' : ' + fin.vues + ' questions avec une erreur (' + JSON.stringify(regle) + ')');
      if (!/gagne/.test(k.classe) || k.etoiles !== 2) souci(p.ou + ' ' + ou + ' numéro ' + (i + 1) + ' : carton inattendu (' + k.titre + ', ' + k.etoiles + ' étoiles)');
      if (k.retenir.replace(/À retenir|Remember/, '').length < 30) souci(p.ou + ' ' + ou + ' numéro ' + (i + 1) + ' : rien à retenir sur le carton');
      if (!/\/cartes\/(index\.html)?\?age=\d$/.test(k.paquet) || k.paquet.slice(-1) !== String(age)) souci(p.ou + ' ' + ou + ' numéro ' + (i + 1) + ' : pas de paquet de cartes (' + k.paquet + ')');
      if (k.suivant !== (i < n - 1)) souci(p.ou + ' ' + ou + ' numéro ' + (i + 1) + ' : bouton « Numéro suivant » inattendu');
      if (i === n - 1 && !/spectacle|show/i.test(k.titre)) souci(p.ou + ' ' + ou + ' : le dernier carton ne fête pas la fin (' + k.titre + ')');
      if (cap && (i === 0 || i === n - 1)) await capture(p, taille.nom + '-' + et + '-' + (i + 1) + '-bravo');
      await avancer(p, 700); await toucher(p, '#versProgramme'); await avancer(p, 400);
      if ((await etat(p)).ecran !== 'programme') souci(p.ou + ' : « Le programme » ne ramène pas au programme');
    }
    await controler(p, 'programme ' + ou + ' (fin)');
    if (cap) { await p.waitForTimeout(200); await capture(p, taille.nom + '-' + et + '-programme-fin'); }
    var bilan = await p.evaluate(function (M) {
      var m = JSON.parse(localStorage.getItem('cirque-mots')); return { etoiles: M.map(function (x) { return (m.faits[x.serie] || {})[x.id] || 0; }).join(''), affiches: document.querySelectorAll('.affiche.faite').length, marche: !!document.querySelector('.marche.ici.faite') };
    }, M);
    if (bilan.affiches !== n || !/^2+$/.test(bilan.etoiles) || !bilan.marche) souci(p.ou + ' ' + ou + ' : progression gardée ' + JSON.stringify(bilan));
    // rejouer un numéro déjà réussi ne redonne pas de paquet, et un sans-faute donne trois étoiles
    if (et === 0 && taille.w === 1180 && police !== 'web') {
      var f2 = await jouerNumero(p, et, 2, [], null), k2 = await carton(p);
      if (!f2 || f2.vues !== 5 || k2.etoiles !== 3 || !/^(Parfait !|Perfect!)$/.test(k2.titre)) souci(p.ou + ' : un sans-faute à la première étape devrait finir en 5 questions avec 3 étoiles (' + JSON.stringify(k2) + ')');
      if (k2.paquet) souci(p.ou + ' : un numéro rejoué redonne un paquet');
      await avancer(p, 700); await toucher(p, '#versProgramme'); await avancer(p, 400);
    }
  }
  await toucher(p, '#changer'); await avancer(p, 400);
  if ((await etat(p)).ecran !== 'accueil') souci(p.ou + ' : « Changer de programme » ne ramène pas à l’accueil');
  console.log('  ok  ' + p.ou + ' : ' + joues + ' numéros joués jusqu’au bout');
  await p.context().close();
}

/* ───────────── 2. la revue de tous les exercices ───────────── */
async function revue(nav, taille, illustres, ETAPES) {
  var p = await ouvrir(nav, taille, { nom: 'revue', memoire: JSON.stringify({ son: false, faits: { 4: {}, 7: {} } }) });
  var listes = await p.evaluate(function (E) {
    var out = [];
    E.forEach(function (et) {
      window.__cirque.marches[et].forEach(function (m, im) {
        if (m.id === 'spectacle') return;
        var base = m.base(), max = m.fiche ? 12 : 9, pas = Math.max(1, Math.ceil(base.length / max)); if (m.fiche && m.fiche.geste === 'ranger') base = m.tirage(Math.random, 4);
        base.forEach(function (it, i) { if (i % pas === 0) out.push({ et: et, im: im, it: it }); });
      });
    });
    return out;
  }, ETAPES);
  var vus = {}, n = 0;
  for (var i = 0; i < listes.length; i++) {
    var x = listes[i];
    await p.evaluate(function (a) { window.__cirque.voir(a.et, a.im, a.it); }, x);
    await avancer(p, 400);
    var e = await etat(p), ou = 'étape ' + x.et + ' ' + e.type + ' ' + JSON.stringify(x.it);
    await controler(p, ou);
    // les phrases illustrées : une capture par phrase et par dessin (à une seule taille)
    if (illustres && x.et && e.img) {
      var texte = await p.evaluate(function () { var s = document.querySelector('#support .phrase') || document.querySelector('.bande'); return s ? s.textContent.replace(/\s+/g, ' ').trim() : ''; });
      var cle = e.img + '|' + texte.replace(/[a-zéèêàâîôûç]+$/, '');
      if (!vus[cle]) { vus[cle] = 1; n++; await p.waitForTimeout(360); await capture(p, 'illustration-' + String(n).padStart(3, '0') + '-' + e.type + '-' + e.img.replace(/[^a-zéèêàâîôûçœ-]/g, '')); illustres.push(e.type + ' | ' + e.img + ' | ' + texte); }
    }
    await avancer(p, 100); await mains.rater(p, function (ms) { return avancer(p, ms); }, function (pg, sel) { return pg.evaluate(function (s) { document.querySelector(s).click(); }, sel); });
    await avancer(p, 30);
    await controler(p, ou + ' (aide)');
  }
  console.log('  ok  ' + p.ou + ' : ' + listes.length + ' exercices affichés, avec leur aide');
  await p.context().close();
}

/* ───────────── 3. les cas particuliers ───────────── */
// 7 : la deuxième étape, dont les premiers numéros sont des réponses à toucher (sauf « brut » : on reste où la porte mène)
async function entrer(p, age, brut) { await avancer(p, 400); await toucher(p, '.age[data-age="' + age + '"]'); await avancer(p, 400); if (!brut) { await toucher(p, '.marche[data-m="' + (age === 7 ? 2 : 0) + '"]'); await avancer(p, 400); } }
async function deuxTouchers(p, sel) {            // un double toucher rapide au même endroit
  var b = await p.locator(sel).first().boundingBox(); if (!b) return souci(p.ou + ' : rien à toucher deux fois (' + sel + ')');
  var x = b.x + b.width / 2, y = b.y + b.height / 2;
  await p.touchscreen.tap(x, y); await avancer(p, 60); await p.touchscreen.tap(x, y); await avancer(p, 60);
}
async function particuliers(nav) {
  var T = { nom: '1180x820', w: 1180, h: 820 }, vide = JSON.stringify({ son: false, faits: { 4: {}, 7: {} } }), p, e, k, i;

  // numéro raté : « Presque ! », pas d'étoile, rien de gagné, le numéro suivant reste fermé ; puis on recommence et on gagne
  p = await ouvrir(nav, T, { nom: 'numéro raté', memoire: vide });
  await entrer(p, 7);
  e = await jouerNumero(p, 7, 0, [1, 2, 3], DOSSIER ? { prefixe: 'rate-7', vus: { signe: 1, virgule: 1, majuscule: 1 }, aides: { signe: 1, virgule: 1, majuscule: 1 }, justes: { signe: 1, virgule: 1, majuscule: 1 } } : null); k = await carton(p);
  if (!e || !/^(Presque !|Nearly!)$/.test(k.titre) || k.etoiles !== 0 || k.paquet || k.suivant || !/^(Je recommence|Try again)$/.test(k.rejouer) || !/ (5|4|3)\./.test(k.texte)) souci(p.ou + ' : carton inattendu ' + JSON.stringify(k));
  await capture(p, '1180x820-7-presque');
  if (await p.evaluate(function () { return Object.keys(JSON.parse(localStorage.getItem('cirque-mots')).faits[7]).length; })) souci(p.ou + ' : un numéro raté est noté comme réussi');
  await avancer(p, 700); await toucher(p, '#rejouer'); await avancer(p, 400);
  e = await etat(p); if (e.ecran !== 'piste' || e.k !== 1 || e.n !== 0 || e.bravo) souci(p.ou + ' : « Je recommence » ne relance pas le numéro');
  await toucher(p, '#maison'); await avancer(p, 400);
  if (await p.locator('.affiche:disabled').count()) souci(p.ou + ' : tout est ouvert dès le début');
  await p.context().close();

  // double toucher
  p = await ouvrir(nav, T, { nom: 'double toucher', memoire: JSON.stringify({ son: true, faits: { 4: {}, 7: { ponctuation: 3 } } }) });
  await avancer(p, 400); await deuxTouchers(p, '.age[data-age="7"]'); await avancer(p, 400);
  e = await etat(p); if (e.ecran !== 'programme') souci(p.ou + ' : deux touchers sur l’âge lancent un numéro (écran ' + e.ecran + ')');
  await toucher(p, '.marche[data-m="2"]'); await avancer(p, 400);
  await deuxTouchers(p, '.affiche[data-i="1"]'); await avancer(p, 400);
  e = await etat(p); if (e.ecran !== 'piste' || e.k !== 1 || e.n !== 0 || e.erreurs !== 0) souci(p.ou + ' : deux touchers sur une affiche répondent à la première question ' + JSON.stringify(e));
  if (await p.locator('#reponses .faux, #reponses .juste').count()) souci(p.ou + ' : deux touchers sur une affiche marquent une réponse');
  await deuxTouchers(p, '#reponses button[data-i="' + e.bonne + '"]');
  var e2 = await etat(p); if (e2.n !== 1 || e2.premiers !== 1) souci(p.ou + ' : deux touchers sur la bonne réponse comptent ' + e2.n + ' réponse(s)');
  // un doigt qui tapote au même endroit pendant le passage à la question suivante ne répond pas à sa place
  var b = await p.locator('#reponses button[data-i="' + e.bonne + '"]').boundingBox();
  for (i = 0; i < 12; i++) { await avancer(p, 150); await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); }
  e2 = await etat(p);
  if (e2.k !== 2) souci(p.ou + ' : la question suivante n’est pas arrivée (k = ' + e2.k + ')');
  // (pendant 1,8 s de tapotement la question 2 est arrivée : au plus une réponse y a été donnée, et pas dans les 350 premières ms)
  if (e2.n > 2) souci(p.ou + ' : le tapotement a répondu à plusieurs questions');
  await toucher(p, '#maison'); await avancer(p, 400);
  // finir le numéro 2 puis double toucher sur « Numéro suivant »
  e = await jouerNumero(p, 7, 1, [], null);
  await avancer(p, 100); await deuxTouchers(p, '#suivant');
  e2 = await etat(p); if (e2.bravo && e) souci(p.ou + ' : le carton de fin reste affiché après « Numéro suivant »');
  await avancer(p, 700);
  if ((await etat(p)).bravo) { await deuxTouchers(p, '#suivant'); }
  await avancer(p, 400);
  e2 = await etat(p); if (e2.ecran !== 'piste' || e2.im !== 2 || e2.k !== 1 || e2.n !== 0 || e2.erreurs !== 0) souci(p.ou + ' : deux touchers sur « Numéro suivant » : ' + JSON.stringify(e2));
  // deux doigts en même temps sur deux réponses
  var cdp = await p.context().newCDPSession(p), b1 = await p.locator('#reponses button[data-i="0"]').boundingBox(), b2 = await p.locator('#reponses button[data-i="1"]').boundingBox();
  var pts = [{ x: Math.round(b1.x + b1.width / 2), y: Math.round(b1.y + b1.height / 2), id: 1 }, { x: Math.round(b2.x + b2.width / 2), y: Math.round(b2.y + b2.height / 2), id: 2 }];
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pts }); await avancer(p, 40);
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await avancer(p, 100);
  e = await etat(p); if (e.n > 1 || e.erreurs > 1) souci(p.ou + ' : deux doigts à la fois dérèglent le compte ' + JSON.stringify(e));
  // deux doigts l'un après l'autre, sans lever le premier
  await avancer(p, 3000); if (!(await p.locator('#continuer').isHidden())) { await toucher(p, '#continuer'); await avancer(p, 400); }
  e = await etat(p);
  b1 = await p.locator('#reponses button[data-i="' + e.bonne + '"]').boundingBox(); b2 = await p.locator('#reponses button[data-i="' + ((e.bonne + 1) % e.nb) + '"]').boundingBox();
  var q1 = { x: Math.round(b1.x + b1.width / 2), y: Math.round(b1.y + b1.height / 2), id: 1 }, q2 = { x: Math.round(b2.x + b2.width / 2), y: Math.round(b2.y + b2.height / 2), id: 2 };
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [q1] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [q1, q2] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [q2] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await avancer(p, 100);
  e2 = await etat(p); if (e2.n > e.n + 1 || e2.erreurs > e.erreurs + 1) souci(p.ou + ' : deux doigts successifs dérèglent le compte');
  await avancer(p, 3000); if (!(await p.locator('#continuer').isHidden())) { await toucher(p, '#continuer'); await avancer(p, 400); }
  e = await etat(p); await toucher(p, '#reponses button[data-i="' + e.bonne + '"]'); await avancer(p, 100);
  if ((await etat(p)).n !== e.n + 1) souci(p.ou + ' : après deux doigts, le jeu ne répond plus');
  await p.context().close();

  // sauvegardes abîmées : le jeu s'ouvre, n'ouvre pas de numéro par erreur, et se joue jusqu'au bout d'un numéro
  var abimees = ['{', '', 'null', '"abc"', '[]', '42', '{"faits":5}', '{"faits":{"4":5,"7":"x"},"son":"non"}', '{"faits":{"4":null,"7":[]},"son":0}', '{"son":false,"faits":{"4":{"un-une":"zz","le-la":99,"plusieurs":-1,"familles":2.5,"inconnu":3},"7":{"ponctuation":{}}}}',
    '{"faits":{"4":{"__proto__":{"un-une":3}},"7":{}}}', JSON.stringify({ son: true, faits: { 4: { familles: 3, 'un-une': 2 }, 7: {} } }),
    JSON.stringify({ son: true, faits: { 4: { 'un-une': 3, 'le-la': 2 }, 7: {} } })];       // une partie gagnée quand « un-une » et « le-la » venaient en premier : rien ne se referme, et chaque numéro gagné ouvre le suivant
  for (i = 0; i < abimees.length; i++) {
    p = await ouvrir(nav, T, { nom: 'sauvegarde ' + abimees[i].slice(0, 40), memoire: abimees[i] });
    await entrer(p, 4);
    var ouverts = await p.locator('.affiche:disabled').count(), pleines = await p.locator('.affiche .et.pleine').count();
    var attendu = i === abimees.length - 1 ? [0, 5] : i === abimees.length - 2 ? [0, 5] : [0, 0];
    if (ouverts !== attendu[0] || pleines !== attendu[1]) souci(p.ou + ' : ' + ouverts + ' numéros fermés et ' + pleines + ' étoiles (attendu ' + attendu + ')');
    if (i % 3 === 1 || i === 9) { e = await jouerNumero(p, 4, 0, [], null); k = await carton(p); if (!e || k.etoiles !== 3) souci(p.ou + ' : le premier numéro ne se joue pas jusqu’au bout');
      var garde = await p.evaluate(function () { try { return JSON.parse(localStorage.getItem('cirque-mots')).faits[4].familles; } catch (x) { return 'illisible'; } }); if (garde !== 3) souci(p.ou + ' : la sauvegarde n’est pas réparée (' + garde + ')'); }
    await p.context().close();
  }

  // localStorage interdit (lève une exception à chaque accès)
  p = await ouvrir(nav, T, { nom: 'localStorage interdit', avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); } });
  await entrer(p, 4);
  e = await jouerNumero(p, 4, 0, [3], null); k = await carton(p);
  if (!e || k.etoiles !== 2 || !k.suivant) souci(p.ou + ' : le numéro ne se joue pas sans localStorage');
  if (k.paquet) souci(p.ou + ' : un paquet est annoncé alors que rien ne peut être gardé');
  await avancer(p, 700); await toucher(p, '#suivant'); await avancer(p, 400);
  e = await etat(p); if (e.ecran !== 'piste' || e.im !== 1) souci(p.ou + ' : le numéro suivant ne s’ouvre pas sans localStorage');
  await p.context().close();
  // localStorage qui refuse seulement d'écrire (quota, navigation privée)
  p = await ouvrir(nav, T, { nom: 'localStorage plein', avant: function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; } });
  await entrer(p, 7); e = await jouerNumero(p, 7, 0, [], null); k = await carton(p);
  if (!e || k.etoiles !== 3) souci(p.ou + ' : le numéro ne se joue pas quand l’écriture est refusée');
  await p.context().close();

  // rechargement et retour arrière en cours de partie
  p = await ouvrir(nav, T, { nom: 'rechargement', memoire: JSON.stringify({ son: false, faits: { 4: { familles: 3 }, 7: {} } }) });
  await entrer(p, 4); await toucher(p, '.affiche[data-i="2"]'); await avancer(p, 400);
  e = await etat(p); await toucher(p, '#reponses button[data-i="' + e.bonne + '"]'); await avancer(p, 300);
  await p.reload(); await avancer(p, 400);
  e = await etat(p); if (e.ecran !== 'accueil') souci(p.ou + ' : après rechargement, écran ' + e.ecran);
  await controler(p, 'après rechargement');
  await entrer(p, 4);
  if (await p.locator('.affiche:disabled').count() || await p.locator('.affiche.faite').count() !== 1) souci(p.ou + ' : la progression n’est pas retrouvée après rechargement');
  await toucher(p, '.affiche[data-i="2"]'); await avancer(p, 400);
  e = await etat(p); if (e.ecran !== 'piste' || e.k !== 1 || e.n !== 0) souci(p.ou + ' : le numéro ne repart pas de zéro après rechargement');
  await toucher(p, '#reponses button[data-i="' + e.bonne + '"]'); await avancer(p, 200);
  await p.goto(URL.replace(/[^/]+\/$/, 'jeux/')).catch(function () {}); await p.waitForTimeout(200);
  await p.goBack(); await p.waitForTimeout(300); await avancer(p, 500);
  e = await etat(p).catch(function () { return null; });
  if (!e) souci(p.ou + ' : le jeu ne revient pas après un retour arrière');
  else {
    // la page revient soit neuve (accueil), soit telle quelle (cache du navigateur) : dans les deux cas elle doit se jouer
    if (e.ecran === 'accueil') await entrer(p, 4); else if (e.ecran === 'piste') { await toucher(p, '#maison'); await avancer(p, 400); }
    var r = await jouerNumero(p, 4, 1, [], null); if (!r) souci(p.ou + ' : après un retour arrière, le jeu ne se joue plus');
  }
  if ((await p.locator('#retour').getAttribute('href')) !== '../jeux/') souci(p.ou + ' : le lien de retour a changé');
  await p.context().close();

  // mouvement réduit : tout se joue, rien ne bouge, pas de confettis
  p = await ouvrir(nav, T, { nom: 'mouvement réduit', memoire: vide, calme: true });
  var bouge = await p.evaluate(function () { return document.getAnimations().length; }); if (bouge) souci(p.ou + ' : ' + bouge + ' animations sur l’accueil');
  await entrer(p, 4); await toucher(p, '.affiche[data-i="2"]'); await avancer(p, 400);
  e = await etat(p); await toucher(p, '#reponses button[data-i="' + e.bonne + '"]'); await avancer(p, 50);
  bouge = await p.evaluate(function () { return { anims: document.getAnimations().length, fete: getComputedStyle(document.getElementById('fete')).display }; });
  if (bouge.anims || bouge.fete !== 'none') souci(p.ou + ' : ça bouge quand même ' + JSON.stringify(bouge));
  await toucher(p, '#maison'); await avancer(p, 400);
  e = await jouerNumero(p, 4, 0, [2], null); if (!e) souci(p.ou + ' : le numéro ne se joue pas');
  await capture(p, '1180x820-4-bravo-mouvement-reduit');
  await p.context().close();

  // le son : coupé il le reste, le bouton le dit, et rien ne casse quand le son marche
  p = await ouvrir(nav, T, { nom: 'son', memoire: JSON.stringify({ son: true, faits: { 4: {}, 7: {} } }) });
  await toucher(p, '#son'); await avancer(p, 100);
  var s1 = await p.evaluate(function () { var b = document.getElementById('son'); return { presse: b.getAttribute('aria-pressed'), nom: b.getAttribute('aria-label'), garde: JSON.parse(localStorage.getItem('cirque-mots')).son }; });
  if (s1.presse !== 'true' || !/^(Remettre le son|Sound on|Turn the sound on)$/.test(s1.nom) || s1.garde !== false) souci(p.ou + ' : couper le son ' + JSON.stringify(s1));
  await p.reload(); await avancer(p, 400);
  if (await p.locator('#son').getAttribute('aria-pressed') !== 'true') souci(p.ou + ' : le son coupé n’est pas gardé');
  await entrer(p, 7); e = await jouerNumero(p, 7, 0, [2], null); if (!e) souci(p.ou + ' : son coupé, le numéro ne se joue pas');
  await p.context().close();

  // la voix : absente, sans voix française, qui lève une erreur, puis présente (à 4 ans la consigne et l'aide sont dites)
  var voix = [
    ['pas de speechSynthesis', function () { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); window.SpeechSynthesisUtterance = undefined; }],
    ['voix qui lève une erreur', function () { Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { throw new Error('non'); }, speak: function () { throw new Error('non'); }, cancel: function () { throw new Error('non'); } }, configurable: true }); }],
    ['aucune voix installée', function () { window.__dits = []; Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { return []; }, speak: function (u) { window.__dits.push(u.text); }, cancel: function () {}, addEventListener: function () {} }, configurable: true }); }],
    ['voix française', function () { window.__dits = []; window.SpeechSynthesisUtterance = function (t) { this.text = t; }; Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: function () { return [{ lang: 'en-US', name: 'a' }, { lang: 'fr-FR', name: 'b' }]; }, speak: function (u) { window.__dits.push(u.text); }, cancel: function () {}, addEventListener: function () {} }, configurable: true }); }]
  ];
  for (i = 0; i < voix.length; i++) {
    p = await ouvrir(nav, T, { nom: voix[i][0], memoire: JSON.stringify({ son: true, faits: { 4: { familles: 3 }, 7: {} } }), avant: voix[i][1] });
    if (i === 1) { p.removeAllListeners('pageerror'); p.on('pageerror', function (x) { souci('voix qui lève une erreur : erreur de page : ' + x.message); }); }
    await entrer(p, 4);
    var redire = await p.locator('#redire').isVisible();
    if (i === 0 && redire) souci(p.ou + ' : le bouton « réécouter » est montré sans voix');
    if (i > 0 && !redire) souci(p.ou + ' : le bouton « réécouter » manque');
    e = await jouerNumero(p, 4, 1, [2], i === 0 && DOSSIER ? { prefixe: 'sans-voix-4', vus: {}, aides: {}, justes: { unune: 1, quelun: 1 } } : null); k = await carton(p);
    if (!e || k.etoiles !== 2) souci(p.ou + ' : à 4 ans, le numéro ne se joue pas jusqu’au bout');
    if (i >= 2) {
      var dits = await p.evaluate(function () { return window.__dits; });
      if (!dits.some(function (d) { return /^Un, ou une|^Touche ce qui va avec/.test(d); }) || !dits.some(function (d) { return /^On dit/.test(d); }) || !dits.some(function (d) { return /À retenir/.test(d); })) souci(p.ou + ' : la consigne, l’aide ou la règle à retenir n’est pas dite (' + dits.slice(0, 4).join(' / ') + ')');
      if (dits.some(function (d) { return /[«»]|undefined/.test(d); })) souci(p.ou + ' : texte mal dit');
    }
    await p.context().close();
  }

  // paquet.js manquant : le jeu marche, sans paquet annoncé
  p = await ouvrir(nav, T, { nom: 'sans paquet.js', memoire: vide, sansPaquet: true });
  if (await p.evaluate(function () { return typeof window.Paquet; }) !== 'undefined') souci(p.ou + ' : paquet.js n’a pas été bloqué');
  await entrer(p, 7); e = await jouerNumero(p, 7, 0, [4], null); k = await carton(p);
  if (!e || k.etoiles !== 2 || k.paquet) souci(p.ou + ' : sans paquet.js ' + JSON.stringify(k));
  if (await p.evaluate(function () { return JSON.parse(localStorage.getItem('cirque-mots')).faits[7].ponctuation; }) !== 2) souci(p.ou + ' : la réussite n’est pas gardée sans paquet.js');
  await p.context().close();
  // avec paquet.js : l'appel est Paquet.donner(âge, raison), une seule fois par numéro
  p = await ouvrir(nav, T, { nom: 'appel du paquet', memoire: vide, avant: function () { window.__appels = []; var t = setInterval(function () { if (window.Paquet && !window.Paquet.__vu) { var d = window.Paquet.donner; window.Paquet.donner = function (a, r) { window.__appels.push(a + '|' + r); return d.apply(this, arguments); }; window.Paquet.__vu = 1; clearInterval(t); } }, 1); } });
  await p.evaluate(function () { if (window.Paquet && !window.Paquet.__vu) { var d = window.Paquet.donner; window.Paquet.donner = function (a, r) { window.__appels.push(a + '|' + r); return d.apply(this, arguments); }; window.Paquet.__vu = 1; } });
  await entrer(p, 4); await jouerNumero(p, 4, 0, [], null);
  var appels = await p.evaluate(function () { return window.__appels; });
  if (appels.join() !== '4|cirque-mots-4-familles') souci(p.ou + ' : Paquet.donner appelé ainsi : ' + appels.join(' ; '));
  await p.context().close();

  // variété : d'une partie à l'autre, ni les exercices ni l'ordre des réponses ne sont les mêmes
  p = await ouvrir(nav, T, { nom: 'variété', memoire: JSON.stringify({ son: false, faits: { 4: { 'un-une': 3, 'le-la': 3, plusieurs: 3, familles: 3, contraires: 3, intrus: 3, 'le-la-les': 3, rimes: 3 }, 7: { ponctuation: 3, natures: 3, verbe: 3, sujet: 3, feminin: 3, pluriel: 3, accords: 3, present: 3, 'etre-avoir': 3, temps: 3 } } }) });
  for (var a = 0; a < 2; a++) {
    var age = a ? 7 : 4;
    await entrer(p, age);
    var nb = await p.locator('.affiche').count();
    for (var im = 0; im < nb; im++) {
      var series = [], premieres = [];
      for (var essai = 0; essai < 4; essai++) {
        await avancer(p, 400); await toucher(p, '.affiche[data-i="' + im + '"]'); await avancer(p, 400);
        var t = await p.evaluate(function () { var e = window.__cirque.etat; return { file: JSON.stringify(e.file), q: (e.q.options.map ? e.q.options.map(function (o) { return o.t || o.img || o.malle; }).join('|') : '') + '#' + JSON.stringify(e.q.item) }; });
        series.push(t.file); premieres.push(t.q);
        await toucher(p, '#maison');
      }
      if (series.filter(function (x) { return x === series[0]; }).length > 1 && series.every(function (x) { return x === series[0]; })) souci(p.ou + ' ' + age + ' ans numéro ' + (im + 1) + ' : quatre parties identiques');
      if (series.filter(function (x, j) { return series.indexOf(x) === j; }).length < 3) souci(p.ou + ' ' + age + ' ans numéro ' + (im + 1) + ' : les parties se répètent');
    }
    await avancer(p, 400); await toucher(p, '#changer'); await avancer(p, 400);
  }
  await p.context().close();
  console.log('  ok  cas particuliers');
}

/* ───────────── la planche des images de 4 ans ───────────── */
async function planche(nav) {
  if (!DOSSIER) return;
  var p = await ouvrir(nav, { nom: 'planche', w: 1180, h: 1500 }, {});
  await p.evaluate(function () {
    var D = window.Cirque, G = window.Dessins, noms = Object.keys(D.NOMS), contraires = [];
    D.CONTRAIRES.forEach(function (c) { contraires.push(c[0]); contraires.push(c[1]); });
    var carte = function (id, t) { return '<figure style="margin:0;width:118px;text-align:center;font:700 17px/1.1 sans-serif;color:#2b2140"><div style="width:100px;height:100px;margin:auto">' + G.img(id) + '</div>' + t + '</figure>'; };
    document.body.innerHTML = '<div style="position:fixed;inset:0;overflow:auto;background:#fff6e3;padding:16px;display:flex;flex-wrap:wrap;gap:14px 6px;align-content:flex-start">' +
      noms.map(function (m) { return carte(m, (D.NOMS[m].g === 'm' ? 'un ' : 'une ') + m); }).join('') + contraires.map(function (c) { return carte('c-' + c, c); }).join('') +
      ['clown', 'balle', 'quilles', 'cerceau', 'baguette', 'billet', 'tigre', 'chapiteau'].map(function (c) { return carte(c, c); }).join('') + '</div>';
  });
  await capture(p, 'planche-de-toutes-les-images');
  await p.context().close();
}

(async function () {
  if (DOSSIER) fs.mkdirSync(DOSSIER, { recursive: true });
  var nav = await chromium.launch(), illustres = [], t0 = Date.now();
  try {
    for (var t = 0; t < TAILLES.length; t++) {
      console.log('\n=== ' + TAILLES[t].nom + ' ===');
      var t1 = Date.now(), chrono = function (quoi) { console.log('      (' + quoi + ' : ' + Math.round((Date.now() - t1) / 1000) + ' s)'); t1 = Date.now(); };
      // une page par étape, toutes ensemble : le robot attend surtout les minuteries, il ne charge pas la machine
      var lots = ETAPES.map(function (x) { return [x]; });
      var T = TAILLES[t], ill = T.nom === '1180x820' ? illustres : null;
      await Promise.all(lots.map(function (l) { return toutJouer(nav, T, 'repli', l); })); chrono('partie');
      if (!process.env.SANS_REVUE) { await Promise.all(lots.map(function (l) { return revue(nav, T, ill, l); })); chrono('revue'); }
      await toutJouer(nav, T, 'web', ETAPES.slice(0, 1)); chrono('partie avec la police du web');
    }
    if (process.env.SANS_CAS) { await nav.close(); fin(); }
    console.log('\n=== cas particuliers (1180x820) ===');
    var ang = await ouvrir(nav, { nom: 'langue', w: 1180, h: 820 }, {}), en = await ang.evaluate(function () { return !!window.Cirque.EN; }); await ang.context().close();
    if (en) notes.push('les cas particuliers (sauvegarde, voix, doubles touchers) ne dépendent pas de la langue : ils se jouent sur la page française'); else await particuliers(nav);
    await planche(nav);
  } catch (e) { souci('le scénario s’est arrêté : ' + (e && e.stack || e)); }
  await nav.close(); fin();
  function fin() {
    if (DOSSIER && illustres.length) fs.writeFileSync(path.join(DOSSIER, 'illustrations.txt'), illustres.join('\n') + '\n');
    notes.forEach(function (n) { console.log('  note : ' + n); });
    console.log('\n' + (soucis.length ? soucis.length + ' ANOMALIE(S)' : 'Aucune anomalie') + ' (' + Math.round((Date.now() - t0) / 1000) + ' s)');
    process.exit(soucis.length ? 1 : 0);
  }
})();
