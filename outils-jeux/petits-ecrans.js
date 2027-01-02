// Contrôle des jeux sur les petits téléphones : 360x640 (debout) et 667x375 (couché), là où un bouton passe facilement sous l'écran.
//   node outils-jeux/petits-ecrans.js                          tous les jeux (la liste vient de ile-des-jeux/jeux.js)
//   node outils-jeux/petits-ecrans.js jeu-metro jeu-olympiades  seulement ceux-là
//   node outils-jeux/petits-ecrans.js jeu-dessin/papier.html      un deuxième écran d'un jeu
//   options : --part=1/12 (un douzième de la liste)   --captures=DOSSIER (une image par écran)   --json=FICHIER
//             --taille=360x640   --joueur=aucun|5|9   --touches=5 (combien de touchers après l'entrée)   --ensemble=6 (pages à la fois)
// Code de sortie 1 au moindre signalement.
//
// Pour chaque jeu et chaque taille : sans joueur, puis avec un joueur de 5 ans et un de 9 ans (Joueurs.creer, sur la page joueurs/).
// On ouvre l'accueil, on entre, puis on touche comme un enfant pressé : la carte, le premier exercice. À chaque écran nouveau on signale :
//   - un bouton hors de l'écran, en largeur ou en hauteur, sans défilement possible ;
//   - un bouton à l'écran mais caché sous un autre ;
//   - un texte coupé ou hors de l'écran, une cible de moins de 44 px.
// Un signalement qui disparaît pendant les trois secondes qui suivent (animation d'entrée) n'est pas compté.
'use strict';
var fs = require('fs'), path = require('path'), C = require('./tous.js'), glMuet = require('./robot.js').glMuet;
var option = C.option, args = process.argv.slice(2), RACINE = path.join(__dirname, '..');
var TAILLES = option('taille') ? [option('taille').split('x').map(Number)] : [[360, 640], [667, 375]];
var JOUEURS = option('joueur') ? [+option('joueur') || 0] : [0, 5, 9];
var CAPTURES = option('captures'), SORTIE = option('json'), TOUCHES = +option('touches') || 5, ENSEMBLE = +option('ensemble') || 6;

/* ---------- ce qui s'exécute dans la page, en plus des outils de tous.js ---------- */
function outilsPetits() {
  var P = window.__petit = {}, CIBLES = 'button, a[href], input, select, [role="button"], [role="slider"]';
  // peut-on faire défiler, au doigt, jusqu'à cet élément ? La page elle-même ne défile pas quand html ou body cachent ce qui dépasse.
  function defile(e, axe) {
    var haut = axe === 'Y', sc = document.scrollingElement;
    for (var p = e; p && p !== document.body && p !== document.documentElement; p = p.parentElement) {
      var s = getComputedStyle(p);
      if (p !== e && /auto|scroll/.test(s['overflow' + axe]) && (haut ? p.scrollHeight > p.clientHeight + 2 : p.scrollWidth > p.clientWidth + 2)) return true;
      if (s.position === 'fixed') return false;
    }
    if ([document.documentElement, document.body].some(function (x) { return /hidden|clip/.test(getComputedStyle(x)['overflow' + axe]); })) {      // body peut défiler lui-même, si html a sa propre règle
      return false;
    }
    return haut ? sc.scrollHeight > innerHeight + 2 : sc.scrollWidth > innerWidth + 2;
  }
  // la part d'un bouton que son panneau coupe pour de bon : panneau sans défilement, ou contenu qui déborde du côté du début, où l'on ne peut pas défiler
  function coupe(e, b) {
    for (var p = e.parentElement; p && p !== document.body && p !== document.documentElement; p = p.parentElement) {
      var s = getComputedStyle(p), q = p.getBoundingClientRect(), dx = /auto|scroll/.test(s.overflowX), dy = /auto|scroll/.test(s.overflowY), l = [];
      if (/hidden|clip/.test(s.overflowX) || dx) l.push(q.left - b.left - (dx ? p.scrollLeft : 0), dx ? 0 : b.right - q.right);
      if (/hidden|clip/.test(s.overflowY) || dy) l.push(q.top - b.top - (dy ? p.scrollTop : 0), dy ? 0 : b.bottom - q.bottom);
      var pire = Math.round(Math.max.apply(null, l.concat(0))); if (pire > 5) return pire;
      if (dx || dy || s.position === 'fixed') return 0;
    } return 0;
  }
  // une fenêtre posée devant (album, message à refermer) : le bouton qui couvre est dans un panneau flottant bien plus grand que lui, où l'autre n'est pas
  function devant(a, e) {
    for (var p = a.parentElement; p && !p.contains(e); p = p.parentElement) if (/fixed|absolute/.test(getComputedStyle(p).position) && p.offsetWidth * p.offsetHeight > 3 * a.offsetWidth * a.offsetHeight) return true; return false;
  }
  function dehors(r) { return { bas: Math.round(r.bottom - innerHeight), haut: Math.round(-r.top), droite: Math.round(r.right - innerWidth), gauche: Math.round(-r.left) }; }
  function mots(d) { return Object.keys(d).filter(function (k) { return d[k] > 1; }).map(function (k) { return d[k] + ' px ' + { bas: 'en bas', haut: 'en haut', droite: 'à droite', gauche: 'à gauche' }[k]; }).join(', '); }
  // derrière une fenêtre ouverte ou un écran de fin, les boutons du fond ne comptent pas
  function voile() { var l = document.elementsFromPoint(innerWidth / 2, innerHeight / 2).filter(function (e) { return e.closest('dialog[open], [aria-modal="true"]'); }); return l.length ? l[0].closest('dialog[open], [aria-modal="true"]') : null; }
  // (un lien nu dans une ligne de sources n'est pas pour l'enfant : pas compté comme petite cible)
  P.examiner = function () {
    // un clavier AZERTY : dix touches de front ne peuvent pas faire 44 px de large sur un téléphone
    var azerty = [].filter.call(document.querySelectorAll('button'), function (b) { return /^[A-Z]$/.test(b.textContent.trim()) && b.offsetWidth; }).length >= 20;
    // de même une rangée d'étapes trop nombreuses pour l'écran : seule leur hauteur compte ; et une grille de six rangées, sur un téléphone couché : 40 px suffisent
    var serres = [].filter.call(document.querySelectorAll('button'), function (b) {
      var h = b.offsetHeight, w = b.offsetWidth;
      return w < 44 && w >= 30 && h >= 44 && b.parentElement.children.length * 44 > innerWidth || h < 44 && h >= 40 && w >= 40 && b.parentElement.parentElement.children.length * 44 > innerHeight - 120; }).map(function (b) { return ' : ' + __tous.nom(b); });
    var l = __tous.examiner(), v = voile(), r = l.graves.concat(l.doutes.filter(function (t) { return t.indexOf('sort de l’écran') !== 0 && !/^cible de \d+×\d+ : a «/.test(t) && !(t.indexOf('cible de') === 0 && serres.some(function (n) { return t.indexOf(n) > 0; })) && !(azerty && /^cible de \d+×\d+ : button « [A-Z] »/.test(t)) && !/^texte hors de l’écran : [^a-zà-ÿ0-9]*$/i.test(t); })), vus = [];
    document.querySelectorAll(CIBLES).forEach(function (e) {
      if (!__tous.vu(e) || e.disabled || (v && !v.contains(e)) || e.closest('[inert], [aria-hidden="true"]')) return;
      if (e.matches('input') && e.labels && e.labels.length) return;
      var b = e.getBoundingClientRect(), d = dehors(b);
      if (/^(skip|saut|evitement)/.test(e.className) || (d.haut >= b.height && b.height < 60)) return;                    // le lien « aller au contenu », rangé au-dessus
      if ((d.bas > 1 || d.haut > 1) && !defile(e, 'Y')) { r.push('bouton hors de l’écran : ' + __tous.nom(e) + ' (' + mots({ bas: d.bas, haut: d.haut }) + ')'); return; }
      if ((d.droite > 1 || d.gauche > 1) && !defile(e, 'X')) { r.push('bouton hors de l’écran : ' + __tous.nom(e) + ' (' + mots({ droite: d.droite, gauche: d.gauche }) + ')'); return; }
      var c = e instanceof SVGElement ? 0 : coupe(e, b); if (c) { r.push('bouton coupé par son panneau : ' + __tous.nom(e) + ' (' + c + ' px)'); return; }
      if (!(e instanceof SVGElement) && d.bas <= 0 && d.haut <= 0) vus.push([e, b]);
    });
    vus.forEach(function (x) {      // caché : son centre répond pour un autre bouton
      var c = document.elementFromPoint(x[1].left + x[1].width / 2, x[1].top + x[1].height / 2), a = c && c.closest(CIBLES);
      if (a && a !== x[0] && !a.contains(x[0]) && !x[0].contains(a) && !devant(a, x[0]) && a.offsetWidth * a.offsetHeight < innerWidth * innerHeight * .6) r.push('bouton caché : ' + __tous.nom(x[0]) + ' sous ' + __tous.nom(a));
    });
    document.querySelectorAll('body *').forEach(function (e) {      // tous.js ne regarde les textes qu'en largeur
      if (e.closest('svg, [aria-hidden="true"], button, a, [role="button"]') || /SCRIPT|STYLE|OPTION|CANVAS/.test(e.tagName) || (v && !v.contains(e)) || ![].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.data.trim(); }) || !__tous.vu(e)) return;
      var s = getComputedStyle(e); if (s.clip !== 'auto' || s.clipPath !== 'none') return;
      var g = document.createRange(); g.selectNodeContents(e); var q = g.getBoundingClientRect(), d = dehors(q); if (q.width < 3 || !/[a-zà-ÿ0-9]/i.test(e.textContent)) return;      // un nuage en emoji peut sortir du ciel
      if (d.haut >= q.height || Math.max(d.bas, d.haut) <= Math.max(3, parseFloat(s.fontSize) * .3) || defile(e, 'Y')) return;
      r.push('texte hors de l’écran : « ' + e.textContent.trim().replace(/\s+/g, ' ').slice(0, 40) + ' » (' + mots({ bas: d.bas, haut: d.haut }) + ')');
    });
    return r;
  };
  P.entree = function (age) {      // avec un joueur, son entrée dit « Jouer »
    var a = age && age < 6 ? 4 : 7;
    return __tous.age(a) || [].filter.call(document.querySelectorAll('[data-entree], #age' + a), __tous.vu)[0] || null;
  };
  // l'écran, sans les nombres qui bougent : ce qui se voit comme grandes parties et comme boutons
  P.ecran = function () { return (document.body.dataset.ecran || '') + '|' + location.hash + '|' + [].filter.call(document.querySelectorAll('section, dialog, main > *, body > div'), __tous.vu).map(function (e) { return e.id; }).join(',') + '|' + [].filter.call(document.querySelectorAll('button'), __tous.vu).length; };
}

/* ---------- un jeu ---------- */
function suivre(jeu) {            // ce qu'on sait d'un jeu : il est en 3D ou non, ce qu'on y a vu, les essais qui restent
  var vus = {}, src = C.source(jeu);
  function note(ou, quoi) {       // le même défaut à quelques pixels près ne s'écrit qu'une fois
    var cle = quoi.replace(/\d+ px/g, 'N px').replace(/^cible de \d+×\d+/, 'cible'); vus[cle] = vus[cle] || { quoi: quoi, ou: [] }; if (vus[cle].ou.indexOf(ou) < 0) vus[cle].ou.push(ou);
  }
  return { jeu: jeu, en3d: /WebGLRenderer|three(\.|-)/.test(src), ages: /data-age|\bage4\b/.test(src), ecrans: 0, reste: TAILLES.length * JOUEURS.length, debut: 0, note: note, defauts: function () { return Object.keys(vus).map(function (c) { return vus[c]; }); } };
}
async function essayer(nav, base, J, taille, age, etats) {
  var jeu = J.jeu, en3d = J.en3d, note = J.note, w = taille[0], h = taille[1], ou = w + 'x' + h + (age ? ' joueur ' + age + ' ans' : ' sans joueur'), ctx = null;
  try {
    ctx = await nav.newContext({ viewport: { width: w, height: h }, deviceScaleFactor: 1, hasTouch: true, isMobile: true, storageState: etats[age] });
    await polices(ctx, base); await ctx.addInitScript(C.outilsPage); await ctx.addInitScript(outilsPetits); if (en3d) await ctx.addInitScript(glMuet);
    var p = await ctx.newPage(); p.setDefaultTimeout(20000); p.on('dialog', function (d) { d.dismiss().catch(function () {}); });
    await p.goto(C.adresse(base, jeu), { waitUntil: 'load', timeout: 60000 });
    await p.waitForFunction(function (a) { return __petit.entree(a); }, age, { timeout: en3d && J.ages ? 60000 : 3000, polling: 150 }).catch(function () {});
    await C.pause(en3d ? 700 : 400);
    var regarder = async function (nom) {
      var l = null;
      for (var i = 0; i < 6; i++) { var m = await p.evaluate(function () { return __petit.examiner(); }), s = m.map(function (x) { return x.replace(/\d+ px/g, ''); }); l = l ? l.filter(function (x) { return s.indexOf(x.replace(/\d+ px/g, '')) >= 0; }) : m; if (!l.length) break; await C.pause(500); }
      l.forEach(function (x) { note(ou + ', ' + nom, x); }); J.ecrans++;
      if (CAPTURES) {
        if (en3d) { await p.evaluate(function () { window.__dessine = true; }); await C.pause(700); }
        await p.screenshot({ path: path.join(CAPTURES, C.nomFichier(jeu) + '_' + w + '_' + (age || 0) + '_' + nom + '.jpg'), type: 'jpeg', quality: 70, timeout: 60000 }).catch(function () {});
      }
      if (en3d) await p.evaluate(function () { window.__dessine = false; });
    };
    await regarder('accueil');
    var e = (await p.evaluateHandle(function (a) { return __petit.entree(a); }, age)).asElement(), avant = await p.evaluate(function () { return __petit.ecran(); });
    var chemin = (C.ENTREES[jeu] || []).slice(0, age ? 99 : 1);      // sans joueur, il faudrait écrire son prénom : on s'arrête à cet écran
    for (var g = 0; g < chemin.length; g++) {
      var pc = await (await p.waitForFunction(C.viser, chemin[g], { timeout: 60000, polling: 200 })).jsonValue(); await p.touchscreen.tap(pc.x, pc.y); await C.pause(1200);
      avant = await p.evaluate(function () { return __petit.ecran(); }); await regarder('entree' + (g + 1));
    }
    if (e && !chemin.length) {
      await e.evaluate(function (x) { x.scrollIntoView({ block: 'nearest' }); }); var pt = await e.evaluate(function (x) { return __tous.atteint(x); });
      if (pt) await p.touchscreen.tap(pt[0], pt[1]); else await e.evaluate(function (x) { x.click(); });      // hors de l'écran : déjà signalé, on entre quand même pour voir la suite
      await C.pause(en3d ? 1800 : 900);
    }
    for (var i = 0; i <= TOUCHES; i++) {
      if (p.url().indexOf(C.adresse(base, jeu)) !== 0) break;
      await p.waitForFunction(function () { return document.body && document.readyState !== 'loading' && window.__petit; }, null, { timeout: 20000 });      // a button may have reloaded the page (the other language's course)
      var la = await p.evaluate(function () { return __petit.ecran(); });
      if (la !== avant) { avant = la; await regarder(i ? 'suite' + i : 'entree'); }
      if (i === TOUCHES) break;
      var c = await p.evaluate(function () { return __tous.suivant(); }); if (c) await p.touchscreen.tap(c.x, c.y); await C.pause(en3d ? 1200 : 700);
    }
  } catch (x) { note(ou, 'essai interrompu : ' + String(x.message).split('\n')[0]); }
  if (ctx) await ctx.close().catch(function () {});
}
// comme tous.js : la police vient du dépôt, aucun autre site n'est appelé
function polices(ctx, base) {
  return ctx.route(function (u) { return u.origin !== base; }, function (r) {
    var u = r.request().url(); if (/fonts\.googleapis\.com/.test(u)) return r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + base + '/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' });
    if (/^(data|blob):/.test(u)) return r.continue(); r.abort();
  });
}
async function joueur(nav, base, age) {      // la mémoire d'un navigateur où ce joueur existe
  var ctx = await nav.newContext(), p = await ctx.newPage(); await polices(ctx, base);
  await p.goto(base + '/joueurs/', { waitUntil: 'load' }); await p.waitForFunction(function () { return window.Joueurs; });
  var fait = await p.evaluate(function (a) { return !!Joueurs.creer({ nom: 'Essai', perso: 'renard', couleur: Joueurs.COULEURS[0], age: a }); }, age);
  if (!fait) throw new Error('le joueur de ' + age + ' ans n’a pas pu être créé');
  var e = await ctx.storageState(); await ctx.close(); return e;
}

(async function () {
  var liste = args.filter(function (x) { return x[0] !== '-'; }).map(function (x) { return x.replace(/\/$/, ''); }), part = option('part').split('/').map(Number);
  if (!liste.length) liste = C.dossiers(); if (part[1]) liste = liste.filter(function (_, i) { return i % part[1] === part[0] - 1; });
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var s = await C.serveur(), base = 'http://127.0.0.1:' + s.address().port, pw = require('playwright'), res = [], file = [], etats = {};
  function lancer() { return pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] }); }
  var nav0 = await lancer(); for (var i = 0; i < JOUEURS.length; i++) if (JOUEURS[i]) etats[JOUEURS[i]] = await joueur(nav0, base, JOUEURS[i]); await nav0.close();
  liste.map(suivre).forEach(function (J) { TAILLES.forEach(function (t) { JOUEURS.forEach(function (a) { file.push([J, t, a]); }); }); });
  await Promise.all(Array.from({ length: Math.min(ENSEMBLE, file.length) }, async function () {
    var nav = await lancer(), x;
    while ((x = file.shift())) {
      var J = x[0]; J.debut = J.debut || Date.now(); await essayer(nav, base, J, x[1], x[2], etats); if (--J.reste) continue;
      var r = { jeu: J.jeu, ecrans: J.ecrans, defauts: J.defauts() }; res.push(r);
      console.log((r.defauts.length ? '✗ ' : '✓ ') + r.jeu + ' : ' + r.ecrans + ' écrans (' + Math.round((Date.now() - J.debut) / 1000) + ' s)' + r.defauts.map(function (x) { return '\n    ✗ ' + x.quoi + '  [' + x.ou.slice(0, 3).join(' ; ') + (x.ou.length > 3 ? ' ; et ' + (x.ou.length - 3) + ' autres écrans' : '') + ']'; }).join(''));
      if (SORTIE) fs.writeFileSync(SORTIE, JSON.stringify(res, null, 1));
    }
    await nav.close();
  }));
  s.close(); var n = res.filter(function (r) { return r.defauts.length; }).length;
  console.log('\n' + res.length + ' jeux contrôlés, ' + n + ' avec au moins un signalement.'); process.exit(n ? 1 : 0);
})();
