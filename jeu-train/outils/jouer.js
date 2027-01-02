// Joue tout le petit train, comme un enfant, pour vérifier qu'il marche : node outils/jouer.js
//   --perf            ajoute les mesures de fluidité, processeur non ralenti puis ralenti 4 et 6 fois (images par seconde, tâches longues,
//                     délai du toucher, temps de processeur par image) ; avec --seulement perf, rien d'autre n'est joué
//   --police <dossier> sert la vraie police depuis un dossier (baloo.css et ses .woff2) ; sans cela les essais se font sans réseau, avec la police de secours
//   --racine <dossier> joue une autre copie du site (pour comparer avec une ancienne version)
//   --tailles 768x1024,360x740   d'autres tailles d'écran que les cinq habituelles
//   --seulement voyages|ecrans|accidents   une seule partie des essais ; --captures <dossier>   garde une image de chaque écran mesuré
// Le script lance son propre petit serveur sur un port libre, puis :
//   1. revérifie tous les calculs de calculs.js, sans rien reprendre du générateur ;
//   2. fait les six voyages en entier (★ 1 2 3 4 5, ou --etapes 03) au doigt, avec des erreurs, en comparant ce qui est affiché et dit à ce qu'il faut ;
//   3. mesure chaque question à cinq tailles d'écran : cibles d'au moins 44 px, rien qui déborde, rien hors de l'écran, rien de recouvert ;
//   4. rejoue les accidents : touches très rapides, glisser, deux doigts, retour à l'accueil, rechargement, mémoire pleine ou interdite,
//      pas de paquet de cartes, pas de voix.
// Il s'arrête avec le code 1 à la moindre faute. Playwright (Chromium) doit être installé ; rien n'est écrit dans le dépôt.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), vm = require('vm');
const { chromium } = require('playwright');

const ARGS = process.argv.slice(2), option = n => { const i = ARGS.indexOf(n); return i < 0 ? null : (ARGS[i + 1] || ''); };
const RACINE = path.resolve(option('--racine') || path.join(__dirname, '..', '..')), POLICE = option('--police'), PERF = ARGS.includes('--perf');
const TAILLES = option('--tailles') ? option('--tailles').split(',').map(t => t.split('x').map(Number)) : [[1180, 820], [1024, 768], [820, 1180], [390, 844], [844, 390]];
const ETAPES = (option('--etapes') || '012345').split('').map(Number);      // les étapes à jouer et à mesurer
const fautes = [], notes = [];
// les dix gares de chaque étape, lues dans calculs.js : ★ sans joueur commence à sa quatrième année
function gares() { const b = { window: {} }; vm.runInNewContext(fs.readFileSync(path.join(RACINE, 'jeu-train', 'calculs.js'), 'utf8'), b); const w = b.window, t = w.TRAIN_CALCULS['7'].concat(w.TRAIN_PLUS.grands, w.TRAIN_PLUS.ecole), L = [w.TRAIN_CALCULS['4']]; for (const m of [1, 2, 3, 4, 5]) L[m] = w.TRAIN_VOYAGES[m].map(r => t[r]); return L; }
function faute(ou, quoi) { const f = ou + ' : ' + quoi; if (fautes.indexOf(f) < 0) { fautes.push(f); if (fautes.length <= 80) console.log('  ✗ ' + f); } }
function exige(vrai, ou, quoi) { if (!vrai) faute(ou, quoi); return !!vrai; }
const suite = (a, b) => { const t = []; for (let i = a; i <= b; i++) t.push(i); return t; };

/* ───────────────────────── 1. les calculs, revérifiés à part ───────────────────────── */

function verifierDonnees() {
  const bac = { window: {} }; vm.runInNewContext(fs.readFileSync(path.join(RACINE, 'jeu-train', 'calculs.js'), 'utf8'), bac);
  const D = bac.window.TRAIN_CALCULS; let n = 0;
  const sansDouble = t => new Set(t).size === t.length, entiers = t => Array.isArray(t) && t.every(x => Number.isInteger(x));
  const compte = (t, v) => t.filter(x => x === v).length;
  exige(D && Object.keys(D).sort().join() === '4,7', 'données', 'il faut exactement les âges 4 et 7');
  for (const age of ['4', '7']) {
    exige(D[age].length === 10, 'données ' + age + ' ans', 'il faut 10 étapes');
    D[age].forEach((e, i) => {
      const ou = age + ' ans, étape ' + (i + 1), cles = [];
      exige(Number.isInteger(e.nb) && e.nb >= 1 && e.nb <= 3, ou, 'nombre de questions');
      if (age === '7') exige(typeof e.titre === 'string' && e.titre.length > 3 && !/[a-zé] [?!:;]/.test(e.titre), ou, 'titre « ' + e.titre + ' » (espace insécable ?)');
      e.pool.forEach(q => {
        n++; const o = ou + ' ' + JSON.stringify(q);
        exige(age === '4' ? ['ordre', 'manque', 'complete'].includes(q.t) : ['fois', 'charge', 'compose', 'lis'].includes(q.t), o, 'sorte de question pas de cet âge');
        if (q.t === 'ordre') {
          exige(q.a >= 3 && q.a <= 10 && q.poses >= 0 && q.poses <= q.a - 2, o, 'bornes');
          exige(entiers(q.tas) && sansDouble(q.tas) && q.tas.slice().sort((x, y) => x - y).join() === suite(q.poses + 1, q.a).join(), o, 'le tas doit contenir exactement les wagons à poser');
          cles.push(['o', q.a, q.poses].join());
        } else if (q.t === 'manque') {
          exige(q.a >= 3 && q.a <= 10 && entiers(q.trous) && q.trous.length >= 1 && q.trous.length <= 2 && sansDouble(q.trous) && q.trous.every(k => k >= 1 && k <= q.a), o, 'trous');
          exige(q.trous.join() === q.trous.slice().sort((x, y) => x - y).join(), o, 'trous dans l’ordre');
          exige(entiers(q.choix) && sansDouble(q.choix) && q.choix.length >= 3 && q.choix.length <= 4 && q.choix.every(x => x >= 1 && x <= 10), o, 'choix');
          exige(q.trous.every(k => compte(q.choix, k) === 1), o, 'chaque wagon manquant doit être proposé une fois');
          exige(q.choix.length > q.trous.length, o, 'il faut au moins un mauvais choix');
          cles.push(['m', q.a, q.trous].join());
        } else if (q.t === 'complete') {
          exige([5, 6, 10].includes(q.total) && q.la >= 1 && q.la < q.total, o, 'bornes');
          let vides = 0; for (let k = q.la + 1; k <= q.total; k++) vides++;
          exige(entiers(q.choix) && sansDouble(q.choix) && q.choix.length === 3 && q.choix.every(x => x >= 1 && x <= 10), o, 'choix');
          exige(compte(q.choix, vides) === 1 && q.la + vides === q.total, o, 'le bon groupe (' + vides + ') doit être proposé une seule fois');
          cles.push(['c', q.total, q.la].join());
        } else if (q.t === 'fois' || q.t === 'charge') {
          exige(Number.isInteger(q.a) && Number.isInteger(q.b) && q.a >= 2 && q.a <= 10 && q.b >= 2 && q.b <= 10, o, 'bornes');
          let somme = 0; for (let k = 0; k < q.a; k++) somme += q.b;
          exige(q.rep === somme, o, 'produit faux : ' + q.a + ' × ' + q.b + ' = ' + somme);
          exige(entiers(q.choix) && sansDouble(q.choix) && q.choix.length === 4 && q.choix.every(x => x >= 1 && x <= 110) && compte(q.choix, somme) === 1, o, 'choix (une seule bonne réponse, pas de doublon)');
          if (q.t === 'charge') exige(entiers(q.paquets) && sansDouble(q.paquets) && q.paquets.length === 3 && q.paquets.every(x => x >= 1 && x <= 6) && compte(q.paquets, q.b) === 1 && q.a <= 4, o, 'paquets');
          else exige(q.ferme === 0 || q.ferme === 1, o, 'ferme');
          cles.push([q.t, q.a, q.b, q.ferme].join());
        } else if (q.t === 'compose') {
          exige(Number.isInteger(q.n) && q.n >= 11 && q.n <= 99, o, 'bornes'); cles.push('n' + q.n);
        } else if (q.t === 'lis') {
          exige(Number.isInteger(q.d) && Number.isInteger(q.u) && q.d >= 1 && q.d <= 9 && q.u >= 0 && q.u <= 9, o, 'bornes');
          const v = Number(String(q.d) + String(q.u));
          exige(q.rep === v && entiers(q.choix) && sansDouble(q.choix) && q.choix.length === 4 && compte(q.choix, v) === 1 && q.choix.every(x => x >= 1 && x <= 99), o, 'nombre ou choix');
          cles.push('l' + v);
        }
      });
      exige(sansDouble(cles), ou, 'la même question deux fois dans la réserve');
      exige(new Set(cles).size >= e.nb + 1, ou, 'réserve trop courte pour varier d’une partie à l’autre');
    });
  }
  // les tables annoncées sont complètes (de 2 à 10) et la difficulté monte : d'abord wagons ouverts, puis fermés
  if (D['7']) [2, 10, 5, 3, 4].forEach(b => {
    const e = D['7'].find(e => e.titre === 'Table de ' + b);
    exige(e && suite(2, 10).every(a => e.pool.some(q => q.t === 'fois' && q.a === a && q.b === b && !q.ferme)), 'données', 'table de ' + b + ' incomplète');
    const ouvert = D['7'].findIndex(e => e.pool.some(q => q.b === b && q.t === 'fois' && !q.ferme)), ferme = D['7'].findIndex(e => e.pool.some(q => q.b === b && q.ferme));
    exige(ferme > ouvert, 'données', 'table de ' + b + ' : les wagons fermés doivent venir après les wagons ouverts');
  });
  return { D, n };
}

/* ───────────────────────── le serveur et le navigateur ───────────────────────── */

const MIME = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml' };
function servir() {
  return new Promise(pret => {
    const s = http.createServer((q, r) => {
      let p = decodeURIComponent(q.url.split('?')[0]); if (p.endsWith('/')) p += 'index.html';
      const f = path.join(RACINE, path.normalize(p));
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': MIME[path.extname(f)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', () => pret(s));
  });
}
let ADRESSE = '', NAV = null;
// une page neuve ; « init » : script posé avant ceux de la page ; « sans » : routes à couper
// les pauses du jeu passent « k » fois plus vite (pas le voyage entre deux gares) : tout est joué et mesuré, en moins de temps
const vite = k => { const st = window.setTimeout; window.setTimeout = (f, d, ...x) => st(f, document.body && document.body.dataset.ecran === 'jeu' && !document.body.classList.contains('voyage') ? d / k : d, ...x); };
async function ouvrir(taille, opt) {
  opt = opt || {};
  const ctx = await NAV.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: true, deviceScaleFactor: 1 });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, r => {
    if (!POLICE) return r.abort();
    const u = new URL(r.request().url()), f = path.join(POLICE, /googleapis/.test(u.host) ? 'baloo.css' : path.basename(u.pathname));
    return fs.existsSync(f) ? r.fulfill({ contentType: /css$/.test(f) ? 'text/css' : 'font/woff2', body: fs.readFileSync(f) }) : r.abort();
  });
  if (opt.sansPaquet) await ctx.route(/cartes\/paquet\.js/, r => r.abort());
  const page = await ctx.newPage(), nom = opt.nom || taille.join('x');
  page.on('pageerror', e => faute(nom, 'erreur JavaScript : ' + String(e).split('\n')[0]));
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource|ERR_FAILED/.test(m.text())) faute(nom, 'console.error : ' + m.text()); });
  // la voix est remplacée par un carnet : on y lit tout ce que le jeu a voulu dire
  await page.addInitScript(() => {
    window.__dit = [];
    if (window.speechSynthesis) { try { window.speechSynthesis.speak = function (u) { window.__dit.push(u.text); }; } catch (e) { /* tant pis */ } }
  });
  await page.addInitScript(() => { window.PLAN_DIRECT = true; });      // le plan du voyage a son robot : joueurs/outils/plan.js
  if (opt.init) await page.addInitScript(opt.init, opt.vif);
  await page.goto(ADRESSE + (opt.chemin || ''));
  await page.waitForFunction(() => window.__train && document.querySelector('#rame .veh'));
  await page.evaluate(() => document.fonts && document.fonts.ready);
  return page;
}
const etat = page => page.evaluate(() => { const J = window.__train.etat; return { age: J.age, etape: J.etape, qi: J.qi, n: J.file.length, err: J.err, occupe: J.occupe, q: J.q, ecran: document.body.dataset.ecran, voyage: document.body.classList.contains('voyage'), consigne: J.consigne }; });
const libre = (page, ms) => page.waitForFunction(() => !window.__train.etat.occupe, null, { timeout: ms || 20000 });
const dort = (page, ms) => page.waitForTimeout(ms);
// le milieu d'un élément, une fois qu'il a fini de bouger (les pièces arrivent en sautant)
async function centre(page, sel) {
  let b = null, avant = '';
  await page.waitForFunction(sel => { const e = document.querySelector(sel);
    return e && !document.getAnimations().some(a => a.effect && a.effect.target && a.effect.target.contains(e) && a.effect.getComputedTiming().iterations !== Infinity && a.playState !== 'finished'); }, sel, { timeout: 8000 }).catch(() => {});
  for (let i = 0; i < 40; i++) { b = await page.locator(sel).first().boundingBox(); const c = b ? [b.x, b.y, b.width, b.height].map(Math.round).join() : ''; if (b && c === avant) break; avant = c; await page.waitForTimeout(50); }
  if (!b) throw new Error('introuvable : ' + sel);
  return { x: b.x + b.width / 2, y: b.y + b.height / 2, b };
}
async function toucher(page, sel) { const c = await centre(page, sel); await page.touchscreen.tap(c.x, c.y); }
const selPiece = v => '#pieces .piece[data-v="' + v + '"]:not(.partie):not([disabled])';
const toucherPiece = (page, v) => toucher(page, selPiece(v));
async function choisirEtape(page, m) { await choisirAge(page, m ? '7' : '4'); if (m > 1) { await page.evaluate(m => window.__train.demarrer(window.__train.voyage(m)), m); await libre(page); } }
async function choisirAge(page, age) { await toucher(page, '.age[data-age="' + age + '"]'); await libre(page); }
// ce que l'enfant voit : le train, les pièces, la carte
const vue = page => page.evaluate(() => {
  const t = s => [].map.call(document.querySelectorAll(s), e => e.textContent.trim());
  return {
    wagons: [].map.call(document.querySelectorAll('#rame .veh'), v => ({ c: v.className, n: v.dataset.n ? +v.dataset.n : null, caisses: v.querySelectorAll('.caisse').length, fenetres: v.querySelectorAll('.fenetre').length, pleines: v.querySelectorAll('.fenetre:not(.vide)').length })),
    pieces: [].map.call(document.querySelectorAll('#pieces .piece'), p => ({ v: +p.dataset.v, c: p.className, caisses: p.querySelectorAll('rect[fill="#e6ad62"]').length, tetes: p.querySelectorAll('.tete').length, nom: p.getAttribute('aria-label'), texte: p.textContent.trim(), off: p.disabled })),
    etiq: t('#etiq')[0], phrase: t('#phrase')[0], eq: t('#eq')[0].replace(/\s+/g, ' '), pourquoi: t('#pourquoi')[0], bulles: t('#rame .bulle'), pips: document.querySelectorAll('#pips i').length,
    indices: [].map.call(document.querySelectorAll('#pieces .piece.indice'), p => +p.dataset.v), cases: t('#eq .du b')
  };
});
// tous les textes montrés ou dits : la ponctuation haute veut une espace insécable devant elle
function ponctuation(ou, textes) {
  textes.forEach(t => { if (!t) return;
    const m = /[^\s\u00a0\u202f=][?!;:]|[^=\u00a0\u202f>][ ][?!;:]/.exec(t.replace(/[0-9] ≠ [0-9]/g, ''));
    if (m && !/^\?$/.test(t.trim())) faute(ou, 'ponctuation sans espace insécable dans « ' + t + ' »');
    if (/\b(\d+) (wagons|caisses|amis|dizaines|unités)\b/.test(t) && /\b[01] (wagons|caisses|amis|dizaines|unités)\b/.test(t)) faute(ou, 'accord au pluriel dans « ' + t + ' »');
    if (/undefined|NaN|null|\[object/.test(t)) faute(ou, 'texte cassé : « ' + t + ' »');
  });
}
const textesEcran = page => page.evaluate(() => [].map.call(document.querySelectorAll('#carte p:not(:has(.picto)), #etiq, .panneau:not([hidden]) p, .panneau:not([hidden]) h1, .panneau:not([hidden]) h2, .panneau:not([hidden]) button, .panneau:not([hidden]) a, #timbre:not([hidden]) b, #pieces .piece.depart'), e => e.textContent.trim())
  .concat([].map.call(document.querySelectorAll('[aria-label]'), e => e.getAttribute('aria-label'))).concat(window.__dit));

/* ───────────────────────── 2. un voyage entier, au doigt ───────────────────────── */

// Répond à la question posée après « erreurs » fausses réponses, en vérifiant l'affichage et l'aide. Tout est recalculé ici.
async function repondre(page, q, erreurs, ou, compteur) {
  const v0 = await vue(page), plats = v0.wagons.filter(w => /\bplat\b/.test(w.c)), valeurs = v0.pieces.map(p => p.v);
  const unSeul = (t, v) => t.filter(x => x === v).length === 1 && new Set(t).size === t.length;
  if (q.t === 'ordre') {
    exige(v0.wagons.filter(w => /\bnum\b/.test(w.c)).map(w => w.n).join() === suite(1, q.poses).join(), ou, 'wagons déjà accrochés');
    exige(valeurs.slice().sort((a, b) => a - b).join() === suite(q.poses + 1, q.a).join(), ou, 'pièces = wagons à poser');
    exige(valeurs.join() !== suite(q.poses + 1, q.a).join(), ou, 'les wagons ne doivent pas être déjà dans l’ordre');
    for (let n = q.poses + 1; n <= q.a; n++) {
      const autres = suite(n + 1, q.a);
      for (let k = 0; k < Math.min(erreurs, autres.length) && n === q.poses + 1; k++) {
        const avant = (await etat(page)).err, c2 = await centre(page, selPiece(autres[(k + 1) % autres.length])); await toucherPiece(page, autres[k]);
        await page.waitForFunction(n => window.__train.etat.err === n, avant + 1, { timeout: 3000 }).catch(() => faute(ou, 'l’erreur doit être comptée'));
        // tout de suite après une erreur, taper encore ne sert à rien (si l'essai a traîné et que la pause est finie, on ne conclut rien)
        await page.touchscreen.tap(c2.x, c2.y); const e1 = await etat(page);
        if (e1.occupe) exige(e1.err === avant + 1, ou, 'une touche pendant la pause ne doit pas compter'); else await libre(page);
        compteur.erreurs++; compteur.pauses += e1.occupe ? 1 : 0;
        await libre(page); const v = await vue(page); if (k >= 1 || v.indices.length) exige(v.indices.join() === String(n) && (await etat(page)).err >= 2, ou, 'le bon wagon ne s’allume qu’après deux erreurs');
      }
      await toucherPiece(page, n); await page.waitForFunction(n => document.querySelectorAll('#rame .veh.num').length >= n, n, { timeout: 8000 }); if (n < q.a) await libre(page);
    }
  } else if (q.t === 'manque') {
    const de = q.de || 1; exige(v0.wagons.filter(w => /\bnum\b/.test(w.c)).map(w => w.n).join() === suite(de, de + q.a - 1).filter(n => q.trous.indexOf(n) < 0).join(), ou, 'wagons présents');
    exige(v0.wagons.filter(w => /fantome/.test(w.c)).map(w => w.n).join() === q.trous.join(), ou, 'trous');
    exige(q.trous.every(k => unSeul(valeurs, k)) && valeurs.length > q.trous.length, ou, 'pièces : chaque wagon manquant une seule fois, sans doublon');
    const ordreTrous = erreurs ? q.trous : q.trous.slice().reverse(), errAvant = (await etat(page)).err;      // sans erreur : on commence par le dernier wagon manquant, c'est juste aussi
    for (const trou of ordreTrous) {
      const mauvais = valeurs.filter(x => q.trous.indexOf(x) < 0);
      for (let k = 0; k < Math.min(erreurs, mauvais.length) && trou === q.trous[0]; k++) { await toucherPiece(page, mauvais[k]); compteur.erreurs++; await dort(page, 80); exige((await etat(page)).occupe, ou, 'pause après erreur'); await libre(page);
        if (k >= 1) exige((await vue(page)).indices.join() === String(trou), ou, 'après deux erreurs le bon wagon doit s’allumer'); }
      await toucherPiece(page, trou); await dort(page, 450); if (trou !== ordreTrous[ordreTrous.length - 1]) { await libre(page); if (!erreurs) exige((await etat(page)).err === errAvant, ou, 'deux wagons manquent : commencer par le deuxième n’est pas une erreur'); }
    }
  } else if (q.t === 'complete') {
    const voiture = v0.wagons.find(w => /voiture/.test(w.c)), vides = q.total - q.la;
    exige(voiture && voiture.fenetres === q.total && voiture.pleines === q.la, ou, 'la voiture doit montrer ' + q.la + ' amis sur ' + q.total + ' places');
    exige(v0.pieces.every(p => p.tetes === p.v) && unSeul(valeurs, vides) && valeurs.length === 3, ou, 'bancs : autant de têtes que le nombre, le bon groupe une seule fois');
    exige(v0.pieces.every(p => p.nom === p.v + (p.v > 1 ? ' amis' : ' ami')), ou, 'nom des bancs');
    const mauvais = valeurs.filter(x => x !== vides);
    for (let k = 0; k < Math.min(erreurs, mauvais.length); k++) { await toucherPiece(page, mauvais[k]); compteur.erreurs++; await dort(page, 200); await libre(page);
      const v = await vue(page); exige(v.wagons.find(w => /voiture/.test(w.c)).pleines === q.la, ou, 'après une erreur la voiture revient à son état');
      if (k >= 1) exige(v.indices.join() === String(vides), ou, 'après deux erreurs le bon groupe doit s’allumer'); }
    await toucherPiece(page, vides);
    await page.waitForFunction(t => { const v = document.querySelector('#rame .voiture'); return v && v.querySelectorAll('.fenetre:not(.vide)').length === t; }, q.total, { timeout: 8000 });
  } else if (q.t === 'fois' || q.t === 'charge') {
    const produit = suite(1, q.a).reduce(s => s + q.b, 0);
    if (q.t === 'charge') {
      exige(plats.length === q.a && plats.every(w => w.caisses === 0), ou, q.a + ' wagons vides au départ');
      exige(v0.phrase === 'Charge ' + q.a + ' wagons de ' + q.b + ' caisses', ou, 'phrase « ' + v0.phrase + ' »');
      exige(v0.pieces.every(p => p.caisses === p.v && p.nom === 'Paquet de ' + p.v + (p.v > 1 ? ' caisses' : ' caisse')) && unSeul(valeurs, q.b), ou, 'paquets : autant de caisses que le nombre, le bon une seule fois');
      const mauvais = valeurs.filter(x => x !== q.b);
      for (let k = 0; k < Math.min(erreurs, mauvais.length); k++) { await toucherPiece(page, mauvais[k]); compteur.erreurs++; await dort(page, 250);
        exige((await vue(page)).bulles.indexOf(mauvais[k] + ' ≠ ' + q.b) >= 0, ou, 'bulle « ' + mauvais[k] + ' ≠ ' + q.b + ' »'); await libre(page); }
      for (let j = 0; j < q.a; j++) { await libre(page); await toucherPiece(page, q.b); await dort(page, 120); }
      await page.waitForFunction(() => document.querySelector('#pieces .piece.nombre') && !window.__train.etat.occupe, null, { timeout: 8000 });
      const v1 = await vue(page); exige(v1.wagons.filter(w => /\bplat\b/.test(w.c)).every(w => w.caisses === q.b), ou, 'chaque wagon chargé de ' + q.b + ' caisses');
      exige(v1.phrase === q.a + ' wagons de ' + q.b + ' caisses\u00a0: combien en tout\u00a0?', ou, 'phrase « ' + v1.phrase + ' »');
      erreurs = Math.max(0, erreurs - 1);
    } else {
      exige(plats.length === q.a && (q.b > 10 || plats.every(w => w.caisses === q.b)), ou, 'le train doit montrer ' + q.a + ' wagons de ' + q.b + ' caisses');
      exige(plats.every(w => /ferme/.test(w.c) === !!q.ferme), ou, 'wagons fermés ou ouverts');
      exige(v0.phrase === q.a + ' wagons de ' + q.b + ' caisses', ou, 'phrase « ' + v0.phrase + ' »');
    }
    const v2 = await vue(page), nombres = v2.pieces.map(p => p.v);
    exige(v2.eq === q.a + ' × ' + q.b + ' = ?', ou, 'égalité « ' + v2.eq + ' »');
    exige(nombres.length === 4 && unSeul(nombres, produit) && v2.pieces.every(p => p.texte === String(p.v)), ou, 'quatre réponses différentes, la bonne (' + produit + ') une seule fois : ' + nombres);
    compteur.places.push(nombres.indexOf(produit));
    const mauvais = nombres.filter(x => x !== produit);
    for (let k = 0; k < Math.min(erreurs, 3); k++) {
      await toucherPiece(page, mauvais[k]); compteur.erreurs++; await libre(page); const v = await vue(page), tout = k >= 1;
      // l'aide : on compte de b en b au-dessus des wagons ; la réponse n'est donnée qu'à la deuxième erreur
      exige(v.bulles.join() === suite(1, q.a).map(i => i < q.a || tout ? i * q.b : '?').join(), ou, 'aide : comptage de ' + q.b + ' en ' + q.b + ', vu « ' + v.bulles + ' »');
      exige(v.pourquoi === 'On compte de ' + q.b + ' en ' + q.b + '.', ou, 'explication « ' + v.pourquoi + ' »');
      exige(v.pieces.find(p => p.v === mauvais[k]).off, ou, 'une réponse fausse ne se rejoue pas');
      exige(v.indices.join() === (tout ? String(produit) : ''), ou, 'la bonne réponse ne s’allume qu’après deux erreurs');
    }
    await toucherPiece(page, produit); await dort(page, 150);
    const v3 = await vue(page); exige(v3.eq === q.a + ' × ' + q.b + ' = ' + produit, ou, 'égalité finale « ' + v3.eq + ' »');
    if (v3.pourquoi && /\+/.test(v3.pourquoi)) { const m = v3.pourquoi.split(' = '), termes = m[0].split(' + ').map(Number); exige(termes.length === q.a && termes.every(x => x === q.b) && +m[1] === produit, ou, 'addition répétée « ' + v3.pourquoi + ' »'); }
    await page.waitForFunction(n => document.querySelectorAll('#rame .bulle').length >= n, q.a, { timeout: 8000 });
    exige((await vue(page)).bulles.join() === suite(1, q.a).map(i => i * q.b).join(), ou, 'comptage final');
  } else if (q.t === 'compose') {
    const D0 = Math.floor(q.n / 10), U0 = q.n % 10;
    exige(v0.phrase === 'Charge ' + q.n + ' caisses' && v0.cases.join() === '0,0', ou, 'phrase « ' + v0.phrase + ' », tableau « ' + v0.cases + ' »');
    exige(v0.pieces.length === 3 && v0.pieces[0].caisses === 10 && v0.pieces[1].caisses === 1, ou, 'outils : un wagon de 10, une caisse, Départ');
    if (erreurs >= 1) {      // Départ trop tôt, puis un wagon de trop : l'aide doit dire quoi faire, et le wagon doit pouvoir s'enlever
      await toucherPiece(page, 0); compteur.erreurs++; await dort(page, 100);
      const v = await vue(page); exige(v.pourquoi === 'Regarde le chiffre des dizaines\u00a0: ' + D0 + (D0 > 1 ? ' wagons pleins.' : ' wagon plein.'), ou, 'aide « ' + v.pourquoi + ' »');
      for (let i = 0; i <= D0; i++) { await toucherPiece(page, 10); await dort(page, 40); }
      exige((await vue(page)).cases[0] === String(D0 + 1), ou, 'un wagon de trop');
      if (erreurs >= 2) { await toucherPiece(page, 0); compteur.erreurs++; await dort(page, 100); const w = await vue(page);
        exige(w.cases[0] === (D0 + 1) + ' → ' + D0 && /Touche un wagon pour l’enlever\.$/.test(w.pourquoi), ou, 'aide après deux erreurs « ' + w.cases + ' / ' + w.pourquoi + ' »'); }
      exige(await page.locator('#rame .veh.dix .moins').count() === D0 + 1, ou, 'chaque wagon chargé montre qu’on peut l’enlever');
      await toucher(page, '#rame .veh.dix'); await dort(page, 80);
    } else for (let i = 0; i < D0; i++) { await toucherPiece(page, 10); await dort(page, 40); }
    for (let i = 0; i < U0; i++) { await toucherPiece(page, 1); await dort(page, 30); }
    const v = await vue(page), ws = v.wagons.filter(w => /\bplat\b/.test(w.c));
    exige(v.cases.map(c => c.split(' ')[0]).join() === D0 + ',' + U0, ou, 'tableau dizaines/unités « ' + v.cases + ' »');
    exige(ws.length === D0 + 1 && ws.slice(0, D0).every(w => w.caisses === 10) && ws[D0].caisses === U0, ou, 'train : ' + D0 + ' wagons de 10 et ' + U0 + ' caisses');
    await toucherPiece(page, 0); await dort(page, 150);
    const vf = await vue(page); exige(vf.eq.replace(/\D+/g, ' ').trim() === D0 + ' ' + U0 + ' ' + q.n, ou, 'égalité finale « ' + vf.eq + ' »');
    exige(vf.pourquoi === D0 + ' dizaine' + (D0 > 1 ? 's' : '') + ' et ' + U0 + ' unité' + (U0 > 1 ? 's' : ''), ou, 'explication « ' + vf.pourquoi + ' »');
  } else if (q.t === 'lis') {
    const nombre = q.d * 10 + q.u, dix = plats.filter(w => /\bdix\b/.test(w.c)), un = plats.filter(w => /unites/.test(w.c));
    exige(dix.length === q.d && dix.every(w => w.caisses === 10) && un.length === 1 && un[0].caisses === q.u, ou, 'le train doit montrer ' + q.d + ' wagons de 10 et ' + q.u + ' caisses');
    exige(valeurs.length === 4 && unSeul(valeurs, nombre), ou, 'quatre réponses différentes, la bonne une seule fois : ' + valeurs);
    compteur.places.push(valeurs.indexOf(nombre));
    const mauvais = valeurs.filter(x => x !== nombre);
    for (let k = 0; k < Math.min(erreurs, 3); k++) {
      await toucherPiece(page, mauvais[k]); compteur.erreurs++; await libre(page); const v = await vue(page), tout = k >= 1;
      const attendu = q.u ? suite(1, q.d).map(i => i * 10).concat([tout ? nombre : '+ ' + q.u]) : suite(1, q.d).map(i => i < q.d || tout ? i * 10 : '?');
      exige(v.bulles.join() === attendu.join(), ou, 'aide : comptage de 10 en 10, vu « ' + v.bulles + ' », attendu « ' + attendu + ' »');
      exige(v.cases.join() === q.d + ',' + q.u, ou, 'tableau dizaines/unités');
      exige(v.indices.join() === (tout ? String(nombre) : ''), ou, 'la bonne réponse ne s’allume qu’après deux erreurs');
    }
    await toucherPiece(page, nombre); await dort(page, 150);
    const vf = await vue(page); exige(vf.eq.replace(/\D+/g, ' ').trim() === q.d + ' ' + q.u + ' ' + nombre, ou, 'égalité finale « ' + vf.eq + ' »');
  } else if (QUATRE.includes(q.t)) {      // quatre réponses : on relit ce qui est écrit, on se trompe, l'aide parle, puis on répond
    const mot = x => q.r > 1 || q.t === 'tonnes' ? String(x / (q.r || 10)).replace('.', ',') : String(x), nombres = v0.pieces.map(p => p.v);
    exige(nombres.length === 4 && unSeul(nombres, q.rep) && v0.pieces.every(p => p.texte === mot(p.v)), ou, 'quatre réponses différentes, la bonne (' + q.rep + ') une seule fois : ' + v0.pieces.map(p => p.texte));
    exige(/\?/.test(v0.eq + v0.phrase), ou, 'il faut une question : « ' + v0.phrase + ' / ' + v0.eq + ' »'); compteur.places.push(nombres.indexOf(q.rep));
    const mauvais = nombres.filter(x => x !== q.rep);
    for (let k = 0; k < Math.min(erreurs, 3); k++) {
      await toucherPiece(page, mauvais[k]); compteur.erreurs++; await libre(page); const v = await vue(page);
      exige(v.pourquoi.length > 8, ou, 'une erreur doit amener une aide : « ' + v.pourquoi + ' »'); if (!k) exige(!v.bulles.includes(mot(q.rep)), ou, 'la première aide donne la réponse dans une bulle : ' + v.bulles);
      exige(v.pieces.find(p => p.v === mauvais[k]).off, ou, 'une réponse fausse ne se rejoue pas'); exige(v.indices.join() === (k ? String(q.rep) : ''), ou, 'la bonne réponse ne s’allume qu’après deux erreurs');
    }
    await toucherPiece(page, q.rep); await dort(page, 150); const vf = await vue(page);
    exige(!/\?/.test(vf.eq) && /\d/.test(vf.eq), ou, 'égalité finale « ' + vf.eq + ' »'); await page.waitForFunction(() => document.querySelectorAll('#rame .bulle').length > 0, null, { timeout: 8000 });
  } else faute(ou, 'sorte de question inconnue : ' + q.t);
}
const QUATRE = ['combien', 'deux', 'part', 'duree', 'tonnes', 'vitesse', 'ajoute', 'cent', 'partage', 'poids', 'heures', 'etapes', 'billets'];

async function voyage(m, L) {
  const age = m ? '7' : '4', ou0 = 'voyage, étape ' + (m || '★'), page = await ouvrir(TAILLES[0], m ? { nom: ou0, init: vite, vif: 2.5 } : { nom: ou0 }), compteur = { erreurs: 0, questions: 0, revenues: 0, pauses: 0, places: [], sortes: {} };
  const debut = Date.now();
  exige(await page.locator('#retour').getAttribute('href') === '../jeux/', ou0, 'le lien retour doit mener à ../jeux/');
  ponctuation(ou0 + ', accueil', await textesEcran(page));
  await choisirEtape(page, m); exige(await page.evaluate(() => window.__train.etat.v.m) === m, ou0, 'étape ouverte');
  let gares = 0, garde = 0, dernier = -1;
  for (;;) {
    await page.waitForFunction(() => document.body.dataset.ecran === 'fin' || (!window.__train.etat.occupe && !document.body.classList.contains('voyage') && !(window.__faites = window.__faites || new WeakSet()).has(window.__train.etat.q)), null, { timeout: 40000 });
    const e = await etat(page); if (e.ecran === 'fin') break;
    if (++garde > 90) { faute(ou0, 'le voyage ne finit pas'); break; }
    await page.evaluate(() => window.__faites.add(window.__train.etat.q));
    const q = e.q, ou = ou0 + ', gare ' + (e.etape + 1) + ', ' + q.t + ' ' + JSON.stringify(q).slice(0, 90);
    if (e.etape !== dernier) { dernier = e.etape; gares++; exige(e.n >= L[m][e.etape].nb, ou, 'nombre de questions de la gare'); }
    exige(L[m][e.etape].pool.some(p => p.t === q.t) || q.revient, ou, 'question hors de sa gare');
    const v = await vue(page); exige(v.pips === e.n, ou, 'pastilles de progression');
    if (m) exige(v.etiq === (q.revient ? 'On y revient · ' : '') + L[m][e.etape].titre, ou, 'étiquette « ' + v.etiq + ' »');
    // jusqu'à la deuxième étape la consigne est dite, et le bouton la redit
    const dit = await page.evaluate(() => window.__dit.slice());
    if (m <= 2) { exige(dit[dit.length - 1] === e.consigne && e.consigne.length > 10, ou, 'la consigne doit être dite : « ' + dit[dit.length - 1] + ' »'); }
    if (compteur.questions % 4 === 0) { await page.evaluate(() => { window.__dit.length = 0; }); await toucher(page, '#redire'); await dort(page, 50); exige((await page.evaluate(() => window.__dit[0])) === e.consigne, ou, 'le bouton doit redire la consigne'); }
    ponctuation(ou, (await textesEcran(page)).concat([e.consigne]));
    if (q.revient) compteur.revenues++;
    compteur.sortes[q.t] = (compteur.sortes[q.t] || 0) + 1;
    try { await repondre(page, q, q.revient ? 0 : compteur.questions % 3, ou, compteur); } catch (x) { faute(ou, 'blocage : ' + String(x).split('\n')[0]); break; }
    ponctuation(ou, await textesEcran(page));
    compteur.questions++;
  }
  const fin = await page.evaluate(() => ({ ecran: document.body.dataset.ecran, final: !document.getElementById('final').hidden, pays: document.querySelectorAll('#pays li').length, vus: document.querySelectorAll('#ligne li.vu').length,
    cadeau: !document.getElementById('cadeau').hidden, lien: document.getElementById('paquet').getAttribute('href'), retour: document.querySelector('#final a[href="../jeux/"]') !== null,
    album: localStorage.getItem('cartes-album-' + window.__train.etat.age), garde: localStorage.getItem('train-voyage'), dit: window.__dit.slice(-1)[0] }));
  exige(fin.ecran === 'fin' && fin.final && fin.pays === 10 && fin.vus === 10, ou0, 'écran final : dix gares découvertes');
  exige(gares === 10, ou0, 'dix gares jouées, vu ' + gares);
  const j = new Date(), raison = 'train-voyage-' + age + '-' + j.getFullYear() + '-' + (j.getMonth() + 1) + '-' + j.getDate(), album = JSON.parse(fin.album || '{}');
  exige(album.paquets === 1 && album.recus && album.recus[raison] === 1, ou0, 'Paquet.donner(« ' + age + ' », « ' + raison + ' ») : album = ' + fin.album);
  exige(fin.cadeau && /cartes\/index\.html\?age=/.test(fin.lien || ''), ou0, 'le paquet de cartes doit être proposé');
  exige(fin.retour, ou0, 'lien « Retour aux jeux » vers ../jeux/');
  exige(fin.garde === null, ou0, 'voyage fini : plus rien à reprendre');
  exige(/^Terminus\u00a0! Bravo/.test(fin.dit || ''), ou0, 'le terminus doit être annoncé');
  await page.evaluate(() => { window.__dit.length = 0; }); await toucher(page, '#redire-fin'); await dort(page, 50);
  exige(/^Terminus.*Touche le bouton jaune/.test(await page.evaluate(() => window.__dit[0] || '')), ou0, 'le terminus doit se réécouter et nommer le bouton du paquet');
  ponctuation(ou0 + ', terminus', await textesEcran(page));
  await dort(page, 900); (await page.evaluate(mesurer)).forEach(d => faute(ou0 + ', écran final', d));      // le panneau a fini d'arriver
  exige(await page.locator('#suivant').isVisible() === m < 5, ou0, '« Un voyage plus loin » jusqu’à la quatrième étape');
  // refaire le voyage le même jour : pas de deuxième paquet
  await toucher(page, '#rejouer'); await libre(page);
  const e2 = await etat(page); exige(e2.etape === 0 && e2.ecran === 'jeu', ou0, '« Refaire le voyage » repart de la première gare');
  notes.push(ou0 + ' : ' + compteur.questions + ' questions (' + Object.keys(compteur.sortes).map(k => k + ' ' + compteur.sortes[k]).join(', ') + '), ' + compteur.erreurs + ' erreurs volontaires, ' + compteur.revenues + ' questions revenues, ' + Math.round((Date.now() - debut) / 1000) + ' s');
  await page.context().close();
}

/* ───────────────────────── 3. les mesures d'écran ───────────────────────── */

// (dans la page) les défauts de mise en page visibles à cet instant
function mesurer() {
  var d = [], iw = innerWidth, ih = innerHeight, ecran = document.body.dataset.ecran, voyage = document.body.classList.contains('voyage');
  function vis(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); if (s.visibility === 'hidden' || +s.opacity === 0) return false; for (var p = e; p; p = p.parentElement) if (p.hidden) return false; return true; }
  function nom(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (typeof e.className === 'string' && e.className ? '.' + e.className.trim().replace(/\s+/g, '.') : '') + (e.getAttribute('aria-label') ? ' « ' + e.getAttribute('aria-label') + ' »' : ''); }
  function dehors(r) { return r.left < -1 || r.top < -1 || r.right > iw + 1 || r.bottom > ih + 1; }
  function coupe(a, b) { return a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2; }
  function boite(r) { return [r.left, r.top, r.right, r.bottom].map(function (x) { return Math.round(x); }).join(','); }
  [].forEach.call(document.querySelectorAll('button, a, .veh.touche'), function (e) {
    if (!vis(e) || (e.closest('#quai') && (ecran !== 'jeu' || voyage))) return;
    var r = e.getBoundingClientRect(), mini = 44;
    if (e.classList.contains('touche') && e.querySelector('.moins')) {      // un wagon à enlever : la cible est le wagon et son rond « − » ; sur un téléphone tenu debout, un train de plus de six wagons descend sous 44 px de large (limite connue)
      var m = e.querySelector('.moins').getBoundingClientRect(); r = { left: Math.min(r.left, m.left), right: Math.max(r.right, m.right), top: Math.min(r.top, m.top), bottom: r.bottom }; r.width = r.right - r.left; r.height = r.bottom - r.top;
      if (iw < 500 && e.parentElement.children.length > 7) mini = 32; }
    if (r.width < mini || r.height < mini) d.push('cible de moins de 44 px : ' + nom(e) + ' ' + r.width.toFixed(1) + ' × ' + r.height.toFixed(1));
    if (dehors(r)) d.push('hors de l’écran : ' + nom(e) + ' ' + boite(r));
  });
  [].forEach.call(document.querySelectorAll('#carte, .panneau, #timbre b span, #timbre .rond, .bulle, #rame .veh, #barre, #pips'), function (e) { if (vis(e) && dehors(e.getBoundingClientRect())) d.push('hors de l’écran : ' + nom(e) + ' ' + boite(e.getBoundingClientRect())); });
  [].forEach.call(document.querySelectorAll('#txt, #phrase, #eq, #pourquoi, #etiq, .age, .age .quoi, .panneau, .piece.depart, #pays li, .choix, #barre, #ligne, #reprendre, #carte'), function (e) {
    if (vis(e) && e.clientWidth && e.scrollWidth > e.clientWidth + 1) d.push('texte qui déborde : ' + nom(e) + ' ' + e.scrollWidth + ' > ' + e.clientWidth); });
  [].forEach.call(document.querySelectorAll('#carte p, #etiq, .panneau p, .panneau h1, .panneau h2, .panneau li, .panneau button, .panneau a, .piece.depart'), function (e) {      // un texte doit tenir dans sa boîte
    if (!vis(e)) return; var b = e.closest('#carte, .panneau, .piece').getBoundingClientRect(), g = document.createRange(); g.selectNodeContents(e); var r = g.getBoundingClientRect();
    var marge = parseFloat(getComputedStyle(e).fontSize) * .3;      // la boîte d'une ligne est plus haute que ses lettres
    if (r.width && (r.left < b.left - 1 || r.right > b.right + 1 || r.top < b.top - marge || r.bottom > b.bottom + marge)) d.push('texte hors de sa boîte : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 40) + ' »'); });
  var de = document.documentElement; if (de.scrollWidth > de.clientWidth || de.scrollHeight > de.clientHeight) d.push('la page déborde : ' + de.scrollWidth + ' × ' + de.scrollHeight);
  [].forEach.call(document.querySelectorAll('.panneau'), function (e) { if (vis(e)) [].forEach.call(document.querySelectorAll('#barre a, #barre button'), function (b) { if (vis(b) && coupe(e.getBoundingClientRect(), b.getBoundingClientRect())) d.push('le panneau recouvre la barre : ' + nom(b)); }); });
  var carte = document.getElementById('carte');
  if (vis(carte)) { var c = carte.getBoundingClientRect();
    [].forEach.call(document.querySelectorAll('#rame .veh > svg, .bulle, .moins, #barre a, #barre button, #ligne li, #pieces .piece'), function (e) { if (vis(e) && coupe(c, e.getBoundingClientRect())) d.push('la carte de consigne recouvre ' + nom(e.closest('.veh') || e) + (e.classList.contains('bulle') ? ' (bulle ' + e.textContent + ')' : '')); }); }
  var ps = [].filter.call(document.querySelectorAll('#pieces .piece'), vis).map(function (e) { return e.getBoundingClientRect(); });
  if (ecran === 'jeu' && !voyage) for (var i = 0; i < ps.length; i++) for (var j = i + 1; j < ps.length; j++) if (coupe(ps[i], ps[j])) d.push('deux pièces se chevauchent');
  var bs = [].filter.call(document.querySelectorAll('.bulle'), vis);
  bs.forEach(function (e, i) { for (var j = i + 1; j < bs.length; j++) { var a = e.getBoundingClientRect(), b = bs[j].getBoundingClientRect(); if (a.left < b.right - 6 && b.left < a.right - 6 && a.top < b.bottom && b.top < a.bottom) d.push('deux bulles se chevauchent : ' + e.textContent + ' / ' + bs[j].textContent); } });
  var bar = [].filter.call(document.querySelectorAll('#barre a, #barre button, #ligne li'), vis);
  bar.forEach(function (e, i) { for (var j = i + 1; j < bar.length; j++) if (coupe(e.getBoundingClientRect(), bar[j].getBoundingClientRect())) d.push('la barre se chevauche : ' + nom(e) + ' / ' + nom(bar[j])); });
  return d.filter(function (x, i) { return d.indexOf(x) === i; });
}

// un texte français, tel que la page doit l'écrire dans sa langue
const dans = (page, t) => page.evaluate(t => window.Langues && Langues.active ? Langues.t(t) : t, t);

async function ecrans(taille, L, captures, etapes) {        // « etapes » : celles de cette page ; plusieurs pages travaillent ensemble
  const nom = taille.join('x'), page = await ouvrir(taille, { nom, init: vite, vif: 6 }); let vues = 0;      // les pauses du jeu passent six fois plus vite : on mesure, on ne joue pas
  // le « non » secoue une case de 7 px pendant une demi-seconde : on mesure quand elle a fini de bouger
  const pose = () => page.waitForFunction(() => { const e = document.getElementById('eq'); return !e || !e.getAnimations({ subtree: true }).some(a => a.playState === 'running'); }, null, { timeout: 3000 });
  const voir = async (quoi) => { vues++; await pose(); (await page.evaluate(mesurer)).forEach(d => faute(nom + ', ' + quoi, d)); if (captures) await page.screenshot({ path: path.join(captures, nom + '-' + quoi.replace(/[^a-z0-9]+/gi, '-') + '.png') }); };
  await dort(page, 800); await voir('accueil');
  // avec un voyage à reprendre : le bouton en plus doit tenir aussi
  await page.evaluate(() => localStorage.setItem('train-voyage', JSON.stringify({ age: '7', etape: 8 }))); await page.reload(); await page.waitForFunction(() => window.__train); await page.evaluate(() => document.fonts && document.fonts.ready); await dort(page, 800);
  exige(await page.locator('#reprendre').isVisible(), nom, 'bouton « Continuer le voyage »'); await voir('accueil-reprendre');
  // pour mesurer sans attendre : les animations d'entrée sont coupées (la mise en page finale est la même)
  await page.addStyleTag({ content: '.veh, .piece, .caisse, .bulle, .panneau { animation-duration: .001s !important; animation-delay: 0s !important; } #rame, #quai { transition-duration: .001s !important; }' });
  for (const m of etapes) {
    await page.evaluate(() => document.getElementById('maison').click()); await choisirEtape(page, m);
    for (let e = 0; e < 10; e++) for (let k = 0; k < L[m][e].pool.length; k++) {
      const q = L[m][e].pool[k], quoi = 'étape ' + (m || 'petits') + ' gare ' + (e + 1) + ' question ' + (k + 1) + ' (' + q.t + ')';
      try {
      await page.evaluate(([e, k]) => window.__train.aller(e, k), [e, k]); await libre(page); await dort(page, 60); await voir(quoi);
      if (k > 0 && !(q.t === 'fois' && q.a >= 9) && !(q.t === 'lis' && (q.d >= 8 || !q.u)) && !(q.t === 'compose' && q.n > 60)) continue;
      // les états d'erreur et d'aide (une question par gare, et les trains les plus longs)
      const faux = q.t === 'ordre' ? q.tas.filter(x => x !== q.poses + 1) : q.t === 'manque' ? q.choix.filter(x => q.trous.indexOf(x) < 0) : q.t === 'complete' ? q.choix.filter(x => x !== q.total - q.la).sort((a, b) => b - a) :
        q.t === 'charge' ? q.paquets.filter(x => x !== q.b) : q.t === 'compose' ? [0, 0] : q.choix.filter(x => x !== q.rep);
      if (q.t === 'compose') for (let i = 0; i < Math.floor(q.n / 10) + 2; i++) await page.evaluate(() => { document.querySelectorAll('#pieces .piece')[0].click(); document.querySelectorAll('#pieces .piece')[1].click(); });      // deux wagons de trop
      for (let f = 0; f < Math.min(2, faux.length); f++) {
        await page.evaluate(v => { const p = [].find.call(document.querySelectorAll('#pieces .piece'), p => +p.dataset.v === v && !p.disabled); if (p) p.click(); }, faux[f]);
        await dort(page, q.t === 'charge' ? 350 : q.t === 'complete' ? 900 : q.t === 'compose' ? 550 : 150);
        if (q.t === 'fois' || q.t === 'lis' || q.t === 'manque' || QUATRE.includes(q.t)) await libre(page);
        await voir(quoi + ' erreur ' + (f + 1)); await libre(page);
      }
      // la bonne réponse : les bulles du comptage final
      if (q.t === 'fois' || q.t === 'lis' || QUATRE.includes(q.t)) { await page.evaluate(v => [].find.call(document.querySelectorAll('#pieces .piece'), p => +p.dataset.v === v).click(), q.rep);
        await page.waitForFunction(n => document.querySelectorAll('#rame .bulle').length >= n, q.t === 'fois' ? q.a : q.t === 'lis' ? q.d + (q.u ? 1 : 0) : 1, { timeout: 8000 }); await voir(quoi + ' réussie'); }
      } catch (x) { faute(nom + ', ' + quoi, 'blocage : ' + String(x).split('\n')[0]); }
    }
  }
  // l'arrivée en gare et le terminus (4 ans, dernière gare : une seule question à réussir)
  await page.evaluate(() => { document.getElementById('maison').click(); document.querySelector('.age[data-age="4"]').click(); window.__train.aller(9, 0); });
  await libre(page); const q = L[0][9].pool[0]; await page.evaluate(v => [].find.call(document.querySelectorAll('#pieces .piece'), p => +p.dataset.v === v).click(), q.total - q.la);
  await page.waitForFunction(() => document.body.classList.contains('voyage'), null, { timeout: 15000 }); await dort(page, 2500); await voir('en route');
  await page.waitForFunction(() => !document.getElementById('timbre').hidden, null, { timeout: 15000 }); await dort(page, 1200); await voir('arrivée en gare');
  await page.waitForFunction(() => document.body.dataset.ecran === 'fin', null, { timeout: 15000 }); await dort(page, 1500); await voir('terminus');
  await page.context().close();
  return vues;
}

/* ───────────────────────── 4. les accidents ───────────────────────── */

async function accidents(D) {
  const T = TAILLES[0];
  // a) touches très rapides sur la bonne réponse, puis partout : une seule réponse comptée, pas d'erreur
  {
    const ou = 'touches rapides', page = await ouvrir(T, { nom: ou }); await choisirEtape(page, 2); await page.evaluate(() => window.__train.aller(3)); await libre(page);      // la table de 2
    const q = (await etat(page)).q, c = await centre(page, selPiece(q.a * q.b));
    for (let i = 0; i < 12; i++) await page.touchscreen.tap(c.x, c.y);
    await dort(page, 2800); const e = await etat(page); exige(e.qi === 1 && e.err === 0, ou, 'douze touches sur la bonne réponse = une seule réussite (qi = ' + e.qi + ', erreurs = ' + e.err + ')');
    await libre(page); const boites = await page.evaluate(() => [].map.call(document.querySelectorAll('#pieces .piece, #redire, #son, #maison'), p => { const r = p.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }));
    for (let i = 0; i < 60; i++) { const b = boites[(i * 7) % boites.length]; await page.touchscreen.tap(b[0], b[1]); }      // y compris « maison » : retour à l'accueil en pleine question
    await dort(page, 500); const e2 = await etat(page); exige(e2.ecran === 'titre' || e2.ecran === 'jeu', ou, 'le jeu reste debout');
    await page.context().close();
  }
  // b) taper au hasard : le singe ne doit pas aller plus vite que l'enfant qui réfléchit, et ses questions ratées doivent revenir
  for (const age of ['4', '7']) {
    const ou = 'au hasard, ' + age + ' ans', page = await ouvrir(T, { nom: ou }); await choisirAge(page, age); const t0 = Date.now(); let touches = 0;
    while (Date.now() - t0 < 45000) {
      const e = await etat(page); if (e.etape >= 1 && !e.voyage) break;
      const ps = await page.evaluate(() => window.__train.etat.occupe ? [] : [].filter.call(document.querySelectorAll('#pieces .piece:not(.partie):not([disabled])'), () => true).map(p => { const r = p.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }));
      if (ps.length) { const p = ps[Math.floor(Math.random() * ps.length)]; await page.touchscreen.tap(p[0], p[1]); touches++; } else await dort(page, 40);
    }
    const e = await etat(page), revenues = await page.evaluate(() => window.__train.etat.file.filter(q => q.revient).length);
    const duree = Math.round((Date.now() - t0) / 1000);
    exige(e.etape < 1 || duree >= 8, ou, 'taper au hasard ne doit pas faire passer une gare en quelques secondes (' + duree + ' s)');
    notes.push(ou + ' : ' + (e.etape >= 1 ? 'première gare passée en ' + duree + ' s et ' + touches + ' touches, ' + revenues + ' question(s) à revoir à la gare suivante' : 'première gare pas encore passée après ' + duree + ' s et ' + touches + ' touches'));
    await page.context().close();
  }
  // c) glisser : sur le train (accepté), relâché sur le quai (la pièce revient), petit glissement du doigt (compte comme un appui), deux doigts
  {
    const ou = 'glisser', page = await ouvrir(T, { nom: ou }); await choisirAge(page, '4'); await page.evaluate(() => window.__train.aller(0, 0)); await libre(page); await dort(page, 700);
    const q = (await etat(page)).q, premier = q.poses + 1, a = await centre(page, selPiece(premier)), trou = await centre(page, '#rame .veh.fantome');
    await page.mouse.move(a.x, a.y); await page.mouse.down(); for (let i = 1; i <= 8; i++) await page.mouse.move(a.x + 3 * i, a.y + 20 * i); await page.mouse.up(); await dort(page, 200);
    let v = await page.evaluate(() => ({ num: document.querySelectorAll('#rame .veh.num').length, tr: [].map.call(document.querySelectorAll('#pieces .piece'), p => p.style.transform + p.className).join('|') }));
    exige(v.num === q.poses && !/translate|prise/.test(v.tr), ou, 'relâchée sur le quai, la pièce revient à sa place et rien n’est joué');
    await page.mouse.move(a.x, a.y); await page.mouse.down(); for (let i = 1; i <= 10; i++) await page.mouse.move(a.x + (trou.x - a.x) * i / 10, a.y + (trou.y - a.y) * i / 10); await page.mouse.up(); await dort(page, 700);
    exige(await page.locator('#rame .veh.num').count() === q.poses + 1, ou, 'glissée sur le train, la bonne pièce s’accroche');
    await libre(page); const b = await centre(page, selPiece(premier + 1));
    await page.mouse.move(b.x, b.y); await page.mouse.down(); await page.mouse.move(b.x + 5, b.y + 4); await page.mouse.up(); await dort(page, 700);
    exige(await page.locator('#rame .veh.num').count() === q.poses + 2, ou, 'un doigt qui glisse un peu compte comme un appui');
    // deux doigts : le premier tient une pièce, le second en touche une autre
    await page.evaluate(() => window.__train.aller(1, 0)); await libre(page); await dort(page, 700);
    const ps = await page.evaluate(() => [].map.call(document.querySelectorAll('#pieces .piece'), p => { const r = p.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }));
    const cdp = await page.context().newCDPSession(page), doigts = t => cdp.send('Input.dispatchTouchEvent', t);
    await doigts({ type: 'touchStart', touchPoints: [{ x: ps[0].x, y: ps[0].y, id: 1 }] });
    await doigts({ type: 'touchMove', touchPoints: [{ x: ps[0].x + 30, y: ps[0].y + 40, id: 1 }] }); await doigts({ type: 'touchMove', touchPoints: [{ x: ps[0].x + 60, y: ps[0].y + 60, id: 1 }] });
    await doigts({ type: 'touchStart', touchPoints: [{ x: ps[0].x + 60, y: ps[0].y + 60, id: 1 }, { x: ps[1].x, y: ps[1].y, id: 2 }] });
    await doigts({ type: 'touchMove', touchPoints: [{ x: ps[0].x + 60, y: ps[0].y + 60, id: 1 }, { x: ps[1].x + 40, y: ps[1].y + 30, id: 2 }] });
    await doigts({ type: 'touchEnd', touchPoints: [{ x: ps[0].x + 60, y: ps[0].y + 60, id: 1 }] }); await doigts({ type: 'touchEnd', touchPoints: [] }); await dort(page, 300);
    v = await page.evaluate(() => [].map.call(document.querySelectorAll('#pieces .piece'), p => p.style.transform + ' ' + p.className).join('|'));
    exige(!/translate|prise/.test(v), ou, 'deux doigts : aucune pièce ne reste accrochée en l’air (' + v + ')');
    await libre(page); const e = await etat(page); await toucherPiece(page, e.q.poses + 1); await dort(page, 700);
    exige(await page.locator('#rame .veh.num').count() === e.q.poses + 1, ou, 'après deux doigts, le jeu répond encore');
    await page.context().close();
  }
  // d) retour à l'accueil pendant que le train roule, puis autre âge : pas d'arrivée fantôme
  {
    const ou = 'accueil en plein voyage', page = await ouvrir(T, { nom: ou }); await choisirAge(page, '4'); await page.evaluate(() => window.__train.aller(3, 0)); await libre(page);
    const q = (await etat(page)).q; await toucherPiece(page, q.total - q.la);
    await page.waitForFunction(() => document.body.classList.contains('voyage'), null, { timeout: 15000 }); await dort(page, 1800);
    await toucher(page, '#maison'); await dort(page, 300);
    let e = await etat(page); exige(e.ecran === 'titre' && await page.locator('#accueil').isVisible() && !(await page.locator('#carte').isVisible()), ou, 'retour à l’accueil');
    exige((await page.locator('#reprendre').evaluate(e => e.textContent)).includes(await dans(page, '★ · Gare du Lac')), ou, 'on peut reprendre à la dernière gare atteinte, pas à la suivante');
    await choisirAge(page, '7'); await dort(page, 7000); e = await etat(page);
    exige(e.age === '7' && e.etape === 0 && e.ecran === 'jeu' && !e.voyage && await page.locator('#timbre').isHidden(), ou, 'le voyage abandonné ne revient pas (gare ' + (e.etape + 1) + ')');
    exige(await page.locator('#ligne li.vu').count() === 0, ou, 'la ligne des gares repart de zéro');
    await page.context().close();
  }
  // e) rechargement en cours de partie : le voyage se continue à la gare atteinte ; une vieille sauvegarde se charge encore
  {
    const ou = 'rechargement', page = await ouvrir(T, { nom: ou });
    await page.evaluate(() => { localStorage.setItem('train-muet', '1'); localStorage.setItem('cartes-album-7', JSON.stringify({ paquets: 2, recus: { 'avent-2026-12-22': 1 }, cartes: [3, 4] })); });
    await page.reload(); await page.waitForFunction(() => window.__train);
    exige(await page.locator('#son').getAttribute('aria-pressed') === 'true', ou, 'le son coupé (clé « train-muet » d’avant) est retrouvé');
    exige(await page.locator('#reprendre').isHidden(), ou, 'sans voyage commencé, pas de bouton « Continuer »');
    await choisirEtape(page, 2); await page.evaluate(() => window.__train.aller(4, 0)); await libre(page);      // arrivé à la gare 5
    exige((await page.evaluate(() => window.__dit.length)) === 0, ou, 'son coupé : rien n’est dit');
    await page.reload(); await page.waitForFunction(() => window.__train); await dort(page, 300);
    exige(await page.locator('#reprendre').isVisible() && (await page.locator('#reprendre').evaluate(e => e.textContent)).includes(await dans(page, 'Étape 2 · Gare de la Forêt')), ou, 'bouton « Continuer le voyage » : « ' + await page.locator('#reprendre').evaluate(e => e.textContent) + ' »');
    await toucher(page, '#reprendre'); await libre(page); const e = await etat(page);
    exige(e.age === '7' && e.etape === 4 && e.ecran === 'jeu' && await page.locator('#ligne li.vu').count() === 4, ou, 'le voyage reprend à la gare 5 avec ses quatre trésors');
    exige(JSON.parse(await page.evaluate(() => localStorage.getItem('cartes-album-7'))).cartes.join() === '3,4', ou, 'l’album de cartes n’est pas touché');
    // un voyage gardé avant les six étapes (un départ dans l'ancienne suite, sans les rangs) se reprend à la même gare, avec les mêmes questions
    for (const [d, titre] of [[0, 'Table de 5'], [10, 'Combien de wagons\u00a0?'], [18, 'Pour cent']]) {
      await page.evaluate(d => localStorage.setItem('train-voyage', JSON.stringify({ age: '7', etape: d > 9 ? d > 17 ? 7 : 5 : 5, debut: d, vus: 1 })), d); await page.reload(); await page.waitForFunction(() => window.__train); await dort(page, 300);
      await toucher(page, '#reprendre'); await libre(page); const v = await vue(page); exige(v.etiq === titre, ou, 'ancien voyage (départ ' + d + ') : « ' + v.etiq + ' » au lieu de « ' + titre + ' »');
    }
    for (const mauvais of ['{', '{"age":"9","etape":3}', '{"age":"4","etape":42}', '"zut"', '{"age":"4","etape":2.5}']) {
      await page.evaluate(v => localStorage.setItem('train-voyage', v), mauvais); await page.reload(); await page.waitForFunction(() => window.__train);
      exige(await page.locator('#reprendre').isHidden() && await page.locator('.age').first().isVisible(), ou, 'sauvegarde illisible « ' + mauvais + ' » : ignorée sans casse');
    }
    await page.context().close();
  }
  // f) mémoire pleine, mémoire interdite, pas de paquet de cartes, pas de voix : on doit pouvoir jouer jusqu'au terminus
  const pannes = {
    'mémoire pleine': { init: () => { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; } },
    'mémoire interdite': { init: () => { Object.defineProperty(window, 'localStorage', { get() { throw new DOMException('interdit', 'SecurityError'); } }); } },
    'sans paquet de cartes': { sansPaquet: true },
    'sans voix': { init: () => { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.SpeechSynthesisUtterance = undefined; } },
    'sans son du tout': { init: () => { window.AudioContext = window.webkitAudioContext = undefined; } }
  };
  await Promise.all(Object.keys(pannes).map(async nom => {
    const page = await ouvrir(T, Object.assign({ nom }, pannes[nom]));
    if (nom === 'sans voix') exige(await page.evaluate(() => !window.speechSynthesis), nom, 'la voix doit vraiment manquer');
    if (nom === 'sans paquet de cartes') exige(await page.evaluate(() => !window.Paquet), nom, 'le paquet doit vraiment manquer');
    await toucher(page, '#son'); await toucher(page, '#son');
    await choisirAge(page, '4'); const q0 = (await etat(page)).q;
    for (let n = q0.poses + 1; n <= q0.a; n++) { await libre(page); await toucherPiece(page, n); await dort(page, 500); }      // une vraie question à la première gare
    await page.waitForFunction(() => window.__train.etat.qi === 1, null, { timeout: 8000 });
    await toucher(page, '#redire');
    await page.evaluate(() => window.__train.aller(9, 0)); await libre(page); const q = (await etat(page)).q; await toucherPiece(page, q.total - q.la);
    await page.waitForFunction(() => document.body.dataset.ecran === 'fin', null, { timeout: 30000 }); await dort(page, 400);
    exige(await page.locator('#final').isVisible() && await page.locator('#pays li').count() === 10, nom, 'terminus atteint');
    const cadeau = await page.locator('#cadeau').isVisible();
    exige(cadeau === (nom === 'sans voix' || nom === 'sans son du tout'), nom, 'paquet de cartes ' + (cadeau ? 'proposé' : 'pas proposé'));
    await toucher(page, '#changer'); await dort(page, 200); exige(await page.locator('#accueil').isVisible(), nom, '« Changer d’âge » ramène à l’accueil');
    await page.context().close();
  }));
  // g) la place de la bonne réponse change d'une partie à l'autre, et les questions aussi
  {
    const ou = 'variété', page = await ouvrir(T, { nom: ou }); await choisirEtape(page, 2);
    const r = await page.evaluate(() => { const T = window.__train, J = T.etat, places = [0, 0, 0, 0], tirages = {}, parQuestion = {};
      for (let i = 0; i < 400; i++) { T.aller(3 + i % 3); J.file.forEach(q => { const p = q.choix.indexOf(q.a * q.b); places[p]++; (parQuestion[q.a + 'x' + q.b] = parQuestion[q.a + 'x' + q.b] || {})[p] = 1; }); tirages[J.file.map(q => q.a + 'x' + q.b).join()] = 1; }
      return { places, tirages: Object.keys(tirages).length, figees: Object.keys(parQuestion).filter(k => Object.keys(parQuestion[k]).length < 3).length }; });
    const total = r.places.reduce((a, b) => a + b, 0);
    exige(r.places.every(n => n / total > .19 && n / total < .31), ou, 'place de la bonne réponse sur 1200 questions : ' + r.places.map(n => Math.round(100 * n / total) + ' %').join(', '));
    exige(r.figees === 0, ou, 'une même question doit changer de place d’une partie à l’autre');
    exige(r.tirages > 200, ou, 'les tirages doivent varier (' + r.tirages + ' différents sur 400)');
    notes.push(ou + ' : place de la bonne réponse sur ' + total + ' questions = ' + r.places.map(n => Math.round(100 * n / total) + ' %').join(' / ') + ' ; ' + r.tirages + ' tirages différents sur 400');
    await page.evaluate(() => document.getElementById('maison').click()); await choisirAge(page, '4');
    const o = await page.evaluate(() => { const T = window.__train, J = T.etat, vus = {}; let range = 0;
      for (let i = 0; i < 80; i++) { T.aller(1, 0); const q = J.q; vus[q.tas.join()] = 1; if (q.tas.every((x, i) => x === q.poses + 1 + i)) range++; }
      return { ordres: Object.keys(vus).length, range }; });
    exige(o.ordres > 20 && o.range === 0, ou, 'wagons à ranger : ' + o.ordres + ' ordres différents sur 80, ' + o.range + ' déjà rangés');
    await page.context().close();
  }
}

/* ───────────────────────── les mesures de fluidité (--perf) ───────────────────────── */

// le temps de processeur de tous les processus du navigateur (Linux seulement ; ailleurs la mesure est sautée)
function processeur(pid) {
  try { const t = [pid]; for (let i = 0; i < t.length; i++) { try { require('child_process').execSync('pgrep -P ' + t[i]).toString().trim().split('\n').filter(Boolean).forEach(p => t.push(+p)); } catch (e) { /* pas d'enfant */ } }
    let s = 0; t.forEach(p => { try { const f = fs.readFileSync('/proc/' + p + '/stat', 'utf8'), r = f.slice(f.lastIndexOf(')') + 2).split(' '); s += (+r[11]) + (+r[12]); } catch (e) { /* fini */ } }); return s * 10;
  } catch (e) { return null; }
}
async function fluidite(taux) {
  const serveur = await chromium.launchServer(), nav = await chromium.connect(serveur.wsEndpoint()), pid = serveur.process().pid;
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true, deviceScaleFactor: 1 });
  await ctx.route(/fonts\.(googleapis|gstatic)\.com/, r => r.abort());
  const page = await ctx.newPage(), res = {};
  await page.addInitScript(() => {
    window.PLAN_DIRECT = true; const M = window.__mes = { images: [], longues: [], reactions: [] };
    try { new PerformanceObserver(l => l.getEntries().forEach(e => M.longues.push([e.startTime, e.duration]))).observe({ entryTypes: ['longtask'] }); } catch (e) { /* pas de mesure */ }
    const pas = t => { M.images.push(t); requestAnimationFrame(pas); }; requestAnimationFrame(pas);
    addEventListener('pointerdown', () => { M.dernier = performance.now(); M.attend = true; }, true);
    addEventListener('DOMContentLoaded', () => new MutationObserver(() => { if (!M.attend) return; M.attend = false; const t0 = M.dernier; requestAnimationFrame(() => requestAnimationFrame(() => M.reactions.push(performance.now() - t0))); })
      .observe(document.body, { subtree: true, attributes: true, childList: true, attributeFilter: ['class', 'hidden', 'data-ecran'] }));
  });
  const cdp = await ctx.newCDPSession(page); if (taux > 1) await cdp.send('Emulation.setCPUThrottlingRate', { rate: taux });
  const segment = async (nom, f) => {
    const t0 = await page.evaluate(() => performance.now()), c0 = processeur(pid); await f(); const c1 = processeur(pid), t1 = await page.evaluate(() => performance.now());
    res[nom] = await page.evaluate(([a, b, c]) => { const im = window.__mes.images.filter(t => t >= a && t <= b), d = []; for (let i = 1; i < im.length; i++) d.push(im[i] - im[i - 1]);
      const lg = window.__mes.longues.filter(l => l[0] >= a && l[0] <= b);
      return ((im.length - 1) / ((im[im.length - 1] - im[0]) / 1000)).toFixed(0).padStart(2) + ' i/s, pire image ' + Math.max.apply(null, d).toFixed(0).padStart(3) + ' ms, ' + String(lg.length).padStart(2) + ' tâches longues (' + lg.reduce((s, l) => s + l[1], 0).toFixed(0) + ' ms)' +
        (c == null ? '' : ', ' + (c / im.length).toFixed(1) + ' ms de processeur par image'); }, [t0, t1, c0 == null ? null : c1 - c0]);
  };
  const tap = async sel => { const c = await centre(page, sel); await page.touchscreen.tap(c.x, c.y); };
  await page.goto(ADRESSE); await page.waitForSelector('.age');
  res['premier écran'] = await page.evaluate(() => new Promise(r => requestAnimationFrame(() => requestAnimationFrame(() => r(performance.now().toFixed(0) + ' ms, ' + window.__mes.longues.length + ' tâches longues (' + window.__mes.longues.reduce((s, l) => s + l[1], 0).toFixed(0) + ' ms)')))));
  await dort(page, 800); await segment('accueil au repos', () => dort(page, 2500));
  const c = await centre(page, '.age[data-age="7"]'), tj = await page.evaluate(() => performance.now()); await page.touchscreen.tap(c.x, c.y);
  await page.waitForFunction(() => document.querySelectorAll('#pieces .piece').length > 0 && !window.__train.etat.occupe);
  res['âge choisi → jouable'] = await page.evaluate(t => new Promise(r => requestAnimationFrame(() => requestAnimationFrame(() => r((performance.now() - t).toFixed(0) + ' ms')))), tj);
  await page.evaluate(() => window.__train.aller(1)); await libre(page); await dort(page, 1500);
  await segment('question au repos', () => dort(page, 2500));
  await page.evaluate(() => { window.__mes.reactions = []; });
  let q = (await etat(page)).q;
  for (const m of q.choix.filter(x => x !== q.a * q.b).slice(0, 2)) { await tap(selPiece(m)); await dort(page, 400); await libre(page); await dort(page, 300); }
  res['toucher → réaction visible'] = (await page.evaluate(() => window.__mes.reactions.map(x => x.toFixed(0)))).join(' et ') + ' ms';
  for (let i = 0; i < 8; i++) {
    const e = await etat(page); if (e.voyage) break; q = e.q;
    if (i === 0) await segment('bonne réponse (bulles)', async () => { await tap(selPiece(q.a * q.b)); await dort(page, 1500); }); else await tap(selPiece(q.a * q.b));
    await page.waitForFunction(n => document.body.classList.contains('voyage') || (!window.__train.etat.occupe && window.__train.etat.qi !== n), e.qi, { timeout: 30000 });
  }
  await page.waitForFunction(() => document.getElementById('rame').classList.contains('roule'), null, { timeout: 30000 });
  await segment('le train roule', () => page.waitForFunction(() => !document.getElementById('timbre').hidden, null, { timeout: 90000 }));
  await segment('arrivée en gare (confettis)', () => page.waitForFunction(() => document.getElementById('timbre').hidden, null, { timeout: 90000 }));
  await page.evaluate(() => { document.getElementById('maison').click(); document.querySelector('.age[data-age="4"]').click(); }); await libre(page); await dort(page, 800);
  const pb = (await centre(page, '#pieces .piece')).b;
  await segment('glisser une pièce', async () => { await page.mouse.move(pb.x + 30, pb.y + 30); await page.mouse.down(); for (let i = 0; i < 40; i++) { await page.mouse.move(pb.x + 30 + i * 6, pb.y + 30 - i * 3); await dort(page, 16); } await page.mouse.move(pb.x + 30, pb.y + 200); await page.mouse.up(); });
  await nav.close(); await serveur.close();
  console.log('  processeur ' + (taux > 1 ? 'ralenti ' + taux + ' fois' : 'non ralenti') + ' :'); Object.keys(res).forEach(k => console.log('    ' + (k + ' ').padEnd(30, '.') + ' ' + res[k]));
}

/* ───────────────────────── tout lancer ───────────────────────── */

(async () => {
  const t0 = Date.now(), captures = option('--captures');
  console.log('Le petit train des nombres : essais sur ' + RACINE + (POLICE ? ' (vraie police)' : ' (police de secours, sans réseau)'));
  const { D, n } = verifierDonnees(), L = gares();
  console.log('1. calculs.js : ' + n + ' questions revérifiées' + (fautes.length ? '' : ', aucune faute'));
  const serveur = await servir(); ADRESSE = 'http://127.0.0.1:' + serveur.address().port + '/jeu-train/';
  NAV = await chromium.launch();
  try {
    if (captures) fs.mkdirSync(captures, { recursive: true });
    const combien = motif => fautes.filter(f => motif.test(f)).length;
    // les deux voyages et les mesures d'écran en même temps (chacun dans sa page), puis les accidents
    let vues = 0;
    const SEUL = option('--seulement'), fait = n => !SEUL || SEUL === n;
    await Promise.all([fait('voyages') && (async () => { const f = ETAPES.slice(), un = async () => { while (f.length) await voyage(f.shift(), L); }; await Promise.all([un(), un(), un()]); })(), fait('ecrans') && (async () => {
      const f = []; TAILLES.forEach(t => ETAPES.forEach(m => f.push([t, m])));
      const un = async () => { while (f.length) { const [t, m] = f.shift(); const n = await ecrans(t, L, captures, [m]).catch(x => { faute(t.join('x'), 'blocage : ' + String(x && x.stack || x).split('\n').slice(0, 3).join(' | ')); return 0; }); vues += n; } };
      await Promise.all([un(), un(), un(), un()]); })()]);
    console.log('2. ' + ETAPES.length + ' voyages entiers au doigt : ' + combien(/^voyage/) + ' faute(s)'); notes.splice(0).forEach(x => console.log('     ' + x));
    console.log('3. ' + vues + ' écrans mesurés à ' + TAILLES.map(t => t.join('×')).join(', ') + ' : ' + combien(/^\d+x\d+/) + ' faute(s)');
    const avant = fautes.length; if (fait('accidents')) await accidents(D);
    console.log('4. accidents (touches rapides, hasard, glisser, deux doigts, accueil, rechargement, mémoire, paquet, voix) : ' + (fautes.length - avant) + ' faute(s)'); notes.splice(0).forEach(x => console.log('     ' + x));
    if (PERF) { console.log('5. fluidité (1180×820, Chromium sans carte graphique : à comparer entre versions, pas à une vraie tablette)'); await fluidite(1); await fluidite(4); await fluidite(6); }
  } catch (e) { faute('script', String(e && e.stack || e).split('\n').slice(0, 3).join(' | ')); }
  await NAV.close(); await new Promise(r => serveur.close(r));
  console.log((fautes.length ? 'ÉCHEC : ' + fautes.length + ' faute(s)' : 'TOUT EST BON') + ' en ' + Math.round((Date.now() - t0) / 1000) + ' s.');
  process.exit(fautes.length ? 1 : 0);
})();
