// Joue vraiment au jeu dans Chromium (WebGL logiciel) : les deux âges en entier, une erreur puis une réussite par
// sorte de défi, à la souris et au doigt, plusieurs tailles d'écran ; mesure les images par seconde.
//   (un serveur sert la racine du site)   node outils/jouer.mjs http://localhost:8765/jeu-3d-cubes/ dossier_captures
import { createRequire } from 'module';
import fs from 'fs';
const { chromium } = createRequire('/usr/lib/node_modules/')('playwright');
const URL0 = process.argv[2] || 'http://localhost:8765/jeu-3d-cubes/', OUT = process.argv[3] || 'captures';
fs.mkdirSync(OUT, { recursive: true });
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
let fautes = 0; const note = (ok, m) => { console.log((ok ? '  ✓ ' : '  ✗ ') + m); if (!ok) fautes++; };
const D = await import('../defis.js');

async function ouvrir(b, opts, q = '') {
  const c = await b.newContext(opts), p = await c.newPage(); p.erreurs = [];
  p.on('console', m => { if (m.type() === 'error') p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push(e.message));
  await p.goto(URL0 + q); await p.waitForFunction(() => window.__cubes && window.__cubes.monde.decorCharge !== undefined, null, { timeout: 30000 });
  await p.waitForTimeout(700); p.tactile = !!opts.hasTouch; return p;
}
const taper = async (p, c) => { if (p.tactile) await p.touchscreen.tap(c.x, c.y); else await p.mouse.click(c.x, c.y); };
const poser = async (p, x, z) => { await taper(p, await p.evaluate(([x, z]) => __cubes.monde.ecranCase(x, z), [x, z])); await p.waitForTimeout(p.calme ? 120 : 420); };
const etat = p => p.evaluate(() => { const e = __cubes.etat(); return { rang: e.rang, gagne: e.gagne, essais: e.essais, occupe: e.occupe, type: e.defi && e.defi.type, h: __cubes.monde.hauteurs(), aide: document.querySelector('#aide').textContent, faits: e.garde.faits }; });
/* attend que la caméra ait fini de se placer */
const posee = p => p.waitForFunction(() => { const v = __cubes.monde.vue; return Math.abs(v.dist - v.distC) < 0.05 && Math.abs(v.az - v.azC) < 0.004 && Math.abs(v.el - v.elC) < 0.004 && v.cible.distanceTo(v.cibleC) < 0.02; }, null, { timeout: 15000 });
const clic = async (p, sel) => { if (p.tactile) await p.tap(sel, { force: true }); else await p.click(sel, { force: true }); };   // « force » : le bouton Suivant bat, Playwright attendrait qu'il s'arrête
/* la scène est-elle vraiment dessinée ? on compte les couleurs différentes de la capture du canvas */
async function dessine(p, nom) {
  const buf = await p.locator('#monde').screenshot({ path: `${OUT}/${nom}.png` });
  const n = await p.evaluate(async src => { const i = new Image(); i.src = src; await i.decode(); const c = document.createElement('canvas'); c.width = 160; c.height = 100; const g = c.getContext('2d'); g.drawImage(i, 0, 0, 160, 100); const d = g.getImageData(0, 0, 160, 100).data, s = new Set(); for (let k = 0; k < d.length; k += 4) s.add((d[k] >> 3) + ',' + (d[k + 1] >> 3) + ',' + (d[k + 2] >> 3)); return s.size; }, 'data:image/png;base64,' + buf.toString('base64'));
  return n;
}
async function construire(p, plan, dx = 0, dz = 0) { const h = D.lire(plan); for (let z = 0; z < h.length; z++) for (let x = 0; x < h[0].length; x++) for (let y = 0; y < h[z][x]; y++) await poser(p, x + dx, z + dz); }
async function attendreSuivant(p) { await p.waitForSelector('#suivant:not([hidden])', { timeout: 15000 }); await p.waitForTimeout(p.calme ? 200 : 1900); }

/* joue un défi : une erreur d'abord si `erreur`, puis la réussite */
async function jouer(p, age, i, erreur, capture) {
  const d = D.DEFIS[age][i], bon = D.reponse(d), nom = `${age}ans-${String(i + 1).padStart(2, '0')}-${d.type}`;
  await p.waitForTimeout(p.calme ? 400 : 900); await posee(p);
  let e = await etat(p); if (e.rang !== i || e.type !== d.type) { note(false, `${nom} : mauvais défi à l'écran (${e.rang} ${e.type})`); return; }
  if (capture) await p.screenshot({ path: `${OUT}/${nom}.png` });
  if (d.type === 'copie' || d.type === 'vues' || d.type === 'miroir') {
    const dx = d.type === 'miroir' ? D.plateau(d).libreDepuis : 0, plan = d.type === 'miroir' ? d.plan.map(r => r.split('').reverse().join('')) : d.plan;
    if (erreur) {
      await poser(p, dx + (d.type === 'copie' ? 2 : 0), 2); await poser(p, dx + (d.type === 'copie' ? 2 : 0), 2); await clic(p, '#verifier'); await p.waitForTimeout(500); e = await etat(p);
      const diff = await p.evaluate(() => ({ cubes: __cubes.monde.scene.children[7] ? 0 : 0, marques: document.querySelectorAll('.vue .manque, .vue .trop').length }));
      note(!e.gagne && e.essais === 1 && /manque|trop|Presque/.test(e.aide), `${nom} : erreur montrée sans punition (« ${e.aide.slice(0, 60)}… »${d.type === 'vues' ? ', ' + diff.marques + ' cases marquées' : ''})`);
      if (capture) await p.screenshot({ path: `${OUT}/${nom}-erreur.png` });
      await clic(p, '#annuler'); await p.waitForTimeout(250); await clic(p, '#annuler'); await p.waitForTimeout(250);
      e = await etat(p); note(D.total(e.h) === (d.type === 'miroir' ? D.total(D.lire(d.plan)) : 0), `${nom} : annuler retire les cubes`);
    }
    await construire(p, plan, dx, 0);
    if (!(age === 4 && d.type === 'copie')) await clic(p, '#verifier'); else await p.waitForTimeout(700);
  } else if (d.type === 'compte' || d.type === 'caches' || d.type === 'ombre') {
    if (d.type === 'compte') { const c = await p.evaluate(() => __cubes.monde.ecranCube(__cubes.monde.cubes()[0])); await taper(p, c); await p.waitForTimeout(300); note(await p.evaluate(() => __cubes.monde.cubes().some(c => c.userData.marque)), `${nom} : toucher un cube le numérote`); }
    if (erreur) {
      await clic(p, `.rep[data-k="${(bon + 1) % d.choix.length}"]`); await p.waitForTimeout(d.type === 'caches' ? 1500 : 900); e = await etat(p);
      note(!e.gagne && e.essais === 1, `${nom} : mauvaise réponse, on peut rejouer (« ${e.aide.slice(0, 60)}… »)`);
      if (capture) await p.screenshot({ path: `${OUT}/${nom}-erreur.png` });
      if (d.type === 'caches') await p.waitForFunction(() => !__cubes.etat().occupe, null, { timeout: 9000 });
    }
    await clic(p, `.rep[data-k="${bon}"]`);
  } else if (d.type === 'solide' || d.type === 'objet' || d.type === 'patron') {
    const n = (d.choix || d.patrons).length;
    if (erreur) {
      await taper(p, await p.evaluate(k => __cubes.monde.ecranChoix(k), (bon + 1) % n)); await p.waitForFunction(() => __cubes.etat().essais === 1, null, { timeout: 15000 }).catch(() => {}); await p.waitForTimeout(500); e = await etat(p);
      note(!e.gagne && e.essais === 1, `${nom} : mauvais choix, on peut rejouer (« ${e.aide.slice(0, 60)}… »)`);
      if (capture) await p.screenshot({ path: `${OUT}/${nom}-erreur.png` });
      await p.waitForFunction(() => !__cubes.etat().occupe, null, { timeout: 12000 }); await p.waitForTimeout(300);
    }
    await taper(p, await p.evaluate(k => __cubes.monde.ecranChoix(k), bon));
    if (d.type === 'patron') {
      await p.waitForFunction(() => __cubes.etat().gagne, null, { timeout: 30000 });
      const pos = await p.evaluate(k => __cubes.monde.etatPatron(k), bon), cles = new Set(pos.monde.map(v => v.map(c => Math.round(c * 20)).join(',')));
      note(pos.plie === 1 && cles.size === 6, `${nom} : le patron plié a bien 6 faces à 6 endroits différents`);
    }
  }
  await p.waitForTimeout(600); e = await etat(p);
  note(e.gagne && e.faits[age].includes(d.id), `${nom} : réussi${erreur ? ' après une erreur' : ''}`);
  await attendreSuivant(p);
  if (capture) await p.screenshot({ path: `${OUT}/${nom}-reussi.png` });
  await clic(p, '#suivant');
}

const b = await chromium.launch({ args: ARGS });
const mode = process.argv[4] || 'tout';

if (mode === 'tout' || mode === 'souris') {
  console.log('\n— 4 ans, tablette 1180 x 820, à la souris —');
  const p = await ouvrir(b, { viewport: { width: 1180, height: 820 } });
  note((await dessine(p, 'titre-1180')) > 60, 'la scène de l’accueil est dessinée (pas un écran noir)');
  await p.screenshot({ path: `${OUT}/accueil-1180.png` });
  await p.click('.age[data-age="4"]');
  for (let i = 0; i < 10; i++) await jouer(p, 4, i, [0, 1, 2, 4].includes(i), true);
  await p.waitForTimeout(1500);
  const fin = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, paquet: !document.querySelector('#paquet').hidden, lien: document.querySelector('#paquet').getAttribute('href'), album: localStorage.getItem('cartes-album-4') }));
  note(fin.ecran === 'fin' && fin.paquet && /cartes\/index\.html\?age=4/.test(fin.lien || ''), `série finie : paquet de cartes donné (${fin.lien}) — album : ${fin.album}`);
  await p.screenshot({ path: `${OUT}/fin-4ans.png` });
  await p.reload(); await p.waitForFunction(() => window.__cubes && __cubes.monde.decorCharge !== undefined); await p.click('.age[data-age="4"]'); await p.waitForTimeout(600);
  const fin2 = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, paquet: !document.querySelector('#paquet').hidden, album: JSON.parse(localStorage.getItem('cartes-album-4')).paquets }));
  note(fin2.ecran === 'fin' && !fin2.paquet && fin2.album === 1, 'revenir sur la série finie ne redonne pas de paquet (1 seul dans l’album)');
  // chantier libre gardé
  await p.click('#changer'); await p.click('#libre'); await p.waitForTimeout(900); await posee(p);
  await poser(p, 2, 2); await poser(p, 2, 2); await poser(p, 3, 2); await p.click('#palette button[data-c="2"]'); await poser(p, 3, 3);
  // clic droit : retire ; gomme : retire
  await p.mouse.click(...Object.values(await p.evaluate(() => __cubes.monde.ecranCase(3, 3))), { button: 'right' }); await p.waitForTimeout(300);
  let e = await etat(p); note(D.total(e.h) === 3, 'chantier libre : 3 cubes posés, le clic droit en retire un');
  await p.screenshot({ path: `${OUT}/libre.png` });
  await p.reload(); await p.waitForFunction(() => window.__cubes && __cubes.monde.decorCharge !== undefined); await p.click('#libre'); await p.waitForTimeout(800); await posee(p);
  e = await etat(p); note(D.total(e.h) === 3 && e.h[2][2] === 2, 'chantier libre : la construction est retrouvée après rechargement');
  // glisser à côté du plateau fait tourner la vue ; un geste sur le plateau garde le fantôme
  const az0 = await p.evaluate(() => __cubes.monde.vue.azC); await p.mouse.move(60, 300); await p.mouse.down(); await p.mouse.move(260, 300, { steps: 6 }); await p.mouse.up(); await posee(p);
  note(Math.abs(await p.evaluate(() => __cubes.monde.vue.azC) - az0) > 1, 'glisser à côté du plateau fait tourner la vue');
  await p.keyboard.press('ArrowRight'); await p.waitForTimeout(300); await posee(p); await poser(p, 0, 0); e = await etat(p); note(e.h[0][0] === 1, 'après rotation, le cube tombe encore sur la case visée');
  // onglet caché : la boucle s'arrête
  const n0 = await p.evaluate(() => { Object.defineProperty(document, 'hidden', { value: true, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); return __cubes.monde.images; });
  await p.waitForTimeout(700); const n1 = await p.evaluate(() => __cubes.monde.images);
  const n2 = await p.evaluate(async () => { Object.defineProperty(document, 'hidden', { value: false, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); await new Promise(r => setTimeout(r, 500)); return __cubes.monde.images; });
  note(n1 - n0 <= 1 && n2 > n1, `onglet caché : le dessin s’arrête (${n1 - n0} image), puis reprend (${n2 - n1} images)`);
  note(p.erreurs.length === 0, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  await p.context().close();
}
if (mode === 'tout' || mode === 'doigt') {
  console.log('\n— 7 ans, tablette 1024 x 600, au doigt —');
  const p = await ouvrir(b, { viewport: { width: 1024, height: 600 }, hasTouch: true, isMobile: true });
  await p.tap('.age[data-age="7"]');
  for (let i = 0; i < 10; i++) await jouer(p, 7, i, [0, 1, 2, 3, 5].includes(i), true);
  await p.waitForTimeout(1500);
  const fin = await p.evaluate(() => ({ ecran: document.body.dataset.ecran, paquet: !document.querySelector('#paquet').hidden, lien: document.querySelector('#paquet').getAttribute('href') }));
  note(fin.ecran === 'fin' && fin.paquet && /age=7/.test(fin.lien || ''), `série des 7 ans finie : paquet donné (${fin.lien})`);
  await p.screenshot({ path: `${OUT}/fin-7ans.png` });
  // au doigt : glisser lentement sur le plateau déplace le fantôme, on lâche pour poser ; un geste vif tourne
  await p.tap('#changer'); await p.tap('#libre'); await p.waitForTimeout(900); await posee(p);
  const a = await p.evaluate(() => __cubes.monde.ecranCase(1, 4)), c2 = await p.evaluate(() => __cubes.monde.ecranCase(4, 4));
  const cdp = await p.context().newCDPSession(p), touche = (type, x, y) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: type === 'touchEnd' ? [] : [{ x, y }] });
  await touche('touchStart', a.x, a.y); await p.waitForTimeout(250); for (let k = 1; k <= 8; k++) { await touche('touchMove', a.x + (c2.x - a.x) * k / 8, a.y + (c2.y - a.y) * k / 8); await p.waitForTimeout(40); }
  await p.waitForTimeout(100); await p.screenshot({ path: `${OUT}/doigt-fantome.png` }); await touche('touchEnd'); await p.waitForTimeout(500);
  let e = await etat(p); note(e.h[4][4] === 1 && e.h[4][1] === 0, 'au doigt : on glisse le fantôme, le cube tombe là où on lâche');
  const az0 = await p.evaluate(() => __cubes.monde.vue.azC);
  // le geste vif : des événements de pointeur envoyés d'un coup dans la page (par le protocole, les allers-retours sont trop lents pour un « geste vif »)
  await p.evaluate(([x, y]) => { const c = document.querySelector('#monde'), ev = (t, dx) => c.dispatchEvent(new PointerEvent(t, { pointerId: 77, pointerType: 'touch', clientX: x + dx, clientY: y, bubbles: true, isPrimary: true })); ev('pointerdown', 0); for (let k = 1; k <= 4; k++) ev('pointermove', 40 * k); ev('pointerup', 160); }, [a.x, a.y]); await posee(p);
  e = await etat(p); note(Math.abs(await p.evaluate(() => __cubes.monde.vue.azC) - az0) > 0.5 && D.total(e.h) === 1, 'au doigt : un geste vif fait tourner le plateau sans poser de cube');
  await p.tap('#gomme'); await poser(p, 4, 4); e = await etat(p); note(D.total(e.h) === 0, 'la gomme enlève le cube touché');
  note(p.erreurs.length === 0, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  await p.context().close();
}
if (mode === 'tout' || mode === 'ecrans') {
  console.log('\n— autres écrans —');
  for (const [nom, o] of [['telephone-390x844', { viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 }], ['telephone-couche-844x390', { viewport: { width: 844, height: 390 }, hasTouch: true, isMobile: true, deviceScaleFactor: 2 }], ['ordinateur-1600x900', { viewport: { width: 1600, height: 900 } }]]) {
    const p = await ouvrir(b, o); note((await dessine(p, 'scene-' + nom)) > 60, `${nom} : la scène est dessinée`); await p.screenshot({ path: `${OUT}/${nom}-accueil.png` });
    await clic(p, '.age[data-age="4"]'); await jouer(p, 4, 0, false, true); await jouer(p, 4, 1, false, true);
    await clic(p, '#maison'); await clic(p, '.age[data-age="7"]'); await jouer(p, 7, 0, true, true); await p.waitForTimeout(1200); await p.screenshot({ path: `${OUT}/${nom}-7ans-ombre.png` });
    const deb = await p.evaluate(() => { const r = [], W = innerWidth, H = innerHeight; document.querySelectorAll('#panneau, #outils button, #barre > *, .rep, #suivant, #verifier').forEach(n => { const q = n.getBoundingClientRect(); if (q.width && (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1)) r.push(n.id || n.className); }); return r; });
    note(deb.length === 0, `${nom} : rien ne dépasse de l’écran` + (deb.length ? ' : ' + deb.join(', ') : ''));
    note(p.erreurs.length === 0, `${nom} : aucune erreur dans la console` + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 2).join(' | ') : ''));
    await p.context().close();
  }
  console.log('\n— mouvements réduits, sans cartes, sans WebGL —');
  let p = await ouvrir(b, { viewport: { width: 1180, height: 820 }, reducedMotion: 'reduce' }); p.calme = true;
  const az = await p.evaluate(() => __cubes.monde.vue.azC); await p.waitForTimeout(800);
  note(await p.evaluate(a => __cubes.monde.calme && __cubes.monde.vue.azC === a, az), 'prefers-reduced-motion : la caméra de l’accueil ne tourne pas toute seule');
  await p.click('.age[data-age="7"]'); await jouer(p, 7, 0, false, false); await jouer(p, 7, 1, true, false); await jouer(p, 7, 2, false, false); await jouer(p, 7, 3, true, false);
  note(p.erreurs.length === 0, 'mouvements réduits : aucune erreur'); await p.context().close();
  // sans ../cartes/paquet.js : le jeu marche, pas de paquet annoncé
  const c = await b.newContext({ viewport: { width: 1180, height: 820 } }); await c.route('**/cartes/paquet.js', r => r.abort()); p = await c.newPage(); p.erreurs = []; p.on('pageerror', x => p.erreurs.push(x.message));
  await p.goto(URL0); await p.waitForFunction(() => window.__cubes && __cubes.monde.decorCharge !== undefined);
  await p.evaluate(() => { const g = JSON.parse(localStorage.getItem('cubes-architecte-v1') || '{"son":true,"faits":{"4":[],"7":[]},"series":{"4":0,"7":0}}'); g.faits[4] = ['a1', 'a2', 'a3', 'a4', 'a5', 'a6', 'a7', 'a8', 'a9']; localStorage.setItem('cubes-architecte-v1', JSON.stringify(g)); });
  await p.reload(); await p.waitForFunction(() => window.__cubes && __cubes.monde.decorCharge !== undefined); await p.waitForTimeout(500); await p.screenshot({ path: `${OUT}/ville-9-batiments.png` });
  await p.click('.age[data-age="4"]'); await jouer(p, 4, 9, false, false); await p.waitForTimeout(1200);
  note(await p.evaluate(() => document.body.dataset.ecran === 'fin' && document.querySelector('#paquet').hidden && !window.Paquet) && p.erreurs.length === 0, 'sans ../cartes/paquet.js : la série se termine quand même, sans paquet ni erreur');
  await c.close();
  const c2 = await b.newContext({ viewport: { width: 1180, height: 820 } }); await c2.addInitScript(() => { const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t, ...a) { return /webgl/.test(t) ? null : g.call(this, t, ...a); }; });
  p = await c2.newPage(); await p.goto(URL0); await p.waitForTimeout(800);
  note(await p.evaluate(() => !document.querySelector('#sanswebgl').hidden && document.querySelector('#accueil').hidden && !!document.querySelector('#sanswebgl a[href="../jeux/"]')), 'sans WebGL : message gentil et lien retour vers ../jeux/');
  await p.screenshot({ path: `${OUT}/sans-webgl.png` }); await c2.close();
}
if (mode === 'tout' || mode === 'ips') {
  console.log('\n— images par seconde (WebGL logiciel SwiftShader, sans carte graphique : ce n’est PAS la vitesse d’une tablette) —');
  const mesure = p => p.evaluate(async () => { const m = __cubes.monde, n0 = m.images, t0 = performance.now(); await new Promise(r => setTimeout(r, 4000)); const i = m.rendu.info.render; return { ips: +((m.images - n0) / ((performance.now() - t0) / 1000)).toFixed(1), cran: m.etage || 0, appels: i.calls, triangles: i.triangles }; });
  for (const [nom, o] of [['1180x820', { viewport: { width: 1180, height: 820 } }], ['1024x600', { viewport: { width: 1024, height: 600 } }]]) {
    for (const q of ['', '?qualite=haute']) {
      const p = await ouvrir(b, o, q); await p.click('.age[data-age="7"]'); await p.waitForTimeout(800); await p.click('#progres button[data-rang="9"]', { force: true }); await p.waitForTimeout(q ? 2500 : 11000);
      const r = await mesure(p); let vide = null;
      if (q) { await p.evaluate(() => __cubes.monde.scene.children.forEach(c => { c.visible = false; })); await p.waitForTimeout(600); vide = await mesure(p); }
      console.log(`  ${nom} ${q ? 'qualité haute imposée' : 'qualité réglée toute seule'} : ${r.ips} images/s (cran d’allègement ${r.cran} sur 4), ${r.appels} appels de dessin, ${r.triangles} triangles` + (vide ? ` — scène vide, plafond de ce navigateur : ${vide.ips} images/s` : ''));
      if (!q) note(r.ips >= 5 && r.cran === 4, `${nom} : sans carte graphique le jeu s’allège tout seul jusqu’au dernier cran et reste jouable`);
      await p.context().close();
    }
  }
}
await b.close();
console.log(fautes ? `\n${fautes} ÉCHEC(S)` : '\nTout est passé.'); process.exit(fautes ? 1 : 0);
