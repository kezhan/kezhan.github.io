// Les cas tordus, un par un : sauvegarde abîmée ou interdite, double toucher, doigt posé ou qui tremble, deux doigts,
// enfant pressé, écran tourné, rechargement, son coupé, pas de voix, pas de WebGL, onglet caché, mission rejouée,
// et la taille au doigt de tout ce qu'on touche (boutons et objets 3D) sur cinq écrans.
//
//   node outils/epreuves.mjs            # tout
//   node outils/epreuves.mjs tailles    # une seule partie : sauvegarde, ecran, mission5, rejouer, doigts, reste, tailles
//   PARTIES=20 node outils/epreuves.mjs mission5      # insister sur la mission 5 des 7 ans
// Les parties ne dépendent pas les unes des autres : on peut en lancer trois à la fois dans des terminaux différents.
import { createRequire } from 'module';
import http from 'http';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';
const require = createRequire(import.meta.url);
let chromium;
try { ({ chromium } = require('playwright')); } catch (e) { ({ chromium } = createRequire('/opt/node22/lib/node_modules/')('playwright')); }
const racine = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');
const types = {'.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.glb': 'model/gltf-binary'};
const srv = http.createServer((q, r) => {
  let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html';
  fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); r.end(); } else { r.writeHead(200, {'content-type': types[path.extname(f)] || 'text/plain'}); r.end(d); } });
}).listen(0);
await new Promise(r => srv.on('listening', r));
const base = `http://localhost:${srv.address().port}/jeu-3d-abeilles/`;
const seul = process.argv[2] || '';
const nav = await chromium.launch({args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist']});
const soucis = [];
const ok = (bien, quoi, detail = '') => { console.log((bien ? '   ✓ ' : '   ✗ ') + quoi + (detail ? ' — ' + detail : '')); if (!bien) soucis.push(quoi + (detail ? ' — ' + detail : '')); };

async function page(o = {}) {
  const ctx = await nav.newContext({viewport: {width: o.w || 1180, height: o.h || 820}, hasTouch: true, reducedMotion: o.calme ? 'reduce' : 'no-preference'});
  const p = await ctx.newPage();
  await p.route('**fonts.g*/**', r => r.fulfill({status: 200, contentType: 'text/css', body: ''}));
  if (o.avant) await p.addInitScript(o.avant);
  p.erreurs = [];
  p.on('pageerror', e => p.erreurs.push(e.message));
  p.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) p.erreurs.push(m.text()); });
  p.cdp = await ctx.newCDPSession(p);
  p.ferme = () => ctx.close();
  return p;
}
const pret = (p, ms = 90000) => p.waitForFunction(() => window.__ruche, null, {timeout: ms});
const enJeu = (p, ms = 90000) => p.waitForFunction(() => window.__ruche && window.__ruche.etat().ecran === 'jeu' && !window.__ruche.etat().bloque, null, {timeout: ms});
const etat = p => p.evaluate(() => { const e = window.__ruche.etat(); return {age: e.age, id: e.id, ecran: e.ecran, bloque: e.bloque, erreurs: e.erreurs, n: e.e.n, k: e.e.k, lieu: e.lieu}; });
const ouvrir = async (p, age, m, plus = '') => { await p.goto(base + `index.html?age=${age}&m=${m}${plus}`); if (age === 7 && m === 9) await p.waitForFunction(() => window.__ruche && window.__ruche.etat().ecran === 'jeu', null, {timeout: 90000}); else await enJeu(p); await p.evaluate(() => window.__ruche.vite(6)); };
const doigt = (p, type, pts) => p.cdp.send('Input.dispatchTouchEvent', {type, touchPoints: pts.map(([x, y, id]) => ({x, y, id: id || 0, radiusX: 12, radiusY: 12, force: 1}))});
// où toucher, à l'écran, la première cible de la mission (celles que le jeu montrerait avec l'aide)
const cible = async (p, k = 0) => {
  // on attend que l'abeille et la caméra soient calmes, puis on choisit une cible bien visible, que rien ne cache
  await p.waitForFunction(() => { const m = window.__ruche.monde, a = m.abeille; return m.lieu !== 'pre' || (!a.but && Math.hypot(a.vit.x, a.vit.z) < 0.3); }, null, {timeout: 20000}).catch(() => {});
  if (k === 0) await p.waitForTimeout(900);
  return p.evaluate(k => {
    const R = window.__ruche, m = R.monde, carte = document.getElementById('mission').getBoundingClientRect();
    const c = R.TYPES && R.cibles().filter(c => { if (!(c.x > 30 && c.x < innerWidth - 30 && c.y > carte.bottom + 12 && c.y < innerHeight - 30)) return false; if (c.x < 110 && c.y > innerHeight - 110) return false; return m.lieu !== 'pre' || m.viser(c.x, c.y).type !== 'sol'; });
    return c[k] || null;
  }, k);
};
const attends = (p, f, a, ms = 60000) => p.waitForFunction(f, a, {timeout: ms}).then(() => true, () => false);

/* ---- les tailles au doigt ---- */
async function tailles() {
  console.log('\n— Tailles au doigt (44 px au moins), boutons et objets 3D —');
  for (const [w, h] of [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]]) {
    if (process.env.LARGEUR && +process.env.LARGEUR !== w) continue;
    const p = await page({w, h}); let mini = {px: 1e9}, miniB = {px: 1e9};
    const boutons = async ou => {
      const r = await p.evaluate(() => [...document.querySelectorAll('button, a, summary')].filter(b => b.offsetParent !== null && !b.closest('[hidden]')).map(b => { const q = b.getBoundingClientRect(); return {t: (b.id || b.className || b.textContent).slice(0, 24), px: Math.round(Math.min(q.width, q.height))}; }).sort((a, b) => a.px - b.px)[0]);
      if (r && r.px < miniB.px) miniB = Object.assign(r, {ou});
    };
    for (const [age, m] of [[4, 1], [4, 6], [4, 7], [4, 9], [7, 3], [7, 5], [7, 6], [7, 8]]) {
      await ouvrir(p, age, m); await p.waitForTimeout(700);
      if (age === 7 && m === 8) await attends(p, () => !document.getElementById('dChoix').hidden);
      await boutons(`${age} ans m${m}`);
      // le diamètre, en pixels, de la zone qui répond autour de chaque chose à toucher
      const r = await p.evaluate(() => {
        const R = window.__ruche, m = R.monde, e = R.etat(), large = e.age === 4, cam = m.camera, res = [];
        const droite = cam.position.clone().set(1, 0, 0).applyQuaternion(cam.quaternion);
        const px = (pos, rayon) => { const a = m.ecran(pos), b = m.ecran(pos.clone().addScaledVector(droite, rayon)); return {d: 2 * Math.hypot(b.x - a.x, b.y - a.y), dedans: a.dedans}; };
        if (m.lieu === 'pre') { for (const c of m.cibles) { const q = px(c.pos, c.rayon * (large ? 1.3 : 1)); if (q.dedans) res.push({t: c.type + (c.ref.espece ? ' ' + c.ref.espece : c.ref.id ? ' ' + c.ref.id : ''), px: q.d}); } }
        else {
          for (const hb of m.habitants) { const q = px(cam.position.clone().set(hb.x, hb.y, 0.42), hb.rayon * (large ? 1.6 : 1.25)); if (q.dedans) res.push({t: hb.role, px: q.d}); }
          const c = m.cellule(m.C0, m.R0); res.push({t: 'alvéole', px: px(cam.position.clone().set(c.x, c.y, 0), m.PAS / 2).d});
        }
        return res.sort((a, b) => a.px - b.px)[0];
      });
      if (r && r.px < mini.px) mini = Object.assign(r, {ou: `${age} ans m${m}`});
    }
    await p.goto(base + 'index.html?age=7'); await pret(p); await p.waitForTimeout(500); await boutons('rayon');
    await p.goto(base + 'index.html'); await pret(p); await p.waitForTimeout(300); await boutons('accueil');
    await ouvrir(p, 7, 9); await attends(p, () => !document.getElementById('quiz').hidden); await p.waitForTimeout(1200); await boutons('quiz');   // la fenêtre s’ouvre en grandissant : on mesure une fois posée
    ok(mini.px >= 44, `${w}×${h} : plus petite cible 3D`, `${Math.round(mini.px)} px (${mini.t}, ${mini.ou})`);
    ok(miniB.px >= 44, `${w}×${h} : plus petit bouton`, `${miniB.px} px (${miniB.t}, ${miniB.ou})`);
    ok(!p.erreurs.length, `${w}×${h} : aucune erreur`, p.erreurs.join(' | '));
    await p.ferme();
  }
}

const PARTIES = +(process.env.PARTIES || 6);
const veut = nom => !seul || seul === nom;
async function tout() {
  let p, c, e;
  if (veut('sauvegarde')) {
  console.log('\n— Sauvegarde abîmée —');
  for (const v of ['null', '[]', '"x"', '{"fait":{"4":null,"7":7}}', '{"fait":"x"}', 'abc{', '{"fait":{"4":{"voler":1,"inconnue":1}},"muet":"oui"}', '12']) {
    p = await page({avant: `try { localStorage.setItem('jeu-3d-abeilles', ${JSON.stringify(v)}); } catch (e) {}`});
    await p.goto(base + 'index.html?age=4'); await pret(p);
    const n = await p.evaluate(() => document.querySelectorAll('#rAlveoles .alv').length);
    ok(n === 9 && !p.erreurs.length, `sauvegarde ${v}`, p.erreurs.join(' | ') || `${n} alvéoles`);
    await p.ferme();
  }
  console.log('\n— localStorage interdit —');
  p = await page({avant: `Object.defineProperty(window, 'localStorage', {get() { throw new DOMException('interdit', 'SecurityError'); }});`});
  await ouvrir(p, 4, 1); c = await cible(p); await p.touchscreen.tap(c.x, c.y);
  ok(await attends(p, () => !document.getElementById('bravo').hidden), 'mission jouée jusqu’au bout sans mémoire', p.erreurs.join(' | '));
  await p.ferme();

  }
  if (veut('ecran')) {
  console.log('\n— Double toucher, fondu, écran tourné —');
  p = await page(); await p.goto(base + 'index.html?age=7&tout'); await pret(p);
  const alv = await p.locator('.alv').nth(4).boundingBox();
  await p.touchscreen.tap(alv.x + alv.width / 2, alv.y + alv.height / 2); await p.touchscreen.tap(alv.x + alv.width / 2, alv.y + alv.height / 2);
  await enJeu(p); await p.waitForTimeout(800);
  e = await etat(p);
  ok(e.id === 'roles' && !(await p.evaluate(() => document.getElementById('voile').classList.contains('ferme'))) && !p.erreurs.length, 'deux touchers sur une alvéole du rayon : une seule mission, le voile rouvert', p.erreurs.join(' | '));
  // toucher une mission puis revenir au rayon pendant le fondu (ce que fait un écran qu'on tourne au même moment)
  await p.locator('#maison').click(); await p.waitForTimeout(400);
  await p.locator('.alv').nth(4).click({force: true}); await p.setViewportSize({width: 820, height: 1180}); await p.waitForTimeout(1500);
  e = await etat(p);
  ok(!p.erreurs.length && !(await p.evaluate(() => document.getElementById('voile').classList.contains('ferme'))) && (e.ecran === 'rayon' || e.ecran === 'jeu'), 'écran tourné pendant le fondu : pas de voile bloqué', p.erreurs.join(' | ') || e.ecran);
  if (e.ecran === 'rayon') { await p.locator('.alv').nth(4).click({force: true}); }
  await enJeu(p); await p.evaluate(() => window.__ruche.vite(6));
  // on tourne l'écran au milieu de la mission 5 des 7 ans, puis on la finit
  await p.setViewportSize({width: 1180, height: 820}); await p.waitForTimeout(600);
  for (let k = 0; k < 3; k++) {
    await enJeu(p);
    for (let essai = 0; essai < 12 && (await etat(p)).k === k; essai++) { const q = await p.evaluate(() => { const R = window.__ruche; R.vite(1); return R.cibles(); }); const bon = q.find(c => c.dedans && c.y > 150) || q[0]; await p.touchscreen.tap(bon.x, bon.y); await p.waitForTimeout(250); }
    if (k === 0) await p.setViewportSize({width: 820, height: 1180});
    if (k === 1) await p.setViewportSize({width: 1024, height: 768});
  }
  ok(await attends(p, () => !document.getElementById('bravo').hidden, null, 30000), 'mission 5 des 7 ans finie en tournant l’écran entre chaque abeille', p.erreurs.join(' | '));
  await p.ferme();

  }
  if (veut('mission5')) {
  console.log('\n— Mission 5 des 7 ans : plusieurs parties, touchers au hasard compris —');
  p = await page();
  let bloquees = 0, pires = 0;
  for (let partie = 0; partie < PARTIES; partie++) {
    await ouvrir(p, 7, 5); await p.evaluate(() => window.__ruche.vite(1));
    const t0 = Date.now();
    for (let k = 0; k < 3; k++) {
      await enJeu(p, 30000).catch(() => {});
      // des doigts partout, comme un enfant pressé : trois touchers au hasard puis le bon
      for (let i = 0; i < 3; i++) await p.touchscreen.tap(100 + Math.random() * 980, 160 + Math.random() * 600);
      for (let essai = 0; essai < 15 && (await etat(p)).k === k; essai++) { const q = await p.evaluate(() => window.__ruche.cibles()); const bon = q.find(c => c.dedans && c.y > 150 && !(c.x < 110 && c.y > 710)) || q[0]; if (!bon) break; await p.touchscreen.tap(bon.x, bon.y); await p.touchscreen.tap(bon.x, bon.y); await p.waitForTimeout(200); }
    }
    const fini = await attends(p, () => !document.getElementById('bravo').hidden, null, 30000);
    if (!fini) { bloquees++; console.log('     partie', partie, 'bloquée :', JSON.stringify(await etat(p))); }
    pires = Math.max(pires, Date.now() - t0);
  }
  ok(bloquees === 0 && !p.erreurs.length, 'la mission 5 des 7 ans, ' + PARTIES + ' parties, aucune bloquée', `${bloquees} bloquée(s), la plus longue ${(pires / 1000).toFixed(0)} s ; ${p.erreurs.join(' | ')}`);
  await p.ferme();

  }
  if (veut('rejouer')) {
  console.log('\n— Mission rejouée dans la même visite —');
  p = await page(); await p.goto(base + 'index.html?age=4&tout'); await pret(p);
  for (let fois = 0; fois < 2; fois++) {
    await p.locator('.alv').nth(7).click({force: true}); await enJeu(p); await p.evaluate(() => window.__ruche.vite(6)); await p.waitForTimeout(600);
    const n = (await p.evaluate(() => window.__ruche.cibles())).length;
    ok(n === 4, `les larves, partie ${fois + 1} : quatre larves ont faim`, n + ' larve(s) à nourrir');
    for (let i = 0; i < 4; i++) { const q = await cible(p); if (!q) break; await p.touchscreen.tap(q.x, q.y); await p.waitForTimeout(350); }
    ok(await attends(p, () => !document.getElementById('bravo').hidden, null, 20000), `les larves, partie ${fois + 1} : réussie`);
    await p.locator('#bSuite').click(); await enJeu(p); await p.locator('#maison').click(); await p.waitForTimeout(500);
  }
  await p.ferme();

  }
  if (veut('doigts')) {
  console.log('\n— Doigt posé, doigt qui tremble, deux doigts, enfant pressé —');
  p = await page(); await ouvrir(p, 4, 2);
  c = await cible(p);
  await doigt(p, 'touchStart', [[c.x, c.y]]); for (let i = 0; i < 6; i++) await doigt(p, 'touchMove', [[c.x + (i % 2 ? 7 : -7), c.y + (i % 3) * 4 - 4]]); await doigt(p, 'touchEnd', []);
  ok(await attends(p, () => window.__ruche.etat().e.n === 1), 'un doigt qui tremble sur une fleur : elle est butinée');
  await attends(p, () => window.__ruche.monde.abeille.action <= 0);
  // un doigt reste posé sur l'herbe, un autre touche une fleur
  c = await cible(p);
  await doigt(p, 'touchStart', [[60, 500, 1]]); await doigt(p, 'touchStart', [[60, 500, 1], [c.x, c.y, 2]]); await doigt(p, 'touchMove', [[63, 503, 1], [c.x, c.y, 2]]); await doigt(p, 'touchEnd', [[63, 503, 1]]);
  ok(await attends(p, () => window.__ruche.etat().e.n === 2), 'un doigt posé sur l’herbe, un autre sur une fleur : la fleur gagne');
  await doigt(p, 'touchEnd', []);
  // l'enfant pressé : il touche la fleur suivante avant que l'abeille ait fini de butiner
  await attends(p, () => window.__ruche.monde.abeille.action <= 0); await p.evaluate(() => window.__ruche.vite(1));
  c = await cible(p); await p.touchscreen.tap(c.x, c.y);
  await attends(p, () => window.__ruche.monde.abeille.action > 0);
  ok(await attends(p, () => window.__ruche.etat().e.n === 3 || !document.getElementById('bravo').hidden, null, 30000), 'la fleur en cours est comptée même si on en touche une autre tout de suite');
  ok(!p.erreurs.length, 'aucune erreur', p.erreurs.join(' | '));
  await p.ferme();
  p = await page(); await ouvrir(p, 4, 2); await p.evaluate(() => window.__ruche.vite(1));
  c = await cible(p, 0); await p.touchscreen.tap(c.x, c.y);
  await attends(p, () => window.__ruche.monde.abeille.action > 0);
  const c2 = await cible(p, 1); await p.touchscreen.tap(c2.x, c2.y);      // tout de suite, pendant qu'elle boit
  ok(await attends(p, () => window.__ruche.etat().e.n >= 2, null, 40000), 'enfant pressé : deux fleurs touchées coup sur coup, deux fleurs comptées');
  await p.ferme();

  }
  if (veut('reste')) {
  console.log('\n— Rechargement, son coupé, pas de voix —');
  p = await page(); await ouvrir(p, 4, 1); c = await cible(p); await p.touchscreen.tap(c.x, c.y);
  await attends(p, () => !document.getElementById('bravo').hidden); await p.locator('#bSuite').click(); await enJeu(p);
  await p.locator('#son').click();
  await p.goto(base + 'index.html'); await pret(p);
  ok(await p.evaluate(() => document.body.dataset.ecran === 'accueil' && document.getElementById('son').getAttribute('aria-pressed') === 'true'), 'rechargé en pleine mission : retour à l’accueil, son toujours coupé');
  await p.locator('.age[data-age="4"]').click(); await p.waitForTimeout(400);
  ok(await p.locator('.alv.faite').count() === 1 && await p.locator('.alv.suivante').count() === 1, 'la mission réussie est gardée, la suivante brille');
  await p.ferme();
  p = await page({avant: `delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', {value: undefined}); window.SpeechSynthesisUtterance = undefined;`});
  await ouvrir(p, 4, 1); c = await cible(p); await p.touchscreen.tap(c.x, c.y);
  ok(await attends(p, () => !document.getElementById('bravo').hidden) && !p.erreurs.length, 'sans synthèse vocale : la mission se joue, le texte reste écrit', p.erreurs.join(' | '));
  await p.ferme();

  console.log('\n— Pas de WebGL, onglet caché, décor derrière un panneau —');
  p = await page({avant: `const g = HTMLCanvasElement.prototype.getContext; HTMLCanvasElement.prototype.getContext = function (t, ...a) { return /webgl/.test(t) ? null : g.call(this, t, ...a); };`});
  await p.goto(base + 'index.html'); await p.waitForTimeout(1500);
  ok(await p.evaluate(() => !document.getElementById('sansgl').hidden && !!document.querySelector('#sansgl a[href="../jeux/"]')) && !p.erreurs.length, 'sans WebGL : un message et le lien de retour', p.erreurs.join(' | '));
  await p.ferme();
  p = await page(); await ouvrir(p, 4, 1); await p.evaluate(() => window.__ruche.vite(1));
  const compte = ms => p.evaluate(ms => new Promise(f => { const m = window.__ruche.monde, r = m.rendre; let n = 0, raf = 0, fin = false; m.rendre = () => { n++; r(); }; const t = () => { if (fin) return; raf++; requestAnimationFrame(t); }; requestAnimationFrame(t); setTimeout(() => { fin = true; m.rendre = r; f({n, raf}); }, ms); }), ms);
  const jeu = await compte(2000);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', {configurable: true, get: () => true}); document.dispatchEvent(new Event('visibilitychange')); });
  const cache = await compte(1000);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', {configurable: true, get: () => false}); document.dispatchEvent(new Event('visibilitychange')); });
  const revenu = await compte(1000);
  ok(cache.n === 0 && revenu.n > 0, 'onglet caché : plus aucune image dessinée ; revenu : ça repart', `${jeu.n} images en 2 s de jeu, ${cache.n} caché, ${revenu.n} en 1 s au retour`);
  await p.locator('#maison').click(); await p.waitForTimeout(600);
  const rayon = await compte(2000);
  ok(rayon.n <= rayon.raf * 0.6, 'derrière le rayon des missions : une image sur deux', `${rayon.n} images dessinées pour ${rayon.raf} rafraîchissements`);
  ok(!p.erreurs.length, 'aucune erreur', p.erreurs.join(' | '));
  await p.ferme();
  }
}

try {
  if (seul !== 'tailles') await tout();
  if (!seul || seul === 'tailles') await tailles();
} catch (err) { soucis.push('arrêt : ' + (err.stack || err.message).split('\n').slice(0, 3).join(' / ')); console.log(err.stack); }
await nav.close(); srv.close();
console.log(soucis.length ? `\n${soucis.length} souci(s) :\n - ` + soucis.join('\n - ') : '\nToutes les épreuves sont passées.');
process.exit(soucis.length ? 1 : 0);
