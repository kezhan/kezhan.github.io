#!/usr/bin/env node
// La visite de la rotonde et le bac de fouille, au doigt, aux quatre tailles.   node jeu-3d-dinos/outils/visite.js [--images=dossier] [--taille=390x844] [--calme]
// Vérifie : chaque vitrine se touche dans la salle et par son bouton, répond par un fait, à l'écran et à voix haute ; la fiche et les boutons tiennent
// (44 px au moins, rien hors de l'écran) ; la vitrine choisie n'est pas cachée par la fiche ; la voix s'arrête quand on quitte ; rien n'est noté ;
// le pinceau creuse, montre les couches et fait sortir le fossile ; aucune erreur dans la console.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), { chromium } = require('playwright');
const RACINE = path.join(__dirname, '../..'), op = (n, d) => { const a = process.argv.find(x => x.startsWith('--' + n + '=')); return a ? a.slice(n.length + 3) : d; }, images = op('images', ''), calme = process.argv.includes('--calme');
const TYPES = { html: 'text/html', js: 'text/javascript', css: 'text/css', json: 'application/json', svg: 'image/svg+xml', webp: 'image/webp', png: 'image/png', jpg: 'image/jpeg', woff2: 'font/woff2' };
const srv = http.createServer((d, r) => { let f = path.join(RACINE, decodeURIComponent(d.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html'; fs.readFile(f, (e, b) => { r.writeHead(e ? 404 : 200, { 'content-type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(e ? '' : b); }); });
let bons = 0, ko = 0; const ok = (c, t) => { if (c) bons++; else { ko++; console.log('  ✗ ' + t); } return c; };
const net = t => String(t).replace(/[\u00a0\u202f]/g, ' ');
async function taille(b, port, t) {
  const [width, height] = t.split('x').map(Number), c = await b.newContext({ viewport: { width, height }, hasTouch: true, reducedMotion: calme ? 'reduce' : 'no-preference' });
  await c.addInitScript(() => { window.DIT = []; window.TU = 0; const s = { speak(u) { DIT.push(u.text); setTimeout(() => u.onend && u.onend(), 30); }, cancel() { TU++; }, getVoices: () => [], addEventListener() {} }; Object.defineProperty(window, 'speechSynthesis', { get: () => s }); });
  const p = await c.newPage(), prise = n => images && p.screenshot({ path: path.join(images, n + '-' + t + '.png') }); p.on('pageerror', e => ok(false, t + ' : ' + e.message)); p.on('console', m => m.type() === 'error' && ok(false, t + ' : ' + m.text().slice(0, 300)));
  const va = async q => { await p.goto(`http://127.0.0.1:${port}/jeu-3d-dinos/?vite=1&q=0${q}`); await p.waitForFunction(() => window.__jeu && document.body.dataset.ecran !== 'charge' && __jeu.pret, null, { timeout: 60000 }); };
  const tient = async ou => { const r = await p.evaluate(() => [...document.querySelectorAll('button, a, #fichette, h1, h2, .sur, .histoire, #consigne, #aide')].filter(e => !e.closest('[hidden]') && e.getBoundingClientRect().width).map(e => { const b = e.getBoundingClientRect(); return { n: e.id || e.className || e.tagName, b: [b.left, b.top, b.right, b.bottom].map(Math.round), petit: /^(A|BUTTON)$/.test(e.tagName) && (b.width < 43.5 || b.height < 43.5), dehors: b.left < -1 || b.top < -1 || b.right > innerWidth + 1 || b.bottom > innerHeight + 1 }; }).filter(x => x.petit || x.dehors)); ok(!r.length, `${t} ${ou} : ${JSON.stringify(r)}`); };
  await va(''); await tient('accueil'); await prise('accueil');
  const avant = await p.evaluate(() => JSON.stringify(localStorage));
  await p.tap('#versVisite'); await p.waitForFunction(() => document.body.dataset.ecran === 'visite');
  const faits = await p.evaluate(async () => (await import('./musee.js')).VITRINES);
  // la caméra arrive en douceur : on attend qu'elle soit posée, le rendu d'essai étant lent
  const lu = q => p.evaluate(q => document.querySelector(q).textContent, q);      // le français du jeu, même joué dans une autre langue
  const pose = () => p.waitForFunction(() => { const v = __jeu.vue; return Math.abs(v.b.az - v.az) + Math.abs(v.b.dist - v.dist) + v.cible.distanceTo(v.b.cible) < .05; }, null, { timeout: 60000 });
  for (let i = 0; i < faits.length; i++) {
    await p.evaluate(() => { DIT.length = 0; }); await p.tap(`#boutons button:nth-child(${i + 1})`); await pose();
    ok(net(await lu('#vitrineDit')) === net(faits[i].dit), `${t} ${faits[i].id} : le fait affiché`); ok(await p.evaluate(d => { const nu = x => x.replace(/[«»“”]/g, '').replace(/\s+/g, ' ').trim(), a = nu(window.Langues ? Langues.t(d) : d).slice(0, 25); return DIT.some(x => nu(x).includes(a)); }, faits[i].dit), `${t} ${faits[i].id} : le fait dit à voix haute`);
    const v = await p.evaluate(i => { const v = __jeu.vitrines()[i], f = document.getElementById('fichette').getBoundingClientRect(); return { v, cachee: v.x > f.left && v.x < f.right && v.y > f.top && v.y < f.bottom, W: innerWidth, H: innerHeight }; }, i);
    ok(!v.cachee && v.v.x > 20 && v.v.x < v.W - 20 && v.v.y > 30 && v.v.y < v.H - 20, `${t} ${faits[i].id} : visible (${JSON.stringify(v)})`); await tient('visite ' + faits[i].id); await prise('visite-' + faits[i].id);
  }
  // au doigt, dans la salle : depuis une vue qui les montre, on touche chaque vitrine
  for (let i = 0; i < faits.length; i++) {
    const v = await p.evaluate(i => { const V = __jeu.vue, q = __jeu.salle.places[i]; for (const e of ['', 'b']) { const w = e ? V.b : V; w.az = Math.PI / 2 - q.a; w.el = .5; w.dist = 6; w.cible.copy(q.centre); } document.getElementById('vitrineNom').textContent = ''; return new Promise(r => setTimeout(() => r(__jeu.vitrines()[i]), 700)); }, i);      // sans mouvement, le jeu ne redessine que deux fois par seconde
    await p.touchscreen.tap(v.x, v.y); await p.waitForTimeout(60); ok(net(await lu('#vitrineNom')) === net(faits[i].nom), `${t} ${faits[i].id} : touchée du doigt (${await lu('#vitrineNom')})`);
  }
  const tu = await p.evaluate(() => TU); await p.tap('#finVisite'); ok(await p.evaluate(t => TU > t && document.body.dataset.ecran === 'accueil', tu), t + ' : le retour coupe la voix et ramène à l’entrée');
  ok(await p.evaluate(() => { const n = TU; window.dispatchEvent(new Event('pagehide')); return TU > n; }), t + ' : quitter la page coupe la voix'); ok(await p.evaluate(() => JSON.stringify(localStorage)) === avant, t + ' : la visite n’a rien noté');
  // le bac
  await va('&age=7&m=1'); await p.waitForFunction(() => __jeu.fouille && !document.getElementById('voile').classList.contains('vu')); await p.waitForTimeout(300); await tient('fouille'); await prise('fouille-0');
  const z = await p.evaluate(() => __jeu.fouille()), W = z.x1 - z.x0, H = z.y1 - z.y0; let couches = false;
  for (let k = 0; k < 16; k++) { const y = z.y0 + H * (.1 + .8 * k / 15); if (await p.evaluate(() => !__jeu.fouille || __jeu.fouille().reste <= .2)) break; await p.mouse.move(z.x0 + W * .1, y); await p.mouse.down(); await p.mouse.move(z.x0 + W * .9, y, { steps: 9 }); await p.mouse.up(); couches = couches || await p.evaluate(() => /plus ancienne/.test(document.getElementById('aide').textContent)); if (k === 6) { await p.waitForTimeout(900); await prise('fouille-1'); await tient('fouille en cours'); } }
  ok(couches, t + ' : les couches sont montrées'); await p.waitForFunction(() => /crâne/.test(document.getElementById('texte').textContent), null, { timeout: 30000 }).catch(() => ok(false, t + ' : la question ne vient pas')); await p.waitForTimeout(600); await tient('question'); await prise('fouille-2');
  await c.close();
}
srv.listen(0, async () => {
  if (images) fs.mkdirSync(images, { recursive: true });
  const b = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader'] });
  for (const t of op('taille', '360x640,667x375,390x844,1024x768').split(',')) await taille(b, srv.address().port, t).catch(e => ok(false, t + ' : ' + e.message.split('\n')[0]));
  await b.close(); srv.close(); console.log(`${bons} contrôles bons, ${ko} échec(s)`); process.exit(ko ? 1 : 0);
});
